module Typurs.Check.Defaults (defaulted, parameters) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Typurs.Check.Relation (Use(..), assignable)
import Typurs.Check.Scope (Context, Scope, Typed)
import Typurs.Check.Scope as Scope
import Typurs.Check.Spread (isSpread, withoutUndefined)
import Typurs.Check.Types (describeType, diagnostic, first, inferred, optional, resolve, union, widen)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Diagnostic, Expr(..), FieldKind(..), LiteralOrigin(..), Param, Type(..), syntheticTuple)

defaulted :: Param -> Boolean
defaulted p = case p.pattern of
  Just (Binary _ _ "=" _ _) -> true
  _ -> false

-- Initializers can read earlier parameters but have no access to the
-- function body or to later parameters. A nested function can close over
-- names that are not initialized until after its creation.
initializerErrors :: Array Param -> Param -> Expr -> Array Diagnostic
initializerErrors ps p = visit
  where
  names q = case q.pattern of
    Just pattern -> bindings pattern
    Nothing -> [{ at: q.at, name: q.name }]
  reference at name = case A.find (\q -> q.at >= p.at && A.any (\n -> n.name == name) (names q)) ps of
    Nothing -> []
    Just q | q.at > p.at -> [diagnostic at 2373 ("Parameter '" <> p.name <> "' cannot reference identifier '" <> name <> "' declared after it.")]
    _ ->
      let cycle = if not (inferred p.ty) then [] else [diagnostic p.at 7022 ("'" <> p.name <>
            "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")]
      in A.snoc cycle (diagnostic at 2372 ("Parameter '" <> p.name <> "' cannot reference itself."))
  visit = case _ of
    Identifier at name -> reference at name
    Unary at op x ->
      let issues
            | op == "yield" || op == "yield*" = [diagnostic at 2523 "'yield' expressions cannot be used in a parameter initializer."]
            | op == "await" = [diagnostic at 2524 "'await' expressions cannot be used in a parameter initializer."]
            | otherwise = []
      in issues <> visit x
    Binary _ _ _ x y -> visit x <> visit y
    Conditional _ x y z -> visit x <> visit y <> visit z
    Template _ t -> A.concatMap visit t.values
    ObjectLit _ fs -> A.concatMap (visit <<< _.value) fs
    ArrayLit _ xs -> A.concatMap visit xs
    Spread _ x -> visit x
    Member _ obj _ -> visit obj
    Index _ obj key -> visit obj <> visit key
    Cast _ x _ -> visit x
    Satisfies _ x _ -> visit x
    Instantiation _ x _ -> visit x
    Optional x -> visit x
    Chain _ _ x -> visit x
    Call _ fn _ args -> visit fn <> A.concatMap visit args
    New _ fn _ args -> visit fn <> A.concatMap visit args
    _ -> []

-- The call signature can accept undefined even when the local binding
-- cannot. Only trailing defaults allow omission at the call site.
parameters :: (Context -> Use -> Int -> Type -> Expr -> Typed) ->
  (Scope -> Param -> Scope) -> Context -> Array Param -> Array Param -> { scope :: Scope, params :: Array Param }
parameters check bind env raw ps =
  let start = { env, errors: [] }
      -- A fixed array pattern implies tuple arity even when its
      -- individual bindings have no declared type. Keep the original
      -- patterns for TS7031 and the local binding analysis.
      implied (ArrayLit _ slots) | not (A.null slots) && A.all fixed slots =
        syntheticTuple false (map implied slots)
      implied (ArrayLit _ slots) | Just { init, last: Spread spreadAt _ } <- A.unsnoc slots
        , not (A.null init) && A.all fixed init =
        syntheticTuple false (A.snoc (map implied init) (TSlot { at: spreadAt, start: spreadAt } "" false true (TArray TAny)))
      implied (ObjectLit _ fields) | not (A.null fields) && not (A.any (isSpread <<< _.value) fields)
        && A.all (\f -> (case f.keyExpr of
            Nothing -> true
            Just _ -> false) && inferred f.computed) fields =
        let member f = case f.value of
              Binary _ _ "=" inner defVal ->
                let defTy = case defVal of
                      Literal _ _ base -> base
                      _ -> implied inner
                in { at: f.at, name: f.name, numeric: f.numeric, kind: NamedKey, optional: true, ty: defTy }
              inner -> { at: f.at, name: f.name, numeric: f.numeric, kind: NamedKey, optional: false, ty: implied inner }
        in TObject (map member fields)
      implied _ = TAny
      fixed (Binary _ _ "=" _ _) = false
      fixed value = not (isSpread value)
      publicShape p = case p.pattern, p.ty of
        Just pattern@(ArrayLit _ _), TInfer | not p.rest -> p { ty = implied pattern }
        Just pattern@(ObjectLit _ _), TInfer | not p.rest -> p { ty = implied pattern }
        _, _ -> p
      -- A contextual unknown cannot describe a destructuring pattern.
      -- Use its implied input shape for inference and for the eventual
      -- callback comparison. Written annotations remain authoritative.
      shape (ObjectLit _ fields) =
        let member f =
              let value = case f.value of
                    Binary _ _ "=" _ _ -> true
                    _ -> false
              in { at: f.at, name: f.name, numeric: f.numeric, kind: NamedKey
                 , optional: value, ty: shape f.value }
        in TObject (map member fields)
      shape (ArrayLit _ items) = syntheticTuple false (map shape items)
      shape (Binary _ _ "=" _ (Literal _ _ base)) = base
      shape _ = TAny
      contextual p i = case p.pattern, p.ty, A.index raw i of
        Just pattern, TUnknown, Just original | inferred original.ty ->
          let apply value = case value of
                ObjectLit _ _ -> p { ty = shape value }
                ArrayLit _ _ -> p { ty = shape value }
                _ -> p
          in case pattern of
            Binary _ _ "=" lhs _ -> apply lhs
            _ -> apply pattern
        _, _, _ -> p
      required p = not p.optional && not p.rest
      -- A binding pattern gives a fresh array initializer positional
      -- context. Only nested array patterns give their elements the same
      -- context. An identifier bound to an array keeps its element union.
      initializer scope lhs rhs = case lhs, rhs of
        ArrayLit _ slots, ArrayLit _ values
          | not (A.null slots || A.all isSpread slots || A.any isSpread values)
          , A.length values >= A.length (A.takeWhile (not <<< isSpread) slots) ->
            let item i value =
                  let result = case A.index slots i of
                        Just slot -> initializer scope slot value
                        Nothing -> check scope Assignment (first value) TInfer value
                  in case value of
                    Cast _ _ _ -> result
                    _ -> result { ty = widen result.ty }
                parts = A.mapWithIndex item values
            in { ty: syntheticTuple false (map _.ty parts), errors: A.concatMap _.errors parts }
        ObjectLit _ patternFields, ObjectLit _ valueFields
          | not (A.any (isSpread <<< _.value) patternFields || A.any (isSpread <<< _.value) valueFields)
          , A.any (\p -> case p.value of
              Binary _ _ "=" _ _ -> true
              _ -> false) patternFields ->
            let match p = A.find (\v -> v.name == p.name) valueFields
                step acc p = case p.value, match p of
                  Binary _ _ "=" inner defVal, Just v ->
                    let fromVal = initializer scope inner v.value
                        fromDef = initializer scope inner defVal
                        field = { at: p.at, name: p.name, numeric: p.numeric, kind: NamedKey
                                , optional: true, ty: union [widen fromVal.ty, widen fromDef.ty] }
                    in { fields: A.snoc acc.fields field, errors: acc.errors <> fromVal.errors <> fromDef.errors }
                  Binary _ _ "=" inner defVal, Nothing ->
                    let fromDef = initializer scope inner defVal
                        field = { at: p.at, name: p.name, numeric: p.numeric, kind: NamedKey
                                , optional: true, ty: widen fromDef.ty }
                    in { fields: A.snoc acc.fields field, errors: acc.errors <> fromDef.errors }
                  inner, Just v ->
                    let fromVal = initializer scope inner v.value
                        field = { at: p.at, name: p.name, numeric: p.numeric, kind: NamedKey
                                , optional: false, ty: widen fromVal.ty }
                    in { fields: A.snoc acc.fields field, errors: acc.errors <> fromVal.errors }
                  _, Nothing -> acc
                built = foldl step { fields: [], errors: [] } patternFields
                extra v = not (A.any (\p -> p.name == v.name) patternFields)
                excess = A.filter extra valueFields
                excessIssues = map (\v -> diagnostic v.at 2353 ("Object literal may only specify known properties, and '" <> v.name <> "' does not exist in type '" <> describeType (TObject built.fields) <> "'.")) excess
            in { ty: TObject built.fields, errors: built.errors <> excessIssues }
        _, _ -> check scope Assignment (first rhs) TInfer rhs
      -- Defaults on the individual bindings widen their local values,
      -- not the tuple exposed by a parameter initializer.
      localDefaults scope pattern ty = case pattern, ty of
        ArrayLit _ slots, TTuple info elements ->
          let item i t = case A.index slots i of
                Just (Binary _ _ "=" _ value) ->
                  let fallback = check scope Assignment (first value) TInfer value
                  in union [t, widen fallback.ty]
                Just nested -> localDefaults scope nested t
                _ -> t
          in TTuple info (A.mapWithIndex item elements)
        _, _ -> ty
      step state p = case p.pattern of
        Just (Binary _ _ "=" lhs rhs) ->
          let issues = initializerErrors ps p rhs
              blocked = A.any (\e -> e.code == 2372 || e.code == 2373) issues
              reserve current q = if q.at < p.at then current else
                Scope.bind current q.at "parameter" q.name (if inferred q.ty then TAny else q.ty) true
              localScope = if blocked then foldl reserve state.scope.env ps else state.scope.env
              initial = if inferred p.ty then initializer localScope lhs rhs
                        else check localScope Assignment p.at p.ty rhs
              -- An unannotated parameter can accept a wider initializer
              -- if every contextual argument fits that wider type.
              expand = case A.index raw (A.length state.params) of
                Just written | inferred written.ty && not (inferred p.ty) ->
                  not (assignable env.defs initial.ty p.ty) && assignable env.defs p.ty (widen initial.ty)
                _ -> false
              checked = if expand then check localScope Assignment p.at TInfer rhs else initial
              hidden d = A.any (\e -> e.at == d.at && (e.code == 2372 || e.code == 2373)) issues
              allFreshExpr = case _ of
                Literal _ _ _ -> true
                Unary _ op (Literal _ _ _) -> op == "-" || op == "+"
                Template _ _ -> true
                Identifier _ "undefined" -> true
                Conditional _ _ y n -> allFreshExpr y && allFreshExpr n
                Binary _ _ op l r | op == "||" || op == "??" -> allFreshExpr l && allFreshExpr r
                term@(Identifier _ _) -> case Scope.literalOrigin localScope term of
                  Just FreshLiteral -> true
                  _ -> false
                term@(Member _ _ _) -> case Scope.literalOrigin localScope term of
                  Just FreshLiteral -> true
                  _ -> false
                term@(Index _ _ _) -> case Scope.literalOrigin localScope term of
                  Just FreshLiteral -> true
                  _ -> false
                _ -> false
              widenFreshTy ty = case ty of
                TUnion ts | allFreshExpr rhs -> union (map widen ts)
                _ -> widen ty
              input = if expand || inferred p.ty then widenFreshTy checked.ty else (contextual p (A.length state.params)).ty
              local = if assignable env.defs TUndefined checked.ty then input else case resolve env.defs input of
                TUnion ts -> withoutUndefined (TUnion ts)
                _ -> input
              pattern = case lhs of
                Identifier _ _ -> Nothing
                _ -> Just lhs
              bound = if inferred p.ty then localDefaults localScope lhs local else local
              scope = bind state.scope (p { pattern = pattern, ty = bound, optional = false })
              trailing = not (A.any (\q -> q.at > p.at && required q) ps)
              public = p { pattern = pattern, ty = optional (not trailing) input, optional = trailing }
          in { scope: scope { errors = scope.errors <> issues <> A.filter (not <<< hidden) checked.errors }
             , params: A.snoc state.params public }
        _ -> let parameter = contextual p (A.length state.params)
             in { scope: bind state.scope parameter, params: A.snoc state.params (publicShape parameter) }
  in if A.any defaulted ps then foldl step {scope: start, params: []} ps
     else let inputs = A.mapWithIndex (flip contextual) ps
          in { scope: foldl bind start inputs, params: map publicShape inputs }
