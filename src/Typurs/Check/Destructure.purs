module Typurs.Check.Destructure (destructure, contextualParameter, assignment, shorthand, related, unpack) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.Common (joinWith)
import Typurs.Check.Relation (Use(..), mismatch)
import Typurs.Check.Scope (Context, Scope, Typed, aliasTag, assignedType, beforeDeclaration, guarded, invalid, ok, refined, variable)
import Typurs.Check.Spread (isSpread, copiedFields, withoutUndefined)
import Typurs.Check.Generators as Generators
import Typurs.Check.Operators as Ops
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Pattern (bindings)
import Typurs.Syntax (syntheticTuple, Diagnostic, Property, Expr(..), FieldKind(..), Type(..))

type Check = Context -> Use -> Int -> Type -> Expr -> Typed

-- A const binding or a parameter that is never written stays tied to
-- its source constituent.
-- Defaults and rest elements can produce independent values.
related :: Set.Set String -> Context -> Expr -> Type -> Context
related writes env pattern source = case resolve env.defs source of
  TUnion arms ->
    let column key (Identifier at name) | not (Set.member name writes) =
          let types = A.mapMaybe (\arm -> project (apparent env.defs) (apparent env.defs arm) key) arms
          in if A.length types == A.length arms then Just { at, name, types } else Nothing
        column _ _ = Nothing
        columns = case pattern of
          ObjectLit _ ps -> A.mapMaybe (\p -> column (TLiteral (show p.name) TString) p.value) ps
          ArrayLit _ xs -> A.catMaybes (A.mapWithIndex (\i -> column (TLiteral (show i) TNumber)) xs)
          _ -> []
        literal t = case resolve env.defs t of
          TLiteral _ _ -> true
          TEnumMember _ _ _ _ -> true
          TUnion parts -> not (A.null parts) && A.all literal parts
          _ -> false
        add acc tag = if A.all literal tag.types then Map.insert tag.name { tag, siblings: columns } acc else acc
    in if A.length columns < 2 then env else env { correlations = foldl add env.correlations columns }
  _ -> env

-- The initializer is checked as one expression. Then walk the pattern
-- left to right, binding each name before checking later defaults.
destructure :: Check -> Context -> String -> Expr -> Type -> Expr -> Scope
destructure check env storage pattern annotation value =
  let names = bindings pattern
      at = first pattern
      pending = case names of
        [one] -> env { initializing = one.at }
        _ -> env
      source = case value of
        Missing _ | storage == "parameter" -> ok (if inferred annotation then TAny else annotation)
        Missing _ ->
          let implicit b = diagnostic b.at 7031 ("Binding element '" <> b.name <> "' implicitly has an 'any' type.")
              required = if A.elem storage ["ambient", "ambient-let", "ambient-var"] then []
                         else [diagnostic at 1182 "A destructuring declaration must have an initializer."]
          in { ty: TAny, errors: required
                 <> (if inferred annotation then map implicit names else []) }
        _ -> check pending Assignment at annotation value
      annotated = not (inferred annotation)
      linked = if storage == "const" && A.length names > 1 then related Set.empty env pattern (if annotated then annotation else source.ty) else env
      initial = { env: linked, errors: typeErrors env.defs annotation <> source.errors }
      bind ctx (Identifier pos name) ty =
        let actual = if storage == "const" || storage == "ambient" || storage == "parameter" then ty else widen ty
        in variable ctx pos storage name actual true
      bind ctx _ _ = { env: ctx, errors: [] }
      link ctx prop = case prop.value of
        Identifier site _ -> aliasTag ctx site (Member site value prop.name)
        _ -> ctx
  in if annotated then unpack check bind initial pattern annotation annotation (Missing at) false
     else
       let result = unpack check bind initial pattern annotation source.ty value false
       in case pattern of
         ObjectLit _ ps | storage == "const" && A.null result.errors ->
           result { env = foldl link result.env ps }
         _ -> result

-- A contextual input supplies the source shape of the pattern. Unlike
-- a written annotation, it does not constrain a binding's own default.
contextualParameter :: Check -> Context -> Expr -> Type -> Scope
contextualParameter check env pattern source =
  let bind ctx (Identifier at name) ty = variable ctx at "parameter" name ty true
      bind ctx _ _ = { env: ctx, errors: [] }
  in unpack check bind { env, errors: [] } pattern TInfer source (Missing (first pattern)) false

-- A bare identifier in a shorthand property has a more specific
-- diagnostic than the same identifier in an explicit value expression.
shorthand :: Property -> Array Diagnostic -> Array Diagnostic
shorthand _ [] = []
shorthand p errors =
  let issue d at name = if d.code == 2304 && d.at == at then diagnostic at 18004
        ("No value exists in scope for the shorthand property '" <> name <> "'. Either declare one or provide an initializer.")
        else d
      rewrite d = case p.value of
        Identifier at name | at == p.at -> issue d at name
        Binary _ _ "=" (Identifier at name) rhs | at == p.at -> case rhs of
          Identifier pos key -> issue (issue d at name) pos key
          _ -> issue d at name
        _ -> d
  in map rewrite errors

-- TypeScript checks references in defaults against the flow before the
-- assignment, even when an earlier target gets a value first at runtime.
-- Each fallback must fit the target independently of the source type.
assignment :: Check -> (Context -> Expr -> Typed) -> Context -> Expr -> Expr -> { env :: Context, result :: Typed }
assignment check writable env pattern value =
  let source = check env Assignment (first value) TInfer value
      write ctx lhs ty fallback =
        let dest = writable env lhs
            pos = first lhs
            initial = case fallback of
              Nothing -> ok TNever
              Just rhs -> check env Assignment pos dest.ty rhs
            errors = dest.errors <> initial.errors <> mismatch ctx.defs Assignment pos ty dest.ty
            result = { ty: union [ty, initial.ty], errors }
            next = case lhs of
              Identifier at name | Just b <- Map.lookup name ctx.values, not (beforeDeclaration ctx at b) ->
                refined ctx name (b { assigned = true, ty = assignedType ctx.defs b.declared result })
              _ -> ctx
        in { env: next, errors }
      state = unpackWith check write true { env, errors: source.errors } pattern TInfer source.ty value false
  in { env: state.env, result: source { errors = state.errors } }

-- Iteration already has the source type, without a separate initializer.
-- Reuse the same tuple projection, rest handling and left-to-right default
-- evaluation for declarations and assignments to existing targets.
unpack :: Check -> (Context -> Expr -> Type -> Scope) -> Scope -> Expr -> Type -> Type -> Expr -> Boolean -> Scope
unpack check bind = unpackWith check (\ctx lhs ty _ -> bind ctx lhs ty) false

unpackWith :: Check -> (Context -> Expr -> Type -> Maybe Expr -> Scope) -> Boolean -> Scope -> Expr -> Type -> Type -> Expr -> Boolean -> Scope
unpackWith check bind assigning initial pattern annotation sourceTy value freshElement = visit initial pattern sourceTy value
  where
  defs = initial.env.defs
  infer ctx e = check ctx Assignment (first e) TInfer e
  note state issue = state { errors = A.snoc state.errors issue }
  restPosition state x i count = if i + 1 == count then state else
    note state (diagnostic (first x) 2462 "A rest element must be last in a destructuring pattern.")
  defaulted (Binary _ _ "=" _ _) = true
  defaulted _ = false

  simpleDefault (Binary _ _ "=" lhs _) = simple lhs
  simpleDefault _ = false
  simple (ObjectLit _ _) = false
  simple (ArrayLit _ _) = false
  simple _ = true
  write state target ty fallback =
    let result = bind state.env target ty fallback
    in result { errors = state.errors <> result.errors }

  -- Nested patterns evaluate their fallback before computing a key.
  -- Publish writes from unconditional subexpressions in evaluation
  -- order, without traversing callbacks or conditional branches.
  effects ctx expr = case expr of
    Cast _ inner _ -> effects ctx inner
    ArrayLit _ xs -> foldl effects ctx xs
    ObjectLit _ ps -> foldl (\acc p -> effects (foldl effects acc p.keyExpr) p.value) ctx ps
    Binary _ _ "," a b -> effects (effects ctx a) b
    Binary _ _ "=" (Identifier at name) _ | Just b <- Map.lookup name ctx.values
      , not (beforeDeclaration ctx at b), actual <- infer ctx expr, A.null actual.errors ->
        refined ctx name (b { assigned = true, ty = assignedType defs b.declared actual })
    _ -> ctx

  visit :: Scope -> Expr -> Type -> Expr -> Scope
  visit state target ty source = case target of
    Binary _ _ "=" lhs rhs | assigning && simple lhs ->
      write state lhs (withoutUndefined (resolve defs ty)) (Just rhs)
    Binary _ _ "=" lhs rhs ->
      let present = withoutUndefined (resolve defs ty)
          expected = case rhs of
            _ | inferred annotation -> TInfer
            ArrayLit _ _ -> present
            ObjectLit _ _ -> present
            _ -> ty
          fallback = check (state.env { initializing = first lhs }) Assignment (first lhs) expected rhs
          t = if inferred annotation then union [present, fallback.ty]
              else case fallback.ty of
                TUndefined -> ty
                _ -> present
          next = if assigning && A.null fallback.errors then effects state.env rhs else state.env
      in visit { env: next, errors: state.errors <> fallback.errors } lhs t source
    ObjectLit _ props ->
      let names = map _.name (A.filter (not <<< isSpread <<< _.value) props)
          fresh = freshElement && first pattern == first target || case source of
            ObjectLit _ _ -> true
            _ -> false
          extra = case source of
            ObjectLit _ values | not (A.null props) && not (A.any (isSpread <<< _.value) props) ->
              case A.find (\p -> not (isSpread p.value || A.elem p.name names)) values of
                Just p -> note state (diagnostic p.at 2353 ("Object literal may only specify known properties, and '" <>
                  p.name <> "' does not exist in type '{ " <> joinWith " " (map (\n -> n <> ": any;") names) <> " }'."))
                Nothing -> state
            _ -> state
          member before pair =
            let original = pair.prop
                expr = case original.computed of
                  TQuery at name path -> Just (foldl (Member at) (Identifier at name) path)
                  _ -> original.keyExpr
                computed = map (infer before.env) expr
                keyed = case expr, computed of
                  Just e, Just result ->
                    { env: if A.null result.errors then effects before.env e else before.env
                    , errors: before.errors <> result.errors }
                  _, _ -> before
                key = case computed of
                  Just result -> apparent defs result.ty
                  _ -> TLiteral (show original.name) TString
                p = case key of
                  TLiteral raw _ -> original { name = unquote raw }
                  _ -> original
                -- Projecting the field type alone bypasses class visibility.
                -- Use the ordinary member check for restricted properties.
                restricted t = case apparent defs t of
                  TObject fs | Just {kind: ClassProperty _ visibility _} <- fieldNamed p.name fs ->
                    visibility == "private" || visibility == "protected"
                  TUnion arms -> A.any restricted arms
                  _ -> false
                acc = if restricted ty then
                    let access = Ops.member keyed.env false p.at source ty p.name
                    in keyed { errors = keyed.errors <> access.errors }
                  else keyed
                child = case source of
                  ObjectLit _ values | assigning && A.any (isSpread <<< _.value) values -> Missing p.at
                  ObjectLit _ values -> case A.find (\q -> q.name == p.name && not (isSpread q.value)) values of
                    Just q -> q.value
                    Nothing -> Missing p.at
                  _ -> Missing p.at
            in case p.value of
              Spread _ lhs ->
                let result = if isAny ty then ok TAny else case copiedFields initial.env source ty of
                      Just fs -> ok (TObject (A.filter (\f -> not (isNamed f && A.elem f.name names)) fs))
                      Nothing -> invalid (diagnostic (first lhs) 2700 "Rest types may only be created from object types.")
                    next = restPosition acc (if assigning then p.value else lhs) pair.i (A.length props)
                in visit (next { errors = next.errors <> result.errors }) lhs result.ty (Missing p.at)
              lhs ->
                let get t = project (apparent defs) (widen (apparent defs t)) key
                    -- An array of fresh object literals gains optional properties
                    -- for keys present on only some of its elements.
                    projected = case get ty of
                      Nothing | freshElement && fresh, TUnion parts <- apparent defs ty
                              , fields <- A.mapMaybe get parts, not (A.null fields) -> Just (union (A.cons TUndefined fields))
                      -- An absent key in a fresh object accepts the default
                      -- but provides no evidence to narrow a declared union.
                      Nothing | fresh && defaulted lhs, TObject _ <- apparent defs ty ->
                        Just (if assigning && simpleDefault lhs then TAny else TUndefined)
                      other -> other
                    read scope t =
                      let result = visit (scope { errors = [] }) lhs t child
                      in result { errors = scope.errors <> if assigning then shorthand p result.errors else result.errors }
                in case projected of
                  -- Direct assignment to a literal union contextually
                  -- types the source property before object widening.
                  Just t | assigning, Literal _ _ _ <- child -> read acc (infer initial.env child).ty
                  Just t -> read acc (guarded initial.env (Member p.at source p.name) (ok t)).ty
                  Nothing ->
                    let missing = diagnostic p.at 2339 ("Property '" <> p.name <> "' does not exist on type '" <> render ty <> "'.")
                        -- A failed projection has no declaration type to compare.
                        next = read (acc { errors = [] }) TAny
                        derived d = d.code == 2403 && d.at == first lhs
                    in next { errors = A.snoc acc.errors missing <> A.filter (not <<< derived) next.errors }
      in foldl member extra (A.mapWithIndex (\i prop -> { i, prop }) props)
    ArrayLit at slots ->
      let element = Generators.consuming state.env.defs false 2765 at ty
          start = state { errors = state.errors <> element.errors }
          -- A fresh array matched against a pattern supplies positional
          -- evidence. A stored array supplies only its element type.
          resolved = apparent defs ty
          tuple = case resolved, source of
            TTuple _ ts, _ -> Just (map (\t -> { ty: t, value: Missing at }) ts)
            _, ArrayLit _ xs | not (A.any isSpread xs) ->
              let actual x = (infer state.env x).ty
              in Just (map (\x -> { ty: if assigning then actual x else widen (actual x), value: x }) xs)
            _, _ -> Nothing
          -- Project a union of tuples by position. Its iterator's
          -- element type mixes unrelated slots, losing the tag literals.
          indexed i arm = case apparent defs arm of
            TTuple _ ts -> tupleAt initial.env.noUncheckedIndexedAccess ts i
            TArray t -> Just (optional initial.env.noUncheckedIndexedAccess t)
            TReadonlyArray t -> Just (optional initial.env.noUncheckedIndexedAccess t)
            _ -> Nothing
          positional arm = case apparent defs arm of
            TTuple _ _ -> true
            TArray _ -> true
            TReadonlyArray _ -> true
            _ -> false
          stored i = case resolved of
            TUnion arms | A.all positional arms ->
              let parts = A.mapMaybe (indexed i) arms
              in if A.null parts then Nothing
                 else Just (optional (A.length parts < A.length arms) (union parts))
            _ -> Just (optional initial.env.noUncheckedIndexedAccess element.ty)
          part acc pair =
            let i = pair.i
                absent = Missing at
                read t child = visit acc pair.slot t child
            in case pair.slot of
              Missing _ -> acc
              Spread _ (Binary _ pos "=" _ _) | assigning ->
                note acc (diagnostic (pos - 1) 1186 "A rest element cannot have an initializer.")
              Spread _ lhs ->
                let rest = case tuple of
                      Just xs ->
                        let ts = map _.ty xs
                        in case A.findIndex restSlot ts of
                          Just pos | i >= pos && pos == A.length ts - 1 -> TArray (tupleElement (A.drop pos ts))
                          _ -> syntheticTuple false (A.drop i ts)
                      -- Remove the fixed prefix from every tuple before
                      -- combining the rest. The full iterator includes its tag.
                      Nothing | TUnion arms <- resolved ->
                        let tail arm = case apparent defs arm of
                              TTuple _ ts -> case A.findIndex restSlot ts of
                                Just pos | i >= pos -> TArray (tupleElement (A.drop pos ts))
                                _ -> syntheticTuple false (A.drop i ts)
                              TReadonlyArray t -> TArray t
                              t@(TArray _) -> t
                              _ -> TArray element.ty
                        in union (map tail arms)
                      Nothing -> TArray element.ty
                in visit (restPosition acc (if assigning then pair.slot else lhs) i (A.length slots)) lhs rest absent
              _ -> case tuple of
                Nothing -> case stored i of
                  Just t -> read t absent
                  Nothing | defaulted pair.slot -> read TUndefined absent
                  Nothing ->
                    let msg = "Property '" <> show i <> "' does not exist on type '" <> render ty <> "'."
                    in visit (note acc (diagnostic (first pair.slot) 2339 msg)) pair.slot TAny absent
                Just xs -> case tupleAt initial.env.noUncheckedIndexedAccess (map _.ty xs) i of
                  Just x -> read x (fromMaybe absent (map _.value (A.index xs i)))
                  Nothing | defaulted pair.slot -> read TUndefined absent
                  Nothing ->
                    let msg = "Tuple type '[" <> joinWith ", " (map (render <<< _.ty) xs) <> "]' of length '" <>
                          show (A.length xs) <> "' has no element at index '" <> show i <> "'."
                    in visit (note acc (diagnostic (first pair.slot) 2493 msg)) pair.slot TUndefined absent
      in foldl part start (A.mapWithIndex (\i slot -> { i, slot }) slots)
    _ -> write state target ty Nothing
