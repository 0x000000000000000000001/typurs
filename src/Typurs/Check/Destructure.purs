module Typurs.Check.Destructure (destructure, destructureWithSource, contextualParameter, assignment, shorthand, related, unpack) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.String.Common (joinWith)
import Typurs.Check.Relation (Use(..), fieldsOf, mismatch, assignable)
import Typurs.Check.Scope (findValue, putValue, Context, Scope, Typed, aliasTag, assignedType, beforeDeclaration, guarded, invalid, ok, refined, variable)
import Typurs.Check.Spread (isSpread, copiedFields, deferredSpread, withoutUndefined)
import Typurs.Check.Generators as Generators
import Typurs.Check.Operators as Ops
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors, typeErrorsNoSuggest, indexedErrors)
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
          let readArm arm = case project (apparent env.defs) (apparent env.defs arm) key of
                Just t -> Just t
                Nothing -> case fieldsOf env.defs arm of
                  Just _ -> Just TUndefined
                  Nothing -> Nothing
              types = A.mapMaybe readArm arms
          in if A.length types == A.length arms && not (A.all (sameType TUndefined) types)
             then Just { at, name, types } else Nothing
        column _ _ = Nothing
        columns = case pattern of
          ObjectLit _ ps -> A.mapMaybe (\p -> column (TLiteral (show p.name) TString) p.value) ps
          ArrayLit _ xs -> A.catMaybes (A.mapWithIndex (\i -> column (TLiteral (show i) TNumber)) xs)
          _ -> []
        unitType t = case resolve env.defs t of
          TLiteral _ _ -> true
          TEnumMember _ _ _ _ -> true
          TUnique _ _ -> true
          TNull -> true
          TUndefined -> true
          TVoid -> true
          TBoolean -> true
          _ -> false
        literal t = case resolve env.defs t of
          TUnion parts -> not (A.null parts) && A.all unitType parts
          TTemplate _ _ -> true
          _ -> unitType t
        generic d t
          | d > 16 = true
          | otherwise = case resolve env.defs t of
              TNamed _ n [] | Just (Parameter _) <- lookupDef n env.defs -> true
              TIndexed _ _ _ -> true
              TConditional _ _ _ _ _ -> true
              TKeyOf _ -> true
              TUnion parts -> A.any (generic (d + 1)) parts
              _ -> false
        isDiscriminant tag = case A.find literal tag.types of
          Just firstTag -> not (A.any (generic 0) tag.types) && A.any (not <<< sameType firstTag) tag.types
          Nothing -> false
        tagged = A.filter isDiscriminant columns
    in if A.length columns < 2 || A.null tagged then env
       else env { cold = env.cold { correlations = foldl (\acc tag -> Map.insert tag.name { tag, siblings: columns } acc) env.cold.correlations tagged } }
  _ -> env

-- Binding defaults can supply the inputs of a callback. They impose
-- no assignment check on an initializer whose value may differ.
bindingInputs :: Context -> Expr -> Type
bindingInputs env = case _ of
  ObjectLit _ props ->
    let field p = { at: p.at, name: p.name, numeric: p.numeric, kind: NamedKey
                  , optional: false, ty: bindingInputs env p.value }
        fields = A.filter (not <<< inferred <<< _.ty) (map field props)
    in if A.null fields then TInfer else TObject fields
  Binary _ _ "=" _ (Arrow _ [] ps _ _ _) | A.all (not <<< inferred <<< _.ty) ps -> TFunction [] ps TInfer
  Binary _ _ "=" _ (Identifier _ name) | Just b <- findValue name env
    , TFunction [] ps _ <- resolve env.defs b.ty -> TFunction [] ps TInfer
  _ -> TInfer

-- The initializer is checked as one expression. Then walk the pattern
-- left to right, binding each name before checking later defaults.
destructure :: Check -> (Context -> Type -> Expr -> Typed) -> Context -> String -> Expr -> Type -> Expr -> Scope
destructure check inferSource env storage pattern annotation value =
  (destructureWithSource check inferSource env storage pattern annotation value).scope

destructureWithSource :: Check -> (Context -> Type -> Expr -> Typed) -> Context -> String -> Expr -> Type -> Expr -> { scope :: Scope, source :: Typed }
destructureWithSource check inferSource env storage pattern annotation value =
  let names = bindings pattern
      at = first pattern
      pending = case names of
        [one] -> env { initializing = one.at }
        [] -> env
        _ -> env { cold = env.cold { initializingSet = foldl (\acc b -> Set.insert b.at acc) env.cold.initializingSet names } }
      source = case value of
        Missing _ | storage == "parameter" -> ok (if inferred annotation then TAny else annotation)
        Missing _ ->
          let implicit b = diagnostic b.at 7031 ("Binding element '" <> b.name <> "' implicitly has an 'any' type.")
              required = if A.elem storage ["ambient", "ambient-let", "ambient-var"] then []
                         else [diagnostic at 1182 "A destructuring declaration must have an initializer."]
          in { ty: TAny, errors: required
                 <> (if inferred annotation then map implicit names else []) }
        _ | inferred annotation, hint <- bindingInputs pending pattern, not (inferred hint) ->
          inferSource pending hint value
        _ | inferred annotation, ArrayLit _ slots <- pattern
          , not (A.any (\e -> case e of
              Spread _ _ -> true
              _ -> false) slots)
          , (case value of
              Conditional _ _ _ _ -> true
              Binary _ _ op _ _ -> op == "??" || op == "||"
              _ -> false) ->
          check pending Assignment at (syntheticTuple false (map (const TInfer) slots)) value
        _ -> check pending Assignment at annotation value
      annotated = not (inferred annotation)
      linked = if storage == "const" && A.length names > 1 then related Set.empty env pattern (if annotated then annotation else source.ty) else env
      seededEnv = if not annotated && isAny source.ty then
                    let markAny ctx b = case findValue b.name ctx of
                          Just old | old.at == b.at && inferred old.ty ->
                            putValue ctx b.name (old { ty = TAny, declared = TAny })
                          _ -> ctx
                    in foldl markAny linked names
                  else linked
      nullishAnnotation = case pattern of
        ObjectLit _ [] | annotated -> case resolve env.defs annotation of
          TNull -> true
          TUndefined -> true
          _ -> false
        _ -> false
      sourceErrors = if nullishAnnotation
                     then A.filter (\d -> not (d.code == 2322 && d.at == at)) source.errors
                     else source.errors
      annErrors = if env.cold.suppressSuggestions then typeErrorsNoSuggest env.defs annotation else typeErrors env.defs annotation
      initial = { env: seededEnv, errors: annErrors <> sourceErrors }
      bind ctx (Identifier pos name) ty =
        let actual = if storage == "const" || storage == "ambient" || storage == "parameter" then ty else widen ty
        in variable ctx pos storage name actual true
      bind ctx _ _ = { env: ctx, errors: [] }
      link ctx prop = case prop.value of
        Identifier site _ -> aliasTag ctx site (Member site value prop.name)
        _ -> ctx
  in { scope: if annotated then unpack check bind initial pattern annotation annotation (Missing at) false
       else
         let result = unpack check bind initial pattern annotation source.ty value false
         in case pattern of
           ObjectLit _ ps | storage == "const" && A.null result.errors ->
             result { env = foldl link result.env ps }
           _ -> result
     , source }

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
assignment :: Check -> (Context -> Type -> Expr -> Typed) -> (Context -> Expr -> Typed) -> Context -> Expr -> Expr -> { env :: Context, result :: Typed }
assignment check inferSource writable env pattern value =
  let isSpreadExpr = case _ of
        Spread _ _ -> true
        _ -> false
      targetOf = case _ of
        ObjectLit _ ps | not (A.any (\p -> isSpreadExpr p.value) ps)
          , not (A.any (\p -> isJust p.keyExpr || not (inferred p.computed)) ps) ->
            let mkField p =
                  let inner = case p.value of
                        Binary _ _ "=" lhs _ -> lhs
                        other -> other
                  in { at: p.at, numeric: false, kind: NamedKey, name: p.name, optional: false, ty: targetOf inner }
            in TObject (map mkField ps)
        ObjectLit _ _ -> TInfer
        ArrayLit _ xs | not (A.any isSpreadExpr xs) ->
          let mkSlot x =
                let inner = case x of
                      Binary _ _ "=" lhs _ -> lhs
                      other -> other
                in targetOf inner
          in syntheticTuple true (map mkSlot xs)
        ArrayLit _ _ -> TInfer
        expr ->
          let w = writable env expr
          in if A.null w.errors && not (isAny w.ty) then w.ty else TInfer
      hasHint = case _ of
        TObject fs -> A.any (hasHint <<< _.ty) fs
        TTuple _ xs -> A.any (hasHint <<< slotType) xs
        t -> not (inferred t)
      hint = case value, pattern of
        ObjectLit _ _, _ -> TInfer
        _, ObjectLit _ _ -> let t = targetOf pattern in if hasHint t then t else TInfer
        _, ArrayLit _ _ -> let t = targetOf pattern in if hasHint t then t else TInfer
        _, _ -> TInfer
      source = if inferred hint then check env Assignment (first value) TInfer value
               else inferSource env hint value
      write ctx lhs ty fallback =
        let dest = writable env lhs
            pos = first lhs
            initial = case fallback of
              Nothing -> ok TNever
              Just rhs -> check env Assignment pos dest.ty rhs
            errors = dest.errors <> initial.errors <> mismatch ctx.defs Assignment pos ty dest.ty
            result = { ty: union [ty, initial.ty], errors }
            next = case lhs of
              Identifier at name | Just b <- findValue name ctx, not (beforeDeclaration ctx at b) ->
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
    Binary _ _ "=" (Identifier at name) _ | Just b <- findValue name ctx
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
          t = if inferred annotation then
                if assignable defs fallback.ty present then present
                else union [present, fallback.ty]
              else case fallback.ty of
                TUndefined -> ty
                _ -> present
          next = if assigning && A.null fallback.errors then effects state.env rhs else state.env
      in visit { env: next, errors: state.errors <> fallback.errors } lhs t source
    ObjectLit objAt props ->
      let nullabilityError = if not (A.null props) then [] else case resolve defs ty of
            TNull -> [diagnostic objAt 2531 "Object is possibly 'null'."]
            TUndefined -> [diagnostic objAt 2532 "Object is possibly 'undefined'."]
            TUnion parts ->
              let hasNull = A.any (\p -> case resolve defs p of
                    TNull -> true
                    _ -> false) parts
                  hasUndef = A.any (\p -> case resolve defs p of
                    TUndefined -> true
                    _ -> false) parts
              in if hasNull && hasUndef then [diagnostic objAt 2533 "Object is possibly 'null' or 'undefined'."]
                 else if hasNull then [diagnostic objAt 2531 "Object is possibly 'null'."]
                 else if hasUndef then [diagnostic objAt 2532 "Object is possibly 'undefined'."]
                 else []
            _ -> []
          fixed p = case p.keyExpr, p.computed of
            Just (Identifier _ name), _ -> local name
            Just (Literal _ raw _), _ -> Just (unquote raw)
            Just _, _ -> Nothing
            _, TQuery _ name [] -> local name
            _, TQuery _ _ _ -> Nothing
            _, _ -> Just p.name
          local name = case findValue name state.env of
            Just b | TLiteral raw _ <- apparent defs b.ty -> Just (unquote raw)
            _ -> Nothing
          names = A.mapMaybe fixed (A.filter (not <<< isSpread <<< _.value) props)
          fresh = freshElement && first pattern == first target || case source of
            ObjectLit _ _ -> true
            _ -> false
          extra = case source of
            ObjectLit _ values | not (A.null props) && A.length names == A.length props ->
              case A.find (\p -> not (isSpread p.value || A.elem p.name names)) values of
                Just p -> note state (diagnostic p.at 2353 ("Object literal may only specify known properties, and '" <>
                  p.name <> "' does not exist in type '{ " <> joinWith " " (map (\n -> n <> ": any;") names) <> " }'."))
                Nothing -> state
            _ -> state
          -- A generic rest binding excludes key types, even when the
          -- corresponding property names are only known to the caller.
          excluded p = case p.keyExpr of
            Just (Identifier _ name) | Just b <- findValue name state.env -> Just b.ty
            _ -> map (\name -> TLiteral (show name) TString) (fixed p)
          -- Failed property and rest projections have no declaration
          -- type to compare against an earlier binding of the same name.
          recover lhs prior errors result =
            let derived d = d.code == 2403 && d.at == first lhs
            in result { errors = prior <> errors <> A.filter (not <<< derived) result.errors }
          member before pair =
            let original = pair.prop
                expr = case original.computed of
                  TLiteral raw base -> Just (Literal (original.at + 1) raw base)
                  TQuery at name path -> Just (foldl (Member at) (Identifier at name) path)
                  _ -> original.keyExpr
                computed = map (infer before.env) expr
                keyed = case expr, computed of
                  Just e, Just result ->
                    { env: if A.null result.errors then effects before.env e else before.env
                    , errors: before.errors <> result.errors <>
                        if assignable defs result.ty (TUnion [TString, TNumber, TSymbol]) then []
                        else [diagnostic original.at 2464 "A computed property name must be of type 'string', 'number', 'symbol', or 'any'."] }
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
              -- Only object rest has this diagnostic. Other targets,
              -- including array rest, follow ordinary assignment rules.
              Spread _ lhs@(Chain _ _ _) | assigning ->
                let checked = restPosition acc p.value pair.i (A.length props)
                    read = infer checked.env lhs
                    err = diagnostic (first lhs) 2778 "The target of an object rest assignment may not be an optional property access."
                in checked { errors = checked.errors <> A.snoc read.errors err }
              Spread _ lhs ->
                let stripRest fs = TObject (A.filter (\f -> not (isNamed f && A.elem f.name names)) fs)
                    flattenInter d t
                      | d >= 8 = [t]
                      | otherwise = case resolve defs t of
                          TIntersection ps -> A.concatMap (flattenInter (d + 1)) ps
                          other -> [other]
                    unionArms t = case resolve defs t of
                      TUnion arms -> Just arms
                      TIntersection _ ->
                        let parts = flattenInter 0 t
                            isUnion = case _ of
                              TUnion _ -> true
                              _ -> false
                        in case A.findIndex isUnion parts of
                          Just idx | Just (TUnion arms) <- A.index parts idx, A.length arms <= 32 ->
                            let others = A.take idx parts <> A.drop (idx + 1) parts
                            in Just (map (\arm -> TIntersection (A.snoc others arm)) arms)
                          _ -> Nothing
                      _ -> Nothing
                    unionRest arms =
                      let nonNull = A.filter (\a -> case apparent defs a of
                            TNull -> false
                            TUndefined -> false
                            _ -> true) arms
                          armFields a = map stripRest (copiedFields initial.env source a)
                          mapped = A.mapMaybe armFields nonNull
                      in if not (A.null nonNull) && A.length mapped == A.length nonNull
                         then Just (union mapped) else Nothing
                    result = if isAny ty then ok TAny else case unionArms ty of
                      Just arms | Just distributed <- unionRest arms -> ok distributed
                      _ -> case copiedFields initial.env source ty of
                        -- The constraint need not list all keys supplied
                        -- by the caller. Keep the symbolic remainder when
                        -- omitting keys describes the copy exactly. A class
                        -- can also lose methods and non-public members.
                        copied | TNamed _ name [] <- ty, Just (Parameter _) <- lookupDef name defs
                               , isBuiltinDef defs "Omit"
                               , (case copied, apparent defs ty of
                                   Just own, TObject all -> A.length own == A.length all
                                   Nothing, _ -> deferredSpread defs ty
                                   _, _ -> false)
                               , keys <- A.mapMaybe excluded (A.take pair.i props), A.length keys == pair.i ->
                          let arg t = { at: p.at, ty: t }
                          in ok (TNamed p.at "Omit" [arg ty, arg (union keys)])
                        Just fs -> ok (stripRest fs)
                        Nothing | deferredSpread defs ty ->
                          let arg t = { at: p.at, ty: t }
                              keys = A.mapMaybe excluded (A.take pair.i props)
                          in ok (if A.null keys || memberDef "Omit" defs then ty else TNamed p.at "Omit" [arg ty, arg (union keys)])
                        Nothing -> invalid (diagnostic (first lhs) 2700 "Rest types may only be created from object types.")
                    next = restPosition acc (if assigning then p.value else lhs) pair.i (A.length props)
                    bind scope = visit scope lhs result.ty (Missing p.at)
                in if A.null result.errors then bind next
                   else recover lhs next.errors result.errors (bind (next { errors = [] }))
              lhs ->
                let get t = project (apparent defs) (widen (apparent defs t)) key
                    -- An array of fresh object literals gains optional properties
                    -- for keys present on only some of its elements.
                    projected = case get ty of
                      Nothing | Just entry <- computed, isKeyOf defs ty entry.ty ->
                        Just (TIndexed (p.at + 1) ty entry.ty)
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
                  _ | TBigInt <- p.computed ->
                    let error = diagnostic p.at 2538 "Type 'bigint' cannot be used as an index type."
                    in read (acc { errors = A.snoc acc.errors error }) TAny
                  Just t | assigning, Literal _ _ _ <- child -> read acc (infer initial.env child).ty
                  Just t -> read acc (guarded initial.env (Member p.at source p.name) (ok t)).ty
                  -- Numeric object keys project tuple positions too.
                  -- An absent element is undefined for the binding's default.
                  Nothing | TTuple _ slots <- resolve defs ty
                    , site <- case expr of
                        Just _ -> p.at + 1
                        _ -> p.at
                    , Just err <- tupleIndexError site ty slots key ->
                      read (if defaulted lhs then acc else note acc err) TUndefined
                  Nothing ->
                    let missing = case expr of
                          Just _ | isAny key -> [diagnostic (p.at + 1) 2538 "Type 'any' cannot be used as an index type."]
                          Just _ -> indexedErrors defs (p.at + 1) ty key
                          _ -> [diagnostic p.at 2339 ("Property '" <> p.name <> "' does not exist on type '" <> render ty <> "'.")]
                    in recover lhs acc.errors missing (read (acc { errors = [] }) TAny)
      in if A.null props then state { errors = state.errors <> nullabilityError }
         else foldl member extra (A.mapWithIndex (\i prop -> { i, prop }) props)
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
            TTuple _ ts -> tupleAt initial.env.cold.noUncheckedIndexedAccess ts i
            TArray t -> Just (optional initial.env.cold.noUncheckedIndexedAccess t)
            TReadonlyArray t -> Just (optional initial.env.cold.noUncheckedIndexedAccess t)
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
            _ -> Just (optional initial.env.cold.noUncheckedIndexedAccess element.ty)
          part acc pair =
            let i = pair.i
                absent = Missing at
                read t child = visit acc pair.slot t child
            in case pair.slot of
              Missing _ -> acc
              Spread _ (Binary _ pos "=" _ _) | assigning ->
                note acc (diagnostic (pos - 1) 1186 "A rest element cannot have an initializer.")
              Spread _ lhs ->
                let objectTarget (ObjectLit _ _) = true
                    objectTarget (Binary _ _ "=" left _) = objectTarget left
                    objectTarget _ = false
                    rest = case tuple, resolved of
                      Just xs, TTuple _ _ ->
                        let ts = map _.ty xs
                        in case A.findIndex restSlot ts of
                          Just pos | i >= pos && pos == A.length ts - 1 -> TArray (tupleElement (A.drop pos ts))
                          _ -> syntheticTuple false (A.drop i ts)
                      Just xs, _ | objectTarget lhs -> TArray (union (map (widen <<< _.ty) (A.drop i xs)))
                      Just xs, _ -> syntheticTuple false (map _.ty (A.drop i xs))
                      -- Remove the fixed prefix from every tuple before
                      -- combining the rest. The full iterator includes its tag.
                      Nothing, TUnion arms ->
                        let tail arm = case apparent defs arm of
                              TTuple _ ts -> case A.findIndex restSlot ts of
                                Just pos | i >= pos -> TArray (tupleElement (A.drop pos ts))
                                _ -> syntheticTuple false (A.drop i ts)
                              TReadonlyArray t -> TArray t
                              t@(TArray _) -> t
                              _ -> TArray element.ty
                        in union (map tail arms)
                      Nothing, _ -> TArray element.ty
                in visit (restPosition acc (if assigning then pair.slot else lhs) i (A.length slots)) lhs rest absent
              _ -> case tuple of
                Nothing -> case stored i of
                  Just t -> read t absent
                  Nothing | defaulted pair.slot -> read TUndefined absent
                  Nothing ->
                    let msg = "Property '" <> show i <> "' does not exist on type '" <> render ty <> "'."
                    in visit (note acc (diagnostic (first pair.slot) 2339 msg)) pair.slot TAny absent
                Just xs -> case tupleAt initial.env.cold.noUncheckedIndexedAccess (map _.ty xs) i of
                  Just x -> read x (fromMaybe absent (map _.value (A.index xs i)))
                  Nothing | defaulted pair.slot -> read TUndefined absent
                  Nothing ->
                    let msg = "Tuple type '[" <> joinWith ", " (map (render <<< _.ty) xs) <> "]' of length '" <>
                          show (A.length xs) <> "' has no element at index '" <> show i <> "'."
                    in visit (note acc (diagnostic (first pair.slot) 2493 msg)) pair.slot TUndefined absent
      in foldl part start (A.mapWithIndex (\i slot -> { i, slot }) slots)
    _ -> write state target ty Nothing
