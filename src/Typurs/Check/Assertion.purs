module Typurs.Check.Assertion (constant, constantWith, writable, deletable) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Typurs.Check.AccessorCycles as AccessorCycles
import Typurs.Check.ObjectKeys as ObjectKeys
import Typurs.Check.Mapped as Mapped
import Typurs.Check.Operators as Ops
import Typurs.Check.PropertySuggestion as Suggest
import Typurs.Check.ObjectMembers as ObjectMembers
import Typurs.Check.Interpolation as Interpolation
import Typurs.Check.Qualified as Qualified
import Typurs.Check.Relation (fieldsOf, fieldsOfMember)
import Typurs.Check.Scope (findValue, Context, Typed, narrowBy, ok)
import Typurs.Check.Spread (iterable, isSpread, objectLiteral)
import Typurs.Check.Types
import Typurs.Syntax (Expr(..), FieldKind(..), Type(..))

-- Const context descends through the syntax of a literal. It never makes
-- an existing value referenced from that literal deeply immutable.
-- A mutable array or tuple contextual type still permits a mutable array
-- literal inside a const assertion without relaxing readonly properties.
constant :: Context -> (Context -> Expr -> Typed) -> Int -> Expr -> Typed
constant env = constantWith env TInfer

constantWith :: Context -> Type -> (Context -> Expr -> Typed) -> Int -> Expr -> Typed
constantWith env contextualTarget evaluate at expr =
  let result = visit contextualTarget expr
      valid = case expr of
        Literal _ _ TString -> true
        Literal _ _ TNumber -> true
        Literal _ _ TBigInt -> true
        Unary _ "-" (Literal _ _ TBigInt) -> true
        Literal _ _ TBoolean -> true
        Template _ _ -> true
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Unary _ op (Literal _ _ TNumber) -> op == "-" || op == "+"
        Member _ _ _ -> enum
        Index _ _ _ -> enum
        _ -> false
      enum = case result.ty of
        TEnumMember _ _ _ _ -> true
        _ -> false
      error = diagnostic at 1355 "A 'const' assertion can only be applied to references to enum members, or string, number, boolean, array, or object literals."
  in if valid then result else result { errors = A.cons error result.errors }
  where
  infer = evaluate env
  nonNullishArms ty = case resolve env.defs ty of
    TUnion arms -> A.filter (\a -> case resolve env.defs a of
      TNull -> false
      TUndefined -> false
      _ -> true) arms
    other -> [other]
  propTarget target name
    | inferred target = TInfer
    | otherwise =
        let lookup arm = case fieldsOfMember env.defs name arm of
              Just fs -> map _.ty (propertyField env.defs name fs)
              Nothing -> Nothing
        in case A.mapMaybe lookup (nonNullishArms target) of
          [] -> TInfer
          ts -> union ts
  arrayTarget target =
    let checkArm arm = case apparent env.defs arm of
          TArray elem -> Just { mutable: true, elem: const elem }
          TReadonlyArray elem -> Just { mutable: false, elem: const elem }
          TTuple { readonly: ro } slots ->
            let atIdx i = case A.index slots i of
                  Just s -> slotType s
                  Nothing -> TInfer
            in Just { mutable: not ro, elem: atIdx }
          _ -> Nothing
        arms = if inferred target then [] else A.mapMaybe checkArm (nonNullishArms target)
    in { mutable: A.any _.mutable arms
       , elem: \i -> case map (\a -> a.elem i) arms of
           [] -> TInfer
           ts -> union ts
       }
  visit :: Type -> Expr -> Typed
  visit = visitIn env
  visitIn :: Context -> Type -> Expr -> Typed
  visitIn scope target = case _ of
    Template _ template -> Interpolation.evaluate scope (evaluate scope) true template
    ObjectLit _ raw ->
      let keys = ObjectKeys.prepare scope evaluate raw
          members = ObjectMembers.prepare scope evaluate TInfer keys.props
          props = members.props
          property p | p.accessor /= "" = ObjectMembers.accessor members.scope evaluate members.pairs p
          property p =
            let value = case p.value of
                  Arrow _ _ _ _ spec _ | spec.dynamicThis -> evaluate members.scope (ObjectMembers.localValue p.value)
                  _ -> visitIn members.scope (propTarget target p.name) p.value
                kind = ObjectKeys.kind p
                name = case kind of
                  IndexKey _ _ -> ""
                  _ -> p.name
            in { field: { at: p.at, numeric: p.numeric, kind, name, optional: false, ty: value.ty }
               , errors: value.errors }
          result = objectLiteral scope (visitIn scope TInfer) property props
          readonly f = case f.kind of
            AccessorKey _ -> f
            _ -> copyReadonly true f
          ty = case result.ty of
            TObject fs -> TObject (map readonly fs)
            _ -> result.ty
          cycles = AccessorCycles.object scope scope.initializing TInfer members.pairs props
      in { ty, errors: keys.errors <> members.errors <> cycles <> result.errors }
    ArrayLit start xs ->
      let arrCtx = arrayTarget target
          part i = case _ of
            Spread _ value ->
              let result = visitIn scope TInfer value
              in case apparent scope.defs result.ty of
                TTuple _ elements -> { types: map slotType elements, fixed: not (A.any restSlot elements), errors: result.errors }
                _ ->
                  let element = iterable scope (first value) result.ty
                  in { types: [element.ty], fixed: false, errors: result.errors <> element.errors }
            x ->
              let result = visitIn scope (arrCtx.elem i) x
              in { types: [result.ty], fixed: true, errors: result.errors }
          parts = A.mapWithIndex part xs
          size n chunk
            | n < 0 = n
            | chunk.spread && tupleOverflow n chunk.length = -1
            | otherwise = n + chunk.length
          counts = A.zipWith (\e p -> { spread: isSpread e && p.fixed, length: A.length p.types }) xs parts
          errors = A.concatMap _.errors parts
      in if foldl size 0 counts < 0 then { ty: TAny, errors: A.snoc errors (expressionOverflow start) }
         else let ts = A.concatMap _.types parts
                  ro = not arrCtx.mutable
              in { ty: if A.all _.fixed parts then TTuple { at: start, starts: [], readonly: ro } ts
                       else if ro then TReadonlyArray (union ts) else TArray (union ts)
                 , errors }
    Unary _ "-" (Literal _ raw TBigInt) -> ok (TLiteral (if raw == "0n" then raw else "-" <> raw) TBigInt)
    Unary _ "-" (Literal _ raw TNumber) -> ok (TLiteral ("-" <> raw) TNumber)
    Unary _ "+" (Literal _ raw TNumber) -> ok (TLiteral raw TNumber)
    Conditional _ cond yes no ->
      let c = evaluate scope cond
          y = visitIn (narrowBy scope cond true Nothing) target yes
          n = visitIn (narrowBy scope cond false Nothing) target no
      in { ty: union [y.ty, n.ty], errors: c.errors <> y.errors <> n.errors }
    value -> evaluate scope value

-- A type parameter may be instantiated with narrower properties than
-- its constraint. A string or symbol index signature alone permits reads,
-- while declared properties and numeric array-like slots remain writable.
genericIndex :: Definitions -> Type -> Type -> Boolean
genericIndex defs owner key = case resolve defs owner of
  TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs -> needsIndex (apparent defs key)
  obj@(TObject fs) | TLiteral raw _ <- key, isJust (readFieldObj obj (unquote raw) fs) -> false
  base -> case Mapped.knownMember (resolve defs) (apparent defs) base key of
    Just member -> member.indexed
    _ -> false
  where
  needsIndex (TUnion keys) = A.any (needsIndex <<< apparent defs) keys
  needsIndex k =
    let named obj fs = case k of
          TLiteral raw _ -> isJust (fieldNamedObj obj (unquote raw) fs)
          _ -> false
        numeric f = case f.kind of
          IndexKey _ ty -> case resolve defs ty of
            TNumber -> indexAccepts TNumber k
            _ -> false
          _ -> false
        explicit = case _ of
          obj@(TObject fs) -> named obj fs || A.any numeric fs
          TArray _ -> indexAccepts TNumber k
          TReadonlyArray _ -> indexAccepts TNumber k
          TTuple _ _ -> indexAccepts TNumber k
          _ -> false
        indexed = case _ of
          TObject fs -> isJust (indexField (resolve defs) k fs)
          _ -> false
        parts = case apparent defs owner of
          TIntersection ts -> map (apparent defs) ts
          ty -> [ty]
    in not (A.any explicit parts) && A.any indexed parts

-- Read-only properties are checked on writes only. A dynamic readonly
-- array index points at the receiver; a known tuple slot is a named key.
type CheckProperty = Context -> Maybe String -> Expr -> Int -> Int -> Type -> Type -> Typed -> Typed

writable :: CheckProperty
writable = checkProperty true

-- A delete tests the declared property's readonly flag, even on a
-- namespace import. Only assignment/update checks the receiver binding.
deletable :: CheckProperty
deletable = checkProperty false

checkProperty :: Boolean -> CheckProperty
checkProperty assigning env member obj start at owner key result =
  let defs = env.defs
      namespaceImport = assigning && case obj of
        Identifier _ name | Just binding <- findValue name env, binding.storage == "import" || binding.storage == "outer" ->
          Qualified.namespaceImport defs name
        _ -> false
      initializing field = case obj, field.kind of
        Identifier _ "this", ClassProperty _ _ info -> env.cold.constructorFn == env.fn && env.cold.className == info.declaredBy
        Identifier _ "this", ComputedKey _ _ -> env.cold.constructorFn == env.fn && env.cold.className /= ""
        _, _ -> false
      denied name = diagnostic at 2540 ("Cannot assign to '" <> name <> "' because it is a read-only property.")
      allIfaceParts d parts
        | d >= 4 = false
        | otherwise = A.all (\p -> case p of
            TObject _ -> true
            TNamed at2 bn _ | at2 /= -2 -> case lookupDef bn defs of
              Just (AliasBody _ (TObject _) _ _ true) -> true
              Just (AliasBody _ (TIntersection sub) _ _ true) -> allIfaceParts (d + 1) sub
              _ -> false
            _ -> false) parts
      fastNamed = case member, key of
        Just name, TLiteral raw TString | A.null result.errors && name /= "length" && not (numericName name) && unquote raw == name ->
          case owner of
            TObject fs -> fieldNamedObj owner name fs
            TNamed oAt nm _ | oAt /= -2 -> case lookupDef nm defs of
              Just (AliasBody _ (TObject _) _ _ _) -> fieldsOfMember defs name owner >>= fieldNamed name
              Just (AliasBody _ (TIntersection parts) _ _ true)
                | (case obj of
                    Identifier _ "this" -> false
                    _ -> true) && allIfaceParts 0 parts -> fieldsOfMember defs name owner >>= fieldNamed name
              _ -> Nothing
            _ -> Nothing
        _, _ -> Nothing
  in case fastNamed of
    Just f ->
      if namespaceImport || (isReadonly f && not (initializing f)) then
        { ty: TAny, errors: [denied f.name] }
      else case f.kind of
        AccessorKey a -> result { ty = a.write }
        ClassProperty _ _ info | not (inferred info.write) -> result { ty = info.write }
        _ -> result
    Nothing ->
      let readonlyIndex _ = diagnostic start 2542 ("Index signature in type '" <> describeType owner <> "' only permits reading.")
          writeType fs k = do
            selected <- case k of
              TLiteral raw _ -> fieldNamed (unquote raw) fs
              _ -> indexField (resolve defs) k fs
            case selected.kind of
              AccessorKey a -> Just a.write
              ClassProperty _ _ info | not (inferred info.write) -> Just info.write
              _ -> Nothing
          -- An array intersection can also declare named properties. A
          -- mutable declaration in another constituent permits the write.
          -- Plain object intersections keep the normal fieldsOf path.
          arrayRestriction parts k =
            let members = map (apparent defs) parts
                name = case k of
                  TLiteral raw _ -> Just (unquote raw)
                  _ -> Nothing
                array readonly
                  | name == Just "length" || indexAccepts TNumber k = Just readonly
                  | otherwise = Nothing
                lookup = case _ of
                  TArray _ -> array false
                  TReadonlyArray _ -> array true
                  obj@(TObject fs) -> case name of
                    Just n | Just field <- fieldNamedObj obj n fs -> Just (isReadonly field)
                    _ -> map isReadonly (indexField (resolve defs) k fs)
                  _ -> Nothing
                restrictions = A.mapMaybe lookup members
            in A.any isReadonlyArray members && not (A.null restrictions) && A.all identity restrictions
          -- A write must be valid in every possible receiver. Preserve the
          -- named slot even when a different member supplies only an index
          -- signature. Intersections retain their ordinary merged fields.
          indexed blocked = { name: Nothing, blocked }
          named name blocked = { name: Just name, blocked }
          combine a b = { name: if isJust a.name then a.name else b.name, blocked: a.blocked || b.blocked }
          permission depth k ty
            | depth >= 64 = indexed false
            | otherwise = case apparent defs ty, k of
                TUnion choices, _ -> foldl (\acc t -> combine acc (permission (depth + 1) k t)) (indexed false) choices
                TMapped m, _ | m.readonly /= "" && m.readonly /= "-readonly" -> case k of
                  TLiteral raw _ -> named (unquote raw) true
                  _ -> indexed true
                t@(TObject _), _ | Ops.enumIndex env obj t k -> indexed true
                TIntersection parts, _ | arrayRestriction parts k -> case k of
                  TLiteral raw TString | not (indexAccepts TNumber k) -> named (unquote raw) true
                  _ -> indexed true
                t, TLiteral raw TString | unquote raw == "length" && arrayLike t -> named "length" (isReadonlyArray t)
                TTuple info ts, _ | Just i <- tuplePosition k, isJust (A.index ts i) -> named (show i) info.readonly
                t, _ | isReadonlyArray t && indexAccepts TNumber k -> indexed true
                TString, _ | indexAccepts TNumber k -> indexed true
                _, _ ->
                  let mbFs = case k of
                        TLiteral raw _ -> fieldsOfMember defs (unquote raw) ty
                        _ -> fieldsOf defs ty
                  in case mbFs of
                  Just fs -> case k of
                    TLiteral raw _ | Just f <- fieldNamed (unquote raw) fs ->
                      named f.name (namespaceImport || isReadonly f && not (initializing f))
                    _ -> case indexField (resolve defs) k fs of
                      Just {kind: IndexKey ro _} -> indexed ro
                      Just f@{kind: ComputedKey ro _, name} -> named ("[" <> name <> "]") (namespaceImport || ro && not (initializing f))
                      _ -> indexed false
                  Nothing -> indexed false
          arrayLike t = case t of
            TTuple _ _ -> true
            TArray _ -> true
            TReadonlyArray _ -> true
            _ -> false
          restriction k = case permission 0 k owner of
            { blocked: true, name: Just name } -> Just (denied name)
            { blocked: true } -> Just (readonlyIndex unit)
            _ -> Nothing
          missing d = A.elem d.code [2339, 2551, 2576, 7053, 2538]
          issues = if A.any missing result.errors then [] else case resolve defs key of
            TUnion keys -> A.mapMaybe (restriction <<< resolve defs) keys
            k -> A.fromFoldable (restriction k)
      in case owner, key of
        _, _ | not (A.null issues) ->
          { ty: if A.any (\d -> d.code == 2540) issues then TAny else result.ty, errors: result.errors <> issues }
        _, _ | Just ty <- (let rk = resolve defs key
                               mbFs = case rk of
                                 TLiteral raw _ -> fieldsOfMember defs (unquote raw) owner
                                 _ -> fieldsOf defs owner
                           in mbFs >>= \fs -> writeType fs rk) -> result { ty = ty }
        _, _ | A.null result.errors && genericIndex defs owner key -> case member, resolve defs key of
          Just name, _ | Just issue <- Suggest.member env owner at name -> { ty: TAny, errors: [issue] }
          Just name, _ -> { ty: TAny, errors: [diagnostic at 2339 ("Property '" <> name <> "' does not exist on type '" <> describeType owner <> "'.")] }
          _, TNamed _ k [] | Just (Parameter _) <- Map.lookup k defs -> result { ty = TIndexed at owner key }
          _, _ -> { ty: TAny, errors: [diagnostic start 2862 ("Type '" <> describeType owner <> "' is generic and can only be indexed for reading.")] }
        _, _ -> result
