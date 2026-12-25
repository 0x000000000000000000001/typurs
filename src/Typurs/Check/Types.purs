module Typurs.Check.Types
  ( module Model, minimumArguments, resolve, resolveMember, resolveOwnMember, diagnosticType, inferencePattern, resolveTupleOperand, tupleTooLarge, resolveField, apparent, apparentMember, apparentOwnMember, includesSymbol, propertyField, isKeyOf ) where

import Prelude
import Typurs.Memo (ComparisonInput(..), markAliasCheck, markNearLimit, reuseComparison, reuseExpansion, reuseMapKeyObserved, reuseMemberResolution, reuseResolution, reuseStep, reuseTypeFlag, sameTypeRef)
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CU
import Typurs.Check.Async as Async
import Typurs.Check.Conditional as Conditional
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Web as Web
import Typurs.Check.Structural as Structural
import Typurs.Check.Library as Library
import Typurs.Check.Template as Template
import Typurs.Check.Mapped as Mapped
import Typurs.Check.TypeModel as Model
import Typurs.Check.TypeModel
import Typurs.Syntax (Type(..), Field, FieldKind(..), Param, TypeParam)

minimumArguments :: Definitions -> Array Param -> Int
minimumArguments = minimumArgumentsWith resolve

propertyField :: Definitions -> String -> Array Field -> Maybe Field
propertyField defs name fields = case fieldNamed name fields of
  Just field -> Just field
  Nothing -> indexField (resolve defs) (TLiteral (show name) TString) fields

isKeyOf :: Definitions -> Type -> Type -> Boolean
isKeyOf defs owner key = case key of
  TKeyOf t | render (resolve defs t) == render (resolve defs owner) -> true
  _ -> case apparent defs key of
    TKeyOf t -> render (resolve defs t) == render (resolve defs owner)
    TConditional binder check _ yes TNever
      | sameType yes check || (binder /= "" && sameType yes (TNamed (-1) binder [])) ->
        isFilteredKey check
    TConditional binder check _ TNever no
      | sameType no check || (binder /= "" && sameType no (TNamed (-1) binder [])) ->
        isFilteredKey check
    _ -> false
  where
  isFilteredKey check = isKeyOf defs owner check || case resolve defs owner of
    TMapped m | Mapped.preservesKeys m -> sameType (resolve defs check) (resolve defs m.keys)
    _ -> false

-- Keep the syntactic method/property distinction for declaration checks.
-- Once the key is resolved, lookups only need its type and writability.
resolveField :: (Type -> Type) -> Field -> Field
resolveField expand f = case f.kind of
  AccessorKey a | TQuery _ _ _ <- a.key ->
    case computed (AccessorKey (a { key = TInfer })) false a.key of
      current@{ kind: ComputedKey _ key } -> current { kind = AccessorKey (a { key = key }) }
      current -> current
  ComputedMethod q -> computed MethodKey false q
  ComputedKey ro q -> computed (if ro then ReadonlyKey else NamedKey) ro q
  _ -> f
  where
  computed tag ro q =
    let prop raw base = f { kind = tag, name = unquote raw
                          , numeric = case base of
                              TNumber -> true
                              _ -> false }
    in case expand q of
      key@(TEnumMember _ _ { literal: Just raw } base) ->
        (prop raw base) { kind = ComputedKey ro key }
      TLiteral raw TString -> prop raw TString
      TLiteral raw TNumber -> prop raw TNumber
      key@(TUnique _ _) -> f { kind = ComputedKey ro key }
      TSymbol -> f { kind = ComputedKey ro TSymbol }
      _ -> f { kind = ComputedKey ro q }

-- A type-level projection from T & Record can promise only what is
-- true of both sides. A yet-unknown T may further restrict any known
-- field, so keep its symbolic index alongside the concrete field type.
-- Ordinary property reads still use the apparent type in Operators.
deferred :: Definitions -> Type -> Boolean
deferred defs = case _ of
  TNamed _ n [] | Just (Parameter _) <- Map.lookup n defs -> true
  TIndexed _ _ _ -> true
  TConditional _ _ _ _ _ -> true
  _ -> false

projectionOwner :: (Definitions -> Type -> Type) -> Definitions -> Type -> Type
projectionOwner expand defs (TIntersection parts) =
  let groups = A.partition (deferred defs) parts
      effectiveNo = case groups.no of
        [] -> []
        [_] -> groups.no
        xs ->
          let keepExpanded p = case expand defs p of
                TNonPrimitive -> Nothing
                TAny | TNamed _ n _ <- p, not (Map.member n defs) -> Just p
                e -> Just e
              concrete = A.mapMaybe keepExpanded xs
          in if A.null concrete then xs else concrete
      refine f
        | isNamed f =
            let key = if f.numeric then TLiteral f.name TNumber else TLiteral (show f.name) TString
                index base = TIndexed f.at base key
            in f { ty = TIntersection (A.snoc (map index groups.yes) f.ty) }
        | otherwise = f
  in case Structural.intersectWith expand defs effectiveNo of
    TObject fs | not (A.null groups.yes) && not (A.null effectiveNo) -> TObject (map refine fs)
    result | A.null groups.yes -> result
    _ -> TIntersection parts
projectionOwner _ _ other = other

-- Distribute a finite product of object unions without resolving the
-- properties of any constituent. Keep named leaves for recursion and
-- interface identity. For large products or an unresolved factor the
-- ordinary symbolic intersection is still available to the relation.
objectProduct :: Definitions -> Array Type -> Maybe Type
objectProduct defs parts =
  if A.length parts <= 64 && A.any choice parts then map combine (cross 0 parts) else Nothing
  where
  combine rows = case A.filter (Structural.viableProduct defs) rows of
    [] -> TNever
    [only] -> TIntersection only
    many -> TUnion (map TIntersection many)
  choice (TUnion _) = true
  choice (TNamed _ name []) | Just (AliasBody [] (TUnion _) _ _ _) <- Map.lookup name defs = true
  choice _ = false
  isMappedAlias d = case _ of
    _ | d >= 6 -> false
    TMapped _ -> true
    TIntersection xs -> A.any (isMappedAlias (d + 1)) xs
    TConditional _ _ _ y n -> isMappedAlias (d + 1) y && isMappedAlias (d + 1) n
    TNamed _ n _ -> case Map.lookup n defs of
      Just (AliasBody _ body _ _ false) -> isMappedAlias (d + 1) body
      Nothing -> n == "Record"
      _ -> false
    _ -> false
  expand depth t
    | depth >= 64 = Nothing
    | otherwise = case t of
        -- A synthetic class member may give its getter and setter
        -- different visibility. Keep those access checks on the owner.
        TObject fs | A.all isPublic fs -> Just [[t]]
        TMapped _ -> Just [[t]]
        TNever -> Just []
        TNamed _ "Record" [_, _] | not (Map.member "Record" defs) -> Just [[t]]
        TNamed _ name _ | Just (AliasBody _ (TObject fs) _ _ _) <- Map.lookup name defs ->
          if A.all isPublic fs then Just [[t]] else Nothing
        TNamed _ name _ | Just (AliasBody _ body _ _ false) <- Map.lookup name defs, isMappedAlias 0 body ->
          Just [[t]]
        TNamed _ name [] | Just (AliasBody [] ty _ _ _) <- Map.lookup name defs -> expand (depth + 1) ty
        TUnion xs ->
          let append i acc = case A.index xs i of
                Nothing -> Just acc
                Just arm -> case expand (depth + 1) arm of
                  Just rows | A.length acc + A.length rows <= 64 -> append (i + 1) (acc <> rows)
                  _ -> Nothing
          in append 0 []
        -- Normalize nested intersections too. Repeating the same alias
        -- on both sides at every level must not double the row width.
        TIntersection xs -> cross (depth + 1) (components defs false xs)
        _ -> Nothing
  -- Limit width independently of the number of alternatives. Neither
  -- a flat list nor a series of nested products may grow a row past it.
  cross _ factors | A.length factors > 64 = Nothing
  cross depth factors =
    let fits acc row = A.all (\prefix -> A.length prefix + A.length row <= 64) acc
        step i acc = case A.index factors i of
          Nothing -> Just acc
          Just part -> case expand depth part of
            Just rows | A.length acc * A.length rows <= 64, A.all (fits acc) rows ->
              step (i + 1) (A.concatMap (\prefix -> map (prefix <> _) rows) acc)
            _ -> Nothing
    in step 0 [[]]

hasComputedFields :: Type -> Boolean
hasComputedFields = case _ of
  TObject fs -> A.any isComputedField fs
  _ -> false

hasComputedObj :: Type -> Array Field -> Boolean
hasComputedObj ty fs =
  not (A.null fs) && (if A.length fs <= 4 then A.any isComputedField fs else reuseTypeFlag 1 ty hasComputedFields)

checkCircularAlias :: Definitions -> String -> Boolean
checkCircularAlias defs name = case lookupType defs name of
  Just (AliasBody names body _ _ _) -> circularUnder defs names name body
  _ -> false

isCircularAlias :: Definitions -> String -> Boolean
isCircularAlias defs name = reuseMapKeyObserved 1 defs name (\_ _ _ -> false) checkCircularAlias

-- Already-normalized types that `step` with an empty substitution always
-- returns unchanged, avoiding memo-table lookups and recursive setup.
isResolvedLeaf :: Type -> Boolean
isResolvedLeaf ty = case ty of
  TString -> true
  TNumber -> true
  TBigInt -> true
  TBoolean -> true
  TLiteral _ _ -> true
  TNull -> true
  TUndefined -> true
  TAny -> true
  TUnknown -> true
  TNever -> true
  TVoid -> true
  TSymbol -> true
  TNonPrimitive -> true
  TInfer -> true
  TFunction _ _ _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TUnique _ _ -> true
  TEnumMember _ _ _ _ -> true
  TPredicate _ _ _ _ _ -> true
  TInference _ _ _ -> true
  TObject fs -> A.null fs || (if A.length fs <= 4 then not (A.any isComputedField fs) else not (reuseTypeFlag 1 ty hasComputedFields))
  TTuple _ xs -> not (A.any restSlot xs)
  _ -> false

-- Only expand the outermost alias. Deferring member types preserves legal
-- recursive declarations such as type Node = { next?: Node }.
-- A root resolution has no active alias path or pending substitutions.
-- Recursive steps carry both, so they cannot share this key.
resolve :: Definitions -> Type -> Type
resolve defs ty = case ty of
  TNamed _ _ _ -> reuseResolution defs ty resolveRoot
  TIndexed _ _ _ -> reuseResolution defs ty resolveRoot
  TConditional _ _ _ _ _ -> reuseResolution defs ty resolveRoot
  TMapped _ -> reuseResolution defs ty resolveRoot
  TIntersection _ -> reuseResolution defs ty resolveRoot
  TQuery _ _ _ -> reuseResolution defs ty resolveRoot
  TInstantiation _ _ -> reuseResolution defs ty resolveRoot
  TNonNullUnknown -> TObject []
  TTupleOverflow -> TAny
  _ | isResolvedLeaf ty -> ty
  _ -> resolveRoot defs ty

resolveRoot :: Definitions -> Type -> Type
resolveRoot defs ty = case resolveAt false 0 [] defs ty of
  TTupleOverflow -> TAny
  t -> t

resolveMemberRoot :: Definitions -> String -> Type -> Type
resolveMemberRoot defs name ty = case resolveUsing (SelectMember name) false 0 [] defs ty of
  TTupleOverflow -> TAny
  t -> t

resolveOwnMemberRoot :: Definitions -> String -> Type -> Type
resolveOwnMemberRoot defs name ty = case resolveUsing (SelectOwnMember name) false 0 [] defs ty of
  TTupleOverflow -> TAny
  t -> t

-- Resolve only the members relevant to reading a single property name,
-- preserving intersection discriminants for impossible-branch detection.
resolveMember :: Definitions -> String -> Type -> Type
resolveMember defs name ty = case ty of
  TNamed _ _ _ -> reuseMemberResolution 1 defs name ty resolveMemberRoot
  TMapped _ -> reuseMemberResolution 1 defs name ty resolveMemberRoot
  TIntersection _ -> reuseMemberResolution 1 defs name ty resolveMemberRoot
  TIndexed _ _ _ -> reuseMemberResolution 1 defs name ty resolveMemberRoot
  _ -> resolve defs ty

-- Resolve strictly the matching member and index signatures, dropping
-- unrelated intersection discriminants after viability is already checked.
resolveOwnMember :: Definitions -> String -> Type -> Type
resolveOwnMember defs name ty = case ty of
  TNamed _ _ _ -> reuseMemberResolution 2 defs name ty resolveOwnMemberRoot
  TMapped _ -> reuseMemberResolution 2 defs name ty resolveOwnMemberRoot
  TIntersection _ -> reuseMemberResolution 2 defs name ty resolveOwnMemberRoot
  TIndexed _ _ _ -> reuseMemberResolution 2 defs name ty resolveOwnMemberRoot
  _ -> resolve defs ty

-- Preserve a failed spread when inspecting its immediate parent. The
-- rest-element grammar should not interpret a failed tuple as any[].
resolveTupleOperand :: Definitions -> Type -> Type
resolveTupleOperand = resolveAt false 0 []

tupleTooLarge :: Definitions -> Type -> Boolean
tupleTooLarge defs ty = case resolveAt false 0 [] defs ty of
  TTupleOverflow -> true
  _ -> false

-- When matching a parameter, preserve an inference barrier encountered
-- through aliases. Ordinary reads and applicability checks unwrap it.
inferencePattern :: Definitions -> Type -> Type
inferencePattern defs ty = case ty of
  TNamed _ _ _ -> reuseStep 3 defs 1024 [] ty inferencePatternRoot
  TIndexed _ _ _ -> reuseStep 3 defs 1024 [] ty inferencePatternRoot
  TConditional _ _ _ _ _ -> reuseStep 3 defs 1024 [] ty inferencePatternRoot
  TMapped _ -> reuseStep 3 defs 1024 [] ty inferencePatternRoot
  TIntersection _ -> reuseStep 3 defs 1024 [] ty inferencePatternRoot
  TQuery _ _ _ -> reuseStep 3 defs 1024 [] ty inferencePatternRoot
  TInstantiation _ _ -> reuseStep 3 defs 1024 [] ty inferencePatternRoot
  TNonNullUnknown -> TObject []
  TTupleOverflow -> TAny
  _ | isResolvedLeaf ty -> ty
  _ -> resolveAt true 0 [] defs ty

inferencePatternRoot :: Definitions -> Int -> Array String -> Type -> Type
inferencePatternRoot defs _ _ ty = resolveAt true 0 [] defs ty

resolveAt :: Boolean -> Int -> Array String -> Definitions -> Type -> Type
resolveAt matching initial active defs input = resolveUsing Expand matching initial active defs input

-- Only the result of a conditional may keep a reference for display.
-- Evaluate the test and gather evidence exactly as for a type check,
-- including defaults on indexed generic arguments. Otherwise an infer
-- binder can escape its scope into a diagnostic.
data Selection = Expand | SelectMember String | SelectOwnMember String | PreserveReference

diagnosticType :: Definitions -> Type -> Type
diagnosticType defs ty = case ty of
  TNamed _ name _ | Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) <- lookupType defs name -> selected ty
  TConditional _ _ _ _ _ -> selected ty
  _ -> ty
  where
  selected t = case resolveUsing PreserveReference false 0 [] defs t of
    named@(TNamed _ name _) | Map.member name defs -> named
    value@(TLiteral _ _) -> value
    TString -> TString
    TBoolean -> TBoolean
    TNumber -> TNumber
    TBigInt -> TBigInt
    _ -> ty

-- In a single-property comparison of an intersection, a base without
-- that name can still make the intersection impossible. Keep literal
-- and primitive discriminants and possible type parameters. Computed keys
-- and the object contributing the member need the ordinary substitution,
-- including the original scope of polymorphic 'this'.
memberShape :: Boolean -> String -> Type -> Type
memberShape keepDiscriminants name = go keepDiscriminants
  where
  go keepDisc = case _ of
    TIntersection ts -> TIntersection (map (go keepDisc) ts)
    t@(TObject fs) -> narrow keepDisc t fs
    t -> t
  isIndexKey f = case f.kind of
    IndexKey _ _ -> true
    _ -> false
  candidate f = case f.ty of
    TNever -> f.optional
    TNonPrimitive -> true
    TObject _ -> true
    TIndexed _ _ _ -> true
    TUndefined -> true
    TNull -> true
    TNamed _ _ _ -> true
    TLiteral _ _ -> true
    TUnion _ -> true
    TString -> true
    TNumber -> true
    TBigInt -> true
    TBoolean -> true
    TSymbol -> true
    _ -> false
  nonEmptySentinel =
    TObject [{ at: -1, name: "@nonempty", ty: TUnknown, optional: true, numeric: false, kind: NamedKey }]
  narrow keepDisc t fs
    | A.null fs || reuseTypeFlag 1 t hasComputedFields = t
    | not keepDisc =
        let fields = A.filter (\f -> f.name == name || isIndexKey f || isCall f || isConstruct f) fs
        in if A.null fields then nonEmptySentinel else TObject fields
    | otherwise =
        let fields = A.filter (\f -> f.name == name || isIndexKey f || isCall f || isConstruct f || candidate f) fs
        -- Preserve the distinction between an empty object and a base
        -- with no matching names. Only {} strips null and undefined.
        in if A.null fields then nonEmptySentinel else TObject fields

-- Compare type structure semantically (ignoring syntactic token positions
-- except nominal unique symbols and inference sites) before expanding a
-- fresh application of the same generic or conditional pattern.
sameComparisonType :: Type -> Type -> Boolean
sameComparisonType = exact 0
  where
  sameKind depth k1 k2 = case k1, k2 of
    NamedKey, NamedKey -> true
    ReadonlyKey, ReadonlyKey -> true
    MethodKey, MethodKey -> true
    CallKey, CallKey -> true
    ConstructKey, ConstructKey -> true
    ClassKey, ClassKey -> true
    ConstructorTypeKey x, ConstructorTypeKey y -> x == y
    IndexKey r1 t1, IndexKey r2 t2 -> r1 == r2 && exact (depth + 1) t1 t2
    ComputedKey r1 t1, ComputedKey r2 t2 -> r1 == r2 && exact (depth + 1) t1 t2
    ComputedMethod t1, ComputedMethod t2 -> exact (depth + 1) t1 t2
    AccessorKey a1, AccessorKey a2 ->
      a1.getter == a2.getter && a1.otherAt == a2.otherAt && exact (depth + 1) a1.key a2.key && exact (depth + 1) a1.write a2.write
    ClassProperty o1 a1 p1, ClassProperty o2 a2 p2 ->
      o1 == o2 && a1 == a2 && p1.declaredBy == p2.declaredBy && p1.readonly == p2.readonly
        && p1.method == p2.method && p1.bivariant == p2.bivariant && p1.accessor == p2.accessor
        && p1.abstract == p2.abstract && p1.isStatic == p2.isStatic && p1.writeAccess == p2.writeAccess
        && exact (depth + 1) p1.write p2.write
    _, _ -> false
  exact depth _ _ | depth >= 16 = false
  exact depth left right
    | sameTypeRef left right = true
    | otherwise = case left, right of
    TNamed a1 x xs, TNamed a2 y ys -> (a1 == -2) == (a2 == -2) && x == y && A.length xs == A.length ys &&
      allZip (\p q -> exact (depth + 1) p.ty q.ty) xs ys
    TLiteral x p, TLiteral y q -> x == y && exact (depth + 1) p q
    TArray p, TArray q -> exact (depth + 1) p q
    TReadonlyArray p, TReadonlyArray q -> exact (depth + 1) p q
    TTuple p xs, TTuple q ys -> p.readonly == q.readonly && A.length xs == A.length ys &&
      allZip (exact (depth + 1)) xs ys
    TSlot _ a1 o1 r1 p, TSlot _ a2 o2 r2 q ->
      a1 == a2 && o1 == o2 && r1 == r2 && exact (depth + 1) p q
    TUnion xs, TUnion ys -> A.length xs == A.length ys && allZip (exact (depth + 1)) xs ys
    TIntersection xs, TIntersection ys -> A.length xs == A.length ys && allZip (exact (depth + 1)) xs ys
    TObject fs, TObject gs -> A.length fs == A.length gs && A.length fs <= 16 &&
      allZip (\f g -> f.name == g.name && f.optional == g.optional && f.numeric == g.numeric &&
        sameKind depth f.kind g.kind && exact (depth + 1) f.ty g.ty) fs gs
    TKeyOf p, TKeyOf q -> exact (depth + 1) p q
    TIndexed _ a1 b1, TIndexed _ a2 b2 -> exact (depth + 1) a1 a2 && exact (depth + 1) b1 b2
    TInference i x p, TInference j y q -> i == j && x == y && exact (depth + 1) p q
    TUnique i x, TUnique j y -> i == j && x == y
    TEnumMember a1 k1 _ _, TEnumMember a2 k2 _ _ -> a1 == a2 && k1 == k2
    TInfer, TInfer -> true
    TString, TString -> true
    TNumber, TNumber -> true
    TBigInt, TBigInt -> true
    TBoolean, TBoolean -> true
    TNull, TNull -> true
    TUndefined, TUndefined -> true
    TAny, TAny -> true
    TUnknown, TUnknown -> true
    TNever, TNever -> true
    TVoid, TVoid -> true
    TSymbol, TSymbol -> true
    TNonPrimitive, TNonPrimitive -> true
    _, _ -> false

isComputedField :: Field -> Boolean
isComputedField f = case f.kind of
  AccessorKey a -> not (inferred a.key)
  ComputedKey _ _ -> true
  ComputedMethod _ -> true
  _ -> false

isContextFreeBody :: Definitions -> Array TypeParam -> Type -> Boolean
isContextFreeBody defs ps ty = case ty of
  TObject fs -> A.null fs || (if A.length fs <= 4 then not (A.any isComputedField fs) else not (reuseTypeFlag 1 ty hasComputedFields))
  TUnion _ -> true
  TIntersection parts -> not (A.any mayYieldEmptyObj parts)
  TFunction _ _ _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TLiteral _ _ -> true
  TString -> true
  TNumber -> true
  TBigInt -> true
  TBoolean -> true
  TNull -> true
  TUndefined -> true
  TAny -> true
  TUnknown -> true
  TNever -> true
  TVoid -> true
  TSymbol -> true
  TNonPrimitive -> true
  _ -> false
  where
  mayYieldEmptyObj = case _ of
    TObject [] -> true
    TIntersection _ -> true
    TNamed _ n [] ->
      A.any (\p -> p.name == n) ps || case Map.lookup n defs of
        Just (AliasBody [] (TIntersection _) _ _ _) -> true
        _ -> false
    _ -> false

expandNamed :: Boolean -> Int -> Array String -> Definitions -> Type -> Type
expandNamed matching depth path defs t = case t of
  TNamed _ name args ->
    if Async.recognized name && (Library.isLibrary t || (A.length args == 1 && not (Map.member name defs))) then t
    else if not (Library.isLibrary t) && not (markAliasCheck name (A.elem name path)) then
      case lookupType defs name of
        Just (AliasBody ps body _ _ _) | isContextFreeBody defs ps body ->
          if A.null ps && A.null args && isResolvedLeaf body then body
          else reuseExpansion defs name (ComparisonInput false depth path t) sameComparisonType expandApplication
        _ -> reuseExpansion defs name (ComparisonInput matching depth path t) sameComparisonType expandApplication
    else reuseExpansion defs name (ComparisonInput matching depth path t) sameComparisonType expandApplication
  TNonNullUnknown -> TObject []
  _ | isResolvedLeaf t -> t
  _ -> resolveAt matching depth path defs t

expandApplication :: Definitions -> ComparisonInput -> Type
expandApplication defs (ComparisonInput matching depth path target) =
  resolveAt matching depth path defs target

selectConditional :: Int -> Array String -> String -> Definitions -> Type -> Type
selectConditional depth path key = resolveUsing (SelectMember key) false depth path

evalConditionalRelation :: Definitions -> Int -> Array String -> Type -> Type -> Boolean
evalConditionalRelation defs flags condPath src dst =
  let condDepth = flags / 2048
      rem0 = flags - condDepth * 2048
      mode
        | rem0 >= 768 = Structural.StrictParam
        | rem0 >= 512 = Structural.Callback
        | rem0 >= 256 = Structural.Method
        | otherwise = Structural.Strict
      depth
        | rem0 >= 768 = rem0 - 768
        | rem0 >= 512 = rem0 - 512
        | rem0 >= 256 = rem0 - 256
        | otherwise = rem0
  in Structural.evalConditionalCore condDepth condPath (selectConditional condDepth condPath) evalConditionalRelation resolve (expandNamed false condDepth condPath) defs depth mode src dst

evalStepStatic :: Definitions -> Int -> Array String -> Type -> Type
evalStepStatic defs flags path ty =
  let matching = flags >= 1024
      depth = if matching then flags - 1024 else flags
  in resolveUsing Expand matching depth path defs ty

evalConditionalStatic :: Definitions -> Int -> Array String -> Type -> Type
evalConditionalStatic defs flags path ty =
  let matching = flags >= 1024
      depth = if matching then flags - 1024 else flags
      resolveInner = expandNamed false (depth + 1) path
      project = selectConditional (depth + 1) path
      compatible subject target = case target of
        TNamed _ _ _ ->
          reuseComparison 1 defs subject (ComparisonInput false (depth + 1) path target) sameComparisonType compareTarget
        _ -> Structural.assignableConditional (depth + 1) path project evalConditionalRelation resolve resolveInner defs subject target
      objects subject target expanded = case target of
        TNamed _ _ _ ->
          reuseComparison 2 defs subject (ComparisonInput matching (depth + 1) path target) sameComparisonType compareApplication
        _ -> Structural.assignableConditional (depth + 1) path project evalConditionalRelation resolve resolveInner defs subject expanded
      expand t = expandNamed matching (depth + 1) path defs t
      match t = expandNamed true (depth + 1) path defs t
      prepare = Structural.distributedSubject project resolveInner defs
  in Conditional.reduce defs { expand, match, finish: expand, compatible, objects, prepare } Nothing ty

-- A cache miss recomputes the target from its key. Neither the expanded
-- object nor a closure over the current substitution escapes the check.
compareApplication :: Definitions -> Type -> ComparisonInput -> Boolean
compareApplication defs subject (ComparisonInput matching depth path target) =
  let resolveInner = expandNamed false depth path
      project = selectConditional depth path
      expanded = expandNamed matching depth path defs target
  in Structural.assignableConditional depth path project evalConditionalRelation resolve resolveInner defs subject expanded

compareTarget :: Definitions -> Type -> ComparisonInput -> Boolean
compareTarget defs subject (ComparisonInput _ depth path target) =
  let resolveInner = expandNamed false depth path
      project = selectConditional depth path
  in Structural.assignableConditional depth path project evalConditionalRelation resolve resolveInner defs subject target

-- Propagate the selection through transparent aliases and non-null
-- intersections after the cycle check. Nested operations on arguments,
-- mapped types and conditions still need their complete inputs.
resolveUsing :: Selection -> Boolean -> Int -> Array String -> Definitions -> Type -> Type
resolveUsing select matching initial active defs input = step select initial Map.empty active input
  where
  -- Keep the recursive call fully applied so purust can compile the
  -- mutually recursive workers without a cycle retaining the symbol table.
  conditional selection depth path original ty =
    let resolveInner = expandNamed false (depth + 1) path
        project = selectConditional (depth + 1) path
        compatible subject target = case target of
          TNamed _ _ _ ->
            reuseComparison 1 defs subject (ComparisonInput false (depth + 1) path target) sameComparisonType compareTarget
          _ -> Structural.assignableConditional (depth + 1) path project evalConditionalRelation resolve resolveInner defs subject target
        objects subject target expanded = case target of
          TNamed _ _ _ ->
            reuseComparison 2 defs subject (ComparisonInput matching (depth + 1) path target) sameComparisonType compareApplication
          _ -> Structural.assignableConditional (depth + 1) path project evalConditionalRelation resolve resolveInner defs subject expanded
        expand t = expandNamed matching (depth + 1) path defs t
        match t = expandNamed true (depth + 1) path defs t
        prepare = Structural.distributedSubject project resolveInner defs
        finish = case selection of
          PreserveReference -> identity
          _ -> \t -> case t of
            TNamed at name args
              | name /= "this" && name /= "#outer#this"
              , Just (AliasBody _ _ _ _ _) <- Map.lookup name defs ->
                let argHasThis = not (A.null args) && A.any (usesReceiver <<< _.ty) args
                    sentinel = TNamed (-1) "#outer#this" []
                    protect = replaceSingle "this" sentinel
                    restore = replaceSingle "#outer#this" (TNamed (-1) "this" [])
                    r = if argHasThis
                        then expand (TNamed at name (map (\a -> a { ty = protect a.ty }) args))
                        else expand t
                    bound = if usesReceiver r
                            then receiverType (if argHasThis then protect t else t) r
                            else r
                in if argHasThis then restore bound else bound
            _ -> expand t
    in Conditional.reduce defs { expand, match, finish, compatible, objects, prepare } original ty
  -- A distributive binder is local to the alias. An argument supplied
  -- for a different parameter can refer to an outer type parameter
  -- with the same spelling. Rename the local binder before substituting
  -- those arguments, otherwise the distribution captures the caller.
  conditionBody env name at ty = case ty of
    TConditional "" probe bound yes no | Map.any clashes (Map.delete name env) ->
      let fresh = "@distributed#" <> show at
          local = Map.insert name (AliasArgument (TNamed at fresh []) Map.empty []) env
      in case materialize local (TConditional "" TInfer bound yes no) of
        TConditional _ _ test positive negative -> TConditional fresh (materialize env probe) test positive negative
        other -> other
    _ -> materialize env ty
    where
    clashes (AliasArgument (TNamed _ key []) _ _) = key == name
    clashes _ = false
  -- A progress tuple can pass through a helper's argument before
  -- reaching the next recursive instantiation.
  variadic (TNamed _ _ args) = A.any (variadic <<< _.ty) args
  variadic (TTuple _ slots) = A.any restSlot slots
  variadic _ = false
  -- Nested distributions can produce a new call to the same helper
  -- through a union member. A formula containing only parameters and
  -- primitives cannot call itself. Any reference to another declaration
  -- or a projection must still pass the ordinary cycle guard.
  closedFormula params = closed
    where
    closed = case _ of
      TNamed _ n [] -> A.any (\p -> p.name == n) params
      TConditional _ test bound yes no -> closed test && closed bound && closed yes && closed no
      TTemplate _ slots -> A.all (closed <<< _.ty) slots
      TUnion parts -> A.all closed parts
      TIntersection parts -> A.all closed parts
      TLiteral _ _ -> true
      TString -> true
      TNumber -> true
      TBoolean -> true
      TBigInt -> true
      TNever -> true
      TUnknown -> true
      TNull -> true
      TUndefined -> true
      _ -> false
  members env ts = if Map.isEmpty env then ts else map (materialize env) ts
  -- Keep the declaration behind an indexed read available to conditional
  -- inference. A symbolic owner or key must retain the original projection.
  projected depth env path owner key = case owner of
    TNamed _ "#outer#this" [] -> Nothing
    TNamed _ n [] | not (Map.member n env), Just (Parameter _) <- Map.lookup n defs -> Nothing
    _ ->
      let k = go (depth + 1) env path key
          memberSel = case k of
            TLiteral raw TString -> Just (SelectMember (unquote raw))
            _ -> Nothing
          usesMemberSel d t
            | d >= 3 = false
            | otherwise = case t of
                TMapped _ -> true
                TIntersection parts -> A.any (usesMemberSel (d + 1)) parts
                TNamed _ name _ -> case Map.lookup name defs of
                  Just (AliasBody _ body _ _ _) -> usesMemberSel (d + 1) body
                  _ -> false
                _ -> false
          expandFor d e p t = case memberSel of
            Just sel | usesMemberSel 0 t -> step sel d e p t
            _ -> go d e p t
          matOwner = if Map.isEmpty env then owner else materialize env owner
          isNominalOwner = case _ of
            TNamed _ _ _ -> true
            TIntersection ps -> A.any isNominalOwner ps
            _ -> false
          hasArgThis = case matOwner of
            TNamed _ name args | not (A.null args), Just (AliasBody _ body _ _ _) <- Map.lookup name defs ->
              usesReceiver body && A.any (usesReceiver <<< _.ty) args
            _ -> false
          sentinel = TNamed (-1) "#outer#this" []
          protect = replaceSingle "this" sentinel
          restore = replaceSingle "#outer#this" (TNamed (-1) "this" [])
          resolvedOwner = case matOwner of
            TNamed at name args | hasArgThis ->
              expandFor (depth + 1) Map.empty path (TNamed at name (map (\a -> a { ty = protect a.ty }) args))
            _ -> expandFor (depth + 1) env path owner
      in case resolvedOwner of
      TNamed _ _ _ -> Nothing
      TConditional _ _ _ _ _ | isAny k -> Just TAny
      TConditional _ _ _ _ _ -> Nothing
      TIndexed _ _ _ | isAny k -> Just TAny
      TIndexed _ _ _ -> Nothing
      obj -> case k of
        TNamed _ _ _ -> Mapped.parameterRead defs (go (depth + 1) Map.empty path) obj k
        TConditional _ _ _ _ _ | A.any (\pName -> mayReferTo (_ == pName) owner) path -> Just TAny
        _ ->
          let access = expandFor (depth + 1) Map.empty path
              hasDeferredMapped = case obj of
                TIntersection parts ->
                  let unresolvedMapped = case _ of
                        p@(TMapped _) -> case project access p k of
                          Nothing -> true
                          Just _ -> false
                        _ -> false
                      hasNamedField part = case access part of
                        objPart@(TObject fs) ->
                          let hasKey d keyTy
                                | d >= 4 = false
                                | otherwise = case keyTy of
                                    TLiteral raw _ -> case readFieldObj objPart (unquote raw) fs of
                                      Just _ -> true
                                      Nothing -> false
                                    TUnion ks -> not (A.null ks) && A.all (hasKey (d + 1)) ks
                                    TNamed _ n [] | Just (Parameter bound) <- Map.lookup n defs, not (inferred bound) ->
                                      hasKey (d + 1) (go (depth + 1) Map.empty path bound)
                                    _ -> false
                          in hasKey 0 k
                        _ -> false
                  in A.any unresolvedMapped parts && not (A.any hasNamedField parts)
                _ -> false
              hasDeferredPart = case obj of
                TIntersection parts -> A.any (deferred defs) parts
                _ -> false
              source = if hasDeferredPart then projectionOwner (resolveAt false (depth + 1) path) defs obj else obj
          in if hasDeferredMapped then Nothing else case project access source k of
            Just result | usesReceiver result && isNominalOwner matOwner ->
              if hasArgThis then Just (restore (receiverType (protect matOwner) result))
              else Just (receiverType matOwner result)
            Just result -> Just (if hasArgThis then restore result else result)
            -- A key such as `prefix-${K}` still depends on the caller.
            -- Its constraint validates the read without replacing the key.
            Nothing | hasDeferredPart -> Nothing
            Nothing | TTemplate _ _ <- k, Conditional.pending defs k -> Nothing
            Nothing | TTuple _ _ <- source, Just _ <- tupleIndexName k -> Just TUndefined
            Nothing | TNamed _ _ [] <- owner, not (Map.isEmpty env), TObject fs <- source, TLiteral _ TString <- k
              , not (A.any (\f -> case f.kind of
                  ComputedKey _ _ -> true
                  ComputedMethod _ -> true
                  IndexKey _ _ -> true
                  _ -> false) fs) -> Just TUnknown
            Nothing -> Just TAny
  -- Use the argument's original scope and path. Expanding a projected
  -- interface here would discard any unused generic arguments. Preserve
  -- the reference while still checking the expanded type.
  evidence depth env path raw ty = case ty of
    TNamed _ n [] | Just (AliasArgument arg parent outer) <- Map.lookup n env ->
      evidence depth parent outer raw arg
    TIndexed _ owner key | depth < 64 -> case projected depth env path owner key of
      Just item ->
        let original = case item of
              TNamed _ _ _ -> item
              _ -> raw
        in { original, tested: go (depth + 1) Map.empty path item }
      Nothing -> { original: raw, tested: materialize env ty }
    TQuery at name parts | depth < 64, not (at == -2 && name == "globalThis" && A.null parts) ->
      let key = queryKey name <> if A.null parts then "" else show parts
          expand = go (depth + 1) Map.empty (A.cons key path)
          item = (queryTarget defs expand at name parts).ty
          original = case item of
            TNamed _ _ _ -> item
            _ -> raw
      in { original, tested: if markAliasCheck key (A.elem key path) then TAny else expand item }
    _ -> { original: raw, tested: go depth env path ty }
  -- Key remapping commonly restricts a key to its string part. Once
  -- instantiated, reduce that intersection before interpolating or
  -- applying an intrinsic. Unresolved and branded operands stay symbolic.
  stringOperand depth env path ty = case go depth env path ty of
    TUnion ts -> union ts
    TIntersection [x, y] | depth < 64 ->
      let operand = stringOperand (depth + 1) Map.empty path
      in intersectTypes [operand x, operand y]
    value -> value
  -- Homomorphic built-in mapped types (`Pick`, `Omit`, `Partial`,
  -- `Required`, `Readonly`) evaluate `T[P]` against `T`, which binds
  -- polymorphic `this` on a nominal `T` on the resulting object members.
  bindMappedReceiver depth env path rawTarget transform =
    let matT = if Map.isEmpty env then rawTarget else materialize env rawTarget
        hasArgThis = case matT of
          TNamed _ _ oargs | not (A.null oargs) -> A.any (usesReceiver <<< _.ty) oargs
          _ -> false
        sentinel = TNamed (-1) "#outer#this" []
        protect = replaceSingle "this" sentinel
        restore = replaceSingle "#outer#this" (TNamed (-1) "this" [])
        resolved = case matT of
          TNamed at oName oArgs | hasArgThis ->
            go (depth + 1) Map.empty path (TNamed at oName (map (\a -> a { ty = protect a.ty }) oArgs))
          _ -> go (depth + 1) env path rawTarget
        mapped = transform resolved
        hasObjThis = case _ of
          TObject fs -> A.any (usesReceiver <<< _.ty) fs
          other -> usesReceiver other
        bound = case matT of
          TNamed _ oName _
            | oName /= "this" && oName /= "#outer#this"
            , Map.member oName defs
            , hasObjThis mapped ->
              replaceSingle "this" (if hasArgThis then protect matT else matT) mapped
          _ -> mapped
    in if hasArgThis then restore bound else bound
  isPreserve PreserveReference = true
  isPreserve _ = false
  isCacheableArg = case _ of
    TConditional _ _ _ _ _ -> true
    TIndexed _ _ _ -> true
    TMapped _ -> true
    _ -> false
  go depth env path ty =
    if Map.isEmpty env then case ty of
      TNamed _ _ _ -> expandNamed matching depth path defs ty
      _ | isCacheableArg ty -> reuseStep 1 defs ((if matching then 1024 else 0) + depth) path ty evalStepStatic
      _ | isResolvedLeaf ty -> ty
      _ -> step Expand depth env path ty
    else step Expand depth env path ty
  selectBody (SelectMember key) = memberShape true key
  selectBody (SelectOwnMember key) = memberShape false key
  selectBody _ = identity
  withGlobalAugment curEnv name args base =
    let aug = case Map.lookup ("#global#" <> name) defs of
          Just (AliasBody extParams extBody _ _ true) -> Just { extParams, extBody }
          _ -> case Map.lookup name defs of
            Just (AliasBody extParams extBody _ level true) | level < 0 -> Just { extParams, extBody }
            _ -> Nothing
    in case aug of
      Nothing -> base
      Just { extParams, extBody } ->
        let ext = if A.null extParams then extBody
                  else substitute (instantiate extParams (map (materialize curEnv <<< _.ty) args)) extBody
        in TIntersection [base, ext]
  step shape depth env path ty
    | depth >= 32 && not (markNearLimit true) = ty
    | otherwise = case ty of
    TNonNullUnknown -> TObject []
    TNamed _ name args
      | Just (AliasArgument t parent outer) <- Map.lookup name env -> go depth parent outer t
      | Library.isLibrary ty ->
          case name, args of
            -- The library marker contributes no structural members. Its
            -- argument is read separately when checking an object literal.
            "ThisType", [_] -> TObject []
            "NoInfer", [t] -> if matching then materialize env ty else go depth env path t.ty
            "Readonly", [t] -> Mapped.readonly (bindMappedReceiver depth env path t.ty identity)
            _, _
              | Standard.typeArity name > 0 ->
                  withGlobalAugment env name args (Standard.application name (map (materialize env <<< _.ty) args))
              | Web.generic name ->
                  withGlobalAugment env name args (Web.application name (map (materialize env <<< _.ty) args))
              | TypedArrays.generic name ->
                  withGlobalAugment env name args (TypedArrays.instanceType name (map (materialize env <<< _.ty) args))
              | Iterators.generic name ->
                  withGlobalAugment env name args (Iterators.application name (map (materialize env <<< _.ty) args))
              | Async.recognized name -> materialize env ty
              | name == "ImportMeta"
              , Just (AliasBody _ extension _ _ _) <- Map.lookup "@global#ImportMeta" defs ->
                  go (depth + 1) env path (TIntersection [Library.definition name, extension])
              -- Ambient.install preserves the built-in object as the first
              -- part of each augmented global interface, even under local shadowing.
              | A.null args
              , Just (AliasBody [] combined _ _ true) <- Map.lookup ("#global#" <> name) defs
              , TObject _ <- Library.definition name ->
                  go (depth + 1) env path combined
              | A.null args
              , Just (AliasBody [] ext _ level true) <- Map.lookup name defs, level < 0
              , TObject _ <- Library.definition name ->
                  go (depth + 1) env path (TIntersection [Library.definition name, ext])
              | otherwise -> Library.definition name
      | markAliasCheck name (A.elem name path) ->
          case Map.lookup name defs of
            Just (AliasBody names body@(TConditional _ test _ _ _) _ _ _)
              | depth < 64, A.length args == A.length names, closedFormula names body ->
                step shape (depth + 1) (bindAliasArguments env path names args) path body
              -- For a recursive conditional, a compact tuple lets the next
              -- length test run without substituting a growing expression.
              | depth < 64, A.any (variadic <<< _.ty) args ->
                let normalize a = if variadic a.ty then a { ty = go (depth + 1) env path a.ty } else a
                    reduced = map normalize args
                    failed a = case a.ty of
                      TTupleOverflow -> true
                      _ -> false
                    next = bindAliasArguments env path names reduced
                    -- Re-entering a conditional that branches over an
                    -- unresolved input could fork at every recursive step.
                    deterministic = case go (depth + 1) next path test of
                      TUnion _ -> false
                      TBoolean -> false
                      t -> not (isAny t) && not (Conditional.pending defs t)
                in if A.any failed reduced then TTupleOverflow
                   else if deterministic then go depth next path body
                   else TAny
            _ -> TAny
      | name == "#outer#this" -> ty
      | otherwise -> case lookupType defs name of
          Just (Parameter _) -> ty
          Just StaticParameter -> TAny
          Just (AliasBody names body _ _ _) ->
            case body of
              TUnion _ | isCircularAlias defs name -> TAny
              TIntersection _ | isCircularAlias defs name -> TAny
              _ | A.null names && isResolvedLeaf body -> selectBody shape body
              _ ->
                let nextPath = A.cons name path
                    boundEnv = bindAliasArguments env path names args
                    hasObjectPart = case _ of
                      TObject _ -> true
                      TFunction _ _ _ -> true
                      TIntersection ps -> A.any isObjOrFn ps
                      _ -> false
                    strictBody = case body of
                      TConditional _ _ _ _ _ -> false
                      _ | hasObjectPart body -> false
                      _ -> not (A.null names) && depth < 32
                    evalEnv =
                      if strictBody then A.foldl (shareArg nextPath) boundEnv names
                      else if not (A.null names) && depth < 32 then A.foldl (simplifyIdxArg nextPath) boundEnv names
                      else boundEnv
                    isConcreteOwner e = case _ of
                      TObject _ -> true
                      TNamed _ n [] | Just (AliasArgument inner parent _) <- Map.lookup n e -> isConcreteOwner parent inner
                      TNamed _ n _ -> case Map.lookup n defs of
                        Just (AliasBody _ _ _ _ _) -> true
                        _ -> false
                      TIndexed _ o (TLiteral _ TString) -> isConcreteOwner e o
                      TIntersection ps -> A.any (isConcreteOwner e) ps
                      _ -> false
                    isConcreteIdx d _ _ | d >= 3 = false
                    isConcreteIdx d e t = case t of
                      TIndexed _ o (TLiteral _ TString) -> isConcreteOwner e o
                      TUnion ts -> A.any (isConcreteIdx (d + 1) e) ts
                      TTuple _ ts -> A.any (isConcreteIdx (d + 1) e) ts
                      TSlot _ _ _ _ inner -> isConcreteIdx (d + 1) e inner
                      TNamed _ _ as -> not (A.null as) && A.any (isConcreteIdx (d + 1) e <<< _.ty) as
                      _ -> false
                    simplifyIdxVal rd d _ e t | rd >= 3 || d >= 32 = materialize e t
                    simplifyIdxVal rd d pth e t = case t of
                      TIndexed _ o k@(TLiteral _ TString) | isConcreteOwner e o ->
                        case projected (d + 1) e pth o k of
                          Just item@(TNamed _ _ _) -> item
                          Just item -> go (d + 1) Map.empty pth item
                          Nothing -> materialize e t
                      TUnion ts | A.any (isConcreteIdx (rd + 1) e) ts ->
                        union (map (simplifyIdxVal (rd + 1) d pth e) ts)
                      TTuple ro ts | A.any (isConcreteIdx (rd + 1) e) ts ->
                        TTuple ro (map (simplifyIdxVal (rd + 1) d pth e) ts)
                      TSlot at lbl opt sp inner | isConcreteIdx (rd + 1) e inner ->
                        TSlot at lbl opt sp (simplifyIdxVal (rd + 1) d pth e inner)
                      TNamed at nm as | not (A.null as) && A.any (isConcreteIdx (rd + 1) e <<< _.ty) as ->
                        TNamed at nm (map (\a -> a { ty = simplifyIdxVal (rd + 1) d pth e a.ty }) as)
                      _ -> materialize e t
                    simplifyIdxArg pth acc tp =
                      case Map.lookup tp.name acc of
                        Just (AliasArgument raw parent outer) | isConcreteIdx 0 parent raw ->
                          let reduced = simplifyIdxVal 0 depth outer parent raw
                          in Map.insert tp.name (AliasArgument reduced Map.empty pth) acc
                        _ -> acc
                    shareArg pth acc tp =
                      if not (usedMultiple tp.name body) then acc
                      else case Map.lookup tp.name acc of
                        Just (AliasArgument raw parent outer) | isComputation 0 parent raw ->
                          let reduced = go (depth + 1) parent outer raw
                          in Map.insert tp.name (AliasArgument reduced Map.empty pth) acc
                        _ -> acc
                    isObjOrFn = case _ of
                      TObject _ -> true
                      TFunction _ _ _ -> true
                      _ -> false
                    isComputation d e t
                      | d >= 6 = false
                      | otherwise = case t of
                          TNamed _ n [] | Just (AliasArgument inner parent _) <- Map.lookup n e ->
                            isComputation (d + 1) parent inner
                          TNamed _ n as | not (A.null as) -> case Map.lookup n defs of
                            Just (AliasBody _ b _ _ false) -> not (isObjOrFn b)
                            _ -> false
                          TMapped _ -> true
                          TIntersection _ -> true
                          TIndexed _ _ _ -> true
                          TKeyOf _ -> true
                          _ -> false
                    usedMultiple target root = countUses target 0 root >= 2
                    countUses target n t
                      | n >= 2 = 2
                      | otherwise = case t of
                          TNamed _ nm as ->
                            let n1 = if nm == target then n + 1 else n
                            in A.foldl (\acc a -> countUses target acc a.ty) n1 as
                          TKeyOf o -> countUses target n o
                          TIndexed _ o k -> countUses target (countUses target n o) k
                          TMapped m ->
                            let n1 = countUses target n m.keys
                            in if m.name == target then n1
                               else countUses target (countUses target n1 m.rename) m.value
                          TUnion xs -> A.foldl (countUses target) n xs
                          TIntersection xs -> A.foldl (countUses target) n xs
                          TArray x -> countUses target n x
                          TReadonlyArray x -> countUses target n x
                          TTuple _ xs -> A.foldl (\acc s -> countUses target acc (slotType s)) n xs
                          TSlot _ _ _ _ x -> countUses target n x
                          TConditional binder p te y no ->
                            let n1 = countUses target n p
                            in if binder == target then n1
                               else countUses target (countUses target (countUses target n1 te) y) no
                          _ -> n
                in step shape depth evalEnv nextPath (selectBody shape body)
          Nothing -> case name, args of
            "ThisType", [_] -> TObject []
            "NoInfer", [t] -> if matching then materialize env ty else go depth env path t.ty
            _, _ | Iterators.generic name -> Iterators.application name (map (materialize env <<< _.ty) args)
            "Array", [t] -> TArray (materialize env t.ty)
            "ReadonlyArray", [t] -> TReadonlyArray (materialize env t.ty)
            _, [_] | Async.recognized name -> materialize env ty
            "Awaited", [t] | depth < 64 ->
              let expand = go (depth + 1) Map.empty path
                  unwrapAwaited d ty'
                    | d >= 64 = ty'
                    | otherwise = case expand ty' of
                        ref@(TNamed _ n []) | Just (Parameter _) <- Map.lookup n defs ->
                          TNamed (-1) "Awaited" [{ at: -1, ty: ref }]
                        cond@(TConditional _ _ _ _ _) | Conditional.pending defs cond ->
                          TNamed (-1) "Awaited" [{ at: -1, ty: cond }]
                        idx@(TIndexed _ _ _) | Conditional.pending defs idx ->
                          TNamed (-1) "Awaited" [{ at: -1, ty: idx }]
                        mapped@(TMapped _) | Conditional.pending defs mapped ->
                          TNamed (-1) "Awaited" [{ at: -1, ty: mapped }]
                        TUnion arms -> union (map (unwrapAwaited (d + 1)) arms)
                        other ->
                          let unwrapped = (Async.unwrap expand union 0 0 other).ty
                          in if sameType unwrapped other then unwrapped else unwrapAwaited (d + 1) unwrapped
              in unwrapAwaited 0 (materialize env t.ty)
            _, _ | depth >= 64 -> TAny
            _, [t, excluded] | name == "Exclude" || name == "Extract" ->
              let v = TNamed (-1) "@element" []
                  takeYes = name == "Extract"
              in conditional Expand depth path Nothing (TConditional "@element" (materialize env t.ty) (materialize env excluded.ty)
                (if takeYes then v else TNever) (if takeYes then TNever else v))
            "NonNullable", [t] ->
              go (depth + 1) Map.empty path (TIntersection [materialize env t.ty, TObject []])
            _, [t] | A.elem name ["Uppercase", "Lowercase", "Capitalize", "Uncapitalize"] ->
              Template.intrinsic union name (stringOperand (depth + 1) env path t.ty)
            "Readonly", [t] -> Mapped.readonly (bindMappedReceiver depth env path t.ty identity)
            "Record", [k, t] -> recordType (go (depth + 1) Map.empty path) (materialize env k.ty) (materialize env t.ty)
            _, [fn] | A.elem name ["ReturnType", "InstanceType", "Parameters", "ConstructorParameters"] ->
              let expand = go (depth + 1) Map.empty path
                  extract = signatureResult (name == "InstanceType" || name == "ConstructorParameters")
                    (name == "Parameters" || name == "ConstructorParameters")
                  -- ReturnType<T[K]> reads the callable promised by T's
                  -- constraint. Do not lose that information to the any
                  -- fallback while K is still a symbolic key.
                  bound t = case expand t of
                    TNamed _ n [] | Just (Parameter constraint) <- Map.lookup n defs
                      , not (inferred constraint) -> expand constraint
                    value -> value
                  subject t = case expand t of
                    TIndexed _ owner index ->
                      fromMaybe t (map (\res -> if usesReceiver res then receiverType owner res else res) (project expand (bound owner) (bound index)))
                    value -> value
              in case extract subject (materialize env fn.ty) of
                Just result -> expand result
                Nothing -> TAny
            _, [t] | name == "Partial" || name == "Required" ->
              bindMappedReceiver depth env path t.ty \resolved ->
                case projectionOwner (resolveAt false (depth + 1) path) defs resolved of
                  TObject fields -> TObject (map (\f -> f { optional = name == "Partial" }) fields)
                  other -> other
            _, [t, k] | name == "Pick" || name == "Omit" ->
              let matK = materialize env k.ty
              in bindMappedReceiver depth env path t.ty \resolved ->
                let owner = projectionOwner (resolveAt false (depth + 1) path) defs resolved
                    -- An object rest binding retains its Omit<T, K>
                    -- declaration, while reads see the remaining members
                    -- guaranteed by T's current constraint.
                    visible = case owner of
                      TNamed _ n [] | name == "Omit", depth < 64
                        , Just (Parameter constraint) <- Map.lookup n defs, not (inferred constraint) ->
                          projectionOwner (resolveAt false (depth + 1) path) defs (go (depth + 1) Map.empty path constraint)
                      TIndexed _ o key | name == "Omit", depth < 64
                        , Just bound <- Structural.readBound (resolveAt false (depth + 1) path) defs o key ->
                          projectionOwner (resolveAt false (depth + 1) path) defs (go (depth + 1) Map.empty path bound)
                      _ -> owner
                in selectFields (go (depth + 1) Map.empty path) (name == "Pick") visible matK
            _, _ | Standard.typeArity name > 0 -> Standard.application name (map (materialize env <<< _.ty) args)
            _, _ | Web.generic name -> Web.application name (map (materialize env <<< _.ty) args)
            _, _ | TypedArrays.generic name -> TypedArrays.instanceType name (map (materialize env <<< _.ty) args)
            _, _ | Library.owner name -> Library.definition name
            _, _ | CU.take 11 name == "globalThis.", Library.owner (CU.drop 11 name) ->
              Library.definition (CU.drop 11 name)
            _, _ -> fromMaybe TAny (qualified defs name)
    -- During inference the placeholders are the evidence sites.
    -- Resolving an unbound name here would erase it before matching.
    TTemplate _ _ | matching -> materialize env ty
    TTemplate head ps | depth < 64 ->
      Template.reduce (stringOperand (depth + 1) env path) head ps
    TObject fs | depth < 64 && hasComputedObj ty fs ->
      let field f = resolveField (go (depth + 1) Map.empty path) (mapField (materialize env) f)
      in TObject (map field fs)
    TTuple ro xs | depth < 64 && A.any restSlot xs ->
      let -- Check the running length before concatenating. Stop the
          -- traversal at the first failed operand even for shared aliases.
          -- The argument scope and alias path are fixed for this tuple.
          -- A repeated unqualified rest reference has exactly one value.
          -- Never reuse applications with potentially distinct arguments.
          operand cache t = case t of
            TNamed _ name [] -> case Map.lookup name cache of
              Just value -> { cache, value }
              Nothing ->
                let value = go (depth + 1) env path t
                in { cache: Map.insert name value cache, value }
            _ -> { cache, value: go (depth + 1) env path t }
          flatten i count chunks cache = case A.index xs i of
            Nothing -> normalizeTuple ro (A.concat chunks)
            -- Resolve each spread from its declaring scope. Substituting
            -- before expansion would mark nested uses of the same generic
            -- alias as recursive even in finite expressions like F<F<T>>.
            Just slot -> case slot of
              TSlot pos n o true t ->
                let result = operand cache t
                in case result.value of
                  TNever -> TNever
                  TTupleOverflow -> TTupleOverflow
                  TTuple _ ts | tupleOverflow count (A.length ts) -> TTupleOverflow
                  TTuple _ ts -> flatten (i + 1) (count + A.length ts) (A.snoc chunks ts) result.cache
                  actual -> flatten (i + 1) (count + 1) (A.snoc chunks [TSlot pos n o true actual]) result.cache
              t -> flatten (i + 1) (count + 1) (A.snoc chunks [materialize env t]) cache
      in flatten 0 0 [] Map.empty
    TMapped _ | depth >= 64 -> TAny
    TMapped raw -> case materialize env ty of
      TMapped m ->
        let expand = go (depth + 1) Map.empty path
            emptyDomain d k
              | d >= 8 = false
              | otherwise = case expand k of
                  TNever -> true
                  TIntersection parts -> A.any (emptyDomain (d + 1)) parts
                  TUnion parts -> not (A.null parts) && A.all (emptyDomain (d + 1)) parts
                  TNamed _ n [] | Just (Parameter bound) <- Map.lookup n defs ->
                    emptyDomain (d + 1) bound
                  _ -> false
            -- Resolve the source with the caller's alias arguments. Substituting
            -- first can mistake the inner F in F<F<X>> for a declaration cycle.
            owner = case raw.keys of
              TKeyOf base -> projectionOwner (resolveAt false (depth + 1) path) defs (go (depth + 1) env path base)
              _ -> TInfer
            generic = case raw.keys of
              TKeyOf (TNamed _ name []) -> Map.member name env
              _ -> false
            reduceOne o mCur g = case shape of
              SelectMember key -> fromMaybe (Mapped.reduce o expand g raw mCur) (Mapped.reduceMember key o expand g raw mCur)
              SelectOwnMember key -> fromMaybe (Mapped.reduce o expand g raw mCur) (Mapped.reduceMember key o expand g raw mCur)
              _ -> Mapped.reduce o expand g raw mCur
            armMapped part = case raw.keys of
              TKeyOf (TNamed _ name []) | Map.member name env ->
                case materialize (Map.insert name (AliasArgument part Map.empty []) env) ty of
                  TMapped mPart -> mPart
                  _ -> m
              _ -> m
            isEmptyMapped m' =
              if inferred m'.rename then emptyDomain 0 m'.keys
              else emptyDomain 0 m'.rename
                || (emptyDomain 0 m'.keys && not (Conditional.pending (Map.delete m'.name defs) m'.rename))
        in case owner of
             TUnion parts | generic -> union (map (\part ->
               let resolvedPart = expand part
               in case reduceOne resolvedPart (armMapped resolvedPart) true of
                 TMapped m' | isEmptyMapped m' -> TObject []
                 res -> res) parts)
             _ -> case reduceOne owner m generic of
               TMapped m' | isEmptyMapped m' -> TObject []
               res -> res
      other -> other
    TConditional _ _ _ _ _ | depth >= 64 -> TAny
    TConditional _ probe _ _ _
      | TNamed at n [] <- probe, Map.member n env
      , TConditional binder raw pat yes no <- conditionBody env n at ty ->
          -- A nested application such as Strip<Strip<S>> belongs to
          -- the argument's original alias path, not the outer body.
          let found = evidence (depth + 1) env path raw probe
          in conditional shape depth path (Just found.original) (TConditional binder found.tested pat yes no)
      | not (isPreserve shape) && not (Map.isEmpty env) ->
          let mat = materialize env ty
          in reuseStep 2 defs ((if matching then 1024 else 0) + depth) path mat evalConditionalStatic
      | otherwise -> conditional shape depth path Nothing (materialize env ty)
    TInstantiation _ _ | depth >= 64 -> TAny
    TInstantiation target args ->
      let expand = go (depth + 1) Map.empty path
          value = go (depth + 1) env path target
          types = map (\a -> a { ty = materialize env a.ty }) args
          result = specialize expand value types
      in case value of
        TFunction _ _ _ | A.null result.candidates && not (isAny value) -> TObject []
        _ -> result.ty
    -- Keep the intrinsic query for declarations. Resolve members against
    -- the global library, even when an importer shadows the value.
    TQuery (-2) "globalThis" [] -> go (depth + 1) env path (Library.reference "Window")
    TQuery at name parts ->
      -- A member may refer back to its owner. Only revisiting the same
      -- projection is a cycle, e.g. typeof node.next can yield typeof node.
      let key = queryKey name <> if A.null parts then "" else show parts
          expand = go (depth + 1) Map.empty (A.cons key path)
      in if depth >= 64 || markAliasCheck key (A.elem key path) then TAny
         else expand (queryTarget defs expand at name parts).ty
    -- A projection may re-enter the same property after leaving the
    -- owner's alias path. Bound expansion independently of that path.
    TKeyOf _ | depth >= 64 -> TAny
    TKeyOf t -> keyType (go (depth + 1) Map.empty path) (go (depth + 1) env path t)
    TIndexed _ _ _ | depth >= 64 -> TAny
    TIndexed at owner key -> case projected depth env path owner key of
      Nothing ->
        let matOwner = materialize env owner
            matKey = materialize env key
            simOwner = case owner of
              TIndexed _ _ _ -> go (depth + 1) env path owner
              _ -> matOwner
        in TIndexed at simOwner matKey
      Just item -> go (depth + 1) Map.empty path item
    TUnion ts -> TUnion (components defs true (members env ts))
    TIntersection ts ->
      let -- Intersecting with {} removes null and undefined. Reduce a
          -- concrete projection before testing individual union arms,
          -- preserving `env` so homomorphic mapped types like
          -- `Simplify<T> = { [K in keyof T]: T[K] } & {}` stay generic.
          nonNull envCur t = case step shape (depth + 1) envCur path t of
            TNull -> TNever
            TUndefined -> TNever
            TUnion choices -> union (map restrict choices)
            actual -> restrict actual
          restrict = case _ of
            TNull -> TNever
            TUndefined -> TNever
            TUnknown -> TObject []
            t@(TNamed _ _ _) -> TIntersection [t, TObject []]
            t@(TIndexed _ _ _) -> TIntersection [t, TObject []]
            t@(TConditional _ _ _ _ _) -> TIntersection [t, TObject []]
            t -> t
          isDirectNever = case _ of
            TNever -> true
            TNamed site n [] | site /= -2 -> case Map.lookup n defs of
              Just (AliasBody [] TNever _ _ _) -> true
              _ -> false
            _ -> false
          hasLiteral d t
            | d >= 4 = false
            | otherwise = case t of
                TLiteral _ _ -> true
                TEnumMember _ _ _ _ -> true
                TUnion us -> A.any (hasLiteral (d + 1)) us
                _ -> false
      in case ts of
        [t, TObject []] | depth < 64 -> nonNull env t
        [TObject [], t] | depth < 64 -> nonNull env t
        _ ->
          let rawParts = components defs false (members env ts)
              hasCond = depth < 64 && A.any (\p -> case p of
                TConditional _ _ _ _ _ -> true
                _ -> false) rawParts
              reduceCond = case _ of
                c@(TConditional _ _ _ _ _) -> step Expand (depth + 1) Map.empty path c
                p -> p
              parts = if hasCond then components defs false (map reduceCond rawParts) else rawParts
          in if A.any isDirectNever parts then TNever
             else if A.any isAny parts && not (A.any (hasLiteral 0) parts) then TAny
             else case parts of
               [t, TObject []] | depth < 64 -> nonNull Map.empty t
               [TObject [], t] | depth < 64 -> nonNull Map.empty t
               _ -> fromMaybe (TIntersection parts) (objectProduct defs parts)
    _ -> materialize env ty

-- Template substitutions, numeric coercion and concatenation also
-- reject a possible symbol in a union or type parameter constraint.
includesSymbol :: Definitions -> Type -> Boolean
includesSymbol defs = go []
  where
  go path t = case t of
    TSymbol -> true
    TUnique _ _ -> true
    TUnion ts -> A.any (go path) ts
    TIntersection ts -> A.any (go path) ts
    TNamed _ name _ | not (A.elem name path), A.length path < 64 -> go (A.cons name path) (apparent defs t)
    _ -> false

-- Read operations may use a type parameter's constraint. Assignment into
-- that same parameter still requires the exact type selected by the caller.
apparent :: Definitions -> Type -> Type
apparent = Structural.apparentWith resolve

apparentMember :: Definitions -> String -> Type -> Type
apparentMember defs name = Structural.apparentWith (\d t -> resolveMember d name t) defs

apparentOwnMember :: Definitions -> String -> Type -> Type
apparentOwnMember defs name = Structural.apparentWith (\d t -> resolveOwnMember d name t) defs
