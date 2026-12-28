module Typurs.Check.Mapped (reduce, reduceMember, primitive, readonly, sequenceBound, indexTemplate, indexValues, uniformIndex, genericIndex, parameterRead, knownMember, preservesKeys, filtersKeys, filteredKeyDomain, identitySource) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust, maybe)
import Data.Traversable (traverse)
import Typurs.Check.TypeModel
import Typurs.Memo (sameTypeRef)
import Typurs.Syntax (Definition(..), Type(..), Field, FieldKind(..), Mapped)

readonly :: Type -> Type
readonly = case _ of
  TTuple info xs -> TTuple (info { readonly = true }) xs
  TArray t -> TReadonlyArray t
  TObject fs -> TObject (map (copyReadonly true) (A.filter isPublic fs))
  TUnion ts -> TUnion (map readonly ts)
  TIntersection ts -> TIntersection (map readonly ts)
  t -> t

-- Each ordinary key has one source member and produces one result member.
-- Keep declaration order. Overloads, non-public properties, signatures and
-- symbols need the general keyof and projection rules.
distinctNames :: Array Field -> Boolean
distinctNames fs =
  let names = A.sort (map _.name fs)
      unique i = case A.index names i, A.index names (i + 1) of
        Just x, Just y -> x /= y && unique (i + 1)
        _, _ -> true
  in A.all (\f -> isNamed f && isPublic f) fs && unique 0

-- A remapping can emit many properties with the same name. Group them
-- once and restore first occurrence order, including for numeric keys.
-- Unions use the source order too, so both rendering and overload order
-- stay deterministic. Computed and index keys retain sameField semantics.
mergeFields :: Array Field -> Array Field
mergeFields fields
  | A.length fields > 16 && A.all isNamed fields =
      let collect state f = case Map.lookup f.name state.groups of
            Nothing ->
              { order: Cons f state.order, groups: Map.insert f.name Nil state.groups }
            Just rest -> state { groups = Map.insert f.name (Cons f.ty rest) state.groups }
          grouped = foldl collect { order: Nil, groups: Map.empty } fields
          finish f = case Map.lookup f.name grouped.groups of
            Just rest@(Cons _ _) -> f { ty = union (A.cons f.ty (A.fromFoldable (List.reverse rest))) }
            _ -> f
      in map finish (A.fromFoldable (List.reverse grouped.order))
  | otherwise = foldl add [] fields
  where
  add fs f = case A.find (sameField f) fs of
    Nothing -> A.snoc fs f
    Just old ->
      let merged = old { ty = union [old.ty, f.ty] }
      in map (\v -> if sameField v f then merged else v) fs

-- Homomorphic instantiations preserve primitive inputs, including
-- literals. A concrete mapped declaration over keyof string still maps
-- the string's members.
primitive :: Type -> Boolean
primitive = case _ of
  TString -> true
  TBoolean -> true
  TNumber -> true
  TBigInt -> true
  TSymbol -> true
  TUnique _ _ -> true
  TNull -> true
  TUndefined -> true
  TVoid -> true
  TLiteral _ _ -> true
  TEnumMember _ _ _ _ -> true
  TNever -> true
  _ -> false

-- Read T[K] before passing it on as an argument to another alias. This
-- keeps the declaration behind a projected generic visible to infer, and
-- avoids building an ever larger chain of indexed accesses in recursive
-- maps. Match the original binders, before alias substitution. Recurse only
-- through unbound positions. A conditional binds infer names only inside
-- its branches, so its indexed test can use the same member evidence.
application :: Type -> Boolean -> Mapped -> Mapped -> Type -> Type -> Type -> Type -> Type
application owner ownerHasKey raw m key item = go
  where
  ordinary f = case f.kind of
    NamedKey -> true
    ReadonlyKey -> true
    _ -> false
  subst v = if not ownerHasKey && sameTypeRef v owner then v else replaceSingle m.name key v
  go original value = case original, value of
    _, _ | not ownerHasKey && sameTypeRef value owner -> value
    TIndexed _ (TNamed _ base []) (TNamed _ k []), _
      | TKeyOf (TNamed _ source []) <- raw.keys
      , source == base && base /= k && k == m.name -> item
    TIndexed _ base (TNamed _ k []), _
      | TKeyOf source <- raw.keys
      , sameType source base && k == m.name -> item
    -- A conditional or an outer alias can have substituted a concrete
    -- object for the owner before this map runs. Project the requested
    -- member before substituting the key, even for a different object.
    -- The selected field may itself refer to the current key.
    _, TIndexed _ obj@(TObject fields) (TNamed _ k [])
      | k == m.name, TLiteral label _ <- key
      , A.all ordinary fields, Just field <- readFieldObj obj (unquote label) fields ->
          optional field.optional (subst field.ty)
    TIndexed _ ownerOrig index, TIndexed at target prop ->
      TIndexed at (go ownerOrig target) (go index prop)
    TConditional _ rawTest rawPat rawYes rawNo, TConditional binder actual pattern yes no ->
      let infs = if hasInference pattern then inferences pattern else []
          keyShadowed = binder == m.name || A.any (\p -> p.name == m.name) infs
          itemCapturedByBinder = binder /= "" && mayReferTo (_ == binder) item
          itemCapturedByInf = not (A.null infs) && A.any (\p -> mayReferTo (_ == p.name) item) infs
          test' = go rawTest actual
      in if keyShadowed then
           case subst (TConditional binder TInfer pattern yes no) of
             TConditional _ _ pat positive negative -> TConditional binder test' pat positive negative
             _ -> subst value
         else
           let pat' = if itemCapturedByBinder then subst pattern else go rawPat pattern
               yes' = if itemCapturedByBinder || itemCapturedByInf then subst yes else go rawYes yes
               no' = if itemCapturedByBinder then subst no else go rawNo no
           in TConditional binder test' pat' yes' no'
    TNamed _ name params, TNamed pos ty args
      | name == ty && name /= m.name && not (A.null params) && A.length params == A.length args ->
        TNamed pos ty (A.zipWith (\p a -> a { ty = go p.ty a.ty }) params args)
    TUnion xs, TUnion ys | A.length xs == A.length ys -> union (A.zipWith go xs ys)
    TIntersection xs, TIntersection ys | A.length xs == A.length ys -> intersectTypes (A.zipWith go xs ys)
    TArray x, TArray y -> TArray (go x y)
    TReadonlyArray x, TReadonlyArray y -> TReadonlyArray (go x y)
    _, _ -> subst value

-- For a conditional key filter, neighbouring properties can ask the
-- same assignability question. Compare both operands after substituting
-- the key. Only the decision carries over to the next property. Its
-- name, value and modifiers still come from that property.
type FilterDecision = { test :: Type, bound :: Type, positive :: Boolean, keep :: Boolean }

filterKey :: (Type -> Type) -> Array FilterDecision -> Type -> Type ->
  { decisions :: Array FilterDecision, name :: Type }
filterKey expand previous key query = case query of
  TConditional "" test bound yes TNever | sameArgument yes key -> decide true test bound
  TConditional "" test bound TNever no | sameArgument no key -> decide false test bound
  _ -> { decisions: previous, name: expand query }
  where
  decide positive test bound = case A.find (\old -> old.positive == positive && sameArgument old.test test && sameArgument old.bound bound) previous of
    Just old ->
      { decisions: previous, name: if old.keep then key else TNever }
    Nothing ->
      let add keep = if A.length previous < 16 then A.snoc previous { test, bound, positive, keep } else previous
      in case expand query of
        TNever -> { decisions: add false, name: TNever }
        name | sameArgument name key -> { decisions: add true, name }
        name -> { decisions: previous, name }

-- A homomorphic map copies modifiers from its source unless the syntax
-- explicitly adds or removes them. Indexing an optional field while
-- removing '?' removes the undefined introduced by that optional field.
reduce :: Type -> (Type -> Type) -> Boolean -> Mapped -> Mapped -> Type
reduce owner expand generic raw m =
  let ro inherited = if m.readonly == "" then inherited else m.readonly /= "-readonly"
      opt inherited = mappedOptional m.optional inherited
      property key = case owner, key of
        TObject fs, TLiteral literal _ | Just field <- readFieldObj owner (unquote literal) fs -> Just field
        TObject fs, _ -> indexField expand key fs
        _, _ -> Nothing
      present t = case expand t of
        TUndefined -> false
        _ -> true
      required inherited v
        | inherited && m.optional == "-?" = case expand v of
            TUnion choices -> union (A.filter present choices)
            actual -> actual
        | otherwise = v
      specialize k = replaceSingle m.name k
      ownerHasKey = mayReferTo (_ == m.name) owner
      -- For an identity projection the materialized member already carries
      -- the value of T[K]. Reprojecting it separately for every key would
      -- repeatedly reconstruct the same nested mapped intersection.
      direct = case m.keys, m.value of
        TKeyOf base, TIndexed _ item (TNamed _ n []) -> n == m.name && sameType base item
        _, _ -> false
      template origin k original current =
        let applyItem t = application owner ownerHasKey raw m k t original current
        in case origin of
          Just f -> applyItem (optional f.optional f.ty)
          Nothing -> case owner, k of
            TAny, _ -> applyItem TAny
            TArray t, TNumber -> applyItem t
            TReadonlyArray t, TNumber -> applyItem t
            TTuple _ _, _ -> case project expand owner k of
              Just t -> applyItem t
              Nothing -> specialize k current
            _, _ -> specialize k current
      value origin k =
        let v = case origin of
              Just f | direct -> f.ty
              _ -> template origin k raw.value m.value
        in required (maybe false _.optional origin) v
      keyOf f = if f.numeric then TLiteral f.name TNumber else TLiteral (show f.name) TString
      mapped f =
        let kind = if ro (isReadonly f) then ReadonlyKey else NamedKey
        in f { at = -1, kind = kind, optional = opt f.optional, ty = value (Just f) (keyOf f) }
      emit _ _ TNever = []
      emit origin key renamed =
        let result = recordType expand renamed (value origin key)
            modify f =
              let prop = copyReadonly (ro (maybe false isReadonly origin)) f
                  isOpt = opt (maybe false _.optional origin)
              in case prop.kind of
                IndexKey _ _ -> prop { optional = false, ty = optional isOpt prop.ty }
                _ -> prop { optional = isOpt }
        in case result of
          TObject fs -> map modify fs
          _ -> []
      rename origin key = template origin key raw.rename m.rename
      fields origin key = emit origin key (if inferred m.rename then key else expand (rename origin key))
      remap fs = case m.rename of
        TConditional "" _ _ _ _ ->
          let step state f =
                let origin = Just f
                    key = keyOf f
                    result = filterKey expand state.decisions key (rename origin key)
                in { decisions: result.decisions, rows: Cons (emit origin key result.name) state.rows }
              grouped = foldl step { decisions: [], rows: Nil } fs
          in A.concat (A.fromFoldable (List.reverse grouped.rows))
        _ -> A.concatMap (\f -> fields (Just f) (keyOf f)) fs
      make keys = TObject (mergeFields (A.concatMap (\key -> fields (property key) key) keys))
      member k = optional (opt false) (value Nothing k)
      -- Tuple wrappers are structural. Apply the template to the value
      -- inside each slot and preserve the label and arity. A rest slot
      -- contains a sequence of mapped elements, not one mapped array.
      tupleMember i slot =
        let key = TLiteral (show (show i)) TString
        in case slot of
          TSlot pos label inherited false _ ->
            TSlot pos label (opt inherited) false (required inherited (value Nothing key))
          TSlot pos label _ true (TArray _) ->
            TSlot pos label false true (TArray (member key))
          TSlot pos label _ true (TReadonlyArray _) ->
            TSlot pos label false true (TReadonlyArray (member key))
          _ -> if opt false then TSlot { at: -1, start: -1 } "" true false (value Nothing key)
               else required false (value Nothing key)
      -- A restricted mapped domain such as keyof T & keyof Schema
      -- can enumerate a finite constituent once all domains are known.
      choices (TUnion ts) = ts
      choices TNever = []
      choices t = [t]
      finite (TLiteral _ _) = true
      finite (TUnique _ _) = true
      finite _ = false
      closed t = finite t || case t of
        TString -> true
        TNumber -> true
        TSymbol -> true
        _ -> false
      matches k t = sameType k t || case k of
        TLiteral _ base -> sameType base t
        TUnique _ _ -> sameType TSymbol t
        _ -> false
      restricted parts =
        let domains = map (choices <<< expand) parts
            intersectPair xs ys = A.concatMap (\a -> A.concatMap (\b ->
              if matches a b then [a] else if matches b a then [b] else []) ys) xs
        in if A.all (A.all closed) domains then
             case A.uncons domains of
               Just { head, tail } ->
                 let kept = A.nubByEq sameType (foldl intersectPair head tail)
                 in make kept
               Nothing -> TMapped m
           else TMapped m
      -- A numeric and a string key, or members of different enums,
      -- can denote the same property. Combine their key types before
      -- applying the value template, so arrays and other containers
      -- have one element type containing every contributing key.
      propertyKeys key = case expand key of
        TUnion parts -> parts
        other -> [other]
      namedKey (TLiteral _ _) = true
      namedKey (TEnumMember _ _ { literal: Just _ } _) = true
      namedKey _ = false
      group keys =
        let entry key = case recordType expand key key of
              TObject fs -> fs
              _ -> []
            finish f = (copyReadonly (ro false) f) { ty = value Nothing f.ty, optional = opt false }
        in TObject (map finish (mergeFields (A.concatMap entry keys)))
      -- Homomorphic maps visit declared index signatures. A string
      -- index accepts numeric reads without declaring a second index.
      domain _ = case owner of
        TObject members ->
          let key f = case f.kind of
                IndexKey _ k -> expand k
                _ -> keyType expand (TObject [f])
          in union (map key members)
        _ -> expand m.keys
      mappableObject fs =
        let named = A.filter isNamed fs
            okOther f = case f.kind of
              IndexKey _ _ -> true
              ComputedKey _ _ -> true
              ComputedMethod _ -> true
              CallKey -> true
              ConstructKey -> true
              MergedCallKey _ -> true
              _ -> isNamed f
        in A.all (\f -> okOther f && isPublic f) fs && distinctNames named
      mappedAny f = case f.kind of
        CallKey -> Nothing
        ConstructKey -> Nothing
        MergedCallKey _ -> Nothing
        IndexKey r k -> Just (f { at = -1, kind = IndexKey (ro r) k, optional = false, ty = optional (opt false) (value (Just f) k) })
        ComputedKey _ k -> Just (f { at = -1, kind = ComputedKey (ro (isReadonly f)) k, optional = opt f.optional, ty = value (Just f) k })
        ComputedMethod k -> Just (f { at = -1, kind = ComputedKey (ro false) k, optional = opt f.optional, ty = value (Just f) k })
        _ -> Just (mapped f)
  in case owner of
    _ | generic && primitive owner -> owner
    TObject fs | distinctNames fs ->
      if inferred m.rename then TObject (map mapped fs)
      else TObject (mergeFields (remap fs))
    TObject fs | inferred m.rename && mappableObject fs ->
      TObject (A.mapMaybe mappedAny fs)
    TTuple frozen xs | inferred m.rename ->
      TTuple (frozen { readonly = ro frozen.readonly }) (A.mapWithIndex tupleMember xs)
    TArray _ | inferred m.rename ->
      if ro false then TReadonlyArray (member TNumber) else TArray (member TNumber)
    TReadonlyArray _ | inferred m.rename ->
      if ro true then TReadonlyArray (member TNumber) else TArray (member TNumber)
    TIntersection parts | inferred m.rename
      , A.any (\p -> case expand p of
          TArray _ -> true
          TReadonlyArray _ -> true
          _ -> false) parts ->
      let mapPart p = case expand p of
            TArray t ->
              let elem = optional (opt false) (application owner ownerHasKey raw m TNumber t raw.value m.value)
              in if ro false then TReadonlyArray elem else TArray elem
            TReadonlyArray t ->
              let elem = optional (opt false) (application owner ownerHasKey raw m TNumber t raw.value m.value)
              in if ro true then TReadonlyArray elem else TArray elem
            TObject fs | distinctNames fs -> TObject (map mapped fs)
            TObject fs -> TObject (mergeFields (remap fs))
            other -> other
      in TIntersection (map mapPart parts)
    _ ->
      let openDomain = case _ of
            TKeyOf _ -> true
            TNamed _ _ _ -> true
            TConditional _ _ _ _ _ -> true
            _ -> false
          deferredKeyOf = case _ of
            TKeyOf _ -> true
            _ -> false
          openRename = not (inferred m.rename) && not (mayReferTo (_ == m.name) m.rename) && openDomain (expand m.rename)
      in if openRename then TMapped m else case domain unit of
      d | openDomain d -> TMapped m
      TIntersection parts | TIntersection _ <- m.keys -> restricted parts
      TUnion keys -> case union (map expand keys) of
        TUnion expKeys | not (A.null expKeys) && A.all deferredKeyOf expKeys -> TMapped m
        d | openDomain d -> TMapped m
        TUnion expKeys | TInfer <- owner, inferred m.rename
          , members <- A.concatMap propertyKeys expKeys, A.all namedKey members -> group members
        TUnion expKeys -> make expKeys
        key -> make [key]
      key -> make [key]

-- Project a single named property from a mapped type without evaluating
-- the template for unrelated keys. Returns Nothing when key remapping or
-- non-object/open domains require full materialization.
reduceMember :: String -> Type -> (Type -> Type) -> Boolean -> Mapped -> Mapped -> Maybe Type
reduceMember targetKey owner expand generic raw m
  | generic && primitive owner = Just owner
  | not (inferred m.rename) = Nothing
  | otherwise =
      let ro inherited = if m.readonly == "" then inherited else m.readonly /= "-readonly"
          opt inherited = mappedOptional m.optional inherited
          present t = case expand t of
            TUndefined -> false
            _ -> true
          required inherited v
            | inherited && m.optional == "-?" = case expand v of
                TUnion choices -> union (A.filter present choices)
                actual -> actual
            | otherwise = v
          specialize k = replaceSingle m.name k
          ownerHasKey = mayReferTo (_ == m.name) owner
          direct = case m.keys, m.value of
            TKeyOf base, TIndexed _ item (TNamed _ n []) -> n == m.name && sameType base item
            _, _ -> false
          value origin k =
            let v = case origin of
                  Just f | direct -> f.ty
                  Just f -> application owner ownerHasKey raw m k (optional f.optional f.ty) raw.value m.value
                  Nothing -> specialize k m.value
            in required (maybe false _.optional origin) v
          keyOf f = if f.numeric then TLiteral f.name TNumber else TLiteral (show f.name) TString
          mapped f =
            let kind = if ro (isReadonly f) then ReadonlyKey else NamedKey
            in f { at = -1, kind = kind, optional = opt f.optional, ty = value (Just f) (keyOf f) }
          nonEmptySentinel =
            TObject [{ at: -1, name: "@nonempty", ty: TUnknown, optional: true, numeric: false, kind: NamedKey }]
          propertyKeys key = case expand key of
            TUnion parts -> parts
            other -> [other]
          namedKey (TLiteral _ _) = true
          namedKey (TEnumMember _ _ { literal: Just _ } _) = true
          namedKey _ = false
          matchesTarget = case _ of
            TLiteral rawLit _ -> unquote rawLit == targetKey
            TEnumMember _ _ { literal: Just rawLit } _ -> unquote rawLit == targetKey
            _ -> false
          group keys =
            let entry key = case recordType expand key key of
                  TObject fs -> fs
                  _ -> []
                finish f = (copyReadonly (ro false) f) { ty = value Nothing f.ty, optional = opt false }
            in TObject (map finish (mergeFields (A.concatMap entry keys)))
      in case owner of
        TObject fs | distinctNames fs ->
          case A.find (\f -> f.name == targetKey) fs of
            Just f -> Just (TObject [mapped f])
            Nothing -> Just (if A.null fs then TObject [] else nonEmptySentinel)
        TInfer -> case expand m.keys of
          TUnion keys
            | members <- A.concatMap propertyKeys keys, A.all namedKey members ->
                let hits = A.filter matchesTarget members
                in if A.null hits then Just (if A.null members then TObject [] else nonEmptySentinel)
                   else Just (group hits)
          key | namedKey key ->
            if matchesTarget key then Just (group [key])
            else Just nonEmptySentinel
          _ -> Nothing
        _ -> Nothing

-- Homomorphic maps of constrained type parameters still have the shape
-- of a sequence when every constituent of the constraint is a sequence.
-- Use this view only as a source bound. The generic map itself has to
-- survive in the declaration and on the target side of assignments.
sequenceBound :: Definitions -> (Type -> Type) -> Type -> Maybe Type
sequenceBound defs expand = mapped [] 0
  where
  -- Inspect the original alias template before resolving its keys. An
  -- outer map of another generic map has no concrete key set yet.
  mapped _ depth _ | depth >= 32 = Nothing
  mapped seen depth (TNamed _ name args)
    | Just (AliasBody ps (TMapped raw) _ _ _) <- lookupDef name defs
    , TMapped actual <- substitute (instantiate ps (map _.ty args)) (TMapped raw) =
        apply seen depth raw actual
    | not (A.elem name seen), Just (AliasBody ps body@(TNamed _ _ _) _ _ _) <- lookupDef name defs =
        mapped (A.cons name seen) (depth + 1) (substitute (instantiate ps (map _.ty args)) body)
  mapped seen depth (TMapped m) = apply seen depth m m
  mapped _ _ _ = Nothing
  apply seen depth raw m
    | TKeyOf owner <- m.keys, inferred m.rename =
        let transform t = reduce t expand true raw m
        in case base seen (depth + 1) owner of
          Just (TUnion ts) -> Just (union (map transform ts))
          Just t -> Just (transform t)
          Nothing -> Nothing
    -- An identity name clause creates an object, but leaves every
    -- sequence method intact. Its structural view follows the declared
    -- methods, even if a modifier changed the writability of slots.
    | Just owner <- identitySource m = base seen (depth + 1) owner
    | otherwise = Nothing
  base _ depth _ | depth >= 32 = Nothing
  base seen depth t = case t of
    TNamed _ name [] | Just (Parameter bound) <- lookupDef name defs, not (inferred bound) ->
      if A.elem name seen then Nothing else base (A.cons name seen) (depth + 1) bound
    TNamed _ name _ | Just (AliasBody _ (TMapped _) _ _ _) <- lookupDef name defs -> mapped seen depth t
    _ -> case expand t of
      u@(TArray _) -> Just u
      u@(TReadonlyArray _) -> Just u
      u@(TTuple _ _) -> Just u
      TUnion ts -> map union (traverse (base seen (depth + 1)) ts)
      u@(TMapped _) -> mapped seen depth u
      _ -> Nothing

-- A constant mapped template can be compared before its key parameter
-- is instantiated. Keep the domain distinct from a dictionary signature:
-- the latter does not require the presence of every eventual string key.
type UniformIndex = { keys :: Type, value :: Type, optional :: Boolean }

uniformIndex :: Definitions -> (Type -> Type) -> Type -> Maybe UniformIndex
uniformIndex defs expand = inspect []
  where
  inspect seen _ | A.length seen >= 32 = Nothing
  inspect _ (TNamed _ "Record" [k, t]) | not (memberDef "Record" defs) =
    Just { keys: expand k.ty, value: t.ty, optional: false }
  inspect seen (TNamed _ n args)
    | not (A.elem n seen), Just (AliasBody ps body _ _ _) <- lookupDef n defs =
        inspect (A.cons n seen) (substitute (instantiate ps (map _.ty args)) body)
  inspect _ (TMapped m) | inferred m.rename
    , not (mayReferTo (_ == m.name) m.value) =
        Just { keys: expand m.keys, value: m.value, optional: mappedOptional m.optional false }
  inspect _ _ = Nothing

genericIndex :: Definitions -> (Type -> Type) -> Type -> Maybe UniformIndex
genericIndex defs expand target =
  let generic view = case view.keys of
        TNamed _ n [] | Just (Parameter _) <- lookupDef n defs -> Just view
        _ -> Nothing
  in case target of
    TObject [{ kind: IndexKey _ k, ty, optional }] -> generic { keys: expand k, value: ty, optional }
    TMapped m | TNamed _ _ [] <- m.keys -> uniformIndex defs expand target >>= generic
    _ -> Nothing

-- Generic keyof maps have no enumerable fields yet. Against a string
-- dictionary, check the template for an arbitrary key, even when some
-- known properties have already been exposed by an intersection.
indexTemplate :: Definitions -> (Type -> Type) -> Type -> Maybe Type
indexTemplate defs expand = inspect []
  where
  inspect seen _ | A.length seen >= 32 = Nothing
  inspect seen (TNamed _ name args)
    | not (A.elem name seen), Just (AliasBody ps body _ _ _) <- lookupDef name defs =
        case body of
          TMapped _ -> inspect (A.cons name seen) (substitute (instantiate ps (map _.ty args)) body)
          TNamed _ _ _ -> inspect (A.cons name seen) (substitute (instantiate ps (map _.ty args)) body)
          _ -> Nothing
  inspect _ (TMapped m) | TKeyOf owner <- m.keys, open owner =
    let -- Preserve the binder's scope. An unrelated indexed read or
        -- conditional cannot be evaluated with an unbound key.
        replaceKey name = if name == m.name then Just m.keys else Nothing
        template = case _ of
          TNamed _ key [] | key == m.name -> Just m.keys
          TIndexed _ base (TNamed _ key []) | key == m.name && sameType base owner ->
            Just (indexValues defs expand owner)
          TUnion parts -> map union (traverse template parts)
          TIntersection parts -> map intersectTypes (traverse template parts)
          t | not (needsSubstitution replaceKey t) -> Just t
          _ -> Nothing
    in map (optional (mappedOptional m.optional false)) (template m.value)
  inspect _ _ = Nothing
  open (TNamed _ name []) | Just (Parameter _) <- lookupDef name defs = true
  open (TIntersection parts) = A.any open parts
  open (TUnion parts) = A.any open parts
  open _ = false

-- Subtypes may introduce more keys than the currently visible fields.
-- A string index covers those additions. Other signatures and named
-- members, including symbol keys, can contribute further value types.
indexValues :: Definitions -> (Type -> Type) -> Type -> Type
indexValues defs expand = values 0 []
  where
  values d seen _ | d >= 16 || A.length seen >= 32 = TUnknown
  values d seen t = case expand t of
    TNamed _ name [] | Just (Parameter bound) <- lookupDef name defs, not (inferred bound) ->
      if A.elem name seen then TUnknown else values (d + 1) (A.cons name seen) bound
    TIntersection parts -> intersectTypes (map (values (d + 1) seen) parts)
    TUnion parts -> union (map (values (d + 1) seen) parts)
    TObject fs | A.any stringIndex fs -> union (map (\f -> optional f.optional f.ty) fs)
    _ -> TUnknown
  stringIndex f = case f.kind of
    IndexKey _ k -> indexAccepts (expand k) TString
    _ -> false

-- A key that still denotes its original parameter can select a mapped
-- value before the domain is enumerated. Widening K to its constraint
-- here would conflate two unrelated parameters with the same bound.
preservesKeys :: Mapped -> Boolean
preservesKeys m = case m.rename of
  TNamed _ name [] -> name == m.name
  _ -> inferred m.rename

-- A key-remapping filter only keeps the original key or maps it to never.
filtersKeys :: (Definitions -> Type -> Type) -> Definitions -> Mapped -> Boolean
filtersKeys resolve defs m = preservesKeys m || kept 0 (resolve inner m.rename)
  where
  inner = Map.insert m.name (Parameter m.keys) defs
  kept depth _ | depth >= 8 = false
  kept _ TNever = true
  kept _ (TNamed _ name []) = name == m.name
  kept depth (TConditional binder probe test yes no) =
    let scope = if binder == "" then Map.empty else Map.singleton binder probe
        y' = if binder == "" then yes else substitute scope yes
        n' = if binder == "" then no else substitute scope no
    in not (A.any (\p -> p.name == m.name) (inferences test))
       && kept (depth + 1) (resolve inner y') && kept (depth + 1) (resolve inner n')
  kept depth (TUnion parts) = A.all (kept (depth + 1) <<< resolve inner) parts
  kept _ _ = false

-- Upper bound on `keyof owner` when `owner` is a key-filtering mapped type
-- or an intersection containing key-filtering mapped types (such as `Simplify<A & B>`).
filteredKeyDomain :: (Definitions -> Type -> Type) -> (Definitions -> Type -> Type) -> Definitions -> Type -> Maybe Type
filteredKeyDomain resolve apparent defs owner = case apparent defs owner of
  TMapped m | filtersKeys resolve defs m, not (isAny m.keys), not (sameType m.keys TUnknown) ->
    Just m.keys
  TIntersection parts ->
    let step part = case apparent defs part of
          TObject [] -> Just TNever
          TNonNullUnknown -> Just TNever
          TMapped m | filtersKeys resolve defs m, not (isAny m.keys), not (sameType m.keys TUnknown) ->
            Just m.keys
          _ -> Nothing
        results = map (\p -> case step p of
          Just k -> { changed: true, ty: k }
          Nothing -> { changed: false, ty: TKeyOf p }) parts
    in if A.any _.changed results then Just (union (map _.ty results)) else Nothing
  _ -> Nothing

atKey :: Mapped -> Type -> Type
atKey m key = optional (mappedOptional m.optional false) (substitute (Map.singleton m.name key) m.value)

parameterRead :: Definitions -> (Type -> Type) -> Type -> Type -> Maybe Type
parameterRead defs expand owner key = case key of
  TNamed _ name [] | Just (Parameter _) <- lookupDef name defs ->
    case owner of
      TMapped m | preservesKeys m && covers [] (expand m.keys) key -> Just (atKey m key)
      TObject fs -> A.findMap (case _ of
        {kind: IndexKey _ k, ty, optional: opt} | covers [] k key -> Just (optional opt ty)
        _ -> Nothing) fs
      _ -> Nothing
  TConditional binder probe _ yes no
    | (sameType no TNever && (sameType yes probe || (binder /= "" && sameType yes (TNamed (-1) binder []))))
      || (sameType yes TNever && (sameType no probe || (binder /= "" && sameType no (TNamed (-1) binder [])))) ->
        case owner of
          TMapped m | preservesKeys m && covers [] (expand m.keys) probe -> Just (atKey m key)
          _ -> Nothing
  _ -> Nothing
  where
  covers seen domain t = sameType domain t || case t of
    TNamed _ n [] | Just (Parameter bound) <- lookupDef n defs ->
      not (A.elem n seen) && not (inferred bound) && covers (A.cons n seen) domain (expand bound)
    TKeyOf y -> case domain of
      TKeyOf x -> sameType x y
      _ -> false
    _ -> false

-- The keys of a constrained object include its known members. Distribute
-- key filters over the requested literal only, so unknown keys remain
-- symbolic and an excluded property is never reintroduced.
type KnownMember = { ty :: Type, indexed :: Boolean }

knownMember :: (Type -> Type) -> (Type -> Type) -> Type -> Type -> Maybe KnownMember
knownMember expand apparent owner key = case key of
  TLiteral _ _ -> lookup 0 owner
  TString -> lookup 0 owner
  TNumber -> lookup 0 owner
  TUnique _ _ -> lookup 0 owner
  _ -> Nothing
  where
  -- A declared key is writable. A key supplied only by the index
  -- signature of the constraint is safe for reading but not writing.
  lookup d cur
    | d >= 16 = Nothing
    | otherwise = case cur of
        TMapped m | preservesKeys m, Just indexed <- includes 0 m.keys ->
          Just { ty: atKey m key, indexed }
        TObject fs -> A.findMap (case _ of
          {kind: IndexKey _ domain, ty, optional: opt} | Just indexed <- includes 0 domain ->
            Just { ty: optional opt ty, indexed }
          _ -> Nothing) fs
        TIntersection parts -> case A.mapMaybe (\p -> lookup (d + 1) (expand p)) parts of
          [] -> Nothing
          xs -> Just { ty: intersectTypes (map _.ty xs), indexed: A.all _.indexed xs }
        _ -> Nothing
  includes depth domain
    | depth >= 32 = Nothing
    | otherwise = case expand domain of
        TKeyOf base -> case apparent base of
          TObject fs
            | TLiteral raw _ <- key, isJust (readField (unquote raw) fs) -> Just false
            | isJust (indexField expand key fs) -> Just true
          TUnion arms ->
            let armHas u = case apparent u of
                  TObject fs
                    | TLiteral raw _ <- key, isJust (readField (unquote raw) fs) -> Just false
                    | isJust (indexField expand key fs) -> Just true
                  _ -> Nothing
                results = A.mapMaybe armHas arms
            in if not (A.null arms) && A.length results == A.length arms
               then Just (A.any identity results)
               else Nothing
          TMapped inner | preservesKeys inner -> includes (depth + 1) inner.keys
          _ -> Nothing
        TConditional binder input test yes no | binder /= "", Just indexed <- includes (depth + 1) input
          , sameType key (expand (TConditional binder key test yes no)) -> Just indexed
        TUnion choices -> A.findMap (includes (depth + 1)) choices
        _ -> Nothing

-- Identity maps can add readonly or remove optionality without losing
-- any members when read as their source type.
identitySource :: Mapped -> Maybe Type
identitySource m = case m.keys, m.value of
  TKeyOf owner, TIndexed _ base (TNamed _ name [])
    | preservesKeys m && not (mappedOptional m.optional false)
    , sameType owner base && name == m.name -> Just owner
  _, _ -> Nothing
