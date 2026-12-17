module Typurs.Check.Mapped (reduce, readonly) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Typurs.Check.TypeModel
import Typurs.Syntax (Type(..), Field, FieldKind(..), Mapped)

readonly :: Type -> Type
readonly = case _ of
  TTuple info xs -> TTuple (info { readonly = true }) xs
  TArray t -> TReadonlyArray t
  TObject fs -> TObject (map (copyReadonly true) fs)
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
application :: Mapped -> Mapped -> Type -> Type -> Type -> Type -> Type
application raw m key item = go
  where
  ordinary f = case f.kind of
    NamedKey -> true
    ReadonlyKey -> true
    _ -> false
  subst = substitute (Map.singleton m.name key)
  go original value = case original, value of
    TIndexed _ (TNamed _ base []) (TNamed _ k []), _
      | TKeyOf (TNamed _ source []) <- raw.keys
      , source == base && base /= k && k == m.name -> item
    -- A conditional or an outer alias can have substituted a concrete
    -- object for the owner before this map runs. Project the requested
    -- member before substituting the key, even for a different object.
    -- The selected field may itself refer to the current key.
    _, TIndexed _ (TObject fields) (TNamed _ k [])
      | k == m.name, TLiteral label _ <- key
      , A.all ordinary fields, Just field <- readField (unquote label) fields ->
          optional field.optional (subst field.ty)
    TIndexed _ owner index, TIndexed at target prop ->
      TIndexed at (go owner target) (go index prop)
    TConditional _ test@(TIndexed _ _ _) _ _ _, TConditional binder actual pattern yes no ->
      -- Substitute the branches with their own scopes. The replacement
      -- of the test must not capture a free name in the selected member.
      case subst (TConditional binder TInfer pattern yes no) of
        TConditional _ _ pat positive negative -> TConditional binder (go test actual) pat positive negative
        _ -> subst value
    TNamed _ name params, TNamed pos ty args
      | name == ty && name /= m.name && not (A.null params) && A.length params == A.length args ->
        TNamed pos ty (A.zipWith (\p a -> a { ty = go p.ty a.ty }) params args)
    TArray x, TArray y -> TArray (go x y)
    TReadonlyArray x, TReadonlyArray y -> TReadonlyArray (go x y)
    _, _ -> subst value

-- A homomorphic map copies modifiers from its source unless the syntax
-- explicitly adds or removes them. Indexing an optional field while
-- removing '?' removes the undefined introduced by that optional field.
reduce :: Type -> (Type -> Type) -> Boolean -> Mapped -> Mapped -> Type
reduce owner expand generic raw m =
  let ro inherited = if m.readonly == "" then inherited else m.readonly /= "-readonly"
      opt inherited = mappedOptional m.optional inherited
      property key = case owner, key of
        TObject fs, TLiteral literal _ | Just field <- readField (unquote literal) fs -> Just field
        TObject fs, _ -> indexField expand key fs
        _, _ -> Nothing
      present t = case expand t of
        TUndefined -> false
        _ -> true
      specialize k = substitute (Map.singleton m.name k)
      -- For an identity projection the materialized member already carries
      -- the value of T[K]. Reprojecting it separately for every key would
      -- repeatedly reconstruct the same nested mapped intersection.
      direct = case m.keys, m.value of
        TKeyOf base, TIndexed _ item (TNamed _ n []) -> n == m.name && sameType base item
        _, _ -> false
      template origin k original current =
        let applyItem t = application raw m k t original current
        in case origin of
          Just f -> applyItem (optional f.optional f.ty)
          Nothing -> case owner, k of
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
        in if m.optional == "-?" && maybe false _.optional origin then case expand v of
            TUnion choices -> union (A.filter present choices)
            actual -> actual
           else v
      keyOf f = if f.numeric then TLiteral f.name TNumber else TLiteral (show f.name) TString
      mapped f =
        let kind = if ro (isReadonly f) then ReadonlyKey else NamedKey
        in f { at = -1, kind = kind, optional = opt f.optional, ty = value (Just f) (keyOf f) }
      fields origin key =
        let renamed = if inferred m.rename then key else expand (template origin key raw.rename m.rename)
            result = recordType expand renamed (value origin key)
            modify f =
              let prop = copyReadonly (ro (maybe false isReadonly origin)) f
              in prop { optional = opt (maybe false _.optional origin) }
        in case result of
          TObject fs -> map modify fs
          _ -> []
      make keys = TObject (mergeFields (A.concatMap (\key -> fields (property key) key) keys))
      member k = optional (opt false) (value Nothing k)
      -- Tuple wrappers are structural. Apply the template to the value
      -- inside each slot and preserve the label and arity. A rest slot
      -- contains a sequence of mapped elements, not one mapped array.
      tupleMember i slot =
        let key = TLiteral (show (show i)) TString
        in case slot of
          TSlot pos label inherited false _ ->
            TSlot pos label (opt inherited) false (value Nothing key)
          TSlot pos label _ true (TArray _) ->
            TSlot pos label false true (TArray (member key))
          TSlot pos label _ true (TReadonlyArray _) ->
            TSlot pos label false true (TReadonlyArray (member key))
          _ -> member key
      domain _ = case owner of
        TObject _ -> keyType expand owner
        _ -> expand m.keys
  in case owner of
    _ | generic && primitive owner -> owner
    TObject fs | distinctNames fs ->
      if inferred m.rename then TObject (map mapped fs)
      else TObject (mergeFields (A.concatMap (\f -> fields (Just f) (keyOf f)) fs))
    TTuple frozen xs | inferred m.rename ->
      TTuple (frozen { readonly = ro frozen.readonly }) (A.mapWithIndex tupleMember xs)
    TArray _ | inferred m.rename ->
      if ro false then TReadonlyArray (member TNumber) else TArray (member TNumber)
    TReadonlyArray _ | inferred m.rename ->
      if ro true then TReadonlyArray (member TNumber) else TArray (member TNumber)
    _ -> case domain unit of
      TKeyOf _ -> TMapped m
      TNamed _ _ _ -> TMapped m
      TConditional _ _ _ _ _ -> TMapped m
      TUnion keys -> make keys
      key -> make [key]
