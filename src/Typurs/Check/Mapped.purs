module Typurs.Check.Mapped (reduce, readonly) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), maybe)
import Typurs.Check.TypeModel
import Typurs.Syntax (Type(..), Mapped)

readonly :: Type -> Type
readonly = case _ of
  TTuple _ xs -> TTuple true xs
  TArray t -> TReadonlyArray t
  TObject fs -> TObject (map (copyReadonly true) fs)
  t -> t

-- A homomorphic map copies modifiers from its source unless the syntax
-- explicitly adds or removes them. Indexing an optional field while
-- removing '?' removes the undefined introduced by that optional field.
reduce :: (Type -> Type) -> (Type -> Type) -> Mapped -> Type
reduce source expand m =
  let owner = case m.keys of
        TKeyOf base -> source base
        _ -> TInfer
      ro inherited = if m.readonly == "" then inherited else m.readonly /= "-readonly"
      opt inherited = if m.optional == "" then inherited else m.optional /= "-?"
      property key = case owner, key of
        TObject fs, TLiteral raw _ | Just field <- fieldNamed (unquote raw) fs -> Just field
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
      value k =
        let v = case property k of
              Just f | direct -> f.ty
              _ -> specialize k m.value
        in if m.optional == "-?" && maybe false _.optional (property k) then case expand v of
            TUnion choices -> union (A.filter present choices)
            actual -> actual
           else v
      add fs f = case A.find (sameField f) fs of
        Nothing -> A.snoc fs f
        Just old ->
          let merged = old { ty = union [old.ty, f.ty] }
          in map (\v -> if sameField v f then merged else v) fs
      fields key =
        let origin = property key
            renamed = if inferred m.rename then key else expand (specialize key m.rename)
            result = recordType expand renamed (value key)
            modify f =
              let prop = copyReadonly (ro (maybe false isReadonly origin)) f
              in prop { optional = opt (maybe false _.optional origin) }
        in case result of
          TObject fs -> map modify fs
          _ -> []
      make keys = TObject (foldl add [] (A.concatMap fields keys))
      member k = optional (opt false) (value k)
      domain = case owner of
        TObject _ -> keyType expand owner
        _ -> expand m.keys
  in case owner, domain of
    TTuple frozen xs, _ | inferred m.rename ->
      TTuple (ro frozen) (A.mapWithIndex (\i _ -> member (TLiteral (show (show i)) TString)) xs)
    TArray _, _ | inferred m.rename ->
      if ro false then TReadonlyArray (member TNumber) else TArray (member TNumber)
    TReadonlyArray _, _ | inferred m.rename ->
      if ro true then TReadonlyArray (member TNumber) else TArray (member TNumber)
    _, TKeyOf _ -> TMapped m
    _, TNamed _ _ _ -> TMapped m
    _, TConditional _ _ _ _ _ -> TMapped m
    _, TUnion keys -> make keys
    _, key -> make [key]
