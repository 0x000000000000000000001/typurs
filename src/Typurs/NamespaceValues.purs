module Typurs.NamespaceValues (merge) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Typurs.Check.Types (isCall, isNamed)
import Typurs.Syntax (Field, FieldKind(..), Type(..))

-- Fragments of a script namespace can each reopen a nested namespace.
-- Preserve the call and construct signatures of the underlying declaration
-- in declaration order, tagging each merged group so call resolution can
-- prioritize later groups and literal-specialized overloads while
-- ReturnType/Parameters/infer read the last signature in declaration order.
merge :: Type -> Type -> Type
merge left right = case left, right of
  TObject fs, TObject gs ->
    let index fields = Map.fromFoldable (map (\f -> Tuple f.name f.ty) (A.filter isNamed fields))
        fromLeft = index fs
        fromRight = index gs
        other f = not (isNamed f && Map.member f.name fromRight)
        join f = case Map.lookup f.name fromLeft of
          Just ty | isNamed f -> f { ty = merge ty f.ty }
          _ -> f
        leftHasCall = A.any isCall fs
        rightHasCall = A.any isCall gs
        leftFields = A.filter other fs
        rightFields = map join gs
    in if leftHasCall && rightHasCall then
         let g = nextGroup leftFields
         in TObject (tagCalls 0 leftFields <> tagCalls g rightFields)
       else TObject (leftFields <> rightFields)
  TObject fs, TFunction _ _ _ ->
    let g = nextGroup fs
    in TObject (tagCalls 0 fs <> [mergedCall g right])
  TFunction _ _ _, TObject gs ->
    TObject (A.cons (mergedCall 0 left) (tagCalls 1 gs))
  TObject fs, TIntersection ts ->
    let g = nextGroup fs
    in TObject (tagCalls 0 fs <> map (mergedCall g) ts)
  TIntersection ts, TObject gs ->
    TObject (map (mergedCall 0) ts <> tagCalls 1 gs)
  TFunction _ _ _, TFunction _ _ _ ->
    TObject [mergedCall 0 left, mergedCall 1 right]
  TFunction _ _ _, TIntersection ts ->
    TObject (A.cons (mergedCall 0 left) (map (mergedCall 1) ts))
  TIntersection ts, TFunction _ _ _ ->
    TObject (A.snoc (map (mergedCall 0) ts) (mergedCall 1 right))
  TIntersection fs, TIntersection gs ->
    TObject (map (mergedCall 0) fs <> map (mergedCall 1) gs)
  _, _ -> right
  where
  callGroup :: Field -> Int
  callGroup f = case f.kind of
    MergedCallKey g -> g
    CallKey -> 0
    _ -> -1
  nextGroup :: Array Field -> Int
  nextGroup fs = 1 + foldl (\acc f -> max acc (callGroup f)) (-1) fs
  tagCalls :: Int -> Array Field -> Array Field
  tagCalls g = map (\f -> case f.kind of
    CallKey -> f { kind = MergedCallKey g }
    MergedCallKey k -> if g == 0 then f else f { kind = MergedCallKey (k + g) }
    _ -> f)
  mergedCall :: Int -> Type -> Field
  mergedCall g ty = { at: -1, numeric: false, kind: MergedCallKey g, name: "", ty, optional: false }
