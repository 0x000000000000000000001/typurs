module Typurs.NamespaceValues (merge) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Typurs.Check.Types (isNamed)
import Typurs.Syntax (FieldKind(..), Type(..))

-- Fragments of a script namespace can each reopen a nested namespace.
-- Preserve the call and construct signatures of the underlying declaration.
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
    in TObject (A.filter other fs <> map join gs)
  TObject fs, TFunction _ _ _ -> TObject (A.cons (call right) fs)
  TFunction _ _ _, TObject gs -> TObject (A.cons (call left) gs)
  TObject fs, TIntersection ts -> TObject (map call ts <> fs)
  TIntersection ts, TObject gs -> TObject (map call ts <> gs)
  TFunction _ _ _, TFunction _ _ _ -> overloads [left] [right]
  TFunction _ _ _, TIntersection ts -> overloads [left] ts
  TIntersection ts, TFunction _ _ _ -> overloads ts [right]
  TIntersection fs, TIntersection gs -> overloads fs gs
  _, _ -> right
  where
  -- Later declaration groups have precedence. Literal signatures move
  -- to the front in original declaration order.
  literal (TFunction _ ps _) = A.any (case _ of
    { ty: TLiteral _ _ } -> true
    _ -> false) ps
  literal _ = false
  overloads older newer =
    let first = A.partition literal older
        last = A.partition literal newer
    in TIntersection (first.yes <> last.yes <> last.no <> first.no)
  call ty = { at: -1, numeric: false, kind: CallKey, name: "", ty, optional: false }
