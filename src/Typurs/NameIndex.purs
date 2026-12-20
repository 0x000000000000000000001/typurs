module Typurs.NameIndex (Index, fromPairs, lookup, member, isEmpty) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))

-- Immutable lookup for a scope assembled in one pass. Keep the payload
-- in PureScript. The native index stores just the last offset of each key,
-- so an entry later in the input shadows one earlier in the same scope.
foreign import data Offsets :: Type
foreign import offsets :: Array String -> Offsets
foreign import position :: Offsets -> String -> Int

data Index a = Empty | Index Offsets (Array a)

fromPairs :: forall a. Array (Tuple String a) -> Index a
fromPairs pairs
  | A.null pairs = Empty
  | otherwise = Index (offsets (map (\(Tuple name _) -> name) pairs)) (map (\(Tuple _ value) -> value) pairs)

lookup :: forall a. String -> Index a -> Maybe a
lookup _ Empty = Nothing
lookup name (Index table values) =
  let idx = position table name
  in if idx < 0 then Nothing else A.index values idx

member :: forall a. String -> Index a -> Boolean
member _ Empty = false
member name (Index table _) = position table name >= 0

isEmpty :: forall a. Index a -> Boolean
isEmpty Empty = true
isEmpty _ = false
