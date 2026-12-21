module Typurs.NameIndex (Index, fromPairs, fromKeys, groupPairs, lookup, member, isEmpty) where

import Prelude
import Control.Monad.ST as ST
import Data.Array as A
import Data.Array.ST as STA
import Data.List (List(..))
import Data.Maybe (Maybe(..), fromMaybe)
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

fromKeys :: Array String -> Index Unit
fromKeys keys
  | A.null keys = Empty
  | otherwise = Index (offsets keys) (A.replicate (A.length keys) unit)

groupPairs :: forall a. Array String -> Array a -> Index (List a)
groupPairs keys vals
  | A.null keys = Empty
  | otherwise =
      let table = offsets keys
          n = A.length keys
          buckets = ST.run do
            arr <- STA.unsafeThaw (A.replicate n Nil)
            let go i
                  | i < 0 = pure unit
                  | otherwise = do
                      case A.index keys i, A.index vals i of
                        Just k, Just v -> do
                          let slot = position table k
                          when (slot >= 0) do
                            prev <- STA.peek slot arr
                            void (STA.poke slot (Cons v (fromMaybe Nil prev)) arr)
                        _, _ -> pure unit
                      go (i - 1)
            go (n - 1)
            STA.unsafeFreeze arr
      in Index table buckets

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
