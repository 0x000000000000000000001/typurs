module Typurs.NameIndex (Index, Grouped, GroupHit(..), emptyGrouped, fromPairs, fromKeys, groupPairs, mergeByKey, hasDuplicate, lookup, lookupGroup, lookupFirst, member, isEmpty) where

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
foreign import uniqueCount :: Offsets -> Int

data Index a = Empty | Index Offsets (Array a)

data Grouped a
  = GroupedEmpty
  | GroupedUnique Offsets (Array a)
  | GroupedMany Offsets (Array (List a))

data GroupHit a
  = GroupNone
  | GroupOne a
  | GroupMany (List a)

emptyGrouped :: forall a. Grouped a
emptyGrouped = GroupedEmpty

fromPairs :: forall a. Array (Tuple String a) -> Index a
fromPairs pairs
  | A.null pairs = Empty
  | otherwise = Index (offsets (map (\(Tuple name _) -> name) pairs)) (map (\(Tuple _ value) -> value) pairs)

fromKeys :: Array String -> Index Unit
fromKeys keys
  | A.null keys = Empty
  | otherwise = Index (offsets keys) (A.replicate (A.length keys) unit)

groupPairs :: forall a. Array String -> Array a -> Grouped a
groupPairs keys vals
  | A.null keys = GroupedEmpty
  | otherwise =
      let table = offsets keys
          n = A.length keys
      in if uniqueCount table == n then GroupedUnique table vals
         else
           let buckets = ST.run do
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
           in GroupedMany table buckets

mergeByKey :: forall a. (a -> a -> a) -> Array String -> Array a -> Array a
mergeByKey combine keys vals =
  let n = A.length vals
      table = offsets keys
  in if uniqueCount table == n then vals
     else ST.run do
       slotToOut <- STA.unsafeThaw (A.replicate n (-1))
       out <- STA.new
       ST.for 0 n \i -> case A.index keys i, A.index vals i of
         Just k, Just v -> do
           let slot = position table k
           prev <- STA.peek slot slotToOut
           case prev of
             Just outIdx | outIdx >= 0 -> do
               mbOld <- STA.peek outIdx out
               case mbOld of
                 Just old -> void (STA.poke outIdx (combine old v) out)
                 Nothing -> pure unit
             _ -> do
               nextLen <- STA.push v out
               void (STA.poke slot (nextLen - 1) slotToOut)
         _, _ -> pure unit
       STA.unsafeFreeze out

hasDuplicate :: Array String -> Boolean
hasDuplicate keys =
  let n = A.length keys
  in if n <= 1 then false
     else if n <= 8 then scanSmall 0
     else uniqueCount (offsets keys) < n
  where
  n0 = A.length keys
  scanSmall i
    | i + 1 >= n0 = false
    | otherwise = case A.index keys i of
        Nothing -> false
        Just k -> hasLater k (i + 1) || scanSmall (i + 1)
  hasLater k j
    | j >= n0 = false
    | otherwise = case A.index keys j of
        Just k2 | k2 == k -> true
        _ -> hasLater k (j + 1)

lookup :: forall a. String -> Index a -> Maybe a
lookup _ Empty = Nothing
lookup name (Index table values) =
  let idx = position table name
  in if idx < 0 then Nothing else A.index values idx

lookupGroup :: forall a. String -> Grouped a -> GroupHit a
lookupGroup _ GroupedEmpty = GroupNone
lookupGroup name (GroupedUnique table values) =
  let idx = position table name
  in if idx < 0 then GroupNone
     else case A.index values idx of
       Just v -> GroupOne v
       Nothing -> GroupNone
lookupGroup name (GroupedMany table buckets) =
  let idx = position table name
  in if idx < 0 then GroupNone
     else case A.index buckets idx of
       Just (Cons v Nil) -> GroupOne v
       Just xs@(Cons _ _) -> GroupMany xs
       _ -> GroupNone

lookupFirst :: forall a. String -> Grouped a -> Maybe a
lookupFirst _ GroupedEmpty = Nothing
lookupFirst name (GroupedUnique table values) =
  let idx = position table name
  in if idx < 0 then Nothing else A.index values idx
lookupFirst name (GroupedMany table buckets) =
  let idx = position table name
  in if idx < 0 then Nothing
     else case A.index buckets idx of
       Just (Cons v _) -> Just v
       _ -> Nothing

member :: forall a. String -> Index a -> Boolean
member _ Empty = false
member name (Index table _) = position table name >= 0

isEmpty :: forall a. Index a -> Boolean
isEmpty Empty = true
isEmpty _ = false
