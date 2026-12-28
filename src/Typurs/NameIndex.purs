module Typurs.NameIndex (Index, Grouped, GroupHit(..), Offsets, offsets, position, emptyGrouped, fromPairs, fromArrays, fromKeys, groupPairs, mergeByKey, hasDuplicate, lookup, lookupGroup, lookupFirst, member, isEmpty) where

import Prelude
import Control.Monad.ST as ST
import Data.Array as A
import Data.Array.ST as STA
import Data.Int.Bits ((.&.), shl)
import Data.List (List(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Typurs.Memo (hashStr)

-- Immutable open-addressed lookup table for a scope assembled in one pass.
-- Stores the last offset of each key so later declarations shadow earlier ones.
type Offsets =
  { keys :: Array String
  , slots :: Array Int
  , mask :: Int
  , unique :: Int
  }

data Index a
  = Empty
  | SmallKeys (Array String) a
  | SmallIndex (Array String) (Array a)
  | KeyIndex Offsets a
  | Index Offsets (Array a)

data Grouped a
  = GroupedEmpty
  | SmallGrouped (Array String) (Array a)
  | GroupedUnique Offsets (Array a)
  | GroupedMany Offsets (Array (List a))

data GroupHit a
  = GroupNone
  | GroupOne a
  | GroupMany (List a)

emptyGrouped :: forall a. Grouped a
emptyGrouped = GroupedEmpty

nextPow2 :: Int -> Int
nextPow2 target = go 8
  where
  go c = if c >= target then c else go (shl c 1)

probeInsert :: forall h. Array String -> Int -> Int -> String -> Int -> Int -> STA.STArray h Int -> ST.ST h Unit
probeInsert keys mask cap key idx s slots = do
  cur <- STA.peek s slots
  case cur of
    Just prev | prev >= 0 ->
      if A.index keys prev == Just key then
        void (STA.poke s idx slots)
      else
        probeInsert keys mask cap key idx ((s + 1) .&. mask) slots
    _ -> do
      _ <- STA.poke s idx slots
      u <- STA.peek cap slots
      case u of
        Just cnt -> void (STA.poke cap (cnt + 1) slots)
        Nothing -> void (STA.poke cap 1 slots)

probeDup :: forall h. Array String -> Int -> String -> Int -> Int -> STA.STArray h Int -> ST.ST h Boolean
probeDup keys mask key idx s slots = do
  cur <- STA.peek s slots
  case cur of
    Just prev | prev >= 0 ->
      if A.index keys prev == Just key then pure true
      else probeDup keys mask key idx ((s + 1) .&. mask) slots
    _ -> do
      _ <- STA.poke s idx slots
      pure false

scanDupLoop :: forall h. Array String -> Int -> Int -> Int -> STA.STArray h Int -> ST.ST h Boolean
scanDupLoop keys mask n i slots
  | i >= n = pure false
  | otherwise = case A.index keys i of
      Nothing -> scanDupLoop keys mask n (i + 1) slots
      Just k -> do
        dup <- probeDup keys mask k i ((hashStr k) .&. mask) slots
        if dup then pure true else scanDupLoop keys mask n (i + 1) slots

offsets :: Array String -> Offsets
offsets keys =
  let n = A.length keys
      cap = nextPow2 (n * 2)
      mask = cap - 1
      arr = ST.run do
        slots <- STA.unsafeThaw (A.replicate (cap + 1) (-1))
        _ <- STA.poke cap 0 slots
        ST.for 0 n \i -> case A.index keys i of
          Nothing -> pure unit
          Just k -> probeInsert keys mask cap k i ((hashStr k) .&. mask) slots
        STA.unsafeFreeze slots
      unique = fromMaybe 0 (A.index arr cap)
  in { keys, slots: arr, mask, unique }

position :: Offsets -> String -> Int
position { keys, slots, mask } target = go ((hashStr target) .&. mask)
  where
  go s = case A.index slots s of
    Just idx | idx >= 0 ->
      if A.index keys idx == Just target then idx
      else go ((s + 1) .&. mask)
    _ -> -1

uniqueCount :: Offsets -> Int
uniqueCount tbl = tbl.unique

elemStr :: String -> Array String -> Boolean
elemStr target keys = go 0 (A.length keys)
  where
  go i n
    | i >= n = false
    | otherwise = case A.index keys i of
        Just k | k == target -> true
        _ -> go (i + 1) n

fromPairs :: forall a. Array (Tuple String a) -> Index a
fromPairs pairs =
  let n = A.length pairs
  in if n == 0 then Empty
     else
       let keys = map (\(Tuple name _) -> name) pairs
           vals = map (\(Tuple _ value) -> value) pairs
       in if n <= 12 then SmallIndex keys vals
          else Index (offsets keys) vals

fromArrays :: forall a. Array String -> Array a -> Index a
fromArrays keys vals =
  let n = A.length keys
  in if n == 0 then Empty
     else if n <= 12 then SmallIndex keys vals
     else Index (offsets keys) vals

fromKeys :: Array String -> Index Unit
fromKeys keys =
  let n = A.length keys
  in if n == 0 then Empty
     else if n <= 12 then SmallKeys keys unit
     else KeyIndex (offsets keys) unit

groupPairs :: forall a. Array String -> Array a -> Grouped a
groupPairs keys vals =
  let n = A.length keys
  in if n == 0 then GroupedEmpty
     else if n <= 12 then SmallGrouped keys vals
     else
       let table = offsets keys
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
  in if n <= 1 || not (hasDuplicate keys) then vals
     else if n <= 12 then
       ST.run do
         outKeys <- STA.new
         outVals <- STA.new
         ST.for 0 n \i -> case A.index keys i, A.index vals i of
           Just k, Just v -> do
             curN <- STA.length outKeys
             let findIdx j
                   | j >= curN = pure (-1)
                   | otherwise = do
                       mbK <- STA.peek j outKeys
                       if mbK == Just k then pure j else findIdx (j + 1)
             found <- findIdx 0
             if found >= 0 then do
               mbOld <- STA.peek found outVals
               case mbOld of
                 Just old -> void (STA.poke found (combine old v) outVals)
                 Nothing -> pure unit
             else do
               _ <- STA.push k outKeys
               void (STA.push v outVals)
           _, _ -> pure unit
         STA.unsafeFreeze outVals
     else
       let table = offsets keys
       in ST.run do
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
     else if n <= 16 then scanSmall 0
     else
       let cap = nextPow2 (n * 2)
           mask = cap - 1
       in ST.run do
            slots <- STA.unsafeThaw (A.replicate cap (-1))
            scanDupLoop keys mask n 0 slots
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
lookup name (SmallKeys keys v) = if elemStr name keys then Just v else Nothing
lookup name (SmallIndex keys values) = go (A.length keys - 1)
  where
  go i
    | i < 0 = Nothing
    | otherwise = case A.index keys i of
        Just k | k == name -> A.index values i
        _ -> go (i - 1)
lookup name (KeyIndex table v) = if position table name >= 0 then Just v else Nothing
lookup name (Index table values) =
  let idx = position table name
  in if idx < 0 then Nothing else A.index values idx

lookupGroup :: forall a. String -> Grouped a -> GroupHit a
lookupGroup _ GroupedEmpty = GroupNone
lookupGroup name (SmallGrouped keys values) = go (A.length keys - 1) Nil
  where
  go i acc
    | i < 0 = case acc of
        Nil -> GroupNone
        Cons v Nil -> GroupOne v
        xs -> GroupMany xs
    | otherwise = case A.index keys i of
        Just k | k == name -> case A.index values i of
          Just v -> go (i - 1) (Cons v acc)
          Nothing -> go (i - 1) acc
        _ -> go (i - 1) acc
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
lookupFirst name (SmallGrouped keys values) = go 0 (A.length keys)
  where
  go i n
    | i >= n = Nothing
    | otherwise = case A.index keys i of
        Just k | k == name -> A.index values i
        _ -> go (i + 1) n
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
member name (SmallKeys keys _) = elemStr name keys
member name (SmallIndex keys _) = elemStr name keys
member name (KeyIndex table _) = position table name >= 0
member name (Index table _) = position table name >= 0

isEmpty :: forall a. Index a -> Boolean
isEmpty Empty = true
isEmpty _ = false
