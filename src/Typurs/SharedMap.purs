module Typurs.SharedMap (SharedMap, newSharedMap, lookupShared, insertShared, beginShared, finishShared, memoShared, freezeShared) where

import Prelude
import Data.Maybe (Maybe(..))
import Effect (Effect)

-- Concurrent string-keyed memoization table shared across parallel workers
-- during graph discovery, and snapshotted to a lock-free table after freeze.
foreign import data SharedMap :: Type -> Type
foreign import newSharedMap :: forall a. Effect (SharedMap a)
foreign import lookupSharedImpl :: forall a r. r -> (a -> r) -> SharedMap a -> String -> Effect r
foreign import insertShared :: forall a. SharedMap a -> String -> a -> Effect a
foreign import beginSharedImpl :: forall a r. r -> (a -> r) -> SharedMap a -> String -> Effect r
foreign import finishShared :: forall a. SharedMap a -> String -> a -> Effect a
foreign import freezeShared :: forall a. SharedMap a -> Effect (SharedMap a)

lookupShared :: forall a. SharedMap a -> String -> Effect (Maybe a)
lookupShared = lookupSharedImpl Nothing Just

beginShared :: forall a. SharedMap a -> String -> Effect (Maybe a)
beginShared = beginSharedImpl Nothing Just

memoShared :: forall a. SharedMap a -> String -> Effect a -> Effect a
memoShared table key fetch = do
  hit <- beginShared table key
  case hit of
    Just value -> pure value
    Nothing -> do
      value <- fetch
      finishShared table key value
