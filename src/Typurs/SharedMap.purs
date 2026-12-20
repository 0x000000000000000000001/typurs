module Typurs.SharedMap (SharedMap, newSharedMap, lookupShared, insertShared, beginShared, finishShared, memoShared, freezeShared) where

import Prelude
import Effect (Effect)

-- Concurrent string-keyed memoization table shared across parallel workers
-- during graph discovery, and snapshotted to a lock-free table after freeze.
foreign import data SharedMap :: Type -> Type
foreign import newSharedMap :: forall a. Effect (SharedMap a)
foreign import lookupShared :: forall a. SharedMap a -> String -> Effect { found :: Boolean, value :: a }
foreign import insertShared :: forall a. SharedMap a -> String -> a -> Effect a
foreign import beginShared :: forall a. SharedMap a -> String -> Effect { found :: Boolean, value :: a }
foreign import finishShared :: forall a. SharedMap a -> String -> a -> Effect a
foreign import freezeShared :: forall a. SharedMap a -> Effect (SharedMap a)

memoShared :: forall a. SharedMap a -> String -> Effect a -> Effect a
memoShared table key fetch = do
  hit <- beginShared table key
  if hit.found then pure hit.value
  else do
    value <- fetch
    finishShared table key value
