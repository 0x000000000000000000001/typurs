module Typurs.Parallel
  ( Output, Batch, Task, tryParallel, parTraverse, parExplore, parallelism, traceWorkers
  , module Typurs.Memo
  ) where

import Prelude (Unit)
import Effect (Effect)
import Typurs.Directives (Reference)
import Typurs.Memo (ComparisonInput(..), reuseResolution, reuseComparison, clearResolutions)
import Typurs.Options (Options)

type Output =
  { file :: String, errors :: Array String, canEmit :: Boolean
  , js :: String, mappings :: String, dts :: String, directives :: Array Reference, declarationError :: String
  }

type Batch = Array { key :: String, output :: Output }

type Task = { options :: Options, scripts :: Array String }

foreign import parallelism :: Effect Int
foreign import traceWorkers :: Int -> Effect Unit

-- Only options, root paths and completed outputs leave their owning thread. The empty
-- result requests a serial retry if the transport cannot run all batches.
foreign import tryParallel :: (Task -> Effect Batch) -> Array Task -> Effect (Array Batch)

-- Run independent Effect computations in parallel when compiled with threaded
-- ownership, preserving exact input order. Other backends traverse serially.
foreign import parTraverse :: forall a b. (a -> Effect b) -> Array a -> Effect (Array b)

-- Explore a graph concurrently using per-worker state. Seeds and follow-up
-- items are deduplicated by key; completed worker states are merged on the
-- calling thread after traversal finishes. Other backends explore serially.
foreign import parExplore :: forall s a b.
  Effect s ->
  (a -> String) ->
  (s -> a -> Effect b) ->
  (b -> Array a) ->
  (Array s -> Effect Unit) ->
  Array a ->
  Effect (Array b)
