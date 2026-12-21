module Typurs.Parallel
  ( Output, Batch, Task, tryParallel, parTraverse, parBoth, parExplore, parDag, parallelism, traceWorkers, tracePhase, traceSpan
  , module Typurs.Memo
  ) where

import Prelude (Unit)
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Typurs.Directives (Reference)
import Typurs.Memo (ComparisonInput(..), reuseResolution, reuseComparison, clearResolutions, reportVerified)
import Typurs.Options (Options)

type Output =
  { file :: String, errors :: Array String, canEmit :: Boolean
  , js :: String, mappings :: String, dts :: String, directives :: Array Reference, declarationError :: String
  }

type Batch = Array { key :: String, output :: Output }

type Task = { options :: Options, scripts :: Array String }

foreign import parallelism :: Effect Int
foreign import traceWorkers :: Int -> Effect Unit
foreign import tracePhase :: String -> Effect Unit
foreign import traceSpan :: forall a. String -> Effect a -> Effect a

-- Only options, root paths and completed outputs leave their owning thread. The empty
-- result requests a serial retry if the transport cannot run all batches.
foreign import tryParallel :: (Task -> Effect Batch) -> Array Task -> Effect (Array Batch)

-- Run independent Effect computations in parallel when compiled with threaded
-- ownership, preserving exact input order. Other backends traverse serially.
foreign import parTraverse :: forall a b. (a -> Effect b) -> Array a -> Effect (Array b)

-- Run two independent Effect computations concurrently when compiled with
-- threaded ownership, using disjoint worker pools to avoid head-of-line
-- blocking between nested parallel work. Other backends run serially.
foreign import parBothImpl :: forall a b c. (a -> b -> c) -> Effect a -> Effect b -> Effect c

parBoth :: forall a b. Effect a -> Effect b -> Effect (Tuple a b)
parBoth = parBothImpl Tuple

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

-- Execute an acyclic dependency graph of tasks in parallel without wave
-- barriers. Each node's `deps` are indices into `items` that must finish
-- before the node runs; `run` receives the item and the completed results of
-- its `deps` in exact `deps` order. Higher `priorities` run first among ready
-- nodes. Non-threaded backends run sequentially in topological order.
foreign import parDag :: forall a b.
  Array a ->
  Array (Array Int) ->
  Array Int ->
  (a -> Array b -> Effect b) ->
  Effect (Array b)
