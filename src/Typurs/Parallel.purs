module Typurs.Parallel
  ( Output, Batch, Task, Prefetch, delayEffect, parTraverse, parBoth, parExplore, parDag, parDagFork, withPrefetch, prefetchSubmit, prefetchAwait, parallelism, traceWorkers, tracePhase, traceSpan
  , module Typurs.Memo
  ) where

import Prelude (Unit, unit)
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

-- Defer a pure thunk into Effect so strict evaluation never runs it before
-- parBoth or parTraverse dispatches it to a worker thread.
foreign import delayEffect :: forall a. (Unit -> a) -> Effect a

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
parDag :: forall a b.
  Array a ->
  Array (Array Int) ->
  Array Int ->
  (a -> Array b -> Effect b) ->
  Effect (Array b)
parDag items deps priorities run =
  parDagFork items deps priorities run (\_ -> ([] :: Array { weight :: Int, run :: Unit -> Unit })) (\b _ -> b)

-- Execute an acyclic dependency graph of tasks in parallel without wave
-- barriers, allowing each completed node to fork independent follow-up tasks
-- into the same worker pool while immediately unblocking its DAG dependents.
-- Side tasks are given heaviest-first; when a node unlocks no dependents, the
-- completing worker stays warm on side task 0 while idle workers steal the rest.
foreign import parDagForkImpl :: forall a b c t.
  Array a ->
  Array (Array Int) ->
  Array Int ->
  (a -> Array b -> Effect b) ->
  (b -> Array t) ->
  (t -> Int) ->
  (t -> c) ->
  (b -> Array c -> b) ->
  Effect (Array b)

parDagFork :: forall a b c.
  Array a ->
  Array (Array Int) ->
  Array Int ->
  (a -> Array b -> Effect b) ->
  (b -> Array { weight :: Int, run :: Unit -> c }) ->
  (b -> Array c -> b) ->
  Effect (Array b)
parDagFork items deps priorities run forkOf mergeOf =
  parDagForkImpl items deps priorities run forkOf _.weight (\x -> x.run unit) mergeOf

-- Scoped asynchronous key-indexed prefetch pool. Submitted keys are computed
-- on idle worker threads; `prefetchAwait` retrieves the completed value
-- (computing inline if never submitted). Every submitted task finishes before
-- `withPrefetch` returns. Non-threaded backends compute lazily on `prefetchAwait`.
foreign import data Prefetch :: Type -> Type

foreign import withPrefetch :: forall a r. (String -> a) -> (Prefetch a -> Effect r) -> Effect r
foreign import prefetchSubmit :: forall a. Prefetch a -> String -> Effect Unit
foreign import prefetchAwait :: forall a. Prefetch a -> String -> Effect a
