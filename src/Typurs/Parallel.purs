module Typurs.Parallel (Output, Batch, Task, tryParallel, parallelism, traceWorkers, reuseResolution, clearResolutions) where

import Prelude (Unit)
import Effect (Effect)
import Typurs.Directives (Reference)
import Typurs.Options (Options)
import Typurs.Check.TypeModel (Definitions)
import Typurs.Syntax (Type)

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

-- The native worker can memoize a pure function of two immutable inputs
-- by identity. Other backends can always invoke the callback directly.
foreign import reuseResolution :: Definitions -> Type -> (Definitions -> Type -> Type) -> Type
foreign import clearResolutions :: Effect Unit
