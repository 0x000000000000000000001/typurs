module Typurs.Parallel (Output, Batch, tryParallel, parallelism, traceWorkers) where

import Prelude (Unit)
import Effect (Effect)
import Typurs.Options (Options)

type Output =
  { file :: String, errors :: Array String, canEmit :: Boolean
  , js :: String, mappings :: String, dts :: String, declarationError :: String
  }

type Batch = Array { key :: String, output :: Output }

foreign import parallelism :: Effect Int
foreign import traceWorkers :: Int -> Effect Unit

-- Only Options and completed outputs leave their owning thread. The empty
-- result requests a serial retry if the transport cannot run all batches.
foreign import tryParallel :: (Options -> Effect Batch) -> Array Options -> Effect (Array Batch)
