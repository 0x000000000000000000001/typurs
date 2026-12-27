module Typurs.System where

import Prelude
import Effect (Effect)

foreign import argv :: Effect (Array String)
foreign import stdout :: String -> Effect Unit
foreign import stderr :: String -> Effect Unit
foreign import exitStatus :: Int -> Effect Unit
foreign import cleanExit :: Effect Boolean
foreign import readText :: String -> Effect { text :: String, error :: String }
foreign import readDir :: String -> Effect { status :: Int, names :: Array String, kinds :: Array Int }
foreign import writeText :: String -> String -> Effect String
foreign import fileExists :: String -> Effect Boolean
foreign import commonDir :: Array String -> String
foreign import outputPath :: String -> String -> String -> String -> String
foreign import canonical :: String -> Effect String
foreign import relativeTo :: String -> String -> String
foreign import exePath :: Effect String
