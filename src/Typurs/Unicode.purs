module Typurs.Unicode (identifier) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.UnicodeData as U

identifier :: Int -> Boolean -> Boolean
identifier cp first = member cp (if first then U.starts else U.continues)

-- The first boundary greater than cp is at an odd index inside a range.
member :: Int -> Array Int -> Boolean
member cp boundaries = search 0 (A.length boundaries)
  where
  search lo hi
    | lo >= hi = mod lo 2 == 1
    | otherwise =
        let mid = div (lo + hi) 2
        in case A.index boundaries mid of
          Just edge | edge <= cp -> search (mid + 1) hi
          _ -> search lo mid
