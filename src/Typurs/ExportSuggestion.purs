module Typurs.ExportSuggestion (suggest, local) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (toLower)
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU

-- TypeScript's spelling cost in tenths of an edit. Changing case is much
-- cheaper than replacing a letter. Keep only the previous row and stop
-- when no prefix can beat the current suggestion.
type Letter = { original :: CP.CodePoint, folded :: String }

letters :: String -> Array Letter
letters = map (\original -> { original, folded: toLower (CP.singleton original) }) <<< CP.toCodePointArray

distance :: Int -> Array Letter -> Array Letter -> Int
distance limit word candidate =
  let n = A.length candidate
      columns = A.mapWithIndex (\i letter -> { j: i + 1, letter }) candidate
      row prev ch
        | prev.best > limit = prev
        | otherwise =
            let start = prev.start + 10
                cell acc col =
                  let above = fromMaybe (limit + 1) (A.index prev.costs col.j)
                      replace = if ch.folded == col.letter.folded then 1 else 20
                      cost = if ch.original == col.letter.original then acc.diagonal
                             else min (acc.diagonal + replace) (10 + min above acc.left)
                  in { row: Cons cost acc.row, diagonal: above, left: cost, best: min cost acc.best }
                done = A.foldl cell { row: Cons start Nil, diagonal: prev.start, left: start, best: start } columns
            in { costs: A.fromFoldable (List.reverse done.row), start, best: done.best }
      initial = { costs: map (_ * 10) (A.range 0 n), start: 0, best: 0 }
      result = A.foldl row initial word
  in fromMaybe (limit + 1) (A.index result.costs n)

-- The native TS7 checker screens candidates by their UTF-8 byte length
-- against the number of code points in the input. The edit distance
-- itself treats both strings as sequences of code points.
utf8Length :: String -> Int
utf8Length = A.foldl width 0 <<< CP.toCodePointArray
  where
  width total point
    | point <= CP.codePointFromChar '\x7f' = total + 1
    | point <= CP.codePointFromChar '\x7ff' = total + 2
    | point <= CP.codePointFromChar '\xffff' = total + 3
    | otherwise = total + 4

-- A local scope may contain internal symbols. They are never names
-- the programmer could write. Bound work for very long missing names.
local :: String -> Array String -> Maybe String
local name
  | CU.length name > 256 = const Nothing
  | otherwise = suggest name <<< A.filter visible
  where
  visible text = CU.take 1 text /= "#" && CU.take 1 text /= "@"

suggest :: String -> Array String -> Maybe String
suggest name candidates =
  let word = letters name
      n = A.length word
      delta = max 2 (n * 34 / 100)
      consider best candidate
        | candidate == "" || candidate == name || CU.length candidate > n + delta = best
        | otherwise =
            let size = utf8Length candidate
            in if size > n + delta || n > size + delta ||
                  (size < 3 && toLower candidate /= toLower name) then best
               else
                 let score = distance best.score word (letters candidate)
                 in if score < best.score || (score == best.score && best.name == Nothing)
                    then { score, name: Just candidate } else best
  in (A.foldl consider { score: n * 4 / 10 * 10 + 9, name: Nothing } candidates).name
