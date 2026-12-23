module Typurs.ExportSuggestion (suggest, local, localMap) where

import Prelude
import Data.Array as A
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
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
  let m = A.length word
      n = A.length candidate
      lenDiff = if m >= n then m - n else n - m
  in if lenDiff * 10 > limit then limit + 1
     else
       let row prev ch
             | prev.best > limit = prev
             | otherwise =
                 let start = prev.start + 10
                     loop j accRow diagonal left best
                       | j >= n = { costs: A.fromFoldable (List.reverse accRow), start, best }
                       | otherwise = case A.index candidate j of
                           Nothing -> { costs: A.fromFoldable (List.reverse accRow), start, best }
                           Just letter ->
                             let above = fromMaybe (limit + 1) (A.index prev.costs (j + 1))
                                 cost = if ch.original == letter.original then diagonal
                                        else
                                          let replace = if ch.folded == letter.folded then 1 else 20
                                          in min (diagonal + replace) (10 + min above left)
                             in loop (j + 1) (Cons cost accRow) above cost (min cost best)
                 in loop 0 (Cons start Nil) prev.start start start
           initial = { costs: map (_ * 10) (A.range 0 n), start: 0, best: 0 }
           result = A.foldl row initial word
       in fromMaybe (limit + 1) (A.index result.costs n)

-- The native TS7 checker screens candidates by their UTF-8 byte length
-- against the number of code points in the input. The edit distance
-- itself treats both strings as sequences of code points.
utf8Length :: String -> Int
utf8Length s = A.foldl width 0 (CP.toCodePointArray s)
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

considerCandidate :: String -> Array Letter -> Int -> Int -> { score :: Int, name :: Maybe String } -> String -> { score :: Int, name :: Maybe String }
considerCandidate name word n delta best candidate
  | candidate == "" || candidate == name = best
  | otherwise =
      let cuLen = CU.length candidate
      in if cuLen > n + delta || (n > cuLen && (n - cuLen) * 10 > best.score) then best
         else
           let candWord = letters candidate
               m = A.length candWord
               lenDiff = if n >= m then n - m else m - n
           in if lenDiff * 10 > best.score then best
              else
                let size = utf8Length candidate
                in if size > n + delta || n > size + delta ||
                      (size < 3 && toLower candidate /= toLower name) then best
                   else
                     let score = distance best.score word candWord
                     in if score < best.score || (score == best.score && best.name == Nothing)
                        then { score, name: Just candidate } else best

-- Direct map fold for local scopes: checks cheap code-unit length bounds
-- before allocating code-point arrays or checking visibility predicates.
localMap :: forall v. (String -> v -> Boolean) -> String -> Map.Map String v -> Maybe String
localMap visible name candidates
  | CU.length name > 256 = Nothing
  | otherwise =
      let word = letters name
          n = A.length word
          delta = max 2 (n * 34 / 100)
          step key best val
            | key == "" || key == name = best
            | otherwise =
                let cuLen = CU.length key
                in if cuLen > n + delta || (n > cuLen && (n - cuLen) * 10 > best.score) then best
                   else if CU.take 1 key == "#" || CU.take 1 key == "@" || not (visible key val) then best
                   else considerCandidate name word n delta best key
      in (foldlWithIndex step { score: n * 4 / 10 * 10 + 9, name: Nothing } candidates).name

suggest :: String -> Array String -> Maybe String
suggest name candidates =
  let word = letters name
      n = A.length word
      delta = max 2 (n * 34 / 100)
  in (A.foldl (considerCandidate name word n delta) { score: n * 4 / 10 * 10 + 9, name: Nothing } candidates).name
