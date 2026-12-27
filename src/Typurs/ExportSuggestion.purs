module Typurs.ExportSuggestion (suggest, local, localMap) where

import Prelude
import Data.Array as A
import Data.Char (toCharCode)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Int.Bits ((.&.), (.|.), complement, shl, zshr)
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

-- Sound 31-bit case-folded ASCII character presence mask; returns -1 for any
-- non-ASCII string so callers fall back to full Unicode code-point comparison.
asciiMask :: String -> Int
asciiMask s = go 0 0
  where
  len = CU.length s
  go i acc
    | i >= len = acc
    | otherwise = case CU.charAt i s of
        Nothing -> acc
        Just ch ->
          let c = toCharCode ch
          in if c >= 128 then -1
             else
               let bit
                     | c >= 97 && c <= 122 = c - 97
                     | c >= 65 && c <= 90 = c - 65
                     | c >= 48 && c <= 57 = 26 + ((c - 48) .&. 3)
                     | otherwise = 30
               in go (i + 1) (acc .|. shl 1 bit)

popcount :: Int -> Int
popcount x0 =
  let x1 = x0 - ((zshr x0 1) .&. 0x55555555)
      x2 = (x1 .&. 0x33333333) + ((zshr x1 2) .&. 0x33333333)
      x3 = (x2 + zshr x2 4) .&. 0x0F0F0F0F
      x4 = x3 + zshr x3 8
      x5 = x4 + zshr x4 16
  in x5 .&. 0x3F

-- Every distinct folded character bucket present in one string and absent in
-- the other forces at least one insert/delete (cost 10) or non-case replace
-- (cost 20, covering one missing and one extra), so 10*(p+q) is an exact lower bound.
maskRejected :: Int -> Int -> Int -> Boolean
maskRejected wMask candMask limit
  | wMask < 0 || candMask < 0 = false
  | otherwise = (popcount (wMask .&. complement candMask) + popcount (candMask .&. complement wMask)) * 10 > limit

considerChecked :: String -> Array Letter -> Int -> Int -> { score :: Int, name :: Maybe String } -> String -> { score :: Int, name :: Maybe String }
considerChecked name word n delta best candidate =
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

considerCandidate :: String -> Array Letter -> Int -> Int -> Int -> { score :: Int, name :: Maybe String } -> String -> { score :: Int, name :: Maybe String }
considerCandidate name word wMask n delta best candidate
  | candidate == "" || candidate == name = best
  | otherwise =
      let cuLen = CU.length candidate
      in if cuLen > n + delta || (n > cuLen && (n - cuLen) * 10 > best.score) then best
         else if wMask >= 0 && maskRejected wMask (asciiMask candidate) best.score then best
         else considerChecked name word n delta best candidate

-- Direct map fold for local scopes: checks cheap code-unit length bounds
-- and ASCII character-mask lower bounds before allocating code-point arrays.
localMap :: forall v. (String -> v -> Boolean) -> String -> Map.Map String v -> Maybe String
localMap visible name candidates
  | CU.length name > 256 = Nothing
  | otherwise =
      let word = letters name
          wMask = asciiMask name
          n = A.length word
          delta = max 2 (n * 34 / 100)
          step key best val
            | key == "" || key == name = best
            | otherwise =
                let cuLen = CU.length key
                in if cuLen > n + delta || (n > cuLen && (n - cuLen) * 10 > best.score) then best
                   else case CU.charAt 0 key of
                     Just '#' -> best
                     Just '@' -> best
                     _ | not (visible key val) -> best
                     _ -> if wMask >= 0 && maskRejected wMask (asciiMask key) best.score then best
                          else considerChecked name word n delta best key
      in (foldlWithIndex step { score: n * 4 / 10 * 10 + 9, name: Nothing } candidates).name

suggest :: String -> Array String -> Maybe String
suggest name candidates =
  let word = letters name
      wMask = asciiMask name
      n = A.length word
      delta = max 2 (n * 34 / 100)
  in (A.foldl (considerCandidate name word wMask n delta) { score: n * 4 / 10 * 10 + 9, name: Nothing } candidates).name
