module Typurs.Package.Version (matches) where

import Prelude
import Data.Array as A
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, split, trim)
import Data.String.CodeUnits as U
import Data.Traversable (traverse)

-- Keep condition selection in sync with the compiler pinned by
-- tools/reference.mjs. A prerelease sorts below the corresponding release.
type Version = { major :: Int, minor :: Int, patch :: Int, pre :: String, width :: Int }

compareTarget :: Version -> Ordering
compareTarget v =
  compare 7 v.major <> compare 1 v.minor <> compare 0 v.patch <>
    (if v.pre == "" then LT else compare "dev" v.pre)

partial :: String -> Maybe Version
partial text = do
  let plain = fromMaybe "" (A.head (split (Pattern "+") text))
      parts = split (Pattern "-") plain
      pre = U.drop (U.length (fromMaybe "" (A.head parts)) + 1) plain
      digits = split (Pattern ".") (fromMaybe "" (A.head parts))
      fields = A.takeWhile (\s -> not (A.elem s ["X", "x", "*"])) digits
      number s
        | s == "" || U.length s > 1 && U.take 1 s == "0" = Nothing
        | otherwise = Int.fromString s
  values <- traverse number fields
  let value i = fromMaybe 0 (A.index values i)
  if A.length digits > 3 then Nothing
  else Just { major: value 0, minor: value 1, patch: value 2, pre, width: A.length values }

test :: String -> Maybe Boolean
test text = do
  let op = fromMaybe "" (A.find (\p -> U.startsWith (Pattern p) text) ["<=", ">=", "<", ">", "=", "^", "~"])
  v <- partial (U.drop (U.length op) text)
  let major = v { major = v.major + 1, minor = 0, patch = 0, pre = "" }
      minor = v { minor = v.minor + 1, patch = 0, pre = "" }
      next = if v.width == 1 then major else minor
      compatible
        | v.major > 0 || v.width == 1 = major
        | v.minor > 0 || v.width == 2 = minor
        | otherwise = v { patch = v.patch + 1, pre = "" }
      -- Partial comparisons include prereleases at the lower end and
      -- exclude the next prerelease at the upper end.
      lower = if v.width == 3 then compareTarget v else compareTarget (v { pre = "0" })
      upper = compareTarget (next { pre = "0" })
  pure case op of
    _ | v.width == 0 -> op /= ">" && op /= "<"
    "<" -> lower == LT
    ">=" -> lower /= LT
    "<=" -> if v.width == 3 then lower /= GT else upper == LT
    ">" -> if v.width == 3 then lower == GT else upper /= LT
    "~" -> compareTarget v /= LT && compareTarget next == LT
    "^" -> compareTarget v /= LT && compareTarget compatible == LT
    _ -> if v.width == 3 then lower == EQ else lower /= LT && upper == LT

matches :: String -> Boolean
matches range =
  let words = A.filter (_ /= "") <<< split (Pattern " ") <<< replaceAll (Pattern "\t") (Replacement " ")
      branch value = case words value of
        [start, "-", end] -> do
          first <- partial start
          last <- test ("<=" <> end)
          pure (compareTarget first /= LT && last)
        parts -> map (A.all identity) (traverse test parts)
      branches = A.filter (_ /= "") (map trim (split (Pattern "||") range))
  in case traverse branch branches of
    Nothing -> false
    Just results -> A.null results || A.any identity results
