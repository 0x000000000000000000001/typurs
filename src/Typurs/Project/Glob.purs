module Typurs.Project.Glob (Glob, FastGlob, compile, root, segments, matches, allows, matchesPath, allowsPath, hidden, hiddenPath, within) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as U

data FastGlob
  = FastAny
  | FastExt String
  | FastLeaf String
  | FastGeneral

type Glob =
  { parts :: Array String
  , prefix :: String
  , prefixSlash :: String
  , tail :: Array String
  , fast :: FastGlob
  }

segments :: String -> Array String
segments = split (Pattern "/")

wild :: String -> Boolean
wild name = U.contains (Pattern "*") name || U.contains (Pattern "?") name

-- A bare directory specification means all supported files below it. The
-- trailing ** can also match zero segments, allowing early directory pruning.
compile :: String -> Glob
compile path =
  let raw = segments path
      last = fromMaybe "" (A.last raw)
      parts = if not (wild last || U.contains (Pattern ".") last) then A.snoc raw "**" else raw
      prefixSegs = A.takeWhile (not <<< wild) parts
      tail = A.drop (A.length prefixSegs) parts
      prefix =
        if A.null prefixSegs then ""
        else
          let joined = joinWith "/" prefixSegs
          in if joined == "" then "/" else joined
      prefixSlash = if prefix == "/" then "/" else if prefix == "" then "" else prefix <> "/"
      fast = case tail of
        ["**"] -> FastAny
        ["**", pat]
          | not (wild pat) -> FastLeaf ("/" <> pat)
          | U.take 1 pat == "*" && not (wild (U.drop 1 pat)) -> FastExt (U.drop 1 pat)
        _ -> FastGeneral
  in { parts, prefix, prefixSlash, tail, fast }

-- Start traversal at the longest directory prefix with no wildcards.
root :: Glob -> String
root g =
  let prefix = A.takeWhile (not <<< wild) g.parts
      dir = if A.length prefix == A.length g.parts then A.dropEnd 1 prefix else prefix
      base = joinWith "/" dir
  in if base == "" then "/" else base

isHiddenName :: String -> Boolean
isHiddenName name =
  U.take 1 name == "." || name == "node_modules" || name == "bower_components" || name == "jspm_packages"

hidden :: Array String -> Boolean
hidden parts = isHiddenName (fromMaybe "" (A.last parts))

hiddenPath :: String -> Boolean
hiddenPath path =
  let name = case U.lastIndexOf (Pattern "/") path of
        Just i -> U.drop (i + 1) path
        Nothing -> path
  in isHiddenName name

within :: String -> String -> Boolean
within dir file = dir == file || dir == "/" || U.startsWith (Pattern (dir <> "/")) file

isStrictAncestor :: String -> String -> Boolean
isStrictAncestor dir target =
  dir == "/" || (U.length dir < U.length target && U.startsWith (Pattern (dir <> "/")) target)

-- At either level remember only the most recent wildcard that can consume
-- extra input. This avoids exponential branching on repeated * or ?.
matchName :: String -> String -> Boolean
matchName pattern name
  | pattern == "*" || pattern == name = true
  | not (wild pattern) = false
  | U.take 1 pattern == "*" && not (wild (U.drop 1 pattern)) =
      let suf = U.drop 1 pattern
          slen = U.length suf
      in U.length name >= slen && U.takeRight slen name == suf
  | U.takeRight 1 pattern == "*" && not (wild (U.dropRight 1 pattern)) =
      U.startsWith (Pattern (U.dropRight 1 pattern)) name
  | otherwise = loop 0 0 (-1) 0
  where
  pLen = U.length pattern
  tLen = U.length name
  loop i j star retry
    | i < pLen && U.charAt i pattern == Just '*' = loop (i + 1) j i j
    | j == tLen = i == pLen
    | i < pLen && (U.charAt i pattern == Just '?' || U.charAt i pattern == U.charAt j name) =
        loop (i + 1) (j + 1) star retry
    | star >= 0 = loop (star + 1) (retry + 1) star (retry + 1)
    | otherwise = false

allowsSegs :: Boolean -> Array String -> Array String -> Boolean
allowsSegs directory glob parts = loop 0 0 (-1) 0
  where
  loop i j star retry
    | i < A.length glob && fromMaybe "" (A.index glob i) == "**" = loop (i + 1) j i j
    | j == A.length parts =
        if directory then i < A.length glob || star >= 0 else i == A.length glob
    | i < A.length glob && matchName (fromMaybe "" (A.index glob i)) (fromMaybe "" (A.index parts j)) =
        loop (i + 1) (j + 1) star retry
    | star >= 0 = loop (star + 1) (retry + 1) star (retry + 1)
    | otherwise = false

matches :: Glob -> Array String -> Boolean
matches g = allowsSegs false g.parts

-- Directories only need to match a prefix, but some pattern must remain to
-- match descendants. Thus "*.ts" never scans a nested directory.
allows :: Boolean -> Glob -> Array String -> Boolean
allows directory g = allowsSegs directory g.parts

matchesPath :: Glob -> String -> Boolean
matchesPath = allowsPath false

allowsPath :: Boolean -> Glob -> String -> Boolean
allowsPath directory g path
  | g.prefix == "" = allowsSegs directory g.parts (segments path)
  | otherwise = case g.fast of
      FastAny ->
        within g.prefix path || (directory && isStrictAncestor path g.prefix)
      FastExt suf ->
        if directory then
          within g.prefix path || isStrictAncestor path g.prefix
        else
          U.startsWith (Pattern g.prefixSlash) path && U.takeRight (U.length suf) path == suf
      FastLeaf slashLeaf ->
        if directory then
          within g.prefix path || isStrictAncestor path g.prefix
        else
          U.startsWith (Pattern g.prefixSlash) path && U.takeRight (U.length slashLeaf) path == slashLeaf
      FastGeneral ->
        if U.startsWith (Pattern g.prefixSlash) path then
          allowsSegs directory g.tail (segments (U.drop (U.length g.prefixSlash) path))
        else if path == g.prefix then
          allowsSegs directory g.tail []
        else if directory && isStrictAncestor path g.prefix then
          true
        else
          false
