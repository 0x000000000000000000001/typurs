module Typurs.Project.Glob (Glob, compile, root, segments, matches, allows, hidden, within) where

import Prelude
import Data.Array as A
import Data.Maybe (fromMaybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as U

type Glob = Array String

segments :: String -> Array String
segments = split (Pattern "/")

wild :: String -> Boolean
wild name = U.contains (Pattern "*") name || U.contains (Pattern "?") name

-- A bare directory specification means all supported files below it. The
-- trailing ** can also match zero segments, allowing early directory pruning.
compile :: String -> Glob
compile path =
  let parts = segments path
      last = fromMaybe "" (A.last parts)
  in if not (wild last || U.contains (Pattern ".") last) then A.snoc parts "**" else parts

-- Start traversal at the longest directory prefix with no wildcards.
root :: Glob -> String
root glob =
  let prefix = A.takeWhile (not <<< wild) glob
      dir = if A.length prefix == A.length glob then A.dropEnd 1 prefix else prefix
      base = joinWith "/" dir
  in if base == "" then "/" else base

hidden :: Array String -> Boolean
hidden parts =
  let name = fromMaybe "" (A.last parts)
  in U.take 1 name == "." || name == "node_modules" || name == "bower_components" || name == "jspm_packages"

within :: String -> String -> Boolean
within dir file = dir == file || dir == "/" || U.startsWith (Pattern (dir <> "/")) file

-- At either level remember only the most recent wildcard that can consume
-- extra input. This avoids exponential branching on repeated * or **.
matchName :: String -> String -> Boolean
matchName pattern name
  | pattern == "*" || pattern == name = true
  | not (wild pattern) = false
  | otherwise = loop 0 0 (-1) 0
  where
  pat = U.toCharArray pattern
  text = U.toCharArray name
  loop i j star retry
    | i < A.length pat && fromMaybe '\x0' (A.index pat i) == '*' = loop (i + 1) j i j
    | j == A.length text = i == A.length pat
    | i < A.length pat && (fromMaybe '\x0' (A.index pat i) == '?' || A.index pat i == A.index text j) =
        loop (i + 1) (j + 1) star retry
    | star >= 0 = loop (star + 1) (retry + 1) star (retry + 1)
    | otherwise = false

matches :: Glob -> Array String -> Boolean
matches = allows false

-- Directories only need to match a prefix, but some pattern must remain to
-- match descendants. Thus "*.ts" never scans a nested directory.
allows :: Boolean -> Glob -> Array String -> Boolean
allows directory glob parts = loop 0 0 (-1) 0
  where
  loop i j star retry
    | i < A.length glob && fromMaybe "" (A.index glob i) == "**" = loop (i + 1) j i j
    | j == A.length parts =
        if directory then i < A.length glob || star >= 0 else i == A.length glob
    | i < A.length glob && matchName (fromMaybe "" (A.index glob i)) (fromMaybe "" (A.index parts j)) =
        loop (i + 1) (j + 1) star retry
    | star >= 0 = loop (star + 1) (retry + 1) star (retry + 1)
    | otherwise = false
