module Typurs.ModuleResolution (resolveFile, isDeclaration, isJavaScript, isPackage, commonJsDeclaration) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as U
import Effect (Effect)
import Typurs.Package (Package, readPackage)
import Typurs.Project (locate, resolvePath)
import Typurs.System as IO

isDeclaration :: String -> Boolean
isDeclaration path = U.takeRight 5 path == ".d.ts" || U.takeRight 6 path == ".d.mts" || U.takeRight 6 path == ".d.cts"

isJavaScript :: String -> Boolean
isJavaScript path = U.takeRight 3 path == ".js" || U.takeRight 4 path == ".mjs" || U.takeRight 4 path == ".cjs"

isPackage :: String -> Boolean
isPackage path =
  path /= "." && path /= ".." && U.take 2 path /= "./" && U.take 3 path /= "../" && U.take 1 path /= "/"

-- A .d.ts takes its module format from the nearest enclosing package.
-- The .d.cts and .d.mts extensions override that package's default.
commonJsDeclaration :: String -> Effect Boolean
commonJsDeclaration file
  | U.takeRight 5 file /= ".d.ts" = pure (U.takeRight 6 file == ".d.cts")
  | otherwise = scope (resolvePath file "..")
  where
  scope dir = do
    let up = resolvePath dir ".."
    exists <- IO.fileExists (dir <> "/package.json")
    if exists then map (not <<< _.esm) (readPackage dir "")
    else if up == dir || U.takeRight 13 dir == "/node_modules" then pure true
    else scope up

-- Keep the emitted specifier intact. An explicitly named JavaScript file
-- selects a matching source or declaration, even through package exports.
candidates :: Boolean -> Boolean -> String -> Array String
candidates typed exact path = case unit of
  _
    | isDeclaration path || U.takeRight 3 path == ".ts" || U.takeRight 4 path == ".mts" ->
        if typed then [path] else []
    | U.takeRight 3 path == ".js" -> if typed then source (U.dropRight 3 path) else [path]
    | U.takeRight 4 path == ".mjs" ->
        let base = U.dropRight 4 path
        in if typed then [base <> ".mts", base <> ".d.mts"] else [path]
    | U.takeRight 4 path == ".cjs" -> if typed then [U.dropRight 4 path <> ".d.cts"] else [path]
    | exact -> []
    | otherwise -> if typed then source path else [path <> ".js"]
  where
  source base = [base <> ".ts", base <> ".d.ts"]

search :: Array String -> Effect (Maybe String)
search paths = go 0
  where
  go i = case A.index paths i of
    Nothing -> pure Nothing
    Just file -> do
      exists <- IO.fileExists file
      if exists then pure (Just file) else go (i + 1)

directory :: Boolean -> String -> Package -> Effect (Maybe String)
directory typed path info =
  let entry = if typed && info.types /= "" then info.types else info.main
      file = resolvePath path entry
      probe = candidates typed false
      index dir = probe (dir <> "/index")
      fields = if entry == "" then [] else probe file <> index file
  in search (fields <> index path)

-- Relative directories and legacy package subpaths use their own package
-- fields. Only a bare package request consults the root's exports map.
local :: Boolean -> String -> Effect (Maybe String)
local typed path = do
  file <- search (candidates typed false path)
  case file of
    Just _ -> pure file
    Nothing -> do
      info <- readPackage path ""
      directory typed path info

packageAt :: Boolean -> String -> String -> Effect (Maybe String)
packageAt typed root subpath = do
  info <- readPackage root subpath
  case info.exports of
    Just exports -> search (A.concatMap (candidates typed true <<< resolvePath root) exports)
    Nothing | subpath /= "" -> local typed (resolvePath root subpath)
    Nothing -> do
      file <- search (candidates typed false root)
      case file of
        Just _ -> pure file
        Nothing -> directory typed root info

-- Search all ancestors for types before falling back to untyped JS. At
-- each level, try the package's own declarations before its @types peer.
packages :: String -> String -> Effect (Maybe String)
packages parent specifier = case unit of
  _
    | A.any invalid parts || U.contains (Pattern "\\") specifier || U.take 1 specifier == "#" -> pure Nothing
    | scoped && A.length parts < 2 -> pure Nothing
    | otherwise -> do
        start <- IO.canonical (IO.relativeTo parent ".")
        found <- ascend true start
        case found of
          Just _ -> pure found
          Nothing -> ascend false start
  where
  invalid part = part == "" || part == "." || part == ".." || part == "node_modules"
  parts = split (Pattern "/") specifier
  scoped = U.take 1 specifier == "@"
  length = if scoped then 2 else 1
  name = joinWith "/" (A.take length parts)
  types = if scoped then U.drop 1 (joinWith "__" (A.take 2 parts)) else name
  subpath = joinWith "/" (A.drop length parts)
  ascend typed dir = do
    let modules = resolvePath dir "node_modules"
        up = resolvePath dir ".."
    loc <- locate modules
    hit <- if not loc.directory || U.takeRight 13 dir == "/node_modules" then pure Nothing
           else do
             file <- packageAt typed (resolvePath modules name) subpath
             case file of
               Nothing | typed -> packageAt true (resolvePath modules ("@types/" <> types)) subpath
               _ -> pure file
    case hit of
      Nothing | up /= dir -> ascend typed up
      _ -> pure hit

resolveFile :: String -> String -> Effect (Maybe String)
resolveFile parent specifier
  | isPackage specifier = packages parent specifier
  | otherwise = do
      let path = IO.relativeTo parent specifier
      file <- local true path
      case file of
        Just _ -> pure file
        Nothing -> local false path
