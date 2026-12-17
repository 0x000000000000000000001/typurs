module Typurs.Project.Extends (lookup) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll, split)
import Data.String.CodeUnits as U
import Effect (Effect)
import Typurs.Package (Package, readConfigPackage)
import Typurs.System as IO

first :: Array String -> (String -> Effect (Maybe String)) -> Effect (Maybe String)
first paths load = go 0
  where
  go i = case A.index paths i of
    Nothing -> pure Nothing
    Just path -> do
      result <- load path
      case result of
        Just _ -> pure result
        Nothing -> go (i + 1)

file :: String -> Effect (Maybe String)
file path = do
  exists <- IO.fileExists path
  pure (if exists then Just path else Nothing)

-- Only JSON files participate in config lookup. Exports and imports
-- require an extension, while legacy package paths also try appending it.
json :: Boolean -> String -> Effect (Maybe String)
json exact path =
  let base
        | U.takeRight 5 path == ".d.ts" = [U.dropRight 5 path <> ".json"]
        | A.elem (U.takeRight 3 path) [".ts", ".js"] = [U.dropRight 3 path <> ".json"]
        | U.takeRight 5 path == ".json" = [path]
        | otherwise = []
  in first (if exact then base else A.snoc base (path <> ".json")) file

-- Filesystem operations are shared with project loading. Keeping the
-- import resolver out of this module avoids a cycle through project options.
lookup :: (String -> String -> String) -> String -> String -> Effect (Maybe String)
lookup resolve base raw =
  let path = replaceAll (Pattern "\\") (Replacement "/") raw
  in if U.take 1 path == "/" || U.take 2 path == "./" || U.take 3 path == "../" then do
       let full = resolve base path
       -- A missing explicit JSON file reaches the config reader (TS5083).
       -- Other missing paths are reported on the extends element (TS6053).
       exists <- IO.fileExists full
       if exists || U.takeRight 5 full == ".json" then pure (Just full)
       else file (full <> ".json")
     else request [] base path
  where
  directory dir info = do
    let fallback = file (resolve dir "tsconfig.json")
    if info.tsconfig == "" then fallback
    else do
      -- A package's tsconfig field may refer to a file or directory.
      -- A nested directory does not trigger a second package.json lookup.
      let target = resolve dir info.tsconfig
      hit <- json false target
      case hit of
        Just _ -> pure hit
        Nothing -> first [resolve target "tsconfig.json", resolve dir "tsconfig.json"] file
  exported dir targets = first targets (json true <<< resolve dir)
  packageAt name sub dir = do
    let root = resolve (resolve dir "node_modules") name
        target = resolve root sub
    info <- readConfigPackage root sub
    case info.exports of
      Just paths -> exported root paths
      Nothing -> do
        hit <- json false target
        case hit of
          Just _ -> pure hit
          Nothing | sub == "" -> directory target info
          Nothing -> readConfigPackage target "" >>= directory target
  ascend name sub dir = do
    hit <- if U.takeRight 13 dir == "/node_modules" then pure Nothing else packageAt name sub dir
    let up = resolve dir ".."
    case hit of
      Nothing | up /= dir -> ascend name sub up
      _ -> pure hit
  nearest :: String -> String -> Effect (Maybe { dir :: String, info :: Package })
  nearest sub dir
    | U.takeRight 13 dir == "/node_modules" = pure Nothing
    | otherwise = do
        let up = resolve dir ".."
        info <- readConfigPackage dir sub
        if info.present then pure (Just { dir, info })
        else if up == dir then pure Nothing
        else nearest sub up
  request seen dir path
    | path == "" || A.elem path seen || A.length seen >= 64 = pure Nothing
    | otherwise = do
        let internal = U.take 1 path == "#"
            parts = split (Pattern "/") path
            size = if U.take 1 path == "@" then 2 else 1
            name = joinWith "/" (A.take size parts)
            sub = joinWith "/" (A.drop size parts)
        scope <- nearest (if internal then path else sub) dir
        case scope of
          Just { dir: root, info } | internal ->
            first info.imports (\target ->
              if U.take 2 target == "./" then json true (resolve root target)
              else request (A.cons path seen) root target)
          _ | internal -> pure Nothing
          Just { dir: root, info } | info.name == name, Just targets <- info.exports -> do
            hit <- exported root targets
            case hit of
              Nothing -> ascend name sub dir
              _ -> pure hit
          _ -> ascend name sub dir
