module Typurs.ModuleResolution (resolveFile, isDeclaration, isJavaScript, isExternal, fileMode, commonJsDeclaration, missingExtension) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as U
import Effect (Effect)
import Typurs.Options (Options, nodeMode)
import Typurs.Package (Mode(..), Package)
import Typurs.Project (resolvePath)
import Typurs.System as IO
import Typurs.Lookup as Lookup

isDeclaration :: String -> Boolean
isDeclaration path = U.takeRight 5 path == ".d.ts" || U.takeRight 6 path == ".d.mts" || U.takeRight 6 path == ".d.cts"

isJavaScript :: String -> Boolean
isJavaScript path = U.takeRight 3 path == ".js" || U.takeRight 4 path == ".mjs" || U.takeRight 4 path == ".cjs"

isPackage :: String -> Boolean
isPackage path =
  path /= "." && path /= ".." && U.take 2 path /= "./" && U.take 3 path /= "../" && U.take 1 path /= "/"

-- A local package self-reference or #imports mapping can resolve back
-- into this project. The spelling alone does not make a file external.
isExternal :: String -> String -> Boolean
isExternal specifier file = isPackage specifier && U.contains (Pattern "/node_modules/") file

-- Don't carry the publishing project's module type across node_modules.
scope :: Lookup.Cache -> String -> Effect (Maybe String)
scope cache dir = Lookup.memo cache.scopes dir do
  let up = resolvePath dir ".."
  if U.takeRight 13 dir == "/node_modules" then pure Nothing
  else do
    exists <- IO.fileExists (dir <> "/package.json")
    if exists then pure (Just dir)
    else if up == dir then pure Nothing
    else scope cache up

-- .mts and .cts take priority over the nearest package's type. The caller
-- passes the canonical filename, also used to key the dependency graph.
fileMode :: Lookup.Cache -> String -> String -> Effect Mode
fileMode cache kind file
  | not (nodeMode kind) = pure Bundler
  | A.elem (U.takeRight 4 file) [".mts", ".mjs"] = pure NodeImport
  | A.elem (U.takeRight 4 file) [".cts", ".cjs"] = pure NodeRequire
  | otherwise = do
      root <- scope cache (resolvePath file "..")
      case root of
        Nothing -> pure NodeRequire
        Just dir -> do
          info <- Lookup.packageInfo cache NodeImport dir ""
          pure (if info.esm then NodeImport else NodeRequire)

commonJsDeclaration :: Lookup.Cache -> Mode -> String -> Effect Boolean
commonJsDeclaration cache mode file
  | not (isDeclaration file) && mode /= NodeImport = pure false
  | otherwise = map (_ == NodeRequire) (fileMode cache "nodenext" file)

-- Only suggest an extension backed by a source or JS file. Directory
-- indices and standalone .d.ts files are not valid suggestions.
missingExtension :: String -> String -> Effect (Maybe { code :: Int, message :: String })
missingExtension parent specifier = case A.last (split (Pattern "/") specifier) of
  Just name | not (isPackage specifier || U.contains (Pattern ".") name || specifier == "./" || specifier == "../") -> do
    let extensions = [".ts", ".mts", ".cts", ".js", ".mjs", ".cjs"]
        base = IO.relativeTo parent specifier
        explain = "Relative import paths need explicit file extensions in ECMAScript imports when '--moduleResolution' is 'node16' or 'nodenext'. "
    found <- search (map (base <> _) extensions)
    pure case found of
      Nothing -> Just { code: 2834, message: explain <> "Consider adding an extension to the import path." }
      Just file ->
        let suffix = case U.drop (U.length base) file of
              ".mts" -> ".mjs"
              ".cts" -> ".cjs"
              ".ts" -> ".js"
              other -> other
        in Just { code: 2835, message: explain <> "Did you mean '" <> specifier <> suffix <> "'?" }
  _ -> pure Nothing

-- Keep the emitted specifier intact. An explicitly named JavaScript file
-- selects a matching source or declaration, even through package exports.
candidates :: Boolean -> Boolean -> String -> Array String
candidates typed exact path = case unit of
  _
    | isDeclaration path || U.takeRight 3 path == ".ts" || A.elem (U.takeRight 4 path) [".mts", ".cts"] ->
        if typed then [path] else []
    | U.takeRight 3 path == ".js" -> if typed then source (U.dropRight 3 path) else [path]
    | U.takeRight 4 path == ".mjs" ->
        let base = U.dropRight 4 path
        in if typed then [base <> ".mts", base <> ".d.mts"] else [path]
    | U.takeRight 4 path == ".cjs" ->
        let base = U.dropRight 4 path
        in if typed then [base <> ".cts", base <> ".d.cts"] else [path]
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
local :: Lookup.Cache -> Mode -> Boolean -> String -> Effect (Maybe String)
local cache mode typed path | mode == NodeImport = search (candidates typed true path)
local cache mode typed path = do
  file <- search (candidates typed false path)
  case file of
    Just _ -> pure file
    Nothing -> do
      info <- Lookup.packageInfo cache mode path ""
      directory typed path info

packageAt :: Lookup.Cache -> Mode -> Boolean -> String -> String -> Effect (Maybe String)
packageAt cache mode typed root subpath = do
  info <- Lookup.packageInfo cache mode root subpath
  case info.exports of
    Just exports -> search (A.concatMap (candidates typed true <<< resolvePath root) exports)
    Nothing | subpath /= "" -> local cache mode typed (resolvePath root subpath)
    Nothing | mode == NodeImport -> if info.present then directory typed root info else pure Nothing
    Nothing -> do
      file <- search (candidates typed false root)
      case file of
        Just _ -> pure file
        Nothing -> directory typed root info

-- Search all ancestors for types before falling back to untyped JS. At
-- each level, try the package's own declarations before its @types peer.
packages :: Lookup.Cache -> Mode -> String -> String -> Effect (Maybe String)
packages cache mode parent specifier = case unit of
  _
    | A.any invalid parts || U.contains (Pattern "\\") specifier || U.take 1 specifier == "#" -> pure Nothing
    | scoped && A.length parts < 2 -> pure Nothing
    | otherwise -> do
        start <- Lookup.canonical cache (IO.relativeTo parent ".")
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
    loc <- Lookup.locate cache modules
    hit <- if not loc.directory || U.takeRight 13 dir == "/node_modules" then pure Nothing
           else do
             file <- packageAt cache mode typed (resolvePath modules name) subpath
             case file of
               Nothing | typed -> packageAt cache mode true (resolvePath modules ("@types/" <> types)) subpath
               _ -> pure file
    case hit of
      Nothing | up /= dir -> ascend typed up
      _ -> pure hit

-- Within the publishing project, an imports/exports target can refer to
-- output that does not exist until the current build has finished.
mappedTargets :: Lookup.Cache -> Options -> Mode -> String -> Array String -> Effect (Maybe String)
mappedTargets cache opts mode root targets = do
  out <- if opts.outDir == "" then pure "" else map _.path (Lookup.locate cache opts.outDir)
  src <- if opts.rootDir == "" then pure "" else map _.path (Lookup.locate cache opts.rootDir)
  let files target =
        let path = resolvePath root target
        in if out /= "" && src /= "" && U.startsWith (Pattern (out <> "/")) path
           then [resolvePath src (U.drop (U.length out + 1) path), path]
           else [path]
      find typed i = case A.index targets i of
        Nothing | typed -> find false 0
        Nothing -> pure Nothing
        Just target -> do
          hit <- if U.take 2 target == "./" then search (A.concatMap (candidates typed true) (files target))
                 else packages cache mode (root <> "/package.json") target
          case hit of
            Just _ -> pure hit
            Nothing -> find typed (i + 1)
  find true 0

resolveFile :: Lookup.Cache -> Options -> Mode -> String -> String -> Effect (Maybe String)
resolveFile cache opts mode parent specifier =
  Lookup.memo cache.files (Lookup.request mode (IO.relativeTo parent ".") specifier)
    (resolveUncached cache opts mode parent specifier)

resolveUncached :: Lookup.Cache -> Options -> Mode -> String -> String -> Effect (Maybe String)
resolveUncached cache opts mode parent specifier
  | isPackage specifier = do
      start <- Lookup.canonical cache (IO.relativeTo parent ".")
      nearest <- scope cache start
      case nearest of
        Nothing -> packages cache mode parent specifier
        Just dir -> do
          let internal = U.take 1 specifier == "#"
              parts = split (Pattern "/") specifier
              size = if U.take 1 specifier == "@" then 2 else 1
              name = joinWith "/" (A.take size parts)
              path = if internal then specifier else joinWith "/" (A.drop size parts)
          info <- Lookup.packageInfo cache mode dir path
          case info.exports of
            _ | internal -> mappedTargets cache opts mode dir info.imports
            Just targets | name == info.name -> mappedTargets cache opts mode dir targets
            _ -> packages cache mode parent specifier
  | otherwise = do
      let path = IO.relativeTo parent specifier
      file <- local cache mode true path
      case file of
        Just _ -> pure file
        Nothing -> local cache mode false path
