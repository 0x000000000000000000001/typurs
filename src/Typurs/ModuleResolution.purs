module Typurs.ModuleResolution (resolveFile, resolveImport, javascriptName, isDeclaration, isJavaScript, isExternal, fileMode, commonJsDeclaration, missingExtension, relativePath) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as U
import Effect (Effect)
import Typurs.Options (Options, nodeMode)
import Typurs.Package (Mode(..), Package, RawPackage(..))
import Typurs.Project (resolvePath)
import Typurs.Project.Paths as Paths
import Typurs.System as IO
import Typurs.Lookup as Lookup
import Typurs.SharedMap (beginShared, finishShared)

isDeclaration :: String -> Boolean
isDeclaration path = U.takeRight 5 path == ".d.ts" || U.takeRight 6 path == ".d.mts" || U.takeRight 6 path == ".d.cts"

isJavaScript :: String -> Boolean
isJavaScript path = U.takeRight 3 path == ".js" || U.takeRight 4 path == ".mjs" || U.takeRight 4 path == ".cjs"

-- An extension written in source starts the ordinary implementation,
-- declaration, JavaScript search. Only an explicit configuration target
-- can select an existing declaration before its implementation.
javascriptName :: String -> String
javascriptName path
  | U.takeRight 5 path == ".d.ts" = U.dropRight 5 path <> ".js"
  | U.takeRight 6 path == ".d.mts" = U.dropRight 6 path <> ".mjs"
  | U.takeRight 6 path == ".d.cts" = U.dropRight 6 path <> ".cjs"
  | U.takeRight 3 path == ".ts" = U.dropRight 3 path <> ".js"
  | U.takeRight 4 path == ".mts" = U.dropRight 4 path <> ".mjs"
  | U.takeRight 4 path == ".cts" = U.dropRight 4 path <> ".cjs"
  | otherwise = path

isPackage :: String -> Boolean
isPackage path =
  path /= "." && path /= ".." && U.take 2 path /= "./" && U.take 3 path /= "../" && U.take 1 path /= "/"

-- A local package self-reference or #imports mapping can resolve back
-- into this project. The spelling alone does not make a file external.
isExternal :: String -> String -> Boolean
isExternal specifier file = isPackage specifier && U.contains (Pattern "/node_modules/") file

-- Anchor relative command-line inputs (including the implicit tsconfig
-- for --types) before walking up. Otherwise ".." has no fixed point.
-- Resolve only the working directory so symlinked parents keep their scope.
containingDirectory :: Lookup.Cache -> String -> Effect String
containingDirectory cache file
  | U.take 1 file == "/" = pure (resolvePath file "..")
  | otherwise = do
      cwd <- Lookup.canonical cache "."
      pure (resolvePath (resolvePath cwd file) "..")

-- Don't carry the publishing project's module type across node_modules.
scope :: Lookup.Cache -> String -> Effect (Maybe String)
scope cache dir = do
  hit <- beginShared cache.scopes dir
  case hit of
    Just value -> pure value
    Nothing -> do
      let up = resolvePath dir ".."
      val <- if U.takeRight 13 dir == "/node_modules" then pure Nothing
        else do
          exists <- Lookup.fileExists cache (dir <> "/package.json")
          if exists then pure (Just dir)
          else if U.length up >= U.length dir then pure Nothing
          else scope cache up
      finishShared cache.scopes dir val

-- .mts and .cts take priority over the nearest package's type. The caller
-- chooses the path spelling for package references and relative imports.
fileMode :: Lookup.Cache -> String -> String -> Effect Mode
fileMode cache kind file
  | not (nodeMode kind) = pure Bundler
  | A.elem (U.takeRight 4 file) [".mts", ".mjs"] = pure NodeImport
  | A.elem (U.takeRight 4 file) [".cts", ".cjs"] = pure NodeRequire
  | otherwise = do
      root <- containingDirectory cache file >>= scope cache
      case root of
        Nothing -> pure NodeRequire
        Just dir -> do
          raw <- Lookup.rawPackage cache dir
          pure case raw of
            ParsedPackage info | info.esm -> NodeImport
            _ -> NodeRequire

commonJsDeclaration :: Lookup.Cache -> Mode -> String -> Effect Boolean
commonJsDeclaration cache mode file
  | not (isDeclaration file) && mode /= NodeImport = pure false
  | otherwise = map (_ == NodeRequire) (fileMode cache "nodenext" file)

-- Collapse dot segments before probing candidates. Resolving a directory
-- symlink first would give "../sibling" a different parent.
relativePath :: String -> String -> String
relativePath parent specifier =
  let path = IO.relativeTo parent specifier
  in if U.contains (Pattern "/../") path || U.contains (Pattern "/./") path ||
        U.takeRight 3 path == "/.." || U.takeRight 2 path == "/."
     then resolvePath path ""
     else path

-- Only suggest an extension backed by a source or JS file. Directory
-- indices and standalone .d.ts files are not valid suggestions.
missingExtension :: String -> String -> Effect (Maybe { code :: Int, message :: String })
missingExtension parent specifier = case A.last (split (Pattern "/") specifier) of
  Just name | not (isPackage specifier || U.contains (Pattern ".") name || specifier == "./" || specifier == "../") -> do
    let extensions = [".ts", ".mts", ".cts", ".js", ".mjs", ".cjs"]
        base = relativePath parent specifier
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
candidates :: Boolean -> Boolean -> Boolean -> String -> Array String
candidates json typed exact path = case unit of
  _
    | isDeclaration path -> if typed then [path] else []
    | json && U.takeRight 5 path == ".json" -> if typed then [path] else []
    | U.takeRight 3 path == ".ts" -> if typed then source (U.dropRight 3 path) else []
    | U.takeRight 4 path == ".mts" ->
        let base = U.dropRight 4 path
        in if typed then
             if inNodeModules base then [base <> ".d.mts", base <> ".mts"] else [base <> ".mts", base <> ".d.mts"]
           else []
    | U.takeRight 4 path == ".cts" ->
        let base = U.dropRight 4 path
        in if typed then
             if inNodeModules base then [base <> ".d.cts", base <> ".cts"] else [base <> ".cts", base <> ".d.cts"]
           else []
    | U.takeRight 3 path == ".js" -> if typed then source (U.dropRight 3 path) else [path]
    | U.takeRight 4 path == ".mjs" ->
        let base = U.dropRight 4 path
        in if typed then
             if inNodeModules base then [base <> ".d.mts", base <> ".mts"] else [base <> ".mts", base <> ".d.mts"]
           else [path]
    | U.takeRight 4 path == ".cjs" ->
        let base = U.dropRight 4 path
        in if typed then
             if inNodeModules base then [base <> ".d.cts", base <> ".cts"] else [base <> ".cts", base <> ".d.cts"]
           else [path]
    | exact -> []
    | otherwise -> if typed then source path <> (if json then [path <> ".json"] else []) else [path <> ".js"]
  where
  inNodeModules p = U.contains (Pattern "/node_modules/") p
  source base = if inNodeModules base then [base <> ".d.ts", base <> ".ts"] else [base <> ".ts", base <> ".d.ts"]

searchWith :: (String -> Effect Boolean) -> Array String -> Effect (Maybe String)
searchWith check paths = go 0
  where
  go i = case A.index paths i of
    Nothing -> pure Nothing
    Just file -> do
      exists <- check file
      if exists then pure (Just file) else go (i + 1)

search :: Array String -> Effect (Maybe String)
search = searchWith IO.fileExists

searchCached :: Lookup.Cache -> Array String -> Effect (Maybe String)
searchCached = Lookup.firstExisting

directory :: Lookup.Cache -> Boolean -> Boolean -> String -> Package -> Effect (Maybe String)
directory cache json typed path info =
  let entry = if typed && info.types /= "" then info.types else info.main
      file = resolvePath path entry
      probe = candidates json typed false
      index dir = probe (dir <> "/index")
      fields = if entry == "" then [] else probe file <> index file
  in searchCached cache (fields <> index path)

-- Relative directories and legacy package subpaths use their own package
-- fields. Only a bare package request consults the root's exports map.
local :: Lookup.Cache -> Boolean -> Mode -> Boolean -> String -> Effect (Maybe String)
local cache json mode typed path | mode == NodeImport = searchCached cache (candidates json typed true path)
local cache json mode typed path = do
  file <- searchCached cache (candidates json typed false path)
  case file of
    Just _ -> pure file
    Nothing -> do
      info <- Lookup.packageInfo cache mode path ""
      directory cache json typed path info

packageAt :: Lookup.Cache -> Boolean -> Mode -> Boolean -> String -> String -> Effect (Maybe String)
packageAt cache json mode typed root subpath = do
  info <- Lookup.packageInfo cache mode root subpath
  case info.exports of
    Just exports -> searchCached cache (A.concatMap (candidates json typed true <<< resolvePath root) exports)
    Nothing | subpath /= "" -> local cache json mode typed (resolvePath root subpath)
    Nothing | mode == NodeImport -> if info.present then directory cache json typed root info else pure Nothing
    Nothing -> do
      file <- searchCached cache (candidates json typed false root)
      case file of
        Just _ -> pure file
        Nothing -> directory cache json typed root info

-- Nearest ancestor directory (at or above `dir`) that contains a readable
-- or non-missing `node_modules` subdirectory, skipping `/node_modules` itself.
nextNodeModulesDir :: Lookup.Cache -> String -> Effect (Maybe String)
nextNodeModulesDir cache dir = do
  hit <- beginShared cache.nmDirs dir
  case hit of
    Just value -> pure value
    Nothing -> do
      let up = resolvePath dir ".."
          ascendUp = if U.length up < U.length dir then nextNodeModulesDir cache up else pure Nothing
      val <-
        if U.takeRight 13 dir == "/node_modules" then ascendUp
        else do
          ds <- Lookup.dirEntries cache (resolvePath dir "node_modules")
          case ds of
            Lookup.DirMissing -> ascendUp
            _ -> pure (Just dir)
      finishShared cache.nmDirs dir val

-- Search all ancestors for types before falling back to untyped JS. At
-- each level, try the package's own declarations before its @types peer.
packages :: Lookup.Cache -> Boolean -> Mode -> String -> String -> Effect (Maybe String)
packages cache json mode parent specifier = do
  start <- containingDirectory cache parent
  packagesAt cache json mode start specifier

packagesAt :: Lookup.Cache -> Boolean -> Mode -> String -> String -> Effect (Maybe String)
packagesAt cache json mode start specifier = case unit of
  _
    | A.any invalid parts || U.contains (Pattern "\\") specifier || U.take 1 specifier == "#" -> pure Nothing
    | scoped && A.length parts < 2 -> pure Nothing
    | otherwise -> do
        nm0 <- nextNodeModulesDir cache start
        case nm0 of
          Nothing -> pure Nothing
          Just nmDir -> do
            let key = Lookup.request mode nmDir specifier
            hit <- beginShared cache.pkgFiles key
            case hit of
              Just value -> pure value
              Nothing -> do
                found <- ascend true nmDir
                val <- case found of
                  Just _ -> pure found
                  Nothing -> ascend false nmDir
                finishShared cache.pkgFiles key val
  where
  invalid part = part == "" || part == "." || part == ".." || part == "node_modules"
  parts = split (Pattern "/") specifier
  scoped = U.take 1 specifier == "@"
  length = if scoped then 2 else 1
  firstPart = fromMaybe "" (A.head parts)
  name = joinWith "/" (A.take length parts)
  types = if scoped then U.drop 1 (joinWith "__" (A.take 2 parts)) else name
  subpath = joinWith "/" (A.drop length parts)
  ascend typed dir = do
    let modules = resolvePath dir "node_modules"
        up = resolvePath dir ".."
    ds <- Lookup.dirEntries cache modules
    hit <- case ds of
      Lookup.DirMissing -> pure Nothing
      Lookup.DirOk listing -> do
        let hasPkg = Lookup.listingHasPackage listing firstPart scoped
        file <- if not hasPkg then pure Nothing
                else packageAt cache json mode typed (resolvePath modules name) subpath
        case file of
          Nothing | typed -> do
            if not (Lookup.listingHasPackage listing "@types" true) then pure Nothing
            else do
              hasTypesPkg <- Lookup.dirHasPackage cache (modules <> "/@types") types false
              if hasTypesPkg then packageAt cache json mode true (resolvePath modules ("@types/" <> types)) subpath
              else pure Nothing
          _ -> pure file
      Lookup.DirOther -> do
        loc <- Lookup.locate cache modules
        if not loc.directory then pure Nothing
        else do
          file <- packageAt cache json mode typed (resolvePath modules name) subpath
          case file of
            Nothing | typed -> packageAt cache json mode true (resolvePath modules ("@types/" <> types)) subpath
            _ -> pure file
    case hit of
      Just _ -> pure hit
      Nothing | U.length up < U.length dir -> do
        nextNm <- nextNodeModulesDir cache up
        case nextNm of
          Nothing -> pure Nothing
          Just nextDir -> ascend typed nextDir
      Nothing -> pure Nothing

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
          hit <- if U.take 2 target == "./" then searchCached cache (A.concatMap (candidates opts.resolveJsonModule typed true) (files target))
                 else packages cache opts.resolveJsonModule mode (root <> "/package.json") target
          case hit of
            Just _ -> pure hit
            Nothing -> find typed (i + 1)
  find true 0

-- Module specifiers can use project path mappings. Triple-slash type
-- directives call resolveFile directly and retain their own package search.
-- A mapping's targets depend on the declaring config and resolution mode,
-- never on the importing directory. Cache only that part across importers.
resolveImport :: Lookup.Cache -> Options -> Mode -> String -> String ->
  Effect { path :: Maybe String, configured :: Boolean }
resolveImport cache opts mode parent name =
  if A.null opts.mappings || not (Paths.eligible name) then ordinary unit
  else do
      let mapKey = Lookup.request mode "" name
      mapHit <- beginShared cache.mappings mapKey
      mapped <- case mapHit of
        Just value -> pure value
        Nothing -> do
          val <- try (Paths.candidates opts.mappings name) 0
          finishShared cache.mappings mapKey val
      case mapped of
        Just result -> pure { path: Just result.path, configured: result.configured }
        Nothing -> ordinary unit
  where
  ordinary _ = do
    let candidate = if U.takeRight 2 name == "ts" && not (isPackage name) then javascriptName name else name
    direct <- resolveFile cache opts mode parent candidate
    path <- case direct of
      Nothing | not (A.null opts.rootDirs) && not (isPackage name) -> alternatives candidate
      _ -> pure direct
    pure { path, configured: false }
  -- Match the normalized candidate, which can leave the importing file's
  -- own tree through "..". Only the longest directory prefix contributes
  -- a suffix. The original location was already searched in full.
  alternatives candidate =
    let path = resolvePath (IO.relativeTo parent ".") candidate
        prefix dir = if U.takeRight 1 dir == "/" then dir else dir <> "/"
        longest prior dir =
          let root = prefix dir
          in if U.length root > U.length prior && U.startsWith (Pattern root) path then root else prior
        selected = A.foldl longest "" opts.rootDirs
        rest = U.drop (U.length selected) path
        next i = case A.index opts.rootDirs i of
          Nothing -> pure Nothing
          Just dir | prefix dir == selected -> next (i + 1)
          Just dir -> do
            hit <- resolveFile cache opts mode parent (resolvePath dir rest)
            case hit of
              Nothing -> next (i + 1)
              _ -> pure hit
    in if selected == "" then pure Nothing else next 0
  try targets i = case A.index targets i of
    Nothing -> pure Nothing
    Just target -> do
      -- A configured extension names a file directly. If it is absent,
      -- try normal extension substitution before the next fallback.
      let candidate = resolvePath target.base target.text
          configured = target.explicit || not (U.takeRight 3 candidate == ".ts" ||
            A.elem (U.takeRight 4 candidate) [".mts", ".cts"])
          probe typed
            | A.elem (U.takeRight 1 target.text) ["/", "\\"] =
                if mode == NodeImport then pure Nothing
                else Lookup.packageInfo cache mode candidate "" >>= directory cache opts.resolveJsonModule typed candidate
            | otherwise = local cache opts.resolveJsonModule mode typed (javascriptName candidate)
      direct <- if target.explicit then Lookup.fileExists cache candidate else pure false
      file <- if direct then pure (Just candidate) else do
        source <- probe true
        case source of
          Just _ -> pure source
          Nothing -> probe false
      case file of
        Just path -> pure (Just { path, configured })
        Nothing -> try targets (i + 1)

isFolderSpecifier :: String -> Boolean
isFolderSpecifier specifier =
  specifier == "" || specifier == "." || specifier == ".."
    || U.takeRight 1 specifier == "/"
    || U.takeRight 2 specifier == "/."
    || U.takeRight 3 specifier == "/.."

resolveFile :: Lookup.Cache -> Options -> Mode -> String -> String -> Effect (Maybe String)
resolveFile cache opts mode parent specifier = do
  let pkg = isPackage specifier
      relPath = if pkg then "" else relativePath parent specifier
      folder = if pkg then false else isFolderSpecifier specifier
      key = if pkg
            then Lookup.request mode (IO.relativeTo parent ".") specifier
            else Lookup.request mode (if folder then "#dir" else "#rel") relPath
  hit <- beginShared cache.files key
  case hit of
    Just value -> pure value
    Nothing -> do
      val <- if pkg
             then resolvePackageUncached cache opts mode parent specifier
             else resolveRelativeUncached cache opts mode folder relPath
      finishShared cache.files key val

resolveRelativeUncached :: Lookup.Cache -> Options -> Mode -> Boolean -> String -> Effect (Maybe String)
resolveRelativeUncached cache opts mode folder path = do
  let probe typed
        | not folder = local cache opts.resolveJsonModule mode typed path
        | mode == NodeImport = pure Nothing
        | otherwise = Lookup.packageInfo cache mode path "" >>= directory cache opts.resolveJsonModule typed path
  file <- probe true
  case file of
    Just _ -> pure file
    Nothing -> probe false

resolvePackageUncached :: Lookup.Cache -> Options -> Mode -> String -> String -> Effect (Maybe String)
resolvePackageUncached cache opts mode parent specifier = do
  start <- containingDirectory cache parent
  nearest <- scope cache start
  case nearest of
    Nothing -> packagesAt cache opts.resolveJsonModule mode start specifier
    Just dir -> do
      raw <- Lookup.rawPackage cache dir
      let internal = U.take 1 specifier == "#"
      case raw of
        ParsedPackage r | internal ->
          if isJust r.importsAt then do
            info <- Lookup.packageInfo cache mode dir specifier
            mappedTargets cache opts mode dir info.imports
          else pure Nothing
        ParsedPackage r | isJust r.exportsAt -> do
          let parts = split (Pattern "/") specifier
              size = if U.take 1 specifier == "@" then 2 else 1
              name = joinWith "/" (A.take size parts)
          if name /= r.name then packagesAt cache opts.resolveJsonModule mode start specifier
          else do
            let path = joinWith "/" (A.drop size parts)
            info <- Lookup.packageInfo cache mode dir path
            case info.exports of
              Just targets -> mappedTargets cache opts mode dir targets
              Nothing -> packagesAt cache opts.resolveJsonModule mode start specifier
        _ -> if internal then pure Nothing else packagesAt cache opts.resolveJsonModule mode start specifier
