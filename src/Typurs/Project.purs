module Typurs.Project (Project, loadProject, locate, resolvePath) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldM)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as U
import Effect (Effect)
import Typurs.Project.Config (Config, parse, defaults, overlay)
import Typurs.Project.Glob as Glob
import Typurs.System as IO

type Project =
  { files :: Array String, outDir :: String, rootDir :: String
  , typePackages :: Array String, typeRoots :: Array String, configFile :: String
  , moduleKind :: String, moduleResolution :: String, skipLibCheck :: Boolean
  , noEmit :: Boolean, noEmitOnError :: Boolean, noCheck :: Boolean, noUncheckedIndexedAccess :: Boolean
  , declaration :: Boolean, emitDeclarationOnly :: Boolean, sourceMap :: Boolean
  , error :: String
  }

foreign import locate :: String -> Effect { path :: String, base :: String, directory :: Boolean }
foreign import resolvePath :: String -> String -> String
foreign import enumerate :: Array String -> (String -> Boolean -> Boolean) ->
  Effect { files :: Array String, error :: String }

failure :: String -> Project
failure error =
  { files: [], outDir: "", rootDir: ""
  , typePackages: [], typeRoots: [], configFile: ""
  , moduleKind: "", moduleResolution: "", skipLibCheck: false
  , noEmit: false, noEmitOnError: false, noCheck: false, noUncheckedIndexedAccess: false, declaration: false, emitDeclarationOnly: false
  , sourceMap: false, error
  }

loadProject :: String -> Effect Project
loadProject path = do
  loc <- locate path
  let file = if loc.directory then resolvePath loc.base "tsconfig.json" else loc.path
  input <- IO.readText file
  if input.error /= "" then pure (failure (if loc.directory
    then "TS5057: Cannot find a tsconfig.json file at the specified directory: '" <> path <> "'."
    else "TS5058: The specified path does not exist: '" <> path <> "'."))
  else do
    cfg <- expand [] file loc.base input.text
    if cfg.error /= "" then pure (failure cfg.error)
    else if cfg.hasFiles && A.null cfg.files then
      pure (failure ("TS18002: The 'files' list in config file '" <> file <> "' is empty."))
    else if any (suffix "/**") cfg.include then
      pure (failure "TS5010: File specification cannot end in a recursive directory wildcard ('**').")
    else discover file loc.base cfg

expand :: Array String -> String -> String -> String -> Effect Config
expand stack file base text = do
  let cfg = parse file text
      resolve = resolvePath base
      directory name = if name == "" then "" else resolve name
      child = cfg
        { files = map resolve cfg.files
        , typeRoots = map resolve cfg.typeRoots
        , include = map resolve cfg.include
        , exclude = map resolve cfg.exclude
        , rootDir = directory cfg.rootDir
        , outDir = directory cfg.outDir
        }
  if cfg.error /= "" || A.null cfg.bases then pure child
  else if A.elem file stack then pure (defaults { error = "TS18000: Circularity detected while resolving configuration '" <> file <> "'." })
  else if A.length stack >= 64 then pure (defaults { error = "TS90002: Configuration nesting limit exceeded." })
  else do
    parents <- foldM inherit defaults cfg.bases
    pure (overlay parents child)
  where
  inherit prior path
    | prior.error /= "" = pure prior
    | not (U.take 2 path == "./" || U.take 3 path == "../" || U.take 1 path == "/") =
        pure (prior { error = "Only relative and absolute paths are supported for 'extends'." })
    | otherwise = do
        let full = resolvePath base path
        exists <- IO.fileExists full
        loc <- locate (if exists || suffix ".json" full then full else full <> ".json")
        input <- IO.readText loc.path
        if input.error /= "" then pure (prior { error = "TS5083: Cannot read file '" <> loc.path <> "'." })
        else do
          parent <- expand (A.cons file stack) loc.path loc.base input.text
          pure (overlay prior parent)

suffix :: String -> String -> Boolean
suffix ext name = U.takeRight (U.length ext) name == ext

source :: String -> Boolean
source name = suffix ".ts" name || suffix ".mts" name || suffix ".tsx" name || suffix ".cts" name

supported :: String -> Boolean
supported name =
  suffix ".ts" name || suffix ".mts" name || suffix ".cts" name

discover :: String -> String -> Config -> Effect Project
discover file base cfg = do
  let resolve = resolvePath base
      rootDir = resolve cfg.rootDir
      outDir = if cfg.outDir == "" then "" else resolve cfg.outDir
      specs = if cfg.hasFiles || cfg.hasInclude then cfg.include else [ "**/*" ]
      includes = map (Glob.compile <<< resolve) specs
      excludes = map (Glob.compile <<< resolve) cfg.exclude
      roots = A.nub (map Glob.root includes)
      accept path directory =
        let parts = Glob.segments path
        in (directory || source path) &&
           not (Glob.hidden parts || (outDir /= "" && Glob.within outDir path)) &&
           not (any (\g -> Glob.matches g parts) excludes) &&
           any (\g -> Glob.allows directory g parts) includes
  found <- enumerate roots accept
  -- Explicit files are additive and take precedence over exclusions.
  let files = A.nub (map resolve cfg.files <> found.files)
      invalid = A.find (not <<< supported) files
  if found.error /= "" then pure (failure ("Cannot enumerate project files: " <> found.error))
  else if A.null files then pure (failure ("TS18003: No inputs were found in config file '" <> file <> "'."))
  else case invalid of
    Just name -> pure (failure ("Unsupported project source file '" <> name <> "'."))
    Nothing -> pure
      { files, outDir, rootDir
      , typePackages: cfg.typePackages, typeRoots: cfg.typeRoots, configFile: file
      , moduleKind: cfg.moduleKind, moduleResolution: cfg.moduleResolution, skipLibCheck: cfg.skipLibCheck
      , noEmit: cfg.noEmit, noEmitOnError: cfg.noEmitOnError, noCheck: cfg.noCheck
      , declaration: cfg.declaration, emitDeclarationOnly: cfg.emitDeclarationOnly
      , noUncheckedIndexedAccess: cfg.noUncheckedIndexedAccess
      , sourceMap: cfg.sourceMap, error: ""
      }
