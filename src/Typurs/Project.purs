module Typurs.Project (Project, DirSnapshot, loadProject, loadProjectWithDirs, locate, resolvePath) where

import Prelude
import Typurs.Project.Paths as Paths
import Typurs.Project.Extends as Extends
import Data.Array as A
import Data.Foldable (any, foldM)
import Data.Maybe (Maybe(..))
import Data.Map as Map
import Data.Set as Set
import Data.List as List
import Data.String.CodeUnits as U
import Effect (Effect)
import Effect.Ref as Ref
import Typurs.Project.Config (Config, parse, defaults, overlay)
import Typurs.Project.Glob as Glob
import Typurs.System as IO

type Project =
  { files :: Array String, outDir :: String, rootDir :: String
  , rootDirs :: Array String
  , mappings :: Array Paths.Rule, issues :: Array { file :: String, errors :: Array String }
  , typePackages :: Array String, typeRoots :: Array String, libs :: Array String, configFile :: String
  , moduleKind :: String, moduleResolution :: String, moduleDetection :: String, skipLibCheck :: Boolean
  , target :: String, experimentalDecorators :: Boolean
  , noEmit :: Boolean, noEmitOnError :: Boolean, noCheck :: Boolean, noUncheckedIndexedAccess :: Boolean, allowUmdGlobalAccess :: Boolean, allowImportingTsExtensions :: Boolean, resolveJsonModule :: Boolean
  , useUnknownInCatchVariables :: Boolean, useDefineForClassFields :: Boolean
  , allowUnreachableCode :: Boolean, noUnusedLocals :: Boolean
  , declaration :: Boolean, emitDeclarationOnly :: Boolean, sourceMap :: Boolean
  , error :: String
  }

type DirSnapshot = { dir :: String, names :: Array String, kinds :: Array Int }

foreign import locate :: String -> Effect { path :: String, base :: String, directory :: Boolean }
foreign import resolvePath :: String -> String -> String
foreign import enumerate :: Array String -> (String -> Boolean -> Boolean) ->
  Effect { files :: Array String, dirs :: Array DirSnapshot, error :: String }

failure :: String -> Project
failure error =
  { files: [], outDir: "", rootDir: ""
  , rootDirs: [], mappings: [], issues: [], typePackages: [], typeRoots: [], libs: [], configFile: ""
  , moduleKind: "", moduleResolution: "", moduleDetection: "", skipLibCheck: false
  , target: "", experimentalDecorators: false
  , noEmit: false, noEmitOnError: false, noCheck: false, noUncheckedIndexedAccess: false, allowUmdGlobalAccess: false, allowImportingTsExtensions: false, resolveJsonModule: false, useUnknownInCatchVariables: true, useDefineForClassFields: true, allowUnreachableCode: true, noUnusedLocals: false, declaration: false, emitDeclarationOnly: false
  , sourceMap: false, error
  }

loadProject :: Boolean -> Boolean -> String -> Effect Project
loadProject clearPaths clearBaseUrl path =
  map _.project (loadProjectWithDirs clearPaths clearBaseUrl path)

loadProjectWithDirs :: Boolean -> Boolean -> String -> Effect { project :: Project, dirs :: Array DirSnapshot }
loadProjectWithDirs clearPaths clearBaseUrl path = do
  loc <- locate path
  let file = if loc.directory then resolvePath loc.base "tsconfig.json" else loc.path
      fail msg = pure { project: failure msg, dirs: [] }
  input <- IO.readText file
  if input.error /= "" then fail (if loc.directory
    then "TS5057: Cannot find a tsconfig.json file at the specified directory: '" <> path <> "'."
    else "TS5058: The specified path does not exist: '" <> path <> "'.")
  else do
    cache <- Ref.new Map.empty
    cfg <- expand cache loc.base [] file loc.base input.text
    if cfg.error /= "" then fail cfg.error
    else if cfg.hasFiles && A.null cfg.files && A.null cfg.parseIssues then
      fail ("TS18002: The 'files' list in config file '" <> file <> "' is empty.")
    else if any (suffix "/**") cfg.include then
      fail "TS5010: File specification cannot end in a recursive directory wildcard ('**')."
    else discover file loc.base (cfg
      { mappings = if clearPaths then [] else cfg.mappings
      , baseUrl = if clearBaseUrl then "" else cfg.baseUrl })

-- A base may be reached through several parents. Cache fully expanded
-- configs only within this project, where the configDir template is fixed.
expand :: Ref.Ref (Map.Map String Config) -> String -> Array String -> String -> String -> String -> Effect Config
expand cache root stack file base text = do
  let cfg = parse file text
      resolve name =
        let target = Paths.target root base name
        in resolvePath target.base target.text
      directory name = if name == "" then "" else resolve name
      child = cfg
        { files = map resolve cfg.files
        , pathsBase = base, baseUrl = directory cfg.baseUrl
        , rootDirs = map resolve cfg.rootDirs
        , typeRoots = map resolve cfg.typeRoots
        , include = map resolve cfg.include
        , exclude = map resolve cfg.exclude
        , rootDir = directory cfg.rootDir
        , outDir = directory cfg.outDir
        }
  if cfg.error /= "" || A.null cfg.bases then pure child
  else if A.elem file stack then pure (report defaults global 18000 ("Circularity detected while resolving configuration '" <> file <> "'."))
  else if A.length stack >= 64 then pure (defaults { error = "TS90002: Configuration nesting limit exceeded." })
  else do
    parents <- foldM inherit defaults cfg.bases
    pure (overlay parents child)
  where
  global = { file: "", index: 0, position: "" }
  report prior site code message = prior { parseIssues = A.snoc prior.parseIssues { site, code, message } }
  inherit prior ref
    | prior.error /= "" = pure prior
    | ref.name == "" = pure (report prior ref.site 18051 "Compiler option 'extends' cannot be given an empty string.")
    | otherwise = do
        found <- Extends.lookup resolvePath base ref.name
        case found of
          Nothing -> pure (report prior ref.site 6053 ("File '" <> ref.name <> "' not found."))
          Just path -> do
            loc <- locate path
            known <- Ref.read cache
            case Map.lookup loc.path known of
              Just parent -> pure (overlay prior parent)
              Nothing -> do
                input <- IO.readText loc.path
                if input.error /= "" then pure (report prior global 5083 ("Cannot read file '" <> loc.path <> "'."))
                else do
                  parent <- expand cache root (A.cons file stack) loc.path loc.base input.text
                  -- Cycle results depend on the active chain.
                  unless (A.any (\d -> d.code == 18000) parent.parseIssues)
                    (Ref.modify_ (Map.insert loc.path parent) cache)
                  pure (overlay prior parent)

suffix :: String -> String -> Boolean
suffix ext name = U.takeRight (U.length ext) name == ext

source :: String -> Boolean
source name = suffix ".ts" name || suffix ".mts" name || suffix ".tsx" name || suffix ".cts" name

supported :: String -> Boolean
supported name =
  suffix ".ts" name || suffix ".mts" name || suffix ".cts" name

dedup :: Array String -> Array String
dedup xs =
  let step acc x =
        if Set.member x acc.seen then acc
        else { seen: Set.insert x acc.seen, rev: List.Cons x acc.rev }
  in A.fromFoldable (List.reverse (A.foldl step { seen: Set.empty, rev: List.Nil } xs).rev)

discover :: String -> String -> Config -> Effect { project :: Project, dirs :: Array DirSnapshot }
discover file base cfg = do
  let resolve = resolvePath base
      entries = Paths.usable cfg.mappings
      mappings = map (Paths.compile base cfg.pathsBase) entries
      removed = if cfg.baseUrl == "" then [] else [Paths.removed base cfg.baseUrl cfg.baseUrlSite]
      optionIssues = A.concatMap _.issues entries <> removed
      rootDir = resolve cfg.rootDir
      outDir = if cfg.outDir == "" then "" else resolve cfg.outDir
      specs = if cfg.hasFiles || cfg.hasInclude then cfg.include else [ "**/*" ]
      includes = map (Glob.compile <<< resolve) specs
      excludes = map (Glob.compile <<< resolve) cfg.exclude
      roots = dedup (map Glob.root includes)
      accept path directory =
        (directory || source path) &&
          not (Glob.hiddenPath path || (outDir /= "" && Glob.within outDir path)) &&
          not (any (\g -> Glob.matchesPath g path) excludes) &&
          any (\g -> Glob.allowsPath directory g path) includes
  found <- enumerate roots accept
  -- Explicit files are additive and take precedence over exclusions.
  let files = dedup (map resolve cfg.files <> found.files)
      invalid = A.find (not <<< supported) files
      noInputs = "No inputs were found in config file '" <> file <> "'."
      emptyIssue = { site: { file: "", index: 0, position: "" }, code: 18003, message: noInputs }
      parsed = if A.null files && not cfg.hasFiles then A.snoc cfg.parseIssues emptyIssue else cfg.parseIssues
      issues = Paths.render file cfg.optionSite parsed optionIssues
      fail msg = pure { project: failure msg, dirs: [] }
  if found.error /= "" then fail ("Cannot enumerate project files: " <> found.error)
  else if A.null files && A.null cfg.parseIssues then fail ("TS18003: " <> noInputs)
  else case invalid of
    Just name -> fail ("Unsupported project source file '" <> name <> "'.")
    Nothing -> pure
      { dirs: found.dirs
      , project:
          { files, outDir, rootDir, mappings, issues, rootDirs: cfg.rootDirs
          , typePackages: cfg.typePackages, typeRoots: cfg.typeRoots, libs: cfg.libs, configFile: file
          , moduleKind: cfg.moduleKind, moduleResolution: cfg.moduleResolution, moduleDetection: cfg.moduleDetection, skipLibCheck: cfg.skipLibCheck
          , noEmit: cfg.noEmit, noEmitOnError: cfg.noEmitOnError
          -- Invalid effective options block semantic diagnostics in TS7. Parse
          -- errors like TS5024 alone still permit normal checking. Both kinds
          -- produce a failing exit status and respect noEmitOnError.
          , noCheck: cfg.noCheck || not (A.null optionIssues)
          , declaration: cfg.declaration, emitDeclarationOnly: cfg.emitDeclarationOnly
          , noUncheckedIndexedAccess: cfg.noUncheckedIndexedAccess
          , useUnknownInCatchVariables: cfg.useUnknownInCatchVariables
          , useDefineForClassFields: cfg.useDefineForClassFields
          , allowUnreachableCode: cfg.allowUnreachableCode
          , noUnusedLocals: cfg.noUnusedLocals
          , target: cfg.target
          , experimentalDecorators: cfg.experimentalDecorators
          , allowUmdGlobalAccess: cfg.allowUmdGlobalAccess
          , allowImportingTsExtensions: cfg.allowImportingTsExtensions
          , resolveJsonModule: cfg.resolveJsonModule
          , sourceMap: cfg.sourceMap, error: ""
          }
      }
