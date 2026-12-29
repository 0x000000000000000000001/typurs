module Main where

import Prelude
import Control.Parallel as Par
import Data.Array as A
import Data.Set as Set
import Data.Foldable (for_, any, foldM)
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Data.Traversable (traverse)
import Effect (Effect)
import Effect.Aff (launchAff_)
import Effect.Class (liftEffect)
import Typurs.Options (Options, options, help, moduleErrors)
import Typurs.Project (DirSnapshot, loadProjectWithDirs, locate, resolvePath)
import Typurs.SourceMap as SourceMap
import Typurs.Directives (declarationText)
import Typurs.Compiler (compileWithDirs)
import Typurs.ModuleResolution (isDeclaration)
import Typurs.System as IO

main :: Effect Unit
main = do
  args <- IO.argv
  let opts = options args
  if opts.action /= "" then IO.stdout opts.action
  else if opts.error /= "" then failUsage opts.error
  else if opts.project /= "" then project opts opts.project
  else do
    found <- if opts.ignoreConfig then pure false else IO.fileExists "tsconfig.json"
    if found && not (A.null opts.files) then
      failUsage "TS5112: tsconfig.json is present but will not be loaded if files are specified on commandline. Use '--ignoreConfig' to skip this error."
    else if found then project opts "."
    else if A.null opts.files then IO.stdout help
    else run [] [] opts

project :: Options -> String -> Effect Unit
project opts path = do
  loaded <- loadProjectWithDirs opts.clearPaths opts.clearBaseUrl path
  let cfg = loaded.project
  if cfg.error /= "" then failUsage cfg.error
  else run loaded.dirs cfg.issues (opts
    { files = cfg.files
    , configFile = cfg.configFile
    , mappings = cfg.mappings
    , rootDirs = if opts.clearRootDirs then [] else cfg.rootDirs
    , typePackages = if opts.typesSpecified then opts.typePackages else cfg.typePackages
    , typeRoots = if opts.rootsSpecified then opts.typeRoots else cfg.typeRoots
    , libs = if opts.libsSpecified then opts.libs else cfg.libs
    , outDir = if opts.outDir == "" then cfg.outDir else opts.outDir
    , rootDir = if opts.rootDir == "" then cfg.rootDir else opts.rootDir
    , moduleKind = if opts.moduleKind == "" then cfg.moduleKind else opts.moduleKind
    , moduleDetection = if opts.moduleDetection == "" then cfg.moduleDetection else opts.moduleDetection
    , moduleResolution = if opts.moduleResolution == "" then cfg.moduleResolution else opts.moduleResolution
    , skipLibCheck = if opts.skipLibSpecified then opts.skipLibCheck else cfg.skipLibCheck
    , noEmit = opts.noEmit || cfg.noEmit
    , noEmitOnError = opts.noEmitOnError || cfg.noEmitOnError
    , noCheck = opts.noCheck || cfg.noCheck
    , target = if opts.target == "" then cfg.target else opts.target
    , experimentalDecorators = if opts.decoratorsSpecified then opts.experimentalDecorators else cfg.experimentalDecorators
    , allowUmdGlobalAccess = if opts.umdSpecified then opts.allowUmdGlobalAccess else cfg.allowUmdGlobalAccess
    , allowImportingTsExtensions = if opts.importingTsSpecified then opts.allowImportingTsExtensions else cfg.allowImportingTsExtensions
    , resolveJsonModule = if opts.resolveJsonSpecified then opts.resolveJsonModule else cfg.resolveJsonModule
    , noUncheckedIndexedAccess = if opts.checkedIndexSpecified then opts.noUncheckedIndexedAccess else cfg.noUncheckedIndexedAccess
    , useUnknownInCatchVariables = if opts.unknownCatchSpecified then opts.useUnknownInCatchVariables else cfg.useUnknownInCatchVariables
    , useDefineForClassFields = if opts.defineFieldsSpecified then opts.useDefineForClassFields else cfg.useDefineForClassFields
    , allowUnreachableCode = if opts.unreachableSpecified then opts.allowUnreachableCode else cfg.allowUnreachableCode
    , noUnusedLocals = if opts.unusedLocalsSpecified then opts.noUnusedLocals else cfg.noUnusedLocals
    , sourceMap = if opts.sourceMapSpecified then opts.sourceMap else cfg.sourceMap
    , declaration = opts.declaration || cfg.declaration
    , emitDeclarationOnly = opts.emitDeclarationOnly || cfg.emitDeclarationOnly
    })

failUsage :: String -> Effect Unit
failUsage message = do
  IO.stderr ("error " <> message)
  IO.exitStatus 1

run :: Array DirSnapshot -> Array { file :: String, errors :: Array String } -> Options -> Effect Unit
run preDirs configIssues opts = do
  let incompatible = moduleErrors opts
  if not (A.null incompatible) then do
    for_ configIssues \d -> for_ d.errors IO.stderr
    for_ incompatible (IO.stderr <<< ("error " <> _))
    IO.exitStatus (if opts.noEmitOnError then 1 else 2)
  else if opts.emitDeclarationOnly && not opts.declaration then do
    IO.stderr "error TS5069: Option 'emitDeclarationOnly' cannot be specified without specifying option 'declaration' or option 'composite'."
    IO.exitStatus 2
  else if opts.allowImportingTsExtensions && not opts.noEmit && not opts.emitDeclarationOnly then do
    IO.stderr "error TS5096: Option 'allowImportingTsExtensions' can only be used when one of 'noEmit', 'emitDeclarationOnly', or 'rewriteRelativeImportExtensions' is set."
    IO.exitStatus 2
  else compileAndEmit preDirs configIssues opts

compileAndEmit :: Array DirSnapshot -> Array { file :: String, errors :: Array String } -> Options -> Effect Unit
compileAndEmit preDirs configIssues opts = launchAff_ $ compileWithDirs preDirs opts \results -> do
  liftEffect do
    if A.null configIssues then for_ results \r -> for_ r.output.errors IO.stderr
    else do
      let report r = { file: r.output.file, errors: r.output.errors }
          diagnostics = A.sortBy (\a b -> compare a.file b.file) (configIssues <> map report results)
      for_ diagnostics \d -> for_ d.errors IO.stderr
  let errors = not (A.null configIssues) || any (\r -> not (A.null r.output.errors)) results
  if opts.noEmit then pure (if errors then 2 else 0)
  else if opts.noEmitOnError && errors then pure 1
  else do
    let declaration = isDeclaration
        emitted = A.filter (\r -> r.output.canEmit && not (declaration r.output.file)) results
        declarations = A.filter (declaration <<< _.file <<< _.output) results
        sources = map _.key emitted
    root <- liftEffect (if opts.rootDir /= "" then IO.canonical opts.rootDir else pure (IO.commonDir sources))
    cwd <- liftEffect (if opts.sourceMap || opts.declaration then map _.path (locate ".") else pure "")
    let outputs = A.concatMap (\r -> plan cwd root r.key r.output) emitted
        paths = map _.path outputs
    -- A declaration input can also be the destination of a generated .d.ts.
    -- Compare canonical paths before writing any file, including symlinks.
    let inputs = Set.fromFoldable (map _.key declarations)
    targets <- liftEffect (if A.null declarations then pure [] else traverse IO.canonical paths)
    if any (flip Set.member inputs) targets then do
      liftEffect (IO.stderr "error TS5055: Cannot write a file because it would overwrite an input file.")
      pure 1
    else if A.elem "" paths then do
      liftEffect (IO.stderr ("error TS6059: Source file is not under 'rootDir' '" <> root <> "'."))
      pure 1
    else if Set.size (Set.fromFoldable paths) /= A.length paths then do
      liftEffect (IO.stderr "error TS5056: Cannot write file because it would be overwritten by multiple input files.")
      pure 1
    else do
      writeFailed <-
        if A.length outputs < 12 then liftEffect (foldM writeResult false outputs)
        else do
          -- Cap concurrent file creation to avoid per-directory filesystem
          -- lock contention when many emitted files share one output directory.
          let n = A.length outputs
              chunks = 3
              step = (n + chunks - 1) / chunks
              groups = A.mapMaybe (\i ->
                let slice = A.slice (i * step) ((i + 1) * step) outputs
                in if A.null slice then Nothing else Just slice) (A.range 0 (chunks - 1))
              writeGroup grp = foldM (\errs o -> do
                err <- IO.writeText o.path o.text
                pure (if err == "" then errs else A.snoc errs { path: o.path, err })) [] grp
          grouped <- Par.parTraverse (liftEffect <<< writeGroup) groups
          let allErrs = A.concat grouped
          liftEffect (for_ allErrs \e -> IO.stderr ("error TS5033: Could not write file '" <> e.path <> "': " <> e.err))
          pure (not (A.null allErrs))
      -- A failed declaration emit skips that output even when the
      -- JavaScript file has already been written.
      let skipped = opts.declaration && any (\r -> r.output.declarationError /= "") emitted
      pure (if errors || writeFailed then (if skipped then 1 else 2) else 0)
  where
  plan cwd root file result =
    let mts = CU.takeRight 4 file == ".mts"
        path = IO.outputPath root opts.outDir file
        target = path (if mts then "mjs" else "js")
        js
          | opts.emitDeclarationOnly = []
          | not opts.sourceMap = [{ path: target, text: result.js }]
          | otherwise =
              let output = SourceMap.document file (resolvePath cwd target) result.js result.mappings
              in [ { path: target, text: output.js }
                 , { path: target <> ".map", text: output.json }
                 ]
        types = if opts.declaration && result.declarationError == ""
                then
                  let destination source = IO.outputPath root opts.outDir source
                        (if CU.takeRight 4 source == ".mts" then "d.mts" else if CU.takeRight 4 source == ".cts" then "d.cts" else "d.ts")
                      absolute source = resolvePath cwd (destination source)
                      text = if A.null result.directives then result.dts
                             else declarationText (absolute file) absolute result.directives result.dts
                  in [{ path: destination file, text }]
                else []
    in js <> types

  writeResult failed output = do
    err <- IO.writeText output.path output.text
    if err == "" then pure failed
    else do
      IO.stderr ("error TS5033: Could not write file '" <> output.path <> "': " <> err)
      pure true
