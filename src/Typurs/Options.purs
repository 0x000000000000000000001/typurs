module Typurs.Options (Options, options, help, version, moduleErrors, nodeMode, validModule, validResolution, validDetection) where

import Prelude
import Typurs.Project.Paths as Paths
import Data.Array as A
import Data.Maybe (fromMaybe)
import Data.String (Pattern(..), joinWith, split, toLower, trim)
import Data.String.CodeUnits as String

version :: String
version = "typurs 0.1.0-dev (PureScript / purust, experimental TypeScript 7 subset)"

help :: String
help = joinWith "\n"
  [ version
  , ""
  , "Usage: typurs [options] file.ts ..."
  , "       typurs --project tsconfig.json"
  , ""
  , "  --noEmit           Check without writing JavaScript"
  , "  --noEmitOnError    Skip all outputs if any input has errors"
  , "  --noCheck          Parse and emit, skipping type checking"
  , "  --sourceMap        Write .js.map or .mjs.map files"
  , "  --declaration, -d  Generate type declarations"
  , "  --emitDeclarationOnly   Only generate declarations (requires -d)"
  , "  --rootDir DIR      Set the source root"
  , "  --ignoreConfig     Skip tsconfig.json when passing source files"
  , "  --outDir DIR       Write JavaScript under DIR"
  , "  --noUncheckedIndexedAccess  Add undefined to unchecked reads"
  , "  --strict           Use strict checking (default)"
  , "  --target esnext    Keep modern JavaScript syntax"
  , "  --module MODE      esnext, node16 or nodenext (ESM JavaScript emit only)"
  , "  --moduleDetection MODE    auto, legacy or force"
  , "  --moduleResolution MODE   bundler, node16 or nodenext"
  , "  --types            Comma-separated list of type packages to include"
  , "  --typeRoots        Comma-separated directories of type packages"
  , "  --lib              Comma-separated list of standard library files"
  , "  --skipLibCheck     Skip type errors inside declaration files"
  , "  --version, -v      Show the version"
  ]

type Options =
  { files :: Array String, outDir :: String, rootDir :: String, project :: String
  , target :: String, experimentalDecorators :: Boolean
  , noEmit :: Boolean, noEmitOnError :: Boolean, noCheck :: Boolean, noUncheckedIndexedAccess :: Boolean, allowUmdGlobalAccess :: Boolean, allowImportingTsExtensions :: Boolean, resolveJsonModule :: Boolean
  , useUnknownInCatchVariables :: Boolean, useDefineForClassFields :: Boolean
  , allowUnreachableCode :: Boolean, noUnusedLocals :: Boolean
  , declaration :: Boolean, emitDeclarationOnly :: Boolean
  , sourceMap :: Boolean, sourceMapSpecified :: Boolean, checkedIndexSpecified :: Boolean, umdSpecified :: Boolean, importingTsSpecified :: Boolean, resolveJsonSpecified :: Boolean, decoratorsSpecified :: Boolean
  , unknownCatchSpecified :: Boolean, defineFieldsSpecified :: Boolean
  , unreachableSpecified :: Boolean, unusedLocalsSpecified :: Boolean
  , moduleKind :: String, moduleResolution :: String, moduleDetection :: String
  , skipLibCheck :: Boolean, skipLibSpecified :: Boolean
  , rootDirs :: Array String, clearRootDirs :: Boolean
  , mappings :: Array Paths.Rule, clearPaths :: Boolean, clearBaseUrl :: Boolean
  , typePackages :: Array String, typeRoots :: Array String, libs :: Array String, configFile :: String
  , typesSpecified :: Boolean, rootsSpecified :: Boolean, libsSpecified :: Boolean
  , action :: String, error :: String, ignoreConfig :: Boolean
  }

options :: Array String -> Options
options args = loop 0
  { files: [], outDir: "", rootDir: "", project: ""
  , target: "", experimentalDecorators: false
  , noEmit: false, noEmitOnError: false, noCheck: false, noUncheckedIndexedAccess: false, allowUmdGlobalAccess: false, allowImportingTsExtensions: false, resolveJsonModule: false, useUnknownInCatchVariables: true, useDefineForClassFields: true, allowUnreachableCode: true, noUnusedLocals: false, declaration: false, emitDeclarationOnly: false
  , moduleKind: "", moduleResolution: "", moduleDetection: "", skipLibCheck: false, skipLibSpecified: false
  , rootDirs: [], clearRootDirs: false
  , mappings: [], clearPaths: false, clearBaseUrl: false
  , typePackages: [], typeRoots: [], libs: [], configFile: "", typesSpecified: false, rootsSpecified: false, libsSpecified: false
  , sourceMap: false, sourceMapSpecified: false, checkedIndexSpecified: false, umdSpecified: false, importingTsSpecified: false, resolveJsonSpecified: false, decoratorsSpecified: false, unknownCatchSpecified: false, defineFieldsSpecified: false, unreachableSpecified: false, unusedLocalsSpecified: false, action: "", error: "", ignoreConfig: false }
  where
  loop i opts
    | i >= A.length args =
        if opts.project /= "" && not (A.null opts.files)
        then opts { error = "TS5042: Option 'project' cannot be mixed with source files on a command line." }
        else opts
    | otherwise =
        let arg = fromMaybe "" (A.index args i)
            value = fromMaybe "" (A.index args (i + 1))
            list = A.filter (_ /= "") (map trim (split (Pattern ",") value))
            again = loop (i + 1)
            consume o = if value == "" || startsDash value
                        then opts { error = "TS6044: Compiler option '" <> arg <> "' expects an argument." }
                        else loop (i + 2) o
            invalid = opts { error = "Unsupported option or value: " <> arg <> " " <> value }
        in case toLower arg of
          "-v" -> opts { action = version }
          "--version" -> opts { action = version }
          "-h" -> opts { action = help }
          "--help" -> opts { action = help }
          "--ignoreconfig" -> again (opts { ignoreConfig = true })
          "--declaration" -> again (opts { declaration = true })
          "-d" -> again (opts { declaration = true })
          "--emitdeclarationonly" -> again (opts { emitDeclarationOnly = true })
          "--allowumdglobalaccess" ->
            let enabled = opts { allowUmdGlobalAccess = value /= "false", umdSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--allowimportingtsextensions" ->
            let enabled = opts { allowImportingTsExtensions = value /= "false", importingTsSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--resolvejsonmodule" ->
            let enabled = opts { resolveJsonModule = value /= "false", resolveJsonSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--incremental" -> if value == "false" then consume opts else invalid
          "--nouncheckedindexedaccess" ->
            let enabled = opts { noUncheckedIndexedAccess = value /= "false", checkedIndexSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--useunknownincatchvariables" ->
            let enabled = opts { useUnknownInCatchVariables = value /= "false", unknownCatchSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--usedefineforclassfields" ->
            let enabled = opts { useDefineForClassFields = value /= "false", defineFieldsSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--allowunreachablecode" ->
            let enabled = opts { allowUnreachableCode = value /= "false", unreachableSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--nounusedlocals" ->
            let enabled = opts { noUnusedLocals = value /= "false", unusedLocalsSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--sourcemap" ->
            let enabled = opts { sourceMap = value /= "false", sourceMapSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--noemit" -> again (opts { noEmit = true })
          "--noemitonerror" -> again (opts { noEmitOnError = true })
          "--nocheck" -> again (opts { noCheck = true })
          "--strict" -> again opts
          "--rootdirs" | value == "null" -> consume (opts { clearRootDirs = true })
          "--rootdirs" -> opts { error = "TS6064: Option 'rootDirs' can only be specified in 'tsconfig.json' file or set to 'null' on command line." }
          "--paths" | value == "null" -> consume (opts { clearPaths = true })
          "--paths" -> opts { error = "TS6064: Option 'paths' can only be specified in 'tsconfig.json' file or set to 'null' on command line." }
          "--baseurl" | value == "null" -> consume (opts { clearBaseUrl = true })
          "--baseurl" -> opts { error = "TS5102: Option 'baseUrl' has been removed. Please remove it from your configuration." }
          "--types" -> consume (opts { typePackages = list, typesSpecified = true })
          "--typeroots" -> consume (opts { typeRoots = list, rootsSpecified = true })
          "--lib" -> consume (opts { libs = list, libsSpecified = true })
          "--rootdir" -> consume (opts { rootDir = value })
          "--outdir" -> consume (opts { outDir = value })
          "-p" -> consume (opts { project = value })
          "--project" -> consume (opts { project = value })
          "--pretty" -> if value == "false" then consume opts else invalid
          "--target" -> if A.elem (toLower value) ["esnext", "es2022", "es2023", "es2024"] then consume (opts { target = toLower value }) else invalid
          "--module" | validModule (toLower value) || value == "" -> consume (opts { moduleKind = toLower value })
          "--module" -> invalid
          "--moduledetection" | validDetection (toLower value) || value == "" || startsDash value ->
            consume (opts { moduleDetection = toLower value })
          "--moduledetection" -> opts { error = "TS6046: Argument for '--moduleDetection' option must be: 'auto', 'legacy', 'force'." }
          "--moduleresolution" | validResolution (toLower value) || value == "" -> consume (opts { moduleResolution = toLower value })
          "--moduleresolution" -> invalid
          "--skiplibcheck" ->
            let enabled = opts { skipLibCheck = value /= "false", skipLibSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          -- There is no transform to select until decorators are supported.
          "--experimentaldecorators" ->
            let enabled = opts { experimentalDecorators = value /= "false", decoratorsSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          _ | startsDash arg -> opts { error = "TS5023: Unknown compiler option '" <> arg <> "'." }
            | not (suffix ".ts" arg || suffix ".mts" arg || suffix ".cts" arg) ->
                opts { error = "Expected a .ts, .mts or .cts source file, got '" <> arg <> "'." }
            | otherwise -> again (opts { files = A.snoc opts.files arg })
  startsDash arg = String.take 1 arg == "-"
  suffix ext arg = String.takeRight (String.length ext) arg == ext

nodeMode :: String -> Boolean
nodeMode mode = mode == "node16" || mode == "nodenext"

validModule :: String -> Boolean
validModule mode = mode == "esnext" || nodeMode mode

validDetection :: String -> Boolean
validDetection mode = A.elem mode ["auto", "legacy", "force"]

validResolution :: String -> Boolean
validResolution mode = mode == "bundler" || nodeMode mode

-- Validate once, after merging inherited options and CLI overrides. Each
-- Node module kind accepts either Node resolver, or its implicit default.
moduleErrors :: Options -> Array String
moduleErrors opts =
  let display name = if name == "node16" then "Node16" else "NodeNext"
      kind = display opts.moduleKind
      resolution = display opts.moduleResolution
  in if nodeMode opts.moduleKind && opts.moduleResolution == "bundler" then
       [ "TS5095: Option 'bundler' can only be used when 'module' is set to 'preserve', 'commonjs', or 'es2015' or later."
       , "TS5109: Option 'moduleResolution' must be set to '" <> kind <> "' (or left unspecified) when option 'module' is set to '" <> kind <> "'."
       ]
     else if nodeMode opts.moduleResolution && not (nodeMode opts.moduleKind) then
       ["TS5110: Option 'module' must be set to '" <> resolution <> "' when option 'moduleResolution' is set to '" <> resolution <> "'."]
     else []
