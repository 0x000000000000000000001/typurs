module Typurs.Options (Options, options, help, version) where

import Prelude
import Data.Array as A
import Data.Maybe (fromMaybe)
import Data.String (joinWith, toLower)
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
  , "  --module esnext    Preserve ECMAScript modules"
  , "  --version, -v      Show the version"
  ]

type Options =
  { files :: Array String, outDir :: String, rootDir :: String, project :: String
  , noEmit :: Boolean, noEmitOnError :: Boolean, noCheck :: Boolean, noUncheckedIndexedAccess :: Boolean
  , declaration :: Boolean, emitDeclarationOnly :: Boolean
  , sourceMap :: Boolean, sourceMapSpecified :: Boolean, checkedIndexSpecified :: Boolean
  , action :: String, error :: String, ignoreConfig :: Boolean
  }

options :: Array String -> Options
options args = loop 0
  { files: [], outDir: "", rootDir: "", project: ""
  , noEmit: false, noEmitOnError: false, noCheck: false, noUncheckedIndexedAccess: false, declaration: false, emitDeclarationOnly: false
  , sourceMap: false, sourceMapSpecified: false, checkedIndexSpecified: false, action: "", error: "", ignoreConfig: false }
  where
  loop i opts
    | i >= A.length args =
        if opts.project /= "" && not (A.null opts.files)
        then opts { error = "TS5042: Option 'project' cannot be mixed with source files on a command line." }
        else opts
    | otherwise =
        let arg = fromMaybe "" (A.index args i)
            value = fromMaybe "" (A.index args (i + 1))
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
          "--nouncheckedindexedaccess" ->
            let enabled = opts { noUncheckedIndexedAccess = value /= "false", checkedIndexSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--sourcemap" ->
            let enabled = opts { sourceMap = value /= "false", sourceMapSpecified = true }
            in if value == "true" || value == "false" then consume enabled else again enabled
          "--noemit" -> again (opts { noEmit = true })
          "--noemitonerror" -> again (opts { noEmitOnError = true })
          "--nocheck" -> again (opts { noCheck = true })
          "--strict" -> again opts
          "--rootdir" -> consume (opts { rootDir = value })
          "--outdir" -> consume (opts { outDir = value })
          "-p" -> consume (opts { project = value })
          "--project" -> consume (opts { project = value })
          "--pretty" -> if value == "false" then consume opts else invalid
          "--target" -> if A.elem (toLower value) ["esnext", "es2022", "es2023", "es2024"] then consume opts else invalid
          "--module" -> if toLower value == "esnext" then consume opts else invalid
          "--skiplibcheck" -> again opts
          _ | startsDash arg -> opts { error = "TS5023: Unknown compiler option '" <> arg <> "'." }
            | not (suffix ".ts" arg || suffix ".mts" arg) ->
                opts { error = "Expected a .ts or .mts source file, got '" <> arg <> "'." }
            | otherwise -> again (opts { files = A.snoc opts.files arg })
  startsDash arg = String.take 1 arg == "-"
  suffix ext arg = String.takeRight (String.length ext) arg == ext
