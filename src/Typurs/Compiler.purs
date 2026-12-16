module Typurs.Compiler (compile) where

import Prelude
import Data.Array as A
import Data.Foldable (foldM)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Typurs.Checker (Binding, checker, checkModule)
import Typurs.Declarations (declarationsFor)
import Typurs.Emit (emit)
import Typurs.Exports as Exports
import Typurs.Modules (Surface, expose, link)
import Typurs.ModuleResolution (resolveFile, isDeclaration, isJavaScript, isPackage, commonJsDeclaration)
import Typurs.Options (Options)
import Typurs.Parallel (Batch, Output, parallelism, traceWorkers, tryParallel)
import Typurs.Parser (parse)
import Typurs.Parser.Cursor (Dependency, history)
import Typurs.RegExp as RegExp
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic)
import Typurs.System as IO

-- A package source can supply bindings even when it must never be emitted.
data ModuleInfo = Invalid | Script | Checked Surface
type Graph = Map.Map String { output :: Output, info :: ModuleInfo }
type Outputs = Map.Map String Output

-- A negative budget allows the serial traversal to discover any number of
-- modules. Reserve a worker slot before recursion so deep chains are bounded.
type Cache = { graph :: Graph, remaining :: Int }
type Imports = { cache :: Cache, errors :: Array Diagnostic, bindings :: Array Binding }

empty :: Surface
empty = { public: [], definitions: [] }

render :: String -> S.Stream -> Diagnostic -> String
render file stream d =
  file <> "(" <> S.positionAt stream d.at <> "): error TS" <> show d.code <> ": " <> singleLine d.message
  where
  singleLine = replaceAll (Pattern "\r") (Replacement "\\r") <<< replaceAll (Pattern "\n") (Replacement "\\n")

-- Normalize token indices and exact offsets inside tokens before sorting.
atOffset :: S.Stream -> Diagnostic -> Diagnostic
atOffset stream d = d { at = S.start stream d.at }

ordered :: Array Diagnostic -> Array Diagnostic
ordered diagnostics
  | A.length diagnostics < 2 = diagnostics
  | otherwise = A.sortBy (\a b -> compare a.at b.at <> compare a.code b.code) diagnostics

compile :: Options -> Effect (Array Output)
compile opts = do
  let size = A.length opts.files
      serial = do
        cache <- foldM (load opts false []) { graph: Map.empty, remaining: -1 } opts.files
        pure (map _.output (A.fromFoldable (Map.values cache.graph)))
  jobs <- if size < 4 then pure 1 else parallelism
  if jobs == 1 then serial else do
    -- Each worker checks a contiguous group of roots with a private cache.
    -- A shared dependency may be read once per worker. Bound speculative
    -- work and use one DFS for tightly connected graphs or diagnostics.
    let width = (size + jobs - 1) / jobs
        group i = opts { files = A.slice (i * width) ((i + 1) * width) opts.files }
        batches = map group (A.range 0 ((size - 1) / width))
        retry = traceWorkers 0 *> serial
        entries = Map.fromFoldable <<< map (\r -> Tuple r.key r.output)
    results <- tryParallel checkBatch batches
    if A.length results /= A.length batches || A.any A.null results then retry
    else do
      merged <- foldM merge (Just Map.empty) (map entries results)
      case merged of
        Just result -> traceWorkers (A.length results) $> A.fromFoldable (Map.values result)
        Nothing -> retry

-- A top-level function keeps the mapper free of captured references.
checkBatch :: Options -> Effect Batch
checkBatch opts = do
  let remaining = 2 * A.length opts.files + 1
  cache <- foldM (load opts false []) { graph: Map.empty, remaining } opts.files
  if cache.remaining == 0 || Map.any (\r -> not (A.null r.output.errors)) cache.graph
    then pure []
    else pure (map (\(Tuple key r) -> { key, output: r.output }) (Map.toUnfoldable cache.graph))

-- Preserve the first root's spelling and traversal order. Symlinks can
-- resolve to the same module through different directories, changing the
-- meaning of relative imports. Let the serial traversal decide those cases.
merge :: Maybe Outputs -> Outputs -> Effect (Maybe Outputs)
merge Nothing _ = pure Nothing
merge (Just left) right = do
  let common = Map.intersectionWith (\a b -> { a: a.file, b: b.file }) left right
      same ok pair
        | not ok || pair.a == pair.b = pure ok
        | otherwise = do
            a <- IO.canonical (IO.relativeTo pair.a ".")
            b <- IO.canonical (IO.relativeTo pair.b ".")
            pure (a == b)
  safe <- foldM same true (Map.values common)
  pure (if safe then Just (Map.union left right) else Nothing)

-- DFS with canonical path identity. The active path is separate from the
-- cache so a cycle cannot be mistaken for an already checked module.
load :: Options -> Boolean -> Array String -> Cache -> String -> Effect Cache
load opts external stack cache file = do
  key <- IO.canonical file
  if cache.remaining == 0 || Map.member key cache.graph then pure cache
  else do
    source <- IO.readText file
    let reserved = cache { remaining = max (-1) (cache.remaining - 1) }
        invalid message =
          let output = { file, errors: [message], js: "", mappings: "", dts: "", declarationError: "", canEmit: false }
          in reserved { graph = Map.insert key { output, info: Invalid } cache.graph }
    if source.error /= "" then
      pure (invalid ("error TS6053: File '" <> file <> "' not found. " <> source.error))
    else do
      let s = S.scanProgram source.text
          declarationFile = isDeclaration file
          emitFile = not opts.noEmit && not declarationFile && not external
          p = parse emitFile declarationFile s
          diagnostic = if S.issueCode s /= 0
                       then { at: S.issueAt s, code: S.issueCode s, message: S.issue s }
                       else (history p.rest).problem
      if diagnostic.code /= 0 then pure (invalid (render file s (atOffset s diagnostic)))
      else do
        let deps = List.reverse (history p.rest).imports
            names = A.fromFoldable (history p.rest).exports
            privateModule = A.null names && List.null (history p.rest).clauses
        imports <- foldM (dependency opts external (A.cons key stack) file) { cache: reserved, errors: [], bindings: [] } deps
        let canEmit = A.null imports.errors
            wantTypes = opts.declaration && emitFile && canEmit
            skipCheck = opts.noCheck && not (opts.declaration && not opts.noEmit)
            check
              | skipCheck || not canEmit = { diagnostics: [], bindings: [] }
              | not wantTypes && privateModule && A.null imports.bindings = { diagnostics: checker opts.noUncheckedIndexedAccess p.node, bindings: [] }
              | otherwise = checkModule opts.noUncheckedIndexedAccess imports.bindings p.node
            resolved = Exports.resolve (canEmit && (not opts.noCheck || wantTypes)) imports.bindings check.bindings p.rest
            surface = if privateModule || skipCheck then empty
                      else expose key names resolved.aliases imports.bindings check.bindings
            types = if wantTypes then declarationsFor (CU.takeRight 4 file == ".mts") s resolved.cursor p.node check.bindings
                    else { text: "", error: "" }
            diagnostics = if opts.noCheck then [] else A.fromFoldable (List.reverse (history p.rest).issues) <> check.diagnostics <> resolved.errors
            regex = if opts.noCheck then [] else RegExp.validate s
            errors = map (render file s) (ordered (map (atOffset s) (imports.errors <> diagnostics) <> regex))
                  <> (if types.error == "" then [] else [file <> "(1,1): error TS90004: " <> types.error])
            js = if not emitFile || opts.emitDeclarationOnly || not canEmit
                 then { text: "", mappings: "" }
                 else emit opts.sourceMap p.node resolved.cursor
            info
              | not canEmit = Invalid
              | privateModule && List.null deps && CU.takeRight 3 file == ".ts" = Script
              | otherwise = Checked surface
            output = { file, errors, js: js.text, mappings: js.mappings, dts: types.text, declarationError: types.error
                     , canEmit: canEmit && not external }
        pure (imports.cache { graph = Map.insert key { output, info } imports.cache.graph })

dependency :: Options -> Boolean -> Array String -> String -> Imports -> Dependency -> Effect Imports
dependency opts external stack parent state dep = do
  path <- resolveFile parent dep.path
  let checking = not opts.noCheck || (opts.declaration && not opts.noEmit)
      report cache code message =
        pure (state { cache = cache, errors = A.snoc state.errors { at: dep.at, code, message } })
  result <- case path of
    Nothing | not checking -> pure state
    Nothing | dep.bare -> report state.cache 2882 ("Cannot find module or type declarations for side-effect import of '" <> dep.path <> "'.")
    Nothing -> report state.cache 2307 ("Cannot find module '" <> dep.path <> "' or its corresponding type declarations.")
    Just file -> do
      key <- IO.canonical file
      if isJavaScript file then
        if not checking || dep.bare then pure state
        else report state.cache 7016 ("Could not find a declaration file for module '" <> dep.path <> "'. '" <> key <> "' implicitly has an 'any' type.")
      else if A.elem key stack then report state.cache 90003 ("Cyclic module dependency through '" <> dep.path <> "' is not supported yet.")
      else if A.length stack >= 128 then report state.cache 90002 "Module nesting limit exceeded."
      else do
        cache <- load opts (external || isPackage dep.path) stack state.cache file
        case Map.lookup key cache.graph of
          Just { info: Script } | checking && not dep.bare -> report cache 2306 ("File '" <> key <> "' is not a module.")
          Just { info: Checked surface } | checking -> do
            commonJs <- if A.any (\n -> n.source == "default") dep.names then commonJsDeclaration key else pure false
            let refs = link commonJs dep surface
            pure { cache, errors: state.errors <> refs.errors, bindings: state.bindings <> refs.bindings }
          _ -> pure (state { cache = cache })
  if checking && CU.take 7 dep.path == "@types/" then
    let message = "Cannot import type declaration files. Consider importing '" <> CU.drop 7 dep.path <>
                  "' instead of '" <> dep.path <> "'."
    in pure (result { errors = A.snoc result.errors { at: dep.at, code: 6137, message } })
  else pure result
