module Typurs.Compiler (compile) where

import Prelude
import Data.Array as A
import Data.Foldable (any, elem, find, foldM)
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Typurs.Ambient as Ambient
import Typurs.Checker (Pass(..), Binding, checker)
import Typurs.Namespaces as Namespaces
import Typurs.Check.Types (Definition(..), Definitions)
import Typurs.Cycles as Cycles
import Typurs.Declarations (declarationsFor)
import Typurs.Directives (Reference, references, resolvePathReference, resolveTypes)
import Typurs.Emit (emit)
import Typurs.Exports as Exports
import Typurs.Modules (Surface, Edge, expose, link)
import Typurs.ModuleResolution (resolveFile, isDeclaration, isJavaScript, isExternal, fileMode, commonJsDeclaration, missingExtension)
import Typurs.Package (Mode(..))
import Typurs.Parser.Modules (resolutionMode)
import Typurs.Options (Options)
import Typurs.Parallel (Batch, Output, parallelism, traceWorkers, tryParallel)
import Typurs.Parser (parse)
import Typurs.Parser.Cursor (Cursor(..), Dependency, History, Namespace(..), Parsed, history, stream)
import Typurs.RegExp as RegExp
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Stmt)
import Typurs.System as IO
import Typurs.Lookup as Lookup

-- A package source can supply bindings even when it must never be emitted.
data ModuleInfo = Invalid | Script | Checked Surface
type Syntax = Parsed (Array Stmt)
type Graph = Map.Map String { output :: Output, info :: ModuleInfo, syntax :: Maybe Syntax }
type Outputs = Map.Map String Output

-- A negative budget allows the serial traversal to discover any number of
-- modules. Reserve a worker slot before recursion so deep chains are bounded.
type Cache = { lookup :: Lookup.Cache, graph :: Graph, remaining :: Int, registry :: Ambient.Registry, fragments :: Ambient.Fragments, ambient :: Map.Map String (Array Binding), shared :: Definitions, deferred :: Set.Set String, seed :: Graph, cycles :: Set.Set String, inference :: Cycles.Graph, problems :: Cycles.Problems }

start :: Lookup.Cache -> Int -> Cache
start lookup remaining = { lookup, graph: Map.empty, remaining, registry: Map.empty, fragments: Map.empty, ambient: Map.empty, shared: Map.empty, deferred: Set.empty, seed: Map.empty, cycles: Set.empty, inference: Map.empty, problems: Map.empty }
type Imports = { cache :: Cache, errors :: Array Diagnostic, bindings :: Array Binding, edges :: Array Edge }

empty :: Surface
empty = { public: [], definitions: [], origins: Map.empty }

render :: String -> S.Stream -> Diagnostic -> String
render file stream d =
  file <> "(" <> S.positionAt stream d.at <> "): error TS" <> show d.code <> ": " <> singleLine d.message
  where
  singleLine = replaceAll (Pattern "\r") (Replacement "\\r") <<< replaceAll (Pattern "\n") (Replacement "\\n")

-- Normalize token indices and exact offsets inside tokens before sorting.
atOffset :: S.Stream -> Diagnostic -> Diagnostic
atOffset stream d = d { at = if d.at < 0 then S.end stream (-1 - d.at) else S.start stream d.at }

ordered :: Array Diagnostic -> Array Diagnostic
ordered diagnostics
  | A.length diagnostics < 2 = diagnostics
  | otherwise = A.sortBy (\a b -> compare a.at b.at <> compare a.code b.code) diagnostics

-- Keep the canonical key alongside its original spelling until the
-- emitter has checked all destination collisions, including symlinks.
outputs :: Graph -> Batch
outputs graph = map (\(Tuple key r) -> { key, output: r.output }) (Map.toUnfoldable graph)

compile :: Options -> Effect Batch
compile opts = do
  let size = A.length opts.files
      serial = do
        let owner = if opts.configFile == "" then "./tsconfig.json" else opts.configFile
            library cache name = do
              path <- resolveTypes cache.lookup opts owner name
              case path of
                Just file -> load opts true [] cache file
                Nothing -> do
                  let message = "error TS2688: Cannot find type definition file for '" <> name <> "'."
                      output = { file: owner, errors: [message], js: "", mappings: "", dts: "", declarationError: "", canEmit: false }
                  pure (cache { graph = Map.insert ("@types:" <> name) { output, info: Invalid, syntax: Nothing } cache.graph })
        lookup <- Lookup.create
        initial <- foldM library (start lookup (-1)) opts.typePackages
        first <- foldM (load opts false []) initial opts.files
        -- Rebind a cyclic import after the target has published its
        -- exports. A chain of inferred exports may need additional passes
        -- before every edge sees the same type, regardless of root order.
        let roots = A.partition isDeclaration opts.files
            marked = (Set.toUnfoldable first.deferred :: Array String)
            omit g k = Map.delete k g
            retained = A.foldl omit first.graph marked
            problems = Cycles.diagnose first.inference
            changed before after key = case Map.lookup key before, Map.lookup key after of
              Just { info: Checked x }, Just { info: Checked y } -> not (Cycles.same x y)
              _, _ -> false
            retry count prior = do
              let again = prior { graph = retained, seed = prior.graph, deferred = Set.empty
                                , inference = Map.empty, problems = problems }
              prelude <- foldM library again opts.typePackages
              next <- foldM (load opts false []) prelude (roots.yes <> roots.no)
              let unstable key = not (Map.member key problems) && changed prior.graph next.graph key
              case find unstable first.cycles of
                Nothing -> pure next
                Just _ | count > 0 -> retry (count - 1) next
                Just key -> do
                  -- Do not certify a program based on a stale inferred type.
                  let fail entry =
                        let output = entry.output
                            msg = output.file <> "(1,1): error TS90002: Cyclic module inference did not converge."
                        in entry { output = output { errors = A.snoc output.errors msg } }
                  pure (next { graph = Map.update (Just <<< fail) key next.graph })
        final <- if Set.isEmpty first.deferred then pure first else retry 7 first
        pure (outputs final.graph)
  jobs <- if size < 4 || not (A.null opts.typePackages) then pure 1 else parallelism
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
        Just result -> traceWorkers (A.length results) $> map (\(Tuple key output) -> { key, output }) (Map.toUnfoldable result)
        Nothing -> retry

-- A top-level function keeps the mapper free of captured references.
checkBatch :: Options -> Effect Batch
checkBatch opts = do
  let remaining = 2 * A.length opts.files + 1
  lookup <- Lookup.create
  cache <- foldM (load opts false []) (start lookup remaining) opts.files
  if cache.remaining == 0 || not (Map.isEmpty cache.registry) || not (Map.isEmpty cache.ambient) || not (Set.isEmpty cache.deferred) || Map.any (\r -> not (A.null r.output.errors)) cache.graph
    then pure []
    else pure (outputs cache.graph)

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

-- Node files remain modules even when type erasure removes every import
-- and export. The generated marker follows the original source map spans.
moduleText :: String -> String
moduleText text =
  let s = S.scanProgram text
      marker i
        | i >= S.count s = text <> "\nexport {};\n"
        | S.lexeme s i == "export" || S.lexeme s i == "import" = text
        | otherwise = marker (i + 1)
  in marker 0

data Input = Unreadable String | Source Syntax

-- A retry rebinds names and rechecks the body against the completed global
-- environment. The tokens, syntax and edit list are immutable and can be
-- reused when both parser flags match, even for an alias of the same file.
readInput :: Graph -> String -> String -> Boolean -> Boolean -> Effect Input
readInput seed key file declaration emitFile = case Map.lookup key seed of
  Just { syntax: Just tree@{ rest: Cursor _ _ _ keep h } }
    | h.declarationFile == declaration && keep == emitFile -> pure (Source tree)
  _ -> do
    source <- IO.readText file
    if source.error == "" then pure (Source (parse emitFile declaration (S.scanProgram source.text)))
    else pure (Unreadable source.error)

-- DFS with canonical path identity. The active path is separate from the
-- cache so a cycle cannot be mistaken for an already checked module.
load :: Options -> Boolean -> Array String -> Cache -> String -> Effect Cache
load opts external stack cache file = do
  key <- Lookup.canonical cache.lookup file
  if cache.remaining == 0 || Map.member key cache.graph then pure cache
  else do
    let declarationFile = isDeclaration file
        emitFile = not opts.noEmit && not declarationFile && not external
        reserved = cache { remaining = max (-1) (cache.remaining - 1) }
        invalid message =
          let output = { file, errors: [message], js: "", mappings: "", dts: "", declarationError: "", canEmit: false }
          in reserved { graph = Map.insert key { output, info: Invalid, syntax: Nothing } cache.graph }
    input <- readInput cache.seed key file declarationFile emitFile
    case input of
      Unreadable err -> pure (invalid ("error TS6053: File '" <> file <> "' not found. " <> err))
      Source p -> do
        let s = stream p.rest
            problem = (history p.rest).problem
            diagnostic = if S.issueCode s /= 0
                         then { at: S.issueAt s, code: S.issueCode s, message: S.issue s }
                         else if problem.code /= 0 && S.lexeme s problem.at == "@" then
                           { at: problem.at, code: 90001, message: "Typurs does not support decorators yet." }
                         else problem
        if diagnostic.code /= 0 then pure (invalid (render file s (atOffset s diagnostic)))
        else do
          mode <- fileMode cache.lookup opts.moduleKind key
          let spaces = Ambient.blocks (history p.rest).namespaces
              allDeps = List.reverse (history p.rest).imports
              deps = if List.null spaces.external then allDeps else List.filter (\d -> not (any (flip Ambient.inside d) spaces.external)) allDeps
              names = A.fromFoldable (history p.rest).exports
              privateModule = A.null names && List.null (history p.rest).clauses
          refs <- foldM (reference opts external (A.cons key stack) file key) { cache: reserved, errors: [] } (references s)
          imported <- foldM (dependency opts external (A.cons key stack) file s mode) { cache: refs.cache, errors: [], bindings: [], edges: [] } deps
          let script = declarationFile && privateModule && List.null deps && CU.takeRight 5 key == ".d.ts"
          imports <- foldM (publishAmbient opts external script (A.cons key stack) file key s mode p.rest allDeps) imported spaces.external
          -- Declaration files are always parsed. Under skipLibCheck bind
          -- their exports without validating every type in the library.
          let skipLib = declarationFile && opts.skipLibCheck
              moduleFile = (not declarationFile && mode /= Bundler) || CU.takeRight 4 file == ".mts"
              unsupportedEmit = emitFile && not opts.emitDeclarationOnly && (mode == NodeRequire || CU.takeRight 4 file == ".cts")
              problems = case Map.lookup key cache.problems of
                Just ds -> ds
                Nothing -> []
              keep d = d.code /= 2305 || not (A.any (\p1 -> p1.at == d.at && p1.code == 2303) problems)
              linked = if A.null problems then imports.errors else A.filter keep imports.errors
              canEmit = A.null linked || skipLib
              wantTypes = opts.declaration && emitFile && canEmit
              skipCheck = opts.noCheck && not (opts.declaration && not opts.noEmit)
              pass = if skipLib then Declarations else Check
              queries = (history p.rest).queries
              known = imports.cache.ambient
              earlier = if Map.isEmpty known then [] else A.concat (A.fromFoldable (Map.values (Map.delete key known)))
              extra = Namespaces.augmentations pass key imports.cache.shared queries opts.noUncheckedIndexedAccess
                earlier imports.bindings p.node spaces.local
              visible = earlier <> extra.names <> imports.bindings
              check
                -- A broken import prevents emit, but declarations independent
                -- of that import must still be visible to downstream modules.
                | skipCheck || (not canEmit && privateModule) = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty }
                | A.null p.node && List.null spaces.local = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty }
                | skipLib && privateModule && not script = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty }
                | not script && not wantTypes && privateModule && Map.isEmpty known && A.null visible && List.null spaces.local = { diagnostics: checker (history p.rest).queries opts.noUncheckedIndexedAccess p.node, bindings: [], members: Map.empty, snapshots: Map.empty }
                | otherwise = Namespaces.check pass imports.cache.shared queries opts.noUncheckedIndexedAccess visible p.node extra.local
              globals = if script then check.bindings <> extra.names else extra.names
              changed = not (A.null globals) && not (Map.member key known)
              -- Retain the type environment once. Rebinding every global type
              -- for each namespace would repeatedly rebuild the same map.
              split = A.partition _.typeOnly globals
              ambient = if A.null globals then known else Map.insert key split.no known
              resolved = Exports.resolve (canEmit && (not opts.noCheck || wantTypes)) imports.bindings check.bindings p.rest
              published = if privateModule || skipCheck then { surface: empty, errors: [] }
                          else expose (history p.rest).queries key names resolved.aliases imports.bindings check.bindings imports.edges check.members
              types = if wantTypes then declarationsFor moduleFile check.snapshots s resolved.cursor p.node check.bindings
                      else { text: "", error: "" }
              -- Recoverable grammar checks follow skipLibCheck. A hard
              -- syntax error already stopped the parse above.
              syntax = if opts.noCheck || skipLib then [] else A.fromFoldable (List.reverse (history p.rest).issues)
              assignments = assignmentErrors mode (history resolved.cursor) check.bindings
              diagnostics = if opts.noCheck || skipLib then [] else
                (if canEmit then check.diagnostics else []) <> resolved.errors <> published.errors <> assignments
              importErrors = if skipLib then A.filter (\d -> d.code >= 90000) imports.errors else linked <> problems
              regex = if opts.noCheck then [] else RegExp.validate s
              errors = map (render file s) (ordered (map (atOffset s) (importErrors <> syntax <> diagnostics) <> refs.errors <> regex))
                    <> (if unsupportedEmit then [file <> "(1,1): error TS90001: Typurs does not support CommonJS JavaScript emit yet. Use --noEmit or an ECMAScript module."] else [])
                    <> (if types.error == "" then [] else [file <> "(1,1): error TS90004: " <> types.error])
              js = if not emitFile || opts.emitDeclarationOnly || not canEmit || unsupportedEmit
                   then { text: "", mappings: "" }
                   else
                     let emitted = emit (mode == NodeImport) opts.sourceMap p.node resolved.cursor
                     in if mode == NodeImport || not (List.null (history p.rest).clauses) then emitted { text = moduleText emitted.text } else emitted
              info
                | not canEmit && privateModule = Invalid
                | not moduleFile && privateModule && List.null deps && CU.takeRight 3 file == ".ts" = Script
                | otherwise = Checked published.surface
              output = { file, errors, js: js.text, mappings: js.mappings, dts: types.text, declarationError: types.error
                       , canEmit: canEmit && not external && not unsupportedEmit }
              -- Private type names are qualified by the declaring module. A
              -- worker can share this persistent map across all descendants
              -- without making any new source-level identifier visible.
              retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
              base = A.foldl retain imports.cache.shared published.surface.definitions
              mergeable = if script then Set.union extra.merge (Namespaces.interfaces p.node spaces.local) else extra.merge
              installed = Ambient.install key mergeable base imports.cache.fragments split.yes
              -- A later root can add global declarations used by an earlier
              -- one. Recheck earlier files after all augmentations are known.
              prior = if changed then Set.union imports.cache.deferred (Map.keys imports.cache.graph) else imports.cache.deferred
              deferred = if changed && not (List.null spaces.external) then Set.insert key prior else prior
              -- Workers never retry locally. Release unrelated source trees
              -- after checking, including large single-file compilations.
              cyclic = Set.member key imports.cache.cycles
              inference = if cyclic && Map.isEmpty cache.seed then
                            Cycles.gather key p.node names resolved.aliases imports.edges imports.cache.inference
                          else imports.cache.inference
              saved = if cache.remaining < 0 && (Map.isEmpty cache.seed || cyclic) &&
                         (declarationFile || Set.member key deferred)
                      then Just p else Nothing
          pure (imports.cache { inference = inference, shared = installed.defs, fragments = installed.parts, ambient = ambient, deferred = deferred, graph = Map.insert key { output, info, syntax: saved } imports.cache.graph })

publishAmbient :: Options -> Boolean -> Boolean -> Array String -> String -> String -> S.Stream -> Mode -> Cursor ->
  List.List Dependency -> Imports -> Namespace -> Effect Imports
publishAmbient opts external script stack file key s mode cursor allDeps state item@(Namespace n) = do
  let name = CU.drop 8 n.name
      prior (Namespace other) = other.name == n.name && other.at < n.at
      repeated = any prior (history cursor).namespaces
      relative = A.any (\prefix -> CU.take (CU.length prefix) name == prefix) ["./", "../", ".\\", "..\\", "/"]
      invalid code message =
        if repeated || opts.noCheck || (opts.skipLibCheck && isDeclaration file) then pure state else
          pure (state { errors = A.snoc state.errors { at: n.at, code, message } })
  -- In an external module this is an augmentation, which cannot create
  -- a new top-level module. In a script the name must be non-relative.
  target <- if script || Map.member name state.cache.registry then pure (Just name)
            else resolveFile state.cache.lookup opts mode file name
  case target of
    Nothing -> invalid 2664 ("Invalid module name in augmentation, module '" <> name <> "' cannot be found.")
    _ | script && relative -> invalid 2436 "Ambient module declaration cannot specify relative module name."
    _ -> publish
  where
  publish = do
    let deps = List.filter (Ambient.inside item) allDeps
        skip = opts.skipLibCheck && isDeclaration file
        pass = if skip then Declarations else Check
    imported <- foldM (dependency opts external stack file s mode)
      { cache: state.cache, errors: [], bindings: [], edges: [] } deps
    let cache = imported.cache
        outer = A.concat (A.fromFoldable (Map.values cache.ambient)) <> state.bindings
        result = Ambient.bind pass (not skip && not opts.noCheck) opts.noUncheckedIndexedAccess key
          cache.shared cursor item outer imported.bindings imported.edges
        registry = Ambient.register result.name result.id result.surface cache.registry
        retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
        split = A.partition _.typeOnly result.globals
        base = A.foldl retain cache.shared result.surface.definitions
        installed = Ambient.install result.id result.merge base cache.fragments split.yes
        ambient = if A.null result.globals then cache.ambient else Map.insert result.id split.no cache.ambient
        deferred = if Map.member result.name cache.registry || not (Map.isEmpty cache.seed) then cache.deferred
                   else Set.union cache.deferred (Map.keys cache.graph)
        updated = cache { shared = installed.defs, fragments = installed.parts, registry = registry, ambient = ambient, deferred = deferred }
    pure (state { cache = updated, errors = state.errors <> imported.errors <> result.errors })

type Referenced = { cache :: Cache, errors :: Array Diagnostic }

-- Reference directives participate in the file graph without introducing
-- imports or causing a script to become an external module.
reference :: Options -> Boolean -> Array String -> String -> String -> Referenced -> Reference -> Effect Referenced
reference opts external stack parent owner state ref = do
  let types = ref.kind == "types"
      report code message =
        pure (state { errors = A.snoc state.errors { at: ref.at, code, message } })
  case ref.kind of
    "invalid" -> report 1084 "Invalid 'reference' directive syntax."
    "lib" -> pure state
    _ -> do
      path <- if types then resolveTypes state.cache.lookup opts parent ref.name else resolvePathReference parent ref.name
      case path of
        Nothing | types -> report 2688 ("Cannot find type definition file for '" <> ref.name <> "'.")
        Nothing -> report 6053 ("File '" <> ref.name <> "' not found.")
        Just file -> do
          key <- Lookup.canonical state.cache.lookup file
          if key == owner then report 1006 "A file cannot have a reference to itself."
          else if A.elem key stack then pure state
          else if A.length stack >= 128 then report 90002 "Module nesting limit exceeded."
          else do
            cache <- load opts (external || types) stack state.cache file
            pure (state { cache = cache })

assignmentErrors :: Mode -> History -> Array Binding -> Array Diagnostic
assignmentErrors mode h bindings =
  let global at = { at, code: 1314, message: "Global module exports may only appear in module files." }
      script = List.null h.imports && List.null h.exports && List.null h.clauses
      globals = if script then map global (A.fromFoldable h.globals) else []
      imports = if h.declarationFile || mode /= Bundler then [] else
        A.mapMaybe (\d -> if A.any (\s -> s.source == "=" && not s.typeOnly) d.names then
          Just { at: d.first, code: 1202, message: "Import assignment cannot be used when targeting ECMAScript modules." }
          else Nothing) (A.fromFoldable h.imports)
      exports = case find (\c -> c.from == -3) h.clauses of
        Nothing -> []
        Just clause ->
          let visible b = not b.typeOnly && elem b.name h.exports
              conflict c = c.from /= -3 && A.any (not <<< _.typeOnly) c.names
              mixed = A.any visible bindings || any conflict h.clauses
              problem code message = { at: clause.first, code, message }
          in (if mixed then [problem 2309 "An export assignment cannot be used in a module with other exported elements."] else [])
          <> (if h.declarationFile || mode == NodeRequire then [] else
               [problem 1203 "Export assignment cannot be used when targeting ECMAScript modules."])
  in globals <> imports <> exports

dependency :: Options -> Boolean -> Array String -> String -> S.Stream -> Mode -> Imports -> Dependency -> Effect Imports
dependency opts external stack parent s format state dep = do
  let inlineType = dep.forward && S.lexeme s dep.first == "import"
      attribute = if not inlineType && S.lexeme s (dep.at - 1) == "(" then "require" else resolutionMode s dep.at
      typeOnly = inlineType || S.lexeme s (dep.first + 1) == "type" && not (A.elem (S.lexeme s (dep.first + 2)) ["from", ","])
      mode = case attribute of
        "require" -> NodeRequire
        "import" -> NodeImport
        _ -> format
  path <- resolveFile state.cache.lookup opts mode parent dep.path
  let checking = not opts.noCheck || (opts.declaration && not opts.noEmit)
      report cache code message =
        pure (state { cache = cache, errors = A.snoc state.errors { at: dep.at, code, message } })
  extension <- if checking && mode == NodeImport && path == Nothing then missingExtension parent dep.path else pure Nothing
  let fromAmbient surface =
        let refs = link (mode /= Bundler) dep surface
            star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            edge = { key: "@module#" <> dep.path, dep, surface, star }
        in state { bindings = state.bindings <> refs.bindings, errors = state.errors <> refs.errors
                 , edges = A.snoc state.edges edge }
  loaded <- case path of
    Nothing | not checking -> pure state
    _ | checking, Nothing <- path, Just surface <- Ambient.lookup dep.path state.cache.registry -> pure (fromAmbient surface)
    Just file | checking, isJavaScript file, Just surface <- Ambient.lookup dep.path state.cache.registry -> pure (fromAmbient surface)
    Nothing | Just d <- extension -> report state.cache d.code d.message
    Nothing | dep.bare -> report state.cache 2882 ("Cannot find module or type declarations for side-effect import of '" <> dep.path <> "'.")
    Nothing -> report state.cache 2307 ("Cannot find module '" <> dep.path <> "' or its corresponding type declarations.")
    Just file -> do
      key <- Lookup.canonical state.cache.lookup file
      if isJavaScript file then
        if not checking || dep.bare then pure state
        else report state.cache 7016 ("Could not find a declaration file for module '" <> dep.path <> "'. '" <> key <> "' implicitly has an 'any' type.")
      else if A.length stack >= 128 then report state.cache 90002 "Module nesting limit exceeded."
      else do
        let cycle = A.elem key stack
            waiting = cycle && checking && not dep.bare && Map.isEmpty state.cache.seed
            mark cache = cache { deferred = Set.union cache.deferred (Set.fromFoldable stack) }
        loaded <- if cycle then pure state.cache
                  else load opts (external || isExternal dep.path file) stack state.cache file
        let chain = A.cons key (A.takeWhile (_ /= key) stack)
            pending = if waiting || Set.member key loaded.deferred then mark loaded else loaded
            cache = if waiting && not (A.all isDeclaration chain) then
                      pending { cycles = Set.union pending.cycles (Set.fromFoldable chain) }
                    else pending
            available = if cycle then cache.seed else cache.graph
        case Map.lookup key available of
          _ | waiting -> pure (state { cache = cache, edges = A.snoc state.edges { key, dep, surface: empty, star: false } })
          _ | cycle && dep.bare -> pure (state { cache = cache })
          Just { info: Script } | checking && not dep.bare -> report cache 2306 ("File '" <> key <> "' is not a module.")
          Just { info: Checked surface } | checking -> do
            commonJs <- if A.any (\n -> n.source == "default") dep.names then commonJsDeclaration cache.lookup mode key else pure false
            let refs = link commonJs dep surface
                star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            pure { cache, errors: state.errors <> refs.errors, bindings: state.bindings <> refs.bindings
                 , edges: A.snoc state.edges { key, dep, surface, star } }
          _ -> pure (state { cache = cache })
  let add at code message = loaded { errors = A.snoc loaded.errors { at, code, message } }
      ts = if CU.takeRight 3 dep.path == ".ts" then ".ts" else CU.takeRight 4 dep.path
  result <- case path of
    _ | not checking -> pure loaded
    _ | attribute /= "" && not typeOnly && S.lexeme s (dep.at - 1) /= "(" ->
      if opts.moduleKind == "node16" then pure (add (dep.at + 1) 2823 "Import attributes are only supported when the '--module' option is set to 'esnext', 'node18', 'node20', 'nodenext', or 'preserve'.")
      else pure (add (dep.at + 1) 1454 "`resolution-mode` can only be set for type-only imports.")
    Just _ | not typeOnly && isDeclaration dep.path ->
      pure (add dep.at 2846 "A declaration file cannot be imported without 'import type'.")
    Just _ | not typeOnly && A.elem ts [".ts", ".mts", ".cts"] ->
      pure (add dep.at 5097 ("An import path can only end with a '" <> ts <> "' extension when 'allowImportingTsExtensions' is enabled."))
    Just file | opts.moduleKind == "node16" && format == NodeRequire && attribute == "" -> do
      target <- Lookup.canonical state.cache.lookup file >>= fileMode state.cache.lookup opts.moduleKind
      if target /= NodeImport then pure loaded
      else if typeOnly && not dep.forward then
        pure (add dep.at 1541 "Type-only import of an ECMAScript module from a CommonJS module must have a 'resolution-mode' attribute.")
      else pure (add dep.at 1479 "The current file is a CommonJS module whose imports will produce 'require' calls. The referenced file is an ECMAScript module and cannot be imported with 'require'.")
    _ -> pure loaded
  if checking && CU.take 7 dep.path == "@types/" then
    let message = "Cannot import type declaration files. Consider importing '" <> CU.drop 7 dep.path <>
                  "' instead of '" <> dep.path <> "'."
    in pure (result { errors = A.snoc result.errors { at: dep.at, code: 6137, message } })
  else pure result
