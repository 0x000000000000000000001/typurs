module Typurs.Compiler (compile) where

import Prelude
import Data.Array as A
import Data.Foldable (any, find, foldM, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), contains, replaceAll, split)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Typurs.ExportNames as Exposed
import Typurs.AliasEmit as AliasEmit
import Typurs.ConstEnumEmit as ConstEnumEmit
import Typurs.Ambient as Ambient
import Typurs.Script as Script
import Typurs.Umd as Umd
import Typurs.Checker (Pass(..), Binding, checker)
import Typurs.Namespaces as Namespaces
import Typurs.Check.Types (Definition(..), Definitions, enumName, hiddenDeclaration, resolve, sameType)
import Typurs.Cycles as Cycles
import Typurs.CommentDirectives as Comments
import Typurs.Declarations (declarationsFor)
import Typurs.Directives (Reference, references, resolvePathReference, resolveTypes)
import Typurs.Emit (emit)
import Typurs.Exports as Exports
import Typurs.ImportConflicts as ImportConflicts
import Typurs.Modules (Surface, Edge, emptySurface, expose, link, unresolved, withLocals)
import Typurs.ModuleResolution (resolveImport, javascriptName, isDeclaration, isJavaScript, isExternal, fileMode, commonJsDeclaration, missingExtension)
import Typurs.Package (Mode(..))
import Typurs.Parser.Modules (attributes, hasAttributes, resolutionMode, typePhase)
import Typurs.Options (Options)
import Typurs.Parallel (Batch, Output, Task, parallelism, traceWorkers, tryParallel, clearResolutions)
import Typurs.Parser (parse, parseWithEnums)
import Typurs.Parser.Cursor (Cursor(..), Dependency, History, Namespace(..), Parsed, history, staticDependency, stream)
import Typurs.RegExp as RegExp
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Expr(..), Stmt(..), Type(..))
import Typurs.System as IO
import Typurs.Lookup as Lookup

-- A package source can supply bindings even when it must never be emitted.
data ModuleInfo = Invalid | SyntaxFailure | Script | Delayed | Checked Surface
type Syntax = Parsed (Array Stmt)
type Graph = Map.Map String { output :: Output, info :: ModuleInfo, syntax :: Maybe Syntax }
type Outputs = Map.Map String Output

-- Top-level script constructors share one value namespace. Keep file keys
-- with the declaration offsets since offsets alone are only unique locally.
scriptCycles :: Graph -> Cycles.Problems
scriptCycles graph =
  let collect key existing entry = case entry.info, entry.syntax of
        Script, Just tree ->
          let add acc = case _ of
                Class cls ->
                  let edge = case cls.parent of
                        TNamed _ target _ -> Just { key, at: cls.at, target }
                        _ -> Nothing
                  in Map.insertWith (\_ _ -> Nothing) cls.name edge acc
                _ -> acc
          in A.foldl add existing tree.node
        _, _ -> existing
      edges = Map.mapMaybe identity (foldlWithIndex collect Map.empty graph)
      report issues name = case Map.lookup name edges of
        Just step ->
          let msg = "'" <> name <> "' is referenced directly or indirectly in its own base expression."
          in Map.insertWith (<>) step.key [{ at: step.at, site: -1, code: 2506, message: msg }] issues
        _ -> issues
      follow path active acc name = case Map.lookup name edges of
        Just step
          | Set.member name acc.seen -> acc
          | Set.member name active ->
              let cycle = List.Cons name (List.takeWhile (_ /= name) path)
                  foreignFile n = case Map.lookup n edges of
                    Just other -> other.key /= step.key
                    _ -> false
              in if any foreignFile cycle then acc { issues = foldl report acc.issues cycle } else acc
          | otherwise ->
              let next = follow (List.Cons name path) (Set.insert name active) acc step.target
              in next { seen = Set.insert name next.seen }
        _ -> acc
  in (foldl (follow List.Nil Set.empty) { seen: Set.empty, issues: Map.empty } (Map.keys edges)).issues

-- A negative budget allows the serial traversal to discover any number of
-- modules. Reserve a worker slot before recursion so deep chains are bounded.
type Cache = { lookup :: Lookup.Cache, graph :: Graph, remaining :: Int, prepared :: Int, registry :: Ambient.Registry, routes :: Ambient.Routes, fragments :: Ambient.Fragments, ambient :: Map.Map String (Array Binding), scripts :: Script.State, ambientValues :: Maybe (Array Binding), umd :: Umd.Registry, shared :: Definitions, deferred :: Set.Set String, seed :: Graph, cycles :: Set.Set String, inference :: Cycles.Graph, problems :: Cycles.Problems }

start :: Lookup.Cache -> Int -> Cache
start lookup remaining = { lookup, graph: Map.empty, remaining, prepared: 0, registry: Map.empty, routes: Ambient.emptyRoutes, fragments: Map.empty, ambient: Map.empty, scripts: Script.empty, ambientValues: Nothing, umd: Map.empty, shared: Map.empty, deferred: Set.empty, seed: Map.empty, cycles: Set.empty, inference: Map.empty, problems: Map.empty }
type Imports = { cache :: Cache, errors :: Array Diagnostic, bindings :: Array Binding, edges :: Array Edge }

empty :: Surface
empty = emptySurface

render :: String -> S.Stream -> Diagnostic -> String
render file stream d =
  file <> "(" <> S.positionAt stream d.at <> (if d.code == 1450 then "): message TS" else "): error TS") <> show d.code <> ": " <> singleLine d.message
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

-- A closed script has no module edges or path references. Prepare its
-- globals before checking the rest of each batch. Discovery is a scheduling
-- hint only. The worker verifies the parsed graph and discards speculative
-- results if it encounters any additional global declarations.
discover :: Boolean -> Int -> Options -> Effect (Array String)
discover typesOnly width opts
  | opts.moduleDetection == "force" || opts.moduleDetection == "" && opts.moduleKind /= "" && opts.moduleKind /= "esnext" = pure []
  | otherwise = foldM visit [] opts.files
  where
  typeStatement (Alias _ _ _ _ _) = true
  typeStatement _ = false
  visit files file
    | A.length files > width = pure files
    | isDeclaration file || CU.takeRight 3 file /= ".ts" = pure files
    | otherwise = do
        source <- IO.readText file
        -- Avoid parsing roots that begin with an obvious module marker.
        -- An import expression still receives full script handling in load.
        if source.error /= "" || A.elem (CU.take 6 source.text) ["import", "export"] then pure files
        else do
          let tokens = S.scanProgram source.text
              parsed = parse false false false (allowDefer opts) tokens
              h = history parsed.rest
              closed = S.issueCode tokens == 0 && h.problem.code == 0 &&
                       List.null h.imports && List.null h.meta && List.null h.exports &&
                       List.null h.clauses && List.null h.namespaces && A.null (references tokens)
          pure (if closed && (not typesOnly || A.all typeStatement parsed.node) then A.snoc files file else files)

buildGraph :: Options -> Array String -> Effect Cache
buildGraph opts files = do
  let owner = if opts.configFile == "" then "./tsconfig.json" else opts.configFile
      library cache name = do
        path <- resolveTypes cache.lookup opts owner name
        case path of
          Just file -> load opts true [] cache file
          Nothing -> do
            let message = "error TS2688: Cannot find type definition file for '" <> name <> "'."
                output = { file: owner, errors: [message], js: "", mappings: "", dts: "", directives: [], declarationError: "", canEmit: false }
            pure (cache { graph = Map.insert ("@types:" <> name) { output, info: Invalid, syntax: Nothing } cache.graph })
  lookup <- Lookup.create
  initial <- foldM library (start lookup (-1)) opts.typePackages
  first <- foldM (load opts false []) initial files
  -- Rebind a cyclic import after the target has published its
  -- exports. A chain of inferred exports may need additional passes
  -- before every edge sees the same type, regardless of root order.
  let roots = A.partition isDeclaration files
      circular = if opts.noCheck || Map.isEmpty first.scripts.sites then Map.empty else scriptCycles first.graph
      marked = (Set.toUnfoldable (Set.union first.deferred (Map.keys circular)) :: Array String)
      omit g k = Map.delete k g
      -- A nested augmentation may acquire its target or a type from a
      -- later reopening of the enclosing module. Importers after the
      -- first contribution may not have been marked for a retry.
      retained = if not (A.null marked) && Map.any (Map.any _.nested) first.registry then Map.empty
                 else A.foldl omit first.graph marked
      problems = Map.unionWith (<>) circular (Cycles.diagnose first.inference)
      changed before after key = case Map.lookup key before, Map.lookup key after of
        Just { info: Checked x }, Just { info: Checked y } -> not (Cycles.same x y)
        _, _ -> false
      -- A namespace can infer members from a later fragment. Refresh
      -- those exports before rechecking their consumers. Script.install
      -- keeps the original declaration order for merge diagnostics.
      rootSet = if A.null marked || Map.isEmpty first.scripts.members then Set.empty else Set.fromFoldable roots.no
      contributes key = case Map.lookup key first.graph, Map.lookup key first.scripts.sites of
        Just { info: Script, output }, Just sites
          | Set.member output.file rootSet
          , A.any (\s -> s.name == s.path && A.elem s.kind ["namespace", "ambient-namespace", "erased"]) sites ->
            Just { key, file: output.file }
        _, _ -> Nothing
      contributors = if Set.isEmpty rootSet then [] else A.mapMaybe contributes marked
      providers = Set.fromFoldable (map _.file contributors)
      scripts = A.partition (flip Set.member providers) roots.no
      -- A later fragment can refine values consumed by an earlier one.
      -- Revisit just the contributing scripts while their exports change.
      matches a b = a.name == b.name && (not (Map.member a.name first.scripts.members) || sameType a.ty b.ty)
      refined before after item = case Map.lookup item.key before, Map.lookup item.key after of
        Just xs, Just ys -> A.length xs /= A.length ys || not (A.all identity (A.zipWith matches xs ys))
        _, _ -> false
      refresh count cache = do
        bound <- foldM (load opts false []) cache scripts.yes
        if A.length contributors < 2 then pure bound else case A.find (refined cache.ambient bound.ambient) contributors of
          Nothing -> pure bound
          Just _ | count > 0 ->
            let remove graph item = Map.delete item.key graph
            in refresh (count - 1) (bound { graph = A.foldl remove bound.graph contributors })
          Just item ->
            let fail entry =
                  let output = entry.output
                      msg = output.file <> "(1,1): error TS90002: Namespace inference did not converge."
                  in entry { output = output { errors = A.snoc output.errors msg } }
            in pure (bound { graph = Map.update (Just <<< fail) item.key bound.graph })
      retry count prior = do
        let surface key = case Map.lookup key prior.graph of
              Just { info: Checked value } -> Just value
              _ -> Nothing
            routes = Ambient.route surface prior.registry
            -- A re-export can point outside the previously deferred set.
            keep = if Map.isEmpty routes.additions && Map.isEmpty routes.enums && Map.isEmpty routes.conflicts then retained else Map.empty
            again = prior { graph = keep, seed = prior.graph, deferred = Set.empty
                          , routes = routes, shared = if Map.isEmpty routes.links then prior.shared else Map.union routes.links prior.shared
                          , inference = Map.empty, problems = problems }
        prelude <- foldM library again opts.typePackages
        declared <- foldM (load opts false []) prelude roots.yes
        -- One pass can propagate a value across at least one more
        -- fragment of an acyclic chain. Bound recursive inference too.
        refreshed <- refresh (A.length contributors) declared
        next <- foldM (load opts false []) refreshed scripts.no
        let unstable key = not (Map.member key problems) && changed prior.graph next.graph key
        -- A pattern can become visible only after a preceding module
        -- augmentation was visited. Rebind its earlier importers once
        -- that concrete path enters the registry on this pass.
        case find unstable first.cycles of
          _ | count > 0 && Map.size prior.registry /= Map.size next.registry -> retry (count - 1) next
          Nothing -> pure next
          Just _ | count > 0 -> retry (count - 1) next
          Just key -> do
            -- Do not certify a program based on a stale inferred type.
            let fail entry =
                  let output = entry.output
                      msg = output.file <> "(1,1): error TS90002: Cyclic module inference did not converge."
                  in entry { output = output { errors = A.snoc output.errors msg } }
            pure (next { graph = Map.update (Just <<< fail) key next.graph })
  if A.null marked then pure first else retry 7 first

compile :: Options -> Effect Batch
compile opts = compileProject opts <* clearResolutions

compileProject :: Options -> Effect Batch
compileProject opts = do
  let size = A.length opts.files
      serial = do
        -- A type-only script without dependencies can supply definitions
        -- before we descend into the modules which consume them. Preserve
        -- the relative order of every root contributing runtime values.
        early <- if size > 1 && A.null opts.typePackages then discover true size opts else pure []
        let files = if A.null early then opts.files else
                      let names = Set.fromFoldable early
                      in early <> A.filter (\file -> not (Set.member file names)) opts.files
        final <- buildGraph opts files
        let batch = outputs final.graph
            scripts = if A.null early then final.scripts else Script.rootOrder opts.files batch final.scripts
            umdSites = A.concatMap _.sites (A.fromFoldable (Map.values final.umd))
            broken entry = case entry.info of
              SyntaxFailure -> true
              _ -> false
            -- One syntax error suppresses semantic diagnostics for the
            -- entire program. Preserve output metadata for emit and keep
            -- syntax errors from every file, regardless of traversal order.
            syntactic { key, output } = case Map.lookup key final.graph of
              Just { info: SyntaxFailure } -> { key, output }
              _ -> { key, output: output { errors = [] } }
        if Map.any broken final.graph then pure (map syntactic batch)
        else pure (Script.validateWith umdSites final.shared scripts batch)
  jobs <- if size < 4 || not (A.null opts.typePackages) then pure 1 else parallelism
  if jobs == 1 then serial else do
    -- Each worker checks a contiguous group of roots with a private cache.
    -- A shared dependency may be read once per worker. Bound speculative
    -- work and use one DFS for tightly connected graphs or diagnostics.
    let width = (size + jobs - 1) / jobs
    scripts <- discover false width opts
    let group i = { options: opts { files = A.slice (i * width) ((i + 1) * width) opts.files }, scripts }
        batches = map group (A.range 0 ((size - 1) / width))
        retry = traceWorkers 0 *> serial
        entries = Map.fromFoldable <<< map (\r -> Tuple r.key r.output)
    -- Keep replicated work bounded by the size of one normal group.
    results <- if A.length scripts > width then pure [] else tryParallel checkBatch batches
    if A.length results /= A.length batches || A.any A.null results then retry
    else do
      merged <- foldM merge (Just Map.empty) (map entries results)
      case merged of
        Just result -> traceWorkers (A.length results) $> map (\(Tuple key output) -> { key, output }) (Map.toUnfoldable result)
        Nothing -> retry

-- A top-level function keeps the mapper free of captured references.
checkBatch :: Task -> Effect Batch
checkBatch { options: opts, scripts } = do
  let remaining = 2 * A.length opts.files + 1
      -- A batch can have one root even in a multi-file project.
      worker = opts { files = scripts <> opts.files }
      script entry = case entry.info of
        Script -> true
        _ -> false
  seed <- if A.null scripts then do
            lookup <- Lookup.create
            pure (start lookup remaining)
          else buildGraph worker scripts
  if Map.size seed.graph /= A.length scripts || Map.any (not <<< script) seed.graph ||
     A.any (\r -> not (A.null r.output.errors)) (Script.validate seed.shared seed.scripts (outputs seed.graph))
    then pure []
    else do
      let ready = seed { remaining = remaining, prepared = Map.size seed.ambient, seed = Map.empty }
      cache <- foldM (load worker false []) ready opts.files
      if retryWorker cache || Map.any (\r -> not (A.null r.output.errors)) cache.graph
        then pure []
        else pure (outputs cache.graph)

-- Additional globals, deferred edges and exhausted graph budgets all
-- force the caller to rerun this batch serially. Stop speculative work as
-- soon as that decision is final, even deep in a dependency chain.
retryWorker :: Cache -> Boolean
retryWorker cache = cache.remaining >= 0 &&
  (cache.remaining == 0 || not (Map.isEmpty cache.scripts.comments) || not (Map.isEmpty cache.registry) || Map.size cache.ambient > cache.prepared || not (Set.isEmpty cache.deferred))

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

-- A qualified import alias such as import X = N.member does not make
-- the file a module. Only after parsing can we classify its identifiers.
scriptIssue :: S.Stream -> List.List Namespace -> Diagnostic -> Maybe Diagnostic
scriptIssue s spaces d = case d.code of
  -- A quoted module directly inside a script's ambient module is
  -- an augmentation. The same nesting in a namespace is illegal.
  2435 | any (\(Namespace parent) -> any (\(Namespace child) -> child.at == d.at) parent.children) spaces -> Nothing
  1262 -> Nothing
  1214 -> Just (d { code = 1212, message = "Identifier expected. '" <> S.lexeme s d.at <> "' is a reserved word in strict mode." })
  _ -> Just d

-- A declaration file always requires an explicit module indicator. For
-- source files Node16/Next default to force. Auto considers ESM package
-- boundaries and explicit Node extensions, even for the bundler resolver.
implicitModule :: Options -> Mode -> String -> Boolean
implicitModule opts mode file = case opts.moduleDetection of
  "force" -> true
  "legacy" -> false
  "auto" -> mode == NodeImport || explicit
  _ -> mode /= Bundler || explicit
  where
  explicit = A.elem (CU.takeRight 4 file) [".mts", ".cts", ".mjs", ".cjs"]

-- A module remains a module even when type erasure removes every import
-- and export. The generated marker follows the original source map spans.
moduleText :: String -> String
moduleText text =
  let s = S.scanProgram text
      -- Property names, import.meta and dynamic imports are not static
      -- declarations. None of them replaces an erased module marker.
      declaration i word =
        let next = S.lexeme s (i + 1)
        in (i == 0 || not (A.elem (S.lexeme s (i - 1)) [".", "?."])) && case word of
          "export" -> A.elem next ["{", "*", "const", "var", "let", "class", "function", "async", "default"]
          _ -> next == "{" || next == "*" || A.elem (S.kind s (i + 1)) ["string", "identifier"]
      -- When only file comments remain, put the module marker directly
      -- below them. Blank lines left by erasure would detach the header.
      header end
        | end > 0 && S.white (S.unitAt s (end - 1)) = header (end - 1)
        | end == 0 = ""
        | otherwise = S.slice s 0 end <> "\n"
      marker i
        | i == 0 && S.count s == 0 = header (S.end s 0) <> "export {};\n"
        | i >= S.count s = text <> "\nexport {};\n"
        | word <- S.lexeme s i, (word == "export" || word == "import") && declaration i word = text
        | otherwise = marker (i + 1)
  in marker 0

hashbang :: S.Stream -> String
hashbang s
  | S.start s 0 < 2 || S.slice s 0 2 /= "#!" = ""
  | S.lineStart s 1 >= 0 = S.slice s 0 (S.lineStart s 1)
  | otherwise = S.slice s 0 (S.start s 0) <> "\n"

-- Strict checking is always enabled. Modules are already strict.
-- Script directives follow the hashbang, whose line has no mapped
-- tokens. Every retained segment therefore moves down by one line.
strictScript :: S.Stream -> String -> { text :: String, mappings :: String } -> { text :: String, mappings :: String }
strictScript s header output
  | S.count s > 0 && A.elem (S.lexeme s 0) ["\"use strict\"", "'use strict'"] = output
  | otherwise =
      { text: header <> "\"use strict\";\n" <> CU.drop (CU.length header) output.text
      , mappings: if output.mappings == "" then "" else ";" <> output.mappings }

allowDefer :: Options -> Boolean
allowDefer opts = opts.moduleKind == "" || opts.moduleKind == "esnext" || opts.moduleKind == "preserve"

data Input = Unreadable String | SyntaxErrors S.Stream (Array Diagnostic) | Source Syntax

-- A retry rebinds names and rechecks the body against the completed global
-- environment. The tokens, syntax and edit list are immutable and can be
-- reused when the parser flags match, even for an alias of the same file.
readInput :: Graph -> String -> String -> Boolean -> Boolean -> Boolean -> Effect Input
readInput seed key file declaration emitFile defer = case Map.lookup key seed of
  Just { syntax: Just tree@{ rest: Cursor _ _ _ keep h } }
    | h.declarationFile == declaration && keep == emitFile && h.reservedAngles == reserved file && h.allowDefer == defer -> pure (Source tree)
  _ -> do
    source <- IO.readText file
    if source.error /= "" then pure (Unreadable source.error)
    else do
      let scanned = S.scanSource source.text
          s = scanned.stream
          tree = parse emitFile declaration (reserved file) defer s
          errors = (history tree.rest).syntaxErrors <> scanned.errors
      if List.null errors then pure (Source tree)
      else
        let allErrors = if S.issueCode s == 0 then errors else
              List.Cons { at: S.start s (S.issueAt s), site: -1, code: S.issueCode s, message: S.issue s } errors
        in pure (SyntaxErrors s (ordered (A.fromFoldable allErrors)))
  where
  reserved input = A.elem (CU.takeRight 4 input) [".mts", ".cts"]

-- DFS with canonical path identity. The active path is separate from the
-- cache so a cycle cannot be mistaken for an already checked module.
load :: Options -> Boolean -> Array String -> Cache -> String -> Effect Cache
load opts external stack cache file = loadUsing cache.seed opts external stack cache file

-- Even without diagnostics, enum initializers can depend on the numeric
-- or string values published by an implementation module. Keep those
-- objects through named re-exports and export stars. Ordinary reads must
-- still use the runtime object, unlike reads of a const enum.
exportsEnum :: Surface -> Boolean
exportsEnum surface =
  let enumeration b = case b.ty of
        TObject fields -> not b.typeOnly && enumName fields /= Nothing
        _ -> false
  in any _.constEnum surface.origins || A.any enumeration surface.public

-- A recovered enum reference is still fatal, including under --noCheck.
-- Only report an unbound name when the full lexical scope is available.
enumIssue :: Options -> Cache -> Parsed (Array Stmt) -> Diagnostic
enumIssue opts cache p =
  let h = history p.rest
      issue = h.problem
  -- Another recovery might have skipped a declaration of this name.
  in case h.issues of
    List.Cons recovered List.Nil
      | recovered.at == issue.at && recovered.code == 90001
      , not opts.noCheck && List.null h.imports && Map.isEmpty cache.ambient ->
          let checked = Namespaces.check Check cache.shared h.queries opts.noUncheckedIndexedAccess [] p.node h.namespaces
          in case A.find (\d -> d.at == issue.at && d.code == 2304) checked.diagnostics of
            Just diagnostic -> diagnostic
            Nothing -> issue
    _ -> issue

-- An external import in a namespace is not a module indicator or
-- a dependency of the file. It can still bind names from an ambient
-- declaration. Keep recovery private to the offending namespace.
recoverImports :: Ambient.Registry -> S.Stream -> List.List Namespace ->
  { spaces :: List.List Namespace, errors :: Array Diagnostic }
recoverImports registry s spaces =
  let resolveDep dep = case Ambient.lookup dep.path [] registry of
        Just surface ->
          let linked = link s false Nothing dep surface
          in { bindings: linked.bindings, errors: linked.errors }
        Nothing ->
          let message = "Cannot find module '" <> dep.path <> "' or its corresponding type declarations."
          in { bindings: A.concatMap unresolved dep.names, errors: [{ at: dep.at, site: -1, code: 2307, message }] }
      visit (Namespace n) =
        let peers = map resolveDep (A.fromFoldable n.invalidImports)
            nested = recoverImports registry s n.children
            updated = Namespace (n { recovered = A.concatMap _.bindings peers, children = nested.spaces })
        in { space: updated, errors: A.concatMap _.errors peers <> nested.errors }
      checked = map visit spaces
  in { spaces: map _.space checked, errors: A.concatMap _.errors (A.fromFoldable checked) }

-- A demanded root already has syntax in the current graph. Keep the
-- previous pass separate because it also controls cycle discovery.
loadUsing :: Graph -> Options -> Boolean -> Array String -> Cache -> String -> Effect Cache
loadUsing trees opts external stack cache file = do
  key <- Lookup.canonical cache.lookup file
  if retryWorker cache || Map.member key cache.graph then pure cache
  else do
    let declarationFile = isDeclaration file
        emitFile = not opts.noEmit && not declarationFile && not external
        reserved = cache { remaining = max (-1) (cache.remaining - 1) }
        invalid info errors =
          let output = { file, errors, js: "", mappings: "", dts: "", directives: [], declarationError: "", canEmit: false }
          in reserved { graph = Map.insert key { output, info, syntax: Nothing } cache.graph }
    input <- readInput trees key file declarationFile emitFile (allowDefer opts)
    case input of
      Unreadable err -> pure (invalid Invalid ["error TS6053: File '" <> file <> "' not found. " <> err])
      SyntaxErrors s errors -> pure (invalid SyntaxFailure (map (render file s) errors))
      Source first -> do
        let s = stream first.rest
            h = history first.rest
            qualified = h.problem.code == 90001 && A.elem (S.lexeme s (h.problem.at + 1)) [".", "["]
            direct dep = not dep.forward && not dep.bare
        retry <- if qualified && any direct h.imports then do
          mode <- fileMode cache.lookup opts.moduleKind key
          let ancestors = A.cons key stack
          prior <- foldM (dependency opts external false ancestors file s mode)
            { cache: reserved, errors: [], bindings: [], edges: [] } (List.filter direct (List.reverse h.imports))
          let groups = ConstEnumEmit.importedGroups prior.edges
              parsed = if Map.isEmpty groups then first
                       else parseWithEnums groups emitFile declarationFile h.reservedAngles h.allowDefer s
          pure { parsed, cache: prior.cache }
        else pure { parsed: first, cache: reserved }
        let p = retry.parsed
            problem = (history p.rest).problem
            diagnostic = if S.issueCode s /= 0
                         then { at: S.issueAt s, site: -1, code: S.issueCode s, message: S.issue s }
                         else if problem.code /= 0 && S.lexeme s problem.at == "@" then
                           { at: problem.at, site: -1, code: 90001, message: "Typurs does not support decorators yet." }
                         else if problem.code == 90001 then enumIssue opts reserved p
                         else problem
        if diagnostic.code /= 0 then
          let more = if S.issueCode s == 0 then (history p.rest).recovery else []
              -- The parser also has non-recoverable checker failures,
              -- including unresolved constant enum initializers. Keep
              -- those separate from true grammar errors.
              kind = if S.issueCode s /= 0 || A.elem diagnostic.code
                [1003, 1005, 1011, 1068, 1109, 1110, 1128, 1130, 1132, 1135, 1144, 1357, 1359, 1389, 1472, 1477, 17006, 18030]
                then SyntaxFailure else Invalid
          in pure (invalid kind (map (render file s <<< atOffset s) (A.cons diagnostic more)))
        else do
          mode <- fileMode cache.lookup opts.moduleKind key
          let spaces = Ambient.blocks (history p.rest).namespaces
              allDeps = List.reverse (history p.rest).imports
              deps = if List.null spaces.external then allDeps else List.filter (\d -> not (any (flip Ambient.inside d) spaces.external)) allDeps
              names = A.fromFoldable (history p.rest).exports
              privateModule = A.null names && List.null (history p.rest).clauses
          let ancestors = A.cons key stack
          refs <- foldM (reference opts external ancestors file key) { cache: retry.cache, errors: [], directives: [] } (references s)
          let staticDeps = any (staticDependency s) deps
              ambientScript = declarationFile && privateModule && not staticDeps && CU.takeRight 5 key == ".d.ts"
              moduleFile = not declarationFile && (implicitModule opts mode file || not (List.null (history p.rest).meta))
              isScript = not moduleFile && privateModule && not staticDeps && (not declarationFile || ambientScript)
              script = isScript && (declarationFile || cache.remaining >= 0 || A.length opts.files > 1 ||
                        not (A.null stack) || not (Map.isEmpty refs.cache.graph) || not (List.null allDeps))
              canDelay = cache.remaining < 0 && not declarationFile && not external && A.null stack &&
                         Map.isEmpty cache.seed && not isScript && List.null (history p.rest).namespaces
              scan allowDelay known = foldM (dependency opts external allowDelay ancestors file s mode)
                { cache: known, errors: [], bindings: [], edges: [] } deps
              wait = canDelay && not (Set.isEmpty refs.cache.deferred)
          found <- scan wait refs.cache
          -- A later edge can put the importer on a cycle. It must publish
          -- a complete provisional surface, including imports that the
          -- first traversal was allowed to leave pending.
          imported <- if wait && Set.member key found.cache.cycles
                      then scan false found.cache else pure found
          -- An augmentation can refer to types declared in its enclosing
          -- module, including a local import alias for a namespace member.
          -- A qualified default in a script's ambient module can name
          -- both sides of a namespace member declared in this file.
          let memberDefault (Var _ _ "default" _ (Member _ _ _)) = true
              memberDefault _ = false
              needsOuter (Namespace n) = A.any memberDefault n.body ||
                any (\c -> c.from == -3 && A.any (\spec -> spec.source /= "=") c.names) n.clauses
              localTypes
                | List.null spaces.external || isScript && not (any needsOuter spaces.external) = []
                | otherwise =
                    let outer = Namespaces.check Forward imported.cache.shared (history p.rest).queries
                          opts.noUncheckedIndexedAccess imported.bindings p.node spaces.local
                        -- An export assignment can refer to an enclosing
                        -- value even when the assignment itself is illegal.
                        assigned name (Namespace n) = any (\c -> c.from == -3 &&
                          A.any (\spec -> spec.source == name || CU.take (CU.length name + 1) spec.source == name <> ".") c.names) n.clauses
                        visible b = b.typeOnly || any (assigned b.name) spaces.external
                    in if isScript then outer.bindings else A.filter visible outer.bindings
          let location = if isScript then AmbientDeclaration else FileAugmentation
          imports <- foldM (publishAmbient opts external location ancestors file key s mode p.rest allDeps localTypes) imported spaces.external
          -- A root waiting for a cyclic dependency will be revisited with
          -- complete declarations. If it contributes no ambient or cyclic
          -- bindings, only an importer can observe its provisional surface.
          -- Preserve its source spelling and syntax until that point.
          if retryWorker imports.cache then pure imports.cache
          else if canDelay && Set.member key imports.cache.deferred && not (Set.member key imports.cache.cycles) then do
            let output = { file, errors: [], js: "", mappings: "", dts: "", directives: [], declarationError: "", canEmit: false }
                entry = { output, info: Delayed, syntax: Just p }
                known = imports.cache
            pure (known { graph = Map.insert key entry known.graph })
          else do
            -- Declaration files are always parsed. Under skipLibCheck bind
            -- their exports without validating every type in the library.
            let skipLib = declarationFile && opts.skipLibCheck
                unsupportedEmit = emitFile && not opts.emitDeclarationOnly && (mode == NodeRequire || CU.takeRight 4 file == ".cts")
                problems = case Map.lookup key cache.problems of
                  Just ds -> ds
                  Nothing -> []
                keep d = not (A.elem d.code [2305, 2459, 2460, 2724]) || not (A.any (\p1 -> p1.site == d.at && p1.code == 2303) problems)
                linked = if A.null problems then imports.errors else A.filter keep imports.errors
                -- Import diagnostics can block output without invalidating the
                -- rest of the file. Keep every successfully linked binding.
                rules = Comments.collect (opts.noCheck || skipLib) s
                canEmit = skipLib || A.all (Comments.suppressed s rules <<< atOffset s) linked
                wantTypes = opts.declaration && emitFile && canEmit
                -- Skip unrelated modules when emitting without checking.
                hasEnum (Var _ "enum" _ _ _) = true
                hasEnum _ = false
                constants = opts.noCheck && not opts.noEmit &&
                  ((history p.rest).hasConstEnums || A.any hasEnum p.node || A.any (exportsEnum <<< _.surface) imports.edges)
                skipCheck = opts.noCheck && not constants && not (opts.declaration && not opts.noEmit) && not ((history p.rest).hasAliases && emitFile)
                pass = if skipLib then Declarations else Check
                queries = (history p.rest).queries
                known = imports.cache.ambient
                -- Ordinary modules see the same merged globals until a script
                -- or augmentation changes them. A contributing file must
                -- still exclude its own declarations on a second pass.
                self = Map.member key known
                earlier = case imports.cache.ambientValues of
                  _ | Map.isEmpty known -> []
                  Just allValues | not self -> allValues
                  _ -> Script.values imports.cache.scripts key known
                recovered = if List.null spaces.local || not (any (\d -> d.code == 1147) (history p.rest).issues)
                            then { spaces: spaces.local, errors: [] }
                            else recoverImports imports.cache.registry s spaces.local
                extra = Namespaces.augmentations (not isScript) pass key imports.cache.shared queries opts.noUncheckedIndexedAccess
                  earlier imports.bindings p.node recovered.spaces
                -- import.meta refers to the global interface even when a
                -- local declaration shadows its name.
                globalMeta = case Map.lookup "ImportMeta" imports.cache.shared of
                  Just (AliasBody _ ty _ _ true) -> [ty]
                  _ -> []
                localMeta = A.mapMaybe (\b -> if b.isInterface && b.name == "ImportMeta" then Just b.ty else Nothing) extra.names
                shared = case globalMeta <> localMeta of
                  [] -> imports.cache.shared
                  parts -> Map.insert "@global#ImportMeta" (AliasBody [] (TIntersection parts) 0 (-1) true) imports.cache.shared
                localImports = if skipCheck || skipLib then { bindings: imports.bindings, errors: [], localTypes: Map.empty }
                               else ImportConflicts.prepare p.rest deps extra.local p.node imports.bindings
                -- A namespace in an external module hides the corresponding
                -- script namespace in both the type and the value space.
                globalValues = if isScript || A.null earlier || List.null extra.local then earlier else
                  let hidden = Set.fromFoldable (map (\(Namespace n) -> n.name) extra.local)
                  in A.filter (\b -> not (Set.member b.name hidden)) earlier
                signatures = if skipLib || skipCheck then Map.empty else Script.signatures imports.cache.scripts key known
                augment b = case Map.lookup b.name signatures of
                  Just ty | not b.typeOnly -> b { ty = ty }
                  _ -> b
                umd = Umd.visible s skipLib isScript opts.allowUmdGlobalAccess key localImports.bindings p.node extra.local (history p.rest).clauses imports.cache.umd
                visible = umd.bindings <> globalValues <> map augment extra.names <> localImports.bindings
                localScope = if isScript then shared else
                  let local = Script.hideNamespaces extra.local shared
                  in if Map.isEmpty imports.cache.registry then local
                     else Ambient.localClasses key names p.node imports.cache.registry local
                interfaces = if script && not declarationFile && not (Map.isEmpty cache.seed) then
                               Script.merged key p.node imports.cache.fragments shared else localImports.localTypes
                kinds = Map.union (Script.visible imports.cache.scripts imports.bindings) umd.kinds
                -- A recursive constructor has no usable inherited shape. Keep
                -- the derived-class rules and the original tree for emission.
                -- Preserve local edges so forward references still produce TS2449.
                localClass name (Class cls) = cls.name == name
                localClass _ _ = false
                recoverBase = case _ of
                  Class cls | TNamed _ target _ <- cls.parent,
                              A.any (\d -> d.code == 2506 && d.at == cls.at) problems,
                              not (A.any (localClass target) p.node) -> Class (cls { parent = TAny })
                  stmt -> stmt
                body = if not isScript || A.null problems then p.node else map recoverBase p.node
                check
                  | skipCheck = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | A.null p.node && List.null spaces.local = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | skipLib && privateModule && not script = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | not script && not wantTypes && not (history p.rest).hasAliases && privateModule && Map.isEmpty known && A.null visible && List.null spaces.local = { diagnostics: checker (history p.rest).queries opts.noUncheckedIndexedAccess p.node, bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | otherwise = Namespaces.checkWithGlobals (if isScript then key else "") interfaces (if isScript then signatures else Map.empty)
                      { kinds, correlations: imports.cache.scripts.correlations } imports.cache.scripts.members pass localScope queries opts.noUncheckedIndexedAccess visible body extra.local
                globals = if script then check.bindings <> extra.names else extra.names
                shareExports = script && not opts.noEmit && not (List.null extra.local)
                globalExports = (history p.rest).globals
                hasUmd = declarationFile && not privateModule && not skipCheck && not (List.null globalExports)
                contributes = not (A.null globals) || shareExports || hasUmd
                changed = contributes && not self
                ambientValues
                  | contributes || script || self = Nothing
                  | Map.isEmpty known = Nothing
                  | otherwise = Just earlier
                -- Retain the type environment once. Rebinding every global type
                -- for each namespace would repeatedly rebuild the same map.
                split = A.partition _.typeOnly globals
                ambient = if contributes then Map.insert key split.no known else known
                available = umd.bindings <> imports.bindings
                resolved = Exports.resolve (not opts.noCheck || wantTypes) imports.cache.shared earlier available check.bindings p.rest
                published = if privateModule || skipCheck then { surface: empty, errors: [] }
                            else
                              let outer = if A.null extra.names then globalValues else globalValues <> extra.names
                                  original = expose p.node outer queries key names resolved.aliases (available <> resolved.globals) check.bindings imports.edges (Map.union check.members resolved.members)
                              in if Map.isEmpty imports.cache.registry then original else
                                   original { surface = Ambient.applyRoutes imports.cache.routes (Ambient.extend key imports.cache.registry original.surface) }
                updatedUmd = if hasUmd then Umd.publish key file s skipLib (history p.rest) p.node published.surface imports.cache.umd else imports.cache.umd
                scripts = if shareExports then Script.recordExports key file s extra.local registered else registered
                registered
                  | opts.noCheck = imports.cache.scripts
                  | script =
                      let state = imports.cache.scripts
                          correlated = if Map.isEmpty check.correlations then state else
                            state { correlations = Map.union check.correlations state.correlations }
                      in Script.install false key file s skipLib p.node extra.local check.bindings correlated
                  | otherwise =
                      let state = if A.null extra.names then imports.cache.scripts else
                            Script.install true key file s skipLib extra.body extra.children extra.names imports.cache.scripts
                      in if Map.member key state.targets then
                           Script.target key file s skipLib (history p.rest) p.node published.surface.public state
                         else state
                header = if emitFile then hashbang s else ""
                types = if wantTypes then
                          let lookup source = case Map.lookup source imports.cache.graph of
                                Just {info: Checked surface} -> Just surface
                                _ -> Nothing
                              context = { file: key, edges: imports.edges, lookup, shared: imports.cache.shared
                                        , shadowed: Set.fromFoldable (map _.name check.bindings) }
                              augmenting = case Map.lookup key imports.cache.scripts.targets of
                                Nothing -> Set.empty
                                Just target ->
                                  let origins = Set.fromFoldable (map _.key (Map.values target.parts))
                                      retainEdge edge = if Set.member edge.key origins then Just edge.dep.at else Nothing
                                  in Set.fromFoldable (A.mapMaybe retainEdge imports.edges)
                              result = declarationsFor context augmenting moduleFile earlier imports.bindings check.snapshots s resolved.cursor p.node check.bindings
                          in if header == "" then result else result { text = header <> result.text }
                        else { text: "", error: "" }
                -- Recoverable grammar checks follow skipLibCheck. A hard
                -- syntax error already stopped the parse above.
                metaError at = { at, site: -1, code: 1470, message: "The 'import.meta' meta-property is not allowed in files which will build into CommonJS output." }
                meta = if mode == NodeRequire then map metaError (history p.rest).meta else List.Nil
                syntax
                  | opts.noCheck || skipLib = []
                  | isScript = A.fromFoldable (List.reverse (List.mapMaybe (scriptIssue s spaces.external) (meta <> (history p.rest).issues)))
                  | otherwise = A.fromFoldable (List.reverse (meta <> (history p.rest).issues))
                assignments = assignmentErrors s mode staticDeps deps (history resolved.cursor) check.bindings published.surface
                aliases = if emitFile then AliasEmit.prepare isScript check.bindings check.snapshots p.node resolved.cursor
                          else { body: p.node, cursor: p.rest }
                prepared = if skipLib || not emitFile && opts.noCheck then { body: aliases.body, cursor: aliases.cursor, issues: [] }
                           else ConstEnumEmit.prepare imports.edges aliases
                replace d = A.any (\e -> e.at == d.at && e.code == d.code ||
                  (d.code == 7053 || d.code == 7015) && (e.site == d.at || e.at == d.at)) prepared.issues
                checked = if A.null prepared.issues then check.diagnostics
                          else A.filter (not <<< replace) check.diagnostics <> prepared.issues
                diagnostics = if opts.noCheck || skipLib then [] else
                  Exports.defaultMerges p.rest p.node spaces.local $
                  recovered.errors <> localImports.errors <> umd.errors <> extra.diagnostics <> checked <> resolved.errors <> published.errors <> assignments <>
                  Ambient.routeErrors imports.cache.routes key p.rest p.node spaces.external
                -- Some alias cycles also close during local type expansion.
                importErrors
                  | skipLib = A.filter (\d -> d.code >= 90000) imports.errors
                  | A.null problems = linked
                  | otherwise = linked <> A.filter (\issue -> not (A.elem issue diagnostics)) problems
                regex = if opts.noCheck then [] else RegExp.validate s
                semantic = map (atOffset s) (importErrors <> syntax <> diagnostics) <> regex
                filtered = Comments.apply s rules semantic refs.errors
                -- Retain the source only when a global conflict can consume
                -- a directive after this file has finished checking.
                late = (rules.unchecked || not (Map.isEmpty rules.lines)) &&
                       (script || hasUmd || not (List.null spaces.external) || Map.member key scripts.targets)
                validated = if late then
                    let pending = { stream: s, rules, unused: map (render file s) filtered.unused }
                    in scripts { comments = Map.insert key pending scripts.comments }
                  else scripts
                unused = if late then [] else A.fromFoldable (Map.values filtered.unused)
                errors = map (render file s) (ordered (filtered.errors <> unused))
                      <> (if unsupportedEmit then [file <> "(1,1): error TS90001: Typurs does not support CommonJS JavaScript emit yet. Use --noEmit or an ECMAScript module."] else [])
                      <> (if types.error == "" then [] else [file <> "(1,1): error TS90004: " <> types.error])
                js = if not emitFile || opts.emitDeclarationOnly || not canEmit || unsupportedEmit
                     then { text: "", mappings: "" }
                     else
                       let externalNames = if shareExports then imports.cache.scripts.exports else Map.empty
                           -- Partial linking cannot prove other imports dead.
                           runtime = if opts.noCheck && not wantTypes then [] else localImports.bindings
                           emitted = emit (mode == NodeImport) opts.sourceMap externalNames runtime prepared.body prepared.cursor
                       in if moduleFile || not privateModule || staticDeps
                          then emitted { text = moduleText emitted.text } else strictScript s header emitted
                info
                  | not canEmit && privateModule = Invalid
                  | isScript = Script
                  | skipCheck = Checked empty
                  | otherwise = Checked (withLocals p.node extra.local imports.edges resolved.aliases published.surface)
                output = { file, errors, js: js.text, mappings: js.mappings, dts: types.text, directives: refs.directives, declarationError: types.error
                         , canEmit: canEmit && not external && not unsupportedEmit }
                -- Private type names are qualified by the declaring module. A
                -- worker can share this persistent map across all descendants
                -- without making any new source-level identifier visible.
                -- Public aliases carry their qualified target, including
                -- renamed exports. Record which hidden definitions have
                -- a public path without retaining the export table.
                exportedKey b = case b.ty of
                  TNamed (-1) target _ | b.typeOnly -> Just target
                  _ -> Nothing
                publicKeys = if A.null published.surface.definitions then Set.empty
                             else Set.fromFoldable (A.mapMaybe exportedKey published.surface.public)
                retain defs b =
                  let pos = if Set.member b.name publicKeys then 0 else hiddenDeclaration
                  in Map.insert b.name (AliasBody b.params b.ty pos (-1) b.isInterface) defs
                base = A.foldl retain imports.cache.shared published.surface.definitions
                mergeable = if script then Set.union extra.merge (Namespaces.interfaces p.node spaces.local) else extra.merge
                installed = Ambient.install key mergeable base imports.cache.fragments split.yes
                -- A later root can add global declarations used by an earlier
                -- one. Recheck earlier files after all augmentations are known.
                prior = if changed then Set.union imports.cache.deferred (Map.keys imports.cache.graph) else imports.cache.deferred
                -- A reused root never traverses its references. Recheck
                -- the path to any previous file invalidated by this root.
                deferred
                  | changed && not (Map.isEmpty imports.cache.graph) = Set.union prior (Set.fromFoldable ancestors)
                  | changed && not (List.null spaces.external) = Set.insert key prior
                  | otherwise = prior
                -- Workers never retry locally. Release unrelated source trees
                -- after checking, including large single-file compilations.
                cyclic = Set.member key imports.cache.cycles
                inference = if cyclic && Map.isEmpty cache.seed then
                              Cycles.gather key s p.node names extra.local resolved.aliases imports.edges imports.cache.inference
                            else imports.cache.inference
                -- A retry starts with an empty deferred set. If an inferred
                -- cycle changes, its non-cyclic importers will be revisited
                -- as well. Keep their syntax in the next seed until stable.
                isClass (Class _) = true
                isClass _ = false
                saved
                  | cache.remaining >= 0 = Nothing
                  | Map.isEmpty cache.seed = if declarationFile || Set.member key deferred || isScript && A.any isClass p.node then Just p else Nothing
                  | Set.isEmpty cache.cycles = Nothing
                  | otherwise = Just p
            pure (imports.cache { inference = inference, shared = installed.defs, fragments = installed.parts, ambient = ambient, ambientValues = ambientValues, scripts = validated, umd = updatedUmd, deferred = deferred, graph = Map.insert key { output, info, syntax: saved } imports.cache.graph })
data AmbientLocation = AmbientDeclaration | FileAugmentation | NestedAugmentation

publishAmbient :: Options -> Boolean -> AmbientLocation -> Array String -> String -> String -> S.Stream -> Mode -> Cursor ->
  List.List Dependency -> Array Binding -> Imports -> Namespace -> Effect Imports
publishAmbient opts external location stack file key s mode cursor allDeps localTypes state item@(Namespace n) = do
  let name = CU.drop 8 n.name
      prior (Namespace other) = other.name == n.name && other.at < n.at
      repeated = any prior (history cursor).namespaces
      relative = name == "." || name == ".." ||
        A.any (\prefix -> CU.take (CU.length prefix) name == prefix) ["./", "../", ".\\", "..\\", "/"]
      report at code message result =
        if (repeated && code /= 5061) || opts.noCheck || (opts.skipLibCheck && isDeclaration file) then result else
          result { errors = A.snoc result.errors { at, site: -1, code, message } }
      invalidAt at code message = pure (report at code message state)
      invalid = invalidAt n.at
      attributed = S.lexeme s (n.at + 1) == "with"
  -- In an external module this is an augmentation, which cannot create
  -- a new top-level module. In a script the name must be non-relative.
  let registered = script || (not relative && Map.member name state.cache.registry)
  target <- if nested && relative then pure Nothing
            else if registered then pure (Just name)
            else map _.path (resolveImport state.cache.lookup opts mode file name)
  case target of
    -- A bare quoted module in ordinary source already produced TS1035.
    -- Only a script contributes such a declaration to the ambient scope.
    _ | not script && not nested && not (isDeclaration file) && S.lexeme s n.first == "module" -> pure state
    _ | attributed && not script -> invalidAt (n.at + 2) 1551 "Import attributes are not allowed on a module augmentation."
    _ | attributed && not (contains (Pattern "*") name) ->
      map (report n.at 1550 "An ambient module declaration with import attributes must use a pattern name with an '*' character.") (publish true Nothing)
    -- Relative names in a script's ambient module are not resolution
    -- candidates, even when the file exists beside the declaration.
    Nothing | nested && relative -> publish false Nothing
    Nothing | Just _ <- Ambient.lookup name [] state.cache.registry ->
      if n.open < 0 then pure state else publish true Nothing
    Nothing | nested -> publish false Nothing
    Nothing -> invalid 2664 ("Invalid module name in augmentation, module '" <> name <> "' cannot be found.")
    _ | script && A.length (split (Pattern "*") name) > 2 ->
      invalid 5061 ("Pattern '" <> name <> "' can have at most one '*' character.")
    _ | script && relative ->
      map (report n.at 2436 "Ambient module declaration cannot specify relative module name.")
        (if contains (Pattern "*") name then publish true Nothing else pure state)
    Just path | not registered && not opts.noCheck -> do
      owner <- Lookup.canonical state.cache.lookup path
      publish true (Just owner)
    _ -> publish true Nothing
  where
  script = case location of
    AmbientDeclaration -> true
    _ -> false
  nested = case location of
    NestedAugmentation -> true
    _ -> false
  publish attach owner = do
    let children = if script then Ambient.blocks n.children else { external: List.Nil, local: n.children }
        belongs dep = Ambient.inside item dep && not (any (flip Ambient.inside dep) children.external)
        deps = List.filter belongs allDeps
        skip = opts.skipLibCheck && isDeclaration file
        pass = if skip then Declarations else Check
        checking = attach && not (script || skip || opts.noCheck)
        issue at code message = { at, site: -1, code, message }
        exportError c
          | c.from == -3 || c.from >= -1 =
              Just (issue c.first 2666 "Exports and export assignments are not permitted in module augmentations.")
          | otherwise = Nothing
        exportErrors = if checking then A.fromFoldable (List.mapMaybe exportError n.clauses) else []
        -- Illegal static imports don't register a module for resolution.
        -- An import of the same specifier by the enclosing file or an
        -- inline import type can still supply an already resolved target.
        inAugmentation d = staticDependency s d && any (\block -> Ambient.inside block d)
          (Ambient.blocks (history cursor).namespaces).external
        requireMode d = staticDependency s d && S.lexeme s (d.at - 1) == "(" || resolutionMode s d.at == "require"
        registered dep d = d.path == dep.path && not (inAugmentation d) && requireMode dep == requireMode d
        loadPart acc dep
          | not checking || not (staticDependency s dep) = dependency opts external false stack file s mode acc dep
          | otherwise =
              let invalid = issue dep.first 2667 "Imports are not permitted in module augmentations. Consider moving them to the enclosing external module."
                  next = if dep.forward then acc else acc { errors = A.snoc acc.errors invalid }
                  missing = if dep.bare then issue dep.at 2882 ("Cannot find module or type declarations for side-effect import of '" <> dep.path <> "'.")
                            else issue dep.at 2307 ("Cannot find module '" <> dep.path <> "' or its corresponding type declarations.")
              in if any (registered dep) allDeps || Map.member dep.path acc.cache.registry then
                   dependency opts external false stack file s mode next dep
                 else pure (next { errors = A.snoc next.errors missing, bindings = next.bindings <> A.concatMap unresolved dep.names })
    imported <- foldM loadPart { cache: state.cache, errors: exportErrors, bindings: [], edges: [] } deps
    let cache = imported.cache
        outer = A.concat (A.fromFoldable (Map.values cache.ambient)) <> state.bindings <> localTypes
        declared = if script || owner /= Nothing then Nothing else
                     Map.lookup (CU.drop 8 n.name) cache.registry >>= Map.findMin
        known path = case Map.lookup path cache.graph, Map.lookup path cache.seed of
          Just { info: Checked surface }, _ -> Just surface
          _, Just { info: Checked surface } -> Just surface
          _, _ -> Nothing
        -- Follow a forwarding export assignment only when both modules
        -- explicitly assign the same symbol. Named re-exports stay local.
        original path = case known path >>= Map.lookup "=" <<< _.origins of
          Just origin | Just end <- CU.lastIndexOf (Pattern "#") origin.id
            , ownerPath <- CU.take end origin.id, ownerPath /= path
            , Just other <- known ownerPath >>= Map.lookup "=" <<< _.origins
            , other.id == origin.id -> ownerPath
          _ -> path
        target = case declared of
          Just entry -> Just entry.key
          Nothing -> map original owner
        source = case declared of
          Just entry -> Just entry.value.surface
          Nothing -> target >>= known
        invalidTarget = case source of
          Just surface -> Ambient.invalidAssignment surface
          Nothing -> false
        scope = case source of
          Just surface | Map.member "=" surface.origins -> map (_ <> "#assigned") target
          _ -> target
        result = Ambient.bind scope pass (not skip && not opts.noCheck) opts.noUncheckedIndexedAccess key
          cache.shared cursor (Namespace (n { children = children.local })) outer imported.bindings imported.edges
        targetErrors = if checking && invalidTarget && not (any (\(Namespace other) -> other.name == n.name && other.at < n.at) (history cursor).namespaces) then
            [issue n.at 2671 ("Cannot augment module '" <> result.name <> "' because it resolves to a non-module entity.")]
          else []
        slot = case target of
          Just path -> "@augmentation#" <> path
          Nothing | not script -> Ambient.patternSlot result.name
          Nothing -> result.name
        -- A declared ambient module can be extended in the same graph
        -- pass. A file module is exposed again on the deferred traversal.
        own = Ambient.extendDeclared result.id cache.registry result.surface
        entries = Ambient.register slot result.id n.attributes (not (List.null children.external)) result.surface own cache.registry
        -- Rebuild from the unaugmented declaration. Old contributions
        -- might otherwise survive beside their replacements on retry.
        revised = map (\entry -> Ambient.extendDeclared entry.key entries entry.value.original) declared
        registry = case declared, revised of
          Just entry, Just surface -> Map.update (Just <<< Map.insert entry.key (entry.value { surface = surface })) result.name entries
          _, _ -> entries
        retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
        split = A.partition _.typeOnly result.globals
        ownDefs = A.foldl retain cache.shared own.definitions
        base = case revised of
          Just surface -> A.foldl retain ownDefs surface.definitions
          Nothing -> ownDefs
        installed = Ambient.install result.id result.merge base cache.fragments split.yes
        ambient = if A.null result.globals then cache.ambient else Map.insert result.id split.no cache.ambient
        scripts = case owner of
          Just path -> Script.augment path result.id key file s skip n cache.scripts
          Nothing -> cache.scripts
        -- A retained importer would skip its dependencies on retry. Mark
        -- the path to the root too, even if the augmentation is its only edge.
        deferred
          | not (Map.isEmpty cache.seed) = cache.deferred
          -- A later fragment can add exports even when a previous
          -- fragment already registered the same module name.
          | not (Map.isEmpty cache.graph)
          , Nothing <- Map.lookup slot cache.registry >>= Map.lookup result.id =
              Set.union (Set.fromFoldable stack) (Set.union cache.deferred (Map.keys cache.graph))
          | Just path <- owner, Map.member path cache.graph =
              Set.union (Set.fromFoldable stack) (Set.insert path cache.deferred)
          | Just _ <- owner = Set.union (Set.fromFoldable stack) cache.deferred
          | otherwise = cache.deferred
        updated = cache { shared = installed.defs, fragments = installed.parts, registry = registry, ambient = ambient, ambientValues = Nothing, deferred = deferred, scripts = scripts }
        errors = state.errors <> imported.errors <> targetErrors <> result.errors
    if not attach then
      -- An unresolved ambient augmentation cannot introduce a new
      -- module. A later declaration may supply the target on retry.
      let pending = if Map.isEmpty cache.seed then Set.union cache.deferred (Set.fromFoldable stack) else cache.deferred
      in pure (state { cache = cache { deferred = pending }, errors = errors })
    else if List.null children.external then pure (state { cache = updated, errors = errors })
    else do
      -- The augmentation closes over imports and private declarations
      -- of its own block, plus exports from sibling reopenings. Rebind
      -- the parent after every contributor has registered its fragment.
      let visible = case Ambient.lookup result.name [] registry of
            Just parent -> parent.public
            Nothing -> []
          private b = not (A.any (\v -> v.name == b.name && v.typeOnly == b.typeOnly) own.public)
          enclosing = localTypes <> visible <> imported.bindings <> A.filter private result.bindings
          pending = if Map.isEmpty cache.seed then Set.union deferred (Set.fromFoldable stack) else deferred
      foldM (publishAmbient opts external NestedAugmentation stack file key s mode cursor allDeps enclosing)
        (state { cache = updated { deferred = pending }, errors = errors }) children.external

type Referenced = { cache :: Cache, errors :: Array Diagnostic, directives :: Array Reference }

-- Reference directives participate in the file graph without introducing
-- imports or causing a script to become an external module.
reference :: Options -> Boolean -> Array String -> String -> String -> Referenced -> Reference -> Effect Referenced
reference opts external stack parent owner state ref = do
  let types = ref.kind == "types"
      keep name = if opts.declaration && ref.preserve then
                    state { directives = A.snoc state.directives (ref { name = name }) }
                  else state
      report code message =
        pure (state { errors = A.snoc state.errors { at: ref.at, site: -1, code, message } })
  case ref.kind of
    "invalid" -> report 1084 "Invalid 'reference' directive syntax."
    "lib" -> pure (keep ref.name)
    _ -> do
      path <- if types then resolveTypes state.cache.lookup opts parent ref.name else resolvePathReference parent ref.name
      case path of
        Nothing | types -> report 2688 ("Cannot find type definition file for '" <> ref.name <> "'.")
        Nothing -> report 6053 ("File '" <> ref.name <> "' not found.")
        Just file -> do
          key <- Lookup.canonical state.cache.lookup file
          let updated = keep (if types then ref.name else key)
          if key == owner then report 1006 "A file cannot have a reference to itself."
          else if A.elem key stack then pure updated
          else if A.length stack >= 128 then report 90002 "Module nesting limit exceeded."
          else do
            cache <- load opts (external || types) stack state.cache file
            pure (updated { cache = cache })

assignmentErrors :: S.Stream -> Mode -> Boolean -> List.List Dependency -> History -> Array Binding -> Surface -> Array Diagnostic
assignmentErrors s mode staticDeps deps h bindings surface =
  let global at = { at, site: -1, code: 1314, message: "Global module exports may only appear in module files." }
      script = not staticDeps && List.null h.meta && List.null h.exports && List.null h.clauses
      globals = if script then map global (A.fromFoldable h.globals) else []
      imports = if h.declarationFile || mode /= Bundler then [] else
        A.mapMaybe (\d -> if A.any (\spec -> spec.source == "=" && not spec.typeOnly) d.names &&
            S.lexeme s d.first /= "declare" && S.lexeme s (d.first + 1) /= "declare" then
          Just { at: d.first, site: -1, code: 1202, message: "Import assignment cannot be used when targeting ECMAScript modules." }
          else Nothing) (A.fromFoldable deps)
      exports = case List.reverse (List.filter (\c -> c.from == -3) h.clauses) of
        List.Nil -> []
        clauses@(List.Cons first rest) ->
          let visible b = not b.typeOnly && any (\item -> Exposed.value item && b.name == item.name) h.exports
              conflict c = c.from /= -3 && A.any (not <<< _.typeOnly) c.names
              -- An assigned namespace may expose values alongside type
              -- exports, but cannot provide a second type namespace.
              shadowed = case Map.lookup "=" surface.origins of
                Just origin -> not (A.null origin.members) && not (List.null h.exports)
                Nothing -> false
              mixed = A.any visible bindings || any conflict h.clauses || shadowed
              problem at code message = { at, site: -1, code, message }
              issue clause =
                let duplicate = case clause.names of
                      [spec] | not (List.null rest) ->
                        let pos = if spec.source == "=" || S.lexeme s (spec.at + 1) == "." then clause.first else spec.at
                        in [problem pos 2300 "Duplicate identifier 'export='."]
                      _ -> []
                in duplicate <> if h.declarationFile || mode == NodeRequire then [] else
                     [problem clause.first 1203 "Export assignment cannot be used when targeting ECMAScript modules."]
          in (if mixed then [problem first.first 2309 "An export assignment cannot be used in a module with other exported elements."] else [])
             <> A.concatMap issue (A.fromFoldable clauses)
  in globals <> imports <> exports

-- Inline import types and dynamic calls both record dependencies.
-- The value form always uses import resolution in Node modes, even
-- inside a CommonJS file, and never makes a script a module by itself.
dynamicImport :: S.Stream -> Dependency -> Boolean
dynamicImport s dep = dep.forward && S.lexeme s dep.first == "import" && any (not <<< _.typeOnly) dep.names

dependency :: Options -> Boolean -> Boolean -> Array String -> String -> S.Stream -> Mode -> Imports -> Dependency -> Effect Imports
dependency _ _ _ _ _ _ _ state _ | retryWorker state.cache = pure state
dependency opts external canDelay stack parent s format state dep = do
  let dynamic = dynamicImport s dep
      inlineType = not dynamic && dep.forward && S.lexeme s dep.first == "import"
      attribute
        | dynamic = if format == Bundler then "" else "import"
        | not inlineType && S.lexeme s (dep.at - 1) == "(" = "require"
        | otherwise = resolutionMode s dep.at
      attributed = not dynamic && not inlineType && hasAttributes s dep.at dep.last
      typeOnly = inlineType || typePhase s (dep.first + 1)
      mode = case attribute of
        "require" -> NodeRequire
        "import" | format /= Bundler -> NodeImport
        _ -> format
  resultPath <- resolveImport state.cache.lookup opts mode parent dep.path
  let path = resultPath.path
      checking = not opts.noCheck || (opts.declaration && not opts.noEmit)
      report cache code message =
        pure (state { cache = cache, errors = A.snoc state.errors { at: dep.at, site: -1, code, message }
                    , bindings = state.bindings <> A.concatMap unresolved dep.names })
  extension <- if checking && mode == NodeImport && path == Nothing then missingExtension parent dep.path else pure Nothing
  let fromAmbient surface =
        let refs = link s (mode /= Bundler) Nothing dep surface
            star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            edge = { key: "@module#" <> dep.path, dep, surface, star }
        in state { bindings = state.bindings <> refs.bindings, errors = state.errors <> refs.errors
                 , edges = A.snoc state.edges edge }
      ambient _ = Ambient.lookup dep.path (if attributed then attributes s dep.at else []) state.cache.registry
  loaded <- case path of
    Nothing | not checking -> pure state
    _ | checking, Nothing <- path, Just surface <- ambient unit -> pure (fromAmbient surface)
    Just file | checking, isJavaScript file, Just surface <- ambient unit -> pure (fromAmbient surface)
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
            -- An active importer enters this set together with all of
            -- its callers. Another edge on that frame adds no ancestors.
            mark cache = case A.head stack of
              Just caller | Set.member caller cache.deferred -> cache
              _ -> cache { deferred = Set.union cache.deferred (Set.fromFoldable stack) }
        loaded <- case Map.lookup key state.cache.graph of
          _ | cycle -> pure state.cache
          -- The target already discovered all its dependencies. Propagate
          -- its deferred status to this root, but keep scanning every edge.
          Just { info: Delayed } | canDelay -> pure state.cache
          Just { info: Delayed, output } ->
            -- Demand during discovery. Re-enter as a dependency so a
            -- second import always finds a fully bound module.
            let known = state.cache
            in loadUsing known.graph opts false stack (known { graph = Map.delete key known.graph }) output.file
          Just _ -> pure state.cache
          Nothing ->
            -- Package imports enter at the real path. Relative imports
            -- inside a package retain their lexical parent, even when
            -- an intermediate directory is itself a symlink.
            let packageEntry = isExternal dep.path file
            in load opts (external || packageEntry) stack state.cache (if packageEntry then key else file)
        let pending = if waiting || Set.member key loaded.deferred then mark loaded else loaded
            cache = if waiting then
                      let chain = A.cons key (A.takeWhile (_ /= key) stack)
                      in if A.all isDeclaration chain then pending
                         else pending { cycles = Set.union pending.cycles (Set.fromFoldable chain) }
                    else pending
            available = if cycle then cache.seed else cache.graph
        case Map.lookup key available of
          _ | waiting -> pure (state { cache = cache, edges = A.snoc state.edges { key, dep, surface: empty, star: false } })
          _ | cycle && dep.bare -> pure (state { cache = cache })
          Just { info: Script } | checking && not dep.bare -> report cache 2306 ("File '" <> key <> "' is not a module.")
          Just { info: Checked surface } | not checking && not opts.noEmit && exportsEnum surface ->
            let refs = link s false (Just key) dep surface
                star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            in pure (state { cache = cache, bindings = state.bindings <> refs.bindings
                           , edges = A.snoc state.edges { key, dep, surface, star } })
          Just { info: Checked surface } | checking -> do
            -- An ES namespace import of a CommonJS export assignment sees
            -- the interoperability wrapper, not the assigned object itself.
            let needsFormat
                  | Map.member "=" surface.origins = mode == NodeImport && not dep.forward && A.any (\n -> n.source == "*") dep.names
                  | otherwise = A.any (\n -> n.source == "default") dep.names
            commonJs <- if needsFormat then commonJsDeclaration cache.lookup mode key else pure false
            -- An export assignment can be declared using an alias of a
            -- mapped object. Resolve its value before looking up named
            -- imports, leaving the published identity and type facets intact.
            let materialize b
                  | b.name == "=" && not b.typeOnly, TObject fields <- resolve cache.shared b.ty =
                      b { ty = TObject fields }
                  | otherwise = b
                linked = if Map.member "=" surface.origins then surface { public = map materialize surface.public } else surface
                refs = link s commonJs (Just key) dep linked
                star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            pure { cache, errors: state.errors <> refs.errors, bindings: state.bindings <> refs.bindings
                 , edges: A.snoc state.edges { key, dep, surface, star } }
          _ -> pure (state { cache = cache })
  let add at code message = loaded { errors = A.snoc loaded.errors { at, site: -1, code, message } }
      ts = if CU.takeRight 3 dep.path == ".ts" then ".ts" else CU.takeRight 4 dep.path
  result <- case path of
    _ | not checking -> pure loaded
    _ | attributed && not typeOnly && S.lexeme s (dep.at + 1) == "with" &&
        (opts.moduleKind == "node16" || format == NodeRequire || attribute /= "") ->
      if opts.moduleKind == "node16" then pure (add (dep.at + 1) 2823 "Import attributes are only supported when the '--module' option is set to 'esnext', 'node18', 'node20', 'nodenext', or 'preserve'.")
      else if format == NodeRequire then pure (add (dep.at + 1) 2856 "Import attributes are not allowed on statements that compile to CommonJS 'require' calls.")
      else pure (add (dep.at + 1) 1454 "`resolution-mode` can only be set for type-only imports.")
    Just file | not resultPath.configured && not typeOnly && isDeclaration dep.path && not (isJavaScript file) ->
      pure (add dep.at 2846 ("A declaration file cannot be imported without 'import type'. Did you mean to import an implementation file '" <> javascriptName dep.path <> "' instead?"))
    Just file | not resultPath.configured && not typeOnly && A.elem ts [".ts", ".mts", ".cts"] && not (isJavaScript file) ->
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
    in pure (result { errors = A.snoc result.errors { at: dep.at, site: -1, code: 6137, message } })
  else pure result
