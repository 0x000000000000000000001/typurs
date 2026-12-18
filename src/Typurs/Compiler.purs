module Typurs.Compiler (compile) where

import Prelude
import Data.Array as A
import Data.Foldable (all, any, find, foldM, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.Maybe (Maybe(..), fromMaybe)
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
import Typurs.Checker (Pass(..), Binding, checker, signatureNames)
import Typurs.Namespaces as Namespaces
import Typurs.Check.Types (Definition(..), Definitions, enumName, hiddenDeclaration, sameType)
import Typurs.Cycles as Cycles
import Typurs.CommentDirectives as Comments
import Typurs.Declarations (declarationsFor)
import Typurs.Demand as Demand
import Typurs.Directives (Reference, references, resolvePathReference, resolveTypes)
import Typurs.Emit (emit)
import Typurs.Exports as Exports
import Typurs.Graph as Graph
import Typurs.ImportConflicts as ImportConflicts
import Typurs.Modules (Surface, Edge, emptySurface, expose, link, linkWith, linkWithIndex, BindingIndex, bindingIndex, unresolved, withLocals)
import Typurs.ModuleResolution (resolveImport, javascriptName, isDeclaration, isJavaScript, isExternal, fileMode, commonJsDeclaration, missingExtension)
import Typurs.Package (Mode(..))
import Typurs.Parser.Modules (attributes, hasAttributes, resolutionMode, typePhase)
import Typurs.Options (Options)
import Typurs.Parallel (Batch, Output, Task, parExplore, parTraverse, parallelism, traceWorkers, tryParallel, clearResolutions)
import Typurs.Parser (parse, parseWithEnums)
import Typurs.Parser.Cursor (AttributeConstraint, Cursor(..), Dependency, History, Namespace(..), Parsed, history, staticDependency, stream)
import Typurs.RegExp as RegExp
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Expr(..), Stmt(..), Type(..))
import Typurs.System as IO
import Typurs.Lookup as Lookup

-- A package source can supply bindings even when it must never be emitted.
data ModuleInfo = Invalid | SyntaxFailure | Script | Delayed | Checked Surface BindingIndex
type Syntax = Parsed (Array Stmt)
type Graph = Map.Map String { path :: String, output :: Output, info :: ModuleInfo, syntax :: Maybe Syntax }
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
type AmbientDelta =
  { slot :: String
  , id :: String
  , attributes :: Array AttributeConstraint
  , nested :: Boolean
  , original :: Surface
  }

type Cache = { lookup :: Lookup.Cache, parsed :: Map.Map String Input, graph :: Graph, remaining :: Int, prepared :: Int, registry :: Ambient.Registry, routes :: Ambient.Routes, fragments :: Ambient.Fragments, ambient :: Map.Map String (Array Binding), scripts :: Script.State, ambientValues :: Maybe (Array Binding), umd :: Umd.Registry, shared :: Definitions, deferred :: Set.Set String, invalidated :: Graph, seed :: Graph, cycles :: Set.Set String, inference :: Cycles.Graph, problems :: Cycles.Problems, block :: Set.Set String, trackDelta :: Boolean, sharedDelta :: List.List (Tuple String Definition), ambientDelta :: List.List AmbientDelta, deltaOverflow :: Boolean, skipRef :: Set.Set String, plans :: Map.Map String Demand.ModulePlan }

start :: Lookup.Cache -> Int -> Cache
start lookup remaining = { lookup, parsed: Map.empty, graph: Map.empty, remaining, prepared: 0, registry: Map.empty, routes: Ambient.emptyRoutes, fragments: Map.empty, ambient: Map.empty, scripts: Script.empty, ambientValues: Nothing, umd: Map.empty, shared: Map.empty, deferred: Set.empty, invalidated: Map.empty, seed: Map.empty, cycles: Set.empty, inference: Map.empty, problems: Map.empty, block: Set.empty, trackDelta: false, sharedDelta: List.Nil, ambientDelta: List.Nil, deltaOverflow: false, skipRef: Set.empty, plans: Map.empty }

-- Tail-recursive Effect fold over arrays to avoid deep bind stacks on large graphs.
foldEffect :: forall a b. (b -> a -> Effect b) -> b -> Array a -> Effect b
foldEffect f init xs = go 0 init
  where
  go i acc = case A.index xs i of
    Nothing -> pure acc
    Just x -> do
      next <- f acc x
      go (i + 1) next

traverseEffect :: forall a b. (a -> Effect b) -> Array a -> Effect (Array b)
traverseEffect f xs = map (A.fromFoldable <<< List.reverse) (go 0 List.Nil)
  where
  go i acc = case A.index xs i of
    Nothing -> pure acc
    Just x -> do
      y <- f x
      go (i + 1) (List.Cons y acc)
-- A new global invalidates all files already visited. Keep the persistent
-- graph at that point and materialize its keys just once after discovery.
-- The graph grows monotonically except when demanding a delayed root.
-- Those roots are already explicitly deferred by the path to their caller.
isDeferred :: String -> Cache -> Boolean
isDeferred key cache = Set.member key cache.deferred || Map.member key cache.invalidated

-- A stack is a short path in a potentially large graph. Insert the path
-- into the existing tree without rebuilding all unrelated entries.
deferPath :: Array String -> Set.Set String -> Set.Set String
deferPath stack keys = A.foldl (flip Set.insert) keys stack

type Imports = { cache :: Cache, errors :: Array Diagnostic, bindings :: Array Binding, edges :: Array Edge }

-- Resolve edges in order. Only the graph and its type environment can be
-- observed by the next dependency. Accumulate the immutable output chunks
-- separately so a wide import list never copies all its previous bindings.
collectImports :: (Imports -> Dependency -> Effect Imports) -> Cache -> Array Diagnostic -> List.List Dependency -> Effect Imports
collectImports visit initial issues deps =
  let emptyImports cache = { cache, errors: [], bindings: [], edges: [] }
      add :: forall a. Array a -> List.List (Array a) -> List.List (Array a)
      add xs acc = if A.null xs then acc else List.Cons xs acc
      flatten :: forall a. List.List (Array a) -> Array a
      flatten List.Nil = []
      flatten (List.Cons xs List.Nil) = xs
      flatten many = A.concat (A.fromFoldable (List.reverse many))
      step acc dep = do
        part <- visit (emptyImports acc.cache) dep
        pure { cache: part.cache, bindings: add part.bindings acc.bindings
             , edges: add part.edges acc.edges, errors: add part.errors acc.errors }
  in case deps of
    List.Nil -> pure { cache: initial, errors: issues, bindings: [], edges: [] }
    List.Cons dep List.Nil -> visit { cache: initial, errors: issues, bindings: [], edges: [] } dep
    _ -> do
      parts <- foldM step { cache: initial, errors: add issues List.Nil, bindings: List.Nil, edges: List.Nil } deps
      pure { cache: parts.cache, errors: flatten parts.errors, bindings: flatten parts.bindings, edges: flatten parts.edges }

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

-- An incomplete expression or property name at EOF points at the
-- preceding token's end, even when trailing trivia spans several lines.
syntaxOffset :: S.Stream -> Diagnostic -> Diagnostic
syntaxOffset s d
  | d.at > 0 && d.at == S.count s && (d.code == 1003 || d.code == 1109) = d { at = S.end s (d.at - 1) }
  -- In expression context the right angle consumes the leading '='
  -- of an adjacent compound token. Its remainder starts the bad operand.
  | d.code == 1109, d.at > 0, S.lexeme s (d.at - 1) == ">"
  , pos <- S.start s d.at, S.end s (d.at - 1) == pos
  , S.end s d.at > pos + 1, S.unitAt s pos == '=' = d { at = pos + 1 }
  | otherwise = atOffset s d

ordered :: Array Diagnostic -> Array Diagnostic
ordered diagnostics
  | A.length diagnostics < 2 = diagnostics
  | otherwise = A.sortBy (\a b -> compare a.at b.at <> compare a.code b.code) diagnostics

-- Keep internal graph keys compact, and restore canonical paths sorted in
-- deterministic path order at the compiler output boundary.
keyedOutputs :: Graph -> Batch
keyedOutputs graph = map (\(Tuple key r) -> { key, output: r.output }) (Map.toUnfoldable graph)

outputs :: Graph -> Batch
outputs graph = A.sortBy (\a b -> compare a.key b.key) (map (\(Tuple _ r) -> { key: r.path, output: r.output }) (Map.toUnfoldable graph))

withPaths :: Graph -> Batch -> Batch
withPaths graph batch = A.sortBy (\a b -> compare a.key b.key) (map restore batch)
  where
  restore r = case Map.lookup r.key graph of
    Just entry -> r { key = entry.path }
    Nothing -> r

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

type DiscoveredNode =
  { key :: String
  , file :: String
  , external :: Boolean
  , declaration :: Boolean
  , contributor :: Boolean
  , pureAmbient :: Boolean
  , pureRefBarrel :: Boolean
  , pureUmd :: Boolean
  , cleanSyntax :: Boolean
  , ambientNames :: Array String
  , augTargets :: Array String
  , reexports :: Boolean
  , deps :: Array String
  , edges :: Array Demand.EdgeInfo
  }

type Discovery =
  { nodes :: Map.Map String DiscoveredNode
  , order :: Array String
  , parsed :: Map.Map String Input
  , lookup :: Lookup.Cache
  }

-- Discover and parse the reachable dependency graph once before checking.
-- Workers pull files from a barrier-free concurrent worklist, each with its
-- own forked lookup table for lock-free caching, then a deterministic BFS
-- assigns canonical module IDs and topological discovery order on the main thread.
discoverReachable :: Options -> Lookup.Cache -> String -> Array String -> Effect Discovery
discoverReachable opts initialLookup owner files = do
  let enqueueType acc name = do
        res <- resolveTypes initialLookup opts owner name
        pure (case res of
          Just file -> A.snoc acc { file, external: true }
          Nothing -> acc)
  typeSeeds <- foldEffect enqueueType [] opts.typePackages
  let rawFrontier = typeSeeds <> map (\file -> { file, external: false }) files
      prepSeed item = do
        path <- Lookup.canonical initialLookup item.file
        pure { path, file: item.file, external: item.external }
  initialSeeds <- traverseEffect prepSeed rawFrontier
  snap <- Lookup.freeze initialLookup
  let nextOf r = map (\t -> { path: t.depPath, file: t.nextFile, external: t.nextExternal }) r.targets
      mergeLookups wls = void (foldEffect (\_ wl -> Lookup.mergeInto snap wl) unit wls)
  rawResults <- parExplore (Lookup.fork snap) _.path inspectOne nextOf mergeLookups initialSeeds
  let rawByPath = A.foldl (\m r -> Map.insert r.path r m) Map.empty rawResults
      initState = { nodes: Map.empty, order: List.Nil, parsed: Map.empty, seen: Set.empty }
  final <- walkBfs snap rawByPath initState (map _.path initialSeeds)
  frozen <- Lookup.freeze snap
  pure { nodes: final.nodes, order: A.fromFoldable (List.reverse final.order), parsed: final.parsed, lookup: frozen }
  where
  hasNestedGlobal (Namespace n) = n.name == "@global" || any hasNestedGlobal n.children
  isEmptyBlock (Block []) = true
  isEmptyBlock _ = false
  isRelativeSpec name = name == "." || name == ".." ||
    A.any (\prefix -> CU.take (CU.length prefix) name == prefix) ["./", "../", ".\\", "..\\", "/"]
  inspectOne workerLookup item = do
    let declarationFile = isDeclaration item.file
        emitFile = not opts.noEmit && not declarationFile && not item.external
    input <- readInput Map.empty Map.empty "" item.file declarationFile emitFile (allowDefer opts)
    case input of
      Source first -> do
        let s = stream first.rest
            h = history first.rest
        mode <- fileMode workerLookup opts.moduleKind item.path
        let spaces = Ambient.blocks h.namespaces
            allDeps = List.reverse h.imports
            ownDeps = if List.null spaces.external then allDeps
                      else List.filter (\d -> not (any (flip Ambient.inside d) spaces.external)) allDeps
            privateModule = List.null h.exports && List.null h.clauses
            staticDeps = any (staticDependency s) ownDeps
            ambientScript = declarationFile && privateModule && not staticDeps && CU.takeRight 5 item.path == ".d.ts"
            moduleFile = not declarationFile && (implicitModule opts mode item.file || not (List.null h.meta))
            isScript = not moduleFile && privateModule && not staticDeps && (not declarationFile || ambientScript)
            hasGlobal = any (\(Namespace n) -> n.name == "@global") spaces.local
            hasAnyGlobal = any hasNestedGlobal spaces.local || any hasNestedGlobal spaces.external
            hasUmd = declarationFile && not privateModule && not (List.null h.globals)
            contributor = isScript || hasGlobal || not (List.null spaces.external) || hasUmd
            reexports = not (List.null h.clauses)
            cleanSyntax = S.issueCode s == 0 && h.problem.code == 0
            externalNames = map (\(Namespace n) -> CU.drop 8 n.name) (A.fromFoldable spaces.external)
            allNonRelative = A.all (not <<< isRelativeSpec) externalNames
            resolveRef acc ref
              | ref.kind == "invalid" = pure (acc { ok = false })
              | ref.kind == "lib" = pure acc
              | otherwise = do
                  let types = ref.kind == "types"
                  res <- if types then resolveTypes workerLookup opts item.file ref.name else resolvePathReference item.file ref.name
                  case res of
                    Nothing -> pure (acc { ok = false })
                    Just targetFile -> do
                      depPath <- Lookup.canonical workerLookup targetFile
                      pure (acc { targets = List.Cons { depPath, nextFile: targetFile, nextExternal: item.external || types } acc.targets })
            resolveDep acc dep = do
              let dynamic = dynamicImport s dep
                  inlineType = not dynamic && dep.forward && S.lexeme s dep.first == "import"
                  attribute
                    | dynamic = if mode == Bundler then "" else "import"
                    | not inlineType && S.lexeme s (dep.at - 1) == "(" = "require"
                    | otherwise = resolutionMode s dep.at
                  depMode = case attribute of
                    "require" -> NodeRequire
                    "import" | mode /= Bundler -> NodeImport
                    _ -> mode
                  star = dep.forward && S.lexeme s dep.first == "export" && A.any (\sp -> sp.local == "*") dep.names
                  specNames = map (\sp -> { at: sp.at, source: sp.source, local: sp.local }) dep.names
              res <- resolveImport workerLookup opts depMode item.file dep.path
              case res.path of
                Just targetFile | not (isJavaScript targetFile) -> do
                  depPath <- Lookup.canonical workerLookup targetFile
                  let packageEntry = isExternal dep.path targetFile
                      nextFile = if packageEntry then depPath else targetFile
                      edge = { depAt: dep.at, targetPath: Just depPath, spec: dep.path, bare: dep.bare, forward: dep.forward, star, names: specNames }
                  pure { targets: List.Cons { depPath, nextFile, nextExternal: item.external || packageEntry } acc.targets
                       , edges: List.Cons edge acc.edges }
                _ ->
                  let edge = { depAt: dep.at, targetPath: Nothing, spec: dep.path, bare: dep.bare, forward: dep.forward, star, names: specNames }
                  in pure (acc { edges = List.Cons edge acc.edges })
            resolveAug acc (Namespace n)
              | isScript = pure acc
              | otherwise = do
                  let augName = CU.drop 8 n.name
                  res <- resolveImport workerLookup opts mode item.file augName
                  case res.path of
                    Just targetFile | not (isJavaScript targetFile) -> do
                      depPath <- Lookup.canonical workerLookup targetFile
                      pure (List.Cons depPath acc)
                    _ -> pure acc
        afterRefs <- foldEffect resolveRef { targets: List.Nil, ok: true } (references s)
        afterDeps <- foldM resolveDep { targets: afterRefs.targets, edges: List.Nil } allDeps
        augPaths <- if List.null spaces.external || isScript then pure List.Nil
                    else foldM resolveAug List.Nil spaces.external
        let cleanRefs = cleanSyntax && afterRefs.ok
            emptyBody = A.all isEmptyBlock first.node
            pureAmbient = declarationFile && item.external && cleanRefs && isScript
              && not (List.null spaces.external) && allNonRelative
              && not hasAnyGlobal && not hasUmd && emptyBody && List.null spaces.local
            pureRefBarrel = declarationFile && item.external && cleanRefs && isScript
              && List.null spaces.external && not hasAnyGlobal && not hasUmd
              && emptyBody && List.null spaces.local
            pureUmd = declarationFile && item.external && cleanRefs && hasUmd
              && not isScript && not hasAnyGlobal && List.null spaces.external
        pure { path: item.path, file: item.file, external: item.external, declaration: declarationFile
             , contributor, pureAmbient, pureRefBarrel, pureUmd, cleanSyntax: cleanRefs
             , ambientNames: externalNames
             , augPaths: A.fromFoldable (List.reverse augPaths)
             , reexports, input
             , targets: A.fromFoldable (List.reverse afterDeps.targets)
             , rawEdges: A.fromFoldable (List.reverse afterDeps.edges) }
      _ ->
        pure { path: item.path, file: item.file, external: item.external, declaration: declarationFile
             , contributor: false, pureAmbient: false, pureRefBarrel: false, pureUmd: false, cleanSyntax: false
             , ambientNames: [], augPaths: [], reexports: false, input, targets: [], rawEdges: [] }
  walkBfs lookup rawByPath st frontier
    | A.null frontier = pure st
    | otherwise = do
        let pick acc p =
              if Set.member p acc.seen then acc
              else case Map.lookup p rawByPath of
                Just r -> { seen: Set.insert p acc.seen, batch: List.Cons r acc.batch }
                Nothing -> acc
            picked = A.foldl pick { seen: st.seen, batch: List.Nil } frontier
            batch = A.fromFoldable (List.reverse picked.batch)
        if A.null batch then pure st
        else do
          merged <- foldEffect (commit lookup) { nodes: st.nodes, order: st.order, parsed: st.parsed, queued: picked.seen, next: List.Nil } batch
          walkBfs lookup rawByPath { nodes: merged.nodes, order: merged.order, parsed: merged.parsed, seen: picked.seen }
            (A.fromFoldable (List.reverse merged.next))
    where
    commit lkp acc r = do
      key <- Lookup.moduleId lkp r.path
      let addTarget tAcc t = do
            depKey <- Lookup.moduleId lkp t.depPath
            if depKey == key then pure tAcc
            else if Set.member t.depPath tAcc.queued then
              pure (tAcc { deps = List.Cons depKey tAcc.deps })
            else pure { deps: List.Cons depKey tAcc.deps
                      , queued: Set.insert t.depPath tAcc.queued
                      , next: List.Cons t.depPath tAcc.next }
      resolved <- foldEffect addTarget { deps: List.Nil, queued: acc.queued, next: acc.next } r.targets
      edges <- traverseEffect (\e -> case e.targetPath of
        Just dp -> do
          dk <- Lookup.moduleId lkp dp
          pure { depAt: e.depAt, target: Just dk, spec: e.spec, bare: e.bare, forward: e.forward, star: e.star, names: e.names }
        Nothing ->
          pure { depAt: e.depAt, target: Nothing, spec: e.spec, bare: e.bare, forward: e.forward, star: e.star, names: e.names }) r.rawEdges
      augTargets <- traverseEffect (Lookup.moduleId lkp) r.augPaths
      let node = { key, file: r.file, external: r.external, declaration: r.declaration
                 , contributor: r.contributor, pureAmbient: r.pureAmbient, pureRefBarrel: r.pureRefBarrel
                 , pureUmd: r.pureUmd, cleanSyntax: r.cleanSyntax, ambientNames: r.ambientNames, augTargets
                 , reexports: r.reexports, deps: A.fromFoldable (List.reverse resolved.deps), edges }
      pure { nodes: Map.insert key node acc.nodes
           , order: List.Cons key acc.order
           , parsed: Map.insert key r.input acc.parsed
           , queued: resolved.queued
           , next: resolved.next }

isCleanParallel :: Boolean -> Cache -> String -> Cache -> Boolean
isCleanParallel requireNoDeferred base key after =
  Map.size after.graph == Map.size base.graph + 1
    && Map.member key after.graph
    && not after.deltaOverflow
    && Map.isEmpty after.invalidated
    && Set.isEmpty after.cycles
    && (not requireNoDeferred || Set.size after.deferred == Set.size base.deferred)
    && Map.size after.ambient == Map.size base.ambient
    && Map.size after.registry == Map.size base.registry
    && Map.size after.umd == Map.size base.umd
    && Map.size after.fragments == Map.size base.fragments
    && Map.size after.scripts.comments == Map.size base.scripts.comments
    && Map.size after.scripts.sites == Map.size base.scripts.sites
    && Map.size after.scripts.targets == Map.size base.scripts.targets
    && Map.size after.scripts.exports == Map.size base.scripts.exports
    && Map.size after.scripts.members == Map.size base.scripts.members
    && Map.size after.scripts.correlations == Map.size base.scripts.correlations
    && Map.size after.inference == Map.size base.inference

-- Evaluate a batch of independent modules against an immutable Cache snapshot
-- in parallel, merging entries and shared definitions in deterministic order.
-- Returns Nothing if any module observed a non-local side effect.
loadBatchParallel :: Boolean -> Options -> Cache -> Array DiscoveredNode -> Effect (Maybe Cache)
loadBatchParallel requireNoDeferred opts c nodes = do
  let base = c { trackDelta = true, sharedDelta = List.Nil, ambientDelta = List.Nil, deltaOverflow = false }
  results <- parTraverse (\n -> load opts n.external [] base n.file) nodes
  let pairs = A.zipWith Tuple nodes results
      allClean = A.all (\(Tuple n res) -> isCleanParallel requireNoDeferred base n.key res) pairs
  if not allClean then pure Nothing
  else
    let mergeOne acc (Tuple n res) =
          let graph' = case Map.lookup n.key res.graph of
                Just entry -> Map.insert n.key entry acc.graph
                Nothing -> acc.graph
              addDef m (Tuple k v) = Map.insert k v m
              shared' = foldl addDef acc.shared (List.reverse res.sharedDelta)
          in { graph: graph', shared: shared' }
        merged = A.foldl mergeOne { graph: c.graph, shared: c.shared } pairs
    in pure (Just (c { graph = merged.graph, shared = merged.shared, trackDelta = false, sharedDelta = List.Nil, ambientDelta = List.Nil, deltaOverflow = false }))

isCleanAmbient :: Cache -> String -> Cache -> Boolean
isCleanAmbient base key after =
  Map.size after.graph == Map.size base.graph + 1
    && Map.member key after.graph
    && not after.deltaOverflow
    && Set.isEmpty after.cycles
    && Map.size after.ambient == Map.size base.ambient
    && Map.size after.umd == Map.size base.umd
    && Map.size after.fragments == Map.size base.fragments
    && Map.size after.scripts.comments == Map.size base.scripts.comments
    && Map.size after.scripts.sites == Map.size base.scripts.sites
    && Map.size after.scripts.targets == Map.size base.scripts.targets
    && Map.size after.scripts.exports == Map.size base.scripts.exports
    && Map.size after.scripts.members == Map.size base.scripts.members
    && Map.size after.scripts.correlations == Map.size base.scripts.correlations
    && Map.size after.inference == Map.size base.inference

-- Evaluate a batch of independent pure ambient module declaration files
-- against an immutable Cache snapshot in parallel, merging registry entries
-- and qualified definitions in deterministic order.
loadAmbientParallel :: Options -> Cache -> Array DiscoveredNode -> Effect (Maybe Cache)
loadAmbientParallel opts c nodes = do
  let batchSkip = Set.union c.skipRef (Set.fromFoldable (map _.key nodes))
      base = c { trackDelta = true, sharedDelta = List.Nil, ambientDelta = List.Nil, deltaOverflow = false, skipRef = batchSkip }
  results <- parTraverse (\n -> load opts n.external [] base n.file) nodes
  let pairs = A.zipWith Tuple nodes results
      allClean = A.all (\(Tuple n res) -> isCleanAmbient base n.key res) pairs
  if not allClean then pure Nothing
  else
    let retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
        applyAmb acc item =
          let own = Ambient.extendDeclared item.id acc.registry item.original
              entries = Ambient.register item.slot item.id item.attributes item.nested item.original own acc.registry
              ownDefs = A.foldl retain acc.shared own.definitions
              reopened = Ambient.reopened item.slot item.attributes entries
              shared' = case reopened of
                Just surface -> A.foldl retain ownDefs surface.definitions
                Nothing -> ownDefs
          in { registry: entries, shared: shared' }
        mergeOne acc (Tuple n res) =
          let graph' = case Map.lookup n.key res.graph of
                Just entry -> Map.insert n.key entry acc.graph
                Nothing -> acc.graph
              addDef m (Tuple k v) = Map.insert k v m
              shared0 = foldl addDef acc.shared (List.reverse res.sharedDelta)
              amb = foldl applyAmb { registry: acc.registry, shared: shared0 } (List.reverse res.ambientDelta)
          in { graph: graph', registry: amb.registry, shared: amb.shared }
        merged = A.foldl mergeOne { graph: c.graph, registry: c.registry, shared: c.shared } pairs
    in pure (Just (c { graph = merged.graph, registry = merged.registry, shared = merged.shared, ambientValues = Nothing
                     , trackDelta = false, sharedDelta = List.Nil, ambientDelta = List.Nil, deltaOverflow = false }))

surfaceChanged :: Graph -> Graph -> String -> Boolean
surfaceChanged before after key = case Map.lookup key before, Map.lookup key after of
  Just { info: Checked x _ }, Just { info: Checked y _ } -> not (Cycles.same x y)
  Just { info: Script }, Just { info: Script } -> false
  _, _ -> true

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
            pure (cache { graph = Map.insert ("@types:" <> name) { path: "@types:" <> name, output, info: Invalid, syntax: Nothing } cache.graph })
  lookup <- Lookup.create
  let useSchedule = not opts.noCheck && (not (A.null opts.typePackages) || A.length files > 1 || (opts.skipLibCheck && opts.configFile /= ""))
  discovery <- if useSchedule then discoverReachable opts lookup owner files
               else pure { nodes: Map.empty, order: [], parsed: Map.empty, lookup }
  let useDemand = opts.skipLibCheck && not opts.noCheck && not (Map.isEmpty discovery.nodes)
  rootKeys <- if useDemand then do
    let keyOf acc file = do
          p <- Lookup.canonical discovery.lookup file
          k <- Lookup.moduleId discovery.lookup p
          pure (A.snoc acc k)
    foldEffect keyOf [] files
  else pure []
  let demandNodes = if not useDemand then Map.empty else
        map (\n ->
          let parsedParts = case Map.lookup n.key discovery.parsed of
                Just (Source tree) -> { statements: tree.node, history: Just (history tree.rest) }
                _ -> { statements: [], history: Nothing }
          in { key: n.key, external: n.external, declaration: n.declaration
             , contributor: n.contributor, pureAmbient: n.pureAmbient, pureRefBarrel: n.pureRefBarrel
             , cleanSyntax: n.cleanSyntax, ambientNames: n.ambientNames, augTargets: n.augTargets
             , edges: n.edges, statements: parsedParts.statements, history: parsedParts.history }) discovery.nodes
      demand = if useDemand then Just (Demand.analyze demandNodes rootKeys) else Nothing
      allExtDeclKeys = foldlWithIndex (\k acc n ->
        if n.external && n.declaration then Set.insert k acc else acc) Set.empty discovery.nodes
      baseSkipRef = case demand of
        Just dm -> Set.union dm.skippedAmbient (Set.difference allExtDeclKeys dm.active)
        Nothing -> Set.empty
      lookupNode k = Map.lookup k discovery.nodes
      depsOf k = case lookupNode k of
        Just n -> n.deps
        Nothing -> []
      planDepsOf k = case demand, lookupNode k of
        Just dm, Just n -> case Map.lookup k dm.plans of
          Just pl ->
            A.mapMaybe (\e -> case e.target of
              Just tk | Set.member e.depAt pl.neededDeps && Set.member tk dm.active && tk /= k -> Just tk
              _ -> Nothing) n.edges
          Nothing -> A.filter (\d -> Set.member d dm.active) n.deps
        _, Just n -> n.deps
        _, Nothing -> []
      extDecls = A.filter (\k -> case lookupNode k of
        Just n -> n.external && n.declaration && case demand of
          Just dm -> Set.member k dm.active
          Nothing -> true
        Nothing -> false) discovery.order
      extContributors = A.filter (\k -> case lookupNode k of
        Just n -> n.contributor
        Nothing -> false) extDecls
      isParallelAmbient n = n.pureAmbient && not (A.any (contains (Pattern "*")) n.ambientNames)
      extGlobals = A.filter (\k -> case lookupNode k of
        Just n -> not n.pureUmd && case demand of
          Just _ -> not (isParallelAmbient n) && not n.pureRefBarrel
          Nothing -> not (isParallelAmbient n)
        Nothing -> false) extContributors
      extUmd = A.filter (\k -> case lookupNode k of
        Just n -> n.pureUmd
        Nothing -> false) extContributors
      extAmbient = A.filter (\k -> case lookupNode k of
        Just n -> isParallelAmbient n && case demand of
          Just dm -> Set.member k dm.neededAmbient
          Nothing -> true
        Nothing -> false) extContributors
      ambSet = Set.fromFoldable extAmbient
      activeParsed = case demand of
        Just dm -> Map.filterKeys (\k -> Set.member k dm.active) discovery.parsed
        Nothing -> discovery.parsed
      base0 = case demand of
        Just dm -> (start discovery.lookup (-1)) { parsed = activeParsed, skipRef = Set.union baseSkipRef ambSet, plans = dm.plans }
        Nothing -> (start discovery.lookup (-1)) { parsed = activeParsed, skipRef = ambSet }
  initial <- foldEffect library base0 opts.typePackages
  -- Phase A: Bind external declaration contributors (global scripts, ambient
  -- modules, global augmentations, UMD namespaces) first and converge them
  -- locally so late global declarations never invalidate regular modules.
  -- Pure ambient module declaration files run in parallel DAG waves after
  -- globals, followed by targeted rebinding of any global file importing
  -- a newly registered ambient module.
  let loadKeys c ks = foldEffect (\acc k -> case lookupNode k of
        Just n -> load opts n.external [] acc n.file
        Nothing -> pure acc) c ks
      convergePhase c keys runPrelude =
        if A.null keys then pure c else do
          pass1 <- loadKeys c keys
          let pendingA = if Map.isEmpty pass1.invalidated then pass1.deferred
                         else Set.union pass1.deferred (Map.keys pass1.invalidated)
              allDecl = Set.isEmpty pass1.cycles && all (\k -> CU.take 1 k == "d") pendingA
          if Set.isEmpty pendingA || not allDecl then pure pass1
          else do
            let keepA = A.foldl (flip Map.delete) pass1.graph (Set.toUnfoldable pendingA :: Array String)
                start2 = pass1 { graph = keepA, seed = pass1.graph, deferred = Set.empty, invalidated = Map.empty }
            prelude2 <- if runPrelude then foldEffect library start2 opts.typePackages else pure start2
            pass2 <- loadKeys prelude2 keys
            pure (pass2 { seed = Map.empty })
  -- When pure ambient files will follow in Phase A2, run only Pass 1 of
  -- extGlobals now and combine Pass 2 with Phase A3 rebinding once all
  -- ambient modules are registered, avoiding a redundant serial pass.
  afterA1 <- if A.null extAmbient then convergePhase initial extGlobals true
             else loadKeys initial extGlobals
  afterA3 <- if A.null extAmbient then pure (afterA1 { skipRef = baseSkipRef }) else do
    let slotOwners = A.foldl (\acc k -> case lookupNode k of
          Just n -> A.foldl (\m nm -> Map.insertWith (<>) nm [k] m) acc n.ambientNames
          Nothing -> acc) Map.empty extAmbient
        ambientDepsOf k = case lookupNode k of
          Nothing -> []
          Just n ->
            let refDeps = A.filter (\d -> Set.member d ambSet && d /= k) n.deps
                impDeps = A.concatMap (\e -> case e.target of
                  Nothing -> A.filter (_ /= k) (fromMaybe [] (Map.lookup e.spec slotOwners))
                  Just _ -> []) n.edges
                dupDeps = A.concatMap (\nm -> A.filter (_ /= k) (fromMaybe [] (Map.lookup nm slotOwners))) n.ambientNames
            in refDeps <> impDeps <> dupDeps
        ambSccs = Graph.stronglyConnected extAmbient ambientDepsOf
        ambWaves = Graph.waves ambSccs ambientDepsOf
        changedAmbientSlots beforeReg afterReg keys =
          A.foldl (\acc k -> case lookupNode k of
            Nothing -> acc
            Just n -> A.foldl (\s nm -> case Ambient.lookup nm [] beforeReg, Ambient.lookup nm [] afterReg of
              Just a, Just b | not (Cycles.same a b) -> Set.insert nm s
              Nothing, Just _ -> Set.insert nm s
              Just _, Nothing -> Set.insert nm s
              _, _ -> s) acc n.ambientNames) Set.empty keys
        loadAmbCyclicSeq c many = do
          p1 <- loadKeys (c { deferred = Set.empty, invalidated = Map.empty }) many
          let keep = A.foldl (flip Map.delete) p1.graph many
              start2 = p1 { graph = keep, seed = p1.graph, deferred = Set.empty, invalidated = Map.empty }
          p2 <- loadKeys start2 many
          pure (p2 { seed = Map.empty, deferred = Set.empty, invalidated = Map.empty })
        loadAmbCyclicPar c many =
          let manyNodes = A.mapMaybe lookupNode many
              eligible = A.length manyNodes == A.length many && A.length many >= 2 && Set.isEmpty c.cycles
                && A.all (\n -> A.all (\d -> Set.member d ambSet || Set.member d baseSkipRef || Map.member d c.graph) n.deps) manyNodes
          in if not eligible then loadAmbCyclicSeq c many
             else do
               r1 <- loadAmbientParallel opts (c { deferred = Set.empty, invalidated = Map.empty }) manyNodes
               case r1 of
                 Nothing -> loadAmbCyclicSeq c many
                 Just c1 -> do
                   let allSlots = A.foldl (\s n -> A.foldl (flip Set.insert) s n.ambientNames) Set.empty manyNodes
                       dependsOnSlots slots k = case lookupNode k of
                         Nothing -> false
                         Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec slots) n.edges
                       round2Keys = A.filter (dependsOnSlots allSlots) many
                       round2Nodes = A.mapMaybe lookupNode round2Keys
                   if A.null round2Keys then
                     pure (c1 { seed = Map.empty, deferred = Set.empty, invalidated = Map.empty })
                   else do
                     let cleared1 = A.foldl (flip Map.delete) c1.graph round2Keys
                         base2 = c1 { graph = cleared1, seed = c1.graph, deferred = Set.empty, invalidated = Map.empty }
                     r2 <- if A.length round2Nodes >= 2 then loadAmbientParallel opts base2 round2Nodes
                           else map Just (loadKeys base2 round2Keys)
                     case r2 of
                       Nothing -> loadAmbCyclicSeq c many
                       Just c2 -> do
                         let converge rounds prev curr touched =
                               let diffSlots = changedAmbientSlots prev.registry curr.registry touched
                                   dirty = if Set.isEmpty diffSlots then [] else A.filter (dependsOnSlots diffSlots) many
                               in if A.null dirty then
                                    pure (Just (curr { seed = Map.empty, deferred = Set.empty, invalidated = Map.empty }))
                                  else if rounds <= 0 then pure Nothing
                                  else do
                                    let dirtyNodes = A.mapMaybe lookupNode dirty
                                        cleared = A.foldl (flip Map.delete) curr.graph dirty
                                        baseN = curr { graph = cleared, seed = curr.graph, deferred = Set.empty, invalidated = Map.empty }
                                    rn <- if A.length dirtyNodes >= 2 then loadAmbientParallel opts baseN dirtyNodes
                                          else map Just (loadKeys baseN dirty)
                                    case rn of
                                      Nothing -> pure Nothing
                                      Just next -> converge (rounds - 1) curr next dirty
                         done <- converge 4 c1 c2 round2Keys
                         case done of
                           Just ok -> pure ok
                           Nothing -> loadAmbCyclicSeq c many
        runAmbWave c wave = do
          let pendingComps = A.mapMaybe (\comp ->
                let todo = A.filter (\k -> not (Map.member k c.graph)) comp
                in if A.null todo then Nothing else Just todo) wave
              split = A.partition (\todo -> A.length todo == 1) pendingComps
              singles = A.concat split.yes
              singleNodes = A.mapMaybe lookupNode singles
              canParSingles = A.length singleNodes == A.length singles && A.length singles >= 2
                && Set.isEmpty c.cycles
                && A.all (\n -> A.all (\d -> Set.member d ambSet || Set.member d baseSkipRef || Map.member d c.graph) n.deps) singleNodes
          afterSingles <- if A.null singles then pure c
            else if canParSingles then do
              res <- loadAmbientParallel opts (c { deferred = Set.empty, invalidated = Map.empty }) singleNodes
              case res of
                Just ok -> pure ok
                Nothing -> loadKeys c singles
            else loadKeys c singles
          let allCyclic = A.concat split.no
          if A.null allCyclic then pure afterSingles
          else loadAmbCyclicPar afterSingles allCyclic
    afterA2 <- foldEffect runAmbWave (afterA1 { skipRef = baseSkipRef, deferred = Set.empty, invalidated = Map.empty }) ambWaves
    let pendingA1 = if Map.isEmpty afterA1.invalidated then afterA1.deferred
                    else Set.union afterA1.deferred (Map.keys afterA1.invalidated)
        allDeclA1 = Set.isEmpty afterA1.cycles && all (\k -> CU.take 1 k == "d") pendingA1
        addedSlots = Set.fromFoldable (A.concatMap (\k -> case lookupNode k of
          Just n -> n.ambientNames
          Nothing -> []) extAmbient)
        rebindGlobals = A.filter (\k -> (allDeclA1 && Set.member k pendingA1) || case lookupNode k of
          Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec addedSlots) n.edges
                    || A.any (\nm -> Set.member nm addedSlots) n.ambientNames
          Nothing -> false) extGlobals
        rebindSet = Set.fromFoldable rebindGlobals
        deleteKeys = if allDeclA1 then Set.union pendingA1 rebindSet else rebindSet
    if Set.isEmpty deleteKeys then
      pure (afterA2 { seed = Map.empty, deferred = afterA1.deferred, invalidated = afterA1.invalidated })
    else do
      let keepA3 = A.foldl (flip Map.delete) afterA2.graph (Set.toUnfoldable deleteKeys :: Array String)
          startA3 = afterA2 { graph = keepA3, seed = afterA2.graph, deferred = Set.empty, invalidated = Map.empty }
      preludeA3 <- if allDeclA1 && not (Set.isEmpty pendingA1) then foldEffect library startA3 opts.typePackages else pure startA3
      passA3 <- loadKeys preludeA3 rebindGlobals
      let finalDef = if allDeclA1 then passA3.deferred else Set.union afterA1.deferred passA3.deferred
          finalInv = if allDeclA1 then passA3.invalidated else afterA1.invalidated
      pure (passA3 { seed = Map.empty, deferred = finalDef, invalidated = finalInv })
  -- Phase A4: Load pure external UMD declaration modules once after globals and
  -- ambient modules have converged. Only rebind external global scripts if one
  -- actually references a newly published UMD global name.
  afterA <- if A.null extUmd then pure afterA3 else do
    passUmd <- loadKeys (afterA3 { deferred = Set.empty, invalidated = Map.empty }) extUmd
    let newUmdNames = (Set.toUnfoldable (Set.difference (Map.keys passUmd.umd) (Map.keys afterA3.umd)) :: Array String)
        mentionsUmd k = case Map.lookup k activeParsed of
          Just (Source tree) ->
            let s = stream tree.rest
                n = S.count s
                text = if n > 0 then S.slice s 0 (S.end s (n - 1)) else ""
            in A.any (\nm -> contains (Pattern nm) text) newUmdNames
          _ -> false
        rebindForUmd = if A.null newUmdNames then []
                       else A.filter mentionsUmd extGlobals
        umdClean = Set.isEmpty passUmd.cycles && Map.size passUmd.registry == Map.size afterA3.registry
          && all A.null (Map.difference passUmd.ambient afterA3.ambient)
    if not umdClean then pure passUmd
    else if A.null rebindForUmd then
      pure (passUmd { deferred = afterA3.deferred, invalidated = afterA3.invalidated })
    else do
      let keepUmd = A.foldl (flip Map.delete) passUmd.graph rebindForUmd
          startUmd = passUmd { graph = keepUmd, seed = passUmd.graph, deferred = Set.empty, invalidated = Map.empty }
      rebound <- loadKeys startUmd rebindForUmd
      pure (rebound { seed = Map.empty, deferred = Set.union afterA3.deferred rebound.deferred, invalidated = afterA3.invalidated })
  -- Phase B: Process remaining external declaration modules bottom-up by
  -- parallel DAG waves. Independent singleton SCCs in each wave run together;
  -- cyclic declaration SCCs converge locally via parallel Jacobi rounds.
  afterB <- if A.null extDecls then pure afterA else do
    let bOrder = case demand of
          Just dm -> A.filter (\k -> Set.member k dm.active) discovery.order
          Nothing -> discovery.order
        sccs = Graph.stronglyConnected bOrder planDepsOf
        isExtDeclScc comp = A.all (\k -> case lookupNode k of
          Just n -> n.external && n.declaration
          Nothing -> false) comp
        extSccs = A.filter isExtDeclScc sccs
        dagWaves = Graph.waves extSccs planDepsOf
        loadCyclicSeq c many = do
          let regBefore = Map.size c.registry
              ambBefore = Map.size c.ambient
              umdBefore = Map.size c.umd
              hadDeferred = not (Set.isEmpty c.deferred)
              hadInvalid = not (Map.isEmpty c.invalidated)
          p1 <- loadKeys c many
          if hadDeferred || hadInvalid || not (Map.isEmpty p1.invalidated) || not (Set.isEmpty p1.cycles)
            || Map.size p1.registry /= regBefore || Map.size p1.ambient /= ambBefore || Map.size p1.umd /= umdBefore then
            pure p1
          else if Set.isEmpty p1.deferred then pure p1
          else do
            let manySet = Set.fromFoldable many
                cleared = A.foldl (flip Map.delete) p1.graph many
                start2 = p1 { graph = cleared, seed = p1.graph, deferred = Set.empty, invalidated = Map.empty }
            p2 <- loadKeys start2 many
            pure (p2 { seed = Map.empty, deferred = Set.difference p2.deferred manySet })
        loadCyclicPar c many =
          let manyNodes = A.mapMaybe lookupNode many
              eligible = A.length manyNodes == A.length many && A.length many >= 3
                && Set.isEmpty c.deferred && Map.isEmpty c.invalidated && Set.isEmpty c.cycles
                && A.all (\n -> not n.contributor && not (Map.member n.key c.scripts.targets)) manyNodes
          in if not eligible then loadCyclicSeq c many
             else do
               let manySet = Set.fromFoldable many
                   splitKind = A.partition _.reexports manyNodes
                   barrels = splitKind.yes
                   leaves = splitKind.no
                   base1 = c { block = manySet, seed = Map.empty, deferred = Set.empty, invalidated = Map.empty }
               -- Bind non-reexporting leaf declarations first so re-export
               -- barrels see concrete surfaces immediately in Round 1b.
               r1 <- if A.null barrels || A.null leaves then
                       loadBatchParallel false opts base1 manyNodes
                     else do
                       r1a <- loadBatchParallel false opts base1 leaves
                       case r1a of
                         Nothing -> pure Nothing
                         Just c1a ->
                           let base1b = c1a { block = manySet, seed = c1a.graph, deferred = Set.empty, invalidated = Map.empty }
                           in loadBatchParallel false opts base1b barrels
               case r1 of
                 Nothing -> loadCyclicSeq c many
                 Just c1 -> do
                   let base2 = c { block = manySet, seed = c1.graph, shared = c1.shared, deferred = Set.empty, invalidated = Map.empty }
                   r2 <- loadBatchParallel false opts base2 manyNodes
                   case r2 of
                     Nothing -> loadCyclicSeq c many
                     Just c2 -> do
                       let converge rounds prev curr =
                             let diffKeys = Set.fromFoldable (A.filter (surfaceChanged prev.graph curr.graph) many)
                             in if Set.isEmpty diffKeys then
                                  pure (Just (curr { seed = Map.empty, block = Set.empty, deferred = Set.empty }))
                                else if rounds <= 0 then pure Nothing
                                else do
                                  let dirty = A.filter (\k -> Set.member k diffKeys || A.any (\d -> Set.member d diffKeys) (planDepsOf k)) many
                                      dirtyNodes = A.mapMaybe lookupNode dirty
                                      cleared = A.foldl (flip Map.delete) curr.graph dirty
                                      baseN = curr { graph = cleared, seed = curr.graph, block = manySet, deferred = Set.empty, invalidated = Map.empty }
                                  rn <- loadBatchParallel false opts baseN dirtyNodes
                                  case rn of
                                    Nothing -> pure Nothing
                                    Just next -> converge (rounds - 1) curr next
                       done <- converge 5 c1 c2
                       case done of
                         Just finalScc -> pure finalScc
                         Nothing -> loadCyclicSeq c many
        runWave c wave = do
          let pendingComps = A.mapMaybe (\comp ->
                let todo = A.filter (\k -> not (Map.member k c.graph)) comp
                in if A.null todo then Nothing else Just todo) wave
              split = A.partition (\todo -> A.length todo == 1) pendingComps
              singles = A.concat split.yes
              singleNodes = A.mapMaybe lookupNode singles
              canParSingles = A.length singleNodes == A.length singles && A.length singles >= 3
                && Set.isEmpty c.deferred && Map.isEmpty c.invalidated && Set.isEmpty c.cycles
                && A.all (\n -> not n.contributor && not (Map.member n.key c.scripts.targets)
                                && A.all (\d -> Map.member d c.graph) (planDepsOf n.key)) singleNodes
          afterSingles <- if A.null singles then pure c
            else if canParSingles then do
              res <- loadBatchParallel true opts c singleNodes
              case res of
                Just ok -> pure ok
                Nothing -> loadKeys c singles
            else loadKeys c singles
          foldEffect loadCyclicPar afterSingles split.no
    foldEffect runWave afterA dagWaves
  -- Phase C: Check project root files. Independent non-contributor root files
  -- whose dependencies are already resolved can run in parallel waves.
  afterRoots <- if not useSchedule || A.length files < 3 || not (Set.isEmpty afterB.deferred) || not (Map.isEmpty afterB.invalidated) || not (Set.isEmpty afterB.cycles) then
    pure afterB
  else do
    let keyOfFile acc file = do
          path <- Lookup.canonical afterB.lookup file
          key <- Lookup.moduleId afterB.lookup path
          pure (if Set.member key acc.seen then acc else { seen: Set.insert key acc.seen, keys: A.snoc acc.keys key })
    rootInfo <- foldEffect keyOfFile { seen: Set.empty, keys: [] } files
    let rootNodes = A.mapMaybe lookupNode rootInfo.keys
        allEligible = A.length rootNodes == A.length rootInfo.keys
          && A.all (\n -> not n.contributor && not (Map.member n.key afterB.scripts.targets)) rootNodes
    if not allEligible then pure afterB
    else do
      let rootKeySet = Set.fromFoldable rootInfo.keys
          rootDepsOf k = A.filter (\d -> Set.member d rootKeySet) (depsOf k)
          rootSccs = Graph.stronglyConnected rootInfo.keys rootDepsOf
          rootWaves = Graph.waves rootSccs rootDepsOf
          runRootWave c wave =
            let pendingComps = A.mapMaybe (\comp ->
                  let todo = A.filter (\k -> not (Map.member k c.graph)) comp
                  in if A.null todo then Nothing else Just todo) wave
                allSingle = A.all (\todo -> A.length todo == 1) pendingComps
                keys = A.concat pendingComps
                nodes = A.mapMaybe lookupNode keys
                ready = allSingle && A.length nodes == A.length keys && A.length keys >= 2
                  && Set.isEmpty c.deferred && Map.isEmpty c.invalidated && Set.isEmpty c.cycles
                  && A.all (\n -> A.all (\d -> Map.member d c.graph) (planDepsOf n.key)) nodes
            in if A.null keys then pure c
               else if ready then do
                 res <- loadBatchParallel true opts c nodes
                 case res of
                   Just ok -> pure ok
                   Nothing -> loadKeys c keys
               else loadKeys c keys
      foldEffect runRootWave afterB rootWaves
  first <- foldEffect (load opts false []) afterRoots files
  -- Rebind a cyclic import after the target has published its
  -- exports. A chain of inferred exports may need additional passes
  -- before every edge sees the same type, regardless of root order.
  let roots = A.partition isDeclaration files
      circular = if opts.noCheck || Map.isEmpty first.scripts.sites then Map.empty else scriptCycles first.graph
      pending = if Map.isEmpty first.invalidated then first.deferred
                else Set.union first.deferred (Map.keys first.invalidated)
      marked = (Set.toUnfoldable (Set.union pending (Map.keys circular)) :: Array String)
      surfaceOf key = case Map.lookup key first.graph of
        Just { info: Checked value _ } -> Just value
        _ -> Nothing
      initialRoutes = if Map.isEmpty first.registry then Ambient.emptyRoutes else Ambient.route surfaceOf first.registry
      needsRouteRetry = not (Map.isEmpty initialRoutes.additions && Map.isEmpty initialRoutes.enums && Map.isEmpty initialRoutes.conflicts && Map.isEmpty initialRoutes.links)
      omit g k = Map.delete k g
      -- A nested augmentation may acquire its target or a type from a
      -- later reopening of the enclosing module. Importers after the
      -- first contribution may not have been marked for a retry.
      retained = if not (A.null marked) && Map.any (Map.any _.nested) first.registry then Map.empty
                 else A.foldl omit first.graph marked
      problems = Map.unionWith (<>) circular (Cycles.diagnose first.inference)
      changed before after key = case Map.lookup key before, Map.lookup key after of
        Just { info: Checked x _ }, Just { info: Checked y _ } -> not (Cycles.same x y)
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
              Just { info: Checked value _ } -> Just value
              _ -> Nothing
            routes = Ambient.route surface prior.registry
            -- A re-export can point outside the previously deferred set.
            keep = if Map.isEmpty routes.additions && Map.isEmpty routes.enums && Map.isEmpty routes.conflicts then retained else Map.empty
            again = prior { graph = keep, seed = prior.graph, deferred = Set.empty, invalidated = Map.empty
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
  final <- if A.null marked && not needsRouteRetry then pure first else retry 7 first
  pure (final { parsed = Map.empty })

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
        let batch = keyedOutputs final.graph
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
        if Map.any broken final.graph then pure (withPaths final.graph (map syntactic batch))
        else pure (withPaths final.graph (Script.validateWith umdSites final.shared scripts batch))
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
     A.any (\r -> not (A.null r.output.errors)) (Script.validate seed.shared seed.scripts (keyedOutputs seed.graph))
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
readInput :: Map.Map String Input -> Graph -> String -> String -> Boolean -> Boolean -> Boolean -> Effect Input
readInput parsed seed key file declaration emitFile defer = case Map.lookup key parsed of
  Just (Source tree@{ rest: Cursor _ _ _ keep h })
    | h.declarationFile == declaration && keep == emitFile && h.reservedAngles == reserved file && h.allowDefer == defer -> pure (Source tree)
  Just (Source _) -> fromDisk
  Just other -> pure other
  Nothing -> case Map.lookup key seed of
    Just { syntax: Just tree@{ rest: Cursor _ _ _ keep h } }
      | h.declarationFile == declaration && keep == emitFile && h.reservedAngles == reserved file && h.allowDefer == defer -> pure (Source tree)
    _ -> fromDisk
  where
  reserved input = A.elem (CU.takeRight 4 input) [".mts", ".cts"]
  fromDisk = do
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
            -- Invalid tokens and merge markers can be skipped during
            -- parsing. Keep independent grammar errors, suppressing a
            -- second diagnosis at the same lexical position.
            h = history tree.rest
            combine = any (\e -> e.code == 1127 || e.code == 1185) scanned.errors
            independent d = not (any (\e -> e.at == d.at) allErrors)
            grammar = if combine && A.elem h.problem.code [1003, 1005, 1109, 1110, 1128] then
                        A.filter independent (map (syntaxOffset s) (A.cons h.problem h.recovery))
                      else []
        in pure (SyntaxErrors s (ordered (A.fromFoldable allErrors <> grammar)))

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
  path <- Lookup.canonical cache.lookup file
  key <- Lookup.moduleId cache.lookup path
  if retryWorker cache || Map.member key cache.graph then pure cache
  else do
    let declarationFile = isDeclaration file
        emitFile = not opts.noEmit && not declarationFile && not external
        reserved = if cache.remaining < 0 then cache else cache { remaining = max (-1) (cache.remaining - 1) }
        invalid info errors =
          let output = { file, errors, js: "", mappings: "", dts: "", directives: [], declarationError: "", canEmit: false }
          in reserved { graph = Map.insert key { path, output, info, syntax: Nothing } cache.graph }
    input <- readInput cache.parsed trees key file declarationFile emitFile (allowDefer opts)
    case input of
      Unreadable err -> pure (invalid Invalid ["error TS6053: File '" <> file <> "' not found. " <> err])
      SyntaxErrors s errors -> pure (invalid SyntaxFailure (map (render file s) errors))
      Source first -> do
        let s = stream first.rest
            h = history first.rest
            qualified = h.retryEnums || h.problem.code == 90001 && A.elem (S.lexeme s (h.problem.at + 1)) [".", "["]
            direct dep = not dep.forward && not dep.bare
        retry <- if qualified && any direct h.imports then do
          mode <- fileMode cache.lookup opts.moduleKind path
          let ancestors = A.cons key stack
          prior <- collectImports (dependency (const Nothing) opts external false ancestors file s mode) reserved [] (List.filter direct (List.reverse h.imports))
          let groups = ConstEnumEmit.importedGroups prior.edges
              parsed = if Map.isEmpty groups then first
                       else parseWithEnums groups emitFile declarationFile h.reservedAngles h.allowDefer s
          pure { parsed, cache: prior.cache }
        else pure { parsed: first, cache: reserved }
        let p = retry.parsed
            parsedHistory = history p.rest
            problem = parsedHistory.problem
            downlevel = opts.target /= "esnext" && emitFile && not opts.emitDeclarationOnly
            diagnostic = if S.issueCode s /= 0
                         then { at: S.issueAt s, site: -1, code: S.issueCode s, message: S.issue s }
                         else if problem.code /= 0 && S.lexeme s problem.at == "@" then
                           { at: problem.at, site: -1, code: 90001, message: "Typurs does not support decorators in this position yet." }
                         else if problem.code == 90001 then enumIssue opts reserved p
                         else if problem.code == 0 && opts.experimentalDecorators && parsedHistory.firstDecorator >= 0 then
                           { at: parsedHistory.firstDecorator, site: -1, code: 90001, message: "Typurs does not support legacy decorators yet." }
                         else if problem.code == 0 && downlevel && parsedHistory.emittedDecorator >= 0 then
                           { at: parsedHistory.emittedDecorator, site: -1, code: 90001, message: "Typurs requires --target esnext to emit decorators." }
                         else problem
        if diagnostic.code /= 0 then
          let more = if S.issueCode s == 0 then (history p.rest).recovery else []
              -- The parser also has non-recoverable checker failures,
              -- including unresolved constant enum initializers. Keep
              -- those separate from true grammar errors.
              kind = if S.issueCode s /= 0 || A.elem diagnostic.code
                [1003, 1005, 1011, 1068, 1109, 1110, 1128, 1130, 1132, 1135, 1144, 1357, 1359, 1389, 1472, 1477, 17006, 18030]
                then SyntaxFailure else Invalid
          in pure (invalid kind (map (render file s <<< syntaxOffset s) (A.cons diagnostic more)))
        else do
          mode <- fileMode cache.lookup opts.moduleKind path
          let spaces = Ambient.blocks (history p.rest).namespaces
              allDeps = List.reverse (history p.rest).imports
              rawDeps = if List.null spaces.external then allDeps else List.filter (\d -> not (any (flip Ambient.inside d) spaces.external)) allDeps
              rawNames = A.fromFoldable (history p.rest).exports
              privateModule = A.null rawNames && List.null (history p.rest).clauses
              staticDeps = any (staticDependency s) rawDeps
              ambientScript = declarationFile && privateModule && not staticDeps && CU.takeRight 5 path == ".d.ts"
              moduleFile = not declarationFile && (implicitModule opts mode file || not (List.null (history p.rest).meta))
              isScript = not moduleFile && privateModule && not staticDeps && (not declarationFile || ambientScript)
              skipLib = declarationFile && opts.skipLibCheck
              plan = if skipLib then Map.lookup key cache.plans else Nothing
              deps = case plan of
                Nothing -> if skipLib && not isScript && not (Map.isEmpty cache.plans) then List.filter (not <<< _.bare) rawDeps else rawDeps
                Just pl -> List.mapMaybe (\d ->
                  if not (Set.member d.at pl.neededDeps) then Nothing
                  else case Map.lookup d.at pl.neededSpecAts of
                    Just allowed ->
                      let kept = A.filter (\sp -> sp.source == "*" || sp.source == "=" || Set.member sp.at allowed) d.names
                      in if A.null kept then Nothing else Just (d { names = kept })
                    Nothing -> Just d) rawDeps
              names = case plan of
                Nothing -> rawNames
                Just pl -> A.filter (\item -> Set.member item.name pl.wantedExports) rawNames
              prunedNode = case plan of
                Just pl | pl.filterBody ->
                  A.filter (\st -> case Demand.stmtDeclName st of
                    Just nm -> Set.member nm pl.neededLocals
                    Nothing -> false) p.node
                _ -> p.node
              prunedCursor = case plan, p.rest of
                Just pl, Cursor cs ci cd ck ch ->
                  let filterClause c
                        | c.from == -1 || c.from >= 0 =
                            let kept = A.filter (\sp -> sp.local == "*" || Set.member sp.local pl.wantedExports) c.names
                            in if A.null kept then Nothing else Just (c { names = kept })
                        | otherwise = Just c
                  in Cursor cs ci cd ck (ch { clauses = List.mapMaybe filterClause ch.clauses })
                _, cur -> cur
          let ancestors = A.cons key stack
          refs <- foldM (reference opts external ancestors file key) { cache: retry.cache, errors: [], directives: [] } (references s)
          let script = isScript && (declarationFile || cache.remaining >= 0 || A.length opts.files > 1 ||
                        not (A.null stack) || not (Map.isEmpty refs.cache.graph) || not (List.null allDeps))
              canDelay = cache.remaining < 0 && not declarationFile && not external && A.null stack &&
                         Map.isEmpty cache.seed && not isScript && List.null (history p.rest).namespaces
              requested
                | declarationFile && opts.skipLibCheck && not privateModule = requestedMembers parsedHistory prunedNode
                | otherwise = const Nothing
              scan allowDelay known = collectImports (dependency requested opts external allowDelay ancestors file s mode) known [] deps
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
                entry = { path, output, info: Delayed, syntax: Just p }
                known = imports.cache
            pure (known { graph = Map.insert key entry known.graph })
          else do
            -- Declaration files are always parsed. Under skipLibCheck bind
            -- their exports without validating every type in the library.
            let unsupportedEmit = emitFile && not opts.emitDeclarationOnly && (mode == NodeRequire || CU.takeRight 4 file == ".cts")
                problems = case Map.lookup key cache.problems of
                  Just ds -> ds
                  Nothing -> []
                keep d = not (A.elem d.code [2305, 2459, 2460, 2724]) || not (A.any (\p1 -> p1.site == d.at && p1.code == 2303) problems)
                linked = if A.null problems then imports.errors else A.filter keep imports.errors
                -- Import diagnostics can block output without invalidating the
                -- rest of the file. Keep every successfully linked binding.
                rules = Comments.collect (opts.noCheck || skipLib) s
                canEmit = skipLib || A.all (Comments.suppressed s rules <<< atOffset s) linked
                wantTypes = opts.declaration && not declarationFile && not external && canEmit
                -- Skip unrelated modules when emitting without checking.
                hasEnum (Var _ "enum" _ _ _) = true
                hasEnum _ = false
                constants = opts.noCheck && not opts.noEmit &&
                  ((history p.rest).hasConstEnums || A.any hasEnum p.node || A.any (exportsEnum <<< _.surface) imports.edges)
                skipCheck = opts.noCheck && not constants && not wantTypes && not ((history p.rest).hasAliases && emitFile)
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
                signatures = if skipLib || skipCheck then Map.empty else Script.signatures imports.cache.scripts key known (if isScript then p.node else [])
                augment b = case Map.lookup b.name signatures of
                  Just ty | not b.typeOnly -> b { ty = ty }
                  _ -> b
                umd = Umd.visible s skipLib isScript opts.allowUmdGlobalAccess key localImports.bindings p.node extra.local (history p.rest).clauses imports.cache.umd
                scopedGlobals = if skipLib && not isScript && List.null extra.local && A.null extra.names then
                  case signatureNames prunedNode of
                    Just declNames -> if A.null globalValues then [] else A.filter (\b -> Set.member b.name declNames) globalValues
                    Nothing -> globalValues
                  else globalValues
                visible = Umd.overlay imports.cache.scripts.members umd.bindings (scopedGlobals <> map augment extra.names) <> localImports.bindings
                localScope = if isScript then shared else
                  let local = Script.hideNamespaces extra.local shared
                  in if Map.isEmpty imports.cache.registry then local
                     else Ambient.localClasses key names prunedNode imports.cache.registry local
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
                body = if not isScript || A.null problems then prunedNode else map recoverBase p.node
                check
                  | skipCheck = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | A.null body && List.null spaces.local = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | skipLib && privateModule && not script = { diagnostics: [], bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | not script && not wantTypes && not (history p.rest).hasAliases && privateModule && Map.isEmpty known && A.null visible && List.null spaces.local = { diagnostics: checker isScript (history p.rest).queries opts.noUncheckedIndexedAccess p.node, bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | otherwise = Namespaces.checkWithGlobals (if isScript then key else "") interfaces (if isScript then signatures else Map.empty)
                      { kinds, correlations: imports.cache.scripts.correlations } imports.cache.scripts.members pass localScope queries opts.noUncheckedIndexedAccess visible body extra.local
                augmentedNames = extra.published
                globals = if script then check.bindings <> augmentedNames else augmentedNames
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
                resolved = Exports.resolve (not opts.noCheck || wantTypes) imports.cache.shared earlier available check.bindings prunedCursor
                published = if privateModule || skipCheck then { surface: empty, errors: [] }
                            else
                              let outer = if A.null augmentedNames then globalValues else globalValues <> augmentedNames
                                  original = expose body outer queries key names resolved.aliases (available <> resolved.globals) check.bindings imports.edges (Map.union check.members resolved.members)
                                  merged = if hasUmd then Umd.extend key s (history p.rest) imports.cache.umd imports.cache.scripts.members earlier shared original.surface
                                           else original.surface
                                  augmented = if Map.isEmpty imports.cache.registry then merged else
                                    Ambient.applyRoutes imports.cache.routes (Ambient.extend key imports.cache.registry merged)
                              in if not hasUmd && Map.isEmpty imports.cache.registry then original else original { surface = augmented }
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
                      let state = if A.null augmentedNames then imports.cache.scripts else
                            Script.install true key file s skipLib extra.body extra.children augmentedNames imports.cache.scripts
                      in if Map.member key state.targets then
                           Script.target key file s skipLib (history p.rest) p.node published.surface.public state
                         else state
                header = if emitFile then hashbang s else ""
                types = if wantTypes then
                          let lookup source = case Map.lookup source imports.cache.graph of
                                Just { path: targetPath, info: Checked surface _ } -> Just { path: targetPath, surface }
                                _ -> Nothing
                              context = { file: key, filePath: path, edges: imports.edges, lookup, shared: imports.cache.shared
                                        , shadowed: Set.fromFoldable (map _.name check.bindings) }
                              augmenting = case Map.lookup key imports.cache.scripts.targets of
                                Nothing -> Set.empty
                                Just target ->
                                  let origins = Set.fromFoldable (map _.key (Map.values target.parts))
                                      retainEdge edge = if Set.member edge.key origins then Just edge.dep.at else Nothing
                                  in Set.fromFoldable (A.mapMaybe retainEdge imports.edges)
                              result = declarationsFor context augmenting moduleFile earlier imports.bindings check.snapshots s resolved.cursor p.node check.bindings
                          in if header == "" then result else result { text = header <> result.text }
                        else { text: "", error: "", issues: [] }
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
                -- With noEmit or noEmitOnError, TypeScript requests
                -- declaration diagnostics only after semantic success.
                declarationIssues = if (opts.noEmit || opts.noEmitOnError) && not (A.null filtered.errors && A.null unused)
                                    then [] else map (atOffset s) types.issues
                errors = map (render file s) (ordered (filtered.errors <> unused <> declarationIssues))
                      <> (if unsupportedEmit then [file <> "(1,1): error TS90001: Typurs does not support CommonJS JavaScript emit yet. Use --noEmit or an ECMAScript module."] else [])
                      <> (if opts.noEmit || not (A.null declarationIssues) || types.error == "" then [] else [file <> "(1,1): error TS90004: " <> types.error])
                js = if not emitFile || opts.emitDeclarationOnly || not canEmit || unsupportedEmit
                     then { text: "", mappings: "" }
                     else
                       let externalNames = if shareExports then imports.cache.scripts.exports else Map.empty
                           -- Partial linking cannot prove other imports dead.
                           runtime = if opts.noCheck && not wantTypes then [] else localImports.bindings
                           emitted = emit (mode == NodeImport) opts.sourceMap externalNames runtime prepared.body prepared.cursor
                       in if moduleFile || not privateModule || staticDeps
                          then emitted { text = moduleText emitted.text } else strictScript s header emitted
                -- Index the final surface, after augmentation and re-export
                -- merging. A replacement in a later graph pass gets a fresh
                -- index, and the original array still defines export order.
                publishedModule surface = Checked surface (bindingIndex (A.length surface.public) surface.public)
                info
                  | not canEmit && privateModule = Invalid
                  | isScript = Script
                  | skipCheck = publishedModule empty
                  | otherwise = publishedModule (withLocals p.node extra.local imports.edges resolved.aliases published.surface)
                output = { file, errors, js: js.text, mappings: js.mappings, dts: types.text, directives: refs.directives, declarationError: if A.null declarationIssues then types.error else "Invalid declaration"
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
                recordDelta acc b =
                  let pos = if Set.member b.name publicKeys then 0 else hiddenDeclaration
                  in List.Cons (Tuple b.name (AliasBody b.params b.ty pos (-1) b.isInterface)) acc
                skipShared = imports.cache.trackDelta && A.null split.yes
                base = if skipShared then imports.cache.shared
                       else A.foldl retain imports.cache.shared published.surface.definitions
                sharedDelta' = if imports.cache.trackDelta
                               then A.foldl recordDelta imports.cache.sharedDelta published.surface.definitions
                               else imports.cache.sharedDelta
                mergeable = if script then Set.union extra.merge (Namespaces.interfaces p.node spaces.local) else extra.merge
                installed = Ambient.install key mergeable base imports.cache.fragments split.yes
                -- A later root can add global declarations used by an earlier
                -- one. Recheck earlier files after all augmentations are known.
                invalidated = if changed then imports.cache.graph else imports.cache.invalidated
                prior = imports.cache.deferred
                -- A reused root never traverses its references. Recheck
                -- the path to any previous file invalidated by this root.
                deferred
                  | changed && not (Map.isEmpty imports.cache.graph) = deferPath ancestors prior
                  | changed && (not (List.null spaces.external) || Umd.reopens imports.cache.umd (if isScript then extra.local else extra.children)) = Set.insert key prior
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
            pure (imports.cache { inference = inference, shared = installed.defs, sharedDelta = sharedDelta', fragments = installed.parts, ambient = ambient, ambientValues = ambientValues, scripts = validated, umd = updatedUmd, deferred = deferred, invalidated = invalidated, graph = Map.insert key { path, output, info, syntax: saved } imports.cache.graph })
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
    Just targetFile | not registered && not opts.noCheck -> do
      targetPath <- Lookup.canonical state.cache.lookup targetFile
      owner <- Lookup.moduleId state.cache.lookup targetPath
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
          | not checking || not (staticDependency s dep) = dependency (const Nothing) opts external false stack file s mode acc dep
          | otherwise =
              let invalid = issue dep.first 2667 "Imports are not permitted in module augmentations. Consider moving them to the enclosing external module."
                  next = if dep.forward then acc else acc { errors = A.snoc acc.errors invalid }
                  missing = if dep.bare then issue dep.at 2882 ("Cannot find module or type declarations for side-effect import of '" <> dep.path <> "'.")
                            else issue dep.at 2307 ("Cannot find module '" <> dep.path <> "' or its corresponding type declarations.")
              in if any (registered dep) allDeps || Map.member dep.path acc.cache.registry then
                   dependency (const Nothing) opts external false stack file s mode next dep
                 else pure (next { errors = A.snoc next.errors missing, bindings = next.bindings <> A.concatMap unresolved dep.names })
    imported <- collectImports loadPart state.cache exportErrors deps
    let cache = imported.cache
        outer = A.concat (A.fromFoldable (Map.values cache.ambient)) <> state.bindings <> localTypes
        declared = if script || owner /= Nothing then Nothing else
                     Map.lookup (CU.drop 8 n.name) cache.registry >>= Map.findMin
        known path = case Map.lookup path cache.graph, Map.lookup path cache.seed of
          Just { info: Checked surface _ }, _ -> Just surface
          _, Just { info: Checked surface _ } -> Just surface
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
        reopened = if script then Ambient.reopened slot n.attributes entries else Nothing
        base = case revised, reopened of
          Just surface, _ -> A.foldl retain ownDefs surface.definitions
          _, Just surface -> A.foldl retain ownDefs surface.definitions
          _, _ -> ownDefs
        installed = Ambient.install result.id result.merge base cache.fragments split.yes
        ambient = if A.null result.globals then cache.ambient else Map.insert result.id split.no cache.ambient
        scripts = case owner of
          Just path -> Script.augment path result.id key file s skip n cache.scripts
          Nothing -> cache.scripts
        -- A retained importer would skip its dependencies on retry. Mark
        -- the path to the root too, even if the augmentation is its only edge.
        -- Even a repeated module name can acquire a new fragment.
        invalidate = Map.isEmpty cache.seed && not (Map.isEmpty cache.graph) &&
          (case Map.lookup slot cache.registry >>= Map.lookup result.id of
            Nothing -> true
            Just _ -> false)
        invalidated = if invalidate then cache.graph else cache.invalidated
        deferred
          | not (Map.isEmpty cache.seed) = cache.deferred
          | invalidate = deferPath stack cache.deferred
          | Just path <- owner, Map.member path cache.graph =
              deferPath stack (Set.insert path cache.deferred)
          | Just _ <- owner = deferPath stack cache.deferred
          | otherwise = cache.deferred
        noDeclared = case declared of
          Nothing -> true
          Just _ -> false
        cleanAmbDelta = attach && script && not nested && owner == Nothing && noDeclared
          && A.null result.globals && List.null children.external
        ambientDelta' = if cache.trackDelta && cleanAmbDelta then
            List.Cons { slot, id: result.id, attributes: n.attributes, nested: false, original: result.surface } cache.ambientDelta
          else cache.ambientDelta
        deltaOverflow' = cache.deltaOverflow || (cache.trackDelta && not cleanAmbDelta)
        updated = cache { shared = installed.defs, fragments = installed.parts, registry = registry, ambient = ambient, ambientValues = Nothing, deferred = deferred, invalidated = invalidated, scripts = scripts, ambientDelta = ambientDelta', deltaOverflow = deltaOverflow' }
        errors = state.errors <> imported.errors <> targetErrors <> result.errors
    if not attach then
      -- An unresolved ambient augmentation cannot introduce a new
      -- module. A later declaration may supply the target on retry.
      let pending = if Map.isEmpty cache.seed then deferPath stack cache.deferred else cache.deferred
      in pure (state { cache = cache { deferred = pending, deltaOverflow = cache.deltaOverflow || cache.trackDelta }, errors = errors })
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
          pending = if Map.isEmpty cache.seed then deferPath stack deferred else deferred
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
          refPath <- Lookup.canonical state.cache.lookup file
          key <- Lookup.moduleId state.cache.lookup refPath
          let updated = keep (if types then ref.name else refPath)
          if key == owner then report 1006 "A file cannot have a reference to itself."
          else if Set.member key state.cache.skipRef then pure updated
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

-- In a declaration module, annotations record each qualified type they
-- mention. A local export list can expose one imported namespace in
-- full while another is used only for annotations. Keep whole namespaces
-- for those exports, type queries and the static side of base classes.
-- Global scopes, local namespaces, import aliases and expressions need the
-- complete set of bindings.
requestedMembers :: History -> Array Stmt -> String -> Maybe (List.List String)
requestedMembers h body =
  if h.hasAliases || not (List.null h.namespaces && List.null h.globals)
    || any (\c -> c.from /= -1) h.clauses || not (A.all passive body) then const Nothing
  else
    let bases = Set.fromFoldable (A.mapMaybe base body)
        exported name = any (\c -> A.any (\spec -> spec.source == name) c.names) h.clauses
    in \name -> if Set.member name h.queries || Set.member name bases || exported name
                 then Nothing
                 else Just (fromMaybe List.Nil (Map.lookup name h.typeMembers))
  where
  passive (Block []) = true
  passive (Alias _ _ _ _ _) = true
  passive (Var _ _ _ _ (Missing _)) = true
  passive (Class cls) = case cls.baseExpression, cls.parent of
    Nothing, TInfer -> true
    Nothing, TNamed _ _ _ -> true
    _, _ -> false
  passive _ = false
  base (Class cls) | TNamed _ name _ <- cls.parent = A.head (split (Pattern ".") name)
  base _ = Nothing

dependency :: (String -> Maybe (List.List String)) -> Options -> Boolean -> Boolean -> Array String -> String -> S.Stream -> Mode -> Imports -> Dependency -> Effect Imports
dependency _ _ _ _ _ _ _ _ state _ | retryWorker state.cache = pure state
dependency requested opts external canDelay stack parent s format state dep = do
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
  let addReceiver acc b = List.Cons (Tuple b.name (Parameter b.ty)) acc
      fromAmbient surface =
        let refs = linkWith state.cache.shared s (mode /= Bundler) Nothing dep surface
            star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            edge = { key: "@module#" <> dep.path, dep, surface, star }
            nextCache = if A.null refs.added then state.cache
                        else state.cache { shared = refs.shared
                                         , sharedDelta = if state.cache.trackDelta then A.foldl addReceiver state.cache.sharedDelta refs.added else state.cache.sharedDelta }
        in state { bindings = state.bindings <> refs.bindings, errors = state.errors <> refs.errors
                 , cache = nextCache, edges = A.snoc state.edges edge }
      ambient _ = Ambient.lookup dep.path (if attributed then attributes s dep.at else []) state.cache.registry
  loaded <- case path of
    Nothing | not checking -> pure state
    _ | checking, Nothing <- path, Just surface <- ambient unit -> pure (fromAmbient surface)
    Just file | checking, isJavaScript file, Just surface <- ambient unit -> pure (fromAmbient surface)
    Nothing | Just d <- extension -> report state.cache d.code d.message
    Nothing | dep.bare -> report state.cache 2882 ("Cannot find module or type declarations for side-effect import of '" <> dep.path <> "'.")
    Nothing -> report state.cache 2307 ("Cannot find module '" <> dep.path <> "' or its corresponding type declarations.")
    Just file -> do
      depPath <- Lookup.canonical state.cache.lookup file
      key <- Lookup.moduleId state.cache.lookup depPath
      if isJavaScript file then
        if not checking || dep.bare then pure state
        else report state.cache 7016 ("Could not find a declaration file for module '" <> dep.path <> "'. '" <> depPath <> "' implicitly has an 'any' type.")
      else if A.length stack >= 128 then report state.cache 90002 "Module nesting limit exceeded."
      else do
        let inStack = A.elem key stack
            blocked = not (Map.member key state.cache.graph) && Set.member key state.cache.block
            cycle = inStack || blocked
            waiting = cycle && checking && not dep.bare && Map.isEmpty state.cache.seed
            -- An active importer enters this set together with all of
            -- its callers. Another edge on that frame adds no ancestors.
            mark cache = case A.head stack of
              Just caller | Set.member caller cache.deferred -> cache
              _ -> cache { deferred = deferPath stack cache.deferred }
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
            in load opts (external || packageEntry) stack state.cache (if packageEntry then depPath else file)
        let pending = if waiting || isDeferred key loaded then mark loaded else loaded
            cache = if waiting && inStack then
                      let chain = A.cons key (A.takeWhile (_ /= key) stack)
                      in if A.all (\k -> CU.take 1 k == "d") chain then pending
                         else pending { cycles = Set.union pending.cycles (Set.fromFoldable chain) }
                    else pending
            available = if cycle then cache.seed else cache.graph
        case Map.lookup key available of
          _ | waiting -> pure (state { cache = cache, edges = A.snoc state.edges { key, dep, surface: empty, star: false } })
          _ | cycle && dep.bare -> pure (state { cache = cache })
          Just { info: Script } | checking && not dep.bare -> report cache 2306 ("File '" <> depPath <> "' is not a module.")
          Just { info: Checked surface _ } | not checking && not opts.noEmit && exportsEnum surface ->
            let refs = link s false (Just depPath) dep surface
                star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            in pure (state { cache = cache, bindings = state.bindings <> refs.bindings
                           , edges = A.snoc state.edges { key, dep, surface, star } })
          Just { info: Checked surface index } | checking -> do
            -- An ES namespace import of a CommonJS export assignment sees
            -- the interoperability wrapper, not the assigned object itself.
            let needsFormat
                  | Map.member "=" surface.origins = mode == NodeImport && not dep.forward && A.any (\n -> n.source == "*") dep.names
                  | otherwise = A.any (\n -> n.source == "default") dep.names
            commonJs <- if needsFormat then commonJsDeclaration cache.lookup mode depPath else pure false
            let refs = linkWithIndex requested index cache.shared s commonJs (Just depPath) dep surface
                star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
                nextCache = if A.null refs.added then cache
                            else cache { shared = refs.shared
                                       , sharedDelta = if cache.trackDelta then A.foldl addReceiver cache.sharedDelta refs.added else cache.sharedDelta }
            pure { cache: nextCache, errors: state.errors <> refs.errors, bindings: state.bindings <> refs.bindings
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
