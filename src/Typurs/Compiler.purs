module Typurs.Compiler (compile, compileWith, compileWithDirs) where

import Prelude
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as A
import Data.Array.ST as STA
import Data.Int.Bits (complement, shl, (.&.), (.|.))
import Data.Foldable (all, any, find, foldM, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String (Pattern(..), Replacement(..), contains, replaceAll, split, toLower)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Typurs.ExportNames as Exposed
import Typurs.AliasEmit as AliasEmit
import Typurs.ConstEnumEmit as ConstEnumEmit
import Typurs.Ambient as Ambient
import Typurs.Script as Script
import Typurs.StubPhase as StubPhase
import Typurs.Umd as Umd
import Typurs.Check.Classes (CheckStep(..), mapStep)
import Typurs.Check.Scope (CheckFlags, ValueSeed, makeValueSeed)
import Typurs.Checker (Pass(..), Binding, PendingBody, checkerDeferred, signatureNames)
import Typurs.Namespaces as Namespaces
import Typurs.Check.Library as Library
import Typurs.Check.Types (Definition(..), Definitions, enumName, hiddenDeclaration, inferred, sameType)
import Typurs.CyclicSeed as CyclicSeed
import Typurs.Memo (captureMemoSnapshot, publishDagDefs, sameTypeRef, trimFileMemo, withDagDefs, withFileMemo, withMemoSnapshot, withTypeMemo)
import Typurs.Modules.Qualification as Qualification
import Typurs.Cycles as Cycles
import Typurs.CommentDirectives as Comments
import Typurs.Declarations (declarationsFor)
import Typurs.Demand as Demand
import Typurs.Directives (Reference, references, resolvePathReference, resolveTypes)
import Typurs.Project as Project
import Typurs.Emit (emit)
import Typurs.Exports as Exports
import Typurs.Graph as Graph
import Typurs.ImportConflicts as ImportConflicts
import Typurs.Modules (Surface, Edge, emptySurface, expose, link, linkWithIndex, BindingIndex, bindingIndex, directBindingIndex, lookupBindings, unresolved, withLocals)
import Typurs.ModuleResolution (resolveImport, javascriptName, isDeclaration, isJavaScript, isExternal, fileMode, commonJsDeclaration, missingExtension)
import Typurs.Package (Mode(..))
import Typurs.Parser.Modules (attributes, hasAttributes, resolutionMode, typePhase)
import Typurs.Options (Options)
import Typurs.Parallel (Batch, Output, Task, delayEffect, parBoth, parDag, parDagFork, parExplore, parTraverse, parallelism, prefetchAwait, prefetchSubmit, traceWorkers, tracePhase, traceSpan, withPrefetch, clearResolutions, reportVerified)
import Typurs.Parser (parse, parseRange, parseWithEnums)
import Typurs.Parser.Cursor (AttributeConstraint, Cursor(..), Dependency, History, Namespace(..), Parsed, history, staticDependency, stream)
import Typurs.Parser.DeclIndex (AmbientIndex, DeclIndex)
import Typurs.Parser.DeclIndex as DeclIndex
import Typurs.RegExp as RegExp
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Expr(..), FieldKind(..), Stmt(..), Type(..), TypeParam)
import Typurs.System as IO
import Typurs.Lookup as Lookup
import Typurs.NameIndex as Names
import Typurs.SharedMap (memoShared, newSharedMap)

-- In a cyclic module graph, `shared` can still hold this module's own
-- qualified declarations from an earlier pass (`#<key>#Name`). While
-- checking this module's own body, redirect those self-references to
-- the live unqualified local declarations so private class brands and
-- generic type identities agree between local code and cyclic imports.
sameTypeParam :: TypeParam -> TypeParam -> Boolean
sameTypeParam a b =
  a.name == b.name && a.at == b.at && a.modifier == b.modifier
    && a.constraintAt == b.constraintAt && a.defaultAt == b.defaultAt
    && (sameTypeRef a.constraint b.constraint || sameType a.constraint b.constraint)
    && (sameTypeRef a.defaultType b.defaultType || sameType a.defaultType b.defaultType)

sameAliasDef :: Definition -> Definition -> Boolean
sameAliasDef (AliasBody p1 t1 pos1 lvl1 i1) (AliasBody p2 t2 pos2 lvl2 i2) =
  pos1 == pos2 && lvl1 == lvl2 && i1 == i2
    && A.length p1 == A.length p2
    && (sameTypeRef t1 t2 || sameType t1 t2)
    && (A.null p1 || A.all identity (A.zipWith sameTypeParam p1 p2))
sameAliasDef _ _ = false

type SelfForwardItem = { name :: String, params :: Array TypeParam }

hasOwnPrefix :: String -> Definitions -> Boolean
hasOwnPrefix key defs =
  let prefix = "#" <> key <> "#"
  in case Map.lookupGE prefix defs of
       Just { key: k } -> CU.take (CU.length prefix) k == prefix
       Nothing -> false

collectSelfForwardItems :: Array Stmt -> Array SelfForwardItem
collectSelfForwardItems body =
  let collect acc = case _ of
        Block xs -> foldl collect acc xs
        Class cls | not (Set.member cls.name acc.seen) ->
          { seen: Set.insert cls.name acc.seen, items: List.Cons { name: cls.name, params: cls.params } acc.items }
        Alias _ name params _ _ | not (Set.member name acc.seen) ->
          { seen: Set.insert name acc.seen, items: List.Cons { name, params } acc.items }
        Var _ storage name _ _
          | (storage == "enum" || storage == "const-enum" || storage == "ambient-enum" || storage == "ambient-const-enum")
          , not (Set.member name acc.seen) ->
          { seen: Set.insert name acc.seen, items: List.Cons { name, params: [] } acc.items }
        _ -> acc
      built = foldl collect { seen: Set.empty, items: List.Nil } body
      candSet = built.seen
      candidates = A.fromFoldable (List.reverse built.items)
  in if A.null candidates then []
     else
       let insertCand n s = if Set.member n candSet then Set.insert n s else s
           addTps acc ps = foldl (\s p -> walkType (walkType (insertCand p.name s) p.constraint) p.defaultType) acc ps
           walkType acc = case _ of
             TFunction ps qs ret -> walkType (foldl (\s p -> walkType s p.ty) (addTps acc ps) qs) ret
             TMapped m -> walkType (walkType (walkType (insertCand m.name acc) m.keys) m.rename) m.value
             TConditional binder probe test yes no ->
               let s = if binder == "" then acc else insertCand binder acc
               in walkType (walkType (walkType (walkType s probe) test) yes) no
             TInference _ n bound -> walkType (insertCand n acc) bound
             TNamed _ _ args -> foldl (\s a -> walkType s a.ty) acc args
             TArray t -> walkType acc t
             TReadonlyArray t -> walkType acc t
             TSlot _ _ _ _ t -> walkType acc t
             TTuple _ ts -> foldl walkType acc ts
             TUnion ts -> foldl walkType acc ts
             TIntersection ts -> foldl walkType acc ts
             TKeyOf t -> walkType acc t
             TIndexed _ a b -> walkType (walkType acc a) b
             TTemplate _ ps -> foldl (\s p -> walkType s p.ty) acc ps
             TPredicate _ _ _ _ t -> walkType acc t
             TObject fs -> foldl (\s f -> walkType (case f.kind of
               ComputedKey _ k -> walkType s k
               ComputedMethod k -> walkType s k
               IndexKey _ k -> walkType s k
               AccessorKey a -> walkType (walkType s a.key) a.write
               ClassProperty _ _ info -> walkType s info.write
               _ -> s) f.ty) acc fs
             _ -> acc
           walkExpr acc = case _ of
             Arrow _ ps qs ret _ stmts -> foldl walkStmt (walkType (foldl (\s p -> walkType s p.ty) (addTps acc ps) qs) ret) stmts
             ClassExpr _ cls -> walkClass acc cls
             ObjectLit _ ps -> foldl (\s p -> walkExpr (walkType s p.computed) p.value) acc ps
             Spread _ e -> walkExpr acc e
             ArrayLit _ es -> foldl walkExpr acc es
             Optional e -> walkExpr acc e
             Chain _ _ e -> walkExpr acc e
             Member _ e _ -> walkExpr acc e
             Index _ a b -> walkExpr (walkExpr acc a) b
             New _ e args es -> foldl walkExpr (foldl (\s a -> walkType s a.ty) (walkExpr acc e) args) es
             Call _ e args es -> foldl walkExpr (foldl (\s a -> walkType s a.ty) (walkExpr acc e) args) es
             Unary _ _ e -> walkExpr acc e
             Binary _ _ _ a b -> walkExpr (walkExpr acc a) b
             Conditional _ a b c -> walkExpr (walkExpr (walkExpr acc a) b) c
             Cast _ e ty -> walkType (walkExpr acc e) ty
             Satisfies _ e ty -> walkType (walkExpr acc e) ty
             Instantiation _ e targs -> foldl (\s a -> walkType s a.ty) (walkExpr acc e) targs
             _ -> acc
           walkClass acc cls =
             let s1 = foldl (\s m -> walkExpr (walkType s m.ty) m.value) (addTps (walkType acc cls.parent) cls.params) cls.members
                 s2 = foldl walkType s1 cls.implements
                 s3 = foldl (\s b -> foldl walkStmt s b.body) s2 cls.staticBlocks
             in case cls.baseExpression of
               Just e -> walkExpr s3 e
               Nothing -> s3
           walkStmt acc = case _ of
             Var _ _ _ ty e -> walkExpr (walkType acc ty) e
             Destructure _ pat ty e -> walkExpr (walkType (walkExpr acc pat) ty) e
             Class cls -> walkClass acc cls
             Function _ _ ps qs ret _ stmts -> foldl walkStmt (walkType (foldl (\s p -> walkType s p.ty) (addTps acc ps) qs) ret) stmts
             Alias _ _ ps arg _ -> walkType (addTps acc ps) arg.ty
             Return _ e -> walkExpr acc e
             Expression e -> walkExpr acc e
             Block stmts -> foldl walkStmt acc stmts
             If cond a b -> foldl walkStmt (foldl walkStmt (walkExpr acc cond.expr) a) b
             Loop init cond step stmts -> foldl walkStmt (walkExpr (walkExpr (foldl walkStmt acc init) cond.expr) step) stmts
             ForEach _ _ _ e1 s1 e2 s2 -> foldl walkStmt (walkExpr (foldl walkStmt (walkExpr acc e1) s1) e2) s2
             Switch e cs -> foldl (\s c -> foldl walkStmt (walkExpr s c.test) c.body) (walkExpr acc e) cs
             Try a mb c -> foldl walkStmt (case mb of
               Just k -> foldl walkStmt (walkExpr (walkType acc k.ty) k.init) k.body
               Nothing -> acc) (a <> c)
             Throw e -> walkExpr acc e
             Labelled _ _ s -> walkStmt acc s
             _ -> acc
           shadowed = foldl walkStmt Set.empty body
       in if Set.isEmpty shadowed then candidates
          else A.filter (\item -> not (Set.member item.name shadowed)) candidates

applySelfForward :: String -> Array SelfForwardItem -> Definitions -> Definitions
applySelfForward key items defs
  | A.null items || not (hasOwnPrefix key defs) = defs
  | otherwise =
      let prefix = "#" <> key <> "#"
          forward table item =
            let full = prefix <> item.name
            in if not (Map.member full table) then table
               else
                 let args = map (\p -> { at: -1, ty: TNamed (-1) p.name [] }) item.params
                 in Map.insert full (AliasBody item.params (TNamed (-1) item.name args) (-1) (-1) false) table
      in foldl forward defs items

selfForward :: String -> Array Stmt -> Definitions -> Definitions
selfForward key body defs
  | not (hasOwnPrefix key defs) = defs
  | otherwise = applySelfForward key (collectSelfForwardItems body) defs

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
  , augmentOf :: Maybe { modName :: String, targetId :: String }
  }

type GlobalDelta =
  { id :: String
  , merge :: Set.Set String
  , types :: Array Binding
  , values :: Maybe (Array Binding)
  }

data ScriptDelta
  = ScriptInstallDelta Script.Installed
  | ScriptRecordExportsDelta String String S.Stream (List.List Namespace)

type ResolvedEdge =
  { depAt :: Int
  , depMode :: Mode
  , spec :: String
  , path :: Maybe String
  , configured :: Boolean
  , depPath :: String
  , targetKey :: String
  }

data EdgeLookup
  = EdgeEmpty
  | EdgeArr (Array ResolvedEdge)
  | EdgeMap (Map.Map Int ResolvedEdge)

buildEdgeLookup :: Array ResolvedEdge -> EdgeLookup
buildEdgeLookup arr
  | A.null arr = EdgeEmpty
  | A.length arr <= 16 = EdgeArr arr
  | otherwise = EdgeMap (A.foldl (\m e -> Map.insert e.depAt e m) Map.empty arr)

lookupEdge :: Int -> EdgeLookup -> Maybe ResolvedEdge
lookupEdge _ EdgeEmpty = Nothing
lookupEdge at (EdgeMap m) = Map.lookup at m
lookupEdge at (EdgeArr arr) = go 0
  where
  go i = case A.index arr i of
    Nothing -> Nothing
    Just e -> if e.depAt == at then Just e else go (i + 1)

type AmbientValues =
  { values :: Array Binding
  , names :: Names.Index Unit
  , globalNames :: Names.Index Unit
  , seed :: ValueSeed
  }

makeAmbientValues :: Map.Map String String -> Definitions -> Array Binding -> AmbientValues
makeAmbientValues kinds shared vals =
  { values: vals, names: Names.fromKeys (map _.name vals), globalNames: Qualification.collectGlobalNames shared, seed: makeValueSeed kinds vals }

type PendingFileCheck =
  { key :: String
  , pending :: Array PendingBody
  , finalize :: Maybe Graph -> Maybe Definitions -> Array (Array Diagnostic) -> { errors :: Array String, declarationError :: String }
  , rebase :: Maybe (Definitions -> Array PendingBody)
  , allDeferred :: Boolean
  , needsRebase :: Boolean
  }

type Cache = { lookup :: Lookup.Cache, libDir :: String, nodeIdx :: Names.Index Int, parsedArr :: Array Input, nodeArr :: Array DiscoveredNode, graph :: Graph, graphOverlay :: Graph, remaining :: Int, prepared :: Int, registry :: Ambient.Registry, routes :: Ambient.Routes, fragments :: Ambient.Fragments, ambient :: Map.Map String (Array Binding), scripts :: Script.State, ambientValues :: Maybe AmbientValues, umd :: Umd.Registry, shared :: Definitions, deferred :: Set.Set String, invalidated :: Graph, seed :: Graph, cycles :: Set.Set String, inference :: Cycles.Graph, problems :: Cycles.Problems, block :: Set.Set String, trackDelta :: Boolean, isSinkNode :: Boolean, skipSharedInsert :: Boolean, deferBodies :: Boolean, deferSink :: Boolean, provisionalP1 :: Boolean, batchAmbient :: Boolean, pendingChecks :: List.List PendingFileCheck, sharedDelta :: List.List (Tuple String Definition), ambientDelta :: List.List AmbientDelta, globalDelta :: List.List GlobalDelta, scriptDelta :: List.List ScriptDelta, umdDelta :: List.List Umd.Registry, selfDeferred :: Boolean, deltaOverflow :: Boolean, skipRef :: Set.Set String, prePublishedAugs :: Set.Set String, plans :: Map.Map String Demand.ModulePlan, ambientPlans :: Map.Map String (Map.Map Int Demand.AmbientBlockPlan) }

initialShared :: Options -> Definitions
initialShared opts =
  let hasDomLib = A.any (\l ->
        let s = toLower l
        in s == "dom" || CU.take 4 s == "dom." || s == "webworker" || CU.take 10 s == "webworker." || CU.takeRight 5 s == ".full") opts.libs
      hasEs2025Iter = A.any (\l ->
        let s = toLower l
        in CU.take 6 s == "es2025" || s == "esnext" || s == "esnext.iterator" || s == "esnext.full" || s == "esnext.collection") opts.libs
      hasDisposeLib = A.any (\l ->
        let s = toLower l
        in CU.take 6 s == "es2025" || CU.take 6 s == "es2026" || s == "esnext" || s == "esnext.disposable" || s == "esnext.full" || contains (Pattern "disposable") s) opts.libs
      s0 = if not (A.null opts.libs) && not hasDomLib
           then Map.singleton "@lib#nodom" StaticParameter
           else Map.empty
      s1 = if not (A.null opts.libs) && not hasEs2025Iter
           then Map.insert "@lib#noes2025iter" StaticParameter s0
           else s0
  in if not (A.null opts.libs) && not hasDisposeLib
     then Map.insert "@lib#nodispose" StaticParameter s1
     else s1

start :: Options -> Lookup.Cache -> Int -> Cache
start opts lookup remaining = { lookup, libDir: "", nodeIdx: Names.fromPairs [], parsedArr: [], nodeArr: [], graph: Map.empty, graphOverlay: Map.empty, remaining, prepared: 0, registry: Map.empty, routes: Ambient.emptyRoutes, fragments: Map.empty, ambient: Map.empty, scripts: Script.empty, ambientValues: Nothing, umd: Map.empty, shared: initialShared opts, deferred: Set.empty, invalidated: Map.empty, seed: Map.empty, cycles: Set.empty, inference: Map.empty, problems: Map.empty, block: Set.empty, trackDelta: false, isSinkNode: false, skipSharedInsert: false, deferBodies: false, deferSink: false, provisionalP1: false, batchAmbient: false, pendingChecks: List.Nil, sharedDelta: List.Nil, ambientDelta: List.Nil, globalDelta: List.Nil, scriptDelta: List.Nil, umdDelta: List.Nil, selfDeferred: false, deltaOverflow: false, skipRef: Set.empty, prePublishedAugs: Set.empty, plans: Map.empty, ambientPlans: Map.empty }

isBuiltinLib :: String -> Boolean
isBuiltinLib raw =
  let s = toLower raw
      starts p = CU.take (CU.length p) s == p
      isFull = CU.takeRight 5 s == ".full"
  in not isFull &&
     (s == "es5" || s == "es6" || s == "es7"
      || s == "decorators" || s == "decorators.legacy" || s == "esnext.decorators"
      || starts "es2015" || starts "es2016" || starts "es2017" || starts "es2018"
      || starts "es2019" || starts "es2020" || starts "es2021" || starts "es2022")

libFileName :: String -> String
libFileName raw = case toLower raw of
  "lib" -> "lib.d.ts"
  "es6" -> "lib.es2015.d.ts"
  "es7" -> "lib.es2016.d.ts"
  other -> "lib." <> other <> ".d.ts"

parentDirOf :: String -> String
parentDirOf p = case CU.lastIndexOf (Pattern "/") p of
  Just i | i > 0 -> CU.take i p
  _ -> ""

findLibDir :: String -> Effect String
findLibDir owner = do
  exe0 <- IO.exePath
  exe <- if exe0 == "" then pure "" else IO.canonical exe0
  fromExe <- walkExe 10 (parentDirOf exe)
  if fromExe /= "" then pure fromExe
  else do
    canonOwner <- if owner == "" then pure "" else IO.canonical owner
    walkNodeModules 12 (parentDirOf canonOwner)
  where
  walkExe n dir
    | n <= 0 || dir == "" = pure ""
    | otherwise = do
        let c1 = dir <> "/lib"
        ok1 <- IO.fileExists (c1 <> "/lib.es5.d.ts")
        if ok1 then pure c1
        else do
          let c2 = dir <> "/TypeScript/tsc/internal/bundled/libs"
          ok2 <- IO.fileExists (c2 <> "/lib.es5.d.ts")
          if ok2 then pure c2
          else walkExe (n - 1) (parentDirOf dir)
  walkNodeModules n dir
    | n <= 0 || dir == "" = pure ""
    | otherwise = do
        let c = dir <> "/node_modules/typescript/lib"
        ok <- IO.fileExists (c <> "/lib.es5.d.ts")
        if ok then pure c
        else walkNodeModules (n - 1) (parentDirOf dir)

resolveLibFile :: Lookup.Cache -> String -> String -> Effect (Maybe String)
resolveLibFile lookup libDir name
  | libDir == "" || isBuiltinLib name = pure Nothing
  | otherwise = do
      let candidate = libDir <> "/" <> libFileName name
      ok <- Lookup.fileExists lookup candidate
      pure (if ok then Just candidate else Nothing)

-- Execute pure parallel class-method batches yielded by `CheckStep` across
-- worker threads with a warm MemoSnapshot, preserving exact declaration order.
runCheckStepPar :: forall a. CheckStep a -> Effect a
runCheckStepPar (CheckDone x) = pure x
runCheckStepPar (CheckFork thunks k) = do
  let n = A.length thunks
      snap = captureMemoSnapshot 0
  results <-
    if n <= 10 then
      parTraverse (\f -> pure (withMemoSnapshot snap f)) thunks
    else do
      let nBuckets = min 10 (max 4 (n / 3))
          indexed = A.mapWithIndex Tuple thunks
          buckets = ST.run do
            bs <- STA.unsafeThaw (A.replicate nBuckets [])
            ST.for 0 n \i -> case A.index indexed i of
              Nothing -> pure unit
              Just it -> void (STA.modify (mod i nBuckets) (\arr -> A.snoc arr it) bs)
            STA.unsafeFreeze bs
      nested <- parTraverse (\b -> pure (withMemoSnapshot snap (\_ -> map (\(Tuple idx f) -> Tuple idx (f unit)) b))) buckets
      let flat = A.concat nested
      pure (ST.run do
        out <- STA.unsafeThaw (A.replicate n Nothing)
        ST.for 0 (A.length flat) \i -> case A.index flat i of
          Just (Tuple idx v) -> void (STA.poke idx (Just v) out)
          Nothing -> pure unit
        arr <- STA.unsafeFreeze out
        pure (A.mapMaybe identity arr))
  runCheckStepPar (k results)
runCheckStepPar (CheckForkSeeds thunks k) = do
  let snap = captureMemoSnapshot 0
  results <- parTraverse (\f -> pure (withMemoSnapshot snap f)) thunks
  runCheckStepPar (k results)

-- Execute deferred pure function-body checks in parallel (sorted heaviest-first
-- for balanced load across workers) and finalize each file's diagnostics in exact
-- source order.
runPendingChecks :: Cache -> Effect Cache
runPendingChecks = runPendingChecksWith Nothing

runPendingChecksWith :: Maybe Definitions -> Cache -> Effect Cache
runPendingChecksWith mbOverlay cache =
  let checks = A.fromFoldable (List.reverse cache.pendingChecks)
  in if A.null checks then pure (cache { pendingChecks = List.Nil })
     else do
       resolvedPending <- case mbOverlay of
         Nothing -> pure (map _.pending checks)
         Just ov | Map.isEmpty ov -> pure (map _.pending checks)
         Just ov ->
           let resolveOne fc = case fc.rebase of
                 Just reb | fc.needsRebase -> reb ov
                 _ -> fc.pending
               nReb = A.length (A.filter (\fc -> fc.needsRebase && isJust fc.rebase) checks)
           in if nReb == 0 then pure (map _.pending checks)
              else traceSpan ("cyc-rebase(" <> show nReb <> ")")
                if A.length checks >= 8 then
                  let nCh = min 10 (A.length checks)
                      stride = max 1 ((A.length checks + nCh - 1) / nCh)
                      splitCh i acc
                        | i >= A.length checks = A.fromFoldable (List.reverse acc)
                        | otherwise = splitCh (i + stride) (List.Cons (A.slice i (min (A.length checks) (i + stride)) checks) acc)
                  in map A.concat (parTraverse (\ch -> pure (map resolveOne ch)) (splitCh 0 List.Nil))
                else pure (map resolveOne checks)
       let fileGroups = A.zipWith (\fi pbs ->
             let items = A.mapWithIndex (\bi pb -> { fi, bi, weight: pb.weight, run: pb.run }) pbs
                 w = A.foldl (\acc it -> acc + it.weight) 0 items
             in { items, weight: w }) (A.mapWithIndex (\fi _ -> fi) checks) resolvedPending
           nItems = A.foldl (\acc g -> acc + A.length g.items) 0 fileGroups
           totalWeight = A.foldl (\acc g -> acc + g.weight) 0 fileGroups
           shouldPar = (A.length checks >= 2 && nItems >= 4 && totalWeight >= 20)
             || (nItems >= 2 && totalWeight >= 40)
           runItem it = delayEffect (\_ -> { fi: it.fi, bi: it.bi, errs: it.run unit })
       results <-
         if nItems == 0 then pure []
         else if not shouldPar then
           traverseEffect runItem (A.concatMap _.items fileGroups)
         else do
           -- Keep each file's thunks grouped on the same worker for defs_ptr
           -- memo locality, splitting only heavy files into balanced sub-units.
           let maxUnitW = max 40 (min 200 (totalWeight / 60))
               splitGroup g
                 | A.null g.items = []
                 | g.weight <= maxUnitW || A.length g.items <= 1 = [g]
                 | otherwise =
                     let sorted = A.sortBy (\a b -> compare b.weight a.weight) g.items
                         k = min 12 (min (A.length sorted) (max 2 ((g.weight + maxUnitW - 1) / maxUnitW)))
                     in ST.run do
                          bs <- STA.unsafeThaw (A.replicate k [])
                          ws <- STA.unsafeThaw (A.replicate k 0)
                          ST.for 0 (A.length sorted) \i -> case A.index sorted i of
                            Nothing -> pure unit
                            Just it -> do
                              bestRef <- STRef.new 0
                              bestWRef <- STRef.new 2147483647
                              ST.for 0 k \b -> do
                                bw <- fromMaybe 0 <$> STA.peek b ws
                                bestW <- STRef.read bestWRef
                                when (bw < bestW) do
                                  _ <- STRef.write b bestRef
                                  void (STRef.write bw bestWRef)
                              best <- STRef.read bestRef
                              _ <- STA.modify best (\arr -> A.snoc arr it) bs
                              void (STA.modify best (_ + it.weight) ws)
                          bArr <- STA.unsafeFreeze bs
                          wArr <- STA.unsafeFreeze ws
                          pure (A.mapMaybe (\(Tuple items w) -> if A.null items then Nothing else Just { items, weight: w }) (A.zipWith Tuple bArr wArr))
               units = A.sortBy (\a b -> compare b.weight a.weight) (A.concatMap splitGroup fileGroups)
               runUnit u = delayEffect (\_ -> map (\it -> { fi: it.fi, bi: it.bi, errs: it.run unit }) u.items)
           nested <- parTraverse runUnit units
           pure (A.concat nested)
       let byFile = A.foldl (\m r -> Map.insertWith Map.union r.fi (Map.singleton r.bi r.errs) m) Map.empty results
           finalGraph = cache.graph
           finalShared = cache.shared
           finOne (Tuple fi fc) =
             let fileMap = fromMaybe Map.empty (Map.lookup fi byFile)
                 chunks = A.mapWithIndex (\bi _ -> fromMaybe [] (Map.lookup bi fileMap)) fc.pending
                 fin = fc.finalize (Just finalGraph) (Just finalShared) chunks
             in Tuple fc.key fin
           indexedChecks = A.mapWithIndex Tuple checks
       finResults <-
         if A.length checks >= 8 then
           let nCh = min 10 (A.length checks)
               stride = max 1 ((A.length checks + nCh - 1) / nCh)
               splitCh i acc
                 | i >= A.length checks = A.fromFoldable (List.reverse acc)
                 | otherwise = splitCh (i + stride) (List.Cons (A.slice i (min (A.length checks) (i + stride)) indexedChecks) acc)
           in map A.concat (parTraverse (\ch -> pure (map finOne ch)) (splitCh 0 List.Nil))
         else pure (map finOne indexedChecks)
       let updatedGraph = A.foldl (\acc (Tuple fk fin) ->
             Map.update (\entry -> Just (entry { output = entry.output { errors = fin.errors, declarationError = fin.declarationError } })) fk acc) finalGraph finResults
       pure (cache { graph = updatedGraph, pendingChecks = List.Nil })

lookupByIdx :: forall a. Names.Index Int -> Array a -> String -> Maybe a
lookupByIdx idx arr k = Names.lookup k idx >>= A.index arr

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
  | otherwise = do
      let eligible file = not (isDeclaration file) && CU.takeRight 3 file == ".ts"
          cands = A.filter eligible opts.files
      if A.length cands < 16 then foldM visit [] cands
      else goBatches [] 0 cands
  where
  typeStatement (Alias _ _ _ _ _) = true
  typeStatement _ = false
  chunkSize = max 128 (width + 1)
  skipLeadingTrivia txt =
    let len = CU.length txt
        go i
          | i >= len = i
          | otherwise = case CU.charAt i txt of
              Just ' ' -> go (i + 1)
              Just '\t' -> go (i + 1)
              Just '\r' -> go (i + 1)
              Just '\n' -> go (i + 1)
              Just '/' -> case CU.charAt (i + 1) txt of
                Just '/' -> skipLine (i + 2)
                Just '*' -> skipBlock (i + 2)
                _ -> i
              _ -> i
        skipLine i
          | i >= len = len
          | CU.charAt i txt == Just '\n' = go (i + 1)
          | otherwise = skipLine (i + 1)
        skipBlock i
          | i + 1 >= len = len
          | CU.charAt i txt == Just '*' && CU.charAt (i + 1) txt == Just '/' = go (i + 2)
          | otherwise = skipBlock (i + 1)
    in go 0
  startsWithModuleDecl txt =
    let i = skipLeadingTrivia txt
        head6 = CU.slice i (i + 6) txt
        nextCh = CU.charAt (i + 6) txt
        isSpaceOrPunct = case nextCh of
          Just ' ' -> true
          Just '\t' -> true
          Just '\r' -> true
          Just '\n' -> true
          Just '{' -> true
          Just '*' -> true
          Just '"' -> true
          Just '\'' -> true
          _ -> false
    in (head6 == "import" || head6 == "export") && isSpaceOrPunct
  probe file = do
    source <- IO.readText file
    -- Avoid parsing roots that begin with an obvious module marker.
    -- An import expression still receives full script handling in load.
    if source.error /= "" || startsWithModuleDecl source.text then pure false
    else do
      let tokens = S.scanProgram source.text
          parsed = parse false false false (allowDefer opts) tokens
          h = history parsed.rest
          closed = S.issueCode tokens == 0 && h.problem.code == 0 &&
                   List.null h.imports && List.null h.cold.meta && List.null h.exports &&
                   List.null h.clauses && List.null h.namespaces && A.null (references tokens)
      pure (closed && (not typesOnly || A.all typeStatement parsed.node))
  visit files file
    | A.length files > width = pure files
    | otherwise = do
        ok <- probe file
        pure (if ok then A.snoc files file else files)
  goBatches acc offset cands
    | A.length acc > width || offset >= A.length cands = pure acc
    | otherwise = do
        let chunk = A.slice offset (offset + chunkSize) cands
        flags <- parTraverse probe chunk
        let takeOne st idx =
              if A.length st > width then st
              else case A.index flags idx, A.index chunk idx of
                Just true, Just file -> A.snoc st file
                _, _ -> st
            next = foldl takeOne acc (A.range 0 (A.length chunk - 1))
        goBatches next (offset + chunkSize) cands

type DiscoveredNode =
  { key :: String
  , path :: String
  , file :: String
  , fileMode :: Maybe Mode
  , external :: Boolean
  , declaration :: Boolean
  , isScript :: Boolean
  , contributor :: Boolean
  , hasGlobalBlock :: Boolean
  , pureAmbient :: Boolean
  , pureRefBarrel :: Boolean
  , pureUmd :: Boolean
  , cleanSyntax :: Boolean
  , ambientNames :: Array String
  , umdNames :: Array String
  , augTargets :: Array String
  , hasGlobalAccess :: Boolean
  , reexports :: Boolean
  , deps :: Array String
  , edges :: Array Demand.EdgeInfo
  , resolvedEdges :: Array ResolvedEdge
  , edgeLookup :: EdgeLookup
  , pre :: Demand.Precomputed
  }

type RawEdge =
  { depAt :: Int
  , depMode :: Mode
  , resPath :: Maybe String
  , resConfigured :: Boolean
  , targetPath :: Maybe String
  , targetIdx :: Int
  , spec :: String
  , bare :: Boolean
  , forward :: Boolean
  , star :: Boolean
  , typeOnly :: Boolean
  , names :: Array { at :: Int, source :: String, local :: String }
  }

type RawTarget =
  { depPath :: String
  , nextFile :: String
  , nextExternal :: Boolean
  , pkgEntry :: Boolean
  }

type PendingDep =
  { depAt :: Int
  , depMode :: Mode
  , spec :: String
  , bare :: Boolean
  , forward :: Boolean
  , star :: Boolean
  , typeOnly :: Boolean
  , names :: Array { at :: Int, source :: String, local :: String }
  }

data ExploreItem
  = ExploreFile
      { path :: String
      , file :: String
      , external :: Boolean
      }
  | ExploreDepChunk
      { chunkKey :: String
      , ownerPath :: String
      , ownerFile :: String
      , ownerExternal :: Boolean
      , chunkIdx :: Int
      , deps :: Array PendingDep
      }
  | ExploreRefChunk
      { chunkKey :: String
      , ownerPath :: String
      , ownerFile :: String
      , ownerExternal :: Boolean
      , chunkIdx :: Int
      , refs :: Array Reference
      }

type RawEdgeChunk =
  { ownerPath :: String
  , chunkIdx :: Int
  , ok :: Boolean
  , targets :: Array RawTarget
  , edges :: Array RawEdge
  }

data ExploreResult
  = RawFile RawDiscovered (Array ExploreItem)
  | RawChunk RawEdgeChunk

type ResolvedIndices =
  { targetIdx :: Array Int
  , augIdx :: Array Int
  }

type RawDiscovered =
  { path :: String
  , file :: String
  , fileMode :: Maybe Mode
  , external :: Boolean
  , declaration :: Boolean
  , isScript :: Boolean
  , contributor :: Boolean
  , hasGlobalBlock :: Boolean
  , pureAmbient :: Boolean
  , pureRefBarrel :: Boolean
  , pureUmd :: Boolean
  , cleanSyntax :: Boolean
  , ambientNames :: Array String
  , umdNames :: Array String
  , augPaths :: Array String
  , hasGlobalAccess :: Boolean
  , reexports :: Boolean
  , input :: Input
  , pre :: Demand.Precomputed
  , targets :: Array RawTarget
  , rawEdges :: Array RawEdge
  }

type Discovery =
  { nodeArr :: Array DiscoveredNode
  , parsedArr :: Array Input
  , nodeIdx :: Names.Index Int
  , order :: Array String
  , lookup :: Lookup.Cache
  }

assembleRawResults :: Array ExploreResult -> { files :: Array RawDiscovered, idx :: Names.Index Int }
assembleRawResults explored = ST.run do
  filesArr <- STA.new
  chunksArr <- STA.new
  ST.foreach explored \res -> case res of
    RawFile r _ -> do
      _ <- STA.push r filesArr
      pure unit
    RawChunk c -> do
      _ <- STA.push c chunksArr
      pure unit
  files0 <- STA.unsafeFreeze filesArr
  chunks <- STA.unsafeFreeze chunksArr
  let idx = Names.fromPairs (A.mapWithIndex (\i r -> Tuple r.path i) files0)
  if A.null chunks then pure { files: files0, idx }
  else do
    let nFiles = A.length files0
    slots <- STA.unsafeThaw (A.replicate nFiles ([] :: Array RawEdgeChunk))
    ST.foreach chunks \c -> case Names.lookup c.ownerPath idx of
      Just fi -> do
        mCur <- STA.peek fi slots
        let next = case mCur of
              Just cur -> A.snoc cur c
              Nothing -> [c]
        _ <- STA.poke fi next slots
        pure unit
      Nothing -> pure unit
    filesMut <- STA.unsafeThaw files0
    ST.for 0 nFiles \fi -> do
      mCs <- STA.peek fi slots
      case mCs of
        Just cs | not (A.null cs) -> do
          mF <- STA.peek fi filesMut
          case mF of
            Just f -> do
              let sorted = A.sortBy (\a b -> compare a.chunkIdx b.chunkIdx) cs
              tArr <- STA.new
              eArr <- STA.new
              ST.foreach f.targets \t -> do
                _ <- STA.push t tArr
                pure unit
              ST.foreach f.rawEdges \e -> do
                _ <- STA.push e eArr
                pure unit
              ST.foreach sorted \c -> do
                baseOff <- STA.length tArr
                ST.foreach c.targets \t -> do
                  _ <- STA.push t tArr
                  pure unit
                ST.foreach c.edges \e -> do
                  let shifted = if e.targetIdx >= 0 then e { targetIdx = e.targetIdx + baseOff } else e
                  _ <- STA.push shifted eArr
                  pure unit
              ts <- STA.unsafeFreeze tArr
              es <- STA.unsafeFreeze eArr
              let allOk = A.all _.ok sorted
                  updated =
                    if allOk then f { targets = ts, rawEdges = es }
                    else f { targets = ts, rawEdges = es, cleanSyntax = false, pureAmbient = false, pureRefBarrel = false, pureUmd = false, pre = Demand.emptyPrecomputed }
              _ <- STA.poke fi updated filesMut
              pure unit
            Nothing -> pure unit
        _ -> pure unit
    files <- STA.unsafeFreeze filesMut
    pure { files, idx }

-- Discover and parse the reachable dependency graph once before checking.
-- Workers pull files (and chunked import lists of large barrel files) from a
-- barrier-free concurrent worklist, sharing lock-free filesystem tables, then a
-- deterministic BFS assigns canonical module IDs and discovery order.
discoverReachable :: Options -> Lookup.Cache -> String -> String -> Array String -> Effect Discovery
discoverReachable opts initialLookup libDir owner files = do
  libSeeds <-
    if libDir == "" || A.null opts.libs then pure []
    else do
      resolved <- traverseEffect (\name -> do
        res <- resolveLibFile initialLookup libDir name
        pure (map (\file -> { file, external: true }) res)) opts.libs
      pure (A.catMaybes resolved)
  typeSeeds <-
    if A.length opts.typePackages >= 2 then do
      resolved <- parTraverse (\name -> do
        res <- resolveTypes initialLookup opts owner name
        pure (map (\file -> { file, external: true }) res)) opts.typePackages
      pure (A.catMaybes resolved)
    else do
      let enqueueType acc name = do
            res <- resolveTypes initialLookup opts owner name
            pure (case res of
              Just file -> A.snoc acc { file, external: true }
              Nothing -> acc)
      foldEffect enqueueType [] opts.typePackages
  let fileSeeds = map (\file -> { file, external: false }) files
      rawFrontier = libSeeds <> typeSeeds <> fileSeeds
      prepSeed item = do
        path <- Lookup.canonical initialLookup item.file
        pure { path, file: item.file, external: item.external }
  initialSeeds <-
    if A.length rawFrontier >= 4 then parTraverse prepSeed rawFrontier
    else traverseEffect prepSeed rawFrontier
  -- parExplore pops LIFO from the shared stack. Place package-entry targets
  -- last so they pop first and launch deep external subgraphs immediately.
  let seedPathIdx = Names.fromKeys (map _.path initialSeeds)
      keyOf = case _ of
        ExploreFile f -> f.path
        ExploreDepChunk c -> c.chunkKey
        ExploreRefChunk c -> c.chunkKey
      toWork t = ExploreFile { path: t.depPath, file: t.nextFile, external: t.nextExternal }
      targetsToWork ts =
        let fresh = A.filter (\t -> not (Names.member t.depPath seedPathIdx)) ts
            rels = A.mapMaybe (\t -> if t.pkgEntry then Nothing else Just (toWork t)) fresh
            pkgs = A.mapMaybe (\t -> if t.pkgEntry then Just (toWork t) else Nothing) fresh
        in A.reverse rels <> A.reverse pkgs
      nextOf = case _ of
        RawFile r chunks ->
          if A.null chunks then targetsToWork r.targets
          else if A.null r.targets then A.reverse chunks
          else targetsToWork r.targets <> A.reverse chunks
        RawChunk c -> targetsToWork c.targets
      mergeLookups _ = pure unit
      nExtSeeds = A.length libSeeds + A.length typeSeeds
      seedItems = map ExploreFile (A.drop nExtSeeds initialSeeds <> A.take nExtSeeds initialSeeds)
      allowDepChunks = A.length rawFrontier < 64
  explored <- parExplore (Lookup.fork initialLookup) keyOf (inspectOne allowDepChunks) nextOf mergeLookups seedItems
  tracePhase ("disc-explore (" <> show (A.length explored) <> ")")
  let assembled = assembleRawResults explored
      rawResults = assembled.files
      rawIdx = assembled.idx
      resolveOneIdx r =
        { targetIdx: map (\t -> fromMaybe (-1) (Names.lookup t.depPath rawIdx)) r.targets
        , augIdx: map (\dp -> fromMaybe (-1) (Names.lookup dp rawIdx)) r.augPaths
        }
  idxByFile <-
    let nRaw = A.length rawResults
    in if nRaw < 256 then pure (map resolveOneIdx rawResults)
       else do
         let stride = max 128 ((nRaw + 15) / 16)
             mkRawCh i acc
               | i >= nRaw = A.fromFoldable (List.reverse acc)
               | otherwise = mkRawCh (i + stride) (List.Cons (A.slice i (min nRaw (i + stride)) rawResults) acc)
         map A.concat (parTraverse (\ch -> pure (map resolveOneIdx ch)) (mkRawCh 0 List.Nil))
  let initFrontier = A.mapMaybe (\s -> Names.lookup s.path rawIdx) initialSeeds
      bfs = walkDiscoveredOrder rawResults idxByFile initialLookup.ids.seed initFrontier
  tracePhase ("disc-walk (" <> show (A.length bfs.orderRIdx) <> ")")
  let nOrd = A.length bfs.orderRIdx
      allIdPairs = if Map.isEmpty bfs.extraIdMap then bfs.idPairs else bfs.idPairs <> (Map.toUnfoldable bfs.extraIdMap :: Array (Tuple String String))
      buildAllNodes =
        if nOrd >= 64 then do
          let mkOrdChunks i acc
                | i >= nOrd = A.fromFoldable (List.reverse acc)
                | otherwise = mkOrdChunks (i + 64) (List.Cons (A.slice i (min nOrd (i + 64)) bfs.orderRIdx) acc)
          built <- parTraverse (\ch -> pure (buildDiscoveredChunk rawResults idxByFile bfs.idArr bfs.bfsPosArr bfs.extraIdMap ch)) (mkOrdChunks 0 List.Nil)
          pure { nodeArr: A.concatMap _.nodes built, parsedArr: A.concatMap _.parsed built }
        else
          let one = buildDiscoveredChunk rawResults idxByFile bfs.idArr bfs.bfsPosArr bfs.extraIdMap bfs.orderRIdx
          in pure { nodeArr: one.nodes, parsedArr: one.parsed }
      buildIndices =
        if nOrd >= 64 then
          parBoth (pure (Names.fromPairs (A.mapWithIndex (\i k -> Tuple k i) bfs.order))) (pure (Names.fromPairs allIdPairs))
        else
          pure (Tuple (Names.fromPairs (A.mapWithIndex (\i k -> Tuple k i) bfs.order)) (Names.fromPairs allIdPairs))
      buildNodesAndFreeze =
        if nOrd >= 64 then parBoth buildAllNodes (Lookup.freezeTables initialLookup)
        else do
          bn <- buildAllNodes
          fr <- Lookup.freezeTables initialLookup
          pure (Tuple bn fr)
  Tuple (Tuple builtNodes frozenTables) (Tuple nodeIdx idIdx) <-
    if nOrd >= 64 then parBoth buildNodesAndFreeze buildIndices
    else do
      bnf <- buildNodesAndFreeze
      ix <- buildIndices
      pure (Tuple bnf ix)
  frozen <- Lookup.withSeedIds frozenTables idIdx bfs.nextId
  pure { nodeArr: builtNodes.nodeArr, parsedArr: builtNodes.parsedArr, nodeIdx, order: bfs.order, lookup: frozen }
  where
  hasNestedGlobal (Namespace n) = n.name == "@global" || any hasNestedGlobal n.children
  isEmptyBlock (Block []) = true
  isEmptyBlock _ = false
  isRelativeSpec name = name == "." || name == ".." ||
    A.any (\prefix -> CU.take (CU.length prefix) name == prefix) ["./", "../", ".\\", "..\\", "/"]
  resolvePendingDep workerLookup ownerFile ownerExternal acc dep = do
    res <- resolveImport workerLookup opts dep.depMode ownerFile dep.spec
    case res.path of
      Just targetFile | not (isJavaScript targetFile) -> do
        depPath <- Lookup.canonical workerLookup targetFile
        let packageEntry = isExternal dep.spec targetFile
            nextFile = if packageEntry then depPath else targetFile
            edge = { depAt: dep.depAt, depMode: dep.depMode, resPath: Just targetFile, resConfigured: res.configured, targetPath: Just depPath, targetIdx: acc.nTargets, spec: dep.spec, bare: dep.bare, forward: dep.forward, star: dep.star, typeOnly: dep.typeOnly, names: dep.names }
        pure { targets: List.Cons { depPath, nextFile, nextExternal: ownerExternal || packageEntry, pkgEntry: packageEntry } acc.targets
             , nTargets: acc.nTargets + 1
             , edges: List.Cons edge acc.edges }
      Nothing ->
        let edge = { depAt: dep.depAt, depMode: dep.depMode, resPath: Nothing, resConfigured: res.configured, targetPath: Nothing, targetIdx: -1, spec: dep.spec, bare: dep.bare, forward: dep.forward, star: dep.star, typeOnly: dep.typeOnly, names: dep.names }
        in pure (acc { edges = List.Cons edge acc.edges })
      Just targetFile ->
        let edge = { depAt: dep.depAt, depMode: dep.depMode, resPath: Just targetFile, resConfigured: res.configured, targetPath: Nothing, targetIdx: -1, spec: dep.spec, bare: dep.bare, forward: dep.forward, star: dep.star, typeOnly: dep.typeOnly, names: dep.names }
        in pure (acc { edges = List.Cons edge acc.edges })
  resolveOneRef workerLookup ownerFile ownerExternal acc ref
    | ref.kind == "invalid" = pure (acc { ok = false })
    | ref.kind == "lib" =
        if libDir == "" then pure acc
        else do
          res <- resolveLibFile workerLookup libDir ref.name
          case res of
            Nothing -> pure acc
            Just targetFile -> do
              depPath <- Lookup.canonical workerLookup targetFile
              pure (acc { targets = List.Cons { depPath, nextFile: targetFile, nextExternal: true, pkgEntry: true } acc.targets, nTargets = acc.nTargets + 1 })
    | otherwise = do
        let types = ref.kind == "types"
        res <- if types then resolveTypes workerLookup opts ownerFile ref.name else resolvePathReference ownerFile ref.name
        case res of
          Nothing -> pure (acc { ok = false })
          Just targetFile -> do
            depPath <- Lookup.canonical workerLookup targetFile
            pure (acc { targets = List.Cons { depPath, nextFile: targetFile, nextExternal: ownerExternal || types, pkgEntry: types } acc.targets, nTargets = acc.nTargets + 1 })
  mkRefChunks ownerPath ownerFile ownerExternal refs =
    let nRefs = A.length refs
        stride = max 6 ((nRefs + 7) / 8)
        go i cIdx acc
          | i >= nRefs = A.fromFoldable (List.reverse acc)
          | otherwise =
              let chunk = ExploreRefChunk
                    { chunkKey: "\x00rchunk\x00" <> ownerPath <> "\x00" <> show cIdx
                    , ownerPath, ownerFile, ownerExternal, chunkIdx: cIdx
                    , refs: A.slice i (min nRefs (i + stride)) refs
                    }
              in go (i + stride) (cIdx + 1) (List.Cons chunk acc)
    in go 0 0 List.Nil
  mkDepChunks ownerPath ownerFile ownerExternal startIdx pendingArr =
    let nPending = A.length pendingArr
        stride = max 12 ((nPending + 7) / 8)
        go i cIdx acc
          | i >= nPending = A.fromFoldable (List.reverse acc)
          | otherwise =
              let chunk = ExploreDepChunk
                    { chunkKey: "\x00chunk\x00" <> ownerPath <> "\x00" <> show cIdx
                    , ownerPath, ownerFile, ownerExternal, chunkIdx: cIdx
                    , deps: A.slice i (min nPending (i + stride)) pendingArr
                    }
              in go (i + stride) (cIdx + 1) (List.Cons chunk acc)
    in go 0 startIdx List.Nil
  emptyNodeIdx = Names.fromPairs [] :: Names.Index Int
  inspectOne _ workerLookup (ExploreRefChunk c) = do
    afterChunk <- foldEffect (resolveOneRef workerLookup c.ownerFile c.ownerExternal) { targets: List.Nil, nTargets: 0, ok: true } c.refs
    pure (RawChunk
      { ownerPath: c.ownerPath
      , chunkIdx: c.chunkIdx
      , ok: afterChunk.ok
      , targets: A.fromFoldable (List.reverse afterChunk.targets)
      , edges: []
      })
  inspectOne _ workerLookup (ExploreDepChunk c) = do
    afterChunk <- foldEffect (resolvePendingDep workerLookup c.ownerFile c.ownerExternal) { targets: List.Nil, nTargets: 0, edges: List.Nil } c.deps
    pure (RawChunk
      { ownerPath: c.ownerPath
      , chunkIdx: c.chunkIdx
      , ok: true
      , targets: A.fromFoldable (List.reverse afterChunk.targets)
      , edges: A.fromFoldable (List.reverse afterChunk.edges)
      })
  inspectOne allowDepChunks workerLookup (ExploreFile item) = do
    let declarationFile = isDeclaration item.file
        jsonFile = CU.takeRight 5 item.file == ".json"
        emitFile = not opts.noEmit && not declarationFile && not jsonFile && not item.external
        lazyOk = opts.skipLibCheck && not opts.noCheck && item.external && declarationFile && not emitFile
    input <- readInputWithLazy lazyOk emptyNodeIdx [] Map.empty "" item.file declarationFile emitFile (allowDefer opts)
    case input of
      LazyDecl s declIdx -> do
        let h = history declIdx.headerCursor
            allDeps = List.reverse h.imports <> List.fromFoldable declIdx.inlineDeps
            reexports = not (List.null h.clauses)
            refs = references s
        mode <- fileMode workerLookup opts.moduleKind item.path
        let mkPending dep =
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
                  typeOnly = not dep.bare && not star && (inlineType || (not (A.null dep.names) && A.all _.typeOnly dep.names))
                  specNames = map (\sp -> { at: sp.at, source: sp.source, local: sp.local }) dep.names
              in { depAt: dep.at, depMode, spec: dep.path, bare: dep.bare, forward: dep.forward, star, typeOnly, names: specNames }
            pendingArr = map mkPending (A.fromFoldable allDeps)
            nPending = A.length pendingArr
            useRefChunks = A.length refs >= 12
            useDepChunks = nPending >= 24 || (useRefChunks && nPending > 0)
        afterRefs <-
          if useRefChunks then pure { targets: List.Nil, nTargets: 0, ok: true }
          else foldEffect (resolveOneRef workerLookup item.file item.external) { targets: List.Nil, nTargets: 0, ok: true } refs
        if useRefChunks || useDepChunks then do
          let cleanRefs = afterRefs.ok
              hasUmd = not (List.null h.cold.globals)
              pureUmd = declarationFile && item.external && cleanRefs && hasUmd
              umdNames = if pureUmd then map (\at -> S.lexeme s (at + 3)) (A.fromFoldable h.cold.globals) else []
              pre = if cleanRefs then
                      let preEdges = map (\d -> { depAt: d.depAt, target: Nothing, targetIdx: -1, spec: d.spec, bare: d.bare, forward: d.forward, star: d.star, typeOnly: d.typeOnly, names: d.names }) pendingArr
                      in Demand.precomputeLazyDecl preEdges declIdx
                    else Demand.emptyPrecomputed
              refChunks = if useRefChunks then mkRefChunks item.path item.file item.external refs else []
              depChunks = if useDepChunks then mkDepChunks item.path item.file item.external (A.length refChunks) pendingArr else []
              chunks = refChunks <> depChunks
          pure (RawFile
            { path: item.path, file: item.file, fileMode: Just mode, external: item.external, declaration: declarationFile, isScript: false
            , contributor: hasUmd, hasGlobalBlock: false, pureAmbient: false, pureRefBarrel: false, pureUmd, cleanSyntax: cleanRefs
            , ambientNames: [], umdNames
            , augPaths: []
            , hasGlobalAccess: false
            , reexports, input, pre
            , targets: A.fromFoldable (List.reverse afterRefs.targets)
            , rawEdges: [] }
            chunks)
        else do
          afterDeps <- foldEffect (resolvePendingDep workerLookup item.file item.external) { targets: afterRefs.targets, nTargets: afterRefs.nTargets, edges: List.Nil } pendingArr
          let cleanRefs = afterRefs.ok
              hasUmd = not (List.null h.cold.globals)
              pureUmd = declarationFile && item.external && cleanRefs && hasUmd
              umdNames = if pureUmd then map (\at -> S.lexeme s (at + 3)) (A.fromFoldable h.cold.globals) else []
              rawEdges = A.fromFoldable (List.reverse afterDeps.edges)
              pre = if cleanRefs then
                      let preEdges = map (\e -> { depAt: e.depAt, target: e.targetPath, targetIdx: -1, spec: e.spec, bare: e.bare, forward: e.forward, star: e.star, typeOnly: e.typeOnly, names: e.names }) rawEdges
                      in Demand.precomputeLazyDecl preEdges declIdx
                    else Demand.emptyPrecomputed
          pure (RawFile
            { path: item.path, file: item.file, fileMode: Just mode, external: item.external, declaration: declarationFile, isScript: false
            , contributor: hasUmd, hasGlobalBlock: false, pureAmbient: false, pureRefBarrel: false, pureUmd, cleanSyntax: cleanRefs
            , ambientNames: [], umdNames
            , augPaths: []
            , hasGlobalAccess: false
            , reexports, input, pre
            , targets: A.fromFoldable (List.reverse afterDeps.targets)
            , rawEdges }
            [])
      LazyAmbient amb -> do
        let s = amb.stream
            refs = references s
        mode <- fileMode workerLookup opts.moduleKind item.path
        let pendingArr = map (\spec -> { depAt: -1, depMode: mode, spec, bare: false, forward: false, star: false, typeOnly: false, names: [] }) amb.importedSpecs
            nPending = A.length pendingArr
            useRefChunks = (allowDepChunks || item.external) && A.length refs >= 12
            useDepChunks = (allowDepChunks || item.external) && (nPending >= 24 || (useRefChunks && nPending > 0))
        afterRefs <-
          if useRefChunks then pure { targets: List.Nil, nTargets: 0, ok: true }
          else foldEffect (resolveOneRef workerLookup item.file item.external) { targets: List.Nil, nTargets: 0, ok: true } refs
        if useRefChunks || useDepChunks then do
          let cleanRefs = afterRefs.ok
              refChunks = if useRefChunks then mkRefChunks item.path item.file item.external refs else []
              depChunks = if useDepChunks then mkDepChunks item.path item.file item.external (A.length refChunks) pendingArr else []
              chunks = refChunks <> depChunks
          pure (RawFile
            { path: item.path, file: item.file, fileMode: Just mode, external: item.external, declaration: declarationFile, isScript: true
            , contributor: true, hasGlobalBlock: not (A.null amb.lazyGlobals), pureAmbient: cleanRefs && A.null amb.lazyGlobals, pureRefBarrel: false, pureUmd: false, cleanSyntax: cleanRefs
            , ambientNames: amb.ambientNames, umdNames: []
            , augPaths: []
            , hasGlobalAccess: false
            , reexports: false, input, pre: if cleanRefs then Demand.precomputeLazyAmbient amb.lazyGlobals else Demand.emptyPrecomputed
            , targets: A.fromFoldable (List.reverse afterRefs.targets)
            , rawEdges: [] }
            chunks)
        else do
          afterDeps <- foldEffect (resolvePendingDep workerLookup item.file item.external) { targets: afterRefs.targets, nTargets: afterRefs.nTargets, edges: List.Nil } pendingArr
          let cleanRefs = afterRefs.ok
              rawEdges = A.fromFoldable (List.reverse afterDeps.edges)
          pure (RawFile
            { path: item.path, file: item.file, fileMode: Just mode, external: item.external, declaration: declarationFile, isScript: true
            , contributor: true, hasGlobalBlock: not (A.null amb.lazyGlobals), pureAmbient: cleanRefs && A.null amb.lazyGlobals, pureRefBarrel: false, pureUmd: false, cleanSyntax: cleanRefs
            , ambientNames: amb.ambientNames, umdNames: []
            , augPaths: []
            , hasGlobalAccess: false
            , reexports: false, input, pre: if cleanRefs then Demand.precomputeLazyAmbient amb.lazyGlobals else Demand.emptyPrecomputed
            , targets: A.fromFoldable (List.reverse afterDeps.targets)
            , rawEdges }
            [])
      Source first -> do
        let s = stream first.rest
            h = history first.rest
            refs = references s
        mode <- fileMode workerLookup opts.moduleKind item.path
        let spaces = Ambient.blocks h.namespaces
            allDeps = List.reverse h.imports
            ownDeps = if List.null spaces.external then allDeps
                      else List.filter (\d -> not (any (flip Ambient.inside d) spaces.external)) allDeps
            privateModule = List.null h.exports && List.null h.clauses
            staticDeps = any (staticDependency s) ownDeps
            ambientScript = declarationFile && privateModule && not staticDeps && CU.takeRight 5 item.path == ".d.ts"
            moduleFile = not declarationFile && (implicitModule opts mode item.file || not (List.null h.cold.meta))
            isScript = not moduleFile && privateModule && not staticDeps && (not declarationFile || ambientScript)
            hasGlobal = any (\(Namespace n) -> n.name == "@global") spaces.local
            hasAnyGlobal = any hasNestedGlobal spaces.local || any hasNestedGlobal spaces.external
            hasUmd = declarationFile && not privateModule && not (List.null h.cold.globals)
            stmtDeclaresGlobal = case _ of
              Var _ _ _ _ _ -> true
              Destructure _ _ _ _ -> true
              Class _ -> true
              Function _ _ _ _ _ _ _ -> true
              Alias _ _ _ _ _ -> true
              ImportAlias _ -> true
              Block xs -> A.any stmtDeclaresGlobal xs
              If _ t e -> A.any stmtDeclaresGlobal t || A.any stmtDeclaresGlobal e
              Loop init _ _ body -> A.any stmtDeclaresGlobal init || A.any stmtDeclaresGlobal body
              ForEach _ _ _ _ init _ body -> A.any stmtDeclaresGlobal init || A.any stmtDeclaresGlobal body
              Switch _ cs -> A.any (\c -> A.any stmtDeclaresGlobal c.body) cs
              Try a mb c -> A.any stmtDeclaresGlobal a || (case mb of
                Just k -> A.any stmtDeclaresGlobal k.body
                Nothing -> false) || A.any stmtDeclaresGlobal c
              Labelled _ _ st -> stmtDeclaresGlobal st
              _ -> false
            scriptContributes = isScript && (not (List.null spaces.local) || A.any stmtDeclaresGlobal first.node)
            contributor = scriptContributes || hasGlobal || hasAnyGlobal || not (List.null spaces.external) || hasUmd
            reexports = not (List.null h.clauses)
            cleanSyntax = S.issueCode s == 0 && h.problem.code == 0
            externalNames = map (\(Namespace n) -> CU.drop 8 n.name) (A.fromFoldable spaces.external)
            allNonRelative = A.all (not <<< isRelativeSpec) externalNames
            mkPending dep =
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
                  typeOnly = not dep.bare && not star && (inlineType || (not (A.null dep.names) && A.all _.typeOnly dep.names))
                  specNames = map (\sp -> { at: sp.at, source: sp.source, local: sp.local }) dep.names
              in { depAt: dep.at, depMode, spec: dep.path, bare: dep.bare, forward: dep.forward, star, typeOnly, names: specNames }
            resolveDep acc dep = resolvePendingDep workerLookup item.file item.external acc (mkPending dep)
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
            pendingArr = if List.null spaces.external then map mkPending (A.fromFoldable allDeps) else []
            nPending = A.length pendingArr
            useRefChunks = allowDepChunks && List.null spaces.external && A.length refs >= 12
            useDepChunks = allowDepChunks && List.null spaces.external && (nPending >= 24 || (useRefChunks && nPending > 0))
        afterRefs <-
          if useRefChunks then pure { targets: List.Nil, nTargets: 0, ok: true }
          else foldEffect (resolveOneRef workerLookup item.file item.external) { targets: List.Nil, nTargets: 0, ok: true } refs
        if useRefChunks || useDepChunks then do
          let cleanRefs = cleanSyntax && afterRefs.ok
              emptyBody = A.all isEmptyBlock first.node
              pureAmbient = false
              pureRefBarrel = declarationFile && item.external && cleanRefs && isScript
                && not hasAnyGlobal && not hasUmd && emptyBody && List.null spaces.local
              pureUmd = declarationFile && item.external && cleanRefs && hasUmd
                && not isScript && not hasAnyGlobal
              umdNames = if pureUmd then map (\at -> S.lexeme s (at + 3)) (A.fromFoldable h.cold.globals) else []
              pre =
                if opts.skipLibCheck && not opts.noCheck && declarationFile && item.external && cleanRefs then
                  let preEdges = map (\d -> { depAt: d.depAt, target: Nothing, targetIdx: -1, spec: d.spec, bare: d.bare, forward: d.forward, star: d.star, typeOnly: d.typeOnly, names: d.names }) pendingArr
                  in Demand.precompute
                       { external: item.external, declaration: declarationFile, isScript, contributor
                       , pureRefBarrel, pureUmd, hasAugments: false, cleanSyntax: cleanRefs, tokenCount: S.count s, ambientNames: externalNames
                       , edges: preEdges, statements: first.node, history: Just h }
                else Demand.emptyPrecomputed
              hasGlobalAccess = not item.external && S.hasEscaped s
              refChunks = if useRefChunks then mkRefChunks item.path item.file item.external refs else []
              depChunks = if useDepChunks then mkDepChunks item.path item.file item.external (A.length refChunks) pendingArr else []
              chunks = refChunks <> depChunks
          pure (RawFile
            { path: item.path, file: item.file, fileMode: Just mode, external: item.external, declaration: declarationFile, isScript
            , contributor, hasGlobalBlock: hasGlobal || hasAnyGlobal, pureAmbient, pureRefBarrel, pureUmd, cleanSyntax: cleanRefs
            , ambientNames: externalNames, umdNames
            , augPaths: []
            , hasGlobalAccess
            , reexports, input, pre
            , targets: A.fromFoldable (List.reverse afterRefs.targets)
            , rawEdges: [] }
            chunks)
        else do
          afterDeps <-
            if List.null spaces.external
            then foldEffect (resolvePendingDep workerLookup item.file item.external) { targets: afterRefs.targets, nTargets: afterRefs.nTargets, edges: List.Nil } pendingArr
            else foldM resolveDep { targets: afterRefs.targets, nTargets: afterRefs.nTargets, edges: List.Nil } allDeps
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
              umdNames = if pureUmd then map (\at -> S.lexeme s (at + 3)) (A.fromFoldable h.cold.globals) else []
              hasGlobalAccess = not item.external && S.hasEscaped s
              rawEdges = A.fromFoldable (List.reverse afterDeps.edges)
              pre =
                if opts.skipLibCheck && not opts.noCheck && declarationFile && item.external && cleanRefs then
                  let preEdges = map (\e -> { depAt: e.depAt, target: e.targetPath, targetIdx: -1, spec: e.spec, bare: e.bare, forward: e.forward, star: e.star, typeOnly: e.typeOnly, names: e.names }) rawEdges
                  in Demand.precompute
                       { external: item.external, declaration: declarationFile, isScript, contributor
                       , pureRefBarrel, pureUmd, hasAugments: not (List.null augPaths), cleanSyntax: cleanRefs, tokenCount: S.count s, ambientNames: externalNames
                       , edges: preEdges, statements: first.node, history: Just h }
                else Demand.emptyPrecomputed
          pure (RawFile
            { path: item.path, file: item.file, fileMode: Just mode, external: item.external, declaration: declarationFile, isScript
            , contributor, hasGlobalBlock: hasGlobal || hasAnyGlobal, pureAmbient, pureRefBarrel, pureUmd, cleanSyntax: cleanRefs
            , ambientNames: externalNames, umdNames
            , augPaths: A.fromFoldable (List.reverse augPaths)
            , hasGlobalAccess
            , reexports, input, pre
            , targets: A.fromFoldable (List.reverse afterDeps.targets)
            , rawEdges }
            [])
      _ ->
        pure (RawFile
          { path: item.path, file: item.file, fileMode: Nothing, external: item.external, declaration: declarationFile, isScript: false
          , contributor: false, hasGlobalBlock: false, pureAmbient: false, pureRefBarrel: false, pureUmd: false, cleanSyntax: false
          , ambientNames: [], umdNames: [], augPaths: [], hasGlobalAccess: false, reexports: false, input, pre: Demand.emptyPrecomputed, targets: [], rawEdges: [] }
          [])

-- Serial integer BFS assigning exact deterministic module IDs and BFS order,
-- followed by parallel per-node edge/record construction in buildDiscoveredChunk.
walkDiscoveredOrder
  :: Array RawDiscovered
  -> Array ResolvedIndices
  -> Names.Index String
  -> Array Int
  -> { orderRIdx :: Array Int
     , order :: Array String
     , idArr :: Array String
     , bfsPosArr :: Array Int
     , idPairs :: Array (Tuple String String)
     , extraIdMap :: Map.Map String String
     , nextId :: Int
     }
walkDiscoveredOrder rawResults idxByFile seedIdx initFrontier = ST.run do
  let nRaw = A.length rawResults
      hasSeed = not (Names.isEmpty seedIdx)
  idArr <- STA.unsafeThaw (A.replicate nRaw "")
  bfsPosArr <- STA.unsafeThaw (A.replicate nRaw (-1))
  queueArr <- STA.new
  orderArr <- STA.new
  idPairsArr <- STA.new
  extraIdMapRef <- STRef.new (Map.empty :: Map.Map String String)
  nextIdRef <- STRef.new 0
  qHeadRef <- STRef.new 0
  ST.foreach initFrontier \idx -> do
    mPos <- STA.peek idx bfsPosArr
    case mPos of
      Just p | p >= 0 -> pure unit
      _ -> do
        pos <- STA.length queueArr
        _ <- STA.poke idx pos bfsPosArr
        _ <- STA.push idx queueArr
        pure unit
  let ensureId depIdx dp =
        if depIdx >= 0 then do
          mDep <- STA.peek depIdx idArr
          case mDep of
            Just cur | cur /= "" -> pure cur
            _ -> case if hasSeed then Names.lookup dp seedIdx else Nothing of
              Just k -> do
                _ <- STA.push (Tuple dp k) idPairsArr
                _ <- STA.poke depIdx k idArr
                pure k
              Nothing -> do
                nid <- STRef.read nextIdRef
                let k = Lookup.formatModuleId nid dp
                _ <- STRef.write (nid + 1) nextIdRef
                _ <- STA.push (Tuple dp k) idPairsArr
                _ <- STA.poke depIdx k idArr
                pure k
        else do
          im <- STRef.read extraIdMapRef
          case Map.lookup dp im of
            Just k -> pure k
            Nothing -> case if hasSeed then Names.lookup dp seedIdx else Nothing of
              Just k -> do
                _ <- STRef.write Map.empty extraIdMapRef
                _ <- STRef.write (Map.insert dp k im) extraIdMapRef
                pure k
              Nothing -> do
                nid <- STRef.read nextIdRef
                let k = Lookup.formatModuleId nid dp
                _ <- STRef.write (nid + 1) nextIdRef
                _ <- STRef.write Map.empty extraIdMapRef
                _ <- STRef.write (Map.insert dp k im) extraIdMapRef
                pure k
  ST.while
    (do
      qh <- STRef.read qHeadRef
      ql <- STA.length queueArr
      pure (qh < ql))
    (do
      qHead <- STRef.read qHeadRef
      _ <- STRef.write (qHead + 1) qHeadRef
      mIdx <- STA.peek qHead queueArr
      case mIdx of
        Just rIdx -> case A.index rawResults rIdx of
          Just r -> do
            let rIdxEntry = fromMaybe { targetIdx: [], augIdx: [] } (A.index idxByFile rIdx)
            key <- ensureId rIdx r.path
            when (not (A.null r.targets)) do
              ST.for 0 (A.length r.targets) \ti -> case A.index r.targets ti of
                Nothing -> pure unit
                Just t -> do
                  let depIdx = fromMaybe (-1) (A.index rIdxEntry.targetIdx ti)
                  depKey <- ensureId depIdx t.depPath
                  when (depIdx >= 0 && depKey /= key) do
                    mPos <- STA.peek depIdx bfsPosArr
                    case mPos of
                      Just p | p >= 0 -> pure unit
                      _ -> do
                        pos <- STA.length queueArr
                        _ <- STA.poke depIdx pos bfsPosArr
                        void (STA.push depIdx queueArr)
            when (not (A.null r.augPaths)) do
              ST.for 0 (A.length r.augPaths) \ai -> case A.index r.augPaths ai of
                Nothing -> pure unit
                Just dp -> do
                  let depIdx = fromMaybe (-1) (A.index rIdxEntry.augIdx ai)
                  void (ensureId depIdx dp)
            void (STA.push key orderArr)
          Nothing -> pure unit
        Nothing -> pure unit)
  orderRIdx <- STA.unsafeFreeze queueArr
  order <- STA.unsafeFreeze orderArr
  idArrFrozen <- STA.unsafeFreeze idArr
  bfsPosArrFrozen <- STA.unsafeFreeze bfsPosArr
  idPairs <- STA.unsafeFreeze idPairsArr
  extraIdMap <- STRef.read extraIdMapRef
  nextId <- STRef.read nextIdRef
  pure { orderRIdx, order, idArr: idArrFrozen, bfsPosArr: bfsPosArrFrozen, idPairs, extraIdMap, nextId }

buildDiscoveredChunk
  :: Array RawDiscovered
  -> Array ResolvedIndices
  -> Array String
  -> Array Int
  -> Map.Map String String
  -> Array Int
  -> { nodes :: Array DiscoveredNode, parsed :: Array Input }
buildDiscoveredChunk rawResults idxByFile idArr bfsPosArr extraIdMap rIndices = ST.run do
  let lookupKey depIdx dp =
        if depIdx >= 0 then fromMaybe "" (A.index idArr depIdx)
        else fromMaybe "" (Map.lookup dp extraIdMap)
  nodesArr <- STA.new
  parsedArrMut <- STA.new
  ST.for 0 (A.length rIndices) \i -> case A.index rIndices i of
    Nothing -> pure unit
    Just rIdx -> case A.index rawResults rIdx of
      Nothing -> pure unit
      Just r -> do
        let rIdxEntry = fromMaybe { targetIdx: [], augIdx: [] } (A.index idxByFile rIdx)
            key = fromMaybe "" (A.index idArr rIdx)
        targetKeysArr <- STA.new
        targetBfsArr <- STA.new
        deps <-
          if A.null r.targets then pure []
          else do
            depsArr <- STA.new
            ST.for 0 (A.length r.targets) \ti -> case A.index r.targets ti of
              Nothing -> pure unit
              Just t -> do
                let depIdx = fromMaybe (-1) (A.index rIdxEntry.targetIdx ti)
                    depKey = lookupKey depIdx t.depPath
                    depBfs = if depIdx >= 0 then fromMaybe (-1) (A.index bfsPosArr depIdx) else (-1)
                _ <- STA.push depKey targetKeysArr
                _ <- STA.push depBfs targetBfsArr
                when (depKey /= key) (void (STA.push depKey depsArr))
            STA.unsafeFreeze depsArr
        edgeRes <-
          if A.null r.rawEdges then pure { edges: [], resolvedEdges: [] }
          else do
            edgesArr <- STA.new
            resArr <- STA.new
            ST.for 0 (A.length r.rawEdges) \ei -> case A.index r.rawEdges ei of
              Nothing -> pure unit
              Just e -> do
                tgt <- if e.targetIdx >= 0 then STA.peek e.targetIdx targetKeysArr else pure Nothing
                tBfs <- if e.targetIdx >= 0 then map (fromMaybe (-1)) (STA.peek e.targetIdx targetBfsArr) else pure (-1)
                _ <- STA.push { depAt: e.depAt, target: tgt, targetIdx: tBfs, spec: e.spec, bare: e.bare, forward: e.forward, star: e.star, typeOnly: e.typeOnly, names: e.names } edgesArr
                case e.resPath, e.targetPath, tgt of
                  Nothing, _, _ -> void (STA.push { depAt: e.depAt, depMode: e.depMode, spec: e.spec, path: Nothing, configured: e.resConfigured, depPath: "", targetKey: "" } resArr)
                  Just rp, Just dp, Just tk -> void (STA.push { depAt: e.depAt, depMode: e.depMode, spec: e.spec, path: Just rp, configured: e.resConfigured, depPath: dp, targetKey: tk } resArr)
                  _, _, _ -> pure unit
            es <- STA.unsafeFreeze edgesArr
            resEs <- STA.unsafeFreeze resArr
            pure { edges: es, resolvedEdges: resEs }
        let augTargets =
              if A.null r.augPaths then []
              else A.mapWithIndex (\ai dp -> lookupKey (fromMaybe (-1) (A.index rIdxEntry.augIdx ai)) dp) r.augPaths
            node = { key, path: r.path, file: r.file, fileMode: r.fileMode, external: r.external, declaration: r.declaration, isScript: r.isScript
                   , contributor: r.contributor, hasGlobalBlock: r.hasGlobalBlock, pureAmbient: r.pureAmbient, pureRefBarrel: r.pureRefBarrel
                   , pureUmd: r.pureUmd, cleanSyntax: r.cleanSyntax, ambientNames: r.ambientNames, umdNames: r.umdNames
                   , augTargets, hasGlobalAccess: r.hasGlobalAccess, reexports: r.reexports, deps, edges: edgeRes.edges, resolvedEdges: edgeRes.resolvedEdges, edgeLookup: buildEdgeLookup edgeRes.resolvedEdges, pre: r.pre }
        _ <- STA.push node nodesArr
        void (STA.push r.input parsedArrMut)
  nodes <- STA.unsafeFreeze nodesArr
  parsed <- STA.unsafeFreeze parsedArrMut
  pure { nodes, parsed }

isCleanParallel :: Boolean -> Cache -> String -> Cache -> Boolean
isCleanParallel requireNoDeferred base key after =
  Map.size after.graph == Map.size base.graph + 1
    && Map.member key after.graph
    && not after.deltaOverflow
    && not after.selfDeferred
    && List.null after.globalDelta
    && List.null after.scriptDelta
    && List.null after.umdDelta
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

-- Schedule heavier modules first so long files start immediately on workers,
-- while preserving exact original ordering for deterministic merges.
-- Small batches whose total token work is below the thread-wakeup threshold
-- run sequentially to avoid worker-pool overhead on tiny projects.
parTraverseHeavyFirst :: forall a. Cache -> (DiscoveredNode -> Effect a) -> Array DiscoveredNode -> Effect (Array (Tuple DiscoveredNode a))
parTraverseHeavyFirst c f nodes = do
  let weight n = case lookupByIdx c.nodeIdx c.parsedArr n.key of
        Just (Source tree) -> S.count (stream tree.rest)
        Just (LazyDecl s _) -> S.count s
        Just (LazyAmbient amb) -> S.count amb.stream
        _ -> 0
      indexed = A.mapWithIndex (\idx node -> { idx, node, w: weight node }) nodes
      totalWeight = A.foldl (\acc x -> acc + x.w) 0 indexed
  if A.length nodes < 2 || totalWeight < 400 then
    traverseEffect (\n -> map (Tuple n) (f n)) nodes
  else do
    let sorted = A.sortWith (\x -> Tuple (negate x.w) x.idx) indexed
    results <- parTraverse (\x -> f x.node) sorted
    let paired = A.zipWith (\x res -> { idx: x.idx, pair: Tuple x.node res }) sorted results
    pure (map _.pair (A.sortWith _.idx paired))

-- Evaluate a batch of independent modules against an immutable Cache snapshot
-- in parallel, merging entries and shared definitions in deterministic order.
-- Extract only the minimal delta inside each worker so Cache clones are dropped
-- concurrently across worker threads instead of serially on the main thread.
loadBatchParallel :: Boolean -> Options -> Cache -> Array DiscoveredNode -> Effect (Maybe Cache)
loadBatchParallel requireNoDeferred opts c nodes = do
  let base = c { trackDelta = true, skipSharedInsert = true, sharedDelta = List.Nil, ambientDelta = List.Nil, globalDelta = List.Nil, scriptDelta = List.Nil, deltaOverflow = false }
      runWorker n = do
        res <- loadNode opts n.external [] base n
        if not (isCleanParallel requireNoDeferred base n.key res) then pure Nothing
        else case Map.lookup n.key res.graph of
          Nothing -> pure Nothing
          Just entry -> pure (Just { entry, sharedDelta: A.fromFoldable (List.reverse res.sharedDelta) })
  pairs <- parTraverseHeavyFirst c runWorker nodes
  if A.any (\(Tuple _ r) -> case r of
      Nothing -> true
      Just _ -> false) pairs then pure Nothing
  else
    let allShared = A.concatMap (\(Tuple _ mRes) -> case mRes of
          Just res -> res.sharedDelta
          Nothing -> []) pairs
        graph' = A.foldl (\g (Tuple n mRes) -> case mRes of
          Just res -> Map.insert n.key res.entry g
          Nothing -> g) c.graph pairs
        shared' = if A.null allShared then c.shared
                  else A.foldl (\m (Tuple k v) -> Map.insert k v m) c.shared allShared
        sd' = if c.trackDelta && not (A.null allShared) then A.foldl (flip List.Cons) c.sharedDelta allShared else c.sharedDelta
    in pure (Just (c { graph = graph', shared = shared', trackDelta = c.trackDelta, sharedDelta = sd', ambientDelta = c.ambientDelta, globalDelta = c.globalDelta, scriptDelta = c.scriptDelta, deltaOverflow = c.deltaOverflow }))

isCleanAmbient :: Cache -> String -> Cache -> Boolean
isCleanAmbient base key after =
  Map.size after.graph == Map.size base.graph + 1
    && Map.member key after.graph
    && not after.deltaOverflow
    && not after.selfDeferred
    && List.null after.globalDelta
    && List.null after.scriptDelta
    && List.null after.umdDelta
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

isCleanAmbientCyclic :: Cache -> Array String -> Cache -> Boolean
isCleanAmbientCyclic base comp after =
  Map.size after.graph == Map.size base.graph + A.length comp
    && A.all (\k -> Map.member k after.graph) comp
    && not after.deltaOverflow
    && not after.selfDeferred
    && List.null after.globalDelta
    && List.null after.scriptDelta
    && List.null after.umdDelta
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
      base = c { trackDelta = true, skipSharedInsert = true, sharedDelta = List.Nil, ambientDelta = List.Nil, globalDelta = List.Nil, scriptDelta = List.Nil, deltaOverflow = false, skipRef = batchSkip }
      runWorker n = do
        res <- loadNode opts n.external [] base n
        if not (isCleanAmbient base n.key res) then pure Nothing
        else case Map.lookup n.key res.graph of
          Nothing -> pure Nothing
          Just entry -> pure (Just { entry, sharedDelta: A.fromFoldable (List.reverse res.sharedDelta), ambientDelta: A.fromFoldable (List.reverse res.ambientDelta) })
  pairs <- parTraverseHeavyFirst c runWorker nodes
  if A.any (\(Tuple _ r) -> case r of
      Nothing -> true
      Just _ -> false) pairs then pure Nothing
  else
    let retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
        applyAmb acc item =
          let own = Ambient.extendDeclared item.id acc.registry item.original
              entries = Ambient.register item.slot item.id item.attributes item.nested item.original own acc.registry
              ownDefs = A.foldl retain acc.shared own.definitions
              reopenedDefs = Ambient.reopenedDefinitions item.slot item.attributes entries
              shared' = A.foldl retain ownDefs reopenedDefs
          in { registry: entries, shared: shared' }
        mergeOne acc (Tuple n mRes) = case mRes of
          Nothing -> acc
          Just res ->
            let graph' = Map.insert n.key res.entry acc.graph
                shared0 = A.foldl (\m (Tuple k v) -> Map.insert k v m) acc.shared res.sharedDelta
                amb = A.foldl applyAmb { registry: acc.registry, shared: shared0 } res.ambientDelta
            in { graph: graph', registry: amb.registry, shared: amb.shared }
        merged = A.foldl mergeOne { graph: c.graph, registry: c.registry, shared: c.shared } pairs
    in pure (Just (c { graph = merged.graph, registry = merged.registry, shared = merged.shared
                     , trackDelta = false, sharedDelta = List.Nil, ambientDelta = List.Nil, globalDelta = List.Nil, scriptDelta = List.Nil, deltaOverflow = false }))

isCleanGlobal :: Cache -> String -> Cache -> Boolean
isCleanGlobal base key after =
  Map.size after.graph == Map.size base.graph + 1
    && Map.member key after.graph
    && not after.deltaOverflow
    && Set.isEmpty after.cycles
    && Map.size after.scripts.comments == Map.size base.scripts.comments
    && Map.size after.scripts.targets == Map.size base.scripts.targets
    && Map.size after.scripts.correlations == Map.size base.scripts.correlations
    && Map.size after.inference == Map.size base.inference

baseIdent :: String -> String
baseIdent nm = case CU.lastIndexOf (Pattern "#") nm of
  Just idx -> CU.drop (idx + 1) nm
  Nothing -> nm

isGlobalThisKind :: Maybe String -> Boolean
isGlobalThisKind = case _ of
  Just k -> A.elem k ["var", "ambient-var", "function", "ambient-fn", "namespace", "ambient-namespace"]
  Nothing -> false

isGlobalThisConditional :: Type -> Boolean
isGlobalThisConditional = case _ of
  TConditional _ (TQuery _ "globalThis" []) _ _ _ -> true
  _ -> false

syncGlobalThisValues :: Script.State -> Map.Map String (Array Binding) -> Array Binding -> Definitions -> Definitions
syncGlobalThisValues scripts ambient vals defs =
  let eligible b = not b.typeOnly && not (isGlobalThisConditional b.ty) && isGlobalThisKind (Map.lookup b.name scripts.kinds)
      overloadable name = Map.member name scripts.members || case Map.lookup name scripts.kinds of
        Just k -> k == "ambient-fn" || k == "function" || k == "namespace" || k == "ambient-namespace"
        Nothing -> false
      touchedOverload = Set.fromFoldable (map _.name (A.filter (\b -> eligible b && overloadable b.name) vals))
      grouped = if Set.isEmpty touchedOverload then Map.empty
                else Script.groups scripts ambient (\b -> Set.member b.name touchedOverload && eligible b)
  in A.foldl (\m b ->
       if not (eligible b) then m
       else
         let k = "@globalVal#" <> b.name
         in if overloadable b.name then
              let mergedTy = case Map.lookup b.name grouped of
                    Just g -> g.ty
                    Nothing -> b.ty
              in Map.insert k (AliasBody [] mergedTy 0 (-1) false) m
            else case Map.lookup k m of
              Nothing -> Map.insert k (AliasBody [] b.ty 0 (-1) false) m
              Just _ -> m) defs vals

isPublicGlobalName :: String -> Boolean
isPublicGlobalName nm
  | CU.take 1 nm == "#" = CU.take 8 nm == "#global#"
  | CU.take 6 nm == "@base#" = isPublicGlobalName (CU.drop 6 nm)
  | CU.take 7 nm == "@class#" = isPublicGlobalName (CU.drop 7 nm)
  | CU.take 11 nm == "@namespace#" = isPublicGlobalName (CU.drop 11 nm)
  | CU.take 5 nm == "@lib#" = false
  | otherwise = true

keepBareGlobalType :: String -> Boolean
keepBareGlobalType = Qualification.keepBareGlobalType

qualifyScriptBindings :: String -> Definitions -> Array Binding -> Array Binding
qualifyScriptBindings key shared bindings
  | A.null bindings = bindings
  | otherwise =
      let ownTypes = A.mapMaybe (\b ->
            if b.typeOnly && CU.take 1 b.name /= "#" && CU.take 1 b.name /= "@" && not (keepBareGlobalType b.name)
            then Just b.name else Nothing) bindings
          priorGlobals = A.mapMaybe (\k ->
            if CU.take 8 k == "#global#" then
              let bare = CU.drop 8 k
              in if not (keepBareGlobalType bare) then Just bare else Nothing
            else Nothing) (A.fromFoldable (Map.keys shared))
          globalSet = Set.fromFoldable (ownTypes <> priorGlobals)
      in if Set.isEmpty globalSet then bindings
         else
           let localNames = Names.fromPairs (map (\n -> Tuple n ("#global#" <> n)) (A.fromFoldable globalSet))
               isDirectEnum = case _ of
                 TEnumMember _ _ _ _ -> true
                 TUnion ts | Just (TEnumMember _ _ _ _) <- A.head ts -> true
                 _ -> false
               enumNames = Set.fromFoldable (A.mapMaybe (\b ->
                 if b.typeOnly && Set.member b.name globalSet && isDirectEnum b.ty then Just b.name else Nothing) bindings)
               scope = { file: key, prefix: "", linked: false, hasPrivate: false, localNames, enumNames, queryNames: Set.empty, globalInterfaces: globalSet, ambientGlobalNames: Names.fromKeys [] }
           in withTypeMemo \_ -> map (Qualification.binding scope) bindings

searchTokenFor :: String -> String
searchTokenFor nm =
  let bn = baseIdent nm
  in case CU.lastIndexOf (Pattern ".") bn of
       Just dot -> CU.drop (dot + 1) bn
       Nothing -> bn

-- Syntactic constructs in TypeScript (array literals/types, primitives, object
-- literals, functions, async/generators, regex, arguments) can observe global
-- augmentations to these builtin interfaces without naming the type identifier.
implicitBuiltinTypes :: Set.Set String
implicitBuiltinTypes = Set.fromFoldable
  [ "Array", "ReadonlyArray", "String", "Number", "Boolean", "BigInt", "Symbol"
  , "Object", "Function", "CallableFunction", "NewableFunction", "Promise", "RegExp"
  , "IArguments", "TemplateStringsArray", "Generator", "AsyncGenerator"
  , "Iterator", "AsyncIterator", "Iterable", "AsyncIterable"
  , "IterableIterator", "AsyncIterableIterator" ]

-- Subset of global types constructible syntactically inside pruned declaration ASTs
-- without explicitly naming the identifier.
syntaxImplicitTypes :: Set.Set String
syntaxImplicitTypes = Set.fromFoldable
  [ "Array", "ReadonlyArray", "String", "Number", "Boolean", "BigInt", "Symbol"
  , "Object", "Function", "CallableFunction", "NewableFunction", "Promise", "RegExp"
  , "IArguments", "TemplateStringsArray", "Window", "this" ]

-- Evaluate a batch of external global/mixed declaration contributors against an
-- immutable Cache snapshot in parallel, replaying shared definitions, ambient
-- modules, global interface/value contributions, and script metadata in exact
-- deterministic order. Returns Nothing if any file triggers an unsupported effect.
loadGlobalsParallel :: Maybe { order :: Map.Map String Int, nonMerge :: Map.Map String Int } -> (String -> Maybe DiscoveredNode) -> (Map.Map String String -> DiscoveredNode -> Boolean) -> (Array String -> String -> Boolean) -> (String -> Demand.EdgeInfo -> Boolean) -> Options -> Cache -> Array DiscoveredNode -> Effect (Maybe { cache :: Cache, touchedTypes :: Map.Map String String, ownerPublic :: Map.Map String (Set.Set String), ambientIds :: Array String, nonMerge :: Map.Map String Int, sharedKeys :: Set.Set String })
loadGlobalsParallel mbGuard lookupNode isPureDecl mayContain edgeKept opts c nodes =
  let initNonMerge = case mbGuard of
        Just g -> g.nonMerge
        Nothing -> Map.empty
      todo = A.filter (\n -> not (Map.member n.key c.graph)) nodes
  in if A.null todo then pure (Just { cache: c, touchedTypes: Map.empty, ownerPublic: Map.empty, ambientIds: [], nonMerge: initNonMerge, sharedKeys: Set.empty }) else do
  let nodeKeys = Set.fromFoldable (map _.key todo)
      batchSkip = Set.union c.skipRef nodeKeys
      batchBlock = Set.union c.block nodeKeys
      base = c { trackDelta = true, skipSharedInsert = true, sharedDelta = List.Nil, ambientDelta = List.Nil
               , globalDelta = List.Nil, scriptDelta = List.Nil, umdDelta = List.Nil, selfDeferred = false, deltaOverflow = false
               , skipRef = batchSkip, block = batchBlock }
      runWorker n = do
        res <- loadNode opts n.external [] base n
        if not (isCleanGlobal base n.key res) then pure Nothing
        else case Map.lookup n.key res.graph of
          Nothing -> pure Nothing
          Just entry -> pure (Just
            { entry
            , sharedDelta: A.fromFoldable (List.reverse res.sharedDelta)
            , ambientDelta: A.fromFoldable (List.reverse res.ambientDelta)
            , globalDelta: A.fromFoldable (List.reverse res.globalDelta)
            , scriptDelta: A.fromFoldable (List.reverse res.scriptDelta)
            , umdDelta: A.fromFoldable (List.reverse res.umdDelta)
            , selfDeferred: res.selfDeferred
            , deferred: res.deferred
            , invalidated: res.invalidated
            })
  pairs <- parTraverseHeavyFirst c runWorker todo
  let pairSplit = A.partition (\(Tuple _ r) -> case r of
        Just _ -> true
        Nothing -> false) pairs
      cleanPairs = pairSplit.yes
      dirtyNodes = map (\(Tuple n _) -> n) pairSplit.no
  if not (A.null dirtyNodes) && A.length cleanPairs < 2 then pure Nothing
  else do
    let trackPass1 = Map.isEmpty c.seed
        retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
        recordOwner owner nm owners = case Map.lookup nm owners of
          Nothing -> Map.insert nm (Just owner) owners
          Just (Just prev) | prev == owner -> owners
          _ -> Map.insert nm Nothing owners
        recordName owner nm st
          | not (isPublicGlobalName nm) = st
          | otherwise =
              let bn = searchTokenFor nm
                  owners0 = recordOwner owner bn st.nameOwners
                  owners1 = if bn == "ImportMeta" then recordOwner owner "meta" owners0
                            else if bn == "Window" then recordOwner owner "this" owners0
                            else owners0
                  implicit = st.hasImplicit || Set.member bn implicitBuiltinTypes
              in { nameOwners: owners1, hasImplicit: implicit }
        applyAmb owner acc item =
          let own = Ambient.extendDeclared item.id acc.registry item.original
              entries = Ambient.register item.slot item.id item.attributes item.nested item.original own acc.registry
              ownDefs = A.foldl retain acc.shared own.definitions
          in case item.augmentOf of
               Just aug ->
                 let revised = Map.lookup aug.modName entries >>= Map.lookup aug.targetId <#> \entry ->
                       Ambient.extendDeclared aug.targetId entries entry.original
                     registry' = case revised of
                       Just surface -> Map.update (Just <<< Map.update (\e -> Just (e { surface = surface })) aug.targetId) aug.modName entries
                       Nothing -> entries
                     shared' = case revised of
                       Just surface -> A.foldl retain ownDefs surface.definitions
                       Nothing -> ownDefs
                 in { registry: registry', shared: shared', wildSlots: acc.wildSlots, slotOwners: acc.slotOwners, touchedSlots: acc.touchedSlots }
               Nothing ->
                 let reopenedDefs = if c.batchAmbient then [] else Ambient.reopenedDefinitions item.slot item.attributes entries
                     shared' = A.foldl retain ownDefs reopenedDefs
                     wild' = if trackPass1 && contains (Pattern "*") item.slot then A.snoc acc.wildSlots item.slot else acc.wildSlots
                     slotOwners' = if trackPass1 then recordOwner owner item.slot acc.slotOwners else acc.slotOwners
                     touchedSlots' = if c.batchAmbient then Set.insert item.slot acc.touchedSlots else acc.touchedSlots
                 in { registry: entries, shared: shared', wildSlots: wild', slotOwners: slotOwners', touchedSlots: touchedSlots' }
        applyGlob owner scripts' acc gd =
          let ownerIdx = mbGuard >>= (\g -> Map.lookup owner g.order)
              keepType b = case ownerIdx of
                Just idx | not (Set.member b.name gd.merge) -> case Map.lookup b.name acc.nonMerge of
                  Just bestIdx | bestIdx > idx -> false
                  _ -> true
                _ -> true
              keptTypes = case ownerIdx of
                Nothing -> gd.types
                Just _ -> A.filter keepType gd.types
              nonMerge' = case ownerIdx of
                Nothing -> acc.nonMerge
                Just idx -> A.foldl (\m b ->
                  if not (Set.member b.name gd.merge) then
                    Map.insert b.name (max idx (fromMaybe (-1) (Map.lookup b.name m))) m
                  else m) acc.nonMerge keptTypes
              inst = Ambient.installDeferred gd.id gd.merge acc.shared acc.fragments acc.pending keptTypes
              ambientRes = case gd.values of
                Just vs -> { ambient: Map.insert gd.id vs acc.ambient, ambIds: Set.insert gd.id acc.ambIds }
                Nothing -> { ambient: acc.ambient, ambIds: acc.ambIds }
              sharedWithGlobals = case gd.values of
                Just vs -> syncGlobalThisValues scripts' ambientRes.ambient vs inst.defs
                Nothing -> inst.defs
              touched' = A.foldl (\m b -> Map.insert b.name owner m) acc.touchedTypes keptTypes
              nsContainers = A.foldl (\s b ->
                if CU.take 11 b.name == "@namespace#" then Set.insert (CU.drop 11 b.name) s else s) Set.empty keptTypes
              addPub s b =
                if isPublicGlobalName b.name && CU.take 11 b.name /= "@namespace#" && not (Set.member b.name nsContainers)
                then Set.insert (searchTokenFor b.name) s else s
              pub0 = fromMaybe Set.empty (Map.lookup owner acc.ownerPublic)
              pub1 = A.foldl addPub pub0 keptTypes
              pub2 = case gd.values of
                Just vs -> A.foldl addPub pub1 vs
                Nothing -> pub1
              ownerPublic' = if Set.isEmpty pub2 then acc.ownerPublic else Map.insert owner pub2 acc.ownerPublic
              isNoopNsContainer b = case b.ty of
                TObject fs | A.null fs && A.null b.params && Set.member b.name gd.merge ->
                  (CU.take 11 b.name == "@namespace#" || Set.member b.name nsContainers)
                    && Map.member b.name c.fragments
                    && case Map.lookup b.name c.shared of
                         Just (AliasBody _ (TObject _) _ _ _) -> true
                         _ -> false
                _ -> false
              ns2 = if not trackPass1 then { nameOwners: acc.nameOwners, hasImplicit: acc.hasImplicit }
                    else
                      let ns1 = A.foldl (\st b -> if isNoopNsContainer b then st else recordName owner b.name st) { nameOwners: acc.nameOwners, hasImplicit: acc.hasImplicit } keptTypes
                      in case gd.values of
                           Just vs -> A.foldl (\st b -> recordName owner b.name st) ns1 vs
                           Nothing -> ns1
          in { shared: sharedWithGlobals, fragments: inst.parts, pending: inst.pending
             , ambient: ambientRes.ambient, ambIds: ambientRes.ambIds
             , touchedTypes: touched', ownerPublic: ownerPublic'
             , nameOwners: ns2.nameOwners, hasImplicit: ns2.hasImplicit, nonMerge: nonMerge' }
        applyScript owner acc = case _ of
          ScriptInstallDelta inst ->
            let ns2 = if not trackPass1 then { nameOwners: acc.nameOwners, hasImplicit: acc.hasImplicit }
                      else
                        let ns1 = A.foldl (\st e -> recordName owner e.name st) { nameOwners: acc.nameOwners, hasImplicit: acc.hasImplicit } inst.entries
                        in A.foldl (\st sn -> recordName owner sn st) ns1 inst.spaceNames
            in { scripts: Script.applyInstall inst acc.scripts, nameOwners: ns2.nameOwners, hasImplicit: ns2.hasImplicit }
          ScriptRecordExportsDelta k f s sp ->
            acc { scripts = Script.recordExports k f s sp acc.scripts }
        mergeOne acc (Tuple n mRes) = case mRes of
          Nothing -> acc
          Just res ->
            let graph' = Map.insert n.key res.entry acc.graph
                shared0 = A.foldl (\m (Tuple k v) -> Map.insert k v m) acc.shared res.sharedDelta
                sharedKeys' = A.foldl (\s (Tuple k _) -> Set.insert k s) acc.sharedKeys res.sharedDelta
                amb = A.foldl (applyAmb n.key)
                  { registry: acc.registry, shared: shared0, wildSlots: acc.wildSlots, slotOwners: acc.slotOwners, touchedSlots: acc.touchedSlots }
                  res.ambientDelta
                scr = A.foldl (applyScript n.key)
                  { scripts: acc.scripts, nameOwners: acc.nameOwners, hasImplicit: acc.hasImplicit }
                  res.scriptDelta
                scrScripts = A.foldl (\st gd -> case gd.values of
                  Just vs | not (Map.member gd.id st.files) -> Script.recordAmbientGlobal gd.id vs st
                  _ -> st) scr.scripts res.globalDelta
                glob = A.foldl (applyGlob n.key scrScripts)
                  { shared: amb.shared, fragments: acc.fragments, pending: acc.pending
                  , ambient: acc.ambient, ambIds: acc.ambIds
                  , touchedTypes: acc.touchedTypes, ownerPublic: acc.ownerPublic
                  , nameOwners: scr.nameOwners, hasImplicit: scr.hasImplicit, nonMerge: acc.nonMerge }
                  res.globalDelta
                umdRes = A.foldl (\st reg ->
                  let ns' = if not trackPass1 then { nameOwners: st.nameOwners, hasImplicit: st.hasImplicit }
                            else foldlWithIndex (\nm accNs _ -> recordName n.key nm accNs) { nameOwners: st.nameOwners, hasImplicit: st.hasImplicit } reg
                  in { umd: Umd.mergeRegistry st.umd reg, nameOwners: ns'.nameOwners, hasImplicit: ns'.hasImplicit })
                  { umd: acc.umd, nameOwners: glob.nameOwners, hasImplicit: glob.hasImplicit }
                  res.umdDelta
                contributed = acc.contributed || not (A.null res.globalDelta) || not (A.null res.ambientDelta) || not (A.null res.umdDelta)
                deferred' =
                  let workerDef0 = if trackPass1 then Set.delete n.key res.deferred else res.deferred
                      workerDef = if res.selfDeferred then Set.insert n.key workerDef0 else workerDef0
                  in Set.union acc.deferred workerDef
                invalidated' = if Map.isEmpty res.invalidated then acc.invalidated else Map.union res.invalidated acc.invalidated
                augs' = if trackPass1 then A.foldl (flip Set.insert) acc.augTargets n.augTargets else acc.augTargets
            in { graph: graph', registry: amb.registry, shared: glob.shared
               , fragments: glob.fragments, pending: glob.pending, ambient: glob.ambient
               , ambIds: glob.ambIds, scripts: scrScripts, umd: umdRes.umd
               , touchedTypes: glob.touchedTypes, ownerPublic: glob.ownerPublic
               , contributed, deferred: deferred', invalidated: invalidated'
               , nameOwners: umdRes.nameOwners, hasImplicit: umdRes.hasImplicit
               , wildSlots: amb.wildSlots, slotOwners: amb.slotOwners, touchedSlots: amb.touchedSlots, augTargets: augs'
               , nonMerge: glob.nonMerge, sharedKeys: sharedKeys' }
        initAcc = { graph: c.graph, registry: c.registry, shared: c.shared
                  , fragments: c.fragments, pending: Set.empty, ambient: c.ambient
                  , ambIds: Set.empty, scripts: c.scripts, umd: c.umd
                  , touchedTypes: Map.empty, ownerPublic: Map.empty
                  , contributed: false, deferred: c.deferred, invalidated: c.invalidated
                  , nameOwners: Map.empty, hasImplicit: false
                  , wildSlots: [], slotOwners: Map.empty, touchedSlots: Set.empty, augTargets: Set.empty
                  , nonMerge: initNonMerge, sharedKeys: Set.empty }
        merged = A.foldl mergeOne initAcc cleanPairs
        finalShared0 = if Set.isEmpty merged.pending then merged.shared
                       else Ambient.materializeFragments merged.shared merged.fragments merged.pending
        finalShared = if not c.batchAmbient || Set.isEmpty merged.touchedSlots || Map.isEmpty merged.registry then finalShared0
                      else A.foldl retain finalShared0 (Ambient.reopenedDefinitionsForSlots merged.touchedSlots merged.registry)
        isPass1 = trackPass1 && merged.contributed
        broadPass1 = not opts.skipLibCheck
        wildcardHit n = not (A.null merged.wildSlots) &&
          (A.any (\e -> e.target == Nothing && edgeKept n.key e && A.any (\pat -> Demand.matchesPattern pat e.spec) merged.wildSlots) n.edges
            || A.any (\nm -> A.any (\pat -> Demand.matchesPattern pat nm) merged.wildSlots) n.ambientNames)
        allContribNames = (Set.toUnfoldable (Map.keys merged.nameOwners) :: Array String)
        newSlots = Map.keys merged.slotOwners
        dupSlots = foldlWithIndex (\slot acc owner -> case owner of
          Nothing -> Set.insert slot acc
          Just _ -> if Map.member slot c.registry then Set.insert slot acc else acc) Set.empty merged.slotOwners
        preKeys = (Set.toUnfoldable (Map.keys c.graph) :: Array String)
        invSet =
          if not isPass1 || Map.isEmpty c.graph then Set.empty
          else if broadPass1 then Map.keys c.graph
          else
            let directSeed k =
                  Map.member k c.invalidated
                    || Set.member k merged.augTargets
                    || Set.member k newSlots
                    || case lookupNode k of
                         Nothing -> true
                         Just n ->
                           let pureN = isPureDecl merged.scripts.members n
                               depHit = if pureN then A.any (\e -> case e.target of
                                          Just d -> Set.member d nodeKeys
                                          Nothing -> false) n.edges
                                        else A.any (\d -> Set.member d nodeKeys) n.deps
                           in depHit
                             || wildcardHit n
                             || (not (Set.isEmpty newSlots) && (A.any (\e -> e.target == Nothing && Set.member e.spec newSlots) n.edges || A.any (\nm -> Set.member nm newSlots) n.ambientNames))
                             || (not (A.null allContribNames) && not pureN && mayContain allContribNames k)
                seed0 = A.foldl (\s k -> if directSeed k then Set.insert k s else s) Set.empty preKeys
                revDeps = A.foldl (\m k -> case lookupNode k of
                  Nothing -> m
                  Just n -> A.foldl (\m2 d -> if Map.member d c.graph then Map.insertWith (<>) d [k] m2 else m2) m n.deps) Map.empty preKeys
                close List.Nil seen = seen
                close (List.Cons k rest) seen =
                  let parents = A.filter (\p -> not (Set.member p seen)) (fromMaybe [] (Map.lookup k revDeps))
                      seen' = A.foldl (flip Set.insert) seen parents
                      q' = A.foldl (flip List.Cons) rest parents
                  in close q' seen'
            in if Set.isEmpty seed0 then Set.empty else close (List.fromFoldable seed0) seed0
        pass1Inv =
          if not isPass1 || Map.isEmpty c.graph then merged.invalidated
          else if broadPass1 then Map.union c.graph c.invalidated
          else if Set.isEmpty invSet then c.invalidated
          else Map.union (Map.filterKeys (\k -> Set.member k invSet) c.graph) c.invalidated
        needsPass2 n =
          let pureN = isPureDecl merged.scripts.members n
              depHit = if pureN then A.any (\e -> case e.target of
                         Just d -> (d /= n.key && Set.member d nodeKeys) || Set.member d invSet
                         Nothing -> false) n.edges
                       else A.any (\d -> (d /= n.key && Set.member d nodeKeys) || Set.member d invSet) n.deps
          in Set.member n.key merged.deferred
            || Set.member n.key merged.augTargets
            || depHit
            || wildcardHit n
            || (not (Set.isEmpty newSlots) && A.any (\e -> e.target == Nothing && Set.member e.spec newSlots && edgeKept n.key e) n.edges)
            || (not (Set.isEmpty dupSlots) && A.any (\nm -> Set.member nm dupSlots) n.ambientNames)
            || (not (A.null allContribNames) && not pureN &&
                  let otherNames = A.filter (\nm -> Map.lookup nm merged.nameOwners /= Just (Just n.key)) allContribNames
                  in not (A.null otherNames) && mayContain otherNames n.key)
        cleanNodes = map (\(Tuple n _) -> n) cleanPairs
        pass1Def =
          if not isPass1 || (A.length todo < 2 && Map.isEmpty c.graph) then merged.deferred
          else if broadPass1 then Set.union merged.deferred nodeKeys
          else A.foldl (\s n -> if needsPass2 n then Set.insert n.key s else s) merged.deferred cleanNodes
        ambientVals' = if merged.contributed then Nothing else c.ambientValues
        cache' = c { graph = merged.graph, registry = merged.registry, shared = finalShared
                   , fragments = merged.fragments, ambient = merged.ambient, ambientValues = ambientVals'
                   , scripts = merged.scripts, umd = merged.umd, deferred = pass1Def, invalidated = pass1Inv
                   , trackDelta = false, sharedDelta = List.Nil, ambientDelta = List.Nil
                   , globalDelta = List.Nil, scriptDelta = List.Nil, umdDelta = List.Nil, selfDeferred = false, deltaOverflow = false }
        initSharedKeys = Set.union merged.sharedKeys (Map.keys merged.touchedTypes)
    if A.null dirtyNodes then
      pure (Just { cache: cache', touchedTypes: merged.touchedTypes, ownerPublic: merged.ownerPublic, ambientIds: Set.toUnfoldable merged.ambIds, nonMerge: merged.nonMerge, sharedKeys: initSharedKeys })
    else do
      tracePhase ("glob-hybrid (clean=" <> show (A.length cleanPairs) <> ",dirty=" <> show (A.length dirtyNodes) <> ")")
      let runDirty acc n =
            if Map.member n.key acc.cache.graph then pure acc
            else do
              let c0 = acc.cache { trackDelta = true, skipSharedInsert = false, sharedDelta = List.Nil, ambientDelta = List.Nil, globalDelta = List.Nil, scriptDelta = List.Nil, umdDelta = List.Nil, deltaOverflow = false }
              c1 <- loadNode opts n.external [] c0 n
              let shDelta = A.fromFoldable (List.reverse c1.sharedDelta)
                  tt' = A.foldl (\m (Tuple k _) -> Map.insert k n.key m) acc.touchedTypes shDelta
                  sk' = A.foldl (\s (Tuple k _) -> Set.insert k s) acc.sharedKeys shDelta
                  ai' = foldl (\s gd -> case gd.values of
                    Just _ -> Set.insert gd.id s
                    Nothing -> s) acc.ambIds c1.globalDelta
              pure { cache: c1 { trackDelta = false, sharedDelta = List.Nil, ambientDelta = List.Nil, globalDelta = List.Nil, scriptDelta = List.Nil, umdDelta = List.Nil, selfDeferred = false, deltaOverflow = false }
                   , touchedTypes: tt', sharedKeys: sk', ambIds: ai' }
      dirtyRes <- foldEffect runDirty { cache: withAmbientVals cache', touchedTypes: merged.touchedTypes, sharedKeys: initSharedKeys, ambIds: merged.ambIds } dirtyNodes
      let hasGuard = case mbGuard of
            Just _ -> true
            Nothing -> false
          dirtyChangedGlobals = Map.size dirtyRes.cache.ambient /= Map.size cache'.ambient
            || Map.size dirtyRes.cache.scripts.members /= Map.size cache'.scripts.members
      if hasGuard && dirtyChangedGlobals then pure Nothing
      else pure (Just { cache: dirtyRes.cache, touchedTypes: dirtyRes.touchedTypes, ownerPublic: merged.ownerPublic, ambientIds: Set.toUnfoldable dirtyRes.ambIds, nonMerge: merged.nonMerge, sharedKeys: dirtyRes.sharedKeys })

surfaceChanged :: Graph -> Graph -> String -> Boolean
surfaceChanged before after key = case Map.lookup key before, Map.lookup key after of
  Just { info: Checked x _ }, Just { info: Checked y _ } -> not (Cycles.same x y)
  Just { info: Script }, Just { info: Script } -> false
  _, _ -> true

surfaceDiff :: Graph -> Graph -> String -> Int
surfaceDiff before after key = case Map.lookup key before, Map.lookup key after of
  Just { info: Checked x _ }, Just { info: Checked y _ } -> Cycles.diffSurface x y
  Just { info: Script }, Just { info: Script } -> 0
  _, _ -> 2

type BuiltGraph = { cache :: Cache, hadEarly :: Boolean }

sameBinding :: Binding -> Binding -> Boolean
sameBinding a b = a.name == b.name && a.typeOnly == b.typeOnly && a.isInterface == b.isInterface && (sameTypeRef a.ty b.ty || sameType a.ty b.ty)

sameBindings :: Array Binding -> Array Binding -> Boolean
sameBindings xs ys = A.length xs == A.length ys && A.all identity (A.zipWith sameBinding xs ys)

sameDef :: Definition -> Definition -> Boolean
sameDef a b = case a, b of
  AliasBody p1 t1 o1 s1 i1, AliasBody p2 t2 o2 s2 i2 ->
    o1 == o2 && s1 == s2 && i1 == i2 && A.length p1 == A.length p2 && (sameTypeRef t1 t2 || sameType t1 t2)
  Parameter t1, Parameter t2 -> sameTypeRef t1 t2 || sameType t1 t2
  _, _ -> false

type DagPlan =
  { nSccs :: Int
  , sccOwner :: Names.Index Int
  , depIndices :: Array (Array Int)
  , priorities :: Array Int
  , hasConsumer :: Array Boolean
  , totalWeight :: Int
  }

type DagItem = { sccIdx :: Int, comp :: Array String, input :: Maybe Input }

type DagPlanEnv =
  { opts :: Options
  , discNodeIdx :: Names.Index Int
  , finalNodeArr :: Array DiscoveredNode
  , planDepsArr :: Array (Array String)
  , demandActive :: Maybe (Set.Set String)
  , weightArr :: Array Int
  , stmtSizeArr :: Array Int
  , globalHasConsumer :: Names.Index Unit
  }

type DagRunner =
  { loadKeys :: Cache -> Array String -> Effect Cache
  , buildDagPlan :: (String -> Array String) -> Array (Array String) -> DagPlan
  , runSccsDag :: (String -> Array String) -> Int -> Cache -> Array (Array String) -> Effect Cache
  , runSccsDagWithPlan :: Boolean -> Maybe DagPlan -> (String -> Array String) -> Int -> Cache -> Array (Array String) -> Effect Cache
  , runDeclSubset :: Cache -> Array String -> Effect Cache
  }

type PhaseCRunPlan =
  { evictFinal :: Boolean
  , mbPreDagPlan :: Maybe DagPlan
  , keyIdx :: Names.Index Unit
  , sccs :: Array (Array String)
  }

type PreparedPhaseC =
  { meta ::
      { files :: Array String
      , hadEarly :: Boolean
      , libFiles :: Array String
      , dagEnv :: DagPlanEnv
      , runPlan :: Maybe PhaseCRunPlan
      }
  , cache :: Cache
  }

loadPreludeWith :: Options -> String -> Array String -> Cache -> Effect Cache
loadPreludeWith opts owner libFiles cache = do
  let library acc name = do
        path <- resolveTypes acc.lookup opts owner name
        case path of
          Just file -> do
            canonical <- Lookup.canonical acc.lookup file
            key <- Lookup.moduleId acc.lookup canonical
            if Set.member key acc.skipRef || Map.member key acc.graph then pure acc
            else load opts true [] acc file
          Nothing -> do
            let message = "error TS2688: Cannot find type definition file for '" <> name <> "'."
                output = { file: owner, errors: [message], js: "", mappings: "", dts: "", directives: [], declarationError: "", canEmit: false }
            pure (acc { graph = Map.insert ("@types:" <> name) { path: "@types:" <> name, output, info: Invalid, syntax: Nothing } acc.graph })
      loadLibFile acc file = do
        p <- Lookup.canonical acc.lookup file
        key <- Lookup.moduleId acc.lookup p
        if Set.member key acc.skipRef || Map.member key acc.graph then pure acc
        else load opts true [] acc file
  afterLibs <- if A.null libFiles then pure cache else foldEffect loadLibFile cache libFiles
  if A.null opts.typePackages then pure afterLibs else foldEffect library afterLibs opts.typePackages

planDepsWithEnv :: DagPlanEnv -> String -> Array String
planDepsWithEnv env k = case env.demandActive of
  Just active -> case Names.lookup k env.discNodeIdx >>= A.index env.planDepsArr of
    Just ds -> ds
    Nothing -> case lookupByIdx env.discNodeIdx env.finalNodeArr k of
      Just n -> A.filter (\d -> Set.member d active) n.deps
      Nothing -> []
  Nothing -> case lookupByIdx env.discNodeIdx env.finalNodeArr k of
    Just n -> n.deps
    Nothing -> []

evictDagItems :: Names.Index Int -> Maybe (Set.Set String) -> Array (Array String) -> Cache -> { items :: Array DagItem, cache :: Cache }
evictDagItems discNodeIdx mbKeepSet readySeg c = case mbKeepSet of
  Nothing ->
    { items: A.mapWithIndex (\i comp -> { sccIdx: i, comp, input: Nothing }) readySeg
    , cache: c
    }
  Just keepSet ->
    let res = ST.run do
          pArr <- STA.thaw c.parsedArr
          items <- STA.new
          ST.for 0 (A.length readySeg) \i -> case A.index readySeg i of
            Just comp@[k] | not (Set.member k keepSet), Just slotIdx <- Names.lookup k discNodeIdx -> do
              mbInp <- STA.peek slotIdx pArr
              case mbInp of
                Just inp@(Source _) -> do
                  _ <- STA.poke slotIdx Evicted pArr
                  void (STA.push { sccIdx: i, comp, input: Just inp } items)
                _ -> void (STA.push { sccIdx: i, comp, input: Nothing } items)
            Just comp -> void (STA.push { sccIdx: i, comp, input: Nothing } items)
            Nothing -> pure unit
          ST.for 0 (A.length c.nodeArr) \i -> case A.index c.nodeArr i of
            Just n | Map.member n.key c.graph && not (Set.member n.key keepSet) -> do
              mbInp <- STA.peek i pArr
              case mbInp of
                Just Evicted -> pure unit
                Just _ -> void (STA.poke i Evicted pArr)
                Nothing -> pure unit
            _ -> pure unit
          pFrozen <- STA.unsafeFreeze pArr
          itemsFrozen <- STA.unsafeFreeze items
          pure { pFrozen, itemsFrozen }
    in { items: res.itemsFrozen, cache: c { parsedArr = res.pFrozen } }

withAmbientVals :: Cache -> Cache
withAmbientVals cache = case cache.ambientValues of
  Just _ -> cache
  Nothing -> if Map.isEmpty cache.ambient then cache
             else cache { ambientValues = Just (makeAmbientValues cache.scripts.kinds cache.shared (Script.values cache.scripts "" cache.ambient)) }

mkDagRunner :: DagPlanEnv -> DagRunner
mkDagRunner env =
  let opts = env.opts
      discNodeIdx = env.discNodeIdx
      finalNodeArr = env.finalNodeArr
      weightArr = env.weightArr
      stmtSizeArr = env.stmtSizeArr
      globalHasConsumer = env.globalHasConsumer
      lookupNode k = lookupByIdx discNodeIdx finalNodeArr k
      planDepsOf = planDepsWithEnv env
      loadKeys c ks = foldEffect (\acc k -> case lookupNode k of
        Just n -> loadNode opts n.external [] acc n
        Nothing -> pure acc) c ks
      loadCyclicSeq c many = do
        let regBefore = Map.size c.registry
            ambBefore = Map.size c.ambient
            umdBefore = Map.size c.umd
            hadDeferred = not (Set.isEmpty c.deferred)
            hadInvalid = not (Map.isEmpty c.invalidated)
            outerSeed = c.seed
            outerDefer = c.deferBodies
            outerPending = c.pendingChecks
            deferCyc = not opts.noCheck
            hasStar k = case lookupNode k of
              Just n -> A.any (\e -> e.forward && e.star) n.edges
              Nothing -> false
            splitStar = A.partition hasStar many
            starOrdered =
              if A.length splitStar.yes <= 1 then splitStar.yes
              else
                let starSet = Set.fromFoldable splitStar.yes
                    starDepsOf k = A.filter (\d -> Set.member d starSet && d /= k) (planDepsOf k)
                in A.concat (Graph.stronglyConnected splitStar.yes starDepsOf)
            hasImpl = A.any (\k -> case lookupNode k of
              Just n -> not n.declaration
              Nothing -> false) many
            stmtSize k = fromMaybe 0 (Names.lookup k discNodeIdx >>= A.index stmtSizeArr)
            -- Visit smaller non-barrel modules first, large modules last, and
            -- topologically ordered star barrels at the end so multi-hop barrel
            -- chains propagate in one pass and Gauss-Seidel converges faster.
            -- Preserve discovery order for declaration-only SCCs whose LazyDecl
            -- entries do not have parsed statement counts.
            convKeys =
              if not hasImpl then
                if A.null splitStar.yes || A.null splitStar.no then many
                else splitStar.no <> starOrdered
              else
                let sortedNonStar = A.sortBy (\a b -> compare (stmtSize a) (stmtSize b)) splitStar.no
                in if A.null splitStar.yes || A.null splitStar.no then
                     A.sortBy (\a b -> compare (stmtSize a) (stmtSize b)) many
                   else sortedNonStar <> starOrdered
            orderedKeys = convKeys
            manySet = Set.fromFoldable orderedKeys
            posMap = A.foldl (\m (Tuple i k) -> Map.insert k i m) Map.empty (A.mapWithIndex Tuple convKeys)
            posOf k = fromMaybe 0 (Map.lookup k posMap)
            directInMany k = A.filter (\d -> Set.member d manySet) (planDepsOf k)
            allChecked g = A.all (\k -> case Map.lookup k g of
              Just { info: Checked _ _ } -> true
              _ -> false) convKeys
            outerTrack = c.trackDelta
            finishCyclic res =
              if outerDefer then
                pure (res { deferBodies = true, trackDelta = outerTrack, pendingChecks = res.pendingChecks <> outerPending })
              else if List.null res.pendingChecks then
                pure (res { deferBodies = false, trackDelta = outerTrack, pendingChecks = outerPending })
              else do
                let nItems = foldl (\acc fc -> acc + A.length fc.pending) 0 res.pendingChecks
                ran <- traceSpan ("cyc-pending(" <> show nItems <> ")") (runPendingChecks (res { deferBodies = false, trackDelta = outerTrack }))
                pure (ran { pendingChecks = outerPending })
            pendingToList pendMap = A.foldl (\acc k -> case Map.lookup k pendMap of
              Just fc -> List.Cons fc acc
              Nothing -> acc) List.Nil convKeys
        let useProvP1 = hasImpl && A.length orderedKeys >= 2 && deferCyc && not hadDeferred && not hadInvalid && Map.isEmpty outerSeed
        p1 <- traceSpan ("cyc-p1(" <> show (A.length orderedKeys) <> ")") (loadKeys (c { deferBodies = deferCyc, provisionalP1 = useProvP1, pendingChecks = List.Nil }) orderedKeys)
        let internalCyclesOnly = Set.subset p1.cycles manySet && Map.isEmpty (Cycles.diagnose p1.inference)
            convergeFull rounds prev = do
              let cleared = A.foldl (flip Map.delete) prev.graph orderedKeys
                  nextSeed = if Map.isEmpty outerSeed then prev.graph else Map.union prev.graph outerSeed
                  startNext = prev { graph = cleared, seed = nextSeed, deferred = Set.empty, invalidated = Map.empty, cycles = Set.empty, inference = Map.empty, deferBodies = deferCyc, provisionalP1 = false, pendingChecks = List.Nil }
              next <- traceSpan ("cyc-conv-r" <> show (8 - rounds) <> "(" <> show (A.length orderedKeys) <> ")") (loadKeys startNext orderedKeys)
              let cleanNext = Map.isEmpty next.invalidated && Map.isEmpty (Cycles.diagnose next.inference)
                    && Map.size next.registry == regBefore && Map.size next.ambient == ambBefore && Map.size next.umd == umdBefore
                    && Set.subset next.cycles manySet
              if not cleanNext then
                finishCyclic (next { seed = outerSeed, cycles = Set.union prev.cycles next.cycles, inference = Map.union next.inference p1.inference })
              else if A.all (\k -> not (surfaceChanged prev.graph next.graph k)) orderedKeys then
                finishCyclic (next { seed = outerSeed, deferred = Set.difference next.deferred manySet, cycles = Set.empty, inference = c.inference })
              else if rounds > 1 then
                convergeFull (rounds - 1) (next { pendingChecks = List.Nil })
              else
                finishCyclic (next { seed = outerSeed, cycles = Set.union p1.cycles next.cycles, inference = Map.union next.inference p1.inference })
            -- Gauss-Seidel incremental convergence: update one module at a time
            -- in `convKeys` order while keeping all other modules' latest
            -- converged `Checked` entries in `graph`. On subsequent rounds,
            -- skip any module whose direct imports and later shared-writing
            -- modules did not change since it last ran.
            convergeGS rounds prev prevPend changedPrev sharedPrev =
              if not (allChecked prev.graph) then convergeFull rounds prev
              else do
                let prevGraph = prev.graph
                    nextSeed = if Map.isEmpty outerSeed then prevGraph else Map.union prevGraph outerSeed
                    startCache = prev { seed = nextSeed, deferred = Set.empty, invalidated = Map.empty, cycles = Set.empty, inference = Map.empty, deferBodies = deferCyc, provisionalP1 = false, trackDelta = true, pendingChecks = List.Nil, sharedDelta = List.Nil }
                    sharedPrevArr = A.filter (\k -> Set.member k sharedPrev) convKeys
                    runOne st k =
                      let i = posOf k
                          dDeps = directInMany k
                          needsDirect = A.any (\d ->
                            let pd = posOf d
                            in if pd < i then Set.member d st.changed
                               else if pd > i then Set.member d changedPrev
                               else Set.member d changedPrev) dDeps
                          needsShared =
                            not (Set.isEmpty st.sharedChanged)
                            || A.any (\d -> posOf d > i && d /= k) sharedPrevArr
                          mustRun = rounds == 7 || needsDirect || needsShared || Set.member k prev.cycles
                      in if not mustRun then pure st
                         else case lookupNode k of
                           Nothing -> pure st
                           Just n -> do
                             let gDel = Map.delete k st.cache.graph
                                 cIn = st.cache { graph = gDel, pendingChecks = List.Nil, sharedDelta = List.Nil }
                             cOut <- loadNode opts n.external [] cIn n
                             let surfDiff = surfaceChanged prevGraph cOut.graph k
                                 wroteShared = not (List.null cOut.sharedDelta)
                                 pend' = case cOut.pendingChecks of
                                   List.Nil -> Map.delete k st.pend
                                   ps -> foldl (\m fc -> Map.insert fc.key fc m) st.pend ps
                                 accDelta = if outerTrack then cOut.sharedDelta <> st.accDelta else st.accDelta
                             pure { cache: cOut { sharedDelta = List.Nil, pendingChecks = List.Nil }
                                  , pend: pend'
                                  , changed: if surfDiff then Set.insert k st.changed else st.changed
                                  , sharedChanged: if surfDiff && wroteShared then Set.insert k st.sharedChanged else st.sharedChanged
                                  , ran: st.ran + 1
                                  , accDelta }
                    initSt = { cache: startCache, pend: prevPend, changed: Set.empty, sharedChanged: Set.empty, ran: 0, accDelta: prev.sharedDelta }
                st <- traceSpan ("cyc-gs-r" <> show (8 - rounds) <> "(" <> show (A.length convKeys) <> ")") (foldEffect runOne initSt convKeys)
                tracePhase ("cyc-gs-r" <> show (8 - rounds) <> " ran=" <> show st.ran <> " chg=" <> show (Set.size st.changed) <> " sh=" <> show (Set.size st.sharedChanged))
                let next = st.cache { sharedDelta = st.accDelta, pendingChecks = pendingToList st.pend }
                    cleanNext = Map.isEmpty next.invalidated && Map.isEmpty (Cycles.diagnose next.inference)
                      && Map.size next.registry == regBefore && Map.size next.ambient == ambBefore && Map.size next.umd == umdBefore
                      && Set.subset next.cycles manySet
                if not cleanNext then
                  finishCyclic (next { seed = outerSeed, cycles = Set.union prev.cycles next.cycles, inference = Map.union next.inference p1.inference })
                else if Set.isEmpty st.changed then
                  finishCyclic (next { seed = outerSeed, deferred = Set.difference next.deferred manySet, cycles = Set.empty, inference = c.inference })
                else if rounds > 1 then
                  convergeGS (rounds - 1) (next { pendingChecks = List.Nil }) st.pend st.changed st.sharedChanged
                else
                  finishCyclic (next { seed = outerSeed, cycles = Set.union p1.cycles next.cycles, inference = Map.union next.inference p1.inference })
        if hadDeferred || hadInvalid || not (Map.isEmpty p1.invalidated) || not internalCyclesOnly
          || Map.size p1.registry /= regBefore || Map.size p1.ambient /= ambBefore || Map.size p1.umd /= umdBefore then
          if useProvP1 then do
            p1Full <- loadKeys (c { deferBodies = deferCyc, provisionalP1 = false, pendingChecks = List.Nil }) orderedKeys
            finishCyclic p1Full
          else finishCyclic p1
        else if useProvP1 then
          convergeGS 7 (p1 { provisionalP1 = false, pendingChecks = List.Nil }) Map.empty manySet manySet
        else if Set.isEmpty p1.deferred && Set.isEmpty p1.cycles then finishCyclic p1
        else if Set.isEmpty p1.cycles && not (Map.isEmpty outerSeed) && A.all (\k -> not (surfaceChanged outerSeed p1.graph k)) orderedKeys then
          finishCyclic (p1 { seed = outerSeed, deferred = Set.difference p1.deferred manySet })
        else if not (Set.isEmpty p1.cycles) then
          convergeGS 7 (p1 { pendingChecks = List.Nil }) Map.empty manySet manySet
        else do
          let cleared = A.foldl (flip Map.delete) p1.graph orderedKeys
              nextSeed = if Map.isEmpty outerSeed then p1.graph else Map.union p1.graph outerSeed
              start2 = p1 { graph = cleared, seed = nextSeed, deferred = Set.empty, invalidated = Map.empty, deferBodies = deferCyc, provisionalP1 = false, pendingChecks = List.Nil }
          p2 <- traceSpan ("cyc-p2(" <> show (A.length orderedKeys) <> ")") (loadKeys start2 orderedKeys)
          finishCyclic (p2 { seed = outerSeed, deferred = Set.difference p2.deferred manySet })
      loadCyclicImplPar c many = do
        let manySet = Set.fromFoldable many
            outerBlock = c.block
            innerBlock = Set.union outerBlock manySet
            outerSeed = c.seed
            outerDefer = c.deferBodies
            outerPending = c.pendingChecks
            outerTrack = c.trackDelta
            mergeSeed a b = if Map.isEmpty b then a else Map.union a b
            sccDeps k = A.filter (\d -> Set.member d manySet && d /= k) (planDepsOf k)
            valDeps k = case lookupNode k of
              Nothing -> sccDeps k
              Just n ->
                let vals = A.foldl (\s e -> case e.target of
                      Just t | not e.typeOnly && t /= k && Set.member t manySet -> Set.insert t s
                      _ -> s) Set.empty n.edges
                in A.filter (\d -> Set.member d vals) (sccDeps k)
            order = Graph.feedbackOrder many valDeps
            posMap = A.foldl (\m (Tuple i k) -> Map.insert k i m) Map.empty (A.mapWithIndex Tuple order)
            posOf k = fromMaybe 0 (Map.lookup k posMap)
            valFwdDeps k = A.filter (\d -> posOf d < posOf k) (valDeps k)
            allChecked g = A.all (\k -> case Map.lookup k g of
              Just { info: Checked _ _ } -> true
              _ -> false) order
            splitChunks :: forall a. Int -> Array a -> Array (Array a)
            splitChunks nCh xs =
              let nX = A.length xs
                  stride = max 1 ((nX + nCh - 1) / nCh)
                  go i acc
                    | i >= nX = A.fromFoldable (List.reverse acc)
                    | otherwise = go (i + stride) (List.Cons (A.slice i (min nX (i + stride)) xs) acc)
              in go 0 List.Nil
            findChangedPar prevG currG subset =
              if A.length subset < 24 then pure (A.filter (surfaceChanged prevG currG) subset)
              else map A.concat (parTraverse (\ch -> pure (A.filter (surfaceChanged prevG currG) ch)) (splitChunks 8 subset))
            runRoundDag label depsFn prov keys base = do
              let dBase = base { block = innerBlock, deferred = Set.empty, invalidated = Map.empty
                               , cycles = Set.empty, provisionalP1 = prov, trackDelta = true
                               , pendingChecks = List.Nil, sharedDelta = List.Nil }
              if A.length keys < 2 then do
                res <- loadKeys dBase keys
                let clean = not res.deltaOverflow && Set.isEmpty res.cycles
                      && Map.isEmpty res.invalidated && List.null res.globalDelta && List.null res.scriptDelta
                pure (if clean then Just (res { provisionalP1 = false }) else Nothing)
              else do
                let keySet = Set.fromFoldable keys
                    subDeps k = A.filter (\d -> Set.member d keySet) (depsFn k)
                    dagSccs = map (\k -> [k]) keys
                res <- traceSpan label (tryDagSegmentCore true Nothing Nothing Nothing subDeps 1 dBase dagSccs)
                pure (map (\ok -> ok { provisionalP1 = false }) res)
            finishImplCyclic mbOverlay res =
              if outerDefer then do
                pend' <- case mbOverlay of
                  Just ov | not (Map.isEmpty ov) ->
                    let checks = A.fromFoldable res.pendingChecks
                        resolveOne fc = case fc.rebase of
                          Just reb | fc.needsRebase -> fc { pending = reb ov, needsRebase = false, rebase = Nothing }
                          _ -> fc
                        nReb = A.length (A.filter (\fc -> fc.needsRebase && isJust fc.rebase) checks)
                    in if nReb == 0 then pure res.pendingChecks
                       else if A.length checks >= 8 then do
                         chunks <- parTraverse (\ch -> pure (map resolveOne ch)) (splitChunks 10 checks)
                         pure (A.foldr List.Cons List.Nil (A.concat chunks))
                       else pure (map resolveOne res.pendingChecks)
                  _ -> pure res.pendingChecks
                pure (res { deferBodies = true, trackDelta = outerTrack, pendingChecks = pend' <> outerPending })
              else if List.null res.pendingChecks then
                pure (res { deferBodies = false, trackDelta = outerTrack, pendingChecks = outerPending })
              else do
                let nItems = foldl (\acc fc -> acc + A.length fc.pending) 0 res.pendingChecks
                ran <- traceSpan ("cyc-pending(" <> show nItems <> ")") (runPendingChecksWith mbOverlay (res { deferBodies = false, trackDelta = outerTrack }))
                pure (ran { pendingChecks = outerPending })
            pendingToListOf pendMap = A.foldl (\acc k -> case Map.lookup k pendMap of
              Just fc -> List.Cons fc acc
              Nothing -> acc) List.Nil order
            updatePendMap markRebase keysToReplace newChecks pendMap =
              let cleared = A.foldl (flip Map.delete) pendMap keysToReplace
              in foldl (\m fc -> Map.insert fc.key (fc { needsRebase = markRebase && isJust fc.rebase }) m) cleared newChecks
            addSharedOverlay ov delta =
              foldl (\m (Tuple k v) ->
                if CU.take 1 k == "#" || CU.take 6 k == "@base#" || CU.take 8 k == "@typeof#"
                then Map.insert k v m else m) ov delta
            markPendingRebase pendMap =
              map (\fc -> if fc.needsRebase || not (isJust fc.rebase) then fc else fc { needsRebase = true }) pendMap
            runSubsetOrdered label subset base =
              let subSet = Set.fromFoldable subset
                  subSccDeps k = A.filter (\d -> Set.member d subSet && d /= k) (sccDeps k)
                  subOrder = Graph.feedbackOrder subset subSccDeps
                  subPos = A.foldl (\m (Tuple i k) -> Map.insert k i m) Map.empty (A.mapWithIndex Tuple subOrder)
                  posIn k = fromMaybe 0 (Map.lookup k subPos)
                  subFwd k = A.filter (\d -> posIn d < posIn k) (subSccDeps k)
              in map (map (\res -> { res, passDeps: subFwd })) (runRoundDag label subFwd false subOrder base)
            runDirtyHybrid label subset base =
              -- Pure type-only files run first in type-topological order, then
              -- value-bearing files run in valFwdDeps order seeing the updated
              -- type files in the same pass.
              let subSet = Set.fromFoldable subset
                  valUsed = A.foldl (\s k -> A.foldl (\a d -> if Set.member d subSet then Set.insert d a else a) s (valDeps k)) Set.empty subset
                  pureType k = not (Set.member k valUsed) && A.null (valDeps k)
                  splitP = A.partition pureType subset
                  typeKeys = splitP.yes
                  valKeys = splitP.no
              in if A.null typeKeys || A.null valKeys then
                   let subValFwd k = A.filter (\d -> Set.member d subSet) (valFwdDeps k)
                   in map (map (\res -> { res, passDeps: subValFwd })) (runRoundDag label valFwdDeps false subset base)
                 else
                   let typeSet = Set.fromFoldable typeKeys
                       typeSubDeps k = A.filter (\d -> Set.member d typeSet && d /= k) (sccDeps k)
                       typeOrder = if A.length typeKeys <= 1 then typeKeys else Graph.feedbackOrder typeKeys typeSubDeps
                       fullOrder = typeOrder <> valKeys
                       fullPos = A.foldl (\m (Tuple i k) -> Map.insert k i m) Map.empty (A.mapWithIndex Tuple fullOrder)
                       posOfF k = fromMaybe 0 (Map.lookup k fullPos)
                       hybridDeps k =
                         if Set.member k typeSet then
                           A.filter (\d -> posOfF d < posOfF k) (typeSubDeps k)
                         else
                           let vds = A.filter (\d -> Set.member d subSet) (valFwdDeps k)
                               tds = A.filter (\d -> Set.member d typeSet && d /= k) (sccDeps k)
                           in vds <> tds
                   in map (map (\res -> { res, passDeps: hybridDeps })) (runRoundDag label hybridDeps false fullOrder base)
            runPass1 = do
              let seedNodes = A.mapMaybe (\k -> case lookupNode k, lookupByIdx discNodeIdx c.parsedArr k of
                    Just n, Just (Source p) -> Just { key: k, body: p.node, cursor: p.rest, edges: n.edges }
                    _, _ -> Nothing) order
              if A.length seedNodes /= A.length order then pure Nothing
              else do
                seeded <- traceSpan ("cyc-seed(" <> show (A.length order) <> ")") (delayEffect \_ -> CyclicSeed.build seedNodes c.shared)
                let emptyOut = { file: "", errors: [], js: "", mappings: "", dts: "", directives: [], declarationError: "", canEmit: false }
                    stubGraph = A.foldl (\g k -> case lookupNode k, Map.lookup k seeded.surfaces of
                      Just n, Just surf ->
                        Map.insert k { path: n.path, output: emptyOut, info: Checked surf (bindingIndex (A.length surf.public) surf.public), syntax: Nothing } g
                      _, _ -> g) Map.empty order
                    seed0 = mergeSeed stubGraph outerSeed
                    shared0 = seeded.shared
                r1 <- runRoundDag ("cyc-p1(" <> show (A.length order) <> ")") valFwdDeps true order (c { shared = shared0, seed = seed0 })
                case r1 of
                  Just c1 | allChecked c1.graph ->
                    let cleanShared1 = addSharedOverlay c.shared c1.sharedDelta
                    in pure (Just { g1: c1.graph, cleanShared1 })
                  _ -> pure Nothing
            runConverge = do
              p1 <- runPass1
              case p1 of
                Nothing -> pure Nothing
                Just { g1, cleanShared1 } -> do
                  trimFileMemo
                  r2 <- runRoundDag ("cyc-full(" <> show (A.length order) <> ")") valFwdDeps false order (c { shared = cleanShared1, seed = mergeSeed g1 outerSeed })
                  case r2 of
                    Nothing -> pure Nothing
                    Just c2 | not (allChecked c2.graph) -> pure Nothing
                    Just c2 -> do
                      let pend2 = updatePendMap false order c2.pendingChecks Map.empty
                          sd2 = if outerTrack then c2.sharedDelta <> c.sharedDelta else c.sharedDelta
                          sameParam p1' p2' =
                            p1'.name == p2'.name && p1'.modifier == p2'.modifier
                              && (sameTypeRef p1'.constraint p2'.constraint || sameType p1'.constraint p2'.constraint)
                              && (sameTypeRef p1'.defaultType p2'.defaultType || sameType p1'.defaultType p2'.defaultType)
                          sameTypePubBinding a b =
                            a.name == b.name && a.typeOnly == b.typeOnly && a.isInterface == b.isInterface
                              && A.length a.params == A.length b.params
                              && A.all identity (A.zipWith sameParam a.params b.params)
                              && (sameTypeRef a.ty b.ty || sameType a.ty b.ty)
                          defaultOrigin tgt nm =
                            { id: tgt <> "#" <> nm, restricted: false, importedOnly: false, immutable: false
                            , constEnum: false, implicit: Nothing, namespace: "", members: [] }
                          sameEffectiveOrigin tgt nm s0 s1 =
                            let a = fromMaybe (defaultOrigin tgt nm) (Map.lookup nm s0.origins)
                                b = fromMaybe (defaultOrigin tgt nm) (Map.lookup nm s1.origins)
                            in a.id == b.id && a.namespace == b.namespace && a.constEnum == b.constEnum
                                 && a.immutable == b.immutable && a.restricted == b.restricted
                                 && a.importedOnly == b.importedOnly && A.null a.members && A.null b.members
                          specIsTypeOnlyIn g tgt sp =
                            if sp.source == "*" || sp.local == "*" then false
                            else case Map.lookup tgt g of
                              Just { info: Checked s idx }
                                | not s.shorthand
                                , not (Map.member "=" s.origins)
                                , not (Map.member sp.source s.renamed) ->
                                  let bs = lookupBindings idx sp.source
                                  in not (A.null bs) && A.all _.typeOnly bs
                              _ -> false
                          typeSpecUnchangedBetween gPrev gCurr kQueries kReexp target sp =
                            if sp.source == "*" || sp.local == "*" then false
                            else case Map.lookup target gPrev, Map.lookup target gCurr of
                              Just { info: Checked s0 i0 }, Just { info: Checked s1 i1 }
                                | not s0.shorthand && not s1.shorthand
                                , not (Map.member "=" s0.origins) && not (Map.member "=" s1.origins)
                                , not (Map.member sp.source s0.renamed) && not (Map.member sp.source s1.renamed)
                                , sameEffectiveOrigin target sp.source s0 s1 ->
                                  let b0All = lookupBindings i0 sp.source
                                      b1All = lookupBindings i1 sp.source
                                      b0Type = A.filter _.typeOnly b0All
                                      b1Type = A.filter _.typeOnly b1All
                                      hasVal = A.any (not <<< _.typeOnly) b0All || A.any (not <<< _.typeOnly) b1All
                                      valSafe = not hasVal || (not (Set.member sp.local kQueries) && not (Set.member sp.local kReexp))
                                  in valSafe && not (A.null b0Type) && A.length b0Type == A.length b1Type
                                       && A.all identity (A.zipWith sameTypePubBinding b0Type b1Type)
                              _, _ -> false
                          hasOutputErrorsIn g k = case Map.lookup k g of
                            Just entry -> not (A.null entry.output.errors) || entry.output.declarationError /= ""
                            Nothing -> true
                          convergeFinal rounds prevGraph currF pendMap accSd touched passDepsOf = do
                            diffKeys <- findChangedPar prevGraph currF.graph touched
                            let splitDiff = A.partition (\k -> surfaceDiff prevGraph currF.graph k == 1) diffKeys
                                diff1Set = Set.fromFoldable splitDiff.yes
                                diff2Set = Set.fromFoldable splitDiff.no
                                pendMarked = if A.null diffKeys then pendMap else markPendingRebase pendMap
                            tracePhase ("cyc-dag-r" <> show (7 - rounds) <> " chg=" <> show (A.length diffKeys) <> "/" <> show (A.length touched) <> " d1=" <> show (A.length splitDiff.yes) <> " d2=" <> show (A.length splitDiff.no))
                            if A.null diffKeys then
                              let doneCache = currF { seed = outerSeed, block = outerBlock
                                                    , deferred = Set.difference currF.deferred manySet
                                                    , cycles = Set.empty, inference = c.inference
                                                    , pendingChecks = pendingToListOf pendMarked
                                                    , sharedDelta = accSd }
                              in pure (Just doneCache)
                            else if rounds <= 0 then
                              pure Nothing
                            else do
                              let touchedSet = Set.fromFoldable touched
                                  d1Info =
                                    if Set.isEmpty diff1Set then { keys: Set.empty, unknown: false }
                                    else
                                      let indexDefs ds = A.foldl (\m b -> Map.insertWith (<>) b.name [b] m) Map.empty ds
                                          collectOne acc tgt = case Map.lookup tgt prevGraph, Map.lookup tgt currF.graph of
                                            Just { info: Checked s0 _ }, Just { info: Checked s1 _ } ->
                                              let m0 = indexDefs s0.definitions
                                                  m1 = indexDefs s1.definitions
                                                  addDiff ks nm bs1 = case Map.lookup nm m0 of
                                                    Just bs0 | sameBindings bs0 bs1 -> ks
                                                    _ -> Set.insert nm ks
                                                  addRemoved ks nm _ = if Map.member nm m1 then ks else Set.insert nm ks
                                                  ks1 = foldlWithIndex (\nm ks bs1 -> addDiff ks nm bs1) acc.keys m1
                                                  ks2 = foldlWithIndex (\nm ks bs0 -> addRemoved ks nm bs0) ks1 m0
                                              in acc { keys = ks2 }
                                            _, _ -> acc { unknown = true }
                                      in A.foldl collectOne { keys: Set.empty, unknown: false } splitDiff.yes
                                  spineTouches d = case _ of
                                    _ | d >= 16 -> true
                                    TObject _ -> false
                                    TInfer -> false
                                    TAny -> false
                                    TUnknown -> false
                                    TNever -> false
                                    TVoid -> false
                                    TUndefined -> false
                                    TNull -> false
                                    TString -> false
                                    TNumber -> false
                                    TBoolean -> false
                                    TBigInt -> false
                                    TSymbol -> false
                                    TLiteral _ _ -> false
                                    TIntersection parts -> A.any (spineTouches (d + 1)) parts
                                    TNamed _ nm _ ->
                                      if Set.member nm d1Info.keys then true
                                      else case Map.lookup nm currF.shared of
                                        Just (AliasBody _ (TObject _) _ _ _) -> false
                                        Just (AliasBody _ inner _ _ _) -> spineTouches (d + 1) inner
                                        Just _ -> true
                                        Nothing -> not (Library.owner nm)
                                    _ -> true
                                  stmtReadsD1 k = case _ of
                                    Block xs -> A.any (stmtReadsD1 k) xs
                                    Class cls | not (inferred cls.parent) ->
                                      case Map.lookup ("@base##" <> k <> "#" <> cls.name) currF.shared of
                                        Just (AliasBody _ baseParent _ _ _) -> spineTouches 0 baseParent
                                        _ -> true
                                    Var _ "const" _ (TNamed _ _ _) (Arrow _ _ _ _ _ _) -> true
                                    _ -> false
                                  dirtyInfo = A.foldl (\st k ->
                                    let deps = sccDeps k
                                        alreadyInPass = if Set.member k touchedSet then Set.fromFoldable (passDepsOf k) else Set.empty
                                        unseen d = not (Set.member d alreadyInPass)
                                        hasD2 = A.any (\d -> Set.member d diff2Set && unseen d) deps
                                        hasD1 = A.any (\d -> Set.member d diff1Set && unseen d) deps
                                    in if not hasD2 && not hasD1 then st
                                       else
                                         let cleanDefer = case Map.lookup k pendMarked of
                                               Just fc -> fc.allDeferred && (A.null fc.pending || isJust fc.rebase)
                                               Nothing -> case lookupByIdx discNodeIdx c.parsedArr k of
                                                 Just (Source p) -> A.null p.node
                                                 _ -> false
                                             noErr = not (hasOutputErrorsIn currF.graph k)
                                         in if not cleanDefer then st { ks = A.snoc st.ks k, nc = st.nc + 1 }
                                            else if not noErr then st { ks = A.snoc st.ks k, ne = st.ne + 1 }
                                            else case lookupNode k, lookupByIdx discNodeIdx c.parsedArr k of
                                              Just n, Just (Source p) ->
                                                let hist = history p.rest
                                                    kQueries = hist.cold.queries
                                                    kReexp = foldl (\s cl -> if cl.from /= -1 then s else foldl (\s2 sp -> Set.insert sp.source s2) s cl.names) Set.empty hist.clauses
                                                    edgeD2 e = case e.target of
                                                      Just tgt | unseen tgt && Set.member tgt diff2Set ->
                                                        if e.forward || e.star || A.null e.names then true
                                                        else if e.typeOnly then
                                                          A.any (not <<< typeSpecUnchangedBetween prevGraph currF.graph kQueries kReexp tgt) e.names
                                                        else
                                                          A.any (\sp -> not (specIsTypeOnlyIn prevGraph tgt sp && specIsTypeOnlyIn currF.graph tgt sp
                                                            && typeSpecUnchangedBetween prevGraph currF.graph kQueries kReexp tgt sp)) e.names
                                                      _ -> false
                                                    edgeD1 e = case e.target of
                                                      Just tgt | unseen tgt && Set.member tgt diff1Set ->
                                                        not e.typeOnly && not e.forward && not e.star
                                                          && (A.null e.names || not (A.all (specIsTypeOnlyIn currF.graph tgt) e.names))
                                                      _ -> false
                                                    needsD1 =
                                                      if not hasD1 || not (A.any edgeD1 n.edges) then false
                                                      else if d1Info.unknown then true
                                                      else any (\cl -> cl.from == -3) hist.clauses || A.any (stmtReadsD1 k) p.node
                                                in if hasD2 && A.any edgeD2 n.edges then st { ks = A.snoc st.ks k, e2 = st.e2 + 1 }
                                                   else if needsD1 then st { ks = A.snoc st.ks k, e1 = st.e1 + 1 }
                                                   else st
                                              _, _ -> st { ks = A.snoc st.ks k, nc = st.nc + 1 }) { ks: [], nc: 0, ne: 0, e1: 0, e2: 0 } order
                                  dirty = dirtyInfo.ks
                              if A.null dirty then
                                let doneCache = currF { seed = outerSeed, block = outerBlock
                                                      , deferred = Set.difference currF.deferred manySet
                                                      , cycles = Set.empty, inference = c.inference
                                                      , pendingChecks = pendingToListOf pendMarked
                                                      , sharedDelta = accSd }
                                in pure (Just doneCache)
                              else do
                                trimFileMemo
                                let clearedD = A.foldl (flip Map.delete) currF.graph dirty
                                    nextSeed = mergeSeed currF.graph outerSeed
                                    lbl = "cyc-dag-d" <> show (8 - rounds) <> "(" <> show (A.length dirty) <> ":nc=" <> show dirtyInfo.nc <> ",ne=" <> show dirtyInfo.ne <> ",e1=" <> show dirtyInfo.e1 <> ",e2=" <> show dirtyInfo.e2 <> ")"
                                rn <-
                                  if A.length dirty <= 4 then
                                    runSubsetOrdered lbl dirty (currF { graph = clearedD, seed = nextSeed })
                                  else
                                    runDirtyHybrid lbl dirty (currF { graph = clearedD, seed = nextSeed })
                                case rn of
                                  Nothing -> pure Nothing
                                  Just { res: next } | not (allChecked next.graph) -> pure Nothing
                                  Just { res: next, passDeps } ->
                                    let pend' = updatePendMap false dirty next.pendingChecks pendMarked
                                        accSd' = if outerTrack then next.sharedDelta <> accSd else accSd
                                    in convergeFinal (rounds - 1) currF.graph next pend' accSd' dirty passDeps
                      convergeFinal 6 g1 c2 pend2 sd2 order valFwdDeps
        converged <- runConverge
        case converged of
          Nothing -> loadCyclicSeq c many
          Just doneCache ->
            finishImplCyclic (Just doneCache.shared) doneCache
      loadCyclicPar c many =
        let manyNodes = A.mapMaybe lookupNode many
            eligible = A.length manyNodes == A.length many && A.length many >= 2
              && opts.skipLibCheck && A.all (\n -> n.external && n.declaration) manyNodes
              && Set.isEmpty c.deferred && Map.isEmpty c.invalidated && Set.isEmpty c.cycles
              && A.all (\n -> not n.contributor && not (Map.member n.key c.scripts.targets)) manyNodes
            implEligible = A.length manyNodes == A.length many && A.length many >= 6
              && not opts.noCheck
              && Set.isEmpty c.deferred && Map.isEmpty c.invalidated && Set.isEmpty c.cycles
              && Map.isEmpty c.seed
              && A.all (\n -> not n.contributor && not (Map.member n.key c.scripts.targets)) manyNodes
        in if not eligible then
             if implEligible then loadCyclicImplPar c many else loadCyclicSeq c many
           else do
             let manySet = Set.fromFoldable many
                 outerBlock = c.block
                 innerBlock = Set.union outerBlock manySet
                 outerSeed = c.seed
                 mergeSeed a b = if Map.isEmpty b then a else Map.union a b
                 runWaves base seedFallback waves =
                   foldEffect (\acc waveNodes -> case acc of
                     Nothing -> pure Nothing
                     Just cur ->
                       if A.null waveNodes then pure (Just cur)
                       else
                         let curSeed = mergeSeed cur.graph seedFallback
                             wBase = cur { block = innerBlock, seed = curSeed, deferred = Set.empty, invalidated = Map.empty }
                         in loadBatchParallel false opts wBase waveNodes) (Just base) waves
                 isStarBarrel n = A.any (\e -> e.forward && e.star) n.edges
                 runSplit base seedFallback subsetNodes =
                   let splitKind = A.partition isStarBarrel subsetNodes
                       barrels = splitKind.yes
                       leaves = splitKind.no
                   in if A.null barrels || A.null leaves then
                        loadBatchParallel false opts base subsetNodes
                      else do
                        ra <- loadBatchParallel false opts base leaves
                        case ra of
                          Nothing -> pure Nothing
                          Just ca ->
                            let nextSeed = mergeSeed ca.graph seedFallback
                                baseB = ca { block = innerBlock, seed = nextSeed, deferred = Set.empty, invalidated = Map.empty }
                            in loadBatchParallel false opts baseB barrels
                 base1 = c { block = innerBlock, seed = outerSeed, deferred = Set.empty, invalidated = Map.empty }
                 splitAll = A.partition isStarBarrel manyNodes
                 allBarrels = splitAll.yes
                 allLeaves = splitAll.no
                 leafKeys = map _.key allLeaves
                 leafSet = Set.fromFoldable leafKeys
                 leafDeps k = A.filter (\d -> Set.member d leafSet && d /= k) (planDepsOf k)
                 leafSccs = if not (A.null allBarrels) && A.length allLeaves >= 4
                            then Graph.stronglyConnected leafKeys leafDeps
                            else []
                 useLeafDag = not (A.null leafSccs) && A.all (\comp -> A.length comp <= 2) leafSccs
             -- When re-export barrels tie together an otherwise mostly acyclic leaf
             -- subgraph, bind leaves in a barrier-free DAG in Round 1 so
             -- independent singleton leaves reach their final surface immediately,
             -- then re-bind only cyclic or barrel-importing leaves + barrels in Round 2.
             if useLeafDag then do
               let barrelKeys = map _.key allBarrels
                   barrelSet = Set.fromFoldable barrelKeys
                   leafWaves = Graph.wavesAsap leafSccs leafDeps
                   leafWaveNodes = map (\w -> A.mapMaybe lookupNode (A.concat w)) leafWaves
                   multiLeafSet = A.foldl (\s comp -> if A.length comp > 1 then A.foldl (flip Set.insert) s comp else s) Set.empty leafSccs
                   incompleteSet = A.foldl (\s k ->
                     if Set.member k multiLeafSet || A.any (\d -> Set.member d barrelSet) (planDepsOf k)
                     then Set.insert k s else s) Set.empty leafKeys
                   r2LeafSccs = A.mapMaybe (\comp ->
                     let todo = A.filter (\k -> Set.member k incompleteSet) comp
                     in if A.null todo then Nothing else Just todo) leafSccs
                   r2LeafWaves = A.filter (not <<< A.null) (map (\w -> A.filter (\n -> Set.member n.key incompleteSet) w) leafWaveNodes)
                   r2Keys = A.filter (\k -> Set.member k incompleteSet) leafKeys <> barrelKeys
                   runLeafPhase base seedFallback subSccs fallbackWaves = do
                     let dBase = base { block = innerBlock, seed = seedFallback, deferred = Set.empty, invalidated = Map.empty }
                     dagRes <- if A.length subSccs >= 2 then tryDagSegment leafDeps 1 dBase subSccs else pure Nothing
                     case dagRes of
                       Just ok -> pure (Just ok)
                       Nothing -> runWaves base seedFallback fallbackWaves
               r1Leaves <- runLeafPhase base1 outerSeed leafSccs leafWaveNodes
               r1 <- case r1Leaves of
                 Nothing -> pure Nothing
                 Just ca ->
                   let bBase = ca { block = innerBlock, seed = mergeSeed ca.graph outerSeed, deferred = Set.empty, invalidated = Map.empty }
                   in loadBatchParallel false opts bBase allBarrels
               case r1 of
                 Nothing -> loadCyclicSeq c many
                 Just c1 -> do
                   let seed1 = mergeSeed c1.graph outerSeed
                       clearedR2 = A.foldl (flip Map.delete) c1.graph r2Keys
                       base2 = c1 { graph = clearedR2, block = innerBlock, seed = seed1, deferred = Set.empty, invalidated = Map.empty }
                   r2Leaves <- runLeafPhase base2 seed1 r2LeafSccs r2LeafWaves
                   r2 <- case r2Leaves of
                     Nothing -> pure Nothing
                     Just ca2 ->
                       let bBase2 = ca2 { block = innerBlock, seed = mergeSeed ca2.graph seed1, deferred = Set.empty, invalidated = Map.empty }
                       in loadBatchParallel false opts bBase2 allBarrels
                   case r2 of
                     Nothing -> loadCyclicSeq c many
                     Just c2 -> do
                       let converge rounds prev curr touched =
                             let diffKeys = Set.fromFoldable (A.filter (surfaceChanged prev.graph curr.graph) touched)
                             in if Set.isEmpty diffKeys then
                                  pure (Just (curr { seed = outerSeed, block = outerBlock, deferred = Set.empty }))
                                else if rounds <= 0 then pure Nothing
                                else do
                                  let dirty = A.filter (\k -> A.any (\d -> Set.member d diffKeys) (planDepsOf k)) many
                                  if A.null dirty then
                                    pure (Just (curr { seed = outerSeed, block = outerBlock, deferred = Set.empty }))
                                  else do
                                    let dirtyNodes = A.mapMaybe lookupNode dirty
                                        cleared = A.foldl (flip Map.delete) curr.graph dirty
                                        seedN = mergeSeed curr.graph outerSeed
                                        baseN = curr { graph = cleared, seed = seedN, block = innerBlock, deferred = Set.empty, invalidated = Map.empty }
                                    rn <- runSplit baseN seedN dirtyNodes
                                    case rn of
                                      Nothing -> pure Nothing
                                      Just next -> converge (rounds - 1) curr next dirty
                       done <- converge 6 c1 c2 r2Keys
                       case done of
                         Just finalScc -> pure finalScc
                         Nothing -> loadCyclicSeq c many
             else if A.length manyNodes >= 24 then do
               -- Forward-DAG feedback execution for large cyclic SCCs:
               -- order nodes to minimize back-edges (`feedbackOrder`), bind the
               -- acyclic forward subgraph in Round 1 without wave barriers so
               -- forward edges converge immediately, then re-bind only true
               -- back-edge / shared-reading nodes in Round 2 and converge any
               -- remaining changed surfaces in forward-DAG passes.
               let sccDeps k = A.filter (\d -> Set.member d manySet && d /= k) (planDepsOf k)
                   order = Graph.feedbackOrder many sccDeps
                   posIdx = Names.fromPairs (A.mapWithIndex (\i k -> Tuple k i) order)
                   posOf k = fromMaybe 0 (Names.lookup k posIdx)
                   fwdDeps k = A.filter (\d -> posOf d < posOf k) (sccDeps k)
                   manyIdx = Names.fromKeys many
                   readsSharedOf k = case lookupNode k, lookupByIdx discNodeIdx c.parsedArr k of
                     Just n, Just (Source tree) | opts.skipLibCheck && n.external && n.declaration ->
                       StubPhase.readsPhaseBShared manyIdx (Map.lookup k c.plans) n.edges tree.node (history tree.rest)
                     Just n, Just (LazyDecl _ idx) | opts.skipLibCheck && n.external && n.declaration ->
                       StubPhase.lazyReadsPhaseBShared (Map.lookup k c.plans) idx
                     _, _ -> true
                   splitChunks :: forall a. Int -> Array a -> Array (Array a)
                   splitChunks nCh xs =
                     let nX = A.length xs
                         stride = max 1 ((nX + nCh - 1) / nCh)
                         go i acc
                           | i >= nX = A.fromFoldable (List.reverse acc)
                           | otherwise = go (i + stride) (List.Cons (A.slice i (min nX (i + stride)) xs) acc)
                     in go 0 List.Nil
                   classifyDiff prevG currG k = case surfaceDiff prevG currG k of
                     2 -> Just (Tuple k true)
                     1 -> Just (Tuple k false)
                     _ -> Nothing
                   findDiffInfoPar prevG currG touched =
                     if A.length touched < 24 then pure (A.mapMaybe (classifyDiff prevG currG) touched)
                     else map A.concat (parTraverse (\ch -> pure (A.mapMaybe (classifyDiff prevG currG) ch)) (splitChunks 8 touched))
                   runFwdDag base seedFallback subsetKeys =
                     if A.null subsetKeys then pure (Just base)
                     else
                       let dBase = base { block = innerBlock, seed = mergeSeed base.graph seedFallback, deferred = Set.empty, invalidated = Map.empty, trackDelta = true }
                           finish ok = if c.trackDelta then ok else ok { trackDelta = false, sharedDelta = List.Nil }
                       in if A.length subsetKeys == 1 then
                            map (map finish) (loadBatchParallel false opts dBase (A.mapMaybe lookupNode subsetKeys))
                          else do
                            let subSet = Set.fromFoldable subsetKeys
                                subDeps k = A.filter (\d -> Set.member d subSet) (fwdDeps k)
                                subSccs = map (\k -> [k]) subsetKeys
                            dagRes <- tryDagSegment subDeps 1 dBase subSccs
                            case dagRes of
                              Just ok -> pure (Just (finish ok))
                              Nothing -> map (map finish) (loadBatchParallel false opts dBase (A.mapMaybe lookupNode subsetKeys))
               readsSharedParts <- parTraverse (\ch -> pure (A.filter readsSharedOf ch)) (splitChunks 8 many)
               let readsSharedList = A.concat readsSharedParts
                   readsSharedSet = Set.fromFoldable readsSharedList
                   needsR2 k =
                     let myP = posOf k
                     in Set.member k readsSharedSet
                       || A.any (\d -> posOf d >= myP) (sccDeps k)
                   r2Keys = A.filter needsR2 order
               r1 <- traceSpan ("cyc-R1(" <> show (A.length order) <> ")") (runFwdDag base1 outerSeed order)
               case r1 of
                 Nothing -> loadCyclicSeq c many
                 Just c1 -> do
                   let seed1 = mergeSeed c1.graph outerSeed
                       cleared2 = A.foldl (flip Map.delete) c1.graph r2Keys
                       base2 = c1 { graph = cleared2, block = innerBlock, seed = seed1, deferred = Set.empty, invalidated = Map.empty }
                   r2 <- if A.null r2Keys then pure (Just c1)
                         else traceSpan ("cyc-R2(" <> show (A.length r2Keys) <> ")") (runFwdDag base2 seed1 r2Keys)
                   case r2 of
                     Nothing -> loadCyclicSeq c many
                     Just c2 -> do
                       let converge rounds prev curr touched = do
                             diffPairs <- findDiffInfoPar prev.graph curr.graph touched
                             if A.null diffPairs then
                               pure (Just (curr { seed = outerSeed, block = outerBlock, deferred = Set.empty }))
                             else if rounds <= 0 then pure Nothing
                             else do
                               let pubDiffSet = A.foldl (\s (Tuple dk isPub) -> if isPub then Set.insert dk s else s) Set.empty diffPairs
                                   touchedSet = Set.fromFoldable touched
                                   isDirty k =
                                     if Set.member k readsSharedSet then true
                                     else if Set.isEmpty pubDiffSet then false
                                     else if Set.member k touchedSet then
                                       let myP = posOf k
                                       in A.any (\d -> Set.member d pubDiffSet && posOf d >= myP) (planDepsOf k)
                                     else A.any (\d -> Set.member d pubDiffSet) (planDepsOf k)
                                   dirty = A.filter isDirty order
                               if A.null dirty then
                                 pure (Just (curr { seed = outerSeed, block = outerBlock, deferred = Set.empty }))
                               else do
                                 let cleared = A.foldl (flip Map.delete) curr.graph dirty
                                     seedN = mergeSeed curr.graph outerSeed
                                     baseN = curr { graph = cleared, seed = seedN, block = innerBlock, deferred = Set.empty, invalidated = Map.empty }
                                 rn <- traceSpan ("cyc-conv(" <> show (A.length dirty) <> ",pub=" <> show (Set.size pubDiffSet) <> ",rs=" <> show (Set.size readsSharedSet) <> ")") (runFwdDag baseN seedN dirty)
                                 case rn of
                                   Nothing -> pure Nothing
                                   Just next -> converge (rounds - 1) curr next dirty
                       done <- converge 6 c1 c2 r2Keys
                       case done of
                         Just finalScc -> pure finalScc
                         Nothing -> loadCyclicSeq c many
             else do
               -- Bind non-reexporting leaf declarations before re-export barrels
               -- in every round so barrels immediately observe updated leaf surfaces.
               r1 <- runSplit base1 outerSeed manyNodes
               case r1 of
                 Nothing -> loadCyclicSeq c many
                 Just c1 -> do
                   let seed1 = mergeSeed c1.graph outerSeed
                       base2 = c { block = innerBlock, seed = seed1, shared = c1.shared, sharedDelta = c1.sharedDelta, deferred = Set.empty, invalidated = Map.empty }
                   r2 <- runSplit base2 seed1 manyNodes
                   case r2 of
                     Nothing -> loadCyclicSeq c many
                     Just c2 -> do
                       let converge rounds prev curr touched =
                             let diffKeys = Set.fromFoldable (A.filter (surfaceChanged prev.graph curr.graph) touched)
                             in if Set.isEmpty diffKeys then
                                  pure (Just (curr { seed = outerSeed, block = outerBlock, deferred = Set.empty }))
                                else if rounds <= 0 then pure Nothing
                                else do
                                  let dirty = A.filter (\k -> A.any (\d -> Set.member d diffKeys) (planDepsOf k)) many
                                  if A.null dirty then
                                    pure (Just (curr { seed = outerSeed, block = outerBlock, deferred = Set.empty }))
                                  else do
                                    let dirtyNodes = A.mapMaybe lookupNode dirty
                                        cleared = A.foldl (flip Map.delete) curr.graph dirty
                                        seedN = mergeSeed curr.graph outerSeed
                                        baseN = curr { graph = cleared, seed = seedN, block = innerBlock, deferred = Set.empty, invalidated = Map.empty }
                                    rn <- runSplit baseN seedN dirtyNodes
                                    case rn of
                                      Nothing -> pure Nothing
                                      Just next -> converge (rounds - 1) curr next dirty
                       done <- converge 5 c1 c2 many
                       case done of
                         Just finalScc -> pure finalScc
                         Nothing -> loadCyclicSeq c many
      runDeclWave c wave = do
        let pendingComps = A.mapMaybe (\comp ->
              let todo = A.filter (\k -> not (Map.member k c.graph)) comp
              in if A.null todo then Nothing else Just todo) wave
            split = A.partition (\todo -> A.length todo == 1) pendingComps
            singles = A.concat split.yes
            cleanState = Set.isEmpty c.deferred && Map.isEmpty c.invalidated && Set.isEmpty c.cycles
            isParEligible k = case lookupNode k of
              Just n -> not n.contributor && not (Map.member n.key c.scripts.targets)
                && A.all (\d -> Map.member d c.graph || Set.member d c.skipRef || (not (Map.isEmpty c.seed) && Set.member d c.block)) (planDepsOf n.key)
              Nothing -> false
            partSingles = if cleanState then A.partition isParEligible singles else { yes: [], no: singles }
            parNodes = A.mapMaybe lookupNode partSingles.yes
        afterPar <- if A.length parNodes >= 2 && A.length parNodes == A.length partSingles.yes then do
            res <- loadBatchParallel true opts c parNodes
            case res of
              Just ok -> pure ok
              Nothing -> loadKeys c partSingles.yes
          else loadKeys c partSingles.yes
        let isDeclContribPar k = opts.skipLibCheck && not (Map.isEmpty afterPar.seed) && Set.isEmpty afterPar.cycles && case lookupNode k of
              Just n -> n.declaration && n.contributor && A.null n.augTargets && not (Map.member n.key afterPar.scripts.targets)
                && A.all (\d -> Map.member d afterPar.graph || Set.member d afterPar.skipRef || Set.member d afterPar.block) (planDepsOf n.key)
              Nothing -> false
            partContribs = A.partition isDeclContribPar partSingles.no
            contribParNodes = A.mapMaybe lookupNode partContribs.yes
        afterContribs <- if A.length contribParNodes >= 2 && A.length contribParNodes == A.length partContribs.yes then do
            res <- traceSpan ("wave-glob(" <> show (A.length contribParNodes) <> ")")
              (loadGlobalsParallel Nothing lookupNode (\_ _ -> false) (\_ _ -> true) (\_ _ -> true) opts (withAmbientVals (afterPar { batchAmbient = true })) contribParNodes)
            case res of
              Just pg -> pure (withAmbientVals (pg.cache { batchAmbient = afterPar.batchAmbient }))
              Nothing -> loadKeys afterPar partContribs.yes
          else loadKeys afterPar partContribs.yes
        afterSingles <- loadKeys afterContribs partContribs.no
        foldEffect loadCyclicPar afterSingles split.no
      weightOfKey k = fromMaybe 0 (Names.lookup k discNodeIdx >>= A.index weightArr)
      isCleanCyclicDag allowDeferred base comp after =
        Map.size after.graph == Map.size base.graph + A.length comp
          && A.all (\k -> Map.member k after.graph) comp
          && not after.deltaOverflow
          && List.null after.globalDelta
          && List.null after.scriptDelta
          && (allowDeferred || Set.isEmpty after.deferred)
          && Map.isEmpty after.invalidated
          && Set.isEmpty after.cycles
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
      buildDagPlan depsFn segSccs =
        let nSccs = A.length segSccs
            sccOwner = Names.fromPairs (A.concat (A.mapWithIndex (\i comp -> map (\k -> Tuple k i) comp) segSccs))
            depsOfIdx i comp = case comp of
              [k] ->
                let raw = depsFn k
                in case raw of
                     [] -> []
                     [d] -> case Names.lookup d sccOwner of
                       Just j | j < i -> [j]
                       _ -> []
                     _ -> (Set.toUnfoldable (A.foldl (\s2 d -> case Names.lookup d sccOwner of
                       Just j | j < i -> Set.insert j s2
                       _ -> s2) Set.empty raw) :: Array Int)
              _ ->
                let addDep s k = A.foldl (\s2 d -> case Names.lookup d sccOwner of
                      Just j | j < i -> Set.insert j s2
                      _ -> s2) s (depsFn k)
                in (Set.toUnfoldable (A.foldl addDep Set.empty comp) :: Array Int)
            depIndices = A.mapWithIndex depsOfIdx segSccs
            weights = map (\comp ->
              let raw = A.foldl (\acc k -> acc + weightOfKey k) 1 comp
              in if A.length comp >= 2 then raw * 3 else raw) segSccs
            totalWeight = A.foldl (+) 0 weights
            prioAndCons =
              if nSccs < 2 then { priorities: [], hasConsumer: [] }
              else ST.run do
                arr <- STA.unsafeThaw (A.replicate nSccs 0)
                cons <- STA.unsafeThaw (A.replicate nSccs false)
                let go i
                      | i < 0 = pure unit
                      | otherwise = do
                          let w = fromMaybe 1 (A.index weights i)
                          curI <- STA.peek i arr
                          let own = w + fromMaybe 0 curI
                          _ <- STA.poke i own arr
                          ST.foreach (fromMaybe [] (A.index depIndices i)) \j -> do
                            _ <- STA.poke j true cons
                            curJ <- STA.peek j arr
                            let c0 = fromMaybe 0 curJ
                                next = min 500000000 (max c0 own + min c0 own / 2)
                            void (STA.poke j next arr)
                          go (i - 1)
                go (nSccs - 1)
                pArr <- STA.unsafeFreeze arr
                cArr <- STA.unsafeFreeze cons
                pure { priorities: pArr, hasConsumer: cArr }
        in { nSccs, sccOwner, depIndices, priorities: prioAndCons.priorities, hasConsumer: prioAndCons.hasConsumer, totalWeight }
      tryDagSegment depsFn minWeight c segSccs =
        tryDagSegmentCore false Nothing Nothing Nothing depsFn minWeight c segSccs
      tryDagSegmentWithItems evictKeep preItems mbPlan depsFn minWeight c segSccs =
        tryDagSegmentCore false evictKeep (Just preItems) mbPlan depsFn minWeight c segSccs
      tryDagSegmentCore deferOut evictKeep mbPreItems mbPlan depsFn minWeight c segSccs = do
        let plan = case mbPlan of
              Just p -> p
              Nothing -> buildDagPlan depsFn segSccs
            nSccs = plan.nSccs
            allowDeferred = not (Set.isEmpty c.block)
            depIndices = plan.depIndices
            totalWeight = plan.totalWeight
        if nSccs < 2 || totalWeight < minWeight then pure Nothing
        else do
          let priorities = plan.priorities
              hasConsumer = plan.hasConsumer
              hasCons sid = fromMaybe false (A.index hasConsumer sid)
              useDagDefs = not deferOut && not allowDeferred && not c.trackDelta
              needTransitiveGraph = opts.declaration && not (deferOut && opts.noEmit)
              nWords = (nSccs + 29) / 30
              emptyBits = A.replicate nWords 0
              bitHas bits sid =
                let w = sid / 30
                    m = shl 1 (sid - w * 30)
                in (fromMaybe 0 (A.index bits w) .&. m) /= 0
              bitSetOne bits sid =
                let w = sid / 30
                    m = shl 1 (sid - w * 30)
                    old = fromMaybe 0 (A.index bits w)
                in if (old .&. m) /= 0 then bits
                   else ST.run do
                     arr <- STA.thaw bits
                     _ <- STA.poke w (old .|. m) arr
                     STA.unsafeFreeze arr
              badResult = { ok: false, sccIdx: -1, entries: [], sharedDelta: [], deferred: Set.empty, shared: c.shared, graph: c.graph, addedByScc: [], entriesByScc: [], seenBits: [], seenCount: 0, pendingChecks: List.Nil, pendingFin: [] }
              insertPairs :: forall v. Array (Tuple String v) -> Map.Map String v -> Map.Map String v
              insertPairs pairs m = A.foldl (\acc (Tuple dk dv) -> Map.insert dk dv acc) m pairs
              useParCyclic comp =
                if A.length comp < 6 then false
                else
                  let ws = map weightOfKey comp
                      maxW = A.foldl max 0 ws
                      sumW = A.foldl (+) 0 ws
                  in sumW >= 1500 && maxW * 5 < sumW * 3
              runOne { sccIdx, comp, input: mbSegInp } depResults =
                if A.any (not <<< _.ok) depResults then pure badResult
                else do
                  let hasExtConsumer = A.any (\k -> Names.member k globalHasConsumer) comp
                      isSink = not deferOut && not c.trackDelta && not (hasCons sccIdx) && not hasExtConsumer
                      workerDeferred = if allowDeferred then A.foldl (\s dr -> Set.union s dr.deferred) c.deferred depResults else c.deferred
                      mergedDeps =
                        if useDagDefs && not needTransitiveGraph then
                          { shared: c.shared, graph: c.graph, addedByScc: [], entriesByScc: [], seenBits: [], seenCount: 0 }
                        else case depResults of
                          [] -> { shared: c.shared, graph: c.graph, addedByScc: [], entriesByScc: [], seenBits: emptyBits, seenCount: 0 }
                          [one] -> { shared: if useDagDefs then c.shared else one.shared, graph: one.graph, addedByScc: if useDagDefs then [] else one.addedByScc, entriesByScc: one.entriesByScc, seenBits: one.seenBits, seenCount: one.seenCount }
                          many ->
                            let best = A.foldl (\acc dr -> if dr.seenCount > acc.seenCount then { shared: if useDagDefs then c.shared else dr.shared, graph: dr.graph, addedByScc: if useDagDefs then [] else dr.addedByScc, entriesByScc: dr.entriesByScc, seenBits: dr.seenBits, seenCount: dr.seenCount } else acc)
                                  { shared: c.shared, graph: c.graph, addedByScc: [], entriesByScc: [], seenBits: emptyBits, seenCount: 0 } many
                            in if A.all (\dr -> dr.sccIdx < 0 || bitHas best.seenBits dr.sccIdx) many then best
                               else
                                let trackOutput = not isSink
                                    trackShared = not useDagDefs
                                    collected = ST.run do
                                      seen <- STA.thaw best.seenBits
                                      extraCount <- STRef.new 0
                                      extraAdded <- STA.new
                                      extraEntries <- STA.new
                                      pendingShared <- STA.new
                                      pendingGraph <- STA.new
                                      let isSeenMut sid = do
                                            let w = sid / 30
                                                m = shl 1 (sid - w * 30)
                                            v <- map (fromMaybe 0) (STA.peek w seen)
                                            pure ((v .&. m) /= 0)
                                          checkOther drBits drW drMask wi
                                            | wi >= nWords = pure false
                                            | otherwise = case A.index drBits wi of
                                                Just dw | dw /= 0 -> do
                                                  old <- map (fromMaybe 0) (STA.peek wi seen)
                                                  let diff = dw .&. complement old
                                                  if diff /= 0 && (if wi == drW then (diff .&. complement drMask) /= 0 else true)
                                                    then pure true
                                                    else checkOther drBits drW drMask (wi + 1)
                                                _ -> checkOther drBits drW drMask (wi + 1)
                                      ST.for 0 (A.length many) \di -> case A.index many di of
                                        Nothing -> pure unit
                                        Just dr ->
                                          when (dr.sccIdx >= 0) do
                                            already <- isSeenMut dr.sccIdx
                                            when (not already) do
                                              -- Word-level diff: detect whether dr adds only itself or multiple ancestors.
                                              let drW = dr.sccIdx / 30
                                                  drMask = shl 1 (dr.sccIdx - drW * 30)
                                              hasOther <- checkOther dr.seenBits drW drMask 0
                                              if not hasOther then do
                                                when (trackShared && not (A.null dr.sharedDelta)) do
                                                  when trackOutput (void (STA.push (Tuple dr.sccIdx dr.sharedDelta) extraAdded))
                                                  void (STA.push dr.sharedDelta pendingShared)
                                                when needTransitiveGraph do
                                                  when trackOutput (void (STA.push (Tuple dr.sccIdx dr.entries) extraEntries))
                                                  void (STA.push dr.entries pendingGraph)
                                                oldW <- map (fromMaybe 0) (STA.peek drW seen)
                                                _ <- STA.poke drW (oldW .|. drMask) seen
                                                when trackOutput (void (STRef.modify (_ + 1) extraCount))
                                              else do
                                                when trackShared do
                                                  ST.for 0 (A.length dr.addedByScc) \ai -> case A.index dr.addedByScc ai of
                                                    Just pair@(Tuple sid ps) -> do
                                                      s0 <- isSeenMut sid
                                                      when (not s0) do
                                                        when trackOutput (void (STA.push pair extraAdded))
                                                        void (STA.push ps pendingShared)
                                                    Nothing -> pure unit
                                                when needTransitiveGraph do
                                                  ST.for 0 (A.length dr.entriesByScc) \ei -> case A.index dr.entriesByScc ei of
                                                    Just pair@(Tuple sid ps) -> do
                                                      s0 <- isSeenMut sid
                                                      when (not s0) do
                                                        when trackOutput (void (STA.push pair extraEntries))
                                                        void (STA.push ps pendingGraph)
                                                    Nothing -> pure unit
                                                when trackOutput (void (STRef.modify (_ + 1) extraCount))
                                                ST.for 0 nWords \wi -> case A.index dr.seenBits wi of
                                                  Just dw | dw /= 0 -> do
                                                    old <- map (fromMaybe 0) (STA.peek wi seen)
                                                    let nw = old .|. dw
                                                    when (nw /= old) (void (STA.poke wi nw seen))
                                                  _ -> pure unit
                                      sb <- if trackOutput then STA.unsafeFreeze seen else pure []
                                      ec <- STRef.read extraCount
                                      ea <- if trackOutput && trackShared then STA.unsafeFreeze extraAdded else pure []
                                      ee <- if trackOutput && needTransitiveGraph then STA.unsafeFreeze extraEntries else pure []
                                      ps <- if trackShared then STA.unsafeFreeze pendingShared else pure []
                                      pg <- if needTransitiveGraph then STA.unsafeFreeze pendingGraph else pure []
                                      pure { seenBits: sb, extraCount: ec, extraAdded: ea, extraEntries: ee, pendingShared: ps, pendingGraph: pg }
                                    mergedShared = if not trackShared then c.shared else case collected.pendingShared of
                                      [] -> best.shared
                                      [ps] -> insertPairs ps best.shared
                                      manyPs -> A.foldl (\m ps -> insertPairs ps m) best.shared manyPs
                                    mergedGraph = case collected.pendingGraph of
                                      [] -> best.graph
                                      [ps] -> insertPairs ps best.graph
                                      manyPs -> A.foldl (\m ps -> insertPairs ps m) best.graph manyPs
                                    allAdded = if not trackOutput || not trackShared || A.null collected.extraAdded then best.addedByScc else best.addedByScc <> collected.extraAdded
                                    allEntries = if not trackOutput || not needTransitiveGraph || A.null collected.extraEntries then best.entriesByScc else best.entriesByScc <> collected.extraEntries
                                in { shared: mergedShared, graph: mergedGraph, addedByScc: allAdded, entriesByScc: allEntries, seenBits: collected.seenBits, seenCount: best.seenCount + max collected.extraCount (max (A.length collected.extraAdded) (A.length collected.extraEntries)) }
                      workerGraph = if needTransitiveGraph then mergedDeps.graph else c.graph
                      workerOverlay =
                        if needTransitiveGraph then Map.empty
                        else case depResults of
                          [] -> c.graphOverlay
                          [one] -> insertPairs one.entries c.graphOverlay
                          _ -> insertPairs (A.concatMap _.entries depResults) c.graphOverlay
                      base = c { graph = workerGraph, graphOverlay = workerOverlay, shared = mergedDeps.shared, deferred = workerDeferred, trackDelta = true
                               , isSinkNode = isSink && A.length comp == 1 && not allowDeferred
                               , skipSharedInsert = (useDagDefs || isSink) && A.length comp == 1
                               , deferBodies = not opts.noCheck
                               , deferSink = not deferOut && not opts.noCheck && not opts.declaration && A.length comp == 1 && not (hasCons sccIdx) && not hasExtConsumer
                               , pendingChecks = List.Nil
                               , sharedDelta = List.Nil, ambientDelta = List.Nil
                               , globalDelta = List.Nil, scriptDelta = List.Nil, deltaOverflow = false }
                  case comp of
                    [k] -> case lookupNode k of
                      Nothing -> pure badResult
                      Just n -> do
                        res <- if deferOut then loadNodeWithInput opts n.external [] base n mbSegInp
                               else traceSpan ("dag:" <> n.path) (loadNodeWithInput opts n.external [] base n mbSegInp)
                        if not (isCleanParallel (not allowDeferred) base k res) then do
                          tracePhase ("dag-bailout single " <> n.path
                            <> " dg=" <> show (Map.size res.graph - Map.size base.graph)
                            <> " ov=" <> show res.deltaOverflow
                            <> " sd=" <> show res.selfDeferred
                            <> " gd=" <> show (List.length res.globalDelta)
                            <> " scd=" <> show (List.length res.scriptDelta)
                            <> " ud=" <> show (List.length res.umdDelta)
                            <> " inv=" <> show (Map.size res.invalidated)
                            <> " cyc=" <> show (Set.size res.cycles)
                            <> " def=" <> show (Set.size res.deferred - Set.size base.deferred)
                            <> " amb=" <> show (Map.size res.ambient - Map.size base.ambient)
                            <> " reg=" <> show (Map.size res.registry - Map.size base.registry)
                            <> " umd=" <> show (Map.size res.umd - Map.size base.umd)
                            <> " frag=" <> show (Map.size res.fragments - Map.size base.fragments)
                            <> " scom=" <> show (Map.size res.scripts.comments - Map.size base.scripts.comments)
                            <> " inf=" <> show (Map.size res.inference - Map.size base.inference))
                          pure badResult
                        else case Map.lookup k res.graph of
                          Nothing -> pure badResult
                          Just entry -> do
                            let deltaArr = A.fromFoldable (List.reverse res.sharedDelta)
                                defOut = if allowDeferred then res.deferred else Set.empty
                                pend0 = if deferOut && c.provisionalP1 then List.Nil else res.pendingChecks
                                pendW = foldl (\acc fc -> acc + A.foldl (\s pb -> s + pb.weight) 0 fc.pending) 0 pend0
                            when (useDagDefs && not isSink && not (A.null deltaArr))
                              (publishDagDefs deltaArr)
                            let inlined = if deferOut then Nothing else case pend0 of
                                  List.Cons fc List.Nil | A.null fc.pending || (isSink && pendW < 24) ->
                                    let chunks = if A.null fc.pending then [] else map (\pb -> pb.run unit) fc.pending
                                        mbGraph = if needTransitiveGraph then Just res.graph else Nothing
                                        fin = fc.finalize mbGraph (Just res.shared) chunks
                                    in Just (entry { output = entry.output { errors = fin.errors, declarationError = fin.declarationError } })
                                  _ -> Nothing
                                entry' = fromMaybe entry inlined
                                pendOut = if isJust inlined then List.Nil else pend0
                                oneEntry = [Tuple k entry']
                            when (isJust inlined || pendW < 300) trimFileMemo
                            if isSink then
                              pure { ok: true, sccIdx, entries: oneEntry, sharedDelta: deltaArr, deferred: defOut, shared: c.shared, graph: c.graph, addedByScc: [], entriesByScc: [], seenBits: [], seenCount: 0, pendingChecks: pendOut, pendingFin: [] }
                            else if useDagDefs && not needTransitiveGraph then
                              pure { ok: true, sccIdx, entries: oneEntry, sharedDelta: deltaArr, deferred: defOut, shared: res.shared, graph: c.graph, addedByScc: [], entriesByScc: [], seenBits: [], seenCount: 0, pendingChecks: pendOut, pendingFin: [] }
                            else
                              let added' = if useDagDefs || A.null deltaArr then mergedDeps.addedByScc else A.snoc mergedDeps.addedByScc (Tuple sccIdx deltaArr)
                                  entriesBy' = if needTransitiveGraph then A.snoc mergedDeps.entriesByScc (Tuple sccIdx oneEntry) else []
                                  graphOut = if needTransitiveGraph then res.graph else c.graph
                                  seen' = bitSetOne mergedDeps.seenBits sccIdx
                              in pure { ok: true, sccIdx, entries: oneEntry, sharedDelta: deltaArr, deferred: defOut, shared: res.shared, graph: graphOut, addedByScc: added', entriesByScc: entriesBy', seenBits: seen', seenCount: mergedDeps.seenCount + 1, pendingChecks: pendOut, pendingFin: [] }
                    _ -> do
                      let cycLabel = "dag-cyc(" <> show (A.length comp) <> "):" <> fromMaybe "" (A.head comp >>= lookupNode <#> _.path)
                      res <- traceSpan cycLabel (if useParCyclic comp then loadCyclicPar base comp else loadCyclicSeq base comp)
                      if not (isCleanCyclicDag allowDeferred base comp res) then do
                        tracePhase ("dag-bailout cyc " <> cycLabel
                          <> " dg=" <> show (Map.size res.graph - Map.size base.graph) <> "/" <> show (A.length comp)
                          <> " ov=" <> show res.deltaOverflow
                          <> " gd=" <> show (List.length res.globalDelta)
                          <> " scd=" <> show (List.length res.scriptDelta)
                          <> " def=" <> show (Set.size res.deferred)
                          <> " inv=" <> show (Map.size res.invalidated)
                          <> " cyc=" <> show (Set.size res.cycles))
                        pure badResult
                      else
                        let entries = A.mapMaybe (\k -> map (Tuple k) (Map.lookup k res.graph)) comp
                            deltaArr = A.fromFoldable (List.reverse res.sharedDelta)
                            defOut = if allowDeferred then res.deferred else Set.empty
                        in if A.length entries /= A.length comp then pure badResult
                           else do
                             when (useDagDefs && not isSink && not (A.null deltaArr))
                               (publishDagDefs deltaArr)
                             if useDagDefs && not needTransitiveGraph then
                               pure { ok: true, sccIdx, entries, sharedDelta: deltaArr, deferred: defOut, shared: res.shared, graph: c.graph, addedByScc: [], entriesByScc: [], seenBits: [], seenCount: 0, pendingChecks: res.pendingChecks, pendingFin: [] }
                             else
                               let added' = if useDagDefs || A.null deltaArr then mergedDeps.addedByScc else A.snoc mergedDeps.addedByScc (Tuple sccIdx deltaArr)
                                   entriesBy' = if needTransitiveGraph then A.snoc mergedDeps.entriesByScc (Tuple sccIdx entries) else []
                                   graphOut = if needTransitiveGraph then res.graph else c.graph
                                   seen' = bitSetOne mergedDeps.seenBits sccIdx
                               in pure { ok: true, sccIdx, entries, sharedDelta: deltaArr, deferred: defOut, shared: res.shared, graph: graphOut, addedByScc: added', entriesByScc: entriesBy', seenBits: seen', seenCount: mergedDeps.seenCount + 1, pendingChecks: res.pendingChecks, pendingFin: [] }
          let forkOne dr = if deferOut then [] else case dr.pendingChecks of
                List.Nil -> []
                List.Cons fc List.Nil ->
                  let indexed = A.mapWithIndex (\bi pb -> { bi, weight: pb.weight, run: pb.run }) fc.pending
                      n = A.length indexed
                      totalW = A.foldl (\acc it -> acc + it.weight) 0 indexed
                      isSink = not (hasCons dr.sccIdx)
                      runChunk mbSnap chunk = case mbSnap of
                        Just snap -> \_ -> withMemoSnapshot snap (\_ -> map (\it -> Tuple it.bi (it.run unit)) chunk)
                        Nothing -> \_ -> withFileMemo (\_ -> map (\it -> Tuple it.bi (it.run unit)) chunk)
                  in if n == 0 then [{ weight: 4, run: \_ -> [] }]
                     else if n == 1 || (isSink && totalW < 12) then [{ weight: totalW, run: \_ -> withFileMemo (\_ -> map (\it -> Tuple it.bi (it.run unit)) indexed) }]
                     else
                       let mbSnap = if totalW >= 300 then Just (captureMemoSnapshot dr.sccIdx) else Nothing
                           sorted = A.sortBy (\a b -> compare b.weight a.weight) indexed
                           maxChunks = if totalW >= 1500 then 16 else 10
                           nChunks =
                             if n <= 12 then min n (min 6 (max 2 ((totalW + 7) / 8)))
                             else min maxChunks (min n (max 4 ((totalW + 7) / 8)))
                           chunksWithW = ST.run do
                             bs <- STA.unsafeThaw (A.replicate nChunks [])
                             ws <- STA.unsafeThaw (A.replicate nChunks 0)
                             ST.for 0 n \i -> case A.index sorted i of
                               Nothing -> pure unit
                               Just it -> do
                                 bestRef <- STRef.new 0
                                 bestWRef <- STRef.new 2000000000
                                 ST.for 0 nChunks \bi -> do
                                   w <- map (fromMaybe 0) (STA.peek bi ws)
                                   bw <- STRef.read bestWRef
                                   when (w < bw) do
                                     _ <- STRef.write w bestWRef
                                     void (STRef.write bi bestRef)
                                 best <- STRef.read bestRef
                                 _ <- STA.modify best (\arr -> A.snoc arr it) bs
                                 void (STA.modify best (\w -> w + it.weight) ws)
                             bArr <- STA.unsafeFreeze bs
                             wArr <- STA.unsafeFreeze ws
                             pure (A.zipWith Tuple wArr bArr)
                           sortedChunks = A.sortBy (\(Tuple a _) (Tuple b _) -> compare b a) chunksWithW
                       in map (\(Tuple w ch) -> { weight: w, run: runChunk mbSnap ch }) sortedChunks
                _ ->
                  let checks = A.fromFoldable (List.reverse dr.pendingChecks)
                      built = A.foldl (\acc fc ->
                        let off = acc.total
                            items = A.mapWithIndex (\bi pb -> { flatIdx: off + bi, weight: pb.weight, run: pb.run }) fc.pending
                            w = A.foldl (\s it -> s + it.weight) 0 items
                        in { total: off + A.length fc.pending, totalW: acc.totalW + w, groups: List.Cons { items, weight: w } acc.groups })
                        { total: 0, totalW: 0, groups: List.Nil } checks
                      fileGroups = A.fromFoldable (List.reverse built.groups)
                      cycTotalW = built.totalW
                  in if built.total == 0 then [{ weight: 4, run: \_ -> [] }]
                     else
                       let maxUnitW = max 40 (min 200 (cycTotalW / 60))
                           splitGroup g
                             | A.null g.items = []
                             | g.weight <= maxUnitW || A.length g.items <= 1 = [g]
                             | otherwise =
                                 let sorted = A.sortBy (\a b -> compare b.weight a.weight) g.items
                                     k = min 12 (min (A.length sorted) (max 2 ((g.weight + maxUnitW - 1) / maxUnitW)))
                                 in ST.run do
                                      bs <- STA.unsafeThaw (A.replicate k [])
                                      ws <- STA.unsafeThaw (A.replicate k 0)
                                      ST.for 0 (A.length sorted) \i -> case A.index sorted i of
                                        Nothing -> pure unit
                                        Just it -> do
                                          bestRef <- STRef.new 0
                                          bestWRef <- STRef.new 2147483647
                                          ST.for 0 k \b -> do
                                            bw <- fromMaybe 0 <$> STA.peek b ws
                                            bestW <- STRef.read bestWRef
                                            when (bw < bestW) do
                                              _ <- STRef.write b bestRef
                                              void (STRef.write bw bestWRef)
                                          best <- STRef.read bestRef
                                          _ <- STA.modify best (\arr -> A.snoc arr it) bs
                                          void (STA.modify best (_ + it.weight) ws)
                                      bArr <- STA.unsafeFreeze bs
                                      wArr <- STA.unsafeFreeze ws
                                      pure (A.mapMaybe (\(Tuple items w) -> if A.null items then Nothing else Just { items, weight: w }) (A.zipWith Tuple bArr wArr))
                           units = A.sortBy (\a b -> compare b.weight a.weight) (A.concatMap splitGroup fileGroups)
                       in map (\u -> { weight: u.weight, run: \_ -> withFileMemo (\_ -> map (\it -> Tuple it.flatIdx (it.run unit)) u.items) }) units
              emptyBindIdx = bindingIndex 0 []
              evictEntry keepSet pair@(Tuple ek ev) =
                if Set.member ek keepSet then pair
                else case ev.info, ev.syntax of
                  Checked _ _, Nothing -> Tuple ek (ev { info = Checked emptySurface emptyBindIdx })
                  _, _ -> pair
              stripTransit r =
                case evictKeep of
                  Just keepSet | not deferOut && not allowDeferred && r.ok && Set.isEmpty r.deferred ->
                    let base = r { shared = Map.empty, graph = Map.empty, addedByScc = [], entriesByScc = [], seenBits = [], seenCount = 0 }
                        keepAny = A.any (\(Tuple ek _) -> Set.member ek keepSet) r.entries
                    in base { entries = map (evictEntry keepSet) r.entries
                            , sharedDelta = if keepAny then r.sharedDelta else [] }
                  Nothing | r.ok && r.seenCount > 0 && not (hasCons r.sccIdx) ->
                    r { graph = Map.empty, addedByScc = [], entriesByScc = [] }
                  _ -> r { shared = Map.empty, graph = Map.empty, addedByScc = [], entriesByScc = [], seenBits = [], seenCount = 0 }
              mergeOne dr chunkResults =
                if A.null chunkResults then stripTransit dr
                else case dr.pendingChecks of
                  List.Nil -> stripTransit dr
                  List.Cons fc List.Nil ->
                    let n = A.length fc.pending
                        orderedChunks = ST.run do
                          arr <- STA.unsafeThaw (A.replicate n [])
                          ST.for 0 (A.length chunkResults) \ci -> case A.index chunkResults ci of
                            Nothing -> pure unit
                            Just pairs ->
                              ST.for 0 (A.length pairs) \pi -> case A.index pairs pi of
                                Just (Tuple bi errs) -> void (STA.poke bi errs arr)
                                Nothing -> pure unit
                          STA.unsafeFreeze arr
                        mbGraph = if needTransitiveGraph then Just dr.graph else Nothing
                        fin = fc.finalize mbGraph (Just dr.shared) orderedChunks
                        entries' = map (\(Tuple ek ev) ->
                          if ek == fc.key then Tuple ek (ev { output = ev.output { errors = fin.errors, declarationError = fin.declarationError } })
                          else Tuple ek ev) dr.entries
                    in stripTransit (dr { entries = entries', pendingChecks = List.Nil })
                  _ ->
                    let checks = A.fromFoldable (List.reverse dr.pendingChecks)
                        totalN = A.foldl (\acc fc -> acc + A.length fc.pending) 0 checks
                        orderedFlat = if totalN == 0 then [] else ST.run do
                          arr <- STA.unsafeThaw (A.replicate totalN [])
                          ST.for 0 (A.length chunkResults) \ci -> case A.index chunkResults ci of
                            Nothing -> pure unit
                            Just pairs ->
                              ST.for 0 (A.length pairs) \pi -> case A.index pairs pi of
                                Just (Tuple flatIdx errs) -> void (STA.poke flatIdx errs arr)
                                Nothing -> pure unit
                          STA.unsafeFreeze arr
                        mbGraph = if needTransitiveGraph then Just dr.graph else Nothing
                        mbSh = Just dr.shared
                        finState = A.foldl (\acc fc ->
                          let len = A.length fc.pending
                              chunks = if len == 0 then [] else A.slice acc.off (acc.off + len) orderedFlat
                              task = { key: fc.key, run: \_ -> fc.finalize mbGraph mbSh chunks }
                          in { off: acc.off + len, tasks: List.Cons task acc.tasks })
                          { off: 0, tasks: List.Nil } checks
                    in stripTransit (dr { pendingChecks = List.Nil, pendingFin = A.fromFoldable (List.reverse finState.tasks) })
          let dagItems = case mbPreItems of
                Just pre -> pre
                Nothing -> A.mapWithIndex (\i comp -> { sccIdx: i, comp, input: Nothing }) segSccs
              runDagBody = do
                results <- parDagFork dagItems depIndices priorities runOne forkOne mergeOne
                if not (A.all _.ok results) then pure Nothing
                else do
                  let allFinTasks = A.concatMap _.pendingFin results
                  finPairs <-
                    if A.null allFinTasks then pure []
                    else if A.length allFinTasks >= 8 then do
                      let nCh = min 10 (A.length allFinTasks)
                          stride = max 1 ((A.length allFinTasks + nCh - 1) / nCh)
                          mkCh i acc
                            | i >= A.length allFinTasks = A.fromFoldable (List.reverse acc)
                            | otherwise = mkCh (i + stride) (List.Cons (A.slice i (min (A.length allFinTasks) (i + stride)) allFinTasks) acc)
                      map A.concat (parTraverse (\ch -> pure (map (\t -> Tuple t.key (t.run unit)) ch)) (mkCh 0 List.Nil))
                    else pure (map (\t -> Tuple t.key (t.run unit)) allFinTasks)
                  let bestShared =
                        if useDagDefs then { shared: c.shared, seenBits: emptyBits, seenCount: 0 }
                        else A.foldl (\acc dr ->
                          if dr.seenCount > acc.seenCount then { shared: dr.shared, seenBits: dr.seenBits, seenCount: dr.seenCount } else acc)
                          { shared: c.shared, seenBits: emptyBits, seenCount: 0 } results
                      allSharedDeltas =
                        if useDagDefs then A.concatMap _.sharedDelta results
                        else A.concatMap (\dr ->
                          if dr.sccIdx >= 0 && bitHas bestShared.seenBits dr.sccIdx then [] else dr.sharedDelta) results
                      allEntries = A.concatMap _.entries results
                      graph0 = A.foldl (\g (Tuple dk dv) -> Map.insert dk dv g) c.graph allEntries
                      graph' = A.foldl (\g (Tuple fk fin) -> case Map.lookup fk g of
                        Just ev -> Map.insert fk (ev { output = ev.output { errors = fin.errors, declarationError = fin.declarationError } }) g
                        Nothing -> g) graph0 finPairs
                      shared' = if A.null allSharedDeltas then bestShared.shared
                                else A.foldl (\m (Tuple dk dv) -> Map.insert dk dv m) bestShared.shared allSharedDeltas
                      deferred' = if allowDeferred then A.foldl (\s dr -> Set.union s dr.deferred) c.deferred results else c.deferred
                      sd' = if c.trackDelta then A.foldl (\acc dr -> A.foldl (flip List.Cons) acc dr.sharedDelta) c.sharedDelta results else c.sharedDelta
                      pc' = A.foldl (\acc dr -> foldl (flip List.Cons) acc dr.pendingChecks) List.Nil results
                      out0 = c { graph = graph', shared = shared', deferred = deferred', sharedDelta = sd', isSinkNode = false, deferBodies = false, deferSink = false, pendingChecks = pc' }
                  out <- if deferOut || List.null pc' then pure out0
                         else do
                           let nBodies = foldl (\acc fc -> acc + A.length fc.pending) 0 pc'
                           traceSpan ("splitcheck(" <> show nBodies <> ")") (runPendingChecks out0)
                  pure (Just out)
          if useDagDefs then withDagDefs runDagBody else runDagBody
      runSccsDag depsFn minWeight c remSccs = runSccsDagWithPlan false Nothing depsFn minWeight c remSccs
      runSccsDagWithPlan evictFinal mbReadyPlan depsFn minWeight c remSccs = do
        let pending = A.mapMaybe (\comp ->
              let todo = A.filter (\k -> not (Map.member k c.graph)) comp
              in if A.null todo then Nothing else Just todo) remSccs
        if A.null pending then pure c
        else if not (Set.isEmpty c.deferred && Map.isEmpty c.invalidated && Set.isEmpty c.cycles) then
          foldEffect runDeclWave c (Graph.waves pending depsFn)
        else do
          let sccOwner = case mbReadyPlan of
                Just p | p.nSccs == A.length pending -> p.sccOwner
                _ -> Names.fromPairs (A.concat (A.mapWithIndex (\i comp -> map (\k -> Tuple k i) comp) pending))
              isSccEligible i comp =
                A.length comp <= 512 && A.all (\k -> case lookupNode k of
                  Just n -> (not n.contributor || Set.member k c.prePublishedAugs) && not (Map.member k c.scripts.targets)
                    && A.all (\d -> Map.member d c.graph || Set.member d c.skipRef || (not (Map.isEmpty c.seed) && Set.member d c.block) || case Names.lookup d sccOwner of
                         Just j -> j <= i
                         Nothing -> false) (planDepsOf k)
                  Nothing -> false) comp
              classify acc (Tuple i comp) =
                let depBlocked = A.any (\k -> A.any (\d -> case Names.lookup d sccOwner of
                      Just j | j < i -> Set.member j acc.blocked
                      _ -> false) (depsFn k)) comp
                    ok = not depBlocked && isSccEligible i comp
                in if ok then acc { ready = List.Cons (Tuple i comp) acc.ready }
                   else { ready: acc.ready, rest: List.Cons (Tuple i comp) acc.rest, blocked: Set.insert i acc.blocked }
              splitSeg = A.foldl classify { ready: List.Nil, rest: List.Nil, blocked: Set.empty }
                (A.mapWithIndex Tuple pending)
              rawReady = A.fromFoldable (List.reverse splitSeg.ready)
              rawRest = A.fromFoldable (List.reverse splitSeg.rest)
              -- When a large cyclic SCC waits at the head of restSeg, run only its
              -- transitive ancestors first so the large SCC launches immediately and
              -- independent SCCs overlap with downstream roots after it merges.
              scheduled = case A.head rawRest of
                Just (Tuple _ bigComp) | A.length bigComp > 12 && A.length rawReady >= 8 ->
                  let readyByIdx = A.foldl (\m (Tuple i comp) -> Map.insert i comp m) Map.empty rawReady
                      parentsOf comp = A.foldl (\s k -> A.foldl (\s2 d -> case Names.lookup d sccOwner of
                        Just j | Map.member j readyByIdx -> Set.insert j s2
                        _ -> s2) s (depsFn k)) Set.empty comp
                      closeAnc List.Nil seen = seen
                      closeAnc (List.Cons idx qs) seen =
                        case Map.lookup idx readyByIdx of
                          Nothing -> closeAnc qs seen
                          Just comp ->
                            let ps = A.filter (\j -> not (Set.member j seen)) (Set.toUnfoldable (parentsOf comp) :: Array Int)
                                seen' = A.foldl (flip Set.insert) seen ps
                                qs' = A.foldl (flip List.Cons) qs ps
                            in closeAnc qs' seen'
                      seedAnc = parentsOf bigComp
                      ancSet = closeAnc (List.fromFoldable seedAnc) seedAnc
                      partReady = A.partition (\(Tuple i _) -> Set.member i ancSet) rawReady
                      ancReady = map (\(Tuple _ comp) -> comp) partReady.yes
                      deferredReady = map (\(Tuple _ comp) -> comp) partReady.no
                      restComps = map (\(Tuple _ comp) -> comp) rawRest
                  in case A.uncons restComps of
                       Just { head, tail } -> { readySeg: ancReady, head: Just head, tail: deferredReady <> tail }
                       Nothing -> { readySeg: map (\(Tuple _ comp) -> comp) rawReady, head: Nothing, tail: [] }
                _ ->
                  let restComps = map (\(Tuple _ comp) -> comp) rawRest
                  in case A.uncons restComps of
                       Just { head, tail } -> { readySeg: map (\(Tuple _ comp) -> comp) rawReady, head: Just head, tail }
                       Nothing -> { readySeg: map (\(Tuple _ comp) -> comp) rawReady, head: Nothing, tail: [] }
              readySeg = scheduled.readySeg
              matchingPlan = case mbReadyPlan of
                Just p | A.null rawRest && p.nSccs == A.length readySeg -> Just p
                _ -> Nothing
              tailComps = (case scheduled.head of
                Just h -> [h]
                Nothing -> []) <> scheduled.tail
              tailSeeds = A.concat tailComps
              isPlainTail k = case lookupNode k of
                Just n -> not n.contributor && not n.declaration
                Nothing -> false
              evictKeepHere =
                if evictFinal && opts.noEmit && not c.trackDelta && A.length readySeg >= 2 && A.all (\comp -> A.length comp <= 16 && A.all isPlainTail comp) tailComps then
                  let inReady =
                        if A.null rawRest then \k -> Names.member k sccOwner
                        else let rk = Set.fromFoldable (A.concat readySeg) in \k -> Set.member k rk
                      regKeep = foldl (\s vs -> foldl (\s2 vk ->
                        let fk = case CU.lastIndexOf (Pattern "#") vk of
                              Just idx -> CU.take idx vk
                              Nothing -> vk
                        in if inReady fk then Set.insert fk s2 else s2) s (Map.keys vs)) Set.empty (Map.values c.registry)
                      closeTail List.Nil seen = seen
                      closeTail (List.Cons cur qs) seen =
                        let ds = A.filter (\d -> inReady d && not (Set.member d seen)) (planDepsOf cur)
                            seen' = A.foldl (flip Set.insert) seen ds
                            qs' = A.foldl (flip List.Cons) qs ds
                        in closeTail qs' seen'
                      keep0 = closeTail (List.fromFoldable tailSeeds) regKeep
                  in Just keep0
                else Nothing
          afterReady <- if A.null readySeg then pure c
                        else do
                          let ev = evictDagItems discNodeIdx evictKeepHere readySeg c
                              dagItems = ev.items
                              cSeg = ev.cache
                              evTag = case evictKeepHere of
                                Just ks -> ",evict=keep:" <> show (Set.size ks)
                                Nothing -> ""
                          res <- traceSpan ("dag-seg(" <> show (A.length readySeg) <> evTag <> ")") (tryDagSegmentWithItems evictKeepHere dagItems matchingPlan depsFn minWeight cSeg readySeg)
                          case res of
                            Just ok -> pure ok
                            Nothing -> foldEffect runDeclWave cSeg (Graph.waves readySeg depsFn)
          case scheduled.head of
            Nothing -> pure afterReady
            Just head -> do
              let restAll = [head] <> scheduled.tail
                  canParContribWave =
                    opts.skipLibCheck && not (Map.isEmpty afterReady.seed) && Set.isEmpty afterReady.cycles
                      && case head of
                           [hk] -> case lookupNode hk of
                             Just hn -> hn.declaration && hn.contributor && A.null hn.augTargets && not (Map.member hk afterReady.scripts.targets)
                             Nothing -> false
                           _ -> false
              parContrib <- if not canParContribWave then pure Nothing else do
                let restOwner = Names.fromPairs (A.concat (A.mapWithIndex (\i comp -> map (\k -> Tuple k i) comp) restAll))
                    isContribWave0 = case _ of
                      [k] -> case lookupNode k of
                        Just n -> n.declaration && n.contributor && A.null n.augTargets && not (Map.member k afterReady.scripts.targets)
                          && A.all (\d -> case Names.lookup d restOwner of
                               Just _ -> false
                               Nothing -> true) (depsFn k)
                          && A.all (\d -> Map.member d afterReady.graph || Set.member d afterReady.skipRef || Set.member d afterReady.block) (planDepsOf k)
                        Nothing -> false
                      _ -> false
                    cwSplit = A.partition isContribWave0 restAll
                    contribNodes = A.mapMaybe (\comp -> A.head comp >>= lookupNode) cwSplit.yes
                if A.length contribNodes >= 2 && A.length contribNodes == A.length cwSplit.yes then do
                  res <- traceSpan ("rebind-glob(" <> show (A.length contribNodes) <> ")")
                    (loadGlobalsParallel Nothing lookupNode (\_ _ -> false) (\_ _ -> true) (\_ _ -> true) opts (withAmbientVals (afterReady { batchAmbient = true })) contribNodes)
                  pure (map (\pg -> { cache: withAmbientVals (pg.cache { batchAmbient = afterReady.batchAmbient }), tail: cwSplit.no }) res)
                else pure Nothing
              case parContrib of
                Just pc -> runSccsDagWithPlan evictFinal Nothing depsFn minWeight pc.cache pc.tail
                Nothing -> do
                  let headLabel = "big-scc(" <> show (A.length head) <> "):" <> fromMaybe "" (A.head head >>= lookupNode <#> _.path)
                  afterHead <- traceSpan headLabel (runDeclWave afterReady [head])
                  runSccsDagWithPlan evictFinal Nothing depsFn minWeight afterHead scheduled.tail
      runDeclSubset c subsetKeys =
        if A.null subsetKeys then pure c else do
          let subsetSet = Set.fromFoldable subsetKeys
              subDeps k = A.filter (\d -> Set.member d subsetSet) (planDepsOf k)
              subSccs = Graph.stronglyConnected subsetKeys subDeps
          runSccsDag subDeps 200 c subSccs
  in { loadKeys, buildDagPlan, runSccsDag, runSccsDagWithPlan, runDeclSubset }

preparePhaseC :: Array Project.DirSnapshot -> Options -> Array String -> Effect PreparedPhaseC
preparePhaseC preDirs opts inputFiles = do
  let owner = if opts.configFile == "" then "./tsconfig.json" else opts.configFile
  lookup <- Lookup.create
  unless (A.null preDirs) (Lookup.seedDirs lookup preDirs)
  let externalLibs = A.filter (not <<< isBuiltinLib) opts.libs
  libDir <- if A.null externalLibs then pure "" else findLibDir owner
  libFiles <- if libDir == "" then pure []
              else map A.catMaybes (traverseEffect (resolveLibFile lookup libDir) externalLibs)
  let loadPrelude = loadPreludeWith opts owner libFiles
  let useSchedule = not opts.noCheck && (not (A.null opts.typePackages) || not (A.null externalLibs) || A.length inputFiles > 1 || (opts.skipLibCheck && opts.configFile /= ""))
  tracePhase "start"
  rawDiscovery <- if useSchedule then discoverReachable opts lookup libDir owner inputFiles
                  else pure { nodeArr: [], parsedArr: [], nodeIdx: Names.fromPairs [], order: [], lookup }
  tracePhase ("discovery (" <> show (A.length rawDiscovery.order) <> " files)")
  let mayHaveEarly = useSchedule && A.length inputFiles > 1 && A.null opts.typePackages && A.null externalLibs
        && not (opts.moduleDetection == "force" || opts.moduleDetection == "" && opts.moduleKind /= "" && opts.moduleKind /= "esnext")
        && A.any (\n -> n.isScript && not n.declaration && CU.takeRight 3 n.file == ".ts") rawDiscovery.nodeArr
      typeStmt (Alias _ _ _ _ _) = true
      typeStmt _ = false
  reordered <- if not mayHaveEarly then pure { files: inputFiles, discovery: rawDiscovery, hadEarly: false }
    else do
      let checkOne acc file =
            if isDeclaration file || CU.takeRight 3 file /= ".ts" then pure acc
            else do
              p <- Lookup.canonical rawDiscovery.lookup file
              k <- Lookup.moduleId rawDiscovery.lookup p
              let ok = case lookupByIdx rawDiscovery.nodeIdx rawDiscovery.parsedArr k of
                    Just (Source { node, rest: Cursor tokens _ _ _ _ h }) ->
                      S.issueCode tokens == 0 && h.problem.code == 0 &&
                      List.null h.imports && List.null h.cold.meta && List.null h.exports &&
                      List.null h.clauses && List.null h.namespaces && A.null (references tokens) &&
                      A.all typeStmt node
                    _ -> false
              pure (if ok then { files: A.snoc acc.files file, keys: A.snoc acc.keys k } else acc)
      found <- foldEffect checkOne { files: [], keys: [] } inputFiles
      if A.null found.files then pure { files: inputFiles, discovery: rawDiscovery, hadEarly: false }
      else
        let fileSet = Set.fromFoldable found.files
            keySet = Set.fromFoldable found.keys
            files' = found.files <> A.filter (\f -> not (Set.member f fileSet)) inputFiles
            order' = found.keys <> A.filter (\k -> not (Set.member k keySet)) rawDiscovery.order
        in pure { files: files', discovery: rawDiscovery { order = order' }, hadEarly: true }
  let files = reordered.files
      discOrder = reordered.discovery.order
      discNodeIdx = reordered.discovery.nodeIdx
      discNodeArr = reordered.discovery.nodeArr
      discParsedArr = reordered.discovery.parsedArr
      discLookup = reordered.discovery.lookup
      hadEarly = reordered.hadEarly
      discNode k = lookupByIdx discNodeIdx discNodeArr k
      discParsed k = lookupByIdx discNodeIdx discParsedArr k
      useDemand = opts.skipLibCheck && not opts.noCheck && not (A.null discNodeArr)
  rootKeys <- if useDemand then do
    let nF = A.length files
        keyOf acc file = do
          p <- Lookup.canonical discLookup file
          k <- Lookup.moduleId discLookup p
          pure (List.Cons k acc)
    if nF < 256 then do
      revKeys <- foldEffect keyOf List.Nil files
      pure (A.fromFoldable (List.reverse revKeys))
    else do
      let stride = max 256 ((nF + 15) / 16)
          mkFCh i acc
            | i >= nF = A.fromFoldable (List.reverse acc)
            | otherwise = mkFCh (i + stride) (List.Cons (A.slice i (min nF (i + stride)) files) acc)
          runFCh ch = do
            rev <- foldEffect keyOf List.Nil ch
            pure (A.fromFoldable (List.reverse rev))
      map A.concat (parTraverse runFCh (mkFCh 0 List.Nil))
  else pure []
  let buildMentionIdx identTargets guardTargets =
        let addIdent m nm =
              if CU.take 1 nm == "@" then m else Map.insert nm 1 m
            addNsRoot m nm =
              if CU.take 4 nm == "@ns#" then Map.insert (CU.drop 4 nm) 2 m
              else if CU.take 5 nm == "@nsm#" then
                let rest = CU.drop 5 nm
                    root = fromMaybe rest (A.head (split (Pattern ".") rest))
                in Map.insert root 2 m
              else m
            mIdent = A.foldl addIdent Map.empty identTargets
            mNs = A.foldl addNsRoot Map.empty identTargets
            mGuard = A.foldl (\m nm -> Map.insert nm 4 m) Map.empty guardTargets
            m0 = if Map.isEmpty mNs then mIdent else Map.unionWith (+) mIdent mNs
            mAll = if Map.isEmpty mGuard then m0 else Map.unionWith (+) m0 mGuard
            minG = case A.uncons guardTargets of
              Nothing -> 0
              Just { head, tail } -> A.foldl (\acc g -> min acc (CU.length g)) (CU.length head) tail
        in { idx: Names.fromPairs (Map.toUnfoldable mAll :: Array (Tuple String Int))
           , needles: (Set.toUnfoldable (Map.keys mAll) :: Array String)
           , minGuardLen: minG }
      findLazyMentionsRangeWith identTargets identIdx combined guardTargets startIdx endIdx key =
        if A.null identTargets && A.null guardTargets then { idents: [], guards: [] }
        else
          let combinedIdx = combined.idx
              rawNeedles = combined.needles
              minGuardLen = combined.minGuardLen
              scanStream :: S.Stream -> Boolean -> { idents :: Array String, guards :: Array String }
              scanStream s hasMeta =
                let hasGuards = not (A.null guardTargets)
                    limit = S.count s
                    stopAt = if endIdx < 0 || endIdx > limit then limit else endIdx
                    fullScan = startIdx == 0 && stopAt == limit
                    quickSkip =
                      fullScan
                        && not (S.hasEscaped s)
                        && A.length rawNeedles <= 12
                        && (A.null rawNeedles || not (S.containsAny s rawNeedles))
                in if quickSkip then
                     { idents: if hasMeta && Names.member "ImportMeta" identIdx then ["ImportMeta"] else [], guards: [] }
                   else
                     let initI = if hasMeta && Names.member "ImportMeta" identIdx then Set.singleton "ImportMeta" else Set.empty
                         scanIdx i foundI foundG
                           | i >= stopAt = { idents: Set.toUnfoldable foundI :: Array String, guards: Set.toUnfoldable foundG :: Array String }
                           | otherwise =
                               let t = S.tokenTag s i
                               in if t == 1 || t == 10 then
                                    let nm = S.lexeme s i
                                    in case Names.lookup nm combinedIdx of
                                         Nothing -> scanIdx (i + 1) foundI foundG
                                         Just flags ->
                                           let hitIdent = flags == 1 || flags == 3 || flags == 5 || flags == 7
                                               hitNsRoot = flags == 2 || flags == 3 || flags == 6 || flags == 7
                                               hitGuard = flags >= 4
                                               nextI0 =
                                                 if hitIdent then
                                                   let isContextualKw =
                                                         (nm == "global" && i + 1 < limit && S.isToken s (i + 1) "{")
                                                           || (nm == "module" && i + 1 < limit && (let t1 = S.tokenTag s (i + 1) in t1 == 3 || t1 == 1))
                                                           || (nm == "require" && i >= 3 && S.isToken s (i - 1) "=" && S.isToken s (i - 3) "import")
                                                   in if isContextualKw then foundI else Set.insert nm foundI
                                                 else foundI
                                               nextI =
                                                 if not hitNsRoot then nextI0
                                                 else if i + 2 < limit && S.isToken s (i + 1) "." && (let t2 = S.tokenTag s (i + 2) in t2 == 1 || t2 == 10) then
                                                   let qk = "@nsm#" <> nm <> "." <> S.lexeme s (i + 2)
                                                   in if Names.member qk identIdx then Set.insert qk nextI0 else nextI0
                                                 else if i > 0 && (S.isToken s (i - 1) "namespace" || S.isToken s (i - 1) "module") then
                                                   nextI0
                                                 else
                                                   let bk = "@ns#" <> nm
                                                   in if Names.member bk identIdx then Set.insert bk nextI0 else nextI0
                                               nextG = if hitGuard then Set.insert nm foundG else foundG
                                           in scanIdx (i + 1) nextI nextG
                                  else if hasGuards && t == 3 && S.end s i - S.start s i >= minGuardLen + 2 then
                                    let raw = S.lexeme s i
                                        nextG = foldl (\f g -> if contains (Pattern g) raw then Set.insert g f else f) foundG guardTargets
                                    in scanIdx (i + 1) foundI nextG
                                  else scanIdx (i + 1) foundI foundG
                     in scanIdx startIdx initI Set.empty
          in case discParsed key of
               Just (Source tree) -> scanStream (stream tree.rest) (startIdx == 0 && not (List.null (history tree.rest).cold.meta))
               Just (LazyDecl s _) -> scanStream s false
               Just (LazyAmbient amb) -> scanStream amb.stream false
               _ -> { idents: [], guards: [] }
      findLazyMentionsWith identTargets identIdx combined guardTargets key =
        findLazyMentionsRangeWith identTargets identIdx combined guardTargets 0 (-1) key
      findLazyMentions identTargets guardTargets key =
        if A.null identTargets && A.null guardTargets then { idents: [], guards: [] }
        else
          let identIdx = Names.fromKeys identTargets
              combined = buildMentionIdx identTargets guardTargets
          in findLazyMentionsWith identTargets identIdx combined guardTargets key
      mayContainAny targets key =
        if A.null targets then false
        else case discParsed key of
          Just (Source tree) ->
            let s = stream tree.rest
            in S.hasEscaped s || S.containsAny s targets
          Just (LazyDecl s _) ->
            S.hasEscaped s || S.containsAny s targets
          Just (LazyAmbient amb) ->
            S.hasEscaped amb.stream || S.containsAny amb.stream targets
          _ -> true
      narrowableEdge e =
        not e.bare && not e.forward && not e.star && not (A.null e.names)
          && (if e.targetIdx >= 0 then
                case A.index discNodeArr e.targetIdx of
                  Just dep -> dep.external || dep.declaration || dep.contributor
                  Nothing -> true
              else true)
      narrowSourceKey k edges =
        let tracked = A.foldl (\acc e ->
              if not (narrowableEdge e) then acc
              else A.foldl (\a sp ->
                if sp.source == "*" || sp.source == "default"
                then { names: A.snoc a.names sp.local, declAts: Set.insert sp.at a.declAts }
                else a) acc e.names) { names: [], declAts: Set.empty } edges
        in if A.null tracked.names then Nothing
           else
             let narrowStream :: S.Stream -> Maybe { bare :: Set.Set String, qualified :: Map.Map String Demand.MemberDemand }
                 narrowStream s =
                   if S.hasEscaped s then Nothing
                   else
                     let nTracked = A.length tracked.names
                         idx = if nTracked <= 4 then Names.fromKeys [] else Names.fromKeys tracked.names
                         limit = S.count s
                         matchTracked i =
                           if nTracked <= 4 then A.find (\cand -> S.isToken s i cand) tracked.names
                           else let nm = S.lexeme s i in if Names.member nm idx then Just nm else Nothing
                         addSub root prop qm =
                           let sub = case Map.lookup root qm of
                                 Just (Demand.SubMembers m) -> Demand.SubMembers (Map.insert prop Demand.AllMembers m)
                                 Just Demand.AllMembers -> Demand.AllMembers
                                 Nothing -> Demand.SubMembers (Map.singleton prop Demand.AllMembers)
                           in Map.insert root sub qm
                         go i bare qual
                           | i >= limit = Just { bare, qualified: qual }
                           | otherwise =
                               let t = S.tokenTag s i
                               in if t == 1 || t == 10 then
                                    case matchTracked i of
                                      Nothing -> go (i + 1) bare qual
                                      Just nm ->
                                        if Set.member i tracked.declAts || (i > 0 && S.isToken s (i - 1) ".")
                                        then go (i + 1) bare qual
                                        else if i + 2 < limit && (S.isToken s (i + 1) "." || S.isToken s (i + 1) "?.")
                                             && (let t2 = S.tokenTag s (i + 2) in t2 == 1 || t2 == 10)
                                        then go (i + 3) bare (addSub nm (S.lexeme s (i + 2)) qual)
                                        else go (i + 1) (Set.insert nm bare) qual
                                  else go (i + 1) bare qual
                     in go 0 Set.empty Map.empty
             in case discParsed k of
                  Just (Source tree) -> narrowStream (stream tree.rest)
                  Just (LazyDecl s _) -> narrowStream s
                  _ -> Nothing
      parsedOfKey k = case discParsed k of
        Just (Source tree) -> { statements: tree.node, history: Just (history tree.rest) }
        _ -> { statements: [], history: Nothing }
      materializeAmbient k = case discNode k, discParsed k of
        Just n, Just (LazyAmbient amb) ->
          let tree = parse false true amb.reservedAngles amb.allowDefer amb.stream
              s = stream tree.rest
              h = history tree.rest
              specTargets = A.foldl (\m e -> Map.insert e.spec (Tuple e.target e.targetIdx) m) Map.empty n.edges
              mkEdge dep =
                let Tuple tgt tIdx = fromMaybe (Tuple Nothing (-1)) (Map.lookup dep.path specTargets)
                    star = dep.forward && S.lexeme s dep.first == "export" && A.any (\sp -> sp.local == "*") dep.names
                    inlineType = dep.forward && S.isToken s dep.first "import"
                    typeOnly = not dep.bare && not star && (inlineType || (not (A.null dep.names) && A.all _.typeOnly dep.names))
                    specNames = map (\sp -> { at: sp.at, source: sp.source, local: sp.local }) dep.names
                in { depAt: dep.at, target: tgt, targetIdx: tIdx, spec: dep.path, bare: dep.bare, forward: dep.forward, star, typeOnly, names: specNames }
              realEdges = map mkEdge (A.fromFoldable (List.reverse h.imports))
              pre = Demand.precompute
                { external: n.external, declaration: n.declaration, isScript: n.isScript, contributor: n.contributor
                , pureRefBarrel: false, pureUmd: false, hasAugments: false, cleanSyntax: n.cleanSyntax, tokenCount: S.count s, ambientNames: n.ambientNames
                , edges: realEdges, statements: tree.node, history: Just h }
          in Just (Demand.prepareMaterializedAmbient (Source tree) pre realEdges n.augTargets)
        _, _ -> Nothing
  Tuple demand materializedAmb <-
    if not useDemand then pure (Tuple Nothing [])
    else do
      let prep = Demand.prepare discNodeArr
          keys = Demand.scanKeysFor discNodeArr mayContainAny prep
          needGuard = not (A.null keys.guardKeys)
          hasUmdOrGuard = not (A.null keys.umdKeys) || needGuard
          lazyAmbNodes = A.mapMaybe (\n -> case discParsed n.key of
            Just (LazyAmbient amb) -> Just { node: n, amb }
            _ -> Nothing) discNodeArr
          runPreScans =
            if not hasUmdOrGuard then pure Nothing
            else do
              let cands = A.filter (\n -> (needGuard && Demand.needsAmbientScan n) || Demand.needsSeedMentionScan prep n) discNodeArr
                  nCands = A.length cands
              if nCands < 16 then pure Nothing
              else do
                let umdIdx = Names.fromKeys keys.umdKeys
                    combinedWithGuards = buildMentionIdx keys.umdKeys keys.guardKeys
                    combinedNoGuards = buildMentionIdx keys.umdKeys []
                    findPreMentions useG =
                      if useG then findLazyMentionsWith keys.umdKeys umdIdx combinedWithGuards keys.guardKeys
                      else findLazyMentionsWith keys.umdKeys umdIdx combinedNoGuards []
                    findPreMentionsRange useG =
                      if useG then findLazyMentionsRangeWith keys.umdKeys umdIdx combinedWithGuards keys.guardKeys
                      else findLazyMentionsRangeWith keys.umdKeys umdIdx combinedNoGuards []
                    tokenCountOf n = case discParsed n.key of
                      Just (Source tree) -> S.count (stream tree.rest)
                      Just (LazyDecl s _) -> S.count s
                      Just (LazyAmbient amb) -> S.count amb.stream
                      _ -> 0
                    tagged = map (\n -> Tuple (tokenCountOf n) n) cands
                    heavy = A.sortBy (\(Tuple a _) (Tuple b _) -> compare b a) (A.filter (\(Tuple c _) -> c >= 1000) tagged)
                    light = map (\(Tuple _ n) -> n) (A.filter (\(Tuple c _) -> c < 1000) tagged)
                    nLight = A.length light
                    mkLightChunks i acc
                      | i >= nLight = A.fromFoldable (List.reverse acc)
                      | otherwise = mkLightChunks (i + 64) (List.Cons { batch: A.slice i (min nLight (i + 64)) light, range: Nothing } acc)
                    mkHeavyTasks (Tuple cnt n) =
                      let isSeed = Demand.needsSeedMentionScan prep n
                      in if isSeed && cnt >= 16000 then
                           let stride = max 8000 ((cnt + 7) / 8)
                               mkSlices fromTok acc
                                 | fromTok >= cnt = A.fromFoldable (List.reverse acc)
                                 | otherwise =
                                     let stop = min cnt (fromTok + stride)
                                     in mkSlices stop (List.Cons { batch: [n], range: Just { fromTok, stop, first: fromTok == 0 } } acc)
                           in mkSlices 0 List.Nil
                         else [{ batch: [n], range: Nothing }]
                    chunks = A.concatMap mkHeavyTasks heavy <> mkLightChunks 0 List.Nil
                    scanChunk task = case task.range of
                      Just { fromTok, stop, first } -> case A.head task.batch of
                        Nothing -> pure []
                        Just n ->
                          let hasG = needGuard && mayContainAny keys.guardKeys n.key
                              hg = first && hasG && Demand.needsAmbientScan n
                              m = findPreMentionsRange hasG fromTok stop n.key
                              ent = if hg then Demand.withScanMentions m (Demand.scanNode prep true false n)
                                    else Demand.scanMentions m
                          in pure [Tuple n.key ent]
                      Nothing -> pure (A.mapMaybe (\n ->
                        let isSeed = Demand.needsSeedMentionScan prep n
                            needAmb = Demand.needsAmbientScan n
                            hg = needGuard && needAmb && mayContainAny keys.guardKeys n.key
                        in if hg then
                             let baseEnt = Demand.scanNode prep true false n
                             in if isSeed then
                                  Just (Tuple n.key (Demand.withScanMentions (findPreMentions true n.key) baseEnt))
                                else Just (Tuple n.key baseEnt)
                           else if isSeed then
                             let seedGuards = needGuard && not needAmb && mayContainAny keys.guardKeys n.key
                             in Just (Tuple n.key (Demand.scanMentions (findPreMentions seedGuards n.key)))
                           else Nothing) task.batch)
                scannedChunks <- parTraverse scanChunk chunks
                pure (Just (A.foldl (\m batch -> A.foldl (\m2 (Tuple k v) -> Map.insertWith Demand.mergeScanEntry k v m2) m batch) Map.empty scannedChunks))
      let hasTrackedNarrow edges = A.any (\e ->
            narrowableEdge e
              && A.any (\sp -> sp.source == "*" || sp.source == "default") e.names) edges
          narrowCands = A.filter (\n -> not n.external && n.cleanSyntax && hasTrackedNarrow n.edges) discNodeArr
          preNarrowRan = A.length narrowCands >= 16
          runPreNarrow =
            if not preNarrowRan then pure (Names.fromPairs [])
            else do
              let nNC = A.length narrowCands
                  stride = max 16 ((nNC + 31) / 32)
                  mkNChunks i acc
                    | i >= nNC = A.fromFoldable (List.reverse acc)
                    | otherwise = mkNChunks (i + stride) (List.Cons (A.slice i (min nNC (i + stride)) narrowCands) acc)
                  scanNChunk ch = pure (map (\n -> Tuple n.key (narrowSourceKey n.key n.edges)) ch)
              parts <- parTraverse scanNChunk (mkNChunks 0 List.Nil)
              pure (Names.fromPairs (A.concat parts))
          scanDynGuards guardNames activeKeys =
            if A.null guardNames || A.null activeKeys then pure []
            else
              let emptyIdentIdx = Names.fromKeys []
                  combined = buildMentionIdx [] guardNames
                  scanKey k =
                    if mayContainAny guardNames k then
                      let found = findLazyMentionsWith [] emptyIdentIdx combined guardNames k
                      in if A.null found.guards then Nothing else Just (Tuple k found.guards)
                    else Nothing
                  nKeys = A.length activeKeys
              in if nKeys < 32 then pure (A.mapMaybe scanKey activeKeys)
                 else do
                   let stride = max 16 ((nKeys + 7) / 8)
                       mkChunks i acc
                         | i >= nKeys = A.fromFoldable (List.reverse acc)
                         | otherwise = mkChunks (i + stride) (List.Cons (A.slice i (min nKeys (i + stride)) activeKeys) acc)
                   parts <- parTraverse (\chunk -> pure (A.mapMaybe scanKey chunk)) (mkChunks 0 List.Nil)
                   pure (A.concat parts)
          runScansAndTrace = do
            ps <- runPreScans
            pn <- runPreNarrow
            tracePhase ("preScans (lazyAmb=" <> show (A.length lazyAmbNodes) <> ",narrow=" <> show (A.length narrowCands) <> ")")
            let narrowSourceKeyCached k edges = case Names.lookup k pn of
                  Just res -> res
                  Nothing -> if preNarrowRan then Nothing else narrowSourceKey k edges
            pure { preScans: ps, narrowSourceKeyCached }
      core <-
        if A.null lazyAmbNodes then do
          sc <- runScansAndTrace
          Demand.analyzePreparedCoreEff findLazyMentions mayContainAny parsedOfKey sc.narrowSourceKeyCached
            { isLazy: const false, submit: const (pure unit), submitBatch: const (pure unit), await: const (pure Nothing), scanGuards: scanDynGuards }
            sc.preScans discNodeArr discNodeIdx rootKeys prep
        else do
          let lazyMap = A.foldl (\m x -> Map.insert x.node.key x.amb m) Map.empty lazyAmbNodes
          sc <- runScansAndTrace
          withPrefetch materializeAmbient \ambPool -> do
            Demand.analyzePreparedCoreEff findLazyMentions mayContainAny parsedOfKey sc.narrowSourceKeyCached
              { isLazy: \k -> Map.member k lazyMap
              , submit: prefetchSubmit ambPool
              , submitBatch: \ks ->
                  let go i
                        | i >= A.length ks = pure unit
                        | otherwise = case A.index ks i of
                            Nothing -> pure unit
                            Just k -> do
                              prefetchSubmit ambPool k
                              go (i + 1)
                  in go 0
              , await: prefetchAwait ambPool
              , scanGuards: scanDynGuards
              }
              sc.preScans discNodeArr discNodeIdx rootKeys prep
      let nPlans = Demand.corePlanCount core
          matAmb = Demand.coreMaterialized core
      tracePhase ("demand core (" <> show nPlans <> " plans, matAmb=" <> show (A.length matAmb) <> ")")
      planBatches <-
        if nPlans >= 64 then do
          let stride = max 16 ((nPlans + 15) / 16)
              mkRanges lo acc
                | lo >= nPlans = A.fromFoldable (List.reverse acc)
                | otherwise = mkRanges (lo + stride) (List.Cons (Tuple lo (min nPlans (lo + stride))) acc)
          parTraverse (\(Tuple lo hi) -> pure (Demand.buildPlanRange core lo hi)) (mkRanges 0 List.Nil)
        else pure [Demand.buildPlanRange core 0 nPlans]
      tracePhase "demand finishPlans"
      pure (Tuple (Just (Demand.finishPlans core planBatches)) matAmb)
  let Tuple finalNodeArr finalParsedArr0 =
        if A.null materializedAmb then Tuple discNodeArr discParsedArr
        else ST.run do
          nArr <- STA.thaw discNodeArr
          pArr <- STA.thaw discParsedArr
          ST.for 0 (A.length materializedAmb) \i -> case A.index materializedAmb i of
            Just (Tuple k (Tuple parsedVal (Tuple matPre realEdges))) -> case Names.lookup k discNodeIdx of
              Just slotIdx -> do
                _ <- STA.poke slotIdx parsedVal pArr
                mNode <- STA.peek slotIdx nArr
                case mNode of
                  Just n -> void (STA.poke slotIdx (n { pre = matPre, edges = realEdges }) nArr)
                  Nothing -> pure unit
              Nothing -> pure unit
            Nothing -> pure unit
          fn <- STA.unsafeFreeze nArr
          fp <- STA.unsafeFreeze pArr
          pure (Tuple fn fp)
      lookupNode k = lookupByIdx discNodeIdx finalNodeArr k
      allExtDeclKeys = A.foldl (\acc n ->
        if n.external && n.declaration then Set.insert n.key acc else acc) Set.empty finalNodeArr
      baseSkipRef = case demand of
        Just dm -> Set.union dm.skippedAmbient (Set.difference allExtDeclKeys dm.active)
        Nothing -> Set.empty
      finalParsedArr =
        if Set.isEmpty baseSkipRef then finalParsedArr0
        else ST.run do
          pArr <- STA.thaw finalParsedArr0
          ST.for 0 (A.length finalNodeArr) \i -> case A.index finalNodeArr i of
            Just n | Set.member n.key baseSkipRef -> void (STA.poke i Evicted pArr)
            _ -> pure unit
          STA.unsafeFreeze pArr
      lookupParsed k = lookupByIdx discNodeIdx finalParsedArr k
      stmtSizeArr = map (\inp -> case inp of
        Source p -> A.length p.node
        _ -> 0) finalParsedArr
      demandPlans = case demand of
        Just dm -> dm.plans
        Nothing -> Map.empty
      weightArr = A.zipWith (\n inp ->
        let raw = case inp of
              Source tree -> S.count (stream tree.rest)
              LazyDecl s _ -> S.count s
              LazyAmbient amb -> S.count amb.stream
              _ -> 0
        in if raw == 0 then 0
           else if not n.external then raw * 6 + 500
           else case Map.lookup n.key demandPlans of
             Just pl | pl.filterBody ->
               min raw (max 20 (Set.size pl.neededLocals * 120 + Set.size pl.neededNamespaces * 200 + Set.size pl.wantedExports * 30))
             _ -> raw) finalNodeArr finalParsedArr
      depsOf k = case lookupNode k of
        Just n -> n.deps
        Nothing -> []
      planDepsArr = case demand of
        Nothing -> []
        Just dm ->
          let computeDeps n = case Map.lookup n.key dm.plans, Map.lookup n.key dm.ambientPlans of
                Just pl, Nothing ->
                  let edgeTargets = Set.fromFoldable (A.mapMaybe _.target n.edges)
                      refDeps = A.filter (\d -> not (Set.member d edgeTargets) && d /= n.key) n.deps
                      keptEdges = A.mapMaybe (\e -> case e.target of
                        Just tk | Set.member e.depAt pl.neededDeps && Set.member tk dm.active && tk /= n.key -> Just tk
                        _ -> Nothing) n.edges
                  in if A.null refDeps then keptEdges else refDeps <> keptEdges
                _, _ -> A.filter (\d -> Set.member d dm.active) n.deps
          in map (\n -> if Set.member n.key dm.active then computeDeps n else []) finalNodeArr
      planDepsOf k = case demand of
        Just dm -> case Names.lookup k discNodeIdx >>= A.index planDepsArr of
          Just ds -> ds
          Nothing -> case lookupNode k of
            Just n -> A.filter (\d -> Set.member d dm.active) n.deps
            Nothing -> []
        Nothing -> depsOf k
      -- Zero-dep root `.d.ts` global contributors under `skipLibCheck` contribute
      -- only global types/values (no diagnostics or emit). Folding them into
      -- Phase A lets `indep-phase-b` and Phase A3 converge with them once.
      isRootGlobalDts n =
        opts.skipLibCheck && not n.external && n.declaration && n.contributor
          && A.null n.deps && n.cleanSyntax && not n.pureUmd
          && (n.isScript || A.null n.ambientNames)
          && (not n.isScript || n.hasGlobalBlock || A.any (contains (Pattern "*")) n.ambientNames || case lookupParsed n.key of
                Just (Source tree) ->
                  let h = history tree.rest
                      spaces = Ambient.blocks h.namespaces
                  in not (List.null spaces.local) || not (A.all (\st -> case st of
                       Block [] -> true
                       _ -> false) tree.node)
                _ -> true)
      extDecls = A.filter (\k -> case lookupNode k of
        Just n -> n.external && n.declaration && case demand of
          Just dm -> Set.member k dm.active
          Nothing -> true
        Nothing -> false) discOrder
      rootGlobalDts =
        if not opts.skipLibCheck then []
        else A.filter (\k -> case lookupNode k of
          Just n -> isRootGlobalDts n && case demand of
            Just dm -> Set.member k dm.active
            Nothing -> true
          Nothing -> false) discOrder
      extContributors = A.filter (\k -> case lookupNode k of
        Just n -> n.contributor
        Nothing -> false) extDecls <> rootGlobalDts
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
          Just dm -> Set.member k dm.neededAmbient || not (Set.member k dm.skippedAmbient)
          Nothing -> true
        Nothing -> false) extContributors
      ambSet = Set.fromFoldable extAmbient
      hasLoadedDom = A.any (\f ->
        let lf = toLower f
        in CU.contains (Pattern "lib.dom.") lf || CU.contains (Pattern "lib.webworker.") lf
           || CU.contains (Pattern "/lib.d.ts") lf || CU.contains (Pattern ".full.d.ts") lf) libFiles
      hasLoadedIterable = A.any (\f ->
        CU.contains (Pattern "lib.es2015.iterable.") (toLower f)) libFiles
      baseShared0 = if hasLoadedDom then Map.insert "@lib#dom" StaticParameter (initialShared opts) else initialShared opts
      baseShared = if hasLoadedIterable then Map.insert "@lib#es2015.iterable" StaticParameter baseShared0 else baseShared0
      base0 = case demand of
        Just dm -> (start opts discLookup (-1)) { libDir = libDir, shared = baseShared, nodeIdx = discNodeIdx, parsedArr = finalParsedArr, nodeArr = finalNodeArr, skipRef = Set.union baseSkipRef ambSet, plans = dm.plans, ambientPlans = dm.ambientPlans }
        Nothing -> (start opts discLookup (-1)) { libDir = libDir, shared = baseShared, nodeIdx = discNodeIdx, parsedArr = finalParsedArr, nodeArr = finalNodeArr, skipRef = ambSet }
      globalHasConsumer = Names.fromKeys (A.concatMap _.deps finalNodeArr)
  let dagEnv =
        { opts
        , discNodeIdx
        , finalNodeArr
        , planDepsArr
        , demandActive: map _.active demand
        , weightArr
        , stmtSizeArr
        , globalHasConsumer
        }
      dagRunner = mkDagRunner dagEnv
      loadKeys = dagRunner.loadKeys
      buildDagPlan = dagRunner.buildDagPlan
      runSccsDag = dagRunner.runSccsDag
      runDeclSubset = dagRunner.runDeclSubset
      slotChanged beforeReg afterReg nm =
        if Ambient.sameSlot Cycles.same nm beforeReg afterReg then false
        else case Ambient.lookup nm [] beforeReg, Ambient.lookup nm [] afterReg of
          Just s1, Just s2 -> not (Cycles.same s1 s2)
          Nothing, Nothing -> false
          _, _ -> true
      blockForEdge k depAt = case Map.lookup k base0.ambientPlans, lookupParsed k of
        Just bMap, Just (Source tree) ->
          let matches (Namespace m) = CU.take 8 m.name == "@module#" && depAt > m.at && depAt < m.last && Map.member m.at bMap
          in case find matches (history tree.rest).namespaces of
               Just (Namespace m) -> Map.lookup m.at bMap
               Nothing -> Nothing
        _, _ -> Nothing
      edgeKeptInAmbient k e = case blockForEdge k e.depAt of
        Nothing -> true
        Just bp -> not bp.skipBlock && Set.member e.depAt bp.neededDeps
      globalSet = Set.fromFoldable extGlobals
      nonContribExtDeclSet = Set.fromFoldable (A.filter (\k -> case lookupNode k of
        Just n -> not n.contributor
        Nothing -> false) extDecls)
      collectReachable seeds = go (List.fromFoldable seeds) Set.empty
        where
        go List.Nil seen = seen
        go (List.Cons k rest) seen =
          let next = A.filter (\d -> Set.member d nonContribExtDeclSet && not (Set.member d seen)) (planDepsOf k)
              seen' = A.foldl (flip Set.insert) seen next
              q' = A.foldl (flip List.Cons) rest next
          in go q' seen'
      a1RawPreSet = if opts.skipLibCheck && A.length extGlobals >= 2 then collectReachable extGlobals else Set.empty
      addedAmbSlots = if A.null extAmbient then Set.empty
                      else Set.fromFoldable (A.concatMap (\k -> case lookupNode k of
                        Just n -> n.ambientNames
                        Nothing -> []) extAmbient)
      allPhaseAAmbSlots =
        let slotSrc = extAmbient <> extGlobals
        in if A.null slotSrc then Set.empty
           else Set.fromFoldable (A.concatMap (\k -> case lookupNode k of
             Just n -> n.ambientNames
             Nothing -> []) slotSrc)
      ambSlotOwners = A.foldl (\acc k -> case lookupNode k of
        Just n -> A.foldl (\m nm -> Map.insertWith (<>) nm [k] m) acc n.ambientNames
        Nothing -> acc) Map.empty extAmbient
      ambientDepsOf k = case lookupNode k of
        Nothing -> []
        Just n ->
          let refDeps = A.filter (\d -> Set.member d ambSet && d /= k) n.deps
              impDeps = A.concatMap (\e ->
                if edgeKeptInAmbient k e then
                  case Map.lookup e.spec ambSlotOwners of
                    Just owners -> A.filter (_ /= k) owners
                    Nothing -> []
                else []) n.edges
              dupDeps = A.concatMap (\nm -> A.filter (_ /= k) (fromMaybe [] (Map.lookup nm ambSlotOwners))) n.ambientNames
          in refDeps <> impDeps <> dupDeps
      ambSplit =
        if Set.isEmpty a1RawPreSet || Set.isEmpty allPhaseAAmbSlots then
          { skipPre: Set.empty, mainAmb: extAmbient, postAmb: [] }
        else
          let rawPreKeys = A.filter (\k -> Set.member k a1RawPreSet) discOrder
              directAmb = Set.fromFoldable (A.filter (\k -> case lookupNode k of
                Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec allPhaseAAmbSlots) n.edges
                Nothing -> false) rawPreKeys)
              revPre = A.foldl (\m k ->
                A.foldl (\m2 d ->
                  if Set.member d a1RawPreSet then
                    Map.alter (Just <<< case _ of
                      Nothing -> List.Cons k List.Nil
                      Just xs -> List.Cons k xs) d m2
                  else m2) m (planDepsOf k)) Map.empty rawPreKeys
              closeAmb List.Nil seen = seen
              closeAmb (List.Cons k rest) seen = case Map.lookup k revPre of
                Nothing -> closeAmb rest seen
                Just ps ->
                  let step st p =
                        if Set.member p st.seen then st
                        else { seen: Set.insert p st.seen, q: List.Cons p st.q }
                      next = foldl step { seen, q: rest } ps
                  in closeAmb next.q next.seen
              allAmbDep = if Set.isEmpty directAmb then Set.empty else closeAmb (List.fromFoldable directAmb) directAmb
              -- Any pure ambient file depending on `allAmbDep` can defer until
              -- right after A3 `afterNonG` as long as no file in `allAmbDep`
              -- imports the deferred ambient slots (no mutual cycle).
              directPostAmb =
                if Set.isEmpty allAmbDep then Set.empty
                else Set.fromFoldable (A.filter (\k ->
                  not (Set.isEmpty (Set.intersection (collectReachable [k]) allAmbDep))) extAmbient)
              revAmb =
                if Set.isEmpty directPostAmb then Map.empty
                else A.foldl (\m k ->
                  A.foldl (\m2 d ->
                    Map.alter (Just <<< case _ of
                      Nothing -> List.Cons k List.Nil
                      Just xs -> List.Cons k xs) d m2) m (ambientDepsOf k)) Map.empty extAmbient
              closePost List.Nil seen = seen
              closePost (List.Cons k rest) seen = case Map.lookup k revAmb of
                Nothing -> closePost rest seen
                Just ps ->
                  let step st p =
                        if Set.member p st.seen then st
                        else { seen: Set.insert p st.seen, q: List.Cons p st.q }
                      next = foldl step { seen, q: rest } ps
                  in closePost next.q next.seen
              postAmbSet = if Set.isEmpty directPostAmb then Set.empty
                           else closePost (List.fromFoldable directPostAmb) directPostAmb
              postAmbSlots = if Set.isEmpty postAmbSet then Set.empty
                             else Set.fromFoldable (A.concatMap (\k -> case lookupNode k of
                               Just n | Set.member k postAmbSet -> n.ambientNames
                               _ -> []) extAmbient)
              depNeedsPostSlot = not (Set.isEmpty postAmbSlots) && A.any (\k ->
                Set.member k allAmbDep && case lookupNode k of
                  Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec postAmbSlots) n.edges
                  Nothing -> false) rawPreKeys
          in if Set.isEmpty postAmbSet then
               { skipPre: allAmbDep, mainAmb: extAmbient, postAmb: [] }
             else if not depNeedsPostSlot && Set.size postAmbSet < A.length extAmbient then
               { skipPre: allAmbDep
               , mainAmb: A.filter (\k -> not (Set.member k postAmbSet)) extAmbient
               , postAmb: A.filter (\k -> Set.member k postAmbSet) extAmbient }
             else
               let neededByA2 = collectReachable extAmbient
               in { skipPre: Set.difference allAmbDep neededByA2, mainAmb: extAmbient, postAmb: [] }
      ambSkipPreSet = ambSplit.skipPre
      extAmbientMain = ambSplit.mainAmb
      extAmbientPost = ambSplit.postAmb
      ambPostSet = Set.fromFoldable extAmbientPost
      postAmbSlotSet = if A.null extAmbientPost then Set.empty
                       else Set.fromFoldable (A.concatMap (\k -> case lookupNode k of
                         Just n -> n.ambientNames
                         Nothing -> []) extAmbientPost)
      addedMainAmbSlots = if A.null extAmbientPost then addedAmbSlots
                          else Set.fromFoldable (A.concatMap (\k -> case lookupNode k of
                            Just n -> n.ambientNames
                            Nothing -> []) extAmbientMain)
      a1PreSet = Set.difference a1RawPreSet ambSkipPreSet
      a1PreKeys = if Set.isEmpty a1PreSet then [] else A.filter (\k -> Set.member k a1PreSet) discOrder
  pgBox <- newSharedMap
  let computePotentialGlobals =
        if not opts.skipLibCheck || A.null extContributors then
          pure StubPhase.emptyPotentialGlobals
        else do
          let contribInputs = A.mapMaybe (\k -> case lookupNode k, lookupParsed k of
                Just n, Just (Source tree) | not n.pureAmbient ->
                  Just { isScript: n.isScript, umdNames: n.umdNames, statements: tree.node, namespaces: (history tree.rest).namespaces }
                Just n, Just (LazyDecl _ _) | not n.pureAmbient ->
                  Just { isScript: false, umdNames: n.umdNames, statements: [], namespaces: List.Nil }
                _, _ -> Nothing) extContributors
              nC = A.length contribInputs
          pgRaw <-
            if nC < 8 then pure (StubPhase.collectPotentialGlobals contribInputs)
            else do
              let mkCh i acc
                    | i >= nC = A.fromFoldable (List.reverse acc)
                    | otherwise = mkCh (i + 4) (List.Cons (A.slice i (min nC (i + 4)) contribInputs) acc)
              parts <- parTraverse (\ch -> pure (StubPhase.collectPotentialGlobals ch)) (mkCh 0 List.Nil)
              let mergePg a b = a
                    { values = Set.union a.values b.values
                    , types = Set.union a.types b.types
                    , namespaces = Set.union a.namespaces b.namespaces
                    , umd = a.umd <> b.umd }
              pure (A.foldl mergePg StubPhase.emptyPotentialGlobals parts)
          pure (StubPhase.indexPotentialGlobals pgRaw)
      getPotentialGlobals = memoShared pgBox "pg" computePotentialGlobals
      allAugTargets = A.foldl (\s k -> case lookupNode k of
        Just n -> A.foldl (flip Set.insert) s n.augTargets
        Nothing -> s) Set.empty extContributors
      hasUnknownAug = A.any (\k -> case lookupNode k of
        Just n -> not n.isScript &&
          (A.any (contains (Pattern "*")) n.ambientNames
            || A.length n.augTargets < A.length (A.filter (\nm -> not (Set.member nm allPhaseAAmbSlots)) n.ambientNames))
        Nothing -> true) extContributors
      contribSet = Set.fromFoldable extContributors
      nonContribKeys = A.filter (\k -> Set.member k nonContribExtDeclSet) extDecls
      computePhaseAIndep potentialGlobals =
        if not opts.skipLibCheck || A.null extContributors || hasUnknownAug then
          pure { indepSet: Set.empty, overlapKeys: [] }
        else do
          let indepNeedles = A.cons "ImportMeta" potentialGlobals.umd
              indepNeedleIdx = Names.fromKeys indepNeedles
              isDirectIndep k = case lookupNode k, lookupParsed k of
                Just n, Just (Source tree) ->
                  n.cleanSyntax
                    && not (Set.member k allAugTargets)
                    && not (A.any (\d -> Set.member d contribSet) (planDepsOf k))
                    && StubPhase.isPhaseAIndependent potentialGlobals indepNeedles (Map.lookup k base0.plans) n.edges (stream tree.rest) tree.node (history tree.rest)
                Just n, Just (LazyDecl s idx) ->
                  n.cleanSyntax
                    && not (Set.member k allAugTargets)
                    && not (A.any (\d -> Set.member d contribSet) (planDepsOf k))
                    && StubPhase.isLazyPhaseAIndependent potentialGlobals indepNeedleIdx (Map.lookup k base0.plans) n.edges s idx
                _, _ -> false
              nNon = A.length nonContribKeys
          directBlockedList <-
            if nNon >= 32 then do
              let tokCount k = case lookupParsed k of
                    Just (Source tree) -> S.count (stream tree.rest)
                    Just (LazyDecl s _) -> S.count s
                    Just (LazyAmbient amb) -> S.count amb.stream
                    _ -> 0
                  tagged = map (\k -> Tuple (tokCount k) k) nonContribKeys
                  heavy = map (\(Tuple _ k) -> [k]) (A.sortBy (\(Tuple a _) (Tuple b _) -> compare b a) (A.filter (\(Tuple c _) -> c >= 2000) tagged))
                  light = map (\(Tuple _ k) -> k) (A.filter (\(Tuple c _) -> c < 2000) tagged)
                  nLight = A.length light
                  mkChunks i acc
                    | i >= nLight = A.fromFoldable (List.reverse acc)
                    | otherwise = mkChunks (i + 16) (List.Cons (A.slice i (min nLight (i + 16)) light) acc)
              batches <- parTraverse (\chunk -> pure (A.filter (not <<< isDirectIndep) chunk)) (heavy <> mkChunks 0 List.Nil)
              pure (A.concat batches)
            else pure (A.filter (not <<< isDirectIndep) nonContribKeys)
          let directBlocked = Set.fromFoldable directBlockedList
              revNonContrib = A.foldl (\m k ->
                A.foldl (\m2 d ->
                  if Set.member d nonContribExtDeclSet then
                    Map.alter (Just <<< case _ of
                      Nothing -> List.Cons k List.Nil
                      Just xs -> List.Cons k xs) d m2
                  else m2) m (planDepsOf k))
                Map.empty nonContribKeys
              closeBlocked List.Nil seen = seen
              closeBlocked (List.Cons k rest) seen = case Map.lookup k revNonContrib of
                Nothing -> closeBlocked rest seen
                Just ps ->
                  let step st p =
                        if Set.member p st.seen then st
                        else { seen: Set.insert p st.seen, q: List.Cons p st.q }
                      next = foldl step { seen, q: rest } ps
                  in closeBlocked next.q next.seen
              blockedAll = if Set.isEmpty directBlocked then Set.empty else closeBlocked (List.fromFoldable directBlocked) directBlocked
              indepSet = A.foldl (\s k -> if Set.member k blockedAll then s else Set.insert k s) Set.empty nonContribKeys
              overlapSeed = Set.union blockedAll a1RawPreSet
              blockedOverlap = if Set.isEmpty overlapSeed then Set.empty else closeBlocked (List.fromFoldable overlapSeed) overlapSeed
              overlapKeys = A.filter (\k -> not (Set.member k blockedOverlap)) nonContribKeys
          tracePhase ("phaseAIndep (" <> show (A.length overlapKeys) <> " overlap)")
          pure { indepSet, overlapKeys }
      tokensFor k =
        let keepStmtDecl allowed st = case Demand.stmtDeclName st of
              Just nm -> Set.member nm allowed
              Nothing -> false
            pruneNamedNs fullNss nsMems ns@(Namespace n)
              | Set.member n.name fullNss = Just ns
              | Just kept <- Map.lookup n.name nsMems =
                  let body' = A.filter (keepStmtDecl kept) n.body
                      kids' = List.filter (\(Namespace ch) -> Set.member ch.name kept) n.children
                  in if A.null body' && List.null kids' then Nothing else Just (Namespace (n { body = body', children = kids' }))
              | otherwise = Nothing
            mbPl = Map.lookup k base0.plans
            mbAmb = Map.lookup k base0.ambientPlans
            unprunedClean = case lookupNode k of
              Just n -> n.declaration && n.cleanSyntax
              Nothing -> false
        in case mbPl, mbAmb, lookupParsed k of
             Nothing, Nothing, _ | not unprunedClean -> Nothing
             _, _, Just (Source tree) ->
               let s = stream tree.rest
               in if S.hasEscaped s then Nothing
                  else
                    let h = history tree.rest
                        sp = Ambient.blocks h.namespaces
                        keptBody = case mbPl of
                          Just pl | pl.filterBody ->
                            A.filter (\st -> case Demand.stmtDeclName st of
                              Just nm -> Set.member nm pl.neededLocals
                              Nothing -> case st of
                                Expression (Unary _ "default" (Identifier _ _)) -> Set.member "default" pl.wantedExports
                                _ -> false) tree.node
                          _ -> tree.node
                        keptLocal = case mbPl of
                          Just pl | pl.filterBody ->
                            let pruneTop ns@(Namespace n)
                                  | n.name == "@global" = case pl.neededGlobalDecls of
                                      Nothing -> Just ns
                                      Just gDecls ->
                                        let body' = A.filter (keepStmtDecl gDecls) n.body
                                            kids' = List.mapMaybe (pruneNamedNs pl.neededNamespaces pl.neededNsMembers) n.children
                                        in if A.null body' && List.null kids' then Nothing else Just (Namespace (n { body = body', children = kids' }))
                                  | otherwise = pruneNamedNs pl.neededNamespaces pl.neededNsMembers ns
                            in List.mapMaybe pruneTop sp.local
                          _ -> sp.local
                        keptExternal = case mbAmb of
                          Nothing -> sp.external
                          Just bMap ->
                            let pruneBlk ns@(Namespace m) = case Map.lookup m.at bMap of
                                  Nothing -> Just ns
                                  Just bp | bp.skipBlock -> Nothing
                                  Just bp ->
                                    let b' = A.filter (\st -> case Demand.stmtDeclName st of
                                          Just nm -> Set.member nm bp.neededLocals
                                          Nothing -> case st of
                                            Expression (Unary _ "default" (Identifier _ _)) -> Set.member "default" bp.wantedExports
                                            _ -> false) m.body
                                        pruneCh ch@(Namespace cn)
                                          | cn.name == "@global" = case bp.neededGlobalDecls of
                                              Nothing -> Just ch
                                              Just gDecls ->
                                                let gb' = A.filter (keepStmtDecl gDecls) cn.body
                                                    gk' = List.mapMaybe (pruneNamedNs bp.neededGlobalNs bp.neededGlobalNsMembers) cn.children
                                                in if A.null gb' && List.null gk' then Nothing else Just (Namespace (cn { body = gb', children = gk' }))
                                          | otherwise = pruneNamedNs bp.neededNamespaces bp.neededNsMembers ch
                                        c' = List.mapMaybe pruneCh m.children
                                    in Just (Namespace (m { body = b', children = c' }))
                            in List.mapMaybe pruneBlk sp.external
                        hasEval = Demand.hasEvaluatedDecls keptBody (keptLocal <> keptExternal)
                        unpruned = case mbPl, mbAmb of
                          Nothing, Nothing -> true
                          _, _ -> false
                    in if unpruned && hasEval then Nothing
                       else
                         let toks0 = Demand.collectAstTokens keptBody (keptLocal <> keptExternal)
                             toks = if List.null h.cold.meta then toks0 else Set.insert "meta" (Set.insert "ImportMeta" toks0)
                         in Just (Tuple toks hasEval)
             Just pl, Nothing, Just (LazyDecl s idx) | pl.filterBody ->
               let spans = DeclIndex.keptSpansFor pl idx.decls
                   addSpan acc0 sp =
                     let go t acc
                           | t >= sp.hi = acc
                           | otherwise =
                               let tag = S.tokenTag s t
                               in if tag == 1 || tag == 10 then go (t + 1) (Set.insert (S.tokenText s t) acc)
                                  else go (t + 1) acc
                     in go sp.lo acc0
                   toks = A.foldl addSpan Set.empty spans
               in Just (Tuple toks false)
             _, _, _ -> Nothing
  let runPhaseA = do
        let extGlobalNodes = A.mapMaybe lookupNode extGlobals
            a1UmdKeys = if opts.skipLibCheck && A.length extGlobalNodes >= 2
                        then A.filter (\u -> A.any (\n -> A.elem u (planDepsOf n.key)) extGlobalNodes) extUmd
                        else []
            canParA1 = opts.skipLibCheck && A.length extGlobalNodes >= 2 && A.length extGlobalNodes == A.length extGlobals
            computePrunedTokens =
              let tokenKeys = extGlobals <> a1PreKeys
              in if A.length tokenKeys >= 8 then do
                   pairs <- parTraverse (\k -> pure (map (Tuple k) (tokensFor k))) tokenKeys
                   pure (A.foldl (\m mb -> case mb of
                     Just (Tuple k ts) -> Map.insert k ts m
                     Nothing -> m) Map.empty pairs)
                 else
                   pure (A.foldl (\m k -> case tokensFor k of
                     Just ts -> Map.insert k ts m
                     Nothing -> m) Map.empty tokenKeys)
            runA1Pre = do
              res <- runDeclSubset (base0 { skipRef = Set.union base0.skipRef globalSet, block = globalSet }) a1PreKeys
              pure (res { skipRef = base0.skipRef, block = Set.empty })
        Tuple preResult prunedTokensByKey <-
          if canParA1 && not (A.null a1PreKeys)
          then parBoth runA1Pre computePrunedTokens
          else do
            toks <- computePrunedTokens
            pure (Tuple base0 toks)
        potentialGlobals <- getPotentialGlobals
        let indepNeedles = A.cons "ImportMeta" potentialGlobals.umd
            indepNeedleIdx = Names.fromKeys indepNeedles
            mayContainInGlobals targets k =
              if A.null targets then false
              else case Map.lookup k prunedTokensByKey of
                Just (Tuple ts hasEval) ->
                  A.any (\t -> Set.member t ts || (hasEval && Set.member t syntaxImplicitTypes)) targets
                Nothing -> mayContainAny targets k
            changedGlobalInputsPar before prevGraph after keys touchedTypes ownerPublic touchedAmbIds = do
              let addNameOwner tok mbOwner m = case Map.lookup tok m of
                    Just Nothing -> m
                    Just (Just prevOwner) -> case mbOwner of
                      Just ow | ow == prevOwner -> m
                      _ -> Map.insert tok Nothing m
                    Nothing -> Map.insert tok mbOwner m
                  checkAmbId k = case Map.lookup k after.ambient of
                    Nothing -> []
                    Just ys -> case Map.lookup k before.ambient of
                      Just xs | sameBindings xs ys -> []
                      Just xs ->
                        let oldMap = A.foldl (\m b -> Map.insert b.name b m) Map.empty xs
                            newMap = A.foldl (\m b -> Map.insert b.name b m) Map.empty ys
                            s1 = A.mapMaybe (\b -> case Map.lookup b.name oldMap of
                              Just o | sameBinding o b -> Nothing
                              _ -> Just (Tuple (searchTokenFor b.name) (Just k))) ys
                            s2 = A.mapMaybe (\b -> if Map.member b.name newMap then Nothing else Just (Tuple (searchTokenFor b.name) (Just k))) xs
                        in s1 <> s2
                      Nothing -> map (\b -> Tuple (searchTokenFor b.name) (Just k)) ys
                  ambIdsArr = touchedAmbIds
              ambChunks <- if A.length ambIdsArr < 4 then pure [A.concatMap checkAmbId ambIdsArr]
                           else parTraverse (\k -> pure (checkAmbId k)) ambIdsArr
              let ambNames = A.foldl (\m ch -> A.foldl (\m2 (Tuple tok mbOw) -> addNameOwner tok mbOw m2) m ch) Map.empty ambChunks
                  touchedPairs = (Map.toUnfoldable touchedTypes :: Array (Tuple String String))
                  checkTypePair (Tuple nm ow) =
                    let fragChanged = case Map.lookup nm after.fragments of
                          Nothing -> Nothing
                          Just fragsAfter ->
                            let multi = Map.size fragsAfter > 1
                                mbOw = if multi then Nothing else Just ow
                                chg = case Map.lookup nm before.fragments of
                                  Nothing -> true
                                  Just fragsBefore ->
                                    Map.size fragsBefore /= Map.size fragsAfter ||
                                    any (\(Tuple fid b2) -> case Map.lookup fid fragsBefore of
                                      Just b1 -> not (sameBinding b1 b2)
                                      Nothing -> true) (Map.toUnfoldable fragsAfter :: Array (Tuple String Binding))
                            in if chg then Just (Tuple (searchTokenFor nm) mbOw) else Nothing
                        sharedChanged = case Map.lookup nm before.shared, Map.lookup nm after.shared of
                          Just d1, Just d2 | sameDef d1 d2 -> []
                          Nothing, Nothing -> []
                          _, _ ->
                            if isPublicGlobalName nm then
                              let multi = case Map.lookup nm after.fragments of
                                    Just frags -> Map.size frags > 1
                                    Nothing -> false
                              in [Tuple (searchTokenFor nm) (if multi then Nothing else Just ow)]
                            else case Map.lookup ow ownerPublic of
                              Just pubs -> map (\tok -> Tuple tok (Just ow)) (Set.toUnfoldable pubs :: Array String)
                              Nothing -> []
                    in case fragChanged of
                         Just pair -> A.cons pair sharedChanged
                         Nothing -> sharedChanged
                  slotCandMap = A.foldl (\acc k -> case lookupNode k of
                    Nothing -> acc
                    Just n -> A.foldl (\m nm ->
                      let multi = case Map.lookup nm after.registry of
                            Just vs -> Map.size vs > 1
                            Nothing -> false
                      in addNameOwner nm (if multi then Nothing else Just k) m) acc n.ambientNames) Map.empty keys
                  slotCandPairs = (Map.toUnfoldable slotCandMap :: Array (Tuple String (Maybe String)))
                  nTypes = A.length touchedPairs
              typeChunks <- if nTypes < 64 then pure [A.concatMap checkTypePair touchedPairs]
                            else
                              let stride = max 32 ((nTypes + 7) / 8)
                                  mkChunks i acc
                                    | i >= nTypes = A.fromFoldable (List.reverse acc)
                                    | otherwise = mkChunks (i + stride) (List.Cons (A.slice i (min nTypes (i + stride)) touchedPairs) acc)
                              in parTraverse (\ch -> pure (A.concatMap checkTypePair ch)) (mkChunks 0 List.Nil)
              slotFlags <- if A.length slotCandPairs < 4 then
                             pure (A.filter (\(Tuple nm _) -> slotChanged before.registry after.registry nm) slotCandPairs)
                           else
                             map A.concat (parTraverse (\p@(Tuple nm _) ->
                               pure (if slotChanged before.registry after.registry nm then [p] else [])) slotCandPairs)
              gChanged <- if A.length keys < 8 then pure (A.filter (surfaceChanged prevGraph after.graph) keys)
                          else map A.concat (parTraverse (\k -> pure (if surfaceChanged prevGraph after.graph k then [k] else [])) keys)
              let allNameOwners = A.foldl (\m ch -> A.foldl (\m2 (Tuple tok mbOw) -> addNameOwner tok mbOw m2) m ch) ambNames typeChunks
              pure
                { slotOwners: slotFlags
                , nameOwners: (Map.toUnfoldable allNameOwners :: Array (Tuple String (Maybe String)))
                , graphKeys: Set.fromFoldable gChanged }
            isPureDecl scriptsMembers n =
              opts.skipLibCheck && n.external && n.declaration && n.cleanSyntax && A.null n.augTargets
                && not (Map.member n.key base0.scripts.targets)
                && (case lookupParsed n.key of
                     Just (Source tree) ->
                       StubPhase.isPureIndependentDecl potentialGlobals scriptsMembers (Map.lookup n.key base0.plans) tree.node (history tree.rest)
                     Just (LazyDecl s idx) ->
                       not n.contributor
                         && not (Set.member n.key allAugTargets)
                         && not (A.any (\d -> Set.member d contribSet) (planDepsOf n.key))
                         && StubPhase.isLazyPhaseAIndependent potentialGlobals indepNeedleIdx (Map.lookup n.key base0.plans) n.edges s idx
                     _ -> false)
            dirtyGlobalsForPar scriptsMembers allKeys diff =
              if A.null diff.slotOwners && A.null diff.nameOwners && Set.isEmpty diff.graphKeys then pure []
              else
                let isDirtyKey k = case lookupNode k of
                      Nothing -> false
                      Just n ->
                        let relevantNames = A.mapMaybe (\(Tuple tok mbOw) -> case mbOw of
                              Just ow | ow == k -> Nothing
                              _ -> Just tok) diff.nameOwners
                            relevantSlots = A.mapMaybe (\(Tuple nm mbOw) -> case mbOw of
                              Just ow | ow == k -> Nothing
                              _ -> Just nm) diff.slotOwners
                            slotHit = not (A.null relevantSlots) &&
                              let slotSet = Set.fromFoldable relevantSlots
                              in A.any (\e -> e.target == Nothing && Set.member e.spec slotSet && edgeKeptInAmbient k e) n.edges
                                || A.any (\nm -> Set.member nm slotSet) n.ambientNames
                        in (not (Set.isEmpty diff.graphKeys) && A.any (\d -> Set.member d diff.graphKeys) (planDepsOf k))
                          || slotHit
                          || (not (A.null relevantNames) && not (isPureDecl scriptsMembers n) && mayContainInGlobals relevantNames k)
                in if A.length allKeys < 8 then pure (A.filter isDirtyKey allKeys)
                   else map A.concat (parTraverse (\k -> pure (if isDirtyKey k then [k] else [])) allKeys)
            extGlobalOrder = A.foldl (\m (Tuple i k) -> Map.insert k i m) Map.empty (A.mapWithIndex Tuple extGlobals)
            rebindGlobalsParIn initRounds nonMerge0 startC universeKeys extraKeys initialKeys =
              let nodes = A.mapMaybe lookupNode initialKeys
              in if not opts.skipLibCheck || A.null nodes || A.length nodes /= A.length initialKeys || not (Set.isEmpty startC.cycles) then
                   pure Nothing
                 else do
                   let orderMap = A.foldl (\m (Tuple i k) -> Map.insert k i m) Map.empty (A.mapWithIndex Tuple universeKeys)
                       selfAmbCycles = Set.fromFoldable (A.filter (\k -> case lookupNode k of
                         Just n | not (A.null n.ambientNames) ->
                           let ownSlots = Set.fromFoldable n.ambientNames
                           in A.any (\e -> e.target == Nothing && Set.member e.spec ownSlots && edgeKeptInAmbient k e) n.edges
                         _ -> false) universeKeys)
                       runBatch baseC curNonMerge keys = do
                         let wNodes = A.mapMaybe lookupNode keys
                             baseW = withAmbientVals (baseC { deferred = Set.empty, invalidated = Map.empty })
                         loadGlobalsParallel (Just { order: orderMap, nonMerge: curNonMerge }) lookupNode isPureDecl mayContainInGlobals edgeKeptInAmbient opts baseW wNodes
                   r1 <- runBatch startC nonMerge0 initialKeys
                   case r1 of
                     Nothing -> pure Nothing
                     Just res1 ->
                       let converge rounds prev prevGraph curr touchedKeys touchedTypes ownerPublic touchedAmbIds curNonMerge extraDirty = do
                             diff <- changedGlobalInputsPar prev prevGraph curr touchedKeys touchedTypes ownerPublic touchedAmbIds
                             rawDirty <- dirtyGlobalsForPar curr.scripts.members universeKeys diff
                             let -- Files with self-recursive ambient module cycles (e.g.
                                 -- events <-> node:events with export =) unfold one level
                                 -- deeper on every re-run; stop re-triggering them once
                                 -- they have run in A1, r1, and round 1 (3 total passes).
                                 dirty = if rounds <= 3 && not (Set.isEmpty selfAmbCycles)
                                         then A.filter (\k -> not (Set.member k selfAmbCycles)) rawDirty
                                         else rawDirty
                             extraHits <- if A.null extraKeys then pure [] else dirtyGlobalsForPar curr.scripts.members extraKeys diff
                             let extraDirty' = A.foldl (flip Set.insert) extraDirty extraHits
                             if A.null dirty then pure (Just (Tuple curr extraDirty'))
                             else if rounds <= 0 then pure Nothing
                             else do
                               tracePhase ("rebind converge round=" <> show (5 - rounds) <> " dirty=" <> show (A.length dirty) <> " names=" <> show (A.length diff.nameOwners) <> " slots=" <> show (A.length diff.slotOwners) <> " graph=" <> show (Set.size diff.graphKeys))
                               let cleared = A.foldl (flip Map.delete) curr.graph dirty
                                   nextSeed = if Map.isEmpty startC.seed then curr.graph else Map.union curr.graph startC.seed
                                   baseN = curr { graph = cleared, seed = nextSeed, deferred = Set.empty, invalidated = Map.empty }
                               rn <- runBatch baseN curNonMerge dirty
                               case rn of
                                 Nothing -> pure Nothing
                                 Just resN -> converge (rounds - 1) curr curr.graph resN.cache dirty resN.touchedTypes resN.ownerPublic resN.ambientIds resN.nonMerge extraDirty'
                       in converge initRounds startC startC.seed res1.cache initialKeys res1.touchedTypes res1.ownerPublic res1.ambientIds res1.nonMerge Set.empty
            rebindGlobalsPar nonMerge0 startC keys =
              if A.length keys < 2 then pure Nothing
              else map (map (\(Tuple res _) -> res)) (rebindGlobalsParIn 4 nonMerge0 startC keys [] keys)
        afterA3 <- do
            Tuple pass1A1 a1NonMerge <- if not canParA1 then do
                initial <- loadPrelude base0
                res <- loadKeys initial extGlobals
                pure (Tuple res Map.empty)
              else do
                -- Pre-load active non-contributor external declaration modules and any UMD
                -- modules imported by global scripts, then bind all external globals in parallel.
                let afterPre = preResult
                tracePhase ("A1 pre (" <> show (A.length a1PreKeys) <> ")")
                afterUmdPre <- if A.null a1UmdKeys then pure afterPre
                               else do
                                 res <- loadKeys (afterPre { skipRef = Set.union base0.skipRef globalSet, block = globalSet }) a1UmdKeys
                                 let newUmd = (Set.toUnfoldable (Set.difference (Map.keys res.umd) (Map.keys afterPre.umd)) :: Array String)
                                     umdClean = Set.isEmpty res.cycles && Map.size res.registry == Map.size afterPre.registry
                                       && all A.null (Map.difference res.ambient afterPre.ambient)
                                     inv' = if not umdClean then res.invalidated
                                            else if A.null newUmd then afterPre.invalidated
                                            else Map.filterKeys (\k -> Map.member k afterPre.invalidated || mayContainAny newUmd k) res.invalidated
                                     def' = if not umdClean then res.deferred
                                            else if A.null newUmd then afterPre.deferred
                                            else Set.filter (\k -> Set.member k afterPre.deferred || mayContainAny newUmd k) res.deferred
                                 pure (res { skipRef = base0.skipRef, block = Set.empty, invalidated = inv', deferred = def' })
                let a1GlobalBase =
                      if Set.isEmpty ambSkipPreSet then afterUmdPre
                      else afterUmdPre
                        { skipRef = Set.union afterUmdPre.skipRef ambSkipPreSet
                        , block = Set.union afterUmdPre.block ambSkipPreSet }
                parG <- loadGlobalsParallel (Just { order: extGlobalOrder, nonMerge: Map.empty }) lookupNode isPureDecl mayContainInGlobals edgeKeptInAmbient opts a1GlobalBase extGlobalNodes
                case parG of
                  Just { cache: afterGRaw, nonMerge: nm1 } -> do
                    tracePhase ("A1 globals par (" <> show (A.length extGlobalNodes) <> ")")
                    let afterG = if Set.isEmpty ambSkipPreSet then afterGRaw
                                 else afterGRaw { skipRef = base0.skipRef, block = Set.empty }
                    doneG <- loadPrelude afterG
                    pure (Tuple doneG nm1)
                  Nothing -> do
                    tracePhase ("A1 globals seq-fallback (" <> show (A.length extGlobalNodes) <> ")")
                    initial <- loadPrelude base0
                    doneG <- loadKeys initial extGlobals
                    pure (Tuple doneG Map.empty)
            -- Phase A: Bind external declaration contributors (global scripts, ambient
            -- modules, global augmentations, UMD namespaces) first and converge them
            -- locally so late global declarations never invalidate regular modules.
            -- Pure ambient module declaration files run in parallel DAG waves after
            -- globals, followed by targeted rebinding of any global file importing
            -- a newly registered ambient module.
            let convergeA1 pass1 =
                  if A.null extGlobals then pure pass1 else do
                    let newSlots = Set.difference (Map.keys pass1.registry) (Map.keys base0.registry)
                        selfOrAmbRebind = if Set.isEmpty newSlots then Set.empty else
                          Set.fromFoldable (A.filter (\k -> case lookupNode k of
                            Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec newSlots) n.edges
                            Nothing -> false) extGlobals)
                        pending0 = if Map.isEmpty pass1.invalidated then pass1.deferred
                                   else Set.union pass1.deferred (Map.keys pass1.invalidated)
                        pendingA = Set.union (Set.union pending0 selfOrAmbRebind) ambSkipPreSet
                        allDecl = Set.isEmpty pass1.cycles && all (\k -> CU.take 1 k == "d") pendingA
                    if Set.isEmpty pendingA || not allDecl then pure pass1
                    else do
                      let keepA = A.foldl (flip Map.delete) pass1.graph (Set.toUnfoldable pendingA :: Array String)
                          start2 = pass1 { graph = keepA, seed = pass1.graph, deferred = Set.empty, invalidated = Map.empty }
                          rebindNonG = A.filter (\k -> Set.member k pendingA && not (Set.member k globalSet)) discOrder
                          serialPass2 = do
                            prelude2 <- loadPrelude start2
                            pass2 <- loadKeys prelude2 extGlobals
                            pass2All <- if A.null rebindNonG then pure pass2 else loadKeys pass2 rebindNonG
                            pure (pass2All { seed = Map.empty })
                      if not canParA1 then serialPass2
                      else do
                        par2 <- rebindGlobalsPar a1NonMerge (start2 { block = pendingA }) extGlobals
                        case par2 of
                          Nothing -> serialPass2
                          Just afterG2Raw -> do
                            let afterG2 = afterG2Raw { block = Set.empty }
                            afterNonG <- if A.null rebindNonG then pure afterG2
                                         else runDeclSubset (withAmbientVals afterG2) rebindNonG
                            let changedNG = Set.fromFoldable (A.filter (surfaceChanged pass1.graph afterNonG.graph) rebindNonG)
                                staleG = if Set.isEmpty changedNG then []
                                         else A.filter (\k -> A.any (\d -> Set.member d changedNG) (planDepsOf k)) extGlobals
                            afterStale <- if A.null staleG then pure afterNonG
                                          else do
                                            let clearedS = A.foldl (flip Map.delete) afterNonG.graph staleG
                                            loadKeys (afterNonG { graph = clearedS, seed = afterNonG.graph }) staleG
                            prelude2 <- loadPrelude afterStale
                            pure (prelude2 { seed = Map.empty })
            -- When pure ambient files will follow in Phase A2, keep Pass 1 of
            -- extGlobals now and combine Pass 2 with Phase A3 rebinding once all
            -- ambient modules are registered, avoiding a redundant pass.
            afterA1 <- if A.null extAmbient then convergeA1 pass1A1
                       else pure pass1A1
            if A.null extAmbient then pure (afterA1 { skipRef = baseSkipRef }) else do
              let ambSccs = Graph.stronglyConnected extAmbientMain ambientDepsOf
                  ambPostSccs = if A.null extAmbientPost then [] else Graph.stronglyConnected extAmbientPost ambientDepsOf
                  ambWeightOfKey k = case lookupParsed k of
                    Just (Source tree) -> S.count (stream tree.rest)
                    _ -> 0
                  retainAmbDef defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
                  applyAmbDelta acc item =
                    let own = Ambient.extendDeclared item.id acc.registry item.original
                        entries = Ambient.register item.slot item.id item.attributes item.nested item.original own acc.registry
                        ownDefs = A.foldl retainAmbDef acc.shared own.definitions
                        reopenedDefs = Ambient.reopenedDefinitions item.slot item.attributes entries
                        shared' = A.foldl retainAmbDef ownDefs reopenedDefs
                    in { registry: entries, shared: shared' }
                  hasSelfAmbEdge n = not (A.null n.ambientNames) &&
                    let ownSlots = Set.fromFoldable n.ambientNames
                    in A.any (\e -> e.target == Nothing && Set.member e.spec ownSlots && edgeKeptInAmbient n.key e) n.edges
                  loadAmbCyclicSeq c many = do
                    p1 <- loadKeys (c { deferred = Set.empty, invalidated = Map.empty }) many
                    let rebindUnchanged = not (Map.isEmpty c.seed) && A.all (\k -> case lookupNode k of
                          Nothing -> false
                          Just n -> A.all (\nm -> not (slotChanged c.registry p1.registry nm)) n.ambientNames) many
                    if rebindUnchanged then
                      pure (p1 { seed = Map.empty, deferred = Set.empty, invalidated = Map.empty })
                    else do
                      let keep = A.foldl (flip Map.delete) p1.graph many
                          start2 = p1 { graph = keep, seed = p1.graph, ambientDelta = List.Nil, deferred = Set.empty, invalidated = Map.empty }
                      p2 <- loadKeys start2 many
                      pure (p2 { seed = Map.empty, deferred = Set.empty, invalidated = Map.empty })
                  tryAmbDagSegment c segSccs = do
                    let nSccs = A.length segSccs
                        sccOwner = Names.fromPairs (A.concat (A.mapWithIndex (\i comp -> map (\k -> Tuple k i) comp) segSccs))
                        depsOfIdx i comp =
                          let addDep s k = A.foldl (\s2 d -> case Names.lookup d sccOwner of
                                Just j | j < i -> Set.insert j s2
                                _ -> s2) s (ambientDepsOf k)
                          in (Set.toUnfoldable (A.foldl addDep Set.empty comp) :: Array Int)
                        depIndices = A.mapWithIndex depsOfIdx segSccs
                        weights = map (\comp ->
                          let raw = A.foldl (\acc k -> acc + ambWeightOfKey k) 1 comp
                          in if A.length comp >= 2 then raw * 2 else raw) segSccs
                        totalWeight = A.foldl (+) 0 weights
                    if nSccs < 2 || totalWeight < 200 then pure Nothing
                    else do
                      let computePrio i accP
                            | i < 0 = accP
                            | otherwise =
                                let w = fromMaybe 1 (A.index weights i)
                                    own = w + fromMaybe 0 (Map.lookup i accP)
                                    ds = fromMaybe [] (A.index depIndices i)
                                    bump m j =
                                      let cur = fromMaybe 0 (Map.lookup j m)
                                          next = min 500000000 (max cur own + min cur own / 2)
                                      in Map.insert j next m
                                in computePrio (i - 1) (A.foldl bump (Map.insert i own accP) ds)
                          prioMap = computePrio (nSccs - 1) Map.empty
                          priorities = A.mapWithIndex (\i _ -> fromMaybe 1 (Map.lookup i prioMap)) segSccs
                          batchSkip = Set.union c.skipRef ambSet
                          badResult = { ok: false, entries: [], sharedDelta: [], ambDelta: [], shared: c.shared, registry: c.registry, addedByScc: Map.empty }
                          applyPairDelta acc d =
                            let shared0 = A.foldl (\m (Tuple dk dv) -> Map.insert dk dv m) acc.shared d.shared
                            in A.foldl applyAmbDelta { registry: acc.registry, shared: shared0 } d.amb
                          runOne (Tuple sccIdx comp) depResults =
                            if A.any (not <<< _.ok) depResults then pure badResult
                            else do
                              let workerGraph = A.foldl (\g dr -> A.foldl (\g2 (Tuple dk dv) -> Map.insert dk dv g2) g dr.entries) c.graph depResults
                                  mergedDeps = case depResults of
                                    [] -> { shared: c.shared, registry: c.registry, addedByScc: Map.empty }
                                    [one] -> { shared: one.shared, registry: one.registry, addedByScc: one.addedByScc }
                                    many ->
                                      let best = A.foldl (\acc dr -> if Map.size dr.addedByScc > Map.size acc.addedByScc
                                            then { shared: dr.shared, registry: dr.registry, addedByScc: dr.addedByScc } else acc)
                                            { shared: c.shared, registry: c.registry, addedByScc: Map.empty } many
                                          addMissing acc dr =
                                            if Map.isEmpty dr.addedByScc then acc
                                            else foldlWithIndex (\sccId st d ->
                                              if Map.member sccId st.addedByScc then st
                                              else
                                                let applied = applyPairDelta { shared: st.shared, registry: st.registry } d
                                                in { shared: applied.shared, registry: applied.registry, addedByScc: Map.insert sccId d st.addedByScc })
                                              acc dr.addedByScc
                                      in A.foldl addMissing best many
                                  base = c { graph = workerGraph, shared = mergedDeps.shared, registry = mergedDeps.registry
                                           , skipRef = batchSkip, trackDelta = true
                                           , sharedDelta = List.Nil, ambientDelta = List.Nil
                                           , globalDelta = List.Nil, scriptDelta = List.Nil, deltaOverflow = false }
                              case comp of
                                [k] | Just n <- lookupNode k, not (hasSelfAmbEdge n) -> do
                                  res <- loadNode opts n.external [] base n
                                  if not (isCleanAmbient base k res) then pure badResult
                                  else case Map.lookup k res.graph of
                                    Nothing -> pure badResult
                                    Just entry ->
                                      let deltaArr = A.fromFoldable (List.reverse res.sharedDelta)
                                          ambArr = A.fromFoldable (List.reverse res.ambientDelta)
                                          added' = if A.null deltaArr && A.null ambArr then mergedDeps.addedByScc
                                                   else Map.insert sccIdx { shared: deltaArr, amb: ambArr } mergedDeps.addedByScc
                                      in pure { ok: true, entries: [Tuple k entry], sharedDelta: deltaArr, ambDelta: ambArr
                                              , shared: res.shared, registry: res.registry, addedByScc: added' }
                                _ -> do
                                  res <- loadAmbCyclicSeq base comp
                                  if not (isCleanAmbientCyclic base comp res) then pure badResult
                                  else
                                    let entries = A.mapMaybe (\k -> map (Tuple k) (Map.lookup k res.graph)) comp
                                        deltaArr = A.fromFoldable (List.reverse res.sharedDelta)
                                        ambArr = A.fromFoldable (List.reverse res.ambientDelta)
                                        added' = if A.null deltaArr && A.null ambArr then mergedDeps.addedByScc
                                                 else Map.insert sccIdx { shared: deltaArr, amb: ambArr } mergedDeps.addedByScc
                                    in if A.length entries /= A.length comp then pure badResult
                                       else pure { ok: true, entries, sharedDelta: deltaArr, ambDelta: ambArr
                                                 , shared: res.shared, registry: res.registry, addedByScc: added' }
                      results <- parDag (A.mapWithIndex Tuple segSccs) depIndices priorities runOne
                      if not (A.all _.ok results) then pure Nothing
                      else
                        let mergeRes acc dr =
                              let graph' = A.foldl (\g (Tuple dk dv) -> Map.insert dk dv g) acc.graph dr.entries
                                  applied = applyPairDelta { shared: acc.shared, registry: acc.registry } { shared: dr.sharedDelta, amb: dr.ambDelta }
                              in { graph: graph', shared: applied.shared, registry: applied.registry }
                            merged = A.foldl mergeRes { graph: c.graph, shared: c.shared, registry: c.registry } results
                        in pure (Just (c { graph = merged.graph, shared = merged.shared, registry = merged.registry }))
                  changedAmbientSlotsPar beforeReg afterReg keys = do
                    let uniqSlots = (Set.toUnfoldable (A.foldl (\acc k -> case lookupNode k of
                          Nothing -> acc
                          Just n -> A.foldl (flip Set.insert) acc n.ambientNames) Set.empty keys) :: Array String)
                    if A.length uniqSlots < 4 then
                      pure (Set.fromFoldable (A.filter (slotChanged beforeReg afterReg) uniqSlots))
                    else
                      map (Set.fromFoldable <<< A.concat) (parTraverse (\nm ->
                        pure (if slotChanged beforeReg afterReg nm then [nm] else [])) uniqSlots)
                  tryAmbCyclicPar maxRounds c many =
                    let manyNodes = A.mapMaybe lookupNode many
                        eligible = A.length manyNodes == A.length many && A.length many >= 2 && Set.isEmpty c.cycles
                          && A.all (\n -> A.all (\d -> Set.member d ambSet || Set.member d baseSkipRef || Map.member d c.graph) n.deps) manyNodes
                        selfAmbCycles = Set.fromFoldable (A.filter (\k -> case lookupNode k of
                          Just n | not (A.null n.ambientNames) ->
                            let ownSlots = Set.fromFoldable n.ambientNames
                            in A.any (\e -> e.target == Nothing && Set.member e.spec ownSlots && edgeKeptInAmbient k e) n.edges
                          _ -> false) many)
                        isRebind = not (Map.isEmpty c.seed)
                    in if not eligible then pure Nothing
                       else do
                         r1 <- loadAmbientParallel opts (c { deferred = Set.empty, invalidated = Map.empty }) manyNodes
                         case r1 of
                           Nothing -> pure Nothing
                           Just c1 -> do
                             let allSlots = A.foldl (\s n -> A.foldl (flip Set.insert) s n.ambientNames) Set.empty manyNodes
                                 dependsOnSlots slots k = case lookupNode k of
                                   Nothing -> false
                                   Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec slots && edgeKeptInAmbient k e) n.edges
                             r1Slots <- if isRebind then changedAmbientSlotsPar c.registry c1.registry many else pure allSlots
                             let round2Keys = if Set.isEmpty r1Slots then [] else A.filter (dependsOnSlots r1Slots) many
                                 round2Nodes = A.mapMaybe lookupNode round2Keys
                             if A.null round2Keys then
                               pure (Just (c1 { seed = Map.empty, deferred = Set.empty, invalidated = Map.empty }))
                             else do
                               let cleared1 = A.foldl (flip Map.delete) c1.graph round2Keys
                                   base2 = c1 { graph = cleared1, seed = c1.graph, deferred = Set.empty, invalidated = Map.empty }
                               r2 <- if A.length round2Nodes >= 2 then loadAmbientParallel opts base2 round2Nodes
                                     else map Just (loadKeys base2 round2Keys)
                               case r2 of
                                 Nothing -> pure Nothing
                                 Just c2 -> do
                                   let converge rounds prev curr touched = do
                                         diffSlots <- changedAmbientSlotsPar prev.registry curr.registry touched
                                         let rawDirty = if Set.isEmpty diffSlots then [] else A.filter (dependsOnSlots diffSlots) many
                                             dirty = if (isRebind || rounds <= maxRounds - 1) && not (Set.isEmpty selfAmbCycles)
                                                     then A.filter (\k -> not (Set.member k selfAmbCycles)) rawDirty
                                                     else rawDirty
                                         if A.null dirty then
                                           pure (Just (curr { seed = Map.empty, deferred = Set.empty, invalidated = Map.empty }))
                                         else if rounds <= 0 then
                                           pure Nothing
                                         else do
                                           let dirtyNodes = A.mapMaybe lookupNode dirty
                                               cleared = A.foldl (flip Map.delete) curr.graph dirty
                                               baseN = curr { graph = cleared, seed = curr.graph, deferred = Set.empty, invalidated = Map.empty }
                                           rn <- if A.length dirtyNodes >= 2 then loadAmbientParallel opts baseN dirtyNodes
                                                 else map Just (loadKeys baseN dirty)
                                           case rn of
                                             Nothing -> pure Nothing
                                             Just next -> converge (rounds - 1) curr next dirty
                                   converge maxRounds c1 c2 round2Keys
                  loadAmbCyclicPar c many = do
                    res <- traceSpan ("amb-cyc(" <> show (A.length many) <> ")") (tryAmbCyclicPar 6 c many)
                    case res of
                      Just ok -> pure ok
                      Nothing -> traceSpan ("amb-cyc-seq(" <> show (A.length many) <> ")") (loadAmbCyclicSeq c many)
                  runAmbWave c wave = do
                    let pendingComps = A.mapMaybe (\comp ->
                          let todo = A.filter (\k -> not (Map.member k c.graph)) comp
                          in if A.null todo then Nothing else Just todo) wave
                        split = A.partition (\todo -> case todo of
                          [k] -> case lookupNode k of
                            Just n -> not (hasSelfAmbEdge n)
                            Nothing -> false
                          _ -> false) pendingComps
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
                  runAmbSccsDag c remSccs = do
                    let pending = A.mapMaybe (\comp ->
                          let todo = A.filter (\k -> not (Map.member k c.graph)) comp
                          in if A.null todo then Nothing else Just todo) remSccs
                    if A.null pending then pure c
                    else if not (Set.isEmpty c.cycles) then
                      foldEffect runAmbWave c (Graph.waves pending ambientDepsOf)
                    else do
                      let sccOwner = Names.fromPairs (A.concat (A.mapWithIndex (\i comp -> map (\k -> Tuple k i) comp) pending))
                          isAmbEligible i comp =
                            A.length comp <= 4
                              && A.all (\k -> case lookupNode k of
                              Just n -> A.all (\d -> Set.member d ambSet || Set.member d baseSkipRef || Map.member d c.graph) n.deps
                                && A.all (\d -> case Names.lookup d sccOwner of
                                     Just j -> j <= i
                                     Nothing -> true) (ambientDepsOf k)
                              Nothing -> false) comp
                          classify acc (Tuple i comp) =
                            let depBlocked = A.any (\k -> A.any (\d -> case Names.lookup d sccOwner of
                                  Just j | j < i -> Set.member j acc.blocked
                                  _ -> false) (ambientDepsOf k)) comp
                                ok = not depBlocked && isAmbEligible i comp
                            in if ok then acc { ready = List.Cons comp acc.ready }
                               else { ready: acc.ready, rest: List.Cons comp acc.rest, blocked: Set.insert i acc.blocked }
                          splitSeg = A.foldl classify { ready: List.Nil, rest: List.Nil, blocked: Set.empty }
                            (A.mapWithIndex Tuple pending)
                          readySeg = A.fromFoldable (List.reverse splitSeg.ready)
                          restSeg = A.fromFoldable (List.reverse splitSeg.rest)
                      afterReady <- if A.null readySeg then pure c
                                    else do
                                      res <- traceSpan ("amb-dag(" <> show (A.length readySeg) <> ")") (tryAmbDagSegment c readySeg)
                                      case res of
                                        Just ok -> pure ok
                                        Nothing -> traceSpan ("amb-dag-fallback(" <> show (A.length readySeg) <> ")") (foldEffect runAmbWave c (Graph.waves readySeg ambientDepsOf))
                      case A.uncons restSeg of
                        Nothing -> pure afterReady
                        Just { head, tail } -> do
                          afterHead <- runAmbWave afterReady [head]
                          runAmbSccsDag afterHead tail
              let skipDuringA2 = Set.union baseSkipRef ambPostSet
                  initA2 = (withAmbientVals afterA1) { skipRef = skipDuringA2, deferred = Set.empty, invalidated = Map.empty }
                  pendingA1 = if Map.isEmpty afterA1.invalidated then afterA1.deferred
                              else Set.union afterA1.deferred (Map.keys afterA1.invalidated)
                  allDeclA1 = Set.isEmpty afterA1.cycles && all (\k -> CU.take 1 k == "d") pendingA1
                  addedSlots = addedMainAmbSlots
                  rebindGlobals = A.filter (\k -> (allDeclA1 && Set.member k pendingA1) || case lookupNode k of
                    Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec addedSlots && edgeKeptInAmbient k e) n.edges
                              || A.any (\nm -> Set.member nm addedSlots) n.ambientNames
                    Nothing -> false) extGlobals
                  rebindSet = Set.fromFoldable rebindGlobals
                  deleteKeys0 = if allDeclA1 then Set.union pendingA1 rebindSet else rebindSet
                  deleteKeys = Set.union deleteKeys0 ambSkipPreSet
                  rebindNonGlobals = A.filter (\k -> Set.member k deleteKeys && not (Set.member k rebindSet)) discOrder
                  needsPostAmbSlot k = not (Set.isEmpty postAmbSlotSet) && case lookupNode k of
                    Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec postAmbSlotSet && edgeKeptInAmbient k e) n.edges
                              || A.any (\nm -> Set.member nm postAmbSlotSet) n.ambientNames
                    Nothing -> false
              afterA2 <- runAmbSccsDag initA2 ambSccs
              tracePhase ("A2 ambient (" <> show (A.length extAmbientMain) <> (if A.null extAmbientPost then "" else "+" <> show (A.length extAmbientPost) <> "post") <> ")")
              let rebindChangedAmbients beforeReg curr keys = do
                    diff0 <- changedAmbientSlotsPar beforeReg curr.registry keys
                    if Set.isEmpty diff0 || A.null extAmbientMain then pure curr
                    else do
                      let collectTransitive slots seen =
                            let hit = A.filter (\k -> not (Set.member k seen) && case lookupNode k of
                                  Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec slots && edgeKeptInAmbient k e) n.edges
                                  Nothing -> false) extAmbientMain
                            in if A.null hit then seen
                               else
                                 let seen' = A.foldl (flip Set.insert) seen hit
                                     nextSlots = A.foldl (\s k -> case lookupNode k of
                                       Just n -> A.foldl (flip Set.insert) s n.ambientNames
                                       Nothing -> s) slots hit
                                 in collectTransitive nextSlots seen'
                          staleSet = collectTransitive diff0 Set.empty
                      if Set.isEmpty staleSet then pure curr
                      else do
                        let cleared = A.foldl (flip Map.delete) curr.graph (Set.toUnfoldable staleSet :: Array String)
                            staleSccs = A.filter (A.any (\k -> Set.member k staleSet)) ambSccs
                            baseAmb = (withAmbientVals curr) { graph = cleared, seed = curr.graph, deferred = Set.empty, invalidated = Map.empty }
                        tracePhase ("A3 ambRebind (diff=" <> show (Set.size diff0) <> ",stale=" <> show (Set.size staleSet) <> ",sccs=" <> show (A.length staleSccs) <> ")")
                        runAmbSccsDag baseAmb staleSccs
              if Set.isEmpty deleteKeys && A.null extAmbientPost then
                pure (afterA2 { skipRef = baseSkipRef, seed = Map.empty, deferred = afterA1.deferred, invalidated = afterA1.invalidated })
              else do
                let keepA3All = A.foldl (flip Map.delete) afterA2.graph (Set.toUnfoldable deleteKeys :: Array String)
                    startA3All = afterA2 { graph = keepA3All, seed = afterA2.graph, deferred = Set.empty, invalidated = Map.empty }
                    serialA3 = do
                      preludeA3 <- if allDeclA1 && not (Set.isEmpty pendingA1) then loadPrelude startA3All else pure startA3All
                      passA3 <- loadKeys preludeA3 rebindGlobals
                      passA3Amb <- rebindChangedAmbients afterA2.registry passA3 rebindGlobals
                      passA3All <- if A.null rebindNonGlobals then pure passA3Amb else loadKeys passA3Amb rebindNonGlobals
                      afterPost <- if A.null extAmbientPost then pure (passA3All { skipRef = baseSkipRef })
                                   else runAmbSccsDag ((withAmbientVals passA3All) { skipRef = baseSkipRef, deferred = Set.empty, invalidated = Map.empty }) ambPostSccs
                      let changedNG = if A.null rebindNonGlobals then Set.empty
                                      else Set.fromFoldable (A.filter (surfaceChanged afterA2.graph afterPost.graph) rebindNonGlobals)
                          postStale = A.filter (\k ->
                            (not (Set.isEmpty changedNG) && A.any (\d -> Set.member d changedNG) (planDepsOf k))
                            || needsPostAmbSlot k) extGlobals
                      afterStaleSerial <- if A.null postStale then pure afterPost
                                          else do
                                            let clearedP = A.foldl (flip Map.delete) afterPost.graph postStale
                                            loadKeys ((withAmbientVals afterPost) { graph = clearedP, seed = afterPost.graph, deferred = Set.empty, invalidated = Map.empty }) postStale
                      let finalDef = if allDeclA1 then afterStaleSerial.deferred else Set.union afterA1.deferred afterStaleSerial.deferred
                          finalInv = if allDeclA1 then afterStaleSerial.invalidated else afterA1.invalidated
                      pure (afterStaleSerial { seed = Map.empty, deferred = finalDef, invalidated = finalInv })
                if not opts.skipLibCheck || A.length rebindGlobals < 2 then serialA3
                else do
                  tracePhase ("A3 start (rebindG=" <> show (A.length rebindGlobals) <> ", rebindNG=" <> show (A.length rebindNonGlobals) <> ", pendA1=" <> show (Set.size pendingA1) <> ")")
                  parA3 <- rebindGlobalsParIn 4 a1NonMerge (startA3All { block = deleteKeys }) extGlobals [] rebindGlobals
                  case parA3 of
                    Nothing -> do
                      tracePhase "A3 seq-fallback"
                      serialA3
                    Just (Tuple afterG3Raw _) -> do
                      tracePhase "A3 afterG3"
                      let afterG3 = afterG3Raw { block = Set.empty }
                      afterG3Amb <- rebindChangedAmbients afterA2.registry afterG3 extGlobals
                      tracePhase "A3 afterG3Amb"
                      afterNonG <- if A.null rebindNonGlobals then pure afterG3Amb
                                   else runDeclSubset (withAmbientVals afterG3Amb) rebindNonGlobals
                      tracePhase ("A3 afterNonG (" <> show (A.length rebindNonGlobals) <> ")")
                      afterPostAmb <- if A.null extAmbientPost then pure (afterNonG { skipRef = baseSkipRef })
                                      else runAmbSccsDag ((withAmbientVals afterNonG) { skipRef = baseSkipRef, deferred = Set.empty, invalidated = Map.empty }) ambPostSccs
                      let changedNGList = if A.null rebindNonGlobals then [] else rebindNonGlobals
                      changedNGArr <-
                        if A.length changedNGList < 32 then pure (A.filter (surfaceChanged afterA2.graph afterPostAmb.graph) changedNGList)
                        else do
                          let nNG = A.length changedNGList
                              stride = max 16 ((nNG + 15) / 16)
                              mkChunks i acc
                                | i >= nNG = A.fromFoldable (List.reverse acc)
                                | otherwise = mkChunks (i + stride) (List.Cons (A.slice i (min nNG (i + stride)) changedNGList) acc)
                          map A.concat (parTraverse (\ch -> pure (A.filter (surfaceChanged afterA2.graph afterPostAmb.graph) ch)) (mkChunks 0 List.Nil))
                      let changedNG = Set.fromFoldable changedNGArr
                          staleG = A.filter (\k ->
                            (not (Set.isEmpty changedNG) && A.any (\d -> Set.member d changedNG) (planDepsOf k))
                            || needsPostAmbSlot k) extGlobals
                      afterStale <- if A.null staleG then pure afterPostAmb
                                    else do
                                      let clearedS = A.foldl (flip Map.delete) afterPostAmb.graph staleG
                                          baseS = (withAmbientVals afterPostAmb) { graph = clearedS, seed = afterPostAmb.graph, deferred = Set.empty, invalidated = Map.empty }
                                      parS <- if A.length staleG >= 4 then map (map (\(Tuple res _) -> res)) (rebindGlobalsParIn 2 a1NonMerge baseS extGlobals [] staleG) else pure Nothing
                                      case parS of
                                        Just ok -> pure ok
                                        Nothing -> loadKeys baseS staleG
                      tracePhase ("A3 afterStale (" <> show (A.length staleG) <> ")")
                      preludeA3 <- if allDeclA1 && not (Set.isEmpty pendingA1) then loadPrelude afterStale else pure afterStale
                      let finalDef = if allDeclA1 then preludeA3.deferred else Set.union afterA1.deferred preludeA3.deferred
                          finalInv = if allDeclA1 then preludeA3.invalidated else afterA1.invalidated
                      pure (preludeA3 { seed = Map.empty, deferred = finalDef, invalidated = finalInv })
        tracePhase "A3 rebind done"
        -- Phase A4: Load pure external UMD declaration modules once after globals and
        -- ambient modules have converged. Only rebind external global scripts if one
        -- actually references a newly published UMD global name.
        afterA <- if A.null extUmd then pure afterA3 else do
          passUmd <- loadKeys (afterA3 { deferred = Set.empty, invalidated = Map.empty }) extUmd
          let newUmdNames = (Set.toUnfoldable (Set.difference (Map.keys passUmd.umd) (Map.keys afterA3.umd)) :: Array String)
              mentionsUmd k = case lookupParsed k of
                Just (Source tree) ->
                  let s = stream tree.rest
                  in S.count s > 0 && S.containsAny s newUmdNames
                Just (LazyDecl s _) ->
                  S.count s > 0 && S.containsAny s newUmdNames
                Just (LazyAmbient amb) ->
                  S.count amb.stream > 0 && S.containsAny amb.stream newUmdNames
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
        tracePhase ("Phase A done (extUmd=" <> show (A.length extUmd) <> ")")
        pure (withAmbientVals afterA)
      runBgDuringA = do
        potentialGlobals <- getPotentialGlobals
        indepInfo <- computePhaseAIndep potentialGlobals
        let indepSet = indepInfo.indepSet
            overlapKeys = indepInfo.overlapKeys
            phaseBLazyTasks =
              if not opts.skipLibCheck || A.null extDecls then []
              else A.mapMaybe (\k ->
                if Set.member k indepSet then Nothing
                else case Names.lookup k discNodeIdx of
                  Nothing -> Nothing
                  Just slotIdx -> case A.index finalParsedArr slotIdx of
                    Just (LazyDecl _ declIdx) ->
                      let mbKeep = case Map.lookup k base0.plans of
                            Just pl | pl.filterBody -> Just pl
                            _ -> Nothing
                      in Just { slotIdx, declIdx, mbKeep }
                    _ -> Nothing) extDecls
            runIndepPhaseB =
              if A.length overlapKeys < 4 then pure Nothing
              else do
                res <- traceSpan ("indep-phase-b(" <> show (A.length overlapKeys) <> ")") (runDeclSubset (base0 { trackDelta = true }) overlapKeys)
                pure (Just res)
            runPreMatPhaseB = do
              matEntries <-
                if A.null phaseBLazyTasks then pure []
                else traceSpan ("preMat(" <> show (A.length phaseBLazyTasks) <> ")")
                  (delayEffect \_ -> map (\t -> Tuple t.slotIdx (Source (DeclIndex.materialize t.declIdx t.mbKeep))) phaseBLazyTasks)
              let updatedParsed =
                    if A.null matEntries then Nothing
                    else Just (ST.run do
                      arr <- STA.thaw base0.parsedArr
                      ST.for 0 (A.length matEntries) \i -> case A.index matEntries i of
                        Just (Tuple slotIdx val) -> void (STA.poke slotIdx val arr)
                        Nothing -> pure unit
                      STA.unsafeFreeze arr)
                  preCombined =
                    if not (useSchedule && useDemand && A.length files >= 2) then Nothing
                    else
                      let dedup acc k = if Set.member k acc.seen then acc else { seen: Set.insert k acc.seen, keys: A.snoc acc.keys k }
                          rootUniq = (A.foldl dedup { seen: Set.empty, keys: [] } rootKeys).keys
                          overlapSet = Set.fromFoldable overlapKeys
                          phaseAContribSet = Set.fromFoldable (extGlobals <> extAmbient <> extUmd)
                          phaseAReachable = collectReachable (extGlobals <> extAmbient <> extUmd)
                          donePhaseASet = Set.union overlapSet (Set.union phaseAReachable phaseAContribSet)
                          expPendingExt = A.filter (\k -> not (Set.member k donePhaseASet) && not (Set.member k baseSkipRef)) extDecls
                          expPendingRoots = A.filter (\k -> not (Set.member k donePhaseASet) && case lookupNode k of
                            Just n -> not n.contributor
                            Nothing -> true) rootUniq
                          expPendingExtSet = Set.fromFoldable expPendingExt
                          expPendingRootSet = Set.fromFoldable expPendingRoots
                          expExtraDeps = A.filter (\k ->
                            not (Set.member k expPendingExtSet)
                              && not (Set.member k expPendingRootSet)
                              && not (Set.member k donePhaseASet)
                              && not (Set.member k baseSkipRef)
                              && case lookupNode k of
                                   Just n -> not n.contributor && case demand of
                                     Just dm -> Set.member k dm.active
                                     Nothing -> true
                                   Nothing -> false) discOrder
                          expCombined = expPendingExt <> expExtraDeps <> expPendingRoots
                          expIdx = Names.fromKeys expCombined
                          expDepsOf k = A.filter (\d -> Names.member d expIdx) (planDepsOf k)
                          expSccs = Graph.stronglyConnected expCombined expDepsOf
                      in if A.null expPendingExt || A.length rootUniq < 2 then Nothing
                         else Just { expectedKeys: Set.fromFoldable expCombined, count: A.length expCombined, sccs: expSccs, dagPlan: buildDagPlan expDepsOf expSccs }
              pure { updatedParsed, preCombined }
        Tuple mbIndep preMatOut <-
          if A.length overlapKeys < 4 then map (Tuple Nothing) runPreMatPhaseB
          else parBoth runIndepPhaseB runPreMatPhaseB
        pure { mbIndep, overlapKeys, updatedParsed: preMatOut.updatedParsed, preCombined: preMatOut.preCombined }
      nonPhaseACount = A.foldl (\n k -> if Set.member k a1RawPreSet then n else n + 1) 0 nonContribKeys
      useOverlap = opts.skipLibCheck && not (A.null extContributors) && not hasUnknownAug && nonPhaseACount >= 8
  Tuple rawAfterA bgRes <-
    if useOverlap then parBoth runPhaseA runBgDuringA
    else map (\a -> Tuple a { mbIndep: Nothing, overlapKeys: [], updatedParsed: Nothing, preCombined: Nothing }) runPhaseA
  let indepOverlapKeys = bgRes.overlapKeys
      mbIndep = bgRes.mbIndep
      isCleanIndep ic =
        Map.size ic.graph == A.length indepOverlapKeys
          && A.all (\k -> Map.member k ic.graph) indepOverlapKeys
          && not ic.deltaOverflow
          && not ic.selfDeferred
          && List.null ic.umdDelta
          && Set.isEmpty ic.deferred
          && Map.isEmpty ic.invalidated
          && Set.isEmpty ic.cycles
          && Map.isEmpty ic.ambient
          && Map.isEmpty ic.registry
          && Map.isEmpty ic.umd
          && Map.isEmpty ic.fragments
          && Map.isEmpty ic.scripts.members
          && Map.isEmpty ic.scripts.targets
          && Map.isEmpty ic.scripts.exports
          && Map.isEmpty ic.scripts.sites
          && Map.isEmpty ic.scripts.comments
          && Map.isEmpty ic.scripts.correlations
          && Map.isEmpty ic.inference
  afterA0 <- case mbIndep of
        Just ic
          | isCleanIndep ic
          , A.all (\k -> (not (Map.member k rawAfterA.graph) || not (surfaceChanged rawAfterA.graph ic.graph k))
              && not (Map.member k rawAfterA.scripts.targets)
              && not (Map.member ("@augmentation#" <> k) rawAfterA.registry)) indepOverlapKeys -> do
            tracePhase ("indep-phase-b MERGED (" <> show (A.length indepOverlapKeys) <> ")")
            Tuple g' s' <- parBoth
              (delayEffect \_ -> Map.union rawAfterA.graph ic.graph)
              (delayEffect \_ -> Map.union rawAfterA.shared ic.shared)
            pure (rawAfterA { graph = g', shared = s' })
        Just ic -> do
          let ovl = A.length (A.filter (\k -> Map.member k rawAfterA.graph) indepOverlapKeys)
              aug = A.length (A.filter (\k -> Map.member ("@augmentation#" <> k) rawAfterA.registry) indepOverlapKeys)
              tgt = A.length (A.filter (\k -> Map.member k rawAfterA.scripts.targets) indepOverlapKeys)
          tracePhase ("indep-phase-b DROPPED (clean=" <> show (isCleanIndep ic) <> ",sz=" <> show (Map.size ic.graph) <> "/" <> show (A.length indepOverlapKeys) <> ",ovf=" <> show ic.deltaOverflow <> ",def=" <> show (Set.size ic.deferred) <> ",cyc=" <> show (Set.size ic.cycles) <> ",inf=" <> show (Map.size ic.inference) <> ",ovl=" <> show ovl <> ",aug=" <> show aug <> ",tgt=" <> show tgt <> ")")
          pure rawAfterA
        Nothing -> pure rawAfterA
  let afterA = case bgRes.updatedParsed of
        Just up -> afterA0 { parsedArr = up }
        Nothing -> afterA0
  -- Phase B + C: Process remaining external declaration modules and eligible
  -- non-contributor project root files together in one unified bottom-up DAG so
  -- root files launch immediately once their own dependencies resolve, overlapping
  -- root checking with unrelated external declarations.
  let readyA = withAmbientVals afterA
      canScheduleRoots0 = useSchedule && A.length files >= 2
        && Set.isEmpty readyA.deferred && Map.isEmpty readyA.invalidated && Set.isEmpty readyA.cycles
  let dedupKeys ks =
        let step acc k = if Set.member k acc.seen then acc else { seen: Set.insert k acc.seen, rev: List.Cons k acc.rev }
        in A.fromFoldable (List.reverse (A.foldl step { seen: Set.empty, rev: List.Nil } ks).rev)
      resolveRootKeys lkp =
        if useDemand then pure (dedupKeys rootKeys)
        else do
          let keyOfFile acc file = do
                path <- Lookup.canonical lkp file
                key <- Lookup.moduleId lkp path
                pure (if Set.member key acc.seen then acc else { seen: Set.insert key acc.seen, rev: List.Cons key acc.rev })
          info <- foldEffect keyOfFile { seen: Set.empty, rev: List.Nil } files
          pure (A.fromFoldable (List.reverse info.rev))
  preRootPlan <- if not canScheduleRoots0 then pure Nothing else do
        rootKeysUniqC <- resolveRootKeys readyA.lookup
        let rootNodes = A.mapMaybe lookupNode rootKeysUniqC
            isRootContrib n = n.contributor || Map.member n.key readyA.scripts.targets
            noNonScriptGlobals = A.all (\m -> m.isScript || not (isRootContrib m) || (not m.hasGlobalBlock && A.null m.umdNames)) rootNodes
            isHoistableDeclContrib n = isRootContrib n && A.null n.deps
              && not (Map.member n.key readyA.scripts.targets)
              && (n.declaration || (noNonScriptGlobals && n.isScript))
            isTrailingAugContrib n = isRootContrib n && not n.isScript
              && not n.hasGlobalBlock && A.null n.umdNames
              && not (Map.member n.key readyA.scripts.targets)
              && (not (A.null n.augTargets) || not (A.null n.ambientNames))
            declContribs = A.filter (\n -> isHoistableDeclContrib n && not (Map.member n.key readyA.graph)) rootNodes
            remaining0 = A.filter (not <<< isHoistableDeclContrib) rootNodes
            contribSplit = A.partition isRootContrib remaining0
            tailSplit = A.partition isTrailingAugContrib contribSplit.yes
            trailingAugKeys0 = Set.fromFoldable (map _.key tailSplit.yes)
            restNodes = contribSplit.no
            restDepOnTrailing = not (Set.isEmpty trailingAugKeys0)
              && A.any (\n -> A.any (\d -> Set.member d trailingAugKeys0) (planDepsOf n.key)) restNodes
            trailingAugKeys = if restDepOnTrailing then Set.empty else trailingAugKeys0
            postContribs = if restDepOnTrailing then contribSplit.yes else tailSplit.no
            allEligible = A.length rootNodes == A.length rootKeysUniqC
              && A.length restNodes >= 2
              && A.all (not <<< isRootContrib) restNodes
        pure (if allEligible then Just { preContribs: declContribs, postContribs, isPureAugContrib: isTrailingAugContrib, restNodes, trailingAugKeys, isRootContrib } else Nothing)
  let preLeadContribs = case preRootPlan of
        Just rp -> rp.preContribs
        _ -> []
      postLeadContribs = case preRootPlan of
        Just rp -> rp.postContribs
        _ -> []
  afterPreLead <- if A.null preLeadContribs then pure readyA else do
        let flushReopenedFor nodes c =
              let slots = Set.fromFoldable (A.concatMap _.ambientNames nodes)
                  upd = Ambient.reopenedDefinitionsForSlots slots c.registry
                  retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
              in if A.null upd then c else c { shared = A.foldl retain c.shared upd }
            loadLeadNodes curr nodes =
              if A.length nodes >= 4 && A.all _.declaration nodes then do
                parRes <- loadGlobalsParallel Nothing lookupNode (\_ _ -> false) mayContainAny edgeKeptInAmbient opts (curr { batchAmbient = true }) nodes
                case parRes of
                  Just pg -> pure { cache: pg.cache { batchAmbient = curr.batchAmbient }, sharedNames: (Set.toUnfoldable pg.sharedKeys :: Array String), ownerPublic: pg.ownerPublic, usedPar: true }
                  Nothing -> do
                    raw <- loadKeys (curr { trackDelta = true, sharedDelta = List.Nil, batchAmbient = true }) (map _.key nodes)
                    let flushed = flushReopenedFor nodes (raw { batchAmbient = curr.batchAmbient })
                    pure { cache: flushed { trackDelta = curr.trackDelta, sharedDelta = curr.sharedDelta }, sharedNames: map (\(Tuple nm _) -> nm) (A.fromFoldable flushed.sharedDelta), ownerPublic: Map.empty, usedPar: false }
              else do
                raw <- loadKeys (curr { trackDelta = true, sharedDelta = List.Nil, batchAmbient = true }) (map _.key nodes)
                let flushed = flushReopenedFor nodes (raw { batchAmbient = curr.batchAmbient })
                pure { cache: flushed { trackDelta = curr.trackDelta, sharedDelta = curr.sharedDelta }, sharedNames: map (\(Tuple nm _) -> nm) (A.fromFoldable flushed.sharedDelta), ownerPublic: Map.empty, usedPar: false }
        initLoaded <-
          if opts.skipLibCheck && A.length preLeadContribs >= 4 && A.all _.declaration preLeadContribs then do
            -- When many pure ambient `.d.ts` files reopen the same slot (e.g. a
            -- base declaration plus many augmentation files), load the heaviest
            -- declaration for each heavily-shared slot first so the parallel batch
            -- resolves against the base module on pass 1 instead of triggering
            -- a full multi-pass rebind.
            let slotCounts = A.foldl (\m n -> A.foldl (\m2 s -> Map.insertWith (+) s 1 m2) m n.ambientNames) Map.empty preLeadContribs
                sharedSlots = foldlWithIndex (\s acc cnt -> if cnt >= 4 then Set.insert s acc else acc) Set.empty slotCounts
                nodeWeight n = case lookupParsed n.key of
                  Just (Source tree) -> S.count (stream tree.rest)
                  Just (LazyDecl s _) -> S.count s
                  Just (LazyAmbient amb) -> S.count amb.stream
                  _ -> 0
                bestPerSlot =
                  if Set.isEmpty sharedSlots then Map.empty
                  else A.foldl (\m n ->
                    let w = nodeWeight n
                    in A.foldl (\m2 s ->
                      if not (Set.member s sharedSlots) then m2
                      else case Map.lookup s m2 of
                        Just prev | prev.w >= w -> m2
                        _ -> Map.insert s { key: n.key, w } m2) m n.ambientNames) Map.empty preLeadContribs
                baseKeys = Set.fromFoldable (map _.key (A.fromFoldable (Map.values bestPerSlot) :: Array { key :: String, w :: Int }))
                splitBase = A.partition (\n -> Set.member n.key baseKeys) preLeadContribs
            if A.null splitBase.yes || A.null splitBase.no then do
              r <- loadLeadNodes readyA preLeadContribs
              pure { cache: r.cache, sharedNames: r.sharedNames, usedPar: r.usedPar, splitInfo: Nothing }
            else do
              baseRes <- loadLeadNodes readyA splitBase.yes
              restRes <- loadLeadNodes (withAmbientVals baseRes.cache) splitBase.no
              pure { cache: restRes.cache, sharedNames: baseRes.sharedNames <> restRes.sharedNames, usedPar: restRes.usedPar
                   , splitInfo: Just { baseCache: baseRes.cache, baseKeys, restUsedPar: restRes.usedPar, restOwnerPublic: restRes.ownerPublic, restSharedNames: restRes.sharedNames } }
          else do
            raw <- loadKeys (readyA { trackDelta = true, sharedDelta = List.Nil, batchAmbient = true }) (map _.key preLeadContribs)
            let flushed = flushReopenedFor preLeadContribs (raw { batchAmbient = readyA.batchAmbient })
            pure { cache: flushed { trackDelta = readyA.trackDelta, sharedDelta = readyA.sharedDelta }, sharedNames: map (\(Tuple nm _) -> nm) (A.fromFoldable flushed.sharedDelta), usedPar: false, splitInfo: Nothing }
        tracePhase ("afterPreLead loadedRaw (" <> show (A.length preLeadContribs) <> ",par=" <> show initLoaded.usedPar <> ")")
        let loaded = initLoaded.cache
            leadKeys = map _.key preLeadContribs
            leadKeySet = Set.fromFoldable leadKeys
            totalFrags fr = foldl (\acc m -> acc + Map.size m) 0 fr
            sharedDeltaNames = initLoaded.sharedNames
            valueOnlyGlobals = A.null sharedDeltaNames
            touchedExistingShared = A.any (\nm -> Map.member nm readyA.shared) sharedDeltaNames
            leadClean = Set.isEmpty loaded.cycles
              && Map.size loaded.registry == Map.size readyA.registry
              && Map.size loaded.umd == Map.size readyA.umd
              && Map.size loaded.scripts.members == Map.size readyA.scripts.members
              && Map.size loaded.scripts.targets == Map.size readyA.scripts.targets
              && Map.size loaded.scripts.exports == Map.size readyA.scripts.exports
              && totalFrags loaded.fragments == totalFrags readyA.fragments
              && not touchedExistingShared
              && Set.subset loaded.deferred leadKeySet
            newGlobalNames =
              let ambAdded = A.concatMap (\k -> case Map.lookup k readyA.ambient, Map.lookup k loaded.ambient of
                    Nothing, Just bs -> map _.name bs
                    _, _ -> []) leadKeys
              in A.nub (ambAdded <> sharedDeltaNames)
            mentionsNew k = not (A.null newGlobalNames) &&
              let declFile = case lookupNode k of
                    Just n -> n.declaration
                    Nothing -> false
                  streamHits s = S.count s > 0 && S.containsAny s newGlobalNames
                    && (not (declFile && valueOnlyGlobals) || S.containsAny s ["typeof"])
              in case lookupParsed k of
                   Just (Source tree) -> streamHits (stream tree.rest)
                   Just (LazyDecl s _) -> streamHits s
                   Just (LazyAmbient amb) -> streamHits amb.stream
                   _ -> true
            priorKeys = (Set.toUnfoldable (Map.keys readyA.graph) :: Array String)
            noPriorImpact = leadClean
              && (A.length leadKeys <= 1 || not (A.any mentionsNew leadKeys))
              && not (A.any mentionsNew priorKeys)
        if noPriorImpact then
          pure (withAmbientVals (loaded { deferred = readyA.deferred, invalidated = readyA.invalidated }))
        else do
          let rebindSet0 = Set.union loaded.deferred (Map.keys loaded.invalidated)
              allDeclPreLead = Set.isEmpty loaded.cycles
                && not (Set.isEmpty rebindSet0)
                && A.all _.declaration preLeadContribs
                && all (\k -> CU.take 1 k == "d") rebindSet0
          if not allDeclPreLead then
            pure (withAmbientVals loaded)
          else do
            let keyOfRouteId s =
                  let rest = if CU.take 1 s == "#" then CU.drop 1 s else s
                  in case CU.indexOf (Pattern "#") rest of
                       Just idx -> CU.take idx rest
                       Nothing -> rest
                addRouteKeys :: forall v. Set.Set String -> Map.Map String v -> Set.Set String
                addRouteKeys s m = foldlWithIndex (\k acc _ -> Set.insert (keyOfRouteId k) acc) s m
                computeImpacted prev next candKeys graphCheckKeys checkSlotDiff mbSharedCand = do
                  let surfOf key = case Map.lookup key next.graph of
                        Just { info: Checked value _ } -> Just value
                        _ -> Nothing
                      rts = if Map.isEmpty next.registry then next.routes
                            else Ambient.route surfOf next.registry
                      sh = if Map.isEmpty rts.links then next.shared
                           else Map.union rts.links next.shared
                      routeSeeds = addRouteKeys (addRouteKeys (addRouteKeys Set.empty rts.additions) rts.enums) rts.conflicts
                      routeAffected = if Set.isEmpty routeSeeds then Set.empty
                                      else affectedByAugmentation next Set.empty routeSeeds Nothing
                      changedAmbNames = foldlWithIndex (\k acc ys -> case Map.lookup k prev.ambient of
                        Just xs | sameBindings xs ys -> acc
                        _ -> A.foldl (\s b -> Set.insert (searchTokenFor b.name) s) acc ys) Set.empty next.ambient
                      changedSharedNames = case mbSharedCand of
                        Just cands ->
                          let candSet = Set.fromFoldable cands
                              allCands = Set.union candSet (Map.keys rts.links)
                          in foldl (\acc nm -> case Map.lookup nm sh of
                               Just d2 -> case Map.lookup nm prev.shared of
                                 Just d1 | sameDef d1 d2 -> acc
                                 _ -> if isPublicGlobalName nm then Set.insert (searchTokenFor nm) acc else acc
                               Nothing -> acc) changedAmbNames (Set.toUnfoldable allCands :: Array String)
                        Nothing -> foldlWithIndex (\nm acc d2 -> case Map.lookup nm prev.shared of
                          Just d1 | sameDef d1 d2 -> acc
                          _ -> if isPublicGlobalName nm then Set.insert (searchTokenFor nm) acc else acc) changedAmbNames next.shared
                      changedFragNames = foldlWithIndex (\nm acc fr2 -> case Map.lookup nm prev.fragments of
                        Just fr1 | Map.size fr1 == Map.size fr2 -> acc
                        _ -> Set.insert (searchTokenFor nm) acc) changedSharedNames next.fragments
                      changedUmdNames = foldlWithIndex (\nm acc _ ->
                        if Map.member nm prev.umd then acc else Set.insert (searchTokenFor nm) acc) changedFragNames next.umd
                      changedScriptNames = foldlWithIndex (\nm acc _ ->
                        if Map.member nm prev.scripts.members then acc else Set.insert (searchTokenFor nm) acc) changedUmdNames next.scripts.members
                      changedTokens = (Set.toUnfoldable changedScriptNames :: Array String)
                      slotDiffInit = foldlWithIndex (\slot acc vs2 -> case Map.lookup slot prev.registry of
                        Just vs1 | Map.size vs1 == Map.size vs2 ->
                          if checkSlotDiff then acc { check = List.Cons slot acc.check } else acc
                        _ -> acc { known = Set.insert slot acc.known }) { known: Set.empty, check: List.Nil } next.registry
                      slotCheckArr = A.fromFoldable slotDiffInit.check
                      parFilterKeys pred ks =
                        let n = A.length ks
                        in if n < 32 then pure (A.filter pred ks)
                           else do
                             let stride = max 16 ((n + 15) / 16)
                                 mkChunks i acc
                                   | i >= n = A.fromFoldable (List.reverse acc)
                                   | otherwise = mkChunks (i + stride) (List.Cons (A.slice i (min n (i + stride)) ks) acc)
                             map A.concat (parTraverse (\ch -> pure (A.filter pred ch)) (mkChunks 0 List.Nil))
                  checkedSlots <- parFilterKeys (slotChanged prev.registry next.registry) slotCheckArr
                  let changedSlotSet = A.foldl (flip Set.insert) slotDiffInit.known checkedSlots
                  changedGraphArr <- if not checkSlotDiff then pure []
                                     else parFilterKeys (surfaceChanged prev.graph next.graph) graphCheckKeys
                  let changedGraphKeys = Set.fromFoldable changedGraphArr
                      isImp k =
                        Set.member k next.deferred
                          || Map.member k next.invalidated
                          || Set.member k routeAffected
                          || (Map.member k next.scripts.targets && not (Map.member k prev.scripts.targets))
                          || (Map.member k next.scripts.exports && not (Map.member k prev.scripts.exports))
                          || (not (Set.isEmpty changedGraphKeys) && A.any (\d -> Set.member d changedGraphKeys) (planDepsOf k))
                          || (not (Set.isEmpty changedSlotSet) && case lookupNode k of
                                Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec changedSlotSet) n.edges
                                  || A.any (\nm -> Set.member nm changedSlotSet) n.ambientNames
                                Nothing -> true)
                          || (not (A.null changedTokens) && case lookupParsed k of
                                Just (Source tree) ->
                                  let s = stream tree.rest
                                  in S.count s > 0 && S.containsAny s changedTokens
                                Just (LazyDecl s _) -> S.count s > 0 && S.containsAny s changedTokens
                                Just (LazyAmbient amb) -> S.count amb.stream > 0 && S.containsAny amb.stream changedTokens
                                _ -> true)
                  impHit <- parFilterKeys isImp candKeys
                  let impSet = Set.fromFoldable impHit
                      impOrdered = A.filter (\k -> Set.member k impSet) discOrder
                  pure { routes: rts, shared: sh, impacted: impOrdered, routeAffected }
            pass1Plan <- computeImpacted readyA loaded priorKeys [] false (Just initLoaded.sharedNames)
            let impactedPriorOrdered = pass1Plan.impacted
                impactedPriorSet = Set.fromFoldable impactedPriorOrdered
                parFilterLead pred ks =
                  let n = A.length ks
                  in if n < 32 then pure (A.filter pred ks)
                     else do
                       let stride = max 16 ((n + 15) / 16)
                           mkChunks i acc
                             | i >= n = A.fromFoldable (List.reverse acc)
                             | otherwise = mkChunks (i + stride) (List.Cons (A.slice i (min n (i + stride)) ks) acc)
                       map A.concat (parTraverse (\ch -> pure (A.filter pred ch)) (mkChunks 0 List.Nil))
            leadPass1 <- case initLoaded.splitInfo of
              Just si | si.restUsedPar -> do
                let recTok tokOwner tok m = case Map.lookup tok m of
                      Nothing -> Map.insert tok (Just tokOwner) m
                      Just (Just prev) | prev == tokOwner -> m
                      _ -> Map.insert tok Nothing m
                    recAny tok m = Map.insert tok Nothing m
                    regOwners = foldlWithIndex (\slot acc vars2 ->
                      let vars1 = fromMaybe Map.empty (Map.lookup slot si.baseCache.registry)
                      in foldlWithIndex (\vid acc2 v2 ->
                        let isNew = case Map.lookup vid vars1 of
                              Nothing -> true
                              Just v1 -> v1.sequence /= v2.sequence || A.length v1.original.public /= A.length v2.original.public
                        in if not isNew then acc2
                           else
                             let regOwner = keyOfRouteId vid
                                 a1 = A.foldl (\m b -> recTok regOwner (searchTokenFor b.name) m) acc2 v2.original.public
                             in A.foldl (\m b -> recTok regOwner (searchTokenFor b.name) m) a1 v2.original.definitions) acc vars2) Map.empty loaded.registry
                    ambOwners = foldlWithIndex (\k acc bs -> case Map.lookup k si.baseCache.ambient of
                      Just prev | sameBindings prev bs -> acc
                      _ -> A.foldl (\m b -> recTok k (searchTokenFor b.name) m) acc bs) regOwners loaded.ambient
                    pubOwners = foldlWithIndex (\pubOwner acc pset ->
                      foldl (\m tok -> recTok pubOwner tok m) acc pset) ambOwners si.restOwnerPublic
                    allOwners = A.foldl (\m nm ->
                      if not (isPublicGlobalName nm) then m
                      else let tok = searchTokenFor nm in if Map.member tok m then m else recAny tok m) pubOwners si.restSharedNames
                    allRestTokens = (Set.toUnfoldable (Map.keys allOwners) :: Array String)
                    newRestSlots = foldlWithIndex (\slot s _ ->
                      if Map.member slot si.baseCache.registry then s else Set.insert slot s) Set.empty loaded.registry
                    needsLead k
                      | Set.member k pass1Plan.routeAffected = true
                      | Map.member k loaded.invalidated = true
                      | A.any (\d -> Set.member d impactedPriorSet || Set.member d leadKeySet) (planDepsOf k) = true
                      | not (Set.isEmpty newRestSlots) && (case lookupNode k of
                          Just n -> A.any (\e -> e.target == Nothing && Set.member e.spec newRestSlots) n.edges
                            || A.any (\nm -> Set.member nm newRestSlots) n.ambientNames
                          Nothing -> true) = true
                      | A.null allRestTokens = false
                      | otherwise =
                          let otherToks = A.filter (\tok -> Map.lookup tok allOwners /= Just (Just k)) allRestTokens
                          in if A.null otherToks then false
                             else case lookupParsed k of
                               Just (Source tree) -> let s = stream tree.rest in S.count s > 0 && S.containsAny s otherToks
                               Just (LazyDecl s _) -> S.count s > 0 && S.containsAny s otherToks
                               Just (LazyAmbient amb) -> S.count amb.stream > 0 && S.containsAny amb.stream otherToks
                               _ -> true
                parFilterLead needsLead leadKeys
              _ -> pure leadKeys
            let rebindKeys = impactedPriorOrdered <> leadPass1
                runRebindPass curr rts sh priorPass leadPass = do
                  let leadNeeded = A.foldl (\acc k ->
                        A.foldl (\s d -> if Set.member d leadKeySet then Set.insert d s else s) acc (planDepsOf k)) Set.empty priorPass
                      preLeadDeps = if Set.isEmpty leadNeeded then [] else A.filter (\k -> Set.member k leadNeeded) leadPass
                      restLeadKeys = if Set.isEmpty leadNeeded then leadPass else A.filter (\k -> not (Set.member k leadNeeded)) leadPass
                      restLeadNodes = A.mapMaybe lookupNode restLeadKeys
                      pruned = A.foldl (flip Map.delete) curr.graph (priorPass <> leadPass)
                      startR = (withAmbientVals curr)
                        { graph = pruned, seed = curr.graph, deferred = Set.empty, invalidated = Map.empty
                        , routes = rts, shared = sh, batchAmbient = true }
                  afterPreLeadDeps <- if A.null preLeadDeps then pure startR else loadKeys startR preLeadDeps
                  afterPriorR <- traceSpan ("preLead-prior(" <> show (A.length priorPass) <> ")") (runDeclSubset afterPreLeadDeps priorPass)
                  preludeR <- if (A.null opts.typePackages && A.null libFiles) || A.null priorPass
                              then pure afterPriorR
                              else loadPrelude afterPriorR
                  resR <- traceSpan ("preLead-rest(" <> show (A.length restLeadKeys) <> ")") (
                    if A.length restLeadNodes == A.length restLeadKeys && A.length restLeadNodes >= 4 && A.all _.declaration restLeadNodes
                    then map _.cache (loadLeadNodes preludeR restLeadNodes)
                    else map (\r -> flushReopenedFor restLeadNodes (r { batchAmbient = curr.batchAmbient })) (loadKeys preludeR restLeadKeys))
                  pure (resR { batchAmbient = curr.batchAmbient })
            pass1 <- runRebindPass loaded pass1Plan.routes pass1Plan.shared impactedPriorOrdered leadPass1
            let changed1 = Set.isEmpty pass1.cycles
                  && (Map.size pass1.registry /= Map.size loaded.registry
                      || A.any (\k -> surfaceChanged loaded.graph pass1.graph k) rebindKeys)
            passFinal <- if not changed1 then pure pass1 else do
              pass2All <- computeImpacted loaded pass1 (priorKeys <> leadKeys) rebindKeys true Nothing
              let pass2Split = A.partition (\k -> Set.member k leadKeySet) pass2All.impacted
              runRebindPass pass1 pass2All.routes pass2All.shared pass2Split.no pass2Split.yes
            let converged = Set.isEmpty passFinal.deferred && Map.isEmpty passFinal.invalidated && Set.isEmpty passFinal.cycles
            tracePhase ("afterPreLead rebind (prior=" <> show (A.length impactedPriorOrdered) <> "/" <> show (A.length priorKeys) <> ",lead=" <> show (A.length leadPass1) <> "/" <> show (A.length leadKeys) <> ",pass2=" <> show changed1 <> ",ok=" <> show converged <> ")")
            pure (withAmbientVals (if converged then passFinal { seed = Map.empty } else loaded))
  let rebindPost label curr0 =
        let rebindSet = Set.union curr0.cycles (Set.union curr0.deferred (Map.keys curr0.invalidated))
        in if Set.size curr0.cycles <= 32
              && not (Set.isEmpty rebindSet)
              && Set.size rebindSet <= 1024 then do
          let rebindKeys = A.filter (\k -> Set.member k rebindSet && Map.member k curr0.graph) discOrder
              runLeadRebind curr subset = do
                let surfOf key = case Map.lookup key curr.graph of
                      Just { info: Checked value _ } -> Just value
                      _ -> Nothing
                    routes' = if Map.isEmpty curr.registry then curr.routes
                              else Ambient.route surfOf curr.registry
                    shared' = if Map.isEmpty routes'.links then curr.shared
                              else Map.union routes'.links curr.shared
                    pruned = A.foldl (flip Map.delete) curr.graph subset
                    cleaned = (withAmbientVals curr)
                      { graph = pruned, seed = curr.graph, deferred = Set.empty, invalidated = Map.empty
                      , cycles = Set.empty, inference = Map.empty, routes = routes', shared = shared' }
                if A.length subset >= 4
                  then runDeclSubset cleaned subset
                  else loadKeys cleaned subset
          pass1 <- traceSpan (label <> "-p1(" <> show (A.length rebindKeys) <> ")") (runLeadRebind curr0 rebindKeys)
          let changedKeys1 = A.filter (\k -> surfaceChanged curr0.graph pass1.graph k) rebindKeys
              changed1 = Set.isEmpty pass1.cycles && not (A.null changedKeys1)
              p2Keys =
                if not changed1 then []
                else
                  let chgSet = Set.fromFoldable changedKeys1
                      anyContribChg = A.any (\k -> case lookupNode k of
                        Just n -> n.contributor || n.isScript
                        Nothing -> true) changedKeys1
                      touchedRegSlots = A.foldl (\s k -> case lookupNode k of
                        Just n ->
                          let s1 = A.foldl (flip Set.insert) s n.ambientNames
                          in A.foldl (\s2 t -> Set.insert ("@augmentation#" <> t) s2) s1 n.augTargets
                        Nothing -> s) Set.empty rebindKeys
                      regChanged = Map.size pass1.registry /= Map.size curr0.registry
                        || any (\slot -> slotChanged curr0.registry pass1.registry slot) (Set.toUnfoldable touchedRegSlots :: Array String)
                  in if anyContribChg || regChanged || not (Map.isEmpty pass1.invalidated)
                     then rebindKeys
                     else
                       let seed2 = A.filter (\k ->
                             Set.member k pass1.deferred
                               || A.any (\d -> Set.member d chgSet) (planDepsOf k)) rebindKeys
                           close2 curSet =
                             let next = A.foldl (\s k ->
                                   if not (Set.member k s) && A.any (\d -> Set.member d s) (planDepsOf k)
                                   then Set.insert k s else s) curSet rebindKeys
                             in if Set.size next == Set.size curSet then curSet else close2 next
                           imp2 = close2 (Set.fromFoldable seed2)
                       in A.filter (\k -> Set.member k imp2) rebindKeys
          passFinal <- if A.null p2Keys then pure pass1 else traceSpan (label <> "-p2(" <> show (A.length p2Keys) <> "/" <> show (A.length rebindKeys) <> ")") (runLeadRebind pass1 p2Keys)
          let ok = Set.isEmpty passFinal.deferred && Map.isEmpty passFinal.invalidated && Set.isEmpty passFinal.cycles
          tracePhase (label <> " rebind (keys=" <> show (A.length rebindKeys) <> ",pass2=" <> show changed1 <> ",ok=" <> show ok <> ")")
          pure (withAmbientVals (if ok then passFinal { seed = Map.empty } else curr0))
        else pure curr0
      canTryUnified0 = useSchedule && A.length files >= 2 && Set.isEmpty afterPreLead.deferred && Map.isEmpty afterPreLead.invalidated && Set.isEmpty afterPreLead.cycles
  -- When a project root file contains self-contained `declare module` augmentations
  -- that depend only on already-loaded or external declaration modules (plus optional
  -- local type aliases/interfaces), pre-publish those augmentations and rebind their
  -- affected external targets before Phase B+C so the root file itself can join the
  -- unified parallel DAG without forcing a two-stage Phase C1 split.
  preAugResult <- case preRootPlan of
    Just rp | canTryUnified0 && not (A.null postLeadContribs) -> do
      let extDeclSet = Set.fromFoldable extDecls
          isReadyOrExtDep curr tk =
            Map.member tk curr.graph
              || (Set.member tk extDeclSet && not (Set.member tk curr.skipRef) && case lookupNode tk of
                    Just dep -> not dep.contributor && not dep.isScript
                    Nothing -> false)
          closeExtDeps curr seeds =
            let go List.Nil seen = Just seen
                go (List.Cons k qs) seen =
                  if Map.member k curr.graph then go qs seen
                  else if not (isReadyOrExtDep curr k) then Nothing
                  else
                    let ds = A.filter (\d -> not (Map.member d curr.graph) && not (Set.member d seen)) (planDepsOf k)
                        seen' = A.foldl (flip Set.insert) seen ds
                        qs' = A.foldl (flip List.Cons) qs ds
                    in go qs' seen'
                unloaded = A.filter (\k -> not (Map.member k curr.graph)) seeds
            in go (List.fromFoldable unloaded) (Set.fromFoldable unloaded)
          analyzePureAug curr n
            | not (rp.isPureAugContrib n) || n.isScript || n.declaration || n.external || not n.cleanSyntax = Nothing
            | otherwise = case lookupParsed n.key of
                Just (Source tree) ->
                  let s = stream tree.rest
                      h = history tree.rest
                      qualified = h.cold.retryEnums || h.problem.code /= 0
                      spaces = Ambient.blocks h.namespaces
                      cleanExt (Namespace blk) =
                        List.null (Ambient.blocks blk.children).external
                          && not (contains (Pattern "*") (CU.drop 8 blk.name))
                          && blk.open >= 0 && blk.last >= blk.open
                  in if qualified || List.null spaces.external || not (all cleanExt spaces.external) then Nothing
                     else
                       let allDeps = List.reverse h.imports
                           ownDeps = List.filter (\d -> not (any (flip Ambient.inside d) spaces.external)) allDeps
                           localNsNames = Set.fromFoldable (map (\(Namespace ns) -> ns.name) (A.fromFoldable spaces.local))
                           stmtMap = A.foldl (\m st -> case Demand.stmtDeclName st of
                             Just nm -> Map.insertWith (<>) nm [st] m
                             Nothing -> m) Map.empty tree.node
                           isAliasStmt = case _ of
                             Alias _ _ _ _ _ -> true
                             _ -> false
                           initNames = Demand.collectAstTokens [] spaces.external
                           closeLocal seen List.Nil = Just seen
                           closeLocal seen (List.Cons nm qs)
                             | Set.member nm localNsNames = Nothing
                             | otherwise = case Map.lookup nm stmtMap of
                                 Nothing -> closeLocal seen qs
                                 Just stmts ->
                                   if not (A.all isAliasStmt stmts) then Nothing
                                   else
                                     let more = Demand.collectAstTokens stmts List.Nil
                                         fresh = A.filter (\x -> not (Set.member x seen)) (Set.toUnfoldable more :: Array String)
                                         seen' = A.foldl (flip Set.insert) seen fresh
                                         qs' = A.foldl (flip List.Cons) qs fresh
                                     in closeLocal seen' qs'
                       in case closeLocal initNames (List.fromFoldable initNames) of
                            Nothing -> Nothing
                            Just closedNames ->
                              let neededStmts = A.filter (\st -> case Demand.stmtDeclName st of
                                    Just nm -> Set.member nm closedNames
                                    Nothing -> false) tree.node
                                  neededOwnDeps = List.filter (\d -> A.any (\sp -> Set.member sp.local closedNames) d.names) ownDeps
                                  insideDeps = List.filter (\d -> any (flip Ambient.inside d) spaces.external) allDeps
                                  depEdgeByAt = A.foldl (\m e -> Map.insert e.depAt e m) Map.empty n.edges
                                  checkDepEdge d = case Map.lookup d.at depEdgeByAt of
                                    Nothing -> Nothing
                                    Just e -> case e.target of
                                      Just tk -> if isReadyOrExtDep curr tk then Just [tk] else Nothing
                                      Nothing -> if Map.member e.spec curr.registry || isJust (Ambient.lookup e.spec [] curr.registry)
                                                 then Just [] else Nothing
                                  collectDepTargets depsList =
                                    foldl (\acc d -> case acc, checkDepEdge d of
                                      Just ts, Just more -> Just (ts <> more)
                                      _, _ -> Nothing) (Just []) depsList
                              in case collectDepTargets (neededOwnDeps <> insideDeps) of
                                   Nothing -> Nothing
                                   Just depTargets ->
                                     if not (A.all (isReadyOrExtDep curr) n.augTargets) then Nothing
                                     else case closeExtDeps curr (depTargets <> n.augTargets) of
                                       Nothing -> Nothing
                                       Just extSet -> Just { node: n, tree, s, spaces, allDeps, neededOwnDeps, neededStmts, extSet }
                _ -> Nothing
          classified = map (\n -> Tuple n (analyzePureAug afterPreLead n)) postLeadContribs
          hoisted = A.mapMaybe (\(Tuple _ mc) -> mc) classified
          remainingPost = A.mapMaybe (\(Tuple n mc) -> case mc of
            Nothing -> Just n
            Just _ -> Nothing) classified
      if A.null hoisted then
        pure { cache: afterPreLead, rp, postContribs: postLeadContribs }
      else do
        let allExtNeedSet = A.foldl (\s c -> Set.union s c.extSet) Set.empty hoisted
            extNeedKeys = A.filter (\k -> Set.member k allExtNeedSet && not (Map.member k afterPreLead.graph)) discOrder
        afterExtDeps <- if A.null extNeedKeys then pure afterPreLead
                        else traceSpan ("preAug-ext(" <> show (A.length extNeedKeys) <> ")") (runDeclSubset afterPreLead extNeedKeys)
        if not (Set.isEmpty afterExtDeps.deferred) || not (Map.isEmpty afterExtDeps.invalidated) || not (Set.isEmpty afterExtDeps.cycles) then
          pure { cache: afterPreLead, rp, postContribs: postLeadContribs }
        else do
          let publishOne curr cand = do
                let n = cand.node
                    fileEdges = n.edgeLookup
                    ancestors = [n.key]
                mode <- case n.fileMode of
                  Just m -> pure m
                  Nothing -> fileMode curr.lookup opts.moduleKind n.path
                imported <- collectImports (dependency fileEdges (const Nothing) opts false false ancestors n.file cand.s mode) curr [] cand.neededOwnDeps
                let localTypes =
                      if A.null cand.neededStmts then []
                      else (Namespaces.checkWithGlobals "" Map.empty Map.empty
                              { kinds: Map.empty, hasRuntimeClass: false, correlations: Map.empty, seed: Nothing } Map.empty
                              Forward imported.cache.shared (history cand.tree.rest).cold.queries
                              (checkFlags opts) imported.bindings cand.neededStmts List.Nil).bindings
                pub <- foldM (publishAmbient fileEdges opts false FileAugmentation ancestors n.file n.key cand.s mode cand.tree.rest cand.allDeps localTypes) imported cand.spaces.external
                pure (pub.cache { deferred = Set.delete n.key pub.cache.deferred, prePublishedAugs = Set.insert n.key pub.cache.prePublishedAugs })
          afterPub <- foldEffect publishOne (withAmbientVals afterExtDeps) hoisted
          let pendAll = Set.union afterPub.deferred (Map.keys afterPub.invalidated)
              allPendLoaded = all (\k -> Map.member k afterPub.graph) pendAll
          if not allPendLoaded || not (Set.isEmpty afterPub.cycles) then
            pure { cache: afterPreLead, rp, postContribs: postLeadContribs }
          else do
            afterRebind <- rebindPost "preAug" (withAmbientVals afterPub)
            let ok = Set.isEmpty afterRebind.deferred && Map.isEmpty afterRebind.invalidated && Set.isEmpty afterRebind.cycles
            if not ok then
              pure { cache: afterPreLead, rp, postContribs: postLeadContribs }
            else do
              tracePhase ("preAug hoisted (" <> show (A.length hoisted) <> "/" <> show (A.length postLeadContribs) <> ",ext=" <> show (A.length extNeedKeys) <> ")")
              let rp' = rp { restNodes = rp.restNodes <> map _.node hoisted, postContribs = remainingPost }
              pure { cache: afterRebind, rp: rp', postContribs: remainingPost }
    Just rp -> pure { cache: afterPreLead, rp, postContribs: postLeadContribs }
    Nothing -> pure { cache: afterPreLead, rp: { preContribs: [], postContribs: [], isPureAugContrib: const false, restNodes: [], trailingAugKeys: Set.empty, isRootContrib: const false }, postContribs: postLeadContribs }
  let afterPreAug = preAugResult.cache
      preRootPlan' = case preRootPlan of
        Just _ -> Just preAugResult.rp
        Nothing -> Nothing
      postLeadContribs' = preAugResult.postContribs
      pendingExt = if A.null extDecls then [] else A.filter (\k -> not (Map.member k afterPreAug.graph) && not (Set.member k afterPreAug.skipRef)) extDecls
      canTryUnified = useSchedule && A.length files >= 2 && Set.isEmpty afterPreAug.deferred && Map.isEmpty afterPreAug.invalidated && Set.isEmpty afterPreAug.cycles
  let mkDone cache = pure { meta: { files, hadEarly, libFiles, dagEnv, runPlan: Nothing }, cache }
      mkRun evictFinal mbPreDagPlan keyIdx sccs cache =
        pure { meta: { files, hadEarly, libFiles, dagEnv, runPlan: Just { evictFinal, mbPreDagPlan, keyIdx, sccs } }, cache }
  case preRootPlan' of
    Just rp | canTryUnified && not (A.null pendingExt) && A.null postLeadContribs' -> do
      let pendingRoots = A.filter (\k -> not (Map.member k afterPreAug.graph)) (map _.key rp.restNodes)
          pendingExtSet = Set.fromFoldable pendingExt
          pendingRootSet = Set.fromFoldable pendingRoots
          extraDeps = A.filter (\k ->
            not (Set.member k pendingExtSet)
              && not (Set.member k pendingRootSet)
              && not (Set.member k rp.trailingAugKeys)
              && not (Map.member k afterPreAug.graph)
              && not (Set.member k afterPreAug.skipRef)
              && case lookupNode k of
                   Just n -> (not (rp.isRootContrib n) || Set.member k afterPreAug.prePublishedAugs) && case demand of
                     Just dm -> Set.member k dm.active
                     Nothing -> true
                   Nothing -> false) discOrder
          combinedKeys = pendingExt <> extraDeps <> pendingRoots
          combinedIdx = Names.fromKeys combinedKeys
          combinedDepsOf k = A.filter (\d -> Names.member d combinedIdx) (planDepsOf k)
          Tuple combinedSccs mbPreDagPlan = case bgRes.preCombined of
            Just pre | pre.count == A.length combinedKeys && A.all (\k -> Set.member k pre.expectedKeys) combinedKeys ->
              Tuple pre.sccs (Just pre.dagPlan)
            Just pre ->
              let extra = A.filter (\k -> not (Set.member k pre.expectedKeys)) combinedKeys
              in if A.null extra then
                   let splitComp comp =
                         let kept = A.filter (\k -> Names.member k combinedIdx) comp
                         in { kept, intact: A.null kept || A.length kept == A.length comp }
                       checked = map splitComp pre.sccs
                   in if A.all _.intact checked
                      then Tuple (A.mapMaybe (\x -> if A.null x.kept then Nothing else Just x.kept) checked) Nothing
                      else Tuple (Graph.stronglyConnected combinedKeys combinedDepsOf) Nothing
                 else if A.length extra <= 16 then
                   let extraSet = Set.fromFoldable extra
                       hasDepIntoExtra = A.any (\k -> A.any (\d -> Set.member d extraSet) (combinedDepsOf k)) combinedKeys
                   in if hasDepIntoExtra then Tuple (Graph.stronglyConnected combinedKeys combinedDepsOf) Nothing
                      else
                        let splitComp comp =
                              let kept = A.filter (\k -> Names.member k combinedIdx) comp
                              in { kept, intact: A.null kept || A.length kept == A.length comp }
                            checked = map splitComp pre.sccs
                        in if A.all _.intact checked
                           then Tuple (A.mapMaybe (\x -> if A.null x.kept then Nothing else Just x.kept) checked <> map (\k -> [k]) extra) Nothing
                           else Tuple (Graph.stronglyConnected combinedKeys combinedDepsOf) Nothing
                 else Tuple (Graph.stronglyConnected combinedKeys combinedDepsOf) Nothing
            _ -> Tuple (Graph.stronglyConnected combinedKeys combinedDepsOf) Nothing
      tracePhase ("unified B+C (" <> show (A.length pendingExt) <> " ext + " <> show (A.length pendingRoots) <> " roots, sccs=" <> show (A.length combinedSccs) <> ", pre=" <> (case mbPreDagPlan of
        Just _ -> "HIT"
        Nothing -> "MISS:" <> show (A.length combinedKeys) <> "/" <> show (case bgRes.preCombined of
          Just pre -> pre.count
          Nothing -> -1)) <> ")")
      mkRun (opts.noEmit && Set.isEmpty rp.trailingAugKeys) mbPreDagPlan combinedIdx combinedSccs afterPreAug
    _ -> do
      let prePostExt =
            if A.null pendingExt then []
            else case preRootPlan' of
              Just rp
                | not (A.null postLeadContribs')
                , Set.isEmpty afterPreAug.deferred
                , Map.isEmpty afterPreAug.invalidated
                , Set.isEmpty afterPreAug.cycles ->
                  let pendingExtSet = Set.fromFoldable pendingExt
                      contribExt = A.filter (\k -> case lookupNode k of
                        Just n -> rp.isRootContrib n || n.contributor || n.isScript
                        Nothing -> true) pendingExt
                      closePost List.Nil seen = seen
                      closePost (List.Cons cur qs) seen =
                        let ds = A.filter (\d -> not (Map.member d afterPreAug.graph) && not (Set.member d seen)) (planDepsOf cur)
                            seen' = A.foldl (flip Set.insert) seen ds
                            qs' = A.foldl (flip List.Cons) qs ds
                        in closePost qs' seen'
                      postSeeds = map _.key postLeadContribs' <> contribExt
                      postReach = closePost (List.fromFoldable postSeeds) (Set.fromFoldable postSeeds)
                  in A.filter (\k -> Set.member k postReach && Set.member k pendingExtSet) pendingExt
              _ -> pendingExt
      unless (A.null pendingExt || A.length prePostExt == A.length pendingExt) do
        tracePhase ("afterB0 deferExt (" <> show (A.length prePostExt) <> "/" <> show (A.length pendingExt) <> " prePost)")
      afterB0 <- if A.null prePostExt then pure afterPreAug else do
          let extIdx = Names.fromKeys prePostExt
              extDepsOf k = A.filter (\d -> Names.member d extIdx) (planDepsOf k)
              extSccs = Graph.stronglyConnected prePostExt extDepsOf
          runSccsDag extDepsOf 400 afterPreAug extSccs
      afterB <-
        if Set.isEmpty afterB0.cycles
           && (not (Set.isEmpty afterB0.deferred) || not (Map.isEmpty afterB0.invalidated))
           && all (\k -> CU.take 1 k == "d") (Set.union afterB0.deferred (Map.keys afterB0.invalidated)) then do
          let sampleDef = A.take 5 (Set.toUnfoldable afterB0.deferred :: Array String)
              samplePaths = map (\k -> case lookupNode k of
                Just n -> n.path
                Nothing -> k) sampleDef
              newReg = A.take 5 (Set.toUnfoldable (Set.difference (Map.keys afterB0.registry) (Map.keys afterPreAug.registry)) :: Array String)
              newAmb = A.take 5 (map (\k -> case lookupNode k of
                Just n -> n.path
                Nothing -> k) (Set.toUnfoldable (Set.difference (Map.keys afterB0.ambient) (Map.keys afterPreAug.ambient)) :: Array String))
              newUmd = A.take 5 (Set.toUnfoldable (Set.difference (Map.keys afterB0.umd) (Map.keys afterPreAug.umd)) :: Array String)
          tracePhase ("afterB rebind needed (def=" <> show (Set.size afterB0.deferred) <> ",inv=" <> show (Map.size afterB0.invalidated) <> ",newReg=" <> show newReg <> ",newAmb=" <> show newAmb <> ",newUmd=" <> show newUmd <> ",sample=" <> show samplePaths <> ")")
          let rebindSet = Set.union afterB0.deferred (Map.keys afterB0.invalidated)
              rebindKeys = A.filter (\k -> Set.member k rebindSet && Map.member k afterB0.graph) discOrder
              surfOf key = case Map.lookup key afterB0.graph of
                Just { info: Checked value _ } -> Just value
                _ -> Nothing
              routes' = if Map.isEmpty afterB0.registry then afterB0.routes
                        else Ambient.route surfOf afterB0.registry
              shared' = if Map.isEmpty routes'.links then afterB0.shared
                        else Map.union routes'.links afterB0.shared
              pruned = A.foldl (flip Map.delete) afterB0.graph rebindKeys
              cleaned = (withAmbientVals afterB0)
                { graph = pruned, seed = afterB0.graph, deferred = Set.empty, invalidated = Map.empty
                , routes = routes', shared = shared' }
          reloaded <- runDeclSubset cleaned rebindKeys
          let converged = Set.isEmpty reloaded.deferred && Map.isEmpty reloaded.invalidated && Set.isEmpty reloaded.cycles
          tracePhase ("afterB rebind done (keys=" <> show (A.length rebindKeys) <> ",ok=" <> show converged <> ")")
          pure (withAmbientVals (if converged then reloaded { seed = Map.empty } else afterB0))
        else pure afterB0
      -- Phase C: Check project root files. Independent non-contributor root files
      -- whose dependencies are already resolved can run in parallel waves.
      case preRootPlan' of
        Nothing -> do
          tracePhase "Phase C skipped (preRootPlan=Nothing)"
          mkDone afterB
        Just rp ->
          if not (Set.isEmpty afterB.deferred) || not (Map.isEmpty afterB.invalidated) || not (Set.isEmpty afterB.cycles) then do
            tracePhase ("Phase C skipped afterB (def=" <> show (Set.size afterB.deferred) <> ",inv=" <> show (Map.size afterB.invalidated) <> ",cyc=" <> show (Set.size afterB.cycles) <> ")")
            mkDone afterB
          else do
            let allRestKeys0 = A.filter (\k -> not (Map.member k afterB.graph)) (map _.key rp.restNodes)
                allRestSet0 = Set.fromFoldable allRestKeys0
                allExtraDeps0 = A.filter (\k ->
                  not (Set.member k allRestSet0)
                    && not (Set.member k rp.trailingAugKeys)
                    && not (Map.member k afterB.graph)
                    && not (Set.member k afterB.skipRef)
                    && case lookupNode k of
                         Just n -> (not (rp.isRootContrib n) || Set.member k afterB.prePublishedAugs) && case demand of
                           Just dm -> Set.member k dm.active
                           Nothing -> true
                         Nothing -> false) discOrder
                allPhaseCKeys0 = allExtraDeps0 <> allRestKeys0
                allPhaseCSet0 = Set.fromFoldable allPhaseCKeys0
                transRootDepCount p =
                  let go List.Nil seen = Set.size seen
                      go (List.Cons cur qs) seen
                        | Set.size seen > 16 = Set.size seen
                        | otherwise =
                            let ds = A.filter (\d -> Set.member d allPhaseCSet0 && not (Set.member d seen)) (planDepsOf cur)
                                seen' = A.foldl (flip Set.insert) seen ds
                                qs' = A.foldl (flip List.Cons) qs ds
                            in go qs' seen'
                  in go (List.Cons p.key List.Nil) Set.empty
                postSplit =
                  if A.null postLeadContribs' || A.length allPhaseCKeys0 < 16 then
                    { yes: [], no: postLeadContribs' }
                  else A.partition (\p -> rp.isPureAugContrib p && transRootDepCount p > 16) postLeadContribs'
                lightPostContribs = postSplit.no
                heavyPostContribs = postSplit.yes
            -- Step 1: Load lightweight post-lead contributors (<= 16 root deps)
            -- and rebind any augmented modules before launching Stage C1.
            unless (A.null postLeadContribs') do
              tracePhase ("postLead split (light=" <> show (map _.path lightPostContribs) <> ",heavy=" <> show (map _.path heavyPostContribs) <> ")")
            afterLight0 <- if A.null lightPostContribs then pure afterB else do
              loaded <- loadKeys afterB (map _.key lightPostContribs)
              pure (withAmbientVals loaded)
            afterLight <- rebindPost "lightPost" afterLight0
            -- Step 2: For heavy pure-augmentation post-lead contributors (> 16
            -- root deps), run all independent root files in parallel Stage C1
            -- first so their transitive root dependencies are already checked.
            afterC1 <-
              if A.null heavyPostContribs
                 || not (Set.isEmpty afterLight.deferred)
                 || not (Map.isEmpty afterLight.invalidated)
                 || not (Set.isEmpty afterLight.cycles) then pure afterLight
              else do
                let remKeys = A.filter (\k -> not (Map.member k afterLight.graph)) allPhaseCKeys0
                    nRem = A.length remKeys
                    remIdx = Names.fromPairs (A.mapWithIndex (\i k -> Tuple k i) remKeys)
                    heavyKeySet = Set.fromFoldable (map _.key heavyPostContribs)
                    augSpecs = A.concatMap _.ambientNames heavyPostContribs
                    augTargets = A.concatMap _.augTargets heavyPostContribs
                    augSlotSet0 = Set.union heavyKeySet (Set.fromFoldable (augTargets <> augSpecs))
                    augExtAff = A.foldl (\s spec ->
                      Set.union s (affectedByAugmentation afterLight Set.empty Set.empty (Just spec)))
                      (affectedByAugmentation afterLight Set.empty (Set.fromFoldable augTargets) Nothing) augSpecs
                    blockedSeeds = Set.union augSlotSet0 augExtAff
                    directlyBlocked k =
                      A.any (\d -> Set.member d blockedSeeds) (planDepsOf k)
                        || case lookupNode k of
                             Just n -> A.any (\e -> Set.member e.spec blockedSeeds || case e.target of
                               Just t -> Set.member t blockedSeeds
                               Nothing -> false) n.edges
                             Nothing -> false
                    blockedFlags = ST.run do
                      rev <- STA.unsafeThaw (A.replicate nRem ([] :: Array Int))
                      blk <- STA.unsafeThaw (A.replicate nRem false)
                      queue <- STA.new
                      ST.for 0 nRem \i -> case A.index remKeys i of
                        Nothing -> pure unit
                        Just k -> do
                          when (directlyBlocked k) do
                            _ <- STA.poke i true blk
                            void (STA.push i queue)
                          ST.foreach (planDepsOf k) \d -> case Names.lookup d remIdx of
                            Nothing -> pure unit
                            Just di -> do
                              mCur <- STA.peek di rev
                              void (STA.poke di (A.snoc (fromMaybe [] mCur) i) rev)
                      let bfs qi = do
                            qLen <- STA.length queue
                            if qi >= qLen then pure unit
                            else do
                              mCur <- STA.peek qi queue
                              case mCur of
                                Just ci -> do
                                  mImps <- STA.peek ci rev
                                  case mImps of
                                    Just imps -> ST.foreach imps \imp -> do
                                      seen <- STA.peek imp blk
                                      when (seen == Just false) do
                                        _ <- STA.poke imp true blk
                                        void (STA.push imp queue)
                                    Nothing -> pure unit
                                Nothing -> pure unit
                              bfs (qi + 1)
                      bfs 0
                      STA.unsafeFreeze blk
                    blockedCount = A.foldl (\n b -> if b then n + 1 else n) 0 blockedFlags
                    c1AllKeys = A.mapMaybe identity (A.mapWithIndex (\i k ->
                      if A.index blockedFlags i == Just true then Nothing else Just k) remKeys)
                    collectHeavyDeps List.Nil seen = seen
                    collectHeavyDeps (List.Cons cur qs) seen =
                      let ds = A.filter (\d -> Names.member d remIdx && not (Set.member d seen)) (planDepsOf cur)
                          seen' = A.foldl (flip Set.insert) seen ds
                          qs' = A.foldl (flip List.Cons) qs ds
                      in collectHeavyDeps qs' seen'
                    heavyDepSet = collectHeavyDeps (List.fromFoldable (map _.key heavyPostContribs)) Set.empty
                    heavyDepKeys = A.filter (\k -> Set.member k heavyDepSet) c1AllKeys
                    c1Keys = if blockedCount >= 8 && A.length heavyDepKeys < A.length c1AllKeys / 2
                             then heavyDepKeys
                             else c1AllKeys
                tracePhase ("Phase C1 pre-heavyPost (c1=" <> show (A.length c1Keys) <> "/" <> show nRem <> ",blocked=" <> show blockedCount <> ",heavy=" <> show (A.length heavyPostContribs) <> ",heavyDeps=" <> show (A.length heavyDepKeys) <> ")")
                if A.length c1Keys < 8 then pure afterLight
                else do
                  let c1Idx = Names.fromKeys c1Keys
                      c1DepsOf k = A.filter (\d -> Names.member d c1Idx) (planDepsOf k)
                      c1Sccs = Graph.stronglyConnected c1Keys c1DepsOf
                  runSccsDag c1DepsOf 200 afterLight c1Sccs
            afterLead0 <- if A.null heavyPostContribs then pure afterC1 else do
              loaded <- loadKeys afterC1 (map _.key heavyPostContribs)
              pure (withAmbientVals loaded)
            afterLead <- if A.null heavyPostContribs then pure afterLead0 else rebindPost "heavyPost" afterLead0
            if not (Set.isEmpty afterLead.deferred) || not (Map.isEmpty afterLead.invalidated) || not (Set.isEmpty afterLead.cycles) then do
              tracePhase ("Phase C skipped afterLead (def=" <> show (Set.size afterLead.deferred) <> ",inv=" <> show (Map.size afterLead.invalidated) <> ",cyc=" <> show (Set.size afterLead.cycles) <> ")")
              mkDone afterLead
            else do
              let restKeys = A.filter (\k -> not (Map.member k afterLead.graph)) (map _.key rp.restNodes)
                  restKeySet = Set.fromFoldable restKeys
                  extraDeps = A.filter (\k ->
                    not (Set.member k restKeySet)
                      && not (Set.member k rp.trailingAugKeys)
                      && not (Map.member k afterLead.graph)
                      && not (Set.member k afterLead.skipRef)
                      && case lookupNode k of
                           Just n -> (not (rp.isRootContrib n) || Set.member k afterLead.prePublishedAugs) && case demand of
                             Just dm -> Set.member k dm.active
                             Nothing -> true
                           Nothing -> false) discOrder
                  phaseCKeys = extraDeps <> restKeys
                  phaseCIdx = Names.fromKeys phaseCKeys
                  phaseCDepsOf k = A.filter (\d -> Names.member d phaseCIdx) (planDepsOf k)
                  phaseCSccs = Graph.stronglyConnected phaseCKeys phaseCDepsOf
              tracePhase ("Phase C run (pre=" <> show (A.length preLeadContribs) <> ",post=" <> show (A.length postLeadContribs') <> ",keys=" <> show (A.length phaseCKeys) <> ",sccs=" <> show (A.length phaseCSccs) <> ",trAug=" <> show (Set.size rp.trailingAugKeys) <> ")")
              mkRun (opts.noEmit && Set.isEmpty rp.trailingAugKeys) Nothing phaseCIdx phaseCSccs afterLead

buildGraph :: Array Project.DirSnapshot -> Options -> Array String -> Effect BuiltGraph
buildGraph preDirs opts inputFiles = do
  let owner = if opts.configFile == "" then "./tsconfig.json" else opts.configFile
  prep <- preparePhaseC preDirs opts inputFiles
  let meta = prep.meta
      c0 = prep.cache
      files = meta.files
      hadEarly = meta.hadEarly
      loadPrelude = loadPreludeWith opts owner meta.libFiles
  afterRoots <- case meta.runPlan of
    Nothing -> pure c0
    Just rp ->
      let runner = mkDagRunner meta.dagEnv
          phaseCDepsOf k = A.filter (\d -> Names.member d rp.keyIdx) (planDepsWithEnv meta.dagEnv k)
      in runner.runSccsDagWithPlan rp.evictFinal rp.mbPreDagPlan phaseCDepsOf 200 c0 rp.sccs
  tracePhase "Phase B+C done"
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
      afterRootsClean = Set.isEmpty afterRoots.deferred && Map.isEmpty afterRoots.invalidated && Set.isEmpty afterRoots.cycles
      sameMapBy :: forall v. (v -> v -> Boolean) -> Map.Map String v -> Map.Map String v -> Boolean
      sameMapBy eqV a b = Map.size a == Map.size b &&
        A.all (\(Tuple k va) -> case Map.lookup k b of
          Just vb -> eqV va vb
          Nothing -> false) (Map.toUnfoldable a :: Array (Tuple String v))
      sameRoutes r1 r2 =
        sameMapBy sameBindings r1.additions r2.additions
          && sameMapBy sameBindings r1.enums r2.enums
          && r1.conflicts == r2.conflicts
          && r1.targets == r2.targets
          && sameMapBy sameDef r1.links r2.links
      initialRoutes = if Map.isEmpty first.registry then Ambient.emptyRoutes else Ambient.route surfaceOf first.registry
      hasAnyRoute = not (Map.isEmpty initialRoutes.additions && Map.isEmpty initialRoutes.enums && Map.isEmpty initialRoutes.conflicts && Map.isEmpty initialRoutes.links)
      needsRouteRetry = hasAnyRoute && not (afterRootsClean && Map.size first.registry == Map.size afterRoots.registry && sameRoutes first.routes initialRoutes)
      omit g k = Map.delete k g
      -- A nested augmentation may acquire its target or a type from a
      -- later reopening of the enclosing module. Importers after the
      -- first contribution may not have been marked for a retry.
      -- When Phase A/B/C already converged cleanly and `first` only added
      -- non-nested trailing augmentations, do not discard the entire graph.
      nestedCount reg = foldl (\acc vs -> acc + foldl (\a v -> if v.nested then a + 1 else a) 0 vs) 0 reg
      markedSet = Set.fromFoldable marked
      nestedTouchesMarked = foldl (\acc (Tuple slot vs) ->
        acc || (CU.take 14 slot == "@augmentation#" && Set.member (CU.drop 14 slot) markedSet && foldl (\a v -> a || v.nested) false vs))
        false (Map.toUnfoldable first.registry :: Array (Tuple String (Map.Map String Ambient.Variant)))
      needsNestedReset =
        if afterRootsClean
        then nestedCount first.registry /= nestedCount afterRoots.registry || nestedTouchesMarked
        else nestedCount first.registry > 0
      reopenedImporters =
        if A.null marked || Map.isEmpty first.registry then Set.empty
        else foldl (\acc (Tuple slot vs) ->
          if CU.take 14 slot == "@augmentation#" || Map.size vs < 2 then acc
          else
            let touched = any (\k ->
                  let fk = case CU.lastIndexOf (Pattern "#") k of
                        Just i -> CU.take i k
                        Nothing -> k
                  in Set.member fk markedSet) (Map.keys vs)
            in if touched then Set.union acc (affectedByAugmentation first Set.empty Set.empty (Just slot))
               else acc) Set.empty (Map.toUnfoldable first.registry :: Array (Tuple String (Map.Map String Ambient.Variant)))
      retained = if not (A.null marked) && needsNestedReset then Map.empty
                 else A.foldl omit (A.foldl omit first.graph marked) (Set.toUnfoldable reopenedImporters :: Array String)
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
      removeRouteAffected prior routes g =
        if Map.isEmpty routes.additions && Map.isEmpty routes.enums && Map.isEmpty routes.conflicts then g
        else if A.null prior.nodeArr then Map.empty
        else
          let keyOfId s =
                let rest = if CU.take 1 s == "#" then CU.drop 1 s else s
                in case CU.indexOf (Pattern "#") rest of
                     Just idx -> CU.take idx rest
                     Nothing -> rest
              addKeys :: forall v. Set.Set String -> Map.Map String v -> Set.Set String
              addKeys s m = foldlWithIndex (\k acc _ -> Set.insert (keyOfId k) acc) s m
              seeds0 = addKeys (addKeys (addKeys Set.empty routes.additions) routes.enums) routes.conflicts
              affected = affectedByAugmentation prior Set.empty seeds0 Nothing
          in A.foldl (flip Map.delete) g (Set.toUnfoldable affected :: Array String)
      retry count prior = do
        let surface key = case Map.lookup key prior.graph of
              Just { info: Checked value _ } -> Just value
              _ -> Nothing
            routes = Ambient.route surface prior.registry
            -- A re-export can point outside the previously deferred set.
            keep = removeRouteAffected prior routes retained
            again = prior { graph = keep, seed = prior.graph, deferred = Set.empty, invalidated = Map.empty
                          , routes = routes, shared = if Map.isEmpty routes.links then prior.shared else Map.union routes.links prior.shared
                          , inference = Map.empty, problems = problems }
        prelude <- loadPrelude again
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
  done <- if A.null marked && not needsRouteRetry then pure first else retry 7 first
  pure { cache: done, hadEarly }

compile :: Options -> Effect Batch
compile opts = map _.batch (compileProjectKeep opts) <* clearResolutions

-- CLI entrypoint helper: runs the callback (diagnostics + file emission) while
-- keeping compilation state live, then flushes verification and exits cleanly
-- without walking dead immutable AST/cache graphs on one-shot process teardown.
compileWith :: Options -> (Batch -> Effect Int) -> Effect Unit
compileWith = compileWithDirs []

compileWithDirs :: Array Project.DirSnapshot -> Options -> (Batch -> Effect Int) -> Effect Unit
compileWithDirs preDirs opts finish = do
  tracePhase "compileWith enter"
  res <- compileProjectKeepWith preDirs opts
  tracePhase "compileProjectKeep done"
  code <- finish res.batch
  tracePhase "finish done"
  reportVerified
  clean <- IO.cleanExit
  if clean then do
    clearResolutions
    when (code /= 0) (IO.exitStatus code)
  else do
    IO.exitStatus code
    case res.keep of
      Just _ -> pure unit
      Nothing -> pure unit

compileProjectKeep :: Options -> Effect { batch :: Batch, keep :: Maybe BuiltGraph }
compileProjectKeep = compileProjectKeepWith []

compileProjectKeepWith :: Array Project.DirSnapshot -> Options -> Effect { batch :: Batch, keep :: Maybe BuiltGraph }
compileProjectKeepWith preDirs opts = do
  let size = A.length opts.files
      serial = do
        -- A type-only script without dependencies can supply definitions
        -- before we descend into the modules which consume them. When
        -- scheduled discovery runs, buildGraph detects and promotes them
        -- directly from the parsed roots without a duplicate disk read.
        early <- if opts.noCheck && size > 1 && A.null opts.typePackages && not (A.any (not <<< isBuiltinLib) opts.libs) then discover true size opts else pure []
        let files = if A.null early then opts.files else
                      let names = Set.fromFoldable early
                      in early <> A.filter (\file -> not (Set.member file names)) opts.files
        built <- buildGraph preDirs opts files
        let final = built.cache
            batch = keyedOutputs final.graph
            scripts = if A.null early && not built.hadEarly then final.scripts else Script.rootOrder opts.files batch final.scripts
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
            out = if Map.any broken final.graph then withPaths final.graph (map syntactic batch)
                  else withPaths final.graph (Script.validateWith umdSites final.shared scripts batch)
        pure { batch: out, keep: Just built }
  jobs <- if size < 4 || not (A.null opts.typePackages) || A.any (not <<< isBuiltinLib) opts.libs || (opts.skipLibCheck && opts.configFile /= "") then pure 1 else parallelism
  if jobs == 1 then serial else do
    -- Each worker checks a contiguous group of roots with a private cache.
    -- A shared dependency may be read once per worker. Bound speculative
    -- work and use one DFS for tightly connected graphs or diagnostics.
    let width = (size + jobs - 1) / jobs
        hasDecl = A.any isDeclaration opts.files
    scripts <- if hasDecl then pure [] else discover false width opts
    let group i = { options: opts { files = A.slice (i * width) ((i + 1) * width) opts.files }, scripts }
        batches = map group (A.range 0 ((size - 1) / width))
        retry = traceWorkers 0 *> serial
        entries = Map.fromFoldable <<< map (\r -> Tuple r.key r.output)
    -- Keep replicated work bounded by the size of one normal group.
    -- An un-preloaded declaration root is an ambient script whose globals
    -- always force a serial retry; skip spawning threads immediately.
    results <- if hasDecl || A.length scripts > width then pure [] else parTraverse checkBatch batches
    if A.length results /= A.length batches || A.any A.null results then retry
    else do
      merged <- foldM merge (Just Map.empty) (map entries results)
      case merged of
        Just result -> traceWorkers (A.length results) $> { batch: map (\(Tuple key output) -> { key, output }) (Map.toUnfoldable result), keep: Nothing }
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
            pure (start opts lookup remaining)
          else map _.cache (buildGraph [] worker scripts)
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

data Input = Unreadable String | Evicted | SyntaxErrors S.Stream (Array Diagnostic) | Source Syntax | LazyDecl S.Stream DeclIndex | LazyAmbient AmbientIndex

-- A retry rebinds names and rechecks the body against the completed global
-- environment. The tokens, syntax and edit list are immutable and can be
-- reused when the parser flags match, even for an alias of the same file.
readInput :: Names.Index Int -> Array Input -> Graph -> String -> String -> Boolean -> Boolean -> Boolean -> Effect Input
readInput = readInputWithLazy false

readInputWithLazy :: Boolean -> Names.Index Int -> Array Input -> Graph -> String -> String -> Boolean -> Boolean -> Boolean -> Effect Input
readInputWithLazy lazyOk nodeIdx parsedArr seed key file declaration emitFile defer = case lookupByIdx nodeIdx parsedArr key of
  Just (Source tree@{ rest: Cursor _ _ _ keep _ h })
    | h.declarationFile == declaration && keep == emitFile && h.cfg.reservedAngles == reserved file && h.cfg.allowDefer == defer -> pure (Source tree)
  Just (LazyDecl s idx)
    | declaration && not emitFile && idx.reservedAngles == reserved file && idx.allowDefer == defer ->
        case Map.lookup key seed of
          Just { syntax: Just tree@{ rest: Cursor _ _ _ keep _ h } }
            | h.declarationFile == declaration && keep == emitFile && h.cfg.reservedAngles == reserved file && h.cfg.allowDefer == defer -> pure (Source tree)
          _ -> pure (LazyDecl s idx)
  Just (LazyAmbient amb)
    | declaration && not emitFile && amb.reservedAngles == reserved file && amb.allowDefer == defer ->
        case Map.lookup key seed of
          Just { syntax: Just tree@{ rest: Cursor _ _ _ keep _ h } }
            | h.declarationFile == declaration && keep == emitFile && h.cfg.reservedAngles == reserved file && h.cfg.allowDefer == defer -> pure (Source tree)
          _ -> pure (LazyAmbient amb)
  Just (Source _) -> fromDisk
  Just (LazyDecl _ _) -> fromDisk
  Just (LazyAmbient _) -> fromDisk
  Just Evicted -> fromDisk
  Just other -> pure other
  Nothing -> case Map.lookup key seed of
    Just { syntax: Just tree@{ rest: Cursor _ _ _ keep _ h } }
      | h.declarationFile == declaration && keep == emitFile && h.cfg.reservedAngles == reserved file && h.cfg.allowDefer == defer -> pure (Source tree)
    _ -> fromDisk
  where
  reserved input = A.elem (CU.takeRight 4 input) [".mts", ".cts"]
  fromDisk = do
    source <- IO.readText file
    if source.error /= "" then pure (Unreadable source.error)
    else if CU.takeRight 5 file == ".json" then
      let scanned = S.scanSource ("export default (" <> source.text <> ");")
      in parseFull scanned scanned.stream
    else do
      let scanned = S.scanSource source.text
          s = scanned.stream
      if lazyOk && declaration && not emitFile && S.issueCode s == 0 && List.null scanned.errors && not (S.hasEscaped s) then
        case DeclIndex.indexStream (reserved file) defer s of
          DeclIndex.IndexedDecl idx -> pure (LazyDecl s idx)
          DeclIndex.IndexedFull tree -> pure (Source tree)
          DeclIndex.IndexFallback ->
            case DeclIndex.indexAmbientStream (CU.takeRight 5 file == ".d.ts") (reserved file) defer s of
              Just amb -> pure (LazyAmbient amb)
              Nothing -> parseFull scanned s
      else parseFull scanned s
  parseFull scanned s = do
      parTree <-
        if declaration && not emitFile && S.issueCode s == 0 && List.null scanned.errors
        then parseDeclParallel (reserved file) defer s
        else pure Nothing
      let tree = case parTree of
            Just t -> t
            Nothing -> parse emitFile declaration (reserved file) defer s
          parserSyntax = List.filter (\e -> not (any (\sc -> sc.at == e.at) scanned.errors)) (history tree.rest).cold.syntaxErrors
          errors = parserSyntax <> scanned.errors
      if List.null errors then pure (Source tree)
      else
        let allErrors = if S.issueCode s == 0 then errors else
              List.Cons { at: S.start s (S.issueAt s), site: -1, code: S.issueCode s, message: S.issue s } errors
            -- Invalid tokens and merge markers can be skipped during
            -- parsing. Keep independent grammar errors, suppressing a
            -- second diagnosis at the same lexical position.
            h = history tree.rest
            combine = any (\e -> e.code == 1127 || e.code == 1185 || e.code == 18026) scanned.errors || not (List.null h.cold.syntaxErrors)
            independent d = not (any (\e -> e.at == d.at) allErrors)
            grammar = if combine && A.elem h.problem.code [1003, 1005, 1011, 1109, 1110, 1128, 1130, 1134, 1135, 1136, 1138, 1181, 1434] then
                        A.filter independent (map (syntaxOffset s) (A.cons h.problem h.cold.recovery))
                      else []
        in pure (SyntaxErrors s (ordered (A.fromFoldable allErrors <> grammar)))

isTopDeclStart :: S.Stream -> Int -> Boolean
isTopDeclStart s i =
  let t = S.tokenTag s i
  in (t == 1 || t == 10) &&
       (S.isToken s i "export" || S.isToken s i "declare" || S.isToken s i "interface"
         || S.isToken s i "type" || S.isToken s i "class" || S.isToken s i "function"
         || S.isToken s i "const" || S.isToken s i "let" || S.isToken s i "var"
         || S.isToken s i "import")

findDeclChunks :: S.Stream -> Int -> Maybe (Array (Tuple Int Int))
findDeclChunks s n =
  let minChunk = max 1200 (n / 8)
      go i braces parens brackets tpl lastSplit acc
        | i >= n =
            if braces /= 0 || parens /= 0 || brackets /= 0 || tpl /= 0 then Nothing
            else
              let ranges = A.fromFoldable (List.reverse (List.Cons (Tuple lastSplit n) acc))
              in if A.length ranges >= 2 then Just ranges else Nothing
        | otherwise =
            let t = S.tokenTag s i
            in if t == 6 then
                 case S.unitAt s (S.start s i) of
                   '{' -> go (i + 1) (braces + 1) parens brackets tpl lastSplit acc
                   '}' -> if braces <= 0 then Nothing else go (i + 1) (braces - 1) parens brackets tpl lastSplit acc
                   '(' -> go (i + 1) braces (parens + 1) brackets tpl lastSplit acc
                   ')' -> if parens <= 0 then Nothing else go (i + 1) braces (parens - 1) brackets tpl lastSplit acc
                   '[' -> go (i + 1) braces parens (brackets + 1) tpl lastSplit acc
                   ']' -> if brackets <= 0 then Nothing else go (i + 1) braces parens (brackets - 1) tpl lastSplit acc
                   '@' -> Nothing
                   _ -> go (i + 1) braces parens brackets tpl lastSplit acc
               else if t == 1 || t == 10 then
                 if (t == 10 || S.unitAt s (S.start s i) == 'e')
                   && S.isToken s i "enum"
                   && i + 2 < n
                   && (let t1 = S.tokenTag s (i + 1) in t1 == 1 || t1 == 10)
                   && S.tokenTag s (i + 2) == 6 && S.unitAt s (S.start s (i + 2)) == '{' then Nothing
                 else if braces == 0 && parens == 0 && brackets == 0 && tpl == 0
                   && i > 0
                   && i - lastSplit >= minChunk
                   && n - i >= 600
                   && S.tokenTag s (i - 1) == 6
                   && (let prevCh = S.unitAt s (S.start s (i - 1)) in prevCh == ';' || prevCh == '}')
                   && isTopDeclStart s i then
                   go (i + 1) 0 0 0 0 i (List.Cons (Tuple lastSplit i) acc)
                 else go (i + 1) braces parens brackets tpl lastSplit acc
               else if t == 7 then go (i + 1) braces parens brackets (tpl + 1) lastSplit acc
               else if t == 9 then
                 if tpl <= 0 then Nothing else go (i + 1) braces parens brackets (tpl - 1) lastSplit acc
               else if t == 11 then Nothing
               else go (i + 1) braces parens brackets tpl lastSplit acc
  in go 0 0 0 0 0 0 List.Nil

mergeDeclChunks :: S.Stream -> Int -> Array (Tuple Int Int) -> Array Syntax -> Maybe Syntax
mergeDeclChunks s n ranges chunks
  | A.length chunks /= A.length ranges = Nothing
  | otherwise = case A.head chunks of
      Nothing -> Nothing
      Just firstChunk ->
        let validChunk (Tuple _ hi) chunk = case chunk.rest of
              Cursor _ endIdx _ _ f h ->
                endIdx == hi
                  && not f
                  && h.problem.code == 0
                  && h.namespaceDepth == 0
                  && not h.hasConstEnums
                  && not h.inClass
                  && h.allowAwait
                  && not h.allowYield
                  && List.null h.edits
                  && List.null h.cold.meta
                  && A.null h.cold.recovery
                  && List.null h.cold.issues
                  && List.null h.cold.syntaxErrors
                  && Map.isEmpty h.cold.enumGroups
                  && List.null h.cold.enums
                  && not h.cold.retryEnums
                  && List.null h.cold.members
                  && List.null h.cold.invalidImports
                  && h.cold.firstDecorator < 0
                  && h.cold.emittedDecorator < 0
                  && h.cold.lastNewTarget < 0
                  && h.cold.instantiation.start < 0
                  && h.cold.namespacePath == ""
        in if not (A.all identity (A.zipWith validChunk ranges chunks)) then Nothing
           else
             let hs = map (\c -> history c.rest) chunks
                 mergeExportedVars = A.foldl (\acc h -> case acc of
                   Nothing -> Nothing
                   Just m ->
                     if Map.isEmpty h.cold.exportedVars then Just m
                     else if any (\k -> Map.member k m) (Map.keys h.cold.exportedVars) then Nothing
                     else Just (Map.union m h.cold.exportedVars)) (Just Map.empty) hs
             in case mergeExportedVars of
                  Nothing -> Nothing
                  Just mergedExportedVars ->
                    let baseH = history firstChunk.rest
                        mergedNamespaces = A.foldl (\acc h -> h.namespaces <> acc) List.Nil hs
                        mergedGlobals = A.foldl (\acc h -> h.cold.globals <> acc) List.Nil hs
                        mergedImports = A.foldl (\acc h -> h.imports <> acc) List.Nil hs
                        mergedExports = A.foldl (\acc h -> h.exports <> acc) List.Nil hs
                        mergedClauses = A.foldl (\acc h -> h.clauses <> acc) List.Nil hs
                        mergedQueries = A.foldl (\q h -> Set.union q h.cold.queries) Set.empty hs
                        mergedAliases = A.any _.hasAliases hs
                        mergedTypeMembers =
                          if not (List.null mergedNamespaces) then Map.empty
                          else A.foldl (\m h -> Map.unionWith Set.union m h.typeMembers) Map.empty hs
                        mergedH = baseH
                          { hasAliases = mergedAliases
                          , typeMembers = mergedTypeMembers
                          , imports = mergedImports
                          , exports = mergedExports
                          , clauses = mergedClauses
                          , namespaces = mergedNamespaces
                          , cold = baseH.cold
                              { queries = mergedQueries
                              , globals = mergedGlobals
                              , exportedVars = mergedExportedVars
                              }
                          }
                    in Just { node: A.concat (map _.node chunks), rest: Cursor s n 0 false false mergedH }

parseDeclParallel :: Boolean -> Boolean -> S.Stream -> Effect (Maybe Syntax)
parseDeclParallel reservedAngles defer s =
  let n = S.count s
  in if n < 12000 then pure Nothing
     else case findDeclChunks s n of
       Nothing -> pure Nothing
       Just ranges -> do
         chunks <- parTraverse (\(Tuple lo hi) -> pure (parseRange false true reservedAngles defer lo hi (S.shareStream s))) ranges
         pure (mergeDeclChunks s n ranges chunks)

-- DFS with canonical path identity. The active path is separate from the
-- cache so a cycle cannot be mistaken for an already checked module.
load :: Options -> Boolean -> Array String -> Cache -> String -> Effect Cache
load opts external stack cache file = loadUsing cache.seed opts external stack cache file

loadNode :: Options -> Boolean -> Array String -> Cache -> DiscoveredNode -> Effect Cache
loadNode opts external stack cache n = loadNodeWithInput opts external stack cache n Nothing

loadNodeWithInput :: Options -> Boolean -> Array String -> Cache -> DiscoveredNode -> Maybe Input -> Effect Cache
loadNodeWithInput opts external stack cache n mbInput = loadUsingKnown (Just { path: n.path, key: n.key, input: mbInput }) cache.seed opts external stack cache n.file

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
checkFlags :: Options -> CheckFlags
checkFlags opts =
  { noUncheckedIndexedAccess: opts.noUncheckedIndexedAccess
  , useUnknownInCatchVariables: opts.useUnknownInCatchVariables
  , useDefineForClassFields: opts.useDefineForClassFields
  , allowUnreachableCode: opts.allowUnreachableCode
  , noUnusedLocals: opts.noUnusedLocals
  , experimentalDecorators: opts.experimentalDecorators
  }

enumIssue :: Options -> Cache -> Parsed (Array Stmt) -> Diagnostic
enumIssue opts cache p =
  let h = history p.rest
      issue = h.problem
  -- Another recovery might have skipped a declaration of this name.
  in case h.cold.issues of
    List.Cons recovered List.Nil
      | recovered.at == issue.at && recovered.code == 90001
      , not opts.noCheck && List.null h.imports && Map.isEmpty cache.ambient ->
          let checked = Namespaces.check Check cache.shared h.cold.queries (checkFlags opts) [] p.node h.namespaces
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
matchPreInput :: Input -> String -> Boolean -> Boolean -> Boolean -> Boolean
matchPreInput inp file declaration emitFile defer = case inp of
  Source { rest: Cursor _ _ _ keep _ h } ->
    h.declarationFile == declaration && keep == emitFile && h.cfg.reservedAngles == A.elem (CU.takeRight 4 file) [".mts", ".cts"] && h.cfg.allowDefer == defer
  _ -> false

loadUsing :: Graph -> Options -> Boolean -> Array String -> Cache -> String -> Effect Cache
loadUsing trees opts external stack cache file = loadUsingKnown Nothing trees opts external stack cache file

loadUsingKnown :: Maybe { path :: String, key :: String, input :: Maybe Input } -> Graph -> Options -> Boolean -> Array String -> Cache -> String -> Effect Cache
loadUsingKnown mbKnown trees opts external stack cache file = do
  knownId <- case mbKnown of
    Just k -> pure { path: k.path, key: k.key }
    Nothing -> do
      p <- Lookup.canonical cache.lookup file
      k <- Lookup.moduleId cache.lookup p
      pure { path: p, key: k }
  let path = knownId.path
      key = knownId.key
  if retryWorker cache || Map.member key cache.graphOverlay || Map.member key cache.graph then pure cache
  else do
    let declarationFile = isDeclaration file
        emitFile = not opts.noEmit && not declarationFile && not (CU.takeRight 5 file == ".json") && not external
        reserved = if cache.remaining < 0 then cache else cache { remaining = max (-1) (cache.remaining - 1) }
        mbDisc = if A.null cache.nodeArr then Nothing else lookupByIdx cache.nodeIdx cache.nodeArr key
        fileEdges = case mbDisc of
          Just d -> d.edgeLookup
          Nothing -> EdgeEmpty
        cachedFileMode = case mbDisc >>= _.fileMode of
          Just m -> pure m
          Nothing -> fileMode cache.lookup opts.moduleKind path
        invalid info errors =
          let output = { file, errors, js: "", mappings: "", dts: "", directives: [], declarationError: "", canEmit: false }
          in reserved { graph = Map.insert key { path, output, info, syntax: Nothing } cache.graph }
    input <- case mbKnown >>= _.input of
      Just inp | matchPreInput inp file declarationFile emitFile (allowDefer opts) -> pure inp
      _ -> readInput cache.nodeIdx cache.parsedArr trees key file declarationFile emitFile (allowDefer opts)
    case input of
      Unreadable err -> pure (invalid Invalid ["error TS6053: File '" <> file <> "' not found. " <> err])
      SyntaxErrors s errors -> pure (invalid SyntaxFailure (map (render file s) errors))
      _ -> do
        let first = case input of
              LazyDecl _ declIdx ->
                let plan = if declarationFile && opts.skipLibCheck then Map.lookup key cache.plans else Nothing
                in DeclIndex.materialize declIdx (case plan of
                  Just pl | pl.filterBody -> Just pl
                  _ -> Nothing)
              LazyAmbient amb -> parse false true amb.reservedAngles amb.allowDefer amb.stream
              Source src -> src
              _ -> parse emitFile declarationFile (A.elem (CU.takeRight 4 file) [".mts", ".cts"]) (allowDefer opts) (S.scan "")
            s = stream first.rest
            h = history first.rest
            qualified = h.cold.retryEnums || h.problem.code == 90001 && A.elem (S.lexeme s (h.problem.at + 1)) [".", "["]
            direct dep = not dep.forward && not dep.bare
        retry <- if qualified && any direct h.imports then do
          mode <- cachedFileMode
          let ancestors = A.cons key stack
          prior <- collectImports (dependency fileEdges (const Nothing) opts external false ancestors file s mode) reserved [] (List.filter direct (List.reverse h.imports))
          let groups = ConstEnumEmit.importedGroups prior.edges
              parsed = if Map.isEmpty groups then first
                       else parseWithEnums groups emitFile declarationFile h.cfg.reservedAngles h.cfg.allowDefer s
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
                         else if problem.code == 0 && emitFile && not opts.emitDeclarationOnly && opts.experimentalDecorators && parsedHistory.cold.emittedDecorator >= 0 then
                           { at: parsedHistory.cold.emittedDecorator, site: -1, code: 90001, message: "Typurs does not support emitting legacy decorators yet." }
                         else if problem.code == 0 && downlevel && parsedHistory.cold.emittedDecorator >= 0 then
                           { at: parsedHistory.cold.emittedDecorator, site: -1, code: 90001, message: "Typurs requires --target esnext to emit decorators." }
                         else problem
        if diagnostic.code /= 0 then
          let more = if S.issueCode s == 0 then (history p.rest).cold.recovery else []
              -- The parser also has non-recoverable checker failures,
              -- including unresolved constant enum initializers. Keep
              -- those separate from true grammar errors.
              kind = if S.issueCode s /= 0 || A.elem diagnostic.code
                [1003, 1005, 1011, 1068, 1109, 1110, 1128, 1130, 1131, 1132, 1135, 1136, 1144, 1181, 1357, 1359, 1389, 1438, 1472, 1477, 2809, 17006, 18030]
                then SyntaxFailure else Invalid
          in pure (invalid kind (map (render file s <<< syntaxOffset s) (A.cons diagnostic more)))
        else do
          mode <- cachedFileMode
          let spaces = Ambient.blocks (history p.rest).namespaces
              allDeps = List.reverse (history p.rest).imports
              rawDeps = if List.null spaces.external then allDeps else List.filter (\d -> not (any (flip Ambient.inside d) spaces.external)) allDeps
              rawNames = A.fromFoldable (history p.rest).exports
              privateModule = A.null rawNames && List.null (history p.rest).clauses
              staticDeps = any (staticDependency s) rawDeps
              ambientScript = declarationFile && privateModule && not staticDeps && CU.takeRight 5 path == ".d.ts"
              moduleFile = not declarationFile && (implicitModule opts mode file || not (List.null (history p.rest).cold.meta))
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
                    Nothing -> case st of
                      Expression (Unary _ "default" (Identifier _ _)) -> Set.member "default" pl.wantedExports
                      _ -> false) p.node
                _ -> p.node
              prunedSpaces = case plan of
                Just pl | pl.filterBody ->
                  let keepStmt allowed st = case Demand.stmtDeclName st of
                        Just nm -> Set.member nm allowed
                        Nothing -> false
                      pruneNamed ns@(Namespace n)
                        | Set.member n.name pl.neededNamespaces = Just ns
                        | Just kept <- Map.lookup n.name pl.neededNsMembers =
                            let body' = A.filter (keepStmt kept) n.body
                                kids' = List.filter (\(Namespace ch) -> Set.member ch.name kept) n.children
                                exports' = List.filter (\ex -> Set.member ex.name kept) n.exports
                                clauses' = List.mapMaybe (\c ->
                                  if c.from == -1 then
                                    let ks = A.filter (\sp -> Set.member sp.local kept) c.names
                                    in if A.null ks then Nothing else Just (c { names = ks })
                                  else Just c) n.clauses
                            in if A.null body' && List.null kids' && List.null clauses' then Nothing
                               else Just (Namespace (n { body = body', children = kids', exports = exports', clauses = clauses' }))
                        | otherwise = Nothing
                      pruneTop ns@(Namespace n)
                        | n.name == "@global" = case pl.neededGlobalDecls of
                            Nothing -> Just ns
                            Just gDecls ->
                              let body' = A.filter (keepStmt gDecls) n.body
                                  kids' = List.mapMaybe pruneNamed n.children
                              in if A.null body' && List.null kids' then Nothing
                                 else Just (Namespace (n { body = body', children = kids' }))
                        | otherwise = pruneNamed ns
                  in List.mapMaybe pruneTop spaces.local
                _ -> spaces.local
              prunedCursor = case plan, p.rest of
                Just pl, Cursor cs ci cd ck cf ch ->
                  let filterClause c
                        | c.from == -1 || c.from >= 0 =
                            let kept = A.filter (\sp -> sp.local == "*" || Set.member sp.local pl.wantedExports) c.names
                            in if A.null kept then Nothing else Just (c { names = kept })
                        | c.from == -2 =
                            if Set.member "default" pl.wantedExports then Just c else Nothing
                        | otherwise = Just c
                  in Cursor cs ci cd ck cf (ch { clauses = List.mapMaybe filterClause ch.clauses })
                _, cur -> cur
          let ancestors = A.cons key stack
          refs <- foldM (reference opts external ancestors file key) { cache: retry.cache, errors: [], directives: [] } (references s)
          let script = isScript && (declarationFile || cache.remaining >= 0 || A.length opts.files > 1 ||
                        not (A.null stack) || not (Map.isEmpty refs.cache.graph) || not (List.null allDeps))
              canDelay = cache.remaining < 0 && not declarationFile && not external && A.null stack &&
                         Map.isEmpty cache.seed && Set.isEmpty cache.block && not isScript && List.null (history p.rest).namespaces
              requested
                | declarationFile && opts.skipLibCheck && not privateModule && not (List.null deps) = requestedMembers parsedHistory prunedNode
                | otherwise = const Nothing
              scan allowDelay known = collectImports (dependency fileEdges requested opts external allowDelay ancestors file s mode) known [] deps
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
                    let outer = Namespaces.checkWithGlobals (if isScript then key else "") Map.empty Map.empty
                          { kinds: Map.empty, hasRuntimeClass: false, correlations: Map.empty, seed: Nothing } Map.empty
                          Forward imported.cache.shared (history p.rest).cold.queries
                          (checkFlags opts) imported.bindings p.node spaces.local
                    in if isScript then qualifyScriptBindings key imported.cache.shared outer.bindings else outer.bindings
          let location = if isScript then AmbientDeclaration else FileAugmentation
          imports <- if (opts.noCheck && opts.noEmit) || List.null spaces.external then pure imported
                     else foldM (publishAmbient fileEdges opts external location ancestors file key s mode p.rest allDeps localTypes) imported spaces.external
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
            let hasClassStmt = A.any (\st -> case st of
                  Class _ -> true
                  _ -> false) prunedNode
                deferHere = cache.deferBodies || (not opts.noCheck && not skipLib && not isScript && (A.length prunedNode >= 24 || hasClassStmt))
            finished <- runCheckStepPar (finishLoad deferHere opts external file path key mode declarationFile emitFile skipLib privateModule staticDeps moduleFile isScript script ancestors cache s p spaces deps names prunedNode prunedSpaces prunedCursor refs imports)
            if not cache.deferBodies && not (List.null finished.pendingChecks) then
              runPendingChecks finished
            else pure finished

finishLoad :: Boolean -> Options -> Boolean -> String -> String -> String -> Mode -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Array String -> Cache -> S.Stream -> Parsed (Array Stmt) -> { external :: List.List Namespace, local :: List.List Namespace } -> List.List Dependency -> Array Exposed.Name -> Array Stmt -> List.List Namespace -> Cursor -> Referenced -> Imports -> CheckStep Cache
finishLoad deferHere opts external file path key mode declarationFile emitFile skipLib privateModule staticDeps moduleFile isScript script ancestors cache s p spaces deps names prunedNode prunedSpaces prunedCursor refs imports =
            -- Declaration files are always parsed. Under skipLibCheck bind
            -- their exports without validating every type in the library.
            let isProvisionalP1 = cache.provisionalP1
                unsupportedEmit = emitFile && not opts.emitDeclarationOnly && (mode == NodeRequire || CU.takeRight 4 file == ".cts")
                problems = case Map.lookup key cache.problems of
                  Just ds -> ds
                  Nothing -> []
                keep d = not (A.elem d.code [2305, 2459, 2460, 2724]) || not (A.any (\p1 -> p1.site == d.at && p1.code == 2303) problems)
                linked = if A.null problems then imports.errors else A.filter keep imports.errors
                -- Import diagnostics can block output without invalidating the
                -- rest of the file. Keep every successfully linked binding.
                rules = Comments.collect (opts.noCheck || skipLib || isProvisionalP1) s
                canEmit = skipLib || A.all (Comments.suppressed s rules <<< atOffset s) linked
                wantTypes = opts.declaration && not declarationFile && not external && canEmit
                -- Skip unrelated modules when emitting without checking.
                hasEnum (Var _ "enum" _ _ _) = true
                hasEnum _ = false
                constants = opts.noCheck && not opts.noEmit &&
                  ((history p.rest).hasConstEnums || A.any hasEnum p.node || A.any (exportsEnum <<< _.surface) imports.edges)
                skipCheck = opts.noCheck && not constants && not wantTypes && not ((history p.rest).hasAliases && emitFile)
                pass = if skipLib then Declarations else Check
                queries = (history p.rest).cold.queries
                known = imports.cache.ambient
                -- Ordinary modules see the same merged globals until a script
                -- or augmentation changes them. A contributing file must
                -- still exclude its own declarations on a second pass.
                self = Map.member key known
                selfHasValues = case Map.lookup key known of
                  Just bs -> not (A.null bs)
                  Nothing -> false
                earlier = case imports.cache.ambientValues of
                  _ | Map.isEmpty known -> []
                  Just allValues | not selfHasValues -> allValues.values
                  _ -> Script.values imports.cache.scripts key known
                recovered = if List.null prunedSpaces || not (any (\d -> d.code == 1147) (history p.rest).cold.issues)
                            then { spaces: prunedSpaces, errors: [] }
                            else recoverImports imports.cache.registry s prunedSpaces
                extra = Namespaces.augmentations (not isScript) pass key imports.cache.shared queries (checkFlags opts)
                  earlier imports.bindings prunedNode recovered.spaces
                -- import.meta refers to the global interface even when a
                -- local declaration shadows its name. Avoid modifying the
                -- shared map on files that never mention import.meta or ImportMeta.
                localMeta = A.mapMaybe (\b -> if b.isInterface && b.name == "ImportMeta" then Just b.ty else Nothing) extra.names
                needsImportMeta = not (A.null localMeta) || not (List.null (history p.rest).cold.meta)
                  || (Map.member "ImportMeta" imports.cache.shared && (S.hasEscaped s || S.containsAny s ["ImportMeta"]))
                shared = if not needsImportMeta then imports.cache.shared
                         else
                           let globalMeta = case Map.lookup "ImportMeta" imports.cache.shared of
                                 Just (AliasBody _ ty _ _ true) -> [ty]
                                 _ -> []
                           in case globalMeta <> localMeta of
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
                filteredGlobals = skipLib && not isScript && List.null extra.local && A.null extra.names && isJust (signatureNames prunedNode)
                scopedGlobals = if skipLib && not isScript && List.null extra.local && A.null extra.names then
                  case signatureNames prunedNode of
                    Just declNames ->
                      if A.null globalValues || Set.isEmpty declNames then []
                      else
                        let anyHit = case imports.cache.ambientValues of
                              Just av | not selfHasValues -> any (\nm -> Names.member nm av.names) declNames
                              _ -> true
                        in if not anyHit then [] else A.filter (\b -> Set.member b.name declNames) globalValues
                    Nothing -> globalValues
                  else globalValues
                extraNames = if Map.isEmpty signatures then extra.names else map augment extra.names
                useAmbientSeed = case pass, imports.cache.ambientValues of
                  Check, Just av ->
                    let umdClashes = not (A.null umd.bindings && Map.isEmpty umd.kinds) &&
                          (A.any (\u -> not u.typeOnly && Map.member u.name av.seed.values
                              && Map.lookup u.name imports.cache.scripts.members /= Just "namespace") umd.bindings
                           || any (\k -> Map.member k av.seed.values
                              && not (A.any (\u -> not u.typeOnly && u.name == k) umd.bindings)) (Map.keys umd.kinds))
                    in not isScript && not selfHasValues && not (Map.isEmpty known)
                       && Map.isEmpty signatures && not umdClashes
                  Declarations, Just av | not filteredGlobals && not (A.null scopedGlobals) ->
                    let umdClashes = not (A.null umd.bindings && Map.isEmpty umd.kinds) &&
                          (A.any (\u -> not u.typeOnly && Map.member u.name av.seed.values
                              && Map.lookup u.name imports.cache.scripts.members /= Just "namespace") umd.bindings
                           || any (\k -> Map.member k av.seed.values
                              && not (A.any (\u -> not u.typeOnly && u.name == k) umd.bindings)) (Map.keys umd.kinds))
                    in not isScript && not selfHasValues && not (Map.isEmpty known)
                       && Map.isEmpty signatures && not umdClashes
                  _, _ -> false
                mbAmbientSeed = if not useAmbientSeed then Nothing
                  else map (\av ->
                    if List.null extra.local then av.seed
                    else
                      let hide m = foldl (\acc (Namespace n) -> Map.delete n.name acc) m extra.local
                      in { values: hide av.seed.values
                         , queryValues: hide av.seed.queryValues
                         , nsValues: hide av.seed.nsValues
                         , nsQueryValues: hide av.seed.nsQueryValues }) imports.cache.ambientValues
                visible = if useAmbientSeed then Umd.overlay imports.cache.scripts.members umd.bindings extraNames <> localImports.bindings
                          else Umd.overlay imports.cache.scripts.members umd.bindings (scopedGlobals <> extraNames) <> localImports.bindings
                sameFileGlobalScope sc =
                  if A.null extra.published then sc
                  else case Script.prepareInstall true key file s skipLib extra.body extra.children extra.published of
                    Nothing -> sc
                    Just inst ->
                      let scripts1 = Script.applyInstall inst imports.cache.scripts
                          ambient1 = Map.insert key extra.published imports.cache.ambient
                      in syncGlobalThisValues scripts1 ambient1 extra.published sc
                baseLocalScope = if isScript then shared
                  else
                    let local = Script.hideNamespaces extra.local shared
                    in if Map.isEmpty imports.cache.registry then local
                       else Ambient.localClasses key names prunedNode imports.cache.registry local
                selfFwdPre = if isScript then { hadOwn: false, items: [] }
                  else if hasOwnPrefix key baseLocalScope
                       then { hadOwn: true, items: collectSelfForwardItems prunedNode }
                       else { hadOwn: false, items: [] }
                localScope = sameFileGlobalScope (if isScript then baseLocalScope else
                  if selfFwdPre.hadOwn then applySelfForward key selfFwdPre.items baseLocalScope else baseLocalScope)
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
                globalExports = (history p.rest).cold.globals
                hasUmd = declarationFile && not privateModule && not skipCheck && not (List.null globalExports)
                hasExportDeclOrAssign =
                  any (\c -> c.from >= -1 || c.from == -3 || (c.from == -2 && case c.names of
                    [spec] -> spec.at == c.first + 2
                    _ -> false)) (history p.rest).clauses
                  || A.any (\st -> case st of
                    Var _ "const" "default" _ _ -> true
                    _ -> false) p.node
                implicitDtsExports = declarationFile && not isScript && not hasExportDeclOrAssign
                canDefer = deferHere && not skipCheck && not skipLib && not isScript && not hasUmd
                  && List.null spaces.external
                  && Map.isEmpty interfaces && Map.isEmpty signatures
                  && not (Map.member key imports.cache.scripts.targets)
                useFork = canDefer && List.null extra.local
                checkStep
                  | skipCheck = CheckDone { diagnostics: [], pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false, bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | A.null body && List.null prunedSpaces = CheckDone { diagnostics: [], pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: true, bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | skipLib && privateModule && not script && not implicitDtsExports = CheckDone { diagnostics: [], pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false, bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | not script && not wantTypes && not (history p.rest).hasAliases && privateModule && Map.isEmpty known && A.null visible && List.null prunedSpaces =
                      let c = checkerDeferred canDefer isScript queries (checkFlags opts) p.node
                      in CheckDone { diagnostics: c.diagnostics, pending: c.pending, finalize: c.finalize, rebase: Nothing, allDeferred: false, bindings: [], members: Map.empty, snapshots: Map.empty, correlations: Map.empty }
                  | otherwise = Namespaces.checkWithGlobalsStep (cache.provisionalP1 && canDefer) useFork canDefer (cache.deferSink && useFork && not wantTypes) (if isScript then key else "") interfaces (if isScript then signatures else Map.empty)
                      { kinds, hasRuntimeClass: imports.cache.scripts.hasRuntimeClass, correlations: imports.cache.scripts.correlations, seed: mbAmbientSeed } imports.cache.scripts.members pass localScope queries (checkFlags opts) visible body extra.local
            in mapStep (\check ->
              let
                augmentedNames = extra.published
                scriptBindings = if script then qualifyScriptBindings key imports.cache.shared check.bindings else check.bindings
                globals = if script then scriptBindings <> augmentedNames else augmentedNames
                shareExports = script && not opts.noEmit && not (List.null extra.local)
                contributes = not (A.null globals) || shareExports || hasUmd
                changed = contributes && not self
                ambientValues
                  | contributes || script || self = Nothing
                  | Map.isEmpty known = Nothing
                  | otherwise = case imports.cache.ambientValues of
                      Just av -> Just av
                      Nothing -> Just (makeAmbientValues imports.cache.scripts.kinds imports.cache.shared earlier)
                ambGlobNames = case imports.cache.ambientValues of
                  Just av -> av.globalNames
                  Nothing -> case ambientValues of
                    Just av -> av.globalNames
                    Nothing -> Qualification.collectGlobalNames shared
                -- Retain the type environment once. Rebinding every global type
                -- for each namespace would repeatedly rebuild the same map.
                split = A.partition _.typeOnly globals
                ambient = if contributes then Map.insert key split.no known else known
                available = umd.bindings <> imports.bindings
                resolved = Exports.resolve (not opts.noCheck || wantTypes) imports.cache.shared earlier available check.bindings prunedCursor
                dtsExportNames = if not implicitDtsExports then names
                  else
                    let all = map (Exposed.both <<< _.name) check.bindings
                        filtered = case (if skipLib then Map.lookup key cache.plans else Nothing) of
                          Nothing -> all
                          Just pl -> A.filter (\item -> Set.member item.name pl.wantedExports) all
                    in names <> filtered
                skipExpose = imports.cache.isSinkNode && not wantTypes && not hasUmd && not script
                  && not (Map.member key imports.cache.scripts.targets)
                  && not (Map.member ("@augmentation#" <> key) imports.cache.registry)
                  && not (A.any _.star imports.edges)
                published = if skipCheck || skipExpose then { surface: empty, errors: [] }
                            else if privateModule && not implicitDtsExports then
                              if Map.isEmpty imports.cache.registry then { surface: empty, errors: [] }
                              else { surface: Ambient.applyRoutes imports.cache.routes (Ambient.extend key imports.cache.registry empty), errors: [] }
                            else
                              let outer = if A.null augmentedNames then globalValues else globalValues <> augmentedNames
                                  original = expose ambGlobNames body outer queries key dtsExportNames resolved.aliases (available <> resolved.globals) check.bindings imports.edges (Map.union check.members resolved.members)
                                  merged = if hasUmd then Umd.extend key s (history p.rest) imports.cache.umd imports.cache.scripts.members earlier shared original.surface
                                           else original.surface
                                  augmented = if Map.isEmpty imports.cache.registry then merged else
                                    Ambient.applyRoutes imports.cache.routes (Ambient.extend key imports.cache.registry merged)
                              in if not hasUmd && Map.isEmpty imports.cache.registry then original else original { surface = augmented }
                updatedUmd = if hasUmd then Umd.publish key file s skipLib (history p.rest) p.node published.surface imports.cache.umd else imports.cache.umd
                mbInst
                  | opts.noCheck = Nothing
                  | script = Script.prepareInstall false key file s skipLib prunedNode extra.local scriptBindings
                  | not (A.null augmentedNames) = Script.prepareInstall true key file s skipLib extra.body extra.children augmentedNames
                  | otherwise = Nothing
                scripts = if shareExports then Script.recordExports key file s extra.local registered else registered
                registered
                  | opts.noCheck = imports.cache.scripts
                  | script =
                      let state = imports.cache.scripts
                          correlated = if Map.isEmpty check.correlations then state else
                            state { correlations = Map.union check.correlations state.correlations }
                      in case mbInst of
                           Nothing -> correlated
                           Just inst -> Script.applyInstall inst correlated
                  | otherwise =
                      let state = case mbInst of
                            Nothing -> imports.cache.scripts
                            Just inst -> Script.applyInstall inst imports.cache.scripts
                      in if Map.member key state.targets then
                           Script.target key file s skipLib (history p.rest) p.node published.surface.public state
                         else state
                header = if emitFile then hashbang s else ""
                inCyclicBlock = not (Set.isEmpty cache.block)
                declEdges = if wantTypes then imports.edges else []
                declBindings = if wantTypes then imports.bindings else []
                declCheckBindings = if wantTypes then check.bindings else []
                declSnapshots = if wantTypes then check.snapshots else Map.empty
                declShadowed = if wantTypes then Set.fromFoldable (map _.name check.bindings) else Set.empty
                declCursor = if wantTypes then resolved.cursor else p.rest
                declAugmenting =
                  if not wantTypes then Set.empty
                  else case Map.lookup key imports.cache.scripts.targets of
                    Nothing -> Set.empty
                    Just target ->
                      let origins = Set.fromFoldable (map _.key (Map.values target.parts))
                          retainEdge edge = if Set.member edge.key origins then Just edge.dep.at else Nothing
                      in Set.fromFoldable (A.mapMaybe retainEdge imports.edges)
                fallbackDeclGraph = if not wantTypes || inCyclicBlock then Map.empty else imports.cache.graph
                fallbackDeclShared = if not wantTypes || inCyclicBlock then Map.empty else imports.cache.shared
                computeTypes g mbSh =
                  if not wantTypes then { text: "", error: "", issues: [] }
                  else
                    let lookup source = case Map.lookup source g of
                          Just { path: targetPath, info: Checked surface _ } -> Just { path: targetPath, surface }
                          _ -> Nothing
                        context = { file: key, filePath: path, extensionless: mode == Bundler, edges: declEdges, lookup, shared: fromMaybe fallbackDeclShared mbSh
                                  , shadowed: declShadowed }
                        result = declarationsFor context declAugmenting moduleFile earlier declBindings declSnapshots s declCursor p.node declCheckBindings
                    in if header == "" then result else result { text = header <> result.text }
                -- Recoverable grammar checks follow skipLibCheck. A hard
                -- syntax error already stopped the parse above.
                metaError at = { at, site: -1, code: 1470, message: "The 'import.meta' meta-property is not allowed in files which will build into CommonJS output." }
                meta = if mode == NodeRequire then map metaError (history p.rest).cold.meta else List.Nil
                enumNames stmts = A.concatMap (\st -> case st of
                  Block xs -> enumNames xs
                  Var _ storage name _ _ | A.elem storage ["enum", "const-enum", "ambient-enum", "ambient-const-enum"] -> [name]
                  _ -> []) stmts
                skipDiagOnly = opts.noCheck || skipLib || isProvisionalP1
                localEnums = if skipDiagOnly then Set.empty else Set.fromFoldable (enumNames p.node)
                typeInScope name =
                  A.elem name ["any", "unknown", "never", "void", "undefined", "null", "boolean", "number", "string", "symbol", "bigint", "object"]
                  || Library.owner name
                  || Set.member name localEnums
                  || any (\b -> b.name == name && b.typeOnly) check.bindings
                refineParamIssue d = if d.code == 7006 then
                  let name = S.lexeme s d.at
                  in if typeInScope name
                     then d { code = 7051, message = "Parameter has a name but no type. Did you mean 'arg0: " <> name <> "'?" }
                     else d
                  else d
                syntax
                  | skipDiagOnly = []
                  | isScript = map refineParamIssue (A.fromFoldable (List.reverse (List.mapMaybe (scriptIssue s spaces.external) (meta <> (history p.rest).cold.issues))))
                  | otherwise = map refineParamIssue (A.fromFoldable (List.reverse (meta <> (history p.rest).cold.issues)))
                assignments = if skipDiagOnly then [] else assignmentErrors s mode staticDeps deps (history resolved.cursor) check.bindings published.surface
                late = not isProvisionalP1 && (rules.unchecked || not (Map.isEmpty rules.lines)) &&
                       (isJust mbInst || hasUmd || (not (List.null spaces.external) && not (Set.member key cache.prePublishedAugs)) || Map.member key scripts.targets)
                deferDecl = opts.noEmit && cache.deferBodies && wantTypes && not late && not opts.noCheck && not skipLib
                deferNow = (not (A.null check.pending) || deferDecl) && not late && not opts.noCheck && not skipLib
                aliases = if emitFile then AliasEmit.prepare isScript check.bindings check.snapshots p.node resolved.cursor
                          else { body: p.node, cursor: p.rest }
                deferConstEnum = not isProvisionalP1 && not emitFile && deferNow && not skipLib && not opts.noCheck
                mbConstEnumTable = if deferConstEnum then ConstEnumEmit.collectTable imports.edges aliases else Nothing
                prepared = if isProvisionalP1 || skipLib || deferConstEnum || (not emitFile && opts.noCheck)
                           then { body: aliases.body, cursor: aliases.cursor, issues: [] }
                           else ConstEnumEmit.prepare imports.edges aliases
                preparedIssues = prepared.issues
                skipTypesNow = isProvisionalP1 || (opts.noEmit && deferNow)
                types = if skipTypesNow then { text: "", error: "", issues: [] } else computeTypes imports.cache.graph (Just imports.cache.shared)
                importErrs = imports.errors
                recoveredErrs = recovered.errors
                localImportErrs = localImports.errors
                umdErrs = umd.errors
                extraDiags = extra.diagnostics
                resolvedErrs = resolved.errors
                publishedErrs = published.errors
                refsErrs = refs.errors
                spacesLocal = spaces.local
                routeErrs = if skipDiagOnly then []
                            else Ambient.routeErrors imports.cache.routes key p.rest p.node spaces.external
                pRest = p.rest
                pNode = p.node
                noCheckOpt = opts.noCheck
                noEmitOpt = opts.noEmit
                noEmitOnErrorOpt = opts.noEmitOnError
                finalizeOutput mbGraph mbSh checkDiags =
                  let importErrors'
                        | skipLib = A.filter (\d -> d.code >= 90000) importErrs
                        | A.null problems = linked
                        | otherwise = linked <> A.filter (\issue -> not (A.elem issue diagnostics')) problems
                      ceIssues = case mbConstEnumTable of
                        Just tbl -> ConstEnumEmit.checkIssues tbl pNode pRest
                        Nothing -> preparedIssues
                      replaceCe d = A.any (\e -> e.at == d.at && e.code == d.code ||
                        (d.code == 7053 || d.code == 7015) && (e.site == d.at || e.at == d.at)) ceIssues
                      checked' = if A.null ceIssues then checkDiags
                                 else A.filter (not <<< replaceCe) checkDiags <> ceIssues
                      diagnostics' = if noCheckOpt || skipLib then [] else
                        Exports.defaultMerges pRest pNode spacesLocal $
                        recoveredErrs <> localImportErrs <> umdErrs <> extraDiags <> checked' <> resolvedErrs <> publishedErrs <> assignments <> routeErrs
                  in if skipLib && not late && A.null importErrors' && A.null refsErrs && not unsupportedEmit && not wantTypes then
                       { filtered: { errors: [], unused: Map.empty }, errors: [], declarationError: "" }
                     else
                       let regex' = if noCheckOpt || skipLib then [] else RegExp.validate s
                           semantic' = map (atOffset s) (importErrors' <> syntax <> diagnostics') <> regex'
                           filtered' = Comments.apply s rules semantic' refsErrs
                           unused' = if late then [] else A.fromFoldable (Map.values filtered'.unused)
                           declTypes' =
                             if not skipTypesNow then types
                             else if isProvisionalP1 || not (A.null filtered'.errors && A.null unused') then { text: "", error: "", issues: [] }
                             else computeTypes (fromMaybe fallbackDeclGraph mbGraph) mbSh
                           declarationIssues' = if (noEmitOpt || noEmitOnErrorOpt) && not (A.null filtered'.errors && A.null unused')
                                                then [] else map (atOffset s) declTypes'.issues
                           errors' = map (render file s) (ordered (filtered'.errors <> unused' <> declarationIssues'))
                                 <> (if unsupportedEmit then [file <> "(1,1): error TS90001: Typurs does not support CommonJS JavaScript emit yet. Use --noEmit or an ECMAScript module."] else [])
                                 <> (if noEmitOpt || not (A.null declarationIssues') || declTypes'.error == "" then [] else [file <> "(1,1): error TS90004: " <> declTypes'.error])
                       in { filtered: filtered', errors: errors', declarationError: if A.null declarationIssues' then declTypes'.error else "Invalid declaration" }
                immediateResult =
                  if isProvisionalP1 || deferNow then Nothing
                  else
                    let diags = if A.null check.pending then check.diagnostics else check.finalize (map (\pb -> pb.run unit) check.pending)
                    in Just (finalizeOutput Nothing Nothing diags)
                validated = case immediateResult of
                  Just r | late ->
                    let pending = { stream: s, rules, unused: map (render file s) r.filtered.unused }
                    in scripts { comments = Map.insert key pending scripts.comments }
                  _ -> scripts
                errors = case immediateResult of
                  Just r -> r.errors
                  Nothing -> []
                declError = case immediateResult of
                  Just r -> r.declarationError
                  Nothing -> ""
                pass1Clean = check.allDeferred
                  && A.null importErrs && A.null localImportErrs && A.null recoveredErrs
                  && A.null umdErrs && A.null extraDiags && A.null resolvedErrs
                  && A.null publishedErrs && A.null assignments && A.null preparedIssues && isNothing mbConstEnumTable
                  && A.null syntax && A.null check.diagnostics && A.null problems
                  && List.null spacesLocal && List.null spaces.external
                pendingChecks' =
                  if deferNow && not isProvisionalP1 then
                    let hasPending = not (A.null check.pending)
                        baseDiags = check.diagnostics
                        finCheck = check.finalize
                        fin mbG mbSh chunks =
                          let diags = if not hasPending then baseDiags else finCheck chunks
                              r = finalizeOutput mbG mbSh diags
                          in { errors: r.errors, declarationError: r.declarationError }
                        rebaseSelf = map (\reb ->
                          if selfFwdPre.hadOwn then \ov -> reb (applySelfForward key selfFwdPre.items ov)
                          else \ov -> reb (selfForward key prunedNode ov)) check.rebase
                    in List.Cons { key, pending: check.pending, finalize: fin, rebase: rebaseSelf, allDeferred: pass1Clean, needsRebase: false } imports.cache.pendingChecks
                  else imports.cache.pendingChecks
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
                isPureSink = imports.cache.isSinkNode && not hasUmd && not (Map.member ("@augmentation#" <> key) imports.cache.registry)
                info
                  | not canEmit && privateModule = Invalid
                  | isScript = Script
                  | skipCheck = publishedModule empty
                  | isPureSink = Checked published.surface (directBindingIndex published.surface.public)
                  | otherwise = publishedModule (withLocals p.node extra.local imports.edges resolved.aliases published.surface)
                output = { file, errors, js: js.text, mappings: js.mappings, dts: types.text, directives: refs.directives, declarationError: declError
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
                sharedStep =
                  if imports.cache.skipSharedInsert && not imports.cache.trackDelta then
                    { defs: imports.cache.shared, delta: imports.cache.sharedDelta }
                  else
                    let skipIns = imports.cache.skipSharedInsert
                        doDelta = imports.cache.trackDelta
                        mayHaveExisting = not skipIns && (not (Map.isEmpty cache.seed) || selfFwdPre.hadOwn)
                        step acc b =
                          let pos = if Set.member b.name publicKeys then 0 else hiddenDeclaration
                              entry = AliasBody b.params b.ty pos (-1) b.isInterface
                              unchanged = mayHaveExisting && case Map.lookup b.name acc.defs of
                                Just existing -> sameAliasDef existing entry
                                Nothing -> false
                          in { defs: if skipIns || unchanged then acc.defs else Map.insert b.name entry acc.defs
                             , delta: if doDelta then List.Cons (Tuple b.name entry) acc.delta else acc.delta }
                    in A.foldl step { defs: imports.cache.shared, delta: imports.cache.sharedDelta } published.surface.definitions
                base = sharedStep.defs
                sharedDelta' = sharedStep.delta
                mergeable = if script then Set.union extra.merge (Namespaces.interfaces prunedNode prunedSpaces) else extra.merge
                installed = if imports.cache.skipSharedInsert
                            then { defs: base, parts: imports.cache.fragments }
                            else
                              let inst0 = Ambient.install key mergeable base imports.cache.fragments split.yes
                                  defs1 = if contributes then syncGlobalThisValues registered ambient split.no inst0.defs else inst0.defs
                              in inst0 { defs = defs1 }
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
                  | Map.isEmpty cache.seed = if (declarationFile && not (skipLib && opts.noEmit)) || Set.member key deferred || isScript && A.any isClass p.node then Just p else Nothing
                  | Set.isEmpty cache.cycles = Nothing
                  | otherwise = Just p
                scriptDelta0 = case mbInst of
                  Just inst | imports.cache.trackDelta -> List.Cons (ScriptInstallDelta inst) imports.cache.scriptDelta
                  _ -> imports.cache.scriptDelta
                scriptDelta' = if imports.cache.trackDelta && shareExports then
                    List.Cons (ScriptRecordExportsDelta key file s extra.local) scriptDelta0
                  else scriptDelta0
                globalDelta' = if imports.cache.trackDelta && contributes then
                    List.Cons { id: key, merge: mergeable, types: split.yes, values: Just split.no } imports.cache.globalDelta
                  else imports.cache.globalDelta
                umdDelta' = if imports.cache.trackDelta && hasUmd then
                    List.Cons (Umd.publish key file s skipLib (history p.rest) p.node published.surface Map.empty) imports.cache.umdDelta
                  else imports.cache.umdDelta
                loadOverflow = late
                  || (not opts.noCheck && script && not (Map.isEmpty check.correlations))
                  || (not opts.noCheck && not script && Map.member key imports.cache.scripts.targets)
                deltaOverflow' = imports.cache.deltaOverflow || (imports.cache.trackDelta && loadOverflow)
                in imports.cache { inference = inference, shared = installed.defs, sharedDelta = sharedDelta', globalDelta = globalDelta', scriptDelta = scriptDelta', umdDelta = umdDelta', deltaOverflow = deltaOverflow', pendingChecks = pendingChecks', fragments = installed.parts, ambient = ambient, ambientValues = ambientValues, scripts = validated, umd = updatedUmd, deferred = deferred, invalidated = invalidated, graph = Map.insert key { path, output, info, syntax: saved } imports.cache.graph }) checkStep
data AmbientLocation = AmbientDeclaration | FileAugmentation | NestedAugmentation

-- Compute the subset of loaded or currently-active graph keys transitively
-- affected by an augmentation targeting `seeds` (and/or ambient specifier `spec`).
affectedByAugmentation :: Cache -> Set.Set String -> Set.Set String -> Maybe String -> Set.Set String
affectedByAugmentation cache stackSet seeds0 mbSpec =
  let inScope k = Map.member k cache.graph || Set.member k stackSet
      keyOfRef ref =
        let rest = if CU.take 1 ref == "#" then CU.drop 1 ref else ref
        in case CU.indexOf (Pattern "#") rest of
             Just idx -> CU.take idx rest
             Nothing -> ""
      addOriginSeeds acc k = case Map.lookup k cache.graph of
        Just { info: Checked surf _ } ->
          let acc1 = foldl (\s orig ->
                let ok = keyOfRef orig.id
                in if ok == "" then s else Set.insert ok s) acc surf.origins
          in A.foldl (\s b -> case b.ty of
               TNamed _ dest _ | CU.take 1 dest == "#" ->
                 let ok = keyOfRef dest
                 in if ok == "" then s else Set.insert ok s
               _ -> s) acc1 surf.public
        _ -> acc
      seeds1 = foldl addOriginSeeds seeds0 (Set.toUnfoldable seeds0 :: Array String)
      scopedNodes =
        let nLoaded = Map.size cache.graph + Set.size stackSet
        in if nLoaded * 2 < A.length cache.nodeArr then
             let lookupN k = Names.lookup k cache.nodeIdx >>= A.index cache.nodeArr
                 graphNodes = A.mapMaybe lookupN (Set.toUnfoldable (Map.keys cache.graph) :: Array String)
                 stackOnly = A.mapMaybe (\k -> if Map.member k cache.graph then Nothing else lookupN k) (Set.toUnfoldable stackSet :: Array String)
             in graphNodes <> stackOnly
           else A.filter (\n -> inScope n.key) cache.nodeArr
      seeds = case mbSpec of
        Nothing -> seeds1
        Just spec -> A.foldl (\s n ->
          if A.any (\e -> e.spec == spec) n.edges || A.elem spec n.ambientNames then Set.insert n.key s
          else s) seeds1 scopedNodes
  in if Set.isEmpty seeds then Set.empty
     else
       let rev = A.foldl (\m n ->
             A.foldl (\m2 d -> Map.alter (Just <<< case _ of
               Nothing -> List.Cons n.key List.Nil
               Just xs -> List.Cons n.key xs) d m2) m n.deps) Map.empty scopedNodes
           bfs List.Nil seen = seen
           bfs (List.Cons k rest) seen = case Map.lookup k rev of
             Nothing -> bfs rest seen
             Just ps ->
               let step st p =
                     if Set.member p st.seen then st
                     else { seen: Set.insert p st.seen, q: List.Cons p st.q }
                   next = foldl step { seen, q: rest } ps
               in bfs next.q next.seen
       in bfs (List.fromFoldable seeds) seeds

publishAmbient :: EdgeLookup -> Options -> Boolean -> AmbientLocation -> Array String -> String -> String -> S.Stream -> Mode -> Cursor ->
  List.List Dependency -> Array Binding -> Imports -> Namespace -> Effect Imports
publishAmbient fileEdges opts external location stack file key s mode cursor allDeps localTypes state item@(Namespace n) = do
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
    Nothing -> map (report n.at 2664 ("Invalid module name in augmentation, module '" <> name <> "' cannot be found.")) (publish false Nothing)
    _ | script && A.length (split (Pattern "*") name) > 2 ->
      invalid 5061 ("Pattern '" <> name <> "' can have at most one '*' character.")
    _ | script && relative ->
      map (report n.at 2436 "Ambient module declaration cannot specify relative module name.")
        (if contains (Pattern "*") name then publish true Nothing else pure state)
    Just targetFile | not registered && not opts.noCheck && not (isJavaScript targetFile) -> do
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
  publish attach owner =
    let skip = opts.skipLibCheck && isDeclaration file
        mbAmbPlan = if skip && external && script then Map.lookup key state.cache.ambientPlans >>= Map.lookup n.at else Nothing
    in case mbAmbPlan of
      Just bp | bp.skipBlock -> pure state
      _ -> publishBody skip mbAmbPlan attach owner
  publishBody skip mbAmbPlan attach owner = do
    let children = if script then Ambient.blocks n.children else { external: List.Nil, local: n.children }
        belongs dep = Ambient.inside item dep && not (any (flip Ambient.inside dep) children.external)
        rawDeps = List.filter belongs allDeps
        deps = case mbAmbPlan of
          Just bp -> List.mapMaybe (\d ->
            if not (Set.member d.at bp.neededDeps) then Nothing
            else case Map.lookup d.at bp.neededSpecAts of
              Just allowed ->
                let kept = A.filter (\sp -> sp.source == "*" || sp.source == "=" || Set.member sp.at allowed) d.names
                in if A.null kept then Nothing else Just (d { names = kept })
              Nothing -> Just d) rawDeps
          Nothing -> rawDeps
        prunedBody = case mbAmbPlan of
          Just bp -> A.filter (\st -> case Demand.stmtDeclName st of
            Just nm -> Set.member nm bp.neededLocals
            Nothing -> case st of
              Expression (Unary _ "default" (Identifier _ _)) -> Set.member "default" bp.wantedExports
              _ -> false) n.body
          Nothing -> n.body
        prunedChildren = case mbAmbPlan of
          Just bp ->
            let keepStmt allowed st = case Demand.stmtDeclName st of
                  Just nm -> Set.member nm allowed
                  Nothing -> false
                pruneGlobalNs ns@(Namespace gn)
                  | Set.member gn.name bp.neededGlobalNs = Just ns
                  | Just kept <- Map.lookup gn.name bp.neededGlobalNsMembers =
                      let body' = A.filter (keepStmt kept) gn.body
                          kids' = List.filter (\(Namespace ch) -> Set.member ch.name kept) gn.children
                          exports' = List.filter (\ex -> Set.member ex.name kept) gn.exports
                      in if A.null body' && List.null kids' then Nothing else Just (Namespace (gn { body = body', children = kids', exports = exports' }))
                  | otherwise = Nothing
                pruneChild ns@(Namespace ch)
                  | ch.name == "@global" = case bp.neededGlobalDecls of
                      Nothing -> Just ns
                      Just gDecls ->
                        let body' = A.filter (keepStmt gDecls) ch.body
                            kids' = List.mapMaybe pruneGlobalNs ch.children
                        in if A.null body' && List.null kids' then Nothing
                           else Just (Namespace (ch { body = body', children = kids' }))
                  | Set.member ch.name bp.neededNamespaces = Just ns
                  | Just kept <- Map.lookup ch.name bp.neededNsMembers =
                      let body' = A.filter (keepStmt kept) ch.body
                          kids' = List.filter (\(Namespace sub) -> Set.member sub.name kept) ch.children
                          exports' = List.filter (\ex -> Set.member ex.name kept) ch.exports
                          clauses' = List.mapMaybe (\c ->
                            if c.from == -1 then
                              let ks = A.filter (\sp -> Set.member sp.local kept) c.names
                              in if A.null ks then Nothing else Just (c { names = ks })
                            else Just c) ch.clauses
                      in if A.null body' && List.null kids' && List.null clauses' then Nothing
                         else Just (Namespace (ch { body = body', children = kids', exports = exports', clauses = clauses' }))
                  | otherwise = Nothing
            in List.mapMaybe pruneChild children.local
          Nothing -> children.local
        prunedClauses = case mbAmbPlan of
          Just bp | bp.filterExports ->
            let filterClause c
                  | c.from == -1 =
                      let kept = A.filter (\sp -> Set.member sp.local bp.wantedExports) c.names
                      in if A.null kept then Nothing else Just (c { names = kept })
                  | c.from == -2 =
                      if Set.member "default" bp.wantedExports then Just c else Nothing
                  | c.from == -3 =
                      if Set.isEmpty bp.wantedExports then Nothing else Just c
                  | c.from >= 0 =
                      if not (Set.member c.from bp.neededDeps) then Nothing
                      else
                        let kept = A.filter (\sp -> sp.local == "*" || Set.member sp.local bp.wantedExports) c.names
                        in if A.null kept then Nothing else Just (c { names = kept })
                  | otherwise = Just c
                filtered = List.mapMaybe filterClause n.clauses
            in if bp.explicit && not (any (\c -> c.from >= -1 || c.from == -3) filtered)
               then List.Cons { first: -1, last: -1, from: -1, names: [] } filtered
               else filtered
          _ -> n.clauses
        prunedExports = case mbAmbPlan of
          Just bp | bp.filterExports && bp.explicit ->
            List.filter (\exp -> Set.member exp.name bp.wantedExports) n.exports
          _ -> n.exports
        pass = if skip || opts.noCheck then Declarations else Check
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
          | not checking || not (staticDependency s dep) = dependency fileEdges (const Nothing) opts external false stack file s mode acc dep
          | otherwise =
              let invalid = issue dep.first 2667 "Imports are not permitted in module augmentations. Consider moving them to the enclosing external module."
                  next = if dep.forward then acc else acc { errors = A.snoc acc.errors invalid }
                  missing = if dep.bare then issue dep.at 2882 ("Cannot find module or type declarations for side-effect import of '" <> dep.path <> "'.")
                            else issue dep.at 2307 ("Cannot find module '" <> dep.path <> "' or its corresponding type declarations.")
              in if any (registered dep) allDeps || Map.member dep.path acc.cache.registry then
                   dependency fileEdges (const Nothing) opts external false stack file s mode next dep
                 else pure (next { errors = A.snoc next.errors missing, bindings = next.bindings <> A.concatMap unresolved dep.names })
    imported <- collectImports loadPart state.cache exportErrors deps
    let cache = imported.cache
        mbAmbSeed = map (\av -> { values: av.values, seed: av.seed, globalNames: av.globalNames }) cache.ambientValues
        nonAmbOuter = state.bindings <> localTypes
        outer = case mbAmbSeed of
          Just av -> av.values <> nonAmbOuter
          Nothing -> A.concat (A.fromFoldable (Map.values cache.ambient)) <> nonAmbOuter
        declared0 = if script || owner /= Nothing then Nothing else
                      Map.lookup (CU.drop 8 n.name) cache.registry >>= Map.findMin
        -- Follow a forwarding export assignment across ambient modules
        -- (e.g. `declare module "node:module" { import m = require("module"); export = m; }`).
        declaredInfo = case declared0 of
          Just entry ->
            let direct = Just { modName: CU.drop 8 n.name, entry }
            in case Map.lookup "=" entry.value.surface.origins of
              Just origin | Just end <- CU.lastIndexOf (Pattern "#") origin.id
                , origKey <- CU.take end origin.id, origKey /= entry.key ->
                  let findOrig = A.findMap (\(Tuple mName mMap) -> case Map.lookup origKey mMap of
                        Just origVal | Just other <- Map.lookup "=" origVal.surface.origins
                          , other.id == origin.id -> Just { modName: mName, entry: { key: origKey, value: origVal } }
                        _ -> Nothing) (Map.toUnfoldable cache.registry :: Array (Tuple String (Map.Map String _)))
                  in case findOrig of
                       Just found -> Just found
                       Nothing -> direct
              _ -> direct
          Nothing -> Nothing
        declared = map _.entry declaredInfo
        declaredModName = case declaredInfo of
          Just info -> info.modName
          Nothing -> CU.drop 8 n.name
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
        thisAmbId = key <> "#" <> show n.at
        modName = CU.drop 8 n.name
        siblingScript =
          if not script || nested || not (A.null n.attributes) then []
          else Ambient.siblingPublic thisAmbId modName cache.registry
        siblingOuter =
          if script && not nested then siblingScript
          else if attach || script || nested then []
          else
            let queries = (history cursor).cold.queries
                gather acc (Namespace other)
                  | other.name == n.name && other.at /= n.at =
                      acc <> (Namespaces.check Declarations cache.shared queries (checkFlags opts) outer other.body other.children).bindings
                  | otherwise = acc
            in foldl gather [] (history cursor).namespaces
        bindOuter = case mbAmbSeed of
          Just _ -> nonAmbOuter <> siblingOuter
          Nothing -> outer <> siblingOuter
        result = Ambient.bindWith mbAmbSeed scope pass (not skip && not opts.noCheck) (checkFlags opts) key
          cache.shared cursor (Namespace (n { body = prunedBody, children = prunedChildren, clauses = prunedClauses, exports = prunedExports })) bindOuter imported.bindings imported.edges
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
          Just entry, Just surface -> Map.update (Just <<< Map.insert entry.key (entry.value { surface = surface })) declaredModName entries
          _, _ -> entries
        retain defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
        split = A.partition _.typeOnly result.globals
        ownDefs = A.foldl retain cache.shared own.definitions
        base = case revised of
          Just surface -> A.foldl retain ownDefs surface.definitions
          Nothing -> if script && not cache.batchAmbient then A.foldl retain ownDefs (Ambient.reopenedDefinitions slot n.attributes entries) else ownDefs
        installed = Ambient.install result.id result.merge base cache.fragments split.yes
        ambient = if A.null result.globals then cache.ambient else Map.insert result.id split.no cache.ambient
        scripts0 = case owner of
          Just path -> Script.augment path result.id key file s skip n cache.scripts
          Nothing -> cache.scripts
        scripts = if A.null split.no then scripts0
                  else Script.recordAmbientGlobal result.id split.no scripts0
        installedDefs = if A.null split.no then installed.defs
                        else syncGlobalThisValues scripts ambient split.no installed.defs
        -- A retained importer would skip its dependencies on retry. Mark
        -- the path to the root too, even if the augmentation is its only edge.
        -- Even a repeated module name can acquire a new fragment.
        invalidate = Map.isEmpty cache.seed && not (Map.isEmpty cache.graph) &&
          (case Map.lookup slot cache.registry >>= Map.lookup result.id of
            Nothing -> true
            Just _ -> false)
        -- A pure module augmentation or ambient module script with no global
        -- or nested declarations only affects the target/slot and modules
        -- transitively depending on them (never unrelated loaded files).
        canTargetAug = not nested && A.null result.globals && List.null children.external
          && not (A.null cache.nodeArr) && not (contains (Pattern "*") result.name)
          && A.all (\k -> case Names.lookup k cache.nodeIdx of
               Just _ -> true
               Nothing -> false) stack
        selfMultiAmb = script && any (\(Namespace other) -> other.at /= n.at && CU.take 8 other.name == "@module#") (history cursor).namespaces
        targetedAffected =
          if not (invalidate && canTargetAug) then Nothing
          else
            let stackSet = Set.fromFoldable stack
                baseSeeds = case target, owner of
                  Just tk, Just ow -> Set.insert tk (Set.singleton ow)
                  Just tk, Nothing -> Set.singleton tk
                  Nothing, Just ow -> Set.singleton ow
                  Nothing, Nothing -> Set.empty
                specMatch = if script then Just result.name else case declared, target of
                  Just _, _ -> Just result.name
                  Nothing, Nothing -> Just result.name
                  Nothing, Just _ -> Nothing
                aff = affectedByAugmentation cache stackSet baseSeeds specMatch
                sub = Map.filterKeys (\k -> Set.member k aff) cache.graph
                stackHit = A.any (\k -> Set.member k aff) stack
            in Just { sub, deferStack: selfMultiAmb || not (Map.isEmpty sub) || stackHit }
        priorSiblingKeys =
          if not script || nested || not (Map.isEmpty cache.seed) then []
          else case Map.lookup slot cache.registry of
            Just existing ->
              let fileKeyOf k = case CU.lastIndexOf (Pattern "#") k of
                    Just i -> CU.take i k
                    Nothing -> k
              in A.nub (A.mapMaybe (\k ->
                   let fk = fileKeyOf k
                   in if fk /= key then Just fk else Nothing) (Set.toUnfoldable (Map.keys existing) :: Array String))
            Nothing -> []
        invalidated0 = case targetedAffected of
          Just { sub } -> if Map.isEmpty sub then cache.invalidated else Map.union sub cache.invalidated
          Nothing -> if invalidate then cache.graph else cache.invalidated
        siblingImporters =
          if A.null priorSiblingKeys || cache.batchAmbient then Set.empty
          else affectedByAugmentation cache (Set.fromFoldable stack) (Set.fromFoldable priorSiblingKeys) (Just result.name)
        invalidated = if A.null priorSiblingKeys then invalidated0
          else foldl (\m fk -> case Map.lookup fk cache.graph of
                 Just entry -> Map.insert fk entry m
                 Nothing -> m) invalidated0 (priorSiblingKeys <> (Set.toUnfoldable siblingImporters :: Array String))
        deferred0
          | not (Map.isEmpty cache.seed) = cache.deferred
          | Just { deferStack } <- targetedAffected =
              let baseDef = case owner of
                    Just path | Map.member path cache.graph -> Set.insert path cache.deferred
                    _ -> cache.deferred
              in if deferStack then deferPath stack baseDef else baseDef
          | invalidate = deferPath stack cache.deferred
          | Just path <- owner, Map.member path cache.graph =
              deferPath stack (Set.insert path cache.deferred)
          | Just _ <- owner = deferPath stack cache.deferred
          | otherwise = cache.deferred
        deferred = if A.null priorSiblingKeys then deferred0
          else foldl (flip Set.insert) deferred0 priorSiblingKeys
        noDeclared = case declared of
          Nothing -> true
          Just _ -> false
        augTarget = case declared of
          Just entry | not script && not nested && owner == Nothing ->
            Just { modName: declaredModName, targetId: entry.key }
          _ -> Nothing
        hasAugTarget = case augTarget of
          Just _ -> true
          Nothing -> false
        cleanAmbDelta = attach && not nested && owner == Nothing && List.null children.external
          && ((script && noDeclared) || hasAugTarget)
        ambientDelta' = if cache.trackDelta && cleanAmbDelta then
            List.Cons { slot, id: result.id, attributes: n.attributes, nested: false, original: result.surface, augmentOf: augTarget } cache.ambientDelta
          else cache.ambientDelta
        globalDelta' = if cache.trackDelta && cleanAmbDelta && not (A.null result.globals) then
            List.Cons { id: result.id, merge: result.merge, types: split.yes, values: Just split.no } cache.globalDelta
          else cache.globalDelta
        deltaOverflow' = cache.deltaOverflow || (cache.trackDelta && not cleanAmbDelta)
        updated = cache { shared = installedDefs, fragments = installed.parts, registry = registry, ambient = ambient, ambientValues = Nothing, deferred = deferred, invalidated = invalidated, scripts = scripts, ambientDelta = ambientDelta', globalDelta = globalDelta', deltaOverflow = deltaOverflow' }
        bodyErrors = if not attach && not script && not nested then A.filter (\d -> d.code /= 2661) result.errors else result.errors
        errors = state.errors <> imported.errors <> targetErrors <> bodyErrors
        prePublished = not script && not nested && attach && List.null children.external
          && Set.member key cache.prePublishedAugs
          && isJust (Map.lookup slot cache.registry >>= Map.lookup result.id)
          && (case owner of
               Nothing -> true
               Just p -> case Map.lookup p cache.scripts.targets of
                 Just t -> Map.member result.id t.parts
                 Nothing -> false)
    if not attach then
      -- An unresolved ambient augmentation cannot introduce a new
      -- module. A later declaration may supply the target on retry.
      let pending = if Map.isEmpty cache.seed then deferPath stack cache.deferred else cache.deferred
          cleanDefer = owner == Nothing && List.null children.external
          selfDef = cache.selfDeferred || (cleanDefer && Map.isEmpty cache.seed)
          ovf = cache.deltaOverflow || (cache.trackDelta && not cleanDefer)
      in pure (state { cache = cache { deferred = pending, selfDeferred = selfDef, deltaOverflow = ovf }, errors = errors })
    else if prePublished then pure (state { cache = imported.cache, errors = errors })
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
      foldM (publishAmbient fileEdges opts external NestedAugmentation stack file key s mode cursor allDeps enclosing)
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
    "lib" ->
      if state.cache.libDir == "" then pure (keep ref.name)
      else do
        mbFile <- resolveLibFile state.cache.lookup state.cache.libDir ref.name
        case mbFile of
          Nothing -> pure (keep ref.name)
          Just file -> do
            refPath <- Lookup.canonical state.cache.lookup file
            key <- Lookup.moduleId state.cache.lookup refPath
            let updated = keep ref.name
            if key == owner || Set.member key state.cache.skipRef || A.elem key stack then pure updated
            else if A.length stack >= 128 then report 90002 "Module nesting limit exceeded."
            else do
              cache <- load opts true stack state.cache file
              pure (updated { cache = cache })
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
      script = not staticDeps && List.null h.cold.meta && List.null h.exports && List.null h.clauses
      globals = if script then map global (A.fromFoldable h.cold.globals) else []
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
requestedMembers :: History -> Array Stmt -> String -> Maybe (Set.Set String)
requestedMembers h body =
  if h.hasAliases || not (List.null h.namespaces && List.null h.cold.globals)
    || any (\c -> c.from < -1) h.clauses || not (A.all passive body) then const Nothing
  else
    let bases = Set.fromFoldable (A.mapMaybe base body)
        exported name = any (\c -> A.any (\spec -> spec.source == name) c.names) h.clauses
    in \name -> if Set.member name h.cold.queries || Set.member name bases || exported name
                 then Nothing
                 else Just (fromMaybe Set.empty (Map.lookup name h.typeMembers))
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

dependency :: EdgeLookup -> (String -> Maybe (Set.Set String)) -> Options -> Boolean -> Boolean -> Array String -> String -> S.Stream -> Mode -> Imports -> Dependency -> Effect Imports
dependency _ _ _ _ _ _ _ _ _ state _ | retryWorker state.cache = pure state
dependency fileEdges requested opts external canDelay stack parent s format state dep = do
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
      preResolved = case lookupEdge dep.at fileEdges of
        Just re | re.depMode == mode && re.spec == dep.path -> Just re
        _ -> Nothing
  resultPath <- case preResolved of
    Just re -> pure { path: re.path, configured: re.configured }
    Nothing -> resolveImport state.cache.lookup opts mode parent dep.path
  let path = resultPath.path
      checking = not opts.noCheck || (opts.declaration && not opts.noEmit)
      report cache code message =
        pure (state { cache = cache, errors = A.snoc state.errors { at: dep.at, site: -1, code, message }
                    , bindings = state.bindings <> A.concatMap unresolved dep.names })
  extension <- if checking && mode == NodeImport && path == Nothing then missingExtension parent dep.path else pure Nothing
  let addReceiver acc b = List.Cons (Tuple b.name (Parameter b.ty)) acc
      suggestErrors = not (opts.skipLibCheck && isDeclaration parent)
      fromAmbient cache { surface, index } =
        let refs = linkWithIndex suggestErrors (const Nothing) index cache.shared s (mode /= Bundler) Nothing dep surface
            star = dep.forward && S.lexeme s dep.first == "export" && A.any (\n -> n.local == "*") dep.names
            edge = { key: "@module#" <> dep.path, dep, surface, star }
            nextCache = if A.null refs.added then cache
                        else cache { shared = refs.shared
                                   , sharedDelta = if cache.trackDelta then A.foldl addReceiver cache.sharedDelta refs.added else cache.sharedDelta }
        in state { bindings = state.bindings <> refs.bindings, errors = state.errors <> refs.errors
                 , cache = nextCache, edges = A.snoc state.edges edge }
      ambient cache = Ambient.lookupIndexed dep.path (if attributed then attributes s dep.at else []) cache.registry
  loaded <- case path of
    Nothing | not checking -> pure state
    _ | checking, Nothing <- path, Just found <- ambient state.cache -> pure (fromAmbient state.cache found)
    Just _ | checking, not attributed, Map.member dep.path state.cache.registry
      , Just found <- ambient state.cache -> pure (fromAmbient state.cache found)
    Just file | checking, isJavaScript file, Just found <- ambient state.cache -> pure (fromAmbient state.cache found)
    Nothing | Just d <- extension -> report state.cache d.code d.message
    Nothing | dep.bare -> report state.cache 2882 ("Cannot find module or type declarations for side-effect import of '" <> dep.path <> "'.")
    Nothing -> report state.cache 2307 ("Cannot find module '" <> dep.path <> "' or its corresponding type declarations.")
    Just file -> do
      depInfo <- case preResolved of
        Just re | re.targetKey /= "" -> pure { depPath: re.depPath, key: re.targetKey }
        _ -> do
          dp <- Lookup.canonical state.cache.lookup file
          k <- Lookup.moduleId state.cache.lookup dp
          pure { depPath: dp, key: k }
      let depPath = depInfo.depPath
          key = depInfo.key
      if isJavaScript file then
        if not checking || dep.bare then pure state
        else report state.cache 7016 ("Could not find a declaration file for module '" <> dep.path <> "'. '" <> depPath <> "' implicitly has an 'any' type.")
      else if A.length stack >= 128 then report state.cache 90002 "Module nesting limit exceeded."
      else do
        let inStack = A.elem key stack
            lookupGraphEntry k c = case Map.lookup k c.graphOverlay of
              Just ge -> Just ge
              Nothing -> Map.lookup k c.graph
            blocked = not (Map.member key state.cache.graphOverlay || Map.member key state.cache.graph) && Set.member key state.cache.block
            cycle = inStack || blocked
            waiting = cycle && checking && not dep.bare && Map.isEmpty state.cache.seed
            -- An active importer enters this set together with all of
            -- its callers. Another edge on that frame adds no ancestors.
            mark cache = case A.head stack of
              Just caller | Set.member caller cache.deferred -> cache
              _ -> cache { deferred = deferPath stack cache.deferred }
        loaded <- case lookupGraphEntry key state.cache of
          _ | cycle -> pure state.cache
          -- The target already discovered all its dependencies. Propagate
          -- its deferred status to this root, but keep scanning every edge.
          Just { info: Delayed } | canDelay -> pure state.cache
          Just { info: Delayed, output } ->
            -- Demand during discovery. Re-enter as a dependency so a
            -- second import always finds a fully bound module.
            let known = state.cache
            in loadUsingKnown (Just { path: depPath, key, input: Nothing }) known.graph opts false stack (known { graph = Map.delete key known.graph, graphOverlay = Map.delete key known.graphOverlay }) output.file
          Just _ -> pure state.cache
          Nothing ->
            -- Package imports enter at the real path. Relative imports
            -- inside a package retain their lexical parent, even when
            -- an intermediate directory is itself a symlink.
            let packageEntry = isExternal dep.path file
            in loadUsingKnown (Just { path: depPath, key, input: Nothing }) state.cache.seed opts (external || packageEntry) stack state.cache (if packageEntry then depPath else file)
        let pending = if waiting || isDeferred key loaded then mark loaded else loaded
            cache = if waiting && inStack then
                      let chain = A.cons key (A.takeWhile (_ /= key) stack)
                      in if A.all (\k -> CU.take 1 k == "d") chain then pending
                         else pending { cycles = Set.union pending.cycles (Set.fromFoldable chain) }
                    else pending
            depEntry = if cycle then Map.lookup key cache.seed else lookupGraphEntry key cache
        case depEntry of
          _ | waiting -> pure (state { cache = cache, edges = A.snoc state.edges { key, dep, surface: empty, star: false } })
          _ | cycle && dep.bare -> pure (state { cache = cache })
          Just { info: Script } | checking && not dep.bare -> case ambient cache of
            Just surface -> pure (fromAmbient cache surface)
            Nothing -> report cache 2306 ("File '" <> depPath <> "' is not a module.")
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
                      || (mode == NodeImport && A.any (\n -> n.source == "*" && CU.take 7 n.local == "import(" && not n.typeOnly) dep.names)
            commonJs <- if needsFormat then commonJsDeclaration cache.lookup mode depPath else pure false
            let refs = linkWithIndex suggestErrors requested index cache.shared s commonJs (Just depPath) dep surface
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
    Just file | not resultPath.configured && not typeOnly && not opts.allowImportingTsExtensions && A.elem ts [".ts", ".mts", ".cts"] && not (isJavaScript file) ->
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
