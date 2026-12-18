module Typurs.Demand
  ( Demand(..)
  , EdgeInfo
  , NodeInfo
  , ModulePlan
  , DemandResult
  , analyze
  , stmtDeclName
  , matchesPattern
  ) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Typurs.Parser.Cursor (History, Specifier)
import Typurs.Syntax (ClassMember, Expr(..), Field, FieldKind(..), Param, Stmt(..), Type(..), TypeParam)
import Typurs.Syntax as Syntax

data Demand = NeedAll | NeedSet (Set.Set String)

type EdgeInfo =
  { depAt :: Int
  , target :: Maybe String
  , spec :: String
  , bare :: Boolean
  , forward :: Boolean
  , star :: Boolean
  , names :: Array { at :: Int, source :: String, local :: String }
  }

type NodeInfo =
  { key :: String
  , external :: Boolean
  , declaration :: Boolean
  , contributor :: Boolean
  , pureAmbient :: Boolean
  , pureRefBarrel :: Boolean
  , cleanSyntax :: Boolean
  , ambientNames :: Array String
  , augTargets :: Array String
  , edges :: Array EdgeInfo
  , statements :: Array Stmt
  , history :: Maybe History
  }

type ModulePlan =
  { neededDeps :: Set.Set Int
  , neededSpecAts :: Map.Map Int (Set.Set Int)
  , neededLocals :: Set.Set String
  , wantedExports :: Set.Set String
  , filterBody :: Boolean
  }

type DemandResult =
  { active :: Set.Set String
  , plans :: Map.Map String ModulePlan
  , neededAmbient :: Set.Set String
  , skippedAmbient :: Set.Set String
  }

matchesPattern :: String -> String -> Boolean
matchesPattern pattern spec = case split (Pattern "*") pattern of
  [before, after] ->
    CU.length before + CU.length after <= CU.length spec
      && CU.take (CU.length before) spec == before
      && CU.takeRight (CU.length after) spec == after
  _ -> pattern == spec

stmtDeclName :: Stmt -> Maybe String
stmtDeclName = case _ of
  Alias _ name _ _ _ -> Just name
  Var _ _ name _ _ -> Just name
  Class cls -> Just cls.name
  Function _ name _ _ _ _ _ -> Just name
  _ -> Nothing

isCleanDeclStmt :: Stmt -> Boolean
isCleanDeclStmt = case _ of
  Block [] -> true
  Alias _ _ _ _ _ -> true
  Var _ _ _ _ (Missing _) -> true
  Class cls ->
    case cls.baseExpression of
      Nothing -> A.null cls.decorators && A.null cls.staticBlocks && A.all cleanMember cls.members
      Just _ -> false
  Function _ _ _ _ _ _ body -> A.null body
  _ -> false
  where
  cleanMember :: ClassMember -> Boolean
  cleanMember m = A.null m.decorators && case m.keyExpr, m.value of
    Nothing, Missing _ -> true
    _, _ -> false

-- Collect every type/value root identifier referenced inside a declaration statement.
addRefName :: String -> Set.Set String -> Set.Set String
addRefName name acc =
  let base = Set.insert name acc
  in if CU.take 7 name == "import(" then
       case CU.indexOf (Pattern ")") name of
         Just close ->
           let root = CU.take (close + 1) name
               rest = CU.drop (close + 1) name
               withRoot = Set.insert root base
           in if CU.take 1 rest == "." then
                case A.head (split (Pattern ".") (CU.drop 1 rest)) of
                  Just seg -> Set.insert (root <> "." <> seg) withRoot
                  Nothing -> withRoot
              else withRoot
         Nothing -> base
     else case CU.indexOf (Pattern ".") name of
       Just dot -> Set.insert (CU.take dot name) base
       Nothing -> base

refsInType :: Syntax.Type -> Set.Set String -> Set.Set String
refsInType ty acc = case ty of
  TNamed _ name args ->
    foldl (\s a -> refsInType a.ty s) (addRefName name acc) args
  TQuery _ name _ -> addRefName name acc
  TArray t -> refsInType t acc
  TReadonlyArray t -> refsInType t acc
  TTuple _ ts -> foldl (flip refsInType) acc ts
  TSlot _ _ _ _ t -> refsInType t acc
  TInstantiation t args -> foldl (\s a -> refsInType a.ty s) (refsInType t acc) args
  TKeyOf t -> refsInType t acc
  TIndexed _ o k -> refsInType k (refsInType o acc)
  TConditional _ a b c d -> refsInType d (refsInType c (refsInType b (refsInType a acc)))
  TInference _ _ t -> refsInType t acc
  TMapped m -> refsInType m.value (refsInType m.rename (refsInType m.keys acc))
  TUnion ts -> foldl (flip refsInType) acc ts
  TIntersection ts -> foldl (flip refsInType) acc ts
  TObject fs -> foldl (flip refsInField) acc fs
  TPredicate _ _ _ _ t -> refsInType t acc
  TFunction tps ps ret ->
    refsInType ret (foldl (flip refsInParam) (foldl (flip refsInTypeParam) acc tps) ps)
  TTemplate _ ps -> foldl (\s p -> refsInType p.ty s) acc ps
  TLiteral _ t -> refsInType t acc
  TEnumMember _ _ _ t -> refsInType t acc
  _ -> acc

refsInTypeParam :: TypeParam -> Set.Set String -> Set.Set String
refsInTypeParam tp acc = refsInType tp.defaultType (refsInType tp.constraint acc)

refsInParam :: Param -> Set.Set String -> Set.Set String
refsInParam p acc = refsInType p.ty acc

refsInField :: Field -> Set.Set String -> Set.Set String
refsInField f acc =
  let acc1 = refsInType f.ty acc
  in case f.kind of
    ComputedKey _ t -> refsInType t acc1
    ComputedMethod t -> refsInType t acc1
    IndexKey _ t -> refsInType t acc1
    AccessorKey a -> refsInType a.write (refsInType a.key acc1)
    ClassProperty _ _ info -> refsInType info.write acc1
    _ -> acc1

refsInStmt :: Stmt -> Set.Set String -> Set.Set String
refsInStmt stmt acc = case stmt of
  Alias _ _ tps body _ -> refsInType body.ty (foldl (flip refsInTypeParam) acc tps)
  Var _ _ _ ty _ -> refsInType ty acc
  Class cls ->
    let acc1 = foldl (flip refsInTypeParam) acc cls.params
        acc2 = refsInType cls.parent acc1
        acc3 = foldl (flip refsInType) acc2 cls.implements
    in foldl (\s m -> refsInType m.ty (refsInType m.computed (refsInType m.indexKey s))) acc3 cls.members
  Function _ _ tps ps ret _ _ ->
    refsInType ret (foldl (flip refsInParam) (foldl (flip refsInTypeParam) acc tps) ps)
  _ -> acc

type ImportBinding =
  { depAt :: Int
  , specAt :: Int
  , target :: Maybe String
  , spec :: String
  , source :: String
  , local :: String
  }

type PruneIndex =
  { prunable :: Boolean
  , hasOpaqueStmt :: Boolean
  , hasOpaqueDefault :: Boolean
  , localDecls :: Map.Map String (Array Stmt)
  , directExports :: Set.Set String
  , localReexports :: Map.Map String (Array String)
  , clauseByFrom :: Map.Map Int (Array Specifier)
  , importByLocal :: Map.Map String (Array ImportBinding)
  }

buildPruneIndex :: NodeInfo -> PruneIndex
buildPruneIndex node = case node.history of
  Nothing -> emptyIdx
  Just h ->
    let canPrune = node.declaration && node.external && not node.contributor && node.cleanSyntax
          && List.null h.namespaces
          && not (any (\c -> c.from == -3 || c.from == -4) h.clauses)
    in if not canPrune then emptyIdx
       else
         let hasOpaqueStmt = not (A.all isCleanDeclStmt node.statements)
             addStmt m st = case stmtDeclName st of
               Just nm -> Map.insertWith (<>) nm [st] m
               Nothing -> m
             localDecls = foldl addStmt Map.empty node.statements
             directExports = Set.fromFoldable (map _.name h.exports)
             addClause acc c
               | c.from == -1 =
                   let addSpec m s = Map.insertWith (<>) s.local [s.source] m
                   in acc { localReexports = foldl addSpec acc.localReexports c.names }
               | c.from == -2 =
                   case A.head c.names of
                     Just s | s.source /= "" && s.source /= "default" ->
                       acc { localReexports = Map.insertWith (<>) "default" [s.source] acc.localReexports }
                     _ -> acc { hasOpaqueDefault = true }
               | c.from >= 0 =
                   acc { clauseByFrom = Map.insertWith (<>) c.from c.names acc.clauseByFrom }
               | otherwise = acc
             clauses = foldl addClause { localReexports: Map.empty, hasOpaqueDefault: false, clauseByFrom: Map.empty } h.clauses
             addEdge m e
               | e.bare = m
               | e.forward && Map.member e.depAt clauses.clauseByFrom = m
               | otherwise =
                   foldl (\acc s ->
                     let binding = { depAt: e.depAt, specAt: s.at, target: e.target, spec: e.spec, source: s.source, local: s.local }
                     in Map.insertWith (<>) s.local [binding] acc) m e.names
             importByLocal = foldl addEdge Map.empty node.edges
         in { prunable: true
            , hasOpaqueStmt
            , hasOpaqueDefault: clauses.hasOpaqueDefault
            , localDecls
            , directExports
            , localReexports: clauses.localReexports
            , clauseByFrom: clauses.clauseByFrom
            , importByLocal
            }
  where
  emptyIdx =
    { prunable: false, hasOpaqueStmt: true, hasOpaqueDefault: false
    , localDecls: Map.empty, directExports: Set.empty, localReexports: Map.empty
    , clauseByFrom: Map.empty, importByLocal: Map.empty }

-- Transitively close local declaration references inside one prunable .d.ts file.
closeLocals :: Map.Map String (Array Stmt) -> Set.Set String -> { locals :: Set.Set String, refs :: Set.Set String }
closeLocals localDecls seeds = go (List.fromFoldable seeds) Set.empty Set.empty
  where
  go Nil visited refs = { locals: visited, refs }
  go (Cons head tail) visited refs
    | Set.member head visited = go tail visited refs
    | otherwise =
        let stmts = fromMaybe [] (Map.lookup head localDecls)
            found = foldl (flip refsInStmt) Set.empty stmts
            push q r = if Map.member r localDecls && not (Set.member r visited) then Cons r q else q
            nextQ = foldl push tail found
        in go nextQ (Set.insert head visited) (Set.union refs found)

analyze :: Map.Map String NodeInfo -> Array String -> DemandResult
analyze nodes rootKeys =
  let nodeList = A.fromFoldable (Map.values nodes)
      ambientInfo = foldl collectAmbient { exact: Map.empty, wildcards: [], allPure: Set.empty, allBarrel: Set.empty } nodeList
      seedKeys = foldl collectSeeds (Set.fromFoldable rootKeys) nodeList
      initQueue = map (\k -> { key: k, demand: NeedAll, fromStar: false }) (A.fromFoldable seedKeys)
      initState = { demanded: Map.empty, active: Set.empty, triggeredAmbient: Set.empty, checkedSpecs: Set.empty, pruneCache: Map.empty }
      final = runWorklist ambientInfo initQueue initState
      plans = foldl (buildPlan final.pruneCache final.active) Map.empty (Map.toUnfoldable final.demanded :: Array (Tuple String Demand))
      skippedAmbient = Set.union ambientInfo.allBarrel (Set.difference ambientInfo.allPure final.triggeredAmbient)
  in { active: final.active
     , plans
     , neededAmbient: final.triggeredAmbient
     , skippedAmbient
     }
  where
  collectAmbient acc n
    | n.pureRefBarrel = acc { allBarrel = Set.insert n.key acc.allBarrel }
    | n.pureAmbient =
        let addName st nm =
              if CU.contains (Pattern "*") nm then
                st { wildcards = A.snoc st.wildcards { pattern: nm, key: n.key } }
              else
                st { exact = Map.insertWith (<>) nm [n.key] st.exact }
            acc' = foldl addName acc n.ambientNames
        in acc' { allPure = Set.insert n.key acc'.allPure }
    | otherwise = acc

  collectSeeds acc n =
    let isSeed = not n.external || not n.declaration || not n.cleanSyntax
          || (n.contributor && not n.pureAmbient && not n.pureRefBarrel)
        acc1 = if isSeed then Set.insert n.key acc else acc
    in if isSeed then foldl (flip Set.insert) acc1 n.augTargets else acc1

  triggerSpec ambientInfo spec st queue =
    if Set.member spec st.checkedSpecs then { st, queue }
    else
      let exactHits = fromMaybe [] (Map.lookup spec ambientInfo.exact)
          wildHits = A.mapMaybe (\w -> if matchesPattern w.pattern spec then Just w.key else Nothing) ambientInfo.wildcards
          hits = exactHits <> wildHits
          addHit acc k =
            if Set.member k acc.st.triggeredAmbient then acc
            else { st: acc.st { triggeredAmbient = Set.insert k acc.st.triggeredAmbient }
                 , queue: Cons { key: k, demand: NeedAll, fromStar: false } acc.queue }
          res = foldl addHit { st: st { checkedSpecs = Set.insert spec st.checkedSpecs }, queue } hits
      in res

  enqueueEdge ambientInfo target spec demand fromStar acc = case target of
    Just depKey -> acc { queue = Cons { key: depKey, demand, fromStar } acc.queue }
    Nothing -> triggerSpec ambientInfo spec acc.st acc.queue

  propagateAllEdge ambientInfo e acc
    | e.bare = acc
    | otherwise =
        let demand = if e.star || A.null e.names || A.any (\s -> s.source == "*" || s.source == "=") e.names
                     then NeedAll
                     else NeedSet (Set.fromFoldable (map _.source e.names))
        in enqueueEdge ambientInfo e.target e.spec demand false acc

  runWorklist ambientInfo initItems initState =
    loop (List.fromFoldable initItems) initState
    where
    loop Nil st = st
    loop (Cons { key, demand: incoming, fromStar } rest) st = case Map.lookup key nodes of
      Nothing -> loop rest st
      Just node ->
        let prev = Map.lookup key st.demanded
            delta = case prev, incoming of
              Just NeedAll, _ -> Nothing
              _, NeedAll -> Just NeedAll
              Nothing, NeedSet ns -> if Set.isEmpty ns then Nothing else Just (NeedSet ns)
              Just (NeedSet old), NeedSet ns ->
                let fresh = Set.difference ns old
                in if Set.isEmpty fresh then Nothing else Just (NeedSet fresh)
        in case delta of
          Nothing ->
            let st1 = if not fromStar && not (Set.member key st.active)
                      then st { active = Set.insert key st.active }
                      else st
            in loop rest st1
          Just NeedAll ->
            let st1 = st { demanded = Map.insert key NeedAll st.demanded, active = Set.insert key st.active }
                step = foldl (flip (propagateAllEdge ambientInfo)) { st: st1, queue: rest } node.edges
            in loop step.queue step.st
          Just (NeedSet freshNames) ->
            let got = case Map.lookup key st.pruneCache of
                  Just cached -> { idx: cached, pruneCache: st.pruneCache }
                  Nothing ->
                    let built = buildPruneIndex node
                    in { idx: built, pruneCache: Map.insert key built st.pruneCache }
                idx = got.idx
                st0 = st { pruneCache = got.pruneCache }
            in if not idx.prunable then
                 let st1 = st0 { demanded = Map.insert key NeedAll st0.demanded, active = Set.insert key st0.active }
                     step = foldl (flip (propagateAllEdge ambientInfo)) { st: st1, queue: rest } node.edges
                 in loop step.queue step.st
               else
                 let mergedNames = case prev of
                       Just (NeedSet old) -> Set.union old freshNames
                       _ -> freshNames
                     hasExplicitDefault = Set.member "default" idx.directExports
                       || Map.member "default" idx.localReexports
                       || any (A.any (\s -> s.local == "default")) idx.clauseByFrom
                     syntheticDefault = not fromStar && Set.member "default" freshNames && not hasExplicitDefault
                     opaqueDefault = idx.hasOpaqueDefault && Set.member "default" freshNames
                     -- Find matched direct exports, local re-exports, and forward re-exports.
                     directHits = A.filter (\w -> Set.member w idx.directExports) (Set.toUnfoldable freshNames :: Array String)
                     reexportTargets = A.concatMap (\w -> fromMaybe [] (Map.lookup w idx.localReexports)) (Set.toUnfoldable freshNames :: Array String)
                     localSeedArr = directHits <> A.filter (\r -> Map.member r idx.localDecls) reexportTargets
                     importReexportNames = A.filter (\r -> Map.member r idx.importByLocal) reexportTargets
                     needsOpaque = syntheticDefault || opaqueDefault || (not (A.null localSeedArr) && idx.hasOpaqueStmt)
                 in if needsOpaque then
                      let st1 = st0 { demanded = Map.insert key NeedAll st0.demanded, active = Set.insert key st0.active }
                          step = foldl (flip (propagateAllEdge ambientInfo)) { st: st1, queue: rest } node.edges
                      in loop step.queue step.st
                    else
                      let closed = if A.null localSeedArr then { locals: Set.empty, refs: Set.empty }
                                   else closeLocals idx.localDecls (Set.fromFoldable localSeedArr)
                          neededImportLocals = Set.union (Set.fromFoldable importReexportNames) closed.refs
                          importBindings = A.concatMap (\nm -> fromMaybe [] (Map.lookup nm idx.importByLocal))
                            (Set.toUnfoldable neededImportLocals :: Array String)
                          propagateBinding acc b =
                            let dem = if b.source == "*" || b.source == "=" then NeedAll else NeedSet (Set.singleton b.source)
                            in enqueueEdge ambientInfo b.target b.spec dem false acc
                          -- Forward re-export edges (`export { a as b } from` and `export * from`)
                          propagateForward acc e
                            | not e.forward = acc
                            | e.star =
                                let starNames = Set.delete "default" freshNames
                                in if Set.isEmpty starNames then acc
                                   else
                                     let next = enqueueEdge ambientInfo e.target e.spec (NeedSet starNames) true acc.res
                                     in { res: next, matched: true }
                            | otherwise = case Map.lookup e.depAt idx.clauseByFrom of
                                Nothing -> acc
                                Just specs ->
                                  let hits = A.filter (\s -> Set.member s.local freshNames) specs
                                  in if A.null hits then acc
                                     else
                                       let dem = if A.any (\s -> s.source == "*" || s.source == "=") hits
                                                 then NeedAll
                                                 else NeedSet (Set.fromFoldable (map _.source hits))
                                           next = enqueueEdge ambientInfo e.target e.spec dem false acc.res
                                       in { res: next, matched: true }
                          hadDirectOrLocal = not (A.null localSeedArr) || not (A.null importReexportNames)
                          st1 = st0 { demanded = Map.insert key (NeedSet mergedNames) st0.demanded }
                          step1 = foldl propagateBinding { st: st1, queue: rest } importBindings
                          step2 = foldl propagateForward { res: step1, matched: hadDirectOrLocal } node.edges
                          stFinal = if not fromStar || step2.matched then step2.res.st { active = Set.insert key step2.res.st.active }
                                    else step2.res.st
                      in loop step2.res.queue stFinal

  buildPlan pruneMap activeSet acc (Tuple key demand) = case demand, Map.lookup key nodes, Map.lookup key pruneMap of
    NeedSet wanted, Just node, Just idx | Set.member key activeSet && idx.prunable ->
      let directHits = A.filter (\w -> Set.member w idx.directExports) (Set.toUnfoldable wanted :: Array String)
          reexportTargets = A.concatMap (\w -> fromMaybe [] (Map.lookup w idx.localReexports)) (Set.toUnfoldable wanted :: Array String)
          localSeeds = Set.fromFoldable (directHits <> A.filter (\r -> Map.member r idx.localDecls) reexportTargets)
      in if idx.hasOpaqueStmt && not (Set.isEmpty localSeeds) then acc
         else
           let closed = if Set.isEmpty localSeeds then { locals: Set.empty, refs: Set.empty }
                        else closeLocals idx.localDecls localSeeds
               neededImportLocals = Set.union (Set.fromFoldable (A.filter (\r -> Map.member r idx.importByLocal) reexportTargets)) closed.refs
               addImportBinding st b =
                 { deps: Set.insert b.depAt st.deps
                 , specs: Map.insertWith Set.union b.depAt (Set.singleton b.specAt) st.specs }
               bindings = A.concatMap (\nm -> fromMaybe [] (Map.lookup nm idx.importByLocal))
                 (Set.toUnfoldable neededImportLocals :: Array String)
               s1 = foldl addImportBinding { deps: Set.empty, specs: Map.empty } bindings
               addForward st e
                 | not e.forward = st
                 | e.star =
                     let keep = case e.target of
                           Just tk -> Set.member tk activeSet
                           Nothing -> true
                     in if keep then st { deps = Set.insert e.depAt st.deps } else st
                 | otherwise = case Map.lookup e.depAt idx.clauseByFrom of
                     Nothing -> st
                     Just specs ->
                       let hits = A.filter (\s -> Set.member s.local wanted) specs
                       in if A.null hits then st
                          else { deps: Set.insert e.depAt st.deps
                               , specs: Map.insertWith Set.union e.depAt (Set.fromFoldable (map _.at hits)) st.specs }
               s2 = foldl addForward s1 node.edges
               plan =
                 { neededDeps: s2.deps
                 , neededSpecAts: s2.specs
                 , neededLocals: closed.locals
                 , wantedExports: wanted
                 , filterBody: true
                 }
           in Map.insert key plan acc
    _, _, _ -> acc
