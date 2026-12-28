module Typurs.Demand
  ( MemberDemand(..)
  , Demand(..)
  , EdgeInfo
  , Precomputed
  , MaterializedAmbient
  , emptyPrecomputed
  , precompute
  , precomputeLazyDecl
  , precomputeLazyAmbient
  , prepareMaterializedAmbient
  , NodeInfo
  , ModulePlan
  , AmbientBlockPlan
  , DemandResult
  , AmbientPrep
  , CoreDemand
  , PreScanEntry
  , prepare
  , scanKeys
  , scanKeysFor
  , needsAmbientScan
  , needsSeedMentionScan
  , scanNode
  , scanMentions
  , withScanMentions
  , mergeScanEntry
  , analyzePreparedCore
  , analyzePreparedCoreWith
  , analyzePreparedCoreEff
  , corePlanCount
  , coreMaterialized
  , buildPlanRange
  , finishPlans
  , analyzePrepared
  , analyze
  , stmtDeclName
  , collectAstTokens
  , hasEvaluatedDecls
  , matchesPattern
  ) where

import Prelude
import Control.Monad.ST (ST)
import Control.Monad.ST as ST
import Control.Monad.ST.Class (liftST)
import Control.Monad.ST.Global (Global)
import Control.Monad.ST.Ref as STRef
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (all, any, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, maybe)
import Data.Set as Set
import Data.String (Pattern(..), contains, split)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Typurs.Literal (unquote)
import Typurs.NameIndex as Names
import Typurs.Parser.Cursor (History, Namespace(..), Specifier, history)
import Typurs.Parser.DeclIndex (DeclIndex, alwaysNeededGlobals)
import Typurs.Scanner as S
import Typurs.Syntax (ClassMember, Expr(..), Field, FieldKind(..), Stmt(..), Type(..), TypeParam)
import Typurs.Syntax as Syntax

data MemberDemand = AllMembers | SubMembers (Map.Map String MemberDemand)

data Demand = NeedAll | NeedMap (Map.Map String MemberDemand)

type EdgeInfo =
  { depAt :: Int
  , target :: Maybe String
  , targetIdx :: Int
  , spec :: String
  , bare :: Boolean
  , forward :: Boolean
  , star :: Boolean
  , typeOnly :: Boolean
  , names :: Array { at :: Int, source :: String, local :: String }
  }

type NodeInfo r =
  { key :: String
  , external :: Boolean
  , declaration :: Boolean
  , isScript :: Boolean
  , contributor :: Boolean
  , pureAmbient :: Boolean
  , pureRefBarrel :: Boolean
  , pureUmd :: Boolean
  , cleanSyntax :: Boolean
  , ambientNames :: Array String
  , umdNames :: Array String
  , augTargets :: Array String
  , hasGlobalAccess :: Boolean
  , edges :: Array EdgeInfo
  , pre :: Precomputed
  | r
  }

type PreImportBinding =
  { depAt :: Int
  , specAt :: Int
  , edgeIdx :: Int
  , spec :: String
  , source :: String
  , local :: String
  }

type PreRef =
  { localRootIds :: Array Int
  , impBareIds :: Array Int
  , impQualIds :: Array (Tuple Int MemberDemand)
  , roots :: Array String
  , bare :: Array String
  , qualified :: Array (Tuple String MemberDemand)
  , guardHits :: Array String
  , free :: Array String
  }

type PrePrune =
  { prunable :: Boolean
  , hasGlobalBlock :: Boolean
  , globalBaseRefs :: PreRef
  , hasOpaqueStmt :: Boolean
  , hasOpaqueDefault :: Boolean
  , hasExplicitDefault :: Boolean
  , hasPreRefs :: Boolean
  , localDecls :: Map.Map String (List.List Stmt)
  , localNs :: Map.Map String (List.List Namespace)
  , localIdIdx :: Names.Index Int
  , localIdNames :: Array String
  , localIsNs :: Array Boolean
  , cleanNsDecls :: Map.Map String (Map.Map String (List.List Stmt))
  , declRefsArr :: Array (Maybe PreRef)
  , nsRefsArr :: Array (Maybe PreRef)
  , lazyStream :: Maybe S.Stream
  , declSpansArr :: Array (Array { lo :: Int, hi :: Int })
  , directExports :: Set.Set String
  , directExportsIdx :: Names.Index Unit
  , localReexports :: Map.Map String (Array String)
  , localReexportsIdx :: Names.Index (Array String)
  , clauseByFrom :: Map.Map Int (Array Specifier)
  , knownExports :: Maybe (Set.Set String)
  , knownExportsIdx :: Maybe (Names.Index Unit)
  , importByLocal :: Map.Map String (Array PreImportBinding)
  , importIdIdx :: Names.Index Int
  , importIdNames :: Array String
  , importBindingsArr :: Array (Array PreImportBinding)
  , forwardEdgeIndices :: Array Int
  }

type NarrowInfo =
  { refs :: RefAcc
  , exported :: Set.Set String
  }

data PreNarrow
  = PreNarrowPending
  | PreNarrowDone (Maybe NarrowInfo)

type PreBlockGlobal =
  { globalDecls :: Map.Map String (List.List Stmt)
  , nsDecls :: Map.Map String (Map.Map String (List.List Stmt))
  , unprunableNs :: Map.Map String (List.List Namespace)
  , triggerToSeeds :: Map.Map String (Array String)
  }

type PreExportAssign =
  { target :: String
  , nsBodyDecls :: Map.Map String (List.List Stmt)
  , nsChildDecls :: Map.Map String (List.List Namespace)
  , nsReexports :: Map.Map String (Array String)
  }

type PreAmbientBlock =
  { blockAt :: Int
  , spec :: String
  , hasGlobal :: Boolean
  , symbolPrunable :: Boolean
  , forwardAssign :: Maybe { depAt :: Int, local :: String }
  , exportAssign :: Maybe PreExportAssign
  , explicit :: Boolean
  , hasOpaqueDefault :: Boolean
  , hasExplicitDefault :: Boolean
  , hasPreRefs :: Boolean
  , localDecls :: Map.Map String (List.List Stmt)
  , localNs :: Map.Map String (List.List Namespace)
  , localDeclsIdx :: Names.Index Unit
  , localNsIdx :: Names.Index Unit
  , declRefs :: Names.Index PreRef
  , nsRefs :: Names.Index PreRef
  , directExports :: Set.Set String
  , localReexports :: Map.Map String (Array String)
  , clauseByFrom :: Map.Map Int (Array Specifier)
  , selfImports :: Map.Map String (Array String)
  , basePlan :: AmbientBlockPlan
  , baseRefs :: RefAcc
  , keptDepAts :: Set.Set Int
  , guardedDepAts :: Set.Set Int
  , inlineDepAts :: Set.Set Int
  , forwardDepAts :: Set.Set Int
  , allDepAts :: Set.Set Int
  , guardNames :: Array String
  , globalPrune :: Maybe PreBlockGlobal
  }

type PreAmbientFile =
  { blocks :: Map.Map Int PreAmbientBlock
  , allManaged :: Boolean
  , cleanOuter :: Boolean
  , outerDepAts :: Set.Set Int
  , outerDecls :: Map.Map String (List.List Stmt)
  , outerTriggerToSeeds :: Map.Map String (Array String)
  , canPruneGlobals :: Boolean
  }

type PreGlobalPrune =
  { isScript :: Boolean
  , triggerToSeeds :: Map.Map String (Array String)
  , localDecls :: Map.Map String (List.List Stmt)
  , globalDecls :: Map.Map String (List.List Stmt)
  , nsDecls :: Map.Map String (Map.Map String (List.List Stmt))
  , unprunableNs :: Map.Map String (List.List Namespace)
  , importByLocal :: Map.Map String (Array PreImportBinding)
  }

newtype Precomputed = Precomputed
  { prune :: PrePrune
  , narrow :: PreNarrow
  , ambient :: Maybe PreAmbientFile
  , lazyGlobals :: Maybe (Array String)
  , globalPrune :: Maybe PreGlobalPrune
  , lazyPending :: Boolean
  }

emptyPreRef :: PreRef
emptyPreRef = { localRootIds: [], impBareIds: [], impQualIds: [], roots: [], bare: [], qualified: [], guardHits: [], free: [] }

emptyPrePrune :: PrePrune
emptyPrePrune =
  { prunable: false, hasGlobalBlock: false, globalBaseRefs: emptyPreRef
  , hasOpaqueStmt: true, hasOpaqueDefault: false, hasExplicitDefault: false, hasPreRefs: false
  , localDecls: Map.empty, localNs: Map.empty
  , localIdIdx: Names.fromPairs [], localIdNames: [], localIsNs: []
  , cleanNsDecls: Map.empty, declRefsArr: [], nsRefsArr: []
  , lazyStream: Nothing, declSpansArr: []
  , directExports: Set.empty, directExportsIdx: Names.fromPairs []
  , localReexports: Map.empty, localReexportsIdx: Names.fromPairs []
  , clauseByFrom: Map.empty, knownExports: Nothing, knownExportsIdx: Nothing
  , importByLocal: Map.empty, importIdIdx: Names.fromPairs [], importIdNames: [], importBindingsArr: []
  , forwardEdgeIndices: [] }

emptyPrecomputed :: Precomputed
emptyPrecomputed = Precomputed
  { prune: emptyPrePrune
  , narrow: PreNarrowDone Nothing
  , ambient: Nothing
  , lazyGlobals: Nothing
  , globalPrune: Nothing
  , lazyPending: false
  }

precomputeLazyAmbient :: Array String -> Precomputed
precomputeLazyAmbient gs
  | A.null gs = emptyPrecomputed
  | otherwise = Precomputed
      { prune: emptyPrePrune
      , narrow: PreNarrowDone Nothing
      , ambient: Nothing
      , lazyGlobals: Just gs
      , globalPrune: Nothing
      , lazyPending: true
      }

type ModulePlan =
  { neededDeps :: Set.Set Int
  , neededSpecAts :: Map.Map Int (Set.Set Int)
  , neededLocals :: Set.Set String
  , neededNamespaces :: Set.Set String
  , neededGlobalDecls :: Maybe (Set.Set String)
  , neededNsMembers :: Map.Map String (Set.Set String)
  , wantedExports :: Set.Set String
  , filterBody :: Boolean
  }

type AmbientBlockPlan =
  { skipBlock :: Boolean
  , explicit :: Boolean
  , neededLocals :: Set.Set String
  , neededNamespaces :: Set.Set String
  , neededNsMembers :: Map.Map String (Set.Set String)
  , neededGlobalDecls :: Maybe (Set.Set String)
  , neededGlobalNs :: Set.Set String
  , neededGlobalNsMembers :: Map.Map String (Set.Set String)
  , neededDeps :: Set.Set Int
  , neededSpecAts :: Map.Map Int (Set.Set Int)
  , wantedExports :: Set.Set String
  , filterExports :: Boolean
  }

type DemandResult =
  { active :: Set.Set String
  , plans :: Map.Map String ModulePlan
  , ambientPlans :: Map.Map String (Map.Map Int AmbientBlockPlan)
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
  ImportAlias a -> Just a.name
  _ -> Nothing

isCleanConstExpr :: Expr -> Boolean
isCleanConstExpr = case _ of
  Missing _ -> true
  Literal _ _ _ -> true
  Identifier _ _ -> true
  Member _ base _ -> isCleanConstExpr base
  Unary _ _ inner -> isCleanConstExpr inner
  Binary _ _ _ l r -> isCleanConstExpr l && isCleanConstExpr r
  Cast _ inner _ -> isCleanConstExpr inner
  Satisfies _ inner _ -> isCleanConstExpr inner
  Instantiation _ inner _ -> isCleanConstExpr inner
  _ -> false

isCleanDeclStmt :: Stmt -> Boolean
isCleanDeclStmt = case _ of
  Block [] -> true
  Alias _ _ _ _ _ -> true
  Var _ _ _ _ init -> isCleanConstExpr init
  Class cls ->
    case cls.baseExpression of
      Nothing -> A.null cls.decorators && A.null cls.staticBlocks && A.all cleanMember cls.members
      Just _ -> false
  Function _ _ _ ps _ _ body -> A.null body && A.all (\p -> case p.pattern of
    Nothing -> true
    Just _ -> false) ps
  ImportAlias _ -> true
  Expression (Unary _ "default" (Identifier _ _)) -> true
  _ -> false
  where
  cleanMember :: ClassMember -> Boolean
  cleanMember m = A.null m.decorators && case m.keyExpr of
    Nothing -> isCleanConstExpr m.value
    Just _ -> false

type RefAcc =
  { roots :: Set.Set String
  , bare :: Set.Set String
  , qualified :: Map.Map String MemberDemand
  , guardHits :: Set.Set String
  , free :: Set.Set String
  , fresh :: List.List String
  }

emptyRefs :: RefAcc
emptyRefs = { roots: Set.empty, bare: Set.empty, qualified: Map.empty, guardHits: Set.empty, free: Set.empty, fresh: Nil }

unionRefs :: RefAcc -> RefAcc -> RefAcc
unionRefs a b
  | Set.isEmpty a.roots && Set.isEmpty a.guardHits && Set.isEmpty a.free = b { fresh = Nil }
  | Set.isEmpty b.roots && Set.isEmpty b.guardHits && Set.isEmpty b.free = a { fresh = Nil }
  | otherwise =
      { roots: Set.union a.roots b.roots
      , bare: Set.union a.bare b.bare
      , qualified: Map.unionWith mergeMember a.qualified b.qualified
      , guardHits: Set.union a.guardHits b.guardHits
      , free: Set.union a.free b.free
      , fresh: Nil
      }

toPreRef :: RefAcc -> PreRef
toPreRef r =
  { localRootIds: []
  , impBareIds: []
  , impQualIds: []
  , roots: Set.toUnfoldable r.roots
  , bare: Set.toUnfoldable r.bare
  , qualified: Map.toUnfoldable r.qualified
  , guardHits: Set.toUnfoldable r.guardHits
  , free: Set.toUnfoldable r.free
  }

toSplitPreRef :: Names.Index Int -> Names.Index Int -> RefAcc -> PreRef
toSplitPreRef localIdIdx importIdIdx r =
  let hasImp = not (Names.isEmpty importIdIdx)
      rootsArr = Set.toUnfoldable r.roots :: Array String
      localRootIds = A.mapMaybe (\nm -> Names.lookup nm localIdIdx) rootsArr
      impBareIds =
        if not hasImp then []
        else A.mapMaybe (\nm -> case Names.lookup nm importIdIdx of
          Nothing -> Nothing
          Just iid ->
            if Set.member nm r.bare then Just iid
            else case Map.lookup nm r.qualified of
              Nothing -> Just iid
              Just AllMembers -> Just iid
              Just (SubMembers _) -> Nothing) rootsArr
      impQualIds =
        if not hasImp || Map.isEmpty r.qualified then []
        else A.mapMaybe (\(Tuple nm md) ->
          if Set.member nm r.bare then Nothing
          else case md of
            AllMembers -> Nothing
            SubMembers _ -> map (\iid -> Tuple iid md) (Names.lookup nm importIdIdx)) (Map.toUnfoldable r.qualified :: Array (Tuple String MemberDemand))
  in { localRootIds
     , impBareIds
     , impQualIds
     , roots: []
     , bare: []
     , qualified: []
     , guardHits: Set.toUnfoldable r.guardHits
     , free: Set.toUnfoldable r.free
     }

isEmptyPreRef :: PreRef -> Boolean
isEmptyPreRef r = A.null r.localRootIds && A.null r.impBareIds && A.null r.impQualIds && A.null r.roots && A.null r.guardHits && A.null r.free

emptyPreRefIdx :: Names.Index PreRef
emptyPreRefIdx = Names.fromPairs []

buildPreRefMap :: forall a. (a -> RefAcc) -> Map.Map String a -> Names.Index PreRef
buildPreRefMap f m =
  Names.fromPairs $ A.fromFoldable $
    foldlWithIndex (\k acc v ->
      let pr = toPreRef (f v)
      in if isEmptyPreRef pr then acc else Cons (Tuple k pr) acc) Nil m

buildSplitPreRefArr :: forall a. Int -> Names.Index Int -> Names.Index Int -> (a -> RefAcc) -> Map.Map String a -> Array (Maybe PreRef)
buildSplitPreRefArr nLocals localIdIdx importIdIdx f m = ST.run do
  arr <- STA.unsafeThaw (A.replicate nLocals (Nothing :: Maybe PreRef))
  stForList (Map.toUnfoldable m :: List.List (Tuple String a)) \(Tuple k v) ->
    case Names.lookup k localIdIdx of
      Nothing -> pure unit
      Just lid -> do
        let pr = toSplitPreRef localIdIdx importIdIdx (f v)
        when (not (isEmptyPreRef pr)) (void (STA.poke lid (Just pr) arr))
  STA.unsafeFreeze arr

mergePreRefWith :: Boolean -> Names.Index Int -> PreRef -> RefAcc -> RefAcc
mergePreRefWith hasUmd umdCombinedIdx pre acc
  | A.null pre.roots && A.null pre.guardHits && (not hasUmd || A.null pre.free) = acc
  | otherwise =
      let nRoots = A.length pre.roots
          goRoots i rs fr
            | i >= nRoots = { roots: rs, fresh: fr }
            | otherwise = case A.index pre.roots i of
                Nothing -> { roots: rs, fresh: fr }
                Just r ->
                  if Set.member r rs then goRoots (i + 1) rs fr
                  else goRoots (i + 1) (Set.insert r rs) (Cons r fr)
          rRes = if nRoots == 0 then { roots: acc.roots, fresh: acc.fresh } else goRoots 0 acc.roots acc.fresh
          bare' = if A.null pre.bare then acc.bare
                  else foldl (flip Set.insert) acc.bare pre.bare
          qual' = if A.null pre.qualified then acc.qualified
                  else foldl (\m (Tuple k v) -> Map.insertWith mergeMember k v m) acc.qualified pre.qualified
          guards' = if A.null pre.guardHits then acc.guardHits
                    else foldl (flip Set.insert) acc.guardHits pre.guardHits
          free' = if not hasUmd || A.null pre.free then acc.free
                  else foldl (\s nm -> case Names.lookup nm umdCombinedIdx of
                    Nothing -> s
                    Just 2 -> Set.insert ("@ns#" <> nm) s
                    Just 3 -> Set.insert ("@ns#" <> nm) (Set.insert nm s)
                    Just _ -> Set.insert nm s) acc.free pre.free
      in { roots: rRes.roots, bare: bare', qualified: qual', guardHits: guards', free: free', fresh: rRes.fresh }

mergeSplitPreRefWithIds :: Boolean -> Names.Index Int -> Array String -> Array String -> PreRef -> RefAcc -> RefAcc
mergeSplitPreRefWithIds hasUmd umdCombinedIdx localIdNames importIdNames pre acc
  | A.null pre.impBareIds && A.null pre.impQualIds && A.null pre.roots && A.null pre.guardHits && (not hasUmd || (A.null pre.free && A.null pre.localRootIds)) = acc
  | otherwise =
      let roots0 = if A.null pre.roots then acc.roots
                   else foldl (flip Set.insert) acc.roots pre.roots
          roots1 = if A.null pre.impBareIds then roots0
                   else foldl (\s iid -> case A.index importIdNames iid of
                     Just nm -> Set.insert nm s
                     Nothing -> s) roots0 pre.impBareIds
          roots' = if A.null pre.impQualIds then roots1
                   else foldl (\s (Tuple iid _) -> case A.index importIdNames iid of
                     Just nm -> Set.insert nm s
                     Nothing -> s) roots1 pre.impQualIds
          bare0 = if A.null pre.bare then acc.bare
                  else foldl (flip Set.insert) acc.bare pre.bare
          bare' = if A.null pre.impBareIds then bare0
                  else foldl (\s iid -> case A.index importIdNames iid of
                    Just nm -> Set.insert nm s
                    Nothing -> s) bare0 pre.impBareIds
          qual0 = if A.null pre.qualified then acc.qualified
                  else foldl (\m (Tuple k v) -> Map.insertWith mergeMember k v m) acc.qualified pre.qualified
          qual' = if A.null pre.impQualIds then qual0
                  else foldl (\m (Tuple iid v) -> case A.index importIdNames iid of
                    Just nm -> Map.insertWith mergeMember nm v m
                    Nothing -> m) qual0 pre.impQualIds
          guards' = if A.null pre.guardHits then acc.guardHits
                    else foldl (flip Set.insert) acc.guardHits pre.guardHits
          free0 = if not hasUmd || A.null pre.free then acc.free
                  else foldl (\s nm -> case Names.lookup nm umdCombinedIdx of
                    Nothing -> s
                    Just 2 -> Set.insert ("@ns#" <> nm) s
                    Just 3 -> Set.insert ("@ns#" <> nm) (Set.insert nm s)
                    Just _ -> Set.insert nm s) acc.free pre.free
          free' = if not hasUmd || A.null pre.localRootIds then free0
                  else foldl (\s rid -> case A.index localIdNames rid of
                    Nothing -> s
                    Just nm -> case Names.lookup nm umdCombinedIdx of
                      Nothing -> s
                      Just 2 -> Set.insert ("@ns#" <> nm) s
                      Just 3 -> Set.insert ("@ns#" <> nm) (Set.insert nm s)
                      Just _ -> Set.insert nm s) free0 pre.localRootIds
      in { roots: roots', bare: bare', qualified: qual', guardHits: guards', free: free', fresh: Nil }

addRoot :: String -> RefAcc -> RefAcc
addRoot name acc =
  if Set.member name acc.roots then acc
  else acc { roots = Set.insert name acc.roots, fresh = Cons name acc.fresh }

addBareRef :: String -> RefAcc -> RefAcc
addBareRef name acc =
  let acc1 = addRoot name acc
  in if Set.member name acc1.bare then acc1
     else acc1 { bare = Set.insert name acc1.bare }

pathToDemand :: Array String -> MemberDemand
pathToDemand segs = case A.uncons segs of
  Nothing -> AllMembers
  Just { head, tail } ->
    if head == "" then AllMembers
    else SubMembers (Map.singleton head (pathToDemand tail))

addQualifiedSingle :: String -> String -> RefAcc -> RefAcc
addQualifiedSingle root seg acc
  | seg == "" = addRoot root acc
  | Set.member root acc.bare = acc
  | otherwise = case Map.lookup root acc.qualified of
      Just AllMembers -> acc
      Just (SubMembers m) -> case Map.lookup seg m of
        Just AllMembers -> acc
        _ ->
          let acc1 = addRoot root acc
          in acc1 { qualified = Map.insert root (SubMembers (Map.insert seg AllMembers m)) acc1.qualified }
      Nothing ->
        let acc1 = addRoot root acc
        in acc1 { qualified = Map.insert root (SubMembers (Map.singleton seg AllMembers)) acc1.qualified }

addQualifiedPath :: String -> Array String -> RefAcc -> RefAcc
addQualifiedPath root segs acc
  | A.null segs = addBareRef root acc
  | Set.member root acc.bare = acc
  | otherwise = case segs of
      [seg] -> addQualifiedSingle root seg acc
      _ -> case Map.lookup root acc.qualified of
        Just AllMembers -> acc
        _ ->
          let md = pathToDemand segs
              acc1 = addRoot root acc
          in acc1 { qualified = Map.alter (Just <<< case _ of
                      Nothing -> md
                      Just old -> mergeMember old md) root acc1.qualified }

-- Collect every type/value root identifier referenced inside a declaration statement,
-- distinguishing bare uses (`v`, `typeof v`) from qualified member accesses (`v.Foo`, `z.core.$ZodType`).
addRefName :: String -> RefAcc -> RefAcc
addRefName name acc =
  if CU.take 7 name == "import(" then
    let acc0 = addRoot name acc
    in case CU.indexOf (Pattern ")") name of
         Just close ->
           let root = CU.take (close + 1) name
               rest = CU.drop (close + 1) name
           in if CU.take 1 rest == "." then
                let segs = A.filter (_ /= "") (split (Pattern ".") (CU.drop 1 rest))
                in case A.head segs of
                     Just seg -> addRoot (root <> "." <> seg) (addQualifiedPath root segs acc0)
                     Nothing -> addBareRef root acc0
              else addBareRef root acc0
         Nothing -> addBareRef name acc0
  else case CU.indexOf (Pattern ".") name of
    Just dot ->
      let root = CU.take dot name
          rest = CU.drop (dot + 1) name
          segs = A.filter (_ /= "") (split (Pattern ".") rest)
      in if A.null segs then addRoot root acc
         else addQualifiedPath root segs acc
    Nothing -> addBareRef name acc

data TrackMode
  = TrackAll
  | TrackIndex (Names.Index Unit)

type ScanCfg =
  { track :: TrackMode
  , collectFree :: Boolean
  , hasGuards :: Boolean
  , minGuardLen :: Int
  , maxGuardLen :: Int
  , guardIdx :: Names.Index Unit
  , guardArr :: Array String
  }

emptyIndex :: Names.Index Unit
emptyIndex = Names.fromPairs []

mapKeysList :: forall v. List.List String -> Map.Map String v -> List.List String
mapKeysList = foldlWithIndex (\k acc _ -> Cons k acc)

indexFromNames :: Array String -> Names.Index Unit
indexFromNames = Names.fromKeys

trackedArrayCfg :: Array String -> ScanCfg
trackedArrayCfg xs =
  { track: TrackIndex (indexFromNames xs), collectFree: false, hasGuards: false, minGuardLen: 0, maxGuardLen: 0, guardIdx: emptyIndex, guardArr: [] }

trackedFreeCfg :: Array String -> ScanCfg
trackedFreeCfg xs =
  { track: TrackIndex (indexFromNames xs), collectFree: true, hasGuards: false, minGuardLen: 0, maxGuardLen: 0, guardIdx: emptyIndex, guardArr: [] }

trackedSetCfg :: Set.Set String -> ScanCfg
trackedSetCfg s = trackedArrayCfg (Set.toUnfoldable s :: Array String)

addFree :: ScanCfg -> String -> RefAcc -> RefAcc
addFree cfg name acc
  | not cfg.collectFree || name == "" || Set.member name acc.free = acc
  | otherwise = acc { free = Set.insert name acc.free }

addFreeBare :: ScanCfg -> String -> RefAcc -> RefAcc
addFreeBare cfg name acc
  | not cfg.collectFree || name == "" = acc
  | otherwise = addFree cfg name acc

addFreeQual :: ScanCfg -> String -> String -> RefAcc -> RefAcc
addFreeQual cfg root seg acc
  | not cfg.collectFree || root == "" = acc
  | seg == "" = addFreeBare cfg root acc
  | otherwise = addFree cfg ("@nsm#" <> root <> "." <> seg) (addFree cfg ("@q#" <> root) acc)

isTrackedName :: TrackMode -> String -> Boolean
isTrackedName mode nm = case mode of
  TrackAll -> true
  TrackIndex idx -> Names.member nm idx

checkGuardWord :: ScanCfg -> String -> RefAcc -> RefAcc
checkGuardWord cfg w acc =
  if not cfg.hasGuards then acc
  else
    let len = CU.length w
    in if len < cfg.minGuardLen || len > cfg.maxGuardLen || not (Names.member w cfg.guardIdx) then acc
       else acc { guardHits = Set.insert w acc.guardHits }

checkGuardDotted :: ScanCfg -> String -> RefAcc -> RefAcc
checkGuardDotted cfg name acc
  | not cfg.hasGuards || CU.length name < cfg.minGuardLen = acc
  | otherwise = case CU.indexOf (Pattern ".") name of
      Nothing -> checkGuardWord cfg name acc
      Just _ -> foldl (\a seg -> checkGuardWord cfg seg a) acc (split (Pattern ".") name)

checkGuardText :: ScanCfg -> String -> RefAcc -> RefAcc
checkGuardText cfg raw acc
  | not cfg.hasGuards || CU.length raw < cfg.minGuardLen = acc
  | otherwise = foldl (\a g -> if CU.contains (Pattern g) raw then a { guardHits = Set.insert g a.guardHits } else a) acc cfg.guardArr

isInlineImportName :: String -> Boolean
isInlineImportName name = CU.length name > 7 && CU.charAt 0 name == Just 'i' && CU.take 7 name == "import("

scanName :: ScanCfg -> String -> RefAcc -> RefAcc
scanName cfg name acc =
  if isInlineImportName name then
    addRefName name (checkGuardDotted cfg name acc)
  else case CU.indexOf (Pattern ".") name of
    Just dot ->
      let root = CU.take dot name
          tracked = isTrackedName cfg.track root
      in if not tracked && not cfg.collectFree && (not cfg.hasGuards || CU.length name < cfg.minGuardLen) then acc
         else
           let rest = CU.drop (dot + 1) name
           in case CU.indexOf (Pattern ".") rest of
                Nothing ->
                  let acc1 =
                        if not cfg.hasGuards || CU.length name < cfg.minGuardLen then acc
                        else checkGuardWord cfg rest (checkGuardWord cfg root acc)
                  in if not tracked then addFreeQual cfg root rest acc1
                     else if rest == "" then case cfg.track of
                       TrackAll -> addRoot root acc1
                       _ -> acc1
                     else addQualifiedSingle root rest acc1
                Just _ ->
                  let segs = A.filter (_ /= "") (split (Pattern ".") rest)
                      acc1 =
                        if not cfg.hasGuards || CU.length name < cfg.minGuardLen then acc
                        else foldl (\a seg -> checkGuardWord cfg seg a) (checkGuardWord cfg root acc) segs
                  in if not tracked then case A.head segs of
                       Just seg -> addFreeQual cfg root seg acc1
                       Nothing -> addFreeBare cfg root acc1
                     else if A.null segs then case cfg.track of
                       TrackAll -> addRoot root acc1
                       _ -> acc1
                     else addQualifiedPath root segs acc1
    Nothing ->
      let acc1 = checkGuardWord cfg name acc
      in if isTrackedName cfg.track name then addBareRef name acc1 else addFreeBare cfg name acc1

scanBare :: ScanCfg -> String -> RefAcc -> RefAcc
scanBare cfg name acc =
  let acc1 = checkGuardWord cfg name acc
  in if isTrackedName cfg.track name then addBareRef name acc1 else addFreeBare cfg name acc1

scanQual :: ScanCfg -> String -> Array String -> RefAcc -> RefAcc
scanQual cfg root segs acc =
  let acc1 =
        if isTrackedName cfg.track root then addQualifiedPath root segs acc
        else case A.head segs of
          Just seg -> addFreeQual cfg root seg acc
          Nothing -> addFreeBare cfg root acc
  in if not cfg.hasGuards then acc1
     else foldl (\a seg -> checkGuardWord cfg seg a) (checkGuardWord cfg root acc1) segs

refsInTypeWith :: ScanCfg -> Syntax.Type -> RefAcc -> RefAcc
refsInTypeWith cfg = go
  where
  go ty acc = case ty of
    TNamed _ name args ->
      let acc1 = scanName cfg name acc
      in if A.null args then acc1 else foldl (\s a -> go a.ty s) acc1 args
    TQuery _ name parts ->
      if A.null parts then scanName cfg name acc
      else if CU.take 7 name == "import(" then
        let acc0 = checkGuardDotted cfg name (if not cfg.hasGuards then acc else foldl (\s p -> checkGuardWord cfg p s) acc parts)
        in case CU.indexOf (Pattern ")") name of
             Just close ->
               let root = CU.take (close + 1) name
                   rest = CU.drop (close + 1) name
                   headSegs = if CU.take 1 rest == "." then A.filter (_ /= "") (split (Pattern ".") (CU.drop 1 rest)) else []
                   allSegs = headSegs <> parts
               in case A.head allSegs of
                    Just seg -> addRoot (root <> "." <> seg) (addQualifiedPath root allSegs (addRoot name acc0))
                    Nothing -> addBareRef root (addRoot name acc0)
             Nothing -> addRefName name acc0
      else case CU.indexOf (Pattern ".") name of
        Nothing -> scanQual cfg name parts acc
        Just dot ->
          let root = CU.take dot name
              headSegs = A.filter (_ /= "") (split (Pattern ".") (CU.drop (dot + 1) name))
          in scanQual cfg root (headSegs <> parts) acc
    TArray t -> go t acc
    TReadonlyArray t -> go t acc
    TTuple _ ts -> if A.null ts then acc else foldl (flip go) acc ts
    TSlot _ _ _ _ t -> go t acc
    TInstantiation t args ->
      let acc1 = go t acc
      in if A.null args then acc1 else foldl (\s a -> go a.ty s) acc1 args
    TKeyOf t -> go t acc
    TIndexed _ o k -> go k (go o acc)
    TConditional _ a b c d -> go d (go c (go b (go a acc)))
    TInference _ _ t -> go t acc
    TMapped m -> go m.value (go m.rename (go m.keys acc))
    TUnion ts -> if A.null ts then acc else foldl (flip go) acc ts
    TIntersection ts -> if A.null ts then acc else foldl (flip go) acc ts
    TObject fs -> if A.null fs then acc else foldl (flip goField) acc fs
    TPredicate _ _ _ _ t -> go t acc
    TFunction tps ps ret ->
      let acc1 = if A.null tps then acc else foldl (\s tp -> go tp.defaultType (go tp.constraint s)) acc tps
          acc2 = if A.null ps then acc1 else foldl (\s p -> go p.ty s) acc1 ps
      in go ret acc2
    TTemplate head ps ->
      let acc1 = checkGuardText cfg head acc
      in if A.null ps then acc1 else foldl (\s p -> go p.ty (checkGuardText cfg p.tail s)) acc1 ps
    TLiteral raw t -> go t (checkGuardText cfg raw acc)
    TEnumMember enumName memberName _ t -> go t (checkGuardWord cfg memberName (scanName cfg enumName acc))
    _ -> acc
  goField :: Field -> RefAcc -> RefAcc
  goField f acc =
    let acc1 = go f.ty (checkGuardWord cfg f.name acc)
    in case f.kind of
      ComputedKey _ t -> go t acc1
      ComputedMethod t -> go t acc1
      IndexKey _ t -> go t acc1
      AccessorKey a -> go a.write (go a.key acc1)
      ClassProperty _ _ info -> go info.write acc1
      _ -> acc1

refsInTypeParamWith :: ScanCfg -> TypeParam -> RefAcc -> RefAcc
refsInTypeParamWith cfg tp acc = refsInTypeWith cfg tp.defaultType (refsInTypeWith cfg tp.constraint acc)

refsInFieldWith :: ScanCfg -> Field -> RefAcc -> RefAcc
refsInFieldWith cfg f acc =
  let acc1 = refsInTypeWith cfg f.ty (checkGuardWord cfg f.name acc)
  in case f.kind of
    ComputedKey _ t -> refsInTypeWith cfg t acc1
    ComputedMethod t -> refsInTypeWith cfg t acc1
    IndexKey _ t -> refsInTypeWith cfg t acc1
    AccessorKey a -> refsInTypeWith cfg a.write (refsInTypeWith cfg a.key acc1)
    ClassProperty _ _ info -> refsInTypeWith cfg info.write acc1
    _ -> acc1

memberChain :: Expr -> Maybe { root :: String, segs :: Array String }
memberChain = go []
  where
  go acc = case _ of
    Member _ (Identifier _ root) prop -> Just { root, segs: A.cons prop acc }
    Member _ inner prop -> go (A.cons prop acc) inner
    _ -> Nothing

refsInExprWith :: ScanCfg -> Expr -> RefAcc -> RefAcc
refsInExprWith cfg = go
  where
  inTy = refsInTypeWith cfg
  go expr acc = case expr of
    Literal _ raw ty -> inTy ty (checkGuardText cfg raw acc)
    Identifier _ name -> scanBare cfg name acc
    Member _ base prop -> case memberChain expr of
      Just { root, segs } ->
        let acc1 = scanQual cfg root segs acc
        in if root == "globalThis" then case A.head segs of
             Just member -> scanBare cfg member acc1
             Nothing -> acc1
           else acc1
      Nothing -> go base (checkGuardWord cfg prop acc)
    Unary _ _ inner -> go inner acc
    Binary _ _ _ l r -> go r (go l acc)
    Cast _ inner ty -> inTy ty (go inner acc)
    Satisfies _ inner ty -> inTy ty (go inner acc)
    Instantiation _ inner targs -> foldl (\a arg -> inTy arg.ty a) (go inner acc) targs
    _ -> acc

refsInStmtWith :: ScanCfg -> Stmt -> RefAcc -> RefAcc
refsInStmtWith cfg = go
  where
  inTy = refsInTypeWith cfg
  inExpr = refsInExprWith cfg
  inTp tp acc = inTy tp.defaultType (inTy tp.constraint acc)
  inParam p acc = inTy p.ty acc
  go stmt acc = case stmt of
    Alias _ _ tps body _ -> inTy body.ty (foldl (flip inTp) acc tps)
    Var _ _ _ ty init -> inExpr init (inTy ty acc)
    Class cls ->
      let acc1 = foldl (flip inTp) acc cls.params
          acc2 = inTy cls.parent acc1
          acc3 = foldl (flip inTy) acc2 cls.implements
      in foldl (\s m -> inExpr m.value (inTy m.ty (inTy m.computed (inTy m.indexKey (checkGuardWord cfg m.name s))))) acc3 cls.members
    Function _ _ tps ps ret _ _ ->
      inTy ret (foldl (flip inParam) (foldl (flip inTp) acc tps) ps)
    ImportAlias a -> scanName cfg a.target acc
    Expression (Unary _ "default" (Identifier _ name)) -> scanBare cfg name acc
    _ -> acc

refsInStmtListWith :: ScanCfg -> List.List Stmt -> RefAcc -> RefAcc
refsInStmtListWith cfg = go
  where
  inStmt = refsInStmtWith cfg
  go stmts acc = case stmts of
    Nil -> acc
    Cons st rest -> go rest (inStmt st acc)

allCleanNamespaces :: List.List Namespace -> Boolean
allCleanNamespaces = case _ of
  Nil -> true
  Cons (Namespace n) rest ->
    A.all isCleanDeclStmt n.body && allCleanNamespaces n.children && allCleanNamespaces rest

refsInNamespacesWith :: ScanCfg -> List.List Namespace -> RefAcc -> RefAcc
refsInNamespacesWith cfg = go
  where
  inStmt = refsInStmtWith cfg
  go spaces acc = case spaces of
    Nil -> acc
    Cons (Namespace n) rest ->
      let acc1 = foldl (flip inStmt) acc n.body
          acc2 = foldl (\a c -> foldl (\a' s -> scanBare cfg s.source a') a c.names) acc1 n.clauses
          acc3 = go n.children acc2
      in go rest acc3

-- Collect all identifier segments referenced in a pruned AST (statements and namespaces).
-- Used to test whether a pruned file can observe a changed global type or value name.
collectAstTokens :: Array Stmt -> List.List Namespace -> Set.Set String
collectAstTokens stmts spaces =
  let cfg = { track: TrackAll, collectFree: false, hasGuards: false, minGuardLen: 0, maxGuardLen: 0, guardIdx: emptyIndex, guardArr: [] }
      refs1 = foldl (flip (refsInStmtWith cfg)) emptyRefs stmts
      refs = refsInNamespacesWith cfg spaces refs1
      addMd acc = case _ of
        AllMembers -> acc
        SubMembers m -> foldlWithIndex (\k s v -> addMd (Set.insert k s) v) acc m
      s0 = foldlWithIndex (\k s v -> addMd (Set.insert k s) v) refs.roots refs.qualified
      addDeclName s st = case stmtDeclName st of
        Just nm -> Set.insert nm s
        Nothing -> s
      addNsDecls s Nil = s
      addNsDecls s (Cons (Namespace n) rest) =
        let sn = if CU.take 1 n.name /= "@" then Set.insert n.name s else s
            sb = foldl addDeclName sn n.body
        in addNsDecls (addNsDecls sb n.children) rest
      s1 = addNsDecls (foldl addDeclName s0 stmts) spaces
  in if Set.member "globalThis" s1 || Set.member "this" s1 then Set.insert "Window" s1 else s1

-- Check whether a pruned declaration AST contains any statement that evaluates
-- value expressions during declaration binding (and can therefore observe
-- global augmentations to syntax-implicit builtin interfaces like String or Array
-- without naming those identifiers).
hasEvaluatedDecls :: Array Stmt -> List.List Namespace -> Boolean
hasEvaluatedDecls stmts spaces = A.any stmtEval stmts || any nsEval spaces
  where
  nsEval (Namespace n) = A.any stmtEval n.body || any nsEval n.children
  isTrivialInit = case _ of
    Missing _ -> true
    Literal _ _ _ -> true
    Unary _ "-" (Literal _ _ _) -> true
    Unary _ "+" (Literal _ _ _) -> true
    _ -> false
  memberEval m = not (isTrivialInit m.value) || not (A.null m.decorators) || case m.keyExpr of
    Just _ -> true
    Nothing -> false
  stmtEval = case _ of
    Block [] -> false
    Alias _ _ _ _ _ -> false
    Var _ _ _ _ init -> not (isTrivialInit init)
    Function _ _ _ _ _ _ body -> not (A.null body)
    Class cls -> case cls.baseExpression of
      Just _ -> true
      Nothing -> not (A.null cls.decorators) || not (A.null cls.staticBlocks) || A.any memberEval cls.members
    ImportAlias _ -> false
    Expression (Unary _ "default" (Identifier _ _)) -> false
    _ -> true

hasNestedGlobal :: Namespace -> Boolean
hasNestedGlobal (Namespace n) = n.name == "@global" || any hasNestedGlobal n.children

hasNestedModule :: List.List Namespace -> Boolean
hasNestedModule = any (\(Namespace n) -> CU.take 8 n.name == "@module#" || hasNestedModule n.children)

mergeMember :: MemberDemand -> MemberDemand -> MemberDemand
mergeMember AllMembers _ = AllMembers
mergeMember _ AllMembers = AllMembers
mergeMember (SubMembers a) (SubMembers b) = SubMembers (Map.unionWith mergeMember a b)

diffMember :: Maybe MemberDemand -> MemberDemand -> Maybe MemberDemand
diffMember (Just AllMembers) _ = Nothing
diffMember _ AllMembers = Just AllMembers
diffMember Nothing (SubMembers b) = if Map.isEmpty b then Nothing else Just (SubMembers b)
diffMember (Just (SubMembers a)) (SubMembers b) =
  let fresh = diffDemandMap a b
  in if Map.isEmpty fresh then Nothing else Just (SubMembers fresh)

allMembersFromArray :: Array String -> Map.Map String MemberDemand
allMembersFromArray ks = foldl (\m k -> Map.insert k AllMembers m) Map.empty ks

mergeDemandMap :: Map.Map String MemberDemand -> Map.Map String MemberDemand -> Map.Map String MemberDemand
mergeDemandMap a b
  | Map.isEmpty a = b
  | Map.isEmpty b = a
  | otherwise = Map.unionWith mergeMember a b

diffDemandMap :: Map.Map String MemberDemand -> Map.Map String MemberDemand -> Map.Map String MemberDemand
diffDemandMap old incoming
  | Map.isEmpty incoming = Map.empty
  | Map.isEmpty old = incoming
  | otherwise =
      foldlWithIndex (\k acc md -> case diffMember (Map.lookup k old) md of
        Just fresh -> Map.insert k fresh acc
        Nothing -> acc) Map.empty incoming

type ImportBinding =
  { depAt :: Int
  , specAt :: Int
  , target :: Maybe String
  , spec :: String
  , source :: String
  , local :: String
  }

type AmbientBlockInfo =
  { blockAt :: Int
  , spec :: String
  , hasGlobal :: Boolean
  , symbolPrunable :: Boolean
  , forwardAssign :: Maybe { depAt :: Int, local :: String }
  , exportAssign :: Maybe PreExportAssign
  , explicit :: Boolean
  , hasOpaqueDefault :: Boolean
  , hasExplicitDefault :: Boolean
  , hasPreRefs :: Boolean
  , localDecls :: Map.Map String (List.List Stmt)
  , localNs :: Map.Map String (List.List Namespace)
  , localDeclsIdx :: Names.Index Unit
  , localNsIdx :: Names.Index Unit
  , declRefs :: Names.Index PreRef
  , nsRefs :: Names.Index PreRef
  , directExports :: Set.Set String
  , localReexports :: Map.Map String (Array String)
  , clauseByFrom :: Map.Map Int (Array Specifier)
  , importByLocal :: Map.Map String (Array ImportBinding)
  , selfImports :: Map.Map String (Array String)
  , forwardEdges :: Array EdgeInfo
  , inlineEdges :: Array EdgeInfo
  , basePlan :: AmbientBlockPlan
  , baseRefs :: RefAcc
  , keptEdges :: Array EdgeInfo
  , guardedEdges :: Array EdgeInfo
  , guardedDepAts :: Set.Set Int
  , guardNames :: Array String
  , allEdges :: Array EdgeInfo
  , globalPrune :: Maybe PreBlockGlobal
  }

type AmbientFileInfo =
  { blocks :: Map.Map Int AmbientBlockInfo
  , allManaged :: Boolean
  , cleanOuter :: Boolean
  , outerEdges :: Array EdgeInfo
  , outerDecls :: Map.Map String (List.List Stmt)
  , outerTriggerToSeeds :: Map.Map String (Array String)
  , canPruneGlobals :: Boolean
  }

type BlockDemandState =
  { wanted :: Map.Map String MemberDemand
  , locals :: Set.Set String
  , namespaces :: Set.Set String
  , nsMembers :: Map.Map String (Set.Set String)
  , globals :: Set.Set String
  , globalFullNs :: Set.Set String
  , globalNsMembers :: Map.Map String (Set.Set String)
  , globalUnprunable :: Set.Set String
  , deps :: Set.Set Int
  , specAts :: Map.Map Int (Set.Set Int)
  , trackIdx :: Maybe (Names.Index Unit)
  , globalTrackIdx :: Maybe (Names.Index Unit)
  , cleanPre :: Maybe Boolean
  , full :: Boolean
  }

type OuterClosedEntry =
  { locals :: Set.Set String
  , deps :: Set.Set Int
  , trackIdx :: Maybe (Names.Index Unit)
  }

type ClosedEntry =
  { locals :: Set.Set String
  , nss :: Set.Set String
  , nsMembers :: Map.Map String (Set.Set String)
  , refs :: RefAcc
  , trackIdx :: Maybe (Names.Index Unit)
  , cleanPre :: Maybe Boolean
  , hasGuardFlag :: Maybe Boolean
  }

type GlobalClosedEntry =
  { locals :: Set.Set String
  , globals :: Set.Set String
  , fullNs :: Set.Set String
  , nsMembers :: Map.Map String (Set.Set String)
  , unprunable :: Set.Set String
  , refs :: RefAcc
  , trackIdx :: Maybe (Names.Index Unit)
  }

type PendingDemand =
  { demand :: Demand
  , fromStar :: Boolean
  }

data QueueItem = QFile Int | QSpec String

type StarBarrelIndex =
  { byExport :: Names.Index (Array Int)
  , unknownStars :: Array Int
  , nonStarFwd :: Array Int
  }

type AuxWorkState =
  { specDemanded :: Map.Map String Demand
  , pendingSpec :: Map.Map String PendingDemand
  , triggeredAmbient :: Set.Set String
  , triggeredUmd :: Set.Set String
  , triggeredGuardedBlocks :: Set.Set String
  , blockStates :: Map.Map String BlockDemandState
  , ambOuterCache :: Map.Map String OuterClosedEntry
  , ambGlobalFull :: Set.Set String
  }

mergeDemand :: Demand -> Demand -> Demand
mergeDemand NeedAll _ = NeedAll
mergeDemand _ NeedAll = NeedAll
mergeDemand (NeedMap a) (NeedMap b) = NeedMap (mergeDemandMap a b)

edgeNeededBy :: RefAcc -> EdgeInfo -> Boolean
edgeNeededBy refs e
  | e.bare = false
  | A.null e.names && e.forward =
      Set.member ("import(\"" <> e.spec <> "\")") refs.roots
        || Set.member ("import('" <> e.spec <> "')") refs.roots
  | otherwise = A.any (\s -> Set.member s.local refs.roots) e.names

inlineEdgeDemand :: RefAcc -> EdgeInfo -> Demand
inlineEdgeDemand refs e =
  let k1 = "import(\"" <> e.spec <> "\")"
      k2 = "import('" <> e.spec <> "')"
  in if Set.member k1 refs.bare || Set.member k2 refs.bare then NeedAll
     else case Map.lookup k1 refs.qualified, Map.lookup k2 refs.qualified of
       Just (SubMembers m1), Just (SubMembers m2) ->
         let m = mergeDemandMap m1 m2
         in if Map.isEmpty m then NeedAll else NeedMap m
       Just (SubMembers m1), Nothing | not (Map.isEmpty m1) -> NeedMap m1
       Nothing, Just (SubMembers m2) | not (Map.isEmpty m2) -> NeedMap m2
       _, _ -> NeedAll

isInlineAmbientEdge :: EdgeInfo -> Boolean
isInlineAmbientEdge e = not e.bare && e.forward && not e.star
  && ((e.target == Nothing && A.null e.names) || A.any (\s -> CU.take 7 s.local == "import(") e.names)

precomputePrune :: Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Array String -> Int -> Array EdgeInfo -> Array Stmt -> Maybe History -> PrePrune
precomputePrune declaration external isScript contributor pureUmd hasAugments cleanSyntax ambientNames tokenCount edges statements mbHistory = case mbHistory of
  Nothing -> emptyPrePrune
  Just h ->
    let isGlobalNs (Namespace n) = n.name == "@global"
        isLocalNs (Namespace n) = n.name /= "@global" && CU.take 8 n.name /= "@module#"
        isLocalOrGlobalNs (Namespace n) = CU.take 8 n.name /= "@module#"
        hasGlobalBlock = declaration && external && contributor && not isScript && not pureUmd
          && not hasAugments && A.null ambientNames && cleanSyntax
          && not (A.any _.bare edges)
          && all isLocalOrGlobalNs h.namespaces && any isGlobalNs h.namespaces
          && allCleanNamespaces h.namespaces
          && not (any (\c -> c.from == -3 || c.from == -4) h.clauses)
          && A.all isCleanDeclStmt statements
        canPrune = hasGlobalBlock || (declaration && external && not contributor && cleanSyntax
          && all isLocalNs h.namespaces && allCleanNamespaces h.namespaces
          && not (any (\c -> c.from == -3 || c.from == -4) h.clauses))
    in if not canPrune then emptyPrePrune
       else
         let hasOpaqueStmt = if hasGlobalBlock then false else not (A.all isCleanDeclStmt statements)
             splitSpaces = if hasGlobalBlock then List.partition isGlobalNs h.namespaces else { yes: Nil, no: h.namespaces }
             globalSpaces = splitSpaces.yes
             nonGlobalSpaces = splitSpaces.no
             addStmt m st = case stmtDeclName st of
               Just nm -> Map.alter (Just <<< case _ of
                 Nothing -> Cons st Nil
                 Just xs -> Cons st xs) nm m
               Nothing -> m
             addNs m ns@(Namespace n) = Map.alter (Just <<< case _ of
               Nothing -> Cons ns Nil
               Just xs -> Cons ns xs) n.name m
             localDecls = foldl addStmt Map.empty statements
             localNs = foldl addNs Map.empty nonGlobalSpaces
             localNamesSet = foldlWithIndex (\k s _ -> Set.insert k s) (Map.keys localDecls) localNs
             localIdNames = Set.toUnfoldable localNamesSet :: Array String
             nLocals = A.length localIdNames
             localIdIdx = Names.fromPairs (A.mapWithIndex (\i nm -> Tuple nm i) localIdNames)
             localIsNs = if Map.isEmpty localNs then [] else map (\nm -> Map.member nm localNs) localIdNames
             cleanNsDecls = foldlWithIndex (\nm acc nsList ->
               if Map.member nm localDecls then acc
               else if all (\(Namespace n) -> List.null n.children && List.null n.clauses && A.all isCleanDeclStmt n.body) nsList then
                 let mMap = foldl (\m (Namespace n) -> foldl addStmt m n.body) Map.empty nsList
                 in if Map.isEmpty mMap then acc else Map.insert nm mMap acc
               else acc) Map.empty localNs
             explicitExports = any (\c -> c.from >= -1 || c.from == -3) h.clauses
             directExports =
               let explicitSet = Set.fromFoldable (map _.name h.exports)
               in if declaration && not isScript && not explicitExports
                  then Set.union explicitSet localNamesSet
                  else explicitSet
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
             addEdge ei m e
               | e.bare = m
               | e.forward && Map.member e.depAt clauses.clauseByFrom = m
               | otherwise =
                   foldl (\acc s ->
                     let binding = { depAt: e.depAt, specAt: s.at, edgeIdx: ei, spec: e.spec, source: s.source, local: s.local }
                     in Map.insertWith (<>) s.local [binding] acc) m e.names
             importByLocal = foldlWithIndex addEdge Map.empty edges
             impPairs = Map.toUnfoldable importByLocal :: Array (Tuple String (Array PreImportBinding))
             importIdNames = map (\(Tuple nm _) -> nm) impPairs
             importBindingsArr = map (\(Tuple _ bs) -> bs) impPairs
             importIdIdx = Names.fromPairs (A.mapWithIndex (\i nm -> Tuple nm i) importIdNames)
             directExportsIdx = indexFromNames (Set.toUnfoldable directExports :: Array String)
             localReexportsIdx = Names.fromPairs (Map.toUnfoldable clauses.localReexports :: Array (Tuple String (Array String)))
             needTrackCfg = hasGlobalBlock || (not hasOpaqueStmt && tokenCount <= 40000)
             trackCfgForPre =
               if not needTrackCfg then trackedFreeCfg []
               else trackedFreeCfg (localIdNames <> importIdNames)
             globalBaseRefs =
               if not hasGlobalBlock then emptyPreRef
               else toSplitPreRef localIdIdx importIdIdx (refsInNamespacesWith trackCfgForPre globalSpaces emptyRefs)
             preRefs =
               if hasOpaqueStmt || tokenCount > 40000 then
                 { hasPreRefs: false, declRefsArr: [], nsRefsArr: [] }
               else
                 let cfg = trackCfgForPre
                     declRefsArr = buildSplitPreRefArr nLocals localIdIdx importIdIdx (\stmts -> refsInStmtListWith cfg stmts emptyRefs) localDecls
                     nsRefsArr = if Map.isEmpty localNs then [] else buildSplitPreRefArr nLocals localIdIdx importIdIdx (\nsList -> refsInNamespacesWith cfg nsList emptyRefs) localNs
                 in { hasPreRefs: true, declRefsArr, nsRefsArr }
             hasStarExport = A.any (\e -> e.forward && e.star) edges
             hasExplicitDefault = Names.member "default" directExportsIdx
               || Names.member "default" localReexportsIdx
               || any (A.any (\s -> s.local == "default")) clauses.clauseByFrom
             knownExports =
               if hasOpaqueStmt || hasStarExport then Nothing
               else
                 let s0 = if clauses.hasOpaqueDefault then Set.insert "default" directExports else directExports
                     s1 = foldlWithIndex (\k s _ -> Set.insert k s) s0 clauses.localReexports
                     s2 = foldl (\s specs -> foldl (\acc sp -> Set.insert sp.local acc) s specs) s1 clauses.clauseByFrom
                 in Just s2
             knownExportsIdx = map (\s -> indexFromNames (Set.toUnfoldable s :: Array String)) knownExports
             forwardEdgeIndices =
               A.fromFoldable (List.reverse (foldlWithIndex (\ei acc e -> if e.forward then Cons ei acc else acc) Nil edges))
         in { prunable: true
            , hasGlobalBlock
            , globalBaseRefs
            , hasOpaqueStmt
            , hasOpaqueDefault: clauses.hasOpaqueDefault
            , hasExplicitDefault
            , hasPreRefs: preRefs.hasPreRefs
            , localDecls
            , localNs
            , localIdIdx
            , localIdNames
            , localIsNs
            , cleanNsDecls
            , declRefsArr: preRefs.declRefsArr
            , nsRefsArr: preRefs.nsRefsArr
            , lazyStream: Nothing
            , declSpansArr: []
            , directExports
            , directExportsIdx
            , localReexports: clauses.localReexports
            , localReexportsIdx
            , clauseByFrom: clauses.clauseByFrom
            , knownExports
            , knownExportsIdx
            , importByLocal
            , importIdIdx
            , importIdNames
            , importBindingsArr
            , forwardEdgeIndices
            }

computeNarrow :: Boolean -> Boolean -> Boolean -> Array EdgeInfo -> Array Stmt -> Maybe History -> Maybe NarrowInfo
computeNarrow declaration external cleanSyntax edges statements mbHistory =
  let tracked = foldl (\s e ->
        if not e.bare && not e.forward && not e.star && not (A.null e.names)
        then foldl (\acc sp -> Set.insert sp.local acc) s e.names
        else s) Set.empty edges
  in if Set.isEmpty tracked || not (declaration && external && cleanSyntax) then Nothing
     else case mbHistory of
       Nothing -> Nothing
       Just h
         | any (\c ->
             (c.from == -3 && case A.head c.names of
               Just s -> s.source == "" || s.source == "="
               Nothing -> true)
             || (c.from == -2 && case A.head c.names of
               Just s -> s.source == "" || s.source == "default"
               Nothing -> true)) h.clauses -> Nothing
         | not (A.all isCleanDeclStmt statements && allCleanNamespaces h.namespaces) -> Nothing
         | otherwise ->
             let cfg = trackedSetCfg tracked
                 refs1 = foldl (flip (refsInStmtWith cfg)) emptyRefs statements
                 refs = refsInNamespacesWith cfg h.namespaces refs1
                 rootOf nm = case CU.indexOf (Pattern ".") nm of
                   Just dot -> CU.take dot nm
                   Nothing -> nm
                 addExp s c
                   | c.from == -1 = foldl (\acc sp -> Set.insert sp.source acc) s c.names
                   | c.from == -2 = foldl (\acc sp -> Set.insert sp.source acc) s c.names
                   | c.from == -3 = foldl (\acc sp -> Set.insert (rootOf sp.source) acc) s c.names
                   | c.from == -4 = foldl (\acc sp -> Set.insert sp.source acc) s c.names
                   | otherwise = s
                 exported = foldl addExp (Set.fromFoldable (map _.name h.exports)) h.clauses
             in Just { refs, exported }

-- Incrementally close local declarations and namespaces inside a `declare module` block.
closeBlockFrom
  :: ScanCfg
  -> Map.Map String (List.List Stmt)
  -> Map.Map String (List.List Namespace)
  -> Map.Map String (Array String)
  -> Set.Set String
  -> Set.Set String
  -> List.List String
  -> RefAcc
  -> { decls :: Set.Set String, nss :: Set.Set String, refs :: RefAcc }
closeBlockFrom cfg localDecls localNs selfImports initDecls initNs initQueue initRefs =
  go initQueue initDecls initNs Set.empty emptyRefs
  where
  pushFresh vd vn vs xs q = case xs of
    Nil -> q
    Cons x rest ->
      let q' =
            if (not (Set.member x vd) && Map.member x localDecls)
              || (not (Set.member x vn) && Map.member x localNs)
              || (not (Set.member x vs) && Map.member x selfImports)
            then Cons x q
            else q
      in pushFresh vd vn vs rest q'
  go q visDecls visNs visSelf refs = case q of
    Nil -> { decls: visDecls, nss: visNs, refs: unionRefs initRefs refs }
    Cons r rest ->
      let step1 =
            if Set.member r visDecls then { q: rest, vd: visDecls, vn: visNs, vs: visSelf, refs }
            else case Map.lookup r localDecls of
              Nothing -> { q: rest, vd: visDecls, vn: visNs, vs: visSelf, refs }
              Just stmts ->
                let vd' = Set.insert r visDecls
                    after = refsInStmtListWith cfg stmts (refs { fresh = Nil })
                in { q: pushFresh vd' visNs visSelf after.fresh rest, vd: vd', vn: visNs, vs: visSelf, refs: after }
          step2 =
            if Set.member r step1.vn then step1
            else case Map.lookup r localNs of
              Nothing -> step1
              Just nsList ->
                let vn' = Set.insert r step1.vn
                    after = refsInNamespacesWith cfg nsList (step1.refs { fresh = Nil })
                in { q: pushFresh step1.vd vn' step1.vs after.fresh step1.q, vd: step1.vd, vn: vn', vs: step1.vs, refs: after }
          step3 =
            if Set.member r step2.vs then step2
            else case Map.lookup r selfImports of
              Just srcs ->
                let pushS q' s =
                      if (not (Set.member s step2.vd) && Map.member s localDecls)
                        || (not (Set.member s step2.vn) && Map.member s localNs)
                      then Cons s q' else q'
                in step2 { q = foldl pushS step2.q srcs, vs = Set.insert r step2.vs }
              Nothing -> step2
      in go step3.q step3.vd step3.vn step3.vs step3.refs

closeBlockFromPre
  :: Boolean
  -> Names.Index Int
  -> Names.Index PreRef
  -> Names.Index PreRef
  -> Names.Index Unit
  -> Names.Index Unit
  -> Map.Map String (Array String)
  -> Set.Set String
  -> Set.Set String
  -> List.List String
  -> RefAcc
  -> { decls :: Set.Set String, nss :: Set.Set String, refs :: RefAcc }
closeBlockFromPre hasUmd umdCombinedIdx declRefs nsRefs localDeclsIdx localNsIdx selfImports initDecls initNs initQueue initRefs =
  go initQueue initDecls initNs Set.empty emptyRefs
  where
  hasNs = not (Names.isEmpty localNsIdx)
  hasSelf = not (Map.isEmpty selfImports)
  pushFresh vd vn vs xs q = case xs of
    Nil -> q
    Cons x rest ->
      let q' =
            if (not (Set.member x vd) && Names.member x localDeclsIdx)
              || (hasNs && not (Set.member x vn) && Names.member x localNsIdx)
              || (hasSelf && not (Set.member x vs) && Map.member x selfImports)
            then Cons x q
            else q
      in pushFresh vd vn vs rest q'
  go q visDecls visNs visSelf refs = case q of
    Nil -> { decls: visDecls, nss: visNs, refs: unionRefs initRefs refs }
    Cons r rest ->
      let step1 =
            if Set.member r visDecls || not (Names.member r localDeclsIdx) then { q: rest, vd: visDecls, vn: visNs, vs: visSelf, refs }
            else
              let vd' = Set.insert r visDecls
              in case Names.lookup r declRefs of
                   Nothing -> { q: rest, vd: vd', vn: visNs, vs: visSelf, refs }
                   Just pre ->
                     let after = mergePreRefWith hasUmd umdCombinedIdx pre (refs { fresh = Nil })
                     in { q: pushFresh vd' visNs visSelf after.fresh rest, vd: vd', vn: visNs, vs: visSelf, refs: after }
          step2 =
            if not hasNs || Set.member r step1.vn || not (Names.member r localNsIdx) then step1
            else
              let vn' = Set.insert r step1.vn
              in case Names.lookup r nsRefs of
                   Nothing -> step1 { vn = vn' }
                   Just pre ->
                     let after = mergePreRefWith hasUmd umdCombinedIdx pre (step1.refs { fresh = Nil })
                     in { q: pushFresh step1.vd vn' step1.vs after.fresh step1.q, vd: step1.vd, vn: vn', vs: step1.vs, refs: after }
          step3 =
            if not hasSelf || Set.member r step2.vs then step2
            else case Map.lookup r selfImports of
              Just srcs ->
                let pushS q' s =
                      if (not (Set.member s step2.vd) && Names.member s localDeclsIdx)
                        || (hasNs && not (Set.member s step2.vn) && Names.member s localNsIdx)
                      then Cons s q' else q'
                in step2 { q = foldl pushS step2.q srcs, vs = Set.insert r step2.vs }
              Nothing -> step2
      in go step3.q step3.vd step3.vn step3.vs step3.refs

-- Precompute per-`declare module` pruning indices on parallel discovery workers.
precomputeAmbientFile
  :: Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean
  -> Array String -> Array EdgeInfo -> Array Stmt -> Maybe History -> Maybe (Array String) -> Maybe PreAmbientFile
precomputeAmbientFile external declaration isScript cleanSyntax contributor pureRefBarrel pureUmd ambientNames edges statements mbHistory lazyGlobals
  | not (external && declaration && isScript && cleanSyntax && contributor
      && not pureRefBarrel && not pureUmd) = Nothing
  | otherwise = case mbHistory of
      Nothing -> Nothing
      Just h ->
        let extBlocks = List.filter (\(Namespace m) -> CU.take 8 m.name == "@module#") h.namespaces
        in if List.null extBlocks then Nothing
           else
             let depAtSet es = Set.fromFoldable (map _.depAt es)
                 hasLazyGlobals = case lazyGlobals of
                   Just _ -> true
                   Nothing -> false
                 addGlobalStmt m st = case stmtDeclName st of
                   Just nm -> Map.alter (Just <<< case _ of
                     Nothing -> Cons st Nil
                     Just xs -> Cons st xs) nm m
                   Nothing -> m
                 addGlobalTrig nm seed m =
                   let m1 = Map.insertWith (<>) nm [seed] m
                   in if CU.length nm > 11 && CU.takeRight 11 nm == "Constructor"
                      then Map.insertWith (<>) (CU.dropRight 11 nm) [seed] m1
                      else m1
                 buildBlockGlobalPrune globalKids =
                   if not hasLazyGlobals then Nothing
                   else
                     let addNamedNs ns@(Namespace n) acc =
                           let isCleanNs = List.null n.children && List.null n.clauses && A.all isCleanDeclStmt n.body
                                 && not (Map.member n.name acc.unprunableNs)
                           in if isCleanNs then
                                let bodyMap = foldl addGlobalStmt (fromMaybe Map.empty (Map.lookup n.name acc.nsDecls)) n.body
                                    t1 = Map.insertWith (<>) ("@ns#" <> n.name) ["N:" <> n.name] acc.trigs
                                    t2 = foldlWithIndex (\m tm _ -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> m) ["M:" <> n.name <> "." <> m] tm) t1 bodyMap
                                in acc { nsDecls = Map.insert n.name bodyMap acc.nsDecls, trigs = t2 }
                              else
                                let prevClean = fromMaybe Map.empty (Map.lookup n.name acc.nsDecls)
                                    addU st = case stmtDeclName st of
                                      Just m -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> m) ["U:" <> n.name]
                                      Nothing -> identity
                                    t1 = Map.insertWith (<>) ("@ns#" <> n.name) ["U:" <> n.name] acc.trigs
                                    t2 = foldl (\tm st -> addU st tm) t1 n.body
                                    t3 = foldl (\tm (Namespace ch) -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> ch.name) ["U:" <> n.name] tm) t2 n.children
                                    t4 = foldlWithIndex (\m tm _ -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> m) ["U:" <> n.name] tm) t3 prevClean
                                    uList = Cons ns (fromMaybe Nil (Map.lookup n.name acc.unprunableNs))
                                in acc { nsDecls = Map.delete n.name acc.nsDecls
                                       , unprunableNs = Map.insert n.name uList acc.unprunableNs
                                       , trigs = t4 }
                         stepGlobal acc (Namespace n) =
                           let gDecls = foldl addGlobalStmt acc.globalDecls n.body
                               t1 = foldl (\tm st -> case stmtDeclName st of
                                 Just nm -> addGlobalTrig nm ("G:" <> nm) tm
                                 Nothing -> tm) acc.trigs n.body
                           in foldl (flip addNamedNs) (acc { globalDecls = gDecls, trigs = t1 }) n.children
                         res = foldl stepGlobal { globalDecls: Map.empty, nsDecls: Map.empty, unprunableNs: Map.empty, trigs: Map.empty } globalKids
                     in if Map.isEmpty res.trigs then Nothing
                        else Just { globalDecls: res.globalDecls, nsDecls: res.nsDecls, unprunableNs: res.unprunableNs, triggerToSeeds: res.trigs }
                 addBlock acc item@(Namespace m) =
                   let modSpec = CU.drop 8 m.name
                       inBlock e = e.depAt > m.at && e.depAt < m.last
                       blockEdges = A.filter inBlock edges
                       allDepAts = depAtSet blockEdges
                       hasGlobal = hasNestedGlobal item
                   in if CU.contains (Pattern "*") modSpec || hasNestedModule m.children then acc
                      else
                        let cleanDecls = m.open >= 0 && A.all isCleanDeclStmt m.body && allCleanNamespaces m.children
                              && not (any (\c -> c.from == -4) m.clauses)
                              && not (A.any _.bare blockEdges)
                            assignTarget = case m.clauses of
                              Cons c Nil | c.from == -3 -> case c.names of
                                [sp] | sp.source /= "" && sp.source /= "=" && not (CU.contains (Pattern ".") sp.source) -> Just sp.source
                                _ -> Nothing
                              _ -> Nothing
                            isEmptyBodyStmt (Block []) = true
                            isEmptyBodyStmt _ = false
                            forwardAssign = case assignTarget of
                              Just tgt | cleanDecls && not hasGlobal && List.null m.children && List.null m.exports && A.all isEmptyBodyStmt m.body ->
                                case blockEdges of
                                  [e] | not e.bare && not e.forward && not e.star -> case e.names of
                                    [isp] | isp.source == "=" && isp.local == tgt -> Just { depAt: e.depAt, local: tgt }
                                    _ -> Nothing
                                  _ -> Nothing
                              _ -> Nothing
                            symbolPrunable = cleanDecls && not (any (\c -> c.from == -3) m.clauses)
                            hasAssignCandidate = cleanDecls && case assignTarget of
                              Just _ -> true
                              Nothing -> false
                        in if not hasGlobal && not symbolPrunable && not hasAssignCandidate then
                             let basePlan =
                                   { skipBlock: true, explicit: false
                                   , neededLocals: Set.empty, neededNamespaces: Set.empty, neededNsMembers: Map.empty
                                   , neededGlobalDecls: Nothing, neededGlobalNs: Set.empty, neededGlobalNsMembers: Map.empty
                                   , neededDeps: Set.empty, neededSpecAts: Map.empty
                                   , wantedExports: Set.empty, filterExports: false }
                                 info =
                                   { blockAt: m.at, spec: modSpec, hasGlobal: false, symbolPrunable: false
                                   , forwardAssign: Nothing, exportAssign: Nothing
                                   , explicit: false, hasOpaqueDefault: false, hasExplicitDefault: false, hasPreRefs: false
                                   , localDecls: Map.empty, localNs: Map.empty, localDeclsIdx: emptyIndex, localNsIdx: emptyIndex, declRefs: emptyPreRefIdx, nsRefs: emptyPreRefIdx
                                   , directExports: Set.empty
                                   , localReexports: Map.empty, clauseByFrom: Map.empty
                                   , selfImports: Map.empty
                                   , basePlan, baseRefs: emptyRefs
                                   , keptDepAts: Set.empty, guardedDepAts: Set.empty
                                   , inlineDepAts: Set.empty, forwardDepAts: Set.empty
                                   , allDepAts, guardNames: [], globalPrune: Nothing }
                             in Map.insert m.at info acc
                           else if hasGlobal && not cleanDecls then acc
                           else
                             let splitKids = List.partition (\(Namespace ch) -> ch.name == "@global") m.children
                                 globalKids = splitKids.yes
                                 otherKids = splitKids.no
                                 addStmt d st = case stmtDeclName st of
                                   Just nm -> Map.alter (Just <<< case _ of
                                     Nothing -> Cons st Nil
                                     Just xs -> Cons st xs) nm d
                                   Nothing -> d
                                 localDecls = foldl addStmt Map.empty m.body
                                 localNs = foldl (\d ns@(Namespace ch) -> Map.alter (Just <<< case _ of
                                   Nothing -> Cons ns Nil
                                   Just xs -> Cons ns xs) ch.name d) Map.empty otherKids
                                 selfImports = foldl (\d e ->
                                   if e.target == Nothing && e.spec == modSpec then
                                     foldl (\m2 s -> Map.insertWith (<>) s.local [s.source] m2) d e.names
                                   else d) Map.empty blockEdges
                                 explicit = any (\c -> c.from >= -1 || c.from == -3) m.clauses
                                 directExports =
                                   if explicit then Set.fromFoldable (map _.name m.exports)
                                   else Set.union (Map.keys localDecls) (Map.keys localNs)
                                 addClause st c
                                   | c.from == -1 =
                                       let addSpec mp s = Map.insertWith (<>) s.local [s.source] mp
                                       in st { localReexports = foldl addSpec st.localReexports c.names }
                                   | c.from == -2 =
                                       case A.head c.names of
                                         Just s | s.source /= "" && s.source /= "default" ->
                                           st { localReexports = Map.insertWith (<>) "default" [s.source] st.localReexports }
                                         _ -> st { hasOpaqueDefault = true }
                                   | c.from >= 0 =
                                       st { clauseByFrom = Map.insertWith (<>) c.from c.names st.clauseByFrom }
                                   | otherwise = st
                                 clauses = foldl addClause { localReexports: Map.empty, hasOpaqueDefault: false, clauseByFrom: Map.empty } m.clauses
                                 inlineEdges = A.filter isInlineAmbientEdge blockEdges
                                 forwardEdges = A.filter (\e -> e.forward && not (isInlineAmbientEdge e)) blockEdges
                                 computed =
                                   if not hasGlobal then
                                     { decls: Set.empty, nss: Set.empty, refs: emptyRefs, keptEdges: [], guardedEdges: [], guardNames: [] }
                                   else
                                     let preTrackCfg =
                                           let ks0 = mapKeysList (mapKeysList (mapKeysList Nil localDecls) localNs) selfImports
                                               ks = foldl (\a e -> foldl (\a2 s -> Cons s.local a2) a e.names) ks0 blockEdges
                                           in trackedFreeCfg (A.fromFoldable ks)
                                     in if A.null inlineEdges then
                                          let initRefs = refsInNamespacesWith preTrackCfg globalKids emptyRefs
                                              closed = closeBlockFrom preTrackCfg localDecls localNs selfImports Set.empty Set.empty (List.fromFoldable initRefs.roots) initRefs
                                              keptEdges = A.filter (edgeNeededBy closed.refs) blockEdges
                                          in { decls: closed.decls, nss: closed.nss, refs: closed.refs, keptEdges, guardedEdges: [], guardNames: [] }
                                        else
                                          let isPlainField = case _ of
                                                NamedKey -> true
                                                ReadonlyKey -> true
                                                MethodKey -> true
                                                _ -> false
                                              collectGlobalNs spaces st = case spaces of
                                                Nil -> st
                                                Cons (Namespace ns) rest ->
                                                  let st1 = foldl collectGlobalStmt st ns.body
                                                      st2 = collectGlobalNs ns.children st1
                                                  in collectGlobalNs rest st2
                                              collectGlobalStmt st stmt = case stmt of
                                                Alias _ _ tps body true ->
                                                  let base1 = foldl (flip (refsInTypeParamWith preTrackCfg)) st.direct tps
                                                      walkFields wAcc fs = foldl stepF wAcc fs
                                                      stepF fAcc f =
                                                        if f.name /= "" && isPlainField f.kind then
                                                          let fr = refsInFieldWith preTrackCfg f emptyRefs
                                                              addOwner m2 r = Map.alter (Just <<< case _ of
                                                                Nothing -> Set.singleton f.name
                                                                Just old -> Set.insert f.name old) r m2
                                                          in fAcc { fieldRefs = unionRefs fAcc.fieldRefs fr
                                                                  , fieldOwners = foldl addOwner fAcc.fieldOwners fr.roots }
                                                        else fAcc { direct = refsInFieldWith preTrackCfg f fAcc.direct }
                                                      walkBody wAcc = case _ of
                                                        TObject fs -> walkFields wAcc fs
                                                        TIntersection parts -> foldl walkBody wAcc parts
                                                        other -> wAcc { direct = refsInTypeWith preTrackCfg other wAcc.direct }
                                                  in walkBody (st { direct = base1 }) body.ty
                                                _ -> st { direct = refsInStmtWith preTrackCfg stmt st.direct }
                                              gSplit = collectGlobalNs globalKids { direct: emptyRefs, fieldRefs: emptyRefs, fieldOwners: Map.empty }
                                              allGlobalRefs = unionRefs gSplit.direct gSplit.fieldRefs
                                              fullClosed = closeBlockFrom preTrackCfg localDecls localNs selfImports Set.empty Set.empty (List.fromFoldable allGlobalRefs.roots) allGlobalRefs
                                              nonInlineFieldRoots = Set.filter (\r -> case Map.lookup r localDecls of
                                                Just stmts ->
                                                  let sr = foldl (flip (refsInStmtWith preTrackCfg)) emptyRefs stmts
                                                  in not (A.any (\e -> isInlineAmbientEdge e && edgeNeededBy sr e) blockEdges)
                                                Nothing -> true) gSplit.fieldRefs.roots
                                              baseSeeds = Set.union gSplit.direct.roots nonInlineFieldRoots
                                              baseClosed = closeBlockFrom preTrackCfg localDecls localNs selfImports Set.empty Set.empty (List.fromFoldable baseSeeds) allGlobalRefs
                                              allNeeded = A.filter (edgeNeededBy fullClosed.refs) blockEdges
                                              baseNeeded = A.filter (\e -> not (isInlineAmbientEdge e) || edgeNeededBy baseClosed.refs e) allNeeded
                                              guarded = A.filter (\e -> isInlineAmbientEdge e && not (edgeNeededBy baseClosed.refs e)) allNeeded
                                              guardSet =
                                                if A.null guarded then Set.empty
                                                else
                                                  let deferredDecls = Set.difference fullClosed.decls baseClosed.decls
                                                      addDeclGuards s d =
                                                        let withDecl = Set.insert d s
                                                        in case Map.lookup d gSplit.fieldOwners of
                                                             Just fns -> Set.union withDecl fns
                                                             Nothing -> withDecl
                                                  in foldl addDeclGuards Set.empty deferredDecls
                                          in if Set.isEmpty guardSet then
                                               { decls: fullClosed.decls, nss: fullClosed.nss, refs: fullClosed.refs, keptEdges: allNeeded, guardedEdges: [], guardNames: [] }
                                             else
                                               { decls: fullClosed.decls, nss: fullClosed.nss, refs: baseClosed.refs, keptEdges: baseNeeded, guardedEdges: guarded
                                               , guardNames: Set.toUnfoldable guardSet :: Array String }
                                 neededDeps = depAtSet computed.keptEdges
                                 basePlan =
                                   { skipBlock: not hasGlobal, explicit
                                   , neededLocals: computed.decls, neededNamespaces: computed.nss, neededNsMembers: Map.empty
                                   , neededGlobalDecls: Nothing, neededGlobalNs: Set.empty, neededGlobalNsMembers: Map.empty
                                   , neededDeps, neededSpecAts: Map.empty
                                   , wantedExports: Set.empty, filterExports: false }
                                 blockGlobalPrune = if hasGlobal then buildBlockGlobalPrune globalKids else Nothing
                                 isSymPrunable = symbolPrunable && A.null computed.guardedEdges
                                 exportAssign = case forwardAssign, assignTarget of
                                   Nothing, Just tgt | cleanDecls && A.null computed.guardedEdges && (Map.member tgt localDecls || Map.member tgt localNs) ->
                                     let nsList = fromMaybe Nil (Map.lookup tgt localNs)
                                         allCleanClauses = all (\(Namespace ch) -> all (\c -> c.from == -1) ch.clauses) nsList
                                     in if not allCleanClauses then Nothing
                                        else
                                          let stepNs accN (Namespace ch) =
                                                let bd = foldl addStmt accN.bd ch.body
                                                    cd = foldl (\cm sub@(Namespace sn) -> Map.alter (Just <<< case _ of
                                                      Nothing -> Cons sub Nil
                                                      Just xs -> Cons sub xs) sn.name cm) accN.cd ch.children
                                                    re = foldl (\rm c -> foldl (\rm2 sp -> Map.insertWith (<>) sp.local [sp.source] rm2) rm c.names) accN.re ch.clauses
                                                in { bd, cd, re }
                                              built = foldl stepNs { bd: Map.empty, cd: Map.empty, re: Map.empty } nsList
                                          in Just { target: tgt, nsBodyDecls: built.bd, nsChildDecls: built.cd, nsReexports: built.re }
                                   _, _ -> Nothing
                                 preBlkRefs =
                                   if not isSymPrunable || A.length m.body > 300 then
                                     { hasPreRefs: false, declRefs: emptyPreRefIdx, nsRefs: emptyPreRefIdx }
                                   else
                                     let ks0 = mapKeysList (mapKeysList (mapKeysList Nil localDecls) localNs) selfImports
                                         ks = foldl (\a e -> foldl (\a2 s -> Cons s.local a2) a e.names) ks0 blockEdges
                                         cfg = trackedFreeCfg (A.fromFoldable ks)
                                         declRefs = buildPreRefMap (\stmts -> refsInStmtListWith cfg stmts emptyRefs) localDecls
                                         nsRefs = buildPreRefMap (\nsList -> refsInNamespacesWith cfg nsList emptyRefs) localNs
                                     in { hasPreRefs: true, declRefs, nsRefs }
                                 hasExplicitDefault = Set.member "default" directExports
                                   || Map.member "default" clauses.localReexports
                                   || any (A.any (\s -> s.local == "default")) clauses.clauseByFrom
                                 info =
                                   { blockAt: m.at, spec: modSpec, hasGlobal
                                   , symbolPrunable: isSymPrunable
                                   , forwardAssign
                                   , exportAssign
                                   , explicit
                                   , hasOpaqueDefault: clauses.hasOpaqueDefault
                                   , hasExplicitDefault
                                   , hasPreRefs: preBlkRefs.hasPreRefs
                                   , localDecls, localNs
                                   , localDeclsIdx: if Map.isEmpty localDecls then emptyIndex else indexFromNames (A.fromFoldable (mapKeysList Nil localDecls))
                                   , localNsIdx: if Map.isEmpty localNs then emptyIndex else indexFromNames (A.fromFoldable (mapKeysList Nil localNs))
                                   , declRefs: preBlkRefs.declRefs, nsRefs: preBlkRefs.nsRefs
                                   , directExports
                                   , localReexports: clauses.localReexports
                                   , clauseByFrom: clauses.clauseByFrom
                                   , selfImports
                                   , basePlan, baseRefs: computed.refs
                                   , keptDepAts: neededDeps
                                   , guardedDepAts: depAtSet computed.guardedEdges
                                   , inlineDepAts: depAtSet inlineEdges
                                   , forwardDepAts: depAtSet forwardEdges
                                   , allDepAts
                                   , guardNames: computed.guardNames
                                   , globalPrune: blockGlobalPrune }
                             in Map.insert m.at info acc
                 blocks = foldl addBlock Map.empty extBlocks
                 allManaged = List.length extBlocks == Map.size blocks
                   && A.all (\nm -> not (CU.contains (Pattern "*") nm)) ambientNames
                 isEmptyStmt (Block []) = true
                 isEmptyStmt _ = false
                 allTopMods = all (\(Namespace m) -> CU.take 8 m.name == "@module#") h.namespaces
                 cleanOuter = A.all isEmptyStmt statements && allTopMods
             in if Map.isEmpty blocks then Nothing
                else
                  let inManagedBlock e = any (\(Namespace m) -> Map.member m.at blocks && e.depAt > m.at && e.depAt < m.last) extBlocks
                      outerEdgeList = A.filter (not <<< inManagedBlock) edges
                      outerDepAts = depAtSet outerEdgeList
                      cleanOuterDecls = allTopMods && A.all isCleanDeclStmt statements
                        && A.all isInlineAmbientEdge outerEdgeList
                      outerDecls = if cleanOuterDecls then foldl addGlobalStmt Map.empty statements else Map.empty
                      outerTriggerToSeeds =
                        if Map.isEmpty outerDecls then Map.empty
                        else foldlWithIndex (\nm tm _ -> addGlobalTrig nm ("O:" <> nm) tm) Map.empty outerDecls
                      hasAnyGlobalBlock = any _.hasGlobal blocks
                      allGlobalBlocksPrunable = all (\b -> not b.hasGlobal || case b.globalPrune of
                        Just _ -> true
                        Nothing -> false) blocks
                      canPruneGlobals = hasLazyGlobals && allManaged && cleanOuterDecls && allGlobalBlocksPrunable
                        && (hasAnyGlobalBlock || not (Map.isEmpty outerDecls))
                  in Just { blocks, allManaged, cleanOuter, outerDepAts, outerDecls, outerTriggerToSeeds, canPruneGlobals }

precomputeLazyGlobals
  :: Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean
  -> Array String -> Array Stmt -> Maybe History -> Maybe (Array String)
precomputeLazyGlobals external declaration isScript contributor pureRefBarrel pureUmd cleanSyntax ambientNames statements mbHistory
  | not (external && declaration && contributor && cleanSyntax && not pureRefBarrel && not pureUmd) = Nothing
  | A.any (CU.contains (Pattern "*")) ambientNames = Nothing
  | otherwise = case mbHistory of
      Nothing -> Nothing
      Just h ->
        let hasTopMod = any (\(Namespace m) -> CU.take 8 m.name == "@module#") h.namespaces
        in if not isScript && hasTopMod then Nothing
           else
             let addGlobalName nm st =
                   let s1 = Set.insert nm st.keys
                       s2 = if CU.length nm > 11 && CU.takeRight 11 nm == "Constructor"
                            then Set.insert (CU.dropRight 11 nm) s1 else s1
                   in { keys: s2, raw: Set.insert nm st.raw }
                 addGlobalNs ns st0 =
                   let prefix = "@nsm#" <> ns.name <> "."
                       st1 = { keys: Set.insert ("@ns#" <> ns.name) st0.keys, raw: Set.insert ns.name st0.raw }
                       addBody s st = case st of
                         Block [] -> s
                         _ -> case stmtDeclName st of
                           Just m -> Set.insert (prefix <> m) s
                           Nothing -> s
                       k1 = foldl addBody st1.keys ns.body
                       k2 = foldl (\s (Namespace ch) -> Set.insert (prefix <> ch.name) s) k1 ns.children
                       k3 = foldl (\s ex -> Set.insert (prefix <> ex.name) s) k2 ns.exports
                       k4 = foldl (\s cl -> foldl (\s2 sp -> Set.insert (prefix <> sp.local) s2) s cl.names) k3 ns.clauses
                   in st1 { keys = k4 }
                 collectStmt mb st = case mb of
                   Nothing -> Nothing
                   Just acc -> case st of
                     Block [] -> Just acc
                     _ -> case stmtDeclName st of
                       Just nm -> Just (addGlobalName nm acc)
                       Nothing -> Nothing
                 collectGlobalScope stmts spaces mb0 =
                   let mb1 = foldl collectStmt mb0 stmts
                       stepNs mb (Namespace ns) = case mb of
                         Nothing -> Nothing
                         Just acc
                           | ns.name == "@global" -> collectGlobalScope ns.body ns.children (Just acc)
                           | CU.take 8 ns.name == "@module#" -> Nothing
                           | otherwise -> Just (addGlobalNs ns acc)
                   in foldl stepNs mb1 spaces
                 collectTopSpace mb (Namespace ns) = case mb of
                   Nothing -> Nothing
                   Just acc
                     | ns.name == "@global" -> collectGlobalScope ns.body ns.children (Just acc)
                     | CU.take 8 ns.name == "@module#" ->
                         let walkMod mbM (Namespace ch) = case mbM of
                               Nothing -> Nothing
                               Just accM
                                 | ch.name == "@global" -> collectGlobalScope ch.body ch.children (Just accM)
                                 | CU.take 8 ch.name == "@module#" -> Nothing
                                 | otherwise -> Just accM
                         in foldl walkMod (Just acc) ns.children
                     | isScript -> Just (addGlobalNs ns acc)
                     | otherwise -> Just acc
                 initAcc = { keys: Set.empty, raw: Set.empty }
                 mbStart = if isScript then foldl collectStmt (Just initAcc) statements else Just initAcc
                 mbAll = foldl collectTopSpace mbStart h.namespaces
             in case mbAll of
                  Nothing -> Nothing
                  Just acc
                    | Set.isEmpty acc.keys -> Nothing
                    | any (\nm -> Set.member nm alwaysNeededGlobals) acc.raw -> Nothing
                    | otherwise -> Just (Set.toUnfoldable acc.keys :: Array String)

precomputeGlobalPrune
  :: Boolean -> Array String -> Array EdgeInfo -> Array Stmt -> Maybe History -> Maybe (Array String) -> Maybe PreGlobalPrune
precomputeGlobalPrune isScript ambientNames edges statements mbHistory lazyGlobals
  | not (A.null ambientNames) || A.any _.bare edges = Nothing
  | Nothing <- lazyGlobals = Nothing
  | otherwise = case mbHistory of
      Nothing -> Nothing
      Just h
        | not isScript && (not (List.null h.exports) || not (all (\c -> c.from == -1 && A.null c.names) h.clauses)) -> Nothing
        | not (A.all isCleanDeclStmt statements && allCleanNamespaces h.namespaces) -> Nothing
        | any (\(Namespace n) -> CU.take 8 n.name == "@module#") h.namespaces -> Nothing
        | otherwise ->
            let addStmt m st = case stmtDeclName st of
                  Just nm -> Map.alter (Just <<< case _ of
                    Nothing -> Cons st Nil
                    Just xs -> Cons st xs) nm m
                  Nothing -> m
                addTrig nm seed m =
                  let m1 = Map.insertWith (<>) nm [seed] m
                  in if CU.length nm > 11 && CU.takeRight 11 nm == "Constructor"
                     then Map.insertWith (<>) (CU.dropRight 11 nm) [seed] m1
                     else m1
                localDecls = foldl addStmt Map.empty statements
                trigs0 = if isScript
                         then foldlWithIndex (\nm m _ -> addTrig nm ("L:" <> nm) m) Map.empty localDecls
                         else Map.empty
                addNamedNs ns@(Namespace n) acc =
                  let isCleanNs = List.null n.children && List.null n.clauses && A.all isCleanDeclStmt n.body
                        && not (Map.member n.name acc.unprunableNs)
                  in if isCleanNs then
                       let bodyMap = foldl addStmt (fromMaybe Map.empty (Map.lookup n.name acc.nsDecls)) n.body
                           t1 = Map.insertWith (<>) ("@ns#" <> n.name) ["N:" <> n.name] acc.trigs
                           t2 = foldlWithIndex (\m tm _ -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> m) ["M:" <> n.name <> "." <> m] tm) t1 bodyMap
                       in acc { nsDecls = Map.insert n.name bodyMap acc.nsDecls, trigs = t2 }
                     else
                       let prevClean = fromMaybe Map.empty (Map.lookup n.name acc.nsDecls)
                           addU st = case stmtDeclName st of
                             Just m -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> m) ["U:" <> n.name]
                             Nothing -> identity
                           t1 = Map.insertWith (<>) ("@ns#" <> n.name) ["U:" <> n.name] acc.trigs
                           t2 = foldl (\tm st -> addU st tm) t1 n.body
                           t3 = foldl (\tm (Namespace ch) -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> ch.name) ["U:" <> n.name] tm) t2 n.children
                           t4 = foldlWithIndex (\m tm _ -> Map.insertWith (<>) ("@nsm#" <> n.name <> "." <> m) ["U:" <> n.name] tm) t3 prevClean
                           uList = Cons ns (fromMaybe Nil (Map.lookup n.name acc.unprunableNs))
                       in acc { nsDecls = Map.delete n.name acc.nsDecls
                              , unprunableNs = Map.insert n.name uList acc.unprunableNs
                              , trigs = t4 }
                stepTop acc ns@(Namespace n)
                  | n.name == "@global" =
                      let gDecls = foldl addStmt acc.globalDecls n.body
                          t1 = foldl (\tm st -> case stmtDeclName st of
                            Just nm -> addTrig nm ("G:" <> nm) tm
                            Nothing -> tm) acc.trigs n.body
                      in foldl (flip addNamedNs) (acc { globalDecls = gDecls, trigs = t1 }) n.children
                  | isScript = addNamedNs ns acc
                  | otherwise =
                      let uList = Cons ns (fromMaybe Nil (Map.lookup n.name acc.unprunableNs))
                      in acc { unprunableNs = Map.insert n.name uList acc.unprunableNs }
                res = foldl stepTop { globalDecls: Map.empty, nsDecls: Map.empty, unprunableNs: Map.empty, trigs: trigs0 } h.namespaces
                addEdge ei m e
                  | e.bare = m
                  | otherwise =
                      foldl (\acc s ->
                        let binding = { depAt: e.depAt, specAt: s.at, edgeIdx: ei, spec: e.spec, source: s.source, local: s.local }
                        in Map.insertWith (<>) s.local [binding] acc) m e.names
                importByLocal = foldlWithIndex addEdge Map.empty edges
            in if Map.isEmpty res.trigs then Nothing
               else Just
                 { isScript
                 , triggerToSeeds: res.trigs
                 , localDecls
                 , globalDecls: res.globalDecls
                 , nsDecls: res.nsDecls
                 , unprunableNs: res.unprunableNs
                 , importByLocal
                 }

newtype MaterializedAmbient p = MaterializedAmbient
  { parsed :: p
  , pre :: Precomputed
  , edges :: Array EdgeInfo
  , info :: Maybe AmbientFileInfo
  }

prepareMaterializedAmbient :: forall p. p -> Precomputed -> Array EdgeInfo -> Array String -> MaterializedAmbient p
prepareMaterializedAmbient parsed pre edges augTargets =
  MaterializedAmbient { parsed, pre, edges, info: buildAmbientFileInfoFrom pre edges augTargets }

precomputeLazyDecl :: Array EdgeInfo -> DeclIndex -> Precomputed
precomputeLazyDecl edges declIdx =
  let h = history declIdx.headerCursor
      addSpan m d = Map.alter (Just <<< case _ of
        Nothing -> Cons { lo: d.lo, hi: d.hi } Nil
        Just xs -> Cons { lo: d.lo, hi: d.hi } xs) d.name m
      spansByName = foldl addSpan Map.empty declIdx.decls
      nsNamesSet = foldl (\s d -> if d.isNamespace then Set.insert d.name s else s) Set.empty declIdx.decls
      localPairs = Map.toUnfoldable spansByName :: Array (Tuple String (List.List { lo :: Int, hi :: Int }))
      localIdNames = map (\(Tuple nm _) -> nm) localPairs
      localIdIdx = Names.fromPairs (A.mapWithIndex (\i nm -> Tuple nm i) localIdNames)
      declSpansArr = map (\(Tuple _ xs) -> A.fromFoldable (List.reverse xs)) localPairs
      localIsNs = if Set.isEmpty nsNamesSet then [] else map (\nm -> Set.member nm nsNamesSet) localIdNames
      headerExports = Set.fromFoldable (map _.name h.exports)
      explicitExports = any (\c -> c.from >= -1 || c.from == -3) h.clauses
      directExports = foldl (\s d ->
        if d.isDefault then Set.insert "default" s
        else if d.exported || not explicitExports then Set.insert d.name s
        else s) headerExports declIdx.decls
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
      clauses0 = foldl addClause { localReexports: Map.empty, hasOpaqueDefault: false, clauseByFrom: Map.empty } h.clauses
      localReexports = foldl (\m d ->
        if d.isDefault then Map.insertWith (<>) "default" [d.name] m else m) clauses0.localReexports declIdx.decls
      addEdge ei m e
        | e.bare = m
        | e.forward && Map.member e.depAt clauses0.clauseByFrom = m
        | otherwise =
            foldl (\acc s ->
              let binding = { depAt: e.depAt, specAt: s.at, edgeIdx: ei, spec: e.spec, source: s.source, local: s.local }
              in Map.insertWith (<>) s.local [binding] acc) m e.names
      importByLocal = foldlWithIndex addEdge Map.empty edges
      impPairs = Map.toUnfoldable importByLocal :: Array (Tuple String (Array PreImportBinding))
      importIdNames = map (\(Tuple nm _) -> nm) impPairs
      importBindingsArr = map (\(Tuple _ bs) -> bs) impPairs
      importIdIdx = Names.fromPairs (A.mapWithIndex (\i nm -> Tuple nm i) importIdNames)
      directExportsIdx = indexFromNames (Set.toUnfoldable directExports :: Array String)
      localReexportsIdx = Names.fromPairs (Map.toUnfoldable localReexports :: Array (Tuple String (Array String)))
      hasStarExport = A.any (\e -> e.forward && e.star) edges
      hasExplicitDefault = Names.member "default" directExportsIdx
        || Names.member "default" localReexportsIdx
        || any (A.any (\s -> s.local == "default")) clauses0.clauseByFrom
      knownExports =
        if hasStarExport then Nothing
        else
          let s0 = if clauses0.hasOpaqueDefault then Set.insert "default" directExports else directExports
              s1 = foldlWithIndex (\k s _ -> Set.insert k s) s0 localReexports
              s2 = foldl (\s specs -> foldl (\acc sp -> Set.insert sp.local acc) s specs) s1 clauses0.clauseByFrom
          in Just s2
      knownExportsIdx = map (\s -> indexFromNames (Set.toUnfoldable s :: Array String)) knownExports
      forwardEdgeIndices =
        A.fromFoldable (List.reverse (foldlWithIndex (\ei acc e -> if e.forward then Cons ei acc else acc) Nil edges))
      declRefsArr =
        if S.count declIdx.stream <= 20000 then
          precomputeLazySpanRefs declIdx.stream (A.length localIdNames) localIdIdx (A.length importIdNames) importIdIdx false 0 0 emptyIndex (Names.fromPairs []) declSpansArr
        else []
      prune =
        { prunable: true
        , hasGlobalBlock: false
        , globalBaseRefs: emptyPreRef
        , hasOpaqueStmt: false
        , hasOpaqueDefault: clauses0.hasOpaqueDefault
        , hasExplicitDefault
        , hasPreRefs: true
        , localDecls: Map.empty
        , localNs: Map.empty
        , localIdIdx
        , localIdNames
        , localIsNs
        , cleanNsDecls: Map.empty
        , declRefsArr
        , nsRefsArr: []
        , lazyStream: Just declIdx.stream
        , declSpansArr
        , directExports
        , directExportsIdx
        , localReexports
        , localReexportsIdx
        , clauseByFrom: clauses0.clauseByFrom
        , knownExports
        , knownExportsIdx
        , importByLocal
        , importIdIdx
        , importIdNames
        , importBindingsArr
        , forwardEdgeIndices
        }
  in Precomputed
       { prune
       , narrow: PreNarrowPending
       , ambient: Nothing
       , lazyGlobals: Nothing
       , globalPrune: Nothing
       , lazyPending: false
       }

precompute
  :: { external :: Boolean
     , declaration :: Boolean
     , isScript :: Boolean
     , contributor :: Boolean
     , pureRefBarrel :: Boolean
     , pureUmd :: Boolean
     , hasAugments :: Boolean
     , cleanSyntax :: Boolean
     , tokenCount :: Int
     , ambientNames :: Array String
     , edges :: Array EdgeInfo
     , statements :: Array Stmt
     , history :: Maybe History
     }
  -> Precomputed
precompute item
  | not (item.external && item.declaration && item.cleanSyntax) = emptyPrecomputed
  | otherwise =
      let prune = precomputePrune item.declaration item.external item.isScript item.contributor item.pureUmd item.hasAugments item.cleanSyntax item.ambientNames item.tokenCount item.edges item.statements item.history
          lazyGlobals = precomputeLazyGlobals item.external item.declaration item.isScript item.contributor
            item.pureRefBarrel item.pureUmd item.cleanSyntax item.ambientNames item.statements item.history
          ambient = precomputeAmbientFile item.external item.declaration item.isScript item.cleanSyntax item.contributor
            item.pureRefBarrel item.pureUmd item.ambientNames item.edges item.statements item.history lazyGlobals
          globalPrune = precomputeGlobalPrune item.isScript item.ambientNames item.edges item.statements item.history lazyGlobals
          narrow = case ambient of
            Just _ -> PreNarrowDone Nothing
            Nothing -> PreNarrowPending
      in Precomputed { prune, narrow, ambient, lazyGlobals, globalPrune, lazyPending: false }

-- Hydrate precomputed ambient block indices with resolved module-ID EdgeInfos.
buildAmbientFileInfo :: forall r. NodeInfo r -> Maybe AmbientFileInfo
buildAmbientFileInfo node = buildAmbientFileInfoFrom node.pre node.edges node.augTargets

buildAmbientFileInfoFrom :: Precomputed -> Array EdgeInfo -> Array String -> Maybe AmbientFileInfo
buildAmbientFileInfoFrom preComp nodeEdges nodeAugTargets = case preComp of
  Precomputed { ambient: Nothing } -> Nothing
  Precomputed { ambient: Just pre } ->
    let outerEdges = A.filter (\e -> Set.member e.depAt pre.outerDepAts) nodeEdges
        hydrateBlk b =
          let allEdges = A.filter (\e -> Set.member e.depAt b.allDepAts) nodeEdges
              keptEdges = if Set.isEmpty b.keptDepAts then [] else A.filter (\e -> Set.member e.depAt b.keptDepAts) allEdges
              guardedEdges = if Set.isEmpty b.guardedDepAts then [] else A.filter (\e -> Set.member e.depAt b.guardedDepAts) allEdges
              inlineEdges = if Set.isEmpty b.inlineDepAts then [] else A.filter (\e -> Set.member e.depAt b.inlineDepAts) allEdges
              forwardEdges = if Set.isEmpty b.forwardDepAts then [] else A.filter (\e -> Set.member e.depAt b.forwardDepAts) allEdges
              addEdge mp e
                | e.bare || isInlineAmbientEdge e = mp
                | e.forward && (e.star || Map.member e.depAt b.clauseByFrom) = mp
                | otherwise =
                    foldl (\mp2 s ->
                      let binding = { depAt: e.depAt, specAt: s.at, target: e.target, spec: e.spec, source: s.source, local: s.local }
                      in Map.insertWith (<>) s.local [binding] mp2) mp e.names
              hasExportAssign = case b.exportAssign of
                Just _ -> true
                Nothing -> false
              importByLocal =
                if not b.hasGlobal && not b.symbolPrunable && not hasExportAssign then Map.empty
                else foldl addEdge Map.empty allEdges
          in { blockAt: b.blockAt, spec: b.spec, hasGlobal: b.hasGlobal
             , symbolPrunable: b.symbolPrunable, forwardAssign: b.forwardAssign, exportAssign: b.exportAssign, explicit: b.explicit
             , hasOpaqueDefault: b.hasOpaqueDefault, hasExplicitDefault: b.hasExplicitDefault
             , hasPreRefs: b.hasPreRefs
             , localDecls: b.localDecls, localNs: b.localNs
             , localDeclsIdx: b.localDeclsIdx, localNsIdx: b.localNsIdx
             , declRefs: b.declRefs, nsRefs: b.nsRefs
             , directExports: b.directExports, localReexports: b.localReexports
             , clauseByFrom: b.clauseByFrom, importByLocal
             , selfImports: b.selfImports
             , forwardEdges, inlineEdges
             , basePlan: b.basePlan, baseRefs: b.baseRefs
             , keptEdges, guardedEdges, guardedDepAts: b.guardedDepAts, guardNames: b.guardNames, allEdges
             , globalPrune: b.globalPrune }
    in Just
         { blocks: map hydrateBlk pre.blocks
         , allManaged: pre.allManaged
         , cleanOuter: pre.cleanOuter
         , outerEdges
         , outerDecls: pre.outerDecls
         , outerTriggerToSeeds: pre.outerTriggerToSeeds
         , canPruneGlobals: pre.canPruneGlobals && A.null nodeAugTargets
         }

-- Incrementally close local declaration and local namespace references inside one prunable .d.ts file.
closeLocalsFrom
  :: ScanCfg
  -> Map.Map String (List.List Stmt)
  -> Map.Map String (List.List Namespace)
  -> Set.Set String
  -> Set.Set String
  -> RefAcc
  -> List.List String
  -> { locals :: Set.Set String, nss :: Set.Set String, refs :: RefAcc, newRefs :: RefAcc }
closeLocalsFrom cfg localDecls localNs initLocals initNss prevRefs seeds = go seeds initLocals initNss emptyRefs
  where
  hasNs = not (Map.isEmpty localNs)
  pushFresh visited xs q = case xs of
    Nil -> q
    Cons r rest ->
      let q' = if not (Set.member r visited) && (Map.member r localDecls || (hasNs && Map.member r localNs)) then Cons r q else q
      in pushFresh visited rest q'
  go Nil visited nss newRefs =
    let roots' = if Set.isEmpty prevRefs.roots then newRefs.roots
                 else if Set.isEmpty newRefs.roots then prevRefs.roots
                 else Set.union prevRefs.roots newRefs.roots
    in { locals: visited, nss, refs: prevRefs { roots = roots' }, newRefs }
  go (Cons head tail) visited nss newRefs
    | Set.member head visited = go tail visited nss newRefs
    | otherwise =
        let visited' = Set.insert head visited
            stmts = fromMaybe Nil (Map.lookup head localDecls)
            after1 = refsInStmtListWith cfg stmts (newRefs { fresh = Nil })
            after2 = if not hasNs then after1
                     else case Map.lookup head localNs of
                       Nothing -> after1
                       Just nsList -> refsInNamespacesWith cfg nsList after1
            nss' = if hasNs && Map.member head localNs then Set.insert head nss else nss
            nextQ = pushFresh visited' after2.fresh tail
        in go nextQ visited' nss' after2

type ClosePreEnv =
  { localIdIdx :: Names.Index Int
  , localIdNames :: Array String
  , localIsNs :: Array Boolean
  , importIdIdx :: Names.Index Int
  , importIdNames :: Array String
  , declRefsArr :: Array (Maybe PreRef)
  , nsRefsArr :: Array (Maybe PreRef)
  , lazyStream :: Maybe S.Stream
  , declSpansArr :: Array (Array { lo :: Int, hi :: Int })
  , hasGuards :: Boolean
  , minGuardLen :: Int
  , maxGuardLen :: Int
  , guardIdx :: Names.Index Unit
  , quotedGuardIdx :: Names.Index String
  , umdDotRootIdx :: Names.Index Unit
  }

isLazySkipKeyword :: String -> Boolean
isLazySkipKeyword = case _ of
  "string" -> true
  "number" -> true
  "boolean" -> true
  "unknown" -> true
  "any" -> true
  "never" -> true
  "void" -> true
  "undefined" -> true
  "null" -> true
  "object" -> true
  "symbol" -> true
  "bigint" -> true
  "true" -> true
  "false" -> true
  "this" -> true
  "extends" -> true
  "infer" -> true
  "keyof" -> true
  "readonly" -> true
  "unique" -> true
  "in" -> true
  "out" -> true
  "is" -> true
  "asserts" -> true
  "export" -> true
  "declare" -> true
  "interface" -> true
  "type" -> true
  "class" -> true
  "abstract" -> true
  "function" -> true
  "async" -> true
  "const" -> true
  "let" -> true
  "var" -> true
  "namespace" -> true
  "module" -> true
  "enum" -> true
  "public" -> true
  "private" -> true
  "protected" -> true
  "static" -> true
  "override" -> true
  "get" -> true
  "set" -> true
  "new" -> true
  "as" -> true
  "default" -> true
  "constructor" -> true
  "from" -> true
  _ -> false

isDeclNamePos :: S.Stream -> Int -> Int -> Int -> Boolean
isDeclNamePos s lo hi t =
  let hasNext = t + 1 < hi
      nextTag = if hasNext then S.tokenTag s (t + 1) else 0
      nextCh = if nextTag == 6 && S.end s (t + 1) - S.start s (t + 1) == 1 then S.unitAt s (S.start s (t + 1)) else '\x00'
      hasNext2 = t + 2 < hi
      next2Ch = if hasNext2 && S.tokenTag s (t + 2) == 6 && S.end s (t + 2) - S.start s (t + 2) == 1 then S.unitAt s (S.start s (t + 2)) else '\x00'
  in if nextCh == '(' || (nextCh == '?' && next2Ch == '(') then
       not (S.isToken s t "import")
     else if nextCh == ':' || (nextCh == '?' && next2Ch == ':') then
       if t <= lo then true
       else
         let pt = S.tokenTag s (t - 1)
         in if pt == 6 then
              let plo = S.start s (t - 1)
                  plen = S.end s (t - 1) - plo
                  pch = S.unitAt s plo
              in not ((plen == 1 && (pch == '?' || pch == '|' || pch == '&'))
                   || (plen == 2 && pch == '=' && S.unitAt s (plo + 1) == '>'))
            else if pt == 1 || pt == 10 then
              not (S.isToken s (t - 1) "keyof" || S.isToken s (t - 1) "typeof"
                || S.isToken s (t - 1) "infer" || S.isToken s (t - 1) "as"
                || S.isToken s (t - 1) "in" || S.isToken s (t - 1) "extends")
            else true
     else if (nextCh == '<' || (nextCh == '?' && next2Ch == '<')) && t > lo then
       let pt = S.tokenTag s (t - 1)
       in if pt == 6 then
            let plo = S.start s (t - 1)
                plen = S.end s (t - 1) - plo
                pch = S.unitAt s plo
            in plen == 1 && (pch == '{' || pch == ';' || pch == '*')
          else if pt == 1 || pt == 10 then
            S.isToken s (t - 1) "public" || S.isToken s (t - 1) "private"
              || S.isToken s (t - 1) "protected" || S.isToken s (t - 1) "static"
              || S.isToken s (t - 1) "abstract" || S.isToken s (t - 1) "override"
              || S.isToken s (t - 1) "declare" || S.isToken s (t - 1) "async"
              || S.isToken s (t - 1) "readonly"
          else false
     else if t > lo && (let pt = S.tokenTag s (t - 1) in pt == 1 || pt == 10) then
       S.isToken s (t - 1) "interface" || S.isToken s (t - 1) "type"
         || S.isToken s (t - 1) "class" || S.isToken s (t - 1) "function"
         || S.isToken s (t - 1) "enum" || S.isToken s (t - 1) "namespace"
         || S.isToken s (t - 1) "module" || S.isToken s (t - 1) "const"
         || S.isToken s (t - 1) "let" || S.isToken s (t - 1) "var"
         || S.isToken s (t - 1) "get" || S.isToken s (t - 1) "set"
         || S.isToken s (t - 1) "infer"
     else false

buildDottedDemand :: S.Stream -> Int -> Int -> Maybe MemberDemand
buildDottedDemand s hi t =
  let dotAt k = k + 2 < hi
        && S.tokenTag s (k + 1) == 6 && S.end s (k + 1) - S.start s (k + 1) == 1 && S.unitAt s (S.start s (k + 1)) == '.'
        && (let t2 = S.tokenTag s (k + 2) in t2 == 1 || t2 == 10)
  in if not (dotAt t) then Nothing
     else
       let p1 = S.tokenText s (t + 2)
           sub1 =
             if not (dotAt (t + 2)) then AllMembers
             else
               let p2 = S.tokenText s (t + 4)
                   sub2 =
                     if not (dotAt (t + 4)) then AllMembers
                     else SubMembers (Map.singleton (S.tokenText s (t + 6)) AllMembers)
               in SubMembers (Map.singleton p2 sub2)
       in Just (SubMembers (Map.singleton p1 sub1))

precomputeLazySpanRefs
  :: S.Stream
  -> Int
  -> Names.Index Int
  -> Int
  -> Names.Index Int
  -> Boolean
  -> Int
  -> Int
  -> Names.Index Unit
  -> Names.Index String
  -> Array (Array { lo :: Int, hi :: Int })
  -> Array (Maybe PreRef)
precomputeLazySpanRefs s nLocals localIdIdx nImports importIdIdx hasGuards minGuardLen maxGuardLen guardIdx quotedGuardIdx declSpansArr =
  ST.run do
    locStamp <- STA.unsafeThaw (A.replicate nLocals 0)
    bareStamp <- STA.unsafeThaw (A.replicate nImports 0)
    outArr <- STA.new
    ST.for 0 (A.length declSpansArr) \di -> case A.index declSpansArr di of
      Nothing -> void (STA.push Nothing outArr)
      Just spans -> do
        let stamp = di + 1
            nSpans = A.length spans
        locArr <- STA.new
        bareArr <- STA.new
        let goTok hi lo t quals frees guards
              | t >= hi = pure { quals, frees, guards }
              | otherwise = do
                  let tag = S.tokenTag s t
                  if tag == 1 || tag == 10 then do
                    let afterDot = t > lo && S.tokenTag s (t - 1) == 6 && S.unitAt s (S.start s (t - 1)) == '.'
                    if afterDot then
                      let guards' =
                            if hasGuards then
                              let nm = S.tokenText s t
                              in if Names.member nm guardIdx then Set.insert nm guards else guards
                            else guards
                      in goTok hi lo (t + 1) quals frees guards'
                    else if not (isDeclNamePos s lo hi t) then do
                      let nm = S.tokenText s t
                      if nm == "import" && t + 3 < hi && S.tokenTag s (t + 1) == 6 && S.unitAt s (S.start s (t + 1)) == '('
                        && S.tokenTag s (t + 2) == 3 && S.tokenTag s (t + 3) == 6 && S.unitAt s (S.start s (t + 3)) == ')' then do
                        let root = "import(" <> S.tokenText s (t + 2) <> ")"
                            dotted = t + 5 < hi && S.tokenTag s (t + 4) == 6 && S.unitAt s (S.start s (t + 4)) == '.'
                              && (S.tokenTag s (t + 5) == 1 || S.tokenTag s (t + 5) == 10)
                            impKey = if dotted then root <> "." <> S.tokenText s (t + 5) else root
                        case Names.lookup impKey importIdIdx of
                          Just iid -> do
                            st0 <- peekInt bareStamp iid
                            when (st0 /= stamp) do
                              _ <- STA.poke iid stamp bareStamp
                              void (STA.push iid bareArr)
                          Nothing -> pure unit
                        goTok hi lo (t + 1) quals frees guards
                      else do
                        let afterTypeof = t > lo && (let pt = S.tokenTag s (t - 1) in pt == 1 || pt == 10) && S.isToken s (t - 1) "typeof"
                        if not (afterTypeof || not (isLazySkipKeyword nm)) then
                          goTok hi lo (t + 1) quals frees guards
                        else do
                          let mbLocal = Names.lookup nm localIdIdx
                              mbImp = Names.lookup nm importIdIdx
                          case mbLocal of
                            Just rid -> do
                              st0 <- peekInt locStamp rid
                              when (st0 /= stamp) do
                                _ <- STA.poke rid stamp locStamp
                                void (STA.push rid locArr)
                            Nothing -> pure unit
                          quals' <- case mbImp of
                            Just iid -> case buildDottedDemand s hi t of
                              Just md -> pure (Map.alter (Just <<< case _ of
                                Nothing -> md
                                Just prev -> mergeMember prev md) iid quals)
                              Nothing -> do
                                st0 <- peekInt bareStamp iid
                                when (st0 /= stamp) do
                                  _ <- STA.poke iid stamp bareStamp
                                  void (STA.push iid bareArr)
                                pure quals
                            Nothing -> pure quals
                          let frees' = case mbImp, mbLocal of
                                Nothing, Nothing ->
                                  if dotAt hi t then
                                    let prop = S.tokenText s (t + 2)
                                    in Set.insert ("@nsm#" <> nm <> "." <> prop) (Set.insert ("@q#" <> nm) frees)
                                  else Set.insert nm frees
                                _, _ -> frees
                              guards' =
                                if hasGuards && Names.member nm guardIdx then Set.insert nm guards
                                else guards
                          goTok hi lo (t + 1) quals' frees' guards'
                    else goTok hi lo (t + 1) quals frees guards
                  else if hasGuards && tag == 3 then
                    let tokLen = S.end s t - S.start s t
                        guards' =
                          if tokLen < minGuardLen + 2 then guards
                          else if tokLen <= maxGuardLen + 2 then
                            let rawTok = S.tokenText s t
                            in case Names.lookup rawTok quotedGuardIdx of
                              Just g -> Set.insert g guards
                              Nothing ->
                                if contains (Pattern "\\") rawTok then
                                  let raw = unquote rawTok
                                  in if Names.member raw guardIdx then Set.insert raw guards else guards
                                else guards
                          else
                            let rawTok = S.tokenText s t
                            in if contains (Pattern "\\") rawTok then
                                 let raw = unquote rawTok
                                 in if Names.member raw guardIdx then Set.insert raw guards else guards
                               else guards
                    in goTok hi lo (t + 1) quals frees guards'
                  else goTok hi lo (t + 1) quals frees guards
            goSpans si quals frees guards
              | si >= nSpans = pure { quals, frees, guards }
              | otherwise = case A.index spans si of
                  Nothing -> goSpans (si + 1) quals frees guards
                  Just sp -> do
                    r <- goTok sp.hi sp.lo sp.lo quals frees guards
                    goSpans (si + 1) r.quals r.frees r.guards
        acc <- goSpans 0 Map.empty Set.empty Set.empty
        localRootIds <- STA.unsafeFreeze locArr
        impBareIds <- STA.unsafeFreeze bareArr
        let quals = acc.quals
            frees = acc.frees
            guards = acc.guards
            impQualIds =
              if Map.isEmpty quals then []
              else if A.null impBareIds then (Map.toUnfoldable quals :: Array (Tuple Int MemberDemand))
              else
                let bareSet = Set.fromFoldable impBareIds
                in (Map.toUnfoldable (Map.filterWithKey (\k _ -> not (Set.member k bareSet)) quals) :: Array (Tuple Int MemberDemand))
            free = if Set.isEmpty frees then [] else (Set.toUnfoldable frees :: Array String)
            guardHits = if not hasGuards || Set.isEmpty guards then [] else (Set.toUnfoldable guards :: Array String)
            entry =
              if A.null localRootIds && A.null impBareIds && A.null impQualIds && A.null free && A.null guardHits then Nothing
              else Just { localRootIds, impBareIds, impQualIds, roots: [], bare: [], qualified: [], guardHits, free }
        void (STA.push entry outArr)
    STA.unsafeFreeze outArr
  where
  dotAt hi k = k + 2 < hi
    && S.tokenTag s (k + 1) == 6 && S.end s (k + 1) - S.start s (k + 1) == 1 && S.unitAt s (S.start s (k + 1)) == '.'
    && (let t2 = S.tokenTag s (k + 2) in t2 == 1 || t2 == 10)

scanLazySpansST
  :: forall h
   . Boolean
  -> Names.Index Int
  -> ClosePreEnv
  -> STA.STArray h Boolean
  -> STA.STArray h Int
  -> Maybe (STA.STArray h Int)
  -> STA.STArray h Int
  -> STA.STArray h (Tuple Int MemberDemand)
  -> STRef.STRef h (Set.Set String)
  -> STRef.STRef h (Set.Set String)
  -> S.Stream
  -> Array { lo :: Int, hi :: Int }
  -> ST h Unit
scanLazySpansST hasUmd umdCombinedIdx env vis q mbImpVis newImpBareArr newImpQualArr freeRef guardsRef s spans = do
  let localIdIdx = env.localIdIdx
      importIdIdx = env.importIdIdx
      hasImports = not (Names.isEmpty importIdIdx)
      importIdNames = env.importIdNames
      hasGuards = env.hasGuards
      minGuardLen = env.minGuardLen
      maxGuardLen = env.maxGuardLen
      guardIdx = env.guardIdx
      quotedGuardIdx = env.quotedGuardIdx
      umdDotRootIdx = env.umdDotRootIdx
      recordUmdHit isBare nm = case Names.lookup nm umdCombinedIdx of
        Nothing -> pure unit
        Just 2 -> when isBare (void (STRef.modify (Set.insert ("@ns#" <> nm)) freeRef))
        Just 3 ->
          if isBare then void (STRef.modify (\set0 -> Set.insert ("@ns#" <> nm) (Set.insert nm set0)) freeRef)
          else void (STRef.modify (Set.insert nm) freeRef)
        Just _ -> void (STRef.modify (Set.insert nm) freeRef)
      markImpBare iid = case mbImpVis of
        Nothing -> pure unit
        Just impVis -> do
          st0 <- peekInt impVis iid
          when (st0 < 2) do
            _ <- STA.poke iid 2 impVis
            _ <- STA.push iid newImpBareArr
            when (hasUmd && st0 == 0) do
              case A.index importIdNames iid of
                Just nm -> recordUmdHit true nm
                Nothing -> pure unit
      markImpQual iid md = case mbImpVis of
        Nothing -> pure unit
        Just impVis -> do
          st0 <- peekInt impVis iid
          when (st0 < 2) do
            when (st0 == 0) do
              _ <- STA.poke iid 1 impVis
              when hasUmd do
                case A.index importIdNames iid of
                  Just nm -> recordUmdHit false nm
                  Nothing -> pure unit
            void (STA.push (Tuple iid md) newImpQualArr)
      scanOne sp = do
        let lo = sp.lo
            hi = sp.hi
        ST.for lo hi \t -> do
          let tag = S.tokenTag s t
          if tag == 1 || tag == 10 then do
            let afterDot = t > lo && S.tokenTag s (t - 1) == 6 && S.unitAt s (S.start s (t - 1)) == '.'
            if afterDot then
              if hasGuards then do
                let nm = S.tokenText s t
                if Names.member nm guardIdx then
                  void (STRef.modify (Set.insert nm) guardsRef)
                else pure unit
              else pure unit
            else if not (isDeclNamePos s lo hi t) then do
              let nm = S.tokenText s t
              if nm == "import" && t + 3 < hi && S.tokenTag s (t + 1) == 6 && S.unitAt s (S.start s (t + 1)) == '('
                && S.tokenTag s (t + 2) == 3 && S.tokenTag s (t + 3) == 6 && S.unitAt s (S.start s (t + 3)) == ')' then do
                let root = "import(" <> S.tokenText s (t + 2) <> ")"
                    dotted = t + 5 < hi && S.tokenTag s (t + 4) == 6 && S.unitAt s (S.start s (t + 4)) == '.'
                      && (S.tokenTag s (t + 5) == 1 || S.tokenTag s (t + 5) == 10)
                    impKey = if dotted then root <> "." <> S.tokenText s (t + 5) else root
                case Names.lookup impKey importIdIdx of
                  Just iid -> markImpBare iid
                  Nothing -> pure unit
              else do
                let afterTypeof = t > lo && (let pt = S.tokenTag s (t - 1) in pt == 1 || pt == 10) && S.isToken s (t - 1) "typeof"
                if afterTypeof || not (isLazySkipKeyword nm) then do
                  matchedLocal <- case Names.lookup nm localIdIdx of
                    Just rid -> do
                      seen <- peekBool vis rid
                      when (not seen) do
                        _ <- STA.poke rid true vis
                        void (STA.push rid q)
                      when hasUmd (recordUmdHit true nm)
                      pure true
                    Nothing -> pure false
                  let handleNoImport =
                        if hasUmd then do
                          let dottedFree = t + 2 < hi
                                && S.tokenTag s (t + 1) == 6 && S.end s (t + 1) - S.start s (t + 1) == 1 && S.unitAt s (S.start s (t + 1)) == '.'
                                && (let t2 = S.tokenTag s (t + 2) in t2 == 1 || t2 == 10)
                          if dottedFree then
                            if Names.member nm umdDotRootIdx then do
                              let prop = S.tokenText s (t + 2)
                                  qKey = "@q#" <> nm
                                  mKey = "@nsm#" <> nm <> "." <> prop
                                  hitQ = Names.member qKey umdCombinedIdx
                                  hitM = Names.member mKey umdCombinedIdx
                              when (hitQ || hitM) do
                                void (STRef.modify (\f ->
                                  let f1 = if hitQ then Set.insert qKey f else f
                                  in if hitM then Set.insert mKey f1 else f1) freeRef)
                            else pure unit
                          else if not matchedLocal then recordUmdHit true nm else pure unit
                        else pure unit
                  if hasImports then
                    case Names.lookup nm importIdIdx of
                      Just iid -> case buildDottedDemand s hi t of
                        Just md -> markImpQual iid md
                        Nothing -> markImpBare iid
                      Nothing -> handleNoImport
                  else handleNoImport
                  if hasGuards && Names.member nm guardIdx then
                    void (STRef.modify (Set.insert nm) guardsRef)
                  else pure unit
                else pure unit
            else pure unit
          else if hasGuards && tag == 3 then do
            let tokLen = S.end s t - S.start s t
            if tokLen >= minGuardLen + 2 then do
              if tokLen <= maxGuardLen + 2 then do
                let rawTok = S.tokenText s t
                case Names.lookup rawTok quotedGuardIdx of
                  Just g -> void (STRef.modify (Set.insert g) guardsRef)
                  Nothing -> if contains (Pattern "\\") rawTok then do
                    let raw = unquote rawTok
                    if Names.member raw guardIdx then
                      void (STRef.modify (Set.insert raw) guardsRef)
                    else pure unit
                  else pure unit
              else do
                let rawTok = S.tokenText s t
                if contains (Pattern "\\") rawTok then do
                  let raw = unquote rawTok
                  if Names.member raw guardIdx then
                    void (STRef.modify (Set.insert raw) guardsRef)
                  else pure unit
                else pure unit
            else pure unit
          else pure unit
  ST.for 0 (A.length spans) \si -> case A.index spans si of
    Just sp -> scanOne sp
    Nothing -> pure unit

closeLocalsFromPreST
  :: forall h
   . Boolean
  -> Names.Index Int
  -> ClosePreEnv
  -> STA.STArray h Boolean
  -> Maybe (STA.STArray h Int)
  -> Set.Set String
  -> RefAcc
  -> List.List String
  -> ST h { nss :: Set.Set String, refs :: RefAcc, newRefs :: RefAcc, newImpBare :: Array Int, newImpQual :: Array (Tuple Int MemberDemand) }
closeLocalsFromPreST hasUmd umdCombinedIdx env vis mbImpVis initNss prevRefs seeds = do
  let localIdIdx = env.localIdIdx
      localIdNames = env.localIdNames
      localIsNs = env.localIsNs
      importIdNames = env.importIdNames
      declRefsArr = env.declRefsArr
      nsRefsArr = env.nsRefsArr
      lazyStream = env.lazyStream
      declSpansArr = env.declSpansArr
      hasNs = not (A.null localIsNs)
      useDeclRefs = not (A.null declRefsArr)
  q <- STA.new
  newImpBareArr <- STA.new
  newImpQualArr <- STA.new
  lazyFreeRef <- STRef.new Set.empty
  lazyGuardsRef <- STRef.new Set.empty
  let seedLoop Nil acc = pure acc
      seedLoop (Cons seed rest) acc = do
        acc' <- case Names.lookup seed localIdIdx of
          Nothing -> pure acc
          Just sid -> do
            seen <- peekBool vis sid
            if seen then pure acc
            else do
              _ <- STA.poke sid true vis
              _ <- STA.push sid q
              pure (if hasUmd then addUmdName true seed acc else acc)
        seedLoop rest acc'
      addUmdName isBare nm s = case Names.lookup nm umdCombinedIdx of
        Nothing -> s
        Just 2 -> if isBare then Set.insert ("@ns#" <> nm) s else s
        Just 3 -> if isBare then Set.insert ("@ns#" <> nm) (Set.insert nm s) else Set.insert nm s
        Just _ -> Set.insert nm s
  initFree <- seedLoop seeds Set.empty
  let pushRootIds rids free0 =
        let nR = A.length rids
            goR i acc
              | i >= nR = pure acc
              | otherwise = case A.index rids i of
                  Nothing -> goR (i + 1) acc
                  Just rid -> do
                    seen <- peekBool vis rid
                    if seen then goR (i + 1) acc
                    else do
                      _ <- STA.poke rid true vis
                      _ <- STA.push rid q
                      let acc' =
                            if hasUmd then case A.index localIdNames rid of
                              Just nm -> addUmdName true nm acc
                              Nothing -> acc
                            else acc
                      goR (i + 1) acc'
        in goR 0 free0
      processPre pre free0 guards0 = do
        freeR <- if A.null pre.localRootIds then pure free0 else pushRootIds pre.localRootIds free0
        free1 <- case mbImpVis of
          Nothing -> pure freeR
          Just impVis -> do
            fBare <-
              if A.null pre.impBareIds then pure freeR
              else
                let nBare = A.length pre.impBareIds
                    goBare i acc
                      | i >= nBare = pure acc
                      | otherwise = case A.index pre.impBareIds i of
                          Nothing -> goBare (i + 1) acc
                          Just iid -> do
                            st0 <- peekInt impVis iid
                            if st0 < 2 then do
                              _ <- STA.poke iid 2 impVis
                              _ <- STA.push iid newImpBareArr
                              let acc' =
                                    if hasUmd && st0 == 0 then case A.index importIdNames iid of
                                      Just nm -> addUmdName true nm acc
                                      Nothing -> acc
                                    else acc
                              goBare (i + 1) acc'
                            else goBare (i + 1) acc
                in goBare 0 freeR
            if A.null pre.impQualIds then pure fBare
            else
              let nQual = A.length pre.impQualIds
                  goQual i acc
                    | i >= nQual = pure acc
                    | otherwise = case A.index pre.impQualIds i of
                        Nothing -> goQual (i + 1) acc
                        Just entry@(Tuple iid _) -> do
                          st0 <- peekInt impVis iid
                          if st0 < 2 then do
                            acc' <- if st0 == 0 then do
                              _ <- STA.poke iid 1 impVis
                              pure (if hasUmd then case A.index importIdNames iid of
                                Just nm -> addUmdName false nm acc
                                Nothing -> acc
                              else acc)
                            else pure acc
                            _ <- STA.push entry newImpQualArr
                            goQual (i + 1) acc'
                          else goQual (i + 1) acc
              in goQual 0 fBare
        let guards1 =
              if A.null pre.guardHits then guards0
              else foldl (flip Set.insert) guards0 pre.guardHits
            free2 =
              if not hasUmd || A.null pre.free then free1
              else foldl (\s nm -> case Names.lookup nm umdCombinedIdx of
                Nothing -> s
                Just 2 -> Set.insert ("@ns#" <> nm) s
                Just 3 -> Set.insert ("@ns#" <> nm) (Set.insert nm s)
                Just _ -> Set.insert nm s) free1 pre.free
        pure { free: free2, guards: guards1 }
      go nss free0 guards0 = do
        popped <- STA.pop q
        case popped of
          Nothing -> do
            newImpBare <- STA.unsafeFreeze newImpBareArr
            newImpQual <- STA.unsafeFreeze newImpQualArr
            fLazy <- STRef.read lazyFreeRef
            gLazy <- STRef.read lazyGuardsRef
            let finalFree = if Set.isEmpty fLazy then free0 else if Set.isEmpty free0 then fLazy else Set.union free0 fLazy
                finalGuards = if Set.isEmpty gLazy then guards0 else if Set.isEmpty guards0 then gLazy else Set.union guards0 gLazy
                newRefs = emptyRefs { free = finalFree, guardHits = finalGuards }
            pure { nss, refs: prevRefs, newRefs, newImpBare, newImpQual }
          Just lid -> do
            res1 <-
              if useDeclRefs then do
                r0 <- case A.index declRefsArr lid of
                  Just (Just pre) -> processPre pre free0 guards0
                  _ -> pure { free: free0, guards: guards0 }
                if hasNs then case A.index nsRefsArr lid of
                  Just (Just pre) -> processPre pre r0.free r0.guards
                  _ -> pure r0
                else pure r0
              else case lazyStream of
                Just s -> case A.index declSpansArr lid of
                  Just spans -> do
                    scanLazySpansST hasUmd umdCombinedIdx env vis q mbImpVis newImpBareArr newImpQualArr lazyFreeRef lazyGuardsRef s spans
                    pure { free: free0, guards: guards0 }
                  Nothing -> pure { free: free0, guards: guards0 }
                Nothing ->
                  if hasNs then case A.index nsRefsArr lid of
                    Just (Just pre) -> processPre pre free0 guards0
                    _ -> pure { free: free0, guards: guards0 }
                  else pure { free: free0, guards: guards0 }
            let nss' =
                  if hasNs && A.index localIsNs lid == Just true then
                    case A.index localIdNames lid of
                      Just nm -> Set.insert nm nss
                      Nothing -> nss
                  else nss
            go nss' res1.free res1.guards
  go initNss initFree Set.empty

type AmbientInfoRec =
  { exact :: Map.Map String (Array String)
  , wildcards :: Array { pattern :: String, key :: String }
  , allPure :: Set.Set String
  , allBarrel :: Set.Set String
  , umdExact :: Map.Map String (Array String)
  , umdIdx :: Names.Index (Array String)
  , umdNsRootIdx :: Names.Index Unit
  , umdDotRootIdx :: Names.Index Unit
  , umdCombinedIdx :: Names.Index Int
  , umdEntries :: Array (Tuple String (Array String))
  , allUmdKeys :: Array String
  , lazyGlobalKeys :: Set.Set String
  , lazyPendingKeys :: Set.Set String
  , globalPruneKeys :: Set.Set String
  , ambGlobalPruneKeys :: Set.Set String
  , managedBlocks :: Map.Map String (Array { key :: String, blockAt :: Int, isPure :: Boolean })
  , guardExact :: Map.Map String (Array { key :: String, blockAt :: Int })
  , guardExactIdx :: Names.Index (Array { key :: String, blockAt :: Int })
  , guardEntries :: Array (Tuple String (Array { key :: String, blockAt :: Int }))
  , totalGuardedBlocks :: Int
  , umdKeyArr :: Array String
  , hasGuards :: Boolean
  , minGuardLen :: Int
  , maxGuardLen :: Int
  , guardIdx :: Names.Index Unit
  , quotedGuardIdx :: Names.Index String
  , guardKeyArr :: Array String
  , guardOrUmdArr :: Array String
  }

newtype AmbientPrep = AmbientPrep
  { ambientFiles :: Map.Map String AmbientFileInfo
  , ambientInfo :: AmbientInfoRec
  }

newtype PreScanEntry = PreScanEntry
  { hasGuard :: Boolean
  , hasUmd :: Boolean
  , extra :: Maybe { declRefsArr :: Array (Maybe PreRef), nsRefsArr :: Array (Maybe PreRef) }
  , mentions :: Maybe { idents :: Array String, guards :: Array String }
  }

scanKeys :: AmbientPrep -> { guardKeys :: Array String, umdKeys :: Array String }
scanKeys (AmbientPrep p) = { guardKeys: p.ambientInfo.guardKeyArr, umdKeys: p.ambientInfo.umdKeyArr }

scanKeysFor :: forall r. Array (NodeInfo r) -> (Array String -> String -> Boolean) -> AmbientPrep -> { guardKeys :: Array String, umdKeys :: Array String }
scanKeysFor nodeArr mayContainAny (AmbientPrep p) =
  let info = p.ambientInfo
      hasGlobalEscape = not (Set.isEmpty info.lazyGlobalKeys) && A.any (\n ->
        not n.external && (n.isScript || n.hasGlobalAccess || mayContainAny ["globalThis", "window", "self", "global"] n.key)) nodeArr
      umdKeys =
        if not hasGlobalEscape then info.umdKeyArr
        else
          let needsScan k = not (Set.member k info.lazyGlobalKeys)
                || Set.member k info.globalPruneKeys
                || Set.member k info.ambGlobalPruneKeys
                || Set.member k info.lazyPendingKeys
          in A.mapMaybe (\(Tuple nm ks) -> if A.any needsScan ks then Just nm else Nothing) info.umdEntries
  in { guardKeys: info.guardKeyArr, umdKeys }

needsAmbientScan :: forall r. NodeInfo r -> Boolean
needsAmbientScan node = case node.pre of
  Precomputed p ->
    p.prune.prunable
      || case p.ambient of
           Just _ -> true
           Nothing -> false

needsSeedMentionScan :: forall r. AmbientPrep -> NodeInfo r -> Boolean
needsSeedMentionScan (AmbientPrep p) node =
  not node.external || not node.declaration || not node.cleanSyntax
    || (node.contributor && not node.pureRefBarrel && not node.pureAmbient && not (Set.member node.key p.ambientInfo.lazyGlobalKeys))
    || case node.pre of
         Precomputed { prune, globalPrune: Nothing, ambient: Nothing } ->
           not prune.prunable || prune.hasOpaqueStmt || prune.hasOpaqueDefault
         _ -> false

scanMentions :: { idents :: Array String, guards :: Array String } -> PreScanEntry
scanMentions m = PreScanEntry { hasGuard: false, hasUmd: false, extra: Nothing, mentions: Just m }

withScanMentions :: { idents :: Array String, guards :: Array String } -> PreScanEntry -> PreScanEntry
withScanMentions m (PreScanEntry rec) = PreScanEntry (rec { mentions = Just m })

mergeScanEntry :: PreScanEntry -> PreScanEntry -> PreScanEntry
mergeScanEntry (PreScanEntry a) (PreScanEntry b) = PreScanEntry
  { hasGuard: a.hasGuard || b.hasGuard
  , hasUmd: a.hasUmd || b.hasUmd
  , extra: case a.extra of
      Just _ -> a.extra
      Nothing -> b.extra
  , mentions: case a.mentions, b.mentions of
      Just ma, Just mb ->
        let mergeArr xs ys
              | A.null xs = ys
              | A.null ys = xs
              | otherwise = Set.toUnfoldable (Set.union (Set.fromFoldable xs) (Set.fromFoldable ys))
        in Just { idents: mergeArr ma.idents mb.idents, guards: mergeArr ma.guards mb.guards }
      Just ma, Nothing -> Just ma
      Nothing, mb -> mb
  }

scanNode
  :: forall r
   . AmbientPrep
  -> Boolean
  -> Boolean
  -> NodeInfo r
  -> PreScanEntry
scanNode (AmbientPrep p) hasGuard hasUmd node = PreScanEntry
  { hasGuard
  , hasUmd
  , extra:
      if not hasGuard && not hasUmd then Nothing
      else case node.pre of
        Precomputed { prune: idx }
          | idx.prunable && idx.hasPreRefs ->
              case idx.lazyStream of
                Just s ->
                  if hasGuard && S.count s <= 40000 then
                    let declRefsArr = precomputeLazySpanRefs s (A.length idx.localIdNames) idx.localIdIdx (A.length idx.importIdNames) idx.importIdIdx true p.ambientInfo.minGuardLen p.ambientInfo.maxGuardLen p.ambientInfo.guardIdx p.ambientInfo.quotedGuardIdx idx.declSpansArr
                    in Just { declRefsArr, nsRefsArr: [] }
                  else Nothing
                Nothing ->
                  let ks = if hasUmd then idx.localIdNames <> idx.importIdNames <> p.ambientInfo.umdKeyArr
                           else idx.localIdNames <> idx.importIdNames
                      localCfg =
                        { track: TrackIndex (indexFromNames ks)
                        , collectFree: true
                        , hasGuards: hasGuard
                        , minGuardLen: p.ambientInfo.minGuardLen
                        , maxGuardLen: p.ambientInfo.maxGuardLen
                        , guardIdx: p.ambientInfo.guardIdx
                        , guardArr: p.ambientInfo.guardKeyArr
                        }
                      nLocals = A.length idx.localIdNames
                      declRefsArr = buildSplitPreRefArr nLocals idx.localIdIdx idx.importIdIdx (\stmts -> refsInStmtListWith localCfg stmts emptyRefs) idx.localDecls
                      nsRefsArr = if Map.isEmpty idx.localNs then [] else buildSplitPreRefArr nLocals idx.localIdIdx idx.importIdIdx (\nsList -> refsInNamespacesWith localCfg nsList emptyRefs) idx.localNs
                  in Just { declRefsArr, nsRefsArr }
        _ -> Nothing
  , mentions: Nothing
  }

prepare :: forall r. Array (NodeInfo r) -> AmbientPrep
prepare nodeList =
  let ambientFiles = foldl (\m n -> case buildAmbientFileInfo n of
        Just info -> Map.insert n.key info m
        Nothing -> m) Map.empty nodeList
      collectAmbientEntry acc n
        | n.pureRefBarrel = acc { allBarrel = Set.insert n.key acc.allBarrel }
        | n.pureAmbient =
            let accPure = acc { allPure = Set.insert n.key acc.allPure }
            in case Map.lookup n.key ambientFiles of
                 Just info | info.allManaged ->
                   let addBlk st blk =
                         let m1 = Map.insertWith (<>) blk.spec [{ key: n.key, blockAt: blk.blockAt, isPure: true }] st.managedBlocks
                         in st { managedBlocks = m1 }
                   in foldl addBlk accPure info.blocks
                 _ ->
                   let addName st nm =
                         if CU.contains (Pattern "*") nm then
                           st { wildcards = A.snoc st.wildcards { pattern: nm, key: n.key } }
                         else
                           st { exact = Map.insertWith (<>) nm [n.key] st.exact }
                   in foldl addName accPure n.ambientNames
        | n.pureUmd && not (A.null n.umdNames) =
            let addUmd m nm = Map.insertWith (<>) nm [n.key] m
            in acc { umdExact = foldl addUmd acc.umdExact n.umdNames, allUmdKeys = A.snoc acc.allUmdKeys n.key }
        | otherwise =
            let acc1 = case Map.lookup n.key ambientFiles of
                  Just info ->
                    let addMixed st blk =
                          let m1 = Map.insertWith (<>) blk.spec [{ key: n.key, blockAt: blk.blockAt, isPure: false }] st.managedBlocks
                              addGuard gMap gn = Map.insertWith (<>) gn [{ key: n.key, blockAt: blk.blockAt }] gMap
                              g1 = foldl addGuard st.guardExact blk.guardNames
                              cnt = if A.null blk.guardedEdges then st.totalGuardedBlocks else st.totalGuardedBlocks + 1
                          in st { managedBlocks = m1, guardExact = g1, totalGuardedBlocks = cnt }
                    in foldl addMixed acc info.blocks
                  Nothing -> acc
                mbLazy = case n.pre of
                  Precomputed { lazyGlobals: Just gs } | A.null n.augTargets -> Just gs
                  _ -> Nothing
            in case mbLazy of
                 Nothing -> acc1
                 Just gs ->
                   let addUmd m nm = Map.insertWith (<>) nm [n.key] m
                       isGlobalPrunable = case n.pre of
                         Precomputed { globalPrune: Just _ } -> true
                         _ -> false
                       isAmbGlobalPrunable = case Map.lookup n.key ambientFiles of
                         Just info -> info.canPruneGlobals
                         Nothing -> false
                       isLazyPending = case n.pre of
                         Precomputed { lazyPending: true } -> true
                         _ -> false
                       acc2 = acc1
                         { umdExact = foldl addUmd acc1.umdExact gs
                         , allUmdKeys = if isGlobalPrunable || isAmbGlobalPrunable || isLazyPending then acc1.allUmdKeys else A.snoc acc1.allUmdKeys n.key
                         , lazyGlobalKeys = Set.insert n.key acc1.lazyGlobalKeys
                         , lazyPendingKeys = if isLazyPending then Set.insert n.key acc1.lazyPendingKeys else acc1.lazyPendingKeys
                         , globalPruneKeys = if isGlobalPrunable then Set.insert n.key acc1.globalPruneKeys else acc1.globalPruneKeys
                         , ambGlobalPruneKeys = if isAmbGlobalPrunable then Set.insert n.key acc1.ambGlobalPruneKeys else acc1.ambGlobalPruneKeys }
                       managedSpecs = case Map.lookup n.key ambientFiles of
                         Just info -> foldl (\s blk -> Set.insert blk.spec s) Set.empty info.blocks
                         Nothing -> Set.empty
                       addUnmanaged st nm =
                         if Set.member nm managedSpecs then st
                         else if CU.contains (Pattern "*") nm then st { wildcards = A.snoc st.wildcards { pattern: nm, key: n.key } }
                         else st { exact = Map.insertWith (<>) nm [n.key] st.exact }
                   in foldl addUnmanaged acc2 n.ambientNames
      rawAmbientInfo = foldl collectAmbientEntry
        { exact: Map.empty, wildcards: [], allPure: Set.empty, allBarrel: Set.empty
        , umdExact: Map.empty, allUmdKeys: [], lazyGlobalKeys: Set.empty, lazyPendingKeys: Set.empty, globalPruneKeys: Set.empty, ambGlobalPruneKeys: Set.empty, managedBlocks: Map.empty
        , guardExact: Map.empty, totalGuardedBlocks: 0 } nodeList
      umdKeyArr = Set.toUnfoldable (Map.keys rawAmbientInfo.umdExact) :: Array String
      guardKeySet = Map.keys rawAmbientInfo.guardExact
      guardKeyArr = Set.toUnfoldable guardKeySet :: Array String
      guardOrUmdArr = guardKeyArr <> umdKeyArr
      minGuardLen = case A.uncons guardKeyArr of
        Nothing -> 0
        Just { head, tail } -> foldl (\m g -> min m (CU.length g)) (CU.length head) tail
      maxGuardLen = case A.uncons guardKeyArr of
        Nothing -> 0
        Just { head, tail } -> foldl (\m g -> max m (CU.length g)) (CU.length head) tail
      guardIdx = indexFromNames guardKeyArr
      quotedGuardIdx =
        let addG m g = Map.insert ("'" <> g <> "'") g (Map.insert ("\"" <> g <> "\"") g m)
        in Names.fromPairs (Map.toUnfoldable (foldl addG Map.empty guardKeyArr) :: Array (Tuple String String))
      umdEntries = Map.toUnfoldable rawAmbientInfo.umdExact :: Array (Tuple String (Array String))
      guardEntries = Map.toUnfoldable rawAmbientInfo.guardExact :: Array (Tuple String (Array { key :: String, blockAt :: Int }))
      umdIdx = Names.fromPairs umdEntries
      umdNsRootIdx = indexFromNames (A.mapMaybe (\nm -> if CU.take 4 nm == "@ns#" then Just (CU.drop 4 nm) else Nothing) umdKeyArr)
      umdDotRootIdx =
        let addDotRoot s nm
              | CU.take 1 nm /= "@" = Set.insert nm s
              | CU.take 5 nm == "@nsm#" =
                  let rest = CU.drop 5 nm
                      root = fromMaybe rest (A.head (split (Pattern ".") rest))
                  in Set.insert root s
              | otherwise = s
        in indexFromNames (Set.toUnfoldable (foldl addDotRoot Set.empty umdKeyArr) :: Array String)
      umdCombinedIdx =
        let m0 = foldl (\m nm -> Map.insert nm 1 m) Map.empty umdKeyArr
            m1 = foldl (\m nm -> if CU.take 4 nm == "@ns#" then Map.insertWith (+) (CU.drop 4 nm) 2 m else m) m0 umdKeyArr
            m2 = foldl (\m nm -> if CU.take 1 nm /= "@" then Map.insert ("@q#" <> nm) 4 m else m) m1 umdKeyArr
        in Names.fromPairs (Map.toUnfoldable m2 :: Array (Tuple String Int))
      guardExactIdx = Names.fromPairs guardEntries
      ambientInfo =
        { exact: rawAmbientInfo.exact
        , wildcards: rawAmbientInfo.wildcards
        , allPure: rawAmbientInfo.allPure
        , allBarrel: rawAmbientInfo.allBarrel
        , umdExact: rawAmbientInfo.umdExact
        , umdIdx
        , umdNsRootIdx
        , umdDotRootIdx
        , umdCombinedIdx
        , umdEntries
        , allUmdKeys: rawAmbientInfo.allUmdKeys
        , lazyGlobalKeys: rawAmbientInfo.lazyGlobalKeys
        , lazyPendingKeys: rawAmbientInfo.lazyPendingKeys
        , globalPruneKeys: rawAmbientInfo.globalPruneKeys
        , ambGlobalPruneKeys: rawAmbientInfo.ambGlobalPruneKeys
        , managedBlocks: rawAmbientInfo.managedBlocks
        , guardExact: rawAmbientInfo.guardExact
        , guardExactIdx
        , guardEntries
        , totalGuardedBlocks: rawAmbientInfo.totalGuardedBlocks
        , umdKeyArr
        , hasGuards: not (A.null guardKeyArr)
        , minGuardLen
        , maxGuardLen
        , guardIdx
        , quotedGuardIdx
        , guardKeyArr
        , guardOrUmdArr
        }
  in AmbientPrep { ambientFiles, ambientInfo }

analyze
  :: forall r
   . (Array String -> Array String -> String -> { idents :: Array String, guards :: Array String })
  -> (Array String -> String -> Boolean)
  -> (String -> { statements :: Array Stmt, history :: Maybe History })
  -> Map.Map String (NodeInfo r)
  -> Array String
  -> DemandResult
analyze findMentions mayContainAny parsedOf nodes rootKeys =
  let nodeArr = map (\(Tuple _ v) -> v) (Map.toUnfoldable nodes :: Array (Tuple String (NodeInfo r)))
      nodeIdxMap = Names.fromPairs (A.mapWithIndex (\i n -> Tuple n.key i) nodeArr)
  in analyzePrepared findMentions mayContainAny parsedOf (\_ _ -> Nothing) Nothing nodeArr nodeIdxMap rootKeys (prepare nodeArr)

data CoreDemand r p = CoreDemand
  { nodeArr :: Array (NodeInfo r)
  , active :: Set.Set String
  , activeBoolArr :: Array Boolean
  , activeIndices :: Array Int
  , planTasks :: Array (Tuple Int (Map.Map String MemberDemand))
  , closedArr :: Array (Maybe ClosedEntry)
  , visitedIdsArr :: Array (Maybe (Array Boolean))
  , visitedImpArr :: Array (Maybe (Array Int))
  , globalClosedArr :: Array (Maybe GlobalClosedEntry)
  , ambientFiles :: Map.Map String AmbientFileInfo
  , ambOuterCache :: Map.Map String OuterClosedEntry
  , ambGlobalFull :: Set.Set String
  , ambientPlans :: Map.Map String (Map.Map Int AmbientBlockPlan)
  , neededAmbient :: Set.Set String
  , skippedAmbient :: Set.Set String
  , materialized :: Array (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
  }
  (Array (Maybe (Names.Index Unit)))

corePlanCount :: forall r p. CoreDemand r p -> Int
corePlanCount (CoreDemand c _) = A.length c.planTasks

coreMaterialized :: forall r p. CoreDemand r p -> Array (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
coreMaterialized (CoreDemand c _) = c.materialized

buildPlanOne
  :: forall r
   . Array (Maybe (Names.Index Unit))
  -> Array Boolean
  -> Maybe ClosedEntry
  -> Maybe (Array Boolean)
  -> Maybe (Array Int)
  -> Maybe GlobalClosedEntry
  -> Set.Set String
  -> NodeInfo r
  -> Map.Map String MemberDemand
  -> Maybe ModulePlan
buildPlanOne starExpIdxArr activeBoolArr closedEnt visitedEnt visitedImpEnt globalClosedEnt activeSet node wantedMap =
  let Precomputed p = node.pre
      idx = p.prune
  in case p.globalPrune, globalClosedEnt of
       Just gp, Just ge ->
         let addImportBinding st b =
               { deps: Set.insert b.depAt st.deps
               , specs: Map.insertWith Set.union b.depAt (Set.singleton b.specAt) st.specs }
             s1 =
               if Set.isEmpty ge.refs.roots || Map.isEmpty gp.importByLocal then { deps: Set.empty, specs: Map.empty }
               else if Map.size gp.importByLocal < Set.size ge.refs.roots then
                 foldlWithIndex (\nm st bs -> if Set.member nm ge.refs.roots then foldl addImportBinding st bs else st) { deps: Set.empty, specs: Map.empty } gp.importByLocal
               else
                 foldl (\st nm -> case Map.lookup nm gp.importByLocal of
                   Just bs -> foldl addImportBinding st bs
                   Nothing -> st) { deps: Set.empty, specs: Map.empty } ge.refs.roots
         in Just
              { neededDeps: s1.deps
              , neededSpecAts: s1.specs
              , neededLocals: ge.locals
              , neededNamespaces: Set.union ge.fullNs ge.unprunable
              , neededGlobalDecls: if gp.isScript && Map.isEmpty gp.globalDecls then Nothing else Just ge.globals
              , neededNsMembers: ge.nsMembers
              , wantedExports: Set.empty
              , filterBody: true
              }
       _, _
         | not idx.prunable -> Nothing
         | otherwise ->
             let cleanWanted = if idx.hasGlobalBlock then Map.delete "@global" wantedMap else wantedMap
                 wanted = Map.keys cleanWanted
                 collectWanted w stW _ =
                   let hasLocal0 = stW.hasLocal || Names.member w idx.directExportsIdx
                       addTgt cur r =
                         { hasLocal: cur.hasLocal || Names.member r idx.localIdIdx
                         , reexpImports: if Names.member r idx.importIdIdx then Set.insert r cur.reexpImports else cur.reexpImports }
                   in case Names.lookup w idx.localReexportsIdx of
                        Nothing -> stW { hasLocal = hasLocal0 }
                        Just tgts -> foldl addTgt (stW { hasLocal = hasLocal0 }) tgts
                 scanned = foldlWithIndex collectWanted { hasLocal: false, reexpImports: Set.empty } cleanWanted
             in if idx.hasOpaqueStmt && scanned.hasLocal then Nothing
                else
                  let closed0 = case closedEnt of
                        Just e -> { locals: e.locals, nss: e.nss, nsMembers: e.nsMembers, refs: e.refs }
                        Nothing -> { locals: Set.empty, nss: Set.empty, nsMembers: Map.empty, refs: emptyRefs }
                      closedLocals = case visitedEnt of
                        Nothing -> closed0.locals
                        Just visArr ->
                          let nV = A.length visArr
                              goV i s
                                | i >= nV = s
                                | otherwise = case A.index visArr i of
                                    Just true -> case A.index idx.localIdNames i of
                                      Just nm -> goV (i + 1) (Set.insert nm s)
                                      Nothing -> goV (i + 1) s
                                    _ -> goV (i + 1) s
                          in goV 0 closed0.locals
                      closed = closed0 { locals = closedLocals }
                      neededNsMems =
                        if Map.isEmpty closed.nsMembers then Map.empty
                        else Map.filterKeys (\nm -> not (Set.member nm closed.nss)) closed.nsMembers
                      neededImportLocals =
                        if Set.isEmpty scanned.reexpImports then closed.refs.roots
                        else Set.union scanned.reexpImports closed.refs.roots
                      addImportBinding st b =
                        { deps: Set.insert b.depAt st.deps
                        , specs: Map.insertWith Set.union b.depAt (Set.singleton b.specAt) st.specs }
                      s1a = case visitedImpEnt of
                        Nothing -> { deps: Set.empty, specs: Map.empty }
                        Just visImp ->
                          let nI = A.length visImp
                              goI i st
                                | i >= nI = st
                                | otherwise = case A.index visImp i of
                                    Just v | v > 0 -> case A.index idx.importBindingsArr i of
                                      Just bs -> goI (i + 1) (foldl addImportBinding st bs)
                                      Nothing -> goI (i + 1) st
                                    _ -> goI (i + 1) st
                          in goI 0 { deps: Set.empty, specs: Map.empty }
                      s1 =
                        if Set.isEmpty neededImportLocals || Names.isEmpty idx.importIdIdx then s1a
                        else foldl (\st nm -> case Names.lookup nm idx.importIdIdx >>= A.index idx.importBindingsArr of
                          Nothing -> st
                          Just bs -> foldl addImportBinding st bs) s1a neededImportLocals
                      addForward st ei = case A.index node.edges ei of
                        Nothing -> st
                        Just e
                          | e.star ->
                              let keep = case e.target of
                                    Nothing -> true
                                    Just tk ->
                                      let isAct =
                                            if e.targetIdx >= 0 then A.index activeBoolArr e.targetIdx == Just true
                                            else Set.member tk activeSet
                                      in if not isAct then false
                                      else if Set.isEmpty wantedNoDefault then false
                                      else if e.targetIdx < 0 then true
                                      else case A.index starExpIdxArr e.targetIdx of
                                        Just (Just expsIdx) -> any (\w -> Names.member w expsIdx) wantedNoDefault
                                        _ -> true
                              in if keep then st { deps = Set.insert e.depAt st.deps } else st
                          | otherwise -> case Map.lookup e.depAt idx.clauseByFrom of
                              Nothing -> st
                              Just specs ->
                                let hits = A.filter (\s -> Set.member s.local wanted) specs
                                in if A.null hits then st
                                   else { deps: Set.insert e.depAt st.deps
                                        , specs: Map.insertWith Set.union e.depAt (Set.fromFoldable (map _.at hits)) st.specs }
                      wantedNoDefault = Set.delete "default" wanted
                      s2 = if A.null idx.forwardEdgeIndices then s1 else foldl addForward s1 idx.forwardEdgeIndices
                  in Just
                       { neededDeps: s2.deps
                       , neededSpecAts: s2.specs
                       , neededLocals: closed.locals
                       , neededNamespaces: closed.nss
                       , neededGlobalDecls: Nothing
                       , neededNsMembers: neededNsMems
                       , wantedExports: wanted
                       , filterBody: true
                       }

buildPlanRange :: forall r p. CoreDemand r p -> Int -> Int -> Array (Tuple String ModulePlan)
buildPlanRange (CoreDemand c starExpIdxArr) startIdx endIdx = go startIdx Nil
  where
  stopAt = min (A.length c.planTasks) endIdx
  go i acc
    | i >= stopAt = A.fromFoldable acc
    | otherwise = case A.index c.planTasks i of
        Just (Tuple nodeIdx wantedMap) -> case A.index c.nodeArr nodeIdx of
          Just node ->
            let closedEnt = case A.index c.closedArr nodeIdx of
                  Just x -> x
                  Nothing -> Nothing
                visitedEnt = case A.index c.visitedIdsArr nodeIdx of
                  Just x -> x
                  Nothing -> Nothing
                visitedImpEnt = case A.index c.visitedImpArr nodeIdx of
                  Just x -> x
                  Nothing -> Nothing
                globalClosedEnt = case A.index c.globalClosedArr nodeIdx of
                  Just x -> x
                  Nothing -> Nothing
            in case buildPlanOne starExpIdxArr c.activeBoolArr closedEnt visitedEnt visitedImpEnt globalClosedEnt c.active node wantedMap of
                 Just pl -> go (i + 1) (Cons (Tuple node.key pl) acc)
                 Nothing -> go (i + 1) acc
          Nothing -> go (i + 1) acc
        Nothing -> go (i + 1) acc

finishPlans :: forall r p. CoreDemand r p -> Array (Array (Tuple String ModulePlan)) -> DemandResult
finishPlans (CoreDemand c _) batches =
  let allBatchItems = A.concat batches
      plans0 = A.foldl (\m (Tuple k pl) -> Map.insert k pl m) Map.empty allBatchItems
      plans = A.foldl (\m i -> case A.index c.nodeArr i of
        Just node -> case Map.lookup node.key c.ambientFiles of
          Just fInfo | fInfo.canPruneGlobals && not (Map.isEmpty fInfo.outerDecls) && not (Set.member node.key c.ambGlobalFull) ->
            let oe = fromMaybe { locals: Set.empty, deps: Set.empty, trackIdx: Nothing } (Map.lookup node.key c.ambOuterCache)
                pl =
                  { neededDeps: oe.deps
                  , neededSpecAts: Map.empty
                  , neededLocals: oe.locals
                  , neededNamespaces: Set.empty
                  , neededGlobalDecls: Nothing
                  , neededNsMembers: Map.empty
                  , wantedExports: Set.empty
                  , filterBody: true
                  }
            in Map.insert node.key pl m
          _ -> m
        Nothing -> m) plans0 c.activeIndices
  in { active: c.active
     , plans
     , ambientPlans: c.ambientPlans
     , neededAmbient: c.neededAmbient
     , skippedAmbient: c.skippedAmbient
     }

analyzePrepared
  :: forall r
   . (Array String -> Array String -> String -> { idents :: Array String, guards :: Array String })
  -> (Array String -> String -> Boolean)
  -> (String -> { statements :: Array Stmt, history :: Maybe History })
  -> (String -> Array EdgeInfo -> Maybe { bare :: Set.Set String, qualified :: Map.Map String MemberDemand })
  -> Maybe (Map.Map String PreScanEntry)
  -> Array (NodeInfo r)
  -> Names.Index Int
  -> Array String
  -> AmbientPrep
  -> DemandResult
analyzePrepared findMentions mayContainAny parsedOf narrowSource preScans nodeArr nodeIdxMap rootKeys prep =
  let core = analyzePreparedCore findMentions mayContainAny parsedOf narrowSource preScans nodeArr nodeIdxMap rootKeys prep
  in finishPlans core [buildPlanRange core 0 (corePlanCount core)]

type DemandST h =
  { demandedArr :: STA.STArray h (Maybe Demand)
  , activeArr :: STA.STArray h Boolean
  , pendingArr :: STA.STArray h (Maybe PendingDemand)
  , closedArr :: STA.STArray h (Maybe ClosedEntry)
  , visitedIdsArr :: STA.STArray h (Maybe (STA.STArray h Boolean))
  , visitedImpArr :: STA.STArray h (Maybe (STA.STArray h Int))
  , globalClosedArr :: STA.STArray h (Maybe GlobalClosedEntry)
  , scannedUmdArr :: STA.STArray h Boolean
  , scannedGuardsArr :: STA.STArray h Boolean
  , starIndexArr :: STA.STArray h (Maybe StarBarrelIndex)
  , queueArr :: STA.STArray h QueueItem
  , auxRef :: STRef.STRef h AuxWorkState
  , scriptArr :: Array Boolean
  }

stForArray :: forall h a. Array a -> (a -> ST h Unit) -> ST h Unit
stForArray xs f = ST.for 0 (A.length xs) \i -> case A.index xs i of
  Just x -> f x
  Nothing -> pure unit

stForList :: forall h a. List.List a -> (a -> ST h Unit) -> ST h Unit
stForList Nil _ = pure unit
stForList (Cons x xs) f = do
  f x
  stForList xs f

stAnyArray :: forall h a. (a -> ST h Boolean) -> Array a -> ST h Boolean
stAnyArray f xs = go 0
  where
  n = A.length xs
  go i
    | i >= n = pure false
    | otherwise = case A.index xs i of
        Nothing -> pure false
        Just x -> do
          ok <- f x
          if ok then pure true else go (i + 1)

takeSlot :: forall h a. STA.STArray h (Maybe a) -> Int -> ST h (Maybe a)
takeSlot arr idx = do
  m <- STA.peek idx arr
  case m of
    Just (Just v) -> do
      _ <- STA.poke idx Nothing arr
      pure (Just v)
    _ -> pure Nothing

peekSlot :: forall h a. STA.STArray h (Maybe a) -> Int -> ST h (Maybe a)
peekSlot arr idx = do
  m <- STA.peek idx arr
  pure (case m of
    Just x -> x
    Nothing -> Nothing)

peekBool :: forall h. STA.STArray h Boolean -> Int -> ST h Boolean
peekBool arr idx = do
  m <- STA.peek idx arr
  pure (fromMaybe false m)

peekInt :: forall h. STA.STArray h Int -> Int -> ST h Int
peekInt arr idx = do
  m <- STA.peek idx arr
  pure (fromMaybe 0 m)

memberSubsumed :: Maybe MemberDemand -> MemberDemand -> Boolean
memberSubsumed (Just AllMembers) _ = true
memberSubsumed (Just (SubMembers old)) (SubMembers req) = Map.isEmpty (diffDemandMap old req)
memberSubsumed _ _ = false

enqueueDepIdxTop :: forall h. DemandST h -> Int -> Demand -> Boolean -> ST h Unit
enqueueDepIdxTop st depIdx demand fromStar = do
  case demand of
    NeedMap m | Map.isEmpty m ->
      when (not fromStar) (void (STA.poke depIdx true st.activeArr))
    _ -> do
      dem <- peekSlot st.demandedArr depIdx
      case dem of
        Just NeedAll ->
          when (not fromStar) do
            act <- peekBool st.activeArr depIdx
            when (not act) (void (STA.poke depIdx true st.activeArr))
        _ -> pushFileIdxTop st depIdx demand fromStar

enqueueMemberIdxTop :: forall h. DemandST h -> Int -> String -> MemberDemand -> ST h Unit
enqueueMemberIdxTop st depIdx source md = do
  dem <- peekSlot st.demandedArr depIdx
  case dem of
    Just NeedAll -> do
      act <- peekBool st.activeArr depIdx
      when (not act) (void (STA.poke depIdx true st.activeArr))
    Just (NeedMap old) | memberSubsumed (Map.lookup source old) md -> do
      act <- peekBool st.activeArr depIdx
      when (not act) (void (STA.poke depIdx true st.activeArr))
    _ -> do
      prev <- takeSlot st.pendingArr depIdx
      case prev of
        Just p -> case p.demand of
          NeedAll ->
            void (STA.poke depIdx (Just (if p.fromStar then p { fromStar = false } else p)) st.pendingArr)
          NeedMap pm ->
            if memberSubsumed (Map.lookup source pm) md then
              void (STA.poke depIdx (Just (if p.fromStar then p { fromStar = false } else p)) st.pendingArr)
            else
              let nextPm = Map.alter (Just <<< case _ of
                    Nothing -> md
                    Just oldMd -> mergeMember oldMd md) source pm
              in void (STA.poke depIdx (Just { demand: NeedMap nextPm, fromStar: false }) st.pendingArr)
        Nothing -> do
          _ <- STA.poke depIdx (Just { demand: NeedMap (Map.singleton source md), fromStar: false }) st.pendingArr
          void (STA.push (QFile depIdx) st.queueArr)

enqueueEdgeIdxTop :: forall h. Names.Index Int -> DemandST h -> Int -> Maybe String -> String -> Demand -> Boolean -> ST h Unit
enqueueEdgeIdxTop nodeIdxMap st targetIdx target spec demand fromStar =
  if targetIdx >= 0 then do
    enqueueDepIdxTop st targetIdx demand fromStar
    when (A.index st.scriptArr targetIdx == Just true) do
      enqueueSpecDemandTop st spec demand fromStar
  else enqueueEdgeTop nodeIdxMap st target spec demand fromStar

enqueueSpecDemandTop :: forall h. DemandST h -> String -> Demand -> Boolean -> ST h Unit
enqueueSpecDemandTop st spec demand fromStar =
  case demand of
    NeedMap m | Map.isEmpty m -> pure unit
    _ -> do
      aux <- STRef.read st.auxRef
      case Map.lookup spec aux.specDemanded of
        Just NeedAll -> pure unit
        _ -> pushSpecTop st spec demand fromStar

enqueueBindingIdxTop :: forall h. Names.Index Int -> Array EdgeInfo -> DemandST h -> MemberDemand -> PreImportBinding -> ST h Unit
enqueueBindingIdxTop nodeIdxMap edges st combinedMd b =
  case A.index edges b.edgeIdx of
    Just e | e.targetIdx >= 0 -> do
      let dem = if b.source == "=" || b.source == "*" then
                  case combinedMd of
                    AllMembers -> NeedAll
                    SubMembers m -> NeedMap m
                else NeedMap (Map.singleton b.source combinedMd)
      if b.source == "=" || b.source == "*" then
        enqueueDepIdxTop st e.targetIdx dem false
      else enqueueMemberIdxTop st e.targetIdx b.source combinedMd
      when (A.index st.scriptArr e.targetIdx == Just true) do
        enqueueSpecDemandTop st b.spec dem false
    mbE ->
      let dem = if b.source == "=" || b.source == "*" then
                  case combinedMd of
                    AllMembers -> NeedAll
                    SubMembers m -> NeedMap m
                else NeedMap (Map.singleton b.source combinedMd)
          target = case mbE of
            Just e -> e.target
            Nothing -> Nothing
      in enqueueEdgeTop nodeIdxMap st target b.spec dem false

blockKeyTop :: String -> Int -> String
blockKeyTop key blockAt = key <> "#" <> show blockAt

isBlockFullAuxTop :: AuxWorkState -> String -> Boolean
isBlockFullAuxTop aux bk = case Map.lookup bk aux.blockStates of
  Just bst -> bst.full
  Nothing -> false

pushFileIdxTop :: forall h. DemandST h -> Int -> Demand -> Boolean -> ST h Unit
pushFileIdxTop st idx demand fromStar = do
  prev <- takeSlot st.pendingArr idx
  case prev of
    Just p ->
      void (STA.poke idx (Just { demand: mergeDemand p.demand demand, fromStar: p.fromStar && fromStar }) st.pendingArr)
    Nothing -> do
      _ <- STA.poke idx (Just { demand, fromStar }) st.pendingArr
      void (STA.push (QFile idx) st.queueArr)

mergeDemandedMapTop :: forall h. Int -> Map.Map String MemberDemand -> DemandST h -> ST h Unit
mergeDemandedMapTop nodeIdx addMap st = do
  prev <- takeSlot st.demandedArr nodeIdx
  case prev of
    Just (NeedMap oldOwned) ->
      void (STA.poke nodeIdx (Just (NeedMap (mergeDemandMap oldOwned addMap))) st.demandedArr)
    _ ->
      void (STA.poke nodeIdx (Just (NeedMap addMap)) st.demandedArr)

pushFileKeyTop :: forall h. Names.Index Int -> DemandST h -> String -> Demand -> Boolean -> ST h Unit
pushFileKeyTop nodeIdxMap st k demand fromStar = case Names.lookup k nodeIdxMap of
  Just idx -> pushFileIdxTop st idx demand fromStar
  Nothing -> pure unit

pushSpecTop :: forall h. DemandST h -> String -> Demand -> Boolean -> ST h Unit
pushSpecTop st spec demand fromStar = do
  aux <- STRef.read st.auxRef
  case Map.lookup spec aux.pendingSpec of
    Just prev ->
      void (STRef.write (aux { pendingSpec = Map.insert spec { demand: mergeDemand prev.demand demand, fromStar: prev.fromStar && fromStar } aux.pendingSpec }) st.auxRef)
    Nothing -> do
      _ <- STRef.write (aux { pendingSpec = Map.insert spec { demand, fromStar } aux.pendingSpec }) st.auxRef
      void (STA.push (QSpec spec) st.queueArr)

enqueueEdgeTop :: forall h. Names.Index Int -> DemandST h -> Maybe String -> String -> Demand -> Boolean -> ST h Unit
enqueueEdgeTop nodeIdxMap st target spec demand fromStar = do
  case target of
    Just depKey -> case Names.lookup depKey nodeIdxMap of
      Nothing -> pure unit
      Just depIdx -> do
        enqueueDepIdxTop st depIdx demand fromStar
        when (A.index st.scriptArr depIdx == Just true) do
          enqueueSpecDemandTop st spec demand fromStar
    Nothing -> enqueueSpecDemandTop st spec demand fromStar

flushEnqueuesTop :: forall h. Names.Index Int -> DemandST h -> List.List { target :: Maybe String, spec :: String, demand :: Demand, fromStar :: Boolean } -> ST h Unit
flushEnqueuesTop nodeIdxMap st ops = do
  go (List.reverse ops)
  where
  go Nil = pure unit
  go (Cons op rest) = do
    enqueueEdgeTop nodeIdxMap st op.target op.spec op.demand op.fromStar
    go rest

propagateBareEdgeTop :: forall r h. Names.Index Int -> Array (NodeInfo r) -> DemandST h -> EdgeInfo -> ST h Unit
propagateBareEdgeTop nodeIdxMap nodeArr st e =
  if e.targetIdx >= 0 then
    case A.index nodeArr e.targetIdx of
      Just depNode | depNode.contributor || not depNode.external || not (A.null depNode.augTargets) ->
        enqueueDepIdxTop st e.targetIdx NeedAll false
      _ -> pure unit
  else case e.target of
    Just depKey -> case Names.lookup depKey nodeIdxMap of
      Just depIdx -> case A.index nodeArr depIdx of
        Just depNode | depNode.contributor || not depNode.external || not (A.null depNode.augTargets) ->
          enqueueDepIdxTop st depIdx NeedAll false
        _ -> pure unit
      Nothing -> pure unit
    Nothing -> pure unit

alreadyFullIdxTop :: forall h. DemandST h -> Int -> ST h Boolean
alreadyFullIdxTop st idx =
  if idx >= 0 && A.index st.scriptArr idx /= Just true then do
    cur <- peekSlot st.demandedArr idx
    case cur of
      Just NeedAll -> pure true
      _ -> do
        pend <- peekSlot st.pendingArr idx
        pure (case pend of
          Just { demand: NeedAll, fromStar: false } -> true
          _ -> false)
  else pure false

propagateRawEdgeTop :: forall r h. Names.Index Int -> Array (NodeInfo r) -> DemandST h -> EdgeInfo -> ST h Unit
propagateRawEdgeTop nodeIdxMap nodeArr st e = do
  if e.bare then propagateBareEdgeTop nodeIdxMap nodeArr st e
  else do
    alreadyFull <- alreadyFullIdxTop st e.targetIdx
    when (not alreadyFull) do
      let dem = if e.star || A.null e.names || A.any (\s -> s.source == "*" || s.source == "=") e.names
                then NeedAll
                else NeedMap (allMembersFromArray (map _.source e.names))
      enqueueEdgeIdxTop nodeIdxMap st e.targetIdx e.target e.spec dem false

propagateRawEdgesTop :: forall r h. Names.Index Int -> Array (NodeInfo r) -> DemandST h -> Array EdgeInfo -> ST h Unit
propagateRawEdgesTop nodeIdxMap nodeArr st edges = do
  go 0
  where
  n = A.length edges
  go i
    | i >= n = pure unit
    | otherwise = case A.index edges i of
        Nothing -> pure unit
        Just e -> do
          propagateRawEdgeTop nodeIdxMap nodeArr st e
          go (i + 1)

propagateAllEdgesTop :: forall r h. Names.Index Int -> Array (NodeInfo r) -> Boolean -> Maybe NarrowInfo -> DemandST h -> Array EdgeInfo -> ST h Unit
propagateAllEdgesTop nodeIdxMap nodeArr isExternal mbNarrow st edges = go 0
  where
  n = A.length edges
  go i
    | i >= n = pure unit
    | otherwise = case A.index edges i of
        Nothing -> pure unit
        Just e -> do
          if e.bare then propagateBareEdgeTop nodeIdxMap nodeArr st e
          else do
            alreadyFull <- alreadyFullIdxTop st e.targetIdx
            when (not alreadyFull) do
              case mbNarrow, e.names of
                Just info, [sp]
                  | not e.star && not e.forward && (sp.source == "*" || sp.source == "=")
                  , not (Set.member sp.local info.exported)
                  , not (Set.member sp.local info.refs.bare) ->
                      case Map.lookup sp.local info.refs.qualified of
                        Just (SubMembers m) | not (Map.isEmpty m) -> enqueueEdgeIdxTop nodeIdxMap st e.targetIdx e.target e.spec (NeedMap m) false
                        Just AllMembers -> enqueueEdgeIdxTop nodeIdxMap st e.targetIdx e.target e.spec NeedAll false
                        _ -> if isExternal && sp.source == "*" then pure unit else propagateRawEdgeTop nodeIdxMap nodeArr st e
                Just info, specs
                  | not e.star && not e.forward && not (A.null specs) && not (A.any (\s -> s.source == "*" || s.source == "=") specs) -> do
                      let addSpec m sp =
                            let md =
                                  if Set.member sp.local info.exported || Set.member sp.local info.refs.bare then AllMembers
                                  else case Map.lookup sp.local info.refs.qualified of
                                    Just sub -> sub
                                    Nothing -> AllMembers
                            in Map.insertWith mergeMember sp.source md m
                          demMap = foldl addSpec Map.empty specs
                      enqueueEdgeIdxTop nodeIdxMap st e.targetIdx e.target e.spec (NeedMap demMap) false
                _, _ -> propagateRawEdgeTop nodeIdxMap nodeArr st e
          go (i + 1)

enqueueUmdTriggerTop :: forall r h. Names.Index Int -> Array (NodeInfo r) -> AmbientInfoRec -> String -> String -> DemandST h -> String -> ST h Unit
enqueueUmdTriggerTop nodeIdxMap nodeArr ambientInfo selfKey nm st k = do
  aux <- STRef.read st.auxRef
  if k == selfKey || Set.member k aux.triggeredUmd then pure unit
  else if Set.member k ambientInfo.globalPruneKeys || Set.member k ambientInfo.ambGlobalPruneKeys || Set.member k ambientInfo.lazyPendingKeys then
    case Names.lookup k nodeIdxMap of
      Just idx -> do
        dem <- peekSlot st.demandedArr idx
        case dem of
          Just NeedAll -> pure unit
          Just (NeedMap m) | Map.member nm m -> pure unit
          _ -> pushFileIdxTop st idx (NeedMap (Map.singleton nm AllMembers)) false
      Nothing -> pure unit
  else do
    _ <- STRef.write (aux { triggeredUmd = Set.insert k aux.triggeredUmd }) st.auxRef
    case Names.lookup k nodeIdxMap >>= A.index nodeArr of
      Just { pre: Precomputed { prune } } | prune.hasGlobalBlock && not prune.hasOpaqueStmt ->
        pushFileKeyTop nodeIdxMap st k (NeedMap (Map.singleton "@global" AllMembers)) false
      _ -> pushFileKeyTop nodeIdxMap st k NeedAll false

enqueueUmdTriggersArr :: forall r h. Names.Index Int -> Array (NodeInfo r) -> AmbientInfoRec -> String -> String -> DemandST h -> Array String -> ST h Unit
enqueueUmdTriggersArr nodeIdxMap nodeArr ambientInfo selfKey nm st ks = go 0
  where
  n = A.length ks
  go i
    | i >= n = pure unit
    | otherwise = case A.index ks i of
        Nothing -> pure unit
        Just k -> do
          enqueueUmdTriggerTop nodeIdxMap nodeArr ambientInfo selfKey nm st k
          go (i + 1)

applyGuardMentionsTop :: forall r h. Names.Index Int -> Array (NodeInfo r) -> Map.Map String AmbientFileInfo -> AmbientInfoRec -> DemandST h -> String -> Array String -> ST h Unit
applyGuardMentionsTop nodeIdxMap nodeArr ambientFiles ambientInfo st selfKey mentions = goM 0
  where
  nM = A.length mentions
  goH hits j nH
    | j >= nH = pure unit
    | otherwise = case A.index hits j of
        Nothing -> pure unit
        Just hit -> do
          when (hit.key /= selfKey) do
            aux <- STRef.read st.auxRef
            let bk = blockKeyTop hit.key hit.blockAt
            when (not (Set.member bk aux.triggeredGuardedBlocks || isBlockFullAuxTop aux bk)) do
              _ <- STRef.write (aux { triggeredGuardedBlocks = Set.insert bk aux.triggeredGuardedBlocks }) st.auxRef
              case Map.lookup hit.key ambientFiles >>= (\mf -> Map.lookup hit.blockAt mf.blocks) of
                Just blk -> propagateRawEdgesTop nodeIdxMap nodeArr st blk.guardedEdges
                Nothing -> pure unit
          goH hits (j + 1) nH
  goM i
    | i >= nM = pure unit
    | otherwise = case A.index mentions i of
        Nothing -> pure unit
        Just nm -> do
          case Names.lookup nm ambientInfo.guardExactIdx of
            Nothing -> pure unit
            Just hits -> goH hits 0 (A.length hits)
          goM (i + 1)

triggerUmdForPrunedTop :: forall r h. Names.Index Int -> Array (NodeInfo r) -> Map.Map String AmbientFileInfo -> AmbientInfoRec -> DemandST h -> String -> RefAcc -> ST h Unit
triggerUmdForPrunedTop nodeIdxMap nodeArr ambientFiles ambientInfo st key refs = do
  let hasFree = not (Set.isEmpty refs.free)
      hasRoots = not (Set.isEmpty refs.roots)
      hasGuards = not (Set.isEmpty refs.guardHits)
  when (hasFree || hasRoots) do
    aux <- STRef.read st.auxRef
    let allNonPruneDone = Set.isEmpty ambientInfo.globalPruneKeys && Set.isEmpty ambientInfo.ambGlobalPruneKeys && Set.isEmpty ambientInfo.lazyPendingKeys && Set.size aux.triggeredUmd >= A.length ambientInfo.allUmdKeys
    when (not (A.null ambientInfo.umdEntries || allNonPruneDone)) do
      let lookupAndEnqueue nm = case Names.lookup nm ambientInfo.umdIdx of
            Just ks -> enqueueUmdTriggersArr nodeIdxMap nodeArr ambientInfo key nm st ks
            Nothing -> pure unit
      when hasFree do
        let arr = Set.toUnfoldable refs.free :: Array String
            n = A.length arr
            goF i
              | i >= n = pure unit
              | otherwise = case A.index arr i of
                  Nothing -> pure unit
                  Just nm -> do
                    if CU.take 3 nm == "@q#" then lookupAndEnqueue (CU.drop 3 nm)
                    else do
                      lookupAndEnqueue nm
                      when (Names.member nm ambientInfo.umdNsRootIdx) (lookupAndEnqueue ("@ns#" <> nm))
                    goF (i + 1)
        goF 0
      when hasRoots do
        let arr = Set.toUnfoldable refs.roots :: Array String
            n = A.length arr
            goR i
              | i >= n = pure unit
              | otherwise = case A.index arr i of
                  Nothing -> pure unit
                  Just nm -> do
                    when (Names.member nm ambientInfo.umdCombinedIdx) do
                      lookupAndEnqueue nm
                      when (Set.member nm refs.bare && Names.member nm ambientInfo.umdNsRootIdx) (lookupAndEnqueue ("@ns#" <> nm))
                    goR (i + 1)
        goR 0
  when hasGuards (applyGuardMentionsTop nodeIdxMap nodeArr ambientFiles ambientInfo st key (Set.toUnfoldable refs.guardHits :: Array String))

analyzePreparedCore
  :: forall r
   . (Array String -> Array String -> String -> { idents :: Array String, guards :: Array String })
  -> (Array String -> String -> Boolean)
  -> (String -> { statements :: Array Stmt, history :: Maybe History })
  -> (String -> Array EdgeInfo -> Maybe { bare :: Set.Set String, qualified :: Map.Map String MemberDemand })
  -> Maybe (Map.Map String PreScanEntry)
  -> Array (NodeInfo r)
  -> Names.Index Int
  -> Array String
  -> AmbientPrep
  -> CoreDemand r Unit
analyzePreparedCore findMentions mayContainAny parsedOf narrowSource preScans nodeArr nodeIdxMap rootKeys prep =
  analyzePreparedCoreWith findMentions mayContainAny parsedOf narrowSource (const Nothing) preScans nodeArr nodeIdxMap rootKeys prep

analyzePreparedCoreWith
  :: forall r p
   . (Array String -> Array String -> String -> { idents :: Array String, guards :: Array String })
  -> (Array String -> String -> Boolean)
  -> (String -> { statements :: Array Stmt, history :: Maybe History })
  -> (String -> Array EdgeInfo -> Maybe { bare :: Set.Set String, qualified :: Map.Map String MemberDemand })
  -> (String -> Maybe (Tuple p (Tuple Precomputed (Array EdgeInfo))))
  -> Maybe (Map.Map String PreScanEntry)
  -> Array (NodeInfo r)
  -> Names.Index Int
  -> Array String
  -> AmbientPrep
  -> CoreDemand r p
analyzePreparedCoreWith findMentions mayContainAny parsedOf narrowSource materializeAmbient preScans nodeArr nodeIdxMap rootKeys prep =
  (mkCoreEngine findMentions mayContainAny parsedOf narrowSource preScans nodeArr nodeIdxMap rootKeys prep).runPure materializeAmbient

analyzePreparedCoreEff
  :: forall r p
   . (Array String -> Array String -> String -> { idents :: Array String, guards :: Array String })
  -> (Array String -> String -> Boolean)
  -> (String -> { statements :: Array Stmt, history :: Maybe History })
  -> (String -> Array EdgeInfo -> Maybe { bare :: Set.Set String, qualified :: Map.Map String MemberDemand })
  -> { isLazy :: String -> Boolean
     , submit :: String -> Effect Unit
     , submitBatch :: Array String -> Effect Unit
     , await :: String -> Effect (Maybe (MaterializedAmbient p))
     , scanGuards :: Array String -> Array String -> Effect (Array (Tuple String (Array String)))
     }
  -> Maybe (Map.Map String PreScanEntry)
  -> Array (NodeInfo r)
  -> Names.Index Int
  -> Array String
  -> AmbientPrep
  -> Effect (CoreDemand r p)
analyzePreparedCoreEff findMentions mayContainAny parsedOf narrowSource ambHooks preScans nodeArr nodeIdxMap rootKeys prep =
  (mkCoreEngine findMentions mayContainAny parsedOf narrowSource preScans nodeArr nodeIdxMap rootKeys prep).runEff ambHooks

data DeferredAmbItem
  = DefSpec { key :: String, spec :: String, demand :: Demand, fromStar :: Boolean }
  | DefFile { key :: String, nodeIdx :: Int, demand :: Demand, fromStar :: Boolean }

forEachEff :: forall a. (a -> Effect Unit) -> Array a -> Effect Unit
forEachEff f xs = go 0
  where
  n = A.length xs
  go i
    | i >= n = pure unit
    | otherwise = case A.index xs i of
        Nothing -> pure unit
        Just x -> do
          f x
          go (i + 1)

mkCoreEngine
  :: forall r p
   . (Array String -> Array String -> String -> { idents :: Array String, guards :: Array String })
  -> (Array String -> String -> Boolean)
  -> (String -> { statements :: Array Stmt, history :: Maybe History })
  -> (String -> Array EdgeInfo -> Maybe { bare :: Set.Set String, qualified :: Map.Map String MemberDemand })
  -> Maybe (Map.Map String PreScanEntry)
  -> Array (NodeInfo r)
  -> Names.Index Int
  -> Array String
  -> AmbientPrep
  -> { runPure :: (String -> Maybe (Tuple p (Tuple Precomputed (Array EdgeInfo)))) -> CoreDemand r p
     , runEff :: { isLazy :: String -> Boolean
                 , submit :: String -> Effect Unit
                 , submitBatch :: Array String -> Effect Unit
                 , await :: String -> Effect (Maybe (MaterializedAmbient p))
                 , scanGuards :: Array String -> Array String -> Effect (Array (Tuple String (Array String)))
                 } -> Effect (CoreDemand r p)
     }
mkCoreEngine findMentions mayContainAny parsedOf narrowSource preScans nodeArr nodeIdxMap rootKeys (AmbientPrep prep) =
  { runPure, runEff }
  where
  initAux :: AuxWorkState
  initAux =
    { specDemanded: Map.empty
    , pendingSpec: Map.empty
    , triggeredAmbient: Set.empty
    , triggeredUmd: Set.empty
    , triggeredGuardedBlocks: Set.empty
    , blockStates: Map.empty
    , ambOuterCache: Map.empty
    , ambGlobalFull: Set.empty
    }
  nNodes = A.length nodeArr
  initCoreST
    :: forall h
     . ST h
         { st :: DemandST h
         , starExpCacheArr :: STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
         , dynAmbRef :: STRef.STRef h (Map.Map String (Maybe AmbientFileInfo))
         , dynPreRef :: STRef.STRef h (Map.Map String (Tuple Precomputed (Array EdgeInfo)))
         , dynGuardsRef :: STRef.STRef h (Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
         , dynMatArr :: STA.STArray h (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
         , submittedRef :: STRef.STRef h (Set.Set String)
         , deferredArr :: STA.STArray h DeferredAmbItem
         , defHeadRef :: STRef.STRef h Int
         , qHeadRef :: STRef.STRef h Int
         }
  initCoreST = do
    demandedArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe Demand))
    activeArr <- STA.unsafeThaw (A.replicate nNodes false)
    pendingArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe PendingDemand))
    closedArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe ClosedEntry))
    visitedIdsArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe (STA.STArray h Boolean)))
    visitedImpArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe (STA.STArray h Int)))
    globalClosedArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe GlobalClosedEntry))
    scannedUmdArr <- STA.unsafeThaw (A.replicate nNodes false)
    scannedGuardsArr <- STA.unsafeThaw (A.replicate nNodes false)
    starIndexArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe StarBarrelIndex))
    starExpCacheArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit)))))
    queueArr <- STA.new
    auxRef <- STRef.new initAux
    dynAmbRef <- STRef.new (Map.empty :: Map.Map String (Maybe AmbientFileInfo))
    dynPreRef <- STRef.new (Map.empty :: Map.Map String (Tuple Precomputed (Array EdgeInfo)))
    dynGuardsRef <- STRef.new ([] :: Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
    dynMatArr <- STA.new
    submittedRef <- STRef.new Set.empty
    deferredArr <- STA.new
    defHeadRef <- STRef.new 0
    qHeadRef <- STRef.new 0
    let st :: DemandST h
        st = { demandedArr, activeArr, pendingArr, closedArr, visitedIdsArr, visitedImpArr, globalClosedArr, scannedUmdArr, scannedGuardsArr, starIndexArr, queueArr, auxRef, scriptArr: map _.isScript nodeArr }
    stForArray (Set.toUnfoldable seedSet :: Array Int) \i -> do
      let dem = case A.index nodeArr i of
            Just { pre: Precomputed { prune } } | prune.hasGlobalBlock && not prune.hasOpaqueStmt ->
              NeedMap (Map.singleton "@global" AllMembers)
            _ -> NeedAll
      pushFileIdx st i dem false
    pure { st, starExpCacheArr, dynAmbRef, dynPreRef, dynGuardsRef, dynMatArr, submittedRef, deferredArr, defHeadRef, qHeadRef }

  finishCoreST
    :: forall h
     . { st :: DemandST h
       , starExpCacheArr :: STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
       , dynAmbRef :: STRef.STRef h (Map.Map String (Maybe AmbientFileInfo))
       , dynPreRef :: STRef.STRef h (Map.Map String (Tuple Precomputed (Array EdgeInfo)))
       , dynGuardsRef :: STRef.STRef h (Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
       , dynMatArr :: STA.STArray h (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
       , submittedRef :: STRef.STRef h (Set.Set String)
       , deferredArr :: STA.STArray h DeferredAmbItem
       , defHeadRef :: STRef.STRef h Int
       , qHeadRef :: STRef.STRef h Int
       }
    -> ST h (Tuple
         { activeBoolArr :: Array Boolean
         , activeIndices :: Array Int
         , planTasks :: Array (Tuple Int (Map.Map String MemberDemand))
         , closedArr :: Array (Maybe ClosedEntry)
         , visitedIdsArr :: Array (Maybe (Array Boolean))
         , visitedImpArr :: Array (Maybe (Array Int))
         , globalClosedArr :: Array (Maybe GlobalClosedEntry)
         , finalAux :: AuxWorkState
         , finalDynAmb :: Map.Map String (Maybe AmbientFileInfo)
         , finalDynMat :: Array (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
         }
         (Array (Maybe (Names.Index Unit))))
  finishCoreST runSt = do
    let st = runSt.st
        starExpCacheArr = runSt.starExpCacheArr
    activeIdxArr <- STA.new
    planTaskArr <- STA.new
    frozenVisArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe (Array Boolean)))
    frozenImpArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe (Array Int)))
    starExpIdxArr <- STA.unsafeThaw (A.replicate nNodes (Nothing :: Maybe (Names.Index Unit)))
    ST.for 0 nNodes \i -> do
      act <- peekBool st.activeArr i
      when act do
        _ <- STA.push i activeIdxArr
        dem <- peekSlot st.demandedArr i
        case dem of
          Just (NeedMap wantedMap) -> do
            _ <- STA.push (Tuple i wantedMap) planTaskArr
            mbVis <- peekSlot st.visitedIdsArr i
            case mbVis of
              Just vis -> do
                fv <- STA.unsafeFreeze vis
                void (STA.poke i (Just fv) frozenVisArr)
              Nothing -> pure unit
            mbImp <- peekSlot st.visitedImpArr i
            case mbImp of
              Just imp -> do
                fi <- STA.unsafeFreeze imp
                void (STA.poke i (Just fi) frozenImpArr)
              Nothing -> pure unit
            case A.index nodeArr i of
              Just pNode ->
                let Precomputed { prune: pIdx } = pNode.pre
                in when (pIdx.prunable && not (A.null pIdx.forwardEdgeIndices)) do
                     ST.for 0 (A.length pIdx.forwardEdgeIndices) \fi -> case A.index pIdx.forwardEdgeIndices fi >>= A.index pNode.edges of
                       Just e | e.star && e.targetIdx >= 0 -> do
                         tAct <- peekBool st.activeArr e.targetIdx
                         when tAct do
                           cur <- peekSlot starExpIdxArr e.targetIdx
                           case cur of
                             Just _ -> pure unit
                             Nothing -> do
                               resolved <- resolveStarExportsST starExpCacheArr e.targetIdx
                               case resolved of
                                 Just (Tuple _ expsIdx) -> void (STA.poke e.targetIdx (Just expsIdx) starExpIdxArr)
                                 Nothing -> pure unit
                       _ -> pure unit
              Nothing -> pure unit
          _ -> pure unit
    activeBoolOut <- STA.unsafeFreeze st.activeArr
    activeIndicesOut <- STA.unsafeFreeze activeIdxArr
    planTasks <- STA.unsafeFreeze planTaskArr
    frozenClosed <- STA.unsafeFreeze st.closedArr
    frozenVisited <- STA.unsafeFreeze frozenVisArr
    frozenImp <- STA.unsafeFreeze frozenImpArr
    frozenGlobalClosed <- STA.unsafeFreeze st.globalClosedArr
    frozenStarIdx <- STA.unsafeFreeze starExpIdxArr
    finalAux <- STRef.read st.auxRef
    finalDynAmb <- STRef.read runSt.dynAmbRef
    finalDynMat <- STA.unsafeFreeze runSt.dynMatArr
    pure (Tuple { activeBoolArr: activeBoolOut, activeIndices: activeIndicesOut, planTasks, closedArr: frozenClosed, visitedIdsArr: frozenVisited, visitedImpArr: frozenImp, globalClosedArr: frozenGlobalClosed, finalAux, finalDynAmb, finalDynMat } frozenStarIdx)

  assembleCore (Tuple stOut frozenStarExpIdx) =
    let activeIndices = stOut.activeIndices
        active = foldl (\s i -> case A.index nodeArr i of
          Just n -> Set.insert n.key s
          Nothing -> s) Set.empty activeIndices
        allAmbientFiles =
          if Map.isEmpty stOut.finalDynAmb then ambientFiles
          else Map.union ambientFiles (Map.mapMaybe identity stOut.finalDynAmb)
        finalNodeArr =
          if A.null stOut.finalDynMat then nodeArr
          else ST.run do
            arr <- STA.thaw nodeArr
            ST.for 0 (A.length stOut.finalDynMat) \i -> case A.index stOut.finalDynMat i of
              Just (Tuple k (Tuple _ (Tuple matPre matEdges))) -> case Names.lookup k nodeIdxMap of
                Just slotIdx -> do
                  mN <- STA.peek slotIdx arr
                  case mN of
                    Just n -> void (STA.poke slotIdx (n { pre = matPre, edges = matEdges }) arr)
                    Nothing -> pure unit
                Nothing -> pure unit
              Nothing -> pure unit
            STA.unsafeFreeze arr
        directPureAmb = Set.difference (Set.intersection ambientInfo.allPure active) stOut.finalAux.triggeredAmbient
        neededAmbAll = Set.union stOut.finalAux.triggeredAmbient directPureAmb
        ambientPlans = buildAmbientPlansWith allAmbientFiles (Set.difference active directPureAmb) stOut.finalAux.blockStates stOut.finalAux.triggeredGuardedBlocks stOut.finalAux.ambGlobalFull
        skippedAmbient = Set.union ambientInfo.allBarrel (Set.difference ambientInfo.allPure neededAmbAll)
    in CoreDemand
       { nodeArr: finalNodeArr
       , active
       , activeBoolArr: stOut.activeBoolArr
       , activeIndices
       , planTasks: stOut.planTasks
       , closedArr: stOut.closedArr
       , visitedIdsArr: stOut.visitedIdsArr
       , visitedImpArr: stOut.visitedImpArr
       , globalClosedArr: stOut.globalClosedArr
       , ambientFiles: allAmbientFiles
       , ambOuterCache: stOut.finalAux.ambOuterCache
       , ambGlobalFull: stOut.finalAux.ambGlobalFull
       , ambientPlans
       , neededAmbient: neededAmbAll
       , skippedAmbient
       , materialized: stOut.finalDynMat
       }
       frozenStarExpIdx

  runPure materializeAmbient =
    assembleCore (ST.run do
      runSt <- initCoreST
      doneRef <- STRef.new false
      ST.while (map not (STRef.read doneRef)) do
        ST.while
          (do
            qh <- STRef.read runSt.qHeadRef
            ql <- STA.length runSt.st.queueArr
            pure (qh < ql))
          (do
            qh <- STRef.read runSt.qHeadRef
            _ <- STRef.write (qh + 1) runSt.qHeadRef
            mItem <- STA.peek qh runSt.st.queueArr
            case mItem of
              Just (QFile idx) -> stepFilePure materializeAmbient runSt.dynAmbRef runSt.dynPreRef runSt.dynGuardsRef runSt.dynMatArr runSt.starExpCacheArr runSt.st idx
              Just (QSpec spec) -> stepSpec materializeAmbient runSt.dynAmbRef runSt.dynPreRef runSt.dynGuardsRef runSt.dynMatArr runSt.st spec
              Nothing -> pure unit)
        hit <- checkDynamicGuardsST runSt.dynGuardsRef runSt.st
        when (not hit) (void (STRef.write true doneRef))
      finishCoreST runSt)

  runEff ambHooks = do
    runSt <- liftST (initCoreST :: ST Global _)
    let drainUntilSubmitST = do
          toSubArr <- STA.new
          ST.while
            (do
              nSub <- STA.length toSubArr
              if nSub > 0 then pure false
              else do
                qh <- STRef.read runSt.qHeadRef
                ql <- STA.length runSt.st.queueArr
                pure (qh < ql))
            (do
              qh <- STRef.read runSt.qHeadRef
              _ <- STRef.write (qh + 1) runSt.qHeadRef
              mItem <- STA.peek qh runSt.st.queueArr
              case mItem of
                Just (QFile idx) -> stepFileDeferred ambHooks.isLazy runSt.dynAmbRef runSt.dynPreRef runSt.submittedRef runSt.deferredArr toSubArr runSt.starExpCacheArr runSt.st idx
                Just (QSpec spec) -> stepSpecDeferred ambHooks.isLazy runSt.dynAmbRef runSt.submittedRef runSt.deferredArr toSubArr runSt.st spec
                Nothing -> pure unit)
          STA.unsafeFreeze toSubArr
        popDeferredBatchST = do
          dh <- STRef.read runSt.defHeadRef
          dl <- STA.length runSt.deferredArr
          if dh >= dl then pure []
          else do
            _ <- STRef.write dl runSt.defHeadRef
            out <- STA.new
            ST.for dh dl \i -> do
              mIt <- STA.peek i runSt.deferredArr
              case mIt of
                Just it -> void (STA.push it out)
                Nothing -> pure unit
            STA.unsafeFreeze out
        isDynCachedST k = do
          m <- STRef.read runSt.dynAmbRef
          pure (Map.member k m)
        itemKey = case _ of
          DefSpec r -> r.key
          DefFile r -> r.key
        applyOne it = do
          let k = itemKey it
          cached <- liftST (isDynCachedST k)
          if cached then
            liftST (applyDeferredAmbST runSt.starExpCacheArr runSt.dynAmbRef runSt.dynPreRef runSt.dynGuardsRef runSt.dynMatArr runSt.st it Nothing)
          else do
            mbMat <- ambHooks.await k
            liftST (applyDeferredAmbST runSt.starExpCacheArr runSt.dynAmbRef runSt.dynPreRef runSt.dynGuardsRef runSt.dynMatArr runSt.st it mbMat)
        initPrefetchKeys =
          let addUmdKeys s nm = case Names.lookup nm ambientInfo.umdIdx of
                Nothing -> s
                Just ks -> foldl (\acc k -> if Set.member k ambientInfo.lazyPendingKeys && ambHooks.isLazy k then Set.insert k acc else acc) s ks
              fromPreScans = case preScans of
                Nothing -> Set.empty
                Just sparse -> foldl (\s (PreScanEntry ps) -> case ps.mentions of
                  Nothing -> s
                  Just m -> foldl addUmdKeys s m.idents) Set.empty sparse
              fromSeeds = foldl (\s idx -> case A.index nodeArr idx of
                Nothing -> s
                Just n -> foldl (\s2 e ->
                  if e.target /= Nothing then s2
                  else case Map.lookup e.spec ambientInfo.exact of
                    Nothing -> s2
                    Just ks -> foldl (\acc k -> if ambHooks.isLazy k then Set.insert k acc else acc) s2 ks) s n.edges) fromPreScans seedSet
          in Set.toUnfoldable fromSeeds :: Array String
        collectDynGuardWorkST = do
          allDyn <- STRef.read runSt.dynGuardsRef
          if A.null allDyn then pure Nothing
          else do
            aux0 <- STRef.read runSt.st.auxRef
            let pending = A.filter (\g ->
                  let bk = blockKey g.key g.blockAt
                  in not (Set.member bk aux0.triggeredGuardedBlocks || isBlockFullAuxTop aux0 bk)) allDyn
            if A.null pending then pure Nothing
            else do
              let guardMap = foldl (\m g -> foldl (\m2 gn -> Map.insertWith (<>) gn [g] m2) m g.blk.guardNames) Map.empty pending
                  guardNames = Set.toUnfoldable (Map.keys guardMap) :: Array String
              keysArr <- STA.new
              ST.for 0 nNodes \i -> do
                act <- peekBool runSt.st.activeArr i
                dem <- peekSlot runSt.st.demandedArr i
                when (act || isJust dem) do
                  case A.index nodeArr i of
                    Nothing -> pure unit
                    Just node ->
                      when (A.any (\g -> g.key /= node.key) pending) (void (STA.push node.key keysArr))
              activeKeys <- STA.unsafeFreeze keysArr
              pure (Just { guardMap, guardNames, activeKeys })
        applyDynGuardHitsST guardMap hits = do
          triggeredRef <- STRef.new false
          stForArray hits \(Tuple nodeKey foundGuards) ->
            stForArray foundGuards \gn -> case Map.lookup gn guardMap of
              Nothing -> pure unit
              Just gHits -> stForArray gHits \hit -> when (hit.key /= nodeKey) do
                aux <- STRef.read runSt.st.auxRef
                let bk = blockKey hit.key hit.blockAt
                when (not (Set.member bk aux.triggeredGuardedBlocks || isBlockFullAuxTop aux bk)) do
                  _ <- STRef.write (aux { triggeredGuardedBlocks = Set.insert bk aux.triggeredGuardedBlocks }) runSt.st.auxRef
                  propagateRawEdgesTop nodeIdxMap nodeArr runSt.st hit.blk.guardedEdges
                  void (STRef.write true triggeredRef)
          STRef.read triggeredRef
        loop _ = do
          toSub <- liftST drainUntilSubmitST
          if not (A.null toSub) then do
            forEachEff ambHooks.submit toSub
            loop unit
          else do
            batch <- liftST popDeferredBatchST
            if not (A.null batch) then do
              forEachEff applyOne batch
              loop unit
            else do
              mbWork <- liftST collectDynGuardWorkST
              case mbWork of
                Nothing -> pure unit
                Just w -> do
                  hits <- ambHooks.scanGuards w.guardNames w.activeKeys
                  hit <- liftST (applyDynGuardHitsST w.guardMap hits)
                  when hit (loop unit)
    when (not (A.null initPrefetchKeys)) (ambHooks.submitBatch initPrefetchKeys)
    loop unit
    res <- liftST (finishCoreST runSt)
    pure (assembleCore res)

  ambientFiles = prep.ambientFiles
  ambientInfo = prep.ambientInfo
  preScanArr :: Maybe (Array (Maybe PreScanEntry))
  preScanArr = case preScans of
    Nothing -> Nothing
    Just sparse -> Just (ST.run do
      arr <- STA.unsafeThaw (A.replicate (A.length nodeArr) (Nothing :: Maybe PreScanEntry))
      stForArray (Map.toUnfoldable sparse :: Array (Tuple String PreScanEntry)) \(Tuple k v) ->
        case Names.lookup k nodeIdxMap of
          Just idx -> void (STA.poke idx (Just v) arr)
          Nothing -> pure unit
      STA.unsafeFreeze arr)
  addSeedKey s k = case Names.lookup k nodeIdxMap of
    Just idx -> Set.insert idx s
    Nothing -> s
  hasGlobalEscape = not (Set.isEmpty ambientInfo.lazyGlobalKeys) && A.any (\n ->
    not n.external && (n.isScript || n.hasGlobalAccess || mayContainAny ["globalThis", "window", "self", "global"] n.key)) nodeArr
  seedSet = foldlWithIndex (\i s n ->
    let isSeed = not n.external || not n.declaration || not n.cleanSyntax
          || (n.contributor && not n.pureAmbient && not n.pureRefBarrel && not n.pureUmd
              && (hasGlobalEscape || not (Set.member n.key ambientInfo.lazyGlobalKeys)))
    in if isSeed then foldl addSeedKey (Set.insert i s) n.augTargets else s) (foldl addSeedKey Set.empty rootKeys) nodeArr
  unsafeExportSet = foldl (\s n -> if A.null n.augTargets then s else foldl addSeedKey s n.augTargets) seedSet nodeArr

  blockKey = blockKeyTop

  pushFileIdx :: forall h. DemandST h -> Int -> Demand -> Boolean -> ST h Unit
  pushFileIdx = pushFileIdxTop

  mergeDemandedMap :: forall h. Int -> Map.Map String MemberDemand -> DemandST h -> ST h Unit
  mergeDemandedMap = mergeDemandedMapTop

  pushFileKey :: forall h. DemandST h -> String -> Demand -> Boolean -> ST h Unit
  pushFileKey = pushFileKeyTop nodeIdxMap

  enqueueEdge :: forall h. DemandST h -> Maybe String -> String -> Demand -> Boolean -> ST h Unit
  enqueueEdge = enqueueEdgeTop nodeIdxMap

  flushEnqueues :: forall h. DemandST h -> List.List { target :: Maybe String, spec :: String, demand :: Demand, fromStar :: Boolean } -> ST h Unit
  flushEnqueues = flushEnqueuesTop nodeIdxMap

  resolveStarExportsST
    :: forall h
     . STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> Int
    -> ST h (Maybe (Tuple (Set.Set String) (Names.Index Unit)))
  resolveStarExportsST starExpCacheArr di
    | di < 0 || di >= A.length nodeArr || Set.member di unsafeExportSet = pure Nothing
    | otherwise = case A.index nodeArr di of
        Nothing -> pure Nothing
        Just targetNode ->
          let Precomputed { prune: p } = targetNode.pre
          in if not p.prunable || p.hasOpaqueStmt then pure Nothing
             else case p.knownExports, p.knownExportsIdx of
               Just exps, Just expsIdx -> pure (Just (Tuple exps expsIdx))
               _, _ -> do
                 cached <- peekSlot starExpCacheArr di
                 case cached of
                   Just res -> pure res
                   Nothing -> do
                     let ownOf pu =
                           let s0 = pu.directExports
                               s1 = foldlWithIndex (\k s _ -> Set.insert k s) s0 pu.localReexports
                           in foldl (\s specs -> foldl (\acc sp -> Set.insert sp.local acc) s specs) s1 pu.clauseByFrom
                         go Nil _ acc = pure (Just acc)
                         go (Cons u rest) vis acc =
                           if Set.member u unsafeExportSet then pure Nothing
                           else case A.index nodeArr u of
                             Nothing -> pure Nothing
                             Just uNode ->
                               let Precomputed { prune: pu } = uNode.pre
                               in if not pu.prunable || pu.hasOpaqueStmt then pure Nothing
                                  else case pu.knownExports of
                                    Just exps -> go rest vis (Set.union exps acc)
                                    Nothing -> do
                                      uCached <- peekSlot starExpCacheArr u
                                      case uCached of
                                        Just Nothing -> pure Nothing
                                        Just (Just (Tuple exps _)) -> go rest vis (Set.union exps acc)
                                        Nothing ->
                                          let acc' = Set.union (ownOf pu) acc
                                              addStar (Just stU) ei = case A.index uNode.edges ei of
                                                Just e | e.star ->
                                                  let nextIdx =
                                                        if e.targetIdx >= 0 then Just e.targetIdx
                                                        else case e.target of
                                                          Just dk -> Names.lookup dk nodeIdxMap
                                                          Nothing -> Nothing
                                                  in case nextIdx of
                                                       Nothing -> Nothing
                                                       Just v ->
                                                         if Set.member v stU.vis then Just stU
                                                         else Just { q: Cons v stU.q, vis: Set.insert v stU.vis }
                                                _ -> Just stU
                                              addStar Nothing _ = Nothing
                                          in case foldl addStar (Just { q: rest, vis }) pu.forwardEdgeIndices of
                                               Nothing -> pure Nothing
                                               Just stU -> go stU.q stU.vis acc'
                     mbSet <- go (Cons di Nil) (Set.singleton di) Set.empty
                     let res = case mbSet of
                           Nothing -> Nothing
                           Just exps ->
                             let nonDef = Set.delete "default" exps
                             in Just (Tuple nonDef (indexFromNames (Set.toUnfoldable nonDef :: Array String)))
                     _ <- STA.poke di (Just res) starExpCacheArr
                     pure res

  filterStarTargetFast targetIdx target starMap0 =
    let lookupDi =
          if targetIdx >= 0 then Just targetIdx
          else case target of
            Just dk -> Names.lookup dk nodeIdxMap
            Nothing -> Nothing
    in case lookupDi of
      Just di | not (Set.member di unsafeExportSet) -> case A.index nodeArr di of
        Just targetNode -> case targetNode.pre of
          Precomputed { prune: { knownExportsIdx: Just expsIdx } } ->
            foldlWithIndex (\k m md -> if Names.member k expsIdx then Map.insert k md m else m) Map.empty starMap0
          _ -> starMap0
        Nothing -> starMap0
      _ -> starMap0

  filterStarTargetST
    :: forall h
     . STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> Int
    -> Maybe String
    -> Map.Map String MemberDemand
    -> ST h (Map.Map String MemberDemand)
  filterStarTargetST starExpCacheArr targetIdx target starMap0 =
    let lookupDi =
          if targetIdx >= 0 then Just targetIdx
          else case target of
            Just dk -> Names.lookup dk nodeIdxMap
            Nothing -> Nothing
    in case lookupDi of
      Nothing -> pure starMap0
      Just di -> do
        resolved <- resolveStarExportsST starExpCacheArr di
        pure case resolved of
          Just (Tuple _ expsIdx) ->
            foldlWithIndex (\k m md -> if Names.member k expsIdx then Map.insert k md m else m) Map.empty starMap0
          Nothing -> starMap0

  buildStarBarrelIndexST
    :: forall h
     . STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> NodeInfo r
    -> PrePrune
    -> ST h StarBarrelIndex
  buildStarBarrelIndexST starExpCacheArr node idx = do
    let nFwd = A.length idx.forwardEdgeIndices
        go i acc
          | i >= nFwd = pure acc
          | otherwise = case A.index idx.forwardEdgeIndices i of
              Nothing -> go (i + 1) acc
              Just ei -> case A.index node.edges ei of
                Nothing -> go (i + 1) acc
                Just e
                  | not e.star -> go (i + 1) (acc { nonStar = Cons ei acc.nonStar })
                  | otherwise -> do
                      let lookupDi =
                            if e.targetIdx >= 0 then Just e.targetIdx
                            else case e.target of
                              Just dk -> Names.lookup dk nodeIdxMap
                              Nothing -> Nothing
                      known <- case lookupDi of
                        Just di -> resolveStarExportsST starExpCacheArr di
                        Nothing -> pure Nothing
                      case known of
                        Nothing -> go (i + 1) (acc { unknown = Cons ei acc.unknown })
                        Just (Tuple exps _) ->
                          let m' = foldl (\m nm -> Map.insertWith (\_ b -> Cons ei b) nm (Cons ei Nil) m) acc.byExp exps
                          in go (i + 1) (acc { byExp = m' })
    res <- go 0 { byExp: Map.empty, unknown: Nil, nonStar: Nil }
    let pairs = A.fromFoldable (foldlWithIndex (\nm acc eis -> Cons (Tuple nm (A.fromFoldable (List.reverse eis))) acc) Nil res.byExp)
    pure { byExport: Names.fromPairs pairs
         , unknownStars: A.fromFoldable (List.reverse res.unknown)
         , nonStarFwd: A.fromFoldable (List.reverse res.nonStar)
         }

  propagateRawEdge :: forall h. DemandST h -> EdgeInfo -> ST h Unit
  propagateRawEdge = propagateRawEdgeTop nodeIdxMap nodeArr

  propagateMixedNode :: forall h. DemandST h -> AmbientFileInfo -> ST h Unit
  propagateMixedNode st info = do
    propagateRawEdgesTop nodeIdxMap nodeArr st info.outerEdges
    stForArray (Map.toUnfoldable info.blocks :: Array (Tuple Int AmbientBlockInfo)) \(Tuple _ blk) ->
      stForArray blk.keptEdges \e ->
        if e.bare then pure unit
        else if e.target == Nothing && e.spec == blk.spec then pure unit
        else case e.names of
          [sp] | not e.star && not e.forward && (sp.source == "*" || sp.source == "=") && not (Set.member sp.local blk.baseRefs.bare) ->
            case Map.lookup sp.local blk.baseRefs.qualified of
              Just (SubMembers m) | not (Map.isEmpty m) -> enqueueEdgeTop nodeIdxMap st e.target e.spec (NeedMap m) false
              Just AllMembers -> enqueueEdgeTop nodeIdxMap st e.target e.spec NeedAll false
              _ -> propagateRawEdgeTop nodeIdxMap nodeArr st e
          _ -> propagateRawEdgeTop nodeIdxMap nodeArr st e

  isUmdSatisfied :: forall h. DemandST h -> AuxWorkState -> String -> String -> ST h Boolean
  isUmdSatisfied st aux nm k
    | Set.member k aux.triggeredUmd = pure true
    | Set.member k ambientInfo.globalPruneKeys || Set.member k ambientInfo.ambGlobalPruneKeys || Set.member k ambientInfo.lazyPendingKeys = case Names.lookup k nodeIdxMap of
        Just idx -> do
          dem <- peekSlot st.demandedArr idx
          pure (case dem of
            Just NeedAll -> true
            Just (NeedMap m) -> Map.member nm m
            Nothing -> false)
        Nothing -> pure false
    | otherwise = pure false

  preScanAt :: Int -> Maybe PreScanEntry
  preScanAt idx = case preScanArr of
    Just arr -> case A.index arr idx of
      Just m -> m
      Nothing -> Nothing
    Nothing -> Nothing

  preMentionOf :: Maybe Int -> String -> Maybe { idents :: Array String, guards :: Array String }
  preMentionOf mbIdx key = case preScanArr of
    Just arr ->
      let mEnt = case mbIdx of
            Just idx -> case A.index arr idx of
              Just e -> e
              Nothing -> Nothing
            Nothing -> case Names.lookup key nodeIdxMap >>= A.index arr of
              Just e -> e
              Nothing -> Nothing
      in case mEnt of
           Just (PreScanEntry { mentions: m }) -> m
           Nothing -> Nothing
    Nothing -> Nothing

  triggerUmdAndGuards :: forall h. DemandST h -> Maybe Int -> String -> ST h Unit
  triggerUmdAndGuards st mbIdx key = do
    needUmd <- if A.null ambientInfo.umdEntries then pure false
               else case mbIdx of
                 Just idx -> map not (peekBool st.scannedUmdArr idx)
                 Nothing -> pure true
    needGuard <- if A.null ambientInfo.guardEntries then pure false
                 else case mbIdx of
                   Just idx -> map not (peekBool st.scannedGuardsArr idx)
                   Nothing -> pure true
    if not needUmd && not needGuard then pure unit
    else case preMentionOf mbIdx key of
      Just found -> do
        let idxOpt = case mbIdx of
              Just i -> Just i
              Nothing -> Names.lookup key nodeIdxMap
        when needUmd do
          case idxOpt of
            Just idx -> void (STA.poke idx true st.scannedUmdArr)
            Nothing -> pure unit
          stForArray found.idents \nm -> case Names.lookup nm ambientInfo.umdIdx of
            Just ks -> enqueueUmdTriggersArr nodeIdxMap nodeArr ambientInfo key nm st ks
            Nothing -> pure unit
        when needGuard do
          case idxOpt of
            Just idx -> void (STA.poke idx true st.scannedGuardsArr)
            Nothing -> pure unit
          applyGuardMentionsTop nodeIdxMap nodeArr ambientFiles ambientInfo st key found.guards
      Nothing -> do
        aux <- STRef.read st.auxRef
        let allNonPruneDone = Set.isEmpty ambientInfo.globalPruneKeys && Set.isEmpty ambientInfo.ambGlobalPruneKeys && Set.isEmpty ambientInfo.lazyPendingKeys && Set.size aux.triggeredUmd >= A.length ambientInfo.allUmdKeys
        umdNames <-
          if not needUmd || allNonPruneDone then pure []
          else do
            out <- STA.new
            stForArray ambientInfo.umdEntries \(Tuple nm ks) -> do
              unsat <- stAnyArray (\k -> if k == key then pure false else map not (isUmdSatisfied st aux nm k)) ks
              when unsat (void (STA.push nm out))
            STA.unsafeFreeze out
        let guardNames =
              if not needGuard || Set.size aux.triggeredGuardedBlocks >= ambientInfo.totalGuardedBlocks then []
              else A.mapMaybe (\(Tuple nm hits) ->
                if A.any (\h ->
                  let bk = blockKeyTop h.key h.blockAt
                  in h.key /= key && not (Set.member bk aux.triggeredGuardedBlocks) && not (isBlockFullAuxTop aux bk)) hits
                then Just nm else Nothing) ambientInfo.guardEntries
        if A.null umdNames && A.null guardNames then pure unit
        else do
          let found = findMentions umdNames guardNames key
              idxOpt = case mbIdx of
                Just i -> Just i
                Nothing -> Names.lookup key nodeIdxMap
          when (not (A.null umdNames)) do
            case idxOpt of
              Just idx -> void (STA.poke idx true st.scannedUmdArr)
              Nothing -> pure unit
            stForArray found.idents \nm -> case Names.lookup nm ambientInfo.umdIdx of
              Just ks -> enqueueUmdTriggersArr nodeIdxMap nodeArr ambientInfo key nm st ks
              Nothing -> pure unit
          when (not (A.null guardNames)) do
            case idxOpt of
              Just idx -> void (STA.poke idx true st.scannedGuardsArr)
              Nothing -> pure unit
            applyGuardMentionsTop nodeIdxMap nodeArr ambientFiles ambientInfo st key found.guards

  triggerUmdForPruned :: forall h. DemandST h -> String -> RefAcc -> ST h Unit
  triggerUmdForPruned = triggerUmdForPrunedTop nodeIdxMap nodeArr ambientFiles ambientInfo

  narrowRefMap node
    | not node.external && node.cleanSyntax =
        case narrowSource node.key node.edges of
          Just nr -> Just { refs: emptyRefs { bare = nr.bare, qualified = nr.qualified }, exported: Set.empty }
          Nothing -> Nothing
    | otherwise = case node.pre of
        Precomputed { narrow: PreNarrowDone res } -> res
        Precomputed { narrow: PreNarrowPending } ->
          let { statements, history } = parsedOf node.key
          in computeNarrow node.declaration node.external node.cleanSyntax node.edges statements history

  triggerGuardsOnly :: forall h. DemandST h -> Maybe Int -> String -> ST h Unit
  triggerGuardsOnly st mbIdx key = do
    aux <- STRef.read st.auxRef
    if A.null ambientInfo.guardEntries || Set.size aux.triggeredGuardedBlocks >= ambientInfo.totalGuardedBlocks then pure unit
    else do
      already <- case mbIdx of
        Just idx -> peekBool st.scannedGuardsArr idx
        Nothing -> pure false
      if already then pure unit
      else case preMentionOf mbIdx key of
        Just found -> do
          let idxOpt = case mbIdx of
                Just i -> Just i
                Nothing -> Names.lookup key nodeIdxMap
          case idxOpt of
            Just idx -> void (STA.poke idx true st.scannedGuardsArr)
            Nothing -> pure unit
          applyGuardMentionsTop nodeIdxMap nodeArr ambientFiles ambientInfo st key found.guards
        Nothing -> do
          let guardNames = A.mapMaybe (\(Tuple nm hits) ->
                if A.any (\h ->
                  let bk = blockKeyTop h.key h.blockAt
                  in h.key /= key && not (Set.member bk aux.triggeredGuardedBlocks) && not (isBlockFullAuxTop aux bk)) hits
                then Just nm else Nothing) ambientInfo.guardEntries
          if A.null guardNames then pure unit
          else do
            let found = findMentions [] guardNames key
                idxOpt = case mbIdx of
                  Just i -> Just i
                  Nothing -> Names.lookup key nodeIdxMap
            case idxOpt of
              Just idx -> void (STA.poke idx true st.scannedGuardsArr)
              Nothing -> pure unit
            applyGuardMentionsTop nodeIdxMap nodeArr ambientFiles ambientInfo st key found.guards

  propagateNeedAll :: forall h. Maybe AmbientFileInfo -> DemandST h -> Int -> NodeInfo r -> ST h Unit
  propagateNeedAll mbAmbInfo st nodeIdx node = do
    _ <- STA.poke nodeIdx (Just NeedAll) st.demandedArr
    _ <- STA.poke nodeIdx true st.activeArr
    case mbAmbInfo of
      Just mInfo -> do
        when mInfo.canPruneGlobals do
          aux <- STRef.read st.auxRef
          void (STRef.write (aux { ambGlobalFull = Set.insert node.key aux.ambGlobalFull }) st.auxRef)
        if mInfo.allManaged && mInfo.cleanOuter then do
          triggerGuardsOnly st (Just nodeIdx) node.key
          stForArray (Map.toUnfoldable mInfo.blocks :: Array (Tuple Int AmbientBlockInfo)) \(Tuple _ blk) ->
            when blk.hasGlobal (triggerUmdForPrunedTop nodeIdxMap nodeArr ambientFiles ambientInfo st node.key blk.baseRefs)
        else
          triggerUmdAndGuards st (Just nodeIdx) node.key
        propagateMixedNode st mInfo
      Nothing -> do
        triggerUmdAndGuards st (Just nodeIdx) node.key
        let mbNarrow = narrowRefMap node
        propagateAllEdgesTop nodeIdxMap nodeArr node.external mbNarrow st node.edges

  initBlockState fInfo blk =
    if fInfo.canPruneGlobals then
      { wanted: Map.empty
      , locals: Set.empty
      , namespaces: Set.empty
      , nsMembers: Map.empty
      , globals: Set.empty
      , globalFullNs: Set.empty
      , globalNsMembers: Map.empty
      , globalUnprunable: Set.empty
      , deps: Set.empty
      , specAts: Map.empty
      , trackIdx: Nothing
      , globalTrackIdx: Nothing
      , cleanPre: Nothing
      , full: false
      }
    else
      { wanted: Map.empty
      , locals: blk.basePlan.neededLocals
      , namespaces: blk.basePlan.neededNamespaces
      , nsMembers: Map.empty
      , globals: Set.empty
      , globalFullNs: Set.empty
      , globalNsMembers: Map.empty
      , globalUnprunable: Set.empty
      , deps: blk.basePlan.neededDeps
      , specAts: Map.empty
      , trackIdx: Nothing
      , globalTrackIdx: Nothing
      , cleanPre: Nothing
      , full: false
      }

  applyBlockDemand :: forall h. DemandST h -> Demand -> Boolean -> { key :: String, blockAt :: Int, isPure :: Boolean } -> ST h Unit
  applyBlockDemand st incomingDelta fromStar hit =
    case Map.lookup hit.key ambientFiles of
      Nothing -> pure unit
      Just fInfo -> applyBlockDemandIn fInfo st incomingDelta fromStar hit

  applyBlockDemandIn :: forall h. AmbientFileInfo -> DemandST h -> Demand -> Boolean -> { key :: String, blockAt :: Int, isPure :: Boolean } -> ST h Unit
  applyBlockDemandIn fInfo st incomingDelta fromStar hit =
    case Map.lookup hit.blockAt fInfo.blocks of
        Nothing -> pure unit
        Just blk -> do
          let bk = blockKey hit.key hit.blockAt
              markActive = case Names.lookup hit.key nodeIdxMap of
                Just ki -> void (STA.poke ki true st.activeArr)
                Nothing -> pure unit
          aux0 <- STRef.read st.auxRef
          if Set.member hit.key aux0.triggeredAmbient then pure unit
          else if hit.isPure then do
              _ <- STRef.write (aux0 { triggeredAmbient = Set.insert hit.key aux0.triggeredAmbient }) st.auxRef
              markActive
              stForArray fInfo.outerEdges (propagateRawEdge st)
          else if fInfo.canPruneGlobals then do
              _ <- STRef.write (aux0 { triggeredAmbient = Set.insert hit.key aux0.triggeredAmbient }) st.auxRef
              markActive
          else if Set.member hit.key ambientInfo.lazyGlobalKeys then do
              _ <- STRef.write (aux0 { triggeredAmbient = Set.insert hit.key aux0.triggeredAmbient }) st.auxRef
              markActive
              stForArray fInfo.outerEdges (propagateRawEdge st)
              when blk.hasGlobal do
                stForArray blk.keptEdges (propagateRawEdge st)
                triggerUmdAndGuards st Nothing hit.key
          else pure unit
          aux1 <- STRef.read st.auxRef
          let bsPop = case Map.pop bk aux1.blockStates of
                Just (Tuple p rest) -> { prev: p, hadPrev: true, restBs: rest }
                Nothing -> { prev: initBlockState fInfo blk, hadPrev: false, restBs: aux1.blockStates }
              prev = bsPop.prev
              hadPrev = bsPop.hadPrev
          when hadPrev (void (STRef.write (aux1 { blockStates = bsPop.restBs }) st.auxRef))
          let keepPrev =
                when hadPrev do
                  a <- STRef.read st.auxRef
                  void (STRef.write (a { blockStates = Map.insert bk prev a.blockStates }) st.auxRef)
              escalate = do
                a <- STRef.read st.auxRef
                let fullState = prev { full = true }
                    needOuter = fInfo.canPruneGlobals && not (Map.isEmpty fInfo.outerDecls) && not (Set.member hit.key a.ambGlobalFull)
                _ <- STRef.write (a
                  { blockStates = Map.insert bk fullState a.blockStates
                  , ambGlobalFull = if needOuter then Set.insert hit.key a.ambGlobalFull else a.ambGlobalFull
                  }) st.auxRef
                when needOuter (stForArray fInfo.outerEdges (propagateRawEdge st))
                stForArray blk.allEdges (propagateRawEdge st)
                triggerUmdAndGuards st Nothing hit.key
          if prev.full then keepPrev
          else
            case incomingDelta of
              NeedAll -> escalate
              NeedMap freshMap
                | Just fa <- blk.forwardAssign ->
                    let freshDelta = diffDemandMap prev.wanted freshMap
                    in if Map.isEmpty freshDelta then keepPrev
                       else case A.find (\e -> e.depAt == fa.depAt) blk.allEdges of
                         Nothing -> escalate
                         Just e -> do
                           let nextBlk = prev { wanted = mergeDemandMap prev.wanted freshDelta, deps = Set.insert fa.depAt prev.deps, full = false }
                           a <- STRef.read st.auxRef
                           _ <- STRef.write (a { blockStates = Map.insert bk nextBlk a.blockStates }) st.auxRef
                           enqueueEdge st e.target e.spec (NeedMap freshDelta) fromStar
                | Just ea <- blk.exportAssign ->
                    let freshDelta0 = diffDemandMap prev.wanted freshMap
                    in if Map.isEmpty freshDelta0 then keepPrev
                       else
                         let hasEq = Map.member "=" freshDelta0
                             defDem = Map.lookup "default" freshDelta0
                             bareDef = case defDem of
                               Just AllMembers -> true
                               Just (SubMembers s) -> Map.isEmpty s
                               Nothing -> false
                             bareSelf = Map.member ea.target ea.nsReexports && case Map.lookup ea.target freshDelta0 of
                               Just AllMembers -> true
                               Just (SubMembers s) -> Map.isEmpty s
                               Nothing -> false
                         in if hasEq || bareDef || bareSelf then escalate
                            else
                              let unwrapSelf m = case Map.lookup ea.target m of
                                    Just (SubMembers sub) | not (Map.isEmpty sub) -> mergeDemandMap m sub
                                    _ -> m
                                  freshDelta1 = case defDem of
                                    Just (SubMembers sub) -> mergeDemandMap (Map.delete "default" freshDelta0) sub
                                    _ -> freshDelta0
                                  freshDelta = diffDemandMap prev.wanted (unwrapSelf freshDelta1)
                              in if Map.isEmpty freshDelta then keepPrev
                                 else do
                                   aCur <- STRef.read st.auxRef
                                   let activeGuards = ambientInfo.hasGuards && Set.size aCur.triggeredGuardedBlocks < ambientInfo.totalGuardedBlocks
                                       trackIdx = case prev.trackIdx of
                                         Just ti -> ti
                                         Nothing ->
                                           let ks0 = mapKeysList (mapKeysList (mapKeysList (mapKeysList Nil blk.localDecls) blk.localNs) blk.selfImports) blk.importByLocal
                                               ks1 = mapKeysList (mapKeysList (mapKeysList ks0 ea.nsBodyDecls) ea.nsChildDecls) ea.nsReexports
                                               ks2 = foldl (\a e -> foldl (\a2 s -> Cons s.local a2) a e.names) ks1 blk.inlineEdges
                                           in indexFromNames (A.fromFoldable ks2)
                                       eaCfg =
                                         { track: TrackIndex trackIdx
                                         , collectFree: true
                                         , hasGuards: activeGuards
                                         , minGuardLen: ambientInfo.minGuardLen
                                         , maxGuardLen: ambientInfo.maxGuardLen
                                         , guardIdx: ambientInfo.guardIdx
                                         , guardArr: ambientInfo.guardKeyArr
                                         }
                                       initQueue0 = if Set.member ea.target prev.locals then Nil else Cons ("B:" <> ea.target) Nil
                                       seedMember w acc md =
                                         let q1 = Cons ("M:" <> w) acc.q
                                             q2 = if not (Map.member w ea.nsBodyDecls) && not (Map.member w ea.nsChildDecls)
                                                    && not (Map.member w ea.nsReexports) && Map.member w blk.localDecls
                                                  then Cons ("B:" <> w) q1 else q1
                                             imp1 = case Map.lookup w ea.nsReexports of
                                               Nothing -> acc.impMap
                                               Just srcs -> foldl (\m s -> if Map.member s blk.importByLocal then Map.insertWith mergeMember s md m else m) acc.impMap srcs
                                         in { q: q2, impMap: imp1 }
                                       seeded = foldlWithIndex seedMember { q: initQueue0, impMap: Map.empty } freshDelta
                                       prevTargetMems = fromMaybe Set.empty (Map.lookup ea.target prev.nsMembers)
                                       expandEA inTargetNs sr q0 =
                                         let q1 = case Map.lookup ea.target sr.qualified of
                                               Just (SubMembers sub) -> foldlWithIndex (\k q _ -> Cons ("M:" <> k) q) q0 sub
                                               _ -> q0
                                             stepR q r =
                                               let qa = if inTargetNs && (Map.member r ea.nsBodyDecls || Map.member r ea.nsChildDecls || Map.member r ea.nsReexports)
                                                        then Cons ("M:" <> r) q else q
                                               in if Map.member r blk.localDecls || (r /= ea.target && Map.member r blk.localNs) || Map.member r blk.selfImports
                                                  then Cons ("B:" <> r) qa else qa
                                         in foldl stepR q1 sr.roots
                                       closeEA Nil acc = acc
                                       closeEA (Cons item rest) acc =
                                         let tag = CU.take 2 item
                                             nm = CU.drop 2 item
                                         in if tag == "B:" then
                                              let a1 =
                                                    if Set.member nm acc.locals then { q: rest, acc }
                                                    else case Map.lookup nm blk.localDecls of
                                                      Nothing -> { q: rest, acc }
                                                      Just stmts ->
                                                        let sr = refsInStmtListWith eaCfg stmts emptyRefs
                                                            q' = expandEA false sr rest
                                                        in { q: q', acc: acc { locals = Set.insert nm acc.locals, refs = unionRefs acc.refs sr } }
                                                  a2 =
                                                    if nm == ea.target || Set.member nm a1.acc.namespaces then a1
                                                    else case Map.lookup nm blk.localNs of
                                                      Nothing -> a1
                                                      Just nsList ->
                                                        let sr = refsInNamespacesWith eaCfg nsList emptyRefs
                                                            q' = expandEA false sr a1.q
                                                        in { q: q', acc: a1.acc { namespaces = Set.insert nm a1.acc.namespaces, refs = unionRefs a1.acc.refs sr } }
                                                  a3 =
                                                    if Set.member nm a2.acc.visSelf then a2
                                                    else case Map.lookup nm blk.selfImports of
                                                      Nothing -> a2
                                                      Just srcs ->
                                                        let q' = foldl (\q s -> Cons ("B:" <> s) q) a2.q srcs
                                                        in { q: q', acc: a2.acc { visSelf = Set.insert nm a2.acc.visSelf } }
                                              in closeEA a3.q a3.acc
                                            else if tag == "M:" then
                                              if Set.member nm acc.targetMems then closeEA rest acc
                                              else
                                                let mems1 = Set.insert nm acc.targetMems
                                                    a1 = case Map.lookup nm ea.nsBodyDecls of
                                                      Nothing -> { q: rest, refs: acc.refs, impMap: acc.impMap }
                                                      Just stmts ->
                                                        let sr = refsInStmtListWith eaCfg stmts emptyRefs
                                                        in { q: expandEA true sr rest, refs: unionRefs acc.refs sr, impMap: acc.impMap }
                                                    a2 = case Map.lookup nm ea.nsChildDecls of
                                                      Nothing -> a1
                                                      Just nsList ->
                                                        let sr = refsInNamespacesWith eaCfg nsList emptyRefs
                                                        in { q: expandEA true sr a1.q, refs: unionRefs a1.refs sr, impMap: a1.impMap }
                                                    a3 = case Map.lookup nm ea.nsReexports of
                                                      Nothing -> a2
                                                      Just srcs -> foldl (\stR s ->
                                                        let q' =
                                                              let qA = if Map.member s blk.localDecls || (s /= ea.target && Map.member s blk.localNs) then Cons ("B:" <> s) stR.q else stR.q
                                                              in if s /= nm && (Map.member s ea.nsBodyDecls || Map.member s ea.nsChildDecls) then Cons ("M:" <> s) qA else qA
                                                            imp' = if Map.member s blk.importByLocal && not (Map.member s stR.impMap)
                                                                   then Map.insert s AllMembers stR.impMap else stR.impMap
                                                        in { q: q', refs: stR.refs, impMap: imp' }) a2 srcs
                                                in closeEA a3.q (acc { targetMems = mems1, refs = a3.refs, impMap = a3.impMap })
                                            else closeEA rest acc
                                       closedEA = closeEA seeded.q
                                         { locals: prev.locals, namespaces: prev.namespaces, targetMems: prevTargetMems
                                         , visSelf: Set.empty, refs: emptyRefs, impMap: seeded.impMap }
                                       neededImportLocals =
                                         if Map.isEmpty closedEA.impMap then closedEA.refs.roots
                                         else foldlWithIndex (\k s _ -> Set.insert k s) closedEA.refs.roots closedEA.impMap
                                       stepEABinding stateAcc b =
                                         let deps' = Set.insert b.depAt stateAcc.deps
                                             specAts' =
                                               if Set.member b.depAt blk.basePlan.neededDeps then stateAcc.specAts
                                               else Map.insertWith Set.union b.depAt (Set.singleton b.specAt) stateAcc.specAts
                                             isSelf = b.target == Nothing && b.spec == blk.spec
                                         in if isSelf then stateAcc { deps = deps', specAts = specAts' }
                                            else
                                              let reexpDem = Map.lookup b.local closedEA.impMap
                                                  localBare = Set.member b.local closedEA.refs.bare
                                                  localQual = Map.lookup b.local closedEA.refs.qualified
                                                  combinedMd = case reexpDem, localBare, localQual of
                                                    Just AllMembers, _, _ -> AllMembers
                                                    _, true, _ -> AllMembers
                                                    Just r, false, Just q -> mergeMember r q
                                                    Just r, false, Nothing -> r
                                                    Nothing, false, Just q -> q
                                                    _, _, _ -> AllMembers
                                                  dem = if b.source == "=" || b.source == "*" then
                                                          case combinedMd of
                                                            AllMembers -> NeedAll
                                                            SubMembers m -> NeedMap m
                                                        else NeedMap (Map.singleton b.source combinedMd)
                                              in { deps: deps', specAts: specAts', ops: Cons { target: b.target, spec: b.spec, demand: dem, fromStar: false } stateAcc.ops }
                                       afterEABindings =
                                         if Set.isEmpty neededImportLocals || Map.isEmpty blk.importByLocal then { deps: prev.deps, specAts: prev.specAts, ops: Nil }
                                         else if Map.size blk.importByLocal < Set.size neededImportLocals then
                                           foldlWithIndex (\nm stB bs -> if Set.member nm neededImportLocals then foldl stepEABinding stB bs else stB)
                                             { deps: prev.deps, specAts: prev.specAts, ops: Nil } blk.importByLocal
                                         else
                                           foldl (\stB nm -> case Map.lookup nm blk.importByLocal of
                                             Just bs -> foldl stepEABinding stB bs
                                             Nothing -> stB) { deps: prev.deps, specAts: prev.specAts, ops: Nil } neededImportLocals
                                       stepEAInline stateAcc e =
                                         if edgeNeededBy closedEA.refs e then
                                           { deps: Set.insert e.depAt stateAcc.deps
                                           , specAts: stateAcc.specAts
                                           , ops: Cons { target: e.target, spec: e.spec, demand: inlineEdgeDemand closedEA.refs e, fromStar: false } stateAcc.ops }
                                         else stateAcc
                                       afterEAInline = foldl stepEAInline afterEABindings blk.inlineEdges
                                       nextNsMems = if Set.isEmpty closedEA.targetMems then prev.nsMembers
                                                    else Map.insert ea.target closedEA.targetMems prev.nsMembers
                                       nextBlk =
                                         prev
                                           { wanted = mergeDemandMap prev.wanted freshDelta
                                           , locals = closedEA.locals
                                           , namespaces = closedEA.namespaces
                                           , nsMembers = nextNsMems
                                           , deps = afterEAInline.deps
                                           , specAts = afterEAInline.specAts
                                           , trackIdx = Just trackIdx
                                           , full = false
                                           }
                                   flushEnqueues st afterEAInline.ops
                                   aFin <- STRef.read st.auxRef
                                   _ <- STRef.write (aFin { blockStates = Map.insert bk nextBlk aFin.blockStates }) st.auxRef
                                   triggerUmdForPruned st hit.key closedEA.refs
                | not blk.symbolPrunable -> escalate
                | otherwise ->
                    let freshDelta0 = diffDemandMap prev.wanted freshMap
                    in if Map.isEmpty freshDelta0 then keepPrev
                       else
                         let hasDefault0 = Map.member "default" freshDelta0
                             unwrappedBlk = case Map.lookup "default" freshDelta0 of
                               Just (SubMembers sub) | not fromStar && not blk.hasExplicitDefault && not blk.hasOpaqueDefault && not (Map.isEmpty sub) ->
                                 Just (diffDemandMap prev.wanted (mergeDemandMap (Map.delete "default" freshDelta0) sub))
                               _ -> Nothing
                             freshDelta = fromMaybe freshDelta0 unwrappedBlk
                             hasDefault = Map.member "default" freshDelta
                             wasUnwrapped = case unwrappedBlk of
                               Just _ -> true
                               Nothing -> false
                             syntheticDefault = not wasUnwrapped && not fromStar && hasDefault0 && not blk.hasExplicitDefault
                             opaqueDefault = blk.hasOpaqueDefault && hasDefault0
                         in if syntheticDefault || opaqueDefault then escalate
                            else if Map.isEmpty freshDelta then keepPrev
                            else do
                              aCur <- STRef.read st.auxRef
                              let tgCount = Set.size aCur.triggeredGuardedBlocks
                                  collectFresh w stM md =
                                    let seeds1 =
                                          if Set.member w blk.directExports || Map.member w blk.localDecls || Map.member w blk.localNs
                                          then Cons w stM.seeds else stM.seeds
                                        addTarget cur r =
                                          let s2 = if Map.member r blk.localDecls || Map.member r blk.localNs then Cons r cur.seeds else cur.seeds
                                              m2 = if Map.member r blk.importByLocal then Map.insertWith mergeMember r md cur.impMap else cur.impMap
                                          in { seeds: s2, impMap: m2 }
                                    in case Map.lookup w blk.localReexports of
                                         Nothing -> { seeds: seeds1, impMap: stM.impMap }
                                         Just targets -> foldl addTarget { seeds: seeds1, impMap: stM.impMap } targets
                                  freshCollected = foldlWithIndex collectFresh { seeds: Nil, impMap: Map.empty } freshDelta
                                  localSeedList = List.reverse freshCollected.seeds
                                  importReexportMap = freshCollected.impMap
                                  closedWithIdx =
                                    if List.null localSeedList then
                                      { decls: prev.locals, nss: prev.namespaces, refs: emptyRefs, trackIdx: prev.trackIdx, cleanPre: prev.cleanPre }
                                    else
                                      let activeGuards = ambientInfo.hasGuards && tgCount < ambientInfo.totalGuardedBlocks
                                          hasPre = blk.hasPreRefs
                                          cleanFlag = case prev.cleanPre of
                                            Just b -> b
                                            Nothing ->
                                              if not hasPre then false
                                              else if not activeGuards then true
                                              else case preScans of
                                                Just sparse -> case Map.lookup hit.key sparse of
                                                  Just (PreScanEntry ps) -> not ps.hasGuard
                                                  Nothing -> true
                                                Nothing -> not (mayContainAny ambientInfo.guardKeyArr hit.key)
                                      in if hasPre && cleanFlag then
                                           let hasUmd = not (A.null ambientInfo.umdEntries)
                                               res = closeBlockFromPre hasUmd ambientInfo.umdCombinedIdx blk.declRefs blk.nsRefs blk.localDeclsIdx blk.localNsIdx blk.selfImports prev.locals prev.namespaces localSeedList emptyRefs
                                           in { decls: res.decls, nss: res.nss, refs: res.refs, trackIdx: prev.trackIdx, cleanPre: Just true }
                                         else
                                           let trackIdx = case prev.trackIdx of
                                                 Just idx -> idx
                                                 Nothing ->
                                                   let ks0 = mapKeysList (mapKeysList (mapKeysList (mapKeysList Nil blk.localDecls) blk.localNs) blk.selfImports) blk.importByLocal
                                                       ks1 = foldl (\a e -> foldl (\a2 s -> Cons s.local a2) a e.names) ks0 blk.inlineEdges
                                                   in indexFromNames (A.fromFoldable ks1)
                                               blkCfg =
                                                 { track: TrackIndex trackIdx
                                                 , collectFree: true
                                                 , hasGuards: activeGuards
                                                 , minGuardLen: ambientInfo.minGuardLen
                                                 , maxGuardLen: ambientInfo.maxGuardLen
                                                 , guardIdx: ambientInfo.guardIdx
                                                 , guardArr: ambientInfo.guardKeyArr
                                                 }
                                               res = closeBlockFrom blkCfg blk.localDecls blk.localNs blk.selfImports prev.locals prev.namespaces localSeedList emptyRefs
                                           in { decls: res.decls, nss: res.nss, refs: res.refs, trackIdx: Just trackIdx, cleanPre: Just false }
                                  closed = { decls: closedWithIdx.decls, nss: closedWithIdx.nss, refs: closedWithIdx.refs }
                                  neededImportLocals =
                                    if Map.isEmpty importReexportMap then closed.refs.roots
                                    else foldlWithIndex (\k s _ -> Set.insert k s) closed.refs.roots importReexportMap
                                  stepBinding stateAcc b =
                                    let deps' = Set.insert b.depAt stateAcc.deps
                                        specAts' =
                                          if Set.member b.depAt blk.basePlan.neededDeps then stateAcc.specAts
                                          else Map.insertWith Set.union b.depAt (Set.singleton b.specAt) stateAcc.specAts
                                        isSelf = b.target == Nothing && b.spec == blk.spec
                                    in if isSelf then stateAcc { deps = deps', specAts = specAts' }
                                       else
                                         let reexpDem = Map.lookup b.local importReexportMap
                                             localBare = Set.member b.local closed.refs.bare
                                             localQual = Map.lookup b.local closed.refs.qualified
                                             combinedMd = case reexpDem, localBare, localQual of
                                               Just AllMembers, _, _ -> AllMembers
                                               _, true, _ -> AllMembers
                                               Just r, false, Just q -> mergeMember r q
                                               Just r, false, Nothing -> r
                                               Nothing, false, Just q -> q
                                               _, _, _ -> AllMembers
                                             dem = if b.source == "=" || b.source == "*" then
                                                     case combinedMd of
                                                       AllMembers -> NeedAll
                                                       SubMembers m -> NeedMap m
                                                   else NeedMap (Map.singleton b.source combinedMd)
                                         in { deps: deps', specAts: specAts', ops: Cons { target: b.target, spec: b.spec, demand: dem, fromStar: false } stateAcc.ops }
                                  afterBindings =
                                    if Set.isEmpty neededImportLocals || Map.isEmpty blk.importByLocal then { deps: prev.deps, specAts: prev.specAts, ops: Nil }
                                    else if Map.size blk.importByLocal < Set.size neededImportLocals then
                                      foldlWithIndex (\nm stB bs -> if Set.member nm neededImportLocals then foldl stepBinding stB bs else stB)
                                        { deps: prev.deps, specAts: prev.specAts, ops: Nil } blk.importByLocal
                                    else
                                      foldl (\stB nm -> case Map.lookup nm blk.importByLocal of
                                        Nothing -> stB
                                        Just bs -> foldl stepBinding stB bs) { deps: prev.deps, specAts: prev.specAts, ops: Nil } neededImportLocals
                                  stepInline stateAcc e =
                                    if edgeNeededBy closed.refs e then
                                      { deps: Set.insert e.depAt stateAcc.deps
                                      , specAts: stateAcc.specAts
                                      , ops: Cons { target: e.target, spec: e.spec, demand: inlineEdgeDemand closed.refs e, fromStar: false } stateAcc.ops }
                                    else stateAcc
                                  afterInline = foldl stepInline afterBindings blk.inlineEdges
                                  freshDeltaNoDefault = if hasDefault then Map.delete "default" freshDelta else freshDelta
                                  stepForward stateAcc e
                                    | e.star =
                                        let starMap = filterStarTargetFast e.targetIdx e.target freshDeltaNoDefault
                                        in if Map.isEmpty starMap then stateAcc
                                           else
                                             { deps: Set.insert e.depAt stateAcc.deps
                                             , specAts: stateAcc.specAts
                                             , ops: Cons { target: e.target, spec: e.spec, demand: NeedMap starMap, fromStar: true } stateAcc.ops }
                                    | otherwise = case Map.lookup e.depAt blk.clauseByFrom of
                                        Nothing -> stateAcc
                                        Just specs ->
                                          let hits = A.mapMaybe (\s -> map (\md -> { s, md }) (Map.lookup s.local freshDelta)) specs
                                          in if A.null hits then stateAcc
                                             else
                                               let expandOne stM h
                                                     | h.s.source == "=" = Nothing
                                                     | h.s.source == "*" = case h.md of
                                                         AllMembers -> Nothing
                                                         SubMembers m -> Just (mergeDemandMap stM m)
                                                     | otherwise = Just (Map.insertWith mergeMember h.s.source h.md stM)
                                                   dem = case foldl (\mb h -> mb >>= (\m -> expandOne m h)) (Just Map.empty) hits of
                                                     Nothing -> NeedAll
                                                     Just dm -> NeedMap dm
                                                   specSet = Set.fromFoldable (map (_.at <<< _.s) hits)
                                                   specAts' =
                                                     if Set.member e.depAt blk.basePlan.neededDeps then stateAcc.specAts
                                                     else Map.insertWith Set.union e.depAt specSet stateAcc.specAts
                                               in { deps: Set.insert e.depAt stateAcc.deps
                                                  , specAts: specAts'
                                                  , ops: Cons { target: e.target, spec: e.spec, demand: dem, fromStar: false } stateAcc.ops }
                                  afterForward = foldl stepForward afterInline blk.forwardEdges
                                  nextBlk =
                                    prev
                                      { wanted = mergeDemandMap prev.wanted freshDelta
                                      , locals = closed.decls
                                      , namespaces = closed.nss
                                      , deps = afterForward.deps
                                      , specAts = afterForward.specAts
                                      , trackIdx = closedWithIdx.trackIdx
                                      , cleanPre = closedWithIdx.cleanPre
                                      , full = false
                                      }
                              flushEnqueues st afterForward.ops
                              aFin <- STRef.read st.auxRef
                              _ <- STRef.write (aFin { blockStates = Map.insert bk nextBlk aFin.blockStates }) st.auxRef
                              triggerUmdForPruned st hit.key closed.refs

  stepSpec
    :: forall h
     . (String -> Maybe (Tuple p (Tuple Precomputed (Array EdgeInfo))))
    -> STRef.STRef h (Map.Map String (Maybe AmbientFileInfo))
    -> STRef.STRef h (Map.Map String (Tuple Precomputed (Array EdgeInfo)))
    -> STRef.STRef h (Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
    -> STA.STArray h (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
    -> DemandST h
    -> String
    -> ST h Unit
  stepSpec materializeAmbient dynAmbRef dynPreRef dynGuardsRef dynMatArr st spec = do
    aux0 <- STRef.read st.auxRef
    case Map.pop spec aux0.pendingSpec of
      Nothing -> pure unit
      Just (Tuple { demand: incoming, fromStar } restPs) -> do
        _ <- STRef.write (aux0 { pendingSpec = restPs }) st.auxRef
        let prev = Map.lookup spec aux0.specDemanded
            delta = case prev, incoming of
              Just NeedAll, _ -> Nothing
              _, NeedAll -> Just NeedAll
              Nothing, NeedMap nm -> if Map.isEmpty nm then Nothing else Just (NeedMap nm)
              Just (NeedMap old), NeedMap nm ->
                let fresh = diffDemandMap old nm
                in if Map.isEmpty fresh then Nothing else Just (NeedMap fresh)
        case delta of
          Nothing -> pure unit
          Just d -> do
            aux1 <- STRef.read st.auxRef
            let specDem' = case d of
                  NeedAll -> Map.insert spec NeedAll aux1.specDemanded
                  NeedMap fresh -> case Map.pop spec aux1.specDemanded of
                    Just (Tuple (NeedMap oldOwned) restSd) ->
                      Map.insert spec (NeedMap (mergeDemandMap oldOwned fresh)) restSd
                    _ -> Map.insert spec (NeedMap fresh) aux1.specDemanded
            _ <- STRef.write (aux1 { specDemanded = specDem' }) st.auxRef
            let exactHits = fromMaybe [] (Map.lookup spec ambientInfo.exact)
                wildHits = A.mapMaybe (\w -> if matchesPattern w.pattern spec then Just w.key else Nothing) ambientInfo.wildcards
                unmanagedHits = exactHits <> wildHits
                fallbackHit k = do
                  a <- STRef.read st.auxRef
                  if Set.member k a.triggeredAmbient then pure unit
                  else do
                    _ <- STRef.write (a { triggeredAmbient = Set.insert k a.triggeredAmbient }) st.auxRef
                    pushFileKey st k NeedAll false
                applyDynBlocks k fInfo =
                  let isPure = fromMaybe true (map _.pureAmbient (Names.lookup k nodeIdxMap >>= A.index nodeArr))
                      blks = Map.toUnfoldable fInfo.blocks :: Array (Tuple Int AmbientBlockInfo)
                  in stForArray blks \(Tuple blockAt blk) ->
                       when (blk.spec == spec) (applyBlockDemandIn fInfo st d fromStar { key: k, blockAt, isPure })
            stForArray unmanagedHits \k -> do
              dynAmb <- STRef.read dynAmbRef
              case Map.lookup k dynAmb of
                Just (Just fInfo) | fInfo.allManaged -> applyDynBlocks k fInfo
                Just _ -> fallbackHit k
                Nothing -> case materializeAmbient k of
                  Nothing -> fallbackHit k
                  Just (Tuple parsedVal (Tuple pre realEdges)) -> do
                    _ <- STA.push (Tuple k (Tuple parsedVal (Tuple pre realEdges))) dynMatArr
                    dPre <- STRef.read dynPreRef
                    _ <- STRef.write (Map.insert k (Tuple pre realEdges) dPre) dynPreRef
                    let augT = case Names.lookup k nodeIdxMap >>= A.index nodeArr of
                          Just n -> n.augTargets
                          Nothing -> []
                        mbInfo = buildAmbientFileInfoFrom pre realEdges augT
                    dNow <- STRef.read dynAmbRef
                    _ <- STRef.write (Map.insert k mbInfo dNow) dynAmbRef
                    case mbInfo of
                      Just fInfo -> do
                        registerDynamicGuards dynGuardsRef st k fInfo
                        if fInfo.allManaged then applyDynBlocks k fInfo else fallbackHit k
                      Nothing -> fallbackHit k
            let managedHits = fromMaybe [] (Map.lookup spec ambientInfo.managedBlocks)
            stForArray managedHits (applyBlockDemand st d fromStar)

  registerDynamicGuards
    :: forall h
     . STRef.STRef h (Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
    -> DemandST h
    -> String
    -> AmbientFileInfo
    -> ST h Unit
  registerDynamicGuards dynGuardsRef st k fInfo =
    stForArray (Map.toUnfoldable fInfo.blocks :: Array (Tuple Int AmbientBlockInfo)) \(Tuple blockAt blk) ->
      when (not (A.null blk.guardedEdges)) do
        if A.null blk.guardNames then do
          aux <- STRef.read st.auxRef
          let bk = blockKey k blockAt
          when (not (Set.member bk aux.triggeredGuardedBlocks)) do
            _ <- STRef.write (aux { triggeredGuardedBlocks = Set.insert bk aux.triggeredGuardedBlocks }) st.auxRef
            propagateRawEdgesTop nodeIdxMap nodeArr st blk.guardedEdges
        else do
          cur <- STRef.read dynGuardsRef
          void (STRef.write (A.snoc cur { key: k, blockAt, blk }) dynGuardsRef)

  checkDynamicGuardsST
    :: forall h
     . STRef.STRef h (Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
    -> DemandST h
    -> ST h Boolean
  checkDynamicGuardsST dynGuardsRef st = do
    allDyn <- STRef.read dynGuardsRef
    if A.null allDyn then pure false
    else do
      aux0 <- STRef.read st.auxRef
      let pending = A.filter (\g ->
            let bk = blockKey g.key g.blockAt
            in not (Set.member bk aux0.triggeredGuardedBlocks || isBlockFullAuxTop aux0 bk)) allDyn
      if A.null pending then pure false
      else do
        let guardMap = foldl (\m g -> foldl (\m2 gn -> Map.insertWith (<>) gn [g] m2) m g.blk.guardNames) Map.empty pending
            guardNames = Set.toUnfoldable (Map.keys guardMap) :: Array String
        triggeredRef <- STRef.new false
        ST.for 0 nNodes \i -> do
          act <- peekBool st.activeArr i
          dem <- peekSlot st.demandedArr i
          when (act || isJust dem) do
            case A.index nodeArr i of
              Nothing -> pure unit
              Just node ->
                when (A.any (\g -> g.key /= node.key) pending && mayContainAny guardNames node.key) do
                  let found = findMentions [] guardNames node.key
                  stForArray found.guards \gn -> case Map.lookup gn guardMap of
                    Nothing -> pure unit
                    Just hits -> stForArray hits \hit -> when (hit.key /= node.key) do
                      aux <- STRef.read st.auxRef
                      let bk = blockKey hit.key hit.blockAt
                      when (not (Set.member bk aux.triggeredGuardedBlocks || isBlockFullAuxTop aux bk)) do
                        _ <- STRef.write (aux { triggeredGuardedBlocks = Set.insert bk aux.triggeredGuardedBlocks }) st.auxRef
                        propagateRawEdgesTop nodeIdxMap nodeArr st hit.blk.guardedEdges
                        void (STRef.write true triggeredRef)
        STRef.read triggeredRef

  stepSpecDeferred
    :: forall h
     . (String -> Boolean)
    -> STRef.STRef h (Map.Map String (Maybe AmbientFileInfo))
    -> STRef.STRef h (Set.Set String)
    -> STA.STArray h DeferredAmbItem
    -> STA.STArray h String
    -> DemandST h
    -> String
    -> ST h Unit
  stepSpecDeferred isLazyKey dynAmbRef submittedRef deferredArr toSubArr st spec = do
    aux0 <- STRef.read st.auxRef
    case Map.pop spec aux0.pendingSpec of
      Nothing -> pure unit
      Just (Tuple { demand: incoming, fromStar } restPs) -> do
        _ <- STRef.write (aux0 { pendingSpec = restPs }) st.auxRef
        let prev = Map.lookup spec aux0.specDemanded
            delta = case prev, incoming of
              Just NeedAll, _ -> Nothing
              _, NeedAll -> Just NeedAll
              Nothing, NeedMap nm -> if Map.isEmpty nm then Nothing else Just (NeedMap nm)
              Just (NeedMap old), NeedMap nm ->
                let fresh = diffDemandMap old nm
                in if Map.isEmpty fresh then Nothing else Just (NeedMap fresh)
        case delta of
          Nothing -> pure unit
          Just d -> do
            aux1 <- STRef.read st.auxRef
            let specDem' = case d of
                  NeedAll -> Map.insert spec NeedAll aux1.specDemanded
                  NeedMap fresh -> case Map.pop spec aux1.specDemanded of
                    Just (Tuple (NeedMap oldOwned) restSd) ->
                      Map.insert spec (NeedMap (mergeDemandMap oldOwned fresh)) restSd
                    _ -> Map.insert spec (NeedMap fresh) aux1.specDemanded
            _ <- STRef.write (aux1 { specDemanded = specDem' }) st.auxRef
            let exactHits = fromMaybe [] (Map.lookup spec ambientInfo.exact)
                wildHits = A.mapMaybe (\w -> if matchesPattern w.pattern spec then Just w.key else Nothing) ambientInfo.wildcards
                unmanagedHits = exactHits <> wildHits
                fallbackHit k = do
                  a <- STRef.read st.auxRef
                  if Set.member k a.triggeredAmbient then pure unit
                  else do
                    _ <- STRef.write (a { triggeredAmbient = Set.insert k a.triggeredAmbient }) st.auxRef
                    pushFileKey st k NeedAll false
                applyDynBlocks k fInfo =
                  let isPure = fromMaybe true (map _.pureAmbient (Names.lookup k nodeIdxMap >>= A.index nodeArr))
                      blks = Map.toUnfoldable fInfo.blocks :: Array (Tuple Int AmbientBlockInfo)
                  in stForArray blks \(Tuple blockAt blk) ->
                       when (blk.spec == spec) (applyBlockDemandIn fInfo st d fromStar { key: k, blockAt, isPure })
            stForArray unmanagedHits \k -> do
              dynAmb <- STRef.read dynAmbRef
              case Map.lookup k dynAmb of
                Just (Just fInfo) | fInfo.allManaged -> applyDynBlocks k fInfo
                Just _ -> fallbackHit k
                Nothing ->
                  if not (isLazyKey k) then fallbackHit k
                  else do
                    _ <- STA.push (DefSpec { key: k, spec, demand: d, fromStar }) deferredArr
                    subSet <- STRef.read submittedRef
                    when (not (Set.member k subSet)) do
                      _ <- STRef.write (Set.insert k subSet) submittedRef
                      void (STA.push k toSubArr)
            let managedHits = fromMaybe [] (Map.lookup spec ambientInfo.managedBlocks)
            stForArray managedHits (applyBlockDemand st d fromStar)

  stepLazyMaterializedFile
    :: forall h
     . STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> DemandST h
    -> Int
    -> Demand
    -> Boolean
    -> Maybe (Tuple Precomputed (Array EdgeInfo))
    -> Maybe AmbientFileInfo
    -> ST h Unit
  stepLazyMaterializedFile starExpCacheArr st nodeIdx incoming fromStar mbPreEdges mbInfo =
    case A.index nodeArr nodeIdx of
      Nothing -> pure unit
      Just node0 -> do
        let node = case mbPreEdges of
              Just (Tuple pre edges) -> node0 { pre = pre, edges = edges }
              Nothing -> node0
            Precomputed p = node.pre
            isPrunable = isJust p.globalPrune || maybe false _.canPruneGlobals mbInfo
        case incoming of
          NeedMap _ | not isPrunable -> do
            aux <- STRef.read st.auxRef
            when (not (Set.member node.key aux.triggeredUmd)) do
              _ <- STRef.write (aux { triggeredUmd = Set.insert node.key aux.triggeredUmd }) st.auxRef
              let effDem = if p.prune.hasGlobalBlock && not p.prune.hasOpaqueStmt
                           then NeedMap (Map.singleton "@global" AllMembers)
                           else NeedAll
              stepFilePoppedNode starExpCacheArr st nodeIdx node mbInfo effDem false
          _ -> stepFilePoppedNode starExpCacheArr st nodeIdx node mbInfo incoming fromStar

  applyDeferredAmbST
    :: forall h
     . STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> STRef.STRef h (Map.Map String (Maybe AmbientFileInfo))
    -> STRef.STRef h (Map.Map String (Tuple Precomputed (Array EdgeInfo)))
    -> STRef.STRef h (Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
    -> STA.STArray h (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
    -> DemandST h
    -> DeferredAmbItem
    -> Maybe (MaterializedAmbient p)
    -> ST h Unit
  applyDeferredAmbST starExpCacheArr dynAmbRef dynPreRef dynGuardsRef dynMatArr st item mbMat = do
    let k = case item of
          DefSpec r -> r.key
          DefFile r -> r.key
        ensureCached = do
          dynAmb <- STRef.read dynAmbRef
          if Map.member k dynAmb then pure unit
          else case mbMat of
            Nothing ->
              void (STRef.write (Map.insert k Nothing dynAmb) dynAmbRef)
            Just (MaterializedAmbient m) -> do
              _ <- STA.push (Tuple k (Tuple m.parsed (Tuple m.pre m.edges))) dynMatArr
              dPre <- STRef.read dynPreRef
              _ <- STRef.write (Map.insert k (Tuple m.pre m.edges) dPre) dynPreRef
              dNow <- STRef.read dynAmbRef
              _ <- STRef.write (Map.insert k m.info dNow) dynAmbRef
              case m.info of
                Just fInfo -> registerDynamicGuards dynGuardsRef st k fInfo
                Nothing -> pure unit
    ensureCached
    dynAmb <- STRef.read dynAmbRef
    let mbInfo = case Map.lookup k dynAmb of
          Just mi -> mi
          Nothing -> Nothing
    case item of
      DefSpec r -> do
        let fallbackHit = do
              a <- STRef.read st.auxRef
              if Set.member k a.triggeredAmbient then pure unit
              else do
                _ <- STRef.write (a { triggeredAmbient = Set.insert k a.triggeredAmbient }) st.auxRef
                pushFileKey st k NeedAll false
            applyDynBlocks fInfo =
              let isPure = fromMaybe true (map _.pureAmbient (Names.lookup k nodeIdxMap >>= A.index nodeArr))
                  blks = Map.toUnfoldable fInfo.blocks :: Array (Tuple Int AmbientBlockInfo)
              in stForArray blks \(Tuple blockAt blk) ->
                   when (blk.spec == r.spec) (applyBlockDemandIn fInfo st r.demand r.fromStar { key: k, blockAt, isPure })
        case mbInfo of
          Just fInfo | fInfo.allManaged -> applyDynBlocks fInfo
          _ -> fallbackHit
      DefFile r -> do
        dynPre <- STRef.read dynPreRef
        stepLazyMaterializedFile starExpCacheArr st r.nodeIdx r.demand r.fromStar (Map.lookup k dynPre) mbInfo

  stepGlobalPrune :: forall h. DemandST h -> Int -> NodeInfo r -> PreGlobalPrune -> Map.Map String MemberDemand -> ST h Unit
  stepGlobalPrune st nodeIdx node gp freshMap = do
    mergeDemandedMap nodeIdx freshMap st
    mbPrev <- takeSlot st.globalClosedArr nodeIdx
    aux0 <- STRef.read st.auxRef
    let prevEnt = fromMaybe { locals: Set.empty, globals: Set.empty, fullNs: Set.empty, nsMembers: Map.empty, unprunable: Set.empty, refs: emptyRefs, trackIdx: Nothing } mbPrev
        tgCount = Set.size aux0.triggeredGuardedBlocks
        seeds0 = foldlWithIndex (\k acc _ -> case Map.lookup k gp.triggerToSeeds of
          Just ss -> foldl (flip Cons) acc ss
          Nothing -> acc) Nil freshMap
        activeGuards = ambientInfo.hasGuards && tgCount < ambientInfo.totalGuardedBlocks
        trackIdx = case prevEnt.trackIdx of
          Just ti -> ti
          Nothing ->
            let ks0 = mapKeysList (mapKeysList (mapKeysList (mapKeysList (mapKeysList Nil gp.localDecls) gp.globalDecls) gp.nsDecls) gp.unprunableNs) gp.importByLocal
                ks1 = foldl (\a mMap -> mapKeysList a mMap) ks0 gp.nsDecls
            in indexFromNames (A.fromFoldable ks1)
        gCfg =
          { track: TrackIndex trackIdx
          , collectFree: true
          , hasGuards: activeGuards
          , minGuardLen: ambientInfo.minGuardLen
          , maxGuardLen: ambientInfo.maxGuardLen
          , guardIdx: ambientInfo.guardIdx
          , guardArr: ambientInfo.guardKeyArr
          }
        expandRefs ctxNs stepRefs stC =
          let withQ = foldlWithIndex (\ns acc md ->
                if not (Map.member ns gp.nsDecls) then acc
                else case md of
                  AllMembers -> { q: Cons ("N:" <> ns) acc.q, free: Set.insert ("@ns#" <> ns) acc.free }
                  SubMembers sub -> foldlWithIndex (\m a2 _ ->
                    let q2 = case Map.lookup ns gp.nsDecls of
                          Just mm | Map.member m mm -> Cons ("M:" <> ns <> "." <> m) a2.q
                          _ -> a2.q
                    in { q: q2, free: Set.insert ("@nsm#" <> ns <> "." <> m) a2.free }) acc sub)
                { q: stC.q, free: Set.empty } stepRefs.qualified
              withBare = foldl (\acc r ->
                let q1 = if Map.member r gp.localDecls then Cons ("L:" <> r) acc.q else acc.q
                    q2 = if Map.member r gp.globalDecls then Cons ("G:" <> r) q1 else q1
                    q3 = if Map.member r gp.unprunableNs then Cons ("U:" <> r) q2 else q2
                    q4 = if Set.member r stepRefs.bare && Map.member r gp.nsDecls then Cons ("N:" <> r) q3 else q3
                    f1 = if Set.member r stepRefs.bare && Map.member r gp.nsDecls then Set.insert ("@ns#" <> r) acc.free else acc.free
                in case ctxNs of
                     Just curNs ->
                       let q5 = case Map.lookup curNs gp.nsDecls of
                             Just mm | Map.member r mm -> Cons ("M:" <> curNs <> "." <> r) q4
                             _ -> q4
                       in { q: q5, free: Set.insert ("@nsm#" <> curNs <> "." <> r) f1 }
                     Nothing -> { q: q4, free: f1 }) withQ stepRefs.roots
              extraFree = case ctxNs of
                Just curNs -> foldl (\f nm -> if CU.take 1 nm == "@" then f else Set.insert ("@nsm#" <> curNs <> "." <> nm) f) withBare.free stepRefs.free
                Nothing -> withBare.free
              mergedStep = stepRefs { free = Set.union stepRefs.free extraFree }
          in { q: withBare.q, refs: unionRefs stC.refs mergedStep }
        closeLoop Nil acc = acc
        closeLoop (Cons item rest) acc =
          let tag = CU.take 2 item
              body = CU.drop 2 item
          in if tag == "L:" then
               if Set.member body acc.locals then closeLoop rest acc
               else case Map.lookup body gp.localDecls of
                 Nothing -> closeLoop rest acc
                 Just stmts ->
                   let sr = refsInStmtListWith gCfg stmts emptyRefs
                       ex = expandRefs Nothing sr { q: rest, refs: acc.newRefs }
                   in closeLoop ex.q (acc { locals = Set.insert body acc.locals, newRefs = ex.refs })
             else if tag == "G:" then
               if Set.member body acc.globals then closeLoop rest acc
               else case Map.lookup body gp.globalDecls of
                 Nothing -> closeLoop rest acc
                 Just stmts ->
                   let sr = refsInStmtListWith gCfg stmts emptyRefs
                       ex = expandRefs Nothing sr { q: rest, refs: acc.newRefs }
                   in closeLoop ex.q (acc { globals = Set.insert body acc.globals, newRefs = ex.refs })
             else if tag == "N:" then
               if Set.member body acc.fullNs then closeLoop rest acc
               else case Map.lookup body gp.nsDecls of
                 Nothing -> closeLoop rest acc
                 Just mMap ->
                   let sr = foldl (\r stmts -> refsInStmtListWith gCfg stmts r) emptyRefs mMap
                       ex = expandRefs (Just body) sr { q: rest, refs: acc.newRefs }
                   in closeLoop ex.q (acc { fullNs = Set.insert body acc.fullNs, newRefs = ex.refs })
             else if tag == "M:" then
               case CU.indexOf (Pattern ".") body of
                 Nothing -> closeLoop rest acc
                 Just dot ->
                   let ns = CU.take dot body
                       m = CU.drop (dot + 1) body
                       curSet = fromMaybe Set.empty (Map.lookup ns acc.nsMembers)
                   in if Set.member ns acc.fullNs || Set.member m curSet then closeLoop rest acc
                      else case Map.lookup ns gp.nsDecls >>= Map.lookup m of
                        Nothing -> closeLoop rest acc
                        Just stmts ->
                          let sr = refsInStmtListWith gCfg stmts emptyRefs
                              ex = expandRefs (Just ns) sr { q: rest, refs: acc.newRefs }
                              nsMem' = Map.insert ns (Set.insert m curSet) acc.nsMembers
                          in closeLoop ex.q (acc { nsMembers = nsMem', newRefs = ex.refs })
             else if tag == "U:" then
               if Set.member body acc.unprunable then closeLoop rest acc
               else case Map.lookup body gp.unprunableNs of
                 Nothing -> closeLoop rest acc
                 Just nsList ->
                   let sr = refsInNamespacesWith gCfg nsList emptyRefs
                       ex = expandRefs Nothing sr { q: rest, refs: acc.newRefs }
                   in closeLoop ex.q (acc { unprunable = Set.insert body acc.unprunable, newRefs = ex.refs })
             else closeLoop rest acc
        closed = closeLoop seeds0
          { locals: prevEnt.locals, globals: prevEnt.globals, fullNs: prevEnt.fullNs
          , nsMembers: prevEnt.nsMembers, unprunable: prevEnt.unprunable, newRefs: emptyRefs }
        nextEnt =
          { locals: closed.locals, globals: closed.globals, fullNs: closed.fullNs
          , nsMembers: closed.nsMembers, unprunable: closed.unprunable
          , refs: prevEnt.refs { roots = if Set.isEmpty prevEnt.refs.roots then closed.newRefs.roots else if Set.isEmpty closed.newRefs.roots then prevEnt.refs.roots else Set.union prevEnt.refs.roots closed.newRefs.roots }
          , trackIdx: Just trackIdx }
    _ <- STA.poke nodeIdx true st.activeArr
    _ <- STA.poke nodeIdx (Just nextEnt) st.globalClosedArr
    triggerUmdForPruned st node.key closed.newRefs
    when (not (Set.isEmpty closed.newRefs.roots || Map.isEmpty gp.importByLocal)) do
      let emitBinding ops b =
            let localBare = Set.member b.local closed.newRefs.bare
                localQual = Map.lookup b.local closed.newRefs.qualified
                combinedMd = case localBare, localQual of
                  true, _ -> AllMembers
                  false, Just qd -> qd
                  _, _ -> AllMembers
                dem = if b.source == "=" || b.source == "*" then
                        case combinedMd of
                          AllMembers -> NeedAll
                          SubMembers m -> NeedMap m
                      else NeedMap (Map.singleton b.source combinedMd)
                target = case A.index node.edges b.edgeIdx of
                  Just e -> e.target
                  Nothing -> Nothing
            in Cons { target, spec: b.spec, demand: dem, fromStar: false } ops
          impOps =
            if Map.size gp.importByLocal < Set.size closed.newRefs.roots then
              foldlWithIndex (\nm acc bs -> if Set.member nm closed.newRefs.roots then foldl emitBinding acc bs else acc) Nil gp.importByLocal
            else
              foldl (\acc nm -> case Map.lookup nm gp.importByLocal of
                Just bs -> foldl emitBinding acc bs
                Nothing -> acc) Nil closed.newRefs.roots
      flushEnqueues st impOps

  stepAmbientGlobalPrune :: forall h. DemandST h -> Int -> NodeInfo r -> AmbientFileInfo -> Map.Map String MemberDemand -> ST h Unit
  stepAmbientGlobalPrune st nodeIdx node fInfo freshMap = do
    mergeDemandedMap nodeIdx freshMap st
    _ <- STA.poke nodeIdx true st.activeArr
    aux0 <- STRef.read st.auxRef
    _ <- STRef.write (aux0 { triggeredAmbient = Set.insert node.key aux0.triggeredAmbient }) st.auxRef
    let activeGuards = ambientInfo.hasGuards && Set.size aux0.triggeredGuardedBlocks < ambientInfo.totalGuardedBlocks
        closeOuterDecls seeds =
          if List.null seeds || Map.isEmpty fInfo.outerDecls then pure unit
          else do
            aC <- STRef.read st.auxRef
            let prevO = fromMaybe { locals: Set.empty, deps: Set.empty, trackIdx: Nothing } (Map.lookup node.key aC.ambOuterCache)
                tIdx = case prevO.trackIdx of
                  Just ti -> ti
                  Nothing -> indexFromNames (A.fromFoldable (mapKeysList Nil fInfo.outerDecls))
                oCfg =
                  { track: TrackIndex tIdx
                  , collectFree: true
                  , hasGuards: activeGuards
                  , minGuardLen: ambientInfo.minGuardLen
                  , maxGuardLen: ambientInfo.maxGuardLen
                  , guardIdx: ambientInfo.guardIdx
                  , guardArr: ambientInfo.guardKeyArr
                  }
                goO Nil acc = acc
                goO (Cons item rest) acc =
                  let nm = if CU.take 2 item == "O:" then CU.drop 2 item else item
                  in if Set.member nm acc.locals then goO rest acc
                     else case Map.lookup nm fInfo.outerDecls of
                       Nothing -> goO rest acc
                       Just stmts ->
                         let sr = refsInStmtListWith oCfg stmts emptyRefs
                             q' = foldl (\q r -> if not (Set.member r acc.locals) && Map.member r fInfo.outerDecls then Cons r q else q) rest sr.roots
                         in goO q' { locals: Set.insert nm acc.locals, newRefs: unionRefs acc.newRefs sr }
                resO = goO seeds { locals: prevO.locals, newRefs: emptyRefs }
                afterOEdges = foldl (\a e ->
                  if edgeNeededBy resO.newRefs e then
                    { deps: Set.insert e.depAt a.deps
                    , ops: Cons { target: e.target, spec: e.spec, demand: inlineEdgeDemand resO.newRefs e, fromStar: false } a.ops }
                  else a) { deps: prevO.deps, ops: Nil } fInfo.outerEdges
                nextO = { locals: resO.locals, deps: afterOEdges.deps, trackIdx: Just tIdx }
            flushEnqueues st afterOEdges.ops
            aNext <- STRef.read st.auxRef
            _ <- STRef.write (aNext { ambOuterCache = Map.insert node.key nextO aNext.ambOuterCache }) st.auxRef
            triggerUmdForPruned st node.key resO.newRefs
        outerSeeds0 =
          if Map.isEmpty fInfo.outerTriggerToSeeds then Nil
          else foldlWithIndex (\k acc _ -> case Map.lookup k fInfo.outerTriggerToSeeds of
            Just ss -> foldl (flip Cons) acc ss
            Nothing -> acc) Nil freshMap
        stepBlk (Tuple _ blk) = case blk.globalPrune of
          Nothing -> pure unit
          Just bgp ->
            let seeds0 = foldlWithIndex (\k acc _ -> case Map.lookup k bgp.triggerToSeeds of
                  Just ss -> foldl (flip Cons) acc ss
                  Nothing -> acc) Nil freshMap
            in if List.null seeds0 then pure unit
               else do
                 let bk = blockKey node.key blk.blockAt
                 aB <- STRef.read st.auxRef
                 let bsPop = case Map.pop bk aB.blockStates of
                       Just (Tuple p rest) -> { prevBlk: p, hadPrev: true, restBs: rest }
                       Nothing -> { prevBlk: initBlockState fInfo blk, hadPrev: false, restBs: aB.blockStates }
                     prevBlk = bsPop.prevBlk
                 when bsPop.hadPrev (void (STRef.write (aB { blockStates = bsPop.restBs }) st.auxRef))
                 if prevBlk.full then
                   when bsPop.hadPrev do
                     aR <- STRef.read st.auxRef
                     void (STRef.write (aR { blockStates = Map.insert bk prevBlk aR.blockStates }) st.auxRef)
                 else do
                   let tgSet = aB.triggeredGuardedBlocks
                       tIdx = case prevBlk.globalTrackIdx of
                         Just ti -> ti
                         Nothing ->
                           let ks0 = mapKeysList (mapKeysList (mapKeysList (mapKeysList (mapKeysList (mapKeysList (mapKeysList Nil blk.localDecls) blk.localNs) blk.selfImports) blk.importByLocal) bgp.globalDecls) bgp.nsDecls) bgp.unprunableNs
                               ks1 = foldl (\a mMap -> mapKeysList a mMap) ks0 bgp.nsDecls
                               ks2 = mapKeysList ks1 fInfo.outerDecls
                           in indexFromNames (A.fromFoldable ks2)
                       gCfg =
                         { track: TrackIndex tIdx
                         , collectFree: true
                         , hasGuards: activeGuards
                         , minGuardLen: ambientInfo.minGuardLen
                         , maxGuardLen: ambientInfo.maxGuardLen
                         , guardIdx: ambientInfo.guardIdx
                         , guardArr: ambientInfo.guardKeyArr
                         }
                       expandRefs ctxNs stepRefs stC =
                         let withQ = foldlWithIndex (\ns acc md ->
                               if not (Map.member ns bgp.nsDecls) then acc
                               else case md of
                                 AllMembers -> { q: Cons ("N:" <> ns) acc.q, free: Set.insert ("@ns#" <> ns) acc.free, outers: acc.outers }
                                 SubMembers sub -> foldlWithIndex (\m a2 _ ->
                                   let q2 = case Map.lookup ns bgp.nsDecls of
                                         Just mm | Map.member m mm -> Cons ("M:" <> ns <> "." <> m) a2.q
                                         _ -> a2.q
                                   in { q: q2, free: Set.insert ("@nsm#" <> ns <> "." <> m) a2.free, outers: a2.outers }) acc sub)
                               { q: stC.q, free: Set.empty, outers: stC.outers } stepRefs.qualified
                             withBare = foldl (\acc r ->
                               let q1 = if Map.member r blk.localDecls || Map.member r blk.localNs || Map.member r blk.selfImports then Cons ("B:" <> r) acc.q else acc.q
                                   q2 = if Map.member r bgp.globalDecls then Cons ("G:" <> r) q1 else q1
                                   q3 = if Map.member r bgp.unprunableNs then Cons ("U:" <> r) q2 else q2
                                   q4 = if Set.member r stepRefs.bare && Map.member r bgp.nsDecls then Cons ("N:" <> r) q3 else q3
                                   f1 = if Set.member r stepRefs.bare && Map.member r bgp.nsDecls then Set.insert ("@ns#" <> r) acc.free else acc.free
                                   o1 = if Map.member r fInfo.outerDecls then Cons r acc.outers else acc.outers
                               in case ctxNs of
                                    Just curNs ->
                                      let q5 = case Map.lookup curNs bgp.nsDecls of
                                            Just mm | Map.member r mm -> Cons ("M:" <> curNs <> "." <> r) q4
                                            _ -> q4
                                      in { q: q5, free: Set.insert ("@nsm#" <> curNs <> "." <> r) f1, outers: o1 }
                                    Nothing -> { q: q4, free: f1, outers: o1 }) withQ stepRefs.roots
                             extraFree = case ctxNs of
                               Just curNs -> foldl (\f nm -> if CU.take 1 nm == "@" then f else Set.insert ("@nsm#" <> curNs <> "." <> nm) f) withBare.free stepRefs.free
                               Nothing -> withBare.free
                             qEa = case blk.exportAssign of
                               Just ea -> case Map.lookup ea.target stepRefs.qualified of
                                 Just (SubMembers sub) | any (\m -> Map.member m ea.nsBodyDecls || Map.member m ea.nsChildDecls || Map.member m ea.nsReexports) (Map.keys sub) ->
                                   Cons ("F:" <> ea.target) withBare.q
                                 _ -> withBare.q
                               Nothing -> withBare.q
                             mergedStep = stepRefs { free = Set.union stepRefs.free extraFree }
                         in { q: qEa, refs: unionRefs stC.refs mergedStep, outers: withBare.outers }
                       closeLoop Nil acc = acc
                       closeLoop (Cons item rest) acc =
                         let tag = CU.take 2 item
                             body = CU.drop 2 item
                         in if tag == "F:" then
                              if Set.member body acc.namespaces then closeLoop rest acc
                              else case Map.lookup body blk.localNs of
                                Nothing -> closeLoop rest acc
                                Just nsList ->
                                  let sr = refsInNamespacesWith gCfg nsList emptyRefs
                                      ex = expandRefs Nothing sr { q: rest, refs: acc.newRefs, outers: acc.outers }
                                  in closeLoop ex.q (acc { namespaces = Set.insert body acc.namespaces, newRefs = ex.refs, outers = ex.outers })
                            else if tag == "B:" then
                              let a1 =
                                    if Set.member body acc.locals then { q: rest, acc }
                                    else case Map.lookup body blk.localDecls of
                                      Nothing -> { q: rest, acc }
                                      Just stmts ->
                                        let sr = refsInStmtListWith gCfg stmts emptyRefs
                                            ex = expandRefs Nothing sr { q: rest, refs: acc.newRefs, outers: acc.outers }
                                        in { q: ex.q, acc: acc { locals = Set.insert body acc.locals, newRefs = ex.refs, outers = ex.outers } }
                                  a2 =
                                    let skipEaTargetNs = case blk.exportAssign of
                                          Just ea | body == ea.target && Map.member ea.target blk.localDecls -> true
                                          _ -> false
                                    in if skipEaTargetNs || Set.member body a1.acc.namespaces then a1
                                    else case Map.lookup body blk.localNs of
                                      Nothing -> a1
                                      Just nsList ->
                                        let sr = refsInNamespacesWith gCfg nsList emptyRefs
                                            ex = expandRefs Nothing sr { q: a1.q, refs: a1.acc.newRefs, outers: a1.acc.outers }
                                        in { q: ex.q, acc: a1.acc { namespaces = Set.insert body a1.acc.namespaces, newRefs = ex.refs, outers = ex.outers } }
                                  a3 =
                                    if Set.member body a2.acc.visSelf then a2
                                    else case Map.lookup body blk.selfImports of
                                      Nothing -> a2
                                      Just srcs ->
                                        let q' = foldl (\q s -> Cons ("B:" <> s) q) a2.q srcs
                                        in { q: q', acc: a2.acc { visSelf = Set.insert body a2.acc.visSelf } }
                              in closeLoop a3.q a3.acc
                            else if tag == "G:" then
                              if Set.member body acc.globals then closeLoop rest acc
                              else case Map.lookup body bgp.globalDecls of
                                Nothing -> closeLoop rest acc
                                Just stmts ->
                                  let sr = refsInStmtListWith gCfg stmts emptyRefs
                                      ex = expandRefs Nothing sr { q: rest, refs: acc.newRefs, outers: acc.outers }
                                  in closeLoop ex.q (acc { globals = Set.insert body acc.globals, newRefs = ex.refs, outers = ex.outers })
                            else if tag == "N:" then
                              if Set.member body acc.globalFullNs then closeLoop rest acc
                              else case Map.lookup body bgp.nsDecls of
                                Nothing -> closeLoop rest acc
                                Just mMap ->
                                  let sr = foldl (\r stmts -> refsInStmtListWith gCfg stmts r) emptyRefs mMap
                                      ex = expandRefs (Just body) sr { q: rest, refs: acc.newRefs, outers: acc.outers }
                                  in closeLoop ex.q (acc { globalFullNs = Set.insert body acc.globalFullNs, newRefs = ex.refs, outers = ex.outers })
                            else if tag == "M:" then
                              case CU.indexOf (Pattern ".") body of
                                Nothing -> closeLoop rest acc
                                Just dot ->
                                  let ns = CU.take dot body
                                      m = CU.drop (dot + 1) body
                                      curSet = fromMaybe Set.empty (Map.lookup ns acc.globalNsMembers)
                                  in if Set.member ns acc.globalFullNs || Set.member m curSet then closeLoop rest acc
                                     else case Map.lookup ns bgp.nsDecls >>= Map.lookup m of
                                       Nothing -> closeLoop rest acc
                                       Just stmts ->
                                         let sr = refsInStmtListWith gCfg stmts emptyRefs
                                             ex = expandRefs (Just ns) sr { q: rest, refs: acc.newRefs, outers: acc.outers }
                                             nsMem' = Map.insert ns (Set.insert m curSet) acc.globalNsMembers
                                         in closeLoop ex.q (acc { globalNsMembers = nsMem', newRefs = ex.refs, outers = ex.outers })
                            else if tag == "U:" then
                              if Set.member body acc.globalUnprunable then closeLoop rest acc
                              else case Map.lookup body bgp.unprunableNs of
                                Nothing -> closeLoop rest acc
                                Just nsList ->
                                  let sr = refsInNamespacesWith gCfg nsList emptyRefs
                                      ex = expandRefs Nothing sr { q: rest, refs: acc.newRefs, outers: acc.outers }
                                  in closeLoop ex.q (acc { globalUnprunable = Set.insert body acc.globalUnprunable, newRefs = ex.refs, outers = ex.outers })
                            else closeLoop rest acc
                       closed = closeLoop seeds0
                         { locals: prevBlk.locals
                         , namespaces: prevBlk.namespaces
                         , globals: prevBlk.globals
                         , globalFullNs: prevBlk.globalFullNs
                         , globalNsMembers: prevBlk.globalNsMembers
                         , globalUnprunable: prevBlk.globalUnprunable
                         , visSelf: Set.empty
                         , newRefs: emptyRefs
                         , outers: Nil
                         }
                       stepBinding stateAcc b =
                         let deps' = Set.insert b.depAt stateAcc.deps
                             specAts' = Map.insertWith Set.union b.depAt (Set.singleton b.specAt) stateAcc.specAts
                             isSelf = b.target == Nothing && b.spec == blk.spec
                         in if isSelf then stateAcc { deps = deps', specAts = specAts' }
                            else
                              let localBare = Set.member b.local closed.newRefs.bare
                                  localQual = Map.lookup b.local closed.newRefs.qualified
                                  combinedMd = case localBare, localQual of
                                    true, _ -> AllMembers
                                    false, Just q -> q
                                    _, _ -> AllMembers
                                  dem = if b.source == "=" || b.source == "*" then
                                          case combinedMd of
                                            AllMembers -> NeedAll
                                            SubMembers m -> NeedMap m
                                        else NeedMap (Map.singleton b.source combinedMd)
                              in { deps: deps', specAts: specAts', ops: Cons { target: b.target, spec: b.spec, demand: dem, fromStar: false } stateAcc.ops }
                       afterBindings =
                         if Set.isEmpty closed.newRefs.roots || Map.isEmpty blk.importByLocal then
                           { deps: prevBlk.deps, specAts: prevBlk.specAts, ops: Nil }
                         else if Map.size blk.importByLocal < Set.size closed.newRefs.roots then
                           foldlWithIndex (\nm stCur bs -> if Set.member nm closed.newRefs.roots then foldl stepBinding stCur bs else stCur)
                             { deps: prevBlk.deps, specAts: prevBlk.specAts, ops: Nil } blk.importByLocal
                         else
                           foldl (\stCur nm -> case Map.lookup nm blk.importByLocal of
                             Just bs -> foldl stepBinding stCur bs
                             Nothing -> stCur) { deps: prevBlk.deps, specAts: prevBlk.specAts, ops: Nil } closed.newRefs.roots
                       stepInline stateAcc e =
                         if Set.member e.depAt blk.guardedDepAts && not (Set.member bk tgSet) then stateAcc
                         else if edgeNeededBy closed.newRefs e then
                           { deps: Set.insert e.depAt stateAcc.deps
                           , specAts: stateAcc.specAts
                           , ops: Cons { target: e.target, spec: e.spec, demand: inlineEdgeDemand closed.newRefs e, fromStar: false } stateAcc.ops }
                         else stateAcc
                       afterInline = foldl stepInline afterBindings blk.inlineEdges
                       nextBlk = prevBlk
                         { locals = closed.locals
                         , namespaces = closed.namespaces
                         , globals = closed.globals
                         , globalFullNs = closed.globalFullNs
                         , globalNsMembers = closed.globalNsMembers
                         , globalUnprunable = closed.globalUnprunable
                         , deps = afterInline.deps
                         , specAts = afterInline.specAts
                         , globalTrackIdx = Just tIdx
                         }
                   flushEnqueues st afterInline.ops
                   aFin <- STRef.read st.auxRef
                   _ <- STRef.write (aFin { blockStates = Map.insert bk nextBlk aFin.blockStates }) st.auxRef
                   triggerUmdForPruned st node.key closed.newRefs
                   closeOuterDecls closed.outers
    closeOuterDecls outerSeeds0
    stForArray (Map.toUnfoldable fInfo.blocks :: Array (Tuple Int AmbientBlockInfo)) stepBlk

  stepFilePure
    :: forall h
     . (String -> Maybe (Tuple p (Tuple Precomputed (Array EdgeInfo))))
    -> STRef.STRef h (Map.Map String (Maybe AmbientFileInfo))
    -> STRef.STRef h (Map.Map String (Tuple Precomputed (Array EdgeInfo)))
    -> STRef.STRef h (Array { key :: String, blockAt :: Int, blk :: AmbientBlockInfo })
    -> STA.STArray h (Tuple String (Tuple p (Tuple Precomputed (Array EdgeInfo))))
    -> STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> DemandST h
    -> Int
    -> ST h Unit
  stepFilePure materializeAmbient dynAmbRef dynPreRef dynGuardsRef dynMatArr starExpCacheArr st nodeIdx = do
    mbPend <- takeSlot st.pendingArr nodeIdx
    case mbPend of
      Nothing -> pure unit
      Just { demand: incoming, fromStar } ->
        case A.index nodeArr nodeIdx of
          Nothing -> pure unit
          Just node ->
            if Set.member node.key ambientInfo.lazyPendingKeys then do
              dynAmb <- STRef.read dynAmbRef
              when (not (Map.member node.key dynAmb)) do
                case materializeAmbient node.key of
                  Nothing -> void (STRef.write (Map.insert node.key Nothing dynAmb) dynAmbRef)
                  Just (Tuple parsedVal (Tuple pre realEdges)) -> do
                    _ <- STA.push (Tuple node.key (Tuple parsedVal (Tuple pre realEdges))) dynMatArr
                    dPre <- STRef.read dynPreRef
                    _ <- STRef.write (Map.insert node.key (Tuple pre realEdges) dPre) dynPreRef
                    let mbInfo = buildAmbientFileInfoFrom pre realEdges node.augTargets
                    dNow <- STRef.read dynAmbRef
                    _ <- STRef.write (Map.insert node.key mbInfo dNow) dynAmbRef
                    case mbInfo of
                      Just fInfo -> registerDynamicGuards dynGuardsRef st node.key fInfo
                      Nothing -> pure unit
              dynAmb1 <- STRef.read dynAmbRef
              dynPre1 <- STRef.read dynPreRef
              let mbInfo = case Map.lookup node.key dynAmb1 of
                    Just mi -> mi
                    Nothing -> Nothing
              stepLazyMaterializedFile starExpCacheArr st nodeIdx incoming fromStar (Map.lookup node.key dynPre1) mbInfo
            else
              stepFilePoppedNode starExpCacheArr st nodeIdx node (Map.lookup node.key ambientFiles) incoming fromStar

  stepFileDeferred
    :: forall h
     . (String -> Boolean)
    -> STRef.STRef h (Map.Map String (Maybe AmbientFileInfo))
    -> STRef.STRef h (Map.Map String (Tuple Precomputed (Array EdgeInfo)))
    -> STRef.STRef h (Set.Set String)
    -> STA.STArray h DeferredAmbItem
    -> STA.STArray h String
    -> STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> DemandST h
    -> Int
    -> ST h Unit
  stepFileDeferred isLazyKey dynAmbRef dynPreRef submittedRef deferredArr toSubArr starExpCacheArr st nodeIdx = do
    mbPend <- takeSlot st.pendingArr nodeIdx
    case mbPend of
      Nothing -> pure unit
      Just { demand: incoming, fromStar } ->
        case A.index nodeArr nodeIdx of
          Nothing -> pure unit
          Just node ->
            if Set.member node.key ambientInfo.lazyPendingKeys && isLazyKey node.key then do
              dynAmb <- STRef.read dynAmbRef
              case Map.lookup node.key dynAmb of
                Just mbInfo -> do
                  dynPre <- STRef.read dynPreRef
                  stepLazyMaterializedFile starExpCacheArr st nodeIdx incoming fromStar (Map.lookup node.key dynPre) mbInfo
                Nothing -> do
                  _ <- STA.push (DefFile { key: node.key, nodeIdx, demand: incoming, fromStar }) deferredArr
                  subSet <- STRef.read submittedRef
                  when (not (Set.member node.key subSet)) do
                    _ <- STRef.write (Set.insert node.key subSet) submittedRef
                    void (STA.push node.key toSubArr)
            else
              stepFilePoppedNode starExpCacheArr st nodeIdx node (Map.lookup node.key ambientFiles) incoming fromStar

  stepFilePoppedNode
    :: forall h
     . STA.STArray h (Maybe (Maybe (Tuple (Set.Set String) (Names.Index Unit))))
    -> DemandST h
    -> Int
    -> NodeInfo r
    -> Maybe AmbientFileInfo
    -> Demand
    -> Boolean
    -> ST h Unit
  stepFilePoppedNode starExpCacheArr st nodeIdx node mbAmbInfo incoming fromStar = do
          let key = node.key
          prev <- peekSlot st.demandedArr nodeIdx
          let delta = case prev, incoming of
                Just NeedAll, _ -> Nothing
                _, NeedAll -> Just NeedAll
                Nothing, NeedMap nm -> if Map.isEmpty nm then Nothing else Just (NeedMap nm)
                Just (NeedMap old), NeedMap nm ->
                  let fresh = diffDemandMap old nm
                  in if Map.isEmpty fresh then Nothing else Just (NeedMap fresh)
          case delta of
            Nothing -> when (not fromStar) (void (STA.poke nodeIdx true st.activeArr))
            Just NeedAll -> propagateNeedAll mbAmbInfo st nodeIdx node
            Just (NeedMap freshMap0) ->
              let Precomputed p = node.pre
                  idx = p.prune
              in case mbAmbInfo of
                   Just fInfo | fInfo.canPruneGlobals ->
                     stepAmbientGlobalPrune st nodeIdx node fInfo freshMap0
                   _ -> case p.globalPrune of
                     Just gp -> stepGlobalPrune st nodeIdx node gp freshMap0
                     Nothing
                       | not idx.prunable -> propagateNeedAll mbAmbInfo st nodeIdx node
                       | otherwise -> do
                             mbClosed0 <- peekSlot st.closedArr nodeIdx
                             let needGlobalSeed = idx.hasGlobalBlock && case prev of
                                   Just (NeedMap old) -> not (Map.member "@global" old)
                                   _ -> true
                                 freshMapClean = if idx.hasGlobalBlock then Map.delete "@global" freshMap0 else freshMap0
                                 hasDefault0 = Map.member "default" freshMapClean
                                 unwrapped = case Map.lookup "default" freshMapClean of
                                   Just (SubMembers sub) | not fromStar && not idx.hasExplicitDefault && not idx.hasOpaqueDefault && not (Map.isEmpty sub) ->
                                     let expanded = mergeDemandMap (Map.delete "default" freshMapClean) sub
                                     in Just (case prev of
                                          Just (NeedMap old) -> diffDemandMap old expanded
                                          _ -> expanded)
                                   _ -> Nothing
                                 freshMap = fromMaybe freshMapClean unwrapped
                                 hasDefault = Map.member "default" freshMap
                                 wasUnwrapped = case unwrapped of
                                   Just _ -> true
                                   Nothing -> false
                                 syntheticDefault = not wasUnwrapped && not fromStar && hasDefault0 && not idx.hasExplicitDefault
                                 opaqueDefault = idx.hasOpaqueDefault && hasDefault0
                                 prevNss0 = case mbClosed0 of
                                   Just e -> e.nss
                                   Nothing -> Set.empty
                                 collectFresh w accF md =
                                   let pushLocalName r s0 ns0 = case md of
                                         SubMembers sub | not (Map.isEmpty sub), not (Set.member r prevNss0), Map.member r idx.cleanNsDecls ->
                                           { seeds: s0, nsSeeds: foldlWithIndex (\m q _ -> Cons (Tuple r m) q) ns0 sub }
                                         _ -> { seeds: Cons r s0, nsSeeds: ns0 }
                                       step1 =
                                         if Names.member w idx.directExportsIdx then pushLocalName w accF.seeds accF.nsSeeds
                                         else { seeds: accF.seeds, nsSeeds: accF.nsSeeds }
                                       addTarget cur r =
                                         let stL =
                                               if Names.member r idx.localIdIdx then pushLocalName r cur.seeds cur.nsSeeds
                                               else { seeds: cur.seeds, nsSeeds: cur.nsSeeds }
                                             m2 = if Names.member r idx.importIdIdx then Map.insertWith mergeMember r md cur.impMap else cur.impMap
                                         in { seeds: stL.seeds, nsSeeds: stL.nsSeeds, impMap: m2 }
                                   in case Names.lookup w idx.localReexportsIdx of
                                        Nothing -> { seeds: step1.seeds, nsSeeds: step1.nsSeeds, impMap: accF.impMap }
                                        Just targets -> foldl addTarget { seeds: step1.seeds, nsSeeds: step1.nsSeeds, impMap: accF.impMap } targets
                                 freshCollected = foldlWithIndex collectFresh { seeds: Nil, nsSeeds: Nil, impMap: Map.empty } freshMap
                                 globalSeeds =
                                   if not needGlobalSeed then Nil
                                   else foldl (\acc rid -> case A.index idx.localIdNames rid of
                                     Just nm -> Cons nm acc
                                     Nothing -> acc) Nil idx.globalBaseRefs.localRootIds
                                 localSeeds0 =
                                   if List.null globalSeeds then freshCollected.seeds
                                   else foldl (flip Cons) freshCollected.seeds globalSeeds
                                 nsMemberSeeds = freshCollected.nsSeeds
                                 importReexportMap = freshCollected.impMap
                                 needsOpaque = syntheticDefault || opaqueDefault || ((not (List.null localSeeds0) || not (List.null nsMemberSeeds)) && idx.hasOpaqueStmt)
                             if needsOpaque then propagateNeedAll mbAmbInfo st nodeIdx node
                              else if not needGlobalSeed && Map.isEmpty freshMap then
                                when (not fromStar) (void (STA.poke nodeIdx true st.activeArr))
                              else do
                                let demAdd = if needGlobalSeed then Map.insert "@global" AllMembers freshMap else freshMap
                                mergeDemandedMap nodeIdx demAdd st
                                let hasUmd = not (A.null ambientInfo.umdEntries)
                                    globalRefs0 =
                                      if not needGlobalSeed then emptyRefs
                                      else mergeSplitPreRefWithIds hasUmd ambientInfo.umdCombinedIdx idx.localIdNames idx.importIdNames idx.globalBaseRefs emptyRefs
                                closedRes <-
                                  if List.null localSeeds0 && List.null nsMemberSeeds then do
                                    when (needGlobalSeed && not (Set.isEmpty globalRefs0.roots)) do
                                      mbE <- takeSlot st.closedArr nodeIdx
                                      let entry = case mbE of
                                            Just e -> e { refs = e.refs { roots = Set.union e.refs.roots globalRefs0.roots } }
                                            Nothing -> { locals: Set.empty, nss: Set.empty, nsMembers: Map.empty, refs: emptyRefs { roots = globalRefs0.roots }, trackIdx: Nothing, cleanPre: Nothing, hasGuardFlag: Nothing }
                                      void (STA.poke nodeIdx (Just entry) st.closedArr)
                                    pure { newRefs: globalRefs0, newImpBare: [], newImpQual: [] }
                                  else do
                                    auxCur <- STRef.read st.auxRef
                                    prevEntry <- takeSlot st.closedArr nodeIdx
                                    let tgCount = Set.size auxCur.triggeredGuardedBlocks
                                        activeGuards = ambientInfo.hasGuards && tgCount < ambientInfo.totalGuardedBlocks
                                        hasPre = idx.hasPreRefs
                                        prevTrack = case prevEntry of
                                          Just e -> e.trackIdx
                                          Nothing -> Nothing
                                        prevClean = case prevEntry of
                                          Just e -> e.cleanPre
                                          Nothing -> Nothing
                                        prevGuardFlag = case prevEntry of
                                          Just e -> e.hasGuardFlag
                                          Nothing -> Nothing
                                        prevNsMembers = case prevEntry of
                                          Just e -> e.nsMembers
                                          Nothing -> Map.empty
                                        prevLocals0 = case prevEntry of
                                          Just e -> e.locals
                                          Nothing -> Set.empty
                                        prevNss1 = case prevEntry of
                                          Just e -> e.nss
                                          Nothing -> Set.empty
                                        prevRefs0 = case prevEntry of
                                          Just e -> if needGlobalSeed && not (Set.isEmpty globalRefs0.roots) then e.refs { roots = Set.union e.refs.roots globalRefs0.roots } else e.refs
                                          Nothing -> if Set.isEmpty globalRefs0.roots then emptyRefs else emptyRefs { roots = globalRefs0.roots }
                                        nsMemClosed =
                                          if List.null nsMemberSeeds then
                                            { nsMembers: prevNsMembers, extraLocals: localSeeds0, refs: globalRefs0 }
                                          else
                                            let ks1 = foldl (\a mMap -> mapKeysList a mMap) Nil idx.cleanNsDecls
                                                nmCfg =
                                                  { track: TrackIndex (indexFromNames (idx.localIdNames <> idx.importIdNames <> A.fromFoldable ks1))
                                                  , collectFree: true
                                                  , hasGuards: activeGuards
                                                  , minGuardLen: ambientInfo.minGuardLen
                                                  , maxGuardLen: ambientInfo.maxGuardLen
                                                  , guardIdx: ambientInfo.guardIdx
                                                  , guardArr: ambientInfo.guardKeyArr
                                                  }
                                                goNs Nil acc = acc
                                                goNs (Cons (Tuple nsNm mNm) rest) acc =
                                                  let curSet = fromMaybe Set.empty (Map.lookup nsNm acc.nsMembers)
                                                  in if Set.member nsNm prevNss1 || Set.member mNm curSet then goNs rest acc
                                                     else case Map.lookup nsNm idx.cleanNsDecls of
                                                       Nothing -> goNs rest acc
                                                       Just mMap -> case Map.lookup mNm mMap of
                                                         Nothing -> goNs rest acc
                                                         Just stmts ->
                                                           let sr = refsInStmtListWith nmCfg stmts emptyRefs
                                                               nsMembers' = Map.insert nsNm (Set.insert mNm curSet) acc.nsMembers
                                                               q1 = case Map.lookup nsNm sr.qualified of
                                                                 Just (SubMembers sub) -> foldlWithIndex (\k q _ -> Cons (Tuple nsNm k) q) rest sub
                                                                 _ -> rest
                                                               stepR stR r =
                                                                 if Map.member r mMap then stR { q = Cons (Tuple nsNm r) stR.q }
                                                                 else if r == nsNm && not (Set.member nsNm sr.bare) then stR
                                                                 else if Names.member r idx.localIdIdx then stR { locs = Cons r stR.locs }
                                                                 else stR
                                                               exp = foldl stepR { q: q1, locs: acc.extraLocals } sr.roots
                                                           in goNs exp.q { nsMembers: nsMembers', extraLocals: exp.locs, refs: unionRefs acc.refs sr }
                                            in goNs nsMemberSeeds { nsMembers: prevNsMembers, extraLocals: localSeeds0, refs: globalRefs0 }
                                        localSeeds = nsMemClosed.extraLocals
                                        prevRefs1 =
                                          if List.null nsMemberSeeds || Set.isEmpty nsMemClosed.refs.roots then prevRefs0
                                          else prevRefs0 { roots = if Set.isEmpty prevRefs0.roots then nsMemClosed.refs.roots else Set.union prevRefs0.roots nsMemClosed.refs.roots }
                                        getVisST = do
                                          mbVis <- peekSlot st.visitedIdsArr nodeIdx
                                          case mbVis of
                                            Just vis -> pure vis
                                            Nothing -> do
                                              vis <- STA.unsafeThaw (A.replicate (A.length idx.localIdNames) false)
                                              when (not (Set.isEmpty prevLocals0)) do
                                                stForArray (Set.toUnfoldable prevLocals0 :: Array String) \nm ->
                                                  case Names.lookup nm idx.localIdIdx of
                                                    Just lid -> void (STA.poke lid true vis)
                                                    Nothing -> pure unit
                                              _ <- STA.poke nodeIdx (Just vis) st.visitedIdsArr
                                              pure vis
                                        getImpVisST =
                                          let nImps = A.length idx.importIdNames
                                          in if nImps == 0 then pure Nothing
                                             else do
                                               mbImp <- peekSlot st.visitedImpArr nodeIdx
                                               case mbImp of
                                                 Just imp -> pure (Just imp)
                                                 Nothing -> do
                                                   imp <- STA.unsafeThaw (A.replicate nImps 0)
                                                   _ <- STA.poke nodeIdx (Just imp) st.visitedImpArr
                                                   pure (Just imp)
                                        takeMatLocalsST = do
                                          mbVis <- takeSlot st.visitedIdsArr nodeIdx
                                          case mbVis of
                                            Nothing -> pure prevLocals0
                                            Just vis -> do
                                              accRef <- STRef.new prevLocals0
                                              ST.for 0 (A.length idx.localIdNames) \i -> do
                                                b <- peekBool vis i
                                                when b do
                                                  case A.index idx.localIdNames i of
                                                    Just nm -> void (STRef.modify (Set.insert nm) accRef)
                                                    Nothing -> pure unit
                                              STRef.read accRef
                                        takeMatImpRootsST baseRefs = do
                                          mbImp <- takeSlot st.visitedImpArr nodeIdx
                                          case mbImp of
                                            Nothing -> pure baseRefs
                                            Just imp -> do
                                              accRef <- STRef.new baseRefs.roots
                                              ST.for 0 (A.length idx.importIdNames) \i -> do
                                                v <- peekInt imp i
                                                when (v > 0) do
                                                  case A.index idx.importIdNames i of
                                                    Just nm -> void (STRef.modify (Set.insert nm) accRef)
                                                    Nothing -> pure unit
                                              rs <- STRef.read accRef
                                              pure (baseRefs { roots = rs })
                                    closedOut <-
                                      if List.null localSeeds then
                                        pure
                                          { newRefs: nsMemClosed.refs
                                          , newImpBare: []
                                          , newImpQual: []
                                          , entry: { locals: prevLocals0, nss: prevNss1, nsMembers: nsMemClosed.nsMembers, refs: prevRefs1, trackIdx: prevTrack, cleanPre: prevClean, hasGuardFlag: prevGuardFlag } }
                                      else if hasPre then
                                        case preScanArr of
                                          Just _ -> do
                                            let mbEnt = preScanAt nodeIdx
                                                refsPair = case mbEnt of
                                                  Just (PreScanEntry { extra: Just ext }) -> ext
                                                  _ -> { declRefsArr: idx.declRefsArr, nsRefsArr: idx.nsRefsArr }
                                                lazyGuards = activeGuards && case mbEnt of
                                                  Just (PreScanEntry ps) -> ps.hasGuard
                                                  Nothing -> false
                                            vis <- getVisST
                                            mbImpVis <- getImpVisST
                                            let preEnv = { localIdIdx: idx.localIdIdx, localIdNames: idx.localIdNames, localIsNs: idx.localIsNs, importIdIdx: idx.importIdIdx, importIdNames: idx.importIdNames, declRefsArr: refsPair.declRefsArr, nsRefsArr: refsPair.nsRefsArr, lazyStream: idx.lazyStream, declSpansArr: idx.declSpansArr, hasGuards: lazyGuards, minGuardLen: ambientInfo.minGuardLen, maxGuardLen: ambientInfo.maxGuardLen, guardIdx: ambientInfo.guardIdx, quotedGuardIdx: ambientInfo.quotedGuardIdx, umdDotRootIdx: ambientInfo.umdDotRootIdx }
                                            res <- closeLocalsFromPreST hasUmd ambientInfo.umdCombinedIdx preEnv vis mbImpVis prevNss1 prevRefs1 localSeeds
                                            pure
                                              { newRefs: unionRefs nsMemClosed.refs res.newRefs
                                              , newImpBare: res.newImpBare
                                              , newImpQual: res.newImpQual
                                              , entry: { locals: Set.empty, nss: res.nss, nsMembers: nsMemClosed.nsMembers, refs: res.refs, trackIdx: prevTrack, cleanPre: Just true, hasGuardFlag: Just lazyGuards } }
                                          Nothing ->
                                            let isLazy = isJust idx.lazyStream
                                                cleanFlag =
                                                  if isLazy then true
                                                  else case prevClean of
                                                    Just b -> b
                                                    Nothing ->
                                                      if not activeGuards then true
                                                      else not (mayContainAny ambientInfo.guardKeyArr key)
                                            in if cleanFlag then do
                                                 let lazyGuards = isLazy && activeGuards && mayContainAny ambientInfo.guardKeyArr key
                                                     effDeclRefs = if lazyGuards then [] else idx.declRefsArr
                                                 vis <- getVisST
                                                 mbImpVis <- getImpVisST
                                                 let preEnv = { localIdIdx: idx.localIdIdx, localIdNames: idx.localIdNames, localIsNs: idx.localIsNs, importIdIdx: idx.importIdIdx, importIdNames: idx.importIdNames, declRefsArr: effDeclRefs, nsRefsArr: idx.nsRefsArr, lazyStream: idx.lazyStream, declSpansArr: idx.declSpansArr, hasGuards: lazyGuards, minGuardLen: ambientInfo.minGuardLen, maxGuardLen: ambientInfo.maxGuardLen, guardIdx: ambientInfo.guardIdx, quotedGuardIdx: ambientInfo.quotedGuardIdx, umdDotRootIdx: ambientInfo.umdDotRootIdx }
                                                 res <- closeLocalsFromPreST hasUmd ambientInfo.umdCombinedIdx preEnv vis mbImpVis prevNss1 prevRefs1 localSeeds
                                                 pure
                                                   { newRefs: unionRefs nsMemClosed.refs res.newRefs
                                                   , newImpBare: res.newImpBare
                                                   , newImpQual: res.newImpQual
                                                   , entry: { locals: Set.empty, nss: res.nss, nsMembers: nsMemClosed.nsMembers, refs: res.refs, trackIdx: prevTrack, cleanPre: Just true, hasGuardFlag: prevGuardFlag } }
                                               else do
                                                 matLocals <- takeMatLocalsST
                                                 matRefs1 <- takeMatImpRootsST prevRefs1
                                                 let fileHasGuards = case prevGuardFlag of
                                                       Just b -> b && activeGuards
                                                       Nothing -> activeGuards && mayContainAny ambientInfo.guardKeyArr key
                                                     trackIdx = case prevTrack of
                                                       Just ti -> ti
                                                       Nothing -> indexFromNames (idx.localIdNames <> idx.importIdNames)
                                                     localCfg =
                                                       { track: TrackIndex trackIdx
                                                       , collectFree: true
                                                       , hasGuards: fileHasGuards
                                                       , minGuardLen: ambientInfo.minGuardLen
                                                       , maxGuardLen: ambientInfo.maxGuardLen
                                                       , guardIdx: ambientInfo.guardIdx
                                                       , guardArr: ambientInfo.guardKeyArr
                                                       }
                                                     res = closeLocalsFrom localCfg idx.localDecls idx.localNs matLocals prevNss1 matRefs1 localSeeds
                                                 pure
                                                   { newRefs: unionRefs nsMemClosed.refs res.newRefs
                                                   , newImpBare: []
                                                   , newImpQual: []
                                                   , entry: { locals: res.locals, nss: res.nss, nsMembers: nsMemClosed.nsMembers, refs: res.refs, trackIdx: Just trackIdx, cleanPre: Just false, hasGuardFlag: Just fileHasGuards } }
                                      else do
                                        matLocals <- takeMatLocalsST
                                        matRefs1 <- takeMatImpRootsST prevRefs1
                                        let fileHasGuards = case prevGuardFlag of
                                              Just b -> b && activeGuards
                                              Nothing -> case preScanArr of
                                                Just _ -> case preScanAt nodeIdx of
                                                  Just (PreScanEntry ps) -> activeGuards && ps.hasGuard
                                                  Nothing -> false
                                                Nothing -> activeGuards && mayContainAny ambientInfo.guardKeyArr key
                                            trackIdx = case prevTrack of
                                              Just ti -> ti
                                              Nothing -> indexFromNames (idx.localIdNames <> idx.importIdNames)
                                            localCfg =
                                              { track: TrackIndex trackIdx
                                              , collectFree: true
                                              , hasGuards: fileHasGuards
                                              , minGuardLen: ambientInfo.minGuardLen
                                              , maxGuardLen: ambientInfo.maxGuardLen
                                              , guardIdx: ambientInfo.guardIdx
                                              , guardArr: ambientInfo.guardKeyArr
                                              }
                                            res = closeLocalsFrom localCfg idx.localDecls idx.localNs matLocals prevNss1 matRefs1 localSeeds
                                        pure
                                          { newRefs: unionRefs nsMemClosed.refs res.newRefs
                                          , newImpBare: []
                                          , newImpQual: []
                                          , entry: { locals: res.locals, nss: res.nss, nsMembers: nsMemClosed.nsMembers, refs: res.refs, trackIdx: Just trackIdx, cleanPre: Just false, hasGuardFlag: Just fileHasGuards } }
                                    _ <- STA.poke nodeIdx (Just closedOut.entry) st.closedArr
                                    pure { newRefs: closedOut.newRefs, newImpBare: closedOut.newImpBare, newImpQual: closedOut.newImpQual }
                                let newRefs = closedRes.newRefs
                                when needGlobalSeed (triggerGuardsOnly st (Just nodeIdx) key)
                                triggerUmdForPruned st key newRefs
                                when (not (A.null closedRes.newImpBare)) do
                                  ST.for 0 (A.length closedRes.newImpBare) \i -> case A.index closedRes.newImpBare i of
                                    Nothing -> pure unit
                                    Just iid -> case A.index idx.importBindingsArr iid of
                                      Nothing -> pure unit
                                      Just bs -> ST.for 0 (A.length bs) \j -> case A.index bs j of
                                        Nothing -> pure unit
                                        Just b -> enqueueBindingIdxTop nodeIdxMap node.edges st AllMembers b
                                when (not (A.null closedRes.newImpQual)) do
                                  ST.for 0 (A.length closedRes.newImpQual) \i -> case A.index closedRes.newImpQual i of
                                    Nothing -> pure unit
                                    Just (Tuple iid qd) -> case A.index idx.importBindingsArr iid of
                                      Nothing -> pure unit
                                      Just bs -> ST.for 0 (A.length bs) \j -> case A.index bs j of
                                        Nothing -> pure unit
                                        Just b -> enqueueBindingIdxTop nodeIdxMap node.edges st qd b
                                let neededImportLocals =
                                      if Map.isEmpty importReexportMap then newRefs.roots
                                      else foldlWithIndex (\k s _ -> Set.insert k s) newRefs.roots importReexportMap
                                when (not (Set.isEmpty neededImportLocals) && not (Names.isEmpty idx.importIdIdx)) do
                                  let impLocalsArr = (Set.toUnfoldable neededImportLocals :: Array String)
                                  ST.for 0 (A.length impLocalsArr) \i -> case A.index impLocalsArr i of
                                    Nothing -> pure unit
                                    Just nm -> case Names.lookup nm idx.importIdIdx >>= A.index idx.importBindingsArr of
                                      Nothing -> pure unit
                                      Just bs -> ST.for 0 (A.length bs) \j -> case A.index bs j of
                                        Nothing -> pure unit
                                        Just b -> do
                                          let reexpDem = Map.lookup b.local importReexportMap
                                              localBare = Set.member b.local newRefs.bare
                                              localQual = Map.lookup b.local newRefs.qualified
                                              combinedMd = case reexpDem, localBare, localQual of
                                                Just AllMembers, _, _ -> AllMembers
                                                _, true, _ -> AllMembers
                                                Just r, false, Just qd -> mergeMember r qd
                                                Just r, false, Nothing -> r
                                                Nothing, false, Just qd -> qd
                                                _, _, _ -> AllMembers
                                          enqueueBindingIdxTop nodeIdxMap node.edges st combinedMd b
                                let matched0 = not (List.null localSeeds0) || not (List.null nsMemberSeeds) || not (Map.isEmpty importReexportMap)
                                matched <-
                                  if A.null idx.forwardEdgeIndices then pure matched0
                                  else do
                                    let freshNoDefault = if hasDefault then Map.delete "default" freshMap else freshMap
                                        stepNonStar accF ei = case A.index node.edges ei of
                                          Nothing -> accF
                                          Just e -> case Map.lookup e.depAt idx.clauseByFrom of
                                            Nothing -> accF
                                            Just specs ->
                                              let hits = A.mapMaybe (\s -> map (\md -> { s, md }) (Map.lookup s.local freshMap)) specs
                                              in if A.null hits then accF
                                                 else
                                                   let expandOne stM h
                                                         | h.s.source == "=" = Nothing
                                                         | h.s.source == "*" = case h.md of
                                                             AllMembers -> Nothing
                                                             SubMembers m -> Just (mergeDemandMap stM m)
                                                         | otherwise = Just (Map.insertWith mergeMember h.s.source h.md stM)
                                                       dem = case foldl (\mb h -> mb >>= (\m -> expandOne m h)) (Just Map.empty) hits of
                                                         Nothing -> NeedAll
                                                         Just dm -> NeedMap dm
                                                   in { ops: Cons { target: e.target, spec: e.spec, demand: dem, fromStar: false } accF.ops, matched: true }
                                    if A.length idx.forwardEdgeIndices >= 8 then do
                                      mbSbi <- peekSlot st.starIndexArr nodeIdx
                                      sbi <- case mbSbi of
                                        Just cachedSbi -> pure cachedSbi
                                        Nothing -> do
                                          builtSbi <- buildStarBarrelIndexST starExpCacheArr node idx
                                          _ <- STA.poke nodeIdx (Just builtSbi) st.starIndexArr
                                          pure builtSbi
                                      let hasFreshNoDef = not (Map.isEmpty freshNoDefault)
                                          acc1 =
                                            if not hasFreshNoDef || Names.isEmpty sbi.byExport then { ops: Nil, matched: matched0 }
                                            else
                                              let perEdge = foldlWithIndex (\nm accM md -> case Names.lookup nm sbi.byExport of
                                                    Nothing -> accM
                                                    Just eis -> foldl (\m ei -> Map.alter (Just <<< case _ of
                                                      Nothing -> Map.singleton nm md
                                                      Just curM -> Map.insert nm md curM) ei m) accM eis) Map.empty freshNoDefault
                                              in foldlWithIndex (\ei accF starMap -> case A.index node.edges ei of
                                                   Just e -> { ops: Cons { target: e.target, spec: e.spec, demand: NeedMap starMap, fromStar: true } accF.ops, matched: true }
                                                   Nothing -> accF) { ops: Nil, matched: matched0 } perEdge
                                          acc2 =
                                            if not hasFreshNoDef || A.null sbi.unknownStars then acc1
                                            else foldl (\accF ei -> case A.index node.edges ei of
                                              Just e -> { ops: Cons { target: e.target, spec: e.spec, demand: NeedMap freshNoDefault, fromStar: true } accF.ops, matched: true }
                                              Nothing -> accF) acc1 sbi.unknownStars
                                          acc3 = if A.null sbi.nonStarFwd then acc2 else foldl stepNonStar acc2 sbi.nonStarFwd
                                      flushEnqueues st acc3.ops
                                      pure acc3.matched
                                    else do
                                      let nFwd = A.length idx.forwardEdgeIndices
                                          goSmall i acc
                                            | i >= nFwd = pure acc
                                            | otherwise = case A.index idx.forwardEdgeIndices i >>= A.index node.edges of
                                                Nothing -> goSmall (i + 1) acc
                                                Just e
                                                  | e.star -> do
                                                      starMap <- filterStarTargetST starExpCacheArr e.targetIdx e.target freshNoDefault
                                                      if Map.isEmpty starMap then goSmall (i + 1) acc
                                                      else goSmall (i + 1) { ops: Cons { target: e.target, spec: e.spec, demand: NeedMap starMap, fromStar: true } acc.ops, matched: true }
                                                  | otherwise -> goSmall (i + 1) (stepNonStar acc (fromMaybe 0 (A.index idx.forwardEdgeIndices i)))
                                      accF <- goSmall 0 { ops: Nil, matched: matched0 }
                                      flushEnqueues st accF.ops
                                      pure accF.matched
                                when (not fromStar || matched) (void (STA.poke nodeIdx true st.activeArr))

  buildAmbientPlansWith allAmbFiles activeSet blockStates triggeredGuardedBlocks ambGlobalFull =
    foldlWithIndex addFile Map.empty allAmbFiles
    where
    addFile key acc info
      | not (Set.member key activeSet) = acc
      | otherwise =
          let isGlobalPrunedFile = info.canPruneGlobals && not (Set.member key ambGlobalFull)
              addBlk m blk =
                let bk = blockKey key blk.blockAt
                    addGuarded deps0 =
                      if Set.member bk triggeredGuardedBlocks && not (A.null blk.guardedEdges)
                      then Set.union deps0 (Set.fromFoldable (map _.depAt blk.guardedEdges))
                      else deps0
                in if isGlobalPrunedFile then
                     case Map.lookup bk blockStates of
                       Just bst | bst.full -> m
                       Just bst ->
                         let isFwd = case blk.forwardAssign of
                               Just _ -> true
                               Nothing -> false
                             plan =
                               { skipBlock: false
                               , explicit: blk.explicit
                               , neededLocals: bst.locals
                               , neededNamespaces: bst.namespaces
                               , neededNsMembers: bst.nsMembers
                               , neededGlobalDecls: if blk.hasGlobal then Just bst.globals else Nothing
                               , neededGlobalNs: Set.union bst.globalFullNs bst.globalUnprunable
                               , neededGlobalNsMembers: bst.globalNsMembers
                               , neededDeps: addGuarded bst.deps
                               , neededSpecAts: bst.specAts
                               , wantedExports: Map.keys bst.wanted
                               , filterExports: not isFwd
                               }
                         in Map.insert blk.blockAt plan m
                       Nothing ->
                         let plan =
                               { skipBlock: true
                               , explicit: blk.explicit
                               , neededLocals: Set.empty
                               , neededNamespaces: Set.empty
                               , neededNsMembers: Map.empty
                               , neededGlobalDecls: Just Set.empty
                               , neededGlobalNs: Set.empty
                               , neededGlobalNsMembers: Map.empty
                               , neededDeps: Set.empty
                               , neededSpecAts: Map.empty
                               , wantedExports: Set.empty
                               , filterExports: true
                               }
                         in Map.insert blk.blockAt plan m
                   else case Map.lookup bk blockStates of
                     Just bst | bst.full -> m
                     Just bst ->
                       let isFwd = case blk.forwardAssign of
                             Just _ -> true
                             Nothing -> false
                           baseLoc = if info.canPruneGlobals then Set.union bst.locals blk.basePlan.neededLocals else bst.locals
                           baseNs = if info.canPruneGlobals then Set.union bst.namespaces blk.basePlan.neededNamespaces else bst.namespaces
                           baseDeps = if info.canPruneGlobals then Set.union bst.deps blk.basePlan.neededDeps else bst.deps
                           plan =
                             { skipBlock: false
                             , explicit: blk.explicit
                             , neededLocals: baseLoc
                             , neededNamespaces: baseNs
                             , neededNsMembers: bst.nsMembers
                             , neededGlobalDecls: Nothing
                             , neededGlobalNs: Set.empty
                             , neededGlobalNsMembers: Map.empty
                             , neededDeps: addGuarded baseDeps
                             , neededSpecAts: bst.specAts
                             , wantedExports: Map.keys bst.wanted
                             , filterExports: not isFwd
                             }
                       in Map.insert blk.blockAt plan m
                     Nothing ->
                       let plan = blk.basePlan { neededDeps = addGuarded blk.basePlan.neededDeps }
                       in Map.insert blk.blockAt plan m
              blks = foldl addBlk Map.empty info.blocks
          in if Map.isEmpty blks then acc else Map.insert key blks acc
