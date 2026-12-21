module Typurs.StubPhase
  ( PotentialGlobals
  , emptyPotentialGlobals
  , indexPotentialGlobals
  , collectPotentialGlobals
  , isPhaseAIndependent
  , isLazyPhaseAIndependent
  , readsPhaseBShared
  , lazyReadsPhaseBShared
  , isPureIndependentDecl
  ) where

import Prelude
import Prim hiding (Type)
import Data.Array as A
import Data.Foldable (all, any)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String.CodeUnits as CU
import Typurs.Ambient as Ambient
import Typurs.Demand as Demand
import Typurs.NameIndex as Names
import Typurs.Parser.Cursor (History, Namespace(..), history)
import Typurs.Parser.DeclIndex (DeclIndex, keptSpansFor)
import Typurs.Pattern as Pattern
import Typurs.Scanner as S
import Typurs.Syntax (ClassMember, Expr(..), Stmt(..), Type(..))

type PotentialGlobals =
  { values :: Set.Set String
  , types :: Set.Set String
  , namespaces :: Set.Set String
  , valuesIdx :: Names.Index Unit
  , typesIdx :: Names.Index Unit
  , namespacesIdx :: Names.Index Unit
  , umd :: Array String
  }

emptyPotentialGlobals :: PotentialGlobals
emptyPotentialGlobals =
  let emptyIdx = Names.fromKeys []
  in { values: Set.empty, types: Set.empty, namespaces: Set.empty
     , valuesIdx: emptyIdx, typesIdx: emptyIdx, namespacesIdx: emptyIdx
     , umd: [] }

indexPotentialGlobals :: PotentialGlobals -> PotentialGlobals
indexPotentialGlobals pg = pg
  { valuesIdx = Names.fromKeys (Set.toUnfoldable pg.values :: Array String)
  , typesIdx = Names.fromKeys (Set.toUnfoldable pg.types :: Array String)
  , namespacesIdx = Names.fromKeys (Set.toUnfoldable pg.namespaces :: Array String)
  }

rootIdent :: String -> String
rootIdent nm = case CU.indexOf (Pattern ".") nm of
  Just dot -> CU.take dot nm
  Nothing -> nm

collectPotentialGlobals :: Array { isScript :: Boolean, umdNames :: Array String, statements :: Array Stmt, namespaces :: List.List Namespace } -> PotentialGlobals
collectPotentialGlobals contribs =
  let addStmt acc = case _ of
        Alias _ nm _ _ _ -> acc { types = Set.insert nm acc.types }
        Var _ _ nm _ _ -> acc { values = Set.insert nm acc.values }
        Function _ nm _ _ _ _ _ -> acc { values = Set.insert nm acc.values }
        Class cls -> acc { types = Set.insert cls.name acc.types, values = Set.insert cls.name acc.values }
        Destructure _ pat _ _ -> A.foldl (\a b -> a { values = Set.insert b.name a.values }) acc (Pattern.bindings pat)
        _ -> acc
      addSpaces isGlobal acc = case _ of
        List.Nil -> acc
        List.Cons (Namespace ns) rest ->
          let acc1
                | ns.name == "@global" = addSpaces true (A.foldl addStmt acc ns.body) ns.children
                | CU.take 8 ns.name == "@module#" = addSpaces false acc ns.children
                | isGlobal =
                    let r = rootIdent ns.name
                    in acc
                         { namespaces = Set.insert r (Set.insert ns.name acc.namespaces)
                         , values = Set.insert r acc.values
                         , types = Set.insert r acc.types
                         }
                | otherwise = acc
          in addSpaces isGlobal acc1 rest
      addContrib acc c =
        let acc0 = A.foldl (\a u -> a
              { values = Set.insert u a.values
              , types = Set.insert u a.types
              , namespaces = Set.insert u a.namespaces
              , umd = A.snoc a.umd u }) acc c.umdNames
            acc1 = if c.isScript then A.foldl addStmt acc0 c.statements else acc0
        in addSpaces c.isScript acc1 c.namespaces
  in A.foldl addContrib emptyPotentialGlobals contribs

hasQueryKey :: Set.Set String -> ClassMember -> Boolean
hasQueryKey phaseBImports m = case m.computed of
  TQuery _ nm _ -> Set.member (rootIdent nm) phaseBImports
  _ -> false

hasAnyQueryKey :: ClassMember -> Boolean
hasAnyQueryKey m = case m.computed of
  TQuery _ _ _ -> true
  _ -> false

isPhaseAQuery :: PotentialGlobals -> String -> Boolean
isPhaseAQuery pg q =
  CU.take 7 q == "import(" || Names.member (rootIdent q) pg.valuesIdx

prunedStatements :: Maybe Demand.ModulePlan -> Array Stmt -> Array Stmt
prunedStatements mbPlan stmts = case mbPlan of
  Just pl | pl.filterBody ->
    A.filter (\st -> case Demand.stmtDeclName st of
      Just nm -> Set.member nm pl.neededLocals
      Nothing -> case st of
        Expression (Unary _ "default" (Identifier _ _)) -> Set.member "default" pl.wantedExports
        _ -> false) stmts
  _ -> stmts

keptEdgeSpecs :: Maybe Demand.ModulePlan -> Demand.EdgeInfo -> Maybe (Array { at :: Int, source :: String, local :: String })
keptEdgeSpecs mbPlan e = case mbPlan of
  Nothing -> Just e.names
  Just pl ->
    if not (Set.member e.depAt pl.neededDeps) then Nothing
    else case Map.lookup e.depAt pl.neededSpecAts of
      Just allowed ->
        let kept = A.filter (\sp -> sp.source == "*" || sp.source == "=" || Set.member sp.at allowed) e.names
        in if A.null kept then Nothing else Just kept
      Nothing -> Just e.names

cleanDeclStmt :: Set.Set String -> Stmt -> Boolean
cleanDeclStmt phaseBImports = case _ of
  Alias _ _ _ _ _ -> true
  Function _ _ _ _ _ _ _ -> true
  Var _ _ _ _ (Missing _) -> true
  Class cls ->
    cls.ambient && isNothing cls.baseExpression && not (A.any (hasQueryKey phaseBImports) cls.members) && case cls.parent of
      TInfer -> true
      TNamed _ pName _ -> not (Set.member (rootIdent pName) phaseBImports)
      _ -> false
  _ -> false

phaseBImportedLocals :: Names.Index Unit -> Maybe Demand.ModulePlan -> Array Demand.EdgeInfo -> Set.Set String
phaseBImportedLocals pendingIdx mbPlan edges = A.foldl addEdge Set.empty edges
  where
  addEdge s e
    | e.bare || e.forward = s
    | otherwise = case e.target of
        Just depKey | Names.member depKey pendingIdx -> case keptEdgeSpecs mbPlan e of
          Just specs -> A.foldl (\s2 sp -> Set.insert sp.local s2) s specs
          Nothing -> s
        _ -> s

-- True if binding this declaration file under skipLibCheck (Declarations pass)
-- may inspect Phase B definitions in `cache.shared` or emit non-module state.
readsPhaseBShared :: Names.Index Unit -> Maybe Demand.ModulePlan -> Array Demand.EdgeInfo -> Array Stmt -> History -> Boolean
readsPhaseBShared pendingIdx mbPlan edges stmts h =
  not (List.null h.namespaces)
    || not (List.null h.cold.globals)
    || any (\c -> c.from == -3 || c.from == -4) h.clauses
    || not (A.all (cleanDeclStmt (phaseBImportedLocals pendingIdx mbPlan edges)) (prunedStatements mbPlan stmts))

-- True if binding this non-contributor external declaration file under
-- skipLibCheck (Declarations pass) cannot observe any output contributed
-- by Phase A (ambient modules, global scripts, global augmentations, or UMD).
-- Such files can be bound concurrently with Phase A and merged safely.
isPhaseAIndependent :: PotentialGlobals -> Array String -> Maybe Demand.ModulePlan -> Array Demand.EdgeInfo -> S.Stream -> Array Stmt -> History -> Boolean
isPhaseAIndependent pg needles mbPlan edges s stmts h =
  List.null h.cold.meta
    && List.null h.cold.globals
    && not (any (\d -> d.code == 1147) h.cold.issues)
    && not (S.hasEscaped s)
    && all (not <<< isPhaseAQuery pg) h.cold.queries
    && noAmbientEdge
    && List.null spaces.external
    && clausesSafe
    && A.all (stmtSafe localDecls) keptBody
    && spacesSafe keptSpaces
    && not (S.containsAny s needles)
  where
  edgeNeeded e = case mbPlan of
    Nothing -> true
    Just pl -> Set.member e.depAt pl.neededDeps
  noAmbientEdge = A.all (\e -> not (edgeNeeded e) || not (isNothing e.target)) edges
  importedLocals = A.foldl (\acc e ->
    if e.bare || e.forward || isNothing e.target then acc
    else case keptEdgeSpecs mbPlan e of
      Just specs -> A.foldl (\s2 sp -> Set.insert sp.local s2) acc specs
      Nothing -> acc) Set.empty edges
  keptBody = prunedStatements mbPlan stmts
  spaces = Ambient.blocks h.namespaces
  keptSpaces = case mbPlan of
    Just pl | pl.filterBody ->
      List.filter (\(Namespace ns) -> Set.member ns.name pl.neededNamespaces || Map.member ns.name pl.neededNsMembers) spaces.local
    _ -> spaces.local
  localDecls =
    let s0 = A.foldl (\acc st -> case Demand.stmtDeclName st of
          Just nm -> Set.insert nm acc
          Nothing -> acc) Set.empty keptBody
    in List.foldl (\acc (Namespace ns) -> Set.insert (rootIdent ns.name) acc) s0 keptSpaces
  inScope locals nm = Set.member nm locals || Set.member nm importedLocals
  clausesSafe = all (\c ->
    if c.from == -2 || c.from == -3 || c.from == -4 then
      A.all (\sp -> inScope localDecls (rootIdent sp.source)) c.names
    else true) h.clauses
  queryMemberSafe locals m = case m.computed of
    TQuery _ q _ ->
      let r = rootIdent q
      in CU.take 7 q /= "import(" && (inScope locals r || not (Names.member r pg.valuesIdx || Names.member r pg.typesIdx))
    _ -> true
  stmtSafe locals = case _ of
    Block [] -> true
    Alias _ _ _ _ _ -> true
    Function _ nm _ _ _ _ [] -> not (Names.member nm pg.namespacesIdx)
    Var _ _ nm _ (Missing _) -> not (Names.member nm pg.namespacesIdx)
    Var _ _ nm _ (Literal _ _ _) -> not (Names.member nm pg.namespacesIdx)
    Class cls ->
      cls.ambient
        && isNothing cls.baseExpression
        && not (Names.member cls.name pg.namespacesIdx)
        && A.all (queryMemberSafe locals) cls.members
        && case cls.parent of
             TInfer -> true
             TNamed _ pName _ ->
               let r = rootIdent pName
               in inScope locals r || not (Names.member r pg.valuesIdx || Names.member r pg.typesIdx)
             _ -> false
    ImportAlias item ->
      inScope locals item.root && not (Names.member item.root pg.namespacesIdx || Names.member item.root pg.valuesIdx || Names.member item.root pg.typesIdx)
    _ -> false
  spacesSafe = case _ of
    List.Nil -> true
    List.Cons (Namespace ns) rest ->
      let r = rootIdent ns.name
          inner = A.foldl (\acc st -> case Demand.stmtDeclName st of
            Just nm -> Set.insert nm acc
            Nothing -> acc) localDecls ns.body
          nsClausesSafe = all (\c ->
            if c.from == -3 || c.from == -4 then
              A.all (\sp -> inScope inner (rootIdent sp.source)) c.names
            else true) ns.clauses
      in not (Names.member r pg.namespacesIdx || Names.member r pg.valuesIdx || Names.member r pg.typesIdx)
           && nsClausesSafe
           && A.all (stmtSafe inner) ns.body
           && spacesSafe ns.children
           && spacesSafe rest

-- Conservative check for lazily indexed `.d.ts` files without full AST parsing.
lazyReadsPhaseBShared :: Maybe Demand.ModulePlan -> DeclIndex -> Boolean
lazyReadsPhaseBShared mbPlan idx =
  let kept = case mbPlan of
        Just pl | pl.filterBody -> keptSpansFor pl idx.decls
        _ -> idx.decls
  in A.any (\d -> d.isNamespace || d.isClass) kept

-- Conservative Phase A independence check for lazily indexed `.d.ts` files.
-- Scans only the declaration spans retained by `Demand` instead of the whole file.
isLazyPhaseAIndependent :: PotentialGlobals -> Names.Index Unit -> Maybe Demand.ModulePlan -> Array Demand.EdgeInfo -> S.Stream -> DeclIndex -> Boolean
isLazyPhaseAIndependent pg needleIdx mbPlan edges s idx =
  headerSafe
    && noAmbientEdge
    && clausesSafe
    && A.all spanSafe keptSpans
  where
  h = history idx.headerCursor
  edgeNeeded e = case mbPlan of
    Nothing -> true
    Just pl -> Set.member e.depAt pl.neededDeps
  noAmbientEdge = A.all (\e -> not (edgeNeeded e) || not (isNothing e.target)) edges
  importedLocals = A.foldl (\acc e ->
    if e.bare || e.forward || isNothing e.target then acc
    else case keptEdgeSpecs mbPlan e of
      Just specs -> A.foldl (\s2 sp -> Set.insert sp.local s2) acc specs
      Nothing -> acc) Set.empty edges
  keptSpans = case mbPlan of
    Just pl | pl.filterBody -> keptSpansFor pl idx.decls
    _ -> idx.decls
  localDecls = A.foldl (\acc d -> Set.insert (rootIdent d.name) acc) Set.empty keptSpans
  inScope nm = Set.member nm localDecls || Set.member nm importedLocals
  headerSafe = A.all (\st -> case st of
    Block [] -> true
    Expression (Unary _ "default" (Identifier _ _)) -> true
    _ -> false) idx.headerStmts
  clausesSafe = all (\c ->
    if c.from == -2 || c.from == -3 || c.from == -4 then
      A.all (\sp -> inScope (rootIdent sp.source)) c.names
    else true) h.clauses
  spanTokensSafe isCls isNs lo hi = go lo (if isCls then 0 else -1) 0
    where
    -- headerState: 0 = before class body `{` (tracking `angles`), -1 = inside body or non-class
    go t hState angles
      | t >= hi = true
      | otherwise =
          let tag = S.tokenTag s t
          in if tag == 1 || tag == 10 then
               let w = S.tokenText s t
               in if Names.member w needleIdx then false
                  else if w == "typeof" then
                    if t + 1 < hi && (S.tokenTag s (t + 1) == 1 || S.tokenTag s (t + 1) == 10) then
                      let target = S.tokenText s (t + 1)
                      in if isPhaseAQuery pg target then false
                         else go (t + 2) hState angles
                    else false
                  else if w == "import" && t + 1 < hi && S.tokenTag s (t + 1) == 6 && S.unitAt s (S.start s (t + 1)) == '(' then false
                  else if isNs && w == "class" then
                    go (t + 1) 0 0
                  else if hState == 0 && angles == 0 && w == "extends" then
                    if t + 1 < hi && (S.tokenTag s (t + 1) == 1 || S.tokenTag s (t + 1) == 10) then
                      let base = S.tokenText s (t + 1)
                      in if inScope base || not (Names.member base pg.valuesIdx || Names.member base pg.typesIdx) then
                           go (t + 2) hState angles
                         else false
                    else false
                  else go (t + 1) hState angles
             else if hState == 0 && tag == 6 && S.end s t - S.start s t == 1 then
               case S.unitAt s (S.start s t) of
                 '<' -> go (t + 1) 0 (angles + 1)
                 '>' | angles > 0 -> go (t + 1) 0 (angles - 1)
                 '{' | angles == 0 -> go (t + 1) (-1) 0
                 _ -> go (t + 1) hState angles
             else go (t + 1) hState angles
  spanSafe d =
    not (Names.member d.name pg.namespacesIdx)
      && (not d.isNamespace || not (Names.member d.name pg.valuesIdx || Names.member d.name pg.typesIdx))
      && spanTokensSafe d.isClass d.isNamespace d.lo d.hi

-- True if binding this external declaration file under skipLibCheck
-- (Declarations pass) cannot observe global `shared` or `ambient` entries
-- contributed by sibling global declaration files (e.g. pure `lib.*.d.ts` /
-- `@types` interfaces, types, ambient vars, passive `declare global` /
-- `declare module` blocks without named namespaces, class heritage, typeof
-- queries targeting sibling globals, or namespace-merged functions).
isPureIndependentDecl :: PotentialGlobals -> Map.Map String String -> Maybe Demand.ModulePlan -> Array Stmt -> History -> Boolean
isPureIndependentDecl pg scriptsMembers mbPlan stmts h =
  List.null h.cold.globals
    && all (not <<< isPhaseAQuery pg) h.cold.queries
    && not (any (\c -> c.from == -3 || c.from == -4) h.clauses)
    && A.all isPureStmt (prunedStatements mbPlan stmts)
    && isPureSpaces h.namespaces
  where
  isPureSpaces = case _ of
    List.Nil -> true
    List.Cons (Namespace n) rest ->
      (n.name == "@global" || CU.take 8 n.name == "@module#")
        && not (any (\c -> c.from == -3 || c.from == -4) n.clauses)
        && A.all isPureStmt n.body
        && isPureSpaces n.children
        && isPureSpaces rest
  isPureStmt = case _ of
    Block [] -> true
    Alias _ _ _ _ _ -> true
    Var _ _ _ _ (Missing _) -> true
    Function _ name _ _ _ _ [] -> not (Map.member name scriptsMembers)
    Class cls ->
      cls.ambient
        && isNothing cls.baseExpression
        && not (A.any hasAnyQueryKey cls.members)
        && case cls.parent of
             TInfer -> true
             _ -> false
    _ -> false
