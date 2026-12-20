module Typurs.StubPhase
  ( readsPhaseBShared
  , isPureIndependentDecl
  ) where

import Prelude
import Prim hiding (Type)
import Data.Array as A
import Data.Foldable (any)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String.CodeUnits as CU
import Typurs.Demand as Demand
import Typurs.NameIndex as Names
import Typurs.Parser.Cursor (History, Namespace(..))
import Typurs.Syntax (ClassMember, Expr(..), Stmt(..), Type(..))

rootIdent :: String -> String
rootIdent nm = case CU.indexOf (Pattern ".") nm of
  Just dot -> CU.take dot nm
  Nothing -> nm

hasQueryKey :: Set.Set String -> ClassMember -> Boolean
hasQueryKey phaseBImports m = case m.computed of
  TQuery _ nm _ -> Set.member (rootIdent nm) phaseBImports
  _ -> false

hasAnyQueryKey :: ClassMember -> Boolean
hasAnyQueryKey m = case m.computed of
  TQuery _ _ _ -> true
  _ -> false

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

-- True if binding this external declaration file under skipLibCheck
-- (Declarations pass) cannot observe global `shared` or `ambient` entries
-- contributed by sibling global declaration files (e.g. pure `lib.*.d.ts` /
-- `@types` interfaces, types, ambient vars, passive `declare global` /
-- `declare module` blocks without named namespaces, class heritage, typeof
-- queries, or namespace-merged functions).
isPureIndependentDecl :: Map.Map String String -> Maybe Demand.ModulePlan -> Array Stmt -> History -> Boolean
isPureIndependentDecl scriptsMembers mbPlan stmts h =
  List.null h.cold.globals
    && Set.isEmpty h.cold.queries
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
