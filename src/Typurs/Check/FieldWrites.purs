module Typurs.Check.FieldWrites (collect, infer, Writes, Entry, Source) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.CodeUnits as CU
import Typurs.Check.Defaults (defaulted)
import Typurs.Check.Scope (Context, bind)
import Typurs.Check.Types (inferred, optional, union, unquote, widen)
import Typurs.Syntax (ClassDecl, ClassMember, Expr(..), Stmt(..), Type(..))

-- Keep the reaching assignments, not every intermediate value written
-- to the field. A constructor return contributes a path but a throw does
-- not. Locals are scoped to the block containing the assignment.
type Source = { env :: Context, value :: Expr }
type Entry = { partial :: Boolean, sources :: Map.Map Int Source, elements :: Map.Map Int Source }
type Writes = Map.Map Int Entry
type Flow = { current :: Maybe Writes, returned :: Maybe Writes, env :: Context }

merge :: Maybe Writes -> Maybe Writes -> Maybe Writes
merge Nothing b = b
merge a Nothing = a
merge (Just a) (Just b) =
  let join at x = case Map.lookup at a, Map.lookup at b of
        Just l, Just r -> Just { partial: l.partial || r.partial, sources: Map.union l.sources r.sources
                               , elements: Map.union l.elements r.elements }
        _, _ -> Just (x { partial = true })
  in Just (Map.mapMaybeWithKey join (Map.union a b))

empty :: Source -> Boolean
empty { value: ArrayLit _ [] } = true
empty _ = false

collect :: (Context -> Expr -> Type) -> (ClassMember -> Context) ->
  ClassDecl -> Maybe ClassMember -> Array Stmt -> Writes
collect evaluate context cls ctor body
  | A.null body && A.null cls.staticBlocks = Map.empty
  | otherwise =
      let candidates = A.filter eligible cls.members
          run static env stmts =
            let fields = foldl (add static) Map.empty candidates
                start = { env, current: Just Map.empty, returned: Nothing }
                end = foldl (step fields) start stmts
            in fromMaybe Map.empty (merge end.current end.returned)
          instanceWrites = case ctor of
            Just m@{ty: TFunction _ ps _} | A.any (not <<< _.isStatic) candidates ->
              let param local p = bind local p.at "parameter" p.name (optional (p.optional && not (defaulted p)) p.ty) true
              in run false (foldl param (context m) ps) body
            _ -> Map.empty
          staticWrites = case A.find _.isStatic candidates of
            Just m -> foldl (\writes block -> Map.union writes (run true (context m) block.body)) Map.empty cls.staticBlocks
            _ -> Map.empty
      in Map.union instanceWrites staticWrites
  where
  eligible m = not m.method && m.parameter < 0 && inferred m.ty && inferred m.indexKey && case m.value of
    Missing _ -> true
    _ -> false
  key private name = (if private then "private:" else "public:") <> name
  add static fields m
    | m.isStatic == static = Map.insert (key (m.access == "private-id") m.name) m.at fields
    | otherwise = fields
  target = case _ of
    Member _ (Identifier _ "this") name -> Just (key (CU.take 1 name == "#") name)
    Index _ (Identifier _ "this") (Literal _ raw TString) -> Just (key false (unquote raw))
    Index _ (Identifier _ "this") (Literal _ raw TNumber) -> Just (key false raw)
    _ -> Nothing
  step :: Map.Map String Int -> Flow -> Stmt -> Flow
  step fields state stmt = case state.current of
    Nothing -> state
    Just current ->
      let block stmts = (foldl (step fields) state stmts) { env = state.env }
          branches a b = state { current = merge a.current b.current, returned = merge a.returned b.returned }
          -- Only a fresh [] accumulates element types. A whole-field
          -- assignment discards that evidence, even for another array.
          append at lhs items = case target lhs >>= flip Map.lookup fields of
            Just pos | Just entry <- Map.lookup pos current
              , not (A.null items) && A.all empty (A.fromFoldable (Map.values entry.sources)) ->
                let part = { env: state.env, value: ArrayLit at items }
                    next = entry { elements = Map.insert at part entry.elements }
                in state { current = Just (Map.insert pos next current) }
            _ -> state
      in case stmt of
        Var at kind name ty value ->
          let local = if inferred ty then evaluate state.env value else ty
          in state { env = bind state.env at kind name local true }
        Expression (Binary at _ "=" lhs value) | Just pos <- target lhs >>= flip Map.lookup fields ->
          let sources = Map.singleton at { env: state.env, value }
          in state { current = Just (Map.insert pos { partial: false, sources, elements: Map.empty } current) }
        Expression (Call at (Member _ lhs op) _ items) | op == "push" || op == "unshift" -> append at lhs items
        Expression (Binary at _ "=" (Index _ lhs (Literal _ _ TNumber)) item) -> append at lhs [item]
        Block stmts -> block stmts
        If { expr: Literal _ "true" TBoolean } yes _ -> block yes
        If { expr: Literal _ "false" TBoolean } _ no -> block no
        If _ yes no -> branches (block yes) (block no)
        Loop _ _ _ stmts -> branches state (block stmts)
        Return _ _ -> state { current = Nothing, returned = merge state.current state.returned }
        Throw _ -> state { current = Nothing }
        _ -> state

infer :: (Context -> Expr -> Type) -> Writes -> ClassMember -> Type
infer evaluate writes m = case Map.lookup m.at writes of
  Nothing -> TInfer
  Just entry ->
    let value source = case source.value of
          Literal _ _ base -> base
          Identifier at "this" | not m.isStatic -> TNamed at "this" []
          ArrayLit _ [] -> TArray TInfer
          expr@(Conditional _ _ _ _) -> case evaluate source.env expr of
            TUnion choices -> union (map widen choices)
            ty -> widen ty
          expr@(Unary _ _ _) -> widen (evaluate source.env expr)
          expr -> evaluate source.env expr
        sources = A.fromFoldable (Map.values entry.sources)
        elements source = case value source of
          TArray t -> t
          _ -> TInfer
        types = map value sources
        nullish = case _ of
          TNull -> true
          TUndefined -> true
          TUnion parts -> A.all nullish parts
          _ -> false
    in if A.any empty sources then
         if A.all empty sources && not (Map.isEmpty entry.elements) then
           optional entry.partial (TArray (union (map elements (A.fromFoldable (Map.values entry.elements)))))
         else TArray TInfer
       else if A.all nullish types then TInfer else optional entry.partial (union types)
