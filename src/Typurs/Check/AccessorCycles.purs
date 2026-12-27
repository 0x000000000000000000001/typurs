module Typurs.Check.AccessorCycles (object, classMembers) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl, foldr)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Typurs.Check.Bindings (memberKey)
import Typurs.Check.Scope (findValue, Context)
import Typurs.Check.Types (diagnostic, inferred, unquote)
import Typurs.Syntax (isUpdate, ClassMember, Diagnostic, Expr(..), Property, Stmt(..), Type(..))

-- An inferred getter depends on reads in its return expressions. An
-- inferred method depends on the corresponding calls. Returning a method
-- or creating an arrow function alone does not demand its return type.
type Member = { at :: Int, name :: String, key :: String, depth :: Int, writable :: Boolean, value :: Expr, lexical :: Boolean }
type Problems = Map.Map Int Diagnostic
type Reads = Map.Map Int { to :: Member, via :: Problems }
data Local = Receiver | LocalValue Boolean Reads | Shadow
type Scope = Map.Map String Local

returnError :: Int -> String -> Diagnostic
returnError at name =
  let suffix = " implicitly has return type 'any' because it does not have a return type annotation and is referenced directly or indirectly in one of its return expressions."
  in if name == "" then diagnostic at 7024 ("Function" <> suffix)
     else diagnostic at 7023 ("'" <> name <> "'" <> suffix)

merge :: Reads -> Reads -> Reads
merge = Map.unionWith (\x y -> x { via = Map.union x.via y.via })

via :: Diagnostic -> Reads -> Reads
via issue = map (\e -> e { via = Map.insert issue.at issue e.via })

-- Keep intermediate declarations on each dependency. A local whose
-- initializer reads a getter participates only if the return uses it.
dependencies :: Context -> (String -> Boolean) -> Map.Map String Member -> Member -> Reads
dependencies env owner table method = case method.value of
  Arrow _ _ ps TInfer _ body ->
    let ctx = if method.lexical then Map.empty else Map.singleton "this" Shadow
    in block (parameters ctx ps) body
  _ -> Map.empty
  where
  parameters = foldl (\ctx p -> Map.insert p.name Shadow ctx)
  self ctx = case _ of
    Identifier _ name -> case Map.lookup name ctx of
      Just Receiver -> true
      Just _ -> false
      _ -> name == "this" || owner name
    Optional value -> self ctx value
    _ -> false
  key ctx = case _ of
    Literal _ raw _ -> Just (memberKey (unquote raw) TInfer)
    Identifier _ name | not (Map.member name ctx), Just b <- findValue name env -> case b.ty of
      ty@(TUnique _ _) -> Just (memberKey name ty)
      TLiteral raw _ -> Just (memberKey (unquote raw) TInfer)
      _ -> Nothing
    _ -> Nothing
  edge at called write name = case Map.lookup name table of
    Just m | called >= m.depth && (not write || m.writable) -> Map.singleton at { to: m, via: Map.empty }
    _ -> Map.empty
  nested ctx at name ps spec body =
    let local = if spec.dynamicThis then Map.insert "this" Shadow ctx else ctx
    in via (returnError at name) (block (parameters local ps) body)
  reads :: Scope -> Int -> Boolean -> Expr -> Reads
  reads ctx called write expr =
    let read = reads ctx 0 false
        many = foldl (\all e -> merge all (read e)) Map.empty
    in case expr of
      Identifier _ name | Just (LocalValue closure deps) <- Map.lookup name ctx, called > 0 || not closure -> deps
      Optional e -> reads ctx called write e
      Chain _ _ e -> reads ctx called write e
      Member at obj name | self ctx obj -> edge at called write (memberKey name TInfer)
      Member _ obj _ -> read obj
      Index at obj k | self ctx obj, Just name <- key ctx k -> edge at called write name
      Index _ obj k -> merge (read obj) (read k)
      Call _ fn _ args -> merge (reads ctx (called + 1) false fn) (many args)
      New _ fn _ args -> merge (reads ctx 1 false fn) (many args)
      Arrow at _ ps TInfer spec body | called > 0 -> nested ctx at "" ps spec body
      Unary _ "void" _ -> Map.empty
      Unary _ op e -> reads ctx 0 (isUpdate op) e
      Binary _ _ "=" x y -> merge (reads ctx 0 true x) (read y)
      Binary _ _ _ x y -> merge (read x) (read y)
      Conditional _ x y z -> many [x,y,z]
      Template _ t -> many t.values
      ObjectLit _ fs -> many (map _.value fs)
      ArrayLit _ xs -> many xs
      Cast _ x _ -> read x
      Satisfies _ x _ -> read x
      Instantiation _ x _ -> read x
      Spread _ x -> read x
      _ -> Map.empty
  block :: Scope -> Array Stmt -> Reads
  block initial body = (foldl step { ctx: initial, deps: Map.empty } body).deps
  step state stmt =
    let ctx = state.ctx
        add deps = state { deps = merge deps state.deps }
        inner = block ctx
        bind name alias = state { ctx = Map.insert name alias ctx }
    in case stmt of
      Return _ value -> add (reads ctx 0 false value)
      Var at _ name TInfer value -> case value of
        Arrow _ _ ps TInfer spec body -> bind name (LocalValue true (nested ctx at name ps spec body))
        _ | self ctx value -> bind name Receiver
        _ ->
          let issue = diagnostic at 7022 ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")
          in bind name (LocalValue false (via issue (reads ctx 0 false value)))
      Var _ _ name _ _ -> bind name Shadow
      Function _ name _ _ _ _ _ -> bind name Shadow
      Class c -> bind c.name Shadow
      If _ yes no -> add (merge (inner yes) (inner no))
      Block body -> add (inner body)
      Loop _ _ _ body -> add (inner body)
      ForEach _ _ _ _ _ _ body -> add (inner body)
      Switch _ clauses -> add (foldl (\deps c -> merge deps (inner c.body)) Map.empty clauses)
      Labelled _ _ s -> add (inner [s])
      Try body handler cleanup -> add (merge (inner body) (merge (inner cleanup) (case handler of
        Just h -> block (Map.insert h.name Shadow ctx) h.body
        _ -> Map.empty)))
      _ -> state

-- Returning a function establishes the getter type without forcing the
-- function's return. A call to that function can close a different cycle,
-- whose diagnostic belongs to the function declaration.
deferred :: Member -> Member
deferred m = case m.value of
  Arrow _ _ ps _ _ body | Just { init, last: Return _ result } <- A.unsnoc body ->
    let named name = case _ of
          Var at _ key TInfer value@(Arrow _ _ _ _ _ _) | name == key -> Just { at, name, value }
          _ -> Nothing
        next = case result of
          Arrow at _ _ _ info _ ->
            let id = fromMaybe { at, name: "" } info.self
            in Just { at: id.at, name: id.name, value: result }
          Identifier _ name -> A.findMap (named name) init
          _ -> Nothing
    in case next of
      Just { at, name, value: Arrow start ns args ty info statements } ->
        let local = A.filter (case _ of
              Var pos _ _ _ _ -> pos /= at
              _ -> false) init
            value = Arrow start ns (ps <> args) ty info (local <> statements)
        in deferred (m { name = name, at = at, depth = m.depth + 1, value = value
                       , lexical = m.lexical && not info.dynamicThis })
      _ -> m
  _ -> m

-- Traverse reads in expression order. Once a member's type has been
-- resolved (including recovery to any), a subsequent read no longer
-- closes a cycle. Mark only declarations on the active path.
data Task = Enter Member Problems | Leave Int

diagnose :: Context -> (String -> Boolean) -> Array Member -> Array Diagnostic
diagnose env owner raw
  | not (A.any (\m -> m.depth == 0) raw) = []
  | otherwise =
      let items = map deferred raw
          table = foldl (\m item -> Map.insert item.key item m) Map.empty items
          record stop errors = case _ of
            Nil -> errors
            Cons { item, path } stack ->
              let issues = Map.insert item.at (returnError item.at item.name) errors
              in if item.at == stop then issues else record stop (Map.union issues path) stack
          visit seen active stack errors = case _ of
            Nil -> A.fromFoldable (Map.values errors)
            Cons (Leave at) rest | Cons _ tail <- stack ->
              visit (Set.insert at seen) (Set.delete at active) tail errors rest
            Cons (Enter item path) rest
              | Set.member item.at seen -> visit seen active stack errors rest
              | Set.member item.at active ->
                  visit seen active stack (record item.at (Map.union errors path) stack) rest
              | otherwise ->
                  let edges = dependencies env owner table item
                      enter e tasks = Cons (Enter e.to e.via) tasks
                      next = foldr enter (Cons (Leave item.at) rest) (Map.values edges)
                  in visit seen (Set.insert item.at active) (Cons { item, path } stack) errors next
            Cons _ rest -> visit seen active stack errors rest
          start item tasks = Cons (Enter item Map.empty) tasks
      in visit Set.empty Set.empty Nil Map.empty (foldr start Nil items)

object :: Context -> Int -> Type -> Map.Map Int Property -> Array Property -> Array Diagnostic
object env at receiver pairs props
  | not (A.any (\p -> p.accessor == "get") props) = []
  | otherwise = diagnose env owner (A.mapMaybe member props)
  where
  owner name = at == env.initializing && case findValue name env of
    Just b -> b.at == at && inferred b.declared
    _ -> false
  member p = case p.value of
    Arrow _ _ _ TInfer _ _ | p.method && p.accessor /= "set" ->
      let write = Map.lookup p.at pairs
          name = case p.computed of
            TUnique _ _ -> "[" <> p.name <> "]"
            _ -> p.name
      in case write of
        Just { value: Arrow _ _ [arg] _ _ _ } | not (inferred arg.ty) -> Nothing
        _ -> Just { name, key: memberKey p.name p.computed, at: p.at, depth: if p.accessor == "get" then 0 else 1, lexical: inferred receiver
                  , writable: Map.member p.at pairs, value: p.value }
    _ -> Nothing

classMembers :: Context -> String -> (ClassMember -> Expr) -> Array ClassMember -> Array Diagnostic
classMembers env name body members
  | not (A.any (\m -> m.accessor == "get") members) = []
  | otherwise = check false <> check true
  where
  check static =
    let member m | m.isStatic == static && m.method && m.accessor /= "set" = case body m of
          value@(Arrow _ _ _ TInfer _ _) ->
            let writable = A.any (\p -> p.accessor == "set" && p.name == m.name && p.isStatic == static) members
            in Just { name: m.name, key: memberKey m.name m.computed, at: m.at, depth: if m.accessor == "get" then 0 else 1, lexical: true, writable, value }
          _ -> Nothing
        member _ = Nothing
    in diagnose env (\n -> static && name == n) (A.mapMaybe member members)
