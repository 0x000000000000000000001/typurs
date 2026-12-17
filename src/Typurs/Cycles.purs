module Typurs.Cycles (Graph, Node, gather, diagnose, Problems, same) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.Check.TypeModel (diagnostic, sameType)
import Typurs.Modules (Edge, Surface)
import Typurs.Parser.Cursor (Specifier)
import Typurs.Syntax (Diagnostic, Expr(..), Stmt(..), Type(..))

-- An import graph cycle is valid. An inferred type that needs its own
-- result is a different cycle, over values rather than over modules.
type Node = { file :: String, deps :: Array String, problem :: Maybe Diagnostic }
type Graph = Map.Map String Node
type Problems = Map.Map String (Array Diagnostic)

local :: String -> String -> String
local file name = file <> "\x00l" <> name

public :: String -> String -> String
public file name = file <> "\x00p" <> name

-- Follow value dependencies of an initializer. A cast gives the
-- expression a type independently of the inferred type of its operand.
reads :: Expr -> Array String
reads = case _ of
  Identifier _ name -> [name]
  Optional x -> reads x
  Chain _ _ x -> reads x
  Member _ obj _ -> reads obj
  Index _ obj key -> reads obj <> reads key
  Call _ fn _ _ -> reads fn
  New _ fn _ _ -> reads fn
  ObjectLit _ ps -> A.concatMap (reads <<< _.value) ps
  ArrayLit _ xs -> A.concatMap reads xs
  Spread _ x -> reads x
  Unary _ _ x -> reads x
  Binary _ _ x y -> reads x <> reads y
  Conditional _ _ yes no -> reads yes <> reads no
  Satisfies _ x _ -> reads x
  _ -> []

-- Only return expressions participate in return type inference. Ignore
-- calls in a function's other statements and nested declarations.
returns :: Array Stmt -> Array String
returns body =
  let collect = case _ of
        Return _ value -> reads value
        Block nested -> returns nested
        If _ yes no -> returns yes <> returns no
        Loop _ _ _ nested -> returns nested
        ForEach _ _ _ _ _ _ nested -> returns nested
        Switch _ clauses -> A.concatMap (returns <<< _.body) clauses
        Try attempt handler cleanup ->
          returns attempt <> (case handler of
            Just h -> returns h.body
            Nothing -> []) <> returns cleanup
        Labelled _ _ stmt -> returns [stmt]
        _ -> []
      bound = A.mapMaybe (case _ of
        Var _ _ name _ _ -> Just name
        Function _ name _ _ _ _ _ -> Just name
        Class c -> Just c.name
        _ -> Nothing) body
  in A.filter (\n -> not (A.elem n bound)) (A.concatMap collect body)

gather :: String -> Array Stmt -> Array String -> Array Specifier -> Array Edge -> Graph -> Graph
gather file body names aliases edges graph =
  let node problem deps = { file, deps, problem }
      imported acc edge =
        let add m n = if n.typeOnly && not edge.dep.forward then m else
              Map.insert (local file n.local) (node Nothing [public edge.key n.source]) m
        in foldl add acc edge.dep.names
      value acc stmt = case stmt of
        Var at _ name TInfer init ->
          let message = "'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer."
          in Map.insert (local file name) (node (Just (diagnostic at 7022 message)) (map (local file) (reads init))) acc
        Function at name _ params TInfer _ statements ->
          let message = "'" <> name <> "' implicitly has return type 'any' because it does not have a return type annotation and is referenced directly or indirectly in one of its return expressions."
              deps = A.filter (\n -> not (A.any (\p -> p.name == n) params)) (returns statements)
          in Map.insert (local file name) (node (Just (diagnostic at 7023 message)) (map (local file) deps)) acc
        _ -> acc
      expose m name = Map.insert (public file name) (node Nothing [local file name]) m
      alias m n =
        let problem = diagnostic n.at 2303 ("Circular definition of import alias '" <> n.local <> "'.")
        in Map.insert (public file n.local) (node (Just problem) [local file n.source]) m
      values = foldl value (foldl imported graph edges) body
  in foldl alias (foldl expose values names) aliases

diagnose :: Graph -> Problems
diagnose graph =
  let record aliasesOnly acc key = case Map.lookup key graph of
        Just { file, problem: Just d } | aliasesOnly == (d.code == 2303) ->
          let prior = case Map.lookup file acc of
                Just ds -> ds
                Nothing -> []
          in if A.any (\p -> p.at == d.at) prior then acc else Map.insert file (A.cons d prior) acc
        _ -> acc
      isValue key = case Map.lookup key graph of
        Just { problem: Just d } -> d.code /= 2303
        _ -> false
      visit stack state key
        | Set.member key state.seen = state
        | A.elem key stack =
            let cycle = A.cons key (A.takeWhile (_ /= key) stack)
                owner k = map _.file (Map.lookup k graph)
                source = owner key
                problems = if A.all (\k -> owner k == source) cycle then state.problems
                           else foldl (record (not (A.any isValue cycle))) state.problems cycle
            in state { problems = problems }
        | Just n <- Map.lookup key graph =
            let next = foldl (visit (A.cons key stack)) state n.deps
            in next { seen = Set.insert key next.seen }
        | otherwise = state
  in (foldl (visit []) { seen: Set.empty, problems: Map.empty } (Map.keys graph)).problems

-- Another pass is needed when a back edge read an earlier inferred
-- export, including private definitions reachable through its type.
same :: Surface -> Surface -> Boolean
same a b =
  let matches x y = x.name == y.name && x.typeOnly == y.typeOnly && sameType x.ty y.ty
      equal xs ys = A.length xs == A.length ys && A.all identity (A.zipWith matches xs ys)
  in equal a.public b.public && equal a.definitions b.definitions
