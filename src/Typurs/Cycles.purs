module Typurs.Cycles (Graph, Node, gather, diagnose, Problems, same, samePublic, diffSurface) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Typurs.Check.Implicit as Implicit
import Typurs.ExportNames as Exposed
import Typurs.Check.TypeModel (diagnostic, sameType)
import Typurs.Memo (sameTypeRef)
import Typurs.Pattern (bindings)
import Typurs.Modules (Edge, Origin, Surface)
import Typurs.Parser.Cursor (Namespace(..), Specifier)
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Expr(..), Stmt(..), Type(..), TypeParam)

-- An import graph cycle is valid. An inferred type that needs its own
-- result is a different cycle, over values rather than over modules.
type Node = { file :: String, deps :: Array String, problem :: Maybe Diagnostic, assignment :: Maybe Diagnostic }
type Graph = Map.Map String Node
type Problems = Map.Map String (Array Diagnostic)

local :: String -> String -> String
local file name = file <> "\x00l" <> name

public :: String -> String -> String
public file name = file <> "\x00p" <> name

-- Follow qualified reads of namespace exports independently of
-- reads of the module object. Only a chain of static member names
-- denotes a binding which can be followed across files.
rootName :: String -> String
rootName name = case CU.indexOf (Pattern ".") name of
  Just dot -> CU.take dot name
  Nothing -> name

-- Follow value dependencies of an initializer. A cast gives the
-- expression a type independently of the inferred type of its operand.
reads :: Expr -> Array String
reads = case _ of
  Identifier _ name -> [name]
  Optional x -> reads x
  Chain _ _ x -> reads x
  expr@(Member _ _ _) -> member expr Nil
  Index _ obj key -> reads obj <> reads key
  Call _ fn _ _ -> reads fn
  New _ fn _ _ -> reads fn
  ObjectLit _ ps -> A.concatMap (reads <<< _.value) ps
  ArrayLit _ xs -> A.concatMap reads xs
  Spread _ x -> reads x
  Unary _ "void" _ -> []
  Unary _ _ x -> reads x
  Binary _ _ _ x y -> reads x <> reads y
  Conditional _ _ yes no -> reads yes <> reads no
  Satisfies _ x _ -> reads x
  Instantiation _ x _ -> reads x
  _ -> []
  where
  -- Walk the receiver once. A dynamic receiver still contributes its
  -- own dependencies, but cannot introduce a qualified import.
  member (Member _ parent child) path = member parent (Cons child path)
  member (Identifier _ name) path = A.fromFoldable (prefixes name path)
  member expr _ = reads expr
  prefixes name Nil = Cons name Nil
  prefixes name (Cons child children) = Cons name (prefixes (name <> "." <> child) children)

-- Only return expressions participate in return type inference. Ignore
-- calls in a function's other statements and nested declarations.
returns :: Array Stmt -> Array String
returns body =
  let collect = case _ of
        Return _ value -> reads value
        Block nested -> returns nested
        If _ yes no -> returns yes <> returns no
        Loop init _ _ nested -> returns (init <> nested)
        ForEach _ _ _ _ decls _ nested -> returns (decls <> nested)
        Switch _ clauses -> A.concatMap (returns <<< _.body) clauses
        Try attempt handler cleanup ->
          returns attempt <> (case handler of
            Just h -> A.filter (\n -> rootName n /= h.name) (returns h.body)
            Nothing -> []) <> returns cleanup
        Labelled _ _ stmt -> returns [stmt]
        _ -> []
      bound = A.concatMap (case _ of
        Var _ _ name _ _ -> [name]
        Destructure _ pattern _ _ -> map _.name (bindings pattern)
        Function _ name _ _ _ _ _ -> [name]
        Class c -> [c.name]
        _ -> []) body
  in A.filter (\n -> not (A.elem (rootName n) bound)) (A.concatMap collect body)

-- Type aliases and inferred values can share a name without sharing
-- their dependencies. Crossing a property, array, tuple or function
-- guards recursion, just as in the local alias check.
typeReads :: Array TypeParam -> Type -> Array String
typeReads params = go
  where
  go = case _ of
    TNamed _ name _ | not (A.any (\p -> p.name == name) params) -> [name]
    TKeyOf key -> go key
    TIndexed _ target key -> go target <> go key
    TUnion ts -> A.concatMap go ts
    TIntersection ts -> A.concatMap go ts
    _ -> []

typeLocal :: String -> String -> String
typeLocal file name = file <> "\x00t" <> name

typePublic :: String -> String -> String
typePublic file name = file <> "\x00u" <> name

aliasProblem :: S.Stream -> Specifier -> Diagnostic
aliasProblem stream n =
  let before = S.lexeme stream (n.at - 1)
      assignment = n.local == "=" || n.local == "default" && before == "default"
      name = if assignment then n.source else n.local
      at | assignment = n.at - 2
         | n.source == "=" || before == "type" = n.at - 1
         | otherwise = n.at
      issue = diagnostic at 2303 ("Circular definition of import alias '" <> name <> "'.")
  in issue { site = n.at }

gatherTypes :: String -> S.Stream -> Array Stmt -> Array Exposed.Name -> List Namespace -> Array Specifier -> Array Edge -> Graph -> Graph
gatherTypes file stream body names spaces aliases edges graph =
  let link key dest issue = Map.insert key { file, deps: [dest], problem: issue, assignment: Nothing }
      isType n = case n.meaning of
        Exposed.ValueName -> false
        _ -> true
      exported g n = if isType n then link (typePublic file n.name) (typeLocal file n.name) Nothing g else g
      imported acc edge =
        let add state n =
              let issue = if edge.dep.forward then Nothing else Just (aliasProblem stream n)
                  target = typePublic edge.key n.source
                  path = if n.source == "*" then typePublic edge.key "" else target <> "."
              in { graph: link (typeLocal file n.local) target issue state.graph
                 , paths: Map.insert n.local { key: typeLocal file n.local, path } state.paths }
        in foldl add acc edge.dep.names
      base = foldl imported { graph, paths: Map.empty } edges
      -- Record namespace forwarding independently of the provisional
      -- surfaces. A back edge has no export table on the discovery pass.
      alias g n =
        let key = typePublic file n.local
            saved = link key (typeLocal file n.source) (Just (aliasProblem stream n)) g
        in case Map.lookup n.source base.paths of
          Just target -> link (key <> ".") target.path Nothing saved
          _ -> saved
      stars = A.filter (\edge -> edge.dep.forward && A.any (\n -> n.local == "*") edge.dep.names) edges
      forwarded = case stars of
        [edge] -> link (typePublic file "*") (typePublic edge.key "") Nothing base.graph
        _ -> base.graph
      -- A namespace path is resolved from its lexical scope. Only public
      -- children can be addressed through an import in a different file.
      scope outer prefix visible stmts children g =
        let qualify name = prefix <> name
            own m name =
              let key = typeLocal file (qualify name)
              in Map.insert name { key, path: key <> "." } m
            declarations m = case _ of
              Alias _ name _ _ _ -> own m name
              Class cls -> own m cls.name
              _ -> m
            paths = foldl (\m (Namespace n) -> own m n.name) (foldl declarations outer stmts) children
            -- Import type expressions can contain dots inside the path.
            -- Resolve the longest bound prefix before qualifying members.
            ref name =
              let parent part = case CU.lastIndexOf (Pattern ".") part of
                    Just dot ->
                      let head = CU.take dot part
                      in case Map.lookup head paths of
                        Just target -> target.path <> CU.drop (dot + 1) name
                        _ -> parent head
                    _ -> typeLocal file name
              in case Map.lookup name paths of
                Just target -> target.key
                _ -> parent name
            define acc = case _ of
              Alias at name params { ty } false ->
                let problem = diagnostic at 2456 ("Type alias '" <> name <> "' circularly references itself.")
                    key = typeLocal file (qualify name)
                    deps = map ref (typeReads params ty)
                    localGraph = Map.insert key { file, deps, problem: Just problem, assignment: Nothing } acc
                    expose current label = link (typePublic file label) key Nothing current
                in case Map.lookup name visible of
                  Just labels -> foldl expose localGraph labels
                  _ -> localGraph
              _ -> acc
            nested acc (Namespace n) =
              let member m item = case Map.lookup n.name visible of
                    Just labels | isType item -> Map.insert item.name (map (\label -> label <> "." <> item.name) labels) m
                    _ -> m
                  published = foldl member Map.empty n.exports
              in scope paths (qualify n.name <> ".") published n.body n.children acc
        in foldl nested (foldl define g stmts) children
      direct m n = if isType n then Map.insert n.name [n.name] m else m
      renamed m n = Map.insertWith (<>) n.source [n.local] m
      visibleNames = foldl renamed (foldl direct Map.empty names) aliases
      declared = scope base.paths "" visibleNames body spaces forwarded
  in foldl alias (foldl exported declared names) aliases

gather :: String -> S.Stream -> Array Stmt -> Array Exposed.Name -> List Namespace -> Array Specifier -> Array Edge -> Graph -> Graph
gather file stream body names spaces aliases edges graph =
  let node problem deps = { file, deps, problem, assignment: Nothing }
      implicit at name = diagnostic at 7022 ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")
      imported state edge =
        let add acc n = if n.typeOnly && not edge.dep.forward then acc else
              let target = public edge.key n.source
                  path = if n.source == "*" then public edge.key "" else target <> "."
              in { graph: Map.insert (local file n.local) (node Nothing [target]) acc.graph
                 , paths: Map.insert n.local path acc.paths }
        in foldl add state edge.dep.names
      base = foldl imported { graph, paths: Map.empty } edges
      -- Namespace members have their own inference graph. A reference
      -- to another member only depends on that member, so cycles can
      -- still terminate at an annotated or independently inferred one.
      scope outer prefix visibleNames stmts children g =
        let own m name = Map.insert name (local file (prefix <> name)) m
            declare m = case _ of
              Var _ _ name _ _ -> own m name
              Function _ name _ _ _ _ _ -> own m name
              Class cls -> own m cls.name
              _ -> m
            locals = foldl (\m (Namespace n) -> own m n.name) (foldl declare outer stmts) children
            ref name = case CU.indexOf (Pattern ".") name of
              Just dot ->
                let root = CU.take dot name
                    rest = CU.drop (dot + 1) name
                in case Map.lookup root locals, Map.lookup root base.paths of
                  Just target, _ -> target <> "." <> rest
                  _, Just path -> path <> rest
                  _, _ -> local file name
              Nothing -> case Map.lookup name locals of
                Just target -> target
                _ -> local file name
            value acc stmt = case stmt of
              Var at _ name TInfer init ->
                Map.insert (local file (prefix <> name)) (node (Just (implicit at name)) (map ref (reads init))) acc
              Function at name _ params TInfer _ statements ->
                let message = "'" <> name <> "' implicitly has return type 'any' because it does not have a return type annotation and is referenced directly or indirectly in one of its return expressions."
                    boundNames p = case p.pattern of
                      Just pattern -> map _.name (bindings pattern)
                      Nothing -> [p.name]
                    arguments = A.concatMap boundNames params
                    external n = not (A.elem (rootName n) arguments)
                    deps = A.filter external (returns statements)
                in Map.insert (local file (prefix <> name)) (node (Just (diagnostic at 7023 message)) (map ref deps)) acc
              _ -> acc
            nested acc (Namespace n) =
              let member m item = case Map.lookup n.name visibleNames of
                    Just labels | Exposed.value item -> Map.insert item.name (map (\label -> label <> "." <> item.name) labels) m
                    _ -> m
                  published = foldl member Map.empty n.exports
                  exposeMember m item = case Map.lookup item.name published of
                    Just labels -> foldl (\z label -> Map.insert (public file label) (node Nothing [local file (prefix <> n.name <> "." <> item.name)]) z) m labels
                    _ -> m
              in scope locals (prefix <> n.name <> ".") published n.body n.children (foldl exposeMember acc n.exports)
        in foldl nested (foldl value g stmts) children
      expose m name = Map.insert (public file name) (node Nothing [local file name]) m
      alias m n =
        let entry = node Nothing [local file n.source]
            assignment = if n.local == "=" && n.source /= "=" then Just (implicit (n.at - 2) n.source) else Nothing
        in Map.insert (public file n.local) (entry { assignment = assignment }) m
      direct m n = if Exposed.value n then Map.insert n.name [n.name] m else m
      renamed m n = Map.insertWith (<>) n.source [n.local] m
      visible = foldl renamed (foldl direct Map.empty names) aliases
      values = scope Map.empty "" visible body spaces base.graph
      valuesOnly = foldl alias (foldl expose values (map _.name (A.filter Exposed.value names))) aliases
  in gatherTypes file stream body names spaces aliases edges valuesOnly

diagnose :: Graph -> Problems
diagnose graph =
  let -- A missing qualified name may cross an explicit namespace alias
      -- or a sole star re-export. Preserve named exports over the star.
      forward key = do
        sep <- CU.indexOf (Pattern "\x00u") key
        let prefix = CU.take (sep + 2) key
            name = CU.drop (sep + 2) key
            target part = Map.lookup (prefix <> part) graph >>= A.head <<< _.deps
            alias = do
              dot <- CU.indexOf (Pattern ".") name
              next <- target (CU.take (dot + 1) name)
              pure (next <> CU.drop (dot + 1) name)
        if name == "" || CU.takeRight 1 name == "." then Nothing else case alias of
          Just next -> Just next
          _ | name == "default" || name == "=" || CU.take 8 name == "default." -> Nothing
          _ -> map (_ <> name) (target "*")
      report file d acc =
        let prior = case Map.lookup file acc of
              Just ds -> ds
              Nothing -> []
        in if A.any (\p -> p.at == d.at) prior then acc else Map.insert file (A.cons d prior) acc
      -- A require() read forces its directly referenced export
      -- assignment. Further forwarding aliases are not initializers.
      assignment cycle acc dep = case Map.lookup dep graph of
        Just { problem: Nothing, deps: [target] } | A.elem target cycle
          , Just { file, assignment: Just d } <- Map.lookup target graph -> report file d acc
        _ -> acc
      record cycle aliasesOnly acc key = case Map.lookup key graph of
        Just { file, deps, problem: Just d } | aliasesOnly == (d.code == 2303) ->
          let added = report file d acc
          in if d.code == 7022 then foldl (assignment cycle) added deps else added
        _ -> acc
      isDefinition key = case Map.lookup key graph of
        Just { problem: Just d } -> d.code /= 2303
        _ -> false
      visit stack state key
        -- Several branches may reach the same active definition via a
        -- shared import. A forwarding node has only one outgoing edge.
        | Set.member key state.seen && (A.null stack || isDefinition key) = state
        | A.elem key stack =
            let cycle = A.cons key (A.takeWhile (_ /= key) stack)
                owner k = map _.file (Map.lookup k graph)
                source = owner key
                aliasesOnly = not (A.any isDefinition cycle)
                problems = if not aliasesOnly && A.all (\k -> owner k == source) cycle then state.problems
                           else foldl (record cycle aliasesOnly) state.problems cycle
            in state { problems = problems }
        | Just n <- Map.lookup key graph =
            let next = foldl (visit (A.cons key stack)) state n.deps
            in next { seen = Set.insert key next.seen }
        | A.length stack < 128, Just next <- forward key = visit (A.cons key stack) state next
        | otherwise = state
  in (foldl (visit []) { seen: Set.empty, problems: Map.empty } (Map.keys graph)).problems

-- Another pass is needed when a back edge read an earlier inferred
-- export, including private definitions reachable through its type.
same :: Surface -> Surface -> Boolean
same a b =
  sameBindings a.public b.public && sameBindings a.definitions b.definitions
  where
  matches x y = x.name == y.name && x.typeOnly == y.typeOnly && (sameTypeRef x.ty y.ty || sameType x.ty y.ty)
  sameBindings xs ys =
    let n = A.length xs
        go i
          | i >= n = true
          | otherwise = case A.index xs i, A.index ys i of
              Just x, Just y -> matches x y && go (i + 1)
              _, _ -> false
    in n == A.length ys && go 0

-- True when every surface field observable by `Modules.linkWithIndex`
-- (public bindings, origins, renamed map, shorthand, and export= target)
-- is unchanged. Importers that do not inspect `cache.shared` definitions
-- cannot observe changes limited to `surface.definitions`.
samePublic :: Surface -> Surface -> Boolean
samePublic a b = diffSurface a b < 2

-- Single-pass surface comparison avoiding redundant traversal of `public`:
-- 0 = unchanged, 1 = private definitions changed only, 2 = public surface changed.
diffSurface :: Surface -> Surface -> Int
diffSurface a b =
  if not (a.shorthand == b.shorthand
      && a.renamed == b.renamed
      && samePublicBindings a.public b.public
      && sameOrigins a.origins b.origins) then 2
  else if sameDefBindings a.definitions b.definitions then 0
  else if Map.member "=" a.origins then 2
  else 1
  where
  matchesPub x y =
    x.name == y.name
      && x.typeOnly == y.typeOnly
      && x.isInterface == y.isInterface
      && A.length x.params == A.length y.params
      && (sameTypeRef x.ty y.ty || sameType x.ty y.ty)
  samePublicBindings xs ys =
    let n = A.length xs
        go i
          | i >= n = true
          | otherwise = case A.index xs i, A.index ys i of
              Just x, Just y -> matchesPub x y && go (i + 1)
              _, _ -> false
    in n == A.length ys && go 0
  matchesDef x y = x.name == y.name && x.typeOnly == y.typeOnly && (sameTypeRef x.ty y.ty || sameType x.ty y.ty)
  sameDefBindings xs ys =
    let n = A.length xs
        go i
          | i >= n = true
          | otherwise = case A.index xs i, A.index ys i of
              Just x, Just y -> matchesDef x y && go (i + 1)
              _, _ -> false
    in n == A.length ys && go 0
  sameAuto a1 a2 = case a1, a2 of
    Nothing, Nothing -> true
    Just Implicit.Scalar, Just Implicit.Scalar -> true
    Just Implicit.Elements, Just Implicit.Elements -> true
    _, _ -> false
  sameOrigin o1 o2 =
    o1.id == o2.id
      && o1.namespace == o2.namespace
      && o1.constEnum == o2.constEnum
      && o1.immutable == o2.immutable
      && o1.restricted == o2.restricted
      && o1.importedOnly == o2.importedOnly
      && sameAuto o1.implicit o2.implicit
      && samePublicBindings o1.members o2.members
  sameOrigins m1 m2 =
    Map.size m1 == Map.size m2
      && (let ks = Map.toUnfoldable m1 :: Array (Tuple String Origin)
              n = A.length ks
              go i
                | i >= n = true
                | otherwise = case A.index ks i of
                    Just (Tuple k o1) -> case Map.lookup k m2 of
                      Just o2 -> sameOrigin o1 o2 && go (i + 1)
                      Nothing -> false
                    Nothing -> true
          in go 0)
