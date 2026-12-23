module Typurs.References (referencedImports, referencedNames, referencedTop, usedIn, sameReference, enumSites, EnumValues, namespaceSites, assignments, plainAssignments, lastWrites, laterConstants, forwardReferences, forwardOrder) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl, foldr)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Data.Set as Set
import Typurs.Parser.Cursor (ExportClause, History, Namespace(..))
import Typurs.Pattern (bindings)
import Typurs.Syntax (isUpdate, Param, Stmt(..), Type(..), Expr(..))

-- Track value reads only. Type references and property keys cannot keep an
-- import alive. Shadowing applies to the whole scope, including the TDZ.
type Names = Set.Set String

-- The import elider needs names. Namespace lowering needs the exact
-- unshadowed source occurrences, including object shorthand positions.
type Site = { at :: Int, name :: String, shorthand :: Boolean }

type EnumValues = Map.Map String (Map.Map String (Maybe String))
type EnumRead = { at :: Int, name :: String, values :: EnumValues }

data Uses = Names Names | Sites (List Site) | Candidates (Int -> String -> Boolean) Names
          | Enums (Array Stmt -> EnumValues) EnumValues (List EnumRead)
          | Writes Boolean Int (Map.Map String Int)

names :: Uses -> Names
names (Names collected) = collected
names _ = Set.empty

-- Local const enums are lexical bindings. Reuse the normal reference
-- walk for hoisting, parameter masking and nested function scopes.
enumSites :: (Array Stmt -> EnumValues) -> EnumValues -> Names -> Array Stmt -> List EnumRead
enumSites collect values roots body = case statements roots (Enums collect values Nil) body of
  Enums _ _ found -> found
  _ -> Nil

namespaceSites :: Names -> Array Stmt -> List Site
namespaceSites candidates body = case statements candidates (Sites Nil) body of
  Sites found -> found
  _ -> Nil

referencedImports :: History -> Array Stmt -> Names
referencedImports h body =
  let add names d = foldl (\acc spec -> Set.insert spec.local acc) names d.names
  in referencedNames (foldl add Set.empty h.imports) h.clauses body h.namespaces

referencedNames :: Names -> List ExportClause -> Array Stmt -> List Namespace -> Names
referencedNames candidates clauses body spaces =
  let visible = foldl shadow candidates body
      exported seen clause
        | clause.from >= 0 = seen
        | otherwise = foldl (\acc spec -> if spec.typeOnly || not (Set.member spec.source visible) then acc else Set.insert spec.source acc) seen clause.names
      used = visitStatements visible (Names (foldl exported Set.empty clauses)) body
      visit available acc (Namespace n)
        | n.ambient = acc
        | otherwise =
            let inner = foldl shadow available n.body
            in foldl (visit inner) (statements available acc n.body) n.children
  in names (foldl (visit visible) used spaces)

referencedTop :: Names -> Array Stmt -> Names
referencedTop candidates body =
  if Set.isEmpty candidates then Set.empty
  else names (visitStatements candidates (Names Set.empty) body)

-- A condition that guards a function or promise is intentional when the
-- same binding is used in the guarded body. Track a property path as well
-- as its root, so a different method on the same object does not count.
pathOf :: Expr -> Maybe { root :: String, path :: String }
pathOf (Identifier _ name) = Just {root: name, path: name}
pathOf (Member _ owner name) = do
  key <- pathOf owner
  pure (key { path = key.path <> "." <> name })
pathOf (Call _ fn _ _) = do
  key <- pathOf fn
  pure (key { path = key.path <> "()" })
pathOf _ = Nothing

sameReference :: Expr -> Expr -> Boolean
sameReference a b = case pathOf a, pathOf b of
  Just x, Just y -> x.path == y.path
  _, _ -> false

usedIn :: Expr -> Array Stmt -> Boolean
usedIn target body = case pathOf target of
  Just key ->
    let names = if key.root == key.path then Set.singleton key.root
                else Set.fromFoldable [".", key.root, key.path]
    in Set.member key.path (case statements names (Names Set.empty) body of
         Names found -> found
         _ -> Set.empty)
  _ -> false

-- A declaration's inferred result matters to earlier statements only
-- when they read its binding. Walk backwards so each statement is
-- visited once, with its own local declarations still shadowing names.
forwardReferences :: Array Stmt -> Names
forwardReferences body =
  if not (A.any isInferFn body) then Set.empty
  else
    let step stmt state =
          let used = if Set.isEmpty state.pending then state.used
                     else statements state.pending state.used [stmt]
              pending = case stmt of
                Function _ name _ _ TInfer _ _ -> Set.insert name state.pending
                _ -> state.pending
          in { pending, used }
    in names (foldr step { pending: Set.empty, used: Names Set.empty } body).used
  where
  isInferFn (Function _ _ _ _ TInfer _ _) = true
  isInferFn _ = false

-- A closure can read the type of a later constant. Find candidates by
-- position first, then apply the usual lexical shadowing rules to that
-- small set. No full symbol-table copy is needed in the common case.
laterConstants :: (Int -> String -> Boolean) -> Array Stmt -> Names
laterConstants accept body =
  let closure stmt = case stmt of
        Function _ _ _ _ _ _ _ -> true
        Var _ _ _ _ (Arrow _ _ _ _ _ _) -> true
        Class _ -> true
        _ -> false
      step acc stmt | closure stmt = case statements Set.empty (Candidates accept Set.empty) [stmt] of
        Candidates _ possible | not (Set.isEmpty possible) -> statements possible acc [stmt]
        _ -> acc
      step acc _ = acc
  in names (foldl step (Names Set.empty) body)

-- Traverse only inferred declarations reachable through an
-- earlier read. A postorder traversal seeds each dependency before its
-- caller even when the declarations alternate in source order. The
-- explicit work list keeps long chains off the native call stack.
data Visit = Need String | Emit Stmt

forwardOrder :: Names -> Array Stmt -> Array Stmt
forwardOrder roots body =
  let add entries stmt = case stmt of
        Function _ name _ _ TInfer _ _ -> Map.insert name stmt entries
        Var _ "const" name TInfer _ -> Map.insert name stmt entries
        _ -> entries
      functions = foldl add Map.empty body
      candidates = Map.keys functions
      need name queue = Cons (Need name) queue
      visit seen queue order = case queue of
        Nil -> A.fromFoldable (List.reverse order)
        Cons (Emit stmt) rest -> visit seen rest (Cons stmt order)
        Cons (Need name) rest | Set.member name seen -> visit seen rest order
        Cons (Need name) rest -> case Map.lookup name functions of
          Nothing -> visit seen rest order
          Just stmt ->
            let refs = names (statements candidates (Names Set.empty) [stmt])
            in visit (Set.insert name seen) (foldr need (Cons (Emit stmt) rest) refs) order
  in visit Set.empty (foldr need Nil roots) Nil

-- A captured binding without an initializer can only become assigned
-- through a write. One pass over its scope finds all possible writes,
-- including those in closures invoked after their declaration.
assignments :: Array Stmt -> Names
assignments = names <<< statements (Set.singleton "=") (Names Set.empty)

-- Plain assignments (and destructuring/for-in/for-of targets) can initialize
-- an unassigned variable. Compound assignments (+=, |=, ++, --) read first.
plainAssignments :: Array Stmt -> Names
plainAssignments = names <<< statements (Set.singleton ":=") (Names Set.empty)

-- A closure preserves a narrowed variable only after its last write.
-- A write inside another function has no fixed invocation position.
lastWrites :: Names -> Array Stmt -> Map.Map String Int
lastWrites candidates body = foldl (scan candidates) Map.empty body
  where
  -- A write in a compound statement precludes preserving an outer
  -- narrowing anywhere inside that statement. Only closure creation
  -- sites query these positions, so the last such site suffices.
  -- An ordinary nested block introduces scope without grouping writes.
  scan names acc (Block items) =
    foldl (scan (foldl shadow names items)) acc items
  scan names acc item = case visitStatements names (Writes false 0 Map.empty) [item] of
    Writes _ last positions | not (Map.isEmpty positions) ->
      Map.unionWith max acc (map (max last) positions)
    _ -> acc

recordWrite :: Names -> Uses -> Expr -> Uses
recordWrite locals (Writes nested at found) target =
  let add seen b
        | not (Set.member b.name locals) = seen
        | otherwise = Map.insertWith max b.name (if nested then 2147483647 else b.at) seen
  in Writes nested at (foldl add found (bindings target))
recordWrite locals (Names found) target | Set.member "=" locals || Set.member ":=" locals =
  Names (foldl (\acc b -> Set.insert b.name acc) found (bindings target))
recordWrite _ used _ = used

shadow :: Names -> Stmt -> Names
shadow available = case _ of
  Destructure _ pattern _ _ -> withoutParameters available (bindings pattern)
  Var _ _ n _ _ -> Set.delete n available
  Class cls -> Set.delete cls.name available
  Function _ n _ _ _ _ _ -> Set.delete n available
  _ -> available

statements :: Names -> Uses -> Array Stmt -> Uses
statements candidates (Enums collect outer found) body =
  let local = collect body
      names = Set.union (Map.keys local) (foldl shadow candidates body)
      scope = if Map.isEmpty local then outer else Map.union local outer
  in case visitStatements names (Enums collect scope found) body of
       Enums _ _ reads -> Enums collect outer reads
       other -> other
statements candidates used body =
  visitStatements (foldl shadow candidates body) used body

visitStatements :: Names -> Uses -> Array Stmt -> Uses
visitStatements locals used body =
  let visit acc = case _ of
        Destructure _ pattern _ e -> expr locals (expr locals acc e) pattern
        Var _ _ _ _ e -> expr locals acc e
        Expression e -> expr locals acc e
        Return _ e -> expr locals acc e
        Block nested -> statements locals acc nested
        Function _ _ _ ps _ _ nested -> functionBody locals acc ps nested
        Labelled _ _ nested -> visit acc nested
        Switch subject clauses ->
          -- Labels and bodies share one lexical scope. The discriminant
          -- evaluates before entering that scope.
          let items = A.concatMap (\clause -> A.cons (Expression clause.test) clause.body) clauses
          in statements locals (expr locals acc subject) items
        Try attempt handler cleanup ->
          let tried = statements locals acc attempt
              caught = case handler of
                Nothing -> tried
                Just h ->
                  let names = Set.delete h.name locals
                  in statements names (expr names tried h.init) h.body
          in statements locals caught cleanup
        Throw value -> expr locals acc value
        Loop init test step nested ->
          statements locals acc (init <> [Expression test.expr, Expression step, Block nested])
        ForEach _ at storage target declarations collection nested ->
          -- An assignment target writes existing names. Declaration
          -- patterns instead shadow names and may read outer defaults.
          if storage == "" then statements locals (expr locals acc (Binary at at "=" target collection)) nested
          else statements locals acc (declarations <> [Expression collection, Block nested])
        If cond yes no -> statements locals (statements locals (expr locals acc cond.expr) yes) no
        Class cls | not cls.ambient ->
          let start = case cls.baseExpression, cls.parent of
                Just base, _ -> expr locals acc base
                _, TNamed at name _ -> reference locals acc at false (fromMaybe name (A.head (split (Pattern ".") name)))
                _, _ -> acc
              decorated = foldl (\refs d -> expr locals refs d.value) start cls.decorators
              nested = Set.delete "super" locals
              visitMember prior m =
                let refs = foldl (\used d -> expr locals used d.value) prior m.decorators
                    usedKey = case m.computed of
                      _ | Just key <- m.keyExpr, not m.abstract -> expr locals refs key
                      TQuery at root _ | not m.abstract -> reference locals refs at false root
                      _ -> refs
                -- A nested class owns its own super calls.
                in expr nested usedKey m.value
              visitBlock refs b = statements nested refs b.body
          in foldl visitBlock (foldl visitMember decorated cls.members) cls.staticBlocks
        _ -> acc
  in case used of
    Candidates _ _ -> foldl visit used body
    Enums _ _ _ -> foldl visit used body
    _ | Set.isEmpty locals -> used
    _ -> foldl visit used body

functionBody :: Names -> Uses -> Array Param -> Array Stmt -> Uses
functionBody locals used ps body =
  let remove names p = case p.pattern of
        Just pattern -> withoutParameters names (bindings pattern)
        Nothing -> Set.delete p.name names
      available = foldl remove locals ps
      defaults acc p = case p.pattern of
        Just pattern -> expr available acc pattern
        Nothing -> acc
      visit start = statements available (foldl defaults start ps) body
  in case used of
    Writes nested at found -> case visit (Writes true at found) of
      Writes _ last after -> Writes nested last after
      _ -> used
    _ -> visit used

withoutParameters :: forall r. Names -> Array { name :: String | r } -> Names
withoutParameters = foldl (\acc p -> Set.delete p.name acc)

reference :: Names -> Uses -> Int -> Boolean -> String -> Uses
reference _ used@(Candidates accept found) at _ name =
  if accept at name then Candidates accept (Set.insert name found) else used
reference locals used at shorthand name =
  if not (Set.member name locals) then used else case used of
    Names found -> Names (Set.insert name found)
    Sites found -> Sites (Cons { at, name, shorthand } found)
    Enums collect scope found -> Enums collect scope (Cons { at, name, values: scope } found)
    _ -> used

expr :: Names -> Uses -> Expr -> Uses
expr locals used e =
  let walk = expr locals
      call fn args = foldl walk (walk used fn) args
  in case e of
    Identifier at name -> reference locals used at false name
    Template _ template -> foldl walk used template.values
    ObjectLit _ fields ->
      let property acc p = case p.computed of
            _ | Just key <- p.keyExpr -> walk (walk acc key) p.value
            TQuery at root _ -> walk (reference locals acc at false root) p.value
            _ | Identifier at name <- p.value, at == p.at -> reference locals acc at true name
            _ | Binary _ _ "=" (Identifier at name) rhs <- p.value, at == p.at -> walk (reference locals acc at true name) rhs
            _ -> walk acc p.value
      in foldl property used fields
    Spread _ value -> walk used value
    ArrayLit _ values -> foldl walk used values
    ClassExpr _ cls -> statements locals used [Class cls]
    New _ fn _ args -> call fn args
    Call _ fn _ args -> call fn args
    Optional value -> walk used value
    Chain _ _ value -> walk used value
    Member _ obj _ ->
      let refs = walk used obj
      in if Set.member "." locals then case pathOf e of
        Just key | Set.member key.root locals -> reference locals refs (-1) false key.path
        _ -> refs
      else refs
    Index _ obj key -> walk (walk used obj) key
    Unary _ op x | isUpdate op ->
      let next = if Set.member ":=" locals then used else recordWrite locals used x
      in walk next x
    Unary _ _ x -> walk used x
    Binary _ _ op x y ->
      let assigned = case used of
            Writes _ _ _ -> update true
            Names _ | Set.member "=" locals -> update true
            Names _ | Set.member ":=" locals -> update false
            _ -> used
          update compound
            | op == "=" || (compound && A.elem op ["+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^=", "<<=", ">>=", ">>>=", "&&=", "||=", "??="]) =
                recordWrite locals used x
            | otherwise = used
      in walk (walk assigned x) y
    Conditional _ cond yes no -> walk (walk (walk used cond) yes) no
    Arrow at _ ps _ spec body ->
      let scope = case spec.self of
            Just id -> Set.delete id.name locals
            _ -> locals
          seen = case used of
            Writes nested pos found -> Writes nested (max pos at) found
            _ -> used
      in functionBody scope seen ps body
    Cast _ x _ -> walk used x
    Satisfies _ x _ -> walk used x
    Literal _ _ _ -> used
    TemplateObject _ -> used
    Missing _ -> used
