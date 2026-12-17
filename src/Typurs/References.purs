module Typurs.References (referencedImports, usedIn, sameReference, namespaceSites, assignments) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Data.Set as Set
import Typurs.Parser.Cursor (History, Namespace(..))
import Typurs.Pattern (bindings)
import Typurs.Syntax (Param, Stmt(..), Type(..), Expr(..))

-- Track value reads only. Type references and property keys cannot keep an
-- import alive. Shadowing applies to the whole scope, including the TDZ.
type Names = Set.Set String

-- The import elider needs names. Namespace lowering needs the exact
-- unshadowed source occurrences, including object shorthand positions.
type Site = { at :: Int, name :: String, shorthand :: Boolean }

data Uses = Names Names | Sites (List Site)

names :: Uses -> Names
names (Names collected) = collected
names _ = Set.empty

namespaceSites :: Names -> Array Stmt -> List Site
namespaceSites candidates body = case statements candidates (Sites Nil) body of
  Sites found -> found
  _ -> Nil

referencedImports :: History -> Array Stmt -> Names
referencedImports h body =
  let add names d = foldl (\acc spec -> Set.insert spec.local acc) names d.names
      exported names clause
        | clause.from >= 0 = names
        | otherwise = foldl (\acc spec -> if spec.typeOnly then acc else Set.insert spec.source acc) names clause.names
      candidates = foldl add Set.empty h.imports
      used = statements candidates (Names (foldl exported Set.empty h.clauses)) body
      visit available acc (Namespace n)
        | n.ambient = acc
        | otherwise =
            let inner = foldl shadow available n.body
            in foldl (visit inner) (statements available acc n.body) n.children
  in names (foldl (visit (foldl shadow candidates body)) used h.namespaces)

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

-- A captured binding without an initializer can only become assigned
-- through a write. One pass over its scope finds all possible writes,
-- including those in closures invoked after their declaration.
assignments :: Array Stmt -> Names
assignments = names <<< statements (Set.singleton "=") (Names Set.empty)

shadow :: Names -> Stmt -> Names
shadow available = case _ of
  Destructure _ pattern _ _ -> withoutParameters available (bindings pattern)
  Var _ _ n _ _ -> Set.delete n available
  Class cls -> Set.delete cls.name available
  Function _ n _ _ _ _ _ -> Set.delete n available
  _ -> available

statements :: Names -> Uses -> Array Stmt -> Uses
statements candidates used body =
  let locals = foldl shadow candidates body
      visit acc = case _ of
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
        ForEach _ at storage name _ collection nested ->
          let outer = expr locals acc collection
              write = case outer of
                Names found | Set.member "=" locals -> Names (Set.insert name found)
                _ -> reference locals outer at false name
          in if storage == "" then statements locals write nested
             else statements (Set.delete name locals) outer nested
        If cond yes no -> statements locals (statements locals (expr locals acc cond.expr) yes) no
        Class cls | not cls.ambient ->
          let start = case cls.parent of
                TNamed at name _ -> reference locals acc at false (fromMaybe name (A.head (split (Pattern ".") name)))
                _ -> acc
              visitMember refs m =
                let usedKey = case m.computed of
                      TQuery at root _ | not m.abstract -> reference locals refs at false root
                      _ -> refs
                in expr locals usedKey m.value
          in foldl visitMember start cls.members
        _ -> acc
  in if Set.isEmpty locals then used else foldl visit used body

functionBody :: Names -> Uses -> Array Param -> Array Stmt -> Uses
functionBody locals used ps body =
  let remove names p = case p.pattern of
        Just pattern -> withoutParameters names (bindings pattern)
        Nothing -> Set.delete p.name names
      available = foldl remove locals ps
      defaults acc p = case p.pattern of
        Just pattern -> expr available acc pattern
        Nothing -> acc
  in statements available (foldl defaults used ps) body

withoutParameters :: forall r. Names -> Array { name :: String | r } -> Names
withoutParameters = foldl (\acc p -> Set.delete p.name acc)

reference :: Names -> Uses -> Int -> Boolean -> String -> Uses
reference locals used at shorthand name =
  if not (Set.member name locals) then used else case used of
    Names found -> Names (Set.insert name found)
    Sites found -> Sites (Cons { at, name, shorthand } found)

expr :: Names -> Uses -> Expr -> Uses
expr locals used e =
  let walk = expr locals
      call fn args = foldl walk (walk used fn) args
  in case e of
    Identifier at name -> reference locals used at false name
    Template _ template -> foldl walk used template.values
    ObjectLit _ fields ->
      let property acc p = case p.computed of
            TQuery at root _ -> walk (reference locals acc at false root) p.value
            _ | Identifier at name <- p.value, at == p.at -> reference locals acc at true name
            _ | Binary _ "=" (Identifier at name) rhs <- p.value, at == p.at -> walk (reference locals acc at true name) rhs
            _ -> walk acc p.value
      in foldl property used fields
    Spread _ value -> walk used value
    ArrayLit _ values -> foldl walk used values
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
    Unary _ _ x -> walk used x
    Binary _ op x y ->
      let assigned = case used of
            Names found | Set.member "=" locals && A.elem op ["=", "+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^="] ->
              Names (foldl (\acc b -> Set.insert b.name acc) found (bindings x))
            _ -> used
      in walk (walk assigned x) y
    Conditional _ cond yes no -> walk (walk (walk used cond) yes) no
    Arrow _ _ ps _ _ body -> functionBody locals used ps body
    Cast _ x _ -> walk used x
    Satisfies _ x _ -> walk used x
    Literal _ _ _ -> used
    Missing _ -> used
