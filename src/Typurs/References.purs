module Typurs.References (referencedImports) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.Parser.Cursor (History)
import Typurs.Syntax (Stmt(..), Type(..), Expr(..))

-- Track value reads only. Type references and property keys cannot keep an
-- import alive. Shadowing applies to the whole scope, including the TDZ.
type Names = Set.Set String

referencedImports :: History -> Array Stmt -> Names
referencedImports h body =
  let add names d = foldl (\acc spec -> Set.insert spec.local acc) names d.names
      exported names clause
        | clause.from >= 0 = names
        | otherwise = foldl (\acc spec -> if spec.typeOnly then acc else Set.insert spec.source acc) names clause.names
  in statements (foldl add Set.empty h.imports) (foldl exported Set.empty h.clauses) body

statements :: Names -> Names -> Array Stmt -> Names
statements candidates used body =
  let shadow names = case _ of
        Var _ _ n _ _ -> Set.delete n names
        Class cls -> Set.delete cls.name names
        Function _ n _ _ _ _ _ -> Set.delete n names
        _ -> names
      locals = foldl shadow candidates body
      visit acc = case _ of
        Var _ _ _ _ e -> expr locals acc e
        Expression e -> expr locals acc e
        Return _ e -> expr locals acc e
        Block nested -> statements locals acc nested
        Function _ _ _ ps _ _ nested -> statements (withoutParameters locals ps) acc nested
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
          statements locals acc (init <> [Expression test, Expression step, Block nested])
        ForEach _ _ _ name _ collection nested ->
          statements (Set.delete name locals) (expr locals acc collection) nested
        If cond yes no -> statements locals (statements locals (expr locals acc cond) yes) no
        Class cls | not cls.ambient ->
          let start = case cls.parent of
                TNamed _ name _ -> reference locals acc name
                _ -> acc
          in foldl (\refs m -> expr locals refs m.value) start cls.members
        _ -> acc
  in if Set.isEmpty locals then used else foldl visit used body

withoutParameters :: forall r. Names -> Array { name :: String | r } -> Names
withoutParameters = foldl (\acc p -> Set.delete p.name acc)

reference :: Names -> Names -> String -> Names
reference locals used name = if Set.member name locals then Set.insert name used else used

expr :: Names -> Names -> Expr -> Names
expr locals used e =
  let walk = expr locals
      call fn args = foldl walk (walk used fn) args
  in case e of
    Identifier _ name -> reference locals used name
    Template _ values -> foldl walk used values
    ObjectLit _ fields -> foldl (\acc p -> walk acc p.value) used fields
    ArrayLit _ values -> foldl walk used values
    New _ fn _ args -> call fn args
    Call _ fn _ args -> call fn args
    Member _ obj _ -> walk used obj
    Index _ obj key -> walk (walk used obj) key
    Unary _ _ x -> walk used x
    Binary _ _ x y -> walk (walk used x) y
    Conditional _ cond yes no -> walk (walk (walk used cond) yes) no
    Arrow _ _ ps _ _ body -> statements (withoutParameters locals ps) used body
    Cast _ x _ -> walk used x
    Satisfies _ x _ -> walk used x
    Literal _ _ _ -> used
    Missing _ -> used
