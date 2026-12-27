module Typurs.Check.LoopInference (errors) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Typurs.Check.Relation (assignable, fieldsOfMember)
import Typurs.Check.Scope (findValue, Context)
import Typurs.Check.Types (diagnostic, inferred, isAny, readField, resolve, sameType)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Diagnostic, Expr(..), Stmt(..), Type(..))

-- If a loop carries a different type back to a narrowed binding, its
-- type at the next iteration depends on that write. Trace the value
-- dependencies, retaining just the unannotated declarations on each
-- path. A sibling destructuring element has its own dependency path.
type Path = Map.Map Int String
type Dependencies = Map.Map String Path

dependencies :: Context -> Dependencies -> Expr -> Maybe Path
dependencies env names = go
  where
  go expr = case expr of
    Identifier _ key -> Map.lookup key names
    Member _ obj _ -> go obj
    Index _ obj key -> both (go obj) (go key)
    Optional value -> go value
    Chain _ _ value -> go value
    Unary _ _ operand -> go operand
    Binary _ _ _ x y -> both (go x) (go y)
    Conditional _ cond yes no -> both (go cond) (both (go yes) (go no))
    ObjectLit _ fs -> several (map _.value fs)
    ArrayLit _ xs -> several xs
    Spread _ x -> go x
    Template _ t -> several t.values
    Satisfies _ x _ -> go x
    Instantiation _ x _ -> go x
    -- A single non-generic signature fixes the return type before
    -- checking arguments. Generic inference and overload selection
    -- can depend on those arguments.
    Call _ fn@(Identifier _ key) _ _
      | Just b <- findValue key env
      , TFunction [] _ result <- resolve env.defs b.ty
      , not (inferred result) -> go fn
    Call _ fn@(Member _ (Identifier _ key) prop) _ _
      | Just b <- findValue key env
      , Just fs <- fieldsOfMember env.defs prop b.ty
      , Just f <- readField prop fs
      , TFunction [] _ result <- resolve env.defs f.ty
      , not (inferred result) -> go fn
    Call _ fn _ args -> both (go fn) (several args)
    New _ fn _ args -> both (go fn) (several args)
    -- Assertions supply their own type. Nested function bodies do not
    -- evaluate when creating the function.
    _ -> Nothing
  both (Just a) (Just b) = Just (Map.union a b)
  both Nothing b = b
  both a _ = a
  several items = foldl (\acc x -> both acc (go x)) Nothing items

errors :: Context -> Array Stmt -> Expr -> Array Diagnostic
errors env body step =
  let flatten [Block nested] = flatten nested
      flatten items = items
      statements = A.snoc (flatten body) (Expression step)
      written acc (Expression (Binary _ _ "=" (Identifier _ name) _)) = Set.insert name acc
      written acc _ = acc
      candidates = foldl written Set.empty statements
      shadow key = case _ of
        Var _ _ name _ _ -> key == name
        Destructure _ pattern _ _ -> A.any (\b -> key == b.name) (bindings pattern)
        _ -> false
      eligible key = case findValue key env of
        Just b | b.assigned && not (isAny b.ty)
               , not (A.any (shadow key) statements)
               , TUnion _ <- resolve env.defs b.declared ->
            not (sameType b.ty b.declared || assignable env.defs b.declared b.ty)
        _ -> false
      trace root =
        let initial = Map.singleton root Map.empty
            bind names bs ty value =
              let path = dependencies env names value
                  add acc b = case path of
                    Just chain | inferred ty -> Map.insert b.name (Map.insert b.at b.name chain) acc
                    Just chain | TUnion _ <- resolve env.defs ty -> Map.insert b.name chain acc
                    _ -> Map.delete b.name acc
              in foldl add names bs
            use state stmt = case stmt of
              Var at _ key ty value -> state { names = bind state.names [{at, name: key}] ty value }
              Destructure _ pattern ty value -> state { names = bind state.names (bindings pattern) ty value }
              Expression (Binary _ _ "=" (Identifier _ key) value) ->
                let path = dependencies env state.names value
                    names = case path of
                      Just chain -> Map.insert key chain state.names
                      _ -> Map.delete key state.names
                in { names, edge: if key == root then path else state.edge }
              _ -> state
        in case (foldl use { names: initial, edge: Nothing } statements).edge of
          Just path -> path
          _ -> Map.empty
      collect found key = if eligible key then Map.union found (trace key) else found
      issue (Tuple at name) = diagnostic at 7022 ("'" <> name <>
        "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")
  in map issue (Map.toUnfoldable (foldl collect Map.empty candidates))
