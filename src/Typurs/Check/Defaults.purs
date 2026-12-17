module Typurs.Check.Defaults (defaulted, parameters) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Typurs.Check.Relation (Use(..), assignable)
import Typurs.Check.Scope (Context, Scope, Typed)
import Typurs.Check.Scope as Scope
import Typurs.Check.Spread (withoutUndefined)
import Typurs.Check.Types (diagnostic, inferred, optional, resolve, widen)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Diagnostic, Expr(..), Param, Type(..))

defaulted :: Param -> Boolean
defaulted p = case p.pattern of
  Just (Binary _ "=" _ _) -> true
  _ -> false

-- Initializers can read earlier parameters but have no access to the
-- function body or to later parameters. A nested function can close over
-- names that are not initialized until after its creation.
initializerErrors :: Array Param -> Param -> Expr -> Array Diagnostic
initializerErrors ps p = visit
  where
  names q = case q.pattern of
    Just pattern -> bindings pattern
    Nothing -> [{ at: q.at, name: q.name }]
  reference at name = case A.find (\q -> q.at >= p.at && A.any (\n -> n.name == name) (names q)) ps of
    Nothing -> []
    Just q | q.at > p.at -> [diagnostic at 2373 ("Parameter '" <> p.name <> "' cannot reference identifier '" <> name <> "' declared after it.")]
    _ ->
      let cycle = if not (inferred p.ty) then [] else [diagnostic p.at 7022 ("'" <> p.name <>
            "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")]
      in A.snoc cycle (diagnostic at 2372 ("Parameter '" <> p.name <> "' cannot reference itself."))
  visit = case _ of
    Identifier at name -> reference at name
    Unary at op x ->
      let issues
            | op == "yield" || op == "yield*" = [diagnostic at 2523 "'yield' expressions cannot be used in a parameter initializer."]
            | op == "await" = [diagnostic at 2524 "'await' expressions cannot be used in a parameter initializer."]
            | otherwise = []
      in issues <> visit x
    Binary _ _ x y -> visit x <> visit y
    Conditional _ x y z -> visit x <> visit y <> visit z
    Template _ t -> A.concatMap visit t.values
    ObjectLit _ fs -> A.concatMap (visit <<< _.value) fs
    ArrayLit _ xs -> A.concatMap visit xs
    Spread _ x -> visit x
    Member _ obj _ -> visit obj
    Index _ obj key -> visit obj <> visit key
    Cast _ x _ -> visit x
    Satisfies _ x _ -> visit x
    Optional x -> visit x
    Chain _ _ x -> visit x
    Call _ fn _ args -> visit fn <> A.concatMap visit args
    New _ fn _ args -> visit fn <> A.concatMap visit args
    _ -> []

-- The call signature can accept undefined even when the local binding
-- cannot. Only trailing defaults allow omission at the call site.
parameters :: (Context -> Use -> Int -> Type -> Expr -> Typed) ->
  (Scope -> Param -> Scope) -> Context -> Array Param -> { scope :: Scope, params :: Array Param }
parameters check bind env ps =
  let start = { env, errors: [] }
      required p = not p.optional && not p.rest
      step state p = case p.pattern of
        Just (Binary _ "=" lhs rhs) ->
          let issues = initializerErrors ps p rhs
              blocked = A.any (\e -> e.code == 2372 || e.code == 2373) issues
              reserve current q = if q.at < p.at then current else
                Scope.bind current q.at "parameter" q.name (if inferred q.ty then TAny else q.ty) true
              localScope = if blocked then foldl reserve state.scope.env ps else state.scope.env
              checked = check localScope Assignment p.at p.ty rhs
              hidden d = A.any (\e -> e.at == d.at && (e.code == 2372 || e.code == 2373)) issues
              input = if inferred p.ty then widen checked.ty else p.ty
              local = if assignable env.defs TUndefined checked.ty then input else case resolve env.defs input of
                TUnion ts -> withoutUndefined (TUnion ts)
                _ -> input
              pattern = case lhs of
                Identifier _ _ -> Nothing
                _ -> Just lhs
              scope = bind state.scope (p { pattern = pattern, ty = local, optional = false })
              trailing = not (A.any (\q -> q.at > p.at && required q) ps)
              public = p { pattern = pattern, ty = optional (not trailing) input, optional = trailing }
          in { scope: scope { errors = scope.errors <> issues <> A.filter (not <<< hidden) checked.errors }
             , params: A.snoc state.params public }
        _ -> { scope: bind state.scope p, params: A.snoc state.params p }
  in if A.any defaulted ps then foldl step {scope: start, params: []} ps
     else { scope: foldl bind start ps, params: ps }
