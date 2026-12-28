module Typurs.Check.Overloads (collect, implementation) where

import Prelude
import Data.Array as A
import Data.Foldable (foldr)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Typurs.Check.Relation (assignable)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr(..), Param, Stmt(..), Type(..))

type Entry = { at :: Int, ambient :: Boolean, exported :: Boolean, signature :: Maybe Type }
type Group = { first :: Int, positions :: Array Int, public :: Type, errors :: Array Diagnostic }

-- Only public signatures participate in calls, including calls inside
-- the implementation. Keep the order and original declaration sites.
group :: Array Entry -> Group
group entries =
  let signatures = A.mapMaybe _.signature entries
      bodies = A.filter (\e -> case e.signature of
        Nothing -> true
        _ -> false) entries
      primary = case A.head bodies of
        Just implementationSite -> Just implementationSite
        _ -> A.head entries
      errors e = case primary of
        Nothing -> []
        Just base ->
          let duplicate = if A.length bodies > 1 then [diagnostic e.at 2393 "Duplicate function implementation."] else []
              mixed
                | base.ambient /= e.ambient = [diagnostic e.at 2384 "Overload signatures must all be ambient or non-ambient."]
                | base.exported /= e.exported = [diagnostic e.at 2383 "Overload signatures must all be exported or non-exported."]
                | otherwise = []
          in duplicate <> mixed
      locations = A.mapMaybe (\e -> map (const e.at) e.signature) entries
      public = case signatures of
        [one] -> one
        _ -> TIntersection signatures
  in { first: fromMaybe (-1) (map _.at (A.head entries)), positions: locations <> map _.at bodies
     , public, errors: A.concatMap errors entries }

-- A declaration list may contain malformed or separated overloads.
-- Group by lexical name for type checking, but check implementation
-- adjacency in source order independently of that grouping.
collect :: Array Stmt -> { groups :: Map.Map String Group, errors :: Array Diagnostic }
collect body =
  let isOverload (Function _ _ _ _ _ spec _) = spec.overload
      isOverload _ = false
  in if not (A.any isOverload body) then { groups: Map.empty, errors: [] } else
       let signature (Function _ name _ _ _ spec _) | spec.overload = Just name
           signature _ = Nothing
           candidates = A.mapMaybe signature body
           names = Set.fromFoldable candidates
           missing at name next = case next of
             Just (Function pos n _ _ _ spec _)
               | n == name -> []
               | not spec.overload -> [diagnostic pos 2389 ("Function implementation name must be '" <> name <> "'.")]
             Just (Var _ "ambient-fn" n _ _) | n == name -> []
             _ -> [diagnostic at 2391 "Function implementation is missing or not immediately following the declaration."]
           step stmt state =
             let add name entry problems =
                   { next: Just stmt, entries: Map.insertWith (flip (<>)) name [entry] state.entries
                   , errors: problems <> state.errors }
             in case stmt of
               Function at name ns ps ret spec _ | Set.member name names ->
                 let defaults = A.mapMaybe (\p -> case p.pattern of
                       Just (Binary _ _ "=" _ _) -> Just (diagnostic p.at 2371 "A parameter initializer is only allowed in a function or constructor implementation.")
                       _ -> Nothing) ps
                     problems = if spec.overload then defaults <> missing at name state.next else []
                     visible = if spec.overload then Just (TFunction ns ps ret) else Nothing
                 in add name {at, ambient: false, exported: spec.exported, signature: visible} problems
               Var at "ambient-fn" name ty _ | Set.member name names ->
                 add name {at, ambient: true, exported: false, signature: Just ty} []
               _ -> state { next = Just stmt }
           result = foldr step {next: Nothing, entries: Map.empty, errors: []} body
       in { groups: map group result.entries, errors: result.errors }

-- The implementation is checked against every public signature after
-- erasing its type parameters. It must accept the declared arguments.
-- A result can be narrower or wider than a particular overload's result.
implementation :: (Array Param -> Array Param) -> Definitions -> Int -> Array Int -> Type -> Type -> Array Diagnostic
implementation expand defs bodyAt positions public body =
  let actual = eraseSignature body
      accepts signature =
        let checkPair scope ps result qs expected =
              let thisArg = case A.head ps, A.head qs of
                    Just p, Just q | p.name == "this" && q.name == "this" -> assignable scope q.ty p.ty
                    _, _ -> true
                  arguments params = TFunction [] (expand params) TVoid
                  output = case expected of
                    TVoid -> true
                    TPredicate _ _ _ false _ -> assignable scope (returnValue result) TBoolean || assignable scope TBoolean (returnValue result)
                    _ -> assignable scope (returnValue expected) (returnValue result) ||
                         assignable scope (returnValue result) (returnValue expected)
              in thisArg && output && assignable scope (arguments ps) (arguments qs)
            erasedOk = case actual, eraseSignature signature of
              TFunction _ ps result, TFunction _ qs expected -> checkPair defs ps result qs expected
              _, _ -> true
            scopedOk = case actual, signature of
              TFunction _ ps result, TFunction names qs expected | not (A.null names) ->
                checkPair (parameters defs names) ps result qs expected
              _, _ -> false
        in erasedOk || scopedOk
      signatures = case public of
        TIntersection ts -> ts
        TObject fs -> map _.ty (A.filter isCall fs)
        t -> [t]
  -- The first implementation follows the signature positions. Later duplicate
  -- bodies are still type checked but do not participate in this comparison.
  in if A.index positions (A.length signatures) /= Just bodyAt then [] else case A.findIndex (not <<< accepts) signatures >>= A.index positions of
    Just at -> [diagnostic at 2394 "This overload signature is not compatible with its implementation signature."]
    Nothing -> []
