module Typurs.Check.Conditional (reduce, replaceInferences, pending) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.TypeModel
import Typurs.Check.Structural (sameArgument)
import Typurs.Check.Template as Template
import Typurs.Syntax (syntheticTuple, Type(..))

-- An unresolved check remains symbolic until the caller instantiates it.
-- In particular, a constraint is not the eventual choice of the caller.
pending :: Definitions -> Type -> Boolean
pending defs = case _ of
  TNamed _ n args -> case Map.lookup n defs of
    Just (Parameter _) -> true
    _ -> A.any (pending defs <<< _.ty) args
  TConditional _ _ _ _ _ -> true
  TMapped _ -> true
  TKeyOf _ -> true
  TIndexed _ _ _ -> true
  TArray t -> pending defs t
  TReadonlyArray t -> pending defs t
  TSlot _ _ _ _ t -> pending defs t
  TTuple _ ts -> A.any (pending defs) ts
  TUnion ts -> A.any (pending defs) ts
  TIntersection ts -> A.any (pending defs) ts
  _ -> false

-- Replace the infer declarations, not other references with the same
-- spelling. A nested conditional introduces an independent set of binders.
replaceInferences :: (Int -> String -> Type -> Type) -> Type -> Type
replaceInferences f = go
  where
  go = case _ of
    TInference at n bound -> f at n bound
    TNamed at n args -> TNamed at n (map (\p -> p { ty = go p.ty }) args)
    TArray t -> TArray (go t)
    TReadonlyArray t -> TReadonlyArray (go t)
    TTemplate h ps -> TTemplate h (map (\p -> p { ty = go p.ty }) ps)
    TSlot at n o r t -> TSlot at n o r (go t)
    TTuple ro ts -> TTuple ro (map go ts)
    TUnion ts -> TUnion (map go ts)
    TIntersection ts -> TIntersection (map go ts)
    TObject fs -> TObject (map (mapField go) fs)
    TFunction ns ps ret -> TFunction ns (map (\p -> p { ty = go p.ty }) ps) (go ret)
    t -> t

-- Gather candidates, then check the instantiated pattern using the ordinary
-- relation. A matching field alone cannot satisfy unrelated requirements.
inferPattern :: (Type -> Type) -> (Type -> Type) -> Type -> Type -> Substitution
inferPattern expand match pattern actual =
  map (\t -> if inferred t then TUnknown else t) (go 0 pattern actual Map.empty)
  where
  go depth pat src table
    | depth > 64 = table
    -- Only a subtree containing one of this conditional's infer binders
    -- can contribute a candidate. The final relation below still checks
    -- every member, including constraints unrelated to the captures.
    | depth > 0 && not (hasInference pat) = table
    | otherwise =
        let collect = go (depth + 1)
            pairs ps vs = foldl (\m step -> step m) table (A.zipWith collect ps vs)
            -- A blocked binder is in scope, but contributes no evidence.
            -- Other occurrences can still supply its actual candidate.
            blocked acc p = if Map.member p.name acc then acc else Map.insert p.name TInfer acc
            remember name t = Map.insert name (case Map.lookup name table of
              Just prev | not (inferred prev) -> union [prev, t]
              _ -> t) table
        in case pat, src of
          TInference _ n _, _ -> remember n src
          TTemplate h ps, TLiteral raw TString -> case Template.splitLiteral h ps (unquote raw) of
            Just values -> pairs (map _.ty ps) (map (\v -> TLiteral (show v) TString) values)
            _ -> table
          TNamed _ n ps, TNamed _ m vs | n == m -> pairs (map _.ty ps) (map _.ty vs)
          _, _ -> case match pat, expand src of
            TNamed _ "NoInfer" [_], _ -> foldl blocked table (inferences pat)
            TArray p, TArray a -> collect p a table
            TReadonlyArray p, TArray a -> collect p a table
            TReadonlyArray p, TReadonlyArray a -> collect p a table
            TArray p, TTuple { readonly: false } ts -> collect p (union ts) table
            TReadonlyArray p, TTuple _ ts -> collect p (union ts) table
            TTuple _ ps, TTuple _ vs -> case A.findIndex restSlot ps of
              Just pos | Just (TSlot _ _ _ _ param) <- A.index ps pos ->
                let trailing = A.length ps - pos - 1
                    end = A.length vs - trailing
                    combined = A.take pos vs <> [syntheticTuple false (A.take (end - pos) (A.drop pos vs))] <> A.drop end vs
                    remove (TSlot _ _ _ _ inner) = inner
                    remove other = other
                in pairs (map remove ps) (map slotType combined)
              _ -> pairs (map slotType ps) (map slotType vs)
            TFunction _ ps r, TFunction ns qs t ->
              let project = substitute (signatureBounds ns)
              in collect r (project t) (pairs (map _.ty ps) (map (project <<< _.ty) qs))
            TObject fs, TObject gs ->
              -- Only fields containing an infer declaration can provide
              -- evidence. Keep the final structural check of every field.
              let capture m p
                    | not (hasInference p.ty) = m
                    | otherwise = case A.find (sameField p) gs of
                        Just g -> collect p.ty g.ty m
                        Nothing -> m
              in foldl capture table fs
            TIntersection ps, t -> foldl (\m p -> collect p t m) table ps
            _, _ -> table

-- Keep the generic arguments of the original reference for inference.
-- Expanding both sides to their member lists loses unused parameters,
-- including the payload of an empty generic interface. Follow only aliases
-- whose bodies are references, leaving structural matching as the fallback.
reference :: Definitions -> Type -> Type -> Type -> Type
reference defs (TNamed _ target _) raw fallback = go [] raw
  where
  go path t@(TNamed at name args)
    | name == target
    , Just (AliasBody params _ _ _ _) <- Map.lookup name defs
    , A.length args < A.length params && A.length args >= minimumArity params =
        let bindings = instantiate params (map _.ty args)
            fill p = { at: p.at, ty: fromMaybe TUnknown (Map.lookup p.name bindings) }
        in TNamed at name (map fill params)
    | name == target = t
    | A.length path < 64 && not (A.elem name path)
    , Just (AliasBody params body@(TNamed _ _ _) _ _ _) <- Map.lookup name defs =
        go (A.cons name path) (substitute (instantiate params (map _.ty args)) body)
  go _ _ = fallback
reference _ _ _ fallback = fallback

reduce :: Definitions -> (Type -> Type) -> (Type -> Type) -> (Type -> Type -> Boolean) -> (Type -> Type -> Type) -> Maybe Type -> Type -> Type
reduce defs expand match compatible prepare raw = case _ of
  original@(TConditional binder test pattern yes no) ->
    let value = expand test
        distribute = binder /= ""
        select _ TNever | distribute = TNever
        select evidence t@(TIntersection _) | distribute && not (pending defs t) = case prepare t pattern of
          TNever -> TNever
          projected -> branch evidence t projected
        select evidence t = branch evidence t t
        branch evidence t tested =
          let env = if distribute then Map.singleton binder t else Map.empty
              pat = substitute env pattern
              captures = inferences pat
              subject = if A.null captures then evidence else reference defs pat evidence t
              choices = if A.null captures then Map.empty else inferPattern expand match pat subject
              pick n = fromMaybe TUnknown (Map.lookup n choices)
              fill _ n _ = pick n
              possible p = inferred p.constraint || compatible (pick p.name) (substitute choices p.constraint)
              target = if A.null captures then pat else replaceInferences fill pat
              positive _ = expand (substitute (Map.union choices env) yes)
              negative _ = expand (substitute env no)
              expanded = expand target
              -- The pending test already expanded the pattern. With two
              -- object shapes there are no source alias or method rules
              -- left to check, so reuse it for the structural relation.
              matches _ = case tested, expanded of
                TObject _, TObject _ -> compatible tested expanded
                _, _ -> compatible tested target
              definite = case expanded of
                TAny -> true
                TUnknown -> true
                _ -> false
              -- In a distributive filter, excluding nothing or retaining
              -- the entire domain cannot change any future instantiation.
              -- Formatting large interfaces for this test can cost more
              -- than the relation itself. Only deferred tests need it.
              identityFilter _ = distribute && case expanded, yes, no of
                TNever, TNever, _ -> sameType (substitute env no) t
                _, _, TNever -> sameType expanded t && sameType (substitute env yes) t
                _, _, _ -> false
          in if pending defs t || pending defs expanded then (if identityFilter unit then t else original)
             -- Reflexive named comparisons need no member expansion.
             -- A recursively constrained type can contain this very test.
             else if (case evidence, target of
               TNamed _ key [], TNamed _ other [] -> key == other
               _, _ -> false) then positive unit
             else if isAny t && not definite then union [positive unit, negative unit]
             -- An exact application already satisfies the instantiated
             -- pattern. Check infer constraints even in this case.
             else if A.all possible captures &&
               ((case subject, target of
                 TNamed _ _ _, TNamed _ _ _ -> sameArgument subject target
                 _, _ -> false) || matches unit) then positive unit
             else negative unit
    in case value of
      TNever | distribute -> TNever
      TUnion ts | distribute -> union (map (\part -> select part (expand part)) ts)
      TBoolean | distribute -> union [select TBoolean (TLiteral "true" TBoolean), select TBoolean (TLiteral "false" TBoolean)]
      _ -> select (fromMaybe test raw) value
  t -> t
