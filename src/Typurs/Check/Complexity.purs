module Typurs.Check.Complexity (Coverage(..), compareIntersection) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Tuple (Tuple(..))
import Typurs.Check.Types (Definition(..), Definitions, lookupDef, resolve, unquote)
import Typurs.Syntax (Type(..))

data Coverage = Other | Included Type | Exceeded

-- Intersecting a finite set of literals with a union of object types
-- removes nullish constituents. The other members survive as intersections,
-- each assignable to its original literal. Projecting onto a primitive
-- domain can therefore operate on the literals alone.
compareIntersection :: Definitions -> Type -> Type -> Coverage
compareIntersection defs source target = case source of
  TIntersection parts -> inspect parts
  TNamed _ key [] | Just (AliasBody [] (TIntersection parts) _ _ _) <- lookupDef key defs -> inspect parts
  _ -> Other
  where
  -- Follow finite aliases only. Open domains still require the regular
  -- structural relation. Flatten shared union subgraphs before descending.
  domain t = A.concat (visit 0 { seen: Map.empty, parts: [] } t).parts
  visit depth state value
    | depth >= 64 = state { parts = A.snoc state.parts [value] }
    | otherwise = case value of
        TNamed _ name []
          | Map.member name state.seen -> state
          | Just (AliasBody [] body _ _ _) <- lookupDef name defs ->
              visit (depth + 1) (state { seen = Map.insert name unit state.seen }) body
        TUnion ts -> A.foldl (visit (depth + 1)) state ts
        TTemplate _ _ -> case resolve defs value of
          TUnion ts -> push ts
          single -> push [single]
        _ -> push [value]
    where
    push group = state { parts = A.snoc state.parts group }
  literal = case _ of
    TLiteral s TString -> Just ("s" <> unquote s)
    TLiteral s TNumber -> Just ("n" <> s)
    TLiteral s TBoolean -> Just ("b" <> s)
    _ -> Nothing
  nullish TUndefined = true
  nullish TNull = true
  nullish _ = false
  structured (TObject fields) = not (A.null fields)
  structured (TFunction _ _ _) = true
  structured _ = false
  inspect parts =
    let classify acc part =
          let values = domain part
          in if A.all structured values then acc { copies = min 100000 (acc.copies * A.length values) }
             else acc { choices = A.snoc acc.choices values }
        left = A.foldl classify { copies: 1, choices: [] } parts
    in case left.choices of
      [choices] | left.copies > 0 && A.length parts > 1 ->
        let actual = A.filter (not <<< nullish) choices
            sources = A.mapMaybe literal actual
        in if A.null actual || A.length sources /= A.length actual then Other
           else project left.copies actual sources (domain target)
      _ -> Other
  project copies actual sources right =
    let destinations = A.filter (not <<< nullish) right
        targets = A.mapMaybe literal destinations
        offset = A.length right - A.length targets
        entries = Map.fromFoldable (A.mapWithIndex (\i key -> Tuple key (i + offset + 2)) targets)
        stripped = A.filter (case _ of
          TUndefined -> false
          _ -> true) right
        -- Corresponding unions can be checked in lockstep. Otherwise
        -- the first match for each source costs its rank plus the outer
        -- relation. Sum those ranks without materializing a cross product.
        count total key = case Map.lookup key entries of
          Just rank -> min 2000001 (total + rank)
          Nothing -> total
        -- TypeScript budgets one eighth of sixteen million relation
        -- slots per comparison. The cross-product size is capped first.
        overflow = A.length sources * copies > 2000000 / (A.length right + 1) &&
          not (A.length stripped == A.length sources && sources == targets) &&
          A.foldl count 0 sources > 2000000 / copies
        common primitive = case primitive of
          TString -> A.all (case _ of
            TLiteral _ TString -> true
            _ -> false) actual
          TNumber -> A.all (case _ of
            TLiteral _ TNumber -> true
            _ -> false) actual
          TBoolean -> A.all (case _ of
            TLiteral _ TBoolean -> true
            _ -> false) actual
          _ -> false
    in case A.find common destinations of
      Just primitive -> Included primitive
      Nothing | A.length targets == A.length destinations && A.length actual * copies < 100000
              , A.all (flip Map.member entries) sources ->
        if overflow then Exceeded else case actual of
          [one] -> Included one
          _ -> Included (TUnion actual)
      _ -> Other
