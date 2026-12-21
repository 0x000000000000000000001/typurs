module Typurs.Check.UnionSignatures (combine) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Traversable (sequence, traverse)
import Typurs.Check.Library as Library
import Typurs.Check.Structural (assignableWithCustom)
import Typurs.Check.Types
  ( Definitions, inferred, instantiate, mapBound, optional, minimumArguments, resolve, sameType, substitute, union )
import Typurs.Syntax (Type(..), TypeParam, Param)

type Signature =
  { names :: Array TypeParam, ps :: Array Param, receiver :: Maybe Param, result :: Type
  , required :: Int, rest :: Maybe Type }

-- Instantiate each arm with a common set of fresh binders. A parameter
-- declared by a function in one arm must not bind a free name in another.
signature :: Definitions -> (Array Param -> Array Param) -> Type -> Maybe Signature
signature defs expand (TFunction names raw result) =
  let fresh i _ = "#call" <> show i
      keys = A.mapWithIndex fresh names
      replace = substitute (instantiate names (map (\name -> TNamed (-1) name []) keys))
      rename key p = (mapBound replace p) { name = key }
      actual = if A.null names then raw else map (\p -> p { ty = replace p.ty }) raw
      ps = expand actual
      receiver = case A.head actual of
        Just p | p.name == "this" -> Just p
        _ -> Nothing
      rest = A.last ps >>= Library.restType
  in case A.last ps of
    Just p | p.rest && not (isJust rest) -> Nothing
    _ -> Just
      { names: A.zipWith rename keys names, ps, receiver, required: minimumArguments defs ps, rest
      , result: if A.null names then result else replace result }
signature _ _ _ = Nothing

parameter :: Signature -> Int -> Type
parameter s i = case A.index s.ps i of
  Just p | not p.rest -> optional p.optional p.ty
  _ -> fromMaybe TAny s.rest

-- Matching allows differences in return type for non-generic signatures.
-- Prefer an exact match, then allow an arm whose parameters can accept
-- all arguments of this candidate. This includes optional and rest slots.
matches :: Definitions -> Boolean -> Signature -> Signature -> Boolean
matches defs partial source target =
  -- Partial matching uses subtyping. At each recursive comparison, any
  -- behaves like a top type here. Its assignment escape hatch would make
  -- a narrow signature appear to accept the entire wider argument set.
  let expand scope ty = case resolve scope ty of
        TAny -> TUnknown
        other -> other
      compatible s t = sameType s t || partial && assignableWithCustom expand defs s t
      receiver = case source.receiver, target.receiver of
        Just s, Just t -> compatible s.ty t.ty
        _, _ -> true
      arity = if partial then source.required <= target.required else
        source.required == target.required && A.length source.ps == A.length target.ps &&
          isJust source.rest == isJust target.rest
      generic = A.length source.names == A.length target.names &&
        (A.null source.names || not partial && sameType source.result target.result &&
          A.all identity (A.zipWith (\x y -> sameType x.constraint y.constraint &&
            sameType x.defaultType y.defaultType) source.names target.names))
  in arity && generic && receiver && A.all identity
       (A.mapWithIndex (\i _ -> compatible (parameter target i) (parameter source i)) target.ps)

-- A shorter fixed signature does not constrain additional arguments.
-- A shorter rest signature instead contributes its element at every
-- remaining position, and keeps a variadic tail after the fixed portion.
mergeParameters :: (Type -> Type -> Type) -> Array Param -> Array Param -> Array Param
mergeParameters merge left right =
  let fixed ps = case A.last ps of
        Just p | p.rest -> A.length ps - 1
        _ -> A.length ps
      width = max (fixed left) (fixed right)
      rest ps = A.last ps >>= \p -> if p.rest then Just p else Nothing
      item ps i = case A.index ps i of
        Just p -> Just p
        Nothing -> rest ps
      value p = fromMaybe (optional p.optional p.ty) (Library.restType p)
      pair i = case item left i, item right i of
        Just p, Just q ->
          -- A rest element overlapping an optional parameter may be
          -- omitted without accepting explicit undefined. Retain its
          -- element representation at this expanded position, as for
          -- other repeated arguments. Only the final rest is unbounded.
          let omit = (p.optional || p.rest) && (q.optional || q.rest)
              element = omit && (p.rest || q.rest)
              ty = merge (value p) (value q)
          in Just (p { ty = if element then TArray ty else ty, optional = omit, rest = element })
        Just p, Nothing -> Just p
        _, p -> p
      tail = case rest left, rest right of
        Just p, Just q | Just a <- Library.restType p, Just b <- Library.restType q ->
          [p { ty = TArray (merge a b) }]
        Just p, _ -> [p]
        _, Just p -> [p]
        _, _ -> []
  in A.mapMaybe pair (A.take width (A.range 0 width)) <> tail

-- A common overload is callable directly. If none exists, one arm
-- may supply an overload list while all other arms contribute a single
-- constraint each. Never form a Cartesian product of unrelated overloads.
combine :: Definitions -> (Array Param -> Array Param) -> (Type -> Type -> Type)
  -> (Array Type -> Type) -> Array (Array Type) -> Maybe Type
combine defs expand meet sharedResult lists = do
  groups <- traverse (traverse (signature defs expand)) lists
  let merge a b = case a, b of
        TNever, _ -> TNever
        _, TNever -> TNever
        TAny, _ -> TAny
        _, TAny -> TAny
        _, _ -> meet a b
      choose candidate i group
        | i == candidate.group = Just candidate.sig
        | Just exact <- A.find (\s -> matches defs false s candidate.sig) group = Just exact
        | otherwise = A.find (\s -> matches defs true s candidate.sig) group
      build names ps selected =
        let args = case A.uncons (A.mapMaybe _.receiver selected) of
              Nothing -> ps
              Just {head, tail} ->
                let both t p = case resolve defs t, resolve defs p.ty of
                      TVoid, TVoid -> TVoid
                      _, _ -> merge t p.ty
                in A.cons (head { ty = foldl both head.ty tail }) ps
        in TFunction names args (sharedResult (map _.result selected))
      common found { group, sig }
        | group /= 0 && not (A.null sig.names) = found
        | A.any (\item -> matches defs false item.sig sig) found = found
        | otherwise = case sequence (A.mapWithIndex (choose { group, sig }) groups) of
            Just chosen -> A.snoc found { sig, ty: build sig.names sig.ps chosen }
            Nothing -> found
      candidates = A.concat (A.mapWithIndex (\group -> map (\sig -> { group, sig })) groups)
      matched = map _.ty (foldl common [] candidates)
      combineOne selected = do
        { head, tail } <- A.uncons selected
        let names = fromMaybe [] (A.find (not <<< A.null) (map _.names selected))
            compatible s = A.null s.names || A.length names == A.length s.names &&
              A.all identity (A.zipWith (\x y -> sameType x.constraint y.constraint ||
                sameType (resolve defs x.constraint) (resolve defs y.constraint)) names s.names)
            fallback i p
              | inferred p.defaultType || p.at /= -1 = p
              | otherwise = p { defaultType = union (A.mapMaybe (\s -> map _.defaultType (A.index s.names i)) selected) }
            params = foldl (\ps s -> mergeParameters merge ps s.ps) head.ps tail
        if A.all compatible selected then Just (build (A.mapWithIndex fallback names) params selected)
        else Nothing
      finish [] = Nothing
      finish [one] = Just one
      finish many = Just (TIntersection many)
  if A.any A.null groups then Nothing
  else case matched of
    [] -> case A.partition (\group -> A.length group > 1) groups of
      { yes: [], no } -> combineOne (A.concat no)
      { yes: [master], no } -> traverse (\s -> combineOne (A.cons s (A.concat no))) master >>= finish
      _ -> Nothing
    many -> finish many
