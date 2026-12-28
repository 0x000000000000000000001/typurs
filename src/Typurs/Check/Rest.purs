module Typurs.Check.Rest (Layout, arrayBound, couldExpandRest, layout, layoutWith, layoutFromPattern, hasSuffix, checkArity, locate) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Spread (isSpread)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr, Param, Type(..), TypeParam)

-- A variadic member divides an argument list into a fixed prefix, a
-- variable portion and a suffix counted from the right. The middle may
-- bind its own generic tuple. Other arguments still contribute ordinary
-- positional inference, including type parameters in the suffix.
type Layout =
  { params :: Array Param
  , prefix :: Int
  , suffix :: Int
  , variable :: Maybe TypeParam
  }

arrayBound :: Definitions -> TypeParam -> Maybe Type
arrayBound defs variable = case resolve defs variable.constraint of
  t@(TArray _) -> Just t
  t@(TReadonlyArray _) -> Just t
  _ -> Nothing

couldExpandRest :: Type -> Boolean
couldExpandRest = case _ of
  TArray _ -> false
  TReadonlyArray _ -> false
  TAny -> false
  TUnknown -> false
  TNever -> false
  TObject _ -> false
  TFunction _ _ _ -> false
  TString -> false
  TNumber -> false
  TBoolean -> false
  TVoid -> false
  TUndefined -> false
  TNull -> false
  TSymbol -> false
  TBigInt -> false
  TLiteral _ _ -> false
  _ -> true

layoutFromPattern :: Definitions -> Array TypeParam -> Array Param -> Int -> Param -> Type -> Maybe Layout
layoutFromPattern defs names raw count p pat = case pat of
  TTuple _ slots | Just i <- A.findIndex restSlot slots
    , Just (TSlot _ _ _ _ spread) <- A.index slots i
    , suffix <- A.drop (i + 1) slots, not (A.any restSlot suffix) -> do
      let init = A.dropEnd 1 raw
          variable = case spread of
            TNamed _ n [] -> A.find (\v -> v.name == n) names
            _ -> Nothing
          array = case variable of
            Just v -> arrayBound defs v
            Nothing | A.null suffix -> Nothing
            Nothing -> Just spread
      element <- case array of
        Just (TArray t) -> Just t
        Just (TReadonlyArray t) -> Just t
        _ -> Nothing
      let slot t = p { rest = false, optional = optionalSlot t, ty = slotType t }
          leading = init <> map slot (A.take i slots)
          n = max 0 (count - A.length leading - A.length suffix)
          middle = A.replicate n (p { rest = false, optional = false, ty = element })
      Just { params: leading <> middle <> map slot suffix
           , prefix: A.length leading, suffix: A.length suffix, variable }
  _ -> Nothing

layoutWith :: Definitions -> Definitions -> Array TypeParam -> Array Param -> Int -> Maybe Layout
layoutWith defs paramDefs names raw count = case A.last raw of
  Just p | p.rest && couldExpandRest p.ty ->
    layoutFromPattern defs names raw count p (inferencePattern paramDefs p.ty)
  _ -> Nothing

layout :: Definitions -> Array TypeParam -> Array Param -> Int -> Maybe Layout
layout defs names raw count = case A.last raw of
  Just p | p.rest && couldExpandRest p.ty ->
    layoutWith defs (if A.null names then defs else parameters defs names) names raw count
  _ -> Nothing

-- A spread covering any part of the suffix cannot establish that
-- those trailing positions exist. Do not infer the middle by dropping
-- an unknown number of elements from that spread.
hasSuffix :: Layout -> Array Expr -> Boolean
hasSuffix plan args =
  A.length args >= plan.prefix + plan.suffix && not (A.any isSpread (A.takeEnd plan.suffix args))

-- The leading elements determine minimum arity. The remaining arguments
-- must supply the required tail even when a spread has unknown length.
checkArity :: Definitions -> Int -> Layout -> Array Expr -> Array Diagnostic
checkArity defs start plan args =
  let n = A.length args
      lo = minimumArguments defs (A.take plan.prefix plan.params)
      tail = A.drop plan.prefix args
      at = fromMaybe start (map first (A.head tail))
  in case A.find isSpread (A.take lo args) of
    Just arg -> [diagnostic (first arg) 2556 "A spread argument must either have a tuple type or be passed to a rest parameter."]
    _ | n < lo -> [diagnostic start 2555 ("Expected at least " <> show lo <> " arguments, but got " <> show n <> ".")]
      | not (hasSuffix plan args) ->
          [diagnostic at 2345 "The spread argument does not provide the required trailing elements."]
      | otherwise -> []

-- For a concrete open tuple the checker compares the rest as a single
-- argument. A generic capture can instead produce fixed positions.
locate :: Layout -> Substitution -> Array Expr -> Diagnostic -> Diagnostic
locate plan table args d =
  let grouped = case plan.variable of
        Just v -> case Map.lookup v.name table of
          Just (TTuple _ _) -> false
          _ -> true
        Nothing -> true
  in case A.index args plan.prefix of
    Just arg | d.code == 2345 && grouped && first arg < d.at && A.any (\a -> first a == d.at) args ->
      d { at = first arg }
    _ -> d
