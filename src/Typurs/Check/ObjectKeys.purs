module Typurs.Check.ObjectKeys (prepare, kind, expected, Targets, targets, contextual, label, valueErrors) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Data.Map as Map
import Typurs.Check.Scope (hasValue, Context, Typed, readValue)
import Typurs.Check.Relation (assignable)
import Typurs.Check.Types
import Typurs.Check.Validation (KeyContext(..), computedKeyErrors)
import Typurs.NameIndex as Names
import Typurs.Syntax (Expr(..), Diagnostic, Type(..), FieldKind(..), Property, Field)

-- Resolve a key once before contextual checking and duplicate detection.
-- Preserve symbol identity even if a string property has the same spelling.
prepare :: Context -> (Context -> Expr -> Typed) -> Array Property -> { props :: Array Property, errors :: Array Diagnostic }
prepare env infer props = if A.any dynamic props
  then let checked = map prepareKey props
       in { props: map _.prop checked, errors: A.concatMap _.errors checked }
  else { props, errors: [] }
  where
  defs = env.defs
  dynamic p = case p.keyExpr, p.computed of
    Just _, _ -> true
    _, TQuery _ _ _ -> true
    _, TLiteral _ _ -> true
    _, _ -> false
  -- Method names use a distinct control-flow container, while retaining
  -- the enclosing receiver and generator. Ordinary property keys use the
  -- current flow, including definite-assignment checks on local variables.
  keyScope p = if p.method then
    env { fn = env.fn + 1, cold = if env.fn == env.cold.constructorFn then env.cold { constructorFn = env.fn + 1 } else env.cold }
    else env
  prepareKey p = case p.keyExpr, p.computed of
    Just expr, _ ->
      let checked = infer (keyScope p) expr
          superError d
            | d.code == 2660 || d.code == 2337 = diagnostic d.at 2466 "'super' cannot be referenced in a computed property name."
            | otherwise = d
          errors = map superError (if p.method then A.filter (\d -> d.code /= 7057) checked.errors else checked.errors)
          ty = case expr of
            Unary _ "+" (Literal _ raw TNumber) -> TLiteral raw TNumber
            _ -> apparent defs checked.ty
          invalid = if assignable defs ty (TUnion [TString, TNumber, TSymbol]) then []
                    else [diagnostic p.at 2464 "A computed property name must be of type 'string', 'number', 'symbol', or 'any'."]
      in { prop: normalize p ty, errors: errors <> invalid }
    _, key@(TLiteral _ TBigInt) -> { prop: p, errors: computedKeyErrors defs Method p.at key }
    -- A literal name in brackets is diagnosed like a named member.
    -- A variable with the same literal type remains a computed key.
    _, TLiteral _ _ -> { prop: p { computed = TInfer }, errors: [] }
    _, query@(TQuery at root _) ->
      let read = if root == "this" || hasValue root env then (readValue (keyScope p) at root).errors else []
          errors = computedKeyErrors defs Method p.at query
      in { prop: normalize p (resolve defs query), errors: if A.null read then errors else read }
    _, _ -> { prop: p, errors: [] }
  normalize p ty =
    let literal raw base = p { name = unquote raw, computed = TLiteral raw base
                             , numeric = case base of
                                 TNumber -> true
                                 _ -> false }
    in case ty of
      TEnumMember _ _ { literal: Just raw } base -> p { name = unquote raw, computed = ty
                                                      , numeric = case base of
                                                          TNumber -> true
                                                          _ -> false }
      TLiteral raw base -> literal raw base
      -- An unresolved method result is still a dynamic key. TInfer
      -- would classify the opening bracket as a named property.
      TInfer -> p { computed = TAny }
      key -> p { computed = key }

kind :: Property -> FieldKind
kind p = case p.computed of
  TInfer -> if p.method && p.accessor == "" then MethodKey else NamedKey
  TLiteral _ _ -> if p.method && p.accessor == "" then MethodKey else NamedKey
  key@(TEnumMember _ _ { literal: Just _ } _) -> ComputedKey false key
  key@(TUnique _ _) -> ComputedKey false key
  TAny -> IndexKey false TString
  key -> IndexKey false key

expected :: Definitions -> Property -> Array Field -> Maybe Field
expected defs p fs = case kind p of
  ComputedKey _ key@(TEnumMember _ _ { literal: Just _ } _) -> case readField p.name fs of
    Just f -> Just f
    Nothing -> case indexField (resolve defs) key fs of
      Just f -> Just f
      Nothing -> propertyField defs p.name fs
  ComputedKey _ key@(TLiteral _ _) -> case readField p.name fs of
    Just f -> Just f
    Nothing -> case indexField (resolve defs) key fs of
      Just f -> Just f
      Nothing -> propertyField defs p.name fs
  ComputedKey _ key -> indexField (resolve defs) key fs
  IndexKey _ key -> indexField (resolve defs) key fs
  _ -> lookupNamed defs p.name fs
  where
  lookupNamed d nm fields = case readField nm fields of
    Just f -> Just f
    Nothing -> propertyField d nm fields

-- Keep symbols, index signatures and constructors in their original
-- order. Only ordinary named fields can be indexed by their spelling.
data Targets = Direct (Array Field) | Indexed FieldIndex (Array Field)

targets :: Array Field -> Int -> Targets
targets fields probes
  | manyLookups fields probes = Indexed (indexByName fields) (A.filter (not <<< isNamed) fields)
  | otherwise = Direct fields

contextual :: Definitions -> Targets -> Property -> Maybe Field
contextual defs (Direct fields) p = expected defs p fields
contextual defs (Indexed names other) p =
  let combine = case _ of
        Names.GroupNone -> Nothing
        Names.GroupOne f -> Just f
        Names.GroupMany (Cons f Nil) -> Just f
        Names.GroupMany (Cons f rest) ->
          let all = A.fromFoldable (Cons f rest)
              isMeth m = case m.kind of
                MethodKey -> true
                ClassProperty _ _ info -> info.method
                _ -> false
          in if A.all isMeth all then Just (f { ty = intersectTypes (map _.ty all) }) else Just f
        Names.GroupMany Nil -> Nothing
  in case kind p of
    NamedKey | Just f <- combine (Names.lookupGroup p.name names) -> Just f
    MethodKey | Just f <- combine (Names.lookupGroup p.name names) -> Just f
    ComputedKey _ (TEnumMember _ _ { literal: Just _ } _) -> case combine (Names.lookupGroup p.name names) of
      Just f -> Just f
      Nothing -> expected defs p other
    ComputedKey _ (TLiteral _ _) -> case combine (Names.lookupGroup p.name names) of
      Just f -> Just f
      Nothing -> expected defs p other
    _ -> expected defs p other

label :: Property -> String
label p = case p.computed of
  TUnique _ _ -> "[" <> p.name <> "]"
  _ -> p.name

valueErrors :: Property -> Type -> Type -> Array Diagnostic -> Array Diagnostic
valueErrors p actual target errors
  | p.method || inferred p.computed || A.null errors = errors
  -- A broad computed key has no single property to blame. Its type
  -- participates in the assignment or argument check of the object.
  | IndexKey _ _ <- kind p = A.filter (\d -> d.at /= p.at || d.code /= 2322) errors
  | otherwise = map translate errors
  where
  translate d
    | d.at == p.at && d.code == 2322 = diagnostic d.at 2418 ("Type of computed property's value is '" <>
        describeType (widen actual) <> "', which is not assignable to type '" <> describeType target <> "'.")
    | otherwise = d
