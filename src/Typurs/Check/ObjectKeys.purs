module Typurs.Check.ObjectKeys (prepare, kind, expected, label, valueErrors) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.Map as Map
import Typurs.Check.Scope (Context, Typed, readValue)
import Typurs.Check.Relation (assignable)
import Typurs.Check.Types
import Typurs.Check.Validation (KeyContext(..), computedKeyErrors)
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
    _, _ -> false
  -- Method names use a distinct control-flow container, while retaining
  -- the enclosing receiver and generator. Ordinary property keys use the
  -- current flow, including definite-assignment checks on local variables.
  keyScope p = if p.method then
    env { fn = env.fn + 1, constructorFn = if env.fn == env.constructorFn then env.fn + 1 else env.constructorFn }
    else env
  prepareKey p = case p.keyExpr, p.computed of
    Just expr, _ ->
      let checked = infer (keyScope p) expr
          errors = if p.method then A.filter (\d -> d.code /= 7057) checked.errors else checked.errors
          ty = case expr of
            Unary _ "+" (Literal _ raw TNumber) -> TLiteral raw TNumber
            _ -> apparent defs checked.ty
          invalid = if assignable defs ty (TUnion [TString, TNumber, TSymbol]) then []
                    else [diagnostic p.at 2464 "A computed property name must be of type 'string', 'number', 'symbol', or 'any'."]
      in { prop: normalize p ty, errors: errors <> invalid }
    _, query@(TQuery at root _) ->
      let read = if root == "this" || Map.member root env.values then (readValue (keyScope p) at root).errors else []
          errors = computedKeyErrors defs Method query
      in { prop: normalize p (resolve defs query), errors: if A.null read then errors else read }
    _, _ -> { prop: p, errors: [] }
  normalize p ty =
    let literal raw base = p { name = unquote raw, computed = TLiteral raw base
                             , numeric = case base of
                                 TNumber -> true
                                 _ -> false }
    in case ty of
      TEnumMember _ _ raw base -> literal raw base
      TLiteral raw base -> literal raw base
      key -> p { computed = key }

kind :: Property -> FieldKind
kind p = case p.computed of
  TInfer -> NamedKey
  TLiteral _ _ -> NamedKey
  key@(TUnique _ _) -> ComputedKey false key
  TAny -> IndexKey false TString
  key -> IndexKey false key

expected :: Definitions -> Property -> Array Field -> Maybe Field
expected defs p = case kind p of
  ComputedKey _ key -> indexField (resolve defs) key
  IndexKey _ key -> indexField (resolve defs) key
  _ -> propertyField defs p.name

label :: Property -> String
label p = case p.computed of
  TUnique _ _ -> "[" <> p.name <> "]"
  _ -> p.name

valueErrors :: Property -> Type -> Type -> Array Diagnostic -> Array Diagnostic
valueErrors p actual target errors
  | p.method || inferred p.computed || A.null errors = errors
  | otherwise = map translate errors
  where
  translate d
    | d.at == p.at && d.code == 2322 = diagnostic d.at 2418 ("Type of computed property's value is '" <>
        describeType (widen actual) <> "', which is not assignable to type '" <> describeType target <> "'.")
    | otherwise = d
