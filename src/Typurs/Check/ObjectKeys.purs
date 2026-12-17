module Typurs.Check.ObjectKeys (prepare, kind, expected, label, valueErrors) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe)
import Typurs.Check.Scope (Context, readValue)
import Typurs.Check.Types
import Typurs.Check.Validation (KeyContext(..), computedKeyErrors)
import Typurs.Syntax (Diagnostic, Type(..), FieldKind(..), Property, Field)

-- Resolve a key once before contextual checking and duplicate detection.
-- Preserve symbol identity even if a string property has the same spelling.
prepare :: Context -> Array Property -> { props :: Array Property, errors :: Array Diagnostic }
prepare env props = if A.any query props
  then { props: map normalize props, errors: A.concatMap (errors <<< _.computed) props }
  else { props, errors: [] }
  where
  defs = env.defs
  errors key = case key of
    TQuery at "this" _ | issues <- (readValue env at "this").errors, not (A.null issues) -> issues
    _ -> computedKeyErrors defs Method key
  query p = case p.computed of
    TQuery _ _ _ -> true
    _ -> false
  normalize p | query p =
    let literal raw base = p { name = unquote raw, computed = TLiteral raw base
                             , numeric = case base of
                                 TNumber -> true
                                 _ -> false }
    in case resolve defs p.computed of
      TEnumMember _ _ raw base -> literal raw base
      TLiteral raw base -> literal raw base
      key -> p { computed = key }
  normalize p = p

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
