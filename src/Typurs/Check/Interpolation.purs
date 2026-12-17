module Typurs.Check.Interpolation (evaluate, freshBinding, contextual, stringConstraint) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String.CodeUnits as CU
import Typurs.Check.Scope (Context, Typed, ok)
import Typurs.Check.Template as Template
import Typurs.Check.Types
import Typurs.Literal (unquote)
import Typurs.Parser.EnumConstant (EnumValue(..), decimal, literal, parseNumber)
import Typurs.Syntax (Expr(..), Type(..), TemplateExpression)

-- Plain interpolations fold fresh string and numeric literals. A literal
-- retained by a type annotation or assertion instead needs a literal context.
freshBinding :: Context -> Expr -> Type -> Boolean
freshBinding env value ty = case ty of
  TLiteral _ TString -> source
  TLiteral _ TNumber -> source
  TLiteral _ TBoolean -> source
  TEnumMember _ _ _ _ -> source
  _ -> false
  where
  source = case value of
    Identifier _ name -> case Map.lookup name env.values of
      Just b -> b.freshLiteral
      _ -> false
    Literal _ _ _ -> true
    Template _ _ -> true
    Unary _ "-" (Literal _ _ TNumber) -> true
    Member _ _ _ -> case ty of
      TEnumMember _ _ _ _ -> true
      _ -> false
    _ -> false

contextual :: Definitions -> Type -> Boolean
contextual = literalContext false

stringConstraint :: Definitions -> Type -> Boolean
stringConstraint = literalContext true

literalContext :: Boolean -> Definitions -> Type -> Boolean
literalContext constrained defs t = case resolve defs t of
  TString -> constrained
  TTemplate _ _ -> true
  TLiteral _ TString -> true
  TUnion parts -> A.any (literalContext constrained defs) parts
  _ -> false

evaluate :: Context -> (Expr -> Typed) -> Boolean -> TemplateExpression -> Typed
evaluate env infer precise template = case template.literal of
  Just raw -> ok (TLiteral raw TString)
  Nothing ->
    let value expr = case expr of
          Template _ nested | precise -> evaluate env infer true nested
          _ -> infer expr
        -- Boolean literals widen in generic inference but are not folded
        -- by a plain template interpolation.
        foldable _ (TLiteral _ TBoolean) = false
        foldable expr t = freshBinding env expr t
        part expr =
          let checked = value expr
              t = resolve env.defs checked.ty
              issues = if includesSymbol env.defs t then [diagnostic (first expr) 2731
                "Implicit conversion of a 'symbol' to a 'string' will fail at runtime. Consider wrapping this expression in 'String(...)'."] else []
          in { ty: normalize t, errors: checked.errors <> issues, fold: foldable expr t }
        parts = map part template.values
        slots = A.zipWith (\item tail -> { headAt: -1, ty: item.ty, tail }) parts template.tails
        ty = if precise || A.all _.fold parts then compact (Template.reduce identity template.head slots) else TString
    in { ty, errors: A.concatMap _.errors parts }
  where
  normalize = case _ of
    TLiteral raw TNumber | Just n <- parseNumber raw -> TLiteral (decimal n) TNumber
    TUnion ts -> union (map normalize ts)
    TObject _ -> TString
    TFunction _ _ _ -> TString
    TArray _ -> TString
    TReadonlyArray _ -> TString
    TTuple _ _ -> TString
    TUnknown -> TString
    TSymbol -> TString
    TUnique _ _ -> TString
    t -> t

-- A broad placeholder keeps the result symbolic. Merge any known neighbours
-- into the source chunks so nested patterns and adjacent slots still match.
compact :: Type -> Type
compact (TTemplate head slots) =
  let escaped text =
        replaceAll (Pattern "${") (Replacement "\\${")
          (replaceAll (Pattern "`") (Replacement "\\`") (CU.drop 1 (CU.dropRight 1 (literal (Text text)))))
      append state trim suffix =
        let join raw = CU.dropRight trim raw <> suffix
        in case A.unsnoc state.slots of
          Nothing -> state { head = join state.head }
          Just { init, last } -> state { slots = A.snoc init (last { tail = join last.tail }) }
      step state slot =
        let merge text = append state 2 (escaped text <> CU.drop 1 slot.tail)
        in case slot.ty of
          TLiteral raw _ -> merge (unquote raw)
          TEnumMember _ _ raw _ -> merge (unquote raw)
          TNull -> merge "null"
          TUndefined -> merge "undefined"
          TTemplate start parts ->
            let front = append state 2 (CU.drop 1 start)
            in append (front { slots = front.slots <> parts }) 1 (CU.drop 1 slot.tail)
          _ -> state { slots = A.snoc state.slots slot }
      result = foldl step { head, slots: [] } slots
  in TTemplate result.head result.slots
compact t = t
