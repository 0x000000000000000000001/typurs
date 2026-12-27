module Typurs.Check.Conditions (test, comparison, known, coalescing) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.Async as Async
import Typurs.Check.Scope (hasValue, findValue, Context, Typed)
import Typurs.Check.Types (diagnostic, enumName, fieldNamed, describeType, first, isCall, resolve, returnValue, unquote)
import Typurs.Parser.Enum (parseNumber)
import Typurs.References (usedIn)
import Typurs.Syntax (Diagnostic, Expr(..), Stmt, Type(..))

-- Truthiness mistakes are syntactic. In particular false, true, 0 and 1
-- are intentional switches, and a variable's literal type is irrelevant.
constant :: Context -> Expr -> Maybe Boolean
constant env = case _ of
  Literal _ raw TNumber | Just n <- parseNumber raw, n /= 0.0 && n /= 1.0 -> Just true
  Literal _ _ TBigInt -> Just true
  Literal _ raw TString -> Just (unquote raw /= "")
  Literal _ _ TNull -> Just false
  Literal _ _ TUndefined | not (hasValue "undefined" env) -> Just false
  Literal _ _ (TNamed _ "RegExp" _) -> Just true
  ObjectLit _ _ -> Just true
  ArrayLit _ _ -> Just true
  ClassExpr _ _ -> Just true
  Arrow _ _ _ _ _ _ -> Just true
  Unary _ "void" _ -> Just false
  Unary _ "nonNull" value -> constant env value
  Cast _ value _ -> constant env value
  Satisfies _ value _ -> constant env value
  Instantiation _ value _ -> constant env value
  Conditional _ _ yes no -> case constant env yes, constant env no of
    Just a, Just b | a == b -> Just a
    _, _ -> Nothing
  _ -> Nothing

test :: Context -> Int -> Expr -> Typed -> Typed
test env at expr value =
  let add code message = value { errors = A.snoc value.errors (diagnostic at code message) }
  in case resolve env.defs (returnValue value.ty) of
    TVoid -> add 1345 "An expression of type 'void' cannot be tested for truthiness."
    _ -> case constant env expr of
      Just true -> add 2872 "This kind of expression is always truthy."
      Just false -> add 2873 "This kind of expression is always falsy."
      Nothing -> value

comparison :: Context -> Int -> String -> Expr -> Expr -> Array Diagnostic
comparison env at op a b
  | (op == "==" || op == "===" || op == "!=" || op == "!==")
  , nan a || nan b
  , not (hasValue "NaN" env) =
      let result = if op == "===" || op == "==" then "false" else "true"
      in [diagnostic at 2845 ("This condition will always return '" <> result <> "'.")]
  | otherwise = []

nan :: Expr -> Boolean
nan (Identifier _ "NaN") = true
nan _ = false

-- A named callable or a promise is often used as an intentional guard.
-- Report only when its guarded arm does not refer back to the same value.
known :: Context -> Expr -> Array Stmt -> Typed -> Typed
known env expr body value =
  let add code message = value { errors = A.snoc value.errors (diagnostic (first expr) code message) }
      named = case expr of
        Identifier _ _ -> true
        Member _ (Cast _ _ _) _ -> false
        Member _ _ _ -> true
        _ -> false
      callable d t
        | d >= 16 = false
        | otherwise = case t of
            TFunction _ _ _ -> true
            TObject fs -> A.any isCall fs
            TIntersection parts -> A.any (callable (d + 1) <<< resolve env.defs) parts
            TUnion parts -> not (A.null parts) && A.all (callable (d + 1) <<< resolve env.defs) parts
            _ -> false
      -- A namespace path can refer directly to the enum even through
      -- an import alias. A variable holding the same object is not a
      -- reference to the enum declaration.
      namespaceValue = case _ of
        Identifier _ root | Map.member ("@namespace#" <> root) env.defs ->
          map _.ty (findValue root env)
        Member _ parent key -> do
          ty <- namespaceValue parent
          case resolve env.defs ty of
            TObject fs -> map _.ty (fieldNamed key fs)
            _ -> Nothing
        _ -> Nothing
      -- The condition of a short-circuit expression may have the type
      -- of a different member of the same enum. Match the declaration,
      -- while keeping the diagnostic on the tested expression.
      enumReference owner = case expr of
        Member _ (Identifier _ name) _ -> name == owner
        Member _ path _ | Just t <- namespaceValue path
          , TObject fs <- resolve env.defs t -> enumName fs == Just owner
        _ -> false
  in case resolve env.defs value.ty of
    TEnumMember owner _ { literal: Just raw } base | enumReference owner ->
      let truth = case base of
            TNumber -> parseNumber raw /= Just 0.0
            TBigInt -> raw /= "0n"
            _ -> unquote raw /= ""
      in add 2845 ("This condition will always return '" <> show truth <> "'.")
    _ | Member _ (Cast _ _ _) _ <- expr -> value
    t@(TNamed _ name [_]) | Async.recognized name && (not named || not (usedIn expr body)) ->
      add 2801 ("This condition will always return true since this '" <> describeType t <> "' is always defined.")
    t | named && callable 0 t && not (usedIn expr body) ->
      add 2774 "This condition will always return true since this function is always defined. Did you mean to call it instead?"
    _ -> value

data Outcome = Always | Never | Sometimes

-- This is a syntactic reachability diagnostic, independent of flow types.
outcome :: Context -> Expr -> Outcome
outcome env = case _ of
  Literal _ _ TNull -> Always
  Literal _ _ TUndefined -> if hasValue "undefined" env then Sometimes else Always
  Identifier _ _ -> Sometimes
  Member _ _ _ -> Sometimes
  Index _ _ _ -> Sometimes
  Call _ _ _ _ -> Sometimes
  New _ _ _ _ -> Sometimes
  Chain _ _ _ -> Sometimes
  Unary _ "nonNull" inner -> outcome env inner
  Unary _ op _ | op == "await" || op == "yield" || op == "yield*" -> Sometimes
  Cast _ value _ -> outcome env value
  Satisfies _ value _ -> outcome env value
  Instantiation _ value _ -> outcome env value
  Binary _ _ op a b | op == "??" || op == "??=" -> case outcome env a of
    Never -> Never
    Always -> outcome env b
    Sometimes -> case outcome env b of
      Never -> Never
      _ -> Sometimes
  Binary _ _ op _ value | op == "=" || op == "," -> outcome env value
  Binary _ _ op _ _ | op == "||" || op == "&&" || op == "||=" || op == "&&=" -> Sometimes
  Conditional _ _ a b -> case outcome env a, outcome env b of
    Never, Never -> Never
    Always, Always -> Always
    _, _ -> Sometimes
  _ -> Never

coalescing :: Context -> Int -> Expr -> Typed -> Typed
coalescing env site expr value =
  let position = case _ of
        Cast _ x _ -> position x
        Satisfies _ x _ -> position x
        Instantiation _ x _ -> position x
        Unary _ "nonNull" x -> position x
        Binary start _ _ _ _ -> start
        Conditional start _ _ _ -> start
        x -> first x
      add code message = value { errors = A.snoc value.errors ((diagnostic (position expr) code message) { site = site }) }
  in case outcome env expr of
    Never -> add 2869 "Right operand of ?? is unreachable because the left operand is never nullish."
    Always -> add 2871 "This expression is always nullish."
    Sometimes -> value
