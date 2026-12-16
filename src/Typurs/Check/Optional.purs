module Typurs.Check.Optional (chain, receiver, write, binary, discarded) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Check.Calls (invoke)
import Typurs.Check.Operators as Ops
import Typurs.Check.Relation (Use(..), assignable)
import Typurs.Check.Scope (Context, Typed, invalid, narrow, ok)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr(..), Type(..))

type Eval = Context -> Use -> Int -> Type -> Expr -> Typed
type Step = { env :: Context, result :: Typed, skipped :: Boolean }

-- Keep the skipped branch distinct from a property whose declared type
-- includes undefined. Only the latter is observable inside the same chain.
split :: Definitions -> Type -> { ty :: Type, nullable :: Boolean, undef :: Boolean }
split defs ty = case apparent defs ty of
  TNull -> { ty: TNever, nullable: true, undef: false }
  TUndefined -> { ty: TNever, nullable: false, undef: true }
  TUnion ts ->
    let values = map (split defs) ts
    in { ty: union (map _.ty values), nullable: A.any _.nullable values, undef: A.any _.undef values }
  _ -> { ty, nullable: false, undef: false }

path :: Expr -> Maybe String
path = case _ of
  Identifier _ name -> Just name
  Member _ obj name -> map (\s -> s <> "." <> name) (path obj)
  Optional obj -> path obj
  Chain _ false obj -> path obj
  _ -> Nothing

-- Parentheses finish a chain, so a following ordinary property access
-- observes the undefined from its skipped branch just like a stored value.
requiredValue :: Context -> Boolean -> Expr -> Typed -> Typed
requiredValue env invoke obj value =
  let parts = split env.defs value.ty
      both = parts.nullable && parts.undef
      at = first obj
      what = if both then "'null' or 'undefined'" else if parts.nullable then "'null'" else "'undefined'"
      suffix = " is possibly " <> what <> "."
      error = case path obj of
        Just name -> diagnostic at (if both then 18049 else if parts.nullable then 18047 else 18048) ("'" <> name <> "'" <> suffix)
        Nothing -> diagnostic at (if both then 2533 else if parts.nullable then 2531 else 2532) ("Object" <> suffix)
      callError = diagnostic at (if both then 2723 else if parts.nullable then 2721 else 2722)
        ("Cannot invoke an object which" <> suffix)
  in if parts.nullable || parts.undef then
       { ty: parts.ty, errors: value.errors <> (if invoke then [callError, error] else [error]) }
     else value

receiver :: Context -> Boolean -> Expr -> Typed -> Typed
receiver env invoke obj value = case obj of
  Chain _ _ _ -> requiredValue env invoke obj value
  _ -> value

chain :: Eval -> Context -> Expr -> Typed
chain check env expr =
  let end = visit expr
      skip = case expr of
        Unary _ "nonNull" _ -> false
        _ -> end.skipped
  in end.result { ty = optional skip end.result.ty }
  where
  visit :: Expr -> Step
  visit = case _ of
    Optional owner ->
      let state = visit owner
          parts = split env.defs state.result.ty
          result = case apparent env.defs parts.ty of
            TUnknown -> state.result { ty = TObject [] }
            _ -> state.result { ty = parts.ty }
      in { env: narrow state.env owner true, result, skipped: state.skipped || parts.nullable || parts.undef }
    Member at obj name ->
      let state = visit obj
          value = requiredValue state.env false obj state.result
          result = case value.ty of
            TNever -> invalid (diagnostic at 2339 ("Property '" <> name <> "' does not exist on type 'never'."))
            _ -> Ops.member state.env env.noUncheckedIndexedAccess at obj value.ty name
      in state { result = result { errors = value.errors <> result.errors } }
    Index at obj key ->
      let state = visit obj
          value = requiredValue state.env false obj state.result
          index = check state.env Assignment 0 TInfer key
          result = case value.ty of
            TNever -> ok TNever
            _ -> Ops.index state.env env.noUncheckedIndexedAccess at obj key value.ty index.ty
      in state { result = result { errors = value.errors <> index.errors <> result.errors } }
    Call at callee types args ->
      let state = visit callee
          fn = requiredValue state.env true callee state.result
          arg target e = check state.env Argument (first e) target e
          result = invoke env.defs arg at callee fn types args
      in state { result = result { ty = returnValue result.ty, errors = fn.errors <> result.errors } }
    Unary _ "nonNull" inner ->
      let state = visit inner
      in state { result = state.result { ty = Ops.unary env.defs "nonNull" state.result.ty } }
    root -> { env, result: check env Assignment 0 TInfer root, skipped: false }

write :: Context -> String -> Expr -> Typed -> Typed
write env op lhs value =
  let update = op == "++" || op == "--"
      result = if op == "=" then value else requiredValue env false lhs value
      error = if update then diagnostic (first lhs) 2777 "The operand of an increment or decrement operator may not be an optional property access."
              else diagnostic (first lhs) 2779 "The left-hand side of an assignment expression may not be an optional property access."
  in if update && not (assignable env.defs result.ty TNumber) then result
     else { ty: TAny, errors: A.snoc result.errors error }

binary :: Context -> String -> Expr -> Typed -> Expr -> Typed -> Typed
binary env op a left b right =
  let guarded (Chain _ _ _) = true
      guarded _ = false
      needsValue = (guarded a || guarded b) && case op of
        "+" -> not (assignable env.defs left.ty TString || assignable env.defs right.ty TString)
        _ -> A.elem op ["-", "*", "**", "/", "%", "&", "|", "^", "<", ">", "<=", ">="]
      operand expr value
        | op == "in" = case expr of
            Literal _ _ TNull -> value
            Literal _ _ TUndefined -> value
            Identifier _ "undefined" -> value
            _ -> requiredValue env false expr value
        | needsValue = receiver env false expr value
        | otherwise = value
      x = operand a left
      y = operand b right
      source = if op == "||" && guarded a then (split env.defs x.ty).ty else x.ty
      result = Ops.binary env.defs op a source b y.ty
  in result { errors = x.errors <> y.errors <> result.errors }

discarded :: Expr -> Array Diagnostic -> Array Diagnostic
discarded (Chain _ _ (Call _ _ _ _)) errors =
  let related d = A.elem d.code [2531, 2532, 2533, 18047, 18048, 18049]
        && A.any (\e -> e.at == d.at && A.elem e.code [2721, 2722, 2723]) errors
  in A.filter (not <<< related) errors
discarded _ errors = errors
