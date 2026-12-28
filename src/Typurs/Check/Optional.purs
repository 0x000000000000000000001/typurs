module Typurs.Check.Optional (chain, requiredValue, callTarget, receiver, remove, write, numeric, binary, compound, discarded) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.String.CodeUnits as CU
import Typurs.Check.Assertion as Assertion
import Typurs.Check.Calls (invoke)
import Typurs.Check.Operators as Ops
import Typurs.Check.Relation (Use(..), assignable, mismatch)
import Typurs.Check.Scope (findValue, Context, Typed, accessPath, guarded, invalid, narrow, ok, pathType)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr(..), FieldKind(..), Type(..))

type Eval = Context -> Use -> Int -> Type -> Expr -> Typed
type Step = { env :: Context, result :: Typed, receiver :: Type, skipped :: Boolean }

-- Keep the skipped branch distinct from a property whose declared type
-- includes undefined. Only the latter is observable inside the same chain.
split :: Definitions -> Type -> { ty :: Type, nullable :: Boolean, undef :: Boolean }
split = splitWith false

splitWith :: Boolean -> Definitions -> Type -> { ty :: Type, nullable :: Boolean, undef :: Boolean }
splitWith stripVoid defs ty = case Ops.readReceiver defs ty of
  TNull -> { ty: TNever, nullable: true, undef: false }
  TUndefined -> { ty: TNever, nullable: false, undef: true }
  TVoid | stripVoid -> { ty: TNever, nullable: false, undef: true }
  TUnion ts ->
    let values = map (splitWith stripVoid defs) ts
    in { ty: union (map _.ty values), nullable: A.any _.nullable values, undef: A.any _.undef values }
  -- When a conditional can only add or remove a callable, both
  -- branches have the same non-null call target. Keep generic and
  -- inferred branches deferred until their binders are known.
  TConditional binder probe test yes no | not (hasInference test), simple yes && simple no ->
    let env = if binder == "" then Map.empty else Map.singleton binder probe
        parts = map (splitWith stripVoid defs <<< substitute env) [yes, no]
    in { ty: union (map _.ty parts), nullable: A.any _.nullable parts, undef: A.any _.undef parts }
  _ -> { ty, nullable: false, undef: false }
  where
  simple = case _ of
    TNever -> true
    TNull -> true
    TUndefined -> true
    TVoid | stripVoid -> true
    TFunction _ _ _ -> true
    TUnion xs -> A.all simple xs
    _ -> false

path :: Expr -> Maybe String
path = case _ of
  Identifier _ "this" -> Nothing
  Identifier _ name -> Just name
  Member _ obj name -> map (\s -> s <> "." <> name) (path obj)
  Optional obj -> path obj
  Chain _ false obj -> path obj
  _ -> Nothing

-- Check arguments against the non-null signatures even when invoking
-- the callee itself is unsafe. A wholly absent callee has no signature.
callTarget :: Context -> Int -> Expr -> Typed -> Typed
callTarget env at expr value =
  let inspect _ =
        let parts = split env.defs value.ty
            missing ty = { ty, errors: A.snoc value.errors (callProblem at parts.nullable parts.undef) }
        in case parts.ty of
          _ | not (parts.nullable || parts.undef) -> value
          -- A generic key can select both the signature and its argument.
          -- Preserve that indexed call for ordinary overload resolution.
          TUnion _ | Index _ _ key <- expr
            , Just path <- accessPath env key, Just (TNamed _ name []) <- pathType env path
            , Just (Parameter _) <- Map.lookup name env.defs -> value
          TNever -> missing TInfer
          t -> missing t
  in case value.ty of
    TNull -> inspect unit
    TUndefined -> inspect unit
    TUnion _ -> inspect unit
    TNamed _ _ _ -> inspect unit
    _ -> value

callProblem :: Int -> Boolean -> Boolean -> Diagnostic
callProblem at nullable undef =
  let both = nullable && undef
      what = if both then "'null' or 'undefined'" else if nullable then "'null'" else "'undefined'"
  in diagnostic at (if both then 2723 else if nullable then 2721 else 2722)
       ("Cannot invoke an object which is possibly " <> what <> ".")

-- Parentheses finish a chain, so a following ordinary property access
-- observes the undefined from its skipped branch just like a stored value.
requiredValue :: Context -> Boolean -> Expr -> Typed -> Typed
requiredValue env invoke obj = requiredValueAt env invoke (first obj) obj

requiredValueAt :: Context -> Boolean -> Int -> Expr -> Typed -> Typed
requiredValueAt env invoke at obj value =
  let parts = split env.defs value.ty
      both = parts.nullable && parts.undef
      what = if both then "'null' or 'undefined'" else if parts.nullable then "'null'" else "'undefined'"
      suffix = " is possibly " <> what <> "."
      error = case if at == first obj then path obj else Nothing of
        Just name -> diagnostic at (if both then 18049 else if parts.nullable then 18047 else 18048) ("'" <> name <> "'" <> suffix)
        Nothing -> diagnostic at (if both then 2533 else if parts.nullable then 2531 else 2532) ("Object" <> suffix)
      callError = callProblem at parts.nullable parts.undef
  in if parts.nullable || parts.undef then
       { ty: parts.ty, errors: value.errors <> (if invoke then [callError, error] else [error]) }
     else value

receiver :: Context -> Boolean -> Expr -> Typed -> Typed
receiver env invoke obj value = case obj of
  Chain _ _ _ -> requiredValue env invoke obj value
  _ -> value

chain :: Eval -> Context -> Type -> Expr -> Typed
chain check env context expr =
  let strip TUndefined = TNever
      strip (TUnion ts) = union (map strip ts)
      strip t = t
      expected = if inferred context then TInfer else strip (resolve env.defs context)
      end = chainStep false check env expected expr
      skip = case expr of
        Unary _ "nonNull" _ -> false
        _ -> end.skipped
  in end.result { ty = optional skip end.result.ty }

chainStep :: Boolean -> Eval -> Context -> Type -> Expr -> Step
chainStep needEnv check env expected = visit needEnv expected
  where
  definitelyNonUnknown = case _ of
    TNever -> true
    TObject _ -> true
    TFunction _ _ _ -> true
    TArray _ -> true
    TReadonlyArray _ -> true
    TTuple _ _ -> true
    TString -> true
    TNumber -> true
    TBoolean -> true
    TBigInt -> true
    TSymbol -> true
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TUnique _ _ -> true
    TNamed at nm _ | at /= -2 -> case lookupDef nm env.defs of
      Just (AliasBody _ _ _ _ true) -> true
      _ -> false
    _ -> false
  visit :: Boolean -> Type -> Expr -> Step
  visit keepEnv outer = case _ of
    Optional owner ->
      let state = visit keepEnv TInfer owner
          parts = splitWith true env.defs state.result.ty
          result = if definitelyNonUnknown parts.ty then state.result { ty = parts.ty }
            else case apparent env.defs parts.ty of
              TUnknown -> state.result { ty = TObject [] }
              _ -> state.result { ty = parts.ty }
          nextEnv = if keepEnv then narrow state.env (Binary 0 0 "!=" owner (Literal 0 "null" TNull)) true else state.env
      in { env: nextEnv, result, receiver: state.receiver, skipped: state.skipped || parts.nullable || parts.undef }
    Member at obj name ->
      let state = visit keepEnv TInfer obj
          value = case obj of
            Optional _ -> state.result
            _ -> requiredValue state.env false obj state.result
          result = case value.ty of
            TNever -> invalid (diagnostic at 2339 ("Property '" <> name <> "' does not exist on type 'never'."))
            _ -> guarded state.env (Member at obj name) (Ops.member state.env env.cold.noUncheckedIndexedAccess at obj value.ty name)
      in state { receiver = value.ty, result = result { errors = value.errors <> result.errors } }
    Index at obj key ->
      let state = visit true TInfer obj
          value = case obj of
            Optional _ -> state.result
            _ -> requiredValue state.env false obj state.result
          index = check state.env Assignment (-1) TInfer key
          result = case value.ty of
            TNever -> ok TNever
            _ -> guarded state.env (Index at obj key) (Ops.index state.env env.cold.noUncheckedIndexedAccess at obj key value.ty index.ty)
      in state { receiver = value.ty, result = result { errors = value.errors <> index.errors <> result.errors } }
    Call at callee types args ->
      let state = visit (keepEnv || not (A.null args)) TInfer callee
          fn = case callee of
            Optional _ -> state.result
            _ -> requiredValue state.env true callee state.result
          arg target e = check state.env Argument (first e) target e
          result = invoke outer env arg at callee state.receiver fn types args
      in state { receiver = TVoid, result = result { ty = returnValue result.ty, errors = fn.errors <> result.errors } }
    Unary _ "nonNull" inner ->
      let state = visit true outer inner
          stripped = Ops.unary env.defs "nonNull" state.result.ty
          ty = case resolve env.defs stripped of
            TNever | not (sameType (resolve env.defs state.result.ty) TNever) -> case inner of
              Identifier _ name | Just b <- findValue name state.env ->
                Ops.unary env.defs "nonNull" b.declared
              _ -> Ops.unary env.defs "nonNull" (check (state.env { reads = [] }) Assignment (-1) TInfer inner).ty
            _ -> stripped
      in state { result = state.result { ty = ty } }
    root -> { env, receiver: TVoid, result: check env Assignment (-1) TInfer root, skipped: false }

-- Delete checks the property on the branch that executes, not the
-- undefined result of skipping an optional chain. An index signature
-- permits removing a key unless the index itself is readonly.
remove :: Eval -> Context -> Int -> Expr -> Typed
remove check env keyword operand =
  let target = case operand of
        Chain _ _ value -> value
        _ -> operand
      at = case target of
        Unary _ "nonNull" value -> first value
        _ -> first target
      issue code = diagnostic at code
      access obj member keyExpr index =
        let state = chainStep true check env TInfer obj
            owner = requiredValue state.env false obj state.result
            keyAt = first keyExpr
            key = apparent defs index.ty
            result = case member of
              Just name -> Ops.member state.env false keyAt obj owner.ty name
              Nothing -> Ops.index state.env false at obj keyExpr owner.ty index.ty
            checked = Assertion.deletable state.env member obj at keyAt owner.ty key result
            private = case member of
              Just name | CU.take 1 name == "#" ->
                [issue 18011 "The operand of a 'delete' operator cannot be a private identifier."]
              _ -> []
            readonly = [issue 2704 "The operand of a 'delete' operator cannot be a read-only property."]
            declared = case apparent defs owner.ty, key of
              TObject fs, TLiteral raw _ | isJust (fieldNamed (unquote raw) fs) -> true
              TObject fs, _ | Just {kind: IndexKey _ _} <- indexField (resolve defs) key fs -> false
              TTuple _ ts, _ | Just i <- tuplePosition key -> isJust (A.index ts i)
              _, TLiteral _ TString | indexAccepts TNumber key -> false
              _, TLiteral _ TString -> true
              _, TUnique _ _ -> true
              _, _ -> false
            optionalMember = case apparent defs result.ty of
              TNever -> true
              ty -> assignable defs TUndefined ty
            problems
              | A.any (\d -> d.code == 2540) checked.errors = readonly
              | not (A.null checked.errors) = checked.errors
              | declared && not optionalMember = [issue 2790 "The operand of a 'delete' operator must be optional."]
              | otherwise = []
        in owner.errors <> index.errors <> private <> problems
      defs = env.defs
      invalidName = case target of
        Identifier _ name -> name /= "this" && name /= "super" && name /= "new.target"
        Literal _ _ TUndefined -> true
        _ -> false
      errors = case target of
        Member pos obj name -> access obj (Just name) (Literal pos (show name) TString) (ok (TLiteral (show name) TString))
        Index _ obj key -> access obj Nothing key (check env Assignment (-1) TInfer key)
        _ ->
          let strict = if invalidName && at == keyword + 1 then
                [issue 1102 "'delete' cannot be called on an identifier in strict mode."] else []
              read = case target of
                Identifier _ "this" -> []
                _ -> (check env Assignment (-1) TInfer operand).errors
          in strict <> read <>
            [issue 2703 "The operand of a 'delete' operator must be a property reference."]
  in { ty: TBoolean, errors }

write :: Context -> String -> Expr -> Typed -> Typed
write env op lhs value =
  let update = op == "++" || op == "--"
      result = if op == "=" then value else requiredValue env false lhs value
      error = if update then diagnostic (first lhs) 2777 "The operand of an increment or decrement operator may not be an optional property access."
              else diagnostic (first lhs) 2779 "The left-hand side of an assignment expression may not be an optional property access."
  in if update && not (assignable env.defs result.ty (TUnion [TNumber, TBigInt])) then result
     else { ty: TAny, errors: A.snoc result.errors error }

-- Arithmetic and ordering require a value even outside optional chains.
-- Report the offending operand and continue checking the non-null part,
-- without adding an arithmetic error for that same nullish constituent.
numeric :: Context -> Int -> Expr -> Typed -> Typed
numeric env at expr value =
  let bad code message = { ty: TAny, errors: A.snoc value.errors (diagnostic at code message) }
      checked _ =
        let result = requiredValueAt env false at expr value
        in case result.ty of
          TNever -> result { ty = TAny }
          _ -> result
  in case value.ty of
    TNumber -> value
    TBigInt -> value
    TString -> value
    TBoolean -> value
    TLiteral _ _ -> value
    _ -> case apparent env.defs value.ty of
      TUnknown -> case if at == first expr then path expr else Nothing of
        Just name -> bad 18046 ("'" <> name <> "' is of type 'unknown'.")
        Nothing -> bad 2571 "Object is of type 'unknown'."
      TNull | Literal pos _ TNull <- expr, pos == at -> bad 18050 "The value 'null' cannot be used here."
      TUndefined | Literal pos _ TUndefined <- expr, pos == at -> bad 18050 "The value 'undefined' cannot be used here."
      TNull -> checked unit
      TUndefined -> checked unit
      TUnion _ -> checked unit
      _ -> value

binary :: Context -> Int -> Int -> String -> Expr -> Typed -> Expr -> Typed -> Typed
binary env = binaryWith env Nothing

compound :: Context -> Type -> Int -> Int -> String -> Expr -> Typed -> Expr -> Typed -> Typed
compound env target = binaryWith env (Just target)

binaryWith :: Context -> Maybe Type -> Int -> Int -> String -> Expr -> Typed -> Expr -> Typed -> Typed
binaryWith env target start rightAt raw a left b right =
  let op = if isJust target then CU.dropRight 1 raw else raw
      concatenates = case op of
        "+" -> assignable env.defs left.ty TString || assignable env.defs right.ty TString
        _ -> false
      needsValue = case op of
        "+" -> not concatenates
        -- Relational operators reject a symbol before requiring either
        -- operand to be non-null. Preserve errors inside both expressions.
        _ | A.elem op ["<", ">", "<=", ">="] ->
          not (includesSymbol env.defs left.ty || includesSymbol env.defs right.ty)
        _ -> A.elem op ["-", "*", "**", "/", "%", "&", "|", "^", "<<", ">>", ">>>"]
      operand at expr value
        | op == "in" || needsValue = numeric env at expr value
        | otherwise = value
      x = operand start a left
      y = operand rightAt b right
      result = Ops.binary env.defs start rightAt raw a x.ty b y.ty
      -- A failed arithmetic operation only produced a recovery type.
      -- Only a successful operation needs a separate assignment check.
      -- A compound operation promotes a literal to its primitive domain.
      -- Keep the actual setter type for every non-literal destination.
      promoted dest = case resolve env.defs dest of
        TLiteral _ base -> base
        TUnion arms -> union (map (case _ of
          TLiteral _ base -> base
          t -> t) arms)
        _ -> dest
      errors = case target of
        Just dest | A.null result.errors -> mismatch env.defs Assignment (first a) result.ty (promoted dest)
        _ -> []
  in result { errors = x.errors <> y.errors <> result.errors <> errors }

discarded :: Expr -> Array Diagnostic -> Array Diagnostic
discarded (Chain _ _ (Call _ _ _ _)) errors =
  let related d = A.elem d.code [2531, 2532, 2533, 18047, 18048, 18049]
        && A.any (\e -> e.at == d.at && A.elem e.code [2721, 2722, 2723]) errors
  in A.filter (not <<< related) errors
discarded _ errors = errors
