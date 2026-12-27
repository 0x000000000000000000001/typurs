module Typurs.Check.Iteration (head, reference) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.Bindings (forInErrors)
import Typurs.Check.Destructure (unpack)
import Typurs.Check.Generators as Generators
import Typurs.Check.Relation (Use(..), assignable, mismatch)
import Typurs.Check.Scope (findValue, Context, Scope, Typed, hoist, invalid, put, variable)
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Expr(..), Stmt(..), Type(..))

type Check = Context -> Use -> Int -> Type -> Expr -> Typed

-- Type-only wrappers preserve reference identity, but the outer
-- expression still determines the type and diagnostics of the write.
reference :: Expr -> Expr
reference (Cast _ x _) = reference x
reference (Satisfies _ x _) = reference x
reference (Instantiation _ x _) = reference x
reference (Unary _ "nonNull" x) = reference x
reference x = x

-- Check the collection once before introducing the iteration variables.
-- Lexical bindings shadow outer names while their initializer is pending.
head :: Check -> (Context -> Expr -> Typed) -> Context -> { ofValues :: Boolean, async :: Boolean, collectionAt :: Int }
  -> Int -> String -> Expr -> Array Stmt -> Expr -> Scope
head check writable env {ofValues, async, collectionAt} at storage target declarations collection =
  let scope = hoist env declarations
      start = case A.head (bindings target) of
        Just b | storage /= "" -> b.at
        _ -> -1
      value = infer (scope.env { initializing = start }) collection
      loop = if ofValues then "for...of" else "for...in"
      isGenericForIn defs ty = go 0 ty
        where
        go d t
          | d >= 8 = false
          | otherwise = case resolve defs t of
              TMapped _ -> true
              TIndexed _ _ _ -> true
              TConditional _ _ _ _ _ -> true
              TNamed _ n [] | Just (Parameter _) <- Map.lookup n defs -> true
              TUnion ts -> A.any (go (d + 1)) ts
              TIntersection ts -> A.any (go (d + 1)) ts
              _ -> false
      forInKey defs ty =
        if isGenericForIn defs ty then
          let key = resolve defs (TKeyOf ty)
              raw = TNamed (-1) "Extract" [{ at: -1, ty: key }, { at: -1, ty: TString }]
          in case resolve defs raw of
               TConditional "@element" _ _ _ _ -> raw
               reduced -> reduced
        else TString
      element = if ofValues then consume env async collectionAt collection value.ty
                else { ty: forInKey env.defs value.ty, errors: forInErrors env.defs collectionAt value.ty }
      info = case _ of
        Var pos _ _ ann init -> { pos, ann, init, lhs: Missing pos }
        Destructure _ lhs ann init -> { pos: first lhs, ann, init, lhs }
        _ -> { pos: at, ann: TInfer, init: Missing at, lhs: Missing at }
      entries = map info declarations
      annotated = case A.head entries of
        Just item -> not (inferred item.ann)
        Nothing -> false
      grammar = case A.index entries 1, A.head entries of
        Just extra, _ -> [diagnostic extra.pos (if ofValues then 1188 else 1091)
          ("Only a single variable declaration is allowed in a '" <> loop <> "' statement.")]
        _, Just item -> case item.init of
          Missing _ | annotated -> [diagnostic at (if ofValues then 2483 else 2404)
            ("The left-hand side of a '" <> loop <> "' statement cannot use a type annotation.")]
          Missing _ -> []
          _ -> [diagnostic at (if ofValues then 1190 else 1189)
            ("The variable declaration of a '" <> loop <> "' statement cannot have an initializer.")]
        _, _ -> []
      validate i item =
        let initializer = case item.init of
              Missing _ -> []
              _ -> (check scope.env Assignment item.pos (if ofValues then element.ty else TInfer) item.init).errors
            excessPat = if i == 0 then [] else case item.lhs of
              ObjectLit _ _ -> (unpack check (\ctx _ _ -> { env: ctx, errors: [] }) { env: scope.env, errors: [] } item.lhs TInfer element.ty (Missing item.pos) false).errors
              ArrayLit _ _ -> (unpack check (\ctx _ _ -> { env: ctx, errors: [] }) { env: scope.env, errors: [] } item.lhs TInfer element.ty (Missing item.pos) false).errors
              _ -> []
        in typeErrors env.defs item.ann <> initializer <> excessPat
      cycle d = case target of
        Identifier _ name | d.at == at && d.code == 7022 && annotated ->
          diagnostic at 2502 ("'" <> name <> "' is referenced directly or indirectly in its own type annotation.")
        _ -> d
      pattern = case target of
        ArrayLit _ _ -> true
        ObjectLit _ _ -> true
        _ -> false
      prohibited = not ofValues && pattern
      invalidPattern = if prohibited then [diagnostic at 2491 "The left-hand side of a 'for...in' statement cannot be a destructuring pattern."] else []
      errors = scope.errors <> grammar <> A.concat (A.mapWithIndex validate entries) <> invalidPattern <>
        (if storage /= "" && A.null declarations && ofValues then [] else map cycle value.errors <> element.errors)
      bind ctx lhs ty = case lhs of
        Identifier pos name | storage /= "" ->
          variable ctx pos storage name (if storage == "const" then ty else widen ty) true
        _ -> assign ctx lhs ty
      object (ObjectLit _ _) = true
      object _ = false
      fresh = case collection of
        ArrayLit _ items -> not (A.null items) && A.all object items
        _ -> false
      initial = {env: scope.env, errors}
  in case target of
    Missing _ -> initial
    _ | prohibited && storage == "" -> initial { errors = errors <> (infer env target).errors }
    _ | pattern -> unpack check bind initial target TInfer element.ty (Missing at) fresh
    _ ->
      let result = bind scope.env target element.ty
      in result { errors = errors <> result.errors }
  where
  infer ctx e = check ctx Assignment (first e) TInfer e
  assign ctx lhs ty =
    let pos = first lhs
        valid = case reference lhs of
          Identifier _ name -> name /= "this"
          Member _ _ _ -> true
          Index _ _ _ -> true
          _ -> false
        dest = if valid then writable ctx lhs else infer ctx lhs
        collectionKey =
          let keys = keyType (resolve ctx.defs) (apparent ctx.defs (infer ctx collection).ty)
              strKeys = case resolve ctx.defs keys of
                TUnion parts -> union (A.filter (\k -> assignable ctx.defs k TString) parts)
                k -> if assignable ctx.defs k TString then k else TNever
          in strKeys
        accepts = if ofValues then mismatch ctx.defs Assignment pos ty dest.ty
                  else if assignable ctx.defs TString dest.ty || assignable ctx.defs ty dest.ty
                       || (not (sameType collectionKey TNever) && assignable ctx.defs collectionKey dest.ty) then []
                  else [diagnostic pos 2405 "The left-hand side of a 'for...in' statement must be of type 'string' or 'any'."]
        kind = if ofValues then "for...of" else "for...in"
        invalidTarget = case reference lhs of
          Chain _ _ _ -> [diagnostic pos (if ofValues then 2781 else 2780)
            ("The left-hand side of a '" <> kind <> "' statement may not be an optional property access.")]
          _ | valid || not ofValues && not (A.null accepts) -> []
          _ -> [diagnostic pos (if ofValues then 2487 else 2406)
            ("The left-hand side of a '" <> kind <> "' statement must be a variable or a property access.")]
        assigned = case lhs of
          Identifier _ name | Just b <- findValue name ctx ->
            let nextTy = if isAny b.declared || not (A.null accepts) || (not ofValues && not (assignable ctx.defs ty b.declared))
                         then b.declared else ty
            in put ctx name (b { assigned = true, ty = nextTy })
          _ -> ctx
    in { env: assigned, errors: dest.errors <> accepts <> invalidTarget }

-- Nullish and unknown operands have their own diagnostics. Keep checking
-- the useful alternatives so the body sees the actual element type.
consume :: Context -> Boolean -> Int -> Expr -> Type -> Typed
consume env async at collection ty =
  let named = case collection of
        Identifier _ "this" -> "Object"
        Identifier _ name -> "'" <> name <> "'"
        _ -> "Object"
      choices = case apparent env.defs ty of
        TUnion ts -> ts
        t -> [t]
      matches n t = case resolve env.defs t of
        TNull -> n
        TUndefined -> not n
        _ -> false
      nullable = A.any (matches true) choices
      undef = A.any (matches false) choices
      label = if nullable && undef then "'null' or 'undefined'" else if nullable then "'null'" else "'undefined'"
      error = case collection of
        Literal _ raw _ -> diagnostic at 18050 ("The value '" <> raw <> "' cannot be used here.")
        _ ->
          let code = if named == "Object" then
                       if nullable && undef then 2533 else if nullable then 2531 else 2532
                     else if nullable && undef then 18049 else if nullable then 18047 else 18048
          in diagnostic at code (named <> " is possibly " <> label <> ".")
  in case choices of
    [TUnknown] -> invalid (diagnostic at 18046 (named <> " is of type 'unknown'."))
    _ | nullable || undef -> case A.filter (\t -> not (matches true t || matches false t)) choices of
      [] -> invalid error
      present ->
        let result = Generators.consuming env.defs async 2763 at (union present)
        in result { errors = A.cons error result.errors }
    _ -> Generators.consuming env.defs async 2763 at ty
