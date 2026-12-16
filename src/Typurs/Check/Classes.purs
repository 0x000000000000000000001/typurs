module Typurs.Check.Classes (checkClass, construct) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Bindings (classMemberErrors)
import Typurs.Check.Calls (call)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Heritage (extendsErrors, implementsErrors)
import Typurs.Check.Relation (Use(..), assignable, fieldsOf)
import Typurs.Check.Scope (Context, Scope, Typed, bind, defineClass, parentValue)
import Typurs.Check.Validation (typeErrors)
import Typurs.Check.Types
import Typurs.Syntax (TypeArg, ClassDecl, ClassMember, Diagnostic, Expr(..), Stmt(..), Type(..))

type Evaluate = Context -> Use -> Int -> Type -> Expr -> Typed

construct :: Definitions -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
construct defs arg at value types args =
  case Shape.constructSignature (resolve defs value) of
    Just signature -> call defs arg at signature types args
    Nothing ->
      let fallback = call defs arg at TAny types args
          issues = case value of
            _ | isAny value -> []
            TFunction _ _ _ -> [diagnostic at 7009 "'new' expression, whose target lacks a construct signature, implicitly has an 'any' type."]
            _ -> [diagnostic (at + 1) 2351 ("This expression is not constructable.\n  Type '" <> render value <> "' has no construct signatures.")]
      in fallback { errors = issues <> fallback.errors }

-- Field initializers precede method inference. A method can therefore use
-- fields declared later, including fields without type annotations.
checkClass :: Evaluate -> Context -> ClassDecl -> Scope
checkClass check env cls =
  let base = parentValue env cls
      defs = parameters env.defs cls.params
      self = Shape.reference cls
      memberDefs current static =
        if static then foldl (\table p -> Map.insert p.name StaticParameter table) current.defs cls.params
        else parameters current.defs cls.params
      context current decl m =
        let receiver = if m.isStatic then Shape.classValue decl base else self
            super = if m.isStatic then base else if m.name == "constructor" then
                      TFunction [] (Shape.superParameters decl base) TVoid
                    else Shape.baseType cls base
            receiverEnv = bind (current { defs = memberDefs current m.isStatic }) m.at "this" "this" receiver true
        in if inferred cls.parent then receiverEnv else bind receiverEnv m.at "super" "super" super true
      ctor = Shape.constructor cls
      body = case ctor of
        Just {value: Arrow _ _ _ _ _ stmts} -> stmts
        _ -> []
      field m =
        let annotation = typeErrors (memberDefs env m.isStatic) m.ty
            implicit = inferred m.ty
            uninitialized = case m.value of
              Missing _ -> true
              _ -> false
            assigned = not uninitialized || m.isStatic || m.method || m.definite || m.optional || cls.ambient ||
              assignable defs TUndefined m.ty || initialized m.name body
            issues = if assigned then [] else [diagnostic m.at 2564 ("Property '" <> m.name <> "' has no initializer and is not definitely assigned in the constructor.")]
        in if m.method then { item: m, errors: if cls.ambient then annotation else [] }
           else if uninitialized then
             let ty = if implicit then inferProperty ctor m.name body else m.ty
                 missing = if inferred ty then [diagnostic m.at 7008 ("Member '" <> m.name <> "' implicitly has an 'any' type.")] else []
             in { item: m { ty = ty }, errors: annotation <> issues <> missing }
           else
             let checked = check (context env cls m) Assignment m.at m.ty m.value
             in { item: m { ty = if implicit then widen checked.ty else m.ty }, errors: annotation <> checked.errors }
      fields = map field cls.members
      typed = cls { members = map _.item fields }
      scope = defineClass env typed true
      method m = if m.method && not cls.ambient then
          let checked = check (context scope typed m) Assignment m.at TInfer m.value
          in { item: m { ty = checked.ty }, errors: checked.errors }
        else { item: m, errors: [] }
      methods = map method typed.members
      final = cls { members = map _.item methods }
      derived = final { parent = Shape.baseType cls base }
      contracts = if inferred cls.parent then cls.implements else A.cons derived.parent cls.implements
      errors = classMemberErrors defs final <> extendsErrors env cls <> A.concatMap (contract (env { defs = defs }) derived) contracts <>
               A.concatMap _.errors fields <> A.concatMap _.errors methods <> superErrors cls ctor body
  in { errors, env: defineClass env final true }

contract :: Context -> ClassDecl -> Type -> Array Diagnostic
contract env cls target =
  let defs = env.defs
      inherited = fromMaybe [] (fieldsOf defs cls.parent)
      requiredFields = fromMaybe [] (fieldsOf defs target)
      atBase = case cls.parent, target of
        TNamed pos _ _, TNamed at _ _ -> at == pos
        _, _ -> false
      verify acc expected =
        case A.find (\m -> not m.isStatic && m.name == expected.name) cls.members of
          Just member
            | not (assignable defs member.ty expected.ty) || (member.optional && not expected.optional) ->
                let issue = diagnostic member.at 2416 ("Property '" <> member.name <> "' in type '" <> cls.name <> "' is not assignable to the same property in base type '" <> render target <> "'.")
                in acc { errors = A.snoc acc.errors issue }
          Nothing | not expected.optional ->
             case fieldNamed expected.name inherited of
               Just f | assignable defs f.ty expected.ty -> acc
               _ -> acc { missing = true }
          _ -> acc
      callable = case resolve defs target of
        TFunction _ _ _ -> true
        _ -> false
      issues = foldl verify { missing: callable, errors: [] } requiredFields
      missing = if issues.missing && not atBase then
          [diagnostic cls.at 2420 ("Class '" <> cls.name <> "' incorrectly implements interface '" <> render target <> "'.")]
        else []
      invalid = if atBase then [] else implementsErrors env target
  in if A.null invalid then missing <> issues.errors else invalid

-- A constructor must initialize each required field on every path including
-- early returns. An exiting branch imposes no conditions on the continuation.
type Init = { assigned :: Boolean, exits :: Boolean, valid :: Boolean }

initialized :: String -> Array Stmt -> Boolean
initialized name statements =
  let end = foldl visit { assigned: false, exits: false, valid: true } statements
  in end.valid && (end.assigned || end.exits)
  where
  visit state stmt
    | state.exits = state
    | otherwise = case stmt of
        Expression (Binary _ "=" (Member _ (Identifier _ "this") key) _) | name == key -> state { assigned = true }
        Block body -> foldl visit state body
        Return _ _ -> state { valid = state.valid && state.assigned, exits = true }
        If condition yes no ->
          let a = foldl visit state yes
              b = foldl visit state no
          in case condition of
            Literal _ "true" TBoolean -> a
            Literal _ "false" TBoolean -> b
            _ -> { assigned: (a.assigned || a.exits) && (b.assigned || b.exits)
                 , exits: a.exits && b.exits, valid: a.valid && b.valid }
        _ -> state

inferProperty :: Maybe ClassMember -> String -> Array Stmt -> Type
inferProperty ctor name body =
  let params = case ctor of
        Just {ty: TFunction _ ps _} -> ps
        _ -> []
      source = case _ of
        Expression (Binary _ "=" (Member _ (Identifier _ "this") key) value) | key == name ->
          case value of
            Literal _ _ ty -> Just ty
            Identifier _ n -> map _.ty (A.find (\p -> p.name == n) params)
            _ -> Just TAny
        _ -> Nothing
  in case A.mapMaybe source body of
    [] -> TInfer
    ts -> union ts

superErrors :: ClassDecl -> Maybe ClassMember -> Array Stmt -> Array Diagnostic
superErrors cls ctor body = case ctor of
  Just m | not cls.ambient && not (inferred cls.parent) ->
    let before = A.takeWhile (not <<< invokesSuper) body
        requiredCall = if A.length before == A.length body then
            [diagnostic m.at 2377 "Constructors for derived classes must contain a 'super' call."]
          else []
        access = case _ of
          Expression (Binary _ "=" (Member _ (Identifier at "this") _) _) ->
            Just (diagnostic at 17009 "'super' must be called before accessing 'this' in the constructor of a derived class.")
          _ -> Nothing
    in requiredCall <> A.mapMaybe access before
  _ -> []
  where
  invokesSuper (Expression (Call _ (Identifier _ "super") _ _)) = true
  invokesSuper _ = false
