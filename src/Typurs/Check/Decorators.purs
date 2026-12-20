module Typurs.Check.Decorators (validate) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.Calls (call, callSignatures)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Relation (Use(..), assignable, mismatch)
import Typurs.Check.Scope (Context, Typed, invalid)
import Typurs.Check.Standard as Standard
import Typurs.Check.Types (describeType, diagnostic, first, required, resolve, runtimeParameters)
import Typurs.Check.Validation (checkInstantiation, typeErrors)
import Typurs.Syntax (ClassDecl, ClassMember, Decorator, Diagnostic, Expr(..), FieldKind(..), Type(..))

type Evaluate = Context -> Use -> Int -> Type -> Expr -> Typed

type Signature =
  { target :: Type, context :: Type, replacement :: Type, code :: Int, label :: String }

-- Check both declarations and class expressions after inference. The
-- original member signature is needed even for private or overloaded
-- methods that are absent from the public instance shape.
validate :: Evaluate -> Context -> Context -> ClassDecl -> Array Diagnostic
validate check env local cls = case Map.lookup cls.name local.values of
  Nothing -> [diagnostic cls.at 90001 "Typurs could not determine the decorated class type."]
  Just binding ->
    let ctor = binding.ty
        whole = { target: ctor, context: Standard.ref "ClassDecoratorContext" [ctor]
                , replacement: ctor, code: 1238, label: "class" }
        member m
          | A.null m.decorators = []
          | otherwise =
              let receiver = if m.isStatic then ctor else Shape.reference cls
              in checkDecorators check local local (memberSignature receiver m) m.decorators
    in checkDecorators check env local whole cls.decorators <> A.concatMap member cls.members

memberSignature :: Type -> ClassMember -> Signature
memberSignature receiver m =
  let value = Shape.propertyType m
      args = [receiver, value]
      key = case m.computed of
        TInfer | m.numeric -> TLiteral m.name TNumber
        TInfer -> TLiteral (show m.name) TString
        ty -> ty
      literal name b = Standard.field NamedKey name (TLiteral (show b) TBoolean)
      detail = TObject [ Standard.field NamedKey "name" key
                       , literal "private" (m.access == "private-id"), literal "static" m.isStatic ]
      context name = TIntersection [Standard.ref name args, detail]
      method name fn = { code: 1241, label: "method", target: fn, replacement: fn, context: context name }
  in case m.accessor of
    "get" -> method "ClassGetterDecoratorContext" (Standard.fn [] [] value)
    "set" -> method "ClassSetterDecoratorContext" (Standard.fn [value] [] TVoid)
    "accessor" -> { code: 1240, label: "property", context: context "ClassAccessorDecoratorContext"
                  , target: Standard.ref "ClassAccessorDecoratorTarget" args
                  , replacement: Standard.ref "ClassAccessorDecoratorResult" args }
    _ | m.method -> method "ClassMethodDecoratorContext" value
    _ -> { code: 1240, label: "property", context: context "ClassFieldDecoratorContext"
         , target: TUndefined, replacement: Standard.receiverFunction receiver [value] value }

-- Decorator applications share inference and overload selection with
-- ordinary calls. A void result keeps the original implementation.
checkDecorators :: Evaluate -> Context -> Context -> Signature -> Array Decorator -> Array Diagnostic
checkDecorators check env complete spec = A.concatMap inspect
  where
  context = spec.context
  target = spec.target
  hint = Standard.fn [target, context] [] TInfer
  inspect d =
    let at = d.at + 1
        expression = case d.value of
          Arrow _ _ _ _ _ _ -> check env Assignment (-1) hint d.value
          _ -> check env Assignment (-1) TInfer d.value
        value = if A.null d.typeArgs then { ty: expression.ty, errors: [] } else
          checkInstantiation env.defs (resolve env.defs expression.ty) d.typeArgs
        typeIssues = A.concatMap (typeErrors env.defs <<< _.ty) d.typeArgs
        args = [Identifier at "#target", Identifier d.at "#context"]
        signatures = callSignatures env.defs value.ty
        parameters (TFunction _ ps _) = runtimeParameters ps
        parameters _ = [Standard.param false target, Standard.param false context]
        -- TS supplies one or two arguments per candidate. A decorator
        -- accepting just the target competes with two-parameter overloads.
        trial ty =
          let ps = parameters ty
              count = if A.length ps < 2 && not (A.any _.rest ps) then 1 else 2
          in call complete evaluate at ty [] (A.take count args)
        evaluate expected arg =
          let ty = if first arg == at then target else context
          in { ty, errors: mismatch complete.defs Argument at ty expected }
        result = if A.null signatures then trial value.ty else
          foldl (\prior ty -> if A.null prior.errors then prior else trial ty)
            (invalid (signature at)) signatures
        signature site = diagnostic site spec.code ("Unable to resolve signature of " <> spec.label <> " decorator when called as an expression.")
    in typeIssues <> value.errors <> case unit of
      _ | not (A.null expression.errors) -> expression.errors
        | not d.grouped && not (A.null signatures) && A.all (A.null <<< parameters) signatures -> [diagnostic d.at 1329
            ("'" <> d.name <> "' accepts too few arguments to be used as a decorator here. Did you mean to call it first and write '@" <> d.name <> "()'?")]
        | not (A.null signatures) && A.all (\ty -> required (parameters ty) > 2) signatures -> [signature d.at]
        | not (A.null result.errors) -> [signature at]
        | not (assignable complete.defs result.ty (TUnion [TVoid, spec.replacement])) ->
            [diagnostic at 1270 ("Decorator function return type '" <> describeType result.ty
              <> "' is not assignable to type 'void | " <> describeType spec.replacement <> "'.")]
        | otherwise -> []
