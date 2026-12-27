module Typurs.Check.Decorators (validate) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Calls (call, callSignatures)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Relation (Use(..), assignable, mismatch)
import Typurs.Check.Scope (findValue, Context, Typed, invalid)
import Typurs.Check.Standard as Standard
import Typurs.Check.Types (describeType, diagnostic, first, required, resolve, runtimeParameters)
import Typurs.Check.Validation (checkInstantiation, typeErrors)
import Typurs.Syntax (ClassDecl, ClassMember, Decorator, Diagnostic, Expr(..), FieldKind(..), Type(..))

type Evaluate = Context -> Use -> Int -> Type -> Expr -> Typed

type Signature =
  { target :: Type, context :: Type, replacement :: Type, code :: Int, label :: String }

type LegacySpec =
  { args :: Array Type, minArgs :: Int, replacement :: Maybe Type, code :: Int, label :: String }

-- Check both declarations and class expressions after inference. The
-- original member signature is needed even for private or overloaded
-- methods that are absent from the public instance shape.
validate :: Evaluate -> Context -> Context -> ClassDecl -> Array Diagnostic
validate check env local cls = case findValue cls.name local of
  Nothing -> [diagnostic cls.at 90001 "Typurs could not determine the decorated class type."]
  Just binding ->
    let ctor = binding.ty
    in if env.cold.experimentalDecorators then
         validateLegacy check env local cls ctor
       else
         let whole = { target: ctor, context: Standard.ref "ClassDecoratorContext" [ctor]
                     , replacement: ctor, code: 1238, label: "class" }
             member m =
               let memDiags
                     | A.null m.decorators = []
                     | otherwise =
                         let receiver = if m.isStatic then ctor else Shape.reference cls
                         in checkDecorators check local local (memberSignature receiver m) m.decorators
                   paramDiags = A.concatMap (\pd -> map (\d -> diagnostic d.at 1206 "Decorators are not valid here.") pd.decorators) m.paramDecorators
               in memDiags <> paramDiags
         in checkDecorators check env local whole cls.decorators <> A.concatMap member cls.members

memberKey :: ClassMember -> Type
memberKey m = case m.computed of
  TInfer | m.numeric -> TLiteral m.name TNumber
  TInfer -> TLiteral (show m.name) TString
  ty -> ty

validateLegacy :: Evaluate -> Context -> Context -> ClassDecl -> Type -> Array Diagnostic
validateLegacy check env local cls ctor =
  let inst = Shape.reference cls
      whole = { args: [ctor], minArgs: 1, replacement: Just ctor, code: 1238, label: "class" }
      member m =
        let target = if m.isStatic then ctor else inst
            key = memberKey m
            memDiags
              | A.null m.decorators = []
              | m.method || m.accessor == "get" || m.accessor == "set" =
                  let desc = Standard.ref "TypedPropertyDescriptor" [Shape.propertyType m]
                      spec = { args: [target, key, desc], minArgs: 2, replacement: Just desc, code: 1241, label: "method" }
                  in checkLegacy check local local spec m.decorators
              | otherwise =
                  let spec = { args: [target, key], minArgs: 2, replacement: Nothing, code: 1240, label: "property" }
                  in checkLegacy check local local spec m.decorators
            paramDiags
              | A.null m.paramDecorators = []
              | otherwise =
                  let pTarget = if m.constructor || m.isStatic then ctor else inst
                      pKey = if m.constructor then TUndefined else key
                      spec = { args: [pTarget, pKey, TNumber], minArgs: 3, replacement: Nothing, code: 1239, label: "parameter" }
                  in A.concatMap (\pd -> checkLegacy check local local spec pd.decorators) m.paramDecorators
        in memDiags <> paramDiags
  in checkLegacy check env local whole cls.decorators <> A.concatMap member cls.members

checkLegacy :: Evaluate -> Context -> Context -> LegacySpec -> Array Decorator -> Array Diagnostic
checkLegacy check env complete spec = A.concatMap inspect
  where
  maxArgs = A.length spec.args
  hint = Standard.fn spec.args [] TInfer
  argExprs at = A.mapWithIndex (\i _ -> Identifier at ("#arg" <> show i)) spec.args
  argType (Identifier _ "#arg0") = fromMaybe TAny (A.index spec.args 0)
  argType (Identifier _ "#arg1") = fromMaybe TAny (A.index spec.args 1)
  argType (Identifier _ "#arg2") = fromMaybe TAny (A.index spec.args 2)
  argType _ = TAny
  inspect d =
    let at = d.at + 1
        expression = case d.value of
          Arrow _ _ _ _ _ _ -> check env Assignment (-1) hint d.value
          _ -> check env Assignment (-1) TInfer d.value
        value = if A.null d.typeArgs then { ty: expression.ty, errors: [] } else
          checkInstantiation env.defs (resolve env.defs expression.ty) d.typeArgs
        typeIssues = A.concatMap (typeErrors env.defs <<< _.ty) d.typeArgs
        args = argExprs at
        signatures = callSignatures env.defs value.ty
        parameters (TFunction _ ps _) = runtimeParameters ps
        parameters _ = map (Standard.param false) spec.args
        trial ty =
          let ps = parameters ty
              count = if spec.minArgs < maxArgs && A.length ps == spec.minArgs && not (A.any _.rest ps)
                      then spec.minArgs else maxArgs
          in call complete evaluate at ty [] (A.take count args)
        evaluate expected arg =
          let ty = argType arg
          in { ty, errors: mismatch complete.defs Argument at ty expected }
        result = if A.null signatures then trial value.ty else
          foldl (\prior ty -> if A.null prior.errors then prior else trial ty)
            (invalid (signature at)) signatures
        signature site = diagnostic site spec.code ("Unable to resolve signature of " <> spec.label <> " decorator when called as an expression.")
    in typeIssues <> value.errors <> case unit of
      _ | not (A.null expression.errors) -> expression.errors
        | not d.grouped && not (A.null signatures) && A.all (A.null <<< parameters) signatures -> [diagnostic d.at 1329
            ("'" <> d.name <> "' accepts too few arguments to be used as a decorator here. Did you mean to call it first and write '@" <> d.name <> "()'?")]
        | not (A.null signatures) && A.all (\ty -> required (parameters ty) > maxArgs) signatures -> [signature d.at]
        | not (A.null result.errors) -> [signature at]
        | Just rep <- spec.replacement, not (assignable complete.defs result.ty (TUnion [TVoid, rep])) ->
            [diagnostic at 1270 ("Decorator function return type '" <> describeType result.ty
              <> "' is not assignable to type 'void | " <> describeType rep <> "'.")]
        | Nothing <- spec.replacement, not (assignable complete.defs result.ty TVoid) ->
            [diagnostic at 1271 ("Decorator function return type is '" <> describeType result.ty
              <> "' but is expected to be 'void' or 'any'.")]
        | otherwise -> []

memberSignature :: Type -> ClassMember -> Signature
memberSignature receiver m =
  let value = Shape.propertyType m
      args = [receiver, value]
      key = memberKey m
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
