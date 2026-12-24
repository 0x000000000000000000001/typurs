module Typurs.Check.ObjectMembers (contextualThis, prepare, prepareWith, receiver, localValue, accessor) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.Check.Bindings (bindProperties)
import Typurs.Check.Classes (accessorErrors)
import Typurs.Check.ObjectKeys as Keys
import Typurs.Check.Library as Library
import Typurs.Check.Scope (Context, Typed, classArguments, bind, provisional)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr(..), Field, FieldKind(..), Property, Type(..))

type Infer = Context -> Expr -> Typed
type Member = { field :: Field, errors :: Array Diagnostic }

field :: Property -> Type -> Field
field p ty = { at: p.at, numeric: p.numeric, kind: Keys.kind p, name: p.name, optional: false, ty }

withSetter :: Boolean -> Type -> Field -> Field
withSetter getter write f = case f.kind of
  NamedKey -> f { kind = AccessorKey { getter, write, key: TInfer, otherAt: -1 } }
  ComputedKey _ key -> f { kind = AccessorKey { getter, write, key, otherAt: -1 } }
  _ -> f

-- A method has its own receiver. Arrow-valued properties instead capture
-- the enclosing receiver. Explicit this parameters win over both.
localValue :: Expr -> Expr
localValue value = case value of
  Arrow at names params result spec body | spec.dynamicThis ->
    case A.head params of
      Just p | p.name == "this" -> value
      _ -> Arrow at names params result (spec { dynamicThis = false }) body
  _ -> value

receiver :: Context -> Context -> Boolean -> Type -> Expr -> Context
receiver _ scope isMethod expected (Arrow at _ _ _ spec _) | spec.dynamicThis =
  -- A this parameter in the contextual signature takes precedence over
  -- a marker on the object. A local annotation still wins in localValue.
  -- Object literal methods cannot refer to an enclosing class's polymorphic this type,
  -- and shorthand methods may reference 'super'.
  let cleaned = scope { defs = Map.delete "this" scope.defs }
      withSuper = if isMethod then bind cleaned at "super" "super" TAny true else cleaned
      nonNullish t = case resolve withSuper.defs t of
        TUnion arms -> case A.filter (\a -> case resolve withSuper.defs a of
          TUndefined -> false
          TNull -> false
          _ -> true) arms of
          [one] -> resolve withSuper.defs one
          _ -> TUnion arms
        other -> other
  in case nonNullish expected of
    TFunction _ ps _ | Just p <- A.head ps, p.name == "this" ->
      bind withSuper at "this" "this" p.ty true
    _ -> withSuper
receiver env _ _ _ _ = env

-- Read the marker before ordinary resolution erases it to {}. Follow
-- only top-level components, never a marker inside a sibling property.
-- An alias argument belongs to the scope in which it was supplied.
contextualThis :: Definitions -> Type -> Maybe Type
contextualThis defs = visit Map.empty []
  where
  visit env path ty = case ty of
    TNamed _ name [] | Just (AliasArgument arg outer active) <- Map.lookup name env ->
      visit outer active arg
    TNamed _ "ThisType" [arg] | Library.isLibrary ty || not (Map.member "ThisType" defs) ->
      Just (materialize env arg.ty)
    TNamed _ name args | not (A.elem name path)
      , Just (AliasBody params body _ _ _) <- lookupType defs name ->
      visit (bindAliasArguments env path params args) (A.cons name path) body
    TIntersection ts -> A.findMap (visit env path) ts
    TUnion ts -> case A.mapMaybe (visit env path) ts of
      [] -> Nothing
      candidates -> Just (union candidates)
    _ -> Nothing

-- Build a receiver before entering a method. Never evaluate another
-- method body while computing its signature.
type Prepared = { scope :: Context, props :: Array Property
                , pairs :: Map.Map Int Property, errors :: Array Diagnostic }

prepare :: Context -> Infer -> Type -> Array Property -> Prepared
prepare env infer target = prepareWith env infer target Nothing

prepareWith :: Context -> Infer -> Type -> Maybe Type -> Array Property -> Prepared
prepareWith env infer target marker props =
  let { pairs, errors } = bindProperties props
      method p = case p.value of
        Arrow _ _ _ _ spec _ -> spec.dynamicThis
        _ -> false
      keep p = p.accessor /= "set" || not (Map.member p.at pairs)
      shape p = case p.value of
        Arrow _ names ps result spec _ -> case p.accessor of
          "get" ->
            let getter = field p (if inferred result then TAny else result)
            in case Map.lookup p.at pairs of
              Nothing -> copyReadonly true getter
              Just {value: Arrow _ _ [arg] _ _ _} | not (inferred arg.ty) -> withSetter true arg.ty getter
              _ -> getter
          "set" | Just arg <- A.head ps -> field p arg.ty
          _ -> field p (provisional spec names ps result)
        ObjectLit _ _ -> field p TAny
        ArrayLit _ _ -> field p TAny
        _ -> field p (widen (infer env p.value).ty)
  in case A.find method props of
    Nothing -> { scope: env, props, errors, pairs }
    Just firstMethod ->
      let visible = A.filter keep props
          -- A contextual receiver supplies the type of this, even for
          -- members not declared in the literal. Without a context use
          -- its provisional shape to break recursive inference.
          self = case marker of
            Just receiverType -> receiverType
            Nothing -> case resolve env.defs target of
              TInfer -> TObject (map shape visible)
              TUnknown -> TObject []
              TNonPrimitive -> TObject []
              TUnion arms ->
                let present = A.filter (\a -> case resolve env.defs a of
                      TUndefined -> false
                      TNull -> false
                      _ -> true) arms
                in if A.null present then target else union present
              _ -> target
          scope = classArguments (bind (env { values = Map.delete "super" env.values, dirtyValues = map (Set.insert "super") env.dirtyValues })
                     firstMethod.at "this" "this" self true) firstMethod.at true
      in { scope, props: visible, errors, pairs }

-- Infer one public property from the getter and setter in either order.
-- A type annotation on either half supplies the contextual type for the
-- unannotated half. Check both bodies even when only one field is exposed.
accessor :: Context -> Infer -> Map.Map Int Property -> Property -> Member
accessor scope infer pairs p =
  let signature value = case value of
        Arrow _ names ps result _ _ -> TFunction names ps result
        _ -> TInfer
      evaluate item value =
        let input = localValue value
            withSuper = bind (scope { defs = Map.delete "this" scope.defs }) item.at "super" "super" TAny true
            checked = infer withSuper input
            errors = accessorErrors { at: item.at, accessor: item.accessor, ty: signature item.value, value: item.value }
        in checked { errors = errors <> checked.errors }
      setter item contextual =
        let value = case item.value of
              Arrow at names [arg] result spec body | inferred arg.ty && not (inferred contextual) ->
                Arrow at names [arg { ty = contextual }] result spec body
              _ -> item.value
            checked = evaluate item value
            implicit = case signature value of
              TFunction _ [] _ -> true
              TFunction _ [arg] _ -> inferred arg.ty
              _ -> false
            missing = if implicit then [diagnostic item.at 7032 ("Property '" <> Keys.label item <>
              "' implicitly has type 'any', because its set accessor lacks a parameter type annotation.")] else []
            ty = case checked.ty of
              TFunction _ [arg] _ -> arg.ty
              _ -> TAny
        in { field: withSetter false ty (field item ty), errors: checked.errors <> missing }
  in if p.accessor == "set" then setter p TInfer
     else
       let pair = Map.lookup p.at pairs
           value = case p.value, pair of
             Arrow at names ps TInfer spec body, Just item
               | TFunction _ [arg] _ <- signature item.value, not (inferred arg.ty) ->
                 Arrow at names ps arg.ty (spec { at = at }) body
             _, _ -> p.value
           checked = evaluate p value
           ty = case checked.ty of
             TFunction _ _ result -> result
             _ -> TAny
           getter = field p ty
       in case pair of
         Nothing -> { field: copyReadonly true getter, errors: checked.errors }
         Just item ->
           let write = setter item ty
           in { field: withSetter true write.field.ty getter, errors: checked.errors <> write.errors }
