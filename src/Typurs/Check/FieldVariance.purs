module Typurs.Check.FieldVariance (dependency) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.Calls (callSignatures)
import Typurs.Check.ClassShape (constructSignatures, constructorType)
import Typurs.Check.Relation (assignable)
import Typurs.Check.Types (Definition(..), Definitions, inferred, instantiate, runtimeParameters, sameType, substitute)
import Typurs.Syntax (ClassDecl, ClassMember, Expr(..), Type(..), TypeParam)

measured :: TypeParam -> Boolean
measured p = p.modifier == "" || p.modifier == "const"

-- Preserve the identity of an instantiation through forwarding aliases.
reference :: Definitions -> Type -> Type
reference defs = follow []
  where
  follow path (TNamed _ name args)
    | not (A.elem name path)
    , Just (AliasBody ps body@(TNamed _ _ _) _ _ _) <- Map.lookup name defs =
        follow (A.cons name path) (substitute (instantiate ps (map _.ty args)) body)
  follow _ ty = ty

-- Comparing two instantiations of a generic type may require measuring
-- its variance. When a parameter flows straight into another generic,
-- measuring that parameter also reads the latter's instance members.
-- A comparison of the enclosing class itself starts a fresh measurement,
-- so only a nested measurement can re-enter a pending field inference.
readsInstance :: Definitions -> ClassDecl -> Array TypeParam -> Type -> Type -> Boolean
readsInstance defs cls local source target = case reference defs source, reference defs target of
  actual@(TNamed _ name _), expected@(TNamed _ key inputs)
    | name == key && name /= cls.name && not (A.null inputs)
    , not (sameType actual expected) || A.any (parameter local <<< _.ty) inputs
    , Just (AliasBody ps body _ _ _) <- Map.lookup name defs ->
        visit [name] (A.filter measured ps) body
  _, _ -> false
  where
  parameter params (TNamed _ key []) = A.any (\p -> p.name == key) params
  parameter _ _ = false
  visit path params ty =
    let nested = visit path params
        marked inputs ps = A.catMaybes (A.zipWith (\arg p ->
          if measured p && parameter params arg.ty then Just p else Nothing) inputs ps)
    in case ty of
      TNamed _ key inputs | key == cls.name -> not (A.null (marked inputs cls.params))
      TNamed _ key inputs
        | not (A.elem key path)
        , Just (AliasBody ps body _ _ _) <- Map.lookup key defs
        , active <- marked inputs ps, not (A.null active) ->
            visit (A.cons key path) active body
      TNamed _ _ inputs -> A.any (nested <<< _.ty) inputs
      TArray item -> nested item
      TReadonlyArray item -> nested item
      TTuple _ slots -> A.any nested slots
      TSlot _ _ _ _ item -> nested item
      TUnion parts -> A.any nested parts
      TIntersection parts -> A.any nested parts
      TObject fields -> A.any (nested <<< _.ty) fields
      TFunction names inputs result ->
        let unbound p = not (A.any (\n -> n.name == p.name) names)
            inside = visit path (A.filter unbound params)
        in inside result || A.any (inside <<< _.ty) inputs
      _ -> false

-- The first comparison that requests the enclosing class's variance
-- resolves its pending properties. Later checks reuse those results.
dependency :: Definitions -> ClassDecl -> (ClassMember -> Expr -> Type) -> Maybe Int
dependency defs cls evaluate
  | not (A.any measured cls.params) = Nothing
  | otherwise = map _.at (A.find circular cls.members)
  where
  circular m = not m.method && not m.isStatic && inferred m.ty && visit (evaluate m) true m.value
  visit infer root expression =
    let nested = visit infer false
        generic = case _ of
          TFunction _ ps _ -> A.any (case _ of
            { ty: TNamed _ name inputs } -> name /= cls.name && not (A.null inputs)
            _ -> false) ps
          _ -> false
        compares signatures args
          | not (A.any generic signatures) = false
          | otherwise =
              let actual = map infer args
                  candidate = case _ of
                    TFunction _ ps _ ->
                      let inputs = runtimeParameters ps
                      in A.length inputs == A.length actual &&
                        A.all identity (A.zipWith (\ty p -> assignable defs ty p.ty) actual inputs)
                    _ -> false
              in case A.find candidate signatures of
                Just (TFunction names ps _) ->
                  A.any identity (A.zipWith (\ty p -> readsInstance defs cls names ty p.ty) actual (runtimeParameters ps))
                _ -> false
        -- A bare non-generic call or assertion already supplies the
        -- declared result. Its arguments can be checked after inference.
        application signatures fn args = case signatures of
          [TFunction [] _ _] | root -> nested fn
          _ -> nested fn || compares signatures args || A.any nested args
    in case expression of
      Call _ fn _ args -> application (callSignatures defs (infer fn)) fn args
      New _ fn _ args -> application (constructSignatures (constructorType defs (infer fn))) fn args
      Member _ obj _ -> nested obj
      Index _ obj key -> nested obj || nested key
      Binary _ _ _ lhs rhs -> nested lhs || nested rhs
      Conditional _ test yes no -> nested test || nested yes || nested no
      Cast _ value _ -> not root && nested value
      Satisfies _ value _ -> nested value
      Instantiation _ value _ -> nested value
      Unary _ "await" value -> visit infer root value
      Unary _ _ value -> nested value
      Chain _ _ value -> visit infer root value
      Optional value -> nested value
      Spread _ value -> nested value
      ObjectLit _ props -> A.any (nested <<< _.value) props
      ArrayLit _ items -> A.any nested items
      Template _ parts -> A.any nested parts.values
      _ -> false
