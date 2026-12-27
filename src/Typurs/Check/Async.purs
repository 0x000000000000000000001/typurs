module Typurs.Check.Async (promise, constructor, member, fields, unwrap, recognized, isResolver) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Syntax (Diagnostic, Field, FieldKind(..), Param, Type(..), typeParam)

recognized :: String -> Boolean
recognized name = name == "Promise" || name == "PromiseLike"

applied :: String -> Type -> Type
applied name ty = TNamed (-1) name [{ at: -1, ty }]

promise :: Type -> Type
promise = applied "Promise"

input :: Type -> Type
input t = TUnion [t, applied "PromiseLike" t]

param :: String -> Type -> Param
param name ty = { pattern: Nothing, at: -1, name, ty, optional: false, rest: false }

opt :: String -> Type -> Param
opt name ty = (param name ty) { optional = true }

-- Keep the executor's resolve callback distinct for its arity diagnostic.
isResolver :: Param -> Boolean
isResolver p = p.at == -3

-- Reuse generic call inference for the constructor, combinators and
-- callbacks. Awaited is reduced after substituting the inferred arguments.
constructor :: Type
constructor =
  let t = TNamed (-1) "T" []
      generic = [typeParam (-1) "T"]
      awaited = applied "Awaited" t
      resolve = TFunction [] [(param "value" (input t)) { at = -3 }] TVoid
      reject = TFunction [] [opt "reason" TAny] TVoid
      executor = TFunction [] [param "resolve" resolve, param "reject" reject] TVoid
      signature = TFunction generic [param "executor" executor] (promise t)
      field kind name ty = { at: -1, kind, name, ty, numeric: false, optional: false }
      method = field MethodKey
      array output = TFunction generic [param "values" (TArray (input t))] (promise output)
      iterable output = TFunction generic [param "values" (TNamed (-2) "Iterable" [{ at: -1, ty: input t }])] (promise output)
      settledResult ty = TNamed (-2) "PromiseSettledResult" [{ at: -1, ty }]
      tupleParam = (typeParam (-1) "T") { constraint = TUnion [TReadonlyArray TUnknown, TTuple { at: -1, readonly: false, starts: [] } []] }
      tupleMapped = TMapped
        { at: -1, name: "P", keys: TKeyOf t, rename: TInfer, renameAt: -1
        , value: applied "Awaited" (TIndexed (-1) t (TNamed (-1) "P" []))
        , readonly: "-readonly", optional: "" }
      tupleSettledMapped = TMapped
        { at: -1, name: "P", keys: TKeyOf t, rename: TInfer, renameAt: -1
        , value: settledResult (applied "Awaited" (TIndexed (-1) t (TNamed (-1) "P" [])))
        , readonly: "-readonly", optional: "" }
      tupleAll = TFunction [tupleParam] [param "values" t] (promise tupleMapped)
      tupleAllSettled = TFunction [tupleParam] [param "values" t] (promise tupleSettledMapped)
  in TObject
    [ field ConstructKey "" signature
    , method "resolve" (TIntersection
        [ TFunction [] [] (promise TVoid)
        , TFunction generic [param "resolvedValue" (input t)] (promise awaited) ])
    , method "withResolvers" (TFunction generic [] (TNamed (-2) "PromiseWithResolvers" [{ at: -1, ty: t }]))
    , method "reject" (TFunction [(typeParam (-1) "T") { defaultType = TNever }] [opt "reason" TAny] (promise t))
    , method "all" (TIntersection [tupleAll, array (TArray awaited), iterable (TArray awaited)])
    , method "allSettled" (TIntersection [tupleAllSettled, array (TArray (settledResult awaited)), iterable (TArray (settledResult awaited))])
    , method "race" (TIntersection [array awaited, iterable awaited])
    , method "any" (TIntersection [array awaited, iterable awaited])
    ]

member :: (Type -> String) -> String -> Type -> String -> Maybe Type
member fresh kind t name =
  let key = fresh t
      u = TNamed (-1) key []
      other = fresh (TUnion [t,u])
      v = TNamed (-1) other []
      argument n defaultType = (typeParam (-1) n) { defaultType = defaultType }
      callback arg result = TUnion [TFunction [] [param "value" arg] (input result), TNull]
      output a b = applied kind (TUnion [a, b])
  in case name of
    "then" -> Just (TFunction [argument key t, argument other TNever]
      [opt "onfulfilled" (callback t u), opt "onrejected" (callback TAny v)] (output u v))
    "catch" | kind == "Promise" -> Just (TFunction [argument key TNever]
      [opt "onrejected" (callback TAny u)] (output t u))
    "finally" | kind == "Promise" -> Just (TFunction []
      [opt "onfinally" (TUnion [TFunction [] [] TVoid, TNull])] (promise t))
    _ -> Nothing

-- Standard lib.es5 / lib.es2015.promise / lib.es2018.promise interface members
-- for `implements Promise<T>` and `extends Promise<T>` checks.
fields :: String -> Type -> Array Field
fields kind t =
  let u = TNamed (-1) "TResult1" []
      v = TNamed (-1) "TResult2" []
      r = TNamed (-1) "TResult" []
      argP n def = (typeParam (-1) n) { defaultType = def }
      cb arg res = TUnion [TFunction [] [param "value" arg] (input res), TNull]
      mkField fk name ty = { at: -1, kind: fk, name, ty, numeric: false, optional: false }
      thenMethod = mkField MethodKey "then"
        (TFunction [argP "TResult1" t, argP "TResult2" TNever]
          [opt "onfulfilled" (cb t u), opt "onrejected" (cb TAny v)]
          (applied kind (TUnion [u, v])))
      catchMethod = mkField MethodKey "catch"
        (TFunction [argP "TResult" TNever]
          [opt "onrejected" (cb TAny r)]
          (promise (TUnion [t, r])))
      finallyMethod = mkField MethodKey "finally"
        (TFunction [] [opt "onfinally" (TUnion [TFunction [] [] TVoid, TNull])] (promise t))
      toStringTag = mkField (ComputedKey true (TUnique (-2) "Symbol.toStringTag")) "[Symbol.toStringTag]" TString
  in if kind == "Promise" then [thenMethod, catchMethod, finallyMethod, toStringTag]
     else [thenMethod]

-- The same recursive resolution is used for await, async returns and the
-- Awaited utility type. Keep a plain alias intact when it is not thenable.
-- A callable then must accept a fulfillment callback with a value parameter.
unwrap :: (Type -> Type) -> (Array Type -> Type) -> Int -> Int -> Type -> { ty :: Type, errors :: Array Diagnostic }
unwrap expand union at code = go 0 []
  where
  ok ty = { ty, errors: [] }
  fail n message = { ty: if code == 0 then TNever else TAny, errors: [{ at, site: -1, code: n, message }] }
  recursive = fail 1062 "Type is referenced directly or indirectly in the fulfillment callback of its own 'then' method."
  invalid = fail code (if code == 1320
    then "Type of 'await' operand must either be a valid promise or must not contain a callable 'then' member."
    else "The return type of an async function must either be a valid promise or must not contain a callable 'then' member.")
  callable ty = case expand ty of
    TFunction _ ps _ -> Just ps
    TUnion ts -> A.head (A.mapMaybe callable ts)
    TIntersection ts -> A.head (A.mapMaybe callable ts)
    _ -> Nothing
  unwrapObject depth seen ty fs = case A.find (\field -> field.name == "then") fs of
    Nothing -> Nothing
    Just f -> Just case callable f.ty of
      Nothing -> ok ty
      Just _ | A.elem f.at seen -> recursive
      Just ps -> case A.head ps >>= (callable <<< _.ty) of
        Just args | Just value <- A.head args -> go (depth + 1) (A.cons f.at seen) value.ty
        _ -> invalid
  findInIntersection depth seen orig d parts
    | d >= 16 = Nothing
    | otherwise = A.findMap (\part -> case expand part of
        TNamed _ name [p] | recognized name -> Just (go (depth + 1) seen p.ty)
        TObject fs -> unwrapObject depth seen orig fs
        TIntersection sub -> findInIntersection depth seen orig (d + 1) sub
        _ -> Nothing) parts
  go depth seen ty
    | depth >= 64 = recursive
    | otherwise =
        let next = go (depth + 1) seen
        in case expand ty of
          TNamed _ name [p] | recognized name -> next p.ty
          TUnion ts ->
            let results = map next ts
            in { ty: union (map _.ty results), errors: A.concatMap _.errors results }
          TObject fs -> case unwrapObject depth seen ty fs of
            Just res -> res
            Nothing -> ok ty
          TIntersection parts -> case findInIntersection depth seen ty 0 parts of
            Just res -> res
            Nothing -> ok ty
          _ -> ok ty
