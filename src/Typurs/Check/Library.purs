module Typurs.Check.Library
  ( global, reference, definition, isLibrary, owner, member, restType, isPredicate, hasOverloads ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Typurs.Syntax (typeParam, FieldKind(..), Field, Param, Type(..))

-- Signatures for the built-in subset. Negative source positions distinguish
-- library symbols from declarations in user code, including local shadows.
reference :: String -> Type
reference name = TNamed (-2) name []

isLibrary :: Type -> Boolean
isLibrary (TNamed at _ _) = at == -2
isLibrary _ = false

owner :: String -> Boolean
owner name = A.elem name ["Math", "Console", "RegExp", "ErrorOptions"] ||
  errorClass name || (CU.takeRight 11 name == "Constructor" && errorClass (CU.dropRight 11 name))

errorClass :: String -> Boolean
errorClass name = A.elem name
  ["Error", "EvalError", "RangeError", "ReferenceError", "SyntaxError", "TypeError", "URIError"]

field :: FieldKind -> String -> Type -> Boolean -> Field
field kind name ty optional = { at: -1, numeric: false, kind, name, ty, optional }

-- Keep the named instance as the call result, so emitted declarations retain
-- its public name. Structural checks expand the instance members on demand.
definition :: String -> Type
definition name
  | name == "ErrorOptions" = TObject [field NamedKey "cause" TUnknown true]
  | errorClass name = TObject
      [ field NamedKey "name" TString false, field NamedKey "message" TString false
      , field NamedKey "stack" TString true, field NamedKey "cause" TUnknown true ]
  | CU.takeRight 11 name == "Constructor" && errorClass (CU.dropRight 11 name) =
      errorValue (CU.dropRight 11 name)
  | otherwise = reference name

errorValue :: String -> Type
errorValue name =
  let instanceType = reference name
      args = [ (param "message" TString) { optional = true }
             , (param "options" (reference "ErrorOptions")) { optional = true } ]
      signature = TFunction [] args instanceType
      methods = if name == "Error" then [field MethodKey "isError" (fn [TUnknown] [] TBoolean) false] else []
  in TObject
       ([ field ClassKey "" signature false, field CallKey "" signature false
        , field NamedKey "prototype" instanceType false ] <> methods)

global :: String -> Maybe Type
global = case _ of
  "Math" -> Just (reference "Math")
  "console" -> Just (reference "Console")
  name | errorClass name -> Just (errorValue name)
  _ -> Nothing

param :: String -> Type -> Param
param name ty = {at: -1, name, ty, optional: false, rest: false}

restParam :: String -> Type -> Param
restParam name ty = (param name (TArray ty)) { rest = true }

restType :: Param -> Maybe Type
restType p = case p.ty of
  TArray element | p.rest -> Just element
  _ -> Nothing

isPredicate :: Param -> Boolean
isPredicate p = p.at == -1 && p.name == "predicate"

hasOverloads :: Param -> Type -> Int -> Int -> Boolean -> Boolean
hasOverloads p result argc code firstArg =
  -- The base Error has just one overload accepting options. Derived error
  -- constructors also inherit that overload from the base constructor.
  let choices = case result of
        TNamed _ "Error" [] -> argc <= 1
        TNamed _ name [] -> errorClass name
        _ -> false
  in p.at == -1 &&
     ((A.elem p.name ["predicate", "separator", "searchValue"] && code == 2345 && firstArg) ||
      (p.name == "message" && choices && A.elem code [2345, 2353, 2559]))

fn :: Array Type -> Array Type -> Type -> Type
fn required optional result =
  let arg ty = param "value" ty
  in TFunction [] (map arg required <> map (\t -> (arg t) { optional = true }) optional) result

variadic :: Type -> Type -> Type
variadic item result = TFunction [] [restParam "items" item] result

maybeType :: Type -> Type
maybeType t = TUnion [t, TUndefined]

member :: Type -> String -> Maybe Type
member receiver name = case receiver of
  TArray t -> arrayMember t name
  TString -> stringMember name
  TNumber | A.elem name ["toString", "toFixed", "toExponential", "toPrecision"] -> Just (fn [] [TNumber] TString)
  TNamed _ "Math" [] -> mathMember name
  TNamed _ "Console" [] -> consoleMember name
  TNamed _ "RegExp" [] -> case name of
    "test" -> Just (fn [TString] [] TBoolean)
    "source" -> Just TString
    "flags" -> Just TString
    _ | A.elem name ["global", "ignoreCase", "multiline", "sticky", "unicode"] -> Just TBoolean
    _ -> Nothing
  _ -> Nothing

mathMember :: String -> Maybe Type
mathMember = case _ of
  "random" -> Just (fn [] [] TNumber)
  name
    | A.elem name ["E", "LN10", "LN2", "LOG10E", "LOG2E", "PI", "SQRT1_2", "SQRT2"] -> Just TNumber
    | A.elem name ["min", "max", "hypot"] -> Just (variadic TNumber TNumber)
    | A.elem name ["atan2", "imul", "pow"] -> Just (fn [TNumber, TNumber] [] TNumber)
    | A.elem name
        [ "abs", "acos", "acosh", "asin", "asinh", "atan", "atanh", "cbrt"
        , "ceil", "clz32", "cos", "cosh", "exp", "expm1", "floor", "fround"
        , "log", "log10", "log1p", "log2", "round", "sign", "sin", "sinh"
        , "sqrt", "tan", "tanh", "trunc" ] -> Just (fn [TNumber] [] TNumber)
    | otherwise -> Nothing

consoleMember :: String -> Maybe Type
consoleMember name
  | A.elem name ["log", "warn", "error", "info", "debug", "trace", "group", "groupCollapsed"] = Just (variadic TAny TVoid)
  | A.elem name ["clear", "groupEnd"] = Just (fn [] [] TVoid)
  | A.elem name ["time", "timeEnd", "count", "countReset"] = Just (fn [] [TString] TVoid)
  | name == "assert" = Just (TFunction [] [(param "condition" TBoolean) { optional = true }, restParam "items" TAny] TVoid)
  | otherwise = Nothing

stringMember :: String -> Maybe Type
stringMember name = case name of
  "length" -> Just TNumber
  "at" -> Just (fn [TNumber] [] (maybeType TString))
  "charAt" -> Just (fn [TNumber] [] TString)
  "charCodeAt" -> Just (fn [TNumber] [] TNumber)
  "codePointAt" -> Just (fn [TNumber] [] (maybeType TNumber))
  "concat" -> Just (variadic TString TString)
  "repeat" -> Just (fn [TNumber] [] TString)
  "slice" -> Just (fn [] [TNumber, TNumber] TString)
  "split" -> Just (TFunction []
    [param "separator" (TUnion [TString, reference "RegExp"]), (param "limit" TNumber) { optional = true }]
    (TArray TString))
  _ | name == "replace" || name == "replaceAll" ->
    let pattern = param "searchValue" (TUnion [TString, reference "RegExp"])
        replacer = TFunction [] [param "substring" TString, restParam "args" TAny] TString
    in Just (TFunction [] [pattern, param "replaceValue" (TUnion [TString, replacer])] TString)
  _ | A.elem name ["substring", "substr"] -> Just (fn [TNumber] [TNumber] TString)
  _ | A.elem name ["padStart", "padEnd"] -> Just (fn [TNumber] [TString] TString)
  _ | A.elem name ["includes", "startsWith", "endsWith"] -> Just (fn [TString] [TNumber] TBoolean)
  _ | A.elem name ["indexOf", "lastIndexOf"] -> Just (fn [TString] [TNumber] TNumber)
  _ | A.elem name ["toLowerCase", "toUpperCase", "trim", "trimStart", "trimEnd", "toString"] -> Just (fn [] [] TString)
  _ -> Nothing

-- Generated type variables must not capture a free type parameter of the
-- array element, e.g. xs.map(...) inside a function taking xs: U[].
fresh :: Type -> String
fresh t = choose "U"
  where
  choose name = if occurs name t then choose (name <> "_") else name
  occurs name ty = case ty of
    TNamed _ n args -> n == name || A.any (occurs name <<< _.ty) args
    TArray sub -> occurs name sub
    TUnion ts -> A.any (occurs name) ts
    TIntersection ts -> A.any (occurs name) ts
    TObject fs -> A.any (\f -> occurs name f.ty) fs
    TFunction _ ps result -> A.any (\p -> occurs name p.ty) ps || occurs name result
    _ -> false

arrayMember :: Type -> String -> Maybe Type
arrayMember t name =
  let array = TArray t
      params = [param "value" t, param "index" TNumber, param "array" array]
      callback result = TFunction [] params result
      thisArg = (param "thisArg" TAny) { optional = true }
      predicate result = TFunction [] [param "predicate" (callback TUnknown), thisArg] result
      reduce acc = TFunction [] (A.cons (param "previous" acc) params) acc
  in case name of
    "length" -> Just TNumber
    "map" ->
      let n = fresh t
          u = TNamed (-1) n []
      in Just (TFunction [typeParam (-1) n] [param "callbackfn" (callback u), thisArg] (TArray u))
    "filter" -> Just (predicate array)
    "find" -> Just (predicate (maybeType t))
    "findLast" -> Just (predicate (maybeType t))
    _ | name == "findIndex" || name == "findLastIndex" ->
      Just (TFunction [] [param "callbackfn" (callback TUnknown), thisArg] TNumber)
    "some" -> Just (TFunction [] [param "callbackfn" (callback TUnknown), thisArg] TBoolean)
    "every" -> Just (predicate TBoolean)
    "forEach" -> Just (TFunction [] [param "callbackfn" (callback TVoid), thisArg] TVoid)
    _ | name == "reduce" || name == "reduceRight" ->
      let n = fresh t
          u = TNamed (-1) n []
      in Just (TIntersection
        [ TFunction [] [param "callbackfn" (reduce t)] t
        , TFunction [typeParam (-1) n] [param "callbackfn" (reduce u), param "initialValue" u] u ])
    "includes" -> Just (fn [t] [TNumber] TBoolean)
    "at" -> Just (fn [TNumber] [] (maybeType t))
    "join" -> Just (fn [] [TString] TString)
    "slice" -> Just (fn [] [TNumber, TNumber] array)
    _ | name == "reverse" || name == "toReversed" -> Just (fn [] [] array)
    _ | name == "sort" || name == "toSorted" -> Just (fn [] [fn [t, t] [] TNumber] array)
    "concat" -> Just (variadic (TUnion [t, array]) array)
    _ | A.elem name ["indexOf", "lastIndexOf"] -> Just (fn [t] [TNumber] TNumber)
    _ | A.elem name ["push", "unshift"] -> Just (variadic t TNumber)
    _ | A.elem name ["pop", "shift"] -> Just (fn [] [] (maybeType t))
    _ -> Nothing
