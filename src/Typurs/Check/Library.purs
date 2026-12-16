module Typurs.Check.Library
  ( global, reference, definition, isLibrary, wrapper, owner, member, restType, isPredicate, isEnumeration, hasOverloads ) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Typurs.Check.Async as Async
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Web as Web
import Typurs.Syntax (typeParam, FieldKind(..), Field, Param, Type(..))

-- Signatures for the built-in subset. Negative source positions distinguish
-- library symbols from declarations in user code, including local shadows.
reference :: String -> Type
reference name = TNamed (-2) name []

isLibrary :: Type -> Boolean
isLibrary (TNamed at _ _) = at == -2
isLibrary _ = false

-- A conversion call returns the primitive. Construction produces a
-- distinct wrapper with the same prototype members and valueOf result.
wrapper :: String -> Maybe Type
wrapper = case _ of
  "String" -> Just TString
  "Number" -> Just TNumber
  "Boolean" -> Just TBoolean
  _ -> Nothing

conversions :: Array String
conversions = ["String", "Number", "Boolean", "StringConstructor", "NumberConstructor", "BooleanConstructor"]

owner :: String -> Boolean
owner name = A.elem name conversions || A.elem name ["Object", "SymbolConstructor", "ObjectConstructor", "PromiseConstructor", "Math", "Console", "RegExp", "RegExpMatchArray", "ErrorOptions"] ||
  errorClass name || A.elem name Standard.names || A.elem name TypedArrays.names || A.elem name Web.names || (CU.takeRight 11 name == "Constructor" && errorClass (CU.dropRight 11 name))

errorClass :: String -> Boolean
errorClass name = A.elem name
  ["Error", "EvalError", "RangeError", "ReferenceError", "SyntaxError", "TypeError", "URIError"]

field :: FieldKind -> String -> Type -> Boolean -> Field
field kind name ty optional = { at: -1, numeric: false, kind, name, ty, optional }

-- Keep the named instance as the call result, so emitted declarations retain
-- its public name. Structural checks expand the instance members on demand.
definition :: String -> Type
definition name
  | name == "Window" = globalObject
  | name == "RegExpMatchArray" = TIntersection [TArray TString, TObject
      [field NamedKey "index" TNumber true, field NamedKey "input" TString true
      ,field NamedKey "groups" (TObject [field (IndexKey false TString) "" TString false]) true]]
  | Just _ <- wrapper name = reference name
  | A.elem name conversions = conversion (CU.dropRight 11 name)
  | name == "SymbolConstructor" = Iterators.symbolConstructor
  | name == "Object" || name == "Function" = reference name
  | name == "ObjectConstructor" = objectConstructor
  | name == "PromiseConstructor" = Async.constructor
  | name == "ErrorOptions" = TObject [field NamedKey "cause" TUnknown true]
  | errorClass name = TObject
      [ field NamedKey "name" TString false, field NamedKey "message" TString false
      , field NamedKey "stack" TString true, field NamedKey "cause" TUnknown true ]
  | CU.takeRight 11 name == "Constructor" && errorClass (CU.dropRight 11 name) =
      errorValue (CU.dropRight 11 name)
  | A.elem name Standard.names = Standard.definition name
  | A.elem name TypedArrays.names = TypedArrays.definition name
  | otherwise = Web.definition name

conversion :: String -> Type
conversion name =
  let boxed = reference name
      convert t = field CallKey "" (fn [] [TAny] t) false
      method key ty = field MethodKey key ty false
      signatures = case name of
        "String" -> [convert TString, method "fromCharCode" (variadic TNumber TString), method "fromCodePoint" (variadic TNumber TString)]
        "Number" ->
          [convert TNumber, method "parseInt" (fn [TString] [TNumber] TNumber), method "parseFloat" (fn [TString] [] TNumber)]
          <> map (\key -> method key (fn [TUnknown] [] TBoolean)) ["isFinite", "isInteger", "isNaN", "isSafeInteger"]
          <> map (\key -> field ReadonlyKey key TNumber false)
               ["EPSILON", "MAX_SAFE_INTEGER", "MIN_SAFE_INTEGER", "MAX_VALUE", "MIN_VALUE", "NaN", "NEGATIVE_INFINITY", "POSITIVE_INFINITY"]
        _ -> [convert TBoolean]
  in TObject ([field ClassKey "" (fn [] [TAny] boxed) false, field ReadonlyKey "prototype" boxed false] <> signatures)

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

-- Preserve method signatures when accessed by an alias or a string key.
-- Enumeration has a generic dictionary/array-like overload and a fallback
-- for other non-null values. Assign combines up to three sources.
objectConstructor :: Type
objectConstructor =
  let method name ty = field MethodKey name ty false
      plain = TObject []
      input t = param "o" t
      one t result = TFunction [] [input t] result
      generic name = TNamed (-1) name []
      variable = generic "T"
      dictionary t = TObject [field (IndexKey false TString) "s" t false]
      arrayLike t = TObject [field NamedKey "length" TNumber false, field (IndexKey true TNumber) "n" t false]
      enumerate result = TIntersection
        [ TFunction [typeParam (-1) "T"] [input (TUnion [dictionary variable, arrayLike variable])] (TArray (result variable))
        , one plain (TArray (result TAny)) ]
      entries t = param "entries" (TNamed (-2) "Iterable" [{ at: -1, ty: t }])
      pair = TTuple true [TUnion [TString, TNumber, TSymbol], variable]
      assign names =
        let target = (typeParam (-1) "T") { constraint = plain }
            sources = map (typeParam (-1)) names
            args = map (\n -> param ("source" <> n) (generic n)) names
        in TFunction (A.cons target sources) (A.cons (param "target" variable) args)
             (TIntersection (A.cons variable (map generic names)))
  in TObject
       [ method "keys" (one plain (TArray TString))
       , method "values" (enumerate identity)
       , method "entries" (enumerate (\t -> TTuple false [TString, t]))
       , method "fromEntries" (TIntersection
          [ TFunction [(typeParam (-1) "T") { defaultType = TAny }] [entries pair] (dictionary variable)
          , TFunction [] [entries (TReadonlyArray TAny)] TAny ])
       , method "assign" (TIntersection
          [ assign ["U"], assign ["U", "V"], assign ["U", "V", "W"]
          , TFunction [] [param "target" TNonPrimitive, restParam "sources" TAny] TAny ])
       ]

isEnumeration :: Param -> Boolean
isEnumeration p = p.at == -1 && p.name == "o"

-- Reuse the existing value signatures for property access and for
-- structural checks such as typeof globalThis in declaration libraries.
-- References to the object itself remain lazy through the library marker.
globalObject :: Type
globalObject =
  let names = [ "globalThis", "window", "self", "Object", "Symbol", "Promise", "Math", "console"
              , "String", "Boolean", "Number", "parseInt", "parseFloat", "isFinite", "isNaN"
              , "Error", "RangeError", "ReferenceError", "EvalError", "SyntaxError", "TypeError", "URIError"
              , "fetch" ] <> Web.events <> Web.names <> Standard.names <> TypedArrays.names
      memberOf key = map (\ty -> field NamedKey key ty false) (global key)
  in TObject ([ field NamedKey "undefined" TUndefined false, field NamedKey "NaN" TNumber false
               , field NamedKey "Infinity" TNumber false ] <> A.mapMaybe memberOf names)

global :: String -> Maybe Type
global = case _ of
  name | A.elem name ["globalThis", "window", "self"] -> Just (reference "Window")
  "Symbol" -> Just (reference "SymbolConstructor")
  "Object" -> Just (reference "ObjectConstructor")
  "Promise" -> Just (reference "PromiseConstructor")
  "Math" -> Just (reference "Math")
  "console" -> Just (reference "Console")
  name | Just _ <- wrapper name -> Just (reference (name <> "Constructor"))
  "parseInt" -> Just (fn [TString] [TNumber] TNumber)
  "parseFloat" -> Just (fn [TString] [] TNumber)
  "isFinite" -> Just (fn [TNumber] [] TBoolean)
  "isNaN" -> Just (fn [TNumber] [] TBoolean)
  name | errorClass name -> Just (errorValue name)
  name | Just t <- Standard.global name -> Just t
  name | Just t <- TypedArrays.global name -> Just t
  name -> Web.global name

param :: String -> Type -> Param
param name ty = {at: -1, name, ty, optional: false, rest: false, pattern: Nothing}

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
     ((A.elem p.name ["predicate", "separator", "searchValue", "resolvedValue", "o"] && code == 2345 && firstArg) ||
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
member (TNamed pos kind []) name | pos == -2, Just primitive <- wrapper kind = member primitive name
member receiver name = case ownMember receiver name of
  Just t -> Just t
  Nothing -> inherited receiver name

-- Prototype operations are shared by dot, bracket and type-level lookups.
-- An explicitly declared property with the same spelling takes precedence.
inherited :: Type -> String -> Maybe Type
inherited receiver name = case receiver of
  TNull -> Nothing
  TUndefined -> Nothing
  TUnknown -> Nothing
  TVoid -> Nothing
  _ -> case name of
    "toString" -> Just (fn [] [] TString)
    "toLocaleString" -> Just (fn [] [] TString)
    "valueOf" -> Just (fn [] [] (case receiver of
      TString -> TString
      TBoolean -> TBoolean
      TNumber -> TNumber
      TSymbol -> TSymbol
      _ -> TNonPrimitive))
    "isPrototypeOf" -> Just (fn [TNonPrimitive] [] TBoolean)
    method | method == "hasOwnProperty" || method == "propertyIsEnumerable" ->
      Just (fn [TUnion [TString, TNumber, TSymbol]] [] TBoolean)
    _ -> Nothing

ownMember :: Type -> String -> Maybe Type
ownMember receiver name = case receiver of
  TNamed (-2) "Object" [] | name == "valueOf" -> Just (fn [] [] (reference "Object"))
  TNamed (-2) "Object" [] | name == "constructor" -> Just (reference "Function")
  TNamed _ kind [t] | Async.recognized kind -> Async.member fresh kind t.ty name
  TReadonlyArray t | not (A.elem name ["reverse", "sort", "push", "pop", "shift", "unshift"]) -> arrayMember t name
  TArray t -> arrayMember t name
  TString -> stringMember name
  TTemplate _ _ -> stringMember name
  TNamed (-3) _ _ -> stringMember name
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

-- ES2015 adds a second overload for objects implementing the well-known
-- symbol protocol. Its method receives the string being searched.
patternMethod :: String -> Type -> Type
patternMethod name result =
  let key = Iterators.symbol name
      method = field (ComputedKey false key) ("Symbol." <> name) (fn [TString] [] result) false
  in TIntersection [fn [TUnion [TString, reference "RegExp"]] [] result, fn [TObject [method]] [] result]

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
  "match" -> Just (patternMethod name (TUnion [reference "RegExpMatchArray", TNull]))
  "search" -> Just (patternMethod name TNumber)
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
    TTuple _ ts -> A.any (occurs name) ts
    TReadonlyArray sub -> occurs name sub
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
    "values" -> Just (Iterators.method "ArrayIterator" t)
    "keys" -> Just (Iterators.method "ArrayIterator" TNumber)
    "entries" -> Just (Iterators.method "ArrayIterator" (TTuple false [TNumber, t]))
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
