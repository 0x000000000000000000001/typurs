module Typurs.Check.Library
  ( global, namespace, globalNames, typeNames, parent, stringKeys, arrayKeys, arrayMember, fresh, reference, definition, functionFields, isLibrary, wrapper, owner, member, memberWith, restType, isPredicate, isEnumeration, hasOverloads, bindCall ) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Typurs.Check.Async as Async
import Typurs.Check.Standard as Standard
import Typurs.Check.Intl as Intl
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Web as Web
import Typurs.NameIndex as Names
import Typurs.Syntax (syntheticTuple, typeParam, FieldKind(..), Field, Param, Type(..))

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
  "BigInt" -> Just TBigInt
  "Symbol" -> Just TSymbol
  "Boolean" -> Just TBoolean
  _ -> Nothing

conversions :: Array String
conversions = ["BigInt", "BigIntConstructor", "Symbol", "String", "Number", "Boolean", "StringConstructor", "NumberConstructor", "BooleanConstructor"]

errorClasses :: Array String
errorClasses =
  ["Error", "EvalError", "RangeError", "ReferenceError", "SyntaxError", "TypeError", "URIError", "AggregateError"]

ownerIndex :: Names.Index Unit
ownerIndex = Names.fromKeys
  (conversions
    <> ["ImportMeta", "ImportCallOptions", "ImportAttributes", "ImportAssertions", "TemplateStringsArray", "IArguments", "Object", "Function", "FunctionConstructor", "SymbolConstructor", "IteratorConstructor", "ObjectConstructor", "ArrayConstructor", "PromiseConstructor", "Math", "Console", "RegExp", "RegExpConstructor", "RegExpMatchArray", "RegExpExecArray", "RegExpIndicesArray", "PropertyKey", "ErrorOptions"]
    <> errorClasses
    <> map (\n -> n <> "Constructor") errorClasses
    <> map (\n -> "Intl." <> n) Intl.names
    <> Standard.names
    <> TypedArrays.names
    <> Web.names)

owner :: String -> Boolean
owner name = Names.member name ownerIndex

errorClass :: String -> Boolean
errorClass name = A.elem name errorClasses

field :: FieldKind -> String -> Type -> Boolean -> Field
field kind name ty optional = { at: -1, numeric: false, kind, name, ty, optional }

-- Keep the named instance as the call result, so emitted declarations retain
-- its public name. Structural checks expand the instance members on demand.
definition :: String -> Type
definition name
  | name == "Window" = globalObject
  | name == "ImportMeta" = TObject
      [ field NamedKey "url" TString false
      , field MethodKey "resolve" (fn [TString] [] TString) false ]
  | name == "ImportCallOptions" = TObject
      [ field NamedKey "with" (reference "ImportAttributes") true
      , field NamedKey "assert" (reference "ImportAssertions") true ]
  | name == "ImportAttributes" || name == "ImportAssertions" =
      TObject [field (IndexKey false TString) "key" TString false]
  | name == "TemplateStringsArray" = TIntersection
      [ TReadonlyArray TString, TObject [field ReadonlyKey "raw" (TReadonlyArray TString) false] ]
  | name == "IArguments" = TObject
      [ field NamedKey "length" TNumber false
      , field NamedKey "callee" (reference "Function") false
      , field (IndexKey false TNumber) "index" TAny false
      , field (ComputedKey false Iterators.key) "Symbol.iterator" (Iterators.method "ArrayIterator" TAny) false ]
  | name == "PropertyKey" = TUnion [TString, TNumber, TSymbol]
  | name == "RegExpConstructor" = regexpValue
  | name == "RegExp" = regexpInstance
  | name == "RegExpMatchArray" || name == "RegExpExecArray" =
      let optional = name == "RegExpMatchArray"
          groups = TObject [field (IndexKey false TString) "" TString false]
      in TIntersection [TArray TString, TObject
          [ field NamedKey "index" TNumber optional, field NamedKey "input" TString optional
          , field NamedKey "0" TString false, field NamedKey "groups" groups true
          , field NamedKey "indices" (reference "RegExpIndicesArray") true ]]
  | name == "RegExpIndicesArray" =
      let pair = syntheticTuple false [TNumber, TNumber]
          groups = TObject [field (IndexKey false TString) "" pair false]
      in TIntersection [TArray (maybeType pair), TObject [field NamedKey "groups" groups true]]
  | Just _ <- wrapper name = reference name
  | name == "BigIntConstructor" =
      let convert = fn [TUnion [TString, TNumber, TBigInt, TBoolean]] [] TBigInt
          narrow = fn [TNumber, TBigInt] [] TBigInt
      in TObject [field CallKey "" convert false, field ReadonlyKey "prototype" (reference "BigInt") false
                 ,field MethodKey "asIntN" narrow false, field MethodKey "asUintN" narrow false]
  | A.elem name conversions = conversion (CU.dropRight 11 name)
  | name == "SymbolConstructor" = Iterators.symbolConstructor
  | name == "IteratorConstructor" = Iterators.constructor
  | name == "Object" || name == "Function" = reference name
  | name == "FunctionConstructor" =
      let ty = reference "Function"
          signature = variadic TString ty
      in TObject [field CallKey "" signature false, field ClassKey "" signature false, field ReadonlyKey "prototype" ty false]
  | name == "ObjectConstructor" = objectConstructor
  | name == "ArrayConstructor" = arrayConstructor
  | Intl.owner name = Intl.definition name
  | name == "PromiseConstructor" = Async.constructor
  | name == "ErrorOptions" = TObject [field NamedKey "cause" TUnknown true]
  | errorClass name = TObject
      ([ field NamedKey "name" TString false, field NamedKey "message" TString false
       , field NamedKey "stack" TString true, field NamedKey "cause" TUnknown true ]
       <> if name == "AggregateError" then [field NamedKey "errors" (TArray TAny) false] else [])
  | CU.takeRight 11 name == "Constructor" && errorClass (CU.dropRight 11 name) =
      errorValue (CU.dropRight 11 name)
  | A.elem name Standard.names = Standard.definition name
  | A.elem name TypedArrays.names = TypedArrays.definition name
  | otherwise = Web.definition name

regexpValue :: Type
regexpValue =
  let instanceTy = reference "RegExp"
      signature = TFunction []
        [param "pattern" (TUnion [instanceTy, TString]), (param "flags" TString) { optional = true }] instanceTy
  in TObject
       [ field ClassKey "" signature false, field CallKey "" signature false
       , field ReadonlyKey "prototype" instanceTy false
       , field MethodKey "escape" (fn [TString] [] TString) false ]

matchIterator :: Type
matchIterator = Standard.ref "RegExpStringIterator" [reference "RegExpExecArray"]

regexpInstance :: Type
regexpInstance =
  let flag key = field ReadonlyKey key TBoolean false
  in TObject
       ([ field MethodKey "exec" (fn [TString] [] (TUnion [reference "RegExpExecArray", TNull])) false
        , field (ComputedKey false (Iterators.symbol "matchAll")) "Symbol.matchAll" (fn [TString] [] matchIterator) false
        , field MethodKey "test" (fn [TString] [] TBoolean) false
        , field MethodKey "compile" (fn [TString] [TString] (reference "RegExp")) false
        , field ReadonlyKey "source" TString false, field ReadonlyKey "flags" TString false
        , field NamedKey "lastIndex" TNumber false
        ] <> map flag ["global", "ignoreCase", "multiline", "sticky", "unicode", "dotAll", "hasIndices", "unicodeSets"])

conversion :: String -> Type
conversion name =
  let boxed = reference name
      convert t = field CallKey "" (fn [] [TAny] t) false
      method key ty = field MethodKey key ty false
      signatures = case name of
        "String" ->
          let template = TObject [field NamedKey "raw" (TReadonlyArray TString) false]
              raw = TFunction [] [param "template" template, restParam "substitutions" TAny] TString
          in [convert TString, method "fromCharCode" (variadic TNumber TString), method "fromCodePoint" (variadic TNumber TString), method "raw" raw]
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
      baseArgs = [ (param "message" TString) { optional = true }
                 , (param "options" (reference "ErrorOptions")) { optional = true } ]
      args = if name == "AggregateError"
             then A.cons (param "errors" (Standard.ref "Iterable" [TAny])) baseArgs
             else baseArgs
      signature = TFunction [] args instanceType
      methods = if name == "Error" then [field MethodKey "isError" (fn [TUnknown] [] TBoolean) false] else []
  in TObject
       ([ field ClassKey "" signature false, field CallKey "" signature false
        , field NamedKey "prototype" instanceType false ] <> methods)

-- Array and new Array share overloads. A numeric singleton specifies the
-- initial length, while the variadic form infers the type of the elements.
arrayConstructor :: Type
arrayConstructor =
  let p = typeParam (-1) "T"
      t = TNamed (-1) "T" []
      lengthArg = (param "arrayLength" TNumber) { optional = true }
      items = TFunction [p] [restParam "items" t] (TArray t)
      overloads kind =
        [ field kind "" (TFunction [p { defaultType = TAny }] [lengthArg] (TArray t)) false
        , field kind "" items false ]
      test = TFunction [] [param "arg" TAny] (TPredicate (-1) "arg" 0 false (TArray TAny))
      arrayLike = TObject [field ReadonlyKey "length" TNumber false, field (IndexKey true TNumber) "n" t false]
      output = TNamed (-1) "U" []
      fromSignatures names input element =
        let source = param "arrayLike" input
            callback = param "mapfn" (fn [element, TNumber] [] output)
            thisArg = (param "thisArg" TAny) { optional = true }
        in [ TFunction names [source] (TArray element)
           , TFunction (A.snoc names (typeParam (-1) "U")) [source, callback, thisArg] (TArray output) ]
      from = TIntersection
        (fromSignatures [p] (TReadonlyArray t) t <>
         fromSignatures [] TString TString <>
         fromSignatures [p] arrayLike t <>
         fromSignatures [p] (Standard.ref "Iterable" [t]) t)
  in TObject (overloads ClassKey <> overloads CallKey <>
       [ field ReadonlyKey "prototype" (TArray TAny) false
       , field MethodKey "isArray" test false
       , field MethodKey "of" items false
       , field MethodKey "from" from false ])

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
      pair = syntheticTuple true [TUnion [TString, TNumber, TSymbol], variable]
      assign names =
        let target = (typeParam (-1) "T") { constraint = plain }
            sources = map (typeParam (-1)) names
            args = map (\n -> param ("source" <> n) (generic n)) names
        in TFunction (A.cons target sources) (A.cons (param "target" variable) args)
             (TIntersection (A.cons variable (map generic names)))
      -- Object(value) performs a conversion, while constructing it
      -- always produces a value with the Object instance type.
      conversion result = TFunction [] [(param "value" TAny) { optional = true }] result
      instanceTy = reference "Object"
      descriptor = reference "PropertyDescriptor"
      descriptors = reference "PropertyDescriptorMap"
      proto = TUnion [TNonPrimitive,TNull]
      key = TUnion [TString,TNumber,TSymbol]
      genericTarget args = TFunction [typeParam (-1) "T"]
        (A.cons (param "target" variable) (map (param "descriptor") args)) variable
      readonly = TNamed (-1) "Readonly" [{at: -1, ty: variable}]
      freeze = TFunction [typeParam (-1) "T"] [param "freezeTarget" variable] readonly
      groupBy =
        let k = generic "K"
            record = TNamed (-1) "Record" [{ at: -1, ty: k },{ at: -1, ty: TArray variable }]
            partial = TNamed (-1) "Partial" [{ at: -1, ty: record }]
            names = [(typeParam (-1) "K") { constraint = key },typeParam (-1) "T"]
            callback = fn [variable,TNumber] [] k
        in TFunction names [param "items" (Standard.ref "Iterable" [variable]),param "keySelector" callback] partial
  in TObject
       [ field ClassKey "" (conversion instanceTy) false
       , field CallKey "" (conversion TAny) false
       , field ReadonlyKey "prototype" instanceTy false
       , method "create" (TIntersection [fn [proto] [] TAny, fn [proto,descriptors] [] TAny])
       , method "getPrototypeOf" (fn [TAny] [] TAny)
       , method "setPrototypeOf" (fn [TAny,proto] [] TAny)
       , method "getOwnPropertyDescriptor" (fn [TAny,key] [] (maybeType descriptor))
       , method "getOwnPropertyDescriptors"
           (let tp = typeParam (-1) "T"
                t = TNamed (-1) "T" []
                mapped = TMapped { at: -1, name: "P", keys: TKeyOf t, rename: TInfer, renameAt: -1
                                 , value: Standard.ref "TypedPropertyDescriptor" [TIndexed (-1) t (TNamed (-1) "P" [])]
                                 , readonly: "", optional: "" }
                idx = TObject [field (IndexKey false TString) "x" descriptor false]
            in TFunction [tp] [param "target" t] (TIntersection [mapped, idx]))
       , method "getOwnPropertyNames" (fn [TAny] [] (TArray TString))
       , method "getOwnPropertySymbols" (fn [TAny] [] (TArray TSymbol))
       , method "defineProperty" (genericTarget [key,descriptor])
       , method "defineProperties" (genericTarget [descriptors])
       , method "preventExtensions" (genericTarget [])
       , method "seal" (genericTarget [])
       , method "freeze" freeze
       , method "isFrozen" (fn [TAny] [] TBoolean)
       , method "isSealed" (fn [TAny] [] TBoolean)
       , method "isExtensible" (fn [TAny] [] TBoolean)
       , method "is" (fn [TAny,TAny] [] TBoolean)
       , method "hasOwn" (fn [TNonPrimitive,key] [] TBoolean)
       , method "groupBy" groupBy
       , method "keys" (one plain (TArray TString))
       , method "values" (enumerate identity)
       , method "entries" (enumerate (\t -> syntheticTuple false [TString, t]))
       , method "fromEntries" (TIntersection
          [ TFunction [(typeParam (-1) "T") { defaultType = TAny }] [entries pair] (dictionary variable)
          , TFunction [] [entries (TReadonlyArray TAny)] TAny ])
       , method "assign" (TIntersection
          [ assign ["U"], assign ["U", "V"], assign ["U", "V", "W"]
          , TFunction [] [param "target" TNonPrimitive, restParam "sources" TAny] TAny ])
       ]

-- Reflect is a value namespace. Keep the precise signatures first so
-- the permissive overloads are used only when an invocation fails them.
reflect :: Type
reflect =
  let method name ty = field MethodKey name ty false
      variable name = TNamed (-1) name []
      target = variable "T"
      key = variable "P"
      keys = TUnion [TString, TNumber, TSymbol]
      propertyParams =
        [ (typeParam (-1) "T") { constraint = TNonPrimitive }
        , (typeParam (-1) "P") { constraint = keys } ]
      property = TConditional "P" key (TKeyOf target) (TIndexed (-1) target key) TAny
      access extra output = TFunction propertyParams
        ([param "target" target, param "propertyKey" key] <> extra) output
      receiver t = (param "receiver" t) { optional = true }
      args = (typeParam (-1) "A") { constraint = TReadonlyArray TAny }
      rest = (param "args" (variable "A")) { rest = true }
      list = param "argumentsList" (Standard.ref "Readonly" [variable "A"])
      result = variable "R"
      returns = typeParam (-1) "R"
      callable = TFunction [] [param "this" target, rest] result
      constructor p t = TObject [field ClassKey "" (TFunction [] [p] t) false]
      newTarget = (param "newTarget" (constructor ((param "args" TAny) { rest = true }) TAny)) { optional = true }
      arrayLike = Standard.ref "ArrayLike" [TAny]
      function = reference "Function"
      descriptor = TIntersection [reference "PropertyDescriptor", Standard.ref "ThisType" [TAny]]
      proto = TUnion [TNonPrimitive, TNull]
  in TObject
       [ method "apply" (TIntersection
          [ TFunction [typeParam (-1) "T", args, returns]
              [param "target" callable, param "thisArgument" target, list] result
          , fn [function, TAny, arrayLike] [] TAny ])
       , method "construct" (TIntersection
          [ TFunction [args, returns] [param "target" (constructor rest result), list, newTarget] result
          , fn [function, arrayLike] [function] TAny ])
       , method "defineProperty" (fn [TNonPrimitive, keys, descriptor] [] TBoolean)
       , method "deleteProperty" (fn [TNonPrimitive, keys] [] TBoolean)
       , method "get" (access [receiver TUnknown] property)
       , method "getOwnPropertyDescriptor" (access [] (maybeType (Standard.ref "TypedPropertyDescriptor" [property])))
       , method "getPrototypeOf" (fn [TNonPrimitive] [] proto)
       , method "has" (fn [TNonPrimitive, keys] [] TBoolean)
       , method "isExtensible" (fn [TNonPrimitive] [] TBoolean)
       , method "ownKeys" (fn [TNonPrimitive] [] (TArray (TUnion [TString, TSymbol])))
       , method "preventExtensions" (fn [TNonPrimitive] [] TBoolean)
       , method "set" (TIntersection
          [ access [param "value" property, receiver TAny] TBoolean
          , fn [TNonPrimitive, keys, TAny] [TAny] TBoolean ])
       , method "setPrototypeOf" (fn [TNonPrimitive, proto] [] TBoolean)
       ]

isEnumeration :: Param -> Boolean
isEnumeration p = p.at == -1 && p.name == "o"

-- Reuse the existing value signatures for property access and for
-- structural checks such as typeof globalThis in declaration libraries.
-- References to the object itself remain lazy through the library marker.
-- Type annotations may refer to a type-only library symbol. Globals
-- with no type facet (e.g. console) must not compete with type names.
typeNames :: Array String
typeNames =
  [ "Array", "ReadonlyArray", "Promise", "PromiseLike", "Awaited", "Record", "Pick", "Omit", "Partial"
  , "Required", "Readonly", "Parameters", "ReturnType", "InstanceType", "ConstructorParameters", "ThisParameterType"
  , "NonNullable", "NoInfer", "ThisType", "Extract", "Exclude", "Capitalize", "Uncapitalize", "Uppercase", "Lowercase"
  , "Error", "RangeError", "ReferenceError", "EvalError", "SyntaxError", "TypeError", "URIError", "AggregateError"
  , "Symbol", "Object", "Function", "RegExp", "Math", "Console", "PropertyKey", "ErrorOptions" ]
  <> conversions <> Standard.names <> Web.names <> TypedArrays.names <> Iterators.names

globalNames :: Array String
globalNames = case globalObject of
  TObject fs -> map _.name fs
  _ -> []

globalObject :: Type
globalObject =
  let names = [ "globalThis", "window", "self", "Object", "Function", "Array", "Symbol", "Iterator", "Promise", "Intl", "Reflect", "Proxy", "Math", "console"
              , "String", "Boolean", "Number", "BigInt", "RegExp", "eval", "encodeURI", "encodeURIComponent", "decodeURI", "decodeURIComponent", "parseInt", "parseFloat", "isFinite", "isNaN"
              , "Error", "RangeError", "ReferenceError", "EvalError", "SyntaxError", "TypeError", "URIError", "AggregateError"
              , "alert", "fetch", "crypto", "localStorage", "sessionStorage", "document", "btoa", "atob" ] <> Web.events <> Web.timers <> Web.names <> Standard.names <> TypedArrays.names
      memberOf key = map (\ty -> field (if key == "globalThis" then ReadonlyKey else NamedKey) key ty false) (global key)
  in TObject ([ field NamedKey "undefined" TUndefined false, field NamedKey "NaN" TNumber false
               , field NamedKey "Infinity" TNumber false ] <> Web.eventTarget <> A.mapMaybe memberOf names)

-- Ordinary references preserve a constructor's public type name for
-- declaration emit. Class heritage needs its construct signatures.
parent :: String -> Maybe Type
parent name = case global name of
  Just (TNamed (-2) key []) -> Just (definition key)
  value -> value

-- Ambient namespaces contribute both a global value and a scope for
-- qualified references and import assignments, but no instance type.
namespace :: String -> Maybe Type
namespace = case _ of
  "Reflect" -> Just reflect
  "Intl" -> Just Intl.global
  _ -> Nothing

global :: String -> Maybe Type
global = case _ of
  "globalThis" -> Just (TQuery (-2) "globalThis" [])
  name | A.elem name ["window", "self"] -> Just (reference "Window")
  "Symbol" -> Just (reference "SymbolConstructor")
  "Iterator" -> Just (reference "IteratorConstructor")
  "Object" -> Just (reference "ObjectConstructor")
  "Function" -> Just (reference "FunctionConstructor")
  "Array" -> Just (reference "ArrayConstructor")
  name | Just value <- namespace name -> Just value
  "Promise" -> Just (reference "PromiseConstructor")
  "Math" -> Just (reference "Math")
  "console" -> Just (reference "Console")
  name | Just _ <- wrapper name -> Just (reference (name <> "Constructor"))
  "RegExp" -> Just (reference "RegExpConstructor")
  "eval" -> Just (fn [TString] [] TAny)
  "encodeURI" -> Just (fn [TString] [] TString)
  "encodeURIComponent" -> Just (fn [TUnion [TString, TNumber, TBoolean]] [] TString)
  "decodeURI" -> Just (fn [TString] [] TString)
  "decodeURIComponent" -> Just (fn [TString] [] TString)
  "parseInt" -> Just (fn [TString] [TNumber] TNumber)
  "parseFloat" -> Just (fn [TString] [] TNumber)
  "isFinite" -> Just (fn [TNumber] [] TBoolean)
  "isNaN" -> Just (fn [TNumber] [] TBoolean)
  name | errorClass name -> Just (reference (name <> "Constructor"))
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
  TReadonlyArray element | p.rest -> Just element
  TInfer | p.rest -> Just TAny
  TAny | p.rest -> Just TAny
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
      (A.elem p.name ["pattern", "flags"] && code == 2345) ||
      (p.name == "message" && choices && A.elem code [2345, 2353, 2559]))

fn :: Array Type -> Array Type -> Type -> Type
fn required optional result =
  let arg i ty = (param (if i == 0 then "value" else "value" <> show (i + 1)) ty)
        { optional = i >= A.length required }
  in TFunction [] (A.mapWithIndex arg (required <> optional)) result

variadic :: Type -> Type -> Type
variadic item result = TFunction [] [restParam "items" item] result

maybeType :: Type -> Type
maybeType t = TUnion [t, TUndefined]

member :: Type -> String -> Maybe Type
member = memberWith identity

memberWith :: (Type -> Type) -> Type -> String -> Maybe Type
memberWith expand (TNamed pos kind []) name | pos == -2, Just primitive <- wrapper kind = memberWith expand primitive name
memberWith expand (TEnumMember _ _ _ base) name = memberWith expand base name
memberWith expand receiver name = case ownMember expand receiver name of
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
    "constructor" -> Just (reference "Function")
    "toString" -> Just (fn [] [] TString)
    "toLocaleString" -> Just (fn [] [] TString)
    "valueOf" -> Just (fn [] [] (case receiver of
      TString -> TString
      TBoolean -> TBoolean
      TNumber -> TNumber
      TBigInt -> TBigInt
      TSymbol -> TSymbol
      TUnique _ _ -> TSymbol
      _ -> TNonPrimitive))
    "isPrototypeOf" -> Just (fn [TNonPrimitive] [] TBoolean)
    method | method == "hasOwnProperty" || method == "propertyIsEnumerable" ->
      Just (fn [TUnion [TString, TNumber, TSymbol]] [] TBoolean)
    _ -> Nothing

functionProperty :: String -> Maybe Type
functionProperty = case _ of
  "length" -> Just TNumber
  "name" -> Just TString
  "caller" -> Just (reference "Function")
  "prototype" -> Just TAny
  "arguments" -> Just TAny
  _ -> Nothing

functionFields :: Array Field
functionFields =
  [ field MethodKey "apply" (fn [TAny] [TAny] TAny) false
  , field MethodKey "call" (TFunction [] [param "thisArg" TAny, restParam "args" TAny] TAny) false
  , field MethodKey "bind" (TFunction [] [param "thisArg" TAny, restParam "args" TAny] TAny) false
  , field MethodKey "toString" (fn [] [] TString) false
  , field NamedKey "prototype" TAny false
  , field ReadonlyKey "length" TNumber false
  , field NamedKey "arguments" TAny false
  , field NamedKey "caller" (reference "Function") false
  , field ReadonlyKey "name" TString false
  ]

-- CallableFunction and NewableFunction share the incoming argument list.
-- An explicit this parameter never consumes a slot in the apply tuple.
-- A constructor called against an existing receiver returns void.
functionMember :: Boolean -> Type -> String -> Maybe Type
functionMember make (TFunction variables raw result) key =
  let receiver = case A.head raw of
        Just p | p.name == "this" -> Just p.ty
        _ -> Nothing
      args = case receiver of
        Just _ -> A.drop 1 raw
        _ -> raw
      instanceTy = case receiver of
        Just t -> t
        _ | make && key /= "bind" -> result
        _ -> TUnknown
      self = param "thisArg" instanceTy
      output = if make then TVoid else result
      slot p = TSlot { at: -1, start: -1 } p.name p.optional p.rest p.ty
      tuple = syntheticTuple false (map slot args)
      optional = A.all (\p -> p.optional || p.rest) args
  in case key of
    "call" -> Just (TFunction variables (A.cons (self { at = -6 }) args) output)
    "apply" -> Just (TFunction variables [self { at = -5 }, (param "args" tuple) { optional = optional }] output)
    "bind" ->
      let fnType = TFunction variables args result
          target = if make then TObject [field ConstructKey "" fnType false] else fnType
      in Just (TFunction variables (A.cons (self { at = -4 }) (map (\p -> p { optional = not p.rest }) args)) target)
    _ -> functionProperty key
functionMember make (TIntersection parts) key
  | not (A.null parts)
  , members <- A.mapMaybe (\p -> functionMember make p key) parts
  , A.length members == A.length parts =
      Just (TIntersection members)
functionMember _ _ key = functionProperty key

-- Build just the selected bind prefix instead of generating an overload
-- for every arity. A variadic parameter can supply both bound and later
-- arguments, so it remains on the residual function.
isBindSignature :: Type -> Boolean
isBindSignature (TFunction _ ps _) | Just self <- A.head ps = self.at == -4 && self.name == "thisArg"
isBindSignature _ = false

bindCall :: Int -> Type -> Maybe Type
bindCall count (TIntersection parts)
  | not (A.null parts)
  , Just lastPart <- A.last parts
  , A.all isBindSignature parts =
    if count > 1 then bindCall count lastPart
    else case lastPart of
      TFunction _ ps _ | Just self <- A.head ps ->
        let targetOf = case _ of
              TFunction _ _ t -> Just t
              _ -> Nothing
            targets = A.mapMaybe targetOf parts
        in if A.length targets == A.length parts then
             Just (TFunction [] [self { at = -1 }] (TIntersection targets))
           else Nothing
      _ -> Nothing
bindCall count (TFunction _ ps target)
  | Just self <- A.head ps, self.at == -4, self.name == "thisArg" =
    let prefix = max 0 (count - 1)
        specialize wrap variables args result =
          let used = A.take prefix args
              remaining = case A.last args of
                Just p | p.rest && prefix >= A.length args -> [p]
                _ -> A.drop prefix args
              -- The one-argument overload preserves a generic signature
              -- only if OmitThisParameter leaves the function untouched.
              preserve = prefix == 0 && case self.ty of
                TUnknown -> true
                TAny -> true
                _ -> false
              names = if preserve then [] else variables
              residual = if preserve then variables else []
          in Just (TFunction names (A.cons (self { at = -1 }) used)
                        (wrap (TFunction residual remaining result)))
    in case target of
      TFunction vs args result -> specialize identity vs args result
      TObject [f@{ kind: ConstructKey, ty: TFunction vs args result }] ->
        specialize (\ty -> TObject [f { ty = ty }]) vs args result
      _ -> Nothing
bindCall _ _ = Nothing

ownMember :: (Type -> Type) -> Type -> String -> Maybe Type
ownMember expand receiver name = case receiver of
  TNamed (-2) "Function" [] -> case name of
    "apply" -> Just (fn [TAny] [TAny] TAny)
    _ | name == "bind" || name == "call" ->
      Just (TFunction [] [param "thisArg" TAny, restParam "args" TAny] TAny)
    _ -> case functionProperty name of
      Just t -> Just t
      Nothing -> inherited receiver name
  TFunction _ _ _ -> functionMember false receiver name
  TIntersection parts
    | not (A.null parts)
    , A.all (\p -> case p of
        TFunction _ _ _ -> true
        _ -> false) parts ->
      functionMember false receiver name
  TObject fs | A.elem name ["length","name","prototype","arguments","caller","apply","call","bind"] ->
    let call f = case f.kind of
          CallKey -> true
          MergedCallKey _ -> true
          _ -> false
        construct f = case f.kind of
          ConstructKey -> true
          ConstructorTypeKey _ -> true
          ClassKey -> true
          ClassConstructor _ -> true
          AbstractClass _ _ -> true
          _ -> false
        calls = A.filter call fs
    in case calls of
      _ | name == "bind", A.length calls > 1
        , binds <- A.mapMaybe (\f -> functionMember false f.ty name) calls
        , A.length binds == A.length calls -> Just (TIntersection binds)
      _ -> case A.last calls of
        Just f -> functionMember false f.ty name
        Nothing -> A.last (A.filter construct fs) >>= \f -> functionMember true f.ty name
  TNamed (-2) "Object" [] | name == "valueOf" -> Just (fn [] [] (reference "Object"))
  TNamed (-2) "Object" [] | name == "constructor" -> Just (reference "Function")
  TNamed _ kind [t] | Async.recognized kind -> Async.member fresh kind t.ty name
  TReadonlyArray t | not (A.elem name mutableArrayMethods) -> arrayMemberWith expand receiver t name
  TArray t -> arrayMemberWith expand receiver t name
  TString -> stringMember name
  TTemplate _ _ -> stringMember name
  TNamed (-3) _ _ -> stringMember name
  TSymbol | name == "description" -> Just (maybeType TString)
  TUnique _ _ | name == "description" -> Just (maybeType TString)
  TBigInt | name == "toString" -> Just (fn [] [TNumber] TString)
  TBigInt | name == "toLocaleString" -> Just (fn [] [TUnion [TString, TArray TString], reference "Intl.NumberFormatOptions"] TString)
  TNumber | name == "toLocaleString" -> Just (fn [] [TUnion [TString, TArray TString], reference "Intl.NumberFormatOptions"] TString)
  TNumber | A.elem name ["toString", "toFixed", "toExponential", "toPrecision"] -> Just (fn [] [TNumber] TString)
  TNamed _ "Math" [] -> mathMember name
  TNamed _ "Console" [] -> consoleMember name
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

stringKeys :: Array String
stringKeys =
  [ "length", "toString", "charAt", "charCodeAt", "concat", "indexOf", "lastIndexOf", "localeCompare"
  , "match", "replace", "search", "slice", "split", "substring", "toLowerCase", "toLocaleLowerCase"
  , "toUpperCase", "toLocaleUpperCase", "trim", "substr", "valueOf", "at", "codePointAt", "includes"
  , "endsWith", "normalize", "repeat", "startsWith", "anchor", "big", "blink", "bold", "fixed"
  , "fontcolor", "fontsize", "italics", "link", "small", "strike", "sub", "sup", "padStart", "padEnd"
  , "trimStart", "trimEnd", "trimLeft", "trimRight", "matchAll", "replaceAll", "isWellFormed", "toWellFormed" ]

stringMember :: String -> Maybe Type
stringMember name = case name of
  "length" -> Just TNumber
  "at" -> Just (fn [TNumber] [] (maybeType TString))
  "normalize" -> Just (fn [] [TString] TString)
  "matchAll" -> Just (fn [reference "RegExp"] [] matchIterator)
  "isWellFormed" -> Just (fn [] [] TBoolean)
  _ | name == "toLocaleLowerCase" || name == "toLocaleUpperCase" ->
    let locales list = fn [] [TUnion [TString, list]] TString
    in Just (TIntersection [locales (TReadonlyArray TString), locales (TArray TString)])
  _ | A.elem name ["anchor", "link", "fontcolor"] -> Just (fn [TString] [] TString)
  "fontsize" -> Just (TIntersection [fn [TNumber] [] TString, fn [TString] [] TString])
  _ | A.elem name ["big", "blink", "bold", "fixed", "italics", "small", "strike", "sub", "sup",
                   "trimLeft", "trimRight", "toWellFormed"] -> Just (fn [] [] TString)
  "charAt" -> Just (fn [TNumber] [] TString)
  "charCodeAt" -> Just (fn [TNumber] [] TNumber)
  "localeCompare" ->
    let choices texts = TUnion (map (\s -> TLiteral (show s) TString) texts)
        option key ty = field NamedKey key ty true
        options = TObject
          [ option "usage" (choices ["sort", "search"])
          , option "localeMatcher" (choices ["lookup", "best fit"])
          , option "numeric" TBoolean
          , option "caseFirst" (choices ["upper", "lower", "false"])
          , option "sensitivity" (choices ["base", "accent", "case", "variant"])
          , option "ignorePunctuation" TBoolean
          , option "collation" TString ]
        signature list = fn [TString] [TUnion [TString, list], options] TNumber
    in Just (TIntersection [signature (TReadonlyArray TString), signature (TArray TString)])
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

fresh :: Type -> String
fresh = Iterators.fresh

mutableArrayMethods :: Array String
mutableArrayMethods = [ "pop", "push", "reverse", "shift", "sort", "splice", "unshift", "copyWithin", "fill" ]

-- Class contracts check that a structural implementation includes the
-- prototype methods. Readonly arrays omit the mutating subset.
arrayKeys :: Boolean -> Array String
arrayKeys ro =
  [ "length", "slice", "concat", "join", "indexOf", "lastIndexOf", "every", "some", "map", "filter"
  , "reduce", "reduceRight", "forEach", "find", "findIndex", "entries", "keys", "values", "includes"
  , "at", "flat", "flatMap", "findLast", "findLastIndex", "toReversed", "toSorted", "toSpliced", "with" ]
  <> if ro then [] else mutableArrayMethods

arrayMember :: Type -> Type -> String -> Maybe Type
arrayMember = arrayMemberWith identity

arrayMemberWith :: (Type -> Type) -> Type -> Type -> String -> Maybe Type
arrayMemberWith expand receiver t name =
  let array = TArray t
      params = [param "value" t, param "index" TNumber, param "array" receiver]
      callback result = TFunction [] params result
      thisArg = (param "thisArg" TAny) { optional = true }
      predicate result = TFunction [] [param "predicate" (callback TUnknown), thisArg] result
      reduce acc = TFunction [] (A.cons (param "previous" acc) params) acc
  in case name of
    "length" -> Just TNumber
    "toLocaleString" -> Just (fn [] [TUnion [TString, TArray TString], TIntersection [reference "Intl.NumberFormatOptions", reference "Intl.DateTimeFormatOptions"]] TString)
    "values" -> Just (Iterators.method "ArrayIterator" t)
    "keys" -> Just (Iterators.method "ArrayIterator" TNumber)
    "entries" -> Just (Iterators.method "ArrayIterator" (syntheticTuple false [TNumber, t]))
    "map" ->
      let n = fresh t
          u = TNamed (-1) n []
      in Just (TFunction [typeParam (-1) n] [param "callbackfn" (callback u), thisArg] (TArray u))
    "filter" ->
      let n = fresh t
          s = TNamed (-1) n []
          narrow = TFunction [ (typeParam (-1) n) { constraint = t } ]
            [ param "predicateFn" (callback (TPredicate (-1) "value" 0 false s)), thisArg ]
            (TArray s)
      in Just (TIntersection [narrow, predicate array])
    "find" ->
      let n = fresh t
          s = TNamed (-1) n []
          narrow = TFunction [ (typeParam (-1) n) { constraint = t } ]
            [ param "predicateFn" (callback (TPredicate (-1) "value" 0 false s)), thisArg ]
            (maybeType s)
      in Just (TIntersection [narrow, predicate (maybeType t)])
    "findLast" ->
      let n = fresh t
          s = TNamed (-1) n []
          narrow = TFunction [ (typeParam (-1) n) { constraint = t } ]
            [ param "predicateFn" (callback (TPredicate (-1) "value" 0 false s)), thisArg ]
            (maybeType s)
      in Just (TIntersection [narrow, predicate (maybeType t)])
    _ | name == "findIndex" || name == "findLastIndex" ->
      Just (TFunction [] [param "callbackfn" (callback TUnknown), thisArg] TNumber)
    "some" -> Just (TFunction [] [param "callbackfn" (callback TUnknown), thisArg] TBoolean)
    "every" ->
      let n = fresh t
          s = TNamed (-1) n []
          narrow = TFunction [ (typeParam (-1) n) { constraint = t } ]
            [ param "predicateFn" (callback (TPredicate (-1) "value" 0 false s)), thisArg ]
            (TPredicate (-1) "this" (-1) false (case receiver of
              TReadonlyArray _ -> TReadonlyArray s
              _ -> TArray s))
      in Just (TIntersection [narrow, predicate TBoolean])
    "forEach" -> Just (TFunction [] [param "callbackfn" (callback TVoid), thisArg] TVoid)
    _ | name == "reduce" || name == "reduceRight" ->
      let n = fresh t
          u = TNamed (-1) n []
      in Just (TIntersection
        [ TFunction [] [param "callbackfn" (reduce t)] t
        , TFunction [] [param "callbackfn" (reduce t), param "initialValue" t] t
        , TFunction [typeParam (-1) n] [param "callbackfn" (reduce u), param "initialValue" u] u ])
    "includes" -> Just (fn [t] [TNumber] TBoolean)
    "at" -> Just (fn [TNumber] [] (maybeType t))
    "join" -> Just (fn [] [TString] TString)
    "slice" -> Just (fn [] [TNumber, TNumber] array)
    "fill" -> Just (fn [t] [TNumber, TNumber] array)
    "copyWithin" -> Just (fn [TNumber, TNumber] [TNumber] array)
    "with" -> Just (fn [TNumber, t] [] array)
    _ | name == "splice" || name == "toSpliced" -> Just (TIntersection
      [ fn [TNumber] [TNumber] array
      , TFunction [] [param "start" TNumber, param "deleteCount" TNumber, restParam "items" t] array ])
    _ | name == "reverse" || name == "toReversed" -> Just (fn [] [] array)
    _ | name == "sort" || name == "toSorted" -> Just (fn [] [fn [t, t] [] TNumber] array)
    "concat" -> Just (TIntersection [variadic (TReadonlyArray t) array, variadic (TUnion [t, TReadonlyArray t]) array])
    "flat" ->
      let flattenOne d ty
            | d >= 4 = ty
            | otherwise = case expand ty of
                TArray u -> u
                TReadonlyArray u -> u
                TNamed _ "Array" [u] -> u.ty
                TNamed _ "ReadonlyArray" [u] -> u.ty
                TTuple _ xs -> TUnion (map (\s -> case s of
                  TSlot _ _ _ true inner -> flattenOne (d + 1) inner
                  TSlot _ _ _ false inner -> inner
                  other -> other) xs)
                TUnion arms -> TUnion (map (flattenOne (d + 1)) arms)
                _ -> ty
          flatElem = flattenOne 0 t
      in Just (TIntersection
           [ fn [] [] (TArray flatElem)
           , fn [TNumber] [] (TArray TAny) ])
    "flatMap" ->
      let n = fresh t
          u = TNamed (-1) n []
      in Just (TFunction [typeParam (-1) n] [param "callbackfn" (callback (TUnion [u, TReadonlyArray u])), thisArg] (TArray u))
    _ | A.elem name ["indexOf", "lastIndexOf"] -> Just (fn [t] [TNumber] TNumber)
    _ | A.elem name ["push", "unshift"] -> Just (variadic t TNumber)
    _ | A.elem name ["pop", "shift"] -> Just (fn [] [] (maybeType t))
    _ -> Nothing
