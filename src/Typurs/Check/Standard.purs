module Typurs.Check.Standard
  ( receiverFunction, names, global, definition, ref, param, field, method, fn, collection, application, applicationWith, iterator, typeArity, parameters ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Check.Iterators as Iterators
import Typurs.Syntax (syntheticTuple, Type(..), FieldKind(..), Field, Param, TypeParam, typeParam)

-- Keep instance references lazy. Fluent methods return the same named
-- collection and overloading Date distinguishes a call from construction.
ref :: String -> Array Type -> Type
ref name types = TNamed (-2) name (map (\ty -> { at: -1, ty }) types)

param :: Boolean -> Type -> Param
param optional ty = { at: -1, name: "value", optional, rest: false, pattern: Nothing, ty }

fn :: Array Type -> Array Type -> Type -> Type
fn required optional result =
  TFunction [] (map (param false) required <> map (param true) optional) result

field :: FieldKind -> String -> Type -> Field
field kind name ty = { at: -1, kind, name, ty, numeric: false, optional: false }

method :: String -> Array Type -> Array Type -> Type -> Field
method key args options result = field MethodKey key (fn args options result)

memberContexts :: Array String
memberContexts =
  [ "ClassMethodDecoratorContext", "ClassGetterDecoratorContext", "ClassSetterDecoratorContext"
  , "ClassFieldDecoratorContext", "ClassAccessorDecoratorContext" ]

decoratorTypes :: Array String
decoratorTypes = memberContexts <> ["ClassAccessorDecoratorTarget", "ClassAccessorDecoratorResult"]

names :: Array String
names = decoratorTypes <> [ "ClassDecoratorContext", "ClassMemberDecoratorContext", "DecoratorContext", "ClassDecorator", "MethodDecorator", "PropertyDecorator", "ParameterDecorator", "Date", "DateConstructor", "PropertyDescriptor", "TypedPropertyDescriptor", "PropertyDescriptorMap"
        , "PromiseWithResolvers", "PromiseFulfilledResult", "PromiseRejectedResult", "PromiseSettledResult", "SetConstructor", "MapConstructor"
        , "ProxyConstructor", "ProxyHandler"
        , "WeakKey", "WeakSetConstructor", "WeakMapConstructor", "WeakMap", "WeakSet"
        , "WeakRefConstructor", "WeakRef", "FinalizationRegistryConstructor", "FinalizationRegistry"
        , "Set", "ReadonlySet", "Map", "ReadonlyMap", "SetIterator", "MapIterator" ]

typeArity :: String -> Int
typeArity name
  | name == "Map" || name == "ReadonlyMap" || name == "WeakMap" = 2
  | A.elem name ["Set", "ReadonlySet", "WeakSet", "WeakRef", "FinalizationRegistry", "SetIterator", "MapIterator", "PromiseWithResolvers", "PromiseFulfilledResult", "PromiseSettledResult", "TypedPropertyDescriptor", "ClassDecoratorContext", "ProxyHandler"] = 1
  | A.elem name decoratorTypes = 2
  | otherwise = 0

collection :: String -> Boolean
collection name = A.elem name ["Map", "ReadonlyMap", "WeakMap", "Set", "ReadonlySet", "WeakSet", "SetIterator", "MapIterator"]

global :: String -> Maybe Type
global name
  | A.elem name ["Date", "Set", "Map", "WeakMap", "WeakSet", "WeakRef", "FinalizationRegistry", "Proxy"] = Just (ref (name <> "Constructor") [])
  | otherwise = Nothing

weakKey :: Type
weakKey = ref "WeakKey" []

weak :: String -> Boolean
weak name = name == "WeakMap" || name == "WeakSet"

-- The key constraint also applies when the collection is used in a
-- type annotation. Only constructor calls may omit type arguments.
parameters :: String -> Array TypeParam
parameters name
  | name == "ClassDecoratorContext" = [(typeParam (-1) "Class") { defaultType = decoratorClass, constraint = decoratorClass }]
  | name == "ProxyHandler" = [(typeParam (-1) "T") { constraint = TNonPrimitive }]
  | name == "WeakRef" = [(typeParam (-1) "T") { constraint = weakKey }]
  | name == "FinalizationRegistry" = [typeParam (-1) "T"]
  | A.elem name memberContexts =
      let bound = methodBound (TNamed (-1) "This" [])
          value = typeParam (-1) "Value"
      in [ (typeParam (-1) "This") { defaultType = TUnknown }
         , if name == "ClassMethodDecoratorContext" then value { constraint = bound, defaultType = bound }
           else value { defaultType = TUnknown } ]
  | A.elem name decoratorTypes = [typeParam (-1) "This", typeParam (-1) "Value"]
parameters name =
  let key n = if weak name then (typeParam (-1) n) { constraint = weakKey } else typeParam (-1) n
  in if typeArity name == 2 then [key "K", typeParam (-1) "V"] else [key "T"]

descriptor :: Type -> Type
descriptor t =
  let optional key ty = (field NamedKey key ty) { optional = true }
  in TObject
       [ optional "configurable" TBoolean, optional "enumerable" TBoolean
       , optional "value" t, optional "writable" TBoolean
       , optional "get" (fn [] [] t), optional "set" (fn [t] [] TVoid) ]

definition :: String -> Type
definition name = case name of
  "ClassMemberDecoratorContext" -> TUnion (map (\key -> ref key []) memberContexts)
  "DecoratorContext" -> TUnion [ref "ClassDecoratorContext" [], ref "ClassMemberDecoratorContext" []]
  "PropertyDescriptor" -> descriptor TAny
  "PropertyDescriptorMap" -> TObject
    [ field (IndexKey false TString) "key" (ref "PropertyDescriptor" [])
    , field (IndexKey false TSymbol) "key" (ref "PropertyDescriptor" []) ]
  "PromiseRejectedResult" -> TObject
    [ field NamedKey "status" (TLiteral "\"rejected\"" TString)
    , field NamedKey "reason" TAny ]
  "Date" ->
    let getter key = method key [] [] TNumber
        setter count key = method key [TNumber] (A.replicate count TNumber) TNumber
        text key = method key [] [] TString
        both keys = map ("get" <> _) keys <> map ("getUTC" <> _) keys
    in TObject
       ( map getter (["getTime", "valueOf", "getTimezoneOffset"] <>
           both ["Date", "Day", "FullYear", "Hours", "Milliseconds", "Minutes", "Month", "Seconds"])
      <> map text ["toISOString", "toDateString", "toString", "toTimeString", "toUTCString"]
      <> map (setter 0) ["setTime","setDate","setUTCDate","setMilliseconds","setUTCMilliseconds"]
      <> map (setter 1) ["setMonth","setUTCMonth","setSeconds","setUTCSeconds"]
      <> map (setter 2) ["setFullYear","setUTCFullYear","setMinutes","setUTCMinutes"]
      <> map (setter 3) ["setHours","setUTCHours"]
      <> map (\key -> method key [] [TUnion [TString, TArray TString], ref "Intl.DateTimeFormatOptions" []] TString)
           ["toLocaleDateString","toLocaleTimeString","toLocaleString"]
      <> [method "toJSON" [] [TUnknown] TString] )
  "DateConstructor" ->
    let date = ref "Date" []
        -- Heritage forwards each overload independently when a subclass
        -- inherits its constructor. Keep the signature order for calls.
        signatures =
          [ fn [] [] date
          , fn [TUnion [TNumber,TString]] [] date
          , fn [TNumber,TNumber] (A.replicate 5 TNumber) date
          , fn [TUnion [TNumber,TString,date]] [] date ]
    in TObject (map (field ClassKey "") signatures <>
               [ field CallKey "" (fn [] [] TString)
               , field ReadonlyKey "prototype" date, method "now" [] [] TNumber
               , method "parse" [TString] [] TNumber
               , method "UTC" [TNumber] (A.replicate 6 TNumber) TNumber ])
  "SetConstructor" -> constructor "Set"
  "MapConstructor" -> constructor "Map"
  "WeakSetConstructor" -> constructor "WeakSet"
  "WeakMapConstructor" -> constructor "WeakMap"
  "WeakRefConstructor" ->
    let tp = (typeParam (-1) "T") { constraint = weakKey }
        t = TNamed (-1) "T" []
    in TObject
         [ field ClassKey "" (TFunction [tp] [(param false t) { name = "target" }] (ref "WeakRef" [t]))
         , field ReadonlyKey "prototype" (ref "WeakRef" [TAny]) ]
  "FinalizationRegistryConstructor" ->
    let tp = typeParam (-1) "T"
        t = TNamed (-1) "T" []
        cleanup = (param false (fn [t] [] TVoid)) { name = "cleanupCallback" }
    in TObject
         [ field ClassKey "" (TFunction [tp] [cleanup] (ref "FinalizationRegistry" [t]))
         , field ReadonlyKey "prototype" (ref "FinalizationRegistry" [TAny]) ]
  "ProxyConstructor" ->
    let tp = (typeParam (-1) "T") { constraint = TNonPrimitive }
        t = TNamed (-1) "T" []
        args = [ (param false t) { name = "target" }, (param false (ref "ProxyHandler" [t])) { name = "handler" } ]
        revocable = TObject [ field NamedKey "proxy" t, field NamedKey "revoke" (fn [] [] TVoid) ]
    in TObject
         [ field ConstructKey "" (TFunction [tp] args t)
         , field MethodKey "revocable" (TFunction [tp] args revocable) ]
  "WeakKey" -> TUnion [TNonPrimitive, TSymbol]
  "ClassDecorator" ->
    let tp = (typeParam (-1) "TFunction") { constraint = ref "Function" [] }
        tf = TNamed (-1) "TFunction" []
    in TFunction [tp] [(param false tf) { name = "target" }] (TUnion [tf, TVoid])
  "PropertyDecorator" -> fn [ref "Object" [], TUnion [TString, TSymbol]] [] TVoid
  "MethodDecorator" ->
    let tp = typeParam (-1) "T"
        t = TNamed (-1) "T" []
        desc = ref "TypedPropertyDescriptor" [t]
    in TFunction [tp] [(param false (ref "Object" [])) { name = "target" }, (param false (TUnion [TString, TSymbol])) { name = "propertyKey" }, (param false desc) { name = "descriptor" }] (TUnion [desc, TVoid])
  "ParameterDecorator" -> fn [ref "Object" [], TUnion [TString, TSymbol, TUndefined], TNumber] [] TVoid
  _ -> ref name []
  where
  constructor kind =
    let variables = parameters kind
        types = map (\p -> TNamed (-1) p.name []) variables
        entry = case types of
          [one] -> one
          _ -> syntheticTuple true types
        defaulted p = case p.constraint of
          TInfer -> p { defaultType = TAny }
          bound -> p { defaultType = bound }
        params = if weak kind then map defaulted variables else variables
        prototype = if weak kind then map _.defaultType params else map (const TAny) types
        signature = TFunction params [param true (TReadonlyArray entry)] (ref kind types)
        groupBy =
          let item = TNamed (-1) "T" []
              key = TNamed (-1) "K" []
              callback = fn [item, TNumber] [] key
          in field MethodKey "groupBy" (TFunction (map (typeParam (-1)) ["K", "T"])
               [param false (ref "Iterable" [item]), param false callback] (ref "Map" [key, TArray item]))
    in TObject ([ field ClassKey "" signature
                , field ReadonlyKey "prototype" (ref kind prototype) ] <>
                if kind == "Map" then [groupBy] else [])

-- Iteration exposes a different element from keys() and values() on a
-- map. Encode the iterator method under a symbol rather than a string key.
iterator :: String -> Type -> Field
iterator name ty = field (ComputedKey false (TUnique (-2) "Symbol.iterator")) "" (fn [] [] (ref name [ty]))

-- The default and bound of ClassDecoratorContext<Class> in lib.decorators.
decoratorClass :: Type
decoratorClass =
  let args = (param false TAny) { name = "args", rest = true }
  in TObject [field (ConstructorTypeKey true) "" (TFunction [] [args] TAny)]

-- The explicit receiver participates in type checking but is not a
-- positional argument of an initializer or an accessor.
receiverFunction :: Type -> Array Type -> Type -> Type
receiverFunction receiver args =
  TFunction [] (A.cons ((param false receiver) { name = "this" }) (map (param false) args))

methodBound :: Type -> Type
methodBound receiver =
  TFunction [] [ (param false receiver) { name = "this" }
               , (param false TAny) { name = "args", rest = true } ] TAny

contextFields :: String -> Type -> Array Field
contextFields kind receiver =
  [ field ReadonlyKey "kind" (TLiteral (show kind) TString)
  , method "addInitializer" [receiverFunction receiver [] TVoid] [] TVoid
  , field ReadonlyKey "metadata" (ref "Record" [TUnion [TString, TNumber, TSymbol], TUnknown]) ]

classContext :: Type -> Type
classContext cls = TObject (A.cons (field ReadonlyKey "name" (TUnion [TString, TUndefined])) (contextFields "class" cls))

memberContext :: String -> Type -> Type -> Type
memberContext name receiver value =
  let kind = case name of
        "ClassMethodDecoratorContext" -> "method"
        "ClassGetterDecoratorContext" -> "getter"
        "ClassSetterDecoratorContext" -> "setter"
        "ClassAccessorDecoratorContext" -> "accessor"
        _ -> "field"
      read = if kind == "setter" then [] else [method "get" [receiver] [] value]
      write = if kind == "getter" || kind == "method" then [] else [method "set" [receiver, value] [] TVoid]
      access = TObject ([method "has" [receiver] [] TBoolean] <> read <> write)
  in TObject (contextFields kind receiver <>
       [ field ReadonlyKey "name" (TUnion [TString, TSymbol])
       , field ReadonlyKey "static" TBoolean
       , field ReadonlyKey "private" TBoolean
       , field ReadonlyKey "access" access ])

accessor :: Boolean -> Type -> Type -> Type
accessor result receiver value =
  let entry key args ret = (field MethodKey key (receiverFunction receiver args ret)) { optional = result }
  in TObject ([entry "get" [] value, entry "set" [value] TVoid] <>
      if result then [entry "init" [value] value] else [])

application :: String -> Array Type -> Type
application = applicationWith true true

applicationWith :: Boolean -> Boolean -> String -> Array Type -> Type
applicationWith includeHelpers includeDispose name types = case types of
  [t,v] | name == "ClassAccessorDecoratorTarget" -> accessor false t v
  [t,v] | name == "ClassAccessorDecoratorResult" -> accessor true t v
  _ | A.elem name memberContexts ->
    let receiver = case A.head types of
          Just t -> t
          Nothing -> TUnknown
        value = case A.index types 1 of
          Just v -> v
          Nothing | name == "ClassMethodDecoratorContext" -> methodBound receiver
          Nothing -> TUnknown
    in memberContext name receiver value
  [] | name == "ClassDecoratorContext" -> classContext decoratorClass
  [t] | name == "ClassDecoratorContext" -> classContext t
  [_] | name == "SetIterator" || name == "MapIterator" -> Iterators.applicationWith includeHelpers includeDispose name types
  [t] | name == "TypedPropertyDescriptor" -> descriptor t
  [t] | name == "ProxyHandler" ->
    let optM key req opts res = (method key req opts res) { optional = true }
        propKey = TUnion [TString, TSymbol]
    in TObject
         [ optM "apply" [t, TAny, TArray TAny] [] TAny
         , optM "construct" [t, TArray TAny, ref "Function" []] [] TNonPrimitive
         , optM "defineProperty" [t, propKey, ref "PropertyDescriptor" []] [] TBoolean
         , optM "deleteProperty" [t, propKey] [] TBoolean
         , optM "get" [t, propKey, TAny] [] TAny
         , optM "getOwnPropertyDescriptor" [t, propKey] [] (TUnion [ref "PropertyDescriptor" [], TUndefined])
         , optM "getPrototypeOf" [t] [] (TUnion [TNonPrimitive, TNull])
         , optM "has" [t, propKey] [] TBoolean
         , optM "isExtensible" [t] [] TBoolean
         , optM "ownKeys" [t] [] (TArray propKey)
         , optM "preventExtensions" [t] [] TBoolean
         , optM "set" [t, propKey, TAny, TAny] [] TBoolean
         , optM "setPrototypeOf" [t, TUnion [TNonPrimitive, TNull]] [] TBoolean ]
  -- Resolver callbacks are properties. Keep
  -- their parameter and the promise result tied to the same argument.
  [t] | name == "PromiseWithResolvers" ->
    TObject [ field NamedKey "promise" (ref "Promise" [t])
            , field NamedKey "resolve" (fn [TUnion [t, ref "PromiseLike" [t]]] [] TVoid)
            , field NamedKey "reject" (fn [] [TAny] TVoid) ]
  [t] | name == "PromiseFulfilledResult" ->
    TObject [ field NamedKey "status" (TLiteral "\"fulfilled\"" TString)
            , field NamedKey "value" t ]
  [t] | name == "WeakRef" ->
    TObject [ method "deref" [] [] (TUnion [t, TUndefined]) ]
  [t] | name == "FinalizationRegistry" ->
    TObject
      [ method "register" [weakKey, t] [weakKey] TVoid
      , method "unregister" [weakKey] [] TBoolean ]
  [t] | name == "PromiseSettledResult" ->
    TUnion [ref "PromiseFulfilledResult" [t], ref "PromiseRejectedResult" []]
  [t] -> members t t false
  [k,v] -> members k v true
  _ -> TUnknown
  where
  members key value isMap =
    let self = ref name types
        iteratorType = if isMap then "MapIterator" else "SetIterator"
        pair = syntheticTuple false [key, value]
        sequence ty = ref iteratorType [ty]
        callback = fn [value, key, self] [] TVoid
        has = method "has" [key] [] TBoolean
        toStringTag = { at: -1, kind: ComputedKey true (TUnique (-2) "Symbol.toStringTag"), name: "[Symbol.toStringTag]", numeric: false, optional: false, ty: TString }
        shared =
          [ field ReadonlyKey "size" TNumber, has
          , method "forEach" [callback] [TUnknown] TVoid
          , method "entries" [] [] (sequence pair), method "keys" [] [] (sequence key)
          , method "values" [] [] (sequence value), iterator iteratorType (if isMap then pair else value)
          , toStringTag ]
        read = if isMap then [method "get" [key] [] (TUnion [value,TUndefined])] else []
        update = if isMap then method "set" [key,value] [] self else method "add" [value] [] self
        write = [update, method "delete" [key] [] TBoolean]
        mutable = if name == "Set" || name == "Map" then A.snoc write (method "clear" [] [] TVoid) else []
    in if weak name then TObject ([has] <> read <> write <> [toStringTag])
       else TObject (shared <> read <> mutable)
