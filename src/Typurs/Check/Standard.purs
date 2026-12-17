module Typurs.Check.Standard
  ( names, global, definition, ref, param, field, method, fn, collection, application, iterable, iterator, typeArity ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Check.Iterators as Iterators
import Typurs.Syntax (syntheticTuple, Type(..), FieldKind(..), Field, Param, typeParam)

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

names :: Array String
names = [ "Date", "DateConstructor", "PropertyDescriptor", "TypedPropertyDescriptor", "PropertyDescriptorMap"
        , "PromiseWithResolvers", "SetConstructor", "MapConstructor"
        , "Set", "ReadonlySet", "Map", "ReadonlyMap", "SetIterator", "MapIterator" ]

typeArity :: String -> Int
typeArity name
  | name == "Map" || name == "ReadonlyMap" = 2
  | A.elem name ["Set", "ReadonlySet", "SetIterator", "MapIterator", "PromiseWithResolvers", "TypedPropertyDescriptor"] = 1
  | otherwise = 0

collection :: String -> Boolean
collection name = typeArity name > 0 && not (A.elem name ["PromiseWithResolvers","TypedPropertyDescriptor"])

global :: String -> Maybe Type
global name
  | A.elem name ["Date", "Set", "Map"] = Just (ref (name <> "Constructor") [])
  | otherwise = Nothing

descriptor :: Type -> Type
descriptor t =
  let optional key ty = (field NamedKey key ty) { optional = true }
  in TObject
       [ optional "configurable" TBoolean, optional "enumerable" TBoolean
       , optional "value" t, optional "writable" TBoolean
       , optional "get" (fn [] [] t), optional "set" (fn [t] [] TVoid) ]

definition :: String -> Type
definition name = case name of
  "PropertyDescriptor" -> descriptor TAny
  "PropertyDescriptorMap" -> TObject
    [ field (IndexKey false TString) "key" (ref "PropertyDescriptor" [])
    , field (IndexKey false TSymbol) "key" (ref "PropertyDescriptor" []) ]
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
  "SetConstructor" -> constructor "Set" ["T"]
  "MapConstructor" -> constructor "Map" ["K","V"]
  _ -> ref name []
  where
  constructor kind variables =
    let types = map (\n -> TNamed (-1) n []) variables
        entry = case types of
          [one] -> one
          _ -> syntheticTuple true types
        parameter n = if kind == "Map" then (typeParam (-1) n) { defaultType = TAny } else typeParam (-1) n
        signature = TFunction (map parameter variables) [param true (TReadonlyArray entry)] (ref kind types)
        groupBy =
          let item = TNamed (-1) "T" []
              key = TNamed (-1) "K" []
              callback = fn [item, TNumber] [] key
          in field MethodKey "groupBy" (TFunction (map (typeParam (-1)) ["K", "T"])
               [param false (ref "Iterable" [item]), param false callback] (ref "Map" [key, TArray item]))
    in TObject ([ field ClassKey "" signature
                , field ReadonlyKey "prototype" (ref kind (map (const TUnknown) types)) ] <>
                if kind == "Map" then [groupBy] else [])

-- Iteration exposes a different element from keys() and values() on a
-- map. Encode the iterator method under a symbol rather than a string key.
iterator :: String -> Type -> Field
iterator name ty = field (ComputedKey false (TUnique (-2) "Symbol.iterator")) "" (fn [] [] (ref name [ty]))

iterable :: Array Field -> Maybe Type
iterable = A.findMap element
  where
  element f = case f.kind, f.ty of
    ComputedKey _ (TUnique (-2) "Symbol.iterator"), TFunction _ _ (TNamed _ _ [item]) -> Just item.ty
    _, _ -> Nothing

application :: String -> Array Type -> Type
application name types = case types of
  [_] | name == "SetIterator" || name == "MapIterator" -> Iterators.application name types
  [t] | name == "TypedPropertyDescriptor" -> descriptor t
  -- Resolver callbacks are properties. Keep
  -- their parameter and the promise result tied to the same argument.
  [t] | name == "PromiseWithResolvers" ->
    TObject [ field NamedKey "promise" (ref "Promise" [t])
            , field NamedKey "resolve" (fn [TUnion [t, ref "PromiseLike" [t]]] [] TVoid)
            , field NamedKey "reject" (fn [] [TAny] TVoid) ]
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
        shared =
          [ field ReadonlyKey "size" TNumber, method "has" [key] [] TBoolean
          , method "forEach" [callback] [TUnknown] TVoid
          , method "entries" [] [] (sequence pair), method "keys" [] [] (sequence key)
          , method "values" [] [] (sequence value), iterator iteratorType (if isMap then pair else value) ]
        read = if isMap then [method "get" [key] [] (TUnion [value,TUndefined])] else []
        update = if isMap then method "set" [key,value] [] self else method "add" [value] [] self
        write = if name == "Set" || name == "Map"
                then [update, method "delete" [key] [] TBoolean, method "clear" [] [] TVoid] else []
    in TObject (shared <> read <> write)
