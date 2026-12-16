module Typurs.Check.Standard
  ( names, global, definition, ref, param, field, method, fn, collection, application, iterable, iterator, typeArity ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Syntax (Type(..), FieldKind(..), Field, Param, typeParam)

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
names = [ "Date", "DateConstructor", "SetConstructor", "MapConstructor"
        , "Set", "ReadonlySet", "Map", "ReadonlyMap", "SetIterator", "MapIterator" ]

typeArity :: String -> Int
typeArity name
  | name == "Map" || name == "ReadonlyMap" = 2
  | A.elem name ["Set", "ReadonlySet", "SetIterator", "MapIterator"] = 1
  | otherwise = 0

collection :: String -> Boolean
collection name = typeArity name > 0

global :: String -> Maybe Type
global name
  | A.elem name ["Date", "Set", "Map"] = Just (ref (name <> "Constructor") [])
  | otherwise = Nothing

definition :: String -> Type
definition name = case name of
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
      <> map (\key -> method key [] [TUnion [TString, TArray TString], TNonPrimitive] TString)
           ["toLocaleDateString","toLocaleTimeString","toLocaleString"]
      <> [method "toJSON" [] [TUnknown] TString] )
  "DateConstructor" ->
    let date = ref "Date" []
        construct = TIntersection
          [ fn [] [] date
          , fn [TUnion [TNumber,TString]] [] date
          , fn [TNumber,TNumber] (A.replicate 5 TNumber) date
          , fn [TUnion [TNumber,TString,date]] [] date ]
    in TObject [ field ClassKey "" construct, field CallKey "" (fn [] [] TString)
               , field ReadonlyKey "prototype" date, method "now" [] [] TNumber
               , method "parse" [TString] [] TNumber
               , method "UTC" [TNumber] (A.replicate 6 TNumber) TNumber ]
  "SetConstructor" -> constructor "Set" ["T"]
  "MapConstructor" -> constructor "Map" ["K","V"]
  _ -> ref name []
  where
  constructor kind variables =
    let types = map (\n -> TNamed (-1) n []) variables
        entry = case types of
          [one] -> one
          _ -> TTuple true types
        parameter n = if kind == "Map" then (typeParam (-1) n) { defaultType = TAny } else typeParam (-1) n
        signature = TFunction (map parameter variables) [param true (TReadonlyArray entry)] (ref kind types)
    in TObject [ field ClassKey "" signature
               , field ReadonlyKey "prototype" (ref kind (map (const TUnknown) types)) ]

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
  [t] | name == "SetIterator" || name == "MapIterator" ->
    let item = TObject [field NamedKey "value" (TUnion [t,TUndefined]), field NamedKey "done" TBoolean]
    in TObject [iterator name t, method "next" [] [] item]
  [t] -> members t t false
  [k,v] -> members k v true
  _ -> TUnknown
  where
  members key value isMap =
    let self = ref name types
        iteratorType = if isMap then "MapIterator" else "SetIterator"
        pair = TTuple false [key, value]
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
