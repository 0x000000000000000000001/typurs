module Typurs.Check.Iterators
  ( names, generic, parameters, application, symbolConstructor, symbol, key, method, Channels, channels, generatorType, asyncKey, compatible ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Syntax (Type(..), TypeParam, FieldKind(..), Field, Param, typeParam)

names :: Array String
names =
  [ "Iterator", "Iterable", "IterableIterator", "IteratorObject", "ArrayIterator", "StringIterator"
  , "IteratorResult", "IteratorYieldResult", "IteratorReturnResult", "Generator"
  , "AsyncIterator", "AsyncIterable", "AsyncIterableIterator", "AsyncIteratorObject", "AsyncGenerator" ]

generic :: String -> Boolean
generic name = A.elem name names

parameters :: String -> Array TypeParam
parameters name =
  let item = typeParam (-1) "T"
      defaulted n = (typeParam (-1) n) {defaultType = TAny}
  in case name of
    "IteratorResult" -> [item, defaulted "TReturn"]
    "IteratorYieldResult" -> [item]
    "IteratorReturnResult" -> [item]
    _ | generator name -> [item { defaultType = TUnknown }, defaulted "TReturn", defaulted "TNext"]
    _ | iteratorObject name -> [item, (defaulted "TReturn") {defaultType = TUnknown}, (defaulted "TNext") {defaultType = TUnknown}]
    "ArrayIterator" -> [item]
    "StringIterator" -> [item]
    _ -> [item, defaulted "TReturn", defaulted "TNext"]

ref :: String -> Array Type -> Type
ref name types = TNamed (-2) name (map (\ty -> {at: -1, ty}) types)

param :: String -> Type -> Boolean -> Param
param name ty optional = {name, ty, optional, at: -1, pattern: Nothing, rest: false}

field :: FieldKind -> String -> Type -> Field
field kind name ty = {kind, name, ty, at: -1, numeric: false, optional: false}

-- Well-known symbols have a stable identity across source files. A user's
-- own unique symbols are identified by their positive declaration offset.
symbol :: String -> Type
symbol name = TUnique (-2) ("Symbol." <> name)

key :: Type
key = symbol "iterator"

asyncKey :: Type
asyncKey = symbol "asyncIterator"

symbolConstructor :: Type
symbolConstructor =
  let known name = field ReadonlyKey name (symbol name)
  in TObject
     ([ field CallKey "" (TFunction [] [param "description" (TUnion [TString, TNumber]) true] TSymbol)
      , field MethodKey "for" (TFunction [] [param "key" TString false] TSymbol)
      , field MethodKey "keyFor" (TFunction [] [param "sym" TSymbol false] (TUnion [TString,TUndefined])) ]
       <> map known ["iterator", "asyncIterator", "toStringTag", "toPrimitive", "hasInstance"
                    , "isConcatSpreadable", "match", "matchAll", "replace", "search", "species"
                    , "split", "unscopables", "dispose", "asyncDispose"])

method :: String -> Type -> Type
method name element = TFunction [] [] (ref name [element])

-- A yield produces an item, completion produces a return value, and
-- resumption receives the argument passed to next().
type Channels = { yielded :: Type, returned :: Type, input :: Type }

generator :: String -> Boolean
generator n = n == "Generator" || n == "AsyncGenerator"

iteratorObject :: String -> Boolean
iteratorObject n = n == "IteratorObject" || n == "AsyncIteratorObject"

asynchronous :: String -> Boolean
asynchronous n = A.elem n ["AsyncGenerator", "AsyncIterator", "AsyncIterable", "AsyncIterableIterator", "AsyncIteratorObject"]

channels :: String -> Array Type -> Channels
channels name types =
  let builtin = A.elem name ["ArrayIterator", "StringIterator", "MapIterator", "SetIterator"]
      fallback = if iteratorObject name then TUnknown else TAny
  in { yielded: fromMaybe TUnknown (A.head types)
     , returned: fromMaybe (if builtin then TUndefined else fallback) (A.index types 1)
     , input: fromMaybe (if builtin then TUnknown else fallback) (A.index types 2) }

generatorType :: Boolean -> Channels -> Type
generatorType async protocol = ref (if async then "AsyncGenerator" else "Generator")
  [protocol.yielded, protocol.returned, protocol.input]

-- Distinguish an omitted next() argument from explicitly passing undefined.
-- Include done in both alternatives, so callers can narrow their values.
application :: String -> Array Type -> Type
application name types =
  let protocol = channels name types
      async = asynchronous name
      full = generator name
      result = ref "IteratorResult" [protocol.yielded, protocol.returned]
      output = if async then ref "Promise" [result] else result
      args = TUnion [TTuple false [], TTuple false [protocol.input]]
      next = field MethodKey "next" (TFunction [] [(param "value" args false) { rest = true }] output)
      parameter = if async then TUnion [protocol.returned, ref "PromiseLike" [protocol.returned]] else protocol.returned
      acceptsVoid TVoid = true
      acceptsVoid (TUnion ts) = A.any acceptsVoid ts
      acceptsVoid _ = false
      step n t = (field MethodKey n (TFunction [] [param "value" t (not full || acceptsVoid t)] output)) { optional = not full }
      iterable = name == "Iterable" || name == "AsyncIterable"
      iterator = if iterable then (if async then "AsyncIterator" else "Iterator") else name
      iter = field (ComputedKey false (if async then asyncKey else key))
             (if async then "[Symbol.asyncIterator]" else "[Symbol.iterator]") (TFunction [] [] (ref iterator types))
      done raw = field NamedKey "done" (TLiteral raw TBoolean)
      value = field NamedKey "value"
      yielded = TObject [(done "false") {optional = true}, value protocol.yielded]
      returned t = TObject [done "true", value t]
      methods = [next, step "return" parameter, step "throw" TAny]
  in case name of
       "IteratorResult" -> TUnion [yielded, returned protocol.returned]
       "IteratorYieldResult" -> yielded
       "IteratorReturnResult" -> returned protocol.yielded
       _ | name == "Iterator" || name == "AsyncIterator" -> TObject methods
       _ | iterable -> TObject [iter]
       _ -> TObject (A.snoc methods iter)

-- Canonical iterator interfaces are recursively defined. Their symbol
-- methods return the same interface or its next-only view. Compare the
-- three parameters directly, preserving the method's bivariant input.
compatible :: String -> String -> Boolean
compatible source target =
  let nextOnly n = n == "Iterator" || n == "AsyncIterator"
      sequence n = n == "Iterable" || n == "AsyncIterable"
      both n = n == "IterableIterator" || n == "AsyncIterableIterator" || generator n || iteratorObject n
  in asynchronous source == asynchronous target &&
     ((source == target && (nextOnly source || sequence source || both source)) ||
       both source && (nextOnly target || sequence target || target == "IterableIterator" || target == "AsyncIterableIterator"))
