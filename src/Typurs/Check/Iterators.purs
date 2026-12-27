module Typurs.Check.Iterators
  ( names, generic, parameters, application, applicationWith, symbolConstructor, symbol, key, method, Channels, channels, generatorType, asyncKey, compatible, constructor, fresh ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Syntax (syntheticTuple, Type(..), TypeParam, FieldKind(..), Field, Param, typeParam)

names :: Array String
names =
  [ "Iterator", "Iterable", "IterableIterator", "IteratorObject", "ArrayIterator", "StringIterator", "RegExpStringIterator"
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
    "RegExpStringIterator" -> [item]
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
      , field ReadonlyKey "prototype" (TNamed (-2) "Symbol" [])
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
  let builtin = A.elem name ["ArrayIterator", "StringIterator", "RegExpStringIterator", "MapIterator", "SetIterator"]
      fallback = if iteratorObject name then TUnknown else TAny
  in { yielded: fromMaybe TUnknown (A.head types)
     , returned: fromMaybe (if builtin then TUndefined else fallback) (A.index types 1)
     , input: fromMaybe (if builtin then TUnknown else fallback) (A.index types 2) }

generatorType :: Boolean -> Channels -> Type
generatorType async protocol = ref (if async then "AsyncGenerator" else "Generator")
  [protocol.yielded, protocol.returned, protocol.input]

-- Generated type variables must not capture a free type parameter of the
-- element, e.g. xs.map(...) inside a function taking xs: U[].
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

-- ES2025 helpers accept either protocol and always produce a fresh
-- synchronous iterator object. Unlike next(), none of them passes an
-- input back to the underlying iterator.
source :: Type -> Type
source element =
  let input name = ref name [element, TUnknown, TUndefined]
  in TUnion [input "Iterator", input "Iterable"]

outputObject :: Type -> Type
outputObject element = ref "IteratorObject" [element, TUndefined, TUnknown]

-- The global value is abstract. The public Iterator<T> interface remains
-- a separate structural protocol that requires only next().
constructor :: Type
constructor =
  let binder = typeParam (-1)
      t = TNamed (-1) "T" []
      args = [binder "T", (binder "TReturn") {defaultType = TUndefined}, (binder "TNext") {defaultType = TUnknown}]
      instanceTy = ref "IteratorObject" (map (\p -> TNamed (-1) p.name []) args)
      access = { owner: "Iterator", access: "public", protectedOwners: [] }
  in TObject
       [ field (AbstractClass access ["next"]) "" (TFunction args [] instanceTy)
       , field ReadonlyKey "prototype" (ref "IteratorObject" [TAny, TAny, TAny])
       , field MethodKey "from" (TFunction [binder "T"] [param "value" (source t) false] (outputObject t)) ]

helpers :: Type -> Array Field
helpers element =
  let n = fresh element
      binder = typeParam (-1) n
      u = TNamed (-1) n []
      member = field MethodKey
      arg name ty = param name ty false
      item = arg "value" element
      index = arg "index" TNumber
      callback out = TFunction [] [item, index] out
      transform result = TFunction [binder] [arg "callback" (callback result)] (outputObject u)
      predicate result = TIntersection
        [ TFunction [binder { constraint = element }]
            [arg "guard" (callback (TPredicate (-1) "value" 0 false u))] (result u)
        , TFunction [] [arg "predicate" (callback TUnknown)] (result element) ]
      test = TFunction [] [arg "callback" (callback TUnknown)] TBoolean
      limit = TFunction [] [arg "limit" TNumber] (outputObject element)
      reducer acc = arg "callbackfn" (TFunction [] [arg "previousValue" acc, item, index] acc)
      initial = arg "initialValue"
  in [ member "map" (transform u)
     , member "flatMap" (transform (source u))
     , member "filter" (predicate outputObject)
     , member "find" (predicate (\t -> TUnion [t,TUndefined]))
     , member "take" limit, member "drop" limit
     , member "toArray" (TFunction [] [] (TArray element))
     , member "forEach" (TFunction [] [arg "callbackfn" (callback TVoid)] TVoid)
     , member "some" test, member "every" test
     , member "reduce" (TIntersection
         [ TFunction [] [reducer element] element
         , TFunction [] [reducer element, initial element] element
         , TFunction [binder] [reducer u, initial u] u ])
     , field (ComputedKey false (symbol "dispose")) "[Symbol.dispose]" (TFunction [] [] TVoid)
     , field (ComputedKey true (symbol "toStringTag")) "[Symbol.toStringTag]" TString ]

native :: String -> Boolean
native n = A.elem n ["ArrayIterator", "StringIterator", "RegExpStringIterator", "MapIterator", "SetIterator", "Generator", "IteratorObject"]

-- Distinguish an omitted next() argument from explicitly passing undefined.
-- Include done in both alternatives, so callers can narrow their values.
application :: String -> Array Type -> Type
application = applicationWith true true

applicationWith :: Boolean -> Boolean -> String -> Array Type -> Type
applicationWith includeHelpers includeDispose name types =
  let protocol = channels name types
      async = asynchronous name
      full = generator name
      result = ref "IteratorResult" [protocol.yielded, protocol.returned]
      output = if async then ref "Promise" [result] else result
      args = TUnion [syntheticTuple false [], syntheticTuple false [protocol.input]]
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
      disposeField = if includeDispose then [field (ComputedKey false (symbol "dispose")) "[Symbol.dispose]" (TFunction [] [] TVoid)] else []
  in case name of
       "IteratorResult" -> TUnion [yielded, returned protocol.returned]
       "IteratorYieldResult" -> yielded
       "IteratorReturnResult" -> returned protocol.yielded
       _ | name == "Iterator" || name == "AsyncIterator" -> TObject methods
       _ | iterable -> TObject [iter]
       _ | native name -> TObject (if includeHelpers then A.snoc methods iter <> helpers protocol.yielded else A.snoc methods iter <> disposeField)
       _ -> TObject (A.snoc methods iter)

-- Canonical iterator interfaces are recursively defined. Their symbol
-- methods return the same interface or its next-only view. Compare the
-- three parameters directly, preserving the method's bivariant input.
compatible :: String -> String -> Boolean
compatible source target =
  let nextOnly n = n == "Iterator" || n == "AsyncIterator"
      sequence n = n == "Iterable" || n == "AsyncIterable"
      both n = native n || n == "IterableIterator" || n == "AsyncIterableIterator" || generator n || iteratorObject n
  in asynchronous source == asynchronous target &&
     ((native source && native target && target /= "Generator") ||
       (source == target && (nextOnly source || sequence source || both source)) ||
       both source && (nextOnly target || sequence target || target == "IterableIterator" || target == "AsyncIterableIterator"))
