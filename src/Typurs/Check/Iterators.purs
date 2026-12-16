module Typurs.Check.Iterators
  ( names, generic, parameters, application, symbolConstructor, symbol, key, method, resultElement ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Syntax (Type(..), TypeParam, FieldKind(..), Field, Param, typeParam)

names :: Array String
names = [ "Iterator", "Iterable", "IterableIterator", "ArrayIterator", "StringIterator", "IteratorResult" ]

generic :: String -> Boolean
generic name = A.elem name names

parameters :: String -> Array TypeParam
parameters name =
  let item = typeParam (-1) "T"
      defaulted n = (typeParam (-1) n) {defaultType = TAny}
  in case name of
    "IteratorResult" -> [item, defaulted "TReturn"]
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

-- Include done in both alternatives, so completion and yield values stay
-- distinct when a caller narrows the result of next().
application :: String -> Array Type -> Type
application name types =
  let builtin = name == "ArrayIterator" || name == "StringIterator"
      element = fromMaybe TUnknown (A.head types)
      finish = fromMaybe (if builtin then TUndefined else TAny) (A.index types 1)
      input = fromMaybe (if builtin then TUnknown else TAny) (A.index types 2)
      result = ref "IteratorResult" [element, finish]
      next = field MethodKey "next" (TFunction [] [param "value" input true] result)
      iter = field (ComputedKey false key) "[Symbol.iterator]" (TFunction [] [] (ref (if name == "Iterable" then "Iterator" else name) types))
      done raw = field NamedKey "done" (TLiteral raw TBoolean)
      value = field NamedKey "value"
  in case name of
       "IteratorResult" -> TUnion
         [ TObject [(done "false") {optional = true}, value element]
         , TObject [done "true", value finish] ]
       "Iterator" -> TObject [next]
       "Iterable" -> TObject [iter]
       _ -> TObject [next, iter]

-- Only iterator results expose their first parameter directly. Other
-- method return types require a structural check of their next() method.
resultElement :: Type -> Maybe Type
resultElement (TNamed _ name args)
  | A.elem name ["Iterator", "IterableIterator", "ArrayIterator", "StringIterator", "SetIterator", "MapIterator"] =
      map _.ty (A.head args)
resultElement _ = Nothing
