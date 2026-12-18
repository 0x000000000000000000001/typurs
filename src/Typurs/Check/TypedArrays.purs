module Typurs.Check.TypedArrays
  ( names, global, definition, generic, parameter, instanceType ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Typurs.Check.Standard (field, fn, iterator, method, param, ref)
import Typurs.Syntax (syntheticTuple, Type(..), TypeParam, FieldKind(..), Field, typeParam)

-- Array indices, lengths and offsets stay numbers independently of
-- the scalar stored by a view.
scalar :: String -> Type
scalar name = if name == "BigInt64Array" || name == "BigUint64Array" then TBigInt else TNumber
numeric :: Array String
numeric = [ "Uint8Array", "Uint8ClampedArray", "Uint16Array", "Uint32Array"
          , "Int8Array", "Int16Array", "Int32Array", "Float16Array", "Float32Array", "Float64Array", "BigInt64Array", "BigUint64Array" ]

constructors :: Array String
constructors = ["ArrayBuffer", "SharedArrayBuffer", "DataView"] <> numeric

names :: Array String
names = [ "ArrayBufferLike", "ArrayBufferView", "BufferSource", "AllowSharedBufferSource", "ArrayLike" ]
  <> constructors <> map (_ <> "Constructor") constructors

generic :: String -> Boolean
generic name = name == "ArrayLike" || name == "DataView" || name == "ArrayBufferView" ||
  (CU.takeRight 5 name == "Array" && A.elem name numeric)

global :: String -> Maybe Type
global name
  | A.elem name constructors = Just (ref (name <> "Constructor") [])
  | otherwise = Nothing

buffer :: Type
buffer = ref "ArrayBuffer" []

like :: Type
like = ref "ArrayBufferLike" []

parameter :: String -> TypeParam
parameter "ArrayLike" = typeParam (-1) "T"
parameter _ = (typeParam (-1) "TArrayBuffer") { constraint = like, defaultType = like }

readonly :: String -> Type -> Field
readonly = field ReadonlyKey

optional :: String -> Type -> Field
optional name ty = (field NamedKey name ty) { optional = true }

definition :: String -> Type
definition name = case name of
  "ArrayBufferLike" -> TUnion [buffer, ref "SharedArrayBuffer" []]
  "AllowSharedBufferSource" -> TUnion [like, ref "ArrayBufferView" [like]]
  "BufferSource" -> TUnion [buffer, ref "ArrayBufferView" [buffer]]
  _ | name == "ArrayBuffer" || name == "SharedArrayBuffer" ->
    let common = [ readonly "byteLength" TNumber, readonly "maxByteLength" TNumber
                 , method "slice" [TNumber] [TNumber] (ref name []) ]
        shared = [readonly "growable" TBoolean, method "grow" [TNumber] [] TVoid]
        ordinary = [ readonly "resizable" TBoolean, method "resize" [] [TNumber] TVoid
                   , readonly "detached" TBoolean, method "transfer" [] [TNumber] buffer
                   , method "transferToFixedLength" [] [TNumber] buffer ]
    in TObject (common <> if name == "SharedArrayBuffer" then shared else ordinary)
  _ | CU.takeRight 11 name == "Constructor" -> constructor (CU.dropRight 11 name)
  _ -> instanceType name []

arrayLike :: Type -> Type
arrayLike t = ref "ArrayLike" [t]

constructor :: String -> Type
constructor name
  | name == "ArrayBuffer" || name == "SharedArrayBuffer" =
      let result = ref name []
          options = TObject [optional "maxByteLength" TNumber]
          view = TPredicate (-1) "value" 0 false (ref "ArrayBufferView" [])
          test = if name == "ArrayBuffer" then [method "isView" [TUnknown] [] view] else []
      in TObject ([ field ClassKey "" (fn [TNumber] [options] result), readonly "prototype" result ] <> test)
  | otherwise =
      let element = scalar name
          b = TNamed (-1) "TArrayBuffer" []
          t = TNamed (-1) "T" []
          fromBuffer = TFunction [(parameter name) { defaultType = buffer }]
            [param false b, param true TNumber, param true TNumber] (ref name [b])
          make args = fn args [] (ref name [buffer])
          signature = if name == "DataView" then fromBuffer else
            TIntersection [ fn [] [TNumber] (ref name [buffer])
                          , make [TUnion [arrayLike element, ref "Iterable" [element]]]
                          , fromBuffer, fn [buffer] [TNumber,TNumber] (ref name [buffer])
                          , make [TUnion [arrayLike element, buffer]] ]
          result = ref name [buffer]
          mapfn = fn [t,TNumber] [] element
          mapped = TFunction [typeParam (-1) "T"] [param false (arrayLike t), param false mapfn, param true TUnknown] result
          iterable = TFunction [typeParam (-1) "T"] [param false (ref "Iterable" [t]), param true mapfn, param true TUnknown] result
          extra = if name == "DataView" then [] else
            [ readonly "BYTES_PER_ELEMENT" TNumber
            , field MethodKey "of" (TFunction [] [(param false (TArray element)) { rest = true }] result)
            , field MethodKey "from" (TIntersection [make [arrayLike element], mapped, iterable]) ]
          decode = if name /= "Uint8Array" then [] else
            [method "fromHex" [TString] [] result, method "fromBase64" [TString] [base64 true] result]
      in TObject ([field ClassKey "" signature, readonly "prototype" (ref name [like])] <> extra <> decode)

base64 :: Boolean -> Type
base64 decode =
  let choices keys = TUnion (map (\k -> TLiteral (show k) TString) keys)
      option = if decode then optional "lastChunkHandling" (choices ["loose","strict","stop-before-partial"])
               else optional "omitPadding" TBoolean
  in TObject [optional "alphabet" (choices ["base64","base64url"]), option]

instanceType :: String -> Array Type -> Type
instanceType name args =
  let backing = case args of
        [one] -> one
        _ -> like
      view = [readonly "buffer" backing, readonly "byteLength" TNumber, readonly "byteOffset" TNumber]
      access kind =
        let endian = if kind == "Int8" || kind == "Uint8" then [] else [TBoolean]
            element = scalar (kind <> "Array")
        in [method ("get" <> kind) [TNumber] endian element, method ("set" <> kind) [TNumber,element] endian TVoid]
  in case name of
    "ArrayLike" -> TObject [readonly "length" TNumber, field (IndexKey true TNumber) "n" backing]
    "ArrayBufferView" -> TObject view
    "DataView" -> TObject (view <> A.concatMap access
      ["Int8","Int16","Int32","Uint8","Uint16","Uint32","Float16","Float32","Float64","BigInt64","BigUint64"])
    _ -> TObject (view <> numericMembers name backing)

-- Subarray is a view into the original backing buffer. Copies and mapping
-- allocate an ordinary ArrayBuffer even when reading shared memory.
numericMembers :: String -> Type -> Array Field
numericMembers name backing =
  let self = ref name [backing]
      copy = ref name [buffer]
      element = scalar name
      maybeElement = TUnion [element, TUndefined]
      callback result = fn [element,TNumber,self] [] result
      predicate key result = method key [callback TUnknown] [TUnknown] result
      reduce key =
        let u = TNamed (-1) "U" []
            reducer t = fn [t,element,TNumber,self] [] t
        in field MethodKey key (TIntersection
          [ fn [reducer element] [] element
          , fn [reducer element,element] [] element
          , TFunction [typeParam (-1) "U"] [param false (reducer u), param false u] u ])
      iter t = ref "ArrayIterator" [t]
      read = TObject [field NamedKey "read" TNumber, field NamedKey "written" TNumber]
      bytes = if name /= "Uint8Array" then [] else
        [ method "toHex" [] [] TString, method "toBase64" [] [base64 false] TString
        , method "setFromHex" [TString] [] read, method "setFromBase64" [TString] [base64 true] read ]
  in [ field (ComputedKey true (TUnique (-2) "Symbol.toStringTag")) "" (TLiteral (show name) TString)
     , readonly "length" TNumber, readonly "BYTES_PER_ELEMENT" TNumber, field (IndexKey false TNumber) "n" element
     , method "at" [TNumber] [] maybeElement, method "set" [arrayLike element] [TNumber] TVoid
     , method "subarray" [] [TNumber,TNumber] self, method "slice" [] [TNumber,TNumber] copy
     , method "map" [callback element] [TUnknown] copy, method "forEach" [callback TVoid] [TUnknown] TVoid
     , method "fill" [element] [TNumber,TNumber] self, method "copyWithin" [TNumber,TNumber] [TNumber] self
     , method "includes" [element] [TNumber] TBoolean, method "join" [] [TString] TString
     , method "indexOf" [element] [TNumber] TNumber, method "lastIndexOf" [element] [TNumber] TNumber
     , reduce "reduce", reduce "reduceRight"
     , method "reverse" [] [] self, method "toReversed" [] [] copy
     , method "sort" [] [fn [element,element] [] TNumber] self
     , method "toSorted" [] [fn [element,element] [] TNumber] copy, method "with" [TNumber,element] [] copy
     , method "toLocaleString" [] [TUnion [TString, TArray TString], ref "Intl.NumberFormatOptions" []] TString
     , method "valueOf" [] [] self, predicate "filter" copy, predicate "find" maybeElement
     , predicate "findLast" maybeElement, predicate "findIndex" TNumber, predicate "findLastIndex" TNumber
     , predicate "every" TBoolean, predicate "some" TBoolean
     , iterator "ArrayIterator" element, method "values" [] [] (iter element), method "keys" [] [] (iter TNumber)
     , method "entries" [] [] (iter (syntheticTuple false [TNumber,element])) ] <> bytes
