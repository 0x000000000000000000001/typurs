module Typurs.Check.TypedArrays
  ( names, global, definition, generic, parameter, instanceType ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Typurs.Check.Standard (field, fn, iterator, method, param, ref)
import Typurs.Syntax (syntheticTuple, Type(..), TypeParam, FieldKind(..), Field, typeParam)

-- Number-valued views share element operations. BigInt views have a
-- different scalar type and must not be handled by these signatures.
numeric :: Array String
numeric = [ "Uint8Array", "Uint8ClampedArray", "Uint16Array", "Uint32Array"
          , "Int8Array", "Int16Array", "Int32Array", "Float16Array", "Float32Array", "Float64Array" ]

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
      let b = TNamed (-1) "TArrayBuffer" []
          t = TNamed (-1) "T" []
          fromBuffer = TFunction [(parameter name) { defaultType = buffer }]
            [param false b, param true TNumber, param true TNumber] (ref name [b])
          make args = fn args [] (ref name [buffer])
          signature = if name == "DataView" then fromBuffer else
            TIntersection [make [], make [TNumber], make [arrayLike TNumber], fromBuffer]
          result = ref name [buffer]
          mapfn = fn [t,TNumber] [] TNumber
          mapped = TFunction [typeParam (-1) "T"] [param false (TReadonlyArray t), param false mapfn, param true TUnknown] result
          extra = if name == "DataView" then [] else
            [ readonly "BYTES_PER_ELEMENT" TNumber
            , field MethodKey "of" (TFunction [] [(param false (TArray TNumber)) { rest = true }] result)
            , field MethodKey "from" (TIntersection [make [arrayLike TNumber], mapped]) ]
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
        in [method ("get" <> kind) [TNumber] endian TNumber, method ("set" <> kind) [TNumber,TNumber] endian TVoid]
  in case name of
    "ArrayLike" -> TObject [readonly "length" TNumber, field (IndexKey true TNumber) "n" backing]
    "ArrayBufferView" -> TObject view
    "DataView" -> TObject (view <> A.concatMap access
      ["Int8","Int16","Int32","Uint8","Uint16","Uint32","Float16","Float32","Float64"])
    _ -> TObject (view <> numericMembers name backing)

-- Subarray is a view into the original backing buffer. Copies and mapping
-- allocate an ordinary ArrayBuffer even when reading shared memory.
numericMembers :: String -> Type -> Array Field
numericMembers name backing =
  let self = ref name [backing]
      copy = ref name [buffer]
      maybeNumber = TUnion [TNumber, TUndefined]
      callback result = fn [TNumber,TNumber,self] [] result
      predicate key result = method key [callback TUnknown] [TUnknown] result
      iter t = ref "ArrayIterator" [t]
      read = TObject [field NamedKey "read" TNumber, field NamedKey "written" TNumber]
      bytes = if name /= "Uint8Array" then [] else
        [ method "toHex" [] [] TString, method "toBase64" [] [base64 false] TString
        , method "setFromHex" [TString] [] read, method "setFromBase64" [TString] [base64 true] read ]
  in [ field (ComputedKey true (TUnique (-2) "Symbol.toStringTag")) "" (TLiteral (show name) TString)
     , readonly "length" TNumber, readonly "BYTES_PER_ELEMENT" TNumber, field (IndexKey false TNumber) "n" TNumber
     , method "at" [TNumber] [] maybeNumber, method "set" [arrayLike TNumber] [TNumber] TVoid
     , method "subarray" [] [TNumber,TNumber] self, method "slice" [] [TNumber,TNumber] copy
     , method "map" [callback TNumber] [TUnknown] copy, method "forEach" [callback TVoid] [TUnknown] TVoid
     , method "fill" [TNumber] [TNumber,TNumber] self, method "copyWithin" [TNumber,TNumber] [TNumber] self
     , method "includes" [TNumber] [TNumber] TBoolean, method "join" [] [TString] TString
     , method "indexOf" [TNumber] [TNumber] TNumber, method "lastIndexOf" [TNumber] [TNumber] TNumber
     , method "reverse" [] [] self, method "toReversed" [] [] copy
     , method "sort" [] [fn [TNumber,TNumber] [] TNumber] self
     , method "toSorted" [] [fn [TNumber,TNumber] [] TNumber] copy, method "with" [TNumber,TNumber] [] copy
     , method "toLocaleString" [] [TUnion [TString, TArray TString], ref "Intl.NumberFormatOptions" []] TString
     , method "valueOf" [] [] self, predicate "filter" copy, predicate "find" maybeNumber
     , predicate "findLast" maybeNumber, predicate "findIndex" TNumber, predicate "findLastIndex" TNumber
     , predicate "every" TBoolean, predicate "some" TBoolean
     , iterator "ArrayIterator" TNumber, method "values" [] [] (iter TNumber), method "keys" [] [] (iter TNumber)
     , method "entries" [] [] (iter (syntheticTuple false [TNumber,TNumber])) ] <> bytes
