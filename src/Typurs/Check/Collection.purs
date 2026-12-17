module Typurs.Check.Collection (signature) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Check.Relation (assignable)
import Typurs.Check.Scope (Typed)
import Typurs.Check.Standard as Standard
import Typurs.Check.Types
import Typurs.Syntax (syntheticTuple, Expr(..), Type(..), TypeArg)

-- Infer entry positions separately before contextual checking. Ordinary
-- array inference would widen [["a", 1]] to (string | number)[][] and
-- lose which element is the key. Respect readonly tuples and aliases.
signature :: Definitions -> (Type -> Expr -> Typed) -> Array TypeArg -> Array Expr -> Type -> Type
signature defs evaluate explicit args original = case original, args of
  TFunction names [input] result@(TNamed (-2) kind _), [value] | kind == "Map" || kind == "Set" ->
    let isMap = kind == "Map"
        typeOf arg = (evaluate TInfer arg).ty
        incoming = case value of
          ArrayLit _ _ | isMap -> Nothing
          _ -> Just (apparent defs (typeOf value))
        pair ty = case apparent defs ty of
          TTuple _ [k, v] -> [slotType k, slotType v]
          _ -> []
        elements ty = if isMap then pair ty else [ty]
        infer = case value, incoming of
          ArrayLit _ items, _ | isMap -> case A.head items of
            Just (ArrayLit _ [key, val]) -> [widen (typeOf key), widen (typeOf val)]
            Just item -> pair (typeOf item)
            _ -> []
          _, Just (TObject fields) | Just t <- Standard.iterable fields -> elements t
          _, Just (TArray t) -> elements t
          _, Just (TReadonlyArray t) -> elements t
          _, Just (TTuple _ ts) -> elements (tupleElement ts)
          _, Just t | not isMap && assignable defs t TString -> [TString]
          _, _ -> []
        candidates = if A.null explicit then infer else map _.ty explicit
        tuple = case candidates of
          [one] -> one
          [k,v] -> syntheticTuple true [k,v]
          _ -> TUnknown
        iter = if isMap then "MapIterator" else "SetIterator"
        iterable = case incoming of
          Just TNull -> TNull
          Just TUndefined -> TUndefined
          Just t | not isMap && assignable defs t TString && assignable defs TString tuple -> TString
          _ -> TObject [Standard.iterator iter tuple]
        make ty = TFunction names [input { ty = ty, optional = false }] result
        signatures = TIntersection [make iterable, make input.ty]
    in if A.null explicit && A.length candidates == A.length names then
         let table = instantiate names candidates
             specialize ty = substitute table (TFunction [] [input { ty = ty, optional = false }] result)
         in TIntersection [specialize iterable, specialize input.ty]
       else signatures
  _, _ -> original
