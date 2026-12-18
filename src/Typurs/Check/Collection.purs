module Typurs.Check.Collection (signature, objects) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Typurs.Check.Calls (commonType)
import Typurs.Check.Generators as Generators
import Typurs.Check.Relation (assignable)
import Typurs.Check.Scope (Typed)
import Typurs.Check.Standard as Standard
import Typurs.Check.Types (Definitions, apparent, fieldSet, hasField, inferred, instantiate, isNamed, slotType, substitute, union, widen)
import Typurs.Syntax (Expr(..), Field, Type(..), TypeArg)

-- Only fresh object literals are normalized together. A missing property
-- can be read as undefined without accepting a mix of two distinct shapes.
objects :: Array (Array Field) -> Type
objects shapes =
  let missing own others =
        let present = fieldSet own (A.length others)
        in A.filter (not <<< hasField present) others
      collect seen fields = seen <> missing seen (A.filter isNamed fields)
      keys = foldl collect [] shapes
      absent f = f { optional = true, ty = TUndefined }
      normalize fields = TObject (fields <> map absent (missing fields keys))
  in union (map normalize shapes)

-- Infer entry positions separately before contextual checking. Ordinary
-- array inference would widen [["a", 1]] to (string | number)[][] and
-- lose which element is the key. Respect readonly tuples and aliases.
signature :: Definitions -> (Type -> Expr -> Typed) -> Array TypeArg -> Array Expr -> Type -> Type
signature defs evaluate explicit args original = case original of
  TFunction names [input] result@(TNamed (-2) kind _)
    | A.elem kind ["Map", "Set", "WeakMap", "WeakSet"], TReadonlyArray entry <- input.ty ->
    let isMap = A.length names == 2
        typeOf arg = (evaluate TInfer arg).ty
        -- A const assertion changes the inferred type but preserves
        -- the literal syntax used to distinguish fresh entries.
        syntax (Cast _ expr (TNamed _ "const" [])) = syntax expr
        syntax expr = expr
        literal expr = case syntax expr of
          ObjectLit _ _ -> true
          _ -> false
        candidate fresh ty = { fresh, ty }
        pair k v ty = case apparent defs ty of
          TTuple _ [a, b] -> Just { key: candidate k (slotType a), value: candidate v (slotType b) }
          _ -> Nothing
        stored = pair false false
        frozen expr = case syntax expr of
          ArrayLit _ [k, v] -> pair (literal k) (literal v)
          _ -> stored
        direct expr = candidate (literal expr) (widen (typeOf expr))
        item (ArrayLit _ [k, v]) = Just { key: direct k, value: direct v }
        item (Spread _ expr) = Generators.sourceElement defs (typeOf expr) >>= stored
        item expr = frozen expr (typeOf expr)
        fields { fresh: true, ty: TObject fs } = Just fs
        fields _ = Nothing
        column select first [] = (select first).ty
        column select first rest =
          let values = A.cons (select first) (map select rest)
          in case traverse fields values of
            Just shapes -> objects shapes
            Nothing -> fromMaybe (select first).ty (commonType defs (map _.ty values))
        entries xs = case A.uncons xs of
          Nothing -> []
          Just {head, tail} -> [column _.key head tail, column _.value head tail]
        fallback p = if inferred p.defaultType then TUnknown else p.defaultType
        infer (ArrayLit _ items) | isMap && not (A.null items) =
          -- Without a usable pair, check every element against the
          -- unresolved key/value defaults. An empty literal still gets
          -- contextual evidence from its surrounding assignment.
          case A.mapMaybe item items of
            [] -> map fallback names
            pairs -> entries pairs
        infer value@(Cast _ (ArrayLit _ items) (TNamed _ "const" [])) | isMap =
          let ty = typeOf value
          in case ty of
            TTuple _ slots | A.length items == A.length slots ->
              entries (A.catMaybes (A.zipWith frozen items (map slotType slots)))
            _ -> iterableTypes ty
        infer value = iterableTypes (typeOf value)
        iterableTypes ty = case Generators.sourceElement defs ty of
          Nothing -> []
          Just t | not isMap -> [t]
          Just t -> case apparent defs t of
            TUnion ts -> entries (A.mapMaybe stored ts)
            other -> entries (A.mapMaybe stored [other])
        -- Preserve the generic bound when specializing the signature.
        -- Invalid weak keys must still fail overload applicability.
        bounded p t
          | inferred p.constraint || assignable defs t p.constraint = t
          | otherwise = p.constraint
        nullable ty = TUnion [ty, TNull, TUndefined]
        iterable = Standard.ref "Iterable" [entry]
        -- WeakSet accepts null through its array overload only.
        iterableArg = if kind == "WeakSet" then iterable else nullable iterable
        empty = TFunction [] [] (Standard.ref "Map" [TAny, TAny])
        overloads vars =
          let make ty = TFunction vars [input { ty = ty, optional = false }] result
              choices = [make iterableArg, make (nullable input.ty)]
          in TIntersection (if kind == "Map" && not (A.null explicit) then A.cons empty choices else choices)
    in case args of
      [value] | A.null explicit, candidates <- infer value, A.length candidates == A.length names ->
        substitute (instantiate names (A.zipWith bounded names candidates)) (overloads [])
      [_] -> overloads names
      [] | kind == "Map" -> TIntersection [empty, original]
      _ -> original
  _ -> original
