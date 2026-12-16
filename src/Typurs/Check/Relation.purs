module Typurs.Check.Relation (Use(..), assignable, mismatch, fieldsOf, intersect) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), isNothing)
import Data.String.Common (joinWith)
import Typurs.Check.Library as Library
import Typurs.Check.Types
import Typurs.Syntax (FieldKind(..), Diagnostic, Field, Type(..))

data Use = Assignment | Argument | Satisfaction

fieldsOf :: Definitions -> Type -> Maybe (Array Field)
fieldsOf defs ty = case apparent defs ty of
  TObject fs -> Just fs
  TIntersection ts -> case intersect defs ts of
    TObject fs -> Just fs
    _ -> Nothing
  _ -> Nothing

-- The intersection of object types exposes every property. Coincident
-- fields have to satisfy both constraints, and either can require presence.
intersect :: Definitions -> Array Type -> Type
intersect defs ts =
  let parts = A.mapMaybe (\t -> case resolve defs t of
        TObject fs -> Just fs
        _ -> Nothing) ts
  in if A.length parts == A.length ts then TObject (foldl add [] (A.concat parts))
     else TIntersection ts
  where
  add fs f = case A.find (sameField f) fs of
    Nothing -> A.snoc fs f
    Just old ->
      let merged = f { optional = f.optional && old.optional, ty = TIntersection [old.ty, f.ty] }
      in map (\v -> if sameField f v then merged else v) fs

assignable :: Definitions -> Type -> Type -> Boolean
assignable defs = compareTypes 0 []
  where
  compareTypes depth path src dst
    | depth > 64 = false
    | otherwise = case src, dst of
        _, TInfer -> true
        _, TAny -> true
        _, TUnknown -> true
        TNever, _ -> true
        -- Preserve the alias identities on either side while distributing a
        -- union. Expanding one first can hide a recursive comparison.
        TUnion ts, _ -> A.all (\t -> compareTypes (depth + 1) path t dst) ts
        _, TUnion ts -> case resolve defs src of
          TUnion parts -> compareTypes (depth + 1) path (TUnion parts) dst
          _ -> A.any (compareTypes (depth + 1) path src) ts
        TNamed _ _ _, TNamed _ _ _ ->
          let pair = { src: render src, dst: render dst }
          in pair.src == pair.dst || A.elem pair path ||
            relate (depth + 1) (A.cons pair path) (resolve defs src) (resolve defs dst)
        _, _ -> relate (depth + 1) path (resolve defs src) (resolve defs dst)

  relate depth path src dst =
    let check = compareTypes depth path
        property actual expected = case expected.kind of
          IndexKey key ->
            let compatible f = case f.kind of
                  IndexKey base | indexAccepts (resolve defs key) (resolve defs base) -> check f.ty expected.ty
                  _ | isNamed f && indexAccepts (resolve defs key) (TLiteral (show f.name) TString) -> check f.ty expected.ty
                  _ -> true
            in A.all compatible actual
          _ ->
            let compatible f = sameField expected f && (not f.optional || expected.optional)
                  && check (optional f.optional f.ty) (optional expected.optional expected.ty)
            in A.any compatible actual || expected.optional && not (A.any (sameField expected) actual)
    in case src, dst of
      _, TInfer -> true
      _, TAny -> true
      _, TUnknown -> true
      TNever, _ -> true
      TUnion ts, _ -> A.all (\t -> check t dst) ts
      _, TUnion ts -> A.any (check src) ts
      _, TIntersection ts -> A.all (check src) ts
      TIntersection ts, _ -> case intersect defs ts of
        TObject fields -> check (TObject fields) dst
        _ -> A.any (\t -> check t dst) ts
      _, TNever -> false
      TInfer, _ -> true
      TAny, _ -> true
      TNull, TNull -> true
      TUndefined, TUndefined -> true
      TUndefined, TVoid -> true
      TVoid, TVoid -> true
      -- Numeric enum members accept matching numeric literals and widened
      -- numbers. Raw strings never create nominal enum values.
      TEnumMember a _ x fx, TEnumMember b _ y fy -> a == b && unquote x == unquote y && check fx fy
      TEnumMember _ _ x fx, TLiteral y fy -> unquote x == unquote y && check fx fy
      TEnumMember _ _ _ base, _ -> check base dst
      TLiteral x TNumber, TEnumMember _ _ y TNumber -> x == y
      TNumber, TEnumMember _ _ _ TNumber -> true
      _, TEnumMember _ _ _ _ -> false
      TLiteral x fx, TLiteral y fy -> unquote x == unquote y && check fx fy
      TLiteral _ t, _ -> check t dst
      TString, TString -> true
      TNumber, TNumber -> true
      TBoolean, TBoolean -> true
      TSymbol, TSymbol -> true
      TNonPrimitive, TNonPrimitive -> true
      TObject _, TNonPrimitive -> true
      TArray _, TNonPrimitive -> true
      TFunction _ _ _, TNonPrimitive -> true
      TKeyOf x, TKeyOf y -> render x == render y
      TIndexed _ x i, TIndexed _ y j -> render x == render y && render i == render j
      TNamed _ x _, TNamed _ y _ | x == y -> true
      TNamed _ name _, _ -> case Map.lookup name defs of
        Just (Parameter bound) | not (inferred bound) -> check bound dst
        _ -> false
      TArray x, TArray y -> check x y
      TObject xs, TObject ys -> A.all (property xs) ys
      TFunction _ _ _, TObject ys -> A.all (\f -> if isCall f then check src f.ty else f.optional) ys
      TObject xs, TFunction _ _ _ -> A.any (\f -> isCall f && check f.ty dst) xs
      TArray x, TObject ys | not (A.null ys) ->
        A.all (\f -> case f.kind of
          IndexKey key -> case resolve defs key of
            TNumber -> check x f.ty
            _ -> false
          _ -> f.optional) ys
      _, TObject [] -> case src of
        TNull -> false
        TUndefined -> false
        TUnknown -> false
        TVoid -> false
        _ -> true
      TFunction _ ps result, TFunction _ qs expected ->
        let rest = A.last ps >>= Library.restType
            argument p = case Library.restType p of
              Just element -> element
              Nothing -> optional p.optional p.ty
            accepts i q = case A.index ps i of
              Just p -> check (argument q) (argument p)
              Nothing -> case rest of
                Just item -> check (argument q) item
                Nothing -> true
            -- A variadic target continues past its last written parameter.
            -- Compare each remaining source slot with that element type.
            tail = case A.last qs >>= Library.restType of
              Just item -> A.all (\p -> check item (argument p)) (A.drop (A.length qs) ps)
              Nothing -> required ps <= A.length qs
        in tail && A.all identity (A.mapWithIndex accepts qs)
          && (case expected of
                TVoid -> true
                _ -> check result expected)
      _, _ -> false

mismatch :: Definitions -> Use -> Int -> Type -> Type -> Array Diagnostic
mismatch defs use at source target
  | assignable defs source target = []
  | otherwise =
      let actual = case resolve defs target of
            TLiteral _ _ -> render source
            TEnumMember _ _ _ _ -> render source
            TUnion _ -> render source
            _ -> render (widen source)
          expected = render target
          missing = case fieldsOf defs source, fieldsOf defs target of
            Just fs, Just gs -> map _.name (A.filter (\g -> isNamed g && not g.optional && isNothing (fieldNamed g.name fs)) gs)
            _, _ -> []
          fallback = case use of
            Assignment -> diagnostic at 2322 ("Type '" <> actual <> "' is not assignable to type '" <> expected <> "'.")
            Argument -> diagnostic at 2345 ("Argument of type '" <> actual <> "' is not assignable to parameter of type '" <> expected <> "'.")
            Satisfaction -> diagnostic at 1360 ("Type '" <> actual <> "' does not satisfy the expected type '" <> expected <> "'.")
      in [ case missing of
             [] -> fallback
             [name] -> diagnostic at 2741 ("Property '" <> name <> "' is missing in type '" <> actual <> "' but required in type '" <> expected <> "'.")
             ns -> diagnostic at 2739 ("Type '" <> actual <> "' is missing the following properties from type '" <> expected <> "': " <> joinWith ", " ns)
         ]
