module Typurs.Check.PropertySuggestion (member, element, protectedContext) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Typurs.Check.Library as Library
import Typurs.Check.Relation (fieldsOf)
import Typurs.Check.Scope (findValue, Context, classInstance, classReference, derivedClass)
import Typurs.Check.Types
import Typurs.ExportSuggestion as Suggestion
import Typurs.Syntax (Diagnostic, Expr(..), Field, FieldKind(..), Type(..))

-- Only actual static class declarations warrant TS2576. The constructor
-- also carries a prototype and exports from merged namespaces.
staticOwner :: Context -> Type -> String -> Maybe String
staticOwner env root name = find [] root
  where
  static f = case f.kind of
    ClassProperty _ _ info -> info.isStatic
    MethodKey -> true
    _ -> false
  find path ty@(TNamed _ key _)
    | A.length path >= 64 || A.elem key path = Nothing
    | key == "this", Just (Parameter self) <- Map.lookup key env.defs =
        find (A.cons key path) self
    | Just b <- findValue key env
    , Just fields <- fieldsOf env.defs b.ty
    , A.any isClassKey fields
    , Just f <- fieldNamed name fields
    , static f = Just (describeType ty)
    | Just (AliasBody _ alias@(TNamed _ _ _) _ _ false) <- Map.lookup key env.defs =
        find (A.cons key path) alias
  find _ _ = Nothing

-- A protected override retains the original member for assignability,
-- but access is governed by the class that redeclared it.
protectedContext :: Context -> String -> Boolean -> Maybe { name :: String, at :: Int }
protectedContext env owner static =
  let matches cls = cls.name == owner || case classReference env (TNamed 0 owner []) of
        Just at -> derivedClass env cls.at at
        Nothing -> case fieldsOf env.defs (TNamed cls.at cls.name []) of
          Just fs -> A.any (\f -> case f.kind of
            ClassProperty _ _ info -> info.declaredBy == owner
            _ -> false) fs
          Nothing -> false
  in case A.find matches env.cold.enclosingClasses of
    Nothing | not static, Just b <- findValue "this" env ->
      let found = case classInstance env b.ty of
            Just c -> Just c
            Nothing -> classInstance env (apparent env.defs b.ty)
      in case found of
        Just { name, at } | matches { name, at } -> Just { name, at }
        _ -> case fieldsOf env.defs (apparent env.defs b.ty) of
          Just fs | A.any (\f -> case f.kind of
            ClassProperty _ _ info -> info.declaredBy == owner
            _ -> false) fs -> Just { name: owner, at: -1 }
          _ -> Nothing
    result -> result

-- The keys of a union are the names available in every arm. Intersections
-- expose the combined surface. The fieldsOf resolver handles inheritance.
properties :: Context -> Boolean -> Type -> Array String
properties env dot = collect 0
  where
  visible :: Field -> Boolean
  visible f
    | not (isNamed f) || CU.take 1 f.name == "@" = false
    | not dot = true
    | otherwise = case f.kind of
        ClassProperty owner "private-id" _ -> A.any (\m -> m.owner == owner && m.name == f.name) env.cold.privateNames
        ClassProperty owner "private" _ -> env.cold.className == owner || A.any (\e -> e.name == owner) env.cold.enclosingClasses
        ClassProperty _ "protected" info -> case protectedContext env info.declaredBy info.isStatic of
          Just _ -> true
          Nothing -> false
        _ -> true
  collect depth ty
    | depth >= 64 = []
    | otherwise = case widen (apparent env.defs ty) of
        TUnion parts -> case A.uncons parts of
          Just {head, tail} -> A.foldl A.intersect (collect (depth + 1) head) (map (collect (depth + 1)) tail)
          _ -> []
        TTuple {readonly} _ -> Library.arrayKeys readonly
        TArray _ -> Library.arrayKeys false
        TReadonlyArray _ -> Library.arrayKeys true
        TString -> Library.stringKeys
        TTemplate _ _ -> Library.stringKeys
        TNumber -> ["toString", "toFixed", "toExponential", "toPrecision", "valueOf", "toLocaleString"]
        TBoolean -> ["valueOf"]
        TBigInt -> ["toString", "valueOf", "toLocaleString"]
        TSymbol -> ["toString", "valueOf", "description"]
        _ -> case fieldsOf env.defs ty of
          Just fs -> map _.name (A.filter visible fs) <> if A.any isClassKey fs then ["prototype"] else []
          _ -> []

member :: Context -> Type -> Int -> String -> Maybe Diagnostic
member env root at name = missing env root at name Nothing

element :: Context -> Type -> Int -> String -> Expr -> Maybe Diagnostic
element env root at name key = missing env root at name (Just key)

missing :: Context -> Type -> Int -> String -> Maybe Expr -> Maybe Diagnostic
missing env root at name key
  | name == "" || CU.length name > 256 = Nothing
  | Just owner <- staticOwner env root name =
      let access = case key of
            Just (Identifier _ id) -> "[" <> id <> "]"
            Just _ -> "[" <> show name <> "]"
            _ -> "." <> name
      in Just (diagnostic at 2576 (message name owner <> " Did you mean to access the static member '" <> owner <> access <> "' instead?"))
  | otherwise =
      let dot = case key of
            Just _ -> false
            _ -> true
      in case Suggestion.suggest name (properties env dot root) of
        Just found -> Just (diagnostic (case key of
          Just expr -> first expr
          _ -> at) 2551 (message name (describeType root) <> " Did you mean '" <> found <> "'?"))
        _ -> Nothing

message :: String -> String -> String
message name owner = "Property '" <> name <> "' does not exist on type '" <> owner <> "'."
