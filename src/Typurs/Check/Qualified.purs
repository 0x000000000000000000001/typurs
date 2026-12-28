module Typurs.Check.Qualified (marker, markerAt, namespaceImport, namespace, members, missing) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Typurs.Check.Library as Library
import Typurs.Check.Types (Definition(..), Definitions, apparent, namespaceTarget, diagnostic, fieldNamed, isNamed, isPublic, lookupDef, memberDef, resolve)
import Typurs.ExportSuggestion as Suggestion
import Typurs.Memo (lookupDagMembers)
import Typurs.Syntax (Diagnostic, Type(..))

-- Keep the source name and public value shape on the existing namespace
-- marker. Type validation has no access to the value environment, but a
-- misspelt type can also refer to the name of an exported value.
marker :: String -> Type -> Type
marker = markerAt (-1)

-- Only a direct namespace import has an import site. A named alias or
-- a copy of the value may refer to exactly the same module shape.
markerAt :: Int -> String -> Type -> Type
markerAt at label value = TNamed at label [{ at: -1, ty: value }]

namespaceImport :: Definitions -> String -> Boolean
namespaceImport defs name = case Map.lookup ("@namespace#" <> name) defs of
  Just (AliasBody _ (TNamed at _ [_]) _ _ _) -> at >= 0
  _ -> false

namespace :: Definitions -> String -> Maybe { label :: String, value :: Type }
namespace defs name = case Map.lookup ("@namespace#" <> name) defs of
  Just (AliasBody _ (TNamed _ label [arg]) _ _ _) -> Just { label, value: arg.ty }
  _ | name == "globalThis", Just ty <- Library.global name -> Just { label: name, value: ty }
  _ -> map (\value -> { label: name, value }) (Library.namespace name)

-- Only visit declarations within this prefix of the ordered symbol table.
members :: Definitions -> String -> Array { name :: String, definition :: Definition }
members defs owner =
  let prefix = owner <> "."
      collect key acc = case Map.lookupGT key defs of
        Just item | CU.take (CU.length prefix) item.key == prefix ->
          collect item.key (Cons { name: CU.drop (CU.length prefix) item.key, definition: item.value } acc)
        _ -> A.fromFoldable (List.reverse acc)
      local = collect prefix Nil
      dag = lookupDagMembers (\name definition -> { name, definition }) owner
  in if A.null dag then local
     else if A.null local then A.sortBy (\a b -> compare a.name b.name) dag
     else
       let extra = A.filter (\d -> not (A.any (\l -> l.name == d.name) local)) dag
       in if A.null extra then local else A.sortBy (\a b -> compare a.name b.name) (local <> extra)

-- Stop at the first missing segment. A value is legal at the end of an
-- import assignment, but does not by itself denote a type.
missing :: Definitions -> Int -> String -> Diagnostic
missing defs at name =
  let first key = fromMaybe key (A.head (split (Pattern ".") key))
      visit pos owner label value path = case A.uncons path of
        Nothing -> diagnostic at 2709 ("Cannot use namespace '" <> name <> "' as a type.")
        Just { head: key, tail } ->
          let full = owner <> "." <> key
              next = label <> "." <> key
              fields = case resolve defs value of
                TObject fs -> A.filter (\f -> isNamed f && isPublic f) fs
                _ -> []
              child = fieldNamed key fields
              names = map (first <<< _.name) (members defs owner)
              candidates = names <> map _.name fields
              descend _ = visit (pos + 2) full next (fromMaybe TInfer (map _.ty child)) tail
          in case child, A.uncons tail of
            Just _, Nothing -> diagnostic at 2749 ("'" <> name <> "' refers to a value, but is being used as a type here. Did you mean 'typeof " <> name <> "'?")
            _, Just _ | Just target <- namespaceTarget defs full ->
              let current = fromMaybe target (A.last (split (Pattern "#") target))
              in visit (pos + 2) target current TInfer tail
            _, Just _ | not (A.null (members defs full)) -> descend unit
            Just { ty: TObject _ }, Just _ -> descend unit
            _, Just { head: leaf } | memberDef full defs || label == "globalThis" && (Map.member ("#global#" <> key) defs || Library.owner key) ->
              diagnostic (pos + 2) 2713 ("Cannot access '" <> key <> "." <> leaf <> "' because '" <> key <>
                "' is a type, but not a namespace. Did you mean to retrieve the type of the property '" <> leaf <> "' in '" <> key <> "' with '" <> key <> "[\"" <> leaf <> "\"]'?")
            _, _ -> case Suggestion.suggest key candidates of
              Just similar -> diagnostic pos 2724 ("'" <> label <> "' has no exported member named '" <> key <> "'. Did you mean '" <> similar <> "'?")
              Nothing -> diagnostic pos 2694 ("Namespace '" <> label <> "' has no exported member '" <> key <> "'.")
      enumMember key = case _ of
        TEnumMember _ k _ _ -> k == key
        _ -> false
      followValue value rest = case A.uncons rest of
        Nothing -> true
        Just { head: k, tail: more } -> case apparent defs value of
          TObject fs | Just f <- fieldNamed k fs -> followValue f.ty more
          TEnumMember _ _ _ base | Just ty <- Library.member base k -> followValue ty more
          other | Just ty <- Library.member other k -> followValue ty more
          _ -> false
  in case A.uncons (split (Pattern ".") name) of
    Just { head: root, tail } -> case namespace defs root of
      Just space -> visit (at + 2) root space.label space.value tail
      Nothing | Just (AliasBody _ (TUnion ts) _ _ _) <- lookupDef root defs
              , Just (TEnumMember _ _ _ _) <- A.head ts -> case A.uncons tail of
        Just { head: key, tail: rest } | Just member <- A.find (enumMember key) ts -> case A.uncons rest of
          Just { head: leaf } ->
            if followValue member rest then
              diagnostic at 2749 ("'" <> name <> "' refers to a value, but is being used as a type here. Did you mean 'typeof " <> name <> "'?")
            else
              diagnostic (at + 4) 2713 ("Cannot access '" <> key <> "." <> leaf <> "' because '" <> key <>
                "' is a type, but not a namespace. Did you mean to retrieve the type of the property '" <> leaf <> "' in '" <> key <> "' with '" <> key <> "[\"" <> leaf <> "\"]'?")
          Nothing -> visit (at + 2) root root TInfer tail
        _ -> visit (at + 2) root root TInfer tail
      Nothing | memberDef root defs -> case A.uncons tail of
        Just { head: leaf } | TObject fs <- apparent defs (TNamed at root []), isJust (fieldNamed leaf fs) ->
          diagnostic at 2713 ("Cannot access '" <> root <> "." <> leaf <> "' because '" <> root <>
            "' is a type, but not a namespace. Did you mean to retrieve the type of the property '" <> leaf <> "' in '" <> root <> "' with '" <> root <> "[\"" <> leaf <> "\"]'?")
        _ -> diagnostic at 2702 ("'" <> root <> "' only refers to a type, but is being used as a namespace here.")
      _ ->
        let collect key acc = case Map.lookupGT key defs of
              Just item | CU.take 11 item.key == "@namespace#" ->
                collect item.key (Cons (CU.drop 11 item.key) acc)
              _ -> A.fromFoldable (List.reverse acc)
            spaces = collect "@namespace#" Nil
        in case Suggestion.suggest root spaces of
          Just similar -> diagnostic at 2833 ("Cannot find namespace '" <> root <> "'. Did you mean '" <> similar <> "'?")
          Nothing -> diagnostic at 2503 ("Cannot find namespace '" <> root <> "'.")
    _ -> diagnostic at 2503 ("Cannot find namespace '" <> name <> "'.")
