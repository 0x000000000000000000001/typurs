module Typurs.NamespaceMembers (Member, isEnumStorage, declared, instantiated, exports, valueExports, kinds, runtimeBindings, mergeEnums, mergeErrors) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.ExportNames as Exposed
import Typurs.Check.Types (diagnostic, duplicate)
import Typurs.Parser.Cursor (Namespace(..), NamespaceInfo)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Diagnostic, Stmt(..), Type(..))

type Member = { at :: Int, name :: String, storage :: String }

isEnumStorage :: String -> Boolean
isEnumStorage storage = storage == "enum" || storage == "ambient-enum" || storage == "const-enum"

declared :: Stmt -> Array Member
declared stmt = case stmt of
  Var at storage name _ _ -> [{ at, name, storage }]
  Destructure storage pattern _ _ -> map (\p -> {at: p.at, name: p.name, storage}) (bindings pattern)
  Function at name _ _ _ _ _ -> [{ at, name, storage: "function" }]
  Class cls -> [{ at: cls.at, name: cls.name, storage: if cls.ambient then "ambient-class" else "class" }]
  Alias at name _ _ _ -> [{ at, name, storage: "type" }]
  ImportAlias a -> [{ at: a.at, name: a.name, storage: "import" }]
  _ -> []

kinds :: Array Stmt -> Map.Map String String
kinds body =
  let add acc member = if member.storage == "type" then acc else Map.insert member.name member.storage acc
  in foldl add Map.empty (A.concatMap declared body)

-- Only emitted declarations can supply the binding for a namespace.
-- Filter before collecting names so an overload signature cannot hide
-- its implementation. Enums keep their own emitted initializer.
runtimeBindings :: Array Stmt -> Set.Set String
runtimeBindings body = Map.keys (kinds (A.filter emitted body))
  where
  emitted = case _ of
    Class cls -> not cls.ambient
    Function _ _ _ _ _ spec _ -> not spec.overload
    Var _ storage _ _ _ -> not (A.elem storage ["ambient-fn", "ambient-var", "ambient-let", "ambient-enum", "const-enum"])
    _ -> true

-- A const enum alone leaves no namespace object. A regular declared enum
-- also has no initializer, but still instantiates its enclosing namespace.
instantiated :: NamespaceInfo -> Boolean
instantiated n = not n.ambient && (A.any runtime n.body || any (\(Namespace child) -> instantiated child) n.children)
  where
  runtime (Alias _ _ _ _ _) = false
  runtime (Var _ "const-enum" _ _ _) = false
  runtime (ImportAlias a) = a.exported
  runtime (Block []) = false
  runtime _ = true

exports :: NamespaceInfo -> Set.Set String
exports n = Set.fromFoldable (map _.name n.exports)

valueExports :: NamespaceInfo -> Set.Set String
valueExports n = foldl (\acc item -> if Exposed.value item then Set.insert item.name acc else acc) Set.empty n.exports

-- Parsing gives each enum an alias and a value at the same token. Keep
-- one pair in the checker, with the union and the value object built from
-- all its members. Retain the original blocks for JS and declaration emit.
-- Only exported enum sites participate. A private enum with the same name
-- in another lexical block must stay separate.
mergeEnums :: Array NamespaceInfo -> { body :: Array Stmt, parts :: Array NamespaceInfo, diagnostics :: Array Diagnostic }
mergeEnums parts =
  let original = case parts of
        [part] -> part.body
        _ -> A.concatMap _.body parts
      record table m = if m.enumAt < 0 then table else Map.insert m.enumAt m.implicitFirst table
      sites = foldl (\acc part -> foldl record acc part.members) Map.empty parts
      collect state = case _ of
        Var at "enum" name (TObject fields) _ | Just implicit <- Map.lookup at sites ->
          let save item issues =
                { groups: Map.insert name item state.groups, diagnostics: state.diagnostics <> issues }
          in case Map.lookup name state.groups of
            Nothing -> save { at, fields, implicit } []
            Just prev ->
              -- Normal object validation reports duplicate member names
              -- at the captured enum member positions.
              let omitted = case A.head fields of
                    Just first | implicit && prev.implicit ->
                      [diagnostic first.at 2432 "In an enum with multiple declarations, only one declaration can omit an initializer for its first enum element."]
                    _ -> []
              in save (prev { fields = prev.fields <> fields, implicit = prev.implicit || implicit })
                   omitted
        _ -> state
  in if Map.isEmpty sites then { body: original, parts, diagnostics: [] } else
       let merged = foldl collect { groups: Map.empty, diagnostics: [] } original
           rewrite stmt = case stmt of
             Alias at name _ _ _ | Map.member at sites, Just item <- Map.lookup name merged.groups ->
               if at /= item.at then Nothing else Just (Alias at name [] { at, ty: TUnion (map _.ty item.fields) } false)
             Var at "enum" name _ value | Map.member at sites, Just item <- Map.lookup name merged.groups ->
               if at /= item.at then Nothing else Just (Var at "enum" name (TObject item.fields) value)
             _ -> Just stmt
           update part = part { body = A.mapMaybe rewrite part.body }
           -- Check a shadowing private declaration in its own block. It
           -- cannot supply the type or value of the shared enum.
           shared part =
             let visible = exports part
                 include name = not (Map.member name merged.groups) || Set.member name visible
                 keep (Alias _ name _ _ _) = include name
                 keep (Var _ _ name _ _) = include name
                 keep _ = true
             in A.filter keep part.body
           updated = map update parts
       in { body: A.concatMap shared updated, parts: updated, diagnostics: merged.diagnostics }

mergeErrors :: Array Stmt -> Array NamespaceInfo -> Array Diagnostic
mergeErrors body parts =
  let entries = A.concatMap declared body
      mixed n = A.any (\p -> p.exported /= n.exported) parts
      staticMembers name = A.concatMap (case _ of
        Class cls | cls.name == name -> A.filter _.isStatic cls.members
        _ -> []) body
      errors n =
        let matching d = d.name == n.name
            both at = [duplicate n.at n.name, duplicate at n.name]
            clash d
              -- Import assignments are checked against the namespace
              -- value after alias resolution in Scope.bindAliases.
              | d.storage == "import" = []
              | d.storage == "class" || d.storage == "function" =
                  if d.at > n.at then [diagnostic n.at 2434 "A namespace declaration cannot be located prior to a class or function with which it is merged."] else []
              | d.storage == "type" || isEnumStorage d.storage || d.storage == "ambient" || d.storage == "ambient-fn" || d.storage == "ambient-class" = []
              | d.at < n.at && (d.storage == "const" || d.storage == "let") =
                  let issue pos = diagnostic pos 2451 ("Cannot redeclare block-scoped variable '" <> n.name <> "'.")
                  in [issue d.at, issue n.at]
              | otherwise = both d.at
            visible = valueExports n
            member m | m.storage == "type" || not (Set.member m.name visible) = []
            member m = case A.find (\p -> p.name == m.name) (staticMembers n.name) of
              Just prev -> [duplicate prev.at m.name, duplicate m.at m.name]
              Nothing -> []
            visibility = if mixed n then [diagnostic n.at 2395 ("Individual declarations in merged declaration '" <>
                        n.name <> "' must be all exported or all local.")] else []
        in visibility <> if not (instantiated n) then []
           else A.concatMap clash (A.filter matching entries) <> A.concatMap member (A.concatMap declared n.body)
  in A.concatMap errors parts
