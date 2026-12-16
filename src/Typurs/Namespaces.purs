module Typurs.Namespaces (Checked, check, augmentations, interfaces) where

import Prelude
import Data.Array as A
import Data.Foldable (all, foldl)
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Typurs.Checker (Binding, Pass(..), scopedModule)
import Typurs.Check.Types (Definition(..), Definitions, queryKey, unknownName)
import Typurs.Modules (NamespaceTypes, bindingIndex, exposeScope, lookupBindings, namespaces, namespaceMarker)
import Typurs.Parser.Cursor (Namespace(..))
import Typurs.Syntax (Diagnostic, FieldKind(..), Stmt(..), Type(..))

type Checked =
  { bindings :: Array Binding, members :: NamespaceTypes, diagnostics :: Array Diagnostic }

-- Reopened global namespaces see qualified types contributed by sibling
-- declaration files. Scan just this prefix of the ordered symbol table.
-- Keep generics as references so aliases can be recursive across files.
reopened :: Definitions -> String -> Array Binding
reopened defs name =
  let prefix = name <> "."
      collect acc key = case Map.lookupGT key defs of
        Just item | CU.take (CU.length prefix) item.key == prefix ->
          case item.value of
            AliasBody params _ _ _ _ ->
              let arg p = { at: -1, ty: TNamed (-1) p.name [] }
                  b = { name: CU.drop (CU.length prefix) item.key, typeOnly: true, params
                      , ty: TNamed (-1) item.key (map arg params) }
              in collect (Cons b acc) item.key
            _ -> collect acc item.key
        _ -> A.fromFoldable acc
  in if Map.member ("@namespace#" <> name) defs then collect Nil prefix else []

-- Namespace bodies are declaration scopes, not module dependencies. Bind
-- outer declarations first so a namespace export list may refer forward.
-- Reopened namespaces share their exported classes and overload sets.
check :: Pass -> Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> List Namespace -> Checked
check pass shared queries strict imports body declarations = case declarations of
  Nil ->
    let result = scopedModule pass Map.empty shared queries strict imports body
    in { bindings: result.bindings, diagnostics: result.diagnostics, members: Map.empty }
  _ ->
    let forward = scopedModule Forward Map.empty shared queries strict imports body
        add acc (Namespace n) =
          let merge newer older = older
                { body = older.body <> newer.body, children = newer.children <> older.children
                , exports = newer.exports <> older.exports, clauses = newer.clauses <> older.clauses }
          in Map.insertWith merge n.name n acc
        grouped = foldl add Map.empty (List.reverse declarations)
        -- Each child contributes a value shape and a distinct type space.
        -- Its private aliases are retained under unspellable keys.
        visit preliminary outer acc n =
          let peers = reopened shared n.name
              visiblePeers = peers <> outer
              checked = if preliminary then
                let partial = scopedModule Forward Map.empty shared queries strict visiblePeers n.body
                in { bindings: partial.bindings, diagnostics: [], members: Map.empty }
                else check pass shared queries strict visiblePeers n.body n.children
              names = if List.null n.clauses then map _.name checked.bindings else A.fromFoldable n.exports
              specs = A.concatMap _.names (A.fromFoldable (List.reverse n.clauses))
              index = bindingIndex (A.length specs) (checked.bindings <> outer)
              validate spec = if A.null (lookupBindings index spec.source) &&
                                  A.null (lookupBindings index (queryKey spec.source))
                              then [unknownName spec.at spec.source] else []
              key = "namespace" <> show n.at
              -- Aliasing a namespace also forwards its nested type names.
              collect table b = case A.head (split (Pattern ".") b.name) of
                Just root | root /= b.name && b.typeOnly ->
                  Map.insertWith (<>) root [b { name = CU.drop (CU.length root + 1) b.name }] table
                _ -> table
              inherited = if A.null specs then Map.empty else foldl collect Map.empty outer
              spaces = Map.union checked.members inherited
              exposed = exposeScope Set.empty outer queries key names specs peers checked.bindings [] spaces
              types = namespaces exposed.surface
              qualified = map (\b -> b { name = n.name <> "." <> b.name }) types
              field b = { name: b.name, ty: b.ty, at: n.at, kind: NamedKey, numeric: false, optional: false }
              runtime b = not b.typeOnly && case Map.lookup b.name exposed.surface.origins of
                Just o -> not o.restricted
                Nothing -> true
              public = A.filter runtime exposed.surface.public
              fields = map field public
          in { locals: acc.locals <> [namespaceMarker n.name] <> qualified <> exposed.surface.definitions
             , diagnostics: acc.diagnostics <> checked.diagnostics <> A.concatMap validate specs
             , members: Map.insert n.name types acc.members
             , values: Map.insert n.name fields acc.values }
        empty = { locals: [], diagnostics: [], members: Map.empty, values: Map.empty }
        -- Bind the namespace itself and its peers first, so declaration order
        -- cannot change the meaning of cross-namespace references.
        entries = Map.values grouped
        visible = if all (A.null <<< _.body) entries then forward.bindings <> imports else
          let first = foldl (visit true (forward.bindings <> imports)) empty entries
              parent = scopedModule Forward first.values shared queries strict (imports <> first.locals) body
          in parent.bindings <> first.locals <> imports
        scopes = foldl (visit false visible) empty entries
        final = scopedModule pass scopes.values shared queries strict (imports <> scopes.locals) body
    in { diagnostics: scopes.diagnostics <> final.diagnostics, bindings: final.bindings <> scopes.locals, members: scopes.members }

-- Preserve declaration kind when publishing globals. Only interfaces
-- contribute fields to a declaration of the same name in another file.
interfaces :: Array Stmt -> List Namespace -> Set.Set String
interfaces body spaces =
  let collect prefix statements children =
        let name (Alias _ key _ _ true) = Just (prefix <> key)
            name _ = Nothing
            nested (Namespace n) = collect (prefix <> n.name <> ".") n.body n.children
        in A.mapMaybe name statements <> A.concatMap nested (A.fromFoldable children)
  in Set.fromFoldable (collect "" body spaces)

-- An augmentation sees its enclosing module's imports and private names.
-- Only names declared inside "declare global" become project bindings.
augmentations :: Pass -> String -> Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Binding -> Array Stmt -> List Namespace ->
  { names :: Array Binding, diagnostics :: Array Diagnostic, local :: List Namespace, merge :: Set.Set String }
augmentations pass file shared queries strict globals imports body declarations =
  let global (Namespace n) = n.name == "@global"
      blocks = List.filter global declarations
  in if List.null blocks then { names: [], diagnostics: [], local: declarations, merge: Set.empty }
     else
       let local = List.filter (not <<< global) declarations
           -- Previously published globals are visible, but capturing them as
           -- module-private aliases again would duplicate every prior scope.
           outer = (scopedModule Forward Map.empty shared queries strict (globals <> imports) body).bindings <> imports
           members = A.concatMap (\(Namespace n) -> n.body) (A.fromFoldable (List.reverse blocks))
           children = List.concatMap (\(Namespace n) -> n.children) blocks
           inner = check pass shared queries strict (globals <> outer) members children
           keys = map _.name inner.bindings
           merge = interfaces members children
           surface = (exposeScope merge [] queries ("@global#" <> file) keys [] outer inner.bindings [] inner.members).surface
       in { names: surface.public <> surface.definitions, diagnostics: inner.diagnostics, local, merge }
