module Typurs.Namespaces (Checked, check, augmentations, interfaces) where

import Prelude
import Data.Array as A
import Data.Foldable (all, any, foldl)
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Typurs.NamespaceMembers as Members
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Typurs.Checker (Binding, Pass(..), scopedModule, namespaceBody)
import Typurs.Check.Types (Definition(..), Definitions, isNamed, queryKey, unknownName)
import Typurs.Modules (NamespaceTypes, bindingIndex, exposeScope, lookupBindings, namespaces, namespaceMarker)
import Typurs.Parser.Cursor (Namespace(..))
import Typurs.Syntax (Diagnostic, FieldKind(..), Stmt(..), Type(..))

type Checked =
  { bindings :: Array Binding, members :: NamespaceTypes, diagnostics :: Array Diagnostic
  , snapshots :: Map.Map Int (Array Binding) }

-- Reopened global namespaces see qualified types contributed by sibling
-- declaration files. Scan just this prefix of the ordered symbol table.
-- Keep generics as references so aliases can be recursive across files.
reopened :: Definitions -> String -> Array Binding
reopened defs name =
  let prefix = name <> "."
      collect acc key = case Map.lookupGT key defs of
        Just item | CU.take (CU.length prefix) item.key == prefix ->
          case item.value of
            AliasBody params _ _ _ isInterface ->
              let arg p = { at: -1, ty: TNamed (-1) p.name [] }
                  b = { name: CU.drop (CU.length prefix) item.key, isInterface, typeOnly: true, params
                      , ty: TNamed (-1) item.key (map arg params) }
              in collect (Cons b acc) item.key
            _ -> collect acc item.key
        _ -> A.fromFoldable acc
  in if Map.member ("@namespace#" <> name) defs then collect Nil prefix else []

-- Namespace bodies are declaration scopes, not module dependencies. Bind
-- outer declarations first so a namespace export list may refer forward.
-- Reopened namespaces share their exported classes and overload sets.
check :: Pass -> Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> List Namespace -> Checked
check = checkIn Nothing

checkIn :: Maybe (Map.Map String String) -> Pass -> Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> List Namespace -> Checked
checkIn enclosing pass shared queries strict imports body declarations = case declarations of
  Nil ->
    let result = namespaceBody enclosing pass Map.empty shared queries strict imports body
    in { bindings: result.bindings, diagnostics: result.diagnostics, members: Map.empty, snapshots: Map.empty }
  _ ->
    let forward = namespaceBody enclosing Forward Map.empty shared queries strict imports body
        add acc (Namespace n) =
          let append older =
                let prev = older.item
                    item = prev
                      { body = prev.body <> n.body, children = n.children <> prev.children
                      , exports = n.exports <> prev.exports, clauses = n.clauses <> prev.clauses }
                in { item, parts: A.snoc older.parts n }
              group = case Map.lookup n.name acc of
                Just older -> append older
                Nothing -> { item: n, parts: [n] }
          in Map.insert n.name group acc
        outerKinds = case enclosing of
          Nothing -> Members.kinds body
          Just earlier -> Map.union (Members.kinds body) earlier
        grouped = foldl add Map.empty (List.reverse declarations)
        -- Each child contributes a value shape and a distinct type space.
        -- Its private aliases are retained under unspellable keys.
        visit preliminary outer acc group =
          let n = group.item
              peers = reopened shared n.name
              visiblePeers = outer <> peers
              runtimeScope = A.any (not <<< _.ambient) group.parts
              kinds = Members.kinds n.body
              nested = Just outerKinds
              joined = checkIn nested (if preliminary then Forward else pass) shared queries strict visiblePeers n.body n.children
              exported part = if part.ambient && List.null part.clauses then
                  map _.name (A.concatMap Members.declared part.body) <> map (\(Namespace child) -> child.name) (A.fromFoldable part.children)
                else A.fromFoldable part.exports
              names = if runtimeScope then A.concatMap exported group.parts
                      else if List.null n.clauses then map _.name joined.bindings else A.fromFoldable n.exports
              selected = Set.fromFoldable names
              -- Reopenings share only exports. Check each lexical block with
              -- the merged public table when local declarations can shadow
              -- siblings. A single block needs no extra traversal.
              private part =
                let own = Members.exports part
                in not part.ambient && (A.any (\d -> not (Set.member d.name own)) (A.concatMap Members.declared part.body)
                     || any (\(Namespace child) -> not child.exported) part.children)
              isolate = not preliminary && A.length group.parts > 1 && A.any private group.parts
              publicPeer b = case A.head (split (Pattern ".") b.name) of
                Just first -> Set.member first selected || CU.take 1 first == "#"
                _ -> false
              children = A.fromFoldable n.children
              childName (Namespace child) = child.name
              childNames = Set.fromFoldable (map childName children)
              siblingNames = A.filter (\b -> publicPeer b || Set.member b.name childNames) joined.bindings
              siblingKinds = Just (Map.union kinds outerKinds)
              childValue table b = case b.ty of
                TObject fs | not b.typeOnly && Set.member b.name childNames ->
                  Map.insert b.name { active: true, fields: fs } table
                _ -> table
              childValues = foldl childValue Map.empty joined.bindings
              checkPart part =
                let own = Members.kinds part.body
                    -- A class or function declared in this block supplies
                    -- its own call/construct signature during augmentation.
                    local table member = Map.update (\space -> Just (space { fields = A.filter isNamed space.fields })) member table
                    childScope = foldl local childValues (Map.keys own)
                    inner = namespaceBody siblingKinds pass childScope shared queries strict (visiblePeers <> siblingNames) part.body
                in { part, inner }
              fragments = if isolate then map checkPart group.parts else []
              publicBody part =
                let visibleNames = Set.fromFoldable (exported part)
                    publish stmt = A.any (\b -> Set.member b.name visibleNames) (Members.declared stmt)
                in A.filter publish part.body
              conflict d = A.elem d.code [2300, 2393, 2403, 2428, 2451, 2687, 2717]
              inChild d = A.any (\(Namespace child) -> d.at >= child.at && d.at <= child.last) children
              checked = if not isolate then joined else
                let chosen entry =
                      let included = Set.fromFoldable (exported entry.part)
                      in A.filter (\b -> Set.member b.name included && not b.typeOnly) entry.inner.bindings
                    merged = namespaceBody nested pass Map.empty shared queries strict visiblePeers (A.concatMap publicBody group.parts)
                    values = A.concatMap chosen fragments
                    changed = Set.fromFoldable (map _.name values)
                    keep b = b.typeOnly || not (Set.member b.name changed)
                in joined { bindings = A.filter keep joined.bindings <> values
                          , diagnostics = A.filter conflict merged.diagnostics <> A.filter inChild joined.diagnostics <>
                              A.concatMap (_.diagnostics <<< _.inner) fragments }
              snapshot table part =
                let bindings = case A.find (\p -> p.part.at == part.at) fragments of
                      Just entry -> entry.inner.bindings
                      Nothing -> checked.bindings
                in if part.ambient then table else Map.insert part.at bindings table
              snapshots = if preliminary then Map.empty else foldl snapshot checked.snapshots group.parts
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
              field b =
                let kind = case Map.lookup b.name kinds of
                      Just "const" -> ReadonlyKey
                      _ -> NamedKey
                in { name: b.name, ty: b.ty, at: n.at, kind, numeric: false, optional: false }
              hasValue b = not b.typeOnly && case Map.lookup b.name exposed.surface.origins of
                Just o -> not o.restricted
                Nothing -> true
              public = A.filter hasValue exposed.surface.public
              fields = map field public
              active = not (A.null fields) || A.any Members.instantiated group.parts
              conflicts = if preliminary || not runtimeScope then [] else Members.mergeErrors body group.parts
          in { locals: acc.locals <> [namespaceMarker n.name] <> qualified <> exposed.surface.definitions
             , diagnostics: acc.diagnostics <> conflicts <> checked.diagnostics <> A.concatMap validate specs
             , members: Map.insert n.name types acc.members
             , snapshots: Map.union snapshots acc.snapshots
             , values: Map.insert n.name { fields, active } acc.values }
        empty = { locals: [], diagnostics: [], members: Map.empty, values: Map.empty, snapshots: Map.empty }
        -- Bind the namespace itself and its peers first, so declaration order
        -- cannot change the meaning of cross-namespace references.
        entries = Map.values grouped
        runtime = any (\(Namespace n) -> not n.ambient) declarations
        shallow = case pass of
          Forward -> true
          _ -> false
        visible = if shallow || not runtime && all (A.null <<< _.body <<< _.item) entries then imports <> forward.bindings else
          let first = foldl (visit true (imports <> forward.bindings)) empty entries
              parent = namespaceBody enclosing (if runtime then pass else Forward) first.values shared queries strict (imports <> first.locals) body
          in imports <> parent.bindings <> first.locals
        scopes = foldl (visit false visible) empty entries
        final = namespaceBody enclosing pass scopes.values shared queries strict (imports <> scopes.locals) body
    in { diagnostics: scopes.diagnostics <> final.diagnostics, bindings: final.bindings <> scopes.locals
       , members: scopes.members, snapshots: scopes.snapshots }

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
