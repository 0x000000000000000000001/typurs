module Typurs.Umd (Registry, publish, visible) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..), contains)
import Typurs.Check.Types (queryKey, umdAccess)
import Typurs.ScriptMerge as Merge
import Typurs.Checker (Binding)
import Typurs.Modules (Surface, link)
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (ExportClause, History, Namespace(..))
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Stmt, Type(..), FieldKind(..))

-- An export-as-namespace declaration aliases its external module, including
-- export assignments. First declaration wins across libraries. Replace
-- that same owner's projection if another graph pass updates its exports.
type Registry = Map.Map String { owner :: String, name :: String, bindings :: Array Binding, sites :: Array Merge.Site }

publish :: String -> String -> S.Stream -> Boolean -> History -> Array Stmt -> Surface -> Registry -> Registry
publish owner file s skip history body surface registry = foldl register registry history.globals
  where
  members = Merge.moduleSites owner file s skip history body surface.public
  register table at =
    let name = S.lexeme s (at + 3)
        spec = { at, source: "=", local: name, typeOnly: false, defaultImport: false }
        dep = { at, first: at, last: at + 3, path: owner, names: [spec], bare: false, forward: false }
        freeze field = case Map.lookup field.name surface.origins of
          Just origin | origin.immutable -> field { kind = ReadonlyKey }
          _ -> field
        protect b = case b.ty of
          TObject fs | not b.typeOnly && not (Map.member "=" surface.origins) -> b { ty = TObject (map freeze fs) }
          _ -> b
    in case Map.lookup name table of
      Just prior | prior.owner /= owner -> table
      _ ->
        let linked = link s false (Just owner) dep surface
            -- Treat the global as an ambient namespace when checking
            -- conflicts, retaining positions in the original library.
            position = file <> "(" <> S.positionAt s (S.start s (at + 3)) <> "): error TS"
            root = { key: owner, position, offset: S.start s (at + 3), skip, part: -1, path: name, name, kind: "ambient-namespace" }
            sites = A.cons root (map (\m -> m { path = name <> "." <> m.path }) members)
        in Map.insert name { name, owner, bindings: map protect linked.bindings, sites } table

-- Each namespace can carry hundreds of qualified type bindings. In an
-- external declaration file under skipLibCheck, independent signatures
-- only need a UMD name when the file can refer to it. A substring check
-- admits extra names in comments or strings. Keep the whole registry for
-- escaped identifiers and scripts, which can reopen a global namespace.
visible :: S.Stream -> Boolean -> Boolean -> Boolean -> String -> Array Binding -> Array Stmt -> List Namespace -> List ExportClause -> Registry ->
  { bindings :: Array Binding, kinds :: Map.Map String String, errors :: Array Diagnostic }
visible s skip script allow key imports body spaces clauses registry =
  if Map.isEmpty registry then empty else
      let text = if skip && not script then S.slice s 0 (S.start s (S.count s)) else ""
          allNames = script || not skip || contains (Pattern "\\u") text
          mentioned entry = allNames || contains (Pattern entry.name) text
          candidates = A.filter mentioned (A.fromFoldable (Map.values registry))
      in if A.null candidates then empty else resolve candidates
  where
  empty = { bindings: [], kinds: Map.empty, errors: [] }
  -- Imports and module-local declarations shadow UMD names. Only value
  -- accesses in external modules need the diagnostic. Types remain visible.
  resolve candidates =
      let names = map _.name imports <> A.fromFoldable (Map.keys (Members.kinds body))
          namespaces = Set.fromFoldable (map (\(Namespace n) -> n.name) spaces)
          hidden = Set.fromFoldable names
          include entry = entry.owner /= key && not (Set.member entry.name hidden || Set.member (queryKey entry.name) hidden)
            && (script || not (Set.member entry.name namespaces))
          entries = A.filter include candidates
          storage = if script || allow then "import" else "umd"
          -- A script can reopen the namespace. Keep the existing binding
          -- at the script's level so the ordinary namespace merge applies.
          add acc entry = if Set.member entry.name namespaces then acc else Map.insert entry.name storage acc
          kinds = foldl add Map.empty entries
          exported clause = if clause.from >= 0 then [] else A.mapMaybe
            (\spec -> if Map.member spec.source kinds then Just (umdAccess spec.at spec.source) else Nothing) clause.names
          errors
            | script || allow = []
            | otherwise = A.concatMap exported (A.fromFoldable clauses)
      in { bindings: A.concatMap _.bindings entries, kinds, errors }
