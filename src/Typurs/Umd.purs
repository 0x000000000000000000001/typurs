module Typurs.Umd (Registry, publish, mergeRegistry, visible, extend, overlay, reopens) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.Ambient (extendAssignment, mergeFields)
import Typurs.Check.Qualified as Qualified
import Typurs.Check.Types (Definition(..), Definitions, isNamed, isPublic, isReadonly, queryKey, umdAccess)
import Typurs.NameIndex as Names
import Typurs.ScriptMerge as Merge
import Typurs.Checker (Binding)
import Typurs.Modules (Surface, emptySurface, link)
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (ExportClause, History, Namespace(..))
import Typurs.Scanner as S
import Typurs.Syntax (LiteralOrigin(..), Diagnostic, Stmt, Type(..), FieldKind(..))

-- An export-as-namespace declaration aliases its external module, including
-- export assignments. First declaration wins across libraries. Replace
-- that same owner's projection if another graph pass updates its exports.
type Registry = Map.Map String { owner :: String, name :: String, bindings :: Array Binding, sites :: Array Merge.Site }

-- Reopening the global namespace also affects imports of its owner.
-- Publish the global members with the rest of that module on retry.
reopens :: Registry -> List Namespace -> Boolean
reopens registry spaces = not (Map.isEmpty registry) && any (\(Namespace n) -> Map.member n.name registry) spaces

extend :: String -> S.Stream -> History -> Registry -> Map.Map String String -> Array Binding -> Definitions -> Surface -> Surface
extend owner s history registry members globals shared surface
  | Map.isEmpty members = surface
  | otherwise = foldl reopen surface history.cold.globals
  where
  reopen base at =
    let name = S.lexeme s (at + 3)
        prefix = name <> "."
        missing typeOnly key = not (A.any (\b -> b.typeOnly == typeOnly && b.name == key) base.public)
        selected f = isNamed f && isPublic f && Map.member (prefix <> f.name) members && missing false f.name
        fields = case A.find (\b -> not b.typeOnly && b.name == name) globals of
          Just { ty: TObject fs } -> A.filter selected fs
          _ -> []
        binding f = { name: f.name, ty: f.ty, params: [], typeOnly: false, origin: FixedLiteral, isInterface: false }
        origin acc f = Map.insert f.name
          { id: "#global#" <> prefix <> f.name, immutable: isReadonly f, namespace: "", restricted: false
          , importedOnly: false, constEnum: false, implicit: Nothing, members: [] } acc
        member { name: key, definition: AliasBody params ty _ _ isInterface } =
          Just { name: key, ty, params, typeOnly: true, origin: FixedLiteral, isInterface }
        member _ = Nothing
        types = A.mapMaybe member (Qualified.members shared name)
        added = A.filter (missing true <<< _.name) types
        private key = "#" <> owner <> "#" <> key
        distinct item = item.isInterface && not (A.any (\b -> b.name == private item.name) base.definitions)
        -- Keep a single owner-qualified shape for its imports, the
        -- global name, and subsequent declare-module blocks.
        publishType item
          | distinct item =
              let arg p = { at: -1, ty: TNamed (-1) p.name [] }
              in item { ty = TNamed (-1) (private item.name) (map arg item.params) }
          | otherwise = item
        retain item = item { name = private item.name }
        appendType item
          | item.isInterface
          , Just part <- A.find (\b -> b.isInterface && item.name == private b.name && not (missing true b.name)) types
          , map _.name part.params == map _.name item.params =
              item { ty = mergeFields item.ty part.ty }
          | otherwise = item
    in case Map.lookup name registry of
      Just old | old.owner /= owner -> base
      _ | Map.lookup name members /= Just "namespace" -> base
      _ | Map.member "=" base.origins ->
        let entries = map binding fields <> types
            part = emptySurface { public = entries, locals = map _.name entries, origins = foldl origin Map.empty fields }
        in extendAssignment owner ("#global#" <> name) part base
      _ -> base { public = base.public <> map binding fields <> map publishType added
                , definitions = map appendType base.definitions <> map retain (A.filter distinct added)
                , origins = foldl origin base.origins fields }

-- The published namespace already includes its global augmentation.
-- A second binding containing only the added members would hide it.
overlay :: Map.Map String String -> Array Binding -> Array Binding -> Array Binding
overlay members aliases globals
  | A.null aliases || Map.isEmpty members = aliases <> globals
  | otherwise =
      let blockedTypes = Names.fromKeys (A.mapMaybe (\u -> if u.typeOnly then Just u.name else Nothing) aliases)
          blockedVals = Names.fromKeys (A.mapMaybe (\u -> if not u.typeOnly && Map.lookup u.name members == Just "namespace" then Just u.name else Nothing) aliases)
          keep b = if b.typeOnly then not (Names.member b.name blockedTypes) else not (Names.member b.name blockedVals)
      in if Names.isEmpty blockedTypes && Names.isEmpty blockedVals then aliases <> globals
         else aliases <> A.filter keep globals

mergeRegistry :: Registry -> Registry -> Registry
mergeRegistry base added = foldlWithIndex (\nm table ent -> case Map.lookup nm table of
  Just prior | prior.owner /= ent.owner -> table
  _ -> Map.insert nm ent table) base added

publish :: String -> String -> S.Stream -> Boolean -> History -> Array Stmt -> Surface -> Registry -> Registry
publish owner file s skip history body surface registry = foldl register registry history.cold.globals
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
  if Map.isEmpty registry then empty
  else if script || S.hasEscaped s then resolve (A.fromFoldable (Map.values registry))
  else
    let keys = Set.toUnfoldable (Map.keys registry) :: Array String
    in if not (S.containsAny s keys) then empty
       else
         let allEntries = A.fromFoldable (Map.values registry)
             candidates = case allEntries of
               [_] -> allEntries
               _ -> A.filter (\entry -> S.containsAny s [entry.name]) allEntries
         in if A.null candidates then empty else resolve candidates
  where
  empty = { bindings: [], kinds: Map.empty, errors: [] }
  -- Imports and module-local declarations shadow UMD names. Only value
  -- accesses in external modules need the diagnostic. Types remain visible.
  resolve candidates =
      let namespaces = Set.fromFoldable (map (\(Namespace n) -> n.name) spaces)
          available entry = entry.owner /= key && (script || not (Set.member entry.name namespaces))
          -- For one candidate, check for shadowing directly. Imports can
          -- include thousands of qualified names that never need sorting.
          entries = case A.filter available candidates of
            [] -> []
            one@[entry] ->
              let query = queryKey entry.name
                  matches name = name == entry.name || name == query
                  shadows m = m.storage /= "type" && matches m.name
              in if A.any (matches <<< _.name) imports || A.any (A.any shadows <<< Members.declared) body
                 then [] else one
            many ->
              let names = map _.name imports <> A.fromFoldable (Map.keys (Members.kinds body))
                  hidden = Set.fromFoldable names
                  include entry = not (Set.member entry.name hidden || Set.member (queryKey entry.name) hidden)
              in A.filter include many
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
