module Typurs.Modules (Surface, Edge, Origin, Publication, NamespaceTypes, namespaces, namespaceMarker, emptySurface, withLocals, expose, exposeAmbient, exposeScope, exposeNested, exposeNestedValues, link, linkWith, linkWithIndex, unresolved, BindingIndex, bindingIndex, directBindingIndex, lookupBindings) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Set as Set
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Data.Traversable (traverse)
import Data.String.CodeUnits as CU
import Typurs.Check.Implicit as Implicit
import Typurs.ExportNames as Exposed
import Typurs.Check.Qualified as Qualified
import Typurs.Checker (Binding)
import Typurs.ExportSuggestion as Suggestion
import Typurs.Check.Relation (fieldsOf)
import Typurs.Check.Types as Types
import Typurs.Check.Types (Definitions, optional, receiverType, isCall, isConstruct, isClassKey, fieldNamed, isNamed, isPublic, queryKey)
import Typurs.Memo (withTypeMemo)
import Typurs.Modules.Qualification as Qualification
import Typurs.NameIndex as Names
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (Dependency, Namespace(..), Specifier)
import Typurs.Scanner as S
import Typurs.Syntax (LiteralOrigin(..), Field, FieldKind(..), Stmt(..), Type(..), Diagnostic)

-- Exports and named imports may request many names from the same table.
-- Keep every match in declaration order, including both sides of classes.
-- Transient scopes use the number of requested names. For a published
-- module the compiler uses its export count and shares the index.
data BindingIndex = Direct (Array Binding) | Indexed (Names.Grouped Binding)

directBindingIndex :: Array Binding -> BindingIndex
directBindingIndex = Direct

bindingIndex :: Int -> Array Binding -> BindingIndex
bindingIndex count bindings
  | count <= 12 || A.length bindings <= 12 = Direct bindings
  | otherwise = Indexed (Names.groupPairs (map _.name bindings) bindings)

lookupBindings :: BindingIndex -> String -> Array Binding
lookupBindings (Direct bindings) name = A.filter (\b -> b.name == name) bindings
lookupBindings (Indexed grouped) name = case Names.lookupGroup name grouped of
  Names.GroupNone -> []
  Names.GroupOne b -> [b]
  Names.GroupMany bs -> A.fromFoldable bs

hasBinding :: BindingIndex -> String -> Boolean
hasBinding (Direct bindings) name = A.any (\b -> b.name == name) bindings
hasBinding (Indexed grouped) name = isJust (Names.lookupFirst name grouped)

-- The definitions captured by an exported function belong to its own
-- module, even when the importer declares an unrelated type of the same name.
type Origin = { id :: String, restricted :: Boolean, importedOnly :: Boolean, immutable :: Boolean, constEnum :: Boolean, implicit :: Maybe Implicit.Auto, namespace :: String, members :: Array Binding }
type Surface =
  { shorthand :: Boolean, public :: Array Binding, definitions :: Array Binding
  , origins :: Map.Map String Origin
  , locals :: Array String, renamed :: Map.Map String String }
type NamespaceTypes = Map.Map String (Array Binding)
type Edge = { key :: String, dep :: Dependency, surface :: Surface, star :: Boolean }
type Publication = { surface :: Surface, errors :: Array Diagnostic }

emptySurface :: Surface
emptySurface = { shorthand: false, public: [], definitions: [], origins: Map.empty, locals: [], renamed: Map.empty }

-- Local declarations without modifiers use
-- the canonical file and name, so diamond re-exports compare by identity.
newOrigin :: String -> Origin
newOrigin id = { id, restricted: false, importedOnly: false, immutable: false, constEnum: false
               , implicit: Nothing, namespace: "", members: [] }

origin :: String -> String -> Surface -> Origin
origin file name surface = fromMaybe
  ((newOrigin (file <> "#" <> name)) { namespace = if surface.shorthand then file else "" })
  (Map.lookup name surface.origins)

-- The namespace meaning is independent of the value and type meanings.
-- Record it even for a module with no exported types, for lookup errors.
namespaceMarker :: String -> String -> Type -> Binding
namespaceMarker = namespaceMarkerAt (-1)

namespaceMarkerAt :: Int -> String -> String -> Type -> Binding
namespaceMarkerAt at name label value = { name: "@namespace#" <> name, ty: Qualified.markerAt at label value, origin: FixedLiteral, isInterface: false, typeOnly: true, params: [] }

namespaces :: Surface -> Array Binding
namespaces surface =
  let nested b = case Map.lookup b.name surface.origins of
        Just item -> map (\t -> t { name = b.name <> "." <> t.name }) item.members
        Nothing -> []
  in A.filter namespaceType surface.public <> A.concatMap nested surface.public

-- Markers are entries in a lexical environment, never member names.
-- A namespace import gets its own marker when it is linked. Prefixing
-- the marker with another namespace makes it unreachable and would
-- duplicate its whole value tree every time the name is qualified.
namespaceType :: Binding -> Boolean
namespaceType b = b.typeOnly && (CU.charAt 0 b.name /= Just '@' || ordinary b.name)
  where
  ordinary name = CU.take 11 name /= "@namespace#" && CU.take 10 name /= "@implicit#" &&
    CU.take 11 name /= "@aliasType#" && CU.take 12 name /= "@aliasValue#" &&
    CU.take 12 name /= "@importOnly#" && CU.take 12 name /= "@exportOnly#" &&
    CU.take 6 name /= "@base#"

-- An export assignment is the CommonJS module itself. A default import
-- and an import assignment access that symbol, including its type space.
assigned :: Surface -> Boolean
assigned = Map.member "=" <<< _.origins

importKey :: Surface -> String -> String
importKey surface key
  | key == "=" || key == "default" && assigned surface = if assigned surface then "=" else "*"
  | otherwise = key

-- Preserve spellings for diagnostics without exposing private bindings.
-- The syntax is authoritative even when checking a file with no exports
-- skipped building its binding table. A re-export creates no local name.
withLocals :: Array Stmt -> List Namespace -> Array Edge -> Array Specifier -> Surface -> Surface
withLocals body spaces edges specs surface =
  let imports = A.filter (not <<< _.forward <<< _.dep) edges
      declared = map _.name (A.concatMap Members.declared body)
      nested (Namespace n) = n.name
      locals = declared <> map nested (A.fromFoldable spaces)
        <> A.concatMap (map _.local <<< _.names <<< _.dep) imports
      -- Explicit exports can use another import of the same symbol. An
      -- export star never counts as a local rename.
      earlier a b = if a.at < b.at then a else b
      record acc spec = case Map.lookup spec.local surface.origins of
        Just item -> Map.insertWith earlier item.id spec acc
        Nothing -> acc
      equivalent = foldl record Map.empty specs
      aliases table edge =
        let add acc n =
              let key = importKey edge.surface n.source
                  id = if key == "*" then edge.key <> "#*" else (origin edge.key key edge.surface).id
              in case Map.lookup id equivalent of
                Just spec -> Map.insertWith earlier n.local spec acc
                Nothing -> acc
        in foldl add table edge.dep.names
      direct = foldl (\acc spec -> Map.insertWith earlier spec.source spec acc) Map.empty specs
      renamed = if A.null specs then Map.empty else map _.local (foldl aliases direct imports)
  in surface { locals = locals, renamed = renamed }

-- An export assignment can share its namespace with declarations
-- exported by the file. Export lists alias names for named imports
-- only. A direct declaration takes priority when the spaces clash.
assignmentDeclarations :: Surface -> Array Binding
assignmentDeclarations surface
  | not (assigned surface) = []
  | otherwise =
      let aliases = Set.fromFoldable (Map.values surface.renamed)
          declared b = b.name /= "=" && not (Set.member b.name aliases) && (namespaceType b || case Map.lookup b.name surface.origins of
            Just item -> item.namespace /= ""
            _ -> false)
      in namespaces (surface { public = A.filter declared surface.public })

-- Keep the syntactic origin of a restriction. An ordinary re-export of
-- an import type retains its TS1361 diagnosis across module boundaries.
namedOrigins :: String -> Map.Map String Origin -> BindingIndex -> Array Edge -> Array Specifier -> Map.Map String Origin
namedOrigins file local locals edges specs
  | A.null specs = Map.empty
  | otherwise =
      let register table edge =
            let add acc n =
                  let key = importKey edge.surface n.source
                      item
                        | (key == "=" || key == "*") && assigned edge.surface =
                            let target = origin edge.key "=" edge.surface
                            in target { members = target.members <> assignmentDeclarations edge.surface }
                        | key == "*" = (newOrigin (edge.key <> "#*")) { namespace = edge.key, members = namespaces edge.surface }
                        | otherwise = origin edge.key key edge.surface
                      source = if n.typeOnly && not edge.dep.forward then item { restricted = true, importedOnly = true } else item
                  in Map.insert n.local source acc
            in if edge.star then table else foldl add table edge.dep.names
          sources = foldl register local edges
          exposeName acc spec =
            let item = fromMaybe (newOrigin (file <> "#" <> spec.source))
                  (Map.lookup spec.source sources)
                -- A type import may share a name with a distinct local
                -- value. That value is available to an ordinary export.
                own = item.restricted && A.any (not <<< _.typeOnly) (lookupBindings locals spec.source)
                visible = if own then item { id = file <> "#" <> spec.source, restricted = false, importedOnly = false, constEnum = false, implicit = Nothing } else item
            in Map.insert spec.local (visible { restricted = visible.restricted || spec.typeOnly
                              , importedOnly = not spec.typeOnly && visible.importedOnly, immutable = false }) acc
      in foldl exposeName Map.empty specs

-- A star contributes no local variables and never forwards default.
-- Explicit names win regardless of order. When paths converge on a single
-- declaration, a value export takes precedence over a type-only path.
publishStars :: Surface -> Array Edge -> Publication
publishStars surface edges =
  let exports = A.partition (assigned <<< _.surface) (A.filter _.star edges)
      stars = exports.no
      invalidStars = map (\edge -> { at: edge.dep.at, site: -1, code: 2498, message: "Module '" <> edge.dep.path <> "' uses 'export =' and cannot be used with 'export *'." }) exports.yes
  in if A.null stars then { surface, errors: invalidStars }
     else
       let explicit = Set.fromFoldable (map _.name surface.public)
           visit state edge =
             let only = A.any _.typeOnly edge.dep.names
                 add acc b
                   | b.name == "default" || Set.member b.name explicit = acc
                   | otherwise =
                       let item = origin edge.key b.name edge.surface
                           value = item { restricted = only || item.restricted, importedOnly = not only && item.importedOnly }
                           insert x = acc { names = Map.insert b.name x acc.names }
                       in case Map.lookup b.name acc.names of
                         Nothing -> insert { at: edge.dep.first, path: edge.dep.path, value }
                         Just prev | prev.at == edge.dep.first -> acc
                         Just prev | prev.value.id == value.id ->
                           if prev.value.restricted && not value.restricted then insert (prev { value = value }) else acc
                         Just _ | Set.member edge.key state.seen -> acc
                         Just prev ->
                           let chosen = if prev.value.restricted && not value.restricted then
                                 insert { at: edge.dep.first, path: edge.dep.path, value }
                               else acc
                           in chosen { conflicts = Map.insert b.name prev.path acc.conflicts }
                 next = foldl add { names: state.names, conflicts: Map.empty } edge.surface.public
                 conflict name path =
                   { at: edge.dep.first, site: -1, code: 2308, message: "Module '" <> path <>
                       "' has already exported a member named '" <> name <> "'. Consider explicitly re-exporting to resolve the ambiguity." }
                 errors = map (\(Tuple name path) -> conflict name path) (Map.toUnfoldable next.conflicts)
             in { names: next.names, errors: state.errors <> errors, seen: Set.insert edge.key state.seen }
           result = foldl visit { names: Map.empty, errors: [], seen: Set.empty } stars
           contributed edge =
             let chosen b = case Map.lookup b.name result.names of
                   Just entry -> entry.at == edge.dep.first
                   Nothing -> false
             in A.filter chosen edge.surface.public
           public = surface.public <> A.concatMap contributed stars
           origins = Map.union surface.origins (map _.value result.names)
       in { surface: surface { public = public, origins = origins }, errors: invalidStars <> result.errors }

expose :: Names.Index Unit -> Array Stmt -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
expose ambientGlobalNames body globals = publishScope ambientGlobalNames false false body true Nothing globals Set.empty []

-- Imports of a quoted ambient module come from link and already refer
-- to their declaring file. Its enclosing declarations can be re-exported.
exposeAmbient :: Names.Index Unit -> Maybe String -> Array Stmt -> Array Binding -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
exposeAmbient ambientGlobalNames target body globals = publishScope ambientGlobalNames false false body true target globals Set.empty

-- An ambient namespace resolves aliases against the enclosing declarations.
-- Only names declared in its own scope are captured and renamed here.
exposeScope :: Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
exposeScope = publishScope (Names.fromKeys []) false false [] false Nothing []

-- Nested namespaces inside the same file already assign file-unique keys
-- based on their token offset. Keep descendant private definitions under
-- their existing keys until the enclosing module or global boundary.
-- Reopened namespace peers already point to globally qualified shared keys,
-- so forward them directly without emitting redundant private wrapper aliases.
exposeNested :: Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
exposeNested = publishScopeWith (Names.fromKeys []) false true true [] false Nothing []

exposeNestedValues :: Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
exposeNestedValues = publishScopeWith (Names.fromKeys []) true true true [] false Nothing []

-- At a module boundary every imported type has already been qualified
-- in its declaring module. A second walk would capture unrelated names
-- from the importer, for example a private alias shadowing Array.
-- Lexical peers in namespaces still need their enclosing scope.
publishScope :: Names.Index Unit -> Boolean -> Boolean -> Array Stmt -> Boolean -> Maybe String -> Array Binding -> Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
publishScope ambientGlobalNames = publishScopeWith ambientGlobalNames false

publishScopeWith :: Names.Index Unit -> Boolean -> Boolean -> Boolean -> Array Stmt -> Boolean -> Maybe String -> Array Binding -> Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
publishScopeWith ambientGlobalNames valuesOnly keepPrivate directPeers body linked targetFile globals globalInterfaces enclosing queries file exports specs imports locals edges spaces =
  let run _ = publishScopeBody ambientGlobalNames valuesOnly keepPrivate directPeers body linked targetFile globals globalInterfaces enclosing queries file exports specs imports locals edges spaces
  in if A.length locals >= 2 || not (Map.isEmpty spaces) then withTypeMemo run else run unit

publishScopeBody :: Names.Index Unit -> Boolean -> Boolean -> Boolean -> Array Stmt -> Boolean -> Maybe String -> Array Binding -> Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
publishScopeBody ambientGlobalNames valuesOnly keepPrivate directPeers body linked targetFile globals globalInterfaces enclosing queries file exports specs imports locals edges spaces
  | A.null locals && A.null body && Map.isEmpty spaces && A.null specs && Set.isEmpty queries && A.null exports =
      if A.null edges then { surface: emptySurface, errors: [] }
      else publishStars emptySurface edges
  | otherwise =
  let noQueries = Set.isEmpty queries
      noSpecs = A.null specs
      isPrivate b = CU.charAt 0 b.name == Just '#'
      isDirectEnum = case _ of
        TEnumMember _ _ _ _ -> true
        TUnion ts | Just (TEnumMember _ _ _ _) <- A.head ts -> true
        _ -> false
      -- Single pass over imports to split @typeof# markers, namespaceType aliases,
      -- private flag, direct enums, and queried values.
      impStep acc b =
        if b.typeOnly && CU.charAt 0 b.name == Just '@' && CU.take 8 b.name == "@typeof#" then
          if noQueries then acc else acc { typeVals = Cons (b { name = CU.drop 8 b.name }) acc.typeVals }
        else
          let isNs = namespaceType b
              aliases' = if isNs then Cons b acc.aliases else acc.aliases
              hasPriv' = acc.hasPriv || (isNs && isPrivate b)
              enums' = if isNs && isDirectEnum b.ty then Set.insert b.name acc.enums else acc.enums
              qVals' = if not noQueries && not b.typeOnly && Set.member b.name queries then Cons b acc.qVals else acc.qVals
          in { aliases: aliases', typeVals: acc.typeVals, qVals: qVals', hasPriv: hasPriv', enums: enums' }
      impFold = foldl impStep { aliases: Nil, typeVals: Nil, qVals: Nil, hasPriv: false, enums: Set.empty } imports
      importedAliases = A.fromFoldable (List.reverse impFold.aliases)
      -- Single pass over locals for namespaceType aliases, namedLocalAliases, private flag, enums, and queried values.
      locStep acc b =
        let isNs = namespaceType b
            priv = isNs && isPrivate b
            named' = if isNs && (not keepPrivate || not priv) then Cons b acc.named else acc.named
            hasPriv' = acc.hasPriv || (not keepPrivate && priv)
            enums' = if isNs && isDirectEnum b.ty then Set.insert b.name acc.enums else acc.enums
            qVals' = if not noQueries && not b.typeOnly && Set.member b.name queries then Cons b acc.qVals else acc.qVals
        in { named: named', qVals: qVals', hasPriv: hasPriv', enums: enums' }
      locFold = foldl locStep { named: Nil, qVals: Nil, hasPriv: impFold.hasPriv, enums: impFold.enums } locals
      namedLocalAliases = A.fromFoldable (List.reverse locFold.named)
      exportedNames = Exposed.index exports
      visible b = Exposed.allows exportedNames b.name (if b.typeOnly then Exposed.TypeName else Exposed.ValueName)
      prefix = "#" <> file <> "#"
      private name = prefix <> name
      -- Follow a reference only if it passes every type parameter
      -- unchanged, in declaration order. A reordered or specialized
      -- reference must keep its own definition for substitution.
      allForwarded ps args = go 0 (A.length args)
        where
        go i n
          | i >= n = true
          | otherwise = case A.index ps i, A.index args i of
              Just param, Just { ty: TNamed (-1) name [] } | param.name == name -> go (i + 1) n
              _, _ -> false
      directAlias b
        | TNamed (-1) target args <- b.ty
        , (linked && CU.charAt 0 target == Just '#') || directPeers
        , A.length args == A.length b.params
        , A.null args || allForwarded b.params args = Just target
        | otherwise = Nothing
      -- Recursive references in an augmentation follow the target's
      -- merged type, not a second, isolated copy of the interface.
      ownTarget b = case targetFile of
        Just owner | b.isInterface -> "#" <> owner <> "#" <> b.name
        _ -> private b.name
      -- A namespace alias in the enclosing file can refer to a definition
      -- retained in this very scope. Its qualified key moves with that type.
      aliasTarget b = case directAlias b of
        Just target | Just _ <- targetFile, A.any (\entry -> entry.name == target) importedAliases -> private target
        Just target -> target
        Nothing -> private b.name
      localNames =
        let nImp = A.length importedAliases
            nLoc = A.length namedLocalAliases
        in if nImp == 0 && nLoc == 0 then Names.fromKeys [] `constEmpty` unit
           else if nImp == 0 then Names.fromArrays (map _.name namedLocalAliases) (map ownTarget namedLocalAliases)
           else if nLoc == 0 then Names.fromArrays (map _.name importedAliases) (map aliasTarget importedAliases)
           else Names.fromArrays (map _.name importedAliases <> map _.name namedLocalAliases) (map aliasTarget importedAliases <> map ownTarget namedLocalAliases)
      constEmpty _ _ = Names.fromArrays [] []
      directEnums = locFold.enums
      enumNames =
        if Set.isEmpty directEnums then Set.empty
        else
          let addAliasEnum acc b = case b.ty of
                TNamed _ target [] | Set.member target directEnums -> Set.insert b.name acc
                _ -> acc
          in foldl addAliasEnum (foldl addAliasEnum directEnums importedAliases) namedLocalAliases
      hasPrivate = locFold.hasPriv
      -- A public alias can refer to an unexported value. Capture its type
      -- in the originating module, including the value side of type imports.
      selected values = if noQueries then [] else
        A.filter (\b -> not b.typeOnly && Set.member b.name queries) values
      -- A consumer may shadow a global used by a typeof query. Bind it
      -- in the declaring scope without making it a legal named export.
      -- Later entries for imports and local declarations take priority.
      globalValues = if noQueries then [] else selected globals
      importedValues = if noQueries then [] else A.fromFoldable (List.reverse impFold.qVals)
      localValues = if noQueries then [] else A.fromFoldable (List.reverse locFold.qVals)
      typeValues = if noQueries then [] else A.fromFoldable (List.reverse impFold.typeVals)
      queryNames = if noQueries then Set.empty else
        let addNames acc xs = foldl (\s b -> Set.insert b.name s) acc xs
        in addNames (addNames (addNames (addNames Set.empty globalValues) importedValues) localValues) typeValues
      exported = Qualification.binding { file, prefix, linked, hasPrivate, localNames, enumNames, queryNames, globalInterfaces, ambientGlobalNames }
      -- The public binding and its hidden definition share the qualified
      -- body. Preserve declaration order and both meanings of a class.
      -- Export lists may select a declaration repeatedly, also through
      -- aliases. Capture its lexical references once per declaration.
      sources = if noSpecs then Set.empty else Set.fromFoldable (map _.source specs)
      isBaseMarker b = b.typeOnly && CU.charAt 0 b.name == Just '@' && CU.take 6 b.name == "@base#"
      qualifyLocal b =
        if valuesOnly then
          if not b.typeOnly && (visible b || (not noSpecs && Set.member b.name sources) || (not noQueries && Set.member b.name queries))
          then exported b else b
        else if namespaceType b || isBaseMarker b || visible b || (not noSpecs && Set.member b.name sources) || (not noQueries && Set.member b.name queries)
          then exported b else b
      captured = map qualifyLocal locals
      qualifyOuter b =
        if valuesOnly && b.typeOnly then b
        else if not noSpecs && Set.member b.name sources then exported b else b
      imported = if linked || directPeers then identity else exported
      hidden capture b = if keepPrivate && isPrivate b then capture b else (capture b) { name = private b.name }
      retained b = case directAlias b of
        Just _ -> Nothing
        Nothing -> Just (hidden (case targetFile of
          Just _ -> exported
          Nothing -> imported) b)
      query capture b = (capture b) { name = queryKey (private b.name), typeOnly = true }
      -- Keep the original declaration across imports and renamed exports.
      -- Forwarding object shapes lets a structural comparison identify
      -- identical applications before expanding mapped properties. Leave
      -- conditional bodies exposed to their caller's inference context.
      sharedShape b = case b.ty of
        TObject _ -> true
        TConditional _ _ _ _ _ -> false
        _ -> not (A.null b.params)
      -- The value exported by a class has a readonly prototype whose
      -- instance type includes declarations merged by other modules.
      withPrototype b = case b.ty of
        TObject fs
          | Just {ty: TFunction _ _ (TNamed _ name args)} <- A.find isClassKey fs
          , Nothing <- fieldNamed "prototype" fs ->
              let ty = TNamed (-1) name (map (\arg -> arg { ty = TAny }) args)
                  field = { at: -1, numeric: false, kind: ReadonlyKey, name: "prototype", optional: false, ty }
              in b { ty = TObject (A.snoc fs field) }
        _ -> b
      publish capture b
        | linked && not b.typeOnly = withPrototype (capture b)
        | b.typeOnly && sharedShape b, Just target <- Names.lookup b.name localNames =
            let arg p = { at: -1, ty: TNamed (-1) p.name [] }
                local = capture b
            in local { ty = TNamed (-1) target (map arg local.params) }
        | otherwise = capture b
      publishLocal b
        | linked && not b.typeOnly = withPrototype b
        | b.typeOnly && sharedShape b =
            let mbTarget = case targetFile of
                  Nothing | namespaceType b && (not keepPrivate || not (isPrivate b)) -> Just (private b.name)
                  _ -> Names.lookup b.name localNames
            in case mbTarget of
                 Just target ->
                   let arg p = { at: -1, ty: TNamed (-1) p.name [] }
                   in b { ty = TNamed (-1) target (map arg b.params) }
                 Nothing -> b
        | otherwise = b
      namespace name types = (newOrigin (file <> "#" <> name)) { namespace = name, members = map exported types }
      -- An import() namespace preserves const declarations through
      -- export stars. Explicit export specifiers introduce aliases
      -- with their own writability, handled in namedOrigins.
      -- Preserve const-enum identity through aliases and export stars.
      -- Ordinary ambient enums have the same object type at runtime.
      rememberName table storage name
        | storage == "const-enum" =
            if noSpecs && not (Map.member name exportedNames) then table
            else Map.insert name ((newOrigin (file <> "#" <> name)) { constEnum = true }) table
        | name /= "default" && Map.member name exportedNames && (storage == "const" || storage == "ambient") =
            Map.insert name ((newOrigin (file <> "#" <> name)) { immutable = true }) table
        | otherwise = table
      -- A direct export has a fixed type. A variable exposed by an
      -- export list or assignment instead retains its evolving origin.
      constants table stmt = case stmt of
        Var _ storage name TInfer value
          | not noSpecs && Set.member name sources && not (Map.member name exportedNames)
          , Just kind <- Implicit.evolving storage value ->
              Map.insert name ((newOrigin (file <> "#" <> name)) { implicit = Just kind }) table
        Var _ storage name _ _ -> rememberName table storage name
        Destructure storage _ _ _ | storage == "const" || storage == "ambient" ->
          foldl (\t m -> rememberName t storage m.name) table (Members.declared stmt)
        _ -> table
      initSpaces =
        if Map.isEmpty spaces then Map.empty
        else
          let entries = Map.toUnfoldable spaces :: Array (Tuple String (Array Binding))
              kept = if noSpecs then A.filter (\(Tuple n _) -> Map.member n exportedNames) entries else entries
          in Map.fromFoldable (map (\(Tuple n types) -> Tuple n (namespace n types)) kept)
      declared = if A.null body then initSpaces else foldl constants initSpaces body
      direct = if noSpecs then declared else Map.filterKeys (\n -> Map.member n exportedNames) declared
      importIndex = if noSpecs then Direct [] else bindingIndex (A.length specs) imports
      -- The enclosing scope can be much larger than the local block.
      -- Only explicit export specifiers need to search this union.
      localIndex = if noSpecs then Direct [] else bindingIndex (A.length specs) (captured <> map qualifyOuter enclosing)
      select spec =
        -- If only one half is declared exported, the local and exported
        -- symbols are distinct. An export assignment resolves the value.
        let local = lookupBindings localIndex spec.source
            facets = case Map.lookup spec.source exportedNames of
              Just Exposed.Both -> local
              Just _ | A.any (not <<< _.typeOnly) local -> A.filter (not <<< _.typeOnly) local
              _ -> local
            matches capture = map (\b -> (publish capture b) { name = spec.local })
            -- A type-only import can still be exported and queried with typeof.
            hiddenValues capture index =
              let value b = case b.ty of
                    TNamed _ "@unresolved" _ -> Nothing
                    _ -> Just ((capture b) { name = spec.local, typeOnly = false })
              in A.mapMaybe value (lookupBindings index (queryKey spec.source))
            entries = matches imported (lookupBindings importIndex spec.source) <> matches identity facets
        in entries <> if spec.typeOnly || A.all _.typeOnly entries then
             hiddenValues imported importIndex <> hiddenValues exported localIndex else []
      allOrigins = if noSpecs then direct else Map.union direct (namedOrigins file declared localIndex edges specs)
      queryDefs = if noQueries then [] else
        map (query identity) globalValues <> map (query imported) importedValues <> map (query identity) (selected captured) <> map (query imported) typeValues
      baseDef b =
        let raw = CU.drop 6 b.name
            target = fromMaybe (private raw) (Names.lookup raw localNames)
        in b { name = "@base#" <> target }
      -- Single pass over captured to collect public bindings, namespaceType defs, and @base# defs.
      capFold = foldl (\acc b ->
        let pub' = if (not valuesOnly || not b.typeOnly) && visible b then Cons (publishLocal b) acc.pub else acc.pub
            ns' = if not valuesOnly && namespaceType b then Cons (hidden identity b) acc.ns else acc.ns
            base' = if not valuesOnly && isBaseMarker b then Cons (baseDef b) acc.bases else acc.bases
        in { pub: pub', ns: ns', bases: base' }) { pub: Nil, ns: Nil, bases: Nil } captured
      capPublic = A.fromFoldable (List.reverse capFold.pub)
      specPublic = if noSpecs then []
                   else if valuesOnly then A.filter (not <<< _.typeOnly) (A.concatMap select specs)
                   else A.concatMap select specs
      allPublic = if A.null specPublic then capPublic else if A.null capPublic then specPublic else capPublic <> specPublic
      allDefs = if valuesOnly then [] else
        let impRet = A.mapMaybe retained importedAliases
            capNs = A.fromFoldable (List.reverse capFold.ns)
            capBases = A.fromFoldable (List.reverse capFold.bases)
            d1 = if A.null queryDefs then impRet else if A.null impRet then queryDefs else queryDefs <> impRet
            d2 = if A.null capNs then d1 else if A.null d1 then capNs else d1 <> capNs
        in if A.null capBases then d2 else if A.null d2 then capBases else d2 <> capBases
  in publishStars
     { shorthand: false
     , public: allPublic
     , definitions: allDefs
     , origins: allOrigins
     , locals: [], renamed: Map.empty
     } edges

-- Type names qualified through a module use its resolved file name,
-- without the TypeScript or JavaScript extension.
moduleName :: Maybe String -> String -> String
moduleName Nothing ambient = show ambient
moduleName (Just key) _ =
  let matches suffix = CU.takeRight (CU.length suffix) key == suffix
  in show (case A.find matches [".d.mts", ".d.cts", ".d.ts", ".mts", ".cts", ".ts", ".mjs", ".cjs", ".js"] of
    Just suffix -> CU.take (CU.length key - CU.length suffix) key
    _ -> key)

-- A failed resolution still introduces the local name. Preserve its type
-- and value facets without inventing a signature or a namespace shape.
-- Type-only imports keep their value behind the usual typeof marker.
unresolved :: Specifier -> Array Binding
unresolved spec
  | spec.local == "*" = []
  | otherwise =
      let binding name typeOnly = { name, typeOnly, ty: TNamed (-1) "@unresolved" [], params: [], origin: FixedLiteral, isInterface: false }
          value = if spec.typeOnly then binding (queryKey spec.local) true else binding spec.local false
      in [binding spec.local true, value]

-- A named import can combine a value property of an export assignment
-- with an interface declared in its namespace. The resulting symbol is
-- distinct from the original interface. Its own declarations still read
-- the original this parameter, while inherited members bind as usual.
mergedInterface :: Definitions -> String -> Binding -> Array Binding
mergedInterface defs key binding = case unit of
  _ | binding.typeOnly && binding.isInterface
    , body <- declared binding.ty
    , own body ->
      let private name = "#receiver#" <> key <> "#" <> name
          parameter name = TNamed (-1) (private name) []
          bind name bound = { name: private name, ty: bound, typeOnly: true, origin: FixedLiteral, isInterface: false, params: [] }
          scope = Types.instantiate binding.params (map (parameter <<< _.name) binding.params)
          capture p = bind p.name (Types.substitute scope p.constraint)
          ty = Types.replaceSingle "this" (parameter "this") body
          self = bind "this" (Types.substitute scope ty)
      in [binding { ty = ty }, self] <> map capture binding.params
  _ -> [binding]
  where
  -- Preserve the boundary between the extends list and the interface's
  -- own fields. Full structural resolution can flatten the two together.
  declared (TNamed _ name args) | Just (Types.AliasBody ps body _ _ true) <- Types.lookupDef name defs =
    Types.substitute (Types.instantiate ps (map _.ty args)) body
  declared ty = ty
  own (TObject fields) = A.any (Types.usesReceiver <<< _.ty) fields
  own (TIntersection parts) = A.any own parts
  own _ = false

-- An export assignment exposes the properties of its declared value,
-- including members inherited through aliases and bases. Keep the
-- original value as receiver for polymorphic methods.
assignmentShape :: Definitions -> Binding -> Maybe { value :: Binding, plain :: Boolean, fields :: Array Field }
assignmentShape defs value
  | value.typeOnly = Nothing
  | otherwise = case fieldsOf defs value.ty of
      Just fields -> Just (inspect value.ty fields)
      Nothing | TUnion parts <- Types.resolve defs value.ty -> do
        branches <- traverse (\ty -> map (inspect ty) (fieldsOf defs ty)) parts
        { head, tail } <- A.uncons branches
        pure { value, plain: A.all _.plain branches, fields: A.mapMaybe (shared tail) head.fields }
      _ -> Nothing
  where
  exposed f = isNamed f && isPublic f
  wraps f = isCall f || isConstruct f || isNamed f && f.name == "default"
  inspect owner fields =
    let bind f = f { ty = receiverType owner f.ty }
    in { value, plain: not (A.any wraps fields), fields: map bind (A.filter exposed fields) }
  -- Every branch must explicitly declare a named export. An inherited
  -- Object method or an index signature does not create one.
  shared rest first = do
    others <- traverse (fieldNamed first.name <<< _.fields) rest
    let fields = A.cons first others
    pure (first { optional = A.any _.optional fields, ty = Types.union (map _.ty fields) })

link :: S.Stream -> Boolean -> Maybe String -> Dependency -> Surface -> { bindings :: Array Binding, errors :: Array Diagnostic }
link stream commonJs file dep surface =
  let linked = linkWith Map.empty stream commonJs file dep surface
  in { bindings: linked.bindings, errors: linked.errors }

linkWith :: Definitions -> S.Stream -> Boolean -> Maybe String -> Dependency -> Surface ->
  { bindings :: Array Binding, errors :: Array Diagnostic, shared :: Definitions, added :: Array Binding }
linkWith defs stream commonJs file dep surface =
  linkWithIndex true (const Nothing) (bindingIndex (A.length dep.names) surface.public) defs stream commonJs file dep surface

-- Callers linking multiple clauses can share an index. Ambient overlays
-- and transient views still use linkWith on their own current surface.
linkWithIndex :: Boolean -> (String -> Maybe (Set.Set String)) -> BindingIndex -> Definitions -> S.Stream -> Boolean -> Maybe String -> Dependency -> Surface ->
  { bindings :: Array Binding, errors :: Array Diagnostic, shared :: Definitions, added :: Array Binding }
linkWithIndex suggestErrors requested index defs stream commonJs file dep surface =
  let activeSpecs = A.filter (\spec -> spec.local /= "*") dep.names
  in if A.null activeSpecs then { bindings: [], errors: [], shared: defs, added: [] }
     else
  let isAssigned = assigned surface
      restricted name = case Map.lookup name surface.origins of
        Just item -> item.restricted
        Nothing -> false
      has name = hasBinding index name
      needsDefaultInfo = surface.shorthand || A.any (\spec -> spec.source == "default" || spec.source == "*") activeSpecs
      hasDefaultNow = if needsDefaultInfo then has "default" else false
      hasDefaultLazy _ = if needsDefaultInfo then hasDefaultNow else has "default"
      syntheticNow = needsDefaultInfo && (commonJs || file == Nothing) && not hasDefaultNow && not (has "__esModule")
      -- The namespace value retains each declaration's own mutability.
      -- The stricter rule for writes through import * is receiver-specific.
      field b =
        let frozen = case Map.lookup b.name surface.origins of
              Just item -> item.immutable
              Nothing -> false
            name = if CU.take 1 b.name == "\x00" then CU.drop 1 b.name else b.name
        in { at: -1, numeric: false, kind: if frozen then ReadonlyKey else NamedKey, name, ty: b.ty, optional: false }
      assignment = if isAssigned then lookupBindings index "=" else []
      keyFor spec
        -- A type-only export assignment has no runtime namespace to
        -- wrap. Direct star imports retain the assigned type's identity.
        | not dep.forward && spec.source == "*" && isAssigned
        , not (A.null assignment) && A.all _.typeOnly assignment = "="
        | spec.typeOnly && CU.take 7 spec.local == "import(" && spec.source == "*" && isAssigned = "="
        | otherwise = importKey surface spec.source
      needShapes = isAssigned && A.any (\spec -> keyFor spec /= "=") activeSpecs
      shapes = if needShapes then A.mapMaybe (assignmentShape defs) assignment else []
      properties = if A.null shapes then [] else A.concatMap _.fields shapes
      members = if A.null properties then [] else
        let step acc f =
              let ty = optional f.optional f.ty
              in case Map.lookup f.name acc.byName of
                Nothing ->
                  { order: A.snoc acc.order f.name
                  , byName: Map.insert f.name { name: f.name, ty, params: [], origin: FixedLiteral, isInterface: false, typeOnly: false } acc.byName }
                Just old ->
                  acc { byName = Map.insert f.name (old { ty = Types.intersectTypes [old.ty, ty] }) acc.byName }
            merged = foldl step { order: [], byName: Map.empty } properties
        in A.mapMaybe (\nm -> Map.lookup nm merged.byName) merged.order
      typesOf key = case Map.lookup key surface.origins of
        Just item -> item.members
        Nothing -> []
      declaredTypes = if isAssigned then assignmentDeclarations surface else []
      assignmentTypes = if isAssigned then typesOf "=" <> declaredTypes else []
      untypedWith k spec = surface.shorthand && not (spec.source == "default" && hasDefaultNow ||
        isAssigned && (spec.source == "*" || k == "="))
      findWith k spec
        -- A shorthand module supplies arbitrary runtime values, but
        -- an import type projection still requests a declared member.
        | surface.shorthand && spec.source /= "*" && CU.take 7 spec.local == "import(" = []
        | untypedWith k spec =
            [{ name: spec.source, ty: TAny, origin: FixedLiteral, isInterface: false, typeOnly: false, params: [] }]
        | isAssigned && k == "=" = assignment
        | isAssigned && spec.source == "*" =
            let defaults = map (\b -> b { name = "default" }) (A.filter (not <<< _.typeOnly) assignment)
                -- Synthetic CommonJS members are mutable copies. Accessing
                -- the underlying object via default retains its readonly fields.
                own = map (\f -> f { kind = NamedKey }) (A.filter (\f -> f.name /= "default") properties)
                wrapped = CU.take 7 spec.local == "import(" || commonJs && file /= Nothing
            in case A.find _.plain shapes of
              Just shape | not wrapped -> [shape.value]
              _ -> [{ name: "*", ty: TObject (map field defaults <> own), origin: FixedLiteral, isInterface: false, typeOnly: false, params: [] }]
        | isAssigned =
            -- An export assignment exposes its own members. Separate
            -- type declarations may coexist with that value, but an
            -- ordinary named value in a source module may not.
            let namedTypes = if A.null declaredTypes then typesOf "=" else declaredTypes
                own = A.filter (\b -> b.name == spec.source) (namedTypes <> members)
                other = lookupBindings index spec.source
            in if file == Nothing && A.any (not <<< _.typeOnly) other then other
               else if not (A.null own) then own
               else if file == Nothing || A.all _.typeOnly other then other else []
        | k == "*" || syntheticNow && spec.source == "default" =
            let values = A.filter (\b -> not b.typeOnly && not (restricted b.name)) surface.public
                capture table b = case b.origin of
                  FixedLiteral -> table
                  _ -> Map.insert b.name b.origin table
                members = foldl capture Map.empty values
                info = if Map.isEmpty members then FixedLiteral else NamespaceLiterals members
                fields = map field values
                withDefault = if k == "*" && commonJs && not hasDefaultNow && not (has "__esModule") && CU.take 7 spec.local == "import(" && not spec.typeOnly
                              then A.snoc fields { at: -1, numeric: false, kind: NamedKey, name: "default", ty: TObject fields, optional: false }
                              else fields
            in [{ name: spec.source, ty: TObject withDefault, origin: info, isInterface: false, typeOnly: false, params: [] }]
        | otherwise = lookupBindings index spec.source
      appendNonEmpty a b = if A.null b then a else if A.null a then b else a <> b
      resolve spec =
        let k = keyFor spec
        in case findWith k spec of
        [] ->
          let hasDef = hasDefaultLazy unit
              named = hasBinding index spec.local
              code = if spec.defaultImport then (if named then 2613 else 1192)
                     else if hasDef then 2614 else 2305
              suggest item = " Did you mean to use 'import " <> item <> " from \"" <> dep.path <> "\"' instead?"
              message = if spec.defaultImport then
                          "Module '\"" <> dep.path <> "\"' has no default export." <>
                          (if named then suggest ("{ " <> spec.local <> " }") else "")
                        else "Module '\"" <> dep.path <> "\"' has no exported member '" <> spec.source <> "'." <>
                          (if hasDef then suggest spec.source else "")
              local = "Module '\"" <> dep.path <> "\"' declares '" <> spec.source <> "' locally, but it is "
              error
                | CU.take 7 spec.local == "import(" =
                    { at: spec.at, site: -1, code: 2694, message: "Namespace '\"" <> dep.path <> "\"' has no exported member '" <> spec.source <> "'." }
                | suggestErrors && not spec.defaultImport && not isAssigned
                , Just similar <- Suggestion.suggest spec.source (map _.name surface.public) =
                    { at: spec.at, site: -1, code: 2724, message: "'\"" <> dep.path <> "\"' has no exported member named '" <>
                        spec.source <> "'. Did you mean '" <> similar <> "'?" }
                | code == 2305 && isAssigned && Map.lookup spec.source surface.renamed == Just "=" =
                    { at: spec.at, site: -1, code: 2595, message: "'" <> spec.source <> "' can only be imported by using a default import." }
                | code == 2305 && not isAssigned && A.elem spec.source surface.locals =
                    case Map.lookup spec.source surface.renamed of
                      Just alias | alias /= spec.source ->
                        { at: spec.at, site: -1, code: 2460, message: local <> "exported as '" <> alias <> "'." }
                      _ -> { at: spec.at, site: -1, code: 2459, message: local <> "not exported." }
                | otherwise = { at: spec.at, site: -1, code, message }
          in { bindings: unresolved spec, errors: [error] }
        matches ->
          let sourceOrigin = Map.lookup k surface.origins
              exportedType = case sourceOrigin of
                Just item -> item.restricted
                Nothing -> false
              auto = sourceOrigin >>= _.implicit
              rename b =
                let value = case auto of
                      Just Implicit.Scalar | not b.typeOnly -> b { ty = TAny }
                      Just Implicit.Elements | not b.typeOnly -> b { ty = TArray TAny }
                      _ -> b
                in if (spec.typeOnly || exportedType) && not b.typeOnly then value { name = queryKey spec.local, typeOnly = true }
                   else value { name = spec.local }
              implicit = case auto of
                Just kind | not dep.forward ->
                  let at = if S.lexeme stream (spec.at + 1) == "as" then spec.at + 2 else spec.at
                      ty = case kind of
                        Implicit.Scalar -> "any"
                        Implicit.Elements -> "any[]"
                  in [{ name: "@implicit#" <> spec.local, ty: TNamed at ty [], params: [], origin: FixedLiteral, isInterface: false, typeOnly: true }]
                _ -> []
              req = if not dep.forward && not isAssigned then requested spec.local else Nothing
              isSyntheticStar = k == "*" || syntheticNow && spec.source == "default"
              -- Skip building the full namespace table when a star import
              -- needs zero qualified types in a passive declaration file.
              skipStarTypes = isSyntheticStar && case req of
                Just used -> Set.isEmpty used
                Nothing -> false
              originMembers = case sourceOrigin of
                Just item -> item.members
                Nothing -> []
              types
                | isAssigned && (spec.source == "*" || k == "=") = assignmentTypes
                | skipStarTypes = []
                | isSyntheticStar = namespaces surface
                | isAssigned && A.null originMembers =
                    -- Named namespace imports also retain nested types
                    -- after an import-equals / export-equals forwarding hop.
                    let prefix = spec.source <> "."
                        width = CU.length prefix
                        child b | CU.take width b.name == prefix = Just (b { name = CU.drop width b.name })
                        child _ = Nothing
                        nested = A.mapMaybe child assignmentTypes
                    in if not (A.null nested) then nested
                       else case Map.lookup "=" surface.origins of
                         Just item | item.namespace == spec.source || Map.lookup spec.source surface.renamed == Just "=" -> assignmentTypes
                         _ -> []
                | otherwise = originMembers
              -- A forwarded namespace must expose all its members. Keep
              -- the namespace value and marker independent of type usage.
              qualified
                | A.null types = []
                | otherwise =
                    let qualify b = b { name = spec.local <> "." <> b.name }
                    in case req of
                      -- If the file contains at least one use per member on
                      -- average, it is cheaper to keep the full namespace.
                      Just used | Set.size used < A.length types ->
                        A.mapMaybe (\b -> if Set.member b.name used then Just (qualify b) else Nothing) types
                      _ -> map qualify types
              fromImport = case sourceOrigin of
                Just item -> item.importedOnly
                _ -> false
              marker = if exportedType && not fromImport && not spec.typeOnly && A.any (not <<< _.typeOnly) matches then
                         [{ name: "@typeExport#" <> spec.local, ty: TAny, params: [], origin: FixedLiteral, isInterface: false, typeOnly: true }]
                       else []
              source = case sourceOrigin of
                Just item -> item.namespace
                _ -> ""
              namespace
                | untypedWith k spec || isSyntheticStar || source /= "" || not (A.null types) =
                    let value = fromMaybe TInfer (map _.ty (A.find (not <<< _.typeOnly) matches))
                        label = if surface.shorthand || isSyntheticStar then moduleName file dep.path else if source == "" then spec.source else source
                        direct = spec.source == "*" && not dep.forward
                    in [namespaceMarkerAt (if direct then spec.at else -1) spec.local label value]
                | otherwise = []
              -- Keep wrong-space diagnostics distinct from a missing name.
              -- A type-only import of a value can still appear in typeof.
              hint prefix = [{ name: prefix <> spec.local, ty: TAny, params: [], origin: FixedLiteral, isInterface: false, typeOnly: true }]
              meaning
                | dep.forward || not (A.null namespace) = []
                | A.all _.typeOnly matches = hint "@aliasType#"
                | A.all (not <<< _.typeOnly) matches = hint "@aliasValue#"
                | otherwise = []
              -- Keep restricted members out of the namespace object, but
              -- available to a type query and to import-alias diagnostics.
              member b = case Map.lookup b.name surface.origins of
                Just item | item.restricted ->
                  let prefix = if item.importedOnly then "@importOnly#" else "@exportOnly#"
                  in Just (b { name = prefix <> spec.local <> "." <> b.name, typeOnly = true
                             , ty = if b.typeOnly then TInfer else b.ty })
                _ -> Nothing
              hidden = if k == "*" && not dep.forward && not (Map.isEmpty surface.origins)
                       then A.mapMaybe member surface.public else []
              visible = map rename matches
              hasClassValue = A.any (\b -> not b.typeOnly && case b.ty of
                TObject fs -> A.any isClassKey fs
                _ -> false) matches
              combined = if not isAssigned then visible else case Map.lookup "=" surface.origins of
                Just origin' | spec.source /= "*" && k /= "="
                  , not hasClassValue
                  , A.any (not <<< _.typeOnly) matches && A.any _.isInterface matches ->
                    A.concatMap (mergedInterface defs (origin'.id <> "#" <> spec.source)) visible
                _ -> visible
              renamed =
                if A.null qualified && A.null marker && A.null namespace && A.null hidden && A.null implicit
                then appendNonEmpty combined meaning
                else appendNonEmpty (appendNonEmpty (appendNonEmpty (appendNonEmpty (appendNonEmpty (appendNonEmpty combined qualified) marker) namespace) meaning) hidden) implicit
          in { bindings: renamed, errors: [] }
      resolved = map resolve activeSpecs
      bindings = A.concatMap _.bindings resolved
      -- A later consumer of a re-export must resolve the same parameter
      -- even if it never imported the original interface directly.
      private b = b.typeOnly && CU.take 10 b.name == "#receiver#"
      split = if isAssigned then A.partition private bindings else { yes: [], no: bindings }
      retain acc b = Map.insert b.name (Types.Parameter b.ty) acc
  in { bindings: split.no
     , errors: A.concatMap _.errors resolved
     , shared: foldl retain defs split.yes
     , added: split.yes
     }
