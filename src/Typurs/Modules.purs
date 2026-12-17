module Typurs.Modules (Surface, Edge, Origin, Publication, NamespaceTypes, namespaces, namespaceMarker, emptySurface, withLocals, expose, exposeAmbient, exposeScope, link, unresolved, BindingIndex, bindingIndex, lookupBindings) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Data.String.CodeUnits as CU
import Typurs.Check.Implicit as Implicit
import Typurs.ExportNames as Exposed
import Typurs.Check.Qualified as Qualified
import Typurs.Checker (Binding)
import Typurs.ExportSuggestion as Suggestion
import Typurs.Check.Types (isCall, isConstruct, isClassKey, fieldNamed, inferences, project, isNamed, isPublic, mapBound, mapField, queryKey)
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (Dependency, Namespace(..), Specifier)
import Typurs.Scanner as S
import Typurs.Syntax (FieldKind(..), Stmt(..), Type(..), Diagnostic)

-- Exports and named imports may request many names from the same table.
-- Keep every match in declaration order, including both sides of classes.
-- Short clauses use a direct scan so one import from a large library does
-- not need an index of all its declarations.
data BindingIndex = Direct (Array Binding) | Indexed (Array Binding)

bindingIndex :: Int -> Array Binding -> BindingIndex
bindingIndex count bindings
  | count <= 16 || A.length bindings <= 8 = Direct bindings
  | otherwise = Indexed (A.sortBy (\a b -> compare a.name b.name) bindings)

lookupBindings :: BindingIndex -> String -> Array Binding
lookupBindings (Direct bindings) name = A.filter (\b -> b.name == name) bindings
lookupBindings (Indexed bindings) name =
  let start = lower 0 (A.length bindings)
  in A.slice start (end start) bindings
  where
  lower lo hi
    | lo >= hi = lo
    | otherwise =
        let mid = lo + (hi - lo) / 2
        in case A.index bindings mid of
          Just b | b.name < name -> lower (mid + 1) hi
          _ -> lower lo mid
  end i = case A.index bindings i of
    Just b | b.name == name -> end (i + 1)
    _ -> i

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
namespaceMarkerAt at name label value = { name: "@namespace#" <> name, ty: Qualified.markerAt at label value, isInterface: false, typeOnly: true, params: [] }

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
    CU.take 12 name /= "@importOnly#" && CU.take 12 name /= "@exportOnly#"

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

expose :: Array Stmt -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
expose body globals = publishScope body true Nothing globals Set.empty []

-- Imports of a quoted ambient module come from link and already refer
-- to their declaring file. Its enclosing declarations can be re-exported.
exposeAmbient :: Maybe String -> Array Stmt -> Array Binding -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
exposeAmbient target body globals = publishScope body true target globals Set.empty

-- An ambient namespace resolves aliases against the enclosing declarations.
-- Only names declared in its own scope are captured and renamed here.
exposeScope :: Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
exposeScope = publishScope [] false Nothing []

-- At a module boundary every imported type has already been qualified
-- in its declaring module. A second walk would capture unrelated names
-- from the importer, for example a private alias shadowing Array.
-- Lexical peers in namespaces still need their enclosing scope.
publishScope :: Array Stmt -> Boolean -> Maybe String -> Array Binding -> Set.Set String -> Array Binding -> Set.Set String -> String -> Array Exposed.Name -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
publishScope body linked targetFile globals globalInterfaces enclosing queries file exports specs imports locals edges spaces =
  let byType = A.partition (\b -> b.typeOnly && CU.charAt 0 b.name == Just '@' && CU.take 8 b.name == "@typeof#") imports
      importedAliases = A.filter namespaceType byType.no
      localAliases = A.filter namespaceType locals
      exportedNames = Exposed.index exports
      visible b = Exposed.allows exportedNames b.name (if b.typeOnly then Exposed.TypeName else Exposed.ValueName)
      prefix = "#" <> file <> "#"
      private name = prefix <> name
      -- Follow a reference only if it passes every type parameter
      -- unchanged, in declaration order. A reordered or specialized
      -- reference must keep its own definition for substitution.
      forwarded param arg = case arg.ty of
        TNamed (-1) name [] -> param.name == name
        _ -> false
      directAlias b
        | linked, TNamed (-1) target args <- b.ty
        , CU.charAt 0 target == Just '#' && A.length args == A.length b.params
        , A.null args || A.all identity (A.zipWith forwarded b.params args) = Just target
        | otherwise = Nothing
      -- Recursive references in an augmentation follow the target's
      -- merged type, not a second, isolated copy of the interface.
      own b = Tuple b.name (case targetFile of
        Just owner | b.isInterface -> "#" <> owner <> "#" <> b.name
        _ -> private b.name)
      -- A namespace alias in the enclosing file can refer to a definition
      -- retained in this very scope. Its qualified key moves with that type.
      alias b = case directAlias b of
        Just target | Just _ <- targetFile, A.any (\entry -> entry.name == target) importedAliases ->
          Tuple b.name (private target)
        Just target -> Tuple b.name target
        Nothing -> Tuple b.name (private b.name)
      localNames = Map.fromFoldable (map alias importedAliases <> map own localAliases)
      -- A public alias can refer to an unexported value. Capture its type
      -- in the originating module, including the value side of type imports.
      selected values = if Set.isEmpty queries then [] else
        A.filter (\b -> not b.typeOnly && Set.member b.name queries) values
      -- A consumer may shadow a global used by a typeof query. Bind it
      -- in the declaring scope without making it a legal named export.
      -- Later entries for imports and local declarations take priority.
      globalValues = selected globals
      importedValues = selected byType.no
      localValues = selected locals
      typeValues = if Set.isEmpty queries then [] else map (\b -> b { name = CU.drop 8 b.name }) byType.yes
      queryNames = Set.fromFoldable (map _.name (globalValues <> importedValues <> localValues <> typeValues))
      -- A closed signature or application can share its original shape.
      -- Overestimate scope dependence under binders. Any name that can
      -- move, or a construct with its own identity, takes the full path.
      -- Limit speculative descent. If a deep reference must change,
      -- testing its ancestors must not scan the remaining suffix at
      -- every level of a nested application.
      closed = stable 0
      stable depth _ | depth >= 16 = false
      stable depth t = case t of
        TNamed _ n args -> n /= "NoInfer" && not (Map.member n localNames) &&
          A.all (next <<< _.ty) args
        TFunction names ps ret -> next ret && A.all (next <<< _.ty) ps &&
          A.all (\p -> next p.constraint && next p.defaultType) names
        TArray el -> next el
        TReadonlyArray el -> next el
        TKeyOf owner -> next owner
        TIndexed _ owner key -> next owner && next key
        TPredicate _ _ _ _ result -> next result
        TUnion types -> A.all next types
        TIntersection types -> A.all next types
        TTuple _ types -> A.all next types
        TSlot _ _ _ _ item -> next item
        TLiteral _ _ -> true
        TString -> true
        TNumber -> true
        TBoolean -> true
        TSymbol -> true
        TUndefined -> true
        TNull -> true
        TAny -> true
        TUnknown -> true
        TNever -> true
        TVoid -> true
        TInfer -> true
        _ -> false
        where
        next = stable (depth + 1)
      qualify bound t = case t of
        TInstantiation v args -> TInstantiation (qualify bound v) (map (\a -> a { ty = qualify bound a.ty }) args)
        TQuery at n path | at /= -2 && Set.member n queryNames -> TQuery at (private n) path
        -- A member can outlive the local spelling of its enum. Carry its
        -- declaration identity through nested objects and later re-exports.
        TEnumMember owner key raw base
          | linked, Just target <- Map.lookup owner localNames ->
            TEnumMember target key raw base
        TNamed at n args ->
          let reuse = A.null args || A.all (closed <<< _.ty) args
              updated = if reuse then args else map (\arg -> arg { ty = qualify bound arg.ty }) args
          in case Map.lookup n localNames of
            -- A library intrinsic keeps its origin across imports, even
            -- when a consumer declares its own type of the same name.
            _ | n == "NoInfer" && at == -2 -> TNamed at n updated
            Just target | A.null bound || not (A.elem n bound) ->
              -- References from an augmentation follow the merged interface.
              TNamed at (if Set.member n globalInterfaces then "#global#" <> n else target) updated
            Nothing | n == "NoInfer" && not (A.null args) && not (A.elem n bound) -> TNamed (-2) n updated
            _ -> if reuse then t else TNamed at n updated
        TArray el -> TArray (qualify bound el)
        TReadonlyArray el -> TReadonlyArray (qualify bound el)
        TUnique at "" -> TUnique at file
        TTemplate h ps -> TTemplate h (map (\p -> p { ty = qualify bound p.ty }) ps)
        TSlot at n o r ty -> TSlot at n o r (qualify bound ty)
        TTuple ro ts -> TTuple ro (map (qualify bound) ts)
        TConditional n check constraint yes no ->
          let outer = if n == "" then bound else A.cons n bound
              names = map _.name (inferences constraint)
          in TConditional n (qualify bound check) (qualify outer constraint) (qualify (names <> outer) yes) (qualify outer no)
        TInference at n constraint -> TInference at n (qualify bound constraint)
        TMapped m ->
          let inner = qualify (A.cons m.name bound)
          in TMapped (m { keys = qualify bound m.keys, rename = inner m.rename, value = inner m.value })
        TPredicate at n i assertion target -> TPredicate at n i assertion (qualify bound target)
        TKeyOf base -> TKeyOf (qualify bound base)
        TIndexed at base key -> TIndexed at (qualify bound base) (qualify bound key)
        TUnion members -> TUnion (map (qualify bound) members)
        TIntersection members -> TIntersection (map (qualify bound) members)
        TObject fields ->
          let owner n = fromMaybe n (Map.lookup n localNames)
              access info = info { owner = owner info.owner, protectedOwners = map owner info.protectedOwners }
              -- Fields share the same lexical scope. Capture its mapper
              -- once for the whole object, including computed keys.
              remap = mapField (qualify bound)
              member f =
                let part = remap f
                -- Keep the qualified setter type when rewriting the
                -- declaring class. Its name can be shadowed by a caller.
                in case part.kind of
                  ClassProperty n visibility info -> part { kind = ClassProperty (owner n) visibility info }
                  ClassConstructor info -> part { kind = ClassConstructor (access info) }
                  AbstractClass info pending -> part { kind = AbstractClass (access info) pending }
                  _ -> part
          in TObject (map member fields)
        TFunction _ _ _ | closed t -> t
        -- Without type parameters a signature introduces no new scope.
        TFunction names ps ret | A.null names ->
          let parameters = if A.null ps then ps else map (\p -> p { ty = qualify bound p.ty }) ps
          in TFunction names parameters (qualify bound ret)
        TFunction names ps ret ->
          let inner = qualify (map _.name names <> bound)
          in TFunction (map (mapBound inner) names) (map (\p -> p { ty = inner p.ty }) ps) (inner ret)
        _ -> t
      exported b
        | A.null b.params = b { ty = qualify [] b.ty }
        | otherwise =
            let local = qualify (map _.name b.params)
            in b { ty = local b.ty, params = map (mapBound local) b.params }
      -- The public binding and its hidden definition share the qualified
      -- body. Preserve declaration order and both meanings of a class.
      -- Export lists may select a declaration repeatedly, also through
      -- aliases. Capture its lexical references once per declaration.
      sources = Set.fromFoldable (map _.source specs)
      qualifyLocal b =
        if namespaceType b || visible b || Set.member b.name sources || Set.member b.name queries
        then exported b else b
      captured = map qualifyLocal locals
      qualifyOuter b = if Set.member b.name sources then exported b else b
      imported = if linked then identity else exported
      hidden capture b = (capture b) { name = private b.name }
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
        | b.typeOnly && sharedShape b, Just target <- Map.lookup b.name localNames =
            let arg p = { at: -1, ty: TNamed (-1) p.name [] }
                local = capture b
            in local { ty = TNamed (-1) target (map arg local.params) }
        | otherwise = capture b
      namespace name types = (newOrigin (file <> "#" <> name)) { namespace = name, members = map exported types }
      entries = Map.toUnfoldable spaces :: Array (Tuple String (Array Binding))
      -- An import() namespace preserves const declarations through
      -- export stars. Explicit export specifiers introduce aliases
      -- with their own writability, handled in namedOrigins.
      -- Preserve const-enum identity through aliases and export stars.
      -- Ordinary ambient enums have the same object type at runtime.
      remember table member
        | member.storage == "const-enum" =
            Map.insert member.name ((newOrigin (file <> "#" <> member.name)) { constEnum = true }) table
        | member.name /= "default" && Map.member member.name exportedNames && (member.storage == "const" || member.storage == "ambient") =
            Map.insert member.name ((newOrigin (file <> "#" <> member.name)) { immutable = true }) table
        | otherwise = table
      -- A direct export has a fixed type. A variable exposed by an
      -- export list or assignment instead retains its evolving origin.
      constants table stmt = case stmt of
        Var _ storage name TInfer value
          | Set.member name sources && not (Map.member name exportedNames)
          , Just kind <- Implicit.evolving storage value ->
              Map.insert name ((newOrigin (file <> "#" <> name)) { implicit = Just kind }) table
        _ -> foldl remember table (Members.declared stmt)
      declared = foldl constants (Map.fromFoldable (map (\(Tuple n types) -> Tuple n (namespace n types)) entries)) body
      direct = Map.filterKeys (\n -> Map.member n exportedNames) declared
      importIndex = bindingIndex (A.length specs) imports
      -- The enclosing scope can be much larger than the local block.
      -- Only explicit export specifiers need to search this union.
      localIndex = if A.null specs then Direct [] else bindingIndex (A.length specs) (captured <> map qualifyOuter enclosing)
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
  in publishStars
     { shorthand: false, public: map (publish identity) (A.filter visible captured) <> A.concatMap select specs
     , definitions: map (query identity) globalValues <> map (query imported) importedValues <> map (query identity) (selected captured) <> map (query imported) typeValues
         <> A.mapMaybe retained importedAliases <> map (hidden identity) (A.filter namespaceType captured)
     , origins: Map.union direct (namedOrigins file declared localIndex edges specs)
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
      let binding name typeOnly = { name, typeOnly, ty: TNamed (-1) "@unresolved" [], params: [], isInterface: false }
          value = if spec.typeOnly then binding (queryKey spec.local) true else binding spec.local false
      in [binding spec.local true, value]

link :: S.Stream -> Boolean -> Maybe String -> Dependency -> Surface -> { bindings :: Array Binding, errors :: Array Diagnostic }
link stream commonJs file dep surface =
  let restricted name = case Map.lookup name surface.origins of
        Just item -> item.restricted
        Nothing -> false
      hasDefault = A.any (\b -> b.name == "default") surface.public
      synthetic = (commonJs || file == Nothing) && not hasDefault && not (A.any (\b -> b.name == "__esModule") surface.public)
      -- The namespace value retains each declaration's own mutability.
      -- The stricter rule for writes through import * is receiver-specific.
      field b =
        let frozen = case Map.lookup b.name surface.origins of
              Just item -> item.immutable
              Nothing -> false
            name = if CU.take 1 b.name == "\x00" then CU.drop 1 b.name else b.name
        in { at: -1, numeric: false, kind: if frozen then ReadonlyKey else NamedKey, name, ty: b.ty, optional: false }
      index = bindingIndex (A.length dep.names) surface.public
      assignment = lookupBindings index "="
      contents b = case b.ty of
        TObject fields | not b.typeOnly -> A.filter (\f -> isNamed f && isPublic f) fields
        _ -> []
      -- Plain objects retain their declaration shape when consumed by
      -- require-style namespace imports. A callable, constructor or a
      -- module with an explicit default uses a namespace wrapper.
      plain b = not b.typeOnly && case b.ty of
        TObject fields -> not (A.any (\f -> isCall f || isConstruct f || isNamed f && f.name == "default") fields)
        _ -> false
      properties = A.concatMap contents assignment
      members = map (\f -> { name: f.name, ty: f.ty, params: [], isInterface: false, typeOnly: false }) properties
      -- A named import from a union-valued assignment must be
      -- declared on every alternative. An inherited Object method or
      -- an index signature does not create an exported name.
      unionMember key b = case b.ty of
        TUnion parts | not b.typeOnly ->
          let declared (TObject fields) = case fieldNamed key fields of
                Just f -> isPublic f
                _ -> false
              declared _ = false
          in if A.all declared parts then map (\ty -> b { name = key, ty = ty })
               (project identity b.ty (TLiteral (show key) TString))
             else Nothing
        _ -> Nothing
      typesOf key = case Map.lookup key surface.origins of
        Just item -> item.members
        Nothing -> []
      declaredTypes = assignmentDeclarations surface
      assignmentTypes = typesOf "=" <> declaredTypes
      keyFor spec
        -- A type-only export assignment has no runtime namespace to
        -- wrap. Direct star imports retain the assigned type's identity.
        | not dep.forward && spec.source == "*" && assigned surface
        , not (A.null assignment) && A.all _.typeOnly assignment = "="
        | dep.forward && spec.typeOnly && CU.take 7 spec.local == "import(" && spec.source == "*" && assigned surface = "="
        | otherwise = importKey surface spec.source
      untyped spec = surface.shorthand && not (spec.source == "default" && hasDefault ||
        assigned surface && (spec.source == "*" || keyFor spec == "="))
      find spec
        -- A shorthand module supplies arbitrary runtime values, but
        -- an import type projection still requests a declared member.
        | surface.shorthand && spec.source /= "*" && CU.take 7 spec.local == "import(" = []
        | untyped spec =
            [{ name: spec.source, ty: TAny, isInterface: false, typeOnly: false, params: [] }]
        | assigned surface && keyFor spec == "=" = assignment
        | assigned surface && spec.source == "*" =
            let defaults = map (\b -> b { name = "default" }) (A.filter (not <<< _.typeOnly) assignment)
                -- Synthetic CommonJS members are mutable copies. Accessing
                -- the underlying object via default retains its readonly fields.
                own = map (\f -> f { kind = NamedKey }) (A.filter (\f -> f.name /= "default") properties)
                wrapped = CU.take 7 spec.local == "import(" || commonJs && file /= Nothing
            in case A.find plain assignment of
              Just value | not wrapped -> [value]
              _ -> [{ name: "*", ty: TObject (map field defaults <> own), isInterface: false, typeOnly: false, params: [] }]
        | assigned surface =
            -- An export assignment exposes its own members. Separate
            -- type declarations may coexist with that value, but an
            -- ordinary named value in a source module may not.
            let namedTypes = if A.null declaredTypes then typesOf "=" else declaredTypes
                own = A.filter (\b -> b.name == spec.source) (namedTypes <> members) <>
                      A.mapMaybe (unionMember spec.source) assignment
                other = lookupBindings index spec.source
            in if file == Nothing && A.any (not <<< _.typeOnly) other then other
               else if not (A.null own) then own
               else if file == Nothing || A.all _.typeOnly other then other else []
        | keyFor spec == "*" || synthetic && spec.source == "default" =
            let exportedFields = map field (A.filter (\b -> not b.typeOnly && not (restricted b.name)) surface.public)
            in [{ name: spec.source, ty: TObject exportedFields, isInterface: false, typeOnly: false, params: [] }]
        | otherwise = lookupBindings index spec.source
      resolve spec = case find spec of
        [] ->
          let named = not (A.null (lookupBindings index spec.local))
              code = if spec.defaultImport then (if named then 2613 else 1192)
                     else if hasDefault then 2614 else 2305
              suggest item = " Did you mean to use 'import " <> item <> " from \"" <> dep.path <> "\"' instead?"
              message = if spec.defaultImport then
                          "Module '\"" <> dep.path <> "\"' has no default export." <>
                          (if named then suggest ("{ " <> spec.local <> " }") else "")
                        else "Module '\"" <> dep.path <> "\"' has no exported member '" <> spec.source <> "'." <>
                          (if hasDefault then suggest spec.source else "")
              local = "Module '\"" <> dep.path <> "\"' declares '" <> spec.source <> "' locally, but it is "
              error
                | CU.take 7 spec.local == "import(" =
                    { at: spec.at, site: -1, code: 2694, message: "Namespace '\"" <> dep.path <> "\"' has no exported member '" <> spec.source <> "'." }
                | not spec.defaultImport && not (assigned surface)
                , Just similar <- Suggestion.suggest spec.source (map _.name surface.public) =
                    { at: spec.at, site: -1, code: 2724, message: "'\"" <> dep.path <> "\"' has no exported member named '" <>
                        spec.source <> "'. Did you mean '" <> similar <> "'?" }
                | code == 2305 && assigned surface && Map.lookup spec.source surface.renamed == Just "=" =
                    { at: spec.at, site: -1, code: 2595, message: "'" <> spec.source <> "' can only be imported by using a default import." }
                | code == 2305 && not (assigned surface) && A.elem spec.source surface.locals =
                    case Map.lookup spec.source surface.renamed of
                      Just alias | alias /= spec.source ->
                        { at: spec.at, site: -1, code: 2460, message: local <> "exported as '" <> alias <> "'." }
                      _ -> { at: spec.at, site: -1, code: 2459, message: local <> "not exported." }
                | otherwise = { at: spec.at, site: -1, code, message }
          in { bindings: unresolved spec, errors: [error] }
        matches ->
          let exportedType = restricted (keyFor spec)
              sourceOrigin = Map.lookup (keyFor spec) surface.origins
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
                  in [{ name: "@implicit#" <> spec.local, ty: TNamed at ty [], params: [], isInterface: false, typeOnly: true }]
                _ -> []
              types
                | assigned surface && (spec.source == "*" || keyFor spec == "=") = assignmentTypes
                | keyFor spec == "*" = namespaces surface
                | assigned surface && A.null (typesOf (keyFor spec)) =
                    -- Named namespace imports also retain nested types
                    -- after an import-equals / export-equals forwarding hop.
                    let prefix = spec.source <> "."
                        width = CU.length prefix
                        child b | CU.take width b.name == prefix = Just (b { name = CU.drop width b.name })
                        child _ = Nothing
                    in A.mapMaybe child assignmentTypes
                | otherwise = typesOf (keyFor spec)
              qualified = map (\b -> b { name = spec.local <> "." <> b.name }) types
              fromImport = case sourceOrigin of
                Just item -> item.importedOnly
                _ -> false
              marker = if exportedType && not fromImport && not spec.typeOnly && A.any (not <<< _.typeOnly) matches then
                         [{ name: "@typeExport#" <> spec.local, ty: TAny, params: [], isInterface: false, typeOnly: true }]
                       else []
              source = case sourceOrigin of
                Just item -> item.namespace
                _ -> ""
              namespace
                | untyped spec || keyFor spec == "*" || source /= "" || not (A.null types) =
                    let value = fromMaybe TInfer (map _.ty (A.find (not <<< _.typeOnly) matches))
                        label = if surface.shorthand || keyFor spec == "*" then moduleName file dep.path else if source == "" then spec.source else source
                        direct = spec.source == "*" && not dep.forward
                    in [namespaceMarkerAt (if direct then spec.at else -1) spec.local label value]
                | otherwise = []
              -- Keep wrong-space diagnostics distinct from a missing name.
              -- A type-only import of a value can still appear in typeof.
              hint prefix = [{ name: prefix <> spec.local, ty: TAny, params: [], isInterface: false, typeOnly: true }]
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
              hidden = if keyFor spec == "*" && not dep.forward && not (Map.isEmpty surface.origins)
                       then A.mapMaybe member surface.public else []
              renamed = map rename matches <> qualified <> marker <> namespace <> meaning <> hidden <> implicit
          in { bindings: renamed, errors: [] }
      resolved = map resolve (A.filter (\spec -> spec.local /= "*") dep.names)
  in { bindings: A.concatMap _.bindings resolved
     , errors: A.concatMap _.errors resolved
     }
