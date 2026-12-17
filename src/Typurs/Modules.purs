module Typurs.Modules (Surface, Edge, Origin, Publication, NamespaceTypes, namespaces, namespaceMarker, expose, exposeScope, link, BindingIndex, bindingIndex, lookupBindings) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Map as Map
import Data.Tuple (Tuple(..))
import Data.String.CodeUnits as CU
import Typurs.Checker (Binding)
import Typurs.Check.Types (inferences, isNamed, isPublic, mapBound, mapField, queryKey)
import Typurs.Parser.Cursor (Dependency, Specifier)
import Typurs.Syntax (FieldKind(..), Type(..), Diagnostic)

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
type Origin = { id :: String, restricted :: Boolean, members :: Array Binding }
type Surface =
  { public :: Array Binding, definitions :: Array Binding
  , origins :: Map.Map String Origin }
type NamespaceTypes = Map.Map String (Array Binding)
type Edge = { key :: String, dep :: Dependency, surface :: Surface, star :: Boolean }
type Publication = { surface :: Surface, errors :: Array Diagnostic }

-- Only aliases and stars need an explicit origin. Local declarations use
-- the canonical file and name, so diamond re-exports compare by identity.
origin :: String -> String -> Surface -> Origin
origin file name surface = fromMaybe
  { id: file <> "#" <> name, restricted: false, members: [] }
  (Map.lookup name surface.origins)

-- The namespace meaning is independent of the value and type meanings.
-- Record it even for a module with no exported types, for lookup errors.
namespaceMarker :: String -> Binding
namespaceMarker name = { name: "@namespace#" <> name, ty: TObject [], isInterface: false, typeOnly: true, params: [] }

namespaces :: Surface -> Array Binding
namespaces surface =
  let nested b = case Map.lookup b.name surface.origins of
        Just item -> map (\t -> t { name = b.name <> "." <> t.name }) item.members
        Nothing -> []
  in A.filter _.typeOnly surface.public <> A.concatMap nested surface.public

-- An export assignment is the CommonJS module itself. A default import
-- and an import assignment access that symbol, including its type space.
assigned :: Surface -> Boolean
assigned = Map.member "=" <<< _.origins

importKey :: Surface -> String -> String
importKey surface key
  | key == "=" || key == "default" && assigned surface = if assigned surface then "=" else "*"
  | otherwise = key

namedOrigins :: String -> Map.Map String Origin -> Array Edge -> Array Specifier -> Map.Map String Origin
namedOrigins file local edges specs
  | A.null specs = Map.empty
  | otherwise =
      let register table edge =
            let add acc n =
                  let key = importKey edge.surface n.source
                      item = if key == "*" then
                        { id: edge.key <> "#*", restricted: false, members: namespaces edge.surface }
                        else origin edge.key key edge.surface
                  in Map.insert n.local item acc
            in if edge.star then table else foldl add table edge.dep.names
          sources = foldl register local edges
          exposeName acc spec =
            let item = fromMaybe { id: file <> "#" <> spec.source, restricted: false, members: [] }
                  (Map.lookup spec.source sources)
            in Map.insert spec.local (item { restricted = item.restricted || spec.typeOnly }) acc
      in foldl exposeName Map.empty specs

-- A star contributes no local variables and never forwards default.
-- Explicit names win regardless of order. When paths converge on a single
-- declaration, a value export takes precedence over a type-only path.
publishStars :: Surface -> Array Edge -> Publication
publishStars surface edges =
  let exports = A.partition (assigned <<< _.surface) (A.filter _.star edges)
      stars = exports.no
      invalidStars = map (\edge -> { at: edge.dep.at, code: 2498, message: "Module '" <> edge.dep.path <> "' uses 'export =' and cannot be used with 'export *'." }) exports.yes
  in if A.null stars then { surface, errors: invalidStars }
     else
       let explicit = Set.fromFoldable (map _.name surface.public)
           visit state edge =
             let only = A.any _.typeOnly edge.dep.names
                 add acc b
                   | b.name == "default" || Set.member b.name explicit = acc
                   | otherwise =
                       let item = origin edge.key b.name edge.surface
                           value = item { restricted = only || item.restricted }
                           insert x = acc { names = Map.insert b.name x acc.names }
                       in case Map.lookup b.name acc.names of
                         Nothing -> insert { at: edge.dep.first, path: edge.dep.path, value }
                         Just prev | prev.at == edge.dep.first -> acc
                         Just prev | prev.value.id == value.id ->
                           if prev.value.restricted && not value.restricted then insert (prev { value = value }) else acc
                         Just _ | Set.member edge.key state.seen -> acc
                         Just prev -> acc { conflicts = Map.insert b.name prev.path acc.conflicts }
                 next = foldl add { names: state.names, conflicts: Map.empty } edge.surface.public
                 conflict name path =
                   { at: edge.dep.first, code: 2308, message: "Module '" <> path <>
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

expose :: Set.Set String -> String -> Array String -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
expose = exposeScope Set.empty []

-- An ambient namespace resolves aliases against the enclosing declarations.
-- Only names declared in its own scope are captured and renamed here.
exposeScope :: Set.Set String -> Array Binding -> Set.Set String -> String -> Array String -> Array Specifier -> Array Binding -> Array Binding -> Array Edge -> NamespaceTypes -> Publication
exposeScope globalInterfaces enclosing queries file exports specs imports locals edges spaces =
  let byType = A.partition (\b -> CU.take 8 b.name == "@typeof#") imports
      aliases = A.filter _.typeOnly (byType.no <> locals)
      localNames = Set.fromFoldable (map _.name aliases)
      exportedNames = Set.fromFoldable exports
      private name = "#" <> file <> "#" <> name
      -- A public alias can refer to an unexported value. Capture its type
      -- in the originating module, including the value side of type imports.
      selected = if Set.isEmpty queries then [] else
        A.filter (\b -> not b.typeOnly && Set.member b.name queries) (byType.no <> locals)
        <> map (\b -> b { name = CU.drop 8 b.name }) byType.yes
      queryNames = Set.fromFoldable (map _.name selected)
      qualify bound t = case t of
        TInstantiation v args -> TInstantiation (qualify bound v) (map (\a -> a { ty = qualify bound a.ty }) args)
        TQuery at n path | Set.member n queryNames -> TQuery at (private n) path
        TNamed at n args ->
          let local = not (A.elem n bound) && Set.member n localNames
              -- A reference inside a global augmentation must resolve to
              -- the merged interface, including later fragments.
              target
                | not local = n
                | Set.member n globalInterfaces = "#global#" <> n
                | otherwise = private n
          in TNamed at target (map (\arg -> arg { ty = qualify bound arg.ty }) args)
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
          let owner n = if Set.member n localNames then private n else n
              access info = info { owner = owner info.owner, protectedOwners = map owner info.protectedOwners }
              member f =
                let part = mapField (qualify bound) f
                in case f.kind of
                  ClassProperty n visibility readonly -> part { kind = ClassProperty (owner n) visibility readonly }
                  ClassConstructor info -> part { kind = ClassConstructor (access info) }
                  AbstractClass info pending -> part { kind = AbstractClass (access info) pending }
                  _ -> part
          in TObject (map member fields)
        TFunction names ps ret ->
          let inner = qualify (map _.name names <> bound)
          in TFunction (map (mapBound inner) names) (map (\p -> p { ty = inner p.ty }) ps) (inner ret)
        _ -> t
      exported b =
        let local = qualify (map _.name b.params)
        in b { ty = local b.ty, params = map (mapBound local) b.params }
      hidden b = (exported b) { name = private b.name }
      -- Capture a concrete object's shape once. Import paths through
      -- separate barrels then see the same underlying declaration.
      -- Keep enum unions and namespace tags available for qualified lookup.
      publish b
        | b.typeOnly && A.null b.params && Set.member b.name localNames, TObject _ <- b.ty =
            b { ty = TNamed (-1) (private b.name) [] }
        | otherwise = exported b
      namespace name types = { id: file <> "#" <> name, restricted: false, members: map exported types }
      entries = Map.toUnfoldable spaces :: Array (Tuple String (Array Binding))
      declared = Map.fromFoldable (map (\(Tuple n types) -> Tuple n (namespace n types)) entries)
      direct = foldl (\acc (Tuple n types) -> if Set.member n exportedNames then Map.insert n (namespace n types) acc else acc) Map.empty entries
      index = bindingIndex (A.length specs) (imports <> locals <> enclosing)
      select spec =
        let matches = lookupBindings index spec.source
            -- A type-only import can still be exported and queried with typeof.
            hiddenValues = if not spec.typeOnly then [] else
              map (\b -> b { typeOnly = false }) (lookupBindings index (queryKey spec.source))
        in map (\b -> (publish b) { name = spec.local }) (matches <> hiddenValues)
  in publishStars
     { public: map publish (A.filter (\b -> Set.member b.name exportedNames) locals) <> A.concatMap select specs
     , definitions: map (\b -> (exported b) { name = queryKey (private b.name), typeOnly = true }) selected
         <> map hidden aliases
     , origins: Map.union direct (namedOrigins file declared edges specs)
     } edges

link :: Boolean -> Dependency -> Surface -> { bindings :: Array Binding, errors :: Array Diagnostic }
link commonJs dep surface =
  let restricted name = case Map.lookup name surface.origins of
        Just item -> item.restricted
        Nothing -> false
      hasDefault = A.any (\b -> b.name == "default") surface.public
      synthetic = commonJs && not hasDefault && not (A.any (\b -> b.name == "__esModule") surface.public)
      field b = { at: -1, numeric: false, kind: NamedKey, name: b.name, ty: b.ty, optional: false }
      index = bindingIndex (A.length dep.names) surface.public
      assignment = lookupBindings index "="
      contents b = case b.ty of
        TObject fields | not b.typeOnly ->
          map (\f -> { name: f.name, ty: f.ty, params: [], isInterface: false, typeOnly: false }) (A.filter (\f -> isNamed f && isPublic f) fields)
        _ -> []
      members = A.concatMap contents assignment
      typesOf key = case Map.lookup key surface.origins of
        Just item -> item.members
        Nothing -> []
      keyFor spec
        | dep.forward && CU.take 7 spec.local == "import(" && spec.source == "*" && assigned surface = "="
        | otherwise = importKey surface spec.source
      find spec
        | assigned surface && keyFor spec == "=" = assignment
        | assigned surface && spec.source == "*" =
            let defaults = map (\b -> b { name = "default" }) (A.filter (not <<< _.typeOnly) assignment)
            in [{ name: "*", ty: TObject (map field (defaults <> members)), isInterface: false, typeOnly: false, params: [] }]
        | assigned surface = A.filter (\b -> b.name == spec.source) (typesOf "=" <> members)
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
              error
                | CU.take 7 spec.local == "import(" =
                    { at: spec.at, code: 2694, message: "Namespace '\"" <> dep.path <> "\"' has no exported member '" <> spec.source <> "'." }
                | otherwise = { at: spec.at, code, message }
          in { bindings: [], errors: [error] }
        matches ->
          let exportedType = restricted (keyFor spec)
              rename b
                | (spec.typeOnly || exportedType) && not b.typeOnly = b { name = queryKey spec.local, typeOnly = true }
                | otherwise = b { name = spec.local }
              types = if assigned surface && spec.source == "*" then typesOf "="
                      else if keyFor spec == "*" then namespaces surface
                      else typesOf (keyFor spec)
              qualified = map (\b -> b { name = spec.local <> "." <> b.name }) types
              marker = if exportedType && not spec.typeOnly && A.any (not <<< _.typeOnly) matches then
                         [{ name: "@typeExport#" <> spec.local, ty: TAny, params: [], isInterface: false, typeOnly: true }]
                       else []
              namespace = if keyFor spec == "*" || not (A.null types) then [namespaceMarker spec.local] else []
              renamed = map rename matches <> qualified <> marker <> namespace
          in { bindings: renamed, errors: [] }
      resolved = map resolve (A.filter (\spec -> spec.local /= "*") dep.names)
  in { bindings: A.concatMap _.bindings resolved
     , errors: A.concatMap _.errors resolved
     }
