module Typurs.Ambient (Registry, Fragments, install, blocks, inside, register, lookup, bind) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.List (List)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Typurs.Checker (Binding, Pass)
import Typurs.Check.Library as Library
import Typurs.Check.Types (Definition(..), Definitions)
import Typurs.Exports as Exports
import Typurs.Modules (Surface, Edge, exposeScope)
import Typurs.Namespaces as Namespaces
import Typurs.Parser.Cursor (Cursor(..), Dependency, Namespace(..), history)
import Typurs.Syntax (Diagnostic, Type(..))

-- A quoted ambient module owns its imports and exports. Each declaration
-- contributes to the same module, and a second pass replaces its contribution.
type Registry = Map.Map String (Map.Map String Surface)

-- Type-only declarations share one persistent environment. Track each
-- interface fragment by its file, so a cycle retry replaces it in place.
type Fragments = Map.Map String (Map.Map String Binding)

install :: String -> Set.Set String -> Definitions -> Fragments -> Array Binding ->
  { defs :: Definitions, parts :: Fragments }
install id merge defs parts bindings = foldl add { defs, parts } bindings
  where
  add state b
    | not (Set.member b.name merge) =
        state { defs = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) state.defs }
    | otherwise =
        let fragment = case Map.lookup b.name state.parts of
              Nothing -> Map.singleton id b
              Just entries -> Map.insert id b entries
            declarations = Map.values fragment
            longest acc item = if A.length item.params > A.length acc then item.params else acc
            params = foldl longest [] declarations
            builtin = if A.null params && Library.owner b.name then
                case Library.definition b.name of
                  object@(TObject _) -> [object]
                  _ -> []
              else []
            combined = case builtin <> map _.ty (A.fromFoldable declarations) of
              [one] -> one
              many -> TIntersection many
            key = if A.elem b.name ["Array", "ReadonlyArray"] then "@augment#" <> b.name else b.name
            definition = AliasBody params combined 0 (-1) true
            table = Map.insert ("#global#" <> b.name) definition state.defs
        in { defs: Map.insert key definition table
           , parts: Map.insert b.name fragment state.parts }

blocks :: List Namespace -> { external :: List Namespace, local :: List Namespace }
blocks spaces =
  let external (Namespace item) = CU.take 8 item.name == "@module#"
  in { external: List.reverse (List.filter external spaces), local: List.filter (not <<< external) spaces }

inside :: Namespace -> Dependency -> Boolean
inside (Namespace n) d = d.first > n.at && d.first < n.last

register :: String -> String -> Surface -> Registry -> Registry
register name id surface = Map.insertWith Map.union name (Map.singleton id surface)

-- An exact match wins over a pattern. Patterns rank by prefix length,
-- irrespective of the order in which the source files were discovered.
lookup :: String -> Registry -> Maybe Surface
lookup path registry =
  let choose (Tuple prefix found) (Tuple name value) =
        case split (Pattern "*") name of
          [before, after] | CU.length before > prefix &&
              CU.length before + CU.length after <= CU.length path &&
              CU.take (CU.length before) path == before && CU.takeRight (CU.length after) path == after ->
            Tuple (CU.length before) (Just value)
          _ -> Tuple prefix found
      candidates = case Map.lookup path registry of
        Just values -> Just values
        Nothing -> case foldl choose (Tuple (-1) Nothing) (Map.toUnfoldable registry :: Array (Tuple String (Map.Map String Surface))) of
          Tuple _ result -> result
      merge a b = { public: a.public <> b.public, definitions: a.definitions <> b.definitions
                  , origins: Map.union a.origins b.origins }
  in map (foldl merge { public: [], definitions: [], origins: Map.empty }) candidates

bind :: Pass -> Boolean -> Boolean -> String -> Definitions -> Cursor -> Namespace ->
  Array Binding -> Array Binding -> Array Edge ->
  { name :: String, id :: String, surface :: Surface, globals :: Array Binding, merge :: Set.Set String, errors :: Array Diagnostic }
bind pass checking strict file shared cursor (Namespace n) outer imports edges =
  let id = file <> "#" <> show n.at
      name = CU.drop 8 n.name
      queries = (history cursor).queries
      active = outer <> imports
      extra = Namespaces.augmentations pass id shared queries strict outer imports n.body n.children
      checked = Namespaces.check pass shared queries strict (active <> extra.names) n.body extra.local
      local (Cursor s i depth _ h) = Cursor s i depth false
        (h { clauses = n.clauses, exports = n.exports, namespaces = n.children, edits = List.Nil })
      -- An export list in an ambient module can name a global type.
      global spec = case Map.lookup spec.source shared of
        Just (AliasBody params ty _ _ isInterface) -> Just { name: spec.source, params, ty, isInterface, typeOnly: true }
        _ -> Nothing
      accessible = extra.names <> A.mapMaybe global (A.concatMap _.names (A.fromFoldable n.clauses))
      resolved = Exports.resolve checking (imports <> accessible) checked.bindings (local cursor)
      explicit = any (\c -> c.from >= -1 || c.from == -3) n.clauses
      names = if explicit then A.fromFoldable n.exports else map _.name checked.bindings
      published = exposeScope Set.empty accessible queries id names resolved.aliases imports checked.bindings edges checked.members
  in { name, id, surface: published.surface, globals: extra.names, merge: extra.merge
     , errors: if checking then checked.diagnostics <> extra.diagnostics <> resolved.errors <> published.errors else [] }
