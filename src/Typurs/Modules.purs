module Typurs.Modules (Surface, expose, link) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Set as Set
import Data.Map as Map
import Data.String.CodeUnits as CU
import Typurs.Checker (Binding)
import Typurs.Check.Types (mapBound, mapField)
import Typurs.Parser.Cursor (Dependency, Specifier)
import Typurs.Syntax (FieldKind(..), Type(..), Diagnostic)

-- The definitions captured by an exported function belong to its own
-- module, even when the importer declares an unrelated type of the same name.
type Surface = { public :: Array Binding, definitions :: Array Binding }

expose :: String -> Array String -> Array Specifier -> Array Binding -> Array Binding -> Surface
expose file exports specs imports locals =
  let -- Imported private definitions already have canonical, inaccessible names.
      -- Keep one copy per originating module, even through a diamond of imports.
      incoming = A.partition (\b -> CU.take 1 b.name == "#") imports
      inherited = foldl (\acc b -> Map.insert b.name b acc) Map.empty incoming.yes
      aliases = A.filter _.typeOnly (incoming.no <> locals)
      localNames = Set.fromFoldable (map _.name aliases)
      exportedNames = Set.fromFoldable exports
      private name = "#" <> file <> "#" <> name
      qualify bound t = case t of
        TNamed at n args ->
          let local = not (A.elem n bound) && Set.member n localNames
          in TNamed at (if local then private n else n) (map (\arg -> arg { ty = qualify bound arg.ty }) args)
        TArray el -> TArray (qualify bound el)
        TKeyOf base -> TKeyOf (qualify bound base)
        TIndexed at base key -> TIndexed at (qualify bound base) (qualify bound key)
        TUnion members -> TUnion (map (qualify bound) members)
        TIntersection members -> TIntersection (map (qualify bound) members)
        TObject fields -> TObject (map (mapField (qualify bound)) fields)
        TFunction names ps ret ->
          let inner = qualify (map _.name names <> bound)
          in TFunction (map (mapBound inner) names) (map (\p -> p { ty = inner p.ty }) ps) (inner ret)
        _ -> t
      exported b =
        let local = qualify (map _.name b.params)
        in b { ty = local b.ty, params = map (mapBound local) b.params }
      hidden b = (exported b) { name = private b.name }
      select spec = map (\b -> (exported b) { name = spec.local })
        (A.filter (\b -> b.name == spec.source && (not spec.typeOnly || b.typeOnly)) (imports <> locals))
  in { public: map exported (A.filter (\b -> Set.member b.name exportedNames) locals) <> A.concatMap select specs
     , definitions: map hidden aliases <> A.fromFoldable (Map.values inherited)
     }

link :: Boolean -> Dependency -> Surface -> { bindings :: Array Binding, errors :: Array Diagnostic }
link commonJs dep surface =
  let hasDefault = A.any (\b -> b.name == "default") surface.public
      synthetic = commonJs && not hasDefault && not (A.any (\b -> b.name == "__esModule") surface.public)
      field b = { at: -1, numeric: false, kind: NamedKey, name: b.name, ty: b.ty, optional: false }
      find spec
        | synthetic && spec.source == "default" =
            let members = map field (A.filter (not <<< _.typeOnly) surface.public)
            in [{ name: "default", ty: TObject members, typeOnly: false, params: [] }]
        | otherwise = A.filter (\b -> b.name == spec.source) surface.public
      add acc spec = case find spec of
        [] ->
          let named = A.any (\b -> b.name == spec.local) surface.public
              code = if spec.defaultImport then (if named then 2613 else 1192)
                     else if hasDefault then 2614 else 2305
              suggest item = " Did you mean to use 'import " <> item <> " from \"" <> dep.path <> "\"' instead?"
              message = if spec.defaultImport then
                          "Module '\"" <> dep.path <> "\"' has no default export." <>
                          (if named then suggest ("{ " <> spec.local <> " }") else "")
                        else "Module '\"" <> dep.path <> "\"' has no exported member '" <> spec.source <> "'." <>
                          (if hasDefault then suggest spec.source else "")
              error = { at: spec.at, code, message }
          in acc { errors = A.snoc acc.errors error }
        matches ->
          let wanted = if spec.typeOnly then A.filter _.typeOnly matches else matches
              renamed = map (\b -> b { name = spec.local }) wanted
          in acc { bindings = acc.bindings <> renamed }
  in foldl add { bindings: surface.definitions, errors: [] } dep.names
