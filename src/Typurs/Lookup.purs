module Typurs.Lookup (Cache, Table, IdTable, Location, create, freeze, fork, mergeInto, memo, request, canonical, moduleId, packageInfo, locate) where

import Prelude
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Effect (Effect)
import Effect.Ref as Ref
import Typurs.Package (Mode(..), Package, readPackage)
import Typurs.Project as Project
import Typurs.System as IO

-- Each compilation owns one filesystem snapshot. Tables pair an immutable
-- read-only base map (consulted without locking by parallel workers) with
-- a mutable Ref for incremental misses.
type Table a = { base :: Map.Map String a, local :: Ref.Ref (Map.Map String a) }
type IdTable = { base :: Map.Map String String, local :: Ref.Ref { next :: Int, table :: Map.Map String String } }
type Location = { path :: String, base :: String, directory :: Boolean }
type Cache =
  { files :: Table (Maybe String)
  , mappings :: Table (Maybe { path :: String, configured :: Boolean })
  , scopes :: Table (Maybe String)
  , packages :: Table Package
  , paths :: Table String
  , locations :: Table Location
  , ids :: IdTable
  }

newTable :: forall a. Map.Map String a -> Effect (Table a)
newTable base = do
  local <- Ref.new Map.empty
  pure { base, local }

create :: Effect Cache
create = do
  files <- newTable Map.empty
  mappings <- newTable Map.empty
  scopes <- newTable Map.empty
  packages <- newTable Map.empty
  paths <- newTable Map.empty
  locations <- newTable Map.empty
  idsLocal <- Ref.new { next: 0, table: Map.empty }
  pure { files, mappings, scopes, packages, paths, locations, ids: { base: Map.empty, local: idsLocal } }

freezeTable :: forall a. Table a -> Effect (Table a)
freezeTable tbl = do
  delta <- Ref.read tbl.local
  let merged = if Map.isEmpty delta then tbl.base else Map.union delta tbl.base
  newTable merged

-- Fold accumulated misses into immutable base maps so subsequent parallel
-- phases hit all cached paths, resolutions, and module IDs lock-free.
freeze :: Cache -> Effect Cache
freeze cache = do
  files <- freezeTable cache.files
  mappings <- freezeTable cache.mappings
  scopes <- freezeTable cache.scopes
  packages <- freezeTable cache.packages
  paths <- freezeTable cache.paths
  locations <- freezeTable cache.locations
  st <- Ref.read cache.ids.local
  pure { files, mappings, scopes, packages, paths, locations
       , ids: { base: st.table, local: cache.ids.local } }

-- Create a worker-private cache sharing the immutable base maps of a frozen
-- snapshot while isolating misses in uncontended worker-local Refs.
fork :: Cache -> Effect Cache
fork snap = do
  files <- newTable snap.files.base
  mappings <- newTable snap.mappings.base
  scopes <- newTable snap.scopes.base
  packages <- newTable snap.packages.base
  paths <- newTable snap.paths.base
  locations <- newTable snap.locations.base
  pure { files, mappings, scopes, packages, paths, locations, ids: snap.ids }

mergeTable :: forall a. Table a -> Table a -> Effect Unit
mergeTable target src = do
  delta <- Ref.read src.local
  if Map.isEmpty delta then pure unit
  else Ref.modify_ (Map.union delta) target.local

mergeInto :: Cache -> Cache -> Effect Unit
mergeInto target src = do
  mergeTable target.files src.files
  mergeTable target.mappings src.mappings
  mergeTable target.scopes src.scopes
  mergeTable target.packages src.packages
  mergeTable target.paths src.paths
  mergeTable target.locations src.locations

memo :: forall a. Table a -> String -> Effect a -> Effect a
memo tbl key fetch = case Map.lookup key tbl.base of
  Just value -> pure value
  Nothing -> do
    table <- Ref.read tbl.local
    case Map.lookup key table of
      Just value -> pure value
      Nothing -> do
        value <- fetch
        -- A lookup may itself visit several parent scopes. Preserve those
        -- entries instead of writing back the table from before the search.
        Ref.modify_ (Map.insert key value) tbl.local
        pure value

-- Keep the lexical parent directory for relative paths through symlinks.
-- No directory name may contain a zero byte, even when a specifier does.
request :: Mode -> String -> String -> String
request mode dir spec =
  let prefix = case mode of
        Bundler -> "b"
        NodeImport -> "i"
        NodeRequire -> "r"
  in prefix <> dir <> "\x00" <> spec

canonical :: Cache -> String -> Effect String
canonical cache file = memo cache.paths file (IO.canonical file)

-- Compact per-compilation module identity for internal qualified keys.
-- Preserves declaration classification (leading 'd') and TS suffix ("ts")
-- while keeping qualified names short enough for inline string storage.
moduleId :: Cache -> String -> Effect String
moduleId cache path = case Map.lookup path cache.ids.base of
  Just id -> pure id
  Nothing -> do
    st <- Ref.read cache.ids.local
    case Map.lookup path st.table of
      Just id -> pure id
      Nothing -> do
        let decl = CU.takeRight 5 path == ".d.ts" || CU.takeRight 6 path == ".d.mts" || CU.takeRight 6 path == ".d.cts"
            ts = CU.takeRight 2 path == "ts"
            id = (if decl then "d" else "m") <> show st.next <> (if ts then "ts" else "")
        Ref.write { next: st.next + 1, table: Map.insert path id st.table } cache.ids.local
        pure id

packageInfo :: Cache -> Mode -> String -> String -> Effect Package
packageInfo cache mode dir path =
  memo cache.packages (request mode dir path) (readPackage mode dir path)

locate :: Cache -> String -> Effect Location
locate cache file = memo cache.locations file (Project.locate file)
