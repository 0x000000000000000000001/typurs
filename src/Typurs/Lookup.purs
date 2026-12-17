module Typurs.Lookup (Cache, Table, Location, create, memo, request, canonical, packageInfo, locate) where

import Prelude
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Effect (Effect)
import Effect.Ref as Ref
import Typurs.Package (Mode(..), Package, readPackage)
import Typurs.Project as Project
import Typurs.System as IO

-- Each serial compilation or worker owns one filesystem snapshot. Failed
-- probes are reusable too. The emitter runs only after checking finishes.
type Table a = Ref.Ref (Map.Map String a)
type Location = { path :: String, base :: String, directory :: Boolean }
type Cache =
  { files :: Table (Maybe String)
  , mappings :: Table (Maybe { path :: String, configured :: Boolean })
  , scopes :: Table (Maybe String)
  , packages :: Table Package
  , paths :: Table String
  , locations :: Table Location
  }

create :: Effect Cache
create = do
  files <- Ref.new Map.empty
  mappings <- Ref.new Map.empty
  scopes <- Ref.new Map.empty
  packages <- Ref.new Map.empty
  paths <- Ref.new Map.empty
  locations <- Ref.new Map.empty
  pure { files, mappings, scopes, packages, paths, locations }

memo :: forall a. Table a -> String -> Effect a -> Effect a
memo ref key fetch = do
  table <- Ref.read ref
  case Map.lookup key table of
    Just value -> pure value
    Nothing -> do
      value <- fetch
      -- A lookup may itself visit several parent scopes. Preserve those
      -- entries instead of writing back the table from before the search.
      Ref.modify_ (Map.insert key value) ref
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

packageInfo :: Cache -> Mode -> String -> String -> Effect Package
packageInfo cache mode dir path =
  memo cache.packages (request mode dir path) (readPackage mode dir path)

locate :: Cache -> String -> Effect Location
locate cache file = memo cache.locations file (Project.locate file)
