module Typurs.Lookup (Cache, Table, IdTable, Location, DirListing, DirState(..), create, seedDirs, freeze, freezeTables, withSeedIds, freezeWithIds, fork, mergeInto, memo, request, canonical, dirEntries, listingHasPackage, fileExists, firstExisting, dirHasPackage, formatModuleId, moduleId, rawPackage, packageInfo, locate) where

import Prelude
import Data.Array as A
import Data.Char (toCharCode)
import Data.Foldable (for_)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), toLower)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Effect (Effect)
import Effect.Ref as Ref
import Typurs.NameIndex as Names
import Typurs.Package (Mode(..), Package, RawPackage(..), parsePackage, resolvePackage)
import Typurs.Project as Project
import Typurs.SharedMap (SharedMap, beginShared, finishShared, freezeShared, lookupShared, memoShared, newSharedMap)
import Typurs.System as IO

-- Each compilation owns one filesystem snapshot. Tables use a concurrent
-- hash map shared across discovery workers so filesystem queries execute
-- once per path, then freeze into lock-free read-only maps for checking.
type Table a = SharedMap a
type IdTable = { seed :: Names.Index String, table :: Table String, next :: Ref.Ref Int }
type Location = { path :: String, base :: String, directory :: Boolean }
type DirListing = { exact :: Names.Index Int, lower :: Maybe (Names.Index Unit), names :: Array String }
data DirState = DirOk DirListing | DirMissing | DirOther
type Cache =
  { files :: Table (Maybe String)
  , pkgFiles :: Table (Maybe String)
  , nmDirs :: Table (Maybe String)
  , mappings :: Table (Maybe { path :: String, configured :: Boolean })
  , scopes :: Table (Maybe String)
  , rawPackages :: Table RawPackage
  , packages :: Table Package
  , paths :: Table String
  , exists :: Table Boolean
  , locations :: Table Location
  , dirs :: Table DirState
  , ids :: IdTable
  }

create :: Effect Cache
create = do
  files <- newSharedMap
  pkgFiles <- newSharedMap
  nmDirs <- newSharedMap
  mappings <- newSharedMap
  scopes <- newSharedMap
  rawPackages <- newSharedMap
  packages <- newSharedMap
  paths <- newSharedMap
  exists <- newSharedMap
  locations <- newSharedMap
  dirs <- newSharedMap
  idTable <- newSharedMap
  idNext <- Ref.new 0
  pure { files, pkgFiles, nmDirs, mappings, scopes, rawPackages, packages, paths, exists, locations, dirs, ids: { seed: Names.fromPairs [], table: idTable, next: idNext } }

-- Snapshot shared concurrent tables into lock-free read-only maps so
-- subsequent parallel checking phases hit cached resolutions without locks.
freeze :: Cache -> Effect Cache
freeze cache = freezeWithIds cache cache.ids.seed (-1)

freezeTables :: Cache -> Effect Cache
freezeTables cache = do
  files <- freezeShared cache.files
  pkgFiles <- freezeShared cache.pkgFiles
  nmDirs <- freezeShared cache.nmDirs
  mappings <- freezeShared cache.mappings
  scopes <- freezeShared cache.scopes
  rawPackages <- freezeShared cache.rawPackages
  packages <- freezeShared cache.packages
  paths <- freezeShared cache.paths
  exists <- freezeShared cache.exists
  locations <- freezeShared cache.locations
  dirs <- freezeShared cache.dirs
  idTable <- freezeShared cache.ids.table
  pure { files, pkgFiles, nmDirs, mappings, scopes, rawPackages, packages, paths, exists, locations, dirs
       , ids: { seed: cache.ids.seed, table: idTable, next: cache.ids.next } }

withSeedIds :: Cache -> Names.Index String -> Int -> Effect Cache
withSeedIds cache seedIds nextId = do
  when (nextId >= 0) (Ref.write nextId cache.ids.next)
  pure (cache { ids = cache.ids { seed = seedIds } })

freezeWithIds :: Cache -> Names.Index String -> Int -> Effect Cache
freezeWithIds cache seedIds nextId = do
  frozen <- freezeTables cache
  withSeedIds frozen seedIds nextId

-- Workers share the concurrent filesystem tables directly during discovery.
fork :: Cache -> Effect Cache
fork = pure

mergeInto :: Cache -> Cache -> Effect Unit
mergeInto _ _ = pure unit

memo :: forall a. Table a -> String -> Effect a -> Effect a
memo = memoShared

-- Keep the lexical parent directory for relative paths through symlinks.
-- No directory name may contain a zero byte, even when a specifier does.
request :: Mode -> String -> String -> String
request mode dir spec =
  let prefix = case mode of
        Bundler -> "b"
        NodeImport -> "i"
        NodeRequire -> "r"
  in prefix <> dir <> "\x00" <> spec

joinChild :: String -> String -> String
joinChild dir leaf = if dir == "/" then "/" <> leaf else dir <> "/" <> leaf

splitNormalized :: String -> Maybe { dir :: String, leaf :: String }
splitNormalized path =
  let len = CU.length path
  in if len <= 1 || CU.take 1 path /= "/" || CU.takeRight 1 path == "/" then Nothing
     else if CU.contains (Pattern "\\") path || CU.contains (Pattern "//") path
             || CU.contains (Pattern "/./") path || CU.contains (Pattern "/../") path
             || CU.takeRight 2 path == "/." || CU.takeRight 3 path == "/.." then Nothing
     else case CU.lastIndexOf (Pattern "/") path of
       Nothing -> Nothing
       Just lastSlash ->
         let dir = if lastSlash == 0 then "/" else CU.take lastSlash path
             leaf = CU.drop (lastSlash + 1) path
         in Just { dir, leaf }

-- Avoid listing broad container directories (root, node_modules, or ancestor
-- probes for package.json/tsconfig.json) where a single stat is faster.
directProbeOnly :: String -> String -> Boolean
directProbeOnly dir leaf =
  dir == "/"
    || leaf == "package.json"
    || leaf == "tsconfig.json"
    || leaf == "node_modules"
    || leaf == "@types"
    || CU.takeRight 13 dir == "/node_modules"

hasUpper :: String -> Boolean
hasUpper s = go 0
  where
  len = CU.length s
  go i
    | i >= len = false
    | otherwise = case CU.charAt i s of
        Nothing -> false
        Just ch ->
          let c = toCharCode ch
          in if (c >= 65 && c <= 90) || c >= 128 then true else go (i + 1)

toLowerFast :: String -> String
toLowerFast s = if hasUpper s then toLower s else s

seedDirs :: Cache -> Array Project.DirSnapshot -> Effect Unit
seedDirs cache snapshots = for_ snapshots \s -> do
  hit <- beginShared cache.dirs s.dir
  case hit of
    Just _ -> pure unit
    Nothing ->
      let exact = Names.fromPairs (A.zipWith Tuple s.names s.kinds)
          lower =
            if A.any hasUpper s.names then
              Just (Names.fromPairs (map (\nm -> Tuple (toLowerFast nm) unit) s.names))
            else Nothing
      in void (finishShared cache.dirs s.dir (DirOk { exact, lower, names: s.names }))

dirEntries :: Cache -> String -> Effect DirState
dirEntries cache dir = do
  hit <- beginShared cache.dirs dir
  case hit of
    Just value -> pure value
    Nothing -> do
      skipMissing <- case splitNormalized dir of
        Just { dir: parent, leaf } -> do
          pHit <- lookupShared cache.dirs parent
          case pHit of
            Just DirMissing -> pure true
            Just (DirOk listing) -> case Names.lookup leaf listing.exact of
              Just 1 -> pure true
              Just _ -> pure false
              Nothing -> pure (not (hasCaseInsensitive leaf listing))
            Just DirOther -> pure false
            Nothing -> pure false
        Nothing -> pure false
      val <-
        if skipMissing then pure DirMissing
        else do
          res <- IO.readDir dir
          if res.status == 1 then pure DirMissing
          else if res.status /= 0 then pure DirOther
          else
            let exact = Names.fromPairs (A.zipWith Tuple res.names res.kinds)
                lower =
                  if A.any hasUpper res.names then
                    Just (Names.fromPairs (map (\nm -> Tuple (toLowerFast nm) unit) res.names))
                  else Nothing
            in pure (DirOk { exact, lower, names: res.names })
      finishShared cache.dirs dir val

canonicalDir :: Cache -> String -> Effect String
canonicalDir cache dir = do
  hit <- beginShared cache.paths dir
  case hit of
    Just value -> pure value
    Nothing -> do
      val <- if dir == "/" then pure "/"
        else case splitNormalized dir of
          Just { dir: parent, leaf } | not (directProbeOnly parent leaf) -> do
            cached <- lookupShared cache.dirs parent
            case cached of
              Just (DirOk listing) | Names.lookup leaf listing.exact == Just 2 -> do
                canonParent <- canonicalDir cache parent
                pure (joinChild canonParent leaf)
              _ -> IO.canonical dir
          _ -> IO.canonical dir
      finishShared cache.paths dir val

canonical :: Cache -> String -> Effect String
canonical cache file = do
  hit <- beginShared cache.paths file
  case hit of
    Just value -> pure value
    Nothing -> do
      val <- if file == "/" then pure "/"
        else case splitNormalized file of
          Nothing -> IO.canonical file
          Just { dir, leaf }
            | directProbeOnly dir leaf -> IO.canonical file
            | otherwise -> do
                ds <- dirEntries cache dir
                case ds of
                  DirOk listing -> case Names.lookup leaf listing.exact of
                    Just 1 -> do
                      canonDir <- canonicalDir cache dir
                      pure (joinChild canonDir leaf)
                    Just 2 -> do
                      canonDir <- canonicalDir cache dir
                      pure (joinChild canonDir leaf)
                    _ -> IO.canonical file
                  _ -> IO.canonical file
      finishShared cache.paths file val

hasCaseInsensitive :: String -> DirListing -> Boolean
hasCaseInsensitive leaf listing = case listing.lower of
  Just tbl -> Names.member (toLowerFast leaf) tbl
  Nothing -> hasUpper leaf && Names.member (toLower leaf) listing.exact

memoExists :: Cache -> String -> Effect Boolean
memoExists cache file = do
  hit <- beginShared cache.exists file
  case hit of
    Just value -> pure value
    Nothing -> do
      val <- IO.fileExists file
      finishShared cache.exists file val

checkDirState :: Cache -> String -> String -> DirState -> Effect Boolean
checkDirState cache file leaf = case _ of
  DirOk listing -> case Names.lookup leaf listing.exact of
    Just 1 -> pure true
    Just 2 -> pure false
    Just _ -> memoExists cache file
    Nothing ->
      if hasCaseInsensitive leaf listing then memoExists cache file
      else pure false
  DirMissing -> pure false
  DirOther -> memoExists cache file

fileExists :: Cache -> String -> Effect Boolean
fileExists cache file = case splitNormalized file of
  Nothing -> memoExists cache file
  Just { dir, leaf }
    | directProbeOnly dir leaf -> do
        cached <- lookupShared cache.dirs dir
        case cached of
          Just st -> checkDirState cache file leaf st
          Nothing -> memoExists cache file
    | otherwise -> do
        ds <- dirEntries cache dir
        checkDirState cache file leaf ds

-- Probe a sequence of candidate paths while reusing the directory listing
-- across consecutive candidates in the same directory (e.g. .ts / .d.ts).
firstExisting :: Cache -> Array String -> Effect (Maybe String)
firstExisting cache paths = go 0 "" DirOther
  where
  go i lastDir lastState = case A.index paths i of
    Nothing -> pure Nothing
    Just file -> case splitNormalized file of
      Nothing -> do
        ok <- memoExists cache file
        if ok then pure (Just file) else go (i + 1) lastDir lastState
      Just { dir, leaf }
        | dir == lastDir && lastDir /= "" -> do
            ok <- checkDirState cache file leaf lastState
            if ok then pure (Just file) else go (i + 1) lastDir lastState
        | directProbeOnly dir leaf -> do
            cached <- lookupShared cache.dirs dir
            ok <- case cached of
              Just st -> checkDirState cache file leaf st
              Nothing -> memoExists cache file
            if ok then pure (Just file) else go (i + 1) lastDir lastState
        | otherwise -> do
            ds <- dirEntries cache dir
            ok <- checkDirState cache file leaf ds
            if ok then pure (Just file) else go (i + 1) dir ds

listingHasPackage :: DirListing -> String -> Boolean -> Boolean
listingHasPackage listing entry dirOnly =
  let low = toLowerFast entry
      has nm = case listing.lower of
        Just tbl -> Names.member nm tbl
        Nothing -> Names.member nm listing.exact
  in has low || (not dirOnly &&
       (has (low <> ".d.ts")
         || has (low <> ".ts")
         || has (low <> ".js")
         || has (low <> ".d.mts")
         || has (low <> ".mts")
         || has (low <> ".mjs")
         || has (low <> ".d.cts")
         || has (low <> ".cts")
         || has (low <> ".cjs")))

-- Check whether a package entry (directory, symlink, or single-file module)
-- can exist inside a container such as node_modules or node_modules/@types.
-- Listing the container once across all workers avoids repeated failing
-- stat/readdir probes for ambient and built-in module specifiers.
dirHasPackage :: Cache -> String -> String -> Boolean -> Effect Boolean
dirHasPackage cache dir entry dirOnly = do
  ds <- dirEntries cache dir
  case ds of
    DirMissing -> pure false
    DirOther -> pure true
    DirOk listing -> pure (listingHasPackage listing entry dirOnly)

-- Compact per-compilation module identity for internal qualified keys.
-- Preserves declaration classification (leading 'd') and TS suffix ("ts")
-- while keeping qualified names short enough for inline string storage.
formatModuleId :: Int -> String -> String
formatModuleId n path =
  let decl = CU.takeRight 5 path == ".d.ts" || CU.takeRight 6 path == ".d.mts" || CU.takeRight 6 path == ".d.cts"
      ts = CU.takeRight 2 path == "ts"
  in (if decl then "d" else "m") <> show n <> (if ts then "ts" else "")

moduleId :: Cache -> String -> Effect String
moduleId cache path = case Names.lookup path cache.ids.seed of
  Just k -> pure k
  Nothing -> do
    hit <- beginShared cache.ids.table path
    case hit of
      Just value -> pure value
      Nothing -> do
        n <- Ref.modify (_ + 1) cache.ids.next
        finishShared cache.ids.table path (formatModuleId (n - 1) path)

rawPackage :: Cache -> String -> Effect RawPackage
rawPackage cache dir = do
  rawHit <- beginShared cache.rawPackages dir
  case rawHit of
    Just value -> pure value
    Nothing -> do
      exists <- fileExists cache (dir <> "/package.json")
      v <- if not exists then pure MissingPackage
           else parsePackage dir
      finishShared cache.rawPackages dir v

packageInfo :: Cache -> Mode -> String -> String -> Effect Package
packageInfo cache mode dir path = do
  let req = request mode dir path
  hit <- beginShared cache.packages req
  case hit of
    Just value -> pure value
    Nothing -> do
      raw <- rawPackage cache dir
      finishShared cache.packages req (resolvePackage false mode raw path)

locate :: Cache -> String -> Effect Location
locate cache file = do
  hit <- beginShared cache.locations file
  case hit of
    Just value -> pure value
    Nothing -> do
      val <- case splitNormalized file of
        Just { dir, leaf } -> do
          cached <- lookupShared cache.dirs dir
          case cached of
            Just DirMissing -> pure { path: file, base: dir, directory: false }
            Just (DirOk listing) | not (Names.member leaf listing.exact) && not (hasCaseInsensitive leaf listing) ->
              pure { path: file, base: dir, directory: false }
            _ -> Project.locate file
        Nothing -> Project.locate file
      finishShared cache.locations file val
