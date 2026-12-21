module Typurs.Lookup (Cache, Table, IdTable, Location, DirListing, DirState(..), create, freeze, freezeWithIds, fork, mergeInto, memo, request, canonical, dirEntries, listingHasPackage, fileExists, firstExisting, dirHasPackage, formatModuleId, moduleId, rawPackage, packageInfo, locate) where

import Prelude
import Data.Array as A
import Data.Char (toCharCode)
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), contains, toLower)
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
type DirListing = { exact :: Names.Index Int, lower :: Names.Index Unit, names :: Array String }
data DirState = DirOk DirListing | DirMissing | DirOther
type Cache =
  { files :: Table (Maybe String)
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
  pure { files, mappings, scopes, rawPackages, packages, paths, exists, locations, dirs, ids: { seed: Names.fromPairs [], table: idTable, next: idNext } }

-- Snapshot shared concurrent tables into lock-free read-only maps so
-- subsequent parallel checking phases hit cached resolutions without locks.
freeze :: Cache -> Effect Cache
freeze cache = freezeWithIds cache cache.ids.seed (-1)

freezeWithIds :: Cache -> Names.Index String -> Int -> Effect Cache
freezeWithIds cache seedIds nextId = do
  when (nextId >= 0) (Ref.write nextId cache.ids.next)
  files <- freezeShared cache.files
  mappings <- freezeShared cache.mappings
  scopes <- freezeShared cache.scopes
  rawPackages <- freezeShared cache.rawPackages
  packages <- freezeShared cache.packages
  paths <- freezeShared cache.paths
  exists <- freezeShared cache.exists
  locations <- freezeShared cache.locations
  dirs <- freezeShared cache.dirs
  idTable <- freezeShared cache.ids.table
  pure { files, mappings, scopes, rawPackages, packages, paths, exists, locations, dirs
       , ids: { seed: seedIds, table: idTable, next: cache.ids.next } }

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
splitNormalized path
  | CU.take 1 path /= "/" || CU.length path <= 1 || CU.takeRight 1 path == "/" = Nothing
  | contains (Pattern "\\") path || contains (Pattern "//") path
      || contains (Pattern "/./") path || contains (Pattern "/../") path = Nothing
  | otherwise = case CU.lastIndexOf (Pattern "/") path of
      Nothing -> Nothing
      Just idx ->
        let dir = if idx == 0 then "/" else CU.take idx path
            leaf = CU.drop (idx + 1) path
        in if leaf == "" || leaf == "." || leaf == ".." then Nothing
           else Just { dir, leaf }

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

toLowerFast :: String -> String
toLowerFast s =
  let len = CU.length s
      needsLower i
        | i >= len = false
        | otherwise = case CU.charAt i s of
            Nothing -> false
            Just ch ->
              let c = toCharCode ch
              in (c >= 65 && c <= 90) || c >= 128 || needsLower (i + 1)
  in if needsLower 0 then toLower s else s

dirEntries :: Cache -> String -> Effect DirState
dirEntries cache dir = do
  hit <- beginShared cache.dirs dir
  if hit.found then pure hit.value
  else do
    res <- IO.readDir dir
    val <- if res.status == 1 then pure DirMissing
      else if res.status /= 0 then pure DirOther
      else
        let exact = Names.fromPairs (A.zipWith Tuple res.names res.kinds)
            lower = Names.fromPairs (map (\nm -> Tuple (toLowerFast nm) unit) res.names)
        in pure (DirOk { exact, lower, names: res.names })
    finishShared cache.dirs dir val

canonicalDir :: Cache -> String -> Effect String
canonicalDir cache dir = do
  hit <- beginShared cache.paths dir
  if hit.found then pure hit.value
  else do
    val <- if dir == "/" then pure "/"
      else case splitNormalized dir of
        Just { dir: parent, leaf } | not (directProbeOnly parent leaf) -> do
          cached <- lookupShared cache.dirs parent
          if cached.found then case cached.value of
            DirOk listing | Names.lookup leaf listing.exact == Just 2 -> do
              canonParent <- canonicalDir cache parent
              pure (joinChild canonParent leaf)
            _ -> IO.canonical dir
          else IO.canonical dir
        _ -> IO.canonical dir
    finishShared cache.paths dir val

canonical :: Cache -> String -> Effect String
canonical cache file = do
  hit <- beginShared cache.paths file
  if hit.found then pure hit.value
  else do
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
hasCaseInsensitive leaf listing = Names.member (toLowerFast leaf) listing.lower

memoExists :: Cache -> String -> Effect Boolean
memoExists cache file = do
  hit <- beginShared cache.exists file
  if hit.found then pure hit.value
  else do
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
        if cached.found then checkDirState cache file leaf cached.value
        else memoExists cache file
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
            ok <- if cached.found then checkDirState cache file leaf cached.value
                  else memoExists cache file
            if ok then pure (Just file) else go (i + 1) lastDir lastState
        | otherwise -> do
            ds <- dirEntries cache dir
            ok <- checkDirState cache file leaf ds
            if ok then pure (Just file) else go (i + 1) dir ds

listingHasPackage :: DirListing -> String -> Boolean -> Boolean
listingHasPackage listing entry dirOnly =
  let low = toLowerFast entry
      lower = listing.lower
  in Names.member low lower || (not dirOnly &&
       (Names.member (low <> ".d.ts") lower
         || Names.member (low <> ".ts") lower
         || Names.member (low <> ".js") lower
         || Names.member (low <> ".d.mts") lower
         || Names.member (low <> ".mts") lower
         || Names.member (low <> ".mjs") lower
         || Names.member (low <> ".d.cts") lower
         || Names.member (low <> ".cts") lower
         || Names.member (low <> ".cjs") lower))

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
    if hit.found then pure hit.value
    else do
      n <- Ref.modify (_ + 1) cache.ids.next
      finishShared cache.ids.table path (formatModuleId (n - 1) path)

rawPackage :: Cache -> String -> Effect RawPackage
rawPackage cache dir = do
  rawHit <- beginShared cache.rawPackages dir
  if rawHit.found then pure rawHit.value
  else do
    exists <- fileExists cache (dir <> "/package.json")
    v <- if not exists then pure MissingPackage
         else parsePackage dir
    finishShared cache.rawPackages dir v

packageInfo :: Cache -> Mode -> String -> String -> Effect Package
packageInfo cache mode dir path = do
  let req = request mode dir path
  hit <- beginShared cache.packages req
  if hit.found then pure hit.value
  else do
    raw <- rawPackage cache dir
    finishShared cache.packages req (resolvePackage false mode raw path)

locate :: Cache -> String -> Effect Location
locate cache file = do
  hit <- beginShared cache.locations file
  if hit.found then pure hit.value
  else do
    val <- case splitNormalized file of
      Just { dir, leaf } -> do
        cached <- lookupShared cache.dirs dir
        if cached.found then case cached.value of
          DirMissing -> pure { path: file, base: dir, directory: false }
          DirOk listing | not (Names.member leaf listing.exact) && not (hasCaseInsensitive leaf listing) ->
            pure { path: file, base: dir, directory: false }
          _ -> Project.locate file
        else Project.locate file
      Nothing -> Project.locate file
    finishShared cache.locations file val
