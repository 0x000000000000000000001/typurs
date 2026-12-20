module Typurs.Package (Mode(..), Package, RawPackage(..), emptyPackage, parsePackage, resolvePackage, readPackage, readConfigPackage) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, split)
import Data.String.CodeUnits as U
import Effect (Effect)
import Typurs.Package.Version as Version
import Typurs.Project.Config (decode)
import Typurs.Scanner as S
import Typurs.System as IO

-- The resolution mode belongs to the importing file, not to the package
-- being resolved. In particular, .d.cts and .d.mts can follow different
-- dependency graphs inside the same package.
data Mode = Bundler | NodeImport | NodeRequire
derive instance eqMode :: Eq Mode

-- Nothing allows legacy lookup. Just [] means the exports map hides the path.
type Package =
  { types :: String, tsconfig :: String, main :: String, exports :: Maybe (Array String)
  , name :: String, imports :: Array String, esm :: Boolean, present :: Boolean }
type Entry = { key :: String, at :: Int }

data RawPackage
  = MissingPackage
  | ParsedPackage
      { stream :: S.Stream
      , types :: String
      , main :: String
      , tsconfig :: String
      , name :: String
      , esm :: Boolean
      , exportsAt :: Maybe Int
      , importsAt :: Maybe Int
      }

emptyPackage :: Package
emptyPackage =
  { types: "", tsconfig: "", main: "", exports: Nothing, name: "", imports: [], esm: false, present: false }

parsePackage :: String -> Effect RawPackage
parsePackage directory = do
  input <- IO.readText (directory <> "/package.json")
  if input.error /= "" then pure MissingPackage
  else do
    let s = S.scan input.text
        fields = if S.issueCode s == 0 && S.lexeme s 0 == "{" then entries s 0 else []
        field key = A.find (\e -> e.key == key) fields
        string key = fromMaybe "" (field key >>= \e -> decode (S.lexeme s e.at))
        typings = string "typings"
        exportsAt = case field "exports" of
          Just e | S.lexeme s e.at /= "null" -> Just e.at
          _ -> Nothing
        importsAt = map _.at (field "imports")
    pure (ParsedPackage
      { stream: s
      , types: if typings == "" then string "types" else typings
      , main: string "main"
      , tsconfig: string "tsconfig"
      , name: string "name"
      , esm: string "type" == "module"
      , exportsAt
      , importsAt
      })

resolvePackage :: Boolean -> Mode -> RawPackage -> String -> Package
resolvePackage _ _ MissingPackage _ = emptyPackage
resolvePackage config mode (ParsedPackage raw) subpath =
  let path = if subpath == "" then "." else "./" <> subpath
      exports = map (\at -> mapped mode raw.stream at path) raw.exportsAt
      imports = case raw.importsAt of
        Just at | U.take 1 subpath == "#" -> mapped mode raw.stream at subpath
        _ -> []
  in { types: raw.types, main: raw.main
     , tsconfig: if config then raw.tsconfig else ""
     , name: raw.name, exports, imports, esm: raw.esm, present: true }

readPackage :: Mode -> String -> String -> Effect Package
readPackage = inspect false

-- Config resolution always uses the CommonJS condition set, even when
-- the resulting compiler options select ESM for application imports.
readConfigPackage :: String -> String -> Effect Package
readConfigPackage = inspect true NodeRequire

inspect :: Boolean -> Mode -> String -> String -> Effect Package
inspect config mode directory subpath = do
  raw <- parsePackage directory
  pure (resolvePackage config mode raw subpath)

-- Inspect only direct children, with the project scanner and JSON string
-- decoder. Metadata such as scripts and dependencies can be arbitrarily
-- nested and stays in the token stream.
entries :: S.Stream -> Int -> Array Entry
entries s start = loop (start + 1) Nil
  where
  token = S.lexeme s
  object = token start == "{"
  close = if object then "}" else "]"
  loop i acc
    | token i == close = A.fromFoldable (List.reverse acc)
    | i >= S.count s = []
    | otherwise =
        let at = if object then i + 2 else i
            key = if object then decode (token i) else Just ""
            end = skip at 0
            next = if token end == "," then end + 1 else end
        in case key of
          Just name | (not object || token (i + 1) == ":") && end > at ->
            loop next (Cons { key: name, at } acc)
          _ -> []
  skip i depth
    | i >= S.count s = i
    | otherwise = case token i of
        "," | depth == 0 -> i
        "{" -> skip (i + 1) (depth + 1)
        "[" -> skip (i + 1) (depth + 1)
        t | t == "}" || t == "]" -> if depth == 0 then i else skip (i + 1) (depth - 1)
        _ -> skip (i + 1) depth

-- More specific subpath patterns win regardless of object order. Within a
-- condition object, however, eligible properties are tried in source order.
mapped :: Mode -> S.Stream -> Int -> String -> Array String
mapped mode s at path =
  let fields = if S.lexeme s at == "{" then entries s at else []
      internal = U.take 1 path == "#"
      resolve = targets mode internal s 0
      pattern e = case split (Pattern "*") e.key of
        [before, after]
          | U.startsWith (Pattern before) path && U.endsWith (Pattern after) path &&
            U.length path > U.length before + U.length after ->
              Just { at: e.at, prefix: U.length before, size: U.length e.key
                   , match: U.dropRight (U.length after) (U.drop (U.length before) path) }
        _ -> Nothing
      priority a b = compare b.prefix a.prefix <> compare b.size a.size
  in if not internal && not (A.any (\e -> U.take 1 e.key == ".") fields) then
       if path == "." then resolve "" at else []
     else case A.find (\e -> e.key == path) fields of
       Just e -> resolve "" e.at
       Nothing -> case A.head (A.sortBy priority (A.mapMaybe pattern fields)) of
         Nothing -> []
         Just e -> resolve e.match e.at

targets :: Mode -> Boolean -> S.Stream -> Int -> String -> Int -> Array String
targets mode internal s depth wildcard at
  | depth >= 64 = []
  | otherwise = case S.lexeme s at of
      "[" -> A.concatMap descend (entries s at)
      "{" -> A.concatMap descend (A.filter (active <<< _.key) (entries s at))
      raw -> case decode raw of
        Just path ->
          let local = U.take 2 path == "./"
              target = replaceAll (Pattern "*") (Replacement wildcard) path
              relative = if local then U.drop 2 target else target
              invalid part = part == ".." || part == "." || part == "node_modules" || part == ""
          in if (not local && not internal) || U.contains (Pattern "\\") relative ||
                A.any invalid (split (Pattern "/") relative)
             then [] else [target]
        _ -> []
  where
  active key = key == "types" || key == "default" ||
    (U.take 6 key == "types@" && Version.matches (U.drop 6 key)) ||
    (key == "node" && mode /= Bundler) ||
    (key == "import" && mode /= NodeRequire) || (key == "require" && mode == NodeRequire)
  descend e = targets mode internal s (depth + 1) wildcard e.at
