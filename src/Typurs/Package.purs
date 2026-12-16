module Typurs.Package (Package, readPackage) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), Replacement(..), replaceAll, split)
import Data.String.CodeUnits as U
import Effect (Effect)
import Typurs.Project.Config (decode)
import Typurs.Scanner as S
import Typurs.System as IO

-- Nothing allows legacy lookup. Just [] means the exports map hides the path.
type Package = { types :: String, main :: String, exports :: Maybe (Array String), esm :: Boolean }
type Entry = { key :: String, at :: Int }

readPackage :: String -> String -> Effect Package
readPackage directory subpath = do
  input <- IO.readText (directory <> "/package.json")
  if input.error /= "" then pure { types: "", main: "", exports: Nothing, esm: false }
  else do
    let s = S.scan input.text
        fields = if S.issueCode s == 0 && S.lexeme s 0 == "{" then entries s 0 else []
        field key = A.find (\e -> e.key == key) fields
        string key = fromMaybe "" (field key >>= \e -> decode (S.lexeme s e.at))
        typings = string "typings"
        exports = case field "exports" of
          Just e | S.lexeme s e.at /= "null" -> Just (exported s e.at subpath)
          _ -> Nothing
    pure { types: if typings == "" then string "types" else typings, main: string "main"
         , exports, esm: string "type" == "module" }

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
exported :: S.Stream -> Int -> String -> Array String
exported s at subpath =
  let fields = if S.lexeme s at == "{" then entries s at else []
      path = if subpath == "" then "." else "./" <> subpath
      pattern e = case split (Pattern "*") e.key of
        [before, after]
          | U.startsWith (Pattern before) path && U.endsWith (Pattern after) path &&
            U.length path > U.length before + U.length after ->
              Just { at: e.at, prefix: U.length before, size: U.length e.key
                   , match: U.dropRight (U.length after) (U.drop (U.length before) path) }
        _ -> Nothing
      priority a b = compare b.prefix a.prefix <> compare b.size a.size
  in if not (A.any (\e -> U.take 1 e.key == ".") fields) then
       if subpath == "" then targets s 0 "" at else []
     else case A.find (\e -> e.key == path) fields of
       Just e -> targets s 0 "" e.at
       Nothing -> case A.head (A.sortBy priority (A.mapMaybe pattern fields)) of
         Nothing -> []
         Just e -> targets s 0 e.match e.at

targets :: S.Stream -> Int -> String -> Int -> Array String
targets s depth wildcard at
  | depth >= 64 = []
  | otherwise = case S.lexeme s at of
      "[" -> A.concatMap descend (entries s at)
      "{" -> A.concatMap descend (A.filter (\e -> A.elem e.key ["types", "import", "default"]) (entries s at))
      raw -> case decode raw of
        Just path | U.take 2 path == "./" ->
          let relative = replaceAll (Pattern "*") (Replacement wildcard) (U.drop 2 path)
              invalid part = part == ".." || part == "." || part == "node_modules" || part == ""
          in if U.contains (Pattern "\\") relative || A.any invalid (split (Pattern "/") relative)
             then [] else [relative]
        _ -> []
  where
  descend e = targets s (depth + 1) wildcard e.at
