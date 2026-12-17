module Typurs.Project.Paths (Rule, Entry, Issue, Site, site, skipValue, parse, usable, render, removed, target, compile, candidates, eligible) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split, toLower)
import Data.String.CodeUnits as U
import Typurs.Scanner as S

-- Positions are needed only while composing configs. Keep compiler
-- options transferable across workers using strings, arrays and flags.
type Site = { file :: String, index :: Int, position :: String }
type Issue = { site :: Site, code :: Int, message :: String }
type Entry = { name :: String, targets :: Array String, issues :: Array Issue }
type Rule =
  { prefix :: String, suffix :: String, exact :: Boolean
  , targets :: Array { base :: String, text :: String } }

site :: String -> S.Stream -> Int -> Site
site file s index = { file, index, position: S.position s index }

eligible :: String -> Boolean
eligible text = text /= "." && text /= ".." && not (A.elem (U.take 2 text) ["./", ".\\"]) &&
  not (A.elem (U.take 3 text) ["../", "..\\"])

template :: String -> Boolean
template text = toLower (U.take 12 text) == "$" <> "{configdir}"

absolute :: String -> Boolean
absolute text = A.elem (U.take 1 text) ["/", "\\"] || A.elem (U.take 2 (U.drop 1 text)) [":/", ":\\"] ||
  U.contains (Pattern "://") text

manyStars :: String -> Boolean
manyStars text = U.indexOf (Pattern "*") text /= U.lastIndexOf (Pattern "*") text

-- Skip a value with the wrong shape, including nested objects and arrays,
-- so other compiler options still apply after a TS5024 diagnostic.
skipValue :: S.Stream -> Int -> Int
skipValue s start = skip start 0
  where
  skip i depth
    | i >= S.count s = i
    | token i == "[" || token i == "{" = skip (i + 1) (depth + 1)
    | depth == 0 = i + 1
    | token i == "]" || token i == "}" = if depth == 1 then i + 1 else skip (i + 1) (depth - 1)
    | otherwise = skip (i + 1) depth
  token = S.lexeme s

-- TypeScript discards non-string substitutions. Keep token positions
-- separately because diagnostics index the original JSON array.
parse :: (String -> Maybe String) -> String -> S.Stream -> Int ->
  { entries :: Array Entry, next :: Int, issues :: Array Issue, syntax :: String }
parse decode file s first =
  let token = S.lexeme s
      issue at code message = { site: site file s at, code, message }
      result items next syntax = { entries: A.fromFoldable (List.reverse items), next, syntax, issues: [] }
      entry at name sites =
        let value = at + 2
            keys = A.fromFoldable (List.reverse sites)
            targets = A.mapMaybe (decode <<< token) keys
            pattern = "Substitutions for pattern '" <> name <> "' "
            keyIssue = if manyStars name then [issue at 5061 ("Pattern '" <> name <> "' can have at most one '*' character.")] else []
            shape
              | token value /= "[" || not (A.null keys) && A.all (\k -> token k == "null") keys =
                  [issue value 5063 (pattern <> "should be an array.")]
              | A.null targets = [issue value 5066 (pattern <> "shouldn't be an empty array.")]
              | otherwise = []
            validate i text =
              let pos = fromMaybe value (A.index keys i)
                  bad = if manyStars text then [issue pos 5062 ("Substitution '" <> text <> "' in pattern '" <> name <> "' can have at most one '*' character.")] else []
              in if eligible text && not (template text || absolute text)
                 then A.snoc bad (issue pos 5090 "Non-relative paths are not allowed. Did you forget a leading './'?") else bad
        in { name, targets, issues: keyIssue <> shape <> A.concat (A.mapWithIndex validate targets) }
      fields i items
        | token i == "}" = result items (i + 1) ""
        | otherwise = case decode (token i) of
            Just name | token (i + 1) == ":" ->
              let value = i + 2
                  finish keys after =
                    let items' = Cons (entry i name keys) items
                    in case token after of
                      "," -> fields (after + 1) items'
                      "}" -> result items' (after + 1) ""
                      _ -> result items after "Expected ',' or '}'."
                  array j keys
                    | token j == "]" = finish keys (j + 1)
                    | otherwise =
                        let next = skipValue s j
                        in case token next of
                          "," -> array (next + 1) (Cons j keys)
                          "]" -> finish (Cons j keys) (next + 1)
                          _ -> result items next "Expected ',' or ']'."
              in if token value == "[" then array (value + 1) Nil else finish Nil (skipValue s value)
            _ -> result items i "Expected a path pattern and ':'."
  in case token first of
    "{" -> fields (first + 1) Nil
    "null" -> result Nil (first + 1) ""
    _ -> { entries: [], next: skipValue s first, syntax: ""
         , issues: [issue first 5024 "Compiler option 'paths' requires a value of type object."] }

-- A child replaces the whole table, even when it supplies {} or null.
-- Only the winning table receives pattern diagnostics. Wrong option
-- shapes are parse errors and survive replacement of the parent option.
usable :: Array Entry -> Array Entry
usable entries = A.reverse (A.nubBy (\a b -> compare a.name b.name) (A.reverse entries))

render :: String -> Site -> Array Issue -> Array Issue -> Array { file :: String, errors :: Array String }
render root anchor parsed effective =
  let locate d | d.site.file /= root = d { site = anchor }
      locate d = d
      order a b = compare a.site.file b.site.file <> compare a.site.index b.site.index <> compare a.code b.code <> compare a.message b.message
      text d =
        let prefix = if d.site.file == "" then "" else d.site.file <> "(" <> d.site.position <> "): "
        in { file: d.site.file, errors: [prefix <> "error TS" <> show d.code <> ": " <> d.message] }
  in A.nub (map text (A.sortBy order (parsed <> map locate effective)))

-- baseUrl has been removed. The migration hint is relative to the final
-- project, even when the option originated in an inherited file.
removed :: String -> String -> Site -> Issue
removed root path pos =
  let parts = split (Pattern "/")
      relative left right = case A.uncons left, A.uncons right of
        Just a, Just b | a.head == b.head -> relative a.tail b.tail
        _, _ -> joinWith "/" (A.replicate (A.length left) ".." <> right <> ["*"])
      sub = relative (parts root) (parts path)
      hint = if eligible sub then "./" <> sub else sub
  in { site: pos, code: 5102, message: "Option 'baseUrl' has been removed. Please remove it from your configuration.\n  Use '\"paths\": {\"*\": [" <> show hint <> "]}' instead." }

target :: String -> String -> String -> { base :: String, text :: String }
target root declared text
  | template text = { base: root, text: if U.take 12 text == "$" <> "{configDir}" then "./" <> U.drop 12 text else text }
  | otherwise = { base: declared, text }

compile :: String -> String -> Entry -> Rule
compile root declared entry =
  let targets = map (target root declared) entry.targets
  in case U.indexOf (Pattern "*") entry.name of
    Nothing -> { prefix: entry.name, suffix: "", exact: true, targets }
    Just i -> { prefix: U.take i entry.name, suffix: U.drop (i + 1) entry.name, exact: false, targets }

-- An exact match wins over every pattern. Among matching patterns only
-- the longest prefix before '*' matters, with config order breaking ties.
-- A miss in that mapping falls back to normal resolution, never another key.
candidates :: Array Rule -> String -> Array { base :: String, text :: String, explicit :: Boolean }
candidates rules name =
  let size = U.length name
      choose best rule
        | Just current <- best, current.exact = best
        | rule.exact = if rule.prefix == name then Just rule else best
        | Just current <- best, U.length current.prefix >= U.length rule.prefix = best
        | size < U.length rule.prefix + U.length rule.suffix = best
        | U.take (U.length rule.prefix) name /= rule.prefix || U.takeRight (U.length rule.suffix) name /= rule.suffix = best
        | otherwise = Just rule
  in case foldl choose Nothing rules of
    Nothing -> []
    Just rule ->
      let capture = U.dropRight (U.length rule.suffix) (U.drop (U.length rule.prefix) name)
          expand t =
            let text = case U.indexOf (Pattern "*") t.text of
                  Nothing -> t.text
                  Just i -> U.take i t.text <> capture <> U.drop (i + 1) t.text
                explicit = A.elem (U.takeRight 3 t.text) [".ts", ".js"] ||
                  A.elem (U.takeRight 4 t.text) [".mts", ".cts", ".mjs", ".cjs"]
            in { base: t.base, text, explicit }
      in map expand rule.targets
