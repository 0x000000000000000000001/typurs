module Typurs.NamespaceEmit (edits) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (Namespace(..), Span)
import Typurs.References (namespaceSites)
import Typurs.Scanner as S
import Typurs.Pattern (bindings)
import Typurs.Syntax (Stmt(..))

-- Collect all public value names before lowering. A function in an earlier
-- block can close over exported members of a later reopening.
type Table = Map.Map String (Set.Set String)

path :: String -> String -> String
path parent name = parent <> "." <> name

collect :: String -> Table -> Namespace -> Table
collect parent table (Namespace n)
  | n.ambient = table
  | otherwise =
      let key = path parent n.name
          nested (Namespace c) = if c.exported && Members.instantiated c then Just c.name else Nothing
          names = Set.intersection (Members.exports n) (Map.keys (Members.kinds n.body))
          children = Set.fromFoldable (List.mapMaybe nested n.children)
          next = Map.insertWith Set.union key (Set.union names children) table
      in foldl (collect key) next n.children

-- Preserve the scanner's original source ranges. A type-only namespace
-- erases its entire body, subsuming the parser edits for its members.
edits :: S.Stream -> Array Stmt -> List Namespace -> List Span -> List Span
edits s body spaces previous
  | not (any (\(Namespace n) -> not n.ambient) spaces) = previous
  | otherwise =
      let names = foldl (collect "") Map.empty spaces
          tokens = Set.fromFoldable (map (S.lexeme s) (A.range 0 (S.count s - 1)))
          fresh word = if Set.member word tokens then fresh (word <> "_") else word
          span first last text = { lo: S.start s first, hi: S.end s last, text }
          insert at text = { lo: S.end s at, hi: S.end s at, text }
          scope parent receiver outer statements declarations =
            let seen = Map.keys (Members.kinds statements)
                block state item@(Namespace n)
                  | n.ambient = state
                  | not (Members.instantiated n) = state { out = Cons (span n.first n.last "") state.out }
                  | otherwise =
                      let out = lower parent receiver outer state.seen n.first "" "" item
                      in { seen: Set.insert n.name state.seen, out: out <> state.out }
            in (foldl block { seen, out: Nil } (List.reverse declarations)).out
          lower parent receiver outer seen first prefix suffix (Namespace n) =
            let key = path parent n.name
                alias = fresh ("__ns" <> show n.at)
                target = if receiver /= "" && n.exported then receiver <> "." <> n.name else n.name
                assign = if target == n.name then "" else n.name <> " = "
                binding
                  | Set.member n.name seen = ""
                  | receiver == "" && n.exported = "export var " <> n.name <> ";\n"
                  | otherwise = "var " <> n.name <> ";\n"
                opening = prefix <> binding <> "(function (" <> alias <> ") {\n"
                closing = "\n})(" <> assign <> target <> " || (" <> target <> " = {}));" <> suffix
                public = Members.exports n
                members = fromMaybe Set.empty (Map.lookup key names)
                add acc name = Map.insert name (alias <> "." <> name) acc
                candidates = foldl add outer members
                exportedVar storage name = A.elem storage ["const", "let", "var"] && Set.member name public
                hide acc d = if d.storage == "type" || exportedVar d.storage d.name then acc else Map.delete d.name acc
                hidden = foldl hide candidates (A.concatMap Members.declared n.body)
                available = foldl (\acc (Namespace c) -> Map.delete c.name acc) hidden n.children
                -- Exported variables live directly on the namespace object,
                -- so reads and writes stay live across closures and blocks.
                variable = case _ of
                  Var at storage name _ _ | exportedVar storage name ->
                    let replace = span at at (alias <> "." <> name)
                    in if S.lexeme s (at - 1) == storage then [span (at - 2) (at - 1) "", replace] else [replace]
                  _ -> []
                visit = case _ of
                  Var _ storage name _ value | exportedVar storage name -> Expression value
                  Destructure storage pattern _ value | A.any (exportedVar storage <<< _.name) (bindings pattern) ->
                    Block [Expression pattern, Expression value]
                  stmt -> stmt
                rewrite site =
                  let ref = fromMaybe site.name (Map.lookup site.name available)
                      value = if site.shorthand then site.name <> ": " <> ref else ref
                  in span site.at site.at value
                references = map rewrite (namespaceSites (Map.keys available) (map visit n.body))
                -- A binding pattern becomes a parenthesized assignment to
                -- namespace properties. Keep surrounding declarator commas.
                publish m | m.name == "" =
                  let firstToken = if A.elem (S.lexeme s (m.first - 1)) ["let", "var", "const"] then m.first - 2 else m.first
                      begin = { lo: S.start s firstToken, hi: S.start s m.first, text: "(" }
                      last = if S.lexeme s m.last == ";" then m.last - 1 else m.last
                  in Cons begin (Cons (insert last ")") Nil)
                publish m =
                  let exported = insert m.last ("\n" <> alias <> "." <> m.name <> " = " <> m.name <> ";")
                  in if S.lexeme s (m.first + 1) == "enum" then Cons exported Nil
                     else Cons (span m.first m.first "") (Cons exported Nil)
            in case n.children of
              Cons child@(Namespace c) Nil | c.dotted ->
                lower key alias available Set.empty first opening closing child
              _ ->
                Cons (span first n.open opening) (Cons (span n.last n.last closing)
                  (List.concatMap publish n.members <> List.fromFoldable (A.concatMap variable n.body)
                   <> references <> scope key alias available n.body n.children))
          generated = scope "" "" Map.empty body spaces
          order a b = compare a.lo b.lo <> compare a.hi b.hi
          retain state e
            | e.lo < state.high = state
            | otherwise = { high: e.hi, out: Cons e state.out }
      in (foldl retain { high: 0, out: Nil } (List.sortBy order (generated <> previous))).out
