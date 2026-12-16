module Typurs.Emit (emit) where

import Prelude
import Data.List (List(..))
import Data.List as List
import Data.Array as A
import Data.Set as Set
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Typurs.Parser.Cursor (Cursor, Dependency, Span, Specifier, stream, history)
import Typurs.References (referencedImports)
import Typurs.Scanner as S
import Typurs.SourceMap as SourceMap
import Typurs.Syntax (Stmt)

-- Both streams are in descending source order. Copy each retained span once,
-- keeping comments, literal spelling and trivia between runtime tokens.
emit :: Boolean -> Array Stmt -> Cursor -> { text :: String, mappings :: String }
emit wantMap body c =
  let deps = (history c).imports
      imports = case deps of
        Nil -> Nil
        _ -> map (importEdit s (referencedImports (history c) body)) (List.filter (\dep -> not dep.bare && not dep.forward) deps)
  in loop (S.end s (S.count s)) (history c).edits imports Nil Nil
  where
  s = stream c
  loop high edits imports parts changes = case edits, imports of
    Nil, Nil ->
      { text: joinWith "" (A.fromFoldable (Cons (S.slice s 0 high) parts))
      , mappings: if wantMap then SourceMap.mappings s changes else ""
      }
    Cons e es, Cons dep _ | e.lo > dep.lo -> loop e.lo es imports (retain high e parts) (record e changes)
    _, Cons e es -> loop e.lo edits es (retain high e parts) (record e changes)
    Cons e es, Nil -> loop e.lo es Nil (retain high e parts) (record e changes)
  record e changes = if wantMap then Cons e changes else changes
  retain high e parts =
    let suffix = Cons (S.slice s e.hi high) parts
    in if e.text == "" then suffix else Cons e.text suffix

importEdit :: S.Stream -> Set.Set String -> Dependency -> Span
importEdit s used d =
  let lo = S.start s d.first
      hi = S.end s d.last
      live = A.filter (\n -> not n.typeOnly && Set.member n.local used) d.names
      text
        | A.null live = ""
        | A.length live == A.length d.names = S.slice s lo hi
        | otherwise = "import " <> importClause live <> " from " <> S.lexeme s d.at <> ";"
  in { lo, hi, text }

-- Keep a default binding separate from named imports. This preserves the
-- source order and spelling of retained tokens when eliding type names.
importClause :: Array Specifier -> String
importClause live =
  let render n = if n.source == n.local then n.local else n.source <> " as " <> n.local
      named = A.filter (not <<< _.defaultImport) live
      group = "{ " <> joinWith ", " (map render named) <> " }"
  in case A.find _.defaultImport live of
    Just item -> if A.null named then item.local else item.local <> ", " <> group
    Nothing -> group
