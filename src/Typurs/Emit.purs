module Typurs.Emit (emit) where

import Prelude
import Data.List (List(..))
import Data.List as List
import Data.Array as A
import Data.Set as Set
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Typurs.Parser.Cursor (Cursor, Dependency, Span, Specifier, stream, history)
import Typurs.NamespaceEmit as NamespaceEmit
import Typurs.References (referencedImports)
import Typurs.Scanner as S
import Typurs.SourceMap as SourceMap
import Typurs.Syntax (Stmt)

-- Both streams are in descending source order. Copy each retained span once,
-- keeping comments, literal spelling and trivia between runtime tokens.
emit :: Boolean -> Boolean -> Array Stmt -> Cursor -> { text :: String, mappings :: String }
emit node wantMap body c =
  let deps = (history c).imports
      imports = case deps of
        Nil -> Nil
        _ -> map (importEdit node s (referencedImports (history c) body)) (List.filter (\dep -> not dep.bare && not dep.forward) deps)
  in loop (S.end s (S.count s)) (NamespaceEmit.edits s body (history c).namespaces (history c).edits) imports Nil Nil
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

importEdit :: Boolean -> S.Stream -> Set.Set String -> Dependency -> Span
importEdit node s used d =
  let lo = S.start s d.first
      hi = S.end s d.last
      live = A.filter (\n -> not n.typeOnly && Set.member n.local used) d.names
      text
        | A.null live = ""
        | [spec] <- live, spec.source == "=" = if node then requireCall s d spec.local else ""
        | A.length live == A.length d.names = S.slice s lo hi
        | otherwise = "import " <> importClause live <> " from " <> S.lexeme s d.at <> ";"
  in { lo, hi, text }

-- Node ESM import assignments must use require resolution even when
-- the package exports a different binding under its "import" condition.
requireCall :: S.Stream -> Dependency -> String -> String
requireCall s dep local =
  let fresh candidate i
        | i >= S.count s = candidate
        | S.lexeme s i == candidate = fresh (candidate <> "_") 0
        | otherwise = fresh candidate (i + 1)
      helper = fresh ("__createRequire" <> show dep.first) 0
      exported = if S.lexeme s dep.first == "export" then "export " else ""
  in "import { createRequire as " <> helper <> " } from \"module\";\n" <> exported <> "const " <> local <>
     " = " <> helper <> "(import.meta.url)(" <> S.lexeme s dep.at <> ");"

-- Keep a default binding separate from named imports. This preserves the
-- source order and spelling of retained tokens when eliding type names.
importClause :: Array Specifier -> String
importClause live =
  let render n = if n.source == n.local then n.local else n.source <> " as " <> n.local
      named = A.filter (not <<< _.defaultImport) live
      group = case named of
        [n] | n.source == "*" -> "* as " <> n.local
        _ -> "{ " <> joinWith ", " (map render named) <> " }"
  in case A.find _.defaultImport live of
    Just item -> if A.null named then item.local else item.local <> ", " <> group
    Nothing -> group
