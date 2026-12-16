module Typurs.Parser.Modules (importDecl, exportList, defaultClause, internalName) where

import Prelude
import Data.Array as A
import Typurs.Parser.Cursor
import Typurs.Parser.Types (propertyName)
import Typurs.Syntax (Stmt(..))

-- An explicit type import disappears in JavaScript, but still contributes a
-- module edge to the checker. A bare side-effect import always survives.
importDecl :: Cursor -> Parsed Stmt
importDecl start =
  let c = next start
      only = token c == "type" && peek c /= "from" && peek c /= ","
      head = if only then next c else c
      bare = kind c == "string"
      named a = if token a == "{" then separated "}" (specifier only) (next a)
                else done [] (unsupported "namespace imports" a)
      names
        | bare = done [] c
        | kind head == "identifier" =
            let first = { at: index head, source: "default", local: token head, typeOnly: only, defaultImport: true }
                more = if peek head == "," then named (next (next head)) else done [] (name head)
            in done (A.cons first more.node) more.rest
        | otherwise = named head
      path = if bare then c else expect "from" names.rest
      after = pathEnd path
      dep = { at: index path, path: propertyName path, names: names.node
            , first: index start, last: index after - 1, bare, forward: false }
  in done (Block []) (addImport dep after)

pathEnd :: Cursor -> Cursor
pathEnd path =
  if kind path == "string" then semi (next path) else problem 1141 "String literal expected." path

-- A direct re-export creates an edge without introducing any name that can
-- be used in local source. Its private slot belongs to just this specifier.
internalName :: Specifier -> String
internalName spec = "@export" <> show spec.at

exportList :: Cursor -> Parsed Stmt
exportList start =
  let only = peek start == "type"
      open = eat "type" (next start)
      names = separated "}" (specifier only) (expect "{" open)
      forward = token names.rest == "from"
      path = next names.rest
      after = if forward then pathEnd path else semi names.rest
      clause = { first: index start, last: index after - 1, from: if forward then index path else -1, names: names.node }
      imported spec = spec { local = internalName spec }
      dep = { at: index path, path: propertyName path, names: map imported names.node
            , first: clause.first, last: clause.last, bare: false, forward: true }
  in done (Block []) (addClause clause (if forward then addImport dep after else after))

defaultClause :: Cursor -> Cursor -> Cursor -> Cursor
defaultClause start id after =
  let spec = { at: index id, source: token id, local: "default", typeOnly: false, defaultImport: false }
  in addClause { first: index start, last: index after - 1, names: [spec], from: -2 } after

specifier :: Boolean -> Cursor -> Parsed Specifier
specifier only c =
  let marker = token c == "type" && peek c /= "as" && peek c /= "," && peek c /= "}"
      first = if marker then next c else c
      a = name first
      renamed = token a == "as"
      local = if renamed then next a else first
      end = if renamed then name local else a
      item = { at: index first, source: token first, local: token local, typeOnly: only || marker, defaultImport: false }
  in done item end
