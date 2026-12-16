module Typurs.Exports (resolve, clauseText) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String (joinWith)
import Typurs.Checker (Binding)
import Typurs.Parser.Cursor (Cursor(..), ExportClause, Specifier)
import Typurs.Parser.Modules (internalName)
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic)

-- Resolve a named export only after checking the whole file. This allows
-- forward declarations and erases re-exported interfaces at runtime.
resolve :: Boolean -> Array Binding -> Array Binding -> Cursor ->
  { cursor :: Cursor, aliases :: Array Specifier, errors :: Array Diagnostic }
resolve checking imports locals c@(Cursor s i d keep h) = case h.clauses of
  Nil -> { cursor: c, aliases: [], errors: [] }
  _ ->
    let all = imports <> locals
        resolveName clause spec =
          let source = if clause.from < 0 then spec.source else internalName spec
              matches = A.filter (\b -> b.name == source) all
              typeOnly = spec.typeOnly || (checking && not (A.null matches) && A.all _.typeOnly matches)
              missing = checking && clause.from < 0 && A.null matches
              error = { at: spec.at, code: 2304, message: "Cannot find name '" <> source <> "'." }
          in { spec: spec { typeOnly = typeOnly }, alias: spec { source = source }
             , errors: if missing then [error] else [] }
        resolveClause clause =
          let resolved = map (resolveName clause) clause.names
              updated = clause { names = map _.spec resolved }
              runtime = A.filter (not <<< _.typeOnly) updated.names
              edit
                | not keep || A.length runtime == A.length clause.names = Nothing
                | otherwise =
                    let text = if A.null runtime then "" else clauseText s (updated { names = runtime })
                    in Just { lo: S.start s clause.first, hi: S.end s clause.last, text }
          in { updated, edit, aliases: map _.alias resolved, errors: A.concatMap _.errors resolved }
        results = map resolveClause h.clauses
        edits = List.mapMaybe _.edit results
        merged = if List.null edits then h.edits
                 else List.sortBy (\a b -> compare b.lo a.lo) (edits <> h.edits)
        array = A.fromFoldable results
        cursor = Cursor s i d keep (h { clauses = map _.updated results, edits = merged })
    in { cursor, aliases: A.concatMap _.aliases array, errors: A.concatMap _.errors array }

clauseText :: S.Stream -> ExportClause -> String
clauseText s clause =
  let spec n = (if n.typeOnly then "type " else "") <> n.source <>
        (if n.source == n.local then "" else " as " <> n.local)
      suffix = if clause.from < 0 then "" else " from " <> S.lexeme s clause.from
  in "export { " <> joinWith ", " (map spec clause.names) <> " }" <> suffix <> ";"
