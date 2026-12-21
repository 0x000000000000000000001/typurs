module Typurs.AliasEmit (prepare) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Typurs.Checker (Binding)
import Typurs.Parser.Cursor (Cursor(..), Namespace(..))
import Typurs.References (referencedNames)
import Typurs.Scanner as S
import Typurs.Syntax (Expr(..), Stmt(..), Type(..))

-- Decide liveness in each lexical scope before the import elider and
-- namespace lowerer run. They see only the surviving value references.
prepare :: Boolean -> Array Binding -> Map.Map Int (Array Binding) -> Array Stmt -> Cursor ->
  { body :: Array Stmt, cursor :: Cursor }
prepare script bindings snapshots body cursor@(Cursor s i d keep f h)
  | not h.hasAliases = { body, cursor }
  | otherwise =
      let visit outer visible statements children =
            let nested (Namespace n) | n.ambient = { child: Namespace n, edits: Nil }
                nested (Namespace n) =
                  let childScope = visit false (fromMaybe [] (Map.lookup n.at snapshots)) n.body n.children
                  in { child: Namespace (n { body = childScope.body, children = childScope.children })
                     , edits: childScope.edits }
                inner = map nested children
                spaces = map _.child inner
                childEdits = List.concatMap _.edits inner
                aliases = A.mapMaybe (case _ of
                  ImportAlias a -> Just a
                  _ -> Nothing) statements
                values = Set.fromFoldable (map _.name (A.filter (not <<< _.typeOnly) visible))
                active = A.filter (\a -> Set.member a.name values) aliases
                link table a = Map.insert a.name a.root table
                links = foldl link Map.empty active
                references = referencedNames (Map.keys links) (if outer then h.clauses else Nil) statements spaces
                follow used key | Set.member key used = used
                follow used key = case Map.lookup key links of
                  Just target -> follow (Set.insert key used) target
                  _ -> used
                keepAlias used a
                  | outer && script || a.exported || Set.member a.name references = follow used a.name
                  | otherwise = used
                live = foldl keepAlias Set.empty active
                -- A namespace export is a live property. Let NamespaceEmit
                -- lower it like a public var, including subsequent reads.
                lower (ImportAlias a) | Set.member a.name live =
                  Var a.at "var" a.name TInfer (Identifier (a.at + 2) a.root)
                lower stmt@(ImportAlias a) | not outer && a.exported = stmt
                lower (ImportAlias _) = Block []
                lower stmt = stmt
                edit a | Set.member a.name live =
                  if not outer && a.exported then { lo: S.start s a.first, hi: S.end s (a.at - 1), text: "" }
                  else { lo: S.start s (a.at - 1), hi: S.end s (a.at - 1), text: "var" }
                edit a = { lo: S.start s a.first, hi: S.end s a.last, text: "" }
            in { body: if A.null aliases then statements else map lower statements
               , children: spaces
               , edits: List.fromFoldable (map edit aliases) <> childEdits }
          result = visit true bindings body h.namespaces
          edits = List.sortBy (\a b -> compare b.lo a.lo) (result.edits <> h.edits)
      in { body: result.body, cursor: Cursor s i d keep f (h { edits = edits, namespaces = result.children }) }
