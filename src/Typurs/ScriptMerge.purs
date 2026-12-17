module Typurs.ScriptMerge (Site, collect, moduleSites, validate) where

import Prelude
import Typurs.CommentDirectives (Issue)
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Typurs.Check.Bindings (valueConflict)
import Typurs.Checker (Binding)
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (History, Namespace(..), NamespaceInfo)
import Typurs.Scanner as S
import Typurs.Syntax (Stmt(..))

-- Positions belong to each declaration's file, not to the file in which
-- a merge is discovered. A skipped declaration can still cause an error
-- in another file, as can the implicit prototype of a class.
type Site =
  { key :: String, offset :: Int, position :: String, skip :: Boolean, part :: Int
  , path :: String, name :: String, kind :: String }

-- An ambient namespace has no emitter, but its members can still declare
-- a value. A namespace containing only types contributes no such value.
hasValue :: NamespaceInfo -> Boolean
hasValue n = A.any value n.body || any (\(Namespace child) -> hasValue child) n.children
  where
  value (Alias _ _ _ _ _) = false
  value (ImportAlias a) = a.exported
  value (Block []) = false
  value _ = true

collect :: String -> String -> S.Stream -> Boolean -> (String -> Boolean) -> Array Stmt -> List Namespace -> Array Site
collect key file s skip = scope ""
  where
  scope prefix visible body spaces =
    let site name at kind =
          { key, name, kind, offset: S.start s at, skip, part: -1, path: prefix <> name
          , position: file <> "(" <> S.positionAt s (S.start s at) <> "): error TS" }
        member m
          | m.storage == "import" || not (visible m.name) = []
          | otherwise =
              let own = site m.name m.at m.storage
              in if m.storage == "class" || m.storage == "ambient-class" then
                   [own, own { path = own.path <> ".prototype", name = "prototype", kind = "prototype", skip = true }]
                 else [own]
        declaration = case _ of
          Alias at name _ _ isInterface | visible name && S.lexeme s (at - 1) /= "enum" ->
            [site name at (if isInterface then "interface" else "type")]
          Alias _ _ _ _ _ -> []
          cls@(Class c) | visible c.name ->
            let field m = (site m.name m.at "static") { path = prefix <> c.name <> "." <> m.name }
            in A.concatMap member (Members.declared cls) <> map field (A.filter _.isStatic c.members)
          stmt -> A.concatMap member (Members.declared stmt)
        space (Namespace n)
          | not (visible n.name) = []
          | otherwise =
              let kind
                    | not (hasValue n) = "erased"
                    | n.ambient = "ambient-namespace"
                    | otherwise = "namespace"
                  names = Members.exports n
                  exported name = (n.ambient && List.null n.clauses) || Set.member name names
              in A.cons (site n.name n.at kind) (scope (prefix <> n.name <> ".") exported n.body n.children)
    in A.concatMap declaration body <> A.concatMap space (A.fromFoldable (List.reverse spaces))

-- Export clauses expose the alias, not the declaration it names. Use the
-- checked public bindings to omit type-only exports from value conflicts.
moduleSites :: String -> String -> S.Stream -> Boolean -> History -> Array Stmt -> Array Binding -> Array Site
moduleSites key file s skip h body bindings =
  let values = Set.fromFoldable (map _.name (A.filter (not <<< _.typeOnly) bindings))
      visible name = Set.member name values
      declared = Set.fromFoldable (map _.name h.exports)
      local = collect key file s skip (\name -> visible name && Set.member name declared) body h.namespaces
      specifier spec
        | not (visible spec.local) || spec.typeOnly = []
        | otherwise =
            let at = if S.lexeme s (spec.at + 1) == "as" then spec.at + 2 else spec.at
                position = file <> "(" <> S.positionAt s (S.start s at) <> "): error TS"
            in [{ key, position, offset: S.start s at, skip, part: -1, name: spec.local, path: spec.local, kind: "export" }]
      clause item = if item.from >= -1 then A.concatMap specifier item.names else []
  in local <> A.concatMap clause (A.fromFoldable h.clauses)

type Issues = { reported :: Set.Set String, errors :: Map.Map String (Array Issue) }

report :: Site -> Int -> String -> Issues -> Issues
report site code message acc
  | site.skip || Set.member site.position acc.reported = acc
  | otherwise =
      let msg = site.position <> show code <> ": " <> message
      in { errors: Map.insertWith (flip append) site.key [{ at: site.offset, text: msg }] acc.errors
         , reported: Set.insert site.position acc.reported }

-- Check all exported paths across the participating files. Declarations
-- within one lexical block have already been checked by the binder.
validate :: Array Site -> Map.Map String (Array Issue)
validate sites =
  let add table e = Map.insertWith (flip append) e.path (Cons e Nil) table
      groups = foldl add Map.empty sites
  in (foldl group { reported: Set.empty, errors: Map.empty } groups).errors
  where
  group state Nil = state
  group state (Cons _ Nil) = state
  group state declarations | not (any (not <<< _.skip) declarations) = state
  group state declarations =
    let visit acc current =
          let prior = List.filter (\p -> p.key /= current.key || p.part /= current.part) acc.seen
              -- An erased namespace merged with a type keeps the namespace
              -- flag. A conflicting later type cannot augment that symbol.
              incompatible p
                | current.kind == "type" = A.elem p.kind ["type", "interface", "class", "ambient-class"]
                | current.kind == "interface" = p.kind == "type"
                | A.elem current.kind ["class", "ambient-class"] = p.kind == "type"
                | otherwise = false
              duplicate messages site
                | site.key == current.key && site.part == current.part || incompatible site =
                    report site 2300 ("Duplicate identifier '" <> current.name <> "'.") messages
                | otherwise = messages
              issues
                -- A class may merge with any number of interfaces.
                -- A second class conflicts with the earlier symbol,
                -- including interfaces already merged into it.
                | classSite current && any classSite prior =
                    let include acc p = if classSite p || p.kind == "interface" then duplicateClass p acc else acc
                    in foldl include (duplicateClass current acc.issues) acc.seen
                | not (any incompatible prior) = foldl (pair current) acc.issues prior
                | any (\p -> p.kind == "erased") prior =
                    report current 2649 ("Cannot augment module '" <> current.name <> "' with value exports because it resolves to a non-module entity.") acc.issues
                | otherwise = foldl duplicate acc.issues declarations
          in { seen: Cons current acc.seen, issues }
    in (foldl visit { seen: Nil, issues: state } (List.reverse declarations)).issues
  classSite e = e.kind == "class" || e.kind == "ambient-class"
  duplicateClass e = report e 2300 ("Duplicate identifier '" <> e.name <> "'.")
  runtime e = e.kind == "class" || e.kind == "function"
  space e = e.kind == "namespace" || e.kind == "ambient-namespace"
  scoped e = e.path /= e.name || e.part >= 0 || space e
  value e = not (A.elem e.kind ["erased", "interface", "type"])
  lexical e = A.elem e.kind ["let", "const", "ambient-let", "ambient"]
  split e = report e 2433 "A namespace declaration cannot be in a different file from a class or function with which it is merged."
  field e = e.kind == "prototype" || e.kind == "static"
  functionScopedSite e = e.kind == "var" || e.kind == "ambient-var"
  callable e = e.kind == "function" || e.kind == "ambient-fn"
  conflict a b issues =
    let first = if lexical b then b else a
        second = if lexical b then a else b
        attach acc d = report (if d.at == 0 then first else second) d.code d.message acc
    in foldl attach issues (valueConflict 0 first.kind 1 second.kind first.name)
  enumConflict a b = Members.isEnumStorage a.kind && not (Members.isEnumStorage b.kind ||
    space b || b.kind == "erased" || field b)
  enumError e = report e 2567 "Enum declarations can only merge with namespace or other enum declarations."
  pair a issues b
    | enumConflict a b || enumConflict b a = enumError a (enumError b issues)
    | classSite a && functionScopedSite b || classSite b && functionScopedSite a = conflict a b issues
    | a.kind == "namespace" && runtime b = split a issues
    | b.kind == "namespace" && runtime a = split b issues
    | a.kind == "class" && callable b || b.kind == "class" && callable a = conflict a b issues
    | field a && value b && not (field b) || field b && value a && not (field a) = conflict a b issues
    | (scoped a || scoped b) && (lexical a || lexical b) && value a && value b = conflict a b issues
    | (space a && (b.kind == "var" || b.kind == "ambient-var")) ||
      (space b && (a.kind == "var" || a.kind == "ambient-var")) = conflict a b issues
    | otherwise = issues
