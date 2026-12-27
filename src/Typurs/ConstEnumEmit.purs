module Typurs.ConstEnumEmit (prepare, importedGroups) where

import Prelude
import Data.Array as A
import Data.Tuple (Tuple(..))
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..), Replacement(..), replaceAll)
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote, synthesized)
import Typurs.Exports (clauseText)
import Typurs.Parser.Modules (internalName)
import Typurs.Modules (Edge)
import Typurs.ModuleResolution (isDeclaration)
import Typurs.Parser.EnumConstant (parseNumber)
import Typurs.Parser.Cursor (Cursor(..), Namespace(..), EnumGroup, EnumValue(..))
import Typurs.References (enumSites, enumSitesNoLocal, referencedNames)
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Stmt(..), Type(..))

-- The parser can resume a constant expression from an imported enum.
-- Ordinary ambient members without explicit initializers have unknown
-- values, so only const enums are eligible in declaration files.
importedGroups :: Array Edge -> Map.Map (Tuple Int String) EnumGroup
importedGroups = foldl edge Map.empty
  where
  entry field =
    let put value = Tuple field.name { value, at: -1, duplicate: false }
    in case field.ty of
      TEnumMember _ _ { literal: Just raw } TNumber -> map (put <<< Numeric) (parseNumber raw)
      TEnumMember _ _ { literal: Just raw } TString -> Just (put (Text (unquote raw)))
      -- An enum with computed members can still supply constants to
      -- another file. Dynamic names remain ordinary runtime reads.
      TEnumMember _ _ { literal: Nothing } TNumber -> Just (put (Dynamic ""))
      _ -> Nothing
  edge table e | e.dep.forward = table
  edge table e =
    let select acc n
          | n.typeOnly || n.source == "*" = acc
          | otherwise =
              let allowed = case Map.lookup n.source e.surface.origins of
                    Just o -> not o.restricted && (o.constEnum || not (isDeclaration e.key))
                    Nothing -> not (isDeclaration e.key)
                  value b = not b.typeOnly && b.name == n.source
              in case A.find value e.surface.public of
                Just { ty: TObject fields } | allowed && not (A.null fields) ->
                  let items = A.mapMaybe entry fields
                  in if A.length items /= A.length fields then acc else
                       Map.insert (Tuple (-2) n.local)
                         { values: Map.fromFoldable items, implicit: false, local: Nil, exported: Nil } acc
                _ -> acc
    in foldl select table e.dep.names

type Prepared = { body :: Array Stmt, cursor :: Cursor }

-- Collect only enum objects whose original declaration was const. The
-- caller may have imported a renamed default, a named alias or a namespace.
prepare :: Array Edge -> Prepared -> { body :: Array Stmt, cursor :: Cursor, issues :: Array Diagnostic }
prepare edges { body, cursor: cursor@(Cursor s i d keep f h) } =
  let collect table name fields =
        let add acc field = case field.ty of
              -- A rejected initializer still declares a member. Preserve
              -- its name without inventing a value for substitution.
              TEnumMember _ _ member _ -> Map.insert field.name member.literal acc
              _ -> acc
        in Map.insertWith Map.union name (foldl add Map.empty fields) table
      imported table edge
        | edge.dep.bare = table
        | otherwise =
            let constant name = case Map.lookup name edge.surface.origins of
                  Just item -> item.constEnum && not item.restricted
                  _ -> false
                spec acc n | n.typeOnly || n.source /= "*" && not (constant n.source) = acc
                spec acc n =
                  let one found b
                        | not b.typeOnly && (if n.source == "*" then constant b.name else n.source == b.name)
                        , TObject fields <- b.ty =
                            collect found (if n.source == "*" then n.local <> "." <> b.name else n.local) fields
                        | otherwise = found
                  in foldl one acc edge.surface.public
            in foldl spec table edge.dep.names
      local table = case _ of
        Var _ "const-enum" name (TObject fields) _ ->
          collect table name fields
        _ -> table
      scope = foldl local Map.empty
      published table (Namespace n) =
        let public = Set.fromFoldable (map _.name n.exports)
            add m stmt = case stmt of
              Var _ "const-enum" name (TObject fields) _
                | Set.member name public -> collect m (n.name <> "." <> name) fields
              _ -> m
        in foldl add table n.body
      linked = foldl imported Map.empty edges
      values = if h.hasConstEnums then foldl published (Map.union (scope body) linked) h.namespaces else linked
      unchanged = { body, cursor, issues: [] }
  in if not h.hasConstEnums && Map.isEmpty values then unchanged else
    let rootsArr = map (CU.takeWhile (_ /= '.')) (A.fromFoldable (Map.keys values) :: Array String)
    in if not keep && not h.hasConstEnums && not (S.hasEscaped s) && not (S.containsAny s rootsArr) then unchanged else
    let nested (Namespace n) | n.ambient = Block []
        nested (Namespace n) = Block (n.body <> map nested (A.fromFoldable n.children))
        statements = body <> map nested (A.fromFoldable h.namespaces)
        roots = Set.fromFoldable rootsArr
        sites = if h.hasConstEnums then enumSites scope values roots statements else enumSitesNoLocal values roots statements
        member pos
          | A.elem (S.lexeme s pos) [".", "?."] && S.kind s (pos + 1) == "identifier" =
              Just { key: S.lexeme s (pos + 1), last: pos + 1 }
          | S.lexeme s pos == "[" && A.elem (S.kind s (pos + 1)) ["string", "template"] && S.lexeme s (pos + 2) == "]" =
              Just { key: unquote (S.lexeme s (pos + 1)), last: pos + 2 }
          | otherwise = Nothing
        access site = do
          first <- member (site.at + 1)
          target <- case Map.lookup site.name site.values of
            Just members -> Just { members, last: first.last, key: first.key }
            Nothing -> do
              members <- Map.lookup (site.name <> "." <> first.key) site.values
              second <- member (first.last + 1)
              pure { members, last: second.last, key: second.key }
          raw <- Map.lookup target.key target.members >>= identity
          if not keep then pure { lo: 0, hi: 0, text: "" }
          else do
            let lo = S.start s site.at
                hi = S.end s target.last
                before = S.lexeme s (site.at - 1)
                after = S.lexeme s (target.last + 1)
                label = replaceAll (Pattern "*/") (Replacement "* /") (S.slice s lo hi)
                text = if CU.take 1 raw == "\"" then synthesized (unquote raw) else raw
                constant = text <> " /* " <> label <> " */"
                negative = CU.take 1 raw == "-"
                parens = negative && A.elem after ["**", ".", "?.", "["]
                -- Keep subtraction separate from a negative replacement.
                prefix = if negative && before == "-" && S.end s (site.at - 1) == lo then " " else ""
            pure { lo, hi, text: if parens then "(" <> constant <> ")" else prefix <> constant }
        -- Object.prototype members are not members of a const enum.
        -- A nonliteral element access cannot be evaluated statically.
        failedAccess site =
          let error at code message = Cons { at, site: site.at, code, message } Nil
              invalid at key = error at 2339 ("Property '" <> key <> "' does not exist on type 'typeof " <> site.name <> "'.")
          in case Map.lookup site.name site.values of
            Nothing -> Nil
            Just _ | Set.member site.at defaults -> Nil
            Just members -> case member (site.at + 1) of
              Just bad | Map.member bad.key members -> Nil
              Just bad -> invalid (site.at + 2) bad.key
              Nothing | S.lexeme s (site.at + 1) == "[" ->
                error (site.at + 2) 2476 "A const enum member can only be accessed using a string literal."
              Nothing -> error site.at 2475 "'const' enums can only be used in property or index access expressions or the right hand side of an import declaration or export assignment or type query."
        defaults = Set.fromFoldable (List.concatMap (\clause -> if clause.from == -2 || clause.from == -3
          then List.fromFoldable (map _.at clause.names) else Nil) h.clauses)
    in if not keep then
         let collectIssue acc site
               | Set.member site.at defaults = acc
               | otherwise = case access site of
                   Just _ -> acc
                   Nothing -> failedAccess site <> acc
             issues = A.fromFoldable (foldl collectIssue Nil sites)
         in unchanged { issues = issues }
       else
    let replace state site
          | Set.member site.at defaults = state
          | otherwise = case access site of
              Just edit -> state { edits = Cons edit state.edits }
              Nothing -> state { live = Set.insert site.name state.live, issues = failedAccess site <> state.issues }
        -- A local export clause can also keep a namespace import alive.
        name clause spec = if clause.from < 0 then spec.source else internalName spec
        reduce clause =
          let names = A.filter (\n -> not (Map.member (name clause n) values)) clause.names
          in clause { names = names }
        clauses = map reduce h.clauses
        changed clause = A.length (reduce clause).names /= A.length clause.names
        removed = List.filter changed h.clauses
        render clause =
          let remaining = (reduce clause) { names = A.filter (not <<< _.typeOnly) (reduce clause).names }
              text = if A.null remaining.names then "" else clauseText s remaining
          in { lo: S.start s clause.first, hi: S.end s clause.last, text }
        replacements = map render removed
        removedStarts = Set.fromFoldable (map _.lo replacements)
        existing edit = not (Set.member edit.lo removedStarts)
        exported = referencedNames roots clauses [] Nil
        result = foldl replace { edits: Nil, live: exported, issues: Nil } sites
        elide spec | Set.member spec.local roots && not (Set.member spec.local result.live) = spec { typeOnly = true }
        elide spec = spec
        mark dep = dep { names = map elide dep.names }
        changes = if List.null replacements then h.edits else replacements <> List.filter existing h.edits
        edits = List.sortBy (\a b -> compare b.lo a.lo) (result.edits <> changes)
        issues = A.fromFoldable result.issues
    in if List.null result.edits && List.null replacements then unchanged { issues = issues } else
         { body, issues, cursor: Cursor s i d keep f (h { edits = edits, imports = map mark h.imports, clauses = clauses }) }
