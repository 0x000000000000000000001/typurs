module Typurs.Exports (resolve, clauseText, defaultMerges) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Map as Map
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as CU
import Typurs.Checker (Binding)
import Typurs.Check.Library as Library
import Typurs.Check.Types (Definitions, diagnostic, queryKey, isPublic, project, readField)
import Typurs.Check.Types as Types
import Typurs.NamespaceMembers as Members
import Typurs.Modules (NamespaceTypes, bindingIndex, lookupBindings)
import Typurs.Parser.Cursor (Cursor(..), ExportClause, Namespace(..), Specifier)
import Typurs.Parser.Modules (internalName, modulePath, specifierText)
import Typurs.Scanner as S
import Typurs.Syntax (LiteralOrigin(..), Diagnostic, Stmt, Type(..))

-- A named default declaration shares its local symbol with its peers.
-- Only report declarations that overlap in the value or type space.
-- A separate "export default x" expression introduces no declaration.
defaultMerges :: Cursor -> Array Stmt -> List Namespace -> Array Diagnostic -> Array Diagnostic
defaultMerges (Cursor s _ _ _ _ h) body spaces issues =
  let -- Multiple export expressions create private, synthetic '='
      -- variables. The duplicate belongs to the export, not the variable.
      synthetic clause = case clause.names of
        [spec] | clause.from == -3 && spec.source == "=" -> Just spec.at
        _ -> Nothing
      errors = case List.mapMaybe synthetic h.clauses of
        sites@(Cons _ (Cons _ _)) -> A.filter (\d -> d.code /= 2451 || not (any (_ == d.at) sites)) issues
        _ -> issues
      named clause = case clause.names of
        [spec] | clause.from == -2 && spec.at > clause.first + 2 -> Just spec
        _ -> Nothing
      defaults = List.mapMaybe named h.clauses
  in if List.null defaults then errors else
    let -- An overload signature can precede its implementation without
        -- introducing a second export clause.
        overload at = S.lexeme s (at - 1) == "function" &&
          (S.lexeme s (at - 2) == "default" ||
            S.lexeme s (at - 2) == "async" && S.lexeme s (at - 3) == "default")
        direct at = any (\spec -> spec.at == at) defaults || overload at
        member m =
          let both = m.storage == "class" || m.storage == "ambient-class" || Members.isEnumStorage m.storage
          in { name: m.name, at: m.at, ty: both || m.storage == "type", value: m.storage /= "type" }
        namespace (Namespace n) =
          { name: n.name, at: n.at, ty: false, value: Members.instantiated (n { ambient = false }) }
        sites = map member (A.concatMap Members.declared body) <> map namespace (A.fromFoldable spaces)
        check name =
          let parts = A.partition (\d -> direct d.at) (A.filter (\d -> d.name == name) sites)
              common role = A.any role parts.yes && A.any role parts.no
              types = common _.ty
              values = common _.value
              clashes d = types && d.ty || values && d.value
              positions = Set.fromFoldable (map _.at (A.filter clashes (parts.yes <> parts.no)))
              issue at = diagnostic at 2652 ("Merged declaration '" <> name <>
                "' cannot include a default export declaration. Consider adding a separate 'export default " <>
                name <> "' declaration instead.")
          in map issue (Set.toUnfoldable positions :: Array Int)
        conflicts = A.concatMap check (Set.toUnfoldable (Set.fromFoldable (map _.source defaults)))
        keep d = not (A.elem d.code [2300, 2395] && A.any (\other -> d.at == other.at) conflicts)
    in if A.null conflicts then errors else A.filter keep errors <> conflicts

-- Resolve a named export only after checking the whole file. This allows
-- forward declarations and erases re-exported interfaces at runtime.
resolve :: Boolean -> Definitions -> Array Binding -> Array Binding -> Array Binding -> Cursor ->
  { cursor :: Cursor, aliases :: Array Specifier, globals :: Array Binding, members :: NamespaceTypes, errors :: Array Diagnostic }
resolve checking shared outer imports locals c@(Cursor s i d keep f h) = case h.clauses of
  Nil -> { cursor: c, aliases: [], globals: [], members: Map.empty, errors: [] }
  _ ->
    let count = foldl (\n clause -> n + A.length clause.names) 0 h.clauses
        index = bindingIndex count (imports <> locals)
        -- For export = A.B the type can be recorded under its qualified
        -- name while the value is stored as a property of A. Resolve the
        -- value independently, preserving both facets when they coexist.
        dotted source = case A.uncons (split (Pattern ".") source) of
          Just { head, tail } | not (A.null tail) ->
            let value b = b.name == head && not b.typeOnly
                base = case A.find value (lookupBindings index head) of
                  Just b -> Just b
                  Nothing -> A.find value outer
                child item key = do
                  parent <- item
                  let owner = Types.widen (Types.resolve shared parent)
                  case owner of
                    TObject fs | Just f <- readField key fs, not (isPublic f) -> Nothing
                    _ -> project (Types.resolve shared) owner (TLiteral (show key) TString)
            in map (\ty -> { name: source, ty, typeOnly: false, origin: FixedLiteral, isInterface: false, params: [] })
                 (foldl child (map _.ty base) tail)
          _ -> Nothing
        -- Only declarations qualified by the assignment target can
        -- supply its exported member types. Prefer the lexical owner
        -- over a same-named global namespace.
        inherited table spec
          | spec.local /= "=" || spec.source == "=" = table
          | otherwise =
              let prefix = spec.source <> "."
                  width = CU.length prefix
                  child b | b.typeOnly && CU.take width b.name == prefix = Just (b { name = CU.drop width b.name })
                  child _ = Nothing
                  root = A.head (split (Pattern ".") spec.source)
                  localRoot = case root of
                    Just name -> not (A.null (lookupBindings index name))
                    _ -> false
                  localChildren = if localRoot then A.mapMaybe child (imports <> locals) else []
                  children = if not (A.null localChildren) then localChildren else A.mapMaybe child outer
              in if A.null children then table else Map.insert spec.source children table
        resolveName clause spec =
          let source = if clause.from < 0 then spec.source else internalName spec
              named = lookupBindings index source
              member = if clause.from == -3 && A.all _.typeOnly named then dotted source else Nothing
              matches = case member of
                Just b -> A.cons b named
                Nothing -> named
              query = A.null matches && not (A.null (lookupBindings index (queryKey source)))
              typeOnly = spec.typeOnly || (checking && (query || not (A.null matches) && A.all _.typeOnly matches))
              -- Export assignments evaluate their operand in the outer
              -- scope. A named export list requires a local declaration.
              absent = clause.from < 0 && A.null matches && not query
              global = if not absent then Nothing else case A.find (\b -> b.name == source) outer of
                Just b -> Just b
                Nothing -> map (\ty -> { name: source, ty, typeOnly: false, origin: FixedLiteral, isInterface: false, params: [] }) (Library.global source)
              assignment = clause.from == -3 || (clause.from == -2 && spec.at == clause.first + 2)
              errors = case global of
                _ | not checking -> []
                _ | clause.from == -1 && S.kind s spec.at == "string" ->
                  [diagnostic spec.at 1003 "Identifier expected."]
                Just _ | assignment -> []
                _ | not assignment && absent && (Map.member source shared || Map.member ("@namespace#" <> source) shared) ->
                  [diagnostic spec.at 2661 ("Cannot export '" <> source <> "'. Only local declarations can be exported from a module.")]
                Just _ -> [diagnostic spec.at 2661 ("Cannot export '" <> source <> "'. Only local declarations can be exported from a module.")]
                Nothing | absent || (clause.from == -1 && source == "default") -> [diagnostic spec.at 2304 ("Cannot find name '" <> source <> "'.")]
                _ -> []
          in { spec: spec { typeOnly = typeOnly }, alias: spec { source = source }
             , global: if assignment then (case member of
                 Just b -> Just b
                 Nothing -> global) else Nothing, errors }
        resolveClause clause =
          let resolved = map (resolveName clause) clause.names
              updated = clause { names = map _.spec resolved }
              runtime = A.filter (not <<< _.typeOnly) updated.names
              edit
                | clause.from <= -3 || not keep = Nothing
                -- Empty module markers are added once, after all erasures.
                | not (A.null runtime) && A.length runtime == A.length clause.names = Nothing
                | otherwise =
                    let text = if A.null runtime then "" else clauseText s (updated { names = runtime })
                    in Just { lo: S.start s clause.first, hi: S.end s clause.last, text }
          in { updated, edit, globals: A.mapMaybe _.global resolved, aliases: A.filter (\n -> n.local /= "*") (map _.alias resolved), errors: A.concatMap _.errors resolved }
        results = map resolveClause h.clauses
        edits = List.mapMaybe _.edit results
        merged = if List.null edits then h.edits
                 else List.sortBy (\a b -> compare b.lo a.lo) (edits <> h.edits)
        array = A.fromFoldable results
        cursor = Cursor s i d keep f (h { clauses = map _.updated results, edits = merged })
        aliases = A.concatMap _.aliases array
        -- Named default declarations introduce distinct local bindings
        -- but share one exported value. Check implementation signatures
        -- only, since overload declarations do not produce a clause.
        direct clause = case clause.names of
          [spec] | clause.from == -2 ->
            let keyword = S.lexeme s (clause.first + 2)
                named = spec.at > clause.first + 2
            in if named && keyword == "interface" then Nothing else
               Just { at: spec.at, source: spec.source, fn: named && (keyword == "function" || keyword == "async")
                    , cls: named && (keyword == "class" || keyword == "abstract") }
          _ -> Nothing
        defaults = if checking && count > 1 then A.mapMaybe (direct <<< _.updated) array else []
        functions = A.filter _.fn defaults
        classes = A.filter _.cls defaults
        mixed = not (A.null functions || A.null classes)
        multiple = A.length classes > 1 || A.length classes + A.length functions < A.length defaults
        sameFunction = case A.head functions of
          Just fn -> A.all (\other -> other.source == fn.source) functions
          _ -> false
        conflict item =
          let issue = diagnostic item.at
              duplicate = if multiple then [issue 2528 "A module cannot have multiple default exports."] else []
              clash
                | mixed && item.cls = [issue 2813 "Class declaration cannot implement overload list for 'default'."]
                | mixed && item.fn = [issue 2814 "Function with bodies can only merge with classes that are ambient."]
                | item.fn && A.length functions > 1 = [issue 2393 "Duplicate function implementation."]
                | otherwise = []
              -- The local overload checker already reports duplicate
              -- implementations when every function has the same name.
              extra = if sameFunction && not mixed then [] else clash
          in duplicate <> if A.null clash then [] else A.cons (issue 2323 "Cannot redeclare exported variable 'default'.") extra
        issues = if A.length defaults > 1 then A.concatMap conflict defaults else []
        -- During recovery the function contributes the call signature.
        published = if not mixed then aliases else
          let sites = Set.fromFoldable (map _.at functions)
              split = A.partition (\n -> Set.member n.at sites) aliases
          in split.no <> split.yes
    in { cursor, aliases: published, globals: A.concatMap _.globals array, members: foldl inherited Map.empty published, errors: A.concatMap _.errors array <> issues }

clauseText :: S.Stream -> ExportClause -> String
clauseText s clause | clause.from == -3 = S.slice s (S.start s clause.first) (S.end s clause.last)
clauseText s clause | A.any (\n -> n.source == "*") clause.names =
  S.slice s (S.start s clause.first) (S.end s clause.last)
clauseText s clause =
  let spec n = (if n.typeOnly then "type " else "") <> specifierText s n
      suffix = if clause.from < 0 then "" else " from " <> modulePath s clause.from clause.last
  in "export { " <> joinWith ", " (map spec clause.names) <> " }" <> suffix <> ";"
