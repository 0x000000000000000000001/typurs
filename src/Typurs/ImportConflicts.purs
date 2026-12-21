module Typurs.ImportConflicts (prepare) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..), split)
import Typurs.Check.Types (Definition(..), Definitions, diagnostic, duplicate, enumName, fieldNamed, queryKey)
import Typurs.Checker (Binding)
import Typurs.ExportNames as Exposed
import Typurs.Modules (bindingIndex, lookupBindings)
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (Cursor(..), Dependency, Namespace(..))
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Stmt(..), Type(..))

-- An alias may merge with declarations in the other symbol spaces.
-- Only look up its resolved meanings when the same local name occurs.
prepare :: Cursor -> List Dependency -> List Namespace -> Array Stmt -> Array Binding ->
  { bindings :: Array Binding, errors :: Array Diagnostic, localTypes :: Definitions }
prepare (Cursor s _ _ _ _ h) deps spaces body imports =
  let collect table dep = if dep.forward then table else foldl add table dep.names
      add table spec =
        let renamed = S.lexeme s (spec.at + 1) == "as"
            at = if renamed then spec.at + 2 else spec.at
            start = if spec.source == "=" then spec.at - 1
                    else if S.lexeme s (spec.at - 1) == "type" && spec.typeOnly then spec.at - 1
                    else spec.at
            entry = { at, start, named: not spec.defaultImport && spec.source /= "*" && spec.source /= "="
                    , star: spec.source == "*", alias: Nothing }
        in Map.insertWith (<>) spec.local [entry] table
      alias table = case _ of
        ImportAlias item ->
          Map.insertWith (<>) item.name
            [{ at: item.at, start: item.first, named: false, star: false, alias: Just item }] table
        _ -> table
      external = foldl collect Map.empty deps
      names = if h.hasAliases then foldl alias external body else external
  in if Map.isEmpty names then { bindings: imports, errors: [], localTypes: Map.empty } else
    let repeated acc name group = case group of
          [_] -> acc
          _ -> acc <> map (\entry -> duplicate entry.at name) group
        -- Most modules have no overlap. Do not index or sort imported
        -- bindings, or build an export table, until there is a candidate.
        candidate acc m = case Map.lookup m.name names of
          Just [item] | m.storage /= "import" -> Cons { item, m } acc
          _ -> acc
        statement acc stmt = case stmt of
          -- A synthetic enum alias shares the token of the value
          -- declaration which already covers all three spaces.
          Alias at _ _ ann _ | ann.at == at -> acc
          _ -> foldl candidate acc (Members.declared stmt)
        space acc (Namespace n)
          | not (Map.member n.name names) = acc
          | otherwise = candidate acc { at: n.at, name: n.name, storage: if Members.instantiated n then "namespace" else "erased-namespace" }
        duplicates = foldlWithIndex (flip repeated) [] names
        collisions = foldl space (foldl statement Nil body) spaces
    in case collisions of
      Nil -> { bindings: imports, errors: duplicates, localTypes: Map.empty }
      _ ->
        let index = bindingIndex (Map.size names * 3) imports
            lookup = lookupBindings index
            exported = Exposed.index h.exports
            known b = case b.ty of
              TNamed _ "@unresolved" _ -> false
              _ -> true
            isEnum = case _ of
              TObject fields | Just _ <- enumName fields -> true
              _ -> false
            enumMember key = case _ of
              TObject fields | Just field <- fieldNamed key fields, TEnumMember _ _ _ _ <- field.ty -> true
              _ -> false
            -- A member alias has a type even if the enum exports no nested
            -- types. Value conflicts for import assignments are already
            -- diagnosed while resolving the alias chain in Scope.bindAliases.
            memberAlias a = case split (Pattern ".") a.target of
              [root, key] ->
                let localValue = case _ of
                      Var _ _ name ty _ -> name == root && enumMember key ty
                      _ -> false
                in A.any (enumMember key <<< _.ty) (lookup root) || A.any localValue body
              _ -> false
            meanings name item = case item.alias of
              Just a ->
                let member = memberAlias a
                in { value: member, ty: member, ns: false }
              Nothing ->
                  let bs = A.filter known (lookup name)
                      values = A.filter (not <<< _.typeOnly) bs <> A.filter known (lookup (queryKey name))
                      ty b = b.typeOnly && case b.ty of
                        TNamed _ "@namespace" _ -> false
                        _ -> true
                      ns = not (A.null (lookup ("@namespace#" <> name))) || A.any (isEnum <<< _.ty) values
                  in { value: not (A.null values), ty: A.any ty bs, ns }
            local acc { m, item } =
              let target = meanings m.name item
                  enum = Members.isEnumStorage m.storage
                  ns = m.storage == "namespace" || m.storage == "erased-namespace"
                  value = m.storage /= "type" && m.storage /= "erased-namespace"
                  ty = m.storage == "type" || enum || m.storage == "class" || m.storage == "ambient-class"
                  externalImport = case item.alias of
                    Nothing -> true
                    Just _ -> false
                  clash = if externalImport then value && target.value || ty && target.ty || (ns || enum) && target.ns
                          else not value && ty && target.ty
                  conflict = diagnostic item.start 2440 ("Import declaration conflicts with local declaration of '" <> m.name <> "'.")
                  -- For visibility, a named ImportSpecifier declares a value.
                  -- Default and namespace imports use the target declaration.
                  same = if item.named then value else item.star || ty && target.ty || value && target.value || ns && target.ns
                  public = Exposed.allows exported m.name (if value then Exposed.ValueName else Exposed.TypeName)
                  visible = case item.alias of
                    Just a | a.exported -> false
                    _ -> public
                  mixed = same && visible && m.storage /= "function" && m.storage /= "ambient-fn"
                  issue pos = diagnostic pos 2395 ("Individual declarations in merged declaration '" <> m.name <> "' must be all exported or all local.")
                  errors = acc.errors <> (if clash then [conflict] else []) <> (if mixed then [issue item.at, issue m.at] else [])
                  hidden = if value && target.value && externalImport then Set.insert m.name acc.hidden else acc.hidden
                  -- An exported alias and an import occupy the public
                  -- and lexical tables respectively. TS2440 still applies,
                  -- but the alias body must read the imported definition.
                  localTypes
                    | clash && externalImport && public && m.storage == "type"
                    , S.lexeme s (m.at - 1) == "type", Just b <- A.find _.typeOnly (lookup m.name) =
                        Map.insert m.name (AliasBody b.params b.ty 0 (-1) b.isInterface) acc.localTypes
                    | otherwise = acc.localTypes
              in { errors, hidden, localTypes }
            result = foldl local { hidden: Set.empty, errors: duplicates, localTypes: Map.empty } collisions
            -- A local value takes precedence in recovery. The import's
            -- type, qualified members and publication identity survive.
            keep b = b.typeOnly || not (Set.member b.name result.hidden)
        in { bindings: if Set.isEmpty result.hidden then imports else A.filter keep imports
           , errors: A.nub result.errors, localTypes: result.localTypes }
