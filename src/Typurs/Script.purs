module Typurs.Script (Entry, Augmentation, Target, State, Installed, empty, recordExports, recordAmbientGlobal, prepareInstall, applyInstall, install, augment, target, values, groups, signatures, visible, merged, hideNamespaces, rootOrder, validate, validateWith) where

import Prelude
import Typurs.CommentDirectives as Comments
import Data.Array as A
import Data.Foldable (foldl)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Data.FoldableWithIndex (foldlWithIndex)
import Typurs.Check.Scope (Correlations)
import Typurs.Check.Bindings (functionScoped, variableTypeErrors)
import Typurs.Check.Qualified as Qualified
import Typurs.Parser.Cursor (History, Namespace(..), NamespaceInfo)
import Typurs.Check.Types (Definitions)
import Typurs.Checker (Binding)
import Typurs.NamespaceMembers as Members
import Typurs.NamespaceValues as Values
import Typurs.Parallel (Batch)
import Typurs.Scanner as S
import Typurs.ScriptMerge as Merge
import Typurs.Syntax (Stmt(..), Type(..))

-- Ordinary scripts contribute values to the same global scope. Keep their
-- source positions outside the importing file's token stream. A graph retry
-- replaces the corresponding declarations without changing file order.
type Entry =
  { name :: String, kind :: String, ty :: Type, key :: String, position :: String, offset :: Int, skip :: Boolean }

type Augmentation =
  { key :: String, name :: String, position :: String, offset :: Int, at :: Int, skip :: Boolean, sites :: Array Merge.Site }

type Target = { base :: Maybe (Array Merge.Site), parts :: Map.Map String Augmentation }

type State =
  { kinds :: Map.Map String String
  , hasRuntimeClass :: Boolean
  , comments :: Map.Map String Comments.Pending
  , correlations :: Correlations
  , members :: Map.Map String String
  , exports :: Map.Map String (Set.Set String)
  , lexicals :: Map.Map String Entry
  , overloads :: Boolean
  , extensions :: Set.Set String
  , files :: Map.Map String (Array Entry)
  , sites :: Map.Map String (Array Merge.Site)
  , targets :: Map.Map String Target
  , order :: List.List String
  }

empty :: State
empty = { comments: Map.empty, kinds: Map.empty, hasRuntimeClass: false, correlations: Map.empty, members: Map.empty, exports: Map.empty, lexicals: Map.empty, overloads: false, extensions: Set.empty, files: Map.empty, sites: Map.empty, targets: Map.empty, order: List.Nil }

-- A script can read a public value from a namespace declared in
-- another file. Keep names only; static properties and type declarations
-- are not lexical bindings. A repeated graph visit is idempotent.
recordExports :: String -> String -> S.Stream -> List.List Namespace -> State -> State
recordExports key file s spaces state =
  let sites = case Map.lookup key state.sites of
        Just found -> found
        -- Emission with --noCheck does not install a checked scope.
        Nothing -> Merge.collect key file s true (const true) [] spaces
      add table site
        | site.path == site.name || A.elem site.kind ["static", "prototype", "interface", "type", "erased"] = table
        | otherwise =
            let owner = CU.take (CU.length site.path - CU.length site.name - 1) site.path
            in Map.insertWith Set.union ("." <> owner) (Set.singleton site.name) table
  in state { exports = foldl add state.exports sites }

type Installed =
  { extension :: Boolean
  , key :: String
  , entries :: Array Entry
  , sites :: Array Merge.Site
  , overloads :: Boolean
  , spaceNames :: Array String
  , memberPairs :: Array (Tuple String String)
  }

prepareInstall :: Boolean -> String -> String -> S.Stream -> Boolean -> Array Stmt -> List.List Namespace -> Array Binding -> Maybe Installed
prepareInstall extension key file s skip body spaces bindings =
  let add acc b = if b.typeOnly then acc else Map.insert b.name b.ty acc
      published = foldl add Map.empty bindings
      -- The namespace binder publishes overload declarations as
      -- functions too. Only declarations with bodies can conflict as
      -- duplicate implementations across scripts.
      overloadSite = case _ of
        Function at _ _ _ _ spec _ | spec.overload -> Just (S.start s at)
        _ -> Nothing
      declaredOnly = Set.fromFoldable (A.mapMaybe overloadSite body)
      collect m
        | m.kind == "function" && Set.member m.offset declaredOnly = Nothing
        | m.path /= m.name || A.elem m.kind ["type", "interface", "namespace", "ambient-namespace", "erased"] = Nothing
        | otherwise = case Map.lookup m.name published of
            Just ty -> Just { name: m.name, kind: m.kind, ty, key, position: m.position, offset: m.offset, skip }
            Nothing -> Nothing
      sites = Merge.collect key file s skip (const true) body spaces
      -- Restrict unqualified lookup inside a reopening to actual
      -- namespace exports. Class statics belong to the value only.
      memberPair m
        | A.elem m.kind ["namespace", "ambient-namespace", "erased"] = Just (Tuple m.path "namespace")
        | m.path == m.name || A.elem m.kind ["static", "prototype", "interface", "type"] = Nothing
        | otherwise = Just (Tuple m.path m.kind)
      memberPairs = if List.null spaces then [] else A.mapMaybe memberPair sites
      entries = A.mapMaybe collect sites
      overloads = A.any (\e -> e.kind == "ambient-fn") entries
      spaceNames = map (\(Namespace n) -> n.name) (A.fromFoldable spaces)
  in if A.null entries && A.null sites then Nothing
     else Just { extension, key, entries, sites, overloads, spaceNames, memberPairs }

applyInstall :: Installed -> State -> State
applyInstall inst state =
  let members = if A.null inst.memberPairs then state.members
                else foldl (\acc (Tuple p k) -> Map.insert p k acc) state.members inst.memberPairs
      -- A later script may redeclare a global by mistake. Its reads
      -- still refer to the first declaration in project order.
      remember table entry
        | not (lexical entry.kind) = table
        | Just previous <- Map.lookup entry.name table, previous.key /= entry.key = table
        | otherwise = Map.insert entry.name entry table
      lexicals = foldl remember state.lexicals inst.entries
      overloads = state.overloads || inst.overloads
      extensions = if inst.extension then Set.insert inst.key state.extensions else state.extensions
      order = if Map.member inst.key state.files then state.order else List.Cons inst.key state.order
      space k name = if Map.member name k then k else Map.insert name "namespace" k
      kinds = foldl (\k e -> Map.insert e.name e.kind k) (foldl space state.kinds inst.spaceNames) inst.entries
      hasRuntimeClass = state.hasRuntimeClass || A.any (\e -> e.kind == "class") inst.entries
  in state { extensions = extensions, lexicals = lexicals, overloads = overloads, members = members, kinds = kinds, hasRuntimeClass = hasRuntimeClass, order = order, files = Map.insert inst.key inst.entries state.files, sites = Map.insert inst.key inst.sites state.sites }

-- Record global value bindings contributed by an ambient module's
-- `global { ... }` block in exact registration order so script overload
-- merging preserves source-file declaration order across libs, ambient
-- module globals, and top-level `declare global` augmentations.
recordAmbientGlobal :: String -> Array Binding -> State -> State
recordAmbientGlobal id vs state
  | A.null vs = state
  | otherwise =
      let isCallableTy = case _ of
            TFunction _ _ _ -> true
            TIntersection parts -> A.any isCallableTy parts
            _ -> false
          addKind acc b
            | b.typeOnly = acc
            | otherwise =
                let kind = if isCallableTy b.ty then "ambient-fn" else "ambient-var"
                    kinds' = case Map.lookup b.name acc.kinds of
                      Nothing -> Map.insert b.name kind acc.kinds
                      Just "ambient-var" | kind == "ambient-fn" -> Map.insert b.name "ambient-fn" acc.kinds
                      _ -> acc.kinds
                    overloads' = acc.overloads || kind == "ambient-fn"
                in { kinds: kinds', overloads: overloads' }
          next = foldl addKind { kinds: state.kinds, overloads: state.overloads } vs
          already = Set.member id state.extensions || Map.member id state.files
          extensions = Set.insert id state.extensions
          order = if already then state.order else List.Cons id state.order
      in state { kinds = next.kinds, overloads = next.overloads, extensions = extensions, order = order }

install :: Boolean -> String -> String -> S.Stream -> Boolean -> Array Stmt -> List.List Namespace -> Array Binding -> State -> State
install extension key file s skip body spaces bindings state =
  case prepareInstall extension key file s skip body spaces bindings of
    Nothing -> state
    Just inst -> applyInstall inst state

-- Store augmentations by resolved module identity, and replace rather than
-- append a block when graph retries revisit it. Only targeted modules need
-- their export positions retained after checking.
augment :: String -> String -> String -> String -> S.Stream -> Boolean -> NamespaceInfo -> State -> State
augment owner id key file s skip n state =
  let names = Members.exports n
      exported name = List.null n.clauses || Set.member name names
      sites = map (\e -> e { part = n.at }) (Merge.collect key file s skip exported n.body n.children)
      block = { key, sites, skip, offset: S.start s n.at, at: n.at, name: CU.drop 8 n.name
              , position: file <> "(" <> S.positionAt s (S.start s n.at) <> "): error TS" }
      current = fromMaybe { base: Nothing, parts: Map.empty } (Map.lookup owner state.targets)
      updated = current { parts = Map.insert id block current.parts }
  in state { targets = Map.insert owner updated state.targets }

target :: String -> String -> S.Stream -> Boolean -> History -> Array Stmt -> Array Binding -> State -> State
target key file s skip h body bindings state =
  let sites = Merge.moduleSites key file s skip h body bindings
      add current = Just (current { base = Just sites })
  in state { targets = Map.update add key state.targets }

-- Only script declarations share their namespace value across files.
-- Merge before adding local imports, which can hide the entire namespace.
values :: State -> String -> Map.Map String (Array Binding) -> Array Binding
values state key known =
  let files = Map.delete key known
      bindings = A.concat (A.fromFoldable (Map.values files))
      combined b = Map.member b.name state.members || Map.lookup b.name state.kinds == Just "ambient-fn"
  in if Map.size files < 2 || not state.overloads && Map.isEmpty state.members then bindings else
       let merged = groups state files combined
           keep b = not (Map.member b.name merged)
       in A.filter keep bindings <> A.fromFoldable (Map.values merged)

-- The symbol table is indexed by canonical path. Overload groups follow
-- declaration order, with global augmentations applied last.
groups :: State -> Map.Map String (Array Binding) -> (Binding -> Boolean) -> Map.Map String Binding
groups state files include =
  let placed = A.partition (flip Set.member state.extensions) (A.fromFoldable (List.reverse state.order))
      orderedKeys = placed.no <> placed.yes
      orderedSet = Set.fromFoldable orderedKeys
      extraKeys = A.filter (\k -> not (Set.member k orderedSet)) (Set.toUnfoldable (Map.keys files))
      add table b
        | not (include b) = table
        | Just old <- Map.lookup b.name table = Map.insert b.name (b { ty = Values.merge old.ty b.ty }) table
        | otherwise = Map.insert b.name b table
      visit table k = foldl add table (fromMaybe [] (Map.lookup k files))
  in foldl visit Map.empty (orderedKeys <> extraKeys)

-- While checking the file that declares one of the overloads, calls
-- need the complete signature set. Keep publication file-local so that
-- revisiting a file cannot duplicate signatures.
signatures :: State -> String -> Map.Map String (Array Binding) -> Array Stmt -> Map.Map String Type
signatures state key known body =
  let restore table (Var _ storage name _ _) | lexical storage
        , Just first <- Map.lookup name state.lexicals, first.key /= key =
          Map.insert name first.ty table
      restore table _ = table
      combined = overloadSignatures state key known
  in if Map.isEmpty state.lexicals then combined else foldl restore combined body

lexical :: String -> Boolean
lexical kind = A.elem kind ["let", "const", "ambient-let", "ambient"]

overloadSignatures :: State -> String -> Map.Map String (Array Binding) -> Map.Map String Type
overloadSignatures state key known
  | state.overloads && Map.size known > 1
  , Just entries <- Map.lookup key state.files =
      let own = Set.fromFoldable (map _.name (A.filter (\e -> e.kind == "ambient-fn") entries))
      in if Set.isEmpty own then Map.empty else map _.ty (groups state known (\b -> Set.member b.name own))
  | otherwise = Map.empty

-- Imported identifiers belong to the module and may shadow script globals.
visible :: State -> Array Binding -> Map.Map String String
visible state imports
  | Map.isEmpty state.kinds = Map.empty
  | otherwise = foldl (\acc b -> if b.typeOnly then acc else Map.delete b.name acc) state.kinds imports

-- Type-only roots can be checked early but the diagnostic for a merge
-- depends on which symbol was declared first. Restore root order while
-- retaining the original slots occupied by non-root references.
rootOrder :: Array String -> Batch -> State -> State
rootOrder roots batch state
  | Map.size state.files < 2 = state
  | otherwise =
      let register table item
            | Map.member item.key state.files = Map.insert item.output.file item.key table
            | otherwise = table
          files = foldl register Map.empty batch
          keys = A.nub (A.mapMaybe (flip Map.lookup files) roots)
          known = Set.fromFoldable keys
          replace acc key = case acc.pending of
            List.Cons next rest | Set.member key known ->
              { pending: rest, order: List.Cons next acc.order }
            _ -> acc { order = List.Cons key acc.order }
          sorted = foldl replace { pending: List.fromFoldable keys, order: List.Nil } (List.reverse state.order)
      in state { order = sorted.order }

validate :: Definitions -> State -> Batch -> Batch
validate = validateWith []

validateWith :: Array Merge.Site -> Definitions -> State -> Batch -> Batch
validateWith extra defs state batch
  | Map.size state.files < 2 && Map.isEmpty state.targets && A.null extra && Map.isEmpty state.comments = batch
  | otherwise =
      let order = List.reverse state.order
          bindings = (foldl visit { seen: Map.empty, reported: Set.empty, errors: Map.empty } order).errors
          sites = A.concatMap (\k -> fromMaybe [] (Map.lookup k state.sites)) (A.fromFoldable order)
          -- A module augmentation and a global reopening may introduce
          -- the same new member, even if the owner never declared it.
          -- Compare both at the UMD path using the original token sites.
          project root
            | root.path == root.name, root.kind == "ambient-namespace"
            , Just { base: Just _, parts } <- Map.lookup root.key state.targets =
                let qualify site = site { path = root.path <> "." <> site.path }
                in A.concatMap (map qualify <<< _.sites) (A.fromFoldable (Map.values parts))
            | otherwise = []
          globals = Map.unionWith append bindings (Merge.validate (extra <> sites <> A.concatMap project extra))
          issues = foldlWithIndex validateTarget globals state.targets
          attach item =
            let found = fromMaybe [] (Map.lookup item.key issues)
                messages = case Map.lookup item.key state.comments of
                  Just pending -> Comments.finish pending found
                  Nothing -> map _.text found
                out = item.output
            -- A declaration and its augmentation can both report the
            -- same conflict. Apply suppression directives first, then
            -- omit identical diagnostics already attached to this file.
            in if A.null messages then item
               else
                 let seen = Set.fromFoldable out.errors
                     fresh = A.nub (A.filter (\msg -> not (Set.member msg seen)) messages)
                 in item { output = out { errors = out.errors <> fresh } }
      in map attach batch
  where
  validateTarget owner issues current = case current.base of
    Just base ->
      let sites = A.concatMap _.sites (A.fromFoldable (Map.values current.parts))
      in Map.unionWith append issues (Merge.validate (base <> sites))
    Nothing ->
      -- Resolving an augmentation does not add its target to the program.
      -- Without a module to augment, declarations can merge only within
      -- the same file and under the same module specifier.
      let combine a b =
            let first = if a.at < b.at then a else b
            in first { sites = a.sites <> b.sites }
          group table part = Map.insertWith combine (Tuple part.key part.name) part table
          source = A.find (\item -> item.key == owner) batch
          missing acc part =
            let mergedIssues = Map.unionWith append acc (Merge.validate part.sites)
                add text = Map.insertWith append part.key [{ at: part.offset, text: part.position <> text }] mergedIssues
            in if part.skip || CU.takeRight 2 owner /= "ts" then mergedIssues else case source of
              Nothing -> add ("2664: Invalid module name in augmentation, module '" <> part.name <> "' cannot be found.")
              Just item | A.null item.output.errors -> add ("2306: File '" <> item.output.file <> "' is not a module.")
              _ -> mergedIssues
      in foldl missing issues (foldl group Map.empty current.parts)
  visit acc key = foldl check acc (fromMaybe [] (Map.lookup key state.files))
  report e code message acc
    | e.skip || Set.member e.position acc.reported = acc
    | otherwise =
        let msg = e.position <> show code <> ": " <> message
        in acc { errors = Map.insertWith (flip append) e.key [{ at: e.offset, text: msg }] acc.errors
               , reported = Set.insert e.position acc.reported }
  check acc current = case Map.lookup current.name acc.seen of
    Nothing -> acc { seen = Map.insert current.name current acc.seen }
    Just first
      | first.key == current.key -> acc
      | current.kind == "function" && first.kind == "function" ->
          let message = "Duplicate function implementation."
          in report current 2393 message (report first 2393 message acc)
      | functionScoped current.kind && functionScoped first.kind ->
          if current.skip || Set.member current.position acc.reported then acc
          else case A.head (variableTypeErrors defs 0 current.name first.ty current.ty) of
            Just d -> report current d.code d.message acc
            Nothing -> acc
      -- The namespace-aware binder diagnoses enum conflicts as TS2567.
      | Members.isEnumStorage first.kind || Members.isEnumStorage current.kind -> acc
      | lexical first.kind || lexical current.kind ->
          let message = "Cannot redeclare block-scoped variable '" <> current.name <> "'."
          in report current 2451 message (report first 2451 message acc)
      | otherwise -> acc

-- A namespace declared in a module shadows a global namespace of the
-- same name. Only script declarations can reopen a global namespace.
hideNamespaces :: List.List Namespace -> Definitions -> Definitions
hideNamespaces spaces defs = foldl hide defs spaces
  where
  hide scope (Namespace n)
    | not (Map.member ("@namespace#" <> n.name) scope) = scope
    | otherwise =
        let remove m member = Map.delete (n.name <> "." <> member.name) m
        in foldl remove (Map.delete ("@namespace#" <> n.name) scope) (Qualified.members scope n.name)

merged :: String -> Array Stmt -> Map.Map String (Map.Map String Binding) -> Definitions -> Definitions
merged key body parts defs = foldl add Map.empty body
  where
  add acc (Alias _ name _ _ true)
    | Just fragments <- Map.lookup name parts
    , Map.size fragments > 1 && Map.member key fragments
    , Just def <- Map.lookup ("#global#" <> name) defs = Map.insert name def acc
  add acc _ = acc
