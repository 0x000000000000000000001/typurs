module Typurs.Namespaces (Checked, CheckedDeferred, check, checkWithGlobals, checkWithGlobalsDeferred, checkWithGlobalsStep, augmentations, interfaces) where

import Prelude
import Data.Array as A
import Data.Foldable (all, any, foldl)
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Typurs.ExportNames as Exposed
import Typurs.NamespaceValues as Values
import Typurs.NamespaceMembers as Members
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Typurs.Check.Scope (CheckFlags, Correlations, Globals)
import Typurs.Check.Classes (CheckStep(..), mapStep, runCheckStepSeq)
import Typurs.Checker (Binding, Pass(..), PendingBody, scopedModule, namespaceBody, bodyWithGlobals, ImportPrefix, emptyPrefix, preparePrefix, bodyWithTypes, bodyWithTypesStep)
import Typurs.Check.Library as Library
import Typurs.Check.Types (diagnostic, Definition(..), Definitions, inferred, isNamed, isClassKey, queryKey, unknownName)
import Typurs.Modules (NamespaceTypes, bindingIndex, exposeNested, exposeNestedValues, exposeScope, lookupBindings, namespaces, namespaceMarker)
import Typurs.Parser.Cursor (ExportClause, Namespace(..))
import Typurs.Syntax (LiteralOrigin(..), Diagnostic, Expr(..), FieldKind(..), Stmt(..), Type(..))

type Checked =
  { bindings :: Array Binding, members :: NamespaceTypes, diagnostics :: Array Diagnostic
  , snapshots :: Map.Map Int (Array Binding), correlations :: Correlations }

type CheckedDeferred =
  { bindings :: Array Binding, members :: NamespaceTypes, diagnostics :: Array Diagnostic
  , pending :: Array PendingBody, finalize :: Array (Array Diagnostic) -> Array Diagnostic
  , rebase :: Maybe (Definitions -> Array PendingBody), allDeferred :: Boolean
  , snapshots :: Map.Map Int (Array Binding), correlations :: Correlations }

-- Reopened global namespaces see qualified types contributed by sibling
-- declaration files. Scan just this prefix of the ordered symbol table.
-- Keep generics as references so aliases can be recursive across files.
reopened :: Definitions -> String -> Array Binding
reopened defs name =
  let prefix = name <> "."
      collect acc key = case Map.lookupGT key defs of
        Just item | CU.take (CU.length prefix) item.key == prefix ->
          case item.value of
            AliasBody params _ _ _ isInterface ->
              let arg p = { at: -1, ty: TNamed (-1) p.name [] }
                  b = { name: CU.drop (CU.length prefix) item.key, origin: FixedLiteral, isInterface, typeOnly: true, params
                      , ty: TNamed (-1) item.key (map arg params) }
              in collect (Cons b acc) item.key
            _ -> collect acc item.key
        _ -> A.fromFoldable acc
  in collect Nil prefix

-- Namespace bodies are declaration scopes, not module dependencies. Bind
-- outer declarations first so a namespace export list may refer forward.
-- Reopened namespaces share their exported classes and overload sets.
check :: Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> Checked
check = checkWithGlobals "" Map.empty Map.empty { kinds: Map.empty, hasRuntimeClass: false, correlations: Map.empty, seed: Nothing } Map.empty

checkWithGlobals :: String -> Definitions -> Map.Map String Type -> Globals -> Map.Map String String -> Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> Checked
checkWithGlobals source interfacesByName signatures globals members pass shared queries strict imports =
  checkIn (emptyPrefix shared) source members "" (if source == "" then [] else imports) interfacesByName signatures globals Nothing pass shared queries strict imports

checkWithGlobalsDeferred :: Boolean -> String -> Definitions -> Map.Map String Type -> Globals -> Map.Map String String -> Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> CheckedDeferred
checkWithGlobalsDeferred = checkWithGlobalsDeferredWith false

checkWithGlobalsDeferredWith :: Boolean -> Boolean -> String -> Definitions -> Map.Map String Type -> Globals -> Map.Map String String -> Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> CheckedDeferred
checkWithGlobalsDeferredWith provisional allowDefer source interfacesByName signatures globals members pass shared queries strict imports body declarations =
  let canDefer = allowDefer && source == "" && Map.isEmpty interfacesByName && Map.isEmpty signatures && (case pass of
        Check -> true
        _ -> false)
  in if canDefer then
       checkInDeferredWith provisional true (emptyPrefix shared) source members "" [] interfacesByName signatures globals Nothing pass shared queries strict imports body declarations
     else
       let result = checkWithGlobals source interfacesByName signatures globals members pass shared queries strict imports body declarations
       in { bindings: result.bindings, diagnostics: result.diagnostics, pending: [], finalize: \_ -> result.diagnostics
          , rebase: Nothing, allDeferred: false
          , members: result.members, snapshots: result.snapshots, correlations: result.correlations }

checkWithGlobalsStep :: Boolean -> Boolean -> Boolean -> Boolean -> String -> Definitions -> Map.Map String Type -> Globals -> Map.Map String String -> Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> CheckStep CheckedDeferred
checkWithGlobalsStep provisional useFork allowDefer deferSink source interfacesByName signatures globals members pass shared queries strict imports body declarations =
  case declarations of
    Nil | useFork && allowDefer && source == "" && Map.isEmpty interfacesByName && Map.isEmpty signatures && (case pass of
            Check -> true
            _ -> false) ->
      mapStep (\result ->
        { bindings: result.bindings, diagnostics: result.diagnostics, pending: result.pending, finalize: result.finalize
        , rebase: result.rebase, allDeferred: result.allDeferred
        , members: result.members, snapshots: result.bases, correlations: result.correlations })
        (bodyWithTypesStep provisional true true deferSink false (emptyPrefix shared) globals interfacesByName signatures Nothing pass Map.empty shared queries strict imports body)
    _ -> CheckDone (checkWithGlobalsDeferredWith provisional allowDefer source interfacesByName signatures globals members pass shared queries strict imports body declarations)

-- With skipLibCheck, independent ambient declarations only export their
-- own signatures. Their types remain symbolic until the linker qualifies
-- them. A heritage clause, initializer or export list can need a sibling
-- value, including in a descendant. Keep the two passes for those trees.
-- Check for repeated namespace names at each level. Two individually
-- independent blocks can merge declarations whose constraints refer to
-- a sibling, so a reopening also needs the preliminary binding pass.
independentAmbientBody :: Array Stmt -> Boolean
independentAmbientBody body =
  A.all isIndep body && distinctTypes
  where
  isIndep = case _ of
    Block [] -> true
    Alias _ _ _ _ _ -> true
    Var _ _ _ _ (Missing _) -> true
    Class cls -> inferred cls.parent && case cls.baseExpression of
      Nothing -> true
      Just _ -> false
    Function _ _ _ _ _ _ [] -> true
    _ -> false
  typeName = case _ of
    Alias _ name _ _ _ -> Just name
    Class cls -> Just cls.name
    _ -> Nothing
  distinctTypes =
    let names = A.mapMaybe typeName body
    in Set.size (Set.fromFoldable names) == A.length names

independentSpaces :: List Namespace -> Boolean
independentSpaces = go Set.empty
  where
  go _ Nil = true
  go seen (Cons (Namespace n) rest)
    | n.ambient && List.null n.clauses && not (Set.member n.name seen)
    , independentAmbientBody n.body =
        independentSpaces n.children && go (Set.insert n.name seen) rest
    | otherwise = false

checkIn :: ImportPrefix -> String -> Map.Map String String -> String -> Array Binding -> Definitions -> Map.Map String Type -> Globals -> Maybe (Map.Map String String) -> Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> Checked
checkIn inherited source members prefix previous interfacesByName signatures globals enclosing pass shared queries strict imports body declarations =
  let res = checkInDeferred false inherited source members prefix previous interfacesByName signatures globals enclosing pass shared queries strict imports body declarations
  in { bindings: res.bindings, diagnostics: res.diagnostics, members: res.members, snapshots: res.snapshots, correlations: res.correlations }

checkInDeferred :: Boolean -> ImportPrefix -> String -> Map.Map String String -> String -> Array Binding -> Definitions -> Map.Map String Type -> Globals -> Maybe (Map.Map String String) -> Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> CheckedDeferred
checkInDeferred allowDefer = checkInDeferredWith false allowDefer

checkInDeferredWith :: Boolean -> Boolean -> ImportPrefix -> String -> Map.Map String String -> String -> Array Binding -> Definitions -> Map.Map String Type -> Globals -> Maybe (Map.Map String String) -> Pass -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Stmt -> List Namespace -> CheckedDeferred
checkInDeferredWith provisional allowDefer inherited source members prefix previous interfacesByName signatures globals enclosing pass shared queries strict imports body declarations = case declarations of
  Nil ->
    let result = runCheckStepSeq (bodyWithTypesStep provisional false allowDefer false (source /= "") inherited globals interfacesByName signatures enclosing pass (withPeers Map.empty) shared queries strict imports body)
    in { bindings: result.bindings, diagnostics: result.diagnostics, pending: result.pending, finalize: result.finalize, rebase: result.rebase, allDeferred: result.allDeferred, members: result.members, snapshots: result.bases, correlations: result.correlations }
  _ ->
    let -- All descendant imports are appended to this array. Only
        -- declaration passes may use the shared type map.
        -- Independent signatures keep imported names symbolic and
        -- normally skip the type table altogether.
        seed = case pass of
          Declarations | shallow -> inherited
          _ -> preparePrefix inherited imports
        childGlobals = { kinds: Map.empty, hasRuntimeClass: false, correlations: Map.empty, seed: globals.seed }
        forward =
          if skipForward then { diagnostics: [], bindings: [], members: Map.empty, correlations: Map.empty, bases: Map.empty }
          else bodyWithTypes (source /= "") seed globals interfacesByName signatures enclosing Forward Map.empty shared queries strict imports body
        nsHasQuery (Namespace child) = A.any stmtHasQuery child.body || any nsHasQuery child.children
        stmtHasQuery = case _ of
          Alias _ _ ps ann _ -> typeHasQuery ann.ty || A.any tpHasQuery ps
          Var _ _ _ ty _ -> typeHasQuery ty
          Function _ _ ps params ret _ _ -> A.any tpHasQuery ps || A.any (typeHasQuery <<< _.ty) params || typeHasQuery ret
          Class cls -> A.any tpHasQuery cls.params || typeHasQuery cls.parent || A.any (\m -> typeHasQuery m.ty || typeHasQuery m.computed || typeHasQuery m.indexKey) cls.members
          _ -> false
        tpHasQuery tp = typeHasQuery tp.constraint || typeHasQuery tp.defaultType
        typeHasQuery = case _ of
          TQuery _ _ _ -> true
          TNamed _ _ args -> A.any (typeHasQuery <<< _.ty) args
          TArray t -> typeHasQuery t
          TReadonlyArray t -> typeHasQuery t
          TTuple _ ts -> A.any typeHasQuery ts
          TSlot _ _ _ _ t -> typeHasQuery t
          TUnion ts -> A.any typeHasQuery ts
          TIntersection ts -> A.any typeHasQuery ts
          TObject fs -> A.any (\f -> typeHasQuery f.ty) fs
          TFunction ps params ret -> A.any tpHasQuery ps || A.any (typeHasQuery <<< _.ty) params || typeHasQuery ret
          TKeyOf t -> typeHasQuery t
          TIndexed _ a b -> typeHasQuery a || typeHasQuery b
          TConditional _ a b c d -> typeHasQuery a || typeHasQuery b || typeHasQuery c || typeHasQuery d
          TMapped m -> typeHasQuery m.keys || typeHasQuery m.rename || typeHasQuery m.value
          TPredicate _ _ _ _ t -> typeHasQuery t
          TTemplate _ ps -> A.any (typeHasQuery <<< _.ty) ps
          TInstantiation t args -> typeHasQuery t || A.any (typeHasQuery <<< _.ty) args
          _ -> false
        skipForward = case pass of
          Declarations -> shallow && not runtime && (Set.isEmpty queries || not (any nsHasQuery declarations))
          ForwardValues -> true
          _ -> false
        add acc (Namespace n) =
          let append older =
                let prev = older.item
                    item = prev
                      { children = n.children <> prev.children
                      , exports = n.exports <> prev.exports, clauses = n.clauses <> prev.clauses }
                in { item, parts: A.snoc older.parts n }
              group = case Map.lookup n.name acc of
                Just older -> append older
                Nothing -> { item: n, parts: [n] }
          in Map.insert n.name group acc
        -- Sibling namespace declarations are local values too. Imports
        -- arriving from a different source retain their external origin.
        localSpace kinds (Namespace n)
          | n.ambient || Map.member n.name kinds = kinds
          | otherwise = Map.insert n.name "namespace" kinds
        -- Positions in other script files are unrelated to this token
        -- stream. Such classes are already available to this namespace.
        external kind = if kind == "class" then "ambient-class" else kind
        outerKinds = Map.union (foldl localSpace (Members.kinds body) declarations) (case enclosing of
          Nothing -> if globals.hasRuntimeClass then map external globals.kinds else globals.kinds
          Just earlier -> earlier)
        grouped = foldl add Map.empty (List.reverse declarations)
        combine group =
          let enums = Members.mergeEnums group.parts
          in { item: group.item { body = enums.body }, parts: enums.parts, issues: enums.diagnostics }
        -- Aliases in a sibling namespace may read inferred values. Offer
        -- them the same field types that the enclosing scope will see.
        alias (ImportAlias _) = true
        alias _ = false
        needsValues = any (\(Namespace n) -> A.any alias n.body) declarations
        -- Each child contributes a value shape and a distinct type space.
        -- Its private aliases are retained under unspellable keys.
        visit preliminary curSeed outer acc group =
          let n = group.item
              path = prefix <> n.name
              publicPath = source /= "" && (prefix == "" || n.exported || n.ambient)
              -- A global augmentation inside an ambient module has no
              -- script owner. Its outer scope still carries the namespace
              -- marker unless a local declaration has hidden it.
              visibleType = publicPath && Map.member path members
                || (prefix == "" && Map.member ("@namespace#" <> path) shared)
              peers = if visibleType then reopened shared path else []
              -- A reopening can read the other blocks' exported values by
              -- their unqualified names. Private declarations stay local.
              asBinding f = { name: f.name, ty: f.ty, params: [], typeOnly: false, origin: FixedLiteral, isInterface: false }
              storageOf name = Map.lookup (path <> "." <> name) members
              exportedValue f = isNamed f && storageOf f.name /= Nothing
              siblingValues = case A.find (\b -> not b.typeOnly && b.name == n.name) previous of
                Just { ty: TObject fs } | publicPath -> map asBinding (A.filter exportedValue fs)
                _ -> []
              visiblePeers = outer <> peers <> siblingValues
              runtimeScope = A.any (not <<< _.ambient) group.parts
              kinds = Members.kinds n.body
              include table f = case storageOf f.name of
                Just storage -> Map.insert f.name (external storage) table
                Nothing -> table
              nested = Just (foldl include outerKinds siblingValues)
              ownInterface table (Alias _ name _ _ true)
                | Set.member name selected
                , Just def@(AliasBody _ (TIntersection _) _ _ true) <- Map.lookup ("#global#" <> path <> "." <> name) shared =
                  Map.insert name def table
              ownInterface table _ = table
              combinedTypes = if publicPath && Map.member path members then foldl ownInterface Map.empty n.body else Map.empty
              multiPart = A.length group.parts > 1
              partPublicChildren part =
                if part.ambient && List.null part.clauses then part.children
                else List.filter (\(Namespace ch) -> ch.exported) part.children
              sharedChildren = if multiPart then foldl (\acc part -> partPublicChildren part <> acc) Nil group.parts else n.children
              prelimValuesOnly = preliminary && singleAmbientValuesOnly
              childPass =
                if prelimValuesOnly then ForwardValues
                else if preliminary && not needsValues then Forward
                else pass
              canDeferChild = allowDefer && A.length group.parts == 1 && (case childPass of
                Check -> true
                _ -> false)
              joined = checkInDeferredWith provisional canDeferChild curSeed source members (path <> ".") siblingValues combinedTypes Map.empty childGlobals nested childPass shared queries strict (visiblePeers <> n.recovered) n.body sharedChildren
              exported part = if part.ambient && List.null part.clauses then
                  map (Exposed.both <<< _.name) (A.concatMap Members.declared part.body) <>
                  map (\(Namespace child) -> Exposed.both child.name) (A.fromFoldable part.children)
                else A.fromFoldable part.exports
              -- An implicit export list contains only the declarations in
              -- this scope. Child members travel with the child namespace.
              -- Publishing the flattened lookup table as well would copy
              -- every descendant, including unreachable private aliases.
              -- Each ambient block has its own export context. A list
              -- in one reopening does not make sibling blocks private.
              names = A.concatMap exported group.parts
              selected = Set.fromFoldable (map _.name names)
              -- Reopenings share only exports. Check each lexical block with
              -- the merged public table when local declarations can shadow
              -- siblings. A single block needs no extra traversal.
              private part =
                let own = Members.exports part
                in not part.ambient && (not (A.null part.recovered) || A.any (\d -> not (Set.member d.name own)) (A.concatMap Members.declared part.body)
                     || any (\(Namespace child) -> not child.exported) part.children)
              isolate = not preliminary && A.length group.parts > 1 && A.any private group.parts
              publicPeer b = case A.head (split (Pattern ".") b.name) of
                Just first -> Set.member first selected || CU.take 1 first == "#"
                _ -> false
              children = A.fromFoldable sharedChildren
              childName (Namespace child) = child.name
              childNames = Set.fromFoldable (map childName children)
              siblingNames = A.filter (\b -> publicPeer b || Set.member b.name childNames) joined.bindings
              siblingKinds = Just (Map.union kinds outerKinds)
              childValue table b = case b.ty of
                TObject fs | not b.typeOnly && Set.member b.name childNames ->
                  Map.insert b.name { active: true, fields: fs } table
                _ -> table
              childValues = foldl childValue Map.empty joined.bindings
              mergedInterfaces =
                let add table b
                      | b.isInterface && b.typeOnly && Set.member b.name selected =
                          Map.insert b.name (AliasBody b.params b.ty 0 0 true) table
                      | otherwise = table
                in Map.union combinedTypes (foldl add Map.empty joined.bindings)
              checkPart part =
                let own = Members.kinds part.body
                    -- A class or function declared in this block supplies
                    -- its own call/construct signature during augmentation.
                    local table member = Map.update (\space -> Just (space { fields = A.filter isNamed space.fields })) member table
                    childScope = foldl local childValues (Map.keys own)
                    partExports = Members.exports part
                    partInterfaces = Map.filterWithKey (\name _ -> Set.member name partExports) mergedInterfaces
                    partPrivChildren = List.filter (\(Namespace ch) -> not ch.exported) part.children
                    partExpNames = Set.fromFoldable (map childName (A.filter (\(Namespace ch) -> ch.exported) (A.fromFoldable part.children)))
                    sameBlockMixed = A.concatMap (\(Namespace ch) ->
                      if Set.member ch.name partExpNames then
                        let expPart = A.filter (\(Namespace e) -> e.exported && e.name == ch.name) (A.fromFoldable part.children)
                            msg pos = diagnostic pos 2395 ("Individual declarations in merged declaration '" <> ch.name <> "' must be all exported or all local.")
                        in A.cons (msg ch.at) (map (\(Namespace e) -> msg e.at) expPart)
                      else []) (A.fromFoldable partPrivChildren)
                    inner = if List.null partPrivChildren then
                        bodyWithTypes false curSeed childGlobals partInterfaces Map.empty siblingKinds pass childScope shared queries strict (visiblePeers <> siblingNames <> part.recovered) part.body
                      else
                        let res = checkIn curSeed source members (path <> ".") siblingValues partInterfaces Map.empty childGlobals siblingKinds pass shared queries strict (visiblePeers <> siblingNames <> part.recovered) part.body partPrivChildren
                        in { diagnostics: sameBlockMixed <> res.diagnostics, bindings: res.bindings, members: res.members, correlations: res.correlations, bases: res.snapshots }
                in { part, inner }
              fragments = if isolate then map checkPart group.parts else []
              publicBody part =
                let visibleNames = Set.fromFoldable (map _.name (exported part))
                    publish stmt = A.any (\b -> Set.member b.name visibleNames) (Members.declared stmt)
                in A.filter publish part.body
              conflict d = A.elem d.code [2300, 2393, 2403, 2428, 2451, 2687, 2717]
              inChild d = A.any (\(Namespace child) -> d.at >= child.at && d.at <= child.last) children
              checked = if not isolate then joined else
                let chosen entry =
                      let included = Set.fromFoldable (map _.name (A.filter Exposed.value (exported entry.part)))
                      in A.filter (\b -> Set.member b.name included && not b.typeOnly) entry.inner.bindings
                    merged = bodyWithTypes false curSeed childGlobals Map.empty Map.empty nested pass Map.empty shared queries strict visiblePeers (A.concatMap publicBody group.parts)
                    ownIssues = A.concatMap (_.diagnostics <<< _.inner) fragments
                    -- A conflict already visible inside one block should
                    -- not be reported again from the merged public view.
                    sharedIssue d = conflict d && not (A.elem d ownIssues)
                    values = A.concatMap chosen fragments
                    changed = Set.fromFoldable (map _.name values)
                    keep b = b.typeOnly || not (Set.member b.name changed)
                in joined { bindings = A.filter keep joined.bindings <> values
                          , diagnostics = A.filter sharedIssue merged.diagnostics <> A.filter inChild joined.diagnostics <> ownIssues
                          , pending = [], finalize = \_ -> A.filter sharedIssue merged.diagnostics <> A.filter inChild joined.diagnostics <> ownIssues
                          , rebase = Nothing, allDeferred = false }
              snapshot table part =
                if part.ambient then table else case A.find (\p -> p.part.at == part.at) fragments of
                  Just entry -> Map.insert part.at entry.inner.bindings (Map.union entry.inner.bases table)
                  Nothing -> Map.insert part.at checked.bindings table
              snapshots = if preliminary then Map.empty else foldl snapshot checked.snapshots group.parts
              specs = A.concatMap _.names (A.fromFoldable (List.reverse n.clauses))
              index = bindingIndex (A.length specs) (checked.bindings <> outer)
              validate spec = if A.null (lookupBindings index spec.source) &&
                                  A.null (lookupBindings index (queryKey spec.source))
                              then [unknownName spec.at spec.source] else []
              -- A reopening in another file can begin at the same token.
              -- Its private aliases must not replace the first fragment.
              key = "namespace" <> show n.at <> source
              -- Aliasing a namespace also forwards its nested type names.
              collect table b = case A.head (split (Pattern ".") b.name) of
                Just root | root /= b.name && b.typeOnly ->
                  Map.insertWith (<>) root [b { name = CU.drop (CU.length root + 1) b.name }] table
                _ -> table
              inherited = if A.null specs then Map.empty else foldl collect Map.empty outer
              spaces = Map.union checked.members inherited
              exposed = (if prelimValuesOnly then exposeNestedValues else exposeNested) Set.empty outer queries key names specs peers checked.bindings [] spaces
              -- Keep an edge to an exported namespace. Expanding one more
              -- level here would still lose longer or cyclic alias paths.
              redirect b = case b.ty of
                TNamed _ "@namespace" []
                  | Just spec <- A.find (\s -> s.local == b.name) specs
                  , Map.member spec.source grouped
                  , not (A.any (\v -> v.name == spec.source) checked.bindings) ->
                    b { ty = TNamed (-1) "@namespace" [{ at: -1, ty: TNamed (-1) spec.source [] }] }
                _ -> b
              types = if A.null specs then namespaces exposed.surface else map redirect (namespaces exposed.surface)
              qualified = map (\b -> b { name = n.name <> "." <> b.name }) types
              field b =
                let kind = case Map.lookup b.name kinds of
                      Just "const" -> ReadonlyKey
                      Just "ambient" -> ReadonlyKey
                      _ -> NamedKey
                    at = case Map.lookup b.name kinds, b.ty of
                      Just "class", TObject fs | runtimeScope, Just ctor <- A.find isClassKey fs -> ctor.at
                      _, _ -> n.at
                in { name: b.name, ty: b.ty, at, kind, numeric: false, optional: false }
              hasValue b = not b.typeOnly && case Map.lookup b.name exposed.surface.origins of
                Just o -> not o.restricted
                Nothing -> true
              public = A.filter hasValue exposed.surface.public
              captureOrigin table b = case b.origin of
                FixedLiteral -> table
                _ -> Map.insert b.name b.origin table
              nsMembers = foldl captureOrigin Map.empty public
              nsOrigin = if Map.isEmpty nsMembers then FixedLiteral else NamespaceLiterals nsMembers
              fields = map field public
              active = not (A.null fields) || A.any Members.instantiated group.parts
              conflicts = if preliminary || not runtimeScope then [] else group.issues <> Members.mergeErrors body group.parts
              localChunk = A.cons (namespaceMarker n.name n.name (if active then TObject fields else TInfer)) (qualified <> exposed.surface.definitions)
              dedup2300 xs =
                let step acc d
                      | d.code == 2300 && A.any (\e -> e.code == 2300 && e.at == d.at && e.message == d.message) acc = acc
                      | otherwise = A.snoc acc d
                in foldl step [] xs
              diagChunk = dedup2300 (conflicts <> checked.diagnostics) <> A.concatMap validate specs
              specDiags = A.concatMap validate specs
              childFin =
                if A.null checked.pending then { count: 0, run: \_ -> diagChunk }
                else { count: A.length checked.pending
                     , run: \cs -> dedup2300 (conflicts <> checked.finalize cs) <> specDiags }
          in { locals: Cons localChunk acc.locals
             , diagnostics: if A.null diagChunk then acc.diagnostics else Cons diagChunk acc.diagnostics
             , pending: if A.null checked.pending then acc.pending else Cons checked.pending acc.pending
             , finalizers: Cons childFin acc.finalizers
             , members: Map.insert n.name types acc.members
             , snapshots: Map.union snapshots acc.snapshots
             , values: Map.insert n.name { fields, active } acc.values
             , origins: if Map.isEmpty nsMembers then acc.origins else Map.insert n.name nsOrigin acc.origins }
        empty = { locals: Nil, diagnostics: Nil, pending: Nil, finalizers: Nil, members: Map.empty, values: Map.empty, snapshots: Map.empty, origins: Map.empty }
        flattenChunks :: forall a. List (Array a) -> Array a
        flattenChunks Nil = []
        flattenChunks (Cons one Nil) = one
        flattenChunks many = A.concat (A.fromFoldable (List.reverse many))
        -- Bind the namespace itself and its peers first, so declaration order
        -- cannot change the meaning of cross-namespace references.
        entries = map combine (Map.values grouped)
        runtime = any (\(Namespace n) -> not n.ambient) declarations
        shallow = case pass of
          Forward -> true
          ForwardValues -> true
          Declarations -> independentSpaces declarations
          Check -> false
        hasDottedParent nm =
          let pfx = nm <> "."
              len = CU.length pfx
              inStmt = case _ of
                Class cls -> case cls.baseExpression of
                  Just _ -> true
                  Nothing -> case cls.parent of
                    TNamed _ pn _ -> CU.take len pn == pfx
                    _ -> false
                _ -> false
              inNs (Namespace child) = A.any inStmt child.body || any inNs child.children
          in A.any inStmt body || any (\(Namespace d) -> inNs (Namespace d)) declarations
        singleAmbientValuesOnly = case pass, entries of
          Declarations, Cons single Nil | not runtime && not needsValues && not (hasDottedParent single.item.name) -> true
          _, _ -> false
        noSingleParentInteraction = case pass, entries of
          Declarations, Cons single Nil
            | singleAmbientValuesOnly && A.null previous ->
                let nm = single.item.name
                    touches = case _ of
                      Class cls -> cls.name == nm || not (inferred cls.parent) || case cls.baseExpression of
                        Just _ -> true
                        Nothing -> false
                      ImportAlias _ -> true
                      stmt -> A.any (\d -> d.name == nm) (Members.declared stmt)
                in not (A.any touches body)
          _, _ -> false
        needsParentCheckStmt = case _ of
          Alias _ _ _ _ _ -> false
          Var _ storage _ ty _ -> inferred ty || (storage /= "const" && storage /= "let" && storage /= "var" && storage /= "ambient")
          Function _ _ _ ps ret spec _ ->
            inferred ret || spec.signature.generator || A.any (\p -> inferred p.ty || case p.pattern of
              Just _ -> true
              Nothing -> false) ps
          Class cls ->
            (case cls.baseExpression of
              Just _ -> true
              Nothing -> false)
            || A.any (\m -> inferred m.ty || not (inferred m.computed) || m.accessor /= "" || (m.method && case m.ty of
              TFunction _ _ r -> inferred r
              _ -> false)) cls.members
          _ -> true
        parentPass = if runtime && A.any needsParentCheckStmt body then pass else Forward
        visible = if shallow || noSingleParentInteraction || not runtime && all (\e -> A.null e.item.body && List.null e.item.children) entries then imports <> forward.bindings else
          let fwdOuter = imports <> forward.bindings
              fwdSeed = preparePrefix seed fwdOuter
              first = foldl (visit true fwdSeed fwdOuter) empty entries
              firstLocals = flattenChunks first.locals
              parent = runCheckStepSeq (bodyWithTypesStep provisional false true false (source /= "") seed globals interfacesByName signatures enclosing parentPass first.values shared queries strict (imports <> firstLocals) body)
              combineParent b
                | not b.typeOnly && Map.member b.name grouped
                , Just old <- A.find (\v -> not v.typeOnly && v.name == b.name) previous =
                  b { ty = Values.merge old.ty b.ty }
                | otherwise = b
              current = if A.null previous then parent.bindings else map combineParent parent.bindings
          in imports <> current <> firstLocals
        visSeed = if shallow then seed else preparePrefix seed visible
        scopes = foldl (visit false visSeed visible) empty entries
        scopeLocals = flattenChunks scopes.locals
        scopeDiagnostics = flattenChunks scopes.diagnostics
        scopePending = flattenChunks scopes.pending
        scopeFinalizers = A.fromFoldable (List.reverse scopes.finalizers)
        final = runCheckStepSeq (bodyWithTypesStep provisional false allowDefer false (source /= "") seed globals interfacesByName signatures enclosing pass (withPeers scopes.values) shared queries strict (imports <> scopeLocals) body)
        allPending = scopePending <> final.pending
        finalizeAll chunks =
          let step acc f =
                let slice = if f.count == 0 then [] else A.slice acc.off (acc.off + f.count) chunks
                in { off: acc.off + f.count, diags: Cons (f.run slice) acc.diags }
              done = foldl step { off: 0, diags: Nil } scopeFinalizers
              finalSlice = if A.null final.pending then [] else A.drop done.off chunks
              finalDiags = if A.null final.pending then final.diagnostics else final.finalize finalSlice
          in flattenChunks done.diags <> finalDiags
    in { diagnostics: scopeDiagnostics <> final.diagnostics, pending: allPending
       , finalize: if A.null allPending then \_ -> scopeDiagnostics <> final.diagnostics else finalizeAll
       , rebase: Nothing, allDeferred: false
       , bindings: map (\b -> if b.typeOnly then b else case Map.lookup b.name scopes.origins of
             Just o@(NamespaceLiterals _) -> b { origin = o }
             _ -> b) final.bindings <> scopeLocals
       , members: Map.union final.members scopes.members, snapshots: Map.union final.bases scopes.snapshots, correlations: final.correlations }

  where
  -- Hoisting a script function replaces the imported namespace value.
  -- Reattach its exported members just as for a local reopening. Token
  -- positions in the other script cannot identify local expando writes.
  withPeers spaces
    | source == "" || prefix /= "" || A.null previous || Map.isEmpty members = spaces
    | otherwise = foldl attach spaces body
  attach spaces (Function _ name _ _ _ _ _)
    | Map.member name members
    , Just peer <- A.find (\b -> not b.typeOnly && b.name == name) previous
    , TObject fields <- peer.ty =
        let local = case Map.lookup name spaces of
              Just part -> part.fields
              Nothing -> []
            external f = isNamed f && Map.member (name <> "." <> f.name) members &&
              not (A.any (\g -> g.name == f.name) local)
            extra = map (\f -> f { at = -1 }) (A.filter external fields)
        in if A.null extra then spaces else Map.insert name { fields: local <> extra, active: true } spaces
  attach spaces _ = spaces

-- Preserve declaration kind when publishing globals. Only interfaces
-- contribute fields to a declaration of the same name in another file.
interfaces :: Array Stmt -> List Namespace -> Set.Set String
interfaces body spaces =
  let collect prefix statements children =
        let name (Alias _ key _ _ true) = Just (prefix <> key)
            name _ = Nothing
            nested (Namespace n) = collect (prefix <> n.name <> ".") n.body n.children
        in A.mapMaybe name statements <> A.concatMap nested (A.fromFoldable children)
  in Set.fromFoldable (collect "" body spaces)

-- Global augmentations publish declarations directly. Export lists and
-- assignments are illegal even when every referenced local name exists.
augmentationErrors :: Definitions -> Array String -> Array Binding -> ExportClause -> Array Diagnostic
augmentationErrors shared local outer clause =
  let notAllowed = diagnostic clause.first 2666 "Exports and export assignments are not permitted in module augmentations."
      global name = Map.member name shared || Library.owner name ||
        A.elem name ["Array", "ReadonlyArray", "Promise", "undefined", "NaN", "Infinity"] ||
        case Library.global name of
          Just _ -> true
          Nothing -> false
      specifier n
        | A.elem n.source local = []
        | global n.source =
            let conflict = if n.source /= n.local then [] else
                  [diagnostic n.at 2484 ("Export declaration conflicts with exported declaration of '" <> n.source <> "'.")]
            in conflict <> [diagnostic n.at 2661 ("Cannot export '" <> n.source <> "'. Only local declarations can be exported from a module.")]
        | n.source == n.local = [diagnostic n.at 2303 ("Circular definition of import alias '" <> n.source <> "'.")]
        | A.any (\b -> b.name == n.source) outer = []
        | otherwise = [unknownName n.at n.source]
  in A.cons notAllowed (if clause.from == -1 then A.concatMap specifier clause.names else [])

-- An augmentation sees its enclosing module's imports and private names.
-- Only names declared inside "declare global" become project bindings.
augmentations :: Boolean -> Pass -> String -> Definitions -> Set.Set String -> CheckFlags -> Array Binding -> Array Binding -> Array Stmt -> List Namespace ->
  { names :: Array Binding, published :: Array Binding, diagnostics :: Array Diagnostic
  , local :: List Namespace, merge :: Set.Set String, body :: Array Stmt, children :: List Namespace }
augmentations valid pass file shared queries strict globals imports body declarations =
  let global (Namespace n) = n.name == "@global"
      blocks = List.filter global declarations
      empty = { names: [], published: [], diagnostics: [], local: declarations, merge: Set.empty, body: [], children: Nil }
      invalidBlock (Namespace n) = diagnostic n.at 2669 "Augmentations for the global scope can only be directly nested in external modules or ambient module declarations."
      remaining = List.filter (not <<< global) declarations
  in if List.null blocks then empty
     else if not valid then empty { local = remaining, diagnostics = map invalidBlock (A.fromFoldable blocks) }
     else
       let local = remaining
           -- Previously published globals are visible, but capturing them as
           -- module-private aliases again would duplicate every prior scope.
           -- Only a queried value needs its initializer before the
           -- enclosing module is checked. Capture it here, before a local
           -- declaration in a nested function can shadow its name.
           queried stmt = any (\m -> Set.member m.name queries && m.storage /= "type") (Members.declared stmt)
           outerPass = if Set.isEmpty queries || not (A.any queried body) then Forward else Declarations
           outer = (scopedModule outerPass Map.empty shared queries strict (globals <> imports) body).bindings <> imports
           members = A.concatMap (\(Namespace n) -> n.body) (A.fromFoldable (List.reverse blocks))
           children = List.concatMap (\(Namespace n) -> n.children) blocks
           -- The declarations already present in the global scope are
           -- external peers, not imports declared inside this block.
           inner = checkWithGlobals "" Map.empty Map.empty { kinds: Members.kinds members, hasRuntimeClass: true, correlations: Map.empty, seed: Nothing } Map.empty pass shared queries strict (globals <> outer) members children
           keys = map _.name inner.bindings
           invalid (Namespace n) = A.concatMap (augmentationErrors shared keys outer) (A.fromFoldable n.clauses)
           errors = inner.diagnostics <> A.concatMap invalid (A.fromFoldable blocks)
           merge = interfaces members children
           scope = "@global#" <> file
           surface = (exposeScope merge [] queries scope (map Exposed.both keys) [] outer inner.bindings [] inner.members).surface
           -- The private augmentation scope is not a new source file.
           -- A unique symbol has the same declaration identity locally
           -- and through the enclosing module's exported value.
           owner source b = case b.ty of
             TUnique at id | id == scope -> b { ty = TUnique at source }
             _ -> b
           bindings = surface.public <> surface.definitions
           names = map (owner "") bindings
           published = map (owner file) bindings
       in { names, published, diagnostics: errors, local, merge, body: members, children }
