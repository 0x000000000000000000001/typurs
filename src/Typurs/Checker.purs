module Typurs.Checker (Binding, Pass(..), signatureNames, defaultName, checker, checkModule, scopedModule, namespaceBody, bodyWithGlobals, ImportPrefix, emptyPrefix, preparePrefix, bodyWithTypes) where

import Prelude hiding (bind)
import Typurs.Check.Implicit as Implicit
import Typurs.NamespaceValues as Values
import Data.Array as A
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.Tuple (Tuple(..))
import Data.Foldable (any, foldl)
import Data.Map as Map
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Async as Async
import Typurs.Literal (unquote)
import Typurs.Check.Assertion as Assertion
import Typurs.Check.AccessorCycles as AccessorCycles
import Typurs.Check.Bindings (ambientErrors)
import Typurs.Check.Structural (conditionalTargets)
import Typurs.Check.Collection as Collection
import Typurs.Check.Calls (callSignatures, expandRest, invoke, literalInputs)
import Typurs.Check.Conditions as Conditions
import Typurs.Check.Library as Library
import Typurs.Check.LoopInference as LoopInference
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Classes (checkClass, prepareBase, classExpression, construct)
import Typurs.Check.Defaults as Defaults
import Typurs.Check.Destructure (destructure, contextualParameter, assignment, shorthand, related)
import Typurs.Check.Interpolation as Interpolation
import Typurs.Check.LiteralOrigin as LiteralOrigin
import Typurs.Check.Evolving as Evolving
import Typurs.Check.Expando as Expando
import Typurs.Check.Iteration as Iteration
import Typurs.Check.Generators as Generators
import Typurs.Check.Heritage (classCycles, interfaceErrors)
import Typurs.Check.Operators as Ops
import Typurs.Check.ObjectKeys as ObjectKeys
import Typurs.Check.ObjectMembers as ObjectMembers
import Typurs.Check.Optional as Optional
import Typurs.Check.Overloads as Overloads
import Typurs.Check.Qualified as Qualified
import Typurs.Check.Recursion as Recursion
import Typurs.Check.Relation (Use(..), assertionMismatch, assignable, assignableMember, fieldsOf, reductionOverflow, mismatch, failedRelation)
import Typurs.Check.Scope as Scope
import Typurs.Check.Scope (Context, Typed, accessErrors, beforeDeclaration, bind, carryVars, empty, fixedBinding, hoist, invalid, ok, put, readValue)
import Typurs.Check.Validation (ambientReferenceErrors, varianceErrors, aliasCycles, declarationParameters, parameterErrors, returnErrors, typeErrors)
import Typurs.Check.Spread (iterable, isSpread, objectLiteral, tupleLiteral)
import Typurs.Check.Types
import Typurs.Pattern (bindings)
import Typurs.References (assignments, lastWrites, namespaceSites, sameReference, laterConstants, forwardReferences, forwardOrder)
import Typurs.Syntax as Syntax
import Typurs.Syntax (LiteralOrigin(..), definite, isUpdate, syntheticTuple, Field, FieldKind(..), ReturnSpec, CaseClause, CatchClause, TypeParam, Diagnostic, Expr(..), Param, Property, Type(..), Stmt(..))

type Binding = Syntax.Binding

type WrittenField = { owner :: String, name :: String }

-- A bare return and an explicit return of undefined have different
-- meanings for inference when the function never produces a value.
type ReturnEvidence = { ty :: Type, keep :: Boolean, bare :: Boolean, fresh :: Boolean }

type Flow =
  { env :: Context
  , writtenField :: Maybe WrittenField
  , errors :: Array Diagnostic
  , returns :: Array ReturnEvidence
  , yields :: Array Generators.Evidence
  , exits :: Boolean
  , breaks :: Breaks
  , writes :: Boolean
  }

checker :: Boolean -> Set.Set String -> Boolean -> Array Stmt -> Array Diagnostic
checker script queries strictIndex statements =
  let initial = empty { queries = queries, noUncheckedIndexedAccess = strictIndex }
  in ordered (block (rootReceiver script initial) statements).errors

-- Arrows capture the enclosing receiver. Ordinary functions introduce
-- their own binding, even when the file has no imports or exports.
rootReceiver :: Boolean -> Context -> Context
rootReceiver script env
  | script = bind env 0 "script-this" "this" (TQuery (-2) "globalThis" []) true
  | otherwise = bind env 0 "module-this" "this" TUndefined true

ordered :: Array Diagnostic -> Array Diagnostic
ordered errors
  | A.length errors < 2 = errors
  | otherwise = (foldl distinct { seen: Map.empty, unique: [] }
      (A.sortBy (\a b -> compare a.at b.at <> compare a.code b.code <> compare a.site b.site) errors)).unique
  where
  -- A failed relation reports its first overflow at both the target and
  -- the enclosing assignment. Subsequent uses of that same failed relation
  -- report the cached failure only at the target.
  distinct acc d = case A.last acc.unique of
    Just prev | prev.at == d.at && prev.site == d.site && prev.code == d.code && prev.message == d.message -> acc
    _ | d.code == 2859 -> case Map.lookup d.message acc.seen of
          Just at | d.site >= 0 && at /= d.at -> acc
          Just _ -> acc { unique = A.snoc acc.unique d }
          Nothing -> { seen: Map.insert d.message d.at acc.seen, unique: A.snoc acc.unique d }
      | otherwise -> acc { unique = A.snoc acc.unique d }

data Pass = Forward | Declarations | Check

checkModule :: Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
checkModule = scopedModule Check Map.empty

-- A declaration pass supplies forward references for ambient namespaces.
-- Reuse the ordinary checker for the final pass, including overloads and
-- class/interface merging. Namespace values augment, never replace, calls.
scopedModule :: Pass -> Map.Map String (Array Field) -> Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
scopedModule pass namespaces shared queries strict imports body =
  let spaces = map (\fields -> { fields, active: not (A.null fields) }) namespaces
      result = namespaceBody Nothing pass spaces shared queries strict imports body
  in { bindings: result.bindings, diagnostics: result.diagnostics }

-- Each namespace block forms a new lexical scope. Outer names remain
-- available with their original assignment rules and may be shadowed.
namespaceBody :: Maybe (Map.Map String String) -> Pass -> Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding, members :: Map.Map String (Array Binding), correlations :: Scope.Correlations, bases :: Map.Map Int (Array Binding) }
namespaceBody = bodyWithGlobals { kinds: Map.empty, correlations: Map.empty } Map.empty Map.empty

-- Signature-only scopes retain annotations verbatim. The linker resolves
-- their imported names later. Hoisting still observes collisions with
-- local declarations and child namespaces. A repeated name can merge
-- generic constraints through an imported alias, so keep its full scope.
signatureNames :: Array Stmt -> Maybe (Set.Set String)
signatureNames body = case signatureInputs body of
  Just plan | plan.unique -> Just plan.names
  _ -> Nothing

type SignaturePlan = { names :: Set.Set String, unique :: Boolean }

-- A namespace which may reopen needs unique names on both sides.
-- Within one scope only merged type declarations can require another
-- imported type during hoisting. Ambient value overloads keep their
-- annotations verbatim and use the ordinary overload collector.
signatureInputs :: Array Stmt -> Maybe SignaturePlan
signatureInputs body =
  if not (A.all independent body) then Nothing
  else
    let declared = A.mapMaybe local body
        names = Set.fromFoldable declared
        distinctTypes _ =
          let types = A.mapMaybe typeName body
          in Set.size (Set.fromFoldable types) == A.length types
        unique = Set.size names == A.length declared
    in if unique || distinctTypes unit then Just { names, unique } else Nothing
  where
  typeName (Alias _ name _ _ _) = Just name
  typeName (Class cls) = Just cls.name
  typeName _ = Nothing
  independent (Block []) = true
  independent (Alias _ _ _ _ _) = true
  independent (Var _ _ _ _ (Missing _)) = true
  independent (Class cls) = inferred cls.parent
  independent _ = false
  local (Alias _ name _ _ _) = Just name
  local (Var _ _ name _ _) = Just name
  local (Class cls) = Just cls.name
  local _ = Nothing

declarationInputs :: Maybe SignaturePlan -> Set.Set String -> Map.Map String { fields :: Array Field, active :: Boolean } -> Array Stmt -> Array Binding -> Array Binding
declarationInputs plan queries namespaces body imports
  | A.null imports = []
  | Just { names } <- plan =
      let needed = Set.union names (Map.keys namespaces)
      in if Set.isEmpty needed then []
         else A.filter (\b -> Set.member b.name needed) imports
  -- A derived class reads the static side of its base and follows
  -- arbitrary type aliases to assemble the instance. Retain all type
  -- definitions, but install values only for the roots of those reads,
  -- typeof queries, and names which can collide with local declarations.
  | otherwise = if A.all passive body then
      let names = Set.fromFoldable (A.concatMap uses body)
          needed = Set.union names (Map.keys namespaces)
      in A.filter (\b -> b.typeOnly || Set.member b.name needed || Set.member b.name queries) imports
    else imports
  where
  passive (Block []) = true
  passive (Alias _ _ _ _ _) = true
  passive (Class { baseExpression: Nothing }) = true
  passive (Var _ _ _ _ (Missing _)) = true
  passive (Var _ _ _ _ (Literal _ _ _)) = true
  passive _ = false
  uses (Class cls) = case cls.parent of
    TNamed _ parent _ -> [cls.name, fromMaybe parent (A.head (split (Pattern ".") parent))]
    _ -> [cls.name]
  uses (Var _ _ name _ _) = [name]
  uses (Alias _ name _ _ _) = [name]
  uses _ = []

-- An unparenthesized qualified default export aliases the member's
-- type and namespace as well as exporting its evaluated value.
-- Bracket access, assertions and other expressions are values only.
defaultName :: Int -> Expr -> Maybe String
defaultName at (Identifier pos name) | pos == at + 1 = Just name
defaultName at (Member _ obj name) = map (\root -> root <> "." <> name) (defaultName at obj)
defaultName _ _ = Nothing

-- An independent declaration list exports its own annotated signatures.
-- Build those bindings in source order without a pair of intermediate
-- lookup tables. A function's parameter scope can still bind typeof.
signatureBindings :: Set.Set String -> Array Stmt -> Array Binding
signatureBindings queries = A.concatMap expose
  where
  value name ty = { name, ty, typeOnly: false, origin: FixedLiteral, isInterface: false, params: [] }
  expose = case _ of
    Alias _ name params annotation isInterface ->
      let ty = if isInterface then Scope.ownSignaturesFirst annotation.ty else annotation.ty
      in [{ name, ty, typeOnly: true, origin: FixedLiteral, isInterface, params }]
    Var _ _ name ty _ -> case ty of
      TFunction _ _ _ | not (Set.isEmpty queries) -> [value name (captureQueries (const Nothing) ty)]
      _ -> [value name ty]
    Class cls ->
      [ { name: cls.name, ty: Shape.instanceType Map.empty cls TInfer, typeOnly: true, origin: FixedLiteral, isInterface: false, params: cls.params }
      , value cls.name (Shape.classValue cls TInfer) ]
    _ -> []

type BodyBinder = Scope.Globals -> Definitions -> Map.Map String Type -> Maybe (Map.Map String String) -> Pass ->
  Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding, members :: Map.Map String (Array Binding), correlations :: Scope.Correlations, bases :: Map.Map Int (Array Binding) }

bodyWithGlobals :: BodyBinder
bodyWithGlobals globals interfaces signatures outer pass namespaces shared =
  bodyWithTypes false (emptyPrefix shared) globals interfaces signatures outer pass namespaces shared

-- Sibling namespace blocks see a common prefix of imported declarations.
-- Share its persistent type map. Values still need the local lexical level
-- and the enclosing namespace's storage kinds. They can write query and
-- UMD keys during binding, so replay those keys in their original order.
type ImportPrefix = { types :: Definitions, rest :: Array Binding, count :: Int }

emptyPrefix :: Definitions -> ImportPrefix
emptyPrefix shared = { types: shared, rest: [], count: 0 }

preparePrefix :: ImportPrefix -> Array Binding -> ImportPrefix
preparePrefix old imports
  | old.count == A.length imports = old
  | otherwise =
      let reusable b = b.typeOnly && CU.take 8 b.name /= "@typeof#" &&
            CU.take 8 b.name /= "#typeof#" && CU.take 5 b.name /= "@umd#"
          parts = A.partition reusable (A.drop old.count imports)
          install defs b = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) defs
      in { types: foldl install old.types parts.yes, rest: old.rest <> parts.no, count: A.length imports }

bodyWithTypes :: Boolean -> ImportPrefix -> BodyBinder
bodyWithTypes script prefix globals interfaces signatures outer pass namespaces shared queries strictIndex imports statements =
  let plan = case pass of
        Check -> Nothing
        _ -> signatureInputs statements
      disjoint names = Map.isEmpty shared || not (any (flip Map.member shared) names)
      -- Type imports are installed at the enclosing level. The same
      -- is true of values in a namespace. Only module-level value
      -- imports can conflict with one of these local declarations.
      noConflict names = case outer of
        Just _ -> true
        Nothing -> A.all (\b -> b.typeOnly || not (Set.member b.name names)) imports
  in case plan of
    Just { unique: true, names }
      | Map.isEmpty namespaces && Map.isEmpty interfaces && Map.isEmpty signatures
      , not (Set.member "await" names || Set.member "this" names)
      , disjoint names, noConflict names ->
        { diagnostics: [], bindings: signatureBindings queries statements, members: Map.empty
        , correlations: Map.empty, bases: Map.empty }
    _ ->
      let -- A repeated local type can also merge with an entry in
          -- the shared scope. Its bounds may depend on imported names.
          isolated = case plan of
            Just s | not s.unique && not (disjoint s.names) -> Nothing
            _ -> plan
          -- The signature-only path filters imported types as well as
          -- values. Reuse the prefix only if every type would be installed.
          seed = case pass, isolated of
            Check, _ -> emptyPrefix shared
            _, Just _ -> emptyPrefix shared
            _, Nothing -> prefix
          inputs = case pass of
            Check -> imports
            _ -> declarationInputs isolated queries namespaces statements
              (if seed.count == 0 then imports else seed.rest <> A.drop seed.count imports)
      in scopedBindings script seed.types globals interfaces signatures outer pass namespaces shared queries strictIndex inputs statements

scopedBindings :: Boolean -> Definitions -> BodyBinder
scopedBindings script initialDefs globals interfaces signatures outer pass namespaces shared queries strictIndex inputs statements =
  let level = case outer of
        Just _ -> -1
        Nothing -> 0
      initial = foldl addImport (empty { level = level, globalCorrelations = globals.correlations, defs = initialDefs, queries = queries, noUncheckedIndexedAccess = strictIndex }) inputs
      lexical = case outer of
        Just _ -> bind initial 0 "namespace-this" "this" TAny true
        Nothing -> rootReceiver script initial
      -- A merged interface can query a namespace value before ordinary
      -- value binding. Seed just the requested type queries so a local
      -- class, function or enum can still merge with its namespace.
      seedQuery defs name = case Map.lookup name namespaces of
        Just { fields, active: true }
          | Set.member name queries, name /= "default", not (Map.member (queryKey name) defs) ->
              Map.insert (queryKey name) (AliasBody [] (TObject fields) 0 0 false) defs
        _ -> defs
      roots = foldl seedQuery lexical.defs (Map.keys namespaces)
      hoisted = hoist (lexical { level = 0, defs = roots }) statements
      namespaceFields name env = case Map.lookup name namespaces of
        Just { fields, active: true } -> case Map.lookup name env.values of
          Just old | Nothing <- outer, Map.member ("@namespace#" <> name) shared ->
            let ty = Values.merge old.ty (TObject fields)
            in put env name (old { ty = ty, declared = ty })
          Just old | old.level == env.level ->
            let ty = augment fields old.ty
            in put env name (old { ty = ty, declared = ty })
          _ -> bind env 0 "namespace" name (TObject fields) true
        _ -> env
      augmentedScope = foldl (flip namespaceFields) hoisted.env (Map.keys namespaces)
      scope = Scope.bindAliases statements (hoisted { env = augmentedScope })
      -- The public binding retains this file's own fragment. Inside a
      -- script, reads use the complete interface assembled across files.
      merged = if Map.isEmpty interfaces then scope.env else
        let local = scope.env
        in local { defs = Map.union interfaces local.defs }
      updateSignature table (Tuple name ty) =
        let replace local = case Map.lookup name initial.values of
              Just prior | prior.level < 0 && A.elem local.storage ["let", "const", "ambient-let", "ambient"] ->
                Just (prior { ty = ty, declared = ty })
              _ -> Just (local { ty = ty, declared = ty })
        in Map.update replace name table
      start = if Map.isEmpty signatures then merged else
        merged { values = foldl updateSignature merged.values (Map.toUnfoldable signatures :: Array (Tuple String Type)) }
      step flow stmt =
        let next = statement flow stmt
            update name = next { env = namespaceFields name next.env }
        in case stmt of
          Class cls ->
            let augmented = update cls.name
                invalidInherited = case Map.lookup cls.name namespaces, Scope.parentValue next.env cls of
                  Just space, TObject fields ->
                    let invalidMember member = case fieldNamed member.name fields of
                          Just base -> not (assignableMember next.env.defs member.ty base)
                          _ -> false
                    in A.any invalidMember space.fields
                  _, _ -> false
            in if invalidInherited then augmented { errors = A.snoc augmented.errors (diagnostic cls.at 2417
                 ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'typeof " <> describeType cls.parent <> "'.")) }
               else augmented
          Function _ name _ _ _ spec _ | not spec.overload -> update name
          Var _ _ name _ _ | Map.member name signatures, Just prior <- Map.lookup name start.values
            , prior.level < 0 -> next { env = put next.env name prior }
          _ -> next
      run = if Map.isEmpty namespaces && Map.isEmpty signatures then statement else step
      -- skipLibCheck still needs overloads, forward class references and
      -- literal value types. Hoisting supplies annotated declarations, so
      -- avoid traversing their constraints just to discard the diagnostics.
      bindDeclaration flow stmt = case stmt of
        -- A standalone ambient class without heritage was bound in full
        -- by hoist. A merge, replacement or query can still require the
        -- ordinary second binding, as can any forward base reference.
        Class cls | cls.ambient, inferred cls.parent
          , not (Map.member cls.name namespaces || Set.member cls.name queries)
          , not (Map.member cls.name signatures || Map.member cls.name interfaces)
          , Just valueClass <- Map.lookup cls.name flow.env.values
          , valueClass.at == cls.at && valueClass.storage == "ambient-class"
          , Just (AliasBody _ _ site _ false) <- Map.lookup cls.name flow.env.defs
          , site == cls.at -> flow
        Class cls ->
          let bound = case cls.baseExpression of
                Just _ -> (prepareBase check flow.env cls).env
                Nothing -> Scope.defineClass flow.env cls true
          in flow { env = namespaceFields cls.name bound }
        Var _ _ _ _ (Missing _) -> flow
        Var _ _ _ _ _ -> run flow stmt
        Destructure _ _ _ _ -> run flow stmt
        _ -> flow
      result = case pass of
        Forward -> startFlow start []
        Declarations -> foldl bindDeclaration (startFlow start []) statements
        Check ->
          let active = trackWrites start statements
          in checkList run (startFlow (seedQueries active statements) (scope.errors <> classCycles active statements)) statements
      -- Export lists expose the declaration-site type. Element evidence
      -- belongs to local flow and to expressions evaluated in that flow.
      publicType binding = case binding.arrayState of
        Scope.Ordinary | binding.storage == "function" || binding.storage == "ambient-fn" || not binding.explicit && binding.storage == "const"
                       , TObject fs <- binding.declared, A.any isCall fs -> binding.declared
        Scope.Ordinary | not binding.explicit || not (binding.storage == "const" || binding.storage == "let" || binding.storage == "var") -> binding.ty
        _ -> binding.declared
      literals = LiteralOrigin.wideningNames result.env statements
      exportedOrigin name v = case v.origin of
        NamespaceLiterals _ -> v.origin
        _ | not (Set.member name literals) -> FixedLiteral
        FreshLiteral -> FreshLiteral
        _ -> InferredLiteral
      value name = map (\v -> {name, ty: publicType v, origin: exportedOrigin name v, isInterface: false, typeOnly: false, params: []}) (Map.lookup name result.env.values)
      alias at name = case Map.lookup name (if Map.member name interfaces then scope.env.defs else result.env.defs) of
        Just (AliasBody params ty pos _ isInterface) | pos == at -> Just { name, ty, origin: FixedLiteral, isInterface, typeOnly: true, params }
        _ -> Nothing
      expose = case _ of
        Destructure _ pattern _ _ -> A.mapMaybe (value <<< _.name) (bindings pattern)
        -- Hoisting has already combined all ambient signatures in the
        -- first binding. Export it once, including through namespace imports.
        Var at storage name _ _ | storage == "ambient-fn" || Scope.isEnum storage -> case Map.lookup name result.env.values of
          Just fn | fn.at == at ->
            let ty = case Map.lookup name scope.env.values of
                  Just original | Map.member name signatures -> original.ty
                  _ -> fn.ty
            in [{ name, ty, origin: FixedLiteral, isInterface: false, typeOnly: false, params: [] }]
          _ -> []
        Var at _ "default" _ term@(Member _ _ _)
          | Just target <- defaultName at term, Map.member target result.env.defs
          , Just {ty: TInfer} <- value "default" -> []
        -- A class supplied directly to export = contributes its
        -- instance type as well as a constructor. A local variable
        -- containing a constructor still has only a value meaning.
        Var _ _ "=" _ (ClassExpr _ cls)
          | Just ctor@{ty: TObject fs} <- value "="
          , Just {ty: TFunction _ _ instanceTy} <- A.find isClassKey fs ->
              [ctor, ctor { typeOnly = true, params = cls.params, ty = instanceTy }]
        Var _ _ name _ _ -> A.fromFoldable (value name)
        Function _ name _ _ _ spec _ | not spec.overload -> A.fromFoldable (value name)
        Class cls -> A.catMaybes [alias cls.at cls.name, value cls.name]
        ImportAlias a -> A.catMaybes [alias a.at a.name, value a.name]
        Alias at name _ _ _ -> A.fromFoldable (alias at name)
        _ -> []
      -- A computed heritage expression has no source-level name.
      -- Snapshot the checked value by declaration site without adding a
      -- synthetic export or a binding to the shared script scope.
      base table (Class cls) | Just _ <- cls.baseExpression, TNamed _ name _ <- cls.parent
                             , Just binding <- value name = Map.insert cls.at [binding] table
      base table _ = table
      locals = A.concatMap expose statements
      extra (Tuple name space)
        | not space.active && not (A.any (\b -> b.name == name) locals) =
            [{ name, ty: TNamed (-1) "@namespace" [], origin: FixedLiteral, isInterface: false, typeOnly: true, params: [] }]
        | not space.active || A.any (\b -> b.name == name && not b.typeOnly) locals = []
        -- Publish only this fragment, so a retry never adds a peer's
        -- fields to the table a second time.
        | Map.member ("@namespace#" <> name) shared =
            [{ name, ty: TObject space.fields, origin: FixedLiteral, isInterface: false, typeOnly: false, params: [] }]
        | otherwise = A.fromFoldable (value name)
      -- Forward the public type space of a namespace alias across both
      -- namespace and module boundaries, never its private declarations.
      inherited entry = case entry.definition of
        AliasBody params ty _ _ isInterface -> Just { name: entry.name, ty, typeOnly: true, origin: FixedLiteral, isInterface, params }
        _ -> Nothing
      collect acc a = case alias a.at ("@namespace#" <> a.name) of
        Nothing -> acc
        Just marker ->
          let types = A.mapMaybe inherited (Qualified.members result.env.defs a.name)
              full = map (\b -> b { name = a.name <> "." <> b.name }) types
          in { bindings: acc.bindings <> [marker] <> full, members: Map.insert a.name types acc.members }
      facets acc (Var at _ "default" _ term@(Member _ _ _)) | Just target <- defaultName at term =
        let named = case Map.lookup target result.env.defs of
              Just (AliasBody params ty _ _ isInterface) ->
                [{ name: "default", ty, params, typeOnly: true, origin: FixedLiteral, isInterface }]
              _ -> []
            members = A.mapMaybe inherited (Qualified.members result.env.defs target)
            -- Retain the namespace marker even when the owner is an
            -- import and the qualified member types live in another file.
            space = if A.null members then [] else
              [{ name: "@namespace#default", ty: Qualified.marker target (fromMaybe TInfer (map _.ty (value "default")))
               , params: [], typeOnly: true, origin: FixedLiteral, isInterface: false }]
            table = if A.null members then acc.members else Map.insert "default" members acc.members
        in { bindings: acc.bindings <> named <> space, members: table }
      facets acc _ = acc
      aliases = foldl collect { bindings: [], members: Map.empty } scope.aliases
      spaces = if Map.member "default" result.env.values then foldl facets aliases statements else aliases
  in { diagnostics: ordered result.errors, members: spaces.members, correlations: result.env.correlations
     , bases: foldl base Map.empty statements
     , bindings: locals <> A.concatMap extra (Map.toUnfoldable namespaces) <> spaces.bindings }
  where
  augment fields ty = case ty of
    TObject fs -> TObject (fields <> fs)
    TFunction _ _ _ -> TObject (A.cons (call ty) fields)
    TIntersection ts -> TObject (map call ts <> fields)
    _ -> TIntersection [ty, TObject fields]
  call ty = { at: -1, numeric: false, kind: CallKey, name: "", ty, optional: false }
  addImport env binding =
    if binding.typeOnly then env { defs = Map.insert binding.name (AliasBody binding.params binding.ty 0 (-1) binding.isInterface) env.defs }
    else
      let install = Scope.declareBinding true binding.origin
          storage = case outer of
            Just kinds -> fromMaybe "outer" (Map.lookup binding.name kinds)
            Nothing -> "import"
      in case Map.lookup binding.name globals.kinds of
        Just kind ->
          let bound = install (env { level = -1 }) 0 kind binding.name binding.ty true
          in bound { level = env.level }
        Nothing ->
          let at = if storage == "class" then Scope.classSite binding.ty else 0
          in install env at storage binding.name binding.ty true

-- Each lexical scope contributes writes to its own mutable bindings.
-- The surrounding function has already recorded writes to outer names.
-- Preserve those positions across nested calls, including IIFEs that
-- return a closure. A same-named parameter is a different binding.
trackWrites :: Context -> Array Stmt -> Context
trackWrites env statements =
  let collect names = case _ of
        Var _ "let" key _ _ -> Set.insert key names
        Destructure "let" pattern _ _ ->
          foldl (\acc b -> Set.insert b.name acc) names (bindings pattern)
        _ -> names
      entry = env.fn > 0 && env.level == env.fnLevel
      candidates = if entry then assignments statements else foldl collect Set.empty statements
      add table (Tuple name pos) = case Map.lookup name env.values of
        Just b | b.level == env.level && (b.storage == "let" || b.storage == "parameter") ->
          Map.insert b.at pos table
        _ -> table
  in if Set.isEmpty candidates then env else
       env { lastWrites = foldl add env.lastWrites (Map.toUnfoldable (lastWrites candidates statements) :: Array (Tuple String Int)) }

block :: Context -> Array Stmt -> Flow
block env statements =
  let uninitialized = case _ of
        -- A captured let that has no writes cannot be initialized by the
        -- time the closure runs. Function-scoped var is exempt.
        Var at "let" name t v@(Missing _) | not (definite v || inferred t) -> Just {at, name}
        _ -> Nothing
      candidates = A.mapMaybe uninitialized statements
      base = if A.null candidates then env else
        let writes = assignments statements
            record acc p = if Set.member p.name writes then acc else Set.insert p.at acc
        in env { neverAssigned = foldl record env.neverAssigned candidates }
      scope = hoist base statements
      active = trackWrites scope.env statements
  in checkList statement (startFlow (seedQueries active statements) (scope.errors <> classCycles active statements)) statements

-- var is visible throughout the enclosing function, but its type can
-- depend on a collection or initializer encountered later. If an earlier
-- site refers to such a binding, repeat flow analysis with only its type
-- seeded. The original assignment state and shadowing stay intact.
checkList :: (Flow -> Stmt -> Flow) -> Flow -> Array Stmt -> Flow
checkList ordinary start statements | start.env.level /= start.env.fnLevel = foldl ordinary start statements
checkList ordinary start statements =
  let -- A callable's body may observe properties assigned later in the
      -- enclosing block. Use the same assignment rules in a temporary
      -- environment so that ordinary reads keep their original ordering.
      targetMembers env name at =
        let add scope item = case Expando.assignment item of
              Just site | site.owner == name, site.start > at
                , Just next <- Expando.extend infer statements scope site -> next.env
              _ -> scope
        in foldl add env statements
      visit flow stmt = case stmt of
        Function at name _ _ _ spec _ | spec.signature.ownsNewTarget ->
          ordinary (flow { env = targetMembers flow.env name at }) stmt
        Var at "const" name TInfer (Arrow start ns ps result spec body) | spec.ownsNewTarget ->
          let closure = bind flow.env at "function" name (Scope.provisional spec ns ps result) true
              future = targetMembers closure name at
              typed = functionValue false future (Recursion.enter spec.self (Just {at, name})) Assignment at TInfer start ns ps result spec body
          in statementWithInitializer (Just typed) flow stmt
        _ -> ordinary flow stmt
      run flow stmt = case Expando.assignment stmt of
        Just site | Just update <- Expando.extend infer statements flow.env site ->
          flow { env = update.env, writtenField = Nothing, errors = flow.errors <> update.errors }
        _ -> case stmt of
          Var at "const" name target value@(Arrow _ _ _ _ _ _)
            | not (inferred target)
            , Just typed <- Expando.annotated check (flow.env { initializing = at }) statements at name target value ->
                statementWithInitializer (Just typed) flow stmt
          Function at name _ _ _ spec _ | not spec.overload
            , Just b <- Map.lookup name flow.env.values, b.at == at
            , TObject fields <- b.ty, A.any isCall fields ->
              let current = visit flow stmt
              in current { env = Expando.restore statements name fields current.env }
          _ -> visit flow stmt
      checked = foldl run start statements
      candidate acc at name ty
        | not (inferred ty) = acc
        | otherwise = case Map.lookup name checked.env.values of
            Just b | b.at == at && not (inferred b.declared) && not (isAny b.declared) -> Set.insert name acc
            _ -> acc
      names = foldl (Scope.foldVars candidate) Set.empty statements
      seed acc site = case Map.lookup site.name acc.env.values, Map.lookup site.name checked.env.values of
        Just prior, Just final | prior.storage == "var" && inferred prior.ty && prior.at == final.at && site.at < prior.at ->
          let declared = final.declared
          in { changed: true, env: put acc.env site.name (prior { ty = declared, declared = declared }) }
        _, _ -> acc
      -- Inspect one statement at a time: its own lexical declarations
      -- shadow uses inside it, not declarations in the preceding statement.
      scan acc stmt = foldl seed acc (namespaceSites names [stmt])
  in if Set.isEmpty names then checked else
       let prior = foldl scan { env: start.env, changed: false } statements
       in if prior.changed then foldl run (start { env = prior.env }) statements else checked

-- A call or type query can precede its factory declaration. Publish
-- hoisted functions, queried types and captured constants. A constant's
-- declared type is visible inside a closure, but its value remains
-- uninitialized in the declaring scope until the normal checking pass.
seedQueries :: Context -> Array Stmt -> Context
seedQueries env statements =
  if Set.isEmpty env.queries && Set.isEmpty forward then env
  else case A.findLastIndex queried statements of
      Nothing -> env
      Just i ->
        let collect scope stmt = case stmt of
              Var _ _ _ TInfer _ -> (statement (startFlow scope []) stmt).env
              Function _ name _ _ TInfer _ _ | Set.member name env.queries -> (statement (startFlow scope []) stmt).env
              Destructure _ _ _ _ -> (statement (startFlow scope []) stmt).env
              _ -> scope
            captured = if Set.isEmpty env.queries then env else foldl collect env (A.take (i + 1) statements)
            inferFunction scope stmt = (statement (startFlow scope []) stmt).env
            roots = Set.union env.queries forward
            provisional = foldl inferFunction captured (forwardOrder roots statements)
            publish defs name = case Map.lookup (queryKey name) provisional.defs of
              Just binding -> Map.insert (queryKey name) binding defs
              _ -> defs
            retain values name = case Map.lookup name provisional.values of
              Just binding | binding.storage == "function" -> Map.insert name binding values
              Just binding | binding.storage == "const", Set.member name captures
                , Just prior <- Map.lookup name values, prior.at == binding.at ->
                  Map.insert name (prior { declared = binding.ty, arrayState = binding.arrayState }) values
              _ -> values
        in env { defs = foldl publish env.defs env.queries, values = foldl retain env.values roots }
  where
  later at name = case Map.lookup name env.values of
    Just b -> b.storage == "const" && b.at > at && b.level == env.level && inferred b.ty
    _ -> false
  captures = if A.length statements < 2 then Set.empty else laterConstants later statements
  forward = if A.length statements < 2 then Set.empty else Set.union captures (forwardReferences statements)
  queried = case _ of
    Var _ _ _ _ (Missing _) -> false
    Var _ _ name TInfer _ -> Set.member name env.queries || Set.member name captures
    Destructure _ pattern _ _ -> A.any (\b -> Set.member b.name env.queries) (bindings pattern)
    Function _ name _ _ TInfer _ _ -> Set.member name env.queries || Set.member name forward
    _ -> false

startFlow :: Context -> Array Diagnostic -> Flow
startFlow env errors = { env, writtenField: Nothing, errors, returns: [], yields: [], exits: false, breaks: Map.empty, writes: false }

-- A successful direct write establishes presence for a following
-- property read. This fact belongs to the statement list, never to the
-- structural type of its owner or to a captured binding.
fieldWrite :: Expr -> Typed -> Maybe WrittenField
fieldWrite (Binary _ _ "=" lhs _) checked
  = if not (A.null checked.errors) || not (present checked.ty) then Nothing else case lhs of
      Member _ (Identifier _ owner) name -> Just { owner, name }
      Index _ (Identifier _ owner) (Literal _ text TString) -> Just { owner, name: unquote text }
      _ -> Nothing
  where
  -- Inspect the checked result so typed variables and calls count too.
  -- Unresolved generics, any, and unions containing undefined may still
  -- leave the field absent from a subsequent read.
  present = case _ of
    TLiteral _ _ -> true
    TString -> true
    TBoolean -> true
    TNumber -> true
    TSymbol -> true
    TObject _ -> true
    TArray _ -> true
    TReadonlyArray _ -> true
    TTuple _ _ -> true
    TFunction _ _ _ -> true
    TUnion arms -> A.all present arms
    _ -> false
fieldWrite _ _ = Nothing

-- Only a direct path may consume the fact. Calls, writes through aliases,
-- control flow and closures fall back to the ordinary declared type.
fieldRead :: Context -> WrittenField -> Expr -> Context
fieldRead env fact expr =
  let matches owner name = owner == fact.owner && name == fact.name
      path (Member _ (Identifier _ owner) name) = matches owner name
      path (Index _ (Identifier _ owner) (Literal _ name TString)) = matches owner (unquote name)
      path (Member _ base _) = path base
      path (Index _ base (Literal _ _ _)) = path base
      path _ = false
  in case Map.lookup fact.owner env.values of
    Just binding | path expr && binding.storage == "const" && binding.fn == env.fn
      , TObject fields <- resolve env.defs binding.ty
      , Just field <- fieldNamed fact.name fields
      , field.optional
      , NamedKey <- field.kind ->
          let present f = if sameField f field then f { optional = false } else f
              local = binding { ty = TObject (map present fields) }
          in env { values = Map.insert fact.owner local env.values }
    _ -> env

statement :: Flow -> Stmt -> Flow
statement flow stmt = statementWithInitializer Nothing flow stmt

-- A comma discards its left value, but its writes are visible both
-- to the right operand and beyond the expression. Reuse statement
-- checking for destructuring, assertions and evolving arrays.
commaLeft :: Flow -> Int -> Int -> Expr -> Flow
commaLeft flow at rightAt left =
  let done = statement flow (Expression left)
  in if Ops.unused left then
       done { errors = A.snoc done.errors ((diagnostic at 2695 "Left side of comma operator is unused and has no side effects.") { site = rightAt }) }
     else done

-- Keep the syntactic initializer for declaration-specific rules.
-- In particular (effect(), []) is not a directly evolving array.
commaPrefix :: Flow -> Expr -> Flow
commaPrefix incoming (Binary at rightAt "," left right) =
  commaPrefix (commaLeft incoming at rightAt left) right
commaPrefix incoming _ = incoming

lastOperand :: Expr -> Expr
lastOperand (Binary _ _ "," _ right) = lastOperand right
lastOperand value = value

-- A property test can also initialize its receiver. Transfer the
-- effects of a comma prefix or a direct local write to the branch.
-- Never turn a property assignment into a second getter call.
assignedReceiver :: Expr -> Maybe { write :: Expr, read :: Expr }
assignedReceiver = case _ of
  Member at write@(Binary _ _ "," _ _) key ->
    Just { write, read: Member at (lastOperand write) key }
  Index at write@(Binary _ _ "," _ _) key@(Literal _ _ _) ->
    Just { write, read: Index at (lastOperand write) key }
  Member at write@(Binary _ _ "=" lhs@(Identifier _ _) _) key ->
    Just { write, read: Member at lhs key }
  Index at write@(Binary _ _ "=" lhs@(Identifier _ _) _) key@(Literal _ _ _) ->
    Just { write, read: Index at lhs key }
  Unary at "!" value -> map (\r -> r { read = Unary at "!" r.read }) (assignedReceiver value)
  Binary at pos op value lit@(Literal _ _ _) | A.elem op ["===", "!==", "==", "!="] ->
    map (\r -> r { read = Binary at pos op r.read lit }) (assignedReceiver value)
  _ -> Nothing

statementWithInitializer :: Maybe Typed -> Flow -> Stmt -> Flow
statementWithInitializer _ incoming (Expression (Binary at rightAt "," left right)) =
  statement (commaLeft incoming at rightAt left) (Expression right)
-- The receiver and its comma prefix run before the right hand side.
statementWithInitializer _ incoming (Expression (Binary start pos "=" (Member at obj@(Binary _ _ "," _ _) key) rhs)) =
  statement (commaPrefix incoming obj) (Expression (Binary start pos "=" (Member at (lastOperand obj) key) rhs))
statementWithInitializer _ incoming (Expression (Binary start pos "=" (Index at obj@(Binary _ _ "," _ _) key) rhs)) =
  statement (commaPrefix incoming obj) (Expression (Binary start pos "=" (Index at (lastOperand obj) key) rhs))
statementWithInitializer Nothing incoming stmt@(Var site _ _ ann value@(Binary _ _ "," _ _)) =
  let env = incoming.env
      done = commaPrefix (incoming { env = env { initializing = site } }) value
      -- The assignment concerns the result of the entire expression.
      -- Pass a contextual signature to an arrow before checking its body.
      checked = case lastOperand value of
        fn@(Arrow _ _ _ _ _ _) -> check done.env Assignment site ann fn
        right ->
          let actual = infer done.env right
          in if inferred ann then actual else
               actual { errors = actual.errors <> mismatch done.env.defs Assignment site actual.ty ann }
      next = done { env = done.env { initializing = env.initializing }, yields = incoming.yields }
  in statementWithInitializer (Just checked) next stmt
statementWithInitializer _ incoming (If test@{ expr: Binary at rightAt "," left right } yes no) =
  statement (commaLeft incoming at rightAt left) (If (test { expr = right }) yes no)
statementWithInitializer initializer incoming stmt =
  let before = case incoming.writtenField of
        Just _ -> incoming { writtenField = Nothing }
        Nothing -> incoming
      env = before.env
      readScope e = case incoming.writtenField of
        Just field -> fieldRead env field e
        Nothing -> env
      flow = case env.generator of
        Just g | not g.explicit -> before { yields = before.yields <> Generators.collect check env stmt }
        _ -> before
      append errors = flow.errors <> errors
      annotationErrors ty = Scope.checkNames env env.defs (\defs -> typeErrors defs ty)
  in case stmt of
    ImportAlias _ -> flow
    Alias at name names { ty } true ->
      let checked = declarationParameters env.defs name names
          local = env { defs = parameters env.defs checked.params }
      in flow { errors = append (checked.errors <> varianceErrors env.defs true name checked.params ty <> interfaceErrors local at name ty) }
    Alias at name names annotation@{ ty } false ->
      let defs = parameters env.defs names
          cycle = case Map.lookup name env.defs of
            Just (AliasBody _ _ _ level _) | level < 0 -> []
            _ -> aliasCycles defs at name annotation
          -- Retain the constructor when recovering from a circular
          -- conditional. Its properties and constraints remain available,
          -- but recursive reads cannot restart the failed argument.
          validation = case ty of
            TNamed pos owner args | not (A.null cycle) ->
              let conditional a = case a.ty of
                    TConditional _ _ _ _ _ -> true
                    _ -> false
                  recover a = if conditional a then a { ty = TAny } else a
                  body = TNamed pos owner (map recover args)
              in if A.any conditional args then Map.insert name (AliasBody names body at env.level false) defs else defs
            _ -> defs
          lookup root = case Map.lookup root env.values of
            Just b | not (A.null env.reads), Just (AliasBody _ shape site _ _) <- Map.lookup (queryKey root) env.defs
              , b.at == site -> Just shape
            Just b | not (inferred b.ty) -> Just b.ty
            _ -> Nothing
          next = if Set.isEmpty env.queries then env else case Map.lookup name env.defs of
            Just (AliasBody ps body pos level false) | pos == at ->
              env { defs = Map.insert name (AliasBody ps (captureQueries lookup body) pos level false) env.defs }
            _ -> env
      in flow { env = next, errors = append (parameterErrors env.defs names <> varianceErrors env.defs false name names ty <> cycle <> Scope.checkNames env validation (\scope -> typeErrors scope ty)) }
    Class cls ->
      let checked = declarationParameters env.defs cls.name cls.params
          result = checkClass check staticBlock env (cls { params = checked.params })
      in flow { errors = append (checked.errors <> result.errors), env = result.env
              , writes = flow.writes || not (A.null cls.staticBlocks) }
    Var _ storage _ _ _ | Scope.isEnum storage -> flow
    Expression (Unary at "enum-initializer" value) ->
      let checked = infer env value
          issues = if assignable env.defs checked.ty TNumber then []
                   else [diagnostic at 18033 ("Type '" <> describeType (widen checked.ty) <>
                     "' is not assignable to type 'number' as required for computed enum member values.")]
      in flow { errors = append (checked.errors <> issues) }
    Var at storage name annotation (Missing _) | storage == "ambient" || storage == "ambient-let" || storage == "ambient-fn" ->
      let issues
            | storage == "ambient-fn" = ambientErrors at name annotation
            | inferred annotation = [Implicit.variable at name "any"]
            | otherwise = []
      in flow { errors = append (issues <> annotationErrors annotation) }
    Destructure storage pattern annotation value ->
      let result = destructure check inferInputs env storage pattern annotation value
      in flow { env = result.env, errors = append result.errors }
    Var at storage name annotation value ->
      let present = case value of
            Missing _ -> false
            _ -> true
          symbol = storage == "const" && case value of
            Call _ (Identifier _ "Symbol") _ _ -> not (Map.member "Symbol" env.values)
            Call _ (Member _ (Identifier _ "Symbol") "for") _ _ -> not (Map.member "Symbol" env.values)
            _ -> false
          annotationIssues = annotationErrors annotation
          -- A reference with invalid arity has no valid instantiation.
          -- Errors on nested arguments still leave the outer type intact.
          invalidReference = case annotation of
            TNamed pos _ _ -> A.any (\d -> d.at == pos && A.elem d.code [2314, 2315, 2707]) annotationIssues
            _ -> false
          target = case annotation of
            _ | invalidReference -> TAny
            TUnique _ _ | symbol -> TSymbol
            _ -> annotation
          -- A closure may refer to its enclosing variable before its
          -- initializer's result is inferred. Keep ordinary TDZ checks.
          checked = case value of
            _ | Just prechecked <- initializer -> prechecked
            Arrow start ns ps result spec body | inferred target ->
              let closure = bind env at storage name (Scope.provisional spec ns ps result) false
              in functionValue false closure (Recursion.enter spec.self (Just {at, name})) Assignment at target start ns ps result spec body
            Call _ _ _ _ | inferred target ->
              let raw = expressionWith (Just {at, name}) ((readScope value) { initializing = at }) target value
              in raw { ty = returnValue raw.ty }
            -- The result of void is known before evaluating its
            -- operand. Its reads can still violate the temporal dead
            -- zone, but inference does not depend on their types.
            Unary _ "void" _ | inferred target ->
              let current = bind (readScope value) at storage name TUndefined false
              in check (current { initializing = at }) Assignment at target value
            -- A qualified default can alias a purely ambient type.
            -- Only an erased namespace lacks the root value entirely.
            Member _ _ _ | name == "default", Just path <- defaultName at value
              , Map.member path env.defs ->
                let read = check ((readScope value) { initializing = at }) Assignment at target value
                in case read.errors of
                  [{code: 2708}] -> ok TInfer
                  [{code: 2339}] -> read { ty = TInfer }
                  _ -> read
            _ | present -> check ((readScope value) { initializing = at }) Assignment at target value
              | storage == "const" -> invalid (diagnostic at 1155 "'const' declarations must be initialized.")
              | otherwise -> ok TAny
          ty = if invalidReference then TAny
               else if not (inferred annotation) then annotation
               else if symbol then TUnique at ""
               else if (case checked.ty of
                    TUnique _ _ -> true
                    _ -> false) then TSymbol
               else if storage == "const" || storage == "ambient" || Scope.fixedArgument env value then checked.ty
               else if isAny checked.ty && not (A.null checked.errors) then TInfer
               else case checked.ty of
                 TNull -> TAny
                 TUndefined -> TAny
                 TArray TNever -> TArray TAny
                 -- Inferred mutable members are widened on object creation.
                 -- A surviving singleton property carries a literal constraint.
                 TLiteral _ _ | Just source <- Scope.literalOrigin env value
                   , Syntax.widens source -> widen checked.ty
                 TLiteral _ _ | Member _ _ _ <- value -> checked.ty
                 TLiteral _ _ | Index _ _ _ <- value -> checked.ty
                 _ -> widen checked.ty
          -- Repeated var declarations share their first declaration.
          -- Later declarations still undergo the ordinary type comparison.
          implicit
            | present || not (inferred annotation) = []
            | storage == "const" = [Implicit.variable at name "any"]
            | storage == "ambient-var", Just b <- Map.lookup name env.values, b.at == at =
                [Implicit.variable at name "any"]
            | otherwise = []
          circular = if inferred annotation then Recursion.callback (\n -> map _.ty (Map.lookup n env.values)) at name value else []
          ambient = if storage == "ambient" && inferred annotation then ambientReferenceErrors env.defs value checked.ty else []
          issues = annotationIssues <> checked.errors <> ambient <> implicit <> circular
          decl = if fixedBinding env storage annotation value then { env, errors: [] }
                 else
                   let origin = case ty of
                         TLiteral _ _ | not (inferred annotation) || Scope.fixedArgument env value -> FixedLiteral
                         _ | (storage == "const" || storage == "ambient") && inferred annotation && LiteralOrigin.fresh env value ty -> FreshLiteral
                         _ -> InferredLiteral
                   in Scope.declareVariable (not (inferred annotation)) origin env at storage name ty (present || definite value || storage == "ambient-var")
          scope = case env.cycle of
            Just cycle | inferred annotation ->
              decl.env { cycle = Just (Recursion.initializer (bindingAt env) at name value cycle) }
            _ -> decl.env
          active = if present then Scope.initialize scope at name annotation checked else scope
          published = Evolving.begin at name annotation value active
          final = lastOperand value
          updated = case conditionalWrites published final of
            Just changedScope -> Just changedScope
            Nothing -> Evolving.update infer published final
          assigned = case final, updated of
            Binary _ _ "=" (Identifier pos key) _, Nothing
              | Just b <- Map.lookup key env.values, not (beforeDeclaration env pos b), key /= name ->
                  Just (Scope.refined published key (b { assigned = true, ty = Scope.assignedType env.defs b.declared checked }))
            _, _ -> updated
          beforeWrite = fromMaybe published assigned
          cleared = invalidateReads beforeWrite final
          after = publishWrite beforeWrite cleared final checked
          linked = if storage == "const" && inferred annotation && A.null checked.errors then
                     case value of
                       Member _ _ _ -> Scope.aliasTag after at value
                       Index _ _ _ -> Scope.aliasTag after at value
                       _ -> after
                   else after
      in flow { errors = append (issues <> decl.errors), env = linked
              , writes = flow.writes || changed assigned || A.length cleared.reads /= A.length published.reads
                      || (storage == "var" && present && env.level /= env.fnLevel) }
    Function at name names ps result spec body | spec.overload ->
      let declared = TFunction names ps result
      in flow { errors = append (ambientErrors at name declared <> typeErrors env.defs declared) }
    Function at name names ps result spec body ->
      let info = spec.signature { dynamicThis = true }
          outer = Scope.closureScope env (-1)
      in case Map.lookup name env.values of
        Just published | published.storage == "function", published.at /= at, A.elem at published.repeated ->
          let fn = signature Nothing Assignment outer Nothing at info names ps result body TInfer
              errors = Overloads.implementation (expandRest env.defs) env.defs at (A.cons published.at published.repeated) published.declared fn.ty
          in flow { errors = append (fn.errors <> errors) }
        _ ->
          let fn = signature Nothing Assignment outer (Recursion.enter (Just {at, name}) Nothing) at info names ps result body TInfer
          in flow { env = bind env at "function" name fn.ty true, errors = append fn.errors }
    Return at value ->
      let checked = case value of
            Missing _ | Just g <- env.generator, not g.explicit -> ok TVoid
            Missing _ | env.constructorFn == env.fn -> ok TUndefined
            _ | env.constructorFn == env.fn ->
              let actual = check env Assignment at (readValue env at "this").ty value
                  incompatible d = A.elem d.code [2322, 2353, 2739, 2740, 2741]
              in if A.any incompatible actual.errors then actual { errors = A.cons (diagnostic at 2409
                    "Return type of constructor signature must be assignable to the instance type of the class.") actual.errors }
                 else actual
            -- An inferred generator completion may carry only callback
            -- inputs. Extra return fields belong to the inferred value.
            ObjectLit _ _ | Just g <- env.generator, not g.explicit
              , TObject _ <- env.returnHint, openResult env.returnHint -> inferInputs env env.returnHint value
            _ | env.async -> asyncReturn env at value
            _ | not (inferred env.returnHint) -> inferReturn env env.returnHint value
            -- Keep a selected predicate for a possible forwarding return.
            -- Other results use the ordinary boolean or void value below.
            Call _ _ _ _ | inferred env.result, Nothing <- env.generator -> testValue (readScope value) value
            _ -> check (readScope value) Assignment at env.result value
          recur = Recursion.returns (bindingAt env) env.cycle value checked.ty
          keep = Scope.fixedArgument env value || (not (inferred env.returnHint) && not (assignable env.defs (widen recur.ty) env.returnHint))
          evidence = case value of
            Missing _ -> { ty: TUndefined, keep: false, bare: true, fresh: false }
            ObjectLit _ props -> { ty: recur.ty, keep, bare: false, fresh: not (A.any (isSpread <<< _.value) props) }
            _ -> { ty: recur.ty, keep, bare: false, fresh: false }
      in flow { errors = append (checked.errors <> recur.errors), returns = A.snoc flow.returns evidence, exits = true }
    -- An export assignment can refer to an interface or type alias,
    -- which the export resolver erases. Only runtime bindings are read.
    Expression (Unary _ op (Identifier at name)) | op == "default" || op == "export=" ->
      case Map.lookup name env.values of
        Just binding ->
          let issues = accessErrors env at name binding true
              -- An export assignment can precede a lexical declaration,
              -- but still observes whether the value has been assigned.
              reads = if op == "export=" then A.filter (\d -> d.code == 2454) issues else issues
          in flow { errors = append reads }
        Nothing -> flow
    Expression (Binary _ _ "=" lhs rhs) | assignmentPattern lhs ->
      let result = assignment check (\ctx -> writable ctx "=") env lhs rhs
      in flow { env = forgetTarget (invalidateReads result.env rhs) lhs, errors = append result.result.errors, writes = true, writtenField = Nothing }
    Expression value ->
      let checked = case value of
            Unary at op x | op == "yield" || op == "yield*" ->
              let suspended = (Generators.suspend check env TInfer true at op x).value
                  recur = Recursion.returns (bindingAt env) env.cycle value suspended.ty
              in suspended { errors = suspended.errors <> recur.errors }
            _ -> testValue (readScope value) value
          fact = case value, checked.ty of
            Call _ callee _ _, TPredicate _ _ _ true _ | A.null checked.errors ->
              case assertionError env callee of
                Just d -> { env, errors: [d], writes: false }
                Nothing -> { env: applyPredicate env value true checked.ty, errors: [], writes: true }
            _, _ -> { env, errors: [], writes: false }
          updated = case conditionalWrites env value of
            Just changedScope -> Just changedScope
            Nothing -> Evolving.update infer env value
          next = case value of
            Binary _ _ op (Identifier at name) _ | op == "=" || logicalAssignment op -> case Map.lookup name env.values of
              Just b | not (beforeDeclaration env at b) ->
                let ty = Scope.assignedType env.defs b.declared checked
                in case updated of
                  Just current -> current
                  Nothing -> Scope.refined env name (b { assigned = true, ty = ty })
              _ -> env
            _ -> fromMaybe fact.env updated
          writes = case value of
            Binary _ _ op (Identifier _ _) _ -> op == "=" || logicalAssignment op
            _ -> false
          cleared = invalidateReads next value
          published = publishWrite next cleared value checked
          changedReads = A.length cleared.reads /= A.length next.reads || A.length cleared.reads /= A.length published.reads
      in flow { env = published, writtenField = fieldWrite value checked
              , errors = append (Optional.discarded value checked.errors <> fact.errors)
              , writes = flow.writes || writes || fact.writes || changed updated || changedReads }
    Switch subject clauses -> checkSwitch flow subject clauses
    Try attempt handler cleanup -> checkTry flow attempt handler cleanup
    Block body ->
      let result = block (env { level = env.level + 1 }) body
          outside = carryVars env result.env true stmt
      in flow { env = if result.writes then project outside result.env else outside
              , writes = flow.writes || result.writes
              , breaks = addBreaks flow result.breaks
              , errors = append result.errors, yields = flow.yields <> result.yields, returns = flow.returns <> result.returns, exits = flow.exits || result.exits }
    Throw value -> flow { errors = append (infer env value).errors, exits = true }
    Labelled at name nested ->
      let repeated = case Map.lookup name env.labels of
            Just prior | prior.fn == env.fn -> [diagnostic at 1114 ("Duplicate label '" <> name <> "'.")]
            _ -> []
          target = { fn: env.fn, iteration: iteration nested }
          local = env { labels = Map.insert name target env.labels }
          result = statement (startFlow local repeated) nested
          paths = joinPaths (normal result) (Map.lookup name result.breaks)
      in flow { env = maybeProject env paths, errors = append result.errors, writes = flow.writes || result.writes
              , yields = flow.yields <> result.yields, returns = flow.returns <> result.returns, exits = flow.exits || noPath paths
              , breaks = addBreaks flow (Map.delete name result.breaks) }
    Jump at stop label ->
      let invalidJump = if stop then diagnostic at 1105 "A 'break' statement can only be used within an enclosing iteration or switch statement."
                        else diagnostic at 1104 "A 'continue' statement can only be used within an enclosing iteration statement."
          invalidLabel = if stop then diagnostic at 1116 "A 'break' statement can only jump to a label of an enclosing statement."
                         else diagnostic at 1115 "A 'continue' statement can only jump to a label of an enclosing iteration statement."
          issue | label == "" && env.fn == 0 = invalidJump
                | env.fn == 0 || known = invalidLabel
                | otherwise = diagnostic at 1107 "Jump target cannot cross function boundary."
          known = case Map.lookup label env.labels of
            Just target -> target.fn == env.fn
            Nothing -> false
          valid = if label == "" then env.loop == env.fn || (stop && env.switchDepth == env.fn)
                  else case Map.lookup label env.labels of
                    Just target -> target.fn == env.fn && (stop || target.iteration)
                    Nothing -> false
      in if not valid then flow { errors = A.snoc flow.errors issue }
         else flow { exits = true, breaks = if stop then addBreaks flow (Map.singleton label env) else flow.breaks }
    Loop init { at, expr: testExpr } step body ->
      let beforeTest = block (env { level = env.level + 1, loop = env.fn }) init
          head = commaPrefix beforeTest testExpr
          condition = lastOperand testExpr
          entry = loopEntry head.env [] (A.snoc body (Expression step))
          test = Conditions.test entry at condition (testValue entry condition)
          scope = narrowResult test entry condition true
          update = infer scope step
          checked = loopBody head.env scope testExpr step body
          infinite = case condition of
            Missing _ -> true
            Literal _ "true" TBoolean -> true
            _ -> false
          initialized = carryVars env head.env true (Block init)
          afterInit = if head.writes then project initialized head.env else initialized
          outside = carryVars afterInit checked.env false (Block body)
          stepped = if checked.exits then Nothing else Evolving.update infer checked.env step
          writes = checked.writes || changed stepped || A.length entry.reads /= A.length head.env.reads
          cyclic = if checked.exits || not writes then [] else LoopInference.errors head.env body step
      in flow { env = if writes then Scope.retainReads (Evolving.loop outside (fromMaybe checked.env stepped)) (sharedReads outside checked.env) else outside
              , writes = flow.writes || head.writes || writes
              , exits = flow.exits || (infinite && not (Map.member "" checked.breaks))
              , breaks = addBreaks flow (Map.delete "" checked.breaks)
              , errors = append (head.errors <> test.errors <> update.errors <> checked.errors <> cyclic)
              , yields = flow.yields <> head.yields <> checked.yields, returns = flow.returns <> checked.returns }
    ForEach mode at storage target declarations collection body ->
      let inner = env { level = env.level + 1, loop = env.fn }
          decl = Iteration.head check (\ctx -> writable ctx "=") inner mode at storage target declarations collection
          iterated = invalidateReads decl.env collection
          before = if storage == "" then forgetTarget iterated target else iterated
          checked = block (loopEntry before (map _.name (bindings target)) body) body
          outside = carryVars env checked.env false stmt
          retained = sharedReads outside checked.env
          writes = checked.writes || A.length retained /= A.length outside.reads
      in flow { env = Scope.retainReads (if checked.writes then Evolving.loop outside checked.env else outside) retained
              , writes = flow.writes || writes
              , breaks = addBreaks flow (Map.delete "" checked.breaks)
              , errors = append (decl.errors <> checked.errors)
              , yields = flow.yields <> checked.yields, returns = flow.returns <> checked.returns }
    If { at, expr: original } yes no ->
      -- Check the property against the actual assignment result. The
      -- subsequent guard applies to the receiver's declared binding.
      let test = guardValue env at original yes true
          assignmentTest = assignedReceiver original
          condition = case assignmentTest of
            Just result -> result.read
            Nothing -> original
          afterTest = case assignmentTest of
            Just { write: comma@(Binary _ _ "," _ _) } -> (commaPrefix (startFlow env []) comma).env
            Just result -> (statement (startFlow env []) (Expression result.write)).env
            Nothing -> invalidateReads env original
          nested = afterTest { level = env.level + 1 }
          a = block (narrowResult test nested condition true) yes
          left = carryVars afterTest a.env (case condition of
            Literal _ "true" TBoolean -> true
            _ -> false) (Block yes)
          b = block (narrowResult test (left { level = nested.level }) condition false) no
          merged = carryVars left b.env (case condition of
            Literal _ "false" TBoolean -> true
            _ -> false) (Block no)
          next = if a.exits /= b.exits then narrowResult test merged condition b.exits else merged
          exits = case condition of
            Literal _ "true" TBoolean -> a.exits
            Literal _ "false" TBoolean -> b.exits
            _ -> a.exits && b.exits
          writes = a.writes || b.writes || A.length afterTest.reads /= A.length env.reads || case assignmentTest of
            Just _ -> true
            Nothing -> false
          updated = if not writes then next else maybeProject next (case condition of
            Literal _ "true" TBoolean -> normal a
            Literal _ "false" TBoolean -> normal b
            _ -> joinPaths (normal a) (normal b))
      in { env: updated, writtenField: Nothing, writes: flow.writes || writes
         , errors: append (test.errors <> a.errors <> b.errors)
         , yields: flow.yields <> a.yields <> b.yields
         , returns: flow.returns <> a.returns <> b.returns
         , exits: flow.exits || exits
         , breaks: addBreaks flow (case condition of
             Literal _ "true" TBoolean -> a.breaks
             Literal _ "false" TBoolean -> b.breaks
             _ -> joinBreaks a.breaks b.breaks)
         }

-- Merge local writes after conditional expressions. The left operand
-- of a short circuit always runs, while the right operand is optional.
-- Reuse statement assignment rules and avoid touching either branch
-- when the expression only reads values.
conditionalWrites :: Context -> Expr -> Maybe Context
conditionalWrites env expr = case expr of
  Conditional _ _ _ _ | changes expr -> Just (advance env expr)
  Binary _ _ op _ _ | (logical op || op == ",") && changes expr -> Just (advance env expr)
  _ -> Nothing
  where
  changes = case _ of
    Binary _ _ "=" (Identifier _ _) _ -> true
    Binary _ _ op a b | logical op || op == "," -> changes a || changes b
    Conditional _ cond yes no -> changes cond || changes yes || changes no
    _ -> false
  advance ctx value = case value of
    Binary _ _ "=" (Identifier _ _) _ -> (statement (startFlow ctx []) (Expression value)).env
    Binary _ _ "," a b -> advance (advance ctx a) b
    Binary _ _ op a b | logical op ->
      let left = advance ctx a
          -- The right side observes the guard that allowed it to run.
          -- Preserve the opposite edge when the assignment is skipped.
          positive = op == "&&"
      in case a of
        _ | not (changes b) -> left
        _ | op == "??" -> joinContext left (advance left b)
        Literal _ raw TBoolean -> if (raw == "true") == positive then advance left b else left
        _ -> joinContext (narrow left a (not positive)) (advance (narrow left a positive) b)
    Conditional _ cond yes no ->
      let base = advance ctx cond
      in case cond of
        Literal _ "true" TBoolean -> advance base yes
        Literal _ "false" TBoolean -> advance base no
        _ -> joinContext (advance (narrow base cond true) yes) (advance (narrow base cond false) no)
    _ -> ctx

-- A declared union can contain alternatives that never reach a loop.
-- Seed a candidate invariant from entry and literal writes. Keep it
-- only when the full body type-checks and its back edge stays inside it.
-- Nonlocal control flow and iteration steps use the conservative scope.
loopBody :: Context -> Context -> Expr -> Expr -> Array Stmt -> Flow
loopBody initial scope condition step body =
  let conservative = block scope body
      noWrites expr = Set.isEmpty (assignments [Expression expr])
      collect found stmt = case found, stmt of
        Just _, Block nested -> foldl collect found nested
        Just _, If test yes no | noWrites test.expr -> foldl collect (foldl collect found yes) no
        Just acc, Expression (Binary _ _ "=" (Identifier _ key) value@(Literal _ _ _)) ->
          Just (Map.insertWith (<>) key [(infer scope value).ty] acc)
        Just _, Expression (Binary _ _ "=" (Identifier _ _) value) | noWrites value -> found
        Just _, Expression value | noWrites value -> found
        _, _ -> Nothing
      candidates (Tuple key writes) = case Map.lookup key initial.values, Map.lookup key scope.values of
        Just original, Just current
          | original.at == current.at && original.assigned && Set.member key initial.narrowed
          , TUnion _ <- current.declared, sameType current.ty current.declared
          , ty <- Scope.assignedType scope.defs current.declared (ok (union (A.cons original.ty writes)))
          , not (sameType ty current.declared) -> Just (Tuple key (current { ty = ty }))
        _, _ -> Nothing
  in case step of
    Missing _ | not (A.null conservative.errors) && not (Set.isEmpty initial.narrowed) && noWrites condition
      , Just seeds <- foldl collect (Just Map.empty) body
      , narrowed <- A.mapMaybe candidates (Map.toUnfoldable seeds)
      , not (A.null narrowed) ->
        let refine env (Tuple key value) = Scope.refined env key value
            trial = block (foldl refine scope narrowed) body
            stable (Tuple key value) = case Map.lookup key trial.env.values of
              Just next -> not (isAny next.ty) && assignable scope.defs next.ty value.ty
              Nothing -> false
        in if A.null trial.errors && A.all stable narrowed then trial else conservative
    _ -> conservative

-- A loop condition sees the initial value and loop-carried writes.
-- Reapply its guard to the declared type of each affected variable.
-- A for-of/in target is assigned afresh on each iteration.
loopEntry :: Context -> Array String -> Array Stmt -> Context
loopEntry env fresh body =
  let entry = if A.null env.reads then env else foldl scanWrites env body
  in if Set.isEmpty env.narrowed then entry else
       foldl Scope.restoreDeclared entry (foldl (flip Set.delete) (assignments body) fresh)

changed :: Maybe Context -> Boolean
changed Nothing = false
changed _ = true

iteration :: Stmt -> Boolean
iteration (Loop _ _ _ _) = true
iteration (ForEach _ _ _ _ _ _ _) = true
iteration (Labelled _ _ nested) = iteration nested
iteration _ = false

-- Each statement can complete normally, break to the innermost loop or
-- switch, or exit by return, throw or continue. Keep the environment at a
-- break so later (unreachable) assignments do not affect the join.
noPath :: Maybe Context -> Boolean
noPath Nothing = true
noPath _ = false

normal :: Flow -> Maybe Context
normal flow = if flow.exits then Nothing else Just flow.env

-- The empty key denotes the nearest unlabelled target. A named jump
-- crosses intervening loops and switches until its own label consumes it.
type Breaks = Map.Map String Context

addBreaks :: Flow -> Breaks -> Breaks
addBreaks flow paths = if flow.exits then flow.breaks else joinBreaks flow.breaks paths

joinBreaks :: Breaks -> Breaks -> Breaks
joinBreaks a b
  | Map.isEmpty a = b
  | Map.isEmpty b = a
  | otherwise = Map.unionWith joinContext a b

joinPaths :: Maybe Context -> Maybe Context -> Maybe Context
joinPaths Nothing right = right
joinPaths left Nothing = left
joinPaths (Just left) (Just right) = Just (joinContext left right)

scanWrites :: Context -> Stmt -> Context
scanWrites ctx stmt = case stmt of
  Expression e -> invalidateReads ctx e
  Return _ e -> invalidateReads ctx e
  Throw e -> invalidateReads ctx e
  Var _ _ _ _ e -> invalidateReads ctx e
  Destructure _ _ _ e -> invalidateReads ctx e
  Block items -> foldl scanWrites ctx items
  If {expr} yes no -> foldl scanWrites (foldl scanWrites (invalidateReads ctx expr) yes) no
  Try attempt handler cleanup ->
    let after = foldl scanWrites ctx attempt
    in foldl scanWrites (case handler of
      Just clause -> foldl scanWrites after clause.body
      _ -> after) cleanup
  Switch subject cases -> foldl (\env c -> foldl scanWrites (invalidateReads env c.test) c.body) (invalidateReads ctx subject) cases
  Loop init cond step body -> foldl scanWrites (invalidateReads (invalidateReads (foldl scanWrites ctx init) cond.expr) step) body
  ForEach _ _ storage target _ collection body ->
    let entry = invalidateReads ctx collection
    in foldl scanWrites (if storage == "" then forgetTarget entry target else entry) body
  Labelled _ _ nested -> scanWrites ctx nested
  _ -> ctx

forgetTarget :: Context -> Expr -> Context
forgetTarget env _ | A.null env.reads = env
forgetTarget env target = case target of
  ArrayLit _ items -> foldl forgetTarget env items
  ObjectLit _ ps -> foldl (\ctx p -> forgetTarget ctx p.value) env ps
  Spread _ item -> forgetTarget env item
  Binary _ _ "=" lhs rhs -> forgetTarget (invalidateReads env rhs) lhs
  Missing _ -> env
  _ -> Scope.forgetRead env target

-- Fixed keys have a stable identity across writes. A dynamic key
-- may refer to a different property on the next read.
optionalMember :: Definitions -> Scope.AccessPath -> Type -> Boolean
optionalMember defs (Scope.Fixed _ _) declared = case resolve defs declared of
  TUnion arms -> A.any (Scope.nullish defs) arms
  _ -> false
optionalMember _ _ _ = false

-- A completed direct assignment can establish or renew a property fact.
-- Recover the declared alternatives from the unguarded slot, so an
-- assigned object literal does not replace the declaration's shape.
publishWrite :: Context -> Context -> Expr -> Typed -> Context
publishWrite original cleared expr checked
  | not (A.null checked.errors) = cleared
  | otherwise =
    let fixedUnion (Scope.Fixed _ _) declared = case resolve cleared.defs declared of
          TUnion _ -> true
          _ -> false
        fixedUnion _ _ = false
        publish fresh lhs ty
          | Just path <- Scope.accessPath original lhs
          , Just declared <- Scope.pathType cleared path
          , A.any (\g -> g.path == path) original.reads || fresh && fixedUnion path declared =
              Scope.remember cleared path (Scope.assignedType cleared.defs declared (ok ty))
          | otherwise = cleared
    in case expr of
      Binary _ _ "=" lhs@(Member _ _ _) _ -> publish true lhs checked.ty
      Binary _ _ "=" lhs@(Index _ _ _) _ -> publish true lhs checked.ty
      _ | A.null original.reads -> cleared
      Binary _ _ op lhs _ | assignmentOperator op -> publish false lhs checked.ty
      Unary _ "delete" lhs -> publish false lhs TUndefined
      _ -> cleared

assignmentOperator :: String -> Boolean
assignmentOperator op = op == "=" || logicalAssignment op ||
  A.elem op ["+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "**=", "<<=", ">>=", ">>>="]

-- A mutation can be nested in an initializer or argument. Examine
-- evaluated subexpressions, excluding function bodies and type nodes.
invalidateReads :: Context -> Expr -> Context
invalidateReads env _ | A.null env.reads = env
invalidateReads env expr =
  let visit = invalidateReads
      many = foldl visit
  in case expr of
    Binary _ _ op lhs rhs ->
      let next = visit (visit env lhs) rhs
      in case op, rhs of
        -- A nested literal write can preserve the existing primitive
        -- type. It still invalidates facts about descendants or aliases.
        "=", Literal _ _ ty | Just path <- Scope.accessPath next lhs
          , Just fact <- A.find (\g -> g.path == path) next.reads
          , sameType fact.ty ty -> Scope.remember (forgetTarget next lhs) path ty
        _, _ | assignmentOperator op -> forgetTarget next lhs
        _, _ -> next
    Unary _ op arg | isUpdate op || op == "delete" -> Scope.forgetRead (visit env arg) arg
    Unary _ _ arg -> visit env arg
    Call _ (Arrow _ _ _ _ _ body) _ args -> foldl scanWrites (many env args) body
    Call _ fn _ args -> many (visit env fn) args
    New _ fn _ args -> many (visit env fn) args
    Conditional _ cond yes no -> visit (visit (visit env cond) yes) no
    Member _ obj _ -> visit env obj
    Index _ obj key -> visit (visit env obj) key
    Cast _ value _ -> visit env value
    Satisfies _ value _ -> visit env value
    ObjectLit _ ps -> foldl (\ctx p -> visit (foldl visit ctx p.keyExpr) p.value) env ps
    ArrayLit _ values -> many env values
    Template _ parts -> many env parts.values
    Spread _ value -> visit env value
    Chain _ _ value -> visit env value
    Optional value -> visit env value
    _ -> env

-- Contextual checking can revisit arguments out of order. Scanning
-- every prefix for each visit would be quadratic. Invalidation only
-- removes facts, so record the positions where at least one was lost.
-- The write at the current position takes effect on later operands.
readChanges :: forall a. Context -> (a -> Int) -> (Context -> a -> Context) ->
  Array a -> Map.Map Int (Array Scope.ReadGuard)
readChanges env at visit operands
  | A.null env.reads || A.length operands < 2 = Map.empty
  | otherwise =
    let step state item
          | A.null state.ctx.reads = state
          | otherwise =
              let ctx = visit state.ctx item
              in if A.length ctx.reads == A.length state.ctx.reads then state
                 else { ctx, changes: Map.insert (at item) ctx.reads state.changes }
    in (foldl step { ctx: env, changes: Map.empty } operands).changes

beforeWrite :: Context -> Map.Map Int (Array Scope.ReadGuard) -> Int -> Context
beforeWrite env changes at
  | Map.isEmpty changes = env
  | Just entry <- Map.lookupLT at changes = Scope.retainReads env entry.value
  | otherwise = env

sharedReads :: Context -> Context -> Array Scope.ReadGuard
sharedReads a b =
  if A.null a.reads || A.null b.reads then []
  else A.filter (\f -> A.any (\g -> f.path == g.path && sameType f.ty g.ty) b.reads) a.reads

joinContext :: Context -> Context -> Context
joinContext left right =
  let merge a b = (Evolving.merge a b) { assigned = a.assigned && b.assigned }
      common = Map.mapMaybeWithKey (\name a -> case Map.lookup name right.values of
        Just b | a.at == b.at -> Just (merge a b)
        _ -> Nothing) left.values
  in Scope.retainReads (left { values = common, narrowed = Set.union left.narrowed right.narrowed }) (sharedReads left right)

maybeProject :: Context -> Maybe Context -> Context
maybeProject ctx Nothing = ctx
maybeProject ctx (Just inner) = project ctx inner

-- Discard local bindings even when they shadow the variable being narrowed.
project :: Context -> Context -> Context
project outer inner =
  let restore name original = case Map.lookup name inner.values of
        Just local | local.at == original.at -> Just local
        _ -> Just original
      common = sharedReads outer inner
      base = Scope.retainReads (outer { values = Map.mapMaybeWithKey restore outer.values, narrowed = Set.union outer.narrowed inner.narrowed }) common
      -- A write common to every surviving branch can establish a new
      -- fact. Look it up again outside the block to exclude local roots.
      carry env fact
        | not (A.any (\g -> g.path == fact.path) common)
        , Just declared <- Scope.pathType env fact.path
        , optionalMember env.defs fact.path declared = Scope.remember env fact.path fact.ty
        | otherwise = env
  in if A.length common == A.length inner.reads then base else foldl carry base (A.reverse inner.reads)

-- A static initializer runs immediately. Preserve writes to enclosing
-- bindings while discarding its local declarations, including var.
staticBlock :: Context -> Context -> Array Stmt -> Scope.Scope
staticBlock outer local body =
  let result = block local body
  in { env: if result.writes then project outer result.env else outer, errors: result.errors }

checkTry :: Flow -> Array Stmt -> Maybe CatchClause -> Array Stmt -> Flow
checkTry flow attempt handler cleanup =
  let env = flow.env
      nested = env { level = env.level + 1 }
      tried = block nested attempt
      afterTry = carryVars env tried.env false (Block attempt)
      caught = case handler of
        Nothing -> (startFlow afterTry []) { exits = true }
        Just h -> catchBlock (afterTry { level = nested.level }) h
      outside = case handler of
        Nothing -> afterTry
        Just h -> carryVars afterTry caught.env false (Block h.body)
      -- Finally runs even if evaluation of the very first term threw.
      final = block (outside { level = nested.level }) cleanup
      branches = joinPaths (normal tried) (normal caught)
      next = case branches of
        Nothing -> outside
        Just paths -> project outside paths
      combined = carryVars next final.env true (Block cleanup)
      -- A write in finally also reaches a pending break target.
      complete ctx = if not final.writes then ctx else
        let update name original = case Map.lookup name final.env.values of
              Just b | b.at == original.at && b.assigned -> Just b
              _ -> Just original
        in ctx { values = Map.mapMaybeWithKey update ctx.values }
      exits = final.exits || noPath branches
      jumps = if final.exits then final.breaks else joinBreaks final.breaks (map complete (joinBreaks tried.breaks caught.breaks))
  in { env: complete combined, writtenField: Nothing, writes: flow.writes || tried.writes || caught.writes || final.writes
     , errors: flow.errors <> tried.errors <> caught.errors <> final.errors
     , yields: flow.yields <> tried.yields <> caught.yields <> final.yields
     , returns: flow.returns <> tried.returns <> caught.returns <> final.returns
     , exits: flow.exits || exits, breaks: addBreaks flow jumps }

catchBlock :: Context -> CatchClause -> Flow
catchBlock env h =
  let invalidType = typeErrors env.defs h.ty
      binding = case resolve env.defs h.ty of
        TInfer -> ok TUnknown
        TUnknown -> ok TUnknown
        TAny -> ok TAny
        _ | not (A.null invalidType) -> ok TAny
        _ -> invalid (diagnostic h.typeAt 1196 "Catch clause variable type annotation must be 'any' or 'unknown' if specified.")
      local = if h.name == "" then env else bind env h.at "catch" h.name binding.ty true
      checked = block (local { level = env.level + 1 }) h.body
      conflict = case _ of
        Var at kind name _ _ | name == h.name && (kind == "let" || kind == "const") ->
          [diagnostic at 2492 ("Cannot redeclare identifier '" <> name <> "' in catch clause.")]
        _ -> []
      issues = if inferred h.ty then A.concatMap conflict h.body else []
  in checked { errors = invalidType <> binding.errors <> (infer local h.init).errors <> issues <> checked.errors }

type Label = { test :: Expr, body :: Array Stmt, ty :: Type, errors :: Array Diagnostic }

fallback :: Label -> Boolean
fallback label = case label.test of
  Missing _ -> true
  _ -> false

-- TypeScript recognizes a typeof switch only when every case has
-- literal syntax. A variable of literal type is not a witness.
typeNameCase :: Label -> Maybe String
typeNameCase label = case label.test of
  Literal _ raw TString -> Just (unquote raw)
  Template _ { literal: Just _ } -> case label.ty of
    TLiteral raw TString -> Just (unquote raw)
    _ -> Nothing
  _ -> Nothing

-- The operand supplies the domain, not the unconstrained string union
-- produced by typeof itself. Unknown and any need all runtime names.
typeNamesCovered :: Definitions -> Set.Set String -> Type -> Boolean
typeNamesCovered defs labels = visit 0
  where
  has key = Set.member key labels
  visit depth _ | depth > 32 = false
  visit depth t = case apparent defs t of
    TUnion ts -> A.all (visit (depth + 1)) ts
    TLiteral _ base -> visit (depth + 1) base
    TEnumMember _ _ _ base -> visit (depth + 1) base
    TString -> has "string"
    TTemplate _ _ -> has "string"
    TBoolean -> has "boolean"
    TNumber -> has "number"
    TBigInt -> has "bigint"
    TSymbol -> has "symbol"
    TUnique _ _ -> has "symbol"
    TUndefined -> has "undefined"
    TVoid -> has "undefined"
    TNull -> has "object"
    TFunction _ _ _ -> has "function"
    TNamed _ "Function" [] -> has "function"
    TObject fields | A.any (\f -> isCall f || isConstruct f) fields -> has "function"
    TObject fields | not (A.null fields) -> has "object"
    TNonPrimitive -> has "object"
    TArray _ -> has "object"
    TReadonlyArray _ -> has "object"
    TTuple _ _ -> has "object"
    _ -> false

checkSwitch :: Flow -> Expr -> Array CaseClause -> Flow
checkSwitch flow subject clauses =
  let env = flow.env
      value = infer env subject
      nested = env { level = env.level + 1, switchDepth = env.fn }
      scope = hoist nested (A.concatMap _.body clauses)
      ty = value.ty
      labels = map (checkLabel scope.env ty) clauses
      hasDefault = A.any fallback labels
      witnesses = case subject of
        Unary _ "typeof" operand | A.all (\l -> fallback l || case typeNameCase l of
            Just _ -> true
            _ -> false) labels -> Just { operand, names: Set.fromFoldable (A.mapMaybe typeNameCase labels) }
        _ -> Nothing
      typeofSwitch = case subject of
        Unary _ "typeof" _ -> true
        _ -> false
      enabled = case witnesses of
        Just _ -> true
        _ -> not typeofSwitch
      namesCovered = case witnesses of
        Just w -> typeNamesCovered env.defs w.names (infer env w.operand).ty
        _ -> false
      exhaustive = hasDefault || namesCovered || (enabled && covered env.defs labels ty)
      impossible ctx = case witnesses of
        Just { operand: Identifier at name } | Just b <- Map.lookup name ctx.values, not (beforeDeclaration ctx at b) ->
          Scope.refined ctx name (b { ty = TNever })
        _ -> ctx
      skip ctx | not enabled = ctx
               | namesCovered = impossible ctx
               | otherwise = foldl (\acc l -> if fallback l then acc else caseScope subject l false acc) ctx labels
      start = { scope: scope.env, seen: Set.empty, fall: Nothing, after: Map.empty, writes: flow.writes, yields: flow.yields, returns: flow.returns
              , errors: flow.errors <> value.errors <> scope.errors }
      visit state label =
        let witness = if typeofSwitch && enabled then typeNameCase label else Nothing
            repeated = case witness of
              Just text -> Set.member text state.seen
              _ -> false
            direct | not enabled = state.scope
                   | fallback label = skip state.scope
                   | repeated = impossible state.scope
                   | otherwise = caseScope subject label true state.scope
            -- A repeated typeof label can only receive fallthrough.
            entry = if repeated then fromMaybe direct state.fall
                    else fromMaybe direct (joinPaths state.fall (Just direct))
            checked = foldl statement (startFlow entry label.errors) label.body
            next = carryVars state.scope checked.env false (Block label.body)
            -- Clauses share one lexical scope. Direct entry into the next
            -- clause sees a declaration's type without its initializer.
            remember ctx = case _ of
              Var _ storage name _ _ | storage /= "var" -> case Map.lookup name checked.env.values of
                Just b -> put ctx name (b { assigned = false })
                Nothing -> ctx
              _ -> ctx
        in { scope: foldl remember next label.body, seen: foldl (flip Set.insert) state.seen witness, fall: normal checked
           , after: joinBreaks state.after checked.breaks, writes: state.writes || checked.writes
           , yields: state.yields <> checked.yields
           , returns: state.returns <> checked.returns, errors: state.errors <> checked.errors }
      result = foldl visit start labels
      paths = joinPaths (Map.lookup "" result.after) result.fall
      end = if exhaustive then paths else joinPaths paths (Just (skip result.scope))
      outside = carryVars env result.scope false (Switch subject clauses)
      -- With no explicit default, an exhaustive return still leaves
      -- the implicit unmatched arm as evidence for a following assertNever.
      afterSwitch = case end of
        Nothing | not hasDefault -> project outside (skip result.scope)
        _ -> maybeProject outside end
  in flow { env = afterSwitch, writes = result.writes
          , breaks = addBreaks flow (Map.delete "" result.after)
          , errors = result.errors, yields = result.yields, returns = result.returns, exits = flow.exits || noPath end }

checkLabel :: Context -> Type -> CaseClause -> Label
checkLabel env subject clause =
  let value = infer env clause.test
      errors = case clause.test, value.ty of
        Missing _, _ -> []
        _, TNull -> []
        _, TUndefined -> []
        _, _ | Ops.comparable env.defs subject value.ty -> value.errors
        _, _ ->
          let actual = case resolve env.defs subject of
                TString -> widen value.ty
                TBoolean -> widen value.ty
                TNumber -> widen value.ty
                TBigInt -> widen value.ty
                _ -> value.ty
          in value.errors <> [diagnostic clause.at 2678
                ("Type '" <> describeType actual <> "' is not comparable to type '" <> describeType subject <> "'.")]
  in { test: clause.test, body: clause.body, errors, ty: value.ty }

-- Only singleton case values prove coverage. A string variable may match
-- one string at runtime, never the entire domain.
covered :: Definitions -> Array Label -> Type -> Boolean
covered defs labels = visit []
  where
  visit path ty = case ty of
    TNamed _ name _ | A.elem name path -> false
    _ -> case apparent defs ty of
      TUnion ts ->
        let seen = case ty of
              TNamed _ name _ -> A.cons name path
              _ -> path
        in not (A.null ts) && A.all (visit seen) ts
      TBoolean -> matches (TLiteral "true" TBoolean) && matches (TLiteral "false" TBoolean)
      t -> case unitValue defs t of
        Just _ -> matches t
        Nothing -> false
  matches ty = A.any (\l -> not (fallback l) && case unitValue defs l.ty of
    Just _ -> assignable defs ty l.ty
    _ -> false) labels

unitValue :: Definitions -> Type -> Maybe Expr
unitValue defs ty = case resolve defs ty of
  TLiteral text base -> Just (Literal 0 text base)
  TEnumMember _ _ { literal: Just text } base -> Just (Literal 0 text base)
  TNull -> Just (Literal 0 "null" TNull)
  TUndefined -> Just (Literal 0 "undefined" TUndefined)
  _ -> Nothing

caseScope :: Expr -> Label -> Boolean -> Context -> Context
caseScope subject label positive env = case subject of
  Literal _ "true" TBoolean -> narrow env label.test positive
  _ -> case unitValue env.defs label.ty of
    Just lit -> narrow env (Binary 0 0 "===" subject lit) positive
    Nothing | positive ->
      let guardType name = narrow env (Binary 0 0 "===" (Unary 0 "typeof" subject)
            (Literal 0 ("\"" <> name <> "\"") TString)) true
      in case resolve env.defs label.ty of
        TString -> guardType "string"
        TNumber -> guardType "number"
        TBigInt -> guardType "bigint"
        TBoolean -> guardType "boolean"
        _ -> env
    Nothing -> env

-- An async callback can satisfy only a promise-like arm of a union.
-- Its body is contextually typed by the corresponding fulfillment type.
promisedResult :: Definitions -> Type -> Type
promisedResult defs target =
  let fulfillment t = case resolve defs t of
        TNamed _ name [p] | Async.recognized name -> Just p.ty
        _ -> Nothing
      candidates = case resolve defs target of
        TUnion parts -> A.mapMaybe fulfillment parts
        TNamed _ name [p] | Async.recognized name -> [p.ty]
        _ -> []
  in case candidates of
    [] -> TInfer
    [only] -> only
    many -> union many

-- Async functions adopt their return value, including returned thenables.
-- Preserve contextual typing for fresh literals and function expressions.
asyncReturn :: Context -> Int -> Expr -> Typed
asyncReturn env at value =
  let contextual = case value of
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Arrow _ _ _ _ _ _ -> true
        _ -> false
      -- Use the contextual result as a hint only. The inferred
      -- promise is compared to the full target at the function site.
      adopt scope hint = case _ of
        Conditional pos test yes no ->
          let condition = guardValue scope pos test [Expression yes] false
              a = adopt (branchResult pos condition scope test true) hint yes
              b = adopt (branchResult pos condition scope test false) hint no
          in { ty: union [a.ty, b.ty], errors: condition.errors <> a.errors <> b.errors }
        expr@(ArrayLit _ _) | TTuple _ _ <- resolve scope.defs hint ->
          let candidate = check scope Satisfaction 0 hint expr
          in if A.null candidate.errors then candidate else inferReturn scope hint expr
        expr -> inferReturn scope hint expr
      checked = case value of
        _ | not (inferred env.returnHint) -> adopt env env.returnHint value
        Conditional _ _ _ _ | not (inferred env.result) -> adopt env env.result value
        Call pos callee@(Member _ (Identifier _ "Promise") "resolve") [] [obj@(ObjectLit _ _)]
          | not (Map.member "Promise" env.values), not (inferred env.result) ->
            infer env (Call pos callee [{at: pos, ty: env.result}] [obj])
        _ | contextual -> check env Assignment at env.result value
        _ -> infer env value
      result = Async.unwrap (resolve env.defs) union at 1058 checked.ty
      issues = if contextual || inferred env.result || not (A.null result.errors) then []
               else mismatch env.defs Assignment at result.ty env.result
      ty = case value of
        Missing _ -> TVoid
        _ -> result.ty
  in { ty, errors: checked.errors <> result.errors <> issues }

bindingAt :: Context -> String -> Int
bindingAt env name = case Map.lookup name env.values of
  Just b -> b.at
  Nothing -> -1

-- The contextual result of a block-bodied callback is an inference hint,
-- not an explicit return annotation. Compare the completed function at its
-- use site. A nested function or tuple still needs the return context.
inferReturn :: Context -> Type -> Expr -> Typed
inferReturn env target expr = case expr of
  Arrow start ns ps result spec body ->
    functionValue false env Nothing Assignment 0 target start ns ps result spec body
  Call _ (Arrow _ _ _ _ _ _) _ _ -> expression env target expr
  Conditional _ _ _ _ -> check env Assignment 0 target expr
  -- Preserve literal element contexts while inferring the actual
  -- tuple. The final callback comparison checks its complete shape.
  ArrayLit start items | tuple@(TTuple _ _) <- resolve env.defs target ->
    contextualArray env tuple [tuple] start items
  ObjectLit _ _ | TObject _ <- target
    , inputs <- literalInputs env.defs target expr, not (inferred inputs) ->
      checkReceiver env Assignment 0 TInfer inputs Nothing expr
  ObjectLit _ _ -> literal expr
  ArrayLit _ _ -> literal expr
  _ -> infer env expr
  where
  literal value =
    let candidate = check env Satisfaction 0 target value
        -- A fresh literal can be wider than its hint. Keep diagnostics
        -- inside contextual callbacks when only their bodies fail.
        conflict d = d.at == 0 || A.elem d.code [2322, 2353, 2418, 2559, 2739, 2741, 4104]
    in if not (A.any conflict candidate.errors) then candidate
       else if openResult target && A.all (\d -> d.at /= 0 && d.code /= 2353) candidate.errors then candidate { ty = target }
       else infer env value

-- An inferred return may have unsolved type arguments inside an otherwise
-- concrete object shape. Its resolved members still provide input hints.
openResult :: Type -> Boolean
openResult = case _ of
  TInfer -> true
  TNamed _ _ args -> A.any (openResult <<< _.ty) args
  TFunction _ _ result -> openResult result
  TObject fs -> A.any (openResult <<< _.ty) fs
  TArray t -> openResult t
  TReadonlyArray t -> openResult t
  TTuple _ ts -> A.any openResult ts
  TUnion ts -> A.any openResult ts
  _ -> false

signature :: Maybe Type -> Use -> Context -> Maybe Recursion.Cycle -> Int -> ReturnSpec -> Array TypeParam -> Array Param -> Type -> Array Stmt -> Type -> Typed
signature assigned use parent cycle origin spec typeParams raw result body target =
  let at = spec.at
      capture = Scope.captureParameters parent typeParams
      env = capture.env
      function = resolve env.defs (capture.enter target)
      names = case function of
        TFunction ns _ _ | A.null typeParams && A.any (inferred <<< _.ty) raw -> ns
        _ -> typeParams
      defs = parameters env.defs names
      -- The receiver is a pseudo-parameter. Contextual argument positions
      -- count only runtime values. Arrows retain their lexical receiver.
      signatureParams = case function of
        TFunction _ params _ -> expandRest env.defs params
        _ -> []
      contextual = case A.head raw of
        Just p | p.name == "this" -> signatureParams
        _ -> runtimeParameters signatureParams
      variadic = A.last contextual >>= Library.restType
      canInfer = case variadic of
        Just _ -> true
        _ -> required (runtimeParameters raw) <= A.length (runtimeParameters signatureParams)
      param i p
        | not canInfer || not (inferred p.ty) = p
        | p.rest = case variadic of
            Just element -> p { ty = TArray element }
            _ | not (A.null contextual) ->
              p { ty = syntheticTuple false (map (\q -> optional q.optional q.ty) (A.drop i contextual)) }
            _ -> p
        | otherwise = case A.index contextual i of
            Just t | not t.rest -> p { ty = optional (t.optional && not p.optional) t.ty }
            _ -> p { ty = fromMaybe p.ty variadic }
      ps = A.mapWithIndex param raw
      declarations p = case p.pattern of
        Just pattern -> bindings pattern
        Nothing -> [{ at: if p.rest then p.at + 1 else p.at, name: p.name }]
      validateName state p =
        let repeated = case Map.lookup p.name state.seen of
              Just old -> [duplicate old p.name, duplicate p.at p.name]
              Nothing -> []
        in state { seen = Map.insert p.name p.at state.seen, errors = state.errors <> repeated }
      validate state p =
        let next = foldl validateName state (declarations p)
            misplaced = if state.optional && not p.optional && not p.rest then
                [diagnostic p.at 1016 "A required parameter cannot follow an optional parameter."]
              else []
        in next { optional = state.optional || p.optional && not (Defaults.defaulted p), errors = next.errors <> misplaced }
      patterned = A.any (\p -> case p.pattern of
        Just _ -> true
        Nothing -> false) ps
      validity = if A.length ps < 2 && not patterned then [] else
          (foldl validate { seen: Map.empty, optional: false, errors: [] } ps).errors
      implicit = case _ of
        Identifier pos name -> [diagnostic pos 7031 ("Binding element '" <> name <> "' implicitly has an 'any' type.")]
        ObjectLit _ fs -> A.concatMap (implicit <<< _.value) fs
        ArrayLit _ xs -> A.concatMap implicit xs
        Spread _ x -> implicit x
        _ -> []
      issues i p
        | not p.rest && inferred p.ty, Just pattern <- p.pattern = implicit pattern
        | spec.async && p.name == "await" = [diagnostic p.at 1359 "Identifier expected. 'await' is a reserved word that cannot be used here."]
        | not p.rest && inferred p.ty =
            [diagnostic p.at 7006 ("Parameter '" <> p.name <> "' implicitly has an 'any' type.")]
        -- A contextual input belongs to the signature that supplied it.
        -- Its generic names may be bound only in that declaration.
        | not p.rest, Just original <- A.index raw i, inferred original.ty = []
        | not p.rest = Scope.annotationCycle locals.env p.at p.name p.ty <>
            Scope.checkNames locals.env locals.env.defs (\scope -> typeErrors scope p.ty)
        | otherwise =
            let position = if i + 1 < A.length ps then [diagnostic p.at 1014 "A rest parameter must be last in a parameter list."] else []
                opt = if p.optional then [diagnostic (p.at + 2) 1047 "A rest parameter cannot be optional."] else []
                collection depth ty
                  | depth >= 64 = false
                  | otherwise = case apparent defs ty of
                      TArray _ -> true
                      TReadonlyArray _ -> true
                      TTuple _ _ -> true
                      TAny -> true
                      TNever -> true
                      TConditional _ _ _ yes no -> collection (depth + 1) yes && collection (depth + 1) no
                      TUnion xs -> A.all (collection (depth + 1)) xs
                      TIntersection xs -> A.any (collection (depth + 1)) xs
                      _ -> false
                array = case apparent defs p.ty of
                  TInfer -> [diagnostic p.at 7019 ("Rest parameter '" <> p.name <> "' implicitly has an 'any[]' type.")]
                  TAny -> []
                  t | not p.optional && collection 0 t -> []
                  _ -> [diagnostic p.at 2370 "A rest parameter must be of an array type."]
            in position <> array <> opt <> typeErrors defs p.ty
      -- A later write, including one in a closure or another parameter
      -- initializer, breaks the relationship between parameter bindings.
      parameterWrites = if patterned then assignments (A.mapMaybe (map Expression <<< _.pattern) ps <> body) else Set.empty
      arg scope p = case p.pattern of
        Nothing -> scope { env = bind scope.env p.at "parameter" p.name (optional p.optional p.ty) true }
        Just pattern ->
          let ty = optional p.optional p.ty
              linked = related parameterWrites scope.env pattern ty
              typedByCaller = not (A.null contextual) && not (inferred p.ty) &&
                A.any (\r -> r.at == p.at && inferred r.ty) raw
              declared = if typedByCaller then contextualParameter check linked pattern ty
                         else destructure check inferInputs linked "parameter" pattern ty (Missing p.at)
          in declared { errors = scope.errors <> declared.errors }
      generator = if spec.generator then Just (Generators.signature defs spec.async at result target) else Nothing
      -- An annotated generator checks each return immediately. An inferred
      -- callback instead compares the completed generator at its use site.
      expected = case generator of
        Just g | g.explicit -> g.types.returned
        Just _ -> TInfer
        Nothing | spec.async && not (inferred result) -> (Async.unwrap (resolve defs) union at 1058 result).ty
        _ -> returnValue result
      annotation = case generator of
        Just g -> g.errors
        Nothing | not spec.async || inferred result -> []
        _ -> case resolve defs result of
          TNamed _ "Promise" [_] -> []
          _ | TNamed _ "Promise" _ <- result -> []
          _ -> [diagnostic at 1064 ("The return type of an async function or method must be the global Promise<T> type. Did you mean to write 'Promise<" <> describeType expected <> ">'?")]
      -- The private name surrounds the parameters, defaults and body.
      -- A parameter, lexical binding or local var may shadow it.
      lexical = case spec.self of
        Just id -> bind env id.at "function" id.name (Scope.provisional spec names ps result) true
        _ -> env
      hint = case function of
        _ | Just g <- generator, not g.explicit -> g.types.returned
        TFunction _ _ TVoid -> TInfer
        TFunction _ _ TUnknown -> TInfer
        TFunction _ _ (TPredicate _ _ _ _ _) -> TInfer
        TFunction _ _ t | inferred result && not spec.generator ->
          if spec.async then promisedResult defs t else t
        _ -> TInfer
      inner = lexical { level = env.level + 1, fn = env.fn + 1, fnLevel = env.level + 1, defs = parameters lexical.defs names
                  , result = expected, async = spec.async, returnHint = hint
                  , cycle = if inferred result then cycle else Nothing
                  , generator = map (\g -> { explicit: g.explicit, types: g.types }) generator }
      receiver = if not spec.dynamicThis then inner else
        let cleaned = inner { values = Map.delete "super" (Map.delete "this" inner.values)
                            , defs = if Set.member "this" inner.queries then Map.delete (queryKey "this") inner.defs else inner.defs }
            fresh = bind cleaned origin "arguments" "arguments" (Library.reference "IArguments") true
        in case A.head signatureParams of
          Just p | p.name == "this" -> bind fresh origin "this" "this" p.ty true
          _ | Just ty <- assigned -> bind fresh origin "this" "this" ty true
          _ -> fresh
      -- Ordinary functions own new.target even where contextual typing
      -- supplies this. Arrows retain both the target and its flow facts.
      withTarget
        | not spec.ownsNewTarget || receiver.constructorFn == receiver.fn = receiver
        | otherwise =
            case cycle of
              Just owner | Just b <- Map.lookup owner.target.name (if owner.outer >= 0 then env.values else lexical.values)
                , b.at == owner.target.at ->
                  -- Keep the symbol's signature as well as its query.
                  -- A parameter or a local may shadow the function name.
                  let key = owner.target.name
                      ty = if Set.member key lexical.queries && key /= "default" then TQuery b.at key [] else b.ty
                  in put receiver "new.target" (b { ty = ty, declared = b.ty, storage = "new.target"
                    , assigned = true, explicit = true, fn = receiver.fn, level = receiver.level })
              _ -> bind receiver origin "new.target" "new.target" (Scope.provisional spec names ps result) true
      bound = Defaults.parameters check arg withTarget raw ps
      locals = bound.scope
      checked = block locals.env body
      -- A unique symbol widens only when it is the entire inferred
      -- return type. Preserve contextual singletons and let generic
      -- calls infer their constrained type arguments from callbacks.
      inferredReturn ty = case ty, use of
        TUnique _ _, Argument -> ty
        TUnique _ _, _ | inferred hint || assignable defs TSymbol hint -> TSymbol
        _, _ -> ty
      -- A non-returning expression infers never. Declarations and
      -- class methods keep void for compatibility with overrides.
      hasUndefined TUndefined = true
      hasUndefined (TUnion ts) = A.any hasUndefined ts
      hasUndefined _ = false
      inferredResult
        | A.null checked.returns && not spec.declaration && checked.exits && not spec.generator = TNever
        -- A function with no returned expressions infers void unless
        -- contextual typing specifically includes undefined. A bare
        -- path mixed with values contributes undefined to their union.
        | A.all _.bare checked.returns =
            if not spec.generator && not (inferred hint) && hasUndefined (resolve defs hint) then TUndefined else TVoid
        | otherwise = inferredReturn (returnUnion checked.env.defs checked.exits checked.returns)
      actual
        | not (inferred result || tupleHint result) = result
        | spec.generator = Generators.inferredType defs spec.async checked.yields inferredResult
        | spec.async = Async.promise inferredResult
        | [Return _ (Call _ _ _ args)] <- body, [{ ty: TPredicate _ _ i false targetType }] <- checked.returns
        , Just arg@(Identifier pos name) <- A.index args i =
            let params = runtimeParameters ps
                after = Scope.narrowBy locals.env arg true (Just targetType)
            in case A.findIndex (\p -> p.name == name && not p.rest) params, Map.lookup name after.values of
              Just index, Just b | not (isAny b.ty) && (isAny b.declared || not (assignable env.defs b.declared b.ty)) ->
                case b.ty of
                  TNever -> TBoolean
                  _ -> TPredicate pos name index false b.ty
              _, _ -> TBoolean
        | otherwise = inferredPredicate locals.env (runtimeParameters ps) body inferredResult
      move d = if spec.async && inferred result && (d.code == 1058 || d.code == 1062) then d { at = origin } else d
      missing = case resolve defs expected of
        _ | checked.exits || spec.generator && inferred result -> []
        TUnknown | spec.async && not spec.generator && A.null checked.returns ->
          [diagnostic at 2355 "A function whose declared type is neither 'undefined', 'void', nor 'any' must return a value."]
        _ | assignable defs TUndefined expected -> []
        TNever -> [diagnostic at 2534 "A function returning 'never' cannot have a reachable end point."]
        _ | A.null checked.returns ->
          [diagnostic at 2355 "A function whose declared type is neither 'undefined', 'void', nor 'any' must return a value."]
        _ -> [diagnostic at 2366 "Function lacks ending return statement and return type does not include 'undefined'."]
  in { ty: capture.leave names bound.params actual
     , errors: parameterErrors env.defs names <> validity <> A.concat (A.mapWithIndex issues ps) <> Scope.checkNames checked.env checked.env.defs (\scope -> returnErrors scope ps result) <> locals.errors <> annotation <> map move checked.errors <> missing
     }

-- A single fresh primitive widens on return. A union of different
-- literals preserves their alternatives, including a fall-through path.
-- Reduce redundant primitive literals before exposing the signature.
returnUnion :: Definitions -> Boolean -> Array ReturnEvidence -> Type
returnUnion defs exits values =
  let -- A query and its underlying symbol can denote the same choice.
      choice ty = case ty of
        TQuery _ _ _ | key@(TUnique _ _) <- resolve defs ty -> key
        TNamed _ name [] | Just (AliasBody [] _ _ _ _) <- Map.lookup name defs
                         , key@(TUnique _ _) <- resolve defs ty -> key
        _ -> returnValue ty
      -- A freshly returned literal can be subsumed by a declared
      -- alternative that admits all of its properties. A reference
      -- has lost freshness and must keep its own shape.
      covers fields target = case fieldsOf defs target of
        Just available | A.length available > A.length fields
          , present <- fieldSet available (A.length fields)
          , A.all (hasField present) fields -> assignable defs (TObject fields) target
        _ -> false
      alternatives value = case resolve defs value.ty of
        TUnion parts -> parts
        _ -> [value.ty]
      combine _ =
        let split = A.partition _.fresh values
            declared = A.concatMap alternatives split.no
            shape value = case value.ty of
              TObject fields | not (A.any (covers fields) declared) -> Just fields
              _ -> Nothing
            fresh = A.mapMaybe shape split.yes
        in union (map (choice <<< _.ty) split.no <> case fresh of
             [] -> []
             [fields] -> [TObject fields]
             _ -> [Collection.objects fresh])
      literal value = case value.ty of
        TObject _ -> true
        _ -> not value.fresh
      choices = if A.length values > 1 && A.any _.fresh values && A.all literal values then combine unit
                else union (map (choice <<< _.ty) values)
      simplify ts =
        let hasBoolean = A.any (case _ of
              TBoolean -> true
              _ -> false) ts
            both = A.any (case _ of TLiteral "true" TBoolean -> true
                                    _ -> false) ts &&
                   A.any (case _ of TLiteral "false" TBoolean -> true
                                    _ -> false) ts
            hasNumber = A.any (case _ of TNumber -> true
                                         _ -> false) ts
            hasString = A.any (case _ of TString -> true
                                         _ -> false) ts
            retain = case _ of
              TLiteral _ TBoolean -> not (hasBoolean || both)
              TLiteral _ TNumber -> not hasNumber
              TLiteral _ TString -> not hasString
              _ -> true
            remaining = A.filter retain ts
        in if both && not hasBoolean then union (A.cons TBoolean remaining)
           else case remaining of
             [only] -> only
             many -> TUnion many
  in case choices of
    TNever | not exits -> TVoid
    TVoid -> TVoid
    TUnion ts -> optional (not exits) (simplify ts)
    t | not exits -> optional true t
    t | A.any _.keep values -> t
    t -> widen t

-- Infer a guard only from a single return testing a parameter directly.
-- An explicit boolean annotation or additional control flow opts out.
inferredPredicate :: Context -> Array Param -> Array Stmt -> Type -> Type
inferredPredicate env ps [Return _ test@(Binary _ _ op left right)] TBoolean
  | A.elem op ["===", "==", "!==", "!="] =
      let subject = case left, right of
            Unary _ "typeof" x, Literal _ _ TString -> Just x
            Literal _ _ TString, Unary _ "typeof" x -> Just x
            x, Literal _ _ _ -> Just x
            Literal _ _ _, x -> Just x
            _, _ -> Nothing
          args = A.filter (\p -> not p.rest) ps
      in case subject of
        Just (Identifier at name) | Just i <- A.findIndex (\p -> p.name == name) args, Just p <- A.index args i ->
          let after = Scope.narrow env test true
              input = optional p.optional p.ty
          in case Map.lookup name after.values of
            Just b | not (isAny input) && not (assignable env.defs input b.ty) -> case b.ty of
              TNever -> TBoolean
              narrowed -> TPredicate at name i false narrowed
            _ -> TBoolean
        _ -> TBoolean
inferredPredicate _ _ _ other = other

-- Keep the selected signature's instantiated predicate while testing a
-- call. Other expressions and value contexts see boolean or void.
testValue :: Context -> Expr -> Typed
testValue env call@(Call _ _ _ _) = expression env TInfer call
testValue env value = infer env value

assertionError :: Context -> Expr -> Maybe Diagnostic
assertionError env callee =
  let root = case _ of
        Identifier _ name -> case Map.lookup name env.values of
          Just b | not b.explicit -> Just (diagnostic (first callee) 2775 "Assertions require every name in the call target to be declared with an explicit type annotation.")
          _ -> Nothing
        Member _ owner _ -> root owner
        _ -> Just (diagnostic (first callee) 2776 "Assertions require the call target to be an identifier or qualified name.")
  in root callee

applyPredicate :: Context -> Expr -> Boolean -> Type -> Context
applyPredicate env expr positive result = case expr, result of
  Call _ fn _ args, TPredicate _ name i _ target ->
    let receiver = case fn of
          Member _ owner _ -> Just owner
          Index _ owner _ -> Just owner
          _ -> Nothing
        subject = if name == "this" then receiver else A.index args i
    in case subject of
      Just arg | inferred target -> narrow env arg true
      Just arg ->
        let ty = if name == "this" then substitute (Map.singleton "this" (infer env arg).ty) target else target
        in Scope.narrowBy env arg positive (Just ty)
      Nothing -> env
  _, _ -> env

narrow :: Context -> Expr -> Boolean -> Context
narrow env expr positive = case expr of
  Call _ _ _ _ -> narrowResult (testValue env expr) env expr positive
  Binary _ _ "=" _ _ -> narrowResult (testValue env expr) env expr positive
  Unary _ "!" condition -> narrow env condition (not positive)
  Binary _ _ op a b | A.elem op ["===", "==", "!==", "!="] ->
    let -- A comparison against a boolean literal can itself be the
        -- condition for a predicate call or another guard.
        tested test value =
          let branch = (positive == (op == "===" || op == "==")) == (value == "true")
          in case test of
            Binary _ _ inner _ _ | A.elem inner ["instanceof", "in", "===", "==", "!==", "!="] -> narrow env test branch
            Call _ _ _ _ -> case (testValue env test).ty of
              pred@(TPredicate _ _ _ false _) -> applyPredicate env test branch pred
              _ -> Scope.narrow env expr positive
            _ -> Scope.narrow env expr positive
    in case a, b of
      _, Literal _ value TBoolean -> tested a value
      Literal _ value TBoolean, _ -> tested b value
      _, _ -> Scope.narrow env expr positive
  Binary _ _ op a b | (op == "&&" && positive) || (op == "||" && not positive) ->
    narrow (narrow env a positive) b positive
  Binary _ _ op a b | op == "&&" || op == "||" ->
    -- Either operand suffices on this edge. Join only the bindings
    -- narrowed on both sides, without walking unrelated scope entries.
    let left = narrow env a positive
        right = narrow env b positive
        merge current name = case Map.lookup name left.values, Map.lookup name right.values of
          Just x, Just y | x.at == y.at ->
            Scope.refined current name ((Evolving.merge x y) { assigned = x.assigned && y.assigned })
          _, _ -> current
    in foldl merge env (Set.intersection left.narrowed right.narrowed)
  _ -> Scope.narrow env expr positive

-- Boolean literal tokens determine which edges can execute. A
-- parenthesized expression has a different start and still uses normal
-- flow analysis. Both arms contribute types and syntax diagnostics.
branchResult :: Int -> Typed -> Context -> Expr -> Boolean -> Context
branchResult at test env expr positive =
  let impossible start condition = case condition of
        Literal pos value TBoolean -> pos == start && positive /= (value == "true")
        Binary pos right op a b | pos == start && (op == "&&" && positive || op == "||" && not positive) ->
          impossible start a || impossible right b
        _ -> false
      narrowed = narrowResult test env expr positive
  in if impossible at expr then narrowed { unreachableFn = env.fn } else narrowed

narrowResult :: Typed -> Context -> Expr -> Boolean -> Context
narrowResult test env expr positive = case expr, test.ty of
  Call _ _ _ _, TPredicate _ _ _ false _ -> applyPredicate env expr positive test.ty
  Call _ _ _ _, _ -> Scope.narrow env expr positive
  -- Testing an assignment tests its result. Both the variable receiving
  -- that result and a simple source reference carry the guard.
  Binary _ _ "=" lhs rhs, _ | A.null test.errors ->
    let current = case lhs of
          Identifier _ name | Just b <- Map.lookup name env.values ->
            let ty = Scope.assignedType env.defs b.declared test
            in Scope.refined env name (b { ty = ty, assigned = true })
          _ -> env
    in narrow (Scope.narrow current lhs positive) rhs positive
  Binary _ _ "=" _ _, _ -> env
  _, _ -> narrow env expr positive

inferInputs :: Context -> Type -> Expr -> Typed
inferInputs env hint value = case value of
  Call _ _ _ _ -> expression env hint value
  _ -> check env Argument (first value) (literalInputs env.defs hint value) value

infer :: Context -> Expr -> Typed
infer env = check env Assignment 0 TInfer

-- A fresh discriminated literal has a contextual type when its tags select
-- exactly one member. Retain the union if there is no unique selection.
objectContext :: Context -> Type -> Array Property -> Type
objectContext env target props =
  let defs = env.defs
      -- Select each discriminated constituent independently before
      -- intersecting, without constructing their Cartesian product.
      hasChoice t = case resolve defs t of
        TUnion _ -> true
        _ -> false
      select t = case resolve defs t of
        TUnion alternatives -> unionContext env t props alternatives
        _ -> t
  in case resolve defs target of
    TIntersection parts | A.any hasChoice parts -> TIntersection (map select parts)
    TUnion parts -> unionContext env target props parts
    _ -> target

unionContext :: Context -> Type -> Array Property -> Array Type -> Type
unionContext env target props ts =
    let defs = env.defs
        candidate t = case fieldsOf defs t of
          Nothing -> false
          Just fs -> A.all (matches fs) props
        tag (Literal _ _ TNull) = Just TNull
        tag (Literal _ _ TUndefined) = Just TUndefined
        tag (Literal _ raw primitive) = Just (TLiteral raw primitive)
        tag (Template _ {literal: Just raw}) = Just (TLiteral raw TString)
        tag (Template _ _) = Just TString
        tag (Identifier _ name) = case Map.lookup name env.values of
          Just b -> case resolve defs b.ty of
            t@(TLiteral _ _) -> Just t
            TString -> Just TString
            TNumber -> Just TNumber
            TUndefined -> Just TUndefined
            TNull -> Just TNull
            _ -> Nothing
          Nothing -> Nothing
        tag _ = Nothing
        -- A tag may represent several alternatives within one arm.
        -- Open types like string are compatible, but cannot select an arm.
        nullish TNull = true
        nullish TUndefined = true
        nullish _ = false
        finite t = case resolve defs t of
          TNever -> true
          TUndefined -> true
          TNull -> true
          TLiteral _ _ -> true
          TUnion parts -> A.all (case _ of
            TLiteral _ _ -> true
            _ -> false) parts
          _ -> false
        matches fs prop = case tag prop.value, fieldNamed prop.name fs of
          Just literal, Just field | finite field.ty ->
            assignable defs literal (optional field.optional field.ty)
          _, _ -> true
        tagged t = case fieldsOf defs t of
          Nothing -> false
          Just fs -> A.any (\prop -> case tag prop.value, fieldNamed prop.name fs of
            Just _, Just field | finite field.ty -> true
            _, _ -> false) props
        -- If the discriminants are inconclusive, missing required keys
        -- can still rule out an arm of an options union. A spread may
        -- provide those keys, so keep the full union in that case.
        complete t = case fieldsOf defs t of
          Nothing -> false
          Just fs -> A.all (\f -> not (isNamed f) || f.optional || A.any (\p -> p.name == f.name) props) fs
        -- A computed symbol is a required key too. Prefer the one
        -- branch covering the literal when another needs a missing key.
        missingSymbol t = case fieldsOf defs t of
          Nothing -> false
          Just fs -> A.any (case _ of
            {kind: ComputedKey _ key@(TUnique _ _), optional: false} ->
              not (A.any (\p -> sameType key p.computed) props)
            _ -> false) fs
        -- A map in a union can supply the context for nested literals
        -- when the other alternatives do not declare their keys.
        indexTarget t = case fieldsOf defs t of
          Just fs -> A.any (case _ of
            {kind: IndexKey _ _} -> true
            _ -> false) fs
          Nothing -> false
        covers t = case fieldsOf defs t of
          Just fs -> A.all (\p -> case ObjectKeys.expected defs p fs of
            Just _ -> true
            Nothing -> false) props
          Nothing -> false
        -- A failed literal test can leave just an unrelated branch
        -- without the tested member. Prefer the branch that supplies
        -- the literal's keys so we can diagnose the bad value there.
        fallback _ = case A.filter complete ts of
          [t] -> t
          _ -> target
        -- Nullish values can disambiguate a nullable tag from an open
        -- string or number. Keep a member already selected by literal
        -- tags so its incompatible fields are diagnosed in place.
        compatible t = case fieldsOf defs t of
          Just fs -> A.all (\prop -> case tag prop.value, fieldNamed prop.name fs of
            Just value, Just field | nullish value -> assignable defs value (optional field.optional field.ty)
            _, _ -> true) props
          Nothing -> true
        filtered = A.filter candidate ts
        refine = A.length filtered > 1 && A.any (\p -> fromMaybe false (map nullish (tag p.value))) props
    in case if refine then A.filter compatible filtered else filtered of
      [t] | tagged t || complete t || A.any (isSpread <<< _.value) props -> t
      choices | not (A.any (isSpread <<< _.value) props) -> case A.filter complete choices of
        [t] -> t
        remaining -> case A.filter covers remaining of
          [t] | indexTarget t || A.any missingSymbol remaining -> t
          _ -> fallback unit
      _ -> target

-- A tuple of inference slots asks for positional inference without
-- imposing a concrete return type or discarding a candidate's own type.
tupleHint :: Type -> Boolean
tupleHint (TTuple _ slots) = not (A.null slots) && A.all inferred slots
tupleHint _ = false

arrayHint :: Type -> Boolean
arrayHint (TReadonlyArray t) = tupleHint t
arrayHint _ = false

arrayElementContext :: Context -> Type -> Maybe Type
arrayElementContext env = case _ of
  TReadonlyArray t -> Just t
  TArray t -> Just t
  TObject fs -> case indexField (resolve env.defs) TNumber fs of
    Just {kind: IndexKey _ TNumber, ty} -> Just ty
    _ -> Nothing
  _ -> Nothing

-- An assertion supplies contextual types for parameters and literal
-- positions, but the comparison is against the inferred expression as a
-- whole. Checking each element by assignment would reject valid narrowing.
assertionValue :: Context -> Type -> Expr -> Typed
assertionValue env target expr = case expr of
  Call _ _ _ _ | TFunction _ _ _ <- resolve env.defs target -> expression env target expr
  Unary _ "yield" _ -> expression env target expr
  Arrow start ns ps result spec body ->
    functionValue false env Nothing Assignment 0 target start ns ps result spec body
  ObjectLit _ _ -> checkReceiver env Assignment 0 TInfer target Nothing expr
  Cast pos value@(ArrayLit _ _) (TNamed _ "const" []) -> constArray env target pos value
  ArrayLit start items ->
    let resolved = resolve env.defs target
        choices = case resolved of
          TUnion arms -> map (resolve env.defs) arms
          other -> [other]
    in contextualArray env resolved choices start items
  _ -> infer env expr

-- In a literal of known length a required suffix is counted from
-- the right. Only the positions between the two fixed regions use
-- the rest element type. An ordinary indexed read has no such length.
tupleContext :: Array Type -> Int -> Int -> Maybe Type
tupleContext slots count =
  let prefix = A.takeWhile (not <<< restSlot) slots
      start = A.length prefix
      suffix = A.drop (start + 1) slots
      boundary = count - A.length suffix
      middle = case A.index slots start of
        Just t@(TSlot _ _ _ true (TArray _)) -> Just (slotType t)
        Just t@(TSlot _ _ _ true (TReadonlyArray _)) -> Just (slotType t)
        _ -> Nothing
      hint i
        | i < start = map slotType (A.index prefix i)
        | i >= boundary && not (A.any restSlot suffix) = map slotType (A.index suffix (i - boundary))
        | otherwise = middle
  in hint

-- Build the actual array or tuple from the available position hints,
-- leaving the caller to check the assembled value against the target.
contextualArray :: Context -> Type -> Array Type -> Int -> Array Expr -> Typed
contextualArray env resolved choices start items =
  let tuple = A.any (case _ of
        TTuple _ _ -> true
        _ -> false) choices
      hint i (TTuple _ slots) = tupleContext slots (A.length items) i
      hint _ choice = arrayElementContext env choice
      context i = case A.mapMaybe (hint i) choices of
        [] -> fromMaybe TInfer (Generators.iterableHint env.defs resolved)
        values | TIntersection _ <- resolved -> case A.filter (not <<< isAny) values of
          [] -> TAny
          specific -> union specific
        values -> union values
  in if A.any isSpread items then
       if tuple then tupleLiteral start env (infer env) (assertionItem env) false [] items
       else infer env (ArrayLit start items)
     else if not tuple && inferred (context 0) then infer env (ArrayLit start items)
     else
       let changes = readChanges env first invalidateReads items
           element i e = assertionItem (beforeWrite env changes (first e)) (context i) e
           parts = A.mapWithIndex element items
           slots = map _.ty parts
       in { ty: if tuple then syntheticTuple false slots else TArray (union slots)
          , errors: A.concatMap _.errors parts }

-- A contextual literal domain keeps the original value. A broader
-- primitive context widens the expression in the ordinary way.
assertionItem :: Context -> Type -> Expr -> Typed
assertionItem env expected value =
  let result = assertionValue env expected value
      narrow depth _ | depth >= 64 = false
      narrow depth t = case resolve env.defs t of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnion members -> A.any (narrow (depth + 1)) members
        _ -> false
  in case result.ty of
    TLiteral _ _ | narrow 0 expected || Scope.fixedArgument env value -> result
    _ -> result { ty = widen result.ty }

-- A const array literal may still receive a mutable array context.
-- This does not strip readonly from a pre-existing tuple binding.
constArray :: Context -> Type -> Int -> Expr -> Typed
constArray env target pos value =
  let result = Assertion.constant env infer pos value
      ty = case resolve env.defs target, result.ty of
        TArray _, TTuple info ts -> TTuple (info { readonly = false }) ts
        TTuple { readonly: false } _, TTuple info ts -> TTuple (info { readonly = false }) ts
        _, _ -> result.ty
  in result { ty = ty }

-- Contextual checking descends into fresh literals so errors point to
-- individual members/elements. Stored object values use structural typing.
check :: Context -> Use -> Int -> Type -> Expr -> Typed
check env use at target expr = checkReceiver env use at target target Nothing expr

-- Type assertions contextually type this without requiring the asserted
-- type to accept the literal as an ordinary assignment.
checkReceiver :: Context -> Use -> Int -> Type -> Type -> Maybe Type -> Expr -> Typed
checkReceiver env use at target receiver inherited expr =
  let checkedMismatch ty = case mismatch env.defs use at ty target of
        [d] | d.code == 2560 -> [d { at = first expr }]
        errors -> errors
      finish result =
        if inferred target || tupleHint target || arrayHint target || not (A.null result.errors) then result
        else result { errors = checkedMismatch result.ty }
      contextual value = case value of
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Arrow _ _ _ _ _ _ -> true
        Conditional _ _ yes no -> contextual yes || contextual no
        _ -> false
  in case expr of
    Conditional start condition yes no | not (inferred target) && contextual expr ->
      let test = guardValue env start condition [Expression yes] false
          branch positive = check (branchResult start test env condition positive) use at target
          a = branch true yes
          b = branch false no
      in { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
    ObjectLit _ raw ->
      let keys = ObjectKeys.prepare env infer raw
          -- A nested literal can inherit a ThisType marker. Never bind
          -- this on the enclosing scope: arrows must still capture it.
          marker = case ObjectMembers.contextualThis env.defs receiver of
            Nothing -> inherited
            own -> own
          members = ObjectMembers.prepareWith env infer receiver marker keys.props
          props = members.props
          visit ctx q = invalidateReads (foldl invalidateReads ctx q.keyExpr) q.value
          changes = readChanges env _.at visit props
          assertion = inferred target && not (inferred receiver)
          context = objectContext env receiver props
          -- A non-primitive guard contributes no contextual members.
          -- Preserve it in the actual target for the assignment check.
          fields = case fieldsOf env.defs context of
            Just fs -> fs
            Nothing | Just _ <- marker, TIntersection ts <- resolve env.defs context ->
              let objectGuard TNonPrimitive = true
                  objectGuard _ = false
              in if A.any objectGuard ts then
                   fromMaybe [] (fieldsOf env.defs (TIntersection (A.filter (not <<< objectGuard) ts)))
                 else []
            _ -> []
          targets = ObjectKeys.targets fields (A.length props)
          -- A conditional arm can supply a literal context even when
          -- failure must be reported against the entire object. Collect
          -- the possible result types once for all the literal's members.
          deferred = if not (A.null fields) || inferred context then Nothing
            else case resolve env.defs context of
              TIntersection parts ->
                let arms = A.concatMap (fromMaybe [] <<< conditionalTargets env.defs <<< resolve env.defs) parts
                in if A.null arms then Nothing else Just { arms, standalone: false }
              t -> map (\arms -> { arms, standalone: true }) (conditionalTargets env.defs t)
          literalMember p =
            let literal (TLiteral _ _) = true
                literal (TUnion ts) = A.any literal ts
                literal _ = false
                has t = case fieldsOf env.defs t >>= ObjectKeys.expected env.defs p of
                  Just f -> literal (resolve env.defs f.ty)
                  _ -> false
            in case deferred of
              Just contextArms -> A.any has contextArms.arms
              _ -> false
          expectedType p = case ObjectKeys.contextual env.defs targets p of
              Just f -> optional f.optional (receiverType context f.ty)
              Nothing -> case context of
                TNamed _ "Object" [] | TNamed (-2) "Object" [] <- resolve env.defs context ->
                  fromMaybe TInfer (Library.member (Library.reference "Object") p.name)
                -- When several union arms can supply this property,
                -- include their index signatures before widening a literal.
                _ -> case p.value of
                  Literal _ _ TNull -> TInfer
                  Literal _ _ TUndefined -> TInfer
                  Literal _ _ _ -> unionHint p true
                  Arrow _ _ _ _ _ _ | not (isAny context) -> unionHint p false
                  _ -> TInfer
          unionHint p literal = case resolve env.defs context of
            TUnion choices ->
              let hint f = optional (literal && f.optional) f.ty
                  fromChoice t = map hint (fieldsOf env.defs t >>= ObjectKeys.expected env.defs p)
              in case A.mapMaybe fromChoice choices of
                [] -> TInfer
                [_] | literal -> TInfer
                hints -> union hints
            _ -> TInfer
          property p | p.accessor /= "" =
            let member = ObjectMembers.accessor members.scope infer members.pairs p
                expected = expectedType p
            in if assertion || inferred expected || not (A.null member.errors) then member
               else member { errors = mismatch env.defs Assignment p.at member.field.ty expected }
          property p =
            let expected = expectedType p
                -- Primitive union members also expose prototype methods.
                -- Conflicting callback signatures lose contextual typing.
                clashes t = case resolve env.defs t of
                  TObject _ -> false
                  -- A callable constituent is not a candidate for an
                  -- object literal just because it inherits apply or bind.
                  TFunction _ _ _ -> false
                  base -> case Library.member base p.name of
                    Just (TFunction _ ps _) ->
                      let differs t' = case resolve env.defs t' of
                            TFunction _ qs _ -> not (sameType (TFunction [] ps TVoid) (TFunction [] qs TVoid))
                            _ -> false
                      in case resolve env.defs expected of
                        TUnion ts -> A.any differs ts
                        t' -> differs t'
                    _ -> false
                base = ObjectMembers.receiver env members.scope expected p.value
                scope = if A.null base.reads then base else
                  foldl invalidateReads (beforeWrite base changes p.at) p.keyExpr
                value = ObjectMembers.localValue p.value
                checked = case p.value of
                  Binary start pos "=" (Identifier atName _) rhs | start == p.at && atName == p.at ->
                    let initial = infer scope rhs
                        msg = "Did you mean to use a ':'? An '=' can only follow a property name when the containing object literal is part of a destructuring pattern."
                    in initial { errors = A.cons (diagnostic (pos - 1) 1312 msg) initial.errors }
                  Arrow _ _ _ _ _ _ | TUnion choices <- resolve env.defs target, A.any clashes choices ->
                    infer scope value
                  ObjectLit _ _ | Just _ <- marker, not (inferred expected) ->
                    if assertion then checkReceiver scope Assignment 0 TInfer expected marker value
                    else checkReceiver scope Assignment p.at expected expected marker value
                  _ | assertion -> assertionItem scope expected value
                  _ -> check scope Assignment p.at expected value
                ty = case use of
                  _ | assertion -> checked.ty
                  -- A dynamic property contributes an index domain. Keep
                  -- the incompatible value for the whole-object relation.
                  _ | IndexKey _ _ <- kind, not (A.null checked.errors) -> checked.ty
                  _ | TLiteral _ _ <- checked.ty, inferred expected, literalMember p -> checked.ty
                  Satisfaction -> if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ | inferred expected -> if Scope.fixedArgument scope p.value then checked.ty else widen checked.ty
                  -- A contextual type guides a fresh object's inference.
                  -- Preserve its own members and discriminants when a
                  -- generic parameter captures this literal.
                  _ | ObjectLit _ _ <- p.value -> checked.ty
                  _ | ArrayLit _ _ <- p.value, TTuple _ _ <- checked.ty -> checked.ty
                  _ | Arrow _ _ _ _ _ _ <- p.value, TFunction _ _ TInfer <- expected -> checked.ty
                  Argument | Arrow _ _ ps _ _ _ <- p.value, A.any (inferred <<< _.ty) ps -> checked.ty
                  _ | Arrow _ _ ps _ _ _ <- p.value, TUnion _ <- expected, A.any (inferred <<< _.ty) ps -> checked.ty
                  _ | TLiteral _ _ <- checked.ty ->
                    if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ -> expected
                kind = ObjectKeys.kind p
                name = case kind of
                  IndexKey _ _ -> ""
                  _ -> p.name
            in { field: {at: p.at, numeric: p.numeric, kind, name, optional: false, ty}, errors: shorthand p (ObjectKeys.valueErrors p checked.ty expected checked.errors) }
          spread = A.any (isSpread <<< _.value) props
          own = if spread then A.filter (not <<< isSpread <<< _.value) props else props
          -- A fresh spread receives the surrounding member contexts,
          -- but the assembled object owns missing and excess checks.
          source value@(ObjectLit _ _) | not (inferred context) =
            checkReceiver env Assignment 0 TInfer context marker value
          source value = infer env value
          result = if spread then objectLiteral env source property props else
            let parts = map property props
            in { ty: TObject (map _.field parts), errors: A.concatMap _.errors parts }
          owner = case use of
            Satisfaction -> env.initializing
            _ -> at
          cycles = AccessorCycles.object env owner receiver members.pairs props
          errors = keys.errors <> members.errors <> cycles <> result.errors
          -- A property type mismatch takes precedence over excess keys.
          -- Independent diagnostics in a member body do not hide an
          -- additional unknown property.
          incompatible d = d.code == 2322 || d.code == 2418
          -- A union may have no shared members. An explicit property
          -- must still be known by at least one of its alternatives.
          absent p t = case fieldsOf env.defs t of
            Just fs | not (A.null fs) -> case ObjectKeys.expected env.defs p fs of
              Nothing -> true
              Just _ -> false
            _ -> false
          outside t p = case ObjectKeys.kind p of
            IndexKey _ _ -> false
            _ | isSpread p.value -> false
              | Just fs <- fieldsOf env.defs t, not (A.null fs) ->
                case ObjectKeys.expected env.defs p fs of
                  Nothing -> true
                  Just f | ObjectLit _ nested <- p.value -> A.any (outside f.ty) nested
                  _ -> false
              | otherwise -> false
          excess p = case ObjectKeys.kind p of
            IndexKey _ _ -> false
            _ | A.null fields -> case resolve env.defs context of
              TUnion choices -> A.all (absent p) choices && assignable env.defs result.ty context
              _ -> false
            _ -> case ObjectKeys.contextual env.defs targets p of
              Just _ -> false
              Nothing -> true
          extra = if assertion || A.any incompatible errors then [] else
            -- A dynamic key contributes an index domain. It cannot
            -- identify a specific excess property in the target.
            case A.find excess own of
              -- For a deferred conditional, the fresh object has to fit
              -- each possible result arm, including its known keys.
              -- Report a failure against the original conditional type.
              Nothing | Just { arms, standalone: true } <- deferred
                , A.any (\arm -> A.any (outside arm) own) arms ->
                  [failedRelation env.defs use at result.ty target]
              Nothing -> []
              Just p -> [diagnostic p.at 2353 ("Object literal may only specify known properties, and '" <> ObjectKeys.label p <> "' does not exist in type '" <> describeType context <> "'.")]
          actual = result { errors = errors <> extra }
      -- Each selected arm is a subtype of its original union. Checking
      -- the reconstructed intersection together lets weak constituents
      -- share a common property with their neighboring constituents.
      in case context of
        TIntersection _ | A.null actual.errors && not (A.null fields)
          , assignable env.defs actual.ty context -> actual
        _ -> finish actual
    Cast pos value@(ArrayLit _ _) (TNamed _ "const" []) ->
      finish (constArray env target pos value)
    -- Every sequence constituent can describe the same position.
    -- Keep discriminants from specific slots even beside any. Compare
    -- the completed literal once against the original intersection.
    ArrayLit start values | targetType@(TIntersection parts) <- resolve env.defs target
      , not (A.any isSpread values)
      , sequences <- map (resolve env.defs) parts
      , A.all (case _ of
          TArray _ -> true
          TReadonlyArray _ -> true
          TTuple _ _ -> true
          _ -> false) sequences ->
        finish (contextualArray env targetType sequences start values)
    -- A tuple in any arm provides positional context. Compare the resulting
    -- tuple with the original union to keep correlated positions together.
    ArrayLit start values | TUnion choices <- resolve env.defs target
      , arms <- A.filter (case _ of
          TNull -> false
          TUndefined -> false
          TNamed _ name [_] | Async.recognized name -> false
          _ -> true) choices
      , alternatives <- map (resolve env.defs) arms
      , A.any (case _ of
          TTuple _ _ -> true
          _ -> false) alternatives ->
        case alternatives of
          [one] -> check env use at one expr
          _ ->
            let changes = readChanges env first invalidateReads values
                position i (TTuple _ slots)
                  | A.any isSpread values = tupleAt false slots i
                  | otherwise = tupleContext slots (A.length values) i
                position _ other = arrayElementContext env other
                hint i = case A.mapMaybe (position i) alternatives of
                  [] -> TInfer
                  ts -> union ts
                item i e = check (beforeWrite env changes (first e)) Assignment (first e) (hint i) e
            in if A.any isSpread values then
              let prefix = A.mapWithIndex (\i _ -> hint i) values
              in finish (tupleLiteral start env (infer env) (\t e -> check env Assignment (first e) t e) false prefix values)
            else
              let parts = A.mapWithIndex item values
              in finish { ty: TTuple { readonly: false, at: start, starts: [] } (map _.ty parts), errors: A.concatMap _.errors parts }
    ArrayLit start values | TTuple { readonly: ro } ts <- resolve env.defs target, A.any isSpread values ->
      finish (tupleLiteral start env (infer env) (\t e -> check env Assignment (first e) t e) ro ts values)
    ArrayLit start values | TTuple info ts <- resolve env.defs target ->
      let hint = tupleContext ts (A.length values)
          prefix = A.length (A.takeWhile (not <<< restSlot) ts)
          -- A non-contextual expression in an open region is checked
          -- as part of the complete tuple, preserving error locations.
          targetAt i e | i < prefix || contextual e = fromMaybe TInfer (hint i)
          targetAt _ _ = TInfer
          changes = readChanges env first invalidateReads values
          item i e = check (beforeWrite env changes (first e)) Assignment (first e) (targetAt i e) e
          parts = A.mapWithIndex item values
          slots = if tupleHint target then map (widen <<< _.ty) parts else map _.ty parts
      in finish { ty: TTuple (info { at = start, starts = [] }) slots, errors: A.concatMap _.errors parts }
    ArrayLit start values ->
      let -- An array in a union can supply the contextual element type.
          -- Recursive tree types commonly alternate object and array arms.
          -- Keep the inferred elements for competing arrays so [1, "x"]
          -- cannot satisfy number[] | string[] via contextual widening.
          resolvedTarget = resolve env.defs target
          candidates = case resolvedTarget of
            TUnion choices ->
              let parts = map (resolve env.defs) choices
                  ambiguous = case _ of
                    TTuple _ _ -> true
                    TUnknown -> true
                    TObject [] -> true
                    t -> isAny t
              in if A.any ambiguous parts then [] else A.mapMaybe (arrayElementContext env) parts
            ty -> A.fromFoldable (arrayElementContext env ty)
          expected = case candidates of
            [] -> TInfer
            [one] -> one
            many -> union many
          dynamic (Spread _ (ArrayLit _ _)) = false
          dynamic e = isSpread e
          allSpread = A.all dynamic values
          -- An iterable can contextualize a callback without imposing a
          -- numeric index signature. Check assignability of the resulting
          -- array once, preserving the location of a failed assignment.
          hint = case resolvedTarget of
            TUnion _ | Just ty <- Generators.iterableHint env.defs resolvedTarget -> ty
            TObject _ | inferred expected, { errors: [], ty } <- iterable env start resolvedTarget ->
              case resolve env.defs ty of
                TFunction names ps _ -> TFunction names ps TInfer
                _ -> ty
            _ -> TInfer
          changes = readChanges env first invalidateReads values
          item e
            | allSpread = infer (beforeWrite env changes (first e)) e
            | not (inferred hint) =
                let actual = inferReturn (beforeWrite env changes (first e)) hint e
                in if inferred expected || assignable env.defs actual.ty hint then actual
                   else check (beforeWrite env changes (first e)) Assignment (first e) expected e
            | otherwise = check (beforeWrite env changes (first e)) Assignment (first e) expected e
          results = map item values
          elementOf e r
            | Scope.fixedArgument env e = r.ty
            | TLiteral _ _ <- r.ty, not (inferred hint), not (assignable env.defs (widen r.ty) hint) = r.ty
            | otherwise = widen r.ty
          element
            | inferred expected || tupleHint expected || allSpread || not (inferred hint) = union (A.zipWith elementOf values results)
            | Argument <- use, TFunction _ _ _ <- resolve env.defs expected = union (map _.ty results)
            | A.length candidates > 1 = union (map _.ty results)
            | otherwise = expected
          -- A non-tuple spread makes the remaining positions variable.
          -- TypeScript falls back to the suffix element type when reporting
          -- a failed positional check, and to the array for pure spreads.
          errors = case A.findIndex dynamic values of
            Just i | not allSpread && not (inferred expected) ->
              let suffix = union (map (widen <<< _.ty) (A.drop i results))
                  issues j r = case A.index values j of
                    Just e | j >= i && A.null r.errors -> mismatch env.defs Assignment (first e) suffix expected
                    _ -> r.errors
              in A.concat (A.mapWithIndex issues results)
            _ -> A.concatMap _.errors results
      in if inferred expected && reductionOverflow env.defs element then
           { ty: TAny, errors: A.snoc errors (diagnostic start 2590 "Expression produces a union type that is too complex to represent.") }
         else finish { ty: TArray element, errors }
    Arrow start names ps result spec body -> functionValue false env Nothing use at target start names ps result spec body
    _ ->
      let raw = expression env target expr
          value = case raw.ty of
            TPredicate _ _ _ _ _ -> raw { ty = returnValue raw.ty }
            _ -> raw
      in if inferred target || tupleHint target || arrayHint target then value else
           value { errors = value.errors <> checkedMismatch value.ty }

logicalAssignment :: String -> Boolean
logicalAssignment op = op == "&&=" || op == "||=" || op == "??="

functionValue :: Boolean -> Context -> Maybe Recursion.Cycle -> Use -> Int -> Type -> Int -> Array TypeParam -> Array Param ->
  Type -> ReturnSpec -> Array Stmt -> Typed
functionValue immediate env = functionValueWith Nothing immediate env

-- The receiver of a property write is a fallback for a function
-- expression. Explicit and contextual this parameters take precedence.
functionValueWith :: Maybe Type -> Boolean -> Context -> Maybe Recursion.Cycle -> Use -> Int -> Type -> Int ->
  Array TypeParam -> Array Param -> Type -> ReturnSpec -> Array Stmt -> Typed
functionValueWith assigned immediate env active use at target start names ps result spec body =
  let callback = case resolve env.defs target of
        TObject fs | A.any isCall fs -> overloadContext (map _.ty (A.filter isCall fs))
        TUnion choices -> combine false (A.mapMaybe callable choices)
        TIntersection parts -> overloadContext (A.mapMaybe callable parts)
        t -> t
      -- A union provides context only for matching parameter lists.
      -- A function implementing an intersection must accept the argument
      -- types of each signature. Its result is checked against all of them.
      -- A short overload cannot provide types to a callback requiring
      -- more inputs. Applicability still checks the complete target.
      overloadContext signatures =
        let accepts (TFunction _ args _) = required (runtimeParameters ps) <= A.length (runtimeParameters args) || A.any _.rest args
            accepts _ = false
        in combine true (A.filter accepts signatures)
      combine _ [fn] = fn
      combine overload signatures = case A.uncons signatures of
        Just { head: TFunction [] params ret, tail } ->
          let sameResult (TFunction [] _ t) = sameType ret t
              sameResult _ = false
              compatible p q = p.rest == q.rest && (p.name == "this") == (q.name == "this") &&
                (overload || p.optional == q.optional && sameType p.ty q.ty)
              fits (TFunction [] args _) = (overload || A.length params == A.length args) &&
                A.all identity (A.zipWith compatible params args)
              fits _ = false
              merge a b = a { ty = union [a.ty, b.ty], optional = a.optional || b.optional }
              add args (TFunction _ qs _) = A.zipWith merge args qs <>
                (if A.length args > A.length qs then A.drop (A.length qs) args else A.drop (A.length args) qs)
              add args _ = args
              objectResult (TFunction [] _ t) | TObject _ <- resolve env.defs t = Just t
              objectResult _ = Nothing
              output
                | not overload = TInfer
                | A.all sameResult tail = ret
                | objects <- A.mapMaybe objectResult signatures, A.length objects == A.length signatures =
                    TIntersection objects
                | otherwise = TInfer
          in if A.all fits tail then TFunction [] (foldl add params tail) output else target
        _ -> target
      callable t = case resolve env.defs t of
        fn@(TFunction _ _ _) -> Just fn
        TObject fs -> case A.filter isCall fs of
          [] -> Nothing
          [f] -> Just f.ty
          _ -> Just t
        _ -> Nothing
      context = case callback of
        _ | spec.async || spec.generator || not spec.concise || at == 0 -> result
        TFunction _ _ (TUnion ts) | A.any inferred ts -> result
        TFunction _ _ TVoid -> result
        TFunction _ _ TUnknown -> result
        TFunction _ _ TAny -> result
        TFunction _ _ (TPredicate _ _ _ _ _) -> result
        TFunction _ _ t | [Return _ (ObjectLit _ _)] <- body, openResult t -> result
        TFunction _ _ t | inferred result && A.any (\p -> inferred p.ty) ps -> t
        _ -> result
      outer = if immediate then env else Scope.closureScope env start
      cycle = case active of
        Just _ -> active
        _ -> Recursion.enter spec.self Nothing
      raw = signature assigned use outer cycle (if spec.concise || at == 0 then start else at)
                  spec names ps context body callback
      -- A returned closure can outlive the local value namespace.
      -- Capture queries before an outer signature substitutes its own
      -- (possibly wider) parameter types.
      lookup n = case Map.lookup n outer.values of
        Just b | b.fn > 0 && not (inferred b.ty) -> Just b.ty
        _ -> Nothing
      checked = if Set.isEmpty env.queries || env.fn == 0 then raw else raw { ty = captureQueries lookup raw.ty }
      position = case use, spec.self of
        Argument, Just id -> id.at
        _, _ -> at
      compareUsing kind pos =
        let comparable = case checked.ty of
              TFunction ns params ret -> TFunction ns (expandRest env.defs params) ret
              t -> t
        in checked { errors = checked.errors <> mismatch env.defs kind pos comparable target }
      compareAt = compareUsing use
  in case callback of
    _ | at == 0 || inferred target || tupleHint target || arrayHint target -> checked
    TFunction _ contextualParams _ | spec.async && spec.concise && inferred result && A.null checked.errors && required ps <= A.length contextualParams ->
      case body of
        [Return ret _] -> compareUsing Assignment ret
        _ -> compareAt position
    TFunction _ params _ | required ps > A.length params -> compareAt position
    _ | A.null checked.errors || not spec.concise && inferred result -> compareAt position
    _ -> checked

logical :: String -> Boolean
logical op = op == "&&" || op == "||" || op == "??"

type Guard = { body :: Array Stmt, statement :: Boolean }

guardValue :: Context -> Int -> Expr -> Array Stmt -> Boolean -> Typed
guardValue env at condition body statement =
  let value = case condition of
        Binary start rightAt op a b | logical op -> shortCircuit env TInfer (Just {body, statement}) start rightAt op a b
        _ -> Conditions.known env condition body (testValue env condition)
  in Conditions.test env at condition value

-- Pass the guarded body down the logical chain. Evaluate each operand
-- once, in the flow environment that can actually reach it.
shortCircuit :: Context -> Type -> Maybe Guard -> Int -> Int -> String -> Expr -> Expr -> Typed
shortCircuit env context guard at rightAt op a b =
  let operand scope target body value = case value of
        Binary start pos inner x y | logical inner -> shortCircuit scope target body start pos inner x y
        _ ->
          let typed = case value of
                ObjectLit _ _ | not (inferred target) -> check scope Assignment (first value) target value
                _ -> infer scope value
          in case body of
            Just g -> Conditions.known scope value g.body typed
            _ -> typed
      guarded = if op /= "&&" then guard else
        let outer = case guard of
              Just g | g.statement -> g.body
              _ -> []
            body = case b of
              Identifier _ _ -> outer
              _ -> A.cons (Expression b) outer
        in Just { body, statement: true }
      initial = operand env (if op == "&&" then TInfer else context) guarded a
      left = if op == "??" then Conditions.coalescing env rightAt a initial else Conditions.test env at a initial
      afterLeft = invalidateReads (fromMaybe env (conditionalWrites env a)) a
      next = case a of
        _ | op == "??" -> afterLeft
        Literal _ _ TBoolean -> branchResult at initial afterLeft a (op == "&&")
        Binary _ _ "=" _ _ -> narrowResult initial afterLeft a (op == "&&")
        _ -> narrow afterLeft a (op == "&&")
      reach = Ops.reaches env.defs op left.ty
      -- A repeated identifier in an unreachable fallback has already
      -- been tested and is narrowed to never on this branch.
      fallback = if op == "||" && not reach && sameReference a b then Nothing else guard
      -- The result of a fallback callback can differ from the left-hand
      -- side. Only its arguments receive context from that side.
      parametersOnly ty = case resolve env.defs ty of
        TFunction ns ps _ -> TFunction ns ps TInfer
        other -> other
      inputHint ty = case resolve env.defs ty of
        TUnion members -> TUnion (map parametersOnly members)
        other -> parametersOnly other
      right = case b of
        Arrow start ns ps ret spec body | op /= "&&" && inferred context ->
          functionValue false next Nothing Assignment 0 (inputHint left.ty) start ns ps ret spec body
        _ -> operand next (if reach then context else TInfer) fallback b
      result = Optional.binary env at rightAt op a left b right
  -- In an OR chain the whole result can be a known callable, promise
  -- or enum member even when the first operand by itself is optional.
  in case a, guard of
    Binary _ _ inner _ _, _ | logical inner -> result
    _, Just g | op /= "&&", reach -> Conditions.known env a g.body result
    _, _ -> result

writeBinding :: Context -> String -> Int -> String -> Typed
writeBinding env op at name =
  let result = writeName env op at name
      inClass = env.className /= ""
      reason = if inClass then "Class definitions are automatically in strict mode."
               else "Modules are automatically in strict mode."
  in if name /= "eval" && name /= "arguments" then result else
       result { errors = A.cons (diagnostic at (if inClass then 1210 else 1215) ("Invalid use of '" <> name <> "'. " <> reason)) result.errors }

writeName :: Context -> String -> Int -> String -> Typed
writeName env op at name =
  let update = isUpdate op
  in case Map.lookup name env.values of
    Just binding ->
      let forbid code reason =
            { ty: TAny, errors: A.snoc (accessErrors env at name binding false)
              (diagnostic at code ("Cannot assign to '" <> name <> "' because it is " <> reason <> ".")) }
      in case binding.storage of
        kind | Scope.isEnum kind -> forbid 2628 "an enum"
        kind | kind == "const" || kind == "ambient" -> forbid 2588 "a constant"
        kind | kind == "class" || kind == "ambient-class" -> forbid 2629 "a class"
        kind | kind == "ambient-fn" || kind == "function" -> forbid 2630 "a function"
        "umd" ->
          let denied = forbid 2632 "an import"
          in denied { errors = A.cons (umdAccess at name) denied.errors }
        "import" -> forbid 2632 "an import"
        "namespace" -> forbid 2631 "a namespace"
        _ -> { ty: if update then binding.ty else binding.declared
             , errors: accessErrors env at name binding (op /= "=") }
    Nothing | name == "eval" -> invalid (diagnostic at 2630 "Cannot assign to 'eval' because it is a function.")
    Nothing | Map.member ("@namespace#" <> name) env.defs -> readValue env at name
    Nothing -> invalid (Scope.missingValue env at name)

-- Keep assignment targets consistent between updates, ordinary writes
-- and for-in/of heads. The read-only index option applies only to reads.
type Access = { read :: Type, target :: Typed, receiver :: Type }

property :: Context -> String -> Boolean -> Int -> Expr -> String -> Access
property env op strict at obj@(Binary _ _ "," _ _) name =
  let prefix = commaPrefix (startFlow env []) obj
      result = property prefix.env op strict at (lastOperand obj) name
      target = result.target
  in result { target = target { errors = prefix.errors <> target.errors } }
property env op strict at obj name =
  let value = case name of
        "length" | Just array <- Evolving.receiver env obj -> array
        _ -> Optional.receiver env false obj (infer env obj)
      result = Ops.memberFor (op /= "") env strict at obj value.ty name
      -- A setter-only private slot is a valid assignment destination.
      -- Reading it, including as the receiver of a nested write, is not.
      checked
        | CU.take 1 name == "#", op /= "=", A.null result.errors
        , Just slot <- A.find (\s -> s.name == name) env.privateNames, slot.setter =
            invalid (diagnostic (first obj) 2806 "Private accessor was defined without a getter.")
        | op == "" = Scope.guarded env (Member at obj name) result
        | CU.take 1 name == "#" = Ops.privateWrite env obj at name result
        | otherwise = Assertion.writable env (Just name) obj (first obj) at value.ty (TLiteral (show name) TString) result
  in { read: (Scope.guarded env (Member at obj name) result).ty, target: checked { errors = value.errors <> checked.errors }, receiver: value.ty }

indexed :: Context -> Boolean -> Boolean -> Int -> Expr -> Expr -> Access
indexed env writes strict start obj@(Binary _ _ "," _ _) key =
  let prefix = commaPrefix (startFlow env []) obj
      result = indexed prefix.env writes strict start (lastOperand obj) key
      target = result.target
  in result { target = target { errors = prefix.errors <> target.errors } }
indexed env writes strict start obj key =
  let value = Optional.receiver env false obj (infer env obj)
      index = infer env key
      result = case obj of
        Identifier _ _ | not writes, Just ty <- Evolving.slot env obj key index.ty -> ok ty
        _ | Just ty <- Scope.indexedDomain env value.ty index.ty -> ok ty
        _ -> Ops.index env strict start obj key value.ty index.ty
      checked = if writes then Assertion.writable env Nothing obj start (first key) value.ty index.ty result
                else Scope.guarded env (Index start obj key) result
  in { read: (Scope.guarded env (Index start obj key) result).ty, target: checked { errors = value.errors <> index.errors <> checked.errors }, receiver: value.ty }

-- A compound operation consumes the getter's type and assigns the result
-- to the setter. Evaluate the receiver and any index expression only once.
writeTarget :: Context -> String -> Expr -> Access
writeTarget env op lhs = writeTargetAt env op (first lhs) lhs

-- A parenthesized assignment starts at its opening parenthesis.
-- Keep inner reads, writes and binding errors at their own positions.
writeTargetAt :: Context -> String -> Int -> Expr -> Access
writeTargetAt env op start lhs =
  let update = op == "++" || op == "--"
      plain target = { read: target.ty, target, receiver: TVoid }
  in case lhs of
      Identifier at "new.target" ->
        let read = infer env lhs
            error = diagnostic at 2364 "The left-hand side of an assignment expression must be a variable or a property access."
        in plain (if update then read else { ty: TAny, errors: A.cons error read.errors })
      Identifier at name -> plain (writeBinding env op at name)
      Chain _ grouped body -> plain (Optional.write env op (Chain start grouped body) (infer env lhs))
      Member at obj name -> property env op (update && env.noUncheckedIndexedAccess) at obj name
      Index pos obj key -> indexed env true (update && env.noUncheckedIndexedAccess) pos obj key
      Literal at _ TUndefined | not (Map.member "undefined" env.values) ->
        plain (invalid (diagnostic at 2539 "Cannot assign to 'undefined' because it is not a variable."))
      Unary _ "nonNull" child ->
        let access = writeTargetAt env op start child
        in access { read = Ops.unary env.defs "nonNull" access.read }
      -- The outer assertion supplies the write type. Reading it also
      -- validates the operand and catches uninitialized variables.
      _ ->
        let read = infer env lhs
            error = diagnostic start 2364 "The left-hand side of an assignment expression must be a variable or a property access."
        in case Iteration.reference lhs of
          Chain _ grouped body -> plain (Optional.write env op (Chain start grouped body) read)
          Member _ _ _ -> plain read
          Index _ _ _ -> plain read
          Identifier _ name | name /= "this" && name /= "super" && name /= "new.target" -> plain read
          _ | update -> plain read
          _ -> plain { ty: TAny, errors: A.cons error read.errors }

assignmentValue :: Context -> Int -> Type -> Type -> Expr -> Typed
assignmentValue env at target receiver value = case receiver, value of
  TVoid, _ -> check env Assignment at target value
  _, Arrow start ns ps result spec body | spec.dynamicThis ->
    functionValueWith (Just (widen receiver)) false env Nothing Assignment at target start ns ps result spec body
  _, _ -> check env Assignment at target value

assignmentPattern :: Expr -> Boolean
assignmentPattern (ObjectLit _ _) = true
assignmentPattern (ArrayLit _ _) = true
assignmentPattern _ = false

writable :: Context -> String -> Expr -> Typed
writable env op lhs = (writeTarget env op lhs).target

dynamicImport :: Context -> Array Expr -> Typed
dynamicImport env args =
  let result = case A.head args of
        Just (Literal pos text TString) ->
          let root = "import(" <> show (unquote text) <> ")"
          in case Map.lookup (queryKey root) env.defs of
            Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) -> TAny
            Just _ -> TQuery pos root []
            Nothing -> TAny
        _ -> TAny
      validate i value =
        let item = infer env value
            pos = first value
            label = describeType item.ty
            options = Library.reference "ImportCallOptions"
        in item.errors <> case i of
          0 | not (assignable env.defs item.ty TString) ->
            [diagnostic pos 7036 ("Dynamic import's specifier must be of type 'string', but here has type '" <> label <> "'.")]
          1 ->
            let nullable = TUnion [options, TUndefined]
                target = case resolve env.defs item.ty of
                  TNull -> nullable
                  TUndefined -> nullable
                  TUnion _ -> nullable
                  _ -> options
                extra p = not (isSpread p.value) && case fieldsOf env.defs options >>= ObjectKeys.expected env.defs p of
                  Just _ -> false
                  Nothing -> true
                unknown = case value of
                  ObjectLit _ ps -> A.find extra ps
                  _ -> Nothing
            in case unknown of
              Just p -> [diagnostic p.at 2353 ("Object literal may only specify known properties, and '" <> ObjectKeys.label p <> "' does not exist in type 'ImportCallOptions'.")]
              Nothing -> mismatch env.defs Assignment pos item.ty target
          _ -> []
  in { ty: Async.promise result, errors: A.concat (A.mapWithIndex validate args) }

expression :: Context -> Type -> Expr -> Typed
expression env context expr = expressionWith Nothing env context expr

-- Only the outer call of an inferred initializer produces this binding.
-- Nested calls do not inherit its return-type dependency.
expressionWith :: Maybe Recursion.Name -> Context -> Type -> Expr -> Typed
expressionWith owner env context expr =
  let with errors result = result { errors = errors <> result.errors }
      eval = infer env
  in case expr of
    Chain _ _ value -> case Evolving.direct env value of
      Just direct -> eval direct
      Nothing -> Optional.chain check env value
    Optional owner -> eval owner
    Spread _ operand ->
      let value = eval operand
      in with value.errors (iterable env (first operand) value.ty)
    Missing _ -> ok TUndefined
    TemplateObject _ -> ok (Library.reference "TemplateStringsArray")
    Template _ template -> Interpolation.evaluate env eval (Interpolation.contextual env.defs context) template
    Literal at "undefined" TUndefined | Map.member "undefined" env.values -> readValue env at "undefined"
    Literal _ value ty -> case ty of
      TString -> ok (TLiteral value ty)
      TBoolean -> ok (TLiteral value ty)
      TNumber -> ok (TLiteral value ty)
      TBigInt -> ok (TLiteral value ty)
      _ -> ok ty
    Identifier _ "#invalidImport" -> ok TAny
    Identifier _ "import.meta" -> ok (Library.reference "ImportMeta")
    Identifier at name -> readValue env at name
    Member at obj name -> (property env "" env.noUncheckedIndexedAccess at obj name).target
    Index start obj key -> (indexed env false env.noUncheckedIndexedAccess start obj key).target
    ClassExpr _ cls ->
      let result = classExpression check staticBlock { target: context, evaluate: assertionValue } env cls
      in with (parameterErrors env.defs cls.params) result
    New at callee types args ->
      let raw = eval callee
          literal name = invalid (diagnostic (first callee) 18050 ("The value '" <> name <> "' cannot be used here."))
          fn = case callee, raw.ty of
            Literal _ _ TNull, _ -> literal "null"
            Literal _ _ TUndefined, _ -> literal "undefined"
            Identifier _ "undefined", TUndefined | not (Map.member "undefined" env.values) -> literal "undefined"
            _, _ -> Optional.requiredValue env false callee raw
          changes = readChanges env first invalidateReads args
          arg target e = check (beforeWrite env changes (first e)) Argument (first e) target e
          targetType = case fn.ty of
            TNever | not (A.null fn.errors) -> TInfer
            _ | not (A.null fn.errors) && isAny fn.ty -> TInfer
            _ -> fn.ty
      in with fn.errors (construct env arg at context targetType types args)
    Call _ (Identifier _ "import") _ args -> dynamicImport env args
    Call at callee types args ->
      let ordinary calleeValue = case calleeValue of
            -- An immediately invoked expression obtains unannotated
            -- parameter types from the supplied arguments. Missing
            -- parameters receive undefined, including in destructuring.
            Arrow start ns ps result spec body | A.any (inferred <<< _.ty) ps && not (A.any isSpread args) ->
              let offset = A.length ps - A.length (runtimeParameters ps)
                  actual argExpr = widen (eval argExpr).ty
                  inferArg i p
                    | i < offset || not (inferred p.ty) = p
                    | p.rest = p { ty = syntheticTuple false (map actual (A.drop (i - offset) args)) }
                    | otherwise = case A.index args (i - offset) of
                        Just supplied -> p { ty = actual supplied }
                        Nothing | Defaults.defaulted p -> p
                        _ -> p { ty = TUndefined, optional = true }
                  inferredParams = A.mapWithIndex inferArg ps
                  hint = if inferred context then TInfer else TFunction ns inferredParams context
              in functionValue (not spec.generator) env Nothing Assignment 0 hint start ns inferredParams result spec body
            Arrow start ns ps _ spec _ | spec.generator && not (inferred context) ->
              check env Assignment start (TFunction ns ps context) callee
            Arrow start ns ps result spec body ->
              let hint = if inferred context then TInfer else TFunction ns ps context
              in functionValue (not spec.generator) env Nothing Assignment 0 hint start ns ps result spec body
            Identifier pos "super" | env.fn /= env.constructorFn ->
              invalid (diagnostic pos 2337 "Super calls are not permitted outside constructors or in nested functions inside constructors.")
            Identifier pos "super" -> case env.superCall of
              TInfer -> invalid (diagnostic pos 2335 "'super' can only be referenced in a derived class.")
              TNull -> invalid (diagnostic pos 17005 "A constructor cannot contain a 'super' call when its class extends 'null'.")
              signatureType -> ok signatureType
            Identifier pos "await" | not env.async && env.fn /= 0 && not (Map.member "await" env.values) ->
              invalid (diagnostic pos 2311 "Cannot find name 'await'. Did you mean to write this in an async function?")
            _ | Just (TemplateObject _) <- A.head args -> eval calleeValue
            _ -> Optional.receiver env true calleeValue (eval calleeValue)
          -- Carry a member's receiver into the call. Rechecking its
          -- expression here would revisit every earlier call in a chain.
          targetOf part = case part of
            Member pos obj name | Just array <- Evolving.append env part ->
              let method = with array.errors (Ops.member env false pos obj array.ty name)
              in { receiver: array.ty, read: method.ty, target: method }
            Member pos obj name -> property env "" env.noUncheckedIndexedAccess pos obj name
            Index pos obj key -> indexed env false env.noUncheckedIndexedAccess pos obj key
            Unary _ "nonNull" child ->
              let access = targetOf child
              in access { target = access.target { ty = Ops.unary env.defs "nonNull" access.target.ty } }
            _ ->
              let method = ordinary part
              in { receiver: TVoid, read: method.ty, target: method }
          access = targetOf callee
          raw = case A.head args of
            Just (TemplateObject _) -> access.target
            _ -> Optional.callTarget env at callee access.target
          -- A narrowed type parameter retains its identity in values.
          -- A direct call can also inherit signatures from an object
          -- constraint, including overloads and callable intersections.
          fn = case raw.ty of
            TNamed _ name [] | Just (Parameter _) <- Map.lookup name env.defs
              , bound <- apparent env.defs raw.ty
              , not (A.null (callSignatures env.defs bound)) -> raw { ty = bound }
            _ -> raw
          -- Project an array's tuple context through a generic callback
          -- returning its element type (for instance Array.map).
          changes = readChanges env first invalidateReads args
          arg target e = case context, fn.ty, target of
            TReadonlyArray item, TFunction [v] _ (TArray (TNamed _ n [])), TFunction ns ps TInfer
              | tupleHint item && n == v.name -> check (beforeWrite env changes (first e)) Argument (first e) (TFunction ns ps item) e
            _, _, _ | Just variable <- owner, Arrow start ns ps result spec body <- e, inferred result
              , Just cycle <- Recursion.argument variable fn.ty types args start spec ->
                functionValue false (beforeWrite env changes start) (Just cycle) Argument (first e) target start ns ps result spec body
            _, _, _ -> check (beforeWrite env changes (first e)) Argument (first e) target e
      in with fn.errors (invoke context env arg at callee access.receiver fn types args)
    Unary at op operand | op == "yield" || op == "yield*" ->
      (Generators.suspend check env context false at op operand).value
    Unary at "delete" operand -> Optional.remove check env at operand
    Unary at "await" operand ->
      let value = eval operand
          scope = if env.async || env.fn == 0 then []
                  else [diagnostic at 1308 "'await' expressions are only allowed within async functions and at the top levels of modules."]
      in with (scope <> value.errors) (Async.unwrap (resolve env.defs) union at 1320 value.ty)
    Unary at op operand | isUpdate op ->
      let prefix = op == "++" || op == "--"
          start = if prefix then at + 1 else at
          operation = if op == "post++" then "++" else if op == "post--" then "--" else op
          access = case operand of
            Identifier _ "this" | not (Map.member "this" env.values) ->
              { read: TAny, receiver: TVoid, target: invalid (diagnostic start 2532 "Object is possibly 'undefined'.") }
            _ -> writeTarget env operation operand
          -- A forbidden write to a named property already supplies the
          -- diagnostic. Other expressions still need to be read and typed.
          read = if A.any (\d -> d.code == 2540) access.target.errors then TAny else access.read
          value = Optional.numeric env start operand { ty: read, errors: access.target.errors }
          reference = case _ of
            Identifier _ name -> name /= "this" && name /= "super" && name /= "new.target"
            Literal _ _ TUndefined -> true
            Member _ _ _ -> true
            Index _ _ _ -> true
            Chain _ _ inner -> reference inner
            Cast _ inner _ -> reference inner
            Satisfies _ inner _ -> reference inner
            Unary _ "nonNull" inner -> reference inner
            _ -> false
          errors
            | not (assignable env.defs value.ty (TUnion [TNumber, TBigInt])) =
                [diagnostic start 2356 "An arithmetic operand must be of type 'any', 'number', 'bigint' or an enum type."]
            | not (reference operand) =
                [diagnostic start 2357 "The operand of an increment or decrement operator must be a variable or a property access."]
            | otherwise = []
      in { ty: Ops.unary env.defs op value.ty, errors: value.errors <> errors }
    Unary at op operand ->
      let value
            -- The assertion removes nullish results after generic inference.
            -- It does not impose a non-null input on the call itself.
            | op == "nonNull", Call _ _ _ _ <- operand = expressionWith owner env context operand
            | op == "!" = Conditions.test env (at + 1) operand (eval operand)
            | op == "+" || op == "-" || op == "~" = Optional.numeric env (at + 1) operand (eval operand)
            | otherwise = eval operand
          issues = if op == "+" && Ops.includesBigInt env.defs value.ty then
              [diagnostic (at + 1) 2736 ("Operator '+' cannot be applied to type '" <> describeType (widen value.ty) <> "'.")]
            else if A.elem op ["+", "-", "~"] && includesSymbol env.defs value.ty then
              [diagnostic (at + 1) 2469 ("The '" <> op <> "' operator cannot be applied to type 'symbol'.")]
            else []
          -- Only a sign directly before a numeric literal preserves its
          -- singleton type. Parentheses and variable reads widen it.
          ty = case op, operand of
            "+", Literal pos raw TNumber | pos == at + 1 -> TLiteral raw TNumber
            "-", Literal pos raw TNumber | pos == at + 1 -> TLiteral ("-" <> raw) TNumber
            "-", Literal pos raw TBigInt | pos == at + 1 -> TLiteral (if raw == "0n" then raw else "-" <> raw) TBigInt
            _, _ -> Ops.unary env.defs op value.ty
      in { ty, errors: value.errors <> issues }
    Binary _ _ "=" lhs rhs | assignmentPattern lhs ->
      (assignment check (\ctx -> writable ctx "=") env lhs rhs).result
    Binary at _ "=" lhs rhs ->
      let access = case lhs of
            Index _ obj key | Just array <- Evolving.receiver env obj, index <- eval key
                            , assignable env.defs index.ty TNumber ->
                { receiver: array.ty, read: TUnknown, target: { ty: TUnknown, errors: array.errors <> index.errors } }
            _ -> writeTargetAt env "=" at lhs
          left = access.target
          -- Arithmetic and shifts produce a primitive result. TypeScript
          -- checks such a write to a variable against its base type, even
          -- if the right operand does not read that variable. Properties
          -- and ordinary assignments keep their declared write type.
          destination = case lhs, rhs of
            Identifier _ _, Binary _ _ op _ _
              | A.elem op ["+", "-", "*", "/", "%", "**", "<<", ">>", ">>>"] ->
                case resolve env.defs left.ty of
                  TUnion choices -> union (map widen choices)
                  t@(TLiteral _ _) -> widen t
                  t@(TEnumMember _ _ _ _) -> widen t
                  _ -> left.ty
            _, _ -> left.ty
          result = assignmentValue env at destination access.receiver rhs
          -- A relation overflow is attached to the expression as well
          -- as the target of an assignment. The CLI reports both starts.
          overflow = map (\d -> d { site = first rhs })
            (A.filter (\d -> d.code == 2859 && d.at == at) result.errors)
      in with (left.errors <> overflow) result
    Binary at rightAt op a b | logicalAssignment op ->
      let operator = CU.dropRight 1 op
          access = writeTarget env "=" a
          dest = access.target
          left = case a of
            Identifier pos name | Just binding <- Map.lookup name env.values ->
              let errors = if op == "&&=" && A.null dest.errors then accessErrors env pos name binding true else dest.errors
              in { ty: binding.ty, errors }
            _ -> dest { ty = access.read }
          scope = if op == "??=" then env else narrow env a (op == "&&=")
          right = assignmentValue scope (first a) dest.ty access.receiver b
      in Optional.binary env at rightAt operator a left b right
    Binary at rightAt op a b | A.elem op ["+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^=", "<<=", ">>=", ">>>="] ->
      let access = writeTarget env op a
          right = eval b
      in Optional.compound env access.target.ty at rightAt op a { ty: access.read, errors: access.target.errors } b right
    Binary at rightAt "," a b ->
      let left = commaLeft (startFlow env []) at rightAt a
      in with left.errors (infer left.env b)
    Binary at rightAt op a b | logical op -> shortCircuit env context Nothing at rightAt op a b
    Binary at rightAt op a b ->
      with (Conditions.comparison env at op a b) (Optional.binary env at rightAt op a (eval a) b (eval b))
    Conditional at condition yes no ->
      let test = guardValue env at condition [Expression yes] false
          a = infer (branchResult at test env condition true) yes
          b = infer (branchResult at test env condition false) no
      in { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
    Cast at value (TNamed _ "const" []) -> Assertion.constant env infer at value
    Cast at value ty ->
      let result = assertionValue env ty value
          unrelated = assertionMismatch env.defs at result.ty ty
      in { ty, errors: result.errors <> typeErrors env.defs ty <> unrelated }
    Satisfies at value ty -> with (typeErrors env.defs ty) (check env Satisfaction at ty value)
    ObjectLit _ _ -> eval expr
    ArrayLit _ _ -> eval expr
    Arrow _ _ _ _ _ _ -> eval expr
