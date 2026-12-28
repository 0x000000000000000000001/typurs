module Typurs.Checker (Binding, Pass(..), PendingBody, DeferredBodyResult, signatureNames, defaultName, checker, checkerDeferred, checkModule, scopedModule, namespaceBody, bodyWithGlobals, ImportPrefix, emptyPrefix, preparePrefix, bodyWithTypes, bodyWithTypesDeferred, bodyWithTypesStep) where

import Prelude hiding (bind)
import Typurs.Check.Implicit as Implicit
import Typurs.NamespaceValues as Values
import Data.Array as A
import Data.Set as Set
import Data.String (Pattern(..), contains, split)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Data.Foldable (any, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.List (List(..))
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Typurs.Check.Async as Async
import Typurs.Literal (unquote)
import Typurs.Check.Assertion as Assertion
import Typurs.Check.AccessorCycles as AccessorCycles
import Typurs.Check.Bindings (ambientErrors)
import Typurs.Check.Structural (conditionalTargets, mergeFieldsAll)
import Typurs.Check.Collection as Collection
import Typurs.Check.Calls (callSignatures, expandRest, invoke, literalInputs, thenableArg)
import Typurs.Check.Conditions as Conditions
import Typurs.Check.Library as Library
import Typurs.Check.LoopInference as LoopInference
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Classes (CheckStep(..), mapStep, bindStep, runCheckStepSeq, checkClass, checkClassDeferred, checkClassStep, prepareBase, classExpression, construct)
import Typurs.Check.Defaults as Defaults
import Typurs.Check.Destructure (destructure, destructureWithSource, contextualParameter, assignment, shorthand, related)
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
import Typurs.Check.Relation (Use(..), assertionMismatch, assignable, assignableMember, couldBeCalled, fieldsOf, fieldsOfMember, reductionOverflow, mismatch, failedRelation)
import Typurs.Check.Scope as Scope
import Typurs.Check.Scope (Context, Typed, accessErrors, beforeDeclaration, bind, carryVars, empty, fixedBinding, hoist, invalid, ok, put, readValue)
import Typurs.Check.Validation (ambientReferenceErrors, checkInstantiation, deferredBound, varianceErrors, aliasCycles, declarationParameters, mergedDeclarationParams, validateParameters, parameterErrors, returnErrors, returnErrorsNoSuggest, typeErrors, typeErrorsNoSuggest, hasNamedArityError, hasUnknownNamed)
import Typurs.Check.Spread (iterable, isSpread, objectLiteral, tupleLiteral)
import Typurs.Check.Types
import Typurs.Memo (sameTypeRef)
import Typurs.Pattern (bindings)
import Typurs.References (assignments, plainAssignments, lastWrites, ifBranchLastWrites, namespaceSites, sameReference, laterConstantsIn, forwardReferences, forwardOrder, referencedNames, referencedTop)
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
  , unreachable :: Boolean
  , reportedUnreachable :: Boolean
  , breaks :: Breaks
  , continues :: Breaks
  , writes :: Boolean
  }

type PendingBody = { weight :: Int, run :: Unit -> Array Diagnostic }

type DeferredBodyResult =
  { diagnostics :: Array Diagnostic
  , pending :: Array PendingBody
  , finalize :: Array (Array Diagnostic) -> Array Diagnostic
  , rebase :: Maybe (Definitions -> Array PendingBody)
  , allDeferred :: Boolean
  , bindings :: Array Binding
  , members :: Map.Map String (Array Binding)
  , correlations :: Scope.Correlations
  , bases :: Map.Map Int (Array Binding)
  }

checker :: Boolean -> Set.Set String -> Scope.CheckFlags -> Array Stmt -> Array Diagnostic
checker script queries flags statements =
  let initial = empty { cold = empty.cold { queries = queries, noUncheckedIndexedAccess = flags.noUncheckedIndexedAccess, useUnknownInCatchVariables = flags.useUnknownInCatchVariables, useDefineForClassFields = flags.useDefineForClassFields, experimentalDecorators = flags.experimentalDecorators, allowUnreachableCode = flags.allowUnreachableCode, noUnusedLocals = flags.noUnusedLocals } }
  in ordered (block (rootReceiver script initial) statements).errors

checkerDeferred :: Boolean -> Boolean -> Set.Set String -> Scope.CheckFlags -> Array Stmt -> { diagnostics :: Array Diagnostic, pending :: Array PendingBody, finalize :: Array (Array Diagnostic) -> Array Diagnostic }
checkerDeferred allowDefer script queries flags statements =
  let initial = empty { cold = empty.cold { queries = queries, noUncheckedIndexedAccess = flags.noUncheckedIndexedAccess, useUnknownInCatchVariables = flags.useUnknownInCatchVariables, useDefineForClassFields = flags.useDefineForClassFields, experimentalDecorators = flags.experimentalDecorators, allowUnreachableCode = flags.allowUnreachableCode, noUnusedLocals = flags.noUnusedLocals } }
      res = blockDeferred allowDefer (rootReceiver script initial) statements
  in if A.null res.pending then { diagnostics: ordered res.flow.errors, pending: [], finalize: \_ -> ordered res.flow.errors }
     else { diagnostics: [], pending: res.pending, finalize: res.finalize }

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

data Pass = Forward | ForwardValues | Declarations | Check

checkModule :: Definitions -> Set.Set String -> Scope.CheckFlags -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
checkModule = scopedModule Check Map.empty

-- A declaration pass supplies forward references for ambient namespaces.
-- Reuse the ordinary checker for the final pass, including overloads and
-- class/interface merging. Namespace values augment, never replace, calls.
scopedModule :: Pass -> Map.Map String (Array Field) -> Definitions -> Set.Set String -> Scope.CheckFlags -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
scopedModule pass namespaces shared queries flags imports body =
  let spaces = map (\fields -> { fields, active: not (A.null fields) }) namespaces
      result = namespaceBody Nothing pass spaces shared queries flags imports body
  in { bindings: result.bindings, diagnostics: result.diagnostics }

-- Each namespace block forms a new lexical scope. Outer names remain
-- available with their original assignment rules and may be shadowed.
namespaceBody :: Maybe (Map.Map String String) -> Pass -> Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Scope.CheckFlags -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding, members :: Map.Map String (Array Binding), correlations :: Scope.Correlations, bases :: Map.Map Int (Array Binding) }
namespaceBody = bodyWithGlobals { kinds: Map.empty, hasRuntimeClass: false, correlations: Map.empty, seed: Nothing } Map.empty Map.empty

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
signatureBindings :: Boolean -> Set.Set String -> Array Stmt -> Array Binding
signatureBindings skipInstance queries = A.concatMap expose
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
      [ { name: cls.name, ty: if skipInstance && cls.ambient then TInfer else Shape.instanceType Map.empty cls TInfer, typeOnly: true, origin: FixedLiteral, isInterface: false, params: cls.params }
      , value cls.name (Shape.classValue cls TInfer) ]
    _ -> []

type BodyBinder = Scope.Globals -> Definitions -> Map.Map String Type -> Maybe (Map.Map String String) -> Pass ->
  Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Scope.CheckFlags -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding, members :: Map.Map String (Array Binding), correlations :: Scope.Correlations, bases :: Map.Map Int (Array Binding) }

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
bodyWithTypes script prefix globals interfaces signatures outer pass namespaces shared queries flags imports statements =
  let res = bodyWithTypesDeferred false script prefix globals interfaces signatures outer pass namespaces shared queries flags imports statements
  in { diagnostics: res.diagnostics, bindings: res.bindings, members: res.members, correlations: res.correlations, bases: res.bases }

bodyWithTypesDeferred :: Boolean -> Boolean -> ImportPrefix -> Scope.Globals -> Definitions -> Map.Map String Type -> Maybe (Map.Map String String) -> Pass ->
  Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Scope.CheckFlags -> Array Binding -> Array Stmt -> DeferredBodyResult
bodyWithTypesDeferred allowDefer script prefix globals interfaces signatures outer pass namespaces shared queries flags imports statements =
  runCheckStepSeq (bodyWithTypesStep false false allowDefer false script prefix globals interfaces signatures outer pass namespaces shared queries flags imports statements)

bodyWithTypesStep :: Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> ImportPrefix -> Scope.Globals -> Definitions -> Map.Map String Type -> Maybe (Map.Map String String) -> Pass ->
  Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Scope.CheckFlags -> Array Binding -> Array Stmt -> CheckStep DeferredBodyResult
bodyWithTypesStep provisional useFork allowDefer deferSink script prefix globals interfaces signatures outer pass namespaces shared queries flags imports statements =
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
        let skipInst = case pass of
              ForwardValues -> true
              _ -> false
        in CheckDone { diagnostics: [], pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false, bindings: signatureBindings skipInst queries statements, members: Map.empty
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
            Check, _ -> prefix
            _, Just _ -> emptyPrefix shared
            _, Nothing -> prefix
          inputs = case pass of
            Check -> if seed.count == 0 then imports else seed.rest <> A.drop seed.count imports
            _ -> declarationInputs isolated queries namespaces statements
              (if seed.count == 0 then imports else seed.rest <> A.drop seed.count imports)
      in scopedBindingsStep provisional useFork allowDefer deferSink script seed.types globals interfaces signatures outer pass namespaces shared queries flags inputs statements

scopedBindingsStep :: Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Definitions -> Scope.Globals -> Definitions -> Map.Map String Type -> Maybe (Map.Map String String) -> Pass ->
  Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Scope.CheckFlags -> Array Binding -> Array Stmt -> CheckStep DeferredBodyResult
scopedBindingsStep provisional useFork allowDefer deferSink script initialDefs globals interfaces signatures outer pass namespaces shared queries flags inputs statements =
  let level = case outer of
        Just _ -> -1
        Nothing -> 0
      baseEnv = empty { level = level, defs = initialDefs, cold = empty.cold { globalCorrelations = globals.correlations, queries = queries, suppressSuggestions = provisional, noUncheckedIndexedAccess = flags.noUncheckedIndexedAccess, useUnknownInCatchVariables = flags.useUnknownInCatchVariables, useDefineForClassFields = flags.useDefineForClassFields, experimentalDecorators = flags.experimentalDecorators, allowUnreachableCode = flags.allowUnreachableCode, noUnusedLocals = flags.noUnusedLocals } }
      seededEnv = case outer, globals.seed of
        Nothing, Just s ->
          let vals = if Set.isEmpty queries then s.values else s.queryValues
              defs' = if Set.isEmpty queries then baseEnv.defs
                      else foldl (\d q ->
                        if q == "default" then d
                        else case Map.lookup q vals of
                          Just b -> Map.insert (queryKey q) (AliasBody [] b.ty b.at b.level false) d
                          Nothing -> d) baseEnv.defs queries
          in baseEnv { defs = defs', cold = baseEnv.cold { ambientValues = vals } }
        Just _, Just s ->
          let vals = if Set.isEmpty queries then s.nsValues else s.nsQueryValues
              defs' = if Set.isEmpty queries then baseEnv.defs
                      else foldl (\d q ->
                        if q == "default" then d
                        else case Map.lookup q vals of
                          Just b -> Map.insert (queryKey q) (AliasBody [] b.ty b.at b.level false) d
                          Nothing -> d) baseEnv.defs queries
          in baseEnv { defs = defs', cold = baseEnv.cold { ambientValues = vals } }
        _, _ -> baseEnv
      hasQueries = not (Set.isEmpty queries)
      closeBindingTy ty =
        if not hasQueries then ty else case ty of
          TFunction _ _ _ | hasQueryType ty -> captureQueries (const Nothing) ty
          _ -> ty
      bindingMeta binding = case Map.lookup binding.name globals.kinds of
        Just kind -> { storage: kind, at: 0, lvl: -1 }
        Nothing ->
          let storage = case outer of
                Just kinds -> fromMaybe "outer" (Map.lookup binding.name kinds)
                Nothing -> "import"
              at = if storage == "class" then Scope.classSite binding.ty else 0
          in { storage, at, lvl: level }
      addImpDef defs binding =
        if binding.typeOnly then
          Map.insert binding.name (AliasBody binding.params binding.ty 0 (-1) binding.isInterface) defs
        else if hasQueries && Set.member binding.name queries && binding.name /= "default" then
          let closed = closeBindingTy binding.ty
              meta = bindingMeta binding
              qEntry = AliasBody [] closed meta.at meta.lvl false
              d1 = Map.insert (queryKey binding.name) qEntry defs
          in if meta.storage == "umd" then Map.insert ("@umd#" <> binding.name) qEntry d1 else d1
        else defs
      mkValueBinding binding =
        let closed = closeBindingTy binding.ty
            meta = bindingMeta binding
        in { at: meta.at, ty: closed, declared: closed, repeated: [], storage: meta.storage, explicit: true, origin: binding.origin, arrayState: Scope.Ordinary, assigned: true, level: meta.lvl, fn: 0 }
      addImpVal vals binding =
        if binding.typeOnly || Scope.isSpecialValue binding.name then vals
        else Map.insert binding.name (mkValueBinding binding) vals
      loadedDefs = foldl addImpDef seededEnv.defs inputs
      loadedVals = foldl addImpVal seededEnv.values inputs
      hasSpecialInput = A.any (\b -> not b.typeOnly && Scope.isSpecialValue b.name) inputs
      loadedLocals = if not hasSpecialInput then seededEnv.locals
        else foldl (\locs b -> if not b.typeOnly && Scope.isSpecialValue b.name then Map.insert b.name (mkValueBinding b) locs else locs) seededEnv.locals inputs
      initial = seededEnv { defs = loadedDefs, values = loadedVals, locals = loadedLocals }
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
      skipInst = case pass of
        ForwardValues -> true
        _ -> false
      checkPass = case pass of
        Check -> true
        _ -> false
      lazyHoist = allowDefer && checkPass && not script && Map.isEmpty namespaces && Map.isEmpty signatures && Map.isEmpty interfaces
      hoisted = Scope.hoistWithFlags skipInst lazyHoist (lexical { level = 0, defs = roots }) statements
      namespaceFields name env = case Map.lookup name namespaces of
        Just { fields, active: true } -> case Scope.findValue name env of
          Just old | Nothing <- outer, Map.member ("@namespace#" <> name) shared ->
            let ty = Values.merge old.ty (TObject fields)
            in put env name (old { ty = ty, declared = ty })
          Just old | old.level == env.level ->
            let ty = augment fields old.ty
            in put env name (old { ty = ty, declared = ty })
          _ -> bind env 0 "namespace" name (TObject fields) true
        _ -> env
      augmentedScope = foldl (flip namespaceFields) hoisted.env (Map.keys namespaces)
      scope = Scope.bindAliases checkPass statements { env: augmentedScope, errors: hoisted.errors }
      -- The public binding retains this file's own fragment. Inside a
      -- script, reads use the complete interface assembled across files.
      merged = if Map.isEmpty interfaces then scope.env else
        let local = scope.env
        in local { defs = Map.union interfaces local.defs }
      updateSignature ctx (Tuple name ty) =
        let replace local = case Scope.findValue name initial of
              Just prior | prior.level < 0 && A.elem local.storage ["let", "const", "ambient-let", "ambient"] ->
                prior { ty = ty, declared = ty }
              _ -> local { ty = ty, declared = ty }
        in case Scope.findValue name ctx of
             Just local -> Scope.putValue ctx name (replace local)
             Nothing -> ctx
      start = if Map.isEmpty signatures then merged else
        foldl updateSignature merged (Map.toUnfoldable signatures :: Array (Tuple String Type))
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
          Var _ _ name _ _ | Map.member name signatures, Just prior <- Scope.findValue name start
            , prior.level < 0 -> next { env = put next.env name prior }
          _ -> next
      run = if Map.isEmpty namespaces && Map.isEmpty signatures then statement else step
      -- skipLibCheck still needs overloads, forward class references and
      -- literal value types. Hoisting supplies annotated declarations, so
      -- avoid traversing their constraints just to discard the diagnostics.
      declMaxAt = case pass of
        Declarations | A.any (\s -> case s of
          Class c -> c.ambient && not (inferred c.parent)
          _ -> false) statements ->
          let rec m = case _ of
                Class c -> Map.insertWith max c.name c.at m
                Alias at nm _ _ _ -> Map.insertWith max nm at m
                Function at nm _ _ _ _ _ -> Map.insertWith max nm at m
                Var at _ nm _ _ -> Map.insertWith max nm at m
                _ -> m
          in foldl rec Map.empty statements
        _ -> Map.empty
      hasQueryKey = A.any (\m -> case m.computed of
        TQuery _ _ _ -> true
        _ -> false)
      parentReady rebound cls = case cls.parent of
        TInfer -> true
        TNamed _ pName _ ->
          not (Set.member pName rebound || Map.member pName namespaces || Map.member pName interfaces || Map.member pName signatures)
            && case Map.lookup pName declMaxAt of
                 Nothing -> true
                 Just lastAt -> lastAt < cls.at
        _ -> false
      bindDeclaration acc stmt = case stmt of
        -- An ambient class whose base (if any) was already completely bound
        -- before hoist reached it needs no second `defineClass` pass.
        Class cls | cls.ambient, Nothing <- cls.baseExpression
          , not (Set.member cls.name queries)
          , not (Map.member cls.name signatures || Map.member cls.name interfaces)
          , not (hasQueryKey cls.members)
          , parentReady acc.rebound cls
          , Just valueClass <- Scope.findValue cls.name acc.flow.env
          , valueClass.at == cls.at && valueClass.storage == "ambient-class"
          , Just (AliasBody _ _ site _ false) <- Map.lookup cls.name acc.flow.env.defs
          , site == cls.at ->
            if Map.member cls.name namespaces then
              { flow: acc.flow { env = namespaceFields cls.name acc.flow.env }, rebound: Set.insert cls.name acc.rebound }
            else acc
        Class cls ->
          let bound = case cls.baseExpression of
                Just _ -> (prepareBase check acc.flow.env cls).env
                Nothing -> Scope.defineClass acc.flow.env cls true
          in { flow: acc.flow { env = namespaceFields cls.name bound }, rebound: Set.insert cls.name acc.rebound }
        Var _ _ _ _ (Missing _) -> acc
        Var _ _ _ _ _ -> acc { flow = run acc.flow stmt }
        Destructure _ _ _ _ -> acc { flow = run acc.flow stmt }
        _ -> acc
      checkedStep = case pass of
        Forward -> CheckDone { flow: startFlow start [], pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false }
        ForwardValues -> CheckDone { flow: startFlow start [], pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false }
        Declarations ->
          let fl = (foldl bindDeclaration { flow: startFlow start [], rebound: Set.empty } statements).flow
          in CheckDone { flow: fl, pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false }
        Check ->
          let canDefer = allowDefer && not script && Map.isEmpty signatures && Map.isEmpty interfaces
              skipAux = provisional && canDefer && Map.isEmpty namespaces
              active = if skipAux then start else trackWrites start statements
          in if canDefer then
               bindStep (if skipAux then CheckDone { env: active, initializers: Map.empty } else seedQueriesStep useFork active statements) \seeded ->
                 let reusable = if Map.isEmpty namespaces && Map.isEmpty signatures then seeded.initializers else Map.empty
                     initFlow = startFlow seeded.env (if skipAux then [] else scope.errors <> classCycles active statements)
                     noSeedInit = Map.isEmpty seeded.initializers
                     mkLocalKeys _ =
                       let stmtLocalKeys acc = case _ of
                             Block xs -> foldl stmtLocalKeys acc xs
                             Alias _ nm _ _ _ -> A.snoc acc nm
                             Class cls -> acc <> [cls.name, "@class#" <> cls.name, "@base#" <> cls.name]
                             Var _ _ nm _ _ -> A.snoc acc nm
                             _ -> acc
                           impLocalKeys = A.mapMaybe (\b -> if b.typeOnly then Just b.name else Nothing) inputs
                           qLocalKeys = map queryKey (Set.toUnfoldable queries :: Array String)
                       in foldl stmtLocalKeys (["@global#ImportMeta", "this", queryKey "this"] <> impLocalKeys <> qLocalKeys) statements
                 in mapStep (\r -> r { allDeferred = r.allDeferred && noSeedInit && Map.isEmpty namespaces })
                      (checkListStep hoisted.hasInferredVar provisional useFork true (deferSink && not provisional && not script && Map.isEmpty namespaces) namespaces namespaceFields (Just mkLocalKeys) reusable run initFlow statements)
             else
               let seeded = if skipAux then { env: active, initializers: Map.empty } else seedQueries active statements
                   reusable = if Map.isEmpty namespaces && Map.isEmpty signatures then seeded.initializers else Map.empty
                   initFlow = startFlow seeded.env (if skipAux then [] else scope.errors <> classCycles active statements)
               in CheckDone { flow: checkListFast hoisted.hasInferredVar reusable run initFlow statements, pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false }
  in mapStep (\checkedRes ->
    let
      result = checkedRes.flow
      -- Export lists expose the declaration-site type. Element evidence
      -- belongs to local flow and to expressions evaluated in that flow.
      publicType binding = case binding.arrayState of
        Scope.Ordinary | binding.storage == "function" || binding.storage == "ambient-fn" || not binding.explicit && binding.storage == "const"
                       , TObject fs <- binding.declared, A.any isCall fs -> binding.declared
        Scope.Ordinary | not binding.explicit || not (binding.storage == "const" || binding.storage == "let" || binding.storage == "var") -> binding.ty
        _ -> binding.declared
      hasUnannotatedConst = A.any (\s -> case s of
        Var _ storage _ TInfer _ -> storage == "const" || storage == "ambient"
        _ -> false) statements
      literals = case pass of
        Forward -> Set.empty
        ForwardValues -> Set.empty
        _ -> if hasUnannotatedConst then LiteralOrigin.wideningNames result.env statements else Set.empty
      exportedOrigin name v = case v.origin of
        NamespaceLiterals _ -> v.origin
        _ | not (Set.member name literals) -> FixedLiteral
        FreshLiteral -> FreshLiteral
        _ -> InferredLiteral
      value name = map (\v -> {name, ty: publicType v, origin: exportedOrigin name v, isInterface: false, typeOnly: false, params: []}) (Scope.findValue name result.env)
      alias at name = case Map.lookup name (if Map.member name interfaces then scope.env.defs else result.env.defs) of
        Just (AliasBody params ty pos _ isInterface) | pos == at -> Just { name, ty, origin: FixedLiteral, isInterface, typeOnly: true, params }
        _ -> Nothing
      expose = case _ of
        Destructure _ pattern _ _ -> A.mapMaybe (value <<< _.name) (bindings pattern)
        -- Hoisting has already combined all ambient signatures in the
        -- first binding. Export it once, including through namespace imports.
        Var at storage name _ _ | storage == "ambient-fn" || Scope.isEnum storage -> case Scope.findValue name result.env of
          Just fn | fn.at == at ->
            let ty = case Scope.findValue name scope.env of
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
        Class cls -> A.catMaybes [alias cls.at cls.name, if Map.member cls.name interfaces then Nothing else alias cls.at ("@base#" <> cls.name), value cls.name]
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
      spaces = if Scope.hasValue "default" result.env then foldl facets aliases statements else aliases
      in { diagnostics: if A.null checkedRes.pending then ordered result.errors else []
         , pending: checkedRes.pending
         , finalize: checkedRes.finalize
         , rebase: checkedRes.rebase
         , allDeferred: checkedRes.allDeferred
         , members: spaces.members, correlations: result.env.cold.correlations
         , bases: foldl base Map.empty statements
         , bindings: locals <> A.concatMap extra (Map.toUnfoldable namespaces) <> spaces.bindings }) checkedStep
  where
  augment fields ty = case ty of
    TObject fs -> TObject (fields <> fs)
    TFunction _ _ _ -> TObject (A.cons (call ty) fields)
    TIntersection ts -> TObject (map call ts <> fields)
    _ -> TIntersection [ty, TObject fields]
  call ty = { at: -1, numeric: false, kind: CallKey, name: "", ty, optional: false }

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
      entry = env.fn > 0 && env.level == env.cold.fnLevel
      localLets = foldl collect Set.empty statements
      candidates = if entry then
          foldlWithIndex (\nm acc b ->
            if b.level == env.level && (b.storage == "let" || b.storage == "parameter")
            then Set.insert nm acc
            else acc) localLets env.locals
        else localLets
      add acc (Tuple name pos) = case Scope.findValue name env of
        Just b | b.level == env.level && (b.storage == "let" || b.storage == "parameter") ->
          { lw: Map.insert b.at pos acc.lw, names: Set.insert name acc.names }
        _ -> acc
  in if Set.isEmpty candidates then env else
       let updates = Map.toUnfoldable (lastWrites candidates statements) :: Array (Tuple String Int)
       in if A.null updates then env
          else
            let next = foldl add { lw: env.cold.lastWrites, names: env.cold.lastWriteNames } updates
            in env { cold = env.cold { lastWrites = next.lw, lastWriteNames = next.names } }

block :: Context -> Array Stmt -> Flow
block env [] = startFlow env []
block env statements =
  let uninitialized = case _ of
        Var at "let" name t v@(Missing _) | not (definite v || inferred t) -> Just {at, name}
        _ -> Nothing
      candidates = A.mapMaybe uninitialized statements
      base = if A.null candidates then env else
        let writes = plainAssignments statements
            record acc p = if Set.member p.name writes then acc else Set.insert p.at acc
            nextNever = foldl record env.cold.neverAssigned candidates
        in if Set.size nextNever == Set.size env.cold.neverAssigned then env
           else env { cold = env.cold { neverAssigned = nextNever } }
      scope = Scope.hoistWithFlags false false base statements
      active = trackWrites scope.env statements
      seeded = seedQueries active statements
  in checkListFast scope.hasInferredVar seeded.initializers statement (startFlow seeded.env (scope.errors <> classCycles active statements)) statements

blockDeferred :: Boolean -> Context -> Array Stmt -> { flow :: Flow, pending :: Array PendingBody, finalize :: Array (Array Diagnostic) -> Array Diagnostic, rebase :: Maybe (Definitions -> Array PendingBody), allDeferred :: Boolean }
blockDeferred allowDefer env statements =
  let uninitialized = case _ of
        -- A captured let that has no writes cannot be initialized by the
        -- time the closure runs. Function-scoped var is exempt.
        Var at "let" name t v@(Missing _) | not (definite v || inferred t) -> Just {at, name}
        _ -> Nothing
      candidates = A.mapMaybe uninitialized statements
      base = if A.null candidates then env else
        let writes = plainAssignments statements
            record acc p = if Set.member p.name writes then acc else Set.insert p.at acc
            nextNever = foldl record env.cold.neverAssigned candidates
        in if Set.size nextNever == Set.size env.cold.neverAssigned then env
           else env { cold = env.cold { neverAssigned = nextNever } }
      scope = Scope.hoistWithFlags false false base statements
      active = trackWrites scope.env statements
      seeded = seedQueries active statements
      initFlow = startFlow seeded.env (scope.errors <> classCycles active statements)
  in if allowDefer then checkListDeferred scope.hasInferredVar true seeded.initializers statement initFlow statements
     else { flow: checkListFast scope.hasInferredVar seeded.initializers statement initFlow statements, pending: [], finalize: \_ -> [], rebase: Nothing, allDeferred: false }

canHaveExpando :: Context -> Boolean
canHaveExpando e = e.fn == 0 || not (Set.isEmpty e.cold.expandoCandidates)

appendArr :: forall a. Array a -> Array a -> Array a
appendArr a b
  | A.null b = a
  | A.null a = b
  | otherwise = a <> b

checkListFast :: Boolean -> Map.Map Int Typed -> (Flow -> Stmt -> Flow) -> Flow -> Array Stmt -> Flow
checkListFast hasInferredVar initializers ordinary start statements =
  let atFnLevel = start.env.level == start.env.cold.fnLevel
      hasExpandoCandidate = atFnLevel && A.any (\s -> case s of
        Function _ _ _ _ _ spec _ -> spec.signature.ownsNewTarget
        Var _ "const" _ TInfer (Arrow _ _ _ _ spec _) -> spec.ownsNewTarget
        _ -> false) statements
      allExpando = if hasExpandoCandidate then Expando.allAssignments statements else []
      targetMembers env name at =
        if A.null allExpando then env
        else
          let add scope site =
                if site.owner == name && site.start > at then case Expando.extend infer statements scope site of
                  Just next -> next.env
                  Nothing -> scope
                else scope
          in foldl add env allExpando
      visit allowCache flow stmt = case stmt of
        Function at name _ _ _ spec _ | atFnLevel && spec.signature.ownsNewTarget ->
          ordinary (flow { env = targetMembers flow.env name at }) stmt
        Var at "const" name TInfer (Arrow start ns ps result spec body) | atFnLevel && spec.ownsNewTarget ->
          let closure = bind flow.env at "function" name (Scope.provisional spec ns ps result) true
              future = targetMembers closure name at
              typed = functionValue false future (Recursion.enter spec.self (Just {at, name})) Assignment at TInfer start ns ps result spec body
          in statementWithInitializer (Just typed) flow stmt
        Var at "const" _ TInfer _
          | atFnLevel && allowCache, not flow.exits, not flow.unreachable, Nothing <- flow.writtenField
          , Just typed <- Map.lookup at initializers ->
              statementWithInitializer (Just typed) flow stmt
        _ -> ordinary flow stmt
      applyEmbedded flow expr =
        if not (canHaveExpando flow.env) then flow
        else
          let sites = Expando.exprSites expr
              step acc site = case Expando.extend infer statements acc site of
                Just update -> update.env
                Nothing -> acc
          in if A.null sites then flow else flow { env = foldl step flow.env sites }
      run allowCache flow stmt =
        let ext = if canHaveExpando flow.env then Expando.assignment stmt >>= Expando.extend infer statements flow.env else Nothing
        in case ext of
          Just update -> flow { env = update.env, writtenField = Nothing, errors = appendArr flow.errors update.errors }
          Nothing -> case stmt of
            Var at "const" name target value@(Arrow _ _ _ _ _ _)
              | not (inferred target)
              , Just typed <- Expando.annotated check (flow.env { initializing = at }) statements at name target value ->
                  statementWithInitializer (Just typed) flow stmt
            Var _ _ _ _ value ->
              applyEmbedded (visit allowCache flow stmt) value
            Destructure _ _ _ value ->
              applyEmbedded (visit allowCache flow stmt) value
            Function at name _ _ _ spec _ | not spec.overload
              , Just b <- Scope.findValue name flow.env, b.at == at
              , TObject fields <- b.ty, A.any isCall fields ->
                let current = visit allowCache flow stmt
                in current { env = Expando.restore statements name fields current.env }
            _ -> visit allowCache flow stmt
      checked0 = foldl (run true) start statements
      filterSpurious2454 env errs
        | A.null errs = errs
        | otherwise =
          let tdzReads = Set.fromFoldable (A.mapMaybe (\d -> if d.code == 2448 then Just d.at else Nothing) errs)
              dropSpurious2454 d
                | d.code == 2454 && Set.member d.at tdzReads =
                    case A.find (\e -> e.code == 2448 && e.at == d.at) errs of
                      Just _ ->
                        case A.find (\b -> b.at > d.at && (b.storage == "const" || b.storage == "let")
                              && assignable env.defs TUndefined b.declared
                              && A.any (\e -> e.code == 2448 && e.at == d.at && contains (Pattern ("'" <> b.name <> "'")) e.message) errs)
                              (map (\(Tuple k v) -> { name: k, at: v.at, storage: v.storage, declared: v.declared })
                                ((Map.toUnfoldable env.locals :: Array _) <> (Map.toUnfoldable env.values :: Array _))) of
                              Just _ -> false
                              Nothing -> true
                      Nothing -> true
                | otherwise = true
          in if Set.isEmpty tdzReads then errs else A.filter dropSpurious2454 errs
      checked = if A.null checked0.errors then checked0 else checked0 { errors = filterSpurious2454 checked0.env checked0.errors }
      candidate acc at name ty
        | not (inferred ty) = acc
        | otherwise = case Scope.findValue name checked.env of
            Just b | b.at == at && not (inferred b.declared) && not (isAny b.declared) -> Set.insert name acc
            _ -> acc
      names = if not atFnLevel || not hasInferredVar then Set.empty else foldl (Scope.foldVars candidate) Set.empty statements
      seed acc site = case Scope.findValue site.name acc.env, Scope.findValue site.name checked.env of
        Just prior, Just final | prior.storage == "var" && inferred prior.ty && prior.at == final.at && site.at < prior.at ->
          let declared = final.declared
          in { changed: true, env: put acc.env site.name (prior { ty = declared, declared = declared }) }
        _, _ -> acc
      scan acc stmt = foldl seed acc (namespaceSites names [stmt])
  in if Set.isEmpty names then checked
     else
       let prior = foldl scan { env: start.env, changed: false } statements
       in if prior.changed then foldl (run false) (start { env = prior.env }) statements
          else checked

-- var is visible throughout the enclosing function, but its type can
-- depend on a collection or initializer encountered later. If an earlier
-- site refers to such a binding, repeat flow analysis with only its type
-- seeded. The original assignment state and shadowing stay intact.
checkListDeferred :: Boolean -> Boolean -> Map.Map Int Typed -> (Flow -> Stmt -> Flow) -> Flow -> Array Stmt -> { flow :: Flow, pending :: Array PendingBody, finalize :: Array (Array Diagnostic) -> Array Diagnostic, rebase :: Maybe (Definitions -> Array PendingBody), allDeferred :: Boolean }
checkListDeferred hasInferredVar allowDefer initializers ordinary start statements =
  runCheckStepSeq (checkListStep hasInferredVar false false allowDefer false Map.empty (\_ e -> e) Nothing initializers ordinary start statements)

checkListStep :: Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Map.Map String { fields :: Array Field, active :: Boolean } -> (String -> Context -> Context) -> Maybe (Unit -> Array String) -> Map.Map Int Typed -> (Flow -> Stmt -> Flow) -> Flow -> Array Stmt -> CheckStep { flow :: Flow, pending :: Array PendingBody, finalize :: Array (Array Diagnostic) -> Array Diagnostic, rebase :: Maybe (Definitions -> Array PendingBody), allDeferred :: Boolean }
checkListStep hasInferredVar provisional useFork allowDefer deferSink namespaces namespaceFields mbMkLocalKeys initializers ordinary start statements =
  let nsNames = Map.keys namespaces
      atFnLevel = start.env.level == start.env.cold.fnLevel
      deferTop = allowDefer && atFnLevel && start.env.fn == 0 && start.env.level == 0
        && (case start.env.cold.cycle of
             Nothing -> true
             Just _ -> false)
        && (case start.env.cold.generator of
             Nothing -> true
             Just _ -> false)
      expandoSites = if deferTop then Expando.allAssignments statements else []
      noExpandos = A.null expandoSites
      deferSinkSet =
        if not (deferSink && deferTop && noExpandos && not provisional) then Set.empty
        else
          let uniqueBinding name at = case Scope.findValue name start.env of
                Just b -> b.at == at && A.null b.repeated
                Nothing -> true
              addCand s = case _ of
                Var at "const" name TInfer value@(Arrow _ _ ps result spec _)
                  | not (Map.member at initializers)
                  , inferred result && not spec.generator && simpleParams ps && A.null (Expando.exprSites value)
                  , not (Set.member name start.env.cold.queries) && uniqueBinding name at ->
                    Set.insert name s
                Function at name _ ps result spec _
                  | not spec.overload && inferred result && not spec.signature.generator && simpleParams ps
                  , not (Set.member name start.env.cold.queries) && uniqueBinding name at ->
                    Set.insert name s
                _ -> s
              cands = foldl addCand Set.empty statements
          in if Set.isEmpty cands then Set.empty
             else Set.difference cands (referencedTop cands statements)
      -- A callable's body may observe properties assigned later in the
      -- enclosing block. Use the same assignment rules in a temporary
      -- environment so that ordinary reads keep their original ordering.
      targetMembers env name at =
        let add scope site =
              if site.owner == name && site.start > at then case Expando.extend infer statements scope site of
                Just next -> next.env
                Nothing -> scope
              else scope
        in foldl add env (if deferTop then expandoSites else Expando.allAssignments statements)
      visit allowCache flow stmt = case stmt of
        Function at name _ _ _ spec _ | atFnLevel && spec.signature.ownsNewTarget ->
          ordinary (flow { env = targetMembers flow.env name at }) stmt
        Var at "const" name TInfer (Arrow start ns ps result spec body) | atFnLevel && spec.ownsNewTarget ->
          let closure = bind flow.env at "function" name (Scope.provisional spec ns ps result) true
              future = targetMembers closure name at
              typed = functionValue false future (Recursion.enter spec.self (Just {at, name})) Assignment at TInfer start ns ps result spec body
          in statementWithInitializer (Just typed) flow stmt
        Var at "const" _ TInfer _
          | atFnLevel && allowCache, not flow.exits, not flow.unreachable, Nothing <- flow.writtenField
          , Just typed <- Map.lookup at initializers ->
              statementWithInitializer (Just typed) flow stmt
        _ -> ordinary flow stmt
      applyEmbedded flow expr =
        if not (canHaveExpando flow.env) then flow
        else
          let sites = Expando.exprSites expr
              step acc site = case Expando.extend infer statements acc site of
                Just update -> update.env
                Nothing -> acc
          in if A.null sites then flow else flow { env = foldl step flow.env sites }
      run allowCache flow stmt =
        let ext = if canHaveExpando flow.env then Expando.assignment stmt >>= Expando.extend infer statements flow.env else Nothing
        in case ext of
          Just update -> flow { env = update.env, writtenField = Nothing, errors = appendArr flow.errors update.errors }
          Nothing -> case stmt of
            Var at "const" name target value@(Arrow _ _ _ _ _ _)
              | not (inferred target)
              , Just typed <- Expando.annotated check (flow.env { initializing = at }) statements at name target value ->
                  statementWithInitializer (Just typed) flow stmt
            Var _ _ _ _ value ->
              applyEmbedded (visit allowCache flow stmt) value
            Destructure _ _ _ value ->
              applyEmbedded (visit allowCache flow stmt) value
            Function at name _ _ _ spec _ | not spec.overload
              , Just b <- Scope.findValue name flow.env, b.at == at
              , TObject fields <- b.ty, A.any isCall fields ->
                let current = visit allowCache flow stmt
                in current { env = Expando.restore statements name fields current.env }
            _ -> visit allowCache flow stmt
      bodyWeight stmts = goStmts 0 stmts
        where
        cap = 4096
        goStmts a xs = A.foldl (\acc s -> if acc >= cap then cap else goStmt (acc + 1) s) a xs
        goStmt a = case _ of
          Var _ _ _ _ e -> goExpr a e
          Destructure _ _ _ e -> goExpr a e
          Return _ e -> goExpr a e
          Expression e -> goExpr a e
          Throw e -> goExpr a e
          Block xs -> goStmts a xs
          If c t f -> goStmts (goStmts (goExpr a c.expr) t) f
          Loop init c upd b -> goStmts (goExpr (goExpr (goStmts a init) c.expr) upd) b
          ForEach _ _ _ e b1 e2 b2 -> goStmts (goExpr (goStmts (goExpr a e) b1) e2) b2
          Switch e cs -> A.foldl (\acc cl -> if acc >= cap then cap else goStmts (goExpr acc cl.test) cl.body) (goExpr a e) cs
          Try b mc f ->
            let a1 = goStmts a b
                a2 = case mc of
                  Just c -> goStmts a1 c.body
                  Nothing -> a1
            in goStmts a2 f
          Labelled _ _ s -> goStmt a s
          Function _ _ _ _ _ _ b -> goStmts (a + 2) b
          _ -> a
        goExpr a e
          | a >= cap = cap
          | otherwise = case e of
              Call _ fn _ args -> A.foldl goExpr (goExpr (a + 3) fn) args
              New _ fn _ args -> A.foldl goExpr (goExpr (a + 4) fn) args
              Arrow _ _ _ _ _ b -> goStmts (a + 2) b
              ObjectLit _ props -> A.foldl (\acc p -> goExpr (acc + 1) p.value) a props
              ArrayLit _ elems -> A.foldl goExpr a elems
              Member _ obj _ -> goExpr (a + 1) obj
              Index _ obj k -> goExpr (goExpr a obj) k
              Optional x -> goExpr a x
              Chain _ _ x -> goExpr a x
              Spread _ x -> goExpr (a + 2) x
              Unary _ op x -> goExpr (if op == "await" then a + 2 else a) x
              Binary _ _ _ l r -> goExpr (goExpr a l) r
              Conditional _ c t f -> goExpr (goExpr (goExpr a c) t) f
              Cast _ x _ -> goExpr a x
              Satisfies _ x _ -> goExpr a x
              Instantiation _ x _ -> goExpr a x
              _ -> a
      typeWeight root = goT 0 root
        where
        cap = 256
        goT a t
          | a >= cap = cap
          | otherwise = case t of
              TConditional _ c e y n -> goT (goT (goT (goT (a + 16) c) e) y) n
              TMapped m -> goT (goT (a + 16) m.keys) m.value
              TObject fs -> A.foldl (\acc f -> if acc >= cap then cap else goT (acc + 2) f.ty) (a + 2) fs
              TIntersection xs -> A.foldl goT (a + 2) xs
              TUnion xs -> A.foldl goT (a + 2) xs
              TFunction _ ps r -> A.foldl (\acc p -> if acc >= cap then cap else goT (acc + 2) p.ty) (goT (a + 4) r) ps
              TNamed _ _ args -> A.foldl (\acc arg -> if acc >= cap then cap else goT (acc + 2) arg.ty) (a + 1) args
              TIndexed _ o k -> goT (goT (a + 4) o) k
              TArray x -> goT (a + 1) x
              TReadonlyArray x -> goT (a + 1) x
              TTuple _ xs -> A.foldl goT (a + 1) xs
              _ -> a + 1
      simpleParam p = not (inferred p.ty)
      simpleParams ps = A.all simpleParam ps
      publicParams ps = map adjust ps
        where
        required q = not q.optional && not q.rest
        adjust p = case p.pattern of
          Just (Binary _ _ "=" lhs _) ->
            let trailing = not (A.any (\q -> q.at > p.at && required q) ps)
                pat = case lhs of
                  Identifier _ _ -> Nothing
                  _ -> Just lhs
            in p { pattern = pat, ty = optional (not trailing) p.ty, optional = trailing }
          _ -> p
      safeAnnotatedFn env ann = case ann of
        TFunction _ _ _ -> true
        TNamed pos _ _ -> case resolve env.defs ann of
          TFunction _ _ _ -> not (A.any (\d -> d.at == pos && A.elem d.code [2314, 2315, 2707]) (Scope.checkNames env env.defs (\defs -> typeErrorsNoSuggest defs ann)))
          TObject _ -> not (A.any (\d -> d.at == pos && A.elem d.code [2314, 2315, 2707]) (Scope.checkNames env env.defs (\defs -> typeErrorsNoSuggest defs ann)))
          _ -> false
        _ -> false
      applyFinal mbDefs ctx = case mbDefs of
        Just fDefs -> ctx { defs = fDefs }
        Nothing -> ctx
      runDeferred acc stmt =
        let flow = acc.flow
            ordinaryRun _ = acc { flow = run true flow stmt, eager = true }
        in if flow.exits || flow.unreachable || (case flow.writtenField of
                Just _ -> true
                Nothing -> false) then ordinaryRun unit
           else case stmt of
             Block [] -> acc
             Alias at name names { ty } true ->
               if provisional then { flow, pending: acc.pending, eager: acc.eager }
               else
                 let env = flow.env
                     pWeight = A.foldl (\a p -> a + typeWeight p.constraint + typeWeight p.defaultType) 0 names
                     group mbDefs =
                       let e = applyFinal mbDefs env
                       in [{ weight: max 2 (typeWeight ty + pWeight)
                           , run: \_ ->
                               let checked = declarationParameters e.defs name names
                                   local = e { defs = parameters e.defs checked.params
                                             , localDefs = foldl (\s p -> Set.insert p.name s) e.localDefs checked.params }
                               in checked.errors <> varianceErrors e.defs true name checked.params ty <> interfaceErrors local at name ty }]
                 in { flow, pending: A.snoc acc.pending group, eager: acc.eager }
             Alias at name names annotation@{ ty } false ->
               let env = flow.env
                   lookup root = case Scope.findValue root env of
                     Just b | not (A.null env.reads), Just (AliasBody _ shape site _ _) <- lookupDef (queryKey root) env.defs
                       , b.at == site -> Just shape
                     Just b | not (inferred b.ty) -> Just b.ty
                     _ -> Nothing
                   next = if Set.isEmpty env.cold.queries then env else case Map.lookup name env.defs of
                     Just (AliasBody ps body pos level false) | pos == at ->
                       let closed = captureQueries lookup body
                       in if sameTypeRef closed body then env
                          else env { defs = Map.insert name (AliasBody ps closed pos level false) env.defs }
                     _ -> env
               in if provisional then { flow: flow { env = next }, pending: acc.pending, eager: acc.eager }
                  else
                    let pWeight = A.foldl (\a p -> a + typeWeight p.constraint + typeWeight p.defaultType) 0 names
                        group mbDefs =
                          let e = applyFinal mbDefs env
                          in [{ weight: max 2 (typeWeight ty + pWeight)
                              , run: \_ ->
                                  let defs = parameters e.defs names
                                      cycle = case Map.lookup name e.defs of
                                        Just (AliasBody _ _ _ level _) | level < 0 -> []
                                        _ -> aliasCycles defs at name annotation
                                      validation = case ty of
                                        TNamed pos owner args | not (A.null cycle) ->
                                          let conditional a = case a.ty of
                                                TConditional _ _ _ _ _ -> true
                                                _ -> false
                                              recover a = if conditional a then a { ty = TAny } else a
                                              body = TNamed pos owner (map recover args)
                                          in if A.any conditional args then Map.insert name (AliasBody names body at e.level false) defs else defs
                                        _ -> defs
                                  in parameterErrors e.defs names <> varianceErrors e.defs false name names ty <> cycle <> Scope.checkNames e validation (\scope -> typeErrorsIn e scope ty) }]
                    in { flow: flow { env = next }, pending: A.snoc acc.pending group, eager: acc.eager }
             Class cls ->
               let env = flow.env
                   clsParams = mergedDeclarationParams env.defs cls.name cls.params
                   paramPending = if provisional || A.null cls.params then [] else
                     [\mbDefs ->
                       let e = applyFinal mbDefs env
                       in [{ weight: max 2 (A.foldl (\a p -> a + typeWeight p.constraint + typeWeight p.defaultType) 0 clsParams)
                           , run: \_ -> validateParameters e.defs cls.params clsParams }]]
                   result = checkClassDeferred check staticBlock env (cls { params = clsParams })
                   inNs = Set.member cls.name nsNames
                   envAfter = if inNs then namespaceFields cls.name result.env else result.env
                   nsPending = if provisional || not inNs then [] else
                     [\mbDefs ->
                       let e = applyFinal mbDefs result.env
                       in [{ weight: 2
                           , run: \_ ->
                               let invalidInherited = case Map.lookup cls.name namespaces, Scope.parentValue e cls of
                                     Just space, TObject fields ->
                                       let invalidMember member = case fieldNamed member.name fields of
                                             Just base -> not (assignableMember e.defs member.ty base)
                                             _ -> false
                                       in A.any invalidMember space.fields
                                     _, _ -> false
                               in if invalidInherited then [diagnostic cls.at 2417
                                    ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'typeof " <> describeType cls.parent <> "'.")]
                                  else [] }]]
                   nextFlow = flow { errors = flow.errors <> result.errors
                                   , env = envAfter
                                   , writes = flow.writes || not (A.null cls.staticBlocks) }
                   clsPending = if provisional then acc.pending else A.snoc (acc.pending <> paramPending) result.pending <> nsPending
               in { flow: nextFlow, pending: clsPending, eager: acc.eager || not result.allDeferred }
             Var at "const" name TInfer (Literal _ _ _)
               | not (Set.member name nsNames) && not (Map.member at initializers) ->
                 { flow: run true flow stmt, pending: acc.pending, eager: acc.eager }
             Var at "const" name TInfer value@(Arrow aStart ns ps result spec body)
               | not (Set.member name nsNames) && not (Map.member at initializers)
               , ((not (inferred result) && not (tupleHint result)) || Set.member name deferSinkSet) && not spec.generator
               , simpleParams ps && A.null (Expando.exprSites value) ->
                 let env = flow.env
                     closure = if spec.ownsNewTarget
                               then bind env at "function" name (Scope.provisional spec ns ps result) true
                               else bind env at "const" name (Scope.provisional spec ns ps result) false
                     outer = let closed = Scope.closureScope closure aStart
                             in closed { cold = closed.cold { sameFlowFns = Set.empty } }
                     ty = if inferred result then TAny else Scope.captureParametersLeave outer ns ns (publicParams ps) result
                     nextFlow = statementWithInitializer (Just (ok ty)) flow stmt
                 in if provisional then { flow: nextFlow, pending: acc.pending, eager: acc.eager }
                    else
                      let group mbDefs =
                            let c = applyFinal mbDefs closure
                            in [{ weight: (if inferred result then 7 else 1) + bodyWeight body
                                , run: \_ -> (functionValue false c (Recursion.enter spec.self (Just { at, name })) Assignment at TInfer aStart ns ps result spec body).errors }]
                      in { flow: nextFlow, pending: A.snoc acc.pending group, eager: acc.eager }
             Var at "const" name ann value@(Arrow _ _ _ _ _ body)
               | not (Set.member name nsNames) && not (inferred ann) && fixedBinding flow.env "const" ann value
               , safeAnnotatedFn flow.env ann && A.null (Expando.exprSites value) ->
                 let env = flow.env
                     nextFlow = statementWithInitializer (Just (ok ann)) flow stmt
                 in if provisional then { flow: nextFlow, pending: acc.pending, eager: acc.eager }
                    else
                      let group mbDefs =
                            let e = applyFinal mbDefs env
                            in [{ weight: 1 + bodyWeight body
                                , run: \_ -> (check (e { initializing = at }) Assignment at ann value).errors }]
                      in { flow: nextFlow, pending: A.snoc acc.pending group, eager: acc.eager }
             Function at name names ps result spec _ | spec.overload ->
               if provisional then { flow, pending: acc.pending, eager: acc.eager }
               else
                 let env = flow.env
                     declared = TFunction names ps result
                     group mbDefs =
                       let e = applyFinal mbDefs env
                       in [{ weight: max 2 (typeWeight declared)
                           , run: \_ -> ambientErrors at name declared <> typeErrorsIn e e.defs declared }]
                 in { flow, pending: A.snoc acc.pending group, eager: acc.eager }
             Function at name ns ps result spec body
               | not spec.overload
               , Just published <- Scope.findValue name flow.env
               , published.storage == "function" && published.at /= at && A.elem at published.repeated ->
                 let nextFlow = if Set.member name nsNames then flow { env = namespaceFields name flow.env } else flow
                 in if provisional then { flow: nextFlow, pending: acc.pending, eager: acc.eager }
                 else
                   let env = flow.env
                       info = spec.signature { dynamicThis = true }
                       outer = Scope.closureScope env (-1)
                       group mbDefs =
                         let e = applyFinal mbDefs env
                             o = applyFinal mbDefs outer
                         in [{ weight: 1 + bodyWeight body
                             , run: \_ ->
                                 let fn = signature Nothing Assignment true o Nothing at info ns ps result body TInfer
                                     errs = Overloads.implementation (expandRest e.defs) e.defs at (A.cons published.at published.repeated) published.declared fn.ty
                                 in fn.errors <> errs }]
                   in { flow: nextFlow, pending: A.snoc acc.pending group, eager: acc.eager }
             Function at name ns ps result spec body
               | not spec.overload
               , ((not (inferred result) && not (tupleHint result)) || Set.member name deferSinkSet)
               , not spec.signature.generator && simpleParams ps ->
                 let env = flow.env
                     info = spec.signature { dynamicThis = true }
                     outer = Scope.closureScope env (-1)
                     inNs = Set.member name nsNames
                 in case Scope.findValue name env of
                   Just b | not inNs && b.at == at, TObject fields <- b.ty, A.any isCall fields -> ordinaryRun unit
                   _ ->
                     let ty0 = if inferred result then TAny else Scope.captureParametersLeave outer ns ns (publicParams ps) result
                         ty = captureFunctionQueries env at name ty0
                         boundEnv = bind env at "function" name ty true
                         nextFlow = flow { env = if inNs then namespaceFields name boundEnv else boundEnv }
                     in if provisional then { flow: nextFlow, pending: acc.pending, eager: acc.eager }
                        else
                          let group mbDefs =
                                let o = applyFinal mbDefs outer
                                in [{ weight: 1 + bodyWeight body
                                    , run: \_ -> (signature Nothing Assignment true o (Recursion.enter (Just { at, name }) Nothing) at info ns ps result body TInfer).errors }]
                          in { flow: nextFlow, pending: A.snoc acc.pending group, eager: acc.eager }
             Var _ storage _ ann _
               | provisional && not (inferred ann) && storage /= "ambient-fn" ->
                 { flow: statementWithInitializer (Just (ok ann)) flow stmt, pending: acc.pending, eager: true }
             Var _ "const" _ TInfer (Cast _ _ ann)
               | provisional && not (inferred ann) ->
                 { flow: statementWithInitializer (Just (ok ann)) flow stmt, pending: acc.pending, eager: true }
             Expression _ | provisional -> { flow, pending: acc.pending, eager: true }
             If _ _ _ | provisional -> { flow, pending: acc.pending, eager: true }
             Loop _ _ _ _ | provisional -> { flow, pending: acc.pending, eager: true }
             Switch _ _ | provisional -> { flow, pending: acc.pending, eager: true }
             Try _ _ _ | provisional -> { flow, pending: acc.pending, eager: true }
             ForEach _ _ _ _ _ _ _ | provisional -> { flow, pending: acc.pending, eager: true }
             Throw _ | provisional -> { flow, pending: acc.pending, eager: true }
             _ -> ordinaryRun unit
      runDeferredLoop i acc = case A.index statements i of
        Nothing -> CheckDone acc
        Just stmt ->
          let flow = acc.flow
          in if useFork && not flow.exits && not flow.unreachable && (case flow.writtenField of
                  Just _ -> false
                  Nothing -> true) then
               case stmt of
                 Class cls ->
                   let env = flow.env
                       clsParams = mergedDeclarationParams env.defs cls.name cls.params
                       paramPending = if provisional || A.null cls.params then [] else
                         [\mbDefs ->
                           let e = applyFinal mbDefs env
                           in [{ weight: max 2 (A.foldl (\a p -> a + typeWeight p.constraint + typeWeight p.defaultType) 0 clsParams)
                               , run: \_ -> validateParameters e.defs cls.params clsParams }]]
                   in bindStep (checkClassStep provisional check staticBlock env (cls { params = clsParams })) \result ->
                        let inNs = Set.member cls.name nsNames
                            envAfter = if inNs then namespaceFields cls.name result.env else result.env
                            nsPending = if provisional || not inNs then [] else
                              [\mbDefs ->
                                let e = applyFinal mbDefs result.env
                                in [{ weight: 2
                                    , run: \_ ->
                                        let invalidInherited = case Map.lookup cls.name namespaces, Scope.parentValue e cls of
                                              Just space, TObject fields ->
                                                let invalidMember member = case fieldNamed member.name fields of
                                                      Just base -> not (assignableMember e.defs member.ty base)
                                                      _ -> false
                                                in A.any invalidMember space.fields
                                              _, _ -> false
                                        in if invalidInherited then [diagnostic cls.at 2417
                                             ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'typeof " <> describeType cls.parent <> "'.")]
                                           else [] }]]
                            nextFlow = flow { errors = flow.errors <> result.errors
                                            , env = envAfter
                                            , writes = flow.writes || not (A.null cls.staticBlocks) }
                            clsPending = if provisional then acc.pending else A.snoc (acc.pending <> paramPending) result.pending <> nsPending
                        in runDeferredLoop (i + 1) { flow: nextFlow, pending: clsPending, eager: acc.eager || not result.allDeferred }
                 _ -> runDeferredLoop (i + 1) (runDeferred acc stmt)
             else runDeferredLoop (i + 1) (runDeferred acc stmt)
      pass1Step = if deferTop && noExpandos
                  then if useFork then runDeferredLoop 0 { flow: start, pending: [], eager: false }
                       else CheckDone (foldl runDeferred { flow: start, pending: [], eager: false } statements)
                  else CheckDone { flow: foldl (run true) start statements, pending: [], eager: true }
      finishPass1 pass1 =
        let checked0 = pass1.flow
            -- A pre-declaration read of a const/let whose inferred type includes
            -- undefined (such as 'any') reports TS2448, not also TS2454.
            filterSpurious2454 env errs
              | A.null errs = errs
              | otherwise =
                let tdzReads = Set.fromFoldable (A.mapMaybe (\d -> if d.code == 2448 then Just d.at else Nothing) errs)
                    dropSpurious2454 d
                      | d.code == 2454 && Set.member d.at tdzReads =
                          case A.find (\e -> e.code == 2448 && e.at == d.at) errs of
                            Just _ ->
                              let nameAt = case A.find (\b -> b.at > d.at && (b.storage == "const" || b.storage == "let")
                                    && assignable env.defs TUndefined b.declared
                                    && A.any (\e -> e.code == 2448 && e.at == d.at && contains (Pattern ("'" <> b.name <> "'")) e.message) errs)
                                    (map (\(Tuple k v) -> { name: k, at: v.at, storage: v.storage, declared: v.declared })
                                      ((Map.toUnfoldable env.locals :: Array _) <> (Map.toUnfoldable env.values :: Array _))) of
                                    Just _ -> false
                                    Nothing -> true
                              in nameAt
                            Nothing -> true
                      | otherwise = true
                in if Set.isEmpty tdzReads then errs else A.filter dropSpurious2454 errs
            checked = if A.null checked0.errors then checked0 else checked0 { errors = filterSpurious2454 checked0.env checked0.errors }
            candidate acc at name ty
              | not (inferred ty) = acc
              | otherwise = case Scope.findValue name checked.env of
                  Just b | b.at == at && not (inferred b.declared) && not (isAny b.declared) -> Set.insert name acc
                  _ -> acc
            names = if not atFnLevel || not hasInferredVar then Set.empty else foldl (Scope.foldVars candidate) Set.empty statements
            seed acc site = case Scope.findValue site.name acc.env, Scope.findValue site.name checked.env of
              Just prior, Just final | prior.storage == "var" && inferred prior.ty && prior.at == final.at && site.at < prior.at ->
                let declared = final.declared
                in { changed: true, env: put acc.env site.name (prior { ty = declared, declared = declared }) }
              _, _ -> acc
            -- Inspect one statement at a time: its own lexical declarations
            -- shadow uses inside it, not declarations in the preceding statement.
            scan acc stmt = foldl seed acc (namespaceSites names [stmt])
            mbFinalDefs =
              if (Set.isEmpty checked0.env.cold.queries || not checked0.writes)
                 && not checked0.exits
                 && not (A.any (\d -> d.code == 2300 || d.code == 2428) start.errors)
              then Just checked0.env.defs
              else Nothing
            boundPending = A.concatMap (\g -> g mbFinalDefs) pass1.pending
            isAllDefer = deferTop && noExpandos && not provisional && not pass1.eager
              && A.null checked0.errors && not checked0.exits && Set.isEmpty nsNames
            rebase = case mbFinalDefs, mbMkLocalKeys of
              Just fDefs, Just mkKeys | isAllDefer && not (A.null pass1.pending) ->
                let keys = mkKeys unit
                in if A.null keys then Nothing
                   else
                     let localDefs = foldl (\m k -> case Map.lookup k fDefs of
                           Just v -> Map.insert k v m
                           Nothing -> m) Map.empty keys
                     in Just (\finalSh ->
                       let r = Just (Map.union localDefs finalSh)
                       in A.concatMap (\g -> g r) pass1.pending)
              _, _ -> Nothing
            finalizeDeferred chunks =
              ordered (filterSpurious2454 checked0.env (checked0.errors <> A.concat chunks))
        in if Set.isEmpty names then
             if A.null boundPending then { flow: checked, pending: [], finalize: \_ -> ordered checked.errors, rebase: Nothing, allDeferred: isAllDefer }
             else { flow: checked0, pending: boundPending, finalize: finalizeDeferred, rebase, allDeferred: isAllDefer }
           else
             let prior = foldl scan { env: start.env, changed: false } statements
             in if prior.changed then
                  let rerun = foldl (run false) (start { env = prior.env }) statements
                  in { flow: rerun, pending: [], finalize: \_ -> ordered rerun.errors, rebase: Nothing, allDeferred: false }
                else if A.null boundPending then { flow: checked, pending: [], finalize: \_ -> ordered checked.errors, rebase: Nothing, allDeferred: isAllDefer }
                else { flow: checked0, pending: boundPending, finalize: finalizeDeferred, rebase, allDeferred: isAllDefer }
  in mapStep finishPass1 pass1Step

-- A call or type query can precede its factory declaration. Publish
-- hoisted functions, queried types and captured constants. A constant's
-- declared type is visible inside a closure, but its value remains
-- uninitialized in the declaring scope until the normal checking pass.
seedQueries :: Context -> Array Stmt -> { env :: Context, initializers :: Map.Map Int Typed }
seedQueries env statements = runCheckStepSeq (seedQueriesStep false env statements)

seedQueriesStep :: Boolean -> Context -> Array Stmt -> CheckStep { env :: Context, initializers :: Map.Map Int Typed }
seedQueriesStep useFork env statements =
  let seeded = seedForwardClasses env statements
  in seedQueriesCore useFork seeded statements

-- Forward-referenced local classes with dynamic `extends` expressions
-- (e.g. `class TestSession extends mock<ISession>()`) or unannotated
-- value-returning methods/fields need their base and member types before
-- earlier statements (like test `suite(...)` calls) inspect instances.
seedForwardClasses :: Context -> Array Stmt -> Context
seedForwardClasses env statements
  | A.length statements < 2 = env
  | otherwise =
      let hasInferredMethod m = m.method && not m.abstract && m.accessor /= "set" && not (Shape.isConstructor m)
            && case m.ty of
                 TFunction _ _ ret -> inferred ret
                 t -> inferred t
          hasInferredField m = not m.method && not m.abstract && m.accessor == "" && inferred m.ty
          needsSeed cls = isJust cls.baseExpression || A.any hasInferredMethod cls.members || A.any hasInferredField cls.members
          allClasses = A.catMaybes (A.mapWithIndex (\idx s -> case s of
            Class cls -> Just { idx, cls }
            _ -> Nothing) statements)
      in if not (A.any (needsSeed <<< _.cls) allClasses) then env
         else
           let allNames = Set.fromFoldable (map (_.name <<< _.cls) allClasses)
               byName = Map.fromFoldable (map (\c -> Tuple c.cls.name c) allClasses)
               baseDeps cls =
                 let fromParent = case cls.parent of
                       TNamed _ nm _ | Set.member nm allNames -> Set.singleton nm
                       _ -> Set.empty
                     fromExpr = case cls.baseExpression of
                       Just e -> referencedNames allNames Nil [Expression e] Nil
                       Nothing -> Set.empty
                 in Set.union fromParent fromExpr
               requiresSeed visited nm
                 | Set.member nm visited = false
                 | otherwise = case Map.lookup nm byName of
                     Nothing -> false
                     Just c -> needsSeed c.cls || any (requiresSeed (Set.insert nm visited)) (baseDeps c.cls)
               seedable = Set.filter (requiresSeed Set.empty) allNames
               addStmtTypeNames acc s = case s of
                 Class c ->
                   let a0 = collectNamesIn seedable c.parent acc
                   in foldl (\a m ->
                        let a1 = collectNamesIn seedable m.ty a
                        in case m.value of
                             Arrow _ _ ps ret _ _ ->
                               foldl (\a2 p -> collectNamesIn seedable p.ty a2) (collectNamesIn seedable ret a1) ps
                             _ -> a1) a0 c.members
                 Function _ _ _ ps ret _ _ ->
                   foldl (\a p -> collectNamesIn seedable p.ty a) (collectNamesIn seedable ret acc) ps
                 Var _ _ _ ty _ -> collectNamesIn seedable ty acc
                 _ -> acc
               -- Single linear O(S) pass up to the last seedable class: a class
               -- is directly forward-used iff an earlier statement referenced its
               -- value or type name.
               lastClassIdx = foldl (\m c -> if Set.member c.cls.name seedable then max m c.idx else m) 0 allClasses
               directUsed = go 0 Set.empty seedable Set.empty
                 where
                 go i seen rem used
                   | i > lastClassIdx || Set.isEmpty rem = used
                   | otherwise = case A.index statements i of
                       Nothing -> used
                       Just stmt ->
                         let used1 = case stmt of
                               Class cls | Set.member cls.name seen -> Set.insert cls.name used
                               _ -> used
                             rem1 = case stmt of
                               Class cls -> Set.delete cls.name rem
                               _ -> rem
                         in if Set.isEmpty rem1 then used1
                            else
                              let seen1 = Set.union (addStmtTypeNames seen stmt) (referencedNames rem1 Nil [stmt] Nil)
                              in go (i + 1) seen1 rem1 used1
               close active frontier
                 | Set.isEmpty frontier = active
                 | otherwise =
                     let next = foldl (\acc nm -> case Map.lookup nm byName of
                           Just c -> Set.union acc (baseDeps c.cls)
                           Nothing -> acc) Set.empty frontier
                         fresh = Set.difference next active
                     in close (Set.union active fresh) fresh
               needed = close directUsed directUsed
               toSeed = Set.intersection needed seedable
               visit state nm
                 | Set.member nm state.done || Set.member nm state.visiting || not (Set.member nm toSeed) = state
                 | otherwise = case Map.lookup nm byName of
                     Nothing -> state
                     Just { cls } ->
                       let st1 = foldl visit (state { visiting = Set.insert nm state.visiting }) (baseDeps cls)
                           acc = st1.acc
                           prov = (runCheckStepSeq (checkClassStep true check staticBlock acc cls)).env
                           defs' = case Map.lookup cls.name prov.defs of
                             Just entry -> Map.insert cls.name entry acc.defs
                             Nothing -> acc.defs
                           acc1 = acc { defs = defs' }
                           acc2 = case Scope.findValue cls.name prov, Scope.findValue cls.name acc1 of
                             Just pb, Just old -> Scope.putValue acc1 cls.name (pb { at = old.at, assigned = old.assigned })
                             Just pb, Nothing -> Scope.putValue acc1 cls.name (pb { assigned = false })
                             _, _ -> acc1
                       in st1 { acc = acc2, done = Set.insert nm st1.done }
           in if Set.isEmpty toSeed then env
              else (foldl visit { acc: env, done: Set.empty, visiting: Set.empty } (map (_.name <<< _.cls) allClasses)).acc

seedQueriesCore :: Boolean -> Context -> Array Stmt -> CheckStep { env :: Context, initializers :: Map.Map Int Typed }
seedQueriesCore useFork env statements =
  if Set.isEmpty activeQueries && Set.isEmpty forward then CheckDone { env, initializers: Map.empty }
  else if Set.isEmpty activeQueries && Set.isEmpty captures then
    let seedOrder = forwardOrder forward statements
        provEnv = env { cold = env.cold { inferOnly = true, suppressSuggestions = true } }
        prov = foldl inferFunctionOnly provEnv seedOrder
        retain ctx name = case Scope.findValue name prov of
          Just binding | binding.storage == "function" -> Scope.putValue ctx name binding
          _ -> ctx
    in CheckDone { env: foldl retain env forward, initializers: Map.empty }
  else case A.findLastIndex queried statements of
      Nothing -> CheckDone { env, initializers: Map.empty }
      Just i ->
        let prefix = A.take (i + 1) statements
            roots = Set.union activeQueries forward
            seedOrder = forwardOrder roots statements
            stmtAt = case _ of
              Var at _ _ _ _ -> Just at
              Function at _ _ _ _ _ _ -> Just at
              _ -> Nothing
            stmtName = case _ of
              Var _ _ nm _ _ -> Just nm
              Function _ nm _ _ _ _ _ -> Just nm
              _ -> Nothing
            seedNames = Set.fromFoldable (A.mapMaybe stmtName seedOrder)
            seedAts = Set.fromFoldable (A.mapMaybe stmtAt seedOrder)
            sourceSeedOrder = A.filter (\s -> case stmtAt s of
              Just at -> Set.member at seedAts
              Nothing -> false) prefix
            -- Ensure source order respects all direct dependencies within `sourceSeedOrder`
            -- (i.e. no statement references a binding declared later in `sourceSeedOrder`).
            orderedCleanly = A.length sourceSeedOrder == A.length seedOrder && go Set.empty 0
              where
              go seen idx = case A.index sourceSeedOrder idx of
                Nothing -> true
                Just s ->
                  let nm = stmtName s
                      laterSeed = Set.difference seedNames (case nm of
                        Just n -> Set.insert n seen
                        Nothing -> seen)
                      directRefs = (queryStmtRefs s).refs
                  in if Set.isEmpty (Set.intersection directRefs laterSeed) then
                       go (case nm of
                         Just n -> Set.insert n seen
                         Nothing -> seen) (idx + 1)
                     else false
            rootsCovered = A.all (\r -> Set.member r seedNames) (Set.toUnfoldable roots :: Array String)
            analysis = queryDependencyInfo statements sourceSeedOrder
            otherCollectNames = foldl (\acc s -> case s of
              Var _ _ nm TInfer _ | not (Set.member nm seedNames) -> Set.insert nm acc
              Function _ nm _ _ TInfer _ _ | not (Set.member nm seedNames) -> Set.insert nm acc
              Destructure _ pat _ _ -> foldl (\a b -> if Set.member b.name seedNames then a else Set.insert b.name a) acc (bindings pat)
              _ -> acc) Set.empty prefix
            otherVarNames = foldl (\acc s -> case s of
              Var _ _ nm _ _ | not (Set.member nm seedNames) -> Set.insert nm acc
              _ -> acc) Set.empty prefix
            otherClassNames = foldl (\acc s -> case s of
              Class cls | not (Set.member cls.name seedNames) -> Set.insert cls.name acc
              _ -> acc) Set.empty prefix
            seedHasMissing = A.any (\s -> case s of
              Var _ _ _ _ (Missing _) -> true
              _ -> false) sourceSeedOrder
            hasIfInPrefix = A.any (\s -> case s of
              If _ _ _ -> true
              _ -> false) prefix
            prefixWrites = assignments prefix
            canSeedDirectly = Set.isEmpty forwardFns && rootsCovered && orderedCleanly
              && not analysis.hasQuery && not seedHasMissing && not hasIfInPrefix
              && Set.isEmpty (Set.intersection analysis.transRefs otherCollectNames)
              && Set.isEmpty (Set.intersection analysis.transRefs otherVarNames)
              && Set.isEmpty (Set.intersection analysis.transRefs otherClassNames)
              && Set.isEmpty (Set.intersection seedNames prefixWrites)
            isPureDecl = case _ of
              Block [] -> true
              Alias _ _ _ _ _ -> true
              ImportAlias _ -> true
              Class cls -> A.null cls.staticBlocks
              Function _ _ _ _ _ _ _ -> true
              Var _ "const" _ _ _ -> true
              _ -> false
            allWrites _ = if i + 1 == A.length statements then prefixWrites else assignments statements
            canCacheBlock = canSeedDirectly
              && case env.cold.cycle, env.cold.generator of
                   Nothing, Nothing -> true
                   _, _ -> false
              && Set.isEmpty (allWrites unit)
              && not (A.any (\s -> case Expando.assignment s of
                   Just _ -> true
                   Nothing -> false) statements)
              && A.all isPureDecl prefix
              && Set.isEmpty (Set.intersection analysis.transRefs otherVarNames)
            cacheableVar = case _ of
              Var at "const" name TInfer value -> case value of
                Missing _ -> Nothing
                Binary _ _ "," _ _ -> Nothing
                Arrow _ _ _ _ spec _ | spec.ownsNewTarget -> Nothing
                _ -> Just { at, name, value }
              _ -> Nothing
            simpleSeedParam p = not (inferred p.ty) && case p.pattern of
              Nothing -> true
              Just (Binary _ _ "=" (Identifier _ _) _) -> true
              Just (Binary _ _ "=" _ _) -> false
              Just _ -> true
            publicSeedParams ps = map adjust ps
              where
              required q = not q.optional && not q.rest
              adjust p = case p.pattern of
                Just (Binary _ _ "=" (Identifier _ _) _) ->
                  let trailing = not (A.any (\q -> q.at > p.at && required q) ps)
                  in p { pattern = Nothing, ty = optional (not trailing) p.ty, optional = trailing }
                _ -> p
            fastSeedScope scope = case _ of
              Var at "const" name TInfer value@(Arrow aStart ns ps result spec _)
                | not (inferred result) && not (tupleHint result) && not spec.generator
                , A.all simpleSeedParam ps && A.null (Expando.exprSites value) ->
                  let closure = if spec.ownsNewTarget
                                then bind scope at "function" name (Scope.provisional spec ns ps result) true
                                else bind scope at "const" name (Scope.provisional spec ns ps result) false
                      outer = let closed = Scope.closureScope closure aStart
                              in closed { cold = closed.cold { sameFlowFns = Set.empty } }
                      ty = Scope.captureParametersLeave outer ns ns (publicSeedParams ps) result
                  in Just (statementWithInitializer (Just (ok ty)) (startFlow scope []) (Var at "const" name TInfer value)).env
              Function at name ns ps result spec _
                | not spec.overload && not (inferred result) && not (tupleHint result)
                , not spec.signature.generator && A.all simpleSeedParam ps ->
                  case Scope.findValue name scope of
                    Just b | b.at == at, TObject fields <- b.ty, A.any isCall fields -> Nothing
                    _ ->
                      let outer = Scope.closureScope scope (-1)
                          ty = Scope.captureParametersLeave outer ns ns (publicSeedParams ps) result
                      in Just (bind scope at "function" name ty true)
              _ -> Nothing
            extraTargets = A.filter (\s -> case s of
              Destructure _ pat _ _ -> A.any (\b -> Set.member b.name roots) (bindings pat)
              Var at _ nm TInfer _ -> Set.member nm roots && not (Set.member at seedAts)
              Function at nm _ _ TInfer _ _ -> Set.member nm roots && not (Set.member at seedAts)
              _ -> false) prefix
            collectInfo = if A.null extraTargets then analysis else queryDependencyInfo statements (sourceSeedOrder <> extraTargets)
            selectiveCollect = not collectInfo.hasQuery && Set.isEmpty prefixWrites
            neededVarNames = Set.union roots collectInfo.transRefs
            isOverloadImpl scope = case _ of
              Function at name _ _ _ spec _ | not spec.overload
                , Just published <- Scope.findValue name scope
                , published.storage == "function" && published.at /= at && A.elem at published.repeated -> true
              _ -> false
            runSeeded acc stmt
              | isOverloadImpl acc.scope stmt = acc
              | otherwise = case fastSeedScope acc.scope stmt of
                  Just nextEnv -> acc { scope = nextEnv }
                  Nothing -> case cacheableVar stmt of
                    Just v | canCacheBlock ->
                      let typed = (checkVarInitializer acc.scope acc.scope v.at "const" v.name TInfer true v.value).checked
                          next = statementWithInitializer (Just typed) (startFlow acc.scope []) stmt
                      in { scope: next.env, initializers: Map.insert v.at typed acc.initializers }
                    _ ->
                      let sEnv = if canCacheBlock then acc.scope
                                 else acc.scope { cold = acc.scope.cold { inferOnly = true, suppressSuggestions = true } }
                          nextEnv = (statement (startFlow sEnv []) stmt).env
                      in { scope: if canCacheBlock then nextEnv else nextEnv { cold = acc.scope.cold }, initializers: acc.initializers }
            isExitStmt = case _ of
              Return _ _ -> true
              Throw _ -> true
              Block xs -> A.any isExitStmt xs
              _ -> false
            isEmptyStmt = case _ of
              Block xs -> A.all isEmptyStmt xs
              _ -> false
            isCleanCollect stmt ownNames cleanNames =
              let deps = Set.difference (Set.intersection (queryStmtRefs stmt).refs seedNames) ownNames
              in Set.isEmpty (Set.difference deps cleanNames)
            collect acc stmt = case stmt of
              Var at _ name TInfer _ ->
                if (selectiveCollect || Set.isEmpty activeQueries) && not (Set.member name neededVarNames) then acc
                else
                  let nextEnv = case fastSeedScope acc.scope stmt of
                        Just ne -> ne
                        Nothing -> (statement (startFlow acc.scope []) stmt).env
                      clean = isCleanCollect stmt (Set.singleton name) acc.cleanNames
                  in { scope: nextEnv
                     , ran: if clean then Set.insert at acc.ran else acc.ran
                     , cleanNames: if clean then Set.insert name acc.cleanNames else acc.cleanNames }
              Function at name _ _ TInfer _ _ | Set.member name env.cold.queries ->
                if isOverloadImpl acc.scope stmt then
                  acc { ran = Set.insert at acc.ran, cleanNames = Set.insert name acc.cleanNames }
                else
                  let nextEnv = case fastSeedScope acc.scope stmt of
                        Just ne -> ne
                        Nothing -> (statement (startFlow acc.scope []) stmt).env
                      clean = isCleanCollect stmt (Set.singleton name) acc.cleanNames
                  in { scope: nextEnv
                     , ran: if clean then Set.insert at acc.ran else acc.ran
                     , cleanNames: if clean then Set.insert name acc.cleanNames else acc.cleanNames }
              Destructure _ pat _ _ ->
                let patNames = map _.name (bindings pat)
                in if Set.isEmpty activeQueries && not (A.any (\nm -> Set.member nm neededVarNames) patNames) then acc
                   else
                     let nextEnv = (statement (startFlow acc.scope []) stmt).env
                         ownSet = Set.fromFoldable patNames
                         clean = isCleanCollect stmt ownSet acc.cleanNames
                     in { scope: nextEnv
                        , ran: acc.ran
                        , cleanNames: if clean then Set.union ownSet acc.cleanNames else acc.cleanNames }
              If { at, expr } yes no | A.any isExitStmt yes && A.all isEmptyStmt no ->
                let cond = guardValue acc.scope at expr [] false
                in acc { scope = branchResult at cond acc.scope expr false }
              If { at, expr } yes no | A.all isEmptyStmt yes && A.any isExitStmt no ->
                let cond = guardValue acc.scope at expr [] false
                in acc { scope = branchResult at cond acc.scope expr true }
              _ -> acc
            inferFunction scope stmt =
              if isOverloadImpl scope stmt then scope
              else case fastSeedScope scope stmt of
                Just nextEnv -> nextEnv
                Nothing -> (statement (startFlow scope []) stmt).env
            finishSeed done =
              let provisional = done.scope
                  publish acc name = case Map.lookup (queryKey name) provisional.defs of
                    Just binding ->
                      let qk = queryKey name
                          ld = case binding of
                            AliasBody _ _ _ lvl _ | lvl > 0 -> Set.insert qk acc.localDefs
                            _ -> acc.localDefs
                      in { defs: Map.insert qk binding acc.defs, localDefs: ld }
                    _ -> acc
                  retain acc name = case Scope.findValue name provisional of
                    Just binding | binding.storage == "function" ->
                      Scope.putValue acc name binding
                    Just binding | binding.storage == "const", Set.member name captures
                      , Just prior <- Scope.findValue name acc, prior.at == binding.at ->
                        Scope.putValue acc name (prior { declared = binding.ty, arrayState = binding.arrayState })
                    _ -> acc
                  pub = foldl publish { defs: env.defs, localDefs: env.localDefs } env.cold.queries
                  retEnv = foldl retain (env { defs = pub.defs, localDefs = pub.localDefs }) roots
              in { env: retEnv
                 , initializers: done.initializers }
            -- Group mutually independent cacheable queried `const` initializers
            -- into parallel dependency waves when `useFork` is enabled, applying
            -- the computed types in exact source order.
            canParSeed = useFork && canSeedDirectly && canCacheBlock
              && A.length sourceSeedOrder >= 2
              && Set.size seedNames == A.length sourceSeedOrder
            runSeedWaves acc rem =
              if A.null rem then CheckDone acc
              else
                let remNames = Set.fromFoldable (A.mapMaybe stmtName rem)
                    isReady s =
                      let own = case stmtName s of
                            Just nm -> Set.delete nm remNames
                            Nothing -> remNames
                      in Set.isEmpty (Set.intersection (queryStmtRefs s).refs own)
                    split = A.partition isReady rem
                    wave = split.yes
                    rest = split.no
                in if A.null wave then CheckDone (foldl runSeeded acc rem)
                   else
                     let parVars = A.mapMaybe (\s ->
                           if isOverloadImpl acc.scope s then Nothing
                           else case fastSeedScope acc.scope s of
                             Just _ -> Nothing
                             Nothing -> cacheableVar s) wave
                     in if A.length parVars < 2 then
                          runSeedWaves (foldl runSeeded acc wave) rest
                        else
                          let scopeSnap = acc.scope
                              thunks = map (\v -> \_ ->
                                let t = (checkVarInitializer scopeSnap scopeSnap v.at "const" v.name TInfer true v.value).checked
                                in { at: v.at, ty: t.ty, errors: t.errors }) parVars
                              applyWave results =
                                let byAt = A.foldl (\m r -> Map.insert r.at { ty: r.ty, errors: r.errors } m) Map.empty results
                                    stepOne st stmt = case cacheableVar stmt of
                                      Just v | Just typed <- Map.lookup v.at byAt ->
                                        let next = statementWithInitializer (Just typed) (startFlow st.scope []) stmt
                                        in { scope: next.env, initializers: Map.insert v.at typed st.initializers }
                                      _ -> runSeeded st stmt
                                in foldl stepOne acc wave
                          in CheckForkSeeds thunks (\results -> runSeedWaves (applyWave results) rest)
        in if canParSeed then
             mapStep finishSeed (runSeedWaves { scope: env, initializers: Map.empty } sourceSeedOrder)
           else
             let done =
                   if canSeedDirectly then foldl runSeeded { scope: env, initializers: Map.empty } sourceSeedOrder
                   else
                     let provEnv = env { cold = env.cold { inferOnly = true, suppressSuggestions = true } }
                         collected = if Set.isEmpty activeQueries && Set.isEmpty captures then { scope: provEnv, ran: Set.empty, cleanNames: Set.empty }
                                     else foldl collect { scope: provEnv, ran: Set.empty, cleanNames: Set.empty } prefix
                         captured = collected.scope
                         allRan = A.all (\s -> case stmtAt s of
                           Just at -> Set.member at collected.ran
                           Nothing -> false) seedOrder
                         prov =
                           if Set.isEmpty forward && allRan && not analysis.hasQuery then captured
                           else foldl (\sc s -> case stmtAt s of
                             Just at | Set.member at collected.ran && not analysis.hasQuery -> sc
                             _ -> inferFunction sc s) captured seedOrder
                     in { scope: prov, initializers: Map.empty }
             in CheckDone (finishSeed done)
  where
  -- Conservatively check whether a statement references a `typeof` query
  -- and collect all local identifier/type names it mentions.
  queryStmtRefs stmt =
    let hasQType = case _ of
          TQuery _ _ _ -> true
          TNamed _ _ args -> A.any (hasQType <<< _.ty) args
          TArray t -> hasQType t
          TReadonlyArray t -> hasQType t
          TTuple _ ts -> A.any hasQType ts
          TSlot _ _ _ _ t -> hasQType t
          TUnion ts -> A.any hasQType ts
          TIntersection ts -> A.any hasQType ts
          TObject fs -> A.any (\f -> hasQType f.ty || case f.kind of
            ComputedKey _ k -> hasQType k
            ComputedMethod k -> hasQType k
            IndexKey _ k -> hasQType k
            AccessorKey a -> hasQType a.key || hasQType a.write
            _ -> false) fs
          TFunction tps ps ret ->
            hasQType ret || A.any (\p -> hasQType p.ty) ps || A.any (\tp -> hasQType tp.constraint || hasQType tp.defaultType) tps
          TConditional _ a b c d -> hasQType a || hasQType b || hasQType c || hasQType d
          TMapped m -> hasQType m.keys || hasQType m.rename || hasQType m.value
          TKeyOf t -> hasQType t
          TIndexed _ a b -> hasQType a || hasQType b
          TTemplate _ ps -> A.any (hasQType <<< _.ty) ps
          TInstantiation t args -> hasQType t || A.any (hasQType <<< _.ty) args
          TInference _ _ c -> hasQType c
          TPredicate _ _ _ _ t -> hasQType t
          _ -> false
        refsInT t acc = case t of
          TNamed _ nm args -> foldl (\s a -> refsInT a.ty s) (Set.insert nm acc) args
          TArray x -> refsInT x acc
          TReadonlyArray x -> refsInT x acc
          TTuple _ ts -> foldl (flip refsInT) acc ts
          TSlot _ _ _ _ x -> refsInT x acc
          TUnion ts -> foldl (flip refsInT) acc ts
          TIntersection ts -> foldl (flip refsInT) acc ts
          TObject fs -> foldl (\s f ->
            let s1 = refsInT f.ty s
            in case f.kind of
              ComputedKey _ k -> refsInT k s1
              ComputedMethod k -> refsInT k s1
              IndexKey _ k -> refsInT k s1
              AccessorKey a -> refsInT a.write (refsInT a.key s1)
              _ -> s1) acc fs
          TFunction tps ps ret ->
            foldl (\s tp -> refsInT tp.defaultType (refsInT tp.constraint s))
              (foldl (\s p -> refsInT p.ty s) (refsInT ret acc) ps) tps
          TConditional _ a b c d -> refsInT d (refsInT c (refsInT b (refsInT a acc)))
          TMapped m -> refsInT m.value (refsInT m.rename (refsInT m.keys acc))
          TKeyOf x -> refsInT x acc
          TIndexed _ a b -> refsInT b (refsInT a acc)
          TTemplate _ ps -> foldl (\s p -> refsInT p.ty s) acc ps
          TInstantiation x args -> foldl (\s a -> refsInT a.ty s) (refsInT x acc) args
          TInference _ _ c -> refsInT c acc
          TPredicate _ _ _ _ x -> refsInT x acc
          _ -> acc
        scanExpr e st = case e of
          Identifier _ nm -> st { refs = Set.insert nm st.refs }
          Member _ o _ -> scanExpr o st
          Index _ o k -> scanExpr k (scanExpr o st)
          Call _ fn targs args ->
            let st1 = foldl (\s a -> s { q = s.q || hasQType a.ty, refs = refsInT a.ty s.refs }) (scanExpr fn st) targs
            in foldl (flip scanExpr) st1 args
          New _ fn targs args ->
            let st1 = foldl (\s a -> s { q = s.q || hasQType a.ty, refs = refsInT a.ty s.refs }) (scanExpr fn st) targs
            in foldl (flip scanExpr) st1 args
          Cast _ inner ty -> scanExpr inner (st { q = st.q || hasQType ty, refs = refsInT ty st.refs })
          Satisfies _ inner ty -> scanExpr inner (st { q = st.q || hasQType ty, refs = refsInT ty st.refs })
          Instantiation _ inner targs ->
            let st1 = foldl (\s a -> s { q = s.q || hasQType a.ty, refs = refsInT a.ty s.refs }) st targs
            in scanExpr inner st1
          Unary _ _ inner -> scanExpr inner st
          Binary _ _ _ l r -> scanExpr r (scanExpr l st)
          Conditional _ c t f -> scanExpr f (scanExpr t (scanExpr c st))
          ArrayLit _ xs -> foldl (flip scanExpr) st xs
          ObjectLit _ ps -> foldl (\s p ->
            let s0 = case p.keyExpr of
                  Just ke -> scanExpr ke s
                  Nothing -> s
            in scanExpr p.value (s0 { q = s0.q || hasQType p.computed, refs = refsInT p.computed s0.refs })) st ps
          Spread _ x -> scanExpr x st
          Optional x -> scanExpr x st
          Chain _ _ x -> scanExpr x st
          Template _ tpl -> foldl (flip scanExpr) st tpl.values
          Arrow _ tps ps ret _ body ->
            let st1 = st { q = st.q || hasQType ret || A.any (hasQType <<< _.ty) ps || A.any (\tp -> hasQType tp.constraint || hasQType tp.defaultType) tps
                         , refs = foldl (\s tp -> refsInT tp.defaultType (refsInT tp.constraint s)) (foldl (\s p -> refsInT p.ty s) (refsInT ret st.refs) ps) tps }
                st2 = foldl (\s p -> case p.pattern of
                  Just pat -> scanExpr pat s
                  Nothing -> s) st1 ps
            in foldl (flip scanStmt) st2 body
          ClassExpr _ cls -> scanClass cls st
          _ -> st
        scanClass cls st =
          let st1 = case cls.baseExpression of
                Just be -> scanExpr be st
                Nothing -> st
              st2 = foldl (\s m ->
                let s0 = case m.keyExpr of
                      Just ke -> scanExpr ke s
                      Nothing -> s
                in scanExpr m.value (s0 { q = s0.q || hasQType m.ty || hasQType m.computed || hasQType m.indexKey
                                        , refs = refsInT m.indexKey (refsInT m.computed (refsInT m.ty s0.refs)) })) st1 cls.members
              st3 = foldl (\s b -> foldl (flip scanStmt) s b.body) st2 cls.staticBlocks
          in st3 { q = st3.q || hasQType cls.parent || A.any hasQType cls.implements || A.any (\tp -> hasQType tp.constraint || hasQType tp.defaultType) cls.params
                 , refs = foldl (\s tp -> refsInT tp.defaultType (refsInT tp.constraint s))
                            (foldl (\s t -> refsInT t s) (refsInT cls.parent st3.refs) cls.implements) cls.params }
        scanStmt s st = case s of
          Alias _ _ tps tyArg _ ->
            st { q = st.q || hasQType tyArg.ty || A.any (\tp -> hasQType tp.constraint || hasQType tp.defaultType) tps
               , refs = foldl (\r tp -> refsInT tp.defaultType (refsInT tp.constraint r)) (refsInT tyArg.ty st.refs) tps }
          Var _ _ _ ty expr ->
            scanExpr expr (st { q = st.q || hasQType ty, refs = refsInT ty st.refs })
          Function _ _ tps ps ret _ body ->
            let st1 = st { q = st.q || hasQType ret || A.any (hasQType <<< _.ty) ps || A.any (\tp -> hasQType tp.constraint || hasQType tp.defaultType) tps
                         , refs = foldl (\r tp -> refsInT tp.defaultType (refsInT tp.constraint r)) (foldl (\r p -> refsInT p.ty r) (refsInT ret st.refs) ps) tps }
                st2 = foldl (\r p -> case p.pattern of
                  Just pat -> scanExpr pat r
                  Nothing -> r) st1 ps
            in foldl (flip scanStmt) st2 body
          Class cls -> scanClass cls st
          Destructure _ pat ty expr ->
            scanExpr expr (scanExpr pat (st { q = st.q || hasQType ty, refs = refsInT ty st.refs }))
          Expression e -> scanExpr e st
          Return _ e -> scanExpr e st
          Throw e -> scanExpr e st
          If c t f -> foldl (flip scanStmt) (foldl (flip scanStmt) (scanExpr c.expr st) t) f
          Block xs -> foldl (flip scanStmt) st xs
          Try b mbCatch fb ->
            let st1 = foldl (flip scanStmt) st b
                st2 = case mbCatch of
                  Just cc -> foldl (flip scanStmt) (scanExpr cc.init (st1 { q = st1.q || hasQType cc.ty, refs = refsInT cc.ty st1.refs })) cc.body
                  Nothing -> st1
            in foldl (flip scanStmt) st2 fb
          Loop ini c upd b ->
            let st1 = foldl (flip scanStmt) st ini
            in foldl (flip scanStmt) (scanExpr upd (scanExpr c.expr st1)) b
          ForEach _ _ _ rhs ini target b ->
            foldl (flip scanStmt) (scanExpr target (foldl (flip scanStmt) (scanExpr rhs st) ini)) b
          Switch d cs -> foldl (\s' c -> foldl (flip scanStmt) (scanExpr c.test s') c.body) (scanExpr d st) cs
          Labelled _ _ inner -> scanStmt inner st
          _ -> st
    in scanStmt stmt { q: false, refs: Set.empty }

  -- Conservatively check whether any statement in `targets` can reach a
  -- `typeof` query (directly or through a local alias/function/var/class),
  -- and collect all transitively referenced local declaration names.
  queryDependencyInfo allStmts targets =
    let declName = case _ of
          Alias _ nm _ _ _ -> Just nm
          Var _ _ nm _ _ -> Just nm
          Function _ nm _ _ _ _ _ -> Just nm
          Class cls -> Just cls.name
          _ -> Nothing
        stmtByName = foldl (\m s -> case s of
          Destructure _ pat _ _ -> foldl (\m2 b -> Map.insertWith (<>) b.name [s] m2) m (bindings pat)
          _ -> case declName s of
            Just nm -> Map.insertWith (<>) nm [s] m
            Nothing -> m) Map.empty allStmts
        initInfos = map queryStmtRefs targets
        initHasQ = A.any _.q initInfos
        initRefs = foldl (\acc info -> Set.union acc info.refs) Set.empty initInfos
        closeRefs queue visited hasQ = case A.uncons queue of
          Nothing -> { hasQuery: hasQ, transRefs: visited }
          Just { head, tail }
            | Set.member head visited -> closeRefs tail visited hasQ
            | otherwise ->
                let vis' = Set.insert head visited
                in case Map.lookup head stmtByName of
                     Nothing -> closeRefs tail vis' hasQ
                     Just stmts ->
                       let dInfo = foldl (\acc s ->
                             let r = queryStmtRefs s
                             in { q: acc.q || r.q, refs: Set.union acc.refs r.refs }) { q: false, refs: Set.empty } stmts
                           nextQ = hasQ || dInfo.q
                           addRefs = A.filter (\r -> not (Set.member r vis')) (Set.toUnfoldable dInfo.refs :: Array String)
                       in closeRefs (addRefs <> tail) vis' nextQ
    in closeRefs (Set.toUnfoldable initRefs :: Array String) Set.empty initHasQ
  activeQueries =
    if Set.isEmpty env.cold.queries then Set.empty
    else
      let addIfQueried acc nm = if Set.member nm env.cold.queries then Set.insert nm acc else acc
      in foldl (\acc s -> case s of
        Var _ _ nm TInfer _ -> addIfQueried acc nm
        Function _ nm _ _ TInfer _ _ -> addIfQueried acc nm
        Destructure _ pat _ _ -> foldl (\a b -> addIfQueried a b.name) acc (bindings pat)
        _ -> acc) Set.empty statements
  inferFunctionOnly scope stmt = case stmt of
    Function at name _ _ _ spec _ | not spec.overload
      , Just published <- Scope.findValue name scope
      , published.storage == "function" && published.at /= at && A.elem at published.repeated -> scope
    _ -> (statement (startFlow scope []) stmt).env
  constLaterInfo =
    if A.length statements < 2 then { map: Map.empty, lastIdx: 0 }
    else foldlWithIndex (\idx acc s -> case s of
      Var _ "const" name TInfer _ -> case Scope.findValue name env of
        Just b | b.storage == "const" && b.level == env.level && inferred b.ty ->
          { map: Map.insert name b.at acc.map, lastIdx: idx }
        _ -> acc
      _ -> acc) { map: Map.empty, lastIdx: 0 } statements
  later at name = case Map.lookup name constLaterInfo.map of
    Just cat -> cat > at
    Nothing -> false
  captures =
    if constLaterInfo.lastIdx <= 0 || Map.isEmpty constLaterInfo.map then Set.empty
    else laterConstantsIn (Map.keys constLaterInfo.map) later (A.take constLaterInfo.lastIdx statements)
  forwardFns = if A.length statements < 2 then Set.empty else forwardReferences statements
  forward = Set.union captures forwardFns
  queried = case _ of
    Var _ _ _ _ (Missing _) -> false
    Var _ _ name TInfer _ -> Set.member name activeQueries || Set.member name captures
    Destructure _ pattern _ _ -> A.any (\b -> Set.member b.name activeQueries) (bindings pattern)
    Function _ name _ _ TInfer _ _ -> Set.member name activeQueries || Set.member name forward
    _ -> false

startFlow :: Context -> Array Diagnostic -> Flow
startFlow env errors = { env, writtenField: Nothing, errors, returns: [], yields: [], exits: false, unreachable: false, reportedUnreachable: false, breaks: Map.empty, continues: Map.empty, writes: false }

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
  in case Scope.findValue fact.owner env of
    Just binding | path expr && binding.storage == "const" && binding.fn == env.fn
      , TObject fields <- resolve env.defs binding.ty
      , Just field <- fieldNamed fact.name fields
      , field.optional
      , NamedKey <- field.kind ->
          let present f = if sameField f field then f { optional = false } else f
              local = binding { ty = TObject (map present fields) }
          in Scope.putValue env fact.owner local
    _ -> env

statement :: Flow -> Stmt -> Flow
statement flow stmt = statementWithInitializer Nothing flow stmt

exprMentionsName :: String -> Expr -> Boolean
exprMentionsName target = goExpr
  where
  goExpr = case _ of
    Literal _ _ _ -> false
    Identifier _ n -> n == target
    Template _ tpl -> A.any goExpr tpl.values
    TemplateObject _ -> false
    ObjectLit _ ps -> A.any (\p -> goExpr p.value || maybe false goExpr p.keyExpr || goTy p.computed) ps
    Spread _ e -> goExpr e
    ArrayLit _ xs -> A.any goExpr xs
    Optional e -> goExpr e
    Chain _ _ e -> goExpr e
    Member _ e _ -> goExpr e
    Index _ a b -> goExpr a || goExpr b
    ClassExpr _ _ -> true
    New _ fn ts args -> goExpr fn || A.any (goTy <<< _.ty) ts || A.any goExpr args
    Call _ fn ts args -> goExpr fn || A.any (goTy <<< _.ty) ts || A.any goExpr args
    Unary _ _ e -> goExpr e
    Binary _ _ _ a b -> goExpr a || goExpr b
    Conditional _ c a b -> goExpr c || goExpr a || goExpr b
    Arrow _ ns ps ret _ body ->
      goTy ret
        || A.any (\p -> goTy p.ty || maybe false goExpr p.pattern) ps
        || A.any (\n -> goTy n.constraint || goTy n.defaultType) ns
        || A.any goStmt body
    Cast _ e t -> goExpr e || goTy t
    Satisfies _ e t -> goExpr e || goTy t
    Instantiation _ e ts -> goExpr e || A.any (goTy <<< _.ty) ts
    Missing _ -> false
  goStmt = case _ of
    Var _ _ _ t e -> goTy t || goExpr e
    Destructure _ pat t e -> goExpr pat || goTy t || goExpr e
    Class _ -> true
    Function _ _ ns ps ret _ body ->
      goTy ret
        || A.any (\p -> goTy p.ty || maybe false goExpr p.pattern) ps
        || A.any (\n -> goTy n.constraint || goTy n.defaultType) ns
        || A.any goStmt body
    ImportAlias _ -> false
    Alias _ _ ns t _ -> goTy t.ty || A.any (\n -> goTy n.constraint || goTy n.defaultType) ns
    Return _ e -> goExpr e
    Expression e -> goExpr e
    Block xs -> A.any goStmt xs
    If c t f -> goExpr c.expr || A.any goStmt t || A.any goStmt f
    Loop ini c upd b -> A.any goStmt ini || goExpr c.expr || goExpr upd || A.any goStmt b
    ForEach _ _ _ pat ini col b -> goExpr pat || A.any goStmt ini || goExpr col || A.any goStmt b
    Switch e cs -> goExpr e || A.any (\c -> goExpr c.test || A.any goStmt c.body) cs
    Try b mc f ->
      A.any goStmt b
        || maybe false (\c -> goTy c.ty || goExpr c.init || A.any goStmt c.body) mc
        || A.any goStmt f
    Throw e -> goExpr e
    Labelled _ _ s -> goStmt s
    Jump _ _ _ -> false
  goTy = case _ of
    TQuery _ nm _ -> nm == target
    TArray t -> goTy t
    TReadonlyArray t -> goTy t
    TTuple _ ts -> A.any goTy ts
    TSlot _ _ _ _ t -> goTy t
    TNamed _ _ ts -> A.any (goTy <<< _.ty) ts
    TInstantiation t ts -> goTy t || A.any (goTy <<< _.ty) ts
    TKeyOf t -> goTy t
    TIndexed _ a b -> goTy a || goTy b
    TConditional _ a b c d -> goTy a || goTy b || goTy c || goTy d
    TInference _ _ t -> goTy t
    TMapped m -> goTy m.keys || goTy m.rename || goTy m.value
    TUnion ts -> A.any goTy ts
    TIntersection ts -> A.any goTy ts
    TObject fs -> A.any (\f -> goTy f.ty) fs
    TPredicate _ _ _ _ t -> goTy t
    TFunction ns ps r ->
      goTy r
        || A.any (goTy <<< _.ty) ps
        || A.any (\n -> goTy n.constraint || goTy n.defaultType) ns
    TTemplate _ parts -> A.any (goTy <<< _.ty) parts
    _ -> false

checkVarInitializer :: Context -> Context -> Int -> String -> String -> Type -> Boolean -> Expr -> { checked :: Typed, rawTy :: Maybe Type }
checkVarInitializer readEnv env at storage name target present value =
  let plain r = { checked: r, rawTy: Nothing }
      alreadyDeclared = storage == "var" && case Scope.findValue name readEnv of
        Just b -> b.fn == readEnv.fn && b.at /= at && not (inferred b.declared)
        Nothing -> false
  in case value of
  Arrow start ns ps result spec body | inferred target ->
    let closure = bind env at storage name (Scope.provisional spec ns ps result) false
    in plain (functionValue false closure (Recursion.enter spec.self (Just {at, name})) Assignment at target start ns ps result spec body)
  ClassExpr _ cls | inferred target ->
    let result = classExpression check staticBlock
          { target, evaluate: assertionValue, binding: Just { at, storage, name } }
          (readEnv { initializing = at }) cls
    in plain (result { errors = parameterErrors readEnv.defs cls.params <> result.errors })
  New _ (ClassExpr _ cls) [] _ | inferred target ->
    let prov = (runCheckStepSeq (checkClassStep true check staticBlock (readEnv { level = readEnv.level + 1, defs = Map.delete cls.name readEnv.defs }) cls)).env
        preBound = case Map.lookup cls.name prov.defs of
          Just (AliasBody [] instTy _ _ _) -> bind readEnv at storage name instTy false
          _ -> readEnv
    in plain (check (preBound { initializing = at }) Assignment at target value)
  New _ callee [] _ | inferred target ->
    let preBound = if alreadyDeclared || not (exprMentionsName name value) || exprMentionsName name callee then readEnv else
          let calleeTy = resolve readEnv.defs (infer readEnv callee).ty
              fixedInst = case calleeTy of
                TObject fs | [f] <- A.filter isConstruct fs, TFunction [] _ ret <- f.ty
                  , not (inferred ret) && not (isAny ret) -> Just (returnValue ret)
                _ -> Nothing
          in case fixedInst of
               Just rt -> bind readEnv at storage name rt false
               Nothing -> readEnv
    in plain (check (preBound { initializing = at }) Assignment at target value)
  Binary _ _ "=" lhs@(Member _ _ _) _ | inferred target
    , not alreadyDeclared
    , exprMentionsName name value
    , Just path <- Scope.accessPath readEnv lhs
    , Just lhsTy <- Scope.pathType readEnv path
    , not (inferred lhsTy) && not (isAny lhsTy) ->
      let preBound = bind readEnv at storage name lhsTy false
      in plain (check (preBound { initializing = at }) Assignment at target value)
  Call _ callee [] _ | inferred target ->
    let preWithObj = if alreadyDeclared || not (exprMentionsName name value) || exprMentionsName name callee then readEnv else
          let preBound = case callee of
                Member _ (Identifier _ "Object") "freeze" -> readEnv
                _ ->
                  let calleeTy = resolve readEnv.defs (infer readEnv callee).ty
                      fixedRet = case calleeTy of
                        TFunction [] _ ret | not (inferred ret) && not (isAny ret) -> Just (returnValue ret)
                        TObject fs | [f] <- A.filter isCall fs, TFunction [] _ ret <- f.ty
                          , not (inferred ret) && not (isAny ret) -> Just (returnValue ret)
                        _ -> Nothing
                  in case fixedRet of
                       Just rt -> bind readEnv at storage name rt false
                       Nothing -> readEnv
          in case value of
            Call _ (Member _ (Identifier _ "Object") "freeze") [] [ObjectLit _ ps]
              | A.any (\p -> case p.value of
                  Arrow _ _ _ _ _ _ -> true
                  _ -> false) ps ->
                let fields = A.mapMaybe (\p ->
                      if p.name /= "" && p.accessor == "" && not (isSpread p.value) then
                        case p.value of
                          Arrow _ ns ps' ret _ _
                            | not (inferred ret) && A.all (not <<< inferred <<< _.ty) ps' ->
                              Just { at: p.at, numeric: p.numeric, kind: ReadonlyKey, name: p.name, optional: false, ty: TFunction ns ps' ret }
                          Arrow _ _ _ _ _ _ -> Nothing
                          _ ->
                            let r = check (readEnv { initializing = at }) Assignment p.at TInfer p.value
                            in if A.null r.errors then Just { at: p.at, numeric: p.numeric, kind: ReadonlyKey, name: p.name, optional: false, ty: r.ty } else Nothing
                      else Nothing) ps
                in if A.null fields then preBound else bind preBound at storage name (TObject fields) false
            _ -> preBound
        raw = expressionWith (Just {at, name}) (preWithObj { initializing = at }) target value
    in { checked: raw { ty = returnValue raw.ty }, rawTy: Just raw.ty }
  -- The result of void is known before evaluating its
  -- operand. Its reads can still violate the temporal dead
  -- zone, but inference does not depend on their types.
  Unary _ "void" _ | inferred target ->
    let current = if exprMentionsName name value then bind readEnv at storage name TUndefined false else readEnv
    in plain (check (current { initializing = at }) Assignment at target value)
  -- A qualified default can alias a purely ambient type.
  -- Only an erased namespace lacks the root value entirely.
  Member _ _ _ | name == "default", Just path <- defaultName at value
    , memberDef path env.defs ->
      let read = check (readEnv { initializing = at }) Assignment at target value
      in plain (case read.errors of
        [{code: 2708}] -> ok TInfer
        [{code: 2339}] -> read { ty = TInfer }
        _ -> read)
  _ | present -> plain (check (readEnv { initializing = at }) Assignment at target value)
    | storage == "const" -> plain (invalid (diagnostic at 1155 "'const' declarations must be initialized."))
    | otherwise -> plain (ok TAny)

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

isReportableUnreachable :: Stmt -> Boolean
isReportableUnreachable = case _ of
  Function _ _ _ _ _ _ _ -> false
  Alias _ _ _ _ _ -> false
  ImportAlias _ -> false
  Class cls | cls.ambient -> false
  Var _ "var" _ _ (Missing _) -> false
  Var _ storage _ _ _ | Scope.isEnum storage || storage == "ambient" || storage == "ambient-let" || storage == "ambient-fn" || storage == "ambient-var" -> false
  Expression (Missing _) -> false
  Expression (Unary _ op _) | op == "default" || op == "export=" || CU.take 17 op == "enum-initializer:" -> false
  Block xs -> A.any isReportableUnreachable xs
  _ -> true

stmtStart :: Stmt -> Int
stmtStart = case _ of
  Return at _ -> at
  Throw e -> max 0 (first e - 1)
  Jump at _ _ -> at
  Expression e -> first e
  Var at _ _ _ _ -> max 0 (at - 1)
  Destructure _ pat _ _ -> max 0 (first pat - 1)
  Class cls -> max 0 (cls.at - 1)
  If { at } _ _ -> max 0 (at - 1)
  Loop init { at } _ _ -> case A.head init of
    Just s -> stmtStart s
    Nothing -> max 0 (at - 1)
  ForEach _ at _ _ _ _ _ -> max 0 (at - 1)
  Switch e _ -> max 0 (first e - 2)
  Try attempt _ _ -> case A.head attempt of
    Just s -> max 0 (stmtStart s - 2)
    Nothing -> 0
  Block stmts -> case A.head stmts of
    Just s -> stmtStart s
    Nothing -> 0
  Labelled at _ _ -> at
  _ -> 0

statementWithInitializer :: Maybe Typed -> Flow -> Stmt -> Flow
statementWithInitializer initializer incoming0 stmt =
  let incoming =
        if not incoming0.env.cold.allowUnreachableCode
           && incoming0.unreachable
           && not incoming0.reportedUnreachable
           && not incoming0.env.cold.inferOnly
           && isReportableUnreachable stmt
        then incoming0
          { errors = A.snoc incoming0.errors (diagnostic (stmtStart stmt) 7027 "Unreachable code detected.")
          , reportedUnreachable = true
          }
        else incoming0
  in statementWithInitializerBody initializer incoming stmt

isTrivialValidType :: Type -> Boolean
isTrivialValidType = case _ of
  TInfer -> true
  TVoid -> true
  TAny -> true
  TUnknown -> true
  TNever -> true
  TNull -> true
  TUndefined -> true
  TString -> true
  TNumber -> true
  TBoolean -> true
  TBigInt -> true
  TSymbol -> true
  TNonPrimitive -> true
  TNonNullUnknown -> true
  TLiteral _ _ -> true
  TArray t -> isTrivialValidType t
  TReadonlyArray t -> isTrivialValidType t
  _ -> false

fieldReadOrEnv :: Maybe WrittenField -> Context -> Expr -> Context
fieldReadOrEnv Nothing env _ = env
fieldReadOrEnv (Just field) env e = fieldRead env field e

isCandidateAliasExpr :: Expr -> Boolean
isCandidateAliasExpr = case _ of
  Call _ _ _ _ -> true
  Chain _ _ _ -> true
  Binary _ _ op _ _ -> op == "&&" || op == "||" || op == "===" || op == "!==" || op == "==" || op == "!=" || op == "in" || op == "instanceof"
  Unary _ "!" _ -> true
  _ -> false

intersectTagAliases :: Map.Map Int Scope.AccessPath -> Map.Map Int Scope.AccessPath -> Map.Map Int Scope.AccessPath
intersectTagAliases a b
  | Map.isEmpty a = a
  | Map.isEmpty b = Map.empty
  | otherwise = Map.filterWithKey (\k _ -> Map.member k b) a

withIntersectedTags :: Context -> Context -> Context
withIntersectedTags base other
  | Map.isEmpty base.cold.tagAliases = base
  | otherwise =
      let next = intersectTagAliases base.cold.tagAliases other.cold.tagAliases
      in if Map.size next == Map.size base.cold.tagAliases then base
         else base { cold = base.cold { tagAliases = next } }

tagAliasesChanged :: Context -> Context -> Boolean
tagAliasesChanged a b =
  if Map.isEmpty a.cold.tagAliases then false
  else Map.size b.cold.tagAliases < Map.size a.cold.tagAliases
       || not (Map.size (intersectTagAliases a.cold.tagAliases b.cold.tagAliases) == Map.size a.cold.tagAliases)

typeErrorsIn :: Context -> Definitions -> Type -> Array Diagnostic
typeErrorsIn env defs ty = if env.cold.suppressSuggestions then typeErrorsNoSuggest defs ty else typeErrors defs ty

statementWithInitializerBody :: Maybe Typed -> Flow -> Stmt -> Flow
statementWithInitializerBody _ incoming (Expression (Binary at rightAt "," left right)) =
  statement (commaLeft incoming at rightAt left) (Expression right)
-- The receiver and its comma prefix run before the right hand side.
statementWithInitializerBody _ incoming (Expression (Binary start pos "=" (Member at obj@(Binary _ _ "," _ _) key) rhs)) =
  statement (commaPrefix incoming obj) (Expression (Binary start pos "=" (Member at (lastOperand obj) key) rhs))
statementWithInitializerBody _ incoming (Expression (Binary start pos "=" (Index at obj@(Binary _ _ "," _ _) key) rhs)) =
  statement (commaPrefix incoming obj) (Expression (Binary start pos "=" (Index at (lastOperand obj) key) rhs))
statementWithInitializerBody Nothing incoming stmt@(Var site _ _ ann value@(Binary _ _ "," _ _)) =
  let env = incoming.env
      done = commaPrefix (incoming { env = env { initializing = site } }) value
      -- The assignment concerns the result of the entire expression.
      -- Pass a contextual signature to an arrow before checking its body.
      checked = check done.env Assignment site ann (lastOperand value)
      next = done { env = done.env { initializing = env.initializing }, yields = incoming.yields }
  in statementWithInitializer (Just checked) next stmt
statementWithInitializerBody _ incoming (If test@{ expr: Binary at rightAt "," left right } yes no) =
  statement (commaLeft incoming at rightAt left) (If (test { expr = right }) yes no)
statementWithInitializerBody initializer incoming stmt =
  let prevWritten = incoming.writtenField
      before = case prevWritten of
        Just _ -> incoming { writtenField = Nothing }
        Nothing -> incoming
      env = before.env
      flow = case env.cold.generator of
        Just g | not g.explicit -> before { yields = appendArr before.yields (Generators.collect check expression env stmt) }
        _ -> before
  in case stmt of
    ImportAlias _ -> flow
    Alias at name names { ty } true ->
      let checked = declarationParameters env.defs name names
          local = env { defs = parameters env.defs checked.params
                      , localDefs = foldl (\s p -> Set.insert p.name s) env.localDefs checked.params }
      in flow { errors = appendArr flow.errors (checked.errors <> varianceErrors env.defs true name checked.params ty <> interfaceErrors local at name ty) }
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
          lookup root = case Scope.findValue root env of
            Just b | not (A.null env.reads), Just (AliasBody _ shape site _ _) <- lookupDef (queryKey root) env.defs
              , b.at == site -> Just shape
            Just b | not (inferred b.ty) -> Just b.ty
            _ -> Nothing
          next = if Set.isEmpty env.cold.queries then env else case Map.lookup name env.defs of
            Just (AliasBody ps body pos level false) | pos == at ->
              let closed = captureQueries lookup body
              in if sameTypeRef closed body then env
                 else env { defs = Map.insert name (AliasBody ps closed pos level false) env.defs }
            _ -> env
      in flow { env = next, errors = appendArr flow.errors (parameterErrors env.defs names <> varianceErrors env.defs false name names ty <> cycle <> (if isTrivialValidType ty then [] else Scope.checkNames env validation (\scope -> typeErrorsIn env scope ty))) }
    Class cls ->
      let checked = declarationParameters env.defs cls.name cls.params
          result = checkClass check staticBlock env (cls { params = checked.params })
      in flow { errors = appendArr flow.errors (appendArr checked.errors result.errors), env = result.env
              , writes = flow.writes || not (A.null cls.staticBlocks) }
    Var _ storage _ _ _ | Scope.isEnum storage -> flow
    Expression (Unary at op value) | CU.take 17 op == "enum-initializer:" ->
      let rest = CU.drop 17 op
          checked = infer env value
          stringLit = case resolve env.defs checked.ty of
            TLiteral raw TString -> Just raw
            TEnumMember _ _ { literal: Just raw } TString -> Just raw
            _ -> Nothing
          refinedEnv = case stringLit, CU.indexOf (Pattern ":") rest of
            Just raw, Just idx ->
              let owner = CU.take idx rest
                  memberKey = CU.drop (idx + 1) rest
                  updateMember f = case f.ty of
                    TEnumMember o k info _ | f.name == memberKey ->
                      f { ty = TEnumMember o k (info { literal = Just raw }) TString }
                    _ -> f
                  updateUnion = case _ of
                    TEnumMember o k info _ | k == memberKey ->
                      TEnumMember o k (info { literal = Just raw }) TString
                    other -> other
                  env1 = case Scope.findValue owner env of
                    Just b@{ ty: TObject fs } ->
                      let nextTy = TObject (map updateMember fs)
                      in Scope.putValue env owner (b { ty = nextTy, declared = nextTy })
                    _ -> env
                  env2 = case Map.lookup owner env1.defs of
                    Just (AliasBody ps (TUnion members) pos lvl iface) ->
                      env1 { defs = Map.insert owner (AliasBody ps (TUnion (map updateUnion members)) pos lvl iface) env1.defs }
                    _ -> env1
              in env2
            _, _ -> env
          isStrLit = case stringLit of
            Just _ -> true
            Nothing -> false
          issues = if isStrLit || assignable env.defs checked.ty TNumber then []
                   else [diagnostic at 18033 ("Type '" <> describeType (widen checked.ty) <>
                     "' is not assignable to type 'number' as required for computed enum member values.")]
      in flow { env = refinedEnv, errors = appendArr flow.errors (appendArr checked.errors issues) }
    Var at storage name annotation (Missing _) | storage == "ambient" || storage == "ambient-let" || storage == "ambient-fn" ->
      let issues
            | storage == "ambient-fn" = ambientErrors at name annotation
            | inferred annotation = [Implicit.variable at name "any"]
            | otherwise = []
          annErrs = if isTrivialValidType annotation then [] else Scope.checkNames env env.defs (\defs -> typeErrorsIn env defs annotation)
      in flow { errors = appendArr flow.errors (appendArr issues annErrs) }
    Destructure storage pattern annotation value ->
      let res = destructureWithSource check inferInputs env storage pattern annotation value
          result = res.scope
          finalVal = lastOperand value
          cleared = invalidateReads result.env finalVal
          published = publishWrite result.env cleared finalVal res.source
          hasEmbeddedWrite = A.length cleared.reads /= A.length result.env.reads
            || A.length published.reads /= A.length cleared.reads
            || Map.size cleared.cold.tagAliases /= Map.size result.env.cold.tagAliases
            || case finalVal of
                 Binary _ _ op _ _ -> assignmentOperator op
                 _ -> false
      in flow { env = published, errors = appendArr flow.errors result.errors, writes = flow.writes || hasEmbeddedWrite }
    Var at storage name annotation value ->
      stmtVar initializer prevWritten flow at storage name annotation value
    Function at name names ps result spec _ | spec.overload ->
      if env.cold.inferOnly then flow
      else
        let declared = TFunction names ps result
        in flow { errors = appendArr flow.errors (ambientErrors at name declared <> typeErrorsIn env env.defs declared) }
    Function at name names ps result spec body ->
      let info = spec.signature { dynamicThis = true }
          outer = Scope.closureScope env (-1)
      in case Scope.findValue name env of
        Just published | published.storage == "function", published.at /= at, A.elem at published.repeated ->
          if env.cold.inferOnly then flow
          else
            let fn = signature Nothing Assignment true outer Nothing at info names ps result body TInfer
                errors = Overloads.implementation (expandRest env.defs) env.defs at (A.cons published.at published.repeated) published.declared fn.ty
            in flow { errors = appendArr flow.errors (appendArr fn.errors errors) }
        _ ->
          let outerSig = if env.cold.inferOnly && Set.member name env.cold.expandoOwners
                         then outer { cold = outer.cold { inferOnly = false } }
                         else outer
              fn = signature Nothing Assignment true outerSig (Recursion.enter (Just {at, name}) Nothing) at info names ps result body TInfer
              fnTy = captureFunctionQueries env at name fn.ty
          in flow { env = bind env at "function" name fnTy true, errors = appendArr flow.errors fn.errors }
    Return at value -> stmtReturn prevWritten flow at value
    -- An export assignment can refer to an interface or type alias,
    -- which the export resolver erases. Only runtime bindings are read.
    Expression (Unary _ op (Identifier at name)) | op == "default" || op == "export=" ->
      case Scope.findValue name env of
        Just binding ->
          let issues = accessErrors env at name binding true
              -- An export assignment can precede a lexical declaration,
              -- but still observes whether the value has been assigned.
              reads = if op == "export=" then A.filter (\d -> d.code == 2454) issues else issues
          in flow { errors = appendArr flow.errors reads }
        Nothing -> flow
    Expression (Binary _ _ "=" lhs rhs) | assignmentPattern lhs ->
      let result = assignment check inferReturn (\ctx -> writable ctx "=") env lhs rhs
      in flow { env = forgetTarget (invalidateReads result.env rhs) lhs, errors = appendArr flow.errors result.result.errors, writes = true, writtenField = Nothing }
    Expression value -> stmtExpression prevWritten flow value
    Switch subject clauses -> checkSwitch flow subject clauses
    Try attempt handler cleanup -> checkTry flow attempt handler cleanup
    Block body -> stmtBlock flow stmt body
    Throw value -> flow { errors = appendArr flow.errors (infer env value).errors, exits = true, unreachable = true }
    Labelled at name nested ->
      let repeated = case Map.lookup name env.cold.labels of
            Just prior | prior.fn == env.fn -> [diagnostic at 1114 ("Duplicate label '" <> name <> "'.")]
            _ -> []
          target = { fn: env.fn, iteration: iteration nested }
          local = env { cold = env.cold { labels = Map.insert name target env.cold.labels } }
          result = statement (startFlow local repeated) nested
          paths = joinPaths (normal result) (Map.lookup name result.breaks)
      in flow { env = maybeProject env paths, errors = appendArr flow.errors result.errors, writes = flow.writes || result.writes
              , yields = appendArr flow.yields result.yields, returns = appendArr flow.returns result.returns, exits = flow.exits || noPath paths
              , unreachable = flow.unreachable || (result.unreachable && isNothing (Map.lookup name result.breaks))
              , breaks = addBreaks flow (Map.delete name result.breaks)
              , continues = addContinues flow (Map.delete name result.continues) }
    Jump at stop label ->
      let invalidJump = if stop then diagnostic at 1105 "A 'break' statement can only be used within an enclosing iteration or switch statement."
                        else diagnostic at 1104 "A 'continue' statement can only be used within an enclosing iteration statement."
          invalidLabel = if stop then diagnostic at 1116 "A 'break' statement can only jump to a label of an enclosing statement."
                         else diagnostic at 1115 "A 'continue' statement can only jump to a label of an enclosing iteration statement."
          issue | label == "" && env.fn == 0 = invalidJump
                | env.fn == 0 || known = invalidLabel
                | otherwise = diagnostic at 1107 "Jump target cannot cross function boundary."
          known = case Map.lookup label env.cold.labels of
            Just target -> target.fn == env.fn
            Nothing -> false
          valid = if label == "" then env.cold.loop == env.fn || (stop && env.cold.switchDepth == env.fn)
                  else case Map.lookup label env.cold.labels of
                    Just target -> target.fn == env.fn && (stop || target.iteration)
                    Nothing -> false
      in if not valid then flow { errors = A.snoc flow.errors issue }
         else flow { exits = true, unreachable = true
                   , breaks = if stop then addBreaks flow (Map.singleton label env) else flow.breaks
                   , continues = if stop then flow.continues else addContinues flow (Map.singleton label env) }
    Loop init cond step body -> stmtLoop flow init cond step body
    ForEach mode at storage target declarations collection body -> stmtForEach flow stmt mode at storage target declarations collection body
    If cond yes no -> stmtIf flow cond yes no

stmtVar :: Maybe Typed -> Maybe WrittenField -> Flow -> Int -> String -> String -> Type -> Expr -> Flow
stmtVar initializer prevWritten flow at storage name annotation value =
      let env = flow.env
          present = case value of
            Missing _ -> false
            _ -> true
          isBuiltinVal nm = case Scope.findValue nm env of
            Nothing -> true
            Just b -> b.level < 0 || b.storage == "ambient" || (b.at < 0 && b.storage == "import")
          symbol = storage == "const" && case value of
            Call _ (Identifier _ "Symbol") _ _ -> isBuiltinVal "Symbol"
            Call _ (Member _ (Identifier _ "Symbol") "for") _ _ -> isBuiltinVal "Symbol"
            _ -> false
          annotationIssues = if isTrivialValidType annotation then [] else Scope.checkNames env env.defs (\defs -> typeErrorsIn env defs annotation)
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
          -- Block-scoped variable annotations cross a statement block,
          -- matching TS's `isTypeParameterPossiblyReferenced` (`ast.IsBlock`).
          -- Only insert `@inBlock` when the annotation can actually reference
          -- an in-scope local type/parameter or `this`, avoiding pointer churn
          -- on `env.defs` for ordinary concrete annotations.
          needsBlockMark =
            env.fn > 0 && not (inferred target) && not (Map.member "@inBlock" env.defs)
              && (not (Set.isEmpty env.localDefs) || Map.member "this" env.defs)
              && mayReferTo (\n -> n == "this" || Set.member n env.localDefs || (CU.take 6 n == "@enum#" && Set.member ("@val#" <> CU.drop 6 n) env.localDefs)) target
          initRes = case initializer of
            Just prechecked -> { checked: prechecked, rawTy: Nothing }
            Nothing ->
              let envForInit = if needsBlockMark then env { defs = Map.insert "@inBlock" (Parameter TNever) env.defs } else env
                  readEnvForInit = case prevWritten of
                    Just field -> fieldRead envForInit field value
                    Nothing -> envForInit
              in checkVarInitializer readEnvForInit envForInit at storage name target present value
          checked = initRes.checked
          mayBeFixedVar = case _, _ of
            Cast _ _ _, _ -> true
            _, TLiteral _ _ -> true
            _, TUnion _ -> true
            _, TNamed _ _ _ -> true
            _, _ -> false
          ty = if invalidReference then TAny
               else if not (inferred annotation) then annotation
               else if symbol then TUnique at ""
               else if (case checked.ty of
                    TUnique _ _ -> true
                    _ -> false) then TSymbol
               else if storage == "const" || storage == "ambient" || (mayBeFixedVar value checked.ty && Scope.fixedArgument env value) then checked.ty
               else if isAny checked.ty && not (A.null checked.errors) then TInfer
               else
                 let isStaticFreshOf = case _ of
                       Member _ owner prop -> case Scope.accessPath env owner >>= Scope.pathType env of
                         Just ownerTy -> case fieldsOfMember env.defs prop ownerTy >>= readField prop of
                           Just { kind: ClassProperty _ _ info } -> info.isStatic && info.readonly
                           _ -> false
                         Nothing -> false
                       _ -> false
                     isStaticFresh = isStaticFreshOf value
                     allFresh e = case e of
                       Literal _ _ _ -> true
                       Unary _ op (Literal _ _ _) -> op == "-" || op == "+"
                       Template _ _ -> true
                       Identifier _ "undefined" -> true
                       Conditional _ _ y n -> allFresh y && allFresh n
                       Binary _ _ op l r | op == "||" || op == "??" -> allFresh l && allFresh r
                       _ | isStaticFreshOf e -> true
                       _ -> case Scope.literalOrigin env e of
                         Just source -> Syntax.widens source
                         Nothing -> case e of
                           Member _ _ _ -> case Scope.accessPath env e >>= Scope.pathType env of
                             Just (TEnumMember _ _ _ _) -> true
                             _ -> false
                           Index _ _ _ -> case Scope.accessPath env e >>= Scope.pathType env of
                             Just (TEnumMember _ _ _ _) -> true
                             _ -> false
                           _ -> false
                     isFreshExpr = case value of
                       Conditional _ _ yes no -> allFresh yes && allFresh no
                       Binary _ _ op a b | op == "||" || op == "??" -> allFresh a && allFresh b
                       _ -> false
                     widenFreshUnion = case _ of
                       TUnion ts -> union (map widen ts)
                       other -> widen other
                 in case checked.ty of
                   TNull -> TAny
                   TUndefined -> TAny
                   TArray TNever -> TArray TAny
                   -- Inferred mutable members are widened on object creation.
                   -- A surviving singleton property carries a literal constraint.
                   TLiteral _ _ | isStaticFresh -> widen checked.ty
                   TLiteral _ _ | Just source <- Scope.literalOrigin env value
                     , Syntax.widens source -> widen checked.ty
                   TLiteral _ _ | Member _ _ _ <- value -> checked.ty
                   TLiteral _ _ | Index _ _ _ <- value -> checked.ty
                   TUnion _ | isFreshExpr -> widenFreshUnion checked.ty
                   _ -> widen checked.ty
          -- Repeated var declarations share their first declaration.
          -- Later declarations still undergo the ordinary type comparison.
          implicit
            | present || not (inferred annotation) = []
            | storage == "const" = [Implicit.variable at name "any"]
            | storage == "ambient-var", Just b <- Scope.findValue name env, b.at == at =
                [Implicit.variable at name "any"]
            | otherwise = []
          circular = if inferred annotation then Recursion.callback (\n -> map _.ty (Scope.findValue n env)) at name value else []
          ambient = if storage == "ambient" && inferred annotation then ambientReferenceErrors env.defs value checked.ty else []
          issues = annotationIssues <> checked.errors <> ambient <> implicit <> circular
          decl = if fixedBinding env storage annotation value then { env, errors: [] }
                 else
                   let isLiteralChoice = case _ of
                         TLiteral _ _ -> true
                         TUnion ts -> A.any (case _ of
                           TLiteral _ _ -> true
                           _ -> false) ts
                         _ -> false
                       origin = case ty of
                         TLiteral _ _ | not (inferred annotation) || Scope.fixedArgument env value -> FixedLiteral
                         _ | storage == "const" && not (inferred annotation) && isLiteralChoice (resolve env.defs annotation) -> FixedLiteral
                         _ | (storage == "const" || storage == "ambient") && inferred annotation && LiteralOrigin.fresh env value ty -> FreshLiteral
                         _ -> InferredLiteral
                   in Scope.declareVariable (not (inferred annotation)) origin env at storage name ty (present || definite value || storage == "ambient-var")
          scope = case env.cold.cycle of
            Just cycle | inferred annotation ->
              decl.env { cold = decl.env.cold { cycle = Just (Recursion.initializer (bindingAt env) at name value cycle) } }
            _ -> decl.env
          active = if present then Scope.initialize scope at name annotation checked else scope
          published = Evolving.begin at name annotation value active
          final = lastOperand value
          updated = case conditionalWrites published final of
            Just changedScope -> Just changedScope
            Nothing -> Evolving.update infer published final
          assigned = case final, updated of
            Binary _ _ "=" (Identifier pos key) _, Nothing
              | Just b <- Scope.findValue key env, not (beforeDeclaration env pos b), key /= name ->
                  let nextTy = if A.null checked.errors then Scope.assignedTypeValidated env.defs b.declared checked
                               else Scope.assignedType env.defs b.declared checked
                  in Just (Scope.refined published key (b { assigned = true, ty = nextTy }))
            _, _ -> updated
          beforeWrite = fromMaybe published assigned
          cleared = invalidateReads beforeWrite final
          after = publishWrite beforeWrite cleared final checked
          linked =
            if storage /= "const" || not (A.null checked.errors) then after
            else case value of
              Member _ _ _ | inferred annotation -> Scope.aliasTag after at value
              Index _ _ _ | inferred annotation -> Scope.aliasTag after at value
              Call _ _ _ _ ->
                let candTy = case initRes.rawTy of
                      Just rt -> rt
                      Nothing -> checked.ty
                in case candTy of
                  TPredicate _ _ _ false _ ->
                    if inferred annotation || sameType (resolve after.defs annotation) TBoolean
                    then Scope.recordAlias after at value candTy
                    else after
                  _ | isNothing initRes.rawTy
                    , inferred annotation || sameType (resolve after.defs annotation) TBoolean
                    , sameType (resolve after.defs checked.ty) TBoolean ->
                      let rt = (testValue env value).ty
                      in case rt of
                        TPredicate _ _ _ false _ -> Scope.recordAlias after at value rt
                        _ -> after
                  _ -> after
              _ | isCandidateAliasExpr value
                , inferred annotation || sameType (resolve after.defs annotation) TBoolean ->
                  Scope.recordAlias after at value checked.ty
              _ -> after
      in flow { errors = appendArr flow.errors (appendArr issues decl.errors), env = linked
              , writes = flow.writes || changed assigned || A.length cleared.reads /= A.length published.reads
                      || Map.size cleared.cold.tagAliases /= Map.size published.cold.tagAliases
                      || (storage == "var" && present && env.level /= env.cold.fnLevel) }

stmtReturn :: Maybe WrittenField -> Flow -> Int -> Expr -> Flow
stmtReturn prevWritten flow at value =
      let env = flow.env
          checked = case value of
            Missing _ | Just g <- env.cold.generator, not g.explicit -> ok TVoid
            Missing _ | env.cold.constructorFn == env.fn -> ok TUndefined
            _ | env.cold.constructorFn == env.fn ->
              let actual = check env Assignment at (readValue env at "this").ty value
                  incompatible d = A.elem d.code [2322, 2353, 2739, 2740, 2741]
              in if A.any incompatible actual.errors then actual { errors = A.cons (diagnostic at 2409
                    "Return type of constructor signature must be assignable to the instance type of the class.") actual.errors }
                 else actual
            -- An inferred generator completion may carry only callback
            -- inputs. Extra return fields belong to the inferred value.
            ObjectLit _ _ | Just g <- env.cold.generator, not g.explicit
              , TObject _ <- env.cold.returnHint, openResult env.cold.returnHint -> inferInputs env env.cold.returnHint value
            _ | env.cold.async -> asyncReturn env at value
            _ | not (inferred env.cold.returnHint) -> inferReturn env env.cold.returnHint value
            -- Keep a selected predicate for a possible forwarding return.
            -- Other results use the ordinary boolean or void value below.
            Call _ _ _ _ | inferred env.cold.result, Nothing <- env.cold.generator -> testValue (fieldReadOrEnv prevWritten env value) value
            Conditional _ _ _ _ | not (inferred env.cold.result) ->
              let checkCond scope expr = case expr of
                    Conditional start cond yes no ->
                      let test = guardValue scope start cond [Expression yes] false
                          a = checkCond (branchResult start test scope cond true) yes
                          b = checkCond (branchResult start test scope cond false) no
                      in { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
                    other -> check scope Assignment (first other) env.cold.result other
              in checkCond (fieldReadOrEnv prevWritten env value) value
            ObjectLit _ _ | not (inferred env.cold.result) && not env.cold.explicitResult ->
              let res = check (fieldReadOrEnv prevWritten env value) Assignment (-1) env.cold.result value
              in res { errors = map (\d -> if d.at < 0 then d { at = at } else d) res.errors }
            ArrayLit _ _ | not (inferred env.cold.result) && not env.cold.explicitResult ->
              let res = check (fieldReadOrEnv prevWritten env value) Assignment (-1) env.cold.result value
              in res { errors = map (\d -> if d.at < 0 then d { at = at } else d) res.errors }
            _ -> check (fieldReadOrEnv prevWritten env value) Assignment at env.cold.result value
          recur = Recursion.returns (bindingAt env) env.cold.cycle value checked.ty
          needsKeep = case value of
            Missing _ -> false
            _ | env.cold.explicitResult && not (inferred env.cold.result || tupleHint env.cold.result) && isNothing env.cold.generator -> false
            _ -> case recur.ty of
              TLiteral _ _ -> true
              TEnumMember _ _ _ _ -> true
              TUnion _ -> true
              _ -> false
          keep = needsKeep && (Scope.fixedArgument env value
            || (case value, recur.ty of
                  Conditional _ _ yes no, TLiteral _ _ -> Scope.fixedArgument env yes || Scope.fixedArgument env no
                  _, _ -> false)
            || (not (inferred env.cold.returnHint) && not (assignable env.defs (widen recur.ty) env.cold.returnHint)))
          evidence = case value of
            Missing _ -> { ty: TUndefined, keep: false, bare: true, fresh: false }
            ObjectLit _ props -> { ty: recur.ty, keep, bare: false, fresh: not (A.any (isSpread <<< _.value) props) }
            _ -> { ty: recur.ty, keep, bare: false, fresh: false }
      in flow { errors = appendArr flow.errors (appendArr checked.errors recur.errors), returns = A.snoc flow.returns evidence, exits = true, unreachable = true }

stmtExpression :: Maybe WrittenField -> Flow -> Expr -> Flow
stmtExpression prevWritten flow value =
      let env = flow.env
          checked = case value of
            Unary at op x | op == "yield" || op == "yield*" ->
              let suspended = (Generators.suspend check expression env TInfer true at op x).value
                  recur = Recursion.returns (bindingAt env) env.cold.cycle value suspended.ty
              in suspended { errors = appendArr suspended.errors recur.errors }
            _ -> testValue (fieldReadOrEnv prevWritten env value) value
          rhsUpdated = case value of
            Binary _ _ "=" (Identifier _ _) rhs -> conditionalWrites env rhs
            Binary _ _ op (Identifier _ _) rhs | logicalAssignment op ->
              map (joinContext env) (conditionalWrites env rhs)
            _ -> conditionalWrites env value
          baseEnv = fromMaybe env rhsUpdated
          fact = case value, checked.ty of
            Call _ callee _ _, TPredicate _ _ _ true _
              | not (A.any (\d -> d.at == first value && A.elem d.code [2349, 2554, 2555, 2769]) checked.errors) ->
              case assertionError baseEnv callee of
                Just d -> { env: baseEnv, errors: [d], writes: false }
                Nothing -> { env: applyPredicate baseEnv value true checked.ty, errors: [], writes: true }
            _, _ -> { env: baseEnv, errors: [], writes: false }
          evolving = Evolving.update infer baseEnv value
          next = case value of
            Binary _ _ op (Identifier at name) _ | op == "=" || logicalAssignment op -> case Scope.findValue name baseEnv of
              Just b | not (beforeDeclaration baseEnv at b) ->
                let evolvingScalar = op == "=" && isAny b.declared && baseEnv.fn == b.fn && case Map.lookup name baseEnv.cold.implicit of
                      Just src -> src.at == b.at
                      Nothing -> false
                    ty = if evolvingScalar && A.null checked.errors && not (isAny checked.ty)
                         then case checked.ty of
                           TArray TNever -> TArray TAny
                           t -> widen t
                         else if op == "=" && A.null checked.errors
                         then Scope.assignedTypeValidated baseEnv.defs b.declared checked
                         else Scope.assignedType baseEnv.defs b.declared checked
                in case evolving of
                  Just current -> current
                  Nothing ->
                    if b.assigned && (sameTypeRef ty b.ty || sameType ty b.ty)
                       && (Map.isEmpty baseEnv.cold.implicit || not (Map.member name baseEnv.cold.implicit) || Set.member name baseEnv.narrowed)
                    then baseEnv
                    else Scope.refined baseEnv name (b { assigned = true, ty = ty })
              _ -> baseEnv
            _ -> fromMaybe fact.env evolving
          writes = case value of
            Binary _ _ op (Identifier _ _) _ -> op == "=" || logicalAssignment op
            _ -> false
          cleared = invalidateReads next value
          published = publishWrite next cleared value checked
          changedReads = A.length cleared.reads /= A.length next.reads
            || A.length cleared.reads /= A.length published.reads
            || Map.size cleared.cold.tagAliases /= Map.size next.cold.tagAliases
          isStaticFalsy = case _ of
            Literal _ "false" TBoolean -> true
            Literal _ _ TNull -> true
            Literal _ _ TUndefined -> true
            Literal _ "0" TNumber -> true
            Literal _ "\"\"" TString -> true
            Literal _ "''" TString -> true
            Literal _ "0n" TBigInt -> true
            _ -> false
          neverExits = case value of
            Call _ _ _ args -> case checked.ty of
              TPredicate _ _ idx true target | A.null checked.errors && inferred target && A.null fact.errors ->
                case A.index args idx of
                  Just arg -> isStaticFalsy arg
                  Nothing -> false
              _ -> case checked.ty of
                TVoid -> false
                TUndefined -> false
                TNull -> false
                TBoolean -> false
                TNumber -> false
                TString -> false
                TSymbol -> false
                TBigInt -> false
                TObject _ -> false
                TArray _ -> false
                TReadonlyArray _ -> false
                TTuple _ _ -> false
                TFunction _ _ _ -> false
                TLiteral _ _ -> false
                TNever -> true
                _ -> case resolve env.defs checked.ty of
                  TNever -> true
                  _ -> false
            _ -> false
      in flow { env = published, writtenField = fieldWrite value checked
              , exits = flow.exits || neverExits
              , errors = appendArr flow.errors (appendArr (Optional.discarded value checked.errors) fact.errors)
              , writes = flow.writes || writes || fact.writes || changed rhsUpdated || changed evolving || changedReads }

stmtBlock :: Flow -> Stmt -> Array Stmt -> Flow
stmtBlock flow stmt body =
      let env = flow.env
          result = block (env { level = env.level + 1 }) body
          outside = Expando.merge (carryVars env result.env true stmt) result.env
          narrowedChanged = Set.size result.env.narrowed /= Set.size env.narrowed
            || A.length result.env.reads /= A.length env.reads
            || tagAliasesChanged env result.env
            || A.any (\g -> not (A.any (\h -> h.path == g.path && sameType h.ty g.ty) env.reads)) result.env.reads
            || A.any (\n -> case Scope.findValue n env, Scope.findValue n result.env of
                 Just x, Just y -> not (sameType x.ty y.ty)
                 _, _ -> true) (Set.toUnfoldable result.env.narrowed :: Array String)
      in flow { env = if result.writes || narrowedChanged then project outside result.env else outside
              , writes = flow.writes || result.writes
              , breaks = addBreaks flow result.breaks
              , continues = addContinues flow result.continues
              , errors = appendArr flow.errors result.errors, yields = appendArr flow.yields result.yields, returns = appendArr flow.returns result.returns, exits = flow.exits || result.exits, unreachable = flow.unreachable || result.unreachable }

stmtLoop :: Flow -> Array Stmt -> { at :: Int, expr :: Expr } -> Expr -> Array Stmt -> Flow
stmtLoop flow init { at, expr: testExpr } step body =
      let env = flow.env
          isDoWhile = case step of
            Missing pos | pos < 0 -> true
            _ -> false
          beforeTest = block (env { level = env.level + 1, cold = env.cold { loop = env.fn } }) init
          head = if isDoWhile then beforeTest else commaPrefix beforeTest testExpr
          condition = lastOperand testExpr
          baseEntry = loopEntry head.env [] (A.snoc body (Expression step))
          readsOrCalls targetName = go
            where
            go = case _ of
              Identifier _ n -> n == targetName
              Call _ _ _ _ -> true
              New _ _ _ _ -> true
              Unary _ _ e -> go e
              Binary _ _ _ a b -> go a || go b
              Conditional _ c a b -> go c || go a || go b
              Member _ e _ -> go e
              Index _ a b -> go a || go b
              Optional e -> go e
              Chain _ _ e -> go e
              Cast _ e _ -> go e
              Satisfies _ e _ -> go e
              Instantiation _ e _ -> go e
              ArrayLit _ xs -> A.any go xs
              ObjectLit _ ps -> A.any (\p -> go p.value || case p.keyExpr of
                Just k -> go k
                Nothing -> false) ps
              Template _ ts -> A.any go ts.values
              Spread _ e -> go e
              _ -> false
          hasContinue = A.any checkCont
            where
            checkCont = case _ of
              Jump _ false _ -> true
              Block xs -> A.any checkCont xs
              If _ a b -> A.any checkCont a || A.any checkCont b
              Switch _ cs -> A.any (A.any checkCont <<< _.body) cs
              Try a c f -> A.any checkCont a || fromMaybe false (map (A.any checkCont <<< _.body) c) || A.any checkCont f
              _ -> false
          lastStmt xs = case A.last xs of
            Just (Block inner) -> lastStmt inner
            other -> other
          backWrite = case step of
            Binary _ _ "=" (Identifier _ v) rhs -> Just { v, rhs }
            Missing _ | not (hasContinue body), Just (Expression (Binary _ _ "=" (Identifier _ v) rhs)) <- lastStmt body ->
              Just { v, rhs }
            _ -> Nothing
          entry0 = case backWrite of
            Just { v, rhs }
              | Set.member v head.env.narrowed, not (readsOrCalls v rhs)
              , Just b <- Scope.findValue v head.env, b.assigned, not (sameType b.ty b.declared) ->
                let rhsChecked = infer (Scope.restoreDeclared head.env v) rhs
                    stepTy = Scope.assignedType head.env.defs b.declared rhsChecked
                in if A.null rhsChecked.errors && not (sameType stepTy b.declared)
                   then Scope.refined baseEntry v (b { ty = union [b.ty, stepTy] })
                   else baseEntry
            _ -> baseEntry
          -- Verify loop-entry narrowing invariants via a bounded fixed point
          -- (1-2 passes) for pre-loop narrowed variables written inside the
          -- loop body/step (e.g. `while (...) { action = action.test(...); }`
          -- or `do { el = el.parentElement; } while (el !== null)`).
          entry =
            let writtenInLoop = if Set.isEmpty head.env.narrowed then Set.empty else assignments (A.snoc body (Expression step))
                cands = if Set.isEmpty writtenInLoop then [] else A.mapMaybe (\v ->
                  if Set.member v writtenInLoop then
                    case Scope.findValue v head.env, Scope.findValue v entry0 of
                      Just bPre, Just bBase
                        | bPre.assigned && bPre.at == bBase.at
                          && not (sameType bPre.ty bPre.declared)
                          && not (sameType bPre.ty bBase.ty)
                          && assignable head.env.defs bPre.ty bBase.ty -> Just { name: v, pre: bPre }
                      _, _ -> Nothing
                  else Nothing) (Set.toUnfoldable head.env.narrowed :: Array String)
                trialWith candEnv =
                  let tTest = if isDoWhile then { ty: TBoolean, errors: [] }
                              else Conditions.test candEnv at condition (testValue candEnv condition)
                      tScope = if isDoWhile then candEnv else narrowResult tTest candEnv condition true
                      tChecked = block tScope body
                      tFlows = joinPaths (normal tChecked) (Map.lookup "" tChecked.continues)
                      backEnv = case tFlows of
                        Nothing -> Nothing
                        Just afterBody ->
                          if isDoWhile then
                            let pref = commaPrefix (block afterBody []) testExpr
                                cChk = Conditions.test pref.env at condition (testValue pref.env condition)
                            in Just (narrowResult cChk pref.env condition true)
                          else case step of
                            Missing _ -> Just afterBody
                            _ -> Just (statement (startFlow afterBody []) (Expression step)).env
                  in { tTest, tChecked, backEnv }
                allStable backEnv pairs = case backEnv of
                  Nothing -> true
                  Just bEnv -> A.all (\p -> case Scope.findValue p.name bEnv of
                    Just bBack -> not (isAny bBack.ty) && assignable head.env.defs bBack.ty p.ty
                    Nothing -> false) pairs
            in if A.null cands then entry0
               else
                 let p1 = map (\c -> { name: c.name, binding: c.pre, ty: c.pre.ty }) cands
                     cand1 = foldl (\e p -> Scope.refined e p.name p.binding) entry0 p1
                     r1 = trialWith cand1
                 in if A.null r1.tTest.errors && A.null r1.tChecked.errors && allStable r1.backEnv p1 then cand1
                    else case r1.backEnv of
                      Nothing -> entry0
                      Just bEnv ->
                        let nextCand c = case Scope.findValue c.name bEnv of
                              Just bBack | not (isAny bBack.ty) ->
                                let widened = union [c.pre.ty, bBack.ty]
                                in if not (assignable head.env.defs c.pre.declared widened)
                                      && assignable head.env.defs widened c.pre.declared
                                   then Just { name: c.name, binding: c.pre { ty = widened }, ty: widened }
                                   else Nothing
                              _ -> Nothing
                            p2 = A.mapMaybe nextCand cands
                        in if A.null p2 then entry0
                           else
                             let cand2 = foldl (\e p -> Scope.refined e p.name p.binding) entry0 p2
                                 r2 = trialWith cand2
                             in if A.null r2.tTest.errors && A.null r2.tChecked.errors && allStable r2.backEnv p2 then cand2
                                else entry0
          test = if isDoWhile then { ty: TBoolean, errors: [] }
                 else Conditions.test entry at condition (testValue entry condition)
          condWritten = if isDoWhile then entry else fromMaybe entry (conditionalWrites entry condition)
          scope = if isDoWhile then entry else narrowResult test condWritten condition true
          checked = loopBody head.env scope testExpr step body
          stepFlows = joinPaths (normal checked) (Map.lookup "" checked.continues)
          stepScope = case stepFlows of
            Nothing -> scope
            Just afterBody ->
              let mergeVar name old = case Scope.findValue name afterBody of
                    Just recent | recent.at == old.at && recent.assigned ->
                      Just (if inferred old.declared || (isAny old.declared && Map.member name scope.cold.implicit)
                            then (if old.assigned then Evolving.merge old recent else recent)
                            else recent)
                    _ -> Just old
              in if Scope.sameBaseValues scope afterBody then
                   let upd locs name = case Scope.findValue name scope of
                         Just old -> case mergeVar name old of
                           Just v -> Map.insert name v locs
                           Nothing -> Map.delete name locs
                         Nothing -> locs
                       locs1 = foldlWithIndex (\name locs _ -> upd locs name) scope.locals afterBody.locals
                       locs2 = foldlWithIndex (\name locs _ ->
                         if Map.member name afterBody.locals then locs else upd locs name) locs1 scope.locals
                   in scope { locals = locs2 }
                 else
                   let baseM = Map.mapMaybeWithKey mergeVar scope.values
                       addExtra name m _ =
                         if Map.member name scope.values || Scope.isSpecialValue name then m
                         else case Map.lookup name scope.cold.ambientValues of
                           Just old -> case mergeVar name old of
                             Just v -> Map.insert name v m
                             Nothing -> m
                           Nothing -> m
                       extraM = foldlWithIndex addExtra (foldlWithIndex addExtra baseM afterBody.values) afterBody.locals
                       locs' = Map.mapMaybeWithKey mergeVar scope.locals
                   in scope { values = extraM, locals = locs' }
          doTestFlow = if isDoWhile then
              let base = case stepFlows of
                    Just afterBody -> afterBody
                    Nothing -> entry { cold = entry.cold { unreachableFn = entry.fn } }
                  prefixed = commaPrefix (block base []) testExpr
                  condChecked = Conditions.test prefixed.env at condition (testValue prefixed.env condition)
              in { env: prefixed.env, errors: prefixed.errors <> condChecked.errors, cond: condChecked }
            else { env: entry, errors: [], cond: test }
          update = if isDoWhile then ok TAny else infer stepScope step
          infinite = case condition of
            Missing _ -> true
            Literal _ "true" TBoolean -> true
            _ -> false
          initialized = carryVars env head.env true (Block init)
          afterInit = if head.writes then project initialized head.env else initialized
          rawOutside = carryVars afterInit checked.env false (Block body)
          falseExit = if infinite then Nothing
            else if isDoWhile then map (\_ -> narrowResult doTestFlow.cond doTestFlow.env condition false) stepFlows
            else Just (narrowResult test entry condition false)
          exitPaths = joinPaths falseExit (Map.lookup "" checked.breaks)
          outside = case exitPaths of
            Nothing -> rawOutside
            Just exited ->
              let carry name old = case old.arrayState, Scope.findValue name exited of
                    Scope.Ordinary, Just after | after.at == old.at ->
                      let assigned = old.assigned || after.assigned
                          narrowed = not (sameType after.ty old.ty) && assignable env.defs after.ty old.declared
                      in Just (old { assigned = assigned, ty = if narrowed || (not old.assigned && after.assigned) then after.ty else old.ty })
                    _, _ -> Just old
                  baseOut = if Scope.sameBaseValues rawOutside exited then
                      let upd locs name = case Scope.findValue name rawOutside of
                            Just old -> case carry name old of
                              Just v -> Map.insert name v locs
                              Nothing -> Map.delete name locs
                            Nothing -> locs
                          locs1 = foldlWithIndex (\name locs _ -> upd locs name) rawOutside.locals exited.locals
                          locs2 = foldlWithIndex (\name locs _ ->
                            if Map.member name exited.locals then locs else upd locs name) locs1 rawOutside.locals
                      in rawOutside { locals = locs2
                                    , narrowed = Set.union rawOutside.narrowed exited.narrowed }
                    else
                      let baseM = Map.mapMaybeWithKey carry rawOutside.values
                          addExtra name m _ =
                            if Map.member name rawOutside.values || Scope.isSpecialValue name then m
                            else case Map.lookup name rawOutside.cold.ambientValues of
                              Just old -> case carry name old of
                                Just v -> Map.insert name v m
                                Nothing -> m
                              Nothing -> m
                          extraM = foldlWithIndex addExtra (foldlWithIndex addExtra baseM exited.values) exited.locals
                          locs' = Map.mapMaybeWithKey carry rawOutside.locals
                      in rawOutside { values = extraM
                                    , locals = locs'
                                    , narrowed = Set.union rawOutside.narrowed exited.narrowed }
                  extraReads = A.filter (\g -> not (A.any (\h -> h.path == g.path) baseOut.reads)) exited.reads
              in if A.null extraReads then baseOut
                 else baseOut { reads = extraReads <> baseOut.reads }
          stepped = if checked.exits then Nothing else Evolving.update infer checked.env step
          loopEvolved base =
            let e1 = Evolving.loop base (fromMaybe checked.env stepped)
                e2 = case Map.lookup "" checked.continues of
                  Just c -> Evolving.loop e1 c
                  Nothing -> e1
            in case Map.lookup "" checked.breaks of
              Just b -> Evolving.loop e2 b
              Nothing -> e2
          writes = checked.writes || changed stepped || A.length entry.reads /= A.length head.env.reads
            || Map.size entry.cold.tagAliases /= Map.size head.env.cold.tagAliases
          cyclic = if checked.exits || not writes then [] else LoopInference.errors head.env body step
      in flow { env = if writes then Scope.retainReads (withIntersectedTags (loopEvolved outside) checked.env) (joinReads outside checked.env) else outside
              , writes = flow.writes || head.writes || writes
              , exits = flow.exits || (infinite && not (Map.member "" checked.breaks))
              , unreachable = flow.unreachable || (infinite && not (Map.member "" checked.breaks))
              , breaks = addBreaks flow (Map.delete "" checked.breaks)
              , continues = addContinues flow (Map.delete "" checked.continues)
              , errors = appendArr flow.errors (head.errors <> test.errors <> update.errors <> checked.errors <> doTestFlow.errors <> cyclic)
              , yields = appendArr (appendArr flow.yields head.yields) checked.yields, returns = appendArr flow.returns checked.returns }

stmtForEach :: Flow -> Stmt -> { ofValues :: Boolean, async :: Boolean, collectionAt :: Int } -> Int -> String -> Expr -> Array Stmt -> Expr -> Array Stmt -> Flow
stmtForEach flow stmt mode at storage target declarations collection body =
      let env = flow.env
          inner = env { level = env.level + 1, cold = env.cold { loop = env.fn } }
          decl = Iteration.head check (\ctx -> writable ctx "=") inner mode at storage target declarations collection
          iterated = invalidateReads decl.env collection
          before0 = if storage == "" then forgetTarget iterated target else iterated
          before = if not mode.ofValues then Scope.narrow before0 (Binary (-1) (-1) "!=" collection (Literal (-1) "null" TNull)) true else before0
          forInNames = if not mode.ofValues then map _.name (bindings target) else []
          inLoop = if A.null forInNames then before
                   else before { cold = before.cold { forInVars = foldl (flip Set.insert) before.cold.forInVars forInNames } }
          checked = block (loopEntry inLoop (map _.name (bindings target)) body) body
          outside = carryVars env checked.env false stmt
          restored =
            if not checked.writes || Set.isEmpty outside.narrowed then outside
            else
              let freshNames = map _.name (bindings target)
                  written = foldl (flip Set.delete) (assignments body) freshNames
                  postEnvs = A.cons checked.env (A.fromFoldable (Map.lookup "" checked.breaks) <> A.fromFoldable (Map.lookup "" checked.continues))
                  mergeWritten acc v = case Scope.findValue v acc of
                    Just bPre | Set.member v acc.narrowed ->
                      let postTys = A.mapMaybe (\e -> case Scope.findValue v e of
                            Just bp | bp.at == bPre.at -> Just bp.ty
                            _ -> Nothing) postEnvs
                      in if A.null postTys then Scope.restoreDeclared acc v
                         else
                           let joined = union (A.cons bPre.ty postTys)
                           in if assignable acc.defs bPre.declared joined then Scope.restoreDeclared acc v
                              else Scope.refined acc v (bPre { ty = joined })
                    _ -> acc
              in foldl mergeWritten outside written
          retained = sharedReads restored checked.env
          writes = checked.writes || A.length retained /= A.length restored.reads
            || Map.size checked.env.cold.tagAliases /= Map.size restored.cold.tagAliases
          forEachEvolved base =
            let e1 = Evolving.loop base checked.env
                e2 = case Map.lookup "" checked.continues of
                  Just c -> Evolving.loop e1 c
                  Nothing -> e1
            in case Map.lookup "" checked.breaks of
              Just b -> Evolving.loop e2 b
              Nothing -> e2
      in flow { env = Scope.retainReads (withIntersectedTags (if checked.writes then forEachEvolved restored else restored) checked.env) retained
              , writes = flow.writes || writes
              , breaks = addBreaks flow (Map.delete "" checked.breaks)
              , continues = addContinues flow (Map.delete "" checked.continues)
              , errors = appendArr flow.errors (appendArr decl.errors checked.errors)
              , yields = appendArr flow.yields checked.yields, returns = appendArr flow.returns checked.returns }

stmtIf :: Flow -> { at :: Int, expr :: Expr } -> Array Stmt -> Array Stmt -> Flow
stmtIf flow { at, expr: original } yes no =
      -- Check the property against the actual assignment result. The
      -- subsequent guard applies to the receiver's declared binding.
      let env = flow.env
          initGuard = case original of
            Unary uAt "!" inner@(Call _ _ _ _) ->
              let rawInner = testValue env inner
                  val = Conditions.test env (uAt + 1) inner (rawInner { ty = returnValue rawInner.ty })
                  knownVal = Conditions.known env original yes { ty: Ops.unary env.defs "!" val.ty, errors: val.errors }
              in { test: Conditions.test env at original knownVal, negPred: Just { inner, raw: rawInner }, facts: Map.empty }
            _ ->
              let gf = guardWithFacts env at original yes true
              in { test: gf.typed, negPred: Nothing, facts: gf.facts }
          test = initGuard.test
          assignmentTest = assignedReceiver original
          condition = case assignmentTest of
            Just result -> result.read
            Nothing -> original
          afterTest = case assignmentTest of
            Just { write: comma@(Binary _ _ "," _ _) } -> (commaPrefix (startFlow env []) comma).env
            Just result -> (statement (startFlow env []) (Expression result.write)).env
            Nothing -> invalidateReads env original
          guardFacts = case assignmentTest of
            Nothing | A.length afterTest.reads == A.length env.reads -> initGuard.facts
            _ -> Map.empty
          narrowCond scope pos = case initGuard.negPred, assignmentTest of
            Just np, Nothing -> narrowResult np.raw scope np.inner (not pos)
            _, _ -> narrowResultWithFacts guardFacts test scope condition pos
          nested = afterTest { level = env.level + 1 }
          hasElse = case no of
            [] -> false
            [Block []] -> false
            _ -> true
          branchInfo =
            if not hasElse || Set.isEmpty afterTest.cold.lastWriteNames then Nothing
            else
              let tracked = foldl (\acc nm -> case Scope.findValue nm afterTest of
                    Just b | b.fn == afterTest.fn
                      , Just lw <- Map.lookup b.at afterTest.cold.lastWrites
                      , lw >= at && lw < 2147483647 ->
                      { names: Set.insert nm acc.names, bindings: A.snoc acc.bindings (Tuple nm b.at) }
                    _ -> acc) { names: Set.empty, bindings: [] } afterTest.cold.lastWriteNames
              in if Set.isEmpty tracked.names then Nothing
                 else
                   let info = ifBranchLastWrites tracked.names (If { at, expr: original } yes no) yes no
                   in if Map.isEmpty info.full then Nothing
                      else Just { info, bindings: tracked.bindings }
          adjustBranchWrites isYes sc = case branchInfo of
            Nothing -> sc
            Just bi ->
              let ownW = if isYes then bi.info.yes else bi.info.no
                  updated = foldl (\lwMap (Tuple nm bat) ->
                    case Map.lookup bat lwMap, Map.lookup nm bi.info.full of
                      Just lw, Just fullPos | lw == fullPos && lw < 2147483647 ->
                        case Map.lookup nm ownW of
                          Just op -> Map.insert bat op lwMap
                          Nothing -> Map.insert bat (at - 1) lwMap
                      _, _ -> lwMap) sc.cold.lastWrites bi.bindings
              in sc { cold = sc.cold { lastWrites = updated } }
          aStart = narrowCond nested true
          a = block (adjustBranchWrites true aStart) yes
          aEnvRestored = a.env { cold = a.env.cold { lastWrites = afterTest.cold.lastWrites } }
          isLitTrue = case condition of
            Literal _ "true" TBoolean -> true
            _ -> false
          isLitFalse = case condition of
            Literal _ "false" TBoolean -> true
            _ -> false
          left = Expando.merge (carryVars afterTest aEnvRestored isLitTrue (Block yes)) aEnvRestored
          hasNonNullExpr = case _ of
            Unary _ "nonNull" _ -> true
            Unary _ _ e -> hasNonNullExpr e
            Binary _ _ _ x y -> hasNonNullExpr x || hasNonNullExpr y
            Member _ e _ -> hasNonNullExpr e
            Index _ x y -> hasNonNullExpr x || hasNonNullExpr y
            Chain _ _ e -> hasNonNullExpr e
            Optional e -> hasNonNullExpr e
            Conditional _ c x y -> hasNonNullExpr c || hasNonNullExpr x || hasNonNullExpr y
            Call _ fn _ as -> hasNonNullExpr fn || A.any hasNonNullExpr as
            Cast _ e _ -> hasNonNullExpr e
            Satisfies _ e _ -> hasNonNullExpr e
            _ -> false
          sameNarrowedState =
            Set.size a.env.narrowed == Set.size aStart.narrowed
              && A.length a.env.reads == A.length aStart.reads
              && Map.size a.env.cold.tagAliases == Map.size aStart.cold.tagAliases
              && A.all (\n -> case Scope.findValue n aStart, Scope.findValue n a.env of
                   Just x, Just y -> sameTypeRef x.ty y.ty
                   _, _ -> false) (Set.toUnfoldable aStart.narrowed :: Array String)
              && A.all (\g -> A.any (\h -> h.path == g.path && sameTypeRef h.ty g.ty) aStart.reads) a.env.reads
          skipElseNarrow = A.null no && not a.exits && not a.writes && isNothing assignmentTest
            && not isLitTrue && not isLitFalse && Set.isEmpty left.cold.expandoOwners
            && A.length afterTest.reads == A.length env.reads
            && Map.size afterTest.cold.tagAliases == Map.size env.cold.tagAliases
            && not (hasNonNullExpr condition) && sameNarrowedState
          bStart = if skipElseNarrow then left { level = nested.level } else narrowCond (left { level = nested.level }) false
          b = if skipElseNarrow then startFlow bStart [] else block (adjustBranchWrites false bStart) no
          bEnvRestored = b.env { cold = b.env.cold { lastWrites = left.cold.lastWrites } }
          merged = if skipElseNarrow then left
                   else Expando.merge (carryVars left bEnvRestored isLitFalse (Block no)) bEnvRestored
          isGuardClause = a.exits && not b.exits && A.null no && not isLitFalse && Set.isEmpty left.cold.expandoOwners
          next = if a.exits /= b.exits then
                   if isGuardClause
                   then bStart { level = merged.level }
                   else narrowCond merged b.exits
                 else merged
          exits = if isLitTrue then a.exits else if isLitFalse then b.exits else a.exits && b.exits
          unreachable = if isLitTrue then a.unreachable else if isLitFalse then b.unreachable else not (A.null no) && a.unreachable && b.unreachable
          writes = a.writes || b.writes || A.length afterTest.reads /= A.length env.reads
            || Map.size afterTest.cold.tagAliases /= Map.size env.cold.tagAliases
            || case assignmentTest of
              Just _ -> true
              Nothing -> false
          narrowedSurviving =
            if isGuardClause || skipElseNarrow then false
            else if a.exits /= b.exits then
              let surviving = if a.exits then b.env else a.env
              in Set.size surviving.narrowed /= Set.size nested.narrowed
                 || A.length surviving.reads /= A.length nested.reads
                 || tagAliasesChanged nested surviving
                 || A.any (\g -> not (A.any (\h -> h.path == g.path && sameType h.ty g.ty) nested.reads)) surviving.reads
                 || A.any (\n -> case Scope.findValue n nested, Scope.findValue n surviving of
                      Just x, Just y -> not (sameType x.ty y.ty)
                      _, _ -> true) (Set.toUnfoldable surviving.narrowed :: Array String)
            else if not a.exits && not b.exits then
              let commonNarr = Set.intersection a.env.narrowed b.env.narrowed
                  readsChanged = not (A.null a.env.reads) && not (A.null b.env.reads) &&
                    A.any (\ga -> case A.find (\gb -> gb.path == ga.path) b.env.reads of
                      Just gb -> not (A.any (\h -> h.path == ga.path && sameType h.ty (union [ga.ty, gb.ty])) nested.reads)
                      Nothing -> false) a.env.reads
              in readsChanged || (not (Set.isEmpty commonNarr) && A.any (\n -> case Scope.findValue n nested, Scope.findValue n a.env, Scope.findValue n b.env of
                   Just x, Just y, Just z -> not (sameType x.ty (union [y.ty, z.ty]))
                   _, _, _ -> false) (Set.toUnfoldable commonNarr :: Array String))
            else false
          updated = if isGuardClause || skipElseNarrow || (not writes && not narrowedSurviving) then next else maybeProject next (if isLitTrue then normal a else if isLitFalse then normal b else joinPaths (normal a) (normal b))
      in { env: updated, writtenField: Nothing, writes: flow.writes || writes
         , errors: appendArr flow.errors (appendArr test.errors (appendArr a.errors b.errors))
         , yields: appendArr flow.yields (appendArr a.yields b.yields)
         , returns: appendArr flow.returns (appendArr a.returns b.returns)
         , exits: flow.exits || exits
         , unreachable: flow.unreachable || unreachable
         , reportedUnreachable: flow.reportedUnreachable
         , breaks: addBreaks flow (case condition of
             Literal _ "true" TBoolean -> a.breaks
             Literal _ "false" TBoolean -> b.breaks
             _ -> joinBreaks a.breaks b.breaks)
         , continues: addContinues flow (case condition of
             Literal _ "true" TBoolean -> a.continues
             Literal _ "false" TBoolean -> b.continues
             _ -> joinBreaks a.continues b.continues)
         }

-- Merge local writes after conditional expressions. The left operand
-- of a short circuit always runs, while the right operand is optional.
-- Reuse statement assignment rules and avoid touching either branch
-- when the expression only reads values.
conditionalWrites :: Context -> Expr -> Maybe Context
conditionalWrites env expr = case expr of
  Literal _ _ _ -> Nothing
  Identifier _ _ -> Nothing
  Missing _ -> Nothing
  Arrow _ _ _ _ _ _ -> Nothing
  _ -> if changes expr then Just (advance env expr) else Nothing
  where
  changes = case _ of
    Binary _ _ "=" (Identifier _ _) _ -> true
    Binary _ _ "=" lhs rhs -> changes lhs || changes rhs
    Binary _ _ _ a b -> changes a || changes b
    Conditional _ cond yes no -> changes cond || changes yes || changes no
    Call _ fn _ args -> changes fn || A.any changes args
    New _ fn _ args -> changes fn || A.any changes args
    Unary _ _ inner -> changes inner
    ArrayLit _ xs -> A.any changes xs
    ObjectLit _ ps -> A.any (\p -> changes p.value || maybe false changes p.keyExpr) ps
    Member _ obj _ -> changes obj
    Index _ obj key -> changes obj || changes key
    Cast _ inner _ -> changes inner
    Satisfies _ inner _ -> changes inner
    Instantiation _ inner _ -> changes inner
    Optional inner -> changes inner
    Chain _ _ inner -> changes inner
    Spread _ inner -> changes inner
    _ -> false
  advance ctx value = case value of
    Binary _ _ "=" (Identifier _ _) _ -> (statement (startFlow ctx []) (Expression value)).env
    Binary _ _ "=" lhs rhs ->
      let ctx1 = if changes lhs then advance ctx lhs else ctx
      in if changes rhs then advance ctx1 rhs else ctx1
    Binary _ _ op lhs rhs | logicalAssignment op ->
      let ctx1 = if changes lhs then advance ctx lhs else ctx
      in if changes rhs then joinContext ctx1 (advance ctx1 rhs) else ctx1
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
    Binary _ _ _ a b -> advance (advance ctx a) b
    Call _ fn _ args -> foldl advance (advance ctx fn) args
    New _ fn _ args -> foldl advance (advance ctx fn) args
    Unary _ _ inner -> advance ctx inner
    ArrayLit _ xs -> foldl advance ctx xs
    ObjectLit _ ps -> foldl (\c p -> advance (maybe c (advance c) p.keyExpr) p.value) ctx ps
    Member _ obj _ -> advance ctx obj
    Index _ obj key -> advance (advance ctx obj) key
    Cast _ inner _ -> advance ctx inner
    Satisfies _ inner _ -> advance ctx inner
    Instantiation _ inner _ -> advance ctx inner
    Optional inner -> advance ctx inner
    Chain _ _ inner -> advance ctx inner
    Spread _ inner -> advance ctx inner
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
        Just acc, Expression (Binary _ _ "=" (Identifier _ key) value) | noWrites value ->
          let t = widen (infer scope value).ty
          in if not (isAny t) && not (inferred t)
             then Just (Map.insertWith (<>) key [t] acc)
             else Just acc
        Just _, Expression value | noWrites value -> found
        _, _ -> Nothing
      candidates (Tuple key writes) = case Scope.findValue key initial, Scope.findValue key scope of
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
            stable (Tuple key value) = case Scope.findValue key trial.env of
              Just next -> not (isAny next.ty) && assignable scope.defs next.ty value.ty
              Nothing -> false
        in if A.null trial.errors && A.all stable narrowed then trial else conservative
    Missing _ | not (A.null conservative.errors) && not (A.null initial.reads) && noWrites condition ->
      let seeded = foldl (\e g -> Scope.remember e g.path g.ty) scope initial.reads
          trial = block seeded body
          readStable env g = case Scope.pathType env g.path of
            Just next -> not (isAny next) && assignable scope.defs next g.ty
            Nothing -> false
          allContStable = A.all (\env -> A.all (readStable env) initial.reads) (A.fromFoldable (Map.values trial.continues))
      in if A.null trial.errors && allContStable && (trial.exits || A.all (readStable trial.env) initial.reads)
         then trial
         else conservative
    _ -> conservative

-- A loop condition sees the initial value and loop-carried writes.
-- Reapply its guard to the declared type of each affected variable.
-- A for-of/in target is assigned afresh on each iteration.
loopEntry :: Context -> Array String -> Array Stmt -> Context
loopEntry env fresh body =
  let envNoSuggest = env { cold = env.cold { suppressSuggestions = true } }
      compoundOp op = A.elem op ["+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^=", "<<=", ">>=", ">>>="]
      isLiteralTy t = case resolve env.defs t of
        TLiteral _ _ -> true
        _ -> false
      onlyCompoundPath targetPath targetTy stmts = A.all checkStmt stmts
        where
        touchesPrefix wp =
          let go p = wp == p || case p of
                Scope.Fixed parent _ -> go parent
                Scope.Dynamic parent _ _ -> go parent
                _ -> false
          in go targetPath
        staysInTarget rhs =
          let r = infer envNoSuggest rhs
          in not (isAny r.ty) && not (inferred r.ty) && assignable env.defs r.ty targetTy
        checkWrite lhs isCompound rhs = case Scope.accessPath env lhs of
          Just wp | wp == targetPath -> isCompound || staysInTarget rhs
          Just wp -> not (touchesPrefix wp)
          Nothing -> true
        checkExpr = case _ of
          Binary _ _ op lhs rhs | op == "=" || compoundOp op || logicalAssignment op ->
            checkWrite lhs (compoundOp op) rhs && checkExpr rhs
          Binary _ _ _ a b -> checkExpr a && checkExpr b
          Unary _ op lhs | isUpdate op -> checkWrite lhs true (Literal (-1) "0" TNumber)
          Unary _ "delete" lhs -> checkWrite lhs false (Literal (-1) "undefined" TUndefined)
          Unary _ _ e -> checkExpr e
          Conditional _ c a b -> checkExpr c && checkExpr a && checkExpr b
          Call _ f _ xs -> checkExpr f && A.all checkExpr xs
          New _ f _ xs -> checkExpr f && A.all checkExpr xs
          Member _ e _ -> checkExpr e
          Index _ a b -> checkExpr a && checkExpr b
          Optional e -> checkExpr e
          Chain _ _ e -> checkExpr e
          Cast _ e _ -> checkExpr e
          Satisfies _ e _ -> checkExpr e
          Instantiation _ e _ -> checkExpr e
          ArrayLit _ xs -> A.all checkExpr xs
          ObjectLit _ ps -> A.all (\p -> checkExpr p.value && fromMaybe true (map checkExpr p.keyExpr)) ps
          Template _ ts -> A.all checkExpr ts.values
          Spread _ e -> checkExpr e
          _ -> true
        checkStmt = case _ of
          Expression e -> checkExpr e
          Var _ _ _ _ e -> checkExpr e
          Destructure _ _ _ e -> checkExpr e
          Block xs -> A.all checkStmt xs
          If cond a b -> checkExpr cond.expr && A.all checkStmt a && A.all checkStmt b
          Loop init cond step xs -> A.all checkStmt init && checkExpr cond.expr && checkExpr step && A.all checkStmt xs
          ForEach _ _ _ _ pre col xs -> A.all checkStmt pre && checkExpr col && A.all checkStmt xs
          Switch e cs -> checkExpr e && A.all (\c -> checkExpr c.test && A.all checkStmt c.body) cs
          Try a c f -> A.all checkStmt a && fromMaybe true (map (\cc -> checkExpr cc.init && A.all checkStmt cc.body) c) && A.all checkStmt f
          Return _ e -> checkExpr e
          Throw e -> checkExpr e
          Labelled _ _ s -> checkStmt s
          _ -> true
      scanned = if A.null env.reads && Map.isEmpty env.cold.tagAliases then env else foldl (scanWritesWith Set.empty) env body
      preservedReads = A.filter (\g ->
        not (A.any (\k -> k.path == g.path) scanned.reads)
          && (case g.path of
                Scope.Fixed _ _ -> not (isLiteralTy g.ty) && onlyCompoundPath g.path g.ty body
                _ -> false)) env.reads
      entry = if A.null preservedReads then scanned
              else foldl (\ctx g -> Scope.remember ctx g.path g.ty) scanned preservedReads
      onlyCompoundWrites v targetTy stmts = A.all checkStmt stmts
        where
        staysInTarget rhs =
          let r = infer envNoSuggest rhs
          in not (isAny r.ty) && not (inferred r.ty) && assignable env.defs r.ty targetTy
        checkExpr = case _ of
          Binary _ _ op (Identifier _ n) rhs | n == v && (op == "=" || compoundOp op || logicalAssignment op) ->
            (compoundOp op || (op == "=" && staysInTarget rhs)) && checkExpr rhs
          Binary _ _ "=" lhs rhs -> not (containsTarget lhs) && checkExpr rhs
          Binary _ _ _ a b -> checkExpr a && checkExpr b
          Unary _ op (Identifier _ n) | isUpdate op && n == v -> true
          Unary _ _ e -> checkExpr e
          Conditional _ c a b -> checkExpr c && checkExpr a && checkExpr b
          Call _ f _ xs -> checkExpr f && A.all checkExpr xs
          New _ f _ xs -> checkExpr f && A.all checkExpr xs
          Member _ e _ -> checkExpr e
          Index _ a b -> checkExpr a && checkExpr b
          Optional e -> checkExpr e
          Chain _ _ e -> checkExpr e
          Cast _ e _ -> checkExpr e
          Satisfies _ e _ -> checkExpr e
          Instantiation _ e _ -> checkExpr e
          ArrayLit _ xs -> A.all checkExpr xs
          ObjectLit _ ps -> A.all (\p -> checkExpr p.value && fromMaybe true (map checkExpr p.keyExpr)) ps
          Template _ ts -> A.all checkExpr ts.values
          Spread _ e -> checkExpr e
          _ -> true
        containsTarget = case _ of
          Identifier _ n -> n == v
          ArrayLit _ xs -> A.any containsTarget xs
          ObjectLit _ ps -> A.any (containsTarget <<< _.value) ps
          Binary _ _ "=" l _ -> containsTarget l
          Spread _ e -> containsTarget e
          _ -> false
        checkStmt = case _ of
          Expression e -> checkExpr e
          Var _ _ _ _ e -> checkExpr e
          Destructure _ _ _ e -> checkExpr e
          Block xs -> A.all checkStmt xs
          If cond a b -> checkExpr cond.expr && A.all checkStmt a && A.all checkStmt b
          Loop init cond step xs -> A.all checkStmt init && checkExpr cond.expr && checkExpr step && A.all checkStmt xs
          ForEach _ _ storage target pre col xs ->
            (storage /= "" || not (containsTarget target)) && A.all checkStmt pre && checkExpr col && A.all checkStmt xs
          Switch e cs -> checkExpr e && A.all (\c -> checkExpr c.test && A.all checkStmt c.body) cs
          Try a c f -> A.all checkStmt a && fromMaybe true (map (\cc -> checkExpr cc.init && A.all checkStmt cc.body) c) && A.all checkStmt f
          Return _ e -> checkExpr e
          Throw e -> checkExpr e
          Labelled _ _ s -> checkStmt s
          _ -> true
      keepNarrowed v = case Scope.findValue v env of
        Just b | b.assigned && not (sameType b.ty b.declared) && not (isLiteralTy b.ty) ->
          onlyCompoundWrites v b.ty body
        _ -> false
  in if Set.isEmpty env.narrowed then entry else
       let written = foldl (flip Set.delete) (assignments body) fresh
           toRestore = Set.filter (not <<< keepNarrowed) written
       in foldl Scope.restoreDeclared entry toRestore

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

addContinues :: Flow -> Breaks -> Breaks
addContinues flow paths = if flow.exits then flow.continues else joinBreaks flow.continues paths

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
scanWrites ctx stmt = scanWritesWith Set.empty ctx stmt

scanWritesWith :: Set.Set String -> Context -> Stmt -> Context
scanWritesWith shadowed ctx stmt =
  let inv e = if Set.isEmpty shadowed then invalidateReads ctx e else invalidateReadsShadowed shadowed ctx e
      collectBlock base xs = (foldl step { ctx: base, sh: shadowed } xs).ctx
        where
        step st s = case s of
          Var _ _ nm _ e ->
            let c1 = invalidateReadsShadowed st.sh st.ctx e
            in { ctx: c1, sh: Set.insert nm st.sh }
          Destructure _ pat _ e ->
            let c1 = invalidateReadsShadowed st.sh st.ctx e
                sh1 = foldl (\a b -> Set.insert b.name a) st.sh (bindings pat)
            in { ctx: c1, sh: sh1 }
          _ -> { ctx: scanWritesWith st.sh st.ctx s, sh: st.sh }
  in case stmt of
    Expression e -> inv e
    Return _ e -> inv e
    Throw e -> inv e
    Var _ _ _ _ e -> inv e
    Destructure _ _ _ e -> inv e
    Block items -> collectBlock ctx items
    If {expr} yes no ->
      let c1 = inv expr
      in collectBlock (collectBlock c1 yes) no
    Try attempt handler cleanup ->
      let after = collectBlock ctx attempt
          afterCatch = case handler of
            Just clause ->
              let sh1 = if clause.name == "" then shadowed else Set.insert clause.name shadowed
              in (foldl (\c s -> scanWritesWith sh1 c s) after clause.body)
            _ -> after
      in collectBlock afterCatch cleanup
    Switch subject cases ->
      foldl (\env c -> collectBlock (invalidateReadsShadowed shadowed env c.test) c.body) (inv subject) cases
    Loop init cond step body ->
      let shInit = foldl (\a s -> case s of
            Var _ _ nm _ _ -> Set.insert nm a
            Destructure _ pat _ _ -> foldl (\x b -> Set.insert b.name x) a (bindings pat)
            _ -> a) shadowed init
          c1 = collectBlock ctx init
          c2 = invalidateReadsShadowed shInit (invalidateReadsShadowed shInit c1 cond.expr) step
      in foldl (scanWritesWith shInit) c2 body
    ForEach _ _ storage target _ collection body ->
      let entry = inv collection
          sh1 = if storage == "" then shadowed else foldl (\a b -> Set.insert b.name a) shadowed (bindings target)
          entry1 = if storage == "" then forgetTargetShadowed shadowed entry target else entry
      in foldl (scanWritesWith sh1) entry1 body
    Labelled _ _ nested -> scanWritesWith shadowed ctx nested
    _ -> ctx

invalidateReadsShadowed :: Set.Set String -> Context -> Expr -> Context
invalidateReadsShadowed shadowed env expr
  | A.null env.reads && Map.isEmpty env.cold.tagAliases = env
  | Set.isEmpty shadowed = invalidateReads env expr
  | otherwise =
      let rootName = case _ of
            Identifier _ n -> Just n
            Member _ o _ -> rootName o
            Index _ o _ -> rootName o
            Cast _ o _ -> rootName o
            Satisfies _ o _ -> rootName o
            Instantiation _ o _ -> rootName o
            _ -> Nothing
          isShadowed e = case rootName e of
            Just n -> Set.member n shadowed
            Nothing -> false
          visit ctx e = case e of
            Binary _ _ op lhs rhs | assignmentOperator op ->
              let after = visit (visit ctx lhs) rhs
              in if isShadowed lhs then after else forgetTarget after lhs
            Unary _ op lhs | isUpdate op || op == "delete" ->
              let after = visit ctx lhs
              in if isShadowed lhs then after else forgetTarget after lhs
            Binary _ _ _ a b -> visit (visit ctx a) b
            Conditional _ c a b -> visit (visit (visit ctx c) a) b
            Call _ fn _ args -> foldl visit (visit ctx fn) args
            New _ fn _ args -> foldl visit (visit ctx fn) args
            Member _ obj _ -> visit ctx obj
            Index _ obj key -> visit (visit ctx obj) key
            ArrayLit _ items -> foldl visit ctx items
            ObjectLit _ props -> foldl (\c p -> visit (foldl visit c p.keyExpr) p.value) ctx props
            Template _ tpl -> foldl visit ctx tpl.values
            Unary _ _ inner -> visit ctx inner
            Cast _ inner _ -> visit ctx inner
            Satisfies _ inner _ -> visit ctx inner
            Instantiation _ inner _ -> visit ctx inner
            Optional inner -> visit ctx inner
            Chain _ _ inner -> visit ctx inner
            Spread _ inner -> visit ctx inner
            _ -> ctx
      in visit env expr

forgetTargetShadowed :: Set.Set String -> Context -> Expr -> Context
forgetTargetShadowed shadowed env target
  | A.null env.reads && Map.isEmpty env.cold.tagAliases = env
  | Identifier _ n <- target, Set.member n shadowed = env
  | otherwise = forgetTarget env target

forgetTarget :: Context -> Expr -> Context
forgetTarget env _ | A.null env.reads && Map.isEmpty env.cold.tagAliases = env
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
  | isAny checked.ty || inferred checked.ty = cleared
  | otherwise =
    let fixedUnion (Scope.Fixed _ _) declared = case resolve cleared.defs declared of
          TUnion _ -> true
          _ -> false
        fixedUnion _ _ = false
        publish fresh lhs ty
          | Just path <- Scope.accessPath original lhs
          , Just declared <- Scope.pathType cleared path
          , A.null checked.errors || assignable cleared.defs ty declared
          , A.any (\g -> g.path == path) original.reads || fresh && fixedUnion path declared =
              Scope.remember cleared path (Scope.assignedType cleared.defs declared (ok ty))
          | otherwise = cleared
    in case expr of
      Binary _ _ "=" lhs@(Member _ _ _) rhs ->
        let next = publish true lhs checked.ty
        in publishWrite original next rhs checked
      Binary _ _ "=" lhs@(Index _ _ _) rhs ->
        let next = publish true lhs checked.ty
        in publishWrite original next rhs checked
      Binary _ _ op lhs@(Member _ _ _) _ | assignmentOperator op -> publish true lhs checked.ty
      Binary _ _ op lhs@(Index _ _ _) _ | assignmentOperator op -> publish true lhs checked.ty
      Call _ _ _ args ->
        let nested ctx arg = case arg of
              Binary _ _ "=" (Member _ _ _) rhs ->
                let r = infer original rhs
                in publishWrite original ctx arg r
              Binary _ _ "=" (Index _ _ _) rhs ->
                let r = infer original rhs
                in publishWrite original ctx arg r
              _ -> ctx
        in foldl nested cleared args
      New _ _ _ args ->
        let nested ctx arg = case arg of
              Binary _ _ "=" (Member _ _ _) rhs ->
                let r = infer original rhs
                in publishWrite original ctx arg r
              Binary _ _ "=" (Index _ _ _) rhs ->
                let r = infer original rhs
                in publishWrite original ctx arg r
              _ -> ctx
        in foldl nested cleared args
      _ | A.null original.reads -> cleared
      Binary _ _ "=" lhs rhs ->
        let next = publish false lhs checked.ty
        in publishWrite original next rhs checked
      Binary _ _ op lhs _ | assignmentOperator op -> publish false lhs checked.ty
      Unary _ "delete" lhs -> publish false lhs TUndefined
      _ -> cleared

assignmentOperator :: String -> Boolean
assignmentOperator op = op == "=" || logicalAssignment op ||
  A.elem op ["+=", "-=", "*=", "/=", "%=", "&=", "|=", "^=", "**=", "<<=", ">>=", ">>>="]

-- A mutation can be nested in an initializer or argument. Examine
-- evaluated subexpressions, excluding function bodies and type nodes.
invalidateReads :: Context -> Expr -> Context
invalidateReads env _ | A.null env.reads && Map.isEmpty env.cold.tagAliases = env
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
    Instantiation _ value _ -> visit env value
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

joinReads :: Context -> Context -> Array Scope.ReadGuard
joinReads a b =
  if A.null a.reads || A.null b.reads then []
  else
    A.mapMaybe (\f -> case A.find (\g -> g.path == f.path) b.reads of
      Just g
        | sameType f.ty g.ty -> Just f
        | otherwise ->
            let joined = union [f.ty, g.ty]
            in case Scope.pathTypeWith false a f.path of
              Just full | assignable a.defs full joined -> Nothing
              _ -> Just (f { ty = joined })
      Nothing -> Nothing) a.reads

joinContext :: Context -> Context -> Context
joinContext left right =
  let isGlobalFn = case _ of
        TNamed (-2) "Function" [] -> true
        TNamed _ "Function" [] -> case Map.lookup "Function" left.defs of
          Nothing -> true
          Just (AliasBody [] _ (-2) _ _) -> true
          _ -> false
        _ -> false
      isPlainFn t = case resolve left.defs t of
        TFunction _ _ _ -> true
        _ -> false
      reduceEvolving ty = case ty of
        TUnion ts | A.any isGlobalFn ts -> union (A.filter (not <<< isPlainFn) ts)
        _ -> ty
      absorbParamIntersection ty = case ty of
        TUnion ts ->
          let isParam (TNamed _ n []) = case Map.lookup n left.defs of
                Just (Parameter _) -> true
                _ -> false
              isParam _ = false
              subsumed x = case x of
                TIntersection parts -> A.any (\p -> isParam p && A.any (sameType p) ts) parts
                _ -> false
              kept = A.filter (not <<< subsumed) ts
          in if A.length kept == A.length ts then ty else union kept
        _ -> ty
      merge a b =
        let merged = Evolving.merge a b
            evolvingScalar x = isAny x.declared && (inferred x.ty || isAny x.ty) && not x.assigned
            rawTy = case evolvingScalar a, evolvingScalar b of
              true, false -> union [TUndefined, b.ty]
              false, true -> union [a.ty, TUndefined]
              _, _ -> absorbParamIntersection merged.ty
            ty = if isAny a.declared then reduceEvolving rawTy else rawTy
            isAssigned = if isAny a.declared && not a.explicit && (a.assigned || b.assigned)
                         then true else a.assigned && b.assigned
        in merged { ty = ty, assigned = isAssigned }
      sameBinding a b = sameTypeRef a.ty b.ty && a.assigned == b.assigned && case a.arrayState, b.arrayState of
        Scope.Ordinary, Scope.Ordinary -> true
        _, _ -> false
      joined = if Scope.sameBaseValues left right then
          let hidden0 = Set.union left.hidden right.hidden
              inBase name = Map.member name left.values || Map.member name left.cold.ambientValues
              stepLeft name acc a = case Scope.findValue name right of
                Just b | a.at == b.at ->
                  if sameBinding a b then acc else acc { locs = Map.insert name (merge a b) acc.locs }
                _ ->
                  let hid = if inBase name then Set.insert name acc.hid else acc.hid
                  in acc { locs = Map.delete name acc.locs, hid = hid }
              stepRight name acc b
                | Map.member name left.locals = acc
                | otherwise = case Scope.findValue name left of
                    Just a | a.at == b.at ->
                      if sameBinding a b then acc else acc { locs = Map.insert name (merge a b) acc.locs }
                    Just _ -> acc { hid = Set.insert name acc.hid }
                    Nothing -> acc
              stepEvolving acc name
                | Map.member name left.locals || Map.member name right.locals = acc
                | otherwise = case Scope.findValue name left, Scope.findValue name right of
                    Just a, Just b | a.at == b.at -> acc { locs = Map.insert name (merge a b) acc.locs }
                    _, _ -> acc
              s1 = foldlWithIndex stepLeft { locs: left.locals, hid: hidden0 } left.locals
              s2 = foldlWithIndex stepRight s1 right.locals
              s3 = if Set.isEmpty left.cold.evolvingOwners && Set.isEmpty right.cold.evolvingOwners then s2
                   else foldl stepEvolving s2 (Set.union left.cold.evolvingOwners right.cold.evolvingOwners)
          in left { locals = s3.locs, hidden = s3.hid, narrowed = Set.union left.narrowed right.narrowed }
        else
          let hidden0 = Set.union left.hidden right.hidden
              c0 = Map.mapMaybeWithKey (\name a ->
                if not (Set.isEmpty left.hidden) && Set.member name left.hidden then Nothing
                else case Scope.findValue name right of
                  Just b | a.at == b.at -> Just (merge a b)
                  _ -> Nothing) left.values
              addRightVal name m b =
                if Map.member name left.values || Map.member name left.locals || Scope.isSpecialValue name then m
                else case Scope.findValue name left of
                  Just a | a.at == b.at -> Map.insert name (merge a b) m
                  _ -> m
              c = foldlWithIndex addRightVal (foldlWithIndex addRightVal c0 right.values) right.locals
              inBase name = Map.member name c || Map.member name left.cold.ambientValues
              stepLeft name acc a = case Scope.findValue name right of
                Just b | a.at == b.at -> acc { locs = Map.insert name (merge a b) acc.locs }
                _ ->
                  let hid = if inBase name then Set.insert name acc.hid else acc.hid
                  in acc { locs = Map.delete name acc.locs, hid = hid }
              stepRight name acc b
                | Map.member name left.locals = acc
                | otherwise = case Scope.findValue name left of
                    Just a | a.at == b.at ->
                      if Map.member name c then acc else acc { locs = Map.insert name (merge a b) acc.locs }
                    Just _ -> acc { hid = if inBase name then Set.insert name acc.hid else acc.hid }
                    Nothing -> acc
              s1 = foldlWithIndex stepLeft { locs: left.locals, hid: hidden0 } left.locals
              s2 = foldlWithIndex stepRight s1 right.locals
          in left { values = c, locals = s2.locs, hidden = s2.hid, narrowed = Set.union left.narrowed right.narrowed }
  in Scope.retainReads (withIntersectedTags joined right) (joinReads left right)

maybeProject :: Context -> Maybe Context -> Context
maybeProject ctx Nothing = ctx
maybeProject ctx (Just inner) = project ctx inner

-- Discard local bindings even when they shadow the variable being narrowed.
project :: Context -> Context -> Context
project outer inner =
  let restore name original = case Scope.findValue name inner of
        Just local | local.at == original.at -> Just local
        _ -> Just original
      projected = if Scope.sameBaseValues outer inner then
          let sameOrigin a b = case a, b of
                FixedLiteral, FixedLiteral -> true
                InferredLiteral, InferredLiteral -> true
                FreshLiteral, FreshLiteral -> true
                WidenedKey x, WidenedKey y -> sameTypeRef x y
                _, _ -> false
              sameBinding a b = sameTypeRef a.ty b.ty && a.assigned == b.assigned && sameOrigin a.origin b.origin && case a.arrayState, b.arrayState of
                Scope.Ordinary, Scope.Ordinary -> true
                _, _ -> false
              upd name locs local = case Scope.findValue name outer of
                Just original | local.at == original.at ->
                  if sameBinding original local then locs else Map.insert name local locs
                _ -> locs
          in outer { locals = foldlWithIndex upd outer.locals inner.locals
                   , narrowed = Set.union outer.narrowed inner.narrowed }
        else
          let baseM = Map.mapMaybeWithKey restore outer.values
              addExtra name m local =
                if Map.member name outer.values || Map.member name outer.locals || Scope.isSpecialValue name then m
                else case Map.lookup name outer.cold.ambientValues of
                  Just original | local.at == original.at -> Map.insert name local m
                  _ -> m
              extraM = foldlWithIndex addExtra (foldlWithIndex addExtra baseM inner.values) inner.locals
              locs' = Map.mapMaybeWithKey restore outer.locals
          in outer { values = extraM, locals = locs', narrowed = Set.union outer.narrowed inner.narrowed }
      common = sharedReads outer inner
      base = Scope.retainReads (withIntersectedTags projected inner) common
      -- A write common to every surviving branch can establish a new
      -- fact. Look it up again outside the block to exclude local roots.
      carry env fact
        | not (A.any (\g -> g.path == fact.path) common)
        , Just declared <- Scope.pathType env fact.path
        , not (sameType fact.ty declared) && assignable env.defs fact.ty declared = Scope.remember env fact.path fact.ty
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
      widenWritten base innerEnv stmts =
        let written = assignments stmts
            isImplicitEvolving ctx v b = isAny b.declared && case Map.lookup v ctx.cold.implicit of
              Just info -> info.at == b.at
              Nothing -> false
            restoreOne ctx v = case Scope.findValue v ctx of
              Just b | inferred b.declared -> case Scope.findValue v innerEnv of
                Just after | after.at == b.at && not (sameType after.ty b.ty) ->
                  put ctx v (b { ty = union [b.ty, after.ty] })
                _ -> ctx
              Just b | isImplicitEvolving ctx v b -> case Scope.findValue v innerEnv of
                Just after | after.at == b.at && after.assigned ->
                  let nextTy = if b.assigned then union [b.ty, after.ty] else union [after.ty, TUndefined]
                  in put ctx v (b { assigned = true, ty = nextTy })
                _ -> ctx
              Just b | Set.member v ctx.narrowed && not (sameType b.ty b.declared) ->
                case Scope.findValue v innerEnv of
                  Just after | after.at == b.at && not (sameType after.ty b.declared) && assignable env.defs after.ty b.ty ->
                    ctx
                  Just after | after.at == b.at && assignable env.defs after.ty b.declared && not (sameType after.ty b.declared) ->
                    let joined = union [b.ty, after.ty]
                    in if assignable env.defs joined b.declared && not (sameType joined b.declared)
                       then put ctx v (b { ty = joined })
                       else put (ctx { narrowed = Set.delete v ctx.narrowed }) v (b { ty = b.declared })
                  _ -> put (ctx { narrowed = Set.delete v ctx.narrowed }) v (b { ty = b.declared })
              _ -> ctx
            base1 = if Set.isEmpty written then base else foldl restoreOne base written
        in if A.null base1.reads && Map.isEmpty base1.cold.tagAliases then base1 else foldl scanWrites base1 stmts
      afterTry = widenWritten (carryVars env tried.env false (Block attempt)) tried.env attempt
      caught = case handler of
        Nothing -> (startFlow afterTry []) { exits = true, unreachable = true }
        Just h -> catchBlock (afterTry { level = nested.level }) h
      outside = case handler of
        Nothing -> afterTry
        Just h -> widenWritten (carryVars afterTry caught.env false (Block h.body)) caught.env h.body
      -- Finally runs even if evaluation of the very first term threw.
      final = block (outside { level = nested.level }) cleanup
      branches = joinPaths (normal tried) (normal caught)
      next = case branches of
        Nothing -> outside
        Just paths -> project outside paths
      combined = carryVars next final.env true (Block cleanup)
      -- A write in finally also reaches a pending break target.
      complete ctx = if not final.writes then ctx else
        let update name original = case Scope.findValue name final.env of
              Just b | b.at == original.at && b.assigned -> Just b
              _ -> Just original
        in if Scope.sameBaseValues ctx final.env then
             let upd locs name = case Scope.findValue name ctx, Scope.findValue name final.env of
                   Just original, Just b | b.at == original.at && b.assigned -> Map.insert name b locs
                   _, _ -> locs
                 locs1 = foldlWithIndex (\name locs _ -> upd locs name) ctx.locals final.env.locals
                 locs2 = foldlWithIndex (\name locs _ ->
                   if Map.member name final.env.locals then locs else upd locs name) locs1 ctx.locals
             in ctx { locals = locs2 }
           else
             let baseM = Map.mapMaybeWithKey update ctx.values
                 addExtra name m b =
                   if Map.member name ctx.values || Map.member name ctx.locals || Scope.isSpecialValue name || not b.assigned then m
                   else case Map.lookup name ctx.cold.ambientValues of
                     Just original | b.at == original.at -> Map.insert name b m
                     _ -> m
                 extraM = foldlWithIndex addExtra (foldlWithIndex addExtra baseM final.env.values) final.env.locals
                 locs' = Map.mapMaybeWithKey update ctx.locals
             in ctx { values = extraM, locals = locs' }
      exits = final.exits || noPath branches
      unreachable = final.unreachable || (tried.unreachable && caught.unreachable)
      jumps = if final.exits then final.breaks else joinBreaks final.breaks (map complete (joinBreaks tried.breaks caught.breaks))
      conts = if final.exits then final.continues else joinBreaks final.continues (map complete (joinBreaks tried.continues caught.continues))
  in { env: complete combined, writtenField: Nothing, writes: flow.writes || tried.writes || caught.writes || final.writes
     , errors: flow.errors <> tried.errors <> caught.errors <> final.errors
     , yields: flow.yields <> tried.yields <> caught.yields <> final.yields
     , returns: flow.returns <> tried.returns <> caught.returns <> final.returns
     , exits: flow.exits || exits, unreachable: flow.unreachable || unreachable, reportedUnreachable: flow.reportedUnreachable, breaks: addBreaks flow jumps, continues: addContinues flow conts }

catchBlock :: Context -> CatchClause -> Flow
catchBlock env h =
  let invalidType = typeErrorsIn env env.defs h.ty
      binding = case resolve env.defs h.ty of
        TInfer -> ok (if env.cold.useUnknownInCatchVariables then TUnknown else TAny)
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
      nested = env { level = env.level + 1, cold = env.cold { switchDepth = env.fn } }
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
        Just { operand: Identifier at name } | Just b <- Scope.findValue name ctx, not (beforeDeclaration ctx at b) ->
          Scope.refined ctx name (b { ty = TNever })
        _ -> ctx
      caseUnitTy l = case resolve env.defs l.ty of
        t@(TLiteral _ _) -> Just t
        t@(TEnumMember _ _ _ _) -> Just t
        TNull -> Just TNull
        TUndefined -> Just TUndefined
        t@(TUnique _ _) -> Just t
        _ -> Nothing
      allCaseUnits = A.mapMaybe (\l -> if fallback l then Nothing else caseUnitTy l) labels
      isTrueSwitch = case subject of
        Literal _ "true" TBoolean -> true
        _ -> false
      skip ctx | not enabled = ctx
               | namesCovered = impossible ctx
               | otherwise =
                 let seq = foldl (\acc l -> if fallback l then acc else caseScope subject l false acc) ctx labels
                 in if A.length allCaseUnits >= 2 && not isTrueSwitch
                    then Scope.excludeCases seq subject allCaseUnits
                    else seq
      start = { scope: scope.env, narrow: scope.env, seen: Set.empty, fall: Nothing, lastUnreachable: false, after: Map.empty, conts: Map.empty, writes: flow.writes, yields: flow.yields, returns: flow.returns
              , errors: flow.errors <> value.errors <> scope.errors }
      visit state label =
        let witness = if typeofSwitch && enabled then typeNameCase label else Nothing
            repeated = case witness of
              Just text -> Set.member text state.seen
              _ -> false
            direct | not enabled = state.scope
                   | fallback label = skip state.scope
                   | repeated = impossible state.scope
                   | Literal _ "true" TBoolean <- subject = caseScope subject label true state.narrow
                   | otherwise = caseScope subject label true state.scope
            -- A repeated typeof label can only receive fallthrough.
            entry = if repeated then fromMaybe direct state.fall
                    else fromMaybe direct (joinPaths state.fall (Just direct))
            checked = foldl statement (startFlow entry label.errors) label.body
            next = carryVars state.scope checked.env false (Block label.body)
            narrowed = case subject of
              Literal _ "true" TBoolean | enabled && not (fallback label) -> caseScope subject label false state.narrow
              _ -> state.narrow
            nextNarrow = carryVars narrowed checked.env false (Block label.body)
            -- Clauses share one lexical scope. Direct entry into the next
            -- clause sees a declaration's type without its initializer.
            remember ctx = case _ of
              Var _ storage name _ _ | storage /= "var" -> case Scope.findValue name checked.env of
                Just b -> put ctx name (b { assigned = false })
                Nothing -> ctx
              _ -> ctx
        in { scope: foldl remember next label.body, narrow: foldl remember nextNarrow label.body, seen: foldl (flip Set.insert) state.seen witness, fall: normal checked, lastUnreachable: checked.unreachable
           , after: joinBreaks state.after checked.breaks, conts: joinBreaks state.conts checked.continues, writes: state.writes || checked.writes
           , yields: state.yields <> checked.yields
           , returns: state.returns <> checked.returns, errors: state.errors <> checked.errors }
      result = foldl visit start labels
      paths = joinPaths (Map.lookup "" result.after) result.fall
      end = if exhaustive then paths else joinPaths paths (Just (skip result.scope))
      endUnreachable = exhaustive && isNothing (Map.lookup "" result.after) && result.lastUnreachable
      outside = carryVars env result.scope false (Switch subject clauses)
      -- With no explicit default, an exhaustive return still leaves
      -- the implicit unmatched arm as evidence for a following assertNever.
      afterSwitch = case end of
        Nothing | not hasDefault -> project outside (skip result.scope)
        _ -> maybeProject outside end
  in flow { env = afterSwitch, writes = result.writes
          , breaks = addBreaks flow (Map.delete "" result.after)
          , continues = addContinues flow result.conts
          , errors = result.errors, yields = result.yields, returns = result.returns, exits = flow.exits || noPath end, unreachable = flow.unreachable || endUnreachable }

checkLabel :: Context -> Type -> CaseClause -> Label
checkLabel env subject clause =
  let value = infer env clause.test
      errors = case clause.test, value.ty of
        Missing _, _ -> []
        _, TNull -> []
        _, TUndefined -> []
        ObjectLit _ _, _ | not (isAny subject), Just _ <- fieldsOf env.defs subject
          , Ops.comparable env.defs subject value.ty, assignable env.defs value.ty subject ->
            (check env Satisfaction (first clause.test) subject clause.test).errors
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
  isUnitChoice t = case resolve defs t of
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TNull -> true
    TUndefined -> true
    TUnique _ _ -> true
    _ -> false
  visit path ty = case ty of
    TNamed _ name _ | A.elem name path -> false
    _ -> case apparent defs ty of
      TUnion ts ->
        let seen = case ty of
              TNamed _ name _ -> A.cons name path
              _ -> path
        in not (A.null ts) && A.all (visit seen) ts
      TIntersection parts -> A.any (visit path) parts
      TBoolean -> matches (TLiteral "true" TBoolean) && matches (TLiteral "false" TBoolean)
      t -> if isUnitChoice t then matches t else false
  matches ty = A.any (\l -> not (fallback l) && isUnitChoice l.ty && case resolve defs ty, resolve defs l.ty of
    TEnumMember o1 k1 i1 _, TEnumMember o2 k2 i2 _ ->
      o1 == o2 && (k1 == k2 || (isJust i1.literal && i1.literal == i2.literal))
    TEnumMember _ _ _ _, _ -> false
    _, TEnumMember _ _ _ _ -> false
    _, _ -> assignable defs ty l.ty) labels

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
  _ -> case resolve env.defs label.ty of
    TEnumMember _ _ _ _ -> narrow env (Binary 0 0 "===" subject label.test) positive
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
  let fulfillment t = case thenableArg defs t of
        Just inner -> Just inner
        Nothing -> case resolve defs t of
          TNamed _ name [p] | Async.recognized name -> Just p.ty
          _ -> Nothing
      hasVoid d t
        | d >= 8 = false
        | otherwise = case resolve defs t of
            TVoid -> true
            TUnion parts -> A.any (hasVoid (d + 1)) parts
            _ -> false
      candidates = case target of
        TUnion parts -> A.mapMaybe fulfillment parts
        _ | Just inner <- thenableArg defs target -> [inner]
        _ -> case resolve defs target of
          TUnion parts -> A.mapMaybe fulfillment parts
          TNamed _ name [p] | Async.recognized name -> [p.ty]
          _ -> []
  in case candidates of
    [] -> if hasVoid 0 target then TVoid else TInfer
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
          let candidate = check scope Satisfaction (-1) hint expr
          in if A.null candidate.errors then candidate else inferReturn scope hint expr
        expr -> inferReturn scope hint expr
      checked = case value of
        _ | not (inferred env.cold.returnHint) ->
          let hint = case value of
                Call _ _ _ _ -> union [env.cold.returnHint, TNamed (-2) "PromiseLike" [{ at: -1, ty: env.cold.returnHint }]]
                New _ _ _ _ -> union [env.cold.returnHint, TNamed (-2) "PromiseLike" [{ at: -1, ty: env.cold.returnHint }]]
                _ -> env.cold.returnHint
          in adopt env hint value
        Conditional _ _ _ _ | not (inferred env.cold.result) -> adopt env env.cold.result value
        Binary start rightAt op a b | logical op, not (inferred env.cold.result) ->
          shortCircuit env env.cold.result Nothing start rightAt op a b
        Call pos callee@(Member _ (Identifier _ "Promise") "resolve") [] [obj@(ObjectLit _ _)]
          | (case Scope.findValue "Promise" env of
               Nothing -> true
               Just b -> b.level < 0)
          , not (inferred env.cold.result) ->
            infer env (Call pos callee [{at: pos, ty: env.cold.result}] [obj])
        Call _ _ _ _ | not (inferred env.cold.result) ->
          let asyncTarget = union [env.cold.result, TNamed (-2) "PromiseLike" [{ at: -1, ty: env.cold.result }]]
          in expression env asyncTarget value
        New _ _ _ _ | not (inferred env.cold.result) ->
          let asyncTarget = union [env.cold.result, TNamed (-2) "PromiseLike" [{ at: -1, ty: env.cold.result }]]
          in expression env asyncTarget value
        Unary _ "await" _ | not (inferred env.cold.result) -> expression env env.cold.result value
        _ | contextual -> check env Assignment at env.cold.result value
        _ -> infer env value
      result = Async.unwrap (resolve env.defs) union at 1058 checked.ty
      issues = if contextual || inferred env.cold.result || not (A.null result.errors) then []
               else mismatch env.defs Assignment at result.ty env.cold.result
      ty = case value of
        Missing _ -> TVoid
        _ -> result.ty
  in { ty, errors: checked.errors <> result.errors <> issues }

bindingAt :: Context -> String -> Int
bindingAt env name = case Scope.findValue name env of
  Just b -> b.at
  Nothing -> -1

-- The contextual result of a block-bodied callback is an inference hint,
-- not an explicit return annotation. Compare the completed function at its
-- use site. A nested function or tuple still needs the return context.
inferReturn :: Context -> Type -> Expr -> Typed
inferReturn env target expr = case expr of
  Arrow start ns ps result spec body ->
    functionValue false env Nothing Assignment (-1) target start ns ps result spec body
  Call _ _ _ _ -> expression env target expr
  New _ _ _ _ | not (openResult target) -> expression env target expr
  Binary start rightAt op a b | logical op ->
    shortCircuitWith true env target Nothing start rightAt op a b
  Conditional start cond yes no ->
    let test = guardValue env start cond [Expression yes] false
        a = inferReturn (branchResult start test env cond true) target yes
        b = inferReturn (branchResult start test env cond false) target no
    in { ty: combineFreshUnion env.defs [ { fresh: isFreshLiteral yes, ty: a.ty }, { fresh: isFreshLiteral no, ty: b.ty } ]
       , errors: test.errors <> a.errors <> b.errors }
  -- Preserve literal element contexts while inferring the actual
  -- tuple. The final callback comparison checks its complete shape.
  ArrayLit start items | tuple@(TTuple _ _) <- resolve env.defs target ->
    contextualArray env tuple [tuple] start items
  ObjectLit _ _ | TObject _ <- target
    , inputs <- literalInputs env.defs target expr, not (inferred inputs) ->
      checkReceiver env Assignment (-1) TInfer inputs Nothing expr
  ObjectLit _ _ -> literal expr
  ArrayLit _ _ -> literal expr
  _ -> infer env expr
  where
  literal value =
    let candidate = check env Satisfaction (-1) target value
        -- A fresh literal can be wider than its hint. Keep diagnostics
        -- inside contextual callbacks when only their bodies fail.
        conflict d = d.at < 0 || A.elem d.code [1360, 2322, 2353, 2418, 2559, 2739, 2741, 4104]
    in if not (A.any conflict candidate.errors) then candidate
       else if openResult target && A.all (\d -> d.at >= 0 && d.code /= 2353) candidate.errors then candidate { ty = target }
       else case value of
         ObjectLit _ _ | inputs <- literalInputs env.defs target value, not (inferred inputs) ->
           checkReceiver env Assignment (-1) TInfer inputs Nothing value
         _ -> infer env value

-- Snapshot local/narrowable `typeof` queries in a function signature while
-- preserving symbolic self-queries, dynamic-import queries, top-level
-- function references, and unfinalized hoisted signatures containing TInfer.
captureFunctionQueries :: Scope.Context -> Int -> String -> Type -> Type
captureFunctionQueries env at name fnTy =
  if Set.isEmpty env.cold.queries then fnTy
  else captureQueries lookupSafe fnTy
  where
  hasInferTy = case _ of
    TInfer -> true
    TNamed _ _ args -> A.any (hasInferTy <<< _.ty) args
    TArray t -> hasInferTy t
    TReadonlyArray t -> hasInferTy t
    TTuple _ els -> A.any hasInferTy els
    TSlot _ _ _ _ t -> hasInferTy t
    TUnion ts -> A.any hasInferTy ts
    TIntersection ts -> A.any hasInferTy ts
    TObject fs -> A.any (hasInferTy <<< _.ty) fs
    TFunction _ ps r -> A.any (hasInferTy <<< _.ty) ps || hasInferTy r
    TIndexed _ a b -> hasInferTy a || hasInferTy b
    TKeyOf t -> hasInferTy t
    TConditional _ a b c d -> hasInferTy a || hasInferTy b || hasInferTy c || hasInferTy d
    TMapped m -> hasInferTy m.keys || hasInferTy m.value || (not (inferred m.rename) && hasInferTy m.rename)
    TPredicate _ _ _ _ t -> hasInferTy t
    _ -> false
  lookupSafe n
    | n == name || CU.take 7 n == "import(" = Nothing
    | otherwise = case Scope.findValue n env of
        Just b
          | b.at == at -> Nothing
          | b.fn == 0 && b.level <= 0 && b.storage == "function" -> Nothing
          | not (hasInferTy b.declared) -> Just b.declared
          | not (hasInferTy b.ty) -> Just b.ty
        _ -> Nothing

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
  TMapped _ -> true
  TInference _ _ _ -> true
  _ -> false

signature :: Maybe Type -> Use -> Boolean -> Context -> Maybe Recursion.Cycle -> Int -> ReturnSpec -> Array TypeParam -> Array Param -> Type -> Array Stmt -> Type -> Typed
signature assigned use explicitResult parent cycle origin spec typeParams raw result body target =
  if parent.cold.inferOnly && inferred target && explicitResult && not (inferred result || tupleHint result)
     && not spec.generator && A.all (\p -> not (inferred p.ty) && isNothing p.pattern) raw then
    let checkDefs0 = parameters parent.defs typeParams
        checkDefs = if spec.dynamicThis && memberDef "this" checkDefs0 then Map.delete "this" checkDefs0 else checkDefs0
        actual = if isTrivialValidType result || not (hasNamedArityError true checkDefs result) then result else TAny
        ty = if A.null typeParams then TFunction typeParams raw actual
             else Scope.captureParametersLeave parent typeParams typeParams raw actual
    in { ty, errors: [] }
  else
  let at = spec.at
      capture = if A.null typeParams
                then { env: parent, enter: identity, leave: TFunction }
                else Scope.captureParameters parent typeParams
      thisDef = if spec.dynamicThis then lookupDef "this" capture.env.defs else Nothing
      outerThis = case thisDef of
        Just def@(Parameter _) ->
          let key = "#outerThis#" <> show origin
              toOuter = substitute (Map.singleton "this" (TNamed (-4) key []))
              fromOuter = substitute (Map.singleton key (TNamed (-4) "this" []))
              remapBinding b =
                if mayReferTo (_ == "this") b.ty || mayReferTo (_ == "this") b.declared
                  then b { ty = toOuter b.ty, declared = toOuter b.declared }
                  else b
              remapRead g = if mayReferTo (_ == "this") g.ty then g { ty = toOuter g.ty } else g
          in Just { key, def, toOuter, fromOuter, remapBinding, remapRead }
        _ -> Nothing
      env = case outerThis of
        Just ot ->
          capture.env
            { defs = Map.insert ot.key ot.def (Map.delete "this" capture.env.defs)
            , localDefs = Set.insert ot.key capture.env.localDefs
            , locals = map ot.remapBinding capture.env.locals
            , reads = map ot.remapRead capture.env.reads }
        Nothing -> case thisDef of
          Just _ -> capture.env { defs = Map.delete "this" capture.env.defs }
          Nothing -> capture.env
      targetDefs = env.defs
      noTarget = inferred target
      enteredTarget = if noTarget then TInfer else case outerThis of
        Just ot -> ot.toOuter (capture.enter target)
        Nothing -> capture.enter target
      rawTarget = if noTarget then TInfer else resolve targetDefs enteredTarget
      collectCalls d t
        | d >= 8 = []
        | otherwise = case resolve targetDefs t of
            f@(TFunction _ _ _) -> [f]
            TObject fs -> A.concatMap (\f -> if isCall f then collectCalls (d + 1) f.ty else []) fs
            TIntersection parts -> A.concatMap (collectCalls (d + 1)) parts
            TUnion parts -> case A.filter (\p -> case resolve targetDefs p of
              TNull -> false
              TUndefined -> false
              _ -> true) parts of
              [one] -> collectCalls (d + 1) one
              _ -> []
            _ -> []
      combineOverloads sigs = case sigs of
        [] -> Nothing
        [one] -> Just one
        _ ->
          let rawRuntime = runtimeParameters raw
              rawArity = A.length rawRuntime
              rawHasRest = A.any _.rest rawRuntime
              coversArity = case _ of
                TFunction _ ps _ ->
                  let rps = expandRest targetDefs (runtimeParameters ps)
                  in rawHasRest || A.any _.rest rps || rawArity <= A.length rps
                _ -> false
              matching = case A.filter coversArity sigs of
                [] -> []
                ms -> ms
          in case matching of
            [one] -> Just one
            ms | Just (TFunction fns fps _) <- A.head ms ->
              let aligned = map (\s -> case s of
                    TFunction ns ps ret
                      | A.length ns == A.length fns && not (A.null ns) ->
                          let sub = instantiate ns (map (\p -> TNamed (-1) p.name []) fns)
                              ps' = map (\p -> p { ty = substitute sub p.ty }) ps
                          in TFunction fns ps' (substitute sub ret)
                      | otherwise -> s
                    other -> other) ms
                  sameGenerics = A.all (case _ of
                    TFunction ns _ _ -> A.length ns == A.length fns &&
                      (let sub = instantiate ns (map (\p -> TNamed (-1) p.name []) fns)
                       in A.all identity (A.zipWith (\a b -> sameType (substitute sub a.constraint) b.constraint) ns fns))
                    _ -> false) ms
                  expanded = map (case _ of
                    TFunction _ ps _ -> expandRest targetDefs (runtimeParameters ps)
                    _ -> []) aligned
                  maxLen = foldl (\acc ps -> max acc (A.length ps)) 0 expanded
                  paramAt i =
                    let atI ps = case A.index ps i of
                          Just p -> Just p
                          Nothing -> case A.last ps >>= Library.restType of
                            Just el -> Just { at: -1, name: "", ty: el, optional: false, rest: false, pattern: Nothing }
                            Nothing -> Nothing
                        choices = A.mapMaybe atI expanded
                        opt = A.length choices < A.length expanded || A.any _.optional choices
                        isRest = not (A.null choices) && A.all _.rest choices
                        name = fromMaybe "" (map _.name (A.head choices))
                        paramTy p = if p.rest && not isRest then fromMaybe p.ty (Library.restType p) else p.ty
                    in { at: -1, name, ty: union (map paramTy choices), optional: opt, rest: isRest, pattern: Nothing }
                  mergedParams = if maxLen == 0 then [] else map paramAt (A.range 0 (maxLen - 1))
                  rets = A.nubByEq sameType (A.mapMaybe (case _ of
                    TFunction _ _ r -> Just r
                    _ -> Nothing) aligned)
                  -- Keep `this` parameter if every signature starts with one.
                  thisParam = case A.head fps of
                    Just tp | tp.name == "this" ->
                      let tps = A.mapMaybe (case _ of
                            TFunction _ ps _ -> case A.head ps of
                              Just p | p.name == "this" -> Just p.ty
                              _ -> Nothing
                            _ -> Nothing) aligned
                      in if A.length tps == A.length aligned then [tp { ty = union tps }] else []
                    _ -> []
              in if not sameGenerics then Nothing
                 else Just (TFunction fns (thisParam <> mergedParams) (intersectTypes rets))
            _ -> Nothing
      extractContext d t
        | d >= 8 = Nothing
        | otherwise = case resolve targetDefs t of
            f@(TFunction _ _ _) -> Just f
            TObject fs -> combineOverloads (A.concatMap (\f -> if isCall f then collectCalls (d + 1) f.ty else []) fs)
            TIntersection parts -> combineOverloads (A.concatMap (collectCalls (d + 1)) parts)
            TUnion parts ->
              let armSigs = A.mapMaybe (extractContext (d + 1)) parts
                  hasTop = A.any (\p -> case resolve targetDefs p of
                    TAny -> true
                    TUnknown -> true
                    _ -> false) parts
              in if hasTop || A.null armSigs then Nothing
                 else case armSigs of
                   [one] -> Just one
                   _ -> case A.head armSigs of
                     Just (TFunction fns fps _) ->
                       let fRts = expandRest targetDefs (runtimeParameters fps)
                           sameSig = case _ of
                             TFunction ns ps _ | A.length ns == A.length fns ->
                               let rts = expandRest targetDefs (runtimeParameters ps)
                               in A.length rts == A.length fRts &&
                                  A.all identity (A.zipWith (\a b -> a.optional == b.optional && a.rest == b.rest && sameType (resolve targetDefs a.ty) (resolve targetDefs b.ty)) fRts rts)
                             _ -> false
                           rets = A.mapMaybe (case _ of
                             TFunction _ _ r -> Just r
                             _ -> Nothing) armSigs
                       in if A.all sameSig armSigs then Just (TFunction fns fps (union rets)) else Nothing
                     _ -> Nothing
            t'@(TIndexed _ _ _) ->
              let app = apparent targetDefs t'
              in if sameType app t' then Nothing else extractContext (d + 1) app
            _ -> Nothing
      function = if noTarget then TInfer else fromMaybe rawTarget (extractContext 0 rawTarget)
      bodyReturnExprs stmts = A.concatMap go stmts
        where
        go = case _ of
          Return _ e -> [e]
          Block xs -> A.concatMap go xs
          If _ t f -> A.concatMap go t <> A.concatMap go f
          Try a h c -> A.concatMap go a <> maybe [] (A.concatMap go <<< _.body) h <> A.concatMap go c
          Switch _ cs -> A.concatMap (A.concatMap go <<< _.body) cs
          Loop _ _ _ b -> A.concatMap go b
          ForEach _ _ _ _ _ _ b -> A.concatMap go b
          Labelled _ _ s -> go s
          _ -> []
      isDirectReturnExpr = case _ of
        Call _ _ _ _ -> true
        New _ _ _ _ -> true
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Arrow _ _ _ _ _ _ -> true
        _ -> false
      directReturnBody _ =
        let rs = bodyReturnExprs body
        in not (A.null rs) && A.all isDirectReturnExpr rs
      adoptReturnGenerics = if noTarget then Nothing else case function of
        TFunction ns _ _ | A.null typeParams && not (A.any (inferred <<< _.ty) raw) && inferred result && not (A.null ns) && directReturnBody unit ->
          let freshName i p = "#ctx" <> show at <> "." <> show i <> "#" <> p.name
              freshIds = A.mapWithIndex freshName ns
              ren = instantiate ns (map (\n -> TNamed (-1) n []) freshIds)
              renamedParams = A.zipWith (\n p -> (mapBound (substitute ren) p) { name = n }) freshIds ns
          in Just { params: renamedParams, sub: ren }
        _ -> Nothing
      names = if noTarget then typeParams else case function of
        TFunction ns _ _ | A.null typeParams && A.any (inferred <<< _.ty) raw -> ns
        _ | Just adopted <- adoptReturnGenerics -> adopted.params
        _ -> typeParams
      defs = if A.null names then env.defs else parameters env.defs names
      -- The receiver is a pseudo-parameter. Contextual argument positions
      -- count only runtime values. Arrows retain their lexical receiver.
      signatureParams = if noTarget then [] else case function of
        TFunction _ params _ -> expandRest env.defs params
        _ -> []
      hasCtxParams = not (noTarget || A.null raw)
      rawContext = if not hasCtxParams then [] else case function of
        TFunction _ params _ -> case A.head raw of
          Just p | p.name == "this" -> params
          _ -> runtimeParameters params
        _ -> []
      contextual = if not hasCtxParams then [] else case A.head raw of
        Just p | p.name == "this" -> signatureParams
        _ -> runtimeParameters signatureParams
      variadic = if not hasCtxParams then Nothing else A.last contextual >>= (\p -> if p.rest then Library.restType (p { ty = apparent defs p.ty }) else Nothing)
      canInfer = if not hasCtxParams then false else case variadic of
        Just _ -> true
        _ -> required (runtimeParameters raw) <= A.length (runtimeParameters signatureParams)
      param i p
        | not canInfer || not (inferred p.ty) = p
        | p.rest = case A.index rawContext i of
            Just q | q.rest -> p { ty = q.ty }
            _ -> case variadic of
              Just element -> p { ty = TArray element }
              _ | TFunction _ _ _ <- function ->
                p { ty = parameterTuple (A.drop i contextual) }
              _ -> p
        | otherwise = case A.index contextual i of
            Just t | not t.rest -> p { ty = optional (t.optional && not p.optional) t.ty }
            _ -> p { ty = fromMaybe p.ty variadic }
      ps = if not hasCtxParams then raw else A.mapWithIndex param raw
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
      isCtorFn = inner.cold.constructorFn == inner.fn
      ctorParamDefs = if isCtorFn && memberDef "this" defs then Map.delete "this" defs else defs
      localCtorParamDefs = if isCtorFn && memberDef "this" locals.env.defs then Map.delete "this" locals.env.defs else locals.env.defs
      issues i p
        | not p.rest && inferred p.ty, Just pattern <- p.pattern = implicit pattern
        | spec.async && p.name == "await" = [diagnostic p.at 1359 "Identifier expected. 'await' is a reserved word that cannot be used here."]
        | not p.rest && inferred p.ty =
            [diagnostic p.at 7006 ("Parameter '" <> p.name <> "' implicitly has an 'any' type.")]
        -- A contextual input belongs to the signature that supplied it.
        -- Its generic names may be bound only in that declaration.
        | not p.rest, Just original <- A.index raw i, inferred original.ty = []
        | not p.rest =
            if isTrivialValidType p.ty then []
            else Scope.annotationCycle locals.env p.at p.name p.ty <>
                 Scope.checkNames locals.env localCtorParamDefs (\scope -> typeErrorsIn locals.env scope p.ty)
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
                  TInfer -> (if Defaults.defaulted p then [] else [diagnostic p.at 7019 ("Rest parameter '" <> p.name <> "' implicitly has an 'any[]' type.")])
                    <> (if p.optional && not explicitResult then [diagnostic p.at 2370 "A rest parameter must be of an array type."] else [])
                  TAny -> []
                  t | not p.optional && (collection 0 t || deferredBound defs p.ty (TReadonlyArray TAny)) -> []
                  _ -> [diagnostic p.at 2370 "A rest parameter must be of an array type."]
                restTypeErrs = if isTrivialValidType p.ty then [] else typeErrorsIn locals.env defs p.ty
            in position <> array <> opt <> restTypeErrs
      -- A later write, including one in a closure or another parameter
      -- initializer, breaks the relationship between parameter bindings.
      parameterWrites = if patterned then assignments (A.mapMaybe (map Expression <<< _.pattern) ps <> body) else Set.empty
      sanitizeParamTy paramTy =
        if isTrivialValidType paramTy || not (hasUnknownNamed ctorParamDefs paramTy) then paramTy
        else
          let errs = Scope.checkNames inner ctorParamDefs (\sc -> typeErrorsNoSuggest sc paramTy)
              unresolved pos = A.any (\d -> d.at == pos && d.code == 2304) errs
              clean = case _ of
                TNamed pos _ _ | unresolved pos -> TAny
                TNamed pos n args -> TNamed pos n (map (\a -> a { ty = clean a.ty }) args)
                TUnion ts -> TUnion (map clean ts)
                TIntersection ts -> TIntersection (map clean ts)
                TArray t -> TArray (clean t)
                TReadonlyArray t -> TReadonlyArray (clean t)
                TTuple info ts -> TTuple info (map clean ts)
                TObject fs -> TObject (map (\f -> f { ty = clean f.ty }) fs)
                TFunction ns qs ret -> TFunction ns (map (\q -> q { ty = clean q.ty }) qs) (clean ret)
                other -> other
          in if A.any (\d -> d.code == 2304) errs then clean paramTy else paramTy
      arg scope p = case p.pattern of
        Nothing ->
          let contextualParam = not noTarget && A.any (\r -> r.at == p.at && inferred r.ty) raw
              safeTy = if not p.rest && not (inferred p.ty) && not contextualParam then sanitizeParamTy p.ty else p.ty
          in scope { env = bind scope.env p.at "parameter" p.name (optional p.optional safeTy) true }
        Just pattern ->
          let illegalOpt = p.optional && not (Defaults.defaulted p)
              optErr = if illegalOpt then [diagnostic p.at 2463 "A binding pattern parameter cannot be optional in an implementation signature."] else []
              ty = if illegalOpt then p.ty else optional p.optional p.ty
              linked = related parameterWrites scope.env pattern ty
              typedByCaller = not (A.null contextual) && not (inferred p.ty) &&
                A.any (\r -> r.at == p.at && inferred r.ty) raw
              declared = if typedByCaller then contextualParameter check linked pattern ty
                         else destructure check inferInputs linked "parameter" pattern ty (Missing p.at)
          in declared { errors = scope.errors <> optErr <> declared.errors }
      generator = if spec.generator then Just (Generators.signature defs spec.async at result enteredTarget) else Nothing
      -- An annotated generator checks each return immediately. An inferred
      -- callback instead compares the completed generator at its use site.
      invalidReturn = explicitResult && not (isTrivialValidType result) && hasNamedArityError true defs result
      expected = case generator of
        Just g | g.explicit -> g.types.returned
        Just _ -> TInfer
        Nothing | invalidReturn -> TAny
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
      hint = case generator of
        Just g | not g.explicit -> g.types.returned
        _ | noTarget -> TInfer
        _ -> case function of
          TFunction _ _ TVoid | not spec.async -> TInfer
          TFunction _ _ TUnknown -> TInfer
          TFunction _ _ (TPredicate _ _ _ _ _) -> TInfer
          TFunction _ _ t | inferred result && not spec.generator ->
            let t' = case adoptReturnGenerics of
                  Just adopted -> substitute adopted.sub t
                  Nothing -> t
            in if spec.async then promisedResult defs t' else t'
          _ -> TInfer
      innerDefs = case spec.self of
        Nothing -> defs
        Just _ -> if A.null names then lexical.defs else parameters lexical.defs names
      innerLocalDefs = if A.null names then lexical.localDefs
                       else foldl (\s p -> Set.insert p.name s) lexical.localDefs names
      inner = lexical { level = env.level + 1, fn = env.fn + 1, defs = innerDefs, localDefs = innerLocalDefs
                  , cold = lexical.cold
                      { fnLevel = env.level + 1
                      , result = expected, async = spec.async, returnHint = hint
                      , explicitResult = explicitResult
                      , cycle = if inferred result || not explicitResult then cycle else Nothing
                      , generator = map (\g -> { explicit: g.explicit, types: g.types }) generator
                      , expandoCandidates = Set.empty
                      , expandoConstArrows = Set.empty } }
      receiver = if not spec.dynamicThis then inner else
        let cleaned = inner { locals = Map.delete "super" (Map.delete "this" inner.locals)
                            , defs = if Set.member "this" inner.cold.queries then Map.delete (queryKey "this") inner.defs else inner.defs }
            fresh = bind cleaned origin "arguments" "arguments" (Library.reference "IArguments") true
        in case A.head signatureParams of
          Just p | p.name == "this" -> bind fresh origin "this" "this" p.ty true
          _ | Just ty <- assigned -> bind fresh origin "this" "this" ty true
          _ -> fresh
      -- Ordinary functions own new.target even where contextual typing
      -- supplies this. Arrows retain both the target and its flow facts.
      withTarget
        | not spec.ownsNewTarget || receiver.cold.constructorFn == receiver.fn = receiver
        | otherwise =
            case cycle of
              Just owner | Just b <- Scope.findValue owner.target.name (if owner.outer >= 0 then env else lexical)
                , b.at == owner.target.at ->
                  -- Keep the symbol's signature as well as its query.
                  -- A parameter or a local may shadow the function name.
                  let key = owner.target.name
                      ty = if Set.member key lexical.cold.queries && key /= "default" then TQuery b.at key [] else b.ty
                  in put receiver "new.target" (b { ty = ty, declared = b.ty, storage = "new.target"
                    , assigned = true, explicit = true, fn = receiver.fn, level = receiver.level })
              _ -> bind receiver origin "new.target" "new.target" (Scope.provisional spec names ps result) true
      bound = Defaults.parameters check arg withTarget raw ps
      locals = bound.scope
      returnCheck = if not explicitResult || isTrivialValidType result then []
                    else Scope.checkNames locals.env locals.env.defs (\scope -> (if locals.env.cold.suppressSuggestions then returnErrorsNoSuggest else returnErrors) scope ps result)
      bodyEnv = if not explicitResult then locals.env
                else case expected of
                  q@(TQuery _ _ _) ->
                    let resolved = if A.null returnCheck then resolve locals.env.defs q else TAny
                    in locals.env { cold = locals.env.cold { result = resolved } }
                  _ -> locals.env
      checked0 = block bodyEnv body
      -- When an unannotated self-recursive function produces diagnostics during
      -- its first pass (where its own return type was provisional `TInfer` -> `any`)
      -- yet infers a concrete non-`any` return type, re-check the body once with
      -- the inferred return type bound on its own symbol.
      inferredReturn0 ty = case ty, use of
        TUnique _ _, Argument -> ty
        TUnique _ _, _ | inferred hint || assignable defs TSymbol hint -> TSymbol
        _, _ -> ty
      hasUndefined TUndefined = true
      hasUndefined (TUnion ts) = A.any hasUndefined ts
      hasUndefined _ = false
      inferBodyRet ch
        | A.null ch.returns && not spec.declaration && ch.exits && not spec.generator = TNever
        | A.all _.bare ch.returns =
            if not spec.generator && not (inferred hint) && hasUndefined (resolve defs hint) then TUndefined else TVoid
        | otherwise = inferredReturn0 (returnUnion ch.env.defs ch.exits ch.returns)
      checked = case cycle of
        Just owner
          | inferred result && not spec.generator && not spec.async
          , not (A.null checked0.errors)
          , not (A.any (\p -> p.name == owner.target.name) ps)
          , Just b <- Scope.findValue owner.target.name bodyEnv, b.at == owner.target.at ->
            let ret0 = inferBodyRet checked0
            in if not (isAny ret0 || inferred ret0 || sameType ret0 TNever || sameType ret0 TVoid) then
                 let refinedSelf = Scope.provisional spec names ps ret0
                     bodyEnv2 = put bodyEnv owner.target.name (b { ty = refinedSelf, declared = refinedSelf })
                 in block bodyEnv2 body
               else checked0
        _ -> checked0
      -- A non-returning expression infers never. Declarations and
      -- class methods keep void for compatibility with overrides.
      actual =
        if explicitResult && not (inferred result || tupleHint result) then
          if invalidReturn then TAny else result
        else
          let inferredResult = inferBodyRet checked
          in if not (inferred result || tupleHint result)
                && not (not (inferred inferredResult) && not (isAny inferredResult) && not (sameType inferredResult TNever) && assignable defs inferredResult result)
             then if invalidReturn then TAny else result
             else if spec.generator then Generators.inferredType defs spec.async checked.yields inferredResult
             else if spec.async then Async.promise inferredResult
             else case body, checked.returns of
               [Return _ (Call _ _ _ args)], [{ ty: TPredicate _ _ i false targetType }]
                 | Just arg@(Identifier pos name) <- A.index args i ->
                   let params = runtimeParameters ps
                       after = Scope.narrowBy locals.env arg true (Just targetType)
                   in case A.findIndex (\p -> p.name == name && not p.rest) params, Scope.findValue name after of
                     Just index, Just b | not (isAny b.ty) && (isAny b.declared || not (assignable env.defs b.declared b.ty)) ->
                       case b.ty of
                         TNever -> TBoolean
                         _ -> TPredicate pos name index false b.ty
                     _, _ -> TBoolean
               [Return _ (Unary _ "!" inner@(Call _ _ _ args))], _
                 | TPredicate _ _ i false targetType <- (testValue locals.env inner).ty
                 , Just arg@(Identifier pos name) <- A.index args i ->
                   let params = runtimeParameters ps
                       after = Scope.narrowBy locals.env arg false (Just targetType)
                   in case A.findIndex (\p -> p.name == name && not p.rest) params, Scope.findValue name after of
                     Just index, Just b | not (isAny b.ty) && (isAny b.declared || not (assignable env.defs b.declared b.ty)) ->
                       case b.ty of
                         TNever -> TBoolean
                         _ -> TPredicate pos name index false b.ty
                     _, _ -> TBoolean
               _, _ -> inferredPredicate locals.env (runtimeParameters ps) body inferredResult
      move d = if spec.async && inferred result && (d.code == 1058 || d.code == 1062) then d { at = origin } else d
      missing = case resolve bodyEnv.defs bodyEnv.cold.result of
        _ | checked.exits || spec.generator && inferred result -> []
        TUnknown | spec.async && not spec.generator && A.null checked.returns ->
          [diagnostic at 2355 "A function whose declared type is neither 'undefined', 'void', nor 'any' must return a value."]
        _ | assignable bodyEnv.defs TUndefined bodyEnv.cold.result -> []
        TNever -> [diagnostic at 2534 "A function returning 'never' cannot have a reachable end point."]
        _ | A.null checked.returns ->
          [diagnostic at 2355 "A function whose declared type is neither 'undefined', 'void', nor 'any' must return a value."]
        _ -> [diagnostic at 2366 "Function lacks ending return statement and return type does not include 'undefined'."]
      localTypeNames = A.concatMap case _ of
        Alias _ n _ _ _ -> [n]
        Class cls -> [cls.name]
        Block stmts -> localTypeNames stmts
        If _ yes no -> localTypeNames yes <> localTypeNames no
        Loop _ _ _ stmts -> localTypeNames stmts
        ForEach _ _ _ _ _ _ stmts -> localTypeNames stmts
        Switch _ clauses -> A.concatMap (localTypeNames <<< _.body) clauses
        Labelled _ _ s -> localTypeNames [s]
        Try b h c -> localTypeNames b <> fromMaybe [] (map (localTypeNames <<< _.body) h) <> localTypeNames c
        _ -> []
      inlineLocals ty
        | not (inferred result || tupleHint result) || Set.size checked.env.localDefs <= Set.size bodyEnv.localDefs || isTrivialValidType ty = ty
        | otherwise =
            let names' = A.nub (localTypeNames body)
                defOf n = case Map.lookup n checked.env.defs of
                  Just (AliasBody ps bodyTy _ level false) | level >= bodyEnv.level && not (mentionsTypeName n bodyTy) ->
                    Just { name: n, params: ps, body: bodyTy }
                  _ -> Nothing
                localDefs = A.mapMaybe defOf names'
                step t = foldl (\acc d -> inlineAlias d.name d.params d.body acc) t (A.reverse localDefs)
                loop n t
                  | n <= 0 || not (A.any (\d -> mentionsTypeName d.name t) localDefs) = t
                  | otherwise = loop (n - 1) (step t)
            in if A.null localDefs then ty else loop (A.length localDefs) ty
      exposed = inlineLocals actual
      leftTy = capture.leave names bound.params exposed
      finalTy = case outerThis of
        Just ot -> ot.fromOuter leftTy
        Nothing -> leftTy
      errs0 = if A.null names then [] else parameterErrors env.defs names
      errs1 = appendArr errs0 validity
      errs2 = if A.null ps then errs1 else appendArr errs1 (A.concat (A.mapWithIndex issues ps))
      errs3 = appendArr errs2 returnCheck
      errs4 = appendArr errs3 locals.errors
      errs5 = appendArr errs4 annotation
      errs6 = if A.null checked.errors then errs5 else appendArr errs5 (if spec.async && inferred result then map move checked.errors else checked.errors)
      errs7 = appendArr errs6 missing
  in { ty: finalTy, errors: errs7 }

-- A single fresh primitive widens on return. A union of different
-- literals preserves their alternatives, including a fall-through path.
-- Reduce redundant primitive literals before exposing the signature.
returnUnion :: Definitions -> Boolean -> Array ReturnEvidence -> Type
returnUnion defs exits values =
  let -- A query and its underlying symbol can denote the same choice.
      choice ty = case ty of
        TQuery _ _ _ | key@(TUnique _ _) <- resolve defs ty -> key
        TNamed _ name [] | Just (AliasBody [] _ _ _ _) <- lookupDef name defs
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
      reduceReturnUnion ty = case ty of
        TUnion ts | A.length ts >= 2 && A.length ts <= 16 ->
          let hasConcreteArray = A.any (\t -> case resolve defs t of
                TArray el -> not (sameType el TNever)
                _ -> false) ts
              hasConcreteRoArray = A.any (\t -> case resolve defs t of
                TReadonlyArray el -> not (sameType el TNever)
                _ -> false) ts
              hasTopAny = case _ of
                TNamed _ _ args -> A.any (isAny <<< resolve defs <<< _.ty) args
                TArray el -> isAny (resolve defs el)
                TReadonlyArray el -> isAny (resolve defs el)
                _ -> false
              anyArms = A.filter hasTopAny ts
              subsumed t = case t of
                TArray TNever -> hasConcreteArray
                TReadonlyArray TNever -> hasConcreteRoArray
                _ | not (A.null anyArms) && not (hasTopAny t) ->
                    A.any (\sup -> not (sameType t sup) && assignable defs t sup) anyArms
                _ -> false
              kept = A.filter (not <<< subsumed) ts
          in if A.length kept == A.length ts || A.null kept then ty else union kept
        _ -> ty
      combine _ =
        let split = A.partition _.fresh values
            declared = A.concatMap alternatives split.no
            shape value = case value.ty of
              TObject fields | not (A.any (covers fields) declared) -> Just fields
              _ -> Nothing
            fresh = A.mapMaybe shape split.yes
        in reduceReturnUnion (union (map (choice <<< _.ty) split.no <> case fresh of
             [] -> []
             [fields] -> [TObject fields]
             _ -> [Collection.objects fresh]))
      literal value = case value.ty of
        TObject _ -> true
        _ -> not value.fresh
      choices = if A.length values > 1 && A.any _.fresh values && A.all literal values then combine unit
                else reduceReturnUnion (union (map (choice <<< _.ty) values))
      simplify ts =
        let n = A.length ts
            scan i hb ht hf hn hs bl nl sl
              | i >= n = { hb, ht, hf, hn, hs, bl, nl, sl }
              | otherwise = case A.index ts i of
                  Nothing -> { hb, ht, hf, hn, hs, bl, nl, sl }
                  Just TBoolean -> scan (i + 1) true ht hf hn hs bl nl sl
                  Just (TLiteral "true" TBoolean) -> scan (i + 1) hb true hf hn hs true nl sl
                  Just (TLiteral "false" TBoolean) -> scan (i + 1) hb ht true hn hs true nl sl
                  Just (TLiteral _ TBoolean) -> scan (i + 1) hb ht hf hn hs true nl sl
                  Just TNumber -> scan (i + 1) hb ht hf true hs bl nl sl
                  Just (TLiteral _ TNumber) -> scan (i + 1) hb ht hf hn hs bl true sl
                  Just TString -> scan (i + 1) hb ht hf hn true bl nl sl
                  Just (TLiteral _ TString) -> scan (i + 1) hb ht hf hn hs bl nl true
                  Just _ -> scan (i + 1) hb ht hf hn hs bl nl sl
            st = scan 0 false false false false false false false false
            both = st.ht && st.hf
            dropBool = st.hb || both
            needsFilter = (dropBool && st.bl) || (st.hn && st.nl) || (st.hs && st.sl)
        in if not needsFilter then TUnion ts
           else
             let retain = case _ of
                   TLiteral _ TBoolean -> not dropBool
                   TLiteral _ TNumber -> not st.hn
                   TLiteral _ TString -> not st.hs
                   _ -> true
                 remaining = A.filter retain ts
             in if both && not st.hb then union (A.cons TBoolean remaining)
                else case remaining of
                  [only] -> only
                  many -> TUnion many
      finishOne v = case choice v.ty of
        TNever | not exits -> TVoid
        TVoid -> TVoid
        u@(TUnion _) -> case reduceReturnUnion (union [u]) of
          TNever | not exits -> TVoid
          TVoid -> TVoid
          TUnion ts -> optional (not exits) (simplify ts)
          t | not exits -> optional true t
          t | v.keep -> t
          t -> widen t
        t | not exits -> optional true t
        t | v.keep -> t
        t -> widen t
  in case values of
    [v] -> finishOne v
    _ -> case choices of
      TNever | not exits -> TVoid
      TVoid -> TVoid
      TUnion ts -> optional (not exits) (simplify ts)
      t | not exits -> optional true t
      t | A.any _.keep values -> t
      t -> widen t

-- TS 5.5 inferred type predicates: infer `p is T` from a single boolean
-- return expression when narrowing `p` on the true path yields a strictly
-- narrower non-never type and the if-and-only-if soundness check holds
-- (assuming `p: trueTy`, the false path is impossible and `falseTy <: expectedFalse`).
inferredPredicate :: Context -> Array Param -> Array Stmt -> Type -> Type
inferredPredicate env ps [Return _ test] TBoolean =
  let mutated = assignments [Return (-1) test]
      paramSet = Set.fromFoldable (A.mapMaybe (\p -> if p.rest || isJust p.pattern || p.name == "this" || p.name == "" then Nothing else Just p.name) ps)
      used = if Set.isEmpty paramSet then Set.empty else referencedNames paramSet Nil [Return (-1) test] Nil
      eligible p =
        not p.rest && not (isJust p.pattern) && p.name /= "this" && p.name /= ""
          && Set.member p.name used && not (Set.member p.name mutated)
          && let input = optional p.optional p.ty
                 rawInput = resolve env.defs input
             in not (isAny input || inferred input || sameType rawInput TNever || sameType rawInput TBoolean)
      eligibles = A.mapMaybe identity (A.mapWithIndex (\i p -> if eligible p then Just { i, p } else Nothing) ps)
  in if A.null eligibles then TBoolean
     else
       let afterTrue = narrow env test true
           trueCand { i, p } =
             let input = optional p.optional p.ty
             in case Scope.findValue p.name afterTrue of
               Just bt | not (sameTypeRef bt.ty input) ->
                 let trueTy = bt.ty
                     rawTrue = resolve env.defs trueTy
                 in if sameType rawTrue TNever || isAny trueTy
                       || assignable env.defs input trueTy
                       || not (assignable env.defs trueTy input) then Nothing
                    else Just { i, p, bt, input, trueTy }
               _ -> Nothing
           narrowedTrue = A.mapMaybe trueCand eligibles
       in if A.null narrowedTrue then TBoolean
          else
            let afterFalse = narrow env test false
                candidate { i, p, bt, input, trueTy } = case Scope.findValue p.name afterFalse of
                  Just bf ->
                    let falseTy = bf.ty
                        expectedFalse = case Scope.findValue p.name (Scope.narrowBy env (Identifier p.at p.name) false (Just trueTy)) of
                          Just b -> b.ty
                          Nothing -> input
                        refinedEnv = Scope.refined env p.name (bt { ty = trueTy })
                        retestedNever = case Scope.findValue p.name (narrow refinedEnv test false) of
                          Just b -> sameType (resolve env.defs b.ty) TNever
                          Nothing -> false
                    in if retestedNever && assignable env.defs falseTy expectedFalse
                       then Just (TPredicate p.at p.name i false trueTy)
                       else Nothing
                  Nothing -> Nothing
            in case A.mapMaybe candidate narrowedTrue of
                 [one] -> one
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
        Identifier _ name -> case Scope.findValue name env of
          Just b | not b.explicit -> Just (diagnostic (first callee) 2775 "Assertions require every name in the call target to be declared with an explicit type annotation.")
          _ -> Nothing
        Member _ owner _ -> root owner
        _ -> Just (diagnostic (first callee) 2776 "Assertions require the call target to be an identifier or qualified name.")
  in root callee

applyPredicate :: Context -> Expr -> Boolean -> Type -> Context
applyPredicate env expr positive result = case expr, result of
  Call _ fn _ args, TPredicate _ name i _ target ->
    let unwrapOpt (Optional o) = unwrapOpt o
        unwrapOpt o = o
        receiver = case fn of
          Member _ owner _ -> Just (unwrapOpt owner)
          Index _ owner _ -> Just (unwrapOpt owner)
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
narrow env expr positive = narrowWithFacts Map.empty 0 env expr positive

narrowDepth :: Int -> Context -> Expr -> Boolean -> Context
narrowDepth aliasDepth env expr positive = narrowWithFacts Map.empty aliasDepth env expr positive

narrowWithFacts :: Map.Map Int Typed -> Int -> Context -> Expr -> Boolean -> Context
narrowWithFacts facts aliasDepth env expr positive =
  let evalOrFact sc e = case Map.lookup (first e) facts of
        Just tv -> tv
        Nothing -> testValue sc e
  in case expr of
  Call _ _ _ _ -> narrowResult (evalOrFact env expr) env expr positive
  Chain _ _ inner@(Call _ _ _ _) ->
    if positive then
      let base = Scope.narrow env expr true
      in narrowResult (testValue base inner) base inner true
    else env
  Binary _ _ "=" _ _ -> narrowResult (evalOrFact env expr) env expr positive
  Unary _ "!" condition -> narrowWithFacts facts aliasDepth env condition (not positive)
  Binary at right op a b | A.elem op ["===", "==", "!==", "!="] ->
    let -- A comparison against a boolean literal can itself be the
        -- condition for a predicate call or another guard.
        tested test value =
          let branch = (positive == (op == "===" || op == "==")) == (value == "true")
          in case test of
            Binary _ _ inner _ _ | A.elem inner ["instanceof", "in", "===", "==", "!==", "!="] -> narrowWithFacts facts aliasDepth env test branch
            Identifier _ name | aliasDepth < 5, Just b' <- Scope.findValue name env
              , b'.storage == "const", Just entry <- Map.lookup b'.at env.aliases ->
                let base = Scope.narrow env expr positive
                in case entry.predicate of
                     Just pred@(TPredicate _ _ _ false _) -> applyPredicate base entry.expr branch pred
                     _ -> narrowWithFacts Map.empty (aliasDepth + 1) base entry.expr branch
            Call _ _ _ _ -> case (evalOrFact env test).ty of
              pred@(TPredicate _ _ _ false _) -> applyPredicate env test branch pred
              _ -> Scope.narrow env expr positive
            _ -> Scope.narrow env expr positive
        assignGuard lhs rhs = case lhs of
          Identifier _ name | Just b' <- Scope.findValue name env ->
            let rhsVal = testValue env rhs
                ty = Scope.assignedType env.defs b'.declared rhsVal
            in Scope.refined env name (b' { ty = ty, assigned = true })
          _ -> env
        equal = positive == (op == "===" || op == "==")
        loose = op == "==" || op == "!="
        needsEvalRhs = case _ of
          Call _ _ _ _ -> true
          Template _ _ -> true
          _ -> false
        narrowByOther base side other =
          if not equal then base
          else
            let rhsTy = resolve base.defs (evalOrFact base other).ty
                isParam t = case t of
                  TNamed _ n [] -> case lookupDef n base.defs of
                    Just (Parameter _) -> true
                    _ -> false
                  _ -> false
                nonUndef = not (isAny rhsTy) && not (assignable base.defs TUndefined rhsTy)
                  && (not loose || not (assignable base.defs TNull rhsTy))
                targetTy = if loose && assignable base.defs rhsTy (TUnion [TNull, TUndefined])
                           then union [rhsTy, TNull, TUndefined] else rhsTy
            in if isAny rhsTy || inferred rhsTy || isParam rhsTy then base
               else
                 let b1 = if nonUndef then case side of
                       Chain _ _ _ -> Scope.narrow base (Binary at right "!==" side (Literal at "undefined" TUndefined)) true
                       _ -> base
                       else base
                     curTy = Scope.accessPath b1 side >>= Scope.pathType b1
                     curIsAny = case curTy of
                       Just ct -> isAny (resolve b1.defs ct)
                       Nothing -> false
                     next = if curIsAny then base else Scope.narrowBy b1 side true (Just targetTy)
                     collapsed = case Scope.accessPath next side >>= Scope.pathType next of
                       Just t -> sameType (resolve next.defs t) TNever
                       Nothing -> false
                     isNullishVal t = case resolve b1.defs t of
                       TNull -> true
                       TUndefined -> true
                       TVoid -> true
                       _ -> false
                     allowCollapse = case curTy of
                       Just ct -> isNullishVal ct && not (isNullishVal targetTy)
                       Nothing -> false
                 in if collapsed && not allowCollapse then base else next
    in case a, b of
      _, Literal _ value TBoolean -> tested a value
      Literal _ value TBoolean, _ -> tested b value
      Unary uAt "typeof" (Binary _ _ "=" lhs rhs), Literal _ _ TString ->
        Scope.narrow (assignGuard lhs rhs) (Binary at right op (Unary uAt "typeof" lhs) b) positive
      Literal _ _ TString, Unary uAt "typeof" (Binary _ _ "=" lhs rhs) ->
        Scope.narrow (assignGuard lhs rhs) (Binary at right op a (Unary uAt "typeof" lhs)) positive
      Binary _ _ "=" lhs rhs, _ -> Scope.narrow (assignGuard lhs rhs) (Binary at right op lhs b) positive
      _, Binary _ _ "=" lhs rhs -> Scope.narrow (assignGuard lhs rhs) (Binary at right op a lhs) positive
      _, _ | needsEvalRhs b -> narrowByOther (Scope.narrow env expr positive) a b
      _, _ | needsEvalRhs a -> narrowByOther (Scope.narrow env expr positive) b a
      _, _ -> Scope.narrow env expr positive
  Binary _ _ op a b | (op == "&&" && positive) || (op == "||" && not positive) ->
    narrowWithFacts facts aliasDepth (narrowWithFacts facts aliasDepth env a positive) b positive
  Binary _ _ op _ _ | op == "&&" || op == "||" ->
    -- Flatten left-associative chains so `!(a1 && ... && an)` and `a1 || ... || an`
    -- run in O(n) rather than O(2^n): edge i assumes earlier operands took `not positive`.
    let flatten acc = case _ of
          Binary _ _ op' x y | op' == op -> flatten (flatten acc x) y
          term -> A.snoc acc term
        terms = flatten [] expr
        nTerms = A.length terms
        step state term =
          let isLast = state.i + 1 >= nTerms
          in case term of
            Call _ _ _ _ ->
              let tv = evalOrFact state.rest term
              in { i: state.i + 1
                 , edges: A.snoc state.edges (narrowResult tv state.rest term positive)
                 , rest: if isLast then state.rest else narrowResult tv state.rest term (not positive) }
            Unary _ "!" inner@(Call _ _ _ _) ->
              let tv = evalOrFact state.rest inner
              in { i: state.i + 1
                 , edges: A.snoc state.edges (narrowResult tv state.rest inner (not positive))
                 , rest: if isLast then state.rest else narrowResult tv state.rest inner positive }
            _ ->
              let branch = narrowWithFacts facts aliasDepth state.rest term positive
                  nextRest = if isLast then state.rest else narrowWithFacts facts aliasDepth state.rest term (not positive)
              in { i: state.i + 1, edges: A.snoc state.edges branch, rest: nextRest }
        edges = (foldl step { i: 0, edges: [], rest: env } terms).edges
        common = case A.uncons edges of
          Nothing -> Set.empty
          Just { head, tail } -> foldl (\acc e -> Set.intersection acc e.narrowed) head.narrowed tail
        merge current name =
          let bindings = A.mapMaybe (\e -> Scope.findValue name e) edges
          in case A.uncons bindings of
            Just { head, tail } | A.length bindings == A.length edges && A.all (\b -> b.at == head.at) tail ->
              let combined = foldl (\acc b -> (Evolving.merge acc b) { assigned = acc.assigned && b.assigned }) head tail
                  unchanged = case Scope.findValue name current of
                    Just prev -> prev.at == combined.at && prev.assigned == combined.assigned && sameType prev.ty combined.ty
                    Nothing -> false
              in if unchanged then current else Scope.refined current name combined
            _ -> current
        mergedValues = foldl merge env common
        mergeReads current = case A.uncons edges of
          Nothing -> current
          Just { head, tail } ->
            let carry acc fact =
                  let rest = A.mapMaybe (\e -> map _.ty (A.find (\g -> g.path == fact.path) e.reads)) tail
                  in if A.length rest /= A.length tail then acc
                     else
                       let combined = union (A.cons fact.ty rest)
                       in if A.any (\g -> g.path == fact.path && sameType g.ty combined) acc.reads then acc
                          else Scope.remember acc fact.path combined
            in foldl carry current (A.reverse head.reads)
    in mergeReads mergedValues
  Identifier _ name ->
    let base = Scope.narrow env expr positive
    in if aliasDepth >= 5 || Map.isEmpty base.aliases then base
       else case Scope.findValue name base of
         Just b | b.storage == "const", Just entry <- Map.lookup b.at base.aliases ->
           case entry.predicate of
             Just pred@(TPredicate _ _ _ false _) -> applyPredicate base entry.expr positive pred
             _ -> narrowDepth (aliasDepth + 1) base entry.expr positive
         _ -> base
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
  in if impossible at expr then narrowed { cold = narrowed.cold { unreachableFn = env.fn } } else narrowed

narrowResult :: Typed -> Context -> Expr -> Boolean -> Context
narrowResult test env expr positive = narrowResultWithFacts Map.empty test env expr positive

narrowResultWithFacts :: Map.Map Int Typed -> Typed -> Context -> Expr -> Boolean -> Context
narrowResultWithFacts facts test env expr positive = case expr, test.ty of
  Call _ _ _ _, TPredicate _ _ _ false _ -> applyPredicate env expr positive test.ty
  Call _ _ _ _, _ -> Scope.narrow env expr positive
  -- Testing an assignment tests its result. Both the variable receiving
  -- that result and a simple source reference carry the guard.
  Binary _ _ "=" lhs rhs, _ | A.null test.errors ->
    let current = case lhs of
          Identifier _ name | Just b <- Scope.findValue name env ->
            let ty = Scope.assignedType env.defs b.declared test
            in Scope.refined env name (b { ty = ty, assigned = true })
          _ -> env
    in narrow (Scope.narrow current lhs positive) rhs positive
  Binary _ _ "=" _ _, _ -> env
  _, _ -> narrowWithFacts facts 0 env expr positive

inferInputs :: Context -> Type -> Expr -> Typed
inferInputs env hint value = case value of
  Call _ _ _ _ -> expression env hint value
  _ -> check env Argument (first value) (literalInputs env.defs hint value) value

infer :: Context -> Expr -> Typed
infer env expr = case expr of
  ObjectLit _ _ -> checkReceiver env Assignment (-1) TInfer TInfer Nothing expr
  ArrayLit _ _ -> checkReceiver env Assignment (-1) TInfer TInfer Nothing expr
  Arrow _ _ _ _ _ _ -> checkReceiver env Assignment (-1) TInfer TInfer Nothing expr
  Cast _ (ArrayLit _ _) (TNamed _ "const" []) -> checkReceiver env Assignment (-1) TInfer TInfer Nothing expr
  Cast _ (ObjectLit _ _) (TNamed _ "const" []) -> checkReceiver env Assignment (-1) TInfer TInfer Nothing expr
  _ ->
    let raw = expressionWith Nothing env TInfer expr
    in case raw.ty of
      TPredicate _ _ _ _ _ -> raw { ty = returnValue raw.ty }
      _ -> raw

-- A fresh discriminated literal has a contextual type when its tags select
-- exactly one member. Retain the union if there is no unique selection.
objectContext :: Context -> Type -> Array Property -> Type
objectContext env target props =
  let defs = env.defs
      -- Select each discriminated constituent independently before
      -- intersecting, without constructing their Cartesian product.
      hasUnion t = case resolve defs t of
        TUnion _ -> true
        _ -> false
      select t = case resolve defs t of
        TUnion alternatives -> unionContext env t props alternatives
        _ -> t
  in case resolve defs target of
    TIntersection parts | A.any hasUnion parts -> TIntersection (map select parts)
    TUnion parts -> unionContext env target props parts
    _ -> target

unionContext :: Context -> Type -> Array Property -> Array Type -> Type
unionContext env target props rawTs =
    let defs = env.defs
        flattenUnion depth ty
          | depth >= 8 = [ty]
          | otherwise = case resolve defs ty of
              TUnion inner -> A.concatMap (flattenUnion (depth + 1)) inner
              TIntersection parts | A.any (\p -> case resolve defs p of
                TUnion _ -> true
                _ -> false) parts ->
                let expandPart acc p = case resolve defs p of
                      TUnion arms | A.length acc * A.length arms <= 32 ->
                        A.concatMap (\base -> map (\arm -> A.snoc base arm) arms) acc
                      _ -> map (\base -> A.snoc base p) acc
                    expanded = foldl expandPart [[]] parts
                in if A.length expanded > 1 then map intersectTypes expanded else [ty]
              _ -> [ty]
        ts = A.concatMap (flattenUnion 0) rawTs
        candidate t = case fieldsOf defs t of
          Nothing -> case resolve defs t of
            TNonPrimitive -> true
            _ -> false
          Just fs -> A.all (matches fs) props
        tagFromType ty = case resolve defs ty of
          t@(TLiteral _ _) -> Just t
          t@(TEnumMember _ _ _ _) -> Just t
          TString -> Just TString
          TNumber -> Just TNumber
          TUndefined -> Just TUndefined
          TNull -> Just TNull
          _ -> Nothing
        memberPath (Identifier _ name) = map _.ty (Scope.findValue name env)
        memberPath (Member _ owner key) = case memberPath owner of
          Just t -> case fieldsOf defs t >>= fieldNamed key of
            Just f -> Just (optional f.optional f.ty)
            Nothing -> Nothing
          Nothing -> Nothing
        memberPath _ = Nothing
        tag (Literal _ _ TNull) = Just TNull
        tag (Literal _ _ TUndefined) = Just TUndefined
        tag (Literal _ raw primitive) = Just (TLiteral raw primitive)
        tag (Template _ {literal: Just raw}) = Just (TLiteral raw TString)
        tag (Template _ _) = Just TString
        tag (Identifier _ name) = Scope.findValue name env >>= (tagFromType <<< _.ty)
        tag expr@(Member _ _ _) = memberPath expr >>= tagFromType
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
          TEnumMember _ _ _ _ -> true
          TUnion parts -> A.all (case _ of
            TLiteral _ _ -> true
            TEnumMember _ _ _ _ -> true
            TUndefined -> true
            TNull -> true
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
          Nothing -> case resolve defs t of
            TNonPrimitive -> true
            _ -> false
          Just fs -> not (not (A.null fs) && A.all (\f -> isCall f || isConstruct f) fs)
            && A.all (\f -> not (isNamed f) || f.optional || A.any (\p -> p.name == f.name) props) fs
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
        isEmptyObjectArm t = case resolve defs t of
          TNonPrimitive -> true
          TObject [] -> true
          _ -> case fieldsOf defs t of
            Just [] -> true
            _ -> false
        propDeclaredInUnion remaining p = A.any (\arm -> case fieldsOf defs arm of
          Just fs -> isJust (ObjectKeys.expected defs p fs)
          Nothing -> false) remaining
        isAllOptionalSharedArm remaining t = case fieldsOf defs t of
          Just fs | not (A.null fs) && A.all _.optional fs
            , A.any (\p -> isJust (ObjectKeys.expected defs p fs)) props
            , A.all (propDeclaredInUnion remaining) props -> true
          _ -> false
        competesWith t u = not (covers u) && case fieldsOf defs t, fieldsOf defs u of
          Just tfs, Just ufs ->
            A.any (\p -> case ObjectKeys.expected defs p tfs, ObjectKeys.expected defs p ufs of
              Just tf, Just uf -> not (assignable defs (optional uf.optional uf.ty) (optional tf.optional tf.ty))
              _, _ -> false) props
          _, _ -> false
        filtered = A.filter candidate ts
        refine = A.length filtered > 1 && A.any (\p -> fromMaybe false (map nullish (tag p.value))) props
    in case if refine then A.filter compatible filtered else filtered of
      [t] | tagged t || complete t || A.any (isSpread <<< _.value) props -> t
      choices | not (A.any (isSpread <<< _.value) props) -> case A.filter complete choices of
        [t] -> t
        remaining | A.any isEmptyObjectArm remaining || A.any (isAllOptionalSharedArm remaining) remaining ->
          if A.length remaining < A.length ts then TUnion remaining else target
        remaining -> case A.filter covers remaining of
          [t] | not (A.any (competesWith t) remaining) -> t
          [_] -> if A.length remaining < A.length ts then TUnion remaining else target
          _ | not (A.null choices) && A.length choices < A.length ts && A.all tagged choices -> TUnion choices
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
arrayElementContext env = go 0
  where
  go d ty
    | d >= 16 = Nothing
    | otherwise = case ty of
        TReadonlyArray t -> Just t
        TArray t -> Just t
        TObject fs -> case indexField (resolve env.defs) TNumber fs of
          Just {kind: IndexKey _ TNumber, ty: elemTy} -> Just elemTy
          _ -> Nothing
        TUnion parts -> case A.mapMaybe (go (d + 1) <<< resolve env.defs) parts of
          [] -> Nothing
          [one] -> Just one
          many -> Just (union many)
        TIntersection parts -> case A.mapMaybe (go (d + 1) <<< resolve env.defs) parts of
          [] -> Nothing
          [one] -> Just one
          many -> Just (intersectTypes many)
        _ -> Nothing

-- An assertion supplies contextual types for parameters and literal
-- positions, but the comparison is against the inferred expression as a
-- whole. Checking each element by assignment would reject valid narrowing.
assertionValue :: Context -> Type -> Expr -> Typed
assertionValue env target expr = case expr of
  Call _ _ _ _ | TFunction _ _ _ <- resolve env.defs target -> expression env target expr
  Unary _ "yield" _ -> expression env target expr
  Arrow start ns ps result spec body ->
    functionValue false env Nothing Assignment (-1) target start ns ps result spec body
  ObjectLit _ _ -> checkReceiver env Assignment (-1) TInfer target Nothing expr
  Cast pos value@(ArrayLit _ _) (TNamed _ "const" []) -> constArray env target pos value
  Cast pos value@(ObjectLit _ _) (TNamed _ "const" []) -> constArray env target pos value
  ArrayLit start items ->
    let resolved = resolve env.defs target
        flattenU d ty
          | d >= 8 = [ty]
          | otherwise = case resolve env.defs ty of
              TUnion inner -> A.concatMap (flattenU (d + 1)) inner
              other -> [other]
        choices = case resolved of
          TUnion arms -> A.concatMap (flattenU 0) arms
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
tupleLikeObject :: Type -> Boolean
tupleLikeObject (TObject fs) = A.any (\f -> isNamed f && isPublic f && f.name == "0") fs
tupleLikeObject _ = false

fixedLengthObject :: Type -> Boolean
fixedLengthObject (TObject fs) = A.any (\f -> isNamed f && isPublic f && f.name == "length" && numericLiteral f.ty) fs
  where
  numericLiteral (TLiteral _ TNumber) = true
  numericLiteral (TUnion ts) = not (A.null ts) && A.all numericLiteral ts
  numericLiteral _ = false
fixedLengthObject _ = false

sequenceType :: Type -> Boolean
sequenceType (TArray _) = true
sequenceType (TReadonlyArray _) = true
sequenceType (TTuple _ _) = true
sequenceType _ = false

contextualArray :: Context -> Type -> Array Type -> Int -> Array Expr -> Typed
contextualArray env resolved choices start items =
  let n = A.length items
      fitsLength = case _ of
        TTuple _ slots -> n >= tupleMinimum slots && (A.any restSlot slots || n <= A.length slots)
        _ -> true
      fitsElement (TTuple _ slots) =
        A.all (\(Tuple i e) -> case A.index slots i, e of
          Just slot, Literal _ raw prim | not (restSlot slot) ->
            let lit = TLiteral raw prim
                resolvedSlot = resolve env.defs (slotType slot)
            in case resolvedSlot of
                 TLiteral _ _ -> assignable env.defs lit resolvedSlot
                 TUnion arms | A.all (\a -> case resolve env.defs a of
                   TLiteral _ _ -> true
                   TEnumMember _ _ _ _ -> true
                   _ -> false) arms -> assignable env.defs lit resolvedSlot
                 _ -> true
          _, _ -> true) (A.mapWithIndex Tuple items)
      fitsElement _ = true
      activeChoices = case resolved of
        TUnion _ | not (A.any isSpread items) ->
          let filtered = A.filter (\c -> fitsLength c && fitsElement c) choices
          in if A.null filtered then choices else filtered
        _ -> choices
      tuple = A.any (case _ of
        TTuple _ _ -> true
        other -> tupleLikeObject other) activeChoices ||
        (case resolved of
          TIntersection _ -> A.any sequenceType activeChoices && A.any fixedLengthObject activeChoices
          _ -> false)
      hint i (TTuple _ slots) = tupleContext slots n i
      hint i (TObject fs) | Just f <- fieldNamed (show i) fs, isPublic f = Just (optional f.optional f.ty)
      hint _ choice = arrayElementContext env choice
      context i = case A.mapMaybe (hint i) activeChoices of
        [] -> fromMaybe TInfer (Generators.iterableHint env.defs resolved)
        values | TIntersection _ <- resolved -> case A.filter (not <<< isAny) values of
          [] -> TAny
          specific -> union (A.nubByEq (\a b -> sameType (resolve env.defs a) (resolve env.defs b)) specific)
        values -> union values
  in if A.any isSpread items then
       if tuple then tupleLiteral start env (infer env) (assertionItem env) false [] items
       else if inferred (context 0) then infer env (ArrayLit start items)
       else
         let elemCtx = context 0
             changes = readChanges env first invalidateReads items
             itemResult e =
               let ctx = beforeWrite env changes (first e)
               in case e of
                    Spread pos operand ->
                      let typed = infer ctx operand
                          iter = iterable ctx pos typed.ty
                      in { ty: iter.ty, errors: typed.errors <> iter.errors }
                    _ -> assertionItem ctx elemCtx e
             parts = map itemResult items
         in { ty: TArray (union (map _.ty parts)), errors: A.concatMap _.errors parts }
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
    TEnumMember _ _ _ _ | narrow 0 expected || Scope.fixedArgument env value -> result
    _ -> result { ty = widen result.ty }

-- A const literal may still receive a mutable array context (including
-- nested arrays inside an object literal). This never relaxes readonly
-- properties or pre-existing tuple bindings.
constArray :: Context -> Type -> Int -> Expr -> Typed
constArray env target pos value = Assertion.constantWith env target infer pos value

-- Contextual checking descends into fresh literals so errors point to
-- individual members/elements. Stored object values use structural typing.
check :: Context -> Use -> Int -> Type -> Expr -> Typed
check env use at target expr = checkReceiver env use at target target Nothing expr

isContextualExpr :: Expr -> Boolean
isContextualExpr = case _ of
  ObjectLit _ _ -> true
  ArrayLit _ _ -> true
  Arrow _ _ _ _ _ _ -> true
  New _ _ [] _ -> true
  Call _ _ [] _ -> true
  Conditional _ _ yes no -> isContextualExpr yes || isContextualExpr no
  Binary _ _ "&&" _ b -> isContextualExpr b
  Binary _ _ op a b | op == "||" || op == "??" -> isContextualExpr a || isContextualExpr b
  _ -> false

checkedMismatch :: Context -> Use -> Int -> Type -> Expr -> Type -> Array Diagnostic
checkedMismatch env use at target expr ty =
  let valueCallable _ = case expr of
        Arrow _ _ _ _ _ _ -> false
        ObjectLit _ _ -> false
        ArrayLit _ _ -> false
        ClassExpr _ _ -> false
        _ -> couldBeCalled env.defs ty target
  in case mismatch env.defs use at ty target of
    [d] | d.code == 2560 -> [d { at = first expr }]
    [d] | Assignment <- use, A.elem d.code [2322, 2739, 2740, 2741], valueCallable unit ->
      [d { at = first expr }]
    errors -> errors

finishCheck :: Context -> Use -> Int -> Type -> Expr -> Typed -> Typed
finishCheck env use at target expr result =
  if inferred target || tupleHint target || arrayHint target || not (A.null result.errors) then result
  else result { errors = checkedMismatch env use at target expr result.ty }

-- Type assertions contextually type this without requiring the asserted
-- type to accept the literal as an ordinary assignment.
checkReceiver :: Context -> Use -> Int -> Type -> Type -> Maybe Type -> Expr -> Typed
checkReceiver env use at target receiver inherited expr = case expr of
    Binary start rightAt op a b | not (inferred target) && logical op && isContextualExpr expr ->
      finishCheck env use at target expr (shortCircuit env target Nothing start rightAt op a b)
    Conditional start condition yes no | not (inferred target) && isContextualExpr expr ->
      let test = guardValue env start condition [Expression yes] false
          a = check (branchResult start test env condition true) use at target yes
          b = check (branchResult start test env condition false) use at target no
          conciseArrow (Arrow _ _ _ TInfer spec _) = spec.concise
          conciseArrow _ = false
          aAny = isAny (resolve env.defs a.ty)
          bAny = isAny (resolve env.defs b.ty)
      in if aAny || bAny then
           let a' = if aAny then a else infer (branchResult start test env condition true) yes
               b' = if bAny then b else infer (branchResult start test env condition false) no
           in { ty: TAny, errors: test.errors <> a'.errors <> b'.errors }
         else case resolve env.defs target of
           TFunction [] ps ret | not (inferred ret)
             , (case use of
                  Assignment -> true
                  Argument -> true
                  _ -> false)
             , conciseArrow yes || conciseArrow no
             , not (A.null a.errors && A.null b.errors) ->
               let inputOnly = TFunction [] ps TInfer
                   a2 = check (branchResult start test env condition true) use at inputOnly yes
                   b2 = check (branchResult start test env condition false) use at inputOnly no
                   combined = union [a2.ty, b2.ty]
                   dropped = A.length a2.errors + A.length b2.errors < A.length a.errors + A.length b.errors
                   outer = if dropped then checkedMismatch env use at target expr combined else []
               in if dropped && not (A.null outer) then
                    { ty: combined, errors: test.errors <> a2.errors <> b2.errors <> outer }
                  else { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
           _ ->
             let combinedTy = if inferred target
                   then combineFreshUnion env.defs
                     [ { fresh: isFreshLiteral yes, ty: a.ty }, { fresh: isFreshLiteral no, ty: b.ty } ]
                   else union [a.ty, b.ty]
             in { ty: combinedTy, errors: test.errors <> a.errors <> b.errors }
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
          hintOnly = at < 0
          context = if inferred receiver then TInfer else objectContext env receiver props
          noContext = inferred context
          resolvedContext = if noContext then TInfer else resolve env.defs context
          isUnionOrInterCtx = case resolvedContext of
            TUnion _ -> true
            TIntersection _ -> true
            _ -> false
          isUnionInterOrCondCtx = case resolvedContext of
            TUnion _ -> true
            TIntersection _ -> true
            TConditional _ _ _ _ _ -> true
            _ -> false
          hasArgThis = case context of
            TNamed _ _ args | not (A.null args) -> A.any (usesReceiver <<< _.ty) args
            _ -> false
          thisSentinel = TNamed (-1) "#outer#this" []
          protectThis = replaceSingle "this" thisSentinel
          restoreThis = replaceSingle "#outer#this" (TNamed (-1) "this" [])
          fieldContext = case context of
            TNamed at name args | hasArgThis -> TNamed at name (map (\a -> a { ty = protectThis a.ty }) args)
            _ -> context
          fieldDefs = if not hasArgThis then env.defs else case Map.lookup "this" env.defs of
            Just entry -> Map.insert "#outer#this" entry env.defs
            Nothing -> Map.insert "#outer#this" (Parameter TUnknown) env.defs
          -- A non-primitive guard contributes no contextual members.
          -- Preserve it in the actual target for the assignment check.
          hasDeferredCond = case resolvedContext of
            TInfer -> false
            TIntersection parts -> A.any (isJust <<< conditionalTargets env.defs <<< resolve env.defs) parts
            t -> isJust (conditionalTargets env.defs t)
          fields = if noContext || hasDeferredCond then [] else case fieldsOf fieldDefs fieldContext of
            Just fs -> fs
            Nothing | Just _ <- marker, TIntersection ts <- (if hasArgThis then resolve env.defs fieldContext else resolvedContext) ->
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
          deferred = if not (A.null fields) || noContext then Nothing
            else case resolvedContext of
              TIntersection parts ->
                let arms = A.concatMap (fromMaybe [] <<< conditionalTargets env.defs <<< resolve env.defs) parts
                in if A.null arms then Nothing else Just { arms, standalone: false }
              t -> map (\arms -> { arms, standalone: true }) (conditionalTargets env.defs t)
          -- An open intersection (for example with a deferred mapped type)
          -- cannot validate excess keys, but its concrete constituents still
          -- supply contextual member types. Do not split property errors
          -- when a conditional arm defers the whole object relation.
          partialFields = case deferred of
            Just _ -> []
            Nothing | not (A.null fields) || noContext -> []
            Nothing -> case resolvedContext of
              TIntersection ts ->
                let available t = case fieldsOf env.defs t of
                      Just fs -> fs
                      Nothing -> []
                    combined = A.concatMap available ts
                in if A.null combined then [] else mergeFieldsAll combined
              _ -> []
          spread = A.any (isSpread <<< _.value) props
          spreadNonParamFields =
            if not spread || noContext then []
            else case resolvedContext of
              TIntersection ts | A.any (\t -> case t of
                TNamed _ n [] -> case lookupDef n env.defs of
                  Just (Parameter _) -> true
                  _ -> false
                _ -> false) ts ->
                let isParamPart = case _ of
                      TNamed _ n [] -> case lookupDef n env.defs of
                        Just (Parameter _) -> true
                        _ -> false
                      _ -> false
                    nonParams = A.filter (not <<< isParamPart) ts
                    available t = case fieldsOf env.defs t of
                      Just fs -> fs
                      Nothing -> []
                    combined = A.concatMap available nonParams
                in if A.null combined then [] else mergeFieldsAll combined
              _ -> []
          contextualTargets =
            if not (A.null spreadNonParamFields) then ObjectKeys.targets spreadNonParamFields (A.length props)
            else if A.null partialFields then targets
            else ObjectKeys.targets partialFields (A.length props)
          literalMember p =
            let literal (TLiteral _ _) = true
                literal (TEnumMember _ _ _ _) = true
                literal (TUnion ts) = A.any literal ts
                literal _ = false
                has t = case fieldsOf env.defs t >>= ObjectKeys.expected env.defs p of
                  Just f -> literal (resolve env.defs f.ty)
                  _ -> false
            in case deferred of
              Just contextArms -> A.any has contextArms.arms
              _ -> false
          expectedInfo p =
            if noContext then { ty: TInfer, fromUnionHint: false, ctxField: Nothing }
            else case ObjectKeys.contextual env.defs contextualTargets p of
              Just f ->
                let rawBase = case context of
                      TObject _ -> f.ty
                      _ -> if hasArgThis then restoreThis (receiverType (protectThis context) f.ty)
                           else receiverType context f.ty
                    baseTy = optional f.optional rawBase
                    ty = case p.value, resolvedContext of
                      Arrow _ _ _ _ _ _, TIntersection parts ->
                        let fromPart t = map (\pf -> optional pf.optional pf.ty) (fieldsOf env.defs t >>= ObjectKeys.expected env.defs p)
                            all = A.mapMaybe fromPart parts
                        in case A.uncons all of
                             Just { head, tail } | not (A.null tail) -> foldl (\a b -> intersectTypes [a, b]) head tail
                             _ -> baseTy
                      _, _ -> baseTy
                in { ty, fromUnionHint: false, ctxField: Just f }
              Nothing ->
                let ty = case context of
                      TNamed _ "Object" [] | TNamed (-2) "Object" [] <- resolvedContext ->
                        fromMaybe TInfer (Library.member (Library.reference "Object") p.name)
                      -- When several union arms can supply this property,
                      -- include their index signatures before widening a literal.
                      _ | not isUnionInterOrCondCtx -> TInfer
                      _ -> case p.value of
                        Literal _ _ TNull -> TInfer
                        Literal _ _ TUndefined -> TInfer
                        Literal _ _ base -> unionHintFor p (Just base) true
                        Unary _ "-" (Literal _ _ TNumber) -> unionHintFor p (Just TNumber) true
                        Identifier _ _ | not (isAny context) -> unionHintFor p Nothing true
                        Member _ _ _ | not (isAny context) -> unionHintFor p Nothing true
                        Arrow _ _ _ _ _ _ | not (isAny context) -> unionHintFor p Nothing false
                        ArrayLit _ _ | not (isAny context) -> unionHintFor p Nothing false
                        ObjectLit _ _ | not (isAny context) -> unionHintFor p Nothing false
                        Conditional _ _ _ _ | not (isAny context) -> unionHintFor p Nothing false
                        Binary _ _ op _ _ | (op == "&&" || op == "||" || op == "??") && not (isAny context) -> unionHintFor p Nothing false
                        Call _ _ _ _ | not (isAny context) -> unionHintFor p Nothing false
                        New _ _ _ _ | not (isAny context) -> unionHintFor p Nothing false
                        _ -> TInfer
                in { ty, fromUnionHint: not (inferred ty), ctxField: Nothing }
          finitePart = finitePartAt 0
          finitePartAt d t
            | d >= 16 = false
            | otherwise = case resolve env.defs t of
                TLiteral _ _ -> true
                TEnumMember _ _ _ _ -> true
                TNull -> true
                TUndefined -> true
                TUnion parts -> not (A.null parts) && A.all (finitePartAt (d + 1)) parts
                TIntersection parts -> A.any (finitePartAt (d + 1)) parts
                _ -> false
          hasLiteralPart = hasLiteralPartAt 0
          hasLiteralPartAt d t
            | d >= 16 = false
            | otherwise = case resolve env.defs t of
                TLiteral _ _ -> true
                TEnumMember _ _ _ _ -> true
                TUnion parts -> A.any (hasLiteralPartAt (d + 1)) parts
                TIntersection parts -> A.any (hasLiteralPartAt (d + 1)) parts
                _ -> false
          finiteHint t = finitePart t && hasLiteralPart t
          hasLiteralOf base = go 0
            where
            go d _ | d >= 16 = false
            go d t = case resolve env.defs t of
              TLiteral _ b -> sameType b base
              TEnumMember _ _ _ b -> sameType b base
              TUnion parts -> A.any (go (d + 1)) parts
              TIntersection parts -> A.any (go (d + 1)) parts
              _ -> false
          containsWideBase base = go 0
            where
            go d _ | d >= 16 = true
            go d t = case resolve env.defs t of
              TAny -> true
              TUnknown -> true
              TUnion parts -> A.any (go (d + 1)) parts
              TIntersection parts -> not (A.null parts) && A.all (go (d + 1)) parts
              other -> sameType other base
          matchesLiteralPart lit = go 0
            where
            go d _ | d >= 16 = false
            go d t = case resolve env.defs t of
              TLiteral _ _ -> assignable env.defs lit t
              TEnumMember _ _ _ _ -> assignable env.defs lit t
              TUnion parts -> A.any (go (d + 1)) parts
              TIntersection parts -> A.any (go (d + 1)) parts
              _ -> false
          unionArmLiteral p lit =
            if not isUnionOrInterCtx then false
            else
              let flattenU d ty
                    | d >= 8 = [ty]
                    | otherwise = case resolve env.defs ty of
                        TUnion inner -> A.concatMap (flattenU (d + 1)) inner
                        _ -> [ty]
                  fromChoice t = case fieldsOf env.defs t >>= ObjectKeys.expected env.defs p of
                    Just f -> matchesLiteralPart lit f.ty
                    Nothing -> false
                  fromPart t = case resolve env.defs t of
                    TUnion choices -> A.any fromChoice (A.concatMap (flattenU 0) choices)
                    _ -> fromChoice t
              in case resolvedContext of
                TUnion choices -> A.any fromChoice (A.concatMap (flattenU 0) choices)
                TIntersection parts -> A.any fromPart parts
                _ -> false
          unionHintFor p mbBase literal =
            if not isUnionInterOrCondCtx then TInfer
            else
              let hint f = optional f.optional f.ty
                  flattenU d ty
                    | d >= 8 = [ty]
                    | otherwise = case resolve env.defs ty of
                        TUnion inner -> A.concatMap (flattenU (d + 1)) inner
                        _ -> [ty]
                  isOpenArm t = case resolve env.defs t of
                    TAny -> true
                    TUnknown -> true
                    TNonPrimitive -> true
                    TObject [] -> true
                    _ -> case fieldsOf env.defs t of
                      Just [] -> true
                      Just fs -> isNothing (ObjectKeys.expected env.defs p fs) && isJust (indexField (resolve env.defs) TString fs)
                      Nothing -> false
                  fromChoice t = map hint (fieldsOf env.defs t >>= ObjectKeys.expected env.defs p)
                  literalOk u = case mbBase of
                    Just base -> hasLiteralOf base u && not (containsWideBase base u)
                    Nothing -> finiteHint u
                  fromChoices choices =
                    let flat = A.concatMap (flattenU 0) choices
                    in if not literal && A.any isOpenArm flat then Nothing
                       else case A.mapMaybe fromChoice flat of
                         [] -> Nothing
                         hints ->
                           let u = union hints
                           in if literal && not (literalOk u) then Nothing else Just u
                  fromPart t = case resolve env.defs t of
                    TUnion choices -> fromChoices choices
                    TConditional binder probe _ yes no | not literal ->
                      let scope = if binder == "" then Map.empty else Map.singleton binder probe
                      in fromChoices [substitute scope yes, substitute scope no]
                    _ -> Nothing
              in case resolvedContext of
                TUnion choices -> fromMaybe TInfer (fromChoices choices)
                TConditional binder probe _ yes no | not literal ->
                  let scope = if binder == "" then Map.empty else Map.singleton binder probe
                  in fromMaybe TInfer (fromChoices [substitute scope yes, substitute scope no])
                TIntersection parts -> case A.mapMaybe fromPart parts of
                  [] -> TInfer
                  [h] -> h
                  hs -> TIntersection hs
                _ -> TInfer
          property p | p.accessor /= "" =
            let member = ObjectMembers.accessor members.scope infer members.pairs p
                expected = (expectedInfo p).ty
            in if assertion || inferred expected || not (A.null member.errors) then member
               else member { errors = mismatch env.defs Assignment p.at member.field.ty expected }
          property p =
            let expInfo = expectedInfo p
                expected = expInfo.ty
                fromUnionHint = expInfo.fromUnionHint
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
                base = ObjectMembers.receiver env members.scope p.method expected p.value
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
                    if assertion || isJust deferred then checkReceiver scope Assignment (-1) TInfer expected marker value
                    else if hintOnly then
                      let nestedRes = checkReceiver scope SatisfactionMember (-1) expected expected marker value
                      in nestedRes { errors = map (\d -> if d.at < 0 then d { at = p.at } else d) nestedRes.errors }
                    else checkReceiver scope Assignment p.at expected expected marker value
                  ObjectLit _ _ | isJust deferred, not (inferred expected) ->
                    checkReceiver scope Assignment (-1) TInfer expected marker value
                  ArrayLit _ _ | isJust deferred, not (inferred expected) ->
                    assertionItem scope expected value
                  _ | assertion -> assertionItem scope expected value
                  _ ->
                    let propUse = case use of
                          Satisfaction -> SatisfactionMember
                          SatisfactionMember -> SatisfactionMember
                          _ -> Assignment
                        propAt = case value of
                          ObjectLit _ _ | hintOnly -> -1
                          _ -> p.at
                        rawRes = check scope propUse propAt expected value
                        res = if propAt < 0 then rawRes { errors = map (\d -> if d.at < 0 then d { at = p.at } else d) rawRes.errors } else rawRes
                    in case value of
                      Binary _ _ "=" _ rhs
                        | (case rhs of
                            ObjectLit _ _ -> true
                            ArrayLit _ _ -> true
                            _ -> false)
                        , A.any (\d -> d.at /= p.at && A.elem d.code [2322, 2353, 2739, 2740, 2741]) res.errors ->
                          res { errors = A.filter (\d -> not (d.at == p.at && d.code == 2322)) res.errors }
                      _ -> res
                deferredToUnion =
                  if not (A.any (\d -> d.at == p.at && A.elem d.code [2322, 2739, 2740, 2741]) checked.errors)
                     || (case resolvedContext of
                           TUnion _ -> true
                           _ -> false)
                  then false
                  else case resolve env.defs receiver of
                    TUnion choices ->
                      let allArmTypes = A.mapMaybe (\t -> map (\f -> optional f.optional f.ty) (fieldsOf env.defs t >>= ObjectKeys.expected env.defs p)) choices
                      in not (A.null allArmTypes) && A.length allArmTypes == A.length choices && assignable env.defs checked.ty (union allArmTypes)
                    _ -> false
                methodTargetOk _ = case expInfo.ctxField of
                  Just f -> case f.kind of
                    MethodKey -> assignableMember env.defs checked.ty (f { ty = expected, optional = false })
                    ComputedMethod _ -> assignableMember env.defs checked.ty (f { ty = expected, optional = false })
                    ClassProperty _ _ info | info.method -> assignableMember env.defs checked.ty (f { ty = expected, optional = false })
                    _ -> projectedMethodTarget env.defs f.ty && assignableMember env.defs checked.ty (f { kind = MethodKey, ty = expected, optional = false })
                  Nothing -> false
                checkedErrors =
                  if deferredToUnion then
                    A.filter (\d -> not (d.at == p.at && A.elem d.code [2322, 2739, 2740, 2741])) checked.errors
                  else if not (A.null checked.errors) && A.any (\d -> d.code == 2322) checked.errors && methodTargetOk unit then
                    let arrowPos = case p.value of
                          Arrow start _ _ _ _ _ -> start
                          _ -> -1
                        isGenericExpected = case resolve env.defs expected of
                          TFunction ns _ _ -> not (A.null ns)
                          _ -> false
                        retPos = case p.value of
                          Arrow _ _ _ TInfer spec [Return ret _] | (spec.async || isGenericExpected) && spec.concise -> ret
                          _ -> -1
                    in A.filter (\d -> not (d.code == 2322 && (d.at == p.at || d.at == first p.value || (arrowPos >= 0 && d.at == arrowPos) || (retPos >= 0 && d.at == retPos)))) checked.errors
                  else checked.errors
                ty = case use of
                  _ | assertion -> checked.ty
                  _ | deferredToUnion -> checked.ty
                  -- A dynamic property contributes an index domain. Keep
                  -- the incompatible value for the whole-object relation.
                  _ | IndexKey _ _ <- kind, not (A.null checked.errors) -> checked.ty
                  _ | TLiteral _ base <- checked.ty, inferred expected
                    , literalMember p || unionArmLiteral p checked.ty || (case unionHintFor p (Just base) true of
                        TInfer -> false
                        _ -> true) -> checked.ty
                  _ | TEnumMember _ _ _ base <- checked.ty, inferred expected
                    , literalMember p || unionArmLiteral p checked.ty || (case unionHintFor p (Just base) true of
                        TInfer -> false
                        _ -> true) -> checked.ty
                  Satisfaction ->
                    if inferred expected || Scope.fixedArgument scope p.value then checked.ty
                    else case checked.ty of
                      TEnumMember _ _ _ _ | fromUnionHint -> checked.ty
                      _ -> if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  SatisfactionMember ->
                    if inferred expected || Scope.fixedArgument scope p.value then checked.ty
                    else case checked.ty of
                      TEnumMember _ _ _ _ | fromUnionHint -> checked.ty
                      _ -> if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ | inferred expected -> if Scope.fixedArgument scope p.value then checked.ty else widen checked.ty
                  -- A contextual type guides a fresh object's inference.
                  -- Preserve its own members and discriminants when a
                  -- generic parameter captures this literal.
                  _ | ObjectLit _ _ <- p.value -> checked.ty
                  _ | Conditional _ _ _ _ <- p.value -> checked.ty
                  _ | ArrayLit _ _ <- p.value, TTuple _ _ <- checked.ty -> checked.ty
                  _ | ArrayLit _ _ <- p.value, A.null checkedErrors, TUnion _ <- resolve env.defs expected -> checked.ty
                  _ | Arrow _ _ _ _ _ _ <- p.value, TFunction _ _ TInfer <- expected -> checked.ty
                  _ | Arrow _ _ _ _ _ _ <- p.value, A.null checkedErrors
                    , (case resolve env.defs expected of
                        TUnion _ -> true
                        TIntersection _ -> true
                        _ -> false) -> checked.ty
                  Argument | Arrow _ _ ps _ _ _ <- p.value, A.any (inferred <<< _.ty) ps -> checked.ty
                  _ | Arrow _ _ ps _ _ _ <- p.value, TUnion _ <- expected, A.any (inferred <<< _.ty) ps -> checked.ty
                  _ | TLiteral _ base <- checked.ty ->
                    let uh = unionHintFor p (Just base) true
                    in if (not (inferred uh) && (finiteHint uh || (hasLiteralOf base uh && not (containsWideBase base uh) && assignable env.defs checked.ty uh)))
                          || unionArmLiteral p checked.ty then checked.ty
                       else if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ | TEnumMember _ _ _ base <- checked.ty ->
                    let uh = unionHintFor p (Just base) true
                    in if (not (inferred uh) && (finiteHint uh || (hasLiteralOf base uh && not (containsWideBase base uh) && assignable env.defs checked.ty uh)))
                          || unionArmLiteral p checked.ty then checked.ty
                       else case expected of
                         TUnion _ -> checked.ty
                         TEnumMember _ _ _ _ -> checked.ty
                         _ -> if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ | TNull <- checked.ty, A.null checkedErrors -> TNull
                  _ | TUndefined <- checked.ty, A.null checkedErrors -> TUndefined
                  _ | fromUnionHint && A.null checkedErrors -> checked.ty
                  _ | not (isAny checked.ty) && (case checked.ty of
                        TNull -> false
                        TUndefined -> false
                        _ -> true) && A.null checkedErrors
                      && assignable env.defs TUndefined expected && assignable env.defs checked.ty expected -> checked.ty
                  _ | hasOpenInfer expected -> checked.ty
                  _ -> expected
                hasOpenInfer = case _ of
                  TInfer -> true
                  TNamed _ _ ts -> A.any (hasOpenInfer <<< _.ty) ts
                  TFunction _ qs ret -> A.any (hasOpenInfer <<< _.ty) qs || hasOpenInfer ret
                  TObject fs -> A.any (hasOpenInfer <<< _.ty) fs
                  TArray t -> hasOpenInfer t
                  TReadonlyArray t -> hasOpenInfer t
                  TTuple _ ts -> A.any hasOpenInfer ts
                  TSlot _ _ _ _ t -> hasOpenInfer t
                  TUnion ts -> A.any hasOpenInfer ts
                  TIntersection ts -> A.any hasOpenInfer ts
                  _ -> false
                kind = ObjectKeys.kind p
                name = case kind of
                  IndexKey _ _ -> ""
                  _ -> p.name
            in { field: {at: p.at, numeric: p.numeric, kind, name, optional: false, ty}, errors: shorthand p (ObjectKeys.valueErrors p checked.ty expected checkedErrors) }
          own = if spread then A.filter (not <<< isSpread <<< _.value) props else props
          -- A fresh spread receives the surrounding member contexts,
          -- but the assembled object owns missing and excess checks.
          sourceIn ctx value | not noContext = case value of
            ObjectLit _ _ -> checkReceiver ctx Assignment (-1) TInfer context marker value
            Conditional start cond yes no ->
              let test = guardValue ctx start cond [Expression yes] false
                  a = sourceIn (branchResult start test ctx cond true) yes
                  b = sourceIn (branchResult start test ctx cond false) no
              in { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
            Binary start _ "&&" left rhs ->
              let test = guardValue ctx start left [Expression rhs] false
                  l = infer ctx left
                  r = sourceIn (branchResult start test ctx left true) rhs
              in Optional.binary ctx start (first rhs) "&&" left l rhs r
            _ -> infer ctx value
          sourceIn ctx value = infer ctx value
          result = if spread then
            let raw = objectLiteral env (sourceIn env) property props
            in case raw.ty of
                 TUnion parts | isFreshLiteral expr, A.all (\pt -> case pt of
                   TObject _ -> true
                   _ -> false) parts ->
                   raw { ty = combineFreshUnion env.defs (map (\pt -> { fresh: true, ty: pt }) parts) }
                 _ -> raw
          else
            let parts = map property props
                dupNames =
                  if not (A.any (\d -> d.code == 1117) members.errors) then Map.empty
                  else A.foldl (\acc part ->
                    if part.field.name /= "" && isNamed part.field then
                      Map.insert part.field.name part acc
                    else acc) Map.empty parts
                resolveDup part =
                  if Map.isEmpty dupNames || part.field.name == "" || not (isNamed part.field) then part
                  else case Map.lookup part.field.name dupNames of
                    Just lastPart | lastPart.field.at /= part.field.at ->
                      let isPropMismatch pos d = d.at == pos && A.elem d.code [2322, 2739, 2740, 2741]
                          kept = A.filter (not <<< isPropMismatch part.field.at) part.errors
                          fromLast = map (\d -> d { at = part.field.at }) (A.filter (isPropMismatch lastPart.field.at) lastPart.errors)
                      in part { field = lastPart.field, errors = kept <> fromLast }
                    _ -> part
                adjusted = if Map.isEmpty dupNames then parts else map resolveDup parts
            in { ty: TObject (map _.field adjusted), errors: A.concatMap _.errors adjusted }
          owner = case use of
            Satisfaction -> env.initializing
            SatisfactionMember -> env.initializing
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
            ComputedKey _ (TUnique _ _) | isJust (indexField (resolve env.defs) TString fields) -> false
            _ | TIntersection parts <- context, A.any (isAny <<< resolve env.defs) parts -> false
            _ | spread, TNamed _ tn [] <- resolve env.defs target
              , Just (Parameter _) <- Map.lookup tn env.defs
              , TIntersection rparts <- result.ty
              , A.any (\rp -> sameType rp (TNamed (-1) tn [])) rparts -> false
            _ | A.null fields -> case resolvedContext of
              TUnion choices ->
                let knownInChoices q = not (A.all (absent q) choices)
                    propCompatible q = case ObjectKeys.kind q of
                      IndexKey _ _ -> true
                      _ | not (knownInChoices q) -> true
                      _ -> case result.ty of
                        TObject rfs | Just rf <- fieldNamed q.name rfs ->
                          A.any (\arm -> case fieldsOf env.defs arm >>= ObjectKeys.expected env.defs q of
                            Just f -> assignable env.defs rf.ty (optional f.optional f.ty)
                            Nothing -> false) choices
                        _ -> true
                in A.all (absent p) choices && (assignable env.defs result.ty context || A.all propCompatible own)
              _ -> false
            _ -> case ObjectKeys.contextual env.defs targets p of
              Just _ -> false
              Nothing -> case resolve env.defs receiver of
                TUnion origChoices ->
                  let flattenOrig d u
                        | d >= 8 = [u]
                        | otherwise = case resolve env.defs u of
                            TUnion inner -> A.concatMap (flattenOrig (d + 1)) inner
                            _ -> [u]
                      isPrimArm u = case resolve env.defs u of
                        TNull -> true
                        TUndefined -> true
                        TVoid -> true
                        TNever -> true
                        TBoolean -> true
                        TNumber -> true
                        TString -> true
                        TBigInt -> true
                        TSymbol -> true
                        TLiteral _ _ -> true
                        TEnumMember _ _ _ _ -> true
                        TUnique _ _ -> true
                        TTemplate _ _ -> true
                        TArray _ -> true
                        TReadonlyArray _ -> true
                        TTuple _ _ -> true
                        TFunction _ _ _ -> true
                        _ -> false
                      isGenericArm u = case resolve env.defs u of
                        TNamed _ tn [] -> case lookupDef tn env.defs of
                          Just (Parameter _) -> true
                          _ -> false
                        TIntersection parts -> A.any isGenericArm parts
                        _ -> false
                      objChoices = A.filter (\u -> not (isPrimArm u) && not (isGenericArm u)) (A.concatMap (flattenOrig 0) origChoices)
                      hasEmptyObj = A.any (\u -> case resolve env.defs u of
                        TAny -> true
                        TUnknown -> true
                        TNonPrimitive -> true
                        TObject [] -> true
                        _ -> case fieldsOf env.defs u of
                          Just [] -> true
                          _ -> false) objChoices
                      isUnitTy d t
                        | d >= 8 = false
                        | otherwise = case resolve env.defs t of
                            TLiteral _ _ -> true
                            TEnumMember _ _ _ _ -> true
                            TUnique _ _ -> true
                            TNull -> true
                            TUndefined -> true
                            TNever -> true
                            TBoolean -> true
                            TUnion ps' -> not (A.null ps') && A.all (isUnitTy (d + 1)) ps'
                            _ -> false
                      propType q = case q.value of
                        Literal _ _ TNull -> Just TNull
                        Literal _ _ TUndefined -> Just TUndefined
                        Literal _ raw prim -> Just (TLiteral raw prim)
                        Template _ { literal: Just raw } -> Just (TLiteral raw TString)
                        _ -> case result.ty of
                          TObject rfs -> map _.ty (fieldNamed q.name rfs)
                          _ -> Nothing
                      discriminate arms q = case ObjectKeys.kind q of
                        IndexKey _ _ -> arms
                        _ | A.length arms <= 1 || q.name == "" -> arms
                        _ -> case propType q of
                          Nothing -> arms
                          Just qTy ->
                            let armField u = fieldsOf env.defs u >>= fieldNamed q.name
                                allArmFields = A.mapMaybe armField objChoices
                                fieldTy f = optional f.optional f.ty
                                isNonUniform = case A.uncons allArmFields of
                                  Just { head, tail } ->
                                    let firstTy = resolve env.defs (fieldTy head)
                                    in A.any (\f -> not (sameType (resolve env.defs (fieldTy f)) firstTy)) tail
                                  Nothing -> false
                            in if isNonUniform && A.any (\f -> isUnitTy 0 (fieldTy f)) allArmFields then
                                 let fits u = case armField u of
                                       Just f -> assignable env.defs qTy (fieldTy f)
                                       Nothing -> true
                                     anyMatch = A.any (\u -> case armField u of
                                       Just f -> assignable env.defs qTy (fieldTy f)
                                       Nothing -> false) arms
                                     matched = A.filter fits arms
                                 in if anyMatch && not (A.null matched) && A.length matched < A.length arms then matched else arms
                               else arms
                      discChoices = if hasEmptyObj || A.length objChoices <= 1 then objChoices
                        else foldl discriminate objChoices own
                  in not hasEmptyObj && not (A.null discChoices) && A.all (absent p) discChoices
                _ -> true
          extra = if assertion || hintOnly || A.any incompatible errors then [] else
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
        _ | not (A.null actual.errors) && not (inferred target || tupleHint target || arrayHint target)
          , not (A.any (\d -> A.elem d.code [1360, 2322, 2326, 2353, 2559, 2560, 2739, 2740, 2741, 2418, 2820, 1117, 1312, 18046]) actual.errors) ->
            actual { errors = actual.errors <> checkedMismatch env use at target expr actual.ty }
        _ -> finishCheck env use at target expr actual
    Cast pos value@(ArrayLit _ _) (TNamed _ "const" []) ->
      finishCheck env use at target expr (constArray env target pos value)
    Cast pos value@(ObjectLit _ _) (TNamed _ "const" []) ->
      finishCheck env use at target expr (constArray env target pos value)
    -- Every sequence constituent can describe the same position.
    -- Keep discriminants from specific slots even beside any. Compare
    -- the completed literal once against the original intersection.
    ArrayLit start values ->
      let resolvedTarget = if inferred target then TInfer else resolve env.defs target
          hasSpread = A.any isSpread values
      in case resolvedTarget of
        TIntersection parts
          | not hasSpread
          , sequences <- map (resolve env.defs) parts
          , A.all sequenceType sequences
            || A.any (case _ of
              TTuple _ _ -> true
              other -> tupleLikeObject other) sequences
            || (A.any sequenceType sequences && A.any fixedLengthObject sequences) ->
            finishCheck env use at target expr (contextualArray env resolvedTarget sequences start values)
        -- A tuple in any arm provides positional context. Compare the resulting
        -- tuple with the original union to keep correlated positions together.
        TUnion choices
          | arms <- A.filter (case _ of
              TNull -> false
              TUndefined -> false
              TNamed _ name [_] | Async.recognized name -> false
              _ -> true) choices
          , flattenChoice <- (let go d ty
                                    | d >= 8 = [ty]
                                    | otherwise = case resolve env.defs ty of
                                        TUnion inner -> A.concatMap (go (d + 1)) inner
                                        other -> [other]
                              in go 0)
          , alternatives <- A.concatMap flattenChoice arms
          , A.any (case _ of
              TTuple _ _ -> true
              _ -> false) alternatives ->
            case alternatives of
              [one] -> check env use at one expr
              _ ->
                let changes = readChanges env first invalidateReads values
                    n = A.length values
                    fitsLength = case _ of
                      TTuple _ slots -> n >= tupleMinimum slots && (A.any restSlot slots || n <= A.length slots)
                      _ -> true
                    fitsElement (TTuple _ slots) =
                      A.all (\(Tuple i e) -> case A.index slots i, e of
                        Just slot, Literal _ raw prim | not (restSlot slot) ->
                          let lit = TLiteral raw prim
                              resolvedSlot = resolve env.defs (slotType slot)
                          in case resolvedSlot of
                               TLiteral _ _ -> assignable env.defs lit resolvedSlot
                               TUnion arms' | A.all (\a -> case resolve env.defs a of
                                 TLiteral _ _ -> true
                                 TEnumMember _ _ _ _ -> true
                                 _ -> false) arms' -> assignable env.defs lit resolvedSlot
                               _ -> true
                        _, _ -> true) (A.mapWithIndex Tuple values)
                    fitsElement _ = true
                    sized = if hasSpread then alternatives
                            else let f = A.filter (\c -> fitsLength c && fitsElement c) alternatives in if A.null f then alternatives else f
                    position i (TTuple _ slots)
                      | hasSpread = tupleAt false slots i
                      | otherwise = tupleContext slots n i
                    position _ other = arrayElementContext env other
                    hint i = case A.mapMaybe (position i) sized of
                      [] -> TInfer
                      ts -> union ts
                    item i e = check (beforeWrite env changes (first e)) Assignment (first e) (hint i) e
                    hasTupleChoice = A.any (case _ of
                      TTuple _ _ -> true
                      _ -> false) sized
                    hasArrayChoice = A.any (isJust <<< arrayElementContext env) sized
                in if hasSpread then
                  let prefix = A.mapWithIndex (\i _ -> hint i) values
                  in finishCheck env use at target expr (tupleLiteral start env (infer env) (\t e -> check env Assignment (first e) t e) false prefix values)
                else
                  let parts = A.mapWithIndex item values
                      resTy = if not hasTupleChoice && hasArrayChoice
                              then TArray (union (map _.ty parts))
                              else TTuple { readonly: false, at: start, starts: [] } (map _.ty parts)
                  in finishCheck env use at target expr { ty: resTy, errors: A.concatMap _.errors parts }
        TTuple { readonly: ro } ts | hasSpread ->
          finishCheck env use at target expr (tupleLiteral start env (infer env) (\t e -> check env Assignment (first e) t e) ro ts values)
        TTuple info ts ->
          let hint = tupleContext ts (A.length values)
              prefix = A.length (A.takeWhile (not <<< restSlot) ts)
              -- A non-contextual expression in an open region is checked
              -- as part of the complete tuple, preserving error locations.
              targetAt i e | i < prefix || isContextualExpr e = fromMaybe TInfer (hint i)
              targetAt _ _ = TInfer
              changes = readChanges env first invalidateReads values
              item i e = check (beforeWrite env changes (first e)) Assignment (first e) (targetAt i e) e
              parts = A.mapWithIndex item values
              slots = if tupleHint target then map (widen <<< _.ty) parts else map _.ty parts
          in finishCheck env use at target expr { ty: TTuple (info { at = start, starts = [] }) slots, errors: A.concatMap _.errors parts }
        targetObj@(TObject fs) | tupleLikeObject targetObj ->
          if hasSpread then
            finishCheck env use at target expr (tupleLiteral start env (infer env) (\t e -> check env Assignment (first e) t e) false [] values)
          else
            let changes = readChanges env first invalidateReads values
                targetAt i = case fieldNamed (show i) fs of
                  Just f | isPublic f -> optional f.optional f.ty
                  _ -> TInfer
                item i e = check (beforeWrite env changes (first e)) Assignment (first e) (targetAt i) e
                parts = A.mapWithIndex item values
            in finishCheck env use at target expr { ty: syntheticTuple false (map _.ty parts), errors: A.concatMap _.errors parts }
        _ ->
          let -- An array in a union can supply the contextual element type.
              -- Recursive tree types commonly alternate object and array arms.
              -- Keep the inferred elements for competing arrays so [1, "x"]
              -- cannot satisfy number[] | string[] via contextual widening.
              flattenU d ty
                | d >= 8 = [ty]
                | otherwise = case resolve env.defs ty of
                    TUnion inner -> A.concatMap (flattenU (d + 1)) inner
                    other -> [other]
              candidates = case resolvedTarget of
                TInfer -> []
                TUnion choices ->
                  let parts = A.concatMap (flattenU 0) choices
                      ambiguous = case _ of
                        TTuple _ _ -> true
                        TUnknown -> true
                        TObject [] -> true
                        t@(TObject _) -> assignable env.defs (TArray TUnknown) t
                        t -> isAny t
                  in if A.any ambiguous parts then [] else A.mapMaybe (arrayElementContext env) parts
                ty -> A.fromFoldable (arrayElementContext env ty)
              expected = case candidates of
                [] -> TInfer
                [one] -> one
                many -> union many
              dynamic (Spread _ (ArrayLit _ _)) = false
              dynamic e = isSpread e
              allSpread = hasSpread && A.all dynamic values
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
              checkElem e =
                let elemAt = case e of
                      ObjectLit _ _ | at < 0 -> -1
                      _ -> first e
                    res = check (beforeWrite env changes (first e)) Assignment elemAt expected e
                in if elemAt < 0 then res { errors = map (\d -> if d.at < 0 then d { at = first e } else d) res.errors } else res
              item e
                | Spread pos operand <- e, not (inferred expected) =
                    let isDirectArrayLit = case operand of
                          ArrayLit _ _ -> true
                          _ -> false
                        checked = if isDirectArrayLit
                          then infer (beforeWrite env changes pos) operand
                          else inferReturn (beforeWrite env changes pos) (TReadonlyArray expected) operand
                        elem = iterable env (if isDirectArrayLit then first operand else pos) checked.ty
                        assignErr =
                          if not (dynamic e) && A.null checked.errors && A.null elem.errors
                          then mismatch env.defs Assignment pos elem.ty expected
                          else []
                    in { ty: elem.ty, errors: checked.errors <> elem.errors <> assignErr }
                | allSpread = infer (beforeWrite env changes (first e)) e
                | not (inferred hint) =
                    let actual = inferReturn (beforeWrite env changes (first e)) hint e
                    in if inferred expected || assignable env.defs actual.ty hint then actual
                       else checkElem e
                | otherwise = checkElem e
              results = map item values
              elementOf e r
                | Scope.fixedArgument env e = r.ty
                | TLiteral _ _ <- r.ty, (not (inferred hint) && not (assignable env.defs (widen r.ty) hint))
                    || (not (inferred expected) && not (assignable env.defs (widen r.ty) expected)) = r.ty
                | TEnumMember _ _ _ _ <- r.ty, (not (inferred hint) && not (assignable env.defs (widen r.ty) hint))
                    || (not (inferred expected) && not (assignable env.defs (widen r.ty) expected)) = r.ty
                | otherwise = widen r.ty
              reduceCallableUnion rawTy = case rawTy of
                TUnion parts | A.length parts >= 2 ->
                  let callableObj t = case resolve env.defs t of
                        TObject fs -> A.any isCall fs
                        _ -> false
                      hasAnyRet t = case resolve env.defs t of
                        TObject fs -> A.any (\f -> isCall f && case f.ty of
                          TFunction _ _ r -> isAny (resolve env.defs r)
                          _ -> false) fs
                        _ -> false
                      dominates sup = A.all (\x -> sameType x sup || assignable env.defs x sup) parts
                  in if A.all callableObj parts then
                       case A.filter dominates parts of
                         [one] -> one
                         many | Just anySup <- A.find hasAnyRet many -> anySup
                         _ -> rawTy
                     else rawTy
                _ -> rawTy
              element
                | inferred expected || tupleHint expected || allSpread || not (inferred hint) || (case use of
                    Satisfaction -> true
                    SatisfactionMember -> true
                    _ -> false) =
                    let rawItems = A.zipWith (\e r -> { fresh: isFreshLiteral e, ty: elementOf e r }) values results
                    in reduceCallableUnion (combineFreshUnion env.defs rawItems)
                | Argument <- use, TFunction _ _ _ <- resolve env.defs expected = union (map _.ty results)
                | A.length candidates > 1 = union (map _.ty results)
                | otherwise = expected
              -- A non-tuple spread makes the remaining positions variable.
              -- TypeScript falls back to the suffix element type when reporting
              -- a failed positional check, and to the array for pure spreads.
              -- When an array literal contains an un-errored 'any' element,
              -- its inferred element type is 'any', so element-level assignment
              -- mismatches against the contextual array type are suppressed.
              hasAny = not (inferred expected) && A.any (\r -> isAny r.ty && A.null r.errors) results
              missingComma e d = case e of
                Call pos callee _ args | d.code == 2349 && d.at == pos, Just (TemplateObject _) <- A.head args ->
                  case callee of
                    Template _ _ -> diagnostic pos 2796 "It is likely that you are missing a comma to separate these two template expressions. They form a tagged template expression which cannot be invoked."
                    Literal _ raw TString | CU.take 1 raw == "`" -> diagnostic pos 2796 "It is likely that you are missing a comma to separate these two template expressions. They form a tagged template expression which cannot be invoked."
                    _ -> d
                _ -> d
              bctDominated = not (inferred expected) && not allSpread && not hasAny && A.length values >= 2
                && A.any (\r -> not (A.null r.errors) && A.all (\d -> A.elem d.code [2322, 2739, 2740, 2741]) r.errors) results
                && A.all (\r -> A.all (\d -> A.elem d.code [2322, 2739, 2740, 2741]) r.errors) results
                && A.any (\r -> A.null r.errors) results
                && (let bctRes = map (\e -> assertionItem (beforeWrite env changes (first e)) expected e) values
                        bct = combineFreshUnion env.defs (A.zipWith (\e r -> { fresh: isFreshLiteral e, ty: r.ty }) values bctRes)
                    in A.all (A.null <<< _.errors) bctRes && assignable env.defs bct expected)
              filterElem e r =
                let base = map (missingComma e) r.errors
                in if bctDominated then []
                   else if not hasAny then base
                   else if A.any (\d -> A.elem d.code [2322, 2353, 2739, 2740, 2741]) base then
                     map (missingComma e) (infer (beforeWrite env changes (first e)) e).errors
                   else base
              errors = case A.findIndex dynamic values of
                Just i | not allSpread && not (inferred expected) ->
                  let suffix = union (A.zipWith (\e r -> if isSpread e || Scope.fixedArgument env e then r.ty else case r.ty of
                        TLiteral _ _ | not (assignable env.defs (widen r.ty) expected) -> r.ty
                        TEnumMember _ _ _ _ | not (assignable env.defs (widen r.ty) expected) -> r.ty
                        _ -> widen r.ty) (A.drop i values) (A.drop i results))
                      issues j r = case A.index values j of
                        Just e | j >= i && A.null r.errors -> mismatch env.defs Assignment (first e) suffix expected
                        _ -> r.errors
                  in A.concat (A.mapWithIndex issues results)
                _ -> A.concat (A.zipWith filterElem values results)
          in if inferred expected && reductionOverflow env.defs element then
               { ty: TAny, errors: A.snoc errors (diagnostic start 2590 "Expression produces a union type that is too complex to represent.") }
             else finishCheck env use at target expr { ty: TArray element, errors }
    Arrow start names ps result spec body -> functionValue false env Nothing use at target start names ps result spec body
    _ ->
      let raw = expression env target expr
          value = case raw.ty of
            TPredicate _ _ _ _ _ -> raw { ty = returnValue raw.ty }
            _ -> raw
      in if inferred target || tupleHint target || arrayHint target then value else
           value { errors = appendArr value.errors (checkedMismatch env use at target expr value.ty) }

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
        TUnion choices ->
          if A.any (\c -> case resolve env.defs c of
              TAny -> true
              TUnknown -> true
              _ -> false) choices then target
          else
            let sigs = A.mapMaybe callable choices
                accepts (TFunction _ args _) = required (runtimeParameters ps) <= A.length (runtimeParameters args) || A.any _.rest args
                accepts _ = true
                applicable = A.filter accepts sigs
                chosen = if A.null applicable then sigs else applicable
            in combine false chosen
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
                (overload || p.optional == q.optional && sameType (resolve env.defs p.ty) (resolve env.defs q.ty))
              fits (TFunction [] args _) =
                (overload || A.length params == A.length args) && A.all identity (A.zipWith compatible params args)
              fits _ = false
              merge a b = a { ty = union [a.ty, b.ty], optional = a.optional || b.optional }
              add args (TFunction _ qs _) = A.zipWith merge args qs <>
                (if A.length args > A.length qs then A.drop (A.length qs) args else A.drop (A.length args) qs)
              add args _ = args
              objectResult (TFunction [] _ t) | TObject _ <- resolve env.defs t = Just t
              objectResult _ = Nothing
              output
                | not overload =
                    let rets = A.mapMaybe (\s -> case s of
                          TFunction [] _ t | not (inferred t) -> Just t
                          _ -> Nothing) signatures
                    in if A.length rets == A.length signatures then union rets else TInfer
                | A.all sameResult tail = ret
                | objects <- A.mapMaybe objectResult signatures, A.length objects == A.length signatures =
                    TIntersection objects
                | otherwise = TInfer
          in if A.all fits tail then TFunction [] (foldl add params tail) output else target
        _ -> target
      callable = callableAt 0
      callableAt d t
        | d >= 16 = Nothing
        | otherwise = case resolve env.defs t of
            fn@(TFunction _ _ _) -> Just fn
            TObject fs -> case A.filter isCall fs of
              [] -> Nothing
              [f] -> Just f.ty
              calls ->
                let fit = A.filter (\f -> case f.ty of
                      TFunction _ args _ -> required (runtimeParameters ps) <= A.length (runtimeParameters args) || A.any _.rest args
                      _ -> false) calls
                in case fit of
                  [] -> Nothing
                  [only] -> Just only.ty
                  many -> Just (overloadContext (map _.ty many))
            TIntersection parts -> case A.mapMaybe (callableAt (d + 1)) parts of
              [] -> Nothing
              [fn] -> Just fn
              fns -> Just (overloadContext fns)
            _ -> Nothing
      isUnionTarget = case resolve env.defs target of
        TUnion _ -> true
        _ -> false
      intersectedReturn t = case resolve env.defs target, t of
        TIntersection _, TIntersection _ -> true
        _, _ -> false
      context = case callback of
        _ | Satisfaction <- use -> result
        _ | SatisfactionMember <- use -> result
        _ | spec.async || spec.generator || not spec.concise || at < 0 -> result
        TFunction _ _ (TUnion ts) | A.any inferred ts -> result
        TFunction _ _ TVoid -> result
        TFunction _ _ TUnknown -> result
        TFunction _ _ TAny -> result
        TFunction _ _ (TPredicate _ _ _ _ _) -> result
        TFunction _ _ _ | Argument <- use, [Return _ (ObjectLit _ _)] <- body -> result
        TFunction _ _ t | [Return _ (ObjectLit _ _)] <- body, openResult t -> result
        TFunction [] _ t | Assignment <- use, not isUnionTarget, not (intersectedReturn t)
          , inferred result && not (inferred t) && not (openResult t) && A.all (\p -> inferred p.ty) ps -> t
        TFunction _ _ t | not isUnionTarget, not (intersectedReturn t), inferred result && not (openResult t) && A.any (\p -> inferred p.ty) ps
          , not (case use, resolve env.defs t of
              Argument, TUnion _ -> true
              _, _ -> false) -> t
        _ -> result
      outer = if immediate && not spec.async && not spec.generator
              then env { cold = env.cold { sameFlowFns = Set.insert env.fn env.cold.sameFlowFns } }
              else let closed = Scope.closureScope env start
                   in closed { cold = closed.cold { sameFlowFns = Set.empty } }
      cycle = case active of
        Just _ -> active
        _ -> Recursion.enter spec.self Nothing
      raw = signature assigned use (not (inferred result)) outer cycle (if spec.concise || at < 0 then start else at)
                  spec names ps context body callback
      -- A returned closure can outlive the local value namespace.
      -- Capture queries before an outer signature substitutes its own
      -- (possibly wider) parameter types.
      lookup n = case Scope.findValue n outer of
        Just b | b.fn > 0 && not (inferred b.ty) -> Just b.ty
        _ -> Nothing
      checked = if Set.isEmpty env.cold.queries || env.fn == 0 then raw else raw { ty = captureQueries lookup raw.ty }
      position = case use, spec.self of
        Argument, Just id -> id.at
        _, _ -> at
      compareUsing kind pos =
        let unionTupleRest ps' = case A.last ps' of
              Just p | p.rest, TUnion arms <- resolve env.defs p.ty ->
                A.any (\a -> case resolve env.defs a of
                  TTuple _ _ -> true
                  _ -> false) arms
              _ -> false
            comparable = case checked.ty of
              TFunction ns params ret | not (unionTupleRest params) -> TFunction ns (expandRest env.defs params) ret
              t -> t
        in checked { errors = checked.errors <> mismatch env.defs kind pos comparable target }
      compareAt = compareUsing use
  in case callback of
    _ | at < 0 || inferred target || tupleHint target || arrayHint target -> checked
    TFunction _ contextualParams _ | spec.async && spec.concise && inferred result && A.null checked.errors && required ps <= A.length contextualParams ->
      case body of
        [Return ret _] -> compareUsing Assignment ret
        _ -> compareAt position
    TFunction _ params _ | required ps > A.length params -> compareAt position
    _ | A.null checked.errors || not spec.concise && inferred result || A.all (\d -> d.code == 7006) checked.errors ->
      let compared = compareAt position
      in case use, body, callback of
        Argument, [Return _ (ObjectLit _ _)], TFunction _ _ t
          | not (A.null compared.errors) && spec.concise && inferred result && not (A.null ps) && A.all (inferred <<< _.ty) ps
          , not (isUnionTarget || intersectedReturn t || inferred t || openResult t || sameType t TVoid || sameType t TUnknown || sameType t TAny) ->
            let elabRaw = signature assigned use false outer cycle (if spec.concise || at < 0 then start else at) spec names ps t body callback
                elab = if Set.isEmpty env.cold.queries || env.fn == 0 then elabRaw else elabRaw { ty = captureQueries lookup elabRaw.ty }
            in if A.any (\d -> d.code == 2322) elab.errors then elab else compared
        _, _, _ -> compared
    _ -> checked

logical :: String -> Boolean
logical op = op == "&&" || op == "||" || op == "??"

type Guard = { body :: Array Stmt, statement :: Boolean }

guardValue :: Context -> Int -> Expr -> Array Stmt -> Boolean -> Typed
guardValue env at condition body statement = (guardWithFacts env at condition body statement).typed

guardWithFacts :: Context -> Int -> Expr -> Array Stmt -> Boolean -> { typed :: Typed, facts :: Map.Map Int Typed }
guardWithFacts env at condition body statement =
  let res = case condition of
        Binary start rightAt op a b | logical op -> shortCircuitWithFacts false env TInfer (Just {body, statement}) start rightAt op a b
        _ -> { typed: Conditions.known env condition body (testValue env condition), facts: Map.empty }
  in { typed: Conditions.test env at condition res.typed, facts: res.facts }

-- Pass the guarded body down the logical chain. Evaluate each operand
-- once, in the flow environment that can actually reach it.
shortCircuit :: Context -> Type -> Maybe Guard -> Int -> Int -> String -> Expr -> Expr -> Typed
shortCircuit env context guard at rightAt op a b =
  (shortCircuitWithFacts false env context guard at rightAt op a b).typed

shortCircuitWith :: Boolean -> Context -> Type -> Maybe Guard -> Int -> Int -> String -> Expr -> Expr -> Typed
shortCircuitWith mayFallback env context guard at rightAt op a b =
  (shortCircuitWithFacts mayFallback env context guard at rightAt op a b).typed

shortCircuitWithFacts :: Boolean -> Context -> Type -> Maybe Guard -> Int -> Int -> String -> Expr -> Expr -> { typed :: Typed, facts :: Map.Map Int Typed }
shortCircuitWithFacts mayFallback env context guard at rightAt op a b =
  let operand isLeft scope target body value =
        let fallbackSide = mayFallback || (isLeft && (op == "||" || op == "??")) || (inferred context && op == "??")
            hintOnlySide = mayFallback || (inferred context && op == "??")
        in case value of
          Binary start pos inner x y | logical inner -> shortCircuitWithFacts fallbackSide scope target body start pos inner x y
          Call _ _ _ _ | inferred target ->
            let raw = testValue scope value
                typed = raw { ty = returnValue raw.ty }
                known = case body of
                  Just g -> Conditions.known scope value g.body typed
                  _ -> typed
            in { typed: known, facts: Map.singleton (first value) raw }
          Unary uAt "!" inner@(Call _ _ _ _) | inferred target ->
            let raw = testValue scope inner
                val = Conditions.test scope (uAt + 1) inner (raw { ty = returnValue raw.ty })
                typed = { ty: Ops.unary scope.defs "!" val.ty, errors: val.errors }
                known = case body of
                  Just g -> Conditions.known scope value g.body typed
                  _ -> typed
            in { typed: known, facts: Map.singleton (first inner) raw }
          _ ->
            let typed = case value of
                  ObjectLit _ _ | not (inferred target) ->
                    if hintOnlySide then inferReturn scope target value else check scope Assignment (first value) target value
                  ArrayLit _ _ | not (inferred target) ->
                    if hintOnlySide then inferReturn scope target value else check scope Assignment (first value) target value
                  New _ _ _ _ | not (inferred target) -> expression scope target value
                  Call _ _ [] _ | not (inferred target) -> expression scope target value
                  Chain _ _ (Call _ _ [] _) | not (inferred target) -> expression scope target value
                  Conditional _ _ _ _ | not (inferred target) ->
                    if fallbackSide then inferReturn scope target value else check scope Assignment (first value) target value
                  _ -> infer scope value
                known = case body of
                  Just g -> Conditions.known scope value g.body typed
                  _ -> typed
            in { typed: known, facts: Map.empty }
      guarded = if op /= "&&" then guard else
        let outer = case guard of
              Just g | g.statement -> g.body
              _ -> []
            body = case b of
              Identifier _ _ -> outer
              _ -> A.cons (Expression b) outer
        in Just { body, statement: true }
      leftTarget = if op == "&&" then TInfer else context
      leftPair = case a of
        Call _ _ _ _ | op /= "??" && inferred leftTarget ->
          let raw = testValue env a
              typed = raw { ty = returnValue raw.ty }
              initVal = case guarded of
                Just g -> Conditions.known env a g.body typed
                _ -> typed
          in { initial: initVal, facts: Map.singleton (first a) raw, narrowLeft: \sc pos -> narrowResult raw sc a pos }
        Unary uAt "!" inner@(Call _ _ _ _) | op /= "??" && inferred leftTarget ->
          let raw = testValue env inner
              val = Conditions.test env (uAt + 1) inner (raw { ty = returnValue raw.ty })
              typed = { ty: Ops.unary env.defs "!" val.ty, errors: val.errors }
              initVal = case guarded of
                Just g -> Conditions.known env a g.body typed
                _ -> typed
          in { initial: initVal, facts: Map.singleton (first inner) raw, narrowLeft: \sc pos -> narrowResult raw sc inner (not pos) }
        _ ->
          let resL = operand true env leftTarget guarded a
              initVal = resL.typed
          in { initial: initVal, facts: resL.facts, narrowLeft: \sc pos -> case a of
                Literal _ _ TBoolean -> branchResult at initVal sc a pos
                Binary _ _ "=" _ _ -> narrowResult initVal sc a pos
                _ -> narrowWithFacts resL.facts 0 sc a pos }
      initial = leftPair.initial
      left = if op == "??" then Conditions.coalescing env rightAt a initial else Conditions.test env at a initial
      cw = conditionalWrites env a
      afterLeft = invalidateReads (fromMaybe env cw) a
      next = if op == "??" then narrow afterLeft (Binary (-1) (-1) "==" a (Literal (-1) "null" TNull)) true
             else leftPair.narrowLeft afterLeft (op == "&&")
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
      tupleFallback = case op, b of
        "??", ArrayLit _ _ | inferred context ->
          let nonNullL = Ops.part env.defs "??" true left.ty
          in case resolve env.defs nonNullL of
               TTuple _ slots -> syntheticTuple false (map (const TInfer) slots)
               _ -> TInfer
        "??", ObjectLit _ _ | inferred context ->
          let nonNullL = Ops.part env.defs "??" true left.ty
          in case resolve env.defs nonNullL of
               TObject fs | not (A.null fs) -> nonNullL
               TUnion arms | A.any (\a -> case fieldsOf env.defs a of
                 Just fs -> not (A.null fs)
                 Nothing -> false) arms -> nonNullL
               _ -> TInfer
        "??", Conditional _ _ y n | inferred context
          , isObjLit y || isObjLit n ->
          let nonNullL = Ops.part env.defs "??" true left.ty
          in case resolve env.defs nonNullL of
               TObject fs | not (A.null fs) -> nonNullL
               TUnion arms | A.any (\a -> case fieldsOf env.defs a of
                 Just fs -> not (A.null fs)
                 Nothing -> false) arms -> nonNullL
               _ -> TInfer
        _, _ -> TInfer
        where
        isObjLit (ObjectLit _ _) = true
        isObjLit _ = false
      rightRes = case b of
        Arrow start ns ps ret spec body | op /= "&&" ->
          let hint = if inferred context then inputHint left.ty
                     else if reach then context else TInfer
          in { typed: functionValue false next Nothing Assignment (-1) hint start ns ps ret spec body, facts: Map.empty }
        Arrow start ns ps ret spec body | op == "&&" && not (inferred context) && reach ->
          { typed: functionValue false next Nothing Assignment (-1) context start ns ps ret spec body, facts: Map.empty }
        _ -> operand false next (if reach then (if not (inferred context) then context else tupleFallback) else TInfer) fallback b
      right = rightRes.typed
      mergedFacts =
        if op == "??" || isJust cw || A.length afterLeft.reads /= A.length env.reads then leftPair.facts
        else if Map.isEmpty rightRes.facts then leftPair.facts
        else if Map.isEmpty leftPair.facts then rightRes.facts
        else Map.union leftPair.facts rightRes.facts
      rawResult = Optional.binary env at rightAt op a left b right
      result = case op of
        _ | op == "||" || op == "??" ->
          let leftPart = Ops.part env.defs op true left.ty
              rightPart = if reach then right.ty else TNever
              items = A.filter (\x -> not (sameType (resolve env.defs x.ty) TNever))
                [ { fresh: isFreshLiteral a, ty: leftPart }
                , { fresh: isFreshLiteral b, ty: rightPart } ]
              combined = if A.length items == 2 && A.any _.fresh items
                         then combineFreshUnion env.defs items
                         else rawResult.ty
          in rawResult { ty = reduceLogicalUnion env.defs combined }
        _ -> rawResult
  -- In an OR chain the whole result can be a known callable, promise
  -- or enum member even when the first operand by itself is optional.
  in case a, guard of
    Binary _ _ inner _ _, _ | logical inner -> { typed: result, facts: mergedFacts }
    _, Just g | op /= "&&", reach -> { typed: Conditions.known env a g.body result, facts: mergedFacts }
    _, _ -> { typed: result, facts: mergedFacts }

writeBinding :: Context -> String -> Int -> String -> Typed
writeBinding env op at name =
  let result = writeName env op at name
      inClass = env.cold.className /= ""
      reason = if inClass then "Class definitions are automatically in strict mode."
               else "Modules are automatically in strict mode."
  in if name /= "eval" && name /= "arguments" then result else
       result { errors = A.cons (diagnostic at (if inClass then 1210 else 1215) ("Invalid use of '" <> name <> "'. " <> reason)) result.errors }

writeName :: Context -> String -> Int -> String -> Typed
writeName env op at name =
  let update = isUpdate op
      compoundOp = A.elem op ["+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^=", "<<=", ">>=", ">>>="]
  in case Scope.findValue name env of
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
        _ -> { ty: if update || compoundOp then binding.ty else binding.declared
             , errors: accessErrors env at name binding (op /= "=") }
    Nothing | A.elem name ["eval", "encodeURI", "encodeURIComponent", "decodeURI", "decodeURIComponent", "parseInt", "parseFloat", "isFinite", "isNaN"] ->
      invalid (diagnostic at 2630 ("Cannot assign to '" <> name <> "' because it is a function."))
    Nothing | name == "NaN" || name == "Infinity" -> ok TNumber
    Nothing | Just ty <- Library.global name -> ok ty
    Nothing | Map.member ("@namespace#" <> name) env.defs -> readValue env at name
    Nothing -> invalid (Scope.missingValue env at name)

-- Keep assignment targets consistent between updates, ordinary writes
-- and for-in/of heads. The read-only index option applies only to reads.
type Access = { read :: Type, target :: Typed, receiver :: Type }

hasFreshUnionExpr :: Expr -> Boolean
hasFreshUnionExpr = case _ of
  Binary _ _ op a b | op == "||" || op == "??" ->
    isObj a || isObj b || hasFreshUnionExpr a || hasFreshUnionExpr b
  Conditional _ _ a b -> isObj a || isObj b || hasFreshUnionExpr a || hasFreshUnionExpr b
  _ -> false
  where
  isObj (ObjectLit _ _) = true
  isObj _ = false

freshUnionRead :: Definitions -> Expr -> Type -> Type
freshUnionRead defs obj ty =
  if not (hasFreshUnionExpr obj) then ty
  else case resolve defs ty of
    TUnion parts -> case traverse (\p -> case resolve defs p of
      TObject fs -> Just fs
      _ -> Nothing) parts of
      Just shapes | A.length shapes >= 2 -> Collection.objects shapes
      _ -> ty
    _ -> ty

stripFreshUnionWrite :: Definitions -> Expr -> Type -> Type
stripFreshUnionWrite defs obj ty =
  if not (hasFreshUnionExpr obj) then ty
  else case resolve defs ty of
    TUnion parts ->
      let isPhantom f = f.at == -1 && isNamed f && f.optional && sameType (resolve defs f.ty) TUndefined
          stripArm p = case resolve defs p of
            TObject fs | A.any isPhantom fs -> TObject (A.filter (not <<< isPhantom) fs)
            _ -> p
      in TUnion (map stripArm parts)
    _ -> ty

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
      readTy = if op == "" then freshUnionRead env.defs obj value.ty else stripFreshUnionWrite env.defs obj value.ty
      result = Ops.memberFor (op /= "") env strict at obj readTy name
      -- A setter-only private slot is a valid assignment destination.
      -- Reading it, including as the receiver of a nested write, is not.
      checked
        | CU.take 1 name == "#", op /= "=", A.null result.errors
        , Just slot <- A.find (\s -> s.name == name) env.cold.privateNames, slot.setter =
            invalid (diagnostic (first obj) 2806 "Private accessor was defined without a getter.")
        | op == "" = Scope.guarded env (Member at obj name) result
        | CU.take 1 name == "#" = Ops.privateWrite env obj at name result
        | otherwise = Assertion.writable env (Just name) obj (first obj) at value.ty (TLiteral (show name) TString) result
      readVal = if op == "" && not (CU.take 1 name == "#" && A.null result.errors && A.any (\s -> s.name == name && s.setter) env.cold.privateNames)
                then checked.ty
                else (Scope.guarded env (Member at obj name) result).ty
  in { read: readVal, target: checked { errors = value.errors <> checked.errors }, receiver: value.ty }

indexed :: Context -> Boolean -> Boolean -> Int -> Expr -> Expr -> Access
indexed env writes strict start obj@(Binary _ _ "," _ _) key =
  let prefix = commaPrefix (startFlow env []) obj
      result = indexed prefix.env writes strict start (lastOperand obj) key
      target = result.target
  in result { target = target { errors = prefix.errors <> target.errors } }
indexed env writes strict start obj key =
  let value = Optional.receiver env false obj (infer env obj)
      index = infer env key
      readTy = if not writes then freshUnionRead env.defs obj value.ty else stripFreshUnionWrite env.defs obj value.ty
      result = case obj of
        Identifier _ _ | not writes, Just ty <- Evolving.slot env obj key index.ty -> ok ty
        _ | Just ty <- Scope.indexedDomain env readTy index.ty -> ok ty
        _ -> Ops.index env strict start obj key readTy index.ty
      checked = if writes then Assertion.writable env Nothing obj start (first key) value.ty index.ty result
                else Scope.guarded env (Index start obj key) result
      readVal = if not writes then checked.ty else (Scope.guarded env (Index start obj key) result).ty
  in { read: readVal, target: checked { errors = value.errors <> index.errors <> checked.errors }, receiver: value.ty }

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
      Member at obj name -> property env op (update && env.cold.noUncheckedIndexedAccess) at obj name
      Index pos obj key -> indexed env true (update && env.cold.noUncheckedIndexedAccess) pos obj key
      Literal at _ TUndefined | not (Scope.hasValue "undefined" env) ->
        plain (invalid (diagnostic at 2539 "Cannot assign to 'undefined' because it is not a variable."))
      Unary _ "nonNull" child ->
        let access = writeTargetAt env op start child
            strip2454 = case child of
              Identifier pos _ -> A.filter (\d -> not (d.code == 2454 && d.at == pos))
              _ -> identity
            target = access.target { errors = strip2454 access.target.errors }
        in access { read = nonNullType env child access.read, target = target }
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
          _ -> plain { ty: TAny, errors: A.snoc read.errors error }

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
          in case lookupDef (queryKey root) env.defs of
            Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) -> TAny
            Just _ -> TQuery pos root []
            Nothing -> TAny
        _ -> TAny
      validate i value =
        let item = infer env value
            pos = first value
            options = Library.reference "ImportCallOptions"
        in item.errors <> case i of
          0 | not (assignable env.defs item.ty TString) ->
            [diagnostic pos 7036 ("Dynamic import's specifier must be of type 'string', but here has type '" <> describeType item.ty <> "'.")]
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

prependErrors :: Array Diagnostic -> Typed -> Typed
prependErrors errs res = if A.null errs then res else res { errors = appendArr errs res.errors }

-- Only the outer call of an inferred initializer produces this binding.
-- Nested calls do not inherit its return-type dependency.
expressionWith :: Maybe Recursion.Name -> Context -> Type -> Expr -> Typed
expressionWith owner env context expr = case expr of
    Chain _ _ value -> case Evolving.direct env value of
      Just direct -> infer env direct
      Nothing -> Optional.chain check env context value
    Optional optOwner -> infer env optOwner
    Spread _ operand ->
      let value = infer env operand
      in prependErrors value.errors (iterable env (first operand) value.ty)
    Missing _ -> ok TUndefined
    TemplateObject _ -> ok (Library.reference "TemplateStringsArray")
    Template _ template -> Interpolation.evaluate env (infer env) (Interpolation.contextual env.defs context) template
    Literal at "undefined" TUndefined | Scope.hasValue "undefined" env -> readValue env at "undefined"
    Literal _ value ty -> case ty of
      TString -> ok (TLiteral value ty)
      TBoolean -> ok (TLiteral value ty)
      TNumber -> ok (TLiteral value ty)
      TBigInt -> ok (TLiteral value ty)
      _ -> ok ty
    Identifier _ "#invalidImport" -> ok TAny
    Identifier _ "import.meta" -> ok (Library.reference "ImportMeta")
    Identifier at name -> readValue env at name
    Member at obj name -> (property env "" env.cold.noUncheckedIndexedAccess at obj name).target
    Index start obj key -> (indexed env false env.cold.noUncheckedIndexedAccess start obj key).target
    ClassExpr _ cls ->
      let result = classExpression check staticBlock { target: context, evaluate: assertionValue, binding: Nothing } env cls
      in prependErrors (parameterErrors env.defs cls.params) result
    New at callee types args ->
      let raw = infer env callee
          literal name = invalid (diagnostic (first callee) 18050 ("The value '" <> name <> "' cannot be used here."))
          fn = case callee, raw.ty of
            Literal _ _ TNull, _ -> literal "null"
            Literal _ _ TUndefined, _ -> literal "undefined"
            Identifier _ "undefined", TUndefined | not (Scope.hasValue "undefined" env) -> literal "undefined"
            _, _ -> Optional.requiredValue env false callee raw
          changes = readChanges env first invalidateReads args
          arg target e = check (beforeWrite env changes (first e)) Argument (first e) target e
          targetType = case fn.ty of
            TNever | not (A.null fn.errors) -> TInfer
            _ | not (A.null fn.errors) && isAny fn.ty -> TInfer
            _ -> fn.ty
      in prependErrors fn.errors (construct env arg at context targetType types args)
    Call _ (Identifier _ "import") _ args -> dynamicImport env args
    Call at callee types args ->
      let ordinary calleeValue = case calleeValue of
            -- An immediately invoked expression obtains unannotated
            -- parameter types from the supplied arguments. Missing
            -- parameters receive undefined, including in destructuring.
            Arrow start ns ps result spec body | A.any (inferred <<< _.ty) ps && not (A.any isSpread args) ->
              let offset = A.length ps - A.length (runtimeParameters ps)
                  actual argExpr = widen (infer env argExpr).ty
                  inferArg i p
                    | i < offset || not (inferred p.ty) = p
                    | p.rest = p { ty = syntheticTuple false (map actual (A.drop (i - offset) args)) }
                    | otherwise = case A.index args (i - offset) of
                        Just supplied -> p { ty = actual supplied }
                        Nothing | Defaults.defaulted p -> p
                        _ -> p { ty = TUndefined, optional = true }
                  inferredParams = A.mapWithIndex inferArg ps
                  hint = if inferred context then TInfer else TFunction ns inferredParams context
              in functionValue (not spec.generator) env Nothing Assignment (-1) hint start ns inferredParams result spec body
            Arrow start ns ps _ spec _ | spec.generator && not (inferred context) ->
              check env Assignment start (TFunction ns ps context) callee
            Arrow start ns ps result spec body ->
              let hint = if inferred context then TInfer else TFunction ns ps context
              in functionValue (not spec.generator) env Nothing Assignment (-1) hint start ns ps result spec body
            Identifier pos "super" | env.fn /= env.cold.constructorFn ->
              invalid (diagnostic pos 2337 "Super calls are not permitted outside constructors or in nested functions inside constructors.")
            Identifier pos "super" -> case env.cold.superCall of
              TInfer -> invalid (diagnostic pos 2335 "'super' can only be referenced in a derived class.")
              TNull -> invalid (diagnostic pos 17005 "A constructor cannot contain a 'super' call when its class extends 'null'.")
              signatureType -> ok signatureType
            Identifier pos "await" | not env.cold.async && env.fn /= 0 && not (Scope.hasValue "await" env) ->
              invalid (diagnostic pos 2311 "Cannot find name 'await'. Did you mean to write this in an async function?")
            _ | Just (TemplateObject _) <- A.head args -> infer env calleeValue
            _ -> Optional.receiver env true calleeValue (infer env calleeValue)
          -- Carry a member's receiver into the call. Rechecking its
          -- expression here would revisit every earlier call in a chain.
          targetOf part = case part of
            Member pos obj name | Just array <- Evolving.append env part ->
              let method = prependErrors array.errors (Ops.member env false pos obj array.ty name)
              in { receiver: array.ty, read: method.ty, target: method }
            Member pos obj name -> property env "" env.cold.noUncheckedIndexedAccess pos obj name
            Index pos obj key -> indexed env false env.cold.noUncheckedIndexedAccess pos obj key
            Unary _ "nonNull" child ->
              let access = targetOf child
                  strip2454 = case child of
                    Identifier pos _ -> A.filter (\d -> not (d.code == 2454 && d.at == pos))
                    _ -> identity
              in access { target = access.target { ty = nonNullType env child access.target.ty, errors = strip2454 access.target.errors } }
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
      in prependErrors fn.errors (invoke context env arg at callee access.receiver fn types args)
    Unary at op operand | op == "yield" || op == "yield*" ->
      (Generators.suspend check expression env context false at op operand).value
    Unary at "delete" operand -> Optional.remove check env at operand
    Unary at "await" operand ->
      let awaitHint = case operand of
            Call _ _ _ _ | not (inferred context) -> union [context, TNamed (-2) "PromiseLike" [{ at: -1, ty: context }]]
            New _ _ _ _ | not (inferred context) -> union [context, TNamed (-2) "PromiseLike" [{ at: -1, ty: context }]]
            _ -> TInfer
          value = if inferred awaitHint then infer env operand else expression env awaitHint operand
          scope = if env.cold.async || env.fn == 0 then []
                  else [diagnostic at 1308 "'await' expressions are only allowed within async functions and at the top levels of modules."]
          unwrapped = Async.unwrap (resolve env.defs) union at 1320 value.ty
          wrapParam arm = case resolve env.defs arm of
            TNamed _ n [] | Just (Parameter _) <- Map.lookup n env.defs ->
              TNamed (-1) "Awaited" [{ at: -1, ty: arm }]
            _ -> arm
          awaitedTy = case unwrapped.ty of
            TUnion arms -> union (map wrapParam arms)
            other -> wrapParam other
          awaited = unwrapped { ty = awaitedTy }
      in prependErrors (appendArr scope value.errors) awaited
    Unary at op operand | isUpdate op ->
      let prefix = op == "++" || op == "--"
          start = if prefix then at + 1 else at
          operation = if op == "post++" then "++" else if op == "post--" then "--" else op
          access = case operand of
            Identifier _ "this" | not (Scope.hasValue "this" env) ->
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
      in { ty: Ops.unary env.defs op value.ty, errors: appendArr value.errors errors }
    Instantiation _ operand targs ->
      let value = infer env operand
          typeIssues = A.concatMap (typeErrorsIn env env.defs <<< _.ty) targs
          specialized = checkInstantiation env.defs (resolve env.defs value.ty) targs
          issues = if A.null value.errors then appendArr typeIssues specialized.errors else appendArr value.errors typeIssues
      in { ty: specialized.ty, errors: issues }
    Unary at op operand ->
      let value
            -- The assertion removes nullish results after generic inference.
            -- It does not impose a non-null input on the call itself.
            | op == "nonNull", Call _ _ _ _ <- operand = expressionWith owner env context operand
            | op == "nonNull", Identifier pos _ <- operand =
                let raw = infer env operand
                in raw { errors = A.filter (\d -> not (d.code == 2454 && d.at == pos)) raw.errors }
            | op == "!" = Conditions.test env (at + 1) operand (infer env operand)
            | op == "+" || op == "-" || op == "~" = Optional.numeric env (at + 1) operand (infer env operand)
            | otherwise = infer env operand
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
            "nonNull", _ -> nonNullType env operand value.ty
            _, _ -> Ops.unary env.defs op value.ty
      in { ty, errors: appendArr value.errors issues }
    Binary _ _ "=" lhs rhs | assignmentPattern lhs ->
      (assignment check inferReturn (\ctx -> writable ctx "=") env lhs rhs).result
    Binary at pos "=" lhs rhs ->
      let expandoUpdate =
            if canHaveExpando env
            then Expando.assignmentExpr (Binary at pos "=" lhs rhs) >>= Expando.extend infer [] env
            else Nothing
      in case expandoUpdate of
        Just update -> { ty: update.ty, errors: update.errors }
        Nothing ->
          let access = case lhs of
                Index _ obj key | Just array <- Evolving.receiver env obj, index <- infer env key
                                , assignable env.defs index.ty TNumber ->
                    { receiver: array.ty, read: TUnknown, target: { ty: TUnknown, errors: appendArr array.errors index.errors } }
                _ -> writeTargetAt env "=" at lhs
              left = access.target
              -- Arithmetic and shifts produce a primitive result. TypeScript
              -- checks such a write to a variable against its base type, even
              -- if the right operand does not read that variable. Properties
              -- and ordinary assignments keep their declared write type.
              destination = case lhs, rhs of
                Identifier _ name, _ | Just b <- Scope.findValue name env, Scope.Growing _ _ <- b.arrayState -> TInfer
                Identifier _ name, _ | Just b <- Scope.findValue name env
                  , isAny b.declared && not b.explicit && Map.member name env.cold.implicit -> TInfer
                Identifier _ _, Binary _ _ op _ _
                  | A.elem op ["+", "-", "*", "/", "%", "**", "<<", ">>", ">>>"] ->
                    case resolve env.defs left.ty of
                      TUnion choices -> union (map widen choices)
                      t@(TLiteral _ _) -> widen t
                      t@(TEnumMember _ _ _ _) -> widen t
                      _ -> left.ty
                _, _ -> left.ty
              rawResult = assignmentValue env at destination access.receiver rhs
              methodAssignOk = case lhs of
                Member _ _ prop | not (A.null rawResult.errors) ->
                  case fieldsOfMember env.defs prop access.receiver >>= readField prop of
                    Just f -> case f.kind of
                      MethodKey -> assignableMember env.defs rawResult.ty (f { ty = destination, optional = false })
                      ComputedMethod _ -> assignableMember env.defs rawResult.ty (f { ty = destination, optional = false })
                      ClassProperty _ _ info | info.method -> assignableMember env.defs rawResult.ty (f { ty = destination, optional = false })
                      _ -> projectedMethodTarget env.defs f.ty && assignableMember env.defs rawResult.ty (f { kind = MethodKey, ty = destination, optional = false })
                    Nothing -> false
                _ -> false
              result = if methodAssignOk
                       then rawResult { errors = A.filter (\d -> not (d.code == 2322 && (d.at == at || d.at == first rhs))) rawResult.errors }
                       else rawResult
              -- A relation overflow is attached to the expression as well
              -- as the target of an assignment. The CLI reports both starts.
              overflow = if A.null result.errors then []
                else map (\d -> d { site = first rhs })
                  (A.filter (\d -> d.code == 2859 && d.at == at) result.errors)
          in prependErrors (appendArr left.errors overflow) result
    Binary at rightAt op a b | logicalAssignment op ->
      let operator = CU.dropRight 1 op
          access = writeTarget env "=" a
          dest = access.target
          left = case a of
            Identifier pos name | Just binding <- Scope.findValue name env ->
              let errors = if op == "&&=" && A.null dest.errors then accessErrors env pos name binding true else dest.errors
              in { ty: binding.ty, errors }
            _ -> dest { ty = access.read }
          scope = if op == "??=" then env else narrow env a (op == "&&=")
          right = assignmentValue scope (first a) dest.ty access.receiver b
          rawRes = Optional.binary env at rightAt operator a left b right
      in if op == "??=" && isFreshLiteral b then
           let leftPart = Ops.part env.defs "??" true left.ty
               items = A.filter (\x -> not (sameType (resolve env.defs x.ty) TNever))
                 [ { fresh: false, ty: leftPart }, { fresh: true, ty: right.ty } ]
           in if A.length items == 2 then rawRes { ty = combineFreshUnion env.defs items } else rawRes
         else rawRes
    Binary at rightAt op a b | A.elem op ["+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^=", "<<=", ">>=", ">>>="] ->
      let access = writeTarget env op a
          right = infer env b
      in Optional.compound env access.target.ty at rightAt op a { ty: access.read, errors: access.target.errors } b right
    Binary at rightAt "," a b ->
      let left = commaLeft (startFlow env []) at rightAt a
      in prependErrors left.errors (infer left.env b)
    Binary at rightAt op a b | logical op -> shortCircuit env context Nothing at rightAt op a b
    Binary at rightAt op a b ->
      prependErrors (Conditions.comparison env at op a b) (Optional.binary env at rightAt op a (infer env a) b (infer env b))
    Conditional at condition yes no ->
      let test = guardValue env at condition [Expression yes] false
          a = expression (branchResult at test env condition true) context yes
          b = expression (branchResult at test env condition false) context no
          ty = if inferred context
               then combineFreshUnion env.defs [ { fresh: isFreshLiteral yes, ty: a.ty }, { fresh: isFreshLiteral no, ty: b.ty } ]
               else combineFreshUnion env.defs [ { fresh: isFreshLiteral yes, ty: a.ty }, { fresh: isFreshLiteral no, ty: b.ty } ]
      in { ty, errors: appendArr test.errors (appendArr a.errors b.errors) }
    Cast at value (TNamed _ "const" []) -> Assertion.constant env infer at value
    Cast at value rawTy ->
      let lookupLocal n = case Scope.findValue n env of
            Just b | b.fn > 0 && not (inferred b.ty) -> Just b.ty
            _ -> Nothing
          ty = if env.fn == 0 || Set.isEmpty env.cold.queries then rawTy else captureQueries lookupLocal rawTy
          targetErrors = if isTrivialValidType rawTy then [] else typeErrorsIn env env.defs rawTy
          invalidRef = case rawTy of
            TNamed pos _ _ -> A.any (\d -> d.at == pos && A.elem d.code [2314, 2315, 2707]) targetErrors
            _ -> false
          targetTy = if invalidRef then TAny else ty
          result = assertionValue env targetTy value
          unrelated = assertionMismatch env.defs at result.ty targetTy
          arrayExcess = case value, resolve env.defs targetTy of
            ArrayLit _ items, TArray elem | not (A.null unrelated) ->
              A.concatMap (\item -> case item of
                ObjectLit _ _ -> A.filter (\d -> d.code == 2353) (check env Assignment (first item) elem item).errors
                _ -> []) items
            ArrayLit _ items, TReadonlyArray elem | not (A.null unrelated) ->
              A.concatMap (\item -> case item of
                ObjectLit _ _ -> A.filter (\d -> d.code == 2353) (check env Assignment (first item) elem item).errors
                _ -> []) items
            _, _ -> []
          mismatchErrors = if A.null arrayExcess then unrelated else arrayExcess
      in { ty: targetTy, errors: appendArr result.errors (appendArr targetErrors mismatchErrors) }
    Satisfies at value ty -> prependErrors (if isTrivialValidType ty then [] else typeErrorsIn env env.defs ty) (check env Satisfaction at ty value)
    ObjectLit _ _ -> infer env expr
    ArrayLit _ _ -> infer env expr
    Arrow _ _ _ _ _ _ -> infer env expr

-- TS7 getFlowTypeOfReference: when a non-null assertion (`!`) would collapse
-- a non-never flow type (e.g. `undefined` from an initializer mutated in a
-- callback) to `never`, fall back to the operand's declared type before
-- stripping `null | undefined`.
nonNullType :: Context -> Expr -> Type -> Type
nonNullType env operand valTy =
  let stripped = Ops.unary env.defs "nonNull" valTy
  in case resolve env.defs stripped of
    TNever | not (sameType (resolve env.defs valTy) TNever) ->
      case operand of
        Identifier _ name | Just b <- Scope.findValue name env ->
          Ops.unary env.defs "nonNull" b.declared
        Member _ _ _ ->
          Ops.unary env.defs "nonNull" (infer (env { reads = [] }) operand).ty
        Index _ _ _ ->
          Ops.unary env.defs "nonNull" (infer (env { reads = [] }) operand).ty
        _ -> stripped
    _ -> stripped

isFreshLiteral :: Expr -> Boolean
isFreshLiteral = case _ of
  ObjectLit _ props -> A.all (\p -> case p.value of
    Spread _ inner -> isFreshSpread inner
    _ -> true) props
  ArrayLit _ _ -> true
  Binary _ _ "=" _ rhs -> isFreshLiteral rhs
  _ -> false
  where
  isFreshSpread = case _ of
    e@(ObjectLit _ _) -> isFreshLiteral e
    Conditional _ _ y n -> isFreshSpread y && isFreshSpread n
    Binary _ _ "&&" _ r -> isFreshSpread r
    Binary _ _ "||" l r -> isFreshSpread l && isFreshSpread r
    Binary _ _ "??" l r -> isFreshSpread l && isFreshSpread r
    Literal _ _ TNull -> true
    Literal _ _ TUndefined -> true
    Literal _ _ TBoolean -> true
    Identifier _ "undefined" -> true
    _ -> false

reduceLogicalUnion :: Definitions -> Type -> Type
reduceLogicalUnion defs ty = case ty of
  TUnion [a, b] ->
    let isEmptyOrLit t = case resolve defs t of
          TObject [] -> true
          TLiteral _ _ -> true
          TEnumMember _ _ _ _ -> true
          TNull -> true
          TUndefined -> true
          TNever -> true
          TBoolean -> true
          _ -> false
        hasAnyType d t
          | d >= 6 = false
          | otherwise = case t of
              TAny -> true
              TNamed _ _ args -> A.any (hasAnyType (d + 1) <<< _.ty) args
              TFunction _ ps r -> A.any (hasAnyType (d + 1) <<< _.ty) ps || hasAnyType (d + 1) r
              TArray el -> hasAnyType (d + 1) el
              TReadonlyArray el -> hasAnyType (d + 1) el
              _ -> false
        ab = not (isEmptyOrLit b) && assignable defs a b
        ba = not (isEmptyOrLit a) && assignable defs b a
    in if ab && ba then
         if hasAnyType 0 b && not (hasAnyType 0 a) then b else a
       else if ab then b
       else if ba then a
       else ty
  _ -> ty

projectedMethodTarget :: Definitions -> Type -> Boolean
projectedMethodTarget defs = go 0
  where
  go d t
    | d >= 8 = false
    | otherwise = case t of
        TUnion arms ->
          let nonNull = A.filter (not <<< Scope.nullish defs) arms
          in not (A.null nonNull) && A.all (go (d + 1)) nonNull
        TIndexed _ owner key -> case resolve defs key of
          TLiteral raw TString -> case fieldsOfMember defs (unquote raw) owner >>= readField (unquote raw) of
            Just f -> case f.kind of
              MethodKey -> true
              ComputedMethod _ -> true
              ClassProperty _ _ info -> info.method || info.bivariant
              _ -> go (d + 1) f.ty
            Nothing -> false
          _ -> false
        _ -> false

-- Apply TS7 fresh-literal union subtype reduction and normalized object-literal
-- union synthesis (adding synthetic optional `?: undefined` on fresh object arms
-- for properties present on peer object arms).
combineFreshUnion :: Definitions -> Array { fresh :: Boolean, ty :: Type } -> Type
combineFreshUnion defs items
  | A.length items <= 1 = union (map _.ty items)
  | otherwise =
      let hasAnyArray = A.any (\item -> case resolve defs item.ty of
            TArray el -> isAny (resolve defs el)
            _ -> false) items
          hasReadonlyAnyArray = A.any (\item -> case resolve defs item.ty of
            TReadonlyArray el -> isAny (resolve defs el)
            _ -> false) items
          subsumedByAnyArray item = case resolve defs item.ty of
            TArray el -> not (isAny (resolve defs el)) && (hasAnyArray || hasReadonlyAnyArray)
            TReadonlyArray el -> not (isAny (resolve defs el)) && hasReadonlyAnyArray
            TTuple info _ -> if info.readonly then hasReadonlyAnyArray else (hasAnyArray || hasReadonlyAnyArray)
            _ -> false
          hasRealArray = A.any (\item -> case resolve defs item.ty of
            TArray el | not (sameType (resolve defs el) TNever) -> true
            TReadonlyArray el | not (sameType (resolve defs el) TNever) -> true
            _ -> false) items
          dropEmptyArray item = subsumedByAnyArray item || (item.fresh && hasRealArray && case resolve defs item.ty of
            TArray el -> sameType (resolve defs el) TNever
            _ -> false)
          afterArr = A.filter (not <<< dropEmptyArray) items
          reduced = if A.null afterArr then items else afterArr
          covers fields target = case fieldsOf defs target of
            Just available | A.length available >= A.length fields
              , present <- fieldSet available (A.length fields)
              , A.all (hasField present) fields -> assignable defs (TObject fields) target
            _ -> false
          split0 = A.partition _.fresh reduced
          expandFresh v = case v.ty of
            TUnion parts | A.all (\p -> case p of
              TObject _ -> true
              _ -> false) parts -> map (\p -> { fresh: true, ty: p }) parts
            _ -> [v]
          freshItems = A.concatMap expandFresh split0.yes
          declaredAlts = A.concatMap (\v -> case resolve defs v.ty of
            TUnion ps -> ps
            _ -> [v.ty]) split0.no
          survivingFresh = A.filter (\v -> case v.ty of
            TObject fs -> not (A.any (covers fs) declaredAlts)
            _ -> true) freshItems
          remaining = split0.no <> survivingFresh
          isPlainObj ty = case resolve defs ty of
            TObject fs -> not (A.any (\f -> isCall f || isConstruct f) fs)
            TIntersection _ -> case fieldsOf defs ty of
              Just fs -> not (A.any (\f -> isCall f || isConstruct f) fs)
              Nothing -> false
            _ -> false
          hasFreshObj = A.any (\v -> case v.ty of
            TObject _ -> true
            _ -> false) survivingFresh
          sameShapeKeys a b = case a, b of
            _, TAny -> true
            TAny, _ -> true
            TObject fs, TObject gs ->
              let fn = A.filter (\f -> isNamed f && isPublic f) fs
                  gn = A.filter (\f -> isNamed f && isPublic f) gs
              in A.length fn == A.length gn && A.all (\f -> case fieldNamed f.name gn of
                   Just g -> sameShapeKeys f.ty g.ty
                   Nothing -> false) fn
            TArray x, TArray y -> sameShapeKeys x y
            TReadonlyArray x, TReadonlyArray y -> sameShapeKeys x y
            TUnion as, _ -> A.all (\x -> sameShapeKeys x b) as
            _, TUnion bs -> A.any (sameShapeKeys a) bs
            TObject _, _ -> false
            _, TObject _ -> false
            _, _ -> true
          bctCollapse ty = case ty of
            TUnion arms | A.length arms >= 2 && A.length arms <= 16 ->
              let dominates sup = A.all (\x -> sameType x sup || (sameShapeKeys x sup && assignable defs x sup)) arms
              in case A.filter dominates arms of
                   [one] -> one
                   _ -> ty
            _ -> ty
      in if A.length remaining <= 1 then union (map _.ty remaining)
         else if hasFreshObj && A.all (isPlainObj <<< _.ty) remaining then
           if A.null split0.no then
             let shapes = A.mapMaybe (\v -> case v.ty of
                   TObject fs -> Just fs
                   _ -> Nothing) survivingFresh
             in if A.length shapes == A.length survivingFresh && A.length shapes > 1
                then bctCollapse (Collection.objects shapes)
                else bctCollapse (union (map _.ty remaining))
           else
             let allNamed = A.concatMap (\v -> case fieldsOf defs v.ty of
                   Just fs -> A.filter (\f -> isNamed f && isPublic f && not (privateField f)) fs
                   Nothing -> []) remaining
                 peerKeys = A.nubByEq (\a b -> a.name == b.name) allNamed
                 padFresh v = case v.ty of
                   TObject fs ->
                     let present = fieldSet fs (A.length peerKeys)
                         missing = A.mapMaybe (\k ->
                           if hasField present k then Nothing
                           else Just { at: -1, name: k.name, numeric: k.numeric, kind: NamedKey, optional: true, ty: TUndefined }) peerKeys
                     in if A.null missing then v.ty else TObject (fs <> missing)
                   other -> other
             in bctCollapse (union (map _.ty split0.no <> map padFresh survivingFresh))
         else union (map _.ty remaining)
