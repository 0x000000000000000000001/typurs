module Typurs.Check.Scope where

import Prelude
import Data.Array as A
import Data.Set as Set
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Traversable (traverse)
import Data.FunctorWithIndex (mapWithIndex)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Typurs.Check.Implicit as Implicit
import Typurs.Check.Async as Async
import Typurs.Check.Bindings (functionScoped, mergedFieldErrors, mergeParameters, valueConflict, variableTypeErrors)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Complexity as Complexity
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.Check.Standard as Standard
import Typurs.ExportSuggestion as Suggestion
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Overloads as Overloads
import Typurs.Check.Recursion (Cycle)
import Typurs.Check.Qualified as Qualified
import Typurs.Check.Relation (assignable, fieldsOf)
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Parser.Enum (parseNumber)
import Typurs.Pattern (bindings)
import Typurs.References (referencedNames)
import Typurs.NamespaceValues as Values
import Typurs.NamespaceMembers (isEnumStorage)
import Typurs.Syntax (LiteralOrigin(..), Field, NamespaceAlias, ClassDecl, Diagnostic, Param, TypeParam, Expr(..), Stmt(..), Type(..), FieldKind(..), typeParam)

data ArrayState = Ordinary | Growing Int (Map.Map String Type) | Replaced | Incomplete

type Binding =
  { at :: Int
  , ty :: Type
  , storage :: String
  , level :: Int
  , fn :: Int
  , explicit :: Boolean
  , origin :: LiteralOrigin
  , arrayState :: ArrayState
  , assigned :: Boolean
  , declared :: Type
  , repeated :: Array Int
  }

-- Each column is a direct binding of a destructured discriminated
-- union. The same index in each column denotes the same constituent.
type Column = { at :: Int, name :: String, types :: Array Type }
type Correlations = Map.Map String { tag :: Column, siblings :: Array Column }
type ValueSeed =
  { values :: Map.Map String Binding
  , queryValues :: Map.Map String Binding
  }

type Globals = { kinds :: Map.Map String String, correlations :: Correlations, seed :: Maybe ValueSeed }

hasQueryNode :: Type -> Boolean
hasQueryNode = case _ of
  TQuery _ _ _ -> true
  TInstantiation t args -> hasQueryNode t || A.any (hasQueryNode <<< _.ty) args
  TNamed _ _ args -> A.any (hasQueryNode <<< _.ty) args
  TConditional _ c b y n -> hasQueryNode c || hasQueryNode b || hasQueryNode y || hasQueryNode n
  TInference _ _ b -> hasQueryNode b
  TMapped m -> hasQueryNode m.keys || hasQueryNode m.rename || hasQueryNode m.value
  TTemplate _ ps -> A.any (hasQueryNode <<< _.ty) ps
  TSlot _ _ _ _ t -> hasQueryNode t
  TTuple _ xs -> A.any hasQueryNode xs
  TReadonlyArray t -> hasQueryNode t
  TArray t -> hasQueryNode t
  TPredicate _ _ _ _ t -> hasQueryNode t
  TKeyOf t -> hasQueryNode t
  TIndexed _ t k -> hasQueryNode t || hasQueryNode k
  TUnion ts -> A.any hasQueryNode ts
  TIntersection ts -> A.any hasQueryNode ts
  TObject fs -> A.any (hasQueryNode <<< _.ty) fs
  TFunction ns ps r -> A.any (\p -> hasQueryNode p.constraint || hasQueryNode p.defaultType) ns || A.any (hasQueryNode <<< _.ty) ps || hasQueryNode r
  _ -> false

makeValueSeed :: forall r. Map.Map String String -> Array { name :: String, ty :: Type, origin :: LiteralOrigin, typeOnly :: Boolean | r } -> ValueSeed
makeValueSeed kinds vals =
  let step acc b
        | b.typeOnly = acc
        | otherwise =
            let mk storage lvl ty =
                  { at: 0, ty, declared: ty, repeated: [], storage, explicit: true, origin: b.origin, arrayState: Ordinary, assigned: true, level: lvl, fn: 0 }
                base = case Map.lookup b.name kinds of
                  Just kind -> mk kind (-1) b.ty
                  Nothing -> mk "import" 0 b.ty
                vals' = Map.insert b.name base acc.values
                qDiff = case b.ty of
                  TFunction _ _ _ | hasQueryNode b.ty ->
                    let closed = captureQueries (const Nothing) b.ty
                    in Just (base { ty = closed, declared = closed })
                  _ -> Nothing
            in case qDiff of
                 Nothing -> { values: vals', qUpdates: acc.qUpdates }
                 Just qb -> { values: vals', qUpdates: A.snoc acc.qUpdates (Tuple b.name qb) }
      res = foldl step { values: Map.empty, qUpdates: [] } vals
      queryValues = if A.null res.qUpdates then res.values
                    else foldl (\m (Tuple k v) -> Map.insert k v m) res.values res.qUpdates
  in { values: res.values, queryValues }

-- Guarded reads belong to a declaration and a property path. A literal
-- index denotes the same property as a dotted read. A stable variable
-- index is identified by its own declaration, not just its type.
data AccessPath = Root String Int | Fixed AccessPath String | Dynamic AccessPath String Int
  | Discriminant AccessPath Int

derive instance eqAccessPath :: Eq AccessPath

type ReadGuard = { path :: AccessPath, ty :: Type }

type CheckFlags =
  { noUncheckedIndexedAccess :: Boolean
  , useUnknownInCatchVariables :: Boolean
  , useDefineForClassFields :: Boolean
  }

defaultFlags :: CheckFlags
defaultFlags =
  { noUncheckedIndexedAccess: false
  , useUnknownInCatchVariables: true
  , useDefineForClassFields: true
  }

type ColdContext =
  { queries :: Set.Set String
  , implicit :: Map.Map String { at :: Int, initialized :: Boolean }
  , classBases :: Map.Map Int (Array Int)
  , lastWrites :: Map.Map Int Int
  , correlations :: Correlations
  , globalCorrelations :: Correlations
  , neverAssigned :: Set.Set Int
  , fnLevel :: Int
  , loop :: Int
  , switchDepth :: Int
  , labels :: Map.Map String { fn :: Int, iteration :: Boolean }
  , noUncheckedIndexedAccess :: Boolean
  , useUnknownInCatchVariables :: Boolean
  , useDefineForClassFields :: Boolean
  , superCall :: Type
  , unreachableFn :: Int
  , propertyFn :: Int
  , className :: String
  , enclosingClasses :: Array { name :: String, at :: Int }
  , forInVars :: Set.Set String
  , expandoOwners :: Set.Set String
  , evolvingOwners :: Set.Set String
  , sameFlowFns :: Set.Set Int
  , initializingSet :: Set.Set Int
  , protectedOwners :: Array String
  , constructorFn :: Int
  , privateNames :: Array Shape.PrivateName
  , async :: Boolean
  , inferOnly :: Boolean
  , generator :: Maybe { explicit :: Boolean, types :: Iterators.Channels }
  , cycle :: Maybe Cycle
  , returnHint :: Type
  , result :: Type
  }

type Context =
  { defs :: Definitions
  , values :: Map.Map String Binding
  , dirtyValues :: Maybe (Set.Set String)
  , reads :: Array ReadGuard
  , narrowed :: Set.Set String
  , level :: Int
  , fn :: Int
  , initializing :: Int
  , cold :: ColdContext
  }

asserted :: Expr -> Boolean
-- An explicitly asserted singleton has a non-widening literal type,
-- including in a mutable variable, object property or array element.
asserted (Cast _ _ (TLiteral _ _)) = true
asserted (Cast _ _ (TNamed _ "const" [])) = true
asserted _ = false

-- A namespace import retains the declaration of each exported member.
literalOrigin :: Context -> Expr -> Maybe LiteralOrigin
literalOrigin env = go
  where
  go (Identifier _ name) = map _.origin (Map.lookup name env.values)
  go (Member _ owner name) = field owner name
  go (Index _ owner (Literal _ raw TString)) = field owner (unquote raw)
  go _ = Nothing
  field owner name = case go owner of
    Just (NamespaceLiterals members) -> Map.lookup name members
    _ -> Nothing

fixedArgument :: Context -> Expr -> Boolean
fixedArgument env = go
  where
  literalType (TLiteral _ _) = true
  literalType (TUnion ts) = not (A.null ts) && A.all literalType ts
  literalType _ = false
  nonFalsyLit = case _ of
    TLiteral raw TString -> unquote raw /= ""
    TLiteral raw TNumber -> raw /= "0" && raw /= "NaN"
    TLiteral raw TBoolean -> raw == "true"
    _ -> false
  alwaysTruthy (Identifier _ name) = case Map.lookup name env.values of
    Just b -> nonFalsyLit b.ty
    _ -> false
  alwaysTruthy (Binary _ _ "||" a _) = alwaysTruthy a
  alwaysTruthy _ = false
  go (Identifier _ name) = case Map.lookup name env.values of
    Just { declared, origin: FixedLiteral } | literalType declared -> true
    Just { ty, origin: FixedLiteral } | literalType ty -> true
    _ -> false
  go (Binary _ _ "||" lhs rhs) = go lhs && (go rhs || alwaysTruthy lhs)
  go expr = asserted expr

type Typed = { ty :: Type, errors :: Array Diagnostic }

ok :: Type -> Typed
ok ty = { ty, errors: [] }

invalid :: Diagnostic -> Typed
invalid problem = { ty: TAny, errors: [problem] }

emptyCold :: ColdContext
emptyCold =
  { queries: Set.empty
  , implicit: Map.empty
  , classBases: Map.empty
  , lastWrites: Map.empty
  , correlations: Map.empty
  , globalCorrelations: Map.empty
  , neverAssigned: Set.empty
  , fnLevel: 0
  , loop: -1
  , switchDepth: -1
  , labels: Map.empty
  , noUncheckedIndexedAccess: false
  , useUnknownInCatchVariables: true
  , useDefineForClassFields: true
  , superCall: TInfer
  , unreachableFn: -1
  , propertyFn: -1
  , className: ""
  , enclosingClasses: []
  , forInVars: Set.empty
  , expandoOwners: Set.empty
  , evolvingOwners: Set.empty
  , sameFlowFns: Set.empty
  , initializingSet: Set.empty
  , protectedOwners: []
  , constructorFn: -1
  , privateNames: []
  , async: false
  , inferOnly: false
  , generator: Nothing
  , cycle: Nothing
  , returnHint: TInfer
  , result: TInfer
  }

empty :: Context
empty =
  { defs: Map.empty
  , values: Map.empty
  , dirtyValues: Nothing
  , reads: []
  , narrowed: Set.empty
  , level: 0
  , fn: 0
  , initializing: -1
  , cold: emptyCold
  }

put :: Context -> String -> Binding -> Context
put env name binding =
  -- Anonymous declarations and expressions have a synthetic "default"
  -- binding for module consumers, never a local value for type queries.
  let defs = if Set.member name env.cold.queries && name /= "default" then
               let ty = AliasBody [] binding.ty binding.at binding.level false
                   scope = Map.insert (queryKey name) ty env.defs
               in if binding.storage == "umd" then Map.insert ("@umd#" <> name) ty scope else scope
             else env.defs
      cold = case binding.arrayState of
        Ordinary -> env.cold
        _ -> if Set.member name env.cold.evolvingOwners then env.cold
             else env.cold { evolvingOwners = Set.insert name env.cold.evolvingOwners }
      dirtyValues = case env.dirtyValues of
        Nothing -> Nothing
        Just s -> Just (Set.insert name s)
  in env { values = Map.insert name binding env.values, dirtyValues = dirtyValues, defs = defs, cold = cold }

bind :: Context -> Int -> String -> String -> Type -> Boolean -> Context
bind = declareBinding true FixedLiteral

declareBinding :: Boolean -> LiteralOrigin -> Context -> Int -> String -> String -> Type -> Boolean -> Context
declareBinding explicit origin env at storage name ty assigned =
  let local = env.fn > 0 && explicit && (storage == "const" || storage == "let" || storage == "function")
      lookup n = case Map.lookup n env.values of
        Just b | local && b.fn > 0 && not (inferred b.declared) -> Just b.declared
        _ -> Nothing
      -- A member signature introduces a static function scope.
      -- Plain property annotations retain the surrounding flow facts.
      closeMember f = case f.ty of
        TFunction _ _ _ -> f { ty = captureQueries lookup f.ty }
        _ -> f
      closed = if Set.isEmpty env.cold.queries then ty else case ty of
        TFunction _ _ _ -> captureQueries lookup ty
        TObject fs | local -> TObject (map closeMember fs)
        _ -> ty
  in put env name { at, ty: closed, declared: closed, repeated: [], storage, explicit, origin, arrayState: Ordinary, assigned, level: env.level, fn: env.fn }

-- Ordinary type validation only needs the type namespace. On an
-- unresolved name, also check lexical values for a missing typeof.
-- Keep these hints out of successful checks and exported types.
checkNames :: Context -> Definitions -> (Definitions -> Array Diagnostic) -> Array Diagnostic
checkNames env defs validate =
  let errors = validate defs
      add name scope b = Map.insert ("@aliasValue#" <> name) (AliasBody [] b.ty b.at b.level false) scope
  in if A.any (\d -> d.code == 2304 || d.code == 2552) errors then validate (foldlWithIndex add defs env.values)
     else errors

-- A type query forces its binding's annotation. A standalone call
-- also needs its explicit return type to decide whether control flow
-- continues. A later alias that queries that flow closes the cycle.
-- Object members and nested function results are evaluated lazily.
queryCycle :: Context -> Int -> Maybe String -> Type -> Array Diagnostic
queryCycle env at root ty = case walk false [] ty of
  Nothing -> []
  Just aliases -> case root of
    Nothing -> aliases
    Just name -> A.cons (diagnostic at 2502 ("'" <> name <> "' is referenced directly or indirectly in its own type annotation.")) aliases
  where
  follow path key alias = case Map.lookup key env.defs of
    Just (AliasBody [] body site level false)
      | level == env.level && not (A.elem key path) && A.length path < 64 ->
        case walk alias (A.cons key path) body of
          Just issues | alias -> Just (A.cons (diagnostic site 2456 ("Type alias '" <> key <> "' circularly references itself.")) issues)
          other -> other
    _ -> Nothing
  -- Within an alias, class and interface type arguments (including
  -- arrays and tuples) are deferred. Instantiating another alias
  -- still demands its arguments. Ordinary variable annotations demand
  -- all these arguments before assigning the variable its type.
  lazyArguments key = case Map.lookup key env.defs of
    Just (AliasBody _ _ _ _ false) -> case Map.lookup key env.values of
      Just b -> b.storage == "class" || b.storage == "ambient-class"
      _ -> false
    _ -> true
  walk deferred path t = case t of
    TQuery _ key _ -> case root of
      Just name | name == key -> Just []
      Just _ -> follow path (queryKey key) false
      Nothing | Just owner <- A.head path, Just (AliasBody _ _ site _ _) <- Map.lookup owner env.defs
        , site > at && Map.member key env.values -> Just []
      _ -> Nothing
    TNamed _ key [] -> follow path key true
    TNamed _ key _ | deferred && lazyArguments key -> Nothing
    TNamed _ _ args -> A.findMap (walk deferred path <<< _.ty) args
    TArray _ | deferred -> Nothing
    TReadonlyArray _ | deferred -> Nothing
    TTuple _ _ | deferred -> Nothing
    TArray item -> walk deferred path item
    TReadonlyArray item -> walk deferred path item
    TTuple _ slots -> A.findMap (walk deferred path) slots
    TSlot _ _ _ _ item -> walk deferred path item
    TUnion ts -> A.findMap (walk deferred path) ts
    TIntersection ts -> A.findMap (walk deferred path) ts
    TIndexed _ owner key -> A.findMap (walk deferred path) [owner, key]
    TKeyOf item -> walk deferred path item
    TConditional _ source bound _ _ -> A.findMap (walk deferred path) [source, bound]
    TPredicate _ _ _ _ target -> walk deferred path target
    _ -> Nothing

annotationCycle :: Context -> Int -> String -> Type -> Array Diagnostic
annotationCycle env at name ty
  | not (Set.member name env.cold.queries) = []
  | Just bound <- Map.lookup name env.values, bound.at /= at = []
  | otherwise = queryCycle env at (Just name) ty

-- Inspect the original annotations after hoisting, before a type query
-- captures its flow type and no longer names its source.
queryIssues :: Context -> Array Stmt -> Array Diagnostic
queryIssues env statements
  | Set.isEmpty env.cold.queries = []
  | otherwise =
    let result at (TFunction [] _ ty) = queryCycle env at Nothing ty
        result at (TObject fields) | [signature] <- A.filter isCall fields = result at signature.ty
        result _ _ = []
        inspect (Var at _ name ty _) = annotationCycle env at name ty
        inspect (Expression (Call _ (Identifier at name) _ _))
          | Just b <- Map.lookup name env.values, b.level == env.level && b.explicit =
              result at (resolve env.defs b.declared)
        inspect _ = []
    in A.nubByEq (\a b -> a.at == b.at && a.code == b.code) (A.concatMap inspect statements)

-- Remember the small subset of values with flow facts. Entering a
-- closure or crossing a loop edge can invalidate these facts.
refined :: Context -> String -> Binding -> Context
refined env name b = put (env { narrowed = Set.insert name env.narrowed }) name b

restoreDeclared :: Context -> String -> Context
restoreDeclared env name = case Map.lookup name env.values of
  Just b | Set.member name env.narrowed ->
    put (env { narrowed = Set.delete name env.narrowed }) name
      (b { ty = b.declared, assigned = b.assigned && not (Set.member b.at env.cold.neverAssigned) })
  _ -> env

-- An assignment can select union constituents. Keep the declared
-- alternatives to preserve readonly fields, widening and aliases.
assignedType :: Definitions -> Type -> Typed -> Type
assignedType defs declared checked
  | not (A.null checked.errors) || isAny checked.ty = declared
  -- Preserve the alias when a union explicitly includes it. Expanding
  -- that alias here can recheck every member against the same large union.
  | TUnion ts <- declared, TNamed _ name [] <- checked.ty, A.any (case _ of
      TNamed _ key [] -> name == key
      _ -> false) ts = checked.ty
  | otherwise = case resolve defs declared of
      TUnion _ | Complexity.Included narrowed <- Complexity.compareIntersection defs checked.ty declared -> narrowed
      TUnion ts ->
        -- For a union source retain each declared arm that accepts at
        -- least one possible source. Comparing the entire union against
        -- each arm can discard all but undefined for an any projection.
        -- Flatten nested transparent union aliases (e.g. `RequestInfo | URL`)
        -- so assigning a constituent like `string` narrows to `string`.
        let flatten d t
              | d >= 8 = [t]
              | otherwise = case resolve defs t of
                  TUnion inner -> A.concatMap (flatten (d + 1)) inner
                  _ -> [t]
            arms = A.concatMap (flatten 0) ts
            source = resolve defs checked.ty
            possible t = case source of
              TUnion choices -> A.any (flip (assignable defs) t) choices
              _ -> assignable defs checked.ty t
            matches = A.filter possible arms
        in case source, matches of
          TNever, _ -> TNever
          _, [] -> declared
          TLiteral _ TBoolean, [TBoolean] -> checked.ty
          _, _ | A.length matches == A.length arms -> declared
          _, _ ->
            let result = union matches
            in if assignable defs checked.ty result then result else declared
      _ -> declared

initialize :: Context -> Int -> String -> Type -> Typed -> Context
initialize env at name annotation checked =
  let apply _ = case Map.lookup name env.values of
        Just b | b.at == at -> refined env name (b { ty = assignedType env.defs b.declared checked })
        _ -> env
      -- A const assignment through a widened key can still initialize a
      -- field. Preserve its initializer without narrowing ordinary reads.
      wide = case _ of
        TSymbol -> true
        TString -> true
        TNumber -> true
        TUnknown -> true
        _ -> false
      keyType = case checked.ty of
        TUnique _ _ -> true
        TLiteral _ TString -> true
        TLiteral _ TNumber -> true
        _ -> false
  in case annotation of
    TQuery _ key _ | key /= name, TUnique _ _ <- checked.ty, A.null checked.errors
                   , Just b <- Map.lookup name env.values, b.at == at
                   , TUnique _ _ <- resolve env.defs annotation ->
      put env name (b { ty = checked.ty, declared = checked.ty })
    _ | keyType, Just b <- Map.lookup name env.values, b.at == at && b.storage == "const"
      , wide b.declared, A.null checked.errors -> put env name (b { origin = WidenedKey checked.ty })
    -- A mutable nullish initializer can later evolve to another type.
    -- Retain the nullish flow fact until that assignment, while leaving
    -- the declared type open for subsequent writes and closures.
    TInfer | A.null checked.errors, Just b <- Map.lookup name env.values
           , b.at == at && (b.storage == "var" || b.storage == "let")
           , TAny <- b.declared -> case checked.ty of
      TNull -> refined env name (b { ty = TNull })
      TUndefined -> refined env name (b { ty = TUndefined })
      _ -> env
    TUnion _ -> apply unit
    -- A local query annotation captures its source at the declaration.
    -- Later writes to the source cannot change the type of the copy.
    TQuery _ key _ | env.fn > 0 && key /= name
                   , Just b <- Map.lookup name env.values, b.at == at
                   , Just source <- Map.lookup key env.values
                   , not (inferred source.ty), A.null checked.errors ->
      let shape = case Map.lookup (queryKey key) env.defs of
            Just (AliasBody _ t site _ _) | source.at == site -> t
            _ -> source.ty
          snapshot = captureQueries (const (Just shape)) annotation
      in put env name (b { ty = snapshot, declared = snapshot })
    _ | not (inferred annotation), TUnion _ <- resolve env.defs annotation -> apply unit
    _ -> env

-- Function declarations are hoisted. A function expression instead
-- observes the narrowing at its creation point when no later write
-- can invalidate that fact before it runs.
closureScope :: Context -> Int -> Context
closureScope env at =
  let restore ctx name = if at < 0 || later name then restoreDeclared ctx name else ctx
      -- Function-scoped var is never a stable lexical capture. Track
      -- other writes by declaration position, not just spelling.
      later name = case Map.lookup name env.values of
        Just b | b.storage == "var" -> true
               | Just write <- Map.lookup b.at env.cold.lastWrites -> write >= at
        _ -> false
      restored = if Set.isEmpty env.narrowed then env else foldl restore env env.narrowed
      -- A let without an initializer or any writes stays undefined.
      -- Otherwise, crossing a flow boundary can lose the variable's
      -- inferred type. Mark that binding only, including for typeof.
      capture name defs source = case Map.lookup name env.values of
        Just b | source.at == b.at
          , b.storage == "var" || source.initialized || Map.member b.at env.cold.lastWrites
          , at < 0 || later name || not b.assigned ->
            Map.insert ("@implicit#" <> name) (AliasBody [] (TNamed b.at "any" []) b.at b.level false) defs
        _ -> defs
      scope = if A.null restored.reads then restored else restored { reads = [] }
  in if Map.isEmpty env.cold.implicit then scope else
       scope { defs = foldlWithIndex capture scope.defs env.cold.implicit }

-- The constructor originates at the class name, even when the class is
-- reached through a namespace. A forwarded alias need not be local.
classSite :: Type -> Int
classSite (TObject fields) = case A.find isClassKey fields of
  Just field -> field.at
  Nothing -> 0
classSite _ = 0

-- Only a declaration in the current source can precede its own use.
-- Check the namespace field's declaration site as well as its constructor
-- to exclude imported aliases, ambient members and ordinary properties.
namespaceClass :: Context -> Int -> Expr -> Field -> Array Diagnostic
namespaceClass env at obj field =
  if field.at > at && env.fn == 0 && classSite field.ty == field.at && local obj then
    -- Instance fields run when constructed. Static fields and blocks
    -- evaluate immediately, while the class itself is being initialized.
    case Map.lookup "this" env.values of
      Just { ty: TObject _ } | env.cold.className /= "" ->
        [diagnostic at 2729 ("Property '" <> field.name <> "' is used before its initialization.")]
      _ | env.cold.className /= "" -> []
      _ -> [diagnostic at 2449 ("Class '" <> field.name <> "' used before its declaration.")]
  else if env.fn == 0 && env.cold.className /= "" then
    case Map.lookup "this" env.values of
      Just { ty: TObject _ } -> case obj, field.kind of
        Identifier _ root, ClassProperty _ _ info
          | info.isStatic && (not info.method || info.accessor)
          , Just b <- Map.lookup root env.values, b.storage == "class" && b.at > at ->
            [diagnostic at 2729 ("Property '" <> field.name <> "' is used before its initialization.")]
        Identifier _ root, _
          | Just b <- Map.lookup root env.values
          , (b.at > at && (b.storage == "enum" || b.storage == "const" || b.storage == "let"))
            || (b.storage == "namespace" && field.at > at) ->
            [diagnostic at 2729 ("Property '" <> field.name <> "' is used before its initialization.")]
        _, _ -> []
      _ -> []
  else []
  where
  local = case _ of
    Member _ base _ -> local base
    Index _ base (Literal _ _ _) -> local base
    Identifier _ root | Just b <- Map.lookup root env.values ->
      b.storage == "namespace" || b.at > 0 && (b.storage == "class" || b.storage == "function")
    _ -> false

-- Heritage is a value expression. A dotted name walks the actual static
-- properties of its root, including constructors from namespace imports.
parentReference :: Context -> Boolean -> Int -> String -> Maybe Typed
parentReference env ambient at name = lookupParent true env ambient at name

-- A preliminary class binding needs the same inheritance and failure
-- paths as the diagnostic pass. It never uses a spelling suggestion.
lookupParent :: Boolean -> Context -> Boolean -> Int -> String -> Maybe Typed
lookupParent suggest env ambient at name = case A.uncons (split (Pattern ".") name) of
  Just {head, tail} | not (A.null tail) ->
    let root = parent head
        table = Map.insert (queryKey head) (AliasBody [] root.ty at env.level false) env.defs
        read = qualifiedValue false table (resolve env.defs) at head
        checked
          | A.null root.errors = read tail
          | A.all (\issue -> issue.code == 2686) root.errors =
              let member = read tail
              in member { errors = root.errors <> member.errors }
          | otherwise = root
        pos = at + 2 * A.length tail
    in Just (case checked.ty of
      ty | classSite ty > pos, env.fn == 0, Just {init, last} <- A.unsnoc tail
         , TObject fs <- resolve env.defs (read init).ty, Just field <- fieldNamed last fs ->
           checked { errors = namespaceClass env pos (Identifier at head) field <> checked.errors }
      _ -> checked)
  _ | Map.member name env.values || Map.member (queryKey name) env.defs || Map.member ("@namespace#" <> name) env.defs -> Just (parent name)
  _ -> Nothing
  where
  parent key
    | ambient && not (Map.member key env.values), Just (AliasBody _ ty _ _ _) <- Map.lookup (queryKey key) env.defs = ok ty
    | otherwise = lookupValue suggest env at key

parentValue :: Context -> ClassDecl -> Type
parentValue env cls = case cls.parent of
  TNamed at name _ -> case lookupParent false env cls.ambient at name of
    -- Keep an unresolved name distinct from a resolved value of
    -- type any. Only the latter opens the subclass to unknown keys.
    Just binding | not (A.null binding.errors), TAny <- binding.ty -> TInfer
    Just binding -> Shape.baseConstructor env.defs cls binding.ty
    Nothing -> case Library.parent name of
      Just value -> value
      Nothing -> TInfer
  _ -> TInfer

defineClass :: Context -> ClassDecl -> Boolean -> Context
defineClass = defineClassWith false

type ClassBase =
  { base :: Type
  , isMixin :: Boolean
  , baseParent :: Type
  , inherited :: Array Field
  , parentSites :: Array Int
  , bpOrigin :: String
  }

unwrapBaseName :: Definitions -> Int -> String -> String
unwrapBaseName defs d n
  | d >= 8 = n
  | otherwise = case Map.lookup n defs of
      Just (AliasBody ps (TNamed at tgt args) _ _ false)
        | at /= -2 && A.length ps == A.length args
        , A.all identity (A.zipWith (\p a -> case a.ty of
            TNamed _ an [] -> p.name == an
            _ -> false) ps args) -> unwrapBaseName defs (d + 1) tgt
      _ -> n

prepareClassBase :: Context -> ClassDecl -> ClassBase
prepareClassBase env cls =
  let base = parentValue env cls
      isMixin = case cls.parent of
        TNamed _ parent [] | Just b <- Map.lookup parent env.values, TNamed _ _ _ <- b.ty
          , TNamed _ parameter [] <- resolve env.defs b.ty, Just (Parameter _) <- Map.lookup parameter env.defs
          , Just signature <- Shape.constructSignature base, Shape.mixinSignature env.defs signature -> true
        _ -> false
      baseParent = Shape.baseType cls base
      inherited = case base of
        TAny -> Shape.dynamicFields
        _ -> fromMaybe [] (fieldsOf env.defs baseParent)
      parentSites = case baseParent of
        TIntersection parts -> A.mapMaybe (classReference env) parts
        other -> A.fromFoldable (classReference env other)
      bpOrigin = case baseParent of
        TNamed _ bpName _ -> unwrapBaseName env.defs 0 bpName
        _ -> ""
  in { base, isMixin, baseParent, inherited, parentSites, bpOrigin }

defineClassWithBase :: ClassBase -> Context -> ClassDecl -> Boolean -> Context
defineClassWithBase cb env cls assigned =
  let inst = Shape.instanceTypeWithInherited env.defs cls cb.baseParent cb.inherited
      ty = inst.ty
      own = Shape.classValue cls cb.base
      value = case Map.lookup cls.name env.values of
        Just prior | prior.level == env.level -> case prior.storage, prior.ty of
          "function", _ | cls.ambient -> Values.merge prior.ty constructor
          "ambient-fn", _ | cls.ambient -> Values.merge prior.ty constructor
          s, TObject fields | s == "ambient-class" || s == "class" || s == "namespace" ->
            let ctorFields = case constructor of
                  TObject cfs -> cfs
                  _ -> []
                extra f = isCall f || (isNamed f && not (A.any (sameField f) ctorFields) && case f.kind of
                  ClassProperty _ _ _ -> false
                  _ -> true)
                kept = A.filter extra fields
            in if A.null kept then constructor else Values.merge (TObject kept) constructor
          _, _ -> constructor
        _ -> constructor
      constructor = case cls.parent of
        TNamed _ parent [] | cb.isMixin, Just b <- Map.lookup parent env.values ->
            TIntersection [substitute (Map.singleton cls.name ty) own, b.ty]
        _ -> own
      priorIface = case Map.lookup cls.name env.defs of
        Just (AliasBody names old first level true) | level == env.level -> Just { names, old, first }
        _ -> Nothing
      entry = case priorIface of
        Just p ->
          let merged = mergeParameters env.defs p.names cls.params
              members = if assigned && not cls.ambient then mergeClassMembers ty p.old else mergeClassMembers p.old ty
          in AliasBody merged.params members p.first env.level true
        Nothing -> AliasBody cls.params ty cls.at env.level false
      defs0 = Map.insert cls.name entry env.defs
      defs1 = if cls.name == "" then defs0 else Map.insert ("@class#" <> cls.name) StaticParameter defs0
      bodyObjectFields = case _ of
        TObject fs -> Just fs
        TIntersection parts -> case A.head parts of
          Just (TObject fs) -> Just fs
          _ -> Nothing
        _ -> Nothing
      baseEntry = case entry, ty, cb.baseParent of
        AliasBody _ entryBody _ _ _, TObject _, TNamed _ bpName bpArgs
          | not (isAny cb.base), Just subFields <- bodyObjectFields entryBody ->
            let ifaceExtra = case priorIface of
                  Nothing -> []
                  Just p ->
                    let flat (TIntersection ts) = A.concatMap flat ts
                        flat t = [t]
                        partFields = case _ of
                          TObject fs -> Just fs
                          TNamed _ n _ | unwrapBaseName env.defs 0 n == cb.bpOrigin -> Just []
                          other -> fieldsOf env.defs other
                    in case traverse partFields (flat p.old) of
                      Just fss -> A.concat fss
                      Nothing -> [{ at: -1, numeric: false, kind: IndexKey false TString, name: "", optional: false, ty: TAny }]
                ownRaw = if A.null ifaceExtra then inst.own else inst.own <> ifaceExtra
                ownKeys = traverse (\f -> map (\k -> { f, k }) (plainBaseFieldKey f)) ownRaw
            in case Map.lookup cb.bpOrigin env.defs, ownKeys of
              Just (AliasBody _ bpBody _ _ _), Just keyed | Just bfs <- bodyObjectFields bpBody ->
                let bSet = fieldSet bfs (A.length keyed)
                    mkMarker item = { at: -1, numeric: false, kind: NamedKey, name: item.k, optional: hasField bSet item.f, ty: TVoid }
                in TIntersection [TNamed (A.length subFields) bpName bpArgs, TSlot { at: A.length bfs, start: 0 } "" false false TVoid, TObject (map mkMarker keyed)]
              _, _ -> cb.baseParent
        _, _, _ -> cb.baseParent
      baseParams = case entry of
        AliasBody ps _ _ _ _ -> ps
        _ -> cls.params
      defs = if cls.name == "" || inferred cb.baseParent then defs1
             else Map.insert ("@base#" <> cls.name) (AliasBody baseParams baseEntry cls.at env.level false) defs1
      nextEnv = if A.null cb.parentSites then env { defs = defs }
                else env { defs = defs, cold = env.cold { classBases = Map.insert cls.at cb.parentSites env.cold.classBases } }
  in bind nextEnv cls.at (if cls.ambient then "ambient-class" else "class") cls.name value assigned

defineClassLazy :: Context -> ClassDecl -> Context
defineClassLazy env cls =
  let base = parentValue env cls
      isMixin = case cls.parent of
        TNamed _ parent [] | Just b <- Map.lookup parent env.values, TNamed _ _ _ <- b.ty
          , TNamed _ parameter [] <- resolve env.defs b.ty, Just (Parameter _) <- Map.lookup parameter env.defs
          , Just signature <- Shape.constructSignature base, Shape.mixinSignature env.defs signature -> true
        _ -> false
      baseParent = Shape.baseType cls base
  in if isMixin || isAny base || inferred baseParent then defineClassWith false env cls false
     else
       let ownRaw = (Shape.membersWithOwn cls false []).own
           named f = case f.kind of
             ComputedKey _ (TQuery _ _ _) -> true
             _ -> false
           ownFields = if A.any named ownRaw then map (resolveField (resolve env.defs)) ownRaw else ownRaw
           ty = TIntersection [TObject ownFields, baseParent]
           own = Shape.classValue cls base
           value = case Map.lookup cls.name env.values of
             Just prior | prior.level == env.level -> case prior.storage, prior.ty of
               s, TObject fields | s == "ambient-class" || s == "class" || s == "namespace" ->
                 let ctorFields = case own of
                       TObject cfs -> cfs
                       _ -> []
                     extra f = isCall f || (isNamed f && not (A.any (sameField f) ctorFields) && case f.kind of
                       ClassProperty _ _ _ -> false
                       _ -> true)
                     kept = A.filter extra fields
                 in if A.null kept then own else Values.merge (TObject kept) own
               _, _ -> own
             _ -> own
           entry = AliasBody cls.params ty cls.at env.level false
           defs0 = Map.insert cls.name entry env.defs
           defs1 = if cls.name == "" then defs0 else Map.insert ("@class#" <> cls.name) StaticParameter defs0
           defs = if cls.name == "" then defs1
                  else Map.insert ("@base#" <> cls.name) (AliasBody cls.params baseParent cls.at env.level false) defs1
           parentSites = case baseParent of
             TIntersection parts -> A.mapMaybe (classReference env) parts
             other -> A.fromFoldable (classReference env other)
           nextEnv = if A.null parentSites then env { defs = defs }
                     else env { defs = defs, cold = env.cold { classBases = Map.insert cls.at parentSites env.cold.classBases } }
       in bind nextEnv cls.at "class" cls.name value false

defineClassWith :: Boolean -> Context -> ClassDecl -> Boolean -> Context
defineClassWith skipInstance env cls assigned =
  if skipInstance && cls.ambient && not (Map.member cls.name env.defs) then
    let base = parentValue env cls
        isMixin = case cls.parent of
          TNamed _ parent [] | Just b <- Map.lookup parent env.values, TNamed _ _ _ <- b.ty
            , TNamed _ parameter [] <- resolve env.defs b.ty, Just (Parameter _) <- Map.lookup parameter env.defs
            , Just signature <- Shape.constructSignature base, Shape.mixinSignature env.defs signature -> true
          _ -> false
    in if isMixin then defineClassWithBase (prepareClassBase env cls) env cls assigned
       else
         let own = Shape.classValue cls base
             value = case Map.lookup cls.name env.values of
               Just prior | prior.level == env.level -> case prior.storage, prior.ty of
                 "function", _ -> Values.merge prior.ty own
                 "ambient-fn", _ -> Values.merge prior.ty own
                 s, TObject fields | (s == "ambient-class" || s == "class") && A.any isCall fields ->
                   Values.merge (TObject (A.filter isCall fields)) own
                 _, _ -> own
               _ -> own
             entry = AliasBody cls.params TInfer cls.at env.level false
             defs0 = Map.insert cls.name entry env.defs
             defs1 = if cls.name == "" then defs0 else Map.insert ("@class#" <> cls.name) StaticParameter defs0
             baseParent = Shape.baseType cls base
             defs = if cls.name == "" || inferred baseParent then defs1
                    else Map.insert ("@base#" <> cls.name) (AliasBody cls.params baseParent cls.at env.level false) defs1
             parentSites = case baseParent of
               TIntersection parts -> A.mapMaybe (classReference env) parts
               other -> A.fromFoldable (classReference env other)
             nextEnv = if A.null parentSites then env { defs = defs }
                       else env { defs = defs, cold = env.cold { classBases = Map.insert cls.at parentSites env.cold.classBases } }
         in bind nextEnv cls.at "ambient-class" cls.name value assigned
  else defineClassWithBase (prepareClassBase env cls) env cls assigned

-- Preserve declaration syntax for emit. Call and construct overloads
-- on the instance precede all inherited signatures, in base list order.
ownSignaturesFirst :: Type -> Type
ownSignaturesFirst body@(TIntersection ts) = case A.unsnoc ts of
  Just {init, last: direct@(TObject fs)} | A.any (\f -> isCall f || isConstruct f) fs ->
    TIntersection (A.cons direct init)
  _ -> body
ownSignaturesFirst other = other

-- Declarations contribute whole overload groups. A later interface has
-- priority for ordinary signatures. Literal signatures keep source order
-- across groups. Preserve the order of the signatures within each group.
mergeInterface :: Boolean -> Type -> Type -> Type
mergeInterface withClass (TObject previous) (TObject current) =
  let signature f = case f.kind of
        MethodKey -> true
        CallKey -> true
        ConstructKey -> true
        _ -> false
      older = A.partition signature previous
      newer = A.partition signature current
      ordered = A.partition (hasLiteralParameter <<< _.ty) older.yes
      base = if withClass then newer.no else older.no
      added = if withClass then older.no else newer.no
      declared = fieldSet base (A.length added)
      keep f = case f.kind of
        IndexKey _ _ -> true
        _ -> not (hasField declared f)
  in TObject (base <> A.filter keep added <> ordered.yes <> newer.yes <> ordered.no)
mergeInterface false previous current =
  let parts (TIntersection ts) = A.concatMap parts ts
      parts t = [t]
      objects = A.partition (case _ of
        TObject _ -> true
        _ -> false) (parts previous <> parts current)
      overloaded (TObject fs) = A.any (\f -> isCall f || isConstruct f) fs
      overloaded _ = false
  in if A.any overloaded objects.yes then
       TIntersection (A.cons (foldl (mergeInterface false) (TObject []) objects.yes) objects.no)
     else mergeMembers previous current
mergeInterface withClass previous current =
  if withClass then mergeMembers current previous else mergeMembers previous current

-- A class is prebound and subsequently checked with inferred fields.
-- On the second visit replace its provisional members, retaining fields
-- contributed by any interface with the same name.
mergeMembers :: Type -> Type -> Type
mergeMembers (TObject own) (TObject other) =
  let declared = fieldSet own (A.length other)
      extra field = case field.kind of
        IndexKey _ _ -> true
        _ -> not (hasField declared field)
  in TObject (own <> A.filter extra other)
mergeMembers left right = TIntersection [left, right]

mergeClassMembers :: Type -> Type -> Type
mergeClassMembers a@(TObject _) b@(TObject _) = mergeMembers a b
mergeClassMembers left right =
  -- A class can merge with an interface that extends other interfaces.
  -- Keep the named bases visible to the intersection resolver and replace
  -- provisional class members when their inferred types become available.
  let parts (TIntersection ts) = A.concatMap parts ts
      parts t = [t]
      objects = A.partition (case _ of
        TObject _ -> true
        _ -> false) (parts left <> parts right)
      fields = foldl mergeMembers (TObject []) objects.yes
  in if A.null objects.no then fields else TIntersection (A.cons fields objects.no)

type Scope = { env :: Context, errors :: Array Diagnostic }

-- A lexical declaration with both a type and an initializer needs no
-- inference or later update to the binding. Its position still guards
-- reads before the initializer. Switch cases have multiple entry points
-- and must track initialization independently on each path.
fixedBinding :: Context -> String -> Type -> Expr -> Boolean
fixedBinding env storage ty value =
  env.fn /= env.cold.switchDepth && (storage == "const" || storage == "let")
    && not (inferred ty) && case value of
      Missing _ -> false
      _ -> true

-- The parameter list is known before the function body is checked.
-- Use it for recursion and calls that precede a function declaration.
provisional :: forall r. { generator :: Boolean, async :: Boolean | r } -> Array TypeParam -> Array Param -> Type -> Type
provisional spec names ps result =
  let ty | spec.generator && inferred result = Iterators.generatorType spec.async {yielded: TAny, returned: TAny, input: TUnknown}
         | spec.async && inferred result = Async.promise result
         | otherwise = result
  in TFunction names ps ty

-- Local import assignments are resolved after hoisting. Their targets can
-- appear later, and a chain of aliases must preserve both meanings of a
-- symbol, including any public types qualified through that symbol.
bindAliases :: Boolean -> Array Stmt -> Scope -> { env :: Context, errors :: Array Diagnostic, aliases :: Array NamespaceAlias }
bindAliases checkErrors statements scope =
  let collect = case _ of
        ImportAlias item -> Just item
        _ -> Nothing
      pending = A.mapMaybe collect statements
      visit current [] = current
      visit current rest =
        let keys = Set.fromFoldable (map _.name rest)
            groups = A.partition (\item -> Set.member item.root keys) rest
            cyclic state item =
              if not checkErrors then
                let env = state.env
                    unresolved = TNamed (-1) "@unresolved" []
                    nextDefs = Map.insert item.name (AliasBody [] unresolved item.at env.level false) env.defs
                in state { env = bind (env { defs = nextDefs }) item.at "import" item.name unresolved true }
              else recover state item (diagnostic item.first 2303 ("Circular definition of import alias '" <> item.name <> "'."))
        in if A.null groups.no then foldl cyclic current rest
           else visit (foldl declare current groups.no) groups.yes
      recover state item issue =
        let env = state.env
            -- Preserve the failed alias across namespace boundaries.
            -- Other aliases through it must not report a fresh TS2702.
            unresolved = TNamed (-1) "@unresolved" []
            defs = Map.insert item.name (AliasBody [] unresolved item.at env.level false) env.defs
        in { env: bind (env { defs = defs }) item.at "import" item.name unresolved true, errors: A.snoc state.errors issue }
      declare state item =
        let env = state.env
            name = item.name
            target = item.target
            parts = A.drop 1 (split (Pattern ".") target)
            root = Qualified.namespace env.defs item.root
            base = Map.lookup item.root env.values
            typeImport = case base of
              Nothing -> Map.member (queryKey item.root) env.defs
              _ -> false
            asEnum = case base of
              Just b | TObject fields <- b.ty, Just _ <- enumName fields -> true
              _ -> false
            child parent key = project (resolve env.defs) (resolve env.defs parent) (TLiteral (show key) TString)
            -- The global namespace has no local value binding. Keep a
            -- query so declarations can name it without expanding Window.
            globalRoot = case root of
              Just space -> space.label == "globalThis"
              _ -> false
            libraryRoot = case root of
              Just space | not (Map.member ("@namespace#" <> item.root) env.defs) -> Just space.value
              _ -> Nothing
            rootType
              | globalRoot = Just (TQuery (-1) "globalThis" [])
              | Just ty <- libraryRoot = Just ty
              | otherwise = map _.ty base
            value = foldl (\prev key -> prev >>= flip child key) rootType parts
            declared = case qualified env.defs target of
              Just memberType -> Just (AliasBody [] memberType item.at env.level false)
              _ | globalRoot, [key] <- parts -> globalType key
              _ -> lookupType env.defs target
            members = Qualified.members env.defs target
            globalType key =
              let single body = Just (asType [typeParam (-1) "T"] body)
                  t = TNamed (-1) "T" []
              in case key of
                "Array" -> single (TArray t)
                "ReadonlyArray" -> single (TReadonlyArray t)
                "Promise" -> single (TNamed (-2) key [{ at: -1, ty: t }])
                _ | Standard.typeArity key == 1 -> single (Standard.ref key [t])
                _ | Standard.typeArity key == 2 ->
                  let args = ["K", "V"]
                  in Just (asType (map (typeParam (-1)) args) (Standard.ref key (map (\k -> TNamed (-1) k []) args)))
                _ | Library.owner key -> Just (asType [] (Library.reference key))
                _ -> Nothing
            own = case root of
              Just _ -> A.null parts || not (A.null members)
              _ -> false
            add def table = Map.insert name def table
            asType ps ty = AliasBody ps ty item.at env.level false
            types = case declared of
              Just (AliasBody ps ty _ _ _) -> add (asType ps ty) env.defs
              _ | own, Nothing <- value -> add (asType [] (TNamed (-1) "@namespace" [])) env.defs
              _ -> env.defs
            copy table entry = Map.insert (name <> "." <> entry.name) entry.definition table
            defs = case root of
              Just space | own ->
                let label = foldl (\acc key -> acc <> "." <> key) space.label parts
                    shape = case value of
                      Just ty -> ty
                      _ -> TInfer
                    marker = Qualified.marker label shape
                    copyGlobal table field = case globalType field.name of
                      Just definition -> Map.insert (name <> "." <> field.name) definition table
                      _ -> table
                    local = case globalRoot, parts of
                      true, [] | TObject fields <- Library.definition "Window" -> foldl copyGlobal types fields
                      _, _ -> types
                in Map.insert ("@namespace#" <> name) (asType [] marker) (foldl copy local members)
              _ | Just ty <- value, Nothing <- declared -> Map.insert ("@aliasValue#" <> name) (asType [] ty) types
              _ | Nothing <- value, Just _ <- declared -> Map.insert ("@aliasType#" <> name) (asType [] TAny) types
              _ -> types
            valid = case root of
              Just _ -> true
              _ -> asEnum
            conflict = case Map.lookup name env.values of
              Just b -> b.level == env.level && b.storage /= "import"
              _ -> false
            save next = case base of
              Just _ | Just _ <- libraryRoot ->
                { env: next, errors: A.snoc state.errors (diagnostic (item.at + 2) 2437
                    ("Module '" <> item.root <> "' is hidden by a local declaration with the same name.")) }
              Just b | b.storage == "umd" ->
                { env: next, errors: A.snoc state.errors (umdAccess (item.at + 2) item.root) }
              _ -> state { env = next }
            -- Reading an unresolved alias at runtime also requires its
            -- root to exist in value space. An erased alias never reads it.
            failed _ =
              if not checkErrors then
                let unresolved = TNamed (-1) "@unresolved" []
                    nextDefs = Map.insert item.name (AliasBody [] unresolved item.at env.level false) env.defs
                in state { env = bind (env { defs = nextDefs }) item.at "import" item.name unresolved true }
              else
                let issue = Qualified.missing env.defs (item.at + 2) target
                    recovered = recover state item issue
                    used _ = Set.member name (referencedNames (Set.singleton name) Nil statements Nil)
                in case base of
                  Nothing | issue.code == 2503 && (item.exported || used unit) ->
                    recovered { errors = A.snoc recovered.errors (unknownName (item.at + 2) item.root) }
                  _ -> recovered
            -- Alias resolution checks the first restricted segment.
            -- It can occur past a namespace that is itself a value.
            restriction owner keys = case A.uncons keys of
              Nothing -> Nothing
              Just { head, tail } ->
                let path = owner <> "." <> head
                in case Map.lookup ("@exportOnly#" <> path) env.defs, Map.lookup ("@importOnly#" <> path) env.defs of
                  Just (AliasBody _ ty _ _ _), _ -> Just { ty, imported: false, leaf: A.null tail }
                  _, Just (AliasBody _ ty _ _ _) -> Just { ty, imported: true, leaf: A.null tail }
                  _, _ -> restriction path tail
            blocked site =
              let info = if site.imported then diagnostic (item.at + 2) 1380 "An import alias cannot reference a declaration that was imported using 'import type'."
                         else diagnostic (item.at + 2) 1379 "An import alias cannot reference a declaration that was exported using 'export type'."
                  hidden
                    | not site.leaf || inferred site.ty = defs
                    | otherwise =
                        let types = Map.insert (queryKey name) (asType [] site.ty) (Map.delete ("@aliasType#" <> name) defs)
                        in if site.imported then types else Map.insert ("@typeExport#" <> name) (asType [] TAny) types
              in { env: env { defs = hidden }, errors: A.snoc state.errors info }
            restricted _ =
              let info = diagnostic (item.at + 2) 1380 "An import alias cannot reference a declaration that was imported using 'import type'."
                  hidden = if A.null parts then Map.insert (queryKey name) (asType [] TAny) defs else defs
                  next = env { defs = hidden }
              in { env: if A.null parts || Map.member name defs then next else bind next item.at "import" name TAny true
                 , errors: A.snoc state.errors info }
        in case value, declared of
          _, _ | conflict -> state { errors = A.snoc state.errors (diagnostic item.first 2440 ("Import declaration conflicts with local declaration of '" <> name <> "'.")) }
          _, _ | typeImport -> restricted unit
          _, _ | Just _ <- root, Just site <- restriction item.root parts -> blocked site
          _, _ | Just b <- base, ty@(TNamed _ "@unresolved" _) <- b.ty ->
            save (bind (env { defs = add (asType [] ty) env.defs }) item.at "import" name ty true)
          _, _ | not valid -> failed unit
          Just ty, _ -> save (bind (env { defs = defs }) item.at "import" name ty true)
          _, Just _ -> save (env { defs = defs })
          _, _ | own -> save (env { defs = defs })
          _, _ -> failed unit
      result = visit scope pending
  in { env: result.env, errors: result.errors, aliases: pending }

isEnum :: String -> Boolean
isEnum = isEnumStorage

-- A new type parameter can shadow the type of a captured value.
-- Give the surrounding binding a private name before entering the
-- function. On exit, restore that name and rename the local parameter
-- simultaneously, so nested functions retain distinct binders.
captureParametersLeave :: Context -> Array TypeParam -> Array TypeParam -> Array Param -> Type -> Type
captureParametersLeave env params ns ps ret =
  if not (A.any (reserved <<< _.name) params) then TFunction ns ps ret
  else
    let allocate used p
          | not (reserved p.name) = used
          | otherwise =
              let choose i =
                    let candidate = p.name <> "_" <> show i
                    in if reserved candidate || A.any (\arg -> arg.name == candidate) params
                         || A.any (\slot -> slot.key == candidate) used
                         then choose (i + 1)
                         else candidate
                  key = choose 1
              in A.snoc used { name: p.name, key, saved: privateName key <> "#" <> p.name }
        slots = foldl allocate [] params
        restore table slot = Map.insert slot.saved (TNamed (-1) slot.name [])
          (Map.insert slot.name (TNamed (-1) slot.key []) table)
        exit = substitute (foldl restore Map.empty slots)
        rename p = case A.find (\slot -> slot.name == p.name) slots of
          Just slot -> (mapBound exit p) { name = slot.key }
          Nothing -> mapBound exit p
        pending = A.any (\slot -> Map.member (privateName slot.name) env.defs) slots
        captured n = A.any (\slot -> slot.saved == n) slots
        signature = TFunction ns ps ret
    in if pending || mayReferTo captured signature
         then TFunction (map rename ns) (map (\p -> p { ty = exit p.ty }) ps) (exit ret)
         else signature
  where
  privateName key = "#captured#" <> key
  reserved key = Map.member key env.defs || Map.member (privateName key) env.defs

captureParameters :: Context -> Array TypeParam -> { env :: Context, enter :: Type -> Type
                                           , leave :: Array TypeParam -> Array Param -> Type -> Type }
captureParameters env params =
  if not (A.any (reserved <<< _.name) params) then { env, enter: identity, leave: TFunction }
  else
    let allocate used p
          | not (reserved p.name) = used
          | otherwise =
              let choose i =
                    let candidate = p.name <> "_" <> show i
                    in if reserved candidate || A.any (\arg -> arg.name == candidate) params
                         || A.any (\slot -> slot.key == candidate) used
                         then choose (i + 1)
                         else candidate
                  key = choose 1
              in A.snoc used { name: p.name, key, saved: privateName key <> "#" <> p.name }
        slots = foldl allocate [] params
        hide table slot = Map.insert slot.name (TNamed (-1) slot.saved []) table
        restore table slot = Map.insert slot.saved (TNamed (-1) slot.name [])
          (Map.insert slot.name (TNamed (-1) slot.key []) table)
        hidden = foldl hide Map.empty slots
        enter = substitute hidden
        exit = substitute (foldl restore Map.empty slots)
        onlyTypeParams = A.all (\slot -> case Map.lookup slot.name env.defs of
          Just (Parameter _) -> true
          Just StaticParameter -> true
          _ -> false) slots
        isClassRuntimeBinding b =
          b.storage == "this" || b.storage == "super" || b.storage == "new.target" || b.storage == "computed-this"
        value b = if onlyTypeParams && b.level <= 0 && not (isClassRuntimeBinding b) then b
                  else b { ty = enter b.ty, declared = enter b.declared }
        thisQueryKey = queryKey "this"
        definition k d = case d of
          AliasBody ns body pos level iface ->
            if onlyTypeParams && level <= 0 && k /= thisQueryKey then d
            else if A.all (\slot -> A.any (\n -> n.name == slot.name) ns) slots then d
            else
              let outside = substitute (foldl (\table n -> Map.delete n.name table) hidden ns)
              in AliasBody (map (mapBound outside) ns) (outside body) pos level iface
          Parameter constraint -> Parameter (enter constraint)
          StaticParameter -> StaticParameter
        -- Reserve the new spelling for nested binders too. A private
        -- prefix keeps the original spelling visible in diagnostics.
        retain prior slot =
          let reservedNames = Map.insert (privateName slot.key) StaticParameter prior
          in case Map.lookup slot.name prior of
            Just original -> Map.insert slot.saved original reservedNames
            Nothing -> reservedNames
        defs = foldl retain (mapWithIndex definition env.defs) slots
        rename p = case A.find (\slot -> slot.name == p.name) slots of
          Just slot -> (mapBound exit p) { name = slot.key }
          Nothing -> mapBound exit p
        -- If the signature never refers to an outer binding, the
        -- local spelling can survive unchanged in the declaration file.
        -- A surrounding function may still need its fresh name after
        -- this function returns. Keep that spelling reserved too.
        pending = A.any (\slot -> Map.member (privateName slot.name) env.defs) slots
        captured n = A.any (\slot -> slot.saved == n) slots
        leave ns ps ret =
          let signature = TFunction ns ps ret
          in if pending || mayReferTo captured signature
               then TFunction (map rename ns) (map (\p -> p { ty = exit p.ty }) ps) (exit ret)
               else signature
    in { env: env { defs = defs, values = map value env.values, dirtyValues = Nothing }, enter, leave }
  where
  privateName key = "#captured#" <> key
  reserved key = Map.member key env.defs || Map.member (privateName key) env.defs

-- A nested enum changes the local meaning of its name. Close over
-- the prior declaration first, so an outer variable or type alias is
-- still checked against the enum that was visible at its declaration.
captureEnum :: Context -> String -> Int -> Context
captureEnum env name at =
  let saved = "#enum" <> show at <> "#" <> name
      target = TNamed (-1) saved []
      lookup n
        | n == name || n == enumCaptureKey name = Just target
        | CU.take (CU.length name + 1) n == name <> "." =
            Just (TNamed (-1) (saved <> CU.drop (CU.length name) n) [])
        | otherwise = Nothing
      close = replaceParams lookup
      binding b
        | b.level < env.level || b.storage == "parameter" =
            b { ty = close b.ty, declared = close b.declared }
        | otherwise = b
      definition d = case d of
        AliasBody ps body pos level iface | level >= 0 && level < env.level ->
          let bound n = if A.any (\p -> p.name == n) ps then Nothing else lookup n
              sub = replaceParams bound
          in AliasBody (map (mapBound sub) ps) (sub body) pos level iface
        Parameter ty -> Parameter (close ty)
        _ -> d
      retain from to defs = case Map.lookup from defs of
        Just prior -> Map.insert to prior defs
        Nothing -> defs
      outer = map definition env.defs
      -- Use the same visibility convention as a qualified module type.
      -- A public enum can be named in a diagnostic even when shadowed.
      aliases = case Map.lookup name outer of
        Just (AliasBody [] body@(TUnion members) pos _ _)
          | Just (TEnumMember _ _ info _) <- A.head members ->
            Map.insert saved (AliasBody [] body (if info.exported then pos else hiddenDeclaration) (-1) false) outer
        _ -> outer
      defs = retain (queryKey name) (queryKey saved) aliases
  in env { defs = defs, values = map binding env.values, dirtyValues = Nothing }

-- Prebind both namespaces. An unevaluated lexical binding shadows outer
-- declarations even before execution reaches the declaration.
hoist :: Context -> Array Stmt -> Scope
hoist = hoistWith false

hoistWith :: Boolean -> Context -> Array Stmt -> Scope
hoistWith skipInstance = hoistWithLazy skipInstance false

hoistWithLazy :: Boolean -> Boolean -> Context -> Array Stmt -> Scope
hoistWithLazy skipInstance lazyClass env statements =
  let interfaceNames = if not lazyClass then Set.empty else foldl (\acc s -> case s of
        Alias _ name _ _ true -> Set.insert name acc
        _ -> acc) Set.empty statements
      extendedEarlier = if not lazyClass then Set.empty else
        (foldl (\st s -> case s of
          Class cls ->
            let ext = case cls.parent of
                  TNamed _ pn _ | not (Set.member pn st.seen) -> Set.insert pn st.ext
                  _ -> st.ext
            in { seen: Set.insert cls.name st.seen, ext }
          _ -> st) { seen: Set.empty, ext: Set.empty } statements).ext
      hasEarlyExit = lazyClass && A.any (\s -> case s of
        Throw _ -> true
        Return _ _ -> true
        _ -> false) statements
      canLazyCls cls sEnv =
        lazyClass && not hasEarlyExit && not cls.ambient && not (inferred cls.parent)
          && (case cls.baseExpression of
                Nothing -> true
                Just _ -> false)
          && not (Map.member cls.name sEnv.defs)
          && not (Set.member cls.name interfaceNames)
          && not (Set.member cls.name extendedEarlier)
      scope = foldl (declare canLazyCls) { env, errors: overloads.errors } statements
      -- Duplicate function implementations still trigger TS2393 even when an
      -- earlier non-function binding (e.g. var) already triggered TS2300.
      fnGroups = foldl (\acc s -> case s of
        Function at name _ _ _ spec _ | not spec.overload && not (Map.member name overloads.groups) ->
          Map.insertWith (flip (<>)) name [at] acc
        _ -> acc) Map.empty statements
      extraImpls = foldlWithIndex (\name errs sites ->
        if A.length sites > 1 then case Map.lookup name scope.env.values of
          Just b | b.level == scope.env.level && b.storage /= "function" ->
            errs <> map (\pos -> diagnostic pos 2393 "Duplicate function implementation.") sites
          _ -> errs
        else errs) [] fnGroups
  in scope { errors = scope.errors <> extraImpls <> queryIssues scope.env statements }
  where
  overloads = Overloads.collect statements
  publish scope name at signatures
    | signatures.first /= at = scope
    | otherwise = case A.uncons signatures.positions of
        Nothing -> scope
        Just {head, tail} ->
          let declared = symbol scope head "function" name signatures.public true
              shared = case Map.lookup name declared.env.values of
                Just binding | binding.at == head -> put declared.env name (binding { repeated = tail })
                _ -> declared.env
          in {env: shared, errors: declared.errors <> signatures.errors}
  -- A mismatch on one declaration is reported on all declarations of
  -- that symbol, including any earlier compatible reopenings.
  inconsistent name =
    let problem at = diagnostic at 2428 ("All declarations of '" <> name <> "' must have identical type parameters.")
    in A.mapMaybe (case _ of
      Class cls | cls.name == name -> Just (problem cls.at)
      Alias at key _ _ true | key == name -> Just (problem at)
      _ -> Nothing) statements

  enumError pos = diagnostic pos 2567 "Enum declarations can only merge with namespace or other enum declarations."
  enumConflict first at = [enumError first, enumError at]
  aliasConflict ctx name first at = case Map.lookup name ctx.values of
    Just old | old.at == first -> enumConflict first at <> map enumError old.repeated
    _ -> enumConflict first at
  enumAt ctx pos name = case Map.lookup name ctx.values of
    Just old -> old.at == pos && isEnum old.storage
    _ -> false

  declare canLazyCls scope stmt = case stmt of
    Alias at name names { at: annotation, ty: body } isInterface ->
      let define params ty = Map.insert name (AliasBody params ty at scope.env.level isInterface) scope.env.defs
          prior = Map.lookup name scope.env.defs
      in case prior of
        Just (AliasBody [] (TUnion previous) _ level false)
          | scope.env.level > 0, level < scope.env.level, annotation == at
          , Just (TEnumMember _ _ _ _) <- A.head previous ->
              let outer = captureEnum scope.env name at
                  entry = AliasBody names body at scope.env.level false
              in scope { env = outer { defs = Map.insert name entry outer.defs } }
        -- The synthetic enum alias and its annotation both point at the
        -- name. Keep the first location for early reads and export it once.
        Just (AliasBody [] (TUnion previous) pos level false)
          | level == scope.env.level, annotation == at, TUnion current <- body
          , enumAt scope.env pos name ->
              let entry = AliasBody [] (TUnion (previous <> current)) pos level false
              in scope { env = scope.env { defs = Map.insert name entry scope.env.defs } }
        Just (AliasBody _ _ pos level _) | level == scope.env.level, annotation == at || enumAt scope.env pos name ->
          scope { errors = scope.errors <> aliasConflict scope.env name pos at }
        Just (AliasBody params old pos level canMerge) | level == scope.env.level ->
          if isInterface && (canMerge || classAt scope.env pos name) then
            let merged = mergeParameters scope.env.defs params names
                errors = if merged.valid then scope.errors else scope.errors <> inconsistent name
                issues = mergedFieldErrors (parameters scope.env.defs merged.params) old body
                withClass = classAt scope.env pos name
                -- Keep the first interface location for heritage errors. Each
                -- index signature must survive merging for duplicate checks.
                members = mergeInterface withClass old body
                entry = AliasBody merged.params members (if withClass then at else pos) level true
            in { errors: errors <> issues, env: scope.env { defs = Map.insert name entry scope.env.defs } }
          else scope { errors = scope.errors <> [duplicate pos name, duplicate at name] }
        _ -> scope { env = scope.env { defs = define names (if isInterface then ownSignaturesFirst body else body) } }
    Class cls ->
      let storage = if cls.ambient then "ambient-class" else "class"
          clash = case Map.lookup cls.name scope.env.defs of
            Just (AliasBody _ _ pos level false) | level == scope.env.level ->
              if enumAt scope.env pos cls.name then aliasConflict scope.env cls.name pos cls.at
              else [duplicate pos cls.name, duplicate cls.at cls.name]
            Just (AliasBody params _ _ level true) | level == scope.env.level &&
                not (mergeParameters scope.env.defs params cls.params).valid -> inconsistent cls.name
            _ ->
              let issues = conflicts scope.env cls.at storage cls.name
                  merged = case _ of
                    Alias at key _ _ true | key == cls.name && at < cls.at -> Just (duplicate at key)
                    _ -> Nothing
              in if A.any (\d -> d.code == 2300) issues then issues <> A.mapMaybe merged statements else issues
      in { errors: scope.errors <> clash
         , env: if A.null clash then
                  if canLazyCls cls scope.env then defineClassLazy scope.env cls
                  else defineClassWith skipInstance scope.env cls cls.ambient
                else if A.all (\d -> d.code == 2813 || d.code == 2814) clash then
                  let defined = if canLazyCls cls scope.env then defineClassLazy scope.env cls
                                else defineClassWith skipInstance scope.env cls cls.ambient
                  in case Map.lookup cls.name scope.env.values, Map.lookup cls.name defined.values of
                    Just old, Just cur ->
                      let mergedTy = case cur.ty, Values.merge (TObject []) old.ty of
                            TObject earlier, TObject calls -> TObject (earlier <> calls)
                            _, _ -> Values.merge cur.ty old.ty
                      in put defined cls.name (cur { ty = mergedTy, declared = mergedTy })
                    _, _ -> defined
                else scope.env }
    Function at name names ps result spec _ -> case Map.lookup name overloads.groups of
      Just signatures -> publish scope name at signatures
      _ -> symbol scope at "function" name (provisional spec.signature names ps result) true
    Destructure storage pattern _ _
      | storage == "var" && scope.env.level /= scope.env.cold.fnLevel -> scope
      | otherwise -> foldl (\s b -> symbol s b.at storage b.name TInfer false) scope (bindings pattern)
    Var at storage name ty value
      -- Handle both ambient cases here. A fall-through pattern guard
      -- would retain the old persistent scope on every ordinary insertion.
      | isEnum storage -> case Map.lookup name scope.env.values of
          Just old | old.level == scope.env.level, isEnum old.storage
                   , TObject earlier <- old.ty, TObject fields <- ty ->
            let merged = TObject (earlier <> fields)
            in scope { env = put scope.env name (old { ty = merged, declared = merged, repeated = A.snoc old.repeated at }) }
          _ | A.any (\d -> d.at == at && d.code == 2567) scope.errors -> scope
          _ -> symbol scope at storage name ty true
      | storage == "ambient-fn" -> case Map.lookup name overloads.groups of
          Just signatures -> publish scope name at signatures
          Nothing -> symbol scope at storage name ty true
      | storage == "var" && scope.env.level /= scope.env.cold.fnLevel -> scope
      | TInfer <- ty, Just Implicit.Scalar <- Implicit.evolving storage value ->
          let ctx = scope.env
              initialized = case value of
                Missing _ -> false
                _ -> true
              implicit = Map.insert name { at, initialized } ctx.cold.implicit
          in symbol (scope { env = ctx { cold = ctx.cold { implicit = implicit } } }) at storage name ty false
      | fixedBinding scope.env storage ty value -> symbol scope at storage name ty true
      | otherwise -> symbol scope at storage name ty (A.elem storage ["ambient", "ambient-let", "ambient-var"])
    _ | scope.env.level == scope.env.cold.fnLevel -> foldVars (\s at name ty -> symbol s at "var" name ty false) scope stmt
    _ -> scope

  classAt ctx pos name = case Map.lookup name ctx.values of
    Just old -> old.at == pos && (old.storage == "class" || old.storage == "ambient-class")
    _ -> false

  conflicts ctx at storage name = conflictWith (Map.lookup name ctx.values) ctx at storage name

  conflictWith prior ctx at storage name = case prior of
    Just old | old.storage == "import", TNamed _ "@unresolved" _ <- old.ty -> []
    Just old | old.level == ctx.level ->
      let issues = if isEnum old.storage || isEnum storage then enumConflict old.at at
                   else valueConflict old.at old.storage at storage name
      in case A.find (\d -> d.at == old.at) issues of
        Just problem | not (A.null old.repeated) -> issues <> map (\pos -> problem { at = pos }) old.repeated
        _ -> case A.head issues of
          Just problem | not (A.null old.repeated) -> issues <> map (\pos -> problem { at = pos }) old.repeated
          _ -> issues
    _ -> []

  symbol scope at storage name ty assigned =
    case Map.lookup name scope.env.values of
      Nothing -> register scope Nothing at storage name ty assigned
      prior@(Just old)
        | old.level == scope.env.level && functionScoped old.storage && functionScoped storage ->
            scope { env = put scope.env name (old { repeated = A.snoc old.repeated at }) }
        | old.level == scope.env.level && old.storage == "ambient-class" && (storage == "function" || storage == "ambient-fn") ->
            -- Overloads on either side of the class belong to one declaration
            -- group. Keep their source order when appending call signatures.
            let merged = case old.ty, Values.merge (TObject []) ty of
                  TObject earlier, TObject calls -> TObject (earlier <> calls)
                  _, _ -> Values.merge old.ty ty
            in scope { env = put scope.env name (old { ty = merged, declared = merged }) }
        | old.level == scope.env.level && old.storage == "ambient-fn" && storage == "ambient-fn" ->
            let signatures = case old.ty of
                  TIntersection ts -> A.snoc ts ty
                  _ -> [old.ty, ty]
            in scope { env = put scope.env name (old { ty = TIntersection signatures }) }
        | otherwise -> register scope prior at storage name ty assigned

  -- Consume the environment when registering a new name. Retaining a
  -- snapshot here forces a persistent map to copy the path on every insert.
  register scope prior at storage name ty assigned =
    let reserved
          | name /= "await" = []
          | scope.env.cold.async = [diagnostic at 1359 "Identifier expected. 'await' is a reserved word that cannot be used here."]
          | scope.env.fn == 0 = [diagnostic at 1262 "Identifier expected. 'await' is a reserved word at the top-level of a module."]
          | otherwise = []
        issues = reserved <> conflictWith prior scope.env at storage name
        nextEnv
          | A.null issues = bind scope.env at storage name ty assigned
          | Just old <- prior, old.level == scope.env.level
          , A.any (\d -> d.code == 2813 || d.code == 2814) issues =
              put scope.env name (old { repeated = A.snoc old.repeated at })
          | otherwise = scope.env
    in { errors: scope.errors <> issues
       , env: nextEnv
       }

-- Walk only statements sharing a function scope. A nested function or
-- class owns its declarations, including every var inside its blocks.
foldVars :: forall a. (a -> Int -> String -> Type -> a) -> a -> Stmt -> a
foldVars add state stmt =
  let visit = foldl (foldVars add)
  in case stmt of
    Destructure "var" pattern _ _ -> foldl (\s b -> add s b.at b.name TInfer) state (bindings pattern)
    Var at "var" name ty _ -> add state at name ty
    Block body -> visit state body
    If _ yes no -> visit (visit state yes) no
    Labelled _ _ nested -> foldVars add state nested
    Switch _ clauses -> foldl (\acc clause -> visit acc clause.body) state clauses
    Try body handler cleanup ->
      let attempt = visit state body
          caught = case handler of
            Just h -> visit attempt h.body
            Nothing -> attempt
      in visit caught cleanup
    Loop init _ _ body -> visit (visit state init) body
    ForEach _ _ _ _ declarations _ body -> visit (visit state declarations) body
    _ -> state

-- Only a declaration in the same function can finish the prebound var.
-- Conditional branches contribute types even when they may never execute.
carryVars :: Context -> Context -> Boolean -> Stmt -> Context
carryVars outer inner definite = foldVars carry outer
  where
  carry ctx at name _ = case Map.lookup name ctx.values, Map.lookup name inner.values of
    Just old, Just b | old.at == at && b.at == at ->
      put ctx name (b { assigned = old.assigned || (definite && b.assigned) })
    _, _ -> ctx

variable :: Context -> Int -> String -> String -> Type -> Boolean -> Scope
variable = declareVariable true FixedLiteral

declareVariable :: Boolean -> LiteralOrigin -> Context -> Int -> String -> String -> Type -> Boolean -> Scope
declareVariable explicit origin env at storage name ty assigned
  | storage == "var" || storage == "ambient-var" = case Map.lookup name env.values of
      Just b | b.fn == env.fn && functionScoped b.storage ->
        let first = b.at == at
            -- Invalid type references are already diagnosed at their source.
            conflicts = if first then [] else variableTypeErrors env.defs at name b.declared ty
            errors = if A.null conflicts || (A.null (typeErrors env.defs b.declared) && A.null (typeErrors env.defs ty))
                     then conflicts else []
            current = if first then b { declared = ty, ty = ty, explicit = explicit, origin = origin } else b
            -- A later ambient declaration contributes a type, never a
            -- runtime initialization for a preceding local declaration.
            value = current { assigned = b.assigned || assigned && (first || storage /= "ambient-var") }
        in { errors, env: put env name value }
      Just b | b.fn == env.fn && b.level > env.cold.fnLevel && (b.storage == "let" || b.storage == "const") ->
        { env, errors: [diagnostic at 2481 ("Cannot initialize outer scoped variable '" <> name <> "' in the same scope as block scoped declaration '" <> name <> "'.")] }
      _ -> { env, errors: [] }
  | otherwise = { env: declareBinding explicit origin env at storage name ty assigned, errors: [] }

-- TypeScript's flow checker limits a reference to 2000 nested flow
-- steps. Each mutation of an evolving array takes one step when the
-- next reference resolves its type. A replacement starts a new chain.
arrayDepthErrors :: Binding -> Array Diagnostic
arrayDepthErrors b = case b.arrayState of
  Growing 2000 _ -> [diagnostic (if b.fn == 0 then 0 else b.at - 1) 2563
    "The containing function or module body is too large for control flow analysis."]
  _ -> []

-- Ordinary methods introduce arguments independently of their this
-- binding. Lexical arrows in fields and static blocks inherit the class
-- restriction until a nested non-arrow function opens a new scope.
classArguments :: Context -> Int -> Boolean -> Context
classArguments outer at method =
  -- Methods, class fields and static blocks hide an enclosing
  -- function's new.target. Constructors install their own binding.
  let env = if outer.fn > 0 && Map.member "new.target" outer.values then outer { values = Map.delete "new.target" outer.values, dirtyValues = map (Set.insert "new.target") outer.dirtyValues } else outer
  in if method then bind env at "arguments" "arguments" (Library.reference "IArguments") true
     else if Map.member "arguments" env.values then bind env at "class-arguments" "arguments" TAny true
     else env

missingValue :: Context -> Int -> String -> Diagnostic
missingValue env at name
  | A.elem name ["any", "string", "number", "bigint", "boolean", "never", "unknown"] ||
    name /= "default" && Map.member name env.defs =
      diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here.")
  -- Instance members are visible through lexical arrows, but a
  -- nested ordinary function no longer has the class receiver.
  | env.cold.className /= "", Just self <- Map.lookup "this" env.values
  , Just fields <- fieldsOf env.defs self.ty
  , not (A.any isClassKey fields), Just _ <- fieldNamed name fields =
      diagnostic at 2663 ("Cannot find name '" <> name <> "'. Did you mean the instance member 'this." <> name <> "'?")
  | env.cold.className /= "", Just cls <- Map.lookup env.cold.className env.values
  , Just fields <- fieldsOf env.defs cls.ty, Just _ <- fieldNamed name fields =
      diagnostic at 2662 ("Cannot find name '" <> name <> "'. Did you mean the static member '" <> env.cold.className <> "." <> name <> "'?")
  | otherwise =
      let locals = Map.keys env.values
          nearby = Suggestion.local name (A.fromFoldable locals)
          candidate = case nearby of
            Just found -> Just found
            _ -> Suggestion.local name Library.globalNames
      in case candidate of
        Just found -> diagnostic at 2552 ("Cannot find name '" <> name <> "'. Did you mean '" <> found <> "'?")
        _ -> unknownName at name

readValue :: Context -> Int -> String -> Typed
readValue env at name = lookupValue true env at name

lookupValue :: Boolean -> Context -> Int -> String -> Typed
lookupValue suggest env at name = case Map.lookup name env.values of
  Just b | b.storage == "new.target", TQuery site owner [] <- b.ty
    , Just shadow <- Map.lookup owner env.values, shadow.at /= site -> ok b.declared
  Just b | b.storage == "umd" ->
    { ty: b.ty, errors: [umdAccess at name] }
  Just b | TNamed _ "@unresolved" _ <- b.ty -> ok TInfer
  Nothing | Map.member ("@namespace#" <> name) env.defs && not (Map.member (queryKey name) env.defs) ->
    invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
  Nothing | Map.member ("@aliasType#" <> name) env.defs ->
    invalid (diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here."))
  Nothing | Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) <- Map.lookup name env.defs, not (Map.member (queryKey name) env.defs) ->
    invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
  Nothing | Map.member ("@typeExport#" <> name) env.defs ->
    invalid (diagnostic at 1362 ("'" <> name <> "' cannot be used as a value because it was exported using 'export type'."))
  Nothing | Map.member (queryKey name) env.defs ->
    invalid (diagnostic at 1361 ("'" <> name <> "' cannot be used as a value because it was imported using 'import type'."))
  Just b | b.storage == "class-arguments" ->
    invalid (diagnostic at 2815 "'arguments' cannot be referenced in property initializers or class static initialization blocks.")
  Nothing -> case name of
    "new.target" -> invalid (diagnostic at 17013 "Meta-property 'new.target' is only allowed in the body of a function declaration, function expression, or constructor.")
    "arguments" | env.cold.className /= "" ->
      let owner = if A.head (split (Pattern "#") env.cold.className) == Just "" then "this.constructor" else env.cold.className
      in invalid (diagnostic at 2662 ("Cannot find name 'arguments'. Did you mean the static member '" <> owner <> ".arguments'?"))
    "this" | env.fn > 0 -> invalid (diagnostic at 2683 "'this' implicitly has type 'any' because it does not have a type annotation.")
    "super" -> invalid (diagnostic at 2660 "'super' can only be referenced in members of derived classes or object literal expressions.")
    "undefined" -> ok TUndefined
    "NaN" -> ok TNumber
    "Infinity" -> ok TNumber
    _ -> case Library.global name of
      Just ty -> ok ty
      Nothing -> invalid (if suggest then missingValue env at name else unknownName at name)
  Just binding | binding.storage == "script-this" && env.fn > 0 ->
    { ty: binding.ty, errors: [diagnostic at 7041 "The containing arrow function captures the global value of 'this'."] }
  Just binding | binding.storage == "computed-this" ->
    { ty: binding.ty, errors: [diagnostic at 2465 "'this' cannot be referenced in a computed property name."] }
  Just binding | binding.storage == "namespace-this" ->
    { ty: TAny, errors:
        [ diagnostic at 2331 "'this' cannot be referenced in a module or namespace body."
        , diagnostic at 2683 "'this' implicitly has type 'any' because it does not have a type annotation." ] }
  Just binding | binding.storage == "super" && inferred binding.ty ->
    invalid (diagnostic at 2335 "'super' can only be referenced in a derived class.")
  Just binding | ambiguous binding ->
    { ty: binding.declared, errors: Implicit.ambiguous binding.at at name "any[]" }
  Just binding ->
    let implicit
          | binding.storage == "import" && possible binding.declared = Implicit.read env.defs binding.at at name
          | env.fn /= binding.fn && Map.member name env.cold.implicit
          , not (binding.assigned && Set.member name env.narrowed) = Implicit.read env.defs binding.at at name
          | otherwise = []
        errors = accessErrors env at name binding true <> arrayDepthErrors binding <> implicit
        -- A use before assignment is checked against the declared type.
        -- An invalid guard cannot establish a more specific value.
        value
          | env.fn /= binding.fn && binding.storage == "const" && inferred binding.ty = binding.declared
          | A.any (\d -> d.code == 2454) errors = binding.declared
          | otherwise = binding.ty
        unassignedEvolving = (inferred value || isAny value) && not binding.assigned && env.fn == binding.fn
          && not (isInitializing env binding.at) && case Map.lookup name env.cold.implicit of
            Just source -> source.at == binding.at && not source.initialized
            Nothing -> false
    in { ty: if unassignedEvolving then TUndefined else if inferred value then TAny else value, errors }
  where
  possible TAny = true
  possible (TArray TAny) = true
  possible _ = false
  -- A capture is independent of writes in the enclosing function.
  ambiguous binding = case binding.arrayState, binding.ty of
    Ordinary, _ -> false
    Growing _ _, TArray TNever -> true
    Incomplete, _ -> true
    _, _ -> env.fn /= binding.fn

isInitializing :: Context -> Int -> Boolean
isInitializing env target = env.initializing == target || Set.member target env.cold.initializingSet

-- Reads, writes and refinements all use the identifier's source position.
-- A nested function can capture the binding before its initializer runs.
beforeDeclaration :: Context -> Int -> Binding -> Boolean
beforeDeclaration env at binding =
  env.fn == binding.fn && (at < binding.at || isInitializing env binding.at)
    && (binding.storage == "let" || binding.storage == "const" || binding.storage == "class")

-- A plain assignment does not need a previous value. Compound assignments
-- and increments read the target as well, unless the write is forbidden.
accessErrors :: Context -> Int -> String -> Binding -> Boolean -> Array Diagnostic
accessErrors env at name binding reads =
  let before = beforeDeclaration env at binding
      -- A field initializer starts a new flow container, but it does
      -- not defer static lexical reads past subsequent declarations.
      sameFlow = (env.fn == binding.fn || Set.member binding.fn env.cold.sameFlowFns) && env.cold.propertyFn /= env.fn
      pending = (before && env.cold.propertyFn /= env.fn) || not binding.assigned && (sameFlow || Set.member binding.at env.cold.neverAssigned)
      self = (before || pending) && isInitializing env binding.at
      cycle = if self && inferred binding.ty then
          [diagnostic binding.at 7022 ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")]
        else []
      early = if before then [ diagnostic at 2448 ("Block-scoped variable '" <> name <> "' used before its declaration.") ] else []
      -- The evolving type of an uninitialized let includes undefined.
      -- A read in its temporal dead zone still gets the lexical error.
      evolving = case Map.lookup name env.cold.implicit of
        Just source -> source.at == binding.at
        Nothing -> false
      uninitialized = if reads && pending && env.cold.unreachableFn < binding.fn && ((before && not self && inferred binding.ty && not evolving) || not (assignable env.defs TUndefined binding.ty))
        then [ diagnostic at 2454 ("Variable '" <> name <> "' is used before being assigned.") ] else []
  in if isEnum binding.storage then
       if binding.storage == "enum" && env.fn == binding.fn && at < binding.at then
         [diagnostic at 2450 ("Enum '" <> name <> "' used before its declaration.")]
       else []
     else if binding.storage == "class" then
       if before then [ diagnostic at 2449 ("Class '" <> name <> "' used before its declaration.") ] else []
     else cycle <> early <> uninitialized

-- Preserve binding identity through shadowing. Script globals have no
-- token position in this file, so compare them only to other globals.
correlate :: Context -> String -> Binding -> (Type -> Type) -> Context
correlate env name key transform
  | key.storage /= "const" && key.storage /= "parameter" = env
  | otherwise = case Map.lookup name table of
      Just link | global || link.tag.at == key.at ->
        let keep t = case transform t of
              TNever -> false
              _ -> assignable env.defs t key.ty
            -- An arm can have multiple tags. It survives if the same
            -- tag satisfies this guard and the previous exclusions.
            retain t = case resolve env.defs t of
              TUnion parts -> A.any keep parts
              _ -> keep t
            mask = map retain link.tag.types
            select ctx sibling = case Map.lookup sibling.name ctx.values of
              Just b | b.storage == key.storage, sibling.name /= name
                     , if global then b.level < 0 else b.level >= 0 && b.at == sibling.at ->
                let ty = union (A.catMaybes (A.zipWith (\keep t -> if keep then Just t else Nothing) mask sibling.types))
                in if assignable ctx.defs ty b.ty then refined ctx sibling.name (b { ty = ty }) else ctx
              _ -> ctx
        in if A.all identity mask then env else foldl select env link.siblings
      _ -> env
  where
  global = key.level < 0
  table = if global then env.cold.globalCorrelations else env.cold.correlations

accessPath :: Context -> Expr -> Maybe AccessPath
accessPath env = go
  where
  go (Identifier at name) | Just b <- Map.lookup name env.values, not (beforeDeclaration env at b) =
    Just (Root name b.at)
  go (Binary _ _ "," _ right) = go right
  go (Unary _ "nonNull" value) = go value
  go (Optional value) = go value
  go (Member _ owner name) = map (flip Fixed name) (go owner)
  go (Index _ owner key) | Just path <- go owner = case key of
    Literal _ raw TString -> Just (Fixed path (unquote raw))
    Literal _ raw TNumber -> Just (Fixed path raw)
    Identifier at name | Just b <- Map.lookup name env.values, not (beforeDeclaration env at b) ->
      case resolve env.defs b.ty of
        TLiteral raw _ | b.storage == "const" || b.storage == "ambient" -> Just (Fixed path (unquote raw))
        TEnumMember _ _ { literal: Just raw } _ | b.storage == "const" || b.storage == "ambient" -> Just (Fixed path (unquote raw))
        _ | b.storage == "const" || b.storage == "ambient" ||
            ((b.storage == "let" || b.storage == "parameter") && not (Map.member b.at env.cold.lastWrites)) ->
              Just (Dynamic path name b.at)
        _ -> Nothing
    Member _ (Identifier _ name) prop | Just b <- Map.lookup name env.values
      , TObject fields <- resolve env.defs b.ty, Just field <- fieldNamed prop fields
      , TEnumMember _ _ { literal: Just raw } _ <- field.ty -> Just (Fixed path (unquote raw))
    _ -> Nothing
  go _ = Nothing

-- Record<K, V> can be read with the very same parameter K even
-- though the caller has not yet chosen its concrete keys.
indexedDomain :: Context -> Type -> Type -> Maybe Type
indexedDomain env owner key@(TNamed _ _ []) =
  Mapped.parameterRead env.defs (resolve env.defs) (apparent env.defs owner) key
indexedDomain _ _ _ = Nothing

guarded :: Context -> Expr -> Typed -> Typed
guarded env expr value
  | not (A.null env.reads), A.null value.errors, Just path <- accessPath env expr
  , Just fact <- A.find (\g -> g.path == path) env.reads = value { ty = fact.ty }
  | otherwise = value

nullish :: Definitions -> Type -> Boolean
nullish defs t = case resolve defs t of
  TNull -> true
  TUndefined -> true
  _ -> false

-- Read each segment from the already guarded prefix. No field on the
-- declaration is changed by a guard, especially not a setter's input.
pathType :: Context -> AccessPath -> Maybe Type
pathType env path = case A.find (\g -> g.path == path) env.reads of
  Just fact -> Just fact.ty
  Nothing -> case path of
    Root name at | Just b <- Map.lookup name env.values, b.at == at -> Just b.ty
    Fixed parent name -> read parent (TLiteral (show name) TString)
    Dynamic parent name at | Just b <- Map.lookup name env.values, b.at == at ->
      case pathType env parent of
        Just owner | Just ty <- indexedDomain env owner b.ty -> Just ty
        _ -> read parent (apparent env.defs b.ty)
    _ -> Nothing
  where
  read parent key = case pathType env parent of
    -- A non-null assertion in a path does not change the identity of
    -- its receiver. Only present alternatives supply the next property.
    Just owner ->
      let present = case apparent env.defs owner of
            TUnion arms -> TUnion (A.filter (not <<< nullish env.defs) arms)
            t -> t
      in case key of
        TLiteral raw TString | name <- unquote raw, CU.take 1 name == "#" ->
          case fieldsOf env.defs present of
            Just fs ->
              let visible f = f.name == name && privateField f && case f.kind, A.find (\m -> m.name == name) env.cold.privateNames of
                    ClassProperty cls _ _, Just m -> cls == m.owner
                    _, _ -> false
              in map (\f -> optional f.optional f.ty) (A.find visible fs)
            Nothing -> Nothing
        _ -> project (resolve env.defs) present key
    _ -> Nothing

remember :: Context -> AccessPath -> Type -> Context
remember env path ty =
  let reads = A.cons {path,ty} (A.filter (\g -> g.path /= path) env.reads)
      -- Qualified typeof queries read the same guarded property as
      -- expressions. Only materialize an updated shape for queried roots.
      replace t keys = case A.uncons keys of
        Nothing -> ty
        Just {head,tail} | Just fields <- fieldsOf env.defs t ->
          let update f = if f.name == head && isNamed f
                then f { ty = replace f.ty tail, optional = false } else f
          in TObject (map update fields)
        _ -> t
      refresh (Fixed parent key) keys = refresh parent (A.cons key keys)
      refresh (Root name site) keys | Set.member name env.cold.queries
        , Just (AliasBody ps t at level own) <- Map.lookup (queryKey name) env.defs
        , site == at = Map.insert (queryKey name) (AliasBody ps (replace t keys) at level own) env.defs
      refresh _ _ = env.defs
  in if Set.isEmpty env.cold.queries then env { reads = reads }
     else env { reads = reads, defs = refresh path [] }

-- Removing a read also removes it from the view used by qualified
-- typeof queries. Rebuild only affected query roots, then replay any
-- surviving sibling paths from oldest to newest.
retainReads :: Context -> Array ReadGuard -> Context
retainReads env kept
  | Set.isEmpty env.cold.queries || A.length kept == A.length env.reads =
      if A.null env.reads && A.null kept then env else env { reads = kept }
  | otherwise =
    let reset defs (Fixed parent _) = reset defs parent
        reset defs (Root name site) | Set.member name env.cold.queries
          , Just b <- Map.lookup name env.values, b.at == site =
            Map.insert (queryKey name) (AliasBody [] b.ty site b.level false) defs
        reset defs _ = defs
        fresh = foldl (\defs g -> reset defs g.path) env.defs env.reads
    in foldl (\ctx g -> remember ctx g.path g.ty) (env { reads = [], defs = fresh }) (A.reverse kept)

-- Writing a prefix invalidates its descendants, not its receiver.
-- A dynamic index can denote any fixed key on the same object.
forgetRead :: Context -> Expr -> Context
forgetRead env expr | A.null env.reads = env
forgetRead env expr =
  let overlaps (Dynamic p _ _) (Fixed q _) = p == q
      overlaps (Fixed p _) (Dynamic q _ _) = p == q
      overlaps (Dynamic p _ _) (Dynamic q _ _) = p == q
      overlaps a b = a == b
      touches written path = overlaps written path || case path of
        Discriminant parent _ -> touches written parent
        Fixed parent _ -> touches written parent
        Dynamic parent n at -> written == Root n at || touches written parent
        _ -> false
      writePath e = case accessPath env e of
        Just p -> Just p
        Nothing -> case e of
          Cast _ inner _ -> writePath inner
          Satisfies _ inner _ -> writePath inner
          Member _ owner prop -> map (flip Fixed prop) (writePath owner)
          Index _ owner _ -> map (\p -> Dynamic p "" (-1)) (writePath owner)
          _ -> Nothing
  in case writePath expr of
    Just path -> retainReads env (A.filter (\g -> not (touches path g.path)) env.reads)
    Nothing -> retainReads env []

-- An unannotated const can preserve the link from a literal tag to
-- its owner. Store the declaration site, not the spelling. The ordinary
-- guarded-read invalidation and branch join then apply to aliases too.
aliasTag :: Context -> Int -> Expr -> Context
aliasTag env at expr = case accessPath env expr of
  Just path@(Fixed parent _) | stable parent, Just owner <- pathType env parent
    , TUnion _ <- apparent env.defs owner, Just ty <- pathType env path
    , TUnion tags <- resolve env.defs ty, A.any unitType tags ->
      remember env (Discriminant path at) ty
  _ -> env
  where
  stable (Root name site) | Just b <- Map.lookup name env.values, b.at == site =
    b.storage == "const" || name == "this" || not (Map.member site env.cold.lastWrites)
  stable (Fixed parent _) = stable parent
  stable _ = false
  unitType t = case resolve env.defs t of
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TUnique _ _ -> true
    TBoolean -> true
    TNull -> true
    TUndefined -> true
    _ -> false

-- Resolve transparent aliases and constrained parameters back to the
-- declaration that supplies a runtime class constructor, if any.
classReference :: Context -> Type -> Maybe Int
classReference env ty = map _.at (classInstance env ty)

classInstance :: Context -> Type -> Maybe { at :: Int, name :: String, ty :: Type }
classInstance = namedInstance false

-- Truthiness also distinguishes named interfaces from anonymous shapes.
-- Follow the same transparent aliases as a class lookup.
namedInstance :: Boolean -> Context -> Type -> Maybe { at :: Int, name :: String, ty :: Type }
namedInstance interfaces env = go []
  where
  go path ty@(TNamed _ name args) | not (A.elem name path) =
    case Map.lookup name env.values, Map.lookup name env.defs of
      _, Just (Parameter bound) -> go (A.cons name path) bound
      _, Just (AliasBody _ _ at _ true) | interfaces -> Just { at, name, ty }
      Just b, Just (AliasBody _ _ at level merged) | (b.at == at || (merged && b.level == level)) && (b.storage == "class" || b.storage == "ambient-class") -> Just { at: b.at, name, ty }
      _, Just (AliasBody params ref@(TNamed _ _ _) _ _ _) ->
        go (A.cons name path) (if A.null params then ref else substitute (instantiate params (map _.ty args)) ref)
      _, _ -> Nothing
  go _ _ = Nothing

derivedClass :: Context -> Int -> Int -> Boolean
derivedClass env child parent = go [child] Set.empty
  where
  go queue visited = case A.uncons queue of
    Nothing -> false
    Just { head: at, tail }
      | at == parent -> true
      | Set.member at visited -> go tail visited
      | otherwise -> case Map.lookup at env.cold.classBases of
          Just bases -> go (bases <> tail) (Set.insert at visited)
          Nothing -> go tail (Set.insert at visited)

-- Keep an instantiated subclass's type arguments on a successful test.
-- For an unrelated source, a positive guard may still describe a value
-- implementing both structural shapes. Its negative branch stays intact.
instanceNarrow :: Context -> Int -> Type -> Boolean -> Type -> Type
instanceNarrow env site target positive source =
  let arms = case resolve env.defs source of
        TUnion types -> types
        _ -> [source]
      select t = case classReference env t of
        Just cls | derivedClass env cls site -> if positive then t else TNever
        Just cls | positive && derivedClass env site cls -> target
        _ -> if positive then TNever else t
      -- Test a constrained parameter against the actual instantiated
      -- classes in its bound before falling back to the constructor.
      related t = case resolve env.defs t of
        TNamed _ n [] | Just (Parameter _) <- Map.lookup n env.defs ->
          let retain ty = case select ty of
                TNever -> TNever
                narrowed | sameType narrowed t -> t
                narrowed -> TIntersection [t, narrowed]
          in case apparent env.defs t of
            TUnion choices -> union (map retain choices)
            _ -> retain t
        _ -> select t
      filtered = union (map related arms)
  in case filtered of
    TNever | positive && (case resolve env.defs source of
      TUndefined -> true
      TNull -> true
      TNever -> true
      _ -> false) -> TNever
    TNever | positive ->
      if assignable env.defs target source then target
      else if assignable env.defs source target then source
      else TIntersection [source, target]
    _ -> filtered

-- Each edge sees an independent scope, so a refinement cannot leak into
-- sibling branches or change the declared type in the enclosing scope.
narrow :: Context -> Expr -> Boolean -> Context
narrow env expr positive = narrowBy env expr positive Nothing

narrowBy :: Context -> Expr -> Boolean -> Maybe Type -> Context
narrowBy env expr positive predicate = case expr of
  _ | Just target <- predicate -> refine expr positive target
  Chain _ _ inner | positive -> reached env inner
  Unary _ "!" cond -> narrow env cond (not positive)
  Unary _ "nonNull" cond -> narrow env cond positive
  Binary _ _ "in" key subject ->
    let prop = case key of
          Literal _ raw base -> Just (TLiteral raw base)
          Identifier at name -> Just (resolve env.defs (lookupValue false env at name).ty)
          _ -> Nothing
    in case prop of
      Just k@(TLiteral raw base) | Just path <- accessPath env subject
        , Just source <- pathType env path ->
          let name = unquote raw
              numeric = case base of
                TNumber -> true
                _ -> false
              -- An optional property or applicable index signature can
              -- be present or absent. A required named field cannot.
              present arm =
                let builtIn _ = case Library.member (widen (apparent env.defs arm)) name of
                      Just _ -> Just false
                      Nothing -> Nothing
                    -- A numeric index signature says how to read an
                    -- element, not that the element is present. Only
                    -- required slots before a rest are always present.
                    indexed = case apparent env.defs arm of
                      TArray _ -> Just true
                      TReadonlyArray _ -> Just true
                      TTuple _ slots -> case tuplePosition k of
                        Just i | Just slot <- A.index slots i
                          , not (A.any restSlot (A.take (i + 1) slots)) -> Just (optionalSlot slot)
                        _ -> Just true
                      _ -> Nothing
                in case fieldsOf env.defs arm of
                  Just fs | Just f <- readField name fs -> Just f.optional
                  Just fs | Just _ <- indexField (resolve env.defs) k fs -> Just true
                  _ | indexAccepts TNumber k, Just optionalIndex <- indexed -> Just optionalIndex
                  _ | Just _ <- project (resolve env.defs) (apparent env.defs arm) k -> Just false
                  _ -> builtIn unit
              known arm = case present arm of
                Just _ -> true
                Nothing -> false
              viable arm = case present arm of
                Just optionalField -> positive || optionalField
                Nothing -> not positive
              parts = case apparent env.defs source of
                TUnion ts -> ts
                _ -> [source]
              extra = TObject [{ at: first key, name, kind: NamedKey, ty: TUnknown, numeric, optional: false }]
              narrowed
                | A.any known parts = distribute (\arm -> if viable arm then arm else TNever) source
                | positive = TIntersection [source, extra]
                | otherwise = source
          in if isAny source then env else case path of
            Root n _ -> update (first subject) n (const narrowed)
            _ -> remember env path narrowed
      Just k@(TUnique _ _) | Just path <- accessPath env subject
        , Just source <- pathType env path ->
          let present arm = case fieldsOf env.defs arm of
                Just fs -> case A.find (\f -> case f.kind of
                    ComputedKey _ q -> sameType (resolve env.defs q) k
                    AccessorKey a -> not (inferred a.key) && sameType (resolve env.defs a.key) k
                    _ -> false) fs of
                  Just f -> Just f.optional
                  Nothing -> Nothing
                Nothing -> Nothing
              known arm = case present arm of
                Just _ -> true
                Nothing -> false
              viable arm = case present arm of
                Just optionalField -> positive || optionalField
                Nothing -> not positive
              parts = case apparent env.defs source of
                TUnion ts -> ts
                _ -> [source]
              extra = TObject [{ at: first key, name: "", kind: ComputedKey false k, ty: TUnknown, numeric: false, optional: false }]
              narrowed
                | A.any known parts =
                    case resolve env.defs source of
                      TUnion _ -> distribute (\arm -> if viable arm then arm else TNever) source
                      _ | positive ->
                        let kept = A.filter viable parts
                        in if A.null kept then source else TIntersection [source, union kept]
                      _ -> source
                | positive = TIntersection [source, extra]
                | otherwise = source
          in if isAny source then env else case path of
            Root n _ -> update (first subject) n (const narrowed)
            _ -> remember env path narrowed
      _ -> env
  Binary _ _ "instanceof" subject (Identifier at name) ->
    let binding = (lookupValue false env at name).ty
        actual = Shape.constructorType env.defs binding
        returns (TFunction ns _ target) =
          Just (if A.null ns then target else substitute (signatureBounds ns) target)
        returns _ = Nothing
        -- Only a concrete object instance can exclude alternatives on
        -- the negative edge. A broad or union prototype cannot do so.
        canonicalName seen = case _ of
          TNamed _ n _ | not (A.elem n seen) -> case Map.lookup n env.defs of
            Just (AliasBody _ (TNamed _ next _) _ _ _) | next /= n ->
              canonicalName (A.cons n seen) (TNamed (-1) next [])
            Just (AliasBody _ _ _ _ _) -> Just n
            _ -> Nothing
          _ -> Nothing
        isImportedClass = case binding of
          TObject fs -> A.any isClassKey fs
          _ -> false
        importedNarrow target targetName source =
          let arms = case resolve env.defs source of
                TUnion types -> types
                _ -> [source]
              select t = case canonicalName [] t of
                Just n | n == targetName -> if positive then t else TNever
                _ -> if assignable env.defs t target then (if positive then t else TNever)
                     else if positive then TNever else t
              filtered = union (map select arms)
          in case filtered of
            TNever | positive && (case resolve env.defs source of
              TUndefined -> true
              TNull -> true
              TNever -> true
              _ -> false) -> TNever
            TNever | positive ->
              if assignable env.defs target source then target
              else if assignable env.defs source target then source
              else TIntersection [source, target]
            _ -> filtered
        instanceGuard target
          | Just site <- classReference env target =
              let transform = instanceNarrow env site target positive
              in case subject of
                Identifier pos n -> update pos n transform
                _ | Just path <- accessPath env subject
                  , Just source <- pathType env path -> remember env path (transform source)
                _ -> env
          | isImportedClass, Just targetName <- canonicalName [] target =
              let transform = importedNarrow target targetName
              in case subject of
                Identifier pos n -> update pos n transform
                _ | Just path <- accessPath env subject
                  , Just source <- pathType env path -> remember env path (transform source)
                _ -> env
          | positive = refine subject true target
          | otherwise = case resolve env.defs target of
              TUnknown -> env
              TUnion _ -> env
              _ -> refine subject false target
    -- A declared prototype has priority. Otherwise all constructor
    -- signatures can contribute an instance. A negative guard cannot
    -- rule out each alternative of an overloaded constructor.
    in case Shape.constructSignatures actual of
      _ | Just fs <- fieldsOf env.defs binding, Just field <- fieldNamed "prototype" fs
        , A.any (\f -> isCall f || isConstruct f) fs
        , not (isAny field.ty) && not field.optional -> instanceGuard field.ty
      [] -> env
      [signature] | Just target <- returns signature -> instanceGuard target
      signatures | positive
        , targets <- A.mapMaybe returns signatures
        , A.length targets == A.length signatures -> refine subject true (union targets)
      _ -> env
  Call _ (Member _ (Identifier _ "Error") "isError") _ [subject]
    | not (Map.member "Error" env.values) -> refine subject positive (Library.reference "Error")
  Binary _ _ op a b
    | A.elem op ["===", "==", "!==", "!="] ->
      let equal = positive == (op == "===" || op == "==")
          loose = op == "==" || op == "!="
          construct subject at name =
            let binding = (lookupValue false env at name).ty
                actual = Shape.constructorType env.defs binding
                instanceTy = case actual of
                  TObject fs
                    | Just f <- fieldNamed "prototype" fs
                    , not f.optional && A.any (\g -> isCall g || isConstruct g) fs -> Just f.ty
                    | A.any isClassKey fs
                    , Just (TFunction _ _ result) <- Shape.constructSignature actual -> Just result
                  _ -> Nothing
                -- Comparing constructor objects checks the exact class.
                -- A subclass and an unrelated structurally identical class
                -- both have their own distinct constructor objects.
                constructedBy target t
                  | isAny t = target
                  | Just right <- classReference env target =
                      if classReference env t == Just right then t else TNever
                  | Just _ <- classReference env t = TNever
                  | assignable env.defs t target = t
                  | otherwise = TNever
            in case instanceTy of
              Nothing -> env
              Just (TNamed (-2) "Object" []) -> env
              Just (TNamed (-2) "Function" []) -> env
              Just target | not (isAny target) -> case subject of
                Identifier pos n -> update pos n (distribute (constructedBy target))
                _ -> guardRead subject (constructedBy target)
              _ -> env
          test x value = case x, value of
            Member _ subject "constructor", Identifier at name | equal -> construct subject at name
            Index _ subject (Literal _ raw TString), Identifier at name
              | equal && unquote raw == "constructor" -> construct subject at name
            Unary _ "typeof" subject, Literal _ text TString ->
              case unquote text of
                "string" -> refine subject equal TString
                "number" -> refine subject equal TNumber
                "boolean" -> refine subject equal TBoolean
                "symbol" -> refine subject equal TSymbol
                "object" -> case subject of
                  Identifier at name -> update at name (distribute (objectGuard equal))
                  Member _ _ _ -> guardRead subject (objectGuard equal)
                  Index _ _ _ -> guardRead subject (objectGuard equal)
                  _ -> env
                "undefined" -> refine subject equal TUndefined
                "function" -> refine subject equal (Library.reference "Function")
                "bigint" -> refine subject equal TBigInt
                _ -> case subject of
                  Identifier at name -> update at name (distribute (otherTypeofGuard equal))
                  Member _ _ _ -> guardRead subject (otherTypeofGuard equal)
                  Index _ _ _ -> guardRead subject (otherTypeofGuard equal)
                  _ -> env
            _, Literal _ _ TNull -> refine x equal (nullable loose TNull)
            _, Literal _ _ TUndefined -> refine x equal (nullable loose TUndefined)
            _, Literal _ text ty -> refine x equal (TLiteral text ty)
            _, Member _ (Identifier at owner) key
              | Just binding <- Map.lookup owner env.values
              , not (beforeDeclaration env at binding)
              , TObject fields <- resolve env.defs binding.ty
              , Just _ <- enumName fields
              , Just member <- fieldNamed key fields -> refine x equal member.ty
            _, Identifier at name
              | Just b <- Map.lookup name env.values
              , not (beforeDeclaration env at b) ->
                let rhs = resolve env.defs b.ty
                    isUnit = case _ of
                      TNull -> true
                      TUndefined -> true
                      TLiteral _ _ -> true
                      TEnumMember _ _ _ _ -> true
                      _ -> false
                    isParam t = case resolve env.defs t of
                      TNamed _ n [] | Just (Parameter _) <- Map.lookup n env.defs -> true
                      _ -> false
                in if isUnit rhs then refine x equal (nullable loose rhs)
                   else if equal && not (isAny rhs) && not (isParam rhs) then
                     let lhsTy = case x of
                           Identifier xat xname | Just xb <- Map.lookup xname env.values, not (beforeDeclaration env xat xb) -> Just xb.ty
                           _ -> Nothing
                         narrowedX = case lhsTy of
                           Just lt | isParam lt -> env
                           _ -> refine x true (nullable loose rhs)
                     in case x, lhsTy of
                       Identifier _ xname, Just lt | xname /= name && not (isAny (resolve env.defs lt)) && not (isParam lt) ->
                         refineIn narrowedX (Identifier at name) true (nullable loose (resolve env.defs lt))
                       _, _ -> narrowedX
                   else env
            _, _ -> env
      in case a, b of
        Literal _ _ _, _ -> test b a
        Identifier _ _, Member _ _ "constructor" -> test b a
        Identifier _ _, Index _ _ (Literal _ raw TString) | unquote raw == "constructor" -> test b a
        _, _ -> test a b
  Identifier at name -> updateAlias at name truthy
  Member _ _ _ -> guardRead expr truthy
  Index _ _ _ -> guardRead expr truthy
  _ | positive -> refine expr false (TUnion [TUndefined, TNull])
  _ -> env
  where
  -- Reaching a truthy chain result proves that every receiver was
  -- present. Also refine the final property when it has a simple owner.
  reached ctx = case _ of
    Unary _ "nonNull" value -> reached ctx value
    Optional owner -> reached ctx owner
    Member at (Optional owner) name -> narrow (reached ctx owner) (Member at owner name) true
    Member at owner name -> narrow (reached ctx owner) (Member at owner name) true
    Index _ owner _ -> reached ctx owner
    Call _ fn _ _ -> reached ctx fn
    value -> narrow ctx value true
  nullable loose ty = if loose then TUnion [TNull, TUndefined] else ty
  objectGuard keep ty = case apparent env.defs ty of
    TUnion ts -> union (map (objectGuard keep) ts)
    TObject fs | A.any (\f -> isCall f || isConstruct f) fs -> if keep then TNever else ty
    TObject _ -> if keep then ty else TNever
    TIntersection parts -> case fieldsOf env.defs ty of
      Just fs | A.any (\f -> isCall f || isConstruct f) fs -> if keep then TNever else ty
      Just _ -> if keep then ty else TNever
      Nothing | A.any (\p -> case objectGuard true p of
          TNever -> false
          _ -> true) parts -> if keep then ty else TNever
      Nothing -> if keep then TNever else ty
    TTuple _ _ -> if keep then ty else TNever
    TReadonlyArray _ -> if keep then ty else TNever
    TArray _ -> if keep then ty else TNever
    TNull -> if keep then ty else TNever
    TUnknown -> if keep then union [TNonPrimitive, TNull] else ty
    TNonPrimitive -> if keep then ty else TNever
    TAny -> ty
    TInfer -> ty
    _ -> if keep then TNever else ty
  otherTypeofGuard keep ty = case apparent env.defs ty of
    TUnion ts -> union (map (otherTypeofGuard keep) ts)
    TObject _ -> if keep then ty else TNever
    TIntersection _ -> if keep then ty else TNever
    TFunction _ _ _ -> if keep then ty else TNever
    TTuple _ _ -> if keep then ty else TNever
    TReadonlyArray _ -> if keep then ty else TNever
    TArray _ -> if keep then ty else TNever
    TNonPrimitive -> if keep then ty else TNever
    TUnknown -> if keep then TNonPrimitive else ty
    TAny -> ty
    TInfer -> ty
    _ -> if keep then TNever else ty
  update at name transform = updateWith env at name transform
  updateWith ctx at name transform = case Map.lookup name ctx.values of
    Just b | not (beforeDeclaration ctx at b) ->
      -- An unassigned variable has an implicit undefined alternative.
      -- Keep the error on its first read, but let a guard exclude that
      -- alternative on the branch that proves the value is present.
      let emptyType t = case resolve ctx.defs t of
            TNever -> true
            TUnion [] -> true
            TIntersection parts -> A.any emptyType parts
            _ -> false
          assigned = b.assigned || emptyType (transform TUndefined)
          current = correlate ctx name b transform
      in refined current name (b { ty = transform b.ty, assigned = assigned })
    _ -> ctx
  -- Discriminate a union through a property's truthiness. A missing
  -- optional property belongs on the falsy path, as in IteratorResult.
  truthy ty =
    let retain yes = if yes == positive then ty else TNever
    in case resolve env.defs ty of
      TNull -> retain false
      TUndefined -> retain false
      TBoolean -> TLiteral (if positive then "true" else "false") TBoolean
      TLiteral value TBoolean -> retain (value == "true")
      TLiteral value TString -> retain (unquote value /= "")
      TLiteral value TBigInt -> retain (value /= "0n")
      TLiteral value TNumber | Just n <- parseNumber value -> retain (n /= 0.0)
      TEnumMember _ _ { literal: Just value } TString -> retain (unquote value /= "")
      TEnumMember _ _ { literal: Just value } TNumber | Just n <- parseNumber value -> retain (n /= 0.0)
      TUnknown | positive -> TNonNullUnknown
      TConditional binder probe test yes TNever
        | positive && binder /= "" && sameArgument (substitute (Map.singleton binder probe) yes) probe ->
          TConditional binder probe (distribute truthy test) yes TNever
      TNonPrimitive -> retain true
      -- Only an anonymous empty object admits falsy primitive values.
      TObject [] | Just _ <- namedInstance true env ty -> retain true
      TNamed _ name [] | Just (Parameter _) <- Map.lookup name env.defs
        , Just _ <- namedInstance true env ty -> retain true
      TObject fs | not (A.null fs) -> retain true
      -- A structural intersection with fields is an object. A branded
      -- primitive can still be falsy, so require a complete object shape.
      TIntersection _ | Just fs <- fieldsOf env.defs ty, not (A.null fs) -> retain true
      TTuple _ _ -> retain true
      TArray _ -> retain true
      TReadonlyArray _ -> retain true
      TSymbol -> retain true
      TUnique _ _ -> retain true
      TFunction _ _ _ -> retain true
      _ -> ty
  -- Narrow the constraint of a type parameter without forgetting its
  -- identity. Otherwise even the positive branch of a typeof check can
  -- appear impossible because the caller may pass a narrower subtype.
  distribute f t =
    let filterArm arm = case resolve env.defs arm of
          TNamed _ name [] | Just (Parameter _) <- Map.lookup name env.defs
            , TUnion choices <- apparent env.defs arm ->
              let parts = map f choices
                  narrowed part = case part of
                    TNever -> TNever
                    _ -> TIntersection [arm, part]
              in if A.all identity (A.zipWith sameType choices parts) then arm
                 else union (map narrowed parts)
          TConditional binder probe bound yes no | not (hasInference bound) ->
            let direct = f arm
            in if not (sameType direct arm) then direct
               else
                 let subst = if binder == "" then identity else substitute (Map.singleton binder probe)
                     choices = [subst yes, subst no]
                     parts = map (go 1) choices
                 in if A.all identity (A.zipWith sameType choices parts) then arm
                    else union parts
          _ -> f arm
        go d ty = case resolve env.defs ty of
          TUnion types | d < 8 ->
            let next = map (go (d + 1)) types
            in if A.length next == A.length types && A.all identity (A.zipWith sameType types next)
               then ty else union next
          _ -> filterArm ty
    in go 0 t
  updateAliasWithDirect ctx at name narrowOne narrowFull =
    let linked b fact = case fact.path of
          Discriminant path site | b.at == site -> Just path
          _ -> Nothing
        current = case A.null ctx.reads of
          false | Just b <- Map.lookup name ctx.values, b.storage == "const"
            , Just path <- A.findMap (linked b) ctx.reads ->
            guardPathDirect at false path narrowOne narrowFull
          _ -> ctx
    in updateWith current at name narrowFull
  updateAliasWith ctx at name narrowOne = updateAliasWithDirect ctx at name narrowOne (distribute narrowOne)
  updateAlias = updateAliasWith env
  guardPathDirect at throughOptional path narrowOne narrowFull =
    let scope = case path of
          Fixed (Root name site) key | Just binding <- Map.lookup name env.values
            , binding.at == site -> update at name (guardField throughOptional narrowOne key binding.declared)
          Fixed parent key | Just owner <- pathType env parent
            , TUnion _ <- apparent env.defs owner ->
              remember env parent (guardField throughOptional narrowOne key owner owner)
          _ -> env
    in case pathType env path of
      Just source | not (isAny source) -> remember scope path (narrowFull source)
      _ -> scope
  guardReadDirect subject narrowOne narrowFull = case accessPath env subject of
    Just path -> guardPathDirect (first subject) false path narrowOne narrowFull
    Nothing -> env
  guardRead subject narrowOne = guardReadDirect subject narrowOne (distribute narrowOne)
  -- The declared member of an interface takes precedence over its
  -- inherited signature. Tuples instead use a positional projection.
  fieldType key arm = case fieldsOf env.defs arm of
    Just fields | Just field <- fieldNamed key fields -> Just (optional field.optional field.ty)
    _ -> project (resolve env.defs) (apparent env.defs arm) (TLiteral (show key) TString)
  -- A property guard can select an entire union member only when
  -- the property exists in every arm and has a non-uniform, literal
  -- discriminant. A typeof check on string | number tests the property
  -- itself, not the shape of the rest of the object.
  discriminant key arms =
    let read = fieldType key
        unitType ty = case resolve env.defs ty of
          TLiteral _ _ -> true
          TEnumMember _ _ _ _ -> true
          TUnique _ _ -> true
          TNull -> true
          TUndefined -> true
          TBoolean -> true
          _ -> false
        literal ty = case resolve env.defs ty of
          TUnion parts -> A.all unitType parts
          TTemplate _ _ -> true
          _ -> unitType ty
        generic depth _ | depth > 16 = true
        generic depth ty = case resolve env.defs ty of
          TNamed _ n [] | Just (Parameter _) <- Map.lookup n env.defs -> true
          TIndexed _ _ _ -> true
          TConditional _ _ _ _ _ -> true
          TKeyOf _ -> true
          TUnion parts -> A.any (generic (depth + 1)) parts
          _ -> false
        properties = A.mapMaybe read arms
    in case A.find literal properties of
      Just tag -> A.length properties == A.length arms && not (A.any (generic 0) properties)
        && A.any (not <<< sameType tag) properties
      Nothing -> false
  -- Discriminate a constrained generic without forgetting the caller's
  -- actual subtype. Indexed tests can eliminate union arms but cannot
  -- replace the writable property type of an ordinary object.
  guardField throughOptional narrowOne key declared t =
    let viable arm = case fieldType key arm of
          Just field | TNever <- distribute narrowOne field -> false
          _ -> true
        -- A non-null assertion suppresses a diagnostic on the read.
        -- Only an optional chain can exclude nullish receivers by
        -- ruling out undefined as the result of the entire chain.
        absent = nullish env.defs
        -- A previous exclusion may have left a single constituent.
        -- Its property still discriminates the original union. A literal
        -- property on a standalone object only narrows the property.
        prior _ = case apparent env.defs declared of
          TUnion options -> discriminant key (A.filter (not <<< absent) options)
          TIntersection parts -> A.any (\p -> case apparent env.defs p of
            TUnion options -> discriminant key (A.filter (not <<< absent) options)
            _ -> false) parts
          _ -> false
        choose wrap arms =
          let parts = A.partition absent arms
              nullableArms = case narrowOne TUndefined of
                TNever | throughOptional -> []
                _ -> parts.yes
              present = if discriminant key parts.no || (not (A.null parts.no) && prior unit)
                        then A.filter viable parts.no else parts.no
              kept = present <> nullableArms
          in if A.length kept == A.length arms then t else union (map wrap kept)
    in case resolve env.defs t of
      TNamed _ name [] | Just (Parameter _) <- Map.lookup name env.defs
        , TUnion arms <- apparent env.defs t -> choose (\arm -> TIntersection [t, arm]) arms
      -- A homomorphic Partial distributes across union arms. An
      -- optional tag may be absent even after excluding its literal.
      TUnion arms | TNamed at "Partial" [arg] <- t, not (Map.member "Partial" env.defs) ->
        choose identity (map (\arm -> TNamed at "Partial" [arg { ty = arm }]) arms)
      TUnion arms -> choose identity arms
      TIntersection parts ->
        let narrowed = map (\p -> case resolve env.defs p of
              TUnion _ -> guardField throughOptional narrowOne key declared p
              _ -> if not (viable p) && prior unit then TNever else p) parts
        in if A.any (sameType TNever) narrowed then TNever
           else if A.all identity (A.zipWith sameType parts narrowed) then t
           else intersectTypes narrowed
      _ -> if viable t || not (prior unit) then t else TNever
  refineField narrowFull name t = case fieldsOf env.defs t of
    Just fs -> case fieldNamed name fs of
      Just field ->
        let constrained = narrowFull (optional field.optional field.ty)
        in case constrained of
          TNever -> TNever
          _ -> TObject (map (\f -> if sameField f field then f { ty = constrained, optional = false } else f) fs)
      _ -> t
    _ -> t
  refine subject keep target = refineIn env subject keep target
  refineIn ctx subject keep target =
    let -- A primitive typeof test or a specific class narrows any.
        -- Object and Function only test broad runtime categories.
        narrowsAny = case predicate, expr, target of
          Just _, _, _ -> true
          _, _, TNamed (-2) "Object" [] -> false
          _, _, TNamed (-2) "Function" [] -> false
          _, Binary _ _ "instanceof" _ _, _ -> true
          _, _, TString -> true
          _, _, TBoolean -> true
          _, _, TNumber -> true
          _, _, TBigInt -> true
          _, _, TSymbol -> true
          _, Binary _ _ _ (Unary _ "typeof" _) _, TUndefined -> true
          _, Binary _ _ _ _ (Unary _ "typeof" _), TUndefined -> true
          _, _, _ -> false
        -- Assignment accepts missing optional properties. A predicate
        -- adding them still narrows a broader shape on its positive edge,
        -- and the broader alternative remains possible on its negative edge.
        addsMembers t = case predicate of
          Just _
            | Just before <- fieldsOf ctx.defs t
            , Just after <- fieldsOf ctx.defs target
            , A.null before || A.any (\f -> isNamed f && not (A.any (sameField f) before)) after ->
                if A.length after > A.length before
                   && A.all (\f -> isNamed f && A.any (sameField f) after) before
                   && assignable ctx.defs target t
                then Just target
                else if not (A.null before) then Just (TIntersection [t, target])
                else Nothing
          _ -> Nothing
        -- Like TS7 `getNarrowedTypeWorker`, first narrow union arms by direct
        -- subtype/assignability; only intersect unrelated object/deferred arms
        -- when no constituent matched directly.
        refineOne allowFallback t
          | isAny t, keep && narrowsAny = target
          | isAny t = t
          | not keep, TUnknown <- resolve ctx.defs t = case target of
              TUnion [TNull, TUndefined] -> TNonNullUnknown
              TUnion [TUndefined, TNull] -> TNonNullUnknown
              TNull -> TUnion [TNonNullUnknown, TUndefined]
              TUndefined -> TUnion [TNonNullUnknown, TNull]
              _ -> t
          -- The Object interface also accepts primitives structurally.
          -- instanceof tests their runtime representation instead.
          | TNamed (-2) "Object" [] <- target, Binary _ _ "instanceof" _ _ <- expr
          , assignable ctx.defs t (TUnion [TString, TBoolean, TNumber, TBigInt, TSymbol]) =
              if keep then TNever else t
          | TNamed (-2) "Object" [] <- target, Binary _ _ "instanceof" _ _ <- expr
          , TObject [] <- resolve ctx.defs t =
              if keep then target else t
          -- An enum member equals its runtime literal in comparisons,
          -- even when the reverse assignment to the enum is forbidden.
          | TEnumMember _ _ { literal: Just raw } base <- target, Nothing <- predicate
          , actual@(TLiteral _ _) <- resolve ctx.defs t, sameType actual (TLiteral raw base) =
              if keep then t else TNever
          | TBoolean <- t, TLiteral value TBoolean <- target, not keep =
              TLiteral (if value == "true" then "false" else "true") TBoolean
          | assignable ctx.defs t target = case addsMembers t of
              Just narrowed -> if keep then narrowed else t
              Nothing -> if keep then t else TNever
          | keep, Nothing <- predicate, TNamed (-2) "Function" [] <- target = case resolve ctx.defs t of
              TUnknown -> target
              TNonPrimitive -> target
              TObject [] -> target
              TObject fs | A.any (\f -> isCall f || isConstruct f) fs -> t
              -- Retain the original generic type alongside the guard.
              TNamed _ name [] | Just (Parameter bound) <- Map.lookup name ctx.defs ->
                case resolve ctx.defs bound of
                  TInfer -> TIntersection [t, target]
                  TUnknown -> TIntersection [t, target]
                  TObject [] -> TIntersection [t, target]
                  _ -> TNever
              TIndexed _ _ _ -> TIntersection [t, target]
              _ -> TNever
          | keep && assignable ctx.defs target t = target
          | allowFallback, keep, Just _ <- predicate, TObject _ <- resolve ctx.defs t, isObjectOrArray (resolve ctx.defs target) =
              TIntersection [t, target]
          | allowFallback, keep, Just _ <- predicate, isDeferredNarrowable (resolve ctx.defs t) =
              TIntersection [t, target]
          | keep = TNever
          | otherwise = t
        refineDirect = refineOne false
        refineFull t = case distribute refineDirect t of
          TNever | keep, Just _ <- predicate -> distribute (refineOne true) t
          other -> other
        isObjectOrArray = case _ of
          TObject _ -> true
          TArray _ -> true
          TReadonlyArray _ -> true
          TTuple _ _ -> true
          _ -> false
        isDeferredNarrowable = case _ of
          TConditional _ _ _ _ _ -> true
          TIndexed _ _ _ -> true
          TIntersection parts -> A.any (isDeferredNarrowable <<< resolve ctx.defs) parts
          _ -> false
    in case subject of
      Chain _ _ (Member _ (Optional (Identifier at name)) key)
        | keep /= assignable ctx.defs TUndefined target ->
          let present t = case resolve ctx.defs t of
                TNull -> TNever
                TUndefined -> TNever
                _ -> refineField refineFull key t
          in updateWith ctx at name (distribute present)
      Chain _ _ inner@(Member _ (Optional _) _)
        | Nothing <- predicate, Just path <- accessPath ctx inner ->
        guardPathDirect (first inner) true path refineDirect refineFull
      Chain _ _ inner | keep /= assignable ctx.defs TUndefined target -> reached ctx inner
      Unary _ "nonNull" child -> refineIn ctx child keep target
      Identifier at name -> updateAliasWithDirect ctx at name refineDirect refineFull
      Member _ _ _ -> guardReadDirect subject refineDirect refineFull
      Index _ _ _ -> guardReadDirect subject refineDirect refineFull
      _ -> ctx
