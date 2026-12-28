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
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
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
import Typurs.Check.Relation (assignable, fieldsOf, fieldsOfMember, namedMemberField, readMemberField)
import Typurs.Check.Structural (comparableWith)
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Memo (sameTypeRef)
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
  , nsValues :: Map.Map String Binding
  , nsQueryValues :: Map.Map String Binding
  }

type Globals = { kinds :: Map.Map String String, hasRuntimeClass :: Boolean, correlations :: Correlations, seed :: Maybe ValueSeed }

makeValueSeed :: forall r. Map.Map String String -> Array { name :: String, ty :: Type, origin :: LiteralOrigin, typeOnly :: Boolean | r } -> ValueSeed
makeValueSeed kinds vals =
  let step acc b
        | b.typeOnly = acc
        | otherwise =
            let mk storage lvl ty =
                  { at: 0, ty, declared: ty, repeated: [], storage, explicit: true, origin: b.origin, arrayState: Ordinary, assigned: true, level: lvl, fn: 0 }
                base = case Map.lookup b.name kinds of
                  Just kind -> mk kind (-1) b.ty
                  Nothing -> mk "ambient-var" (-1) b.ty
                nsBase = case Map.lookup b.name kinds of
                  Just kind -> mk (if kind == "class" then "ambient-class" else kind) (-1) b.ty
                  Nothing -> mk "outer" (-1) b.ty
                vals' = Map.insert b.name base acc.values
                nsVals' = Map.insert b.name nsBase acc.nsValues
                qDiff = case b.ty of
                  TFunction _ _ _ | hasQueryType b.ty ->
                    let closed = captureQueries (const Nothing) b.ty
                    in Just { top: base { ty = closed, declared = closed }
                            , ns: nsBase { ty = closed, declared = closed } }
                  _ -> Nothing
            in case qDiff of
                 Nothing -> { values: vals', nsValues: nsVals', qUpdates: acc.qUpdates }
                 Just qb -> { values: vals', nsValues: nsVals', qUpdates: A.snoc acc.qUpdates (Tuple b.name qb) }
      res = foldl step { values: Map.empty, nsValues: Map.empty, qUpdates: [] } vals
      queryValues = if A.null res.qUpdates then res.values
                    else foldl (\m (Tuple k v) -> Map.insert k v.top m) res.values res.qUpdates
      nsQueryValues = if A.null res.qUpdates then res.nsValues
                      else foldl (\m (Tuple k v) -> Map.insert k v.ns m) res.nsValues res.qUpdates
  in { values: res.values, queryValues, nsValues: res.nsValues, nsQueryValues }

-- Guarded reads belong to a declaration and a property path. A literal
-- index denotes the same property as a dotted read. A stable variable
-- index is identified by its own declaration, not just its type.
data AccessPath = Root String Int | Fixed AccessPath String | Dynamic AccessPath String Int

derive instance eqAccessPath :: Eq AccessPath

type ReadGuard = { path :: AccessPath, ty :: Type }

type AliasEntry = { expr :: Expr, predicate :: Maybe Type, deps :: Array AccessPath }

type CheckFlags =
  { noUncheckedIndexedAccess :: Boolean
  , useUnknownInCatchVariables :: Boolean
  , useDefineForClassFields :: Boolean
  , allowUnreachableCode :: Boolean
  , noUnusedLocals :: Boolean
  , experimentalDecorators :: Boolean
  }

defaultFlags :: CheckFlags
defaultFlags =
  { noUncheckedIndexedAccess: false
  , useUnknownInCatchVariables: true
  , useDefineForClassFields: true
  , allowUnreachableCode: true
  , noUnusedLocals: false
  , experimentalDecorators: false
  }

type ColdContext =
  { queries :: Set.Set String
  , ambientValues :: Map.Map String Binding
  , implicit :: Map.Map String { at :: Int, initialized :: Boolean }
  , classBases :: Map.Map Int (Array Int)
  , lastWrites :: Map.Map Int Int
  , lastWriteNames :: Set.Set String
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
  , allowUnreachableCode :: Boolean
  , noUnusedLocals :: Boolean
  , experimentalDecorators :: Boolean
  , superCall :: Type
  , unreachableFn :: Int
  , propertyFn :: Int
  , className :: String
  , enclosingClasses :: Array { name :: String, at :: Int }
  , forInVars :: Set.Set String
  , expandoOwners :: Set.Set String
  , expandoCandidates :: Set.Set String
  , expandoConstArrows :: Set.Set Int
  , tagAliases :: Map.Map Int AccessPath
  , evolvingOwners :: Set.Set String
  , sameFlowFns :: Set.Set Int
  , initializingSet :: Set.Set Int
  , protectedOwners :: Array String
  , constructorFn :: Int
  , privateNames :: Array Shape.PrivateName
  , async :: Boolean
  , inferOnly :: Boolean
  , suppressSuggestions :: Boolean
  , generator :: Maybe { explicit :: Boolean, types :: Iterators.Channels }
  , cycle :: Maybe Cycle
  , returnHint :: Type
  , result :: Type
  , explicitResult :: Boolean
  , enumCaptured :: Boolean
  }

type Context =
  { defs :: Definitions
  , values :: Map.Map String Binding
  , locals :: Map.Map String Binding
  , hidden :: Set.Set String
  , localDefs :: Set.Set String
  , reads :: Array ReadGuard
  , aliases :: Map.Map Int AliasEntry
  , narrowed :: Set.Set String
  , level :: Int
  , fn :: Int
  , initializing :: Int
  , cold :: ColdContext
  }

isSpecialValue :: String -> Boolean
isSpecialValue name = name == "this" || name == "super" || name == "new.target" || name == "computed-this"

sameBaseValues :: Context -> Context -> Boolean
sameBaseValues a b = a.level > 0 && b.level > 0 && not a.cold.enumCaptured && not b.cold.enumCaptured

findValueIn :: Map.Map String Binding -> Map.Map String Binding -> String -> Maybe Binding
findValueIn local ambient name = case Map.lookup name local of
  hit@(Just _) -> hit
  Nothing -> Map.lookup name ambient

findValue :: String -> Context -> Maybe Binding
findValue name env =
  let localHit = if Map.isEmpty env.locals then Nothing else Map.lookup name env.locals
  in case localHit of
    hit@(Just _) -> hit
    Nothing ->
      if not (Set.isEmpty env.hidden) && Set.member name env.hidden then Nothing
      else case Map.lookup name env.values of
        hit@(Just _) -> hit
        Nothing -> Map.lookup name env.cold.ambientValues

hasValue :: String -> Context -> Boolean
hasValue name env =
  (not (Map.isEmpty env.locals) && Map.member name env.locals)
    || ((Set.isEmpty env.hidden || not (Set.member name env.hidden))
        && (Map.member name env.values || Map.member name env.cold.ambientValues))

putValue :: Context -> String -> Binding -> Context
putValue env name binding =
  let hidden' = if not (Set.isEmpty env.hidden) && Set.member name env.hidden
                then Set.delete name env.hidden
                else env.hidden
  in if env.level > 0 || binding.level > 0 || isSpecialValue name || binding.storage == "arguments" || binding.storage == "class-arguments" || (not (Map.isEmpty env.locals) && Map.member name env.locals)
     then env { locals = Map.insert name binding env.locals, hidden = hidden' }
     else env { values = Map.insert name binding env.values, hidden = hidden' }

deleteSpecial :: String -> Context -> Context
deleteSpecial name env = env { locals = Map.delete name env.locals }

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
  go (Identifier _ name) = map _.origin (findValue name env)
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
  alwaysTruthy (Identifier _ name) = case findValue name env of
    Just b -> nonFalsyLit b.ty
    _ -> false
  alwaysTruthy (Binary _ _ "||" a _) = alwaysTruthy a
  alwaysTruthy _ = false
  isStaticClassField owner prop = case accessPath env owner >>= pathType env of
    Just ownerTy -> case readMemberField env.defs prop ownerTy of
      Just { kind: ClassProperty _ _ info } -> info.isStatic && info.readonly
      _ -> false
    Nothing -> false
  isLiteralNamedProp owner prop = case accessPath env owner >>= pathType env of
    Just ownerTy -> case readMemberField env.defs prop ownerTy of
      Just f -> case f.kind of
        NamedKey -> literalType (resolve env.defs f.ty)
        ReadonlyKey -> literalType (resolve env.defs f.ty)
        AccessorKey _ -> literalType (resolve env.defs f.ty)
        ComputedKey _ _ -> literalType (resolve env.defs f.ty)
        ClassProperty _ _ info | not info.readonly -> literalType (resolve env.defs f.ty)
        _ -> false
      _ -> false
    Nothing -> false
  go (Identifier _ name) = case findValue name env of
    Just { declared, origin: FixedLiteral } | literalType declared -> true
    Just { declared, ty, origin: FixedLiteral } | literalType ty && not (sameType (resolve env.defs declared) TBoolean) -> true
    _ -> false
  go expr@(Member _ owner prop) = case literalOrigin env expr of
    Just FixedLiteral -> not (isStaticClassField owner prop) && case accessPath env expr >>= pathType env of
      Just ty -> literalType (resolve env.defs ty)
      Nothing -> false
    Nothing -> isLiteralNamedProp owner prop
    _ -> false
  go expr@(Index _ owner keyExpr) = case literalOrigin env expr of
    Just FixedLiteral -> case accessPath env expr >>= pathType env of
      Just ty -> literalType (resolve env.defs ty)
      Nothing -> false
    Nothing -> case keyExpr of
      Literal _ raw TString -> isLiteralNamedProp owner (unquote raw)
      _ -> false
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
  , ambientValues: Map.empty
  , implicit: Map.empty
  , classBases: Map.empty
  , lastWrites: Map.empty
  , lastWriteNames: Set.empty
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
  , allowUnreachableCode: true
  , noUnusedLocals: false
  , experimentalDecorators: false
  , superCall: TInfer
  , unreachableFn: -1
  , propertyFn: -1
  , className: ""
  , enclosingClasses: []
  , forInVars: Set.empty
  , expandoOwners: Set.empty
  , expandoCandidates: Set.empty
  , expandoConstArrows: Set.empty
  , tagAliases: Map.empty
  , evolvingOwners: Set.empty
  , sameFlowFns: Set.empty
  , initializingSet: Set.empty
  , protectedOwners: []
  , constructorFn: -1
  , privateNames: []
  , async: false
  , inferOnly: false
  , suppressSuggestions: false
  , generator: Nothing
  , cycle: Nothing
  , returnHint: TInfer
  , result: TInfer
  , explicitResult: true
  , enumCaptured: false
  }

empty :: Context
empty =
  { defs: Map.empty
  , values: Map.empty
  , locals: Map.empty
  , hidden: Set.empty
  , localDefs: Set.empty
  , reads: []
  , aliases: Map.empty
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
  let isLocal = env.level > 0 || binding.level > 0 || isSpecialValue name || binding.storage == "arguments" || binding.storage == "class-arguments" || (not (Map.isEmpty env.locals) && Map.member name env.locals)
      hasQuery = not (Set.isEmpty env.cold.queries) && Set.member name env.cold.queries && name /= "default"
      isOrdinary = case binding.arrayState of
        Ordinary -> true
        _ -> false
      isFnCandidate = env.fn > 0 && (binding.storage == "function" || binding.storage == "ambient-fn") && binding.fn == env.fn
      hasHidden = not (Set.isEmpty env.hidden) && Set.member name env.hidden
  in if not hasQuery && isOrdinary && not isFnCandidate && not hasHidden then
       if isLocal then env { locals = Map.insert name binding env.locals }
       else env { values = Map.insert name binding env.values }
     else
       let defs = if hasQuery then
                    let ty = AliasBody [] binding.ty binding.at binding.level false
                        scope = Map.insert (queryKey name) ty env.defs
                    in if binding.storage == "umd" then Map.insert ("@umd#" <> name) ty scope else scope
                  else env.defs
           localDefs = if hasQuery && binding.level > 0 then
                         let qk = queryKey name
                             s1 = if Set.member qk env.localDefs then env.localDefs else Set.insert qk env.localDefs
                         in if binding.storage == "umd" then Set.insert ("@umd#" <> name) s1 else s1
                       else env.localDefs
           cold0 = if isOrdinary then env.cold
                   else if Set.member name env.cold.evolvingOwners then env.cold
                   else env.cold { evolvingOwners = Set.insert name env.cold.evolvingOwners }
           cold = if isFnCandidate && not (Set.member name cold0.expandoCandidates)
                  then cold0 { expandoCandidates = Set.insert name cold0.expandoCandidates }
                  else cold0
           hidden' = if hasHidden then Set.delete name env.hidden else env.hidden
       in if isLocal
          then env { locals = Map.insert name binding env.locals, hidden = hidden', localDefs = localDefs, defs = defs, cold = cold }
          else env { values = Map.insert name binding env.values, hidden = hidden', localDefs = localDefs, defs = defs, cold = cold }

bind :: Context -> Int -> String -> String -> Type -> Boolean -> Context
bind = declareBinding true FixedLiteral

declareBinding :: Boolean -> LiteralOrigin -> Context -> Int -> String -> String -> Type -> Boolean -> Context
declareBinding explicit origin env at storage name ty assigned =
  let closed =
        if Set.isEmpty env.cold.queries then ty
        else case ty of
          TFunction _ _ _ | hasQueryType ty ->
            let local = env.fn > 0 && explicit && (storage == "const" || storage == "let" || storage == "function")
                lookup n = case findValue n env of
                  Just b | local && b.fn > 0 && not (inferred b.declared) -> Just b.declared
                  _ -> Nothing
            in captureQueriesCore lookup ty
          TObject fs | env.fn > 0 && explicit && (storage == "const" || storage == "let" || storage == "function") && hasQueryType ty ->
            let lookup n = case findValue n env of
                  Just b | b.fn > 0 && not (inferred b.declared) -> Just b.declared
                  _ -> Nothing
                closeMember f = case f.ty of
                  TFunction _ _ _ | hasQueryType f.ty -> f { ty = captureQueriesCore lookup f.ty }
                  _ -> f
            in TObject (map closeMember fs)
          _ -> ty
  in put env name { at, ty: closed, declared: closed, repeated: [], storage, explicit, origin, arrayState: Ordinary, assigned, level: env.level, fn: env.fn }

-- Ordinary type validation only needs the type namespace. On an
-- unresolved name, also check lexical values for a missing typeof.
-- Keep these hints out of successful checks and exported types.
checkNames :: Context -> Definitions -> (Definitions -> Array Diagnostic) -> Array Diagnostic
checkNames env defs validate =
  let errors = validate defs
  in if A.null errors then errors
     else checkNamesWithErrors env defs validate errors

checkNamesWithErrors :: Context -> Definitions -> (Definitions -> Array Diagnostic) -> Array Diagnostic -> Array Diagnostic
checkNamesWithErrors env defs validate errors =
  let missingErrors = A.filter (\d -> d.code == 2304 || d.code == 2552) errors
  in if A.null missingErrors then errors
     else
       let add name scope b = Map.insert ("@aliasValue#" <> name) (AliasBody [] b.ty b.at b.level false) scope
           extractMissing msg =
             if CU.take 18 msg == "Cannot find name '" then
               let rest = CU.drop 18 msg
               in case CU.indexOf (Pattern "'") rest of
                    Just idx -> Just (CU.take idx rest)
                    Nothing -> Nothing
             else Nothing
           parsed = A.mapMaybe (extractMissing <<< _.message) missingErrors
       in if A.length parsed /= A.length missingErrors then
            validate (foldlWithIndex add (foldlWithIndex add (foldlWithIndex add defs env.cold.ambientValues) env.values) env.locals)
          else
            let matched = A.mapMaybe (\nm -> map (Tuple nm) (findValue nm env)) parsed
            in if A.null matched then errors
               else validate (foldl (\sc (Tuple nm b) -> add nm sc b) defs matched)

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
  follow path key alias = case lookupDef key env.defs of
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
  lazyArguments key = case lookupDef key env.defs of
    Just (AliasBody _ _ _ _ false) -> case findValue key env of
      Just b -> b.storage == "class" || b.storage == "ambient-class"
      _ -> false
    _ -> true
  walk deferred path t = case t of
    TQuery _ key _ -> case root of
      Just name | name == key -> Just []
      Just _ -> follow path (queryKey key) false
      Nothing | Just owner <- A.head path, Just (AliasBody _ _ site _ _) <- lookupDef owner env.defs
        , site > at && hasValue key env -> Just []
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
  | Just bound <- findValue name env, bound.at /= at = []
  | otherwise = queryCycle env at (Just name) ty

-- Inspect the original annotations after hoisting, before a type query
-- captures its flow type and no longer names its source.
queryIssues :: Context -> Array Stmt -> Array Diagnostic
queryIssues = queryIssuesWith true

queryIssuesWith :: Boolean -> Context -> Array Stmt -> Array Diagnostic
queryIssuesWith hasLocalNonIface env statements
  | Set.isEmpty env.cold.queries = []
  | otherwise =
    let result at (TFunction [] _ ty) = queryCycle env at Nothing ty
        result at (TObject fields) | [signature] <- A.filter isCall fields = result at signature.ty
        result _ _ = []
        inspect (Var at _ name ty _) = annotationCycle env at name ty
        inspect (Expression (Call _ (Identifier at name) _ _))
          | hasLocalNonIface, Just b <- findValue name env, b.level == env.level && b.explicit =
              result at (resolve env.defs b.declared)
        inspect _ = []
    in A.nubByEq (\a b -> a.at == b.at && a.code == b.code) (A.concatMap inspect statements)

-- Remember the small subset of values with flow facts. Entering a
-- closure or crossing a loop edge can invalidate these facts.
refined :: Context -> String -> Binding -> Context
refined env name binding =
  let hasQuery = not (Set.isEmpty env.cold.queries) && Set.member name env.cold.queries && name /= "default"
      defs = if hasQuery then
               let ty = AliasBody [] binding.ty binding.at binding.level false
                   scope = Map.insert (queryKey name) ty env.defs
               in if binding.storage == "umd" then Map.insert ("@umd#" <> name) ty scope else scope
             else env.defs
      localDefs = if hasQuery && binding.level > 0 then
                    let qk = queryKey name
                        s1 = if Set.member qk env.localDefs then env.localDefs else Set.insert qk env.localDefs
                    in if binding.storage == "umd" then Set.insert ("@umd#" <> name) s1 else s1
                  else env.localDefs
      cold0 = case binding.arrayState of
        Ordinary -> env.cold
        _ -> if Set.member name env.cold.evolvingOwners then env.cold
             else env.cold { evolvingOwners = Set.insert name env.cold.evolvingOwners }
      cold = if env.fn > 0 && (binding.storage == "function" || binding.storage == "ambient-fn") && binding.fn == env.fn
                && not (Set.member name cold0.expandoCandidates)
             then cold0 { expandoCandidates = Set.insert name cold0.expandoCandidates }
             else cold0
      hidden' = if not (Set.isEmpty env.hidden) && Set.member name env.hidden
                then Set.delete name env.hidden
                else env.hidden
      narrowed' = if Set.member name env.narrowed then env.narrowed else Set.insert name env.narrowed
  in if env.level > 0 || binding.level > 0 || isSpecialValue name || binding.storage == "arguments" || binding.storage == "class-arguments" || (not (Map.isEmpty env.locals) && Map.member name env.locals)
     then env { locals = Map.insert name binding env.locals, hidden = hidden', narrowed = narrowed', localDefs = localDefs, defs = defs, cold = cold }
     else env { values = Map.insert name binding env.values, hidden = hidden', narrowed = narrowed', localDefs = localDefs, defs = defs, cold = cold }

couldBeUnionOrBoolean :: Definitions -> Type -> Boolean
couldBeUnionOrBoolean defs = go 0
  where
  go d t
    | d >= 4 = true
    | otherwise = case t of
        TUnion _ -> true
        TBoolean -> true
        TString -> false
        TNumber -> false
        TBigInt -> false
        TSymbol -> false
        TNull -> false
        TUndefined -> false
        TVoid -> false
        TNever -> false
        TAny -> false
        TUnknown -> false
        TNonPrimitive -> false
        TNonNullUnknown -> false
        TLiteral _ _ -> false
        TEnumMember _ _ _ _ -> false
        TUnique _ _ -> false
        TTemplate _ _ -> false
        TObject _ -> false
        TArray _ -> false
        TReadonlyArray _ -> false
        TTuple _ _ -> false
        TFunction _ _ _ -> false
        TNamed (-2) nm _ ->
          not (nm == "Array" || nm == "ReadonlyArray" || nm == "Promise" || nm == "PromiseLike"
               || nm == "Map" || nm == "Set" || nm == "WeakMap" || nm == "WeakSet"
               || nm == "Object" || nm == "Function" || nm == "RegExp" || nm == "Date" || nm == "Error")
        TNamed _ nm _ -> case lookupDef nm defs of
          Just (Parameter _) -> false
          Just StaticParameter -> false
          Just (AliasBody _ _ _ _ true) -> false
          Just (AliasBody _ body _ _ false) -> go (d + 1) body
          Nothing -> true
        _ -> true

definiteNonNullishAtom :: Definitions -> Int -> Type -> Boolean
definiteNonNullishAtom defs d = case _ of
  TObject _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TTuple _ _ -> true
  TFunction _ _ _ -> true
  TString -> true
  TNumber -> true
  TBoolean -> true
  TBigInt -> true
  TSymbol -> true
  TLiteral _ _ -> true
  TEnumMember _ _ _ _ -> true
  TUnique _ _ -> true
  TTemplate _ _ -> true
  TNonPrimitive -> true
  TNonNullUnknown -> true
  TIntersection parts | d < 4 -> not (A.null parts) && A.all (definiteNonNullishAtom defs (d + 1)) parts
  TNamed at nm _ | d < 4 ->
    if at == -2 && (nm == "Array" || nm == "ReadonlyArray" || nm == "Promise" || nm == "PromiseLike"
      || nm == "Map" || nm == "ReadonlyMap" || nm == "Set" || nm == "ReadonlySet"
      || nm == "WeakMap" || nm == "WeakSet" || nm == "RegExp" || nm == "Date" || nm == "Error"
      || nm == "Object" || nm == "Function") then true
    else case lookupDef nm defs of
      Just (AliasBody _ _ _ _ true) -> true
      Just (AliasBody _ inner _ _ false) -> definiteNonNullishAtom defs (d + 1) inner
      _ -> false
  _ -> false

cannotBeUnionArm :: Definitions -> Type -> Boolean
cannotBeUnionArm defs = case _ of
  TObject _ -> true
  TFunction _ _ _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TTuple _ _ -> true
  TString -> true
  TNumber -> true
  TBoolean -> true
  TBigInt -> true
  TSymbol -> true
  TLiteral _ _ -> true
  TEnumMember _ _ _ _ -> true
  TUnique _ _ -> true
  TNull -> true
  TUndefined -> true
  TVoid -> true
  TNever -> true
  TAny -> true
  TUnknown -> true
  TNonPrimitive -> true
  TNonNullUnknown -> true
  TNamed at nm _ | at /= -2 -> case lookupDef nm defs of
    Just (AliasBody _ _ _ _ true) -> true
    Just (AliasBody _ (TObject _) _ _ _) -> true
    Just (AliasBody _ (TFunction _ _ _) _ _ _) -> true
    Just (AliasBody _ (TArray _) _ _ _) -> true
    Just (AliasBody _ (TReadonlyArray _) _ _ _) -> true
    Just (Parameter _) -> true
    _ -> false
  _ -> false

restoreDeclared :: Context -> String -> Context
restoreDeclared env name = case findValue name env of
  Just b | Set.member name env.narrowed ->
    put (env { narrowed = Set.delete name env.narrowed }) name
      (b { ty = b.declared, assigned = b.assigned && not (Set.member b.at env.cold.neverAssigned) })
  _ -> env

-- An assignment can select union constituents. Keep the declared
-- alternatives to preserve readonly fields, widening and aliases.
hasNamedMember :: String -> Array { at :: Int, ty :: Type } -> Array Type -> Boolean
hasNamedMember name args = A.any (case _ of
  TNamed _ key args2 -> name == key &&
    ((A.null args && A.null args2)
      || (A.length args == A.length args2 && A.all identity (A.zipWith (\a b -> sameTypeRef a.ty b.ty) args args2)))
  _ -> false)

sameNamedExact :: Type -> Type -> Boolean
sameNamedExact a b = case a, b of
  TNamed _ x [], TNamed _ y [] -> x == y
  TNamed _ x as, TNamed _ y bs | x == y && A.length as == A.length bs ->
    A.all identity (A.zipWith (\u v -> sameTypeRef u.ty v.ty) as bs)
  _, _ -> false

assignedType :: Definitions -> Type -> Typed -> Type
assignedType = assignedTypeCore false

assignedTypeValidated :: Definitions -> Type -> Typed -> Type
assignedTypeValidated = assignedTypeCore true

assignedTypeCore :: Boolean -> Definitions -> Type -> Typed -> Type
assignedTypeCore validated defs declared checked
  | isAny checked.ty || inferred checked.ty = declared
  | not validated && not (A.null checked.errors) && not (assignable defs checked.ty declared) = declared
  | sameTypeRef declared checked.ty = declared
  | not (couldBeUnionOrBoolean defs declared) = declared
  | sameNamedExact declared checked.ty = declared
  -- Preserve the alias when a union explicitly includes it. Expanding
  -- that alias here can recheck every member against the same large union.
  | TUnion ts <- declared, TNamed _ name args <- checked.ty, hasNamedMember name args ts = checked.ty
  | otherwise = case resolve defs declared of
      TUnion _ | Complexity.Included narrowed <- Complexity.compareIntersection defs checked.ty declared -> narrowed
      TUnion ts | TNamed _ name args <- checked.ty, hasNamedMember name args ts -> checked.ty
      TUnion ts ->
        -- For a union source retain each declared arm that accepts at
        -- least one possible source. Comparing the entire union against
        -- each arm can discard all but undefined for an any projection.
        -- Flatten nested transparent union aliases (e.g. `RequestInfo | URL`)
        -- so assigning a constituent like `string` narrows to `string`.
        let flatten d t
              | d >= 8 || cannotBeUnionArm defs t = [t]
              | otherwise = case resolve defs t of
                  TUnion inner -> A.concatMap (flatten (d + 1)) inner
                  _ -> [t]
            arms = if A.all (cannotBeUnionArm defs) ts then ts else A.concatMap (flatten 0) ts
            source = resolve defs checked.ty
            isNullishArm = case _ of
              TNull -> true
              TUndefined -> true
              TVoid -> true
              _ -> false
            fastSole =
              if not (validated && A.null checked.errors) then Nothing
              else case source of
                TUnion _ -> Nothing
                TBoolean -> Nothing
                TNever -> Nothing
                _ | definiteNonNullishAtom defs 0 checked.ty || definiteNonNullishAtom defs 0 source ->
                  case A.filter (not <<< isNullishArm) arms of
                    [sole] | A.length arms > 1 -> case source, sole of
                      TLiteral _ TBoolean, TBoolean -> Just checked.ty
                      _, _ -> Just sole
                    _ -> Nothing
                _ -> Nothing
        in case fastSole of
          Just only -> only
          Nothing ->
            let srcDiscs = if A.length arms >= 6 then case source of
                  TObject srcFs | not (A.null srcFs) -> extractUnitDiscriminants source srcFs
                  _ -> []
                  else []
                disjointArmDisc arm = not (A.null srcDiscs) && case arm of
                  TObject armFs -> objectsDisjointByDiscs true srcDiscs arm armFs
                  TNamed _ nm [] -> case lookupDef nm defs of
                    Just (AliasBody [] armObj@(TObject armFs) _ _ _) -> objectsDisjointByDiscs true srcDiscs armObj armFs
                    _ -> false
                  _ -> false
                isPlainPrimOrNullish = case _ of
                  TNull -> true
                  TUndefined -> true
                  TVoid -> true
                  TString -> true
                  TNumber -> true
                  TBoolean -> true
                  TBigInt -> true
                  TSymbol -> true
                  TLiteral _ _ -> true
                  TEnumMember _ _ _ _ -> true
                  TUnique _ _ -> true
                  _ -> false
                isConcreteNonPrim = case _ of
                  TObject _ -> true
                  TFunction _ _ _ -> true
                  TArray _ -> true
                  TReadonlyArray _ -> true
                  TTuple _ _ -> true
                  TNamed at nm _ ->
                    (at == -2 && (nm == "Array" || nm == "ReadonlyArray" || nm == "Promise" || nm == "PromiseLike"
                      || nm == "Map" || nm == "ReadonlyMap" || nm == "Set" || nm == "ReadonlySet"
                      || nm == "WeakMap" || nm == "WeakSet" || nm == "RegExp" || nm == "Date" || nm == "Error"
                      || nm == "Object" || nm == "Function"))
                    || case lookupDef nm defs of
                         Just (AliasBody _ _ _ _ true) -> true
                         Just (AliasBody _ (TObject _) _ _ _) -> true
                         _ -> false
                  _ -> false
                fastChoice raw choice arm
                  | sameTypeRef raw arm || sameTypeRef choice arm || sameNamedExact raw arm || sameNamedExact choice arm = true
                  | TNull <- choice = case arm of
                      TNull -> true
                      TUndefined -> false
                      TVoid -> false
                      _ | definiteNonNullishAtom defs 0 arm -> false
                      _ -> assignable defs raw arm
                  | TUndefined <- choice = case arm of
                      TUndefined -> true
                      TVoid -> true
                      TNull -> false
                      _ | definiteNonNullishAtom defs 0 arm -> false
                      _ -> assignable defs raw arm
                  | TLiteral a TString <- choice = case arm of
                      TString -> true
                      TLiteral b TString -> sameCooked a b
                      _ | isUnitLiteral arm -> not (disjointUnitLiteral choice arm)
                      TNumber -> false
                      TBoolean -> false
                      TBigInt -> false
                      TSymbol -> false
                      TNull -> false
                      TUndefined -> false
                      TVoid -> false
                      _ -> assignable defs raw arm
                  | TLiteral a TBoolean <- choice = case arm of
                      TBoolean -> true
                      TLiteral b TBoolean -> a == b
                      _ | isUnitLiteral arm -> not (disjointUnitLiteral choice arm)
                      TString -> false
                      TNumber -> false
                      TBigInt -> false
                      TSymbol -> false
                      TNull -> false
                      TUndefined -> false
                      TVoid -> false
                      _ -> assignable defs raw arm
                  | TLiteral _ base <- choice = case arm of
                      _ | isUnitLiteral choice && isUnitLiteral arm && disjointUnitLiteral choice arm -> false
                      TString -> sameType base TString
                      TNumber -> sameType base TNumber
                      TBoolean -> sameType base TBoolean
                      TBigInt -> sameType base TBigInt
                      TSymbol -> false
                      TNull -> false
                      TUndefined -> false
                      TVoid -> false
                      _ -> assignable defs raw arm
                  | TString <- choice = case arm of
                      TString -> true
                      TNumber -> false
                      TBoolean -> false
                      TBigInt -> false
                      TSymbol -> false
                      TNull -> false
                      TUndefined -> false
                      TVoid -> false
                      TLiteral _ _ -> false
                      _ -> assignable defs raw arm
                  | TNumber <- choice = case arm of
                      TNumber -> true
                      TString -> false
                      TBoolean -> false
                      TBigInt -> false
                      TSymbol -> false
                      TNull -> false
                      TUndefined -> false
                      TVoid -> false
                      TLiteral _ _ -> false
                      _ -> assignable defs raw arm
                  | isConcreteNonPrim choice, isPlainPrimOrNullish arm = false
                  | isNullishArm arm, definiteNonNullishAtom defs 0 choice = false
                  | otherwise = assignable defs raw arm
                possible t = case source of
                  TUnion choices -> A.any (\c -> fastChoice c c t) choices
                  TBoolean ->
                    let tr = TLiteral "true" TBoolean
                        fl = TLiteral "false" TBoolean
                    in fastChoice tr tr t || fastChoice fl fl t
                  _ | sameTypeRef checked.ty t || sameTypeRef source t || sameNamedExact checked.ty t || sameNamedExact source t -> true
                  _ | disjointArmDisc t -> false
                  _ | isConcreteNonPrim source, isPlainPrimOrNullish t -> false
                  _ | isNullishArm t, definiteNonNullishAtom defs 0 source -> false
                  _ -> fastChoice checked.ty source t
                matches = A.filter possible arms
                needsVerify = case source of
                  TUnion _ -> true
                  TBoolean -> true
                  _ -> false
            in case source, matches of
              TNever, _ -> TNever
              _, [] -> declared
              TLiteral _ TBoolean, [TBoolean] -> checked.ty
              _, _ | A.length matches == A.length arms -> declared
              _, _ ->
                let result = union matches
                in if not needsVerify || assignable defs checked.ty result then result else declared
      TBoolean -> case resolve defs checked.ty of
        TLiteral _ TBoolean -> checked.ty
        _ -> declared
      _ -> declared

initialize :: Context -> Int -> String -> Type -> Typed -> Context
initialize env at name annotation checked =
  let apply _ = case findValue name env of
        Just b | b.at == at ->
          let nextTy = if A.null checked.errors then assignedTypeValidated env.defs b.declared checked
                       else assignedType env.defs b.declared checked
          in if sameTypeRef nextTy b.ty then env else refined env name (b { ty = nextTy })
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
                   , Just b <- findValue name env, b.at == at
                   , TUnique _ _ <- resolve env.defs annotation ->
      put env name (b { ty = checked.ty, declared = checked.ty })
    _ | keyType, Just b <- findValue name env, b.at == at && b.storage == "const"
      , wide b.declared, A.null checked.errors -> put env name (b { origin = WidenedKey checked.ty })
    -- A mutable nullish initializer can later evolve to another type.
    -- Retain the nullish flow fact until that assignment, while leaving
    -- the declared type open for subsequent writes and closures.
    TInfer | A.null checked.errors, Just b <- findValue name env
           , b.at == at && (b.storage == "var" || b.storage == "let")
           , TAny <- b.declared -> case checked.ty of
      TNull -> refined env name (b { ty = TNull })
      TUndefined -> refined env name (b { ty = TUndefined })
      _ -> env
    TUnion _ -> apply unit
    TBoolean -> apply unit
    -- A local query annotation captures its source at the declaration.
    -- Later writes to the source cannot change the type of the copy.
    TQuery _ key _ | env.fn > 0 && key /= name
                   , Just b <- findValue name env, b.at == at
                   , Just source <- findValue key env
                   , not (inferred source.ty), A.null checked.errors ->
      let shape = case lookupDef (queryKey key) env.defs of
            Just (AliasBody _ t site _ _) | source.at == site -> t
            _ -> source.ty
          snapshot = captureQueries (const (Just shape)) annotation
      in put env name (b { ty = snapshot, declared = snapshot })
    _ | not (inferred annotation) && couldBeUnionOrBoolean env.defs annotation -> apply unit
    _ -> env

-- Function declarations are hoisted. A function expression instead
-- observes the narrowing at its creation point when no later write
-- can invalidate that fact before it runs.
closureScope :: Context -> Int -> Context
closureScope env at =
  let restore ctx name = if at < 0 || later name then restoreDeclared ctx name else ctx
      -- Function-scoped var is never a stable lexical capture. Track
      -- other writes by declaration position, not just spelling.
      later name = case findValue name env of
        Just b | b.storage == "var" || b.storage == "ambient-var" -> true
               | Just write <- Map.lookup b.at env.cold.lastWrites -> write >= at
        _ -> false
      restored = if Set.isEmpty env.narrowed then env else foldl restore env env.narrowed
      -- A let without an initializer or any writes stays undefined.
      -- Otherwise, crossing a flow boundary can lose the variable's
      -- inferred type. Mark that binding only, including for typeof.
      capture name acc source = case findValue name env of
        Just b | source.at == b.at
          , b.storage == "var" || b.storage == "ambient-var" || source.initialized || Map.member b.at env.cold.lastWrites
          , at < 0 || later name || not b.assigned ->
            let key = "@implicit#" <> name
            in { defs: Map.insert key (AliasBody [] (TNamed b.at "any" []) b.at b.level false) acc.defs
               , localDefs: if b.level > 0 then Set.insert key acc.localDefs else acc.localDefs }
        _ -> acc
      scope0 = if A.null restored.reads then restored else retainReads restored []
      scope = if Map.isEmpty scope0.cold.tagAliases && Set.isEmpty scope0.cold.expandoCandidates && Set.isEmpty scope0.cold.expandoConstArrows
              then scope0
              else scope0 { cold = scope0.cold { tagAliases = Map.empty, expandoCandidates = Set.empty, expandoConstArrows = Set.empty } }
  in if Map.isEmpty env.cold.implicit then scope else
       let captured = foldlWithIndex capture { defs: scope.defs, localDefs: scope.localDefs } env.cold.implicit
       in scope { defs = captured.defs, localDefs = captured.localDefs }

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
    case findValue "this" env of
      Just { ty: TObject _ } | env.cold.className /= "" ->
        [diagnostic at 2729 ("Property '" <> field.name <> "' is used before its initialization.")]
      _ | env.cold.className /= "" -> []
      _ -> [diagnostic at 2449 ("Class '" <> field.name <> "' used before its declaration.")]
  else if env.fn == 0 && env.cold.className /= "" then
    case findValue "this" env of
      Just { ty: TObject _ } -> case obj, field.kind of
        Identifier _ root, ClassProperty _ _ info
          | info.isStatic && (not info.method || info.accessor)
          , Just b <- findValue root env, b.storage == "class" && b.at > at ->
            [diagnostic at 2729 ("Property '" <> field.name <> "' is used before its initialization.")]
        Identifier _ root, _
          | Just b <- findValue root env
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
    Identifier _ root | Just b <- findValue root env ->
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
  _ | hasValue name env || memberDef (queryKey name) env.defs || Map.member ("@namespace#" <> name) env.defs -> Just (parent name)
  _ -> Nothing
  where
  parent key
    | ambient && not (hasValue key env), Just (AliasBody _ ty _ _ _) <- lookupDef (queryKey key) env.defs = ok ty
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
  , reboundInherited :: Array Field
  , protectedNames :: Set.Set String
  , staticInherited :: Array Field
  , staticProtectedNames :: Set.Set String
  , parentSites :: Array Int
  , bpOrigin :: String
  }

bodyObjectFieldsOf :: Type -> Maybe (Array Field)
bodyObjectFieldsOf = case _ of
  TObject fs -> Just fs
  TIntersection parts -> case A.head parts of
    Just (TObject fs) -> Just fs
    _ -> Nothing
  _ -> Nothing

unwrapBaseName :: Definitions -> Int -> String -> String
unwrapBaseName defs d n
  | d >= 8 = n
  | otherwise = case lookupDef n defs of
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
        TNamed _ parent [] | Just b <- findValue parent env, TNamed _ _ _ <- b.ty
          , TNamed _ parameter [] <- resolve env.defs b.ty, Just (Parameter _) <- Map.lookup parameter env.defs
          , Just signature <- Shape.constructSignature base, Shape.mixinSignature env.defs signature -> true
        _ -> false
      baseParent = Shape.baseType cls base
      inherited = case base of
        TAny -> Shape.dynamicFields
        _ -> fromMaybe [] (fieldsOf env.defs baseParent)
      reboundInherited = Shape.rebindInheritedFields cls inherited
      protectedNames = Shape.collectProtectedNames reboundInherited
      staticInherited = Shape.extractStaticInherited base
      staticProtectedNames = Shape.collectProtectedNames staticInherited
      parentSites = case baseParent of
        TIntersection parts -> A.mapMaybe (classReference env) parts
        other -> A.fromFoldable (classReference env other)
      bpOrigin = case baseParent of
        TNamed _ bpName _ -> unwrapBaseName env.defs 0 bpName
        _ -> ""
  in { base, isMixin, baseParent, inherited, reboundInherited, protectedNames, staticInherited, staticProtectedNames, parentSites, bpOrigin }

defineClassWithBase :: ClassBase -> Context -> ClassDecl -> Boolean -> Context
defineClassWithBase cb env cls assigned =
  let surface = Shape.surfaceMembers cls
      inst = Shape.instanceTypeWithPrepared env.defs cls surface cb.baseParent cb.protectedNames cb.reboundInherited
      ty = inst.ty
      own = Shape.classValueWithPrepared cls surface cb.base cb.staticProtectedNames cb.staticInherited
      value = case findValue cls.name env of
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
        TNamed _ parent [] | cb.isMixin, Just b <- findValue parent env ->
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
      classTagKey = "@class#" <> cls.name
      defs1 = if cls.name == "" || memberDef classTagKey defs0 then defs0 else Map.insert classTagKey StaticParameter defs0
      baseParams = case entry of
        AliasBody ps _ _ _ _ -> ps
        _ -> cls.params
      baseKey = "@base#" <> cls.name
      sameTypeArgs as bs = A.length as == A.length bs && go 0
        where
        n = A.length as
        go i
          | i >= n = true
          | otherwise = case A.index as i, A.index bs i of
              Just a, Just b -> sameTypeRef a.ty b.ty && go (i + 1)
              _, _ -> false
      canReuseBase =
        if not (isNothing priorIface) || isAny cb.base then false
        else case Map.lookup baseKey defs1, entry, ty, cb.baseParent of
          Just (AliasBody prevPs (TIntersection [TNamed prevSubLen prevBp prevArgs, TSlot prevSlot _ _ _ TVoid, TObject prevMarkers]) prevAt prevLvl false)
            , AliasBody _ entryBody _ _ _, TObject _, TNamed _ bpName bpArgs ->
              prevAt == cls.at && prevLvl == env.level
                && A.length prevPs == A.length baseParams
                && bpName == prevBp && sameTypeArgs bpArgs prevArgs
                && A.length inst.own == A.length prevMarkers
                && (case bodyObjectFieldsOf entryBody of
                      Just subFields -> A.length subFields == prevSubLen
                      Nothing -> false)
                && (case lookupDef cb.bpOrigin env.defs of
                      Just (AliasBody _ bpBody _ _ _) -> case bodyObjectFieldsOf bpBody of
                        Just bfs -> A.length bfs == prevSlot.at
                        Nothing -> false
                      _ -> false)
          _, _, _, _ -> false
      defs = if cls.name == "" || inferred cb.baseParent || canReuseBase then defs1
             else
               let baseEntry = case entry, ty, cb.baseParent of
                     AliasBody _ entryBody _ _ _, TObject _, TNamed _ bpName bpArgs
                       | not (isAny cb.base), Just subFields <- bodyObjectFieldsOf entryBody ->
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
                         in case lookupDef cb.bpOrigin env.defs, ownKeys of
                           Just (AliasBody _ bpBody _ _ _), Just keyed | Just bfs <- bodyObjectFieldsOf bpBody ->
                             let bSet = fieldSet bfs (A.length keyed)
                                 mkMarker item = { at: -1, numeric: false, kind: NamedKey, name: item.k, optional: hasField bSet item.f, ty: TVoid }
                             in TIntersection [TNamed (A.length subFields) bpName bpArgs, TSlot { at: A.length bfs, start: 0 } "" false false TVoid, TObject (map mkMarker keyed)]
                           _, _ -> cb.baseParent
                     _, _, _ -> cb.baseParent
               in Map.insert baseKey (AliasBody baseParams baseEntry cls.at env.level false) defs1
      localDefs = if env.level <= 0 then env.localDefs
                  else let s1 = Set.insert cls.name env.localDefs
                       in if cls.name == "" || inferred cb.baseParent then s1
                          else Set.insert ("@base#" <> cls.name) s1
      nextEnv = if A.null cb.parentSites then env { defs = defs, localDefs = localDefs }
                else env { defs = defs, localDefs = localDefs, cold = env.cold { classBases = Map.insert cls.at cb.parentSites env.cold.classBases } }
  in bind nextEnv cls.at (if cls.ambient then "ambient-class" else "class") cls.name value assigned

defineClassLazy :: Context -> ClassDecl -> Context
defineClassLazy env cls =
  let base = parentValue env cls
      isMixin = case cls.parent of
        TNamed _ parent [] | Just b <- findValue parent env, TNamed _ _ _ <- b.ty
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
           value = case findValue cls.name env of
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
           localDefs = if env.level <= 0 then env.localDefs
                       else let s1 = Set.insert cls.name env.localDefs
                            in if cls.name == "" then s1 else Set.insert ("@base#" <> cls.name) s1
           nextEnv = if A.null parentSites then env { defs = defs, localDefs = localDefs }
                     else env { defs = defs, localDefs = localDefs, cold = env.cold { classBases = Map.insert cls.at parentSites env.cold.classBases } }
       in bind nextEnv cls.at "class" cls.name value false

defineClassWith :: Boolean -> Context -> ClassDecl -> Boolean -> Context
defineClassWith skipInstance env cls assigned =
  if skipInstance && cls.ambient && not (Map.member cls.name env.defs) then
    let base = parentValue env cls
        isMixin = case cls.parent of
          TNamed _ parent [] | Just b <- findValue parent env, TNamed _ _ _ <- b.ty
            , TNamed _ parameter [] <- resolve env.defs b.ty, Just (Parameter _) <- Map.lookup parameter env.defs
            , Just signature <- Shape.constructSignature base, Shape.mixinSignature env.defs signature -> true
          _ -> false
    in if isMixin then defineClassWithBase (prepareClassBase env cls) env cls assigned
       else
         let own = Shape.classValue cls base
             value = case findValue cls.name env of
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
             localDefs = if env.level <= 0 then env.localDefs
                         else let s1 = Set.insert cls.name env.localDefs
                              in if cls.name == "" || inferred baseParent then s1 else Set.insert ("@base#" <> cls.name) s1
             nextEnv = if A.null parentSites then env { defs = defs, localDefs = localDefs }
                       else env { defs = defs, localDefs = localDefs, cold = env.cold { classBases = Map.insert cls.at parentSites env.cold.classBases } }
         in bind nextEnv cls.at "ambient-class" cls.name value assigned
  else defineClassWithBase (prepareClassBase env cls) env cls assigned

-- Preserve declaration syntax for emit. Call and construct overloads
-- on the instance precede all inherited signatures, in base list order.
ownSignaturesFirst :: Type -> Type
ownSignaturesFirst body@(TIntersection ts) = case A.unsnoc ts of
  Just {init, last: direct@(TObject fs)}
    | A.any (\f -> isCall f || isConstruct f || case f.kind of
        MethodKey -> true
        _ -> false) fs ->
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
        MergedCallKey _ -> true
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
      overloaded (TObject fs) = A.any (\f -> case f.kind of
        MethodKey -> true
        _ -> isCall f || isConstruct f) fs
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
            base = findValue item.root env
            typeImport = case base of
              Nothing -> memberDef (queryKey item.root) env.defs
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
            conflict = case findValue name env of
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
        pending = A.any (\slot -> memberDef (privateName slot.name) env.defs) slots
        captured n = A.any (\slot -> slot.saved == n) slots
        signature = TFunction ns ps ret
    in if pending || mayReferTo captured signature
         then TFunction (map rename ns) (map (\p -> p { ty = exit p.ty }) ps) (exit ret)
         else signature
  where
  privateName key = "#captured#" <> key
  reserved key = memberDef key env.defs || memberDef (privateName key) env.defs

captureParameters :: Context -> Array TypeParam -> { env :: Context, enter :: Type -> Type
                                           , leave :: Array TypeParam -> Array Param -> Type -> Type }
captureParameters env params =
  if A.null params || not (A.any (reserved <<< _.name) params) then { env, enter: identity, leave: TFunction }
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
        enter = renameCaptured hidden
        exit = substitute (foldl restore Map.empty slots)
        onlyLocalScope = A.all (\slot -> case lookupDef slot.name env.defs of
          Just (Parameter _) -> true
          Just StaticParameter -> true
          Just (AliasBody _ _ _ level _) -> level > 0
          _ -> false) slots
        onlyModuleScope = onlyLocalScope || A.all (\slot ->
          CU.take 8 slot.name /= "#global#" && not (memberDef ("#global#" <> slot.name) env.defs) &&
          case lookupDef slot.name env.defs of
            Just (Parameter _) -> true
            Just StaticParameter -> true
            Just (AliasBody _ _ _ level _) -> level >= 0
            _ -> false) slots
        isAtomicNoSubst = case _ of
          TString -> true
          TNumber -> true
          TBoolean -> true
          TVoid -> true
          TUndefined -> true
          TNull -> true
          TAny -> true
          TUnknown -> true
          TNever -> true
          TSymbol -> true
          TBigInt -> true
          TInfer -> true
          TLiteral _ _ -> true
          TUnique _ _ -> true
          TEnumMember _ _ _ _ -> true
          TNonPrimitive -> true
          TNonNullUnknown -> true
          _ -> false
        isClassRuntimeBinding b =
          b.storage == "this" || b.storage == "super" || b.storage == "new.target" || b.storage == "computed-this"
        thisQueryKey = queryKey "this"
        mapBoundsChanged sub ns =
          if A.all (\n -> isAtomicNoSubst n.constraint && isAtomicNoSubst n.defaultType) ns
          then { mapped: ns, changed: false }
          else
            let mapped = map (mapBound sub) ns
                unchanged i
                  | i >= A.length ns = true
                  | otherwise = case A.index ns i, A.index mapped i of
                      Just a, Just b -> sameTypeRef a.constraint b.constraint && sameTypeRef a.defaultType b.defaultType && unchanged (i + 1)
                      _, _ -> false
            in { mapped, changed: not (unchanged 0) }
        -- Reserve the new spelling for nested binders too. A private
        -- prefix keeps the original spelling visible in diagnostics.
        retain prior slot =
          let reservedNames = Map.insert (privateName slot.key) StaticParameter prior
          in case lookupDef slot.name prior of
            Just original -> Map.insert slot.saved original reservedNames
            Nothing -> reservedNames
        batched = renameCapturedBatch hidden \enterFast ->
          let updateValue b =
                if (onlyLocalScope && b.level <= 0 || onlyModuleScope && b.level < 0) && not (isClassRuntimeBinding b) then Nothing
                else if sameTypeRef b.ty b.declared then
                  if isAtomicNoSubst b.ty then Nothing
                  else
                    let t' = enterFast b.ty
                    in if sameTypeRef t' b.ty then Nothing else Just (b { ty = t', declared = t' })
                else
                  let t1 = if isAtomicNoSubst b.ty then b.ty else enterFast b.ty
                      t2 = if isAtomicNoSubst b.declared then b.declared else enterFast b.declared
                  in if sameTypeRef t1 b.ty && sameTypeRef t2 b.declared then Nothing
                     else Just (b { ty = t1, declared = t2 })
              updateDefinition k d = case d of
                StaticParameter -> Nothing
                Parameter constraint ->
                  if isAtomicNoSubst constraint then Nothing
                  else
                    let c' = enterFast constraint
                    in if sameTypeRef c' constraint then Nothing else Just (Parameter c')
                AliasBody ns body pos level iface ->
                  if onlyLocalScope && level <= 0 && k /= thisQueryKey then Nothing
                  else if onlyModuleScope && level < 0 && k /= thisQueryKey && CU.take 8 k /= "#global#" then Nothing
                  else if A.null ns then
                    if isAtomicNoSubst body then Nothing
                    else
                      let b' = enterFast body
                      in if sameTypeRef b' body then Nothing else Just (AliasBody ns b' pos level iface)
                  else if A.all (\slot -> A.any (\n -> n.name == slot.name) ns) slots then Nothing
                  else
                    let shadows = A.any (\n -> Map.member n.name hidden) ns
                        outside = if shadows then renameCaptured (foldl (\table n -> Map.delete n.name table) hidden ns) else enterFast
                        nsRes = mapBoundsChanged outside ns
                        b' = if isAtomicNoSubst body then body else outside body
                    in if not nsRes.changed && sameTypeRef b' body then Nothing
                       else Just (AliasBody nsRes.mapped b' pos level iface)
              uDefs = if onlyLocalScope then
                  let keys = Set.insert thisQueryKey env.localDefs
                  in foldl (\m k -> case lookupDef k m of
                       Just d -> case updateDefinition k d of
                         Just d' -> Map.insert k d' m
                         Nothing -> m
                       Nothing -> m) env.defs keys
                else foldlWithIndex (\k m d -> case updateDefinition k d of
                       Just d' -> Map.insert k d' m
                       Nothing -> m) env.defs env.defs
              uValues = if onlyLocalScope then env.values
                else foldlWithIndex (\k m b -> case updateValue b of
                       Just b' -> Map.insert k b' m
                       Nothing -> m) env.values env.values
              uLocals = foldlWithIndex (\k m b -> case updateValue b of
                     Just b' -> Map.insert k b' m
                     Nothing -> m) env.locals env.locals
          in { defs: uDefs, values: uValues, locals: uLocals }
        defs = foldl retain batched.defs slots
        updatedValues = batched.values
        updatedLocals = batched.locals
        nextLocalDefs = foldl (\s slot -> Set.insert slot.saved s) env.localDefs slots
        rename p = case A.find (\slot -> slot.name == p.name) slots of
          Just slot -> (mapBound exit p) { name = slot.key }
          Nothing -> mapBound exit p
        -- If the signature never refers to an outer binding, the
        -- local spelling can survive unchanged in the declaration file.
        -- A surrounding function may still need its fresh name after
        -- this function returns. Keep that spelling reserved too.
        pending = A.any (\slot -> memberDef (privateName slot.name) env.defs) slots
        captured n = A.any (\slot -> slot.saved == n) slots
        leave ns ps ret =
          let signature = TFunction ns ps ret
          in if pending || mayReferTo captured signature
               then TFunction (map rename ns) (map (\p -> p { ty = exit p.ty }) ps) (exit ret)
               else signature
    in { env: env { defs = defs, localDefs = nextLocalDefs, values = updatedValues, locals = updatedLocals }, enter, leave }
  where
  privateName key = "#captured#" <> key
  reserved key = memberDef key env.defs || memberDef (privateName key) env.defs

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
      retain from to defs = case lookupDef from defs of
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
      localDefs = if env.level > 0 then Set.insert (queryKey saved) env.localDefs else env.localDefs
  in env { defs = defs, localDefs = localDefs, values = map binding env.values, locals = map binding env.locals, cold = env.cold { enumCaptured = true } }

-- Prebind both namespaces. An unevaluated lexical binding shadows outer
-- declarations even before execution reaches the declaration.
hoist :: Context -> Array Stmt -> Scope
hoist = hoistWith false

hoistWith :: Boolean -> Context -> Array Stmt -> Scope
hoistWith skipInstance = hoistWithLazy skipInstance false

hoistWithLazy :: Boolean -> Boolean -> Context -> Array Stmt -> Scope
hoistWithLazy skipInstance lazyClass env statements =
  let res = hoistWithFlags skipInstance lazyClass env statements
  in { env: res.env, errors: res.errors }

hoistWithFlags :: Boolean -> Boolean -> Context -> Array Stmt -> { env :: Context, errors :: Array Diagnostic, hasInferredVar :: Boolean }
hoistWithFlags skipInstance lazyClass env statements
  | A.null statements = { env, errors: [], hasInferredVar: false }
  | otherwise =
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
      nStmts = A.length statements
      atFnLevel = env.level == env.cold.fnLevel
      go i curEnv curErrs hasInf hasNonIface nonFnCol
        | i >= nStmts = { env: curEnv, errors: curErrs, hasInferredVar: hasInf, hasLocalNonIface: hasNonIface, nonFnCollision: nonFnCol }
        | otherwise = case A.index statements i of
            Nothing -> { env: curEnv, errors: curErrs, hasInferredVar: hasInf, hasLocalNonIface: hasNonIface, nonFnCollision: nonFnCol }
            Just stmt -> case stmt of
              Expression _ -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Return _ _ -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Throw _ -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Jump _ _ _ -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Block _ | not atFnLevel -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              If _ _ _ | not atFnLevel -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Labelled _ _ _ | not atFnLevel -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Switch _ _ | not atFnLevel -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Try _ _ _ | not atFnLevel -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              Loop _ _ _ _ | not atFnLevel -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              ForEach _ _ _ _ _ _ _ | not atFnLevel -> go (i + 1) curEnv curErrs hasInf hasNonIface nonFnCol
              _ ->
                let nextRes = declare canLazyCls { env: curEnv, errors: curErrs } hasInf stmt
                    nextScope = nextRes.scope
                    hasNonIface' = hasNonIface || case stmt of
                      Alias _ _ _ _ false -> true
                      Class _ -> true
                      _ -> false
                    nonFnCol' = nonFnCol || case stmt of
                      Function _ name _ _ _ spec _ | not spec.overload && not (Map.member name overloads.groups) ->
                        case findValue name nextScope.env of
                          Just b -> b.level == nextScope.env.level && b.storage /= "function"
                          Nothing -> false
                      _ -> false
                in go (i + 1) nextScope.env nextScope.errors nextRes.hasInfVar hasNonIface' nonFnCol'
      accFinal = go 0 env overloads.errors false false false
      -- Duplicate function implementations still trigger TS2393 even when an
      -- earlier non-function binding (e.g. var) already triggered TS2300.
      extraImpls = if not accFinal.nonFnCollision then [] else
        let fnGroups = foldl (\acc s -> case s of
              Function at name _ _ _ spec _ | not spec.overload && not (Map.member name overloads.groups) ->
                Map.insertWith (flip (<>)) name [at] acc
              _ -> acc) Map.empty statements
        in foldlWithIndex (\name errs sites ->
          if A.length sites > 1 then case findValue name accFinal.env of
            Just b | b.level == accFinal.env.level && b.storage /= "function" ->
              errs <> map (\pos -> diagnostic pos 2393 "Duplicate function implementation.") sites
            _ -> errs
          else errs) [] fnGroups
      qIssues = queryIssuesWith accFinal.hasLocalNonIface accFinal.env statements
      allErrors =
        let e1 = if A.null extraImpls then accFinal.errors else accFinal.errors <> extraImpls
        in if A.null qIssues then e1 else e1 <> qIssues
  in { env: accFinal.env, errors: allErrors, hasInferredVar: accFinal.hasInferredVar }
  where
  overloads = Overloads.collect statements
  publish scope name at signatures
    | signatures.first /= at = scope
    | otherwise = case A.uncons signatures.positions of
        Nothing -> scope
        Just {head, tail} ->
          let declared = symbol scope head "function" name signatures.public true
              shared = case findValue name declared.env of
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
  aliasConflict ctx name first at = case findValue name ctx of
    Just old | old.at == first -> enumConflict first at <> map enumError old.repeated
    _ -> enumConflict first at
  enumAt ctx pos name = case findValue name ctx of
    Just old -> old.at == pos && isEnum old.storage
    _ -> false

  declare canLazyCls scope hasInfVar stmt = case stmt of
    Alias at name names { at: annotation, ty: body } isInterface ->
      let define params ty = Map.insert name (AliasBody params ty at scope.env.level isInterface) scope.env.defs
          trackDef ctx = if ctx.level > 0 && not (Set.member name ctx.localDefs) then ctx { localDefs = Set.insert name ctx.localDefs } else ctx
          prior = Map.lookup name scope.env.defs
          sc = case prior of
            Just (AliasBody [] (TUnion previous) _ level false)
              | scope.env.level > 0, level < scope.env.level, annotation == at
              , Just (TEnumMember _ _ _ _) <- A.head previous ->
                  let outer = captureEnum scope.env name at
                      entry = AliasBody names body at scope.env.level false
                  in scope { env = trackDef (outer { defs = Map.insert name entry outer.defs }) }
            -- The synthetic enum alias and its annotation both point at the
            -- name. Keep the first location for early reads and export it once.
            Just (AliasBody [] (TUnion previous) pos level false)
              | level == scope.env.level, annotation == at, TUnion current <- body
              , enumAt scope.env pos name ->
                  let entry = AliasBody [] (TUnion (previous <> current)) pos level false
                  in scope { env = trackDef (scope.env { defs = Map.insert name entry scope.env.defs }) }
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
                in { errors: errors <> issues, env: trackDef (scope.env { defs = Map.insert name entry scope.env.defs }) }
              else scope { errors = scope.errors <> [duplicate pos name, duplicate at name] }
            _ -> scope { env = trackDef (scope.env { defs = define names (if isInterface then ownSignaturesFirst body else body) }) }
      in { scope: sc, hasInfVar }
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
          sc = { errors: scope.errors <> clash
               , env: if A.null clash then
                        if canLazyCls cls scope.env then defineClassLazy scope.env cls
                        else defineClassWith skipInstance scope.env cls cls.ambient
                      else if A.all (\d -> d.code == 2813 || d.code == 2814) clash then
                        let defined = if canLazyCls cls scope.env then defineClassLazy scope.env cls
                                      else defineClassWith skipInstance scope.env cls cls.ambient
                        in case findValue cls.name scope.env, findValue cls.name defined of
                          Just old, Just cur ->
                            let mergedTy = case cur.ty, Values.merge (TObject []) old.ty of
                                  TObject earlier, TObject calls -> TObject (earlier <> calls)
                                  _, _ -> Values.merge cur.ty old.ty
                            in put defined cls.name (cur { ty = mergedTy, declared = mergedTy })
                          _, _ -> defined
                      else scope.env }
      in { scope: sc, hasInfVar }
    Function at name names ps result spec _ ->
      let sc = case Map.lookup name overloads.groups of
            Just signatures -> publish scope name at signatures
            _ -> symbol scope at "function" name (provisional spec.signature names ps result) true
      in { scope: sc, hasInfVar }
    Destructure storage pattern _ _
      | storage == "var" && scope.env.level /= scope.env.cold.fnLevel -> { scope, hasInfVar }
      | otherwise ->
          { scope: foldl (\s b -> symbol s b.at storage b.name TInfer false) scope (bindings pattern)
          , hasInfVar: hasInfVar || (storage == "var" && scope.env.level == scope.env.cold.fnLevel) }
    Var at storage name ty value
      -- Handle both ambient cases here. A fall-through pattern guard
      -- would retain the old persistent scope on every ordinary insertion.
      | isEnum storage -> case findValue name scope.env of
          Just old | old.level == scope.env.level, isEnum old.storage
                   , TObject earlier <- old.ty, TObject fields <- ty ->
            let merged = TObject (earlier <> fields)
            in { scope: scope { env = put scope.env name (old { ty = merged, declared = merged, repeated = A.snoc old.repeated at }) }, hasInfVar }
          _ | A.any (\d -> d.at == at && d.code == 2567) scope.errors -> { scope, hasInfVar }
          _ -> { scope: symbol scope at storage name ty true, hasInfVar }
      | storage == "ambient-fn" -> case Map.lookup name overloads.groups of
          Just signatures -> { scope: publish scope name at signatures, hasInfVar }
          Nothing -> { scope: symbol scope at storage name ty true, hasInfVar }
      | storage == "var" && scope.env.level /= scope.env.cold.fnLevel -> { scope, hasInfVar }
      | TInfer <- ty, Just Implicit.Scalar <- Implicit.evolving storage value ->
          let ctx = scope.env
              initialized = case value of
                Missing _ -> false
                _ -> true
              implicit = Map.insert name { at, initialized } ctx.cold.implicit
          in { scope: symbol (scope { env = ctx { cold = ctx.cold { implicit = implicit } } }) at storage name ty false
             , hasInfVar: hasInfVar || (storage == "var" && scope.env.level == scope.env.cold.fnLevel) }
      | storage == "const", TInfer <- ty, Arrow _ _ _ _ _ _ <- value ->
          let ctx = scope.env
              cold' = ctx.cold
                { expandoCandidates = if ctx.fn > 0 then Set.insert name ctx.cold.expandoCandidates else ctx.cold.expandoCandidates
                , expandoConstArrows = Set.insert at ctx.cold.expandoConstArrows }
          in { scope: symbol (scope { env = ctx { cold = cold' } }) at storage name ty false, hasInfVar }
      | fixedBinding scope.env storage ty value ->
          { scope: symbol scope at storage name ty true
          , hasInfVar: hasInfVar || (storage == "var" && inferred ty && scope.env.level == scope.env.cold.fnLevel) }
      | otherwise ->
          { scope: symbol scope at storage name ty (A.elem storage ["ambient", "ambient-let", "ambient-var"])
          , hasInfVar: hasInfVar || (storage == "var" && inferred ty && scope.env.level == scope.env.cold.fnLevel) }
    Block _ | scope.env.level == scope.env.cold.fnLevel -> hoistVars
    If _ _ _ | scope.env.level == scope.env.cold.fnLevel -> hoistVars
    Labelled _ _ _ | scope.env.level == scope.env.cold.fnLevel -> hoistVars
    Switch _ _ | scope.env.level == scope.env.cold.fnLevel -> hoistVars
    Try _ _ _ | scope.env.level == scope.env.cold.fnLevel -> hoistVars
    Loop _ _ _ _ | scope.env.level == scope.env.cold.fnLevel -> hoistVars
    ForEach _ _ _ _ _ _ _ | scope.env.level == scope.env.cold.fnLevel -> hoistVars
    _ -> { scope, hasInfVar }
    where
    hoistVars = foldVars (\acc at name ty ->
      { scope: symbol acc.scope at "var" name ty false
      , hasInfVar: acc.hasInfVar || inferred ty }) { scope, hasInfVar } stmt

  classAt ctx pos name = case findValue name ctx of
    Just old -> old.at == pos && (old.storage == "class" || old.storage == "ambient-class")
    _ -> false

  conflicts ctx at storage name = conflictWith (findValue name ctx) ctx at storage name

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
    let prior = if scope.env.level > 0 then Map.lookup name scope.env.locals
                else findValueIn scope.env.locals scope.env.values name
    in case prior of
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
foldVarsArr :: forall a. (a -> Int -> String -> Type -> a) -> a -> Array Stmt -> Int -> Int -> a
foldVarsArr add state stmts i n
  | i >= n = state
  | otherwise = case A.index stmts i of
      Just s -> foldVarsArr add (foldVars add state s) stmts (i + 1) n
      Nothing -> state

foldVarsClauses :: forall a r. (a -> Int -> String -> Type -> a) -> a -> Array { body :: Array Stmt | r } -> Int -> Int -> a
foldVarsClauses add state clauses i n
  | i >= n = state
  | otherwise = case A.index clauses i of
      Just clause -> foldVarsClauses add (foldVarsArr add state clause.body 0 (A.length clause.body)) clauses (i + 1) n
      Nothing -> state

foldVarsBindings :: forall a. (a -> Int -> String -> Type -> a) -> a -> Array { at :: Int, name :: String } -> Int -> Int -> a
foldVarsBindings add state bs i n
  | i >= n = state
  | otherwise = case A.index bs i of
      Just b -> foldVarsBindings add (add state b.at b.name TInfer) bs (i + 1) n
      Nothing -> state

foldVars :: forall a. (a -> Int -> String -> Type -> a) -> a -> Stmt -> a
foldVars add state = case _ of
  Destructure "var" pattern _ _ ->
    let bs = bindings pattern
    in foldVarsBindings add state bs 0 (A.length bs)
  Var at "var" name ty _ -> add state at name ty
  Block body -> foldVarsArr add state body 0 (A.length body)
  If _ yes no ->
    let s1 = foldVarsArr add state yes 0 (A.length yes)
    in foldVarsArr add s1 no 0 (A.length no)
  Labelled _ _ nested -> foldVars add state nested
  Switch _ clauses -> foldVarsClauses add state clauses 0 (A.length clauses)
  Try body handler cleanup ->
    let attempt = foldVarsArr add state body 0 (A.length body)
        caught = case handler of
          Just h -> foldVarsArr add attempt h.body 0 (A.length h.body)
          Nothing -> attempt
    in foldVarsArr add caught cleanup 0 (A.length cleanup)
  Loop init _ _ body ->
    let s1 = foldVarsArr add state init 0 (A.length init)
    in foldVarsArr add s1 body 0 (A.length body)
  ForEach _ _ _ _ declarations _ body ->
    let s1 = foldVarsArr add state declarations 0 (A.length declarations)
    in foldVarsArr add s1 body 0 (A.length body)
  _ -> state

-- Only a declaration in the same function can finish the prebound var.
-- Conditional branches contribute types even when they may never execute.
carryVars :: Context -> Context -> Boolean -> Stmt -> Context
carryVars outer inner definite = foldVars carry outer
  where
  carry ctx at name _ = case findValue name ctx, findValue name inner of
    Just old, Just b | old.at == at && b.at == at ->
      put ctx name (b { assigned = old.assigned || (definite && b.assigned) })
    _, _ -> ctx

variable :: Context -> Int -> String -> String -> Type -> Boolean -> Scope
variable = declareVariable true FixedLiteral

declareVariable :: Boolean -> LiteralOrigin -> Context -> Int -> String -> String -> Type -> Boolean -> Scope
declareVariable explicit origin env at storage name ty assigned
  | storage == "var" || storage == "ambient-var" = case findValue name env of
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
  let env = if outer.fn > 0 && hasValue "new.target" outer then deleteSpecial "new.target" outer else outer
  in if method then bind env at "arguments" "arguments" (Library.reference "IArguments") true
     else if hasValue "arguments" env then bind env at "class-arguments" "arguments" TAny true
     else env

missingValue :: Context -> Int -> String -> Diagnostic
missingValue env at name
  | A.elem name ["any", "string", "number", "bigint", "boolean", "never", "unknown"] ||
    name /= "default" && Map.member name env.defs =
      diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here.")
  -- Instance members are visible through lexical arrows, but a
  -- nested ordinary function no longer has the class receiver.
  | env.cold.className /= "", Just self <- findValue "this" env
  , Just fields <- fieldsOf env.defs self.ty
  , not (A.any isClassKey fields), Just _ <- fieldNamed name fields =
      diagnostic at 2663 ("Cannot find name '" <> name <> "'. Did you mean the instance member 'this." <> name <> "'?")
  | env.cold.className /= "", Just cls <- findValue env.cold.className env
  , Just fields <- fieldsOf env.defs cls.ty, Just _ <- fieldNamed name fields =
      diagnostic at 2662 ("Cannot find name '" <> name <> "'. Did you mean the static member '" <> env.cold.className <> "." <> name <> "'?")
  | env.cold.suppressSuggestions = unknownName at name
  | otherwise =
      let baseKeys = Set.union (Map.keys env.locals) (Map.keys env.values)
          locals = if Map.isEmpty env.cold.ambientValues then baseKeys
                   else Set.union baseKeys (Map.keys env.cold.ambientValues)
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
lookupValue suggest env at name = case findValue name env of
  Just b
    | b.assigned
    , (case b.arrayState of
        Ordinary -> true
        _ -> false)
    , not (inferred b.ty)
    , (case b.ty of
        TNamed _ "@unresolved" _ -> false
        _ -> true)
    , (if b.storage == "this" then true
       else if b.storage == "const" || b.storage == "parameter" || b.storage == "let" then
         not (isAny b.ty) &&
           ((b.fn == env.fn && at >= b.at && env.initializing /= b.at && Set.isEmpty env.cold.initializingSet)
            || (b.fn /= env.fn && Map.isEmpty env.cold.implicit))
       else if b.storage == "import" then
         not (possible b.declared) && (b.fn == env.fn || Map.isEmpty env.cold.implicit)
       else if b.storage == "ambient-var" || b.storage == "ambient-fn" || b.storage == "ambient-class"
            || b.storage == "ambient" || b.storage == "outer" || b.storage == "function" then
         b.fn == env.fn || Map.isEmpty env.cold.implicit
       else false) -> ok b.ty
  Just b | b.storage == "new.target", TQuery site owner [] <- b.ty
    , Just shadow <- findValue owner env, shadow.at /= site -> ok b.declared
  Just b | b.storage == "umd" ->
    { ty: b.ty, errors: [umdAccess at name] }
  Just b | TNamed _ "@unresolved" _ <- b.ty -> ok TInfer
  Just b | b.storage == "class-arguments" ->
    invalid (diagnostic at 2815 "'arguments' cannot be referenced in property initializers or class static initialization blocks.")
  Nothing -> case name of
    "undefined" -> ok TUndefined
    "new.target" -> invalid (diagnostic at 17013 "Meta-property 'new.target' is only allowed in the body of a function declaration, function expression, or constructor.")
    "this" | env.fn > 0 -> invalid (diagnostic at 2683 "'this' implicitly has type 'any' because it does not have a type annotation.")
    "super" -> invalid (diagnostic at 2660 "'super' can only be referenced in members of derived classes or object literal expressions.")
    _ | Just (AliasBody _ _ _ level _) <- Map.lookup ("@namespace#" <> name) env.defs, not (memberDef (queryKey name) env.defs) ->
      case level < 0, Library.global name of
        true, Just ty -> ok ty
        _, _ -> invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
    _ | Map.member ("@namespace#" <> name) env.defs && not (memberDef (queryKey name) env.defs) ->
      invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
    _ | Map.member ("@aliasType#" <> name) env.defs ->
      invalid (diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here."))
    _ | Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) <- lookupDef name env.defs, not (memberDef (queryKey name) env.defs) ->
      invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
    _ | Map.member ("@typeExport#" <> name) env.defs ->
      invalid (diagnostic at 1362 ("'" <> name <> "' cannot be used as a value because it was exported using 'export type'."))
    _ | memberDef (queryKey name) env.defs ->
      invalid (diagnostic at 1361 ("'" <> name <> "' cannot be used as a value because it was imported using 'import type'."))
    "arguments" | env.cold.className /= "" ->
      let owner = if A.head (split (Pattern "#") env.cold.className) == Just "" then "this.constructor" else env.cold.className
      in invalid (diagnostic at 2662 ("Cannot find name 'arguments'. Did you mean the static member '" <> owner <> ".arguments'?"))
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
  | otherwise = if Map.isEmpty table then env else case Map.lookup name table of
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
            select ctx sibling = case findValue sibling.name ctx of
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
  go (Identifier at name) | Just b <- findValue name env, not (beforeDeclaration env at b) =
    Just (Root name b.at)
  go (Identifier _ "globalThis") | not (hasValue "globalThis" env) =
    Just (Root "globalThis" (-2))
  go (Binary _ _ "," _ right) = go right
  go (Unary _ "nonNull" value) = go value
  go (Optional value) = go value
  go (Chain _ _ value) = go value
  go (Member _ owner name) = map (flip Fixed name) (go owner)
  go (Index _ owner key) | Just path <- go owner = case key of
    Literal _ raw TString -> Just (Fixed path (unquote raw))
    Literal _ raw TNumber -> Just (Fixed path raw)
    Identifier at name | Just b <- findValue name env, not (beforeDeclaration env at b) ->
      case resolve env.defs b.ty of
        TLiteral raw _ | b.storage == "const" || b.storage == "ambient" || b.storage == "import" -> Just (Fixed path (unquote raw))
        TEnumMember _ _ { literal: Just raw } _ | b.storage == "const" || b.storage == "ambient" || b.storage == "import" -> Just (Fixed path (unquote raw))
        _ | b.storage == "const" || b.storage == "ambient" || b.storage == "import" ||
            ((b.storage == "let" || b.storage == "parameter") && not (Map.member b.at env.cold.lastWrites)) ->
              Just (Dynamic path name b.at)
        _ -> Nothing
    Member _ (Identifier _ name) prop | Just b <- findValue name env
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
  | not (A.null env.reads)
  , A.null value.errors || (not (isAny value.ty) && A.all (\d -> A.elem d.code [18047, 18048, 18049, 2531, 2532, 2533]) value.errors)
  , Just path <- accessPath env expr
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
pathType = pathTypeWith true

pathTypeWith :: Boolean -> Context -> AccessPath -> Maybe Type
pathTypeWith useReads env path =
  if useReads && not (A.null env.reads) then
    case A.find (\g -> g.path == path) env.reads of
      Just fact -> Just fact.ty
      Nothing -> pathTypeMiss useReads env path
  else pathTypeMiss useReads env path

pathTypeMiss :: Boolean -> Context -> AccessPath -> Maybe Type
pathTypeMiss useReads env = case _ of
  Root name at | Just b <- findValue name env, b.at == at -> Just b.ty
  Root "globalThis" (-2) | not (hasValue "globalThis" env) -> Just (TQuery (-2) "globalThis" [])
  Fixed parent name -> case pathTypeWith useReads env parent of
    Just owner -> readFixedOwner env owner name
    Nothing -> Nothing
  Dynamic parent name at | Just b <- findValue name env, b.at == at ->
    case pathTypeWith useReads env parent of
      Just owner -> case indexedDomain env owner b.ty of
        Just ty -> Just ty
        Nothing -> readDynamicOwner env owner (apparent env.defs b.ty)
      Nothing -> Nothing
  _ -> Nothing

readFixedOwner :: Context -> Type -> String -> Maybe Type
readFixedOwner env owner name =
  let present _ = case apparent env.defs owner of
        TUnion arms -> TUnion (A.filter (not <<< nullish env.defs) arms)
        t -> t
      litKey _ = TLiteral (show name) TString
  in if CU.take 1 name == "#" then
       case fieldsOf env.defs (present unit) of
         Just fs ->
           let visible f = f.name == name && privateField f && case f.kind, A.find (\m -> m.name == name) env.cold.privateNames of
                 ClassProperty cls _ _, Just m -> cls == m.owner
                 _, _ -> false
           in map (\f -> optional f.optional f.ty) (A.find visible fs)
         Nothing -> Nothing
     else
       let readArm arm = case readMemberField env.defs name arm of
             Just f -> Just (optional f.optional f.ty)
             Nothing -> project (resolve env.defs) (apparent env.defs arm) (litKey unit)
       in case owner of
         obj@(TObject fs) | not (hasComputedObj obj fs) -> case readFieldObj obj name fs of
           Just f -> Just (optional f.optional f.ty)
           Nothing -> project (resolve env.defs) owner (litKey unit)
         _ -> case resolve env.defs owner of
           TNull -> Nothing
           TUndefined -> Nothing
           TUnion arms ->
             let nonNullArms = A.filter (not <<< nullish env.defs) arms
                 vals = A.mapMaybe readArm nonNullArms
             in if not (A.null nonNullArms) && A.length vals == A.length nonNullArms
                then Just (union vals)
                else project (resolve env.defs) (present unit) (litKey unit)
           _ -> case readArm owner of
             Just t -> Just t
             Nothing -> case apparent env.defs owner of
               TUnion arms -> project (resolve env.defs) (TUnion (A.filter (not <<< nullish env.defs) arms)) (litKey unit)
               _ -> Nothing

readDynamicOwner :: Context -> Type -> Type -> Maybe Type
readDynamicOwner env owner key = case key of
  TLiteral raw TString -> readFixedOwner env owner (unquote raw)
  _ ->
    let present = case apparent env.defs owner of
          TUnion arms -> TUnion (A.filter (not <<< nullish env.defs) arms)
          t -> t
    in project (resolve env.defs) present key

remember :: Context -> AccessPath -> Type -> Context
remember env path ty =
  let reads =
        if A.null env.reads then [{ path, ty }]
        else if not (A.any (\g -> g.path == path) env.reads) then A.cons { path, ty } env.reads
        else A.cons { path, ty } (A.filter (\g -> g.path /= path) env.reads)
      -- Qualified typeof queries read the same guarded property as
      -- expressions. Only materialize an updated shape for queried roots.
      replace t keys = case A.uncons keys of
        Nothing -> ty
        Just {head,tail} ->
          let nonNull = case resolve env.defs t of
                TUnion arms -> union (A.filter (not <<< nullish env.defs) arms)
                other -> other
          in case fieldsOf env.defs nonNull of
            Just fields ->
              let update f = if f.name == head && (isNamed f || case f.kind of
                    MethodKey -> true
                    _ -> false)
                    then f { ty = replace f.ty tail, optional = false } else f
              in TObject (map update fields)
            _ -> t
      refresh (Fixed parent key) keys = refresh parent (A.cons key keys)
      refresh (Root name site) keys | Set.member name env.cold.queries
        , Just (AliasBody ps t at level own) <- lookupDef (queryKey name) env.defs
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
          , Just b <- findValue name env, b.at == site =
            Map.insert (queryKey name) (AliasBody [] b.ty site b.level false) defs
        reset defs _ = defs
        fresh = foldl (\defs g -> reset defs g.path) env.defs env.reads
    in foldl (\ctx g -> remember ctx g.path g.ty) (env { reads = [], defs = fresh }) (A.reverse kept)

-- Writing a prefix invalidates its descendants, not its receiver.
-- A dynamic index can denote any fixed key on the same object.
forgetRead :: Context -> Expr -> Context
forgetRead env _ | A.null env.reads && Map.isEmpty env.aliases && Map.isEmpty env.cold.tagAliases = env
forgetRead env expr =
  let overlaps (Dynamic p _ _) (Fixed q _) = p == q
      overlaps (Fixed p _) (Dynamic q _ _) = p == q
      overlaps (Dynamic p _ _) (Dynamic q _ _) = p == q
      overlaps a b = a == b
      touches written path = overlaps written path || case path of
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
      wp = writePath expr
      nextAliases = if Map.isEmpty env.aliases then env.aliases else case wp of
        Just path -> Map.filter (\entry -> not (A.any (touches path) entry.deps)) env.aliases
        Nothing -> env.aliases
      nextTags = if Map.isEmpty env.cold.tagAliases then env.cold.tagAliases else case wp of
        Just path -> Map.filter (\tagPath -> not (touches path tagPath)) env.cold.tagAliases
        Nothing -> env.cold.tagAliases
      nextReads = if A.null env.reads then env
                  else case wp of
                    Just path -> retainReads env (A.filter (\g -> not (touches path g.path)) env.reads)
                    Nothing -> env
      nextCold = if Map.isEmpty env.cold.tagAliases then nextReads.cold
                 else nextReads.cold { tagAliases = nextTags }
  in nextReads { aliases = nextAliases, cold = nextCold }

-- TS 4.4 aliased conditions: remember a const initialized to a narrowing
-- expression (boolean comparison, logical combination, type predicate call,
-- or optional chain) when all referenced root variables are immutable.
recordAlias :: Context -> Int -> Expr -> Type -> Context
recordAlias env at expr ty =
  let hasOptional = case _ of
        Optional _ -> true
        Chain _ _ inner -> hasOptional inner
        Member _ o _ -> hasOptional o
        Index _ o _ -> hasOptional o
        Call _ f _ _ -> hasOptional f
        Unary _ "nonNull" inner -> hasOptional inner
        _ -> false
      isAliasExpr = case expr, ty of
        Call _ _ _ _, TPredicate _ _ _ false _ -> true
        Chain _ _ inner, _ -> hasOptional inner
        Binary _ _ op _ _, _ -> A.elem op ["&&", "||", "===", "!==", "==", "!=", "in", "instanceof"]
        Unary _ "!" _, _ -> true
        _, _ -> false
      pred = case expr, ty of
        Call _ _ _ _, TPredicate _ _ _ false _ -> Just ty
        _, _ -> Nothing
      immutableRoot (Root name site)
        | name == "this" = true
        | Just b <- findValue name env, b.at == site =
            b.storage == "const" || b.storage == "function" || b.storage == "class"
              || b.storage == "ambient" || b.storage == "ambient-var" || b.storage == "ambient-let"
              || b.storage == "ambient-class" || b.storage == "ambient-fn" || b.storage == "import"
              || b.storage == "let" || b.storage == "var" || b.storage == "parameter" || b.storage == "catch"
        | otherwise = false
      immutableRoot (Fixed parent _) = immutableRoot parent
      immutableRoot (Dynamic parent n site) = immutableRoot parent && immutableRoot (Root n site)
      collectDeps d e acc
        | d >= 12 = { ok: false, deps: acc }
        | otherwise = case accessPath env e of
            Just p ->
              if immutableRoot p then { ok: true, deps: A.snoc acc p }
              else { ok: false, deps: acc }
            Nothing -> case e of
              Binary _ _ _ a b ->
                let r1 = collectDeps (d + 1) a acc
                in if r1.ok then collectDeps (d + 1) b r1.deps else r1
              Unary _ _ inner -> collectDeps (d + 1) inner acc
              Chain _ _ inner -> collectDeps (d + 1) inner acc
              Optional inner -> collectDeps (d + 1) inner acc
              Member _ o _ -> collectDeps (d + 1) o acc
              Index _ o k ->
                let r1 = collectDeps (d + 1) o acc
                in if r1.ok then collectDeps (d + 1) k r1.deps else r1
              Call _ fn _ args ->
                let r1 = collectDeps (d + 1) fn acc
                in if not r1.ok then r1
                   else foldl (\st a -> if st.ok then collectDeps (d + 1) a st.deps else st) r1 args
              Literal _ _ _ -> { ok: true, deps: acc }
              _ -> { ok: true, deps: acc }
  in if not isAliasExpr then env
     else
       let res = collectDeps 0 expr []
       in if res.ok && not (A.null res.deps)
          then env { aliases = Map.insert at { expr, predicate: pred, deps: res.deps } env.aliases }
          else env

-- An unannotated const can preserve the link from a literal tag to
-- its owner. Store the declaration site, not the spelling. Keep tag
-- aliases separate from guarded reads so readonly reads do not disable
-- the empty-reads fast path across the function body.
aliasTag :: Context -> Int -> Expr -> Context
aliasTag env at expr = case accessPath env expr of
  Just path@(Fixed parent prop) | stable parent, Just owner <- pathType env parent ->
    let isPrivate = CU.take 1 prop == "#"
        isReadonlyField = not isPrivate && case readMemberField env.defs prop owner of
          Just f -> isReadonly f
          Nothing -> false
        propTy _ =
          let fromReads = if A.null env.reads then Nothing else map _.ty (A.find (\g -> g.path == path) env.reads)
          in case fromReads of
            Just t -> Just t
            Nothing -> readFixedOwner env owner prop
        isPrivateReadonly _ = isPrivate && isJust (propTy unit) && case readMemberField env.defs prop owner of
          Just f -> isReadonly f
          Nothing -> false
        isDiscriminant _ = case apparent env.defs owner of
          TUnion _ -> case propTy unit of
            Just ty -> case resolve env.defs ty of
              TUnion tags -> A.any unitType tags
              _ -> false
            Nothing -> false
          _ -> false
    in if isReadonlyField || isPrivateReadonly unit || isDiscriminant unit
       then env { cold = env.cold { tagAliases = Map.insert at path env.cold.tagAliases } }
       else env
  _ -> env
  where
  stable (Root name site) | Just b <- findValue name env, b.at == site =
    b.storage == "const" || b.storage == "import" || name == "this" || not (Map.member site env.cold.lastWrites)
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
    case findValue name env, Map.lookup name env.defs of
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
  let stripNull t = case resolve env.defs t of
        TUnion xs -> case A.filter (not <<< nullish env.defs) xs of
          [] -> TNever
          kept -> union kept
        _ -> if nullish env.defs t then TNever else t
      select t = case classReference env t of
        Just cls | derivedClass env cls site -> if positive then t else TNever
        Just cls | positive && derivedClass env site cls -> target
        _ -> if positive then TNever else t
      -- Test a constrained parameter against the actual instantiated
      -- classes in its bound before falling back to the constructor.
      related d t
        | d >= 8 = select t
        | otherwise = case resolve env.defs t of
          TNamed _ n [] | Just (Parameter _) <- Map.lookup n env.defs ->
            let retain ty = case select ty of
                  TNever -> TNever
                  narrowed | sameType narrowed t -> t
                  narrowed -> TIntersection [t, narrowed]
            in case apparent env.defs t of
              TUnion choices -> union (map retain choices)
              _ -> retain t
          TIntersection parts
            | Just idx <- A.findIndex (\p -> case resolve env.defs p of
                TUnion _ -> true
                _ -> false) parts
            , Just uPart <- A.index parts idx
            , TUnion uArms <- resolve env.defs uPart ->
              let others = A.take idx parts <> A.drop (idx + 1) parts
                  distArm arm = case related (d + 1) arm of
                    TNever -> TNever
                    kept -> intersectTypes (A.cons kept others)
              in union (map distArm uArms)
          _ -> select t
      arms = case resolve env.defs source of
        TUnion types -> types
        _ -> [source]
      filtered = union (map (related 0) arms)
  in case filtered of
    TNever | positive && (case resolve env.defs source of
      TUndefined -> true
      TNull -> true
      TNever -> true
      _ -> false) -> TNever
    TNever | positive ->
      let nonNull = stripNull source
      in if sameType nonNull TNever then TNever
         else if assignable env.defs target nonNull then target
         else if assignable env.defs nonNull target then nonNull
         else TIntersection [nonNull, target]
    _ -> filtered

-- Each edge sees an independent scope, so a refinement cannot leak into
-- sibling branches or change the declared type in the enclosing scope.
narrow :: Context -> Expr -> Boolean -> Context
narrow env expr positive = narrowBy env expr positive Nothing

excludeCases :: Context -> Expr -> Array Type -> Context
excludeCases env subject tys
  | A.null tys = env
  | otherwise = narrowBy env subject false (Just (union tys))

narrowBy :: Context -> Expr -> Boolean -> Maybe Type -> Context
narrowBy env expr positive predicate = case expr of
  _ | Just target <- predicate -> narrowRefineIn expr predicate env expr positive target
  Chain _ _ inner | positive -> narrowReached env inner
  Unary _ "!" cond -> narrow env cond (not positive)
  Unary _ "nonNull" cond -> narrow env cond positive
  Binary _ _ "in" key subject -> narrowIn env positive key subject
  Binary _ _ "instanceof" subject ctorExpr -> narrowInstanceof env expr positive predicate subject ctorExpr
  Call _ (Member _ (Identifier _ "Error") "isError") _ [subject]
    | not (hasValue "Error" env) -> narrowRefineIn expr predicate env subject positive (Library.reference "Error")
  Binary _ _ op a b | op == "===" || op == "==" || op == "!==" || op == "!=" ->
    narrowEquality env expr positive predicate op a b
  Identifier at name ->
    let f = narrowTruthyAt env positive 0
    in narrowUpdateAliasWithDirect env at name f (narrowDistribute env.defs f)
  Member _ _ _ ->
    let f = narrowTruthyAt env positive 0
    in narrowGuardReadDirectIn env expr f (narrowDistribute env.defs f)
  Index _ _ _ ->
    let f = narrowTruthyAt env positive 0
    in narrowGuardReadDirectIn env expr f (narrowDistribute env.defs f)
  _ | positive -> narrowRefineIn expr predicate env expr false (TUnion [TUndefined, TNull])
  _ -> env

narrowIn :: Context -> Boolean -> Expr -> Expr -> Context
narrowIn env positive key subject =
  let prop = case key of
        Literal _ raw base -> Just (TLiteral raw base)
        Identifier at name -> Just (resolve env.defs (lookupValue false env at name).ty)
        Member _ _ _ -> map (resolve env.defs) (narrowMemberKey env key)
        _ -> Nothing
  in case prop of
    Just k@(TLiteral raw base) | Just path <- accessPath env subject
      , Just source <- pathType env path ->
        let name = unquote raw
            numeric = case base of
              TNumber -> true
              _ -> false
            present arm =
              let builtIn _ = case Library.member (widen (apparent env.defs arm)) name of
                    Just _ -> Just false
                    Nothing -> Nothing
                  indexed = case apparent env.defs arm of
                    TArray _ -> Just true
                    TReadonlyArray _ -> Just true
                    TTuple _ slots -> case tuplePosition k of
                      Just i | Just slot <- A.index slots i
                        , not (A.any restSlot (A.take (i + 1) slots)) -> Just (optionalSlot slot)
                      _ -> Just true
                    _ -> Nothing
              in case fieldsOfMember env.defs name arm of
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
              | A.any known parts = narrowDistribute env.defs (\arm -> if viable arm then arm else TNever) source
              | positive = TIntersection [source, extra]
              | otherwise = source
        in if isAny source then env else case path of
          Root n _ -> narrowUpdateWith env (first subject) n (const narrowed)
          _ -> remember env path narrowed
    Just k@(TUnique _ _) | Just path <- accessPath env subject
      , Just source <- pathType env path ->
        let present arm = case fieldsOf env.defs arm of
              Just fs -> case A.find (\f -> case f.kind of
                  ComputedKey _ q -> sameType (resolve env.defs q) k
                  ComputedMethod q -> sameType (resolve env.defs q) k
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
                    TUnion _ -> narrowDistribute env.defs (\arm -> if viable arm then arm else TNever) source
                    _ | positive ->
                      let kept = A.filter viable parts
                      in if A.null kept then source else TIntersection [source, union kept]
                    _ -> source
              | positive = TIntersection [source, extra]
              | otherwise = source
        in if isAny source then env else case path of
          Root n _ -> narrowUpdateWith env (first subject) n (const narrowed)
          _ -> remember env path narrowed
    _ -> env

narrowInstanceof :: Context -> Expr -> Boolean -> Maybe Type -> Expr -> Expr -> Context
narrowInstanceof env expr positive predicate subject ctorExpr = case narrowCtorValue env ctorExpr of
  Nothing -> env
  Just binding ->
    let actual = Shape.constructorType env.defs binding
        returns (TFunction ns _ target) =
          Just (if A.null ns then target else substitute (signatureBounds ns) target)
        returns _ = Nothing
        canonicalName seen = case _ of
          TNamed _ n _ | not (A.elem n seen) -> case lookupDef n env.defs of
            Just (AliasBody _ (TNamed _ next _) _ _ _) | next /= n ->
              canonicalName (A.cons n seen) (TNamed (-1) next [])
            Just (AliasBody _ _ _ _ _) -> Just n
            _ -> Nothing
          _ -> Nothing
        isImportedClass = case binding of
          TObject fs -> A.any isClassKey fs
          _ -> false
        isNominalClass t = case canonicalName [] t of
          Just n ->
            memberDef ("@base#" <> n) env.defs || case lookupDef (queryKey n) env.defs of
              Just (AliasBody _ (TObject fs) _ _ _) -> A.any isClassKey fs
              _ -> case resolve env.defs t of
                TObject fs -> A.any (\f -> case f.kind of
                  ClassProperty _ _ _ -> true
                  _ -> false) fs
                _ -> false
          Nothing -> false
        derivesFrom startName targetNm = go [] startName
          where
          go seen cur
            | cur == targetNm = true
            | A.elem cur seen = false
            | otherwise = case lookupDef ("@base#" <> cur) env.defs of
                Just (AliasBody _ base _ _ _) ->
                  let baseName = case base of
                        TIntersection parts -> A.findMap (canonicalName []) parts
                        _ -> canonicalName [] base
                  in case baseName of
                    Just next -> go (A.cons cur seen) next
                    Nothing -> false
                _ -> case lookupDef cur env.defs of
                  Just (AliasBody _ (TIntersection parts) _ _ _)
                    | A.any (\part -> case canonicalName [] part of
                        Just next | next /= cur -> go (A.cons cur seen) next
                        _ -> false) parts -> true
                  _ -> case classReference env (TNamed (-1) cur []), classReference env (TNamed (-1) targetNm []) of
                    Just cAt, Just tAt -> derivedClass env cAt tAt
                    _, _ -> false
        importedNarrow target targetName source =
          let stripNull t = case resolve env.defs t of
                TUnion xs -> case A.filter (not <<< nullish env.defs) xs of
                  [] -> TNever
                  kept -> union kept
                _ -> if nullish env.defs t then TNever else t
              arms = case resolve env.defs source of
                TUnion types -> types
                _ -> [source]
              select d t
                | d >= 8 = if positive then TNever else t
                | otherwise = case resolve env.defs t of
                TIntersection parts
                  | Just idx <- A.findIndex (\p -> case resolve env.defs p of
                      TUnion _ -> true
                      _ -> false) parts
                  , Just uPart <- A.index parts idx
                  , TUnion uArms <- resolve env.defs uPart ->
                    let others = A.take idx parts <> A.drop (idx + 1) parts
                        distArm arm = case select (d + 1) arm of
                          TNever -> TNever
                          kept -> intersectTypes (A.cons kept others)
                    in union (map distArm uArms)
                _ -> case canonicalName [] t of
                  Just n | n == targetName -> if positive then t else TNever
                  Just n | isImportedClass && isNominalClass t ->
                    if derivesFrom n targetName then if positive then t else TNever
                    else if derivesFrom targetName n then if positive then target else t
                    else if positive then TNever else t
                  _ | isAny t -> if positive then target else t
                  _ -> if assignable env.defs t target then
                         if positive then (if assignable env.defs target t then target else t)
                         else if assignable env.defs target t then t else TNever
                       else if positive then TNever else t
              filtered = union (map (select 0) arms)
          in case filtered of
            TNever | positive && (case resolve env.defs source of
              TUndefined -> true
              TNull -> true
              TNever -> true
              _ -> false) -> TNever
            TNever | positive ->
              let nonNull = stripNull source
              in if sameType nonNull TNever then TNever
                 else if assignable env.defs target nonNull then target
                 else if assignable env.defs nonNull target then nonNull
                 else TIntersection [nonNull, target]
            _ -> filtered
        baseCtx = case subject of
          Chain _ _ inner | positive -> narrowReachedNonNull expr predicate env inner
          _ -> env
        instanceGuard target
          | Just site <- classReference baseCtx target =
              let transform = instanceNarrow baseCtx site target positive
              in case subject of
                Identifier pos n -> narrowUpdateWith baseCtx pos n transform
                _ | Just path <- accessPath baseCtx subject
                  , Just source <- pathType baseCtx path -> remember baseCtx path (transform source)
                _ -> baseCtx
          | isImportedClass, Just targetName <- canonicalName [] target =
              let transform = importedNarrow target targetName
              in case subject of
                Identifier pos n -> narrowUpdateWith baseCtx pos n transform
                _ | Just path <- accessPath baseCtx subject
                  , Just source <- pathType baseCtx path -> remember baseCtx path (transform source)
                _ -> baseCtx
          | positive = narrowRefineIn expr predicate baseCtx subject true target
          | otherwise = case resolve baseCtx.defs target of
              TUnknown -> baseCtx
              TUnion _ -> baseCtx
              _ -> narrowRefineIn expr predicate baseCtx subject false target
    in case Shape.constructSignatures actual of
      _ | Just fs <- fieldsOf env.defs binding, Just field <- fieldNamed "prototype" fs
        , A.any (\f -> isCall f || isConstruct f) fs
        , not (isAny field.ty) && not field.optional -> instanceGuard field.ty
      [] -> env
      [signature] | Just target <- returns signature -> instanceGuard target
      signatures | positive
        , targets <- A.mapMaybe returns signatures
        , A.length targets == A.length signatures -> narrowRefineIn expr predicate env subject true (union targets)
      _ -> env

narrowEquality :: Context -> Expr -> Boolean -> Maybe Type -> String -> Expr -> Expr -> Context
narrowEquality env expr positive predicate op a b =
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
            Identifier pos n -> narrowUpdateWith env pos n (narrowDistribute env.defs (constructedBy target))
            _ ->
              let f = constructedBy target
              in narrowGuardReadDirectIn env subject f (narrowDistribute env.defs f)
          _ -> env
      isUnitVal = case _ of
        TNull -> true
        TUndefined -> true
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnique _ _ -> true
        _ -> false
      isParamVal t = case resolve env.defs t of
        TNamed _ n [] | Just (Parameter _) <- lookupDef n env.defs -> true
        _ -> false
      isSamePrim x y = case x, y of
        TString, TString -> true
        TNumber, TNumber -> true
        TBoolean, TBoolean -> true
        TBigInt, TBigInt -> true
        TSymbol, TSymbol -> true
        _, _ -> false
      isSameSimple x y = isSamePrim x y || case x, y of
        TNamed _ a [], TNamed _ b [] -> a == b
        TNamed _ a as, TNamed _ b bs | a == b && A.length as == A.length bs ->
          A.all identity (A.zipWith (\u v -> sameTypeRef u.ty v.ty) as bs)
        _, _ -> false
      safeRefine ctx targetExpr mbPath mbCurTy boundTy =
        let skipIdent = case targetExpr of
              Identifier _ nm | A.null ctx.reads && Map.isEmpty ctx.cold.tagAliases
                , Just binding <- findValue nm ctx
                , binding.assigned && not (isAny binding.ty) && (sameTypeRef binding.ty boundTy || isSameSimple binding.ty boundTy)
                , Map.isEmpty (if binding.level < 0 then ctx.cold.globalCorrelations else ctx.cold.correlations) -> true
              Member _ _ _ | not ctx.cold.noUncheckedIndexedAccess && A.null ctx.reads && Map.isEmpty ctx.cold.tagAliases
                , Just ct <- mbCurTy, not (isAny ct), sameTypeRef ct boundTy || isSameSimple ct boundTy
                , Just (Fixed (Root nm site) _) <- mbPath
                , Just binding <- findValue nm ctx, binding.at == site && binding.assigned
                , narrowIsConcreteNonUnionObj ctx.defs binding.ty && narrowIsConcreteNonUnionObj ctx.defs binding.declared -> true
              _ -> false
        in if skipIdent then ctx else
          let curTy = case mbCurTy of
                Just t -> Just t
                Nothing -> case targetExpr of
                  Identifier _ nm -> map _.ty (findValue nm ctx)
                  _ -> (case mbPath of
                    Just p -> Just p
                    Nothing -> accessPath ctx targetExpr) >>= pathType ctx
              isNullishVal t = case resolve ctx.defs t of
                TNull -> true
                TUndefined -> true
                TVoid -> true
                _ -> false
              next = narrowRefineIn expr predicate ctx targetExpr true boundTy
              collapsed = case targetExpr of
                Identifier _ nm -> case findValue nm next of
                  Just nb -> case curTy of
                    Just ct | sameTypeRef nb.ty ct && not (sameType ct TNever) -> false
                    _ -> sameType (resolve next.defs nb.ty) TNever
                  Nothing -> false
                _ ->
                  let pMb = case mbPath of
                        Just p -> Just p
                        Nothing -> accessPath next targetExpr
                  in case pMb >>= pathType next of
                    Just t -> case curTy of
                      Just ct | sameTypeRef t ct && not (sameType ct TNever) -> false
                      _ -> sameType (resolve next.defs t) TNever
                    Nothing -> false
              isLooseEq = case expr of
                Binary _ _ "==" _ _ -> true
                Binary _ _ "!=" _ _ -> true
                _ -> false
              coercible a b =
                let isCoercibleSrc t = case resolve ctx.defs t of
                      TNumber -> true
                      TString -> true
                      TLiteral _ TNumber -> true
                      TLiteral _ TString -> true
                      TLiteral _ TBoolean -> true
                      TUnion parts -> A.any isCoercibleSrc parts
                      _ -> false
                    isCoercibleDst t = case resolve ctx.defs t of
                      TNumber -> true
                      TString -> true
                      TBoolean -> true
                      TLiteral _ TNumber -> true
                      TLiteral _ TString -> true
                      TLiteral _ TBoolean -> true
                      TUnion parts -> A.any isCoercibleDst parts
                      _ -> false
                in isCoercibleSrc a && isCoercibleDst b
          in if not collapsed then next
             else case curTy of
               Just ct
                 | isNullishVal ct && not (isNullishVal boundTy) -> next
                 | not (isLooseEq && coercible ct boundTy) && not (comparableWith resolve ctx.defs ct boundTy) -> next
               _ -> ctx
      indexFallbackType owner = case accessPath env owner >>= pathType env of
        Just ownerTy -> case apparent env.defs ownerTy of
          TArray elem -> Just (optional env.cold.noUncheckedIndexedAccess elem)
          TReadonlyArray elem -> Just (optional env.cold.noUncheckedIndexedAccess elem)
          TTuple _ ts -> Just (optional env.cold.noUncheckedIndexedAccess (tupleElement ts))
          _ -> Nothing
        Nothing -> Nothing
      test x value = case x, value of
        Member _ subject "constructor", Identifier at name | equal -> construct subject at name
        Index _ subject (Literal _ raw TString), Identifier at name
          | equal && unquote raw == "constructor" -> construct subject at name
        Unary _ "typeof" subject, Literal _ text TString ->
          let guardTypeof g = case subject of
                Identifier at name -> narrowUpdateWith env at name (narrowDistribute env.defs g)
                Member _ _ _ -> narrowGuardReadDirectIn env subject g (narrowDistribute env.defs g)
                Index _ _ _ -> narrowGuardReadDirectIn env subject g (narrowDistribute env.defs g)
                Chain _ _ inner ->
                  let base = if equal then narrowReachedNonNull expr predicate env inner else env
                  in case accessPath base inner of
                       Just path -> narrowGuardPathDirectIn base (first inner) true path g (narrowDistribute env.defs g)
                       Nothing -> base
                _ -> env
          in case unquote text of
            "string" -> narrowRefineIn expr predicate env subject equal TString
            "number" -> narrowRefineIn expr predicate env subject equal TNumber
            "boolean" -> narrowRefineIn expr predicate env subject equal TBoolean
            "symbol" -> narrowRefineIn expr predicate env subject equal TSymbol
            "object" -> guardTypeof (narrowObjectGuard env equal)
            "undefined" -> narrowRefineIn expr predicate env subject equal TUndefined
            "function" -> narrowRefineIn expr predicate env subject equal (Library.reference "Function")
            "bigint" -> narrowRefineIn expr predicate env subject equal TBigInt
            _ -> guardTypeof (narrowOtherTypeofGuard env equal)
        _, Literal _ _ TNull -> narrowRefineIn expr predicate env x equal (narrowNullable loose TNull)
        _, Literal _ _ TUndefined -> narrowRefineIn expr predicate env x equal (narrowNullable loose TUndefined)
        _, Unary _ "void" _ -> narrowRefineIn expr predicate env x equal (narrowNullable loose TUndefined)
        _, Literal _ text ty -> narrowRefineIn expr predicate env x equal (TLiteral text ty)
        _, mExpr@(Member _ _ _) ->
          let rhsPath = accessPath env mExpr
              rhsRaw = case rhsPath >>= pathType env of
                Just ty -> Just ty
                Nothing -> narrowEnumMemberValue env mExpr
          in case rhsRaw of
            Just memberTy ->
              let rhs = resolve env.defs memberTy
              in if isUnitVal rhs then narrowRefineIn expr predicate env x equal (narrowNullable loose rhs)
                 else if equal && not (isAny rhs) && not (isParamVal rhs) then
                   let lhsPath = accessPath env x
                       lhsRaw = lhsPath >>= pathType env
                       narrowedX = safeRefine env x lhsPath lhsRaw (narrowNullable loose rhs)
                   in case lhsRaw of
                     Just lt ->
                       let lhs = resolve env.defs lt
                       in if not (isAny lhs) && not (isParamVal lhs)
                          then safeRefine narrowedX mExpr rhsPath (Just memberTy) (narrowNullable loose lhs)
                          else narrowedX
                     Nothing -> narrowedX
                 else env
            Nothing -> env
        _, iExpr@(Index _ owner _) ->
          let rhsPath = accessPath env iExpr
              rhsRaw = case rhsPath >>= pathType env of
                Just t -> Just t
                Nothing -> indexFallbackType owner
          in case rhsRaw of
            Just idxTy ->
              let rhs = resolve env.defs idxTy
              in if isUnitVal rhs then narrowRefineIn expr predicate env x equal (narrowNullable loose rhs)
                 else if equal && not (isAny rhs) && not (isParamVal rhs) then
                   let lhsPath = accessPath env x
                       lhsRaw = lhsPath >>= pathType env
                       narrowedX = safeRefine env x lhsPath lhsRaw (narrowNullable loose rhs)
                   in case lhsRaw of
                     Just lt | isJust rhsPath ->
                       let lhs = resolve env.defs lt
                       in if not (isAny lhs) && not (isParamVal lhs)
                          then safeRefine narrowedX iExpr rhsPath (Just idxTy) (narrowNullable loose lhs)
                          else narrowedX
                     _ -> narrowedX
                 else env
            Nothing -> env
        _, Identifier at name
          | Just binding <- findValue name env
          , not (beforeDeclaration env at binding) ->
            let rhs = resolve env.defs binding.ty
            in if isUnitVal rhs then narrowRefineIn expr predicate env x equal (narrowNullable loose rhs)
               else if equal && not (isAny rhs) && not (isParamVal rhs) then
                 let lhsPath = case x of
                       Identifier _ _ -> Nothing
                       _ -> accessPath env x
                     lhsTy = case x of
                       Identifier xat xname | Just xb <- findValue xname env, not (beforeDeclaration env xat xb) -> Just xb.ty
                       Index _ owner _ -> case lhsPath >>= pathType env of
                         Just t -> Just t
                         Nothing -> indexFallbackType owner
                       _ -> lhsPath >>= pathType env
                     narrowedX = case lhsTy of
                       Just lt | isParamVal lt -> env
                       _ -> safeRefine env x lhsPath lhsTy (narrowNullable loose rhs)
                     differentName = case x of
                       Identifier _ xname -> xname /= name
                       _ -> true
                 in case lhsTy of
                   Just lt | differentName ->
                     let lhs = resolve env.defs lt
                     in if not (isAny lhs) && not (isParamVal lt)
                        then safeRefine narrowedX (Identifier at name) Nothing (Just binding.ty) (narrowNullable loose lhs)
                        else narrowedX
                   _ -> narrowedX
               else env
        _, _ -> env
      isChain = case _ of
        Chain _ _ _ -> true
        _ -> false
  in case a, b of
    Literal _ _ _, _ -> test b a
    Identifier _ _, Member _ _ "constructor" -> test b a
    Identifier _ _, Index _ _ (Literal _ raw TString) | unquote raw == "constructor" -> test b a
    _, _ | isChain b && not (isChain a) -> test b a
    _, _ -> test a b

narrowMemberKey :: Context -> Expr -> Maybe Type
narrowMemberKey env = go
  where
  go = case _ of
    Identifier at name -> Just (lookupValue false env at name).ty
    Member _ owner prop -> case go owner of
      Just ty -> case fieldsOfMember env.defs prop ty of
        Just fs -> map _.ty (fieldNamed prop fs)
        Nothing -> Nothing
      Nothing -> Nothing
    _ -> Nothing

narrowCtorValue :: Context -> Expr -> Maybe Type
narrowCtorValue env = case _ of
  Identifier at name -> Just (lookupValue false env at name).ty
  m@(Member _ _ _) -> narrowMemberKey env m
  _ -> Nothing

narrowEnumMemberValue :: Context -> Expr -> Maybe Type
narrowEnumMemberValue env = go
  where
  go = case _ of
    Identifier at name
      | Just binding <- findValue name env
      , not (beforeDeclaration env at binding) -> Just binding.ty
    Member _ owner key -> case go owner of
      Just ty -> case fieldsOfMember env.defs key ty of
        Just fs -> map (\f -> optional f.optional f.ty) (fieldNamed key fs)
        Nothing -> Nothing
      Nothing -> Nothing
    _ -> Nothing

narrowReachedNonNull :: Expr -> Maybe Type -> Context -> Expr -> Context
narrowReachedNonNull outerExpr outerPred ctx = case _ of
  Unary _ "nonNull" value -> narrowReachedNonNull outerExpr outerPred ctx value
  Optional owner -> narrowRefineIn outerExpr outerPred (narrowReachedNonNull outerExpr outerPred ctx owner) owner false (TUnion [TNull, TUndefined])
  Member _ owner _ -> narrowReachedNonNull outerExpr outerPred ctx owner
  Index _ owner _ -> narrowReachedNonNull outerExpr outerPred ctx owner
  Call _ fn _ _ -> narrowReachedNonNull outerExpr outerPred ctx fn
  Chain _ _ inner -> narrowReachedNonNull outerExpr outerPred ctx inner
  _ -> ctx

narrowReached :: Context -> Expr -> Context
narrowReached ctx = case _ of
  Unary _ "nonNull" value -> narrowReached ctx value
  Optional owner -> narrowReached ctx owner
  Member at (Optional owner) name -> narrow (narrowReached ctx owner) (Member at owner name) true
  Member at owner name -> narrow (narrowReached ctx owner) (Member at owner name) true
  Index at (Optional owner) key -> narrow (narrowReached ctx owner) (Index at owner key) true
  Index at owner key -> narrow (narrowReached ctx owner) (Index at owner key) true
  Call _ fn _ _ -> narrowReached ctx fn
  value -> narrow ctx value true

narrowNullable :: Boolean -> Type -> Type
narrowNullable loose ty = if loose then TUnion [TNull, TUndefined] else ty
narrowObjectGuard :: Context -> Boolean -> Type -> Type
narrowObjectGuard env keep ty = case ty of
  TNonNullUnknown -> if keep then TNonPrimitive else TNonNullUnknown
  TNamed _ name [] | Just (Parameter bound) <- lookupDef name env.defs
    , inferred bound || sameType (resolve env.defs bound) TUnknown ->
      if keep then intersectTypes [ty, union [TNonPrimitive, TNull]] else ty
  _ -> case apparent env.defs ty of
    TUnion ts -> union (map (narrowObjectGuard env keep) ts)
    TObject fs | A.any (\f -> isCall f || isConstruct f) fs -> if keep then TNever else ty
    TObject [] | Nothing <- namedInstance true env ty -> if keep then TNonPrimitive else ty
    TObject _ -> if keep then ty else TNever
    TNamed _ name _ | Async.recognized name -> if keep then ty else TNever
    TIntersection parts -> case fieldsOf env.defs ty of
      Just fs | A.any (\f -> isCall f || isConstruct f) fs -> if keep then TNever else ty
      Just _ -> if keep then ty else TNever
      Nothing | A.any (\p -> case narrowObjectGuard env true p of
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

narrowOtherTypeofGuard :: Context -> Boolean -> Type -> Type
narrowOtherTypeofGuard env keep ty = case ty of
  TNonNullUnknown -> if keep then TNonPrimitive else TNonNullUnknown
  _ -> case apparent env.defs ty of
    TUnion ts -> union (map (narrowOtherTypeofGuard env keep) ts)
    TObject [] | Nothing <- namedInstance true env ty -> if keep then TNonPrimitive else ty
    TObject _ -> if keep then ty else TNever
    TNamed _ name _ | Async.recognized name -> if keep then ty else TNever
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

narrowUpdateWith :: Context -> Int -> String -> (Type -> Type) -> Context
narrowUpdateWith ctx at name transform = case findValue name ctx of
  Just b | not (beforeDeclaration ctx at b) ->
    let emptyType d t
          | d >= 16 = false
          | otherwise = case resolve ctx.defs t of
              TNever -> true
              TUnion [] -> true
              TIntersection parts -> A.any (emptyType (d + 1)) parts
              _ -> false
        assigned = b.assigned || emptyType 0 (transform TUndefined)
        current = correlate ctx name b transform
        baseTy = if inferred b.ty && not (inferred b.declared) then b.declared else b.ty
        nextTy = transform baseTy
        unchanged = (sameTypeRef nextTy baseTy || sameType nextTy baseTy) && not (inferred b.ty) && assigned == b.assigned
    in if unchanged then current
       else
         let updated = refined current name (b { ty = nextTy, assigned = assigned })
         in if A.null updated.reads || sameTypeRef nextTy b.ty || sameType nextTy b.ty then updated
            else
              let rootOf = case _ of
                    Root n s -> Just (Tuple n s)
                    Fixed parent _ -> rootOf parent
                    Dynamic parent _ _ -> rootOf parent
                  keepGuard g = case rootOf g.path of
                    Just (Tuple rn rs) | rn == name && rs == b.at ->
                      case pathTypeWith false updated g.path of
                        Just fresh -> assignable updated.defs g.ty fresh
                        Nothing -> true
                    _ -> true
              in updated { reads = A.filter keepGuard updated.reads }
  _ -> ctx
narrowTruthyAt :: Context -> Boolean -> Int -> Type -> Type
narrowTruthyAt env positive d ty
  | d >= 16 = ty
  | TNamed at nm _ <- ty, at /= -2
  , Just entry <- lookupDef nm env.defs
  , (case entry of
      AliasBody _ (TObject fs) _ _ _ -> not (A.null fs)
      AliasBody _ (TFunction _ _ _) _ _ _ -> true
      AliasBody _ (TArray _) _ _ _ -> true
      AliasBody _ (TReadonlyArray _) _ _ _ -> true
      AliasBody _ (TTuple _ _) _ _ _ -> true
      AliasBody _ (TIntersection parts) _ _ true -> A.any (\p -> case p of
        TObject fs -> not (A.null fs)
        _ -> false) parts
      _ -> false) = if positive then ty else TNever
  | otherwise =
    let retain yes = if yes == positive then ty else TNever
    in case resolve env.defs ty of
      TNull -> retain false
      TUndefined -> retain false
      TVoid -> retain false
      TBoolean -> TLiteral (if positive then "true" else "false") TBoolean
      TLiteral value TBoolean -> retain (value == "true")
      TLiteral value TString -> retain (unquote value /= "")
      TLiteral value TBigInt -> retain (value /= "0n")
      TLiteral value TNumber | Just n <- parseNumber value -> retain (n /= 0.0)
      TEnumMember _ _ { literal: Just value } TString -> retain (unquote value /= "")
      TEnumMember _ _ { literal: Just value } TNumber | Just n <- parseNumber value -> retain (n /= 0.0)
      TUnknown | positive -> TNonNullUnknown
      TNamed _ name [] | positive, Just (Parameter bound) <- lookupDef name env.defs
        , inferred bound || sameType (resolve env.defs bound) TUnknown ->
        TIntersection [ty, TObject []]
      TConditional binder probe test yes TNever
        | positive && binder /= "" && sameArgument (substitute (Map.singleton binder probe) yes) probe ->
          TConditional binder probe (narrowDistribute env.defs (narrowTruthyAt env positive (d + 1)) test) yes TNever
      TNonPrimitive -> retain true
      TObject [] | Just _ <- namedInstance true env ty -> retain true
      TNamed _ name [] | Just (Parameter _) <- lookupDef name env.defs
        , Just _ <- namedInstance true env ty -> retain true
      TObject fs | not (A.null fs) -> retain true
      TIntersection parts ->
        let isPrimLike part = case apparent env.defs part of
              TString -> true
              TNumber -> true
              TBigInt -> true
              TBoolean -> true
              TLiteral _ _ -> true
              TEnumMember _ _ _ _ -> true
              TNull -> true
              TUndefined -> true
              TVoid -> true
              _ -> false
            isBrandObj part = case resolve env.defs part of
              TObject _ -> true
              TNonPrimitive -> true
              _ -> false
        in if positive then
             let narrowed = map (narrowTruthyAt env positive (d + 1)) parts
             in if A.any (sameType TNever) narrowed then TNever
                else if A.all identity (A.zipWith sameType parts narrowed) then ty else intersectTypes narrowed
           else case fieldsOf env.defs ty of
             Just fs | not (A.null fs) -> TNever
             _ ->
               let hasPrim = A.any isPrimLike parts
                   stepPart p = if hasPrim && isBrandObj p then p else narrowTruthyAt env positive (d + 1) p
                   narrowed = map stepPart parts
               in if A.any (sameType TNever) narrowed then TNever
                  else if A.all identity (A.zipWith sameType parts narrowed) then ty else intersectTypes narrowed
      TTuple _ _ -> retain true
      TArray _ -> retain true
      TReadonlyArray _ -> retain true
      TSymbol -> retain true
      TUnique _ _ -> retain true
      TFunction _ _ _ -> retain true
      _ -> ty

narrowDistribute :: Definitions -> (Type -> Type) -> Type -> Type
narrowDistribute defs f t = go 0 t
  where
  go d ty = case ty of
    TNamed at nm _
      | at == -2 && (nm == "Array" || nm == "ReadonlyArray" || nm == "Promise" || nm == "PromiseLike"
          || nm == "Map" || nm == "ReadonlyMap" || nm == "Set" || nm == "ReadonlySet"
          || nm == "WeakMap" || nm == "WeakSet" || nm == "RegExp" || nm == "Date" || nm == "Error"
          || nm == "Object" || nm == "Function") -> f ty
      | otherwise -> case lookupDef nm defs of
          Just (AliasBody _ _ _ _ true) -> f ty
          Just (AliasBody _ (TObject _) _ _ _) -> f ty
          Just (AliasBody _ (TFunction _ _ _) _ _ _) -> f ty
          Just (AliasBody _ (TArray _) _ _ _) -> f ty
          Just (AliasBody _ (TReadonlyArray _) _ _ _) -> f ty
          Just (AliasBody _ (TTuple _ _) _ _ _) -> f ty
          _ -> goResolved d ty
    _ -> goResolved d ty
  goResolved d ty = case narrowFastResolve defs ty of
    TUnion types | d < 8 ->
      let n = A.length types
          loop i acc changed
            | i >= n = if changed then union acc else ty
            | otherwise = case A.index types i of
                Just a ->
                  let b = go (d + 1) a
                  in if not changed && (sameTypeRef a b || sameType a b)
                     then loop (i + 1) acc false
                     else
                       let base = if changed then acc else A.take i types
                       in loop (i + 1) (A.snoc base b) true
                Nothing -> if changed then union acc else ty
      in loop 0 [] false
    TNamed _ name [] | Just (Parameter _) <- lookupDef name defs
      , TUnion choices <- apparent defs ty ->
        let parts = map f choices
            narrowed part = case part of
              TNever -> TNever
              _ -> TIntersection [ty, part]
        in if A.all identity (A.zipWith sameType choices parts) then ty
           else union (map narrowed parts)
    TIndexed _ _ _ | TUnion choices <- apparent defs ty ->
      let parts = map f choices
          narrowed part = case part of
            TNever -> TNever
            _ -> TIntersection [ty, part]
      in if A.all identity (A.zipWith sameType choices parts) then ty
         else union (map narrowed parts)
    TConditional binder probe bound yes no | d < 8 && not (hasInference bound) ->
      let direct = f ty
      in if not (sameType direct ty) then direct
         else
           let subst = if binder == "" then identity else substitute (Map.singleton binder probe)
               choices = [subst yes, subst no]
               parts = map (go (d + 1)) choices
           in if A.all identity (A.zipWith sameType choices parts) then ty
              else union parts
    _ -> f ty
narrowUpdateAliasWithDirect :: Context -> Int -> String -> (Type -> Type) -> (Type -> Type) -> Context
narrowUpdateAliasWithDirect ctx at name narrowOne narrowFull =
  let current =
        if Map.isEmpty ctx.cold.tagAliases then ctx
        else case findValue name ctx of
          Just b | b.storage == "const"
            , Just path <- Map.lookup b.at ctx.cold.tagAliases ->
              narrowGuardPathDirectIn ctx at false path narrowOne narrowFull
          _ -> ctx
  in narrowUpdateWith current at name narrowFull

narrowIsConcreteNonUnionObj :: Definitions -> Type -> Boolean
narrowIsConcreteNonUnionObj d t = case t of
  TObject _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TTuple _ _ -> true
  TFunction _ _ _ -> true
  TNamed at nm _
    | at == -2 ->
        nm == "Array" || nm == "ReadonlyArray" || nm == "Promise" || nm == "PromiseLike"
          || nm == "Map" || nm == "ReadonlyMap" || nm == "Set" || nm == "ReadonlySet"
          || nm == "WeakMap" || nm == "WeakSet" || nm == "RegExp" || nm == "Date" || nm == "Error"
          || nm == "Object" || nm == "Function"
    | otherwise -> case lookupDef nm d of
        Just (AliasBody _ (TObject _) _ _ _) -> true
        Just (AliasBody _ (TFunction _ _ _) _ _ _) -> true
        Just (AliasBody _ (TArray _) _ _ _) -> true
        Just (AliasBody _ (TReadonlyArray _) _ _ _) -> true
        Just (AliasBody _ (TTuple _ _) _ _ _) -> true
        Just (AliasBody _ (TIntersection parts) _ _ true) ->
          A.any (\p -> case p of
            TObject _ -> true
            _ -> false) parts
            && not (A.any (\p -> case p of
              TUnion _ -> true
              _ -> false) parts)
        _ -> false
  _ -> false

narrowGuardPathDirectIn :: Context -> Int -> Boolean -> AccessPath -> (Type -> Type) -> (Type -> Type) -> Context
narrowGuardPathDirectIn ctx at throughOptional path narrowOne narrowFull =
  let hasReads = not (A.null ctx.reads)
      readExisting p = if hasReads then map _.ty (A.find (\g -> g.path == p) ctx.reads) else Nothing
      rootBinding = case path of
        Fixed (Root name site) _ -> case findValue name ctx of
          Just b | b.at == site -> Just b
          _ -> Nothing
        _ -> Nothing
      parentOwner = case path of
        Fixed p@(Root name site) _ -> case readExisting p of
          Just t -> Just t
          Nothing -> case rootBinding of
            Just b -> Just b.ty
            Nothing | name == "globalThis" && site == -2 && not (hasValue "globalThis" ctx) ->
              Just (TQuery (-2) "globalThis" [])
            Nothing -> Nothing
        Fixed parent _ -> pathType ctx parent
        _ -> Nothing
      scope = case path of
        Fixed (Root name _) key | Just binding <- rootBinding ->
          if binding.assigned && narrowIsConcreteNonUnionObj ctx.defs binding.ty && narrowIsConcreteNonUnionObj ctx.defs binding.declared
          then ctx
          else narrowUpdateWith ctx at name (narrowGuardFieldAt ctx.defs 0 throughOptional narrowOne key binding.declared)
        Fixed parent key | Just owner <- parentOwner ->
          if not hasReads && narrowIsConcreteNonUnionObj ctx.defs owner then ctx
          else
            let declared = if not hasReads then owner else fromMaybe owner (pathTypeWith false ctx parent)
            in if narrowIsConcreteNonUnionObj ctx.defs owner && narrowIsConcreteNonUnionObj ctx.defs declared then ctx
               else
                 let effective = case apparent ctx.defs declared of
                       TUnion _ -> declared
                       _ -> owner
                 in case apparent ctx.defs effective of
                   TUnion _ ->
                     let nextOwner = narrowGuardFieldAt ctx.defs 0 throughOptional narrowOne key effective owner
                     in if sameType nextOwner owner then ctx else remember ctx parent nextOwner
                   _ -> ctx
        _ -> ctx
      sourceMb = case readExisting path of
        Just t -> Just t
        Nothing -> case path of
          Fixed _ key -> parentOwner >>= \o -> readFixedOwner ctx o key
          _ -> pathType ctx path
  in case sourceMb of
    Just source ->
      let nextVal = narrowFull source
          same = sameTypeRef nextVal source || sameType nextVal source
      in if not same then remember scope path nextVal
         else if not ctx.cold.noUncheckedIndexedAccess then scope
         else if isAny (resolve ctx.defs source) then scope
         else
           let indexedPath _ = case path of
                 Dynamic _ _ _ -> true
                 Fixed _ key -> case parentOwner of
                   Just owner -> case apparent ctx.defs owner of
                     TArray _ -> true
                     TReadonlyArray _ -> true
                     TObject fs -> isNothing (fieldNamed key fs)
                     _ -> false
                   Nothing -> false
                 _ -> false
               needsUnchecked = sameType (narrowFull TUndefined) TNever && indexedPath unit
           in if needsUnchecked then remember scope path nextVal else scope
    _ -> scope

narrowGuardReadDirectIn :: Context -> Expr -> (Type -> Type) -> (Type -> Type) -> Context
narrowGuardReadDirectIn ctx subject narrowOne narrowFull = case accessPath ctx subject of
  Just path -> narrowGuardPathDirectIn ctx (first subject) false path narrowOne narrowFull
  Nothing -> ctx
narrowFieldType :: Definitions -> String -> Type -> Maybe Type
narrowFieldType defs key arm = case namedMemberField defs key arm of
  Just field -> Just (optional field.optional field.ty)
  Nothing -> project (resolve defs) (apparent defs arm) (TLiteral (show key) TString)

narrowDiscriminantProps :: Definitions -> Array Type -> Boolean
narrowDiscriminantProps defs properties =
  let unitType ty = case ty of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnique _ _ -> true
        TNull -> true
        TUndefined -> true
        TBoolean -> true
        _ -> case resolve defs ty of
          TLiteral _ _ -> true
          TEnumMember _ _ _ _ -> true
          TUnique _ _ -> true
          TNull -> true
          TUndefined -> true
          TBoolean -> true
          _ -> false
      literal ty = case ty of
        TUnion parts -> A.all unitType parts
        TTemplate _ _ -> true
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnique _ _ -> true
        TNull -> true
        TUndefined -> true
        TBoolean -> true
        _ -> case resolve defs ty of
          TUnion parts -> A.all unitType parts
          TTemplate _ _ -> true
          _ -> unitType ty
      generic depth _ | depth > 16 = true
      generic depth ty = case ty of
        TLiteral _ _ -> false
        TEnumMember _ _ _ _ -> false
        TUnique _ _ -> false
        TNull -> false
        TUndefined -> false
        TBoolean -> false
        TString -> false
        TNumber -> false
        TBigInt -> false
        TSymbol -> false
        TVoid -> false
        TNever -> false
        TAny -> false
        TUnknown -> false
        _ -> case resolve defs ty of
          TNamed _ n [] | Just (Parameter _) <- lookupDef n defs -> true
          TIndexed _ _ _ -> true
          TConditional _ _ _ _ _ -> true
          TKeyOf _ -> true
          TUnion parts -> A.any (generic (depth + 1)) parts
          _ -> false
  in case A.find literal properties of
    Just tag -> not (A.any (generic 0) properties) && A.any (not <<< sameType tag) properties
    Nothing -> false

narrowGuardFieldAt :: Definitions -> Int -> Boolean -> (Type -> Type) -> String -> Type -> Type -> Type
narrowGuardFieldAt defs d throughOptional narrowOne key declared t
  | d >= 16 = t
  | otherwise =
  let viableField = case _ of
        Just field | TNever <- narrowDistribute defs narrowOne field -> false
        _ -> true
      viable arm = viableField (narrowFieldType defs key arm)
      cannotBeNullish = case _ of
        TObject _ -> true
        TFunction _ _ _ -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        TString -> true
        TNumber -> true
        TBoolean -> true
        TBigInt -> true
        TSymbol -> true
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnique _ _ -> true
        TNonPrimitive -> true
        TNonNullUnknown -> true
        TNamed at nm _ | at /= -2 -> case lookupDef nm defs of
          Just (AliasBody _ (TObject _) _ _ _) -> true
          Just (AliasBody _ (TFunction _ _ _) _ _ _) -> true
          _ -> false
        _ -> false
      absent u
        | cannotBeNullish u = false
        | TNull <- u = true
        | TUndefined <- u = true
        | TVoid <- u = throughOptional
        | otherwise = nullish defs u || (throughOptional && sameType (resolve defs u) TVoid)
      flattenUnion df u
        | df >= 8 || cannotBeUnionArm defs u = [u]
        | otherwise = case resolve defs u of
            TUnion sub -> A.concatMap (flattenUnion (df + 1)) sub
            _ -> [u]
      flattenAll xs = if A.all (cannotBeUnionArm defs) xs then xs else A.concatMap (flattenUnion 0) xs
      prior _ =
        let eligibleProps options = A.mapMaybe (\arm -> if absent arm then Nothing else narrowFieldType defs key arm) (flattenAll options)
        in case apparent defs declared of
          TUnion options -> narrowDiscriminantProps defs (eligibleProps options)
          TIntersection parts -> A.any (\p -> case apparent defs p of
            TUnion options -> narrowDiscriminantProps defs (eligibleProps options)
            _ -> false) parts
          _ -> false
      choose wrap arms =
        let flatArms = flattenAll arms
            parts = A.partition absent flatArms
            nullableArms = case narrowOne TUndefined of
              TNever | throughOptional -> []
              _ -> parts.yes
            armFields = map (\arm -> { arm, ft: narrowFieldType defs key arm }) parts.no
            props = A.mapMaybe _.ft armFields
            isDisc = (A.length props == A.length parts.no && narrowDiscriminantProps defs props)
              || (not (A.null parts.no) && not (sameTypeRef t declared && A.length props == A.length parts.no) && prior unit)
            present = if isDisc then map _.arm (A.filter (viableField <<< _.ft) armFields) else parts.no
            kept = present <> nullableArms
        in if A.length kept == A.length flatArms then t else union (map wrap kept)
  in case resolve defs t of
    TNamed _ name [] | Just (Parameter _) <- lookupDef name defs
      , TUnion arms <- apparent defs t -> choose (\arm -> TIntersection [t, arm]) arms
    TIndexed _ _ _ | TUnion arms <- apparent defs t -> choose (\arm -> TIntersection [t, arm]) arms
    TConditional _ _ _ _ _ | TUnion arms <- apparent defs t -> choose (\arm -> TIntersection [t, arm]) arms
    TUnion arms | TNamed at "Partial" [arg] <- t, isBuiltinDef defs "Partial" ->
      choose identity (map (\arm -> TNamed at "Partial" [arg { ty = arm }]) arms)
    TUnion arms -> choose identity arms
    TIntersection parts ->
      let narrowed = map (\p -> case resolve defs p of
            TUnion _ -> narrowGuardFieldAt defs (d + 1) throughOptional narrowOne key declared p
            _ -> if not (viable p) && prior unit then TNever else p) parts
      in if A.any (sameType TNever) narrowed then TNever
         else if A.all identity (A.zipWith sameType parts narrowed) then t
         else intersectTypes narrowed
    _ -> if sameTypeRef t declared || not (prior unit) || viable t then t else TNever
narrowRefineIn :: Expr -> Maybe Type -> Context -> Expr -> Boolean -> Type -> Context
narrowRefineIn outerExpr outerPred ctx subject keep target = case subject of
  Unary _ "nonNull" child -> narrowRefineIn outerExpr outerPred ctx child keep target
  Identifier at name -> case findValue name ctx of
    Just b | not (beforeDeclaration ctx at b) ->
      narrowRefineInSubject outerExpr outerPred ctx (Just (Tuple at name)) Nothing subject keep target
    _ -> ctx
  Member _ _ _ -> case accessPath ctx subject of
    Just path -> narrowRefineInSubject outerExpr outerPred ctx Nothing (Just path) subject keep target
    Nothing -> ctx
  Index _ _ _ -> case accessPath ctx subject of
    Just path -> narrowRefineInSubject outerExpr outerPred ctx Nothing (Just path) subject keep target
    Nothing -> ctx
  Chain _ _ _ -> narrowRefineInSubject outerExpr outerPred ctx Nothing Nothing subject keep target
  _ -> ctx

narrowFastResolve :: Definitions -> Type -> Type
narrowFastResolve defs u = case u of
  TNull -> u
  TUndefined -> u
  TString -> u
  TNumber -> u
  TBoolean -> u
  TBigInt -> u
  TSymbol -> u
  TLiteral _ _ -> u
  TEnumMember _ _ _ _ -> u
  TUnique _ _ -> u
  TAny -> u
  TUnknown -> u
  TNonNullUnknown -> TObject []
  TNonPrimitive -> u
  TVoid -> u
  TNever -> u
  TObject _ -> u
  TArray _ -> u
  TReadonlyArray _ -> u
  TTuple _ _ -> u
  TFunction _ _ _ -> u
  TUnion [TNull, TUndefined] -> u
  TUnion [TUndefined, TNull] -> u
  _ -> resolve defs u

narrowStructuralObjectBody :: Definitions -> Int -> Type -> Boolean
narrowStructuralObjectBody defs d = case _ of
  TObject _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TTuple _ _ -> true
  TFunction _ _ _ -> true
  TIntersection parts | d < 4 ->
    not (A.null parts) && A.any (narrowStructuralObjectBody defs (d + 1)) parts && A.all (definiteNonNullishAtom defs (d + 1)) parts
  TNamed _ nm _ | d < 4 -> case lookupDef nm defs of
    Just (AliasBody _ inner _ _ _) -> narrowStructuralObjectBody defs (d + 1) inner
    _ -> false
  _ -> false

narrowCheckAtom :: Definitions -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Boolean -> Type -> Type -> Type -> Boolean -> Type -> Maybe Type
narrowCheckAtom defs hasPred keep narrowsAny noAddedMembers isNullishTarget targetIsPrimitive targetIsUnitLit targetIsDefiniteNonNullish targetIsAny target resolvedTarget orig isRaw atom =
  let matchYes = Just (if keep then orig else TNever)
      matchNo = Just (if keep then TNever else orig)
      sameNamed = case atom, target of
        TNamed _ x [], TNamed _ y [] -> x == y
        TNamed _ x as, TNamed _ y bs | x == y && A.length as == A.length bs ->
          A.all identity (A.zipWith (\u v -> sameTypeRef u.ty v.ty) as bs)
        _, _ -> false
      checkNull isNull =
        if targetIsDefiniteNonNullish then matchNo
        else case target of
          TNull -> if isNull then matchYes else matchNo
          TUndefined -> if isNull then matchNo else matchYes
          TUnion [TNull, TUndefined] -> matchYes
          TUnion [TUndefined, TNull] -> matchYes
          _ -> Nothing
      checkPrim matchSame =
        if noAddedMembers && isNullishTarget then matchNo
        else if matchSame then matchYes
        else if targetIsPrimitive then matchNo
        else Nothing
      checkNonPlainObj =
        if noAddedMembers && isNullishTarget then matchNo
        else if (not hasPred && targetIsUnitLit) || (noAddedMembers && targetIsPrimitive) then matchNo
        else Nothing
  in if isRaw && not targetIsAny && ((sameTypeRef orig target && not (isAny orig)) || sameNamed) then matchYes
     else if not isRaw && not targetIsAny && not (isAny atom) && sameTypeRef atom resolvedTarget then matchYes
     else case atom of
       TAny -> Just (if isRaw && keep && narrowsAny then target else orig)
       TInfer -> Just (if isRaw && keep && narrowsAny then target else orig)
       TTupleOverflow -> Just (if isRaw && keep && narrowsAny then target else orig)
       TNull -> checkNull true
       TUndefined -> checkNull false
       TString -> checkPrim (case target of
         TString -> true
         _ -> false)
       TNumber -> checkPrim (case target of
         TNumber -> true
         _ -> false)
       TBoolean -> checkPrim (case target of
         TBoolean -> true
         _ -> false)
       TBigInt -> checkPrim (case target of
         TBigInt -> true
         _ -> false)
       TSymbol -> checkPrim (case target of
         TSymbol -> true
         _ -> false)
       TLiteral a base ->
         if noAddedMembers && isNullishTarget then matchNo
         else case target of
           TLiteral b TString | noAddedMembers, TString <- base ->
             if sameCooked a b then matchYes else matchNo
           TLiteral b TBoolean | noAddedMembers, TBoolean <- base ->
             if a == b then matchYes else matchNo
           TString -> if sameType base TString then matchYes else matchNo
           TNumber -> if sameType base TNumber then matchYes else matchNo
           TBoolean -> if sameType base TBoolean then matchYes else matchNo
           TBigInt -> if sameType base TBigInt then matchYes else matchNo
           TSymbol -> matchNo
           _ | noAddedMembers && targetIsUnitLit && disjointUnitLiteral atom target -> matchNo
           _ -> Nothing
       TObject _ ->
         if noAddedMembers && isNullishTarget then matchNo
         else if not hasPred && targetIsUnitLit then matchNo
         else if not keep && noAddedMembers && (targetIsUnitLit || targetIsPrimitive) then Just orig
         else Nothing
       TArray _ -> checkNonPlainObj
       TReadonlyArray _ -> checkNonPlainObj
       TTuple _ _ -> checkNonPlainObj
       TFunction _ _ _ -> checkNonPlainObj
       _ ->
         if noAddedMembers && targetIsUnitLit && isUnitLiteral atom && disjointUnitLiteral atom target then matchNo
         else if noAddedMembers && isNullishTarget && definiteNonNullishAtom defs 0 atom then matchNo
         else if isRaw && not keep && noAddedMembers && (targetIsUnitLit || targetIsPrimitive) && narrowStructuralObjectBody defs 0 atom then Just orig
         else Nothing

narrowRefineInSubject :: Expr -> Maybe Type -> Context -> Maybe (Tuple Int String) -> Maybe AccessPath -> Expr -> Boolean -> Type -> Context
narrowRefineInSubject expr predicate ctx mbIdent mbPath subject keep target =
  let isGlobalObject = case _ of
        TNamed (-2) "Object" [] -> true
        TNamed _ "#global#Object" [] -> true
        TNamed _ "Object" [] -> case lookupDef "Object" ctx.defs of
          Nothing -> true
          Just (AliasBody _ _ _ level _) -> level < 0
          _ -> false
        _ -> false
      targetIsGlobalObject = isGlobalObject target
      resolvedTarget = narrowFastResolve ctx.defs target
      targetIsArrayAny = case resolvedTarget of
        TArray elem -> isAny elem
        _ -> false
      targetIsObjLike _ = isObjectLike 0 target
      narrowsAny = case predicate, expr, target of
        Just _, _, _ -> not targetIsGlobalObject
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
      predicateCouldAddMembers = case predicate of
        Nothing -> false
        Just _ -> case resolvedTarget of
          TString -> false
          TNumber -> false
          TBoolean -> false
          TBigInt -> false
          TSymbol -> false
          TNull -> false
          TUndefined -> false
          TVoid -> false
          TNever -> false
          TUnknown -> false
          TLiteral _ _ -> false
          TArray _ -> false
          TReadonlyArray _ -> false
          TTuple _ _ -> false
          TFunction _ _ _ -> false
          TUnion [TNull, TUndefined] -> false
          TUnion [TUndefined, TNull] -> false
          _ -> true
      addsMembers t =
        if not predicateCouldAddMembers then Nothing
        else case fieldsOf ctx.defs target of
          Nothing -> Nothing
          Just after -> case fieldsOf ctx.defs t of
            Just before
              | beforeSet <- fieldSet before (A.length after)
              , A.null before || A.any (\f -> isNamed f && not (hasField beforeSet f)) after ->
                  if A.length after > A.length before
                     && (let afterSet = fieldSet after (A.length before)
                         in A.all (\f -> isNamed f && hasField afterSet f) before)
                     && assignable ctx.defs target t
                  then Just target
                  else if not (A.null before) then Just (TIntersection [t, target])
                  else Nothing
            _ -> Nothing
      isNullishTarget = case target of
        TNull -> true
        TUndefined -> true
        TUnion [TNull, TUndefined] -> true
        TUnion [TUndefined, TNull] -> true
        _ -> false
      targetIsPrimitive = case target of
        TString -> true
        TNumber -> true
        TBoolean -> true
        TBigInt -> true
        TSymbol -> true
        _ -> false
      hasPred = isJust predicate
      targetIsUnitLit = isUnitLiteral target
      targetIsDefiniteNonNullish = definiteNonNullishAtom ctx.defs 0 target
      targetIsAny = isAny resolvedTarget
      noAddedMembers = not predicateCouldAddMembers
      refineDirect t =
        case narrowCheckAtom ctx.defs hasPred keep narrowsAny noAddedMembers isNullishTarget targetIsPrimitive targetIsUnitLit targetIsDefiniteNonNullish targetIsAny target resolvedTarget t true t of
          Just res -> res
          Nothing ->
            let rt = narrowFastResolve ctx.defs t
                checkedRt =
                  if sameTypeRef rt t then Nothing
                  else narrowCheckAtom ctx.defs hasPred keep narrowsAny noAddedMembers isNullishTarget targetIsPrimitive targetIsUnitLit targetIsDefiniteNonNullish targetIsAny target resolvedTarget t false rt
            in case checkedRt of
              Just res -> res
              Nothing -> case unit of
                _ | TEnumMember enumName _ _ _ <- target, Nothing <- predicate
                  , TUnion enumArms <- rt, not (A.null enumArms)
                  , A.all (\a -> case a of
                      TEnumMember en _ _ _ -> en == enumName
                      _ -> false) enumArms ->
                      union (map refineDirect enumArms)
                  | not keep, TUnknown <- rt -> case target of
                      TUnion [TNull, TUndefined] -> TNonNullUnknown
                      TUnion [TUndefined, TNull] -> TNonNullUnknown
                      TNull -> TUnion [TNonNullUnknown, TUndefined]
                      TUndefined -> TUnion [TNonNullUnknown, TNull]
                      TNonNullUnknown -> TUnion [TNull, TUndefined]
                      _ | not (isInstanceOf expr) && (targetIsGlobalObject || case resolvedTarget of
                            TObject [] -> true
                            _ -> false) -> TUnion [TNull, TUndefined]
                      _ -> t
                  | not keep, Nothing <- predicate
                  , TNamed _ name [] <- rt
                  , Just (Parameter _) <- lookupDef name ctx.defs -> case target of
                      TUnion [TNull, TUndefined] -> TIntersection [t, TObject []]
                      TUnion [TUndefined, TNull] -> TIntersection [t, TObject []]
                      TNull -> TIntersection [t, TUnion [TObject [], TUndefined]]
                      TUndefined -> TIntersection [t, TUnion [TObject [], TNull]]
                      _ -> t
                  | not keep, Nothing <- predicate
                  , TIndexed _ _ _ <- rt -> case target of
                      TUnion [TNull, TUndefined] -> TIntersection [t, TObject []]
                      TUnion [TUndefined, TNull] -> TIntersection [t, TObject []]
                      TNull -> TIntersection [t, TUnion [TObject [], TUndefined]]
                      TUndefined -> TIntersection [t, TUnion [TObject [], TNull]]
                      _ -> t
                  | not keep, Nothing <- predicate
                  , TIntersection [param, TUnion [TObject [], TUndefined]] <- rt
                  , TUndefined <- target -> TIntersection [param, TObject []]
                  | not keep, Nothing <- predicate
                  , TIntersection [param, TUnion [TObject [], TNull]] <- rt
                  , TNull <- target -> TIntersection [param, TObject []]
                  | TNamed (-2) "Object" [] <- target, Binary _ _ "instanceof" _ _ <- expr
                  , assignable ctx.defs t (TUnion [TString, TBoolean, TNumber, TBigInt, TSymbol]) ->
                      if keep then TNever else t
                  | TNamed (-2) "Object" [] <- target, Binary _ _ "instanceof" _ _ <- expr
                  , TObject [] <- rt ->
                      if keep then target else t
                  | sameTypeRef rt resolvedTarget && not targetIsAny ->
                      if keep then t else TNever
                  | TEnumMember _ _ { literal: Just raw } base <- target, Nothing <- predicate
                  , actual@(TLiteral _ _) <- rt, sameType actual (TLiteral raw base) ->
                      if keep then t else TNever
                  | TNumber <- rt, TEnumMember _ _ _ TNumber <- target, Nothing <- predicate ->
                      if keep then target else t
                  | TVoid <- rt, Nothing <- predicate, assignable ctx.defs TUndefined target ->
                      if keep then TUndefined else TNever
                  | TBoolean <- t, TLiteral value TBoolean <- target, not keep ->
                      TLiteral (if value == "true" then "false" else "true") TBoolean
                  | targetIsArrayAny, isArrayLike 0 rt ->
                      if keep then t else TNever
                  | targetIsArrayAny, isReadonlyArrayLike 0 rt ->
                      if keep then target else TNever
                  | assignable ctx.defs t target -> case addsMembers t of
                      Just narrowed -> if keep then narrowed else t
                      Nothing -> if keep then t else TNever
                  | keep, Nothing <- predicate, TNamed (-2) "Function" [] <- target -> case rt of
                      TUnknown -> target
                      TNonPrimitive -> target
                      TObject [] -> target
                      TObject fs | A.any (\f -> isCall f || isConstruct f) fs -> t
                      TNamed _ name [] | Just (Parameter bound) <- lookupDef name ctx.defs ->
                        case resolve ctx.defs bound of
                          TInfer -> TIntersection [t, target]
                          TUnknown -> TIntersection [t, target]
                          TObject [] -> TIntersection [t, target]
                          _ -> TNever
                      TIndexed _ _ _ -> TIntersection [t, target]
                      _ -> TNever
                  | keep && assignable ctx.defs target t -> target
                  | keep, Nothing <- predicate, TUnion targetArms <- resolvedTarget ->
                      let compatible = A.filter (\a -> assignable ctx.defs a t) targetArms
                      in if not (A.null compatible) then union compatible
                         else if A.any (\a -> assignable ctx.defs t a) targetArms then t
                         else TNever
                  | keep -> TNever
                  | otherwise -> t
      refineFallback t
        | TNamed _ name [] <- resolve ctx.defs t
        , Just (Parameter bound) <- lookupDef name ctx.defs
        , inferred bound || isAny bound || sameType (resolve ctx.defs bound) TUnknown || assignable ctx.defs target bound =
            TIntersection [t, target]
        | canFallbackIntersect t = TIntersection [t, target]
        | otherwise = TNever
      isLiteralExclusion = not keep && isNothing predicate && case resolvedTarget of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        _ -> false
      refineFull t =
        if isLiteralExclusion then case resolve ctx.defs t of
          TNamed _ name [] | Just (Parameter _) <- lookupDef name ctx.defs -> t
          _ -> narrowDistribute ctx.defs refineDirect t
        else case narrowDistribute ctx.defs refineDirect t of
          TNever | keep, Just _ <- predicate -> narrowDistribute ctx.defs refineFallback t
          other -> other
      isInstanceOf (Binary _ _ "instanceof" _ _) = true
      isInstanceOf _ = false
      isArrayLike d = case _ of
        _ | d >= 8 -> false
        TArray _ -> true
        TTuple info _ -> not info.readonly
        TIntersection ps -> A.any (isArrayLike (d + 1) <<< resolve ctx.defs) ps
        _ -> false
      isReadonlyArrayLike d = case _ of
        _ | d >= 8 -> false
        TReadonlyArray _ -> true
        TTuple info _ -> info.readonly
        TIntersection ps -> A.any (isReadonlyArrayLike (d + 1) <<< resolve ctx.defs) ps
        _ -> false
      isObjectLike d ty
        | d >= 6 = false
        | otherwise = case resolve ctx.defs ty of
            TObject _ -> true
            TArray _ -> true
            TReadonlyArray _ -> true
            TTuple _ _ -> true
            TFunction _ _ _ -> true
            TNonPrimitive -> true
            TMapped _ -> true
            TConditional _ _ _ _ _ -> true
            TIndexed _ _ _ -> true
            TNamed _ name [] | Just (Parameter _) <- lookupDef name ctx.defs -> true
            TNamed _ name _ | Async.recognized name -> true
            TIntersection parts -> A.any (isObjectLike (d + 1)) parts
            TUnion parts -> A.any (isObjectLike (d + 1)) parts
            _ -> false
      isNullishArm ty = case resolve ctx.defs ty of
        TNull -> true
        TUndefined -> true
        TVoid -> true
        TNever -> true
        _ -> false
      canFallbackIntersect srcArm =
        not (isNullishArm srcArm)
          && targetIsObjLike unit
          && (isObjectLike 0 srcArm || isJust predicate)
  in case mbIdent, mbPath of
    Just (Tuple at name), _ -> narrowUpdateAliasWithDirect ctx at name refineDirect refineFull
    _, Just path -> narrowGuardPathDirectIn ctx (first subject) false path refineDirect refineFull
    _, _ -> case subject of
      Chain _ _ inner | keep /= assignable ctx.defs TUndefined target ->
        let base = narrowReachedNonNull expr predicate ctx inner
        in case accessPath base inner of
             Just path -> narrowGuardPathDirectIn base (first inner) true path refineDirect refineFull
             Nothing -> base
      Chain _ _ inner
        | Just path <- accessPath ctx inner ->
        narrowGuardPathDirectIn ctx (first inner) true path refineDirect refineFull
      _ -> ctx
