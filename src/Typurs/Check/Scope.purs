module Typurs.Check.Scope where

import Prelude
import Data.Array as A
import Data.Set as Set
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), split)
import Typurs.Check.Async as Async
import Typurs.Check.Bindings (functionScoped, mergedFieldErrors, mergeParameters, valueConflict, variableTypeErrors)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Library as Library
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Relation (assignable, fieldsOf)
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Parser.Enum (parseNumber)
import Typurs.Pattern (bindings)
import Typurs.Syntax (ClassDecl, Diagnostic, Expr(..), Stmt(..), Type(..), FieldKind(..))

type Binding =
  { at :: Int
  , ty :: Type
  , storage :: String
  , level :: Int
  , fn :: Int
  , explicit :: Boolean
  , freshLiteral :: Boolean
  , assigned :: Boolean
  , declared :: Type
  , repeated :: Array Int
  }

type Context =
  { defs :: Definitions
  , queries :: Set.Set String
  , neverAssigned :: Set.Set Int
  , values :: Map.Map String Binding
  , level :: Int
  , fn :: Int
  , fnLevel :: Int
  , initializing :: Int
  , loop :: Int
  , switchDepth :: Int
  , labels :: Map.Map String { fn :: Int, iteration :: Boolean }
  , noUncheckedIndexedAccess :: Boolean
  , superCall :: Type
  , className :: String, protectedOwners :: Array String, constructorFn :: Int, privateNames :: Array Shape.PrivateName
  , async :: Boolean
  , generator :: Maybe { explicit :: Boolean, types :: Iterators.Channels }
  , result :: Type
  }

type Typed = { ty :: Type, errors :: Array Diagnostic }

ok :: Type -> Typed
ok ty = { ty, errors: [] }

invalid :: Diagnostic -> Typed
invalid problem = { ty: TAny, errors: [problem] }

empty :: Context
empty = { superCall: TInfer, className: "", protectedOwners: [], privateNames: [], constructorFn: -1, async: false, generator: Nothing, noUncheckedIndexedAccess: false, queries: Set.empty, neverAssigned: Set.empty, defs: Map.empty, values: Map.empty, level: 0, fn: 0, fnLevel: 0, initializing: -1, loop: -1, switchDepth: -1, labels: Map.empty, result: TInfer }

put :: Context -> String -> Binding -> Context
put env name binding =
  let defs = if Set.member name env.queries then
               Map.insert (queryKey name) (AliasBody [] binding.ty binding.at binding.level false) env.defs
             else env.defs
  in env { values = Map.insert name binding env.values, defs = defs }

bind :: Context -> Int -> String -> String -> Type -> Boolean -> Context
bind = declareBinding true false

declareBinding :: Boolean -> Boolean -> Context -> Int -> String -> String -> Type -> Boolean -> Context
declareBinding explicit freshLiteral env at storage name ty assigned =
  let closed = case ty of
        TFunction _ _ _ | not (Set.isEmpty env.queries) -> captureQueries (const Nothing) ty
        _ -> ty
  in put env name { at, ty: closed, declared: closed, repeated: [], storage, explicit, freshLiteral, assigned, level: env.level, fn: env.fn }

-- Heritage is a value expression. A dotted name walks the actual static
-- properties of its root, including constructors from namespace imports.
parentReference :: Context -> Int -> String -> Maybe Typed
parentReference env at name = case A.uncons (split (Pattern ".") name) of
  Just {head, tail} | not (A.null tail) ->
    let root = readValue env at head
        table = Map.insert (queryKey head) (AliasBody [] root.ty at env.level false) env.defs
    in Just (if A.null root.errors then queryTarget table (resolve env.defs) at head tail else root)
  _ | Map.member name env.values -> Just (readValue env at name)
  _ -> Nothing

parentValue :: Context -> ClassDecl -> Type
parentValue env cls = case cls.parent of
  TNamed at name _ -> case parentReference env at name of
    Just binding -> binding.ty
    Nothing -> case Library.global name of
      Just value -> value
      Nothing -> TAny
  _ -> TInfer

defineClass :: Context -> ClassDecl -> Boolean -> Context
defineClass env cls assigned =
  let base = parentValue env cls
      ty = Shape.instanceType env.defs cls base
      value = Shape.classValue cls base
      entry = case Map.lookup cls.name env.defs of
        Just (AliasBody names old _ level true) | level == env.level ->
          let merged = mergeParameters env.defs names cls.params
              members = if assigned && not cls.ambient then mergeClassMembers ty old else mergeClassMembers old ty
          in AliasBody merged.params members cls.at env.level true
        _ -> AliasBody cls.params ty cls.at env.level false
      defs = Map.insert cls.name entry env.defs
  in bind (env { defs = defs }) cls.at (if cls.ambient then "ambient-class" else "class") cls.name value assigned

-- A class is prebound and subsequently checked with inferred fields.
-- On the second visit replace its provisional members, retaining fields
-- contributed by any interface with the same name.
mergeMembers :: Type -> Type -> Type
mergeMembers (TObject own) (TObject other) =
  let extra field = case field.kind of
        IndexKey _ _ -> true
        _ -> not (A.any (sameField field) own)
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
  env.fn /= env.switchDepth && (storage == "const" || storage == "let")
    && not (inferred ty) && case value of
      Missing _ -> false
      _ -> true

-- Prebind both namespaces. An unevaluated lexical binding shadows outer
-- declarations even before execution reaches the declaration.
hoist :: Context -> Array Stmt -> Scope
hoist env statements = foldl declare { env, errors: [] } statements
  where
  -- A mismatch on one declaration is reported on all declarations of
  -- that symbol, including any earlier compatible reopenings.
  inconsistent name =
    let problem at = diagnostic at 2428 ("All declarations of '" <> name <> "' must have identical type parameters.")
    in A.mapMaybe (case _ of
      Class cls | cls.name == name -> Just (problem cls.at)
      Alias at key _ _ true | key == name -> Just (problem at)
      _ -> Nothing) statements

  declare scope stmt = case stmt of
    ImportAlias at name target ->
      let parts = split (Pattern ".") target
          root = case A.head parts of
            Just key -> key
            _ -> target
          value = case Map.lookup root scope.env.values of
            Just b -> foldl (\v key -> v >>= \ty -> project (resolve scope.env.defs) (resolve scope.env.defs ty) (TLiteral (show key) TString))
                            (Just b.ty) (A.drop 1 parts)
            _ -> Nothing
          declared = Map.lookup target scope.env.defs
          typeEnv = case declared of
            Just (AliasBody ps ty _ _ _) ->
              scope.env { defs = Map.insert name (AliasBody ps ty at scope.env.level false) scope.env.defs }
            _ -> scope.env
      in case value, declared of
        Just ty, _ -> symbol (scope { env = typeEnv }) at "ambient" name ty true
        _, Just _ -> scope { env = typeEnv }
        _, _ -> scope { errors = A.snoc scope.errors (unknownName (at + 2) target) }
    Alias at name names body isInterface ->
      let define params ty = Map.insert name (AliasBody params ty at scope.env.level isInterface) scope.env.defs
          prior = Map.lookup name scope.env.defs
      in case prior of
        Just (AliasBody params old pos level canMerge) | level == scope.env.level ->
          if isInterface && (canMerge || classAt scope.env pos name) then
            let merged = mergeParameters scope.env.defs params names
                errors = if merged.valid then scope.errors else scope.errors <> inconsistent name
                issues = mergedFieldErrors (parameters scope.env.defs merged.params) old body
                withClass = classAt scope.env pos name
                -- Keep the first interface location for heritage errors. Each
                -- index signature must survive merging for duplicate checks.
                members = if withClass then mergeMembers body old else mergeMembers old body
                entry = AliasBody merged.params members (if withClass then at else pos) level true
            in { errors: errors <> issues, env: scope.env { defs = Map.insert name entry scope.env.defs } }
          else scope { errors = scope.errors <> [duplicate pos name, duplicate at name] }
        _ -> scope { env = scope.env { defs = define names body } }
    Class cls ->
      let storage = if cls.ambient then "ambient-class" else "class"
          clash = case Map.lookup cls.name scope.env.defs of
            Just (AliasBody _ _ pos level false) | level == scope.env.level ->
              [duplicate pos cls.name, duplicate cls.at cls.name]
            Just (AliasBody params _ _ level true) | level == scope.env.level &&
                not (mergeParameters scope.env.defs params cls.params).valid -> inconsistent cls.name
            _ -> conflicts scope.env cls.at storage cls.name
      in { errors: scope.errors <> clash, env: if A.null clash then defineClass scope.env cls cls.ambient else scope.env }
    Function at name names ps result spec _ ->
      let ty | spec.generator && inferred result = Iterators.generatorType spec.async {yielded: TAny, returned: TAny, input: TUnknown}
             | spec.async && inferred result = Async.promise result
             | otherwise = result
      in symbol scope at "function" name (TFunction names ps ty) true
    Destructure storage pattern _ _
      | storage == "var" && scope.env.level /= scope.env.fnLevel -> scope
      | otherwise -> foldl (\s b -> symbol s b.at storage b.name TInfer false) scope (bindings pattern)
    Var at storage name ty value
      | storage == "var" && scope.env.level /= scope.env.fnLevel -> scope
      | fixedBinding scope.env storage ty value -> symbol scope at storage name ty true
      | otherwise -> symbol scope at storage name ty (A.elem storage ["ambient", "ambient-let", "ambient-var", "ambient-fn"])
    _ | scope.env.level == scope.env.fnLevel -> foldVars (\s at name ty -> symbol s at "var" name ty false) scope stmt
    _ -> scope

  classAt ctx pos name = case Map.lookup name ctx.values of
    Just old -> old.at == pos && (old.storage == "class" || old.storage == "ambient-class")
    _ -> false

  conflicts ctx at storage name = conflictWith (Map.lookup name ctx.values) ctx at storage name

  conflictWith prior ctx at storage name = case prior of
    Just old | old.level == ctx.level ->
      let issues = valueConflict old.at old.storage at storage name
      in case A.head issues of
        Just problem | not (A.null old.repeated) -> issues <> map (\pos -> problem { at = pos }) old.repeated
        _ -> issues
    _ -> []

  symbol scope at storage name ty assigned =
    case Map.lookup name scope.env.values of
      Nothing -> register scope Nothing at storage name ty assigned
      prior@(Just old)
        | old.level == scope.env.level && functionScoped old.storage && functionScoped storage ->
            scope { env = put scope.env name (old { repeated = A.snoc old.repeated at }) }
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
          | scope.env.async = [diagnostic at 1359 "Identifier expected. 'await' is a reserved word that cannot be used here."]
          | scope.env.fn == 0 = [diagnostic at 1262 "Identifier expected. 'await' is a reserved word at the top-level of a module."]
          | otherwise = []
        issues = reserved <> conflictWith prior scope.env at storage name
    in { errors: scope.errors <> issues
       , env: if A.null issues then bind scope.env at storage name ty assigned else scope.env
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
    ForEach _ at storage name _ _ body ->
      visit (if storage == "var" then add state at name TInfer else state) body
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
variable = declareVariable true false

declareVariable :: Boolean -> Boolean -> Context -> Int -> String -> String -> Type -> Boolean -> Scope
declareVariable explicit freshLiteral env at storage name ty assigned
  | storage == "var" || storage == "ambient-var" = case Map.lookup name env.values of
      Just b | b.fn == env.fn && functionScoped b.storage ->
        let first = b.at == at
            -- Invalid type references are already diagnosed at their source.
            conflicts = if first then [] else variableTypeErrors env.defs at name b.declared ty
            errors = if A.null conflicts || (A.null (typeErrors env.defs b.declared) && A.null (typeErrors env.defs ty))
                     then conflicts else []
            current = if first then b { declared = ty, ty = ty, explicit = explicit } else b
            value = current { assigned = assigned || b.assigned }
        in { errors, env: put env name value }
      Just b | b.fn == env.fn && b.level > env.fnLevel && (b.storage == "let" || b.storage == "const") ->
        { env, errors: [diagnostic at 2481 ("Cannot initialize outer scoped variable '" <> name <> "' in the same scope as block scoped declaration '" <> name <> "'.")] }
      _ -> { env, errors: [] }
  | otherwise = { env: declareBinding explicit freshLiteral env at storage name ty assigned, errors: [] }

readValue :: Context -> Int -> String -> Typed
readValue env at name = case Map.lookup name env.values of
  Nothing | Map.member ("@namespace#" <> name) env.defs && not (Map.member (queryKey name) env.defs) ->
    invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
  Nothing | Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) <- Map.lookup name env.defs ->
    invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
  Nothing | Map.member ("@typeExport#" <> name) env.defs ->
    invalid (diagnostic at 1362 ("'" <> name <> "' cannot be used as a value because it was exported using 'export type'."))
  Nothing | Map.member (queryKey name) env.defs ->
    invalid (diagnostic at 1361 ("'" <> name <> "' cannot be used as a value because it was imported using 'import type'."))
  Nothing -> case name of
    "this" | env.fn > 0 -> invalid (diagnostic at 2683 "'this' implicitly has type 'any' because it does not have a type annotation.")
    "super" -> invalid (diagnostic at 2660 "'super' can only be referenced in members of derived classes or object literal expressions.")
    "undefined" -> ok TUndefined
    "NaN" -> ok TNumber
    "Infinity" -> ok TNumber
    _ -> case Library.global name of
      Just ty -> ok ty
      Nothing -> invalid (unknownName at name)
  Just binding | binding.storage == "namespace-this" ->
    { ty: TAny, errors:
        [ diagnostic at 2331 "'this' cannot be referenced in a module or namespace body."
        , diagnostic at 2683 "'this' implicitly has type 'any' because it does not have a type annotation." ] }
  Just binding | binding.storage == "super" && inferred binding.ty ->
    invalid (diagnostic at 2335 "'super' can only be referenced in a derived class.")
  Just binding ->
    let errors = accessErrors env at name binding true
        -- A use before assignment is checked against the declared type.
        -- An invalid guard cannot establish a more specific value.
        value = if A.any (\d -> d.code == 2454) errors then binding.declared else binding.ty
    in { ty: if inferred value then TAny else value, errors }

-- Reads, writes and refinements all use the identifier's source position.
-- A nested function can capture the binding before its initializer runs.
beforeDeclaration :: Context -> Int -> Binding -> Boolean
beforeDeclaration env at binding =
  env.fn == binding.fn && (at < binding.at || env.initializing == binding.at)
    && (binding.storage == "let" || binding.storage == "const" || binding.storage == "class")

-- A plain assignment does not need a previous value. Compound assignments
-- and increments read the target as well, unless the write is forbidden.
accessErrors :: Context -> Int -> String -> Binding -> Boolean -> Array Diagnostic
accessErrors env at name binding reads =
  let before = beforeDeclaration env at binding
      pending = before || not binding.assigned && (env.fn == binding.fn || Set.member binding.at env.neverAssigned)
      self = pending && env.initializing == binding.at
      cycle = if self && inferred binding.ty then
          [diagnostic binding.at 7022 ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")]
        else []
      early = if before then [ diagnostic at 2448 ("Block-scoped variable '" <> name <> "' used before its declaration.") ] else []
      uninitialized = if reads && pending && ((before && not self && inferred binding.ty) || not (assignable env.defs TUndefined binding.ty))
        then [ diagnostic at 2454 ("Variable '" <> name <> "' is used before being assigned.") ] else []
  in if binding.storage == "class" then
       if before then [ diagnostic at 2449 ("Class '" <> name <> "' used before its declaration.") ] else []
     else cycle <> early <> uninitialized

-- Each edge sees an independent scope, so a refinement cannot leak into
-- sibling branches or change the declared type in the enclosing scope.
narrow :: Context -> Expr -> Boolean -> Context
narrow env expr positive = narrowBy env expr positive Nothing

narrowBy :: Context -> Expr -> Boolean -> Maybe Type -> Context
narrowBy env expr positive predicate = case expr of
  _ | Just target <- predicate -> refine expr positive target
  Chain _ _ inner | positive -> reached env inner
  Unary _ "!" cond -> narrow env cond (not positive)
  Binary _ "instanceof" subject (Identifier at name) ->
    let actual = resolve env.defs (readValue env at name).ty
    in case Shape.constructSignature actual of
      Just (TFunction [] _ target) -> refine subject positive target
      Just _ | TObject fs <- actual, Just field <- fieldNamed "prototype" fs ->
        refine subject positive field.ty
      _ -> env
  Call _ (Member _ (Identifier _ "Error") "isError") _ [subject]
    | not (Map.member "Error" env.values) -> refine subject positive (Library.reference "Error")
  Binary _ op a b
    | A.elem op ["===", "==", "!==", "!="] ->
      let equal = positive == (op == "===" || op == "==")
          loose = op == "==" || op == "!="
          test x value = case x, value of
            Unary _ "typeof" subject, Literal _ text TString ->
              case unquote text of
                "string" -> refine subject equal TString
                "number" -> refine subject equal TNumber
                "boolean" -> refine subject equal TBoolean
                "symbol" -> refine subject equal TSymbol
                "object" -> case subject of
                  Identifier at name -> update at name (objectGuard equal)
                  _ -> env
                "undefined" -> refine subject equal TUndefined
                "function" -> env
                "bigint" -> env
                _ -> if equal then refine subject true TNever else env
            _, Literal _ _ TNull -> refine x equal (nullable loose TNull)
            _, Literal _ _ TUndefined -> refine x equal (nullable loose TUndefined)
            _, Literal _ text ty -> refine x equal (TLiteral text ty)
            _, Member _ (Identifier at owner) key
              | Just binding <- Map.lookup owner env.values
              , not (beforeDeclaration env at binding)
              , TObject fields <- resolve env.defs binding.ty
              , Just _ <- enumName fields
              , Just member <- fieldNamed key fields -> refine x equal member.ty
            _, _ -> env
      in case a of
        Literal _ _ _ -> test b a
        _ -> test a b
  Member _ (Identifier at name) field ->
    update at name (distribute (refineField truthy field))
  _ | positive -> refine expr false (TUnion [TUndefined, TNull])
  _ -> env
  where
  -- Reaching a truthy chain result proves that every receiver was
  -- present. Also refine the final property when it has a simple owner.
  reached ctx = case _ of
    Optional owner -> reached ctx owner
    Member at (Optional owner) name -> narrow (reached ctx owner) (Member at owner name) true
    Member at owner name -> narrow (reached ctx owner) (Member at owner name) true
    Index _ owner _ -> reached ctx owner
    Call _ fn _ _ -> reached ctx fn
    value -> narrow ctx value true
  nullable loose ty = if loose then TUnion [TNull, TUndefined] else ty
  objectGuard keep ty = case resolve env.defs ty of
    TUnion ts -> union (map (objectGuard keep) ts)
    TObject _ -> if keep then ty else TNever
    TTuple _ _ -> if keep then ty else TNever
    TReadonlyArray _ -> if keep then ty else TNever
    TArray _ -> if keep then ty else TNever
    TNull -> if keep then ty else TNever
    TUnknown -> ty
    TNonPrimitive -> ty
    TAny -> ty
    TInfer -> ty
    _ -> if keep then TNever else ty
  update at name transform = case Map.lookup name env.values of
    Just b | not (beforeDeclaration env at b) -> put env name (b { ty = transform b.ty })
    _ -> env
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
      TLiteral value TNumber | Just n <- parseNumber value -> retain (n /= 0.0)
      _ -> ty
  distribute f t = case resolve env.defs t of
    TUnion types -> union (map f types)
    _ -> f t
  refineField narrowOne name t = case fieldsOf env.defs t of
    Just fs -> case fieldNamed name fs of
      Just field ->
        let constrained = distribute narrowOne (optional field.optional field.ty)
        in case constrained of
          TNever -> TNever
          _ -> TObject (map (\f -> if sameField f field then f { ty = constrained, optional = false } else f) fs)
      _ -> t
    _ -> t
  refine subject keep target =
    let refineOne t
          | isAny t, keep, Just _ <- predicate = target
          | isAny t = t
          | TBoolean <- t, TLiteral value TBoolean <- target, not keep =
              TLiteral (if value == "true" then "false" else "true") TBoolean
          | assignable env.defs t target = if keep then t else TNever
          | keep && assignable env.defs target t = target
          | keep, Just _ <- predicate, TObject _ <- resolve env.defs t, TObject _ <- resolve env.defs target =
              TIntersection [t, target]
          | keep = TNever
          | otherwise = t
    in case subject of
      Chain _ _ (Member _ (Optional (Identifier at name)) key)
        | keep /= assignable env.defs TUndefined target ->
          let present t = case resolve env.defs t of
                TNull -> TNever
                TUndefined -> TNever
                _ -> refineField refineOne key t
          in update at name (distribute present)
      Chain _ _ inner | keep /= assignable env.defs TUndefined target -> reached env inner
      Identifier at name -> update at name (distribute refineOne)
      Member _ (Identifier at name) field -> update at name (distribute (refineField refineOne field))
      _ -> env
