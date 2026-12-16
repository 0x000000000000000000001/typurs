module Typurs.Check.Scope where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.Bindings (functionScoped, mergedFieldErrors, mergeParameters, valueConflict, variableTypeErrors)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignable)
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Syntax (ClassDecl, Diagnostic, Expr(..), Stmt(..), Type(..))

type Binding =
  { at :: Int
  , ty :: Type
  , storage :: String
  , level :: Int
  , fn :: Int
  , assigned :: Boolean
  , declared :: Type
  , repeated :: Array Int
  }

type Context =
  { defs :: Definitions
  , values :: Map.Map String Binding
  , level :: Int
  , fn :: Int
  , fnLevel :: Int
  , initializing :: Int
  , loop :: Int
  , switchDepth :: Int
  , labels :: Map.Map String { fn :: Int, iteration :: Boolean }
  , noUncheckedIndexedAccess :: Boolean
  , result :: Type
  }

type Typed = { ty :: Type, errors :: Array Diagnostic }

ok :: Type -> Typed
ok ty = { ty, errors: [] }

invalid :: Diagnostic -> Typed
invalid problem = { ty: TAny, errors: [problem] }

empty :: Context
empty = { noUncheckedIndexedAccess: false, defs: Map.empty, values: Map.empty, level: 0, fn: 0, fnLevel: 0, initializing: -1, loop: -1, switchDepth: -1, labels: Map.empty, result: TInfer }

put :: Context -> String -> Binding -> Context
put env name binding = env { values = Map.insert name binding env.values }

bind :: Context -> Int -> String -> String -> Type -> Boolean -> Context
bind env at storage name ty assigned =
  put env name { at, ty, declared: ty, repeated: [], storage, assigned, level: env.level, fn: env.fn }

parentValue :: Context -> ClassDecl -> Type
parentValue env cls = case cls.parent of
  TNamed _ name _ -> case Map.lookup name env.values of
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
              members = if assigned && not cls.ambient then mergeMembers ty old else mergeMembers old ty
          in AliasBody merged.params members cls.at env.level true
        _ -> AliasBody cls.params ty cls.at env.level false
      defs = Map.insert cls.name entry env.defs
  in bind (env { defs = defs }) cls.at (if cls.ambient then "ambient-class" else "class") cls.name value assigned

-- A class is prebound and subsequently checked with inferred fields.
-- On the second visit replace its provisional members, retaining fields
-- contributed by any interface with the same name.
mergeMembers :: Type -> Type -> Type
mergeMembers (TObject own) (TObject other) =
  let extra field = case A.find (sameField field) own of
        Just _ -> false
        Nothing -> true
  in TObject (own <> A.filter extra other)
mergeMembers left right = TIntersection [left, right]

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
    Alias at name names body isInterface ->
      let define params ty = Map.insert name (AliasBody params ty at scope.env.level isInterface) scope.env.defs
          prior = Map.lookup name scope.env.defs
      in case prior of
        Just (AliasBody params old pos level canMerge) | level == scope.env.level ->
          if isInterface && (canMerge || classAt scope.env pos name) then
            let merged = mergeParameters scope.env.defs params names
                errors = if merged.valid then scope.errors else scope.errors <> inconsistent name
                issues = mergedFieldErrors (parameters scope.env.defs merged.params) old body
                members = if classAt scope.env pos name then mergeMembers body old else mergeMembers old body
            in { errors: errors <> issues, env: scope.env { defs = define merged.params members } }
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
    Function at name names ps result _ _ -> symbol scope at "function" name (TFunction names ps result) true
    Var at storage name ty value
      | storage == "var" && scope.env.level /= scope.env.fnLevel -> scope
      | fixedBinding scope.env storage ty value -> symbol scope at storage name ty true
      | otherwise -> symbol scope at storage name ty (A.elem storage ["ambient", "ambient-var", "ambient-fn"])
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
      Just old | old.level == scope.env.level && functionScoped old.storage && functionScoped storage ->
        scope { env = put scope.env name (old { repeated = A.snoc old.repeated at }) }
      Just old | old.level == scope.env.level && old.storage == "ambient-fn" && storage == "ambient-fn" ->
        let signatures = case old.ty of
              TIntersection ts -> A.snoc ts ty
              _ -> [old.ty, ty]
        in scope { env = put scope.env name (old { ty = TIntersection signatures }) }
      prior ->
        let issues = conflictWith prior scope.env at storage name
            next = if A.null issues then bind scope.env at storage name ty assigned else scope.env
        in { errors: scope.errors <> issues, env: next }

-- Walk only statements sharing a function scope. A nested function or
-- class owns its declarations, including every var inside its blocks.
foldVars :: forall a. (a -> Int -> String -> Type -> a) -> a -> Stmt -> a
foldVars add state stmt =
  let visit = foldl (foldVars add)
  in case stmt of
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
variable env at storage name ty assigned
  | storage == "var" || storage == "ambient-var" = case Map.lookup name env.values of
      Just b | b.fn == env.fn && functionScoped b.storage ->
        let first = b.at == at
            -- Invalid type references are already diagnosed at their source.
            conflicts = if first then [] else variableTypeErrors env.defs at name b.declared ty
            errors = if A.null conflicts || (A.null (typeErrors env.defs b.declared) && A.null (typeErrors env.defs ty))
                     then conflicts else []
            current = if first then b { declared = ty, ty = ty } else b
            value = current { assigned = assigned || b.assigned }
        in { errors, env: put env name value }
      Just b | b.fn == env.fn && b.level > env.fnLevel && (b.storage == "let" || b.storage == "const") ->
        { env, errors: [diagnostic at 2481 ("Cannot initialize outer scoped variable '" <> name <> "' in the same scope as block scoped declaration '" <> name <> "'.")] }
      _ -> { env, errors: [] }
  | otherwise = { env: bind env at storage name ty assigned, errors: [] }

readValue :: Context -> Int -> String -> Typed
readValue env at name = case Map.lookup name env.values of
  Nothing -> case name of
    "undefined" -> ok TUndefined
    "NaN" -> ok TNumber
    "Infinity" -> ok TNumber
    _ -> case Library.global name of
      Just ty -> ok ty
      Nothing -> invalid (unknownName at name)
  Just binding ->
    let lexical = binding.storage == "let" || binding.storage == "const"
        earlyRead = at < binding.at || env.initializing == binding.at
        pending = env.fn == binding.fn && (not binding.assigned || earlyRead && lexical)
        self = pending && env.initializing == binding.at
        before = pending && (self || at < binding.at) && not (functionScoped binding.storage)
        cycle = if self && inferred binding.ty then
            [diagnostic binding.at 7022 ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")]
          else []
        early = if before then [ diagnostic at 2448 ("Block-scoped variable '" <> name <> "' used before its declaration.") ] else []
        uninitialized = if pending && ((before && not self && inferred binding.ty) || not (assignable env.defs TUndefined binding.ty))
          then [ diagnostic at 2454 ("Variable '" <> name <> "' is used before being assigned.") ] else []
    in if binding.storage == "class" then
         { ty: binding.ty, errors: if before then [ diagnostic at 2449 ("Class '" <> name <> "' used before its declaration.") ] else [] }
       else { ty: if inferred binding.ty then TAny else binding.ty, errors: cycle <> early <> uninitialized }

-- Each edge sees an independent scope, so a refinement cannot leak into
-- sibling branches or change the declared type in the enclosing scope.
narrow :: Context -> Expr -> Boolean -> Context
narrow env expr positive = case expr of
  Unary _ "!" cond -> narrow env cond (not positive)
  Binary _ "instanceof" subject (Identifier at name) ->
    case Shape.constructSignature (resolve env.defs (readValue env at name).ty) of
      Just (TFunction [] _ target) -> refine subject positive target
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
                  Identifier _ name -> update name (objectGuard equal)
                  _ -> env
                "undefined" -> refine subject equal TUndefined
                "function" -> env
                "bigint" -> env
                _ -> if equal then refine subject true TNever else env
            _, Literal _ _ TNull -> refine x equal (nullable loose TNull)
            _, Literal _ _ TUndefined -> refine x equal (nullable loose TUndefined)
            _, Literal _ text ty -> refine x equal (TLiteral text ty)
            _, _ -> env
      in case a of
        Literal _ _ _ -> test b a
        _ -> test a b
  _ | positive -> refine expr false (TUnion [TUndefined, TNull])
  _ -> env
  where
  nullable loose ty = if loose then TUnion [TNull, TUndefined] else ty
  objectGuard keep ty = case resolve env.defs ty of
    TUnion ts -> union (map (objectGuard keep) ts)
    TObject _ -> if keep then ty else TNever
    TArray _ -> if keep then ty else TNever
    TNull -> if keep then ty else TNever
    TUnknown -> ty
    TNonPrimitive -> ty
    TAny -> ty
    TInfer -> ty
    _ -> if keep then TNever else ty
  update name transform = case Map.lookup name env.values of
    Nothing -> env
    Just b -> put env name (b { ty = transform b.ty })
  refine subject keep target =
    let refineOne t
          | isAny t = t
          | TBoolean <- t, TLiteral value TBoolean <- target, not keep =
              TLiteral (if value == "true" then "false" else "true") TBoolean
          | assignable env.defs t target = if keep then t else TNever
          | keep && assignable env.defs target t = target
          | keep = TNever
          | otherwise = t
        distribute f t = case resolve env.defs t of
          TUnion types -> union (map f types)
          _ -> f t
        refineField name t = case resolve env.defs t of
          TObject fs -> case fieldNamed name fs of
            Just field ->
              let constrained = distribute refineOne (optional field.optional field.ty)
              in case constrained of
                TNever -> TNever
                _ -> TObject (map (\f -> if f.name == name then f { ty = constrained, optional = false } else f) fs)
            _ -> t
          _ -> t
    in case subject of
      Identifier _ name -> update name (distribute refineOne)
      Member _ (Identifier _ name) field -> update name (distribute (refineField field))
      _ -> env
