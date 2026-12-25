module Typurs.Check.Classes (PendingCheck, ClassFinalDefs, ClassPending, ClassResult, MethodEntry, SeedEntry, CheckStep(..), mapStep, bindStep, runCheckStepSeq, checkClass, checkClassDeferred, checkClassStep, prepareBase, classExpression, construct, accessorErrors) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Either (Either(..))
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Typurs.Check.Initialization as Init
import Typurs.Check.FieldWrites as Writes
import Typurs.Check.FieldVariance as FieldVariance
import Data.Maybe (Maybe(..), fromMaybe, isNothing, maybe)
import Data.String (Pattern(..), joinWith, split)
import Typurs.Check.AccessorCycles as AccessorCycles
import Typurs.Check.Async as Async
import Typurs.Check.Bindings (ambientErrors, classMemberErrors)
import Typurs.Check.Calls (call, callWith, sharedSignatures)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.ClassOverloads as Overloads
import Typurs.Check.Decorators as Decorators
import Typurs.Check.Defaults as Defaults
import Typurs.Check.Destructure (destructure)
import Typurs.Check.Collection as Collection
import Typurs.Check.Library as Library
import Typurs.Check.Heritage (extendsErrors, implementsErrors)
import Typurs.Check.Relation (Use(..), assignable, assignableMember, fieldsOf)
import Typurs.Check.Structural (disjointWeak)
import Typurs.Check.Scope (Context, Scope, Typed, bind, captureParameters, captureParametersLeave, classArguments, classInstance, classReference, derivedClass, defineClass, defineClassWithBase, fixedArgument, nullish, parentValue, prepareClassBase, put)
import Typurs.Check.Validation (ambientReferenceErrors, KeyContext(..), computedKeyErrors, complexKeyErrors, typeErrors, indexSignatureErrors, hasNamedArityError)
import Typurs.Check.Types
import Typurs.Memo (sameTypeRef)
import Typurs.NameIndex as Names
import Typurs.Syntax (Field, FieldKind(..), TypeArg, ClassDecl, ClassMember, Diagnostic, Expr(..), Stmt(..), Type(..))

type Evaluate = Context -> Use -> Int -> Type -> Expr -> Typed

construct :: Context -> (Type -> Expr -> Typed) -> Int -> Type -> Type -> Array TypeArg -> Array Expr -> Typed
construct env arg at expected value types args =
  let defs = env.defs
      actual = Shape.constructorType defs value
      accessible info = info.access == "public" || info.owner == env.cold.className ||
        A.any (\c -> c.name == info.owner) env.cold.enclosingClasses ||
        (info.access == "protected" && A.elem info.owner env.cold.protectedOwners)
      denied info =
        let name = fromMaybe info.owner (A.last (split (Pattern "#") info.owner))
        in [diagnostic at (if info.access == "private" then 2673 else 2674)
             ("Constructor of class '" <> name <> "' is " <> info.access <> " and only accessible within the class declaration.")]
      blocked f = case f.kind of
        ClassConstructor info -> not (accessible info)
        _ -> abstractConstructor f
      blockedIssues actualType = case actualType of
        TObject fs -> case A.find blocked fs of
          Just {kind: ClassConstructor info} | not (accessible info) -> denied info
          Just {kind: AbstractClass info _} | not (accessible info) -> denied info
          Just f | abstractConstructor f -> [diagnostic at 2511 "Cannot create an instance of an abstract class."]
          _ -> []
        _ -> []
      typesOf owner = Shape.constructorType defs owner
      restricted = case actual of
        TUnion parts -> A.take 1 (A.concatMap (blockedIssues <<< typesOf) parts)
        other -> blockedIssues other
      available = case actual of
        TUnion parts -> case sharedSignatures defs (map (Shape.constructSignatures <<< typesOf) parts) of
          Just fn -> [fn]
          Nothing -> []
        _ -> Shape.constructSignatures actual
  in case available of
    signatures | not (A.null signatures) ->
      let signature = case signatures of
            [one] -> one
            _ -> TIntersection signatures
          checked = callWith TInfer expected env arg at (Collection.signature defs arg types args (receiverType value signature)) types args
      in if A.null restricted then checked else checked { errors = restricted }
    _ ->
      let fallback = call env arg at (if isAny actual then actual else TInfer) types args
          implicit = [diagnostic at 7009 "'new' expression, whose target lacks a construct signature, implicitly has an 'any' type."]
          issues = case actual of
            _ | isAny actual -> []
            TFunction _ _ _ -> implicit
            TObject fs | A.any isCall fs -> implicit
            _ -> [diagnostic (at + 1) 2351 ("This expression is not constructable.\n  Type '" <> describeType value <> "' has no construct signatures.")]
      in fallback { errors = issues <> fallback.errors }

type RunBlock = Context -> Context -> Array Stmt -> Scope

-- A class expression binds its optional name only within its own body.
-- Carry the instance shape in the constructor result across that boundary.
type FieldContext =
  { target :: Type
  , evaluate :: Context -> Type -> Expr -> Typed
  , binding :: Maybe { at :: Int, storage :: String, name :: String }
  }

classExpression :: Evaluate -> RunBlock -> FieldContext -> Context -> ClassDecl -> Typed
classExpression check run hint env cls =
  let local = env { level = env.level + 1, defs = Map.delete cls.name env.defs }
      result = checkClassForm false (Just hint) check run (defineClass local cls true) cls
      value = case Map.lookup cls.name result.env.values, Map.lookup cls.name result.env.defs of
        Just binding, Just (AliasBody params instanceTy _ _ _) ->
          inlineAlias cls.name params instanceTy binding.ty
        _, _ -> TAny
  in { ty: value, errors: result.errors }

-- A nested class introduces a new receiver, while protected access can
-- still be granted by an enclosing class. Look up the closest one first.
enclosing :: Context -> ClassDecl -> Array { name :: String, at :: Int }
enclosing env cls = A.cons { name: cls.name, at: cls.at } env.cold.enclosingClasses

type PendingCheck = { weight :: Int, run :: Unit -> Array Diagnostic }

type ClassFinalDefs =
  { outerEnv :: Context
  , env :: Context
  , defs :: Definitions
  , instDefs :: Definitions
  , statDefs :: Definitions
  , ctorDefs :: Definitions
  , sEnv :: Context
  , sInstDefs :: Definitions
  , sStatDefs :: Definitions
  , completed :: Context
  , contractDefs :: Definitions
  }

type ClassPending = { weight :: Int, run :: ClassFinalDefs -> Array Diagnostic }

type MethodEntry = { item :: ClassMember, errors :: Array Diagnostic, pending :: Array ClassPending }

type SeedEntry = { at :: Int, ty :: Type, errors :: Array Diagnostic }

data CheckStep a
  = CheckDone a
  | CheckFork (Array (Unit -> MethodEntry)) (Array MethodEntry -> CheckStep a)
  | CheckForkSeeds (Array (Unit -> SeedEntry)) (Array SeedEntry -> CheckStep a)

mapStep :: forall a b. (a -> b) -> CheckStep a -> CheckStep b
mapStep f (CheckDone a) = CheckDone (f a)
mapStep f (CheckFork thunks k) = CheckFork thunks (\res -> mapStep f (k res))
mapStep f (CheckForkSeeds thunks k) = CheckForkSeeds thunks (\res -> mapStep f (k res))

bindStep :: forall a b. CheckStep a -> (a -> CheckStep b) -> CheckStep b
bindStep (CheckDone a) f = f a
bindStep (CheckFork thunks k) f = CheckFork thunks (\res -> bindStep (k res) f)
bindStep (CheckForkSeeds thunks k) f = CheckForkSeeds thunks (\res -> bindStep (k res) f)

runCheckStepSeq :: forall a. CheckStep a -> a
runCheckStepSeq (CheckDone a) = a
runCheckStepSeq (CheckFork thunks k) = runCheckStepSeq (k (map (\f -> f unit) thunks))
runCheckStepSeq (CheckForkSeeds thunks k) = runCheckStepSeq (k (map (\f -> f unit) thunks))

checkClass :: Evaluate -> RunBlock -> Context -> ClassDecl -> Scope
checkClass check run env cls =
  let res = checkClassForm false Nothing check run env cls
  in { env: res.env, errors: res.errors }

type ClassResult = { env :: Context, errors :: Array Diagnostic, pending :: Maybe Definitions -> Array PendingCheck, allDeferred :: Boolean }

checkClassDeferred :: Evaluate -> RunBlock -> Context -> ClassDecl -> ClassResult
checkClassDeferred = checkClassForm true Nothing

checkClassStep :: Boolean -> Evaluate -> RunBlock -> Context -> ClassDecl -> CheckStep ClassResult
checkClassStep provisional = checkClassFormStep provisional true true Nothing

-- Even a declaration-only pass must bind the constructor returned by
-- a base expression before deriving the static and instance members.
prepareBase :: Evaluate -> Context -> ClassDecl -> Scope
prepareBase check env cls = case cls.baseExpression, cls.parent of
  Just expr, TNamed at name _ ->
    -- The operand runs in the outer value scope. Class parameters
    -- are visible only to the type arguments after that operand.
    let restricted = foldl (\table p -> Map.insert p.name StaticParameter table) env.defs cls.params
        actual = check (env { defs = restricted }) Assignment at TInfer expr
        local = bind env at "const" name actual.ty true
        report d = if d.code == 2302 && not (A.null cls.params) then diagnostic d.at 2562
          "Base class expressions cannot reference class type parameters." else d
    in { env: defineClass local cls true, errors: map report actual.errors }
  _, _ -> { env, errors: [] }

checkClassForm :: Boolean -> Maybe FieldContext -> Evaluate -> RunBlock -> Context -> ClassDecl -> ClassResult
checkClassForm defer expression check run env cls =
  runCheckStepSeq (checkClassFormStep false false defer expression check run env cls)

checkClassFormStep :: Boolean -> Boolean -> Boolean -> Maybe FieldContext -> Evaluate -> RunBlock -> Context -> ClassDecl -> CheckStep ClassResult
checkClassFormStep provisional useFork defer expression check run env cls =
  let prepared = prepareBase check env cls
      base = parentValue prepared.env cls
      initialize state b =
        let receiver = case Map.lookup cls.name state.env.values of
              Just binding -> binding.ty
              Nothing -> TAny
            defs = foldl (\table p -> Map.insert p.name StaticParameter table) state.env.defs cls.params
            current = state.env
            local = current { level = current.level + 1, defs = defs
                            , cold = current.cold
                                { className = cls.name, enclosingClasses = enclosing current cls
                                , privateNames = Shape.privateNames cls <> current.cold.privateNames
                                , protectedOwners = Shape.protectedOwners base, constructorFn = -1
                                , generator = Nothing, async = true, result = TInfer
                                , loop = -1, switchDepth = -1, labels = Map.empty } }
            self = bind (classArguments local b.at false) b.at "this" "this" receiver true
            block = run current (bind self b.at "super" "super" base true) b.body
        in block { errors = state.errors <> block.errors }
  in mapStep (\result ->
       if provisional then { env: result.env, errors: [], pending: \_ -> [], allDeferred: false }
       else
         let checked = foldl initialize { env: result.env, errors: result.errors } cls.staticBlocks
         in { env: checked.env, errors: prepared.errors <> checked.errors, pending: result.pending
            , allDeferred: result.allDeferred && A.null cls.staticBlocks && A.null prepared.errors })
     (checkMembersStep provisional useFork defer expression check prepared.env cls)

-- Field initializers precede method inference. A method can therefore use
-- fields declared later, including fields without type annotations.
checkMembersStep :: Boolean -> Boolean -> Boolean -> Maybe FieldContext -> Evaluate -> Context -> ClassDecl -> CheckStep ClassResult
checkMembersStep provisional useFork defer expression check outerEnv cls =
  let classBase = prepareClassBase outerEnv cls
      base = classBase.base
      env = if A.null cls.params then outerEnv else (captureParameters outerEnv cls.params).env
      defs = parameters env.defs cls.params
      privateNames = Shape.privateNames cls <> env.cold.privateNames
      protectedOwners = Shape.protectedOwners base
      self = Shape.reference cls
      nullBase = case cls.parent, base of
        TNamed _ "null" _, _ -> true
        _, TNull -> true
        _, _ -> false
      memberDefs current static =
        let scoped = if static then foldl (\table p -> Map.insert p.name StaticParameter table) current.defs cls.params
                     else Map.insert "this" (Parameter self) (parameters current.defs cls.params)
            thisVal = if static then Shape.classValue cls base else self
        in if Set.member "this" current.cold.queries
           then Map.insert (queryKey "this") (AliasBody [] thisVal cls.at current.level false) scoped
           else scoped
      instDefs0 = memberDefs env false
      statDefs0 = memberDefs env true
      ctorDefs0 = Map.delete "this" instDefs0
      canApplyFinal fDefs = isNothing cls.baseExpression && isNothing expression
        && not (A.any (\p -> Map.member p.name fDefs || Map.member ("#captured#" <> p.name) fDefs) cls.params)
      receiverField f = case f.ty of
        TNamed _ "this" [] -> not f.isStatic
        _ -> false
      exprUsesReceiver = case _ of
        Arrow _ ns ps ret _ stmts ->
          usesReceiver ret || A.any (\p -> usesReceiver p.ty) ps ||
            A.any (\p -> usesReceiver p.constraint || usesReceiver p.defaultType) ns ||
            A.any stmtUsesReceiver stmts
        Cast _ e ty -> usesReceiver ty || exprUsesReceiver e
        Satisfies _ e ty -> usesReceiver ty || exprUsesReceiver e
        Call _ fn targs args -> exprUsesReceiver fn || A.any (usesReceiver <<< _.ty) targs || A.any exprUsesReceiver args
        New _ fn targs args -> exprUsesReceiver fn || A.any (usesReceiver <<< _.ty) targs || A.any exprUsesReceiver args
        Binary _ _ _ a b -> exprUsesReceiver a || exprUsesReceiver b
        Unary _ _ e -> exprUsesReceiver e
        Conditional _ c a b -> exprUsesReceiver c || exprUsesReceiver a || exprUsesReceiver b
        Member _ e _ -> exprUsesReceiver e
        Index _ a b -> exprUsesReceiver a || exprUsesReceiver b
        ArrayLit _ xs -> A.any exprUsesReceiver xs
        ObjectLit _ ps -> A.any (\p -> exprUsesReceiver p.value) ps
        Optional e -> exprUsesReceiver e
        Chain _ _ e -> exprUsesReceiver e
        Spread _ e -> exprUsesReceiver e
        _ -> false
      stmtUsesReceiver = case _ of
        Var _ _ _ ty val -> usesReceiver ty || exprUsesReceiver val
        Destructure _ _ ty val -> usesReceiver ty || exprUsesReceiver val
        Return _ e -> exprUsesReceiver e
        Expression e -> exprUsesReceiver e
        Block xs -> A.any stmtUsesReceiver xs
        If _ a b -> A.any stmtUsesReceiver a || A.any stmtUsesReceiver b
        Loop a _ _ b -> A.any stmtUsesReceiver a || A.any stmtUsesReceiver b
        ForEach _ _ _ _ a _ b -> A.any stmtUsesReceiver a || A.any stmtUsesReceiver b
        _ -> false
      contextWith mDefs current decl m =
        let receiver = case m.ty of
              _ | m.isStatic -> Shape.classValue decl base
              _ | usesReceiver m.ty -> TNamed m.at "this" []
              _ | not m.method && not (Shape.isConstructor m) && inferred m.ty -> TNamed m.at "this" []
              _ | Arrow _ _ _ output _ stmts <- m.value, usesReceiver output || A.any stmtUsesReceiver stmts -> TNamed m.at "this" []
              _ | Shape.isConstructor m && A.any receiverField decl.members -> TNamed m.at "this" []
              -- Keep the class and its arguments for ordinary checking.
              -- A declaration must still distinguish this polymorphic
              -- receiver from an independently constructed instance.
              _ -> case self of
                TNamed _ name args -> TNamed Shape.receiverSite name args
                _ -> self
            -- An unbound extends operand already has a diagnostic. Static
            -- super still has a base syntactically, so do not add TS2335.
            super
              | nullBase = TNull
              | not m.isStatic = Shape.baseType cls base
              | inferred base && not (inferred cls.parent) = TAny
              | otherwise = base
            ctorFn = if Shape.isConstructor m then current.fn + 1 else -1
            superCall = if ctorFn < 0 || inferred cls.parent || nullBase then super else
              case map (\ps -> TFunction [] ps TVoid) (Shape.superParameters decl base) of
                [one] -> one
                signatures -> TIntersection signatures
            receiverEnv = bind (current { defs = mDefs
              , cold = current.cold { className = cls.name, enclosingClasses = enclosing current cls, protectedOwners = protectedOwners, privateNames = privateNames, constructorFn = ctorFn, superCall = superCall } }) m.at "this" "this" receiver true
            arguments = classArguments receiverEnv m.at m.method
            local = case m.value of
              Arrow _ _ _ _ info _ | ctorFn >= 0 && info.ownsNewTarget ->
                bind arguments m.at "new.target" "new.target" (Shape.classValue decl base) true
              _ -> arguments
        in bind local m.at "super" "super" super true
      context current decl m = contextWith (memberDefs current m.isStatic) current decl m
      ctor = Shape.constructor cls
      body = case ctor of
        Just {value: Arrow _ _ _ _ _ stmts} -> stmts
        _ -> []
      -- A public signature allows omission or explicit undefined for a
      -- defaulted argument. Constructor writes see the local value after
      -- evaluating its initializer, including earlier parameter bindings.
      -- The ordinary method pass remains responsible for diagnostics.
      bindInput state p =
        let ty = optional p.optional p.ty
            evaluate local target value = check local Assignment (first value) target value
        in case p.pattern of
          Nothing -> state { env = bind state.env p.at "parameter" p.name ty true }
          Just pattern -> destructure check evaluate state.env "parameter" pattern ty (Missing p.at)
      ctorScope = case ctor of
        Just m@{value: Arrow _ _ ps _ _ _}
          | A.any (\f -> not f.method && not f.isStatic && inferred f.ty) cls.members ->
              let outer = context env cls m
                  inner = outer { level = outer.level + 1, fn = outer.fn + 1, cold = outer.cold { fnLevel = outer.level + 1 } }
              in Just (Defaults.parameters check bindInput inner ps ps).scope.env
        _ -> Nothing
      hasUninitImplicitField = A.any (\f -> not f.method && not f.isStatic && inferred f.ty && case f.value of
        Missing _ -> true
        _ -> false) cls.members
      evaluateWrite local value = (check local Assignment (first value) TInfer value).ty
      writes = if provisional && not hasUninitImplicitField then Map.empty
               else Writes.collect evaluateWrite (context env cls) cls ctorScope body
      -- Null bases, including expressions and aliases, have no super
      -- constructor. Keep the original expression for binding and emit.
      initializationClass current = case current.parent of
        TNamed at _ _ | nullBase -> current { parent = TNamed at "null" [] }
        _ -> current
      nonMethodFields = A.filter (\m -> not m.method && m.parameter < 0) cls.members
      hasUninitField = A.any (\m -> case m.value of
        Missing _ -> true
        _ -> false) nonMethodFields
      deferInitAnalysis = defer && isNothing expression && not provisional && not hasUninitField && A.length nonMethodFields <= 1 && Map.isEmpty writes
      analysis = if provisional || deferInitAnalysis then { pending: Set.empty, dependencies: Map.empty, errors: [] }
                 else Init.analyze env (Map.insert "this" (Parameter self) defs) (initializationClass cls) ctor body writes
      -- The first property declaration determines the symbol's type for
      -- implicit-any and definite assignment. Keep each subsequent type
      -- intact for declaration compatibility diagnostics.
      earlier m =
        let matches f = f.at < m.at && f.name == m.name && not f.method && f.isStatic == m.isStatic &&
              inferred f.indexKey && inferred f.computed && (f.access == "private-id") == (m.access == "private-id")
        in A.find matches cls.members
      sigWeight = go 0
        where
        go acc t
          | acc >= 256 = 256
          | otherwise = case t of
              TConditional _ p b y n -> go (go (go (go (acc + 16) p) b) y) n
              TMapped mm -> go (go (acc + 16) mm.keys) mm.value
              TIndexed _ o k -> go (go (acc + 4) o) k
              TUnion ts -> foldl go (acc + 2) ts
              TIntersection ts -> foldl go (acc + 2) ts
              TObject fs -> foldl (\a f -> go a f.ty) (acc + 2) fs
              TFunction ns ps r -> foldl (\a p -> go a p.ty) (foldl (\a n -> go a n.constraint) (go (acc + 4) r) ns) ps
              TNamed _ _ as -> foldl (\a arg -> go a arg.ty) (acc + 1) as
              TArray x -> go (acc + 1) x
              TReadonlyArray x -> go (acc + 1) x
              TTuple _ xs -> foldl (\a s -> go a (slotType s)) (acc + 1) xs
              _ -> acc
      validNamedArity checkThis table ty = not (hasNamedArityError checkThis table ty)
      stmtWeight stmts = goStmts 0 stmts
        where
        cap = 64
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
              Call _ fn _ args -> A.foldl goExpr (goExpr (a + 2) fn) args
              New _ fn _ args -> A.foldl goExpr (goExpr (a + 3) fn) args
              Arrow _ _ _ _ _ b -> goStmts (a + 2) b
              ObjectLit _ props -> A.foldl (\acc p -> goExpr (acc + 1) p.value) a props
              ArrayLit _ elems -> A.foldl goExpr a elems
              Member _ obj _ -> goExpr a obj
              Index _ obj k -> goExpr (goExpr a obj) k
              Optional x -> goExpr a x
              Chain _ _ x -> goExpr a x
              Spread _ x -> goExpr a x
              Unary _ _ x -> goExpr a x
              Binary _ _ _ l r -> goExpr (goExpr a l) r
              Conditional _ c t f -> goExpr (goExpr (goExpr a c) t) f
              Cast _ x _ -> goExpr a x
              Satisfies _ x _ -> goExpr a x
              _ -> a
      exprWeight e = stmtWeight [Expression e]
      hasValueReturn = A.any hasRetStmt
        where
        hasRetStmt = case _ of
          Return _ (Missing _) -> false
          Return _ _ -> true
          Block xs -> A.any hasRetStmt xs
          If _ t f -> A.any hasRetStmt t || A.any hasRetStmt f
          Loop _ _ _ b -> A.any hasRetStmt b
          ForEach _ _ _ _ b1 _ b2 -> A.any hasRetStmt b1 || A.any hasRetStmt b2
          Switch _ cs -> A.any (A.any hasRetStmt <<< _.body) cs
          Try b mc f -> A.any hasRetStmt b || (case mc of
            Just c -> A.any hasRetStmt c.body
            Nothing -> false) || A.any hasRetStmt f
          Labelled _ _ s -> hasRetStmt s
          _ -> false
      returnsFinalThis stmts = case A.unsnoc stmts of
        Just { init, last: Return _ (Identifier _ "this") } -> not (A.any hasRetOrThrow init)
        _ -> false
        where
        hasRetOrThrow = case _ of
          Return _ _ -> true
          Throw _ -> true
          Block xs -> A.any hasRetOrThrow xs
          If _ t f -> A.any hasRetOrThrow t || A.any hasRetOrThrow f
          Loop _ _ _ b -> A.any hasRetOrThrow b
          ForEach _ _ _ _ b1 _ b2 -> A.any hasRetOrThrow b1 || A.any hasRetOrThrow b2
          Switch _ cs -> A.any (A.any hasRetOrThrow <<< _.body) cs
          Try b mc f -> A.any hasRetOrThrow b || (case mc of
            Just c -> A.any hasRetOrThrow c.body
            Nothing -> false) || A.any hasRetOrThrow f
          Labelled _ _ s -> hasRetOrThrow s
          _ -> false
      simpleParam p = not (inferred p.ty)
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
      hasInferTy = case _ of
        TInfer -> true
        TFunction _ ps ret -> hasInferTy ret || A.any (hasInferTy <<< _.ty) ps
        TArray t -> hasInferTy t
        TReadonlyArray t -> hasInferTy t
        TTuple _ ts -> A.any hasInferTy ts
        TSlot _ _ _ _ t -> hasInferTy t
        TUnion ts -> A.any hasInferTy ts
        TIntersection ts -> A.any hasInferTy ts
        TObject fs -> A.any (hasInferTy <<< _.ty) fs
        TNamed _ _ args -> A.any (hasInferTy <<< _.ty) args
        _ -> false
      field updated m =
        let keyContext
              | not m.method = ClassField
              | cls.ambient = AmbientMethod
              | m.abstract = MethodOverload
              | otherwise = Method
            keyErrorsIn keyDefs = case m.computed of
              _ | Just expr <- m.keyExpr ->
                -- A computed key shares the enclosing super binding. Its own
                -- class type parameters and receiver are unavailable.
                let outer = if m.method then env { fn = env.fn + 1 } else env { cold = env.cold { propertyFn = env.fn } }
                    scope = bind (outer { defs = memberDefs outer true }) m.at "computed-this" "this" self true
                    checked = check scope Assignment (first expr) TInfer expr
                    ty = apparent keyDefs checked.ty
                    invalid = if assignable keyDefs ty (TUnion [TString, TNumber, TSymbol]) then []
                              else [diagnostic m.at 2464 "A computed property name must be of type 'string', 'number', 'symbol', or 'any'."]
                    syntax = complexKeyErrors keyContext m.at
                    contextual d
                      | d.code == 2302 = diagnostic d.at 2467 "A computed property name cannot reference a type parameter from its containing type."
                      | d.code == 2660 || d.code == 2337 = diagnostic d.at 2466 "'super' cannot be referenced in a computed property name."
                      | otherwise = d
                in syntax <> map contextual checked.errors <> invalid
              TQuery at name _ | name == cls.name -> [diagnostic at 2449 ("Class '" <> cls.name <> "' used before its declaration.")]
              _ -> computedKeyErrors keyDefs keyContext m.at m.computed
            keyErrors _ = keyErrorsIn defs
            annotationDefs0 =
              if Shape.isConstructor m then ctorDefs0
              else if m.isStatic then statDefs0
              else instDefs0
            annotationDefsFor fd =
              if Shape.isConstructor m then fd.ctorDefs
              else if m.isStatic then fd.statDefs
              else fd.instDefs
            computeAnnotation _ = keyErrors unit <> typeErrors annotationDefs0 m.ty
            computeAnnotationIn fd = keyErrorsIn fd.defs <> typeErrors (annotationDefsFor fd) m.ty
            uninitialized = case m.value of
              Missing _ -> true
              _ -> false
            signatures _ = case m.ty of
              _ | cls.ambient && m.access == "private" -> []
              TFunction names ps _ | Shape.signatureOnly m && Shape.isConstructor m ->
                ambientErrors m.at m.name (TFunction names ps TVoid)
              _ | Shape.signatureOnly m -> ambientErrors m.at m.name m.ty
              _ -> []
            deferMethodSig = defer && m.method && not (uninitialized && m.accessor /= "") && (cls.ambient || m.abstract || Shape.signatureOnly m)
            deferInitField = defer && isNothing expression && not m.method && m.parameter < 0 && not uninitialized
              && not (inferred m.ty) && not (cls.ambient || m.declared) && validNamedArity false annotationDefs0 m.ty
            deferUninitField = defer && isNothing expression && not m.method && m.parameter < 0 && uninitialized
              && not (inferred m.ty) && validNamedArity false annotationDefs0 m.ty
            deferArrowField = case m.value of
              Arrow _ ns ps result spec mBody
                | defer && isNothing expression && not m.method && m.parameter < 0
                , inferred m.ty && not (cls.ambient || m.declared)
                , (provisional || not (hasInferTy result)) && not spec.generator && A.all simpleParam ps
                , env.fn == 0 ->
                  let fDefs = if m.isStatic then statDefs0 else instDefs0
                      knownTy = if A.null ns then TFunction [] (publicParams ps) result
                                else captureParametersLeave (env { defs = fDefs }) ns ns (publicParams ps) result
                  in if provisional then
                       let elided = if hasInferTy knownTy then elideInferTy knownTy else knownTy
                       in Just { item: m { ty = elided }, errors: [], pending: [] }
                     else if not (hasInferTy knownTy) then
                       Just { item: m { ty = knownTy }, errors: []
                            , pending: [{ weight: 1 + stmtWeight mBody
                                        , run: \fd ->
                                            let local = case updated of
                                                  Just current -> context (defineClass fd.env current true) current m
                                                  Nothing -> contextWith (if m.isStatic then fd.statDefs else fd.instDefs) fd.env cls m
                                                depth = if m.isStatic then local.fn else local.fn + 1
                                                scope = local { fn = depth, cold = local.cold { propertyFn = depth } }
                                            in computeAnnotationIn fd <> (check scope Assignment m.at TInfer m.value).errors }] }
                     else Nothing
              _ -> Nothing
        in if deferMethodSig then
             { item: m, errors: [], pending: if provisional then [] else [{ weight: max 2 (sigWeight m.ty), run: \fd -> computeAnnotationIn fd <> signatures unit }] }
           else if deferInitField then
             if provisional then { item: m { ty = m.ty }, errors: [], pending: [] }
             else
               let thunk = { weight: 1 + exprWeight m.value + sigWeight m.ty / 2
                           , run: \fd ->
                               let local = case updated of
                                     Just current -> context (defineClass fd.env current true) current m
                                     Nothing -> contextWith (if m.isStatic then fd.statDefs else fd.instDefs) fd.env cls m
                                   depth = if m.isStatic then local.fn else local.fn + 1
                                   scope = local { fn = depth, cold = local.cold { propertyFn = depth } }
                               in computeAnnotationIn fd <> (check scope Assignment m.at (optional m.optional m.ty) m.value).errors }
               in { item: m { ty = m.ty }, errors: [], pending: [thunk] }
           else if deferUninitField then
             if provisional then { item: m { ty = m.ty }, errors: [], pending: [] }
             else
               let assigned = not (Set.member m.at analysis.pending)
                   prior = if not assigned && inferred m.indexKey && inferred m.computed && isNothing m.keyExpr then earlier m else Nothing
                   pending = case prior of
                     Just f -> Set.member f.at analysis.pending ||
                       (A.null body && not cls.ambient && not m.isStatic && not m.definite && not m.declared &&
                        not m.abstract && not f.optional && not (assignable defs TUndefined f.ty))
                     Nothing -> not assigned
                   issues = if m.literalName || not pending then [] else [diagnostic m.at 2564 ("Property '" <> m.name <> "' has no initializer and is not definitely assigned in the constructor.")]
               in { item: m { ty = m.ty }, errors: issues, pending: [{ weight: max 1 (sigWeight m.ty / 2), run: computeAnnotationIn }] }
           else case deferArrowField of
            Just deferred -> if provisional then deferred { errors = [], pending = [] } else deferred
            Nothing ->
             if m.parameter >= 0 then
                  let ty = if not (inferred m.ty) then m.ty else case ctorScope of
                        Just local | Just p <- Map.lookup m.name local.values, p.at == m.at, not (inferred p.ty) -> p.ty
                        _ -> TAny
                  in { item: m { ty = ty }, errors: [], pending: [] }
                else if m.method && uninitialized && m.accessor /= "" then
                  let annotation = if provisional || (cls.ambient && m.access == "private") then [] else computeAnnotation unit
                      sibling kind = A.find (\s -> s.accessor == kind && s.name == m.name && s.isStatic == m.isStatic
                        && (s.access == "private-id") == (m.access == "private-id")) cls.members
                      message = "Property '" <> m.name <> "' implicitly has type 'any', because its "
                      complete ty issues' = { item: m { ty = ty }
                                           , errors: if provisional || (cls.ambient && m.access == "private") then [] else annotation <> issues'
                                           , pending: [] }
                  in case m.accessor, m.ty of
                    "get", TFunction ns ps TInfer -> case sibling "set" of
                      Just {ty: TFunction _ [p] _} -> complete (TFunction ns ps (if inferred p.ty then TAny else p.ty)) []
                      _ -> complete (TFunction ns ps TAny) [diagnostic m.at 7033 (message <> "get accessor lacks a return type annotation.")]
                    "set", TFunction ns [p] ret | inferred p.ty ->
                      let fill ty = TFunction ns [p { ty = ty }] ret
                          issue = diagnostic m.at 7032 (message <> "set accessor lacks a parameter type annotation.")
                      in case sibling "get" of
                        Just {ty: TFunction _ _ ty} | not (inferred ty) -> complete (fill ty) []
                        Just _ -> complete (fill TAny) [issue]
                        Nothing -> complete (fill TAny) [issue, diagnostic p.at 7006 ("Parameter '" <> p.name <> "' implicitly has an 'any' type.")]
                    _, _ -> complete m.ty []
                else if m.method then
                  if provisional then
                    { item: m, errors: [], pending: [] }
                  else if cls.ambient || m.abstract || Shape.signatureOnly m then
                    { item: m, errors: computeAnnotation unit <> signatures unit, pending: [] }
                  else if defer && isNothing expression && isNothing m.keyExpr && not (inferred m.computed) then
                    { item: m, errors: [], pending: [{ weight: 1, run: \fd -> keyErrorsIn fd.defs }] }
                  else
                    { item: m, errors: keyErrors unit, pending: [] }
                else
                  let annotation = if provisional then [] else computeAnnotation unit
                      invalidReference =
                        if provisional then hasNamedArityError false annotationDefs0 m.ty
                        else case m.ty of
                          TNamed pos _ _ -> A.any (\d -> d.at == pos && A.elem d.code [2314, 2315, 2707]) annotation
                          _ -> false
                      declaredTy = if invalidReference then TAny else m.ty
                      implicit = inferred declaredTy
                      assigned = invalidReference || not (Set.member m.at analysis.pending)
                  in if uninitialized then
                  let ty
                        | not implicit = declaredTy
                        | m.isStatic && m.name == "prototype" && m.access /= "private-id" = TAny
                        | otherwise = Writes.infer source writes m
                      source local value = case updated of
                        Just current -> evaluateWrite (context (defineClass local current true) current m) value
                        Nothing -> evaluateWrite local value
                      implicitType = case ty of
                        TInfer -> "any"
                        TArray TInfer -> "any[]"
                        _ -> ""
                      prior = if (implicitType /= "" || not assigned) && inferred m.indexKey && inferred m.computed
                              && isNothing m.keyExpr then earlier m else Nothing
                      pending = if provisional then false else case prior of
                        Just f -> Set.member f.at analysis.pending ||
                          (A.null body && not cls.ambient && not m.isStatic && not m.definite && not m.declared &&
                           not m.abstract && not f.optional && not (assignable defs TUndefined f.ty))
                        Nothing -> not assigned
                      -- Direct literal names are exempt from the declaration
                      -- diagnostic. Reads still require definite assignment.
                      issues = if provisional || m.literalName || not pending then [] else [diagnostic m.at 2564 ("Property '" <> m.name <> "' has no initializer and is not definitely assigned in the constructor.")]
                      missing = if provisional then []
                        else if implicitType /= "" && isNothing prior && inferred m.indexKey && not (cls.ambient && (m.access == "private" || m.access == "private-id")) then
                          [diagnostic m.at 7008 ("Member '" <> m.name <> "' implicitly has an '" <> implicitType <> "' type.")]
                        else []
                      actual = case ty of
                        TInfer -> TAny
                        TArray TInfer -> TArray TAny
                        _ -> ty
                  in { item: m { ty = actual }, errors: if provisional then [] else annotation <> issues <> missing, pending: [] }
                else
                  let local = case updated of
                        Just current -> context (defineClass env current true) current m
                        Nothing -> context env cls m
                      -- Every property starts its own flow container. Only
                      -- instance fields defer lexical reads until construction.
                      depth = if m.isStatic then local.fn else local.fn + 1
                      scope = local { fn = depth, cold = local.cold { propertyFn = depth } }
                      -- A class expression can inherit context for static fields.
                      -- Infer each initializer with that hint, then check the
                      -- class as a whole to avoid excess-property errors here.
                      checked = case expression of
                        Just hint | implicit && m.isStatic && not m.method && not (inferred hint.target) ->
                          let key = case m.computed of
                                TInfer -> TLiteral (show m.name) TString
                                other -> resolve env.defs other
                              target = case apparent env.defs hint.target of
                                TUnion parts -> TUnion (A.filter (not <<< nullish env.defs) parts)
                                other -> other
                          in case project (resolve env.defs) target key of
                            Just expected -> hint.evaluate scope expected m.value
                            Nothing -> check scope Assignment m.at (optional m.optional declaredTy) m.value
                        _ -> check scope Assignment m.at (optional m.optional declaredTy) m.value
                      -- Class fields adopt the declaration-site type of an
                      -- explicitly annotated initializer reference.
                      source = case m.value of
                        Identifier _ key | Just b <- Map.lookup key scope.values, b.explicit, not (inferred b.declared) -> b.declared
                        _ -> checked.ty
                      ambient = if provisional then []
                                else if (cls.ambient || m.declared) && m.readonly && implicit
                                then ambientReferenceErrors scope.defs m.value checked.ty else []
                      keepLiteral = m.readonly || fixedArgument scope m.value || case m.value of
                        Cast _ _ _ -> true
                        _ -> false
                      methodFieldKind = case _ of
                        MethodKey -> true
                        ComputedMethod _ -> true
                        ClassProperty _ _ info -> info.method || info.bivariant
                        _ -> false
                      isBivariantInit =
                        if not implicit then false
                        else
                          let targetProp = case m.value of
                                Member _ recv prop -> Just { recv, prop }
                                Index _ recv (Literal _ raw TString) -> Just { recv, prop: unquote raw }
                                _ -> Nothing
                          in case targetProp of
                            Nothing -> false
                            Just { recv, prop } -> case recv of
                              Identifier _ "this" ->
                                let membersNow = case updated of
                                      Just current -> current.members
                                      Nothing -> cls.members
                                in A.any (\f -> f.name == prop && f.isStatic == m.isStatic && ((f.method && f.accessor == "") || f.bivariant)) membersNow
                                   || case Map.lookup "this" scope.values >>= (\b -> fieldsOf scope.defs b.ty) >>= readField prop of
                                        Just f -> methodFieldKind f.kind
                                        Nothing -> false
                              _ -> case fieldsOf scope.defs (check scope Assignment m.at TInfer recv).ty >>= readField prop of
                                Just f -> methodFieldKind f.kind
                                Nothing -> false
                  in { item: m { ty = if not implicit then declaredTy else if keepLiteral then source else widen source, bivariant = m.bivariant || isBivariantInit }
                     , errors: if provisional then [] else annotation <> checked.errors <> ambient, pending: [] }
      -- A structural comparison can read a field indirectly while
      -- inferring it. Reuse the ordinary property dependency graph.
      inspect m value = evaluateWrite (context env cls m) value
      dependencies = if provisional then analysis else case FieldVariance.dependency defs cls inspect of
        Nothing -> analysis
        Just at ->
          let add prior = Just (A.cons at (fromMaybe [] prior))
          in analysis { dependencies = Map.alter add at analysis.dependencies }
      fields = Init.inferFields cls dependencies field
      typed = cls { members = map _.item fields }
      -- Instance methods can run after flow refinements have expired.
      -- Keep the class and its fields, but use declared outer types.
      captured = if env.level == 0 then env else env { values = map (\b -> b { ty = b.declared }) env.values, dirtyValues = Nothing }
      paramsShadowOuter = not (A.null cls.params) && A.any (\p -> Map.member p.name outerEnv.defs) cls.params
      reuseOuterTyped = not provisional && env.level == 0 && isNothing expression && not paramsShadowOuter
      outerTyped = if reuseOuterTyped then Just (defineClassWithBase classBase outerEnv typed true) else Nothing
      definedScope = if provisional then captured
                     else case outerTyped of
                       Just baseC -> if A.null cls.params then baseC else (captureParameters baseC cls.params).env
                       Nothing -> defineClass captured typed true
      scope = case expression of
        Just { binding: Just var }
          | var.name /= cls.name, Just classVal <- Map.lookup cls.name definedScope.values ->
            bind definedScope var.at var.storage var.name classVal.ty false
        _ -> definedScope
      -- Accessors share a type when only one side has an annotation.
      -- Two explicit annotations may legitimately differ.
      counterpart kind m = A.find (\s -> s.accessor == kind && s.name == m.name && s.isStatic == m.isStatic
          && (s.access == "private-id") == (m.access == "private-id")) typed.members
      getterBody m = case m.accessor, m.value of
        "get", Arrow at names ps TInfer spec getterStatements -> case counterpart "set" m of
          Just { ty: TFunction _ [p] _ } | not (inferred p.ty) ->
            Arrow at names ps p.ty (spec { at = at }) getterStatements
          _ -> m.value
        "set", Arrow at names ps _ spec setterStatements ->
          Arrow at names ps TInfer spec setterStatements
        _, _ -> m.value
      contextual m = case m.accessor, m.ty of
        "set", TFunction _ [p] _ | inferred p.ty ->
          case counterpart "get" m of
            Just getter -> case (evaluate getter TInfer).ty of
              TFunction _ _ result -> TFunction [] [p { ty = result }] TVoid
              _ -> TInfer
            Nothing -> TInfer
        _, _ -> TInfer
      evaluate m target = check (context scope typed m) Assignment m.at target (getterBody m)
      -- An illegal body on an ambient method is still type-checked.
      hasBody m = case m.value of
        Arrow _ _ _ _ _ _ -> true
        _ -> false
      method m = if m.method && not m.abstract && hasBody m then
          let target = contextual m
              checked = evaluate m target
              implicit = case m.accessor, m.ty of
                "set", TFunction _ [p] _ | inferred p.ty && inferred target ->
                  [diagnostic m.at 7032 ("Property '" <> m.name <> "' implicitly has type 'any', because its set accessor lacks a parameter type annotation.")]
                _, _ -> []
              relocate d
                | Shape.isConstructor m && A.elem d.code [7006, 7019, 1015, 2322]
                , Just prop <- A.find (\f -> f.parameter >= 0 && f.at == d.at) typed.members = d { at = prop.parameter }
                | otherwise = d
          in { item: m { ty = checked.ty }, errors: map relocate checked.errors <> implicit <> accessorErrors m, pending: [] }
        else { item: m, errors: accessorErrors m, pending: [] }
      elideInferTy = case _ of
        TInfer -> TAny
        TFunction ns ps ret -> TFunction ns (map (\p -> p { ty = elideInferTy p.ty }) ps) (elideInferTy ret)
        TArray t -> TArray (elideInferTy t)
        TReadonlyArray t -> TReadonlyArray (elideInferTy t)
        TTuple ro ts -> TTuple ro (map elideInferTy ts)
        TSlot at n o r t -> TSlot at n o r (elideInferTy t)
        TUnion ts -> TUnion (map elideInferTy ts)
        TIntersection ts -> TIntersection (map elideInferTy ts)
        TObject fs -> TObject (map (\f -> f { ty = elideInferTy f.ty }) fs)
        TNamed at n args -> TNamed at n (map (\a -> a { ty = elideInferTy a.ty }) args)
        t -> t
      overloadKey m =
        (if m.isStatic then "S" else "I")
          <> (if m.access == "private-id" then "#" else "")
          <> m.name
      sigKeys = foldl (\acc m -> if Shape.signatureOnly m && not (Shape.isConstructor m) then Set.insert (overloadKey m) acc else acc) Set.empty typed.members
      unfinishedMethod entry = entry.item.method && entry.item.accessor /= "set" && not entry.item.abstract && not (Shape.isConstructor entry.item) && hasBody entry.item && hasInferTy entry.item.ty && not (Set.member (overloadKey entry.item) sigKeys)
      unannotatedMethod m = m.method && m.accessor /= "set" && not m.abstract && not (Shape.isConstructor m) && hasBody m && hasInferTy m.ty && not (Set.member (overloadKey m) sigKeys)
      unannotatedGetter m = m.method && m.accessor == "get" && not m.abstract && hasBody m && hasInferTy m.ty
      hasUnannotatedGetter = not provisional && A.any unannotatedGetter typed.members
      unannotatedNames = if provisional then Set.empty
                         else foldl (\s m -> if unannotatedMethod m then Set.insert m.name s else s) Set.empty typed.members
      stmtsCallSelfMember names stmts = A.any stmtCalls stmts
        where
        go = case _ of
          Member _ (Identifier _ "this") prop -> Set.member prop names
          Call _ fn _ args -> go fn || A.any go args
          New _ fn _ args -> go fn || A.any go args
          Member _ e _ -> go e
          Index _ a b -> go a || go b
          Binary _ _ _ a b -> go a || go b
          Unary _ _ e -> go e
          Conditional _ c a b -> go c || go a || go b
          ArrayLit _ xs -> A.any go xs
          ObjectLit _ ps -> A.any (\p -> go p.value || maybe false go p.keyExpr) ps
          Arrow _ _ _ _ _ bodyStmts -> A.any stmtCalls bodyStmts
          Cast _ e _ -> go e
          Satisfies _ e _ -> go e
          Optional e -> go e
          Chain _ _ e -> go e
          Spread _ e -> go e
          Template _ tpl -> A.any go tpl.values
          _ -> false
        stmtCalls = case _ of
          Return _ e -> go e
          Expression e -> go e
          Var _ _ _ _ e -> go e
          Destructure _ _ _ e -> go e
          Block xs -> A.any stmtCalls xs
          If c t f -> go c.expr || A.any stmtCalls t || A.any stmtCalls f
          Loop ini c upd b -> A.any stmtCalls ini || go c.expr || go upd || A.any stmtCalls b
          ForEach _ _ _ rhs ini _ b -> go rhs || A.any stmtCalls ini || A.any stmtCalls b
          Switch d cs -> go d || A.any (\c -> go c.test || A.any stmtCalls c.body) cs
          Try b mc f -> A.any stmtCalls b || maybe false (A.any stmtCalls <<< _.body) mc || A.any stmtCalls f
          Throw e -> go e
          Labelled _ _ s -> stmtCalls s
          _ -> false
      callsOtherUnannotated m = case m.value of
        Arrow _ _ _ _ _ stmts ->
          let others = Set.delete m.name unannotatedNames
          in not (Set.isEmpty others) && stmtsCallSelfMember others stmts
        _ -> false
      hasTier2 = not provisional && Set.size unannotatedNames >= 2 && A.any (\m -> unannotatedMethod m && callsOtherUnannotated m) typed.members
      isTier1 m = not provisional && (unannotatedGetter m || (hasTier2 && unannotatedMethod m && not (callsOtherUnannotated m)))
      runTier1 = hasUnannotatedGetter || (hasTier2 && A.any isTier1 typed.members)
      hasDeferrableInnerFn = A.any stmtHasFn
        where
        annotatedSig ps res gen = not (inferred res) && not (hasInferTy res) && not gen
          && A.all (\p -> not (inferred p.ty) && isNothing p.pattern) ps
        exprHasFn = case _ of
          Arrow _ _ ps res spec _ -> annotatedSig ps res spec.generator
          ObjectLit _ ps -> A.any (\p -> exprHasFn p.value || maybe false exprHasFn p.keyExpr) ps
          ArrayLit _ xs -> A.any exprHasFn xs
          Call _ fn _ args -> exprHasFn fn || A.any exprHasFn args
          New _ fn _ args -> exprHasFn fn || A.any exprHasFn args
          Binary _ _ _ a b -> exprHasFn a || exprHasFn b
          Unary _ _ e -> exprHasFn e
          Conditional _ c a b -> exprHasFn c || exprHasFn a || exprHasFn b
          Cast _ e _ -> exprHasFn e
          Satisfies _ e _ -> exprHasFn e
          Optional e -> exprHasFn e
          Chain _ _ e -> exprHasFn e
          Spread _ e -> exprHasFn e
          _ -> false
        stmtHasFn = case _ of
          Function _ _ _ ps res spec _ -> spec.overload || annotatedSig ps res spec.signature.generator
          Return _ e -> exprHasFn e
          Expression e -> exprHasFn e
          Var _ _ _ _ e -> exprHasFn e
          Destructure _ _ _ e -> exprHasFn e
          Block xs -> A.any stmtHasFn xs
          If _ t f -> A.any stmtHasFn t || A.any stmtHasFn f
          Loop ini _ _ b -> A.any stmtHasFn ini || A.any stmtHasFn b
          ForEach _ _ _ _ ini _ b -> A.any stmtHasFn ini || A.any stmtHasFn b
          Switch _ cs -> A.any (A.any stmtHasFn <<< _.body) cs
          Try b mc f -> A.any stmtHasFn b || maybe false (A.any stmtHasFn <<< _.body) mc || A.any stmtHasFn f
          Labelled _ _ s -> stmtHasFn s
          _ -> false
      isInferOnlyMethod s m =
        defer && isNothing expression && not provisional && s.fn == 0
          && m.method && not m.abstract && m.accessor == "" && not (Shape.isConstructor m)
          && not (Set.member (overloadKey m) sigKeys)
          && case m.value of
               Arrow _ _ ps result spec mBody ->
                 inferred result && not spec.generator && not spec.async
                   && A.all simpleParam ps && hasDeferrableInnerFn mBody
               _ -> false
      methodInWith mDefs s t m = if m.method && not m.abstract && hasBody m then
          let target = contextual m
              checked = check (contextWith mDefs s t m) Assignment m.at target (getterBody m)
              implicit = case m.accessor, m.ty of
                "set", TFunction _ [p] _ | inferred p.ty && inferred target ->
                  [diagnostic m.at 7032 ("Property '" <> m.name <> "' implicitly has type 'any', because its set accessor lacks a parameter type annotation.")]
                _, _ -> []
              relocate d
                | Shape.isConstructor m && A.elem d.code [7006, 7019, 1015, 2322]
                , Just prop <- A.find (\f -> f.parameter >= 0 && f.at == d.at) typed.members = d { at = prop.parameter }
                | otherwise = d
          in { item: m { ty = checked.ty }, errors: map relocate checked.errors <> implicit <> accessorErrors m, pending: [] }
        else { item: m, errors: accessorErrors m, pending: [] }
      classifyMethod s sInstDefs sStatDefs t m
        | provisional && m.method && not m.abstract && hasBody m =
            if not (Set.isEmpty sigKeys) && m.accessor == "" && not (Shape.isConstructor m) && Set.member (overloadKey m) sigKeys then
              Left { item: m, errors: [], pending: [] }
            else case m.value of
              Arrow _ ns ps result spec mBody | not spec.generator && A.all simpleParam ps ->
                let voidRet = m.accessor == "" && not (Shape.isConstructor m) && inferred result && spec.declaration && not (hasValueReturn mBody)
                    canDeferMethod = s.fn == 0 && (
                      ((m.accessor == "" || m.accessor == "get") && not (Shape.isConstructor m) && (not (hasInferTy result) || voidRet))
                      || (Shape.isConstructor m && not spec.async))
                    retTy = if Shape.isConstructor m then TVoid
                            else if voidRet then (if spec.async then Async.promise TVoid else TVoid)
                            else result
                in if canDeferMethod then
                     let mDefs = if m.isStatic then sStatDefs else sInstDefs
                         knownTy = if A.null ns then TFunction [] (publicParams ps) retTy
                                   else captureParametersLeave (s { defs = mDefs }) ns ns (publicParams ps) retTy
                         elided = if hasInferTy knownTy then elideInferTy knownTy else knownTy
                         kept = if sameType m.ty elided then m.ty else elided
                     in Left { item: m { ty = kept }, errors: [], pending: [] }
                   else
                     let provTy = case m.ty of
                           TFunction pns pps TInfer | not spec.generator && not (hasValueReturn mBody) ->
                             TFunction pns pps (if spec.async then Async.promise TVoid else TVoid)
                           other -> other
                     in Left { item: m { ty = if hasInferTy provTy then elideInferTy provTy else provTy }, errors: [], pending: [] }
              _ -> Left { item: m { ty = if hasInferTy m.ty then elideInferTy m.ty else m.ty }, errors: [], pending: [] }
        | defer && isNothing expression && m.method && not m.abstract && hasBody m =
            let mDefs = if m.isStatic then sStatDefs else sInstDefs
                runMethod fd = (methodInWith (if m.isStatic then fd.sStatDefs else fd.sInstDefs) fd.sEnv t m).errors
            in if not (Set.isEmpty sigKeys) && m.accessor == "" && not (Shape.isConstructor m) && Set.member (overloadKey m) sigKeys then
                 let w = case m.value of
                       Arrow _ _ _ _ _ mBody -> 1 + stmtWeight mBody + sigWeight m.ty / 2
                       _ -> 2
                 in Left { item: m, errors: [], pending: [{ weight: w, run: runMethod }] }
               else case m.value of
                 Arrow _ ns ps result spec mBody | not spec.generator && A.all simpleParam ps ->
                   let voidRet = m.accessor == "" && not (Shape.isConstructor m) && inferred result && spec.declaration && not (hasValueReturn mBody)
                       thisRet = not m.isStatic && m.accessor == "" && not (Shape.isConstructor m) && inferred result && spec.declaration
                         && not spec.async && returnsFinalThis mBody
                         && A.all (\p -> p.name /= "this") ps
                         && (A.null ns || A.all (\p -> not (A.any (\cp -> cp.name == p.name) cls.params)) ns)
                       thisRetTy =
                         if usesReceiver m.ty || A.any stmtUsesReceiver mBody then TNamed m.at "this" []
                         else case self of
                           TNamed _ name args -> TNamed Shape.receiverSite name args
                           _ -> self
                       canDeferMethod = s.fn == 0 && (
                         ((m.accessor == "" || m.accessor == "get") && not (Shape.isConstructor m)
                           && (voidRet || thisRet || (not (hasInferTy result) && validNamedArity true (if A.null ns then mDefs else parameters mDefs ns) result)))
                         || (Shape.isConstructor m && not spec.async && not (hasValueReturn mBody)))
                       retTy = if Shape.isConstructor m then TVoid
                               else if voidRet then (if spec.async then Async.promise TVoid else TVoid)
                               else if thisRet then thisRetTy
                               else result
                   in if canDeferMethod then
                        let knownTy = if A.null ns then TFunction [] (publicParams ps) retTy
                                      else captureParametersLeave (s { defs = mDefs }) ns ns (publicParams ps) retTy
                        in if not (hasInferTy knownTy) then
                             let kept = if sameType m.ty knownTy then m.ty else knownTy
                             in Left { item: m { ty = kept }, errors: []
                                     , pending: [{ weight: 1 + stmtWeight mBody + sigWeight knownTy / 2, run: runMethod }] }
                           else Right (\_ -> methodInWith mDefs s t m)
                      else if isInferOnlyMethod s m then
                        Right (\_ ->
                          let checked = methodInWith mDefs (s { cold = s.cold { inferOnly = true } }) t m
                          in if hasInferTy checked.item.ty then methodInWith mDefs s t m
                             else { item: checked.item, errors: [], pending: [{ weight: 1 + stmtWeight mBody, run: runMethod }] })
                      else Right (\_ -> methodInWith mDefs s t m)
                 _ -> Right (\_ -> methodInWith mDefs s t m)
        | m.method && not m.abstract && hasBody m = Right (\_ -> methodInWith (if m.isStatic then sStatDefs else sInstDefs) s t m)
        | otherwise = Left (methodInWith (if m.isStatic then sStatDefs else sInstDefs) s t m)
      finalizeMethods allMethDeferred sUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped methods =
        let final = cls { members = map _.item methods }
            derived = final { parent = classBase.baseParent }
            -- A self-referential property can depend on the inferred result
            -- of a sibling method. Check its contract against the final shape.
            sameAsTyped = A.length baseTyped.members == A.length methods
              && A.all identity (A.zipWith (\a b -> sameTypeRef a.ty b.item.ty) baseTyped.members methods)
            completed = case baseOuterTyped of
              Just baseC | sameAsTyped -> baseC
              _ | provisional && isNothing cls.baseExpression && isNothing expression && inferred cls.parent
                , A.length cls.members == A.length methods
                , A.all identity (A.zipWith (\a b -> sameTypeRef a.ty b.item.ty) cls.members methods)
                , Just prevVal <- Map.lookup cls.name outerEnv.values
                , prevVal.at == cls.at && not prevVal.assigned && prevVal.storage == (if cls.ambient then "ambient-class" else "class")
                , Just (AliasBody _ _ site _ false) <- Map.lookup cls.name outerEnv.defs
                , site == cls.at ->
                  put outerEnv cls.name (prevVal { assigned = true })
              _ -> defineClassWithBase classBase outerEnv final true
            validateClassPre fd =
              let outerEnv' = fd.outerEnv
                  completed' = fd.completed
                  env' = fd.env
                  cycles = AccessorCycles.classMembers env' cls.name getterBody typed.members
                  decorators
                    | A.null final.decorators && A.all (A.null <<< _.decorators) final.members = []
                    | otherwise =
                        let local = completed' { cold = completed'.cold { privateNames = privateNames, protectedOwners = protectedOwners
                                              , className = cls.name, enclosingClasses = enclosing outerEnv' cls } }
                        in Decorators.validate check outerEnv' local final
              in decorators <> cycles
            completedInstDefs = Map.insert "this" (Parameter self) (parameters completed.defs cls.params)
            validateClassPost fd =
              let outerEnv' = fd.outerEnv
                  env' = fd.env
                  defs' = fd.defs
                  contractDefs' = fd.contractDefs
                  validate = contract (outerEnv' { defs = contractDefs' }) derived
                  -- Walking a cycle can encounter the subclass's own declarations
                  -- as apparent base members. There is no override in that case.
                  circular = case derived.parent of
                    TNamed _ _ _ | Just parent <- classReference env' derived.parent -> derivedClass env' parent cls.at
                    _ -> false
                  inherited = if circular then []
                              else if A.null cls.params && not (isAny base) then classBase.inherited
                              else fromMaybe [] (fieldsOf defs' derived.parent)
                  statics = fromMaybe [] (fieldsOf defs' base)
                  instanceErrors = (if inferred cls.parent then [] else validate true derived.parent) <>
                                   A.concatMap (validate false) cls.implements
                  staticErrors = if A.any (\d -> d.code == 2415 || d.code == 2416) instanceErrors then []
                                 else staticContract defs' final base
                  indices table static parents =
                    let index f = case f.kind of
                          IndexKey _ _ -> true
                          _ -> false
                        explicit = if A.any index parents || A.any (\m -> m.isStatic == static && not (inferred m.indexKey)) final.members then
                          let own = Shape.members final static []
                              declared = fieldSet own (A.length parents)
                              extra = map (\f -> { owners: [0], field: f }) (A.filter (not <<< hasField declared) parents)
                              relocate d
                                | d.code == 2413
                                , Just m <- A.find (\item -> item.isStatic == static && not (inferred item.indexKey) &&
                                    (item.at - if item.readonly then 2 else 1) == d.at) final.members = d { at = m.start }
                                | otherwise = d
                          in map relocate (indexSignatureErrors table final.at own extra)
                        else []
                        -- A non-literal computed property on a class (e.g. [s]: number
                        -- or [n] = n) synthesizes an implicit index signature from the
                        -- union of valid property types; complex computed properties
                        -- must conform to those synthesized index types.
                        sameSide = A.filter (\m -> m.isStatic == static && inferred m.indexKey && not (Shape.isConstructor m)) final.members
                        validMembers = A.filter (\m -> case m.keyExpr of
                          Nothing -> true
                          Just _ -> false) sameSide
                        complexMembers = A.filter (\m -> case m.keyExpr of
                          Just _ -> not m.method
                          Nothing -> false) sameSide
                        computedKind m = case m.computed of
                          TQuery _ _ _ -> Just (resolve table m.computed)
                          _ -> Nothing
                        hasSynthStr = A.any (\m -> case computedKind m of
                          Just TString -> true
                          _ -> false) validMembers
                        hasSynthNum = A.any (\m -> case computedKind m of
                          Just TNumber -> true
                          _ -> false) validMembers
                        synthetic = if A.null complexMembers || (not hasSynthStr && not hasSynthNum) then [] else
                          let isNumericMember m = m.numeric || case computedKind m of
                                Just TNumber -> true
                                Just (TLiteral _ TNumber) -> true
                                _ -> false
                              strTy = union (map (\m -> optional m.optional m.ty) validMembers)
                              numTy = union (map (\m -> optional m.optional m.ty) (A.filter isNumericMember validMembers))
                              checkComplex m = case m.keyExpr of
                                Nothing -> []
                                Just expr ->
                                  let outer = env' { cold = env'.cold { propertyFn = env'.fn } }
                                      scope = bind (outer { defs = memberDefs outer true }) m.at "computed-this" "this" self true
                                      keyTy = apparent table (check scope Assignment (first expr) TInfer expr).ty
                                      valTy = optional m.optional m.ty
                                      numErr = if hasSynthNum && assignable table keyTy TNumber && not (assignable table valTy numTy)
                                        then [diagnostic m.at 2411 ("Property '" <> m.name <> "' of type '" <> describeType valTy <> "' is not assignable to 'number' index type '" <> describeType numTy <> "'.")]
                                        else []
                                      strErr = if hasSynthStr && assignable table keyTy (TUnion [TString, TNumber]) && not (assignable table valTy strTy)
                                        then [diagnostic m.at 2411 ("Property '" <> m.name <> "' of type '" <> describeType valTy <> "' is not assignable to 'string' index type '" <> describeType strTy <> "'.")]
                                        else []
                                  in numErr <> strErr
                          in A.concatMap checkComplex complexMembers
                    in explicit <> synthetic
                  indexErrors = indices defs' false inherited <> indices env'.defs true statics
                  -- A newly inferred type can make a constructor read unsafe. Run
                  -- definite-assignment checks with the completed member types.
                  initResult = if deferInitAnalysis then Init.analyze env' (Map.insert "this" (Parameter self) defs') (initializationClass cls) ctor body writes else analysis
                  initialization = if Map.isEmpty writes then initResult.errors
                                   else (Init.analyze env' defs' (initializationClass typed) ctor body Map.empty).errors
              in classMemberErrors defs' final <> extendsErrors outerEnv' cls <> instanceErrors <> staticErrors <>
                 inheritedErrors (not (isNothing expression)) defs' derived base <> overrideErrors defs' derived inherited initResult.pending <> indexErrors <> initialization
            validateClass fd =
              validateClassPre fd <> Overloads.validate fd.defs final <> validateClassPost fd
            buildFinalDefs mbDefs = case mbDefs of
              Just fDefs | canApplyFinal fDefs ->
                let defs' = if A.null cls.params then fDefs else parameters fDefs cls.params
                    instBase = Map.insert "this" (Parameter self) defs'
                    hasThisQ = Set.member "this" env.cold.queries
                    instDefs' = if hasThisQ then Map.insert (queryKey "this") (AliasBody [] self cls.at env.level false) instBase else instBase
                    statDefs' = memberDefs (env { defs = fDefs }) true
                    ctorDefs' = if hasThisQ || Map.member "this" defs' then Map.delete "this" instDefs' else defs'
                in { outerEnv: outerEnv { defs = fDefs }
                   , env: env { defs = fDefs }
                   , defs: defs'
                   , instDefs: instDefs'
                   , statDefs: statDefs'
                   , ctorDefs: ctorDefs'
                   , sEnv: sUse { defs = fDefs }
                   , sInstDefs: instDefs'
                   , sStatDefs: statDefs'
                   , completed: completed { defs = fDefs }
                   , contractDefs: instBase
                   }
              _ ->
                { outerEnv
                , env
                , defs
                , instDefs: instDefs0
                , statDefs: statDefs0
                , ctorDefs: ctorDefs0
                , sEnv: sUse
                , sInstDefs: sInstDefs0
                , sStatDefs: sStatDefs0
                , completed
                , contractDefs: completedInstDefs
                }
            duplicateClass = isNothing expression && case Map.lookup cls.name outerEnv.values of
              Just prior | prior.level == outerEnv.level && prior.at /= cls.at
                && (prior.storage == "class" || prior.storage == "ambient-class") -> true
              _ -> false
            fieldPending = A.concatMap _.pending fields
            methodPending = A.concatMap _.pending methods
            syncErrors = A.concatMap _.errors fields <> A.concatMap _.errors methods
            safeComputed m = isNothing m.keyExpr && case m.computed of
              TInfer -> true
              TQuery _ _ _ -> true
              _ -> false
            isSimpleLiteralField f =
              not f.item.method && f.item.parameter < 0 && not (cls.ambient || f.item.declared)
                && A.null f.errors && safeComputed f.item
                && (case f.item.value of
                      Literal _ _ _ -> case f.item.ty of
                        TLiteral _ _ -> true
                        TString -> true
                        TNumber -> true
                        TBoolean -> true
                        TBigInt -> true
                        _ -> false
                      _ -> false)
            fieldsAllDefer = A.all (\f -> not (A.null f.pending) || f.item.parameter >= 0 || isSimpleLiteralField f || (f.item.method && (hasBody f.item || f.item.accessor == ""))) fields
            mergedBaseIface = not (inferred classBase.baseParent) && case Map.lookup cls.name outerEnv.defs of
              Just (AliasBody _ _ _ level true) | level == outerEnv.level -> true
              _ -> false
            classAllDeferred = defer && isNothing expression && isNothing cls.baseExpression && not provisional
              && allMethDeferred && fieldsAllDefer && not runTier1 && A.null syncErrors && not mergedBaseIface
              && Map.isEmpty writes && A.all safeComputed cls.members
        in if provisional then
             { errors: [], env: if duplicateClass then outerEnv else completed, pending: \_ -> [], allDeferred: false }
           else if defer && isNothing expression then
             let overloadParts = Overloads.validateParts final
                 contractWeight =
                   (if inferred cls.parent then 0 else 8 + sigWeight derived.parent * 2)
                   + A.foldl (\acc t -> acc + 6 + sigWeight t * 2) 0 cls.implements
                   + A.length cls.params * 6
                 postWeight = 4 + A.length final.members + contractWeight
                 classChecks =
                   if A.length overloadParts <= 1 then
                     [{ weight: postWeight + A.foldl (\acc p -> acc + p.weight) 0 overloadParts, run: validateClass }]
                   else
                     let hasPre = not (A.null final.decorators) || A.any (not <<< A.null <<< _.decorators) final.members
                           || A.any (\m -> m.accessor == "get" || m.accessor == "set") typed.members
                         pre = if hasPre then [{ weight: 2, run: validateClassPre }] else []
                         ovChecks = map (\p -> { weight: p.weight, run: \fd -> p.run fd.defs }) overloadParts
                         post = [{ weight: postWeight, run: validateClassPost }]
                     in pre <> ovChecks <> post
                 allChecks = fieldPending <> methodPending <> classChecks
             in { errors: syncErrors, env: if duplicateClass then outerEnv else completed
                , pending: \mbDefs ->
                    let fd = buildFinalDefs mbDefs
                    in map (\p -> { weight: p.weight, run: \_ -> p.run fd }) allChecks
                , allDeferred: classAllDeferred }
           else
             { errors: validateClass (buildFinalDefs Nothing) <> syncErrors, env: if duplicateClass then outerEnv else completed, pending: \_ -> [], allDeferred: false }
      finishWithPass1 allMethDeferred sUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped pass1 =
        if provisional || not (A.any unfinishedMethod pass1) then
          CheckDone (finalizeMethods allMethDeferred sUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped pass1)
        else
          let seed entry = if not (unfinishedMethod entry) then entry.item else case entry.item.ty of
                TFunction ns ps _ -> entry.item { ty = TFunction ns ps TAny }
                other -> entry.item { ty = elideInferTy other }
              resolved1 = cls { members = map seed pass1 }
              scope2 = defineClass captured resolved1 true
              recheckOne entry =
                let m = entry.item
                    target = contextual m
                    checked = check (context scope2 resolved1 m) Assignment m.at target (getterBody m)
                    ty = if hasInferTy checked.ty then elideInferTy checked.ty else checked.ty
                in entry { item = m { ty = ty }, errors = checked.errors <> accessorErrors m }
              recheckTagged = map (\entry -> if unfinishedMethod entry then Right (\_ -> recheckOne entry) else Left entry) pass1
              recheckThunks = A.mapMaybe (case _ of
                Right f -> Just f
                Left _ -> Nothing) recheckTagged
              mergeRecheck results = (foldl step { idx: 0, out: [] } recheckTagged).out
                where
                step acc = case _ of
                  Left entry -> acc { out = A.snoc acc.out entry }
                  Right f -> case A.index results acc.idx of
                    Just entry -> { idx: acc.idx + 1, out: A.snoc acc.out entry }
                    Nothing -> { idx: acc.idx + 1, out: A.snoc acc.out (f unit) }
          in if useFork && A.length recheckThunks >= 2 then
               CheckFork recheckThunks (\results -> CheckDone (finalizeMethods false sUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped (mergeRecheck results)))
             else
               CheckDone (finalizeMethods false sUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped (map (\entry -> if unfinishedMethod entry then recheckOne entry else entry) pass1))
      methodWeight m = case m.value of
        Arrow _ _ _ _ _ mBody -> 1 + stmtWeight mBody
        _ -> 1
      runAfterGetters getterPass =
        let typed1 = if A.null getterPass then typed else cls { members = map _.item getterPass }
            outerTyped1 = if A.null getterPass then outerTyped
                          else if reuseOuterTyped then Just (defineClassWithBase classBase outerEnv typed1 true)
                          else Nothing
            scope1 = if A.null getterPass then scope else
              let defined1 = case outerTyped1 of
                    Just baseC -> if A.null cls.params then baseC else (captureParameters baseC cls.params).env
                    Nothing -> defineClass captured typed1 true
              in case expression of
                Just { binding: Just var }
                  | var.name /= cls.name, Just classVal <- Map.lookup cls.name defined1.values ->
                    bind defined1 var.at var.storage var.name classVal.ty false
                _ -> defined1
            sUse = if A.null getterPass then scope else scope1
            sInstDefs = memberDefs sUse false
            sStatDefs = memberDefs sUse true
            classified = if A.null getterPass then map (classifyMethod scope sInstDefs sStatDefs typed) typed.members
                         else A.zipWith (\m g ->
                           if isTier1 m then
                             if not (A.null g.pending) then
                               let w = methodWeight m
                                   runMethod fd = (methodInWith (if m.isStatic then fd.sStatDefs else fd.sInstDefs) fd.sEnv typed1 m).errors
                               in Left (g { pending = [{ weight: w, run: runMethod }] })
                             else Left g
                           else classifyMethod scope1 sInstDefs sStatDefs typed1 m) typed.members getterPass
            forkPairs = A.zipWith (\m c -> case c of
              Right f -> Just { w: methodWeight m, f }
              Left _ -> Nothing) typed.members classified
            forkItems = A.mapMaybe identity forkPairs
            totalForkWeight = foldl (\acc it -> acc + it.w) 0 forkItems
            forkThunks = map _.f forkItems
            mergeBack results = (foldl step { idx: 0, out: [] } classified).out
              where
              step acc = case _ of
                Left entry -> acc { out = A.snoc acc.out entry }
                Right f -> case A.index results acc.idx of
                  Just entry -> { idx: acc.idx + 1, out: A.snoc acc.out entry }
                  Nothing -> { idx: acc.idx + 1, out: A.snoc acc.out (f unit) }
        in if useFork && A.length forkThunks >= 2 && totalForkWeight >= 8 then
             CheckFork forkThunks (\results -> finishWithPass1 false sUse sInstDefs sStatDefs typed1 outerTyped1 (mergeBack results))
           else
             let pass1 = map (case _ of
                   Left entry -> entry
                   Right f -> f unit) classified
             in finishWithPass1 (A.null forkThunks) sUse sInstDefs sStatDefs typed1 outerTyped1 pass1
  in if not runTier1 then runAfterGetters []
     else
       let tier1Run m =
             if isInferOnlyMethod scope m then
               let mDefs = memberDefs scope m.isStatic
                   checked = methodInWith mDefs (scope { cold = scope.cold { inferOnly = true } }) typed m
               in if hasInferTy checked.item.ty then method m
                  else { item: checked.item, errors: [], pending: [{ weight: 1, run: \_ -> [] }] }
             else method m
           tier1Classified = map (\m -> if isTier1 m then Right (\_ -> tier1Run m) else Left { item: m, errors: [], pending: [] }) typed.members
           tier1Pairs = A.zipWith (\m c -> case c of
             Right f -> Just { w: methodWeight m, f }
             Left _ -> Nothing) typed.members tier1Classified
           tier1Items = A.mapMaybe identity tier1Pairs
           tier1Weight = foldl (\acc it -> acc + it.w) 0 tier1Items
           tier1Thunks = map _.f tier1Items
           mergeGetters results = (foldl step { idx: 0, out: [] } tier1Classified).out
             where
             step acc = case _ of
               Left entry -> acc { out = A.snoc acc.out entry }
               Right f -> case A.index results acc.idx of
                 Just entry -> { idx: acc.idx + 1, out: A.snoc acc.out entry }
                 Nothing -> { idx: acc.idx + 1, out: A.snoc acc.out (f unit) }
       in if useFork && A.length tier1Thunks >= 2 && tier1Weight >= 8 then
            CheckFork tier1Thunks (\results -> runAfterGetters (mergeGetters results))
          else
            runAfterGetters (map (\m -> if isTier1 m then tier1Run m else { item: m, errors: [], pending: [] }) typed.members)

-- Only the immediate superclass supplies inherited obligations. A subclass
-- may implement some now and pass the rest to a further subclass if abstract.
inheritedErrors :: Boolean -> Definitions -> ClassDecl -> Type -> Array Diagnostic
inheritedErrors expression defs cls base =
  let parts (TIntersection ts) = A.concatMap parts ts
      parts t = [t]
      mergedParts = case Map.lookup cls.name defs of
        Just (AliasBody _ merged _ _ true) -> parts merged
        _ -> []
      nonAbstract f = case f.kind of
        ClassProperty _ _ info -> not info.abstract
        _ -> true
      partProvides name = case _ of
        TObject fs -> A.any (\f -> isNamed f && f.name == name && nonAbstract f) fs
        other -> case fieldsOf defs other of
          Just fs -> A.any (\f -> isNamed f && f.name == name && nonAbstract f) fs
          Nothing -> false
      implemented name = A.any (\m -> not m.isStatic && inferred m.indexKey && m.name == name) cls.members
        || A.any (partProvides name) mergedParts
      remaining = if cls.abstract then [] else A.filter (not <<< implemented) (Shape.abstractNames base)
      source = case cls.parent of
        TNamed at name args -> render (TNamed at (fromMaybe name (A.last (split (Pattern "#") name))) args)
        _ -> render cls.parent
      subject = if expression then "Non-abstract class expression " else "Non-abstract class '" <> cls.name <> "' "
      missing code message = [diagnostic cls.at code (subject <> message)]
      requiredErrors = case remaining of
        [] -> []
        [name] ->
          let label = if expression then "'" <> name <> "'" else name
          in missing (if expression then 2653 else 2515)
              ("does not implement inherited abstract member " <> label <> " from class '" <> source <> "'.")
        names ->
          let count = A.length names
              shortened = count > 5
              detail = joinWith ", " (map (\s -> "'" <> s <> "'") (if shortened then A.take 4 names else names))
              rest = if shortened then " and " <> show (count - 4) <> " more" else ""
              code = if expression then (if shortened then 2650 else 2656) else (if shortened then 2655 else 2654)
          in missing code
              ("is missing implementations for the following members of '" <> source <> "': " <> detail <> rest <> ".")
      position m = if m.parameter >= 0 then m.parameter else m.at
      hasOverrideTarget fields m = case m.computed of
        TQuery _ _ _ ->
          let target = resolve defs m.computed
          in A.any (\f -> case f.kind of
               ComputedKey _ key -> sameType target (resolve defs key)
               _ -> case target of
                 TLiteral raw _ -> isNamed f && f.name == unquote raw
                 _ -> false) fields
        _ -> not (isNothing (fieldNamed m.name fields))
      checkOverride m
        | not m.override = Nothing
        | inferred cls.parent = Just (diagnostic (position m) 4112 ("This member cannot have an 'override' modifier because its containing class '" <> cls.name <> "' does not extend another class."))
        | not (inferred m.indexKey) = Nothing
        | Just fields <- fieldsOf defs (if m.isStatic then base else cls.parent), not (hasOverrideTarget fields m)
        , isNothing (Library.member (Library.reference (if m.isStatic then "Function" else "Object")) m.name) =
            Just (diagnostic (position m) 4113 ("This member cannot have an 'override' modifier because it is not declared in the base class '" <> source <> "'."))
        | otherwise = Nothing
  in requiredErrors <> A.mapMaybe checkOverride cls.members

accessorErrors :: forall r. { accessor :: String, at :: Int, ty :: Type, value :: Expr | r } -> Array Diagnostic
accessorErrors member
  | member.accessor == "" || member.accessor == "accessor" = []
  | otherwise = case member.ty of
      TFunction names ps ret
        | not (A.null names) -> problem 1094 "An accessor cannot have type parameters."
        | member.accessor == "get" && not (A.null ps) -> problem 1054 "A 'get' accessor cannot have parameters."
        | member.accessor == "get" -> case member.value of
            Arrow _ _ _ _ _ body | not (A.any exits body) -> problem 2378 "A 'get' accessor must return a value."
            _ -> []
        | not (inferred ret) -> problem 1095 "A 'set' accessor cannot have a return type annotation."
        | otherwise -> case ps of
            [p] | Defaults.defaulted p -> problem 1052 "A 'set' accessor parameter cannot have an initializer."
            [p] | p.optional -> [diagnostic (p.at + 1) 1051 "A 'set' accessor cannot have an optional parameter."]
            [p] | p.rest -> [diagnostic p.at 1053 "A 'set' accessor cannot have rest parameter."]
            [_] -> case member.value of
              Arrow _ _ _ _ _ body -> A.concatMap returned body
              _ -> []
            _ -> problem 1049 "A 'set' accessor must have exactly one parameter."
      _ -> []
  where
  problem code message = [diagnostic member.at code message]
  exits = case _ of
    Return _ _ -> true
    Throw _ -> true
    stmt -> A.any exits (nested stmt)
  returned = case _ of
    Return _ (Missing _) -> []
    Return at _ -> [diagnostic at 2408 "Setters cannot return a value."]
    stmt -> A.concatMap returned (nested stmt)
  -- A nested function or class owns its own return statements.
  nested = case _ of
    Block body -> body
    If _ yes no -> yes <> no
    Loop _ _ _ body -> body
    ForEach _ _ _ _ _ _ body -> body
    Switch _ clauses -> A.concatMap _.body clauses
    Labelled _ _ stmt -> [stmt]
    Try body handler cleanup -> body <> fromMaybe [] (map _.body handler) <> cleanup
    _ -> []

-- Repeating a private name creates a distinct member, even if the types
-- agree. Protected members can be widened to public by a derived class.
inaccessible :: Boolean -> ClassMember -> Field -> Boolean
inaccessible derived member expected = case expected.kind of
  ClassProperty _ "private" _ -> true
  ClassProperty _ "protected" _ -> not derived || member.access == "private"
  _ -> member.access /= "public"

staticContract :: Definitions -> ClassDecl -> Type -> Array Diagnostic
staticContract defs cls base = case base of
  _ | TNamed _ "null" _ <- cls.parent,
      Just (AliasBody _ merged _ _ true) <- Map.lookup cls.name defs,
      hasBase merged ->
    [diagnostic cls.at 2417 ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'null'.")]
  TObject fs ->
    let incompatible m = m.isStatic && inferred m.indexKey && m.access /= "private-id" && case fieldNamed m.name fs of
          Just f -> inaccessible true m f || not (assignableMember defs (Shape.propertyType m) f)
          _ -> false
        wrongPrototype = case A.uncons (A.filter isClassKey fs) of
          Just {tail} | not (A.null tail) ->
            let instanceType = Shape.instanceType defs cls base
                wrong f = case f.ty of
                  TFunction [] _ ty -> not (assignable defs instanceType ty)
                  _ -> false
            in A.any wrong tail
          _ -> false
    in if A.any incompatible cls.members || wrongPrototype then
        [diagnostic cls.at 2417 ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'typeof " <> describeType cls.parent <> "'.")]
       else []
  _ -> []

  where
  -- Merging an interface with its own heritage adds a second base to
  -- the class. A class extending null cannot inherit that static side.
  hasBase (TIntersection parts) = A.any hasBase parts
  hasBase (TNamed _ _ _) = true
  hasBase _ = false

-- Structural compatibility alone cannot detect an instance field hiding
-- a prototype method, or an uninitialized field erasing its parent's value.
overrideErrors :: Definitions -> ClassDecl -> Array Field -> Set.Set Int -> Array Diagnostic
overrideErrors defs cls inherited pending
  | inferred cls.parent = []
  | otherwise = A.mapMaybe check cls.members
  where
  parent _ = describeType cls.parent
  -- Mixin instances are intersections. A shared property retains its
  -- accessor kind only when all declarations expose the same getter
  -- and setter set. A paired accessor and an auto-accessor expose both.
  accessors info =
    { get: info.accessor && (not info.method || info.readonly || not (inferred info.write))
    , set: info.accessor && not info.readonly }
  baseKind field = case cls.parent, field.kind of
    TIntersection parts, ClassProperty owner visibility info | info.accessor ->
      let different t = case fieldsOf defs t >>= fieldNamed field.name of
            Just { kind: ClassProperty _ _ other } -> accessors info /= accessors other
            _ -> false
      in if A.any different parts then ClassProperty owner visibility (info { accessor = false, method = false })
         else field.kind
    _, _ -> field.kind
  -- Paired accessors override one symbol. Report the first declaration.
  secondHalf m = (m.accessor == "get" || m.accessor == "set") &&
    A.any (\other -> other.at < m.at && not other.isStatic && other.name == m.name &&
      other.access /= "private-id" && other.accessor == (if m.accessor == "get" then "set" else "get")) cls.members
  check m
    | m.isStatic || m.access == "private" || m.access == "private-id" || not (inferred m.indexKey) || Shape.isConstructor m = Nothing
    | secondHalf m = Nothing
    | otherwise = case fieldNamed m.name inherited of
        Just f ->
          let issue code text = Just (diagnostic m.at code text)
              kind code from to = issue code ("Class '" <> parent unit <> "' defines instance member " <> from <>
                " '" <> m.name <> "', but extended class '" <> cls.name <> "' defines it as instance member " <> to <> ".")
              replace code from to = issue code ("'" <> m.name <> "' is defined as " <> from <> " in class '" <>
                parent unit <> "', but is overridden here in '" <> cls.name <> "' as an " <> to <> ".")
              accessor = m.accessor /= ""
              method = m.method && not accessor
              unassigned _ = m.literalName || not (inferred m.computed) || m.definite || m.optional || assignable defs TUndefined m.ty || Set.member m.at pending
          in case baseKind f of
            ClassProperty _ "private" _ -> Nothing
            ClassProperty _ _ info
              | not info.method && not info.accessor && method -> kind 2425 "property" "function"
              | info.accessor && method -> kind 2426 "accessor" "function"
              | info.method && not info.accessor && accessor -> kind 2423 "function" "accessor"
              | info.abstract -> Nothing
              | info.accessor && not accessor && not method -> replace 2610 "an accessor" "instance property"
              | not info.method && not info.accessor && accessor -> replace 2611 "a property" "accessor"
              | not info.method && not info.accessor && not m.method && not cls.ambient && not m.abstract && not m.declared &&
                m.parameter < 0 && unassigned unit, Missing _ <- m.value ->
                issue 2612 ("Property '" <> m.name <> "' will overwrite the base property in '" <> parent unit <>
                  "'. If this is intentional, add an initializer. Otherwise, add a 'declare' modifier or remove the redundant declaration.")
            MethodKey | accessor -> kind 2423 "function" "accessor"
            _ -> Nothing
        _ -> Nothing

contract :: Context -> ClassDecl -> Boolean -> Type -> Array Diagnostic
contract env cls atBase target =
  let defs = env.defs
      inherited = fromMaybe [] (fieldsOf defs cls.parent)
      resolved = resolve defs target
      members = if isNothing array then [] else Shape.members cls false inherited
      array = case resolved of
        TArray _ -> Just false
        TReadonlyArray _ -> Just true
        TTuple info _ -> Just info.readonly
        _ -> Nothing
      -- A member declared only once is checked directly against the
      -- prototype. An overload list must be compared as a group.
      prototype f
        | not (isNamed f) || not (isPublic f) = Nothing
        | A.length (A.filter (sameField f) members) > 1 = Nothing
        | otherwise = case Library.member resolved f.name of
            Just value ->
              let adjusted = if A.elem f.name ["sort", "fill", "copyWithin"] then case value of
                    TFunction ns ps _ -> TFunction ns ps (TNamed (-1) "this" [])
                    other -> other
                  else value
              in Just (f { kind = if f.name == "length" then NamedKey else MethodKey, ty = adjusted, optional = false })
            Nothing -> Nothing
      -- An interface can supply instance members from a local declaration
      -- or a module augmentation. They can satisfy an implements contract
      -- without a corresponding field declaration in the class body.
      providedFields = case Map.lookup cls.name defs of
        Just (AliasBody ps body _ _ true) | not atBase ->
          let sameParams = A.length ps == A.length cls.params
                && A.all identity (A.zipWith (\p q -> p.name == q.name) ps cls.params)
          in fromMaybe inherited (fieldsOf defs (if sameParams then body else Shape.reference cls))
        _ -> inherited
      requiredFields = case array of
        Just _ -> A.mapMaybe prototype members
        Nothing -> fromMaybe [] (fieldsOf defs target)
      instanceMember m = not m.isStatic && m.access /= "private-id"
      namedMember m = instanceMember m && inferred m.indexKey
      -- A member lookup selects the first overload in source order.
      -- NameIndex keeps the last entry, so insert in reverse order.
      named = if A.length requiredFields < 16 || A.length cls.members < 16 then
                \name -> A.find (\m -> namedMember m && m.name == name) cls.members
              else
                let pairs = A.mapMaybe (\m -> if namedMember m then Just (Tuple m.name m) else Nothing) cls.members
                    index = Names.fromPairs (A.reverse pairs)
                in \name -> Names.lookup name index
      findMember expected = case expected.kind of
        IndexKey _ key ->
          let expectedKey = resolve defs key
          in case A.find (\m -> instanceMember m && not (inferred m.indexKey) &&
               render key == render m.indexKey) cls.members of
               Just m -> Just m
               Nothing -> A.find (\m -> instanceMember m && not (inferred m.indexKey) &&
                 indexAccepts (resolve defs m.indexKey) expectedKey) cls.members
        ComputedKey _ key -> A.find (\m -> instanceMember m &&
          sameType (resolve defs m.computed) (resolve defs key)) cls.members
        _ | isNamed expected && not (privateField expected) -> named expected.name
        _ -> Nothing
      -- An implements clause may refer to a class indirectly through
      -- an interface. It cannot confer access to a protected origin.
      derived expected = atBase || case expected.kind of
        ClassProperty _ "protected" info ->
          case classReference env (TNamed 0 info.declaredBy []) of
            Just base -> derivedClass env cls.at base
            -- Imported declarations have no local class site. Their
            -- qualified property origins survive across module boundaries.
            Nothing -> case A.find (sameField expected) inherited of
              Just { kind: ClassProperty original "protected" actual } ->
                actual.declaredBy == info.declaredBy || original == info.declaredBy
              _ -> false
        _ -> false
      visible actual expected = case expected.kind of
        ClassProperty owner "private" _ -> case actual.kind of
          ClassProperty source "private" _ -> source == owner
          _ -> false
        ClassProperty _ "protected" _ -> derived expected
        _ -> isPublic actual
      -- Overload declarations, excluding the implementation, form the
      -- visible method. Every target must match a source signature.
      compatible member expected =
        let accepts ty = assignableMember defs ty expected || case ty, expected.ty, expected.kind of
              TFunction [] ps ret, TFunction [] [rest] result, MethodKey
                | rest.rest, TUnion choices <- rest.ty
                , A.all isTuple choices, A.all (\p -> p.name /= "this") ps ->
                  -- A tuple-rest union describes whole argument lists.
                  -- Method bivariance compares the tuples in both directions.
                  let args = parameterTuple ps
                  in (assignable defs args rest.ty || assignable defs rest.ty args) &&
                     assignableMember defs (TFunction [] [] ret) (expected { ty = TFunction [] [] result })
              _, _, _ -> false
            isTuple (TTuple _ _) = true
            isTuple _ = false
        in accepts (Shape.propertyType member) || Shape.signatureOnly member &&
             A.any (\m -> m.at /= member.at && Shape.sameMethod m member && Shape.signatureOnly m && accepts m.ty) cls.members
      verify acc expected =
        case findMember expected of
          Just member
            | not (inferred member.indexKey) && not (assignable defs member.ty expected.ty) ->
                acc { inaccessible = true }
            | not (compatible member expected) || (member.optional && not expected.optional) ->
                let issue m = diagnostic m.at 2416 ("Property '" <> member.name <> "' in type '" <> cls.name <> "' is not assignable to the same property in base type '" <> describeType target <> "'.")
                    locations = if Shape.signatureOnly member then A.filter (Shape.sameMethod member) cls.members else [member]
                in if atBase && member.parameter >= 0 then acc { inaccessible = true }
                   else acc { errors = acc.errors <> map issue locations }
            | inaccessible (derived expected) member expected -> acc { inaccessible = true }
          -- A base member without an override is already inherited.
          -- Only an implements clause can report it as missing.
          Nothing | not atBase && not expected.optional ->
             case A.find (sameField expected) providedFields of
               Just f | not f.optional && visible f expected && assignableMember defs f.ty expected -> acc
               _ -> acc { missing = true }
          _ -> acc
      -- Array contracts have indexed elements and prototype members even
      -- when they have no ordinary object fields. An array subclass inherits
      -- those members. An implements clause alone supplies no implementation.
      arrayContract ro =
        let indexed = case _ of
              {kind: IndexKey _ TNumber} -> true
              _ -> false
            provided key = A.any (\f -> f.name == key && isPublic f && not f.optional) members
        in not atBase && (inferred cls.parent || not (assignable defs cls.parent target))
           && (not (A.any indexed members) || not (A.all provided (Library.arrayKeys ro)))
      special = case resolved of
        TFunction _ _ _ -> true
        _ -> fromMaybe false (map arrayContract array)
      issues = foldl verify { missing: special, inaccessible: false, errors: [] } requiredFields
      missing = if issues.inaccessible && atBase && A.null issues.errors then
          [diagnostic cls.at 2415 ("Class '" <> cls.name <> "' incorrectly extends base class '" <> describeType target <> "'.")]
        else if (issues.missing || issues.inaccessible) && not atBase && (A.null issues.errors || isNothing array) then
          let classError name = diagnostic cls.at 2720 ("Class '" <> cls.name <> "' incorrectly implements class '" <>
                name <> "'. Did you mean to extend '" <> name <> "' and inherit its members as a subclass?")
          in case classInstance env target of
            Just ref -> [classError (describeType ref.ty)]
            Nothing | TNamed _ key _ <- target, Just binding <- Map.lookup key env.values
              , binding.storage == "import", TObject fs <- binding.ty, A.any isClassKey fs ->
                [classError (describeType target)]
            Nothing -> [diagnostic cls.at 2420 ("Class '" <> cls.name <> "' incorrectly implements interface '" <> describeType target <> "'.")]
        else []
      weak = if not atBase && A.null missing && A.null issues.errors then
          case resolved of
            TObject ys | disjointWeak (TObject (Shape.members cls false inherited)) ys ->
              [diagnostic cls.at 2559 ("Type '" <> cls.name <> "' has no properties in common with type '" <> describeType target <> "'.")]
            _ -> []
        else []
      invalid = if atBase then [] else implementsErrors env target
  in if A.null invalid then missing <> weak <> issues.errors else invalid
