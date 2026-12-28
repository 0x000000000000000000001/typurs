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
import Data.String.CodeUnits as CU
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
import Typurs.Check.Structural (disjointWeak, isWeakTarget, rebindObjectReceiverSite)
import Typurs.Check.Scope (findValue, Context, Scope, Typed, bind, captureParameters, captureParametersLeave, classArguments, classInstance, classReference, closureScope, derivedClass, defineClass, defineClassWithBase, fixedArgument, nullish, parentValue, prepareClassBase, put)
import Typurs.Check.Validation (ambientReferenceErrors, KeyContext(..), computedKeyErrors, complexKeyErrors, typeErrors, typeErrorsNoSuggest, indexSignatureErrors, hasNamedArityError)
import Typurs.Check.Types
import Typurs.Memo (sameTypeRef)
import Typurs.NameIndex as Names
import Typurs.Syntax (Decorator, Field, FieldKind(..), Param, TypeArg, TypeParam, ClassDecl, ClassMember, Diagnostic, Expr(..), Stmt(..), Type(..))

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
          checked = callWith TInfer expected env arg at (Collection.signature defs expected arg types args (receiverType value signature)) types args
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
      instanceUsesReceiver = case _ of
        TObject fs -> A.any (usesReceiver <<< _.ty) fs
        TIntersection parts -> A.any instanceUsesReceiver parts
        other -> usesReceiver other
      value = case findValue cls.name result.env, Map.lookup cls.name result.env.defs of
        Just binding, Just (AliasBody params instanceTy _ _ _) ->
          let anonThis = TNamed Shape.receiverSite "#anon#this" []
              t1 = if instanceUsesReceiver instanceTy then replaceSingle "this" anonThis instanceTy else instanceTy
              safeInstance = rebindObjectReceiverSite anonThis t1
          in inlineAlias cls.name params safeInstance binding.ty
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
  , sameBaseDefs :: Boolean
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
        let receiver = case findValue cls.name state.env of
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
        let scoped = if static then
                       if A.null cls.params then current.defs
                       else foldl (\table p -> Map.insert p.name StaticParameter table) current.defs cls.params
                     else Map.insert "this" (Parameter self) (parameters current.defs cls.params)
        in if Set.member "this" current.cold.queries
           then Map.insert (queryKey "this") (AliasBody [] (if static then Shape.classValue cls base else self) cls.at current.level false) scoped
           else scoped
      hasStaticMember = A.any _.isStatic cls.members
      instDefs0 = memberDefs env false
      statDefs0 = if hasStaticMember then memberDefs env true else env.defs
      ctorDefs0 = if Map.member "this" defs || Set.member "this" env.cold.queries then Map.delete "this" instDefs0 else defs
      clsLocalDefs =
        let withParams = foldl (\s p -> Set.insert p.name s) env.localDefs cls.params
        in Set.insert "this" (if Set.member "this" env.cold.queries then Set.insert (queryKey "this") withParams else withParams)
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
        Instantiation _ e targs -> A.any (usesReceiver <<< _.ty) targs || exprUsesReceiver e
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
      clsBaseType = Shape.baseType cls base
      clsEnclosing = enclosing env cls
      selfReceiver = case self of
        TNamed _ name args -> TNamed Shape.receiverSite name args
        _ -> self
      contextWith mDefs current decl m =
        let receiver = case m.ty of
              _ | m.isStatic -> Shape.classValue decl base
              _ | usesReceiver m.ty -> TNamed m.at "this" []
              _ | not m.method && not (Shape.isConstructor m) && inferred m.ty -> TNamed m.at "this" []
              _ | cls.hasThisType, Arrow _ _ _ output _ stmts <- m.value, usesReceiver output || A.any stmtUsesReceiver stmts -> TNamed m.at "this" []
              _ | Shape.isConstructor m && A.any receiverField decl.members -> TNamed m.at "this" []
              -- Keep the class and its arguments for ordinary checking.
              -- A declaration must still distinguish this polymorphic
              -- receiver from an independently constructed instance.
              _ -> selfReceiver
            -- An unbound extends operand already has a diagnostic. Static
            -- super still has a base syntactically, so do not add TS2335.
            super
              | nullBase = TNull
              | not m.isStatic = clsBaseType
              | inferred base && not (inferred cls.parent) = TAny
              | otherwise = base
            ctorFn = if Shape.isConstructor m then current.fn + 1 else -1
            superCall = if ctorFn < 0 || inferred cls.parent || nullBase then super else
              case map (\ps -> TFunction [] ps TVoid) (Shape.superParameters decl base) of
                [one] -> one
                signatures -> TIntersection signatures
            receiverEnv = bind (current { defs = mDefs, localDefs = clsLocalDefs
              , cold = current.cold { className = cls.name, enclosingClasses = clsEnclosing, protectedOwners = protectedOwners, privateNames = privateNames, constructorFn = ctorFn, superCall = superCall } }) m.at "this" "this" receiver true
            arguments = classArguments receiverEnv m.at m.method
            local = case m.value of
              Arrow _ _ _ _ info _ | ctorFn >= 0 && info.ownsNewTarget ->
                bind arguments m.at "new.target" "new.target" (Shape.classValue decl base) true
              _ -> arguments
        in bind local m.at "super" "super" super true
      context current decl m = contextWith (memberDefs current m.isStatic) current decl m
      contextEnv m = contextWith (if m.isStatic then statDefs0 else instDefs0) env cls m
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
      memberFlags = scanMembers 0 (A.length cls.members) { hasInfInst: false, hasUninitInfInst: false, nonMethodCount: 0, hasUninitField: false, hasInferredInitField: false, hasAnyUnannotatedField: false }
        where
        scanMembers i n acc
          | i >= n = acc
          | otherwise = case A.index cls.members i of
              Nothing -> acc
              Just f ->
                if f.method then scanMembers (i + 1) n acc
                else
                  let isMissing = case f.value of
                        Missing _ -> true
                        _ -> false
                      isInf = inferred f.ty
                      isInst = not f.isStatic
                      isNonParam = f.parameter < 0
                  in scanMembers (i + 1) n
                    { hasInfInst: acc.hasInfInst || (isInst && isInf)
                    , hasUninitInfInst: acc.hasUninitInfInst || (isInst && isInf && isMissing)
                    , nonMethodCount: if isNonParam then acc.nonMethodCount + 1 else acc.nonMethodCount
                    , hasUninitField: acc.hasUninitField || (isNonParam && isMissing)
                    , hasInferredInitField: acc.hasInferredInitField || (isInf && not isMissing)
                    , hasAnyUnannotatedField: acc.hasAnyUnannotatedField || (inferred f.indexKey && isInf)
                    }
      ctorScope = case ctor of
        Just m@{value: Arrow _ _ ps _ _ _}
          | memberFlags.hasInfInst ->
              let outer = contextEnv m
                  inner = outer { level = outer.level + 1, fn = outer.fn + 1, cold = outer.cold { fnLevel = outer.level + 1 } }
              in Just (Defaults.parameters check bindInput inner ps ps).scope.env
        _ -> Nothing
      hasUninitImplicitField = memberFlags.hasUninitInfInst
      evaluateWrite local value = (check local Assignment (first value) TInfer value).ty
      writes = if provisional && not hasUninitImplicitField then Map.empty
               else Writes.collect evaluateWrite contextEnv cls ctorScope body
      -- Null bases, including expressions and aliases, have no super
      -- constructor. Keep the original expression for binding and emit.
      initializationClass current = case current.parent of
        TNamed at _ _ | nullBase -> current { parent = TNamed at "null" [] }
        _ -> current
      inheritedAbstractSet =
        if not (inferred base) && not (isAny base) && isNothing cls.baseExpression && not nullBase && A.null cls.params then
          Just (foldl (\s f -> case f.kind of
            ClassProperty _ _ info | info.abstract && not info.method -> Set.insert f.name s
            _ -> s) Set.empty classBase.inherited)
        else Nothing
      hasUninitField = memberFlags.hasUninitField
      hasInferredInitField = memberFlags.hasInferredInitField
      deferInitAnalysis = defer && isNothing expression && not provisional && not hasUninitField && not memberFlags.hasAnyUnannotatedField && Map.isEmpty writes
      analysis = if (provisional && not hasInferredInitField && Map.isEmpty writes) || deferInitAnalysis then { pending: Set.empty, dependencies: Map.empty, softDependencies: Map.empty, errors: [] }
                 else Init.analyzeWith inheritedAbstractSet env (Map.insert "this" (Parameter self) defs) (initializationClass cls) ctor body writes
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
              Instantiation _ x _ -> goExpr a x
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
                    scope = bind (outer { defs = memberDefs outer true, localDefs = clsLocalDefs }) m.at "computed-this" "this" self true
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
            checkTypeErrs = if env.cold.suppressSuggestions then typeErrorsNoSuggest else typeErrors
            computeAnnotation _ = keyErrors unit <> checkTypeErrs annotationDefs0 m.ty
            computeAnnotationIn fd = keyErrorsIn fd.defs <> checkTypeErrs (annotationDefsFor fd) m.ty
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
                                                  Just u -> contextWith (if m.isStatic then fd.sStatDefs else fd.sInstDefs) fd.sEnv u.decl m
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
                                     Just u -> contextWith (if m.isStatic then fd.sStatDefs else fd.sInstDefs) fd.sEnv u.decl m
                                     Nothing -> contextWith (if m.isStatic then fd.statDefs else fd.instDefs) fd.env cls m
                                   depth = if m.isStatic then local.fn else local.fn + 1
                                   scope = local { fn = depth, cold = local.cold { propertyFn = depth } }
                                   isBuiltinSymbol = case findValue "Symbol" scope of
                                     Nothing -> true
                                     Just b -> b.level < 0 || b.storage == "ambient" || (b.at < 0 && b.storage == "import")
                                   symbolInit = case m.value of
                                     Call _ (Identifier _ "Symbol") _ _ -> isBuiltinSymbol
                                     Call _ (Member _ (Identifier _ "Symbol") "for") _ _ -> isBuiltinSymbol
                                     _ -> false
                                   initTarget = case m.ty of
                                     TUnique _ _ | m.readonly && symbolInit -> TSymbol
                                     _ -> optional m.optional m.ty
                               in computeAnnotationIn fd <> (check scope Assignment m.at initTarget m.value).errors }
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
                        Just local | Just p <- findValue m.name local, p.at == m.at, not (inferred p.ty) -> p.ty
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
                        Just u -> evaluateWrite (context (defineClassWithBase classBase local u.decl true) u.decl m) value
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
                        Just u -> context u.ctx u.decl m
                        Nothing -> contextEnv m
                      -- Every property starts its own flow container. Only
                      -- instance fields defer lexical reads until construction.
                      depth = if m.isStatic then local.fn else local.fn + 1
                      scope = local { fn = depth, cold = local.cold { propertyFn = depth } }
                      -- A class expression can inherit context for static fields.
                      -- Infer each initializer with that hint, then check the
                      -- class as a whole to avoid excess-property errors here.
                      isBuiltinSymbol = case findValue "Symbol" scope of
                        Nothing -> true
                        Just b -> b.level < 0 || b.storage == "ambient" || (b.at < 0 && b.storage == "import")
                      symbolInit = case m.value of
                        Call _ (Identifier _ "Symbol") _ _ -> isBuiltinSymbol
                        Call _ (Member _ (Identifier _ "Symbol") "for") _ _ -> isBuiltinSymbol
                        _ -> false
                      initTarget = case declaredTy of
                        TUnique _ _ | m.readonly && symbolInit -> TSymbol
                        _ -> optional m.optional declaredTy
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
                            Nothing -> check scope Assignment m.at initTarget m.value
                        _ -> check scope Assignment m.at initTarget m.value
                      -- Class fields adopt the declaration-site type of an
                      -- explicitly annotated initializer reference.
                      source = case m.value of
                        Identifier _ key | Just b <- findValue key scope, b.explicit, not (inferred b.declared) -> b.declared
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
                                      Just u -> u.decl.members
                                      Nothing -> cls.members
                                in A.any (\f -> f.name == prop && f.isStatic == m.isStatic && ((f.method && f.accessor == "") || f.bivariant)) membersNow
                                   || case findValue "this" scope >>= (\b -> fieldsOf scope.defs b.ty) >>= readField prop of
                                        Just f -> methodFieldKind f.kind
                                        Nothing -> false
                              _ -> case fieldsOf scope.defs (check scope Assignment m.at TInfer recv).ty >>= readField prop of
                                Just f -> methodFieldKind f.kind
                                Nothing -> false
                  in { item: m { ty = if not implicit then declaredTy else if keepLiteral then source else widen source, bivariant = m.bivariant || isBivariantInit }
                     , errors: if provisional then [] else annotation <> checked.errors <> ambient, pending: [] }
      -- A structural comparison can read a field indirectly while
      -- inferring it. Reuse the ordinary property dependency graph.
      inspect m value = evaluateWrite (contextEnv m) value
      dependencies = if provisional then analysis else case FieldVariance.dependency defs cls inspect of
        Nothing -> analysis
        Just at ->
          let add prior = Just (A.cons at (fromMaybe [] prior))
          in analysis { dependencies = Map.alter add at analysis.dependencies }
      fields = Init.inferFieldsCached cls dependencies (\d -> defineClassWithBase classBase env d true) field
      typed = cls { members = map _.item fields }
      -- Instance methods can run after flow refinements have expired.
      -- Keep the class, its fields, and narrowed outer const / unmodified let bindings.
      captured = if env.level == 0 then env else closureScope env cls.at
      paramsShadowOuter = not (A.null cls.params) && A.any (\p -> Map.member p.name outerEnv.defs) cls.params
      reuseOuterTyped = not provisional && env.level == 0 && isNothing expression && not paramsShadowOuter
      mkInitialScope _ =
        let ot = if reuseOuterTyped then Just (defineClassWithBase classBase outerEnv typed true) else Nothing
            ds = if provisional then captured
                 else case ot of
                   Just baseC -> if A.null cls.params then baseC else (captureParameters baseC cls.params).env
                   Nothing -> defineClass captured typed true
            sc = case expression of
              Just { binding: Just var }
                | var.name /= cls.name, Just classVal <- findValue cls.name ds ->
                  bind ds var.at var.storage var.name classVal.ty false
              _ -> ds
        in { outerTyped: ot, scope: sc }
      canDeferOuterTyped = reuseOuterTyped && defer && Map.member cls.name outerEnv.defs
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
      contextualIn mDefs s t m = case m.accessor, m.ty of
        "set", TFunction _ [p] _ | inferred p.ty ->
          case counterpart "get" m of
            Just getter -> case (check (contextWith mDefs s t getter) Assignment getter.at TInfer (getterBody getter)).ty of
              TFunction _ _ result -> TFunction [] [p { ty = result }] TVoid
              _ -> TInfer
            Nothing -> TInfer
        _, _ -> TInfer
      -- An illegal body on an ambient method is still type-checked.
      hasBody m = case m.value of
        Arrow _ _ _ _ _ _ -> true
        _ -> false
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
      isVoidOnlyMethod m = case m.value of
        Arrow _ _ _ _ spec mBody -> m.accessor == "" && not spec.generator && not (hasValueReturn mBody)
        _ -> false
      unfinishedMethod entry = entry.item.method && entry.item.accessor /= "set" && not entry.item.abstract && not (Shape.isConstructor entry.item) && hasBody entry.item && hasInferTy entry.item.ty && not (Set.member (overloadKey entry.item) sigKeys)
      unannotatedMethodRaw m = m.method && m.accessor /= "set" && not m.abstract && not (Shape.isConstructor m) && hasBody m && hasInferTy m.ty && not (Set.member (overloadKey m) sigKeys) && not (isVoidOnlyMethod m)
      unannotatedInfo = if provisional then { names: Set.empty, sites: Set.empty }
                        else foldl (\acc m -> if unannotatedMethodRaw m then { names: Set.insert m.name acc.names, sites: Set.insert m.at acc.sites } else acc) { names: Set.empty, sites: Set.empty } typed.members
      unannotatedNames = unannotatedInfo.names
      unannotatedMethod m = Set.member m.at unannotatedInfo.sites
      unannotatedGetter m = m.method && m.accessor == "get" && not m.abstract && hasBody m && hasInferTy m.ty
      hasUnannotatedGetter = not provisional && A.any unannotatedGetter typed.members
      stmtsCallSelfMember skipName names stmts = A.any stmtCalls stmts
        where
        go = case _ of
          Member _ (Identifier _ objName) prop | (objName == "this" || (cls.name /= "" && objName == cls.name)) && prop /= skipName -> Set.member prop names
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
          Instantiation _ e _ -> go e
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
      callsOtherUnannotatedIn pool m
        | Set.size pool == 1 && Set.member m.name pool = false
        | otherwise = case m.value of
            Arrow _ _ _ _ _ stmts -> stmtsCallSelfMember m.name pool stmts
            _ -> false
      callsOtherSites = if provisional || Set.isEmpty unannotatedNames then Set.empty
                        else foldl (\s m -> if m.method && not m.abstract && hasBody m && callsOtherUnannotatedIn unannotatedNames m then Set.insert m.at s else s) Set.empty typed.members
      callsOtherUnannotated m = Set.member m.at callsOtherSites
      fieldNeedsRepair fItem =
        not fItem.item.method &&
          (A.any (\d -> d.code == 7008) fItem.errors
            || hasInferTy fItem.item.ty
            || (not (Set.isEmpty unannotatedNames)
                  && case A.find (\m -> m.at == fItem.item.at) cls.members of
                       Just rawM | inferred rawM.ty -> stmtsCallSelfMember "" unannotatedNames [Expression rawM.value]
                       _ -> false))
      hasField7008 = not provisional && A.any fieldNeedsRepair fields
      hasTier2 = not provisional && not (Set.isEmpty unannotatedNames)
        && (hasField7008 || not (Set.isEmpty callsOtherSites))
      isTier1 m = not provisional && ((unannotatedGetter m && not (callsOtherUnannotated m)) || (hasTier2 && unannotatedMethod m && not (callsOtherUnannotated m)))
      isTier1b m = not provisional && unannotatedMethod m && callsOtherUnannotated m
      hasTier1b = not provisional && A.any isTier1b typed.members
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
          Instantiation _ e _ -> exprHasFn e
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
          let target = contextualIn mDefs s t m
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
      hasDefaultPattern p = case p.pattern of
        Just (Binary _ _ "=" _ _) -> true
        _ -> false
      classifyMethod s sInstDefs sStatDefs t m
        | provisional && m.method && not m.abstract && hasBody m =
            if not (Set.isEmpty sigKeys) && m.accessor == "" && not (Shape.isConstructor m) && Set.member (overloadKey m) sigKeys then
              Left { item: m, errors: [], pending: [] }
            else case m.value of
              Arrow _ ns ps result spec mBody | not spec.generator && A.all simpleParam ps ->
                let needsRetScan = (m.accessor == "" || m.accessor == "get") && not (Shape.isConstructor m) && inferred result
                    bodyHasValRet = needsRetScan && hasValueReturn mBody
                    voidRet = m.accessor == "" && not (Shape.isConstructor m) && inferred result && spec.declaration && not bodyHasValRet
                    canDeferSet = m.accessor == "set" && A.null ns && inferred result && case ps of
                      [p] -> not (inferred p.ty) && not p.optional && not p.rest && isNothing p.pattern && not (Defaults.defaulted p)
                      _ -> false
                    canDeferMethod = s.fn == 0 && (
                      ((m.accessor == "" || m.accessor == "get") && not (Shape.isConstructor m) && (not (hasInferTy result) || voidRet))
                      || canDeferSet
                      || (Shape.isConstructor m && not spec.async))
                    retTy = if Shape.isConstructor m || canDeferSet then TVoid
                            else if voidRet then (if spec.async then Async.promise TVoid else TVoid)
                            else result
                in if canDeferMethod then
                     let mDefs = if m.isStatic then sStatDefs else sInstDefs
                         reuseDeclared = not voidRet && not canDeferSet && not (Shape.isConstructor m) && A.null ns && not (A.any hasDefaultPattern ps) && case m.ty of
                           TFunction [] _ _ -> true
                           _ -> false
                         kept = if reuseDeclared then
                                  if A.any (hasInferTy <<< _.ty) ps then elideInferTy m.ty else m.ty
                                else
                                  let knownTy = if A.null ns then TFunction [] (publicParams ps) retTy
                                                else captureParametersLeave (s { defs = mDefs }) ns ns (publicParams ps) retTy
                                      elided = if hasInferTy knownTy then elideInferTy knownTy else knownTy
                                  in if sameType m.ty elided then m.ty else elided
                     in Left { item: m { ty = kept }, errors: [], pending: [] }
                   else if needsRetScan && bodyHasValRet then
                     let mDefs = if m.isStatic then sStatDefs else sInstDefs
                         checked = methodInWith mDefs s t m
                     in Left { item: checked.item, errors: [], pending: [] }
                   else
                     let provTy = case m.ty of
                           TFunction pns pps TInfer | not spec.generator && (if needsRetScan then not bodyHasValRet else not (hasValueReturn mBody)) ->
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
                       canDeferSet = m.accessor == "set" && A.null ns && inferred result && case ps of
                         [p] -> not (inferred p.ty) && not p.optional && not p.rest && isNothing p.pattern && not (Defaults.defaulted p)
                           && not (hasInferTy p.ty) && validNamedArity true mDefs p.ty
                         _ -> false
                       canDeferMethod = s.fn == 0 && (
                         ((m.accessor == "" || m.accessor == "get") && not (Shape.isConstructor m)
                           && (voidRet || thisRet || (not (hasInferTy result) && validNamedArity true (if A.null ns then mDefs else parameters mDefs ns) result)))
                         || canDeferSet
                         || (Shape.isConstructor m && not spec.async && not (hasValueReturn mBody)))
                   in if canDeferMethod then
                        let reuseDeclared = not voidRet && not thisRet && not canDeferSet && not (Shape.isConstructor m)
                              && A.null ns && not (A.any hasDefaultPattern ps)
                              && case m.ty of
                                   TFunction [] _ _ -> true
                                   _ -> false
                        in if reuseDeclared && not (A.any (hasInferTy <<< _.ty) ps) then
                             Left { item: m, errors: []
                                  , pending: [{ weight: 1 + stmtWeight mBody + sigWeight m.ty / 2, run: runMethod }] }
                           else
                             let retTy = if Shape.isConstructor m || canDeferSet then TVoid
                                         else if voidRet then (if spec.async then Async.promise TVoid else TVoid)
                                         else if thisRet then
                                           if usesReceiver m.ty || (cls.hasThisType && A.any stmtUsesReceiver mBody) then TNamed m.at "this" []
                                           else selfReceiver
                                         else result
                                 knownTy = if A.null ns then TFunction [] (publicParams ps) retTy
                                           else captureParametersLeave (s { defs = mDefs }) ns ns (publicParams ps) retTy
                             in if not (hasInferTy knownTy) then
                                  let kept = if sameType m.ty knownTy then m.ty else knownTy
                                  in Left { item: m { ty = kept }, errors: []
                                          , pending: [{ weight: 1 + stmtWeight mBody + sigWeight knownTy / 2, run: runMethod }] }
                                else Right (\sR sInstR sStatR -> methodInWith (if m.isStatic then sStatR else sInstR) sR t m)
                      else if isInferOnlyMethod s m then
                        Right (\sR sInstR sStatR ->
                          let mDefsR = if m.isStatic then sStatR else sInstR
                              checked = methodInWith mDefsR (sR { cold = sR.cold { inferOnly = true, suppressSuggestions = true } }) t m
                          in if hasInferTy checked.item.ty then methodInWith mDefsR sR t m
                             else { item: checked.item, errors: [], pending: [{ weight: 1 + stmtWeight mBody, run: runMethod }] })
                      else Right (\sR sInstR sStatR -> methodInWith (if m.isStatic then sStatR else sInstR) sR t m)
                 _ -> Right (\sR sInstR sStatR -> methodInWith (if m.isStatic then sStatR else sInstR) sR t m)
        | m.method && not m.abstract && hasBody m = Right (\sR sInstR sStatR -> methodInWith (if m.isStatic then sStatR else sInstR) sR t m)
        | otherwise = Left (methodInWith (if m.isStatic then sStatDefs else sInstDefs) s t m)
      finalizeMethods fieldsUsed allMethDeferred mbSUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped methods =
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
                , Just prevVal <- findValue cls.name outerEnv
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
                    | A.null final.decorators && A.all (\m -> A.null m.decorators && A.null m.paramDecorators) final.members = []
                    | otherwise =
                        let local = completed' { cold = completed'.cold { privateNames = privateNames, protectedOwners = protectedOwners
                                              , className = cls.name, enclosingClasses = enclosing outerEnv' cls } }
                        in Decorators.validate check outerEnv' local final
              in decorators <> cycles
            validateClassPost fd =
              let outerEnv' = fd.outerEnv
                  env' = fd.env
                  defs' = fd.defs
                  contractDefs' = fd.contractDefs
                  -- Walking a cycle can encounter the subclass's own declarations
                  -- as apparent base members. There is no override in that case.
                  circular = case derived.parent of
                    TNamed _ _ _ | Just parent <- classReference env' derived.parent -> derivedClass env' parent cls.at
                    _ -> false
                  parentFields =
                    if not circular && A.null cls.params && not (isAny base) then Just classBase.inherited
                    else fieldsOf defs' derived.parent
                  inherited = if circular then [] else fromMaybe [] parentFields
                  statics = fieldsOf defs' base
                  staticsArr = fromMaybe [] statics
                  parentUnchanged = case derived.parent of
                    TNamed _ pname _ -> case Map.lookup pname outerEnv.defs, Map.lookup pname defs' of
                      Just (AliasBody _ b1 _ _ _), Just (AliasBody _ b2 _ _ _) -> sameTypeRef b1 b2
                      _, _ -> false
                    _ -> false
                  contractParent =
                    if not circular && sameTypeRef derived.parent cls.parent && not (usesReceiver derived.parent) && fd.sameBaseDefs && (not (A.null cls.params) || isAny base || parentUnchanged) then parentFields
                    else fieldsOf contractDefs' derived.parent
                  validate = contract (outerEnv' { defs = contractDefs' }) derived (fromMaybe [] contractParent)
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
                        hasComplex = A.any (\m -> m.isStatic == static && inferred m.indexKey && not (Shape.isConstructor m) && not m.method && case m.keyExpr of
                          Just _ -> true
                          Nothing -> false) final.members
                        synthetic = if not hasComplex then [] else
                          let sameSide = A.filter (\m -> m.isStatic == static && inferred m.indexKey && not (Shape.isConstructor m)) final.members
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
                          in if not hasSynthStr && not hasSynthNum then [] else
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
                                      scope = bind (outer { defs = memberDefs outer true, localDefs = clsLocalDefs }) m.at "computed-this" "this" self true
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
                  indexErrors = indices defs' false inherited <> indices env'.defs true (A.filter (\f -> not (f.at == -2 && isNamed f && f.name == "prototype")) staticsArr)
                  -- A newly inferred type can make a constructor read unsafe. Run
                  -- definite-assignment checks with the completed member types.
                  initResult = if deferInitAnalysis then Init.analyzeWith inheritedAbstractSet env' (Map.insert "this" (Parameter self) defs') (initializationClass cls) ctor body writes else analysis
                  initialization = if Map.isEmpty writes then initResult.errors
                                   else (Init.analyzeWith inheritedAbstractSet env' defs' (initializationClass typed) ctor body Map.empty).errors
              in classMemberErrors defs' final <> extendsErrors outerEnv' cls <> instanceErrors <> staticErrors <>
                 inheritedErrors (not (isNothing expression)) defs' derived base parentFields statics <> overrideErrors env'.cold.useDefineForClassFields defs' derived inherited initResult.pending <> indexErrors <> initialization <>
                 unusedPrivateFieldErrors env'.cold.noUnusedLocals cls
            validateClass fd =
              validateClassPre fd <> Overloads.validate fd.defs final <> validateClassPost fd
            buildFinalDefs mbDefs =
              let sUseEff = case mbSUse of
                    Just sc -> sc
                    Nothing -> if A.null cls.params then completed else (captureParameters completed cls.params).env
              in case mbDefs of
              Just fDefs | canApplyFinal fDefs ->
                let defs' = if A.null cls.params then fDefs else parameters fDefs cls.params
                    instBase = Map.insert "this" (Parameter self) defs'
                    hasThisQ = Set.member "this" env.cold.queries
                    instDefs' = if hasThisQ then Map.insert (queryKey "this") (AliasBody [] self cls.at env.level false) instBase else instBase
                    statDefs' = if hasStaticMember then memberDefs (env { defs = fDefs }) true else fDefs
                    ctorDefs' = if hasThisQ || Map.member "this" defs' then Map.delete "this" instDefs' else defs'
                in { outerEnv: outerEnv { defs = fDefs }
                   , env: env { defs = fDefs }
                   , defs: defs'
                   , instDefs: instDefs'
                   , statDefs: statDefs'
                   , ctorDefs: ctorDefs'
                   , sEnv: sUseEff { defs = fDefs }
                   , sInstDefs: instDefs'
                   , sStatDefs: statDefs'
                   , completed: completed { defs = fDefs }
                   , contractDefs: instBase
                   , sameBaseDefs: true
                   }
              _ ->
                let sInstEff = case mbSUse of
                      Just _ -> sInstDefs0
                      Nothing -> memberDefs sUseEff false
                    sStatEff = case mbSUse of
                      Just _ -> sStatDefs0
                      Nothing -> if hasStaticMember then memberDefs sUseEff true else sUseEff.defs
                in { outerEnv
                   , env
                   , defs
                   , instDefs: instDefs0
                   , statDefs: statDefs0
                   , ctorDefs: ctorDefs0
                   , sEnv: sUseEff
                   , sInstDefs: sInstEff
                   , sStatDefs: sStatEff
                   , completed
                   , contractDefs: Map.insert "this" (Parameter self) (parameters completed.defs cls.params)
                   , sameBaseDefs: false
                   }
            duplicateClass = isNothing expression && case findValue cls.name outerEnv of
              Just prior | prior.level == outerEnv.level && prior.at /= cls.at
                && (prior.storage == "class" || prior.storage == "ambient-class") -> true
              _ -> false
            fieldPending = A.concatMap _.pending fieldsUsed
            methodPending = A.concatMap _.pending methods
            syncErrors = A.concatMap _.errors fieldsUsed <> A.concatMap _.errors methods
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
            fieldsAllDefer = A.all (\f -> not (A.null f.pending) || f.item.parameter >= 0 || isSimpleLiteralField f || (f.item.method && (hasBody f.item || f.item.accessor == ""))) fieldsUsed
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
      finishWithPass1 fieldsUsed allMethDeferred mbSUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped pass1 =
        if provisional || not (A.any unfinishedMethod pass1) then
          CheckDone (finalizeMethods fieldsUsed allMethDeferred mbSUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped pass1)
        else
          let seed entry = if not (unfinishedMethod entry) then entry.item else case entry.item.ty of
                TFunction ns ps _ -> entry.item { ty = TFunction ns ps TAny }
                other -> entry.item { ty = elideInferTy other }
              resolved1 = cls { members = map seed pass1 }
              scope2 = defineClass captured resolved1 true
              recheckOne entry =
                let m = entry.item
                    mDefs2 = memberDefs scope2 m.isStatic
                    target = contextualIn mDefs2 scope2 resolved1 m
                    checked = check (contextWith mDefs2 scope2 resolved1 m) Assignment m.at target (getterBody m)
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
               CheckFork recheckThunks (\results -> CheckDone (finalizeMethods fieldsUsed false mbSUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped (mergeRecheck results)))
             else
               CheckDone (finalizeMethods fieldsUsed false mbSUse sInstDefs0 sStatDefs0 baseTyped baseOuterTyped (map (\entry -> if unfinishedMethod entry then recheckOne entry else entry) pass1))
      methodWeight m = case m.value of
        Arrow _ _ _ _ _ mBody -> 1 + stmtWeight mBody
        _ -> 1
      runAfterGetters mbInit getterPass0 =
        let runPass1 fieldsUsed mbSUse sInstDefs sStatDefs typed1 outerTyped1 classified =
              let hasAnyRight = A.any (case _ of
                    Right _ -> true
                    Left _ -> false) classified
              in if not hasAnyRight then
                   let pass1 = map (case _ of
                         Left entry -> entry
                         Right _ -> { item: { at: 0, start: 0, name: "", literalName: false, computed: TInfer, keyExpr: Nothing, indexKey: TInfer, numeric: false, access: "public", isStatic: false, abstract: false, override: false, declared: false, readonly: false, optional: false, definite: false, accessor: "", method: false, constructor: false, bivariant: false, parameter: -1, ty: TInfer, value: Missing 0, decorators: [], paramDecorators: [] }, errors: [], pending: [] }) classified
                   in finishWithPass1 fieldsUsed true mbSUse sInstDefs sStatDefs typed1 outerTyped1 pass1
                 else
                   let resolved = case mbSUse of
                         Just sc -> { scope: sc, outerTyped: outerTyped1, sInst: sInstDefs, sStat: sStatDefs }
                         Nothing ->
                           let init = mkInitialScope unit
                               si = memberDefs init.scope false
                               ss = if hasStaticMember then memberDefs init.scope true else init.scope.defs
                           in { scope: init.scope, outerTyped: init.outerTyped, sInst: si, sStat: ss }
                   in if not useFork then
                        let pass1 = map (case _ of
                              Left entry -> entry
                              Right f -> f resolved.scope resolved.sInst resolved.sStat) classified
                        in finishWithPass1 fieldsUsed false (Just resolved.scope) resolved.sInst resolved.sStat typed1 resolved.outerTyped pass1
                      else
                        let forkPairs = A.zipWith (\m c -> case c of
                              Right f -> Just { w: methodWeight m, f: \_ -> f resolved.scope resolved.sInst resolved.sStat }
                              Left _ -> Nothing) typed1.members classified
                            forkItems = A.mapMaybe identity forkPairs
                            totalForkWeight = foldl (\acc it -> acc + it.w) 0 forkItems
                            forkThunks = map _.f forkItems
                            mergeBack results = (foldl step { idx: 0, out: [] } classified).out
                              where
                              step acc = case _ of
                                Left entry -> acc { out = A.snoc acc.out entry }
                                Right f -> case A.index results acc.idx of
                                  Just entry -> { idx: acc.idx + 1, out: A.snoc acc.out entry }
                                  Nothing -> { idx: acc.idx + 1, out: A.snoc acc.out (f resolved.scope resolved.sInst resolved.sStat) }
                        in if A.length forkThunks >= 2 && totalForkWeight >= 8 then
                             CheckFork forkThunks (\results -> finishWithPass1 fieldsUsed false (Just resolved.scope) resolved.sInst resolved.sStat typed1 resolved.outerTyped (mergeBack results))
                           else
                             let pass1 = map (case _ of
                                   Left entry -> entry
                                   Right f -> f resolved.scope resolved.sInst resolved.sStat) classified
                             in finishWithPass1 fieldsUsed false (Just resolved.scope) resolved.sInst resolved.sStat typed1 resolved.outerTyped pass1
        in if A.null getterPass0 then
             case mbInit of
               Nothing ->
                 let classified = map (classifyMethod env instDefs0 statDefs0 typed) typed.members
                 in runPass1 fields Nothing instDefs0 statDefs0 typed Nothing classified
               Just init ->
                 let sInstDefs = memberDefs init.scope false
                     sStatDefs = if hasStaticMember then memberDefs init.scope true else init.scope.defs
                     classified = map (classifyMethod init.scope sInstDefs sStatDefs typed) typed.members
                 in runPass1 fields (Just init.scope) sInstDefs sStatDefs typed init.outerTyped classified
           else
             let buildScope baseTyped =
                   let outerT = if reuseOuterTyped then Just (defineClassWithBase classBase outerEnv baseTyped true) else Nothing
                       defined = case outerT of
                         Just baseC -> if A.null cls.params then baseC else (captureParameters baseC cls.params).env
                         Nothing -> defineClass captured baseTyped true
                       sc = case expression of
                         Just { binding: Just var }
                           | var.name /= cls.name, Just classVal <- findValue cls.name defined ->
                             bind defined var.at var.storage var.name classVal.ty false
                         _ -> defined
                   in { outerTyped: outerT, scope: sc }
                 t1 = cls { members = map _.item getterPass0 }
                 b1 = buildScope t1
                 done1 = foldl (\s m -> if isTier1 m then Set.insert m.at s else s) Set.empty typed.members
                 after1 = { typed: t1, outerTyped: b1.outerTyped, scope: b1.scope, entries: getterPass0, done: done1 }
                 -- Run topological waves (up to 4 hops) for chained unannotated
                 -- methods/getters so each wave sees previously inferred return types.
                 runWaves remaining state =
                   if remaining <= 0 || A.null state.entries then state
                   else
                     let pendingPool = foldl (\s m ->
                           if unannotatedMethod m && not (Set.member m.at state.done) then Set.insert m.name s else s) Set.empty state.typed.members
                         ready m = unannotatedMethod m && not (Set.member m.at state.done) && not (callsOtherUnannotatedIn pendingPool m)
                     in let readySet = foldl (\s m -> if ready m then Set.insert m.at s else s) Set.empty state.typed.members
                        in if Set.isEmpty readySet then state
                           else
                             let sInst = memberDefs state.scope false
                                 sStat = if hasStaticMember then memberDefs state.scope true else state.scope.defs
                                 runOne m g =
                                   if Set.member m.at readySet then methodInWith (if m.isStatic then sStat else sInst) state.scope state.typed m
                                   else g
                                 nextEntries = A.zipWith runOne state.typed.members state.entries
                                 nextDone = Set.union state.done readySet
                                 tNext = cls { members = map _.item nextEntries }
                                 bNext = buildScope tNext
                             in runWaves (remaining - 1) { typed: tNext, outerTyped: bNext.outerTyped, scope: bNext.scope, entries: nextEntries, done: nextDone }
                 afterWaves = if not hasTier1b || A.null after1.entries then after1 else runWaves 4 after1
                 -- Re-infer any unannotated fields that previously emitted TS7008
                 -- because their initializer or constructor write called an
                 -- unannotated method whose return type is now resolved.
                 repaired =
                   if not hasField7008 || A.null afterWaves.entries then
                     { pre: afterWaves, fieldsUsed: fields }
                   else
                     let repairedEntry = Just { decl: afterWaves.typed, ctx: defineClassWithBase classBase env afterWaves.typed true }
                         repairOne fItem gEntry =
                           if fieldNeedsRepair fItem then
                             let rawM = fromMaybe fItem.item (A.find (\m -> m.at == fItem.item.at) cls.members)
                                 re = field repairedEntry rawM
                             in { f: re, g: gEntry { item = re.item } }
                           else { f: fItem, g: gEntry }
                         pairs = A.zipWith repairOne fields afterWaves.entries
                         fields' = map _.f pairs
                         entries' = map _.g pairs
                         tRep = cls { members = map _.item entries' }
                         bRep = buildScope tRep
                     in { pre: { typed: tRep, outerTyped: bRep.outerTyped, scope: bRep.scope, entries: entries', done: afterWaves.done }
                        , fieldsUsed: fields' }
                 finalPre = repaired.pre
                 fieldsUsed = repaired.fieldsUsed
                 getterPass = finalPre.entries
                 typed1 = finalPre.typed
                 outerTyped1 = finalPre.outerTyped
                 scope1 = finalPre.scope
                 sInstDefs = memberDefs scope1 false
                 sStatDefs = if hasStaticMember then memberDefs scope1 true else scope1.defs
                 isPreDone m = Set.member m.at finalPre.done
                 classified = A.zipWith (\m g ->
                   if isPreDone m then
                     if not (A.null g.pending) then
                       let w = methodWeight m
                           runMethod fd = (methodInWith (if m.isStatic then fd.sStatDefs else fd.sInstDefs) fd.sEnv typed1 m).errors
                       in Left (g { pending = [{ weight: w, run: runMethod }] })
                     else Left g
                   else classifyMethod scope1 sInstDefs sStatDefs typed1 m) typed1.members getterPass
             in runPass1 fieldsUsed (Just scope1) sInstDefs sStatDefs typed1 outerTyped1 classified
  in if not runTier1 then
       runAfterGetters (if canDeferOuterTyped then Nothing else Just (mkInitialScope unit)) []
     else
       let init = mkInitialScope unit
           tScope = init.scope
           tInst = memberDefs tScope false
           tStat = if hasStaticMember then memberDefs tScope true else tScope.defs
           tier1Run m =
             let mDefs = if m.isStatic then tStat else tInst
             in if isInferOnlyMethod tScope m then
                  let checked = methodInWith mDefs (tScope { cold = tScope.cold { inferOnly = true, suppressSuggestions = true } }) typed m
                  in if hasInferTy checked.item.ty then methodInWith mDefs tScope typed m
                     else { item: checked.item, errors: [], pending: [{ weight: 1, run: \_ -> [] }] }
                else methodInWith mDefs tScope typed m
       in if not useFork then
            runAfterGetters (Just init) (map (\m -> if isTier1 m then tier1Run m else { item: m, errors: [], pending: [] }) typed.members)
          else
            let tier1Classified = map (\m -> if isTier1 m then Right (\_ -> tier1Run m) else Left { item: m, errors: [], pending: [] }) typed.members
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
            in if A.length tier1Thunks >= 2 && tier1Weight >= 8 then
                 CheckFork tier1Thunks (\results -> runAfterGetters (Just init) (mergeGetters results))
               else
                 runAfterGetters (Just init) (map (\m -> if isTier1 m then tier1Run m else { item: m, errors: [], pending: [] }) typed.members)

-- Only the immediate superclass supplies inherited obligations. A subclass
-- may implement some now and pass the rest to a further subclass if abstract.
inheritedErrors :: Boolean -> Definitions -> ClassDecl -> Type -> Maybe (Array Field) -> Maybe (Array Field) -> Array Diagnostic
inheritedErrors expression defs cls base instFields statFields =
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
      instOverrideIdx = map (\fs -> if A.length fs >= 16 then Just (Names.fromKeys (A.mapMaybe (\f -> if isNamed f && not (privateField f) then Just f.name else Nothing) fs)) else Nothing) instFields
      statOverrideIdx = map (\fs -> if A.length fs >= 16 then Just (Names.fromKeys (A.mapMaybe (\f -> if isNamed f && not (privateField f) then Just f.name else Nothing) fs)) else Nothing) statFields
      hasOverrideTarget mbIdx fields m = case m.computed of
        TQuery _ _ _ ->
          let target = resolve defs m.computed
          in A.any (\f -> case f.kind of
               ComputedKey _ key -> sameType target (resolve defs key)
               _ -> case target of
                 TLiteral raw _ -> isNamed f && f.name == unquote raw
                 _ -> false) fields
        _ -> case mbIdx of
          Just idx -> Names.member m.name idx
          Nothing -> not (isNothing (fieldNamed m.name fields))
      checkOverride m
        | not m.override = Nothing
        | inferred cls.parent = Just (diagnostic (position m) 4112 ("This member cannot have an 'override' modifier because its containing class '" <> cls.name <> "' does not extend another class."))
        | not (inferred m.indexKey) = Nothing
        | Just fields <- if m.isStatic then statFields else instFields
        , mbIdx <- if m.isStatic then fromMaybe Nothing statOverrideIdx else fromMaybe Nothing instOverrideIdx
        , not (hasOverrideTarget mbIdx fields m)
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
overrideErrors :: Boolean -> Definitions -> ClassDecl -> Array Field -> Set.Set Int -> Array Diagnostic
overrideErrors useDefineForClassFields defs cls inherited pending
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
  inheritedLookup =
    if A.length inherited < 16 then \nm -> fieldNamed nm inherited
    else
      let pairs = A.mapMaybe (\f -> if isNamed f && not (privateField f) then Just (Tuple f.name f) else Nothing) inherited
          idx = Names.fromPairs (A.reverse pairs)
      in \nm -> Names.lookup nm idx
  -- Paired accessors override one symbol. Report the first declaration.
  secondHalf m = (m.accessor == "get" || m.accessor == "set") &&
    A.any (\other -> other.at < m.at && not other.isStatic && other.name == m.name &&
      other.access /= "private-id" && other.accessor == (if m.accessor == "get" then "set" else "get")) cls.members
  check m
    | m.isStatic || m.access == "private" || m.access == "private-id" || not (inferred m.indexKey) || Shape.isConstructor m = Nothing
    | secondHalf m = Nothing
    | otherwise = case inheritedLookup m.name of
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
              | useDefineForClassFields && not info.method && not info.accessor && not m.method && not cls.ambient && not m.abstract && not m.declared &&
                m.parameter < 0 && unassigned unit, Missing _ <- m.value ->
                issue 2612 ("Property '" <> m.name <> "' will overwrite the base property in '" <> parent unit <>
                  "'. If this is intentional, add an initializer. Otherwise, add a 'declare' modifier or remove the redundant declaration.")
            MethodKey | accessor -> kind 2423 "function" "accessor"
            _ -> Nothing
        _ -> Nothing

contract :: Context -> ClassDecl -> Array Field -> Boolean -> Type -> Array Diagnostic
contract env cls inherited atBase target =
  let defs = env.defs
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
        Nothing -> if atBase && sameTypeRef target cls.parent then inherited else fromMaybe [] (fieldsOf defs target)
      overloadedRequired =
        if atBase && A.null cls.members then Set.empty
        else
          let go acc f
                | isNamed f, TFunction _ _ _ <- f.ty =
                    if Set.member f.name acc.seen then acc { dup = Set.insert f.name acc.dup }
                    else acc { seen = Set.insert f.name acc.seen }
                | otherwise = acc
          in (foldl go { seen: Set.empty, dup: Set.empty } requiredFields).dup
      providedByName =
        if atBase || A.length providedFields < 16 || A.length requiredFields < 4 then Map.empty
        else foldl (\acc f -> if isNamed f then Map.insertWith (<>) f.name [f] acc else acc) Map.empty providedFields
      instanceMember m = not m.isStatic && m.access /= "private-id"
      getterNames = foldl (\s o -> if instanceMember o && o.accessor == "get" then Set.insert o.name s else s) Set.empty cls.members
      namedMember m = instanceMember m && inferred m.indexKey
        && not (m.accessor == "set" && Set.member m.name getterNames)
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
        ComputedMethod key -> A.find (\m -> instanceMember m &&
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
        let isOverloaded =
              (Shape.signatureOnly member &&
                A.any (\m -> m.at /= member.at && Shape.sameMethod m member && Shape.signatureOnly m) cls.members)
              || (isNamed expected && case expected.ty of
                    TFunction _ _ _ -> Set.member expected.name overloadedRequired
                    _ -> false)
            accepts ty = sameTypeRef ty expected.ty
              || assignableMember defs ty expected
              || (isOverloaded && assignableMember defs (eraseSignature ty) (expected { ty = eraseSignature expected.ty }))
              || case ty, expected.ty, expected.kind of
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
            case expected.kind of
              IndexKey _ key | sameType (resolve defs key) TString && isAny (resolve defs expected.ty) -> acc
              _ ->
                let isOverloadedTarget = isNamed expected && case expected.ty of
                      TFunction _ _ _ -> Set.member expected.name overloadedRequired
                      _ -> false
                    acceptsInherited ty = sameTypeRef ty expected.ty
                      || assignableMember defs ty expected
                      || (isOverloadedTarget && assignableMember defs (eraseSignature ty) (expected { ty = eraseSignature expected.ty }))
                    candidates =
                      if isNamed expected && not (Map.isEmpty providedByName) then
                        fromMaybe [] (Map.lookup expected.name providedByName)
                      else providedFields
                    directOk = A.any (\f -> sameField expected f && not f.optional && visible f expected && acceptsInherited f.ty) candidates
                    mergedOk = isNamed expected && case readField expected.name candidates of
                      Just f -> not f.optional && not (sameField expected f) && visible f expected && acceptsInherited f.ty
                      Nothing -> false
                in if directOk || mergedOk then acc else acc { missing = true }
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
            Nothing | TNamed _ key _ <- target, Just binding <- findValue key env
              , binding.storage == "import", TObject fs <- binding.ty, A.any isClassKey fs ->
                [classError (describeType target)]
            Nothing -> [diagnostic cls.at 2420 ("Class '" <> cls.name <> "' incorrectly implements interface '" <> describeType target <> "'.")]
        else []
      weak = if not atBase && A.null missing && A.null issues.errors && isWeakTarget resolved then
          case resolved of
            TObject ys | disjointWeak (TObject (Shape.members cls false inherited)) ys ->
              [diagnostic cls.at 2559 ("Type '" <> cls.name <> "' has no properties in common with type '" <> describeType target <> "'.")]
            _ -> []
        else []
      invalid = if atBase then [] else implementsErrors env target
  in if A.null invalid then missing <> weak <> issues.errors else invalid

data UpfRem = UpfSmall (Array String) | UpfLarge (Set.Set String)
type UpfState = { remaining :: UpfRem, dyn :: Boolean }

upfDone :: UpfState -> Boolean
upfDone acc = acc.dyn || case acc.remaining of
  UpfSmall xs -> A.null xs
  UpfLarge s -> Set.isEmpty s

upfMember :: String -> UpfRem -> Boolean
upfMember nm = case _ of
  UpfSmall xs -> go 0
    where
    n = A.length xs
    go i
      | i >= n = false
      | otherwise = case A.index xs i of
          Just x -> x == nm || go (i + 1)
          Nothing -> false
  UpfLarge s -> Set.member nm s

upfMarkRead :: String -> UpfState -> UpfState
upfMarkRead nm acc = case acc.remaining of
  UpfSmall xs ->
    let n = A.length xs
        find i
          | i >= n = -1
          | otherwise = case A.index xs i of
              Just x | x == nm -> i
              _ -> find (i + 1)
        idx = find 0
    in if idx < 0 then acc
       else acc { remaining = UpfSmall (fromMaybe xs (A.deleteAt idx xs)) }
  UpfLarge s ->
    if Set.member nm s then acc { remaining = UpfLarge (Set.delete nm s) } else acc

upfFoldWhile :: forall a. (UpfState -> a -> UpfState) -> UpfState -> Array a -> UpfState
upfFoldWhile f init xs = go 0 init
  where
  n = A.length xs
  go i acc
    | i >= n || upfDone acc = acc
    | otherwise = case A.index xs i of
        Just x -> go (i + 1) (f acc x)
        Nothing -> acc

upfIsThisOrClass :: String -> Expr -> Boolean
upfIsThisOrClass clsName = case _ of
  Identifier _ nm -> nm == "this" || (clsName /= "" && nm == clsName)
  Optional inner -> upfIsThisOrClass clsName inner
  Chain _ _ inner -> upfIsThisOrClass clsName inner
  Cast _ inner _ -> upfIsThisOrClass clsName inner
  Satisfies _ inner _ -> upfIsThisOrClass clsName inner
  _ -> false

upfWalkDecs :: Boolean -> String -> UpfState -> Array Decorator -> UpfState
upfWalkDecs hasPriv clsName acc ds
  | A.null ds || upfDone acc = acc
  | otherwise = go 0 acc
    where
    n = A.length ds
    go i a
      | i >= n || upfDone a = a
      | otherwise = case A.index ds i of
          Just d -> go (i + 1) (upfWalkTypeArgs hasPriv clsName (upfWalkExpr hasPriv clsName a d.value) d.typeArgs)
          Nothing -> a

upfWalkTypeParams :: Boolean -> String -> UpfState -> Array TypeParam -> UpfState
upfWalkTypeParams hasPriv clsName acc tps
  | A.null tps || upfDone acc = acc
  | otherwise = go 0 acc
    where
    n = A.length tps
    go i a
      | i >= n || upfDone a = a
      | otherwise = case A.index tps i of
          Just tp -> go (i + 1) (upfWalkType hasPriv clsName (upfWalkType hasPriv clsName a tp.constraint) tp.defaultType)
          Nothing -> a

upfWalkParams :: Boolean -> String -> UpfState -> Array Param -> UpfState
upfWalkParams hasPriv clsName acc ps
  | A.null ps || upfDone acc = acc
  | otherwise = go 0 acc
    where
    n = A.length ps
    go i a
      | i >= n || upfDone a = a
      | otherwise = case A.index ps i of
          Just p ->
            let a1 = upfWalkType hasPriv clsName a p.ty
                a2 = case p.pattern of
                  Just pat -> upfWalkPattern hasPriv clsName a1 pat
                  Nothing -> a1
            in go (i + 1) a2
          Nothing -> a

upfWalkTypeArgs :: Boolean -> String -> UpfState -> Array TypeArg -> UpfState
upfWalkTypeArgs hasPriv clsName acc tas
  | A.null tas || upfDone acc = acc
  | otherwise = go 0 acc
    where
    n = A.length tas
    go i a
      | i >= n || upfDone a = a
      | otherwise = case A.index tas i of
          Just ta -> go (i + 1) (upfWalkType hasPriv clsName a ta.ty)
          Nothing -> a

upfWalkTypes :: Boolean -> String -> UpfState -> Array Type -> UpfState
upfWalkTypes hasPriv clsName acc ts
  | A.null ts || upfDone acc = acc
  | otherwise = go 0 acc
    where
    n = A.length ts
    go i a
      | i >= n || upfDone a = a
      | otherwise = case A.index ts i of
          Just ty -> go (i + 1) (upfWalkType hasPriv clsName a ty)
          Nothing -> a

upfWalkExprs :: Boolean -> String -> UpfState -> Array Expr -> UpfState
upfWalkExprs hasPriv clsName acc xs
  | A.null xs || upfDone acc = acc
  | otherwise = go 0 acc
    where
    n = A.length xs
    go i a
      | i >= n || upfDone a = a
      | otherwise = case A.index xs i of
          Just x -> go (i + 1) (upfWalkExpr hasPriv clsName a x)
          Nothing -> a

upfWalkClass :: Boolean -> String -> UpfState -> ClassDecl -> UpfState
upfWalkClass hasPriv clsName acc c
  | upfDone acc = acc
  | otherwise =
      let a1 = upfWalkTypeParams hasPriv clsName (upfWalkDecs hasPriv clsName acc c.decorators) c.params
          a2 = upfWalkTypes hasPriv clsName (upfWalkType hasPriv clsName (maybe a1 (upfWalkExpr hasPriv clsName a1) c.baseExpression) c.parent) c.implements
          a3 = goStatic 0 a2
            where
            ns = A.length c.staticBlocks
            goStatic i a
              | i >= ns || upfDone a = a
              | otherwise = case A.index c.staticBlocks i of
                  Just sb -> goStatic (i + 1) (upfWalkStmts hasPriv clsName a sb.body)
                  Nothing -> a
          nm = A.length c.members
          goMember i a
            | i >= nm || upfDone a = a
            | otherwise = case A.index c.members i of
                Just m ->
                  let b1 = upfWalkDecs hasPriv clsName a m.decorators
                      b2 = goPDec 0 b1
                        where
                        npd = A.length m.paramDecorators
                        goPDec j x
                          | j >= npd || upfDone x = x
                          | otherwise = case A.index m.paramDecorators j of
                              Just pd -> goPDec (j + 1) (upfWalkDecs hasPriv clsName x pd.decorators)
                              Nothing -> x
                      b3 = upfWalkType hasPriv clsName (upfWalkType hasPriv clsName (upfWalkType hasPriv clsName b2 m.indexKey) m.computed) m.ty
                      b4 = maybe b3 (upfWalkExpr hasPriv clsName b3) m.keyExpr
                  in goMember (i + 1) (upfWalkExpr hasPriv clsName b4 m.value)
                Nothing -> a
      in goMember 0 a3

upfWalkStmts :: Boolean -> String -> UpfState -> Array Stmt -> UpfState
upfWalkStmts hasPriv clsName acc ss
  | A.null ss || upfDone acc = acc
  | otherwise = go 0 acc
    where
    n = A.length ss
    go i a
      | i >= n || upfDone a = a
      | otherwise = case A.index ss i of
          Just s -> go (i + 1) (upfWalkStmt hasPriv clsName a s)
          Nothing -> a

upfWalkStmt :: Boolean -> String -> UpfState -> Stmt -> UpfState
upfWalkStmt hasPriv clsName acc s
  | upfDone acc = acc
  | otherwise = case s of
      Var _ _ _ ty val -> upfWalkExpr hasPriv clsName (upfWalkType hasPriv clsName acc ty) val
      Destructure _ pat ty val -> upfWalkExpr hasPriv clsName (upfWalkType hasPriv clsName (upfWalkPattern hasPriv clsName acc pat) ty) val
      Class c -> upfWalkClass hasPriv clsName acc c
      Function _ _ tps ps ret _ body -> upfWalkStmts hasPriv clsName (upfWalkType hasPriv clsName (upfWalkParams hasPriv clsName (upfWalkTypeParams hasPriv clsName acc tps) ps) ret) body
      ImportAlias _ -> acc
      Alias _ _ tps arg _ -> upfWalkType hasPriv clsName (upfWalkTypeParams hasPriv clsName acc tps) arg.ty
      Return _ e -> upfWalkExpr hasPriv clsName acc e
      Expression (Binary _ _ "=" (Member _ recv _) rhs) -> upfWalkExpr hasPriv clsName (upfWalkExpr hasPriv clsName acc recv) rhs
      Expression (Binary _ _ "=" (Index _ recv (Literal _ _ TString)) rhs) -> upfWalkExpr hasPriv clsName (upfWalkExpr hasPriv clsName acc recv) rhs
      Expression (Binary _ _ "=" lhs rhs) -> upfWalkExpr hasPriv clsName (upfWalkPattern hasPriv clsName acc lhs) rhs
      Expression e -> upfWalkExpr hasPriv clsName acc e
      Block ss -> upfWalkStmts hasPriv clsName acc ss
      If c y n -> upfWalkStmts hasPriv clsName (upfWalkStmts hasPriv clsName (upfWalkExpr hasPriv clsName acc c.expr) y) n
      Loop init c step body -> upfWalkStmts hasPriv clsName (upfWalkExpr hasPriv clsName (upfWalkExpr hasPriv clsName (upfWalkStmts hasPriv clsName acc init) c.expr) step) body
      ForEach _ _ _ target decls col body -> upfWalkStmts hasPriv clsName (upfWalkExpr hasPriv clsName (upfWalkStmts hasPriv clsName (upfWalkPattern hasPriv clsName acc target) decls) col) body
      Switch e cs -> go 0 (upfWalkExpr hasPriv clsName acc e)
        where
        n = A.length cs
        go i a
          | i >= n || upfDone a = a
          | otherwise = case A.index cs i of
              Just cl -> go (i + 1) (upfWalkStmts hasPriv clsName (upfWalkExpr hasPriv clsName a cl.test) cl.body)
              Nothing -> a
      Try b mc f ->
        let a1 = upfWalkStmts hasPriv clsName acc b
            a2 = maybe a1 (\c -> upfWalkStmts hasPriv clsName (upfWalkExpr hasPriv clsName (upfWalkType hasPriv clsName a1 c.ty) c.init) c.body) mc
        in upfWalkStmts hasPriv clsName a2 f
      Throw e -> upfWalkExpr hasPriv clsName acc e
      Labelled _ _ s1 -> upfWalkStmt hasPriv clsName acc s1
      Jump _ _ _ -> acc

upfWalkPattern :: Boolean -> String -> UpfState -> Expr -> UpfState
upfWalkPattern hasPriv clsName acc e
  | upfDone acc = acc
  | otherwise = case e of
      ObjectLit _ ps -> go 0 acc
        where
        n = A.length ps
        go i a
          | i >= n || upfDone a = a
          | otherwise = case A.index ps i of
              Just p -> case p.value of
                Spread _ _ -> go (i + 1) (upfWalkExpr hasPriv clsName (a { dyn = true }) p.value)
                _ ->
                  let a0 = if p.name /= "" then upfMarkRead p.name a else a
                  in go (i + 1) (upfWalkPattern hasPriv clsName (maybe a0 (upfWalkExpr hasPriv clsName a0) p.keyExpr) p.value)
              Nothing -> a
      ArrayLit _ xs -> go 0 acc
        where
        n = A.length xs
        go i a
          | i >= n || upfDone a = a
          | otherwise = case A.index xs i of
              Just x -> go (i + 1) (upfWalkPattern hasPriv clsName a x)
              Nothing -> a
      Binary _ _ "=" lhs rhs -> upfWalkExpr hasPriv clsName (upfWalkPattern hasPriv clsName acc lhs) rhs
      Spread _ inner -> upfWalkPattern hasPriv clsName acc inner
      other -> upfWalkExpr hasPriv clsName acc other

upfWalkExpr :: Boolean -> String -> UpfState -> Expr -> UpfState
upfWalkExpr hasPriv clsName acc e
  | upfDone acc = acc
  | otherwise = case e of
      Missing _ -> acc
      Literal _ _ _ -> acc
      Identifier _ nm -> if hasPriv && CU.take 1 nm == "#" then upfMarkRead nm acc else acc
      Template _ t -> upfWalkExprs hasPriv clsName acc t.values
      ObjectLit _ ps -> go 0 acc
        where
        n = A.length ps
        go i a
          | i >= n || upfDone a = a
          | otherwise = case A.index ps i of
              Just p -> go (i + 1) (upfWalkExpr hasPriv clsName (maybe a (upfWalkExpr hasPriv clsName a) p.keyExpr) p.value)
              Nothing -> a
      Spread _ inner ->
        let a1 = upfWalkExpr hasPriv clsName acc inner
        in if upfIsThisOrClass clsName inner then a1 { dyn = true } else a1
      ArrayLit _ xs -> upfWalkExprs hasPriv clsName acc xs
      Optional inner -> upfWalkExpr hasPriv clsName acc inner
      Chain _ _ inner -> upfWalkExpr hasPriv clsName acc inner
      Member _ recv prop -> upfMarkRead prop (upfWalkExpr hasPriv clsName acc recv)
      Index _ recv key ->
        let a1 = upfWalkExpr hasPriv clsName (upfWalkExpr hasPriv clsName acc recv) key
        in if upfDone a1 then a1 else case key of
          Literal _ raw TString -> upfMarkRead (unquote raw) a1
          Literal _ _ TNumber -> a1
          _ -> if upfIsThisOrClass clsName recv then a1 { dyn = true } else a1
      ClassExpr _ c -> upfWalkClass hasPriv clsName acc c
      New _ fn targs args -> upfWalkExprs hasPriv clsName (upfWalkTypeArgs hasPriv clsName (upfWalkExpr hasPriv clsName acc fn) targs) args
      Call _ fn targs args -> upfWalkExprs hasPriv clsName (upfWalkTypeArgs hasPriv clsName (upfWalkExpr hasPriv clsName acc fn) targs) args
      Unary _ _ inner -> upfWalkExpr hasPriv clsName acc inner
      Binary _ _ "=" lhs rhs -> upfWalkExpr hasPriv clsName (upfWalkPattern hasPriv clsName acc lhs) rhs
      Binary _ _ _ l r -> upfWalkExpr hasPriv clsName (upfWalkExpr hasPriv clsName acc l) r
      Conditional _ c y n -> upfWalkExpr hasPriv clsName (upfWalkExpr hasPriv clsName (upfWalkExpr hasPriv clsName acc c) y) n
      Arrow _ tps ps ret _ body -> upfWalkStmts hasPriv clsName (upfWalkType hasPriv clsName (upfWalkParams hasPriv clsName (upfWalkTypeParams hasPriv clsName acc tps) ps) ret) body
      Cast _ inner t -> upfWalkType hasPriv clsName (upfWalkExpr hasPriv clsName acc inner) t
      Satisfies _ inner t -> upfWalkType hasPriv clsName (upfWalkExpr hasPriv clsName acc inner) t
      Instantiation _ inner targs -> upfWalkTypeArgs hasPriv clsName (upfWalkExpr hasPriv clsName acc inner) targs
      _ -> acc

upfAddStrKeys :: UpfState -> Type -> UpfState
upfAddStrKeys a t
  | upfDone a = a
  | otherwise = case t of
      TLiteral raw TString -> upfMarkRead (unquote raw) a
      TUnion ts -> go 0 a
        where
        n = A.length ts
        go i acc
          | i >= n || upfDone acc = acc
          | otherwise = case A.index ts i of
              Just x -> go (i + 1) (upfAddStrKeys acc x)
              Nothing -> acc
      _ -> a

upfWalkType :: Boolean -> String -> UpfState -> Type -> UpfState
upfWalkType hasPriv clsName acc t
  | upfDone acc = acc
  | otherwise = case t of
      TInfer -> acc
      TString -> acc
      TNumber -> acc
      TBoolean -> acc
      TVoid -> acc
      TUndefined -> acc
      TNull -> acc
      TAny -> acc
      TUnknown -> acc
      TNever -> acc
      TSymbol -> acc
      TBigInt -> acc
      TLiteral _ _ -> acc
      TUnique _ _ -> acc
      TEnumMember _ _ _ _ -> acc
      TNonPrimitive -> acc
      TNonNullUnknown -> acc
      TTupleOverflow -> acc
      TNamed _ _ [] -> acc
      TNamed _ _ args -> upfWalkTypeArgs hasPriv clsName acc args
      TQuery _ _ parts -> go 0 acc
        where
        n = A.length parts
        go i a
          | i >= n || upfDone a = a
          | otherwise = case A.index parts i of
              Just part -> go (i + 1) (upfMarkRead part a)
              Nothing -> a
      TIndexed _ owner key -> upfAddStrKeys (upfWalkType hasPriv clsName (upfWalkType hasPriv clsName acc owner) key) key
      TArray inner -> upfWalkType hasPriv clsName acc inner
      TReadonlyArray inner -> upfWalkType hasPriv clsName acc inner
      TTuple _ ts -> upfWalkTypes hasPriv clsName acc ts
      TSlot _ _ _ _ inner -> upfWalkType hasPriv clsName acc inner
      TInstantiation inner args -> upfWalkTypeArgs hasPriv clsName (upfWalkType hasPriv clsName acc inner) args
      TKeyOf inner -> upfWalkType hasPriv clsName acc inner
      TConditional _ a b c d -> upfWalkType hasPriv clsName (upfWalkType hasPriv clsName (upfWalkType hasPriv clsName (upfWalkType hasPriv clsName acc a) b) c) d
      TInference _ _ inner -> upfWalkType hasPriv clsName acc inner
      TMapped m -> upfWalkType hasPriv clsName (upfWalkType hasPriv clsName (upfWalkType hasPriv clsName acc m.keys) m.rename) m.value
      TUnion ts -> upfWalkTypes hasPriv clsName acc ts
      TIntersection ts -> upfWalkTypes hasPriv clsName acc ts
      TObject fs -> go 0 acc
        where
        n = A.length fs
        go i a
          | i >= n || upfDone a = a
          | otherwise = case A.index fs i of
              Just f ->
                let a1 = upfWalkType hasPriv clsName a f.ty
                    a2 = if upfDone a1 then a1 else case f.kind of
                      ComputedKey _ k -> upfWalkType hasPriv clsName a1 k
                      ComputedMethod k -> upfWalkType hasPriv clsName a1 k
                      IndexKey _ k -> upfWalkType hasPriv clsName a1 k
                      AccessorKey ak -> upfWalkType hasPriv clsName (upfWalkType hasPriv clsName a1 ak.key) ak.write
                      ClassProperty _ _ info -> upfWalkType hasPriv clsName a1 info.write
                      _ -> a1
                in go (i + 1) a2
              Nothing -> a
      TPredicate _ _ _ _ inner -> upfWalkType hasPriv clsName acc inner
      TFunction tps ps ret -> upfWalkType hasPriv clsName (upfWalkParams hasPriv clsName (upfWalkTypeParams hasPriv clsName acc tps) ps) ret
      TTemplate _ ps -> go 0 acc
        where
        n = A.length ps
        go i a
          | i >= n || upfDone a = a
          | otherwise = case A.index ps i of
              Just p -> go (i + 1) (upfWalkType hasPriv clsName a p.ty)
              Nothing -> a

unusedPrivateFieldErrors :: Boolean -> ClassDecl -> Array Diagnostic
unusedPrivateFieldErrors noUnusedLocals cls
  | not noUnusedLocals || cls.ambient = []
  | otherwise =
      let isCandidate m =
            (m.access == "private" || m.access == "private-id")
              && not m.declared && not m.abstract && not m.method && not m.constructor
              && m.accessor == "" && m.parameter < 0 && A.null m.decorators
              && inferred m.indexKey && inferred m.computed && isNothing m.keyExpr
              && not m.literalName && m.name /= ""
          dedup acc m =
            let key = m.name <> "#" <> (if m.isStatic then "s" else "i") <> "#" <> (if m.access == "private-id" then "h" else "p")
            in if Set.member key acc.seen then acc
               else { seen: Set.insert key acc.seen, list: A.snoc acc.list m }
          candidates = (foldl dedup { seen: Set.empty, list: [] } (A.filter isCandidate cls.members)).list
      in if A.null candidates then []
         else
           let uniqueNames = A.nub (map _.name candidates)
               hasPriv = A.any (\m -> m.access == "private-id") candidates
               initRem = if A.length uniqueNames <= 16 then UpfSmall uniqueNames else UpfLarge (Set.fromFoldable uniqueNames)
               info = upfWalkClass hasPriv cls.name { remaining: initRem, dyn: false } cls
           in if upfDone info then []
              else A.mapMaybe (\m ->
                if upfMember m.name info.remaining
                then Just (diagnostic m.at 6133 ("'" <> m.name <> "' is declared but its value is never read."))
                else Nothing) candidates
