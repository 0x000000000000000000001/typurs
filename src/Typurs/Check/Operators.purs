module Typurs.Check.Operators (readReceiver, binary, unary, includesBigInt, unused, enumIndex, member, memberFor, privateWrite, index, comparable, reaches, part) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
import Data.Set as Set
import Typurs.Parser.Enum (decimal, parseNumber)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Traversable (traverse)
import Data.String.CodeUnits as CU
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.Check.PropertySuggestion as Suggest
import Typurs.Check.ClassShape (abstractNames, receiverSite)
import Typurs.Check.Relation (assignable, fieldsOf, fieldsOfMember)
import Typurs.Check.Structural as Structural
import Typurs.Check.Scope (findValue, Context, Typed, classInstance, derivedClass, invalid, isEnum, namespaceClass, ok)
import Typurs.Check.Validation (constraintSource)
import Typurs.Check.Types
import Typurs.Check.TypeModel (reuseDefRelation)
import Typurs.Memo (sameTypeRef)
import Typurs.Syntax (FieldKind(..), Expr(..), Type(..))

-- A generic constraint can contain bigint even when the operand
-- itself is a named type. Follow unions and intersections without
-- expanding a recursive alias twice along the same path.
includesBigInt :: Definitions -> Type -> Boolean
includesBigInt defs = visit []
  where
  visit path t = case t of
    TBigInt -> true
    TLiteral _ TBigInt -> true
    TUnion ts -> A.any (visit path) ts
    TIntersection ts -> A.any (visit path) ts
    TNamed _ name _ | not (A.elem name path), A.length path < 64 ->
      visit (A.cons name path) (apparent defs t)
    _ -> false

unary :: Definitions -> String -> Type -> Type
unary defs op operand = case op of
  "nonNull" ->
    let present d t
          | d >= 8 = t
          | otherwise = case resolve defs t of
              TNull -> TNever
              TUndefined -> TNever
              TVoid -> TNever
              TUnknown -> TNonNullUnknown
              TUnion inner ->
                let next = union (map (present (d + 1)) inner)
                in if sameType next (TUnion inner) then t else next
              TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs -> TIntersection [t, TObject []]
              TIndexed _ _ _ -> TIntersection [t, TObject []]
              TConditional _ _ _ _ _ -> TIntersection [t, TObject []]
              _ -> t
    in present 0 operand
  "!" -> case resolve defs operand of
    TNever -> TBoolean
    _ | not (reaches defs "&&" operand) -> TLiteral "true" TBoolean
      | not (reaches defs "||" operand) -> TLiteral "false" TBoolean
    _ -> TBoolean
  "typeof" -> TUnion (map (\s -> TLiteral (show s) TString)
    ["bigint", "boolean", "function", "number", "object", "string", "symbol", "undefined"])
  "void" -> TUndefined
  "delete" -> TBoolean
  "+" -> TNumber
  _ | includesBigInt defs operand ->
    if assignable defs operand TBigInt then TBigInt else TUnion [TNumber, TBigInt]
  _ -> TNumber

-- A discarded comma operand may be intentional when it performs a
-- write, calls a function or reads a getter. Unary coercions and typeof
-- discard their result even when the operand itself was a call.
unused :: Expr -> Boolean
unused = case _ of
  Identifier _ name -> name /= "this" && name /= "super"
  Literal _ _ _ -> true
  Template _ _ -> true
  Arrow _ _ _ _ _ _ -> true
  ClassExpr _ _ -> true
  ArrayLit _ _ -> true
  ObjectLit _ _ -> true
  Unary _ op _ -> A.elem op ["!", "+", "-", "~", "typeof", "nonNull"]
  Call _ _ _ args | Just (TemplateObject _) <- A.head args -> true
  Binary _ _ op a b -> not (A.elem op ["=", "+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^=", "<<=", ">>=", ">>>=", "&&=", "||=", "??="])
    && unused a && unused b
  Conditional _ _ yes no -> unused yes && unused no
  _ -> false

-- Equality and case labels need an overlapping pair, even when neither
-- complete union can be assigned to the other. Preserve literal constraints
-- and nominal enum members while looking through aliases.
comparable :: Definitions -> Type -> Type -> Boolean
comparable defs x y =
  let parameter t = case resolve defs t of
        TNamed _ name _ | Just (Parameter _) <- Map.lookup name defs -> true
        _ -> false
      members t = case apparent defs t of
        TUnion ts -> ts
        _ -> [t]
      normalize t = case t of
        TLiteral raw TNumber | Just n <- parseNumber raw -> TLiteral (decimal n) TNumber
        TNamed _ name _ | Just (Parameter TInfer) <- Map.lookup name defs -> TUnknown
        _ -> t
      flattenInter d ty
        | d >= 16 = [ty]
        | otherwise = case resolve defs ty of
            TIntersection parts -> A.concatMap (flattenInter (d + 1)) parts
            other -> [other]
      primTag ty = case ty of
        TString -> Just "string"
        TLiteral _ TString -> Just "string"
        TTemplate _ _ -> Just "string"
        TNumber -> Just "number"
        TLiteral _ TNumber -> Just "number"
        TBoolean -> Just "boolean"
        TLiteral _ TBoolean -> Just "boolean"
        TBigInt -> Just "bigint"
        TLiteral _ TBigInt -> Just "bigint"
        TSymbol -> Just "symbol"
        TUnique _ _ -> Just "symbol"
        TNull -> Just "null"
        TUndefined -> Just "undefined"
        TVoid -> Just "undefined"
        _ -> Nothing
      isNonPrimObj = case _ of
        TNonPrimitive -> true
        _ -> false
      disjointPrims parts =
        let tags = A.nub (A.mapMaybe primTag parts)
            hasNever = A.any (case _ of
              TNever -> true
              _ -> false) parts
            hasObj = A.any isNonPrimObj parts
        in hasNever || A.length tags > 1 || (hasObj && not (A.null tags))
      impossible t = case resolve defs t of
        TNever -> true
        TIntersection ts ->
          let flat = A.concatMap (flattenInter 0) ts
          in disjointPrims flat || not (Structural.viableProduct defs flat)
        _ -> false
      overlap = Structural.comparableWith resolve defs
      ys = map normalize (members y)
  -- Two type parameters are unrelated even when their constraints agree.
  -- A declared relationship such as U extends T still establishes overlap.
  in if impossible x || impossible y then true
     else if parameter x && parameter y then overlap x y
     else A.any (\a -> A.any (overlap (normalize a)) ys) (members x)

-- Logical operators return one of their operands. Keep exactly the
-- alternatives of the left type that can short-circuit the expression.
part :: Definitions -> String -> Boolean -> Type -> Type
part defs op keep t =
  let select stop = if stop == keep then t else TNever
      test truth = select (if op == "??" then true else truth == (op == "||"))
      numeric raw = case parseNumber raw of
        Just n -> test (n /= 0.0)
        Nothing -> t
      broad falsy = if op == "??" then select true
                    else if keep == (op == "&&") then falsy else t
  in case resolve defs t of
    TUnion ts -> union (map (part defs op keep) ts)
    TNever -> TNever
    TNull -> select (op == "&&")
    TUndefined -> select (op == "&&")
    TVoid -> select (op == "&&")
    TLiteral raw TBoolean -> test (raw == "true")
    TLiteral raw TNumber -> numeric raw
    TLiteral raw TBigInt -> test (raw /= "0n")
    TEnumMember _ _ { literal: Just raw } TNumber -> numeric raw
    TLiteral raw TString -> test (unquote raw /= "")
    TEnumMember _ _ { literal: Just raw } TString -> test (unquote raw /= "")
    TBoolean | op /= "??" -> TLiteral (if keep == (op == "||") then "true" else "false") TBoolean
    TString -> broad (TLiteral "\"\"" TString)
    TNumber -> broad (TLiteral "0" TNumber)
    TBigInt -> broad (TLiteral "0n" TBigInt)
    TAny -> t
    TUnknown -> if keep && op /= "&&" then TNonNullUnknown else t
    TNamed _ name _ | Just (Parameter bound) <- Map.lookup name defs ->
      let defs' = Map.delete name defs
          definitelyFalsy = not (inferred bound) && sameType (part defs' "&&" false bound) TNever
          definitelyTruthy = not (inferred bound) && sameType (part defs' "||" false bound) TNever
      in if op == "&&" && keep && not definitelyFalsy then TNever
         else if op == "||" && not keep && definitelyTruthy then TNever
         else t
    _ -> test true

reaches :: Definitions -> String -> Type -> Boolean
reaches defs op t = case part defs op false t of
  TNever -> false
  _ -> true

binary :: Definitions -> Int -> Int -> String -> Expr -> Type -> Expr -> Type -> Typed
binary defs start rightAt op a x b y
  | op == "&&" || op == "||" || op == "??" =
      ok (if reaches defs op x then union [part defs op true x, y] else x)
  | op == "==" || op == "===" || op == "!=" || op == "!==" =
      let isEmptyObjLit = case _ of
            ObjectLit _ [] -> true
            _ -> false
          isNullishRaw = case _ of
            TNull -> true
            TUndefined -> true
            _ -> false
          sameSimplePrim = case x, y of
            TString, TString -> true
            TNumber, TNumber -> true
            TBoolean, TBoolean -> true
            TBigInt, TBigInt -> true
            TSymbol, TSymbol -> true
            _, _ -> false
      in if isNullishRaw x || isNullishRaw y || ((sameTypeRef x y || sameSimplePrim) && not (isEmptyObjLit a || isEmptyObjLit b)) then
           ok TBoolean
         else
           let ax = apparent defs x
               ay = apparent defs y
               -- A fresh {} describes a value with no own properties.
               -- After storage the same shape denotes the wider empty type.
               fresh (ObjectLit _ []) appTarget target = case appTarget of
                 TFunction _ _ _ -> true
                 TNamed _ name _ | Just (Parameter _) <- Map.lookup name defs -> true
                 _ -> assignable defs (TObject []) target
               fresh _ _ _ = true
           in if isNullishRaw ax || isNullishRaw ay || (comparable defs x y && fresh a ay y && fresh b ax x)
              then ok TBoolean
              else
                let narrowPair = case x, y of
                      TEnumMember aName _ _ _, TEnumMember bName _ _ _ -> aName == bName
                      TLiteral _ _, TLiteral _ _ -> true
                      TNamed _ _ _, _ -> true
                      _, TNamed _ _ _ -> true
                      TUnion _, _ -> true
                      _, TUnion _ -> true
                      _, _ -> false
                    describe t = describeType (if narrowPair then t else widen t)
                    pair = "'" <> describe x <> "' and '" <> describe y <> "'"
                in { ty: TBoolean, errors: [ diagnostic start 2367 ("This comparison appears to be unintentional because the types " <> pair <> " have no overlap.") ] }
  | otherwise =
      -- Check a known member by its primitive type. Widening a numeric
      -- member of a heterogeneous enum would admit unrelated string members.
      let rawLeft = apparent defs x
          rawRight = apparent defs y
          operand = case _ of
            TEnumMember _ _ _ base -> base
            other -> widen other
          left = operand rawLeft
          right = operand rawRight
          arithmetic side at code = diagnostic at code ("The " <> side <> "-hand side of an arithmetic operation must be of type 'any', 'number', 'bigint' or an enum type.")
          unsupported _ = invalid (diagnostic start 2365 ("Operator '" <> op <> "' cannot be applied to types '" <> describeType (widen rawLeft) <> "' and '" <> describeType (widen rawRight) <> "'."))
          symbol at = diagnostic at 2469 ("The '" <> op <> "' operator cannot be applied to type 'symbol'.")
          converted ty
            | includesSymbol defs left = { ty, errors: [symbol start] }
            | includesSymbol defs right = { ty, errors: [symbol rightAt] }
            | otherwise = ok ty
          numeric t = assignable defs t TNumber
          big t = assignable defs t TBigInt
          arithmeticType t = numeric t || includesBigInt defs t && assignable defs t (TUnion [TNumber, TBigInt])
          boolean t = not (isAny t) && assignable defs t TBoolean
      in case op of
        _ | op == "+" || op == "+=" -> case left, right of
          TString, _ -> converted TString
          _, TString -> converted TString
          _, _ | isAny left || isAny right -> converted TAny
          _, _ | numeric left && numeric right -> ok TNumber
          _, _ | big left && big right -> ok TBigInt
          _, _ | assignable defs left TString || assignable defs right TString -> converted TString
          _, _ -> unsupported unit
        _ | A.elem op ["<", ">", "<=", ">="] ->
            let result = converted TBoolean
                n = arithmeticType left
                m = arithmeticType right
                -- Every alternative must be numeric when the other operand is.
                -- Other ordered types need overlap after literal widening.
                base (TUnion ts) = union (map widen ts)
                base t = widen t
                compatible = if n || m then n && m else comparable defs (base x) (base y)
            in if not (A.null result.errors) || isAny left || isAny right || compatible then result
               else { ty: TBoolean, errors: (unsupported unit).errors }
        "in" ->
          let check at t target = if assignable defs t target then [] else
                [diagnostic at 2322 ("Type '" <> describeType t <> "' is not assignable to type '" <> describeType target <> "'.")]
              object = case y of
                TNonNullUnknown ->
                  [diagnostic rightAt 2638 "Type '{}' may represent a primitive value, which is not permitted as the right operand of the 'in' operator."]
                _ -> check rightAt right TNonPrimitive
          in { ty: TBoolean, errors: check start left (TUnion [TString, TNumber, TSymbol]) <> object }
        "instanceof" ->
          let -- One possible object constituent suffices on the left. The
              -- right operand must be callable in every union alternative.
              object d t
                | d >= 16 = false
                | otherwise = case resolve defs t of
                    TUnion choices -> A.any (object (d + 1)) choices
                    TUnknown -> true
                    TNamed _ n _ | Just (Parameter _) <- Map.lookup n defs -> true
                    _ -> assignable defs t TNonPrimitive
              callable d t
                | d >= 16 = false
                | otherwise = case apparent defs t of
                    TUnion choices -> A.all (callable (d + 1)) choices
                    TIntersection members -> A.any (callable (d + 1)) members
                    TNamed (-2) "Function" [] -> true
                    TFunction _ _ _ -> true
                    TObject fs -> A.any (\f -> isClassKey f || isConstruct f || isCall f || case f.kind of
                      ComputedKey _ key -> case resolve defs key of
                        TUnique (-2) "Symbol.hasInstance" -> true
                        _ -> false
                      _ -> false) fs
                    _ -> isAny t
              lhs = if object 0 x then [] else [diagnostic start 2358 "The left-hand side of an 'instanceof' expression must be of type 'any', an object type or a type parameter."]
              rhs = if callable 0 right then [] else [diagnostic rightAt 2359 "The right-hand side of an 'instanceof' expression must be a function, class or object with a 'Symbol.hasInstance' method."]
          in { ty: TBoolean, errors: lhs <> rhs }
        -- These operators occupy one token. TS2447 points there,
        -- even when the operand begins with several parentheses.
        _ | A.elem op ["&", "|", "^", "&=", "|=", "^="] && boolean left && boolean right ->
          let suggestion = case CU.take 1 op of
                "&" -> "&&"
                "|" -> "||"
                _ -> "!=="
          in { ty: TNumber, errors: [diagnostic (rightAt - 1) 2447 ("The '" <> op <> "' operator is not allowed for boolean types. Consider using '" <> suggestion <> "' instead.")] }
        _ ->
          let lhs = if arithmeticType left then [] else [arithmetic "left" start 2362]
              rhs = if arithmeticType right then [] else [arithmetic "right" rightAt 2363]
              -- Bitwise and arithmetic operations cannot mix the two numeric
              -- domains. Unsigned right shift has no bigint representation.
              result
                | not (includesBigInt defs left || includesBigInt defs right) = ok TNumber
                | not (big left && big right) = unsupported unit
                | op == ">>>" || op == ">>>=" = (unsupported unit) { ty = TBigInt }
                | otherwise = ok TBigInt
          in result { errors = lhs <> rhs <> result.errors }

privateWrite :: Context -> Expr -> Int -> String -> Typed -> Typed
privateWrite env obj at name result =
  let initializing owner = case obj of
        Identifier _ "this" -> env.cold.constructorFn == env.fn && owner == env.cold.className
        _ -> false
  in if not (A.null result.errors) then result else case A.find (\m -> m.name == name) env.cold.privateNames of
    -- Retain the method's call signature. TypeScript also checks
    -- compatibility and contextual types on the right-hand side.
    Just m | m.method -> result { errors = [diagnostic at 2803 ("Cannot assign to private method '" <> name <> "'. Private methods are not writable.")] }
    Just m | m.getter || m.readonly && not (initializing m.owner) ->
      invalid (diagnostic at 2540 ("Cannot assign to '" <> name <> "' because it is a read-only property."))
    _ -> result

-- A fixed property of a constrained parameter supplies a readable
-- upper bound. A generic key may still depend on mapped modifiers.
-- Keep the symbolic receiver itself for 'this' and write checking.
readReceiver :: Definitions -> Type -> Type
readReceiver defs = readReceiverMember defs ""

readReceiverMember :: Definitions -> String -> Type -> Type
readReceiverMember defs memName = go 0
  where
  useProj = memName /= ""
  doApp d t = if useProj then apparentMember d memName t else apparent d t
  doRes d t = if useProj then resolveMember d memName t else resolve d t
  go d ty
    | d >= 8 = ty
    | otherwise = case doApp defs ty of
        t@(TIndexed _ _ key) -> case resolve defs key of
          TLiteral _ _ -> doApp defs (constraintSource defs t)
          TUnique _ _ -> doApp defs (constraintSource defs t)
          _ -> t
        TConditional binder probe test yes TNever
          | binder /= "", sameArgument (substitute (Map.singleton binder probe) yes) probe -> go (d + 1) test
        TConditional binder probe bound yes no | not (hasInference bound) ->
          let subst = if binder == "" then identity else substitute (Map.singleton binder probe)
              y0 = subst yes
              n0 = subst no
              isPrimBound = case doRes defs bound of
                TString -> true
                TNumber -> true
                TSymbol -> true
                TBoolean -> true
                TBigInt -> true
                TLiteral _ _ -> true
                _ -> false
              y1 = if sameType y0 probe || sameType (doRes defs y0) (doRes defs probe)
                   then (if isPrimBound then bound else intersectTypes [y0, bound])
                   else y0
          in go (d + 1) (union [y1, n0])
        cond@(TConditional binder probe bound yes no) ->
          let probeBound = doApp defs probe
          in if sameType probeBound probe then cond
             else
               let reduced = doRes defs (TConditional binder probeBound bound yes no)
               in if isAny reduced || sameType reduced TUnknown || sameType reduced cond then cond
                  else go (d + 1) reduced
        t@(TMapped _) -> case Mapped.sequenceBound defs (resolve defs) ty of
          Just seq -> seq
          Nothing -> t
        t -> t

-- Union construction preserves names. An alias can therefore hide
-- the absorbing any constituent until lookup. Collapse it before
-- checking nullability or requiring a property on every member.
accessReceiverMember :: Definitions -> String -> Type -> Type
accessReceiverMember defs memName ty = case readReceiverMember defs memName ty of
  TUnion parts | A.any (dynamic []) parts -> TAny
  t -> t
  where
  useProj = memName /= ""
  doRes d t = if useProj then resolveMember d memName t else resolve d t
  -- A generic alias can reveal another union after substitution.
  -- Follow names only along the current path to bound recursive aliases.
  dynamic path (TNamed _ name _) | A.elem name path || A.length path >= 64 = false
  dynamic path t = case doRes defs t of
    TAny -> true
    TUnion parts | TNamed _ name _ <- t -> A.any (dynamic (A.cons name path)) parts
    _ -> false

-- Only an instance of the original class or a subtype can supply
-- its polymorphic receiver. Copying a function to an unrelated object
-- leaves the original receiver intact.
inherits :: Boolean -> Context -> Int -> Array String -> Type -> Boolean
inherits allowUnion env parent seen (TIntersection parts) = A.any (inherits allowUnion env parent seen) parts
inherits true env parent seen (TUnion parts) = not (A.null parts) && A.all (inherits true env parent seen) parts
inherits allowUnion env parent seen (TNamed _ "InstanceType" [fn]) | not (A.elem "InstanceType" seen) =
  case signatureResult true false (resolve env.defs) fn.ty of
    Just res -> inherits allowUnion env parent (A.cons "InstanceType" seen) res
    Nothing -> false
inherits allowUnion env parent seen (TNamed _ "ReturnType" [fn]) | not (A.elem "ReturnType" seen) =
  case signatureResult false false (resolve env.defs) fn.ty of
    Just res -> inherits allowUnion env parent (A.cons "ReturnType" seen) res
    Nothing -> false
inherits allowUnion env parent seen ref@(TNamed _ key args) | not (A.elem key seen) =
  case classInstance env ref of
    Just actual -> derivedClass env actual.at parent
    Nothing -> case lookupDef key env.defs of
      Just (Parameter bound) -> inherits allowUnion env parent (A.cons key seen) bound
      Just (AliasBody ps body _ _ _) ->
        inherits allowUnion env parent (A.cons key seen) (if A.null ps then body else substitute (instantiate ps (map _.ty args)) body)
      _ -> false
inherits allowUnion env parent seen ty | not (A.elem "#resolved" seen) = case resolve env.defs ty of
  TObject fs -> A.any (\f -> case f.kind of
    ClassProperty owner _ _ -> case classInstance env (TNamed (-1) owner []) of
      Just actual -> derivedClass env actual.at parent
      Nothing -> false
    _ -> false) fs
  expanded | not (sameType expanded ty) -> inherits allowUnion env parent (A.cons "#resolved" seen) expanded
  _ -> false
inherits _ _ _ _ _ = false

-- Exported shapes retain the qualified class reference but have no
-- entry in the local declaration graph. Check the published instance
-- type before specializing a method obtained through an import.
suppliesReceiver :: Context -> Type -> Type -> Boolean
suppliesReceiver env receiver result = case classInstance env result of
  Just parent -> inherits true env parent.at [] receiver
  Nothing -> assignable env.defs receiver result

argHasReceiverSite :: Type -> Boolean
argHasReceiverSite = case _ of
  TNamed _ _ args | not (A.null args) -> A.any (Structural.hasReceiverSite <<< _.ty) args
  _ -> false

-- A method returning this retains the subtype of its caller. A super
-- lookup selects the base method on the current instance.
memberType :: Context -> Expr -> Type -> Type -> Type
memberType env obj receiver (TFunction names ps result@(TNamed site _ _))
  | site == receiverSite, not (argHasReceiverSite receiver), suppliesReceiver env receiver result =
  let self = case obj of
        Identifier _ "super" | Just binding <- findValue "this" env -> binding.ty
        _ -> receiver
  in receiverType self (TFunction names ps self)
memberType env obj receiver ty =
  let self = case obj of
        Identifier _ "super" | Just binding <- findValue "this" env -> binding.ty
        _ -> receiver
  in receiverType self ty

isImpossibleIntersection :: (Definitions -> Type -> Type) -> Definitions -> Int -> Type -> Type -> Boolean
isImpossibleIntersection res d _ p _ =
  case Structural.distributedSubject (const res) res d p TInfer of
    TNever -> true
    _ -> false

member :: Context -> Boolean -> Int -> Expr -> Type -> String -> Typed
member = memberFor false

memberFor :: Boolean -> Context -> Boolean -> Int -> Expr -> Type -> String -> Typed
memberFor writing env strict at obj root name =
  let thisSentinel = TNamed (-1) "#outer#this" []
      protectThis = replaceSingle "this" thisSentinel
      restoreThis = replaceSingle "#outer#this" (TNamed (-1) "this" [])
      protectArgThis = case _ of
        TNamed site n args | not (A.null args) -> TNamed site n (map (\a -> a { ty = protectThis a.ty }) args)
        TUnion ts -> TUnion (map protectArgThis ts)
        TIntersection ts -> TIntersection (map protectArgThis ts)
        t -> t
      workRoot = if protected then protectArgThis root else root
      workDefs = defs
      finish r = if protected then r { ty = restoreThis r.ty } else r
      useMemberProj = name /= "" && not privateId
      projKey = if useMemberProj then name else ""
      isSuperObj = case obj of
        Identifier _ "super" -> true
        _ -> false
      -- For declared multi-base/generic-base interfaces where directMemberTarget
      -- misses, resolve directly via fieldsOfMember (site 4 -> site 2) instead of
      -- running site-1 resolveMember only to discard the TIntersection in accessResolved.
      fastIfaceDirect =
        if not useMemberProj || isSuperObj then Nothing
        else case workRoot of
          TNamed at0 nm _ | at0 /= -2 -> case directMemberTarget workDefs name workRoot of
            Just fast@(TObject _) -> Just (accessResolved 0 workRoot fast)
            Nothing -> case lookupDef nm workDefs of
              Just (AliasBody _ (TIntersection _) _ _ true) ->
                case fieldsOfMember workDefs name workRoot of
                  Just fs ->
                    let direct = accessResolved 0 workRoot (TObject fs)
                    in if A.null direct.errors || A.any (\d -> d.code /= 2339) direct.errors
                       then Just direct else Nothing
                  Nothing -> Nothing
              _ -> Nothing
            _ -> Nothing
          _ -> Nothing
  in case fastIfaceDirect of
    Just hit -> finish (suggest hit)
    Nothing ->
      let resolvedDirect = if useMemberProj then resolveMember workDefs name workRoot else resolve workDefs workRoot
          accessSlow tIn = accessReceiverMember workDefs projKey tIn
          nonEmptyConcretePart = case _ of
            TObject fs -> not (A.null fs)
            TNamed a0 nm [] | a0 /= -2 -> case lookupDef nm workDefs of
              Just (AliasBody [] (TObject fs) _ _ _) -> not (A.null fs)
              _ -> false
            _ -> false
          dynamicPart path (TNamed _ nm _) | A.elem nm path || A.length path >= 64 = false
          dynamicPart path t = case (if useMemberProj then resolveMember workDefs name t else resolve workDefs t) of
            TAny -> true
            TUnion parts | TNamed _ nm _ <- t -> A.any (dynamicPart (A.cons nm path)) parts
            _ -> false
          receiver = case resolvedDirect of
            TNamed _ _ _ -> accessSlow resolvedDirect
            TIndexed _ _ _ -> accessSlow resolvedDirect
            TIntersection parts ->
              if not (A.null parts) && A.all nonEmptyConcretePart parts then resolvedDirect
              else accessSlow resolvedDirect
            TConditional _ _ _ _ _ -> accessSlow resolvedDirect
            TMapped _ -> accessSlow workRoot
            TUnion parts ->
              if A.any (dynamicPart []) parts then TAny else resolvedDirect
            other -> other
          problem code suffix =
            let label = case obj of
                  Identifier _ "this" -> "Object"
                  Identifier _ n -> "'" <> n <> "'"
                  Member _ (Identifier _ n) key -> "'" <> n <> "." <> key <> "'"
                  _ -> "Object"
                named = case _ of
                  Member _ parent _ -> named parent
                  Identifier _ n -> n /= "this"
                  _ -> false
                actual | named obj = code
                       | code == 18046 = 2571
                       | code == 18047 = 2531
                       | code == 18048 = 2532
                       | code == 18049 = 2533
                       | otherwise = code
            in invalid (diagnostic (first obj) actual (label <> suffix))
          nullish values =
            let n = A.length values
                scanFlags i hn hu
                  | i >= n || (hn && hu) = { hasNull: hn, hasUndefined: hu }
                  | otherwise = case A.index values i of
                      Nothing -> { hasNull: hn, hasUndefined: hu }
                      Just t -> case resolve workDefs t of
                        TNull -> scanFlags (i + 1) true hu
                        TUndefined -> scanFlags (i + 1) hn true
                        _ -> scanFlags (i + 1) hn hu
                flags = scanFlags 0 false false
                withFallback d =
                  let nonNull = A.filter (\t -> case resolve workDefs t of
                        TNull -> false
                        TUndefined -> false
                        _ -> true) values
                  in if A.null nonNull then d
                     else
                       let sub = case nonNull of
                             [one] -> accessResolved 0 one (readReceiverMember workDefs projKey one)
                             many -> accessResolved 0 (TUnion many) (TUnion many)
                       in { ty: if A.null sub.errors then sub.ty else TAny, errors: d.errors }
            in if flags.hasNull && flags.hasUndefined then withFallback (problem 18049 " is possibly 'null' or 'undefined'.")
               else if flags.hasNull then withFallback (problem 18047 " is possibly 'null'.")
               else if flags.hasUndefined then withFallback (problem 18048 " is possibly 'undefined'.")
               else accessResolved 0 workRoot receiver
      in finish (case receiver of
        TNull | Literal _ _ TNull <- obj -> invalid (diagnostic (first obj) 18050 "The value 'null' cannot be used here.")
        TUndefined | Literal _ _ TUndefined <- obj -> invalid (diagnostic (first obj) 18050 "The value 'undefined' cannot be used here.")
        TNull | Identifier _ "super" <- obj -> invalid (diagnostic (first obj) 2531 "Object is possibly 'null'.")
        _ | Identifier _ "super" <- obj, TNamed _ owner _ <- root,
            Just binding <- findValue owner env, A.elem name (abstractNames binding.ty) ->
          invalid (diagnostic at 2513 ("Abstract method '" <> name <> "' in class '" <> owner <> "' cannot be accessed via super expression."))
        TUnion ts -> suggest (nullish ts)
        TIntersection _ | not (isDeclaredInterface workRoot) && impossible receiver -> invalid (diagnostic at 2339 ("Property '" <> name <> "' does not exist on type 'never'."))
        TUnknown ->
          let unknown = problem 18046 " is of type 'unknown'."
          in if privateId then unknown { errors = unknown.errors <> (access 0 TAny).errors } else unknown
        TNull -> problem 18047 " is possibly 'null'."
        TUndefined -> problem 18048 " is possibly 'undefined'."
        _ -> suggest (accessResolved 0 workRoot receiver))
  where
  -- Do the spelling search only once, after all constituents were
  -- checked. A missing property of a union can have fewer alternatives.
  suggest checked = case checked.errors of
    [{ code: 2339 }] | Just d <- Suggest.member env root at name -> invalid d
    _ -> checked
  protected = hasArgThis' root
  defs = if protected then case Map.lookup "this" env.defs of
    Just entry -> Map.insert "#outer#this" entry env.defs
    Nothing -> Map.insert "#outer#this" (Parameter TUnknown) env.defs
    else env.defs
  hasArgThis' = case _ of
    TNamed _ _ args | not (A.null args) -> A.any (usesReceiver <<< _.ty) args
    TUnion ts -> A.any hasArgThis' ts
    TIntersection ts -> A.any hasArgThis' ts
    _ -> false
  privateId = CU.take 1 name == "#"
  -- A field must be both present on the receiver and in lexical scope.
  -- In particular, a subclass can add a second private slot of its own.
  privateAccess fs =
    let matches f = f.name == name && privateField f
        visible f = case f.kind, A.find (\m -> m.name == name) env.cold.privateNames of
          ClassProperty owner _ _, Just m -> owner == m.owner
          _, _ -> false
    in case A.find (\f -> matches f && visible f) fs of
      Just f -> ok (memberType env obj root (optional f.optional f.ty))
      Nothing -> case A.find matches fs of
        Just { kind: ClassProperty owner _ _ }
          | A.any (\m -> m.name == name && m.owner == owner) env.cold.privateNames ->
              invalid (diagnostic at 18014 ("The property '" <> name <> "' cannot be accessed on type '" <> describeType root <> "' within this class because it is shadowed by another private identifier with the same spelling."))
          | otherwise -> invalid (diagnostic at 18013 ("Property '" <> name <> "' is not accessible outside class '" <> owner <> "' because it has a private identifier."))
        _ -> error unit
  error _ =
    let global = case root of
          TQuery _ "globalThis" [] -> true
          _ | Identifier _ "globalThis" <- obj, Just b <- findValue "globalThis" env ->
            b.storage == "namespace" && b.level < 0
          _ -> false
    in if global then invalid (diagnostic at 7017 "Element implicitly has an 'any' type because type 'typeof globalThis' has no index signature.")
       else invalid (diagnostic at 2339 ("Property '" <> name <> "' does not exist on type '" <> describeType root <> "'."))
  -- Conflicting discriminants reduce an intersection to never.
  -- A direct read fails, but a union drops impossible alternatives
  -- before checking the members shared by the remaining branches.
  isDeclaredInterface = case _ of
    TNamed _ n _ -> case lookupDef n defs of
      Just (AliasBody _ _ _ _ true) -> true
      _ -> false
    _ -> false
  isPlainSinglePart = case _ of
    TObject _ -> true
    TNamed _ n [] -> case lookupDef n defs of
      Just (Parameter _) -> true
      Just (AliasBody [] (TObject _) _ _ _) -> true
      _ -> false
    _ -> false
  impossible part = case part of
    TNever -> true
    TIntersection [a, TObject []] | isPlainSinglePart a -> false
    TIntersection [TObject [], b] | isPlainSinglePart b -> false
    TIntersection _ ->
      reuseDefRelation defs 12288 part TNever resolve isImpossibleIntersection
    _ -> false
  access depth ty
    | depth > 64 = error unit
    | otherwise =
        let key = if name /= "" && not privateId then name else ""
        in accessResolved depth ty (readReceiverMember defs key ty)
  classLabel owner = case lookupDef owner defs of
    Just (AliasBody params _ _ _ _) | not (A.null params) ->
      describeType (TNamed 0 owner (map (\p -> { at: p.at, ty: TNamed p.at p.name [] }) params))
    _ -> owner
  -- Undo transparent aliases and constraints before testing the actual
  -- receiver. An intersection can inherit from any constituent. An
  -- interface inherits only via its bases, never by structural likeness.
  receiverBase seen ty@(TNamed _ key args)
    | not (A.elem key seen) = case lookupDef key defs of
        Just (Parameter bound) -> receiverBase (A.cons key seen) bound
        Just (AliasBody ps body _ _ false) | Nothing <- classInstance env ty ->
          receiverBase (A.cons key seen) (if A.null ps then body else substitute (instantiate ps (map _.ty args)) body)
        _ -> ty
  receiverBase _ ty = ty
  isOwnThisAccess ty static = not static && env.cold.className /= "" && case obj, ty of
    Identifier _ "this", TNamed _ nm _ -> nm == env.cold.className
    _, _ -> false
  protectedAccess ty owner static = case obj of
    Identifier _ "super" -> Nothing
    _ -> case Suggest.protectedContext env owner static of
      Nothing -> Just (diagnostic at 2445 ("Property '" <> name <> "' is protected and only accessible within class '" <> classLabel owner <> "' and its subclasses."))
      Just cls | not static, cls.at >= 0
        , not (case ty of
            TNamed _ nm _ | nm == cls.name && cls.name == env.cold.className -> true
            _ -> false)
        , not (inherits false env cls.at [] ty) ->
        let actual = case classInstance env ty of
              Just ref -> ref.ty
              Nothing -> receiverBase [] ty
        in Just (diagnostic at 2446 ("Property '" <> name <> "' is protected and only accessible through an instance of class '" <> classLabel cls.name <> "'. This is an instance of class '" <> describeType actual <> "'."))
      _ -> Nothing
  -- Reuse the apparent receiver from the nullability check. Keep its
  -- original type for class visibility, inherited fields and diagnostics.
  accessResolved depth ty apparentType =
    case widen apparentType of
        TAny | privateId && env.cold.className == "" -> invalid (diagnostic at 18016 "Private identifiers are not allowed outside class bodies.")
        TAny | privateId && not (A.any (\m -> m.name == name) env.cold.privateNames) -> error unit
        TAny | TNamed _ owner _ <- ty, Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) <- lookupDef owner defs -> ok TAny
        TAny -> { ty: TAny, errors: namespaceClass env at obj { at: -1, numeric: false, kind: NamedKey, name, ty: TAny, optional: false } }
        -- Preserve an unresolved receiver across a property chain. A
        -- subsequent generic call only reports TS2347 for an actual any.
        TInfer -> { ty: TInfer, errors: namespaceClass env at obj { at: -1, numeric: false, kind: NamedKey, name, ty: TInfer, optional: false } }
        TNever -> error unit
        TTuple _ ts | name == "length" -> ok (tupleLength ts)
        TTuple { readonly: ro } ts -> access (depth + 1) (if ro then TReadonlyArray (tupleElement ts) else TArray (tupleElement ts))
        TObject fs | privateId -> privateAccess fs
        object@(TObject fs) -> case readFieldObj object name fs of
          Just {kind: ClassProperty owner visibility info}
            | (if writing then info.writeAccess else visibility) == "private"
              && env.cold.className /= owner
              && not (A.any (\e -> e.name == owner) env.cold.enclosingClasses) ->
            invalid (diagnostic at 2341 ("Property '" <> name <> "' is private and only accessible within class '" <> owner <> "'."))
          Just {kind: ClassProperty _ visibility info}
            | (if writing then info.writeAccess else visibility) == "protected"
            , not (isOwnThisAccess ty info.isStatic)
            , Just d <- protectedAccess ty info.declaredBy info.isStatic -> invalid d
          Just field@{kind: ClassProperty _ _ { method: false, accessor: false, isStatic: false, abstract: false }}
            | Identifier _ "super" <- obj ->
              { ty: optional field.optional field.ty
              , errors: [diagnostic at 2855 ("Class field '" <> name <> "' defined by the parent class is not accessible in the child class via super.")] }
          -- A field inferred from this is polymorphic in the actual
          -- receiver, including a distinct instance of the same class.
          Just field@{kind: ClassProperty owner _ _}
            | TNamed site nameOfClass _ <- field.ty, site == receiverSite, nameOfClass == owner, not (argHasReceiverSite ty) ->
              { ty: optional field.optional ty, errors: namespaceClass env at obj field }
          Just field -> { ty: optional field.optional (memberType env obj ty field.ty), errors: namespaceClass env at obj field }
          Nothing | Just t <- Library.member object name -> ok t
          Nothing | A.any isCall fs
            , Just t <- Library.memberWith (resolve defs) (TIntersection (map _.ty (A.filter isCall fs))) name -> ok t
          Nothing -> case indexField (resolve defs) (TLiteral (show name) TString) fs of
            Just field -> ok (optional (strict || field.optional) (memberType env obj ty field.ty))
            Nothing -> case Mapped.knownMember (resolve defs) (apparent defs) object (TLiteral (show name) TString) of
              Just value -> ok (optional (strict && value.indexed) value.ty)
              Nothing -> error unit
        mapped@(TMapped _) | Just value <- Mapped.knownMember (resolve defs) (apparent defs) mapped (TLiteral (show name) TString) -> ok (optional (strict && value.indexed) value.ty)
        TUnion ts ->
          if A.any isAny ts then ok TAny else
          let useProj = name /= "" && not privateId
              key = if useProj then name else ""
              branch part =
                let view = readReceiverMember defs key part
                    impCheck = case view of
                      TNever -> true
                      TIntersection _ -> not (isDeclaredInterface part) && impossible view
                      _ -> false
                in if impCheck then Nothing
                   else Just (if depth >= 64 then error unit else accessResolved (depth + 1) part view)
              results = A.mapMaybe branch ts
              errors = A.concatMap _.errors results
              protectedField = case _ of
                Just { kind: ClassProperty _ visibility info }
                  | (if writing then info.writeAccess else visibility) == "protected" ->
                    Just { owner: info.declaredBy, static: info.isStatic }
                _ -> Nothing
              protected part = case part of
                TObject fs -> protectedField (readFieldObj part name fs)
                TNull -> Nothing
                TUndefined -> Nothing
                TVoid -> Nothing
                TNever -> Nothing
                TString -> Nothing
                TNumber -> Nothing
                TBoolean -> Nothing
                TBigInt -> Nothing
                TSymbol -> Nothing
                TLiteral _ _ -> Nothing
                TEnumMember _ _ _ _ -> Nothing
                TUnique _ _ -> Nothing
                TArray _ -> Nothing
                TReadonlyArray _ -> Nothing
                TTuple _ _ -> Nothing
                TFunction _ _ _ -> Nothing
                TNamed at0 nm _ | at0 /= -2 -> case lookupDef nm defs of
                  Just (AliasBody _ (TObject _) _ _ true) -> Nothing
                  _ -> case (if useProj then fieldsOfMember defs name part else fieldsOf defs part) of
                    Just fs -> protectedField (readField name fs)
                    Nothing -> Nothing
                _ -> case (if useProj then fieldsOfMember defs name part else fieldsOf defs part) of
                  Just fs -> protectedField (readField name fs)
                  Nothing -> Nothing
              shared _ = case A.uncons ts of
                Just { head, tail } | Just member <- protected head, A.all (\p -> protected p == Just member) tail ->
                  protectedAccess ty member.owner member.static
                _ -> Nothing
          in case A.head errors of
            _ | A.null results -> error unit
            _ | Just issue <- shared unit -> invalid issue
            Nothing -> ok (union (map _.ty results))
            Just d | privateId && A.length errors == A.length results && A.all (\e -> e.message == d.message) errors -> invalid d
            _ -> error unit
        TIntersection ts ->
          let fallback _ = case project (apparent defs) (TIntersection ts) (TLiteral (show name) TString) of
                Just t | not privateId -> ok (memberType env obj ty t)
                _ | depth < 64 ->
                  let useProj = name /= "" && not privateId
                      key = if useProj then name else ""
                      doRes d t = if useProj then resolveMember d name t else resolve d t
                      branch part = case readReceiverMember defs key part of
                        TConditional binder probe bound yes no ->
                          let scope = if binder == "" then Map.empty else Map.singleton binder probe
                              y0 = substitute scope yes
                              n0 = substitute scope no
                              isPrimBound = case doRes defs bound of
                                TString -> true
                                TNumber -> true
                                TSymbol -> true
                                TBoolean -> true
                                TBigInt -> true
                                TLiteral _ _ -> true
                                _ -> false
                              y1 = if not (hasInference bound) && (sameType y0 probe || sameType (doRes defs y0) (doRes defs probe))
                                   then (if isPrimBound then bound else intersectTypes [y0, bound])
                                   else y0
                              expanded = union [y1, n0]
                              r = accessResolved (depth + 1) part expanded
                          in if A.null r.errors then Just r.ty else Nothing
                        resolvedPart ->
                          let r = accessResolved (depth + 1) part resolvedPart
                          in if A.null r.errors then Just r.ty else Nothing
                  in case A.mapMaybe branch ts of
                    [] -> error unit
                    [one] -> ok one
                    many -> ok (intersectTypes many)
                _ -> error unit
          in case (if name /= "" && not privateId then fieldsOfMember defs name ty else fieldsOf defs ty) of
            Just fs ->
              let direct = accessResolved (depth + 1) ty (TObject fs)
              in if A.null direct.errors || A.any (\d -> d.code /= 2339) direct.errors then direct else fallback unit
            _ -> fallback unit
        TConditional binder probe bound yes no | depth < 64 ->
          let scope = if binder == "" then Map.empty else Map.singleton binder probe
              y0 = substitute scope yes
              n0 = substitute scope no
              isPrimBound = case resolve defs bound of
                TString -> true
                TNumber -> true
                TSymbol -> true
                TBoolean -> true
                TBigInt -> true
                TLiteral _ _ -> true
                _ -> false
              y1 = if not (hasInference bound) && (sameType y0 probe || sameType (resolve defs y0) (resolve defs probe))
                   then (if isPrimBound then bound else intersectTypes [y0, bound])
                   else y0
              expanded = union [y1, n0]
          in accessResolved (depth + 1) ty expanded
        TNamed _ key [] | Just (Parameter TInfer) <- lookupDef key defs -> error unit
        _ | TEnumMember _ _ _ base <- apparentType -> case Library.member base name of
          Just builtin -> ok builtin
          Nothing -> error unit
        receiver -> case Library.memberWith (resolve defs) receiver name of
          Just builtin -> ok builtin
          Nothing -> case receiver of
            TArray t -> extension depth "Array" t
            TReadonlyArray t -> extension depth "ReadonlyArray" t
            _ -> error unit
  extension depth array element =
    let key = "@augment#" <> array
    in if Map.member key defs then access (depth + 1) (TNamed (-1) key [{ at: -1, ty: element }]) else error unit

-- Numeric enums expose a readonly reverse index even before the first
-- member is declared. An ordinary empty object has no such signature.
enumIndex :: Context -> Expr -> Type -> Type -> Boolean
enumIndex env receiver owner key =
  let numericKey = case key of
        TLiteral raw TString -> numericName (unquote raw)
        _ -> assignable env.defs key TNumber
      numericMember f = case f.ty of
        TEnumMember _ _ _ TNumber -> true
        _ -> false
  in if not numericKey then false
     else case apparent env.defs owner of
       TObject fs -> case fs, receiver of
         _, Identifier _ name | Just b <- findValue name env, isEnum b.storage ->
           A.null fs || A.any numericMember fs
         _, _ -> isJust (enumName fs) && A.any numericMember fs
       _ -> false

index :: Context -> Boolean -> Int -> Expr -> Expr -> Type -> Type -> Typed
index env strict at receiver key obj (TEnumMember _ _ { literal: Just raw } primitive) =
  index env strict at receiver key obj (TLiteral raw primitive)
index env strict at receiver key obj (TEnumMember _ _ { literal: Nothing } TNumber) =
  index env strict at receiver key obj TNumber
index env strict at receiver key obj ty = case widen (accessReceiverMember defs "" obj) of
  TAny -> ok TAny
  TInfer -> ok TInfer
  TUnknown -> unavailable unit
  TNull -> unavailable unit
  TUndefined -> unavailable unit
  TUnion parts | A.any nullish parts -> unavailable unit
  _ | TInfer <- resolve defs ty -> case fieldsOf defs obj >>= indexField (resolve defs) TAny of
    Just f -> ok (optional (strict || f.optional) (memberType env receiver obj f.ty))
    Nothing -> ok TAny
  TUnion parts | lit@(TLiteral _ TNumber) <- apparent defs ty
    , not (A.null parts)
    , Just tuples <- traverse (\p -> case resolve defs p of
        TTuple _ ts -> Just ts
        _ -> Nothing) parts
    , reads <- map (\ts -> tupleRead strict ts lit) tuples
    , A.any isJust reads ->
      ok (union (map (fromMaybe TUndefined) reads))
  TUnion parts | not (A.null parts), iterator unit || numericKey unit || forInKey unit
    , Just elems <- traverse (\p -> case resolve defs p of
        TArray t -> Just t
        TReadonlyArray t -> Just t
        TTuple _ ts -> Just (tupleElement ts)
        _ -> Nothing) parts ->
      atNumber (union elems)
  TTuple _ ts | Just issue <- tupleIndexError (first key) obj ts (apparent defs ty) ->
    { ty: TUndefined, errors: [issue] }
  TTuple _ ts | Just t <- tupleRead strict ts (apparent defs ty) -> ok t
  TTuple _ ts | iterator unit -> ok (Iterators.method "ArrayIterator" (tupleElement ts))
  TTuple _ ts | numericKey unit || forInKey unit -> ok (optional strict (tupleElement ts))
  TReadonlyArray t -> atNumber t
  TArray t -> atNumber t
  TString | iterator unit -> ok (Iterators.method "StringIterator" TString)
  TString -> atNumber TString
  t@(TObject _) | enumIndex env receiver t ty -> ok (optional strict TString)
  -- One constituent may provide a readable index signature while the
  -- others impose constraints on writes for keys not yet instantiated.
  -- Keep the projection's identity until the relation knows its variance.
  TIntersection _ | TKeyOf _ <- resolve defs ty, Just _ <- project (resolve defs) (resolve defs obj) (resolve defs ty) ->
    ok (TIndexed (first key) obj ty)
  TIntersection ts | A.any (\t -> isKeyOf defs t ty) ts ->
    ok (TIndexed (first key) obj ty)
  base@(TIntersection ts) | TUnion ks <- resolve defs ty, not (A.null ks)
    , A.all (\k -> A.any (\t -> isKeyOf defs t k) ts || isJust (project (resolve defs) base k)) ks ->
    ok (TIndexed (first key) obj ty)
  _ | TBigInt <- widen (apparent defs ty) -> badIndex unit
  _ | isKeyOf defs obj ty -> ok (TIndexed (first key) obj ty)
  _ | TNamed _ n [] <- ty, Just (Parameter bound) <- Map.lookup n defs, not (inferred bound)
    , not (isAny (resolve defs bound))
    , Just fs <- fieldsOf defs obj, not (A.null fs)
    , not (A.any (\f -> case f.kind of
        IndexKey _ _ -> true
        _ -> false) fs)
    , assignable defs (resolve defs bound) (keyType (resolve defs) (TObject fs)) ->
    ok (TIndexed (first key) obj ty)
  _ | Just t <- correlatedRead obj -> ok (memberType env receiver obj t)
  base@(TIntersection _) | Just t <- project (apparent defs) base (apparent defs ty) ->
    ok (optional (strict && unchecked base (apparent defs ty)) (memberType env receiver obj t))
  base | Just t <- project (resolve defs) base (apparent defs ty) -> ok (optional (strict && unchecked base (apparent defs ty)) (memberType env receiver obj t))
  base | Just t <- Mapped.knownMember (resolve defs) (apparent defs) base ty -> ok (optional (strict && t.indexed) t.ty)
  TMapped m | TNamed _ name [] <- ty, Just (Parameter _) <- Map.lookup name defs ->
    let condUpper d t
          | d >= 16 = t
          | otherwise = case resolve defs t of
              TConditional binder probe _ yes no ->
                let sc = if binder == "" then Map.empty else Map.singleton binder probe
                in union [condUpper (d + 1) (substitute sc yes), condUpper (d + 1) (substitute sc no)]
              other -> other
        inst = if inferred m.rename then condUpper 0 (substitute (Map.singleton m.name ty) m.value) else TInfer
    in case inst of
      TUnion _ -> ok inst
      _ -> invalid (diagnostic at 2536 ("Type '" <> describeType ty <> "' cannot be used to index type '" <> describeType obj <> "'."))
  TObject fs | ObjectLit _ _ <- receiver, TString <- resolve defs ty ->
    ok (optional strict (if A.null fs then TUndefined else union (map (\f -> optional f.optional f.ty) fs)))
  _ | ObjectLit _ _ <- receiver, TLiteral raw _ <- ty ->
    invalid (diagnostic at 2339 ("Property '" <> unquote raw <> "' does not exist on type '" <> describeType obj <> "'."))
  _ | ObjectLit _ _ <- receiver, TUnion ks <- resolve defs ty
    , A.all (\k -> case resolve defs k of
        TLiteral _ _ -> true
        _ -> false) ks
    , Just (TLiteral raw _) <- A.find (\k -> case project (resolve defs) obj k of
        Nothing -> true
        _ -> false) (map (resolve defs) ks) ->
      invalid (diagnostic at 2339 ("Property '" <> unquote raw <> "' does not exist on type '" <> describeType obj <> "'."))
  _ | not (validKey (apparent defs ty)) -> badIndex unit
  TTuple _ ts -> atNumber (tupleElement ts)
  TObject fs | includesSymbol defs ty, Just _ <- indexField (resolve defs) TString fs -> badIndex unit
  base@(TObject fs) | forInKey unit, Just f <- indexField (resolve defs) TNumber fs ->
    ok (optional strict f.ty)
  base@(TObject fs) | numericOnlyMismatch (widen (apparent defs ty))
    , isJust (indexField (resolve defs) TNumber fs) || enumIndex env receiver base TNumber ->
    invalid (diagnostic (first key) 7015 "Element implicitly has an 'any' type because index expression is not of type 'number'.")
  _ | TLiteral raw TString <- apparent defs ty
    , Just d <- Suggest.element env obj at (unquote raw) key -> invalid d
  _ -> invalid (diagnostic at 7053 ("Element implicitly has an 'any' type because expression of type '" <> describeType (widen ty) <> "' can't be used to index type '" <> describeType obj <> "'."))
  where
  nullish t = case resolve defs t of
    TNull -> true
    TUndefined -> true
    _ -> false
  defs = env.defs
  -- Preserve the same parameter in a mapped value when indexing with K.
  -- Distribution over discriminants can spell K as (K & A) | (K & B).
  -- Only recover K if every arm agrees and together they cover its bound.
  partition (TIntersection [k@(TNamed _ _ []), value]) = Just { k, value }
  partition (TIntersection [value, k@(TNamed _ _ [])]) = Just { k, value }
  partition _ = Nothing
  parameter k@(TNamed _ name []) | Just (Parameter _) <- lookupDef name defs = Just k
  parameter (TUnion parts) =
    let rows = A.mapMaybe partition parts
    in case A.head rows of
      Just row | A.length rows == A.length parts, A.all (sameArgument row.k <<< _.k) rows
        , assignable defs (apparent defs row.k) (union (map _.value rows)) -> parameter row.k
      _ -> Nothing
  parameter selected@(TIntersection _) | Just row <- partition selected
    , Just _ <- parameter row.k = Just selected
  parameter _ = Nothing
  -- Homomorphic maps with no explicit optionality modifier inherit
  -- optionality from concrete source properties. Maps with an explicit
  -- optionality modifier (? or -?) can preserve correlated indexed reads.
  correlatedRead (TMapped {keys: TKeyOf _, optional: ""}) = Nothing
  correlatedRead (TNamed _ name args) | Just (AliasBody ps body@(TMapped _) _ _ _) <- lookupDef name defs =
    correlatedRead (substitute (instantiate ps (map _.ty args)) body)
  correlatedRead (TMapped m) | Mapped.preservesKeys m, Just k <- parameter ty
    , assignable defs (apparent defs k) (resolve defs m.keys) =
      Just (optional (mappedOptional m.optional false) (substitute (Map.singleton m.name k) m.value))
  correlatedRead _ = Nothing
  unavailable _ = member env strict at receiver obj ""
  numericOnlyMismatch TString = true
  numericOnlyMismatch (TTemplate _ _) = true
  numericOnlyMismatch (TNamed (-3) _ _) = true
  numericOnlyMismatch TSymbol = true
  numericOnlyMismatch (TUnique _ _) = true
  numericOnlyMismatch _ = false
  unchecked = uncheckedAt 0
  uncheckedAt d base k
    | d >= 16 = false
    | otherwise = case base, k of
        _, TUnion keys -> A.any (uncheckedAt (d + 1) base) keys
        TUnion parts, _ -> A.any (\p -> uncheckedAt (d + 1) (resolve defs p) k) parts
        TObject fs, TLiteral raw _ -> not (isJust (fieldNamed (unquote raw) fs))
          && isJust (indexField (resolve defs) k fs)
        TObject fs, _ -> case indexField (resolve defs) k fs of
          Just {kind: ComputedKey _ _} -> false
          Just {kind: AccessorKey _} -> false
          _ -> true
        _, _ -> false
  numericKey _ = isNumeric 0 ty
    where
    isNumeric d t
      | d >= 16 = false
      | otherwise = case resolve defs t of
          TLiteral raw TString -> numericName (unquote raw)
          TTemplate "`${" [{ ty: inner, tail: "}`" }] -> isNumeric (d + 1) inner
          TUnion parts | not (A.null parts) -> A.all (isNumeric (d + 1)) parts
          other -> assignable defs other TNumber
  forInKey _ = case key of
    Identifier _ n -> Set.member n env.cold.forInVars && assignable defs (apparent defs ty) TString
    _ -> false
  iterator _ = case apparent defs ty of
    k@(TUnique _ _) -> sameType k Iterators.key
    _ -> false
  badIndex _ = invalid (diagnostic (first key) 2538 ("Type '" <> describeType ty <> "' cannot be used as an index type."))
  atNumber t = case ty of
    _ | iterator unit -> ok (Iterators.method "ArrayIterator" t)
    _ | numericKey unit || forInKey unit -> ok (optional strict t)
    TLiteral value TString | Just method <- Library.memberWith (resolve defs) (widen (apparent defs obj)) (unquote value) -> ok method
    _ | not (validKey (apparent defs ty)) -> badIndex unit
    _ -> invalid (diagnostic (first key) 7015 "Element implicitly has an 'any' type because index expression is not of type 'number'.")
