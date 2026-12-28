module Typurs.Check.Calls (call, callWith, invoke, expandRest, callSignatures, sharedSignatures, literalInputs, commonType, thenableArg) where

import Prelude
import Data.Array as A
import Data.Foldable (all, foldl)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing, maybe)
import Data.Traversable (traverse)
import Data.Tuple (Tuple(..))
import Typurs.Check.Async as Async
import Typurs.Check.Conditional as Conditional
import Typurs.Check.Generators as Generators
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.Check.Interpolation as Interpolation
import Typurs.Check.Template as Template
import Typurs.Check.Relation (Use(..), assignable, fieldsOf, fieldsOfMember, namedMemberField, intersect, mismatch, subtype, subtypeMismatch, failedRelation)
import Typurs.Check.Scope (Context, Typed, checkNames, fixedArgument)
import Typurs.Check.Structural (inferSignature, indexCoverage, readBound, unfoldForward)
import Typurs.Check.UnionSignatures as UnionSignatures
import Typurs.Check.Validation (argumentErrors, typeErrors, typeErrorsNoSuggest)
import Typurs.Check.Rest as Rest
import Typurs.Check.Spread (CallArguments, isSpread, iterableType, withArguments, spreadSlot, withoutUndefined)
import Typurs.Check.Types
import Typurs.Memo (reuseTypeValue, sameTypeRef)
import Typurs.Syntax (syntheticTuple, Mapped, Field, FieldKind(..), TypeArg, TypeParam, Diagnostic, Expr(..), Param, Type(..), Stmt(..))

-- Callback parameters reverse the direction of inference. Keep their
-- upper bounds separate until all ordinary arguments and returns have
-- contributed, so argument order cannot change which evidence wins.
type Candidates =
  { inputs :: Substitution
  , inputBounds :: Substitution
  , outputs :: Substitution
  , partialOutputs :: Substitution
  , shared :: Substitution
  , lowPriority :: Substitution
  , keyOwners :: Map.Map String (List Type)
  , alternatives :: List { name :: String, ty :: Type }
  }

initial :: Candidates
initial = { inputs: Map.empty, inputBounds: Map.empty, outputs: Map.empty, partialOutputs: Map.empty, shared: Map.empty, lowPriority: Map.empty, keyOwners: Map.empty, alternatives: Nil }

combine :: Definitions -> Candidates -> Substitution
combine defs table =
  let base = Map.union (Map.union table.outputs table.shared) table.lowPriority
      step acc (Tuple name input) = case Map.lookup name table.outputs of
        Just value ->
          let upper = fromMaybe input (Map.lookup name table.inputBounds)
          in if not (inferred value) && assignable defs value upper then acc else Map.insert name input acc
        Nothing -> Map.insert name input acc
  in foldl step base (Map.toUnfoldable table.inputs :: Array (Tuple String Type))

-- A contravariant bound wins if the covariant choice would invalidate
-- a second candidate, including candidates for a dependent parameter
-- (U extends T). Check these only when both directions contributed.
preferred :: Definitions -> Array TypeParam -> Candidates -> Substitution
preferred defs names table
  | Map.isEmpty table.inputs =
      let mergeShared out sh = if isAny sh || sameType sh TUnknown then out else fromMaybe out (commonType defs [out, sh])
      in Map.union (Map.unionWith mergeShared table.outputs table.shared) table.lowPriority
  | otherwise = foldl choose (combine defs table) names
  where
  check n value =
    let constrained param = case param.constraint of
          TNamed _ owner [] | owner == n -> case Map.lookup param.name table.outputs of
            Just candidate -> assignable defs candidate value && all (matches param.name value) table.alternatives
            Nothing -> true
          _ -> true
    in not (isAny value || sameType value TNever) && all (matches n value) table.alternatives && A.all constrained names
  matches key value candidate = candidate.name /= key || assignable defs candidate.ty value
  isEmptyObject t = case resolve defs t of
    TObject [] -> true
    _ -> false
  isNonEmptyObject t = case resolve defs t of
    TObject fs -> not (A.null fs)
    _ -> false
  choose acc p = case Map.lookup p.name table.inputs, Map.lookup p.name table.outputs of
    Just input, Just value ->
      let upper = fromMaybe input (Map.lookup p.name table.inputBounds)
      in if not (check p.name value) || not (assignable defs value upper)
            || (isEmptyObject value && isNonEmptyObject input && assignable defs value upper)
         then Map.insert p.name input acc
         else acc
    _, _ -> acc

-- A type contributed by a callback parameter is an upper bound. Widening
-- a literal beyond that bound would invalidate the very callback that
-- supplied it.
widenFor :: Definitions -> Candidates -> String -> Type -> Type
widenFor defs evidence name t@(TLiteral _ base) = case Map.lookup name evidence.inputs of
  Just input ->
    let upper = fromMaybe input (Map.lookup name evidence.inputBounds)
    in if not (assignable defs base upper) then t else base
  _ -> base
widenFor _ _ _ t = widen t

widenApproved :: Definitions -> Candidates -> String -> Type -> Type
widenApproved defs evidence name (TUnion ts) = union (map (widenFor defs evidence name) ts)
widenApproved defs evidence name t = widenFor defs evidence name t

primitiveConstraint :: Definitions -> Type -> Boolean
primitiveConstraint defs = go 0 []
  where
  stringMapping n =
    (n == "Uppercase" || n == "Lowercase" || n == "Capitalize" || n == "Uncapitalize")
      && not (memberDef n defs)
  go d seen ty
    | d >= 8 = false
    | otherwise = case resolve defs ty of
        TString -> true
        TNumber -> true
        TBigInt -> true
        TBoolean -> true
        TSymbol -> true
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnique _ _ -> true
        TTemplate _ _ -> true
        TKeyOf _ -> true
        TUnion ts ->
          let nonNull = A.filter (not <<< nullish) ts
          in not (A.null nonNull) && A.all (go (d + 1) seen) nonNull
        TIntersection ts -> A.any (go (d + 1) seen) ts
        TConditional _ _ _ yes no -> go (d + 1) seen yes || go (d + 1) seen no
        TNamed _ n [_] | stringMapping n -> true
        TNamed _ n []
          | not (A.elem n seen)
          , Just (Parameter bound) <- lookupDef n defs
          , not (inferred bound) -> go (d + 1) (A.cons n seen) bound
        TIndexed _ owner key -> case readBound resolve defs owner key of
          Just bound -> go (d + 1) seen bound
          Nothing -> false
        _ -> false

literalBase :: Type -> Maybe Type
literalBase (TLiteral _ base) = Just base
literalBase (TUnion ts) = case A.head ts of
  Just (TLiteral _ base) | A.all (matches base) ts -> Just base
  _ -> Nothing
  where
  matches base (TLiteral _ t) = sameType base t
  matches _ _ = false
literalBase _ = Nothing

-- Compare the substantive parts first, then restore null and undefined.
-- Distinct literals of one primitive family can form a union. Unrelated
-- types have no common candidate and retain ordinary applicability checks.
commonType :: Definitions -> Array Type -> Maybe Type
commonType defs types =
  if A.any isAny types then Just TAny else
  let pieces = map alternative types
      absent = A.concatMap _.absent pieces
  in case A.uncons (A.concatMap _.parts pieces) of
    Nothing -> Just (union absent)
    Just {head, tail} -> map (\base -> union (A.cons base absent)) (foldl merge (Just head) tail)
  where
  alternative input =
    let strip ts =
          let split = A.partition nullish ts
          in { parts: if A.null split.no then [] else [union split.no], absent: split.yes }
    in case input of
      TUnion ts -> strip ts
      t | nullish t -> { parts: [], absent: [t] }
      t -> case resolve defs t of
        TUnion ts | A.any nullish ts -> strip ts
        _ -> { parts: [t], absent: [] }
  enumOwnerOf = case _ of
    TEnumMember e _ _ _ -> Just e
    TUnion ts -> case A.head ts of
      Just (TEnumMember e _ _ _) | A.all (\t -> case t of
        TEnumMember e' _ _ _ -> e' == e
        _ -> false) ts -> Just e
      _ -> Nothing
    _ -> Nothing
  merge Nothing y | isAny y = Just TAny
  merge Nothing _ = Nothing
  merge (Just x) y
    | isAny x || isAny y = Just TAny
    | sameType x y = Just x
    | Just a <- literalBase x, Just b <- literalBase y, sameType a b = Just (union [x,y])
    | Just e1 <- enumOwnerOf x, Just e2 <- enumOwnerOf y, e1 == e2 = Just (union [x, y])
    | Just a <- literalBase x, TEnumMember _ _ _ base <- y, sameType a base = Just base
    | TEnumMember _ _ _ base <- x, Just b <- literalBase y, sameType base b = Just base
    | assignable defs y x = Just x
    | assignable defs x y = Just y
    | otherwise = Nothing

-- An alias whose body is one of its own parameters preserves the caller's
-- type argument. Keep that symbol visible to both candidate collection
-- and contextual typing, before ordinary alias resolution erases it.
identityArgument :: Definitions -> String -> Array TypeArg -> Maybe Type
identityArgument defs alias args
  | not (A.null args), Just (AliasBody ps body@(TNamed _ _ _) _ _ _) <- lookupDef alias defs
  , Just selected <- identityPosition defs 32 ps body, Just arg <- A.index args selected.index = Just arg.ty
  | otherwise = Nothing
-- Follow forwarding declarations by parameter position. The inner
-- parameter names are local to that declaration. Share one expansion
-- budget across both the alias body and its selected argument.
identityPosition :: Definitions -> Int -> Array TypeParam -> Type -> Maybe { index :: Int, fuel :: Int }
identityPosition _ fuel params (TNamed _ key []) =
  map (\index -> { index, fuel }) (A.findIndex (\p -> p.name == key) params)
identityPosition defs fuel params (TNamed _ next inputs)
  | fuel > 0, Just (AliasBody ps body _ _ _) <- lookupDef next defs = do
      selected <- identityPosition defs (fuel - 1) ps body
      input <- A.index inputs selected.index
      identityPosition defs selected.fuel params input.ty
identityPosition _ _ _ _ = Nothing

nullish :: Type -> Boolean
nullish TNull = true
nullish TUndefined = true
nullish _ = false

-- A nullable context can still provide the type arguments of a
-- structured return. Keep competing alternatives separate and check
-- the final call against the original context.
resultContext :: Definitions -> Type -> Type
resultContext defs expected = case expected of
  TUnion ts -> select ts
  TNamed _ n _ | Just (AliasBody _ _ _ _ _) <- lookupDef n defs
    , TUnion ts <- resolve defs expected -> select ts
  _ -> expected
  where
  select ts = case A.filter (not <<< nullish) ts of
    [one] -> one
    _ -> expected

thenableArg :: Definitions -> Type -> Maybe Type
thenableArg d = case _ of
  TNamed _ n [u]
    | Async.recognized n || n == "Thenable" || n == "#global#Thenable" || n == "#global#PromiseLike" || n == "#global#Promise" -> Just u.ty
    | Just (AliasBody [tp] body _ _ _) <- Map.lookup n d ->
        let hasPromiseLike = case _ of
              TNamed _ k [a] | (Async.recognized k || k == "#global#PromiseLike" || k == "#global#Promise") && sameType a.ty (TNamed (-1) tp.name []) -> true
              TIntersection ps -> A.any hasPromiseLike ps
              _ -> false
        in if hasPromiseLike body then Just u.ty else Nothing
  _ -> Nothing

-- A union may contain the returned constructor alongside structurally
-- related alternatives. Collect all their evidence to avoid choosing
-- just one instantiation when a shared property has conflicting types.
resultEvidence :: Definitions -> Array TypeParam -> Type -> Type -> Substitution
resultEvidence defs names result expected =
  if inferred expected || isAny expected then Map.empty
  else
    let context = resultContext defs expected
        collect ty = Map.filter (not <<< inferred) (combine defs (inferFromResult defs names result ty initial))
        merge x y = union [x, y]
        arrayArm arm = case resolve defs arm of
          a@(TArray _) -> Just a
          a@(TReadonlyArray _) -> Just a
          a@(TTuple _ _) -> Just a
          other -> map TArray (Generators.sourceElement defs other)
        unwrapTargetArm arm = case arm of
          TNamed _ "NoInfer" [inner] | isBuiltinDef defs "NoInfer" -> unwrapTargetArm inner.ty
          TNamed _ "Partial" [inner] | isBuiltinDef defs "Partial" -> unwrapTargetArm inner.ty
          TNamed _ "Readonly" [inner] | isBuiltinDef defs "Readonly" -> unwrapTargetArm inner.ty
          _ -> arm
    in case result of
      TArray _ -> case resolve defs context of
        TUnion arms -> case A.mapMaybe arrayArm arms of
          [] -> collect context
          [only] -> collect only
          _ -> Map.empty
        other -> case arrayArm other of
          Just matched -> collect matched
          Nothing -> collect context
      TReadonlyArray _ -> case resolve defs context of
        TUnion arms -> case A.mapMaybe arrayArm arms of
          [] -> collect context
          [only] -> collect only
          _ -> Map.empty
        other -> case arrayArm other of
          Just matched -> collect matched
          Nothing -> collect context
      TNamed _ name args | not (A.null args), TUnion arms <- resolve defs context ->
        let baseResult = fromMaybe result (unfoldForward defs [] result)
            baseName = case baseResult of
              TNamed _ u _ -> u
              _ -> name
            matches arm = case fromMaybe arm (unfoldForward defs [] arm) of
              TNamed _ n inputs ->
                let sameName = n == name || n == baseName
                      || (Async.recognized name && (Async.recognized n || isJust (thenableArg defs arm)))
                      || (name == "Map" && n == "ReadonlyMap")
                      || (name == "Set" && n == "ReadonlySet")
                    padded = case lookupDef n defs of
                      Just (AliasBody params _ _ _ _) -> A.length inputs >= minimumArity params && A.length params == A.length args
                      _ -> false
                in sameName && (A.length inputs == A.length args || padded)
              TIntersection parts -> A.any matches parts
              _ -> false
            isCollectionOrAsync = Async.recognized name || name == "Map" || name == "ReadonlyMap" || name == "Set" || name == "ReadonlySet"
            isNonNullishArm a = case resolve defs a of
              TNull -> false
              TUndefined -> false
              TVoid -> false
              _ -> true
            collectMatched arm = case thenableArg defs arm of
              Just inner | Async.recognized name, [a] <- args ->
                collect (TNamed (-1) "PromiseLike" [{ at: a.at, ty: inner }])
              _ -> collect arm
        in if isCollectionOrAsync && A.any matches arms then
             foldl (Map.unionWith merge) Map.empty (map collectMatched (A.filter matches arms))
           else if A.any matches arms then
             foldl (Map.unionWith merge) Map.empty (map collectMatched (A.filter isNonNullishArm arms))
           else
             let unwrappedArms = map unwrapTargetArm arms
                 resolvedArms = map (\a -> case a of
                   TNamed _ _ _ -> resolve defs a
                   _ -> a) unwrappedArms
             in if A.any matches unwrappedArms then foldl (Map.unionWith merge) Map.empty (map collectMatched (A.filter matches unwrappedArms))
                else if A.any matches resolvedArms then foldl (Map.unionWith merge) Map.empty (map collectMatched (A.filter matches resolvedArms))
                else collect context
      _ -> collect context

inferFrom :: Definitions -> Array TypeParam -> Type -> Type -> Candidates -> Candidates
inferFrom defs names = inferAt defs names Nothing

inferFromResult :: Definitions -> Array TypeParam -> Type -> Type -> Candidates -> Candidates
inferFromResult defs names = inferScopedWith true defs names Nothing [] false 0 []

-- A whole-owner occurrence couples the per-key templates. Such a
-- template can infer other parameters directly (for example a callback
-- that receives both a context and the complete object).
usesOwner :: String -> String -> Type -> Boolean
usesOwner owner key = go
  where
  go = case _ of
    TIndexed _ (TNamed _ n []) (TNamed _ k []) | n == owner && k == key -> false
    TIndexed _ base index -> go base || go index
    TNamed _ n args -> n == owner || A.any (go <<< _.ty) args
    TFunction ns ps ret -> not (A.any (\p -> p.name == owner) ns)
      && (A.any (go <<< _.ty) ps || go ret)
    TObject fs -> A.any (go <<< _.ty) fs
    TArray t -> go t
    TReadonlyArray t -> go t
    TTuple _ ts -> A.any go ts
    TUnion ts -> A.any go ts
    TIntersection ts -> A.any go ts
    TConditional _ probe bound yes no -> go probe || go bound || go yes || go no
    TMapped m -> go m.keys || go m.rename || go m.value
    TKeyOf base -> go base
    TTemplate _ ps -> A.any (go <<< _.ty) ps
    _ -> false

-- Preserve the open owner while following aliases. Resolving the
-- whole type here could materialize the map before it has any keys.
mappedAlias :: Definitions -> String -> Array TypeArg -> Maybe Type
mappedAlias defs = go []
  where
  go _ n [arg]
    | (n == "Partial" || n == "Required" || n == "Readonly") && isBuiltinDef defs n =
        Just (TMapped
          { at: -1, name: "P", keys: TKeyOf arg.ty, rename: TInfer, renameAt: -1
          , value: TIndexed (-1) arg.ty (TNamed (-1) "P" [])
          , readonly: if n == "Readonly" then "readonly" else ""
          , optional: if n == "Partial" then "?" else if n == "Required" then "-?" else "" })
  go path n args
    | not (A.elem n path)
    , Just (AliasBody ps body _ _ _) <- lookupDef n defs =
        let apply = substitute (instantiate ps (map _.ty args))
        in case body of
          TMapped _ -> Just (apply body)
          TNamed _ next inputs | not (A.null inputs) ->
            go (A.cons n path) next (map (\arg -> arg { ty = apply arg.ty }) inputs)
          _ -> Nothing
    | otherwise = Nothing

-- An array literal passed to a homomorphic map supplies one inference
-- site per position. Expand a declared map before resolving its still
-- unknown owner, and leave key remapping to ordinary inference.
mappedOwner :: Definitions -> Array TypeParam -> Type -> Maybe TypeParam
mappedOwner defs names input =
  let template = case input of
        TNamed _ n args | Just body <- mappedAlias defs n args -> body
        t -> t
  in case template of
    TMapped m | inferred m.rename, TKeyOf (TNamed _ n []) <- m.keys ->
      A.find (\p -> p.name == n) names
    _ -> Nothing

-- Separate maps may contribute different properties of the same
-- tuple element. Reunite their instantiated contexts by position only
-- when the arities are fixed and agree.
mappedIntersection :: Definitions -> Array TypeParam -> Type -> Boolean
mappedIntersection defs names (TIntersection parts) =
  not (A.null parts) && A.length (A.mapMaybe (mappedOwner defs names) parts) == A.length parts
mappedIntersection _ _ _ = false

fixedTuple :: Definitions -> Type -> Maybe (Array Type)
fixedTuple defs t = case resolve defs t of
  TTuple _ xs | not (A.any (\x -> restSlot x || optionalSlot x) xs) -> Just xs
  _ -> Nothing

tupleIntersection :: Definitions -> Array Type -> Maybe Type
tupleIntersection defs parts = do
  rows <- traverse (fixedTuple defs) parts
  { head, tail } <- A.uncons rows
  let joint i _ = intersect defs (A.mapMaybe (\row -> A.index row i) rows)
  if A.all (\row -> A.length row == A.length head) tail then
    Just (syntheticTuple false (A.mapWithIndex joint head))
  else Nothing

-- Identity maps preserve the input candidate, including an
-- indexed projection nested in a reverse mapped property.
identityMap :: Mapped -> Boolean
identityMap m = case m.keys, m.value of
  TKeyOf owner, TIndexed _ item (TNamed _ k []) ->
    inferred m.rename && m.optional == "" && m.readonly == "" &&
      k == m.name && sameType owner item
  _, _ -> false

-- A conditional may expose a homomorphic map on one path and its
-- unwrapped owner on another. The latter is stronger evidence for
-- the owner than a reverse mapping of the individual members. Follow
-- result arms only, leaving the map value closed until a member occurs.
type ConditionalMap = { owner :: Type, value :: Type, slots :: Array (Array Type) }

conditionalMap :: Definitions -> Type -> Maybe ConditionalMap
conditionalMap defs target =
  let -- Sharing a budget across both branches bounds diamonds of
      -- repeated aliases. Fall back without using a partial result.
      arms _ Nil found = found
      arms fuel _ _ | fuel <= 0 = []
      arms fuel (Cons { path, ty } restTypes) found = case ty of
        TNamed _ n args | not (A.null args || A.elem n path)
          , Just (AliasBody ps body _ _ _) <- lookupDef n defs ->
            let next = substitute (instantiate ps (map _.ty args)) body
            in arms (fuel - 1) (Cons { path: A.cons n path, ty: next } restTypes) found
        TConditional binder input bound yes no | not (hasInference bound) ->
          let branch t = { path, ty: if binder == "" then t else substitute (Map.singleton binder input) t }
          in arms (fuel - 1) (Cons (branch yes) (Cons (branch no) restTypes)) found
        _ -> arms (fuel - 1) restTypes (A.cons ty found)
      results = arms 64 (Cons { path: [], ty: target } Nil) []
      slots = A.mapMaybe tuple results
      mapped (TMapped m) | inferred m.rename, TKeyOf owner <- m.keys
        , identityMap m || A.any (sameType owner) results =
          Just { owner, value: m.value, slots }
      mapped _ = Nothing
      tuple (TTuple _ ts) = Just ts
      tuple _ = Nothing
  in if A.null slots then Nothing
     else case A.mapMaybe mapped results of
       [one] -> Just one
       _ -> Nothing

hasTypeParam :: Array TypeParam -> String -> Boolean
hasTypeParam names target = go 0
  where
  n = A.length names
  go i
    | i >= n = false
    | otherwise = case A.index names i of
        Just p -> p.name == target || go (i + 1)
        Nothing -> false

conditionalOwner :: Definitions -> Array TypeParam -> Type -> Maybe { name :: String, plan :: ConditionalMap }
conditionalOwner defs names ty = case ty of
  TNamed _ key args | not (A.null args), Just (AliasBody _ body _ _ _) <- lookupDef key defs ->
    case body of
      TConditional _ _ _ _ _ -> find unit
      TNamed _ _ inputs | not (A.null inputs) -> find unit
      _ -> Nothing
  TConditional _ _ _ _ _ -> find unit
  _ -> Nothing
  where
  find _ = case conditionalMap defs ty of
    Just plan | TNamed _ name [] <- plan.owner, hasTypeParam names name -> Just { name, plan }
    _ -> Nothing

-- Infer the single free owner of a restricted domain. The other
-- constituents still filter the instantiated map at applicability.
inferenceDomain :: Array TypeParam -> Type -> Type
inferenceDomain names t@(TIntersection parts) =
  let free (TKeyOf (TNamed _ n [])) = hasTypeParam names n
      free _ = false
  in case A.filter free parts of
    [one] -> one
    _ -> t
inferenceDomain _ t = t

-- Only an unwrapped parameter can capture the part of an
-- intersection left over after matching its declared constituents.
freeParameter :: Array TypeParam -> Type -> Boolean
freeParameter names (TNamed _ key []) = hasTypeParam names key
freeParameter _ _ = false

-- A signature whose type parameters cannot be lifted (including
-- the last overload) must supply one complete tuple. Project its
-- local variables to their bounds before collecting evidence.
variadicSource :: Array TypeParam -> Type -> Type -> Type
variadicSource names (TFunction [] ps _) (TFunction ms qs ret)
  | not (A.null ms), Just tail <- A.last ps, tail.rest, freeParameter names tail.ty =
      substitute (signatureBounds ms) (TFunction [] qs ret)
variadicSource _ _ source = source

-- Reverse inference for { [K in keyof T]: Wrapper<T[K]> } runs the
-- ordinary inference algorithm on Wrapper<T[K]> for each source member.
-- Only this projection contributes to that member's candidate. Unrelated
-- type variables and other occurrences of T are checked at applicability.
inferAt :: Definitions -> Array TypeParam -> Maybe String -> Type -> Type -> Candidates -> Candidates
inferAt defs names projection = inferScopedWith false defs names projection [] false 0 []

inferScoped :: Definitions -> Array TypeParam -> Maybe String -> Array String -> Boolean -> Int ->
  Array { pattern :: String, actual :: String } -> Type -> Type -> Candidates -> Candidates
inferScoped defs names projection locals = inferScopedWith false defs names projection locals

inferScopedWith :: Boolean -> Definitions -> Array TypeParam -> Maybe String -> Array String -> Boolean -> Int ->
  Array { pattern :: String, actual :: String } -> Type -> Type -> Candidates -> Candidates
inferScopedWith forResult defs names projection locals = go
  where
  mentionsParam =
    if A.null names then const false
    else if A.length names == 1 then case A.head names of
      Just p -> mayReferTo (_ == p.name)
      Nothing -> const false
    else mayReferTo (hasTypeParam names)
  narrowBound name bound table =
    if inferred bound then table
    else
      let narrower old = assignable defs bound old && not (assignable defs old bound)
      in case Map.lookup name table.inputBounds of
        Just old | not (narrower old) -> table
        _ -> table { inputBounds = Map.insert name bound table.inputBounds }
  capture contra name actual table
    | not (A.null locals) && mayReferTo (\n -> A.elem n locals) actual = table
    | contra =
      let narrower old = assignable defs actual old && not (assignable defs old actual)
          withBound = narrowBound name actual table
      in case Map.lookup name withBound.inputs of
        _ | inferred actual -> withBound
        Just old | not (narrower old) -> withBound
        _ -> withBound { inputs = Map.insert name actual withBound.inputs }
    | otherwise = case Map.lookup name table.outputs of
      Nothing -> table { outputs = Map.insert name actual table.outputs }
      Just old | TNever <- resolve defs old, not (sameType actual TNever) ->
        table { outputs = Map.insert name actual table.outputs }
      Just old | nullish actual ->
        table { outputs = Map.insert name (union [old, actual]) table.outputs }
      Just old | allNullish old && not (nullish actual) ->
        table { outputs = Map.insert name (union [actual, old]) table.outputs }
      Just old | Just base <- literalBase old
        , Just p <- A.find (\v -> v.name == name) names
        , p.modifier == "const" || (not (inferred p.constraint) && primitiveConstraint defs p.constraint)
        , Just combined <- collectLiterals base old actual ->
          table { outputs = Map.insert name combined table.outputs }
      _ -> table { alternatives = Cons {name, ty: actual} table.alternatives }
    where
    allNullish (TUnion ts) = not (A.null ts) && A.all nullish ts
    allNullish t = nullish t

  isAmbientStdIterable d = case Map.lookup "Iterable" d of
    Nothing -> true
    Just (AliasBody _ _ _ level _) -> level < 0
    _ -> false

  unwrapThenableArm d depth' arm
    | depth' >= 16 = arm
    | otherwise = case arm of
        TNamed _ kind [a] | Async.recognized kind -> unwrapThenableArm d (depth' + 1) a.ty
        _ | Just a <- thenableArg d arm -> unwrapThenableArm d (depth' + 1) a
        TUnion arms -> union (map (unwrapThenableArm d (depth' + 1)) arms)
        _ -> case resolve d arm of
          TNamed _ kind [a] | Async.recognized kind -> unwrapThenableArm d (depth' + 1) a.ty
          TIntersection parts | Just a <- A.findMap (\p -> case p of
            TNamed _ kind [x] | Async.recognized kind -> Just x.ty
            _ -> case resolve d p of
              TNamed _ kind [x] | Async.recognized kind -> Just x.ty
              _ -> Nothing) parts -> unwrapThenableArm d (depth' + 1) a
          TUnion arms -> union (map (unwrapThenableArm d (depth' + 1)) arms)
          _ -> arm

  -- A constrained type parameter can receive evidence from several
  -- properties or arguments. Keep distinct literals of one primitive
  -- family together. A wider candidate subsumes them all.
  collectLiterals base old actual = case literalBase actual of
    Just kind | sameType base kind -> case union [old, actual] of
      TUnion _ | TBoolean <- base -> Just TBoolean
      combined -> Just combined
    _ | primitiveConstraint defs actual && sameType base actual -> Just actual
    _ -> Nothing

  -- A literal argument for keyof T describes required keys, with no
  -- evidence about their values. Keys in one union describe one object.
  -- Independent arguments impose separate bounds on the same owner.
  keyOwner key = case resolve defs key of
    TString -> Just (recordType identity TString (TObject []))
    t@(TLiteral _ TString) -> Just (recordType identity t TAny)
    t@(TUnion choices) | A.all stringKey choices -> Just (recordType identity t TAny)
    _ -> Nothing
  stringKey (TLiteral _ TString) = true
  stringKey _ = false
  arrayLikeElement d ty = case resolve d ty of
    TString -> Just TString
    TArray e -> Just e
    TReadonlyArray e -> Just e
    TTuple _ ts -> Just (tupleElement ts)
    TObject fs -> map _.ty (indexField (resolve d) TNumber fs)
    TIntersection _ -> fieldsOf d ty >>= indexField (resolve d) TNumber <#> _.ty
    TUnion arms -> case A.mapMaybe (arrayLikeElement d) arms of
      [] -> Nothing
      es -> Just (union es)
    _ -> Nothing
  iterableOrArrayLikeElement d ty =
    let one arm = case Generators.sourceElement d arm of
          Just e -> Just e
          Nothing -> arrayLikeElement d arm
    in case resolve d ty of
      TUnion arms -> case A.mapMaybe one arms of
        [] -> Nothing
        es -> Just (union es)
      other -> one other

  inferKeys n obj table =
    let keys = keyType (resolve defs) obj
        allKeys = case Map.lookup n table.lowPriority of
          Nothing -> keys
          Just prev -> union [prev, keys]
    in table { lowPriority = Map.insert n allKeys table.lowPriority }

  isLeafNoParam = case _ of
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
    TNonPrimitive -> true
    TNonNullUnknown -> true
    TEnumMember _ _ _ _ -> true
    _ -> false

  go contra depth active pattern actual table
    | depth > 64 = table
    | isLeafNoParam pattern = table
    | depth <= 8
    , (case pattern of
         TNamed _ _ [] -> false
         _ -> not (mentionsParam pattern)) = table
    | otherwise = case pattern, actual of
        -- A parameter behind the intrinsic still participates in
        -- contextual checking after the other candidates are collected.
        TNamed _ "NoInfer" [_], _ | Library.isLibrary pattern || isBuiltinDef defs "NoInfer" -> table
        TNamed _ name [], _ | Nothing <- projection, hasTypeParam names name ->
          capture contra name actual table
        TIndexed _ (TNamed _ base []) (TNamed _ key []), _
          | Just k <- projection, key == k, hasTypeParam names base ->
              capture contra base actual table
        TKeyOf (TNamed _ n []), _ | not contra, Nothing <- projection
          , hasTypeParam names n
          , Just bound <- keyOwner actual ->
            let previous = fromMaybe Nil (Map.lookup n table.keyOwners)
            in table { keyOwners = Map.insert n (Cons bound previous) table.keyOwners }
        -- A deferred lookup retains both inference candidates. A reduced
        -- value no longer identifies either the original object or its key.
        TIndexed _ owner key, TIndexed _ source index | Nothing <- projection ->
          let step = go contra (depth + 1) active
          in step key index (step owner source table)
        -- An impossible branch supplies no evidence. Check the key
        -- condition on the fully instantiated map at applicability.
        TConditional binder check _ yes TNever, _
          | isJust projection || (not contra && (sameType yes check || (binder /= "" && sameType yes (TNamed (-1) binder [])))) ->
            let branch = if binder /= "" then substitute (Map.singleton binder check) yes else yes
            in go contra (depth + 1) active branch actual table
        TConditional binder check _ TNever no, _
          | isJust projection || (not contra && (sameType no check || (binder /= "" && sameType no (TNamed (-1) binder [])))) ->
            let branch = if binder /= "" then substitute (Map.singleton binder check) no else no
            in go contra (depth + 1) active branch actual table
        TNamed _ alias [t, _], _
          | (alias == "Extract" || alias == "Exclude") && not (memberDef alias defs)
          , not contra, Nothing <- projection ->
            go contra (depth + 1) active t.ty actual table
        TConditional b1 p1 _ y1 n1, TConditional b2 p2 _ y2 n2
          | depth < 16, not contra ->
            let s1 = if b1 == "" then Map.empty else Map.singleton b1 p1
                s2 = if b2 == "" then Map.empty else Map.singleton b2 p2
                t0 = go contra (depth + 1) active p1 p2 table
                t1 = go contra (depth + 1) active (substitute s1 y1) (substitute s2 y2) t0
            in go contra (depth + 1) active (substitute s1 n1) (substitute s2 n2) t1
        -- For an open key test both branches are inference sites.
        -- The instantiated condition chooses the applicable shape
        -- only after the argument has contributed its fields.
        TConditional _ _ bound yes no, TObject _
          | Nothing <- projection, not contra, openKeys bound, not (hasInference bound) ->
            let step branch = go contra (depth + 1) active branch actual
            in step no (step yes table)
        TConditional binder check bound yes no, _
          | depth < 16, not contra, not (hasInference bound) ->
            let scope = if binder == "" then Map.empty else Map.singleton binder check
                bYes = substitute scope yes
                bNo = substitute scope no
                usesFree t = A.any (\p -> usesOwner p.name "" t) names
                t1 = if usesFree bYes then go contra (depth + 1) active bYes actual table else table
            in if usesFree bNo then go contra (depth + 1) active bNo actual t1 else t1
        -- For T & Shape, an exact source match to Shape leaves
        -- nothing to infer for T. Extra members and different property
        -- modifiers still contribute the source as a separate candidate.
        TIntersection parts, _ | A.any naked parts
          , TObject fields <- resolve defs actual
          , A.any (\part -> not (naked part) && sameShape fields part) parts -> table
        -- Every constituent constrains the same argument. In particular
        -- a free type parameter can capture fields beyond a fixed shape.
        TIntersection parts, _ ->
          foldl (\m part -> go contra (depth + 1) active part actual m) table parts
        -- A conditional reverse map with a direct owner candidate
        -- retains the whole tuple or object, including callback results.
        _, _ | not contra, Nothing <- projection
          , Just owner <- conditionalOwner defs names pattern ->
            capture false owner.name actual table
        -- Reverse an identity map using the whole source. For a map over
        -- a key parameter, collect keys from every argument independently
        -- and combine them before contextual checking.
        TNamed _ "Pick" [_, key], _ | not contra, Nothing <- projection
          , isBuiltinDef defs "Pick", TNamed _ n [] <- key.ty, hasTypeParam names n
          , obj@(TObject _) <- resolve defs actual -> inferKeys n obj table
        -- Identity aliases can expose a naked inference variable.
        -- Its name belongs to the signature, not the caller's scope.
        TNamed _ alias args, _ | Just ty <- identityArgument defs alias args ->
            go contra (depth + 1) active ty actual table
        TNamed _ alias args, _ | Just _ <- projection
          , Just (AliasBody params (TMapped m) _ _ _) <- lookupDef alias defs
          , identityMap m, TKeyOf owner <- m.keys ->
            go contra (depth + 1) active (substitute (instantiate params (map _.ty args)) owner) actual table
        TNamed _ alias args, _ | Nothing <- projection
          , not (sameNamedConstructor pattern actual)
          , Just body <- mappedAlias defs alias args ->
            go contra (depth + 1) active body actual table
        TMapped m, _ | Nothing <- projection, inferred m.rename -> case inferenceDomain names m.keys, m.value of
          TKeyOf owner@(TNamed _ n []), TIndexed _ (TNamed _ base []) (TNamed _ key [])
            | n == base && key == m.name && not contra ->
              if m.optional == "?" && hasTypeParam names n then
                let mergePartial old new = fromMaybe old (commonType defs [old, new])
                in table { partialOutputs = Map.insertWith mergePartial n actual table.partialOutputs }
              else go contra (depth + 1) active owner actual table
          TKeyOf owner@(TNamed _ n []), _ | not contra
            , Just param <- A.find (\p -> p.name == n) names ->
              let projDefs = Map.insert m.name (Parameter TInfer) (parameters defs [param])
                  projectMember ty =
                    let evidence = inferScopedWith forResult projDefs [param] (Just m.name) [] false 0 [] m.value ty initial
                    in Map.lookup n (combine defs evidence)
                  -- Labels and optionality belong to the tuple, not
                  -- to the mapped value at that position.
                  projectSlot (TSlot at label opt spread ty) =
                    let value = case ty of
                          TArray t | spread -> map TArray (projectMember t)
                          TReadonlyArray t | spread -> map TReadonlyArray (projectMember t)
                          _ -> projectMember ty
                    in map (TSlot at label opt spread) value
                  projectSlot t = projectMember t
                  captureOwner t acc =
                    if m.optional == "?" then
                      let mergePartial old new = fromMaybe old (commonType defs [old, new])
                      in acc { partialOutputs = Map.insertWith mergePartial n t acc.partialOutputs }
                    else go contra (depth + 1) active owner t acc
                  collect acc f = go contra (depth + 1) active m.value f.ty acc
                  fromResolved acc resolved = case resolved of
                    TObject fields ->
                      let hasProjection = mayReferTo (_ == n) m.value && mayReferTo (_ == m.name) m.value
                          usesMapper = hasProjection || mayReferTo (_ == m.name) m.value
                          mappedMemberMatch d pat ty
                            | d >= 6 = false
                            | otherwise = shapeMatches pat ty || case inferencePattern projDefs pat, resolve defs ty of
                                _, TUnion srcArms -> A.any (\s -> mappedMemberMatch (d + 1) pat s) srcArms
                                TConditional _ _ _ yes no, _ -> mappedMemberMatch (d + 1) yes ty || mappedMemberMatch (d + 1) no ty
                                TObject ps, TObject fs ->
                                  not (A.null fs) && A.any (\f -> isNamed f && isJust (fieldNamed f.name ps)) fs
                                TTuple _ _, TTuple _ _ -> true
                                TTuple _ _, TArray _ -> true
                                TTuple _ _, TReadonlyArray _ -> true
                                TUnion arms, _ -> A.any (\a -> mappedMemberMatch (d + 1) a ty) arms
                                TIntersection arms, _ -> A.any (\a -> mappedMemberMatch (d + 1) a ty) arms
                                TLiteral a _, TLiteral b _ -> a == b
                                _, _ -> false
                          results = if hasProjection then map (\f -> { f, mb: projectMember f.ty }) fields
                                    else if usesMapper then map (\f -> { f, mb: Nothing }) fields
                                    else []
                          anyHit = usesMapper && A.any (\r -> isJust r.mb || (not forResult && mappedMemberMatch 0 m.value r.f.ty)) results
                      in if not anyHit then acc
                         else
                           let members = map (\r -> r.f { ty = fromMaybe TUnknown r.mb }) results
                               inferredOwner = captureOwner (TObject members) acc
                           in if A.length names > 1 && usesOwner n m.name m.value
                                then foldl collect inferredOwner fields
                                else inferredOwner
                    TIntersection _ | Just fields <- fieldsOf defs resolved ->
                      fromResolved acc (TObject fields)
                    TTuple info ts ->
                      let results = map projectSlot ts
                      in if A.any isJust results
                         then captureOwner (TTuple info (A.zipWith (\orig mb -> fromMaybe TUnknown mb) ts results)) acc
                         else acc
                    TArray t -> case projectMember t of
                      Just elem -> captureOwner (TArray elem) acc
                      Nothing -> acc
                    TReadonlyArray t -> case projectMember t of
                      Just elem -> captureOwner (TReadonlyArray elem) acc
                      Nothing -> acc
                    TUnion arms ->
                      let nonNull = A.filter (not <<< nullish) arms
                      in if A.length nonNull >= 2 then
                           let perArm = map (\arm -> fromResolved initial (resolve defs arm)) nonNull
                               outs = A.mapMaybe (\sub -> Map.lookup n sub.outputs) perArm
                           in if A.length outs >= 2 then capture false n (union outs) acc
                              else foldl fromResolved acc (map (resolve defs) nonNull)
                         else foldl fromResolved acc (map (resolve defs) nonNull)
                    _ -> structural contra (depth + 1) active pattern actual acc
              in fromResolved table (resolve defs actual)
          TNamed _ n [], _ | not contra && hasTypeParam names n
            , obj@(TObject _) <- resolve defs actual ->
              inferKeys n obj table
          _, _ -> structural contra (depth + 1) active pattern actual table
        -- A type query denotes a value in the declaration's lexical
        -- environment. Its methods may bind their own variables with
        -- the same spelling as ours, or take the receiver recursively.
        -- It constrains applicability but supplies no free type variables
        -- of this signature. Explicit instantiations have their own AST.
        TQuery _ _ _, _ -> table
        -- Infer the free part of an optional input. Remove only the
        -- alternatives explicitly present in the parameter type.
        -- On a contravariant naked type parameter (e.g. `x: T | undefined`),
        -- keep the stripped candidate in `inputs` while retaining the
        -- unstripped `actual` in `inputBounds` so covariant `T = S | undefined`
        -- still satisfies `T | undefined <: S | undefined`.
        TUnion parts, _ | [candidate] <- A.filter (not <<< nullish) parts ->
          let stripped = case actual of
                TUnion ts -> without parts ts
                TNamed _ _ _ -> case resolve defs actual of
                  TUnion ts -> without parts ts
                  _ -> actual
                _ -> actual
          in case contra, projection, candidate of
               true, Nothing, TNamed _ name []
                 | not (A.elem name locals), hasTypeParam names name ->
                   if not (A.null locals) && (mayReferTo (\n -> A.elem n locals) stripped || mayReferTo (\n -> A.elem n locals) actual)
                   then table
                   else
                     let narrower old = assignable defs stripped old && not (assignable defs old stripped)
                         withBound = narrowBound name actual table
                     in case Map.lookup name withBound.inputs of
                       _ | inferred stripped -> withBound
                       Just old | not (narrower old) -> withBound
                       _ -> withBound { inputs = Map.insert name stripped withBound.inputs }
               _, _, _ -> go contra (depth + 1) active candidate stripped table
        -- Array and string values implement Iterable through a symbol
        -- method, which isn't an ordinary property of their source types.
        TNamed pos "Iterable" [x], _
          | (pos == -2 || isAmbientStdIterable defs)
          , Just item <- Generators.sourceElement defs actual ->
            go contra (depth + 1) active x.ty item table
        TNamed _ "ArrayLike" [x], _
          | Just item <- arrayLikeElement defs actual ->
            go contra (depth + 1) active x.ty item table
        TUnion [TNamed pos "Iterable" xs, TNamed _ "ArrayLike" ys], _
          | (pos == -2 || isAmbientStdIterable defs)
          , Just x <- A.head xs, Just y <- A.head ys, sameType x.ty y.ty
          , Just item <- iterableOrArrayLikeElement defs actual ->
            go contra (depth + 1) active x.ty item table
        TUnion [TNamed _ "ArrayLike" ys, TNamed pos "Iterable" xs], _
          | (pos == -2 || isAmbientStdIterable defs)
          , Just x <- A.head xs, Just y <- A.head ys, sameType x.ty y.ty
          , Just item <- iterableOrArrayLikeElement defs actual ->
            go contra (depth + 1) active x.ty item table
        -- Iterator helpers infer from the yield type of either
        -- protocol, not from the return or resumption type.
        TUnion [TNamed (-2) "Iterator" xs, TNamed (-2) "Iterable" ys], _
          | Just x <- A.head xs, Just y <- A.head ys, sameType x.ty y.ty
          , Just item <- Generators.sourceElement defs actual ->
            go contra (depth + 1) active x.ty item table
        -- A promise input accepts the value itself or a thenable. Infer
        -- its inner argument when a promise or union of promises is supplied.
        TUnion [p, thenable], _ | Just u <- thenableArg defs thenable, render p == render u ->
          let candidate = unwrapThenableArm defs 0 actual
          in go contra (depth + 1) active p candidate table
        TUnion [thenable, p], _ | Just u <- thenableArg defs thenable, render p == render u ->
          let candidate = unwrapThenableArm defs 0 actual
          in go contra (depth + 1) active p candidate table
        -- A structured alternative supplies stronger evidence than a
        -- naked variable. For a union of values and containers, infer
        -- from the containers first, then check every original arm
        -- against the resulting parameter at applicability.
        TUnion rawParts, _ | not contra, Nothing <- projection
          , parts <- if A.any naked rawParts || A.any (\arm -> case arm of
              TNamed _ n args -> not (A.null args) && memberDef n defs
              _ -> false) rawParts
            then A.concatMap (\arm -> case arm of
              TNamed _ _ _ | not (naked arm), TUnion expanded <- inferencePattern defs arm -> expanded
              _ -> [arm]) rawParts
            else rawParts
          , { yes: [free], no: others } <- A.partition naked parts ->
            let incoming = case actual of
                  TUnion sources -> sources
                  TNamed _ _ _ | TUnion sources <- resolve defs actual -> sources
                  _ -> [actual]
                step = go false (depth + 1) active
                open arm = A.any (\param -> usesOwner param.name "" arm) names
                alternatives = A.partition open others
                covered t = A.any (assignable defs t) alternatives.no
                unmatched = if A.null alternatives.no || A.length incoming < 2 then incoming
                            else A.filter (not <<< covered) incoming
                residual = if A.null unmatched then actual else union unmatched
                direct _ = step free residual table
            in case alternatives.yes of
              [] | TNamed _ n [] <- free, Map.member n table.outputs
                 , A.all covered incoming -> table
              [] -> direct unit
              [arm] | container arm -> case A.partition (shapeMatches arm) unmatched of
                { yes: [] } -> direct unit
                { yes: matched, no: other } ->
                  let emptySub = initial
                      perArm = map (\t -> step arm t emptySub) matched
                      evidence = if not contra && A.length matched >= 2 then
                        foldl (\acc v ->
                          let outs = A.mapMaybe (\sub -> Map.lookup v.name sub.outputs) perArm
                          in if A.null outs then acc else capture false v.name (union outs) acc) table names
                        else foldl (\acc t -> step arm t acc) table matched
                  in case free of
                    TNamed _ n [] | not (A.null other), not (Map.member n table.outputs) ->
                      case Map.lookup n evidence.outputs of
                        Just nested -> case commonType defs [nested, union other] of
                          Just common -> evidence { outputs = Map.insert n common evidence.outputs }
                          Nothing -> evidence
                        Nothing -> step free (union other) evidence
                    _ -> evidence
              _ -> structural contra (depth + 1) active pattern actual table
        -- For X | Y there is no unique inference target. Both free
        -- parameters can use the source unless stronger, independent
        -- evidence arrives. Keeping these candidates separate makes
        -- the result independent of the order of the arguments.
        TUnion parts, _ | not contra, Nothing <- projection
          , { yes: free, no: restTypes } <- A.partition naked parts, A.length free > 1
          , not (A.any (\t -> A.any (\p -> usesOwner p.name "" t) names) restTypes)
          , Just value <- singleSource actual ->
            let share acc (TNamed _ key []) = Map.insert key value acc
                share acc _ = acc
            in table { shared = foldl share table.shared free }
        -- In (T & A) | B the source still supplies T, even when it
        -- satisfies B or has type never. Applicability checks A and B
        -- after the argument has contributed its evidence.
        TUnion parts, _ | not contra, Nothing <- projection
          , arms <- A.filter openIntersection parts, not (A.null arms) ->
            foldl (\m arm -> go contra (depth + 1) active arm actual m) table arms
        -- For a call signature the positions of its type arguments
        -- determine variance, even when the aliases have the same name.
        TNamed _ x ps, TNamed _ y _ | x == y && not (A.null ps)
          , Just (AliasBody _ body _ _ _) <- lookupDef x defs
          , structuralAlias body ->
            let pair = { pattern: x, actual: y }
            in if A.elem pair active then table
               else structural contra (depth + 1) (A.cons pair active) pattern actual table
        TNamed _ "Awaited" [arg], _ | isBuiltinDef defs "Awaited" ->
          let hasThenableArm d ty
                | d >= 4 = false
                | isJust (thenableArg defs ty) = true
                | otherwise = case resolve defs ty of
                    TUnion ts -> A.any (hasThenableArm (d + 1)) ts
                    other -> isJust (thenableArg defs other)
              targetActual =
                if forResult && not contra && not (isAny actual || inferred actual || sameType actual TUnknown || sameType actual TNever) && not (hasThenableArm 0 actual)
                then union [actual, TNamed (-1) "PromiseLike" [{ at: -1, ty: actual }]]
                else actual
          in go contra (depth + 1) active arg.ty targetActual table
        -- Matching constructors expose their type arguments directly.
        -- Expanding both definitions here can generate an unbounded series
        -- of larger structures in a type like Tree<Tree<T>>.
        TNamed _ x ps, TNamed _ y ts
          | (x == y
             || (Async.recognized x && Async.recognized y)
             || (x == "Set" && y == "ReadonlySet") || (x == "ReadonlySet" && y == "Set")
             || (x == "Map" && y == "ReadonlyMap") || (x == "ReadonlyMap" && y == "Map"))
          && A.length ps == A.length ts ->
          foldZip (\m p t -> go contra (depth + 1) active p.ty t.ty m) table ps ts
        TNamed _ x ps, TNamed _ y ts
          | x == y && A.length ps /= A.length ts
          , Just (AliasBody params _ _ _ _) <- lookupDef x defs
          , A.length ps >= minimumArity params && A.length ps <= A.length params
          , A.length ts >= minimumArity params && A.length ts <= A.length params ->
          let pad xs =
                let env = instantiate params (map _.ty xs)
                in map (\p -> fromMaybe TUnknown (Map.lookup p.name env)) params
          in foldZip (\m p t -> go contra (depth + 1) active p t m) table (pad ps) (pad ts)
        TNamed _ _ _, TNamed _ _ _
          | TNamed _ ux ps <- fromMaybe pattern (unfoldForward defs [] pattern)
          , TNamed _ uy ts <- fromMaybe actual (unfoldForward defs [] actual)
          , ux == uy, not (A.null ps)
          , not (unfoldedStructural ux) ->
          if A.length ps == A.length ts then
            foldZip (\m p t -> go contra (depth + 1) active p.ty t.ty m) table ps ts
          else case lookupDef ux defs of
            Just (AliasBody params _ _ _ _)
              | A.length ps >= minimumArity params && A.length ps <= A.length params
              , A.length ts >= minimumArity params && A.length ts <= A.length params ->
                let pad xs =
                      let env = instantiate params (map _.ty xs)
                      in map (\p -> fromMaybe TUnknown (Map.lookup p.name env)) params
                in foldZip (\m p t -> go contra (depth + 1) active p t m) table (pad ps) (pad ts)
            _ ->
              let pair = { pattern: ux, actual: uy }
              in if A.elem pair active then table
                 else structural contra (depth + 1) (A.cons pair active) pattern actual table
        -- When a structured pattern meets a constrained type parameter
        -- (including polymorphic `this`), infer from its constraint.
        _, TNamed _ y []
          | not (A.elem y locals)
          , Just (Parameter bound) <- lookupDef y defs, not (inferred bound) ->
          let pair = { pattern: "#param", actual: y }
          in if A.elem pair active then table
             else go contra (depth + 1) (A.cons pair active) pattern bound table
        -- Distribute a union source across a non-union generic container pattern
        -- (e.g. `IObservable<readonly T[]>` vs `IObservable<readonly A[]> | IObservable<never[]>`).
        TNamed _ x ps, _
          | not (A.null ps) ->
            let fallback _ = case actual of
                  TNamed _ y _ ->
                    let pair = { pattern: x, actual: y }
                    in if A.elem pair active then table
                       else structural contra (depth + 1) (A.cons pair active) pattern actual table
                  _ -> structural contra (depth + 1) active pattern actual table
            in case resolve defs actual of
              TUnion ss | not (A.null ss) ->
                case inferencePattern defs pattern of
                  TArray _ -> fallback unit
                  TReadonlyArray _ -> fallback unit
                  TTuple _ _ -> fallback unit
                  pat ->
                    let sameNamedArms = A.filter (sameNamedConstructor pattern) ss
                        mergeUnionArms chosen =
                          let emptySub = initial
                              subTables = map (\s -> go contra (depth + 1) active pattern s emptySub) chosen
                          in if not contra then
                               let withOut = foldl (\acc v ->
                                     let outs = A.mapMaybe (\st -> Map.lookup v.name st.outputs) subTables
                                     in if A.null outs then acc else capture false v.name (union outs) acc) table names
                               in foldl (\acc st -> acc { inputs = Map.union acc.inputs st.inputs, inputBounds = Map.union acc.inputBounds st.inputBounds, shared = Map.union acc.shared st.shared, lowPriority = Map.union acc.lowPriority st.lowPriority }) withOut subTables
                             else
                               let withIn = foldl (\acc v ->
                                     let ins = A.mapMaybe (\st -> Map.lookup v.name st.inputs) subTables
                                         outs = A.mapMaybe (\st -> Map.lookup v.name st.outputs) subTables
                                         acc1 = if A.null ins then acc else capture true v.name (union ins) acc
                                     in if A.null outs then acc1 else capture false v.name (union outs) acc1) table names
                               in foldl (\acc st -> acc { shared = Map.union acc.shared st.shared, lowPriority = Map.union acc.lowPriority st.lowPriority }) withIn subTables
                    in if not (A.null sameNamedArms) then
                         if A.length sameNamedArms >= 2 then mergeUnionArms sameNamedArms
                         else foldl (\acc s -> go contra (depth + 1) active pattern s acc) table sameNamedArms
                       else case pat of
                         TUnion _ -> fallback unit
                         TConditional _ _ _ _ _ -> fallback unit
                         _ ->
                           let nonNull = A.filter (\s -> not (nullish s) && not (sameType s TNever)) ss
                               arms = if A.null nonNull then ss else nonNull
                           in if A.length arms >= 2 then mergeUnionArms arms
                              else foldl (\m s -> go contra (depth + 1) active pattern s m) table arms
              TIntersection parts ->
                let matchingPart part = case part of
                      TNamed _ y ts ->
                        (x == y && not (A.null ts)) || (Async.recognized x && Async.recognized y && not (A.null ts))
                      _ -> false
                    directParts = A.filter matchingPart parts
                    otherParts = A.filter (not <<< matchingPart) parts
                    overlapsOther = case fieldsOf defs pattern of
                      Just pfs | not (A.null pfs) ->
                        A.any (\op -> case fieldsOf defs op of
                          Just ofs -> A.any (\f -> isNamed f && isJust (fieldNamed f.name pfs)) ofs
                          Nothing -> false) otherParts
                      _ -> false
                in case directParts of
                     [single] | not overlapsOther ->
                       go contra (depth + 1) active pattern single table
                     _ ->
                       let pair = { pattern: x, actual: "#inter" }
                       in if A.elem pair active then table
                          else structural contra (depth + 1) (A.cons pair active) pattern actual table
              _ -> fallback unit
        TNamed _ x _, TNamed _ y _ ->
          let pair = { pattern: x, actual: y }
          in if A.elem pair active then table
             else structural contra (depth + 1) (A.cons pair active) pattern actual table
        _, _ -> structural contra (depth + 1) active pattern actual table

  sameNamedConstructor p a = case p, a of
    TNamed _ x ps, TNamed _ y ts | x == y && A.length ps == A.length ts && not (A.null ps) ->
      not (unfoldedStructural x)
    TNamed _ _ _, TNamed _ _ _ ->
      case fromMaybe p (unfoldForward defs [] p), fromMaybe a (unfoldForward defs [] a) of
        TNamed _ ux ps, TNamed _ uy ts ->
          ux == uy && A.length ps == A.length ts && not (A.null ps) && not (unfoldedStructural ux)
        _, _ -> false
    _, _ -> false
  unfoldedStructural n = case lookupDef n defs of
    Just (AliasBody _ body _ _ _) -> structuralAlias body
    _ -> false

  -- Only a free key domain is open. The keys of a record are fixed
  -- even when some property types depend on an inference variable.
  openKeys (TKeyOf owner) = freeDomain owner
  openKeys (TUnion ts) = A.any openKeys ts
  openKeys (TIntersection ts) = A.any openKeys ts
  openKeys _ = false
  freeDomain (TNamed _ n []) = A.any (\p -> n == p.name && inferred p.constraint) names
  freeDomain (TIntersection ts) = A.any freeDomain ts
  freeDomain (TUnion ts) = A.any freeDomain ts
  freeDomain _ = false

  -- Do not assign multiple independent source arms to several
  -- targets without matching the constituents. A union containing
  -- any or unknown is already a single effective source.
  singleSource (TUnion ts)
    | A.any isAny ts = Just TAny
    | A.any (sameType TUnknown) ts = Just TUnknown
    | otherwise = Nothing
  singleSource t = Just t
  sameShape fields part = case resolve defs part of
    TObject expected
      | A.length fields == A.length expected ->
          let mbIdx = if A.length fields >= 8 then Just (buildFieldIndex (TObject fields)) else Nothing
              matches f = case findFieldIndexed mbIdx fields f of
                Just actual -> actual.optional == f.optional && isReadonly actual == isReadonly f &&
                  sameType actual.ty f.ty
                Nothing -> false
          in A.all matches expected
    _ -> false
  naked = freeParameter names
  openIntersection (TIntersection parts) = A.any naked parts
  openIntersection _ = false
  -- Object literals and callback alternatives need contextual
  -- signatures before their own fields can be used as evidence.
  container (TNamed _ _ args) = not (A.null args)
  container (TObject fs) = not (A.null fs)
  container (TArray _) = true
  container (TReadonlyArray _) = true
  container _ = false
  isCallableType d ty
    | d >= 8 = false
    | otherwise = case resolve defs ty of
        TFunction _ _ _ -> true
        TObject fs -> A.any (\f -> isCall f || isConstruct f) fs
        TIntersection ss -> A.any (isCallableType (d + 1)) ss
        _ -> false
  shapeMatches target source = case target, source of
    TNamed pos "Function" [], _ | pos == -2 || isBuiltinDef defs "Function" ->
      isCallableType 0 source
    TNamed _ x _, TNamed _ y _ | x == y -> true
    TNamed _ _ _, TNamed _ _ _
      | TNamed _ ux _ <- fromMaybe target (unfoldForward defs [] target)
      , TNamed _ uy _ <- fromMaybe source (unfoldForward defs [] source)
      , ux == uy -> true
    TNamed pos "Iterable" [_], _ | pos == -2 || isBuiltinDef defs "Iterable" ->
      isJust (Generators.sourceElement defs source)
    _, _ -> case inferencePattern defs target, resolve defs source of
      _, TIntersection ss -> A.any (shapeMatches target) ss
      TArray _, TArray _ -> true
      TArray _, TReadonlyArray _ -> true
      TArray _, TTuple { readonly: false } _ -> true
      TReadonlyArray _, TArray _ -> true
      TReadonlyArray _, TReadonlyArray _ -> true
      TReadonlyArray _, TTuple _ _ -> true
      TFunction _ _ _, TFunction _ _ _ -> true
      TFunction _ _ _, TObject fs -> A.any isCall fs
      TUnion ps, _ -> A.any (\p -> shapeMatches p source) ps
      TIntersection ps, _ | not (A.null ps) ->
        let allOptional p = case inferencePattern defs p of
              TObject fs -> A.all _.optional fs
              _ -> false
        in A.any (\p -> shapeMatches p source) ps && A.all (\p -> allOptional p || shapeMatches p source) ps
      TObject ps, src@(TObject fields) ->
        let mbIdx = if A.length fields * A.length ps >= 64 then Just (fieldIndexOf src) else Nothing
            discriminantOk p f = case resolve defs p.ty of
              lit@(TLiteral _ _) -> assignable defs f.ty lit
              lit@(TEnumMember _ _ _ _) -> assignable defs f.ty lit
              TUndefined -> assignable defs (optional f.optional f.ty) TUndefined
              TNull -> assignable defs f.ty TNull
              _ -> true
            goCheck i anyHit = case A.index ps i of
              Nothing -> anyHit
              Just p -> case findFieldIndexed mbIdx fields p of
                Just f -> discriminantOk p f && goCheck (i + 1) true
                Nothing -> p.optional && goCheck (i + 1) anyHit
        in goCheck 0 false
      _, _ -> false

  signature = case _ of
    TFunction _ _ _ -> true
    TObject fs -> A.any isCall fs
    _ -> false
  -- A forwarded signature or a blocked alias must be inspected before
  -- matching its arguments, even if the source uses the same alias.
  structuralAlias t = case t of
    TNamed _ _ _ -> case inferencePattern defs t of
      TNamed _ "NoInfer" [_] -> true
      expanded -> callableShape expanded
    _ -> callableShape t
  callableShape = case _ of
    TUnion parts | [one] <- A.filter (not <<< nullish) parts -> signature (resolve defs one)
    other -> signature other
  without parts ts =
    let matches t = nullish t && A.any (sameType t) parts
    in case A.filter (not <<< matches) ts of
      [] -> union ts
      restTypes -> union restTypes

  arrayItem (TArray item) = Just item
  arrayItem (TReadonlyArray item) = Just item
  arrayItem (TTuple _ slots) = Just (tupleElement slots)
  arrayItem _ = Nothing
  structural contra depth active pattern actual table =
    let step = go contra depth active
        isMethodField f = case f.kind of
          MethodKey -> true
          ClassProperty _ _ info -> info.method
          _ -> false
        demoteMethodInputs prev next =
          if contra || Map.isEmpty next.inputs then next
          else foldl (\acc p ->
            if Map.member p.name prev.inputs then acc
            else case Map.lookup p.name acc.inputs of
              Just v -> acc { inputs = Map.delete p.name acc.inputs
                            , inputBounds = Map.delete p.name acc.inputBounds
                            , shared = if Map.member p.name acc.shared then acc.shared else Map.insert p.name v acc.shared }
              Nothing -> acc) next names
        patternShape = case pattern of
          TIndexed _ _ _ -> inferencePattern (parameters defs names) pattern
          TConditional _ _ _ _ _ -> inferencePattern (parameters defs names) pattern
          TTuple _ ts -> if A.any restSlot ts then inferencePattern (parameters defs names) pattern else pattern
          _ -> inferencePattern defs pattern
    in case patternShape, resolve defs actual of
      p@(TNamed _ _ []), _ | naked p -> step p actual table
      TConditional binder probe _ yes no, _ | not contra, not (isAny actual) ->
        let sub = if binder == "" then identity else substitute (Map.singleton binder probe)
            branches = [sub yes, sub no]
            usesFree b = A.any (\p -> usesOwner p.name "" b) names
            exact = A.filter (\b -> sameNamedConstructor b actual) branches
            shaped = A.filter (\b -> not (naked b) && shapeMatches b actual) branches
            matched = case projection of
              Nothing -> if not (A.null exact) then exact else shaped
              Just _ ->
                let freeExact = A.filter usesFree exact
                    freeShaped = A.filter usesFree shaped
                    noBranch = sub no
                    fallbackNo = if usesFree noBranch then [noBranch] else []
                in if not (A.null freeExact) then freeExact
                   else if not (A.null freeShaped) then freeShaped
                   else fallbackNo
            next = foldl (\m b -> step b actual m) table matched
        in case projection of
          Just _ | Map.size next.outputs == Map.size table.outputs && Map.size next.shared == Map.size table.shared && Map.size next.lowPriority == Map.size table.lowPriority ->
            let noBranch = sub no
            in if usesFree noBranch && not (A.any (sameType noBranch) matched)
               then step noBranch actual next
               else next
          _ -> next
      -- A forwarded interpolation preserves the caller's type variables.
      -- A literal argument instead supplies the text between delimiters.
      TTemplate h ps, TTemplate k qs | Template.sameShape h ps k qs ->
        foldZip (\m p q -> step p.ty q.ty m) table ps qs
      TTemplate h ps, TLiteral raw TString
        | Just pieces <- Template.splitLiteral h ps (unquote raw) ->
          let capture p text = case p.ty of
                TNamed _ n [] | Just v <- A.find (\item -> item.name == n) names ->
                  Template.capture (resolve defs) v.constraint text
                _ -> TLiteral (show text) TString
          in foldZip (\m p text -> step p.ty (capture p text) m) table ps pieces
      -- A generic alias can conceal an intersection. Collect evidence
      -- from its components just as for an inline intersection.
      -- When a free parameter supplies the entire shape, its constraint
      -- must first give contextual types to any callback properties.
      TIntersection parts, _ | not (A.any naked parts) ->
        foldl (\m part -> step part actual m) table parts
      optionalFn@(TUnion _), _ | callableShape optionalFn -> step optionalFn actual table
      TUnion ps, array@(TArray _) ->
        -- Prefer a more deeply nested array constructor. If only a
        -- naked variable can consume the element, infer it directly.
        let layers fuel ty = if fuel == 0 then 0 else case resolve defs ty of
              TArray t -> 1 + layers (fuel - 1) t
              TReadonlyArray t -> 1 + layers (fuel - 1) t
              _ -> 0
            depthOf = layers 3
            sourceDepth = depthOf array
            choice p = case inferencePattern defs p of
              t@(TArray _) | depthOf t <= sourceDepth -> Just t
              t@(TReadonlyArray _) | depthOf t <= sourceDepth -> Just t
              _ -> Nothing
            byDepth a b = compare (depthOf b) (depthOf a)
            matched = A.sortBy byDepth (A.mapMaybe choice ps)
        in foldl (\m p -> step p array m) table matched
      TUnion ps, _ | nonNull <- A.filter (not <<< nullish) ps, not (A.null nonNull) ->
        let open arm = A.any (\param -> usesOwner param.name "" arm) names
            targets = A.filter open nonNull
            closed = A.filter (not <<< open) nonNull
            matchedByClosed src = A.any (\c -> assignable defs src c && assignable defs c src) closed
            matchOne acc src
              | not (A.null closed) && matchedByClosed src = acc
              | otherwise =
                  let specific = A.filter (\p -> not (naked p) && shapeMatches p src) targets
                      chosen = if not (A.null specific) then specific
                               else let shaped = A.filter (\p -> shapeMatches p src) targets
                                    in if not (A.null shaped) then shaped else case A.filter naked targets of
                                         [only] -> [only]
                                         many | forResult || A.all (\nt -> case nt of
                                           TNamed _ k [] -> not (Map.member k table.outputs)
                                           _ -> false) many -> many
                                         _ -> []
                  in foldl (\m p -> step p src m) acc chosen
        in case resolve defs actual of
          TUnion sources ->
            let canSubtract = not (A.null closed) && A.length closed <= 8 && A.length sources <= 16
                filtered = if canSubtract then A.filter (not <<< matchedByClosed) sources else sources
                effective = if A.null filtered then sources else filtered
            in case targets of
              [free] | not contra && naked free -> step free (union effective) table
              _ -> foldl matchOne table effective
          _ -> matchOne table actual
      TTuple _ [TSlot _ _ false true restPat], _ -> case resolve defs actual of
        arr@(TTuple _ _) -> step restPat arr table
        arr@(TArray _) -> step restPat arr table
        arr@(TReadonlyArray _) -> step restPat arr table
        _ -> table
      TTuple _ ps, TTuple info ts | A.any restSlot ps ->
        let prefix = A.takeWhile (not <<< restSlot) ps
            start = A.length prefix
            suffix = A.drop (start + 1) ps
            midEnd = A.length ts - A.length suffix
            t0 = foldZip (\m p t -> step (slotType p) (slotType t) m) table prefix (A.take start ts)
            t1 = case A.index ps start of
              Just (TSlot _ _ false true inner) | midEnd >= start ->
                let mid = A.slice start midEnd ts
                    midTy = case mid of
                      [TSlot _ _ false true single] -> single
                      _ -> TTuple info mid
                in step inner midTy t0
              _ -> t0
        in if midEnd >= start && not (A.any restSlot suffix)
           then foldZip (\m p t -> step (slotType p) (slotType t) m) t1 suffix (A.drop midEnd ts)
           else t1
      -- A fixed tuple with an impossible arity supplies no partial
      -- key candidates. Applicability reports the offending slot.
      TTuple _ ps, TTuple _ ts | not (A.any restSlot ps || A.any restSlot ts)
        , A.length ts > A.length ps || A.length ts < tupleMinimum ps -> table
      -- Tuple labels are not part of the inference pattern. For a
      -- present optional slot, use the ordinary optional-input rule.
      TTuple _ ps, TTuple _ ts ->
        let element slot = if restSlot slot then slot else slotType slot
        in foldZip (\m p t -> step (element p) (element t) m) table ps ts
      -- Array elements can contribute distinct callback signatures.
      -- Infer each result in source order before checking all elements
      -- against the instantiated parameter.
      TFunction _ _ _, TUnion choices
        | nonNull <- A.filter (not <<< nullish) choices
        , not (A.null nonNull) && A.all signature nonNull ->
          foldl (\m choice -> step pattern choice m) table nonNull
      TArray p, TUnion choices
        | elems <- A.mapMaybe arrayItem choices, A.length elems == A.length choices
        , Just common <- commonType defs elems ->
          step p common table
      TReadonlyArray p, TUnion choices
        | elems <- A.mapMaybe arrayItem choices, A.length elems == A.length choices
        , Just common <- commonType defs elems ->
          step p common table
      target@(TArray _), TUnion choices | A.all (shapeMatches target) choices ->
        foldl (\m choice -> step target choice m) table choices
      target@(TReadonlyArray _), TUnion choices | A.all (shapeMatches target) choices ->
        foldl (\m choice -> step target choice m) table choices
      TArray p, TArray a -> step p a table
      -- Readonly is checked when the instantiated signature is applied.
      -- Even an incompatible mutable overload first infers its element.
      TArray p, TReadonlyArray a -> step p a table
      TReadonlyArray p, TArray a -> step p a table
      TReadonlyArray p, TReadonlyArray a -> step p a table
      TReadonlyArray p, TTuple _ ts -> step p (union ts) table
      TArray p, TTuple _ ts -> step p (union ts) table
      TArray _, TIntersection parts -> foldl (\m part -> step pattern part m) table parts
      TReadonlyArray _, TIntersection parts -> foldl (\m part -> step pattern part m) table parts
      -- A numeric index signature observes the elements of an
      -- array-like argument. Named members are still checked against
      -- the instantiated parameter by the ordinary structural relation.
      TObject ps, TUnion choices | not contra ->
        let isEmptyArr t = case resolve defs t of
              TArray el -> sameType (resolve defs el) TNever
              TReadonlyArray el -> sameType (resolve defs el) TNever
              TTuple _ [] -> true
              _ -> false
            nonNull = A.filter (\c -> not (nullish c) && not (sameType (resolve defs c) TNever)) choices
            nonEmpty = A.filter (not <<< isEmptyArr) nonNull
            arms = if not (A.null nonEmpty) then nonEmpty else if not (A.null nonNull) then nonNull else choices
            emptySub = initial
            subTables = map (\c -> step pattern c emptySub) arms
        in if A.length arms >= 2 then
             foldl (\acc v ->
               let outs = A.mapMaybe (\st -> Map.lookup v.name st.outputs) subTables
               in if A.null outs then acc else capture false v.name (union outs) acc) table names
           else foldl (\m c -> step pattern c m) table arms
      TObject ps, source | Just element <- arrayItem source ->
        let collect m p = case p.kind of
              IndexKey _ key | TNumber <- resolve defs key -> step p.ty element m
              _ -> m
        in foldl collect table ps
      -- The argument can refine a generic object with extra members.
      -- Use its combined fields so overlapping properties contribute
      -- their narrowed types, regardless of intersection order.
      TObject ps, TIntersection _ | not (assignable defs actual TNever)
        , Just fields <- fieldsOf defs actual ->
        step (TObject ps) (TObject fields) table
      TObject ps, src@(TObject fields) ->
        let -- Skip pattern fields that cannot mention any inference parameter
            -- before indexing or scanning large source objects.
            fieldRelevant p = not (isLeafNoParam p.ty) && mayReferTo (hasTypeParam names) p.ty
            relevantPs = A.filter fieldRelevant ps
        in if A.null relevantPs then table
           else
             let -- Several computed keys may share an index domain. Infer
                 -- from all covered fields together, preserving their union.
                 mbIdx = if A.length fields * A.length relevantPs >= 64 then Just (fieldIndexOf src) else Nothing
                 selected key =
                   let matches = sourceIndexMatches (resolve defs) key fields
                   in \f -> case f.kind of
                     IndexKey _ k -> matches k
                     ComputedKey _ k -> indexAccepts key (resolve defs k)
                     _ -> isNamed f && isPublic f && indexAccepts key (TLiteral (show f.name) TString)
                 member m p = case p.kind of
                   -- An interface lacking the requested index cannot supply
                   -- evidence through its named fields or a narrower domain.
                   IndexKey _ _ | not (indexCoverage resolve (parameters defs names) actual (TObject fields) [p]) -> m
                   IndexKey _ key -> case A.filter (selected (resolve defs key)) fields of
                     [] -> m
                     matched ->
                       let stripOpt f =
                             if not f.optional then f.ty
                             else case f.ty of
                               TUndefined -> TNever
                               TUnion _ -> withoutUndefined f.ty
                               TNamed _ _ _ -> case resolve defs f.ty of
                                 TUndefined -> TNever
                                 u@(TUnion _) -> withoutUndefined u
                                 _ -> f.ty
                               _ -> f.ty
                       in step p.ty (union (map stripOpt matched)) m
                   _ -> case findFieldIndexed mbIdx fields p of
                     -- Optional members include undefined. Flattening a union
                     -- alias here removes the shared alias identity before
                     -- matching the remaining source and target alternatives.
                     Just f ->
                       let next = step (optional p.optional p.ty) (optional f.optional f.ty) m
                       in if isMethodField p then demoteMethodInputs m next else next
                     Nothing -> m
             in foldl member table relevantPs
      TPredicate _ _ _ _ p, TPredicate _ _ _ _ a -> step p a table
      -- Inference uses the last visible overload. Applicability still
      -- checks the complete set of signatures against the inferred type.
      TFunction _ _ _, TIntersection types ->
        let signatures ty = case resolve defs ty of
              fn@(TFunction _ _ _) -> [fn]
              TObject fs -> map _.ty (A.filter isCall fs)
              _ -> []
        in case A.last (A.concatMap signatures types) of
          Just fn -> step pattern (variadicSource names pattern fn) table
          Nothing -> table
      TObject fs, fn@(TFunction _ _ _) -> case A.last (A.filter isCall fs) of
        Just f -> step f.ty fn table
        Nothing -> table
      TFunction _ _ _, TObject fs -> case A.last (A.filter isCall fs) of
        Just f -> step pattern f.ty table
        Nothing -> table
      TFunction ns ps p, TFunction ms qs a ->
        let names' = if A.null ns then names else A.filter (\param -> not (A.any (\q -> q.name == param.name) ns)) names
            locals' = if A.null ms then locals else locals <> map _.name ms
            recur = if A.null ns && A.null ms then go else inferScopedWith forResult defs names' projection locals'
            result = case p of
              TPredicate _ _ _ _ _ -> (if A.null ns then step else recur contra depth active) p a table
              _ -> (if A.null ns then step else recur contra depth active) p (returnValue a) table
            -- Locally quantified variables must stay inside the callback,
            -- while outer parameters inside nested callback signatures can
            -- still contribute independently.
            input x y = recur (not contra) depth active x.ty y.ty
            -- Explicit receivers contribute inference candidates before
            -- runtime arguments, without shifting their positions.
            withReceiver = case A.head ps, A.head qs of
              Just x, Just y | x.name == "this" && y.name == "this" -> input x y result
              _, _ -> result
            parametersOf xs ys =
              let padded = case A.last ys of
                    Just y | not (A.any _.rest xs), Just elem <- Library.restType y, A.length xs >= A.length ys ->
                      let prefix = A.dropEnd 1 ys
                          fill = A.replicate (A.length xs - A.length prefix) (y { rest = false, ty = elem })
                      in prefix <> fill
                    _ -> ys
                  visit fixed = foldZip (\m x y -> input x y m) withReceiver fixed padded
              in case A.last xs of
                Just x | x.rest, naked x.ty ->
                  let fixed = A.dropEnd 1 xs
                      tail = A.drop (A.length fixed) ys
                      base = visit fixed
                  in if A.any (inferred <<< _.ty) tail then base
                     else input x (x { ty = parameterTuple tail }) base
                Just x | x.rest
                  , TTuple _ slots' <- inferencePattern (parameters defs names') x.ty
                  , A.any restSlot slots' ->
                  let fixed = A.dropEnd 1 xs
                      tail = A.drop (A.length fixed) ys
                      base = visit fixed
                  in if A.any (inferred <<< _.ty) tail then base
                     else input (x { ty = TTuple { at: -1, readonly: false, starts: [] } slots' }) (x { ty = parameterTuple tail }) base
                _ -> visit xs
        in parametersOf (runtimeParameters ps) (callParameters defs qs)
      _, _ -> table

-- A rest parameter may use Array<T> or an alias of it. Normalize it
-- before arity checks and before inferring individual arguments.
-- A tuple rest parameter binds one tuple inside the function but
-- supplies positional arguments at calls and contextual assignments.
expandRestFromPattern :: Definitions -> Array Param -> Param -> Type -> Array Param
expandRestFromPattern defs ps p pat =
  let expand wrap = restParameters wrap ps p
  in case pat of
    t@(TNamed at "NoInfer" [a]) | Library.isLibrary t || isBuiltinDef defs "NoInfer" ->
      expand (\element -> TNamed at "NoInfer" [a { ty = element }]) (resolve defs a.ty)
    TAny | Conditional.pending defs p.ty -> ps
    TAny | TNamed _ n [] <- p.ty, not (memberDef n defs) && n /= "@unresolved" -> ps
    ty -> expand identity ty

expandRest :: Definitions -> Array Param -> Array Param
expandRest defs ps = case A.last ps of
  Just p | p.rest -> case p.ty of
    TArray _ -> ps
    TAny -> ps
    TReadonlyArray t -> A.snoc (A.dropEnd 1 ps) (p { ty = TArray t })
    _ -> expandRestFromPattern defs ps p (inferencePattern defs p.ty)
  _ -> ps

callParameters :: Definitions -> Array Param -> Array Param
callParameters defs = expandRest defs <<< runtimeParameters

rest :: Array Param -> Maybe Type
rest ps = A.last ps >>= Library.restType

-- A rest slot provides evidence for every remaining argument, including
-- ones beyond the written parameter list.
inferenceParams :: Array Param -> Int -> Array Param
inferenceParams ps count = case A.last ps of
  Just p | p.rest && count > A.length ps -> ps <> A.replicate (count - A.length ps) p
  _ -> ps

-- A literal assertion supplies a non-widening inference candidate.
-- A type parameter can have several direct arguments. Keep their union
-- only when all direct evidence is non-widening. A plain argument can
-- still supply the common primitive type.
assertedParameters :: Context -> Array Param -> Array Expr -> Array (Maybe Typed) -> Array TypeParam -> Array String
assertedParameters env ps args actual names =
  A.mapMaybe keep names
  where
  direct (TNamed _ n []) | A.any (\param -> param.name == n) names = Just n
  direct _ = Nothing
  -- A singleton already stored in a container is non-widening.
  -- Fresh arrays and object literals widen before this step.
  isFreshExpr = case _ of
    Literal _ _ _ -> true
    ObjectLit _ _ -> true
    ArrayLit _ _ -> true
    Arrow _ _ _ _ _ _ -> true
    Call _ _ _ _ -> true
    New _ _ _ _ -> true
    Conditional _ _ _ _ -> true
    Binary _ _ _ _ _ -> true
    _ -> false
  fixedArrowReturn (Arrow _ _ _ _ _ body) =
    let retExprs = A.concatMap returns body
    in not (A.null retExprs) && A.all (fixedArgument env) retExprs
  fixedArrowReturn _ = false
  arrowReturnParam pty =
    let unwrapNullish t = case resolve env.defs t of
          TUnion ts -> case A.filter (not <<< nullish) ts of
            [one] -> resolve env.defs one
            _ -> t
          other -> other
        extractRet ret = case ret of
          TNamed _ n [] -> direct (TNamed (-1) n [])
          TUnion rs ->
            let nonNull = A.filter (not <<< nullish) rs
                fromArm a = case a of
                  TNamed _ n [] -> direct (TNamed (-1) n [])
                  TNamed _ kind [inner] | Async.recognized kind -> direct inner.ty
                  _ -> Nothing
                found = A.nub (A.mapMaybe fromArm nonNull)
            in case found of
                 [one] -> Just one
                 _ -> Nothing
          _ -> Nothing
    in case unwrapNullish pty of
         TFunction _ _ ret -> extractRet ret
         _ -> Nothing
  slot i param = do
    arg <- A.index args i
    value <- A.index actual i >>= identity
    let ordinary name = { name, fixed: sameType value.ty TNever || fixedArgument env arg }
        item name = { name, fixed: true }
        effTy = fromMaybe param.ty (Library.restType param)
    case effTy of
      TNamed _ n [] -> Just (ordinary n)
      _ | fixedArrowReturn arg, Just n <- arrowReturnParam effTy -> Just (item n)
      TUnion ts | [n] <- A.mapMaybe direct ts -> Just (case value.ty of
        TArray _ -> item n
        TReadonlyArray _ -> item n
        TTuple _ _ -> item n
        TObject _ -> item n
        TNamed _ _ _ -> item n
        TUnion _ -> item n
        _ -> ordinary n)
      TArray element -> map item (direct element)
      TReadonlyArray element -> map item (direct element)
      TObject fs -> case arg of
        ObjectLit _ _ -> Nothing
        _ -> map item (A.findMap (direct <<< _.ty) fs)
      t@(TNamed _ _ ts) | not (A.null ts) -> case inferencePattern env.defs t of
        TArray element -> map item (direct element)
        TReadonlyArray element -> map item (direct element)
        _ | not (isFreshExpr arg) -> map item (A.findMap (direct <<< _.ty) ts)
        _ -> Nothing
      _ -> Nothing
  slots = A.mapMaybe identity (A.mapWithIndex slot (inferenceParams ps (A.length args)))
  keep p =
    if A.any (\a -> a.name == p.name && a.fixed) slots &&
       not (A.any (\a -> a.name == p.name && not a.fixed) slots)
    then Just p.name else Nothing

-- Multiple arguments can supply a common supertype in either order.
-- A nested candidate must also satisfy the enclosing argument types.
commonArguments :: Context -> Type -> Array Param -> Array Expr -> Array (Maybe Typed) -> Array TypeParam -> Candidates -> Candidates
commonArguments env result ps args actual names evidence
  | A.null actual || (A.length actual < 2 && case evidence.alternatives of
      Nil -> Map.isEmpty evidence.shared
      _ -> false) = evidence
  | otherwise = evidence { outputs = foldl collect evidence.outputs names }
  where
  slots = inferenceParams ps (A.length actual)
  gather i p = case fromMaybe p.ty (Library.restType p), A.index args i, A.index actual i of
    TNamed _ n [], Just arg, Just (Just value) -> Just { name: n, arg, ty: value.ty }
    _, _, _ -> Nothing
  pairs = A.mapMaybe identity (A.mapWithIndex gather slots)
  -- A fresh literal already covered by an inferred literal union
  -- candidate for the same type parameter adds no new evidence.
  literals entry =
    let fromResult = case result, entry.ty of
          TNamed _ n [], TUnion ts | entry.name == n, Just _ <- literalBase entry.ty -> ts
          _, _ -> []
        fromAlts = A.concatMap (\t -> case resolve env.defs t of
          TUnion ts | Just _ <- literalBase (TUnion ts) -> ts
          _ -> []) (A.fromFoldable (Map.lookup entry.name evidence.outputs) <> alternatives entry.name)
    in fromResult <> fromAlts
  candidate covered input = case input.ty of
    t@(TLiteral _ _) | not (fixedArgument env input.arg || A.any (sameType t) covered) -> widen t
    t -> t
  nested name param = case fromMaybe param.ty (Library.restType param) of
    TNamed _ _ [] -> false
    ty -> usesOwner name "" ty
  fresh { arg: ObjectLit _ _ } = true
  fresh _ = false
  -- Distinct wrappers can expose the same covariant parameter.
  -- Leave callback inputs and direct fresh arguments to applicability.
  wrapped name param = case fromMaybe param.ty (Library.restType param) of
    TNamed _ _ [] -> false
    ty -> usesOwner name "" ty
  alternatives name = A.mapMaybe (\entry -> if name == entry.name then Just entry.ty else Nothing)
    (A.fromFoldable evidence.alternatives)
  -- Check each enclosing type, since a contravariant or invariant
  -- parameter can reject the wider candidate even when its values fit.
  accepts name scope i param value =
    case A.index args i of
      Just arg | contextDependent arg -> true
      _ ->
        let pty = fromMaybe param.ty (Library.restType param)
        in not (wrapped name param) || assignable env.defs value.ty (substitute scope pty)
  hasNonDepInput name =
    Map.member name evidence.inputs &&
    not (A.any (\(Tuple arg param) -> contextDependent arg && usesOwner name "" (fromMaybe param.ty (Library.restType param))) (A.zip args slots))
  literalOf base ty = case literalBase ty of
    Just t -> sameType base t
    Nothing -> false
  collect table p
    -- A directly returned variable keeps repeated literal candidates
    -- of the same family. A broader candidate subsumes those literals.
    | TNamed _ key [] <- result, key == p.name
    , not (Map.member key evidence.inputs)
    , Just prior <- Map.lookup key table, Just base <- literalBase prior
    , others <- alternatives key, not (A.null others)
    , A.all (\ty -> sameType ty base || literalOf base ty) others
    , Just ty <- commonType env.defs (A.cons prior others) = Map.insert key ty table
    | p.modifier /= "const"
    , entries <- A.filter (\entry -> entry.name == p.name) pairs
    , nonNull <- A.filter (\e -> not (nullish e.ty)) entries
    , A.length nonNull >= 2 && A.all fresh nonNull
    , not (A.any (nested p.name) slots)
    , Just shapes <- traverse (\e -> case resolve env.defs e.ty of
        TObject fs -> Just fs
        _ -> Nothing) nonNull
    , Nothing <- commonType env.defs (map _.ty nonNull)
    , nullParts <- A.filter (\e -> nullish e.ty) entries
    , combined <- union (A.cons (normalizedObjects shapes) (map _.ty nullParts))
    , inferred p.constraint || assignable env.defs combined p.constraint = Map.insert p.name combined table
    | p.modifier /= "const"
    , not (hasNonDepInput p.name)
    , Just prior <- Map.lookup p.name table
    , others <- alternatives p.name <> A.filter (\t -> not (isAny t || sameType t TUnknown)) (A.fromFoldable (Map.lookup p.name evidence.shared))
    , entries <- A.filter (\entry -> entry.name == p.name) pairs
    , not (A.null others) || (A.length entries >= 2 && not (A.any fresh entries))
    , not (A.any fresh entries) || (case resolve env.defs prior of
        TObject [] -> true
        _ -> false)
    , directCands <- map (candidate (A.concatMap literals entries)) entries
    , allCands <- A.cons prior (others <> directCands)
    , Just ty <- commonType env.defs allCands
    , not (sameType ty prior)
    , inferred p.constraint || (not (primitiveConstraint env.defs p.constraint) && assignable env.defs ty p.constraint) || (A.any (wrapped p.name) slots && assignable env.defs ty p.constraint)
    , next <- Map.insert p.name ty table
    , A.all identity (A.zipWith (\i (Tuple param mValue) -> maybe true (accepts p.name next i param) mValue) (A.range 0 (A.length slots - 1)) (A.zip slots actual)) = next
    | otherwise = table
  normalizedObjects shapes =
    let missing own others =
          let present = fieldSet own (A.length others)
          in A.filter (not <<< hasField present) others
        collectKeys seen fields = seen <> missing seen (A.filter isNamed fields)
        keys = foldl collectKeys [] shapes
        absent f = f { optional = true, ty = TUndefined }
        normalize fields = TObject (fields <> map absent (missing fields keys))
    in union (map normalize shapes)

arityFitsWith :: Definitions -> Maybe Int -> Array Param -> Array Expr -> Boolean
arityFitsWith _ Nothing params args | A.length params == A.length args = true
arityFitsWith defs spreadIdx params args =
  let hi = A.length params
      n = A.length args
  in case spreadIdx, rest params of
    Just i, variadic ->
      i >= minimumArguments defs params && (i < hi || isJust variadic)
    Nothing, Nothing | [p] <- params, Async.isResolver p && n == 0 ->
      minimumArguments defs params == 0
    Nothing, Just _ ->
      n >= minimumArguments defs (A.dropEnd 1 params)
    Nothing, Nothing ->
      let lo = minimumArguments defs params
      in n >= lo && n <= hi

arityErrors :: Definitions -> Int -> Array Param -> Array Expr -> Array Diagnostic
arityErrors _ _ params args | A.length params == A.length args && not (A.any isSpread args) = []
arityErrors defs start params args =
  let hi = A.length params
      n = A.length args
      at = fromMaybe start (map first (A.index args hi))
      failure count = [ diagnostic at 2554 ("Expected " <> count <> " arguments, but got " <> show n <> ".") ]
      -- An open spread can supply optional positions once the required
      -- prefix is present. Its unknown length precludes a fixed count.
  in case A.findIndex isSpread args, rest params of
    Just i, variadic
      | i >= minimumArguments defs params, i < hi || isJust variadic -> []
      | Just arg <- A.index args i -> [diagnostic (first arg) 2556 "A spread argument must either have a tuple type or be passed to a rest parameter."]
    _, Nothing | [p] <- params, Async.isResolver p && n == 0 ->
      if minimumArguments defs params == 0 then []
      else [diagnostic at 2794 "Expected 1 arguments, but got 0. Did you forget to include 'void' in your type argument to 'Promise'?"]
    _, Just _ ->
      let lo = minimumArguments defs (A.dropEnd 1 params)
      in if n < lo then [diagnostic at 2555 ("Expected at least " <> show lo <> " arguments, but got " <> show n <> ".")] else []
    _, Nothing ->
      let lo = minimumArguments defs params
      in if n < lo || n > hi then failure (if lo == hi then show lo else show lo <> "-" <> show hi)
         else []

expectedAt :: Substitution -> Array Param -> Int -> Type
expectedAt table params i =
  case A.index params i of
    Just p -> case Library.restType p of
      Just t -> substitute table t
      Nothing -> optional p.optional (substitute table p.ty)
    Nothing -> fromMaybe TInfer (map (substitute table) (rest params))

-- A lifted signature can itself be passed to another higher-order
-- function. Restore the original parameters of an inferred rest tuple
-- so the next call can match them positionally, keeping labels and
-- optionality. Leave unlabelled or open tuples in their rest form.
liftedParameters :: Array Param -> Array Param
liftedParameters ps = case A.last ps of
  Just p | p.rest, TTuple _ slots <- p.ty, not (A.any restSlot (A.dropEnd 1 slots)) ->
    let parameter (TSlot _ name opt spread ty) | name /= "" = Just (p { name = name, optional = opt, rest = spread, ty = ty })
        parameter _ = Nothing
    in case traverse parameter slots of
      Just xs -> A.dropEnd 1 ps <> xs
      Nothing -> ps
  _ -> ps

-- In a higher-order call, a generic callback may supply the type
-- parameters of a returned function. Only lift a callback whose inputs
-- infer fresh variables. If another argument has already determined one
-- of those variables, check this callback with the ordinary context.
propagate :: Definitions -> Array TypeParam -> Array Param -> Type -> Array Expr -> Array (Maybe Typed) ->
  { types :: Array (Maybe Typed), lifted :: Array TypeParam, result :: Type }
propagate defs names params result args types
  | A.any (maybe false (genericCallback defs)) types =
      let canLift = case resolve defs result of
            TFunction [] _ _ -> true
            _ -> false
          slots = inferenceParams params (A.length types)
          target p = fromMaybe (optional p.optional p.ty) (Library.restType p)
          -- Contextual arrows can use evidence from earlier callbacks.
          -- They do not fix those callbacks' inputs ahead of time.
          contextual i = case A.index args i of
            Just (Arrow _ _ ps _ _ _) -> A.any (inferred <<< _.ty) ps
            _ -> false
          collect i mr table = case mr, A.index slots i of
            Just r, Just p | not (contextual i || genericCallback defs r) -> inferFrom defs names (target p) r.ty table
            _, _ -> table
          fixed = foldl (\m step -> step m) initial (A.mapWithIndex collect types)
          supplied m key = Map.member key m.inputs || Map.member key m.outputs
          occupied m candidate = A.any (\v -> supplied m v.name && supplied candidate v.name) names
          -- Avoid capturing types from the caller or a prior callback.
          reserve taken param =
            let unique i =
                  let key = if i == 0 then param.name else param.name <> show i
                  in if memberDef key defs || A.elem key taken then unique (i + 1) else key
            in A.snoc taken (unique 0)
          -- An intersection of callback signatures supplies no unique
          -- input type. Instantiate local return variables from their
          -- bounds, then check every signature for applicability.
          plainSignature t = case resolve defs t of
            TFunction [] _ _ -> true
            _ -> false
          contextInputs = case _ of
            TFunction [] inputs _ -> Just inputs
            TIntersection parts | not (A.null parts), A.all plainSignature parts -> Just []
            TObject fields | A.length fields > 1, A.all (\f -> isCall f && plainSignature f.ty) fields -> Just []
            _ -> Nothing
          lift i acc = case A.index types i, A.index slots i of
            Just (Just actual), Just slot | TFunction vars ps ret <- singleSignature (resolve defs actual.ty), not (A.null vars)
              , pat <- singleSignature (inferencePattern defs (target slot)), Just inputs <- contextInputs pat ->
                let prior = map _.name acc.lifted
                    ids = A.drop (A.length prior) (foldl reserve prior vars)
                    table = instantiate vars (map (\key -> TNamed (-1) key []) ids)
                    rename key v = (mapBound (substitute table) v) { name = key }
                    lifted = A.zipWith rename ids vars
                    plain = substitute table (TFunction [] ps ret)
                    scoped = parameters defs (acc.lifted <> lifted)
                    -- Match generic rest slots against the entire parameter
                    -- tuple with the callback's type variables in scope.
                    inputsOnly = inferFrom scoped names (TFunction [] inputs TInfer) plain initial
                    candidate = inferFrom scoped names pat plain initial
                    withArg ty = fromMaybe acc.types (A.updateAt i (Just (actual { ty = ty })) acc.types)
                in if canLift && not (Map.isEmpty inputsOnly.inputs && Map.isEmpty inputsOnly.outputs || occupied acc.evidence candidate) then
                     acc { types = withArg plain, lifted = acc.lifted <> lifted
                         , evidence = inferFrom scoped names pat plain acc.evidence }
                   else
                     let -- The callback's own parameters stay local. Infer
                         -- its return from fixed inputs, falling back to
                         -- its constraints if there is no such evidence.
                         context = Map.union (map widen (combine scoped acc.evidence)) (signatureBounds names)
                         -- A preceding argument can fix a rest tuple. Recover
                         -- its positions before matching local variables.
                         parametersAtSite = expandRest defs (map (\q -> q { ty = substitute context q.ty }) inputs)
                         positional = inferSignature vars ps TInfer parametersAtSite TInfer
                         -- A local generic callback can itself consume an
                         -- array through a declared numeric index signature.
                         inferInput x y = inferFrom scoped vars x.ty y.ty
                         found
                           | Map.size positional == A.length vars = positional
                           | otherwise =
                               let fromArgs = foldZip (\m x y -> inferInput x y m) initial ps parametersAtSite
                               in Map.union positional (combine scoped fromArgs)
                         choose scope t =
                           let bound = substitute scope t.constraint
                               value = case Map.lookup t.name found of
                                 Just t' | inferred bound || assignable scoped t' bound -> t'
                                 _ -> if inferred bound then TUnknown else bound
                           in Map.insert t.name value scope
                         projected = TFunction lifted (map (\p -> p { ty = substitute table p.ty }) ps)
                           (substitute (foldl choose Map.empty vars) ret)
                         constrained = variadicSource names pat projected
                     in acc { types = withArg constrained, evidence = inferFrom scoped names pat constrained acc.evidence }
            Just (Just actual), Just slot | contextual i ->
              acc { evidence = inferFrom (parameters defs acc.lifted) names (target slot) actual.ty acc.evidence }
            _, _ -> acc
          state = foldl (flip lift) { types, lifted: [], evidence: fixed } (A.range 0 (A.length types - 1))
      in { types: state.types, lifted: state.lifted, result: if A.null state.lifted then result else resolve defs result }
  | otherwise = { types, lifted: [], result }

singleSignature :: Type -> Type
singleSignature t = case t of
  TObject fs | [f] <- A.filter isCall fs -> f.ty
  _ -> t

genericCallback :: Definitions -> Typed -> Boolean
genericCallback defs r =
  let generic t = case singleSignature t of
        TFunction ns _ _ -> not (A.null ns)
        _ -> false
  in case r.ty of
    TNamed _ key _ | Just (AliasBody _ body _ _ _) <- lookupDef key defs -> case body of
      TNamed _ _ _ -> generic (resolve defs r.ty)
      TQuery _ _ _ -> generic (resolve defs r.ty)
      _ -> generic body
    TQuery _ _ _ -> generic (resolve defs r.ty)
    _ -> generic r.ty

-- A direct callback needs only parameter hints. A factory call can
-- use the complete signature to infer its own generic arguments.
-- All other fields stay open, including extra keys.
literalInputs :: Definitions -> Type -> Expr -> Type
literalInputs defs target (ObjectLit _ props) =
  let concreteFields = case fieldsOf defs target of
        Just fs -> fs
        Nothing -> case resolve defs target of
          TIntersection parts -> A.concatMap (fromMaybe [] <<< fieldsOf defs) parts
          _ -> []
      lookupMember p = case fieldNamed p.name concreteFields of
        Just f -> Just f
        Nothing -> indexField (resolve defs) (if p.numeric then TNumber else TString) concreteFields
      field p =
        let ty = case lookupMember p, p.value of
              Just f, Arrow _ _ ps _ _ _ | A.any (inferred <<< _.ty) ps
                , TFunction [] qs _ <- resolve defs f.ty -> TFunction [] qs TInfer
              Just f, Call _ _ _ _ | TFunction [] _ _ <- resolve defs f.ty -> f.ty
              Just f, nested@(ObjectLit _ _) -> literalInputs defs f.ty nested
              _, _ -> TInfer
        in { at: p.at, name: p.name, numeric: p.numeric, kind: NamedKey, optional: false, ty }
      fields = map field props
  in if A.null concreteFields || A.all (inferred <<< _.ty) fields then TInfer else TObject fields
literalInputs _ _ _ = TInfer

-- When a factory is expected to return a function, its parameter
-- types give evidence for the factory's own callbacks. The open
-- return is not an inference candidate.
signatureInputs :: Definitions -> Array TypeParam -> Type -> Type -> Substitution
signatureInputs defs names resultType expected = case resultType of
  TFunction [] ps _ | A.any _.rest ps -> Map.empty
  _ -> case singleSignature (resolve defs (resultContext defs expected)) of
    TFunction [] ps _ ->
      let collect variables target = (inferFrom defs variables target (TFunction [] ps TInfer) initial).inputs
      in case resultType of
        -- An inner signature may quantify its own variables.
        -- Only references to the outer factory can supply inputs.
        TFunction local inputs _ | not (A.null local) ->
          let visible p = not (A.any (\q -> q.name == p.name) local)
          in collect (A.filter visible names) (TFunction [] inputs TInfer)
        _ -> collect names resultType
    _ -> Map.empty

implicitParameter :: Diagnostic -> Boolean
implicitParameter d = d.code == 7006 || d.code == 7031

-- Candidate collection and overload caching must agree about calls
-- that need a contextual signature for one of their nested arguments.
contextDependent :: Expr -> Boolean
contextDependent = case _ of
  Arrow _ _ ps ret _ body -> A.any (inferred <<< _.ty) ps ||
    (inferred ret && case A.concatMap returns body of
      [] -> false
      values -> A.all contextDependent values)
  Conditional _ _ yes no -> contextDependent yes || contextDependent no
  Binary _ _ op l r | op == "&&" || op == "||" || op == "??" -> contextDependent l || contextDependent r
  ArrayLit _ xs -> A.any contextDependent xs
  ObjectLit _ fs -> A.any (contextDependent <<< _.value) fs
  Call _ _ _ xs -> A.any contextDependent xs
  _ -> false

-- A non-contextual return can already determine the type of the
-- producer. Ignore returns inside nested function declarations.
returns :: Stmt -> Array Expr
returns = case _ of
  Return _ value -> [value]
  Block body -> A.concatMap returns body
  If _ yes no -> A.concatMap returns yes <> A.concatMap returns no
  Loop _ _ _ body -> A.concatMap returns body
  ForEach _ _ _ _ _ _ body -> A.concatMap returns body
  Switch _ clauses -> A.concatMap (A.concatMap returns <<< _.body) clauses
  Try body caught final -> A.concatMap returns (body <> fromMaybe [] (map _.body caught) <> final)
  Labelled _ _ stmt -> returns stmt
  _ -> []

isSimpleEvalArg :: Expr -> Boolean
isSimpleEvalArg = case _ of
  Identifier _ _ -> true
  Literal _ _ _ -> true
  Member _ _ _ -> true
  Index _ _ _ -> true
  Unary _ _ _ -> true
  Binary _ _ op _ _ -> op /= "&&" && op /= "||" && op /= "??"
  _ -> false

-- Infer from ordinary arguments before context-dependent lambdas, even when
-- the callback appears first. Unsolved output variables must remain open
-- while checking the callback body so its return type can be inferred.
inferArguments :: Boolean -> Candidates -> Type -> Type -> Definitions -> (Type -> Expr -> Typed) -> Array TypeParam -> Array Param -> Array Expr ->
  { types :: Array (Maybe Typed), ctxs :: Array (Maybe Type), preEvidence :: Maybe Candidates, rawResultEv :: Maybe (Map.Map String Type) }
inferArguments allowGroundSkip seed expected resultType defs evaluate names params args
  | A.all isSimpleEvalArg args =
      let slots = inferenceParams params (A.length args)
          mentionsAnyName = mayReferTo (hasTypeParam names)
          isGroundSlot i = allowGroundSkip && case A.index slots i of
            Just p | not p.rest && not (Library.isPredicate p) && not (Library.isEnumeration p) ->
              not (mentionsAnyName p.ty)
            _ -> false
      in { types: A.mapWithIndex (\i arg -> if isGroundSlot i then Nothing else Just (evaluate TInfer arg)) args
         , ctxs: []
         , preEvidence: Nothing
         , rawResultEv: Nothing
         }
  | otherwise =
  let -- Reuse const-assertion inference for literal arguments. An existing
      -- variable retains its ordinary type and mutability.
      constParam = case _ of
        TNamed _ name [] -> A.any (\param -> param.name == name && param.modifier == "const") names
        TIntersection parts -> A.any constParam parts
        _ -> false
      literal arg = case arg of
        ArrayLit _ _ -> true
        ObjectLit _ _ -> true
        _ -> false
      -- A constrained type parameter can provide a contextual object
      -- shape before its actual type argument is known. Pass only the
      -- constraints that correspond to fresh objects, leaving unrelated
      -- properties and other parameters free for ordinary inference.
      literalShape props bound =
        let selected f = A.any (\prop -> prop.name == f.name && case prop.value of
              Literal _ _ _ -> true
              Template _ _ -> true
              _ -> false) props
            selectHints t = case fieldsOf defs t of
              Just fs | not (A.null fs) -> Just (TObject (A.filter selected fs))
              _ -> Nothing
            options = case resolve defs bound of
              TUnion ts -> A.mapMaybe selectHints ts
              t -> A.fromFoldable (selectHints t)
        in if A.null options then TInfer else union options
      -- The fixed object in an open intersection can provide literal
      -- contexts before the free parameter is inferred from the source.
      fixedFields (TIntersection parts) | A.any (freeParameter names) parts =
        A.filter (not <<< freeParameter names) parts
      fixedFields _ = []
      hint (TNamed _ alias args') obj@(ObjectLit _ _)
        | Just arg <- identityArgument defs alias args' = hint arg obj
        | Just body@(TMapped m) <- mappedAlias defs alias args', inferred m.rename = hint body obj
      -- A homomorphic map nested inside a reverse mapped property
      -- contextualizes a fresh array by position, like a direct argument.
      hint (TMapped m) (ObjectLit _ props)
        | inferred m.rename, TKeyOf (TNamed _ n []) <- inferenceDomain names m.keys
        , Just owner <- A.find (\p -> p.name == n) names =
          -- A reverse map with a restricted domain infers each admitted
          -- key independently. Keep the singleton for a fresh property,
          -- without making the object readonly or freezing nested objects.
          let restricted = case m.keys of
                TIntersection _ | identityMap (m { keys = inferenceDomain names m.keys }) ->
                  fieldsOf defs owner.constraint
                _ -> Nothing
              tupleInput value
                | dependent value = TInfer
                | owner.modifier == "const", literal value || freshMember value =
                    (evaluate TInfer (Cast (first value) value (TNamed (-1) "const" []))).ty
                | Cast _ _ _ <- value = (evaluate TInfer value).ty
                | otherwise = widen (evaluate TInfer value).ty
              input p = case restricted >>= fieldNamed p.name of
                Just f | freshMember p.value, narrowElement f.ty || primitiveConstraint defs f.ty ->
                  case (evaluate TInfer p.value).ty of
                    t@(TLiteral _ _) -> t
                    _ -> TInfer
                Just f | ObjectLit _ _ <- p.value -> hint f.ty p.value
                _ | Arrow _ _ _ _ _ _ <- p.value, identityMap m, not (inferred owner.constraint)
                  , Just f <- namedMemberField defs p.name owner.constraint -> f.ty
                -- Keep independent tuple slots separate so they can
                -- supply the type of sibling callbacks in the map.
                _ | ArrayLit _ xs <- p.value, TTuple _ elements <- inferencePattern defs m.value
                  , not (A.any restSlot elements) ->
                    syntheticTuple false (map tupleInput xs)
                _ -> hint m.value p.value
              member p = { at: p.at, name: p.name, numeric: p.numeric, kind: NamedKey
                         , optional: false, ty: input p }
              fields = A.filter (not <<< inferred <<< _.ty) (map member props)
          in if A.null fields then TInfer else TObject fields
      hint (TNamed _ alias args') (ArrayLit _ xs)
        | Just (AliasBody ps (TMapped m) _ _ _) <- lookupDef alias defs, identityMap m
        , TKeyOf owner <- m.keys
        , TIndexed _ _ _ <- substitute (instantiate ps (map _.ty args')) owner
        , A.all simple xs =
          syntheticTuple false (map (\arg -> (evaluate TInfer arg).ty) xs)
      hint (TUnion arms) (ObjectLit _ props)
        | fields <- A.concatMap fixedFields arms, not (A.null fields) = literalShape props (union fields)
      hint ty@(TIntersection _) (ObjectLit _ props)
        | fields <- fixedFields ty, not (A.null fields) = literalShape props (union fields)
      hint ty@(TIntersection _) obj@(ObjectLit _ _) = literalInputs defs ty obj
      hint ty (ObjectLit _ props) = case ty of
        TNamed _ n [] | Just v <- A.find (\item -> item.name == n) names, not (inferred v.constraint) ->
          literalShape props v.constraint
        _ | TObject fs <- inferencePattern defs ty ->
          let context f = case A.find (\item -> item.name == f.name) props of
                Just prop -> f { ty = hint f.ty prop.value }
                _ -> f { ty = TInfer }
              fields = A.filter (not <<< inferred <<< _.ty) (map context fs)
          in if A.null fields then TInfer else TObject fields
        _ -> TInfer
      -- A primitive-constrained member is a literal inference site,
      -- even when the object shape comes from a generic alias.
      hint ty (ArrayLit _ xs) | not (A.null xs), A.all simple xs
        , narrowArray (inferencePattern defs ty) =
          TArray (union (map (\arg -> (evaluate TInfer arg).ty) xs))
      -- A producer in a reverse mapped argument determines the input
      -- of sibling callbacks. Preserve the fresh value of a const slot
      -- before the producer's return type is widened.
      hint (TFunction [] ps (TIndexed _ owner _)) (Arrow _ _ [] TInfer spec [Return _ value])
        | constParam owner, not (spec.async || spec.generator)
        , simple value || (case value of
            Template _ _ -> true
            Unary _ sign (Literal _ _ _) -> sign == "+" || sign == "-"
            ArrayLit _ _ -> not (dependent value)
            ObjectLit _ _ -> not (dependent value)
            _ -> false) =
          let frozen = evaluate TInfer (Cast (first value) value (TNamed (-1) "const" []))
          in TFunction [] ps frozen.ty
      hint ty arg | freshMember arg && narrowSlot ty = case (evaluate TInfer arg).ty of
        t@(TLiteral _ _) -> t
        _ -> TInfer
      hint _ _ = TInfer
      dependent = contextDependent
      literalReturns (Arrow _ _ _ TInfer _ body) = case A.concatMap returns body of
        [] -> false
        values -> A.all simple values
      literalReturns (ObjectLit _ ps) = A.any (\p -> simple p.value) ps
      literalReturns (ArrayLit _ xs) = not (A.null xs) && A.any simple xs
      literalReturns (Conditional _ _ a b) = literalReturns a || literalReturns b
      literalReturns _ = false
      needsArrayElems xs = A.null xs || A.any (\x -> dependent x || hasFreshObject x || simple x || case x of
        Template _ _ -> true
        Unary _ "await" _ -> true
        Unary _ op (Literal _ _ TNumber) -> op == "-" || op == "+"
        Call _ _ [] _ -> true
        New _ _ [] _ -> true
        _ -> false) xs
      hasFreshObject = case _ of
        ObjectLit _ _ -> true
        ArrayLit _ xs -> needsArrayElems xs
        Conditional _ _ a b -> hasFreshObject a || hasFreshObject b
        Binary _ _ op _ b | op == "||" || op == "??" -> hasFreshObject b
        _ -> false
      objectReturns (Arrow _ _ _ TInfer _ body) = case A.concatMap returns body of
        [] -> false
        values -> A.any hasFreshObject values
      objectReturns e = hasFreshObject e
      callReturns (Arrow _ _ _ TInfer _ body) = case A.concatMap returns body of
        [] -> false
        values -> A.any isCallReturn values
        where
        isCallReturn (Call _ _ _ _) = true
        isCallReturn (New _ _ _ _) = true
        isCallReturn (Arrow _ _ _ TInfer _ innerBody) = A.any isCallReturn (A.concatMap returns innerBody)
        isCallReturn (Unary _ "await" inner) = isCallReturn inner
        isCallReturn (Conditional _ _ a b) = isCallReturn a || isCallReturn b
        isCallReturn _ = false
      callReturns (Call _ _ [] _) = true
      callReturns (Conditional _ _ a b) = callReturns a || callReturns b
      callReturns _ = false
      isNewExpr (New _ _ [] _) = true
      isNewExpr (Conditional _ _ a b) = isNewExpr a || isNewExpr b
      isNewExpr _ = false
      unannotatedArrow (Arrow _ _ ps _ _ _) = A.any (inferred <<< _.ty) ps
      unannotatedArrow _ = false
      isPartialObjectLit (ObjectLit _ ps) =
        not (A.any (isSpread <<< _.value) ps) && A.any (\pr -> dependent pr.value) ps
      isPartialObjectLit _ = false
      stripDepObj = case _ of
        ObjectLit st ps | not (A.any (isSpread <<< _.value) ps) ->
          let keepProp pr = case pr.value of
                Arrow _ _ ps' _ _ _ | not (A.any (inferred <<< _.ty) ps') -> Just pr
                ObjectLit _ _ | dependent pr.value -> map (\inner -> pr { value = inner }) (stripDepObj pr.value)
                v | not (dependent v) -> Just pr
                _ -> Nothing
              kept = A.mapMaybe keepProp ps
          in if A.null kept then Nothing else Just (ObjectLit st kept)
        _ -> Nothing
      anyRestElement ty =
        let defs' = parameters defs names
            boundDefs = foldl (\d p ->
              if inferred p.constraint || usesOwner p.name "" p.constraint then d
              else Map.insert p.name (AliasBody [] p.constraint (-1) (-1) false) d) defs' names
            go d envDefs t
              | d >= 8 = false
              | otherwise = case resolve envDefs t of
                  TAny -> true
                  TArray el -> isAny (resolve envDefs el)
                  TReadonlyArray el -> isAny (resolve envDefs el)
                  TTuple _ slots -> A.any (\s -> restSlot s && go (d + 1) envDefs (slotType s)) slots
                  TNamed _ n [] | Just (Parameter b) <- Map.lookup n envDefs, not (inferred b) -> go (d + 1) envDefs b
                  TConditional _ _ _ yes no -> go (d + 1) envDefs yes || go (d + 1) envDefs no
                  TUnion ts -> A.any (go (d + 1) envDefs) ts
                  _ -> false
        in go 0 defs' ty || go 0 boundDefs ty
      -- Primitive constraints keep fresh literals narrow while
      -- inferring a union from the elements of a single array argument.
      narrowElement (TNamed _ n []) = case A.find (\p -> p.name == n) names of
        Just { constraint: TKeyOf _ } -> true
        Just p -> p.modifier == "const" || primitiveConstraint defs p.constraint
        Nothing -> false
      narrowElement (TKeyOf (TNamed _ n [])) = A.any (\p -> p.name == n) names
      narrowElement (TUnion ts) = A.any narrowElement ts
      narrowElement (TIntersection ts) = A.any narrowElement ts
      narrowElement _ = false
      -- A projected tuple slot preserves singleton keys until the
      -- enclosing map can use them to type its dependent callbacks.
      narrowSlot (TIndexed _ (TNamed _ n []) _) = case A.find (\p -> p.name == n) names of
        Just p -> case resolve defs p.constraint of
          TTuple _ slots' -> A.all (narrowElement <<< slotType) slots'
          TArray t -> narrowElement t
          TReadonlyArray t -> narrowElement t
          _ -> false
        _ -> false
      narrowSlot ty = narrowElement ty
      tupleSlotHint ts count pos =
        let prefix = A.takeWhile (not <<< restSlot) ts
            start = A.length prefix
            suffix = A.drop (start + 1) ts
            boundary = count - A.length suffix
            middle = case A.index ts start of
              Just s@(TSlot _ _ _ true (TArray _)) -> Just (slotType s)
              Just s@(TSlot _ _ _ true (TReadonlyArray _)) -> Just (slotType s)
              _ -> Nothing
        in if pos < start then map slotType (A.index prefix pos)
           else if pos >= boundary && not (A.any restSlot suffix) then map slotType (A.index suffix (pos - boundary))
           else middle
      tupleConstraint t = case resolve defs t of
        TTuple _ ts -> Just ts
        TUnion arms -> A.findMap (\arm -> case resolve defs arm of
          TTuple _ ts -> Just ts
          _ -> Nothing) arms
        _ -> Nothing
      narrowArray (TUnion ts) = A.any narrowArray ts
      narrowArray (TArray t) = narrowElement t
      narrowArray (TReadonlyArray t) = narrowElement t
      narrowArray _ = false
      freshMember (Identifier _ _) = true
      freshMember (Unary _ op (Literal _ _ TNumber)) = op == "-" || op == "+"
      freshMember (Template _ _) = true
      freshMember arg = simple arg
      simple (Literal _ _ _) = true
      simple _ = false
      mutableContext (TArray _) = true
      mutableContext (TUnion ts) = A.any mutableContext ts
      mutableContext _ = false
      -- Form provisional tuple and object shapes before checking dependent
      -- functions. Only descend through a map where the child itself
      -- supplies a mapped context. Ordinary arrays retain array inference.
      provisional plan arg =
        let member value
              | literal value, Just child <- conditionalMap defs plan.value = provisional child value
              | dependent value = TUnknown
              | otherwise = (evaluate TInfer value).ty
            projected = case _ of
              TIndexed _ owner _ -> sameType owner plan.owner
              TNamed _ _ inputs -> A.any (projected <<< _.ty) inputs
              TUnion choices -> A.any projected choices
              TLiteral _ _ -> true
              _ -> false
            slot i value =
              let supplied ts = case A.index ts i of
                    Just t -> projected (slotType t)
                    _ -> false
                  actual = member value
              in if A.any supplied plan.slots then actual else widen actual
            field p = { at: p.at, name: p.name, kind: NamedKey, numeric: p.numeric
                      , optional: false, ty: widen (member p.value) }
            -- Spreads and computed names need the checker's key
            -- normalization. Only replace explicit dependent members.
            simpleKey p = inferred p.computed && not (isSpread p.value) && case p.keyExpr of
              Nothing -> true
              _ -> false
            keyed ps = case (evaluate TInfer arg).ty of
              TObject fs ->
                let add acc p = if literal p.value || dependent p.value
                      then Map.insert p.at (widen (member p.value)) acc else acc
                    values = foldl add Map.empty ps
                    fill f = f { ty = fromMaybe f.ty (Map.lookup f.at values) }
                in TObject (map fill fs)
              t -> t
        in case arg of
          ArrayLit _ xs | not (A.any isSpread xs) -> syntheticTuple false (A.mapWithIndex slot xs)
          ObjectLit _ ps | A.all simpleKey ps -> TObject (map field ps)
          ObjectLit _ ps -> keyed ps
          _ -> (evaluate TInfer arg).ty
      -- Context supplies the signatures of dependent arguments. Keep
      -- independent fields and widened primitives from the source.
      completeShape source checked = case source, checked of
        TUnknown, _ -> checked
        TTuple info xs, TTuple _ ys | A.length xs == A.length ys ->
          TTuple info (A.zipWith completeShape xs ys)
        TObject xs, TObject ys | A.length xs == A.length ys ->
          let field f g = if sameField f g then f { ty = completeShape f.ty g.ty } else g
          in TObject (A.zipWith field xs ys)
        _, _ -> source
      needsTupleOrLiteral d ty
        | d >= 6 = false
        | otherwise = case resolve defs ty of
            TTuple _ _ -> true
            TLiteral _ _ -> true
            TEnumMember _ _ _ _ -> true
            TUnion _ -> true
            TArray el -> needsTupleOrLiteral (d + 1) el
            TReadonlyArray el -> needsTupleOrLiteral (d + 1) el
            TNamed _ _ as -> A.any (needsTupleOrLiteral (d + 1) <<< _.ty) as
            _ -> false
      hasArrayContextHint p =
        not (Map.isEmpty resultHints) && A.any (\v -> case Map.lookup v.name resultHints of
          Just h | usesOwner v.name "" p.ty -> needsTupleOrLiteral 0 h
          _ -> false) names
      hasUsefulResultHint p =
        not (Map.isEmpty resultHints) && A.any (\v -> case Map.lookup v.name resultHints of
          Just h | usesOwner v.name "" p.ty ->
            let rh = resolve defs h
            in not (isAny rh || sameType rh TUnknown || inferred rh || case rh of
              TObject [] -> true
              _ -> false)
          _ -> false) names
      defer i arg | literal arg, Just p <- A.index slots i, not p.rest
        , Just { name, plan } <- conditionalOwner defs names p.ty =
          let candidate = provisional plan arg
              target = substitute (Map.singleton name candidate) p.ty
              checked = evaluate target arg
          in Just (checked { ty = completeShape candidate checked.ty })
      defer i arg | literal arg, Just p <- A.index slots i, p.rest
        , Just owner <- mappedOwner defs names p.ty, owner.modifier == "const" =
          Just (evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" [])))
      defer i arg = case arg, A.index slots i of
        Cast _ (ArrayLit _ _) (TNamed _ "const" []), Just p
          | mutableContext (inferencePattern defs p.ty) ->
              Just (evaluate (TArray TInfer) arg)
        Cast _ inner (TNamed _ "const" []), Just p
          | not p.rest
          , (case inner of
              ArrayLit _ _ -> true
              ObjectLit _ _ -> true
              _ -> false)
          , TNamed _ n [] <- p.ty
          , Just v <- A.find (\item -> item.name == n) names
          , not (inferred v.constraint) ->
              Just (evaluate v.constraint arg)
        Template _ _, Just p | not p.rest, TTemplate _ _ <- inferencePattern defs p.ty ->
          Just (evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" [])))
        Template _ _, Just p | not p.rest, TNamed _ n [] <- p.ty, Just v <- A.find (\item -> item.name == n) names
          , v.modifier == "const" || Interpolation.stringConstraint defs v.constraint ->
              Just (evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" [])))
        _, Just p | not p.rest, literal arg && constParam p.ty ->
          let bound = case p.ty of
                TNamed _ name [] -> fromMaybe TInfer (map _.constraint (A.find (\n -> n.name == name) names))
                _ -> TInfer
              candidate = evaluate bound (Cast (first arg) arg (TNamed (-1) "const" []))
          in Just (if assignable defs candidate.ty bound then candidate else evaluate TInfer arg)
        ObjectLit _ _, Just p | hasUsefulResultHint p && (case p.ty of
          TNamed _ _ [] -> dependent arg || Map.any (\h -> literalHint h || hasObjectShape h) resultHints
          _ -> A.all (\v -> not (usesOwner v.name "" p.ty) || Map.member v.name resultHints) names) -> Nothing
        ObjectLit _ ps, Just p | TNamed _ n [] <- p.ty
          , A.any (\pr -> case pr.value of
              ArrayLit _ [] -> true
              _ -> false) ps
          , A.any dependent args -> Nothing
        ObjectLit _ _, Just p | TNamed _ n [] <- p.ty, dependent arg
          , Just bound <- Map.lookup n resultHints
          , inputs <- literalInputs defs bound arg, not (inferred inputs) -> Just (evaluate inputs arg)
        ObjectLit _ _, Just p | isPartialObjectLit arg -> case stripDepObj arg of
          Just nonDep -> Just (evaluate (hint p.ty nonDep) nonDep)
          Nothing | (case mappedOwner defs names p.ty of
              Just owner -> owner.modifier /= "const"
              Nothing -> false) || A.any (\v -> usesOwner v.name "" p.ty && (not (inferred v.constraint) || Map.member v.name resultHints || A.any (\q -> q.at /= p.at && usesOwner v.name "" q.ty) params)) names -> Nothing
          Nothing -> Just (evaluate (hint p.ty arg) arg)
        ObjectLit _ _, Just p -> Just (evaluate (hint p.ty arg) arg)
        ArrayLit _ xs, Just p | not p.rest, mappedIntersection defs names p.ty ->
            Just (evaluate (syntheticTuple false (map (const TInfer) xs)) arg)
        ArrayLit _ xs, Just p | not p.rest, Just owner <- mappedOwner defs names p.ty ->
          if owner.modifier == "const" then
            let frozen = evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" []))
            in Just (case resolve defs owner.constraint, frozen.ty of
              TArray _, TTuple info ts -> frozen { ty = TTuple (info { readonly = false }) ts }
              _, _ -> frozen)
          else
            let input = case p.ty of
                  TMapped m -> hint m.value
                  TNamed _ n ts | Just (TMapped m) <- mappedAlias defs n ts -> hint m.value
                  _ -> const TInfer
            in Just (evaluate (syntheticTuple false (map input xs)) arg)
        ArrayLit _ xs, Just p | not (A.null xs), A.all simple xs, narrowArray (inferencePattern defs p.ty) ->
          let tuple = evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" []))
          in Just (case tuple.ty of
            TTuple _ elements -> tuple { ty = TArray (union elements) }
            _ -> tuple)
        -- A fresh tuple contributes each key before dependent bounds
        -- such as keyof T[K] are resolved. Leave unconstrained slots open.
        ArrayLit _ xs, Just p | not (A.any isSpread xs), TTuple _ ts <- resolve (parameters defs names) p.ty ->
          let context pos x = case tupleSlotHint ts (A.length xs) pos of
                Just slotTy | narrowElement slotTy -> hint slotTy x
                _ -> TInfer
          in if A.any dependent xs then
               let evalSlot pos x =
                     if dependent x then { ty: TInfer, errors: [] }
                     else case tupleSlotHint ts (A.length xs) pos of
                       Just slotTy | narrowElement slotTy -> evaluate (hint slotTy x) x
                       _ -> evaluate TInfer x
                   parts = A.mapWithIndex evalSlot xs
               in Just { ty: syntheticTuple false (map _.ty parts), errors: [] }
             else Just (evaluate (syntheticTuple false (A.mapWithIndex context xs)) arg)
        ArrayLit _ xs, Just p | not (A.any isSpread xs)
          , TNamed _ n [] <- p.ty, not (constParam p.ty)
          , Just v <- A.find (\item -> item.name == n) names, not (inferred v.constraint)
          , Just ts <- tupleConstraint v.constraint
          , not (dependent arg) || (A.null ts && not (hasUsefulResultHint p) && not (A.any unannotatedArrow xs)) ->
          let context pos x = case tupleSlotHint ts (A.length xs) pos of
                Just slotTy | narrowElement slotTy -> hint slotTy x
                _ -> TInfer
          in Just (evaluate (syntheticTuple false (A.mapWithIndex context xs)) arg)
        ArrayLit _ xs, Just p | hasUsefulResultHint p && (needsArrayElems xs || hasArrayContextHint p) -> Nothing
        ArrayLit _ _, Just p | not (dependent arg), p.rest, isNothing (Library.restType p)
          , (case p.ty of
              TNamed _ n [] | A.any (\v -> v.name == n) names -> false
              _ -> true)
          , anyRestElement p.ty ->
            Just (evaluate (TArray TAny) arg)
        Call _ callee [] callArgs, Just p | hasUsefulResultHint p
          , A.any dependent callArgs || (case resolve defs (evaluate TInfer callee).ty of
              TFunction ns _ _ -> not (A.null ns)
              TObject fs -> A.any (\f -> isCall f && case f.ty of
                TFunction ns _ _ -> not (A.null ns)
                _ -> false) fs
              _ -> true) -> Nothing
        Conditional _ _ _ _, Just p | hasUsefulResultHint p && (hasFreshObject arg || callReturns arg) -> Nothing
        ArrayLit _ _, Just p | Just ts <- sequenceTupleHint defs p.ty
          , not (A.any restSlot ts) ->
          Just (evaluate (TReadonlyArray (syntheticTuple false (map (const TInfer) ts))) arg)
        Call _ _ _ _, Just p | Just ts <- sequenceTupleHint defs p.ty
          , not (A.any restSlot ts) ->
          Just (evaluate (TReadonlyArray (syntheticTuple false (map (const TInfer) ts))) arg)
        Conditional _ _ _ _, Just p | Just ts <- sequenceTupleHint defs p.ty
          , not (A.any restSlot ts) ->
          Just (evaluate (TReadonlyArray (syntheticTuple false (map (const TInfer) ts))) arg)
        Chain _ _ _, Just p | Just ts <- sequenceTupleHint defs p.ty
          , not (A.any restSlot ts) ->
          Just (evaluate (TReadonlyArray (syntheticTuple false (map (const TInfer) ts))) arg)
        Binary _ _ op _ _, Just p | (op == "??" || op == "||")
          , Just ts <- sequenceTupleHint defs p.ty
          , not (A.any restSlot ts) ->
          Just (evaluate (TReadonlyArray (syntheticTuple false (map (const TInfer) ts))) arg)
        -- A type parameter may expose its call signature only after
        -- substitution of other arguments, its constraint or its default.
        -- Functions nested in array arguments need the same delayed
        -- contextual typing as a callback supplied directly.
        ArrayLit start xs, Just p | A.any dependent xs && A.any (not <<< dependent) xs
          , not (A.any isSpread xs), isArrayParam p.ty ->
            Just (evaluate TInfer (ArrayLit start (A.filter (not <<< dependent) xs)))
        ArrayLit _ _, Just p | dependent arg, arrayOfCallbacks p.ty -> Nothing
        Arrow _ _ _ _ _ _, _ | dependent arg -> Nothing
        Conditional _ _ _ _, _ | dependent arg -> Nothing
        Binary _ _ op _ _, _ | (op == "&&" || op == "||" || op == "??") && dependent arg -> Nothing
        -- A contextual result can distinguish literal returns even
        -- for a callback without untyped parameters.
        _, _ | literalReturns arg, Map.any literalHint resultHints -> Nothing
        _, Just p | objectReturns arg, hasUsefulResultHint p -> Nothing
        _, Just p | callReturns arg, hasUsefulResultHint p -> Nothing
        -- A factory receiving contextual callbacks may itself return
        -- a callback. Infer its inputs from the other arguments first.
        Call _ _ _ nested, Just p | A.any dependent nested
          , TFunction [] _ _ <- singleSignature (resultContext defs (inferencePattern defs (fromMaybe p.ty (Library.restType p)))) -> Nothing
        Call _ callee _ nested, Just p | A.any dependent nested
          , (case callee of
              Member _ _ _ -> false
              _ -> true)
          , (case p.ty of
              TNamed _ _ [] -> false
              _ -> true)
          , constrainedResult p.ty -> Nothing
        New _ callee [] newArgs, Just p
          | (not (A.null newArgs) || (case resolve defs (evaluate TInfer callee).ty of
              TObject fs -> A.any (\f -> isConstruct f && case f.ty of
                TFunction ns _ _ -> not (A.null ns)
                _ -> false) fs
              TFunction ns _ _ -> not (A.null ns)
              _ -> true))
          , (not (Map.isEmpty resultHints) && A.any (\v -> Map.member v.name resultHints && usesOwner v.name "" p.ty) names)
            || (i > 0 && not (A.any dependent (A.take i args)) && A.any (\v -> usesOwner v.name "" p.ty) names) -> Nothing
        Call _ _ [] _, Just p
          | hasUsefulResultHint p
            || (i > 0 && A.any (\v -> usesOwner v.name "" p.ty) names && A.any dependent (A.take i args)) -> Nothing
        -- A producer can supply early evidence while its return still
        -- needs a tuple or discriminant context.
        Arrow _ _ _ TInfer _ body, _ | A.any fresh body -> Just (callback seed i arg).typed
        -- A concrete parameter independent of all call type parameters
        -- provides direct contextual typing to uninstantiated calls/news.
        Call _ _ [] _, Just p | not (A.any (\v -> usesOwner v.name "" p.ty) names) ->
          Just (evaluate (fromMaybe p.ty (Library.restType p)) arg)
        New _ _ [] _, Just p | not (A.any (\v -> usesOwner v.name "" p.ty) names) ->
          Just (evaluate (fromMaybe p.ty (Library.restType p)) arg)
        _, _ -> Just (evaluate TInfer arg)
      -- A nested call can return a wrapper around a constrained type
      -- parameter. Its callback may rely on the enclosing constraint.
      constrainedResult ty = A.any (\p -> not (inferred p.constraint) && usesOwner p.name "" ty) names
      fresh (Return _ v) = literal v
      fresh _ = false
      callable t = case resolve defs t of
        TFunction _ _ _ -> true
        TObject fs -> A.any isCall fs
        TUnion ts -> A.length (A.filter callable ts) == 1
        _ -> false
      isArrayParam t = case resolve defs t of
        TArray (TNamed _ n []) -> A.any (\v -> v.name == n) names
        TReadonlyArray (TNamed _ n []) -> A.any (\v -> v.name == n) names
        _ -> false
      arrayOfCallbacks t = case resolve defs t of
        TArray item -> callable item
        TReadonlyArray item -> callable item
        _ -> false
      collect p result candidatesSoFar = case result of
        Just r | p.rest, Nothing <- Library.restType p -> candidatesSoFar
        Just r -> inferFrom defs names (fromMaybe (optional p.optional p.ty) (Library.restType p)) r.ty candidatesSoFar
        Nothing -> candidatesSoFar
      slots = inferenceParams params (A.length args)
      -- A non-rest parameter mentioning none of the call's type parameters
      -- contributes zero inference candidates and needs no Round-1 evaluation;
      -- `checkArg` evaluates it once directly against its concrete target.
      mentionsAnyName = mayReferTo (\n -> A.any (\v -> v.name == n) names)
      isGroundSlot i = allowGroundSkip && case A.index slots i of
        Just p | not p.rest && not (Library.isPredicate p) && not (Library.isEnumeration p) ->
          not (mentionsAnyName p.ty)
        _ -> false
      isSolvedIndexedObj ev i arg = case arg, A.index slots i of
        ObjectLit _ _, Just p | i > 0 && not p.rest, TIndexed _ _ _ <- p.ty ->
          not (mayReferTo (\n -> A.any (\v -> v.name == n) names && not (Map.member n ev.outputs)) p.ty)
        _, _ -> false
      -- A preceding argument can determine the complete context of a
      -- nested factory. Apply only known inputs, before the factory
      -- tries to infer its result from weaker evidence such as keys.
      -- Partially annotated callbacks still contribute their explicitly
      -- typed parameters in Round 1 before contextualizing unannotated ones.
      annotatedCallbackEvidence p arg ev = case arg of
        Arrow _ _ ps ret _ _
          | A.any (inferred <<< _.ty) ps
          , A.any (\q -> not (inferred q.ty) && not (isAny q.ty)) ps || (not (inferred ret) && not (isAny ret)) ->
            case resolve defs (fromMaybe (optional p.optional p.ty) (Library.restType p)) of
              TFunction _ targetPs targetRet ->
                let rps = A.takeWhile (not <<< _.rest) (runtimeParameters targetPs)
                    ev1 = foldZip (\acc tp qp ->
                      if not (inferred qp.ty) && not (isAny qp.ty)
                      then inferScoped defs names Nothing [] true 0 [] tp.ty qp.ty acc
                      else acc) ev rps ps
                in if not (inferred ret) && not (isAny ret)
                   then inferFrom defs names targetRet ret ev1
                   else ev1
              _ -> ev
        _ -> ev
      ordinary state arg =
        let i = state.i
            slot = A.index slots i
            ground = isGroundSlot i
            solvedObj = not ground && isSolvedIndexedObj state.evidence i arg
            skipSlot = ground || solvedObj
            depArg = contextDependent arg
            result =
              if skipSlot then Nothing
              else case arg, slot of
                Call _ _ _ _, Just p | i > 0
                  , target@(TNamed _ _ ts) <- fromMaybe p.ty (Library.restType p), not (A.null ts)
                  , used <- A.filter (\v -> usesOwner v.name "" target) names, not (A.null used)
                  , (if dependent arg then A.any else A.all) (\v -> Map.member v.name state.evidence.outputs) used ->
                    Just (callback state.evidence i arg).typed
                New _ _ [] _, Just p | i > 0
                  , target <- fromMaybe p.ty (Library.restType p)
                  , used <- A.filter (\v -> usesOwner v.name "" target) names, not (A.null used)
                  , A.all (\v -> Map.member v.name state.evidence.outputs) used ->
                    Just (callback state.evidence i arg).typed
                _, _ -> defer i arg
            annCbFired = not skipSlot && isNothing result && case arg of
              Arrow _ _ ps ret _ _ ->
                A.any (inferred <<< _.ty) ps
                  && (A.any (\q -> not (inferred q.ty) && not (isAny q.ty)) ps || (not (inferred ret) && not (isAny ret)))
              _ -> false
            evidence =
              if skipSlot then state.evidence
              else case slot of
                Just p -> case result of
                  Nothing -> if annCbFired then annotatedCallbackEvidence p arg state.evidence else state.evidence
                  Just _ -> collect p result state.evidence
                _ -> state.evidence
            stepClean = state.clean && not solvedObj && not (isSpread arg) &&
              (ground || if depArg then isNothing result && not annCbFired
               else isJust result && not (literal arg) && case arg of
                 Arrow _ _ _ _ _ _ -> false
                 _ -> true)
        in { i: i + 1, evidence, results: Cons result state.results, skipped: Cons skipSlot state.skipped, clean: stepClean }
      preliminary = foldl ordinary { i: 0, evidence: seed, results: Nil, skipped: Nil, clean: true } args
      early = A.reverse (A.fromFoldable preliminary.results)
      skippedEarly = A.reverse (A.fromFoldable preliminary.skipped)
      initialEvidence = case A.last params of
        Just p | p.rest, TNamed _ n [] <- p.ty
          , Just variable <- A.find (\v -> v.name == n) names
          , Just bound <- Rest.arrayBound defs variable
          , not (Map.member n preliminary.evidence.inputs)
          , not (Map.member n preliminary.evidence.outputs)
          , not (A.any isSpread args) ->
            let from = A.length params - 1
                tailEarly = A.drop from early
                tailResolved = A.catMaybes tailEarly
            in if A.length tailResolved == A.length tailEarly && A.length tailEarly == max 0 (A.length args - from) then
                 let keep = variable.modifier == "const" || case bound of
                       TArray element -> primitiveConstraint defs element
                       TReadonlyArray element -> primitiveConstraint defs element
                       _ -> false
                     readonly = variable.modifier == "const" && case bound of
                       TReadonlyArray _ -> true
                       _ -> false
                     packed = normalizeTuple { at: -1, starts: [], readonly }
                       (map (\r -> if keep then r.ty else widen r.ty) tailResolved)
                 in preliminary.evidence { outputs = Map.insert n packed preliminary.evidence.outputs }
               else preliminary.evidence
        _ -> preliminary.evidence
      -- The expected result can guide a callback returned by the call.
      -- Consider only parameters left unsolved by ordinary arguments.
      -- A competing call signature is ambiguous.
      usesThenableUnion name = A.any (hasThenableParam 0 <<< _.ty) params
        where
        hasThenableParam d ty
          | d >= 6 = false
          | otherwise = case ty of
              TUnion ts ->
                A.any (\t -> case t of
                  TNamed _ n [] -> n == name
                  _ -> false) ts
                && A.any (\t -> case thenableArg defs t of
                  Just (TNamed _ n []) -> n == name
                  _ -> false) ts
              TArray el -> hasThenableParam (d + 1) el
              TReadonlyArray el -> hasThenableParam (d + 1) el
              TNamed _ _ as' -> A.any (hasThenableParam (d + 1) <<< _.ty) as'
              TTuple _ xs -> A.any (hasThenableParam (d + 1) <<< slotType) xs
              _ -> false
      unwrapThenableHint k ty = case ty of
        TUnion [a, pl] | usesThenableUnion k, Just u <- thenableArg defs pl, sameType a u -> a
        TUnion [pl, a] | usesThenableUnion k, Just u <- thenableArg defs pl, sameType a u -> a
        _ -> ty
      rawResultEv
        | isAny expected || inferred expected || not (A.any needsInputs args) = Nothing
        | otherwise = Just (resultEvidence defs names resultType expected)
      resultHints = case rawResultEv of
        Nothing -> Map.empty
        Just ev -> Map.mapMaybeWithKey (\k ty -> Just (unwrapThenableHint k ty)) ev
      isLiteral (TLiteral _ _) = true
      isLiteral (TEnumMember _ _ _ _) = true
      isLiteral _ = false
      literalHint t = case resolve defs t of
        TUnion ts -> A.any isLiteral ts
        other -> isLiteral other
      needsInputs (Arrow _ _ _ _ _ _) = true
      needsInputs (ObjectLit _ _) = true
      needsInputs (ArrayLit _ _) = true
      needsInputs (Literal _ _ _) = true
      needsInputs (New _ _ [] _) = true
      needsInputs (Call _ _ [] _) = true
      needsInputs (Conditional _ _ a b) = needsInputs a || needsInputs b
      needsInputs _ = false
      hasObjectShape = hasObjectShapeAt 0
      hasObjectShapeAt d ty
        | d >= 16 = false
        | otherwise = case resolve defs ty of
            TObject [] -> false
            TObject _ -> true
            TArray _ -> true
            TReadonlyArray _ -> true
            TTuple _ _ -> true
            TUnion parts -> A.any (hasObjectShapeAt (d + 1)) parts
            TIntersection parts -> A.any (hasObjectShapeAt (d + 1)) parts
            _ -> false
      fallback allowLiterals allowObjects allowCalls p scope = case Map.lookup p.name resultHints of
        Just t ->
          let bound = substitute scope p.constraint
              viable fn = inferred bound || assignable defs fn bound
              objectShape = hasObjectShape
              input ty = case shape ty of
                fn@(TFunction ns ps _) | viable fn -> Just (TFunction ns ps TInfer)
                tuple@(TTuple _ _) | viable tuple -> Just tuple
                obj@(TObject fs) | (allowObjects || allowCalls) && viable obj ->
                  let member f = case resolve defs f.ty of
                        TFunction [] _ _ -> f
                        _ -> f { ty = TInfer }
                      hints = map member fs
                  in if A.all (inferred <<< _.ty) hints then Nothing else Just (TObject hints)
                _ -> Nothing
          in case resolve defs t of
            literals | allowLiterals, literalHint literals, viable literals -> Just literals
            objChoice | allowObjects, objectShape objChoice, viable objChoice -> Just t
            callChoice | allowCalls, not (isAny callChoice || sameType callChoice TUnknown || inferred callChoice), viable callChoice -> Just t
            TUnion choices -> case A.mapMaybe input choices of
              [one] -> Just one
              _ -> Nothing
            _ -> input t
        Nothing -> Nothing
      resultInputs _ = if isAny expected || inferred expected then Map.empty else signatureInputs defs names resultType expected
      contexts arg evidence =
        let hasHints = not (Map.isEmpty resultHints)
            allowLiterals = hasHints && literalReturns arg
            allowObjects = hasHints && objectReturns arg
            allowCalls = hasHints && (callReturns arg || isNewExpr arg)
            candidates = Map.union (preferred defs names evidence) (resultInputs unit)
            candidate p t = if inferred p.constraint then widenFor defs evidence p.name t else t
            isNullishOnly ty = case resolve defs ty of
              TUndefined -> true
              TNull -> true
              TNever -> true
              TUnion ts -> not (A.null ts) && A.all isNullishOnly ts
              _ -> false
            lookup p = case Map.lookup p.name candidates of
              Just t | not (isNullishOnly t) ->
                let cand = candidate p t
                in case Map.lookup p.name resultHints of
                  Just rh | assignable defs cand rh && not (assignable defs rh cand) -> rh
                  _ -> cand
              _ -> fromMaybe TInfer (fallback allowLiterals allowObjects allowCalls p candidates)
            table = instantiate names (map lookup names)
            -- Unsolved inputs default to their constraint or unknown,
            -- while unsolved outputs remain open for return inference.
            bind scope p =
              let ty = case Map.lookup p.name candidates of
                    Just t ->
                      let chosen = candidate p t
                          bound = substitute (Map.union scope (map widen candidates)) p.constraint
                      in if not (inferred p.constraint) && not (assignable defs chosen bound) then bound else chosen
                    -- The expected result can supply a complete callback
                    -- input. Keep the output table open so the callback
                    -- still contributes its own return type.
                    Nothing | Just t <- Map.lookup p.name resultHints
                      , inferred p.constraint || assignable defs t (substitute scope p.constraint) -> t
                    Nothing | Just t <- fallback allowLiterals allowObjects allowCalls p scope -> t
                    Nothing | not (inferred p.defaultType) -> substitute scope p.defaultType
                    Nothing | not (inferred p.constraint) -> substitute (Map.union scope (map widen candidates)) p.constraint
                    Nothing -> TUnknown
              in Map.insert p.name ty scope
        in { inputs: foldl bind Map.empty names, table }
      shape = goShape 0
      goShape d t
        | d >= 16 = resolve defs t
        | otherwise = case resolve defs t of
            TObject fs | [f] <- A.filter isCall fs -> f.ty
            TIntersection ts | [fn] <- A.filter callable ts -> goShape (d + 1) fn
            other -> other
      contextual full open = case shape full, shape open of
        TObject fs, _ | A.any isCall fs -> full
        TArray t, TArray u | callable t -> TArray (contextual t u)
        TReadonlyArray t, TReadonlyArray u | callable t -> TReadonlyArray (contextual t u)
        TTuple info xs, TTuple _ ys -> TTuple info (A.zipWith contextual xs ys)
        -- A provisional Iterator/Iterable return would hide the actual
        -- array, string or iterator returned by a flatMap callback.
        TFunction [] ps _, TFunction [] _ (TUnion [TNamed (-2) "Iterator" xs, TNamed (-2) "Iterable" _])
          | Just x <- A.head xs, inferred x.ty -> TFunction [] ps TInfer
        TFunction [] ps _, TFunction [] _ (TUnion [a, b])
          | (inferred a && case b of
              TNamed _ k [x] -> Async.recognized k && inferred x.ty
              _ -> false)
            || (inferred b && case a of
              TNamed _ k [x] -> Async.recognized k && inferred x.ty
              _ -> false) -> TFunction [] ps TInfer
        TFunction [] ps _, TFunction [] _ result -> TFunction [] ps result
        TFunction ns ps ret, _ -> TFunction ns ps (if isAny ret then TInfer else ret)
        TUnion xs, TUnion ys -> TUnion (A.zipWith contextual xs ys)
        _, _ -> open
      hasConstrainedBound = case _ of
        TNamed _ n [] -> A.any (\v -> v.name == n && not (inferred v.constraint)) names
        TUnion parts -> A.any hasConstrainedBound parts
        TIntersection parts -> A.any (\part -> case part of
          TMapped _ -> true
          other -> hasConstrainedBound other) parts
        _ -> false
      -- The first pass collects the actual keys for self-referential
      -- constraints. Apply the bound, not the provisional type inferred
      -- from the untyped callback, when inferring its parameters.
      boundFor inputs t = case t of
        TNamed _ n [] | Just p <- A.find (\v -> v.name == n) names -> substitute inputs p.constraint
        TUnion parts ->
          let nonNull = A.filter (not <<< nullish) parts
              boundPart part = case boundFor inputs part of
                TInfer -> substitute inputs part
                b -> b
          in if A.any (\part -> not (inferred (boundFor inputs part))) nonNull then
               let bounded = map boundPart nonNull
               in if A.any (mayReferTo (hasTypeParam names)) bounded then TInfer
                  else case bounded of
                    [] -> TInfer
                    [one] -> one
                    many -> union many
             else TInfer
        TIntersection parts -> case A.filter (not <<< inferred) (map (case _ of
          t'@(TMapped _) -> substitute inputs t'
          other -> boundFor inputs other) parts) of
          [] -> TInfer
          [one] -> one
          many -> TIntersection many
        _ -> TInfer
      targetAt arg i evidence =
        let info = contexts arg evidence
        in contextual (expectedAt info.inputs params i) (expectedAt info.table params i)
      callback evidence i arg =
        let written = expectedAt Map.empty params i
            info = contexts arg evidence
            boundCtx = if literal arg && not (constParam written) && hasConstrainedBound written
                       then boundFor info.inputs written
                       else TInfer
            stripNullish = case _ of
              TUnion ts -> case A.filter (not <<< nullish) ts of
                [one] -> one
                _ -> TUnion ts
              other -> other
            rawContext = case arg of
              Call _ callee _ _ | (case callee of
                  Member _ _ _ -> false
                  _ -> true)
                , Just p <- A.index params i, constrainedResult p.ty ->
                expectedAt info.inputs params i
              _ -> contextual (expectedAt info.inputs params i) (expectedAt info.table params i)
            condObjHint = case arg of
              ObjectLit _ props | inferred boundCtx ->
                let s = stripNullish rawContext
                    missingInRaw p = dependent p.value && (inferred s || case resolve defs s of
                      TConditional _ _ _ _ _ -> true
                      TMapped _ -> true
                      TObject gs -> case fieldNamed p.name gs of
                        Nothing -> isNothing (indexField (resolve defs) (if p.numeric then TNumber else TString) gs)
                        Just f -> inferred f.ty
                      _ -> false)
                    missingProps = A.filter missingInRaw props
                in if A.null missingProps then TInfer
                   else
                     let full = resolve defs (expectedAt info.inputs params i)
                         hints = literalInputs defs full arg
                     in case hints of
                          TObject hs | A.any (\mp -> case fieldNamed mp.name hs of
                            Just h -> not (inferred h.ty)
                            Nothing -> false) missingProps ->
                            case resolve defs s of
                              TObject gs | not (A.null gs) ->
                                TObject (map (\h -> case fieldNamed h.name gs of
                                  Just g | not (inferred g.ty) -> g
                                  _ -> h) hs)
                              _ -> hints
                          _ -> TInfer
              _ -> TInfer
            context = if literal arg && inferred (stripNullish rawContext) && not (inferred boundCtx)
                      then boundCtx
                      else if not (inferred condObjHint) then condObjHint
                      else rawContext
            firstPass = evaluate context arg
            -- An independent property of a returned object can determine
            -- the parameter of a sibling callback. Retry only when the
            -- first pass lacked context and yielded additional evidence.
            checkedPair = case A.index slots i of
              Just p | A.any implicitParameter firstPass.errors ->
                let ev2 = collect p (Just firstPass) evidence
                    refined = targetAt arg i ev2
                    refinedBound = if literal arg && not (constParam written) && hasConstrainedBound written
                                   then boundFor (contexts arg ev2).inputs written
                                   else boundCtx
                in if not (sameType context refined) then
                     let second = evaluate refined arg
                     in if A.any implicitParameter second.errors && literal arg && not (inferred refinedBound) && not (sameType refined refinedBound)
                        then { res: evaluate refinedBound arg, usedCtx: refinedBound } else { res: second, usedCtx: refined }
                   else if literal arg && not (inferred refinedBound) && not (sameType context refinedBound)
                     then { res: evaluate refinedBound arg, usedCtx: refinedBound }
                     else { res: firstPass, usedCtx: context }
              _ -> { res: firstPass, usedCtx: context }
            checked = checkedPair.res
            -- Applicability checks the final signature. Keep independent
            -- diagnostics from inside the body.
            fromResultHintObj = case arg, A.index slots i of
              ObjectLit _ _, Just p | TNamed _ n [] <- p.ty ->
                not (Map.member n evidence.outputs) && Map.member n resultHints
              _, _ -> false
            conciseReturnAt pos (Conditional _ _ yes no) = conciseReturnAt pos yes || conciseReturnAt pos no
            conciseReturnAt pos expr = pos == first expr
            isProvisionalRetError = case arg, A.index slots i of
              Arrow _ _ _ TInfer spec [Return retPos retExpr], Just p | spec.concise && not spec.generator ->
                case p.ty of
                  TFunction _ _ ret | A.any (\v -> usesOwner v.name "" ret) names ->
                    \d -> d.code == 2322 && (d.at == retPos || conciseReturnAt d.at retExpr)
                  _ -> const false
              _, _ -> const false
            issues = if A.null checked.errors then []
              else A.filter (\d ->
                (d.code /= 2345 || d.at /= first arg)
                  && (not fromResultHintObj || d.code /= 2353)
                  && not (isProvisionalRetError d)) checked.errors
        in { typed: checked { errors = issues }
           , ctx: if A.null checked.errors then Just checkedPair.usedCtx else Nothing
           }
      -- A contextually typed callback returning a property key supplies
      -- a literal candidate to its constrained output parameter. Preserve
      -- that evidence before the ordinary function return is widened.
      complete evidence i arg =
        let checked = inferredArg evidence i arg
        in case arg, checked.typed.ty of
          Arrow _ _ _ TInfer _ [Return _ (Literal _ raw base)], TFunction ns ps ret
            | sameType base ret, Just p <- A.index slots i
            , TFunction _ _ (TNamed _ n []) <- p.ty
            , Just v <- A.find (\item -> item.name == n) names
            , not (inferred v.constraint)
            , primitiveConstraint defs v.constraint ->
              { typed: checked.typed { ty = TFunction ns ps (TLiteral raw base) }, ctx: Nothing }
          _, _ -> checked
      inferredArg evidence i arg = case A.index early i of
        Just (Just _) | isPartialObjectLit arg, isJust (stripDepObj arg) ->
            callback evidence i arg
        Just (Just _) | ArrayLit _ xs <- arg, A.any dependent xs
          , Just p <- A.index slots i, TTuple _ ts <- resolve defs p.ty, not (A.any restSlot ts) ->
            callback evidence i arg
        Just (Just _) | ArrayLit _ xs <- arg, A.any dependent xs && A.any (not <<< dependent) xs
          , not (A.any isSpread xs), Just p <- A.index slots i, isArrayParam p.ty ->
            let info = contexts arg evidence
                elementHint = case resolve defs (expectedAt info.inputs params i) of
                  TArray item -> item
                  TReadonlyArray item -> item
                  _ -> TInfer
                itemHint x = case x of
                  ObjectLit _ _ | not (inferred elementHint) -> literalInputs defs elementHint x
                  Arrow _ _ _ _ _ _ | not (inferred elementHint)
                    , TFunction [] qs _ <- singleSignature (resolve defs elementHint) -> TFunction [] qs TInfer
                  _ -> TInfer
                evalElem x = evaluate (if dependent x then itemHint x else TInfer) x
                parts = map evalElem xs
            in { typed: { ty: TArray (union (map _.ty parts)), errors: A.concatMap _.errors parts }, ctx: Nothing }
        Just (Just r) | ArrayLit _ _ <- arg, not (dependent arg)
          , (case r.ty of
              TTuple _ _ -> false
              _ -> true)
          , written@(TNamed _ _ []) <- expectedAt Map.empty params i, not (constParam written), hasConstrainedBound written
          , bound <- boundFor (contexts arg evidence).inputs written
          , TTuple _ slots' <- resolve defs bound, not (A.any restSlot slots') ->
            { typed: evaluate (syntheticTuple false (map (const TInfer) slots')) arg, ctx: Nothing }
        Just (Just r) | literal arg
          , not (case arg, r.ty of
              ArrayLit _ xs, TTuple _ _ -> not (A.any unannotatedArrow xs) && A.null r.errors
              _, _ -> false)
          , written <- expectedAt Map.empty params i, not (constParam written), hasConstrainedBound written
          , boundInputs <- if dependent arg then (contexts arg evidence).inputs
                           else
                             let baseBounds = Map.union resultHints (signatureBounds names)
                                 usesMappedConstraint d name t
                                   | d >= 8 = false
                                   | otherwise = case t of
                                       TMapped _ -> usesOwner name "" t
                                       TKeyOf inner -> usesOwner name "" inner
                                       TNamed _ alias aliasArgs
                                         | Just body <- mappedAlias defs alias aliasArgs -> usesOwner name "" body
                                         | Just (AliasBody ps body _ _ _) <- lookupDef alias defs
                                         , A.length aliasArgs <= A.length ps ->
                                             usesMappedConstraint (d + 1) name (substitute (instantiate ps (map _.ty aliasArgs)) body)
                                       TUnion ps -> A.any (usesMappedConstraint (d + 1) name) ps
                                       TIntersection ps -> A.any (usesMappedConstraint (d + 1) name) ps
                                       _ -> false
                                 hasMappedRef name = goWritten written
                                   where
                                   goWritten = case _ of
                                     p@(TMapped _) -> usesOwner name "" p
                                     TNamed _ wName [] -> A.any (\u -> u.name == wName && usesMappedConstraint 0 name u.constraint) names
                                     TUnion parts -> A.any goWritten parts
                                     TIntersection parts -> A.any goWritten parts
                                     _ -> false
                                 needsInferred v =
                                   (not (inferred v.constraint) && (primitiveConstraint defs v.constraint || usesOwner v.name "" v.constraint))
                                     || hasMappedRef v.name
                             in if not (A.any needsInferred names) then baseBounds
                                else
                                  let inferredInputs = (contexts arg evidence).inputs
                                  in foldl (\acc v ->
                                    if needsInferred v then
                                      case Map.lookup v.name inferredInputs of
                                        Just ty -> Map.insert v.name ty acc
                                        Nothing -> acc
                                    else acc) baseBounds names
          , bound <- boundFor boundInputs written, not (inferred bound)
          , dependent arg || not (assignable defs r.ty bound) ->
            let res = evaluate bound arg
            in { typed: res, ctx: if A.null res.errors then Just bound else Nothing }
        Just (Just r) -> { typed: r, ctx: Nothing }
        _ -> callback evidence i arg
      -- Multiple context-sensitive callbacks are checked left to right.
      -- Each completed signature can inform the next callback's inputs.
      isSkipped i = A.index skippedEarly i == Just true
      isPendingSlot i
        | isSkipped i = false
        | otherwise = case A.index early i of
            Just Nothing -> true
            Just (Just _) -> case A.index args i of
              Just arg -> isPartialObjectLit arg
              Nothing -> false
            Nothing -> false
      completeMaybe evidence i arg =
        if isSkipped i then { typed: Nothing, ctx: Nothing }
        else
          let res = complete evidence i arg
          in { typed: Just res.typed, ctx: res.ctx }
      advance state arg =
        let i = state.i
            item = completeMaybe state.evidence i arg
            evidence = case A.index slots i, item.typed of
              Just p, Just r | isPendingSlot i -> collect p (Just r) state.evidence
              _, _ -> state.evidence
        in { i: i + 1, evidence, types: Cons item.typed state.types, ctxs: Cons item.ctx state.ctxs }
      nArgs = A.length args
      countPending i acc
        | i >= nArgs || acc >= 2 = acc
        | isPendingSlot i = countPending (i + 1) (acc + 1)
        | otherwise = countPending (i + 1) acc
      pendingCount = countPending 0 0
      preEv = if preliminary.clean then Just preliminary.evidence else Nothing
  in if nArgs < 2 || pendingCount < 2 then
       let pairs = A.mapWithIndex (completeMaybe initialEvidence) args
       in { types: map _.typed pairs, ctxs: map _.ctx pairs, preEvidence: preEv, rawResultEv }
     else
       let fin = foldl advance { i: 0, evidence: initialEvidence, types: Nil, ctxs: Nil } args
       in { types: A.reverse (A.fromFoldable fin.types), ctxs: A.reverse (A.fromFoldable fin.ctxs), preEvidence: preEv, rawResultEv }

-- Filter, find and every consume the checked callback signature, including an
-- explicitly declared guard, a named guard, or an inferred predicate.
predicateResult :: Definitions -> Array Param -> Maybe Typed -> Type -> Type
predicateResult defs params (Just callback) result = case resolve defs callback.ty of
  TFunction [] _ (TPredicate _ _ 0 false target) | A.null callback.errors -> case result of
    TArray input | assignable defs target input -> TArray target
    -- Array.every narrows its receiver. Reuse the array parameter of
    -- the callback to preserve mutability and the original element type.
    TBoolean | Just p <- A.head params, TFunction _ [_,_,a] _ <- p.ty -> case a.ty of
      TArray input | assignable defs target input -> TPredicate (-1) "this" (-1) false (TArray target)
      TReadonlyArray input | assignable defs target input -> TPredicate (-1) "this" (-1) false (TReadonlyArray target)
      _ -> result
    TNamed (-2) "IteratorObject" [input, done, next] | assignable defs target input.ty ->
      TNamed (-2) "IteratorObject" [input { ty = target }, done, next]
    TUnion ts | assignable defs target result, A.any (sameType TUndefined) ts -> optional true target
    _ -> result
  _ -> result
predicateResult _ _ Nothing result = result

-- An object intersection only collapses on a conflicting discriminant.
-- For example, string & number makes a property impossible but does not
-- erase a call signature. A finite set of literal alternatives can instead
-- prove that there is no object satisfying every declaration of the key.
impossible :: Definitions -> Array Type -> Boolean
impossible defs values =
  let bottom = case _ of
        TNever -> true
        TNull -> true
        TUndefined -> true
        _ -> false
      fields table (TObject fs) = foldl add table fs
      fields table _ = table
      add table f
        | isNamed f = Map.insertWith (<>) f.name [optional f.optional f.ty] table
        | otherwise = table
      literals depth t = case resolve defs t of
        TUnion ts | depth < 64 -> A.concatMap (literals (depth + 1)) ts
        TBoolean -> [TLiteral "true" TBoolean, TLiteral "false" TBoolean]
        other -> [other]
      unitType = case _ of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TNull -> true
        TUndefined -> true
        _ -> false
      compatible value ty = case resolve defs ty of
        TNever -> true
        TNamed _ _ _ -> true
        TIndexed _ _ _ -> true
        TKeyOf _ -> true
        _ -> assignable defs value ty
      conflict [_] = false
      conflict ts = case A.find (A.all unitType) (map (literals 0) ts) of
        Just choices -> not (A.any (\v -> A.all (compatible v) ts) choices)
        Nothing -> false
      primitive = case _ of
        TLiteral _ base -> primitive base
        TString -> Just TString
        TNumber -> Just TNumber
        TBigInt -> Just TBigInt
        TBoolean -> Just TBoolean
        TSymbol -> Just TSymbol
        _ -> Nothing
      disjoint = case union (A.mapMaybe primitive values) of
        TUnion _ -> true
        _ -> false
  in A.any bottom values || disjoint || Map.any conflict (foldl fields Map.empty values)

-- Preserve the union of methods when a property is read or exported.
-- When overloaded array calls cannot share a signature, TS falls back
-- to an array of the union, readonly if any receiver was readonly.
arrayCall :: Array Type -> Maybe Type
arrayCall functions =
  let receiver name = case _ of
        TReadonlyArray t -> Just { name, t, readonly: true }
        TArray t -> Just { name, t, readonly: false }
        _ -> Nothing
      signature = case _ of
        TFunction [] [p, _] result | Library.isPredicate p, TFunction [] [_, _, a] _ <- p.ty ->
          case result of
            TArray _ -> receiver "filter" a.ty
            TUnion _ -> receiver "find" a.ty
            TBoolean -> receiver "every" a.ty
            _ -> Nothing
        TIntersection [_, TFunction [] [p, _] result]
          | Library.isPredicate p, TFunction [] [_, _, a] _ <- p.ty ->
              case result of
                TArray _ -> receiver "filter" a.ty
                TUnion _ -> receiver "find" a.ty
                TBoolean -> receiver "every" a.ty
                _ -> Nothing
        TIntersection [TFunction [] [p] _, _, _]
          | p.at == -1, p.name == "callbackfn", TFunction [] [_, _, _, a] _ <- p.ty ->
              receiver "reduce" a.ty
        _ -> Nothing
      arrays = A.mapMaybe signature functions
  in case A.head arrays of
    Just method | A.length arrays == A.length functions, A.all (\s -> s.name == method.name) arrays ->
      let element = union (map _.t arrays)
          owner = if A.any _.readonly arrays then TReadonlyArray element else TArray element
      in Library.arrayMember owner element method.name
    _ -> Nothing

-- Predicates belong to signatures, not to ordinary union types. Only a
-- common parameter position can carry a guard across a union of calls.
sharedResult :: Definitions -> Array Type -> Type
sharedResult defs results = case A.head results of
  Just (TPredicate at name index assertion firstTarget) ->
    let target (TPredicate _ key i asserts t)
          | index == i && assertion == asserts && (i >= 0 || name == key)
          , inferred firstTarget == inferred t = Just t
        target _ = Nothing
        matched = A.mapMaybe target results
    in if A.length matched == A.length results then TPredicate at name index assertion (union matched)
       else union (map returnValue results)
  _ ->
    let reduced = union (map returnValue results)
    in case reduced of
      TUnion arms ->
        let arrayAny = A.find (\a -> case resolve defs a of
              TArray el -> isAny (resolve defs el)
              _ -> false) arms
            roArrayAny = A.find (\a -> case resolve defs a of
              TReadonlyArray el -> isAny (resolve defs el)
              _ -> false) arms
            allArrays = A.all (\a -> case resolve defs a of
              TArray _ -> true
              TReadonlyArray _ -> true
              TTuple _ _ -> true
              _ -> false) arms
        in if allArrays then case arrayAny, roArrayAny of
             Just a, _ -> a
             _, Just a -> a
             _, _ -> reduced
           else reduced
      _ -> reduced

sharedSignatures :: Definitions -> Array (Array Type) -> Maybe Type
sharedSignatures defs = UnionSignatures.combine defs (callParameters defs) merge (sharedResult defs)
  where
  isKnownAny t = isAny t || case t of
    TNamed _ n _ | not (memberDef n defs) -> false
    _ -> isAny (resolve defs t)
  merge a b
    | sameType a b = a
    | isKnownAny a || isKnownAny b = TAny
    | TIntersection xs <- a = TIntersection (A.snoc xs b)
    | impossible defs [a,b] && not (assignable defs a b || assignable defs b a) = TNever
    | otherwise = TIntersection [a,b]

sharedCall :: Definitions -> Array Type -> Maybe Type
sharedCall defs parts =
  let resolved = A.filter present (map (resolve defs) parts)
      nonAny = A.filter (not <<< isAny) resolved
      hasAny = A.length nonAny < A.length resolved
      members = if hasAny && not (A.null nonAny) then nonAny else resolved
  in if hasAny && A.null nonAny then Just TAny
     else if not (A.null members) && A.all dynamic members then Just TAny
     else case sharedSignatures defs (map signatures members) of
       Just sig -> Just sig
       Nothing | hasAny -> Just TAny
       Nothing -> Nothing
  where
  -- In a union the global Function type contributes no parameter
  -- restrictions. Other constituents still determine accepted arguments.
  present TNever = false
  present _ = true
  dynamic (TNamed (-2) "Function" []) = true
  dynamic (TIntersection ts) = A.any dynamic ts
  dynamic _ = false
  signatures t = if dynamic t then [TFunction [] [] TAny] else callSignatures defs t

orderedCallFields :: Array Field -> Array Field
orderedCallFields fields =
  let calls = A.filter isCall fields
      hasGroups = A.any (\f -> case f.kind of
        MergedCallKey _ -> true
        _ -> false) calls
  in if not hasGroups then calls
     else
       let isLit f = case f.ty of
             TFunction _ ps _ -> A.any (case _ of
               { ty: TLiteral _ _ } -> true
               _ -> false) ps
             _ -> false
           grp f = case f.kind of
             MergedCallKey g -> g
             _ -> 0
           indexed = A.mapWithIndex (\idx f -> { idx, f }) calls
           split = A.partition (isLit <<< _.f) indexed
           byGroupDesc = A.sortBy (\a b -> compare (grp b.f) (grp a.f) <> compare a.idx b.idx) split.no
       in map _.f split.yes <> map _.f byGroupDesc

callSignatures :: Definitions -> Type -> Array Type
callSignatures defs owner = A.concatMap (case _ of
    fn@(TFunction _ _ _) -> [fn]
    TObject fs -> map (receiverType owner <<< _.ty) (orderedCallFields fs)
    _ -> []) (intersectionParts defs [owner])

-- An intersection may contain named function types, nested intersections
-- or overloaded object call signatures. Keep order within each group.
intersectionParts :: Definitions -> Array Type -> Array Type
intersectionParts defs = A.concatMap (collect 0)
  where
  collect depth ty
    | depth >= 64 = []
    | otherwise = case resolve defs ty of
        TIntersection parts -> A.concatMap (collect (depth + 1)) parts
        other -> [other]

-- Eliminate signatures of the wrong arity, then run ordinary inference and
sequenceTupleHint :: Definitions -> Type -> Maybe (Array Type)
sequenceTupleHint defs t =
  let unpack e = case e of
        TTuple _ ts -> Just ts
        TNamed _ _ _ -> case resolve defs e of
          TTuple _ ts -> Just ts
          _ -> Nothing
        _ -> Nothing
      arrElem = case _ of
        TReadonlyArray e -> Just e
        TArray e -> Just e
        TNamed _ "ReadonlyArray" [a] -> Just a.ty
        TNamed _ "Array" [a] -> Just a.ty
        _ -> Nothing
      fromArrays = case t of
        TUnion choices -> case A.mapMaybe arrElem choices of
          [] -> Nothing
          elems -> Just (union elems)
        _ -> arrElem t
  in case Generators.iterableHint defs t of
       Just elem -> unpack elem
       Nothing -> fromArrays >>= unpack

-- contextual checking for each remaining candidate. A failed trial must not
-- leak the callback types or excess-property errors of a discarded overload.
overload :: Array Diagnostic -> Type -> Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int -> Array Type -> Array TypeArg -> CallArguments -> Maybe Typed
overload explicitIssues self owner expectedResult env evaluate at signatures explicit arguments@{ args } =
  let defs = env.defs
      nExplicit = A.length explicit
      n = A.length args
      spreadIdx = A.findIndex isSpread args
      viableSig = case _ of
        TFunction names _ _ -> nExplicit == 0 || (minimumArity names <= nExplicit && nExplicit <= A.length names)
        _ -> false
      acceptFn acc fn = case fn of
        TFunction names ps _ | viableSig fn ->
          let declared = case A.last ps of
                Just p | p.rest && not (A.null names) && nExplicit > 0 ->
                  A.snoc (A.dropEnd 1 ps) (p { ty = substitute (instantiate names (map _.ty explicit)) p.ty })
                _ -> ps
              expanded = callParameters defs declared
              ok = case A.last expanded of
                Just p | p.rest && not (isJust (Library.restType p)) ->
                  n >= minimumArguments defs (A.dropEnd 1 expanded)
                _ -> arityFitsWith defs spreadIdx expanded args
          in if ok then A.snoc acc { fn, expanded } else acc
        _ -> acc
      accepted = foldl (\acc sig -> case sig of
        fn@(TFunction _ _ _) -> acceptFn acc fn
        TObject fields -> foldl (\a f -> acceptFn a (receiverType owner f.ty)) acc (orderedCallFields fields)
        _ -> acc) [] signatures
      single fn preExp = applyCallCore (Just explicitIssues) false false preExp (const false) self expectedResult env evaluate at fn explicit arguments
      -- Calls nested in arguments can themselves be overloaded. Infer a
      -- context-independent argument once and carry its diagnostics outside
      -- the trial so they never disqualify an otherwise applicable signature.
      -- The first candidate supplies the initial context of nested
      -- calls. A generic return with no matching inputs leaves its
      -- callback unbound even if a later overload can supply a type.
      contextualCall ordered arg = case A.head ordered of
        Just (TFunction names params result) | not (A.null names)
          , Just i <- A.findIndex (\item -> first item == first arg) args
          , Just slot <- A.index params i ->
            let free = A.filter (\p -> usesOwner p.name "" slot.ty) names
                other = A.take i params <> A.drop (i + 1) params
                inputs = signatureInputs defs names result expectedResult
                supplied p = Map.member p.name inputs || A.any (usesOwner p.name "" <<< _.ty) other
            in A.null free || A.any supplied free
        _ -> true
      tupleTargetAt orderedExpanded i = A.any (\ps -> case A.index ps i of
        Just slot -> case slot.ty of
          TTuple _ _ -> true
          _ -> isJust (sequenceTupleHint defs slot.ty)
        Nothing -> false) orderedExpanded
      hasOpenInfer = case _ of
        TInfer -> true
        TNamed _ _ ts -> A.any (hasOpenInfer <<< _.ty) ts
        TArray t -> hasOpenInfer t
        TReadonlyArray t -> hasOpenInfer t
        TTuple _ ts -> A.any hasOpenInfer ts
        TSlot _ _ _ _ t -> hasOpenInfer t
        TUnion ts -> A.any hasOpenInfer ts
        TIntersection ts -> A.any hasOpenInfer ts
        TObject fs -> A.any (hasOpenInfer <<< _.ty) fs
        TFunction _ ps r -> A.any (hasOpenInfer <<< _.ty) ps || hasOpenInfer r
        _ -> false
      isPlainNonLiteralTy = case _ of
        TString -> true
        TAny -> true
        TUnknown -> true
        TNumber -> true
        TBoolean -> true
        TBigInt -> true
        TSymbol -> true
        TNull -> true
        TUndefined -> true
        TVoid -> true
        TObject _ -> true
        TFunction _ _ _ -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TUnion ts -> A.all isPlainNonLiteralTy ts
        _ -> false
      templateContextAt orderedExpanded hasGeneric i =
        hasGeneric || A.any (\ps -> case A.index ps i of
          Just slot -> not (isPlainNonLiteralTy slot.ty)
          Nothing -> case A.last ps of
            Just p | p.rest -> case Library.restType p of
              Just rt -> not (isPlainNonLiteralTy rt)
              Nothing -> true
            _ -> false) orderedExpanded
      uncached ordered orderedExpanded hasGeneric i = case _ of
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Template _ _ -> templateContextAt orderedExpanded hasGeneric i
        Arrow _ tparams ps ret spec _ ->
          not (A.null tparams) || spec.dynamicThis || spec.generator || isJust spec.self
            || inferred ret || A.any (\p -> inferred p.ty || p.rest) ps
        Spread _ _ -> true
        New _ _ [] _ -> true
        Conditional _ _ a b -> uncached ordered orderedExpanded hasGeneric i a || uncached ordered orderedExpanded hasGeneric i b
        Chain _ _ inner -> uncached ordered orderedExpanded hasGeneric i inner || tupleTargetAt orderedExpanded i
        Binary _ _ op a b | op == "??" || op == "||" ->
          uncached ordered orderedExpanded hasGeneric i a || uncached ordered orderedExpanded hasGeneric i b || tupleTargetAt orderedExpanded i
        a@(Call _ _ [] _) ->
          (contextDependent a && contextualCall ordered a)
            || tupleTargetAt orderedExpanded i
            || not (A.null explicit)
            || (not (inferred expectedResult || isAny expectedResult) && (not (contextDependent a) || not (hasOpenInfer expectedResult)))
        a@(Call _ _ _ _) -> (contextDependent a && contextualCall ordered a) || tupleTargetAt orderedExpanded i
        _ -> false
      cache ordered orderedExpanded hasGeneric table { i, arg }
        | uncached ordered orderedExpanded hasGeneric i arg = table
        | otherwise = Map.insert (first arg) (evaluate TInfer arg) table
      indexedArgs = A.mapWithIndex (\i arg -> { i, arg }) args
      select orderedItems =
        let ordered = map _.fn orderedItems
            orderedExpanded = map _.expanded orderedItems
            hasGeneric = A.any (\sig -> case sig of
              TFunction ns _ _ -> not (A.null ns)
              _ -> false) ordered
            hasAnyParam = A.any (\ps -> A.any (\p -> isAny p.ty || sameType p.ty TUnknown || inferred p.ty) ps) orderedExpanded
            -- Different tuple elements synthesized from a spread share
            -- one source position. Keep their evaluations independent.
            known = if not (Map.isEmpty arguments.slots) then Map.empty else foldl (cache ordered orderedExpanded hasGeneric) Map.empty indexedArgs
            independent = A.concatMap _.errors (A.fromFoldable (Map.values known))
            inferCache = if not (Map.isEmpty arguments.slots) || not (hasGeneric || hasAnyParam) then Map.empty else
              foldl (\acc arg -> case arg of
                Call _ _ [] _ | not (Map.member (first arg) known) && not (contextDependent arg) ->
                  Map.insert (first arg) (evaluate TInfer arg) acc
                _ -> acc) Map.empty args
            evalCached target arg =
              if inferred target then
                case Map.lookup (first arg) inferCache of
                  Just cached -> cached
                  Nothing -> evaluate target arg
              else evaluate target arg
            check target arg = case Map.lookup (first arg) known of
              Nothing -> evalCached target arg
              Just value -> { ty: value.ty, errors: mismatch defs Argument (first arg) value.ty target }
            checkFast target arg = case Map.lookup (first arg) known of
              Nothing -> evalCached target arg
              Just value ->
                let errs = case target of
                      TIntersection _ -> mismatch defs Argument (first arg) value.ty target
                      _ -> if assignable defs value.ty target then []
                           else [{ at: first arg, site: -1, code: 2345, message: "" }]
                in { ty: value.ty, errors: errs }
            checkSub target arg = case Map.lookup (first arg) known of
              Nothing ->
                let res = evalCached target arg
                in if A.null res.errors && not (inferred target) && not (subtype defs res.ty target)
                   then res { errors = [{ at: first arg, site: -99, code: 2345, message: "" }] }
                   else res
              Just value ->
                if subtype defs value.ty target then { ty: value.ty, errors: [] }
                else
                  let mayAssign = case target of
                        TIntersection _ -> true
                        _ -> assignable defs value.ty target
                  in { ty: value.ty, errors: [{ at: first arg, site: if mayAssign then -99 else -98, code: 2345, message: "" }] }
            -- A diagnostic strictly inside a block-body callback (and not on
            -- a return statement) is an internal body error, not a signature
            -- mismatch, and must not disqualify an applicable overload.
            returnPositions stmts = A.concatMap go stmts
              where
              go = case _ of
                Return pos _ -> [pos]
                Block xs -> A.concatMap go xs
                If _ a b -> A.concatMap go a <> A.concatMap go b
                Loop _ _ _ xs -> A.concatMap go xs
                ForEach _ _ _ _ _ _ xs -> A.concatMap go xs
                Switch _ cs -> A.concatMap (A.concatMap go <<< _.body) cs
                Try a c f -> A.concatMap go a <> fromMaybe [] (map (A.concatMap go <<< _.body) c) <> A.concatMap go f
                Labelled _ _ s -> go s
                _ -> []
            insideBlockArrow d = case _ of
              Arrow start _ _ _ spec body ->
                if not spec.concise then d.at > start && not (A.elem d.at (returnPositions body))
                else case body of
                  [Return _ expr] -> insideBlockArrow d expr
                  _ -> false
              Call _ callee _ callArgs -> insideBlockArrow d callee || A.any (insideBlockArrow d) callArgs
              ArrayLit _ items -> A.any (insideBlockArrow d) items
              _ -> false
            bodyError d = case A.findLastIndex (\arg -> first arg <= d.at) args >>= A.index args of
              Just arg -> insideBlockArrow d arg
              _ -> false
            candidate d = not (bodyError d) && (A.elem d.code [2322, 2684, 2344, 2345, 2353, 2554, 2555, 2556, 2559, 2739, 2740, 2741, 4104] || (d.code == 2769 && A.any (\arg -> first arg == d.at) args))
            trial fn = applyCallCore (Just explicitIssues) false false Nothing (const false) self expectedResult env check at fn explicit arguments
            trialFast fn = applyCallCore (Just explicitIssues) false true Nothing (A.any candidate) self expectedResult env checkFast at fn explicit arguments
            trialSub fn = applyCallCore (Just explicitIssues) true true Nothing (A.any candidate) self expectedResult env checkSub at fn explicit arguments
            -- In the subtype pass, any matches any, unknown, or an
            -- unconstrained own type parameter of the overload. If that
            -- pass fails, try the remaining assignable signatures.
            strictArg i arg = case Map.lookup (first arg) known of
              Just { ty: TAny, errors: [] } -> Just i
              Nothing -> case Map.lookup (first arg) inferCache of
                Just { ty: TAny, errors: [] } -> Just i
                _ -> Nothing
              _ -> Nothing
            dynamic = A.catMaybes (A.mapWithIndex strictArg args)
            strict = case _ of
              TFunction ns ps _ -> A.all (\i -> case resolve defs (expectedAt Map.empty ps i) of
                TAny -> true
                TUnknown -> true
                TNamed _ n [] -> case A.find (\p -> p.name == n) ns of
                  Just p -> inferred p.constraint || isAny p.constraint || sameType (resolve defs p.constraint) TUnknown
                  Nothing -> false
                _ -> false) dynamic
              _ -> false
            ranked = if A.null dynamic then ordered
                     else
                       let rank = A.partition strict ordered
                       in rank.yes <> rank.no
            nRanked = A.length ranked
            locate d = case A.find (\e -> first e == d.at) args of
              Just (Arrow _ _ ps TInfer spec [Return pos _]) | spec.concise && d.code == 2345 && A.all (inferred <<< _.ty) ps ->
                d { at = pos }
              _ -> d
            -- Fast upfront check of pre-evaluated (`known`) arguments against
            -- non-generic fixed parameters before evaluating callbacks, object
            -- literals, or nested calls on a mismatched overload:
            --   0 = ok for trialSub, 1 = subtype failed but assignable may pass,
            --   2 = both subtype and assignable failed (reject outright).
            hasSpreadArg = A.any (\a -> case a of
              Spread _ _ -> true
              _ -> false) args
            hasUncachedArg = Map.size known < A.length args
            mentionsFree ns =
              if A.null ns then const false
              else \ty' -> not (isClosedAtom ty') && mayReferTo (hasTypeParam ns) ty'
            isClosedAtom = case _ of
              TLiteral _ _ -> true
              TString -> true
              TNumber -> true
              TBoolean -> true
              TBigInt -> true
              TSymbol -> true
              TNull -> true
              TUndefined -> true
              TVoid -> true
              TAny -> true
              TUnknown -> true
              TNever -> true
              _ -> false
            knownStatus = case _ of
              TFunction ns ps _
                | not (Map.isEmpty known) && not hasSpreadArg
                , A.null explicit || A.length explicit <= A.length ns ->
                  let pOff = case A.head ps of
                        Just p0 | p0.name == "this" -> 1
                        _ -> 0
                      nPs = A.length ps - pOff
                      nArgs = A.length args
                      len = min nPs nArgs
                      hasExplicit = not (A.null explicit) && not (A.null ns) && A.length explicit >= minimumArity ns
                      explicitSub = if hasExplicit then instantiate ns (map _.ty explicit) else Map.empty
                      mf = mentionsFree ns
                      checkRest k st rt
                        | k >= nArgs = { st, checkedAll: false }
                        | otherwise = case A.index args k >>= (\arg -> Map.lookup (first arg) known) of
                            Just kv -> case checkKnownPair defs kv.ty rt of
                              2 -> { st: 2, checkedAll: false }
                              1 -> checkRest (k + 1) 1 rt
                              _ -> checkRest (k + 1) st rt
                            Nothing -> checkRest (k + 1) st rt
                      loop k st checkedAll
                        | k >= len = { st, checkedAll }
                        | otherwise = case A.index ps (pOff + k), A.index args k of
                            Just p, _ | p.rest ->
                              case Library.restType p of
                                Just rt | not (inferred rt) ->
                                  let effRt = if mf rt then if hasExplicit then substitute explicitSub rt else TInfer else rt
                                  in if not (inferred effRt) then checkRest k st effRt
                                     else { st, checkedAll: false }
                                _ -> { st, checkedAll: false }
                            Just p, Just arg
                              | not (Library.isPredicate p || Library.isEnumeration p) && p.at >= -1
                              , p.name /= "freezeTarget" && p.name /= "entries"
                              , not (inferred p.ty)
                              , Just kv <- Map.lookup (first arg) known ->
                                let isFree = mf p.ty
                                in if not isFree || hasExplicit then
                                     let rawExpected = if isFree then substitute explicitSub p.ty else p.ty
                                         expected = optional p.optional rawExpected
                                     in case checkKnownPair defs kv.ty expected of
                                       2 -> { st: 2, checkedAll: false }
                                       1 -> loop (k + 1) 1 false
                                       _ -> loop (k + 1) st checkedAll
                                   else if hasUncachedArg then
                                     case eraseFreeForFilter ns (optional p.optional p.ty) of
                                       Just erased | not (isAny erased || sameType erased TUnknown) ->
                                         if assignable defs kv.ty erased then loop (k + 1) st false
                                         else { st: 2, checkedAll: false }
                                       _ -> loop (k + 1) st false
                                   else loop (k + 1) st false
                            _, _ -> loop (k + 1) st false
                  in loop 0 0 true
              _ -> { st: 0, checkedAll: false }
            checkSubKnownOk target arg = case Map.lookup (first arg) known of
              Nothing ->
                let res = evalCached target arg
                in if A.null res.errors && not (inferred target) && not (subtype defs res.ty target)
                   then res { errors = [{ at: first arg, site: -99, code: 2345, message: "" }] }
                   else res
              Just value -> { ty: value.ty, errors: [] }
            trialSubKnownOk fn = applyCallCore (Just explicitIssues) true true Nothing (A.any candidate) self expectedResult env checkSubKnownOk at fn explicit arguments
            knownOkForSub = case _ of
              TFunction [] ps _
                | not (Map.isEmpty known) && not hasSpreadArg ->
                  let pOff = case A.head ps of
                        Just p0 | p0.name == "this" -> 1
                        _ -> 0
                      nArgs = A.length args
                      goOk k
                        | k >= nArgs = true
                        | otherwise = case A.index ps (pOff + k) of
                            Just p -> not p.rest && not (Library.isPredicate p || Library.isEnumeration p) && p.at >= -1
                              && p.name /= "freezeTarget" && p.name /= "entries" && not (inferred p.ty) && goOk (k + 1)
                            Nothing -> false
                  in nArgs <= A.length ps - pOff && goOk 0
              _ -> false
            noThisParam ps = case A.head ps of
              Just p0 | p0.name == "this" -> false
              _ -> true
            runSub i retries
              | i >= nRanked = { hit: Nothing, retries: A.reverse (A.fromFoldable retries) }
              | otherwise =
                  let fn = fromMaybe TAny (A.index ranked i)
                      ks = knownStatus fn
                  in case ks.st of
                    2 -> runSub (i + 1) retries
                    1 -> runSub (i + 1) (Cons i retries)
                    _ ->
                      let okSub = knownOkForSub fn
                      in case fn of
                        TFunction [] ps res | ks.checkedAll && A.null explicit && okSub && noThisParam ps && fixedArguments ps args ->
                          { hit: Just { ty: callResult defs res, errors: [] }, retries: [] }
                        _ ->
                          let isOnlyLast = i + 1 == nRanked && case retries of
                                Nil -> true
                                _ -> false
                          in if isOnlyLast then
                               let result = trial fn
                               in case A.find candidate result.errors of
                                 Nothing -> { hit: Just result, retries: [] }
                                 Just _ -> { hit: Just (reportLast result), retries: [] }
                             else
                               let result = if okSub then trialSubKnownOk fn else trialSub fn
                               in case A.find candidate result.errors of
                                 Nothing -> { hit: Just result, retries: [] }
                                 Just _ ->
                                   let nextRetries = if A.any (\d -> d.site == -99) result.errors then Cons i retries else retries
                                   in runSub (i + 1) nextRetries
            reportLast result = case A.find candidate result.errors of
              Nothing -> result
              Just d ->
                -- Report every incompatible property in the first
                -- failing argument, without cascading into later ones.
                let owner pos = A.findLastIndex (\arg -> first arg <= pos) args
                    failed = owner d.at
                    report issue
                      | not (candidate issue) = Just issue
                      | owner issue.at /= failed = Nothing
                      | issue.code == 2344 = Just issue
                      | otherwise = Just (noMatch (locate issue))
                in { ty: failureType ordered, errors: A.mapMaybe report result.errors }
            runRetries retryArr idx = case A.index retryArr idx of
              Nothing -> reportLast (trial (fromMaybe TAny (A.index ranked (nRanked - 1))))
              Just ri ->
                let fn = fromMaybe TAny (A.index ranked ri)
                    isLast = ri + 1 >= nRanked
                    result = if isLast then trial fn else trialFast fn
                in case A.find candidate result.errors of
                  Nothing -> result
                  Just _ ->
                    if isLast then reportLast result
                    else runRetries retryArr (idx + 1)
            subOutcome = runSub 0 Nil
            chosen = case subOutcome.hit of
              Just hit -> hit
              Nothing -> runRetries subOutcome.retries 0
        in chosen { errors = independent <> chosen.errors }
      -- This fallback rechecks the arguments. Keep it lazy so a nested
      -- successful overload call never evaluates both paths.
      noArity _ =
        let all = A.concatMap (case _ of
              fn@(TFunction _ _ _) -> [fn]
              TObject fields -> map (receiverType owner <<< _.ty) (orderedCallFields fields)
              _ -> []) signatures
            viable = A.filter viableSig all
        in case A.head viable of
        Nothing ->
          let count = A.length explicit
              bound r (TFunction names _ _) =
                let lo = minimumArity names
                    hi = A.length names
                in { lower: if hi < count then max r.lower hi else r.lower
                   , upper: if lo > count then min r.upper lo else r.upper }
              bound r _ = r
              limits = foldl bound { lower: -1, upper: top } all
              expected = if limits.upper == top then limits.lower else limits.upper
              issue d
                | d.code /= 2558 = d
                | limits.lower >= 0 && limits.upper /= top =
                    diagnostic d.at 2743 ("No overload expects " <> show count <> " type arguments, but overloads do exist that expect either " <>
                      show limits.lower <> " or " <> show limits.upper <> " type arguments.")
                | otherwise = diagnostic d.at 2558 ("Expected " <> show expected <> " type arguments, but got " <> show count <> ".")
              report result = result { errors = map issue result.errors }
          in map (\f -> report (single f Nothing)) (A.head all)
        Just fn ->
          let widths = A.mapMaybe (case _ of
                TFunction _ ps _ -> Just { lo: minimumArguments defs ps, hi: A.length ps, variadic: case rest ps of
                  Nothing -> false
                  Just _ -> true }
                _ -> Nothing) viable
              bounds = foldl (\r w ->
                { lower: if w.hi < n then max r.lower w.hi else r.lower
                , upper: if w.lo > n then min r.upper w.lo else r.upper
                , lo: min r.lo w.lo, hi: max r.hi w.hi })
                { lower: -1, upper: top, lo: top, hi: 0 } widths
              fallback = single fn Nothing
              count = if bounds.lo == bounds.hi then show bounds.lo else show bounds.lo <> "-" <> show bounds.hi
              position = fromMaybe at (map first (A.index args bounds.hi))
              issue d
                | d.code /= 2554 && d.code /= 2555 = d
                | n < bounds.lo && A.any _.variadic widths =
                    diagnostic at 2555 ("Expected at least " <> show bounds.lo <> " arguments, but got " <> show n <> ".")
                | bounds.lower >= 0 && bounds.upper /= top =
                    diagnostic at 2575 ("No overload expects " <> show n <> " arguments, but overloads do exist that expect either " <>
                      show bounds.lower <> " or " <> show bounds.upper <> " arguments.")
                | otherwise = diagnostic position 2554 ("Expected " <> count <> " arguments, but got " <> show n <> ".")
          in Just { ty: failureType viable, errors: map issue fallback.errors }
  in case accepted of
    [] -> noArity unit
    [item] -> Just (single item.fn (Just item.expanded))
    _ ->
      let candidates = A.partition (hasLiteralParameter <<< _.fn) accepted
      in Just (select (candidates.yes <> candidates.no))
  where
  defs = env.defs
  -- TypeScript uses the intersection of overload results after an error.
  -- This avoids spurious assignment errors when incompatible returns meet.
  failureType choices = case A.mapMaybe (case _ of
    TFunction ns _ result ->
      let sub = instantiate ns (map (\p -> if inferred p.constraint then TUnknown else p.constraint) ns)
      in Just (if Map.isEmpty sub then result else substitute sub result)
    _ -> Nothing) choices of
    [] -> TAny
    [one] -> one
    many ->
      let primitive t = case widen (resolve defs t) of
            TString -> Just TString
            TNumber -> Just TNumber
            TBigInt -> Just TBigInt
            TBoolean -> Just TBoolean
            TSymbol -> Just TSymbol
            _ -> Nothing
      in case union (A.mapMaybe primitive many) of
        TUnion _ -> TNever
        _ -> TIntersection many

noMatch :: Diagnostic -> Diagnostic
noMatch d = diagnostic d.at 2769 ("No overload matches this call.\n  The last overload gave the following error.\n    " <> d.message)

-- Arity errors point at the member name. TS2347 instead covers the
-- entire call. An unresolved callee already carries its own diagnostic
-- and only uses any for recovery.
invoke :: Type -> Context -> (Type -> Expr -> Typed) -> Int -> Expr -> Type -> Typed -> Array TypeArg -> Array Expr -> Typed
invoke expectedResult env evaluate start callee actual fn types args =
  let defs = env.defs
      tagged = case A.head args of
        Just (TemplateObject _) -> true
        _ -> false
      at = case callee of
        _ | tagged -> start
        Member key _ _ -> key
        Optional (Member key _ _) -> key
        _ -> start
      target = if not (A.null fn.errors) && isAny fn.ty then TInfer else fn.ty
      result = callWith actual expectedResult env evaluate at target types args
      name = case _ of
        Identifier _ id -> Just id
        Member _ obj key -> map (\path -> path <> "." <> key) (name obj)
        _ -> Nothing
      deferred ty = case ty of
        TConditional _ _ _ _ _ -> true
        TNamed _ n [] | Just (Parameter _) <- lookupDef n defs -> true
        _ -> false
      isGetterKind = case _ of
        AccessorKey a -> a.getter
        ClassProperty _ _ info -> info.accessor && (not info.method || info.readonly || not (inferred info.write))
        _ -> false
      isGetter _ = case callee of
        Member _ _ prop -> case namedMemberField defs prop actual of
          Just f -> isGetterKind f.kind
          Nothing -> false
        Optional (Member _ _ prop) -> case namedMemberField defs prop actual of
          Just f -> isGetterKind f.kind
          Nothing -> false
        _ -> false
      locate d
        -- An unresolved variadic tuple prevents the last bind overload
        -- from matching the receiver itself, before checking thisArg.
        | d.code == 2769, [arg] <- args, d.at == first arg
        , TFunction _ ps _ <- target, Just { at: -4 } <- A.head ps
        , Just p <- A.last ps, p.rest, deferred p.ty = d { at = start }
        | d.at /= at = d
        | d.code == 2349, isGetter unit =
            diagnostic at 6234 ("This expression is not callable because it is a 'get' accessor. Did you mean to use it without '()'?\n  Type '" <> describeType (widen target) <> "' has no call signatures.")
        | d.code == 2349, TUnknown <- resolve defs target = case name callee of
            Just path -> diagnostic start 18046 ("'" <> path <> "' is of type 'unknown'.")
            Nothing -> diagnostic start 2571 "Object is of type 'unknown'."
        | d.code == 2348 && tagged = diagnostic start 2349 "This expression is not callable."
        | A.elem d.code [2347, 2348, 2684, 2739, 2740, 2741] = d { at = start }
        | otherwise = d
  in result { errors = map locate result.errors }

call :: Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
call = callWith TInfer TInfer

callWith :: Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
callWith self expectedResult env evaluate at fn explicit source
  | not (A.any isSpread source) = applyCall self expectedResult env evaluate at fn explicit { args: source, slots: Map.empty }
  -- A single spread supplying a generic rest parameter carries the
  -- caller's tuple as a whole. Flattening it first loses the type variable
  -- and can incorrectly report TS2556 on an unconstrained tuple length.
  | TFunction names ps result <- resolve env.defs fn
  , Just { init, last: p } <- A.unsnoc (runtimeParameters ps), p.rest
  , Just { init: prefix, last: Spread spread operand } <- A.unsnoc source
  , A.length prefix == A.length init && not (A.any isSpread prefix)
  , wholeRest env.defs names p.ty
  , not (A.null explicit && expandSpread env.defs evaluate names init p.ty operand) =
      let signature = TFunction names (A.snoc (A.dropEnd 1 ps) (p { rest = false })) result
          -- Forward a symbolic tuple to its own rest parameter.
          -- Otherwise the array literal makes a mutable copy of the
          -- iterable, including when inferring a fresh type argument.
          unpack (ArrayLit _ [Spread _ inner]) = unpack inner
          unpack arg = arg
          value = case operand of
            ArrayLit _ [Spread _ _] | A.null names
              , inner <- unpack operand
              , sameType (resolve env.defs p.ty) (resolve env.defs (evaluate TInfer inner).ty) -> inner
            _ -> operand
          args = A.snoc prefix value
          mutableSpread ty = case resolve env.defs ty of
            TReadonlyArray el -> TArray el
            TTuple info ts | info.readonly -> TTuple (info { readonly = false }) ts
            _ -> ty
          evalWhole ctx e =
            let r = evaluate ctx e
            in if first e == first value then r { ty = mutableSpread r.ty } else r
          checked = applyCall self expectedResult env evalWhole at signature explicit { args, slots: Map.empty }
          relocate d | d.code == 2345 && d.at == first value = d { at = spread }
          relocate d = d
          -- Passing the tuple as one argument must still validate the
          -- spread operand when that conversion fails.
          iteration = if A.any (\d -> d.code == 2345 && d.at == first value) checked.errors then
                        (iterableType env.defs (first value) (evaluate TInfer value).ty).errors
                      else []
      in checked { errors = map relocate checked.errors <> iteration }
  | otherwise = withArguments env.defs evaluate source \check arguments ->
      applyCall self expectedResult env check at fn explicit arguments

expandSpread :: Definitions -> (Type -> Expr -> Typed) -> Array TypeParam -> Array Param -> Type -> Expr -> Boolean
expandSpread defs evaluate names init (TNamed _ n []) operand
    | Just variable <- A.find (\v -> v.name == n) names
    , Just _ <- Rest.arrayBound defs variable, not (A.any (sharedRest n) init) =
        case operand of
          ArrayLit _ _ -> true
          _ -> case resolve defs (evaluate TInfer operand).ty of
            TTuple _ _ -> true
            TArray _ -> true
            TReadonlyArray _ -> true
            _ -> false
expandSpread _ _ _ _ _ _ = false

-- When a callback and a rest parameter share a tuple, the callback
-- contributes a contravariant bound. Preserve that evidence.
sharedRest :: String -> Param -> Boolean
sharedRest name param = case param.ty of
  TFunction _ ps _ | Just slot <- A.last ps, slot.rest, TNamed _ key [] <- slot.ty -> key == name
  _ -> false

-- A homomorphic map on a type parameter still represents one tuple.
-- Use its array constraint only to establish iterability.
wholeRest :: Definitions -> Array TypeParam -> Type -> Boolean
wholeRest defs names ty = case ty of
  TNamed _ n [] | A.any (\param -> param.name == n) names -> true
  TTuple _ slots | A.any restSlot slots -> true
  _ -> case resolve defs ty of
    TTuple _ slots | A.any restSlot slots -> true
    TMapped _ | Just _ <- Mapped.sequenceBound defs (resolve defs) ty -> true
    TConditional _ _ _ _ _ -> isTupleOrArray 0 (apparent defs ty)
    TNamed _ n [] | Just (Parameter bound) <- lookupDef n defs -> isTupleOrArray 0 (apparent defs bound)
    _ -> false
  where
  isTupleOrArray d t
    | d >= 8 = false
    | otherwise = case resolve defs t of
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        TUnion ts -> not (A.null ts) && A.all (isTupleOrArray (d + 1)) ts
        TIntersection ts -> A.any (isTupleOrArray (d + 1)) ts
        _ -> false

-- Anonymous object types admit an implicit string index. Interfaces can
-- be reopened, and a class may have non-public state. Neither contributes
-- an implicit index. A declared dictionary or array-like index still wins.
enumerated :: Definitions -> Type -> Maybe Type
enumerated defs source =
  let open depth t = case t of
        TNamed _ n _ | depth < 64 -> case lookupDef n defs of
          Just (AliasBody _ body _ _ iface) -> iface || open (depth + 1) body
          _ -> false
        _ -> false
      fields fs =
        let index = A.find (case _ of
              {kind: IndexKey _ key} -> case resolve defs key of
                TString -> true
                _ -> false
              _ -> false) fs
            numeric = A.find (case _ of
              {kind: IndexKey _ key} -> case resolve defs key of
                TNumber -> true
                _ -> false
              _ -> false) fs
            stripOptUndef f =
              if not f.optional then f.ty
              else case f.ty of
                TUndefined -> TNever
                TUnion _ -> withoutUndefined f.ty
                TNamed _ _ _ -> case resolve defs f.ty of
                  TUndefined -> TNever
                  u@(TUnion _) -> withoutUndefined u
                  _ -> f.ty
                _ -> f.ty
            visible f = case f.kind of
              NamedKey -> Just (stripOptUndef f)
              ReadonlyKey -> Just (stripOptUndef f)
              MethodKey -> Just (stripOptUndef f)
              IndexKey _ _ -> Just f.ty
              _ -> Nothing
            members = A.mapMaybe visible fs
        in case index, numeric, fieldNamed "length" fs of
          Just f, _, _ -> Just f.ty
          _, Just f, Just len | not len.optional && assignable defs len.ty TNumber -> Just f.ty
          _, _, _ | open 0 source || A.length fs /= A.length members -> Nothing
          _, _, _ | A.null members -> Just TUnknown
          _, _, _ -> Just (union members)
  in case apparent defs source of
    TAny -> Just TUnknown
    TString -> Just TString
    TLiteral _ TString -> Just TString
    TArray t -> Just t
    TReadonlyArray t -> Just t
    TTuple _ ts -> Just (tupleElement ts)
    TObject fs -> fields fs
    TIntersection ts -> case intersect defs ts of
      TObject fs -> fields fs
      _ -> Nothing
    _ -> Nothing

-- The explicit type argument contextually checks fresh properties or
-- elements. With no type argument, retain literal types from const
-- assertions and use the ordinary non-generic overload as a fallback.
enumerationCall :: Definitions -> Type -> (Type -> Expr -> Typed) -> TypeParam -> Param -> Type -> Maybe TypeArg -> Expr -> Typed
enumerationCall defs expectedResult evaluate variable param result explicit arg =
  let context = case explicit, arg of
        Just item, ArrayLit _ _ -> TReadonlyArray item.ty
        Just item, ObjectLit _ _ -> TObject
          [{ at: -1, numeric: false, name: "s", kind: IndexKey false TString, optional: false, ty: item.ty }]
        _, _ -> TInfer
      value = evaluate context arg
      inferredType = enumerated defs value.ty
      isUnknownInferred = case inferredType of
        Just TUnknown -> true
        _ -> false
      fromExpected = case explicit of
        Nothing | (isAny value.ty || isUnknownInferred)
                , not (isAny expectedResult || inferred expectedResult) ->
          case Map.lookup variable.name (resultEvidence defs [variable] result expectedResult) of
            Just hint | not (isAny hint || inferred hint)
                      , inferred variable.constraint || assignable defs hint variable.constraint -> Just hint
            _ -> Nothing
        _ -> Nothing
      element = case explicit of
        Just item -> item.ty
        Nothing -> fromMaybe (fromMaybe TAny inferredType) fromExpected
      table = Map.singleton variable.name element
      expected = substitute table param.ty
      mismatchArg _ = diagnostic (first arg) 2345
        ("Argument of type '" <> describeType value.ty <> "' is not assignable to parameter of type '" <> describeType expected <> "'.")
      issues = case explicit, inferredType of
        _, _ | not (A.null value.errors) -> value.errors
        _, Nothing -> [mismatchArg unit]
        Just _, Just t | inferred context && not (assignable defs t element) -> [mismatchArg unit]
        _, _ -> []
  in { ty: substitute table result, errors: issues }

-- The generic Object.fromEntries overload supplies tuple context to
-- fresh arrays and projected entries. Once stored, a loose array of
-- arrays only satisfies the fallback overload, even if each has length 2.
fromEntries :: Definitions -> Type -> (Type -> Expr -> Typed) -> TypeParam -> Param -> Type -> Maybe TypeArg -> Expr -> Typed
fromEntries defs expectedResult evaluate variable param result explicit arg =
  let valHint = case resolve defs (resultContext defs expectedResult) of
        TObject fs -> case A.findMap (\f -> case f.kind of
          IndexKey _ _ -> Just f.ty
          _ -> Nothing) fs of
          Just t -> t
          Nothing -> case A.filter isNamed fs of
            [] -> TInfer
            ns -> union (map _.ty ns)
        _ -> TInfer
      hint = TReadonlyArray (syntheticTuple true [TInfer, valHint])
      iterHint = TNamed (-2) "Iterable" [{ at: -1, ty: syntheticTuple true [TInfer, valHint] }]
      rawInput = evaluate (case arg of
        ArrayLit _ _ -> hint
        Call _ _ _ _ -> iterHint
        _ -> TInfer) arg
      input = case arg, explicit of
        Call _ _ _ _, Nothing | not (A.null rawInput.errors)
          && A.all (\d -> d.at == first arg && d.code == 2345) rawInput.errors ->
          rawInput { errors = [] }
        _, _ -> rawInput
      iter = iterableType defs (first arg) input.ty
      parts t = case apparent defs t of
        TUnion members -> A.concatMap parts members
        TNever -> []
        v -> [v]
      items = parts iter.ty
      pair = case _ of
        TTuple _ [k, v] | not (optionalSlot v) && not (restSlot v) &&
          assignable defs (slotType k) (TUnion [TString, TNumber, TSymbol]) -> Just (slotType v)
        TAny -> Just TAny
        _ -> Nothing
      candidates = A.mapMaybe pair items
      element = case explicit of
        Just supplied -> supplied.ty
        Nothing -> fromMaybe TAny (A.head candidates)
      value = case explicit of
        Nothing | A.all (case _ of
          TLiteral _ _ -> true
          _ -> false) candidates && not (A.null candidates) -> union candidates
        _ -> element
      inferredPair = A.length candidates == A.length items && A.all (flip (assignable defs) value) candidates
      fallback = A.all (flip (assignable defs) (TReadonlyArray TAny)) items
      table = Map.singleton variable.name value
      invalid expected = diagnostic (first arg) 2345
        ("Argument of type '" <> describeType input.ty <> "' is not assignable to parameter of type '" <> describeType expected <> "'.")
      issues = case explicit of
        _ | not (A.null input.errors) -> input.errors
        _ | A.null iter.errors && inferredPair -> []
        Just _ -> [invalid (substitute table param.ty)]
        _ | A.null iter.errors && fallback -> []
        _ -> [noMatch (invalid (TNamed (-2) "Iterable" [{ at: -1, ty: TReadonlyArray TAny }]))]
      output = case explicit of
        Nothing | not inferredPair -> TAny
        _ -> substitute table result
  in { ty: output, errors: issues }

-- Object.freeze is shallow. Preserve direct literal members, but do
-- not turn a nested object literal or array into a const assertion.
-- Functions and constructors retain the original signatures.
frozenValue :: Definitions -> Expr -> Type -> Type
frozenValue defs expr value =
  let literal f = case expr of
        ObjectLit _ props -> case A.find (\p -> p.at == f.at) props of
          Just { value: Literal _ raw t } | primitiveConstraint defs t -> f { ty = TLiteral raw t }
          _ -> f
        _ -> f
  in case resolve defs value of
    TFunction _ _ _ -> value
    TObject fs | A.any (\f -> isCall f || isConstruct f) fs -> value
    TObject fs | ObjectLit _ _ <- expr -> Mapped.readonly (TObject (map literal fs))
    arr@(TArray _) -> Mapped.readonly arr
    tuple@(TTuple _ _) -> Mapped.readonly tuple
    TNamed _ _ _ -> TNamed (-1) "Readonly" [{ at: -1, ty: value }]
    TObject _ -> TNamed (-1) "Readonly" [{ at: -1, ty: value }]
    _ -> widen value

-- A concrete projection should escape the call as its value type.
-- Otherwise an inferred export can capture a private owner from
-- another module. Unresolved type parameters remain symbolic.
callResult :: Definitions -> Type -> Type
callResult defs = go 0
  where
  mapShared f xs =
    let ys = map f xs
        n = A.length xs
        same i
          | i >= n = true
          | otherwise = case A.index xs i, A.index ys i of
              Just a, Just b -> sameTypeRef a b && same (i + 1)
              _, _ -> false
    in if same 0 then xs else ys
  go d ty
    | d >= 16 = ty
    | otherwise = case ty of
        t@(TNamed _ "Awaited" [_]) -> resolve defs t
        TNamed _ n [fn] | A.elem n ["InstanceType", "ReturnType", "Parameters", "ConstructorParameters"]
          , not (memberDef n defs)
          , Just result <- signatureResult (n == "InstanceType" || n == "ConstructorParameters")
              (n == "Parameters" || n == "ConstructorParameters") (resolve defs) fn.ty -> result
        TNamed pos kind [a] | Async.recognized kind ->
          let inner = go (d + 1) a.ty
          in if sameTypeRef inner a.ty then ty else TNamed pos kind [a { ty = inner }]
        TTuple ro ts ->
          let ts' = mapShared (go (d + 1)) ts
          in if A.length ts' == A.length ts && sameArr ts ts' then ty else TTuple ro ts'
        TReadonlyArray t ->
          let t' = go (d + 1) t
          in if sameTypeRef t' t then ty else TReadonlyArray t'
        TArray t ->
          let t' = go (d + 1) t
          in if sameTypeRef t' t then ty else TArray t'
        TUnion ts ->
          let ts' = mapShared (go (d + 1)) ts
              clean = case ts' of
                [a, TUndefined] | not (needsUnionNorm a) && not (isNullOrUndef a) -> sameArr ts ts'
                [a, TNull] | not (needsUnionNorm a) && not (isNullOrUndef a) -> sameArr ts ts'
                [TUndefined, a] | not (needsUnionNorm a) && not (isNullOrUndef a) -> sameArr ts ts'
                [TNull, a] | not (needsUnionNorm a) && not (isNullOrUndef a) -> sameArr ts ts'
                _ -> false
          in if clean then ty else union ts'
        -- An unconstrained source contributes no members to the
        -- intersection. A nullish source cannot coexist with an
        -- explicitly non-null target such as Object.assign's.
        TIntersection ts | A.any isAny ts -> TAny
        TIntersection ts | A.any nullish ts && A.any (flip (assignable defs) (TObject [])) ts -> TNever
        TIntersection ts -> case A.filter (case _ of
          TUnknown -> false
          _ -> true) ts of
          [] -> TUnknown
          [t] -> t
          parts -> TIntersection parts
        t@(TKeyOf _) -> resolve defs t
        t@(TIndexed _ _ _) -> resolve defs t
        -- Keep a selected named result as a reference. Expanding it to
        -- an anonymous object loses its identity in later declarations.
        t@(TConditional _ _ _ _ _) -> case diagnosticType defs t of
          named@(TNamed _ _ _) -> named
          _ -> resolve defs t
        t@(TMapped _) -> case resolve defs t of
          same@(TMapped _) -> same
          reduced -> go (d + 1) reduced
        t -> t
  sameArr xs ys = loop 0
    where
    n = A.length xs
    loop i
      | i >= n = true
      | otherwise = case A.index xs i, A.index ys i of
          Just a, Just b -> sameTypeRef a b && loop (i + 1)
          _, _ -> false
  needsUnionNorm = case _ of
    TNever -> true
    TAny -> true
    TUnknown -> true
    TUnion _ -> true
    _ -> false
  isNullOrUndef = case _ of
    TUndefined -> true
    TNull -> true
    _ -> false

-- Only the first incompatible argument contributes relation
-- errors. Nested expressions can still fail independently, even
-- with the same diagnostic code. A contextual mismatch is
-- anchored to the argument or to one of its literal slots.
-- Do not reevaluate nested calls to classify their errors.
callDiagnostics :: Boolean -> Array Param -> Type -> Array Expr -> Array (Array Diagnostic) -> Array Diagnostic
callDiagnostics useSubtype params result args groups =
  let allErrors = A.concat groups
      relation d = d.code == 2345 || d.code == 2322 || d.code == 2353 || d.code == 2739 || d.code == 2740 || d.code == 2741
      contextual site value d
        | d.at == site = true
        | otherwise = case value of
            ArrayLit _ xs -> A.any (\x -> contextual (first x) x d) xs
            ObjectLit _ fs -> A.any (\p -> contextual p.at p.value d) fs
            Arrow _ _ _ _ spec [Return pos body] | spec.concise -> contextual pos body d
            _ -> false
      select state i ds
        | not (A.any relation ds) = state { errors = state.errors <> ds }
        | Just arg <- A.index args i =
            -- A callback inferred from a failed signature can
            -- itself contain call mismatches based on those inputs.
            let dependent = case arg of
                  Arrow _ _ ps _ _ _ -> state.failed && A.any (inferred <<< _.ty) ps
                  _ -> false
                keep d = not (relation d && contextual (first arg) arg d || dependent && d.code == 2345)
                independent = A.filter keep ds
            in { errors: state.errors <> if state.failed then independent else ds
               , failed: state.failed || A.length independent < A.length ds }
        | otherwise = state { errors = state.errors <> ds }
      errors = if A.length allErrors < 2 then allErrors
               else if A.length (A.filter (A.any relation) groups) < 2 then
                 let directArg e = A.any (\arg -> contextual (first arg) arg e) args
                 in case A.find (\e -> e.code == 2345 && directArg e) allErrors of
                   Nothing -> allErrors
                   Just bad -> A.filter (\e -> e.code /= 2345 || e.at == bad.at || not (directArg e)) allErrors
               else (foldl (\state part -> select state part.i part.ds) { errors: [], failed: false }
                      (A.mapWithIndex (\i ds -> { i, ds }) groups)).errors
      issue d = case A.head params, A.head args of
        Just p, Just arg | not useSubtype && Library.hasOverloads p result (A.length args) d.code (d.at == first arg) ->
          noMatch d
        _, _ -> d
  in map issue errors

-- A fixed signature gives each argument its context directly. Receivers,
-- library predicates and variable arity need the full application rules.
fixedArguments :: Array Param -> Array Expr -> Boolean
fixedArguments params args =
  let nArgs = A.length args
      nParams = A.length params
      allSimple i
        | i >= nParams = true
        | otherwise = case A.index params i of
            Just p -> not p.rest && p.at >= -1 && p.name /= "freezeTarget" && p.name /= "entries"
              && (i < nArgs || p.optional)
              && allSimple (i + 1)
            Nothing -> true
  in nArgs <= nParams && allSimple 0 && not (A.any isSpread args) &&
  case A.head params of
    Just p -> p.name /= "this" && not (Library.isPredicate p)
    Nothing -> true

isTrivialValidCallArg :: Type -> Boolean
isTrivialValidCallArg = case _ of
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
  TArray t -> isTrivialValidCallArg t
  TReadonlyArray t -> isTrivialValidCallArg t
  _ -> false

fixedArrayRestArguments :: Array Param -> Array Expr -> Maybe Type
fixedArrayRestArguments params args =
  let nParams = A.length params
      nArgs = A.length args
      lastIdx = nParams - 1
      headOk = case A.head params of
        Just p -> p.name /= "this" && not (Library.isPredicate p)
        Nothing -> false
      prefixOk i
        | i >= lastIdx = true
        | otherwise = case A.index params i of
            Just p -> not p.rest && p.at >= -1 && p.name /= "freezeTarget" && p.name /= "entries"
              && (i < nArgs || p.optional)
              && prefixOk (i + 1)
            Nothing -> false
  in if nParams < 1 || not headOk || A.any isSpread args || not (prefixOk 0) then Nothing
     else case A.index params lastIdx of
       Just p | p.rest && p.at >= -1 && p.name /= "freezeTarget" && p.name /= "entries" ->
         case p.ty of
           TArray el -> Just el
           TReadonlyArray el -> Just el
           TAny -> Just TAny
           _ -> Nothing
       _ -> Nothing

isArrowExpr :: Expr -> Boolean
isArrowExpr = case _ of
  Arrow _ _ _ _ _ _ -> true
  _ -> false

hasOpenInferTy :: Type -> Boolean
hasOpenInferTy = case _ of
  TInfer -> true
  TNamed _ _ ts -> A.any (hasOpenInferTy <<< _.ty) ts
  TArray t -> hasOpenInferTy t
  TReadonlyArray t -> hasOpenInferTy t
  TTuple _ ts -> A.any hasOpenInferTy ts
  TSlot _ _ _ _ t -> hasOpenInferTy t
  TUnion ts -> A.any hasOpenInferTy ts
  TIntersection ts -> A.any hasOpenInferTy ts
  TObject fs -> A.any (hasOpenInferTy <<< _.ty) fs
  TFunction _ ps r -> A.any (hasOpenInferTy <<< _.ty) ps || hasOpenInferTy r
  _ -> false

samePrimTy :: Type -> Type -> Boolean
samePrimTy a b = case a, b of
  TString, TString -> true
  TNumber, TNumber -> true
  TBoolean, TBoolean -> true
  TVoid, TVoid -> true
  TUndefined, TUndefined -> true
  TNull, TNull -> true
  TSymbol, TSymbol -> true
  TBigInt, TBigInt -> true
  _, _ -> false

sameOrNullishRef :: Type -> Type -> Boolean
sameOrNullishRef src dst =
  sameTypeRef src dst || case dst of
    TUnion ts -> A.any (sameTypeRef src) ts && A.all (\u -> sameTypeRef src u || nullish u) ts
    _ -> false

trivialArgMatch :: Type -> Type -> Boolean
trivialArgMatch src dst =
  sameOrNullishRef src dst || isAny dst || sameType dst TUnknown || case src of
    TNever -> true
    TLiteral _ base -> samePrimTy base dst || case dst of
      TUnion ts -> A.any (samePrimTy base) ts
      _ -> false
    _ -> samePrimTy src dst || case dst of
      TUnion ts -> A.any (samePrimTy src) ts
      _ -> false

data SameNamedClass = SameNamedSkip | SameNamedStructural | SameNamedZip (Array TypeParam)

classifySameNamed :: Definitions -> String -> SameNamedClass
classifySameNamed defs x
  | x == "NoInfer" || x == "Extract" || x == "Exclude"
    || x == "Pick" || x == "Partial" || x == "Required" || x == "Readonly"
    || x == "Iterable" || x == "ArrayLike" || x == "Awaited" = SameNamedSkip
  | otherwise = case lookupDef x defs of
      Just (AliasBody params body _ _ _) -> case body of
        TConditional _ _ _ _ _ -> SameNamedSkip
        TNamed _ _ _ -> SameNamedSkip
        TMapped _ -> SameNamedSkip
        _ ->
          if case resolve defs body of
               TFunction _ _ _ -> true
               TObject fs -> A.any isCall fs
               _ -> false
          then SameNamedStructural
          else SameNamedZip params
      _ -> SameNamedSkip

isSafeErasedContainer :: String -> Boolean
isSafeErasedContainer nm =
  nm == "Array" || nm == "ReadonlyArray" || nm == "Map" || nm == "ReadonlyMap"
    || nm == "Set" || nm == "ReadonlySet" || nm == "Promise" || nm == "PromiseLike"
    || nm == "Iterable" || nm == "IterableIterator" || nm == "Iterator"
    || nm == "WeakMap" || nm == "WeakSet"

mapAllMaybe :: forall a b. (a -> Maybe b) -> Array a -> Maybe (Array b)
mapAllMaybe f xs = go 0 []
  where
  n = A.length xs
  go i acc
    | i >= n = Just acc
    | otherwise = case A.index xs i of
        Just x -> case f x of
          Just y -> go (i + 1) (A.snoc acc y)
          Nothing -> Nothing
        Nothing -> Just acc

eraseFreeForFilter :: Array TypeParam -> Type -> Maybe Type
eraseFreeForFilter ns = goErase 0 true
  where
  goErase d isTop = case _ of
    t@(TLiteral _ _) -> Just t
    TString -> Just TString
    TNumber -> Just TNumber
    TBoolean -> Just TBoolean
    TBigInt -> Just TBigInt
    TSymbol -> Just TSymbol
    TNull -> Just TNull
    TUndefined -> Just TUndefined
    TVoid -> Just TVoid
    TAny -> Just TAny
    TUnknown -> Just TUnknown
    TNever -> Just TNever
    TNonPrimitive -> Just TNonPrimitive
    TNonNullUnknown -> Just TNonNullUnknown
    t@(TEnumMember _ _ _ _) -> Just t
    _ | d >= 5 -> Nothing
    t@(TNamed _ x []) -> case A.find (\p -> p.name == x) ns of
      Just p ->
        if isTop && not (inferred p.constraint) && not (mayReferTo (hasTypeParam ns) p.constraint)
        then goErase (d + 1) false p.constraint
        else Just TAny
      Nothing -> Just t
    t@(TNamed pos x ts) ->
      if not (mayReferTo (hasTypeParam ns) t) then Just t
      else if not (isSafeErasedContainer x) then Nothing
      else map (TNamed pos x) (mapAllMaybe (\a -> map (\ty' -> a { ty = ty' }) (goErase (d + 1) false a.ty)) ts)
    TArray t -> map TArray (goErase (d + 1) false t)
    TReadonlyArray t -> map TReadonlyArray (goErase (d + 1) false t)
    TTuple info ts ->
      if A.any restSlot ts then Nothing
      else map (TTuple info) (mapAllMaybe (goErase (d + 1) false) ts)
    TUnion ts -> map TUnion (mapAllMaybe (goErase (d + 1) isTop) ts)
    TIntersection ts -> map TIntersection (mapAllMaybe (goErase (d + 1) false) ts)
    TObject fs ->
      if A.any (\f -> case f.kind of
        IndexKey _ _ -> true
        ComputedKey _ _ -> true
        _ -> false) fs then Nothing
      else map TObject (mapAllMaybe (\f -> map (\ty' -> f { ty = ty' }) (goErase (d + 1) false f.ty)) fs)
    TFunction fns fps fret ->
      if not (A.null fns) then Nothing
      else case mapAllMaybe (\p -> map (\ty' -> p { ty = ty' }) (goErase (d + 1) false p.ty)) fps of
        Nothing -> Nothing
        Just fps' -> case goErase (d + 1) false fret of
          Nothing -> Nothing
          Just fret' -> Just (TFunction fns fps' fret')
    _ -> Nothing

checkKnownPair :: Definitions -> Type -> Type -> Int
checkKnownPair defs kvTy expected = case kvTy, expected of
  TLiteral a TString, TLiteral b TString -> if sameCooked a b then 0 else 2
  TLiteral a TBoolean, TLiteral b TBoolean -> if a == b then 0 else 2
  _, _ | isUnitLiteral kvTy && isUnitLiteral expected && disjointUnitLiteral kvTy expected -> 2
  _, _ | sameTypeRef kvTy expected -> 0
  _, _ | subtype defs kvTy expected -> 0
  _, TIntersection _ -> 1
  _, _ | assignable defs kvTy expected -> 1
  _, _ -> 2

checkFixedArgs :: Boolean -> Array Param -> Type -> Array Expr -> (Type -> Expr -> Typed) -> Array Diagnostic
checkFixedArgs useSubtype params result args evaluate = go 0
  where
  nArgs = A.length args
  evalAt i arg = case A.index params i of
    Just p -> (evaluate (optional p.optional p.ty) arg).errors
    Nothing -> []
  go i
    | i >= nArgs = []
    | otherwise = case A.index args i of
        Just arg ->
          let errs = evalAt i arg
          in if A.null errs then go (i + 1)
             else
               let prefix = A.replicate i []
                   restErrs = A.mapWithIndex (\j a -> evalAt (i + 1 + j) a) (A.drop (i + 1) args)
               in callDiagnostics useSubtype params result args (prefix <> [errs] <> restErrs)
        Nothing -> []

checkFixedRestArgs :: Boolean -> Array Param -> Type -> Type -> Array Expr -> (Type -> Expr -> Typed) -> Array Diagnostic
checkFixedRestArgs useSubtype raw restElem result args evaluate = go 0
  where
  nArgs = A.length args
  lastIdx = A.length raw - 1
  evalAt i arg =
    let target = if i < lastIdx then case A.index raw i of
          Just p -> optional p.optional p.ty
          Nothing -> restElem
        else restElem
    in (evaluate target arg).errors
  go i
    | i >= nArgs = []
    | otherwise = case A.index args i of
        Just arg ->
          let errs = evalAt i arg
          in if A.null errs then go (i + 1)
             else
               let prefix = A.replicate i []
                   restErrs = A.mapWithIndex (\j a -> evalAt (i + 1 + j) a) (A.drop (i + 1) args)
               in callDiagnostics useSubtype raw result args (prefix <> [errs] <> restErrs)
        Nothing -> []

checkArgsWithTrial :: Boolean -> Boolean -> (Array Diagnostic -> Boolean) -> Array Param -> Type -> Array Expr -> (Int -> Expr -> Array Diagnostic) -> Array Diagnostic
checkArgsWithTrial useSubtype trialMode skipResult params result args evalAt =
  let nArgs = A.length args
      checkLinear i
        | i >= nArgs = []
        | otherwise = case A.index args i of
            Just arg ->
              let errs = evalAt i arg
              in if A.null errs then checkLinear (i + 1)
                 else if trialMode && skipResult errs then errs
                 else
                   let prefix = A.replicate i []
                       restErrs = A.mapWithIndex (\j a -> evalAt (i + 1 + j) a) (A.drop (i + 1) args)
                   in callDiagnostics useSubtype params result args (prefix <> [errs] <> restErrs)
            Nothing -> []
      checkSplit _ =
        let runPass wantArrow i groups anyErr
              | i >= nArgs = { fail: Nothing, groups, anyErr }
              | otherwise = case A.index args i of
                  Just arg | isArrowExpr arg == wantArrow ->
                    let errs = evalAt i arg
                    in if A.null errs then runPass wantArrow (i + 1) groups anyErr
                       else if skipResult errs then { fail: Just errs, groups: [], anyErr: true }
                       else
                         let base = if anyErr then groups else A.replicate nArgs []
                             next = fromMaybe base (A.updateAt i errs base)
                         in runPass wantArrow (i + 1) next true
                  _ -> runPass wantArrow (i + 1) groups anyErr
            p1 = runPass false 0 [] false
        in case p1.fail of
          Just errs -> errs
          Nothing ->
            let p2 = runPass true 0 p1.groups p1.anyErr
            in case p2.fail of
              Just errs -> errs
              Nothing -> if not p2.anyErr then []
                         else callDiagnostics useSubtype params result args p2.groups
      hasMixedArrows = trialMode && nArgs >= 2 && A.any isArrowExpr args && A.any (not <<< isArrowExpr) args
  in if hasMixedArrows then checkSplit unit else checkLinear 0

applyCall :: Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> CallArguments -> Typed
applyCall self expectedResult env evaluate at fn explicit arguments =
  applyCallCore Nothing false false Nothing (const false) self expectedResult env evaluate at fn explicit arguments

applyCallCore :: Maybe (Array Diagnostic) -> Boolean -> Boolean -> Maybe (Array Param) -> (Array Diagnostic -> Boolean) -> Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> CallArguments -> Typed
applyCallCore mbExplicitIssues useSubtype trialMode mbPreExpanded skipResult self expectedResult env evaluate at fn explicit arguments@{ args } =
  let defs = env.defs
      tupleChoice (TTuple _ _) = true
      tupleChoice _ = false
      typeIssues = case mbExplicitIssues of
        Just prior -> prior
        Nothing
          | A.null explicit || A.all (isTrivialValidCallArg <<< _.ty) explicit -> []
          | otherwise ->
              let checkExplicit = if env.cold.suppressSuggestions then typeErrorsNoSuggest else typeErrors
              in checkNames env defs (\scope -> A.concatMap (checkExplicit scope <<< _.ty) explicit)
      recurse targetFn = applyCallCore (Just typeIssues) false false Nothing (const false) self expectedResult env evaluate at targetFn explicit arguments
      dynamic (TNamed (-2) "Function" []) = true
      dynamic _ = false
      noSignature errors =
        { ty: TAny
        , errors: typeIssues <> errors <> A.concatMap (\arg -> (evaluate TInfer arg).errors) args
        }
      -- call, apply and partial binding extract one monomorphic
      -- signature from their receiver. Its own type parameters are
      -- instantiated at their bounds before checking runtime arguments.
      reflected (TFunction ns ps ret) = substitute (signatureBounds ns) (TFunction [] ps ret)
      reflected other = other
      -- A surviving signature is also the callable bound of a
      -- deferred conditional whose other branch is never. The positive
      -- test refines values flowing out of the function, including
      -- callback arguments, but cannot restrict ordinary inputs.
      refine probe bound positive ty = case ty of
        TFunction [] ps ret ->
          let input p = p { ty = refine probe bound (not positive) p.ty }
          in TFunction [] (map input ps) (refine probe bound positive ret)
        _ | sameArgument probe ty, positive || localParameter probe -> TIntersection [ty, bound]
        _ -> ty
      -- An inline type parameter is narrowed in its own true arm.
      -- Upon alias instantiation the caller supplies the input type.
      localParameter (TNamed _ n []) | TConditional _ _ _ _ _ <- fn
        , Just (Parameter _) <- lookupDef n defs = true
      localParameter _ = false
      branchType binder probe branch =
        if binder == "" then branch else substitute (Map.singleton binder probe) branch
  in case resolve defs fn of
    TNamed _ n [] | Just (Parameter bound) <- lookupDef n defs
      , not (inferred bound) && not (isAny bound) && not (sameType bound TUnknown) && not (isAny (apparent defs fn)) ->
      recurse bound
    TConditional binder probe bound yes@(TFunction _ _ _) TNever | not (hasInference bound) ->
      let signature = refine probe bound true (branchType binder probe yes)
      in recurse signature
    TConditional binder probe _ TNever no@(TFunction _ _ _) ->
      recurse (branchType binder probe no)
    target@(TFunction ns ps _) | not (A.null ns), A.null explicit
      , Just p <- A.head ps, p.at == -5 || p.at == -6 ->
        recurse (reflected target)
    target | Just bound <- Library.bindCall (A.length args) target ->
      let selected = if A.null explicit then reflected bound else bound
          checked = recurse selected
          -- Binding this alone can match either bind overload. With a
          -- longer prefix only the variadic overload is a candidate.
          report d = case args of
            [arg] | d.at == first arg && d.code == 2345 -> noMatch d
            [] | d.code == 2554 -> diagnostic at 2555 "Expected at least 1 arguments, but got 0."
            _ -> d
      in checked { errors = map report checked.errors }
    TFunction _ [p, tuple] result | p.at == -5 && not tuple.optional && A.length args == 1 ->
      { ty: result, errors: [diagnostic at 2684 "The 'this' context cannot be invoked without arguments."]
        <> A.concatMap (\arg -> (evaluate TInfer arg).errors) args }
    TUnion parts | Just signature <- arrayCall parts ->
      recurse signature
    TUnion parts | Just signature <- sharedCall defs parts ->
      recurse signature
    TIndexed _ owner key | Just bound <- readBound resolve defs owner key
      , TUnion parts <- resolve defs bound, Just signature <- sharedCall defs parts ->
      recurse signature
    TFunction [] ps result
      | A.null explicit, Just p <- A.last ps, p.rest, TNever <- resolve defs p.ty
      , init <- A.dropEnd 1 ps, not (A.any (\q -> q.name == "this") init) ->
          let prefixCount = A.length init
              prefixArgs = A.take prefixCount args
              restArgs = A.drop prefixCount args
              prefixTyped = A.zipWith (\q arg -> evaluate q.ty arg) init prefixArgs
              restTyped = map (evaluate TInfer) restArgs
              prefixErrors = A.concatMap _.errors prefixTyped <> A.concatMap _.errors restTyped
              arityErr = if A.length args < minimumArguments defs init then arityErrors defs at init prefixArgs else []
              actual = syntheticTuple false (map _.ty restTyped)
              pos = fromMaybe at (map first (A.head restArgs))
          in { ty: result
             , errors: if not (A.null prefixErrors) then prefixErrors
                       else if not (A.null arityErr) then arityErr
                       else mismatch defs Argument pos actual TNever }
    -- A tuple-rest union describes a choice of argument lists. This is
    -- how Iterator.next permits omission without accepting undefined.
    TFunction [] [p] result
      | p.rest, TUnion choices <- p.ty, A.all tupleChoice choices, A.null explicit ->
          let selected = A.filter (\t -> case t of
                TTuple _ slots -> A.length slots == A.length args
                _ -> false) choices
              target i = case selected of
                [TTuple _ slots] -> fromMaybe TInfer (map slotType (A.index slots i))
                _ -> TInfer
              typed = A.mapWithIndex (\i arg -> evaluate (target i) arg) args
              errors = A.concatMap _.errors typed
              actual = syntheticTuple false (map _.ty typed)
              pos = fromMaybe at (map first (A.head args))
          in { ty: result, errors: if A.null errors then mismatch defs Argument pos actual p.ty else errors }
    TFunction [_] [p] _ | p.at == -1 && p.name == "freezeTarget"
      , [arg] <- args, A.null explicit, not (isSpread arg) ->
        let ctxTarget = case expectedResult of
              TNamed _ "Readonly" [a] -> a.ty
              other -> other
            input = evaluate ctxTarget arg
        in input { ty = frozenValue defs arg input.ty }
    TFunction [variable] [p] result
      | Library.isEnumeration p, [arg] <- args, not (isSpread arg), A.length explicit <= 1 ->
          let selected = enumerationCall defs expectedResult evaluate variable p result (A.head explicit) arg
          in selected { errors = typeIssues <> selected.errors }
    TFunction [] params result | A.null explicit && fixedArguments params args ->
      if not trialMode then
        let errors = checkFixedArgs useSubtype params result args evaluate
        in { ty: callResult defs result, errors }
      else
        let evalAt i arg = case A.index params i of
              Just p -> (evaluate (optional p.optional p.ty) arg).errors
              Nothing -> []
            errors = checkArgsWithTrial useSubtype true skipResult params result args evalAt
        in { ty: if skipResult errors then TNever else callResult defs result, errors }
    TFunction names raw result ->
      applyCallFunction typeIssues useSubtype trialMode mbPreExpanded skipResult self expectedResult env evaluate at names raw result explicit arguments
    TIntersection [TFunction [variable] [p] result, TFunction [] [_] TAny]
      | p.at == -1, p.name == "entries", [arg] <- args, not (isSpread arg), A.length explicit <= 1 ->
          let selected = fromEntries defs expectedResult evaluate variable p result (A.head explicit) arg
          in selected { errors = typeIssues <> selected.errors }
    TIntersection signatures ->
      let parts = intersectionParts defs signatures
          plain (TFunction _ _ _) = true
          plain _ = false
      in if not (A.all plain parts) && impossible defs parts then
           noSignature [diagnostic at 2349 "This expression is not callable.\n  Type 'never' has no call signatures."]
         else case overload typeIssues self fn expectedResult env evaluate at parts explicit arguments of
           Just selected -> selected
           Nothing | A.any dynamic parts -> recurse TAny
           Nothing -> noSignature [diagnostic at 2349 "This expression is not callable."]
    TObject fields | A.any isCall fields ->
      let signatures = map (receiverType fn <<< _.ty) (orderedCallFields fields)
          isPlainFn (TFunction _ _ _) = true
          isPlainFn _ = false
      in case signatures of
        [one] -> recurse one
        _ | A.all isPlainFn signatures ->
          case overload typeIssues self fn expectedResult env evaluate at signatures explicit arguments of
            Just selected -> selected
            Nothing -> noSignature [diagnostic at 2349 "This expression is not callable."]
        _ -> recurse (TIntersection signatures)
    TObject fields -> case A.find isConstruct fields of
      Just _ -> noSignature [diagnostic at 2348 ("Value of type '" <> describeType fn <> "' is not callable. Did you mean to include 'new'?")]
      Nothing -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> describeType fn <> "' has no call signatures.")]
    TNamed (-2) "Function" [] -> recurse TAny
    TAny | not (A.null explicit) -> noSignature [diagnostic at 2347 "Untyped function calls may not accept type arguments."]
    ty | isAny ty -> noSignature []
    ty -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> describeType (widen ty) <> "' has no call signatures.")]

applyCallFunction
  :: Array Diagnostic -> Boolean -> Boolean -> Maybe (Array Param) -> (Array Diagnostic -> Boolean)
  -> Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int
  -> Array TypeParam -> Array Param -> Type -> Array TypeArg -> CallArguments -> Typed
applyCallFunction typeIssues useSubtype trialMode mbPreExpanded skipResult self expectedResult env evaluate at names raw result explicit arguments@{ args }
  | A.null names && A.null explicit, Just restElem <- fixedArrayRestArguments raw args =
      if not trialMode then
        let errors = checkFixedRestArgs useSubtype raw restElem result args evaluate
        in { ty: callResult env.defs result, errors }
      else
        let lastIdx = A.length raw - 1
            evalAt i arg =
              let target = if i < lastIdx then case A.index raw i of
                    Just p -> optional p.optional p.ty
                    Nothing -> restElem
                  else restElem
              in (evaluate target arg).errors
            errors = checkArgsWithTrial useSubtype true skipResult raw result args evalAt
        in { ty: if skipResult errors then TNever else callResult env.defs result, errors }
  | otherwise =
      let defs = env.defs
          generic = not (A.null names) && A.null explicit
          lo = minimumArity names
          hi = A.length names
          wrong = not (A.null explicit) && (A.length explicit < lo || A.length explicit > hi)
          declared = case A.last raw of
            Just p | p.rest, not (A.null explicit), not wrong ->
              A.snoc (A.dropEnd 1 raw) (p { ty = substitute (instantiate names (map _.ty explicit)) p.ty })
            _ -> raw
          restExpandable = case A.last declared of
            Just p | p.rest -> Rest.couldExpandRest p.ty
            _ -> false
          restDefs = if generic && restExpandable then parameters defs names else defs
          runtimeDecl = runtimeParameters declared
          restPair =
            if not restExpandable then
              { layout: Nothing
              , params: case mbPreExpanded of
                  Just pre | not wrong -> pre
                  _ -> expandRest restDefs runtimeDecl
              }
            else case A.last runtimeDecl of
              Just p | p.rest ->
                let pat = inferencePattern restDefs p.ty
                    lay = Rest.layoutFromPattern defs (if generic then names else []) runtimeDecl (A.length args) p pat
                    ps = case lay of
                      Just plan -> plan.params
                      Nothing -> case mbPreExpanded of
                        Just pre | not wrong && not generic -> pre
                        _ -> expandRestFromPattern restDefs runtimeDecl p pat
                in { layout: lay, params: ps }
              _ -> { layout: Nothing, params: runtimeDecl }
          layout = restPair.layout
          params = restPair.params
          typeArgs = if wrong || A.null explicit then [] else argumentErrors defs names explicit
          earlyArity
            | wrong =
                let count = if lo == hi then show hi else show lo <> "-" <> show hi
                    position = fromMaybe (at + 2) (map _.at (A.head explicit))
                in [diagnostic position 2558 ("Expected " <> count <> " type arguments, but got " <> show (A.length explicit) <> ".")]
            | Just plan <- layout = Rest.checkArity defs at plan args
            | otherwise = []
      in if trialMode && (skipResult typeArgs || ((wrong || isJust layout) && skipResult earlyArity)) then
           { ty: TNever, errors: typeIssues <> typeArgs <> earlyArity }
         else
           applyCallFunctionInfer defs typeIssues useSubtype trialMode skipResult self expectedResult env evaluate at names raw result explicit arguments generic wrong layout params typeArgs earlyArity

applyCallFunctionInfer
  :: Definitions -> Array Diagnostic -> Boolean -> Boolean -> (Array Diagnostic -> Boolean)
  -> Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int
  -> Array TypeParam -> Array Param -> Type -> Array TypeArg -> CallArguments
  -> Boolean -> Boolean -> Maybe Rest.Layout -> Array Param -> Array Diagnostic -> Array Diagnostic -> Typed
applyCallFunctionInfer defs typeIssues useSubtype trialMode skipResult self expectedResult env evaluate at names raw result explicit arguments@{ args } generic wrong layout params typeArgs earlyArity =
  let receiver = case A.head raw of
        Just p | p.name == "this", not (inferred self) -> Just p.ty
        _ -> Nothing
      seed = case receiver of
        Just t | generic -> inferFrom defs names t self initial
        _ -> initial
      inferredRes = if generic then inferArguments (isNothing layout) seed expectedResult result defs evaluate names params args
                    else { types: [], ctxs: [], preEvidence: Nothing, rawResultEv: Nothing }
      inferredArgs = if generic then propagate defs names params result args inferredRes.types
                     else { types: [], lifted: [], result }
      inferTypes = inferredArgs.types
      inferCtxs = if A.null inferredArgs.lifted then inferredRes.ctxs else []
      callDefs = parameters defs inferredArgs.lifted
      fixedLiterals = if generic then assertedParameters env params args inferTypes names else []
      candidatesForInference =
        if A.null fixedLiterals then names
        else map (\p -> if A.elem p.name fixedLiterals then p { modifier = "const" } else p) names
      elementType from keep i mArg =
        let arg = fromMaybe { ty: TInfer, errors: [] } mArg
        in case A.index args (from + i) of
          Just expr | Just slot <- spreadSlot arguments expr -> case slot of
            TSlot loc label true false _ -> TSlot loc label false false (slotType slot)
            _ -> slot
          Just expr | fixedArgument env expr -> arg.ty
          _ -> if keep then arg.ty else widen arg.ty
      packTuple variable bound from values =
        let keep = variable.modifier == "const" || case bound of
              TArray element -> primitiveConstraint defs element
              TReadonlyArray element -> primitiveConstraint defs element
              _ -> false
            readonly = not (isJust layout) && variable.modifier == "const" && case bound of
              TReadonlyArray _ -> true
              _ -> false
            slots = A.mapWithIndex (elementType from keep) values
        in case normalizeTuple { at: -1, starts: [], readonly } slots of
          TReadonlyArray t -> TArray t
          other -> other
      pack = case A.last params of
        _ | Just plan@{ variable: Just v, prefix, suffix } <- layout, Just bound <- Rest.arrayBound defs v ->
            let tail = A.drop prefix inferTypes
                ty | Rest.hasSuffix plan args = packTuple v bound prefix (A.dropEnd suffix tail)
                   | [_] <- tail, Just arg <- A.last args, isSpread arg = packTuple v bound prefix tail
                   | otherwise = bound
            in Just { from: A.length params, name: v.name, ty }
        Just p | generic && p.rest, Just variable <- mappedOwner defs names p.ty
          , not (A.any isSpread args || A.any (sharedRest variable.name) params) ->
            let from = A.length params - 1
                keep = variable.modifier == "const"
                readonly = keep && case resolve defs variable.constraint of
                  TArray _ -> false
                  _ -> true
                source = syntheticTuple readonly (A.mapWithIndex (elementType from keep) (A.drop from inferTypes))
                inferredMap = inferFrom callDefs names p.ty source initial
            in map (\ty -> { from, name: variable.name, ty }) (Map.lookup variable.name inferredMap.outputs)
        Just p | generic && p.rest, TNamed _ n [] <- p.ty
          , Just variable <- A.find (\v -> v.name == n) names
          , Just bound <- Rest.arrayBound defs variable
          , not (A.any identity (A.zipWith (\pm arg -> not pm.rest && usesOwner n "" pm.ty && not (contextDependent arg)) params args)
              && Map.member n (foldl (\acc (Tuple pm mr) -> case mr of
                Just r | not pm.rest && usesOwner n "" pm.ty -> inferFrom callDefs names pm.ty r.ty acc
                _ -> acc) seed (A.zip params inferTypes)).outputs)
          , not (A.any identity (A.zipWith (\pm arg -> sharedRest n pm && not (contextDependent arg)) params args)) ->
            let from = A.length params - 1
            in Just { from, name: n, ty: packTuple variable bound from (A.drop from inferTypes) }
        _ -> Nothing
      shared i value ev = case A.index params i, A.index args i of
        Just p, Just arg | not p.rest, TNamed _ n [] <- p.ty
          , Just prior <- Map.lookup n ev.outputs ->
            let wider = case prior, value.ty of
                  _, TNull -> union [prior, TNull]
                  _, TUndefined -> union [prior, TUndefined]
                  TLiteral _ a, TLiteral _ b | sameType a b && not (sameType prior value.ty)
                    , Just v <- A.find (\v -> v.name == n) names, inferred v.constraint, v.modifier /= "const" -> a
                  _, _ | ObjectLit _ _ <- arg -> prior
                  _, _ | assignable defs prior value.ty -> value.ty
                  _, _ -> prior
            in ev { outputs = Map.insert n wider ev.outputs }
        _, _ -> ev
      start | Map.isEmpty seed.outputs = seed
            | otherwise =
                let pairs = A.catMaybes (A.mapWithIndex (\i mv -> map (\value -> { i, value }) mv) inferTypes)
                    groups = A.partition (\item -> nullish item.value.ty) pairs
                    step acc item = shared item.i item.value acc
                in foldl step (foldl step seed groups.no) groups.yes
      getBaseResultEv cached = case cached of
        Just ev -> ev
        Nothing -> resultEvidence defs names result expectedResult
      canReusePreEv = case inferredRes.preEvidence of
        Just _ -> A.null fixedLiterals && A.null inferredArgs.lifted && Map.isEmpty seed.outputs && isNothing pack
        Nothing -> false
      evidence = if generic then
          let hasUnannotatedArrow = A.any (case _ of
                Arrow _ _ ps _ _ _ -> A.any (inferred <<< _.ty) ps
                _ -> false) args
              resultHintInputs =
                if isAny expectedResult || inferred expectedResult || not hasUnannotatedArrow then Map.empty
                else getBaseResultEv inferredRes.rawResultEv
              inferenceSource priorOutputs i target value = case target, value, A.index args i of
                TFunction _ inputs _, TFunction ns ps ret, Just (Arrow _ _ written _ _ _) ->
                  let input j param = case A.index written j, A.index inputs j of
                        Just q, Just expected | inferred q.ty
                          , not expected.rest, TNamed _ key [] <- expected.ty
                          , A.any (\t -> t.name == key) names ->
                            let fromResultHint = isNothing q.pattern && not (Map.member key priorOutputs) && case Map.lookup key resultHintInputs of
                                  Just hint -> not (isAny hint || sameType hint TUnknown || inferred hint)
                                    && (sameType param.ty hint || sameType (resolve defs param.ty) (resolve defs hint))
                                  Nothing -> false
                            in if fromResultHint then param else param { ty = TInfer }
                        _, _ -> param
                  in TFunction ns (A.mapWithIndex input ps) ret
                _, _, _ -> value
              add priorOutputs i p acc = case A.index inferTypes i of
                Just (Just r)
                  | p.rest, isNothing (Library.restType p)
                  , Just arg <- A.index args i, not (isSpread arg) -> acc
                  | otherwise ->
                    let target = fromMaybe (optional p.optional p.ty) (Library.restType p)
                    in inferFrom callDefs candidatesForInference target (inferenceSource priorOutputs i target r.ty) acc
                _ -> acc
              anyDepArg = A.any contextDependent args
              gather ps =
                let nPs = A.length ps
                    indexed = if anyDepArg then A.mapWithIndex (\i p -> { i, p }) ps else []
                    isDep item = case A.index args item.i of
                      Just arg -> contextDependent arg
                      Nothing -> false
                    split = if anyDepArg then A.partition isDep indexed else { yes: [], no: [] }
                    foldDirect i acc
                      | i >= nPs = acc
                      | otherwise = case A.index ps i of
                          Just p -> foldDirect (i + 1) (add Map.empty i p acc)
                          Nothing -> acc
                    noEv = if canReusePreEv then fromMaybe start inferredRes.preEvidence
                           else if not anyDepArg then foldDirect 0 start
                           else foldl (\acc item -> add Map.empty item.i item.p acc) start split.no
                    rawEv = if not anyDepArg then noEv
                            else foldl (\acc item -> add noEv.outputs item.i item.p acc) noEv split.yes
                    subRound ev =
                      if Map.isEmpty ev.outputs || Map.size ev.outputs >= A.length names then ev
                      else
                        let missing = A.filter (\p -> not (Map.member p.name ev.outputs) && not (Map.member p.name ev.inputs)) names
                            isDirectUnion t = case resolve callDefs t of
                              TUnion _ -> true
                              TArray inner -> case resolve callDefs inner of
                                TUnion _ -> true
                                _ -> false
                              TReadonlyArray inner -> case resolve callDefs inner of
                                TUnion _ -> true
                                _ -> false
                              _ -> false
                            stepSub i acc
                              | i >= nPs = acc
                              | otherwise = case A.index ps i, A.index inferTypes i of
                                  Just p, Just (Just r) | not (p.rest && isNothing (Library.restType p)) ->
                                    let rawT = fromMaybe (optional p.optional p.ty) (Library.restType p)
                                        next = if (nPs >= 2 || isDirectUnion rawT) && A.any (\v -> usesOwner v.name "" rawT) missing
                                               then inferFrom callDefs missing (substitute ev.outputs rawT) (inferenceSource noEv.outputs i rawT r.ty) acc
                                               else acc
                                    in stepSub (i + 1) next
                                  _, _ -> stepSub (i + 1) acc
                        in if A.null missing then ev else stepSub 0 ev
                    containsUnknown d t
                      | d >= 8 = false
                      | otherwise = case t of
                          TUnknown -> true
                          TArray el -> containsUnknown (d + 1) el
                          TReadonlyArray el -> containsUnknown (d + 1) el
                          TTuple _ xs -> A.any (containsUnknown (d + 1) <<< slotType) xs
                          TUnion xs -> A.any (containsUnknown (d + 1)) xs
                          TIntersection xs -> A.any (containsUnknown (d + 1)) xs
                          _ -> false
                    cleaned =
                      let ev1 = subRound rawEv
                      in if A.null split.yes || not (Map.any (containsUnknown 0) ev1.outputs) then ev1
                         else
                           let hasCallableInput k d t
                                 | d >= 4 = false
                                 | otherwise = case resolve callDefs t of
                                     TFunction _ fps _ -> A.any (\fp -> usesOwner k "" fp.ty) fps
                                     TObject fs -> A.any (\f -> isCall f && hasCallableInput k (d + 1) f.ty) fs
                                     TUnion ts -> A.any (hasCallableInput k (d + 1)) ts
                                     TIntersection ts -> A.any (hasCallableInput k (d + 1)) ts
                                     _ -> false
                               depInputParam k = A.any (\item ->
                                 let pty = fromMaybe item.p.ty (Library.restType item.p)
                                 in hasCallableInput k 0 pty) split.yes
                               nonEchoEv = foldl (\acc item ->
                                 let pty = fromMaybe item.p.ty (Library.restType item.p)
                                     isEchoSlot = A.any (\v -> hasCallableInput v.name 0 pty) names
                                 in if isEchoSlot then acc else add noEv.outputs item.i item.p acc) noEv split.yes
                               callbackMentionsUnknown = A.any (\item -> case A.index args item.i of
                                 Just (Arrow _ _ ps' ret _ _) -> A.any (containsUnknown 0 <<< _.ty) ps' || containsUnknown 0 ret
                                 _ -> false) split.yes
                               dropEcho k v = not (containsUnknown 0 v && not (Map.member k nonEchoEv.outputs) && depInputParam k && not callbackMentionsUnknown)
                           in ev1 { outputs = Map.filterWithKey dropEcho ev1.outputs }
                in cleaned
          in case pack of
            Just item ->
              let fixed = gather (A.take item.from params)
              in fixed { outputs = Map.insert item.name item.ty fixed.outputs }
            Nothing ->
              let gathered = gather (inferenceParams params (A.length args))
              in if Map.isEmpty seed.outputs then commonArguments env result params args inferTypes names gathered else gathered
        else initial
      candPair
        | not generic = { cands: instantiate names (map _.ty explicit), resEv: inferredRes.rawResultEv }
        | otherwise =
            let preferredTypes = preferred defs names evidence
                contextual p = case Map.lookup p.name evidence.inputs, Map.lookup p.name preferredTypes of
                  Just bound, Just chosen | not (sameType bound chosen), not (assignable defs bound chosen) ->
                    let depends arg param = contextDependent arg && usesOwner p.name "" param.ty
                    in A.any identity (A.zipWith depends args (inferenceParams params (A.length args)))
                  _, _ -> false
                suppliedPair
                  | not (isAny expectedResult || inferred expectedResult), open <- A.filter contextual names, not (A.null open)
                  , not (assignable defs (substitute preferredTypes result) expectedResult) =
                      let hints = getBaseResultEv inferredRes.rawResultEv
                          restore table p = case Map.lookup p.name evidence.inputs, Map.lookup p.name hints of
                            Just input, Just hint | sameType input hint -> Map.insert p.name input table
                            _, _ -> table
                      in { map: foldl restore preferredTypes open, resEv: Just hints }
                  | otherwise = { map: preferredTypes, resEv: inferredRes.rawResultEv }
                supplied = suppliedPair.map
                hasUnknownVal = Map.any (\v -> case v of
                  TUnknown -> true
                  _ -> false) supplied
                hasAlternatives = case evidence.alternatives of
                  Nil -> false
                  _ -> true
                refinedPair
                  | isAny expectedResult || inferred expectedResult || (not hasUnknownVal && not hasAlternatives) =
                      { map: supplied, resEv: suppliedPair.resEv }
                  | otherwise =
                      let hints = getBaseResultEv suppliedPair.resEv
                          covers name ty = all (\c -> c.name /= name || assignable defs c.ty ty) evidence.alternatives
                          fitsBound name ty = case A.find (\p -> p.name == name) names of
                            Just p | not (inferred p.constraint) -> assignable defs ty (substitute supplied p.constraint)
                            _ -> true
                          replaceUnknown name val = case val, Map.lookup name hints of
                            TUnknown, Just hint | not (Map.member name evidence.outputs) && not (isAny hint) && not (sameType hint TUnknown) && not (inferred hint) -> hint
                            _, Just hint
                              | not (isAny hint) && not (sameType hint TUnknown) && not (inferred hint)
                              , not (covers name val) && assignable defs val hint && covers name hint && fitsBound name hint -> hint
                            _, _ -> val
                      in { map: if Map.isEmpty hints then supplied else Map.mapMaybeWithKey (\k v -> Just (replaceUnknown k v)) supplied
                         , resEv: Just hints
                         }
                refinedFromResult = refinedPair.map
                stronger
                  | inferred expectedResult || Map.size refinedFromResult == A.length names = refinedFromResult
                  | isAny expectedResult = case result of
                      TNamed _ n [] | Just param <- A.find (\p -> p.name == n) names
                        , inferred param.defaultType
                        , not (Map.member n refinedFromResult)
                        , not (Map.member n evidence.outputs)
                        , not (Map.member n evidence.inputs) ->
                          Map.insert n TAny refinedFromResult
                      _ -> refinedFromResult
                  | otherwise = case result of
                      TNamed _ n [] | Just param <- A.find (\p -> p.name == n) names ->
                        if Map.member n refinedFromResult then refinedFromResult
                        else
                          let chosen =
                                if inferred param.constraint then expectedResult
                                else
                                  let bound = substitute refinedFromResult param.constraint
                                  in if assignable defs expectedResult bound then expectedResult
                                     else case resolve defs expectedResult of
                                       TUnion arms ->
                                         let matching = A.filter (\a -> assignable defs a bound) arms
                                         in if A.null matching then expectedResult else union matching
                                       _ -> expectedResult
                          in Map.insert n chosen refinedFromResult
                      _ ->
                        let extraEv = if Map.isEmpty refinedFromResult
                                      then getBaseResultEv refinedPair.resEv
                                      else resultEvidence defs names (substitute refinedFromResult result) expectedResult
                        in Map.union refinedFromResult extraEv
                owner (Cons t Nil) = t
                owner bounds = TIntersection (A.reverse (A.fromFoldable bounds))
                withKeyOwners = if Map.isEmpty evidence.keyOwners then stronger
                                else Map.union stronger (map owner evidence.keyOwners)
            in { cands: if Map.isEmpty evidence.partialOutputs then withKeyOwners
                        else Map.union withKeyOwners evidence.partialOutputs
               , resEv: refinedPair.resEv
               }
      candidates = candPair.cands
      exposed key seen ty = case ty of
        TNamed _ n [] | n == key -> true
        TPredicate _ _ _ _ target -> exposed key seen target
        TUnion ts -> A.any (exposed key seen) ts
        TIntersection ts -> A.any (exposed key seen) ts
        TConditional _ _ _ yes no
          | Just _ <- literalBase expectedResult -> exposed key seen yes || exposed key seen no
          | TEnumMember _ _ _ _ <- resolve defs expectedResult -> exposed key seen yes || exposed key seen no
        TNamed _ "NonNullable" [arg] | isBuiltinDef defs "NonNullable" ->
          exposed key seen arg.ty
        TNamed _ n args' | not (A.null args'), not (A.elem n seen)
          , Just (AliasBody ps body _ _ _) <- lookupDef n defs ->
            exposed key (A.cons n seen) (substitute (instantiate ps (map _.ty args')) body)
        _ -> false
      freshUnionBranch = case _ of
        Conditional _ _ a b -> freshUnionBranch a || freshUnionBranch b
        Binary _ _ op a b | op == "??" || op == "||" -> freshUnionBranch a || freshUnionBranch b
        Literal _ _ _ -> true
        _ -> false
      suppliesFreshUnion name =
        let slots' = inferenceParams params (A.length args)
        in A.any (\(Tuple p arg) -> case fromMaybe p.ty (Library.restType p) of
          TNamed _ n [] | n == name -> case arg of
            Conditional _ _ _ _ -> not (fixedArgument env arg) && freshUnionBranch arg
            Binary _ _ op _ _ | op == "??" || op == "||" -> not (fixedArgument env arg) && freshUnionBranch arg
            _ -> false
          _ -> false) (A.zip slots' args)
      widenCandidate resEv name t = case t of
        TLiteral _ base | shouldWiden name, not (isAny expectedResult || inferred expectedResult)
          , Just target <- Map.lookup name resEv
          , assignable defs t target -> assignable defs base target
        TLiteral _ _ -> shouldWiden name
        TEnumMember _ _ _ _ -> shouldWiden name
        TUnion ts | shouldWiden name
          , A.all (\u -> case u of
              TLiteral _ _ -> true
              TEnumMember _ _ _ _ -> true
              _ -> false) ts
          , suppliesFreshUnion name ->
            if not (isAny expectedResult || inferred expectedResult)
            then case Map.lookup name resEv of
              Just target | assignable defs t target -> assignable defs (union (map widen ts)) target
              _ -> true
            else true
        _ -> false
      shouldWiden name = case result of
        TNamed (-2) "IteratorObject" _ -> false
        _ -> not (exposed name [] result)
      defaultCandidate table p
        | inferred p.defaultType || Map.member p.name table = table
        | not (A.any (\param -> usesOwner p.name "" param.constraint) names) = table
        | otherwise = Map.insert p.name (callResult defs (substitute table p.defaultType)) table
      hasWidenableCand = generic && not (isAny expectedResult || inferred expectedResult)
        && A.any (\p -> p.modifier /= "const" && case Map.lookup p.name candidates of
          Just (TLiteral _ _) -> true
          Just (TUnion _) -> true
          _ -> false) names
      widenResultEv = if hasWidenableCand then getBaseResultEv candPair.resEv else Map.empty
      provisional = if generic && Map.size candidates < A.length names then foldl defaultCandidate candidates names else candidates
      choose table p =
        let bound = if inferred p.constraint then TInfer
                    else
                      let shadowedOuter = case lookupDef p.name defs of
                            Just (Parameter _) -> case Map.lookup p.name provisional of
                              Just cand -> mayReferTo (_ == p.name) cand
                              Nothing -> false
                            _ -> false
                          scope = if shadowedOuter then Map.delete p.name (Map.union table provisional)
                                  else Map.union table provisional
                      in callResult defs (substitute scope p.constraint)
            inferredType = case Map.lookup p.name candidates of
              Just t | generic && p.modifier /= "const"
                && (inferred bound || not (primitiveConstraint defs bound))
                , not (A.elem p.name fixedLiterals), widenCandidate widenResultEv p.name t ->
                  widenApproved defs evidence p.name t
              Just t -> t
              Nothing | not (inferred p.defaultType) -> substitute table p.defaultType
              Nothing | not (inferred bound) -> bound
              _ -> TUnknown
            actual
              | generic && not (inferred bound)
                && not (sameTypeRef inferredType bound || isAny bound || sameType bound TUnknown || isAny inferredType || sameType inferredType TNever)
                && not (assignable callDefs inferredType bound) = bound
              | otherwise = inferredType
        in Map.insert p.name actual table
      substitution = if generic || wrong then foldl choose Map.empty names else candidates
      substParams ps = if Map.isEmpty substitution then ps else map (\q -> q { ty = substitute substitution q.ty }) ps
      instantiatedRaw _ = substParams (runtimeParameters raw)
      applied = case A.last raw of
        _ | Just _ <- layout -> substParams params
        Just p | p.rest, Just _ <- mappedOwner defs names p.ty ->
          callParameters defs (A.snoc (A.dropEnd 1 (instantiatedRaw unit)) (p { ty = substitute substitution p.ty }))
        Just p | Just item <- pack, A.any isSpread args
          , Just variable <- A.find (\v -> v.name == item.name) names
          , Just bound <- Rest.arrayBound defs variable ->
            callParameters defs (A.snoc (A.dropEnd 1 (instantiatedRaw unit)) (p { ty = substitute substitution bound }))
        Just p | generic && p.rest, TNamed _ _ args' <- p.ty
          , actual <- substitute substitution p.ty
          , not (A.null args') || (case resolve defs actual, pack of
              TTuple _ _, _ -> true
              TArray _, _ -> true
              TReadonlyArray _, _ -> true
              TUnion _, _ -> true
              _, Just _ -> true
              _, _ -> false) ->
          callParameters defs (A.snoc (A.dropEnd 1 (instantiatedRaw unit)) (p { ty = actual }))
        Just p | not (A.null explicit) && not wrong && p.rest ->
          callParameters defs (instantiatedRaw unit)
        _ -> substParams params
      arity
        | wrong || isJust layout = earlyArity
        | otherwise = arityErrors defs at applied args
      receiverErrors = case receiver of
        Just t | A.null typeArgs && A.null arity ->
          let expected = substitute substitution t
          in if sameTypeRef self expected then []
             else case resolve defs expected of
               TVoid -> []
               _ | assignable defs self expected -> []
               TObject _ | [d] <- mismatch defs Argument at self expected
                 , A.elem d.code [2739, 2740, 2741] -> [d]
               _ -> [diagnostic at 2684 ("The 'this' context of type '" <> describeType self <>
                      "' is not assignable to method's 'this' of type '" <> describeType expected <> "'.")]
        _ -> []
  in if trialMode && (skipResult arity || skipResult receiverErrors) then
       { ty: TNever, errors: typeIssues <> typeArgs <> arity <> receiverErrors }
     else
       applyCallCheckArgs defs callDefs typeIssues useSubtype trialMode skipResult evaluate names params applied result arguments wrong layout typeArgs arity receiverErrors candidates substitution inferTypes inferCtxs inferredArgs

applyCallCheckArgs
  :: Definitions -> Definitions -> Array Diagnostic -> Boolean -> Boolean -> (Array Diagnostic -> Boolean)
  -> (Type -> Expr -> Typed) -> Array TypeParam -> Array Param -> Array Param -> Type -> CallArguments
  -> Boolean -> Maybe Rest.Layout -> Array Diagnostic -> Array Diagnostic -> Array Diagnostic
  -> Substitution -> Substitution -> Array (Maybe Typed) -> Array (Maybe Type)
  -> { types :: Array (Maybe Typed), lifted :: Array TypeParam, result :: Type } -> Typed
applyCallCheckArgs defs callDefs typeIssues useSubtype trialMode skipResult evaluate names params applied result arguments@{ args } wrong layout typeArgs arity receiverErrors candidates substitution inferTypes inferCtxs inferredArgs =
  let predicate = case A.head params, A.head args of
        Just p, Just arg | Library.isPredicate p -> Just (evaluate p.ty arg)
        _, _ -> Nothing
      subOrAssignMismatch d use pos src dst =
        if not useSubtype then mismatch d use pos src dst
        else if subtype d src dst then []
        else [{ at: pos, site: -99, code: 2345, message: "" }]
      tagSub errs = if useSubtype then map (\d -> d { site = -99 }) errs else errs
      checkArg i arg | not (A.null receiverErrors) = case arg of
        Arrow _ _ _ _ _ _ -> (evaluate (expectedAt Map.empty applied i) arg).errors
        _ -> (evaluate TInfer arg).errors
      checkArg i _ | i == 0, Just callback <- predicate = callback.errors
      checkArg i arg =
        let target = case arg of
              Arrow _ _ _ _ _ _ | wrong || not (A.null typeArgs)
                , TFunction ns ps _ <- resolve defs (expectedAt Map.empty applied i) ->
                  TFunction ns ps TUnknown
              Arrow _ _ _ _ _ _ -> expectedAt Map.empty applied i
              _ | A.null arity && A.null typeArgs -> expectedAt Map.empty applied i
              _ -> TInfer
            directSpread = case arg, A.index applied i of
              Spread _ operand, Just p | p.rest && A.null arity && A.null typeArgs
                , Nothing <- Library.restType p, isNothing (spreadSlot arguments arg) -> Just operand
              _, _ -> Nothing
        in case directSpread of
          Just operand -> (evaluate target operand).errors
          Nothing -> case A.index inferTypes i >>= identity of
            Nothing -> case arg of
              Arrow _ _ ps TInfer spec [Return pos _]
                | spec.concise && A.null ps
                , TFunction [] expectedPs expected <- resolve defs target
                , A.null expectedPs && not (inferred expected) && not (isAny expected)
                , not (sameType expected TVoid || sameType expected TUnknown) ->
                  let withTarget = evaluate target arg
                  in if A.null withTarget.errors then []
                     else
                       let r = evaluate (TFunction [] [] TInfer) arg
                       in case r.ty of
                         TFunction [] [] actual | A.null r.errors && not (assignable defs actual expected) ->
                           mismatch defs Assignment pos actual expected
                         _ -> withTarget.errors
              _ -> (evaluate target arg).errors
            Just r ->
              let reusedCtx = A.null r.errors && not (inferred target) && not (hasOpenInferTy target) && case A.index inferCtxs i of
                    Just (Just evalCtx) -> sameTypeRef evalCtx target
                    _ -> false
              in if reusedCtx then [] else case arg of
                ObjectLit _ _ | not (A.null r.errors && (inferred target || isAny target || sameType target TUnknown || sameOrNullishRef r.ty target)) -> (evaluate target arg).errors
                Arrow _ _ _ _ _ _ | A.any implicitParameter r.errors
                  , (case resolve defs target of
                      TUnion ts -> A.any (\u -> case singleSignature (resolve defs u) of
                        TFunction _ _ _ -> true
                        _ -> false) ts
                      other -> case singleSignature other of
                        TFunction _ _ _ -> true
                        _ -> false) -> (evaluate target arg).errors
                ArrayLit _ _ | A.any implicitParameter r.errors -> (evaluate target arg).errors
                ArrayLit _ _ | TIntersection parts <- target, Just p <- A.index params i
                  , mappedIntersection defs names p.ty, Just context <- tupleIntersection defs parts ->
                  (evaluate context arg).errors
                ArrayLit _ _ | TTuple _ _ <- resolve defs target -> (evaluate target arg).errors
                ArrayLit _ _ | (not (Map.isEmpty candidates) || sameType target (expectedAt Map.empty params i) || case resolve defs target of
                    TArray _ -> true
                    TReadonlyArray _ -> true
                    _ -> false)
                  , not ((if useSubtype then subtype else assignable) defs r.ty target) ->
                  tagSub (evaluate target arg).errors
                Arrow _ _ ps _ _ _ | A.any (inferred <<< _.ty) ps
                  , TFunction [] inputs _ <- r.ty
                  , TFunction [] _ expected <- resolve defs target
                  , not (A.null inputs)
                  , not ((if useSubtype then subtype else assignable) defs (TFunction [] inputs expected) target) ->
                    tagSub (evaluate target arg).errors
                Arrow _ _ ps TInfer spec [Return pos body]
                  | spec.concise && A.null r.errors && A.all (inferred <<< _.ty) ps
                  , TFunction [] inputs actual <- r.ty, TFunction [] _ expected <- resolve defs target
                  , not ((if useSubtype then subtype else assignable) defs r.ty target)
                  , A.null inputs || (if useSubtype then subtype else assignable) defs (TFunction [] inputs expected) target ->
                      case body of
                        ObjectLit _ _ | not (A.null ps)
                          , bodyIssues <- (evaluate target arg).errors
                          , A.any (\d -> d.code == 2322) bodyIssues -> tagSub bodyIssues
                        _ -> subOrAssignMismatch defs Assignment pos actual expected
                _ | trivialArgMatch r.ty target -> r.errors
                _ -> r.errors <> subOrAssignMismatch callDefs Argument (first arg) r.ty target
      issues = checkArgsWithTrial useSubtype trialMode skipResult params result args checkArg
      errors = case layout of
        Just plan -> map (Rest.locate plan substitution args) issues
        Nothing -> issues
      allErrors = typeIssues <> typeArgs <> arity <> receiverErrors <> errors
      output =
        if skipResult allErrors then TNever
        else case callResult defs (predicateResult defs params predicate (substitute substitution inferredArgs.result)) of
          TFunction [] ps ret | not (A.null inferredArgs.lifted) -> TFunction inferredArgs.lifted (liftedParameters ps) ret
          t -> t
  in { ty: output, errors: allErrors }
