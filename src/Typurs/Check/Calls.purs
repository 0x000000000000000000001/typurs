module Typurs.Check.Calls (call, callWith, invoke, expandRest, sharedSignatures) where

import Prelude
import Data.Array as A
import Data.Foldable (all, foldl)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Traversable (traverse)
import Typurs.Check.Async as Async
import Typurs.Check.Generators as Generators
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.Check.Interpolation as Interpolation
import Typurs.Check.Relation (Use(..), assignable, fieldsOf, intersect, mismatch)
import Typurs.Check.Scope (Context, Typed, fixedArgument)
import Typurs.Check.Structural (inferSignature)
import Typurs.Check.UnionSignatures as UnionSignatures
import Typurs.Check.Validation (argumentErrors, typeErrors)
import Typurs.Check.Spread (isSpread, iterableType)
import Typurs.Check.Types
import Typurs.Syntax (syntheticTuple, FieldKind(..), TypeArg, TypeParam, Diagnostic, Expr(..), Param, Type(..), Stmt(..))

-- Callback parameters reverse the direction of inference. Keep their
-- upper bounds separate until all ordinary arguments and returns have
-- contributed, so argument order cannot change which evidence wins.
type Candidates =
  { inputs :: Substitution
  , outputs :: Substitution
  , alternatives :: List { name :: String, ty :: Type }
  }

initial :: Candidates
initial = { inputs: Map.empty, outputs: Map.empty, alternatives: Nil }

combine :: Definitions -> Candidates -> Substitution
combine defs table = Map.unionWith choose table.outputs table.inputs
  where
  choose value input = if not (inferred value) && assignable defs value input then value else input

-- A contravariant bound wins if the covariant choice would invalidate
-- a second candidate, including candidates for a dependent parameter
-- (U extends T). Check these only when both directions contributed.
preferred :: Definitions -> Array TypeParam -> Candidates -> Substitution
preferred defs names table
  | Map.isEmpty table.inputs = table.outputs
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
  choose acc p = case Map.lookup p.name table.inputs, Map.lookup p.name table.outputs of
    Just upper, Just value | not (check p.name value) -> Map.insert p.name upper acc
    _, _ -> acc

-- A type contributed by a callback parameter is an upper bound. Widening
-- a literal beyond that bound would invalidate the very callback that
-- supplied it.
widenFor :: Definitions -> Candidates -> String -> Type -> Type
widenFor defs evidence name t@(TLiteral _ base) = case Map.lookup name evidence.inputs of
  Just input | not (assignable defs base input) -> t
  _ -> base
widenFor _ _ _ t = widen t

primitiveConstraint :: Type -> Boolean
primitiveConstraint = case _ of
  TString -> true
  TNumber -> true
  TBoolean -> true
  TSymbol -> true
  TLiteral _ _ -> true
  TUnion ts -> A.all primitiveConstraint ts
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
  let pieces = map alternative types
      absent = A.concatMap _.absent pieces
  in case A.uncons (A.concatMap _.parts pieces) of
    Nothing -> Just (union absent)
    Just {head, tail} -> map (\base -> union (A.cons base absent)) (foldl merge (Just head) tail)
  where
  nullish TNull = true
  nullish TUndefined = true
  nullish _ = false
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
  merge Nothing _ = Nothing
  merge (Just x) y
    | sameType x y = Just x
    | Just a <- literalBase x, Just b <- literalBase y, sameType a b = Just (union [x,y])
    | assignable defs y x = Just x
    | assignable defs x y = Just y
    | otherwise = Nothing

inferFrom :: Definitions -> Array TypeParam -> Type -> Type -> Candidates -> Candidates
inferFrom defs names = inferAt defs names Nothing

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
    _ -> false

-- An array literal passed to a homomorphic map supplies one inference
-- site per position. Expand a declared map before resolving its still
-- unknown owner, and leave key remapping to ordinary inference.
mappedOwner :: Definitions -> Array TypeParam -> Type -> Maybe TypeParam
mappedOwner defs names input =
  let template = case input of
        TNamed _ n args | Just (AliasBody ps body@(TMapped _) _ _ _) <- Map.lookup n defs ->
          substitute (instantiate ps (map _.ty args)) body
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

-- Reverse inference for { [K in keyof T]: Wrapper<T[K]> } runs the
-- ordinary inference algorithm on Wrapper<T[K]> for each source member.
-- Only this projection contributes to that member's candidate. Unrelated
-- type variables and other occurrences of T are checked at applicability.
inferAt :: Definitions -> Array TypeParam -> Maybe String -> Type -> Type -> Candidates -> Candidates
inferAt defs names projection = go false 0 []
  where
  capture contra name actual table =
    if contra then
      let narrower old = assignable defs actual old && not (assignable defs old actual)
      in case Map.lookup name table.inputs of
        _ | inferred actual -> table
        Just old | not (narrower old) -> table
        _ -> table { inputs = Map.insert name actual table.inputs }
    else case Map.lookup name table.outputs of
      Nothing -> table { outputs = Map.insert name actual table.outputs }
      Just old | Just base <- literalBase old
        , Just p <- A.find (\v -> v.name == name) names
        , p.modifier == "const" || (not (inferred p.constraint) && primitiveConstraint (resolve defs p.constraint))
        , Just combined <- collectLiterals base old actual ->
          table { outputs = Map.insert name combined table.outputs }
      _ -> table { alternatives = Cons {name, ty: actual} table.alternatives }

  -- A constrained type parameter can receive evidence from several
  -- properties or arguments. Keep distinct literals of one primitive
  -- family together. A wider candidate subsumes them all.
  collectLiterals base old actual = case literalBase actual of
    Just kind | sameType base kind -> case union [old, actual] of
      TUnion _ | TBoolean <- base -> Just TBoolean
      combined -> Just combined
    _ | primitiveConstraint actual && sameType base actual -> Just actual
    _ -> Nothing

  inferKeys n obj table =
    let keys = keyType (resolve defs) obj
        allKeys = case Map.lookup n table.outputs of
          Nothing -> keys
          Just prev -> union [prev, keys]
    in table { outputs = Map.insert n allKeys table.outputs }

  go contra depth active pattern actual table
    | depth > 64 = table
    | otherwise = case pattern, actual of
        -- A parameter behind the intrinsic still participates in
        -- contextual checking after the other candidates are collected.
        TNamed _ "NoInfer" [_], _ | Library.isLibrary pattern || not (Map.member "NoInfer" defs) -> table
        TNamed _ name [], _ | Nothing <- projection, A.any (\param -> param.name == name) names ->
          capture contra name actual table
        TIndexed _ (TNamed _ base []) (TNamed _ key []), _
          | Just k <- projection, key == k, A.any (\param -> param.name == base) names ->
              capture contra base actual table
        -- An impossible branch supplies no evidence. Check the key
        -- condition on the fully instantiated map at applicability.
        TConditional _ _ _ yes TNever, _ | Just _ <- projection ->
          go contra (depth + 1) active yes actual table
        TConditional _ _ _ TNever no, _ | Just _ <- projection ->
          go contra (depth + 1) active no actual table
        -- Every constituent constrains the same argument. In particular
        -- a free type parameter can capture fields beyond a fixed shape.
        TIntersection parts, _ ->
          foldl (\m part -> go contra (depth + 1) active part actual m) table parts
        -- Reverse an identity map using the whole source. For a map over
        -- a key parameter, collect keys from every argument independently
        -- and combine them before contextual checking.
        TNamed _ "Pick" [_, key], _ | not contra, Nothing <- projection
          , not (Map.member "Pick" defs), TNamed _ n [] <- key.ty, A.any (\p -> p.name == n) names
          , obj@(TObject _) <- resolve defs actual -> inferKeys n obj table
        -- Identity aliases can expose a naked inference variable.
        -- Its name belongs to the signature, not the caller's scope.
        TNamed _ alias args, _ | not (A.null args), Just (AliasBody ps (TNamed _ n []) _ _ _) <- Map.lookup alias defs
          , Just i <- A.findIndex (\p -> p.name == n) ps, Just arg <- A.index args i ->
            go contra (depth + 1) active arg.ty actual table
        TNamed _ alias args, _ | Nothing <- projection
          , Just (AliasBody params body@(TMapped _) _ _ _) <- Map.lookup alias defs ->
            go contra (depth + 1) active (substitute (instantiate params (map _.ty args)) body) actual table
        TMapped m, _ | Nothing <- projection, inferred m.rename -> case m.keys, m.value of
          TKeyOf owner@(TNamed _ n []), TIndexed _ (TNamed _ base []) (TNamed _ key [])
            | n == base && key == m.name && not contra ->
              go contra (depth + 1) active owner actual table
          TKeyOf owner@(TNamed _ n []), _ | not contra
            , Just param <- A.find (\p -> p.name == n) names ->
              let projectMember ty =
                    let evidence = inferAt defs [param] (Just m.name) m.value ty initial
                    in fromMaybe TUnknown (Map.lookup n (combine defs evidence))
                  -- Labels and optionality belong to the tuple, not
                  -- to the mapped value at that position.
                  projectSlot (TSlot at label opt spread ty) =
                    let value = case ty of
                          TArray t | spread -> TArray (projectMember t)
                          TReadonlyArray t | spread -> TReadonlyArray (projectMember t)
                          _ -> projectMember ty
                    in TSlot at label opt spread value
                  projectSlot t = projectMember t
                  member f = f { ty = projectMember f.ty }
                  captureOwner t = go contra (depth + 1) active owner t table
                  collect acc f = go contra (depth + 1) active m.value f.ty acc
              in case resolve defs actual of
                TObject fields ->
                  let inferredOwner = captureOwner (TObject (map member fields))
                  in if A.length names > 1 && usesOwner n m.name m.value
                       then foldl collect inferredOwner fields
                       else inferredOwner
                TTuple info ts -> captureOwner (TTuple info (map projectSlot ts))
                TArray t -> captureOwner (TArray (projectMember t))
                TReadonlyArray t -> captureOwner (TReadonlyArray (projectMember t))
                _ -> structural contra (depth + 1) active pattern actual table
          TNamed _ n [], _ | not contra && A.any (\p -> p.name == n) names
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
        TUnion parts, _ | [candidate] <- A.filter (not <<< nullish) parts ->
          let evidence = case actual of
                TUnion ts -> without parts ts
                TNamed _ _ _ -> case resolve defs actual of
                  TUnion ts -> without parts ts
                  _ -> actual
                _ -> actual
          in go contra (depth + 1) active candidate evidence table
        -- Array and string values implement Iterable through a symbol
        -- method, which isn't an ordinary property of their source types.
        TNamed pos "Iterable" [x], _
          | pos == -2 || not (Map.member "Iterable" defs)
          , Just item <- Generators.sourceElement defs actual ->
            go contra (depth + 1) active x.ty item table
        -- Iterator helpers infer from the yield type of either
        -- protocol, not from the return or resumption type.
        TUnion [TNamed (-2) "Iterator" xs, TNamed (-2) "Iterable" ys], _
          | Just x <- A.head xs, Just y <- A.head ys, sameType x.ty y.ty
          , Just item <- Generators.sourceElement defs actual ->
            go contra (depth + 1) active x.ty item table
        -- A promise input accepts the value itself or a thenable. Infer
        -- its inner argument when a promise is supplied.
        TUnion [p, TNamed _ "PromiseLike" [u]], _ | render p == render u.ty ->
          let candidate = case resolve defs actual of
                TNamed _ kind [a] | Async.recognized kind -> a.ty
                _ -> actual
          in go contra (depth + 1) active p candidate table
        -- A structured alternative supplies stronger evidence than a
        -- naked variable. For a union of values and containers, infer
        -- from the containers first, then check every original arm
        -- against the resulting parameter at applicability.
        TUnion parts, _ | not contra, Nothing <- projection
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
              [] -> direct unit
              [arm] | container arm -> case A.partition (shapeMatches arm) unmatched of
                { yes: [] } -> direct unit
                { yes: matched, no: other } ->
                  let evidence = foldl (\acc t -> step arm t acc) table matched
                  in case free of
                    TNamed _ n [] | not (A.null other), not (Map.member n table.outputs)
                      , Just nested <- Map.lookup n evidence.outputs
                      , Just common <- commonType defs (A.cons nested other) ->
                        evidence { outputs = Map.insert n common evidence.outputs }
                    _ -> evidence
              _ -> structural contra (depth + 1) active pattern actual table
        -- For a call signature the positions of its type arguments
        -- determine variance, even when the aliases have the same name.
        TNamed _ x ps, TNamed _ y _ | x == y && not (A.null ps)
          , Just (AliasBody _ body _ _ _) <- Map.lookup x defs
          , structuralAlias body ->
            let pair = { pattern: x, actual: y }
            in if A.elem pair active then table
               else structural contra (depth + 1) (A.cons pair active) pattern actual table
        -- Matching constructors expose their type arguments directly.
        -- Expanding both definitions here can generate an unbounded series
        -- of larger structures in a type like Tree<Tree<T>>.
        TNamed _ x ps, TNamed _ y ts | x == y && A.length ps == A.length ts ->
          foldl (\m f -> f m) table (A.zipWith (\p t -> go contra (depth + 1) active p.ty t.ty) ps ts)
        TNamed _ x _, TNamed _ y _ ->
          let pair = { pattern: x, actual: y }
          in if A.elem pair active then table
             else structural contra (depth + 1) (A.cons pair active) pattern actual table
        _, _ -> structural contra (depth + 1) active pattern actual table

  naked (TNamed _ key []) = A.any (\param -> param.name == key) names
  naked _ = false
  -- Object literals and callback alternatives need contextual
  -- signatures before their own fields can be used as evidence.
  container (TNamed _ _ args) = not (A.null args)
  container (TArray _) = true
  container (TReadonlyArray _) = true
  container _ = false
  shapeMatches target source = case target, source of
    TNamed _ x _, TNamed _ y _ | x == y -> true
    _, _ -> case inferencePattern defs target, resolve defs source of
      TArray _, TArray _ -> true
      TArray _, TReadonlyArray _ -> true
      TArray _, TTuple { readonly: false } _ -> true
      TReadonlyArray _, TArray _ -> true
      TReadonlyArray _, TReadonlyArray _ -> true
      TReadonlyArray _, TTuple _ _ -> true
      TObject ps, TObject fields ->
        A.any (\p -> A.any (sameField p) fields) ps &&
        A.all (\p -> p.optional || A.any (sameField p) fields) ps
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
  nullish TNull = true
  nullish TUndefined = true
  nullish _ = false
  without parts ts =
    let matches t = nullish t && A.any (sameType t) parts
    in case A.filter (not <<< matches) ts of
      [] -> union ts
      restTypes -> union restTypes

  structural contra depth active pattern actual table =
    let step = go contra depth active
    in case inferencePattern defs pattern, resolve defs actual of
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
      TTuple _ ps, TTuple _ ts -> foldl (\m f -> f m) table (A.zipWith step ps ts)
      -- Array elements can contribute distinct callback signatures.
      -- Infer each result in source order before checking all elements
      -- against the instantiated parameter.
      TFunction _ _ _, TUnion choices | A.all signature choices ->
        foldl (\m choice -> step pattern choice m) table choices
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
      TObject ps, TObject fields ->
        let -- A dictionary can be inferred from named properties. Use
            -- only keys covered by the index and prefer an explicit
            -- signature over the object's individual members.
            selected key f = case f.kind of
              IndexKey _ k -> indexAccepts key (resolve defs k)
              ComputedKey _ k -> indexAccepts key (resolve defs k)
              _ -> isNamed f && isPublic f && indexAccepts key (TLiteral (show f.name) TString)
            member m p = case A.find (sameField p) fields of
              -- Optional members include undefined. Flattening a union
              -- alias here removes the shared alias identity before
              -- matching the remaining source and target alternatives.
              Just f -> step (optional p.optional p.ty) (optional f.optional f.ty) m
              Nothing -> case p.kind of
                IndexKey _ key -> case A.filter (selected (resolve defs key)) fields of
                  [] -> m
                  matched -> step p.ty (union (map _.ty matched)) m
                _ -> m
        in foldl member table ps
      TPredicate _ _ _ _ p, TPredicate _ _ _ _ a -> step p a table
      -- Inference uses the last visible overload. Applicability still
      -- checks the complete set of signatures against the inferred type.
      TFunction _ _ _, TIntersection types ->
        let signatures ty = case resolve defs ty of
              fn@(TFunction _ _ _) -> [fn]
              TObject fs -> map _.ty (A.filter isCall fs)
              _ -> []
        in case A.last (A.concatMap signatures types) of
          Just fn -> step pattern fn table
          Nothing -> table
      TObject fs, fn@(TFunction _ _ _) -> case A.last (A.filter isCall fs) of
        Just f -> step f.ty fn table
        Nothing -> table
      TFunction _ _ _, TObject fs -> case A.last (A.filter isCall fs) of
        Just f -> step pattern f.ty table
        Nothing -> table
      TFunction ns ps p, TFunction ms qs a ->
        let result = case p of
              TPredicate _ _ _ _ _ -> step p a table
              _ -> step p (returnValue a) table
            -- Locally quantified variables must stay inside the callback.
            -- Other parameters can still contribute independently.
            local = instantiate ms (map (const TUnknown) ms)
            input x y
              | not (A.null ms) && not (sameType y.ty (substitute local y.ty)) = identity
              | otherwise = go (not contra) depth active x.ty y.ty
            -- Explicit receivers contribute inference candidates before
            -- runtime arguments, without shifting their positions.
            withReceiver = case A.head ps, A.head qs of
              Just x, Just y | x.name == "this" && y.name == "this" -> input x y result
              _, _ -> result
        in if A.null ns then
             foldl (\m f -> f m) withReceiver (A.zipWith input (runtimeParameters ps) (runtimeParameters qs))
           else result
      _, _ -> table

-- A rest parameter may use Array<T> or an alias of it. Normalize it
-- before arity checks and before inferring individual arguments.
-- A tuple rest parameter binds one tuple inside the function but
-- supplies positional arguments at calls and contextual assignments.
expandRest :: Definitions -> Array Param -> Array Param
expandRest defs ps = case A.last ps of
  Just p | p.rest ->
    let fixed = A.dropEnd 1 ps
        -- A barrier on the entire rest shape applies at each position.
        expand wrap ty =
          let slot t = p { rest = false, optional = optionalSlot t, ty = wrap (slotType t) }
              array t = A.snoc fixed (p { ty = TArray (wrap t) })
          in case ty of
            TTuple _ ts | not (A.any restSlot ts) -> fixed <> map slot ts
            TArray t -> array t
            TReadonlyArray t -> array t
            _ -> ps
    in case inferencePattern defs p.ty of
      t@(TNamed at "NoInfer" [a]) | Library.isLibrary t || not (Map.member "NoInfer" defs) ->
        expand (\element -> TNamed at "NoInfer" [a { ty = element }]) (resolve defs a.ty)
      ty -> expand identity ty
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
assertedParameters :: Context -> Array Param -> Array Expr -> Array Typed -> Array TypeParam -> Array String
assertedParameters env ps args actual names =
  A.mapMaybe keep names
  where
  direct (TNamed _ n []) | A.any (\param -> param.name == n) names = Just n
  direct _ = Nothing
  -- A singleton already stored in a container is non-widening.
  -- Fresh arrays and object literals widen before this step.
  slot i param = do
    arg <- A.index args i
    value <- A.index actual i
    let ordinary name = { name, fixed: sameType value.ty TNever || fixedArgument env arg }
        item name = { name, fixed: true }
    case fromMaybe param.ty (Library.restType param) of
      TNamed _ n [] -> Just (ordinary n)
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
      t@(TNamed _ _ [_]) -> case inferencePattern env.defs t of
        TArray element -> map item (direct element)
        TReadonlyArray element -> map item (direct element)
        _ -> Nothing
      _ -> Nothing
  slots = A.mapMaybe identity (A.mapWithIndex slot (inferenceParams ps (A.length args)))
  keep p =
    if A.any (\a -> a.name == p.name && a.fixed) slots &&
       not (A.any (\a -> a.name == p.name && not a.fixed) slots)
    then Just p.name else Nothing

-- Direct occurrences of the same type parameter can supply a common
-- supertype in either order. Keep nested and callback evidence intact.
commonArguments :: Context -> Type -> Array Param -> Array Expr -> Array Typed -> Array TypeParam -> Candidates -> Candidates
commonArguments env result ps args actual names evidence
  | A.length actual < 2 = evidence
  | otherwise = evidence { outputs = foldl collect evidence.outputs names }
  where
  slots = inferenceParams ps (A.length actual)
  gather i p = case fromMaybe p.ty (Library.restType p), A.index args i, A.index actual i of
    TNamed _ n [], Just arg, Just value -> Just { name: n, arg, ty: value.ty }
    _, _, _ -> Nothing
  pairs = A.mapMaybe identity (A.mapWithIndex gather slots)
  -- When a parameter is the entire return type, a fresh literal
  -- already covered by an inferred literal union adds no new evidence.
  literals entry = case result, entry.ty of
    TNamed _ n [], TUnion ts | entry.name == n, Just _ <- literalBase entry.ty -> ts
    _, _ -> []
  candidate covered input = case input.ty of
    t@(TLiteral _ _) | not (fixedArgument env input.arg || A.any (sameType t) covered) -> widen t
    t -> t
  nested name param = case fromMaybe param.ty (Library.restType param) of
    TNamed _ _ [] -> false
    ty -> usesOwner name "" ty
  fresh { arg: ObjectLit _ _ } = true
  fresh _ = false
  collect table p
    | inferred p.constraint && p.modifier /= "const"
    , entries <- A.filter (\entry -> entry.name == p.name) pairs
    , A.length entries >= 2 && not (A.any fresh entries)
    , not (A.any (nested p.name) slots)
    , Just ty <- commonType env.defs (map (candidate (A.concatMap literals entries)) entries) = Map.insert p.name ty table
    | otherwise = table

arityErrors :: Definitions -> Int -> Array Param -> Array Expr -> Array Diagnostic
arityErrors _ _ params args | A.length params == A.length args && not (A.any isSpread args) = []
arityErrors defs start params args =
  let hi = A.length params
      n = A.length args
      at = fromMaybe start (map first (A.index args hi))
      failure count = [ diagnostic at 2554 ("Expected " <> count <> " arguments, but got " <> show n <> ".") ]
      invalidSpread = case A.findIndex isSpread args of
        Just i -> case rest params of
          Just _ | i >= hi - 1 -> Nothing
          _ -> A.index args i
        Nothing -> Nothing
  in case invalidSpread, rest params of
    Just arg, _ -> [diagnostic (first arg) 2556 "A spread argument must either have a tuple type or be passed to a rest parameter."]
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

-- In a higher-order call, a generic callback may supply the type
-- parameters of a returned function. Only lift a callback whose inputs
-- infer fresh variables. If another argument has already determined one
-- of those variables, check this callback with the ordinary context.
propagate :: Definitions -> Array TypeParam -> Array Param -> Type -> Array Expr -> Array Typed ->
  { types :: Array Typed, lifted :: Array TypeParam, result :: Type }
propagate defs names params result args types
  | A.any (genericCallback defs) types
  , not (A.any variadicCallback params) =
      let canLift = case resolve defs result of
            TFunction [] _ _ -> true
            _ -> false
          slots = inferenceParams params (A.length types)
          target p = fromMaybe p.ty (Library.restType p)
          -- Contextual arrows can use evidence from earlier callbacks.
          -- They do not fix those callbacks' inputs ahead of time.
          contextual i = case A.index args i of
            Just (Arrow _ _ ps _ _ _) -> A.any (inferred <<< _.ty) ps
            _ -> false
          collect i r table = case A.index slots i of
            Just p | not (contextual i || genericCallback defs r) -> inferFrom defs names (target p) r.ty table
            _ -> table
          fixed = foldl (\m step -> step m) initial (A.mapWithIndex collect types)
          supplied m key = Map.member key m.inputs || Map.member key m.outputs
          occupied m candidate = A.any (\v -> supplied m v.name && supplied candidate v.name) names
          -- Avoid capturing types from the caller or a prior callback.
          reserve taken param =
            let unique i =
                  let key = if i == 0 then param.name else param.name <> show i
                  in if Map.member key defs || A.elem key taken then unique (i + 1) else key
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
            Just actual, Just slot | TFunction vars ps ret <- singleSignature (resolve defs actual.ty), not (A.null vars)
              , pat <- inferencePattern defs (target slot), Just inputs <- contextInputs pat ->
                let prior = map _.name acc.lifted
                    ids = A.drop (A.length prior) (foldl reserve prior vars)
                    table = instantiate vars (map (\key -> TNamed (-1) key []) ids)
                    rename key v = (mapBound (substitute table) v) { name = key }
                    lifted = A.zipWith rename ids vars
                    plain = substitute table (TFunction [] ps ret)
                    scoped = parameters defs (acc.lifted <> lifted)
                    inputsOnly = inferFrom scoped names (TFunction [] inputs TInfer) plain initial
                    candidate = inferFrom scoped names pat plain initial
                    withArg ty = fromMaybe acc.types (A.updateAt i (actual { ty = ty }) acc.types)
                in if canLift && not (Map.isEmpty inputsOnly.inputs && Map.isEmpty inputsOnly.outputs || occupied acc.evidence candidate) then
                     acc { types = withArg plain, lifted = acc.lifted <> lifted
                         , evidence = inferFrom scoped names pat plain acc.evidence }
                   else
                     let -- The callback's own parameters stay local. Infer
                         -- its return from fixed inputs, falling back to
                         -- its constraints if there is no such evidence.
                         context = Map.union (map widen (combine scoped acc.evidence)) (signatureBounds names)
                         parametersAtSite = map (\q -> q { ty = substitute context q.ty }) inputs
                         found = inferSignature vars ps TInfer parametersAtSite TInfer
                         choose scope t =
                           let bound = substitute scope t.constraint
                               value = case Map.lookup t.name found of
                                 Just t' | inferred bound || assignable scoped t' bound -> t'
                                 _ -> if inferred bound then TUnknown else bound
                           in Map.insert t.name value scope
                         projected = TFunction lifted (map (\p -> p { ty = substitute table p.ty }) ps)
                           (substitute (foldl choose Map.empty vars) ret)
                     in acc { types = withArg projected, evidence = inferFrom scoped names pat projected acc.evidence }
            Just actual, Just slot | contextual i ->
              acc { evidence = inferFrom (parameters defs acc.lifted) names (target slot) actual.ty acc.evidence }
            _, _ -> acc
          state = foldl (flip lift) { types, lifted: [], evidence: fixed } (A.range 0 (A.length types - 1))
      in { types: state.types, lifted: state.lifted, result: if A.null state.lifted then result else resolve defs result }
  | otherwise = { types, lifted: [], result }

-- A generic variadic slot must first be inferred as a tuple. It has
-- no positional context for this argument or dependent callbacks.
variadicCallback :: Param -> Boolean
variadicCallback p = case p.ty of
  TFunction [] ps _ -> A.any _.rest ps
  _ -> false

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
    TNamed _ key _ | Just (AliasBody _ body _ _ _) <- Map.lookup key defs -> case body of
      TNamed _ _ _ -> generic (resolve defs r.ty)
      TQuery _ _ _ -> generic (resolve defs r.ty)
      _ -> generic body
    TQuery _ _ _ -> generic (resolve defs r.ty)
    _ -> generic r.ty

-- Infer from ordinary arguments before context-dependent lambdas, even when
-- the callback appears first. Unsolved output variables must remain open
-- while checking the callback body so its return type can be inferred.
inferArguments :: Candidates -> Type -> Type -> Definitions -> (Type -> Expr -> Typed) -> Array TypeParam -> Array Param -> Array Expr -> Array Typed
inferArguments seed expected resultType defs evaluate names params args =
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
      hint ty arg | freshMember arg && narrowElement ty = case (evaluate TInfer arg).ty of
        t@(TLiteral _ _) -> t
        _ -> TInfer
      hint _ _ = TInfer
      -- A non-contextual return can already determine the type of the
      -- producer. Ignore returns inside nested function declarations.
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
      dependent = case _ of
        Arrow _ _ ps ret _ body -> A.any (inferred <<< _.ty) ps ||
          (inferred ret && case A.concatMap returns body of
            [] -> false
            values -> A.all dependent values)
        Conditional _ _ yes no -> dependent yes || dependent no
        ArrayLit _ xs -> A.any dependent xs
        ObjectLit _ fs -> A.any (dependent <<< _.value) fs
        _ -> false
      -- Primitive constraints keep fresh literals narrow while
      -- inferring a union from the elements of a single array argument.
      narrowElement (TNamed _ n []) = case A.find (\p -> p.name == n) names of
        Just p -> p.modifier == "const" || primitiveConstraint (resolve defs p.constraint)
        Nothing -> false
      narrowElement (TUnion ts) = A.any narrowElement ts
      narrowElement _ = false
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
      defer i arg | literal arg, Just p <- A.index slots i, p.rest
        , Just owner <- mappedOwner defs names p.ty, owner.modifier == "const" =
          Just (evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" [])))
      defer i arg = case arg, A.index params i of
        Cast _ (ArrayLit _ _) (TNamed _ "const" []), Just p
          | mutableContext (inferencePattern defs p.ty) ->
              Just (evaluate (TArray TInfer) arg)
        Template _ _, Just p | TNamed _ n [] <- p.ty, Just v <- A.find (\item -> item.name == n) names
          , v.modifier == "const" || Interpolation.stringConstraint defs v.constraint ->
              Just (evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" [])))
        _, Just p | literal arg && constParam p.ty ->
          let candidate = evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" []))
              bound = case p.ty of
                TNamed _ name [] -> fromMaybe TInfer (map _.constraint (A.find (\n -> n.name == name) names))
                _ -> TInfer
          in Just (if assignable defs candidate.ty bound then candidate else evaluate TInfer arg)
        ObjectLit _ _, Just p -> Just (evaluate (hint p.ty arg) arg)
        ArrayLit _ xs, Just p | not p.rest, mappedIntersection defs names p.ty ->
            Just (evaluate (syntheticTuple false (map (const TInfer) xs)) arg)
        ArrayLit _ xs, Just p | not p.rest, Just owner <- mappedOwner defs names p.ty ->
          if owner.modifier == "const" then
            let frozen = evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" []))
            in Just (case resolve defs owner.constraint, frozen.ty of
              TArray _, TTuple info ts -> frozen { ty = TTuple (info { readonly = false }) ts }
              _, _ -> frozen)
          else Just (evaluate (syntheticTuple false (map (const TInfer) xs)) arg)
        ArrayLit _ xs, Just p | not (A.null xs), A.all simple xs, narrowArray (inferencePattern defs p.ty) ->
          let tuple = evaluate TInfer (Cast (first arg) arg (TNamed (-1) "const" []))
          in Just (case tuple.ty of
            TTuple _ elements -> tuple { ty = TArray (union elements) }
            _ -> tuple)
        -- Preserve positions for inference without imposing unsolved
        -- element types on the fresh tuple.
        ArrayLit _ _, Just p | TTuple _ ts <- resolve defs p.ty, not (A.any restSlot ts) ->
          Just (evaluate (syntheticTuple false (map (const TInfer) ts)) arg)
        ArrayLit _ _, Just p | Just (TTuple _ ts) <- Generators.iterableHint defs p.ty
          , not (A.any restSlot ts) ->
          Just (evaluate (TReadonlyArray (syntheticTuple false (map (const TInfer) ts))) arg)
        -- A type parameter may expose its call signature only after
        -- substitution of other arguments, its constraint or its default.
        -- Functions nested in array arguments need the same delayed
        -- contextual typing as a callback supplied directly.
        ArrayLit _ _, Just p | dependent arg, arrayOfCallbacks p.ty -> Nothing
        Arrow _ _ _ _ _ _, _ | dependent arg -> Nothing
        -- A factory receiving contextual callbacks may itself return
        -- a callback. Infer its inputs from the other arguments first.
        Call _ _ _ nested, Just p | A.any dependent nested
          , TFunction [] _ _ <- inferencePattern defs p.ty -> Nothing
        -- A producer can supply early evidence while its return still
        -- needs a tuple or discriminant context.
        Arrow _ _ _ TInfer _ body, _ | A.any fresh body -> Just (callback seed i arg)
        _, _ -> Just (evaluate TInfer arg)
      fresh (Return _ v) = literal v
      fresh _ = false
      callable t = case resolve defs t of
        TFunction _ _ _ -> true
        TObject fs -> A.any isCall fs
        TUnion ts -> A.length (A.filter callable ts) == 1
        _ -> false
      arrayOfCallbacks t = case resolve defs t of
        TArray item -> callable item
        TReadonlyArray item -> callable item
        _ -> false
      early = A.mapWithIndex defer args
      collect p result candidatesSoFar = case result of
        Just r -> inferFrom defs names (fromMaybe p.ty (Library.restType p)) r.ty candidatesSoFar
        Nothing -> candidatesSoFar
      slots = inferenceParams params (A.length args)
      initialEvidence = foldl (\m step -> step m) seed (A.zipWith collect slots early)
      -- The expected result can guide a callback returned by the call.
      -- Use its input types only, and only when ordinary arguments leave
      -- the parameter unsolved. A competing call signature is ambiguous.
      resultHints
        | isAny expected || not (A.any isArrow args) = Map.empty
        | otherwise = combine defs (inferFrom defs names resultType expected initial)
      isArrow (Arrow _ _ _ _ _ _) = true
      isArrow _ = false
      fallback p scope = case Map.lookup p.name resultHints of
        Just t ->
          let bound = substitute scope p.constraint
              viable fn = inferred bound || assignable defs fn bound
              input ty = case shape ty of
                fn@(TFunction ns ps _) | viable fn -> Just (TFunction ns ps TInfer)
                tuple@(TTuple _ _) | viable tuple -> Just tuple
                _ -> Nothing
          in case resolve defs t of
            TUnion choices -> case A.mapMaybe input choices of
              [one] -> Just one
              _ -> Nothing
            _ -> input t
        Nothing -> Nothing
      -- When a factory is expected to return a function, its parameter
      -- types give evidence for the factory's own callbacks. The open
      -- return is not an inference candidate.
      resultInputs = case resultType of
        TFunction [] ps _ | A.any _.rest ps -> Map.empty
        _ -> case resolve defs expected of
          TFunction [] ps _ -> (inferFrom defs names resultType (TFunction [] ps TInfer) initial).inputs
          _ -> Map.empty
      contexts evidence =
        let candidates = Map.union (preferred defs names evidence) resultInputs
            candidate p t = if inferred p.constraint then widenFor defs evidence p.name t else t
            lookup p = case Map.lookup p.name candidates of
              Just t -> candidate p t
              Nothing -> fromMaybe TInfer (fallback p candidates)
            table = instantiate names (map lookup names)
            -- Unsolved inputs default to their constraint or unknown,
            -- while unsolved outputs remain open for return inference.
            bind scope p =
              let ty = case Map.lookup p.name candidates of
                    Just t -> candidate p t
                    Nothing | Just t <- fallback p scope -> t
                    Nothing | not (inferred p.defaultType) -> substitute scope p.defaultType
                    Nothing | not (inferred p.constraint) -> substitute (Map.union scope (map widen candidates)) p.constraint
                    Nothing -> TUnknown
              in Map.insert p.name ty scope
        in { inputs: foldl bind Map.empty names, table }
      shape t = case resolve defs t of
        TObject fs | [f] <- A.filter isCall fs -> f.ty
        TIntersection ts | [fn] <- A.filter callable ts -> shape fn
        other -> other
      contextual full open = case shape full, shape open of
        TObject fs, _ | A.any isCall fs -> full
        TArray t, TArray u | callable t -> TArray (contextual t u)
        TReadonlyArray t, TReadonlyArray u | callable t -> TReadonlyArray (contextual t u)
        -- A provisional Iterator/Iterable return would hide the actual
        -- array, string or iterator returned by a flatMap callback.
        TFunction [] ps _, TFunction [] _ (TUnion [TNamed (-2) "Iterator" xs, TNamed (-2) "Iterable" _])
          | Just x <- A.head xs, inferred x.ty -> TFunction [] ps TInfer
        TFunction [] ps _, TFunction [] _ result -> TFunction [] ps result
        TFunction ns ps ret, _ -> TFunction ns ps (if isAny ret then TInfer else ret)
        TUnion xs, TUnion ys -> TUnion (A.zipWith contextual xs ys)
        _, _ -> open
      -- The first pass collects the actual keys for self-referential
      -- constraints. Apply the bound, not the provisional type inferred
      -- from the untyped callback, when inferring its parameters.
      boundFor inputs t = case t of
        TNamed _ n [] | Just p <- A.find (\v -> v.name == n) names -> substitute inputs p.constraint
        TIntersection parts -> case A.filter (not <<< inferred) (map (case _ of
          t'@(TMapped _) -> substitute inputs t'
          other -> boundFor inputs other) parts) of
          [] -> TInfer
          [one] -> one
          many -> TIntersection many
        _ -> TInfer
      targetAt i evidence =
        let info = contexts evidence
        in contextual (expectedAt info.inputs params i) (expectedAt info.table params i)
      callback evidence i arg =
        let context = targetAt i evidence
            firstPass = evaluate context arg
            -- An independent property of a returned object can determine
            -- the parameter of a sibling callback. Retry only when the
            -- first pass lacked context and yielded additional evidence.
            implicit d = d.code == 7006 || d.code == 7031
            checked = case A.index slots i of
              Just p | A.any implicit firstPass.errors
                , refined <- targetAt i (collect p (Just firstPass) evidence)
                , not (sameType context refined) -> evaluate refined arg
              _ -> firstPass
            -- Applicability checks the final signature. Keep independent
            -- diagnostics from inside the body.
            issues = A.filter (\d -> d.code /= 2345 || d.at /= first arg) checked.errors
        in checked { errors = issues }
      -- A contextually typed callback returning a property key supplies
      -- a literal candidate to its constrained output parameter. Preserve
      -- that evidence before the ordinary function return is widened.
      complete evidence i arg =
        let checked = inferredArg evidence i arg
        in case arg, checked.ty of
          Arrow _ _ _ TInfer _ [Return _ (Literal _ raw base)], TFunction ns ps ret
            | sameType base ret, Just p <- A.index slots i
            , TFunction _ _ (TNamed _ n []) <- p.ty
            , Just v <- A.find (\item -> item.name == n) names
            , not (inferred v.constraint)
            , primitiveConstraint (resolve defs v.constraint) ->
              checked { ty = TFunction ns ps (TLiteral raw base) }
          _, _ -> checked
      inferredArg evidence i arg = case A.index early i of
        Just (Just _) | ArrayLit _ _ <- arg, not (dependent arg)
          , written@(TNamed _ _ []) <- expectedAt Map.empty params i, not (constParam written)
          , bound <- boundFor (contexts evidence).inputs written
          , TTuple _ slots' <- resolve defs bound, not (A.any restSlot slots') ->
            evaluate (syntheticTuple false (map (const TInfer) slots')) arg
        Just (Just _) | literal arg && dependent arg
          , written <- expectedAt Map.empty params i, not (constParam written)
          , bound <- boundFor (contexts evidence).inputs written, not (inferred bound) ->
            evaluate bound arg
        Just (Just r) -> r
        _ -> callback evidence i arg
      -- Multiple context-sensitive callbacks are checked left to right.
      -- Each completed signature can inform the next callback's inputs.
      advance state arg =
        let i = state.i
            result = complete state.evidence i arg
            evidence = case A.index early i, A.index slots i of
              Just Nothing, Just p -> collect p (Just result) state.evidence
              _, _ -> state.evidence
        in { i: i + 1, evidence, results: Cons result state.results }
      countPending n Nothing = n + 1
      countPending n _ = n
  in if A.length args < 2 || foldl countPending 0 early < 2 then
       A.mapWithIndex (complete initialEvidence) args
     else A.reverse (A.fromFoldable (foldl advance { i: 0, evidence: initialEvidence, results: Nil } args).results)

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
    TUnion ts | assignable defs target result -> case A.last ts of
      Just TUndefined -> optional true target
      _ -> result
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
sharedResult :: Array Type -> Type
sharedResult results = case A.head results of
  Just (TPredicate at name index assertion firstTarget) ->
    let target (TPredicate _ key i asserts t)
          | index == i && assertion == asserts && (i >= 0 || name == key)
          , inferred firstTarget == inferred t = Just t
        target _ = Nothing
        matched = A.mapMaybe target results
    in if A.length matched == A.length results then TPredicate at name index assertion (union matched)
       else union (map returnValue results)
  _ -> union (map returnValue results)

sharedSignatures :: Definitions -> Array (Array Type) -> Maybe Type
sharedSignatures defs = UnionSignatures.combine defs (callParameters defs) merge sharedResult
  where
  merge a b
    | sameType a b = a
    | TIntersection xs <- a = TIntersection (A.snoc xs b)
    | impossible defs [a,b] && not (assignable defs a b || assignable defs b a) = TNever
    | otherwise = TIntersection [a,b]

sharedCall :: Definitions -> Array Type -> Maybe Type
sharedCall defs parts = sharedSignatures defs (map signatures parts)
  where
  signatures owner = A.concatMap (case _ of
    fn@(TFunction _ _ _) -> [fn]
    TObject fs -> map (receiverType owner <<< _.ty) (A.filter isCall fs)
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
-- contextual checking for each remaining candidate. A failed trial must not
-- leak the callback types or excess-property errors of a discarded overload.
overload :: Type -> Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int -> Array Type -> Array TypeArg -> Array Expr -> Array Expr -> Maybe Typed
overload self owner expectedResult env evaluate at signatures explicit source args =
  let all = A.concatMap (case _ of
        fn@(TFunction _ _ _) -> [fn]
        TObject fields -> map (receiverType owner <<< _.ty) (A.filter isCall fields)
        _ -> []) signatures
      viable = A.filter (case _ of
        TFunction names _ _ -> A.null explicit || (minimumArity names <= A.length explicit && A.length explicit <= A.length names)
        _ -> false) all
      accepts = case _ of
        TFunction _ ps _ -> A.null (arityErrors defs at (callParameters defs ps) args)
        _ -> false
      candidates = A.partition hasLiteralParameter (A.filter accepts viable)
      single fn = applyCall self expectedResult env evaluate at fn explicit source args
      n = A.length args
      -- Calls nested in arguments can themselves be overloaded. Infer a
      -- context-independent argument once and carry its diagnostics outside
      -- the trial so they never disqualify an otherwise applicable signature.
      cache table arg = case arg of
        ObjectLit _ _ -> table
        ArrayLit _ _ -> table
        Template _ _ -> table
        Arrow _ _ _ _ _ _ -> table
        Spread _ _ -> table
        _ -> Map.insert (first arg) (evaluate TInfer arg) table
      select ordered =
        let -- Different tuple elements synthesized from a spread share
            -- one source position. Keep their evaluations independent.
            known = if A.any isSpread source then Map.empty else foldl cache Map.empty args
            independent = A.concatMap _.errors (A.fromFoldable (Map.values known))
            check target arg = case Map.lookup (first arg) known of
              Nothing -> evaluate target arg
              Just value -> { ty: value.ty, errors: mismatch defs Argument (first arg) value.ty target }
            candidate d = A.elem d.code [2322, 2684, 2344, 2345, 2353, 2559, 2739, 2741, 4104]
            trial fn = applyCall self expectedResult env check at fn explicit source args
            -- In the subtype pass, any only matches any or unknown. If
            -- that pass fails, try the remaining assignable signatures.
            strictArg i arg = case Map.lookup (first arg) known of
              Just { ty: TAny, errors: [] } -> Just i
              _ -> Nothing
            dynamic = A.catMaybes (A.mapWithIndex strictArg args)
            strict = case _ of
              TFunction _ ps _ -> A.all (\i -> case resolve defs (expectedAt Map.empty ps i) of
                TAny -> true
                TUnknown -> true
                _ -> false) dynamic
              _ -> false
            rank = A.partition strict ordered
            ranked = if A.null dynamic then ordered else rank.yes <> rank.no
            locate d = case A.find (\e -> first e == d.at) args of
              Just (Arrow _ _ ps TInfer spec [Return pos _]) | spec.concise && d.code == 2345 && A.all (inferred <<< _.ty) ps ->
                d { at = pos }
              _ -> d
            run i =
              let result = trial (fromMaybe TAny (A.index ranked i))
              in case A.find candidate result.errors of
                Nothing -> result
                Just _ | i + 1 < A.length ordered -> run (i + 1)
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
            chosen = run 0
        in chosen { errors = independent <> chosen.errors }
      -- This fallback rechecks the arguments. Keep it lazy so a nested
      -- successful overload call never evaluates both paths.
      noArity _ = case A.head viable of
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
          in map (report <<< single) (A.head all)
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
              fallback = single fn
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
  in case candidates.yes <> candidates.no of
    [] -> noArity unit
    [fn] -> Just (single fn)
    many -> Just (select many)
  where
  defs = env.defs
  -- TypeScript uses the intersection of overload results after an error.
  -- This avoids spurious assignment errors when incompatible returns meet.
  failureType choices = case A.mapMaybe (case _ of
    TFunction _ _ result -> Just result
    _ -> Nothing) choices of
    [] -> TAny
    [one] -> one
    many ->
      let primitive t = case widen (resolve defs t) of
            TString -> Just TString
            TNumber -> Just TNumber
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
        TNamed _ n [] | Just (Parameter _) <- Map.lookup n defs -> true
        _ -> false
      locate d
        -- An unresolved variadic tuple prevents the last bind overload
        -- from matching the receiver itself, before checking thisArg.
        | d.code == 2769, [arg] <- args, d.at == first arg
        , TFunction _ ps _ <- target, Just { at: -4 } <- A.head ps
        , Just p <- A.last ps, p.rest, deferred p.ty = d { at = start }
        | d.at /= at = d
        | d.code == 2349, TUnknown <- resolve defs target = case name callee of
            Just path -> diagnostic start 18046 ("'" <> path <> "' is of type 'unknown'.")
            Nothing -> diagnostic start 2571 "Object is of type 'unknown'."
        | d.code == 2348 && tagged = diagnostic start 2349 "This expression is not callable."
        | A.elem d.code [2347, 2684, 2739, 2740, 2741] = d { at = start }
        | otherwise = d
  in result { errors = map locate result.errors }

call :: Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
call = callWith TInfer TInfer

callWith :: Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
callWith self expectedResult env evaluate at fn explicit source
  | not (A.any isSpread source) = applyCall self expectedResult env evaluate at fn explicit source source
  -- A single spread supplying a generic rest parameter carries the
  -- caller's tuple as a whole. Flattening it first loses the type variable
  -- and can incorrectly report TS2556 on an unconstrained tuple length.
  | TFunction names ps result <- resolve env.defs fn
  , Just { init, last: p } <- A.unsnoc (runtimeParameters ps), p.rest
  , TNamed _ n [] <- p.ty, A.any (\param -> param.name == n) names
  , Just { init: prefix, last: Spread _ value } <- A.unsnoc source
  , A.length prefix == A.length init && not (A.any isSpread prefix) =
      let signature = TFunction names (A.snoc (A.dropEnd 1 ps) (p { rest = false })) result
          args = A.snoc prefix value
      in applyCall self expectedResult env evaluate at signature explicit args args
  | otherwise =
      let -- A dynamic spread has no contextual type. Check its operand
          -- once before overload selection, preserving the result across
          -- arity checks, generic inference and all candidate signatures.
          prepare (Spread _ (ArrayLit _ xs)) = A.concatMap prepare xs
          prepare arg@(Spread pos value) =
            let actual = evaluate TInfer value
            in case apparent defs actual.ty of
              TTuple _ ts | not (A.any restSlot ts) ->
                let slot i _ = Index pos value (Literal pos (show i) TNumber)
                in [{ pos: first value, args: A.mapWithIndex slot ts, types: map slotType ts, errors: actual.errors }]
              _ ->
                let item = iterableType defs (first value) actual.ty
                in [{ pos, args: [arg], types: [item.ty], errors: actual.errors <> item.errors }]
          prepare arg = [{ pos: first arg, args: [arg], types: [], errors: [] }]
          group arg = { origin: first arg, parts: prepare arg }
          groups = map group source
          parts = A.concatMap _.parts groups
          args = A.concatMap _.args parts
          cache m part = if A.null part.types then m else Map.insert part.pos part.types m
          known = foldl cache Map.empty parts
          check target arg =
            let pos = first arg
                slot = case arg of
                  Index _ _ key -> tupleIndex key
                  _ -> 0
            in case Map.lookup pos known >>= (flip A.index slot) of
              Just ty -> { ty, errors: mismatch defs Argument pos ty target }
              Nothing -> evaluate target arg
          tupleIndex (Literal _ raw TNumber) = fromMaybe 0 (tuplePosition (TLiteral raw TNumber))
          tupleIndex _ = 0
          -- Every element of a fresh tuple spread points to the same
          -- spread for conversion and excess-arity errors.
          relocate d
            | d.code /= 2345 && d.code /= 2554 && d.code /= 2769 = d
            | otherwise = case A.find (\g -> A.any (\part -> part.pos == d.at) g.parts) groups of
                Just g -> d { at = g.origin }
                Nothing -> d
          result = applyCall self expectedResult env check at fn explicit source args
      in result { errors = A.concatMap _.errors parts <> map relocate result.errors }
  where
  defs = env.defs

-- Anonymous object types admit an implicit string index. Interfaces can
-- be reopened, and a class may have non-public state. Neither contributes
-- an implicit index. A declared dictionary or array-like index still wins.
enumerated :: Definitions -> Type -> Maybe Type
enumerated defs source =
  let open depth t = case t of
        TNamed _ n _ | depth < 64 -> case Map.lookup n defs of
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
            visible f = case f.kind of
              NamedKey -> Just f.ty
              ReadonlyKey -> Just f.ty
              MethodKey -> Just f.ty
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
enumerationCall :: Definitions -> (Type -> Expr -> Typed) -> TypeParam -> Param -> Type -> Maybe TypeArg -> Expr -> Typed
enumerationCall defs evaluate variable param result explicit arg =
  let context = case explicit, arg of
        Just item, ArrayLit _ _ -> TReadonlyArray item.ty
        Just item, ObjectLit _ _ -> TObject
          [{ at: -1, numeric: false, name: "s", kind: IndexKey false TString, optional: false, ty: item.ty }]
        _, _ -> TInfer
      value = evaluate context arg
      inferredType = enumerated defs value.ty
      element = case explicit of
        Just item -> item.ty
        Nothing -> fromMaybe TAny inferredType
      table = Map.singleton variable.name element
      expected = substitute table param.ty
      mismatchArg = diagnostic (first arg) 2345
        ("Argument of type '" <> describeType value.ty <> "' is not assignable to parameter of type '" <> describeType expected <> "'.")
      issues = case explicit, inferredType of
        _, _ | not (A.null value.errors) -> value.errors
        _, Nothing -> [mismatchArg]
        Just _, Just t | inferred context && not (assignable defs t element) -> [mismatchArg]
        _, _ -> []
  in { ty: substitute table result, errors: issues }

-- The generic Object.fromEntries overload supplies tuple context to
-- fresh arrays and projected entries. Once stored, a loose array of
-- arrays only satisfies the fallback overload, even if each has length 2.
fromEntries :: Definitions -> (Type -> Expr -> Typed) -> TypeParam -> Param -> Type -> Maybe TypeArg -> Expr -> Typed
fromEntries defs evaluate variable param result explicit arg =
  let hint = TReadonlyArray (syntheticTuple true [TInfer, TInfer])
      input = evaluate (case arg of
        ArrayLit _ _ -> hint
        Call _ _ _ _ -> hint
        _ -> TInfer) arg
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
          Just { value: Literal _ raw t } | primitiveConstraint t -> f { ty = TLiteral raw t }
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

applyCall :: Type -> Type -> Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Array Expr -> Typed
applyCall self expectedResult env evaluate at fn explicit source args =
  let defs = env.defs
      tupleChoice (TTuple _ _) = true
      tupleChoice _ = false
      typeIssues = A.concatMap (typeErrors defs <<< _.ty) explicit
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
  in case resolve defs fn of
    target@(TFunction ns ps _) | not (A.null ns), A.null explicit
      , Just p <- A.head ps, p.at == -5 || p.at == -6 ->
        applyCall self expectedResult env evaluate at (reflected target) explicit source args
    target | Just bound <- Library.bindCall (A.length args) target ->
      let selected = if A.null explicit then reflected bound else bound
          checked = applyCall self expectedResult env evaluate at selected explicit source args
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
      applyCall self expectedResult env evaluate at signature explicit source args
    TUnion parts | Just signature <- sharedCall defs parts ->
      applyCall self expectedResult env evaluate at signature explicit source args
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
        let input = evaluate TInfer arg
        in input { ty = frozenValue defs arg input.ty }
    TFunction [variable] [p] result
      | Library.isEnumeration p, [arg] <- args, not (isSpread arg), A.length explicit <= 1 ->
          let selected = enumerationCall defs evaluate variable p result (A.head explicit) arg
          in selected { errors = typeIssues <> selected.errors }
    TFunction names raw result ->
      let params = callParameters defs raw
          generic = not (A.null names) && A.null explicit
          lo = minimumArity names
          hi = A.length names
          wrong = not (A.null explicit) && (A.length explicit < lo || A.length explicit > hi)
          arity
            | wrong =
                let count = if lo == hi then show hi else show lo <> "-" <> show hi
                    position = fromMaybe (at + 2) (map _.at (A.head explicit))
                in [diagnostic position 2558 ("Expected " <> count <> " type arguments, but got " <> show (A.length explicit) <> ".")]
            | otherwise = arityErrors defs at applied args
          typeArgs = if wrong || A.null explicit then [] else argumentErrors defs names explicit
          -- Explicit this parameters are omitted from runtime arity. Their
          -- evidence comes first, including for contextual callback types.
          receiver = case A.head raw of
            Just p | p.name == "this", not (inferred self) -> Just p.ty
            _ -> Nothing
          seed = case receiver of
            Just t | generic -> inferFrom defs names t self initial
            _ -> initial
          inferredArgs = if generic then propagate defs names params result args
                           (inferArguments seed expectedResult result defs evaluate names params args)
                         else { types: [], lifted: [], result }
          inferTypes = inferredArgs.types
          callDefs = parameters defs inferredArgs.lifted
          -- A bare generic rest parameter receives one tuple candidate.
          -- Independent arguments must not compete to bind the same array.
          -- A callback sharing that rest variable contributes a
          -- contravariant bound. Do not overwrite that evidence.
          sharedRest name param = case param.ty of
            TFunction _ ps _ | Just slot <- A.last ps, slot.rest, TNamed _ key [] <- slot.ty -> key == name
            _ -> false
          fixedLiterals = if generic then assertedParameters env params args inferTypes names else []
          candidatesForInference =
            if A.null fixedLiterals then names
            else map (\p -> if A.elem p.name fixedLiterals then p { modifier = "const" } else p) names
          elementType from keep i arg = case A.index args (from + i) of
            Just expr | fixedArgument env expr -> arg.ty
            _ -> if keep then arg.ty else widen arg.ty
          pack = case A.last params of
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
              , TArray element <- resolve defs variable.constraint, not (A.any isSpread args || A.any (sharedRest n) params) ->
                let from = A.length params - 1
                    keep = variable.modifier == "const" || primitiveConstraint element
                in Just { from, name: n, ty: syntheticTuple false (A.mapWithIndex (elementType from keep) (A.drop from inferTypes)) }
            _ -> Nothing
          -- A non-fresh argument can provide a common supertype with the
          -- receiver. Fresh object literals must still undergo excess
          -- property checking against the receiver's candidate.
          shared i value evidence = case A.index params i, A.index args i of
            Just p, Just arg | not p.rest, TNamed _ n [] <- p.ty
              , Just prior <- Map.lookup n evidence.outputs ->
                let wider = case prior, value.ty of
                      _, TNull -> union [prior, TNull]
                      _, TUndefined -> union [prior, TUndefined]
                      TLiteral _ a, TLiteral _ b | sameType a b && not (sameType prior value.ty)
                        , Just v <- A.find (\v -> v.name == n) names, inferred v.constraint, v.modifier /= "const" -> a
                      _, _ | ObjectLit _ _ <- arg -> prior
                      _, _ | assignable defs prior value.ty -> value.ty
                      _, _ -> prior
                in evidence { outputs = Map.insert n wider evidence.outputs }
            _, _ -> evidence
          start | Map.isEmpty seed.outputs = seed
                | otherwise =
                    -- Keep null and undefined after choosing a common
                    -- non-nullable type, regardless of argument order.
                    let pairs = A.mapWithIndex (\i value -> { i, value }) inferTypes
                        groups = A.partition (\item -> nullish item.value.ty) pairs
                        step acc item = shared item.i item.value acc
                    in foldl step (foldl step seed groups.no) groups.yes
          evidence = if generic then
              let add p r = inferFrom callDefs candidatesForInference (fromMaybe p.ty (Library.restType p)) r.ty
                  gather ps = foldl (\m step -> step m) start (A.zipWith add ps inferTypes)
              in case pack of
                Just item ->
                  let fixed = gather (A.take item.from params)
                  in fixed { outputs = Map.insert item.name item.ty fixed.outputs }
                Nothing ->
                  let gathered = gather (inferenceParams params (A.length args))
                  in if Map.isEmpty seed.outputs then commonArguments env result params args inferTypes names gathered else gathered
            else initial
          -- The expected result can supply an otherwise unsolved
          -- parameter, including one used only behind NoInfer.
          -- Contextual result inference fills only variables not already
          -- fixed by an argument or an explicit type application.
          candidates
            | not generic = instantiate names (map _.ty explicit)
            | otherwise =
                let supplied = preferred defs names evidence
                in if isAny expectedResult || Map.size supplied == A.length names then supplied
                   else case result of
                     TNamed _ n [] | A.any (\p -> p.name == n) names ->
                       if Map.member n supplied then supplied else Map.insert n expectedResult supplied
                     _ -> Map.union supplied (combine defs (inferFrom defs names result expectedResult initial))
          widenCandidate = case result of
            -- The yield type already underwent contextual widening at
            -- its declaration. Preserve explicit literals on the way out.
            TNamed (-2) "IteratorObject" _ -> false
            TNamed _ name [] -> not (A.any (\p -> p.name == name) names) || A.length params > 1
            _ -> true
          -- A concrete projection should escape the call as its value type.
          -- Otherwise an inferred export can capture a private owner from
          -- another module. Unresolved type parameters remain symbolic.
          nullish TNull = true
          nullish TUndefined = true
          nullish _ = false
          reduce = case _ of
            t@(TNamed _ "Awaited" [_]) -> resolve defs t
            TNamed pos kind [a] | Async.recognized kind -> TNamed pos kind [a { ty = reduce a.ty }]
            TTuple ro ts -> TTuple ro (map reduce ts)
            TReadonlyArray t -> TReadonlyArray (reduce t)
            TArray t -> TArray (reduce t)
            TUnion ts -> union (map reduce ts)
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
            t@(TConditional _ _ _ _ _) -> resolve defs t
            t@(TMapped _) -> resolve defs t
            t -> t
          choose table p =
            -- In an F-bounded signature, keyof T and T[K] inside T's
            -- constraint refer to the current candidate. Earlier parameters
            -- have already been checked and take precedence over raw inputs.
            let scope = if inferred p.constraint then table else Map.union table candidates
                bound = reduce (substitute scope p.constraint)
                inferredType = case Map.lookup p.name candidates of
                  Just t | generic && p.modifier /= "const" && widenCandidate && inferred bound && not (A.elem p.name fixedLiterals) -> widenFor defs evidence p.name t
                  Just t -> t
                  Nothing | not (inferred p.defaultType) -> substitute table p.defaultType
                  Nothing | not (inferred bound) -> bound
                  _ -> TUnknown
                actual
                  | wrong = TInfer
                  | generic && not (inferred bound) && not (assignable callDefs inferredType bound) = bound
                  | otherwise = inferredType
            in Map.insert p.name actual table
          substitution = if generic || wrong then foldl choose Map.empty names else candidates
          -- Validate the receiver after instantiation. An explicit type
          -- argument or constraint may have displaced its candidate.
          receiverErrors = case receiver of
            Just t | A.null typeArgs && A.null arity ->
              let expected = substitute substitution t
              in case resolve defs expected of
                TVoid -> []
                _ | assignable defs self expected -> []
                TObject _ | [d] <- mismatch defs Argument at self expected
                  , A.elem d.code [2739, 2740, 2741] -> [d]
                _ -> [diagnostic at 2684 ("The 'this' context of type '" <> describeType self <>
                       "' is not assignable to method's 'this' of type '" <> describeType expected <> "'.")]
            _ -> []
          -- A dependent rest tuple (for example Parameters<F>) can
          -- acquire required positions only after F has been inferred.
          applied = case A.last raw of
            Just p | p.rest, Just _ <- mappedOwner defs names p.ty ->
              callParameters defs (A.snoc (A.dropEnd 1 raw) (p { ty = substitute substitution p.ty }))
            Just p | generic && p.rest, TNamed _ _ args' <- p.ty
              , not (A.null args') || (case pack of
                  Just _ -> true
                  Nothing -> false) ->
              callParameters defs (A.snoc (A.dropEnd 1 raw) (p { ty = substitute substitution p.ty }))
            _ -> params
          predicate = case A.head params, A.head args of
            Just p, Just arg | Library.isPredicate p -> Just (evaluate p.ty arg)
            _, _ -> Nothing
          -- Receiver incompatibility takes precedence over applicability,
          -- but a callback still gets its declared parameter types.
          checkArg i arg | not (A.null receiverErrors) = case arg of
            Arrow _ _ _ _ _ _ -> (evaluate (expectedAt substitution applied i) arg).errors
            _ -> (evaluate TInfer arg).errors
          checkArg i _ | i == 0, Just callback <- predicate = callback.errors
          checkArg i arg =
            let target = case arg of
                  Arrow _ _ _ _ _ _ -> expectedAt substitution applied i
                  _ | A.null arity -> expectedAt substitution applied i
                  _ -> TInfer
            in case A.index inferTypes i of
              Nothing -> (evaluate target arg).errors
              Just r -> case arg of
                -- Generic inference uses the unconstrained literal. Check
                -- it as a fresh literal against the instantiated parameter
                -- so excess keys and context-dependent fields are visible.
                ObjectLit _ _ -> (evaluate target arg).errors
                ArrayLit _ _ | TIntersection parts <- target, Just p <- A.index params i
                  , mappedIntersection defs names p.ty, Just context <- tupleIntersection defs parts ->
                  (evaluate context arg).errors
                ArrayLit _ _ | TTuple _ _ <- resolve defs target -> (evaluate target arg).errors
                -- A generic function may have no candidates for a type
                -- parameter that is independent of its input array.
                ArrayLit _ _ | not (Map.isEmpty candidates) || sameType target (expectedAt Map.empty applied i)
                  , not (assignable defs r.ty target) ->
                  (evaluate target arg).errors
                Arrow _ _ _ TInfer spec [Return pos _]
                  | spec.concise && A.null r.errors
                  , TFunction [] inputs actual <- r.ty, TFunction [] _ expected <- resolve defs target
                  , not (assignable defs r.ty target)
                  , A.null inputs || assignable defs (TFunction [] inputs expected) target ->
                      mismatch defs Assignment pos actual expected
                _ -> r.errors <> mismatch callDefs Argument (first arg) r.ty target
          -- Only the first incompatible argument contributes relation
          -- errors. Nested expressions can still fail independently, even
          -- with the same diagnostic code. A contextual mismatch is
          -- anchored to the argument or to one of its literal slots.
          -- Do not reevaluate nested calls to classify their errors.
          groups = A.mapWithIndex checkArg args
          allErrors = A.concat groups
          relation d = d.code == 2345 || d.code == 2322 || d.code == 2353 || d.code == 2741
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
                     case A.find (\e -> e.code == 2345) allErrors of
                       Nothing -> allErrors
                       Just bad -> A.filter (\e -> e.code /= 2345 || e.at == bad.at) allErrors
                   else (foldl (\state part -> select state part.i part.ds) { errors: [], failed: false }
                          (A.mapWithIndex (\i ds -> { i, ds }) groups)).errors
          output = case reduce (predicateResult defs params predicate (substitute substitution inferredArgs.result)) of
            TFunction [] ps ret | not (A.null inferredArgs.lifted) -> TFunction inferredArgs.lifted ps ret
            t -> t
          issue d = case A.head params, A.head args of
            Just p, Just arg | Library.hasOverloads p result (A.length args) d.code (d.at == first arg) ->
              noMatch d
            _, _ -> d
      in { ty: output, errors: typeIssues <> typeArgs <> arity <> receiverErrors <> map issue errors }
    TIntersection [TFunction [variable] [p] result, TFunction [] [_] TAny]
      | p.at == -1, p.name == "entries", [arg] <- args, not (isSpread arg), A.length explicit <= 1 ->
          let selected = fromEntries defs evaluate variable p result (A.head explicit) arg
          in selected { errors = typeIssues <> selected.errors }
    TIntersection signatures ->
      let parts = intersectionParts defs signatures
          plain (TFunction _ _ _) = true
          plain _ = false
      in if not (A.all plain parts) && impossible defs parts then
           noSignature [diagnostic at 2349 "This expression is not callable.\n  Type 'never' has no call signatures."]
         else case overload self fn expectedResult env evaluate at parts explicit source args of
           Just selected -> selected
           Nothing | A.any dynamic parts -> applyCall self expectedResult env evaluate at TAny explicit source args
           Nothing -> noSignature [diagnostic at 2349 "This expression is not callable."]
    TObject fields | A.any isCall fields ->
      let signatures = map (receiverType fn <<< _.ty) (A.filter isCall fields)
      in case signatures of
        [one] -> applyCall self expectedResult env evaluate at one explicit source args
        _ -> applyCall self expectedResult env evaluate at (TIntersection signatures) explicit source args
    TObject fields -> case A.find isConstruct fields of
      Just _ -> noSignature [diagnostic at 2348 ("Value of type '" <> describeType fn <> "' is not callable. Did you mean to include 'new'?")]
      Nothing -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> describeType fn <> "' has no call signatures.")]
    TNamed (-2) "Function" [] -> applyCall self expectedResult env evaluate at TAny explicit source args
    TAny | not (A.null explicit) -> noSignature [diagnostic at 2347 "Untyped function calls may not accept type arguments."]
    ty | isAny ty -> noSignature []
    ty -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> describeType (widen ty) <> "' has no call signatures.")]
