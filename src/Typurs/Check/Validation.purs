module Typurs.Check.Validation (varianceErrors, typeErrors, returnErrors, KeyContext(..), computedKeyErrors, objectMemberErrors, indexSignatureErrors, declarationParameters, parameterErrors, argumentErrors, aliasCycles) where

import Prelude
import Typurs.Check.Implicit as Implicit
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Bindings (namedFieldErrors, fieldLabel)
import Typurs.Check.Conditional as Conditional
import Typurs.Check.Qualified as Qualified
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignable)
import Typurs.Check.Standard as Standard
import Typurs.Check.Structural (sameArgument)
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Types
import Typurs.Pattern (bindings)
import Typurs.Syntax (FieldKind(..), Field, Param, Diagnostic, Type(..), TypeParam, TypeArg, typeParam)

-- A projected import names a module member. A value-only export
-- cannot satisfy a type projection, nor can a type-only declaration
-- satisfy a typeof query. Do not split dots inside the module path.
missingImportMember :: Int -> String -> Maybe Diagnostic
missingImportMember at name
  | CU.take 7 name == "import(" = do
      close <- CU.lastIndexOf (Pattern ").") name
      let owner = CU.take (close - 7) (CU.drop 7 name)
          member = CU.drop (close + 2) name
      if CU.indexOf (Pattern ".") member /= Nothing then Nothing
      else Just (diagnostic at 2694 ("Namespace '" <> owner <> "' has no exported member '" <> member <> "'."))
  | otherwise = Nothing

constraintError :: Int -> Type -> Type -> Diagnostic
constraintError at actual bound =
  diagnostic at 2344 ("Type '" <> describeType actual <> "' does not satisfy the constraint '" <> describeType bound <> "'.")

-- Reading an indexed type parameter uses its constraint, but does not
-- replace the symbolic indexed type in the declaration itself.
constraintSource :: Definitions -> Type -> Type
constraintSource defs = go 0
  where
  -- An identity map can describe its own argument's constraint, as
  -- in T extends Copy<T> or T["x"] extends Copy<T["x"]>. Follow only
  -- the original parameter, never a transformation of its members.
  recursive t alias = follow 0 alias
    where
    follow depth (TNamed _ name [arg]) | depth < 32 && sameType t arg.ty = case Map.lookup name defs of
      Just (AliasBody [p] (TMapped m) _ _ _)
        | TKeyOf (TNamed _ owner []) <- m.keys
        , TIndexed _ (TNamed _ source []) (TNamed _ index []) <- m.value
        , owner == p.name && source == owner && index == m.name
        , inferred m.rename && m.optional == "" && m.readonly == "" && not (inferred p.constraint) -> Just p.constraint
      Just (AliasBody [p] (TNamed at other [{ ty: TNamed _ n [] }]) _ _ _)
        | n == p.name -> follow (depth + 1) (TNamed at other [arg])
      _ -> Nothing
    follow _ _ = Nothing
  go _ t@(TNamed _ name []) | Just (Parameter bound) <- Map.lookup name defs
    , Just refined <- recursive t bound = refined
  go depth t@(TNamed _ "NonNullable" [arg])
    | depth < 64, not (Map.member "NonNullable" defs) =
        let present part = case resolve defs part of
              TNull -> false
              TUndefined -> false
              _ -> true
        in case apparent defs (go (depth + 1) arg.ty) of
          TUnion parts -> union (A.filter present parts)
          obj@(TObject _) -> obj
          _ -> t
  go depth t = case apparent defs t of
    TIndexed _ owner key | depth < 64 ->
      let expand = apparent defs
          source = expand (go (depth + 1) owner)
          -- A concrete source can supply the keys of its constraint.
          -- A deferred mapped type has no enumerable members yet.
          -- keyof the nullable source remains safe after removing null.
          -- A named object may acquire extra keys in a subtype. Only
          -- a string index signature covers arbitrary property names.
          indexer f = case f.kind of
            IndexKey _ domain -> indexAccepts (expand domain) TString
            _ -> false
          index = case source of
            TObject _ | isKeyOf defs owner key -> keyType expand source
            TObject fields | A.any indexer fields, originalKey defs owner key -> keyType expand source
            _ -> expand key
      in case project expand source index of
        Just result -> fromMaybe result (recursive t result)
        Nothing -> t
    _ -> t

argumentErrors :: Definitions -> Array TypeParam -> Array TypeArg -> Array Diagnostic
argumentErrors = checkArguments Nothing

-- The true arm can use the tested constraint on the exact expression it
-- tested. T[K] and T[L] are distinct even when both keys extend keyof T.
type Evidence = Maybe { probe :: Type, bound :: Type }

sameProbe :: Type -> Type -> Boolean
sameProbe left right = case left, right of
  TIndexed _ owner key, TIndexed _ base index -> sameProbe owner base && sameProbe key index
  TTuple a xs, TTuple b ys -> a.readonly == b.readonly && A.length xs == A.length ys &&
    A.all identity (A.zipWith sameProbe xs ys)
  _, _ -> sameArgument left right

-- A fresh binder shadows the tested type or its constraint.
unbind :: Array String -> Evidence -> Evidence
unbind names proof@(Just fact) | not (A.null names) =
  let shadow name = if A.elem name names then Just TUnknown else Nothing
      mentions (TObject fields) = A.any (\f -> not (isNamed f) || mentions f.ty) fields
      mentions t = needsSubstitution shadow t
  in if mentions fact.probe || mentions fact.bound then Nothing else proof
unbind _ proof = proof

checkArguments :: Evidence -> Definitions -> Array TypeParam -> Array TypeArg -> Array Diagnostic
checkArguments proof defs params args =
  let table = instantiate params (map _.ty args)
      check p arg
        | inferred p.constraint = []
        | otherwise =
            let bound = substitute table p.constraint
                established = case proof of
                  Just fact -> sameProbe fact.probe arg.ty && assignable defs fact.bound bound
                  Nothing -> false
            in if established || assignable defs arg.ty bound || (case arg.ty of
                 TIndexed _ _ _ -> assignable defs (constraintSource defs arg.ty) bound
                 TNamed _ n [] | Just (Parameter _) <- Map.lookup n defs ->
                   assignable defs (constraintSource defs arg.ty) bound
                 TNamed _ _ _ | projection@(TIndexed _ _ _) <- resolve defs arg.ty ->
                   assignable defs (constraintSource defs projection) bound
                 _ -> deferredBound defs arg.ty bound) then [] else [constraintError arg.at arg.ty bound]
  in if A.null args || A.all (inferred <<< _.constraint) params then []
     else A.concat (A.zipWith check params args)

-- A default may only mention previously declared parameters. A nested
-- signature can shadow them with its own type parameters.
forwardRefs :: Array String -> Type -> Array Diagnostic
forwardRefs names t =
  let visit = forwardRefs names
  in case t of
    TNamed at name _ | A.elem name names ->
      [diagnostic at 2744 "Type parameter defaults can only reference previously declared type parameters."]
    TNamed _ _ args -> A.concatMap (visit <<< _.ty) args
    TConditional _ probe bound yes no ->
      let free = A.filter (\n -> not (A.any (\p -> p.name == n) (inferences bound))) names
      in visit probe <> visit bound <> forwardRefs free yes <> visit no
    TInference _ _ bound -> visit bound
    TMapped m ->
      let inner = forwardRefs (A.filter (_ /= m.name) names)
      in visit m.keys <> inner m.rename <> inner m.value
    TPredicate _ _ _ _ target -> visit target
    TKeyOf el -> visit el
    TInstantiation target args -> visit target <> A.concatMap (visit <<< _.ty) args
    TIndexed _ base key -> visit base <> visit key
    TArray el -> visit el
    TUnion ts -> A.concatMap visit ts
    TIntersection ts -> A.concatMap visit ts
    TObject fs -> A.concatMap (visit <<< _.ty) fs
    TFunction ps params result ->
      let inner = forwardRefs (A.filter (\n -> not (A.any (\p -> p.name == n) ps)) names)
      in A.concatMap (inner <<< _.ty) params <> inner result
    _ -> []

-- Follow parameter and alias edges only. A member such as { child: T }
-- provides a guard, and nested uses like T extends Comparable<T> are valid.
cycle :: Definitions -> String -> Type -> Boolean
cycle defs root = go []
  where
  go path t = case t of
    TNamed _ n args
      | n == root -> true
      | A.elem n path -> false
      | otherwise -> case Map.lookup n defs of
          Just (Parameter bound) -> go (A.cons n path) bound
          Just (AliasBody ps body _ _ _) ->
            go (A.cons n path) (substitute (instantiate ps (map _.ty args)) body)
          _ -> false
    TUnion ts -> A.any (go path) ts
    TIntersection ts -> A.any (go path) ts
    _ -> false

-- Check the declared direction with two fresh types related only by
-- subtyping. Keeping the rest of the parameters fixed avoids guessing
-- variance from the spelling or order of their occurrences.
varianceErrors :: Definitions -> Boolean -> String -> Array TypeParam -> Type -> Array Diagnostic
varianceErrors defs isInterface name params body = A.concatMap validate params
  where
  allowed = isInterface || case body of
    TObject _ -> true
    TFunction _ _ _ -> true
    TMapped _ -> true
    _ -> false
  validate p
    | p.modifier == "" || p.modifier == "const" = []
    | not allowed = [diagnostic (p.at - (if p.modifier == "in out" then 2 else 1)) 2637
        "Variance annotations are only supported in type aliases for object, function, constructor, and mapped types."]
    | p.modifier == "in out" = []
    | otherwise =
        let sup = TNamed (-1) "@super" []
            sub = TNamed (-1) "@sub" []
            inner = Map.insert "@super" (Parameter p.constraint) (Map.insert "@sub" (Parameter sup) (parameters defs params))
            replace ty = substitute (Map.singleton p.name ty) body
            check a b = assignable inner (replace a) (replace b)
            valid = if p.modifier == "in" then check sup sub else check sub sup
        in if valid then [] else [diagnostic (p.at - 1) 2636 ("Type '" <> name <> "' is not assignable as implied by variance annotation.")]

parameterErrors :: Definitions -> Array TypeParam -> Array Diagnostic
parameterErrors outer params = validateParameters outer params params

-- Class and interface fragments share type parameter symbols. Use the
-- merged bounds inside each body, keeping its own parameter names, syntax
-- and locations for diagnostics. A trailing optional parameter introduced
-- elsewhere does not create a new local name in this fragment.
declarationParameters :: Definitions -> String -> Array TypeParam -> { params :: Array TypeParam, errors :: Array Diagnostic }
declarationParameters outer name declared =
  let inherit shared i p = case A.index shared i of
        Just merged | merged.name == p.name ->
          p { constraint = merged.constraint, defaultType = merged.defaultType }
        _ -> p
      params = if A.null declared then declared else case Map.lookup name outer of
        Just (AliasBody shared _ _ _ true) -> A.mapWithIndex (inherit shared) declared
        _ -> declared
  in { params, errors: validateParameters outer declared params }

validateParameters :: Definitions -> Array TypeParam -> Array TypeParam -> Array Diagnostic
validateParameters outer params shared =
  let defs = parameters outer shared
      validate i p =
        let earlier = A.take i params
            duplicateName = if A.any (\prior -> prior.name == p.name) earlier then [duplicate p.at p.name] else []
            requiredAfterDefault =
              if inferred p.defaultType && A.any (not <<< inferred <<< _.defaultType) earlier then
                [diagnostic p.at 2706 "Required type parameters may not follow optional type parameters."]
              else []
            recursive = cycle defs p.name p.constraint
            bound = if recursive then [diagnostic p.constraintAt 2313 ("Type parameter '" <> p.name <> "' has a circular constraint.")]
                    else typeErrors defs p.constraint
            invalidDefault =
              if inferred p.defaultType then []
              else
                let forward = forwardRefs (map _.name (A.drop i params)) p.defaultType
                    invalid = typeErrors defs p.defaultType
                    symbol = fromMaybe p (A.index shared i)
                    constraint = substitute (Map.singleton p.name symbol.defaultType) symbol.constraint
                    satisfies = assignable defs symbol.defaultType constraint || case resolve defs symbol.defaultType of
                      projected@(TIndexed _ _ _) -> assignable defs (constraintSource defs projected) constraint
                      _ -> false
                in if not (A.null forward) then forward
                   else if recursive || inferred symbol.constraint || satisfies then invalid
                   else invalid <> [constraintError p.defaultAt symbol.defaultType constraint]
        in duplicateName <> requiredAfterDefault <> bound <> invalidDefault
  in if A.null params then [] else A.concat (A.mapWithIndex validate params)

-- An object normally guards recursion, but projecting one of its members
-- forces that member's annotation. Follow only the selected keys. Sibling
-- fields can still refer to the enclosing type without creating a cycle.
projectedFields :: Definitions -> Type -> Array Field
projectedFields defs ty = case ty of
  TIndexed _ owner key -> case resolve defs owner of
    TObject fs ->
      let select = case _ of
            TLiteral literal _ -> fieldNamed (unquote literal) fs
            other -> indexField (resolve defs) other fs
      in case resolve defs key of
        TUnion keys -> A.mapMaybe select keys
        k -> A.fromFoldable (select k)
    _ -> []
  TArray t -> projectedFields defs t
  TUnion ts -> A.concatMap (projectedFields defs) ts
  TIntersection ts -> A.concatMap (projectedFields defs) ts
  _ -> []

fieldCycle :: Field -> Diagnostic
fieldCycle f =
  diagnostic f.at 2502 ("'" <> f.name <> "' is referenced directly or indirectly in its own type annotation.")

annotationCycle :: Definitions -> Field -> Array Diagnostic
annotationCycle defs field =
  let reenters path f
        | f.at == field.at = true
        | A.elem f.at path || A.length path >= 64 = false
        | otherwise = A.any (reenters (A.cons f.at path)) (projectedFields defs f.ty)
  in if A.any (reenters []) (projectedFields defs field.ty) then [fieldCycle field] else []

-- Tuples, arrays and reference types defer their arguments. A plain
-- recursive member is legal. An indexed access becomes circular only
-- when it demands the very argument list currently being constructed.
-- Track the array indices leading to the argument list. For example
-- [1, A[0]][] reads the outer element without forcing its tuple, whereas
-- [1, A[number][0]][] also projects into that tuple.
argumentCycles :: Definitions -> Diagnostic -> String -> TypeArg -> Array Diagnostic
argumentCycles defs issue root body = case mapped true [] body.ty of
  Just chain -> A.cons issue chain
  Nothing -> visit [] body.at body.ty
  where
  -- A homomorphic mapped type immediately enumerates the arguments of
  -- a tuple or array. Report the first failing path, including every
  -- container evaluated on the way back to the enclosing lazy boundary.
  -- Direct mapped objects enumerate array keys, while ordinary generic
  -- containers can expose their keys without forcing their arguments.
  arrayRoot = case body.ty of
    TArray _ -> true
    TReadonlyArray _ -> true
    TTuple _ _ -> true
    TNamed _ name _ -> A.elem name ["Array", "ReadonlyArray"] && not (Map.member name defs)
    _ -> false
  mapped rootActive path t = case t of
    TNamed _ name [arg] | A.elem name ["Readonly", "Required", "Partial"], not (Map.member name defs) ->
      let forceArg = eager rootActive path
      in case arg.ty of
        TTuple info ts -> map (A.cons (tupleErrorAt info arg.at)) (A.findMap forceArg ts)
        TArray item -> map (append (error arg.at "Array")) (forceArg item)
        TNamed pos array [item] | A.elem array ["Array", "ReadonlyArray"] && not (Map.member array defs) ->
          map (append (error pos array)) (forceArg item.ty)
        other | self other && A.null path && (rootActive || arrayRoot) -> Just []
        other -> forceArg other
    _ -> Nothing
  eager rootActive path t = case t of
    TSlot _ _ _ _ item -> eager rootActive path item
    TUnion parts -> A.findMap (eager rootActive path) parts
    TIntersection parts -> A.findMap (eager rootActive path) parts
    _ | (rootActive && self t) || demands path t -> Just []
      | otherwise -> mapped rootActive path t
  tupleErrorAt info at = diagnostic (if info.at < 0 then at else info.at) 4110
    "Tuple type arguments circularly reference themselves."
  matches index key = case key of
    TNumber -> true
    TLiteral _ _ -> if index < 0 then indexAccepts TNumber key else tuplePosition key == Just index
    TUnion ts -> A.any (matches index) ts
    _ -> false
  -- Only immediate evaluation reaches through unions and intersections.
  -- Nested constructors introduce a new lazy boundary.
  demands path = force path []
  force path seen t = case t of
    TIndexed _ _ _ -> reads path seen [] t
    TSlot _ _ _ _ part -> force path seen part
    TUnion parts -> A.any (force path seen) parts
    TIntersection parts -> A.any (force path seen) parts
    _ -> false
  reads path seen keys t = case t of
    TIndexed _ base key -> reads path seen (A.cons key keys) base || force path seen key
    TNamed _ name _
      | name == root -> A.length keys > A.length path && A.all identity (A.zipWith matches path keys)
      | A.length seen >= 64 || A.elem name seen -> false
      | Just (AliasBody [] alias _ _ false) <- Map.lookup name defs ->
          let pending = A.cons name seen
              follow = force path pending
          in case alias of
            TTuple _ ts -> A.any follow ts
            TArray part -> follow part
            TNamed _ _ args | not (A.null args) -> A.any (follow <<< _.ty) args
            _ -> reads path pending keys alias
    _ -> false
  -- Checking a constrained parameter evaluates its conditional argument
  -- immediately. Comparing against a primitive can short-circuit without
  -- enumerating members. Structural comparison and keyof need those members.
  self (TNamed _ name _) = name == root
  self _ = false
  structural (TObject _) = true
  structural (TNamed _ _ _) = true
  structural _ = false
  constrained = case _ of
    TKeyOf t -> self t
    TConditional _ test bound _ _ ->
      (self test && structural bound && not (self bound)) || (self bound && not (self test))
    TUnion choices -> A.any constrained choices
    TIntersection choices -> A.any constrained choices
    _ -> false
  forcesBound p arg = not (inferred p.constraint) && constrained arg.ty
  error at name = [diagnostic at 4109 ("Type arguments for '" <> name <> "' circularly reference themselves.")]
  visit path at t = case t of
    TArray elem -> case eager false path elem of
      Just chain -> error at "Array" <> chain
      Nothing -> visit (A.snoc path (-1)) at elem
    TTuple info ts ->
      let child i = visit (A.snoc path i) (fromMaybe at (A.index info.starts i))
      in case A.findMap (eager false path) ts of
        Just chain -> A.cons (tupleErrorAt info at) chain
        Nothing -> A.concat (A.mapWithIndex child ts)
    TSlot _ _ _ _ item -> visit path at item
    TNamed pos name args | not (A.null args) ->
      let forced = A.findMap (eager false path <<< _.ty) args
      in case Map.lookup name defs of
        Just (AliasBody params _ _ _ true)
          | Just chain <- forced -> error pos name <> chain
          | A.any identity (A.zipWith forcesBound params args) -> error pos name
        Nothing | Just chain <- forced, Standard.collection name || A.elem name ["Array", "ReadonlyArray", "Promise", "PromiseLike"] -> error pos name <> chain
        Nothing | A.elem name ["Array", "ReadonlyArray"], [arg] <- args -> visit (A.snoc path (-1)) arg.at arg.ty
        Nothing | A.elem name ["Readonly", "Required", "Partial"], [arg] <- args -> visit path arg.at arg.ty
        _ -> []
    TUnion ts -> A.concatMap (visit path at) ts
    TIntersection ts -> A.concatMap (visit path at) ts
    _ -> []

aliasCycles :: Definitions -> Int -> String -> TypeArg -> Array Diagnostic
aliasCycles defs at name body@{ ty } =
  let reenters = case _ of
        TArray t -> reenters t
        t -> circular defs name t
      fields = case ty of
        TIndexed _ _ _ -> A.filter (reenters <<< _.ty) (projectedFields defs ty)
        _ -> []
      issue = diagnostic at 2456 ("Type alias '" <> name <> "' circularly references itself.")
  in if A.null fields && not (circular defs name ty) then argumentCycles defs issue name body
     else A.cons issue (map fieldCycle fields)

originalKey :: Definitions -> Type -> Type -> Boolean
originalKey defs (TNamed _ "NonNullable" [arg]) key =
  not (Map.member "NonNullable" defs) && isKeyOf defs arg.ty key
originalKey _ _ _ = false

-- A union exposes private or protected properties only if all of its
-- constituents share a declaration. An intersection can contribute more
-- than one declaration, including one inherited unchanged from a base.
conflictingMember :: Definitions -> String -> Array Type -> Boolean
conflictingMember defs name alternatives =
  let direct t = case resolve defs t of
        TObject fs -> A.fromFoldable (fieldNamed name fs)
        _ -> []
      declarations t = case resolve defs t of
        TIntersection parts -> A.concatMap direct parts
        other -> direct other
      groups = map declarations alternatives
      common f g = case f.kind, g.kind of
        ClassProperty a _ _, ClassProperty b _ _ -> a == b && f.at == g.at
        _, _ -> false
      shared f = A.all (A.any (common f)) groups
  in A.any (A.any (not <<< isPublic)) groups && not (A.any (A.any shared) groups)

indexedErrors :: Definitions -> Int -> Type -> Type -> Array Diagnostic
indexedErrors defs at base key =
  if isKeyOf defs base key || originalKey defs base key || filtered 0 key || mappedDomain base
    then [] else check (resolve defs key)
  where
  -- A mapping covers its input domain, even if it is only one part of
  -- an intersection. Key remapping can drop or replace these keys.
  mappedDomain (TMapped m) = inferred m.rename && sameType m.keys key
  mappedDomain (TIntersection parts) = A.any (case _ of
    TMapped m -> inferred m.rename && sameType m.keys key
    _ -> false) parts
  mappedDomain _ = false
  -- A distributive filter can return an input key or remove it. A
  -- conditional which introduces a different key still needs checking.
  -- Nested filters are safe only if every surviving arm returns the
  -- same input symbol. An inner infer can bind a different symbol with
  -- the same spelling, and then the proof no longer applies.
  kept binder = case _ of
    TNever -> true
    TNamed _ n [] -> n == binder
    TConditional _ _ test yes no ->
      not (A.any (\p -> p.name == binder) (inferences test)) && kept binder yes && kept binder no
    TUnion parts -> A.all (kept binder) parts
    _ -> false
  -- Projection through a mapped type can replace the mapped variable
  -- with its original keyof domain. Check all surviving branches of
  -- the value template, without expanding an arbitrary conditional alias.
  domain (TKeyOf owner) = sameType owner base
  domain _ = false
  subset TNever = true
  subset (TConditional "" _ test yes no) = A.null (inferences test) && subset yes && subset no
  subset (TUnion parts) = A.all subset parts
  subset t = domain t
  filtered depth k
    | depth >= 32 = false
    | domain k = true
    | otherwise = case apparent defs k of
        TConditional binder input test yes no | binder /= "" ->
          kept binder yes && kept binder no && not (A.any (\p -> p.name == binder) (inferences test)) &&
            (isKeyOf defs base input || filtered (depth + 1) input ||
              (case no of
                TNever -> domain test
                _ -> false))
        TConditional _ input (TInference _ name _) yes TNever ->
          kept name yes && (isKeyOf defs base input || filtered (depth + 1) input)
        TIntersection parts -> A.any (\part -> isKeyOf defs base part || filtered (depth + 1) part) parts
        t@(TConditional "" _ _ _ _) -> subset t
        _ -> false
  start = case base of
    TNamed pos _ _ -> pos
    _ -> at - 2
  generic t@(TNamed _ "NonNullable" [_]) = Conditional.pending defs t
  generic t = case resolve defs t of
    TNamed _ _ _ -> true
    TIndexed _ _ _ -> true
    _ -> false
  invalidIndex k = diagnostic start 2536 ("Type '" <> describeType k <> "' cannot be used to index type '" <> describeType base <> "'.")
  check k = case k of
    -- A projected optional property adds undefined to the key union.
    -- A generic lookup checks that entire union against one key domain.
    TUnion ts ->
      let part t = if isKeyOf defs base t || filtered 0 t then [] else check t
          problems = A.concatMap part ts
      in if not (A.null problems) && generic base && A.all (\d -> d.code == 2536) problems
         then [invalidIndex key] else problems
    _ | isAny k -> []
    _ | isAny (resolve defs base) && not (validKey k) && not (generic k) ->
      [diagnostic at 2538 ("Type '" <> describeType k <> "' cannot be used as an index type.")]
    _ | TTuple _ ts <- resolve defs base, Just issue <- tupleIndexError at base ts k -> [issue]
    TLiteral literal _ | TUnion parts <- resolve defs base, conflictingMember defs (unquote literal) parts ->
      [diagnostic at 2339 ("Property '" <> unquote literal <> "' does not exist on type '" <> describeType base <> "'.")]
    _ | Just _ <- project (resolve defs) (apparent defs (constraintSource defs base)) (apparent defs k) -> []
    _ | generic base, TTuple _ _ <- apparent defs base, Just _ <- tupleIndexName k -> []
    _ | generic base || generic k ->
      [invalidIndex k]
    _ | not (validKey k) -> [diagnostic at 2538 ("Type '" <> describeType k <> "' cannot be used as an index type.")]
    TLiteral literal _ ->
      [diagnostic at 2339 ("Property '" <> unquote literal <> "' does not exist on type '" <> describeType base <> "'.")]
    _ -> [diagnostic at 2537 ("Type '" <> describeType base <> "' has no matching index signature for type '" <> describeType k <> "'.")]

-- A conflict belongs to the local property or index signature. When
-- different bases contribute both sides it belongs to the derived type.
indexSignatureErrors :: Definitions -> Int -> Array Field -> Array { owner :: Int, field :: Field } -> Array Diagnostic
indexSignatureErrors defs at own inherited = A.concatMap inspect fields
  where
  fields = map (\field -> { owner: -1, field }) own <> inherited
  accepts k prop = case prop.kind of
    ComputedKey _ key@(TUnique _ _) -> indexAccepts k key
    _ -> isNamed prop && indexAccepts k (TLiteral (show prop.name) TString)
  location f = case f.kind of
    IndexKey _ _ -> f.at - 1
    _ -> f.at
  valid = case _ of
    TString -> true
    TNumber -> true
    TSymbol -> true
    TTemplate _ _ -> true
    TUnion ts -> A.all valid ts
    _ -> false
  literal = case _ of
    TLiteral _ _ -> true
    TNamed _ _ _ -> true
    TUnion ts -> A.any literal ts
    _ -> false
  inspect { owner, field: f } = case f.kind of
    IndexKey readonly key ->
      let k = resolve defs key
          errors = typeErrors defs key
          detail = " index type '" <> describeType f.ty <> "'."
          conflict { owner: source, field: prop }
            | owner >= 0 && owner == source = []
            | otherwise = compareField (if source < 0 then location prop else if owner < 0 then location f else at)
                (resolveField (resolve defs) prop)
          compareField pos prop = case prop.kind of
            IndexKey _ other | prop.at /= f.at && render (resolve defs other) == render k ->
              [diagnostic (f.at - 1) 2374 ("Duplicate index signature for type '" <> describeType k <> "'.")]
            IndexKey _ other | indexAccepts k (resolve defs other) && not (assignable defs prop.ty f.ty) ->
              [diagnostic pos 2413 ("'" <> describeType other <> "' index type '" <> describeType prop.ty <> "' is not assignable to '" <> describeType k <> "'" <> detail)]
            _ | accepts k prop ->
              let actual = optional prop.optional prop.ty
              in if assignable defs actual f.ty then []
                 else [diagnostic pos 2411 ("Property '" <> fieldLabel prop <> "' of type '" <> describeType actual <> "' is not assignable to '" <> describeType k <> "'" <> detail)]
            _ -> []
      in if owner >= 0 then A.concatMap conflict fields
         else if not (A.null errors) then errors
         else if literal k then [diagnostic f.at 1337 "An index signature parameter type cannot be a literal type or generic type. Consider using a mapped object type instead."]
         else if not (valid k) then [diagnostic f.at 1268 "An index signature parameter type must be 'string', 'number', 'symbol', or a template literal type."]
         -- TypeScript diagnoses an invalid key before a missing value type.
         else if inferred f.ty then [diagnostic (f.at - if readonly then 2 else 1) 1021 "An index signature must have a type annotation."]
         else A.concatMap conflict fields
    _ -> []

data KeyContext = InterfaceKey | TypeLiteralKey | ClassField | Method | AmbientMethod | MethodOverload

-- A computed name is an expression in the value namespace. Report an
-- unresolved reference at its use and an invalid key type on the brackets.
computedKeyErrors :: Definitions -> KeyContext -> Type -> Array Diagnostic
computedKeyErrors defs context (TQuery at root path) =
  let invalid = [diagnostic (at - 1) 2464 "A computed property name must be of type 'string', 'number', 'symbol', or 'any'."]
      target = queryTarget defs (resolve defs) at root path
      -- Literal keywords cannot name a declaration. A computed method
      -- implementation only needs the ordinary property-key type check.
      literal code where_ = [diagnostic (at - 1) code ("A computed property name in " <> where_ <>
        " must refer to an expression whose type is a literal type or a 'unique symbol' type.")]
      syntax = case context of
        InterfaceKey -> literal 1169 "an interface"
        TypeLiteralKey -> literal 1170 "a type literal"
        ClassField -> [diagnostic (at - 1) 1166 "A computed property name in a class property declaration must have a simple literal type or a 'unique symbol' type."]
        MethodOverload -> literal 1168 "a method overload"
        AmbientMethod -> literal 1165 "an ambient context"
        Method -> []
  in if A.null path && A.elem root ["null", "true", "false"] then syntax <> invalid
     else if not (A.null target.errors) then target.errors
     else if assignable defs (apparent defs target.ty) (TUnion [TString, TNumber, TSymbol]) then []
     else invalid
computedKeyErrors _ _ _ = []

objectMemberErrors :: Definitions -> KeyContext -> Array Field -> Array Diagnostic
objectMemberErrors defs context fs = namedFieldErrors defs fs <> A.concatMap check fs
  where
  check f =
    let keyErrors = case f.kind of
          AccessorKey a | a.getter && not (sameType a.write f.ty) -> typeErrors defs a.write
          ComputedMethod key -> computedKeyErrors defs context key
          ComputedKey _ key -> computedKeyErrors defs context key
          _ -> []
    in keyErrors <> annotationCycle defs f <> typeErrors defs f.ty

-- A guard is a promise about one input, so it may only refine the
-- declared parameter type. "this" instead denotes the call receiver.
returnErrors :: Definitions -> Array Param -> Type -> Array Diagnostic
returnErrors defs ps result = case result of
  TPredicate at name i _ target ->
    let nested p = case p.pattern of
          Just pattern -> A.any (\b -> b.name == name) (bindings pattern)
          Nothing -> false
        local = if name == "this" then Map.insert "this" (Parameter TUnknown) defs else defs
        errors = typeErrors local target
        subject = case A.index (runtimeParameters ps) i of
          _ | name == "this" -> []
          Just p | p.rest -> [diagnostic at 1229 "A type predicate cannot reference a rest parameter."]
          Just p ->
            let param = optional p.optional p.ty
            in if inferred target || not (A.null errors) || assignable defs target param then []
               else [diagnostic (at + 2) 2677 ("A type predicate's type must be assignable to its parameter's type.\n  Type '" <>
                      render target <> "' is not assignable to type '" <> describeType param <> "'.")]
          Nothing | A.any nested ps -> [diagnostic at 1230 ("A type predicate cannot reference element '" <> name <> "' in a binding pattern.")]
          Nothing -> [diagnostic at 1225 ("Cannot find parameter '" <> name <> "'.")]
    in subject <> errors
  _ -> typeErrors defs result

tupleError :: Int -> Diagnostic
tupleError at = diagnostic at 2799 "Type produces a tuple type that is too large to represent."

-- A spread in an alias body may become concrete only at a use site.
-- Avoid forcing unrelated declarations while checking argument lists.
variadicResult :: Type -> Boolean
variadicResult = case _ of
  TTuple _ slots -> A.any restSlot slots
  TConditional _ _ _ yes no -> variadicResult yes || variadicResult no
  TNamed _ _ args -> A.any (variadicResult <<< _.ty) args
  _ -> false

-- Keep the constraints acquired in the true branch scoped to that branch.
trueBranch :: Definitions -> Type -> Type -> Array TypeParam -> Definitions
-- A singleton tuple prevents distribution without losing the tested
-- relation of its elements. Optional and rest slots are not equivalent.
trueBranch defs (TTuple {readonly: false} [probe@(TNamed _ _ [])])
    (TTuple {readonly: false} [bound]) names = case bound of
  TSlot _ _ _ _ _ -> parameters defs names
  _ -> trueBranch defs probe bound names
trueBranch defs probe bound names = parameters narrowed names
  where
  narrowed = case probe of
    TNamed _ n [] | Just (Parameter prior) <- Map.lookup n defs, A.null names, not (sameType probe bound) ->
      let tested = if inferred prior then bound else TIntersection [prior, bound]
      in Map.insert n (Parameter tested) defs
    TIndexed at (TNamed _ n []) (TLiteral raw TString)
      | Just (Parameter prior) <- Map.lookup n defs, A.null names ->
          let refined = TObject [{ at, numeric: false, kind: NamedKey, name: unquote raw, ty: bound, optional: false }]
              tested = if inferred prior then refined else TIntersection [prior, refined]
          in Map.insert n (Parameter tested) defs
    _ -> defs

-- Check deferred conditionals against a fixed primitive or array bound.
-- A recursive call may change all its arguments. Prove the bound once
-- for the declaration's parameter domain before closing a recursive edge.
deferredBound :: Definitions -> Type -> Type -> Boolean
deferredBound defs source target =
  let closed = case _ of
        TString -> true
        TNumber -> true
        TBoolean -> true
        TSymbol -> true
        TAny -> true
        TUnknown -> true
        TUnion parts -> A.all closed parts
        TArray t -> closed t
        TReadonlyArray t -> closed t
        _ -> false
      expected = resolve defs target
  in closed expected && check 0 [] defs source expected
  where
  check depth path scope item expected
    | depth > 32 = false
    | otherwise =
        let next = check (depth + 1) path
            part t = next scope t expected
            rest element slot = case slot of
              TSlot _ _ _ true items -> next scope items (TReadonlyArray element)
              _ -> assignable scope (slotType slot) element
            tuple slots element = isAny element || A.all (rest element) slots
            branch t = case t, expected of
              TNever, _ -> true
              TTupleOverflow, _ -> true
              TTuple { readonly: false } slots, TArray element -> tuple slots element
              TTuple _ slots, TReadonlyArray element -> tuple slots element
              TConditional binder probe bound yes no, _ ->
                let subst = if binder == "" then identity else substitute (Map.singleton binder probe)
                    local = trueBranch scope probe bound (inferences bound)
                    guaranteed = case probe of
                      TNamed _ n [] | Just (Parameter prior) <- Map.lookup n scope
                        , not (isAny prior), A.null (inferences bound) -> assignable scope prior bound
                      _ -> false
                in next local (subst yes) expected && (guaranteed || part (subst no))
              TUnion ts, _ -> A.all part ts
              TIntersection ts, _ -> A.any part ts
              TMapped m, TReadonlyArray TAny | inferred m.rename, TKeyOf owner <- m.keys -> part owner
              TMapped m, TArray element | inferred m.rename, TKeyOf owner <- m.keys
                , m.readonly == "" || m.readonly == "-readonly" ->
                  let source = if m.readonly == "" then TArray TAny else TReadonlyArray TAny
                      value = optional (mappedOptional m.optional false) m.value
                  in not (isAny (apparent scope owner)) && next scope owner source && (isAny element ||
                       (not (Conditional.pending (Map.insert m.name (Parameter m.keys) scope) value) &&
                        assignable scope value element))
              TInference _ _ _, TReadonlyArray TAny -> true
              TIndexed _ _ _, _ -> assignable scope (constraintSource scope t) expected
              _, _ -> assignable scope t expected
        in case item of
          TNamed _ name _ | Just (AliasBody ps body@(TConditional _ _ _ _ _) _ _ _) <- Map.lookup name scope
            , Conditional.pending scope item ->
              let visited node = node.name == name && sameType node.expected expected
              in A.any visited path ||
                check (depth + 1) (A.cons {name, expected} path) (parameters scope ps) body expected
          TConditional _ _ _ _ _ -> branch item
          TTuple _ _ -> branch item
          _ -> branch (apparent scope item)

-- A recursive mapped member is lazy until a concrete property is read.
-- Array elements and tuple slots are instantiated with the property.
-- A nested object or call signature instead defers its member types.
mappedCycles :: Definitions -> Int -> String -> Array TypeParam -> Array TypeArg -> Type -> Array Diagnostic
mappedCycles defs at name params args body =
  let projections parts = if A.any (case _ of
        TIndexed _ (TMapped _) _ -> true
        _ -> false) parts then A.concatMap eager parts else []
      eager (TIndexed _ (TMapped m) domain)
        | inferred m.rename, sameType domain m.keys =
          let table = instantiate params (map _.ty args)
              unchanged p a = case a.ty of
                TNamed _ n [] -> (n == p.name && n /= m.name) || (n == m.name && sameType domain (TNamed 0 p.name []))
                _ -> false
              reenters = case _ of
                TNamed _ self actual | self == name -> A.length actual == A.length params &&
                  A.all identity (A.zipWith unchanged params actual)
                TNamed _ n actual | not (Map.member n defs) &&
                  (Standard.collection n || A.elem n ["Array", "ReadonlyArray", "Promise", "PromiseLike"]) ->
                    A.any (reenters <<< _.ty) actual
                TArray t -> reenters t
                TReadonlyArray t -> reenters t
                TTuple _ slots -> A.any (reenters <<< slotType) slots
                TUnion ts -> A.any reenters ts
                TIntersection ts -> A.any reenters ts
                _ -> false
              report (TLiteral raw _) =
                [diagnostic at 2615 ("Type of property '" <> unquote raw <>
                  "' circularly references itself in mapped type '" <> describeType (substitute table (TMapped m)) <> "'.")]
              report _ = []
          in if not (reenters m.value) then []
             else case resolve defs (substitute table domain) of
               TUnion keys -> A.concatMap report keys
               key -> report key
      eager _ = []
  in case body of
    TUnion parts -> projections parts
    TIntersection parts -> projections parts
    _ -> eager body

typeErrors :: Definitions -> Type -> Array Diagnostic
typeErrors defs ty = validateType Nothing defs ty

validateType :: Evidence -> Definitions -> Type -> Array Diagnostic
validateType proof defs ty = case ty of
  TNamed at "this" [] | not (Map.member "this" defs) ->
    [diagnostic at 2526 "A 'this' type is available only in a non-static member of a class or interface."]
  TNamed at name args ->
    let arity ps
          | A.length args >= minimumArity ps && A.length args <= A.length ps = checkArguments proof defs ps args
          | A.null ps = [ diagnostic at 2315 ("Type '" <> name <> "' is not generic.") ]
          | minimumArity ps < A.length ps =
              [ diagnostic at 2707 ("Generic type '" <> name <> "' requires between " <> show (minimumArity ps)
                  <> " and " <> show (A.length ps) <> " type arguments.") ]
          | otherwise = [ diagnostic at 2314 ("Generic type '" <> name <> renderParams (map _.name ps) <> "' requires " <> show (A.length ps) <> " type argument(s).") ]
        asNamespace = [fromMaybe (diagnostic at 2709 ("Cannot use namespace '" <> name <> "' as a type."))
          (missingImportMember at name)]
        missing _ =
          let parts = split (Pattern ".") name
          in if unresolved parts then []
             else if A.length parts > 1 then [Qualified.missing defs at name]
             else if Map.member ("@aliasValue#" <> name) defs then
               [diagnostic at 2749 ("'" <> name <> "' refers to a value, but is being used as a type here. Did you mean 'typeof " <> name <> "'?")]
             else [unknownName at name]
        unresolved parts = case A.head parts >>= (flip Map.lookup defs) of
          Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) -> true
          _ -> false
        errors = case lookupType defs name of
          Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) -> []
          Just (AliasBody _ (TNamed _ "@namespace" [_]) _ _ _) -> [Qualified.missing defs at name]
          Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) -> asNamespace
          Just (Parameter _) -> arity []
          Just StaticParameter -> [diagnostic at 2302 "Static members cannot reference class type parameters."]
          Just (AliasBody ps body _ _ _) ->
            let issues = arity ps
            in if not (A.null issues) || A.null ps then issues
               else if variadicResult body && tupleTooLarge defs ty then [tupleError at]
               else mappedCycles defs at name ps args body
          Nothing
            -- A module without a qualifier in type position may
            -- refer to a type contributed by an export assignment.
            -- Diagnose the wrong symbol space only after linking.
            | CU.take 7 name == "import(" && CU.takeRight 1 name == ")" ->
                [diagnostic at 1340 "Module does not refer to a type, but is used as a type here."]
            | Just error <- missingImportMember at name -> [error]
            | Map.member ("@namespace#" <> name) defs -> asNamespace
            | name == "InstanceType" || name == "ConstructorParameters" -> case args of
                [arg] -> case instanceResult (apparent defs) (constraintSource defs arg.ty) of
                  Just _ -> []
                  Nothing -> [diagnostic arg.at 2344 ("Type '" <> describeType arg.ty <> "' does not satisfy the constraint 'abstract new (...args: any) => any'.")]
                _ -> arity [typeParam (-1) "T"]
            | name == "ReturnType" || name == "Parameters" -> case args of
                [arg] -> case functionResult (apparent defs) (constraintSource defs arg.ty) of
                  Just _ -> []
                  Nothing -> [diagnostic arg.at 2344 ("Type '" <> describeType arg.ty <> "' does not satisfy the constraint '(...args: any) => any'.")]
                _ -> arity [typeParam (-1) "T"]
            | A.elem name ["Uppercase", "Lowercase", "Capitalize", "Uncapitalize"] ->
                arity [(typeParam (-1) "S") { constraint = TString }]
            | name == "Extract" || name == "Exclude" -> arity [typeParam (-1) "T", typeParam (-1) "U"]
            | name == "Partial" || name == "Required" || name == "NonNullable" || name == "Readonly" || name == "NoInfer" -> arity [typeParam (-1) "T"]
            | name == "Pick" || name == "Omit" || name == "Record" ->
                let keyBound = TUnion [TString, TNumber, TSymbol]
                    key bound = (typeParam (-1) "K") { constraint = bound }
                    t = typeParam (-1) "T"
                in case name of
                  "Record" -> arity [key keyBound, t]
                  "Omit" -> arity [t, key keyBound]
                  _ -> arity [t, key (TKeyOf (TNamed (-1) "T" []))]
            | Standard.typeArity name == 2 -> arity [typeParam (-1) "K", typeParam (-1) "V"]
            | Standard.typeArity name == 1 -> arity [typeParam (-1) "T"]
            | TypedArrays.generic name -> arity [TypedArrays.parameter name]
            | Iterators.generic name -> arity (Iterators.parameters name)
            | Library.owner name -> arity []
            | A.elem name ["Array", "ReadonlyArray", "Promise", "PromiseLike", "Awaited"] -> arity [typeParam (-1) "T"]
            | otherwise -> case qualified defs name of
                Just _ -> arity []
                Nothing -> missing unit
    in errors <> A.concatMap (inspect <<< _.ty) args
  TInstantiation target args ->
    let value = resolve defs target
        signatures = (specialize value args).candidates
        checks = map (\ps -> argumentErrors defs ps args) signatures
        issues = case A.head args, A.head checks of
          Just a, Nothing | not (isAny value) -> [diagnostic a.at 2635 ("Type '" <> describeType value <> "' has no signatures for which the type argument list is applicable.")]
          _, Just es | not (A.any A.null checks) -> es
          _, _ -> []
    in inspect target <> A.concatMap (inspect <<< _.ty) args <> issues
  TQuery at root path ->
    let reported = (queryTarget defs (resolve defs) at root path).errors
        issues = case reported of
          [issue] | issue.code == 2693 || issue.code == 2708
                  , Just error <- missingImportMember at root -> [error]
          _ -> reported
    in case Map.lookup (queryKey root) defs of
      Just (AliasBody _ _ _ level _) | level < 0 && Map.member ("@umd#" <> root) defs -> A.cons (umdAccess at root) issues
      Just (AliasBody _ _ site _ _) -> Implicit.read defs site at root <> issues
      _ -> issues
  TConditional _ probe bound yes no ->
    let names = inferences bound
        pattern = if A.null names then bound else Conditional.replaceInferences (\_ _ t -> if inferred t then TAny else t) bound
        inner = trueBranch defs probe bound names
        fact = case probe of
          TNamed _ _ [] -> Nothing
          _ | A.null names && Conditional.pending defs probe -> Just { probe, bound }
          _ -> Nothing
    in inspect probe <> inspect pattern <> A.concatMap (inspect <<< _.constraint) names
       <> validateType fact inner yes <> inspect no
  TInference at _ _ -> [diagnostic at 1338 "'infer' declarations are only permitted in the 'extends' clause of a conditional type."]
  TMapped m ->
    let inner = Map.insert m.name (Parameter m.keys) defs
        renamed = not (inferred m.rename)
        key = if renamed then m.rename else m.keys
        at = if renamed then m.renameAt else m.at + 2
        check depth branch scope t
          | depth > 64 = false
          | otherwise = case apparent scope (constraintSource scope t) of
              TUnion choices -> A.all (check (depth + 1) branch scope) choices
              -- Narrowing a key in a conditional branch intersects its
              -- original domain with the additional bound.
              TIntersection parts | branch -> A.any (check (depth + 1) branch scope) parts
              TConditional _ probe bound yes no ->
                check (depth + 1) true (trueBranch scope probe bound (inferences bound)) yes &&
                  check (depth + 1) true scope no
              TEnumMember _ _ _ _ -> true
              t1 -> validKey t1
        errors = if check 0 false (if renamed then inner else defs) key then [] else
          [diagnostic at 2322 ("Type '" <> describeType key <> "' is not assignable to type 'string | number | symbol'.")]
        local = validateType (unbind [m.name] proof) inner
    in inspect m.keys <> errors <> local m.rename <> local m.value
  TKeyOf t -> inspect t
  TIndexed at base key -> inspect base <> inspect key <> indexedErrors defs at base key
  TTemplate _ ps ->
    -- Count choices before building strings. Saturation prevents integer
    -- overflow, and a later never still makes the entire product empty.
    let product count part =
          let choices = case resolve defs part.ty of
                TUnion ts -> A.length ts
                TBoolean -> 2
                TNever -> 0
                _ -> 1
          in if choices > 0 && count > 99999 / choices then 100000 else count * choices
        limit = case A.head ps of
          Just p | foldl product 1 ps >= 100000 ->
            [diagnostic p.headAt 2590 "Expression produces a union type that is too complex to represent."]
          _ -> []
    in A.concatMap (inspect <<< _.ty) ps <> limit
  TSlot _ _ _ _ t -> inspect t
  TTuple _ ts ->
    let visit state slot = case slot of
          TSlot pos _ opt true t ->
            let at = pos.at
                actual = resolveTupleOperand defs t
                count = case actual of
                  TTuple _ items -> A.length items
                  _ -> 1
                overflow = case actual of
                  TTuple _ _ -> tupleOverflow state.count count
                  _ -> false
                -- Only concrete arrays and tuples containing an ordinary
                -- rest count towards the one-rest-element grammar rule.
                unbounded = case actual of
                  TArray _ -> true
                  TReadonlyArray _ -> true
                  TTuple _ items -> A.any restSlot items
                  _ -> false
                valid = case actual of
                  TTupleOverflow -> true
                  TTuple _ _ -> true
                  TArray _ -> true
                  TReadonlyArray _ -> true
                  TConditional _ _ _ _ _ -> deferredBound defs t (TReadonlyArray TAny)
                  other -> deferredBound defs other (TReadonlyArray TAny)
                issue
                  | overflow = [tupleError pos.start]
                  | opt || not valid = [diagnostic at 2574 "A rest element type must be an array type."]
                  | state.spread && unbounded = [diagnostic at 1265 "A rest element cannot follow another rest element."]
                  | otherwise = []
                nested d = if d.code == 2799 then d { at = pos.start } else d
            in { count: state.count + count, spread: state.spread || unbounded, errors: state.errors <> issue <> map nested (inspect t) }
          t -> state { count = state.count + 1, errors = state.errors <> inspect t }
    in (foldl visit { count: 0, spread: false, errors: [] } ts).errors
  TReadonlyArray t -> inspect t
  TArray t -> inspect t
  TUnion ts -> A.concatMap inspect ts
  TIntersection ts -> A.concatMap inspect ts
  TObject [{ kind: ConstructorTypeKey _, ty: signature }] -> inspect signature
  TObject fs ->
    -- Nested object literals introduce a separate instance scope.
    let local = if Map.member "this" defs then Map.delete "this" defs else defs
    in objectMemberErrors local TypeLiteralKey fs <> indexSignatureErrors local 0 fs []
  TFunction names ps result ->
    let add scope p = Map.insert (queryKey p.name) (AliasBody [] (optional p.optional p.ty) p.at 0 false) scope
        local = foldl add (parameters defs names) ps
        nested = case proof of
          Nothing -> typeErrors local
          _ -> validateType (unbind (map _.name names) proof) local
        argument p =
          let rest = if not p.rest then [] else
                let invalid = diagnostic p.at 2370 "A rest parameter must be of an array type."
                    optionalRest = diagnostic (p.at + 2) 1047 "A rest parameter cannot be optional."
                -- A deferred generic may still reduce to a tuple when
                -- instantiated. Report only known non-array primitives.
                in if p.optional then [invalid, optionalRest] else case apparent local p.ty of
                  TNumber -> [invalid]
                  TString -> [invalid]
                  TBoolean -> [invalid]
                  TSymbol -> [invalid]
                  TUnknown -> [invalid]
                  TNull -> [invalid]
                  TUndefined -> [invalid]
                  TVoid -> [invalid]
                  TLiteral _ _ -> [invalid]
                  _ -> []
          in rest <> nested p.ty
        output = case result of
          TPredicate _ _ _ _ _ -> returnErrors local ps result
          _ -> nested result
    in parameterErrors defs names <> A.concatMap argument ps <> output
  _ -> []
  where
  inspect = validateType proof defs
