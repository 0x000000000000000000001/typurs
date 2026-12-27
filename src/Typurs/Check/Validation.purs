module Typurs.Check.Validation (constraintSource, deferredBound, ambientReferenceErrors, varianceErrors, typeErrors, typeErrorsNoSuggest, returnErrors, returnErrorsNoSuggest, KeyContext(..), computedKeyErrors, objectMemberErrors, indexSignatureErrors, declarationParameters, mergedDeclarationParams, validateParameters, parameterErrors, argumentErrors, checkInstantiation, aliasCycles, indexedErrors, complexKeyErrors, hasNamedArityError, hasUnknownNamed) where

import Prelude
import Typurs.Check.Implicit as Implicit
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Traversable (traverse)
import Typurs.Check.Bindings (namedFieldErrors, fieldLabel, sameDeclarationType)
import Typurs.Check.Conditional as Conditional
import Typurs.Check.Qualified as Qualified
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.ExportSuggestion as Suggestion
import Typurs.Memo (reuseMapKeyObserved, reuseRelation, reuseTypeFlag)
import Typurs.Check.Relation (assignable, constraintError)
import Typurs.Check.Structural (conditionalUpper) as Structural
import Typurs.Check.Standard as Standard
import Typurs.Check.Template as Template
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Web as Web
import Typurs.Check.Types
import Typurs.Pattern (bindings)
import Typurs.Syntax (Expr(..), FieldKind(..), Field, Param, Diagnostic, Type(..), TypeParam, TypeArg, typeParam)

-- A syntactically valid ambient member access must denote an enum value.
-- A union of some members is not itself the declared enum type.
ambientReferenceErrors :: Definitions -> Expr -> Type -> Array Diagnostic
ambientReferenceErrors defs expr ty = case expr of
  Member _ _ _ -> validate unit
  Index _ _ _ -> validate unit
  _ -> []
  where
  enumLike t = case t of
    TEnumMember _ _ _ _ -> true
    TUnion ts | Just (TEnumMember owner _ _ _) <- A.head ts ->
      case resolve defs (TNamed (-1) owner []) of
        TUnion members -> A.length ts == A.length members && A.all (\m -> A.any (sameType m) ts) members
        _ -> false
    _ -> false
  validate _ = if enumLike (resolve defs ty) then [] else
    [diagnostic (first expr) 1254 "A 'const' initializer in an ambient context must be a string or numeric literal or literal enum reference."]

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
  go depth t@(TIndexed _ owner key) | depth < 64
    , Just direct <- project (apparent defs) (apparent defs (go (depth + 1) owner)) (apparent defs key)
    , Just refined <- recursive t direct = refined
  go depth t@(TNamed _ "NonNullable" [arg])
    | depth < 64, isBuiltinDef defs "NonNullable" =
        let stripNull d u
              | d >= 8 = u
              | otherwise = case resolve defs u of
                  TNull -> TNever
                  TUndefined -> TNever
                  TUnion parts -> union (map (stripNull (d + 1)) parts)
                  other -> other
        in case stripNull 0 (apparent defs (go (depth + 1) arg.ty)) of
          TNever -> t
          cleaned -> cleaned
  go depth t = case apparent defs t of
    TConditional binder probe test yes TNever
      | depth < 64, binder /= "", sameArgument (substitute (Map.singleton binder probe) yes) probe ->
        go (depth + 1) test
    TIndexed _ owner key | depth < 64 ->
      let expand = apparent defs
          source = constrainMapped (go (depth + 1)) (expand (go (depth + 1) owner))
          -- A concrete source can supply the keys of its constraint.
          -- A deferred mapped type has no enumerable members yet.
          -- keyof the nullable source remains safe after removing null.
          -- A named object may acquire extra keys in a subtype. Only
          -- a string index signature covers arbitrary property names.
          indexer f = case f.kind of
            IndexKey _ domain -> indexAccepts (expand domain) TString
            _ -> false
          index = case source of
            TObject _ | isKeyOf defs owner key, not (originalKey defs owner key) -> keyType expand source
            TObject fields | A.any indexer fields, originalKey defs owner key -> keyType expand source
            _ -> expand (go (depth + 1) key)
          -- An intersection of keys is a subset of each constituent.
          -- A projection valid for one complete domain bounds the read.
          read = case project expand source (expand key) of
            Just direct -> Just direct
            Nothing -> case index of
              TIntersection parts -> A.head (A.mapMaybe (project expand source <<< expand) parts)
              _ -> project expand source index
      in case read of
        Just result -> fromMaybe result (recursive t result)
        Nothing -> t
    _ -> t

constrainMapped :: (Type -> Type) -> Type -> Type
constrainMapped step = case _ of
  TMapped m -> TMapped (m { keys = step m.keys })
  TIntersection parts -> TIntersection (map (constrainMapped step) parts)
  other -> other

argumentErrors :: Definitions -> Array TypeParam -> Array TypeArg -> Array Diagnostic
argumentErrors = checkArguments []

-- The true arm can use the tested constraint on the exact expression it
-- tested. T[K] and T[L] are distinct even when both keys extend keyof T.
type Fact = { probe :: Type, bound :: Type }
type Evidence = Array Fact

sameProbe :: Type -> Type -> Boolean
sameProbe left right = case left, right of
  TIndexed _ owner key, TIndexed _ base index -> sameProbe owner base && sameProbe key index
  TTuple a xs, TTuple b ys -> a.readonly == b.readonly && A.length xs == A.length ys &&
    A.all identity (A.zipWith sameProbe xs ys)
  _, _ -> sameArgument left right

-- A fresh binder shadows the tested type or its constraint.
unbind :: Array String -> Evidence -> Evidence
unbind names proof | not (A.null names) && not (A.null proof) =
  let shadow name = if A.elem name names then Just TUnknown else Nothing
      mentions (TObject fields) = A.any (\f -> not (isNamed f) || mentions f.ty) fields
      mentions t = needsSubstitution shadow t
  in A.filter (\fact -> not (mentions fact.probe || mentions fact.bound)) proof
unbind _ proof = proof

-- An extends test supplies an upper bound only for the exact expression
-- tested, and only while its binders are still in scope.
established :: Evidence -> Definitions -> Type -> Type -> Boolean
established proof defs t bound =
  A.any (\fact -> sameProbe fact.probe t && assignable defs fact.bound bound) proof

applyFacts :: Evidence -> Type -> Type
applyFacts proof ty
  | A.null proof = ty
  | otherwise = go ty
  where
  go t = case A.find (\fact -> sameProbe fact.probe t) proof of
    Just fact -> fact.bound
    Nothing -> case t of
      TIndexed at b k -> TIndexed at (go b) (go k)
      TKeyOf inner -> TKeyOf (go inner)
      TArray inner -> TArray (go inner)
      TReadonlyArray inner -> TReadonlyArray (go inner)
      TUnion ts -> TUnion (map go ts)
      TIntersection ts -> TIntersection (map go ts)
      _ -> t

checkArguments :: Evidence -> Definitions -> Array TypeParam -> Array TypeArg -> Array Diagnostic
checkArguments proof defs params args
  | A.null args || A.all (inferred <<< _.constraint) params = []
  | otherwise =
      let table = instantiate params (map _.ty args)
          check p arg
            | inferred p.constraint = []
            | otherwise =
                let bound = substitute table p.constraint
                    rewritten = applyFacts proof arg.ty
                in if established proof defs arg.ty bound
                     || (not (sameType rewritten arg.ty) && assignable defs rewritten bound)
                     || assignable defs arg.ty bound || (case arg.ty of
                     TIndexed _ _ _ -> assignable defs (constraintSource defs arg.ty) bound
                     -- A narrowed parameter retains its original bound. Either
                     -- constituent can establish the entire required constraint.
                     TNamed _ n [] | Just (Parameter (TIntersection parts)) <- Map.lookup n defs
                       , A.any (\part -> assignable defs part bound) parts -> true
                     TNamed _ n [] | Just (Parameter _) <- Map.lookup n defs ->
                       assignable defs (constraintSource defs arg.ty) bound
                     TNamed _ _ _ | projection@(TIndexed _ _ _) <- resolve defs arg.ty ->
                       assignable defs (constraintSource defs projection) bound
                     _ -> deferredBound defs arg.ty bound) then [] else [constraintError defs arg.at arg.ty bound]
      in A.concat (A.zipWith check params args)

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
    TMapped m -> go path m.keys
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
mergedDeclarationParams :: Definitions -> String -> Array TypeParam -> Array TypeParam
mergedDeclarationParams outer name declared =
  let inherit shared i p = case A.index shared i of
        Just merged | merged.name == p.name ->
          p { constraint = merged.constraint, defaultType = merged.defaultType }
        _ -> p
  in if A.null declared then declared else case Map.lookup name outer of
       Just (AliasBody shared _ _ _ true) -> A.mapWithIndex (inherit shared) declared
       _ -> declared

declarationParameters :: Definitions -> String -> Array TypeParam -> { params :: Array TypeParam, errors :: Array Diagnostic }
declarationParameters outer name declared =
  let params = mergedDeclarationParams outer name declared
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
            mappedCycles = case p.constraint of
              TMapped m | recursive && cycle defs p.name m.keys ->
                [diagnostic (m.at + 2) 2313 ("Type parameter '" <> m.name <> "' has a circular constraint.")]
              _ -> []
            bound = if recursive then [diagnostic p.constraintAt 2313 ("Type parameter '" <> p.name <> "' has a circular constraint.")] <> mappedCycles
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
                      TMapped m | A.null invalid, Mapped.preservesKeys m, not (mappedOptional m.optional false)
                        , TKeyOf owner <- m.keys
                        , Just uniform <- Mapped.uniformIndex defs (resolve defs) constraint
                        , TKeyOf source <- uniform.keys, sameProbe source owner ->
                          -- Check the value for an arbitrary key. The fresh
                          -- name must not hide an outer constraint variable.
                          let fresh = "#mappedDefault" <> show m.at
                              inner = Map.insert fresh (Parameter m.keys) defs
                              value = substitute (Map.singleton m.name (TNamed m.at fresh [])) m.value
                              target = resolve defs uniform.value
                          in assignable inner value uniform.value || case value of
                            TNamed _ name _ | closedBound target
                              , Just (AliasBody ps body@(TObject _) _ _ _) <- Map.lookup name defs ->
                                assignable (parameters defs ps) body target
                            _ -> false
                      _ -> false
                in if not (A.null forward) then forward
                   else if recursive || inferred symbol.constraint || satisfies then invalid
                   else invalid <> [constraintError defs p.defaultAt symbol.defaultType constraint]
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
        obj@(TObject fs) -> A.fromFoldable (fieldNamedObj obj name fs)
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
  let privateOnParam = case resolve defs key of
        TLiteral raw _ ->
          let prop = unquote raw
              hasRestricted t = case apparent defs t of
                obj@(TObject fs) -> case fieldNamedObj obj prop fs of
                  Just { kind: ClassProperty _ vis _ } | vis == "private" || vis == "protected" -> true
                  _ -> false
                TUnion arms -> A.any hasRestricted arms
                _ -> false
              impossibleInter (TIntersection parts) =
                let privOwners p = case apparent defs p of
                      obj@(TObject fs) -> case fieldNamedObj obj prop fs of
                        Just { kind: ClassProperty owner "private" _ } -> [owner]
                        _ -> []
                      _ -> []
                    owners = A.nub (A.concatMap privOwners parts)
                in A.length owners > 1
              impossibleInter _ = false
              paramPrivate t = case t of
                TNamed _ name [] | Just (Parameter bound) <- Map.lookup name defs ->
                  not (impossibleInter (resolve defs bound)) && hasRestricted bound
                TUnion arms -> A.any paramPrivate arms
                _ -> false
          in if paramPrivate base then Just [diagnostic start 4105 ("Private or protected member '" <> prop <> "' cannot be accessed on a type parameter.")]
             else Nothing
        _ -> Nothing
  in case privateOnParam of
    Just errs -> errs
    Nothing ->
      if covers base || filtered 0 key || mappedDomain base
        then [] else check (resolve defs key)
  where
  start = case base of
    TNamed pos _ _ -> pos
    TUnion arms -> case A.head arms of
      Just (TNamed pos _ _) -> pos - 1
      _ -> at - 2
    _ -> at - 2
  -- keyof (A & B) includes the keys of either constituent.
  covers owner@(TIntersection parts) = A.any covers parts || isKeyOf defs owner key
  covers owner = isKeyOf defs owner key || originalKey defs owner key
  -- A mapping covers its input domain, even if it is only one part of
  -- an intersection. Key remapping can drop or replace these keys.
  mappedDomain (TMapped m)
    | inferred m.rename = sameType m.keys key
    -- A constant remapping fixes the new domain independently of
    -- the source key, which can still be generic.
    -- Once the source is concrete it may have no keys at all. In
    -- that case only its resolved members can establish the read.
    | TMapped _ <- resolve defs (TMapped m) =
        not (mayReferTo (_ == m.name) m.rename)
        && assignable defs key m.rename
    | otherwise = false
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
  sameAlias d a b
    | sameType a b = true
    | d >= 8 = false
    | otherwise = case a, b of
        TNamed _ x [], TNamed _ y [] ->
          let follow n = case Map.lookup n defs of
                Just (AliasBody [] (TNamed at next []) _ _ _) | at /= -2 -> next
                _ -> n
              x' = follow x
              y' = follow y
          in x' == y' || ((x' /= x || y' /= y) && sameAlias (d + 1) (TNamed (-1) x' []) (TNamed (-1) y' []))
        _, _ -> false
  domain (TKeyOf owner) = sameAlias 0 owner base
  domain _ = false
  filtered depth k
    | depth >= 32 = false
    | domain k = true
    | otherwise = case apparent defs k of
        TNever -> true
        TKeyOf owner ->
          assignable defs base owner || case Mapped.filteredKeyDomain resolve apparent defs owner of
            Just dom -> isKeyOf defs base dom || filtered (depth + 1) dom
            Nothing -> false
        TConditional binder input test yes no | binder /= "" ->
          (kept binder yes && kept binder no && not (A.any (\p -> p.name == binder) (inferences test)) &&
            (isKeyOf defs base input || filtered (depth + 1) input ||
              (case no of
                TNever -> domain test
                _ -> false)))
          || (A.null (inferences test) && filtered (depth + 1) yes && filtered (depth + 1) no)
        TConditional _ input (TInference _ name _) yes TNever ->
          kept name yes && (isKeyOf defs base input || filtered (depth + 1) input)
        TIntersection parts -> A.any (\part -> isKeyOf defs base part || filtered (depth + 1) part) parts
        TConditional "" _ test yes no -> A.null (inferences test) && filtered (depth + 1) yes && filtered (depth + 1) no
        t@(TIndexed _ owner index) | bounded owner index
          , bound <- constraintSource defs t, not (sameProbe t bound) ->
          filtered (depth + 1) bound
        TUnion parts -> A.all (filtered (depth + 1)) parts
        lit@(TLiteral _ _) | depth > 0 -> A.null (check lit)
        _ -> false
  -- Extra properties can appear on a generic subtype. A numeric
  -- sequence index or an explicit index signature bounds every read.
  bounded owner index = case apparent defs owner of
    TTuple _ _ -> numeric
    TArray _ -> numeric
    TReadonlyArray _ -> numeric
    TObject fs -> A.any dictionary fs
    _ -> false
    where
    numeric = case apparent defs index of
      TNumber -> true
      _ -> false
    dictionary f = case f.kind of
      IndexKey _ TString -> true
      _ -> false
  -- Validation can enumerate the domain of a generic string key.
  -- Keep the projection itself symbolic for later assignability checks.
  stringBound depth t
    | depth >= 32 = t
    | otherwise = case apparent defs t of
        TTemplate h slots -> Template.reduce (stringBound (depth + 1)) h slots
        TNamed (-3) name [arg] -> Template.intrinsic union name (stringBound (depth + 1) arg.ty)
        other -> other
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
    -- A deferred conditional index must be valid in both branches.
    TConditional _ _ test yes no | A.null (inferences test) ->
      if A.null (check yes) && A.null (check no) then [] else [invalidIndex key]
    _ | isAny k -> []
    _ | isAny (resolve defs base) && not (validKey k) && not (generic k) ->
      [diagnostic at 2538 ("Type '" <> describeType k <> "' cannot be used as an index type.")]
    _ | TTuple _ ts <- resolve defs base, Just issue <- tupleIndexError at base ts k -> [issue]
    TLiteral literal _ | TUnion parts <- resolve defs base, conflictingMember defs (unquote literal) parts ->
      [diagnostic at 2339 ("Property '" <> unquote literal <> "' does not exist on type '" <> describeType base <> "'.")]
    _ | TNamed _ _ [] <- k, Just _ <- Mapped.parameterRead defs (resolve defs) (resolve defs base) k -> []
    -- A remapped key computed from a parameter bounded by the mapped
    -- type's own key domain always indexes that mapped type, including
    -- through identity-mapped wrappers such as Simplify<T>.
    _ | (let unwrapMapped d ty
               | d >= 8 = Nothing
               | otherwise = case resolve defs ty of
                   TMapped m | not (inferred m.rename) -> Just m
                   TMapped m | inferred m.rename, TKeyOf inner <- m.keys -> unwrapMapped (d + 1) inner
                   TIntersection parts -> case A.filter (\p -> case resolve defs p of
                     TObject [] -> false
                     _ -> true) parts of
                     [one] -> unwrapMapped (d + 1) one
                     _ -> Nothing
                   _ -> Nothing
             paramNames ty = case ty of
               TNamed _ n [] | Just (Parameter _) <- Map.lookup n defs -> [n]
               TNamed _ _ args -> A.concatMap (paramNames <<< _.ty) args
               TIndexed _ o ix -> paramNames o <> paramNames ix
               TUnion ts -> A.concatMap paramNames ts
               TIntersection ts -> A.concatMap paramNames ts
               TTemplate _ ss -> A.concatMap (paramNames <<< _.ty) ss
               TConditional b p t y n -> paramNames p <> paramNames t <> A.filter (_ /= b) (paramNames y <> paramNames n)
               _ -> []
             resolvedK = resolve defs k
             fitsParam m pName = case Map.lookup pName defs of
               Just (Parameter bound) ->
                 (sameType bound m.keys || assignable defs bound m.keys)
                   && sameType resolvedK (resolve defs (substitute (Map.singleton m.name (TNamed (-1) pName [])) m.rename))
               _ -> false
         in case unwrapMapped 0 base of
              Just m -> A.any (fitsParam m) (A.nub (paramNames k))
              Nothing -> false) -> []
    -- In a homomorphic mapped type over an array/tuple parameter,
    -- the mapped key K ranges over numeric element indices.
    _ | TNamed _ kName [] <- k, Just (Parameter (TKeyOf target)) <- Map.lookup kName defs
      , (case apparent defs target of
          TArray _ -> true
          TReadonlyArray _ -> true
          TTuple _ _ -> true
          _ -> false)
      , Just _ <- project (apparent defs) (apparent defs (constraintSource defs base)) TNumber -> []
    -- A projection used as a key can itself have a readable bound,
    -- for example the length of a tuple parameter or an indexed enum key.
    _ | Just _ <- project (apparent defs) (apparent defs (constraintSource defs base)) (apparent defs k) -> []
    _ | Just _ <- project (apparent defs) (apparent defs (constraintSource defs base)) (apparent defs (constraintSource defs k)) -> []
    _ | baseUpper <- Structural.conditionalUpper resolve defs 0 (apparent defs (constraintSource defs base))
      , not (sameType baseUpper base)
      , Just _ <- project (apparent defs) baseUpper (apparent defs k) -> []
    _ | TConditional binder probe test yes no <- resolve defs base, not (hasInference test)
      , branch <- if binder == "" then identity else substitute (Map.singleton binder probe)
      , Just _ <- project (resolve defs) (resolve defs (branch yes)) (apparent defs k)
      , Just _ <- project (resolve defs) (resolve defs (branch no)) (apparent defs k) -> []
    _ | Template.isPattern k, Conditional.pending defs k ->
      case project (resolve defs) (apparent defs (constraintSource defs base)) (stringBound 0 k) of
        Just _ -> []
        Nothing -> [invalidIndex k]
    _ | TTemplate _ _ <- k -> [diagnostic at 2538 ("Type '" <> describeType k <> "' cannot be used as an index type.")]
    _ | generic base, TTuple _ _ <- apparent defs base, Just _ <- tupleIndexName k -> []
    _ | generic base || generic k ->
      [invalidIndex k]
    _ | not (validKey k) -> [diagnostic at 2538 ("Type '" <> describeType k <> "' cannot be used as an index type.")]
    TLiteral literal _ ->
      [diagnostic at 2339 ("Property '" <> unquote literal <> "' does not exist on type '" <> describeType base <> "'.")]
    _ -> [diagnostic at 2537 ("Type '" <> describeType base <> "' has no matching index signature for type '" <> describeType k <> "'.")]

-- A conflict belongs to the local property or index signature. When
-- different bases contribute both sides it belongs to the derived type.
indexSignatureErrors :: Definitions -> Int -> Array Field -> Array { owners :: Array Int, field :: Field } -> Array Diagnostic
indexSignatureErrors defs at own inherited = A.concatMap inspect fields
  where
  fields = map (\field -> { owners: [], field }) own <> inherited
  accepts k prop = case prop.kind of
    ComputedKey _ key -> indexAccepts k (resolve defs key)
    ComputedMethod key -> indexAccepts k (resolve defs key)
    _ -> isNamed prop && indexAccepts k (TLiteral (show prop.name) TString)
  location f = case f.kind of
    IndexKey readonly _ -> f.at - if readonly then 2 else 1
    _ -> f.at
  valid = case _ of
    TString -> true
    TNumber -> true
    TSymbol -> true
    TTemplate _ _ -> true
    TUnion ts ->
      let hasNum = A.any (\t -> case t of
            TNumber -> true
            _ -> false) ts
          hasStr = A.any (\t -> case t of
            TString -> true
            _ -> false) ts
          okArm = case _ of
            TEnumMember _ _ _ TNumber | hasNum -> true
            TLiteral _ TNumber | hasNum -> true
            TEnumMember _ _ _ TString | hasStr -> true
            TLiteral _ TString | hasStr -> true
            t -> valid t
      in A.all okArm ts
    _ -> false
  literal = case _ of
    TLiteral _ _ -> true
    TNamed _ _ _ -> true
    TUnion ts -> A.any literal ts
    _ -> false
  inspect { owners, field: f } = case f.kind of
    IndexKey readonly key ->
      let k = resolve defs key
          errors = typeErrors defs key
          detail _ = " index type '" <> describeType f.ty <> "'."
          priorMethod prop = case prop.kind of
            MethodKey -> A.any (\e -> e.field.at < prop.at && e.field.name == prop.name && case e.field.kind of
              MethodKey -> true
              _ -> false) fields
            _ -> false
          conflict { owners: sourceOwners, field: prop }
            | not (A.null owners) && A.any (\o -> A.elem o sourceOwners) owners = []
            | priorMethod prop = []
            | otherwise = compareField (if A.null sourceOwners then location prop else if A.null owners then location f else at)
                (resolveField (resolve defs) prop)
          compareField pos prop = case prop.kind of
            IndexKey _ other | prop.at /= f.at && render (resolve defs other) == render k ->
              [diagnostic (f.at - 1) 2374 ("Duplicate index signature for type '" <> describeType k <> "'.")]
            IndexKey _ other | indexAccepts k (resolve defs other) && not (assignable defs prop.ty f.ty) ->
              [diagnostic pos 2413 ("'" <> describeType other <> "' index type '" <> describeType prop.ty <> "' is not assignable to '" <> describeType k <> "'" <> detail unit)]
            _ | accepts k prop ->
              let actual = optional prop.optional prop.ty
              in if assignable defs actual f.ty then []
                 else [diagnostic pos 2411 ("Property '" <> fieldLabel prop <> "' of type '" <> describeType actual <> "' is not assignable to '" <> describeType k <> "'" <> detail unit)]
            _ -> []
      in if not (A.null owners) then A.concatMap conflict fields
         else if not (A.null errors) then
           (if valid k then [] else [diagnostic f.at 1268 "An index signature parameter type must be 'string', 'number', 'symbol', or a template literal type."]) <> errors
         else if literal k then [diagnostic f.at 1337 "An index signature parameter type cannot be a literal type or generic type. Consider using a mapped object type instead."]
         else if not (valid k) then [diagnostic f.at 1268 "An index signature parameter type must be 'string', 'number', 'symbol', or a template literal type."]
         -- TypeScript diagnoses an invalid key before a missing value type.
         else if inferred f.ty then [diagnostic (f.at - if readonly then 2 else 1) 1021 "An index signature must have a type annotation."]
         else A.concatMap conflict fields
    _ -> []

data KeyContext = InterfaceKey | TypeLiteralKey | ClassField | Method | AmbientMethod | MethodOverload

-- A computed name is an expression in the value namespace. Report an
-- unresolved reference at its use and an invalid key type on the brackets.
computedKeyErrors :: Definitions -> KeyContext -> Int -> Type -> Array Diagnostic
computedKeyErrors defs context site key =
  let syntax = complexKeyErrors context site
      invalid = [diagnostic site 2464 "A computed property name must be of type 'string', 'number', 'symbol', or 'any'."]
  in case key of
    TLiteral _ TBigInt -> syntax <> invalid
    TQuery _ root path | A.null path && A.elem root ["null", "true", "false"] -> syntax <> invalid
    TQuery at root path ->
      let target = queryTarget defs (resolve defs) at root path
      in if not (A.null target.errors) then target.errors
         else if assignable defs (apparent defs target.ty) (TUnion [TString, TNumber, TSymbol]) then []
         else invalid
    TInstantiation TBoolean args ->
      let checkArg arg = case arg.ty of
            TQuery at root path -> (queryTarget defs (resolve defs) at root path).errors
            _ -> []
      in invalid <> A.concatMap checkArg args
    TInstantiation _ targs ->
      let checkParam = case _ of
            TNamed pos n [] | Just (Parameter _) <- Map.lookup n defs ->
              [diagnostic pos 2467 "A computed property name cannot reference a type parameter from its containing type."]
            TNamed _ _ xs -> A.concatMap (checkParam <<< _.ty) xs
            TArray t -> checkParam t
            TReadonlyArray t -> checkParam t
            TUnion ts -> A.concatMap checkParam ts
            TIntersection ts -> A.concatMap checkParam ts
            _ -> []
      in syntax <> A.concatMap (checkParam <<< _.ty) targs
    _ -> []

-- Only method implementations permit arbitrary key expressions.
complexKeyErrors :: KeyContext -> Int -> Array Diagnostic
complexKeyErrors context site =
  let literal code where_ = [diagnostic site code ("A computed property name in " <> where_ <>
        " must refer to an expression whose type is a literal type or a 'unique symbol' type.")]
  in case context of
    InterfaceKey -> literal 1169 "an interface"
    TypeLiteralKey -> literal 1170 "a type literal"
    ClassField -> [diagnostic site 1166 "A computed property name in a class property declaration must have a simple literal type or a 'unique symbol' type."]
    MethodOverload -> literal 1168 "a method overload"
    AmbientMethod -> literal 1165 "an ambient context"
    Method -> []

objectMemberErrors :: Definitions -> KeyContext -> Array Field -> Array Diagnostic
objectMemberErrors = validateMembers []

validateMembers :: Evidence -> Definitions -> KeyContext -> Array Field -> Array Diagnostic
validateMembers = validateMembersWith true

validateMembersWith :: Boolean -> Evidence -> Definitions -> KeyContext -> Array Field -> Array Diagnostic
validateMembersWith suggestMissing proof defs context fs = namedFieldErrors defs fs <> A.concatMap check fs
  where
  check f =
    let keyErrors = case f.kind of
          AccessorKey a -> computedKeyErrors defs context f.at a.key <>
            if a.getter && not (sameType a.write f.ty) then validateTypeWith suggestMissing proof defs a.write else []
          ComputedMethod key -> computedKeyErrors defs context f.at key
          ComputedKey _ key -> computedKeyErrors defs context f.at key
          _ -> []
    in keyErrors <> annotationCycle defs f <> validateTypeWith suggestMissing proof defs f.ty

-- A guard is a promise about one input, so it may only refine the
-- declared parameter type. "this" instead denotes the call receiver.
returnErrors :: Definitions -> Array Param -> Type -> Array Diagnostic
returnErrors = returnErrorsWith true

returnErrorsNoSuggest :: Definitions -> Array Param -> Type -> Array Diagnostic
returnErrorsNoSuggest = returnErrorsWith false

returnErrorsWith :: Boolean -> Definitions -> Array Param -> Type -> Array Diagnostic
returnErrorsWith suggestMissing defs ps result = case result of
  TPredicate at name i _ target ->
    let nested p = case p.pattern of
          Just pattern -> A.any (\b -> b.name == name) (bindings pattern)
          Nothing -> false
        local = if name == "this" then Map.insert "this" (Parameter TUnknown) defs else defs
        errors = validateTypeWith suggestMissing [] local target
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
  _ -> validateTypeWith suggestMissing [] defs result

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
trueBranch defs probe bound names = parameters narrowed (map withImplied names)
  where
  probeTupleBound pName = case apparent defs probe, bound of
    TArray el, TTuple { readonly: tupleRo } slots -> inferFromSlots (false && tupleRo) el slots
    TReadonlyArray el, TTuple { readonly: tupleRo } slots -> inferFromSlots tupleRo el slots
    _, _ -> Nothing
    where
    inferFromSlots ro el slots = A.findMap (case _ of
      TInference _ n TInfer | n == pName -> Just el
      TSlot _ _ _ true (TInference _ n TInfer) | n == pName -> Just (if ro then TReadonlyArray el else TArray el)
      _ -> Nothing) slots
  withImplied p =
    let defaultRest = case p.constraint of
          TArray TUnknown -> true
          _ -> false
    in if not (inferred p.constraint || defaultRest) then p
       else case probeTupleBound p.name of
         Just c -> p { constraint = c }
         Nothing -> if not (inferred p.constraint) then p
           else case impliedInferenceConstraint defs bound p.name of
             Just c -> p { constraint = c }
             Nothing -> p
  boundNames = Conditional.replaceInferences (\at n _ -> TNamed at n []) bound
  narrowed = case probe of
    TNamed _ n [] | Just (Parameter prior) <- Map.lookup n defs, not (sameType probe boundNames) ->
      let tested = if inferred prior then boundNames else TIntersection [prior, boundNames]
      in insertParam n tested defs
    TIndexed at (TNamed _ n []) (TLiteral raw TString)
      | Just (Parameter prior) <- Map.lookup n defs ->
          let refined = TObject [{ at, numeric: false, kind: NamedKey, name: unquote raw, ty: boundNames, optional: false }]
              tested = if inferred prior then refined else TIntersection [prior, refined]
          in insertParam n tested defs
    _ -> defs

-- A declaration-level proof can be shared across instantiations only
-- when the target contains no parameters that can be shadowed.
closedBound :: Type -> Boolean
closedBound = case _ of
  TString -> true
  TNumber -> true
  TBigInt -> true
  TBoolean -> true
  TSymbol -> true
  TAny -> true
  TUnknown -> true
  TLiteral _ t -> closedBound t
  TUnion parts -> A.all closedBound parts
  TArray t -> closedBound t
  TReadonlyArray t -> closedBound t
  TObject fs -> A.all (\f -> case f.kind of
    NamedKey -> closedBound f.ty
    ReadonlyKey -> closedBound f.ty
    _ -> false) fs
  _ -> false

-- A recursive call may change all its arguments. Prove the bound once
-- for the declaration's parameter domain before closing a recursive edge.
deferredBound :: Definitions -> Type -> Type -> Boolean
deferredBound defs source target =
  let expected = resolve defs target
  in closedBound expected && check 0 [] defs source expected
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
              -- A projection over the mapping's whole domain can be
              -- checked one key at a time without enumerating the keys.
              TIndexed _ (TMapped m) key, TReadonlyArray TAny
                | inferred m.rename, not (mappedOptional m.optional false), sameType m.keys key ->
                  next (Map.insert m.name (Parameter m.keys) scope) m.value expected
              TIndexed _ _ _, _ -> assignable scope (constraintSource scope t) expected
              _, _ -> assignable scope t expected
        in case item of
          TNamed _ name args | Just (AliasBody ps body@(TConditional _ _ _ _ _) _ _ _) <- Map.lookup name scope
            , Conditional.pending scope item ->
              let visited node = node.name == name && sameType node.expected expected
                  instantiated = not (A.null args) &&
                    let sub = instantiate ps (map _.ty args)
                    in check (depth + 1) (A.cons {name, expected} path) scope (substitute sub body) expected
              -- First try the declaration for every instantiation.
              -- If that fails, the supplied arguments may establish
              -- a narrower result (for example a fallback array type).
              in A.any visited path ||
                check (depth + 1) (A.cons {name, expected} path) (parameters scope ps) body expected ||
                instantiated ||
                (depth > 0 && assignable scope item expected)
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
          let unchanged p a = case a.ty of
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
          in if not (reenters m.value) then []
             else
               let table = instantiate params (map _.ty args)
                   report (TLiteral raw _) =
                     [diagnostic at 2615 ("Type of property '" <> unquote raw <>
                       "' circularly references itself in mapped type '" <> describeType (substitute table (TMapped m)) <> "'.")]
                   report _ = []
               in case resolve defs (substitute table domain) of
                    TUnion keys -> A.concatMap report keys
                    key -> report key
      eager _ = []
  in case body of
    TUnion parts -> projections parts
    TIntersection parts -> projections parts
    _ -> eager body

-- Qualified names, namespaces and query metadata are stored in the
-- same table as lexical type declarations. They are not candidates for
-- a bare reference. A value with the exact spelling takes priority below.
missingType :: Definitions -> Int -> String -> Diagnostic
missingType defs at name =
  let visible key val
        | CU.contains (Pattern ".") key = false
        | AliasBody _ (TNamed _ "@namespace" _) _ _ _ <- val = false
        | otherwise = true
      found = case reuseMapKeyObserved 0 defs name (\_ _ _ -> false) (\d n -> Suggestion.localMap visible n d) of
        Just match -> Just match
        _ -> Suggestion.local name Library.typeNames
  in case found of
    Just match -> diagnostic at 2552 ("Cannot find name '" <> name <> "'. Did you mean '" <> match <> "'?")
    _ -> unknownName at name

-- A deferred conditional provides a signature when every possible
-- result does. In the positive branch the tested expression itself
-- satisfies the bound, including an indexed read narrowed by Extract.
conditionalSignature :: Definitions -> Boolean -> Type -> Boolean
conditionalSignature defs construct ty = case apparent defs ty of
  TConditional binder probe bound yes no | not (hasInference bound) ->
    let subst = if binder == "" then identity else substitute (Map.singleton binder probe)
        positive = subst yes
        callable t = sameType t TNever || case signatureResult construct false (apparent defs) (constraintSource defs t) of
          Just _ -> true
          Nothing -> false
    in (callable positive || sameProbe positive probe && callable (subst bound)) && callable (subst no)
  _ -> false

-- Apply type arguments to an already checked expression or type query.
-- Overloads with the wrong arity are excluded before constraint checking.
checkInstantiation :: Definitions -> Type -> Array TypeArg -> { ty :: Type, errors :: Array Diagnostic }
checkInstantiation defs value args =
  let result = specialize (resolve defs) value args
      checks = map (\ps -> argumentErrors defs ps args) result.candidates
      unmatched = A.null checks && not (isAny value || inferred value)
      issues = case A.head args, A.head checks of
        Just a, Nothing | unmatched -> [diagnostic a.at 2635 ("Type '" <> describeType value <> "' has no signatures for which the type argument list is applicable.")]
        _, Just es | not (A.any A.null checks) -> es
        _, _ -> []
      -- A function without applicable signatures is no longer callable.
      ty = case value of
        TFunction _ _ _ | unmatched -> TObject []
        _ -> result.ty
  in { ty, errors: issues }

hasQueryType :: Type -> Boolean
hasQueryType ty = case ty of
  TQuery _ _ _ -> true
  TNamed _ _ [] -> false
  TNamed _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TInstantiation _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TInference _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TMapped _ -> reuseTypeFlag 5 ty hasQueryWalk
  TKeyOf _ -> reuseTypeFlag 5 ty hasQueryWalk
  TIndexed _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TTemplate _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TSlot _ _ _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TTuple _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TReadonlyArray _ -> reuseTypeFlag 5 ty hasQueryWalk
  TArray _ -> reuseTypeFlag 5 ty hasQueryWalk
  TUnion _ -> reuseTypeFlag 5 ty hasQueryWalk
  TIntersection _ -> reuseTypeFlag 5 ty hasQueryWalk
  TObject _ -> reuseTypeFlag 5 ty hasQueryWalk
  TFunction _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TPredicate _ _ _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  _ -> false

hasQueryWalk :: Type -> Boolean
hasQueryWalk = case _ of
  TQuery _ _ _ -> true
  TNamed _ _ args -> A.any (hasQueryType <<< _.ty) args
  TInstantiation t args -> hasQueryType t || A.any (hasQueryType <<< _.ty) args
  TConditional _ p b y n -> hasQueryType p || hasQueryType b || hasQueryType y || hasQueryType n
  TInference _ _ b -> hasQueryType b
  TMapped m -> hasQueryType m.keys || hasQueryType m.rename || hasQueryType m.value
  TKeyOf t -> hasQueryType t
  TIndexed _ b k -> hasQueryType b || hasQueryType k
  TTemplate _ ps -> A.any (hasQueryType <<< _.ty) ps
  TSlot _ _ _ _ t -> hasQueryType t
  TTuple _ ts -> A.any hasQueryType ts
  TReadonlyArray t -> hasQueryType t
  TArray t -> hasQueryType t
  TUnion ts -> A.any hasQueryType ts
  TIntersection ts -> A.any hasQueryType ts
  TObject fs -> A.any fieldHasQuery fs
  TFunction ps params ret ->
    A.any (\p -> hasQueryType p.constraint || hasQueryType p.defaultType) ps
      || A.any (hasQueryType <<< _.ty) params || hasQueryType ret
  TPredicate _ _ _ _ t -> hasQueryType t
  _ -> false
  where
  fieldHasQuery f = hasQueryType f.ty || case f.kind of
    IndexKey _ k -> hasQueryType k
    ComputedKey _ k -> hasQueryType k
    AccessorKey a -> hasQueryType a.key || hasQueryType a.write
    ClassProperty _ _ info -> hasQueryType info.write
    _ -> false

-- O(1) arity and receiver-validity check matching validateTypeCore's outer TNamed rules
-- (codes 2314, 2315, 2707, and optionally 2526 for 'this').
hasNamedArityError :: Boolean -> Definitions -> Type -> Boolean
hasNamedArityError checkThis defs = case _ of
  TNamed _ "this" [] -> checkThis && not (Map.member "this" defs)
  TNamed _ name args ->
    let n = A.length args
        bad ps = n < minimumArity ps || n > A.length ps
        effectiveDef = case lookupType defs name of
          Just d@(AliasBody _ (TNamed _ "@namespace" []) _ _ _) ->
            case Map.lookup ("#global#" <> name) defs of
              Just g -> Just g
              Nothing | A.elem name Library.typeNames -> Nothing
              Nothing -> Just d
          other -> other
    in case effectiveDef of
      Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) -> false
      Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) -> false
      Just (Parameter _) -> n /= 0
      Just StaticParameter -> false
      Just (AliasBody ps _ _ _ _) -> bad ps
      Nothing
        | CU.take 7 name == "import(" && CU.takeRight 1 name == ")" -> false
        | isJust (missingImportMember 0 name) -> false
        | Map.member ("@namespace#" <> name) defs && not (A.elem name Library.typeNames) -> false
        | isJust (Library.namespace name) -> false
        | name == "InstanceType" || name == "ConstructorParameters" || name == "ReturnType" || name == "Parameters" || name == "ThisParameterType" -> n /= 1
        | A.elem name ["Uppercase", "Lowercase", "Capitalize", "Uncapitalize"] -> n /= 1
        | name == "Extract" || name == "Exclude" -> n /= 2
        | name == "Partial" || name == "Required" || name == "NonNullable" || name == "Readonly" || name == "NoInfer" || name == "ThisType" -> n /= 1
        | name == "Pick" || name == "Omit" || name == "Record" -> n /= 2
        | Standard.typeArity name > 0 -> bad (Standard.parameters name)
        | name == "ReadableStreamReadResult" -> n /= 1
        | Web.generic name -> n > 1
        | TypedArrays.generic name -> bad [TypedArrays.parameter name]
        | Iterators.generic name -> bad (Iterators.parameters name)
        | Library.owner name -> n /= 0
        | CU.take 11 name == "globalThis." -> case Map.lookup ("#global#" <> CU.drop 11 name) defs of
            Just (AliasBody ps _ _ _ _) -> bad ps
            Just _ -> n /= 0
            Nothing -> if Library.owner (CU.drop 11 name) then n /= 0 else false
        | A.elem name ["Array", "ReadonlyArray", "Promise", "PromiseLike", "Awaited"] -> n /= 1
        | otherwise -> case qualified defs name of
            Just _ -> n /= 0
            Nothing -> false
  _ -> false

-- Fast syntactic check: true if any TNamed inside ty is not in defs, local binders, or built-ins.
hasUnknownNamed :: Definitions -> Type -> Boolean
hasUnknownNamed defs = go []
  where
  isBuiltin name =
    A.elem name
      [ "Array", "ReadonlyArray", "Promise", "PromiseLike", "Awaited"
      , "Partial", "Required", "NonNullable", "Readonly", "NoInfer", "ThisType"
      , "Pick", "Omit", "Record", "Extract", "Exclude"
      , "InstanceType", "ConstructorParameters", "ReturnType", "Parameters", "ThisParameterType"
      , "Uppercase", "Lowercase", "Capitalize", "Uncapitalize"
      , "ReadableStreamReadResult" ]
      || Standard.typeArity name > 0
      || Web.generic name
      || TypedArrays.generic name
      || Iterators.generic name
      || Library.owner name
      || (CU.take 11 name == "globalThis." && (Map.member ("#global#" <> CU.drop 11 name) defs || Library.owner (CU.drop 11 name)))
      || isJust (Library.namespace name)
  knownName locals name =
    name == "this" || A.elem name locals || isJust (lookupType defs name)
      || isBuiltin name || isJust (qualified defs name)
      || Map.member ("@namespace#" <> name) defs
      || (CU.take 7 name == "import(" && CU.takeRight 1 name == ")")
      || isJust (missingImportMember 0 name)
  goField locals f = go locals f.ty || case f.kind of
    IndexKey _ t -> go locals t
    ComputedKey _ t -> go locals t
    ComputedMethod t -> go locals t
    AccessorKey a -> go locals a.key || go locals a.write
    ClassProperty _ _ info -> go locals info.write
    _ -> false
  go locals = case _ of
    TNamed _ name args -> not (knownName locals name) || A.any (go locals <<< _.ty) args
    TInstantiation t args -> go locals t || A.any (go locals <<< _.ty) args
    TConditional _ p b y n ->
      let infs = map _.name (inferences b)
          yLocals = if A.null infs then locals else locals <> infs
      in go locals p || go locals b || go yLocals y || go locals n
    TInference _ _ b -> go locals b
    TMapped m ->
      let inner = A.snoc locals m.name
      in go locals m.keys || go inner m.rename || go inner m.value
    TKeyOf t -> go locals t
    TIndexed _ b k -> go locals b || go locals k
    TTemplate _ ps -> A.any (go locals <<< _.ty) ps
    TSlot _ _ _ _ t -> go locals t
    TTuple _ ts -> A.any (go locals) ts
    TReadonlyArray t -> go locals t
    TArray t -> go locals t
    TUnion ts -> A.any (go locals) ts
    TIntersection ts -> A.any (go locals) ts
    TObject fs -> A.any (goField locals) fs
    TFunction ps params ret ->
      let inner = if A.null ps then locals else locals <> map _.name ps
      in A.any (\p -> go inner p.constraint || go inner p.defaultType) ps
           || A.any (go inner <<< _.ty) params || go inner ret
    TPredicate _ _ _ _ t -> go locals t
    _ -> false

evalValidNamed :: Unit -> Definitions -> Int -> Type -> Type -> Boolean
evalValidNamed _ defs _ ty _ = A.null (validateTypeCoreWith false [] defs ty)

typeErrors :: Definitions -> Type -> Array Diagnostic
typeErrors defs ty = validateTypeWith true [] defs ty

typeErrorsNoSuggest :: Definitions -> Type -> Array Diagnostic
typeErrorsNoSuggest defs ty = validateTypeWith false [] defs ty

validateType :: Evidence -> Definitions -> Type -> Array Diagnostic
validateType = validateTypeWith true

validateTypeWith :: Boolean -> Evidence -> Definitions -> Type -> Array Diagnostic
validateTypeWith suggestMissing proof defs ty = case proof, ty of
  [], TNamed _ _ args | not (A.null args) && not (hasQueryType ty) ->
    if reuseRelation defs 8192 ty ty unit evalValidNamed then []
    else validateTypeCoreWith suggestMissing [] defs ty
  _, _ -> validateTypeCoreWith suggestMissing proof defs ty

validateTypeCoreWith :: Boolean -> Evidence -> Definitions -> Type -> Array Diagnostic
validateTypeCoreWith suggestMissing proof defs ty = case ty of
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
        asNamespace _ = [fromMaybe (diagnostic at 2709 ("Cannot use namespace '" <> name <> "' as a type."))
          (missingImportMember at name)]
        missing _ =
          let parts = split (Pattern ".") name
          in if unresolved parts then []
             else if A.length parts > 1 then [Qualified.missing defs at name]
             else if Map.member ("@aliasValue#" <> name) defs || Map.member (queryKey name) defs then
               [diagnostic at 2749 ("'" <> name <> "' refers to a value, but is being used as a type here. Did you mean 'typeof " <> name <> "'?")]
             else [if suggestMissing then missingType defs at name else unknownName at name]
        unresolved parts = case A.head parts >>= (flip Map.lookup defs) of
          Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) -> true
          _ -> false
        effectiveDef = case lookupType defs name of
          Just d@(AliasBody _ (TNamed _ "@namespace" []) _ _ _) ->
            case Map.lookup ("#global#" <> name) defs of
              Just g -> Just g
              Nothing | A.elem name Library.typeNames -> Nothing
              Nothing -> Just d
          other -> other
        errors = case effectiveDef of
          Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) -> []
          Just (AliasBody _ (TNamed _ "@namespace" [_]) _ _ _) -> [Qualified.missing defs at name]
          Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) -> asNamespace unit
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
            | Map.member ("@namespace#" <> name) defs && not (A.elem name Library.typeNames) -> asNamespace unit
            | Just _ <- Library.namespace name -> asNamespace unit
            | name == "InstanceType" || name == "ConstructorParameters" -> case args of
                [arg] -> case instanceResult (apparent defs) (constraintSource defs arg.ty) of
                  Just _ -> []
                  Nothing | conditionalSignature defs true arg.ty -> []
                  Nothing | A.any (\fact -> sameProbe fact.probe arg.ty && isJust (instanceResult (apparent defs) fact.bound)) proof -> []
                  Nothing -> [diagnostic arg.at 2344 ("Type '" <> describeType arg.ty <> "' does not satisfy the constraint 'abstract new (...args: any) => any'.")]
                _ -> arity [typeParam (-1) "T"]
            | name == "ReturnType" || name == "Parameters" -> case args of
                [arg] -> case functionResult (apparent defs) (constraintSource defs arg.ty) of
                  Just _ -> []
                  Nothing | conditionalSignature defs false arg.ty -> []
                  Nothing | A.any (\fact -> sameProbe fact.probe arg.ty && isJust (functionResult (apparent defs) fact.bound)) proof -> []
                  Nothing -> [diagnostic arg.at 2344 ("Type '" <> describeType arg.ty <> "' does not satisfy the constraint '(...args: any) => any'.")]
                _ -> arity [typeParam (-1) "T"]
            | A.elem name ["Uppercase", "Lowercase", "Capitalize", "Uncapitalize"] ->
                arity [(typeParam (-1) "S") { constraint = TString }]
            | name == "Extract" || name == "Exclude" -> arity [typeParam (-1) "T", typeParam (-1) "U"]
            | name == "ThisParameterType" -> arity [typeParam (-1) "T"]
            | name == "Partial" || name == "Required" || name == "NonNullable" || name == "Readonly" || name == "NoInfer" || name == "ThisType" -> arity [typeParam (-1) "T"]
            | name == "Pick" || name == "Omit" || name == "Record" ->
                let keyBound = TUnion [TString, TNumber, TSymbol]
                    key bound = (typeParam (-1) "K") { constraint = bound }
                    t = typeParam (-1) "T"
                in case name of
                  "Record" -> arity [key keyBound, t]
                  "Omit" -> arity [t, key keyBound]
                  _ -> arity [t, key (TKeyOf (TNamed (-1) "T" []))]
            | Standard.typeArity name > 0 -> arity (Standard.parameters name)
            | name == "ReadableStreamReadResult" -> arity [typeParam (-1) "T"]
            | Web.generic name -> arity [(typeParam (-1) "R") { defaultType = TAny }]
            | TypedArrays.generic name -> arity [TypedArrays.parameter name]
            | Iterators.generic name -> arity (Iterators.parameters name)
            | Library.owner name -> arity []
            | CU.take 11 name == "globalThis." -> case Map.lookup ("#global#" <> CU.drop 11 name) defs of
                Just (AliasBody ps _ _ _ _) -> arity ps
                Just _ -> arity []
                Nothing | Library.owner (CU.drop 11 name) -> arity []
                Nothing -> missing unit
            | A.elem name ["Array", "ReadonlyArray", "Promise", "PromiseLike", "Awaited"] -> arity [typeParam (-1) "T"]
            | otherwise -> case qualified defs name of
                Just _ -> arity []
                Nothing -> missing unit
    in errors <> A.concatMap (inspect <<< _.ty) args
  TInstantiation target args ->
    inspect target <> A.concatMap (inspect <<< _.ty) args <>
      (checkInstantiation defs (resolve defs target) args).errors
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
        -- A distributive branch sees one constituent of the parameter.
        -- Its dependents still range over the original parameter, so
        -- B extends A no longer proves B extends this constituent of A.
        distributed = case probe of
          TNamed at n [] | Just (Parameter prior) <- Map.lookup n defs ->
            case Map.lookup ("@paramDeps#" <> n) defs of
              Just (AliasBody _ (TUnion depRefs) _ _ _) ->
                let fresh = "#original" <> show at <> n
                    retain (TNamed _ key []) | n == key = TNamed at fresh []
                    retain (TIntersection parts) = TIntersection (map retain parts)
                    retain t = t
                    dependent (TNamed _ key []) = n == key
                    dependent (TIntersection parts) = A.any dependent parts
                    dependent _ = false
                    updateDep acc ref = case ref of
                      TNamed _ k [] | k /= n, Just (Parameter t) <- Map.lookup k acc.defs, dependent t ->
                        { defs: insertParam k (retain t) acc.defs, hit: true }
                      _ -> acc
                    res = foldl updateDep { defs: insertParam fresh prior defs, hit: false } depRefs
                in if res.hit then res.defs else defs
              _ -> defs
          _ -> defs
        inner = trueBranch distributed probe bound names
        newFact = case probe of
          TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs -> Nothing
          _ | A.null names -> Just { probe, bound }
          _ -> Just { probe, bound: Conditional.replaceInferences (\at n _ -> TNamed at n []) bound }
        keptProof = unbind (map _.name names) proof
        yesProof = case newFact of
          Just f -> A.cons f keptProof
          Nothing -> keptProof
        inferConflicts =
          let clash p = A.any (\q -> q.name == p.name && not (sameDeclarationType defs p.constraint q.constraint)) names
          in A.mapMaybe (\p -> if clash p then Just (diagnostic (p.at + 1) 2838 ("All declarations of '" <> p.name <> "' must have identical constraints.")) else Nothing) names
        negDefs = case probe of
          TNamed _ n [] | A.null names, Just (Parameter prior) <- Map.lookup n distributed
            , TUnion arms <- resolve distributed prior ->
              let remaining = A.filter (\arm -> not (assignable distributed arm bound)) arms
              in if not (A.null remaining) && A.length remaining < A.length arms
                   then Map.insert n (Parameter (union remaining)) distributed
                   else distributed
          _ -> distributed
    in inspect probe <> inspect pattern <> inferConflicts
       <> validateTypeWith suggestMissing yesProof inner yes <> validateTypeWith suggestMissing proof negDefs no
  TInference at _ _ -> [diagnostic at 1338 "'infer' declarations are only permitted in the 'extends' clause of a conditional type."]
  TMapped m ->
    let inner = insertParam m.name m.keys defs
        renamed = not (inferred m.rename)
        key = if renamed then m.rename else m.keys
        at = if renamed then m.renameAt else m.at + 2
        check depth branch scope facts t
          | depth > 64 = false
          | validKey t = true
          | A.any (\f -> validKey f.bound && sameType t f.probe) facts = true
          | otherwise =
              let cs = constraintSource scope t
                  checkCond binder probe bound yes no =
                    let subst = if binder == "" then identity else substitute (Map.singleton binder probe)
                        tested = subst bound
                        names = inferences tested
                        positive = if A.any (\p -> p.name == binder) names then yes else subst yes
                        negative = subst no
                        posFacts = if A.null names then A.cons { probe, bound: tested } facts else facts
                    in (validKey positive || check (depth + 1) true (trueBranch scope probe tested names) posFacts positive) &&
                         (validKey negative || check (depth + 1) true scope facts negative)
                  byType = validKey cs || case resolve scope cs of
                    TConditional binder probe bound yes no -> checkCond binder probe bound yes no
                    _ -> case apparent scope cs of
                      TUnion choices -> A.all (check (depth + 1) branch scope facts) choices
                      -- An intersection is a valid property key when any constituent
                      -- constrains it to string | number | symbol.
                      TIntersection parts ->
                        A.any (check (depth + 1) true scope facts) parts
                      -- A deferred distributive alias keeps its original binder
                      -- in both arms. Check the mapped key supplied by the caller,
                      -- respecting any infer declaration shadowing that binder.
                      TConditional binder probe bound yes no -> checkCond binder probe bound yes no
                      TEnumMember _ _ _ _ -> true
                      t1 -> validKey t1
              in byType || A.any (\f -> not (validKey f.bound) && sameType t f.probe && check (depth + 1) true scope (A.filter (\g -> not (sameType g.probe f.probe)) facts) f.bound) facts
        errors = if check 0 false (if renamed then inner else defs) [] key then [] else
          [diagnostic at 2322 ("Type '" <> describeType key <> "' is not assignable to type 'string | number | symbol'.")]
        outer = unbind [m.name] proof
        -- A homomorphic tuple map visits the elements, not the array's
        -- methods or length. A remapping may visit those other keys.
        element d owner
          | d >= 8 = Nothing
          | otherwise = case apparent defs owner of
              TArray t -> Just t
              TReadonlyArray t -> Just t
              TTuple _ slots -> Just (tupleElement slots)
              TUnion parts | not (A.null parts) -> map union (traverse (element (d + 1)) parts)
              _ -> Nothing
        evidence = case m.keys of
          TKeyOf owner | not renamed, Just bound <- element 0 owner ->
            A.cons { probe: TIndexed m.at owner (TNamed m.at m.name []), bound } outer
          _ -> outer
        valueScope = case m.keys of
          TKeyOf owner | not renamed, Just _ <- element 0 owner ->
            let arrayIndex = TUnion [TNumber, TTemplate "`${" [{ headAt: -1, ty: TNumber, tail: "}`" }]]
            in Map.insert m.name (Parameter (TIntersection [m.keys, arrayIndex])) defs
          _ -> inner
    in inspect m.keys <> errors <> validateTypeWith suggestMissing outer inner m.rename <> validateTypeWith suggestMissing evidence valueScope m.value
  TKeyOf t -> inspect t
  TIndexed at base key ->
    let proven fact = case fact.bound of
          -- K extends keyof T proves precisely the read T[K] in this arm.
          TKeyOf owner | sameProbe owner base && sameProbe fact.probe key -> true
          _ -> (sameProbe fact.probe key && A.null (indexedErrors defs at base fact.bound))
            || (sameProbe fact.probe base && A.null (indexedErrors defs at fact.bound key))
        base' = applyFacts proof base
        key' = applyFacts proof key
        rewrittenOk = (not (sameType base' base) || not (sameType key' key)) && A.null (indexedErrors defs at base' key')
        access = if A.any proven proof || rewrittenOk then [] else indexedErrors defs at base key
    in inspect base <> inspect key <> access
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
                  _ | established proof defs t (TReadonlyArray TAny) -> true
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
    in validateMembersWith suggestMissing proof local TypeLiteralKey fs <> indexSignatureErrors local 0 fs []
  TFunction names ps result ->
    let withNames = parameters defs names
        add scope p = Map.insert (queryKey p.name) (AliasBody [] (optional p.optional p.ty) p.at 0 false) scope
        runFn local =
          let nested = if A.null proof then validateTypeWith suggestMissing [] local
                       else validateTypeWith suggestMissing (unbind (map _.name names) proof) local
              argument p =
                let rest = if not p.rest then [] else
                      let invalid = diagnostic p.at 2370 "A rest parameter must be of an array type."
                          optionalRest = diagnostic (p.at + 2) 1047 "A rest parameter cannot be optional."
                      -- A deferred generic may still reduce to a tuple when
                      -- instantiated. Report only known non-array primitives.
                      in if p.optional then [invalid, optionalRest] else case apparent local p.ty of
                        TNumber -> [invalid]
                        TBigInt -> [invalid]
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
                TPredicate _ _ _ _ _ -> returnErrorsWith suggestMissing local ps result
                _ -> nested result
          in parameterErrors defs names <> A.concatMap argument ps <> output
    in if A.null ps then runFn withNames
       else if hasQueryType ty then runFn (foldl add withNames ps)
       else
         let errs = runFn withNames
         in if not (A.null errs) && A.any (\d -> d.code == 2304 || d.code == 2552) errs
            then runFn (foldl add withNames ps)
            else errs
  _ -> []
  where
  inspect = validateTypeWith suggestMissing proof defs
