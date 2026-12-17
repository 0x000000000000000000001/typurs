module Typurs.Check.Validation (varianceErrors, typeErrors, returnErrors, KeyContext(..), computedKeyErrors, objectMemberErrors, indexSignatureErrors, parameterErrors, argumentErrors, aliasCycles) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.String (Pattern(..), split)
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.Bindings (namedFieldErrors, fieldLabel)
import Typurs.Check.Conditional as Conditional
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignable)
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Types
import Typurs.Pattern (bindings)
import Typurs.Syntax (FieldKind(..), Field, Param, Diagnostic, Type(..), TypeParam, TypeArg, typeParam)

constraintError :: Int -> Type -> Type -> Diagnostic
constraintError at actual bound =
  diagnostic at 2344 ("Type '" <> describeType actual <> "' does not satisfy the constraint '" <> describeType bound <> "'.")

-- Reading an indexed type parameter uses its constraint, but does not
-- replace the symbolic indexed type in the declaration itself.
constraintSource :: Definitions -> Type -> Type
constraintSource defs = go 0
  where
  go depth t = case apparent defs t of
    TIndexed _ owner key | depth < 64 ->
      let expand = apparent defs
          source = expand (go (depth + 1) owner)
          -- A concrete source can supply the keys of its constraint.
          -- A deferred mapped type has no enumerable members yet.
          index = case source of
            TObject _ | isKeyOf defs owner key -> keyType expand source
            _ -> expand key
      in case project expand source index of
        Just result -> result
        Nothing -> t
    _ -> t

argumentErrors :: Definitions -> Array TypeParam -> Array TypeArg -> Array Diagnostic
argumentErrors defs params args =
  let table = instantiate params (map _.ty args)
      check p arg
        | inferred p.constraint = []
        | otherwise =
            let bound = substitute table p.constraint
            in if assignable defs arg.ty bound || (case arg.ty of
                 TIndexed _ _ _ -> assignable defs (constraintSource defs arg.ty) bound
                 _ -> false) then [] else [constraintError arg.at arg.ty bound]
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
parameterErrors outer params =
  let defs = parameters outer params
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
                in if not (A.null forward) then forward
                   else if recursive || inferred p.constraint || assignable defs p.defaultType p.constraint then invalid
                   else invalid <> [constraintError p.defaultAt p.defaultType p.constraint]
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

aliasCycles :: Definitions -> Int -> String -> Type -> Array Diagnostic
aliasCycles defs at name ty =
  let reenters = case _ of
        TArray t -> reenters t
        t -> circular defs name t
      fields = case ty of
        TIndexed _ _ _ -> A.filter (reenters <<< _.ty) (projectedFields defs ty)
        _ -> []
      issue = diagnostic at 2456 ("Type alias '" <> name <> "' circularly references itself.")
  in if A.null fields && not (circular defs name ty) then []
     else A.cons issue (map fieldCycle fields)

indexedErrors :: Definitions -> Int -> Type -> Type -> Array Diagnostic
indexedErrors defs at base key
  | isKeyOf defs base key = []
  | otherwise = check (resolve defs key)
  where
  start = case base of
    TNamed pos _ _ -> pos
    _ -> at - 2
  generic t = case resolve defs t of
    TNamed _ _ _ -> true
    TIndexed _ _ _ -> true
    _ -> false
  check k = case k of
    TUnion ts -> A.concatMap check ts
    _ | isAny k -> []
    _ | isAny (resolve defs base) && not (validKey k) && not (generic k) ->
      [diagnostic at 2538 ("Type '" <> describeType k <> "' cannot be used as an index type.")]
    _ | Just _ <- project (resolve defs) (apparent defs (constraintSource defs base)) (apparent defs k) -> []
    _ | generic base || generic k ->
      [diagnostic start 2536 ("Type '" <> describeType k <> "' cannot be used to index type '" <> describeType base <> "'.")]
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
    IndexKey _ key ->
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

typeErrors :: Definitions -> Type -> Array Diagnostic
typeErrors defs ty = case ty of
  TNamed at name args ->
    let arity ps
          | A.length args >= minimumArity ps && A.length args <= A.length ps = argumentErrors defs ps args
          | A.null ps = [ diagnostic at 2315 ("Type '" <> name <> "' is not generic.") ]
          | minimumArity ps < A.length ps =
              [ diagnostic at 2707 ("Generic type '" <> name <> "' requires between " <> show (minimumArity ps)
                  <> " and " <> show (A.length ps) <> " type arguments.") ]
          | otherwise = [ diagnostic at 2314 ("Generic type '" <> name <> renderParams (map _.name ps) <> "' requires " <> show (A.length ps) <> " type argument(s).") ]
        asNamespace = [diagnostic at 2709 ("Cannot use namespace '" <> name <> "' as a type.")]
        missing =
          let parts = split (Pattern ".") name
          in case A.head parts, A.last parts of
            Just root, Just key | A.length parts > 1 ->
              if Map.member ("@namespace#" <> root) defs || Map.member root defs then
                [diagnostic (at + 2 * (A.length parts - 1)) 2694 ("Namespace '" <> root <> "' has no exported member '" <> key <> "'.")]
              else [diagnostic at 2503 ("Cannot find namespace '" <> root <> "'.")]
            _, _ -> [unknownName at name]
        errors = case Map.lookup name defs of
          Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) -> asNamespace
          Just (Parameter _) -> arity []
          Just StaticParameter -> [diagnostic at 2302 "Static members cannot reference class type parameters."]
          Just (AliasBody ps _ _ _ _) -> arity ps
          Nothing
            | Map.member ("@namespace#" <> name) defs -> asNamespace
            | name == "InstanceType" -> case args of
                [arg] -> case instanceResult (apparent defs) (constraintSource defs arg.ty) of
                  Just _ -> []
                  Nothing -> [diagnostic arg.at 2344 ("Type '" <> describeType arg.ty <> "' does not satisfy the constraint 'abstract new (...args: any) => any'.")]
                _ -> arity [typeParam (-1) "T"]
            | name == "ReturnType" -> case args of
                [arg] -> case functionResult (apparent defs) (constraintSource defs arg.ty) of
                  Just _ -> []
                  Nothing -> [diagnostic arg.at 2344 ("Type '" <> describeType arg.ty <> "' does not satisfy the constraint '(...args: any) => any'.")]
                _ -> arity [typeParam (-1) "T"]
            | A.elem name ["Uppercase", "Lowercase", "Capitalize", "Uncapitalize"] ->
                arity [(typeParam (-1) "S") { constraint = TString }]
            | name == "Extract" || name == "Exclude" -> arity [typeParam (-1) "T", typeParam (-1) "U"]
            | name == "Partial" || name == "Required" || name == "NonNullable" || name == "Readonly" -> arity [typeParam (-1) "T"]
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
                Nothing -> missing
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
  TQuery at root path -> (queryTarget defs (resolve defs) at root path).errors
  TConditional _ probe bound yes no ->
    let names = inferences bound
        pattern = if A.null names then bound else Conditional.replaceInferences (\_ _ _ -> TAny) bound
        -- Only the true branch gains the tested constraint.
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
        inner = parameters narrowed names
    in inspect probe <> inspect pattern <> A.concatMap (inspect <<< _.constraint) names
       <> typeErrors inner yes <> inspect no
  TInference at _ _ -> [diagnostic at 1338 "'infer' declarations are only permitted in the 'extends' clause of a conditional type."]
  TMapped m ->
    let inner = Map.insert m.name (Parameter m.keys) defs
        renamed = not (inferred m.rename)
        key = if renamed then m.rename else m.keys
        at = if renamed then m.renameAt else m.at + 2
        check depth scope t
          | depth > 64 = false
          | otherwise = case apparent scope (constraintSource scope t) of
              TUnion choices -> A.all (check (depth + 1) scope) choices
              TConditional _ _ bound yes no ->
                check (depth + 1) (parameters scope (inferences bound)) yes && check (depth + 1) scope no
              TEnumMember _ _ _ _ -> true
              t1 -> validKey t1
        errors = if check 0 (if renamed then inner else defs) key then [] else
          [diagnostic at 2322 ("Type '" <> describeType key <> "' is not assignable to type 'string | number | symbol'.")]
    in inspect m.keys <> errors <> typeErrors inner m.rename <> typeErrors inner m.value
  TKeyOf t -> inspect t
  TIndexed at base key -> inspect base <> inspect key <> indexedErrors defs at base key
  TTemplate _ ps -> A.concatMap (inspect <<< _.ty) ps
  TSlot _ _ _ _ t -> inspect t
  TTuple _ ts ->
    let visit state slot = case slot of
          TSlot at _ opt true t ->
            let array = case apparent defs t of
                  TTuple _ _ -> true
                  TReadonlyArray _ -> true
                  TArray _ -> true
                  TInference _ _ _ -> true
                  x -> isAny x
                fixed = case resolve defs t of
                  TNamed _ _ _ -> true
                  TTuple _ _ -> true
                  _ -> false
                issue
                  | not array || opt = [diagnostic at 2574 "A rest element type must be an array type."]
                  | state.spread && not fixed = [diagnostic at 1265 "A rest element cannot follow another rest element."]
                  | otherwise = []
            in { spread: state.spread || not fixed, errors: state.errors <> issue <> inspect t }
          t -> state { errors = state.errors <> inspect t }
    in (foldl visit { spread: false, errors: [] } ts).errors
  TReadonlyArray t -> inspect t
  TArray t -> inspect t
  TUnion ts -> A.concatMap inspect ts
  TIntersection ts -> A.concatMap inspect ts
  TObject fs -> objectMemberErrors defs TypeLiteralKey fs <> indexSignatureErrors defs 0 fs []
  TFunction names ps result ->
    let add scope p = Map.insert (queryKey p.name) (AliasBody [] (optional p.optional p.ty) p.at 0 false) scope
        local = foldl add (parameters defs names) ps
    in parameterErrors defs names <> A.concatMap (\p -> typeErrors local p.ty) ps <> returnErrors local ps result
  _ -> []
  where
  inspect = typeErrors defs
