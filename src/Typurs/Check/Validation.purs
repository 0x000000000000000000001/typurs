module Typurs.Check.Validation (typeErrors, parameterErrors, argumentErrors, aliasCycles) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.Bindings (namedFieldErrors)
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignable)
import Typurs.Check.Types
import Typurs.Syntax (FieldKind(..), Field, Diagnostic, Type(..), TypeParam, TypeArg, typeParam)

constraintError :: Int -> Type -> Type -> Diagnostic
constraintError at actual bound =
  diagnostic at 2344 ("Type '" <> render actual <> "' does not satisfy the constraint '" <> render bound <> "'.")

argumentErrors :: Definitions -> Array TypeParam -> Array TypeArg -> Array Diagnostic
argumentErrors defs params args =
  let table = instantiate params (map _.ty args)
      check p arg
        | inferred p.constraint = []
        | otherwise =
            let bound = substitute table p.constraint
            in if assignable defs arg.ty bound then [] else [constraintError arg.at arg.ty bound]
  in if A.null args || A.all (inferred <<< _.constraint) params then []
     else A.concat (A.zipWith check params args)

-- A default may only mention previously declared parameters. A nested
-- signature can shadow them with its own type parameters.
forwardRefs :: Array String -> Type -> Array Diagnostic
forwardRefs names t =
  let visit = forwardRefs names
  in case t of
    TNamed at name args | A.elem name names ->
      [diagnostic at 2744 "Type parameter defaults can only reference previously declared type parameters."]
    TNamed _ _ args -> A.concatMap (visit <<< _.ty) args
    TKeyOf el -> visit el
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
    _ | Just _ <- project (resolve defs) (apparent defs base) (apparent defs k) -> []
    _ | generic base || generic k ->
      [diagnostic start 2536 ("Type '" <> render k <> "' cannot be used to index type '" <> render base <> "'.")]
    _ | not (validKey k) -> [diagnostic at 2538 ("Type '" <> render k <> "' cannot be used as an index type.")]
    TLiteral literal _ ->
      [diagnostic at 2339 ("Property '" <> unquote literal <> "' does not exist on type '" <> render base <> "'.")]
    _ -> [diagnostic at 2537 ("Type '" <> render base <> "' has no matching index signature for type '" <> render k <> "'.")]

indexSignatureErrors :: Definitions -> Array Field -> Array Diagnostic
indexSignatureErrors defs fields = A.concatMap inspect fields
  where
  valid = case _ of
    TString -> true
    TNumber -> true
    TSymbol -> true
    TUnion ts -> A.all valid ts
    _ -> false
  literal = case _ of
    TLiteral _ _ -> true
    TNamed _ _ _ -> true
    TUnion ts -> A.any literal ts
    _ -> false
  inspect f = case f.kind of
    IndexKey key ->
      let k = resolve defs key
          errors = typeErrors defs key
          detail = " index type '" <> render f.ty <> "'."
          conflict prop = case prop.kind of
            IndexKey other | prop.at /= f.at && render (resolve defs other) == render k ->
              [diagnostic (f.at - 1) 2374 ("Duplicate index signature for type '" <> render k <> "'.")]
            IndexKey other | indexAccepts k (resolve defs other) && not (assignable defs prop.ty f.ty) ->
              [diagnostic (prop.at - 1) 2413 ("'" <> render other <> "' index type '" <> render prop.ty <> "' is not assignable to '" <> render k <> "'" <> detail)]
            _ | isNamed prop && indexAccepts k (TLiteral (show prop.name) TString) ->
              let actual = optional prop.optional prop.ty
              in if assignable defs actual f.ty then []
                 else [diagnostic prop.at 2411 ("Property '" <> prop.name <> "' of type '" <> render actual <> "' is not assignable to '" <> render k <> "'" <> detail)]
            _ -> []
      in if not (A.null errors) then errors
         else if literal k then [diagnostic f.at 1337 "An index signature parameter type cannot be a literal type or generic type. Consider using a mapped object type instead."]
         else if not (valid k) then [diagnostic f.at 1268 "An index signature parameter type must be 'string', 'number', 'symbol', or a template literal type."]
         else A.concatMap conflict fields
    _ -> []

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
        errors = case Map.lookup name defs of
          Just (Parameter _) -> arity []
          Just StaticParameter -> [diagnostic at 2302 "Static members cannot reference class type parameters."]
          Just (AliasBody ps _ _ _ _) -> arity ps
          Nothing
            | Library.owner name -> arity []
            | name == "Array" || name == "ReadonlyArray" -> arity [typeParam (-1) "T"]
            | otherwise -> case qualified defs name of
                Just _ -> arity []
                Nothing -> [ unknownName at name ]
    in errors <> A.concatMap (inspect <<< _.ty) args
  TKeyOf t -> inspect t
  TIndexed at base key -> inspect base <> inspect key <> indexedErrors defs at base key
  TArray t -> inspect t
  TUnion ts -> A.concatMap inspect ts
  TIntersection ts -> A.concatMap inspect ts
  TObject fs -> namedFieldErrors defs fs <> indexSignatureErrors defs fs
    <> A.concatMap (\f -> annotationCycle defs f <> inspect f.ty) fs
  TFunction names ps result ->
    let inner = typeErrors (parameters defs names)
    in parameterErrors defs names <> A.concatMap (\p -> inner p.ty) ps <> inner result
  _ -> []
  where
  inspect = typeErrors defs
