module Typurs.Check.Calls (call) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Library as Library
import Typurs.Check.Relation (Use(..), assignable, mismatch)
import Typurs.Check.Scope (Typed)
import Typurs.Check.Scope as Scope
import Typurs.Check.Validation (argumentErrors, typeErrors)
import Typurs.Check.Types
import Typurs.Syntax (TypeArg, TypeParam, Diagnostic, Expr(..), Param, Type(..), Stmt(..))

-- Infer from corresponding positions. Repeated occurrences of a type
-- parameter keep the first candidate and are checked against it below.
inferFrom :: Definitions -> Array TypeParam -> Type -> Type -> Substitution -> Substitution
inferFrom defs names = go 0 []
  where
  go depth active pattern actual table
    | depth > 64 = table
    | otherwise = case pattern, actual of
        TNamed _ name [], _ | A.any (\param -> param.name == name) names ->
          if Map.member name table then table else Map.insert name actual table
        -- Matching constructors expose their type arguments directly.
        -- Expanding both definitions here can generate an unbounded series
        -- of larger structures in a type like Tree<Tree<T>>.
        TNamed _ x ps, TNamed _ y ts | x == y && A.length ps == A.length ts ->
          foldl (\m f -> f m) table (A.zipWith (\p t -> go (depth + 1) active p.ty t.ty) ps ts)
        TNamed _ x _, TNamed _ y _ ->
          let pair = { pattern: x, actual: y }
          in if A.elem pair active then table
             else structural (depth + 1) (A.cons pair active) pattern actual table
        _, _ -> structural (depth + 1) active pattern actual table

  structural depth active pattern actual table =
    let step = go depth active
    in case resolve defs pattern, resolve defs actual of
      TArray p, TArray a -> step p a table
      TObject ps, TObject fields ->
        foldl (\m p -> case A.find (sameField p) fields of
          Nothing -> m
          Just f -> step p.ty f.ty m) table ps
      TFunction _ _ p, TFunction _ _ a -> step p a table
      _, _ -> table

rest :: Array Param -> Maybe Type
rest ps = A.last ps >>= Library.restType

arityErrors :: Int -> Array Param -> Array Expr -> Array Diagnostic
arityErrors start params args =
  let hi = A.length params
      n = A.length args
      at = fromMaybe start (map first (A.index args hi))
      failure count = [ diagnostic at 2554 ("Expected " <> count <> " arguments, but got " <> show n <> ".") ]
  in case rest params of
    Just _ ->
      let lo = required (A.dropEnd 1 params)
      in if n < lo then failure ("at least " <> show lo) else []
    Nothing ->
      let lo = required params
      in if n < lo || n > hi then failure (if lo == hi then show lo else show lo <> "-" <> show hi)
         else []

expectedAt :: Substitution -> Array Param -> Int -> Type
expectedAt table params i =
  case A.index params i of
    Just p -> case Library.restType p of
      Just t -> substitute table t
      Nothing -> optional p.optional (substitute table p.ty)
    Nothing -> fromMaybe TInfer (map (substitute table) (rest params))

-- Infer from ordinary arguments before context-dependent lambdas, even when
-- the callback appears first. Unsolved output variables must remain open
-- while checking the callback body so its return type can be inferred.
inferArguments :: Definitions -> (Type -> Expr -> Typed) -> Array TypeParam -> Array Param -> Array Expr -> Array Typed
inferArguments defs evaluate names params args =
  let defer i arg = case arg, A.index params i of
        Arrow _ _ _ _ _ _, Just p -> case resolve defs p.ty of
          TFunction _ _ _ -> Nothing
          _ -> Just (evaluate TInfer arg)
        _, _ -> Just (evaluate TInfer arg)
      early = A.mapWithIndex defer args
      collect p result candidatesSoFar = case result of
        Just r -> inferFrom defs names (fromMaybe p.ty (Library.restType p)) r.ty candidatesSoFar
        Nothing -> candidatesSoFar
      candidates = foldl (\m step -> step m) Map.empty (A.zipWith collect params early)
      lookup name = fromMaybe TInfer (map widen (Map.lookup name candidates))
      table = instantiate names (map (lookup <<< _.name) names)
      complete i arg = case A.index early i of
        Just (Just r) -> r
        _ ->
          let context = expectedAt table params i
              checked = evaluate context arg
              -- Check the callback itself again against the final signature,
              -- retaining independent diagnostics from its body.
              issues = A.filter (\d -> d.code /= 2345 || d.at /= first arg) checked.errors
          in checked { errors = issues }
  in A.mapWithIndex complete args

-- A direct equality test on a callback parameter can be a type predicate.
-- Reuse the same branch narrowing as an if statement. Arbitrary truthy
-- returns, compound callbacks and explicit boolean results do not qualify.
predicateResult :: Definitions -> Array Param -> Array Expr -> Type -> Type
predicateResult defs params args result = case A.head params, A.head args of
  Just p, Just (Arrow _ _ [arg] TInfer _ [Return _ condition]) | Library.isPredicate p ->
    case p.ty, condition of
      TFunction _ ps _, Binary _ op _ _ | A.elem op ["===", "!==", "==", "!="] -> case A.head ps of
        Just input ->
          let env = Scope.bind (Scope.empty { defs = defs }) arg.at "parameter" arg.name input.ty true
              narrowed = Scope.narrow env condition true
          in case Map.lookup arg.name narrowed.values, result of
            Just value, TArray _ -> TArray value.ty
            Just value, TUnion [_, TUndefined] -> optional true value.ty
            _, _ -> result
        _ -> result
      _, _ -> result
  _, _ -> result

-- Choose an overload when the number of parameters or type arguments
-- distinguishes the signatures. Leave the actual compatibility check to call.
overload :: Array Type -> Array TypeArg -> Array Expr -> Maybe Type
overload signatures explicit args =
  let viable = A.filter (case _ of
        TFunction names _ _ -> A.null explicit || (minimumArity names <= A.length explicit && A.length explicit <= A.length names)
        _ -> false) signatures
      accepts = case _ of
        TFunction _ ps _ -> A.null (arityErrors 0 ps args)
        _ -> false
  in case A.find accepts viable of
    Just t -> Just t
    Nothing -> A.head viable

call :: Definitions -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
call defs evaluate at fn explicit args =
  let typeIssues = A.concatMap (typeErrors defs <<< _.ty) explicit
      noSignature errors =
        { ty: TAny
        , errors: typeIssues <> errors <> A.concatMap (\arg -> (evaluate TInfer arg).errors) args
        }
  in case resolve defs fn of
    TFunction names params result ->
      let generic = not (A.null names) && A.null explicit
          lo = minimumArity names
          hi = A.length names
          wrong = not (A.null explicit) && (A.length explicit < lo || A.length explicit > hi)
          count = if lo == hi then show hi else show lo <> "-" <> show hi
          position = fromMaybe (at + 2) (map _.at (A.head explicit))
          arity = if wrong then [diagnostic position 2558 ("Expected " <> count <> " type arguments, but got " <> show (A.length explicit) <> ".")]
                  else arityErrors at params args
          typeArgs = if wrong then [] else argumentErrors defs names explicit
          inferTypes = if generic then inferArguments defs evaluate names params args else []
          candidates = if generic then
              foldl (\m step -> step m) Map.empty (A.zipWith (\p r -> inferFrom defs names (fromMaybe p.ty (Library.restType p)) r.ty) params inferTypes)
            else instantiate names (map _.ty explicit)
          widenCandidate = case result of
            TNamed _ name [] -> not (A.any (\p -> p.name == name) names) || A.length params > 1
            _ -> true
          choose table p =
            let bound = substitute table p.constraint
                inferredType = case Map.lookup p.name candidates of
                  Just t | generic && widenCandidate && inferred bound -> widen t
                  Just t -> t
                  Nothing | not (inferred p.defaultType) -> substitute table p.defaultType
                  Nothing | not (inferred bound) -> bound
                  _ -> TUnknown
                actual
                  | wrong = TInfer
                  | generic && not (inferred bound) && not (assignable defs inferredType bound) = bound
                  | otherwise = inferredType
            in Map.insert p.name actual table
          substitution = if generic || wrong then foldl choose Map.empty names else candidates
          checkArg i arg =
            let target = case arg of
                  Arrow _ _ _ _ _ _ -> expectedAt substitution params i
                  _ | A.null arity -> expectedAt substitution params i
                  _ -> TInfer
            in case A.index inferTypes i of
              Nothing -> (evaluate target arg).errors
              Just r -> case arg of
                ObjectLit _ _ | not (assignable defs r.ty target) -> (evaluate target arg).errors
                _ -> r.errors <> mismatch defs Argument (first arg) r.ty target
          -- TypeScript selects the first incompatible argument, but other
          -- arguments can still contain independent errors such as TS2304.
          allErrors = A.concat (A.mapWithIndex checkArg args)
          errors = if A.length allErrors < 2 then allErrors else
            case A.find (\e -> e.code == 2345) allErrors of
              Nothing -> allErrors
              Just bad -> A.filter (\e -> e.code /= 2345 || e.at == bad.at) allErrors
          output = predicateResult defs params args (substitute substitution result)
          issue d = case A.head params, A.head args of
            Just p, Just arg | Library.hasOverloads p result (A.length args) d.code (d.at == first arg) ->
              diagnostic d.at 2769 ("No overload matches this call.\n  The last overload gave the following error.\n    " <> d.message)
            _, _ -> d
      in { ty: output, errors: typeIssues <> typeArgs <> arity <> map issue errors }
    TIntersection signatures -> case overload signatures explicit args of
      Just selected -> call defs evaluate at selected explicit args
      Nothing -> noSignature [diagnostic at 2349 "This expression is not callable."]
    TObject fields | A.any isCall fields ->
      let signatures = map _.ty (A.filter isCall fields)
      in case signatures of
        [one] -> call defs evaluate at one explicit args
        _ -> call defs evaluate at (TIntersection signatures) explicit args
    TObject fields -> case A.find isConstruct fields of
      Just _ -> noSignature [diagnostic at 2348 ("Value of type '" <> render fn <> "' is not callable. Did you mean to include 'new'?")]
      Nothing -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> render fn <> "' has no call signatures.")]
    ty | isAny ty -> noSignature []
    ty -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> render (widen ty) <> "' has no call signatures.")]
