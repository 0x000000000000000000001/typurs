module Typurs.Check.Calls (call, invoke) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Async as Async
import Typurs.Check.Library as Library
import Typurs.Check.Interpolation as Interpolation
import Typurs.Check.Relation (Use(..), assignable, fieldsOf, intersect, mismatch)
import Typurs.Check.Scope (Typed)
import Typurs.Check.Validation (argumentErrors, typeErrors)
import Typurs.Check.Spread (isSpread, iterableType)
import Typurs.Check.Types
import Typurs.Syntax (FieldKind(..), TypeArg, TypeParam, Diagnostic, Expr(..), Param, Type(..), Stmt(..))

-- Callback parameters reverse the direction of inference. Keep their
-- upper bounds separate until all ordinary arguments and returns have
-- contributed, so argument order cannot change which evidence wins.
type Candidates = { inputs :: Substitution, outputs :: Substitution }

initial :: Candidates
initial = { inputs: Map.empty, outputs: Map.empty }

combine :: Definitions -> Candidates -> Substitution
combine defs table = Map.unionWith choose table.outputs table.inputs
  where
  choose value input = if assignable defs value input then value else input

inferFrom :: Definitions -> Array TypeParam -> Type -> Type -> Candidates -> Candidates
inferFrom defs names = go false 0 []
  where
  go contra depth active pattern actual table
    | depth > 64 = table
    | otherwise = case pattern, actual of
        TNamed _ name [], _ | A.any (\param -> param.name == name) names ->
          if contra then
            let narrower old = assignable defs actual old && not (assignable defs old actual)
            in case Map.lookup name table.inputs of
              _ | inferred actual -> table
              Just old | not (narrower old) -> table
              _ -> table { inputs = Map.insert name actual table.inputs }
          else if Map.member name table.outputs then table
          else table { outputs = Map.insert name actual table.outputs }
        -- Every constituent constrains the same argument. In particular
        -- a free type parameter can capture fields beyond a fixed shape.
        TIntersection parts, _ ->
          foldl (\m part -> go contra (depth + 1) active part actual m) table parts
        -- Reverse an identity map using the whole source. For a map over
        -- a key parameter, collect keys from every argument independently
        -- and combine them before contextual checking.
        TMapped m, _ | inferred m.rename -> case m.keys, m.value of
          TKeyOf owner@(TNamed _ n []), TIndexed _ (TNamed _ base []) (TNamed _ key [])
            | n == base && key == m.name && not contra ->
              go contra (depth + 1) active owner actual table
          TNamed _ n [], _ | not contra && A.any (\p -> p.name == n) names
            , obj@(TObject _) <- resolve defs actual ->
              let keys = keyType (resolve defs) obj
                  allKeys = case Map.lookup n table.outputs of
                    Nothing -> keys
                    Just prev -> union [prev, keys]
              in table { outputs = Map.insert n allKeys table.outputs }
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
        -- A promise input accepts the value itself or a thenable. Infer
        -- its inner argument when a promise is supplied.
        TUnion [p, TNamed _ "PromiseLike" [u]], _ | render p == render u.ty ->
          let candidate = case resolve defs actual of
                TNamed _ kind [a] | Async.recognized kind -> a.ty
                _ -> actual
          in go contra (depth + 1) active p candidate table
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
    in case resolve defs pattern, resolve defs actual of
      TTuple _ ps, TTuple _ ts -> foldl (\m f -> f m) table (A.zipWith step ps ts)
      TArray p, TArray a -> step p a table
      TReadonlyArray p, TArray a -> step p a table
      TReadonlyArray p, TReadonlyArray a -> step p a table
      TReadonlyArray p, TTuple _ ts -> step p (union ts) table
      TArray p, TTuple false ts -> step p (union ts) table
      TObject ps, TObject fields ->
        let -- A dictionary can be inferred from named properties. Use
            -- only keys covered by the index and prefer an explicit
            -- signature over the object's individual members.
            selected key f = case f.kind of
              IndexKey _ k -> indexAccepts key (resolve defs k)
              ComputedKey _ k -> indexAccepts key (resolve defs k)
              _ -> isNamed f && isPublic f && indexAccepts key (TLiteral (show f.name) TString)
            member m p = case A.find (sameField p) fields of
              Just f -> step p.ty f.ty m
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
      TFunction _ _ _, TObject fs -> case A.last (A.filter isCall fs) of
        Just f -> step pattern f.ty table
        Nothing -> table
      TFunction ns ps p, TFunction ms qs a ->
        let result = case p of
              TPredicate _ _ _ _ _ -> step p a table
              _ -> step p (returnValue a) table
            input x y = go (not contra) depth active x.ty y.ty
        in if A.null ns && A.null ms then
             foldl (\m f -> f m) result (A.zipWith input (runtimeParameters ps) (runtimeParameters qs))
           else result
      _, _ -> table

-- A rest parameter may use Array<T> or an alias of it. Normalize it
-- before arity checks and before inferring individual arguments.
callParameters :: Definitions -> Array Param -> Array Param
callParameters defs raw =
  let ps = runtimeParameters raw
      expand p = case resolve defs p.ty of
        array@(TArray _) -> p { ty = array }
        TReadonlyArray t -> p { ty = TArray t }
        _ -> p
  in case A.last ps of
    Just p | p.rest -> A.snoc (A.dropEnd 1 ps) (expand p)
    _ -> ps

rest :: Array Param -> Maybe Type
rest ps = A.last ps >>= Library.restType

-- A rest slot provides evidence for every remaining argument, including
-- ones beyond the written parameter list.
inferenceParams :: Array Param -> Int -> Array Param
inferenceParams ps count = case A.last ps of
  Just p | p.rest && count > A.length ps -> ps <> A.replicate (count - A.length ps) p
  _ -> ps

arityErrors :: Int -> Array Param -> Array Expr -> Array Diagnostic
arityErrors _ params args | A.length params == A.length args && not (A.any isSpread args) = []
arityErrors start params args =
  let hi = A.length params
      n = A.length args
      at = fromMaybe start (map first (A.index args hi))
      failure count = [ diagnostic at 2554 ("Expected " <> count <> " arguments, but got " <> show n <> ".") ]
      hasVoid = case _ of
        TVoid -> true
        TUnion members -> A.any hasVoid members
        _ -> false
      invalidSpread = case A.findIndex isSpread args of
        Just i -> case rest params of
          Just _ | i >= hi - 1 -> Nothing
          _ -> A.index args i
        Nothing -> Nothing
  in case invalidSpread, rest params of
    Just arg, _ -> [diagnostic (first arg) 2556 "A spread argument must either have a tuple type or be passed to a rest parameter."]
    _, Nothing | [p] <- params, Async.isResolver p && n == 0 ->
      if hasVoid p.ty then []
      else [diagnostic at 2794 "Expected 1 arguments, but got 0. Did you forget to include 'void' in your type argument to 'Promise'?"]
    _, Just _ ->
      let lo = required (A.dropEnd 1 params)
      in if n < lo then [diagnostic at 2555 ("Expected at least " <> show lo <> " arguments, but got " <> show n <> ".")] else []
    _, Nothing ->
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
        TObject fs ->
          let context f = case A.find (\item -> item.name == f.name) props of
                Just prop -> f { ty = hint f.ty prop.value }
                _ -> f { ty = TInfer }
              fields = A.filter (not <<< inferred <<< _.ty) (map context fs)
          in if A.null fields then TInfer else TObject fields
        _ -> TInfer
      hint _ _ = TInfer
      defer i arg = case arg, A.index params i of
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
        Arrow _ _ _ _ _ _, _ | callable (expectedAt Map.empty params i) -> Nothing
        _, _ -> Just (evaluate TInfer arg)
      callable t = case resolve defs t of
        TFunction _ _ _ -> true
        TObject fs -> A.any isCall fs
        TUnion ts -> A.length (A.filter callable ts) == 1
        _ -> false
      early = A.mapWithIndex defer args
      collect p result candidatesSoFar = case result of
        Just r -> inferFrom defs names (fromMaybe p.ty (Library.restType p)) r.ty candidatesSoFar
        Nothing -> candidatesSoFar
      candidates = combine defs (foldl (\m step -> step m) initial (A.zipWith collect (inferenceParams params (A.length args)) early))
      lookup name = fromMaybe TInfer (map widen (Map.lookup name candidates))
      table = instantiate names (map (lookup <<< _.name) names)
      -- A type parameter with no input evidence gives the callback a
      -- constrained or unknown parameter, never an implicit any. Leave
      -- the return position open for the callback's own inference.
      bind scope p =
        let ty = case Map.lookup p.name candidates of
              Just t -> if inferred p.constraint then widen t else t
              Nothing | not (inferred p.defaultType) -> substitute scope p.defaultType
              Nothing | not (inferred p.constraint) -> substitute scope p.constraint
              Nothing -> TUnknown
        in Map.insert p.name ty scope
      inputs = foldl bind Map.empty names
      shape t = case resolve defs t of
        TObject fs | Just f <- A.find isCall fs -> f.ty
        other -> other
      contextual full open = case shape full, shape open of
        TFunction [] ps _, TFunction [] _ result -> TFunction [] ps result
        TUnion xs, TUnion ys -> TUnion (A.zipWith contextual xs ys)
        _, _ -> open
      complete i arg = case A.index early i of
        Just (Just r) -> r
        _ ->
          let context = contextual (expectedAt inputs params i) (expectedAt table params i)
              checked = evaluate context arg
              -- Check the callback itself again against the final signature,
              -- retaining independent diagnostics from its body.
              issues = A.filter (\d -> d.code /= 2345 || d.at /= first arg) checked.errors
          in checked { errors = issues }
  in A.mapWithIndex complete args

-- Filter and find consume the checked callback signature, including an
-- explicitly declared guard, a named guard, or an inferred predicate.
predicateResult :: Definitions -> Maybe Typed -> Type -> Type
predicateResult defs (Just callback) result = case resolve defs callback.ty of
  TFunction [] _ (TPredicate _ _ 0 false target) | A.null callback.errors -> case result of
    TArray input | assignable defs target input -> TArray target
    TUnion ts | assignable defs target result -> case A.last ts of
      Just TUndefined -> optional true target
      _ -> result
    _ -> result
  _ -> result
predicateResult _ Nothing result = result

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
overload :: Definitions -> (Type -> Expr -> Typed) -> Int -> Array Type -> Array TypeArg -> Array Expr -> Array Expr -> Maybe Typed
overload defs evaluate at signatures explicit source args =
  let all = A.concatMap (case _ of
        fn@(TFunction _ _ _) -> [fn]
        TObject fields -> map _.ty (A.filter isCall fields)
        _ -> []) signatures
      viable = A.filter (case _ of
        TFunction names _ _ -> A.null explicit || (minimumArity names <= A.length explicit && A.length explicit <= A.length names)
        _ -> false) all
      accepts = case _ of
        TFunction _ ps _ -> A.null (arityErrors at (callParameters defs ps) args)
        _ -> false
      literal = case _ of
        TFunction _ ps _ -> A.any (case _ of
          {ty: TLiteral _ _} -> true
          _ -> false) ps
        _ -> false
      candidates = A.partition literal (A.filter accepts viable)
      single fn = applyCall defs evaluate at fn explicit source args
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
            candidate d = A.elem d.code [2322, 2344, 2345, 2353, 2559, 2739, 2741, 4104]
            trial fn = applyCall defs check at fn explicit source args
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
                TFunction _ ps _ -> Just { lo: required ps, hi: A.length ps, variadic: case rest ps of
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
invoke :: Definitions -> (Type -> Expr -> Typed) -> Int -> Expr -> Typed -> Array TypeArg -> Array Expr -> Typed
invoke defs evaluate start callee fn types args =
  let at = case callee of
        Member key _ _ -> key
        Optional (Member key _ _) -> key
        _ -> start
      target = if not (A.null fn.errors) && isAny fn.ty then TInfer else fn.ty
      result = call defs evaluate at target types args
      name = case _ of
        Identifier _ id -> Just id
        Member _ obj key -> map (\path -> path <> "." <> key) (name obj)
        _ -> Nothing
      locate d
        | d.at /= at = d
        | d.code == 2349, TUnknown <- resolve defs target = case name callee of
            Just path -> diagnostic start 18046 ("'" <> path <> "' is of type 'unknown'.")
            Nothing -> diagnostic start 2571 "Object is of type 'unknown'."
        | d.code == 2347 = d { at = start }
        | otherwise = d
  in if A.null result.errors then result else { ty: result.ty, errors: map locate result.errors }

call :: Definitions -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
call defs evaluate at fn explicit source
  | not (A.any isSpread source) = applyCall defs evaluate at fn explicit source source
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
          result = applyCall defs check at fn explicit source args
      in result { errors = A.concatMap _.errors parts <> map relocate result.errors }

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
  let hint = TReadonlyArray (TTuple true [TInfer, TInfer])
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

applyCall :: Definitions -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Array Expr -> Typed
applyCall defs evaluate at fn explicit source args =
  let tupleChoice (TTuple _ _) = true
      tupleChoice _ = false
      typeIssues = A.concatMap (typeErrors defs <<< _.ty) explicit
      noSignature errors =
        { ty: TAny
        , errors: typeIssues <> errors <> A.concatMap (\arg -> (evaluate TInfer arg).errors) args
        }
  in case resolve defs fn of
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
              actual = TTuple false (map _.ty typed)
              pos = fromMaybe at (map first (A.head args))
          in { ty: result, errors: if A.null errors then mismatch defs Argument pos actual p.ty else errors }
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
            | otherwise = arityErrors at params args
          typeArgs = if wrong || A.null explicit then [] else argumentErrors defs names explicit
          inferTypes = if generic then inferArguments defs evaluate names params args else []
          candidates = if generic then
              combine defs (foldl (\m step -> step m) initial (A.zipWith (\p r -> inferFrom defs names (fromMaybe p.ty (Library.restType p)) r.ty) (inferenceParams params (A.length args)) inferTypes))
            else instantiate names (map _.ty explicit)
          widenCandidate = case result of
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
            let bound = reduce (substitute table p.constraint)
                inferredType = case Map.lookup p.name candidates of
                  Just t | generic && p.modifier /= "const" && widenCandidate && inferred bound -> widen t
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
          predicate = case A.head params, A.head args of
            Just p, Just arg | Library.isPredicate p -> Just (evaluate p.ty arg)
            _, _ -> Nothing
          checkArg i _ | i == 0, Just callback <- predicate = callback.errors
          checkArg i arg =
            let target = case arg of
                  Arrow _ _ _ _ _ _ -> expectedAt substitution params i
                  _ | A.null arity -> expectedAt substitution params i
                  _ -> TInfer
            in case A.index inferTypes i of
              Nothing -> (evaluate target arg).errors
              Just r -> case arg of
                -- Generic inference uses the unconstrained literal. Check
                -- it as a fresh literal against the instantiated parameter
                -- so excess keys and context-dependent fields are visible.
                ObjectLit _ _ -> (evaluate target arg).errors
                _ -> r.errors <> mismatch defs Argument (first arg) r.ty target
          -- TypeScript selects the first incompatible argument, but other
          -- arguments can still contain independent errors such as TS2304.
          allErrors = A.concat (A.mapWithIndex checkArg args)
          errors = if A.length allErrors < 2 then allErrors else
            case A.find (\e -> e.code == 2345) allErrors of
              Nothing -> allErrors
              Just bad -> A.filter (\e -> e.code /= 2345 || e.at == bad.at) allErrors
          output = reduce (predicateResult defs predicate (substitute substitution result))
          issue d = case A.head params, A.head args of
            Just p, Just arg | Library.hasOverloads p result (A.length args) d.code (d.at == first arg) ->
              noMatch d
            _, _ -> d
      in { ty: output, errors: typeIssues <> typeArgs <> arity <> map issue errors }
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
         else case overload defs evaluate at parts explicit source args of
           Just selected -> selected
           Nothing -> noSignature [diagnostic at 2349 "This expression is not callable."]
    TObject fields | A.any isCall fields ->
      let signatures = map _.ty (A.filter isCall fields)
      in case signatures of
        [one] -> applyCall defs evaluate at one explicit source args
        _ -> applyCall defs evaluate at (TIntersection signatures) explicit source args
    TObject fields -> case A.find isConstruct fields of
      Just _ -> noSignature [diagnostic at 2348 ("Value of type '" <> describeType fn <> "' is not callable. Did you mean to include 'new'?")]
      Nothing -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> describeType fn <> "' has no call signatures.")]
    TAny | not (A.null explicit) -> noSignature [diagnostic at 2347 "Untyped function calls may not accept type arguments."]
    ty | isAny ty -> noSignature []
    ty -> noSignature [diagnostic at 2349 ("This expression is not callable.\n  Type '" <> describeType (widen ty) <> "' has no call signatures.")]
