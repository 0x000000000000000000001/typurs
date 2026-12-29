module Typurs.Check.Conditional (reduce, replaceInferences, pending) where

import Prelude
import Data.Array as A
import Data.Foldable (foldM, foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Async as Async
import Typurs.Check.Mapped as Mapped
import Typurs.Check.TypeModel
import Typurs.Check.Structural (intersectWith)
import Typurs.Check.Template as Template
import Typurs.Memo (memoTypeInScope, reuseTypeValue, withTypeMemo)
import Typurs.Syntax (Definition(..), syntheticTuple, FieldKind(..), Type(..))

-- An unresolved check remains symbolic until the caller instantiates it.
-- In particular, a constraint is not the eventual choice of the caller.
pending :: Definitions -> Type -> Boolean
pending defs ty = case ty of
  TString -> false
  TNumber -> false
  TBoolean -> false
  TVoid -> false
  TUndefined -> false
  TNull -> false
  TAny -> false
  TUnknown -> false
  TNever -> false
  TSymbol -> false
  TBigInt -> false
  TInfer -> false
  TLiteral _ _ -> false
  TUnique _ _ -> false
  TNonPrimitive -> false
  TNonNullUnknown -> false
  TEnumMember _ _ _ _ -> false
  TObject _ -> false
  TNamed _ "#outer#this" [] -> case lookupDef "this" defs of
    Just (Parameter bound) -> not (sameType bound TNever)
    _ -> true
  TNamed _ n [] -> case lookupDef n defs of
    Just (Parameter bound) -> not (sameType bound TNever)
    _ -> false
  _ -> withTypeMemo (\_ -> pendingMemo defs ty)

pendingMemo :: Definitions -> Type -> Boolean
pendingMemo defs ty = case ty of
  TNamed _ "#outer#this" [] -> case lookupDef "this" defs of
    Just (Parameter bound) -> not (sameType bound TNever)
    _ -> true
  TNamed _ n [] -> case lookupDef n defs of
    Just (Parameter bound) -> not (sameType bound TNever)
    _ -> false
  TNamed _ _ _ -> memoTypeInScope defs ty pendingStep
  TIntersection _ -> memoTypeInScope defs ty pendingStep
  TUnion _ -> memoTypeInScope defs ty pendingStep
  TConditional _ _ _ _ _ -> memoTypeInScope defs ty pendingStep
  TMapped _ -> memoTypeInScope defs ty pendingStep
  TIndexed _ _ _ -> memoTypeInScope defs ty pendingStep
  TKeyOf _ -> memoTypeInScope defs ty pendingStep
  TTuple _ _ -> memoTypeInScope defs ty pendingStep
  TFunction _ _ _ -> memoTypeInScope defs ty pendingStep
  TArray t -> pendingMemo defs t
  TReadonlyArray t -> pendingMemo defs t
  TSlot _ _ _ _ t -> pendingMemo defs t
  TTemplate _ slots -> A.any (pendingMemo defs <<< _.ty) slots
  _ -> false

pendingStep :: Definitions -> Type -> Boolean
pendingStep defs = case _ of
  TNamed _ n args -> case lookupDef n defs of
    Just (Parameter bound) -> not (sameType bound TNever)
    _ -> A.any (pendingMemo defs <<< _.ty) args
  TConditional binder probe bound yes no ->
    let delIf acc k = if memberDef k acc.d then { d: Map.delete k acc.d, ch: true } else acc
        local0 = if binder == "" then { d: defs, ch: false } else delIf { d: defs, ch: false } binder
        res = foldl (\acc p -> delIf acc p.name) local0 (inferences bound)
        checkLocal t = if not res.ch then pendingMemo defs t else pending res.d t
    in pendingMemo defs probe || checkLocal bound || checkLocal yes || checkLocal no
  TMapped m ->
    let checkLocal t = if not (memberDef m.name defs) then pendingMemo defs t else pending (Map.delete m.name defs) t
    in pendingMemo defs m.keys || checkLocal m.rename || checkLocal m.value
  TKeyOf owner -> pendingMemo defs owner
  TIndexed _ owner key ->
    let isAnyBase = case _ of
          TAny -> true
          TIndexed _ o _ -> isAnyBase o
          _ -> false
    in if isAnyBase owner then false else pendingMemo defs owner || pendingMemo defs key
  TFunction ns ps ret ->
    let res = foldl (\acc p -> if memberDef p.name acc.d then { d: Map.delete p.name acc.d, ch: true } else acc) { d: defs, ch: false } ns
        checkLocal t = if not res.ch then pendingMemo defs t else pending res.d t
    in A.any (checkLocal <<< _.constraint) ns || A.any (checkLocal <<< _.ty) ps || checkLocal ret
  TTuple _ ts -> A.any (pendingMemo defs) ts
  TUnion ts -> A.any (pendingMemo defs) ts
  TIntersection ts -> A.any (pendingMemo defs) ts
  _ -> false

pendingObject :: Definitions -> Type -> Boolean
pendingObject defs = case _ of
  TObject fs ->
    let localDefs = Map.delete "this" defs
        fieldPending f = pendingObject localDefs f.ty || case f.kind of
          ComputedKey _ k -> pendingObject localDefs k
          ComputedMethod k -> pendingObject localDefs k
          IndexKey _ k -> pendingObject localDefs k
          AccessorKey a -> pendingObject localDefs a.key || pendingObject localDefs a.write
          _ -> false
    in A.any fieldPending fs
  TUnion ts -> A.any (pendingObject defs) ts
  TIntersection ts -> A.any (pendingObject defs) ts
  TArray t -> pendingObject defs t
  TReadonlyArray t -> pendingObject defs t
  TTuple _ ts -> A.any (pendingObject defs) ts
  TSlot _ _ _ _ t -> pendingObject defs t
  other -> pending defs other

-- Replace the infer declarations, not other references with the same
-- spelling. A nested conditional introduces an independent set of binders.
replaceInferences :: (Int -> String -> Type -> Type) -> Type -> Type
replaceInferences f = go
  where
  go = case _ of
    TInference at n bound -> f at n (go bound)
    TConditional binder probe bound yes no -> TConditional binder (go probe) bound (go yes) (go no)
    TNamed at n args -> TNamed at n (map (\p -> p { ty = go p.ty }) args)
    TKeyOf owner -> TKeyOf (go owner)
    TIndexed at base key -> TIndexed at (go base) (go key)
    TMapped m -> TMapped (m { keys = go m.keys, rename = go m.rename, value = go m.value })
    TArray t -> TArray (go t)
    TReadonlyArray t -> TReadonlyArray (go t)
    TTemplate h ps -> TTemplate h (map (\p -> p { ty = go p.ty }) ps)
    TSlot at n o r t -> TSlot at n o r (go t)
    TTuple ro ts -> TTuple ro (map go ts)
    TUnion ts -> TUnion (map go ts)
    TIntersection ts -> TIntersection (map go ts)
    TObject fs -> TObject (map (mapField go) fs)
    TFunction ns ps ret -> TFunction ns (map (\p -> p { ty = go p.ty }) ps) (go ret)
    t -> t

-- Gather candidates, then check the instantiated pattern using the ordinary
-- relation. A matching field alone cannot satisfy unrelated requirements.
inferPattern :: Definitions -> (Type -> Type) -> (Type -> Type) -> Type -> Type -> Substitution
inferPattern defs expand match pattern actual =
  map finalize (go false false 0 [] pattern actual Map.empty)
  where
  finalize { co, contra, lowCo, lowContra }
    | not (A.null co) = union co
    | Just { head, tail } <- A.uncons contra = foldl (\a b -> intersectTypes [a, b]) head tail
    | not (A.null lowCo) = union lowCo
    | Just { head, tail } <- A.uncons lowContra = foldl (\a b -> intersectTypes [a, b]) head tail
    | otherwise = TInfer
  go isContra isLow depth active pat src table
    | depth > 64 = table
    -- Only a subtree containing one of this conditional's infer binders
    -- can contribute a candidate. The final relation below still checks
    -- every member, including constraints unrelated to the captures.
    | depth > 0 && not (hasInference pat) = table
    | otherwise =
        let collect = go isContra isLow (depth + 1) active
            pairs ps vs = foldZip (\m p v -> collect p v m) table ps vs
            -- A blocked binder is in scope, but contributes no evidence.
            -- Other occurrences can still supply its actual candidate.
            blocked acc p = if Map.member p.name acc then acc else Map.insert p.name { co: [], contra: [], lowCo: [], lowContra: [] } acc
            remember name t = Map.insert name (case Map.lookup name table of
              Just prev ->
                if isLow then
                  if isContra then prev { lowContra = A.snoc prev.lowContra t }
                  else prev { lowCo = A.snoc prev.lowCo t }
                else if isContra then prev { contra = A.snoc prev.contra t }
                else prev { co = A.snoc prev.co t }
              Nothing ->
                if isLow then
                  if isContra then { co: [], contra: [], lowCo: [], lowContra: [t] }
                  else { co: [], contra: [], lowCo: [t], lowContra: [] }
                else if isContra then { co: [], contra: [t], lowCo: [], lowContra: [] }
                else { co: [t], contra: [], lowCo: [], lowContra: [] }) table
            structural nextActive =
              let collectS = go isContra isLow (depth + 1) nextActive
                  collectContra = go (not isContra) isLow (depth + 1) nextActive
                  pairsS ps vs = foldZip (\m p v -> collectS p v m) table ps vs
                  pairsContra ps vs = foldZip (\m p v -> collectContra p v m) table ps vs
              in case match pat, if isGlobalThisQuery defs src then src else expand src of
                TNamed _ "NoInfer" [_], _ -> foldl blocked table (inferences pat)
                p', TUnion ss | (case p' of
                  TUnion _ -> false
                  _ -> true) -> foldl (\m s -> collectS p' s m) table ss
                TArray p, TArray a -> collectS p a table
                TReadonlyArray p, TArray a -> collectS p a table
                TReadonlyArray p, TReadonlyArray a -> collectS p a table
                TArray p, TTuple { readonly: false } ts -> collectS p (union ts) table
                TReadonlyArray p, TTuple _ ts -> collectS p (union ts) table
                TTuple _ ps, TTuple _ vs -> case A.findIndex restSlot ps of
                  Just pos | Just (TSlot _ _ _ _ param) <- A.index ps pos ->
                    let trailing = A.length ps - pos - 1
                        end = A.length vs - trailing
                        combined = A.take pos vs <> [syntheticTuple false (A.take (end - pos) (A.drop pos vs))] <> A.drop end vs
                        remove (TSlot _ _ _ _ inner) = inner
                        remove other = other
                    in pairsS (map remove ps) (map slotType combined)
                  _ -> pairsS (map slotType ps) (map slotType vs)
                TFunction _ ps r, TFunction ns qs t ->
                  let project = substitute (signatureBounds ns)
                      qMapped = map (\q -> q { ty = project q.ty }) qs
                      paramTable = case A.last ps of
                        Just restP | restP.rest, hasInference restP.ty ->
                          let fixed = A.dropEnd 1 ps
                              nFixed = A.length fixed
                              headTable = pairsContra (map _.ty fixed) (map _.ty (A.take nFixed qMapped))
                              tailTuple = parameterTuple (A.drop nFixed qMapped)
                          in collectContra restP.ty tailTuple headTable
                        _ -> pairsContra (map _.ty ps) (map _.ty qMapped)
                  in collectS r (project t) paramTable
                p'@(TFunction _ _ _), TObject fs | Just callField <- A.last (A.filter isCall fs) ->
                  collectS p' callField.ty table
                p'@(TFunction _ _ _), TIntersection parts ->
                  let isFnPart = case _ of
                        TFunction _ _ _ -> true
                        TObject fs -> A.any isCall fs
                        _ -> false
                  in case A.last (A.filter isFnPart (map expand parts)) of
                    Just callPart -> collectS p' callPart table
                    Nothing -> table
                TPredicate _ _ _ _ p, TPredicate _ _ _ _ a -> collectS p a table
                TObject fs, source ->
                  -- The same property can be declared by several constituents.
                  -- Merge the declarations before collecting candidates so
                  -- their types intersect instead of forming a candidate union.
                  let members = case source of
                        TIntersection parts -> intersectWith (const expand) defs parts
                        TNamed _ name [arg] | Async.recognized name -> TObject (Async.fields name arg.ty)
                        _ -> source
                      mbIdx = case members of
                        TObject gs | A.length gs * A.length fs >= 64 -> Just (fieldIndexOf members)
                        _ -> Nothing
                      field p = case members of
                        _ | isGlobalThisQuery defs members && isNamed p -> case lookupDef ("@globalVal#" <> p.name) defs of
                          Just (AliasBody _ ty _ _ _) -> Just ty
                          _ -> case globalWindowFallback defs of
                            Just win -> case expand win of
                              TObject gs -> map _.ty (A.find (\g -> isNamed g && g.name == p.name) gs)
                              _ -> Nothing
                            Nothing -> Nothing
                        TObject gs -> map _.ty (findFieldIndexed mbIdx gs p)
                        -- An array, function or primitive with extra properties
                        -- need not have an object-only intersection shape.
                        TIntersection _ | isNamed p -> project expand source (TLiteral (show p.name) TString)
                        _ -> Nothing
                      capture m p
                        | not (hasInference p.ty) = m
                        | otherwise = case field p of
                            -- Match the optional marker before inferring the
                            -- value. A standalone undefined is still evidence.
                            Just ty | p.optional, TUnion parts <- expand ty
                              , A.any (sameType TUndefined) parts ->
                                collectS p.ty (union (A.filter (not <<< sameType TUndefined) parts)) m
                            Just ty -> collectS p.ty ty m
                            Nothing | p.optional -> foldl blocked m (inferences p.ty)
                            Nothing -> m
                  in foldl capture table fs
                TIntersection ps, t -> foldl (\m p -> collectS p t m) table ps
                TUnion ps, src' ->
                  let split = A.partition hasInference ps
                      sameExpanded d a b
                        | sameType a b = true
                        | d >= 6 = false
                        | otherwise = case expand a, expand b of
                            TObject fs, TObject gs | A.length fs == A.length gs ->
                              A.all identity (A.zipWith (\f g ->
                                f.name == g.name && f.optional == g.optional && sameExpanded (d + 1) f.ty g.ty) fs gs)
                            ea, eb -> sameType ea eb
                      dropFixed s = A.any (\fixed -> sameExpanded 0 fixed s) split.no
                      remaining = case src' of
                        TUnion ss -> A.filter (not <<< dropFixed) ss
                        _ -> if dropFixed src' then [] else [src']
                  in case split.yes, remaining of
                    [], _ -> table
                    ones, [] ->
                      let fallbackSrc = case src' of
                            TUnion _ -> src'
                            _ -> src
                      in foldl (\m p -> go isContra true (depth + 1) nextActive p fallbackSrc m) table ones
                    ones, [s] -> foldl (\m p -> collectS p s m) table ones
                    ones, ss -> foldl (\m p -> collectS p (union ss) m) table ones
                _, _ -> table
        in case pat, src of
          TInference _ n _, _ -> remember n src
          -- Reverse keyof inference uses string names. A broad string
          -- yields an index signature, a literal yields a named property.
          TKeyOf (TInference _ n _), _ -> case expand src of
            TString -> remember n (recordType expand TString (TObject []))
            key@(TLiteral _ TString) -> remember n (recordType expand key TAny)
            _ -> table
          TMapped m, _ | TInference _ n _ <- m.keys, inferred m.rename ->
            let keys = keyType expand (expand src)
                concrete = TMapped (m { keys = keys })
            in case keys of
              TNever -> collect m.value TNever (remember n keys)
              _ -> collect concrete src (remember n keys)
          -- Matching maps infer from the concrete named properties first.
          -- Index signatures still have to satisfy the resulting pattern.
          -- On an empty domain use the source template at the empty key.
          TMapped target, TMapped source
            | inferred target.rename, inferred source.rename, sameType source.keys target.keys
            , TInference _ n _ <- target.value, TObject fields <- expand src ->
              case A.filter isNamed fields of
                [] | A.null fields -> remember n (substitute (Map.singleton source.name TNever) source.value)
                [] -> collect pat (expand src) table
                named -> remember n (union (map _.ty named))
          TTemplate h ps, TLiteral raw TString ->
            let -- Expand a separator alias without erasing any infer sites.
                slot p = if hasInference p.ty then p else p { ty = expand p.ty }
                capture p text = case p.ty of
                  TInference _ _ bound -> Template.capture expand bound text
                  _ -> TLiteral (show text) TString
            in case Template.splitLiteral h (map slot ps) (unquote raw) of
              Just values -> pairs (map _.ty ps) (A.zipWith capture ps values)
              _ -> table
          TNamed _ n ps, TNamed _ m vs | n == m -> pairs (map _.ty ps) (map _.ty vs)
          TNamed _ n ps, TQuery at name parts
            | TNamed _ m vs <- (queryTarget defs expand at name parts).ty
            , n == m -> pairs (map _.ty ps) (map _.ty vs)
          _, TUnion ss | (case pat of
            TUnion _ -> false
            _ -> true) -> foldl (\m s -> collect pat s m) table ss
          TNamed _ x _, TNamed _ y _ | x /= y ->
            if A.any (\a -> a.x == x && a.y == y && sameType a.pat pat) active then table
            else structural (A.cons { x, y, pat } active)
          _, _ -> structural active

-- Keep the generic arguments of the original reference for inference.
-- Expanding both sides to their member lists loses unused parameters,
-- including the payload of an empty generic interface. Follow only aliases
-- whose bodies are references, leaving structural matching as the fallback.
reference :: Definitions -> Type -> Type -> Type -> Type
reference defs (TNamed _ target _) raw fallback = go [] raw
  where
  go path t@(TNamed at name args)
    | name == target
    , Just (AliasBody params _ _ _ _) <- lookupDef name defs
    , A.length args < A.length params && A.length args >= minimumArity params =
        let bindings = instantiate params (map _.ty args)
            fill p = { at: p.at, ty: fromMaybe TUnknown (Map.lookup p.name bindings) }
        in TNamed at name (map fill params)
    | name == target = t
    | A.length path < 64 && not (A.elem name path)
    , Just (AliasBody params body@(TNamed _ _ _) _ _ _) <- lookupDef name defs =
        go (A.cons name path) (substitute (instantiate params (map _.ty args)) body)
  go _ _ = fallback
reference _ (TMapped _) raw@(TMapped _) _ = raw
reference _ _ _ fallback = fallback

-- A relation needs the expanded result. A diagnostic needs the name
-- selected by the same test, before the branch loses its declaration.
reduce
  :: Definitions
  -> (Type -> Type)
  -> (Type -> Type)
  -> (Type -> Type)
  -> (Type -> Type -> Boolean)
  -> (Type -> Type -> Type -> Boolean)
  -> (Type -> Type -> Type)
  -> Maybe Type
  -> Type
  -> Type
reduce defs expand match finish compatible objects prepare raw = case _ of
  original@(TConditional binder test pattern yes no) ->
    let value = if isGlobalThisQuery defs test then test else expand test
        distribute = binder /= ""
        -- Hoist loop-invariant pattern analysis once when distributing over a union.
        invPat = distribute && not (mayReferTo (_ == binder) pattern)
        invCaptures = if invPat then inferences pattern else []
        invNoCap = invPat && A.null invCaptures
        invExpanded = if invNoCap then expand pattern else TNever
        invDiscs = case invExpanded of
          TObject patFs | invNoCap && not (A.null patFs) -> extractUnitDiscriminants invExpanded patFs
          _ -> []
        -- A template with a single choice per slot can be
        -- compared as a string pattern even when its parameters
        -- still matter for indexed access. A union in a slot
        -- may distribute to several patterns on instantiation.
        deferred (TTemplate _ slots) = A.any unsettled slots
        -- Tuple wrapping disables distribution. It must not keep
        -- a concrete indexed read deferred after instantiation.
        deferred (TTuple _ slots) = A.any deferred slots
        deferred (TSlot _ _ _ _ slot) = deferred slot
        deferred read@(TIndexed _ _ _) = pending defs (expand read)
        -- Members of a projected mapped type can be conditional
        -- expressions in their own right. Recheck them after key
        -- substitution before deferring the whole union.
        deferred choice@(TConditional _ _ _ _ _) = case expand choice of
          TConditional _ _ _ _ _ -> true
          TUnion parts -> A.any (pending defs <<< expand) parts
          other -> pending defs other
        deferred (TIntersection parts) = A.any deferred parts
        -- A key query in a union can reduce to a concrete domain
        -- after substitution, including an empty set of keys.
        deferred key@(TKeyOf _) = pending defs (expand key)
        deferred (TUnion parts) = A.any deferredMember parts
        deferred other = pending defs other
        -- Substitution can close a projected key domain. An object or
        -- signature can still contain open parameters after expansion.
        deferredMember t@(TNamed _ _ args) | not (A.null args) && pending defs t =
          not (literalDomain (expand t))
        deferredMember other = deferred other
        literalDomain = case _ of
          TNever -> true
          TLiteral _ _ -> true
          TUnion ts -> A.all literalDomain ts
          _ -> false
        unsettled { ty: alternatives@(TUnion _) } = pending defs alternatives
        unsettled _ = false
        invExpandedSafe = invNoCap && not (A.null invDiscs) && not (deferred invExpanded) && not (pendingObject defs invExpanded)
        noIsNever = case no of
          TNever -> true
          _ -> false
        hasComputedField fs = A.any (\f -> case f.kind of
          ComputedKey _ _ -> true
          ComputedMethod _ -> true
          _ -> false) fs
        fastDisjointObj ty = case ty of
          TObject armFs -> not (hasComputedField armFs) && objectsDisjointByDiscs false invDiscs ty armFs
          TNamed _ nm [] -> case lookupDef nm defs of
            Just (AliasBody [] armObj@(TObject armFs) _ _ _) | not (hasComputedField armFs) ->
              objectsDisjointByDiscs false invDiscs armObj armFs
            _ -> false
          _ -> false
        select _ TNever | distribute = TNever
        select evidence t@(TIntersection _) | distribute && not (pending defs t) = case prepare t pattern of
          TNever -> TNever
          projected -> branch evidence t projected
        select evidence t = branch evidence t t
        branch evidence t tested =
          let pat = if invPat then pattern else substitute (if distribute then Map.singleton binder t else Map.empty) pattern
              captures = if invPat then invCaptures else inferences pat
              noCap = A.null captures
              expanded = if invNoCap then invExpanded else expand (if noCap then pat else replaceInferences fill pat)
              -- Fast path for distributive literal-discriminant checks (e.g. Extract/Exclude
              -- over large discriminated unions): reject mismatched literal tags before
              -- building substitution maps or running full structural object checks.
              fastLiteralReject = invNoCap && not (A.null invDiscs) && case tested of
                TObject armFs -> objectsDisjointByDiscs false invDiscs tested armFs
                TNamed _ nm [] -> case lookupDef nm defs of
                  Just (AliasBody [] armObj@(TObject armFs) _ _ _) | not (hasComputedField armFs) ->
                    objectsDisjointByDiscs false invDiscs armObj armFs
                  _ -> case expand tested of
                    armObj@(TObject armFs) -> objectsDisjointByDiscs false invDiscs armObj armFs
                    _ -> false
                _ -> false
              env = if distribute then Map.singleton binder t else Map.empty
              -- Use the projected object for a single required member,
              -- but keep the full subject for the distributed binder.
              subject = if noCap then evidence else reference defs pat evidence tested
              -- A missing optional field or NoInfer contributes no
              -- candidate. Use its bound only after checking every
              -- occurrence for positive evidence.
              fallback table p =
                if not (inferred p.constraint) then p.constraint
                else case impliedInferenceConstraint defs pat p.name of
                  Just c | not (mayReferTo (_ == p.name) c) -> substitute table c
                  _ -> TUnknown
              defaultChoice table p = case Map.lookup p.name table of
                Just TInfer -> Map.insert p.name (fallback table p) table
                Nothing -> Map.insert p.name (fallback table p) table
                _ -> table
              rawChoices = if noCap then Map.empty else inferPattern defs expand match pat subject
              choices = if noCap then Map.empty
                        else foldl defaultChoice rawChoices captures
              pick n = fromMaybe TUnknown (Map.lookup n choices)
              fill _ n _ = pick n
              possible p = inferred p.constraint || compatible (pick p.name) (substitute choices p.constraint)
              target = if noCap then pat else replaceInferences fill pat
              -- Substitution erases the difference between a map over
              -- keyof T and a concrete declaration over keyof string.
              -- Preserve the primitive before that distinction is lost.
              keepNamed t = case t of
                TNamed _ name _ -> case lookupDef name defs of
                  Just (AliasBody _ (TObject _) _ _ _) -> true
                  Just (AliasBody _ _ _ _ true) -> true
                  _ -> false
                _ -> false
              selected inUnion bindings arm = case arm of
                TNever -> TNever
                TMapped m | TKeyOf (TNamed _ name []) <- m.keys
                  , Just owner <- Map.lookup name bindings, Mapped.primitive owner -> owner
                _ ->
                  let sub = substitute bindings arm
                  in if inUnion && keepNamed sub then sub else finish sub
              positive inUnion = selected inUnion (Map.union choices env) yes
              negative inUnion = selected inUnion env no
              -- Once both sides are objects the relation can reuse a
              -- comparison keyed by the original target application.
              -- A mapped value can vary by key. Named properties and
              -- their covering index signatures must admit a common
              -- capture even when each looks compatible in isolation.
              consistent fields index = case index.kind of
                IndexKey _ domain ->
                  let covers f = isNamed f && indexAccepts (expand domain) (TLiteral (show f.name) TString)
                  in A.all (\f -> not (covers f) || compatible f.ty index.ty) fields
                _ -> true
              isStringLit = case _ of
                TLiteral _ TString -> true
                _ -> false
              matches _ =
                if fastLiteralReject then false
                else case subject, target of
                  TNamed _ n _, TNamed _ m _ | n == m -> compatible subject target
                  _, _ -> case tested, expanded of
                    TLiteral a TString, TLiteral b TString -> a == b || unquote a == unquote b
                    TLiteral a TString, TUnion xs | A.all isStringLit xs ->
                      let qa = unquote a
                      in A.any (\x -> case x of
                           TLiteral b TString -> a == b || qa == unquote b
                           _ -> false) xs
                    TObject fields, TObject _ ->
                      let valid = case subject, pat of
                            TMapped _, TMapped _ | not (A.null captures) -> A.all (consistent fields) fields
                            _, _ -> true
                      in valid && objects tested target expanded
                    _, _ -> compatible tested target
              -- One fixed alternative may cover every instantiation,
              -- even if another alternative still depends on a parameter.
              covered (TUnion parts) = A.any covered parts
              covered part = not (pending defs part) && compatible tested part
              fixedMatch _ = case tested of
                TTemplate _ _ -> A.null captures && covered expanded
                _ -> false
              definite = case expanded of
                TAny -> true
                TUnknown -> true
                _ -> false
              -- In a distributive filter, excluding nothing or retaining
              -- the entire domain cannot change any future instantiation.
              -- Formatting large interfaces for this test can cost more
              -- than the relation itself. Only deferred tests need it.
              identityFilter _ = distribute && case expanded, yes, no of
                TNever, TNever, _ -> sameType (substitute env no) t
                _, _, TNever -> sameType expanded t && sameType (substitute env yes) t
                _, _, _ -> false
              -- An interface with a generic base can still have pending
              -- arguments in its expanded intersection. Its declaration
              -- guarantees an object, so it satisfies any or unknown.
              -- A type parameter or arbitrary alias could reduce to never
              -- and must retain the deferred conditional.
              knownObject _ = case evidence, t of
                TNamed _ name _, TIntersection _
                  | Just (AliasBody _ _ _ _ true) <- lookupDef name defs -> true
                _, _ -> false
              -- A concrete structural wrapper (tuple, object, interface)
              -- matching an `infer` pattern unconditionally reduces when
              -- the instantiated pattern holds with rigid type parameters.
              openTop = case _ of
                TNamed _ n _ -> case lookupDef n defs of
                  Just (Parameter _) -> true
                  _ -> false
                TConditional _ _ _ _ _ -> true
                TIndexed _ _ _ -> true
                TMapped _ -> true
                TKeyOf _ -> true
                TUnion parts -> A.any openTop parts
                TTuple _ slots -> A.any (\s -> restSlot s && deferred s) slots
                TAny -> true
                TUnknown -> true
                TInfer -> true
                _ -> false
              flattenSlots xs =
                let step acc s = case s of
                      TSlot _ _ false true (TTuple _ inner) -> map (acc <> _) (flattenSlots inner)
                      TSlot _ _ _ true _ -> Nothing
                      _ -> Just (A.snoc acc s)
                in foldM step [] xs
              fastRigidSlot a b = case a, b of
                TSlot _ _ oa false ta, TSlot _ _ ob false tb -> oa == ob && fastRigid ta tb
                TSlot _ _ true false _, _ -> false
                _, TSlot _ _ true false _ -> false
                _, _ -> fastRigid (slotType a) (slotType b)
              fastRigidParam a b = case a, b of
                p1, p2 | p1.rest == p2.rest ->
                  (not p1.optional || p2.optional) && fastRigid p2.ty p1.ty
                _, _ -> false
              splitRestSlot slots = case A.findIndex restSlot slots of
                Just idx | Just (TSlot _ _ false true restTy) <- A.index slots idx ->
                  let pre = A.take idx slots
                      suf = A.drop (idx + 1) slots
                  in if A.any restSlot suf then Nothing
                     else case flattenSlots pre, flattenSlots suf of
                       Just flatPre, Just flatSuf -> Just { pre: flatPre, rest: restTy, suf: flatSuf }
                       _, _ -> Nothing
                _ -> Nothing
              fastRigidParams ps1 ps2 = case ps2 of
                [p2] | p2.rest -> case p2.ty of
                  TArray elem | isAny elem || sameType elem TUnknown -> true
                  TReadonlyArray elem | isAny elem || sameType elem TUnknown -> true
                  TTuple _ slots -> case flattenSlots slots of
                    Just flat | A.length ps1 == A.length flat ->
                      A.all identity (A.zipWith (\p1 s -> not p1.rest && fastRigid (slotType s) p1.ty) ps1 flat)
                    _ -> case splitRestSlot slots of
                      Just { pre, rest: restTy, suf } ->
                        case A.findIndex _.rest ps1 of
                          Just pIdx | Just pRest <- A.index ps1 pIdx ->
                            let pPre = A.take pIdx ps1
                                pSuf = A.drop (pIdx + 1) ps1
                            in A.length pPre == A.length pre && A.length pSuf == A.length suf
                                 && A.all identity (A.zipWith (\p1 s -> not p1.rest && fastRigid (slotType s) p1.ty) pPre pre)
                                 && fastRigid restTy pRest.ty
                                 && A.all identity (A.zipWith (\p1 s -> not p1.rest && fastRigid (slotType s) p1.ty) pSuf suf)
                          _ -> false
                      Nothing -> false
                  _ -> A.length ps1 == 1 && case A.head ps1 of
                    Just p1 -> fastRigidParam p1 p2
                    Nothing -> false
                _ -> A.length ps1 <= A.length ps2
                  && A.all identity (A.zipWith fastRigidParam ps1 (A.take (A.length ps1) ps2))
              fastRigid a b = fastRigidWith [] a b
              fastRigidWith seen a b = sameType a b || case a, b of
                _, TAny -> true
                _, TUnknown -> true
                TNamed _ n [], _
                  | not (A.elem n seen)
                  , Just (Parameter bound) <- lookupDef n defs, not (inferred bound) ->
                    fastRigidWith (A.cons n seen) (expand bound) b
                TFunction [] ps1 r1, TFunction [] ps2 r2 ->
                  fastRigidWith seen r1 r2 && fastRigidParams ps1 ps2
                TTuple { readonly: false } _, TArray TUnknown -> true
                TTuple { readonly: false } _, TArray TAny -> true
                TTuple _ _, TReadonlyArray TUnknown -> true
                TTuple _ _, TReadonlyArray TAny -> true
                TArray _, TArray TUnknown -> true
                TArray _, TArray TAny -> true
                TReadonlyArray _, TReadonlyArray TUnknown -> true
                TReadonlyArray _, TReadonlyArray TAny -> true
                TTuple ra xs, TTuple rb ys | not ra.readonly || rb.readonly ->
                  case flattenSlots xs, flattenSlots ys of
                    Just fxs, Just fys | A.length fxs == A.length fys ->
                      A.all identity (A.zipWith fastRigidSlot fxs fys)
                    _, _ -> false
                _, _ | not (pending defs a) && not (pending defs b) -> compatible a b
                _, _ -> false
              rigidSelfMatch _ =
                not distribute && A.null captures && sameType t expanded && case t of
                  TFunction _ _ _ -> true
                  TObject _ -> true
                  _ -> false
              rigidInferMatch _ =
                not (A.null captures)
                  && not (openTop t)
                  && not (pending defs pat)
                  && A.all (\p -> case Map.lookup p.name rawChoices of
                       Just ty -> not (inferred ty)
                       Nothing -> false) captures
                  && A.all (\p -> inferred p.constraint || fastRigid (pick p.name) (substitute choices p.constraint)) captures
                  && fastRigid tested target
              rigidDisjoint _ =
                not (openTop t) && not (pending defs pat) && case tested, target of
                  TTuple _ xs, TTuple _ [] ->
                    A.any (\s -> not (restSlot s) && not (optionalSlot s)) xs
                  TTuple _ xs, TTuple _ ys
                    | not (A.any restSlot xs)
                    , Just lastEl <- A.last xs
                    , not (optionalSlot lastEl)
                    , Just lastPat <- A.last ys
                    , not (restSlot lastPat)
                    , A.null (inferences (slotType lastPat)) ->
                      let elTy = expand (slotType lastEl)
                          patTy = expand (slotType lastPat)
                      in not (pending defs elTy) && not (pending defs patTy)
                         && not (isAny elTy) && not (sameType elTy TNever)
                         && not (compatible elTy patTy)
                  _, _ -> false
          in if fastLiteralReject && invExpandedSafe && not (deferred t) then
               (if noIsNever then TNever else negative false)
             else if definite && knownObject unit then positive false
             else if deferred t || deferred expanded then
               (if identityFilter unit then t else if fixedMatch unit || rigidSelfMatch unit || rigidInferMatch unit then positive false else if rigidDisjoint unit then negative false else original)
             -- Reflexive named comparisons need no member expansion.
             -- A recursively constrained type can contain this very test.
             else if (case evidence, target of
               TNamed _ key [], TNamed _ other [] -> key == other
               _, _ -> false) then positive false
             else if isAny t && not definite then union [positive true, negative true]
             -- An exact application already satisfies the instantiated
             -- pattern. Check infer constraints even in this case.
             else if A.all possible captures &&
               ((case subject, target of
                 TNamed _ _ _, TNamed _ _ _ -> sameArgument subject target
                 _, _ -> false) || matches unit) then positive false
             else if pendingObject defs expanded then original
             else negative false
    in case value of
      TNever | distribute -> TNever
      TUnion ts | distribute ->
        let alternative part = { part, ty: expand part }
            -- A mapped property or transparent alias can itself
            -- produce a union. Distribute its members separately,
            -- retaining each named reference for inference.
            alternatives d part
              | invExpandedSafe && noIsNever && fastDisjointObj part = []
              | d >= 4 = [{ part, ty: expand part }]
              | otherwise = case expand part of
                  TUnion choices -> A.concatMap (alternatives (d + 1)) choices
                  TBoolean -> [{ part: TBoolean, ty: TLiteral "true" TBoolean }, { part: TBoolean, ty: TLiteral "false" TBoolean }]
                  ty -> [{ part, ty }]
        in union (map (\a -> select a.part a.ty) (stringAlternatives _.ty (A.concatMap (alternatives 0) ts)))
      TBoolean | distribute -> union [select TBoolean (TLiteral "true" TBoolean), select TBoolean (TLiteral "false" TBoolean)]
      _ -> select (fromMaybe test raw) value
  t -> t
