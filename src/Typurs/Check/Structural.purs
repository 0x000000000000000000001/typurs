module Typurs.Check.Structural (SignatureMode(..), apparentWith, apparentWithUsing, conditionalUpper, readBound, unfoldForward, viableProduct, conditionalTargets, distributedSubject, assignableUsing, assignableConditional, evalConditionalCore, assignableWith, assignableWithCustom, subtypeWith, comparableWith, assignableMemberWith, intersectWith, intersectFor, intersectionGroups, mergeFieldsAll, disjointWeak, isWeakTarget, inferSignature, indexCoverage, hasReceiverSite, rebindReceiverSite, rebindObjectReceiverSite) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Either (Either(..))
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Traversable (traverse)
import Data.Foldable (any, foldl)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.Tuple (Tuple(..))
import Typurs.Check.Async as Async
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.TypeModel
import Typurs.Check.Template as Template
import Typurs.Check.Web as Web
import Typurs.Memo (lookupDefPeek, markAssumed, markAssumedAt, markNearLimit, reuseMapKeyObserved, reuseTypeFlag, reuseTypeValue, sameDefRef, sameTypeRef)
import Typurs.NameIndex as Names
import Typurs.Parser.Enum (parseNumber)
import Typurs.Syntax (Definition(..), Field, FieldKind(..), Param, TypeParam, Type(..), syntheticTuple)

-- Pass alias resolution explicitly so conditional types can use the same
-- structural relation as assignments while preserving their expansion path.
type Resolver = Definitions -> Type -> Type

-- The intersection of object types exposes every property. Coincident
-- fields have to satisfy both constraints, and either can require presence.
intersectWith :: Resolver -> Definitions -> Array Type -> Type
intersectWith resolve defs parts =
  let nullish = case _ of
        TNull -> true
        TUndefined -> true
        _ -> false
      -- A non-null assertion can expose a concrete primitive for
      -- member lookup. If the bound was already non-null, preserve
      -- the parameter itself for weak-type diagnostics.
      present name = case lookupDef name defs of
        Just (Parameter bound) | TUnion xs <- resolve defs bound, A.any nullish xs ->
          primitiveBound resolve defs parts
        _ -> Nothing
      reduced = case parts of
        [TNamed _ name [], TObject []] -> present name
        [TObject [], TNamed _ name []] -> present name
        _ -> Nothing
  in case reduced of
    Just t -> t
    Nothing -> intersectForCached resolve defs (TIntersection parts) parts

intersectAllRoot :: { resolve :: Resolver, ts :: Array Type } -> Definitions -> String -> Type -> Type
intersectAllRoot r d _ _ = intersectFor r.resolve d Nothing r.ts

intersectMemberRoot :: { resolve :: Resolver, ts :: Array Type } -> Definitions -> String -> Type -> Type
intersectMemberRoot r d n _ = intersectFor r.resolve d (Just n) r.ts

checkIntersectionRoot :: { resolve :: Resolver, parts :: Array Type } -> Definitions -> String -> Type -> Type
checkIntersectionRoot r d _ _ =
  case intersectionGroups r.resolve d r.parts of
    Just groups -> if contradictory r.resolve d groups then TNever else TObject []
    Nothing -> TUnknown

intersectForCached :: Resolver -> Definitions -> Type -> Array Type -> Type
intersectForCached resolve defs orig ts
  | A.length ts < 2 = intersectFor resolve defs Nothing ts
  | otherwise = reuseDefMemberResolutionWithR 5 defs "" orig { resolve, ts } intersectAllRoot

intersectForCachedMember :: Resolver -> Definitions -> String -> Type -> Array Type -> Type
intersectForCachedMember resolve defs name orig ts
  | A.length ts < 2 = intersectFor resolve defs (Just name) ts
  | otherwise = reuseDefMemberResolutionWithR 6 defs name orig { resolve, ts } intersectMemberRoot

-- When testing a single named property, only fields of that name can
-- participate. Collect all bases first so non-object constituents still
-- trigger the ordinary fallback. Keep duplicate and optional declarations
-- in their original order, and use the full shape for index signatures.
intersectFor :: Resolver -> Definitions -> Maybe String -> Array Type -> Type
intersectFor resolve defs wanted ts =
  case intersectionGroups resolve defs ts of
    Just groups ->
      let relevant = case wanted of
            Just name -> A.concatMap (A.filter (\f -> f.name == name)) groups
            Nothing -> A.concat groups
      in TObject (mergeFieldsAll relevant)
    Nothing
      | Nothing <- wanted ->
          let resolvedParts = map (resolve defs) ts
              isUnionPart = case _ of
                TUnion _ -> true
                _ -> false
          in case A.findIndex isUnionPart resolvedParts of
            Just idx | Just (TUnion arms) <- A.index resolvedParts idx
                     , A.length arms <= 32
                     , others <- A.take idx resolvedParts <> A.drop (idx + 1) resolvedParts
                     , not (A.null others)
                     , A.all (\p -> case p of
                         TObject _ -> true
                         TIntersection _ -> true
                         _ -> false) others ->
                let combineArm arm =
                      let pair = A.snoc others arm
                      in case intersectionGroups resolve defs pair of
                        Just groups ->
                          if contradictory resolve defs groups then Nothing
                          else Just (TObject (mergeFieldsAll (A.concat groups)))
                        Nothing -> Just (TIntersection pair)
                    surviving = A.mapMaybe combineArm arms
                    allObjects = A.all (\s -> case s of
                      TObject _ -> true
                      _ -> false) surviving
                in if A.length surviving < A.length arms || allObjects then
                     if A.null surviving then TNever else union surviving
                   else TIntersection ts
            _ -> TIntersection ts
      | otherwise -> TIntersection ts

-- Collect in declaration order. If a constituent is not an object, the
-- caller must keep the original intersection and try its other rules.
-- Keep the groups until after binding 'this'. A failed property
-- comparison can reuse the original fields for the discriminant check.
intersectionGroups :: Resolver -> Definitions -> Array Type -> Maybe (Array (Array Field))
intersectionGroups resolve defs ts =
  if A.any signature ts then Nothing else (fields 0 Set.empty (dedupMembers ts)).result
  where
  signature (TFunction _ _ _) = true
  signature _ = false
  canonicalKey = case _ of
    TNamed _ n [] -> Just n
    _ -> Nothing
  dedupMembers ms = case ms of
    [a, b] ->
      let dup = case canonicalKey a, canonicalKey b of
            Just na, Just nb -> na == nb
            _, _ -> sameTypeRef a b
      in if dup then [a] else ms
    _ | A.length ms < 2 -> ms
    _ -> (A.foldl (\st t ->
        let dup = case canonicalKey t of
              Just nm -> Set.member nm st.names
              Nothing -> A.any (sameTypeRef t) st.out
        in if dup then st
           else { names: case canonicalKey t of
                    Just nm -> Set.insert nm st.names
                    Nothing -> st.names
                , out: A.snoc st.out t }) { names: Set.empty, out: [] } ms).out
  -- Inherited interfaces can themselves extend instantiated generic
  -- interfaces. Materialize each level before merging member symbols.
  -- Track visited zero-arg nominal types across levels so diamond
  -- inheritance and cyclic intersections stay linear and terminate.
  fields depth seen0 members
    | depth >= 24 = { seen: seen0, result: Nothing }
    | otherwise =
        let collect seen t = case canonicalKey t of
              Just nm | Set.member nm seen -> { seen, result: Just [] }
              mbNm ->
                let seen1 = case mbNm of
                      Just nm -> Set.insert nm seen
                      Nothing -> seen
                in case resolve defs t of
                     TObject fs -> { seen: seen1, result: Just [fs] }
                     TNamed _ name [arg] | Async.recognized name -> { seen: seen1, result: Just [Async.fields name arg.ty] }
                     TIntersection nested -> fields (depth + 1) seen1 (dedupMembers nested)
                     TUnknown -> { seen: seen1, result: Just [] }
                     -- An unresolved base declaration contributes no inherited
                     -- fields. Its diagnostic belongs to the base reference.
                     TAny | TNamed _ n _ <- t, n /= "@unresolved", not (memberDef n defs) -> { seen: seen1, result: Just [] }
                     _ -> { seen: seen1, result: Nothing }
            -- One non-object constituent requires the ordinary relation.
            -- Leave later aliases and conditionals unexpanded in that case.
            parts i seen acc = case A.index members i of
              Nothing -> { seen, result: Just (A.concat (A.fromFoldable (List.reverse acc))) }
              Just t -> case collect seen t of
                { seen: seen', result: Nothing } -> { seen: seen', result: Nothing }
                { seen: seen', result: Just fs } -> parts (i + 1) seen' (Cons fs acc)
        in parts 0 seen0 Nil

combineMethodTypes :: Type -> Type -> Type
combineMethodTypes a b =
  let isLit = case _ of
        TFunction _ ps _ -> A.any (case _ of
          { ty: TLiteral _ _ } -> true
          _ -> false) ps
        _ -> false
  in if isLit b then intersectTypes [b, a]
     else intersectTypes [a, b]

mergeFieldsAll :: Array Field -> Array Field
mergeFieldsAll relevant = mergeFieldsWith combine relevant
  where
  isReadonlyField f = case f.kind of
    ReadonlyKey -> true
    ComputedKey ro _ -> ro
    IndexKey ro _ -> ro
    ClassProperty _ _ info -> info.readonly
    _ -> false
  clearReadonly f = case f.kind of
    ReadonlyKey -> f { kind = NamedKey }
    ComputedKey _ k -> f { kind = ComputedKey false k }
    IndexKey _ k -> f { kind = IndexKey false k }
    ClassProperty acc ow info -> f { kind = ClassProperty acc ow (info { readonly = false }) }
    _ -> f
  combine old f
    | old.optional == f.optional && sameTypeRef old.ty f.ty =
        if isReadonlyField old && not (isReadonlyField f) then f else old
    | otherwise =
        let bothOptional = f.optional && old.optional
            read field = optional (field.optional && not bothOptional) field.ty
            common = case old.kind, f.kind of
              MethodKey, MethodKey -> combineMethodTypes (read old) (read f)
              _, _ -> intersectTypes [read old, read f]
            merged = f { optional = bothOptional, ty = common }
        in if not (isReadonlyField old) && isReadonlyField f then clearReadonly merged else merged

mergeField :: Array Field -> Field -> Array Field
mergeField fs f
  | isCall f || isConstruct f =
      if A.any (\old -> sameField f old && sameType old.ty f.ty) fs then fs else A.snoc fs f
  | otherwise = case A.find (sameField f) fs of
      Nothing -> A.snoc fs f
      Just old ->
        let bothOptional = f.optional && old.optional
            -- If only one side is optional, it may admit undefined from
            -- the required side. A shared optional flag already covers it.
            read field = optional (field.optional && not bothOptional) field.ty
            common = case old.kind, f.kind of
              MethodKey, MethodKey -> combineMethodTypes (read old) (read f)
              _, _ -> intersectTypes [read old, read f]
            merged = f { optional = bothOptional, ty = common }
        in map (\v -> if sameField f v then merged else v) fs

-- Ordinary keys can reject a candidate by spelling alone. Determine
-- this once per lookup, preserving the full key comparison for symbols,
-- accessors, index signatures and overloaded call or construct slots.
bySpelling :: Field -> Boolean
bySpelling f = case f.kind of
  NamedKey -> true
  ReadonlyKey -> true
  MethodKey -> true
  ClassProperty _ _ _ -> true
  _ -> false

-- A named property constraint observes only members with that name.
-- Bind 'this' on those fields after selection, preserving declaration
-- order and the enclosing receiver. Computed keys and mixed intersections
-- still need the full relation.
focusedFields :: Type -> Maybe String -> Array Field -> Maybe (Array Field)
focusedFields owner name fs =
  if A.any computed fs then Nothing
    else case name of
      Nothing -> Just []
      Just key ->
        let fields = A.filter (\f -> f.name == key) fs
        in if A.null fields || A.all independent fields || not (A.any (usesReceiver <<< _.ty) fs) then Just fields
           else case bindFields owner (TObject fields) of
             TObject bound -> Just bound
             _ -> Nothing
  where
  -- Substitution may also affect a write type or a computed name.
  -- Only use the selected field's own type for a plain declaration.
  independent f = case f.kind of
    NamedKey -> closed f.ty
    ReadonlyKey -> closed f.ty
    MethodKey -> closed f.ty
    _ -> false
  closed = not <<< mentionsThis
  computed f = case f.kind of
    ComputedKey _ _ -> true
    ComputedMethod _ -> true
    _ -> false

positional :: Resolver -> Definitions -> Array Param -> Array Param
positional resolve defs params = case A.last params of
  Just p | p.rest -> case resolve defs p.ty of
    TUnion arms | A.any (\a -> case a of
      TTuple { readonly: true } _ -> true
      _ -> false) arms -> params
    TAny | TNamed _ n [] <- p.ty, not (memberDef n defs) && n /= "@unresolved" -> params
    ty -> restParameters identity params p ty
  _ -> params

-- Match source parameters to their occurrences in the target signature.
-- Argument evidence takes priority over the contextual return type. The
-- ordinary function relation then checks every occurrence, including rest.
inferSignature :: Array TypeParam -> Array Param -> Type -> Array Param -> Type -> Substitution
inferSignature names ps result qs expected =
  let -- A variadic target supplies its element type to every remaining
      -- positional source parameter, including optional and generic slots.
      targets = case A.last qs of
        Just q | q.rest && A.length qs < A.length ps ->
          qs <> A.replicate (A.length ps - A.length qs) q
        _ -> qs
      pair p q
        | p.rest && q.rest = collect p.ty q.ty
        | otherwise = collect (element p) (element q)
      element p = case Library.restType p of
        Just ty -> ty
        Nothing -> p.ty
      restPack = case A.last ps of
        Just p | p.rest, TNamed _ n [] <- p.ty, A.any (\v -> v.name == n) names
          , not (case A.last qs of
              Just q -> q.rest && A.length qs == A.length ps
              Nothing -> false) ->
          let fixed = A.dropEnd 1 ps
              tail = A.drop (A.length fixed) qs
              packed = syntheticTuple false (map (\q ->
                TSlot { at: -1, start: -1 } q.name q.optional q.rest
                  (if q.rest then q.ty else optional q.optional q.ty)) tail)
          in Just { fixed, p, packed, valid: not (A.any (inferred <<< _.ty) tail) }
        _ -> Nothing
      args = case restPack of
        Just rp ->
          let m0 = foldZip (\m p q -> pair p q m) Map.empty rp.fixed qs
          in if rp.valid then collect rp.p.ty rp.packed m0 else m0
        Nothing -> foldZip (\m p q -> pair p q m) Map.empty ps targets
  in collect result expected args
  where
  collect pattern actual table = case pattern, actual of
    TNamed _ n [], _ | A.any (\p -> p.name == n) names ->
      if Map.member n table then table else Map.insert n actual table
    TArray p, TArray a -> collect p a table
    TReadonlyArray p, TReadonlyArray a -> collect p a table
    TTuple _ xs, TTuple _ ys -> foldZip (\m p a -> collect (slotType p) (slotType a) m) table xs ys
    -- Remove identical factors before matching the remaining pair.
    -- Order is immaterial, and ambiguous pairs must not introduce
    -- positional evidence for a generic parameter.
    TIntersection xs, TIntersection ys ->
      let unmatched us vs = A.filter (\p -> not (A.any (sameArgument p) vs)) us
      in case unmatched xs ys, unmatched ys xs of
        [p], [q] -> collect p q table
        _, _ -> table
    TNamed _ x as, TNamed _ y bs | x == y ->
      foldZip (\m p a -> collect p.ty a.ty m) table as bs
    -- Corresponding holes of the same template supply evidence for
    -- their type parameters. The ordinary relation still checks the
    -- instantiated signature, including constraints and return types.
    TTemplate h hps, TTemplate k kqs | Template.sameShape h hps k kqs ->
        foldZip (\m p q -> collect p.ty q.ty m) table hps kqs
    -- With a shared test, each result arm provides evidence for the
    -- corresponding arm. An infer binder would introduce a new scope.
    TConditional "" probe test yes no, TConditional "" other bound positive negative
      | sameArgument probe other && sameArgument test bound && not (hasInference test) ->
          collect no negative (collect yes positive table)
    TConditional _ probe _ _ _, TConditional _ other _ _ _ -> collect probe other table
    TObject fs, dstObj@(TObject gs) ->
      let mbIdx = if A.length gs * A.length fs >= 64 then Just (fieldIndexOf dstObj) else Nothing
      in foldl (\m p -> case findFieldIndexed mbIdx gs p of
        Just g -> collect p.ty g.ty m
        Nothing -> m) table fs
    TPredicate _ _ _ _ p, TPredicate _ _ _ _ a -> collect p a table
    TFunction [] xs r, TFunction [] ys t ->
      collect r t (foldZip (\m p a -> collect p.ty a.ty m) table xs ys)
    _, _ -> table

assignableWith :: Resolver -> Definitions -> Type -> Type -> Boolean
assignableWith = assignableUsing Nothing

assignableWithCustom :: Resolver -> Definitions -> Type -> Type -> Boolean
assignableWithCustom resolve initial = compareAs DirectCustom resolve initial 0 [] Strict

subtypeWith :: Resolver -> Definitions -> Type -> Type -> Boolean
subtypeWith resolve initial = compareAs Subtype resolve initial 0 [] Strict

-- The conditional resolver can skip unrelated declarations while
-- preserving its own alias stack. Other resolvers retain their full rules.
type ScopedEval = Definitions -> Int -> Array String -> Type -> Type -> Boolean

assignableUsing :: Maybe (String -> Resolver) -> Resolver -> Definitions -> Type -> Type -> Boolean
assignableUsing projection resolve initial =
  let relation = case projection of
        Just select -> Project (-1) [] select Nothing resolve
        Nothing -> Direct
  in compareAs relation resolve initial 0 [] Strict

assignableConditional :: Int -> Array String -> (String -> Resolver) -> ScopedEval -> Resolver -> Resolver -> Definitions -> Type -> Type -> Boolean
assignableConditional condDepth condPath select evalFn rootRes resolve defs =
  compareAs (Project condDepth condPath select (Just evalFn) rootRes) resolve defs 0 [] Strict

evalConditionalCore :: Int -> Array String -> (String -> Resolver) -> ScopedEval -> Resolver -> Resolver -> Definitions -> Int -> SignatureMode -> Type -> Type -> Boolean
evalConditionalCore condDepth condPath select evalFn rootRes resolve defs depth mode =
  compareAsCore (Project condDepth condPath select (Just evalFn) rootRes) resolve defs depth [] mode

-- Assertions test both structural directions. Within one direction the
-- target still determines the required members, but unions need only
-- one overlapping pair, even inside properties and array elements.
comparableWith :: Resolver -> Definitions -> Type -> Type -> Boolean
comparableWith resolve defs src dst =
  let test = compareAs Comparable resolve defs 0 [] Strict
  in test dst src || test src dst

isNonUndefinedAtom :: Type -> Boolean
isNonUndefinedAtom = case _ of
  TObject _ -> true
  TFunction _ _ _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TTuple _ _ -> true
  TString -> true
  TNumber -> true
  TBigInt -> true
  TBoolean -> true
  TSymbol -> true
  TNull -> true
  TLiteral _ _ -> true
  TNonPrimitive -> true
  TUnique _ _ -> true
  TEnumMember _ _ _ _ -> true
  TTemplate _ _ -> true
  TNonNullUnknown -> true
  _ -> false

isDefinitelyDefined :: Definitions -> Type -> Boolean
isDefinitelyDefined defs t = isNonUndefinedAtom t || case t of
  TNamed _ nm _ -> case lookupDef nm defs of
    Just (AliasBody _ body _ _ _) -> isNonUndefinedAtom body
    _ -> false
  _ -> false

optionalDstShift :: Type -> Int
optionalDstShift = case _ of
  TUnion _ -> 0
  TAny -> 0
  TUnknown -> 0
  TUndefined -> 0
  TInfer -> 0
  _ -> 1

assignableMemberWith :: Resolver -> Definitions -> Type -> Field -> Boolean
assignableMemberWith resolve defs actual expected
  | expected.optional = case actual of
      TUndefined -> true
      _ | isDefinitelyDefined defs actual ->
        compareAs Direct resolve defs (optionalDstShift expected.ty) [] (methodTarget expected.kind) actual expected.ty
      _ -> compareAs Direct resolve defs 0 [] (methodTarget expected.kind) actual (optional true expected.ty)
  | otherwise =
      compareAs Direct resolve defs 0 [] (methodTarget expected.kind) actual expected.ty

data SignatureMode = Strict | StrictParam | Method | Callback

derive instance eqSignatureMode :: Eq SignatureMode

methodTarget :: FieldKind -> SignatureMode
methodTarget = case _ of
  MethodKey -> Method
  ComputedMethod _ -> Method
  ClassProperty _ _ info | info.method || info.bivariant -> Method
  _ -> Strict

-- Under strictFunctionTypes the exception for a method belongs to the
-- target signature. It does not propagate into nested function types.
-- Top-level recursion keeps the hot comparison path free of a freshly
-- allocated recursive closure group for each assignment.
-- Keep a directed pair of types on each branch. The printed type is
-- not a unique identifier: string literals can contain the delimiters
-- between arguments. A projected base is only evidence of growth.
data RelationStep
  = Compared Int Type Type
  | Projected Type Type
  | Receiver Int Type Type

type RelationPath = Array RelationStep

findCompared :: Type -> Type -> RelationPath -> Maybe Int
findCompared x y path = case A.find matches path of
  Just (Compared ancDepth _ _) -> Just ancDepth
  _ -> Nothing
  where
  matches (Compared _ a b) = sameType x a && sameType y b
  matches _ = false

onPath :: RelationStep -> RelationPath -> Boolean
onPath step path = case A.find (matches step) path of
  Nothing -> false
  Just (Compared ancDepth _ _) -> markAssumedAt ancDepth true
  Just (Receiver ancDepth _ _) -> markAssumedAt ancDepth true
  Just _ -> markAssumed true
  where
  matches (Compared _ x y) (Compared _ a b) = sameType x a && sameType y b
  matches (Receiver _ x y) (Receiver _ a b) = sameType x a && sameType y b
  matches _ _ = false

-- Instantiating a method gives each caller fresh type parameters.
-- Reuse an earlier comparison of the same two generic declarations
-- under a consistent renaming of its unconstrained variables. Both
-- sides must use the same bijection, including repeated arguments.
renamedPair :: Definitions -> Type -> Type -> RelationStep -> Boolean
renamedPair defs a0 b0 step = case a0, b0, step of
  TNamed _ x xs, TNamed _ y ys, Compared _ (TNamed _ a as) (TNamed _ b bs)
    | x == a && y == b && not (A.null xs || A.null ys) ->
        case arguments 0 xs as [] of
          Just names -> not (isNothing (arguments 0 ys bs names))
          Nothing -> false
  TNamed _ x xs, dst, Compared _ (TNamed _ a as) b
    | x == a && not (A.null xs) && sameType dst b ->
        not (isNothing (arguments 0 xs as []))
  src, TNamed _ y ys, Compared _ a (TNamed _ b bs)
    | y == b && not (A.null ys) && sameType src a ->
        not (isNothing (arguments 0 ys bs []))
  _, _, _ -> false
  where
  arguments i current prior names = case A.index current i, A.index prior i of
    Nothing, Nothing -> Just names
    Just u, Just v -> case match u.ty v.ty names of
      Just more -> arguments (i + 1) current prior more
      Nothing -> Nothing
    _, _ -> Nothing
  match (TNamed _ newer []) (TNamed _ older []) names
    | Just (Parameter prior) <- lookupDef older defs
    , Just (Parameter bound) <- lookupDef newer defs
    , inferred prior || sameArgument prior bound =
        case A.find (\pair -> pair.older == older || pair.newer == newer) names of
          Just pair | pair.older == older && pair.newer == newer -> Just names
          Just _ -> Nothing
          Nothing -> Just (A.cons { older, newer } names)
  match (TNamed _ n us) (TNamed _ m vs) names
    | n == m = arguments 0 us vs names
  match u v names = if sameArgument u v then Just names else Nothing

-- Two declarations can keep wrapping their own arguments without
-- repeating an exact pair. Distinguish such generated types from a
-- finite, explicitly nested input, whose arguments get smaller.
-- Require strict growth on BOTH sides over two successive expansions.
-- Each level still checks its sibling properties and variance constraints.
expanding :: Resolver -> Definitions -> RelationPath -> Type -> Type -> Boolean
expanding rootRes defs path src dst
  | A.null path = false
  | otherwise =
      let pathLen = A.length path
      in if not (hasNamedArgs src || hasNamedArgs dst) then false
         else if pathLen == 1 && not (sameNamedPair src dst) then false
         else markAssumed (search pathLen 0 false src dst || (pathLen >= 2 && nonShrinkingRepeat path src dst))
  where
  hasNamedArgs (TNamed _ _ xs) = not (A.null xs)
  hasNamedArgs _ = false
  sameNamedPair (TNamed _ n xs) (TNamed _ m ys) = n == m && not (A.null xs) && A.length xs == A.length ys
  sameNamedPair _ _ = false
  -- Mutually recursive generic classes (e.g. A<T> -> B<A<T>> -> A<B<A<T>>>)
  -- can grow across fresh signature parameters or wrappers so structural
  -- `containsTerm` misses the wrap. Count prior comparisons of the same
  -- generic constructor pair whose argument nesting depth did not shrink;
  -- finite nested inputs strictly shrink at every step and never trigger.
  argDepth :: Int -> Type -> Int
  argDepth maxCap root = (go 512 maxCap root).d
    where
    go b cap _ | b <= 0 || cap <= 0 = { d: 0, b }
    go b cap ty =
      let b1 = b - 1
          foldMax :: forall a. Int -> (a -> Type) -> Array a -> { d :: Int, b :: Int }
          foldMax curB f xs = step 0 0 curB
            where
            step i best rb
              | rb <= 0 = { d: best, b: rb }
              | otherwise = case A.index xs i of
                  Nothing -> { d: best, b: rb }
                  Just x ->
                    let r = go rb (cap - 1) (f x)
                    in step (i + 1) (max best r.d) r.b
          pair curB x y =
            let r1 = go curB (cap - 1) x
                r2 = go r1.b (cap - 1) y
            in { d: max r1.d r2.d, b: r2.b }
      in case ty of
           TNamed _ _ args | not (A.null args) ->
             let r = foldMax b1 _.ty args in { d: 1 + r.d, b: r.b }
           TArray t -> let r = go b1 (cap - 1) t in { d: 1 + r.d, b: r.b }
           TReadonlyArray t -> let r = go b1 (cap - 1) t in { d: 1 + r.d, b: r.b }
           TTuple _ xs -> let r = foldMax b1 slotType xs in { d: 1 + r.d, b: r.b }
           TUnion ts -> foldMax b1 identity ts
           TIntersection ts -> foldMax b1 identity ts
           TIndexed _ o k -> let r = pair b1 o k in { d: 1 + r.d, b: r.b }
           TMapped m -> let r = pair b1 m.keys m.value in { d: 1 + r.d, b: r.b }
           TConditional _ p t y n ->
             let r1 = pair b1 p t
                 r2 = pair r1.b y n
             in { d: 1 + max r1.d r2.d, b: r2.b }
           TKeyOf o -> let r = go b1 (cap - 1) o in { d: 1 + r.d, b: r.b }
           TTemplate _ ps -> let r = foldMax b1 _.ty ps in { d: 1 + r.d, b: r.b }
           TObject fs -> let r = foldMax b1 _.ty fs in { d: 1 + r.d, b: r.b }
           TFunction _ ps r ->
             let r1 = go b1 (cap - 1) r
                 r2 = foldMax r1.b _.ty ps
             in { d: 1 + max r1.d r2.d, b: r2.b }
           _ -> { d: 0, b: b1 }
  isMappedAlias n = case lookupDef n defs of
    Just (AliasBody _ (TMapped _) _ _ false) -> true
    _ -> false
  nonShrinkingRepeat p (TNamed _ x xs) (TNamed _ y ys)
    | not (A.null xs) && not (isMappedAlias x) =
        let hasPairMatch = A.any (\step -> case step of
              Compared _ (TNamed _ ax axs) (TNamed _ by _) -> ax == x && by == y && not (A.null axs)
              Projected (TNamed _ ax axs) (TNamed _ by _) -> ax == x && by == y && not (A.null axs)
              _ -> false) p
            canIndep = not (A.null ys) && not (isMappedAlias y) && A.length p >= 3
            hasIndepCandidate = canIndep
              && A.any (\step -> case step of
                   Compared _ (TNamed _ ax axs) _ -> ax == x && not (A.null axs)
                   Projected (TNamed _ ax axs) _ -> ax == x && not (A.null axs)
                   _ -> false) p
              && A.any (\step -> case step of
                   Compared _ _ (TNamed _ by bys) -> by == y && not (A.null bys)
                   Projected _ (TNamed _ by bys) -> by == y && not (A.null bys)
                   _ -> false) p
        in if not hasPairMatch && not hasIndepCandidate then false
           else
             let curL = argDepth 12 src
                 curR = argDepth 12 dst
                 needHits = if curL >= 12 || curR >= 12 then 1 else 2
                 matchesStep a@(TNamed _ ax axs) b@(TNamed _ by bys) =
                   ax == x && by == y && not (A.null axs)
                     && argDepth 12 a <= curL
                     && (A.null ys || (not (A.null bys) && argDepth 12 b <= curR))
                 matchesStep _ _ = false
                 countPair i hits
                   | hits >= needHits = true
                   | otherwise = case A.index p i of
                       Nothing -> false
                       Just step -> case step of
                         Compared _ a b | matchesStep a b -> countPair (i + 1) (hits + 1)
                         Projected a b | matchesStep a b -> countPair (i + 1) (hits + 1)
                         _ -> countPair (i + 1) hits
                 countIndep i hl hr
                   | hl >= 3 && hr >= 3 = true
                   | otherwise = case A.index p i of
                       Nothing -> false
                       Just step -> case step of
                         Compared _ a b ->
                           let hl' = case a of
                                 TNamed _ ax axs | hl < 3 && ax == x && not (A.null axs) && argDepth 12 a <= curL -> hl + 1
                                 _ -> hl
                               hr' = case b of
                                 TNamed _ by bys | hr < 3 && by == y && not (A.null bys) && argDepth 12 b <= curR -> hr + 1
                                 _ -> hr
                           in countIndep (i + 1) hl' hr'
                         Projected a b ->
                           let hl' = case a of
                                 TNamed _ ax axs | hl < 3 && ax == x && not (A.null axs) && argDepth 12 a <= curL -> hl + 1
                                 _ -> hl
                               hr' = case b of
                                 TNamed _ by bys | hr < 3 && by == y && not (A.null bys) && argDepth 12 b <= curR -> hr + 1
                                 _ -> hr
                           in countIndep (i + 1) hl' hr'
                         _ -> countIndep (i + 1) hl hr
             in (hasPairMatch && countPair 0 0) || (hasIndepCandidate && countIndep 0 0 0)
  nonShrinkingRepeat _ _ _ = false
  isLiteralArg (TLiteral _ _) = true
  isLiteralArg _ = false
  -- When two recursive instantiations share identical constant literal tags
  -- on both sides (e.g. HTTP method tag `"post"` vs `"get"`), ignore that
  -- tag position when checking whether the remaining payload arguments grew.
  growsTagged (TNamed _ n xs) (TNamed _ rn rs) (TNamed _ m ys) (TNamed _ rm bs)
    | n == m && rn == rm && not (A.null xs) && not (A.null rs)
    , A.length xs == A.length ys && A.length rs == A.length bs && A.length xs == A.length rs =
        let check i largerL largerR = case A.index xs i, A.index ys i, A.index rs i, A.index bs i of
              Just x, Just y, Just r, Just b ->
                let tagSkip = isLiteralArg x.ty && isLiteralArg y.ty && sameType x.ty r.ty && sameType y.ty b.ty
                    lSame = tagSkip || sameType x.ty y.ty || sameFreshParam x.ty y.ty
                    lGrew = not lSame && containsTerm 0 x.ty y.ty
                    rSame = tagSkip || sameType r.ty b.ty || sameFreshParam r.ty b.ty
                    rGrew = not rSame && containsTerm 0 r.ty b.ty
                in if (lSame || lGrew) && (rSame || rGrew) then
                     check (i + 1) (largerL || lGrew) (largerR || rGrew)
                   else false
              _, _, _, _ -> largerL && largerR
        in check 0 false false
  growsTagged _ _ _ _ = false
  pairGrows left right a b =
    let lArgs = hasNamedArgs left
        rArgs = hasNamedArgs right
    in (rArgs && sameType left a && grows right b)
         || (lArgs && (rArgs || sameType right b) && grows left a && (sameType right b || grows right b))
         || (lArgs && rArgs && growsTagged left right a b)
  -- Two mutually recursive generic types (e.g. A(0) -> B(0) -> A(1) -> B(1))
  -- can each strictly grow once on the same cycle before either grows twice.
  mutualGrowth limit = scan 0
    where
    scan j
      | j >= limit = false
      | otherwise = case A.index path j of
          Just (Compared _ c d) | hasEarlier (limit + 1) c d -> true
          Just (Projected c d) | hasEarlier (limit + 1) c d -> true
          _ -> scan (j + 1)
    hasEarlier k c d = case A.index path k of
      Nothing -> false
      Just (Compared _ e f) | pairGrows c d e f -> true
      Just (Projected e f) | pairGrows c d e f -> true
      _ -> hasEarlier (k + 1) c d
  isPlainField f = case f.kind of
    NamedKey -> true
    ReadonlyKey -> true
    _ -> false
  positiveIn visited param d body = case body of
    TNamed _ _ [] -> true
    TString -> true
    TNumber -> true
    TBoolean -> true
    TBigInt -> true
    TSymbol -> true
    TNull -> true
    TUndefined -> true
    TVoid -> true
    TNever -> true
    TAny -> true
    TUnknown -> true
    TNonPrimitive -> true
    TInfer -> true
    TLiteral _ _ -> true
    TUnique _ _ -> true
    TEnumMember _ _ _ _ -> true
    TUnion ts -> d < 6 && A.all (positiveIn visited param (d + 1)) ts
    TIntersection ts -> d < 6 && A.all (positiveIn visited param (d + 1)) ts
    TArray t -> d < 6 && positiveIn visited param (d + 1) t
    TReadonlyArray t -> d < 6 && positiveIn visited param (d + 1) t
    TTuple _ ts -> d < 6 && A.all (positiveIn visited param (d + 1) <<< slotType) ts
    TSlot _ _ _ _ t -> d < 6 && positiveIn visited param (d + 1) t
    TObject fs -> d < 6 && A.all (\f ->
      if isPlainField f then positiveIn visited param (d + 1) f.ty
      else not (mayReferTo (_ == param) f.ty)) fs
    TNamed _ n args ->
      if not (A.any (mayReferTo (_ == param) <<< _.ty) args) then true
      else if d >= 6 then false
      else case lookupDef n defs of
        Just (AliasBody ps rhs _ _ false) | A.length args <= A.length ps ->
          A.all identity (A.zipWith (\p a ->
            if not (mayReferTo (_ == param) a.ty) then true
            else
              let key = n <> "#" <> p.name
                  rhsOk = A.elem key visited || positiveIn (A.cons key visited) p.name (d + 1) rhs
              in rhsOk && positiveIn visited param (d + 1) a.ty) ps args)
        _ -> false
    TMapped m ->
      not (mayReferTo (_ == param) m.keys)
        && (m.name == param || (inferred m.rename && d < 6 && positiveIn visited param (d + 1) m.value))
    TIndexed _ base key ->
      not (mayReferTo (_ == param) key) && d < 6 && positiveIn visited param (d + 1) base
    TConditional binder probe _ yes no ->
      if binder == param then true
      else not (mayReferTo (_ == param) probe) && d < 6
        && positiveIn visited param (d + 1) yes && positiveIn visited param (d + 1) no
    _ -> not (mayReferTo (_ == param) body)
  positiveNamed n args = case lookupDef n defs of
    Just (AliasBody ps body _ _ _) ->
      A.length args <= A.length ps && A.all identity (A.zipWith (\p _ ->
        positiveIn [n <> "#" <> p.name] p.name 0 body) ps args)
    _ -> false
  positiveContains depth outer inner = posBudget 512 depth outer < 0
    where
    posBudget b d _ | b <= 0 || d > 8 = b
    posBudget b d cur =
      let b1 = b - 1
          step curB t
            | curB <= 0 = curB
            | sameType t inner = -1
            | otherwise = posBudget curB (d + 1) t
          stepArr :: forall a. Int -> (a -> Type) -> Array a -> Int
          stepArr curB f xs = go 0 curB
            where
            go i rb
              | rb <= 0 = rb
              | otherwise = case A.index xs i of
                  Nothing -> rb
                  Just x -> go (i + 1) (step rb (f x))
          stepFields curB fs = go 0 curB
            where
            go i rb
              | rb <= 0 = rb
              | otherwise = case A.index fs i of
                  Nothing -> rb
                  Just f -> go (i + 1) (if isPlainField f then step rb f.ty else rb)
      in case cur of
           TUnion ts -> stepArr b1 identity ts
           TIntersection ts -> stepArr b1 identity ts
           TArray t -> step b1 t
           TReadonlyArray t -> step b1 t
           TTuple _ ts -> stepArr b1 slotType ts
           TSlot _ _ _ _ t -> step b1 t
           TObject fs -> stepFields b1 fs
           TMapped m | inferred m.rename -> step b1 m.value
           TIndexed _ base _ -> step b1 base
           TConditional _ probe _ yes no | not (containsTerm 0 probe inner) -> step (step b1 yes) no
           TNamed _ n args | not (A.null args) && positiveNamed n args -> stepArr b1 _.ty args
           _ -> b1
  -- Single-step coinductive cutoff when a recursive generic pair strictly
  -- grows only through strictly positive (covariant) wrappers or identical
  -- arguments on both sides (so variance cannot flip at level 1), OR when a
  -- subclass/wrapper instantiates the same generic constructor around an
  -- ancestor pair whose target is all-any (e.g. `ZodEffects<ZodType<O,D,I>>`
  -- vs `ZodEffects<ZodType<any,any,any>>`).
  allAnyArgs (TNamed _ _ bs) = not (A.null bs) && A.all (isAny <<< _.ty) bs
  allAnyArgs _ = false
  hasNever d _ | d >= 4 = false
  hasNever d t = case t of
    TNever -> true
    TNamed _ _ as -> A.any (hasNever (d + 1) <<< _.ty) as
    TArray u -> hasNever (d + 1) u
    TReadonlyArray u -> hasNever (d + 1) u
    TTuple _ us -> A.any (hasNever (d + 1) <<< slotType) us
    TUnion us -> A.any (hasNever (d + 1)) us
    TIntersection us -> A.any (hasNever (d + 1)) us
    TIndexed _ o k -> hasNever (d + 1) o || hasNever (d + 1) k
    _ -> false
  noNeverArgs = not <<< hasNever 0
  -- Check whether `x` and `r` wrap the ancestor pair `(a, b)` inside the
  -- exact same structural constructors (e.g. `ZodOptional<ZodNullable<this>>`).
  -- Returns unboxed Int: 0 = mismatch, 1 = ok without hit, 2 = ok with hit.
  sameWrapper a b = wrap 0
    where
    wrap d _ _ | d >= 6 = 0
    wrap d x r
      | sameType x a && sameType r b = 2
      | sameType x r || isAny r = 1
      | otherwise = case x, r of
          TNamed _ lx lxs, TNamed _ rx rxs | lx == rx && A.length lxs == A.length rxs ->
            wrapArgs (d + 1) lxs rxs 0 1
          TTuple p1 lxs, TTuple p2 rxs | p1.readonly == p2.readonly && A.length lxs == A.length rxs ->
            wrapSlots (d + 1) lxs rxs 0 1
          TArray lx, TArray rx -> wrap (d + 1) lx rx
          TReadonlyArray lx, TReadonlyArray rx -> wrap (d + 1) lx rx
          TUnion lxs, TUnion rxs | A.length lxs == A.length rxs -> wrapTypes (d + 1) lxs rxs 0 1
          TIntersection lxs, TIntersection rxs | A.length lxs == A.length rxs -> wrapTypes (d + 1) lxs rxs 0 1
          TIndexed _ lo lk, TIndexed _ ro rk | sameType lk rk -> wrap (d + 1) lo ro
          _, _ -> 0
    wrapArgs d lxs rxs i acc = case A.index lxs i, A.index rxs i of
      Just lx, Just rx ->
        let res = wrap d lx.ty rx.ty
        in if res == 0 then 0 else wrapArgs d lxs rxs (i + 1) (if res == 2 then 2 else acc)
      Nothing, Nothing -> acc
      _, _ -> 0
    wrapSlots d lxs rxs i acc = case A.index lxs i, A.index rxs i of
      Just lx, Just rx ->
        let res = wrap d (slotType lx) (slotType rx)
        in if res == 0 then 0 else wrapSlots d lxs rxs (i + 1) (if res == 2 then 2 else acc)
      Nothing, Nothing -> acc
      _, _ -> 0
    wrapTypes d lxs rxs i acc = case A.index lxs i, A.index rxs i of
      Just lx, Just rx ->
        let res = wrap d lx rx
        in if res == 0 then 0 else wrapTypes d lxs rxs (i + 1) (if res == 2 then 2 else acc)
      Nothing, Nothing -> acc
      _, _ -> 0
  positiveGrows (TNamed _ n xs) right@(TNamed _ rn rs) a@(TNamed _ m ys) b@(TNamed _ rm bs)
    | n == rn && not (A.null xs) && not (A.null rs) && A.length xs == A.length rs =
        if n == m && rn == rm && A.length xs == A.length ys && A.length rs == A.length bs then
          let check i grewL grewR = case A.index xs i, A.index ys i, A.index rs i, A.index bs i of
                Just x, Just y, Just r, Just bv ->
                  let eqCur = sameType x.ty r.ty
                      lSame = sameType x.ty y.ty || sameFreshParam x.ty y.ty
                      rSame = sameType r.ty bv.ty || sameFreshParam r.ty bv.ty
                      lPos = not lSame && (positiveContains 0 x.ty y.ty || positiveContains 0 x.ty a)
                      rPos = not rSame && (positiveContains 0 r.ty bv.ty || positiveContains 0 r.ty b)
                      eqGrow = eqCur && not lSame && (containsTerm 0 x.ty y.ty || containsTerm 0 x.ty a)
                  in if eqGrow then check (i + 1) true true
                     else if (lSame || lPos) && (rSame || rPos) then
                       check (i + 1) (grewL || lPos) (grewR || rPos)
                     else false
                _, _, _, _ -> grewL && (grewR || sameType right b)
          in check 0 false false
        else if allAnyArgs b && noNeverArgs a then
          let paramAllowsWrap idx = case declaredVariances rootRes defs n of
                Just info -> case A.index info.vars idx of
                  Just VCov -> true
                  Just VBivar -> true
                  Just VIndep -> true
                  _ -> false
                Nothing -> false
              check i wrapped = case A.index xs i, A.index rs i of
                Just x, Just r ->
                  let wrapsAnc = paramAllowsWrap i
                        && ((sameWrapper a b x.ty r.ty == 2)
                            || ((sameType x.ty a || positiveContains 0 x.ty a)
                                && (sameType r.ty b || positiveContains 0 r.ty b)))
                      okOther = isAny r.ty || sameType x.ty r.ty || sameType x.ty TNever
                  in if wrapsAnc then check (i + 1) true
                     else if okOther then check (i + 1) wrapped
                     else false
                _, _ -> wrapped
          in check 0 false
        else false
  positiveGrows _ _ _ _ = false
  search pathLen i once left right = case A.index path i of
    Nothing -> false
    Just (Compared _ a b)
      | positiveGrows left right a b -> true
      | (once || i + 1 < pathLen) && pairGrows left right a b -> once || search pathLen (i + 1) true a b || mutualGrowth i
      | otherwise -> search pathLen (i + 1) once left right
    Just (Projected a b)
      | positiveGrows left right a b -> true
      | (once || i + 1 < pathLen) && pairGrows left right a b -> once || search pathLen (i + 1) true a b || mutualGrowth i
      | otherwise -> search pathLen (i + 1) once left right
    Just (Receiver _ _ _) -> search pathLen (i + 1) once left right
  sameFreshParam (TNamed _ a []) (TNamed _ b [])
    | Just (Parameter pa) <- lookupDef a defs
    , Just (Parameter pb) <- lookupDef b defs = sameType pa pb
  sameFreshParam _ _ = false
  grows (TNamed _ n xs) inner@(TNamed _ m ys)
    | not (A.null xs) && A.any (\x -> sameType x.ty inner || containsTerm 0 x.ty inner) xs = true
    | n == m && not (A.null xs) && A.length xs == A.length ys =
        let check i larger = case A.index xs i, A.index ys i of
              Just x, Just y
                | sameType x.ty y.ty || sameFreshParam x.ty y.ty -> check (i + 1) larger
                | containsTerm 0 x.ty y.ty -> check (i + 1) true
                | otherwise -> false
              _, _ -> larger
        in check 0 false
  grows _ _ = false
  matchesInner inner t = case inner of
    TNamed _ m ys -> case t of
      TNamed _ n xs -> n == m && A.length xs == A.length ys && sameType t inner
      _ -> false
    _ -> sameType t inner
  containsTerm depth outer inner = containsBudget 512 depth outer < 0
    where
    containsBudget b d _ | b <= 0 || d > 12 = b
    containsBudget b d cur =
      let b1 = b - 1
          step curB t
            | curB <= 0 = curB
            | matchesInner inner t = -1
            | otherwise = containsBudget curB (d + 1) t
          stepArr :: forall a. Int -> (a -> Type) -> Array a -> Int
          stepArr curB f xs = go 0 curB
            where
            go i rb
              | rb <= 0 = rb
              | otherwise = case A.index xs i of
                  Nothing -> rb
                  Just x -> go (i + 1) (step rb (f x))
      in case cur of
           -- A freshly instantiated method can wrap its parent's parameter
           -- in the next constraint instead of the returned reference itself.
           TNamed _ n [] | Just (Parameter bound) <- lookupDef n defs ->
             if matchesInner inner bound then -1
             else case bound of
               TNamed _ _ args -> if A.any (\p -> matchesInner inner p.ty) args then -1 else b1
               _ -> b1
           TNamed _ _ args -> stepArr b1 _.ty args
           TObject fs -> stepArr b1 _.ty fs
           TUnion ts -> stepArr b1 identity ts
           TIntersection ts -> stepArr b1 identity ts
           TIndexed _ o k -> step (step b1 o) k
           TMapped m ->
             let b2 = step (step b1 m.keys) m.value
             in if b2 <= 0 || inferred m.rename then b2 else step b2 m.rename
           TConditional _ p t y n -> step (step (step (step b1 p) t) y) n
           TKeyOf o -> step b1 o
           TTemplate _ ps -> stepArr b1 _.ty ps
           TArray item -> step b1 item
           TReadonlyArray item -> step b1 item
           TTuple _ items -> stepArr b1 slotType items
           TFunction _ ps ret -> stepArr (step b1 ret) _.ty ps
           _ -> b1

data ParamVariance = VIndep | VBivar | VCov | VContra | VInvar | VAnyCov | VUnmeas

derive instance eqParamVariance :: Eq ParamVariance

combineVariance :: ParamVariance -> ParamVariance -> ParamVariance
combineVariance VUnmeas _ = VUnmeas
combineVariance _ VUnmeas = VUnmeas
combineVariance VIndep v = v
combineVariance v VIndep = v
combineVariance VAnyCov v = case v of
  VCov -> VAnyCov
  VBivar -> VAnyCov
  VInvar -> VAnyCov
  VAnyCov -> VAnyCov
  _ -> VUnmeas
combineVariance v VAnyCov = case v of
  VCov -> VAnyCov
  VBivar -> VAnyCov
  VInvar -> VAnyCov
  VAnyCov -> VAnyCov
  _ -> VUnmeas
combineVariance VInvar _ = VInvar
combineVariance _ VInvar = VInvar
combineVariance VBivar v = v
combineVariance v VBivar = v
combineVariance VCov VCov = VCov
combineVariance VContra VContra = VContra
combineVariance _ _ = VInvar

flipVariance :: ParamVariance -> ParamVariance
flipVariance VCov = VContra
flipVariance VContra = VCov
flipVariance VAnyCov = VUnmeas
flipVariance v = v

composeVariance :: ParamVariance -> ParamVariance -> ParamVariance
composeVariance VIndep _ = VIndep
composeVariance _ VIndep = VIndep
composeVariance VUnmeas _ = VUnmeas
composeVariance _ VUnmeas = VUnmeas
composeVariance VAnyCov _ = VUnmeas
composeVariance VCov VAnyCov = VAnyCov
composeVariance VBivar VAnyCov = VAnyCov
composeVariance _ VAnyCov = VUnmeas
composeVariance _ VBivar = VBivar
composeVariance VInvar _ = VInvar
composeVariance _ VInvar = VInvar
composeVariance VBivar _ = VBivar
composeVariance VCov v = v
composeVariance VContra v = flipVariance v

type CachedVar =
  { var :: ParamVariance
  , unreliable :: Boolean
  }

type VarCache =
  { cache :: Map.Map String CachedVar
  , deps :: Set.Set String
  }

type VarianceResult =
  { var :: ParamVariance
  , unreliable :: Boolean
  , rem :: Int
  , cycled :: Boolean
  , global :: VarCache
  , local :: Map.Map String CachedVar
  }

type DeclaredVarianceInfo =
  { vars :: Array ParamVariance
  , reliables :: Array Boolean
  }

type ObservedVariances =
  { value :: Maybe DeclaredVarianceInfo
  , deps :: Array String
  }

aliasDefPeek :: Definitions -> String -> Maybe Definition
aliasDefPeek defs k = case lookupDefPeek k defs of
  Just def@(AliasBody _ _ _ _ _) -> Just def
  _ -> Nothing

withObservedDefs :: forall a. (Definitions -> String -> { value :: a, deps :: Array String }) -> Definitions -> String -> { value :: a, deps :: Array String, defs :: Array (Maybe Definition) }
withObservedDefs compute defs name =
  let r = compute defs name
  in { value: r.value, deps: r.deps, defs: map (aliasDefPeek defs) r.deps }

sameObservedParams :: Array TypeParam -> Array TypeParam -> Boolean
sameObservedParams ps1 ps2 =
  let n = A.length ps1
  in n == A.length ps2 && go 0 n
  where
  go i n
    | i >= n = true
    | otherwise = case A.index ps1 i, A.index ps2 i of
        Just p1, Just p2 | p1.name == p2.name && p1.modifier == p2.modifier -> go (i + 1) n
        _, _ -> false

sameObservedDefs :: forall r. Definitions -> Definitions -> { deps :: Array String, defs :: Array (Maybe Definition) | r } -> Boolean
sameObservedDefs _ b entry = go 0 (A.length entry.deps)
  where
  sameDef x y
    | sameDefRef x y = true
    | otherwise = case x, y of
        AliasBody ps1 b1 a1 l1 i1, AliasBody ps2 b2 a2 l2 i2 ->
          a1 == a2 && l1 == l2 && i1 == i2 && sameTypeRef b1 b2 && sameObservedParams ps1 ps2
        _, _ -> false
  go i n
    | i >= n = true
    | otherwise = case A.index entry.deps i, A.index entry.defs i of
        Just k, Just prev -> case prev, aliasDefPeek b k of
          Just x, Just y | sameDef x y -> go (i + 1) n
          Nothing, Nothing -> go (i + 1) n
          _, _ -> false
        _, _ -> false

type ClassThisSummary =
  { plain :: Boolean
  , fieldCount :: Int
  , unverifiedThis :: Array String
  }

type ObservedClassThis =
  { value :: Maybe ClassThisSummary
  , deps :: Array String
  }

classThisSummary :: Resolver -> Definitions -> String -> Maybe ClassThisSummary
classThisSummary rootRes defs y =
  let res = reuseMapKeyObserved 3 defs y sameObservedDefs (withObservedDefs (computeClassThisSummary rootRes))
  in observeDefDeps defs res.deps res.value

classBodyFields :: Type -> Maybe (Array Field)
classBodyFields = case _ of
  TObject fs -> Just fs
  TIntersection parts -> case A.head parts of
    Just (TObject fs) -> Just fs
    _ -> Nothing
  _ -> Nothing

computeClassThisSummary :: Resolver -> Definitions -> String -> ObservedClassThis
computeClassThisSummary rootRes defs y = case lookupDef y defs of
  Just (AliasBody ps body _ _ _) | Just fs <- classBodyFields body ->
    let extraThis = case body of
          TIntersection parts -> A.any mentionsThis (A.drop 1 parts)
          _ -> false
    in case if extraThis then Nothing else traverse (\f -> map (\k -> { f, k }) (plainBaseFieldKey f)) fs of
      Nothing -> { value: Just { plain: false, fieldCount: A.length fs, unverifiedThis: [] }, deps: [y] }
      Just keyed ->
        let paramNames = Set.fromFoldable (map _.name ps)
            mentionsParam t = not (Set.isEmpty paramNames) && mayReferTo (\n -> Set.member n paramNames) t
            bivarSafe f = case f.kind, f.ty of
              MethodKey, TFunction ns mps ret ->
                let localBound = if A.null ns then Set.empty else Set.fromFoldable (map _.name ns)
                    mentionsOuterParam t = not (Set.isEmpty paramNames) && mayReferTo (\n -> Set.member n paramNames && not (Set.member n localBound)) t
                in not (A.any (mentionsThis <<< _.ty) mps) && not (mentionsOuterParam ret)
              ClassProperty _ _ info, TFunction ns mps ret | info.method || info.bivariant ->
                let localBound = if A.null ns then Set.empty else Set.fromFoldable (map _.name ns)
                    mentionsOuterParam t = not (Set.isEmpty paramNames) && mayReferTo (\n -> Set.member n paramNames && not (Set.member n localBound)) t
                in not (A.any (mentionsThis <<< _.ty) mps) && not (mentionsOuterParam ret)
              _, _ -> not (mentionsParam f.ty)
            step acc item =
              let f = item.f
                  writeThis = case f.kind of
                    ClassProperty _ _ info -> not (inferred info.write) && mentionsThis info.write
                    _ -> false
                  tyThis = mentionsThis f.ty
              in if not tyThis && not writeThis then acc
                 else if writeThis then acc { unverified = A.snoc acc.unverified item.k }
                 else
                   let res = measureVarianceBudget rootRes defs false false (Set.singleton y) y 0 4096 acc.global acc.local "this" (TObject [f])
                       ok = res.var == VIndep || res.var == VCov || (res.var == VBivar && bivarSafe f)
                   in { unverified: if ok then acc.unverified else A.snoc acc.unverified item.k
                      , global: res.global, local: res.local }
            done = A.foldl step { unverified: [], global: { cache: Map.empty, deps: Set.singleton y }, local: Map.empty } keyed
        in { value: Just { plain: true, fieldCount: A.length fs, unverifiedThis: done.unverified }
           , deps: Set.toUnfoldable done.global.deps }
  _ -> { value: Nothing, deps: [y] }

declaredVariances :: Resolver -> Definitions -> String -> Maybe DeclaredVarianceInfo
declaredVariances rootRes defs x =
  let res = reuseMapKeyObserved 2 defs x sameObservedDefs (withObservedDefs (computeDeclaredVariances rootRes))
  in observeDefDeps defs res.deps res.value

hasDataTarget :: Type -> String -> Boolean
hasDataTarget body pName = hasData body
  where
  hasData = case _ of
    TObject fs -> A.any (\f -> isJust (plainBaseFieldKey f) && not (mentionsThis f.ty) && mayReferTo (_ == pName) f.ty) fs
    TIntersection parts -> A.any hasData parts
    _ -> false

mentionsThis :: Type -> Boolean
mentionsThis = case _ of
  TNamed _ "this" _ -> true
  TNamed _ _ [] -> false
  ty@(TNamed _ _ _) -> reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TObject fs) -> not (A.null fs) && reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TUnion ts) -> not (A.null ts) && reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TIntersection ts) -> not (A.null ts) && reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TFunction _ _ _) -> reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TConditional _ _ _ _ _) -> reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TMapped _) -> reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TIndexed _ _ _) -> reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TInstantiation _ _) -> reuseTypeFlag 8 ty mentionsThisWalk
  ty@(TTuple _ xs) -> not (A.null xs) && reuseTypeFlag 8 ty mentionsThisWalk
  TArray t -> mentionsThis t
  TReadonlyArray t -> mentionsThis t
  TSlot _ _ _ _ t -> mentionsThis t
  TKeyOf t -> mentionsThis t
  TPredicate _ _ _ _ t -> mentionsThis t
  TInference _ _ b -> mentionsThis b
  TTemplate _ ps -> A.any (mentionsThis <<< _.ty) ps
  _ -> false

mentionsThisWalk :: Type -> Boolean
mentionsThisWalk = case _ of
  TNamed _ name args -> name == "this" || A.any (mentionsThis <<< _.ty) args
  TInstantiation target args -> mentionsThis target || A.any (mentionsThis <<< _.ty) args
  TConditional _ probe test yes no -> mentionsThis probe || mentionsThis test || mentionsThis yes || mentionsThis no
  TInference _ _ bound -> mentionsThis bound
  TMapped m -> mentionsThis m.keys || mentionsThis m.rename || mentionsThis m.value
  TTemplate _ ps -> A.any (mentionsThis <<< _.ty) ps
  TKeyOf owner -> mentionsThis owner
  TIndexed _ owner key -> mentionsThis owner || mentionsThis key
  TUnion ts -> A.any mentionsThis ts
  TIntersection ts -> A.any mentionsThis ts
  TTuple _ ts -> A.any mentionsThis ts
  TSlot _ _ _ _ t -> mentionsThis t
  TArray t -> mentionsThis t
  TReadonlyArray t -> mentionsThis t
  TPredicate _ _ _ _ t -> mentionsThis t
  TFunction ns ps ret ->
    mentionsThis ret || A.any (mentionsThis <<< _.ty) ps
      || A.any (\p -> mentionsThis p.constraint || mentionsThis p.defaultType) ns
  TObject fs -> A.any fieldThis fs
  _ -> false
  where
  fieldThis f = mentionsThis f.ty || case f.kind of
    IndexKey _ k -> mentionsThis k
    ComputedKey _ k -> mentionsThis k
    ComputedMethod k -> mentionsThis k
    AccessorKey a -> mentionsThis a.key || mentionsThis a.write
    ClassProperty _ _ info -> mentionsThis info.write
    _ -> false

isSimpleForward :: Array TypeParam -> Type -> Boolean
isSimpleForward ps = case _ of
  TNamed at _ fargs -> at /= -2 && A.length fargs == A.length ps && A.all identity (A.zipWith (\p a -> case a.ty of
    TNamed _ an [] -> p.name == an
    _ -> false) ps fargs)
  _ -> false

explicitParamVariance :: Boolean -> Type -> TypeParam -> Maybe ParamVariance
explicitParamVariance iface body p =
  let allowed = iface || case body of
        TObject _ -> true
        TFunction _ _ _ -> true
        TMapped _ -> true
        TIntersection parts -> case A.head parts of
          Just (TObject _) -> true
          _ -> false
        _ -> false
  in if not allowed then Nothing
     else case p.modifier of
       "out" -> Just VCov
       "in" -> Just VContra
       "in out" -> Just VInvar
       _ -> Nothing

computeDeclaredVariances :: Resolver -> Definitions -> String -> ObservedVariances
computeDeclaredVariances rootRes defs x = case lookupDef x defs of
  Just (AliasBody ps body _ _ iface) | not (A.null ps) && (case body of
    TNamed _ _ _ -> not (isSimpleForward ps body) && (iface || isWrappedObject 0 body)
    _ -> true) ->
      let allowCondInvar = iface || case body of
            TObject _ -> true
            TIntersection _ -> true
            TNamed _ _ _ -> isWrappedObject 0 body
            _ -> false
          step acc p = case explicitParamVariance iface body p of
            Just ev ->
              { vars: A.snoc acc.vars ev
              , reliables: A.snoc acc.reliables true
              , global: acc.global
              , local: acc.local }
            Nothing ->
              let res = measureVarianceBudget rootRes defs allowCondInvar (hasDataTarget body p.name) (Set.singleton x) x 0 8192 acc.global acc.local p.name body
                  rel = allowCondInvar && not res.unreliable && res.var /= VUnmeas && res.var /= VAnyCov
              in { vars: A.snoc acc.vars res.var
                 , reliables: A.snoc acc.reliables rel
                 , global: res.global
                 , local: res.local }
          done = A.foldl step { vars: [], reliables: [], global: { cache: Map.empty, deps: Set.singleton x }, local: Map.empty } ps
          value = if A.all (eq VUnmeas) done.vars then Nothing else Just { vars: done.vars, reliables: done.reliables }
      in { value, deps: Set.toUnfoldable done.global.deps }
  _ -> { value: Nothing, deps: [x] }
  where
  isWrappedObject d t
    | d >= 4 = false
    | otherwise = case t of
        TObject _ -> true
        TIntersection _ -> true
        TMapped _ -> true
        TNamed _ tgt _ -> case lookupDef tgt defs of
          Just (AliasBody _ inner _ _ innerIface) -> innerIface || isWrappedObject (d + 1) inner
          _ -> false
        _ -> false

measureVarianceBudget :: Resolver -> Definitions -> Boolean -> Boolean -> Set.Set String -> String -> Int -> Int -> VarCache -> Map.Map String CachedVar -> String -> Type -> VarianceResult
measureVarianceBudget rootRes defs allowCondInvar ownerData seen owner depth rem global0 local0 target ty
  | rem <= 0 = { var: VUnmeas, unreliable: true, rem: 0, cycled: false, global: global0, local: local0 }
  | depth >= 64 = { var: VUnmeas, unreliable: true, rem, cycled: false, global: global0, local: local0 }
  | otherwise =
      let rem1 = rem - 1
          foldVars :: forall a. (Int -> VarCache -> Map.Map String CachedVar -> a -> VarianceResult) -> ParamVariance -> Boolean -> Int -> Boolean -> VarCache -> Map.Map String CachedVar -> Array a -> VarianceResult
          foldVars f acc0 u0 r0 cyc0 g0 l0 xs = loop 0 acc0 u0 r0 cyc0 g0 l0
            where
            n = A.length xs
            loop i acc u r cyc g l
              | acc == VUnmeas || r <= 0 = ret VUnmeas r cyc g l
              | i >= n = withUnrel u (ret acc r cyc g l)
              | otherwise = case A.index xs i of
                  Nothing -> withUnrel u (ret acc r cyc g l)
                  Just x ->
                    let next = f r g l x
                        comb = combineVariance acc next.var
                        u' = u || next.unreliable
                        cyc' = cyc || next.cycled
                    in if comb == VUnmeas || next.rem <= 0 then ret VUnmeas next.rem cyc' next.global next.local
                       else loop (i + 1) comb u' next.rem cyc' next.global next.local
          go r g l t = measureVarianceBudget rootRes defs allowCondInvar ownerData seen owner (depth + 1) r g l target t
          goTarget tgt r g l t = measureVarianceBudget rootRes defs allowCondInvar false seen owner (depth + 1) r g l tgt t
          isCallbackParam d g t
            | d >= 8 = { hit: false, g }
            | otherwise = case t of
                TFunction _ _ (TPredicate _ _ _ _ _) -> { hit: false, g }
                TFunction _ _ _ -> { hit: true, g }
                TNamed _ n _ ->
                  let g1 = if n == "this" || n == target then g else addDep n g
                  in case lookupDef n defs of
                    Just (AliasBody _ body _ _ _) -> isCallbackParam (d + 1) g1 body
                    _ -> { hit: false, g: g1 }
                TUnion [one, TUndefined] -> isCallbackParam (d + 1) g one
                TUnion [TUndefined, one] -> isCallbackParam (d + 1) g one
                _ -> { hit: false, g }
          mayTouchTarget t = mayReferTo (_ == target) t || (ownerData && hasThisMention t)
          eraseLocals ns =
            if A.null ns then identity
            else
              let env = Map.fromFoldable (map (\p -> Tuple p.name TAny) ns)
              in \t -> if mayTouchTarget t then substitute env t else t
          measureCallbackFn r g l ns ps retTy =
            if A.any (\p -> p.name == target) ns then ret VIndep r false g l
            else
              let er = eraseLocals ns
                  rv = go r g l (er retTy)
                  rv' = composeVariance VBivar rv.var
              in if rv' == VUnmeas || rv.rem <= 0 then ret VUnmeas rv.rem rv.cycled rv.global rv.local
                 else foldVars (\r' g' l' p -> go r' g' l' (er p.ty)) rv' rv.unreliable rv.rem rv.cycled rv.global rv.local ps
          measureMethodFn r g l ns ps retTy =
            if A.any (\p -> p.name == target) ns then ret VIndep r false g l
            else
              let er = eraseLocals ns
                  rv = go r g l (er retTy)
                  localConstraintTouches = not (A.null ns) && A.any (\q -> mayTouchTarget q.constraint) ns
                  res = if rv.var == VUnmeas || rv.rem <= 0 then ret VUnmeas rv.rem rv.cycled rv.global rv.local
                    else foldVars (\r' g' l' p ->
                      if not (mayTouchTarget p.ty) then ret VIndep r' false g' l'
                      else
                        let pty = er p.ty
                            wrapRest v = if p.rest then markUnrel v else v
                        in if p.name == "this" then
                          let pv = go r' g' l' pty
                          in wrapRest (pv { var = flipVariance pv.var })
                        else case unwrapCallback pty of
                          Just cbFn -> wrapRest (measureCallbackFn r' g' l' cbFn.ns cbFn.ps cbFn.ret)
                          Nothing ->
                            let cb = isCallbackParam 0 g' pty
                            in if cb.hit then ret VUnmeas r' false cb.g l'
                               else
                                 let pv = go r' cb.g l' pty
                                 in wrapRest (pv { var = composeVariance VBivar pv.var })) rv.var (rv.unreliable || localConstraintTouches) rv.rem rv.cycled rv.global rv.local ps
              in if localConstraintTouches then markUnrel res else res
          unwrapCallback = case _ of
            TFunction cns cps cret | not (isPredRet cret) -> Just { ns: cns, ps: cps, ret: cret }
            TUnion [TFunction cns cps cret, TUndefined] | not (isPredRet cret) -> Just { ns: cns, ps: cps, ret: cret }
            TUnion [TUndefined, TFunction cns cps cret] | not (isPredRet cret) -> Just { ns: cns, ps: cps, ret: cret }
            TUnion [TFunction cns cps cret, TNull] | not (isPredRet cret) -> Just { ns: cns, ps: cps, ret: cret }
            TUnion [TNull, TFunction cns cps cret] | not (isPredRet cret) -> Just { ns: cns, ps: cps, ret: cret }
            TUnion [TFunction cns cps cret, TNull, TUndefined] | not (isPredRet cret) -> Just { ns: cns, ps: cps, ret: cret }
            TUnion [TFunction cns cps cret, TUndefined, TNull] | not (isPredRet cret) -> Just { ns: cns, ps: cps, ret: cret }
            _ -> Nothing
          isPredRet (TPredicate _ _ _ _ _) = true
          isPredRet _ = false
      in case ty of
          TNamed _ n [] | n == target -> ret VCov rem1 false global0 local0
          TNamed _ _ [] -> ret VIndep rem1 false global0 local0
          TNamed _ other args ->
            if not (A.any (mayTouchTarget <<< _.ty) args) then ret VIndep rem1 false global0 local0
            else if Set.member other seen then ret VIndep rem1 (other /= owner) global0 local0
            else
              let followFwd d cur g =
                    let g1 = addDep cur g
                    in case lookupDef cur defs of
                      Just (AliasBody curPs curBody _ _ _)
                        | d < 8, isSimpleForward curPs curBody
                        , TNamed _ tgt _ <- curBody
                        , not (Set.member tgt seen) ->
                          case lookupDef tgt defs of
                            Just (AliasBody nextPs _ _ _ _) | A.length nextPs == A.length curPs ->
                              followFwd (d + 1) tgt g1
                            _ -> { name: cur, entry: Just (AliasBody curPs curBody 0 0 false), g: g1 }
                      entry -> { name: cur, entry, g: g1 }
                  fwd = followFwd 0 other global0
                  resolvedOther = fwd.name
                  g0 = fwd.g
              in if Set.member resolvedOther seen then ret VIndep rem1 (resolvedOther /= owner) g0 local0
                 else case fwd.entry of
                Just (AliasBody qs otherBody _ _ otherIface) ->
                  let sameAsOwner = case lookupDef owner defs of
                        Just (AliasBody _ ob _ _ _) -> sameTypeRef ob otherBody
                        _ -> false
                      sameAsSeen = not sameAsOwner && Set.size seen > 1 && A.any (\s -> case lookupDef s defs of
                        Just (AliasBody _ sb _ _ _) -> sameTypeRef sb otherBody
                        _ -> false) (Set.toUnfoldable seen :: Array String)
                  in if sameAsOwner then ret VIndep rem1 false g0 local0
                  else if sameAsSeen then ret VIndep rem1 true g0 local0
                  else if A.length args <= A.length qs && A.length args >= minimumArity qs then
                    let seen' = Set.insert resolvedOther (Set.insert other seen)
                        inst = if A.length args == A.length qs then Nothing else Just (instantiate qs (map _.ty args))
                        argAt i q = case A.index args i of
                          Just arg -> Just arg.ty
                          Nothing -> inst >>= Map.lookup q.name
                        -- A distributive conditional over an `any` argument whose true or
                        -- false arm returns the distributed parameter reduces to `... | any = any`,
                        -- independent of every other type argument.
                        distAnyCollapse = case otherBody of
                          TConditional binder (TNamed _ pn []) _ yes no ->
                            let kept = if binder == "" then TNamed (-1) pn [] else TNamed (-1) binder []
                            in (sameType yes kept || sameType no kept) && case A.findIndex (\q -> q.name == pn) qs of
                              Just idx -> case A.index qs idx >>= argAt idx of
                                Just aTy -> isAny aTy
                                Nothing -> false
                              Nothing -> false
                          _ -> false
                        -- When a non-object type alias (e.g. `Update<T, { k: F<X> }>` or
                        -- `KnownKeysOnly<T, DBQueryConfig<...>>`) is applied to a fixed-key
                        -- object or alias mentioning `target`, or `ExtractObjectValues` is
                        -- applied to a remapped mapped type, instantiating lets `keyof` /
                        -- indexed access inspect the actual shape.
                        hasConcreteObjectArg = case otherBody of
                          TObject _ -> false
                          _ -> A.any (\a -> case a.ty of
                            TObject fs ->
                              not (A.null fs)
                                && A.all (\f -> case f.kind of
                                  IndexKey _ _ -> false
                                  _ -> true) fs
                                && mayReferTo (_ == target) a.ty
                            _ -> false) args
                        hasMappedBody = case _ of
                          TMapped _ -> true
                          TIntersection parts -> A.any (\p -> case p of
                            TMapped _ -> true
                            _ -> false) parts
                          _ -> false
                        hasKeyOfFixedArg = hasMappedBody otherBody
                          && A.any (\a -> mayReferTo (_ == target) a.ty && keyOfIndependent 0 seen' target a.ty) args
                        hasRemappedEovArg = case otherBody of
                          TIndexed _ (TNamed _ p1 []) (TKeyOf (TNamed _ p2 [])) | p1 == p2 ->
                            case args of
                              [a0] -> case a0.ty of
                                TMapped m -> not (inferred m.rename) && mayReferTo (_ == target) a0.ty
                                _ -> false
                              _ -> false
                          _ -> false
                        hasThisProjectionArg = ownerData && depth <= 20 && case otherBody of
                          TObject _ -> false
                          TFunction _ _ _ -> false
                          TConditional _ _ _ _ (TNamed _ "Omit" _) -> false
                          _ -> not (mentionsName owner otherBody)
                            && A.any identity (A.mapWithIndex (\i q -> case argAt i q of
                              Just (TNamed _ "this" []) -> indexesParam q.name otherBody
                              _ -> false) qs)
                        nArgs = A.length qs
                        loopArgs i acc u r cyc g l
                          | acc == VUnmeas || r <= 0 = ret VUnmeas r cyc g l
                          | i >= nArgs = withUnrel u (ret acc r cyc g l)
                          | otherwise = case A.index qs i of
                              Just q -> case argAt i q of
                                Just argTy ->
                                  if not (mayTouchTarget argTy) then loopArgs (i + 1) acc u r cyc g l
                                  else
                                    let av = go r g l argTy
                                        cyc1 = cyc || av.cycled
                                    in if av.var == VIndep then loopArgs (i + 1) acc (u || av.unreliable) av.rem cyc1 av.global av.local
                                       else if av.var == VUnmeas || av.rem <= 0 then ret VUnmeas av.rem cyc1 av.global av.local
                                       else
                                         let key = resolvedOther <> "\x00" <> q.name
                                             ov = case explicitParamVariance otherIface otherBody q of
                                               Just ev -> ret ev (av.rem - 1) false av.global av.local
                                               Nothing -> case Map.lookup key av.global.cache of
                                                 Just cv -> withUnrel cv.unreliable (ret cv.var (av.rem - 1) false av.global av.local)
                                                 Nothing -> case Map.lookup key av.local of
                                                   Just cv -> withUnrel cv.unreliable (ret cv.var (av.rem - 1) true av.global av.local)
                                                   Nothing ->
                                                     let res = measureVarianceBudget rootRes defs allowCondInvar (hasDataTarget otherBody q.name) seen' resolvedOther (depth + 1) av.rem av.global av.local q.name otherBody
                                                         cv = { var: res.var, unreliable: res.unreliable }
                                                         g' = if (res.var == VUnmeas || not res.cycled) && res.rem > 0
                                                              then res.global { cache = Map.insert key cv res.global.cache }
                                                              else res.global
                                                         l' = if res.cycled && res.var /= VUnmeas && res.rem > 0
                                                              then Map.insert key cv res.local
                                                              else res.local
                                                     in withUnrel res.unreliable (ret res.var res.rem res.cycled g' l')
                                             isNakedTarget = case argTy of
                                               TNamed _ an [] -> an == target
                                               _ -> false
                                             composed =
                                               if ov.var == VAnyCov then
                                                 if isNakedTarget then VAnyCov
                                                 else if allowCondInvar && depth > 0 then VInvar
                                                 else VUnmeas
                                               else composeVariance ov.var av.var
                                             comb = combineVariance acc composed
                                             u2 = u || av.unreliable || ov.unreliable || composed == VAnyCov
                                             cyc2 = cyc1 || ov.cycled
                                         in if comb == VUnmeas || ov.rem <= 0 then ret VUnmeas ov.rem cyc2 ov.global ov.local
                                            else loopArgs (i + 1) comb u2 ov.rem cyc2 ov.global ov.local
                                Nothing -> ret VUnmeas r cyc g l
                              Nothing -> ret VUnmeas r cyc g l
                    in if distAnyCollapse then ret VIndep rem1 false g0 local0
                       else if hasThisProjectionArg then
                         let env = fromMaybe (instantiate qs (map _.ty args)) inst
                         in measureVarianceBudget rootRes defs allowCondInvar ownerData seen' owner (depth + 1) rem1 g0 local0 target (substitute env otherBody)
                       else if hasConcreteObjectArg || hasKeyOfFixedArg || hasRemappedEovArg then
                         let env = fromMaybe (instantiate qs (map _.ty args)) inst
                         in measureVarianceBudget rootRes defs allowCondInvar false seen' resolvedOther (depth + 1) rem1 g0 local0 target (substitute env otherBody)
                       else
                         let res = loopArgs 0 VIndep false rem1 false g0 local0
                             -- When a conditional type alias receives an erased `any`
                             -- argument (e.g. from a generic method's local type param)
                             -- and evaluates to `any`, `never`, or a non-nullish union
                             -- containing `{}`, every instantiation is mutually
                             -- assignable regardless of the remaining arguments.
                             isCondAlias = not otherIface && case otherBody of
                               TConditional _ _ _ _ _ -> true
                               _ -> false
                             tryAnyCondCollapse _ =
                               let defsOwner = case lookupDef owner defs of
                                     Just (AliasBody ownerPs _ _ _ _) ->
                                       A.foldl (\d p -> Map.insert p.name (Parameter p.constraint) d) defs ownerPs
                                     _ -> defs
                                   defs1 = if memberDef target defsOwner then defsOwner
                                           else Map.insert target (Parameter TUnknown) defsOwner
                                   defs' = Map.insert "@in-variance-eval" StaticParameter defs1
                                   evalRes = rootRes defs' (TNamed (-1) resolvedOther args)
                                   isEmptyObj = case _ of
                                     TObject [] -> true
                                     TIntersection ps -> not (A.null ps) && A.all isEmptyObj ps
                                     _ -> false
                                   isNonNullish d t
                                     | d >= 6 = false
                                     | otherwise = case t of
                                         TObject _ -> true
                                         TMapped _ -> true
                                         TArray _ -> true
                                         TReadonlyArray _ -> true
                                         TTuple _ _ -> true
                                         TFunction _ _ _ -> true
                                         TString -> true
                                         TNumber -> true
                                         TBoolean -> true
                                         TBigInt -> true
                                         TSymbol -> true
                                         TNonPrimitive -> true
                                         TLiteral _ _ -> true
                                         TNever -> true
                                         TIntersection ps -> A.any (isNonNullish (d + 1)) ps
                                         TUnion ps -> not (A.null ps) && A.all (isNonNullish (d + 1)) ps
                                         TNamed _ n _ -> case lookupDef n defs' of
                                           Just (AliasBody _ b _ _ _) -> isNonNullish (d + 1) b
                                           Nothing -> n == "Record" || n == "Array" || n == "ReadonlyArray"
                                           _ -> false
                                         _ -> false
                                   isTopNonNullish = case evalRes of
                                     TUnion arms -> A.any isEmptyObj arms && A.all (isNonNullish 0) arms
                                     t -> isEmptyObj t
                               in if isAny evalRes then ret VBivar res.rem false res.global res.local
                                  else if sameType evalRes TNever then ret VIndep res.rem false res.global res.local
                                  else if isTopNonNullish then ret VBivar res.rem false res.global res.local
                                  else res
                         in if allowCondInvar && depth > 0 && not (memberDef "@in-variance-eval" defs)
                               && (res.var == VUnmeas || res.var == VInvar) && isCondAlias && A.any (isAny <<< _.ty) args
                            then tryAnyCondCollapse unit
                            else res
                  else ret VUnmeas rem1 false g0 local0
                _ ->
                  if other == "Record" && A.length args == 2 then
                    case A.index args 0, A.index args 1 of
                      Just k, Just v ->
                        let kv = go rem1 g0 local0 k.ty
                            c1 = composeVariance VContra kv.var
                        in if c1 == VUnmeas || kv.rem <= 0 then ret VUnmeas 0 kv.cycled kv.global kv.local
                           else
                             let vv = go kv.rem kv.global kv.local v.ty
                             in withUnrel (kv.unreliable || vv.unreliable)
                                  (ret (combineVariance c1 (composeVariance VCov vv.var)) vv.rem (kv.cycled || vv.cycled) vv.global vv.local)
                      _, _ -> ret VUnmeas 0 false g0 local0
                  else if (Async.recognized other || other == "Array" || other == "ReadonlyArray"
                           || other == "NonNullable" || other == "Awaited") && A.length args == 1 then
                    case A.index args 0 of
                      Just a0 -> go rem1 g0 local0 a0.ty
                      Nothing -> ret VUnmeas 0 false g0 local0
                  else if (other == "Partial" || other == "Readonly") && A.length args == 1 then
                    case A.index args 0 of
                      Just a0 ->
                        let av = go rem1 g0 local0 a0.ty
                        in withUnrel (av.var /= VIndep) av
                      Nothing -> ret VUnmeas 0 false g0 local0
                  else if Standard.collection other then
                    foldVars (\r g l a -> go r g l a.ty) VIndep false rem1 false g0 local0 args
                  else if (other == "Pick" || other == "Omit" || other == "Exclude") && A.length args == 2 then
                    case A.index args 0, A.index args 1 of
                      Just t0, Just k0 ->
                        let kv = if mayTouchTarget k0.ty then go rem1 g0 local0 k0.ty else ret VIndep rem1 false g0 local0
                        in if kv.var == VUnmeas || kv.rem <= 0 then fallbackCond kv.rem kv.cycled kv.global kv.local
                           else
                             let kVar = if other == "Omit" then kv.var else flipVariance kv.var
                                 tv = if mayTouchTarget t0.ty then go kv.rem kv.global kv.local t0.ty else ret VIndep kv.rem false kv.global kv.local
                                 comb = combineVariance kVar tv.var
                                 cy = kv.cycled || tv.cycled
                                 omitUnrel = other == "Omit" && tv.var /= VIndep
                             in if comb == VUnmeas || tv.rem <= 0 then fallbackCond tv.rem cy tv.global tv.local
                                else withUnrel (kv.unreliable || tv.unreliable || omitUnrel) (ret comb tv.rem cy tv.global tv.local)
                      _, _ -> fallbackCond rem1 false g0 local0
                  else if Iterators.generic other then
                    case A.index args 0, A.index args 1, A.index args 2 of
                      Just y0, Just r0, Just n0 ->
                        let yv = go rem1 g0 local0 y0.ty
                        in if yv.var == VUnmeas || yv.rem <= 0 then ret VUnmeas 0 yv.cycled yv.global yv.local
                           else
                             let rv = go yv.rem yv.global yv.local r0.ty
                                 c1 = combineVariance yv.var rv.var
                                 cy1 = yv.cycled || rv.cycled
                                 u1 = yv.unreliable || rv.unreliable
                             in if c1 == VUnmeas || rv.rem <= 0 then ret VUnmeas 0 cy1 rv.global rv.local
                                else
                                  let nv = go rv.rem rv.global rv.local n0.ty
                                  in withUnrel (u1 || nv.unreliable) (ret (combineVariance c1 (composeVariance VBivar nv.var)) nv.rem (cy1 || nv.cycled) nv.global nv.local)
                      Just y0, Just r0, Nothing ->
                        let yv = go rem1 g0 local0 y0.ty
                        in if yv.var == VUnmeas || yv.rem <= 0 then ret VUnmeas 0 yv.cycled yv.global yv.local
                           else
                             let rv = go yv.rem yv.global yv.local r0.ty
                             in withUnrel (yv.unreliable || rv.unreliable) (ret (combineVariance yv.var rv.var) rv.rem (yv.cycled || rv.cycled) rv.global rv.local)
                      Just y0, Nothing, Nothing -> go rem1 g0 local0 y0.ty
                      _, _, _ -> ret VUnmeas 0 false g0 local0
                  else if other == "ReturnType" && A.length args == 1 then
                    case A.index args 0 of
                      Just a0 -> case a0.ty of
                        TFunction ns _ retTy ->
                          if A.any (\p -> p.name == target) ns then ret VIndep rem1 false g0 local0
                          else go rem1 g0 local0 (eraseLocals ns retTy)
                        TIndexed _ (TNamed _ "this" []) (TLiteral raw TString) | target /= "this" && depth <= 20 ->
                          let mName = unquote raw
                              mKey = "@ret#" <> owner <> "\x00" <> mName
                          in if Set.member mKey seen then ret VIndep rem1 false g0 local0
                             else case ownerMethod mName of
                               Just m ->
                                 if A.any (\p -> p.name == target) m.ns then ret VIndep rem1 false g0 local0
                                 else measureVarianceBudget rootRes defs allowCondInvar ownerData (Set.insert mKey seen) owner (depth + 1) rem1 g0 local0 target (eraseLocals m.ns m.retTy)
                               Nothing -> ret VIndep rem1 false g0 local0
                        otherArg ->
                          let av = go rem1 g0 local0 otherArg
                          in if av.var == VIndep then av
                             else ret VUnmeas rem1 false av.global av.local
                      Nothing -> ret VUnmeas 0 false g0 local0
                  -- An unbound type name (neither an AliasBody in `defs` nor a built-in/library
                  -- generic, e.g. a forward cycle reference on Pass 1) is never
                  -- expanded by `Types.resolve` and is compared solely by name in
                  -- `Structural.relate`, so its arguments do not affect variance.
                  else if not (Library.isLibrary ty)
                       && Standard.typeArity other == 0
                       && not (Web.generic other)
                       && not (TypedArrays.generic other)
                       && not (A.elem other ["Required", "ThisType", "NoInfer", "Extract", "ReturnType", "InstanceType", "Parameters", "ConstructorParameters", "Uppercase", "Lowercase", "Capitalize", "Uncapitalize"]) then
                    ret VIndep rem1 false g0 local0
                  else ret VUnmeas rem1 false g0 local0
          TArray t -> go rem1 global0 local0 t
          TReadonlyArray t -> go rem1 global0 local0 t
          TTuple _ slots -> foldVars (\r g l s -> go r g l (slotType s)) VIndep false rem1 false global0 local0 slots
          TUnion ts -> foldVars go VIndep false rem1 false global0 local0 ts
          TIntersection ts -> foldVars go VIndep false rem1 false global0 local0 ts
          TFunction ns ps retTy ->
            if A.any (\p -> p.name == target) ns then ret VIndep rem1 false global0 local0
            else
              let er = eraseLocals ns
                  rv = go rem1 global0 local0 (er retTy)
                  localConstraintTouches = not (A.null ns) && A.any (\q -> mayTouchTarget q.constraint) ns
                  res = if rv.var == VUnmeas || rv.rem <= 0 then ret VUnmeas 0 rv.cycled rv.global rv.local
                    else foldVars (\r g l p ->
                      let pv = go r g l (er p.ty)
                          flipped = pv { var = flipVariance pv.var }
                      in if p.rest then markUnrel flipped else flipped) rv.var (rv.unreliable || localConstraintTouches) rv.rem rv.cycled rv.global rv.local ps
              in if localConstraintTouches then markUnrel res else res
          TObject fs ->
            let fieldVar r g l f = case f.kind of
                  MethodKey -> case f.ty of
                    TFunction ns ps retTy -> measureMethodFn r g l ns ps retTy
                    _ -> go r g l f.ty
                  ClassProperty _ _ info | info.method || info.bivariant -> case f.ty of
                    TFunction ns ps retTy -> measureMethodFn r g l ns ps retTy
                    _ -> go r g l f.ty
                  AccessorKey a ->
                    let gv = if a.getter then go r g l f.ty else ret VIndep r false g l
                    in if gv.var == VUnmeas || gv.rem <= 0 then ret VUnmeas 0 gv.cycled gv.global gv.local
                       else
                         let wv = go gv.rem gv.global gv.local a.write
                         in withUnrel (gv.unreliable || wv.unreliable)
                              (ret (combineVariance gv.var (flipVariance wv.var)) wv.rem (gv.cycled || wv.cycled) wv.global wv.local)
                  IndexKey _ k ->
                    let kv = go r g l k
                        c1 = flipVariance kv.var
                    in if c1 == VUnmeas || kv.rem <= 0 then ret VUnmeas 0 kv.cycled kv.global kv.local
                       else
                         let vv = go kv.rem kv.global kv.local f.ty
                         in withUnrel (kv.unreliable || vv.unreliable)
                              (ret (combineVariance c1 vv.var) vv.rem (kv.cycled || vv.cycled) vv.global vv.local)
                  NamedKey -> go r g l f.ty
                  ReadonlyKey -> go r g l f.ty
                  ClassProperty _ _ _ -> go r g l f.ty
                  CallKey -> go r g l f.ty
                  MergedCallKey _ -> go r g l f.ty
                  ConstructKey -> go r g l f.ty
                  ClassKey -> go r g l f.ty
                  ClassConstructor _ -> go r g l f.ty
                  AbstractClass _ _ -> go r g l f.ty
                  ComputedKey _ q | not (mayReferTo (_ == target) q) -> go r g l f.ty
                  ComputedMethod q | not (mayReferTo (_ == target) q) -> case f.ty of
                    TFunction ns ps retTy -> measureMethodFn r g l ns ps retTy
                    _ -> go r g l f.ty
                  _ -> if mayReferTo (_ == target) f.ty then ret VUnmeas 0 false g l else ret VIndep r false g l
            in foldVars fieldVar VIndep false rem1 false global0 local0 fs
          TMapped m ->
            let fallbackMapped r cy g l =
                  if allowCondInvar && depth > 0 && r > 0 then markUnrel (ret VInvar r cy g l)
                  else ret VUnmeas r cy g l
                renameTouch = not (inferred m.rename) && mayReferTo (_ == target) m.rename
                tagMapped kvVar res = if kvVar /= VIndep || renameTouch then markUnrel res else res
            in if m.name == target then ret VIndep rem1 false global0 local0
            else if m.optional == "-?" then fallbackMapped rem1 false global0 local0
            else if not (inferred m.rename) then
              if (m.optional == "?" || m.optional == "+?") && not (mayReferTo (_ == target) m.rename) then
                let kv = go rem1 global0 local0 m.keys
                in if (kv.var /= VCov && kv.var /= VIndep) || kv.rem <= 0 then fallbackMapped kv.rem kv.cycled kv.global kv.local
                   else
                     let rk = goTarget m.name kv.rem kv.global kv.local m.rename
                         cy1 = kv.cycled || rk.cycled
                     in if (rk.var /= VCov && rk.var /= VIndep) || rk.rem <= 0 then fallbackMapped rk.rem cy1 rk.global rk.local
                        else
                          let vk = goTarget m.name rk.rem rk.global rk.local m.value
                              cy2 = cy1 || vk.cycled
                          in if (vk.var /= VCov && vk.var /= VIndep) || vk.rem <= 0 then fallbackMapped vk.rem cy2 vk.global vk.local
                             else if not (mayReferTo (_ == target) m.value) then
                               tagMapped kv.var (withUnrel kv.unreliable (ret kv.var vk.rem cy2 vk.global vk.local))
                             else
                               let vt = go vk.rem vk.global vk.local m.value
                                   cy3 = cy2 || vt.cycled
                               in if (vt.var /= VCov && vt.var /= VIndep) || vt.rem <= 0 then fallbackMapped vt.rem cy3 vt.global vt.local
                                  else tagMapped kv.var (withUnrel (kv.unreliable || vt.unreliable) (ret (combineVariance kv.var vt.var) vt.rem cy3 vt.global vt.local))
              else if mayReferTo (_ == target) m.rename || (mayReferTo (_ == m.name) m.rename && mayReferTo (_ == target) m.keys) then
                fallbackMapped rem1 false global0 local0
              else
                let kv = go rem1 global0 local0 m.keys
                    c1 = flipVariance kv.var
                in if c1 == VUnmeas || kv.rem <= 0 then fallbackMapped kv.rem kv.cycled kv.global kv.local
                   else
                     let vv = go kv.rem kv.global kv.local m.value
                         comb = combineVariance c1 vv.var
                         cy = kv.cycled || vv.cycled
                     in if comb == VUnmeas || vv.rem <= 0 then fallbackMapped vv.rem cy vv.global vv.local
                        else tagMapped kv.var (withUnrel (kv.unreliable || vv.unreliable) (ret comb vv.rem cy vv.global vv.local))
            else
              let kv = go rem1 global0 local0 m.keys
                  c1 = flipVariance kv.var
              in if c1 == VUnmeas || kv.rem <= 0 then fallbackMapped kv.rem kv.cycled kv.global kv.local
                 else
                   let vv = go kv.rem kv.global kv.local m.value
                       comb = combineVariance c1 vv.var
                       cy = kv.cycled || vv.cycled
                   in if comb == VUnmeas || vv.rem <= 0 then fallbackMapped vv.rem cy vv.global vv.local
                      else tagMapped kv.var (withUnrel (kv.unreliable || vv.unreliable) (ret comb vv.rem cy vv.global vv.local))
          TIndexed _ _ _ | Just fty <- projectThisField ty ->
            go rem1 global0 local0 fty
          TIndexed _ (TMapped m) (TKeyOf m2)
            | not (inferred m.rename) && sameType (TMapped m) m2 ->
              markUnrel (ret VCov rem1 false global0 local0)
          TIndexed _ (TNamed _ other args) (TLiteral raw TString)
            | not (Set.member other seen)
            , Just (AliasBody qs (TObject fs) _ _ _) <- lookupDef other defs
            , A.length qs == A.length args
            , Just field <- fieldNamed (unquote raw) fs ->
                let seen' = Set.insert other seen
                    nArgs = A.length args
                    loopArgs i acc u r cyc g l
                      | acc == VUnmeas || r <= 0 = ret VUnmeas 0 cyc g l
                      | i >= nArgs = withUnrel u (ret acc r cyc g l)
                      | otherwise = case A.index qs i, A.index args i of
                          Just q, Just arg ->
                            if not (mayTouchTarget arg.ty) then loopArgs (i + 1) acc u r cyc g l
                            else
                              let av = go r g l arg.ty
                                  cyc1 = cyc || av.cycled
                              in if av.var == VIndep then loopArgs (i + 1) acc (u || av.unreliable) av.rem cyc1 av.global av.local
                                 else if av.var == VUnmeas || av.rem <= 0 then ret VUnmeas 0 cyc1 av.global av.local
                                 else
                                   let fieldBody = if methodTarget field.kind == Method then TObject [field] else field.ty
                                       ov = measureVarianceBudget rootRes defs allowCondInvar false seen' other (depth + 1) av.rem av.global av.local q.name fieldBody
                                       isNakedArg = case arg.ty of
                                         TNamed _ an [] -> an == target
                                         _ -> false
                                       composed =
                                         if ov.var == VAnyCov then
                                           if isNakedArg then VAnyCov
                                           else if allowCondInvar && depth > 0 then VInvar
                                           else VUnmeas
                                         else composeVariance ov.var av.var
                                       comb = combineVariance acc composed
                                       u2 = u || av.unreliable || ov.unreliable || composed == VAnyCov
                                       cyc2 = cyc1 || ov.cycled
                                   in if comb == VUnmeas || ov.rem <= 0 then ret VUnmeas ov.rem cyc2 ov.global ov.local
                                      else loopArgs (i + 1) comb u2 ov.rem cyc2 ov.global ov.local
                          _, _ -> ret VUnmeas 0 cyc g l
                in loopArgs 0 VIndep false rem1 false (addDep other global0) local0
          TKeyOf (TObject fs) ->
            foldVars (\r g l f -> case f.kind of
              IndexKey _ k ->
                let kv = go r g l k
                in withUnrel (kv.var /= VIndep) (kv { var = flipVariance kv.var })
              _ -> ret VIndep r false g l) VIndep false rem1 false global0 local0 fs
          TKeyOf t | keyOfIndependent 0 seen target t ->
            ret VIndep rem1 false global0 local0
          TKeyOf t ->
            let kv = go rem1 global0 local0 t
            in withUnrel (kv.var /= VIndep) (kv { var = flipVariance kv.var })
          TIndexed _ (TObject fs) (TLiteral raw TString)
            | Just field <- fieldNamed (unquote raw) fs ->
                go rem1 global0 local0 field.ty
          TIndexed _ base key ->
            let bv = go rem1 global0 local0 base
            in if bv.var == VUnmeas || bv.rem <= 0 then fallbackCond bv.rem bv.cycled bv.global bv.local
               else
                 let kv = go bv.rem bv.global bv.local key
                     comb = combineVariance bv.var kv.var
                     cy = bv.cycled || kv.cycled
                 in if comb == VUnmeas || kv.rem <= 0 then fallbackCond kv.rem cy kv.global kv.local
                    else withUnrel (bv.unreliable || kv.unreliable) (ret comb kv.rem cy kv.global kv.local)
          TPredicate _ _ _ _ predTy -> go rem1 global0 local0 predTy
          TConditional _ _ _ yes no
            | not (mayTouchTarget yes) && not (mayTouchTarget no) && sameType yes no ->
              ret VIndep rem1 false global0 local0
          TConditional binder rawProbe rawTest yes no
            | (let probe = fromMaybe rawProbe (projectThisField rawProbe)
                   test = fromMaybe rawTest (projectThisField rawTest)
                   testIndep = not (mayTouchTarget test) || case test of
                     TKeyOf u -> keyOfIndependent 0 seen target u
                     _ -> false
               in not (mayTouchTarget probe) && testIndep) ->
                if binder == target then ret VIndep rem1 false global0 local0
                else
                  let yv = if A.any (\p -> p.name == target) (inferences rawTest) then ret VIndep rem1 false global0 local0 else go rem1 global0 local0 yes
                  in if yv.var == VUnmeas || yv.rem <= 0 then fallbackCond yv.rem yv.cycled yv.global yv.local
                     else
                       let nv = go yv.rem yv.global yv.local no
                           comb = combineVariance yv.var nv.var
                           cy = yv.cycled || nv.cycled
                       in if comb == VUnmeas || nv.rem <= 0 then fallbackCond nv.rem cy nv.global nv.local
                          else withUnrel (yv.unreliable || nv.unreliable) (ret comb nv.rem cy nv.global nv.local)
          TConditional binder probe test yes no
            | not (mayReferTo (_ == target) test), A.null (inferences test)
            , (let kept = if binder == "" then probe else TNamed (-1) binder []
               in (sameType yes TNever && sameType no kept)
                  || (binder /= "" && sameType no TNever && sameType yes kept)) ->
                go rem1 global0 local0 probe
          -- A distributive tautology `T extends any ? F<T> : never` preserves
          -- the variance of `F` composed with the variance of the probe.
          TConditional binder probe test yes no
            | (isAny test || sameType test TUnknown), sameType no TNever ->
                let pv = go rem1 global0 local0 probe
                in if pv.var == VUnmeas || pv.rem <= 0 then fallbackCond pv.rem pv.cycled pv.global pv.local
                   else if binder == "" then
                     go pv.rem pv.global pv.local yes
                   else if binder == target then
                     let bv = goTarget binder pv.rem pv.global pv.local yes
                         c1 = composeVariance bv.var pv.var
                         cy1 = pv.cycled || bv.cycled
                     in if c1 == VUnmeas || bv.rem <= 0 then fallbackCond bv.rem cy1 bv.global bv.local
                        else ret c1 bv.rem cy1 bv.global bv.local
                   else
                     let bv = goTarget binder pv.rem pv.global pv.local yes
                         c1 = composeVariance bv.var pv.var
                         cy1 = pv.cycled || bv.cycled
                     in if c1 == VUnmeas || bv.rem <= 0 then fallbackCond bv.rem cy1 bv.global bv.local
                        else if not (mayReferTo (_ == target) yes) then ret c1 bv.rem cy1 bv.global bv.local
                        else
                          let ov = go bv.rem bv.global bv.local yes
                              comb = combineVariance c1 ov.var
                              cy2 = cy1 || ov.cycled
                          in if comb == VUnmeas || ov.rem <= 0 then fallbackCond ov.rem cy2 ov.global ov.local
                             else ret comb ov.rem cy2 ov.global ov.local
          -- Guarded indexed projection `T extends { k: V } ? T["k"] : No`:
          -- when TS7 probes variance with unconstrained marker type parameters
          -- `Sub extends Super`, the narrowed probe `Sub & test` and `Super & test`
          -- both project the same property type from `test`, so both directions
          -- (`Sub <: Super` and `Super <: Sub`) succeed while unrelated `Other`
          -- fails, making the true branch bivariant in `T` (matching TS7).
          TConditional binder (TNamed _ pn []) test yes no
            | pn == target, not (mayReferTo (_ == target) test), A.null (inferences test)
            , Just yes' <-
                let isTargetName nm = nm == target || (binder /= "" && nm == binder)
                    extractChain = case _ of
                      TIndexed _ inner (TLiteral raw TString) -> case extractChain inner of
                        Just ks -> Just (A.snoc ks (unquote raw))
                        Nothing -> Nothing
                      TNamed _ nm [] | isTargetName nm -> Just []
                      _ -> Nothing
                    lookupKey d t0 k
                      | d >= 8 = Nothing
                      | otherwise = case t0 of
                          TObject fs -> map (\f -> optional f.optional f.ty) (fieldNamed k fs)
                          TIntersection ps -> A.findMap (\p -> lookupKey (d + 1) p k) ps
                          TNamed _ n args
                            | Just (AliasBody ps body _ _ _) <- lookupDef n defs
                            , A.length args <= A.length ps && A.length args >= minimumArity ps ->
                                let env = instantiate ps (map _.ty args)
                                in lookupKey (d + 1) (if Map.isEmpty env then body else substitute env body) k
                          _ -> Nothing
                    resolveChain ks = A.foldM (\cur k -> lookupKey 0 cur k) test ks
                    rewrite d t
                      | d >= 8 = { ty: t, hit: false }
                      | otherwise = case t of
                          TIndexed _ _ (TLiteral _ TString) -> case extractChain t of
                            Just ks | not (A.null ks), Just projTy <- resolveChain ks -> { ty: projTy, hit: true }
                            _ -> { ty: t, hit: false }
                          TUnion ts ->
                            let rs = map (rewrite (d + 1)) ts
                            in if A.any _.hit rs then { ty: TUnion (map _.ty rs), hit: true } else { ty: t, hit: false }
                          TIntersection ts ->
                            let rs = map (rewrite (d + 1)) ts
                            in if A.any _.hit rs then { ty: TIntersection (map _.ty rs), hit: true } else { ty: t, hit: false }
                          TArray item ->
                            let r = rewrite (d + 1) item
                            in if r.hit then { ty: TArray r.ty, hit: true } else { ty: t, hit: false }
                          TReadonlyArray item ->
                            let r = rewrite (d + 1) item
                            in if r.hit then { ty: TReadonlyArray r.ty, hit: true } else { ty: t, hit: false }
                          TTuple m ts ->
                            let rs = map (rewrite (d + 1)) ts
                            in if A.any _.hit rs then { ty: TTuple m (map _.ty rs), hit: true } else { ty: t, hit: false }
                          TSlot at lbl opt sp inner ->
                            let r = rewrite (d + 1) inner
                            in if r.hit then { ty: TSlot at lbl opt sp r.ty, hit: true } else { ty: t, hit: false }
                          _ -> { ty: t, hit: false }
                    rew = rewrite 0 yes
                in if rew.hit && not (mayTouchTarget rew.ty) && not (binder /= "" && mayReferTo (_ == binder) rew.ty)
                   then Just rew.ty
                   else Nothing ->
                let _ = yes'
                    nv =
                      if binder == "" || binder == target then go rem1 global0 local0 no
                      else
                        let bv = goTarget binder rem1 global0 local0 no
                        in if bv.var == VUnmeas || bv.rem <= 0 then ret VUnmeas bv.rem bv.cycled bv.global bv.local
                           else if not (mayReferTo (_ == target) no) then bv
                           else
                             let ov = go bv.rem bv.global bv.local no
                             in ret (combineVariance bv.var ov.var) ov.rem (bv.cycled || ov.cycled) ov.global ov.local
                in if nv.var == VUnmeas || nv.rem <= 0 then fallbackCond nv.rem nv.cycled nv.global nv.local
                   else withUnrel nv.unreliable (ret (combineVariance VBivar nv.var) nv.rem nv.cycled nv.global nv.local)
          -- A covariant guard chain ending in a top type (`unknown`/`any`)
          -- such as `T extends object ? { [K in keyof T]?: F<T[K]> } : unknown`
          -- is covariant whenever every guarded branch is covariant and either
          -- directly falls back to top or yields an optional/index-only shape.
          TConditional binder probe test yes no
            | not (mayReferTo (_ == target) test), A.null (inferences test)
            , topGuardChain true ty ->
                let pv = go rem1 global0 local0 probe
                in if pv.var /= VCov || pv.rem <= 0 then fallbackCond pv.rem pv.cycled pv.global pv.local
                   else
                     let armVar r g l arm =
                           if binder == "" || binder == target then go r g l arm
                           else
                             let bv = goTarget binder r g l arm
                             in if bv.var == VUnmeas || bv.rem <= 0 then ret VUnmeas bv.rem bv.cycled bv.global bv.local
                                else if not (mayReferTo (_ == target) arm) then bv
                                else
                                  let ov = go bv.rem bv.global bv.local arm
                                  in ret (combineVariance bv.var ov.var) ov.rem (bv.cycled || ov.cycled) ov.global ov.local
                         yv = armVar pv.rem pv.global pv.local yes
                         cy1 = pv.cycled || yv.cycled
                     in if (yv.var /= VCov && yv.var /= VIndep) || yv.rem <= 0 then fallbackCond yv.rem cy1 yv.global yv.local
                        else
                          let nv = armVar yv.rem yv.global yv.local no
                              cy2 = cy1 || nv.cycled
                          in if (nv.var /= VCov && nv.var /= VIndep) || nv.rem <= 0 then fallbackCond nv.rem cy2 nv.global nv.local
                             else ret (combineVariance VCov (combineVariance yv.var nv.var)) nv.rem cy2 nv.global nv.local
          -- A conditional chain `T[P] extends Closed ? Cov1 : Cov2` where
          -- `test` is a concrete closed primitive/array/union type (no type
          -- parameters) with no `infer`, `probe` is covariant, and both
          -- branches are covariant/independent, is unreliably covariant
          -- (matching TS7 variance probing without weakening `T extends U ? T : U`).
          TConditional binder probe test yes no
            | not (mayReferTo (_ == target) test), A.null (inferences test)
            , (let closedTest = case _ of
                     TBoolean -> true
                     TString -> true
                     TNumber -> true
                     TBigInt -> true
                     TSymbol -> true
                     TNull -> true
                     TUndefined -> true
                     TVoid -> true
                     TNonPrimitive -> true
                     TLiteral _ _ -> true
                     TArray el -> closedTest el
                     TReadonlyArray el -> closedTest el
                     TUnion xs -> not (A.null xs) && A.all closedTest xs
                     _ -> false
               in closedTest test) ->
                let pv = go rem1 global0 local0 probe
                in if pv.var /= VCov || pv.rem <= 0 then fallbackCond pv.rem pv.cycled pv.global pv.local
                   else
                     let armVar r g l arm =
                           if binder == "" || binder == target then go r g l arm
                           else
                             let bv = goTarget binder r g l arm
                             in if bv.var == VUnmeas || bv.rem <= 0 then ret VUnmeas bv.rem bv.cycled bv.global bv.local
                                else if not (mayReferTo (_ == target) arm) then bv
                                else
                                  let ov = go bv.rem bv.global bv.local arm
                                  in ret (combineVariance bv.var ov.var) ov.rem (bv.cycled || ov.cycled) ov.global ov.local
                         yv = armVar pv.rem pv.global pv.local yes
                         cy1 = pv.cycled || yv.cycled
                     in if (yv.var /= VCov && yv.var /= VIndep) || yv.rem <= 0 then fallbackCond yv.rem cy1 yv.global yv.local
                        else
                          let nv = armVar yv.rem yv.global yv.local no
                              cy2 = cy1 || nv.cycled
                          in if (nv.var /= VCov && nv.var /= VIndep) || nv.rem <= 0 then fallbackCond nv.rem cy2 nv.global nv.local
                             else withUnrel true (ret (combineVariance VCov (combineVariance yv.var nv.var)) nv.rem cy2 nv.global nv.local)
          -- A narrowing filter `T extends U ? Y(T) : never` (such as
          -- `CastToStringTuple<T>`, `AssertArray<T>`, or `OuterTypeOfFunction<T>`)
          -- preserves the variance of `yes` (covariant or contravariant) when
          -- `probe` is covariant, matching TS7's variance probing.
          TConditional binder probe test yes no
            | sameType no TNever, not (mayReferTo (_ == target) test), A.null (inferences test) ->
                let pv = go rem1 global0 local0 probe
                in if pv.var /= VCov || pv.rem <= 0 then fallbackCond pv.rem pv.cycled pv.global pv.local
                   else
                     let yv =
                           if binder == "" || binder == target then go pv.rem pv.global pv.local yes
                           else
                             let bv = goTarget binder pv.rem pv.global pv.local yes
                             in if bv.var == VUnmeas || bv.rem <= 0 then ret VUnmeas bv.rem bv.cycled bv.global bv.local
                                else if not (mayReferTo (_ == target) yes) then bv
                                else
                                  let ov = go bv.rem bv.global bv.local yes
                                  in ret (combineVariance bv.var ov.var) ov.rem (bv.cycled || ov.cycled) ov.global ov.local
                         cy1 = pv.cycled || yv.cycled
                     in if yv.var == VUnmeas || yv.rem <= 0 then fallbackCond yv.rem cy1 yv.global yv.local
                        else ret (if yv.var == VIndep then VCov else yv.var) yv.rem cy1 yv.global yv.local
          TConditional binder probe test yes no
            | sameType no TNever || isTopType no
            , not (mayReferTo (_ == target) test)
            , [inf] <- A.filter (\p -> p.name /= target && mayReferTo (_ == p.name) yes) (inferences test)
            , binder == "" || binder == target || not (mayReferTo (_ == binder) yes) ->
                let ci = covariantInferCap rem1 global0 local0 inf.name test
                in if ci.ok && ci.rem > 0 then
                     let pv = go ci.rem ci.global ci.local probe
                         cy1 = ci.cycled || pv.cycled
                     in if pv.var == VUnmeas || pv.rem <= 0 then fallbackCond pv.rem cy1 pv.global pv.local
                        else
                          let yv = goTarget inf.name pv.rem pv.global pv.local yes
                              cy2 = cy1 || yv.cycled
                              c1 = if yv.var == VBivar && allowCondInvar && depth > 0 then VBivar else composeVariance yv.var pv.var
                              topOk = sameType no TNever || c1 == VCov || c1 == VIndep
                          in if not topOk || c1 == VUnmeas || yv.rem <= 0 then fallbackCond yv.rem cy2 yv.global yv.local
                             else if not (mayReferTo (_ == target) yes) then
                               ret c1 yv.rem cy2 yv.global yv.local
                             else
                               let ov = go yv.rem yv.global yv.local yes
                                   comb = combineVariance c1 ov.var
                                   cy3 = cy2 || ov.cycled
                               in if comb == VUnmeas || ov.rem <= 0 then fallbackCond ov.rem cy3 ov.global ov.local
                                  else ret comb ov.rem cy3 ov.global ov.local
                   else fallbackCond ci.rem ci.cycled ci.global ci.local
          -- TS7's conditional variance measurement combines the variance of
          -- its true and false branches when at least one branch uses the
          -- target parameter in a measurable direction (e.g.
          -- `Rest extends ZodTypeAny ? [...T, ...Rest["_output"][]] : T`).
          -- Inside a class/interface member (`allowCondInvar && depth > 0`),
          -- deferred conditionals with `infer` binders also compare branches
          -- with the inferred binder held fixed on both sides (matching TS7).
          TConditional binder probe test yes no
            | not (mayReferTo (_ == target) test)
            , A.null (inferences test) || (allowCondInvar && depth > 0) ->
                let isDistNaked = case probe of
                      TNamed _ pn [] -> pn == target
                      _ -> false
                    armVar r g l arm =
                      if not isDistNaked || binder == "" || binder == target then go r g l arm
                      else
                        let bv = goTarget binder r g l arm
                        in if bv.var == VUnmeas || bv.rem <= 0 then ret VUnmeas bv.rem bv.cycled bv.global bv.local
                           else if not (mayReferTo (_ == target) arm) then bv
                           else
                             let ov = go bv.rem bv.global bv.local arm
                             in ret (combineVariance bv.var ov.var) ov.rem (bv.cycled || ov.cycled) ov.global ov.local
                    yv = if A.any (\p -> p.name == target) (inferences test) then ret VIndep rem1 false global0 local0
                         else armVar rem1 global0 local0 yes
                in if yv.var == VUnmeas || yv.rem <= 0 then fallbackCond yv.rem yv.cycled yv.global yv.local
                   else
                     let nv = armVar yv.rem yv.global yv.local no
                         combined = combineVariance yv.var nv.var
                         cy = yv.cycled || nv.cycled
                     in if nv.rem <= 0 || combined == VUnmeas then
                          fallbackCond nv.rem cy nv.global nv.local
                        else if combined == VIndep then
                          -- A self-recursive conditional (e.g. `UnionToTuple<T>`) whose arms
                          -- terminate or recurse back into `seen` without introducing a
                          -- directional use of `target` is bivariant in `probe` (matching TS7).
                          if Set.member owner seen && (mentionsName owner yes || mentionsName owner no) then
                            let pv = go nv.rem nv.global nv.local probe
                                cy2 = cy || pv.cycled
                            in if pv.var == VUnmeas || pv.rem <= 0 then fallbackCond pv.rem cy2 pv.global pv.local
                               else ret VBivar pv.rem cy2 pv.global pv.local
                          else if allowCondInvar && depth > 0 then withUnrel (yv.unreliable || nv.unreliable) (ret VBivar nv.rem cy nv.global nv.local)
                          else if isDistNaked then ret VAnyCov nv.rem cy nv.global nv.local
                          else ret VUnmeas 0 cy nv.global nv.local
                        else withUnrel (yv.unreliable || nv.unreliable) (ret combined nv.rem cy nv.global nv.local)
          -- Inside an object/class/interface member, a conditional whose
          -- check or extends clause depends on `target` fails both directional
          -- variance probes in TS7 and is measured as invariant rather than
          -- unmeasurable. Top-level conditional type aliases remain unmeasurable.
          TConditional _ _ _ _ _ | allowCondInvar && depth > 0 && mayReferTo (_ == target) ty ->
            ret VInvar rem1 false global0 local0
          _ -> if mayReferTo (_ == target) ty then ret VUnmeas rem1 false global0 local0 else ret VIndep rem1 false global0 local0
  where
  ret v r c g l = { var: v, unreliable: v == VUnmeas || v == VAnyCov, rem: r, cycled: c, global: g, local: l }
  markUnrel res = res { unreliable = true }
  withUnrel u res = if u then res { unreliable = true } else res
  fallbackCond r cy g l =
    if allowCondInvar && depth > 0 && r > 0 then markUnrel (ret VInvar r cy g l)
    else ret VUnmeas 0 cy g l
  addDep k g = g { deps = Set.insert k g.deps }
  hasThisMention t = target /= "this" && mentionsThis t
  ownerMethod nm = case lookupDef owner defs of
    Just (AliasBody _ ownerBody _ _ _) -> findIn ownerBody
    _ -> Nothing
    where
    findIn = case _ of
      TObject fs -> case fieldNamed nm fs of
        Just f -> case f.ty of
          TFunction ns _ retTy -> Just { ns, retTy }
          _ -> Nothing
        _ -> Nothing
      TIntersection parts -> A.findMap findIn parts
      _ -> Nothing
  ownerField nm = case lookupDef owner defs of
    Just (AliasBody _ ownerBody _ _ _) -> findIn ownerBody
    _ -> Nothing
    where
    findIn = case _ of
      TObject fs -> case fieldNamed nm fs of
        Just f | not (mayReferTo (_ == "this") f.ty) -> Just f.ty
        _ -> Nothing
      TIntersection parts -> A.findMap findIn parts
      _ -> Nothing
  projectThisField = case _ of
    TIndexed _ (TNamed _ "this" []) (TLiteral raw TString) | target /= "this" ->
      ownerField (unquote raw)
    TIndexed _ inner (TLiteral raw TString) | target /= "this" ->
      case projectThisField inner of
        Just (TObject fs) -> map _.ty (fieldNamed (unquote raw) fs)
        Just innerTy -> Just (TIndexed (-1) innerTy (TLiteral raw TString))
        Nothing -> Nothing
    _ -> Nothing
  indexesParam pName = goIdx 0
    where
    goIdx d _ | d >= 6 = false
    goIdx d t = case t of
      TIndexed _ (TNamed _ n []) (TLiteral _ TString) -> n == pName
      TIndexed _ o k -> goIdx (d + 1) o || goIdx (d + 1) k
      TNamed _ _ as -> A.any (goIdx (d + 1) <<< _.ty) as
      TIntersection xs -> A.any (goIdx (d + 1)) xs
      TUnion xs -> A.any (goIdx (d + 1)) xs
      TConditional _ p te y n -> goIdx (d + 1) p || goIdx (d + 1) te || goIdx (d + 1) y || goIdx (d + 1) n
      TMapped m -> goIdx (d + 1) m.keys || goIdx (d + 1) m.value || (not (inferred m.rename) && goIdx (d + 1) m.rename)
      TArray x -> goIdx (d + 1) x
      TReadonlyArray x -> goIdx (d + 1) x
      TTuple _ xs -> A.any (goIdx (d + 1) <<< slotType) xs
      TObject fs -> A.any (goIdx (d + 1) <<< _.ty) fs
      TFunction _ ps r -> goIdx (d + 1) r || A.any (goIdx (d + 1) <<< _.ty) ps
      _ -> false
  keyOfIndependent kDepth kSeen kTarget kTy
    | kDepth >= 8 = false
    | not (mayReferTo (_ == kTarget) kTy) = true
    | otherwise = case kTy of
        TObject fs -> A.all (\f -> case f.kind of
          IndexKey _ k -> not (mayReferTo (_ == kTarget) k)
          ComputedKey _ q -> not (mayReferTo (_ == kTarget) q)
          ComputedMethod q -> not (mayReferTo (_ == kTarget) q)
          _ -> true) fs
        TIntersection ts ->
          let hasUnion d u
                | d >= 4 = true
                | otherwise = case u of
                    TUnion _ -> true
                    TIntersection xs -> A.any (hasUnion (d + 1)) xs
                    TNamed _ n _ -> case lookupDef n defs of
                      Just (AliasBody _ b _ _ _) -> hasUnion (d + 1) b
                      _ -> false
                    _ -> false
          in not (A.any (hasUnion 0) ts) && A.all (keyOfIndependent (kDepth + 1) kSeen kTarget) ts
        TUnion ts -> A.all (keyOfIndependent (kDepth + 1) kSeen kTarget) ts
        TMapped m ->
          not (mayReferTo (_ == kTarget) m.keys)
            && (inferred m.rename || not (mayReferTo (_ == kTarget) m.rename))
        TConditional _ p te y n ->
          not (mayReferTo (_ == kTarget) p)
            && not (mayReferTo (_ == kTarget) te)
            && keyOfIndependent (kDepth + 1) kSeen kTarget y
            && keyOfIndependent (kDepth + 1) kSeen kTarget n
        TNamed _ other args ->
          if Set.member other kSeen then true
          else case lookupDef other defs of
            Just (AliasBody qs otherBody _ _ _)
              | A.length args <= A.length qs && A.length args >= minimumArity qs ->
                let inst = if A.length args == A.length qs then Nothing else Just (instantiate qs (map _.ty args))
                    argAt i q = case A.index args i of
                      Just a -> Just a.ty
                      Nothing -> inst >>= Map.lookup q.name
                    kSeen' = Set.insert other kSeen
                in A.all identity (A.mapWithIndex (\i q -> case argAt i q of
                  Just aTy | mayReferTo (_ == kTarget) aTy -> keyOfIndependent (kDepth + 1) kSeen' q.name otherBody
                  _ -> true) qs)
            Nothing | (other == "Omit" || other == "Pick") && A.length args == 2 ->
              case A.index args 0, A.index args 1 of
                Just t0, Just k0 ->
                  not (mayReferTo (_ == kTarget) k0.ty) && keyOfIndependent (kDepth + 1) kSeen kTarget t0.ty
                _, _ -> false
            Nothing | (other == "Partial" || other == "Required" || other == "Readonly") && A.length args == 1 ->
              case A.index args 0 of
                Just t0 -> keyOfIndependent (kDepth + 1) kSeen kTarget t0.ty
                Nothing -> false
            _ -> false
        _ -> false
  mentionsName nm = goM 0
    where
    goM d _ | d >= 4 = false
    goM d t = case t of
      TNamed _ n args -> n == nm || A.any (goM (d + 1) <<< _.ty) args
      TUnion xs -> A.any (goM (d + 1)) xs
      TIntersection xs -> A.any (goM (d + 1)) xs
      TConditional _ p te y no -> goM (d + 1) p || goM (d + 1) te || goM (d + 1) y || goM (d + 1) no
      _ -> false
  isTopType t = isAny t || sameType t TUnknown
  isOptionalOrIndexShape = case _ of
    TMapped m -> mappedOptional m.optional false
    TObject fs -> A.all (\f -> case f.kind of
      IndexKey _ _ -> true
      _ -> f.optional) fs
    _ -> false
  topGuardChain allowAnyYes = case _ of
    TConditional _ _ _ yes no
      | isTopType no -> allowAnyYes || isOptionalOrIndexShape yes
      | isOptionalOrIndexShape yes -> topGuardChain false no
    _ -> false
  covariantInferCap r0 g0 l0 cap = goC 0 r0 false g0 l0
    where
    noC r cyc g l = { ok: false, rem: r, cycled: cyc, global: g, local: l }
    goC d r cyc g l t
      | d >= 8 || r <= 0 = noC r cyc g l
      | otherwise = case t of
          TInference _ n _ -> { ok: n == cap, rem: r - 1, cycled: cyc, global: g, local: l }
          TArray inner -> goC (d + 1) (r - 1) cyc g l inner
          TReadonlyArray inner -> goC (d + 1) (r - 1) cyc g l inner
          TTuple _ xs -> anyC (d + 1) (r - 1) cyc g l (map slotType xs)
          TSlot _ _ _ _ inner -> goC (d + 1) (r - 1) cyc g l inner
          TObject fs -> anyC (d + 1) (r - 1) cyc g l (A.mapMaybe (\f -> case f.kind of
            NamedKey -> Just f.ty
            ReadonlyKey -> Just f.ty
            IndexKey _ _ -> Just f.ty
            _ -> Nothing) fs)
          TMapped m -> goC (d + 1) (r - 1) cyc g l m.value
          TUnion xs -> anyC (d + 1) (r - 1) cyc g l xs
          TIntersection xs -> anyC (d + 1) (r - 1) cyc g l xs
          TNamed _ other args
            | not (Set.member other seen)
            , Just (AliasBody qs otherBody _ _ _) <- lookupDef other defs
            , A.length args <= A.length qs && A.length args >= minimumArity qs ->
                let seen' = Set.insert other seen
                    g1 = addDep other g
                    checkArgs i found rc cycc gc lc
                      | rc <= 0 = noC rc cycc gc lc
                      | i >= A.length args = { ok: found, rem: rc, cycled: cycc, global: gc, local: lc }
                      | otherwise = case A.index qs i, A.index args i of
                          Just q, Just arg ->
                            if not (A.any (\p -> p.name == cap) (inferences arg.ty)) then checkArgs (i + 1) found rc cycc gc lc
                            else
                              let inner = goC (d + 1) rc cycc gc lc arg.ty
                              in if not inner.ok || inner.rem <= 0 then noC inner.rem inner.cycled inner.global inner.local
                                 else
                                   let key = other <> "\x00" <> q.name
                                       ov = case Map.lookup key inner.global.cache of
                                         Just cv -> withUnrel cv.unreliable (ret cv.var (inner.rem - 1) false inner.global inner.local)
                                         Nothing -> case Map.lookup key inner.local of
                                           Just cv -> withUnrel cv.unreliable (ret cv.var (inner.rem - 1) true inner.global inner.local)
                                           Nothing ->
                                             let res = measureVarianceBudget rootRes defs allowCondInvar false seen' other (depth + 1) inner.rem inner.global inner.local q.name otherBody
                                                 cv = { var: res.var, unreliable: res.unreliable }
                                                 g' = if (res.var == VUnmeas || not res.cycled) && res.rem > 0
                                                      then res.global { cache = Map.insert key cv res.global.cache }
                                                      else res.global
                                                 l' = if res.cycled && res.var /= VUnmeas && res.rem > 0
                                                      then Map.insert key cv res.local
                                                      else res.local
                                             in withUnrel res.unreliable (ret res.var res.rem res.cycled g' l')
                                       cy' = inner.cycled || ov.cycled
                                   in if (ov.var == VCov || ov.var == VInvar) && ov.rem > 0 then
                                        checkArgs (i + 1) true ov.rem cy' ov.global ov.local
                                      else noC ov.rem cy' ov.global ov.local
                          _, _ -> noC rc cycc gc lc
                in checkArgs 0 false (r - 1) cyc g1 l
          _ -> noC r cyc g l
    anyC d r cyc g l xs = loopA 0 r cyc g l
      where
      loopA i rc cycc gc lc
        | rc <= 0 || i >= A.length xs = noC rc cycc gc lc
        | otherwise = case A.index xs i of
            Nothing -> noC rc cycc gc lc
            Just x ->
              let res = goC d rc cycc gc lc x
              in if res.ok then res else loopA (i + 1) res.rem res.cycled res.global res.local
data RelationMode = Direct | DirectCustom | Project Int (Array String) (String -> Resolver) (Maybe ScopedEval) Resolver | Comparable | Subtype

rootResolver :: RelationMode -> Resolver -> Resolver
rootResolver (Project _ _ _ _ rootRes) _ = rootRes
rootResolver _ resolve = resolve

comparing :: RelationMode -> Boolean
comparing Comparable = true
comparing _ = false

subtyping :: RelationMode -> Boolean
subtyping Subtype = true
subtyping _ = false

isNominalObject :: Definitions -> Type -> Boolean
isNominalObject defs = go 0
  where
  isClassField f = case f.kind of
    ClassProperty _ _ _ -> true
    ClassKey -> true
    ClassConstructor _ -> true
    AbstractClass _ _ -> true
    _ -> false
  go d _ | d >= 8 = false
  go d t = case t of
    TNamed _ name _ -> case lookupDef name defs of
      Just (AliasBody _ _ _ _ true) -> true
      Just (AliasBody _ (TObject fs) _ _ false) -> A.any isClassField fs
      Just (AliasBody _ body _ _ false) -> go (d + 1) body
      Nothing -> Library.owner name
      _ -> false
    TObject fs -> A.any isClassField fs
    TIntersection parts -> A.any (go (d + 1)) parts
    _ -> false

type Comparison = RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> Boolean

-- Follow non-cyclic transparent forwarding aliases targeting a generic named
-- declaration (e.g. `type ZodTypeAny = ZodType<any, any, any>` or cyclic module
-- self-references `#m#Hono<E, S, B> -> Hono<E, S, B>`).
unfoldForward :: Definitions -> Array String -> Type -> Maybe Type
unfoldForward defs seen = case _ of
  TNamed _ name args
    | A.length seen < 8, not (A.elem name seen)
    , Just (AliasBody ps target@(TNamed tAt tName tArgs) _ level isIface) <- lookupDef name defs
    , not isIface || level < 0
    , tAt /= -2, tName /= name, not (A.elem tName seen)
    , A.length args >= minimumArity ps
    , not (A.any (\p -> p.modifier /= "" || p.name == tName) ps)
    , not (isParam tName) ->
        let next = if A.null ps then target else substitute (instantiate ps (map _.ty args)) target
        in if not (A.null tArgs) then
             case lookupDef tName defs of
               Just (AliasBody _ tBody _ _ tIface) | tIface || isObjOrInter tBody || level < 0 ->
                 Just (fromMaybe next (unfoldForward defs (A.cons name seen) next))
               _ | level < 0 -> Just next
               _ -> unfoldForward defs (A.cons name seen) next
           else
             unfoldForward defs (A.cons name seen) next
  _ -> Nothing
  where
  isParam n = case lookupDef n defs of
    Just (Parameter _) -> true
    _ -> false
  isObjOrInter = case _ of
    TObject _ -> true
    TIntersection _ -> true
    _ -> false

-- Follow forwarding alias target names without instantiating or substituting
-- type arguments, matching `unfoldForward`'s exact conditions.
unfoldForwardName :: Definitions -> Array String -> String -> Int -> Maybe String
unfoldForwardName defs seen0 name0 nArgs0 = step 0 seen0 name0 nArgs0
  where
  isObjOrInter = case _ of
    TObject _ -> true
    TIntersection _ -> true
    _ -> false
  step d seen name nArgs
    | d >= 8 = Nothing
    | d > 0 && A.elem name seen = Nothing
    | Just (AliasBody ps (TNamed tAt tName tArgs) _ level isIface) <- lookupDef name defs
    , not isIface || level < 0
    , tAt /= -2, tName /= name
    , d == 0 || not (A.elem tName seen)
    , nArgs >= minimumArity ps
    , not (A.any (\p -> p.modifier /= "" || p.name == tName) ps) =
        case lookupDef tName defs of
          Just (Parameter _) -> Nothing
          mbTarget ->
            let nextSeen = if d == 0 then [name] else A.cons name seen
                nextArity = A.length tArgs
            in if not (A.null tArgs) then
                 case mbTarget of
                   Just (AliasBody _ tBody _ _ tIface) | tIface || isObjOrInter tBody || level < 0 ->
                     Just (fromMaybe tName (step (d + 1) nextSeen tName nextArity))
                   _ | level < 0 -> Just tName
                   _ -> step (d + 1) nextSeen tName nextArity
               else
                 step (d + 1) nextSeen tName nextArity
    | otherwise = Nothing

unfoldForwardStep :: Definitions -> Int -> Array String -> Type -> Type
unfoldForwardStep defs _ _ ty = fromMaybe ty (unfoldForward defs [] ty)

unfoldForwardCached :: Definitions -> Type -> Maybe Type
unfoldForwardCached defs ty = case ty of
  TNamed _ name args
    | Just (AliasBody ps (TNamed tAt tName _) _ level isIface) <- lookupDef name defs
    , not isIface || level < 0
    , tAt /= -2, tName /= name
    , A.length args >= minimumArity ps ->
        let res = reuseDefStep 4 defs 0 [] ty unfoldForwardStep
        in if sameTypeRef res ty then Nothing
           else case res of
             TNamed _ rn _ | rn == name -> Nothing
             _ -> Just res
  _ -> Nothing

-- Follow only transparent aliases with no type arguments. Generic
-- instantiations and distinct declarations retain the full comparison.
origin :: Definitions -> Int -> String -> String
origin defs depth name
  | depth >= 64 = name
  | otherwise = case lookupDef name defs of
      Just (AliasBody [] (TNamed at n []) _ _ _) | at /= -2 -> origin defs (depth + 1) n
      Just (AliasBody _ _ _ level _)
        | level < 0 && CU.take 1 name /= "#" && CU.take 1 name /= "@" && memberDef ("#global#" <> name) defs ->
          "#global#" <> name
      _ -> name

-- Imports of a concrete shape can differ in local name while forwarding
-- to the very same private declaration. Other arguments still require
-- structural comparison, including differently instantiated aliases.
sameReference :: Definitions -> Type -> Type -> Boolean
sameReference defs = sameRef 0
  where
  isForwardingName n = case lookupDef n defs of
    Just (AliasBody _ (TNamed tAt tName _) _ level isIface) ->
      (not isIface || level < 0) && tAt /= -2 && tName /= n
    _ -> false
  sameRef d _ _ | d >= 12 = false
  sameRef _ x y | sameTypeRef x y = true
  sameRef d x y = case x, y of
    TNamed i a [], TNamed j b []
      | i == -2 || j == -2 -> i == j && a == b
      | a == b || origin defs 0 a == origin defs 0 b -> true
    TNamed i a as, TNamed j b bs ->
      if (i == -2) == (j == -2) && a == b && A.length as == A.length bs then
        if allZip (\p q -> sameRef (d + 1) p.ty q.ty) as bs then true
        else if not (isForwardingName a) then false
        else case unfoldForwardCached defs x, unfoldForwardCached defs y of
          Just ux, Just uy -> sameRef (d + 1) ux uy
          _, _ -> false
      else if (i == -2) == (j == -2) && a == b && A.length as /= A.length bs then
        case lookupDef a defs of
          Just (AliasBody ps _ _ _ _)
            | A.length as <= A.length ps && A.length bs <= A.length ps
            , A.length as >= minimumArity ps && A.length bs >= minimumArity ps ->
              let l = instantiate ps (map _.ty as)
                  r = instantiate ps (map _.ty bs)
              in A.all (\p -> case Map.lookup p.name l, Map.lookup p.name r of
                   Just lv, Just rv -> sameRef (d + 1) lv rv
                   _, _ -> false) ps
          _ -> false
      else if not (isForwardingName a) && not (isForwardingName b) then false
      else
        let hx = if isForwardingName a then fromMaybe a (unfoldForwardName defs [] a (A.length as)) else a
            hy = if isForwardingName b then fromMaybe b (unfoldForwardName defs [] b (A.length bs)) else b
        in if hx /= hy || (hx == a && hy == b) then false
           else case unfoldForwardCached defs x, unfoldForwardCached defs y of
             Just ux, Just uy -> sameRef (d + 1) ux uy
             Just ux, Nothing -> sameRef (d + 1) ux y
             Nothing, Just uy -> sameRef (d + 1) x uy
             Nothing, Nothing -> false
    TArray p, TArray q -> sameRef (d + 1) p q
    TReadonlyArray p, TReadonlyArray q -> sameRef (d + 1) p q
    TTuple p xs, TTuple q ys -> p.readonly == q.readonly && sameElements (sameRef (d + 1)) xs ys
    TSlot _ n1 o1 r1 p, TSlot _ n2 o2 r2 q -> n1 == n2 && o1 == o2 && r1 == r2 && sameRef (d + 1) p q
    TUnion xs, TUnion ys -> sameElements (sameRef (d + 1)) xs ys
    TIntersection xs, TIntersection ys -> sameElements (sameRef (d + 1)) xs ys
    TIndexed _ o1 k1, TIndexed _ o2 k2 -> sameRef (d + 1) o1 o2 && sameRef (d + 1) k1 k2
    TConditional b1 p1 c1 y1 n1, TConditional b2 p2 c2 y2 n2 ->
      b1 == b2 && sameRef (d + 1) p1 p2 && sameRef (d + 1) c1 c2 && sameRef (d + 1) y1 y2 && sameRef (d + 1) n1 n2
    TLiteral a p, TLiteral b q -> a == b && primitiveMatch p q
    TUnique i a, TUnique j b -> i == j && a == b
    TEnumMember a1 k1 _ _, TEnumMember a2 k2 _ _ -> a1 == a2 && k1 == k2
    TKeyOf a, TKeyOf b -> sameRef (d + 1) a b
    TQuery _ a pa, TQuery _ b pb -> a == b && pa == pb
    TNonNullUnknown, TNonNullUnknown -> true
    TObject xs, TObject ys | A.length xs == A.length ys && A.length xs <= 12 -> exactSame (d + 1) x y
    _, _ -> primitiveMatch x y

-- Depth-bounded exact structural equality for reflexive short-circuits on
-- identical signatures, objects, and unions without invoking `render`.
exactSame :: Int -> Type -> Type -> Boolean
exactSame depth _ _ | depth >= 10 = false
exactSame _ a b | sameTypeRef a b = true
exactSame depth a b = case a, b of
  TString, TString -> true
  TNumber, TNumber -> true
  TBigInt, TBigInt -> true
  TBoolean, TBoolean -> true
  TNull, TNull -> true
  TUndefined, TUndefined -> true
  TVoid, TVoid -> true
  TSymbol, TSymbol -> true
  TUnknown, TUnknown -> true
  TNever, TNever -> true
  TNonPrimitive, TNonPrimitive -> true
  TNonNullUnknown, TNonNullUnknown -> true
  TAny, TAny -> true
  TInfer, TInfer -> true
  TLiteral x p, TLiteral y q -> x == y && primitiveMatch p q
  TUnique i x, TUnique j y -> i == j && x == y
  TEnumMember a1 k1 _ _, TEnumMember a2 k2 _ _ -> a1 == a2 && k1 == k2
  TNamed i x xs, TNamed j y ys ->
    x == y && (i == -2) == (j == -2) && sameElements (\p q -> exactSame (depth + 1) p.ty q.ty) xs ys
  TArray p, TArray q -> exactSame (depth + 1) p q
  TReadonlyArray p, TReadonlyArray q -> exactSame (depth + 1) p q
  TTuple p xs, TTuple q ys -> p.readonly == q.readonly && sameElements (exactSame (depth + 1)) xs ys
  TSlot _ n1 o1 r1 p, TSlot _ n2 o2 r2 q -> n1 == n2 && o1 == o2 && r1 == r2 && exactSame (depth + 1) p q
  TUnion xs, TUnion ys -> sameElements (exactSame (depth + 1)) xs ys
  TIntersection xs, TIntersection ys -> sameElements (exactSame (depth + 1)) xs ys
  TFunction [] ps r1, TFunction [] qs r2 ->
    exactSame (depth + 1) r1 r2 && sameElements sameParam ps qs
  TFunction ns ps r1, TFunction ms qs r2 ->
    not (hasOwnDistributiveParam b)
      && sameElements sameTParam ns ms && exactSame (depth + 1) r1 r2 && sameElements sameNamedParam ps qs
  TObject xs, TObject ys -> sameElements sameExactField xs ys
  TKeyOf x, TKeyOf y -> exactSame (depth + 1) x y
  TIndexed _ o1 k1, TIndexed _ o2 k2 -> exactSame (depth + 1) o1 o2 && exactSame (depth + 1) k1 k2
  TConditional b1 a1 c1 d1 e1, TConditional b2 a2 c2 d2 e2 ->
    b1 == b2 && exactSame (depth + 1) a1 a2 && exactSame (depth + 1) c1 c2 && exactSame (depth + 1) d1 d2 && exactSame (depth + 1) e1 e2
  TMapped m1, TMapped m2 ->
    m1.name == m2.name && m1.readonly == m2.readonly && m1.optional == m2.optional
      && exactSame (depth + 1) m1.keys m2.keys && exactSame (depth + 1) m1.rename m2.rename
      && exactSame (depth + 1) m1.value m2.value
  TQuery _ x px, TQuery _ y py -> x == y && px == py
  TTemplate h1 ps1, TTemplate h2 ps2 ->
    h1 == h2 && sameElements (\p q -> p.tail == q.tail && exactSame (depth + 1) p.ty q.ty) ps1 ps2
  TPredicate _ n1 i1 a1 t1, TPredicate _ n2 i2 a2 t2 ->
    n1 == n2 && i1 == i2 && a1 == a2 && exactSame (depth + 1) t1 t2
  _, _ -> false
  where
  sameTParam u v =
    u.name == v.name && exactSame (depth + 1) u.constraint v.constraint && exactSame (depth + 1) u.defaultType v.defaultType
  sameParam p q =
    p.rest == q.rest && p.optional == q.optional && exactSame (depth + 1) p.ty q.ty
  sameNamedParam p q =
    p.name == q.name && p.rest == q.rest && p.optional == q.optional && exactSame (depth + 1) p.ty q.ty
  sameExactField f g =
    f.name == g.name && f.optional == g.optional && f.numeric == g.numeric
      && sameExactKind f g && exactSame (depth + 1) f.ty g.ty
  sameExactKind f g = case f.kind, g.kind of
    NamedKey, NamedKey -> true
    ReadonlyKey, ReadonlyKey -> true
    MethodKey, MethodKey -> true
    CallKey, CallKey -> true
    CallKey, MergedCallKey _ -> true
    MergedCallKey _, CallKey -> true
    MergedCallKey _, MergedCallKey _ -> true
    ConstructKey, ConstructKey -> true
    ConstructorTypeKey a1, ConstructorTypeKey b1 -> a1 == b1
    ClassKey, ClassKey -> f.at == g.at
    IndexKey ro1 k1, IndexKey ro2 k2 -> ro1 == ro2 && exactSame (depth + 1) k1 k2
    AccessorKey a1, AccessorKey b1 ->
      a1.getter == b1.getter && exactSame (depth + 1) a1.key b1.key && exactSame (depth + 1) a1.write b1.write
    ClassProperty id1 acc1 i1, ClassProperty id2 acc2 i2 ->
      id1 == id2 && acc1 == acc2 && i1.declaredBy == i2.declaredBy
        && i1.readonly == i2.readonly && i1.method == i2.method
        && i1.bivariant == i2.bivariant
        && i1.accessor == i2.accessor && i1.abstract == i2.abstract
        && i1.isStatic == i2.isStatic && i1.writeAccess == i2.writeAccess
        && exactSame (depth + 1) i1.write i2.write
    _, _ -> false

hasOwnDistributiveParam :: Type -> Boolean
hasOwnDistributiveParam (TFunction ns _ ret)
  | not (A.null ns) =
      let pnames = map _.name ns
          go = case _ of
            TConditional b (TNamed _ pn []) t y n ->
              let binder = if b == "" then pn else b
              in (A.elem pn pnames && (mayReferTo (_ == binder) y || mayReferTo (_ == binder) n))
                   || go t || go y || go n
            TConditional _ p t y n -> go p || go t || go y || go n
            TNamed _ _ as -> A.any (go <<< _.ty) as
            TArray a -> go a
            TReadonlyArray a -> go a
            TUnion ts -> A.any go ts
            TIntersection ts -> A.any go ts
            TTuple _ xs -> A.any go xs
            TSlot _ _ _ _ x -> go x
            TObject fs -> A.any (go <<< _.ty) fs
            TFunction _ fps r -> A.any (go <<< _.ty) fps || go r
            _ -> false
      in go ret
hasOwnDistributiveParam _ = false

-- Intersecting inherited declarations may preserve an entire overload
-- list. An identical signature already witnesses assignability to that
-- one signature, without changing overload order at a call site.
sameSignature :: Type -> Type -> Boolean
sameSignature a b | sameTypeRef a b = true
sameSignature (TFunction ns ps result) dst@(TFunction ms qs expected)
  | hasOwnDistributiveParam dst = false
  | otherwise =
  let sameParam p q =
        p.name == q.name && p.rest == q.rest && p.optional == q.optional &&
        sameType p.ty q.ty
      sameTParam u v =
        u.name == v.name
        && inferred u.constraint == inferred v.constraint
        && (inferred u.constraint || sameType u.constraint v.constraint)
        && inferred u.defaultType == inferred v.defaultType
        && (inferred u.defaultType || sameType u.defaultType v.defaultType)
  in A.length ns == A.length ms && A.length ps == A.length qs && sameType result expected &&
      A.all identity (A.zipWith sameTParam ns ms) &&
      A.all identity (A.zipWith sameParam ps qs)
sameSignature _ _ = false

-- Repeated inheritance can produce nested intersections of the same
-- properties or of identical overload lists. Establish the relation
-- directly when each target leaf is a primitive or an exact signature.
-- Never flatten the published type. A shape mismatch or an object
-- member needs the ordinary receiver and weak-type checks below.
sameConstituents :: Int -> Type -> Type -> Boolean
sameConstituents depth src dst
  | depth >= 64 = false
  | otherwise = case src, dst of
      TIntersection xs, TIntersection ys ->
        let go i = case A.index xs i, A.index ys i of
              Just x, Just y | sameConstituents (depth + 1) x y -> go (i + 1)
              Nothing, Nothing -> true
              _, _ -> false
        in not (A.null ys) && A.length xs == A.length ys && go 0
      _, TIntersection ys | not (A.null ys) ->
        A.all (sameConstituents (depth + 1) src) ys
      TFunction _ _ _, TFunction _ _ _ -> sameSignature src dst
      _, _ -> primitiveMatch src dst

retained :: Type -> Type -> Boolean
retained part target = case part, target of
  TQuery (-2) "globalThis" [], TQuery (-2) "globalThis" [] -> true
  TQuery (-2) "globalThis" [], TNamed _ "Window" [] -> true
  TNamed _ "Window" [], TQuery (-2) "globalThis" [] -> true
  TNamed _ x [], TNamed _ y [] -> x == y
  TNamed _ x as, TNamed _ y bs -> x == y && A.length as == A.length bs && allZip (\a b -> sameType a.ty b.ty) as bs
  TFunction _ _ _, TFunction _ _ _ -> sameSignature part target
  -- An override may refine a union inherited from an interface.
  -- Match the complete union before trying individual target arms.
  TUnion parts, TUnion _ -> A.all (flip retained target) parts
  TLiteral _ _, TLiteral _ _ -> sameType part target
  _, TUnion ts -> A.any (retained part) ts
  _, _ -> primitiveMatch part target

-- An indexed lookup such as Handler<T>["onChange"] retains the
-- declaration of its signature, even through a transparent alias.
projectedMethod :: Resolver -> Definitions -> Int -> Type -> Boolean
projectedMethod resolve defs depth t
  | depth >= 64 = false
  | otherwise = case t of
      TNamed _ name args | Just (AliasBody ps body _ _ _) <- lookupDef name defs ->
        case body of
          TIndexed _ _ _ ->
            projectedMethod resolve defs (depth + 1) (if A.null ps then body else substitute (instantiate ps (map _.ty args)) body)
          TNamed _ _ _ ->
            projectedMethod resolve defs (depth + 1) (if A.null ps then body else substitute (instantiate ps (map _.ty args)) body)
          _ -> false
      TIndexed _ owner key | TLiteral raw _ <- resolve defs key ->
        let ownerFields = case apparentWith resolve defs owner of
              TObject fs -> Just fs
              TIntersection parts -> case intersectWith resolve defs parts of
                TObject fs -> Just fs
                _ -> Nothing
              _ -> Nothing
        in case ownerFields >>= readField (unquote raw) of
             Just f -> methodTarget f.kind == Method
             Nothing -> false
      _ -> false

-- An interface may be reopened later. Its named fields therefore cannot
-- stand in for an undeclared dictionary, even through an alias. An
-- explicit string index also covers numeric keys. The string-to-any
-- wildcard is the exception used for unconstrained JS dictionaries.
requiresIndex :: Definitions -> Int -> Type -> Boolean
requiresIndex defs depth ty
  | depth >= 64 = false
  | otherwise = case ty of
      TNamed _ name _ -> case lookupDef name defs of
        Just (AliasBody _ body _ _ iface) ->
          iface || (nonEmptyObject body && memberDef ("@class#" <> name) defs) || requiresIndex defs (depth + 1) body
        _ -> false
      TObject fs -> A.any (case _ of
        { kind: ClassProperty _ _ _ } -> true
        _ -> false) fs
      TIntersection parts -> A.any (requiresIndex defs (depth + 1)) parts
      TNonNullUnknown -> true
      _ -> false
  where
  nonEmptyObject (TObject fs) = not (A.null fs)
  nonEmptyObject (TIntersection parts) = A.any nonEmptyObject parts
  nonEmptyObject _ = false

indexCoverage :: Resolver -> Definitions -> Type -> Type -> Array Field -> Boolean
indexCoverage resolve defs source expanded expected =
  let matches key f = case f.kind of
        IndexKey _ k -> indexAccepts (resolve defs k) key
        _ -> false
      accepts key = case expanded of
        TObject fs -> A.any (matches key) fs
        TIntersection parts -> case intersectWith resolve defs parts of
          TObject fs -> A.any (matches key) fs
          _ -> true
        _ -> true
      anyVal ty = case ty of
        TAny -> true
        TNamed _ name _ -> memberDef name defs && case resolve defs ty of
          TAny -> true
          _ -> false
        _ -> case resolve defs ty of
          TAny -> true
          _ -> false
      hasAnyStringIndex _ = A.any (\g -> case g.kind of
        IndexKey _ k -> sameType (resolve defs k) TString && anyVal g.ty
        _ -> false) expected
      covered field = case field.kind of
        IndexKey _ k ->
          let key = resolve defs k
              wildcard = case key of
                TString -> anyVal field.ty
                TNumber -> anyVal field.ty && hasAnyStringIndex unit
                TSymbol -> anyVal field.ty && hasAnyStringIndex unit
                _ -> false
          in wildcard || not (requiresIndex defs 0 source) || accepts key
        _ -> true
  in A.all covered expected

-- A union may contain multiple instantiations behind local aliases.
-- Expanding both sides immediately loses the source constructor. Use the
-- arguments only to choose which arm to check first. Qualified names
-- can differ between imported and local references. A failed trial must
-- still leave every other candidate available for structural comparison.
preferInstance :: Resolver -> Definitions -> Type -> Array Type -> Array Type
preferInstance resolve defs src arms = case src of
  TNamed _ _ _ | A.all named arms -> rank
  _ -> arms
  where
  named (TNamed _ _ _) = true
  named _ = false
  rank =
    let application depth t = case t of
          TNamed _ n [] | depth < 8, Just (AliasBody [] body _ _ _) <- lookupDef n defs ->
            application (depth + 1) body
          TNamed _ _ args | not (A.null args) -> Just args
          _ -> Nothing
    in case application 0 src of
      Just source ->
        let match arm = case application 0 arm of
              Just target | A.length target == A.length source ->
                let equivalent a b = sameType a.ty b.ty || sameType (resolve defs a.ty) (resolve defs b.ty)
                in allZip equivalent source target
              _ -> false
        in case A.findIndex match arms of
          Just i | i > 0, Just arm <- A.index arms i ->
            A.cons arm (A.take i arms <> A.drop (i + 1) arms)
          _ -> arms
      Nothing -> arms

directMember :: Type -> Array Type -> Boolean
directMember src = A.any (\t -> case src, t of
  TNamed _ x [], TNamed _ y [] -> x == y
  -- Expanding a recursive generic can split its union before we see
  -- that the target already contains this exact application.
  TNamed _ _ _, TNamed _ _ _ -> sameArgument src t
  TUndefined, TUndefined -> true
  TNull, TNull -> true
  TVoid, TVoid -> true
  _, _ -> primitiveMatch src t)

hasReceiverSite :: Type -> Boolean
hasReceiverSite ty = case ty of
  TNamed (-4) _ _ -> true
  TNamed _ _ [] -> false
  TNamed _ _ _ -> reuseTypeFlag 16 ty hasReceiverSiteRoot
  TFunction _ _ _ -> reuseTypeFlag 16 ty hasReceiverSiteRoot
  TIntersection parts -> not (A.null parts) && reuseTypeFlag 16 ty hasReceiverSiteRoot
  TUnion parts -> not (A.null parts) && reuseTypeFlag 16 ty hasReceiverSiteRoot
  TTuple _ ts -> not (A.null ts) && reuseTypeFlag 16 ty hasReceiverSiteRoot
  TArray t -> hasReceiverSite t
  TReadonlyArray t -> hasReceiverSite t
  TSlot _ _ _ _ t -> hasReceiverSite t
  _ -> false

hasReceiverSiteRoot :: Type -> Boolean
hasReceiverSiteRoot = hasReceiverSiteWalk 0

hasReceiverSiteWalk :: Int -> Type -> Boolean
hasReceiverSiteWalk d _ | d >= 16 = false
hasReceiverSiteWalk d ty = case ty of
  TNamed (-4) _ _ -> true
  TFunction _ ps ret -> hasReceiverSiteWalk (d + 1) ret || A.any (hasReceiverSiteWalk (d + 1) <<< _.ty) ps
  TIntersection parts -> A.any (hasReceiverSiteWalk (d + 1)) parts
  TUnion parts -> A.any (hasReceiverSiteWalk (d + 1)) parts
  TArray t -> hasReceiverSiteWalk (d + 1) t
  TReadonlyArray t -> hasReceiverSiteWalk (d + 1) t
  TTuple _ ts -> A.any (hasReceiverSiteWalk (d + 1)) ts
  TSlot _ _ _ _ t -> hasReceiverSiteWalk (d + 1) t
  TNamed _ _ args -> A.any (hasReceiverSiteWalk (d + 1) <<< _.ty) args
  _ -> false

rebindReceiverSite :: Type -> Type -> Type
rebindReceiverSite owner ty = fromMaybe ty (go 0 ty)
  where
  mapArr :: forall a. (a -> Maybe a) -> Array a -> Maybe (Array a)
  mapArr f xs = loop 0 false []
    where
    loop i changed acc = case A.index xs i of
      Nothing -> if changed then Just acc else Nothing
      Just x -> case f x of
        Just x' ->
          let acc' = if changed then acc else A.take i xs
          in loop (i + 1) true (A.snoc acc' x')
        Nothing -> loop (i + 1) changed (if changed then A.snoc acc x else acc)
  go d _ | d >= 16 = Nothing
  go d t = case t of
    TNamed (-4) _ _ -> Just owner
    TFunction ns ps ret ->
      let ps' = mapArr (\p -> map (\t' -> p { ty = t' }) (go (d + 1) p.ty)) ps
          ret' = go (d + 1) ret
      in case ps', ret' of
           Nothing, Nothing -> Nothing
           _, _ -> Just (TFunction ns (fromMaybe ps ps') (fromMaybe ret ret'))
    TIntersection parts -> map TIntersection (mapArr (go (d + 1)) parts)
    TUnion parts -> map TUnion (mapArr (go (d + 1)) parts)
    TArray u -> map TArray (go (d + 1) u)
    TReadonlyArray u -> map TReadonlyArray (go (d + 1) u)
    TTuple info ts -> map (TTuple info) (mapArr (go (d + 1)) ts)
    TSlot at n o r u -> map (TSlot at n o r) (go (d + 1) u)
    TNamed at n args -> map (TNamed at n) (mapArr (\a -> map (\t' -> a { ty = t' }) (go (d + 1) a.ty)) args)
    _ -> Nothing

-- Rebind polymorphic receiver sites on a top-level class/interface shape
-- without descending into nested object types that own their own receiver.
rebindObjectReceiverSite :: Type -> Type -> Type
rebindObjectReceiverSite owner ty = case ty of
  TObject fs | A.any (hasReceiverSite <<< _.ty) fs ->
    TObject (map (\f -> if hasReceiverSite f.ty then f { ty = rebindReceiverSite owner f.ty } else f) fs)
  TIntersection parts | A.any objectHas parts ->
    TIntersection (map (rebindObjectReceiverSite owner) parts)
  _ -> if hasReceiverSite ty then rebindReceiverSite owner ty else ty
  where
  objectHas = case _ of
    TObject fs -> A.any (hasReceiverSite <<< _.ty) fs
    TIntersection ps -> A.any objectHas ps
    other -> hasReceiverSite other

usesReceiverOrSite :: Type -> Boolean
usesReceiverOrSite ty = case ty of
  TNamed (-4) _ _ -> true
  TNamed _ name [] -> name == "this"
  TNamed _ _ [a] -> usesReceiverOrSite a.ty
  TNamed _ _ _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TArray t -> usesReceiverOrSite t
  TReadonlyArray t -> usesReceiverOrSite t
  TSlot _ _ _ _ t -> usesReceiverOrSite t
  TIndexed _ o k -> usesReceiverOrSite o || usesReceiverOrSite k
  TKeyOf t -> usesReceiverOrSite t
  TPredicate _ _ _ _ t -> usesReceiverOrSite t
  TInference _ _ b -> usesReceiverOrSite b
  TFunction [] [] ret -> usesReceiverOrSite ret
  TFunction [] [p] ret -> usesReceiverOrSite p.ty || usesReceiverOrSite ret
  TFunction _ _ _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TUnion [] -> false
  TUnion [a] -> usesReceiverOrSite a
  TUnion [a, b] -> usesReceiverOrSite a || usesReceiverOrSite b
  TUnion _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TIntersection [] -> false
  TIntersection [a] -> usesReceiverOrSite a
  TIntersection [a, b] -> usesReceiverOrSite a || usesReceiverOrSite b
  TIntersection _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TTuple _ [] -> false
  TTuple _ [a] -> usesReceiverOrSite a
  TTuple _ _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TTemplate _ [] -> false
  TTemplate _ _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TMapped _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  TInstantiation _ _ -> reuseTypeFlag 18 ty usesReceiverOrSiteWalk
  _ -> false

usesReceiverOrSiteWalk :: Type -> Boolean
usesReceiverOrSiteWalk = case _ of
  TNamed (-4) _ _ -> true
  TNamed _ name [] -> name == "this"
  TNamed _ _ args -> A.any (usesReceiverOrSite <<< _.ty) args
  TArray t -> usesReceiverOrSite t
  TReadonlyArray t -> usesReceiverOrSite t
  TTuple _ xs -> A.any usesReceiverOrSite xs
  TSlot _ _ _ _ t -> usesReceiverOrSite t
  TUnion xs -> A.any usesReceiverOrSite xs
  TIntersection xs -> A.any usesReceiverOrSite xs
  TFunction ns ps r ->
    usesReceiverOrSite r
      || A.any (usesReceiverOrSite <<< _.ty) ps
      || A.any (\p -> usesReceiverOrSite p.constraint || usesReceiverOrSite p.defaultType) ns
  TIndexed _ o k -> usesReceiverOrSite o || usesReceiverOrSite k
  TKeyOf t -> usesReceiverOrSite t
  TConditional _ c b y n -> usesReceiverOrSite c || usesReceiverOrSite b || usesReceiverOrSite y || usesReceiverOrSite n
  TMapped m -> usesReceiverOrSite m.keys || usesReceiverOrSite m.rename || usesReceiverOrSite m.value
  TInstantiation t args -> usesReceiverOrSite t || A.any (usesReceiverOrSite <<< _.ty) args
  TInference _ _ b -> usesReceiverOrSite b
  TTemplate _ ps -> A.any (usesReceiverOrSite <<< _.ty) ps
  TPredicate _ _ _ _ t -> usesReceiverOrSite t
  _ -> false

objectUsesReceiver :: Type -> Boolean
objectUsesReceiver (TObject fs) = A.any (usesReceiverOrSite <<< _.ty) fs
objectUsesReceiver _ = false

objUsesRec :: Type -> Boolean
objUsesRec ty@(TObject fs) = case A.length fs of
  0 -> false
  n | n <= 4 -> go 0 n
    where
    go i len
      | i >= len = false
      | otherwise = case A.index fs i of
          Nothing -> false
          Just f -> case f.ty of
            TString -> go (i + 1) len
            TNumber -> go (i + 1) len
            TBoolean -> go (i + 1) len
            TBigInt -> go (i + 1) len
            TSymbol -> go (i + 1) len
            TNull -> go (i + 1) len
            TUndefined -> go (i + 1) len
            TVoid -> go (i + 1) len
            TAny -> go (i + 1) len
            TUnknown -> go (i + 1) len
            TNever -> go (i + 1) len
            TLiteral _ _ -> go (i + 1) len
            TUnique _ _ -> go (i + 1) len
            TEnumMember _ _ _ _ -> go (i + 1) len
            TNonPrimitive -> go (i + 1) len
            TNonNullUnknown -> go (i + 1) len
            TInfer -> go (i + 1) len
            TNamed at nm [] -> if at == -4 || nm == "this" then true else go (i + 1) len
            _ -> reuseTypeFlag 4 ty objectUsesReceiver
  _ -> reuseTypeFlag 4 ty objectUsesReceiver
objUsesRec _ = false

usesAnonThisWalk :: Type -> Boolean
usesAnonThisWalk = case _ of
  TObject xs -> A.any (usesAnonReceiver <<< _.ty) xs
  TIntersection parts -> A.any usesAnonThis parts
  _ -> false

objectUsesAnonThis :: Type -> Boolean
objectUsesAnonThis ty@(TObject fs) =
  not (A.null fs) && reuseTypeFlag 10 ty usesAnonThisWalk
objectUsesAnonThis _ = false

usesAnonThis :: Type -> Boolean
usesAnonThis = case _ of
  t@(TObject _) -> objectUsesAnonThis t
  t@(TIntersection parts) -> not (A.null parts) && reuseTypeFlag 10 t usesAnonThisWalk
  _ -> false

isAnonThisRef :: Type -> Boolean
isAnonThisRef = case _ of
  TNamed _ "#anon#this" [] -> true
  TNamed _ "#anon#this#R" [] -> true
  _ -> false

-- Preserve the identity of the complete instance when comparing fields
-- declared by a base. Other constituents keep their nominal references.
instantiateReceiver :: Resolver -> Definitions -> Type -> Type -> Type
instantiateReceiver resolve defs owner raw = case owner, raw of
  TNamed _ n _, TObject _ | n == "#anon#this" || n == "#anon#this#R" -> raw
  TNamed _ _ _, TObject _ | objUsesRec raw -> bindFields owner raw
  TConditional _ _ _ _ _, TIntersection ts -> case receiverParts resolve defs raw 0 ts of
    Just updated -> TIntersection updated
    Nothing -> raw
  _, TIntersection ts -> case receiverParts resolve defs owner 0 ts of
    Just updated -> TIntersection updated
    Nothing -> raw
  _, _ -> raw

bindFields :: Type -> Type -> Type
bindFields owner ty =
  let argHasRecv = case owner of
        TNamed _ _ args | not (A.null args) -> A.any (hasReceiverSite <<< _.ty) args
        _ -> false
      t1 = if mentionsThis ty then replaceSingle "this" owner ty else ty
      hasAnon = case t1 of
        TObject _ -> usesAnonThis t1
        TIntersection _ -> usesAnonThis t1
        _ -> usesAnonReceiver t1
      t2 = if hasAnon then replaceSingle "#anon#this" owner t1 else t1
  in if argHasRecv then t2 else rebindObjectReceiverSite owner t2

-- Receiver binding only rewrites objects and intersections. A conditional
-- whose possible results are all primitives cannot contribute fields,
-- even when its test distributes or remains unresolved. Leave the test
-- for the actual comparison, which may not need that constituent at all.
primitiveResult :: Type -> Boolean
primitiveResult = case _ of
  TLiteral _ _ -> true
  TString -> true
  TNumber -> true
  TBigInt -> true
  TBoolean -> true
  TSymbol -> true
  TUnique _ _ -> true
  TUndefined -> true
  TNull -> true
  TVoid -> true
  TNever -> true
  TUnion parts -> A.all primitiveResult parts
  TConditional _ _ _ yes no -> primitiveResult yes && primitiveResult no
  _ -> false

type DeclHeadReceiver =
  { direct :: Boolean
  , forwards :: Boolean
  }

type ObservedDeclHeadReceiver =
  { value :: DeclHeadReceiver
  , deps :: Array String
  }

declHeadReceiver :: Definitions -> String -> DeclHeadReceiver
declHeadReceiver defs name =
  let res = reuseMapKeyObserved 4 defs name sameObservedDefs (withObservedDefs computeDeclHeadReceiver)
  in observeDefDeps defs res.deps res.value

computeDeclHeadReceiver :: Definitions -> String -> ObservedDeclHeadReceiver
computeDeclHeadReceiver defs rootName = case lookupDef rootName defs of
  Just (AliasBody ps body _ _ _) ->
    let bound0 = Set.fromFoldable (map _.name ps)
        res = walk 0 (Set.singleton rootName) (Set.singleton rootName) bound0 body
    in { value: { direct: res.direct, forwards: res.forwards }, deps: Set.toUnfoldable res.deps }
  Just (Parameter _) -> { value: { direct: true, forwards: false }, deps: [rootName] }
  _ -> { value: { direct: false, forwards: false }, deps: [rootName] }
  where
  doneDirect deps = { direct: true, forwards: false, deps }
  merge r1 r2 =
    if r1.direct || r2.direct then { direct: true, forwards: false, deps: r2.deps }
    else { direct: false, forwards: r1.forwards || r2.forwards, deps: r2.deps }
  foldItems :: forall a. ({ direct :: Boolean, forwards :: Boolean, deps :: Set.Set String } -> a -> { direct :: Boolean, forwards :: Boolean, deps :: Set.Set String }) -> { direct :: Boolean, forwards :: Boolean, deps :: Set.Set String } -> Array a -> { direct :: Boolean, forwards :: Boolean, deps :: Set.Set String }
  foldItems f acc xs = loop 0 acc
    where
    n = A.length xs
    loop i cur
      | cur.direct || i >= n = cur
      | otherwise = case A.index xs i of
          Just item -> loop (i + 1) (f cur item)
          Nothing -> cur
  -- Check if a type inside a mapped value can produce a field syntactically
  -- mentioning 'this' (without expanding fields of a concrete object).
  mappedVal d vis deps bound = case _ of
    _ | d >= 10 -> doneDirect deps
    TNamed _ "this" [] -> doneDirect deps
    TQuery _ _ _ -> doneDirect deps
    TInstantiation _ _ -> doneDirect deps
    TNamed _ n [] | Set.member n bound -> { direct: false, forwards: true, deps }
    TIndexed _ o _ -> walk (d + 1) vis deps bound o
    TNamed _ _ args -> foldItems (\c a -> merge c (mappedVal (d + 1) vis c.deps bound a.ty)) { direct: false, forwards: false, deps } args
    TUnion ts -> foldItems (\c t -> merge c (mappedVal (d + 1) vis c.deps bound t)) { direct: false, forwards: false, deps } ts
    TIntersection ts -> foldItems (\c t -> merge c (mappedVal (d + 1) vis c.deps bound t)) { direct: false, forwards: false, deps } ts
    TArray t -> mappedVal (d + 1) vis deps bound t
    TReadonlyArray t -> mappedVal (d + 1) vis deps bound t
    TTuple _ ts -> foldItems (\c t -> merge c (mappedVal (d + 1) vis c.deps bound (slotType t))) { direct: false, forwards: false, deps } ts
    TSlot _ _ _ _ t -> mappedVal (d + 1) vis deps bound t
    TConditional binder _ b y n ->
      let b' = if binder == "" then bound else Set.insert binder bound
      in if hasInference b then doneDirect deps
         else
           let r1 = mappedVal (d + 1) vis deps b' y
           in if r1.direct then r1 else merge r1 (mappedVal (d + 1) vis r1.deps b' n)
    TObject fs ->
      if A.any (usesReceiver <<< _.ty) fs then doneDirect deps
      else foldItems (\c f -> merge c (mappedVal (d + 1) vis c.deps bound f.ty)) { direct: false, forwards: false, deps } fs
    TFunction ns mps ret ->
      let b' = if A.null ns then bound else A.foldl (\s p -> Set.insert p.name s) bound ns
          r1 = mappedVal (d + 1) vis deps b' ret
      in if r1.direct then r1
         else foldItems (\c p -> merge c (mappedVal (d + 1) vis c.deps b' p.ty)) r1 mps
    _ -> { direct: false, forwards: false, deps }
  walk d vis deps bound ty
    | d >= 16 = doneDirect deps
    | otherwise = case ty of
        TObject _ -> { direct: objUsesRec ty, forwards: false, deps }
        TIntersection ps -> foldItems (\c p -> merge c (walk (d + 1) vis c.deps bound p)) { direct: false, forwards: false, deps } ps
        TNamed _ "this" [] -> doneDirect deps
        TQuery _ _ _ -> doneDirect deps
        TInstantiation _ _ -> doneDirect deps
        TNamed _ n args ->
          if Set.member n bound then { direct: false, forwards: true, deps }
          else if Set.member n vis then { direct: false, forwards: false, deps }
          else
            let deps1 = Set.insert n deps
            in case lookupDef n defs of
              Just (AliasBody ops obody _ _ _) ->
                let obound = Set.fromFoldable (map _.name ops)
                    sub = walk (d + 1) (Set.insert n vis) deps1 obound obody
                in if sub.direct then sub
                   else if not sub.forwards then { direct: false, forwards: false, deps: sub.deps }
                   else foldItems (\c a -> merge c (walk (d + 1) vis c.deps bound a.ty)) { direct: false, forwards: false, deps: sub.deps } args
              Just (Parameter _) -> doneDirect deps1
              Just StaticParameter -> { direct: false, forwards: false, deps: deps1 }
              Nothing -> case n, args of
                "Record", [_, v] ->
                  if usesReceiver v.ty then doneDirect deps1
                  else case v.ty of
                    TNamed _ pn [] | Set.member pn bound -> { direct: false, forwards: true, deps: deps1 }
                    TQuery _ _ _ -> doneDirect deps1
                    TInstantiation _ _ -> doneDirect deps1
                    _ -> { direct: false, forwards: false, deps: deps1 }
                "Pick", [t0, _] -> walk (d + 1) vis deps1 bound t0.ty
                "Omit", [t0, _] -> walk (d + 1) vis deps1 bound t0.ty
                "Partial", [t0] -> walk (d + 1) vis deps1 bound t0.ty
                "Readonly", [t0] -> walk (d + 1) vis deps1 bound t0.ty
                "Required", [t0] -> walk (d + 1) vis deps1 bound t0.ty
                "NonNullable", [t0] -> walk (d + 1) vis deps1 bound t0.ty
                "Exclude", [t0, _] -> walk (d + 1) vis deps1 bound t0.ty
                "Extract", [t0, _] -> walk (d + 1) vis deps1 bound t0.ty
                "NoInfer", [t0] -> walk (d + 1) vis deps1 bound t0.ty
                "Awaited", [t0] -> walk (d + 1) vis deps1 bound t0.ty
                "Array", _ -> { direct: false, forwards: false, deps: deps1 }
                "ReadonlyArray", _ -> { direct: false, forwards: false, deps: deps1 }
                "ThisType", _ -> { direct: false, forwards: false, deps: deps1 }
                "Promise", _ -> { direct: false, forwards: false, deps: deps1 }
                "Set", _ -> { direct: false, forwards: false, deps: deps1 }
                "Map", _ -> { direct: false, forwards: false, deps: deps1 }
                "WeakSet", _ -> { direct: false, forwards: false, deps: deps1 }
                "WeakMap", _ -> { direct: false, forwards: false, deps: deps1 }
                _, _ -> if A.null args then { direct: false, forwards: false, deps: deps1 } else doneDirect deps1
        TConditional binder _ b y n ->
          if hasInference b then doneDirect deps
          else
            let b' = if binder == "" then bound else Set.insert binder bound
                r1 = walk (d + 1) vis deps b' y
            in if r1.direct then r1 else merge r1 (walk (d + 1) vis r1.deps b' n)
        TMapped m ->
          if m.optional == "-?" then doneDirect deps
          else
            let b' = Set.insert m.name bound
            in mappedVal (d + 1) vis deps b' m.value
        TIndexed _ (TObject fs) (TLiteral raw TString) ->
          case readField (unquote raw) fs of
            Just f -> walk (d + 1) vis deps bound f.ty
            Nothing -> { direct: false, forwards: false, deps }
        TIndexed _ (TNamed _ n []) _ | Set.member n bound -> { direct: false, forwards: true, deps }
        TIndexed _ _ _ -> doneDirect deps
        _ -> { direct: false, forwards: false, deps }

partMayProduceReceiver :: Definitions -> Int -> Type -> Boolean
partMayProduceReceiver defs = go
  where
  go d _ | d >= 8 = true
  go d ty = case ty of
    TObject _ -> objUsesRec ty
    TIntersection ps -> A.any (go (d + 1)) ps
    TNamed _ "this" [] -> true
    TQuery _ _ _ -> true
    TInstantiation _ _ -> true
    TNamed _ n args -> case lookupDef n defs of
      Just (AliasBody _ _ _ _ _) ->
        let info = declHeadReceiver defs n
        in info.direct || (info.forwards && A.any (go (d + 1) <<< _.ty) args)
      Just (Parameter bound) -> not (inferred bound) && go (d + 1) bound
      Just StaticParameter -> false
      Nothing -> case n, args of
        "Record", [_, v] -> usesReceiver v.ty || case v.ty of
          TQuery _ _ _ -> true
          TInstantiation _ _ -> true
          _ -> false
        "Pick", [t0, _] -> go (d + 1) t0.ty
        "Omit", [t0, _] -> go (d + 1) t0.ty
        "Partial", [t0] -> go (d + 1) t0.ty
        "Readonly", [t0] -> go (d + 1) t0.ty
        "Required", [t0] -> go (d + 1) t0.ty
        "NonNullable", [t0] -> go (d + 1) t0.ty
        "Exclude", [t0, _] -> go (d + 1) t0.ty
        "Extract", [t0, _] -> go (d + 1) t0.ty
        "NoInfer", [t0] -> go (d + 1) t0.ty
        "Awaited", [t0] -> go (d + 1) t0.ty
        "Array", _ -> false
        "ReadonlyArray", _ -> false
        "ThisType", _ -> false
        "Promise", _ -> false
        "Set", _ -> false
        "Map", _ -> false
        "WeakSet", _ -> false
        "WeakMap", _ -> false
        _, _ -> not (A.null args)
    TConditional _ _ b y n -> hasInference b || go (d + 1) y || go (d + 1) n
    TMapped m -> m.optional == "-?" || mappedValMay (d + 1) m.value
    TIndexed _ (TObject fs) (TLiteral raw TString) -> case readField (unquote raw) fs of
      Just f -> go (d + 1) f.ty
      Nothing -> false
    TIndexed _ (TNamed _ "Record" [_, v]) _ | isBuiltinDef defs "Record" -> go (d + 1) v.ty
    TIndexed _ (TNamed _ n []) (TLiteral raw TString) -> case lookupDef n defs of
      Just (AliasBody [] (TObject fs) _ _ _) -> case readField (unquote raw) fs of
        Just f -> go (d + 1) f.ty
        Nothing -> false
      Just (Parameter bound) -> not (inferred bound) && go (d + 1) (TIndexed (-1) bound (TLiteral raw TString))
      _ -> true
    TIndexed _ _ _ -> true
    _ -> false
  mappedValMay d _ | d >= 8 = true
  mappedValMay d ty = case ty of
    TNamed _ "this" [] -> true
    TQuery _ _ _ -> true
    TInstantiation _ _ -> true
    TIndexed _ o _ -> go (d + 1) o
    TNamed _ _ args -> A.any (mappedValMay (d + 1) <<< _.ty) args
    TUnion ts -> A.any (mappedValMay (d + 1)) ts
    TIntersection ts -> A.any (mappedValMay (d + 1)) ts
    TArray t -> mappedValMay (d + 1) t
    TReadonlyArray t -> mappedValMay (d + 1) t
    TTuple _ ts -> A.any (mappedValMay (d + 1) <<< slotType) ts
    TSlot _ _ _ _ t -> mappedValMay (d + 1) t
    TConditional _ _ b y n -> hasInference b || mappedValMay (d + 1) y || mappedValMay (d + 1) n
    TObject fs -> objUsesRec ty || (A.length fs <= 16 && A.any (mappedValMay (d + 1) <<< _.ty) fs) || A.length fs > 16
    TFunction _ mps ret -> mappedValMay (d + 1) ret || A.any (mappedValMay (d + 1) <<< _.ty) mps
    _ -> false

-- Resolve a base only as far as its declared fields. Keep the original
-- intersection and its named members when no receiver needs to be bound.
receiverParts :: Resolver -> Definitions -> Type -> Int -> Array Type -> Maybe (Array Type)
receiverParts resolve defs owner depth parts
  | depth >= 64 = Nothing
  | otherwise = visit 0 Nothing
  where
  nominalOwner = case owner of
    TNamed _ n _ -> n /= "#anon#this" && n /= "#anon#this#R"
    _ -> false
  partArgThis = case _ of
    TNamed _ _ args | not (A.null args) -> A.any (usesReceiver <<< _.ty) args
    _ -> false
  bindPart part = case part of
    -- A raw object inside a non-nominal intersection cannot declare its own
    -- polymorphic 'this'; any 'this' inside it belongs to an enclosing class.
    TObject _ ->
      if nominalOwner && objUsesRec part then Just (bindFields owner part)
      else Nothing
    TNamed at name args | partArgThis part ->
      let info = case lookupDef name defs of
            Just (AliasBody _ _ _ _ _) -> Just (declHeadReceiver defs name)
            _ -> Nothing
      in case info of
        Just r | not r.direct && not r.forwards -> Nothing
        _ ->
          let sentinel = TNamed (-1) "#outer#this" []
              protect = replaceSingle "this" sentinel
              restore = replaceSingle "#outer#this" (TNamed (-1) "this" [])
              maskedDefs = case lookupDef "this" defs of
                Just entry -> Map.insert "#outer#this" entry defs
                Nothing -> Map.insert "#outer#this" (Parameter TUnknown) defs
              masked = TNamed at name (map (\a -> a { ty = protect a.ty }) args)
          in case resolve maskedDefs masked of
            obj@(TObject _) | objUsesRec obj ->
              Just (restore (bindFields (protect owner) obj))
            TIntersection nested | Just fields <- receiverParts resolve maskedDefs (protect owner) (depth + 1) nested ->
              Just (restore (TIntersection fields))
            _ -> Nothing
    _ | not (partMayProduceReceiver defs 0 part) -> Nothing
    _ -> case resolve defs part of
      obj@(TObject _) | objUsesRec obj -> Just (bindFields owner obj)
      TIntersection nested | Just fields <- receiverParts resolve defs owner (depth + 1) nested ->
        Just (TIntersection fields)
      _ -> Nothing
  visit index changed = case A.index parts index of
    Nothing -> changed
    -- A signature here is an overload, not a base interface. Its
    -- receiver is handled by signature comparison, never by binding an
    -- object field. Avoid expanding such a leaf only to discard it.
    Just (TFunction _ _ _) -> visit (index + 1) changed
    Just (TUnion _) -> visit (index + 1) changed
    Just part@(TConditional _ _ _ _ _) | primitiveResult part -> visit (index + 1) changed
    Just part -> case bindPart part of
      Just replacement -> visit (index + 1) (A.updateAt index replacement (fromMaybe parts changed))
      Nothing -> visit (index + 1) changed

-- When the same generic interface reappears around a previous comparison
-- through its own receiver, expanding that receiver again only adds the
-- same outer layer. Keep checking its remaining members structurally.
growingReceiver :: RelationPath -> Type -> Type -> Boolean
growingReceiver path (TNamed _ x as) (TNamed _ y bs)
  | x == y, Just a <- A.head as, Just b <- A.head bs
  , TNamed _ l las <- a.ty, TNamed _ r lbs <- b.ty =
      case findCompared a.ty b.ty path of
        Nothing -> false
        Just d1 ->
          if x == l && y == r then markAssumedAt d1 true
          else if l == r then case A.head las, A.head lbs of
            Just a0, Just b0 -> case findCompared a0.ty b0.ty path of
              Just d0 -> markAssumedAt (min d0 d1) true
              Nothing -> false
            _, _ -> false
          else false
growingReceiver _ _ _ = false

type PolarityMap = Map.Map String { pos :: Boolean, neg :: Boolean }

type ObservedPolarities =
  { value :: Maybe PolarityMap
  , deps :: Array String
  }

projectedPolarities :: Definitions -> String -> Maybe PolarityMap
projectedPolarities defs x = case lookupDef "Pick" defs of
  Just (Parameter _) -> (computeProjectedPolarities defs x).value
  _ ->
    let res = reuseMapKeyObserved 5 defs x sameObservedDefs (withObservedDefs computeProjectedPolarities)
    in observeDefDeps defs res.deps res.value

computeProjectedPolarities :: Definitions -> String -> ObservedPolarities
computeProjectedPolarities defs x = case lookupDef x defs of
  Just (AliasBody ps body _ _ iface)
    | (iface || objectAlias body) && A.any (\p -> p.modifier == "" && not (inferred p.constraint)) ps ->
        let wanted = Set.fromFoldable (A.mapMaybe (\p -> if p.modifier == "" && not (inferred p.constraint) then Just p.name else Nothing) ps)
            noPickShadow = isBuiltinDef defs "Pick"
            mark flip acc nm = Map.alter (\prev ->
              let cur = fromMaybe { pos: false, neg: false } prev
              in Just (if flip then cur { neg = true } else cur { pos = true })) nm acc
            goAll flip active acc ty = case ty of
              TIntersection parts -> A.foldl (\m part -> case part of
                TObject fs -> goFields flip active m fs
                _ -> m) acc parts
              TObject fs -> goFields flip active acc fs
              TFunction ns mps ret ->
                let active' = if A.null ns then active else A.foldl (\s p -> Set.delete p.name s) active ns
                in if Set.isEmpty active' then acc
                   else goAll flip active' (A.foldl (\m p -> goAll (not flip) active' m p.ty) acc mps) ret
              TMapped m ->
                let active' = Set.delete m.name active
                in if Set.isEmpty active' then acc else goAll flip active' acc m.value
              TNamed _ "Pick" [owner, _] | noPickShadow, TNamed _ n [] <- owner.ty, Set.member n active ->
                mark flip acc n
              TIndexed _ (TNamed _ n []) _ | Set.member n active ->
                mark flip acc n
              _ -> acc
            goFields flip active acc fs = A.foldl (\m f -> case f.kind, f.ty of
              MethodKey, TFunction ns _ ret ->
                let active' = if A.null ns then active else A.foldl (\s p -> Set.delete p.name s) active ns
                in if Set.isEmpty active' then m else goAll flip active' m ret
              _, _ -> goAll flip active m f.ty) acc fs
            polMap = goAll false wanted Map.empty body
        in { value: if Map.isEmpty polMap then Nothing else Just polMap, deps: [x, "Pick"] }
  _ -> { value: Nothing, deps: [x] }
  where
  objectAlias = case _ of
    TObject _ -> true
    TMapped _ -> true
    TNamed _ "Pick" [_, _] -> isBuiltinDef defs "Pick"
    _ -> false

-- Two constituents can require incompatible values for a discriminant.
-- Such an intersection has no inhabitants. A property already typed never
-- or a conflict between two widened types does not qualify. Most
-- relations need this check only after ordinary assignment failed.
contradictory :: Resolver -> Definitions -> Array (Array Field) -> Boolean
contradictory resolve defs groups =
  -- A boolean is the union of two literals. Only a finite type
  -- can discriminate, so incompatible broad types (string & number)
  -- make the property uninhabited without reducing the whole object.
  let finite = case _ of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TBoolean -> true
        TNull -> true
        TUndefined -> true
        TUnion xs -> not (A.null xs) && A.all finite xs
        _ -> false
      -- Resolve projections only for overlapping names. A naked type
      -- parameter is not its constraint and never by itself is not a
      -- discriminant, even when obtained from an indexed access.
      deferred (TIndexed _ _ _) = true
      deferred (TNamed _ _ _) = true
      deferred _ = false
      concrete f = case (if deferred f.ty then resolve defs f.ty else f.ty) of
        TNever | f.optional -> TUndefined
        t -> t
      excludesNullish t = case t of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TObject _ -> true
        TNonPrimitive -> true
        _ -> primitiveMatch t t
      incompatible TNonPrimitive _ = true
      incompatible a b = primitiveMatch a a && not (primitiveMatch a b)
      disjoint a b = case a, b of
        TUnion xs, _ -> not (A.null xs) && A.all (\x -> disjoint x b) xs
        _, TUnion ys -> not (A.null ys) && A.all (disjoint a) ys
        TNull, TUndefined -> true
        TUndefined, TNull -> true
        TNull, t -> excludesNullish t
        TUndefined, t -> excludesNullish t
        t, TNull -> excludesNullish t
        t, TUndefined -> excludesNullish t
        TLiteral x TNumber, TLiteral y TNumber ->
          case parseNumber x, parseNumber y of
            Just n, Just m -> n /= m
            _, _ -> false
        TLiteral _ _, TLiteral _ _ -> not (sameType a b)
        TEnumMember _ _ _ _, TEnumMember _ _ _ _ -> not (sameType a b)
        TLiteral _ t, _ -> incompatible b t
        _, TLiteral _ t -> incompatible a t
        TBoolean, _ -> incompatible b TBoolean
        _, TBoolean -> incompatible a TBoolean
        _, _ -> false
      -- An optional discriminant still admits undefined. An explicit
      -- undefined on the required side can therefore satisfy both.
      admitsUndefined TUndefined = true
      admitsUndefined (TUnion xs) = A.any admitsUndefined xs
      admitsUndefined _ = false
      -- Do not recursively expand two unknown projections just to look
      -- for a discriminant. Look through simple aliases and concrete
      -- indexed objects first. Resolve the other side only when one
      -- member has a comparable domain.
      comparable depth t = case t of
        TNamed _ n _ | depth < 8, Just (AliasBody _ body _ _ _) <- lookupDef n defs ->
          comparable (depth + 1) body
        TNamed _ _ _ | depth < 8 -> case resolve defs t of
          TNamed _ _ _ -> false
          t' -> comparable (depth + 1) t'
        TIndexed _ (TObject _) _ -> true
        TNonPrimitive -> true
        TNever -> true
        _ -> primitiveMatch t t || finite t
      conflicts f g
        | not (comparable 0 f.ty || comparable 0 g.ty) = false
        | otherwise =
            let a = concrete f
                b = concrete g
            in (finite a || finite b) && not (f.optional && admitsUndefined b) &&
               not (g.optional && admitsUndefined a) && disjoint a b
      -- A field whose direct type can never be disjoint from any type
      -- under `disjoint` cannot produce a discriminant conflict.
      canConflict = case _ of
        TFunction _ _ _ -> false
        TAny -> false
        TUnknown -> false
        TVoid -> false
        TArray _ -> false
        TReadonlyArray _ -> false
        TTuple _ _ -> false
        TMapped _ -> false
        TInfer -> false
        TIntersection _ -> false
        TUnique _ _ -> false
        TTemplate _ _ -> false
        TKeyOf _ -> false
        TConditional _ _ _ _ _ -> false
        TInstantiation _ _ -> false
        TQuery _ _ _ -> false
        _ -> true
      maybeFinite = case _ of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TBoolean -> true
        TNull -> true
        TUndefined -> true
        TNever -> true
        TUnion _ -> true
        TNamed _ _ _ -> true
        TIndexed _ _ _ -> true
        _ -> false
      -- Single O(total fields) pass across groups: check each group's
      -- fields only against fields accumulated from earlier groups.
      matches f g = (not f.optional || not g.optional) && sameField f g && conflicts f g
      indexGroup fs =
        let byName = A.filter (\f -> bySpelling f && not (privateField f)) fs
            special = A.filter (\f -> not (bySpelling f && not (privateField f))) fs
        in { idx: Names.groupPairs (map _.name byName) byName, special }
      overlapsIdx st f
        | bySpelling f && not (privateField f) = case Names.lookupGroup f.name st.idx of
            Names.GroupNone -> false
            Names.GroupOne g -> matches f g
            Names.GroupMany gs -> any (matches f) gs
        | otherwise = A.any (matches f) st.special
      checkPair xs ys =
        let fx = A.filter (maybeFinite <<< _.ty) xs
            fy = A.filter (maybeFinite <<< _.ty) ys
        in if A.null fx && A.null fy then false
           else if A.length fx <= 4 && A.length fy <= 4 then
             A.any (\f -> A.any (matches f) ys) fx || A.any (\g -> A.any (\f -> matches f g) xs) fy
           else if A.length xs <= A.length ys then
             let st = indexGroup xs in A.any (overlapsIdx st) ys
           else
             let st = indexGroup ys in A.any (overlapsIdx st) xs
      addField acc f
        | bySpelling f && not (privateField f) =
            let prev = fromMaybe Nil (Map.lookup f.name acc.byName)
            in acc { byName = Map.insert f.name (Cons f prev) acc.byName }
        | otherwise = acc { special = A.snoc acc.special f }
      overlapsWith st f
        | bySpelling f && not (privateField f) = case Map.lookup f.name st.byName of
            Just prevs -> any (matches f) prevs
            Nothing -> false
        | otherwise = A.any (matches f) st.special
      checkGroups filtered =
        let finitePerGroup = map (A.filter (maybeFinite <<< _.ty)) filtered
            totalFinite = A.foldl (\n fs -> n + A.length fs) 0 finitePerGroup
        in if totalFinite == 0 then false
           else if totalFinite <= 8 then
             let checkGroup i = case A.index finitePerGroup i of
                   Nothing -> false
                   Just finFs ->
                     let hitsOther f = anyOther 0
                           where
                           anyOther j
                             | j >= A.length filtered = false
                             | j == i = anyOther (j + 1)
                             | otherwise = case A.index filtered j of
                                 Just otherFs -> A.any (matches f) otherFs || anyOther (j + 1)
                                 Nothing -> false
                     in A.any hitsOther finFs || checkGroup (i + 1)
             in checkGroup 0
           else
             let finiteNames = A.foldl (\s fs -> A.foldl (\s' f -> if bySpelling f && not (privateField f) then Set.insert f.name s' else s') s fs) Set.empty finitePerGroup
                 hasSpecialFinite = A.any (A.any (\f -> not (bySpelling f) || privateField f)) finitePerGroup
                 keepForIdx f =
                   if bySpelling f && not (privateField f) then Set.member f.name finiteNames
                   else hasSpecialFinite
                 go st i = case A.index filtered i of
                   Nothing -> false
                   Just xs ->
                     let kept = A.filter keepForIdx xs
                     in if A.any (overlapsWith st) kept then true
                        else if i + 1 >= A.length filtered then false
                        else go (foldl addField st kept) (i + 1)
             in go { byName: Map.empty, special: [] } 0
      relevantGroup xs = A.filter (\f -> isNamed f && canConflict f.ty) xs
  in case groups of
    [g0, g1] ->
      let xs = relevantGroup g0
          ys = relevantGroup g1
      in if A.null xs || A.null ys then false else checkPair xs ys
    _ | A.length groups < 2 -> false
    _ ->
      let filtered = A.filter (not <<< A.null) (map relevantGroup groups)
      in case filtered of
        [xs, ys] -> checkPair xs ys
        _ | A.length filtered < 2 -> false
        _ -> checkGroups filtered

-- Eliminate impossible rows of a finite object product before member
-- lookup. Follow simple aliases only. Recursively expanding a
-- projected discriminant could revisit the product itself.
viableProduct :: Definitions -> Array Type -> Boolean
viableProduct defs row =
  let simple depth t@(TNamed _ name [])
        | depth < 8 = case lookupDef name defs of
            Just (AliasBody [] body _ _ _) -> simple (depth + 1) body
            Nothing | [owner, key] <- split (Pattern ".") name
                    , Just (AliasBody [] (TUnion ts) _ _ _) <- lookupDef owner defs
                    , Just m <- A.find (\item -> case item of
                        TEnumMember _ k _ _ -> k == key
                        _ -> false) ts -> m
            _ -> t
      simple _ t = t
      fields t = case simple 0 t of
        TObject fs -> Just fs
        _ -> Nothing
  in not (contradictory (\_ -> simple 0) defs (A.mapMaybe fields row))

-- For a distributive conditional the empty set contributes no branch.
-- Reuse the selected fields for a single required member, retaining the
-- original intersection for inference, substitution and receiver binding.
distributedSubject :: (String -> Resolver) -> Resolver -> Definitions -> Type -> Type -> Type
distributedSubject project resolve defs src@(TIntersection parts) target =
  let key = case target of
        TObject [f] | isNamed f && not f.optional -> Just f.name
        _ -> Nothing
  in case intersectionGroups (project (fromMaybe "" key)) defs parts of
    Just groups
      | contradictory resolve defs groups -> TNever
      | Just _ <- key, Just selected <- traverse (focusedFields src key) groups ->
          TObject (foldl mergeField [] (A.concat selected))
    _ -> src
distributedSubject _ _ _ src _ = src

resolved :: Comparison
resolved projection resolve defs depth path mode src dst =
  let anonThisSrc = usesAnonThis src
      anonThisDst = usesAnonThis dst
  in if anonThisSrc || anonThisDst then
       case findCompared src dst path of
         Just ancDepth -> markAssumedAt ancDepth true
         Nothing ->
           let dropAnon = A.filter (\e -> case e of
                 Compared _ a b -> not (isAnonThisRef a) && not (isAnonThisRef b)
                 Projected a b -> not (isAnonThisRef a) && not (isAnonThisRef b)
                 Receiver _ _ _ -> true)
               alreadyBound key val = case lookupDef key defs of
                 Just (AliasBody [] body _ _ _) -> sameTypeRef body val
                 _ -> false
           in if anonThisSrc && anonThisDst then
                let dstR = replaceSingle "#anon#this" (TNamed (-4) "#anon#this#R" []) dst
                    basePath = if memberDef "#anon#this" defs || memberDef "#anon#this#R" defs then dropAnon path else path
                    defs' = Map.insert "#anon#this#R" (AliasBody [] dstR (-1) (-1) false)
                              (Map.insert "#anon#this" (AliasBody [] src (-1) (-1) false) defs)
                    nextPath = A.cons (Compared depth src dstR) (A.cons (Compared depth src dst) basePath)
                in resolvedBody projection resolve defs' depth nextPath mode src dstR
              else if anonThisSrc then
                let reuseDef = alreadyBound "#anon#this" src
                    basePath = if not reuseDef && memberDef "#anon#this" defs then dropAnon path else path
                    defs' = if reuseDef then defs else Map.insert "#anon#this" (AliasBody [] src (-1) (-1) false) defs
                    nextPath = A.cons (Compared depth src dst) basePath
                in resolvedBody projection resolve defs' depth nextPath mode src dst
              else
                let reuseDef = alreadyBound "#anon#this" dst
                    basePath = if not reuseDef && memberDef "#anon#this" defs then dropAnon path else path
                    defs' = if reuseDef then defs else Map.insert "#anon#this" (AliasBody [] dst (-1) (-1) false) defs
                    nextPath = A.cons (Compared depth src dst) basePath
                in resolvedBody projection resolve defs' depth nextPath mode src dst
     else resolvedBody projection resolve defs depth path mode src dst

resolvedOwner :: Boolean -> Type -> Type
resolvedOwner repeated t = case t of
  TNamed _ _ as | repeated, Just a <- A.head as -> a.ty
  TIntersection _ | usesAnonThis t -> TNamed (-4) "#anon#this" []
  _ -> t

resolvedHasArgThis :: Type -> Boolean
resolvedHasArgThis = case _ of
  t@(TNamed _ _ args) | not (A.null args) -> usesReceiver t
  _ -> false

resolveProtectedWith :: Resolver -> Definitions -> Boolean -> Type -> Type
resolveProtectedWith resolve defs repeated t =
  let own = resolvedOwner repeated t
      sentinel = TNamed (-1) "#outer#this" []
      protect = replaceSingle "this" sentinel
      restore = replaceSingle "#outer#this" (TNamed (-1) "this" [])
      maskedDefs = case lookupDef "this" defs of
        Just entry -> Map.insert "#outer#this" entry defs
        Nothing -> Map.insert "#outer#this" (Parameter TUnknown) defs
      maskedT = case t of
        TNamed at name args -> TNamed at name (map (\a -> a { ty = protect a.ty }) args)
        _ -> t
  in restore (instantiateReceiver resolve maskedDefs (protect own) (resolve maskedDefs maskedT))

resolvedOrdinary :: RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> Type -> Type -> Boolean -> Boolean
resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated =
  let anonHit =
        if isAnonThisRef src && isAnonThisRef dst then findCompared raw target path
        else if isAnonThisRef src then findCompared raw dst path
        else if isAnonThisRef dst then findCompared src target path
        else Nothing
  in case anonHit of
    Just ancDepth -> markAssumedAt ancDepth true
    Nothing ->
      let expanded =
            if resolvedHasArgThis src then resolveProtectedWith resolve defs repeated src
            else instantiateReceiver resolve defs (resolvedOwner repeated src) raw
          covered = case src, target of
            TNamed _ _ _, TObject fields -> not (hasIndexOrComputedKey target fields) || indexCoverage resolve defs src expanded fields
            TIntersection _, TObject fields -> not (hasIndexOrComputedKey target fields) || indexCoverage resolve defs src expanded fields
            TNonNullUnknown, TObject fields -> not (hasIndexOrComputedKey target fields) || indexCoverage resolve defs src expanded fields
            _, _ -> true
          reqOpt = subtyping projection && isNominalObject defs src
      in case target of
        -- The union relation needs the original interface as well as
        -- its members to enforce an explicit dictionary index.
        TUnion arms | depth < 64 && requiresIndex defs 0 src ->
          compareAs projection resolve defs depth path viaMethod src (TUnion arms)
        TUnion arms | depth < 64 ->
          directMember src arms || relateWith reqOpt projection resolve defs depth path viaMethod expanded
            (TUnion (preferInstance resolve defs src arms))
        _ -> covered && ((sameTypeRef expanded target && sameRefTrue expanded) || relateWith reqOpt projection resolve defs depth path viaMethod expanded target)

isStringIndex :: Resolver -> Definitions -> Field -> Boolean
isStringIndex resolve defs f = case f.kind of
  IndexKey _ k -> indexAccepts (resolve defs k) TString
  _ -> false

resolvedBody :: Comparison
resolvedBody projection resolve defs depth path mode src dst =
  let repeated = not (A.null path) && growingReceiver path src dst
      target =
        if resolvedHasArgThis dst then resolveProtectedWith resolve defs repeated dst
        else
          let rd = resolve defs dst
          in case rd of
            TObject _ | objUsesRec rd -> instantiateReceiver resolve defs (resolvedOwner repeated dst) rd
            TIntersection _ -> instantiateReceiver resolve defs (resolvedOwner repeated dst) rd
            _ -> rd
      viaMethod = case target of
        TFunction _ _ _ | mode == Strict && projectedMethod resolve defs depth dst -> Method
        TIntersection _ | mode == Strict && projectedMethod resolve defs depth dst -> Method
        TIndexed _ _ _ | mode == Strict && projectedMethod resolve defs depth dst -> Method
        _ -> mode
      raw = resolve defs src
      resolveMember name = case projection of
        Project _ _ select _ _ -> select name
        _ -> resolve
      sequenceTarget = case target of
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        _ -> false
      isSequence = case _ of
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        _ -> false
      asArrayLike = case _ of
        TTuple { readonly: ro } ts ->
          let elem = tupleElement ts
          in if ro then TReadonlyArray elem else TArray elem
        TUnion parts -> union (map asArrayLike parts)
        other -> other
      index f = case f.kind of
        IndexKey _ _ -> true
        _ -> false
      -- Mapped types with an unresolved key require coverage in the
      -- opposite direction to their values. A finite constraint can also
      -- be witnessed by individually declared properties of the source.
      mappedTarget expected =
        let check = compareTypes projection resolve defs depth path
            domain = apparentWith resolve defs expected.keys
            finite (TUnion choices) = A.all finite choices
            finite (TLiteral _ _) = true
            finite (TUnique _ _) = true
            finite _ = false
        in case uniformSource unit of
          Just provided ->
            (check expected.keys provided.keys ||
              sameType provided.keys TString && check expected.keys TNumber) &&
            (expected.optional || not provided.optional) && check provided.value expected.value
          Nothing -> case raw of
            TObject fs | finite domain ->
              case project (resolve defs) (TObject (A.filter (not <<< index) fs)) domain of
                Just value -> check value expected.value
                Nothing -> false
            TObject fs -> A.any (\f -> case f.kind of
              IndexKey _ key | not (isStringIndex resolve defs f), check expected.keys key -> check f.ty expected.value
              _ -> false) fs
            _ -> resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated
      -- A write through a finite generic key must satisfy every
      -- possible member of the concrete object, including both sides
      -- of an intersection. Never replace a generic owner by its bound.
      writeFits base key =
        let expand = resolve defs
            check = compareTypes projection resolve defs (depth + 1) path
            concrete d _ | d >= 16 = false
            concrete _ (TObject _) = true
            concrete d (TIntersection parts) = A.all (concrete (d + 1) <<< expand) parts
            concrete _ _ = false
            accepts k = case expand k of
              TUnion choices -> not (A.null choices) && A.all accepts choices
              literal@(TLiteral _ _) -> case project expand base literal of
                Just value -> check src value
                Nothing -> false
              _ -> false
        in concrete 0 base && accepts (apparentWith resolve defs key)
      -- Two instantiations of the same generic alias retain their
      -- common mapping. An unrelated concrete string map only has an
      -- index signature and provides no evidence of required keys.
      uniformSource _ = case src, dst of
        TNamed _ left _, TNamed _ right _ | left == right ->
          Mapped.uniformIndex defs (resolve defs) src
        _, _ -> Mapped.genericIndex defs (resolve defs) raw
      -- Partial on a deferred parameter may resolve to the underlying
      -- parameter. Check the modifier before that information disappears.
      partial _ = case dst of
        TNamed _ "Partial" [arg] | isBuiltinDef defs "Partial" ->
          case resolve defs arg.ty of
            TNamed _ key [] | Just (Parameter _) <- lookupDef key defs -> true
            TConditional _ _ _ _ _ -> true
            TIntersection parts -> A.any (case _ of
              TNamed _ key [] | Just (Parameter _) <- lookupDef key defs -> true
              _ -> false) parts
            _ -> false
        _ -> case target of
          TMapped m -> mappedOptional m.optional false
          _ -> false
      isGenericIndexCandidate = case _ of
        TObject [{ kind: IndexKey _ _ }] -> true
        TMapped m | TNamed _ _ [] <- m.keys -> true
        _ -> false
  in case raw, target of
    TObject [], _ | not (subtyping projection) && partial unit -> true
    TNonPrimitive, _ | not (subtyping projection) && partial unit -> true
    -- In type assertions (`T as Mapped<T>`), a homomorphic mapped type over
    -- the same unsealed type parameter `T` overlaps with `T`.
    source@(TNamed _ sName []), TMapped m
      | comparing projection, inferred m.rename, TKeyOf (TNamed _ pName []) <- m.keys
      , sName == pName
      , Just (Parameter bound) <- lookupDef pName defs ->
        let bound' = if inferred bound then TUnknown else apparentWith resolve defs bound
            isUnsealedObject = inferred bound || sameType bound' TUnknown || sameType bound' TNonPrimitive || case resolve defs bound' of
              TObject fs -> not (A.any (isStringIndex resolve defs) fs)
              TIntersection _ -> case intersectFor resolve defs Nothing [bound'] of
                TObject fs -> not (A.any (isStringIndex resolve defs) fs)
                _ -> true
              _ -> false
            kParam = m.name
            defs' = Map.insert kParam (Parameter (TKeyOf source)) defs
            lhs = TIndexed (-1) source (TNamed (-1) kParam [])
        in isUnsealedObject
          || compareAs projection resolve defs' (depth + 1) path mode lhs m.value
          || compareAs projection resolve defs' (depth + 1) path mode m.value lhs
          || resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated
    -- Test a homomorphic map at an arbitrary key of its source. Its
    -- declared bound proves that X[P] is one of X[keyof X] while keeping
    -- P distinct from any individual, possibly unrelated property name.
    source@(TNamed _ name []), TMapped m
      | Just (Parameter _) <- lookupDef name defs
      , TKeyOf base <- m.keys, sameType source base
      , Mapped.filtersKeys resolve defs m, m.optional /= "-?" ->
        let fresh = "#mapped" <> show depth
            key = TNamed (-1) fresh []
            inner = Map.insert fresh (Parameter m.keys) defs
            value = substitute (Map.singleton m.name key) m.value
            check = compareTypes projection resolve inner (depth + 1) path
        in check (TIndexed m.at source key) value ||
          (case Mapped.indexValues defs (resolve defs) source of
            TUnknown -> false
            values -> check values value)
    TIntersection parts, TMapped m
      | inferred m.rename
      , (case resolve defs m.keys of
          TKeyOf base -> sameType raw base
          TUnion ks -> A.length ks == A.length parts && A.all (\part -> A.any (\k -> case k of
            TKeyOf base -> sameType part base
            _ -> false) ks) parts
          _ -> false)
      , A.all (\part -> compareTypes projection resolve defs (depth + 1) path part (TMapped (m { keys = TKeyOf part }))) parts -> true
    TMapped m1, TMapped m2
      | inferred m1.rename && inferred m2.rename
      , sameType (resolve defs m1.keys) (resolve defs m2.keys)
      , not (mappedOptional m1.optional false && not (mappedOptional m2.optional false)) ->
        let fresh = "#mapped" <> show depth
            key = TNamed (-1) fresh []
            inner = Map.insert fresh (Parameter m2.keys) defs
            v1 = substitute (Map.singleton m1.name key) m1.value
            v2 = substitute (Map.singleton m2.name key) m2.value
        in compareTypes projection resolve inner (depth + 1) path v1 v2
    _, _ | isGenericIndexCandidate target, Just expected <- Mapped.genericIndex defs (resolve defs) target ->
      mappedTarget expected
    _, TObject fields | not (A.null fields) && isGenericIndexCandidate raw && A.all index fields && A.any (isStringIndex resolve defs) fields
      , Just source <- Mapped.genericIndex defs (resolve defs) raw ->
        A.all (\f -> compareTypes projection resolve defs depth path
          (optional source.optional source.value) f.ty) fields
    _, TObject fields | not (A.null fields) && A.all index fields && A.any (isStringIndex resolve defs) fields
      , Just value <- Mapped.indexTemplate defs (resolve defs) src ->
        A.all (\f -> compareTypes projection resolve defs depth path value f.ty) fields
    _, _ | sequenceTarget, Just sequence <- Mapped.sequenceBound defs (resolve defs) src ->
      relate projection resolve defs depth path viaMethod sequence target
    _, _ | comparing projection, isSequence raw, Just sequence <- Mapped.sequenceBound defs (resolve defs) dst ->
      compareAs projection resolve defs (depth + 1) path mode raw (asArrayLike sequence)
    TMapped m, TObject fields | not (A.null fields) && A.all index fields ->
      let fresh = "#mapped" <> show depth
          key = TNamed (-1) fresh []
          inner = Map.insert fresh (Parameter m.keys) defs
          keyTy = if inferred m.rename then key else substitute (Map.singleton m.name key) m.rename
          valTy = optional (mappedOptional m.optional false) (substitute (Map.singleton m.name key) m.value)
          checkInner = compareTypes projection resolve inner (depth + 1) path
          fitsIndex f = case f.kind of
            IndexKey _ dom ->
              let domKey = if inferred m.rename then m.keys else keyTy
              in checkInner valTy f.ty &&
                (indexAccepts (resolve defs dom) TString || checkInner keyTy dom || checkInner dom domKey)
            _ -> false
      in A.all fitsIndex fields
         || (case Mapped.identitySource m of
               Just ownerType -> compareTypes projection resolve defs (depth + 1) path ownerType dst
               Nothing -> false)
         || resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated
    TMapped m, _ | Just ownerType <- Mapped.identitySource m ->
      compareTypes projection resolve defs (depth + 1) path ownerType dst || resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated
    -- A homomorphic mapped type over a constrained type parameter T extends C
    -- has base constraint M[T := C].
    TMapped m, _ | inferred m.rename, TKeyOf (TNamed _ pName []) <- m.keys
      , Just (Parameter bound) <- lookupDef pName defs, not (inferred bound) ->
        let bound' = apparentWith resolve defs bound
            reduced = resolve defs (substitute (Map.singleton pName bound') (TMapped m))
        in (case reduced of
              TMapped _ -> false
              _ -> compareAs projection resolve defs (depth + 1) path mode reduced dst) || resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated
    _, TMapped m | comparing projection, inferred m.rename, TKeyOf (TNamed _ pName []) <- m.keys
      , Just (Parameter bound) <- lookupDef pName defs ->
        let bound' = if inferred bound then TUnknown else apparentWith resolve defs bound
            reduced = if inferred bound then TMapped m else resolve defs (substitute (Map.singleton pName bound') (TMapped m))
            isUnsealedObject = inferred bound || sameType bound' TUnknown || sameType bound' TNonPrimitive || case resolve defs bound' of
              TObject fs -> not (A.any (isStringIndex resolve defs) fs)
              TIntersection _ -> case intersectFor resolve defs Nothing [bound'] of
                TObject fs -> not (A.any (isStringIndex resolve defs) fs)
                _ -> true
              _ -> false
            sameParamOverlap _ = case src of
              TNamed _ sName [] | sName == pName ->
                let kParam = m.name
                    defs' = Map.insert kParam (Parameter (TKeyOf src)) defs
                    lhs = TIndexed (-1) src (TNamed (-1) kParam [])
                in isUnsealedObject
                  || compareAs projection resolve defs' (depth + 1) path mode lhs m.value
                  || compareAs projection resolve defs' (depth + 1) path mode m.value lhs
              _ -> false
        in sameParamOverlap unit || (case reduced of
              TMapped _ -> false
              _ -> compareAs projection resolve defs (depth + 1) path mode src reduced) || resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated
    _, TIndexed _ base key@(TNamed _ name []) | Just (Parameter _) <- lookupDef name defs ->
      resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated || writeFits (resolve defs base) key
    -- A weak target must see whether the source has any other
    -- concrete members, even when the requested name is absent.
    TIntersection parts, TObject [f] | isNamed f && not f.optional
      , Just groups <- intersectionGroups (resolveMember f.name) defs parts
      , Just selected <- traverse (focusedFields (resolvedOwner repeated src) (Just f.name)) groups ->
        compareTypes projection resolve defs depth path (TObject (foldl mergeField [] (A.concat selected))) target ||
          contradictory resolve defs groups
    -- An inhabited intersection of plain object shapes cannot be a literal.
    -- A declared interface can never become 'never' via discriminant clash.
    TIntersection parts, TLiteral _ _
      | (case src of
           TNamed _ n _ | Just (AliasBody _ _ _ _ true) <- lookupDef n defs -> false
           _ -> true)
      , Just groups <- intersectionGroups resolve defs parts
      , Just _ <- traverse (focusedFields (resolvedOwner repeated src) Nothing) groups -> contradictory resolve defs groups
    TIntersection _, TLiteral _ _
      | (case src of
           TNamed _ n _ | Just (AliasBody _ _ _ _ true) <- lookupDef n defs -> true
           _ -> false) -> false
    -- {} removes nullish values but does not make a primitive an object.
    -- Check the combined bound before accepting an empty constituent.
    TIntersection parts, TObject _ | Just bound <- primitiveBound resolve defs parts ->
      compareAs projection resolve defs depth path mode bound target
    TIntersection parts, TNonPrimitive | Just bound <- primitiveBound resolve defs parts ->
      compareAs projection resolve defs depth path mode bound target
    -- The constraint of T alone can be wider than T & U. Compare the
    -- combined bound first so T extends 1 | 2 cannot make T & 1 overlap 2.
    TIntersection parts, _ | comparing projection && primitiveResult target
      , Just bound <- comparisonBound resolve defs parts ->
        let overlaps = compareAs projection resolve defs depth path mode
        in overlaps bound target || overlaps target bound
    TIntersection parts, _ -> resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated || case src of
      TNamed _ n _ | Just (AliasBody _ _ _ _ true) <- lookupDef n defs -> false
      _ ->
        let checkInter _ = case intersectionGroups resolve defs parts of
              Just groups -> contradictory resolve defs groups
              Nothing -> case primitiveBound resolve defs parts of
                Just bound -> compareAs projection resolve defs depth path mode bound target
                _ -> false
        in case projection of
             Project _ _ _ _ _ -> checkInter unit
             DirectCustom -> checkInter unit
             _ -> case reuseDefMemberResolutionWithR 7 defs "" raw { resolve, parts } checkIntersectionRoot of
               TNever -> true
               TObject _ -> false
               _ -> case primitiveBound resolve defs parts of
                 Just bound -> compareAs projection resolve defs depth path mode bound target
                 _ -> false
    _, _ -> resolvedOrdinary projection resolve defs depth path viaMethod src dst raw target repeated

compareTypes :: RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> Type -> Type -> Boolean
compareTypes projection resolve defs depth path = compareAs projection resolve defs depth path Strict

-- A mapped type over an unresolved parameter has no concrete fields
-- yet. Preserve optionality before resolving the utilities to that
-- parameter. The outermost optionality modifier wins.
optionality :: Definitions -> Type -> Maybe { key :: String, mode :: Int }
optionality defs = view 0
  where
  view mode = case _ of
    TNamed _ key [] | Just (Parameter _) <- lookupDef key defs -> Just { key, mode }
    TNamed _ name [arg] | isBuiltinDef defs name -> case name of
      "Readonly" -> view mode arg.ty
      "Partial" -> view (if mode == 0 then -1 else mode) arg.ty
      "Required" -> view (if mode == 0 then 1 else mode) arg.ty
      _ -> Nothing
    _ -> Nothing

optionalityConflict :: Definitions -> Type -> Type -> Boolean
optionalityConflict defs src dst = case optionality defs src, optionality defs dst of
  Just a, Just b -> a.key == b.key && a.mode < b.mode
  _, _ -> false

-- Reading through Partial adds undefined. A non-nullish intersection
-- removes that possibility, so the original indexed value is valid.
narrowedRead :: Definitions -> Array Type -> Type -> Type -> Boolean
narrowedRead defs parts owner key = A.any excludesUndefined parts && A.any matches parts
  where
  matches = case _ of
    TIndexed _ obj index | sameType index key
      , Just a <- optionality defs obj, Just b <- optionality defs owner ->
        a.key == b.key && a.mode == -1 && b.mode == 0
    _ -> false
  excludesUndefined = case _ of
    TUnion arms -> A.all excludesUndefined arms
    TIntersection arms -> A.any excludesUndefined arms
    TObject _ -> true
    TNonPrimitive -> true
    TNumber -> true
    TBigInt -> true
    TBoolean -> true
    TSymbol -> true
    TString -> true
    TNull -> true
    TLiteral _ base -> excludesUndefined base
    _ -> false

applied :: Type -> Boolean
applied (TNamed _ _ args) = not (A.null args)
applied _ = false

-- Each new pair of closed declarations advances through a finite
-- graph. An exact revisit ends the branch. Apply the expansion budget
-- only to the intervening instantiations and anonymous member types.
withinBudget :: Definitions -> Int -> RelationPath -> Boolean
withinBudget defs depth path = markAssumed (A.any check path)
  where
  check = case _ of
    Compared start (TNamed _ x []) (TNamed _ y [])
      | depth - start <= 64
      , Just (AliasBody [] _ _ _ _) <- lookupDef x defs
      , Just (AliasBody [] _ _ _ _) <- lookupDef y defs -> true
    _ -> false

-- TypeScript stops descending into structured relations at one
-- hundred nested levels. A pending branch remains provisionally
-- compatible, while primitive mismatches and siblings still count.
structured :: Type -> Boolean
structured = case _ of
  TNamed _ _ _ -> true
  TObject _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TTuple _ _ -> true
  TFunction _ _ _ -> true
  TUnion _ -> true
  TIntersection _ -> true
  _ -> false

evalEmptyPathRelation :: Resolver -> Definitions -> Int -> Type -> Type -> Boolean
evalEmptyPathRelation resolve defs flags src dst =
  evalSubPathRelation resolve [] defs flags src dst

evalSubPathRelation :: Resolver -> RelationPath -> Definitions -> Int -> Type -> Type -> Boolean
evalSubPathRelation resolve path defs flags src dst =
  let projection
        | flags >= 4096 = Subtype
        | flags >= 2048 = DirectCustom
        | flags >= 1024 = Comparable
        | otherwise = Direct
      rem1
        | flags >= 4096 = flags - 4096
        | flags >= 2048 = flags - 2048
        | flags >= 1024 = flags - 1024
        | otherwise = flags
      mode
        | rem1 >= 768 = StrictParam
        | rem1 >= 512 = Callback
        | rem1 >= 256 = Method
        | otherwise = Strict
      depth
        | rem1 >= 768 = rem1 - 768
        | rem1 >= 512 = rem1 - 512
        | rem1 >= 256 = rem1 - 256
        | otherwise = rem1
  in compareAsCore projection resolve defs depth path mode src dst

evalSubScopedRelation :: RelationMode -> Resolver -> RelationPath -> Definitions -> Int -> Type -> Type -> Boolean
evalSubScopedRelation projection resolve path defs flags src dst =
  let rem1 = mod flags 2048
      mode
        | rem1 >= 768 = StrictParam
        | rem1 >= 512 = Callback
        | rem1 >= 256 = Method
        | otherwise = Strict
      depth
        | rem1 >= 768 = rem1 - 768
        | rem1 >= 512 = rem1 - 512
        | rem1 >= 256 = rem1 - 256
        | otherwise = rem1
  in compareAsCore projection resolve defs depth path mode src dst

sameRefTrue :: Type -> Boolean
sameRefTrue = case _ of
  TNamed _ _ _ -> true
  TObject _ -> true
  TFunction _ _ _ -> true
  TUnion _ -> true
  TIntersection _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TTuple _ _ -> true
  TLiteral _ _ -> true
  TTemplate _ _ -> true
  TUnique _ _ -> true
  TEnumMember _ _ _ _ -> true
  TString -> true
  TNumber -> true
  TBigInt -> true
  TBoolean -> true
  TNull -> true
  TUndefined -> true
  TVoid -> true
  TSymbol -> true
  TNonPrimitive -> true
  TAny -> true
  TUnknown -> true
  TNever -> true
  TNonNullUnknown -> true
  _ -> false

trivialTrueAtom :: Type -> Type -> Boolean
trivialTrueAtom src dst = case src, dst of
  _, TInfer -> true
  _, TAny -> true
  _, TUnknown -> true
  TNever, _ -> true
  TUndefined, TVoid -> true
  TUndefined, TUndefined -> true
  TNull, TNull -> true
  TVoid, TVoid -> true
  TLiteral a TString, TLiteral b TString | sameCooked a b -> true
  TLiteral a TBoolean, TLiteral b TBoolean | a == b -> true
  TLiteral _ base, _ | primitiveMatch base dst -> true
  TEnumMember a k1 _ _, TEnumMember b k2 _ _ | a == b && k1 == k2 -> true
  TUnique a n1, TUnique b n2 | a == b && n1 == n2 -> true
  _, _ | primitiveMatch src dst -> true
  TObject _, TNonPrimitive -> true
  TFunction _ _ _, TNonPrimitive -> true
  TArray _, TNonPrimitive -> true
  TReadonlyArray _, TNonPrimitive -> true
  TTuple _ _, TNonPrimitive -> true
  TMapped _, TNonPrimitive -> true
  _, TObject [] | isNonUndefinedAtom src && not (case src of
    TNull -> true
    _ -> false) -> true
  TNamed i x as, TNamed j y bs
    | (i == -2) == (j == -2) && x == y && A.length as == A.length bs && allZip (\a b -> exactSame 0 a.ty b.ty) as bs -> true
  _, _ -> false

trivialTrueNonUnion :: Type -> Type -> Boolean
trivialTrueNonUnion src dst
  | trivialTrueAtom src dst = true
  | TUnion arms <- dst, not (A.null arms) = case src of
      TUndefined -> A.any (\a -> case a of
        TUndefined -> true
        TVoid -> true
        _ -> false) arms
      TNull -> A.any (\a -> case a of
        TNull -> true
        _ -> false) arms
      _ | sameRefTrue src && A.length arms <= 16 ->
        A.any (\a -> sameTypeRef src a || trivialTrueAtom src a) arms
      _ -> false
  | otherwise = false

trivialTrue :: Type -> Type -> Boolean
trivialTrue src dst
  | trivialTrueNonUnion src dst = true
  | TUnion xs <- src, not (A.null xs) && A.length xs <= 4 =
      A.all (\x -> trivialTrueNonUnion x dst) xs
  | otherwise = false

cacheableType :: Type -> Boolean
cacheableType = case _ of
  TNamed _ _ _ -> true
  TObject _ -> true
  TFunction _ _ _ -> true
  TUnion _ -> true
  TIntersection _ -> true
  TConditional _ _ _ _ _ -> true
  TMapped _ -> true
  TIndexed _ _ _ -> true
  TQuery _ _ _ -> true
  TInstantiation _ _ -> true
  _ -> false

cacheableSub :: Type -> Type -> Boolean
cacheableSub src dst = case src, dst of
  TNamed _ _ _, dst' -> cacheableType dst'
  src', TNamed _ _ _ -> cacheableType src'
  TObject _, TObject _ -> true
  TIntersection _, _ -> true
  _, TIntersection _ -> true
  TUnion _, _ -> true
  _, TUnion _ -> true
  TConditional _ _ _ _ _, _ -> true
  _, TConditional _ _ _ _ _ -> true
  TMapped _, _ -> true
  _, TMapped _ -> true
  _, _ -> false

trivialFalse :: Type -> Type -> Boolean
trivialFalse src dst = case src of
  TUnion sArms | not (A.null sArms) && A.length sArms <= 4 ->
    trivialFalseSrcUnion sArms dst 0 (A.length sArms) false
  _ -> trivialFalseDst src dst
  where
  trivialFalseDst s d = case d of
    TUnion arms | not (A.null arms) && A.length arms <= 4 && canBeTrivialFalseSrc s ->
      allTrivialFalseDst s arms 0 (A.length arms)
    _ -> trivialFalseAtom s d
  allTrivialFalseDst s arms i n
    | i >= n = true
    | otherwise = case A.index arms i of
        Just a -> trivialFalseAtom s a && allTrivialFalseDst s arms (i + 1) n
        Nothing -> true
  trivialFalseSrcUnion arms d i n foundFalse
    | i >= n = foundFalse
    | otherwise = case A.index arms i of
        Just a ->
          if not (canBeTrivialFalseSrc a) then false
          else trivialFalseSrcUnion arms d (i + 1) n (foundFalse || trivialFalseDst a d)
        Nothing -> foundFalse
  canBeTrivialFalseSrc = case _ of
    TNull -> true
    TUndefined -> true
    TVoid -> true
    TObject _ -> true
    TFunction _ _ _ -> true
    TArray _ -> true
    TReadonlyArray _ -> true
    TTuple _ _ -> true
    TNonPrimitive -> true
    TNonNullUnknown -> true
    TString -> true
    TNumber -> true
    TBigInt -> true
    TBoolean -> true
    TSymbol -> true
    TLiteral _ _ -> true
    _ -> false

trivialFalseAtom :: Type -> Type -> Boolean
trivialFalseAtom src dst = case src, dst of
  TNull, TObject _ -> true
  TNull, TFunction _ _ _ -> true
  TNull, TArray _ -> true
  TNull, TReadonlyArray _ -> true
  TNull, TTuple _ _ -> true
  TNull, TString -> true
  TNull, TNumber -> true
  TNull, TBigInt -> true
  TNull, TBoolean -> true
  TNull, TSymbol -> true
  TNull, TLiteral _ b -> isPrimLitBase b
  TNull, TEnumMember _ _ _ _ -> true
  TNull, TUnique _ _ -> true
  TNull, TTemplate _ _ -> true
  TNull, TNonPrimitive -> true
  TNull, TNonNullUnknown -> true
  TNull, TUndefined -> true
  TNull, TVoid -> true
  TNull, TNever -> true
  TUndefined, TObject _ -> true
  TUndefined, TFunction _ _ _ -> true
  TUndefined, TArray _ -> true
  TUndefined, TReadonlyArray _ -> true
  TUndefined, TTuple _ _ -> true
  TUndefined, TString -> true
  TUndefined, TNumber -> true
  TUndefined, TBigInt -> true
  TUndefined, TBoolean -> true
  TUndefined, TSymbol -> true
  TUndefined, TLiteral _ b -> isPrimLitBase b
  TUndefined, TEnumMember _ _ _ _ -> true
  TUndefined, TUnique _ _ -> true
  TUndefined, TTemplate _ _ -> true
  TUndefined, TNonPrimitive -> true
  TUndefined, TNonNullUnknown -> true
  TUndefined, TNull -> true
  TUndefined, TNever -> true
  TVoid, TObject _ -> true
  TVoid, TFunction _ _ _ -> true
  TVoid, TArray _ -> true
  TVoid, TReadonlyArray _ -> true
  TVoid, TTuple _ _ -> true
  TVoid, TString -> true
  TVoid, TNumber -> true
  TVoid, TBigInt -> true
  TVoid, TBoolean -> true
  TVoid, TSymbol -> true
  TVoid, TLiteral _ b -> isPrimLitBase b
  TVoid, TEnumMember _ _ _ _ -> true
  TVoid, TUnique _ _ -> true
  TVoid, TTemplate _ _ -> true
  TVoid, TNonPrimitive -> true
  TVoid, TNonNullUnknown -> true
  TVoid, TNull -> true
  TVoid, TNever -> true
  TObject _, d -> nonObjectAtom d
  TFunction _ _ _, d -> nonObjectAtom d || isSeqAtom d
  TArray _, d -> nonObjectAtom d || isFnAtom d
  TReadonlyArray _, d -> nonObjectAtom d || isFnAtom d
  TTuple _ _, d -> nonObjectAtom d || isFnAtom d
  TNonPrimitive, d -> nonObjectAtom d
  TNonNullUnknown, TNull -> true
  TNonNullUnknown, TUndefined -> true
  TNonNullUnknown, TVoid -> true
  TNonNullUnknown, TNever -> true
  TString, d -> disjointPrimAtom TString d
  TNumber, d -> disjointPrimAtom TNumber d
  TBigInt, d -> disjointPrimAtom TBigInt d
  TBoolean, d -> disjointPrimAtom TBoolean d
  TSymbol, d -> disjointPrimAtom TSymbol d
  TLiteral a TString, TLiteral b TString -> not (sameCooked a b)
  TLiteral a TBoolean, TLiteral b TBoolean -> a /= b
  TLiteral _ base, d | isPrimLitBase base -> disjointPrimAtom base d
  _, _ -> false
  where
  isPrimLitBase = case _ of
    TString -> true
    TNumber -> true
    TBigInt -> true
    TBoolean -> true
    _ -> false
  nonObjectAtom = case _ of
    TNull -> true
    TUndefined -> true
    TVoid -> true
    TNever -> true
    TString -> true
    TNumber -> true
    TBigInt -> true
    TBoolean -> true
    TSymbol -> true
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TUnique _ _ -> true
    TTemplate _ _ -> true
    _ -> false
  isSeqAtom = case _ of
    TArray _ -> true
    TReadonlyArray _ -> true
    TTuple _ _ -> true
    _ -> false
  isFnAtom = case _ of
    TFunction _ _ _ -> true
    _ -> false
  disjointPrimAtom base = case _ of
    TNull -> true
    TUndefined -> true
    TVoid -> true
    TNever -> true
    TNonPrimitive -> true
    TFunction _ _ _ -> true
    TArray _ -> true
    TReadonlyArray _ -> true
    TTuple _ _ -> true
    TString -> not (primitiveMatch base TString)
    TNumber -> not (primitiveMatch base TNumber)
    TBigInt -> not (primitiveMatch base TBigInt)
    TBoolean -> not (primitiveMatch base TBoolean)
    TSymbol -> not (primitiveMatch base TSymbol)
    _ -> false

normalizeMode :: Definitions -> SignatureMode -> Type -> SignatureMode
normalizeMode defs mode dst = case mode of
  StrictParam -> case dst of
    TIndexed _ _ _ -> StrictParam
    TNamed _ nm _ -> case lookupDefPeek nm defs of
      Just (AliasBody _ (TIndexed _ _ _) _ _ _) -> StrictParam
      Just (AliasBody _ (TNamed _ _ _) _ _ _) -> StrictParam
      _ -> Strict
    _ -> Strict
  Method -> case dst of
    TObject _ -> Strict
    TArray _ -> Strict
    TReadonlyArray _ -> Strict
    TTuple _ _ -> Strict
    _ -> Method
  Callback -> case dst of
    TObject _ -> Strict
    TArray _ -> Strict
    TReadonlyArray _ -> Strict
    TTuple _ _ -> Strict
    _ -> Callback
  Strict -> Strict

compareAs :: Comparison
compareAs projection resolve defs depth path mode src dst
  | depth <= 64 && sameTypeRef src dst && sameRefTrue src = true
  | depth < 62 && trivialTrue src dst = true
  | depth < 40 && not (comparing projection) && trivialFalse src dst = false
  | depth <= 48 && (cacheableType src || cacheableType dst) =
      let effMode = case mode of
            Strict -> Strict
            _ -> normalizeMode defs mode dst
          modeBits = case effMode of
            Strict -> 0
            Method -> 256
            Callback -> 512
            StrictParam -> 768
      in if A.null path then
           case projection of
             Project condDepth condPath _ (Just evalFn) _ | condDepth >= 0 && condDepth < 64 ->
               reuseDefScopedRelation defs (condDepth * 2048 + modeBits + depth) condPath src dst evalFn
             Project _ _ _ _ _ -> compareAsCore projection resolve defs depth path effMode src dst
             _ ->
               let projBits = case projection of
                     Subtype -> 4096
                     DirectCustom -> 2048
                     Comparable -> 1024
                     _ -> 0
               in reuseDefRelation defs (projBits + modeBits + depth) src dst resolve evalEmptyPathRelation
         else if growingReceiver path src dst || not (cacheableSub src dst) then
           compareAsCore projection resolve defs depth path effMode src dst
         else
           case projection of
             Project condDepth condPath _ (Just _) _ | condDepth >= 0 && condDepth < 64 ->
               reuseDefSubScopedRelation defs (condDepth * 2048 + modeBits + depth) condPath src dst projection resolve path evalSubScopedRelation
             Project _ _ _ _ _ -> compareAsCore projection resolve defs depth path effMode src dst
             _ ->
               let projBits = case projection of
                     Subtype -> 4096
                     DirectCustom -> 2048
                     Comparable -> 1024
                     _ -> 0
               in reuseDefSubRelation defs (projBits + modeBits + depth) src dst resolve path evalSubPathRelation
  | otherwise =
      let effMode = case mode of
            Strict -> Strict
            _ -> normalizeMode defs mode dst
      in compareAsCore projection resolve defs depth path effMode src dst

hasAnyIndexedLiteralWalk :: Int -> Type -> Boolean
hasAnyIndexedLiteralWalk d _ | d >= 4 = false
hasAnyIndexedLiteralWalk d t = case t of
  TIndexed _ _ (TLiteral _ TString) -> true
  TUnion ts -> A.any (hasAnyIndexedLiteralWalk (d + 1)) ts
  TTuple _ ts -> A.any (hasAnyIndexedLiteralWalk (d + 1)) ts
  TSlot _ _ _ _ inner -> hasAnyIndexedLiteralWalk (d + 1) inner
  TNamed _ _ as -> not (A.null as) && A.any (hasAnyIndexedLiteralWalk (d + 1) <<< _.ty) as
  _ -> false

hasAnyIndexedLiteralRoot :: Type -> Boolean
hasAnyIndexedLiteralRoot = hasAnyIndexedLiteralWalk 0

isNonIndexedLeafArg :: Type -> Boolean
isNonIndexedLeafArg = case _ of
  TString -> true
  TNumber -> true
  TBoolean -> true
  TVoid -> true
  TNull -> true
  TUndefined -> true
  TAny -> true
  TUnknown -> true
  TNever -> true
  TSymbol -> true
  TBigInt -> true
  TInfer -> true
  TLiteral _ _ -> true
  TObject _ -> true
  TFunction _ _ _ -> true
  TArray _ -> true
  TReadonlyArray _ -> true
  TNamed _ _ [] -> true
  _ -> false

hasAnyIndexedLiteral :: Type -> Boolean
hasAnyIndexedLiteral = case _ of
  TNamed _ _ [] -> false
  TNamed _ _ [a] | isNonIndexedLeafArg a.ty -> false
  TNamed _ _ [a, b] | isNonIndexedLeafArg a.ty && isNonIndexedLeafArg b.ty -> false
  ty@(TNamed _ _ _) -> reuseTypeFlag 6 ty hasAnyIndexedLiteralRoot
  _ -> false

simplifyNamedArgs :: Resolver -> Definitions -> Type -> Type
simplifyNamedArgs resolve defs = case _ of
  ty@(TNamed at name args) | not (A.null args) && hasAnyIndexedLiteral ty && A.any (hasConcreteIndex 0 <<< _.ty) args ->
    TNamed at name (map (\a -> a { ty = simplifyArg 0 a.ty }) args)
  t -> t
  where
  isConcreteOwner = case _ of
    TObject _ -> true
    TNamed pos n [] | pos == -2 || isBuiltinDef defs n -> true
    TNamed _ n _ -> case lookupDef n defs of
      Just (AliasBody _ _ _ _ _) -> true
      _ -> false
    TIndexed _ o (TLiteral _ TString) -> isConcreteOwner o
    TIntersection ps -> A.any isConcreteOwner ps
    _ -> false
  hasConcreteIndex d _ | d >= 3 = false
  hasConcreteIndex d t = case t of
    TIndexed _ o (TLiteral _ TString) -> isConcreteOwner o
    TUnion ts -> A.any (hasConcreteIndex (d + 1)) ts
    TTuple _ ts -> A.any (hasConcreteIndex (d + 1)) ts
    TSlot _ _ _ _ inner -> hasConcreteIndex (d + 1) inner
    TNamed _ _ as -> not (A.null as) && A.any (hasConcreteIndex (d + 1) <<< _.ty) as
    _ -> false
  simplifyArg d t | d >= 3 = t
  simplifyArg d t = case t of
    TIndexed _ o k@(TLiteral _ TString) | isConcreteOwner o -> case project (resolve defs) (resolve defs o) k of
      Just item@(TNamed _ _ _) -> item
      _ -> resolve defs t
    TUnion ts | A.any (hasConcreteIndex (d + 1)) ts -> union (map (simplifyArg (d + 1)) ts)
    TTuple ro ts | A.any (hasConcreteIndex (d + 1)) ts -> TTuple ro (map (simplifyArg (d + 1)) ts)
    TSlot at lbl opt sp inner | hasConcreteIndex (d + 1) inner -> TSlot at lbl opt sp (simplifyArg (d + 1) inner)
    TNamed at nm as | not (A.null as) && A.any (hasConcreteIndex (d + 1) <<< _.ty) as ->
      TNamed at nm (map (\a -> a { ty = simplifyArg (d + 1) a.ty }) as)
    _ -> t

-- Extract the domain and template of a mapped type (or built-in `Record<K, V>`)
-- eligible for comparison against a target type parameter.
mappedForParam :: Definitions -> Type -> Maybe { param :: String, keys :: Type, value :: Type }
mappedForParam defs = go 0
  where
  go depth ty
    | depth >= 8 = Nothing
    | otherwise = case ty of
        TMapped m | inferred m.rename && not (mappedOptional m.optional false) ->
          Just { param: m.name, keys: m.keys, value: m.value }
        TNamed _ "Record" [k, v] | isBuiltinDef defs "Record" ->
          Just { param: "", keys: k.ty, value: v.ty }
        TNamed _ name args
          | Just (AliasBody ps body _ _ false) <- lookupDef name defs
          , A.length args <= A.length ps && A.length args >= minimumArity ps ->
            case body of
              TMapped m | inferred m.rename && not (mappedOptional m.optional false) ->
                let sub = instantiate ps (map _.ty args)
                    keys' = if Map.isEmpty sub then m.keys else substitute sub m.keys
                    val' = if Map.isEmpty sub then m.value else substitute (Map.delete m.name sub) m.value
                in Just { param: m.name, keys: keys', value: val' }
              TNamed _ _ _ ->
                let sub = instantiate ps (map _.ty args)
                in go (depth + 1) (if Map.isEmpty sub then body else substitute sub body)
              _ -> Nothing
        _ -> Nothing

requiredArgWith :: Definitions -> Maybe Definition -> String -> Array { at :: Int, ty :: Type } -> Maybe Type
requiredArgWith defs dx name args
  | name == "Required", [arg] <- args, isBuiltinDef defs "Required" = Just arg.ty
  | Just (AliasBody ps body@(TNamed _ _ _) _ _ false) <- dx
  , A.length args <= A.length ps && A.length args >= minimumArity ps =
      let sub = instantiate ps (map _.ty args)
      in requiredArg defs (if Map.isEmpty sub then body else substitute sub body)
  | otherwise = Nothing

mappedForParamWith :: Definitions -> Maybe Definition -> String -> Array { at :: Int, ty :: Type } -> Maybe { param :: String, keys :: Type, value :: Type }
mappedForParamWith defs dx name args
  | name == "Record", [k, v] <- args, isBuiltinDef defs "Record" =
      Just { param: "", keys: k.ty, value: v.ty }
  | Just (AliasBody ps body _ _ false) <- dx
  , A.length args <= A.length ps && A.length args >= minimumArity ps =
      case body of
        TMapped m | inferred m.rename && not (mappedOptional m.optional false) ->
          let sub = instantiate ps (map _.ty args)
              keys' = if Map.isEmpty sub then m.keys else substitute sub m.keys
              val' = if Map.isEmpty sub then m.value else substitute (Map.delete m.name sub) m.value
          in Just { param: m.name, keys: keys', value: val' }
        TNamed _ _ _ ->
          let sub = instantiate ps (map _.ty args)
          in mappedForParam defs (if Map.isEmpty sub then body else substitute sub body)
        _ -> Nothing
  | otherwise = Nothing

checkRequiredPartitionTarget :: RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> Type -> Boolean
checkRequiredPartitionTarget projection resolve defs depth path mode src dst reqArg =
  let checkRequiredPartition _ = case resolve defs reqArg of
        TIntersection parts | Just ys <- case resolve defs dst of
            TObject fs -> Just fs
            TIntersection ds -> case intersectWith resolve defs ds of
              TObject fs -> Just fs
              _ -> Nothing
            _ -> Nothing
          , not (A.null ys) ->
            let excludeDomain kTy = case kTy of
                  TNamed _ "Exclude" [d, ex] | isBuiltinDef defs "Exclude" -> Just { dom: d.ty, excl: ex.ty }
                  TConditional "@element" d ex TNever (TNamed _ "@element" []) -> Just { dom: d, excl: ex }
                  _ -> Nothing
                findMapPart p = case resolve defs p of
                  TMapped m | inferred m.rename, Just ex <- excludeDomain m.keys -> Just { m, dom: ex.dom, excl: ex.excl }
                  _ -> Nothing
                stripUndef ty = case resolve defs ty of
                  TUndefined -> TNever
                  TUnion ts -> union (map stripUndef ts)
                  other -> other
            in case A.findMap findMapPart parts of
              Just mp ->
                let otherParts = A.filter (\p -> case findMapPart p of
                      Just _ -> false
                      Nothing -> true) parts
                    checkField f
                      | not (isNamed f) = false
                      | otherwise =
                        let kf = TLiteral (show f.name) TString
                            expected = optional f.optional f.ty
                            inDom = compareTypes Direct resolve defs (depth + 1) path kf mp.dom
                            mappedVal = stripUndef (substitute (Map.singleton mp.m.name kf) mp.m.value)
                            mappedOk = compareAs Direct resolve defs (depth + 1) path (methodTarget f.kind) mappedVal expected
                            otherOk u =
                              let uApp = apparentWith resolve defs u
                              in case uApp of
                                TObject ufs -> case fieldNamed f.name ufs of
                                  Just uf ->
                                    let uVal = stripUndef uf.ty
                                    in compareAs Direct resolve defs (depth + 1) path (methodTarget f.kind) uVal expected
                                  Nothing -> case resolve defs u of
                                    TObject _ -> true
                                    _ -> false
                                _ -> case project (resolve defs) uApp kf of
                                  Just ut -> compareAs Direct resolve defs (depth + 1) path (methodTarget f.kind) (stripUndef ut) expected
                                  Nothing -> false
                            definiteInExcl = case resolve defs mp.excl of
                              TLiteral raw TString -> unquote raw == f.name
                              TUnion ks -> A.any (\k -> case resolve defs k of
                                TLiteral raw TString -> unquote raw == f.name
                                _ -> false) ks
                              TKeyOf u -> case apparentWith resolve defs u of
                                TObject ufs -> case fieldNamed f.name ufs of
                                  Just uf -> not uf.optional
                                  Nothing -> false
                                _ -> false
                              _ -> false
                            inExcl = definiteInExcl || case mp.excl of
                              TKeyOf _ -> true
                              _ -> compareTypes Direct resolve defs (depth + 1) path kf mp.excl
                            hasInOther = A.any (\u -> case apparentWith resolve defs u of
                              TObject ufs -> not (isNothing (fieldNamed f.name ufs))
                              _ -> false) otherParts
                            fromOther = not (A.null otherParts) && A.all otherOk otherParts
                        in if definiteInExcl then
                             fromOther && hasInOther
                           else if inExcl then
                             (not inDom || mappedOk) && fromOther && (inDom || hasInOther)
                           else inDom && mappedOk
                in A.all checkField ys
              Nothing -> false
        _ -> false
  in checkRequiredPartition unit || resolved projection resolve defs (depth + 1) path mode src dst

checkMappedParamTarget :: RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> { param :: String, keys :: Type, value :: Type } -> Boolean
checkMappedParamTarget projection resolve defs depth path mode src dst m =
  let checkKey =
        let okDirect = compareAs projection resolve defs (depth + 1) path mode (TKeyOf dst) m.keys
            okComp = comparing projection &&
                     compareAs projection resolve defs (depth + 1) path mode m.keys (TKeyOf dst)
        in okDirect || okComp
      checkVal =
        let pName = "#mp" <> show depth
            defs' = Map.insert pName (Parameter m.keys) defs
            val = if m.param == "" then m.value
                  else substitute (Map.singleton m.param (TNamed (-1) pName [])) m.value
        in compareAs projection resolve defs' (depth + 1) path mode val (TIndexed (-1) dst (TNamed (-1) pName []))
  in (checkKey && checkVal) || resolved projection resolve defs (depth + 1) path mode src dst

requiredArg :: Definitions -> Type -> Maybe Type
requiredArg defs = go 0
  where
  go depth ty
    | depth >= 8 = Nothing
    | otherwise = case ty of
        TNamed _ "Required" [arg] | isBuiltinDef defs "Required" -> Just arg.ty
        TNamed _ aliasName aliasArgs
          | Just (AliasBody ps body@(TNamed _ _ _) _ _ false) <- lookupDef aliasName defs
          , A.length aliasArgs <= A.length ps && A.length aliasArgs >= minimumArity ps ->
            let sub = instantiate ps (map _.ty aliasArgs)
            in go (depth + 1) (if Map.isEmpty sub then body else substitute sub body)
        _ -> Nothing

reduceGroundConds :: Resolver -> Definitions -> Int -> RelationPath -> Type -> Type -> Maybe { src :: Type, dst :: Type }
reduceGroundConds resolve defs depth path src dst =
  let isCond = case _ of
        TConditional "" _ _ _ _ -> true
        _ -> false
  in if not (isCond src) && not (isCond dst) then Nothing
     else
       let isGroundPrim = case _ of
             TLiteral _ _ -> true
             TBoolean -> true
             TString -> true
             TNumber -> true
             TBigInt -> true
             TSymbol -> true
             TUndefined -> true
             TNull -> true
             TVoid -> true
             TNever -> true
             TUnion ts -> A.all isGroundPrim ts
             _ -> false
           isNamedBranch = case _ of
             TNamed _ _ _ -> true
             _ -> false
           isConcreteLeaf t = isGroundPrim t || case t of
             TNamed pos n [] -> pos == -2 || isBuiltinDef defs n || case lookupDef n defs of
               Just (AliasBody [] _ _ _ _) -> true
               _ -> false
             TFunction [] ps ret -> A.all (isConcreteLeaf <<< _.ty) ps && isConcreteLeaf ret
             _ -> false
           step = case _ of
             TConditional "" probe test yes no | not (hasInference test) ->
               let p' = resolve defs probe
                   t' = resolve defs test
               in if isGroundPrim p' && isGroundPrim t' then
                    Just (if compareTypes Direct resolve defs depth path p' t' then yes else no)
                  else if (isNamedBranch yes || isNamedBranch no) && not (isAny p')
                    && isConcreteLeaf probe && isConcreteLeaf test then
                    Just (if compareTypes Direct resolve defs depth path p' t' then yes else no)
                  else Nothing
             _ -> Nothing
       in case step src, step dst of
            Just s', Just d' -> Just { src: s', dst: d' }
            Just s', Nothing -> Just { src: s', dst }
            Nothing, Just d' -> Just { src, dst: d' }
            Nothing, Nothing -> Nothing

compareAsCore :: Comparison
compareAsCore projection resolve defs depth path mode src0 dst0
  | depth >= 40 && not (markNearLimit true) = false
  | depth > 64 && not (withinBudget defs depth path) = false
  | depth >= 100 && structured src0 && structured dst0 = markAssumed true
  | depth > 100 = false
  | otherwise =
      let src = if depth < 32 then simplifyNamedArgs resolve defs src0 else src0
          dst = if depth < 32 then simplifyNamedArgs resolve defs dst0 else dst0
      in compareAsBody projection resolve defs depth path mode src dst

compareDstUnion :: RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> Array Type -> Boolean
compareDstUnion projection resolve defs depth path mode src dst ts =
  let keyOfCovers = case src of
        TKeyOf _ -> A.all (\k -> A.any (\t -> primitiveMatch k t || case resolve defs t of
          TNamed pos name [] | pos == -2 || isBuiltinDef defs name, Just prim <- Library.wrapper name -> primitiveMatch k prim
          _ -> false) ts) [TString, TNumber, TSymbol]
        _ -> false
  in if keyOfCovers || (depth < 64 && directMember src ts) then true
     else
       let isNamedSrc = case src of
             TNamed _ _ args -> not (A.null args) || not (A.null path)
             _ -> false
           pair = Compared depth src dst
           seen = if isNamedSrc then A.cons pair path else path
       in if isNamedSrc && not (A.null path) && onPath pair path then true
          else case resolve defs src of
       TUnion parts -> compareAs projection resolve defs (depth + 1) seen mode (TUnion parts) dst
       -- Each arm of a deferred conditional may satisfy a different
       -- constituent. Compare both against the complete union first.
       -- A narrowed variable may also match a single arm directly.
       t@(TConditional _ _ test _ _) | not (hasInference test)
         , relate projection resolve defs (depth + 1) seen mode t dst -> true
       t ->
         -- Resolving an alias once already reveals whether its value is
         -- an object. Such a value cannot be null or undefined. Keep the
         -- original source for all other arms, including named types with
         -- variance, recursive references and interface index signatures.
         let source = case src, t of
               TConditional _ _ _ _ _, _ -> t
               _, TNull -> t
               _, TUndefined -> t
               _, TAny -> t
               _, TNever -> t
               _, TVoid -> t
               _, _ -> src
             isEmptyObj = case _ of
               TObject [] -> true
               _ -> false
             srcIsDeclaredIface = case src of
               TNamed _ n _ | Just (AliasBody _ _ _ _ true) <- lookupDef n defs -> true
               _ -> false
             srcIsDefiniteObj = case t of
               TObject _ -> true
               _ -> srcIsDeclaredIface
             isPlainPrimOrNullish = case _ of
               TNull -> true
               TUndefined -> true
               TVoid -> true
               TLiteral _ _ -> true
               TEnumMember _ _ _ _ -> true
               TString -> true
               TNumber -> true
               TBoolean -> true
               TBigInt -> true
               TSymbol -> true
               _ -> false
             srcDiscs =
               if not (comparing projection) && A.length ts >= 6 then case t of
                 TObject srcFs | not (A.null srcFs) -> extractUnitDiscriminants t srcFs
                 _ -> []
               else []
             armMatchesDisc arm =
               if A.null srcDiscs then true
               else case arm of
                 TObject armFs -> not (objectsDisjointByDiscs true srcDiscs arm armFs)
                 TNamed _ _ [] -> case resolve defs arm of
                   armObj@(TObject armFs) -> not (objectsDisjointByDiscs true srcDiscs armObj armFs)
                   _ -> true
                 _ -> true
             matches arm
               | srcIsDefiniteObj && not (comparing projection) && isPlainPrimOrNullish arm = false
               | not (armMatchesDisc arm) = false
               | otherwise = compareAs projection resolve defs (depth + 1) seen mode source arm
             anyMatches xs i n
               | i >= n = false
               | otherwise = case A.index xs i of
                   Just arm -> matches arm || anyMatches xs (i + 1) n
                   Nothing -> false
             singleNullableArm =
               if not (srcIsDefiniteObj && not (comparing projection)) then Nothing
               else case ts of
                 [a, TUndefined] -> Just a
                 [a, TNull] -> Just a
                 [TUndefined, a] -> Just a
                 [TNull, a] -> Just a
                 _ -> Nothing
         in case singleNullableArm of
              Just a ->
                matches a
                  || boundFits projection resolve defs (depth + 1) path mode t dst
              Nothing ->
                let ordered = preferInstance resolve defs source ts
                in (A.any isEmptyObj ts && matches (TObject []))
                   || anyMatches ordered 0 (A.length ordered)
                   || coversDiscriminants resolve defs src (compareAs projection resolve defs (depth + 1) path mode) t ts
                   || boundFits projection resolve defs (depth + 1) path mode t dst

compareAsBody :: Comparison
compareAsBody projection resolve defs depth path mode src dst = case src, dst of
      _, TInfer -> true
      _, TAny -> true
      _, TUnknown -> true
      TNever, _ -> true
      -- Direct primitive matches need neither alias expansion nor the
      -- recursive structural relation. A literal consumes one depth step
      -- when compared via its base, as it does in the full relation.
      TLiteral _ base, _ | depth < 64 && primitiveMatch base dst -> true
      _, _ | primitiveMatch src dst -> true
      TQuery _ "globalThis" [], TQuery _ "globalThis" [] | isGlobalThisQuery defs src && isGlobalThisQuery defs dst -> true
      TQuery _ "globalThis" [], TNamed _ "Window" [] | isGlobalThisQuery defs src -> true
      TNamed _ "Window" [], TQuery _ "globalThis" [] | isGlobalThisQuery defs dst -> true
      TQuery _ "globalThis" [], _ | isGlobalThisQuery defs src
        , TObject targets <- resolve defs dst
        , not (A.null targets) && A.all (\f -> isNamed f && isPublic f) targets ->
        let lookupWin name = case globalWindowFallback defs of
              Nothing -> TObject []
              Just win -> case projection of
                Project _ _ proj _ _ -> proj name defs win
                _ -> resolve defs win
            checkField expected = case lookupDef ("@globalVal#" <> expected.name) defs of
              Just (AliasBody _ ty _ _ _) ->
                compareTypes projection resolve defs (depth + 1) path ty (optional expected.optional expected.ty)
              _ -> case lookupWin expected.name of
                TObject fs | Just f <- A.find (\g -> isNamed g && g.name == expected.name) fs ->
                  (expected.optional || not f.optional)
                    && compareTypes projection resolve defs (depth + 1) path (optional f.optional f.ty) (optional expected.optional expected.ty)
                _ -> expected.optional
        in A.all checkField targets
      TNamed _ x [], TNamed _ y [] | sameTypeRef src dst || x == y || origin defs 0 x == origin defs 0 y -> true
      TNamed i x as, TNamed j y bs
        | not (A.null as && A.null bs)
        , sameTypeRef src dst || sameReference defs src dst || (x /= y && (i == -2) == (j == -2) &&
            (let ox = if A.null as then origin defs 0 x else x
                 oy = if A.null bs then origin defs 0 y else y
             in ox == oy &&
                ((A.length as == A.length bs && allZip (\a b -> sameReference defs a.ty b.ty || exactSame 0 a.ty b.ty) as bs)
                 || (A.length as /= A.length bs && case lookupDef ox defs of
                      Just (AliasBody ps _ _ _ _)
                        | A.length as <= A.length ps && A.length bs <= A.length ps
                        , A.length as >= minimumArity ps && A.length bs >= minimumArity ps ->
                          let a = instantiate ps (map _.ty as)
                              b = instantiate ps (map _.ty bs)
                          in A.all (\p -> case Map.lookup p.name a, Map.lookup p.name b of
                               Just l, Just r -> sameReference defs l r || exactSame 0 l r
                               _, _ -> false) ps
                      _ -> false)))) -> true
      TNamed _ x _, TNamed _ y _
        | (x == "Partial" || x == "Readonly" || y == "Required" || y == "Readonly")
        , optionalityConflict defs src dst -> false
      -- A generic parameter always satisfies its declared bound. Match
      -- before expanding a union so its other arms need no comparison.
      TNamed _ x [], TNamed _ y ys | Just (Parameter rawBound) <- lookupDef x defs
        , (case rawBound of
            TNamed _ bound [] | A.null ys && origin defs 0 bound == origin defs 0 y -> true
            TNamed _ base _ | base == y && sameType rawBound dst -> true
            _ -> case fromMaybe rawBound (unfoldForwardCached defs rawBound) of
              bound@(TNamed _ base _)
                | Just (AliasBody _ _ _ _ _) <- lookupDef base defs
                , Just (AliasBody _ _ _ _ _) <- lookupDef y defs
                , compareAs projection resolve defs (depth + 1) path mode bound dst -> true
              _ -> false) -> true
      TIndexed _ owner key, TNamed _ y _
        | Just rawBound <- readBound resolve defs owner key
        , bound@(TNamed _ base _) <- fromMaybe rawBound (unfoldForwardCached defs rawBound)
        , Just (AliasBody _ _ _ _ _) <- lookupDef base defs
        , Just (AliasBody _ _ _ _ _) <- lookupDef y defs
        , compareAs projection resolve defs (depth + 1) path mode bound dst -> true
      -- Native collection methods are bivariant. Both mutable and
      -- readonly views preserve covariance in their stored types.
      TNamed _ x xs, TNamed _ y ys
        | not (A.null xs) && not (A.null ys)
          && Iterators.compatible x y
          && (Library.isLibrary src || not (memberDef x defs))
          && (Library.isLibrary dst || not (memberDef y defs)) ->
            let a = Iterators.channels x (map _.ty xs)
                b = Iterators.channels y (map _.ty ys)
                check = compareTypes projection resolve defs (depth + 1) path
                outputsOk = if comparing projection
                            then check a.yielded b.yielded || check a.returned b.returned
                            else check a.yielded b.yielded && check a.returned b.returned
            in outputsOk && (check a.input b.input || check b.input a.input)
      TNamed _ x xs, TNamed _ y ys
        | not (A.null xs) && A.length xs == A.length ys
          && Standard.collection x && (x == y || "Readonly" <> x == y)
          && (Library.isLibrary src || not (memberDef x defs))
          && (Library.isLibrary dst || not (memberDef y defs)) ->
            allZip (\a b -> compareTypes projection resolve defs (depth + 1) path a.ty b.ty) xs ys
      -- Built-in Promise / PromiseLike are covariant in their single value argument.
      -- Check directly before alias/member expansion (avoiding 20k+ redundant expansions).
      TNamed _ x [a], TNamed _ y [b]
        | Async.recognized x && Async.recognized y
          && (x == y || y == "PromiseLike")
          && (Library.isLibrary src || not (memberDef x defs))
          && (Library.isLibrary dst || not (memberDef y defs)) ->
            compareTypes projection resolve defs (depth + 1) path a.ty b.ty
      -- These are already call signatures. Resolution at an empty
      -- substitution keeps them unchanged, and the target cannot be an
      -- indexed method reference. Generic instantiation and parameter
      -- variance still use the full relation.
      TFunction _ _ _, TFunction _ _ _ ->
        sameTypeRef src dst || sameSignature src dst || exactSame 0 src dst || relate projection resolve defs (depth + 1) path mode src dst
      TObject _, TObject _ | sameTypeRef src dst || exactSame 0 src dst -> true
      TIndexed _ _ _, TIndexed _ _ _ | sameTypeRef src dst || sameType src dst -> true
      TConditional b1 _ _ _ _, TConditional b2 _ _ _ _ | sameTypeRef src dst || (b1 == b2 && sameType src dst) -> true
      TUnion xs, TUnion ys | sameTypeRef src dst || sameArguments xs ys || exactSame 0 src dst -> true
      _, TIntersection _ | sameTypeRef src dst || sameConstituents 0 src dst -> true
      -- A constituent of an intersection already proves membership
      -- in the same type, including when a union contains that type.
      TIntersection parts, _ | A.any (\part -> retained part dst) parts -> true
      TIntersection parts, TIndexed _ owner key | narrowedRead defs parts owner key -> true
      TPredicate _ _ _ false _, dst' | (case dst' of
        TPredicate _ _ _ _ _ -> false
        _ -> true) -> compareAs projection resolve defs depth path mode TBoolean dst'
      -- Preserve the alias identities on either side while distributing a
      -- union. Expanding one first can hide a recursive comparison.
      TUnion ts, _ ->
        -- Splitting corresponding unions advances both sides of the
        -- relation once. The target arm accounts for that level below.
        let isNamedDst = case dst of
              TNamed _ _ args -> not (A.null args) || not (A.null path)
              _ -> false
            pair = Compared depth src dst
            seen = if isNamedDst then A.cons pair path else path
            next = case dst of
              TUnion _ -> depth
              _ -> depth + 1
            matches t = compareAs projection resolve defs next seen mode t dst
            hasAnyArm d t
              | d >= 4 = false
              | isAny t || isErrorAny defs t = true
              | otherwise = case t of
                  TNamed site n args ->
                    if site == -2 && (A.null args || Async.recognized n) then false
                    else case lookupDef n defs of
                      Nothing -> false
                      Just StaticParameter -> true
                      Just (Parameter _) -> false
                      Just (AliasBody _ body _ _ _) -> case body of
                        TAny -> true
                        TObject _ -> false
                        TFunction _ _ _ -> false
                        TArray _ -> false
                        TReadonlyArray _ -> false
                        TTuple _ _ -> false
                        TString -> false
                        TNumber -> false
                        TBoolean -> false
                        TNull -> false
                        TUndefined -> false
                        TVoid -> false
                        TNever -> false
                        TUnknown -> false
                        TLiteral _ _ -> false
                        TEnumMember _ _ _ _ -> false
                        _ -> case resolve defs t of
                          TAny -> true
                          TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                          _ -> false
                  TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                  TIndexed _ _ _ -> case resolve defs t of
                    TAny -> true
                    TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                    _ -> false
                  TConditional _ _ _ _ _ -> case resolve defs t of
                    TAny -> true
                    TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                    _ -> false
                  TIntersection _ -> case resolve defs t of
                    TAny -> true
                    TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                    _ -> false
                  TQuery _ _ _ -> case resolve defs t of
                    TAny -> true
                    TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                    _ -> false
                  TMapped _ -> case resolve defs t of
                    TAny -> true
                    TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                    _ -> false
                  TInstantiation _ _ -> case resolve defs t of
                    TAny -> true
                    TUnion inner -> A.any (hasAnyArm (d + 1)) inner
                    _ -> false
                  _ -> false
        in if isNamedDst && not (A.null path) && onPath pair path then true
           else if not (subtyping projection) && A.any (hasAnyArm 0) ts then true
           else if comparing projection then A.any matches ts else A.all matches ts
      -- A write through an unresolved keyof into an intersection must
      -- satisfy every possible specialization, including named fields
      -- from the other members. The projected read type is only a bound.
      _, TIndexed _ owner key | TKeyOf _ <- resolve defs key, TIntersection _ <- resolve defs owner ->
        let matches seen ty
              | A.length seen + depth >= 40 && not (markNearLimit true) = false
              | A.length seen + depth > 64 = false
              | otherwise = case ty of
                  TAny -> true
                  TNever -> true
                  TIndexed _ obj index ->
                    let match = compareTypes projection resolve defs (depth + 1) path
                    in match index key && (sameType obj owner || match obj owner)
                  TNamed _ name args | not (A.elem name seen), Just (AliasBody ps body _ _ _) <- lookupDef name defs ->
                    matches (A.cons name seen) (substitute (instantiate ps (map _.ty args)) body)
                  _ -> false
        in matches [] src
      _, TUnion ts -> compareDstUnion projection resolve defs depth path mode src dst ts
      -- A self-referential static signature can mention its own constructor.
      -- Compare identical queries before expanding their members recursively.
      TQuery _ x px, TQuery _ y py | x == y && px == py -> true
      TNamed _ x as, TNamed _ y bs ->
        let dx = lookupDef x defs
            dy = if x == y then dx else lookupDef y defs
            fastSpecial = case unit of
              _ | not (comparing projection), Just reqArg <- requiredArgWith defs dx x as ->
                  Just (checkRequiredPartitionTarget projection resolve defs depth path mode src dst reqArg)
                | A.null bs, Just (Parameter _) <- dy, Just m <- mappedForParamWith defs dx x as ->
                  Just (checkMappedParamTarget projection resolve defs depth path mode src dst m)
                | x == "Awaited", [arg] <- as, isBuiltinDef defs "Awaited"
                , TNamed _ pn [] <- arg.ty, Just (Parameter _) <- lookupDef pn defs
                , compareAs projection resolve defs (depth + 1) path mode arg.ty dst -> Just true
                | otherwise -> Nothing
            pair = Compared depth src dst
        in case fastSpecial of
          Just res -> res
          Nothing -> if onPath pair path then true
           else
             let seen = A.cons pair path
                 check a b = compareTypes projection resolve defs (depth + 1) seen a b
                 forwardingAlias = case _ of
                   TNamed _ _ _ -> true
                   _ -> false
                 mayUnfold = case _ of
                   Just (AliasBody _ (TNamed tAt _ _) _ level isIface) -> tAt /= -2 && (not isIface || level < 0)
                   _ -> false
                 unfoldIntersectionSrc _ = case dx of
                   Just (AliasBody ps body@(TIntersection _) _ _ false) | x /= y && not (comparing projection) && not (A.null ps) ->
                     Just (substitute (instantiate ps (map _.ty as)) body)
                   _ -> Nothing
                 unfoldCondAlias entry args = case entry of
                   Just (AliasBody ps (TConditional binder probe (TLiteral raw litBase) yes no) _ _ false)
                     | A.length args <= A.length ps && A.length args >= minimumArity ps ->
                       let env = instantiate ps (map _.ty args)
                           pVal = case substitute env probe of
                             lit@(TLiteral _ _) -> lit
                             other -> resolve defs other
                           litEq a b = case litBase of
                             TString -> sameCooked a b
                             _ -> a == b
                           matchesBase = case litBase, pVal of
                             TBoolean, TLiteral argRaw TBoolean -> Just argRaw
                             TString, TLiteral argRaw TString -> Just argRaw
                             TNumber, TLiteral argRaw TNumber -> Just argRaw
                             _, _ -> Nothing
                       in case matchesBase of
                            Just argRaw ->
                              let branch = if litEq argRaw raw then yes else no
                                  env' = if binder == "" then env else Map.insert binder pVal env
                              in case substitute env' branch of
                                   res@(TNamed _ _ _) -> Just res
                                   _ -> Nothing
                            Nothing -> Nothing
                   _ -> Nothing
                 unfoldIndexedAlias entry args = case entry of
                   Just (AliasBody ps (TIndexed _ owner@(TIntersection _) key@(TLiteral _ TString)) _ _ false)
                     | A.length args <= A.length ps && A.length args >= minimumArity ps ->
                       let env = instantiate ps (map _.ty args)
                           instOwner = if Map.isEmpty env then owner else substitute env owner
                           instKey = if Map.isEmpty env then key else substitute env key
                           isPlainPart d = case _ of
                             _ | d >= 6 -> false
                             TNamed _ pn _ -> case lookupDef pn defs of
                               Just (Parameter _) -> false
                               _ -> true
                             TObject _ -> true
                             TIntersection ps' -> A.all (isPlainPart (d + 1)) ps'
                             TIndexed _ o (TLiteral _ TString) -> isPlainPart (d + 1) o
                             _ -> false
                       in case instOwner of
                            TIntersection parts
                              | not (A.null parts)
                              , not (A.any usesReceiver (A.drop 1 parts))
                              , A.all (isPlainPart 0) parts ->
                                case project (resolve defs) instOwner instKey of
                                  Just res@(TNamed _ _ _) ->
                                    Just (if usesReceiver res then bindFields instOwner res else res)
                                  _ -> Nothing
                            _ -> Nothing
                   _ -> Nothing
                 unfoldBoth _ =
                   let uSrcF = if mayUnfold dx then unfoldForwardCached defs src else Nothing
                       uDstF = if mayUnfold dy then unfoldForwardCached defs dst else Nothing
                       uSrcC = case uSrcF of
                         Just _ -> Nothing
                         Nothing -> case unfoldCondAlias dx as of
                           Just r -> Just r
                           Nothing -> unfoldIndexedAlias dx as
                       uDstC = case uDstF of
                         Just _ -> Nothing
                         Nothing -> case unfoldCondAlias dy bs of
                           Just r -> Just r
                           Nothing -> unfoldIndexedAlias dy bs
                       uSrc = case uSrcF of
                         Just _ -> uSrcF
                         Nothing -> case uSrcC of
                           Just _ -> uSrcC
                           Nothing -> unfoldIntersectionSrc unit
                       uDst = case uDstF of
                         Just _ -> uDstF
                         Nothing -> uDstC
                       nextPath = if isNothing uSrcC && isNothing uDstC then path else seen
                   in case uSrc, uDst of
                     Just s', Just d' -> Just (compareAs projection resolve defs (depth + 1) nextPath mode s' d')
                     Just s', Nothing -> Just (compareAs projection resolve defs (depth + 1) nextPath mode s' dst)
                     Nothing, Just d' -> Just (compareAs projection resolve defs (depth + 1) nextPath mode src d')
                     Nothing, Nothing -> Nothing
                 sameNamedCtor t1 t2 = case t1, t2 of
                   TNamed _ nx as1, TNamed _ ny bs1 ->
                     fromMaybe nx (unfoldForwardName defs [] nx (A.length as1))
                       == fromMaybe ny (unfoldForwardName defs [] ny (A.length bs1))
                   _, _ -> false
                 homomorphicTarget _
                   | isNothing dy = case y, bs of
                       "Omit", [tb, _] | sameNamedCtor src tb.ty -> check src tb.ty
                       "Partial", [tb] | sameNamedCtor src tb.ty -> check src tb.ty
                       "Readonly", [tb] | sameNamedCtor src tb.ty -> check src tb.ty
                       _, _ -> false
                   | otherwise = false
                 explicitVariance _ = if comparing projection then true else case dx of
                   Just (AliasBody ps body _ _ iface) | A.any (\p -> p.modifier /= "" && (iface || not (forwardingAlias body))) ps ->
                     let a = instantiate ps (map _.ty as)
                         b = instantiate ps (map _.ty bs)
                         respects p = case Map.lookup p.name a, Map.lookup p.name b of
                           Just l, Just r -> case p.modifier of
                             "in" | iface || not (forwardingAlias body) -> check r l
                             "out" | iface || not (forwardingAlias body) -> check l r
                             "in out" | iface || not (forwardingAlias body) -> check l r && check r l
                             _ -> true
                           _, _ -> true
                     in A.all respects ps
                   _ -> true
                 implicitVarianceWith checkedVars = if comparing projection then true else case projectedPolarities defs x, dx of
                   Just polMap, Just (AliasBody ps _ _ _ _) ->
                     let a = instantiate ps (map _.ty as)
                         b = instantiate ps (map _.ty bs)
                         checkOne i p = case Map.lookup p.name polMap of
                           Nothing -> true
                           Just fl -> case Map.lookup p.name a, Map.lookup p.name b of
                             Just l, Just r | not (sameTypeRef l r) ->
                               let mv = checkedVars >>= (\vs -> A.index vs i)
                                   posDone = mv == Just VCov || mv == Just VInvar
                                   negDone = mv == Just VContra || mv == Just VInvar
                               in (not fl.pos || posDone || sameReference defs l r || check l r)
                                    && (not fl.neg || negDone || sameReference defs r l || check r l)
                             _, _ -> true
                         loop i
                           | i >= A.length ps = true
                           | otherwise = case A.index ps i of
                               Just p -> checkOne i p && loop (i + 1)
                               Nothing -> true
                     in loop 0
                   _, _ -> true
                 selfMappedAlias _ = case dx of
                   Just (AliasBody _ body@(TMapped _) _ _ false) -> mayReferTo (_ == x) body
                   _ -> false
                 -- Per TS7 (relater.go), alias variance probing only applies to
                 -- conditional type aliases while they remain deferred (an
                 -- argument references an unresolved type parameter). Concrete
                 -- instantiations reduce directly to their target branch instead
                 -- of structurally comparing their unreduced input types.
                 concreteCondAlias _ = case dx of
                   Just (AliasBody _ (TConditional _ _ _ _ _) _ _ false) ->
                     let isParamName n = case lookupDef (if n == "#outer#this" then "this" else n) defs of
                           Just (Parameter _) -> true
                           _ -> false
                         hasParam = mayReferTo isParamName
                     in not (A.any (hasParam <<< _.ty) as) && not (A.any (hasParam <<< _.ty) bs)
                   _ -> false
                 measuredShortcut _ =
                   let passIf ok = if ok then Just { ok: true, vars: Nothing } else Nothing
                   in if (A.null as && A.null bs) || selfMappedAlias unit || concreteCondAlias unit then Nothing
                   else if x == "Record" && isNothing dx && A.length as == 2 && A.length bs == 2 then
                     passIf (case A.index as 0, A.index as 1, A.index bs 0, A.index bs 1 of
                       Just ka, Just va, Just kb, Just vb -> check kb.ty ka.ty && check va.ty vb.ty
                       _, _, _, _ -> false)
                   else if x == "Omit" && isNothing dx && A.length as == 2 && A.length bs == 2 then
                     passIf (case A.index as 0, A.index as 1, A.index bs 0, A.index bs 1 of
                       Just ta, Just ka, Just tb, Just kb | sameNamedCtor ta.ty tb.ty ->
                         (sameType ka.ty kb.ty || (not (isAny (resolve defs ka.ty)) && check ka.ty kb.ty))
                           && check ta.ty tb.ty
                       _, _, _, _ -> false)
                   else if x == "Pick" && isNothing dx && A.length as == 2 && A.length bs == 2 then
                     passIf (case A.index as 0, A.index as 1, A.index bs 0, A.index bs 1 of
                       Just ta, Just ka, Just tb, Just kb | sameNamedCtor ta.ty tb.ty ->
                         (sameType ka.ty kb.ty || (not (isAny (resolve defs kb.ty)) && check kb.ty ka.ty))
                           && check ta.ty tb.ty
                       _, _, _, _ -> false)
                   else if (x == "Partial" || x == "Readonly") && isNothing dx && A.length as == 1 && A.length bs == 1 then
                     passIf (case A.index as 0, A.index bs 0 of
                       Just ta, Just tb | sameNamedCtor ta.ty tb.ty -> check ta.ty tb.ty
                       _, _ -> false)
                   else case declaredVariances (rootResolver projection resolve) defs x of
                     Just info ->
                       let vs = info.vars
                           rels = info.reliables
                           nVs = A.length vs
                           notCmp = not (comparing projection)
                           canRejectAt i = notCmp && (A.index rels i == Just true)
                           maybeCallback d t
                             | d >= 4 = true
                             | otherwise = case t of
                                 TFunction _ _ _ -> true
                                 TNamed _ n _ -> case lookupDef n defs of
                                   Just (AliasBody _ body _ _ _) -> maybeCallback (d + 1) body
                                   _ -> false
                                 TUnion [one, TUndefined] -> maybeCallback (d + 1) one
                                 TUnion [TUndefined, one] -> maybeCallback (d + 1) one
                                 _ -> false
                           fitsPair v l r
                             | sameReference defs l r = Just true
                             | otherwise = case v of
                                 VUnmeas -> Nothing
                                 VIndep -> Just true
                                 VBivar ->
                                   if notCmp && maybeCallback 0 l && maybeCallback 0 r then Nothing
                                   else Just (check l r || check r l)
                                 VCov ->
                                   if check l r then Just true
                                   else if sameType (resolve defs r) TVoid then Nothing
                                   else Just false
                                 VContra ->
                                   if check r l then Just true
                                   else if sameType (resolve defs l) TVoid then Nothing
                                   else Just false
                                 VInvar ->
                                   if check l r && check r l then Just true
                                   else if sameType (resolve defs r) TVoid || sameType (resolve defs l) TVoid then Nothing
                                   else Just false
                                 VAnyCov -> if isAny r || isAny (resolve defs r) then Just true else Nothing
                       in if A.length as == nVs && A.length bs == nVs then
                            let unmeasOk i
                                  | i >= nVs = true
                                  | otherwise = case A.index vs i, A.index as i, A.index bs i of
                                      Just VUnmeas, Just la, Just lb ->
                                        (sameReference defs la.ty lb.ty || (isAny (resolve defs la.ty) && isAny (resolve defs lb.ty))) && unmeasOk (i + 1)
                                      Just _, Just _, Just _ -> unmeasOk (i + 1)
                                      _, _, _ -> false
                                loopIdx i
                                  | i >= nVs = Just { ok: true, vars: Just vs }
                                  | otherwise = case A.index vs i, A.index as i, A.index bs i of
                                      Just VUnmeas, _, _ -> loopIdx (i + 1)
                                      Just v, Just la, Just lb -> case fitsPair v la.ty lb.ty of
                                        Just true -> loopIdx (i + 1)
                                        Just false -> if canRejectAt i then Just { ok: false, vars: Nothing } else Nothing
                                        Nothing -> Nothing
                                      _, _, _ -> Nothing
                            in if unmeasOk 0 then loopIdx 0 else Nothing
                          else case dx of
                            Just (AliasBody ps _ _ _ _) | A.length ps == nVs ->
                              let a = instantiate ps (map _.ty as)
                                  b = instantiate ps (map _.ty bs)
                                  unmeasOk = A.all identity (A.zipWith (\p v -> case v, Map.lookup p.name a, Map.lookup p.name b of
                                    VUnmeas, Just l, Just r -> sameReference defs l r || (isAny (resolve defs l) && isAny (resolve defs r))
                                    VUnmeas, _, _ -> false
                                    _, _, _ -> true) ps vs)
                                  evalIdx i
                                    | i >= nVs = Just { ok: true, vars: Just vs }
                                    | otherwise = case A.index ps i, A.index vs i of
                                        Just _, Just VUnmeas -> evalIdx (i + 1)
                                        Just _, Just VIndep -> evalIdx (i + 1)
                                        Just p, Just v -> case Map.lookup p.name a, Map.lookup p.name b of
                                          Just l, Just r -> case fitsPair v l r of
                                            Just true -> evalIdx (i + 1)
                                            Just false -> if canRejectAt i then Just { ok: false, vars: Nothing } else Nothing
                                            Nothing -> Nothing
                                          _, _ -> Nothing
                                        _, _ -> Nothing
                              in if unmeasOk then evalIdx 0 else Nothing
                            _ -> Nothing
                     Nothing -> Nothing
                 originForwardFrom d n entry
                   | d >= 8 = { name: n, entry }
                   | otherwise = case entry of
                       Just (AliasBody ps (TNamed at tgt args) _ _ _)
                         | at /= -2 && tgt /= n && A.length ps == A.length args
                         , A.all identity (A.zipWith (\p a -> case a.ty of
                             TNamed _ an [] -> p.name == an
                             _ -> false) ps args) -> originForwardFrom (d + 1) tgt (lookupDef tgt defs)
                       _ -> { name: n, entry }
                 originForward d n = (originForwardFrom d n (lookupDef n defs)).name
                 stepBaseFrom cur curEntry curArgs =
                   let orig = originForwardFrom 0 cur curEntry
                   in case orig.entry of
                     Just (AliasBody curParams curBody _ _ _)
                       | Just curFields <- classBodyFields curBody ->
                         case lookupDef ("@base#" <> orig.name) defs of
                           Just (AliasBody baseParams (TIntersection [TNamed nSub bpName bpArgs, TSlot { at: nBase } _ _ _ _, TObject markers]) _ _ false)
                             | A.length curFields == nSub && A.length curArgs <= A.length baseParams && A.length curArgs >= minimumArity baseParams ->
                               let env = instantiate baseParams (map _.ty curArgs)
                                   instParent = if Map.isEmpty env then TNamed (-1) bpName bpArgs else substitute env (TNamed (-1) bpName bpArgs)
                               in case instParent of
                                 TNamed _ nextName nextArgs ->
                                   let nextOrig = originForwardFrom 0 nextName (lookupDef nextName defs)
                                   in Just { nextName: nextOrig.name, nextEntry: nextOrig.entry, nextArgs, nBase, markers, curParams, curFields, baseParams, bpName, bpArgs }
                                 _ -> Nothing
                           _ -> Nothing
                     _ -> Nothing
                 mayBeClassEntry = case _ of
                   Just (AliasBody _ body _ _ _) -> case body of
                     TNamed _ _ _ -> true
                     _ -> isJust (classBodyFields body)
                   _ -> false
                 checkFieldSet subOwner subParams subArgs subFields dstOwner dstParams dstArgs dstFields namesToCheck =
                   if A.null namesToCheck then true
                   else
                     let subEnvBase = instantiate subParams (map _.ty subArgs)
                         dstEnvBase = instantiate dstParams (map _.ty dstArgs)
                         subEnvWithThis = Map.insert "this" subOwner subEnvBase
                         dstEnvWithThis = Map.insert "this" dstOwner dstEnvBase
                         instField envBase envWithThis ty =
                           if mayReferTo (_ == "this") ty then substitute envWithThis ty
                           else if Map.isEmpty envBase then ty
                           else substitute envBase ty
                         fieldVis sf df =
                           (isPlainPublicKind df.kind && isPlainPublicKind sf.kind) || case df.kind, sf.kind of
                             ClassProperty o1 "private-id" _, ClassProperty o2 "private-id" _ -> o1 == o2
                             ClassProperty o1 "private" _, ClassProperty o2 "private" _ -> o1 == o2
                             ClassProperty o1 "protected" _, ClassProperty o2 acc _ | acc /= "private" -> o1 == o2
                             _, _ -> isPublic df && isPublic sf
                         checkOne nm =
                           let dstMs = A.filter (\f -> plainBaseFieldKey f == Just nm) dstFields
                           in if A.null dstMs then true
                              else case dstMs of
                                [df] -> case df.kind of
                                  ClassProperty _ "private-id" { isStatic: true } -> true
                                  _ -> case A.filter (\f -> plainBaseFieldKey f == Just nm && sameField f df) subFields of
                                    [sf] ->
                                      fieldVis sf df
                                        && (not sf.optional || df.optional || comparing projection)
                                        && (let sfTy = instField subEnvBase subEnvWithThis sf.ty
                                                dfTy = instField dstEnvBase dstEnvWithThis df.ty
                                            in (sameTypeRef sfTy dfTy && (sf.optional == df.optional || df.optional) && sameRefTrue sfTy)
                                               || compareAs projection resolve defs (depth + 1) seen (methodTarget df.kind) (optional sf.optional sfTy) (optional df.optional dfTy))
                                    _ -> false
                                _ -> false
                     in A.all checkOne namesToCheck
                 baseDelegatedSub _ =
                   if depth >= 48 || not (mayBeClassEntry dx) || not (mayBeClassEntry dy) then false
                   else
                     let yOrigInfo = originForwardFrom 0 y dy
                         yOrig = yOrigInfo.name
                         walk hops cur curEntry curArgs ovSet =
                           if hops >= 8 then Nothing
                           else case stepBaseFrom cur curEntry curArgs of
                             Nothing -> Nothing
                             Just step ->
                               let ov' = A.foldl (\s m -> if m.optional then Set.insert m.name s else s) ovSet step.markers
                               in if step.nextName == yOrig then
                                    Just { instArgs: step.nextArgs, lastNBase: step.nBase, ovSet: ov' }
                                  else case step.nextEntry of
                                    Just (AliasBody _ midBody _ _ _) | Just midFs <- classBodyFields midBody, A.length midFs == step.nBase ->
                                      walk (hops + 1) step.nextName step.nextEntry step.nextArgs ov'
                                    _ -> Nothing
                     in case walk 0 x dx as Set.empty of
                       Nothing -> false
                       Just info ->
                         let xOrigInfo = originForwardFrom 0 x dx
                         in case classThisSummary (rootResolver projection resolve) defs yOrig, xOrigInfo.entry, yOrigInfo.entry of
                           Just sum, Just (AliasBody subPs subBody _ _ _), Just (AliasBody dstPs dstBody _ _ _)
                             | Just subFs <- classBodyFields subBody, Just dstFs <- classBodyFields dstBody
                             , sum.plain && sum.fieldCount == info.lastNBase ->
                               let instBase = TNamed (-1) yOrig info.instArgs
                                   dstNorm = if y == yOrig then dst else TNamed (-1) yOrig bs
                                   namesSet = A.foldl (flip Set.insert) info.ovSet sum.unverifiedThis
                               in compareAs projection resolve defs (depth + 1) seen mode instBase dstNorm
                                  && checkFieldSet src subPs as subFs dst dstPs bs dstFs (Set.toUnfoldable namesSet)
                           _, _, _ -> false
                 baseDelegatedSame _ =
                   if depth >= 48 || (A.null as && A.null bs) || not (mayBeClassEntry dx) then false
                   else case stepBaseFrom x dx as of
                     Nothing -> false
                     Just step | A.length bs <= A.length step.baseParams && A.length bs >= minimumArity step.baseParams ->
                       let envR = instantiate step.baseParams (map _.ty bs)
                           instParentR = if Map.isEmpty envR then TNamed (-1) step.bpName step.bpArgs else substitute envR (TNamed (-1) step.bpName step.bpArgs)
                       in case instParentR, classThisSummary (rootResolver projection resolve) defs step.nextName of
                         TNamed _ _ nextArgsR, Just sum | sum.plain && sum.fieldCount == step.nBase ->
                           let instL = TNamed (-1) step.nextName step.nextArgs
                               instR = TNamed (-1) step.nextName nextArgsR
                               ownSet = A.foldl (\s m -> Set.insert m.name s) Set.empty step.markers
                               namesSet = A.foldl (flip Set.insert) ownSet sum.unverifiedThis
                           in compareAs projection resolve defs (depth + 1) seen mode instL instR
                              && checkFieldSet src step.curParams as step.curFields dst step.curParams bs step.curFields (Set.toUnfoldable namesSet)
                         _, _ -> false
                     _ -> false
                 isCondEntry = case _ of
                   Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) -> true
                   _ -> false
                 stepResolved _
                   | x /= y && isCondEntry dx && not (isCondEntry dy) =
                       let rawS = resolve defs src
                           s' = if A.any (usesReceiver <<< _.ty) as then rawS else instantiateReceiver resolve defs src rawS
                       in if sameType s' src then resolved projection resolve defs (depth + 1) seen mode src dst
                          else compareAs projection resolve defs (depth + 1) seen mode s' dst
                   | x /= y && isCondEntry dy && not (isCondEntry dx) =
                       let rawD = resolve defs dst
                           d' = if A.any (usesReceiver <<< _.ty) bs then rawD else instantiateReceiver resolve defs dst rawD
                       in if sameType d' dst then resolved projection resolve defs (depth + 1) seen mode src dst
                          else compareAs projection resolve defs (depth + 1) seen mode src d'
                   | otherwise = resolved projection resolve defs (depth + 1) seen mode src dst
             in if x /= y then
                  case unfoldBoth unit of
                    Just ok -> ok
                    Nothing ->
                      (not (A.null as && A.null bs) && markAssumed (A.any (renamedPair defs src dst) path))
                      || expanding (rootResolver projection resolve) defs path src dst
                      || homomorphicTarget unit
                      || baseDelegatedSub unit
                      || stepResolved unit
                else if mayUnfold dx then
                  (not (A.null as || A.null bs) && markAssumed (A.any (renamedPair defs src dst) path))
                  || (explicitVariance unit && case measuredShortcut unit of
                        Just { ok: false } -> false
                        Just { ok: true, vars } -> implicitVarianceWith vars
                        Nothing -> implicitVarianceWith Nothing && case unfoldBoth unit of
                          Just ok -> ok
                          Nothing -> expanding (rootResolver projection resolve) defs path src dst || baseDelegatedSame unit || stepResolved unit)
                else
                  (not (A.null as || A.null bs) && markAssumed (A.any (renamedPair defs src dst) path))
                  || (explicitVariance unit && (expanding (rootResolver projection resolve) defs path src dst || case measuredShortcut unit of
                        Just { ok: false } -> false
                        Just { ok: true, vars } -> implicitVarianceWith vars
                        Nothing -> implicitVarianceWith Nothing &&
                          let uSrcS = case unfoldCondAlias dx as of
                                Just r -> Just r
                                Nothing -> unfoldIndexedAlias dx as
                              uDstS = case unfoldCondAlias dy bs of
                                Just r -> Just r
                                Nothing -> unfoldIndexedAlias dy bs
                          in case uSrcS, uDstS of
                            Just s', Just d' -> compareAs projection resolve defs (depth + 1) seen mode s' d'
                            Just s', Nothing -> compareAs projection resolve defs (depth + 1) seen mode s' dst
                            Nothing, Just d' -> compareAs projection resolve defs (depth + 1) seen mode src d'
                            Nothing, Nothing -> baseDelegatedSame unit || stepResolved unit))
      _, _ | not (comparing projection), TNamed _ _ _ <- src, Just reqArg <- requiredArg defs src ->
        checkRequiredPartitionTarget projection resolve defs depth path mode src dst reqArg
      TMapped _, TNamed _ target []
        | Just (Parameter _) <- lookupDef target defs
        , Just m <- mappedForParam defs src ->
        checkMappedParamTarget projection resolve defs depth path mode src dst m
      TNamed _ "Awaited" [arg], _
        | isBuiltinDef defs "Awaited"
        , TNamed _ pn [] <- arg.ty, Just (Parameter _) <- lookupDef pn defs
        , compareAs projection resolve defs (depth + 1) path mode arg.ty dst -> true
      -- Intersecting inherited fields can produce several instantiations
      -- of the same interface. Record the intersection pair on the path so
      -- polymorphic 'this' members terminate coinductively, and keep a witness
      -- when an applied constituent is present.
      TIntersection parts, TNamed _ _ args ->
        let pair = Compared depth src dst
            seen = A.cons pair path
            namedPart = case _ of
              p@(TNamed _ _ _) -> case resolve defs p of
                TObject [] -> false
                _ -> true
              TQuery _ "globalThis" [] -> true
              _ -> false
            partFits = not (comparing projection) &&
              A.any (\part -> namedPart part && compareAs projection resolve defs (depth + 1) seen mode part dst) parts
        in onPath pair path || partFits || case A.find applied parts of
             Just left | not (A.null args) ->
               expanding (rootResolver projection resolve) defs path left dst ||
                 resolved projection resolve defs (depth + 1) (A.cons (Projected left dst) seen) mode src dst
             _ -> resolved projection resolve defs (depth + 1) seen mode src dst
      TQuery _ _ _, _ | not (isGlobalThisQuery defs src) ->
        let pair = Compared depth src dst
            seen = A.cons pair path
            s' = resolve defs src
        in onPath pair path ||
           if sameType s' src then resolved projection resolve defs (depth + 1) seen mode src dst
           else compareAs projection resolve defs (depth + 1) seen mode s' dst
      TIntersection _, TIntersection _ ->
        let pair = Compared depth src dst
            seen = A.cons pair path
        in onPath pair path || resolved projection resolve defs (depth + 1) seen mode src dst
      TNamed _ x args, _ | not (A.null args) && (not (structured dst) || (case lookupDef x defs of
          Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) -> true
          Just (AliasBody _ (TIndexed _ _ _) _ _ _) -> true
          _ -> false)) ->
        let pair = Compared depth src dst
            seen = A.cons pair path
        in onPath pair path || markAssumed (A.any (renamedPair defs src dst) path) ||
           expanding (rootResolver projection resolve) defs path src dst ||
           resolved projection resolve defs (depth + 1) seen mode src dst
      -- Reduce a non-distributive conditional whose probe and test resolve to
      -- ground primitive/literal types while preserving the nominal identity
      -- of the chosen branch (avoiding expanding wrappers like `IsPrimaryKey`
      -- or binding polymorphic `this` to the unevaluated conditional).
      _, _ | depth < 64, Just pair' <- reduceGroundConds resolve defs (depth + 1) path src dst ->
        compareAs projection resolve defs (depth + 1) path mode pair'.src pair'.dst
      -- Distribute a deferred conditional over its branches before expanding a
      -- nominal target class/interface so each branch preserves variance and
      -- coinductive path shortcuts against the target declaration.
      TConditional _ _ _ _ _, TNamed _ y _
        | not (y == "Partial" && isBuiltinDef defs "Partial")
        , (case lookupDef y defs of
            Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) -> false
            Just (AliasBody _ (TUnion _) _ _ _) -> false
            Just (AliasBody _ TAny _ _ _) -> false
            Just (AliasBody _ TUnknown _ _ _) -> false
            _ -> true) ->
          case resolve defs src of
            s'@(TConditional _ _ _ _ _) ->
              let target = fromMaybe dst (unfoldForwardCached defs dst)
              in relate projection resolve defs (depth + 1) path mode s' target
            s' ->
              compareAs projection resolve defs (depth + 1) path mode s' dst
      _, _ -> resolved projection resolve defs (depth + 1) path mode src dst

-- An object can span multiple alternatives even if no single arm
-- accepts its full tag type. Compare every possible combination of
-- discriminants, then check every matching arm with that refinement.
-- In particular, overlapping tags do not hide an incompatible payload.
coversDiscriminants :: Resolver -> Definitions -> Type -> (Type -> Type -> Boolean) -> Type -> Array Type -> Boolean
coversDiscriminants resolve defs owner check source arms = case source of
  TBoolean -> A.all (\value -> A.any (check value) arms) booleans
  TObject fs | A.any possible fs ->
    let member f = isNamed f && isPublic f
        fields = A.mapMaybe (\f -> if member f then Just { name: f.name, ty: read f } else Nothing) fs
    in cover fields
  TTuple _ slots | not (A.any restSlot slots) && A.any (variable <<< slotType) slots ->
    cover (A.mapWithIndex (\i s -> { name: show i, ty: slotType s }) slots)
  _ -> false
  where
  booleans = [TLiteral "false" TBoolean, TLiteral "true" TBoolean]
  read f = optional f.optional f.ty
  variable = case _ of
    TBoolean -> true
    TUnion _ -> true
    TNamed _ _ _ -> true
    TIndexed _ _ _ -> true
    TConditional _ _ _ _ _ -> true
    _ -> false
  possible f = isNamed f && (f.optional || variable f.ty)
  -- A target intersection contributes its combined property types, but
  -- the complete comparison still uses its original constituent types.
  candidate arm =
    let shape = case resolve defs arm of
          TIntersection ts -> intersectWith resolve defs ts
          other -> other
    in case source, shape of
      TObject _, TObject fs -> Just { arm, shape: fs }
      TTuple _ _, TTuple _ slots | not (A.any restSlot slots) ->
        let field i s = { name: show i, at: i, kind: NamedKey, numeric: true, optional: false, ty: slotType s }
        in Just { arm, shape: A.mapWithIndex field slots }
      _, _ -> Nothing
  -- Repeated aliases can hide a boolean or a union of literals.
  values t =
    let split v = case resolve defs v of
          TBoolean -> booleans
          TUnion parts -> parts
          _ -> [v]
    in case union (A.concatMap split (split t)) of
      TNever -> []
      TUnion parts -> parts
      v -> [v]
  literal = case _ of
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TUnique _ _ -> true
    TNull -> true
    TUndefined -> true
    _ -> false
  axis candidates field =
    let expected item = case fieldNamed field.name item.shape of
          Just f | isPublic f -> Just (resolve defs (read f))
          _ -> Nothing
        types = A.mapMaybe expected candidates
        concrete d t
          | d >= 16 = false
          | otherwise = case t of
              TUnion ts -> A.all (literal <<< resolve defs) ts
              TIntersection ts -> A.any (concrete (d + 1) <<< resolve defs) ts
              TBoolean -> true
              _ -> literal t
    in case A.uncons types of
      Just { head, tail } | A.any (concrete 0) types && A.any (not <<< sameType head) tail ->
        Just { name: field.name, choices: values field.ty }
      _ -> Nothing
  refine name value = case _ of
    TObject fs ->
      let replace f = if isNamed f && f.name == name then f { ty = value, optional = false } else f
      in TObject (map replace fs)
    TTuple info slots ->
      -- A slot may be absent. Refining its element cannot increase
      -- the minimum arity of the source tuple.
      let update i t | show i /= name = t
          update _ (TSlot at label opt rest _) = TSlot at label opt rest value
          update _ _ = value
      in TTuple info (A.mapWithIndex update slots)
    t -> t
  cover fields =
    let expandArm t = case resolve defs t of
          TUnion xs -> xs
          _ -> [t]
        candidates = A.mapMaybe candidate (A.concatMap expandArm arms)
        axes = A.mapMaybe (axis candidates) fields
        -- TS bounds this Cartesian product at 25. Check the bound before
        -- traversing combinations and avoid constructing the matrix.
        size total column = if total > 25 then total else total * A.length column.choices
        count = foldl size 1 axes
        visit i current remaining = case A.index axes i of
          Nothing ->
            let valid item =
                  -- An index signature still sees the full, unrefined tag.
                  let index f = case f.kind of
                        IndexKey _ _ -> true
                        _ -> false
                      indices = A.filter index item.shape
                  in check current item.arm && (A.null indices ||
                    indexCoverage resolve defs owner source indices && check source (TObject indices))
            in A.all valid remaining
          Just column ->
            let branch value =
                  let accepts item = case fieldNamed column.name item.shape of
                        Just f -> isPublic f && check value (read f)
                        _ -> false
                      matching = A.filter accepts remaining
                  in not (A.null matching) && visit (i + 1) (refine column.name value current) matching
            in A.all branch column.choices
    in A.length candidates > 1 && count > 1 && count <= 25 && visit 0 source candidates

-- Unconstrained parameters contribute unknown to an intersection.
-- A brand adds members without widening the primitive domain.
comparisonBound :: Resolver -> Definitions -> Array Type -> Maybe Type
comparisonBound resolve defs parts
  -- object excludes primitives and {} removes null and undefined.
  -- Resolve their intersection before dropping structural brands.
  | Just bound <- primitiveBound resolve defs parts = Just bound
comparisonBound resolve defs parts =
  let parameter (TNamed _ name []) | Just (Parameter _) <- lookupDef name defs = true
      parameter _ = false
      concrete t = case apparentWith resolve defs t of
        TUnknown -> false
        TAny -> false
        ref -> not (parameter ref)
  in if not (A.any parameter parts) then Nothing else
    let known = A.filter concrete parts
        domain = A.filter (primitiveResult <<< apparentWith resolve defs) known
    in case domain of
      [] -> case known of
        [] -> Just TUnknown
        [one] -> Just one
        _ | A.length known < A.length parts -> Just (TIntersection known)
        _ -> Nothing
      [one] -> Just one
      _ -> primitiveBound resolve defs domain

-- Only reads can use the intersection of the parameters' upper bounds.
-- Restrict this proof to primitive domains, where an overlap is either
-- empty or one of its two operands. Branded and structural types still
-- need the regular relation. Never replace a type parameter on a write.
primitiveBound :: Resolver -> Definitions -> Array Type -> Maybe Type
primitiveBound resolve defs parts =
  if A.any parameter parts then case A.uncons parts of
    Just { head, tail } -> do
      initial <- alternatives 0 head
      map union (foldl combine (Just initial) tail)
    Nothing -> Nothing
  else Nothing
  where
  parameter (TNamed _ name []) | Just (Parameter _) <- lookupDef name defs = true
  parameter _ = false
  alternatives depth t
    | depth >= 64 = Nothing
    | otherwise = case resolve defs t of
        TNamed _ name [] | Just (Parameter bound) <- lookupDef name defs -> alternatives (depth + 1) bound
        TUnion xs | A.length xs <= 64 -> traverse (atom <<< resolve defs) xs
        other -> map A.singleton (atom other)
  atom t = case t of
    TLiteral _ _ -> Just t
    TObject [] -> Just t
    TNonPrimitive -> Just t
    TUndefined -> Just t
    TNull -> Just t
    _ | primitiveMatch t t -> Just t
    _ -> Nothing
  meet x y = case x, y of
    TNull, TNull -> Just TNull
    TUndefined, TUndefined -> Just TUndefined
    TNull, _ -> Nothing
    _, TNull -> Nothing
    TUndefined, _ -> Nothing
    _, TUndefined -> Nothing
    TObject [], _ -> Just y
    _, TObject [] -> Just x
    TNonPrimitive, TNonPrimitive -> Just TNonPrimitive
    TLiteral _ _, TLiteral _ _ | sameType x y -> Just x
    TLiteral _ base, _ | primitiveMatch base y -> Just x
    _, TLiteral _ base | primitiveMatch x base -> Just y
    _, _ | primitiveMatch x y -> Just x
    _, _ -> Nothing
  combine result next = do
    left <- result
    right <- alternatives 0 next
    if A.length left * A.length right > 4096 then Nothing
    else Just (A.nubByEq sameType (A.concatMap (\x -> A.mapMaybe (meet x) right) left))

-- A parameter constrained to A | B need not be assignable to either
-- individual arm. Check its upper bound against the union as a whole.
boundFits :: Comparison
boundFits projection resolve defs depth path mode (TNamed _ name []) dst = case lookupDef name defs of
  Just (Parameter bound) | not (inferred bound) -> compareAs projection resolve defs depth path mode bound dst
  _ -> false
boundFits projection resolve defs depth path mode (TIntersection parts) dst = case primitiveBound resolve defs parts of
  Just bound -> compareAs projection resolve defs depth path mode bound dst
  -- A constituent may satisfy the entire union without being confined
  -- to one arm. Retain its complete constraint for this comparison.
  _ -> not (comparing projection) && A.any (\part -> compareAs projection resolve defs depth path mode part dst) parts
boundFits projection resolve defs depth path mode (TIndexed _ owner key) dst
  | Just ty <- readBound resolve defs owner key = compareAs projection resolve defs depth path mode ty dst
boundFits projection resolve defs depth path mode src@(TNamed _ "Awaited" [_]) dst
  | isBuiltinDef defs "Awaited" =
      let bound = apparentWith resolve defs src
      in not (sameType bound src) && compareAs projection resolve defs depth path mode bound dst
boundFits _ _ _ _ _ _ _ _ = false

-- Comparing a projection such as T extends Row["name"] against a
-- literal union must not re-project T's constraint once per target.
-- Only bypass the structural relation when both sides consist entirely
-- of string literals, which compare by their unquoted values.
literalSubset :: Resolver -> Definitions -> Type -> Array Type -> Maybe Boolean
literalSubset resolve defs src target = do
  let values types =
        let strings = A.mapMaybe (\t -> case t of
              TLiteral raw TString -> Just (unquote raw)
              _ -> Nothing) types
        in if A.length strings == A.length types then Just strings else Nothing
      source = case src of
        TNamed _ name [] | Just (Parameter bound) <- lookupDef name defs -> resolve defs bound
        _ -> src
  case source of
    TUnion ts -> do
      xs <- values ts
      ys <- values target
      let names = Set.fromFoldable ys
      pure (A.all (\x -> Set.member x names) xs)
    _ -> Nothing

-- Avoid distributing identical union constituents, including an
-- optional member's undefined arm. Keep reordering and non-identical
-- projections on the regular assignment path.
sameArguments :: Array Type -> Array Type -> Boolean
sameArguments xs ys =
  let go i = case A.index xs i, A.index ys i of
        Just x, Just y | sameArgument x y -> go (i + 1)
        Nothing, Nothing -> true
        _, _ -> false
  in A.length xs == A.length ys && go 0

-- Sibling fields see the same definitions, alias path and depth. Keep
-- successful applications local to that one object comparison. A tree
-- with two children of the same type then needs one descent per level.
-- Match the arguments directly. A printed type can hide symbol identity.
data Passed = Passed SignatureMode Type Type

proved :: SignatureMode -> Type -> Type -> Passed -> Boolean
proved mode source target (Passed prior src dst) =
  mode == prior && equivalent source src && equivalent target dst
  where
  equivalent a@(TFunction _ _ _) b@(TFunction _ _ _) = identicalSignature a b
  equivalent a b = sameArgument a b

-- A weak target has properties, all optional, and no index, call or
-- construct signatures. A source with a known shape must still have a
-- common property. Empty shapes and pure index signatures are exempt.
isOptionalWeakProperty :: Field -> Boolean
isOptionalWeakProperty f = f.optional && case f.kind of
  IndexKey _ _ -> false
  _ -> not (isCall f || isConstruct f)

isAllOptionalWeakObj :: Type -> Boolean
isAllOptionalWeakObj = case _ of
  TObject fs -> not (A.null fs) && A.all isOptionalWeakProperty fs
  _ -> false

disjointWeakObj :: Type -> Type -> Array Field -> Boolean
disjointWeakObj source dst fields =
  if A.null fields then false
  else
    let isWeak = if A.length fields >= 8 then reuseTypeFlag 19 dst isAllOptionalWeakObj else A.all isOptionalWeakProperty fields
    in if not isWeak then false
       else
         let common actual =
               let nA = A.length actual
                   nF = A.length fields
               in if nA * nF <= 64 then A.any (\f -> A.any (sameField f) fields) actual
                  else
                    let idx = fieldIndexOf dst
                        go i
                          | i >= nA = false
                          | otherwise = case A.index actual i of
                              Nothing -> false
                              Just f
                                | isNamed f && not (privateField f) ->
                                    case Names.lookupGroup f.name idx of
                                      Names.GroupNone -> go (i + 1)
                                      _ -> true
                                | otherwise -> A.any (sameField f) fields || go (i + 1)
                    in go 0
             concrete f = isNamed f || isCall f || isConstruct f
             array t = not (A.any (\f -> f.numeric || not (isNothing (Library.member t f.name))) fields)
             primitive t = not (A.any (\f -> not (isNothing (Library.member t f.name))) fields)
         in case source of
           TObject fs -> A.any concrete fs && not (common fs)
           TFunction _ _ _ -> true
           TArray _ -> array source
           TReadonlyArray _ -> array source
           TTuple { readonly: ro } xs -> array (if ro then TReadonlyArray (tupleElement xs) else TArray (tupleElement xs))
           TLiteral _ base -> primitive base
           TString -> primitive TString
           TBoolean -> primitive TBoolean
           TNumber -> primitive TNumber
           TBigInt -> primitive TBigInt
           TSymbol -> primitive TSymbol
           TUnique _ _ -> primitive TSymbol
           _ -> false

isWeakTarget :: Type -> Boolean
isWeakTarget ty = case ty of
  TObject fs -> not (A.null fs) && (if A.length fs >= 8 then reuseTypeFlag 19 ty isAllOptionalWeakObj else A.all isOptionalWeakProperty fs)
  _ -> false

disjointWeak :: Type -> Array Field -> Boolean
disjointWeak source fields = if A.null fields || not (A.all isOptionalWeakProperty fields) then false else
  let common actual =
        if A.length actual * A.length fields <= 64 then A.any (\f -> A.any (sameField f) fields) actual
        else let fs = fieldSet fields (A.length actual) in A.any (hasField fs) actual
      concrete f = isNamed f || isCall f || isConstruct f
      array t = not (A.any (\f -> f.numeric || not (isNothing (Library.member t f.name))) fields)
      primitive t = not (A.any (\f -> not (isNothing (Library.member t f.name))) fields)
  in case source of
    TObject fs -> A.any concrete fs && not (common fs)
    TFunction _ _ _ -> true
    TArray _ -> array source
    TReadonlyArray _ -> array source
    TTuple { readonly: ro } xs -> array (if ro then TReadonlyArray (tupleElement xs) else TArray (tupleElement xs))
    TLiteral _ base -> primitive base
    TString -> primitive TString
    TBoolean -> primitive TBoolean
    TNumber -> primitive TNumber
    TBigInt -> primitive TBigInt
    TSymbol -> primitive TSymbol
    TUnique _ _ -> primitive TSymbol
    _ -> false

-- Namespaces and modules qualify the lookup key but are not part of
-- the declared enum name. Regular enums compare directionally. Every
-- source member must be present in the target with a compatible value.
canonicalEnum :: Definitions -> String -> String
canonicalEnum defs = go 0
  where
  go d name
    | d >= 8 = name
    | otherwise = case lookupDef name defs of
        Just (AliasBody [] (TNamed _ target []) _ _ _) | target /= name -> go (d + 1) target
        _ -> name

compatibleEnum :: Definitions -> String -> String -> Boolean
compatibleEnum defs a b
  | a == b = true
  | otherwise =
      let ca = canonicalEnum defs a
          cb = canonicalEnum defs b
      in if ca == cb then true
         else if enumIdentifier ca /= enumIdentifier cb then false
         else case lookupDef ca defs, lookupDef cb defs of
           Just (AliasBody _ (TUnion xs) _ _ _), Just (AliasBody _ (TUnion ys) _ _ _) ->
             let matches (TEnumMember _ key x tx) (TEnumMember _ other y ty) =
                   key == other && not (x.constant || y.constant) && primitiveMatch tx ty &&
                     case x.literal, y.literal of
                       Just l, Just r -> sameCooked l r
                       _, _ -> primitiveMatch tx TNumber
                 matches _ _ = false
             in A.all (\x -> A.any (matches x) ys) xs
           _, _ -> false

enumIdentifier :: String -> Maybe String
enumIdentifier name = A.last (split (Pattern ".") (describeType (TNamed (-1) name [])))

-- A whole enum can relate to another even if its ambient members
-- have unknown numeric values. A single such member is only assignable
-- to the same member of a compatible enum. Keep ordinary unions on the
-- distribution path, including any selection of just some members.
wholeEnum :: Definitions -> Array Type -> Maybe String
wholeEnum defs ts = case A.head ts of
  Just (TEnumMember name _ _ _)
    | A.length ts > 1, Just (AliasBody [] (TUnion members) _ _ _) <- lookupDef name defs
    , A.length members == A.length ts, A.all identity (A.zipWith same ts members) -> Just name
  _ -> Nothing
  where
  same (TEnumMember x key _ _) (TEnumMember y other _ _) = x == y && key == other
  same _ _ = false

apparentWith :: Resolver -> Definitions -> Type -> Type
apparentWith resolve defs = apparentWithPathUsing [] resolve resolve defs

apparentWithUsing :: Resolver -> Resolver -> Definitions -> Type -> Type
apparentWithUsing fullResolve resolve defs = apparentWithPathUsing [] fullResolve resolve defs

apparentWithPath :: Array String -> Resolver -> Definitions -> Type -> Type
apparentWithPath initPath resolve defs = apparentWithPathUsing initPath resolve resolve defs

apparentWithPathUsing :: Array String -> Resolver -> Resolver -> Definitions -> Type -> Type
apparentWithPathUsing initPath fullResolve resolve defs = go initPath
  where
  stripNullish ty = case resolve defs ty of
    TNull -> TNever
    TUndefined -> TNever
    TUnion ts -> union (map stripNullish ts)
    other -> other
  go path t
    | A.length path >= 16 = t
    | otherwise = case resolve defs t of
        ref@(TNamed _ "Awaited" [arg]) | isBuiltinDef defs "Awaited" && not (A.elem "#awaited" path) ->
          let argBound = apparentWithPathUsing (A.cons "#awaited" path) fullResolve fullResolve defs arg.ty
          in if sameType argBound arg.ty then ref
             else go (A.cons "#awaited" path) (fullResolve defs (TNamed (-1) "Awaited" [{ at: -1, ty: argBound }]))
        ref@(TNamed _ name _) -> case lookupDef name defs of
          Just (Parameter bound) | not (inferred bound) && not (A.elem name path) -> go (A.cons name path) bound
          _ -> ref
        idx@(TIndexed _ o k) -> case readBoundWith (A.cons "#idx" path) fullResolve defs o k of
          Just bound | not (sameType bound idx) -> go (A.cons "#idx" path) bound
          _ -> idx
        TIntersection parts ->
          let nParts = A.length parts
              isDefinitelyEmpty = case _ of
                TObject [] -> true
                TNonNullUnknown -> true
                _ -> false
              isDefinitelyNonEmpty = case _ of
                TObject fs -> not (A.null fs)
                TFunction _ _ _ -> true
                TArray _ -> true
                TReadonlyArray _ -> true
                TTuple _ _ -> true
                TString -> true
                TNumber -> true
                TBoolean -> true
                TBigInt -> true
                TSymbol -> true
                TUnique _ _ -> true
                TLiteral _ _ -> true
                TEnumMember _ _ _ _ -> true
                TTemplate _ _ -> true
                TNull -> true
                TUndefined -> true
                TVoid -> true
                TNever -> true
                TAny -> true
                TUnknown -> true
                TNonPrimitive -> true
                _ -> false
              scanInter i hasEmpty nonEmptyCount singlePart
                | i >= nParts =
                    if hasEmpty && nonEmptyCount == 1 then
                      case singlePart of
                        Just one ->
                          let nextPath = A.cons "#nn" path
                              b = conditionalUpperWith nextPath resolve defs 0 (go nextPath one)
                              stripped = stripNullish b
                          in if sameType one stripped then TIntersection parts else stripped
                        Nothing -> TIntersection parts
                    else TIntersection parts
                | otherwise = case A.index parts i of
                    Nothing -> scanInter nParts hasEmpty nonEmptyCount singlePart
                    Just p
                      | isDefinitelyEmpty p -> scanInter (i + 1) true nonEmptyCount singlePart
                      | isDefinitelyNonEmpty p ->
                          if nonEmptyCount >= 1 then TIntersection parts
                          else scanInter (i + 1) hasEmpty 1 (Just p)
                      | otherwise -> case resolve defs p of
                          TObject [] -> scanInter (i + 1) true nonEmptyCount singlePart
                          TNonNullUnknown -> scanInter (i + 1) true nonEmptyCount singlePart
                          _ ->
                            if nonEmptyCount >= 1 then TIntersection parts
                            else scanInter (i + 1) hasEmpty 1 (Just p)
          in scanInter 0 false 0 Nothing
        cond@(TConditional binder probe bound yes no)
          | not (A.elem "#cond" path)
          , not (hasInference bound)
          , not (case probe of
              TKeyOf _ ->
                sameType no TNever && (sameType yes probe || (binder /= "" && case yes of
                  TNamed _ yn [] -> yn == binder
                  _ -> false))
              TNamed _ n [] | Just (Parameter _) <- lookupDef n defs ->
                sameType no TNever && (sameType yes probe || (binder /= "" && case yes of
                  TNamed _ yn [] -> yn == binder
                  _ -> false))
              _ -> false) ->
          let upper = conditionalUpperWith (A.cons "#cond" path) resolve defs 0 cond
          in if sameType upper cond then cond else upper
        ty -> ty

conditionalUpper :: Resolver -> Definitions -> Int -> Type -> Type
conditionalUpper resolve defs d t = conditionalUpperWith [] resolve defs d t

conditionalUpperWith :: Array String -> Resolver -> Definitions -> Int -> Type -> Type
conditionalUpperWith path resolve defs d t
  | d >= 8 || A.length path >= 16 = t
  | otherwise =
      let stepIn dScope b = conditionalUpperWith path resolve dScope (d + 1) (apparentWithPath path resolve dScope b)
          step = stepIn defs
      in case t of
      TUnion ts -> union (map (conditionalUpperWith path resolve defs (d + 1)) ts)
      TConditional binder probe bound yes no | not (hasInference bound) ->
        let subst = if binder == "" then identity else substitute (Map.singleton binder probe)
            y0 = subst yes
            n0 = subst no
            isPrimBound = case resolve defs bound of
              TString -> true
              TNumber -> true
              TSymbol -> true
              TBoolean -> true
              TBigInt -> true
              TLiteral _ _ -> true
              _ -> false
            y1 = if sameType y0 probe || sameType (resolve defs y0) (resolve defs probe)
                 then (if isPrimBound then bound else intersectTypes [y0, bound])
                 else y0
            trueDefs = case probe of
              TNamed _ n [] | Just (Parameter prior) <- lookupDef n defs, not (sameType probe bound) ->
                let narrowed = if inferred prior then bound else intersectTypes [prior, bound]
                in Map.insert n (Parameter narrowed) defs
              _ -> defs
        in union [stepIn trueDefs y1, stepIn defs n0]
      cond@(TConditional binder probe bound yes no) ->
        let probeBound = apparentWithPath path resolve defs probe
            mapArrMaybe :: forall a. (a -> Maybe a) -> Array a -> Maybe (Array a)
            mapArrMaybe f xs = loop 0 false []
              where
              loop i changed acc = case A.index xs i of
                Nothing -> if changed then Just acc else Nothing
                Just x -> case f x of
                  Just x' ->
                    let acc' = if changed then acc else A.take i xs
                    in loop (i + 1) true (A.snoc acc' x')
                  Nothing -> loop (i + 1) changed (if changed then A.snoc acc x else acc)
            widenCovariant cd _ | cd >= 12 = Nothing
            widenCovariant cd ty = case ty of
              TNamed _ n []
                | Just (Parameter b) <- lookupDef n defs, not (inferred b) ->
                    let app = apparentWithPath path resolve defs ty
                    in if sameType app ty then Nothing else Just app
              TObject fs ->
                map TObject (mapArrMaybe (\f -> if isNamed f then map (\t' -> f { ty = t' }) (widenCovariant (cd + 1) f.ty) else Nothing) fs)
              TUnion ts -> map TUnion (mapArrMaybe (widenCovariant (cd + 1)) ts)
              TIntersection ts -> map TIntersection (mapArrMaybe (widenCovariant (cd + 1)) ts)
              TArray u -> map TArray (widenCovariant (cd + 1) u)
              TReadonlyArray u -> map TReadonlyArray (widenCovariant (cd + 1) u)
              TTuple info ts -> map (TTuple info) (mapArrMaybe (widenCovariant (cd + 1)) ts)
              TSlot at n o r u -> map (TSlot at n o r) (widenCovariant (cd + 1) u)
              _ -> Nothing
            boundWidened = widenCovariant 0 bound
            probeChanged = not (sameType probeBound probe)
            boundChanged = isJust boundWidened
            fallbackInfs _ =
              let infs = inferences bound
                  boundOf p = if inferred p.constraint then impliedInferenceConstraint defs bound p.name else Just p.constraint
                  hasBound = A.any (isJust <<< boundOf) infs
                  infSubst = foldl (\acc p -> Map.insert p.name (fromMaybe TUnknown (boundOf p)) acc) Map.empty infs
                  subst = if binder == "" then infSubst else Map.insert binder probe infSubst
                  y0 = substitute subst yes
                  n0 = substitute subst no
              in if not hasBound then cond
                 else union [step y0, step n0]
        in if probeChanged || boundChanged then
             let bound' = fromMaybe bound boundWidened
                 reduced = resolve defs (TConditional binder probeBound bound' yes no)
                 n0 = if binder == "" then no else substitute (Map.singleton binder probeBound) no
             in if isAny reduced || sameType reduced TUnknown || sameType reduced cond then fallbackInfs unit
                else case reduced of
                  TConditional _ _ _ _ _ -> fallbackInfs unit
                  _ | not boundChanged || sameType n0 TNever -> step reduced
                  _ -> union [step reduced, step n0]
           else fallbackInfs unit
      other -> other

-- A read through a constrained parameter has the corresponding property
-- as an upper bound. Keep the symbolic access itself for inference and
-- for writes, where the actual specialization may require a narrower type.
readBound :: Resolver -> Definitions -> Type -> Type -> Maybe Type
readBound resolve defs owner key = readBoundWith [] resolve defs owner key

readBoundWith :: Array String -> Resolver -> Definitions -> Type -> Type -> Maybe Type
readBoundWith path resolve defs owner key
  | A.length path >= 16 = Nothing
  | otherwise =
  let base = conditionalUpperWith path resolve defs 0 (apparentWithPath path resolve defs owner)
      rawKey = apparentWithPath path resolve defs key
      validMappedKeys own m = case resolve defs m.keys of
        TKeyOf _ -> true
        TNamed _ kn [] | Just (Parameter kb) <- lookupDef kn defs ->
          not (sameType (TNamed (-1) kn []) own) && validKey (resolve defs kb)
        other -> validKey other
      peelMappedKey d k
        | d >= 6 = k
        | otherwise = case k of
            TKeyOf inner -> case Mapped.filteredKeyDomain resolve (apparentWithPath path resolve) defs inner of
              Just dom | not (sameType dom k) ->
                case apparentWithPath path resolve defs inner of
                  TMapped m | not (validMappedKeys inner m) -> k
                  _ -> peelMappedKey (d + 1) (resolve defs dom)
              _ -> k
            TUnion parts -> union (map (peelMappedKey (d + 1)) parts)
            other -> other
      sameOwner inner = sameType inner owner || case resolve defs owner of
        TIntersection ps -> A.any (sameType inner) ps
        _ -> false
      matchesKey k = case k of
        TKeyOf inner -> sameOwner inner
        TIntersection parts -> A.any matchesKey parts
        TUnion parts -> not (A.null parts) && A.all matchesKey parts
        TConditional binder probe _ yes no ->
          let armOk a = sameType a TNever || matchesKey a || (binder /= "" && sameType a (TNamed (-1) binder []) && matchesKey probe)
          in armOk yes && armOk no
        _ -> false
      matchesOwner k = case resolve defs k of
        TKeyOf inner -> sameOwner inner || matchesKey (peelMappedKey 0 k) ||
          (not (sameType base owner) && case resolve defs inner of
            TIndexed _ io ik | Just innerBound <- writeBound resolve defs io ik
              , not (sameType innerBound inner) ->
                compareTypes Direct resolve defs 0 [] base innerBound
            _ -> false)
        TUnion parts | not (A.null parts) -> A.all matchesOwner parts
        TIntersection parts -> A.any matchesOwner parts
        TConditional binder probe _ yes no ->
          let armOk a = sameType a TNever || matchesOwner a || (binder /= "" && sameType a (TNamed (-1) binder []) && matchesOwner probe)
          in armOk yes && armOk no
        _ -> false
      keyOfOwner = case rawKey of
        TKeyOf _ | matchesOwner rawKey -> Just owner
        TIntersection parts | A.any matchesOwner parts -> Just owner
        TUnion parts | not (A.null parts) && A.all matchesOwner parts -> Just owner
        TConditional _ _ _ _ _ | matchesOwner rawKey -> Just owner
        _ -> Nothing
      index = case rawKey of
        TKeyOf _ -> peelMappedKey 0 rawKey
        TIntersection parts -> case A.find matchesOwner parts of
          Just t -> peelMappedKey 0 t
          Nothing -> rawKey
        other -> other
      stringIndexOf d t
        | d >= 8 = Nothing
        | otherwise = case resolve defs t of
            TObject fs -> map _.ty (indexField (resolve defs) TString fs)
            TIntersection parts -> case A.mapMaybe (stringIndexOf (d + 1)) parts of
              [] -> Nothing
              ts -> Just (intersectTypes ts)
            TUnion parts | not (A.null parts) -> map union (traverse (stringIndexOf (d + 1)) parts)
            _ -> Nothing
      indexedFallback = case keyOfOwner of
        Just _ ->
          case base of
            TMapped m | inferred m.rename && validMappedKeys owner m ->
              Just (optional (mappedOptional m.optional false) (substitute (Map.singleton m.name key) m.value))
            _ -> case Mapped.indexValues defs (resolve defs) owner of
              TUnknown -> stringIndexOf 0 base
              values -> Just values
        Nothing -> Nothing
  in if sameType index TNever then Just TNever
     else case base of
       TNamed _ n [] | Just (Parameter _) <- lookupDef n defs -> indexedFallback
       _ | sameType base owner && sameType index key -> indexedFallback
       _ -> case project (resolve defs) base index of
         Just t -> Just t
         Nothing -> case index of
           TIntersection parts -> case A.mapMaybe (project (resolve defs) base) parts of
             [] -> indexedFallback
             ts -> Just (intersectTypes ts)
           _ -> indexedFallback

-- A writable projection needs a declared property on the constraint.
-- A string index signature alone cannot guarantee a particular key in T.
-- A union of possible keys requires a value acceptable at every position.
writeBound :: Resolver -> Definitions -> Type -> Type -> Maybe Type
writeBound resolve defs owner key =
  let projectOn boundOwner =
        let -- A numeric signature also covers fixed array and tuple indices.
            visible f = case f.kind of
              IndexKey _ t -> sameType (resolve defs t) TNumber
              _ -> true
            base = case boundOwner of
              TObject fs -> TObject (A.filter visible fs)
              t -> t
            projectKey k = case k of
              TLiteral _ _ -> project (resolve defs) base k
              TUnique _ _ -> project (resolve defs) base k
              TNumber -> case base of
                TArray _ -> project (resolve defs) base k
                TReadonlyArray _ -> project (resolve defs) base k
                TTuple _ _ -> project (resolve defs) base k
                TObject fs | A.any (\f -> case f.kind of
                  IndexKey _ t -> sameType (resolve defs t) TNumber
                  _ -> false) fs -> project (resolve defs) base k
                _ -> Nothing
              -- Avoid reducing open string domains here.
              _ -> Nothing
        in case apparentWith resolve defs key of
          TUnion keys -> map intersectTypes (traverse projectKey keys)
          k -> projectKey k
  in case resolve defs owner of
    resParam@(TNamed _ name []) | Just (Parameter _) <- lookupDef name defs ->
      projectOn (apparentWith resolve defs resParam)
    TIndexed _ innerOwner innerKey ->
      writeBound resolve defs innerOwner innerKey >>= \boundOwner ->
        projectOn (resolve defs boundOwner)
    TIntersection parts ->
      let appParts = map (apparentWith resolve defs) parts
      in projectOn (intersectWith resolve defs appParts)
    resCond@(TConditional _ _ _ _ _) ->
      let boundOwner = conditionalUpper resolve defs 0 resCond
      in if sameType boundOwner resCond then Nothing else projectOn boundOwner
    _ -> Nothing

-- An unresolved distributive conditional can be checked as a target
-- only when its result arms do not depend on the distributed parameter.
-- A naked parameter without an explicit binder may have crossed a
-- statement block. Its local captures cannot be ruled out here.
conditionalTargets :: Definitions -> Type -> Maybe (Array Type)
conditionalTargets defs (TConditional binder probe test yes no) =
  if hasInference test || local || binder /= "" && (depends test || depends yes || depends no) then Nothing
  else case test of
    TUnknown -> Just [yes]
    TAny -> Just [yes]
    _ -> Just [yes, no]
  where
  local = case probe of
    TNamed _ n [] | binder == "", Just (Parameter _) <- lookupDef n defs ->
      memberDef "@inBlock" defs || mayReferTo (_ == n) test || mayReferTo (_ == n) yes || mayReferTo (_ == n) no
    _ -> false
  depends (TObject fields) = A.any member fields
  depends (TFunction ns _ _) | A.any (\p -> p.name == binder) ns = false
  depends t = mayReferTo (_ == binder) t
  member f = case f.kind of
    NamedKey -> depends f.ty
    ReadonlyKey -> depends f.ty
    MethodKey -> depends f.ty
    _ -> true
conditionalTargets _ _ = Nothing

fieldsVisibilityCompatible :: Field -> Field -> Boolean
fieldsVisibilityCompatible expected f = case expected.kind of
  ClassProperty owner "private-id" _ -> case f.kind of
    ClassProperty other "private-id" _ -> owner == other
    _ -> false
  ClassProperty owner "private" _ -> case f.kind of
    ClassProperty other "private" _ -> owner == other
    _ -> false
  ClassProperty owner "protected" _ -> case f.kind of
    ClassProperty other access _ -> access /= "private" && owner == other
    _ -> false
  _ ->
    if isConstruct expected && isConstruct f then
      let access kind = case kind of
            ClassConstructor info -> info.access
            AbstractClass info _ -> info.access
            _ -> "public"
          allowed = case access expected.kind of
            "private" -> true
            "protected" -> access f.kind /= "private"
            _ -> access f.kind == "public"
      in allowed && (abstractConstructor expected || not (abstractConstructor f))
    else isPublic expected && isPublic f

containsIndexedType :: Type -> Type -> Boolean
containsIndexedType needle = go
  where
  go t = case t of
    TIndexed _ b k -> sameType t needle || go b || go k
    TNamed _ _ args -> A.any (go <<< _.ty) args
    TKeyOf o -> go o
    TMapped m -> go m.keys || go m.rename || go m.value
    TConditional _ p t0 y0 n0 -> go p || go t0 || go y0 || go n0
    TArray x -> go x
    TReadonlyArray x -> go x
    TTemplate _ ps -> A.any (go <<< _.ty) ps
    TSlot _ _ _ _ x -> go x
    TTuple _ xs -> A.any go xs
    TUnion xs -> A.any go xs
    TIntersection xs -> A.any go xs
    TObject fs -> A.any (go <<< _.ty) fs
    TFunction _ ps ret -> go ret || A.any (go <<< _.ty) ps
    _ -> false

replaceIndexedType :: Type -> Type -> Type -> Type
replaceIndexedType needle replacement = go
  where
  go t = case t of
    TIndexed at b k -> if sameType t needle then replacement else TIndexed at (go b) (go k)
    TNamed at n args -> TNamed at n (map (\a -> a { ty = go a.ty }) args)
    TKeyOf o -> TKeyOf (go o)
    TMapped m -> TMapped (m { keys = go m.keys, rename = go m.rename, value = go m.value })
    TConditional b p t0 y0 n0 -> TConditional b (go p) (go t0) (go y0) (go n0)
    TArray x -> TArray (go x)
    TReadonlyArray x -> TReadonlyArray (go x)
    TTemplate h ps -> TTemplate h (map (\p -> p { ty = go p.ty }) ps)
    TSlot at n o r x -> TSlot at n o r (go x)
    TTuple ro xs -> TTuple ro (map go xs)
    TUnion xs -> TUnion (map go xs)
    TIntersection xs -> TIntersection (map go xs)
    TObject fs -> TObject (map (mapField go) fs)
    TFunction ns ps ret -> TFunction ns (map (\p -> p { ty = go p.ty }) ps) (go ret)
    other -> other

relate :: Comparison
relate projection resolve defs depth path mode src dst =
  relateWith false projection resolve defs depth path mode src dst

relateWith :: Boolean -> Comparison
relateWith requireOpt projection resolve defs depth path mode src dst =
  let check a b = compareTypes projection resolve defs depth path a b
      signature a b = compareAs projection resolve defs depth path mode a b
      preserveSubSrc d a b =
        if not requireOpt then compareAs projection resolve defs d path mode a b
        else case a, resolve defs b of
          TObject _, p@(TObject _) -> relateWith true projection resolve defs d path mode a p
          TObject _, p@(TIntersection _) -> relateWith true projection resolve defs d path mode a p
          _, _ -> compareAs projection resolve defs d path mode a b
      conditionalTargetsOk probe test targets =
        let yesOk t = check src t || case probe of
              TIndexed _ _ _ | not (sameType probe test), containsIndexedType probe t ->
                let fresh = "#narrow" <> show depth
                    prior = apparentWith resolve defs probe
                    narrowed = if isAny prior || sameType prior TUnknown || inferred prior then test
                               else TIntersection [prior, test]
                in compareTypes projection resolve (Map.insert fresh (Parameter narrowed) defs) (depth + 1) path src
                     (replaceIndexedType probe (TNamed (-1) fresh []) t)
              _ -> false
        in case targets of
          [t] -> yesOk t
          [t, f] -> yesOk t && check src f
          _ -> A.all (\t -> check src t) targets
      -- The overload matrix compares erased signatures on both sides.
      -- A single pair still uses contextual instantiation below.
      several predicate fields = scan 0 false
        where
        scan idx seen = case A.index fields idx of
          Nothing -> false
          Just f ->
            if predicate f then
              if seen then true else scan (idx + 1) true
            else scan (idx + 1) seen
      hasOverloadedMembers ty = case ty of
        TObject fs ->
          let n = A.length fs
          in if n < 2 then false
             else if n <= 4 then hasOverloadedFields fs
             else reuseTypeFlag 12 ty hasOverloadedObj
        _ -> false
      isDataField f = case f.kind of
        NamedKey -> notFn f.ty
        ReadonlyKey -> notFn f.ty
        ClassProperty _ _ info -> not info.method && notFn f.ty
        _ -> false
        where
        notFn (TFunction _ _ _) = false
        notFn _ = true
      properties pass srcOvl dstOvl names dstNames actual targets i prior = case A.index targets i of
        Nothing -> true
        Just expected
          | pass /= 0 && (pass == 1) /= isDataField expected ->
              properties pass srcOvl dstOvl names dstNames actual targets (i + 1) prior
        Just expected -> case expected.kind of
          ClassProperty _ "private-id" { isStatic: true } ->
            properties pass srcOvl dstOvl names dstNames actual targets (i + 1) prior
          IndexKey _ key ->
            let targetKey = resolve defs key
                matches = sourceIndexMatches (resolve defs) targetKey actual
                hasCoveringIndex = A.any (\f -> case f.kind of
                  IndexKey _ base -> indexAccepts (resolve defs base) targetKey
                  _ -> false) actual
                compatible f = case f.kind of
                  IndexKey _ base | matches base -> check f.ty expected.ty
                  _ | not hasCoveringIndex && isNamed f && indexAccepts targetKey (TLiteral (show f.name) TString) ->
                    let propTy = case targetKey of
                          TString | f.optional ->
                            let stripped = case resolve defs f.ty of
                                  TUndefined -> TNever
                                  TUnion ts -> union (A.filter (\t -> case resolve defs t of
                                    TUndefined -> false
                                    _ -> true) ts)
                                  other -> other
                            in if sameType stripped TNever then f.ty else stripped
                          TString -> f.ty
                          _ -> optional f.optional f.ty
                    in check propTy expected.ty
                  _ -> true
            in A.all compatible actual && properties pass srcOvl dstOvl names dstNames actual targets (i + 1) prior
          _ ->
            let expectedPlainPublic = isPlainPublicKind expected.kind
                visibility f = (expectedPlainPublic && isPlainPublicKind f.kind) || fieldsVisibilityCompatible expected f
                targetMode =
                  if expected.at >= 0 && case expected.kind of
                      ClassKey -> true
                      ClassConstructor _ -> true
                      AbstractClass _ _ -> true
                      _ -> false
                  then Method
                  else methodTarget expected.kind
                overloaded _
                  | not srcOvl && not dstOvl = false
                  | isCall expected = (srcOvl && several isCall actual) || (dstOvl && several isCall targets)
                  | isConstruct expected = (srcOvl && several isConstruct actual) || (dstOvl && several isConstruct targets)
                  | isNamed expected, TFunction _ _ _ <- expected.ty =
                      let sameMethodField f = isNamed f && f.name == expected.name && case f.ty of
                            TFunction _ _ _ -> true
                            _ -> false
                          severalInIndex table name = case Names.lookupGroup name table of
                            Names.GroupMany fs -> go fs false
                              where
                              go Nil _ = false
                              go (Cons f rest) seen =
                                if sameMethodField f then (if seen then true else go rest true)
                                else go rest seen
                            _ -> false
                          overloadedActual =
                            srcOvl && case names of
                              Just table -> severalInIndex table expected.name
                              Nothing -> several sameMethodField actual
                          overloadedTarget =
                            dstOvl && case dstNames of
                              Just table -> severalInIndex table expected.name
                              Nothing ->
                                if A.length targets >= 16 then severalInIndex (fieldIndexOf dst) expected.name
                                else several sameMethodField targets
                      in overloadedActual || overloadedTarget
                  | otherwise = false
                bivarInstantiatedMethod source target =
                  if targetMode /= Method then false
                  else case A.head path, source, target of
                    Just (Compared ancDepth (TNamed _ x as) (TNamed _ y bs)), TFunction [] ps1 r1, TFunction [] ps2 r2
                      | (not (A.null as) || not (A.null bs)) && not (overloaded unit) ->
                        let uninstantiatedParam name = case lookupDef name defs of
                              Just (AliasBody qs (TObject fs) _ _ _) | not (A.null qs) ->
                                case A.find (\f -> isNamed f && f.name == expected.name) fs of
                                  Just { ty: TFunction _ ups _ } ->
                                    A.any (\up -> case up.ty of
                                      TNamed _ pn [] -> A.any (\q -> q.name == pn) qs
                                      _ -> false) ups
                                  _ -> false
                              _ -> false
                            fitsParam p q = check p.ty q.ty || check q.ty p.ty
                            fitsRet = case r2 of
                              TVoid -> true
                              _ -> check (returnValue r1) r2
                        in markAssumedAt ancDepth
                           ((uninstantiatedParam x || uninstantiatedParam y)
                           && A.length ps1 <= A.length ps2
                           && A.all identity (A.zipWith fitsParam ps1 ps2)
                           && fitsRet)
                    _, _, _ -> false
                acceptAt d sameDeclField source target =
                  -- Reopened methods can repeat the same instantiation
                  -- under different names. Share only proven comparisons
                  -- with identical binders, constraints and signature mode.
                  let isOvl = (srcOvl || dstOvl) && overloaded unit
                      reusable = (case source, target of
                        TNamed _ _ _, TNamed _ _ _ -> true
                        TFunction ns _ _, TFunction ms _ _ -> not (A.null ns && A.null ms)
                        _, _ -> false) && not isOvl
                      seenPrior 0 _ _ _ _ = false
                      seenPrior _ _ _ _ Nil = false
                      seenPrior rem m s t (Cons p rest) = proved m s t p || seenPrior (rem - 1) m s t rest
                      unwrapAlias d' n
                        | d' >= 8 = n
                        | otherwise = case lookupDef n defs of
                            Just (AliasBody ps (TNamed at tgt args) _ _ false)
                              | at /= -2 && A.length ps == A.length args
                              , A.all identity (A.zipWith (\p a -> case a.ty of
                                  TNamed _ an [] -> p.name == an
                                  _ -> false) ps args) -> unwrapAlias (d' + 1) tgt
                            _ -> n
                      isReducibleAlias n = case lookupDef (unwrapAlias 0 n) defs of
                        Just (AliasBody _ (TConditional _ _ _ _ _) _ _ false) -> true
                        Just (AliasBody _ (TNamed _ inner _) _ _ false) -> case lookupDef (unwrapAlias 0 inner) defs of
                          Just (AliasBody _ (TConditional _ _ _ _ _) _ _ false) -> true
                          _ -> false
                        _ -> false
                      normCondArg d' t
                        | d' >= 20 = t
                        | otherwise = case t of
                            TNamed _ n args | not (A.null args) && isReducibleAlias n ->
                              let r = resolve defs t
                              in if sameType r t then t else normCondArg (d' + 1) r
                            TIntersection parts ->
                              let expanded = A.concatMap (\p -> case normCondArg d' p of
                                    TIntersection xs -> xs
                                    x -> [x]) parts
                                  dedup = A.foldl (\acc p -> case p of
                                    TObject [] -> if acc.hasEmpty then acc else acc { hasEmpty = true, items = A.snoc acc.items p }
                                    TAny -> if acc.hasAny then acc else acc { hasAny = true, items = A.snoc acc.items p }
                                    _ -> acc { items = A.snoc acc.items p }) { hasEmpty: false, hasAny: false, items: [] } expanded
                              in case dedup.items of
                                [single] -> single
                                xs -> TIntersection xs
                            _ -> t
                      normOverloadRet r1 r2 = case r1, r2 of
                        TNamed a1 x as, TNamed a2 y bs | x == y && A.length as == A.length bs && not (A.null as) ->
                          let step a b
                                | sameType a.ty b.ty = case a.ty of
                                    TNamed _ n args | not (A.null args) && isReducibleAlias n ->
                                      let t' = normCondArg 0 a.ty
                                      in { la: a { ty = t' }, rb: b { ty = t' } }
                                    _ -> { la: a, rb: b }
                                | otherwise = { la: a, rb: b }
                              pairs = A.zipWith step as bs
                          in { l: TNamed a1 x (map _.la pairs), r: TNamed a2 y (map _.rb pairs) }
                        _, _ -> { l: r1, r: r2 }
                  in if isOvl then
                       let eraseOverload t = case t of
                             TFunction _ _ _ -> eraseSignature t
                             TUnion parts -> union (map eraseOverload parts)
                             _ -> t
                           eSrc = eraseOverload source
                           eDst = eraseOverload target
                       in case eSrc, eDst of
                         TFunction [] ps1 r1@(TNamed _ _ r1Args), TFunction [] ps2 r2@(TNamed _ _ r2Args)
                           | d <= 48 && not (A.null r1Args) && not (A.null r2Args) ->
                             if not (compareAs projection resolve defs d path targetMode (TFunction [] ps1 TVoid) (TFunction [] ps2 TVoid)) then
                               Nothing
                             else
                               let nr = normOverloadRet r1 r2
                               in if seenPrior 32 Strict nr.l nr.r prior then Just prior
                                  else if compareAs projection resolve defs d path Strict nr.l nr.r then
                                    Just (Cons (Passed Strict nr.l nr.r) prior)
                                  else Nothing
                         _, _ ->
                           if compareAs projection resolve defs d path targetMode eSrc eDst then Just prior
                           else Nothing
                     else if reusable && seenPrior 16 targetMode source target prior then Just prior
                     else
                       let matched =
                             compareAs projection resolve defs d path targetMode source target
                               || bivarInstantiatedMethod source target
                               || (case sameDeclField of
                                    Just cand | sameClassDecl cand ->
                                      compareAs projection resolve defs d path targetMode (eraseSignature source) (eraseSignature target)
                                    _ -> false)
                       in if not matched then Nothing
                          else if reusable then Just (Cons (Passed targetMode source target) prior)
                          else Just prior
                declOrigin d n
                  | d >= 8 = n
                  | otherwise = case lookupDef n defs of
                      Just (AliasBody [] (TNamed at tgt []) _ _ _) | at /= -2 && tgt /= n -> declOrigin (d + 1) tgt
                      Just (AliasBody ps (TNamed at tgt args) _ _ _)
                        | at /= -2 && tgt /= n && A.length ps == A.length args
                        , A.all identity (A.zipWith (\p a -> case a.ty of
                            TNamed _ an [] -> p.name == an
                            _ -> false) ps args) -> declOrigin (d + 1) tgt
                      _ -> n
                derivesFrom d cur targetOrig
                  | d >= 8 = false
                  | otherwise =
                      let curOrig = declOrigin 0 cur
                      in if cur == targetOrig || curOrig == targetOrig then true
                         else case lookupDef ("@base#" <> curOrig) defs of
                           Just (AliasBody _ (TNamed _ bn _) _ _ _) | bn /= curOrig ->
                             derivesFrom (d + 1) bn targetOrig
                           Just (AliasBody _ (TIntersection [TNamed _ bn _, _, _]) _ _ _) | bn /= curOrig ->
                             derivesFrom (d + 1) bn targetOrig
                           _ -> case lookupDef curOrig defs of
                             Just (AliasBody _ (TIntersection parts) _ _ _) ->
                               A.any (\part -> case part of
                                 TNamed _ bn _ | bn /= curOrig -> derivesFrom (d + 1) bn targetOrig
                                 _ -> false) parts
                             _ -> false
                sameGenericParams a b = case a, b of
                  TFunction ns _ _, TFunction ms _ _ ->
                    not (A.null ns) && A.length ns == A.length ms
                      && A.all identity (A.zipWith (\p q -> p.name == q.name) ns ms)
                  _, _ -> false
                peelTarget d t
                  | d >= 6 = t
                  | otherwise = case t of
                      TNamed _ u args | isBuiltinDef defs u
                        , A.elem u ["Pick", "Omit", "Partial", "Readonly", "Required", "NoInfer"]
                        , Just a0 <- A.head args -> peelTarget (d + 1) a0.ty
                      _ -> t
                inheritedFromBase _ = case A.head path of
                  Just (Compared ancDepth (TNamed _ x _) rawY) -> case peelTarget 0 rawY of
                    TNamed _ y _ -> markAssumedAt ancDepth (derivesFrom 0 x (declOrigin 0 y))
                    _ -> false
                  _ -> false
                sameClassDecl f = f.at >= 0 && f.at == expected.at && case f.kind, expected.kind of
                  ClassProperty o1 _ _, ClassProperty o2 _ _ -> o1 == o2
                  MethodKey, MethodKey -> inheritedFromBase unit && sameGenericParams f.ty expected.ty
                  NamedKey, NamedKey -> inheritedFromBase unit && sameGenericParams f.ty expected.ty
                  ReadonlyKey, ReadonlyKey -> inheritedFromBase unit && sameGenericParams f.ty expected.ty
                  _, _ -> false
                compatible f =
                  if visibility f && (not f.optional || expected.optional || comparing projection) then
                    if sameTypeRef f.ty expected.ty
                       && ((not srcOvl && not dstOvl) || not (overloaded unit))
                       && (f.optional == expected.optional || expected.optional)
                       && sameRefTrue f.ty
                    then Just prior
                    else if expected.optional && not (comparing projection) then
                      case f.ty of
                        TUndefined -> Just prior
                        _ | isDefinitelyDefined defs f.ty ->
                          acceptAt (depth + optionalDstShift expected.ty) (Just f) f.ty expected.ty
                        _ -> acceptAt depth (Just f) f.ty (optional true expected.ty)
                    else acceptAt depth (Just f) (optional f.optional f.ty) (optional expected.optional expected.ty)
                  else Nothing
                -- Try the corresponding overload first. On a miss, keep the
                -- original declaration order and check the key before doing
                -- any work with the candidate's type or the relation path.
                spelled = bySpelling expected
                spelledPublic = spelled && not (privateField expected)
                matchesExpected f =
                  if spelledPublic then f.name == expected.name && isNamed f && not (privateField f)
                  else (not spelled || f.name == expected.name) && sameField expected f
                indexedEligible = spelledPublic && expected.name /= "prototype"
                inheritedObject _ =
                  if isNamed expected && isPublic expected && not (privateField expected) then
                    case Library.member (Library.reference "Object") expected.name of
                      Just member -> acceptAt depth Nothing member (optional expected.optional expected.ty)
                      Nothing -> Nothing
                  else Nothing
                remaining j matchedAny
                  | j == i = remaining (j + 1) matchedAny
                  | otherwise = case A.index actual j of
                      Nothing ->
                        let prototype = if expected.name == "prototype" then fieldNamed expected.name actual else Nothing
                        in case prototype of
                          Just field -> if sameField expected field then compatible field else Nothing
                          Nothing -> if expected.optional && not (subtyping projection && requireOpt) && not matchedAny then Just prior
                                     else if not matchedAny then inheritedObject unit
                                     else Nothing
                      Just f ->
                        if not (matchesExpected f) then remaining (j + 1) matchedAny
                        else case compatible f of
                          Nothing -> remaining (j + 1) true
                          next -> next
                -- For ordinary keys the index contains exactly the same
                -- candidates as sameField, including all method overloads.
                overloads Nil = Nothing
                overloads (Cons f rest) = case compatible f of
                  Nothing -> overloads rest
                  next -> next
                combinedOverload candidates
                  | not srcOvl = Nothing
                  | otherwise =
                  let expResolved = resolve defs expected.ty
                      hasUnionParam = case expResolved of
                        TFunction _ ps _ -> A.any (\p -> case resolve defs p.ty of
                          TUnion _ -> true
                          TBoolean -> true
                          _ -> false) ps
                        _ -> false
                      isInterTarget = case expResolved of
                        TIntersection _ -> true
                        _ -> false
                  in if not isInterTarget && not hasUnionParam then Nothing
                     else
                       let matching = A.filter (\f -> matchesExpected f && visibility f && (not f.optional || expected.optional || comparing projection)) candidates
                           isFnField f = case resolve defs f.ty of
                             TFunction _ _ _ -> true
                             TIntersection ps -> A.all (\p -> case resolve defs p of
                               TFunction _ _ _ -> true
                               _ -> false) ps
                             _ -> false
                       in if A.length matching > 1 && A.length matching <= 16 && A.all isFnField matching then
                            let combinedTy = TIntersection (map _.ty matching)
                                anyOpt = A.any _.optional matching
                            in acceptAt depth Nothing (optional anyOpt combinedTy) (optional expected.optional expected.ty)
                          else Nothing
            in case A.index actual i of
              Just f | matchesExpected f -> case compatible f of
                Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
                Nothing ->
                  -- `actual[i]` already failed; skip re-checking it and avoid
                  -- building the field index just to discover there is no second overload.
                  if not srcOvl && indexedEligible then false
                  else if indexedEligible then
                    case names of
                      Just table -> case Names.lookupGroup expected.name table of
                        Names.GroupNone -> false
                        Names.GroupOne _ -> false
                        Names.GroupMany fs -> case remaining 0 true of
                          Nothing -> case combinedOverload (A.fromFoldable fs) of
                            Nothing -> false
                            Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
                          Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
                      Nothing -> case remaining 0 true of
                        Nothing -> case combinedOverload actual of
                          Nothing -> false
                          Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
                        Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
                  else case remaining 0 true of
                    Nothing -> case combinedOverload actual of
                      Nothing -> false
                      Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
                    Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
              _ | indexedEligible ->
                  let names' = case names of
                        Just _ -> names
                        Nothing | A.length actual >= 16 && (A.length targets >= 3 || A.length actual >= 32) -> Just (fieldIndexOf src)
                        Nothing -> Nothing
                  in case names' of
                    Just table -> case Names.lookupGroup expected.name table of
                      Names.GroupNone ->
                        if expected.optional && not (subtyping projection && requireOpt) then properties pass srcOvl dstOvl names' dstNames actual targets (i + 1) prior
                        else case inheritedObject unit of
                          Just next -> properties pass srcOvl dstOvl names' dstNames actual targets (i + 1) next
                          Nothing -> false
                      Names.GroupOne f -> case compatible f of
                        Nothing -> false
                        Just next -> properties pass srcOvl dstOvl names' dstNames actual targets (i + 1) next
                      Names.GroupMany fs -> case overloads fs of
                        Nothing -> case combinedOverload (A.fromFoldable fs) of
                          Nothing -> false
                          Just next -> properties pass srcOvl dstOvl names' dstNames actual targets (i + 1) next
                        Just next -> properties pass srcOvl dstOvl names' dstNames actual targets (i + 1) next
                    Nothing -> case remaining 0 false of
                      Nothing -> case combinedOverload actual of
                        Nothing -> false
                        Just next -> properties pass srcOvl dstOvl names' dstNames actual targets (i + 1) next
                      Just next -> properties pass srcOvl dstOvl names' dstNames actual targets (i + 1) next
              _ -> case remaining 0 false of
                Nothing -> case combinedOverload actual of
                  Nothing -> false
                  Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
                Just next -> properties pass srcOvl dstOvl names dstNames actual targets (i + 1) next
      -- A spread parameter can be constrained by a readonly array. Its
      -- elements are copied into the result, regardless of source mutability.
      arraySlot element slot = case slot of
        TSlot _ _ _ true items -> check items (TReadonlyArray element)
        _ -> check (slotType slot) element
      -- Array-like interfaces combine a numeric index signature and
      -- named members such as length. Check both kinds of requirement.
      array receiver element fields =
        let hasAnyStringIndex = A.any (\g -> case g.kind of
              IndexKey _ k -> sameType (resolve defs k) TString && isAny (resolve defs g.ty)
              _ -> false) fields
            compatible f = case f.kind of
              IndexKey _ key -> case resolve defs key of
                TNumber -> check element f.ty
                TString -> isAny (resolve defs f.ty)
                TSymbol -> hasAnyStringIndex && isAny (resolve defs f.ty)
                _ -> false
              ComputedKey _ key | sameType key Iterators.key -> check (Iterators.method "ArrayIterator" element) f.ty
              -- A fixed tuple slot establishes a numeric property.
              -- A rest element does not guarantee its presence.
              _ | isNamed f && isPublic f, TTuple _ xs <- src, f.name == "length" ->
                check (tupleLength xs) (optional f.optional f.ty)
              _ | isNamed f && isPublic f, TTuple _ xs <- src
                , Just i <- tuplePosition (TLiteral (show f.name) TString)
                , Just item <- A.index (A.takeWhile (not <<< restSlot) xs) i ->
                  (f.optional || not (optionalSlot item)) && check (slotType item) (optional f.optional f.ty)
              _ | isNamed f && isPublic f -> case Library.member receiver f.name of
                Just value -> check value (optional f.optional f.ty)
                Nothing -> f.optional
              _ -> false
        in (comparing projection || not (disjointWeak receiver fields)) && A.all compatible fields
      -- Comparability skips the common-property requirement for a weak
      -- target unless the source is a unit type. Boolean represents a
      -- union of two unit values. Shared fields still have to overlap.
      boxed receiver fields =
        let common = case src of
              TLiteral _ _ -> true
              TEnumMember _ _ _ _ -> true
              TBoolean -> true
              TUnique _ _ -> true
              _ -> not (comparing projection)
            lookup f = case receiver, f.kind of
              TFunction _ _ _, _ | isCall f -> Just receiver
              TString, IndexKey _ k | TNumber <- resolve defs k -> Just TString
              TString, ComputedKey _ k | sameType k Iterators.key -> Just (Iterators.method "StringIterator" TString)
              _, _ | isNamed f -> Library.member receiver f.name
              _, _ -> Nothing
            matches f = case lookup f of
              Just ty -> check ty (optional f.optional f.ty)
              Nothing -> f.optional
        in A.null fields || A.all matches fields && (not common || A.any (not <<< isNothing <<< lookup) fields)
  in case src, dst of
    _, TInfer -> true
    _, TAny -> true
    _, TUnknown -> true
    TNever, _ -> true
    TConditional b1 _ _ _ _, TConditional b2 _ _ _ _ | b1 == b2 && sameType src dst -> true
    TConditional b1 p1 t1 y1 n1, TConditional b2 p2 t2 y2 n2
      | (let nakedParam = case _ of
               TNamed _ n [] -> case lookupDef n defs of
                 Just (Parameter _) -> Just n
                 _ -> Nothing
               _ -> Nothing
             np1 = nakedParam p1
             np2 = nakedParam p2
             inlineDist1 = b1 == "" && not (isNothing np1)
             inlineDist2 = b2 == "" && not (isNothing np2)
             dist1 = b1 /= "" || inlineDist1
             dist2 = b2 /= "" || inlineDist2
             s1 = if b1 == "" then Map.empty else Map.singleton b1 p1
             s2 = if b2 == "" then Map.empty else Map.singleton b2 p2
             compatibleProbe =
               check p1 p2 || case p1 of
                 TIndexed _ _ _ -> check p2 (apparentWith resolve defs p1)
                 TObject _ -> check p2 p1
                 _ -> false
             rt1 = substitute s1 t1
             rt2 = substitute s2 t2
             sameTest = sameType rt1 rt2 ||
               (not (hasInference rt1) && not (hasInference rt2) &&
                 let r1 = resolve defs rt1
                     r2 = resolve defs rt2
                 in sameType r1 r2
                    || (not (isAny r1) && not (isAny r2)
                        && compareTypes Direct resolve defs (depth + 1) path r1 r2
                        && compareTypes Direct resolve defs (depth + 1) path r2 r1))
             checkWithDist bound subLeft subRight =
               let fresh = "#dist#" <> show depth
                   freshTy = TNamed (-1) fresh []
                   defs' = Map.insert fresh (Parameter bound) defs
                   chk l r = compareAs projection resolve defs' (depth + 1) path mode l r
               in chk (subLeft freshTy y1) (subRight freshTy y2)
                  && chk (subLeft freshTy n1) (subRight freshTy n2)
             sameBranch = sameTest
               && (if inlineDist1 && inlineDist2 then
                     sameType p1 p2
                       && not (hasInference t1) && not (hasInference t2)
                       && check y1 y2 && check n1 n2
                   else if inlineDist1 then
                     not (hasInference t1) && not (hasInference t2)
                       && (sameType p1 p2 || (not dist2 && (check p1 p2 || check p2 p1)))
                       && let k1 = fromMaybe "" np1
                              bound = if dist2 then p1 else p2
                          in checkWithDist bound (\ft t -> substitute (Map.singleton k1 ft) t) (\_ t -> substitute s2 t)
                   else if inlineDist2 then
                     not (hasInference t1) && not (hasInference t2)
                       && (sameType p1 p2 || (not dist1 && (check p1 p2 || check p2 p1)))
                       && let k2 = fromMaybe "" np2
                          in checkWithDist p2 (\_ t -> substitute s1 t) (\ft t -> substitute (Map.singleton k2 ft) t)
                   else
                     (not dist1 && not dist2
                      && ((sameType (substitute s1 y1) (substitute s2 y2)
                           && sameType (substitute s1 n1) (substitute s2 n2)
                           && compatibleProbe)
                          || (not (hasInference t1) && not (hasInference t2)
                              && (check p1 p2 || check p2 p1)
                              && check (substitute s1 y1) (substitute s2 y2)
                              && check (substitute s1 n1) (substitute s2 n2))))
                     || (dist1 && dist2
                         && ((not (hasInference t1) && not (hasInference t2)
                              && (sameType p1 p2 || check p1 p2 || check p2 p1)
                              && check (substitute s1 y1) (substitute s2 y2)
                              && check (substitute s1 n1) (substitute s2 n2))
                             || (hasInference t1 && hasInference t2
                                 && (let xs = inferences t1
                                         ys = inferences t2
                                     in not (A.null xs) && A.length xs == A.length ys
                                          && A.all identity (A.zipWith (\x y -> x.at >= 0 && x.at == y.at && x.name == y.name) xs ys))
                                 && sameType (substitute s1 y1) (substitute s2 y2)
                                 && sameType (substitute s1 n1) (substitute s2 n2)
                                 && (sameType p1 p2 || (check p1 p2 && check p2 p1) || compatibleProbe))))
                     || (dist1 && not dist2
                         && not (hasInference t1) && not (hasInference t2)
                         && (check p1 p2 || check p2 p1)
                         && let s1' = Map.singleton b1 p2
                            in check (substitute s1' y1) (substitute s2 y2)
                               && check (substitute s1' n1) (substitute s2 n2))
                     || (not dist1 && dist2
                         && not (hasInference t1) && not (hasInference t2)
                         && (check p1 p2 || check p2 p1)
                         && let s2' = Map.singleton b2 p1
                            in check (substitute s1 y1) (substitute s2' y2)
                               && check (substitute s1 n1) (substitute s2' n2)))
         in sameBranch) -> true
    -- With matching mapped domains, a capture of the whole property
    -- type ranges over the source's values. Check the template under a
    -- fresh key so an outer type with the same spelling stays distinct.
    TConditional "" (TMapped source) (TMapped target) (TNamed _ result []) no, _
      | inferred source.rename, inferred target.rename, sameType source.keys target.keys
      , TInference _ name TInfer <- target.value, result == name ->
        let key = "#mapped" <> show depth
            scope = Map.insert key (Parameter source.keys) defs
            value = substitute (Map.singleton source.name (TNamed (-1) key [])) source.value
        in compareTypes projection resolve scope depth path value dst && check no dst
    -- A deferred conditional still conforms when every branch does.
    -- Substitute the distributed binder before checking either branch.
    TConditional binder probe test yes no, _ | not (hasInference test) ->
      let scope = if binder == "" then Map.empty else Map.singleton binder probe
          positive = substitute scope yes
          negative = substitute scope no
          -- A retained tested value satisfies the constraint in its
          -- true branch, even when that constraint is itself generic.
          testedBound = substitute scope test
          retainedValue = (sameArgument positive probe || sameType positive probe) && (sameArgument testedBound dst || check testedBound dst)
          disjoint d a b
            | d >= 16 = false
            | otherwise = case resolve defs a, resolve defs b of
                TUnion xs, y -> not (A.null xs) && A.all (\x -> disjoint (d + 1) x y) xs
                x, TUnion ys -> not (A.null ys) && A.all (\y -> disjoint (d + 1) x y) ys
                TLiteral _ ba, x -> disjoint (d + 1) ba x
                x, TLiteral _ bb -> disjoint (d + 1) x bb
                x, y -> case x, y of
                  TNull, TUndefined -> true
                  TUndefined, TNull -> true
                  TNull, TNonPrimitive -> true
                  TNonPrimitive, TNull -> true
                  TUndefined, TNonPrimitive -> true
                  TNonPrimitive, TUndefined -> true
                  TNull, TObject _ -> true
                  TObject _, TNull -> true
                  TUndefined, TObject _ -> true
                  TObject _, TUndefined -> true
                  TNull, TArray _ -> true
                  TArray _, TNull -> true
                  TUndefined, TArray _ -> true
                  TArray _, TUndefined -> true
                  TNull, TReadonlyArray _ -> true
                  TReadonlyArray _, TNull -> true
                  TUndefined, TReadonlyArray _ -> true
                  TReadonlyArray _, TUndefined -> true
                  TNull, TTuple _ _ -> true
                  TTuple _ _, TNull -> true
                  TUndefined, TTuple _ _ -> true
                  TTuple _ _, TUndefined -> true
                  TNamed (-2) "Function" [], TArray _ -> true
                  TArray _, TNamed (-2) "Function" [] -> true
                  TNamed (-2) "Function" [], TReadonlyArray _ -> true
                  TReadonlyArray _, TNamed (-2) "Function" [] -> true
                  TNamed (-2) "Function" [], TTuple _ _ -> true
                  TTuple _ _, TNamed (-2) "Function" [] -> true
                  TFunction _ _ _, TArray _ -> true
                  TArray _, TFunction _ _ _ -> true
                  TFunction _ _ _, TReadonlyArray _ -> true
                  TReadonlyArray _, TFunction _ _ _ -> true
                  TFunction _ _ _, TTuple _ _ -> true
                  TTuple _ _, TFunction _ _ _ -> true
                  TNonPrimitive, p | isPrim p -> true
                  p, TNonPrimitive | isPrim p -> true
                  TArray _, p | isPrim p -> true
                  p, TArray _ | isPrim p -> true
                  TReadonlyArray _, p | isPrim p -> true
                  p, TReadonlyArray _ | isPrim p -> true
                  TTuple _ _, p | isPrim p -> true
                  p, TTuple _ _ | isPrim p -> true
                  TTuple _ xs, TTuple _ ys
                    | (not (A.any restSlot ys) && tupleMinimum xs > A.length ys)
                      || (not (A.any restSlot xs) && tupleMinimum ys > A.length xs) -> true
                  p, q | isPrim p && isPrim q -> not (sameType p q)
                  _, _ -> false
          isPrim = case _ of
            TString -> true
            TNumber -> true
            TBigInt -> true
            TBoolean -> true
            TSymbol -> true
            TNull -> true
            TUndefined -> true
            TVoid -> true
            _ -> false
          boundInfo _ =
            let b = apparentWith resolve defs probe
                hasB = not (sameType probe b) && not (isAny b) && not (sameType b TUnknown) && not (inferred b)
            in { bound: b, hasBound: hasB }
          unwrapped = case probe, testedBound of
            TTuple { readonly: false } [p], TTuple { readonly: false } [b] ->
              case b of
                TSlot _ _ _ _ _ -> { p: probe, b: testedBound }
                _ -> { p, b }
            _, _ -> { p: probe, b: testedBound }
          narrowedPos _ = case unwrapped.p of
            TNamed _ name [] | Just (Parameter prior) <- lookupDef name defs
              , not (sameType unwrapped.p unwrapped.b), not (mayReferTo (_ == name) unwrapped.b)
              , mayReferTo (_ == name) positive ->
                let narrowed = if inferred prior then unwrapped.b else TIntersection [prior, unwrapped.b]
                in { defs: Map.insert name (Parameter narrowed) defs, ty: positive }
            TIndexed _ _ _ | not (sameType unwrapped.p unwrapped.b)
              , containsIndexedType unwrapped.p positive ->
                let fresh = "#narrow" <> show depth
                    prior = apparentWith resolve defs unwrapped.p
                    narrowed = if isAny prior || sameType prior TUnknown || inferred prior then unwrapped.b
                               else TIntersection [prior, unwrapped.b]
                in { defs: Map.insert fresh (Parameter narrowed) defs
                   , ty: replaceIndexedType unwrapped.p (TNamed (-1) fresh []) positive }
            _ -> { defs, ty: positive }
          isClosedUnit d t
            | d >= 8 = false
            | otherwise = case resolve defs t of
                TLiteral _ _ -> true
                TBoolean -> true
                TNull -> true
                TUndefined -> true
                TVoid -> true
                TNever -> true
                TUnique _ _ -> true
                TEnumMember _ _ _ _ -> true
                TUnion parts -> not (A.null parts) && A.all (isClosedUnit (d + 1)) parts
                _ -> false
          overlapsBound b t = case resolve defs t of
            TNever -> false
            TUnion parts -> A.any (overlapsBound b) parts
            other -> compareTypes projection resolve defs (depth + 1) path other b
          distConstraint bi =
            if binder == "" || not bi.hasBound
               || not (isClosedUnit 0 bi.bound
                       || compareTypes projection resolve defs (depth + 1) path bi.bound test
                       || not (overlapsBound bi.bound test)) then false
            else
              let instantiated = resolve defs (TConditional binder bi.bound test yes no)
              in not (isAny instantiated)
                   && not (sameType instantiated TNever)
                   && not (sameType instantiated src)
                   && check instantiated dst
      in if comparing projection then
           let bi = boundInfo unit
               posT = not (sameType positive TNever)
               negT = not (sameType negative TNever)
               np = narrowedPos unit
           in (not posT && not negT)
              || (posT && compareTypes projection resolve np.defs (depth + 1) path np.ty dst)
              || (negT && check negative dst)
              || distConstraint bi
         else if retainedValue && (sameType negative TNever || check negative dst) then true
         else
           let bi = boundInfo unit
               posOk = retainedValue
                 || (bi.hasBound && disjoint 0 bi.bound test)
                 || (let np = narrowedPos unit
                     in compareTypes projection resolve np.defs (depth + 1) path np.ty dst)
               negOk _ = sameType negative TNever
                 || (case probe of
                      TNamed _ name [] | Just (Parameter prior) <- lookupDef name defs
                        , TUnion arms <- resolve defs prior ->
                          let remaining = A.filter (\arm -> not (compareTypes Direct resolve defs (depth + 1) path arm test)) arms
                          in A.null remaining
                             || (A.length remaining < A.length arms
                                 && mayReferTo (_ == name) negative
                                 && compareTypes projection resolve (Map.insert name (Parameter (union remaining)) defs) (depth + 1) path negative dst)
                             || check negative dst
                      _ -> (bi.hasBound && compareTypes projection resolve defs (depth + 1) path bi.bound test)
                           || check negative dst)
           in (posOk && negOk unit) || distConstraint bi
    TConditional binder probe test yes no, _ ->
      let scope = if binder == "" then Map.empty else Map.singleton binder probe
          bound = apparentWith resolve defs probe
          hasBound = not (sameType probe bound) && not (isAny bound) && not (sameType bound TUnknown) && not (inferred bound)
          matchRestTuple bTy tTy = case bTy, tTy of
            TTuple _ ps, TTuple _ [TInference _ h _, TSlot _ _ false true (TInference _ r _)]
              | Just hd <- A.head ps, not (restSlot hd) ->
                let tailSlots = A.drop 1 ps
                    restTy = if A.null tailSlots then TTuple { at: -1, starts: [], readonly: false } []
                             else case tailSlots of
                               [s] | restSlot s -> case s of
                                 TSlot _ _ _ true arr -> arr
                                 _ -> TArray (slotType s)
                               _ -> TTuple { at: -1, starts: [], readonly: false } tailSlots
                in Map.fromFoldable [Tuple h (slotType hd), Tuple r restTy]
            TArray el, TTuple _ [_, TSlot _ _ false true (TInference _ r _)] ->
              Map.singleton r (TArray el)
            TReadonlyArray el, TTuple _ [_, TSlot _ _ false true (TInference _ r _)] ->
              Map.singleton r (TReadonlyArray el)
            _, _ -> Map.empty
          inferredBounds = case bound, test of
            TFunction _ [p] _, TFunction _ [t] _ | p.rest && t.rest ->
              matchRestTuple (apparentWith resolve defs p.ty) t.ty
            _, _ -> matchRestTuple bound test
          paramBound p = case Map.lookup p.name inferredBounds of
            Just b | inferred p.constraint || compareTypes Direct resolve defs (depth + 1) path b p.constraint -> b
            _ ->
              if not (inferred p.constraint) then p.constraint
              else fromMaybe TUnknown (impliedInferenceConstraint defs test p.name)
          defs' = foldl (\m p -> Map.insert p.name (Parameter (paramBound p)) m) defs (inferences test)
          positive = substitute scope yes
          negative = substitute scope no
          isClosedUnit d t
            | d >= 8 = false
            | otherwise = case resolve defs t of
                TLiteral _ _ -> true
                TBoolean -> true
                TNull -> true
                TUndefined -> true
                TVoid -> true
                TNever -> true
                TUnique _ _ -> true
                TEnumMember _ _ _ _ -> true
                TUnion parts -> not (A.null parts) && A.all (isClosedUnit (d + 1)) parts
                _ -> false
          deadPositive = hasBound && not (hasInference test)
            && not (comparableWith resolve defs bound test)
          alwaysPositive = hasBound && not deadPositive
            && sameType (resolve defs (TConditional binder bound test (TLiteral "1" TNumber) TNever)) (TLiteral "1" TNumber)
          positiveConstraint _ =
            if not alwaysPositive then false
            else
              let instantiated = resolve defs (TConditional binder bound test yes no)
              in not (isAny instantiated)
                   && not (sameType instantiated TNever)
                   && not (sameType instantiated src)
                   && check instantiated dst
          distConstraint _ =
            if binder == "" || not hasBound || not (isClosedUnit 0 bound) then false
            else
              let instantiated = resolve defs (TConditional binder bound test yes no)
              in not (isAny instantiated)
                   && not (sameType instantiated TNever)
                   && not (sameType instantiated src)
                   && check instantiated dst
          upperConstraint _ =
            if not (hasInference test) then false
            else
              let upper = conditionalUpper resolve defs 0 src
              in not (sameType upper src)
                   && not (isAny upper)
                   && not (sameType upper TNever)
                   && not (sameType upper TUnknown)
                   && check upper dst
      in if comparing projection then
           let posT = not deadPositive && not (sameType positive TNever)
               negT = not alwaysPositive && not (sameType negative TNever)
           in (not posT && not negT)
              || (posT && compareTypes projection resolve defs' (depth + 1) path positive dst)
              || (negT && check negative dst)
              || positiveConstraint unit
              || distConstraint unit
              || upperConstraint unit
         else ((deadPositive || compareTypes projection resolve defs' (depth + 1) path positive dst) && check negative dst)
              || positiveConstraint unit
              || distConstraint unit
              || upperConstraint unit
    _, TConditional binder probe test yes no | comparing projection ->
      let scope = if binder == "" then Map.empty else Map.singleton binder probe
          inferredDefs = foldl (\m p -> Map.insert p.name (Parameter (if inferred p.constraint then TUnknown else p.constraint)) m) defs (inferences test)
      in compareTypes projection resolve inferredDefs (depth + 1) path src (substitute scope yes)
         || check src (substitute scope no)
    _, TConditional _ probe test _ _
      | not (isAny src), Just targets <- conditionalTargets defs dst
      , conditionalTargetsOk probe test targets -> true
    TUnion xs, TUnion ys | Just a <- wholeEnum defs xs, Just b <- wholeEnum defs ys ->
      compatibleEnum defs a b || (comparing projection && compatibleEnum defs b a)
    _, TUnion ts | not (comparing projection), A.length ts > 16, Just included <- literalSubset resolve defs src ts -> included
    TUnion ts, _ | not (subtyping projection) && A.any (\t -> isAny t || isErrorAny defs t || (case t of
        TNamed _ n _ | not (memberDef n defs) -> false
        _ -> isAny (resolve defs t))) ts -> true
    TUnion ts, _ | comparing projection -> A.any (\t -> signature t dst) ts
    TUnion ts, _ -> A.all (\t -> signature t dst) ts
    TKeyOf _, TUnion ts | A.all (\k -> A.any (\t -> primitiveMatch k t || case resolve defs t of
        TNamed pos name [] | pos == -2 || isBuiltinDef defs name, Just prim <- Library.wrapper name -> primitiveMatch k prim
        _ -> false) ts) [TString, TNumber, TSymbol] -> true
    _, TUnion ts ->
      let srcDiscs =
            if not (comparing projection) && A.length ts >= 6 then case src of
              TObject srcFs | not (A.null srcFs) -> extractUnitDiscriminants src srcFs
              _ -> []
            else []
          armOk part =
            if A.null srcDiscs then true
            else case part of
              TObject armFs -> not (objectsDisjointByDiscs true srcDiscs part armFs)
              TNamed _ _ [] -> case resolve defs part of
                armObj@(TObject armFs) -> not (objectsDisjointByDiscs true srcDiscs armObj armFs)
                _ -> true
              _ -> true
      in depth < 64 && directMember src ts || A.any (\part -> armOk part && preserveSubSrc depth src part) ts || coversDiscriminants resolve defs src (\a b -> compareAs projection resolve defs depth path mode a b) src ts || boundFits projection resolve defs depth path mode src dst
    -- TS compares overload sets by finding a source for each target,
    -- erasing both signatures for this relation only. A single
    -- signature on each side still uses contextual instantiation.
    TIntersection ts, TFunction _ _ _ | Just signatures <- overloadList resolve defs ts ->
      let generic (TFunction ns _ _) = not (A.null ns)
          generic _ = false
          target = eraseSignature dst
      in case A.uncons signatures of
        Just { head, tail } | (generic dst || A.any generic signatures)
          && A.all (identicalSignature head) tail -> signature head dst
        _ -> A.any (\t -> signature (eraseSignature t) target) signatures
    TIntersection ts, TObject gs
      | A.any isCall gs
      , Just callAndProps <- splitCallableIntersection resolve defs ts ->
        let calls = A.filter isCall gs
            nonCalls = A.filter (not <<< isCall) gs
            callOk = A.all (\g -> check callAndProps.callable g.ty) calls
            propsOk = A.null nonCalls || check callAndProps.props (TObject nonCalls) ||
              A.all (\g -> case g.kind of
                _ | isNamed g, Just member <- Library.member (Library.reference "Function") g.name ->
                    check member (optional g.optional g.ty)
                _ -> g.optional) nonCalls
        in callOk && propsOk
    TFunction _ _ _, TIntersection ts
      | Just signatures <- overloadList resolve defs ts
      , mode == Method || not (A.any (\t -> case t of
          TFunction ns _ _ -> not (A.null ns)
          _ -> false) signatures) ->
      let generic (TFunction ns _ _) = not (A.null ns)
          generic _ = false
          source = eraseSignature src
      in case A.uncons signatures of
        Just { head, tail } | (generic src || A.any generic signatures)
          && A.all (identicalSignature head) tail -> signature src head
        _ -> A.all (\t -> signature source (eraseSignature t)) signatures
    _, TIntersection ts ->
      -- A weak constituent may have no common property even when another
      -- constituent does. Apply that check to the complete target. Keep
      -- checking all declared property types in their own constituents.
      -- A primitive or sequence can satisfy an intersection with
      -- optional metadata without declaring any of those properties.
      -- These constituents have already passed their own checks.
      let concrete part = case resolve defs part of
            TAny -> true
            TFunction _ _ _ -> true
            TNonPrimitive -> true
            TArray _ -> true
            TReadonlyArray _ -> true
            TTuple _ _ -> true
            TTemplate _ _ -> true
            other -> primitiveResult other
          standardRes = case projection of
            Direct -> true
            Comparable -> true
            Subtype -> true
            _ -> false
          intersectObj orig xs =
            if standardRes then intersectForCached resolve defs orig xs
            else intersectFor resolve defs Nothing xs
          computeSrcShape _ = case src of
            TIntersection ss -> intersectObj src ss
            _ -> src
          partFields part = case resolve defs part of
            TObject fields -> Just fields
            sub@(TIntersection ss) -> case intersectObj sub ss of
              TObject fields -> Just fields
              _ -> Nothing
            _ -> Nothing
          hasCommon shape part = case resolve defs part of
            TObject fields -> not (A.null fields) && not (disjointWeak shape fields)
            TUnion arms -> A.any (hasCommon shape) arms
            _ -> false
          weakSkippedByArms shape part fields =
            let unfolded = apparentWith resolve defs shape
                arms = case resolve defs unfolded of
                  TUnion xs -> xs
                  other -> [other]
            in (not (sameType unfolded shape) || A.length arms > 1)
                 && A.all (\arm ->
                      let armShape = case resolve defs arm of
                            sub@(TIntersection ss) -> intersectObj sub ss
                            other -> other
                      in signature arm part || disjointWeak armShape fields) arms
          isNonWeakPart shape d part
            | d >= 6 = true
            | otherwise = case resolve defs part of
                TObject fields -> not (A.null fields) && (not (A.all _.optional fields)
                  || A.any (\f -> isCall f || isConstruct f || case f.kind of
                      IndexKey _ _ -> true
                      _ -> false) fields
                  || not (disjointWeak shape fields))
                TUnknown -> false
                TUnion arms -> not (A.null arms) && A.any (\arm -> preserveSubSrc (depth + 1) src arm && isNonWeakPart shape (d + 1) arm) arms
                _ -> true
          parts i skipped hasNonWeak mbShape = case A.index ts i of
            Nothing -> not skipped || hasNonWeak ||
              let shape = fromMaybe (computeSrcShape unit) mbShape
              in case intersectObj dst ts of
                   TObject fields -> not (disjointWeak shape fields)
                   _ -> A.any concrete ts || A.any (hasCommon shape) ts
            Just part | preserveSubSrc (depth + 1) src part ->
              if skipped && not hasNonWeak then
                let shape = fromMaybe (computeSrcShape unit) mbShape
                in parts (i + 1) true (isNonWeakPart shape 0 part) (Just shape)
              else parts (i + 1) skipped hasNonWeak mbShape
            Just part | not (subtyping projection && requireOpt) ->
              let shape = fromMaybe (computeSrcShape unit) mbShape
                  prevNonWeak _ = hasNonWeak || (not skipped && A.any (isNonWeakPart shape 0) (A.take i ts))
              in case partFields part of
                   Just fields | disjointWeak shape fields || weakSkippedByArms shape part fields ->
                     parts (i + 1) true (prevNonWeak unit) (Just shape)
                   _ -> case resolve defs part of
                     TUnion arms | A.any (\arm -> case partFields arm of
                         Just fields -> disjointWeak shape fields
                         Nothing -> false) arms ->
                       parts (i + 1) true (prevNonWeak unit) (Just shape)
                     _ -> false
            Just _ -> false
          mergedOverridden _ =
            if depth < 8 && A.length ts <= 8 then
              case resolve defs (computeSrcShape unit) of
                TObject srcFs | not (A.null srcFs) && A.length srcFs <= 128 ->
                  let lists = A.mapMaybe partFields ts
                  in if A.length lists == A.length ts then
                       let hasNameIn nm fs = go 0 (A.length fs)
                             where
                             go j n
                               | j >= n = false
                               | otherwise = case A.index fs j of
                                   Just g | isNamed g && g.name == nm -> true
                                   _ -> go (j + 1) n
                           inTwoLists nm = goL 0 0 (A.length lists)
                             where
                             goL j seen n
                               | j >= n = false
                               | otherwise = case A.index lists j of
                                   Just fs | hasNameIn nm fs -> if seen >= 1 then true else goL (j + 1) 1 n
                                   _ -> goL (j + 1) seen n
                           hasDup = A.any (\f -> isNamed f && inTwoLists f.name) srcFs
                       in if hasDup then Just (TObject (mergeFieldsAll (A.concat lists))) else Nothing
                     else Nothing
                _ -> Nothing
            else Nothing
      in parts 0 false false Nothing || case mergedOverridden unit of
           Just merged -> preserveSubSrc depth src merged
           Nothing -> false
    TIntersection ts, _ ->
      let wanted = case dst of
            TObject [f] | isNamed f && not f.optional -> Just f.name
            _ -> Nothing
          sub a b = compareAs projection resolve defs (depth + 1) path mode a b
          standardRes = case projection of
            Direct -> true
            Comparable -> true
            Subtype -> true
            _ -> false
          mergedSrc = case wanted of
            Nothing | standardRes -> intersectForCached resolve defs src ts
            Just name | standardRes -> intersectForCachedMember resolve defs name src ts
            _ -> intersectFor resolve defs wanted ts
      in case mergedSrc of
        TObject _ -> if requireOpt then relateWith true projection resolve defs (depth + 1) path mode mergedSrc dst else check mergedSrc dst
        _ ->
          let concreteConflict = case dst of
                TObject ys ->
                  let concreteFields t = case resolve defs t of
                        TObject fs -> fs
                        _ -> []
                      merged = mergeFieldsAll (A.concatMap concreteFields ts)
                      present y = isNamed y && not (privateField y) && not (isNothing (fieldNamed y.name merged))
                      checked = A.filter present ys
                  in not (A.null checked) && not (check (TObject merged) (TObject checked))
                _ -> false
              perPropFallback = case dst of
                TObject ys | depth < 32 && A.length ys >= 2 && A.all (\y -> isNamed y && not (privateField y)) ys ->
                  A.all (\y -> A.any (\t -> sub t (TObject [y])) ts) ys
                _ -> false
          in not concreteConflict && (A.any (\t -> sub t dst) ts || perPropFallback)
    TIndexed _ owner key, TNever | Just ty <- readBound resolve defs owner key -> check ty TNever
    TNamed _ name [], TNever | Just (Parameter bound) <- lookupDef name defs, not (inferred bound) -> check bound TNever
    _, TNever -> false
    TInfer, _ -> true
    TAny, _ | subtyping projection -> isAny dst || sameType dst TUnknown || inferred dst
    TAny, _ -> true
    TUnknown, _ | comparing projection -> true
    -- Simple primitive relationships also apply in reverse within
    -- the comparison of two object properties.
    _, TLiteral _ base | comparing projection && primitiveMatch src base -> true
    _, TEnumMember _ _ _ base | comparing projection && primitiveMatch src base -> true
    TVoid, TUndefined | comparing projection -> true
    TSymbol, TUnique _ _ | comparing projection -> true
    TNonPrimitive, TObject _ | comparing projection -> true
    TNonPrimitive, TArray _ | comparing projection -> true
    TNonPrimitive, TReadonlyArray _ | comparing projection -> true
    TNonPrimitive, TTuple _ _ | comparing projection -> true
    TNonPrimitive, TFunction _ _ _ | comparing projection -> true
    TNonPrimitive, TMapped _ | comparing projection -> true
    TNull, TNull -> true
    TUndefined, TUndefined -> true
    TUndefined, TVoid -> true
    TVoid, TVoid -> true
    -- Numeric enum members accept matching numeric literals and widened
    -- numbers. Raw strings never create nominal enum values.
    TEnumMember a key x fx, TEnumMember b other y fy ->
      let same = case x.literal, y.literal of
            Just l, Just r -> sameCooked l r
            Nothing, Nothing -> key == other
            _, _ -> false
      in same && check fx fy && (compatibleEnum defs a b || (comparing projection && compatibleEnum defs b a))
    TEnumMember _ _ { literal: Just x } fx, TLiteral y fy -> sameCooked x y && check fx fy
    -- Independent type parameters are unrelated, even when both
    -- are unconstrained. Only a declared bound can connect them.
    -- Match target type parameters under comparability before widening
    -- literal or enum-member sources to their base primitive types.
    TNamed _ name _, TNamed _ target _ | comparing projection
      , Just (Parameter bound) <- lookupDef name defs, Just (Parameter _) <- lookupDef target defs ->
        if name == target then true
        else
          let parameter (TNamed _ key _) | Just (Parameter _) <- lookupDef key defs = true
              parameter _ = false
          in case resolve defs bound of
            TUnion parts -> A.any (\part -> parameter part && check part dst) parts
            other -> parameter other && check other dst
    _, TNamed _ name [] | comparing projection
      , Just (Parameter bound) <- lookupDef name defs ->
        inferred bound || check bound src
    TEnumMember _ _ _ base, TObject ys | comparing projection -> boxed base ys
    TEnumMember _ _ _ base, _ -> check base dst
    TLiteral x fx, TEnumMember _ _ { literal: Just y } fy | comparing projection ->
      sameCooked x y && check fx fy
    TLiteral x TNumber, TEnumMember _ _ y TNumber | not (subtyping projection) -> case y.literal of
      Nothing -> true
      Just lit -> sameType (TLiteral x TNumber) (TLiteral lit TNumber)
    TNumber, TEnumMember _ _ _ TNumber | not (subtyping projection) -> true
    _, TEnumMember _ _ _ _ -> false
    TUnique x owner, TUnique y other -> owner == other && x == y
    TUnique _ _, TSymbol -> true
    TUnique _ _, TObject ys | comparing projection -> boxed TSymbol ys
    -- The universal Object interface accepts boxed primitives and
    -- objects using inherited methods. Explicit overrides still need
    -- compatible signatures, unlike assignment to the empty type {}.
    _, TNamed (-2) "Object" [] ->
      let compatible f = case Library.member dst f.name of
            Just expected | isNamed f -> check (optional f.optional f.ty) expected
            _ -> true
      in case src of
        TObject fields -> A.all compatible fields
        _ -> check src (TObject [])
    TFunction _ _ _, TNamed (-2) "Function" [] -> true
    TObject fields, TNamed (-2) "Function" [] -> A.any (\m -> isCall m || isConstruct m) fields
    TNamed (-2) "Object" [], TObject [] -> true
    TNamed (-2) "Object" [], TObject ys ->
      let checkField f = case Library.member src f.name of
            Just member | isNamed f && isPublic f -> check member (optional f.optional f.ty)
            _ -> f.optional
      in (comparing projection || not (disjointWeak src ys)) && A.all checkField ys
    TNamed (-2) "Object" [], TNonPrimitive -> true
    TNamed (-2) "Function" [], TObject [] -> true
    TNamed (-2) "Function" [], TObject ys ->
      let checkField f = case Library.member src f.name of
            Just member | isNamed f && isPublic f -> check member (optional f.optional f.ty)
            _ -> f.optional
      in (comparing projection || not (disjointWeak src ys)) && A.all checkField ys
    TNamed (-2) "Function" [], TNonPrimitive -> true
    TQuery _ "globalThis" [], TObject ys | isGlobalThisQuery defs src && not (A.null ys) && A.all (\f -> isNamed f && isPublic f) ys ->
      let lookupWin name = case globalWindowFallback defs of
            Nothing -> TObject []
            Just win -> case projection of
              Project _ _ proj _ _ -> proj name defs win
              _ -> resolve defs win
          checkField expected = case lookupDef ("@globalVal#" <> expected.name) defs of
            Just (AliasBody _ ty _ _ _) ->
              check ty (optional expected.optional expected.ty)
            _ -> case lookupWin expected.name of
              TObject fs | Just f <- A.find (\g -> isNamed g && g.name == expected.name) fs ->
                (expected.optional || not f.optional)
                  && check (optional f.optional f.ty) (optional expected.optional expected.ty)
              _ -> expected.optional
      in A.all checkField ys
    TNamed (-3) _ _, TString -> true
    TLiteral raw TString, TNamed (-3) name [t] -> Template.mappedLiteral name t.ty (unquote raw)
    TNamed (-3) x [a], TNamed (-3) y [b] -> x == y && check a.ty b.ty
    TLiteral raw TString, TTemplate h ps -> Template.matches h ps (unquote raw)
    TTemplate _ _, TString -> true
    TTemplate _ _, TNamed pos "String" [] | pos == -2 -> true
    TTemplate h ps, TTemplate k qs -> Template.included (\a b -> compareTypes projection resolve defs depth path a b) h ps k qs
    TLiteral _ TNumber, TLiteral _ TNumber -> sameType src dst
    TLiteral x fx, TLiteral y fy -> sameCooked x y && check fx fy
    TLiteral _ base, TObject ys | comparing projection -> boxed base ys
    -- Every key guaranteed by the constraint also exists on a
    -- specialization. Check literals before widening them to primitives.
    TKeyOf x, TKeyOf y -> render x == render y || check y x || case Mapped.filteredKeyDomain resolve (apparentWith resolve) defs x of
      Just dom -> check dom dst
      Nothing -> false
    TKeyOf x, _ | Just dom <- Mapped.filteredKeyDomain resolve (apparentWith resolve) defs x
      , check dom dst -> true
    _, TKeyOf owner | validKey src
      , bound <- apparentWith resolve defs owner, not (sameType owner bound) ->
        check src (keyType (resolve defs) bound)
    -- Test the write constraint before widening a literal source.
    TIndexed _ x i, TIndexed _ y j | check i j && (sameType x y || check x y) -> true
    _, TIndexed _ owner key | Just ty <- writeBound resolve defs owner key -> signature src ty
    _, TIndexed _ owner key | comparing projection, Just ty <- readBound resolve defs owner key -> check src ty
    TIndexed _ _ _, TIndexed _ _ _ -> false
    TLiteral _ t, _ -> check t dst
    _, TNamed pos name [] | pos == -2, Just primitive <- Library.wrapper name, primitiveMatch src primitive -> true
    TNamed pos name [], TNonPrimitive | pos == -2, Just _ <- Library.wrapper name -> true
    TNamed pos name [], TObject ys | pos == -2, Just primitive <- Library.wrapper name -> boxed primitive ys
    TString, TObject ys -> boxed TString ys
    TNumber, TObject ys -> boxed TNumber ys
    TBigInt, TObject ys -> boxed TBigInt ys
    TBoolean, TObject ys -> boxed TBoolean ys
    TSymbol, TObject ys -> boxed TSymbol ys
    _, _ | primitiveMatch src dst -> true
    TNonPrimitive, TNonPrimitive -> true
    TNonPrimitive, dst' | comparing projection && (case dst' of
      TObject _ -> true
      TArray _ -> true
      TReadonlyArray _ -> true
      TTuple _ _ -> true
      TFunction _ _ _ -> true
      TMapped _ -> true
      TNamed _ name _ -> A.elem name ["Partial", "Required", "Readonly", "Pick", "Omit", "Record"] && (Library.isLibrary dst' || isBuiltinDef defs name)
      _ -> false) -> true
    TNonPrimitive, TObject ys -> A.all (\f -> f.optional || case f.kind of
      IndexKey _ k -> sameType (resolve defs k) TString && isAny (resolve defs f.ty)
      _ -> false) ys
    TObject _, TNonPrimitive -> true
    TTuple _ _, TNonPrimitive -> true
    TReadonlyArray _, TNonPrimitive -> true
    TArray _, TNonPrimitive -> true
    TFunction _ _ _, TNonPrimitive -> true
    TMapped _, TNonPrimitive -> true
    TNamed _ name _, TNonPrimitive
      | A.elem name ["Partial", "Required", "Readonly", "Pick", "Omit", "Record"]
      , Library.isLibrary src || isBuiltinDef defs name -> true
    -- Concrete key sets have already been resolved. A deferred keyof
    -- may be instantiated with any property key.
    TKeyOf _, _ -> check (TUnion [TString, TNumber, TSymbol]) dst
    TIndexed _ owner key, _ | Just ty <- readBound resolve defs owner key -> check ty dst
    TNamed _ x [a], TNamed _ y [b] | Async.recognized x && Async.recognized y ->
      (x == y || y == "PromiseLike") && check a.ty b.ty
    TNamed _ x [_], TNonPrimitive | Async.recognized x -> true
    TNamed _ x [_], TObject ys | Async.recognized x -> boxed src ys
    TObject _, TNamed _ y [b] | Async.recognized y && (Library.isLibrary dst || isBuiltinDef defs y) ->
      check src (TObject (Async.fields y b.ty))
    TNamed _ x _, TNamed _ y _ | x == y -> true
    TNamed _ "Awaited" [a], TNamed _ "Awaited" [b] | isBuiltinDef defs "Awaited" ->
      check a.ty b.ty
    TNamed _ "Awaited" [arg], _ | isBuiltinDef defs "Awaited" ->
      let bound = apparentWith resolve defs src
      in check arg.ty dst || (if sameType bound src then comparing projection else check bound dst)
    _, TNamed _ "Awaited" [_] | comparing projection && isBuiltinDef defs "Awaited" -> true
    TNamed _ name _, _ -> case lookupDef name defs of
      Just (Parameter bound) | comparing projection && inferred bound -> true
      Just (Parameter bound) | not (inferred bound) ->
        check bound dst || (mayReferTo (_ == name) dst && case apparentWith resolve defs src of
          TArray _ -> check (TArray (TIndexed (-1) src TNumber)) dst
          TReadonlyArray _ -> check (TReadonlyArray (TIndexed (-1) src TNumber)) dst
          TTuple { readonly: ro } _ -> check ((if ro then TReadonlyArray else TArray) (TIndexed (-1) src TNumber)) dst
          _ -> false)
      _ -> false
    TTuple a xs, TTuple b ys ->
      let variadicRest = case _ of
            TSlot _ _ _ true t -> case resolve defs t of
              TArray _ -> false
              TReadonlyArray _ -> false
              TAny -> false
              _ -> true
            _ -> false
          fitSlot x y = case y of
            TSlot _ _ _ true t | not (comparing projection) && variadicRest y -> case x of
              TSlot _ _ _ true s -> check s t
              _ -> false
            _ -> check (slotType x) (slotType y)
      in (not a.readonly || b.readonly) &&
         not (A.any variadicRest ys && not (A.any restSlot xs)) &&
         tupleFits fitSlot xs ys
    TTuple { readonly: false } xs, TArray y | comparing projection -> check (tupleElement xs) y
    TTuple _ xs, TReadonlyArray y | comparing projection -> check (tupleElement xs) y
    TTuple { readonly: false } xs, TArray y -> A.all (arraySlot y) xs
    TTuple _ xs, TReadonlyArray y -> A.all (arraySlot y) xs
    TArray x, TReadonlyArray y -> check x y
    TReadonlyArray x, TReadonlyArray y -> check x y
    TArray x, TArray y -> check x y
    TObject xs, TObject ys ->
      let anyRequired Nil = false
          anyRequired (Cons f rest) = not f.optional || anyRequired rest
          hasRequiredNamed table j
            | j < 0 = true
            | otherwise = case A.index ys j of
                Just expected
                  | not expected.optional
                  , bySpelling expected
                  , not (privateField expected)
                  , expected.name /= "prototype" ->
                      case Names.lookupGroup expected.name table of
                        Names.GroupNone ->
                          if isPublic expected && not (isNothing (Library.member (Library.reference "Object") expected.name))
                          then hasRequiredNamed table (j - 1)
                          else false
                        Names.GroupOne f ->
                          if not (comparing projection) && f.optional then false
                          else hasRequiredNamed table (j - 1)
                        Names.GroupMany fs ->
                          if not (comparing projection) && not (anyRequired fs) then false
                          else hasRequiredNamed table (j - 1)
                _ -> hasRequiredNamed table (j - 1)
      in if not (comparing projection) && disjointWeakObj src dst ys then false
         else if A.length xs >= 16 && A.length ys >= 4 then
           let table = fieldIndexOf src
           in if not (hasRequiredNamed table (A.length ys - 1)) then false
              else
                let srcOvl = hasOverloadedMembers src
                    dstOvl = hasOverloadedMembers dst
                    litDisjoint =
                      if not (comparing projection) && not srcOvl && not dstOvl then
                        let checkY j
                              | j < 0 = false
                              | otherwise = case A.index ys j of
                                  Just y | isPlainDataField y && isUnitLiteral y.ty ->
                                    case Names.lookupFirst y.name table of
                                      Just x | isPlainDataField x && disjointUnitLiteral x.ty y.ty -> true
                                      _ -> checkY (j - 1)
                                  _ -> checkY (j - 1)
                        in checkY (A.length ys - 1)
                      else false
                in not litDisjoint
                     && properties 1 srcOvl dstOvl (Just table) Nothing xs ys 0 Nil
                     && properties 2 srcOvl dstOvl (Just table) Nothing xs ys 0 Nil
         else
           let srcOvl = hasOverloadedMembers src
               dstOvl = hasOverloadedMembers dst
               litDisjoint =
                 if not (comparing projection) && not srcOvl && not dstOvl && A.length ys >= 2 && A.length xs >= 1 then
                   let checkY j
                         | j < 0 = false
                         | otherwise = case A.index ys j of
                             Just y | isPlainDataField y && isUnitLiteral y.ty ->
                               case fieldNamedObj src y.name xs of
                                 Just x | isPlainDataField x && disjointUnitLiteral x.ty y.ty -> true
                                 _ -> checkY (j - 1)
                             _ -> checkY (j - 1)
                   in checkY (A.length ys - 1)
                 else false
           in if litDisjoint then false
              else
                let srcTable = if srcOvl && A.length xs >= 16 then Just (fieldIndexOf src) else Nothing
                in properties 0 srcOvl dstOvl srcTable Nothing xs ys 0 Nil
    TFunction _ _ _, TObject ys | comparing projection -> boxed src ys
    TFunction _ _ _, TObject ys ->
      let erase = if several isCall ys then eraseSignature else identity
      in not (disjointWeakObj src dst ys) && A.all (\f -> if isCall f then check (erase src) (erase f.ty) else f.optional) ys
    TObject xs, TFunction _ _ _ -> case map _.ty (A.filter isCall xs) of
      [] -> false
      [one] -> signature one dst
      many -> signature (TIntersection many) dst
    TArray x, TObject ys -> array src x ys
    TReadonlyArray x, TObject ys -> array src x ys
    TTuple { readonly: ro } xs, TObject ys ->
      let element = tupleElement xs
      in array (if ro then TReadonlyArray element else TArray element) element ys
    _, TObject [] -> case src of
      TNull -> false
      TUndefined -> false
      TUnknown -> false
      TVoid -> false
      _ -> true
    -- Comparability erases each signature's own parameters. Assignment
    -- still instantiates the source in the context of the target below.
    TFunction names _ _, TFunction target _ _
      | comparing projection && not (A.null names && A.null target) ->
        signature (eraseSignature src) (eraseSignature dst)
    TFunction names ps result, TFunction target qs expected | not (A.null names && A.null target) ->
      -- Target parameters are chosen by the caller. Give each a fresh
      -- identity to prevent capture by outer aliases or nested signatures.
      let fresh i _ = "#signature" <> show depth <> "." <> show i
          ids = A.mapWithIndex fresh target
          rigid = instantiate target (map (\name -> TNamed (-1) name []) ids)
          rename name p = (mapBound (substitute rigid) p) { name = name }
          scoped = parameters defs (A.zipWith rename ids target)
          args = map (\p -> p { ty = substitute rigid p.ty }) qs
          -- Inside a target generic signature, a naked type parameter T in a
          -- distributive conditional `T extends U ? X : Y` acts as its
          -- distributed form T_dist (constrained by T) in X and Y, so an
          -- instantiated source signature's non-distributed T cannot satisfy it.
          rawReturns = substitute rigid expected
          distIds = A.fromFoldable (Set.fromFoldable (collectDist rawReturns))
            where
            collectDist = case _ of
              TConditional b p@(TNamed _ pn []) t y n | A.elem pn ids ->
                let binder = if b == "" then pn else b
                    used = mayReferTo (_ == binder) y || mayReferTo (_ == binder) n
                in (if used then [pn] else []) <> collectDist p <> collectDist t <> collectDist y <> collectDist n
              TConditional _ p t y n -> collectDist p <> collectDist t <> collectDist y <> collectDist n
              TNamed _ _ as -> A.concatMap (collectDist <<< _.ty) as
              TArray a -> collectDist a
              TReadonlyArray a -> collectDist a
              TUnion ts -> A.concatMap collectDist ts
              TIntersection ts -> A.concatMap collectDist ts
              TTuple _ xs -> A.concatMap collectDist xs
              TSlot _ _ _ _ x -> collectDist x
              TObject fs -> A.concatMap (collectDist <<< _.ty) fs
              TFunction _ fps r -> A.concatMap (collectDist <<< _.ty) fps <> collectDist r
              _ -> []
          markDistributed = case _ of
            TConditional b p@(TNamed _ pn []) t y n | A.elem pn distIds ->
              let binder = if b == "" then pn else b
                  dt = TNamed (-1) ("#dist#" <> pn) []
                  sub = substitute (Map.singleton binder dt)
              in TConditional "" p (markDistributed t) (sub (markDistributed y)) (sub (markDistributed n))
            TConditional b p t y n -> TConditional b (markDistributed p) (markDistributed t) (markDistributed y) (markDistributed n)
            TNamed at nm as -> TNamed at nm (map (\a -> a { ty = markDistributed a.ty }) as)
            TArray a -> TArray (markDistributed a)
            TReadonlyArray a -> TReadonlyArray (markDistributed a)
            TUnion ts -> TUnion (map markDistributed ts)
            TIntersection ts -> TIntersection (map markDistributed ts)
            TTuple ro xs -> TTuple ro (map markDistributed xs)
            TSlot at nm opt r x -> TSlot at nm opt r (markDistributed x)
            TObject fs -> TObject (map (mapField markDistributed) fs)
            TFunction ns fps r -> TFunction ns (map (\p -> p { ty = markDistributed p.ty }) fps) (markDistributed r)
            other -> other
          returns = if A.null distIds then rawReturns else markDistributed rawReturns
          scopedWithDist = A.foldl (\m pn -> Map.insert ("#dist#" <> pn) (Parameter (TNamed (-1) pn [])) m) scoped distIds
          -- Check arity before return-type inference can turn a required
          -- source parameter into void. Its own binders hide outer aliases.
          enoughArguments =
            let local = parameters defs names
                inputs = positional resolve local (runtimeParameters ps)
                outputs = positional resolve scoped (runtimeParameters args)
            in A.length inputs <= A.length outputs ||
               not (isNothing (A.last outputs >>= Library.restType)) ||
               minimumArgumentsWith resolve local inputs <= A.length outputs
          receiverPair = case A.head ps, A.head args of
            Just p, Just q | p.name == "this" && q.name == "this" -> { p: [p], q: [q] }
            _, _ -> { p: [], q: [] }
          evidence = inferSignature names (receiverPair.p <> runtimeParameters ps) result (receiverPair.q <> positional resolve scoped (runtimeParameters args)) rawReturns
          -- Distinct return declarations need not use their parameters
          -- in the same order, or at all. Match shared members once,
          -- preserving the evidence already supplied by arguments.
          shape local ty = case resolve local ty of
            TIntersection parts -> intersectWith resolve local parts
            other -> other
          table = case result, rawReturns of
            TNamed _ x xs, TNamed _ y _
              | x /= y && not (A.null xs) && Map.size evidence < A.length names ->
                let left = shape (parameters defs names) result
                    right = shape scoped rawReturns
                    -- Align only the caller's own binders. A computed
                    -- member type may depend on several local parameters.
                    binder (TNamed _ n []) = A.elem n ids
                    binder _ = false
                in Map.union evidence (Map.filter binder (inferSignature names [] left [] right))
            _, _ -> evidence
          allowed sub p = case Map.lookup p.name sub of
            Nothing -> true
            Just t -> inferred p.constraint || compareTypes projection resolve scoped depth path t (substitute sub p.constraint)
          runWith sub =
            let scoped' = A.foldl (\m p -> if Map.member p.name sub || not (memberDef p.name m) then m else Map.delete p.name m) scopedWithDist names
            in compareAs projection resolve scoped' depth path mode (substitute sub (TFunction [] ps result)) (TFunction [] args returns)
          directPositional =
            A.length names == A.length ids && not (A.null names) &&
              let direct = instantiate names (map (\id -> TNamed (-1) id []) ids)
                  sameSub = A.all (\p -> case Map.lookup p.name table, Map.lookup p.name direct of
                    Just a, Just b -> sameType a b
                    Nothing, Nothing -> true
                    _, _ -> false) names
              in not sameSub && A.all (allowed direct) names && runWith direct
          filledConstraints =
            let filled = A.foldl (\m p ->
                  if Map.member p.name m then m
                  else if not (inferred p.defaultType) then Map.insert p.name (substitute m p.defaultType) m
                  else if not (inferred p.constraint) then Map.insert p.name (substitute m p.constraint) m
                  else m) table names
            in Map.size filled > Map.size table && A.all (allowed filled) names && runWith filled
      in enoughArguments &&
         ((A.all (allowed table) names && runWith table)
          || directPositional
          || filledConstraints
          || (let paramEvidence = inferSignature names (receiverPair.p <> runtimeParameters ps) TInfer (receiverPair.q <> positional resolve scoped (runtimeParameters args)) TInfer
                  hasReturnOnly = A.any (\p -> not (inferred p.constraint) && Map.member p.name table && not (Map.member p.name paramEvidence)) names
              in if hasReturnOnly then
                   let relaxed = A.foldl (\m p ->
                         if not (inferred p.constraint) && Map.member p.name m && not (Map.member p.name paramEvidence) then
                           Map.insert p.name (substitute m p.constraint) m
                         else m) table names
                   in A.all (allowed relaxed) names && runWith relaxed
                 else if mode == Method then
                   let relaxed = A.foldl (\m p ->
                         if not (inferred p.constraint) && not (allowed m p) then
                           Map.insert p.name (substitute m p.constraint) m
                         else m) table names
                   in A.all (allowed relaxed) names && runWith relaxed
                 else false))
    TFunction _ raw _, TFunction _ other expected
      | Just r <- A.last other, r.rest, TUnion arms <- resolve defs r.ty, not (A.null arms)
      , (case A.last raw of
          Just sr -> sr.rest
          Nothing -> false)
        || not (A.any (\a -> case resolve defs a of
            TTuple { readonly: true } _ -> true
            _ -> false) arms) ->
        let prefix = A.take (A.length other - 1) other
        in A.all (\arm -> compareAs projection resolve defs (depth + 1) path mode src (TFunction [] (A.snoc prefix (r { ty = arm })) expected)) arms
    TFunction _ raw result, TFunction _ _ _
      | Just r <- A.last raw, r.rest, TUnion arms <- resolve defs r.ty, not (A.null arms) ->
        let prefix = A.take (A.length raw - 1) raw
        in A.any (\arm -> compareAs projection resolve defs (depth + 1) path mode (TFunction [] (A.snoc prefix (r { ty = arm })) result) dst) arms
    TFunction _ raw result, TFunction _ other expected ->
      let ps = positional resolve defs (runtimeParameters raw)
          qs = positional resolve defs (runtimeParameters other)
          rest = A.last ps >>= Library.restType
          impossibleRest ty = case resolve defs ty of
            TNever -> true
            TIntersection parts -> case intersectWith resolve defs parts of
              TNever -> true
              TObject fs -> A.any (\f -> not f.optional && case resolve defs f.ty of
                TNever -> true
                _ -> false) fs
              _ -> false
            _ -> false
          unboundedTargetRest = case A.last qs of
            Just q | q.rest -> case resolve defs q.ty of
              TAny -> true
              t -> impossibleRest t
            _ -> false
          argument p = case Library.restType p of
            Just element -> element
            -- Comparing a tuple rest of [] | [T] to an ordinary method
            -- compares its one possible slot, not the tuple container.
            Nothing | p.rest, TUnion [TTuple _ [], TTuple _ [item]] <- p.ty -> slotType item
            Nothing -> optional p.optional p.ty
          -- A callback receives values produced by the method, so the
          -- callback's inputs vary covariantly with the enclosing type.
          -- Only its return may still be compared in either direction.
          callback d ty
            | d >= 64 = false
            | otherwise = case ty of
                TFunction _ _ (TPredicate _ _ _ _ _) -> false
                TFunction _ _ _ -> true
                TNamed _ n _ | Just (AliasBody _ body _ _ _) <- lookupDef n defs -> callback (d + 1) body
                TUnion [one, TUndefined] -> callback (d + 1) one
                TUnion [TUndefined, one] -> callback (d + 1) one
                _ -> false
          parameter q p
            | mode == Strict || mode == StrictParam = compareAs projection resolve defs depth path StrictParam q p
            | mode /= Method = check q p
            | callback depth q && callback depth p =
                compareAs projection resolve defs depth path Callback q p
                  || (check TUndefined q && not (check TUndefined p) && check p q)
            | otherwise = check p q || check q p
          -- Inside a strict function parameter, receiver still uses Strict.
          accepts i q = case A.index ps i of
            Just p
              | p.rest && q.rest && (isNothing (Library.restType p) || isNothing (Library.restType q)) ->
                  parameter q.ty p.ty
              | otherwise -> parameter (argument q) (argument p)
            Nothing -> case rest of
              Just item -> parameter (argument q) item
              Nothing -> true
          -- A variadic target continues past its last written parameter.
          -- Compare each remaining source slot with that element type.
          tail = unboundedTargetRest || case A.last qs >>= Library.restType of
            Just item -> A.all (\p -> parameter item (argument p)) (A.drop (A.length qs) ps)
            Nothing -> A.length ps <= A.length qs || minimumArgumentsWith resolve defs ps <= A.length qs
          -- The explicit receiver is erased from the runtime arguments,
          -- but is checked separately using the signature's variance.
          receiver = case A.head raw, A.head other of
            Just p, Just q | p.name == "this" && q.name == "this" ->
              if sameTypeRef p.ty q.ty && sameRefTrue p.ty then true
              else case resolve defs p.ty of
                TVoid -> true
                _ ->
                  if mode /= Strict && mode /= StrictParam then
                    receiverFits projection resolve defs depth path p q ||
                    receiverFits projection resolve defs depth path q p
                  else
                    receiverFits projection resolve defs depth path q p
            _, _ -> true
          allParams i = case A.index qs i of
            Nothing -> true
            Just q -> accepts i q && allParams (i + 1)
      in tail && receiver && (unboundedTargetRest || allParams 0)
        && (case result, expected of
              _, TVoid -> true
              _, _ | TVoid <- resolve defs expected -> true
              TPredicate _ n i a x, TPredicate _ m j b y ->
                a == b && (n == "this") == (m == "this") && i == j &&
                  (inferred y || not (inferred x) && check x y)
              _, TPredicate _ _ _ assertion _ -> assertion
              _, _ -> check (returnValue result) expected || mode == Callback && check expected (returnValue result))
    _, _ -> false

splitCallableIntersection :: Resolver -> Definitions -> Array Type -> Maybe { callable :: Type, props :: Type }
splitCallableIntersection resolve defs ts =
  let collect state part = case resolve defs part of
        fn@(TFunction _ _ _) -> state { fns = A.snoc state.fns fn }
        TObject fs ->
          let calls = map _.ty (A.filter isCall fs)
              others = A.filter (not <<< isCall) fs
          in state { fns = state.fns <> calls, fields = state.fields <> others }
        TIntersection nested -> foldl collect state nested
        _ -> state { hasOther = true }
      res = foldl collect { fns: [], fields: [], hasOther: false } ts
  in if res.hasOther || A.null res.fns then Nothing
     else
       let callable = case res.fns of
             [one] -> one
             many -> TIntersection many
           props = TObject (mergeFieldsAll res.fields)
       in Just { callable, props }

-- Count distinct call signatures, not intersection constituents. Two
-- names for the same declaration do not introduce a second overload.
-- The relation also compares the signatures of separate declarations.
overloadList :: Resolver -> Definitions -> Array Type -> Maybe (Array Type)
overloadList resolve defs ts =
  let callable (TFunction _ _ _) = true
      callable _ = false
      collect state part =
        let include next = case resolve defs part of
              f@(TFunction _ _ _) -> next { signatures = A.snoc next.signatures f }
              TObject fs -> next { signatures = next.signatures <> map _.ty (A.filter isCall fs) }
              _ -> next
        in case part of
          TNamed at n [] | at /= -2 ->
            let name = origin defs 0 n
            in if Set.member name state.seen then state
               else include (state { seen = Set.insert name state.seen })
          _ -> include state
  in if A.length ts < 2 then Nothing
     else if A.all callable ts then Just ts
     else let group = foldl collect { seen: Set.empty, signatures: [] } ts
          in if A.length group.signatures > 1 then Just group.signatures else Nothing

-- When an intersection repeats the very same call signature there is
-- only one signature to instantiate. Compare under fresh binders so
-- renaming a local type parameter does not change the result.
identicalSignature :: Type -> Type -> Boolean
identicalSignature (TFunction ns ps ret) (TFunction ms qs result)
  | A.length ns == A.length ms && A.length ps == A.length qs =
      let names = A.mapWithIndex (\i _ -> TNamed (-1) ("#overload" <> show i) []) ns
          left = substitute (instantiate ns names)
          right = substitute (instantiate ms names)
          equal x y = case left x, right y of
            TInfer, TInfer -> true
            a, b -> sameArgument a b
          sameParam p q = p.optional == q.optional && p.rest == q.rest
            && (p.name == "this") == (q.name == "this") && equal p.ty q.ty
          sameBound p q = equal p.constraint q.constraint && equal p.defaultType q.defaultType
      in equal ret result && allZip sameBound ns ms && allZip sameParam ps qs
identicalSignature _ _ = false

-- A polymorphic receiver can be an intersection containing the method
-- being checked. Track the directed comparison on this path only. Keep
-- receiver edges separate from ordinary aliases so the first visit
-- still checks the receiver's remaining fields and other signatures.
receiverFits :: RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> Param -> Param -> Boolean
receiverFits projection resolve defs depth path from to =
  case findCompared from.ty to.ty path of
    Just ancDepth -> markAssumedAt ancDepth true
    Nothing ->
      let edge = Receiver depth from.ty to.ty
      in onPath edge path || compareTypes projection resolve defs depth (A.cons edge path) from.ty to.ty
