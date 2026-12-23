module Typurs.Check.Structural (SignatureMode(..), apparentWith, readBound, viableProduct, conditionalTargets, distributedSubject, assignableUsing, assignableConditional, evalConditionalCore, assignableWith, assignableWithCustom, comparableWith, assignableMemberWith, intersectWith, intersectFor, mergeFieldsAll, disjointWeak, inferSignature, indexCoverage) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Either (Either(..))
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.Traversable (traverse)
import Data.Foldable (any, foldl)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Tuple (Tuple(..))
import Typurs.Check.Async as Async
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.TypeModel
import Typurs.Check.Template as Template
import Typurs.Check.Web as Web
import Typurs.Memo (markAssumed, markNearLimit, reuseMapKeyValue, reuseRelation, reuseScopedRelation, reuseSubRelation, reuseSubScopedRelation, reuseTypeFlag, reuseTypeValue, sameTypeRef)
import Typurs.NameIndex as Names
import Typurs.Parser.Enum (parseNumber)
import Typurs.Syntax (Field, FieldKind(..), Param, TypeParam, Type(..))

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
      present name = case Map.lookup name defs of
        Just (Parameter bound) | TUnion xs <- resolve defs bound, A.any nullish xs ->
          primitiveBound resolve defs parts
        _ -> Nothing
      reduced = case parts of
        [TNamed _ name [], TObject []] -> present name
        [TObject [], TNamed _ name []] -> present name
        _ -> Nothing
  in case reduced of
    Just t -> t
    Nothing -> intersectFor resolve defs Nothing parts

-- When testing a single named property, only fields of that name can
-- participate. Collect all bases first so non-object constituents still
-- trigger the ordinary fallback. Keep duplicate and optional declarations
-- in their original order, and use the full shape for index signatures.
intersectFor :: Resolver -> Definitions -> Maybe String -> Array Type -> Type
intersectFor resolve defs wanted ts =
  case intersectionGroups resolve defs ts of
    Just groups ->
      let fs = A.concat groups
          relevant = case wanted of
            Just name -> A.filter (\f -> f.name == name) fs
            Nothing -> fs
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
                in if A.length surviving < A.length arms then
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
  if A.any signature ts then Nothing else fields 0 ts
  where
  signature (TFunction _ _ _) = true
  signature _ = false
  -- Inherited interfaces can themselves extend instantiated generic
  -- interfaces. Materialize each level before merging member symbols.
  fields depth members
    | depth >= 64 = Nothing
    | otherwise =
        let collect t = case resolve defs t of
              TObject fs -> Just [fs]
              TIntersection nested -> fields (depth + 1) nested
              TUnknown -> Just []
              -- An unresolved base declaration contributes no inherited
              -- fields. Its diagnostic belongs to the base reference.
              TAny | TNamed _ n _ <- t, not (Map.member n defs) -> Just []
              _ -> Nothing
            -- One non-object constituent requires the ordinary relation.
            -- Leave later aliases and conditionals unexpanded in that case.
            parts i acc = case A.index members i of
              Nothing -> Just (A.concat (A.fromFoldable (List.reverse acc)))
              Just t -> case collect t of
                Nothing -> Nothing
                Just fs -> parts (i + 1) (Cons fs acc)
        in parts 0 Nil

mergeFieldsAll :: Array Field -> Array Field
mergeFieldsAll relevant =
  let hasComputedKey = A.any (\f -> case f.kind of
        ComputedKey _ _ -> true
        _ -> false) relevant
      plainNamed f = case f.kind of
        NamedKey -> true
        ReadonlyKey -> true
        MethodKey -> true
        ClassProperty _ access _ -> access /= "private-id"
        AccessorKey a -> not hasComputedKey && inferred a.key
        _ -> false
      nonNamedSpecial f = case f.kind of
        IndexKey _ _ -> true
        ComputedKey _ _ -> true
        ComputedMethod _ -> true
        CallKey -> true
        ConstructKey -> true
        ConstructorTypeKey _ -> true
        ClassKey -> true
        ClassConstructor _ -> true
        AbstractClass _ _ -> true
        ClassProperty _ "private-id" _ -> true
        _ -> false
      combine old f =
        let bothOptional = f.optional && old.optional
            read field = optional (field.optional && not bothOptional) field.ty
            common = intersectTypes [read old, read f]
        in f { optional = bothOptional, ty = common }
      stepAll acc f
        | plainNamed f = case Map.lookup f.name acc.table of
            Nothing -> acc { order = Cons (Left f.name) acc.order, table = Map.insert f.name f acc.table }
            Just old -> acc { table = Map.insert f.name (combine old f) acc.table }
        | otherwise = case A.findIndex (sameField f) acc.special of
            Nothing ->
              let idx = A.length acc.special
              in acc { order = Cons (Right idx) acc.order, special = A.snoc acc.special f }
            Just idx -> case A.index acc.special idx of
              Nothing -> acc
              Just old -> acc { special = fromMaybe acc.special (A.updateAt idx (combine old f) acc.special) }
  in if A.length relevant <= 16 || not (A.all (\f -> plainNamed f || nonNamedSpecial f) relevant) then foldl mergeField [] relevant
     else
       let built = foldl stepAll { order: Nil, table: Map.empty, special: [] } relevant
           emit (Left name) = Map.lookup name built.table
           emit (Right idx) = A.index built.special idx
       in A.mapMaybe emit (A.fromFoldable (List.reverse built.order))

mergeField :: Array Field -> Field -> Array Field
mergeField fs f = case A.find (sameField f) fs of
  Nothing -> A.snoc fs f
  Just old ->
    let bothOptional = f.optional && old.optional
        -- If only one side is optional, it may admit undefined from
        -- the required side. A shared optional flag already covers it.
        read field = optional (field.optional && not bothOptional) field.ty
        common = intersectTypes [read old, read f]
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
  closed = not <<< mayReferTo (_ == "this")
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
      args = foldZip (\m p q -> pair p q m) Map.empty ps targets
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
      let mbIdx = if A.length gs >= 8 && A.length fs >= 2 then Just (reuseTypeValue dstObj buildFieldIndex) else Nothing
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

-- The conditional resolver can skip unrelated declarations while
-- preserving its own alias stack. Other resolvers retain their full rules.
type ScopedEval = Definitions -> Int -> Array String -> Type -> Type -> Boolean

assignableUsing :: Maybe (String -> Resolver) -> Resolver -> Definitions -> Type -> Type -> Boolean
assignableUsing projection resolve initial =
  let relation = case projection of
        Just select -> Project (-1) [] select Nothing
        Nothing -> Direct
  in compareAs relation resolve initial 0 [] Strict

assignableConditional :: Int -> Array String -> (String -> Resolver) -> ScopedEval -> Resolver -> Definitions -> Type -> Type -> Boolean
assignableConditional condDepth condPath select evalFn resolve defs =
  compareAs (Project condDepth condPath select (Just evalFn)) resolve defs 0 [] Strict

evalConditionalCore :: Int -> Array String -> (String -> Resolver) -> ScopedEval -> Resolver -> Definitions -> Int -> SignatureMode -> Type -> Type -> Boolean
evalConditionalCore condDepth condPath select evalFn resolve defs depth mode =
  compareAsCore (Project condDepth condPath select (Just evalFn)) resolve defs depth [] mode

-- Assertions test both structural directions. Within one direction the
-- target still determines the required members, but unions need only
-- one overlapping pair, even inside properties and array elements.
comparableWith :: Resolver -> Definitions -> Type -> Type -> Boolean
comparableWith resolve defs src dst =
  let test = compareAs Comparable resolve defs 0 [] Strict
  in test dst src || test src dst

assignableMemberWith :: Resolver -> Definitions -> Type -> Field -> Boolean
assignableMemberWith resolve defs actual expected =
  compareAs Direct resolve defs 0 [] (methodTarget expected.kind) actual expected.ty

data SignatureMode = Strict | StrictParam | Method | Callback

derive instance eqSignatureMode :: Eq SignatureMode

methodTarget :: FieldKind -> SignatureMode
methodTarget = case _ of
  MethodKey -> Method
  ComputedMethod _ -> Method
  ClassProperty _ _ info | info.method -> Method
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
  | Receiver Param Param

type RelationPath = Array RelationStep

onPath :: RelationStep -> RelationPath -> Boolean
onPath step path = markAssumed (A.any (matches step) path)
  where
  matches (Compared _ x y) (Compared _ a b) = sameType x a && sameType y b
  matches (Receiver x y) (Receiver a b) =
    x.at == a.at && y.at == b.at && sameType x.ty a.ty && sameType y.ty b.ty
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
  _, _, _ -> false
  where
  arguments i current prior names = case A.index current i, A.index prior i of
    Nothing, Nothing -> Just names
    Just u, Just v -> case match u.ty v.ty names of
      Just more -> arguments (i + 1) current prior more
      Nothing -> Nothing
    _, _ -> Nothing
  match (TNamed _ newer []) (TNamed _ older []) names
    | Just (Parameter prior) <- Map.lookup older defs
    , Just (Parameter bound) <- Map.lookup newer defs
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
expanding :: Definitions -> RelationPath -> Type -> Type -> Boolean
expanding defs path src dst
  | A.null path = false
  | otherwise = markAssumed (search 0 false src dst || (A.length path >= 2 && nonShrinkingRepeat path src dst))
  where
  -- Mutually recursive generic classes (e.g. A<T> -> B<A<T>> -> A<B<A<T>>>)
  -- can grow across fresh signature parameters or wrappers so structural
  -- `containsTerm` misses the wrap. Count prior comparisons of the same
  -- generic constructor pair whose argument nesting depth did not shrink;
  -- finite nested inputs strictly shrink at every step and never trigger.
  argDepth :: Int -> Type -> Int
  argDepth cap _ | cap <= 0 = 0
  argDepth cap ty = case ty of
    TNamed _ _ args | not (A.null args) -> 1 + maxOf (map (\a -> argDepth (cap - 1) a.ty) args)
    TArray t -> 1 + argDepth (cap - 1) t
    TReadonlyArray t -> 1 + argDepth (cap - 1) t
    TTuple _ xs -> 1 + maxOf (map (\x -> argDepth (cap - 1) (slotType x)) xs)
    TUnion ts -> maxOf (map (argDepth (cap - 1)) ts)
    TIntersection ts -> maxOf (map (argDepth (cap - 1)) ts)
    TIndexed _ o k -> 1 + max (argDepth (cap - 1) o) (argDepth (cap - 1) k)
    TMapped m -> 1 + max (argDepth (cap - 1) m.keys) (argDepth (cap - 1) m.value)
    TConditional _ p t y n -> 1 + max (max (argDepth (cap - 1) p) (argDepth (cap - 1) t)) (max (argDepth (cap - 1) y) (argDepth (cap - 1) n))
    TKeyOf o -> 1 + argDepth (cap - 1) o
    TTemplate _ ps -> 1 + maxOf (map (\p -> argDepth (cap - 1) p.ty) ps)
    TObject fs -> 1 + maxOf (map (\f -> argDepth (cap - 1) f.ty) fs)
    TFunction _ ps r -> 1 + max (argDepth (cap - 1) r) (maxOf (map (\p -> argDepth (cap - 1) p.ty) ps))
    _ -> 0
  maxOf = foldl max 0
  isMappedAlias n = case Map.lookup n defs of
    Just (AliasBody _ (TMapped _) _ _ false) -> true
    _ -> false
  nonShrinkingRepeat p (TNamed _ x xs) (TNamed _ y ys)
    | not (A.null xs) && not (isMappedAlias x) =
        let hasNameMatch = A.any (\step -> case step of
              Compared _ (TNamed _ ax axs) (TNamed _ by _) -> ax == x && by == y && not (A.null axs)
              Projected (TNamed _ ax axs) (TNamed _ by _) -> ax == x && by == y && not (A.null axs)
              _ -> false) p
        in if not hasNameMatch then false
           else
             let curL = argDepth 12 src
                 curR = argDepth 12 dst
                 needHits = if curL >= 12 || curR >= 12 then 1 else 2
                 matchesStep a@(TNamed _ ax axs) b@(TNamed _ by bys) =
                   ax == x && by == y && not (A.null axs)
                     && argDepth 12 a <= curL
                     && (A.null ys || (not (A.null bys) && argDepth 12 b <= curR))
                 matchesStep _ _ = false
                 count i hits
                   | hits >= needHits = true
                   | otherwise = case A.index p i of
                       Nothing -> false
                       Just step -> case step of
                         Compared _ a b | matchesStep a b -> count (i + 1) (hits + 1)
                         Projected a b | matchesStep a b -> count (i + 1) (hits + 1)
                         _ -> count (i + 1) hits
             in count 0 0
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
    (grows left a && (grows right b || sameType right b))
      || (grows right b && sameType left a)
      || growsTagged left right a b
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
  positiveIn param d body
    | d >= 6 = false
    | not (mayReferTo (_ == param) body) = true
    | otherwise = case body of
        TNamed _ n [] -> n == param
        TNamed _ n args | not (A.null args), Just (AliasBody ps rhs _ _ false) <- Map.lookup n defs
          , A.length args <= A.length ps ->
            A.all identity (A.zipWith (\p a -> not (mayReferTo (_ == param) a.ty)
              || (positiveIn p.name (d + 1) rhs && positiveIn param (d + 1) a.ty)) ps args)
        TUnion ts -> A.all (positiveIn param (d + 1)) ts
        TIntersection ts -> A.all (positiveIn param (d + 1)) ts
        TArray t -> positiveIn param (d + 1) t
        TReadonlyArray t -> positiveIn param (d + 1) t
        TTuple _ ts -> A.all (positiveIn param (d + 1) <<< slotType) ts
        TSlot _ _ _ _ t -> positiveIn param (d + 1) t
        TMapped m | inferred m.rename && m.name /= param -> positiveIn param (d + 1) m.value
        TIndexed _ base key | not (mayReferTo (_ == param) key) -> positiveIn param (d + 1) base
        TConditional binder probe _ yes no | binder /= param && not (mayReferTo (_ == param) probe) ->
          positiveIn param (d + 1) yes && positiveIn param (d + 1) no
        TObject fs -> A.all (\f -> not (mayReferTo (_ == param) f.ty) || (isPlainField f && positiveIn param (d + 1) f.ty)) fs
        _ -> false
  positiveNamed n args = case Map.lookup n defs of
    Just (AliasBody ps body _ _ _) ->
      A.length args <= A.length ps && A.all identity (A.zipWith (\p _ -> positiveIn p.name 0 body) ps args)
    _ -> false
  positiveContains depth _ _ | depth > 8 = false
  positiveContains depth outer inner =
    let below t = sameType t inner || positiveContains (depth + 1) t inner
    in case outer of
      TUnion ts -> A.any below ts
      TIntersection ts -> A.any below ts
      TArray t -> below t
      TReadonlyArray t -> below t
      TTuple _ ts -> A.any (below <<< slotType) ts
      TSlot _ _ _ _ t -> below t
      TObject fs -> A.any (\f -> isPlainField f && below f.ty) fs
      TMapped m | inferred m.rename -> below m.value
      TIndexed _ base _ -> below base
      TConditional _ probe _ yes no | not (containsTerm 0 probe inner) -> below yes || below no
      TNamed _ n args | not (A.null args) && positiveNamed n args -> A.any (below <<< _.ty) args
      _ -> false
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
          let paramAllowsWrap idx = case reuseMapKeyValue 2 defs n computeDeclaredVariances of
                Just vs -> case A.index vs idx of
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
  search i once left right = case A.index path i of
    Nothing -> false
    Just (Compared _ a b)
      | positiveGrows left right a b -> true
      | pairGrows left right a b -> once || search (i + 1) true a b || mutualGrowth i
      | otherwise -> search (i + 1) once left right
    Just (Projected a b)
      | positiveGrows left right a b -> true
      | pairGrows left right a b -> once || search (i + 1) true a b || mutualGrowth i
      | otherwise -> search (i + 1) once left right
    Just (Receiver _ _) -> search (i + 1) once left right
  sameFreshParam (TNamed _ a []) (TNamed _ b [])
    | Just (Parameter pa) <- Map.lookup a defs
    , Just (Parameter pb) <- Map.lookup b defs = sameType pa pb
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
  containsTerm depth _ _ | depth > 12 = false
  containsTerm depth outer inner =
    let below t = sameType t inner || containsTerm (depth + 1) t inner
    in case outer of
      -- A freshly instantiated method can wrap its parent's parameter
      -- in the next constraint instead of the returned reference itself.
      TNamed _ n [] | Just (Parameter bound) <- Map.lookup n defs -> sameType bound inner || case bound of
        TNamed _ _ args -> A.any (\p -> sameType p.ty inner) args
        _ -> false
      TNamed _ _ args -> A.any (below <<< _.ty) args
      TObject fs -> A.any (below <<< _.ty) fs
      TUnion ts -> A.any below ts
      TIntersection ts -> A.any below ts
      TIndexed _ o k -> below o || below k
      TMapped m -> below m.keys || below m.value || (not (inferred m.rename) && below m.rename)
      TConditional _ p t y n -> below p || below t || below y || below n
      TKeyOf o -> below o
      TTemplate _ ps -> A.any (below <<< _.ty) ps
      TArray item -> below item
      TReadonlyArray item -> below item
      TTuple _ items -> A.any (below <<< slotType) items
      TFunction _ ps ret -> below ret || A.any (below <<< _.ty) ps
      _ -> false

data ParamVariance = VIndep | VBivar | VCov | VContra | VInvar | VUnmeas

derive instance eqParamVariance :: Eq ParamVariance

combineVariance :: ParamVariance -> ParamVariance -> ParamVariance
combineVariance VUnmeas _ = VUnmeas
combineVariance _ VUnmeas = VUnmeas
combineVariance VIndep v = v
combineVariance v VIndep = v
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
flipVariance v = v

composeVariance :: ParamVariance -> ParamVariance -> ParamVariance
composeVariance VIndep _ = VIndep
composeVariance _ VIndep = VIndep
composeVariance VUnmeas _ = VUnmeas
composeVariance _ VUnmeas = VUnmeas
composeVariance _ VBivar = VBivar
composeVariance VInvar _ = VInvar
composeVariance _ VInvar = VInvar
composeVariance VBivar _ = VBivar
composeVariance VCov v = v
composeVariance VContra v = flipVariance v

type VarianceResult =
  { var :: ParamVariance
  , rem :: Int
  , cycled :: Boolean
  , global :: Map.Map String ParamVariance
  , local :: Map.Map String ParamVariance
  }

computeDeclaredVariances :: Definitions -> String -> Maybe (Array ParamVariance)
computeDeclaredVariances defs x = case Map.lookup x defs of
  Just (AliasBody ps body _ _ iface) | not (A.null ps) && (iface || case body of
    TNamed _ _ _ -> false
    _ -> true) ->
      let step acc p =
            let res = measureVarianceBudget defs (Set.singleton x) x 0 8192 acc.global acc.local p.name body
            in { vars: A.snoc acc.vars res.var, global: res.global, local: res.local }
          done = A.foldl step { vars: [], global: Map.empty, local: Map.empty } ps
      in if A.all (eq VUnmeas) done.vars then Nothing else Just done.vars
  _ -> Nothing

measureVarianceBudget :: Definitions -> Set.Set String -> String -> Int -> Int -> Map.Map String ParamVariance -> Map.Map String ParamVariance -> String -> Type -> VarianceResult
measureVarianceBudget defs seen owner depth rem global0 local0 target ty
  | depth >= 32 || rem <= 0 = { var: VUnmeas, rem: 0, cycled: false, global: global0, local: local0 }
  | otherwise =
      let rem1 = rem - 1
          ret v r c g l = { var: v, rem: r, cycled: c, global: g, local: l }
          foldVars :: forall a. (Int -> Map.Map String ParamVariance -> Map.Map String ParamVariance -> a -> VarianceResult) -> ParamVariance -> Int -> Boolean -> Map.Map String ParamVariance -> Map.Map String ParamVariance -> Array a -> VarianceResult
          foldVars f acc0 r0 cyc0 g0 l0 xs = loop 0 acc0 r0 cyc0 g0 l0
            where
            n = A.length xs
            loop i acc r cyc g l
              | acc == VUnmeas || r <= 0 = ret VUnmeas 0 cyc g l
              | i >= n = ret acc r cyc g l
              | otherwise = case A.index xs i of
                  Nothing -> ret acc r cyc g l
                  Just x ->
                    let next = f r g l x
                        comb = combineVariance acc next.var
                        cyc' = cyc || next.cycled
                    in if comb == VUnmeas || next.rem <= 0 then ret VUnmeas 0 cyc' next.global next.local
                       else loop (i + 1) comb next.rem cyc' next.global next.local
          go r g l t = measureVarianceBudget defs seen owner (depth + 1) r g l target t
          goTarget tgt r g l t = measureVarianceBudget defs seen owner (depth + 1) r g l tgt t
          isCallbackParam d t
            | d >= 8 = false
            | otherwise = case t of
                TFunction _ _ (TPredicate _ _ _ _ _) -> false
                TFunction _ _ _ -> true
                TNamed _ n _ | Just (AliasBody _ body _ _ _) <- Map.lookup n defs -> isCallbackParam (d + 1) body
                TUnion [one, TUndefined] -> isCallbackParam (d + 1) one
                TUnion [TUndefined, one] -> isCallbackParam (d + 1) one
                _ -> false
          measureCallbackFn r g l ns ps retTy =
            if A.any (\p -> p.name == target) ns then ret VIndep r false g l
            else
              let rv = go r g l retTy
                  rv' = composeVariance VBivar rv.var
              in if rv' == VUnmeas || rv.rem <= 0 then ret VUnmeas 0 rv.cycled rv.global rv.local
                 else foldVars (\r' g' l' p -> go r' g' l' p.ty) rv' rv.rem rv.cycled rv.global rv.local ps
          measureMethodFn r g l ns ps retTy =
            if A.any (\p -> p.name == target) ns then ret VIndep r false g l
            else
              let rv = go r g l retTy
              in if rv.var == VUnmeas || rv.rem <= 0 then ret VUnmeas 0 rv.cycled rv.global rv.local
                 else foldVars (\r' g' l' p ->
                   if p.name == "this" then
                     let pv = go r' g' l' p.ty
                     in pv { var = flipVariance pv.var }
                   else case p.ty of
                     TFunction cns cps cret | not (isPredRet cret) -> measureCallbackFn r' g' l' cns cps cret
                     _ | isCallbackParam 0 p.ty -> ret VUnmeas 0 false g' l'
                     _ ->
                       let pv = go r' g' l' p.ty
                       in pv { var = composeVariance VBivar pv.var }) rv.var rv.rem rv.cycled rv.global rv.local ps
          isPredRet (TPredicate _ _ _ _ _) = true
          isPredRet _ = false
      in case ty of
          TNamed _ n [] | n == target -> ret VCov rem1 false global0 local0
          TNamed _ _ [] -> ret VIndep rem1 false global0 local0
          TNamed _ other args ->
            if not (A.any (mayReferTo (_ == target) <<< _.ty) args) then ret VIndep rem1 false global0 local0
            else if Set.member other seen then ret VIndep rem1 (other /= owner) global0 local0
            else if not (Map.member other defs) then
              if other == "Record" && A.length args == 2 then
                case A.index args 0, A.index args 1 of
                  Just k, Just v ->
                    let kv = go rem1 global0 local0 k.ty
                        c1 = composeVariance VContra kv.var
                    in if c1 == VUnmeas || kv.rem <= 0 then ret VUnmeas 0 kv.cycled kv.global kv.local
                       else
                         let vv = go kv.rem kv.global kv.local v.ty
                         in ret (combineVariance c1 (composeVariance VCov vv.var)) vv.rem (kv.cycled || vv.cycled) vv.global vv.local
                  _, _ -> ret VUnmeas 0 false global0 local0
              else if (Async.recognized other || other == "Array" || other == "ReadonlyArray"
                       || other == "Partial" || other == "Readonly"
                       || other == "NonNullable" || other == "Awaited") && A.length args == 1 then
                case A.index args 0 of
                  Just a0 -> go rem1 global0 local0 a0.ty
                  Nothing -> ret VUnmeas 0 false global0 local0
              else if Standard.collection other then
                foldVars (\r g l a -> go r g l a.ty) VIndep rem1 false global0 local0 args
              else if (other == "Pick" || other == "Omit" || other == "Exclude") && A.length args == 2 then
                case A.index args 0, A.index args 1 of
                  Just t0, Just k0 | not (mayReferTo (_ == target) k0.ty) -> go rem1 global0 local0 t0.ty
                  _, _ -> ret VUnmeas 0 false global0 local0
              else if Iterators.generic other then
                case A.index args 0, A.index args 1, A.index args 2 of
                  Just y0, Just r0, Just n0 ->
                    let yv = go rem1 global0 local0 y0.ty
                    in if yv.var == VUnmeas || yv.rem <= 0 then ret VUnmeas 0 yv.cycled yv.global yv.local
                       else
                         let rv = go yv.rem yv.global yv.local r0.ty
                             c1 = combineVariance yv.var rv.var
                             cy1 = yv.cycled || rv.cycled
                         in if c1 == VUnmeas || rv.rem <= 0 then ret VUnmeas 0 cy1 rv.global rv.local
                            else
                              let nv = go rv.rem rv.global rv.local n0.ty
                              in ret (combineVariance c1 (composeVariance VBivar nv.var)) nv.rem (cy1 || nv.cycled) nv.global nv.local
                  Just y0, Just r0, Nothing ->
                    let yv = go rem1 global0 local0 y0.ty
                    in if yv.var == VUnmeas || yv.rem <= 0 then ret VUnmeas 0 yv.cycled yv.global yv.local
                       else
                         let rv = go yv.rem yv.global yv.local r0.ty
                         in ret (combineVariance yv.var rv.var) rv.rem (yv.cycled || rv.cycled) rv.global rv.local
                  Just y0, Nothing, Nothing -> go rem1 global0 local0 y0.ty
                  _, _, _ -> ret VUnmeas 0 false global0 local0
              -- An unbound type name (neither in `defs` nor a built-in/library
              -- generic, e.g. a forward cycle reference on Pass 1) is never
              -- expanded by `Types.resolve` and is compared solely by name in
              -- `Structural.relate`, so its arguments do not affect variance.
              else if not (Library.isLibrary ty)
                   && Standard.typeArity other == 0
                   && not (Web.generic other)
                   && not (TypedArrays.generic other)
                   && not (A.elem other ["Required", "ThisType", "NoInfer", "Extract", "ReturnType", "InstanceType", "Parameters", "ConstructorParameters", "Uppercase", "Lowercase", "Capitalize", "Uncapitalize"]) then
                ret VIndep rem1 false global0 local0
              else ret VUnmeas 0 false global0 local0
            else case Map.lookup other defs of
              Just (AliasBody qs otherBody _ _ _) | A.length args <= A.length qs && A.length args >= minimumArity qs ->
                let seen' = Set.insert other seen
                    inst = if A.length args == A.length qs then Nothing else Just (instantiate qs (map _.ty args))
                    argAt i q = case A.index args i of
                      Just arg -> Just arg.ty
                      Nothing -> inst >>= Map.lookup q.name
                    nArgs = A.length qs
                    loopArgs i acc r cyc g l
                      | acc == VUnmeas || r <= 0 = ret VUnmeas 0 cyc g l
                      | i >= nArgs = ret acc r cyc g l
                      | otherwise = case A.index qs i of
                          Just q -> case argAt i q of
                            Just argTy ->
                              if not (mayReferTo (_ == target) argTy) then loopArgs (i + 1) acc r cyc g l
                              else
                                let av = go r g l argTy
                                    cyc1 = cyc || av.cycled
                                in if av.var == VIndep then loopArgs (i + 1) acc av.rem cyc1 av.global av.local
                                   else if av.var == VUnmeas || av.rem <= 0 then ret VUnmeas 0 cyc1 av.global av.local
                                   else
                                     let key = other <> "\x00" <> q.name
                                         ov = case Map.lookup key av.global of
                                           Just v -> ret v (av.rem - 1) false av.global av.local
                                           Nothing -> case Map.lookup key av.local of
                                             Just v -> ret v (av.rem - 1) true av.global av.local
                                             Nothing ->
                                               let res = measureVarianceBudget defs seen' other (depth + 1) av.rem av.global Map.empty q.name otherBody
                                                   g' = if not res.cycled && res.rem > 0 then Map.insert key res.var res.global else res.global
                                                   l' = if res.cycled && res.rem > 0 then Map.insert key res.var av.local else av.local
                                               in ret res.var res.rem res.cycled g' l'
                                         comb = combineVariance acc (composeVariance ov.var av.var)
                                         cyc2 = cyc1 || ov.cycled
                                     in if comb == VUnmeas || ov.rem <= 0 then ret VUnmeas 0 cyc2 ov.global ov.local
                                        else loopArgs (i + 1) comb ov.rem cyc2 ov.global ov.local
                            Nothing -> ret VUnmeas 0 cyc g l
                          Nothing -> ret VUnmeas 0 cyc g l
                in loopArgs 0 VIndep rem1 false global0 local0
              _ -> ret VUnmeas 0 false global0 local0
          TArray t -> go rem1 global0 local0 t
          TReadonlyArray t -> go rem1 global0 local0 t
          TTuple _ slots -> foldVars (\r g l s -> go r g l (slotType s)) VIndep rem1 false global0 local0 slots
          TUnion ts -> foldVars go VIndep rem1 false global0 local0 ts
          TIntersection ts -> foldVars go VIndep rem1 false global0 local0 ts
          TFunction ns ps retTy ->
            if A.any (\p -> p.name == target) ns then ret VIndep rem1 false global0 local0
            else
              let rv = go rem1 global0 local0 retTy
              in if rv.var == VUnmeas || rv.rem <= 0 then ret VUnmeas 0 rv.cycled rv.global rv.local
                 else foldVars (\r g l p -> let pv = go r g l p.ty in pv { var = flipVariance pv.var }) rv.var rv.rem rv.cycled rv.global rv.local ps
          TObject fs ->
            let fieldVar r g l f = case f.kind of
                  MethodKey -> case f.ty of
                    TFunction ns ps retTy -> measureMethodFn r g l ns ps retTy
                    _ -> go r g l f.ty
                  ClassProperty _ _ info | info.method -> case f.ty of
                    TFunction ns ps retTy -> measureMethodFn r g l ns ps retTy
                    _ -> go r g l f.ty
                  AccessorKey a ->
                    let gv = if a.getter then go r g l f.ty else ret VIndep r false g l
                    in if gv.var == VUnmeas || gv.rem <= 0 then ret VUnmeas 0 gv.cycled gv.global gv.local
                       else
                         let wv = go gv.rem gv.global gv.local a.write
                         in ret (combineVariance gv.var (flipVariance wv.var)) wv.rem (gv.cycled || wv.cycled) wv.global wv.local
                  IndexKey _ k ->
                    let kv = go r g l k
                        c1 = flipVariance kv.var
                    in if c1 == VUnmeas || kv.rem <= 0 then ret VUnmeas 0 kv.cycled kv.global kv.local
                       else
                         let vv = go kv.rem kv.global kv.local f.ty
                         in ret (combineVariance c1 vv.var) vv.rem (kv.cycled || vv.cycled) vv.global vv.local
                  NamedKey -> go r g l f.ty
                  ReadonlyKey -> go r g l f.ty
                  ClassProperty _ _ _ -> go r g l f.ty
                  CallKey -> go r g l f.ty
                  ConstructKey -> go r g l f.ty
                  ClassKey -> go r g l f.ty
                  ClassConstructor _ -> go r g l f.ty
                  AbstractClass _ _ -> go r g l f.ty
                  _ -> if mayReferTo (_ == target) f.ty then ret VUnmeas 0 false g l else ret VIndep r false g l
            in foldVars fieldVar VIndep rem1 false global0 local0 fs
          TMapped m ->
            if m.name == target then ret VIndep rem1 false global0 local0
            else if m.optional == "-?" then ret VUnmeas 0 false global0 local0
            else if not (inferred m.rename) && (mayReferTo (_ == target) m.rename || (mayReferTo (_ == m.name) m.rename && mayReferTo (_ == target) m.keys)) then
              ret VUnmeas 0 false global0 local0
            else
              let kv = go rem1 global0 local0 m.keys
                  c1 = flipVariance kv.var
              in if c1 == VUnmeas || kv.rem <= 0 then ret VUnmeas 0 kv.cycled kv.global kv.local
                 else
                   let vv = go kv.rem kv.global kv.local m.value
                   in ret (combineVariance c1 vv.var) vv.rem (kv.cycled || vv.cycled) vv.global vv.local
          TIndexed _ (TNamed _ other args) (TLiteral raw TString)
            | not (Set.member other seen)
            , Just (AliasBody qs (TObject fs) _ _ _) <- Map.lookup other defs
            , A.length qs == A.length args
            , Just field <- fieldNamed (unquote raw) fs ->
                let seen' = Set.insert other seen
                    nArgs = A.length args
                    loopArgs i acc r cyc g l
                      | acc == VUnmeas || r <= 0 = ret VUnmeas 0 cyc g l
                      | i >= nArgs = ret acc r cyc g l
                      | otherwise = case A.index qs i, A.index args i of
                          Just q, Just arg ->
                            if not (mayReferTo (_ == target) arg.ty) then loopArgs (i + 1) acc r cyc g l
                            else
                              let av = go r g l arg.ty
                                  cyc1 = cyc || av.cycled
                              in if av.var == VIndep then loopArgs (i + 1) acc av.rem cyc1 av.global av.local
                                 else if av.var == VUnmeas || av.rem <= 0 then ret VUnmeas 0 cyc1 av.global av.local
                                 else
                                   let ov = measureVarianceBudget defs seen' other (depth + 1) av.rem av.global Map.empty q.name field.ty
                                       comb = combineVariance acc (composeVariance ov.var av.var)
                                       cyc2 = cyc1 || ov.cycled
                                   in if comb == VUnmeas || ov.rem <= 0 then ret VUnmeas 0 cyc2 ov.global av.local
                                      else loopArgs (i + 1) comb ov.rem cyc2 ov.global av.local
                          _, _ -> ret VUnmeas 0 cyc g l
                in loopArgs 0 VIndep rem1 false global0 local0
          TKeyOf t ->
            let kv = go rem1 global0 local0 t
            in kv { var = flipVariance kv.var }
          TIndexed _ (TObject fs) (TLiteral raw TString)
            | Just field <- fieldNamed (unquote raw) fs ->
                go rem1 global0 local0 field.ty
          TIndexed _ base key
            | not (mayReferTo (_ == target) key)
            , (case base of
                TObject _ -> false
                _ -> true) ->
                go rem1 global0 local0 base
          TPredicate _ _ _ _ predTy -> go rem1 global0 local0 predTy
          TConditional binder probe test yes no
            | not (mayReferTo (_ == target) probe) && not (mayReferTo (_ == target) test) ->
                if binder == target then ret VIndep rem1 false global0 local0
                else
                  let yv = if A.any (\p -> p.name == target) (inferences test) then ret VIndep rem1 false global0 local0 else go rem1 global0 local0 yes
                  in if yv.var == VUnmeas || yv.rem <= 0 then ret VUnmeas 0 yv.cycled yv.global yv.local
                     else
                       let nv = go yv.rem yv.global yv.local no
                       in ret (combineVariance yv.var nv.var) nv.rem (yv.cycled || nv.cycled) nv.global nv.local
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
                in if pv.var == VUnmeas || pv.rem <= 0 then ret VUnmeas 0 pv.cycled pv.global pv.local
                   else if binder == "" then
                     go pv.rem pv.global pv.local yes
                   else if binder == target then
                     let bv = goTarget binder pv.rem pv.global pv.local yes
                     in ret (composeVariance bv.var pv.var) bv.rem (pv.cycled || bv.cycled) bv.global bv.local
                   else
                     let bv = goTarget binder pv.rem pv.global pv.local yes
                         c1 = composeVariance bv.var pv.var
                         cy1 = pv.cycled || bv.cycled
                     in if c1 == VUnmeas || bv.rem <= 0 then ret VUnmeas 0 cy1 bv.global bv.local
                        else if not (mayReferTo (_ == target) yes) then ret c1 bv.rem cy1 bv.global bv.local
                        else
                          let ov = go bv.rem bv.global bv.local yes
                          in ret (combineVariance c1 ov.var) ov.rem (cy1 || ov.cycled) ov.global ov.local
          -- A covariant guard chain ending in a top type (`unknown`/`any`)
          -- such as `T extends object ? { [K in keyof T]?: F<T[K]> } : unknown`
          -- is covariant whenever every guarded branch is covariant and either
          -- directly falls back to top or yields an optional/index-only shape.
          TConditional binder probe test yes no
            | not (mayReferTo (_ == target) test), A.null (inferences test)
            , topGuardChain true ty ->
                let pv = go rem1 global0 local0 probe
                in if pv.var /= VCov || pv.rem <= 0 then ret VUnmeas 0 pv.cycled pv.global pv.local
                   else
                     let armVar r g l arm =
                           if binder == "" || binder == target then go r g l arm
                           else
                             let bv = goTarget binder r g l arm
                             in if bv.var == VUnmeas || bv.rem <= 0 then ret VUnmeas 0 bv.cycled bv.global bv.local
                                else if not (mayReferTo (_ == target) arm) then bv
                                else
                                  let ov = go bv.rem bv.global bv.local arm
                                  in ret (combineVariance bv.var ov.var) ov.rem (bv.cycled || ov.cycled) ov.global ov.local
                         yv = armVar pv.rem pv.global pv.local yes
                         cy1 = pv.cycled || yv.cycled
                     in if (yv.var /= VCov && yv.var /= VIndep) || yv.rem <= 0 then ret VUnmeas 0 cy1 yv.global yv.local
                        else
                          let nv = armVar yv.rem yv.global yv.local no
                              cy2 = cy1 || nv.cycled
                          in if (nv.var /= VCov && nv.var /= VIndep) || nv.rem <= 0 then ret VUnmeas 0 cy2 nv.global nv.local
                             else ret (combineVariance VCov (combineVariance yv.var nv.var)) nv.rem cy2 nv.global nv.local
          -- A narrowing filter `T extends U ? Y(T) : never` (such as
          -- `CastToStringTuple<T>`, `AssertArray<T>`, or `OuterTypeOfFunction<T>`)
          -- preserves the variance of `yes` (covariant or contravariant) when
          -- `probe` is covariant, matching TS7's variance probing.
          TConditional binder probe test yes no
            | sameType no TNever, not (mayReferTo (_ == target) test), A.null (inferences test) ->
                let pv = go rem1 global0 local0 probe
                in if pv.var /= VCov || pv.rem <= 0 then ret VUnmeas 0 pv.cycled pv.global pv.local
                   else
                     let yv =
                           if binder == "" || binder == target then go pv.rem pv.global pv.local yes
                           else
                             let bv = goTarget binder pv.rem pv.global pv.local yes
                             in if bv.var == VUnmeas || bv.rem <= 0 then ret VUnmeas 0 bv.cycled bv.global bv.local
                                else if not (mayReferTo (_ == target) yes) then bv
                                else
                                  let ov = go bv.rem bv.global bv.local yes
                                  in ret (combineVariance bv.var ov.var) ov.rem (bv.cycled || ov.cycled) ov.global ov.local
                         cy1 = pv.cycled || yv.cycled
                     in if yv.var == VUnmeas || yv.rem <= 0 then ret VUnmeas 0 cy1 yv.global yv.local
                        else ret (if yv.var == VIndep then VCov else yv.var) yv.rem cy1 yv.global yv.local
          -- A self-recursive conditional (e.g. `UnionToTuple<T>`) whose arms
          -- terminate or recurse back into `seen` without introducing a
          -- directional use of `target` is bivariant in `probe` (matching TS7).
          TConditional _ probe test yes no
            | not (mayReferTo (_ == target) test), A.null (inferences test)
            , Set.member owner seen
            , mentionsName owner yes || mentionsName owner no ->
                let pv = go rem1 global0 local0 probe
                in if pv.var == VUnmeas || pv.rem <= 0 then ret VUnmeas 0 pv.cycled pv.global pv.local
                   else
                     let yv = go pv.rem pv.global pv.local yes
                         cy1 = pv.cycled || yv.cycled
                     in if yv.var /= VIndep || yv.rem <= 0 then ret VUnmeas 0 cy1 yv.global yv.local
                        else
                          let nv = go yv.rem yv.global yv.local no
                              cy2 = cy1 || nv.cycled
                          in if nv.var /= VIndep || nv.rem <= 0 then ret VUnmeas 0 cy2 nv.global nv.local
                             else ret VBivar nv.rem cy2 nv.global nv.local
          TConditional _ probe test (TNamed _ cap []) no
            | sameType no TNever
            , not (mayReferTo (_ == target) test)
            , cap /= target
            , A.any (\p -> p.name == cap) (inferences test)
            , covariantInfer cap test ->
                go rem1 global0 local0 probe
          -- TS7's conditional variance measurement combines the variance of
          -- its true and false branches when at least one branch uses the
          -- target parameter in a measurable direction (e.g.
          -- `Rest extends ZodTypeAny ? [...T, ...Rest["_output"][]] : T`).
          TConditional binder _ test yes no
            | not (mayReferTo (_ == target) test), A.null (inferences test) ->
                if binder == target then ret VIndep rem1 false global0 local0
                else
                  let yv = go rem1 global0 local0 yes
                  in if yv.var == VUnmeas || yv.rem <= 0 then ret VUnmeas 0 yv.cycled yv.global yv.local
                     else
                       let nv = go yv.rem yv.global yv.local no
                           combined = combineVariance yv.var nv.var
                           cy = yv.cycled || nv.cycled
                       in if combined == VIndep || combined == VUnmeas || nv.rem <= 0
                          then ret VUnmeas 0 cy nv.global nv.local
                          else ret combined nv.rem cy nv.global nv.local
          _ -> if mayReferTo (_ == target) ty then ret VUnmeas 0 false global0 local0 else ret VIndep rem1 false global0 local0
  where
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
  covariantInfer cap = go 0
    where
    go d _ | d >= 8 = false
    go d t = case t of
      TInference _ n _ -> n == cap
      TArray inner -> go (d + 1) inner
      TReadonlyArray inner -> go (d + 1) inner
      TTuple _ xs -> A.any (go (d + 1) <<< slotType) xs
      TSlot _ _ _ _ inner -> go (d + 1) inner
      TObject fs -> A.any (\f -> case f.kind of
        NamedKey -> go (d + 1) f.ty
        ReadonlyKey -> go (d + 1) f.ty
        IndexKey _ _ -> go (d + 1) f.ty
        _ -> false) fs
      TMapped m -> go (d + 1) m.value
      TUnion xs -> A.any (go (d + 1)) xs
      TIntersection xs -> A.any (go (d + 1)) xs
      _ -> false
data RelationMode = Direct | DirectCustom | Project Int (Array String) (String -> Resolver) (Maybe ScopedEval) | Comparable

comparing :: RelationMode -> Boolean
comparing Comparable = true
comparing _ = false

type Comparison = RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> Boolean

-- Follow non-cyclic transparent forwarding aliases targeting a generic named
-- declaration (e.g. `type ZodTypeAny = ZodType<any, any, any>` or cyclic module
-- self-references `#m#Hono<E, S, B> -> Hono<E, S, B>`).
unfoldForward :: Definitions -> Array String -> Type -> Maybe Type
unfoldForward defs seen = case _ of
  TNamed _ name args
    | A.length seen < 8, not (A.elem name seen)
    , Just (AliasBody ps target@(TNamed tAt tName tArgs) _ _ false) <- Map.lookup name defs
    , tAt /= -2, tName /= name, not (A.elem tName seen)
    , Just (AliasBody _ tBody _ _ tIface) <- Map.lookup tName defs
    , tIface || isObjOrInter tBody
    , A.length args >= minimumArity ps
    , not (A.any (\p -> p.modifier /= "" || p.name == tName) ps)
    , not (isParam tName)
    , not (A.null tArgs) ->
        let next = if A.null ps then target else substitute (instantiate ps (map _.ty args)) target
        in Just (fromMaybe next (unfoldForward defs (A.cons name seen) next))
  _ -> Nothing
  where
  isParam n = case Map.lookup n defs of
    Just (Parameter _) -> true
    _ -> false
  isObjOrInter = case _ of
    TObject _ -> true
    TIntersection _ -> true
    _ -> false

-- Follow only transparent aliases with no type arguments. Generic
-- instantiations and distinct declarations retain the full comparison.
origin :: Definitions -> Int -> String -> String
origin defs depth name
  | depth >= 64 = name
  | otherwise = case Map.lookup name defs of
      Just (AliasBody [] (TNamed at n []) _ _ _) | at /= -2 -> origin defs (depth + 1) n
      _ -> name

-- Imports of a concrete shape can differ in local name while forwarding
-- to the very same private declaration. Other arguments still require
-- structural comparison, including differently instantiated aliases.
sameReference :: Definitions -> Type -> Type -> Boolean
sameReference defs = sameRef 0
  where
  sameRef d _ _ | d >= 8 = false
  sameRef _ x y | sameTypeRef x y = true
  sameRef d x y = case x, y of
    TNamed i a [], TNamed j b []
      | i == -2 || j == -2 -> i == j && a == b
      | a == b || origin defs 0 a == origin defs 0 b -> true
    TNamed i a as, TNamed j b bs ->
      if (i == -2) == (j == -2) && a == b && A.length as == A.length bs
         && allZip (\p q -> sameRef (d + 1) p.ty q.ty) as bs
      then true
      else case unfoldForward defs [] x, unfoldForward defs [] y of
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
    _, _ -> exactSame 0 x y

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
  TObject xs, TObject ys -> sameElements sameExactField xs ys
  _, _ -> false
  where
  sameParam p q =
    p.rest == q.rest && p.optional == q.optional && exactSame (depth + 1) p.ty q.ty
  sameExactField f g =
    f.name == g.name && f.optional == g.optional && f.numeric == g.numeric
      && sameExactKind f g && exactSame (depth + 1) f.ty g.ty
  sameExactKind f g = case f.kind, g.kind of
    NamedKey, NamedKey -> true
    ReadonlyKey, ReadonlyKey -> true
    MethodKey, MethodKey -> true
    CallKey, CallKey -> true
    ConstructKey, ConstructKey -> true
    ConstructorTypeKey a1, ConstructorTypeKey b1 -> a1 == b1
    ClassKey, ClassKey -> f.at == g.at
    IndexKey ro1 k1, IndexKey ro2 k2 -> ro1 == ro2 && exactSame (depth + 1) k1 k2
    AccessorKey a1, AccessorKey b1 ->
      a1.getter == b1.getter && exactSame (depth + 1) a1.key b1.key && exactSame (depth + 1) a1.write b1.write
    ClassProperty id1 acc1 i1, ClassProperty id2 acc2 i2 ->
      id1 == id2 && acc1 == acc2 && i1.declaredBy == i2.declaredBy
        && i1.readonly == i2.readonly && i1.method == i2.method
        && i1.accessor == i2.accessor && i1.abstract == i2.abstract
        && i1.isStatic == i2.isStatic && i1.writeAccess == i2.writeAccess
        && exactSame (depth + 1) i1.write i2.write
    _, _ -> false

-- Intersecting inherited declarations may preserve an entire overload
-- list. An identical signature already witnesses assignability to that
-- one signature, without changing overload order at a call site.
sameSignature :: Type -> Type -> Boolean
sameSignature (TFunction [] ps result) (TFunction [] qs expected) =
  let sameParam p q =
        p.name == q.name && p.rest == q.rest && p.optional == q.optional &&
        sameArgument p.ty q.ty
  in A.length ps == A.length qs && sameArgument result expected &&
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
      TNamed _ name args | Just (AliasBody ps body _ _ _) <- Map.lookup name defs ->
        projectedMethod resolve defs (depth + 1) (substitute (instantiate ps (map _.ty args)) body)
      TIndexed _ owner key
        | TObject fs <- resolve defs owner, TLiteral raw _ <- resolve defs key
        , Just f <- readField (unquote raw) fs -> methodTarget f.kind == Method
      _ -> false

-- An interface may be reopened later. Its named fields therefore cannot
-- stand in for an undeclared dictionary, even through an alias. An
-- explicit string index also covers numeric keys. The string-to-any
-- wildcard is the exception used for unconstrained JS dictionaries.
requiresIndex :: Definitions -> Int -> Type -> Boolean
requiresIndex defs depth ty
  | depth >= 64 = false
  | otherwise = case ty of
      TNamed _ name _ -> case Map.lookup name defs of
        Just (AliasBody _ body _ _ iface) ->
          iface || (nonEmptyObject body && Map.member ("@class#" <> name) defs) || requiresIndex defs (depth + 1) body
        _ -> false
      TObject fs -> A.any (case _ of
        { kind: ClassProperty _ _ _ } -> true
        _ -> false) fs
      TIntersection parts -> A.any (requiresIndex defs (depth + 1)) parts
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
        TNamed _ name _ | Map.member name defs, TAny <- resolve defs ty -> true
        _ -> false
      hasAnyStringIndex = A.any (\g -> case g.kind of
        IndexKey _ k -> sameType (resolve defs k) TString && anyVal g.ty
        _ -> false) expected
      covered field = case field.kind of
        IndexKey _ k ->
          let key = resolve defs k
              wildcard = case key of
                TString -> anyVal field.ty
                TSymbol -> hasAnyStringIndex && anyVal field.ty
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
preferInstance resolve defs src arms = if A.all named arms then rank else arms
  where
  named (TNamed _ _ _) = true
  named _ = false
  rank =
    let application depth t = case t of
          TNamed _ n [] | depth < 8, Just (AliasBody [] body _ _ _) <- Map.lookup n defs ->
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

objectUsesReceiver :: Type -> Boolean
objectUsesReceiver (TObject fs) = A.any (usesReceiver <<< _.ty) fs
objectUsesReceiver _ = false

-- Preserve the identity of the complete instance when comparing fields
-- declared by a base. Other constituents keep their nominal references.
instantiateReceiver :: Resolver -> Definitions -> Type -> Type -> Type
instantiateReceiver resolve defs owner raw = case owner, raw of
  TNamed _ _ _, TObject _ | reuseTypeFlag 4 raw objectUsesReceiver -> bindFields owner raw
  _, TIntersection ts -> case receiverParts resolve defs owner 0 ts of
    Just updated -> TIntersection updated
    Nothing -> raw
  _, _ -> raw

bindFields :: Type -> Type -> Type
bindFields owner = replaceSingle "this" owner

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

-- Resolve a base only as far as its declared fields. Keep the original
-- intersection and its named members when no receiver needs to be bound.
receiverParts :: Resolver -> Definitions -> Type -> Int -> Array Type -> Maybe (Array Type)
receiverParts resolve defs owner depth parts
  | depth >= 64 = Nothing
  | otherwise = visit 0 Nothing
  where
  visit index changed = case A.index parts index of
    Nothing -> changed
    -- A signature here is an overload, not a base interface. Its
    -- receiver is handled by signature comparison, never by binding an
    -- object field. Avoid expanding such a leaf only to discard it.
    Just (TFunction _ _ _) -> visit (index + 1) changed
    Just (TUnion _) -> visit (index + 1) changed
    Just part@(TConditional _ _ _ _ _) | primitiveResult part -> visit (index + 1) changed
    Just part ->
      let update replacement = visit (index + 1) (A.updateAt index replacement (fromMaybe parts changed))
      in case resolve defs part of
        obj@(TObject _) | reuseTypeFlag 4 obj objectUsesReceiver -> update (bindFields owner obj)
        TIntersection nested | Just fields <- receiverParts resolve defs owner (depth + 1) nested ->
          update (TIntersection fields)
        _ -> visit (index + 1) changed

-- When the same generic interface reappears around a previous comparison
-- through its own receiver, expanding that receiver again only adds the
-- same outer layer. Keep checking its remaining members structurally.
growingReceiver :: RelationPath -> Type -> Type -> Boolean
growingReceiver path (TNamed _ x as) (TNamed _ y bs)
  | x == y, Just a <- A.head as, Just b <- A.head bs
  , TNamed _ l las <- a.ty, TNamed _ r lbs <- b.ty =
      ((x == l && y == r) || (l == r && case A.head las, A.head lbs of
        Just a0, Just b0 -> onPath (Compared 0 a0.ty b0.ty) path
        _, _ -> false))
        && onPath (Compared 0 a.ty b.ty) path
growingReceiver _ _ _ = false

-- Projections in an interface compare the owning type parameters as well
-- as the resulting properties. A callback input reverses this relation.
-- Collect polarity flags first so each direction is checked at most once.
projectedParameter :: Definitions -> (Type -> Type -> Boolean) -> String -> Type -> Type -> Type -> Boolean
projectedParameter defs check name a b root =
  let flags = collect false root
  in (not flags.pos || sameReference defs a b || sameType a b || check a b)
       && (not flags.neg || sameReference defs b a || sameType b a || check b a)
  where
  none = { pos: false, neg: false }
  both = { pos: true, neg: true }
  combine x y = { pos: x.pos || y.pos, neg: x.neg || y.neg }
  collect flip = case _ of
    TIntersection parts -> A.foldl (\acc part ->
      if acc.pos && acc.neg then both
      else case part of
        TObject fs -> combine acc (collectFields flip fs)
        _ -> acc) none parts
    TObject fs -> collectFields flip fs
    TFunction ns ps ret | not (A.any (\p -> p.name == name) ns) ->
      let pFlags = A.foldl (\acc p -> if acc.pos && acc.neg then both else combine acc (collect (not flip) p.ty)) none ps
      in if pFlags.pos && pFlags.neg then both else combine pFlags (collect flip ret)
    TMapped m | m.name /= name -> collect flip m.value
    TNamed _ "Pick" [owner, _] | not (Map.member "Pick" defs)
      , TNamed _ n [] <- owner.ty, n == name -> if flip then { pos: false, neg: true } else { pos: true, neg: false }
    TIndexed _ (TNamed _ n []) _ | n == name -> if flip then { pos: false, neg: true } else { pos: true, neg: false }
    _ -> none
  collectFields flip = A.foldl (\acc f -> if acc.pos && acc.neg then both else combine acc (collectField flip f)) none
  collectField flip f = case f.kind, f.ty of
    MethodKey, TFunction ns _ ret -> if A.any (\p -> p.name == name) ns then none else collect flip ret
    _, _ -> collect flip f.ty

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
        TNamed _ n _ | depth < 8, Just (AliasBody _ body _ _ _) <- Map.lookup n defs ->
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
      -- A wide intersection needs only the declarations with a
      -- matching name, including every overload. Private identifiers
      -- and computed keys still require their full identity check.
      clash xs ys =
        let index = if manyLookups ys (A.length xs) then Just (indexByName ys) else Nothing
            matches f g = (not f.optional || not g.optional) && sameField f g && conflicts f g
            overlaps f
              | not (isNamed f) = false
              | bySpelling f, not (privateField f), Just names <- index =
                  case Names.lookup f.name names of
                    Just fields -> any (matches f) fields
                    Nothing -> false
              | otherwise =
                  let spelled = bySpelling f
                  in A.any (\g -> (not spelled || f.name == g.name) && matches f g) ys
        in A.any overlaps xs
      pairs i j = case A.index groups i, A.index groups j of
        Just xs, Just ys -> if clash xs ys then true else pairs i (j + 1)
        Just _, Nothing | i + 2 < A.length groups -> pairs (i + 1) (i + 2)
        _, _ -> false
  in pairs 0 1

-- Eliminate impossible rows of a finite object product before member
-- lookup. Follow simple aliases only. Recursively expanding a
-- projected discriminant could revisit the product itself.
viableProduct :: Definitions -> Array Type -> Boolean
viableProduct defs row =
  let simple depth t@(TNamed _ name [])
        | depth < 8 = case Map.lookup name defs of
            Just (AliasBody [] body _ _ _) -> simple (depth + 1) body
            Nothing | [owner, key] <- split (Pattern ".") name
                    , Just (AliasBody [] (TUnion ts) _ _ _) <- Map.lookup owner defs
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
  let repeated = growingReceiver path src dst
      owner t = case t of
        TNamed _ _ as | repeated, Just a <- A.head as -> a.ty
        _ -> t
      hasArgThis = case _ of
        TNamed _ _ args | not (A.null args) -> A.any (usesReceiver <<< _.ty) args
        _ -> false
      resolveProtected t =
        let own = owner t
            sentinel = TNamed (-1) "#outer#this" []
            protect = replaceSingle "this" sentinel
            restore = replaceSingle "#outer#this" (TNamed (-1) "this" [])
            maskedT = case t of
              TNamed at name args -> TNamed at name (map (\a -> a { ty = protect a.ty }) args)
              _ -> t
        in restore (instantiateReceiver resolve defs (protect own) (resolve defs maskedT))
      target =
        if hasArgThis dst then resolveProtected dst
        else instantiateReceiver resolve defs (owner dst) (resolve defs dst)
      viaMethod = case target of
        TFunction _ _ _ | mode == Strict && projectedMethod resolve defs depth dst -> Method
        _ -> mode
      raw = resolve defs src
      resolveMember name = case projection of
        Project _ _ select _ -> select name
        _ -> resolve
      ordinary _ =
        let expanded =
              if hasArgThis src then resolveProtected src
              else instantiateReceiver resolve defs (owner src) raw
            covered = case src, target of
              TNamed _ _ _, TObject fields -> indexCoverage resolve defs src expanded fields
              TIntersection _, TObject fields -> indexCoverage resolve defs src expanded fields
              _, _ -> true
        in case target of
          -- The union relation needs the original interface as well as
          -- its members to enforce an explicit dictionary index.
          TUnion arms | depth < 64 && requiresIndex defs 0 src ->
            compareAs projection resolve defs depth path viaMethod src (TUnion arms)
          TUnion arms | depth < 64 ->
            directMember src arms || relate projection resolve defs depth path viaMethod expanded
              (TUnion (preferInstance resolve defs src arms))
          _ -> covered && relate projection resolve defs depth path viaMethod expanded target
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
      stringIndex f = case f.kind of
        IndexKey _ k -> indexAccepts (resolve defs k) TString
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
              IndexKey _ key | not (stringIndex f), check expected.keys key -> check f.ty expected.value
              _ -> false) fs
            _ -> ordinary unit
      -- A write through a finite generic key must satisfy every
      -- possible member of the concrete object, including both sides
      -- of an intersection. Never replace a generic owner by its bound.
      writeFits base key =
        let expand = resolve defs
            check = compareTypes projection resolve defs (depth + 1) path
            concrete (TObject _) = true
            concrete (TIntersection parts) = A.all (concrete <<< expand) parts
            concrete _ = false
            accepts k = case expand k of
              TUnion choices -> not (A.null choices) && A.all accepts choices
              literal@(TLiteral _ _) -> case project expand base literal of
                Just value -> check src value
                Nothing -> false
              _ -> false
        in concrete base && accepts (apparentWith resolve defs key)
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
        TNamed _ "Partial" [arg] | not (Map.member "Partial" defs) ->
          case resolve defs arg.ty of
            TNamed _ key [] | Just (Parameter _) <- Map.lookup key defs -> true
            TConditional _ _ _ _ _ -> true
            TIntersection parts -> A.any (case _ of
              TNamed _ key [] | Just (Parameter _) <- Map.lookup key defs -> true
              _ -> false) parts
            _ -> false
        _ -> case target of
          TMapped m -> mappedOptional m.optional false
          _ -> false
  in case raw, target of
    TObject [], _ | partial unit -> true
    TNonPrimitive, _ | partial unit -> true
    -- Test a homomorphic map at an arbitrary key of its source. Its
    -- declared bound proves that X[P] is one of X[keyof X] while keeping
    -- P distinct from any individual, possibly unrelated property name.
    source@(TNamed _ name []), TMapped m
      | Just (Parameter _) <- Map.lookup name defs
      , TKeyOf base <- m.keys, sameType source base
      , Mapped.filtersKeys m, m.optional /= "-?" ->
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
    _, _ | Just expected <- Mapped.genericIndex defs (resolve defs) target ->
      mappedTarget expected
    _, TObject fields | A.all index fields && A.any stringIndex fields
      , Just source <- Mapped.genericIndex defs (resolve defs) raw ->
        A.all (\f -> compareTypes projection resolve defs depth path
          (optional source.optional source.value) f.ty) fields
    _, TObject fields | A.all index fields && A.any stringIndex fields
      , Just value <- Mapped.indexTemplate defs (resolve defs) src ->
        A.all (\f -> compareTypes projection resolve defs depth path value f.ty) fields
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
      in A.all fitsIndex fields || ordinary unit
    _, _ | sequenceTarget, Just sequence <- Mapped.sequenceBound defs (resolve defs) src ->
      relate projection resolve defs depth path viaMethod sequence target
    _, _ | comparing projection, isSequence raw, Just sequence <- Mapped.sequenceBound defs (resolve defs) dst ->
      compareAs projection resolve defs (depth + 1) path mode raw (asArrayLike sequence)
    TMapped m, _ | Just ownerType <- Mapped.identitySource m ->
      compareTypes projection resolve defs (depth + 1) path ownerType dst || ordinary unit
    _, TIndexed _ base key@(TNamed _ name []) | Just (Parameter _) <- Map.lookup name defs ->
      ordinary unit || writeFits (resolve defs base) key
    -- A weak target must see whether the source has any other
    -- concrete members, even when the requested name is absent.
    TIntersection parts, TObject [f] | isNamed f && not f.optional
      , Just groups <- intersectionGroups (resolveMember f.name) defs parts
      , Just selected <- traverse (focusedFields (owner src) (Just f.name)) groups ->
        compareTypes projection resolve defs depth path (TObject (foldl mergeField [] (A.concat selected))) target ||
          contradictory resolve defs groups
    -- An inhabited intersection of plain object shapes cannot be a literal.
    -- A branded primitive fails collection and takes the ordinary path.
    TIntersection parts, TLiteral _ _
      | Just groups <- intersectionGroups resolve defs parts
      , Just _ <- traverse (focusedFields (owner src) Nothing) groups -> contradictory resolve defs groups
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
    TIntersection parts, _ -> ordinary unit || case intersectionGroups resolve defs parts of
      Just groups -> contradictory resolve defs groups
      Nothing -> case primitiveBound resolve defs parts of
        Just bound -> compareAs projection resolve defs depth path mode bound target
        _ -> false
    _, _ -> ordinary unit

compareTypes :: RelationMode -> Resolver -> Definitions -> Int -> RelationPath -> Type -> Type -> Boolean
compareTypes projection resolve defs depth path = compareAs projection resolve defs depth path Strict

-- A mapped type over an unresolved parameter has no concrete fields
-- yet. Preserve optionality before resolving the utilities to that
-- parameter. The outermost optionality modifier wins.
optionality :: Definitions -> Type -> Maybe { key :: String, mode :: Int }
optionality defs = view 0
  where
  view mode = case _ of
    TNamed _ key [] | Just (Parameter _) <- Map.lookup key defs -> Just { key, mode }
    TNamed _ name [arg] | not (Map.member name defs) -> case name of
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
      , Just (AliasBody [] _ _ _ _) <- Map.lookup x defs
      , Just (AliasBody [] _ _ _ _) <- Map.lookup y defs -> true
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
  let projection
        | flags >= 2048 = DirectCustom
        | flags >= 1024 = Comparable
        | otherwise = Direct
      rem1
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
  in compareAsCore projection resolve defs depth [] mode src dst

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

growingReceiverShape :: Type -> Type -> Boolean
growingReceiverShape (TNamed _ x as) (TNamed _ y bs)
  | x == y, Just a <- A.head as, Just b <- A.head bs
  , TNamed _ l _ <- a.ty, TNamed _ r _ <- b.ty = l == r
growingReceiverShape _ _ = false

trivialTrue :: Type -> Type -> Boolean
trivialTrue src dst = case src, dst of
  _, TInfer -> true
  _, TAny -> true
  _, TUnknown -> true
  TNever, _ -> true
  TLiteral _ base, _ | primitiveMatch base dst -> true
  _, _ | primitiveMatch src dst -> true
  TNamed i x as, TNamed j y bs
    | (i == -2) == (j == -2) && x == y && A.length as == A.length bs && allZip (\a b -> exactSame 0 a.ty b.ty) as bs -> true
  _, _ -> false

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

compareAs :: Comparison
compareAs projection resolve defs depth path mode src dst
  | depth <= 64 && sameTypeRef src dst && sameRefTrue src = true
  | depth <= 16 && trivialTrue src dst = true
  | depth <= 16 && (cacheableType src || cacheableType dst) =
      let modeBits = case mode of
            Strict -> 0
            Method -> 256
            Callback -> 512
            StrictParam -> 768
      in if A.null path then
           case projection of
             Project condDepth condPath _ (Just evalFn) | condDepth >= 0 && condDepth < 64 ->
               reuseScopedRelation defs (condDepth * 2048 + modeBits + depth) condPath src dst evalFn
             Project _ _ _ _ -> compareAsCore projection resolve defs depth path mode src dst
             _ ->
               let projBits = case projection of
                     DirectCustom -> 2048
                     Comparable -> 1024
                     _ -> 0
               in reuseRelation defs (projBits + modeBits + depth) src dst resolve evalEmptyPathRelation
         else if growingReceiverShape src dst || not (cacheableSub src dst) then
           compareAsCore projection resolve defs depth path mode src dst
         else
           case projection of
             Project condDepth condPath _ (Just evalFn) | condDepth >= 0 && condDepth < 64 ->
               reuseSubScopedRelation defs (condDepth * 2048 + modeBits + depth) condPath src dst evalFn
                 (\_ -> compareAsCore projection resolve defs depth path mode src dst)
             Project _ _ _ _ -> compareAsCore projection resolve defs depth path mode src dst
             _ ->
               let projBits = case projection of
                     DirectCustom -> 2048
                     Comparable -> 1024
                     _ -> 0
               in reuseSubRelation defs (projBits + modeBits + depth) src dst resolve
                    (\_ -> compareAsCore projection resolve defs depth path mode src dst)
  | otherwise = compareAsCore projection resolve defs depth path mode src dst

compareAsCore :: Comparison
compareAsCore projection resolve defs depth path mode src dst
  | depth >= 40 && not (markNearLimit true) = false
  | depth > 64 && not (withinBudget defs depth path) = false
  | depth >= 100 && structured src && structured dst = markAssumed true
  | depth > 100 = false
  | otherwise = case src, dst of
      _, TInfer -> true
      _, TAny -> true
      _, TUnknown -> true
      TNever, _ -> true
      -- Direct primitive matches need neither alias expansion nor the
      -- recursive structural relation. A literal consumes one depth step
      -- when compared via its base, as it does in the full relation.
      TLiteral _ base, _ | depth < 64 && primitiveMatch base dst -> true
      _, _ | primitiveMatch src dst -> true
      TNamed _ x [], TNamed _ y [] | sameTypeRef src dst || x == y || origin defs 0 x == origin defs 0 y -> true
      TNamed i x as, TNamed j y bs
        | sameTypeRef src dst || ((i == -2) == (j == -2) && x == y &&
            ((A.length as == A.length bs && allZip (\a b -> sameReference defs a.ty b.ty || exactSame 0 a.ty b.ty) as bs)
             || (A.length as /= A.length bs && case Map.lookup x defs of
                  Just (AliasBody ps _ _ _ _)
                    | A.length as <= A.length ps && A.length bs <= A.length ps
                    , A.length as >= minimumArity ps && A.length bs >= minimumArity ps ->
                      let a = instantiate ps (map _.ty as)
                          b = instantiate ps (map _.ty bs)
                      in A.all (\p -> case Map.lookup p.name a, Map.lookup p.name b of
                           Just l, Just r -> sameReference defs l r || exactSame 0 l r
                           _, _ -> false) ps
                  _ -> false))) -> true
      TNamed _ x _, TNamed _ y _
        | (x == "Partial" || x == "Readonly" || y == "Required" || y == "Readonly")
        , optionalityConflict defs src dst -> false
      -- A generic parameter always satisfies its declared bound. Match
      -- before expanding a union so its other arms need no comparison.
      TNamed _ x [], TNamed _ y [] | Just (Parameter (TNamed _ bound [])) <- Map.lookup x defs
        , origin defs 0 bound == origin defs 0 y -> true
      TNamed _ x [], TNamed _ y _
        | Just (Parameter bound@(TNamed _ base _)) <- Map.lookup x defs
        , base == y, sameType bound dst -> true
      -- A structural constraint can refer back to the same signatures.
      -- Compare its named declaration (unfolding forwarding aliases such as
      -- `ZodTypeAny = ZodType<any, any, any>`) before expanding the target so
      -- nominal variance and recursion tracking remain visible.
      TNamed _ x [], TNamed _ y _
        | Just (Parameter rawBound) <- Map.lookup x defs
        , bound@(TNamed _ base _) <- fromMaybe rawBound (unfoldForward defs [] rawBound)
        , Just (AliasBody _ _ _ _ _) <- Map.lookup base defs
        , Just (AliasBody _ _ _ _ _) <- Map.lookup y defs ->
          compareAs projection resolve defs (depth + 1) path mode bound dst
      TIndexed _ owner key, TNamed _ y _
        | Just rawBound <- readBound resolve defs owner key
        , bound@(TNamed _ base _) <- fromMaybe rawBound (unfoldForward defs [] rawBound)
        , Just (AliasBody _ _ _ _ _) <- Map.lookup base defs
        , Just (AliasBody _ _ _ _ _) <- Map.lookup y defs ->
          compareAs projection resolve defs (depth + 1) path mode bound dst
      -- Native collection methods are bivariant. Both mutable and
      -- readonly views preserve covariance in their stored types.
      TNamed _ x xs, TNamed _ y ys
        | Iterators.compatible x y
          && (Library.isLibrary src || not (Map.member x defs))
          && (Library.isLibrary dst || not (Map.member y defs)) ->
            let a = Iterators.channels x (map _.ty xs)
                b = Iterators.channels y (map _.ty ys)
                check = compareTypes projection resolve defs (depth + 1) path
            in check a.yielded b.yielded && check a.returned b.returned &&
               (check a.input b.input || check b.input a.input)
      TNamed _ x xs, TNamed _ y ys
        | Standard.collection x && (x == y || "Readonly" <> x == y)
          && (Library.isLibrary src || not (Map.member x defs))
          && (Library.isLibrary dst || not (Map.member y defs))
          && A.length xs == A.length ys ->
            allZip (\a b -> compareTypes projection resolve defs (depth + 1) path a.ty b.ty) xs ys
      -- Built-in Promise / PromiseLike are covariant in their single value argument.
      -- Check directly before alias/member expansion (avoiding 20k+ redundant expansions).
      TNamed _ x [a], TNamed _ y [b]
        | Async.recognized x && Async.recognized y
          && (x == y || y == "PromiseLike")
          && (Library.isLibrary src || not (Map.member x defs))
          && (Library.isLibrary dst || not (Map.member y defs)) ->
            compareTypes projection resolve defs (depth + 1) path a.ty b.ty
      -- These are already call signatures. Resolution at an empty
      -- substitution keeps them unchanged, and the target cannot be an
      -- indexed method reference. Generic instantiation and parameter
      -- variance still use the full relation.
      TFunction _ _ _, TFunction _ _ _ ->
        sameTypeRef src dst || sameSignature src dst || exactSame 0 src dst || relate projection resolve defs (depth + 1) path mode src dst
      TObject _, TObject _ | sameTypeRef src dst || exactSame 0 src dst -> true
      TUnion xs, TUnion ys | sameTypeRef src dst || sameArguments xs ys || exactSame 0 src dst -> true
      _, TIntersection _ | sameTypeRef src dst || sameConstituents 0 src dst -> true
      -- A constituent of an intersection already proves membership
      -- in the same type, including when a union contains that type.
      TIntersection parts, _ | A.any (\part -> retained part dst) parts -> true
      TIntersection parts, TIndexed _ owner key | narrowedRead defs parts owner key -> true
      -- Preserve the alias identities on either side while distributing a
      -- union. Expanding one first can hide a recursive comparison.
      TUnion ts, _ ->
        -- Splitting corresponding unions advances both sides of the
        -- relation once. The target arm accounts for that level below.
        let next = case dst of
              TUnion _ -> depth
              _ -> depth + 1
            matches t = compareAs projection resolve defs next path mode t dst
        in if comparing projection then A.any matches ts else A.all matches ts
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
                  TNamed _ name args | not (A.elem name seen), Just (AliasBody ps body _ _ _) <- Map.lookup name defs ->
                    matches (A.cons name seen) (substitute (instantiate ps (map _.ty args)) body)
                  _ -> false
        in matches [] src
      TKeyOf _, TUnion ts | A.all (\k -> A.any (primitiveMatch k) ts) [TString, TNumber, TSymbol] -> true
      _, TUnion ts | depth < 64 && directMember src ts -> true
      _, TUnion ts -> case resolve defs src of
        TUnion parts -> compareAs projection resolve defs (depth + 1) path mode (TUnion parts) dst
        -- Each arm of a deferred conditional may satisfy a different
        -- constituent. Compare both against the complete union first.
        -- A narrowed variable may also match a single arm directly.
        t@(TConditional _ _ test _ _) | not (hasInference test)
          , relate projection resolve defs (depth + 1) path mode t dst -> true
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
              matches arm = case t, arm of
                TObject _, TNull -> false
                TObject _, TUndefined -> false
                _, _ -> compareAs projection resolve defs (depth + 1) path mode source arm
          in A.any matches (preferInstance resolve defs source ts)
             || coversDiscriminants resolve defs src (compareAs projection resolve defs (depth + 1) path mode) t ts
             || boundFits projection resolve defs (depth + 1) path mode t dst
      -- A self-referential static signature can mention its own constructor.
      -- Compare identical queries before expanding their members recursively.
      TQuery _ x px, TQuery _ y py | x == y && px == py -> true
      TNamed _ x as, TNamed _ y bs ->
        let pair = Compared depth src dst
        in if sameType src dst || onPath pair path then true
           else
             let seen = A.cons pair path
                 check = compareTypes projection resolve defs (depth + 1) seen
                 objectAlias = case _ of
                   TObject _ -> true
                   TMapped _ -> true
                   TNamed _ "Pick" [_, _] -> not (Map.member "Pick" defs)
                   _ -> false
                 forwardingAlias = case _ of
                   TNamed _ _ _ -> true
                   _ -> false
                 dx = Map.lookup x defs
                 dy = if x == y then dx else Map.lookup y defs
                 mayUnfold = case _ of
                   Just (AliasBody _ (TNamed tAt _ tArgs) _ _ false) -> tAt /= -2 && not (A.null tArgs)
                   _ -> false
                 unfoldBoth _ =
                   let uSrc = if mayUnfold dx then unfoldForward defs [] src else Nothing
                       uDst = if mayUnfold dy then unfoldForward defs [] dst else Nothing
                   in case uSrc, uDst of
                     Just s', Just d' -> Just (compareAs projection resolve defs (depth + 1) path mode s' d')
                     Just s', Nothing -> Just (compareAs projection resolve defs (depth + 1) path mode s' dst)
                     Nothing, Just d' -> Just (compareAs projection resolve defs (depth + 1) path mode src d')
                     Nothing, Nothing -> Nothing
                 explicitVariance _ = case dx of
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
                 implicitVariance _ = case dx of
                   Just (AliasBody ps body _ _ iface) | (iface || objectAlias body) && A.any (\p -> p.modifier == "" && not (inferred p.constraint)) ps ->
                     let a = instantiate ps (map _.ty as)
                         b = instantiate ps (map _.ty bs)
                         respects p =
                           if p.modifier /= "" || inferred p.constraint then true
                           else case Map.lookup p.name a, Map.lookup p.name b of
                             Just l, Just r -> projectedParameter defs check p.name l r body
                             _, _ -> true
                     in A.all respects ps
                   _ -> true
                 selfMappedAlias _ = case dx of
                   Just (AliasBody _ body@(TMapped _) _ _ false) -> mayReferTo (_ == x) body
                   _ -> false
                 measuredShortcut _ =
                   if (A.null as && A.null bs) || selfMappedAlias unit then false
                   else if x == "Record" && isNothing dx && A.length as == 2 && A.length bs == 2 then
                     case A.index as 0, A.index as 1, A.index bs 0, A.index bs 1 of
                       Just ka, Just va, Just kb, Just vb -> check kb.ty ka.ty && check va.ty vb.ty
                       _, _, _, _ -> false
                   else case reuseMapKeyValue 2 defs x computeDeclaredVariances of
                     Just vs ->
                       let nVs = A.length vs
                           maybeCallback d t
                             | d >= 4 = true
                             | otherwise = case t of
                                 TFunction _ _ _ -> true
                                 TNamed _ n _ -> case Map.lookup n defs of
                                   Just (AliasBody _ body _ _ _) -> maybeCallback (d + 1) body
                                   _ -> false
                                 TUnion [one, TUndefined] -> maybeCallback (d + 1) one
                                 TUnion [TUndefined, one] -> maybeCallback (d + 1) one
                                 _ -> false
                           fitsPair v l r
                             | sameReference defs l r || sameType l r = true
                             | otherwise = case v of
                                 VUnmeas -> false
                                 VIndep -> true
                                 VBivar -> (comparing projection || not (maybeCallback 0 l && maybeCallback 0 r)) && (check l r || check r l)
                                 VCov -> check l r
                                 VContra -> check r l
                                 VInvar -> check l r && check r l
                       in if A.length as == nVs && A.length bs == nVs then
                            let unmeasOk i
                                  | i >= nVs = true
                                  | otherwise = case A.index vs i, A.index as i, A.index bs i of
                                      Just VUnmeas, Just la, Just lb ->
                                        (sameReference defs la.ty lb.ty || sameType la.ty lb.ty) && unmeasOk (i + 1)
                                      Just _, Just _, Just _ -> unmeasOk (i + 1)
                                      _, _, _ -> false
                                loopIdx i
                                  | i >= nVs = true
                                  | otherwise = case A.index vs i, A.index as i, A.index bs i of
                                      Just VUnmeas, _, _ -> loopIdx (i + 1)
                                      Just v, Just la, Just lb -> fitsPair v la.ty lb.ty && loopIdx (i + 1)
                                      _, _, _ -> false
                            in unmeasOk 0 && loopIdx 0
                          else case dx of
                            Just (AliasBody ps _ _ _ _) | A.length ps == nVs ->
                              let a = instantiate ps (map _.ty as)
                                  b = instantiate ps (map _.ty bs)
                                  unmeasOk = A.all identity (A.zipWith (\p v -> case v, Map.lookup p.name a, Map.lookup p.name b of
                                    VUnmeas, Just l, Just r -> sameReference defs l r || sameType l r
                                    VUnmeas, _, _ -> false
                                    _, _, _ -> true) ps vs)
                                  fits p v = case v, Map.lookup p.name a, Map.lookup p.name b of
                                    VIndep, _, _ -> true
                                    VUnmeas, _, _ -> true
                                    _, Just l, Just r -> fitsPair v l r
                                    _, _, _ -> false
                              in unmeasOk && A.all identity (A.zipWith fits ps vs)
                            _ -> false
                     Nothing -> false
                 isCondEntry = case _ of
                   Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) -> true
                   _ -> false
                 stepResolved _
                   | x /= y && isCondEntry dx && not (isCondEntry dy) =
                       let s' = resolve defs src
                       in if sameType s' src then resolved projection resolve defs (depth + 1) seen mode src dst
                          else compareAs projection resolve defs (depth + 1) seen mode s' dst
                   | x /= y && isCondEntry dy && not (isCondEntry dx) =
                       let d' = resolve defs dst
                       in if sameType d' dst then resolved projection resolve defs (depth + 1) seen mode src dst
                          else compareAs projection resolve defs (depth + 1) seen mode src d'
                   | otherwise = resolved projection resolve defs (depth + 1) seen mode src dst
             in if x /= y then
                  case unfoldBoth unit of
                    Just ok -> ok
                    Nothing ->
                      (not (A.null as || A.null bs) && markAssumed (A.any (renamedPair defs src dst) path))
                      || expanding defs path src dst
                      || stepResolved unit
                else
                  (not (A.null as || A.null bs) && markAssumed (A.any (renamedPair defs src dst) path))
                  || (explicitVariance unit && (expanding defs path src dst || (implicitVariance unit && (measuredShortcut unit || case unfoldBoth unit of
                        Just ok -> ok
                        Nothing -> stepResolved unit))))
      -- Intersecting inherited fields can produce several instantiations
      -- of the same interface. Keep a witness for the next comparison
      -- before resolving the intersection into a single anonymous object.
      TIntersection parts, TNamed _ _ args
        | not (A.null args), Just left <- A.find applied parts ->
          expanding defs path left dst ||
            resolved projection resolve defs (depth + 1) (A.cons (Projected left dst) path) mode src dst
      TNamed _ x args, _ | not (A.null args) && (not (structured dst) || (case Map.lookup x defs of
          Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) -> true
          Just (AliasBody _ (TIndexed _ _ _) _ _ _) -> true
          _ -> false)) ->
        let pair = Compared depth src dst
            seen = A.cons pair path
        in onPath pair path || markAssumed (A.any (renamedPair defs src dst) path) ||
           expanding defs path src dst ||
           resolved projection resolve defs (depth + 1) seen mode src dst
      -- Distribute a deferred conditional over its branches before expanding a
      -- nominal target class/interface so each branch preserves variance and
      -- coinductive path shortcuts against the target declaration.
      TConditional _ _ _ _ _, TNamed _ y _
        | not (y == "Partial" && not (Map.member "Partial" defs))
        , (case Map.lookup y defs of
            Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) -> false
            Just (AliasBody _ (TUnion _) _ _ _) -> false
            Just (AliasBody _ TAny _ _ _) -> false
            Just (AliasBody _ TUnknown _ _ _) -> false
            _ -> true) ->
          case resolve defs src of
            s'@(TConditional _ _ _ _ _) ->
              let target = fromMaybe dst (unfoldForward defs [] dst)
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
        concrete t = case t of
          TUnion ts -> A.all (literal <<< resolve defs) ts
          TBoolean -> true
          _ -> literal t
    in case A.uncons types of
      Just { head, tail } | A.any concrete types && A.any (not <<< sameType head) tail ->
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
  let parameter (TNamed _ name []) | Just (Parameter _) <- Map.lookup name defs = true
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
  parameter (TNamed _ name []) | Just (Parameter _) <- Map.lookup name defs = true
  parameter _ = false
  alternatives depth t
    | depth >= 64 = Nothing
    | otherwise = case resolve defs t of
        TNamed _ name [] | Just (Parameter bound) <- Map.lookup name defs -> alternatives (depth + 1) bound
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
boundFits projection resolve defs depth path mode (TNamed _ name []) dst = case Map.lookup name defs of
  Just (Parameter bound) | not (inferred bound) -> compareAs projection resolve defs depth path mode bound dst
  _ -> false
boundFits projection resolve defs depth path mode (TIntersection parts) dst = case primitiveBound resolve defs parts of
  Just bound -> compareAs projection resolve defs depth path mode bound dst
  -- A constituent may satisfy the entire union without being confined
  -- to one arm. Retain its complete constraint for this comparison.
  _ -> not (comparing projection) && A.any (\part -> compareAs projection resolve defs depth path mode part dst) parts
boundFits projection resolve defs depth path mode (TIndexed _ owner key) dst
  | Just ty <- readBound resolve defs owner key = compareAs projection resolve defs depth path mode ty dst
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
        TNamed _ name [] | Just (Parameter bound) <- Map.lookup name defs -> resolve defs bound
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
disjointWeak :: Type -> Array Field -> Boolean
disjointWeak source fields = if A.null fields || not (A.all optionalProperty fields) then false else
  let common actual = A.any (\f -> A.any (sameField f) fields) actual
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
  where
  -- Mapped types can make an index signature optional. The dictionary
  -- still accepts arbitrary matching keys, even with no named fields.
  optionalProperty f = f.optional && case f.kind of
    IndexKey _ _ -> false
    _ -> not (isCall f || isConstruct f)

-- Namespaces and modules qualify the lookup key but are not part of
-- the declared enum name. Regular enums compare directionally. Every
-- source member must be present in the target with a compatible value.
compatibleEnum :: Definitions -> String -> String -> Boolean
compatibleEnum defs a b
  | a == b = true
  | enumIdentifier a /= enumIdentifier b = false
  | otherwise = case Map.lookup a defs, Map.lookup b defs of
      Just (AliasBody _ (TUnion xs) _ _ _), Just (AliasBody _ (TUnion ys) _ _ _) ->
        let matches (TEnumMember _ key x tx) (TEnumMember _ other y ty) =
              key == other && not (x.constant || y.constant) && primitiveMatch tx ty &&
                case x.literal, y.literal of
                  Just l, Just r -> unquote l == unquote r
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
    | A.length ts > 1, Just (AliasBody [] (TUnion members) _ _ _) <- Map.lookup name defs
    , A.length members == A.length ts, A.all identity (A.zipWith same ts members) -> Just name
  _ -> Nothing
  where
  same (TEnumMember x key _ _) (TEnumMember y other _ _) = x == y && key == other
  same _ _ = false

apparentWith :: Resolver -> Definitions -> Type -> Type
apparentWith resolve defs = go []
  where
  go path t
    | A.length path >= 16 = t
    | otherwise = case resolve defs t of
        ref@(TNamed _ name _) -> case Map.lookup name defs of
          Just (Parameter bound) | not (inferred bound) && not (A.elem name path) -> go (A.cons name path) bound
          _ -> ref
        idx@(TIndexed _ o k) -> case readBound resolve defs o k of
          Just bound | not (sameType bound idx) -> go (A.cons "#idx" path) bound
          _ -> idx
        ty -> ty

-- A read through a constrained parameter has the corresponding property
-- as an upper bound. Keep the symbolic access itself for inference and
-- for writes, where the actual specialization may require a narrower type.
readBound :: Resolver -> Definitions -> Type -> Type -> Maybe Type
readBound resolve defs owner key =
  let base = apparentWith resolve defs owner
      rawKey = apparentWith resolve defs key
      validMappedKeys own m = case resolve defs m.keys of
        TKeyOf _ -> true
        TNamed _ kn [] | Just (Parameter kb) <- Map.lookup kn defs ->
          not (sameType (TNamed (-1) kn []) own) && validKey (resolve defs kb)
        other -> validKey other
      peelMappedKey d k
        | d >= 6 = k
        | otherwise = case k of
            TKeyOf inner -> case apparentWith resolve defs inner of
              TMapped m | Mapped.filtersKeys m && validMappedKeys inner m -> peelMappedKey (d + 1) (resolve defs m.keys)
              _ -> k
            other -> other
      matchesOwner k = case k of
        TKeyOf inner -> sameType inner owner || case peelMappedKey 0 k of
          TKeyOf peeled -> sameType peeled owner
          _ -> false
        _ -> false
      keyOfOwner = case rawKey of
        TKeyOf _ | matchesOwner rawKey -> Just owner
        TIntersection parts | A.any matchesOwner parts -> Just owner
        _ -> Nothing
      index = case rawKey of
        TKeyOf _ -> peelMappedKey 0 rawKey
        TIntersection parts -> case A.find matchesOwner parts of
          Just t -> peelMappedKey 0 t
          Nothing -> rawKey
        other -> other
      indexedFallback = case keyOfOwner of
        Just _ ->
          case base of
            TMapped m | inferred m.rename && validMappedKeys owner m ->
              Just (optional (mappedOptional m.optional false) (substitute (Map.singleton m.name key) m.value))
            _ -> case Mapped.indexValues defs (resolve defs) owner of
              TUnknown -> case base of
                TObject fs -> map _.ty (indexField (resolve defs) TString fs)
                _ -> Nothing
              values -> Just values
        Nothing -> Nothing
  in if sameType index TNever then Just TNever
     else case base of
       TNamed _ _ _ -> indexedFallback
       _ | sameType base owner && sameType index key -> indexedFallback
       _ -> case project (resolve defs) base index of
         Just t -> Just t
         Nothing -> indexedFallback

-- A writable projection needs a declared property on the constraint.
-- A string index signature alone cannot guarantee a particular key in T.
-- A union of possible keys requires a value acceptable at every position.
writeBound :: Resolver -> Definitions -> Type -> Type -> Maybe Type
writeBound resolve defs owner key = case owner of
  TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs ->
    let -- A numeric signature also covers fixed array and tuple indices.
        visible f = case f.kind of
          IndexKey _ t -> sameType (resolve defs t) TNumber
          _ -> true
        base = case apparentWith resolve defs owner of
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
    TNamed _ n [] | binder == "", Just (Parameter _) <- Map.lookup n defs -> true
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

relate :: Comparison
relate projection resolve defs depth path mode src dst =
  let check a b = compareTypes projection resolve defs depth path a b
      signature a b = compareAs projection resolve defs depth path mode a b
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
      properties names actual targets i prior = case A.index targets i of
        Nothing -> true
        Just expected -> case expected.kind of
          ClassProperty _ "private-id" { isStatic: true } ->
            properties names actual targets (i + 1) prior
          IndexKey _ key ->
            let matches = sourceIndexMatches (resolve defs) (resolve defs key) actual
                compatible f = case f.kind of
                  IndexKey _ base | matches base -> check f.ty expected.ty
                  _ | isNamed f && indexAccepts (resolve defs key) (TLiteral (show f.name) TString) ->
                    let propTy = case resolve defs key of
                          TString -> f.ty
                          _ -> optional f.optional f.ty
                    in check propTy expected.ty
                  _ -> true
            in A.all compatible actual && properties names actual targets (i + 1) prior
          _ ->
            let expectedPlainPublic = isPlainPublicKind expected.kind
                visibilitySlow f = case expected.kind, f.kind of
                  ClassProperty owner "private-id" _, ClassProperty other "private-id" _ -> owner == other
                  ClassProperty owner "private" _, ClassProperty other "private" _ -> owner == other
                  ClassProperty owner "protected" _, ClassProperty other access _ | access /= "private" -> owner == other
                  _, _ ->
                    if isConstruct expected && isConstruct f then
                      -- Constructor access is ordered by who may invoke the
                      -- target. A public constructor may stand in for either
                      -- restricted kind, while only a private target accepts all.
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
                visibility f = (expectedPlainPublic && isPlainPublicKind f.kind) || visibilitySlow f
                targetMode = methodTarget expected.kind
                overloaded
                  | isCall expected = several isCall actual || several isCall targets
                  | isConstruct expected = several isConstruct actual || several isConstruct targets
                  | otherwise = false
                bivarInstantiatedMethod source target =
                  if targetMode /= Method || overloaded then false
                  else case A.head path, source, target of
                    Just (Compared _ (TNamed _ x as) (TNamed _ y bs)), TFunction [] ps1 r1, TFunction [] ps2 r2
                      | not (A.null as) || not (A.null bs) ->
                        let uninstantiatedParam name = case Map.lookup name defs of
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
                        in (uninstantiatedParam x || uninstantiatedParam y)
                           && A.length ps1 <= A.length ps2
                           && A.all identity (A.zipWith fitsParam ps1 ps2)
                           && fitsRet
                    _, _, _ -> false
                accept sameDecl source target =
                  -- Reopened methods can repeat the same instantiation
                  -- under different names. Share only proven comparisons
                  -- with identical binders, constraints and signature mode.
                  let reusable = not overloaded && case source, target of
                        TNamed _ _ _, TNamed _ _ _ -> true
                        TFunction ns _ _, TFunction ms _ _ -> not (A.null ns && A.null ms)
                        _, _ -> false
                      seenPrior 0 _ = false
                      seenPrior _ Nil = false
                      seenPrior rem (Cons p rest) = proved targetMode source target p || seenPrior (rem - 1) rest
                      matched =
                        if overloaded then
                          compareAs projection resolve defs depth path targetMode (eraseSignature source) (eraseSignature target)
                        else
                          compareAs projection resolve defs depth path targetMode source target
                            || bivarInstantiatedMethod source target
                            || (sameDecl unit && compareAs projection resolve defs depth path targetMode (eraseSignature source) (eraseSignature target))
                  in if reusable && seenPrior 16 prior then Just prior
                     else if not matched then Nothing
                     else if reusable then Just (Cons (Passed targetMode source target) prior)
                     else Just prior
                derivesFrom d cur targetOrig
                  | d >= 8 = false
                  | cur == targetOrig || origin defs 0 cur == targetOrig = true
                  | otherwise = case Map.lookup ("@base#" <> cur) defs of
                      Just (AliasBody _ (TNamed _ bn _) _ _ _) | bn /= cur ->
                        derivesFrom (d + 1) bn targetOrig
                      _ -> case Map.lookup cur defs of
                        Just (AliasBody _ (TIntersection parts) _ _ _) ->
                          A.any (\part -> case part of
                            TNamed _ bn _ | bn /= cur -> derivesFrom (d + 1) bn targetOrig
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
                      TNamed _ u args | not (Map.member u defs)
                        , A.elem u ["Pick", "Omit", "Partial", "Readonly", "Required"]
                        , Just a0 <- A.head args -> peelTarget (d + 1) a0.ty
                      _ -> t
                inheritedFromBase _ = case A.head path of
                  Just (Compared _ (TNamed _ x _) rawY) -> case peelTarget 0 rawY of
                    TNamed _ y _ -> derivesFrom 0 x (origin defs 0 y)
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
                    if not overloaded && sameTypeRef f.ty expected.ty
                       && (f.optional == expected.optional || expected.optional)
                       && sameRefTrue f.ty
                    then Just prior
                    else accept (\_ -> sameClassDecl f) (optional f.optional f.ty) (optional expected.optional expected.ty)
                  else Nothing
                -- Try the corresponding overload first. On a miss, keep the
                -- original declaration order and check the key before doing
                -- any work with the candidate's type or the relation path.
                spelled = bySpelling expected
                indexedEligible = spelled && not (privateField expected) && expected.name /= "prototype"
                inheritedObject _ =
                  if isNamed expected && isPublic expected && not (privateField expected) then
                    case Library.member (Library.reference "Object") expected.name of
                      Just member -> accept (\_ -> false) member (optional expected.optional expected.ty)
                      Nothing -> Nothing
                  else Nothing
                remaining j
                  | j == i = remaining (j + 1)
                  | otherwise = case A.index actual j of
                      Nothing ->
                        let prototype = if expected.name == "prototype" then fieldNamed expected.name actual else Nothing
                        in case prototype of
                          Just field -> if sameField expected field then compatible field else Nothing
                          Nothing -> if expected.optional && not (A.any (sameField expected) actual) then Just prior
                                     else if not (A.any (sameField expected) actual) then inheritedObject unit
                                     else Nothing
                      Just f ->
                        if (spelled && expected.name /= f.name) || not (sameField expected f) then remaining (j + 1)
                        else case compatible f of
                          Nothing -> remaining (j + 1)
                          next -> next
                -- For ordinary keys the index contains exactly the same
                -- candidates as sameField, including all method overloads.
                overloads Nil = Nothing
                overloads (Cons f rest) = case compatible f of
                  Nothing -> overloads rest
                  next -> next
            in case A.index actual i of
              Just f | (not spelled || f.name == expected.name) && sameField expected f -> case compatible f of
                Just next -> properties names actual targets (i + 1) next
                Nothing ->
                  -- `actual[i]` already failed; skip re-checking it and avoid
                  -- building the field index just to discover there is no second overload.
                  if indexedEligible then
                    case names of
                      Just table -> case Names.lookup expected.name table of
                        Nothing -> false
                        Just (Cons _ Nil) -> false
                        Just _ -> case remaining 0 of
                          Nothing -> false
                          Just next -> properties names actual targets (i + 1) next
                      Nothing -> case remaining 0 of
                        Nothing -> false
                        Just next -> properties names actual targets (i + 1) next
                  else case remaining 0 of
                    Nothing -> false
                    Just next -> properties names actual targets (i + 1) next
              _ | indexedEligible ->
                  let names' = case names of
                        Just _ -> names
                        Nothing | A.length actual >= 8 -> Just (reuseTypeValue src buildFieldIndex)
                        Nothing -> Nothing
                  in case names' of
                    Just table -> case Names.lookup expected.name table of
                      Nothing ->
                        if expected.optional then properties names' actual targets (i + 1) prior
                        else case inheritedObject unit of
                          Just next -> properties names' actual targets (i + 1) next
                          Nothing -> false
                      Just fs -> case overloads fs of
                        Nothing -> false
                        Just next -> properties names' actual targets (i + 1) next
                    Nothing -> case remaining 0 of
                      Nothing -> false
                      Just next -> properties names actual targets (i + 1) next
              _ -> case remaining 0 of
                Nothing -> false
                Just next -> properties names actual targets (i + 1) next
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
    TConditional _ _ _ _ _, TConditional _ _ _ _ _ | sameType src dst -> true
    TConditional b1 p1 t1 y1 n1, TConditional b2 p2 t2 y2 n2
      | (let isDist b p = b /= "" && case p of
               TNamed _ n [] -> case Map.lookup n defs of
                 Just (Parameter _) -> true
                 _ -> false
               _ -> false
             s1 = if b1 == "" then Map.empty else Map.singleton b1 p1
             s2 = if b2 == "" then Map.empty else Map.singleton b2 p2
             compatibleProbe =
               check p1 p2 || case p1 of
                 TIndexed _ _ _ -> check p2 (apparentWith resolve defs p1)
                 TObject _ -> check p2 p1
                 _ -> false
         in not (isDist b1 p1) && not (isDist b2 p2)
              && sameType (substitute s1 t1) (substitute s2 t2)
              && sameType (substitute s1 y1) (substitute s2 y2)
              && sameType (substitute s1 n1) (substitute s2 n2)
              && compatibleProbe) -> true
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
          containsIndexed needle = go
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
          replaceType needle replacement = go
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
          narrowedPos _ = case unwrapped.p of
            TNamed _ name [] | Just (Parameter prior) <- Map.lookup name defs
              , not (sameType unwrapped.p unwrapped.b), not (mayReferTo (_ == name) unwrapped.b)
              , mayReferTo (_ == name) positive ->
                let narrowed = if inferred prior then unwrapped.b else TIntersection [prior, unwrapped.b]
                in { defs: Map.insert name (Parameter narrowed) defs, ty: positive }
            TIndexed _ _ _ | not (sameType unwrapped.p unwrapped.b)
              , containsIndexed unwrapped.p positive ->
                let fresh = "#narrow" <> show depth
                    prior = apparentWith resolve defs unwrapped.p
                    narrowed = if isAny prior || sameType prior TUnknown || inferred prior then unwrapped.b
                               else TIntersection [prior, unwrapped.b]
                in { defs: Map.insert fresh (Parameter narrowed) defs
                   , ty: replaceType unwrapped.p (TNamed (-1) fresh []) positive }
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
      in if retainedValue && (sameType negative TNever || check negative dst) then true
         else
           let bi = boundInfo unit
               posOk = retainedValue
                 || (bi.hasBound && disjoint 0 bi.bound test)
                 || (let np = narrowedPos unit
                     in compareTypes projection resolve np.defs (depth + 1) path np.ty dst)
               negOk _ = sameType negative TNever
                 || (bi.hasBound && compareTypes projection resolve defs (depth + 1) path bi.bound test)
                 || check negative dst
           in (posOk && negOk unit) || distConstraint bi
    TConditional binder probe test yes no, _ ->
      let scope = if binder == "" then Map.empty else Map.singleton binder probe
          bound = apparentWith resolve defs probe
          hasBound = not (sameType probe bound) && not (isAny bound) && not (sameType bound TUnknown) && not (inferred bound)
          inferredBounds = case bound, test of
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
            _, _ -> Map.empty
          paramBound p =
            if not (inferred p.constraint) then p.constraint
            else fromMaybe (fromMaybe TUnknown (impliedInferenceConstraint defs test p.name)) (Map.lookup p.name inferredBounds)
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
          distConstraint _ =
            if binder == "" || not hasBound || not (isClosedUnit 0 bound) then false
            else
              let instantiated = resolve defs (TConditional binder bound test yes no)
              in not (isAny instantiated)
                   && not (sameType instantiated TNever)
                   && not (sameType instantiated src)
                   && check instantiated dst
      in (compareTypes projection resolve defs' (depth + 1) path positive dst && check negative dst) || distConstraint unit
    _, TConditional binder probe _ yes no | comparing projection ->
      let scope = if binder == "" then Map.empty else Map.singleton binder probe
      in check src (substitute scope yes) || check src (substitute scope no)
    _, TConditional _ _ _ _ _
      | not (isAny src), Just targets <- conditionalTargets defs dst
      , A.all (check src) targets -> true
    TUnion xs, TUnion ys | Just a <- wholeEnum defs xs, Just b <- wholeEnum defs ys ->
      compatibleEnum defs a b
    _, TUnion ts | not (comparing projection), A.length ts > 16, Just included <- literalSubset resolve defs src ts -> included
    TUnion ts, _ | comparing projection -> A.any (\t -> signature t dst) ts
    TUnion ts, _ -> A.all (\t -> signature t dst) ts
    TKeyOf _, TUnion ts | A.all (\k -> A.any (primitiveMatch k) ts) [TString, TNumber, TSymbol] -> true
    _, TUnion ts -> depth < 64 && directMember src ts || A.any (signature src) ts || coversDiscriminants resolve defs src signature src ts || boundFits projection resolve defs depth path mode src dst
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
      , A.all (\g -> isCall g || isNamed g && not (isNothing (Library.member (Library.reference "Function") g.name))) gs
      , Just signatures <- overloadList resolve defs ts ->
        let matchField g
              | isCall g = check (TIntersection signatures) g.ty
              | Just member <- Library.member (Library.reference "Function") g.name = check member (optional g.optional g.ty)
              | otherwise = g.optional
        in A.all matchField gs
    TFunction _ _ _, TIntersection ts | mode == Method, Just signatures <- overloadList resolve defs ts ->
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
            TFunction _ _ _ -> true
            TNonPrimitive -> true
            TArray _ -> true
            TReadonlyArray _ -> true
            TTuple _ _ -> true
            TTemplate _ _ -> true
            other -> primitiveResult other
          srcShape = case src of
            TIntersection ss -> intersectFor resolve defs Nothing ss
            _ -> src
          partFields part = case resolve defs part of
            TObject fields -> Just fields
            TIntersection sub -> case intersectFor resolve defs Nothing sub of
              TObject fields -> Just fields
              _ -> Nothing
            _ -> Nothing
          hasCommon part = case resolve defs part of
            TObject fields -> not (A.null fields) && not (disjointWeak srcShape fields)
            TUnion arms -> A.any hasCommon arms
            _ -> false
          parts i skipped = case A.index ts i of
            Nothing -> not skipped || case intersectFor resolve defs Nothing ts of
              TObject fields -> not (disjointWeak srcShape fields)
              _ -> A.any concrete ts || A.any hasCommon ts
            Just part | signature src part -> parts (i + 1) skipped
            Just part | Just fields <- partFields part, disjointWeak srcShape fields -> parts (i + 1) true
            Just _ -> false
      in parts 0 false
    TIntersection ts, _ ->
      let wanted = case dst of
            TObject [f] | isNamed f && not f.optional -> Just f.name
            _ -> Nothing
      in case intersectFor resolve defs wanted ts of
        TObject fields -> check (TObject fields) dst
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
          in not concreteConflict && A.any (\t -> signature t dst) ts
    _, TNever -> false
    TInfer, _ -> true
    TAny, _ -> true
    TUnknown, _ | comparing projection -> true
    -- Simple primitive relationships also apply in reverse within
    -- the comparison of two object properties.
    _, TLiteral _ base | comparing projection && primitiveMatch src base -> true
    _, TEnumMember _ _ _ base | comparing projection && primitiveMatch src base -> true
    TVoid, TUndefined | comparing projection -> true
    TSymbol, TUnique _ _ | comparing projection -> true
    TNull, TNull -> true
    TUndefined, TUndefined -> true
    TUndefined, TVoid -> true
    TVoid, TVoid -> true
    -- Numeric enum members accept matching numeric literals and widened
    -- numbers. Raw strings never create nominal enum values.
    TEnumMember a key x fx, TEnumMember b other y fy ->
      let same = case x.literal, y.literal of
            Just l, Just r -> unquote l == unquote r
            Nothing, Nothing -> key == other
            _, _ -> false
      in same && check fx fy && compatibleEnum defs a b
    TEnumMember _ _ { literal: Just x } fx, TLiteral y fy -> unquote x == unquote y && check fx fy
    TEnumMember _ _ _ base, TObject ys | comparing projection -> boxed base ys
    TEnumMember _ _ _ base, _ -> check base dst
    TLiteral x fx, TEnumMember _ _ { literal: Just y } fy | comparing projection ->
      unquote x == unquote y && check fx fy
    TLiteral x TNumber, TEnumMember _ _ y TNumber -> case y.literal of
      Nothing -> true
      Just lit -> sameType (TLiteral x TNumber) (TLiteral lit TNumber)
    TNumber, TEnumMember _ _ _ TNumber -> true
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
    TNamed (-3) _ _, TString -> true
    TLiteral raw TString, TNamed (-3) name [t] -> Template.mappedLiteral name t.ty (unquote raw)
    TNamed (-3) x [a], TNamed (-3) y [b] -> x == y && check a.ty b.ty
    TLiteral raw TString, TTemplate h ps -> Template.matches h ps (unquote raw)
    TTemplate _ _, TString -> true
    TTemplate _ _, TNamed pos "String" [] | pos == -2 -> true
    TTemplate h ps, TTemplate k qs -> Template.included check h ps k qs
    TLiteral _ TNumber, TLiteral _ TNumber -> sameType src dst
    TLiteral x fx, TLiteral y fy -> unquote x == unquote y && check fx fy
    TLiteral _ base, TObject ys | comparing projection -> boxed base ys
    -- Every key guaranteed by the constraint also exists on a
    -- specialization. Check literals before widening them to primitives.
    TKeyOf x, TKeyOf y -> render x == render y || case resolve defs x of
      TMapped m | Mapped.filtersKeys m, not (isAny m.keys), not (sameType m.keys TUnknown) -> check m.keys dst
      _ -> false
    TKeyOf x, _ | TMapped m <- resolve defs x, Mapped.filtersKeys m
      , not (isAny m.keys), not (sameType m.keys TUnknown), check m.keys dst -> true
    _, TKeyOf owner@(TNamed _ name []) | validKey src, Just (Parameter _) <- Map.lookup name defs
      , bound <- apparentWith resolve defs owner, not (sameType owner bound) ->
        check src (keyType (resolve defs) bound)
    -- Test the write constraint before widening a literal source.
    TIndexed _ x i, TIndexed _ y j | check i j && (sameType x y || check x y) -> true
    _, TIndexed _ owner key | Just ty <- writeBound resolve defs owner key -> check src ty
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
    TNonPrimitive, TObject ys -> A.all _.optional ys
    TObject _, TNonPrimitive -> true
    TTuple _ _, TNonPrimitive -> true
    TReadonlyArray _, TNonPrimitive -> true
    TArray _, TNonPrimitive -> true
    TFunction _ _ _, TNonPrimitive -> true
    TMapped _, TNonPrimitive -> true
    -- Concrete key sets have already been resolved. A deferred keyof
    -- may be instantiated with any property key.
    TKeyOf _, _ | comparing projection -> check (TUnion [TString, TNumber, TSymbol]) dst
    TIndexed _ owner key, _ | Just ty <- readBound resolve defs owner key -> check ty dst
    TNamed _ x [a], TNamed _ y [b] | Async.recognized x && Async.recognized y ->
      (x == y || y == "PromiseLike") && check a.ty b.ty
    TNamed _ x [_], TNonPrimitive | Async.recognized x -> true
    TNamed _ x [_], TObject ys | Async.recognized x -> boxed src ys
    TNamed _ x _, TNamed _ y _ | x == y -> true
    -- Independent type parameters are unrelated, even when both
    -- are unconstrained. Only a declared bound can connect them.
    TNamed _ name _, TNamed _ target _ | comparing projection
      , Just (Parameter bound) <- Map.lookup name defs, Just (Parameter _) <- Map.lookup target defs ->
        let parameter (TNamed _ key _) | Just (Parameter _) <- Map.lookup key defs = true
            parameter _ = false
        in case resolve defs bound of
          TUnion parts -> A.any (\part -> parameter part && check part dst) parts
          other -> parameter other && check other dst
    TNamed _ name _, _ -> case Map.lookup name defs of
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
                      case Names.lookup expected.name table of
                        Nothing ->
                          if isPublic expected && not (isNothing (Library.member (Library.reference "Object") expected.name))
                          then hasRequiredNamed table (j - 1)
                          else false
                        Just fs ->
                          if not (comparing projection) && not (anyRequired fs) then false
                          else hasRequiredNamed table (j - 1)
                _ -> hasRequiredNamed table (j - 1)
      in if not (comparing projection) && disjointWeak src ys then false
         else if A.length xs >= 8 && A.length ys >= 4 then
           let table = reuseTypeValue src buildFieldIndex
           in hasRequiredNamed table (A.length ys - 1) && properties (Just table) xs ys 0 Nil
         else properties Nothing xs ys 0 Nil
    TFunction _ _ _, TObject ys | comparing projection -> boxed src ys
    TFunction _ _ _, TObject ys ->
      let erase = if several isCall ys then eraseSignature else identity
      in not (disjointWeak src ys) && A.all (\f -> if isCall f then check (erase src) (erase f.ty) else f.optional) ys
    TObject xs, TFunction _ _ _ -> case map _.ty (A.filter isCall xs) of
      [] -> false
      [one] -> check one dst
      many -> check (TIntersection many) dst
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
          returns = substitute rigid expected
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
          evidence = inferSignature names (receiverPair.p <> runtimeParameters ps) result (receiverPair.q <> positional resolve scoped (runtimeParameters args)) returns
          -- Distinct return declarations need not use their parameters
          -- in the same order, or at all. Match shared members once,
          -- preserving the evidence already supplied by arguments.
          shape local ty = case resolve local ty of
            TIntersection parts -> intersectWith resolve local parts
            other -> other
          table = case result, returns of
            TNamed _ x xs, TNamed _ y _
              | x /= y && not (A.null xs) && Map.size evidence < A.length names ->
                let left = shape (parameters defs names) result
                    right = shape scoped returns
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
            compareAs projection resolve scoped depth path mode (substitute sub (TFunction [] ps result)) (TFunction [] args returns)
      in enoughArguments &&
         if A.all (allowed table) names then runWith table
         else
           let paramEvidence = inferSignature names (receiverPair.p <> runtimeParameters ps) TInfer (receiverPair.q <> positional resolve scoped (runtimeParameters args)) TInfer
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
              else false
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
                TNamed _ n _ | Just (AliasBody _ body _ _ _) <- Map.lookup n defs -> callback (d + 1) body
                TUnion [one, TUndefined] -> callback (d + 1) one
                TUnion [TUndefined, one] -> callback (d + 1) one
                _ -> false
          parameter q p
            | mode == Strict || mode == StrictParam = compareAs projection resolve defs depth path StrictParam q p
            | mode /= Method = check q p
            | callback depth q && callback depth p = compareAs projection resolve defs depth path Callback q p
            | otherwise = check p q || check q p
          -- Inside a strict function parameter, receiver still uses Strict.
          accepts i q = case A.index ps i of
            Just p -> parameter (argument q) (argument p)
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
              case resolve defs p.ty of
                TVoid -> true
                _ -> receiverFits projection resolve defs depth path q p ||
                     (mode /= Strict && mode /= StrictParam && receiverFits projection resolve defs depth path p q)
            _, _ -> true
          allParams i = case A.index qs i of
            Nothing -> true
            Just q -> accepts i q && allParams (i + 1)
      in tail && receiver && (unboundedTargetRest || allParams 0)
        && (case result, expected of
              _, TVoid -> true
              TPredicate _ n i a x, TPredicate _ m j b y ->
                a == b && (n == "this") == (m == "this") && i == j &&
                  (inferred y || not (inferred x) && check x y)
              _, TPredicate _ _ _ assertion _ -> assertion
              _, _ -> check (returnValue result) expected || mode == Callback && check expected (returnValue result))
    _, _ -> false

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
  let edge = Receiver from to
  in onPath edge path || compareTypes projection resolve defs depth (A.cons edge path) from.ty to.ty
