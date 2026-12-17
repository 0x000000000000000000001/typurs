module Typurs.Check.Structural (distributedSubject, assignableUsing, assignableWith, assignableMemberWith, intersectWith, disjointWeak, sameArgument, inferSignature) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Typurs.Check.Async as Async
import Typurs.Check.Library as Library
import Typurs.Check.Standard as Standard
import Typurs.Check.TypeModel
import Typurs.Check.Template as Template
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
      in TObject (foldl mergeField [] relevant)
    Nothing -> TIntersection ts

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

mergeField :: Array Field -> Field -> Array Field
mergeField fs f = case A.find (sameField f) fs of
  Nothing -> A.snoc fs f
  Just old ->
    let common = case old.ty, f.ty of
          TUnknown, t -> t
          t, TUnknown -> t
          _, _ -> intersectTypes [old.ty, f.ty]
        merged = f { optional = f.optional && old.optional, ty = common }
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
  closed = not <<< needsSubstitution (\n -> if n == "this" then Just TAny else Nothing)
  computed f = case f.kind of
    ComputedKey _ _ -> true
    ComputedMethod _ -> true
    _ -> false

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
      args = foldl (\m step -> step m) Map.empty (A.zipWith pair ps targets)
  in collect result expected args
  where
  collect pattern actual table = case pattern, actual of
    TNamed _ n [], _ | A.any (\p -> p.name == n) names ->
      if Map.member n table then table else Map.insert n actual table
    TArray p, TArray a -> collect p a table
    TNamed _ x as, TNamed _ y bs | x == y ->
      foldl (\m step -> step m) table (A.zipWith (\p a -> collect p.ty a.ty) as bs)
    TObject fs, TObject gs ->
      foldl (\m p -> case A.find (sameField p) gs of
        Just g -> collect p.ty g.ty m
        Nothing -> m) table fs
    TPredicate _ _ _ _ p, TPredicate _ _ _ _ a -> collect p a table
    TFunction [] xs r, TFunction [] ys t ->
      collect r t (foldl (\m step -> step m) table (A.zipWith (\p a -> collect p.ty a.ty) xs ys))
    _, _ -> table

assignableWith :: Resolver -> Definitions -> Type -> Type -> Boolean
assignableWith = assignableUsing Nothing

-- The conditional resolver can skip unrelated declarations while
-- preserving its own alias stack. Other resolvers retain their full rules.
assignableUsing :: Projection -> Resolver -> Definitions -> Type -> Type -> Boolean
assignableUsing projection resolve initial = compareAs projection resolve initial 0 [] Strict

assignableMemberWith :: Resolver -> Definitions -> Type -> Field -> Boolean
assignableMemberWith resolve defs actual expected =
  compareAs Nothing resolve defs 0 [] (methodTarget expected.kind) actual expected.ty

data SignatureMode = Strict | Method | Callback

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
type RelationPath = Array { src :: String, dst :: String }
type Projection = Maybe (String -> Resolver)
type Comparison = Projection -> Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> Boolean

primitiveMatch :: Type -> Type -> Boolean
primitiveMatch a b = case a, b of
  TNumber, TNumber -> true
  TString, TString -> true
  TBoolean, TBoolean -> true
  TSymbol, TSymbol -> true
  _, _ -> false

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
sameReference defs (TNamed x a []) (TNamed y b [])
  | x == -2 || y == -2 = x == y && a == b
  | a == b = true
  | Just (AliasBody [] (TNamed (-1) target []) _ (-1) _) <- Map.lookup a defs
  , Just (AliasBody [] (TNamed (-1) other []) _ (-1) _) <- Map.lookup b defs =
      target == other
sameReference _ _ _ = false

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
        Just (AliasBody _ body _ _ iface) -> iface || requiresIndex defs (depth + 1) body
        _ -> false
      TIntersection parts -> A.any (requiresIndex defs (depth + 1)) parts
      _ -> false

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
      covered field = case field.kind of
        IndexKey _ k ->
          let key = resolve defs k
              wildcard = case key, resolve defs field.ty of
                TString, TAny -> true
                _, _ -> false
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
                in A.all identity (A.zipWith equivalent source target)
              _ -> false
        in case A.findIndex match arms of
          Just i | i > 0, Just arm <- A.index arms i ->
            A.cons arm (A.take i arms <> A.drop (i + 1) arms)
          _ -> arms
      Nothing -> arms

directMember :: Type -> Array Type -> Boolean
directMember src = A.any (\t -> case src, t of
  TNamed _ x [], TNamed _ y [] -> x == y
  TUndefined, TUndefined -> true
  TNull, TNull -> true
  TVoid, TVoid -> true
  _, _ -> primitiveMatch src t)

-- Preserve the identity of the complete instance when comparing fields
-- declared by a base. Other constituents keep their nominal references.
instantiateReceiver :: Resolver -> Definitions -> Type -> Type -> Type
instantiateReceiver resolve defs owner raw = case owner, raw of
  TNamed _ _ _, TObject fs | A.any (usesReceiver <<< _.ty) fs -> bindFields owner raw
  _, TIntersection ts -> case receiverParts resolve defs owner 0 ts of
    Just updated -> TIntersection updated
    Nothing -> raw
  _, _ -> raw

bindFields :: Type -> Type -> Type
bindFields owner = replaceParams (\n -> if n == "this" then Just owner else Nothing)

-- Receiver binding only rewrites objects and intersections. A conditional
-- whose possible results are all primitives cannot contribute fields,
-- even when its test distributes or remains unresolved. Leave the test
-- for the actual comparison, which may not need that constituent at all.
primitiveResult :: Type -> Boolean
primitiveResult = case _ of
  TLiteral _ _ -> true
  TString -> true
  TNumber -> true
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
        obj@(TObject fs) | A.any (usesReceiver <<< _.ty) fs -> update (bindFields owner obj)
        TIntersection nested | Just fields <- receiverParts resolve defs owner (depth + 1) nested ->
          update (TIntersection fields)
        _ -> visit (index + 1) changed

-- When the same generic interface reappears around a previous comparison
-- through its own receiver, expanding that receiver again only adds the
-- same outer layer. Keep checking its remaining members structurally.
growingReceiver :: RelationPath -> Type -> Type -> Boolean
growingReceiver path (TNamed _ x [a]) (TNamed _ y [b])
  | x == y, TNamed _ l _ <- a.ty, TNamed _ r _ <- b.ty, x == l, y == r =
      A.elem { src: render a.ty, dst: render b.ty } path
growingReceiver _ _ _ = false

-- Projections in an interface compare the owning type parameters as well
-- as the resulting properties. A callback input reverses this relation.
projectedParameter :: (Type -> Type -> Boolean) -> String -> Type -> Type -> Type -> Boolean
projectedParameter check name = go
  where
  go a b = case _ of
    TIntersection parts -> A.all (case _ of
      TObject fs -> A.all (field a b) fs
      _ -> true) parts
    TObject fs -> A.all (field a b) fs
    TFunction ns ps ret | not (A.any (\p -> p.name == name) ns) ->
      A.all (go b a <<< _.ty) ps && go a b ret
    TIndexed _ (TNamed _ n []) _ | n == name -> check a b
    _ -> true
  field a b f = case f.kind, f.ty of
    MethodKey, TFunction ns _ ret -> A.any (\p -> p.name == name) ns || go a b ret
    _, _ -> go a b f.ty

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
      clash xs ys =
        let overlaps f =
              let spelled = bySpelling f
              in isNamed f && A.any (\g -> (not spelled || f.name == g.name) &&
                   (not f.optional || not g.optional) && sameField f g && conflicts f g) ys
        in A.any overlaps xs
      pairs i j = case A.index groups i, A.index groups j of
        Just xs, Just ys -> if clash xs ys then true else pairs i (j + 1)
        Just _, Nothing | i + 2 < A.length groups -> pairs (i + 1) (i + 2)
        _, _ -> false
  in pairs 0 1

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
        TNamed _ _ [a] | repeated -> a.ty
        _ -> t
      target = instantiateReceiver resolve defs (owner dst) (resolve defs dst)
      viaMethod = case target of
        TFunction _ _ _ | mode == Strict && projectedMethod resolve defs depth dst -> Method
        _ -> mode
      raw = resolve defs src
      resolveMember name = case projection of
        Just select -> select name
        Nothing -> resolve
      ordinary _ =
        let expanded = instantiateReceiver resolve defs (owner src) raw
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
  in case raw, target of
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
    TIntersection parts, _ -> ordinary unit || case intersectionGroups resolve defs parts of
      Just groups -> contradictory resolve defs groups
      Nothing -> case primitiveBound resolve defs parts of
        Just bound -> compareAs projection resolve defs depth path mode bound target
        _ -> false
    _, _ -> ordinary unit

compareTypes :: Projection -> Resolver -> Definitions -> Int -> RelationPath -> Type -> Type -> Boolean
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
    TBoolean -> true
    TSymbol -> true
    TString -> true
    TNull -> true
    TLiteral _ base -> excludesUndefined base
    _ -> false

compareAs :: Comparison
compareAs projection resolve defs depth path mode src dst
  | depth > 64 = false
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
      TNamed _ x [], TNamed _ y [] | x == y || origin defs 0 x == origin defs 0 y -> true
      TNamed _ x as, TNamed _ y bs
        | x == y && A.length as == A.length bs
        , A.all identity (A.zipWith (\a b -> sameReference defs a.ty b.ty) as bs) -> true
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
            A.all identity (A.zipWith (\a b -> compareTypes projection resolve defs (depth + 1) path a.ty b.ty) xs ys)
      -- These are already call signatures. Resolution at an empty
      -- substitution keeps them unchanged, and the target cannot be an
      -- indexed method reference. Generic instantiation and parameter
      -- variance still use the full relation.
      TFunction _ _ _, TFunction _ _ _ ->
        sameSignature src dst || relate projection resolve defs (depth + 1) path mode src dst
      TUnion xs, TUnion ys | sameArguments xs ys -> true
      _, TIntersection _ | sameConstituents 0 src dst -> true
      -- A constituent of an intersection already proves membership
      -- in the same type, including when a union contains that type.
      TIntersection parts, _ | A.any (\part -> retained part dst) parts -> true
      TIntersection parts, TIndexed _ owner key | narrowedRead defs parts owner key -> true
      -- Preserve the alias identities on either side while distributing a
      -- union. Expanding one first can hide a recursive comparison.
      TUnion ts, _ -> A.all (\t -> compareAs projection resolve defs (depth + 1) path mode t dst) ts
      -- A write through an unresolved keyof into an intersection must
      -- satisfy every possible specialization, including named fields
      -- from the other members. The projected read type is only a bound.
      _, TIndexed _ owner key | TKeyOf _ <- resolve defs key, TIntersection _ <- resolve defs owner ->
        let matches seen ty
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
        t ->
          -- Resolving an alias once already reveals whether its value is
          -- an object. Such a value cannot be null or undefined. Keep the
          -- original source for all other arms, including named types with
          -- variance, recursive references and interface index signatures.
          let matches arm = case t, arm of
                TObject _, TNull -> false
                TObject _, TUndefined -> false
                _, _ -> compareAs projection resolve defs (depth + 1) path mode src arm
          in A.any matches (preferInstance resolve defs src ts)
             || coversDiscriminants resolve defs src (compareAs projection resolve defs (depth + 1) path mode) t ts
             || boundFits projection resolve defs (depth + 1) path mode t dst
      -- A self-referential static signature can mention its own constructor.
      -- Compare identical queries before expanding their members recursively.
      TQuery _ x px, TQuery _ y py | x == y && px == py -> true
      TNamed _ x as, TNamed _ y bs ->
        let pair = { src: render src, dst: render dst }
            seen = A.cons pair path
            check = compareTypes projection resolve defs (depth + 1) seen
            -- An annotation restricts comparisons of two instantiations
            -- of the same declaration. Other origins stay structural.
            variance = case Map.lookup x defs of
              Just (AliasBody ps body _ _ iface) | x == y && A.any (\p -> p.modifier /= "" || iface && not (inferred p.constraint)) ps ->
                let a = instantiate ps (map _.ty as)
                    b = instantiate ps (map _.ty bs)
                    respects p = case Map.lookup p.name a, Map.lookup p.name b of
                      Just l, Just r -> case p.modifier of
                        "in" -> check r l
                        "out" -> check l r
                        "in out" -> check l r && check r l
                        _ | iface && not (inferred p.constraint) -> projectedParameter check p.name l r body
                        _ -> true
                      _, _ -> true
                in A.all respects ps
              _ -> true
        in pair.src == pair.dst || A.elem pair path ||
          variance && resolved projection resolve defs (depth + 1) seen mode src dst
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
  _ -> false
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

sameArgument :: Type -> Type -> Boolean
sameArgument a b = case a, b of
  TNamed i x xs, TNamed j y ys ->
    x == y && (i == j || i >= 0 && j >= 0) && A.length xs == A.length ys
      && A.all identity (A.zipWith (\p q -> sameArgument p.ty q.ty) xs ys)
  TLiteral x p, TLiteral y q -> x == y && primitiveMatch p q
  TUnique i x, TUnique j y -> i == j && x == y
  TArray p, TArray q -> sameArgument p q
  TReadonlyArray p, TReadonlyArray q -> sameArgument p q
  TUndefined, TUndefined -> true
  TNull, TNull -> true
  TVoid, TVoid -> true
  TUnknown, TUnknown -> true
  TNever, TNever -> true
  TAny, TAny -> true
  _, _ -> primitiveMatch a b

proved :: SignatureMode -> Type -> Type -> Passed -> Boolean
proved mode source target (Passed prior src dst) =
  mode == prior && sameArgument source src && sameArgument target dst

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
    TSymbol -> primitive TSymbol
    TUnique _ _ -> primitive TSymbol
    _ -> false
  where
  -- Mapped types can make an index signature optional. The dictionary
  -- still accepts arbitrary matching keys, even with no named fields.
  optionalProperty f = f.optional && case f.kind of
    IndexKey _ _ -> false
    _ -> not (isCall f || isConstruct f)

-- Separate modules can declare compatible regular enums. Their names and
-- the value of every source member must agree. The target may have more
-- members and may list them in a different order.
compatibleEnum :: Definitions -> String -> String -> Boolean
compatibleEnum defs a b
  | a == b = true
  | describeType (TNamed (-1) a []) /= describeType (TNamed (-1) b []) = false
  | otherwise = case Map.lookup a defs, Map.lookup b defs of
      Just (AliasBody _ (TUnion xs) _ _ _), Just (AliasBody _ (TUnion ys) _ _ _) ->
        let matches (TEnumMember _ key x tx) (TEnumMember _ other y ty) =
              key == other && unquote x == unquote y && primitiveMatch tx ty
            matches _ _ = false
        in A.all (\x -> A.any (matches x) ys) xs
      _, _ -> false

relate :: Comparison
relate projection resolve defs depth path mode src dst =
  let check = compareTypes projection resolve defs depth path
      signature = compareAs projection resolve defs depth path mode
      property actual i expected prior = case expected.kind of
        IndexKey _ key ->
          let compatible f = case f.kind of
                IndexKey _ base | indexAccepts (resolve defs key) (resolve defs base) -> check f.ty expected.ty
                _ | isNamed f && indexAccepts (resolve defs key) (TLiteral (show f.name) TString) -> check f.ty expected.ty
                _ -> true
          in if A.all compatible actual then Just prior else Nothing
        _ ->
          let visibility f = case expected.kind, f.kind of
                ClassProperty owner "private-id" _, ClassProperty other "private-id" _ -> owner == other
                ClassProperty owner "private" _, ClassProperty other "private" _ -> owner == other
                ClassProperty owner "protected" _, ClassProperty other "protected" _ -> owner == other
                -- Constructor access is ordered by who may invoke the
                -- target. A public constructor may stand in for either
                -- restricted kind, while only a private target accepts all.
                _, _ | isConstruct expected && isConstruct f ->
                  let access kind = case kind of
                        ClassConstructor info -> info.access
                        AbstractClass info _ -> info.access
                        _ -> "public"
                      allowed = case access expected.kind of
                        "private" -> true
                        "protected" -> access f.kind /= "private"
                        _ -> access f.kind == "public"
                  in allowed && (abstractConstructor expected || not (abstractConstructor f))
                _, _ -> isPublic expected && isPublic f
              targetMode = methodTarget expected.kind
              accept source target =
                let test _ = compareAs projection resolve defs depth path targetMode source target
                in case source, target of
                  TNamed _ _ _, TNamed _ _ _ ->
                    if A.any (proved targetMode source target) prior then Just prior
                    else if test unit then Just (A.cons (Passed targetMode source target) (A.take 15 prior))
                    else Nothing
                  _, _ -> if test unit then Just prior else Nothing
              compatible f =
                if visibility f && (not f.optional || expected.optional)
                then accept (optional f.optional f.ty) (optional expected.optional expected.ty)
                else Nothing
              -- Try the corresponding overload first. On a miss, keep the
              -- original declaration order and check the key before doing
              -- any work with the candidate's type or the relation path.
              spelled = bySpelling expected
              remaining j
                | j == i = remaining (j + 1)
                | otherwise = case A.index actual j of
                    Nothing ->
                      let prototype = if expected.name == "prototype" then fieldNamed expected.name actual else Nothing
                      in case prototype of
                        Just field -> if sameField expected field then compatible field else Nothing
                        Nothing -> if expected.optional && not (A.any (sameField expected) actual) then Just prior else Nothing
                    Just f ->
                      if (spelled && expected.name /= f.name) || not (sameField expected f) then remaining (j + 1)
                      else case compatible f of
                        Nothing -> remaining (j + 1)
                        next -> next
          in case A.index actual i of
            Just f | sameField expected f -> case compatible f of
              Nothing -> remaining 0
              next -> next
            _ -> remaining 0
      properties actual expected i prior = case A.index expected i of
        Nothing -> true
        Just f -> case property actual i f prior of
          Nothing -> false
          Just next -> properties actual expected (i + 1) next
      -- A spread parameter can be constrained by a readonly array. Its
      -- elements are copied into the result, regardless of source mutability.
      arraySlot element slot = case slot of
        TSlot _ _ _ true items -> check items (TReadonlyArray element)
        _ -> check (slotType slot) element
      -- Array-like interfaces combine a numeric index signature and
      -- named members such as length. Check both kinds of requirement.
      array receiver element fields =
        let compatible f = case f.kind of
              IndexKey _ key -> case resolve defs key of
                TNumber -> check element f.ty
                _ -> false
              ComputedKey _ key | sameType key Iterators.key -> check (Iterators.method "ArrayIterator" element) f.ty
              -- A fixed tuple slot establishes a numeric property.
              -- A rest element does not guarantee its presence.
              _ | isNamed f && isPublic f, TTuple _ xs <- src
                , Just i <- tuplePosition (TLiteral (show f.name) TString)
                , Just item <- A.index (A.takeWhile (not <<< restSlot) xs) i ->
                  (f.optional || not (optionalSlot item)) && check (slotType item) (optional f.optional f.ty)
              _ | isNamed f && isPublic f -> case Library.member receiver f.name of
                Just value -> check value (optional f.optional f.ty)
                Nothing -> f.optional
              _ -> false
        in not (disjointWeak receiver fields) && A.all compatible fields
      -- Primitive values expose their wrapper's members structurally.
      -- An all-optional target still needs one property in common.
      boxed receiver fields =
        let lookup f = case receiver, f.kind of
              TString, ComputedKey _ k | sameType k Iterators.key -> Just (Iterators.method "StringIterator" TString)
              _, _ | isNamed f -> Library.member receiver f.name
              _, _ -> Nothing
            matches f = case lookup f of
              Just ty -> check ty (optional f.optional f.ty)
              Nothing -> f.optional
        in A.null fields || A.all matches fields && A.any (not <<< isNothing <<< lookup) fields
  in case src, dst of
    _, TInfer -> true
    _, TAny -> true
    _, TUnknown -> true
    TNever, _ -> true
    TConditional _ _ _ _ _, TConditional _ _ _ _ _ | sameType src dst -> true
    -- A deferred conditional still conforms when every branch does.
    -- Substitute the distributed binder before checking either branch.
    TConditional binder probe test yes no, _ | not (hasInference test) ->
      let scope = if binder == "" then Map.empty else Map.singleton binder probe
          positive = substitute scope yes
          -- A retained tested value satisfies the constraint in its
          -- true branch, even when that constraint is itself generic.
          retainedValue = sameArgument positive probe && sameArgument (substitute scope test) dst
      in (retainedValue || check positive dst) && check (substitute scope no) dst
    _, TUnion ts | A.length ts > 16, Just included <- literalSubset resolve defs src ts -> included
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
    _, TIntersection ts ->
      -- A weak constituent may have no common property even when another
      -- constituent does. Apply that check to the complete target. Keep
      -- checking all declared property types in their own constituents.
      let parts i skipped = case A.index ts i of
            Nothing -> not skipped || case intersectFor resolve defs Nothing ts of
              TObject fields -> not (disjointWeak src fields)
              _ -> A.any (case _ of
                TFunction _ _ _ -> true
                _ -> false) (map (resolve defs) ts)
            Just part | signature src part -> parts (i + 1) skipped
            Just part | TObject fields <- resolve defs part, disjointWeak src fields -> parts (i + 1) true
            Just _ -> false
      in parts 0 false
    TIntersection ts, _ ->
      let wanted = case dst of
            TObject [f] | isNamed f && not f.optional -> Just f.name
            _ -> Nothing
      in case intersectFor resolve defs wanted ts of
        TObject fields -> check (TObject fields) dst
        _ -> A.any (\t -> signature t dst) ts
    _, TNever -> false
    TInfer, _ -> true
    TAny, _ -> true
    TNull, TNull -> true
    TUndefined, TUndefined -> true
    TUndefined, TVoid -> true
    TVoid, TVoid -> true
    -- Numeric enum members accept matching numeric literals and widened
    -- numbers. Raw strings never create nominal enum values.
    TEnumMember a _ x fx, TEnumMember b _ y fy -> unquote x == unquote y && check fx fy && compatibleEnum defs a b
    TEnumMember _ _ x fx, TLiteral y fy -> unquote x == unquote y && check fx fy
    TEnumMember _ _ _ base, _ -> check base dst
    TLiteral x TNumber, TEnumMember _ _ y TNumber -> x == y
    TNumber, TEnumMember _ _ _ TNumber -> true
    _, TEnumMember _ _ _ _ -> false
    TUnique x owner, TUnique y other -> owner == other && x == y
    TUnique _ _, TSymbol -> true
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
    TNamed (-2) "Object" [], TNonPrimitive -> true
    TNamed (-2) "Function" [], TNonPrimitive -> true
    TNamed (-3) _ _, TString -> true
    TLiteral raw TString, TNamed (-3) name [t] -> Template.mappedLiteral name t.ty (unquote raw)
    TNamed (-3) x [a], TNamed (-3) y [b] -> x == y && check a.ty b.ty
    TLiteral raw TString, TTemplate h ps -> Template.matches h ps (unquote raw)
    TTemplate _ _, TString -> true
    TTemplate _ _, TNamed pos "String" [] | pos == -2 -> true
    TTemplate _ _, TTemplate _ _ -> render src == render dst
    TLiteral _ TNumber, TLiteral _ TNumber -> sameType src dst
    TLiteral x fx, TLiteral y fy -> unquote x == unquote y && check fx fy
    TLiteral _ t, _ -> check t dst
    _, TNamed pos name [] | pos == -2, Just primitive <- Library.wrapper name, primitiveMatch src primitive -> true
    TNamed pos name [], TNonPrimitive | pos == -2, Just _ <- Library.wrapper name -> true
    TNamed pos name [], TObject ys | pos == -2, Just primitive <- Library.wrapper name -> boxed primitive ys
    TString, TObject ys -> boxed TString ys
    TNumber, TObject ys -> boxed TNumber ys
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
    TKeyOf x, TKeyOf y -> render x == render y
    TIndexed _ x i, TIndexed _ y j -> check i j && (sameType x y || check x y)
    TNamed _ x [a], TNamed _ y [b] | Async.recognized x && Async.recognized y ->
      (x == y || y == "PromiseLike") && check a.ty b.ty
    TNamed _ x [_], TNonPrimitive | Async.recognized x -> true
    TNamed _ x [_], TObject ys | Async.recognized x -> boxed src ys
    TNamed _ x _, TNamed _ y _ | x == y -> true
    TNamed _ name _, _ -> case Map.lookup name defs of
      Just (Parameter bound) | not (inferred bound) -> check bound dst
      _ -> false
    TTuple a xs, TTuple b ys -> (not a.readonly || b.readonly) && tupleFits check xs ys
    TTuple { readonly: false } xs, TArray y -> A.all (arraySlot y) xs
    TTuple _ xs, TReadonlyArray y -> A.all (arraySlot y) xs
    TArray x, TReadonlyArray y -> check x y
    TReadonlyArray x, TReadonlyArray y -> check x y
    TArray x, TArray y -> check x y
    TObject xs, TObject ys -> not (disjointWeak src ys) && properties xs ys 0 []
    TFunction _ _ _, TObject ys -> not (disjointWeak src ys) && A.all (\f -> if isCall f then check src f.ty else f.optional) ys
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
          table = inferSignature names ps result args returns
          allowed p = case Map.lookup p.name table of
            Nothing -> true
            Just t -> inferred p.constraint || compareTypes projection resolve scoped depth path t (substitute table p.constraint)
          source = substitute table (TFunction [] ps result)
      in A.all allowed names && compareAs projection resolve scoped depth path mode source (TFunction [] args returns)
    TFunction _ raw result, TFunction _ other expected ->
      let ps = runtimeParameters raw
          qs = runtimeParameters other
          rest = A.last ps >>= Library.restType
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
            | mode /= Method = check q p
            | callback depth q && callback depth p = compareAs projection resolve defs depth path Callback q p
            | otherwise = check p q || check q p
          accepts i q = case A.index ps i of
            Just p -> parameter (argument q) (argument p)
            Nothing -> case rest of
              Just item -> parameter (argument q) item
              Nothing -> true
          -- A variadic target continues past its last written parameter.
          -- Compare each remaining source slot with that element type.
          tail = case A.last qs >>= Library.restType of
            Just item -> A.all (\p -> parameter item (argument p)) (A.drop (A.length qs) ps)
            Nothing -> required ps <= A.length qs
          -- The explicit receiver is erased from the runtime arguments,
          -- but is checked separately using the signature's variance.
          receiver = case A.head raw, A.head other of
            Just p, Just q | p.name == "this" && q.name == "this" ->
              case resolve defs p.ty of
                TVoid -> true
                _ -> receiverFits projection resolve defs depth path q p ||
                     (mode /= Strict && receiverFits projection resolve defs depth path p q)
            _, _ -> true
      in tail && receiver && A.all identity (A.mapWithIndex accepts qs)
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
      in equal ret result && A.all identity (A.zipWith sameBound ns ms) &&
         A.all identity (A.zipWith sameParam ps qs)
identicalSignature _ _ = false

-- A polymorphic receiver can be an intersection containing the method
-- being checked. Track the directed comparison on this path only. Keep
-- receiver edges separate from ordinary aliases so the first visit
-- still checks the receiver's remaining fields and other signatures.
receiverFits :: Projection -> Resolver -> Definitions -> Int -> RelationPath -> Param -> Param -> Boolean
receiverFits projection resolve defs depth path from to =
  let key p = "#this:" <> show p.at <> ":" <> render p.ty
      edge = { src: key from, dst: key to }
  in A.elem edge path || compareTypes projection resolve defs depth (A.cons edge path) from.ty to.ty
