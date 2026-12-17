module Typurs.Check.Structural (assignableWith, assignableMemberWith, intersectWith) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
import Data.Set as Set
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), isNothing)
import Typurs.Check.Async as Async
import Typurs.Check.Library as Library
import Typurs.Check.Standard as Standard
import Typurs.Check.TypeModel
import Typurs.Check.Template as Template
import Typurs.Syntax (Field, FieldKind(..), Param, TypeParam, Type(..))

-- Pass alias resolution explicitly so conditional types can use the same
-- structural relation as assignments while preserving their expansion path.
type Resolver = Definitions -> Type -> Type

-- The intersection of object types exposes every property. Coincident
-- fields have to satisfy both constraints, and either can require presence.
intersectWith :: Resolver -> Definitions -> Array Type -> Type
intersectWith resolve defs = intersectFor resolve defs Nothing

-- When testing a single named property, only fields of that name can
-- participate. Collect all bases first so non-object constituents still
-- trigger the ordinary fallback. Keep duplicate and optional declarations
-- in their original order, and use the full shape for index signatures.
intersectFor :: Resolver -> Definitions -> Maybe String -> Array Type -> Type
intersectFor resolve defs wanted ts =
  case fields 0 ts of
    Just fs ->
      let relevant = case wanted of
            Just name -> A.filter (\f -> f.name == name) fs
            Nothing -> fs
      in TObject (foldl add [] relevant)
    Nothing -> TIntersection ts
  where
  -- Inherited interfaces can themselves extend instantiated generic
  -- interfaces. Materialize each level before merging member symbols.
  fields depth members
    | depth >= 64 = Nothing
    | otherwise =
        let collect t = case resolve defs t of
              TObject fs -> Just fs
              TIntersection nested -> fields (depth + 1) nested
              TUnknown -> Just []
              -- An unresolved base declaration contributes no inherited
              -- fields. Its diagnostic belongs to the base reference.
              TAny | TNamed _ n _ <- t, not (Map.member n defs) -> Just []
              _ -> Nothing
            parts = A.mapMaybe collect members
        in if A.length parts == A.length members then Just (A.concat parts) else Nothing
  add fs f = case A.find (sameField f) fs of
    Nothing -> A.snoc fs f
    Just old ->
      let common = case old.ty, f.ty of
            TUnknown, t -> t
            t, TUnknown -> t
            _, _ -> TIntersection [old.ty, f.ty]
          merged = f { optional = f.optional && old.optional, ty = common }
      in map (\v -> if sameField f v then merged else v) fs

-- Match source parameters to their occurrences in the target signature.
-- Argument evidence takes priority over the contextual return type. The
-- ordinary function relation then checks every occurrence, including rest.
inferSignature :: Array TypeParam -> Array Param -> Type -> Array Param -> Type -> Substitution
inferSignature names ps result qs expected =
  let pair p q = collect p.ty q.ty
      args = foldl (\m step -> step m) Map.empty (A.zipWith pair ps qs)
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
assignableWith resolve initial = compareAs resolve initial 0 [] Strict

assignableMemberWith :: Resolver -> Definitions -> Type -> Field -> Boolean
assignableMemberWith resolve defs actual expected =
  compareAs resolve defs 0 [] (methodTarget expected.kind) actual expected.ty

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
type Comparison = Resolver -> Definitions -> Int -> RelationPath -> SignatureMode -> Type -> Type -> Boolean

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

retained :: Type -> Type -> Boolean
retained part target = case part, target of
  TNamed _ x [], TNamed _ y [] -> x == y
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

resolved :: Comparison
resolved resolve defs depth path mode src dst =
  let target = resolve defs dst
      viaMethod = case target of
        TFunction _ _ _ | mode == Strict && projectedMethod resolve defs depth dst -> Method
        _ -> mode
      expanded = resolve defs src
      covered = case src, target of
        TNamed _ _ _, TObject fields -> indexCoverage resolve defs src expanded fields
        TIntersection _, TObject fields -> indexCoverage resolve defs src expanded fields
        _, _ -> true
  in case target of
    TUnion arms | depth < 64 ->
      directMember src arms || relate resolve defs depth path viaMethod expanded
        (TUnion (preferInstance resolve defs src arms))
    _ -> covered && relate resolve defs depth path viaMethod expanded target

compareTypes :: Resolver -> Definitions -> Int -> RelationPath -> Type -> Type -> Boolean
compareTypes resolve defs depth path = compareAs resolve defs depth path Strict

compareAs :: Comparison
compareAs resolve defs depth path mode src dst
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
      -- A generic parameter always satisfies its declared bound. Match
      -- before expanding a union so its other arms need no comparison.
      TNamed _ x [], TNamed _ y [] | Just (Parameter (TNamed _ bound [])) <- Map.lookup x defs
        , origin defs 0 bound == origin defs 0 y -> true
      -- Native collection methods are bivariant. Both mutable and
      -- readonly views preserve covariance in their stored types.
      TNamed _ x xs, TNamed _ y ys
        | Iterators.compatible x y
          && (Library.isLibrary src || not (Map.member x defs))
          && (Library.isLibrary dst || not (Map.member y defs)) ->
            let a = Iterators.channels x (map _.ty xs)
                b = Iterators.channels y (map _.ty ys)
                check = compareTypes resolve defs (depth + 1) path
            in check a.yielded b.yielded && check a.returned b.returned &&
               (check a.input b.input || check b.input a.input)
      TNamed _ x xs, TNamed _ y ys
        | Standard.collection x && (x == y || "Readonly" <> x == y)
          && (Library.isLibrary src || not (Map.member x defs))
          && (Library.isLibrary dst || not (Map.member y defs))
          && A.length xs == A.length ys ->
            A.all identity (A.zipWith (\a b -> compareTypes resolve defs (depth + 1) path a.ty b.ty) xs ys)
      -- A constituent of an intersection already proves membership
      -- in the same type, including when a union contains that type.
      -- Test before distributing or expanding generic/literal unions.
      TIntersection parts, _ | A.any (\part -> retained part dst) parts -> true
      -- Preserve the alias identities on either side while distributing a
      -- union. Expanding one first can hide a recursive comparison.
      TUnion ts, _ -> A.all (\t -> compareAs resolve defs (depth + 1) path mode t dst) ts
      TKeyOf _, TUnion ts | A.all (\k -> A.any (primitiveMatch k) ts) [TString, TNumber, TSymbol] -> true
      _, TUnion ts | depth < 64 && directMember src ts -> true
      _, TUnion ts -> case resolve defs src of
        TUnion parts -> compareAs resolve defs (depth + 1) path mode (TUnion parts) dst
        t -> A.any (compareAs resolve defs (depth + 1) path mode src) (preferInstance resolve defs src ts)
          || boundFits resolve defs (depth + 1) path mode t dst
      -- A self-referential static signature can mention its own constructor.
      -- Compare identical queries before expanding their members recursively.
      TQuery _ x px, TQuery _ y py | x == y && px == py -> true
      TNamed _ x as, TNamed _ y bs ->
        let pair = { src: render src, dst: render dst }
            seen = A.cons pair path
            check = compareTypes resolve defs (depth + 1) seen
            -- An annotation restricts comparisons of two instantiations
            -- of the same declaration. Other origins stay structural.
            variance = case Map.lookup x defs of
              Just (AliasBody ps _ _ _ _) | x == y && A.any (\p -> p.modifier /= "") ps ->
                let a = instantiate ps (map _.ty as)
                    b = instantiate ps (map _.ty bs)
                    respects p = case Map.lookup p.name a, Map.lookup p.name b of
                      Just l, Just r -> case p.modifier of
                        "in" -> check r l
                        "out" -> check l r
                        "in out" -> check l r && check r l
                        _ -> true
                      _, _ -> true
                in A.all respects ps
              _ -> true
        in pair.src == pair.dst || A.elem pair path ||
          variance && resolved resolve defs (depth + 1) seen mode src dst
      _, _ -> resolved resolve defs (depth + 1) path mode src dst

-- A parameter constrained to A | B need not be assignable to either
-- individual arm. Check its upper bound against the union as a whole.
boundFits :: Comparison
boundFits resolve defs depth path mode (TNamed _ name []) dst = case Map.lookup name defs of
  Just (Parameter bound) | not (inferred bound) -> compareAs resolve defs depth path mode bound dst
  _ -> false
boundFits _ _ _ _ _ _ _ = false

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
  _, _ -> primitiveMatch a b

proved :: SignatureMode -> Type -> Type -> Passed -> Boolean
proved mode source target (Passed prior src dst) =
  mode == prior && sameArgument source src && sameArgument target dst

relate :: Comparison
relate resolve defs depth path mode src dst =
  let check = compareTypes resolve defs depth path
      signature = compareAs resolve defs depth path mode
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
                _, _ -> isPublic expected && isPublic f
              targetMode = methodTarget expected.kind
              accept source target =
                let test _ = compareAs resolve defs depth path targetMode source target
                in case source, target of
                  TNamed _ _ _, TNamed _ _ _ ->
                    if A.any (proved targetMode source target) prior then Just prior
                    else if test unit then Just (A.cons (Passed targetMode source target) (A.take 15 prior))
                    else Nothing
                  _, _ -> if test unit then Just prior else Nothing
              compatible f =
                if sameField expected f && visibility f && (not f.optional || expected.optional)
                then accept (optional f.optional f.ty) (optional expected.optional expected.ty)
                else Nothing
              -- Try the corresponding overload first. Still search the
              -- other signatures if the order differs between objects.
              remaining j = case A.index actual j of
                Nothing -> if expected.optional && not (A.any (sameField expected) actual) then Just prior else Nothing
                Just _ | i == j -> remaining (j + 1)
                Just f -> case compatible f of
                  Nothing -> remaining (j + 1)
                  next -> next
          in case A.index actual i of
            Just f -> case compatible f of
              Nothing -> remaining 0
              next -> next
            Nothing -> remaining 0
      properties actual expected i prior = case A.index expected i of
        Nothing -> true
        Just f -> case property actual i f prior of
          Nothing -> false
          Just next -> properties actual expected (i + 1) next
      -- Array-like interfaces combine a numeric index signature and
      -- named members such as length. Check both kinds of requirement.
      array receiver element fields =
        let compatible f = case f.kind of
              IndexKey _ key -> case resolve defs key of
                TNumber -> check element f.ty
                _ -> false
              ComputedKey _ key | sameType key Iterators.key -> check (Iterators.method "ArrayIterator" element) f.ty
              _ | isNamed f && isPublic f -> case Library.member receiver f.name of
                Just value -> check value (optional f.optional f.ty)
                Nothing -> f.optional
              _ -> false
        in A.all compatible fields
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
    _, TUnion ts | A.length ts > 16, Just included <- literalSubset resolve defs src ts -> included
    TUnion ts, _ -> A.all (\t -> signature t dst) ts
    TKeyOf _, TUnion ts | A.all (\k -> A.any (primitiveMatch k) ts) [TString, TNumber, TSymbol] -> true
    _, TUnion ts -> depth < 64 && directMember src ts || A.any (signature src) ts || boundFits resolve defs depth path mode src dst
    _, TIntersection ts -> A.all (signature src) ts
    TIntersection ts, _ ->
      let wanted = case dst of
            TObject [f] | isNamed f -> Just f.name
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
    TEnumMember a _ x fx, TEnumMember b _ y fy -> a == b && unquote x == unquote y && check fx fy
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
    TNamed (-3) _ _, TString -> true
    TLiteral raw TString, TNamed (-3) name [t] -> Template.mappedLiteral name t.ty (unquote raw)
    TNamed (-3) x [a], TNamed (-3) y [b] -> x == y && check a.ty b.ty
    TLiteral raw TString, TTemplate h ps -> Template.matches h ps (unquote raw)
    TTemplate _ _, TString -> true
    TTemplate _ _, TNamed pos "String" [] | pos == -2 -> true
    TTemplate _ _, TTemplate _ _ -> render src == render dst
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
    TObject _, TNonPrimitive -> true
    TTuple _ _, TNonPrimitive -> true
    TReadonlyArray _, TNonPrimitive -> true
    TArray _, TNonPrimitive -> true
    TFunction _ _ _, TNonPrimitive -> true
    TKeyOf x, TKeyOf y -> render x == render y
    TIndexed _ x i, TIndexed _ y j -> render x == render y && check i j
    TNamed _ x [a], TNamed _ y [b] | Async.recognized x && Async.recognized y ->
      (x == y || y == "PromiseLike") && check a.ty b.ty
    TNamed _ x [_], TNonPrimitive | Async.recognized x -> true
    TNamed _ x [_], TObject ys | Async.recognized x -> boxed src ys
    TNamed _ x _, TNamed _ y _ | x == y -> true
    TNamed _ name _, _ -> case Map.lookup name defs of
      Just (Parameter bound) | not (inferred bound) -> check bound dst
      _ -> false
    TTuple a xs, TTuple b ys -> (not a || b) && tupleFits check xs ys
    TTuple false xs, TArray y -> A.all (flip check y <<< slotType) xs
    TTuple _ xs, TReadonlyArray y -> A.all (flip check y <<< slotType) xs
    TArray x, TReadonlyArray y -> check x y
    TReadonlyArray x, TReadonlyArray y -> check x y
    TArray x, TArray y -> check x y
    TObject xs, TObject ys -> properties xs ys 0 []
    TFunction _ _ _, TObject ys -> A.all (\f -> if isCall f then check src f.ty else f.optional) ys
    TObject xs, TFunction _ _ _ -> A.any (\f -> isCall f && check f.ty dst) xs
    TArray x, TObject ys -> array src x ys
    TReadonlyArray x, TObject ys -> array src x ys
    TTuple ro xs, TObject ys ->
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
            Just t -> inferred p.constraint || compareTypes resolve scoped depth path t (substitute table p.constraint)
          source = substitute table (TFunction [] ps result)
      in A.all allowed names && compareAs resolve scoped depth path mode source (TFunction [] args returns)
    TFunction _ raw result, TFunction _ other expected ->
      let ps = runtimeParameters raw
          qs = runtimeParameters other
          rest = A.last ps >>= Library.restType
          argument p = case Library.restType p of
            Just element -> element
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
            | callback depth q && callback depth p = compareAs resolve defs depth path Callback q p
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
      in tail && A.all identity (A.mapWithIndex accepts qs)
        && (case result, expected of
              _, TVoid -> true
              TPredicate _ n i a x, TPredicate _ m j b y ->
                a == b && (n == "this") == (m == "this") && i == j &&
                  (inferred y || not (inferred x) && check x y)
              _, TPredicate _ _ _ assertion _ -> assertion
              _, _ -> check (returnValue result) expected || mode == Callback && check expected (returnValue result))
    _, _ -> false
