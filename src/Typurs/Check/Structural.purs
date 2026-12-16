module Typurs.Check.Structural (assignableWith, assignableMemberWith, intersectWith) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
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
intersectWith resolve defs ts =
  case fields 0 ts of
    Just fs -> TObject (foldl add [] fs)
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
assignableWith resolve initial = assignAs resolve initial Strict

assignableMemberWith :: Resolver -> Definitions -> Type -> Field -> Boolean
assignableMemberWith resolve defs actual expected =
  assignAs resolve defs (methodTarget expected.kind) actual expected.ty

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
assignAs :: Resolver -> Definitions -> SignatureMode -> Type -> Type -> Boolean
assignAs resolve initial = compareAs initial 0 []
  where
  primitiveMatch a b = case a, b of
    TNumber, TNumber -> true
    TString, TString -> true
    TBoolean, TBoolean -> true
    TSymbol, TSymbol -> true
    _, _ -> false

  -- Follow only transparent aliases with no type arguments. Generic
  -- instantiations and distinct declarations retain the full comparison.
  origin defs depth name
    | depth >= 64 = name
    | otherwise = case Map.lookup name defs of
        Just (AliasBody [] (TNamed at n []) _ _ _) | at /= -2 -> origin defs (depth + 1) n
        _ -> name

  retained part target = case part, target of
    TNamed _ x [], TNamed _ y [] -> x == y
    _, TUnion ts -> A.any (retained part) ts
    _, _ -> primitiveMatch part target

  -- An indexed lookup such as Handler<T>["onChange"] retains the
  -- declaration of its signature, even through a transparent alias.
  projectedMethod defs depth t
    | depth >= 64 = false
    | otherwise = case t of
        TNamed _ name args | Just (AliasBody ps body _ _ _) <- Map.lookup name defs ->
          projectedMethod defs (depth + 1) (substitute (instantiate ps (map _.ty args)) body)
        TIndexed _ owner key
          | TObject fs <- resolve defs owner, TLiteral raw _ <- resolve defs key
          , Just f <- readField (unquote raw) fs -> methodTarget f.kind == Method
        _ -> false

  resolved defs depth path mode src dst =
    let target = resolve defs dst
        viaMethod = case target of
          TFunction _ _ _ | mode == Strict && projectedMethod defs depth dst -> Method
          _ -> mode
    in relate defs depth path viaMethod (resolve defs src) target

  compareTypes defs depth path = compareAs defs depth path Strict

  compareAs defs depth path mode src dst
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
        -- Native collection methods are bivariant. Both mutable and
        -- readonly views preserve covariance in their stored types.
        TNamed _ x xs, TNamed _ y ys
          | Standard.collection x && (x == y || "Readonly" <> x == y)
            && (Library.isLibrary src || not (Map.member x defs))
            && (Library.isLibrary dst || not (Map.member y defs))
            && A.length xs == A.length ys ->
              A.all identity (A.zipWith (\a b -> compareTypes defs (depth + 1) path a.ty b.ty) xs ys)
        -- A constituent of an intersection already proves membership
        -- in the same type, including when a union contains that type.
        -- Test before distributing or expanding generic/literal unions.
        TIntersection parts, _ | A.any (\part -> retained part dst) parts -> true
        -- Preserve the alias identities on either side while distributing a
        -- union. Expanding one first can hide a recursive comparison.
        TUnion ts, _ -> A.all (\t -> compareAs defs (depth + 1) path mode t dst) ts
        _, TUnion ts -> case resolve defs src of
          TUnion parts -> compareAs defs (depth + 1) path mode (TUnion parts) dst
          _ -> A.any (compareAs defs (depth + 1) path mode src) ts
        -- A self-referential static signature can mention its own constructor.
        -- Compare identical queries before expanding their members recursively.
        TQuery _ x px, TQuery _ y py | x == y && px == py -> true
        TNamed _ x as, TNamed _ y bs ->
          let pair = { src: render src, dst: render dst }
              seen = A.cons pair path
              check = compareTypes defs (depth + 1) seen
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
            variance && resolved defs (depth + 1) seen mode src dst
        _, _ -> resolved defs (depth + 1) path mode src dst

  relate defs depth path mode src dst =
    let check = compareTypes defs depth path
        signature = compareAs defs depth path mode
        property actual i expected = case expected.kind of
          IndexKey _ key ->
            let compatible f = case f.kind of
                  IndexKey _ base | indexAccepts (resolve defs key) (resolve defs base) -> check f.ty expected.ty
                  _ | isNamed f && indexAccepts (resolve defs key) (TLiteral (show f.name) TString) -> check f.ty expected.ty
                  _ -> true
            in A.all compatible actual
          _ ->
            let visibility f = case expected.kind, f.kind of
                  ClassProperty owner "private-id" _, ClassProperty other "private-id" _ -> owner == other
                  ClassProperty owner "private" _, ClassProperty other "private" _ -> owner == other
                  ClassProperty owner "protected" _, ClassProperty other "protected" _ -> owner == other
                  _, _ -> isPublic expected && isPublic f
                compatible f = sameField expected f && visibility f && (not f.optional || expected.optional)
                  && compareAs defs depth path (methodTarget expected.kind) (optional f.optional f.ty) (optional expected.optional expected.ty)
                -- Try the corresponding overload before exploring other
                -- signatures. Recursive static methods often carry their
                -- own constructor as a parameter. Match it in the same
                -- order without assuming that either order is required.
                sameSlot = case A.index actual i of
                  Just f -> compatible f
                  _ -> false
                other j = case A.index actual j of
                  Nothing -> false
                  Just f -> (i /= j && compatible f) || other (j + 1)
            in sameSlot || other 0 || expected.optional && not (A.any (sameField expected) actual)
        properties actual expected i = case A.index expected i of
          Nothing -> true
          Just f -> property actual i f && properties actual expected (i + 1)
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
      TUnion ts, _ -> A.all (\t -> signature t dst) ts
      _, TUnion ts -> A.any (signature src) ts
      _, TIntersection ts -> A.all (signature src) ts
      TIntersection ts, _ -> case intersectWith resolve defs ts of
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
      TObject xs, TObject ys -> properties xs ys 0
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
              Just t -> inferred p.constraint || compareTypes scoped depth path t (substitute table p.constraint)
            source = substitute table (TFunction [] ps result)
        in A.all allowed names && compareAs scoped depth path mode source (TFunction [] args returns)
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
              | callback depth q && callback depth p = compareAs defs depth path Callback q p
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
