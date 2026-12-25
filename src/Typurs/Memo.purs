module Typurs.Memo
  ( ComparisonInput(..)
  , MemoSnapshot
  , captureMemoSnapshot
  , withMemoSnapshot
  , sameTypeRef
  , reuseTypeFlag
  , reuseTypeValue
  , reuseMapKeyObserved
  , withTypeMemo
  , memoTypeInScope
  , markAssumed
  , markAssumedAt
  , markAliasCheck
  , markNearLimit
  , reuseResolution
  , reuseMemberResolution
  , reuseStep
  , reuseExpansion
  , reuseComparison
  , reuseRelation
  , reuseSubRelation
  , reuseScopedRelation
  , reuseSubScopedRelation
  , clearResolutions
  , reportVerified
  ) where

import Prelude
import Data.Array as A
import Data.Int.Bits (xor)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Effect (Effect)
import Typurs.Syntax (FieldKind(..), Type(..)) as Syntax

-- Constant-time reference equality on immutable syntax types. Always safe to
-- return false on backends without pointer identity.
foreign import sameTypeRef :: Syntax.Type -> Syntax.Type -> Boolean

foreign import typePtrHash :: Syntax.Type -> Int
foreign import hashStr :: String -> Int

-- Memoize a pure boolean predicate of one immutable Type root by pointer identity.
foreign import reuseTypeFlag :: Int -> Syntax.Type -> (Syntax.Type -> Boolean) -> Boolean

-- Memoize a pure derived value of one immutable Type root by pointer identity.
foreign import reuseTypeValue :: forall a. Syntax.Type -> (Syntax.Type -> a) -> a

-- Memoize a pure derived value keyed by a String key and observed entries of
-- an immutable Map, reusing cached results across scopes whose relevant keys
-- keep pointer-identical bindings.
foreign import reuseMapKeyObserved
  :: forall d r
   . Int
  -> Map.Map String d
  -> String
  -> (Map.Map String d -> Map.Map String d -> r -> Boolean)
  -> (Map.Map String d -> String -> r)
  -> r

-- Run a pure computation with a fresh, stack-scoped pointer memo table for
-- Syntax.Type. The table is popped and freed immediately on return.
foreign import withTypeMemo :: forall a. (Unit -> a) -> a

-- Memoize a pure function of (ctx, Type) within the active withTypeMemo frame
-- keyed by the immutable Type root pointer.
foreign import memoTypeInScope :: forall s a. s -> Syntax.Type -> (s -> Syntax.Type -> a) -> a

-- Record that an active coinductive relation frame consulted a cycle assumption.
-- Pure identity on non-memoizing hosts.
foreign import markAssumed :: Boolean -> Boolean
foreign import markAssumedAt :: Int -> Boolean -> Boolean

-- Record that an active resolution or comparison checked an alias name against
-- the current cycle path. Pure identity on non-memoizing hosts.
foreign import markAliasCheck :: String -> Boolean -> Boolean

-- Record that an active resolution or comparison approached the recursion
-- depth limit. Pure identity on non-memoizing hosts.
foreign import markNearLimit :: Boolean -> Boolean

-- Conditional type expansion depends on the active alias path and the
-- remaining depth budget. The subject and definition map are separate
-- immutable roots, so the native cache can hold them by pointer identity.
data ComparisonInput = ComparisonInput Boolean Int (Array String) Syntax.Type

foreign import reuseResolutionImpl :: forall d.
  Map.Map String d ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type

foreign import reuseMemberResolutionImpl :: forall d.
  Int ->
  Map.Map String d ->
  String ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type

foreign import reuseStepImpl :: forall d.
  Int ->
  Map.Map String d ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type

foreign import reuseExpansionImpl :: forall d i.
  Map.Map String d ->
  String ->
  i ->
  Boolean ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> i -> Syntax.Type) ->
  Syntax.Type

foreign import reuseComparisonImpl :: forall d i.
  Int ->
  Map.Map String d ->
  Syntax.Type ->
  i ->
  Boolean ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> Syntax.Type -> i -> Boolean) ->
  Boolean

foreign import reuseRelationImpl :: forall r d.
  Map.Map String d ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  r ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (r -> Map.Map String d -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean

foreign import reuseSubRelationImpl :: forall d.
  Map.Map String d ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Unit -> Boolean) ->
  Boolean

foreign import reuseScopedRelationImpl :: forall d.
  Map.Map String d ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean

foreign import reuseSubScopedRelationImpl :: forall d.
  Map.Map String d ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Unit -> Boolean) ->
  Boolean

foreign import clearResolutions :: Effect Unit
foreign import reportVerified :: Effect Unit

-- Immutable snapshot of the calling worker's memo tables, shared lock-free
-- with forked side tasks that check bodies against the same definitions map.
foreign import data MemoSnapshot :: Type
foreign import captureMemoSnapshot :: Int -> MemoSnapshot
foreign import withMemoSnapshot :: forall a. MemoSnapshot -> (Unit -> a) -> a

-- Shallow structural hashing and equality for immutable syntax types, used by
-- the native memo tables on pointer-identity misses.

mix :: Int -> Int -> Int
mix h v = (h * 16777619) `xor` v

mixBool :: Int -> Boolean -> Int
mixBool h b = mix h (if b then 1 else 0)

mixStr :: Int -> String -> Int
mixStr h s = mix h (hashStr s)

mixStrArr :: Int -> Array String -> Int
mixStrArr h0 xs = go 0 (A.length xs) (mix h0 (A.length xs))
  where
  go i n h
    | i >= n = h
    | otherwise = case A.index xs i of
        Just s -> go (i + 1) n (mixStr h s)
        Nothing -> h

isCompoundType :: Syntax.Type -> Boolean
isCompoundType = case _ of
  Syntax.TNamed _ _ _ -> true
  Syntax.TObject _ -> true
  Syntax.TUnion _ -> true
  Syntax.TIntersection _ -> true
  Syntax.TFunction _ _ _ -> true
  Syntax.TArray _ -> true
  Syntax.TReadonlyArray _ -> true
  Syntax.TTuple _ _ -> true
  Syntax.TConditional _ _ _ _ _ -> true
  Syntax.TMapped _ -> true
  Syntax.TIndexed _ _ _ -> true
  Syntax.TKeyOf _ -> true
  Syntax.TInstantiation _ _ -> true
  _ -> false

hashComparisonType :: Syntax.Type -> Int
hashComparisonType ty = go 0 (-2128831035) ty
  where
  go depth h t = case t of
    Syntax.TInfer -> mix h 0
    Syntax.TAny -> mix h 1
    Syntax.TUnknown -> mix h 2
    Syntax.TNonNullUnknown -> mix h 3
    Syntax.TNever -> mix h 4
    Syntax.TVoid -> mix h 5
    Syntax.TString -> mix h 6
    Syntax.TNonPrimitive -> mix h 7
    Syntax.TSymbol -> mix h 8
    Syntax.TNumber -> mix h 9
    Syntax.TBigInt -> mix h 10
    Syntax.TBoolean -> mix h 11
    Syntax.TNull -> mix h 12
    Syntax.TUndefined -> mix h 13
    Syntax.TTupleOverflow -> mix h 14
    Syntax.TNamed at name args ->
      let len = A.length args
          h1 = mix (mixStr (mixBool (mix h 16) (at == -2)) name) len
      in if depth < 3 && len > 0 then hashArgs (depth + 1) 0 (min len 16) h1 args else h1
    Syntax.TLiteral raw inner ->
      let h1 = mixStr (mix h 17) raw
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TArray inner ->
      let h1 = mix h 18
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TReadonlyArray inner ->
      let h1 = mix h 19
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TTuple _ elems ->
      let len = A.length elems
          h1 = mix (mix h 20) len
      in if depth < 3 && len > 0 then hashElems (depth + 1) 0 (min len 8) h1 elems else h1
    Syntax.TSlot _ label opt rest inner ->
      let h1 = mixBool (mixBool (mixStr (mix h 21) label) opt) rest
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TUnion elems -> hashEnds 22 depth h elems
    Syntax.TIntersection elems -> hashEnds 23 depth h elems
    Syntax.TKeyOf inner ->
      let h1 = mix h 24
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TIndexed _ obj key ->
      let h1 = mix h 25
      in if depth < 3 then go (depth + 1) (go (depth + 1) h1 obj) key else h1
    Syntax.TInference at name inner ->
      let h1 = mixStr (mix (mix h 26) at) name
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TUnique at name -> mixStr (mix (mix h 27) at) name
    Syntax.TEnumMember a k _ _ -> mixStr (mixStr (mix h 28) a) k
    Syntax.TObject fields ->
      let len = A.length fields
          h1 = mix (mix h 30) len
      in if len > 0 && len <= 16 && depth < 3 then hashFields (depth + 1) 0 (min len 4) h1 fields
         else if len > 16 then mix h1 (typePtrHash t)
         else h1
    _ -> mix (mix h 29) (typePtrHash t)
  hashArgs d i lim h xs
    | i >= lim = h
    | otherwise = case A.index xs i of
        Just a -> hashArgs d (i + 1) lim (go d h a.ty) xs
        Nothing -> h
  hashElems d i lim h xs
    | i >= lim = h
    | otherwise = case A.index xs i of
        Just el -> hashElems d (i + 1) lim (go d h el) xs
        Nothing -> h
  hashEnds tag d h xs =
    let len = A.length xs
        h1 = mix (mix h tag) len
    in if d < 2 && len > 0 then
         let h2 = case A.index xs 0 of
               Just first -> go (d + 1) h1 first
               Nothing -> h1
         in if len > 1 then case A.index xs (len - 1) of
              Just last -> go (d + 1) h2 last
              Nothing -> h2
            else h2
       else h1
  hashFields d i lim h fs
    | i >= lim = h
    | otherwise = case A.index fs i of
        Just f -> hashFields d (i + 1) lim (go d (mixBool (mixStr h f.name) f.optional) f.ty) fs
        Nothing -> h

hashStepType :: Syntax.Type -> Int
hashStepType ty = go 0 (-2128831035) ty
  where
  go depth h t = case t of
    Syntax.TInfer -> mix h 0
    Syntax.TAny -> mix h 1
    Syntax.TUnknown -> mix h 2
    Syntax.TNonNullUnknown -> mix h 3
    Syntax.TNever -> mix h 4
    Syntax.TVoid -> mix h 5
    Syntax.TString -> mix h 6
    Syntax.TNonPrimitive -> mix h 7
    Syntax.TSymbol -> mix h 8
    Syntax.TNumber -> mix h 9
    Syntax.TBigInt -> mix h 10
    Syntax.TBoolean -> mix h 11
    Syntax.TNull -> mix h 12
    Syntax.TUndefined -> mix h 13
    Syntax.TTupleOverflow -> mix h 14
    Syntax.TNamed at name args ->
      let len = A.length args
          h1 = mix (mixStr (mixBool (mix h 16) (at == -2)) name) len
      in if depth < 3 && len > 0 then hashArgs (depth + 1) 0 (min len 16) h1 args else h1
    Syntax.TLiteral raw inner ->
      let h1 = mixStr (mix h 17) raw
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TArray inner ->
      let h1 = mix h 18
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TReadonlyArray inner ->
      let h1 = mix h 19
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TTuple info elems ->
      let len = A.length elems
          h1 = mix (mixBool (mix h 20) info.readonly) len
      in if depth < 3 && len > 0 then hashElems (depth + 1) 0 (min len 8) h1 elems else h1
    Syntax.TSlot _ label opt rest inner ->
      let h1 = mixBool (mixBool (mixStr (mix h 21) label) opt) rest
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TUnion elems -> hashEnds 22 depth h elems
    Syntax.TIntersection elems -> hashEnds 23 depth h elems
    Syntax.TKeyOf inner ->
      let h1 = mix h 24
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TIndexed _ obj key ->
      let h1 = mix h 25
      in if depth < 3 then go (depth + 1) (go (depth + 1) h1 obj) key else h1
    Syntax.TInference at name inner ->
      let h1 = mixStr (mix (mix h 26) at) name
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TUnique at name -> mixStr (mix (mix h 27) at) name
    Syntax.TConditional binder probe bound yes no ->
      let h1 = mixStr (mix h 28) binder
      in if depth < 3 then go (depth + 1) (go (depth + 1) (go (depth + 1) (go (depth + 1) h1 probe) bound) yes) no else h1
    Syntax.TMapped m ->
      let h1 = mixStr (mixStr (mixStr (mix h 29) m.name) m.optional) m.readonly
      in if depth < 3 then go (depth + 1) (go (depth + 1) (go (depth + 1) h1 m.keys) m.rename) m.value else h1
    Syntax.TInstantiation target args ->
      let len = A.length args
          h1 = mix (mix h 30) len
      in if depth < 3 then
           let h2 = go (depth + 1) h1 target
           in if len > 0 then hashArgs (depth + 1) 0 (min len 16) h2 args else h2
         else h1
    Syntax.TObject fields ->
      let len = A.length fields
          h1 = mix (mix h 32) len
      in if len == 0 then h1
         else if len <= 64 then
           if depth < 3 then hashFields (depth + 1) 0 (min len 4) h1 fields else h1
         else mix h1 (typePtrHash t)
    Syntax.TFunction tparams params ret ->
      let tlen = A.length tparams
          plen = A.length params
          h1 = mix h 33
      in if tlen <= 16 && plen <= 16 then
           let h2 = mix (mix h1 tlen) plen
           in if depth < 3 then
                let h3 = if tlen > 0 then hashTParams (depth + 1) 0 (min tlen 16) h2 tparams else h2
                in go (depth + 1) (hashParams (depth + 1) 0 (min plen 16) h3 params) ret
              else h2
         else mix h1 (typePtrHash t)
    Syntax.TEnumMember a k _ _ -> mixStr (mixStr (mix h 34) a) k
    Syntax.TQuery at name parts -> mixStrArr (mixStr (mix (mix h 35) at) name) parts
    _ -> mix (mix h 31) (typePtrHash t)
  hashArgs d i lim h xs
    | i >= lim = h
    | otherwise = case A.index xs i of
        Just a -> hashArgs d (i + 1) lim (go d h a.ty) xs
        Nothing -> h
  hashElems d i lim h xs
    | i >= lim = h
    | otherwise = case A.index xs i of
        Just el -> hashElems d (i + 1) lim (go d h el) xs
        Nothing -> h
  hashEnds tag d h xs =
    let len = A.length xs
        h1 = mix (mix h tag) len
    in if d < 2 && len > 0 then
         let h2 = case A.index xs 0 of
               Just first -> go (d + 1) h1 first
               Nothing -> h1
         in if len > 1 then case A.index xs (len - 1) of
              Just last -> go (d + 1) h2 last
              Nothing -> h2
            else h2
       else h1
  hashFields d i lim h fs
    | i >= lim = h
    | otherwise = case A.index fs i of
        Just f -> hashFields d (i + 1) lim (go d (mixBool (mixStr h f.name) f.optional) f.ty) fs
        Nothing -> h
  hashParams d i lim h ps
    | i >= lim = h
    | otherwise = case A.index ps i of
        Just p -> hashParams d (i + 1) lim (go d (mixBool (mixBool h p.optional) p.rest) p.ty) ps
        Nothing -> h
  hashTParams d i lim h tps
    | i >= lim = h
    | otherwise = case A.index tps i of
        Just tp -> hashTParams d (i + 1) lim (go d (go d (mixStr (mixStr h tp.name) tp.modifier) tp.constraint) tp.defaultType) tps
        Nothing -> h

allZip :: forall a. (a -> a -> Boolean) -> Array a -> Array a -> Boolean
allZip f xs ys =
  let n = A.length xs
  in n == A.length ys && go 0 n
  where
  go i n
    | i >= n = true
    | otherwise = case A.index xs i, A.index ys i of
        Just a, Just b -> f a b && go (i + 1) n
        _, _ -> false

eqStepType :: Syntax.Type -> Syntax.Type -> Boolean
eqStepType = go 0
  where
  eqFieldKind d k1 k2 = case k1, k2 of
    Syntax.NamedKey, Syntax.NamedKey -> true
    Syntax.ReadonlyKey, Syntax.ReadonlyKey -> true
    Syntax.MethodKey, Syntax.MethodKey -> true
    Syntax.CallKey, Syntax.CallKey -> true
    Syntax.ConstructKey, Syntax.ConstructKey -> true
    Syntax.ClassKey, Syntax.ClassKey -> true
    Syntax.ConstructorTypeKey x, Syntax.ConstructorTypeKey y -> x == y
    Syntax.IndexKey r1 t1, Syntax.IndexKey r2 t2 -> r1 == r2 && go (d + 1) t1 t2
    Syntax.ComputedKey r1 t1, Syntax.ComputedKey r2 t2 -> r1 == r2 && go (d + 1) t1 t2
    Syntax.ComputedMethod t1, Syntax.ComputedMethod t2 -> go (d + 1) t1 t2
    Syntax.AccessorKey a1, Syntax.AccessorKey a2 ->
      a1.getter == a2.getter && a1.otherAt == a2.otherAt && go (d + 1) a1.key a2.key && go (d + 1) a1.write a2.write
    Syntax.ClassProperty o1 a1 p1, Syntax.ClassProperty o2 a2 p2 ->
      o1 == o2 && a1 == a2 && p1.declaredBy == p2.declaredBy && p1.readonly == p2.readonly
        && p1.method == p2.method && p1.bivariant == p2.bivariant && p1.accessor == p2.accessor
        && p1.abstract == p2.abstract && p1.isStatic == p2.isStatic && p1.writeAccess == p2.writeAccess
        && go (d + 1) p1.write p2.write
    _, _ -> false
  go depth a b
    | sameTypeRef a b = true
    | depth >= 12 = false
    | otherwise = case a, b of
        Syntax.TInfer, Syntax.TInfer -> true
        Syntax.TAny, Syntax.TAny -> true
        Syntax.TUnknown, Syntax.TUnknown -> true
        Syntax.TNonNullUnknown, Syntax.TNonNullUnknown -> true
        Syntax.TNever, Syntax.TNever -> true
        Syntax.TVoid, Syntax.TVoid -> true
        Syntax.TString, Syntax.TString -> true
        Syntax.TNonPrimitive, Syntax.TNonPrimitive -> true
        Syntax.TSymbol, Syntax.TSymbol -> true
        Syntax.TNumber, Syntax.TNumber -> true
        Syntax.TBigInt, Syntax.TBigInt -> true
        Syntax.TBoolean, Syntax.TBoolean -> true
        Syntax.TNull, Syntax.TNull -> true
        Syntax.TUndefined, Syntax.TUndefined -> true
        Syntax.TTupleOverflow, Syntax.TTupleOverflow -> true
        Syntax.TNamed a1 n1 xs, Syntax.TNamed a2 n2 ys ->
          (a1 == -2) == (a2 == -2) && n1 == n2 && allZip (\p q -> go (depth + 1) p.ty q.ty) xs ys
        Syntax.TLiteral r1 t1, Syntax.TLiteral r2 t2 ->
          r1 == r2 && go (depth + 1) t1 t2
        Syntax.TArray t1, Syntax.TArray t2 -> go (depth + 1) t1 t2
        Syntax.TReadonlyArray t1, Syntax.TReadonlyArray t2 -> go (depth + 1) t1 t2
        Syntax.TTuple i1 xs, Syntax.TTuple i2 ys ->
          i1.readonly == i2.readonly && A.null i1.starts && A.null i2.starts && allZip (go (depth + 1)) xs ys
        Syntax.TSlot _ l1 o1 r1 t1, Syntax.TSlot _ l2 o2 r2 t2 ->
          l1 == l2 && o1 == o2 && r1 == r2 && go (depth + 1) t1 t2
        Syntax.TUnion xs, Syntax.TUnion ys -> allZip (go (depth + 1)) xs ys
        Syntax.TIntersection xs, Syntax.TIntersection ys -> allZip (go (depth + 1)) xs ys
        Syntax.TKeyOf t1, Syntax.TKeyOf t2 -> go (depth + 1) t1 t2
        Syntax.TIndexed _ o1 k1, Syntax.TIndexed _ o2 k2 -> go (depth + 1) o1 o2 && go (depth + 1) k1 k2
        Syntax.TInference a1 n1 t1, Syntax.TInference a2 n2 t2 -> a1 == a2 && n1 == n2 && go (depth + 1) t1 t2
        Syntax.TUnique a1 n1, Syntax.TUnique a2 n2 -> a1 == a2 && n1 == n2
        Syntax.TConditional b1 p1 c1 y1 n1, Syntax.TConditional b2 p2 c2 y2 n2 ->
          b1 == b2 && go (depth + 1) p1 p2 && go (depth + 1) c1 c2 && go (depth + 1) y1 y2 && go (depth + 1) n1 n2
        Syntax.TMapped m1, Syntax.TMapped m2 ->
          m1.name == m2.name && m1.optional == m2.optional && m1.readonly == m2.readonly
            && go (depth + 1) m1.keys m2.keys && go (depth + 1) m1.rename m2.rename && go (depth + 1) m1.value m2.value
        Syntax.TInstantiation t1 xs, Syntax.TInstantiation t2 ys ->
          go (depth + 1) t1 t2 && allZip (\p q -> go (depth + 1) p.ty q.ty) xs ys
        Syntax.TObject f1, Syntax.TObject f2 ->
          let l1 = A.length f1
          in l1 == A.length f2 && (l1 == 0 || (l1 <= 64 && allZip (\p q ->
               p.optional == q.optional && p.numeric == q.numeric && p.name == q.name
                 && eqFieldKind depth p.kind q.kind && go (depth + 1) p.ty q.ty) f1 f2))
        Syntax.TFunction tp1 ps1 r1, Syntax.TFunction tp2 ps2 r2 ->
          let tl1 = A.length tp1
              pl1 = A.length ps1
          in tl1 == A.length tp2 && tl1 <= 16 && pl1 == A.length ps2 && pl1 <= 16
               && go (depth + 1) r1 r2
               && (tl1 == 0 || allZip (\p q ->
                    p.name == q.name && p.modifier == q.modifier
                      && go (depth + 1) p.constraint q.constraint
                      && go (depth + 1) p.defaultType q.defaultType) tp1 tp2)
               && allZip (\p q ->
                    p.optional == q.optional && p.rest == q.rest && p.name == q.name
                      && isNothing p.pattern && isNothing q.pattern && go (depth + 1) p.ty q.ty) ps1 ps2
        Syntax.TEnumMember a1 k1 _ _, Syntax.TEnumMember a2 k2 _ _ -> a1 == a2 && k1 == k2
        Syntax.TQuery a1 n1 p1, Syntax.TQuery a2 n2 p2 -> a1 == a2 && n1 == n2 && allZip eq p1 p2
        _, _ -> false

reuseResolution :: forall d.
  Map.Map String d ->
  Syntax.Type ->
  (Map.Map String d -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseResolution defs input compute =
  reuseResolutionImpl defs input hashStepType eqStepType compute

reuseMemberResolution :: forall d.
  Int ->
  Map.Map String d ->
  String ->
  Syntax.Type ->
  (Map.Map String d -> String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseMemberResolution site defs name input compute =
  reuseMemberResolutionImpl site defs name input hashStepType eqStepType compute

reuseStep :: forall d.
  Int ->
  Map.Map String d ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseStep site defs flags path input compute =
  reuseStepImpl site defs flags path input hashStepType eqStepType compute

reuseExpansion :: forall d.
  Map.Map String d ->
  String ->
  ComparisonInput ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> ComparisonInput -> Syntax.Type) ->
  Syntax.Type
reuseExpansion defs tag input@(ComparisonInput matching depth path ty) sameTy compute =
  reuseExpansionImpl defs tag input matching depth path ty hashComparisonType sameTy compute

reuseComparison :: forall d.
  Int ->
  Map.Map String d ->
  Syntax.Type ->
  ComparisonInput ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String d -> Syntax.Type -> ComparisonInput -> Boolean) ->
  Boolean
reuseComparison site defs subject input@(ComparisonInput matching depth path ty) sameTy compare =
  reuseComparisonImpl site defs subject input matching depth path ty hashStepType eqStepType hashComparisonType sameTy compare

reuseRelation :: forall r d.
  Map.Map String d ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  r ->
  (r -> Map.Map String d -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseRelation defs flags src dst resolve compute =
  reuseRelationImpl defs flags src dst (isCompoundType src || isCompoundType dst) resolve hashStepType eqStepType compute

reuseSubRelation :: forall r d.
  Map.Map String d ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  r ->
  (Unit -> Boolean) ->
  Boolean
reuseSubRelation defs flags src dst _resolve compute =
  reuseSubRelationImpl defs flags src dst (isCompoundType src || isCompoundType dst) hashStepType eqStepType compute

reuseScopedRelation :: forall d.
  Map.Map String d ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseScopedRelation defs flags path src dst compute =
  reuseScopedRelationImpl defs flags path src dst (isCompoundType src || isCompoundType dst) hashStepType eqStepType compute

reuseSubScopedRelation :: forall d.
  Map.Map String d ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) ->
  (Unit -> Boolean) ->
  Boolean
reuseSubScopedRelation defs flags path src dst _evalFn compute =
  reuseSubScopedRelationImpl defs flags path src dst (isCompoundType src || isCompoundType dst) hashStepType eqStepType compute
