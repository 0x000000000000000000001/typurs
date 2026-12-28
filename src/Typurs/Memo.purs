module Typurs.Memo
  ( ComparisonInput(..)
  , MemoSnapshot
  , captureMemoSnapshot
  , withMemoSnapshot
  , withFileMemo
  , sameTypeRef
  , sameDefRef
  , hashStr
  , reuseTypeFlag
  , reuseTypeValue
  , reuseTypeValueAt
  , reuseMapKeyObserved
  , withTypeMemo
  , memoTypeInScope
  , markAssumed
  , markAssumedAt
  , markAliasCheck
  , markNearLimit
  , lookupDef
  , lookupDefPeek
  , lookupDefPeekMiss
  , memberDef
  , observeDefDeps
  , withDagDefs
  , publishDagDefs
  , lookupDagDef
  , lookupDagMembers
  , reuseResolution
  , reuseResolutionWith
  , reuseMemberResolution
  , reuseMemberResolutionWith
  , reuseMemberResolutionWithR
  , reuseStep
  , reuseStepWith
  , reuseExpansion
  , reuseExpansionWith
  , reuseComparison
  , reuseRelation
  , reuseRelationWith
  , reuseSubRelation
  , reuseSubRelationWith
  , reuseScopedRelation
  , reuseScopedRelationWith
  , reuseSubScopedRelation
  , reuseSubScopedRelationWith
  , clearResolutions
  , trimFileMemo
  , reportVerified
  ) where

import Prelude
import Data.Array as A
import Data.Int.Bits (xor)
import Data.Map as Map
import Data.Maybe (Maybe(..), isNothing)
import Data.Tuple (Tuple, fst, snd)
import Effect (Effect)
import Typurs.Syntax (Definition, FieldKind(..), Type(..)) as Syntax

-- Constant-time reference equality on immutable syntax types and definitions.
-- Always safe to return false on backends without pointer identity.
foreign import sameTypeRef :: Syntax.Type -> Syntax.Type -> Boolean
foreign import sameDefRef :: Syntax.Definition -> Syntax.Definition -> Boolean

foreign import typePtrHash :: Syntax.Type -> Int
foreign import hashStr :: String -> Int

-- Memoize a pure boolean predicate of one immutable Type root by pointer identity.
foreign import reuseTypeFlag :: Int -> Syntax.Type -> (Syntax.Type -> Boolean) -> Boolean

-- Memoize a pure derived value of one immutable Type root by pointer identity.
foreign import reuseTypeValue :: forall a. Syntax.Type -> (Syntax.Type -> a) -> a
foreign import reuseTypeValueAt :: forall a. Int -> Syntax.Type -> (Syntax.Type -> a) -> a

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

-- Record an observed definition-map lookup for sound cross-scope memo reuse.
data DefProbe
  = DefMiss
  | DefNone
  | DefSome Syntax.Definition

-- Pure identity on non-memoizing hosts.
foreign import markDefMissing :: forall a. Map.Map String Syntax.Definition -> String -> a -> a
foreign import markDefFoundWith :: forall a. Map.Map String Syntax.Definition -> String -> Syntax.Definition -> a -> a
foreign import markDefFoundProbe :: Map.Map String Syntax.Definition -> String -> Syntax.Definition -> DefProbe -> Maybe Syntax.Definition -> Maybe Syntax.Definition
foreign import markDefPeekMissing :: Map.Map String Syntax.Definition -> String -> Maybe Syntax.Definition -> Maybe Syntax.Definition
foreign import markDefPeekFoundProbe :: Map.Map String Syntax.Definition -> String -> Syntax.Definition -> DefProbe -> Maybe Syntax.Definition -> Maybe Syntax.Definition
foreign import markDefPeekMissingBool :: Map.Map String Syntax.Definition -> String -> Boolean
foreign import markDefPeekFoundBool :: Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean
foreign import withDagDefs :: forall a. Effect a -> Effect a
foreign import publishDagDefsImpl :: forall a. (a -> String) -> (a -> Syntax.Definition) -> Array a -> Effect Unit
foreign import lookupDagDefImpl :: forall r. r -> (Syntax.Definition -> r) -> String -> r
foreign import lookupDagMembersImpl :: forall r. (String -> Syntax.Definition -> r) -> String -> Array r
foreign import lookupDefProbe :: DefProbe -> DefProbe -> Map.Map String Syntax.Definition -> String -> DefProbe
foreign import isObservingDefs :: Int -> Boolean
foreign import observeDefKeyHit :: Map.Map String Syntax.Definition -> String -> Boolean
foreign import lookupDefPeekProbe :: DefProbe -> DefProbe -> Map.Map String Syntax.Definition -> String -> DefProbe
foreign import memberDefProbe :: Map.Map String Syntax.Definition -> String -> Int

publishDagDefs :: Array (Tuple String Syntax.Definition) -> Effect Unit
publishDagDefs = publishDagDefsImpl fst snd

lookupDagDef :: String -> Maybe Syntax.Definition
lookupDagDef k = lookupDagDefImpl Nothing Just k

lookupDagMembers :: forall r. (String -> Syntax.Definition -> r) -> String -> Array r
lookupDagMembers = lookupDagMembersImpl

lookupDefMiss :: Map.Map String Syntax.Definition -> String -> Maybe Syntax.Definition
lookupDefMiss defs k = case Map.lookup k defs of
  Just v -> markDefFoundProbe defs k v (DefSome v) (Just v)
  Nothing -> case lookupDagDef k of
    Just v -> markDefFoundProbe defs k v (DefSome v) (Just v)
    Nothing -> markDefMissing defs k Nothing

lookupDefPeekMiss :: Map.Map String Syntax.Definition -> String -> Maybe Syntax.Definition
lookupDefPeekMiss defs k = case Map.lookup k defs of
  Just v -> markDefPeekFoundProbe defs k v (DefSome v) (Just v)
  Nothing -> case lookupDagDef k of
    Just v -> markDefPeekFoundProbe defs k v (DefSome v) (Just v)
    Nothing -> markDefPeekMissing defs k Nothing

memberDefMiss :: Map.Map String Syntax.Definition -> String -> Boolean
memberDefMiss defs k = case Map.lookup k defs of
  Just v -> markDefFoundWith defs k v true
  Nothing -> case lookupDagDef k of
    Just v -> markDefFoundWith defs k v true
    Nothing -> markDefMissing defs k false

observeDefKeyMiss :: forall a. Map.Map String Syntax.Definition -> String -> a -> a
observeDefKeyMiss defs k acc = case Map.lookup k defs of
  Just v -> markDefFoundWith defs k v acc
  Nothing -> case lookupDagDef k of
    Just v -> markDefFoundWith defs k v acc
    Nothing -> markDefMissing defs k acc

lookupDef :: String -> Map.Map String Syntax.Definition -> Maybe Syntax.Definition
lookupDef k defs = case lookupDefProbe DefMiss DefNone defs k of
  DefSome v -> Just v
  DefNone -> Nothing
  DefMiss -> lookupDefMiss defs k

lookupDefPeek :: String -> Map.Map String Syntax.Definition -> Maybe Syntax.Definition
lookupDefPeek k defs = case lookupDefPeekProbe DefMiss DefNone defs k of
  DefSome v -> Just v
  DefNone -> Nothing
  DefMiss -> lookupDefPeekMiss defs k

memberDef :: String -> Map.Map String Syntax.Definition -> Boolean
memberDef k defs =
  let res = memberDefProbe defs k
  in if res >= 0 then res /= 0 else memberDefMiss defs k

observeDefDeps :: forall a. Map.Map String Syntax.Definition -> Array String -> a -> a
observeDefDeps defs deps out
  | not (isObservingDefs 0) = out
  | otherwise = go 0 out
  where
  n = A.length deps
  go i acc
    | i >= n = acc
    | otherwise = case A.index deps i of
        Nothing -> acc
        Just k ->
          if observeDefKeyHit defs k then go (i + 1) acc
          else go (i + 1) (observeDefKeyMiss defs k acc)

matchDefMissing :: Map.Map String Syntax.Definition -> String -> Boolean
matchDefMissing defs k = case Map.lookup k defs of
  Just v -> markDefPeekFoundBool defs k v
  Nothing -> case lookupDagDef k of
    Just v -> markDefPeekFoundBool defs k v
    Nothing -> markDefPeekMissingBool defs k

noDefPresent :: Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean
noDefPresent _ _ _ = false

noSameDef :: Syntax.Definition -> Syntax.Definition -> Boolean
noSameDef _ _ = false

-- Conditional type expansion depends on the active alias path and the
-- remaining depth budget. The subject and definition map are separate
-- immutable roots, so the native cache can hold them by pointer identity.
data ComparisonInput = ComparisonInput Boolean Int (Array String) Syntax.Type

foreign import reuseResolutionImpl ::
  Boolean ->
  Map.Map String Syntax.Definition ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (Map.Map String Syntax.Definition -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type

foreign import reuseMemberResolutionImpl :: forall r.
  Boolean ->
  Int ->
  Map.Map String Syntax.Definition ->
  String ->
  Syntax.Type ->
  r ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (r -> Map.Map String Syntax.Definition -> String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type

foreign import reuseStepImpl ::
  Boolean ->
  Int ->
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (Map.Map String Syntax.Definition -> Int -> Array String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type

foreign import reuseExpansionImpl :: forall i.
  Boolean ->
  Map.Map String Syntax.Definition ->
  String ->
  i ->
  Boolean ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (Map.Map String Syntax.Definition -> i -> Syntax.Type) ->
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

foreign import reuseRelationImpl :: forall r.
  Boolean ->
  Map.Map String Syntax.Definition ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  r ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (r -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean

foreign import reuseSubRelationImpl :: forall r p.
  Boolean ->
  Map.Map String Syntax.Definition ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  r ->
  p ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (r -> p -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean

foreign import reuseScopedRelationImpl ::
  Boolean ->
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (Map.Map String Syntax.Definition -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean

foreign import reuseSubScopedRelationImpl :: forall p r s.
  Boolean ->
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  Boolean ->
  p ->
  r ->
  s ->
  (Syntax.Type -> Int) ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  (p -> r -> s -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean

foreign import clearResolutions :: Effect Unit
foreign import trimFileMemo :: Effect Unit
foreign import reportVerified :: Effect Unit

-- Immutable snapshot of the calling worker's memo tables, shared lock-free
-- with forked side tasks that check bodies against the same definitions map.
foreign import data MemoSnapshot :: Type
foreign import captureMemoSnapshot :: Int -> MemoSnapshot
foreign import withMemoSnapshot :: forall a. MemoSnapshot -> (Unit -> a) -> a
foreign import withFileMemo :: forall a. (Unit -> a) -> a

-- Shallow structural hashing and equality for immutable syntax types, used by
-- the native memo tables on pointer-identity misses.

mix :: Int -> Int -> Int
mix h v = (h * 2097143) `xor` v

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

isCacheablePair :: Syntax.Type -> Syntax.Type -> Boolean
isCacheablePair src dst = isCompoundType src || isCompoundType dst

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
      in if len > 0 && len <= 16 && depth < 3 then
           let h2 = hashFields (depth + 1) 0 (min len 4) h1 fields
           in if len > 4 then case A.index fields (len - 1) of
                Just lf -> go (depth + 1) (mixBool (mixStr h2 lf.name) lf.optional) lf.ty
                Nothing -> h2
              else h2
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
    in if d < 3 && len > 0 then
         let h2 = case A.index xs 0 of
               Just first -> go (d + 1) h1 first
               Nothing -> h1
             h3 = if len > 2 then case A.index xs (len / 2) of
                    Just mid -> go (d + 1) h2 mid
                    Nothing -> h2
                  else h2
         in if len > 1 then case A.index xs (len - 1) of
              Just last -> go (d + 1) h3 last
              Nothing -> h3
            else h3
       else h1
  hashFields d i lim h fs
    | i >= lim = h
    | otherwise = case A.index fs i of
        Just f ->
          let k = f.kind
          in hashFields d (i + 1) lim (go d (mix (mixBool (mixStr h f.name) f.optional) (fieldKindTag k)) f.ty) fs
        Nothing -> h

fieldKindTag :: Syntax.FieldKind -> Int
fieldKindTag = case _ of
  Syntax.NamedKey -> 1
  Syntax.ReadonlyKey -> 2
  Syntax.MethodKey -> 3
  Syntax.CallKey -> 4
  Syntax.MergedCallKey _ -> 5
  Syntax.ConstructKey -> 6
  Syntax.ClassKey -> 7
  Syntax.ConstructorTypeKey _ -> 8
  Syntax.IndexKey r _ -> if r then 9 else 10
  Syntax.ComputedKey r _ -> if r then 11 else 12
  Syntax.ComputedMethod _ -> 13
  Syntax.AccessorKey a -> if a.getter then 14 else 15
  Syntax.ClassProperty _ _ p -> if p.readonly then 16 else 17
  Syntax.ClassConstructor _ -> 18
  Syntax.AbstractClass _ _ -> 19

hashStepType :: Syntax.Type -> Int
hashStepType ty = go 0 (-2128831035) ty
  where
  go depth h t = case t of
    Syntax.TNamed at name args ->
      let len = A.length args
          h1 = mix (mixStr (mixBool (mix h 16) (at == -2)) name) len
      in if depth < 3 && len > 0 then hashArgs (depth + 1) 0 (min len 16) h1 args else h1
    Syntax.TObject fields ->
      let len = A.length fields
          h1 = mix (mix h 32) len
      in if len == 0 then h1
         else if len <= 64 then
           if depth < 3 then
             let h2 = hashFields (depth + 1) 0 (min len 8) h1 fields
                 h3 = if len > 9 then case A.index fields (len / 2) of
                        Just mf -> go (depth + 1) (mixBool (mixStr h2 mf.name) mf.optional) mf.ty
                        Nothing -> h2
                      else h2
             in if len > 8 then case A.index fields (len - 1) of
                  Just lf -> go (depth + 1) (mixBool (mixStr h3 lf.name) lf.optional) lf.ty
                  Nothing -> h3
                else h3
           else h1
         else mix h1 (typePtrHash t)
    Syntax.TUnion elems -> hashEnds 22 depth h elems
    Syntax.TIntersection elems -> hashEnds 23 depth h elems
    Syntax.TFunction tparams params ret ->
      let tlen = A.length tparams
          plen = A.length params
          h1 = mix h 33
      in if tlen <= 16 && plen <= 16 then
           let h2 = mix (mix h1 tlen) plen
           in if depth < 3 then
                let h3 = if tlen > 0 then hashTParams (depth + 1) 0 tlen h2 tparams else h2
                in go (depth + 1) (hashParams (depth + 1) 0 plen h3 params) ret
              else h2
         else mix h1 (typePtrHash t)
    Syntax.TLiteral raw inner ->
      let h1 = mixStr (mix h 17) raw
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TArray inner ->
      let h1 = mix h 18
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TReadonlyArray inner ->
      let h1 = mix h 19
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TIndexed _ obj key ->
      let h1 = mix h 25
      in if depth < 3 then go (depth + 1) (go (depth + 1) h1 obj) key else h1
    Syntax.TConditional binder probe bound yes no ->
      let h1 = mixStr (mix h 28) binder
      in if depth < 3 then go (depth + 1) (go (depth + 1) (go (depth + 1) (go (depth + 1) h1 probe) bound) yes) no else h1
    Syntax.TMapped m ->
      let h1 = mixStr (mixStr (mixStr (mix h 29) m.name) m.optional) m.readonly
      in if depth < 3 then go (depth + 1) (go (depth + 1) (go (depth + 1) h1 m.keys) m.rename) m.value else h1
    Syntax.TTuple info elems ->
      let len = A.length elems
          h1 = mix (mixBool (mix h 20) info.readonly) len
      in if depth < 3 && len > 0 then hashElems (depth + 1) 0 (min len 8) h1 elems else h1
    Syntax.TString -> mix h 6
    Syntax.TNumber -> mix h 9
    Syntax.TBoolean -> mix h 11
    Syntax.TUndefined -> mix h 13
    Syntax.TNull -> mix h 12
    Syntax.TVoid -> mix h 5
    Syntax.TAny -> mix h 1
    Syntax.TUnknown -> mix h 2
    Syntax.TNever -> mix h 4
    Syntax.TKeyOf inner ->
      let h1 = mix h 24
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TQuery at name parts -> mixStrArr (mixStr (mix (mix h 35) at) name) parts
    Syntax.TEnumMember a k _ _ -> mixStr (mixStr (mix h 34) a) k
    Syntax.TSlot _ label opt rest inner ->
      let h1 = mixBool (mixBool (mixStr (mix h 21) label) opt) rest
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TInstantiation target args ->
      let len = A.length args
          h1 = mix (mix h 30) len
      in if depth < 3 then
           let h2 = go (depth + 1) h1 target
           in if len > 0 then hashArgs (depth + 1) 0 (min len 16) h2 args else h2
         else h1
    Syntax.TInference at name inner ->
      let h1 = mixStr (mix (mix h 26) at) name
      in if depth < 3 then go (depth + 1) h1 inner else h1
    Syntax.TUnique at name -> mixStr (mix (mix h 27) at) name
    Syntax.TInfer -> mix h 0
    Syntax.TNonNullUnknown -> mix h 3
    Syntax.TNonPrimitive -> mix h 7
    Syntax.TSymbol -> mix h 8
    Syntax.TBigInt -> mix h 10
    Syntax.TTupleOverflow -> mix h 14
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
    in if d < 3 && len > 0 then
         let h2 = case A.index xs 0 of
               Just first -> go (d + 1) h1 first
               Nothing -> h1
             h3 = if len > 2 then case A.index xs (len / 2) of
                    Just mid -> go (d + 1) h2 mid
                    Nothing -> h2
                  else h2
         in if len > 1 then case A.index xs (len - 1) of
              Just last -> go (d + 1) h3 last
              Nothing -> h3
            else h3
       else h1
  hashFields d i lim h fs
    | i >= lim = h
    | otherwise = case A.index fs i of
        Just f ->
          let k = f.kind
          in hashFields d (i + 1) lim (go d (mix (mixBool (mixStr h f.name) f.optional) (fieldKindTag k)) f.ty) fs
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

eqStepType :: Syntax.Type -> Syntax.Type -> Boolean
eqStepType a b = go 64 0 a b >= 0
  where
  eqStrings i n xs ys
    | i >= n = true
    | otherwise = case A.index xs i, A.index ys i of
        Just x, Just y -> if x == y then eqStrings (i + 1) n xs ys else false
        _, _ -> false
  eqTypes bud d i n xs ys
    | bud < 0 || i >= n = bud
    | otherwise = case A.index xs i, A.index ys i of
        Just x, Just y -> eqTypes (go bud d x y) d (i + 1) n xs ys
        _, _ -> -1
  eqArgs bud d i n xs ys
    | bud < 0 || i >= n = bud
    | otherwise = case A.index xs i, A.index ys i of
        Just x, Just y -> eqArgs (go bud d x.ty y.ty) d (i + 1) n xs ys
        _, _ -> -1
  eqTParams bud d i n xs ys
    | bud < 0 || i >= n = bud
    | otherwise = case A.index xs i, A.index ys i of
        Just p, Just q | p.name == q.name && p.modifier == q.modifier ->
          let b1 = go bud d p.constraint q.constraint
          in eqTParams (if b1 < 0 then -1 else go b1 d p.defaultType q.defaultType) d (i + 1) n xs ys
        _, _ -> -1
  eqParams bud d i n xs ys
    | bud < 0 || i >= n = bud
    | otherwise = case A.index xs i, A.index ys i of
        Just p, Just q | p.optional == q.optional && p.rest == q.rest && p.name == q.name
            && isNothing p.pattern && isNothing q.pattern ->
          eqParams (go bud d p.ty q.ty) d (i + 1) n xs ys
        _, _ -> -1
  eqFieldHeader p q = p.optional == q.optional && p.numeric == q.numeric && p.name == q.name
  eqFields bud d i n xs ys
    | bud < 0 || i >= n = bud
    | otherwise = case A.index xs i, A.index ys i of
        Just p, Just q | eqFieldHeader p q ->
          let b1 = eqFieldKind bud d p.kind q.kind
          in eqFields (if b1 < 0 then -1 else go b1 (d + 1) p.ty q.ty) d (i + 1) n xs ys
        _, _ -> -1
  eqFieldKind bud d k1 k2 = case k1, k2 of
    Syntax.NamedKey, Syntax.NamedKey -> bud
    Syntax.ReadonlyKey, Syntax.ReadonlyKey -> bud
    Syntax.MethodKey, Syntax.MethodKey -> bud
    Syntax.CallKey, Syntax.CallKey -> bud
    Syntax.MergedCallKey x, Syntax.MergedCallKey y -> if x == y then bud else -1
    Syntax.ConstructKey, Syntax.ConstructKey -> bud
    Syntax.ClassKey, Syntax.ClassKey -> bud
    Syntax.ConstructorTypeKey x, Syntax.ConstructorTypeKey y -> if x == y then bud else -1
    Syntax.IndexKey r1 t1, Syntax.IndexKey r2 t2 -> if r1 == r2 then go bud (d + 1) t1 t2 else -1
    Syntax.ComputedKey r1 t1, Syntax.ComputedKey r2 t2 -> if r1 == r2 then go bud (d + 1) t1 t2 else -1
    Syntax.ComputedMethod t1, Syntax.ComputedMethod t2 -> go bud (d + 1) t1 t2
    Syntax.AccessorKey a1, Syntax.AccessorKey a2 ->
      if a1.getter == a2.getter && a1.otherAt == a2.otherAt then
        let b1 = go bud (d + 1) a1.key a2.key
        in if b1 < 0 then -1 else go b1 (d + 1) a1.write a2.write
      else -1
    Syntax.ClassProperty o1 a1 p1, Syntax.ClassProperty o2 a2 p2 ->
      if o1 == o2 && a1 == a2 && p1.declaredBy == p2.declaredBy && p1.readonly == p2.readonly
         && p1.method == p2.method && p1.bivariant == p2.bivariant && p1.accessor == p2.accessor
         && p1.abstract == p2.abstract && p1.isStatic == p2.isStatic && p1.writeAccess == p2.writeAccess
      then go bud (d + 1) p1.write p2.write
      else -1
    Syntax.ClassConstructor a1, Syntax.ClassConstructor a2 -> if a1 == a2 then bud else -1
    Syntax.AbstractClass a1 ms1, Syntax.AbstractClass a2 ms2 ->
      let n = A.length ms1
      in if a1 == a2 && n == A.length ms2 && (n == 0 || eqStrings 0 n ms1 ms2) then bud else -1
    _, _ -> -1
  go bud depth x y
    | sameTypeRef x y = bud
    | bud <= 0 || depth >= 12 = -1
    | otherwise =
        let rem = bud - 1
            nd = depth + 1
        in case x, y of
        Syntax.TNamed a1 n1 xs, Syntax.TNamed a2 n2 ys ->
          let n = A.length xs
          in if (a1 == -2) == (a2 == -2) && n == A.length ys && n1 == n2
             then (if n == 0 then rem else eqArgs rem nd 0 n xs ys) else -1
        Syntax.TObject f1, Syntax.TObject f2 ->
          let l1 = A.length f1
          in if l1 /= A.length f2 then -1
             else if l1 == 0 then rem
             else if l1 <= 64 then
               let lastOk = if l1 <= 1 then true else case A.index f1 (l1 - 1), A.index f2 (l1 - 1) of
                     Just p, Just q -> eqFieldHeader p q
                     _, _ -> false
               in if lastOk then eqFields rem depth 0 l1 f1 f2 else -1
             else -1
        Syntax.TUnion xs, Syntax.TUnion ys ->
          let n = A.length xs
          in if n == A.length ys then (if n == 0 then rem else eqTypes rem nd 0 n xs ys) else -1
        Syntax.TIntersection xs, Syntax.TIntersection ys ->
          let n = A.length xs
          in if n == A.length ys then (if n == 0 then rem else eqTypes rem nd 0 n xs ys) else -1
        Syntax.TFunction tp1 ps1 r1, Syntax.TFunction tp2 ps2 r2 ->
          let tl1 = A.length tp1
              pl1 = A.length ps1
          in if tl1 /= A.length tp2 || tl1 > 16 || pl1 /= A.length ps2 || pl1 > 16 then -1
             else let b1' = go rem nd r1 r2
                      b2' = if b1' < 0 || tl1 == 0 then b1' else eqTParams b1' nd 0 tl1 tp1 tp2
                  in if b2' < 0 then -1 else eqParams b2' nd 0 pl1 ps1 ps2
        Syntax.TLiteral r1 t1, Syntax.TLiteral r2 t2 ->
          if r1 == r2 then go rem nd t1 t2 else -1
        Syntax.TArray t1, Syntax.TArray t2 -> go rem nd t1 t2
        Syntax.TReadonlyArray t1, Syntax.TReadonlyArray t2 -> go rem nd t1 t2
        Syntax.TIndexed _ o1 k1, Syntax.TIndexed _ o2 k2 ->
          let b1 = go rem nd o1 o2
          in if b1 < 0 then -1 else go b1 nd k1 k2
        Syntax.TConditional b1 p1 c1 y1 n1, Syntax.TConditional b2 p2 c2 y2 n2 ->
          if b1 /= b2 then -1
          else let b1' = go rem nd p1 p2
                   b2' = if b1' < 0 then -1 else go b1' nd c1 c2
                   b3' = if b2' < 0 then -1 else go b2' nd y1 y2
               in if b3' < 0 then -1 else go b3' nd n1 n2
        Syntax.TMapped m1, Syntax.TMapped m2 ->
          if m1.name /= m2.name || m1.optional /= m2.optional || m1.readonly /= m2.readonly then -1
          else let b1' = go rem nd m1.keys m2.keys
                   b2' = if b1' < 0 then -1 else go b1' nd m1.rename m2.rename
               in if b2' < 0 then -1 else go b2' nd m1.value m2.value
        Syntax.TTuple i1 xs, Syntax.TTuple i2 ys ->
          let n = A.length xs
          in if i1.readonly == i2.readonly && n == A.length ys && A.null i1.starts && A.null i2.starts
             then (if n == 0 then rem else eqTypes rem nd 0 n xs ys) else -1
        Syntax.TString, Syntax.TString -> rem
        Syntax.TNumber, Syntax.TNumber -> rem
        Syntax.TBoolean, Syntax.TBoolean -> rem
        Syntax.TUndefined, Syntax.TUndefined -> rem
        Syntax.TNull, Syntax.TNull -> rem
        Syntax.TVoid, Syntax.TVoid -> rem
        Syntax.TAny, Syntax.TAny -> rem
        Syntax.TUnknown, Syntax.TUnknown -> rem
        Syntax.TNever, Syntax.TNever -> rem
        Syntax.TKeyOf t1, Syntax.TKeyOf t2 -> go rem nd t1 t2
        Syntax.TQuery a1 n1 p1, Syntax.TQuery a2 n2 p2 ->
          let n = A.length p1
          in if a1 == a2 && n == A.length p2 && n1 == n2 && (n == 0 || eqStrings 0 n p1 p2) then rem else -1
        Syntax.TEnumMember a1 k1 _ _, Syntax.TEnumMember a2 k2 _ _ -> if a1 == a2 && k1 == k2 then rem else -1
        Syntax.TSlot _ l1 o1 r1 t1, Syntax.TSlot _ l2 o2 r2 t2 ->
          if o1 == o2 && r1 == r2 && l1 == l2 then go rem nd t1 t2 else -1
        Syntax.TInstantiation t1 xs, Syntax.TInstantiation t2 ys ->
          let n = A.length xs
          in if n /= A.length ys then -1
             else let b1' = go rem nd t1 t2
                  in if b1' < 0 then -1 else eqArgs b1' nd 0 n xs ys
        Syntax.TInference a1 n1 t1, Syntax.TInference a2 n2 t2 ->
          if a1 == a2 && n1 == n2 then go rem nd t1 t2 else -1
        Syntax.TUnique a1 n1, Syntax.TUnique a2 n2 -> if a1 == a2 && n1 == n2 then rem else -1
        Syntax.TInfer, Syntax.TInfer -> rem
        Syntax.TNonNullUnknown, Syntax.TNonNullUnknown -> rem
        Syntax.TNonPrimitive, Syntax.TNonPrimitive -> rem
        Syntax.TSymbol, Syntax.TSymbol -> rem
        Syntax.TBigInt, Syntax.TBigInt -> rem
        Syntax.TTupleOverflow, Syntax.TTupleOverflow -> rem
        _, _ -> -1

reuseResolutionWith ::
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Map.Map String Syntax.Definition ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseResolutionWith verifyEq matchPresent sameDef defs input compute =
  reuseResolutionImpl true defs input hashStepType eqStepType verifyEq matchDefMissing matchPresent sameDef compute

reuseResolution ::
  Map.Map String Syntax.Definition ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseResolution defs input compute =
  reuseResolutionImpl false defs input hashStepType eqStepType eqStepType matchDefMissing noDefPresent noSameDef compute

applyMemRes ::
  (Map.Map String Syntax.Definition -> String -> Syntax.Type -> Syntax.Type) ->
  Map.Map String Syntax.Definition ->
  String ->
  Syntax.Type ->
  Syntax.Type
applyMemRes f d n t = f d n t

reuseMemberResolutionWithR :: forall r.
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Int ->
  Map.Map String Syntax.Definition ->
  String ->
  Syntax.Type ->
  r ->
  (r -> Map.Map String Syntax.Definition -> String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseMemberResolutionWithR verifyEq matchPresent sameDef site defs name input r compute =
  reuseMemberResolutionImpl true site defs name input r hashStepType eqStepType verifyEq matchDefMissing matchPresent sameDef compute

reuseMemberResolutionWith ::
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Int ->
  Map.Map String Syntax.Definition ->
  String ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseMemberResolutionWith verifyEq matchPresent sameDef site defs name input compute =
  reuseMemberResolutionImpl true site defs name input compute hashStepType eqStepType verifyEq matchDefMissing matchPresent sameDef applyMemRes

reuseMemberResolution ::
  Int ->
  Map.Map String Syntax.Definition ->
  String ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseMemberResolution site defs name input compute =
  reuseMemberResolutionImpl false site defs name input compute hashStepType eqStepType eqStepType matchDefMissing noDefPresent noSameDef applyMemRes

reuseStepWith ::
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Int ->
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> Int -> Array String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseStepWith verifyEq matchPresent sameDef site defs flags path input compute =
  reuseStepImpl true site defs flags path input hashStepType eqStepType verifyEq matchDefMissing matchPresent sameDef compute

reuseStep ::
  Int ->
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> Int -> Array String -> Syntax.Type -> Syntax.Type) ->
  Syntax.Type
reuseStep site defs flags path input compute =
  reuseStepImpl false site defs flags path input hashStepType eqStepType eqStepType matchDefMissing noDefPresent noSameDef compute

reuseExpansionWith ::
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Map.Map String Syntax.Definition ->
  String ->
  ComparisonInput ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> ComparisonInput -> Syntax.Type) ->
  Syntax.Type
reuseExpansionWith verifyEq matchPresent sameDef defs tag input@(ComparisonInput matching depth path ty) sameTy compute =
  reuseExpansionImpl true defs tag input matching depth path ty hashComparisonType sameTy verifyEq matchDefMissing matchPresent sameDef compute

reuseExpansion ::
  Map.Map String Syntax.Definition ->
  String ->
  ComparisonInput ->
  (Syntax.Type -> Syntax.Type -> Boolean) ->
  (Map.Map String Syntax.Definition -> ComparisonInput -> Syntax.Type) ->
  Syntax.Type
reuseExpansion defs tag input@(ComparisonInput matching depth path ty) sameTy compute =
  reuseExpansionImpl false defs tag input matching depth path ty hashComparisonType sameTy sameTy matchDefMissing noDefPresent noSameDef compute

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

reuseRelationWith :: forall r.
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Map.Map String Syntax.Definition ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  r ->
  (r -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseRelationWith matchPresent sameDef defs flags src dst resolve compute =
  reuseRelationImpl true defs flags src dst (isCacheablePair src dst) resolve hashStepType eqStepType matchDefMissing matchPresent sameDef compute

reuseRelation :: forall r.
  Map.Map String Syntax.Definition ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  r ->
  (r -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseRelation defs flags src dst resolve compute =
  reuseRelationImpl false defs flags src dst (isCacheablePair src dst) resolve hashStepType eqStepType matchDefMissing noDefPresent noSameDef compute

reuseSubRelationWith :: forall r p.
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Map.Map String Syntax.Definition ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  r ->
  p ->
  (r -> p -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseSubRelationWith matchPresent sameDef defs flags src dst resolve path compute =
  reuseSubRelationImpl true defs flags src dst (isCacheablePair src dst) resolve path hashStepType eqStepType matchDefMissing matchPresent sameDef compute

reuseSubRelation :: forall r p.
  Map.Map String Syntax.Definition ->
  Int ->
  Syntax.Type ->
  Syntax.Type ->
  r ->
  p ->
  (r -> p -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseSubRelation defs flags src dst resolve path compute =
  reuseSubRelationImpl false defs flags src dst (isCacheablePair src dst) resolve path hashStepType eqStepType matchDefMissing noDefPresent noSameDef compute

reuseScopedRelationWith ::
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseScopedRelationWith matchPresent sameDef defs flags path src dst compute =
  reuseScopedRelationImpl true defs flags path src dst (isCacheablePair src dst) hashStepType eqStepType matchDefMissing matchPresent sameDef compute

reuseScopedRelation ::
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  (Map.Map String Syntax.Definition -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseScopedRelation defs flags path src dst compute =
  reuseScopedRelationImpl false defs flags path src dst (isCacheablePair src dst) hashStepType eqStepType matchDefMissing noDefPresent noSameDef compute

reuseSubScopedRelationWith :: forall p r s.
  (Map.Map String Syntax.Definition -> String -> Syntax.Definition -> Boolean) ->
  (Syntax.Definition -> Syntax.Definition -> Boolean) ->
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  p ->
  r ->
  s ->
  (p -> r -> s -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseSubScopedRelationWith matchPresent sameDef defs flags path src dst proj resolve subPath compute =
  reuseSubScopedRelationImpl true defs flags path src dst (isCacheablePair src dst) proj resolve subPath hashStepType eqStepType matchDefMissing matchPresent sameDef compute

reuseSubScopedRelation :: forall p r s.
  Map.Map String Syntax.Definition ->
  Int ->
  Array String ->
  Syntax.Type ->
  Syntax.Type ->
  p ->
  r ->
  s ->
  (p -> r -> s -> Map.Map String Syntax.Definition -> Int -> Syntax.Type -> Syntax.Type -> Boolean) ->
  Boolean
reuseSubScopedRelation defs flags path src dst proj resolve subPath compute =
  reuseSubScopedRelationImpl false defs flags path src dst (isCacheablePair src dst) proj resolve subPath hashStepType eqStepType matchDefMissing noDefPresent noSameDef compute
