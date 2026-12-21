module Typurs.Memo (ComparisonInput(..), MemoSnapshot, captureMemoSnapshot, withMemoSnapshot, sameTypeRef, reuseTypeFlag, reuseTypeValue, reuseMapKeyValue, withTypeMemo, memoTypeInScope, markAssumed, markAliasCheck, markNearLimit, reuseResolution, reuseMemberResolution, reuseStep, reuseExpansion, reuseComparison, reuseRelation, reuseSubRelation, reuseScopedRelation, reuseSubScopedRelation, clearResolutions, reportVerified) where

import Prelude (Unit)
import Data.Map as Map
import Effect (Effect)
import Typurs.Syntax as Syntax

-- Constant-time reference equality on immutable syntax types. Always safe to
-- return false on backends without pointer identity.
foreign import sameTypeRef :: Syntax.Type -> Syntax.Type -> Boolean

-- Memoize a pure boolean predicate of one immutable Type root by pointer identity.
foreign import reuseTypeFlag :: Syntax.Type -> (Syntax.Type -> Boolean) -> Boolean

-- Memoize a pure derived value of one immutable Type root by pointer identity.
foreign import reuseTypeValue :: forall a. Syntax.Type -> (Syntax.Type -> a) -> a

-- Memoize a pure derived value keyed by an immutable Map root pointer and a String key.
foreign import reuseMapKeyValue :: forall d a. Map.Map String d -> String -> (Map.Map String d -> String -> a) -> a

-- Run a pure computation with a fresh, stack-scoped pointer memo table for
-- Syntax.Type. The table is popped and freed immediately on return.
foreign import withTypeMemo :: forall a. (Unit -> a) -> a

-- Memoize a pure function of (ctx, Type) within the active withTypeMemo frame
-- keyed by the immutable Type root pointer.
foreign import memoTypeInScope :: forall s a. s -> Syntax.Type -> (s -> Syntax.Type -> a) -> a

-- Record that an active coinductive relation frame consulted a cycle assumption.
-- Pure identity on non-memoizing hosts.
foreign import markAssumed :: Boolean -> Boolean

-- Record that an active resolution or comparison checked an alias name against
-- the current cycle path. Pure identity on non-memoizing hosts.
foreign import markAliasCheck :: String -> Boolean -> Boolean

-- Record that an active resolution or comparison approached the recursion
-- depth limit. Pure identity on non-memoizing hosts.
foreign import markNearLimit :: Boolean -> Boolean

-- The native worker can memoize a pure function of two immutable inputs
-- by identity. Other backends can always invoke the callback directly.
foreign import reuseResolution :: forall d. Map.Map String d -> Syntax.Type -> (Map.Map String d -> Syntax.Type -> Syntax.Type) -> Syntax.Type

-- Memoize a pure member-projected resolution keyed by definitions, member name, and type.
foreign import reuseMemberResolution :: forall d. Map.Map String d -> String -> Syntax.Type -> (Map.Map String d -> String -> Syntax.Type -> Syntax.Type) -> Syntax.Type

-- Memoize a resolution step keyed by immutable root pointers, packed flags
-- (matching + depth), and exact alias path.
foreign import reuseStep :: forall d. Map.Map String d -> Int -> Array String -> Syntax.Type ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type) -> Syntax.Type

-- Conditional type expansion depends on the active alias path and the
-- remaining depth budget. The subject and definition map are separate
-- immutable roots, so the native cache can hold them by pointer identity.
data ComparisonInput = ComparisonInput Boolean Int (Array String) Syntax.Type

foreign import reuseExpansion :: forall d. Map.Map String d -> String -> ComparisonInput ->
  (ComparisonInput -> ComparisonInput -> Boolean) ->
  (Map.Map String d -> ComparisonInput -> Syntax.Type) -> Syntax.Type

foreign import reuseComparison :: forall d. Map.Map String d -> Syntax.Type -> ComparisonInput ->
  (ComparisonInput -> ComparisonInput -> Boolean) ->
  (Map.Map String d -> Syntax.Type -> ComparisonInput -> Boolean) -> Boolean

-- Memoize pure empty-path structural relations keyed by immutable root
-- pointers, static resolver identity, and relation flags.
foreign import reuseRelation :: forall d. Map.Map String d -> Int -> Syntax.Type -> Syntax.Type ->
  (Map.Map String d -> Syntax.Type -> Syntax.Type) ->
  ((Map.Map String d -> Syntax.Type -> Syntax.Type) -> Map.Map String d -> Int -> Syntax.Type -> Syntax.Type -> Boolean) -> Boolean

-- Reuse unconditional true results from the structural relation cache under a
-- non-empty coinductive path, and publish new true results only when no cycle
-- assumption on the path was consulted.
foreign import reuseSubRelation :: forall d. Map.Map String d -> Int -> Syntax.Type -> Syntax.Type ->
  (Map.Map String d -> Syntax.Type -> Syntax.Type) ->
  (Unit -> Boolean) -> Boolean

-- Memoize empty-path structural relations evaluated inside a conditional scope
-- keyed by immutable root pointers, packed scope/relation flags, and exact scope path.
foreign import reuseScopedRelation :: forall d. Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) -> Boolean

-- Coinductive path-safe reuse for scoped structural relations.
foreign import reuseSubScopedRelation :: forall d. Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type ->
  (Map.Map String d -> Int -> Array String -> Syntax.Type -> Syntax.Type -> Boolean) ->
  (Unit -> Boolean) -> Boolean

foreign import clearResolutions :: Effect Unit
foreign import reportVerified :: Effect Unit

-- Immutable snapshot of the calling worker's memo tables, shared lock-free
-- with forked side tasks that check bodies against the same definitions map.
foreign import data MemoSnapshot :: Type
foreign import captureMemoSnapshot :: Int -> MemoSnapshot
foreign import withMemoSnapshot :: forall a. MemoSnapshot -> (Unit -> a) -> a
