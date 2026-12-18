module Typurs.Memo (ComparisonInput(..), reuseResolution, reuseExpansion, reuseComparison, reuseRelation, clearResolutions) where

import Prelude (Unit)
import Effect (Effect)
import Typurs.Check.TypeModel (Definitions)
import Typurs.Syntax as Syntax

-- The native worker can memoize a pure function of two immutable inputs
-- by identity. Other backends can always invoke the callback directly.
foreign import reuseResolution :: Definitions -> Syntax.Type -> (Definitions -> Syntax.Type -> Syntax.Type) -> Syntax.Type

-- Conditional type expansion depends on the active alias path and the
-- remaining depth budget. The subject and definition map are separate
-- immutable roots, so the native cache can hold them by pointer identity.
data ComparisonInput = ComparisonInput Boolean Int (Array String) Syntax.Type

foreign import reuseExpansion :: Definitions -> String -> ComparisonInput ->
  (ComparisonInput -> ComparisonInput -> Boolean) ->
  (Definitions -> ComparisonInput -> Syntax.Type) -> Syntax.Type

foreign import reuseComparison :: Definitions -> Syntax.Type -> ComparisonInput ->
  (ComparisonInput -> ComparisonInput -> Boolean) ->
  (Definitions -> Syntax.Type -> ComparisonInput -> Boolean) -> Boolean

-- Memoize pure empty-path structural relations keyed by immutable root
-- pointers, static resolver identity, and relation flags.
foreign import reuseRelation :: Definitions -> Int -> Syntax.Type -> Syntax.Type ->
  (Definitions -> Syntax.Type -> Syntax.Type) ->
  ((Definitions -> Syntax.Type -> Syntax.Type) -> Definitions -> Int -> Syntax.Type -> Syntax.Type -> Boolean) -> Boolean

foreign import clearResolutions :: Effect Unit
