module Typurs.Pattern (bindings) where

import Prelude
import Data.Array as A
import Typurs.Syntax (Expr(..))

-- Both export collection and lexical scope need the *bound* names rather
-- than the keys read by a pattern. Initializer expressions are not bindings.
bindings :: Expr -> Array { at :: Int, name :: String }
bindings = case _ of
  Identifier at name -> [{ at, name }]
  ObjectLit _ fs -> A.concatMap (bindings <<< _.value) fs
  ArrayLit _ xs -> A.concatMap bindings xs
  Spread _ x -> bindings x
  Binary _ _ "=" x _ -> bindings x
  _ -> []
