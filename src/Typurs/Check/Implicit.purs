module Typurs.Check.Implicit (Auto(..), evolving, variable, ambiguous, read) where

import Prelude
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.TypeModel (Definition(..), Definitions, diagnostic)
import Typurs.Syntax (Diagnostic, Expr(..), Type(..))

-- An inferred variable can acquire a type from writes in its own flow.
-- An explicit 'any' or an initializer of type any is already a fixed type.
data Auto = Scalar | Elements

evolving :: String -> Expr -> Maybe Auto
evolving storage value = case value of
  ArrayLit _ [] | mutable || storage == "const" -> Just Elements
  Missing _ | mutable -> Just Scalar
  Literal _ _ TNull | mutable -> Just Scalar
  Literal _ _ TUndefined | mutable -> Just Scalar
  _ -> Nothing
  where
  mutable = storage == "var" || storage == "let"

variable :: Int -> String -> String -> Diagnostic
variable at name ty = diagnostic at 7005 ("Variable '" <> name <> "' implicitly has an '" <> ty <> "' type.")

ambiguous :: Int -> Int -> String -> String -> Array Diagnostic
ambiguous decl at name ty =
  [ diagnostic decl 7034 ("Variable '" <> name <> "' implicitly has type '" <> ty <> "' in some locations where its type cannot be determined.")
  , variable at name ty ]

-- An alias or a closure can refer to a value outside its original
-- flow. A shadowing declaration has a different binding site.
read :: Definitions -> Int -> Int -> String -> Array Diagnostic
read defs site at name = case Map.lookup ("@implicit#" <> name) defs of
  Just (AliasBody [] (TNamed decl ty []) owner _ _) | owner == site -> ambiguous decl at name ty
  _ -> []
