module Typurs.ExportNames (Name, Meaning(..), Table, both, index, allows, value) where

import Data.Foldable (class Foldable, foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))

-- An exported value can share its spelling with a private type and vice
-- versa. Only a declaration that supplies both meanings (e.g. a class),
-- or two separate exports, exposes both sides of the local symbol.
data Meaning = TypeName | ValueName | Both

type Name = { name :: String, meaning :: Meaning }
type Table = Map.Map String Meaning

both :: String -> Name
both name = { name, meaning: Both }

value :: Name -> Boolean
value { meaning: TypeName } = false
value _ = true

index :: forall f. Foldable f => f Name -> Table
index = foldl (\table n -> Map.insertWith merge n.name n.meaning table) Map.empty
  where
  merge TypeName TypeName = TypeName
  merge ValueName ValueName = ValueName
  merge _ _ = Both

allows :: Table -> String -> Meaning -> Boolean
allows table name meaning = case Map.lookup name table, meaning of
  Nothing, _ -> false
  Just TypeName, ValueName -> false
  Just ValueName, TypeName -> false
  _, _ -> true
