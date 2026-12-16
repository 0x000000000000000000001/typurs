module Typurs.Check.Relation (Use(..), assignable, mismatch, fieldsOf, intersect) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), isNothing)
import Data.String.Common (joinWith)
import Typurs.Check.Library as Library
import Typurs.Check.Structural as Structural
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Field, Type(..))

data Use = Assignment | Argument | Satisfaction

fieldsOf :: Definitions -> Type -> Maybe (Array Field)
fieldsOf defs ty = case apparent defs ty of
  TObject fs -> Just fs
  TIntersection ts -> case intersect defs ts of
    TObject fs -> Just fs
    _ -> Nothing
  _ -> Nothing

intersect :: Definitions -> Array Type -> Type
intersect = Structural.intersectWith resolve

assignable :: Definitions -> Type -> Type -> Boolean
assignable = Structural.assignableWith resolve

mismatch :: Definitions -> Use -> Int -> Type -> Type -> Array Diagnostic
mismatch defs use at source target
  | assignable defs source target = []
  | otherwise =
      let actual = case resolve defs target of
            TLiteral _ _ -> describeType source
            TEnumMember _ _ _ _ -> describeType source
            TUnion _ -> describeType source
            _ -> describeType (widen source)
          expected = describeType target
          missing = case fieldsOf defs source, fieldsOf defs target of
            Just fs, Just gs ->
              let absent g = if privateField g then not (A.any (\f -> privateField f && f.name == g.name) fs)
                             else isNothing (fieldNamed g.name fs)
              in map _.name (A.filter (\g -> isNamed g && not g.optional && absent g) gs)
            Nothing, Just gs ->
              let absent receiver g = isNamed g && not g.optional && isNothing (Library.member receiver g.name)
                  fromArray receiver = map _.name (A.filter (absent receiver) gs)
              in case apparent defs source of
                t@(TArray _) -> fromArray t
                t@(TReadonlyArray _) -> fromArray t
                TTuple ro ts -> fromArray (if ro then TReadonlyArray (tupleElement ts) else TArray (tupleElement ts))
                _ -> []
            _, _ -> []
          mutable = case resolve defs target of
            TTuple false _ -> true
            TArray _ -> true
            _ -> false
          fallback = case use of
            Assignment | mutable && isReadonlyArray (resolve defs source) ->
              diagnostic at 4104 ("The type '" <> actual <> "' is 'readonly' and cannot be assigned to the mutable type '" <> expected <> "'.")
            Assignment -> diagnostic at 2322 ("Type '" <> actual <> "' is not assignable to type '" <> expected <> "'.")
            Argument -> diagnostic at 2345 ("Argument of type '" <> actual <> "' is not assignable to parameter of type '" <> expected <> "'.")
            Satisfaction -> diagnostic at 1360 ("Type '" <> actual <> "' does not satisfy the expected type '" <> expected <> "'.")
      in [ case missing of
             [] -> fallback
             [name] -> diagnostic at 2741 ("Property '" <> name <> "' is missing in type '" <> actual <> "' but required in type '" <> expected <> "'.")
             ns | A.length ns > 5 -> diagnostic at 2740 ("Type '" <> actual <> "' is missing the following properties from type '" <> expected <> "': " <>
               joinWith ", " (A.take 4 ns) <> ", and " <> show (A.length ns - 4) <> " more.")
             ns -> diagnostic at 2739 ("Type '" <> actual <> "' is missing the following properties from type '" <> expected <> "': " <> joinWith ", " ns)
         ]
