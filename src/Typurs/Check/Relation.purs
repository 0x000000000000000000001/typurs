module Typurs.Check.Relation (Use(..), assignable, assignableMember, reductionOverflow, mismatch, fieldsOf, intersect) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Maybe (Maybe(..), isNothing)
import Data.String.Common (joinWith)
import Typurs.Check.Complexity as Complexity
import Typurs.Check.Library as Library
import Typurs.Check.Structural as Structural
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Field, Type(..))

data Use = Assignment | Argument | Satisfaction

fieldsOf :: Definitions -> Type -> Maybe (Array Field)
fieldsOf defs ty = case apparent defs ty of
  TObject fs -> Just fs
  TIntersection ts | TNamed _ name _ <- ty, Just (AliasBody _ _ _ level true) <- Map.lookup name defs, level >= 0 ->
    interfaceFields defs ts
  TIntersection ts -> case intersect defs ts of
    TObject fs -> Just fs
    _ -> Nothing
  _ -> Nothing

-- The parser stores each extends list together with the declared fields.
-- An interface gives priority to its own declarations, then to the first
-- base providing each name. Heritage checking reports conflicts separately.
-- An explicit intersection type still combines all property constraints.
interfaceFields :: Definitions -> Array Type -> Maybe (Array Field)
interfaceFields defs members =
  let flatten (TIntersection parts) = A.concatMap flatten parts
      flatten t = [t]
      own (TObject _) = true
      own _ = false
      groups = A.partition own (A.concatMap flatten members)
      inherited t = case resolve defs t of
        TObject fs -> Just fs
        TIntersection parts -> case intersect defs parts of
          TObject fs -> Just fs
          _ -> Nothing
        _ -> Nothing
      add fields fs =
        let visible f = not (isNamed f) || not (A.any (sameField f) fields)
        in fields <> A.filter visible fs
  in do
    direct <- traverse inherited groups.yes
    parents <- traverse inherited groups.no
    pure (A.foldl add (A.concat direct) parents)

intersect :: Definitions -> Array Type -> Type
intersect = Structural.intersectWith resolve

assignable :: Definitions -> Type -> Type -> Boolean
assignable = Structural.assignableWith resolve

assignableMember :: Definitions -> Type -> Field -> Boolean
assignableMember = Structural.assignableMemberWith resolve

-- Estimate the work of reducing an inferred union at the same point as
-- TypeScript's removeSubtypes. Count attempted comparisons, including
-- failed discriminant checks. Repeated and widened types have already
-- collapsed in union. A list of primitive literals needs no pairwise work.
reductionOverflow :: Definitions -> Type -> Boolean
reductionOverflow defs (TUnion types) | A.length types > 1000 =
  let size = A.length types
      object t = case resolve defs t of
        TObject _ -> true
        TFunction _ _ _ -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        TIntersection _ -> true
        TMapped _ -> true
        TNamed _ _ _ -> true
        _ -> false
      groups = A.partition object types
      -- Primitive literal types are interned before their containing
      -- object types. Visit the structured candidates from the end.
      members = A.mapWithIndex (\index ty -> {index, ty}) (groups.no <> groups.yes)
      empty t = case resolve defs t of
        TObject [] -> true
        _ -> false
      first = if A.any empty groups.yes then 0 else A.length groups.no
      scan active i count
        | i < first = false
        | otherwise = case A.index active i of
            Nothing -> false
            Just src ->
              let covered x = x.index /= src.index && assignable defs src.ty x.ty
                  hit = A.findIndex covered active
                  checks = case hit of
                    Just j -> if j < i then j + 1 else j
                    Nothing -> A.length active - 1
              in if count + checks > 100000 then 100000 / (size - i) > 1000000 / size
                 else case hit of
                   Just _ | Just rest <- A.deleteAt i active -> scan rest (i - 1) (count + checks)
                   _ -> scan active (i - 1) (count + checks)
  in not (A.null groups.yes) && scan members (size - 1) 0
reductionOverflow _ _ = false

mismatch :: Definitions -> Use -> Int -> Type -> Type -> Array Diagnostic
mismatch defs use at source target = case Complexity.compareIntersection defs source target of
  Complexity.Included _ -> []
  Complexity.Exceeded ->
      [diagnostic at 2859 ("Excessive complexity comparing types '" <> describeType source <> "' and '" <> describeType target <> "'.")]
  _ | assignable defs source target -> []
  _ ->
      let actual = case resolve defs target of
            TLiteral _ _ -> describeType source
            TEnumMember _ _ _ _ -> describeType source
            TUnion _ -> describeType source
            _ -> describeType (widen source)
          expected = case target of
            TNamed _ "NoInfer" [a] | Library.isLibrary target || not (Map.member "NoInfer" defs) -> describeType a.ty
            _ -> describeType target
          targetFields = fieldsOf defs target
          missing = case fieldsOf defs source, targetFields of
            Just fs, Just gs ->
              -- The relation can fail on the last property. Reporting
              -- missing fields must not rescan a large source for every
              -- required name. Keep the target's diagnostic order and
              -- distinguish private identifiers from ordinary strings.
              let required g = isNamed g && not g.optional
                  absent lookup g = if privateField g then not (A.any (\f -> privateField f && f.name == g.name) fs)
                                    else not (lookup g.name)
                  names lookup =
                    let absentNames = map _.name (A.filter (\g -> required g && absent lookup g) gs)
                    in if A.any isClassKey gs && not (A.elem "prototype" absentNames) && isNothing (fieldNamed "prototype" fs)
                       then A.cons "prototype" absentNames else absentNames
              in if A.length fs > 32 && A.length gs > 32 then
                   let visible f = if isNamed f && not (privateField f) then Just f.name else Nothing
                       index = Set.fromFoldable (A.mapMaybe visible fs)
                   in names (flip Set.member index)
                 else names (\name -> not (isNothing (fieldNamed name fs)))
            Nothing, Just gs ->
              let absent receiver g = isNamed g && not g.optional && isNothing (Library.member receiver g.name)
                  fromArray receiver = map _.name (A.filter (absent receiver) gs)
              in case apparent defs source of
                t@(TArray _) -> fromArray t
                t@(TReadonlyArray _) -> fromArray t
                TTuple { readonly: ro } ts -> fromArray (if ro then TReadonlyArray (tupleElement ts) else TArray (tupleElement ts))
                _ -> []
            _, _ -> []
          mutable = case resolve defs target of
            TTuple { readonly: false } _ -> true
            TArray _ -> true
            _ -> false
          weak = case targetFields of
            Just fs -> case apparent defs source of
              TIntersection parts | A.all _.optional fs -> Structural.disjointWeak (intersect defs parts) fs
              shape -> Structural.disjointWeak shape fs
            _ -> false
          common = " has no properties in common with type '" <> expected <> "'."
          callable = case apparent defs source of
            TFunction _ _ result -> assignable defs result target
            TObject fs -> A.any (\f -> case f.ty of
              TFunction _ _ result | isCall f || isConstruct f -> assignable defs result target
              _ -> false) fs
            _ -> false
          unqualified name = case Map.lookup name defs of
            Just (AliasBody _ _ pos level _) | level < 0 -> pos == hiddenDeclaration
            _ -> true
          fallback = case use of
            _ | weak && callable -> diagnostic at 2560 ("Value of type '" <> actual <> "'" <> common <> " Did you mean to call it?")
            _ | weak -> diagnostic at 2559 ("Type '" <> actual <> "'" <> common)
            Assignment | mutable && isReadonlyArray (resolve defs source) ->
              diagnostic at 4104 ("The type '" <> actual <> "' is 'readonly' and cannot be assigned to the mutable type '" <> expected <> "'.")
            -- Diagnostic formatting hides our module prefixes. Require
            -- distinct declared names, since two printed signatures may
            -- also look alike when generic constraints are omitted.
            Assignment
              | TNamed _ left _ <- source, TNamed _ right _ <- target
              , left /= right && actual == expected && unqualified left && unqualified right ->
              diagnostic at 2719 ("Type '" <> actual <> "' is not assignable to type '" <> expected <>
                "'. Two different types with this name exist, but they are unrelated.")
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
