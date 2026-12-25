module Typurs.Check.Relation (Use(..), assertionMismatch, assignable, assignableMember, couldBeCalled, reductionOverflow, mismatch, failedRelation, constraintError, fieldsOf, fieldsOfMember, intersect) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Set as Set
import Data.Traversable (traverse)
import Data.Maybe (Maybe(..), isJust, isNothing)
import Data.String.Common (joinWith)
import Typurs.Check.Async as Async
import Typurs.Check.Complexity as Complexity
import Typurs.Check.Library as Library
import Typurs.Check.Mapped as Mapped
import Typurs.ExportSuggestion as Suggestion
import Typurs.Check.Structural as Structural
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Field, Type(..))

data Use = Assignment | Argument | Satisfaction

fieldsOf :: Definitions -> Type -> Maybe (Array Field)
fieldsOf defs ty = fieldsWith resolve defs Nothing ty (apparent defs ty)

fieldsOfMember :: Definitions -> String -> Type -> Maybe (Array Field)
fieldsOfMember defs name ty =
  let res d t = resolveOwnMember d name t
  in fieldsWith res defs (Just name) ty (apparentOwnMember defs name ty)

fieldsWith :: (Definitions -> Type -> Type) -> Definitions -> Maybe String -> Type -> Type -> Maybe (Array Field)
fieldsWith res defs wanted = fields []
  where
  -- The parser records each extends list together with the declared
  -- fields. An interface gives priority to its own declarations, then
  -- to the first base providing each name. Preserve this distinction
  -- across namespaces and imports, and at every level of inheritance.
  fields _ _ (TObject fs) = Just fs
  fields _ _ r@(TNamed _ name [arg]) | Async.recognized name && (Library.isLibrary r || not (Map.member name defs)) =
    Just (Async.fields name arg.ty)
  fields path original (TIntersection members)
    | TNamed _ name _ <- original
    , Just (AliasBody _ _ _ level true) <- Map.lookup name defs =
        if A.elem name path || A.length path >= 64 then Nothing
        else
          let groups = A.partition own (A.concatMap flatten members)
              inherited t = fields (A.cons name path) t (res defs t)
          in do
            parents <- traverse inherited groups.no
            pure (A.foldl add (declared level groups.yes) parents)
    -- Explicit intersections combine all property constraints.
    | otherwise = case Structural.intersectFor res defs wanted members of
        TObject fs -> Just fs
        _ -> Nothing
  fields _ _ _ = Nothing
  flatten (TIntersection parts) = A.concatMap flatten parts
  flatten t = [t]
  own (TObject _) = true
  own _ = false
  -- Ambient.install combines external declarations, including built-in
  -- objects and their augmentations. Intersect these fragments before
  -- applying inheritance so the declared properties keep both constraints.
  declared level objects
    | level < 0 && A.length objects > 1 = direct (Structural.intersectFor res defs wanted objects)
    | otherwise = A.concatMap direct objects
  direct (TObject fs) = fs
  direct _ = []
  add fieldsSoFar fs =
    let declared = fieldSet fieldsSoFar (A.length fs)
        visible f = not (isNamed f) || not (hasField declared f)
    in fieldsSoFar <> A.filter visible fs

intersect :: Definitions -> Array Type -> Type
intersect = Structural.intersectWith resolve

mutableArray :: Type -> Boolean
mutableArray (TTuple { readonly: false } _) = true
mutableArray (TArray _) = true
mutableArray _ = false

readonlyMismatch :: Int -> String -> String -> Diagnostic
readonlyMismatch at actual expected =
  diagnostic at 4104 ("The type '" <> actual <> "' is 'readonly' and cannot be assigned to the mutable type '" <> expected <> "'.")

-- Widen only the expression's outer literal types, including literals
-- behind aliases. Nested discriminants retain their original values.
assertionMismatch :: Definitions -> Int -> Type -> Type -> Array Diagnostic
assertionMismatch defs at actual target =
  let base _ (TTemplate _ _) = TString
      base _ (TNamed (-3) _ _) = TString
      base _ t@(TLiteral _ _) = widen t
      base _ t@(TEnumMember _ _ _ _) = widen t
      base original _ = original
      isTargetParam = case resolve defs target of
        TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs -> true
        _ -> false
      widenUnionParam t = case resolve defs t of
        TNamed _ name [] | not isTargetParam, Just (Parameter bound) <- Map.lookup name defs
          , TUnion _ <- resolve defs bound -> resolve defs bound
        TIntersection parts ->
          let parts' = map widenUnionParam parts
          in if A.all identity (A.zipWith sameType parts parts') then t else intersect defs parts'
        _ -> t
      source = case resolve defs actual of
        TUnion choices -> union (map (\t -> base t (resolve defs t)) choices)
        other -> base actual other
      comparableSource = widenUnionParam source
  in if Structural.comparableWith resolve defs comparableSource target then []
     else if mutableArray (resolve defs target) && isReadonlyArray (resolve defs source) then
       [readonlyMismatch at (describeType source) (describeType target)]
     else
       [diagnostic at 2352 ("Conversion of type '" <> describeType source <> "' to type '" <> describeType target <>
         "' may be a mistake because neither type sufficiently overlaps with the other. If this was intentional, convert the expression to 'unknown' first.")]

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
  _ -> [failedRelation defs use at source target]

-- Constraint failures on concrete objects carry the more specific
-- property diagnostic, including weak types. A parameter or tuple must
-- retain the generic constraint diagnostic, even if its apparent type
-- could have provided a candidate property list.
constraintError :: Definitions -> Int -> Type -> Type -> Diagnostic
constraintError defs at actual bound =
  let symbolic t = case resolve defs t of
        TTuple _ _ -> true
        TNamed _ key [] | Just (Parameter _) <- Map.lookup key defs -> true
        _ -> false
      generic _ = diagnostic at 2344 ("Type '" <> describeType actual <> "' does not satisfy the constraint '" <> describeType bound <> "'.")
  in if symbolic actual || symbolic bound then generic unit else
       let failure = failedRelation defs Assignment at actual bound
       in if A.elem failure.code [2559, 2560, 2739, 2740, 2741] then failure else generic unit

couldBeCalled :: Definitions -> Type -> Type -> Boolean
couldBeCalled defs source target =
  let checkSig ns result =
        let scoped = A.foldl (\m p -> Map.insert p.name (Parameter TUnknown) m) defs ns
            resolved = resolve scoped result
        in not (isAny resolved) && assignable scoped result target
  in case apparent defs source of
    TFunction ns _ result -> checkSig ns result
    TObject fs -> A.any (\f -> case f.ty of
      TFunction ns _ result | isCall f || isConstruct f -> checkSig ns result
      _ -> false) fs
    _ -> false

failedRelation :: Definitions -> Use -> Int -> Type -> Type -> Diagnostic
failedRelation defs use at source target =
      let sourceType = diagnosticType defs source
          targetType = diagnosticType defs target
          actual = case resolve defs target of
            TLiteral _ _ -> describeType sourceType
            TEnumMember _ _ _ _ -> describeType sourceType
            TUnion _ -> describeType sourceType
            _ -> describeType (widen sourceType)
          expected = case targetType of
            TNamed _ "NoInfer" [a] | Library.isLibrary target || not (Map.member "NoInfer" defs) -> describeType a.ty
            _ -> describeType targetType
          explicitIntersection = case resolve defs target of
            TIntersection _ -> case target of
              TNamed _ name _ | Just (AliasBody _ _ _ _ true) <- Map.lookup name defs -> false
              TNamed _ name _ | (Library.isLibrary target || not (Map.member name defs)) && Library.owner name -> false
              _ -> true
            _ -> false
          isTypeParam t = case t of
            TNamed site _ _ | site == (-4) -> true -- ClassShape.receiverSite
            TNamed _ name [] -> case Map.lookup name defs of
              Just (Parameter _) -> true
              _ -> false
            _ -> false
          emptyDerived t mfs = case t of
            TNamed _ name _ -> case Map.lookup name defs of
              Just (AliasBody _ (TIntersection parts) _ _ true) ->
                A.any (case _ of
                  TObject [] -> true
                  _ -> false) parts && A.any (case _ of
                  TNamed _ _ _ -> true
                  _ -> false) parts
              Just (AliasBody _ (TObject _) aliasAt _ false) | aliasAt > 0, Just fs <- mfs, not (A.null fs) ->
                A.all (\f -> f.at > 0 && f.at < aliasAt) fs
              _ -> false
            _ -> false
          sourceFields = fieldsOf defs source
          targetFields = case fieldsOf defs target of
            Just fs -> Just fs
            Nothing | not explicitIntersection, TIntersection parts <- resolve defs target ->
              let fs = A.concatMap (\p -> case resolve defs p of
                    TObject xs -> xs
                    _ -> []) parts
              in if A.null fs then Nothing else Just fs
            Nothing -> Nothing
          suppressMissing = explicitIntersection || isTypeParam source || emptyDerived source sourceFields || emptyDerived target targetFields
          missing = if suppressMissing then [] else case sourceFields, targetFields of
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
                TFunction _ _ _ | A.any (\g -> isCall g || isConstruct g) gs ->
                  let absentFn g = isNamed g && not g.optional && isNothing (Library.member (Library.reference "Function") g.name)
                  in map _.name (A.filter absentFn gs)
                _ -> []
            Just fs, Nothing | not (mappedOverSequence source) ->
              let missingFrom ro = A.filter (\name -> isNothing (fieldNamed name fs)) (Library.arrayKeys ro)
              in case resolve defs target of
                TArray _ -> missingFrom false
                TReadonlyArray _ -> missingFrom true
                _ -> []
            _, _ -> []
          mappedOverSequence ty =
            let sequenceMapped m = Mapped.preservesKeys m && case m.keys of
                  TKeyOf owner -> case resolve defs owner of
                    TArray _ -> true
                    TReadonlyArray _ -> true
                    TTuple _ _ -> true
                    _ -> false
                  _ -> false
            in isJust (Mapped.sequenceBound defs (resolve defs) ty) || case ty of
              TNamed _ name args | Just (AliasBody ps (TMapped raw) _ _ _) <- Map.lookup name defs
                , TMapped m <- substitute (instantiate ps (map _.ty args)) (TMapped raw) -> sequenceMapped m
              TMapped m -> sequenceMapped m
              _ -> false
          mutable = mutableArray (resolve defs target)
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
          literal t = case resolve defs t of
            TLiteral raw TString -> Just (unquote raw)
            _ -> Nothing
          -- An intersection can narrow a finite spelling list. Only
          -- suggest literals that survive all its constraints.
          -- A template or generic application in a union can contribute
          -- several literal alternatives after substitution.
          alternatives t = case resolve defs t of
            TUnion choices -> A.mapMaybe literal choices
            TLiteral raw TString -> [unquote raw]
            _ -> []
          spellings t = case resolve defs t of
            TUnion choices -> A.concatMap alternatives choices
            TIntersection parts ->
              let domain part = case resolve defs part of
                    TUnion choices | A.all (not <<< isNothing <<< literal) choices -> Just choices
                    _ -> Nothing
              in case A.head (A.mapMaybe domain parts) of
                Just choices | remaining <- A.filter (\c -> assignable defs c t) choices
                             , A.length remaining > 1 -> A.mapMaybe literal remaining
                _ -> []
            _ -> []
          fallback = case use of
            _ | weak && callable -> diagnostic at 2560 ("Value of type '" <> actual <> "'" <> common <> " Did you mean to call it?")
            _ | weak -> diagnostic at 2559 ("Type '" <> actual <> "'" <> common)
            Assignment | mutable && isReadonlyArray (resolve defs source) ->
              readonlyMismatch at actual expected
            -- Diagnostic formatting hides our module prefixes. Require
            -- distinct declared names, since two printed signatures may
            -- also look alike when generic constraints are omitted.
            Assignment
              | TNamed _ left _ <- sourceType, TNamed _ right _ <- targetType
              , left /= right && actual == expected && unqualified left && unqualified right ->
              diagnostic at 2719 ("Type '" <> actual <> "' is not assignable to type '" <> expected <>
                "'. Two different types with this name exist, but they are unrelated.")
            Assignment
              | Just text <- literal source, candidates <- spellings target
              , not (A.null candidates) && A.length candidates <= 1000
              , Just match <- Suggestion.suggest text candidates ->
              diagnostic at 2820 ("Type '" <> actual <> "' is not assignable to type '" <> expected <>
                "'. Did you mean '" <> show match <> "'?")
            Assignment -> diagnostic at 2322 ("Type '" <> actual <> "' is not assignable to type '" <> expected <> "'.")
            Argument -> diagnostic at 2345 ("Argument of type '" <> actual <> "' is not assignable to parameter of type '" <> expected <> "'.")
            Satisfaction -> diagnostic at 1360 ("Type '" <> actual <> "' does not satisfy the expected type '" <> expected <> "'.")
      in case missing of
             [] -> fallback
             [name] -> diagnostic at 2741 ("Property '" <> name <> "' is missing in type '" <> actual <> "' but required in type '" <> expected <> "'.")
             ns | A.length ns > 5 -> diagnostic at 2740 ("Type '" <> actual <> "' is missing the following properties from type '" <> expected <> "': " <>
               joinWith ", " (A.take 4 ns) <> ", and " <> show (A.length ns - 4) <> " more.")
             ns -> diagnostic at 2739 ("Type '" <> actual <> "' is missing the following properties from type '" <> expected <> "': " <> joinWith ", " ns)
