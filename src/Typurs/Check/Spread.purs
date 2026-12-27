module Typurs.Check.Spread (CallArguments, withArguments, spreadSlot, isSpread, tupleLiteral, iterable, iterableType, objectLiteral, copiedFields, deferredSpread, withoutUndefined) where

import Prelude
import Data.Tuple (Tuple(..))
import Typurs.Check.Generators as Generators
import Typurs.Check.Mapped as Mapped
import Data.Array as A
import Data.Map as Map
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe, isJust)
import Data.Traversable (traverse)
import Typurs.Check.Library as Library
import Typurs.Check.Operators (reaches)
import Typurs.Check.Relation (Use(..), fieldsOf, mismatch)
import Typurs.Check.Scope (findValue, Context, Typed)
import Typurs.Check.Structural (conditionalUpper)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr(..), Field, FieldKind(..), Property, Type(..))

isSpread :: Expr -> Boolean
isSpread (Spread _ _) = true
isSpread _ = false

-- Tuple projections share a source location. Keep their slot index
-- alongside it so checking another overload never reevaluates the spread.
type CallArguments = { args :: Array Expr, slots :: Map.Map (Tuple Int Int) Type }

slotKey :: Expr -> Tuple Int Int
slotKey arg =
  let position (Index _ _ (Literal _ raw TNumber)) = case tuplePosition (TLiteral raw TNumber) of
        Just i -> i
        Nothing -> 0
      position _ = 0
  in Tuple (first arg) (case arg of
    Spread _ value -> position value
    _ -> position arg)

spreadSlot :: CallArguments -> Expr -> Maybe Type
spreadSlot call arg = Map.lookup (slotKey arg) call.slots

-- Expand a tuple into its known positions and a spread for each open
-- slot. Keep both the label and the original element type for inference.
-- Only expressions inside a fresh array share a variable-length region.
withArguments :: Definitions -> (Type -> Expr -> Typed) -> Array Expr ->
  ((Type -> Expr -> Typed) -> CallArguments -> Typed) -> Typed
withArguments defs evaluate source apply =
  let dynamic arg ty = { arg, slot: Just (TSlot { at: first arg, start: first arg } "" false true (TArray ty)) }
      expand arg@(Spread pos value) =
        let actual = evaluate TInfer value
            element i t =
              let index = Index pos value (Literal pos (show i) TNumber)
              in { arg: if restSlot t then Spread pos index else index, slot: Just t }
        in case apparent defs actual.ty of
          TTuple _ ts -> { parts: A.mapWithIndex element ts, errors: actual.errors }
          app ->
            let item = iterableType defs (first value) actual.ty
                symbolicRest = case actual.ty, app of
                  TNamed _ n [], TArray _ | Just (Parameter _) <- Map.lookup n defs -> true
                  TNamed _ n [], TReadonlyArray _ | Just (Parameter _) <- Map.lookup n defs -> true
                  _, _ -> false
                part = if symbolicRest && A.null item.errors
                       then { arg, slot: Just (TSlot { at: first arg, start: first arg } "" false true actual.ty) }
                       else dynamic arg item.ty
            in { parts: [part], errors: actual.errors <> item.errors }
      expand arg = { parts: [{ arg, slot: Nothing }], errors: [] }
      variable p = isSpread p.arg
      materialize p = case p.slot of
        Just t -> { ty: slotType t, errors: [] }
        Nothing -> evaluate TInfer p.arg
      prepare (Spread _ (ArrayLit _ xs)) =
        let items = map expand xs
            parts = A.concatMap _.parts items
            errors = A.concatMap _.errors items
        in case A.findIndex variable parts, A.findLastIndex variable parts of
          Just left, Just right | left < right, Just start <- A.index parts left ->
            let middle = map materialize (A.slice left (right + 1) parts)
                joined = dynamic start.arg (union (map (widen <<< _.ty) middle))
            in { parts: A.take left parts <> [joined] <> A.drop (right + 1) parts
               , errors: errors <> A.concatMap _.errors middle }
          _, _ -> { parts, errors }
      prepare arg = expand arg
      groups = map (\arg -> { origin: first arg, group: prepare arg }) source
      parts = A.concatMap (_.parts <<< _.group) groups
      cache table p = case p.slot of
        Just t -> Map.insert (slotKey p.arg) t table
        Nothing -> table
      call = { args: map _.arg parts, slots: foldl cache Map.empty parts }
      check target arg = case spreadSlot call arg of
        Just t -> { ty: slotType t, errors: mismatch defs Argument (first arg) (slotType t) target }
        Nothing -> evaluate target arg
      relocate d
        | not (A.elem d.code [2345, 2554, 2556, 2769]) = d
        | otherwise = case A.find (\g -> A.any (\p -> first p.arg == d.at) g.group.parts) groups of
            Just g -> d { at = g.origin }
            Nothing -> d
      result = apply check call
  in result { errors = A.concatMap (_.errors <<< _.group) groups <> map relocate result.errors }

-- Preserve fixed positions when expanding a spread in tuple context.
-- A spread with unknown length introduces a rest slot, leaving any suffix
-- after it available to the structural tuple relation.
tupleLiteral :: Int -> Context -> (Expr -> Typed) -> (Type -> Expr -> Typed) -> Boolean -> Array Type -> Array Expr -> Typed
tupleLiteral start env infer check readonly expected values =
  let prefix = A.takeWhile (not <<< restSlot) expected
      step state value =
        let position = A.length state.slots
            target = if state.variable then Nothing else A.index prefix position
            append slots variable errors =
              { slots: state.slots <> slots, variable: state.variable || variable, errors: state.errors <> errors }
        in case value of
          Spread at operand ->
            let raw = infer operand
                actual = apparent env.defs raw.ty
                element = iterable env (first operand) raw.ty
                slots = case actual of
                  TTuple _ items -> items
                  _ -> [TSlot { at, start } "" false true (TArray element.ty)]
                errors = raw.errors <> element.errors
                firstError = case target, A.head slots of
                  Just t, Just x | not (restSlot x && A.length values == 1) && A.null errors && not (A.null (mismatch env.defs Assignment at (slotType x) (slotType t))) ->
                    mismatch env.defs Assignment at element.ty (slotType t)
                  _, _ -> []
            in case actual of
              TTuple _ _ | tupleOverflow position (A.length slots) ->
                append [] true (errors <> [expressionOverflow start])
              _ -> append slots (A.any restSlot slots) (errors <> firstError)
          _ ->
            let checked = case target of
                  Nothing -> infer value
                  Just t -> check (slotType t) value
            in append [checked.ty] false checked.errors
      result = foldl step { slots: [], variable: false, errors: [] } values
      -- Once a dynamic spread occurs, a fixed position in the target can
      -- be filled by any element from the remaining source expressions.
      uncertain = case A.findIndex restSlot result.slots of
        Just offset | offset < A.length prefix && A.length values > 1 && A.null result.errors ->
          let suffix = union (map (widen <<< slotType) (A.drop offset result.slots))
              checkPosition i t = case A.index values (offset + i) of
                Just e -> mismatch env.defs Assignment (first e) suffix (slotType t)
                Nothing -> []
          in A.concat (A.mapWithIndex checkPosition (A.drop offset prefix))
        _ -> []
      normalized = case A.findIndex restSlot result.slots, A.findLastIndex restSlot result.slots of
        Just left, Just right | left /= right ->
          let middle = union (map (widen <<< slotType) (A.slice left (right + 1) result.slots))
          in A.take left result.slots <> [TSlot { at: -1, start } "" false true (TArray middle)] <> A.drop (right + 1) result.slots
        _, _ -> result.slots
      ty = case normalized of
        [TSlot _ _ _ true array] -> array
        slots -> TTuple { at: start, starts: [], readonly } slots
  in { ty, errors: result.errors <> uncertain }

iterable :: Context -> Int -> Type -> Typed
iterable env = iterableType env.defs

iterableType :: Definitions -> Int -> Type -> Typed
iterableType defs at ty =
  let consume = Generators.consuming defs false 2764 at
      original = consume ty
  in if A.null original.errors then original else
       case Mapped.sequenceBound defs (resolve defs) ty of
         Just sequence -> consume sequence
         Nothing -> original

withoutUndefined :: Type -> Type
withoutUndefined TUndefined = TNever
withoutUndefined (TUnion ts) = union (map withoutUndefined ts)
withoutUndefined t = t

-- A guard can reveal more properties than a generic binding declares.
-- Spreading or destructuring that binding retains the common keys of
-- its constraint. An explicit intersection instead includes the selected
-- arm in its declaration, even if it has the same apparent type.
copiedFields :: Context -> Expr -> Type -> Maybe (Array Field)
copiedFields env source ty =
  let defs = env.defs
      explicit parameter = case source of
        Identifier _ local | Just binding <- findValue local env ->
          not (sameType binding.declared parameter)
        _ -> true
  in case ty of
    TIntersection [parameter@(TNamed _ name []), selected]
      | Just (Parameter _) <- Map.lookup name defs
      , TUnion arms <- apparent defs parameter
      , A.any (sameType selected) arms ->
          if explicit parameter then objectFields defs selected
          else
            let groups = A.mapMaybe (fieldsOf defs) arms
                common f = A.all (A.any (sameField f)) groups
            in if A.length groups == A.length arms then
                 map (A.filter common) (objectFields defs (TUnion arms))
               else Nothing
    _ -> objectFields defs ty

-- A conditional spread contributes optional keys for members present on
-- only some branches. A falsy alternative such as undefined adds no keys.
objectFields :: Definitions -> Type -> Maybe (Array Field)
objectFields defs ty = case apparent defs ty of
  -- A type parameter with an explicit any bound behaves like unknown
  -- here. A value of type any itself may always be spread.
  TAny | TNamed _ n [] <- ty, Just (Parameter _) <- Map.lookup n defs -> Nothing
  TAny -> Just []
  TNonPrimitive -> Just []
  TFunction _ _ _ -> Just []
  TNamed _ "Object" [] -> Just []
  TNamed (-2) "Function" [] -> Just []
  TNamed (-2) name [] | isJust (Library.wrapper name) -> Just []
  c@(TConditional _ _ _ _ _) ->
    let upper = conditionalUpper resolve defs 0 c
    in if sameType upper c then Nothing else objectFields defs upper
  TReadonlyArray t -> objectFields defs (TArray t)
  TTuple _ ts -> Just (A.mapWithIndex (\i t -> { at: 0, name: show i, numeric: true, kind: NamedKey, optional: optionalSlot t, ty: slotType t }) (A.takeWhile (not <<< restSlot) ts))
  TArray t -> Just [{ at: 0, name: "", kind: IndexKey false TNumber, numeric: false, optional: false, ty: t }]
  TUnion ts ->
    let contributes t = reaches defs "&&" (apparent defs t)
        isParam t = case resolve defs t of
          TNamed _ n [] | Just (Parameter _) <- Map.lookup n defs -> true
          _ -> false
        isPhantom f = f.at == -1 && f.optional && sameType (resolve defs f.ty) TUndefined
        branch t
          | not (contributes t) = Just []
          | isParam t || deferredSpread defs t = case objectFields defs t of
              Just fs -> Just fs
              Nothing -> Just []
          | otherwise = objectFields defs t
        arms = A.mapMaybe branch ts
        combine f =
          let entries = A.mapMaybe (A.find (sameField f)) arms
              real = A.filter (not <<< isPhantom) entries
              chosen = if A.null real then entries else real
          in f { ty = union (map _.ty chosen)
               , optional = A.length entries < A.length arms || A.any _.optional entries }
    in if A.length arms == A.length ts && A.any contributes ts then Just (map combine (A.nubByEq sameField (A.concat arms)))
       else Nothing
  t@(TIntersection parts) -> case fieldsOf defs t of
    Just fs -> Just (A.filter (copyable (not (isClassType 0 ty || isClassType 0 t))) fs)
    Nothing ->
      let isOpenParam p = case resolve defs p of
            TNamed _ n [] | Just (Parameter bound) <- Map.lookup n defs ->
              inferred bound || isAny (resolve defs bound) || sameType (resolve defs bound) TUnknown
            _ -> false
          nonParamParts = A.filter (not <<< isOpenParam) parts
          groups = A.mapMaybe (objectFields defs) nonParamParts
      in if A.length groups == A.length nonParamParts && not (A.null groups)
         then Just (foldl mergeIntersectFields [] groups)
         else Nothing
  t -> map (A.filter (copyable (not (isClassType 0 ty || isClassType 0 t)))) (fieldsOf defs t)
  where
  mergeIntersectFields acc fs = foldl (\prev f -> case A.findIndex (sameField f) prev of
    Just i -> fromMaybe prev (A.modifyAt i (\existing ->
      let opt = existing.optional && f.optional
          a = if not opt && existing.optional then withoutUndefined existing.ty else existing.ty
          b = if not opt && f.optional then withoutUndefined f.ty else f.ty
      in existing { ty = intersectTypes [a, b], optional = opt }) prev)
    Nothing -> A.snoc prev f) acc fs
  isClassType depth ty
    | depth > 16 = false
    | otherwise = case ty of
        TNamed _ name args -> case Map.lookup (queryKey name) defs of
          Just (AliasBody _ (TObject fs) _ _ _) | A.any isClassKey fs -> true
          _ -> case Map.lookup name defs of
            Just (Parameter bound) -> isClassType (depth + 1) bound
            Just (AliasBody [] rhs _ _ false) -> isClassType (depth + 1) rhs
            Nothing | A.elem name ["Pick", "Omit", "Partial", "Required", "Readonly"], Just firstArg <- A.head args ->
              isClassType (depth + 1) firstArg.ty
            Nothing -> false
            _ -> false
        TIntersection parts -> A.any (isClassType (depth + 1)) parts
        TObject fs -> A.any (case _ of
          { kind: ClassProperty _ _ _ } -> true
          _ -> false) fs
        _ -> false
  copyable allowMethod f = case f.kind of
    ComputedKey _ _ -> true
    AccessorKey _ -> true
    IndexKey _ _ -> true
    MethodKey -> allowMethod
    ClassProperty _ _ info -> not info.method && not info.accessor && isNamed f && isPublic f
    _ -> isNamed f && isPublic f

parameter :: Definitions -> Type -> Boolean
parameter defs (TNamed _ name []) | Just (Parameter _) <- Map.lookup name defs = true
parameter _ _ = false

-- The keys of an unconstrained parameter or deferred mapped type become
-- known at instantiation. Preserve the operand itself until then.
deferredSpread :: Definitions -> Type -> Boolean
deferredSpread defs ty = case resolve defs ty of
  TIndexed _ owner key
    | (parameter defs owner || parameter defs key), not (concreteKey (resolve defs key)) -> true
  _ -> case apparent defs ty of
    TIntersection parts | A.any (parameter defs) parts ->
      let bounds = A.partition top (map (apparent defs) parts)
      in (A.null bounds.yes || A.any concrete bounds.no) &&
         A.all (\t -> open t || concrete t) bounds.no
    t -> open t
  where
  concreteKey = case _ of
    TLiteral _ _ -> true
    TUnique _ _ -> true
    TUnion ks -> A.all concreteKey ks
    _ -> false
  open t = case t of
    TNamed _ name [] | Just (Parameter TInfer) <- Map.lookup name defs -> true
    TMapped _ -> true
    _ -> false
  -- An unknown bound contributes no fields to an intersection.
  -- It needs another operand which establishes an object constraint.
  top TUnknown = true
  top TAny = true
  top _ = false
  concrete t = case objectFields defs t of
    Just _ -> true
    Nothing -> false

-- Properties are evaluated in source order. A required later property
-- replaces an earlier one, whereas an optional one leaves both possibilities.
objectLiteral :: Context -> (Expr -> Typed) ->
  (Property -> { field :: Field, errors :: Array Diagnostic }) -> Array Property -> Typed
objectLiteral env infer property props =
  let defs = env.defs
      indexed f = case f.kind of
        IndexKey _ _ -> true
        _ -> false
      -- A spread retains only index signatures shared by both operands.
      -- Named properties overwrite earlier values. An unknown key can
      -- come from either side, so its value is the union of both types.
      mergeIndices left right =
        let join f = case A.find (sameField f) right of
              Just other -> Just (f { ty = union [f.ty, other.ty] })
              _ -> Nothing
        in A.mapMaybe join left
      add spread state field =
        let replace prev =
              if not (sameField field prev) then prev
              else if field.optional then
                prev { ty = union [prev.ty, withoutUndefined field.ty] }
              else field
            existing = A.find (sameField field) state.fields
            fields = case existing of
              Nothing -> A.snoc state.fields field
              Just _ -> map replace state.fields
            errors = case existing of
              Just prev | spread && not field.optional && A.elem prev.at state.explicit ->
                let kept = A.filter (\d -> not (d.at == prev.at && A.elem d.code [2322, 2739, 2740, 2741])) state.errors
                in A.snoc kept (diagnostic prev.at 2783 ("'" <> field.name <> "' is specified more than once, so this usage will be overwritten."))
              _ -> state.errors
        in state { fields = fields, errors = errors }
      -- A spread of A | B preserves the alternatives. Collapse an
      -- empty-object branch to optional fields, as for conditional spreads.
      mergeSpread state operandType fields =
        let writable f = case f.kind of
              -- Reading a setter-only property during object spread
              -- produces undefined, even when the setter accepts a value.
              AccessorKey a | not a.getter ->
                f { kind = if inferred a.key then NamedKey else ComputedKey false a.key, ty = TUndefined }
              _ -> if isReadonly f then copyReadonly false f else f
            combineSpreadOverloads fs =
              let combineTys a b = case a, b of
                    TIntersection xs, TIntersection ys -> TIntersection (xs <> ys)
                    TIntersection xs, _ -> TIntersection (A.snoc xs b)
                    _, TIntersection ys -> TIntersection (A.cons a ys)
                    _, _ -> TIntersection [a, b]
                  combineOne acc f = case A.findIndex (sameField f) acc of
                    Just i | Just prev <- A.index acc i, isOverloadableMethod prev.kind && isOverloadableMethod f.kind ->
                      fromMaybe acc (A.modifyAt i (\old -> old { ty = combineTys old.ty f.ty }) acc)
                    _ -> A.snoc acc f
              in foldl combineOne [] fs
            append before fs =
              let group = A.partition indexed (map writable (combineSpreadOverloads fs))
                  indices = case before.indices of
                    Nothing -> group.yes
                    Just existing -> mergeIndices existing group.yes
              in foldl (add true) (before { indices = Just indices }) group.no
            combined = append state fields
            mergeIntersectFields acc fs = foldl (\prev f -> case A.findIndex (sameField f) prev of
              Just i -> fromMaybe prev (A.modifyAt i (\existing ->
                existing { ty = intersectTypes [existing.ty, f.ty]
                         , optional = existing.optional && f.optional }) prev)
              Nothing -> A.snoc prev f) acc fs
            isEmptyOrPhantom fs = A.all (\f -> f.optional && sameType (resolve defs f.ty) TUndefined) fs
            alternatives = case apparent defs operandType of
              TUnion ts ->
                let arms = A.mapMaybe (objectFields defs) ts
                in if A.length arms == A.length ts && A.all (not <<< isEmptyOrPhantom) arms then arms else [fields]
              TIntersection parts ->
                let combinePart acc p = case resolve defs p of
                      TUnion ts ->
                        let arms = A.mapMaybe (objectFields defs) ts
                        in if A.length arms == A.length ts && A.all (not <<< isEmptyOrPhantom) arms
                              && A.length acc * A.length arms <= 64
                           then A.concatMap (\base -> map (\arm -> mergeIntersectFields base arm) arms) acc
                           else case objectFields defs p of
                             Just fs -> map (\base -> mergeIntersectFields base fs) acc
                             Nothing -> acc
                      _ -> case objectFields defs p of
                        Just fs -> map (\base -> mergeIntersectFields base fs) acc
                        Nothing -> acc
                    expanded = foldl combinePart [[]] parts
                in if A.length expanded > 1 then expanded else [fields]
              _ -> [fields]
            prior = if A.null state.cases then [state.fields] else state.cases
            extend fs = map (\arm -> (append (state { fields = fs }) arm).fields) alternatives
            cases = if A.length prior * A.length alternatives > 64 ||
                    (A.null state.cases && A.length alternatives == 1) then []
                    else A.concatMap extend prior
        in combined { cases = cases }
      step state p = case p.value of
        Spread at operand ->
          let value = infer operand
              -- Spreading a type parameter (including narrowed T & Arm or
              -- (T & Arm1) | (T & Arm2)) retains the caller's additional
              -- properties without eagerly expanding T's constraint.
              sharedUnionParam = case value.ty of
                TUnion arms | A.length arms >= 2 ->
                  let armParts = case _ of
                        TIntersection ps -> Just ps
                        _ -> Nothing
                  in case traverse armParts arms of
                    Just partLists | Just firstParts <- A.head partLists ->
                      A.find (\p -> parameter defs p && A.all (A.any (sameType p)) partLists) firstParts
                    _ -> Nothing
                _ -> Nothing
              paramFactor = case value.ty of
                TNamed _ "Omit" [owner, _] | isBuiltinDef defs "Omit" && parameter defs owner.ty -> Just value.ty
                TIntersection parts -> A.find (parameter defs) parts
                _ | parameter defs value.ty -> Just value.ty
                _ -> sharedUnionParam
              bases = case paramFactor of
                Just b -> A.snoc state.bases b
                Nothing -> state.bases
              next = state { errors = state.errors <> value.errors, bases = bases }
          in if isAny (resolve defs value.ty) then next { dynamic = true }
             else case paramFactor of
               Just b | sameType b value.ty && parameter defs value.ty ->
                 if isJust (copiedFields env operand value.ty) || deferredSpread defs value.ty
                 then next
                 else next { dynamic = true, errors = A.snoc next.errors (diagnostic at 2698 "Spread types may only be created from object types.") }
               Just b | TUnion arms <- value.ty ->
                 let stripParam = case _ of
                       TIntersection ps ->
                         case A.filter (not <<< sameType b) ps of
                           [] -> TObject []
                           [one] -> one
                           many -> TIntersection many
                       other -> other
                     stripped = union (map stripParam arms)
                 in case copiedFields env operand stripped of
                   Just fields -> mergeSpread next stripped fields
                   Nothing -> next
               Just _ | TIntersection parts <- value.ty ->
                 if not (deferredSpread defs value.ty) then
                   next { dynamic = true, errors = A.snoc next.errors (diagnostic at 2698 "Spread types may only be created from object types.") }
                 else
                   let isNarrowedUnionArm = case parts, operand of
                         [param@(TNamed _ name []), selected], Identifier _ local
                           | Just (Parameter _) <- Map.lookup name defs
                           , TUnion arms <- apparent defs param
                           , A.all (isJust <<< fieldsOf defs) arms
                           , A.any (sameType selected) arms
                           , Just binding <- findValue local env
                           , sameType binding.declared param -> true
                         _, _ -> false
                   in if isNarrowedUnionArm then
                        case copiedFields env operand value.ty of
                          Just fs -> mergeSpread next value.ty fs
                          Nothing -> next
                      else
                        let nonParams = A.filter (not <<< parameter defs) parts
                            groups = A.mapMaybe (copiedFields env operand) nonParams
                        in if A.null groups then next
                           else foldl (\st fs -> mergeSpread st (TObject fs) fs) next groups
               _ | TIndexed _ _ key <- resolve defs value.ty, parameter defs key, deferredSpread defs value.ty ->
                 mergeSpread (next { bases = A.snoc state.bases value.ty }) value.ty []
               _ -> case copiedFields env operand value.ty of
                 Just fields -> mergeSpread next value.ty fields
                 Nothing | deferredSpread defs value.ty ->
                   mergeSpread (next { bases = A.snoc state.bases value.ty }) value.ty []
                 Nothing -> next { dynamic = true, errors = A.snoc next.errors (diagnostic at 2698 "Spread types may only be created from object types.") }
        _ ->
          let part = property p
              updated = add false (state { errors = state.errors <> part.errors, explicit = A.snoc state.explicit p.at }) part.field
              update fs = (add false (state { fields = fs }) part.field).fields
          in updated { cases = map update state.cases, indices = Just [] }
      result = foldl step { fields: [], indices: Nothing, cases: [], errors: [], explicit: [], dynamic: false, bases: [] } props
      object fs = case result.indices of
        Just signatures | not (A.null signatures) -> TObject (signatures <> fs)
        _ -> TObject fs
      shape = if A.null result.cases then object result.fields else union (map object result.cases)
      ty | result.dynamic = TAny
         | A.null result.bases = shape
         | TObject [] <- shape, [only] <- result.bases = only
         | otherwise = TIntersection (A.snoc result.bases shape)
  in { ty, errors: result.errors }
