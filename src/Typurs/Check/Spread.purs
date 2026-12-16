module Typurs.Check.Spread (isSpread, tupleLiteral, iterable, iterableType, objectLiteral, objectFields, withoutUndefined) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Typurs.Check.Relation (Use(..), fieldsOf, mismatch)
import Typurs.Check.Scope (Context, Typed, invalid, ok)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr(..), Field, FieldKind(..), Property, Type(..))

isSpread :: Expr -> Boolean
isSpread (Spread _ _) = true
isSpread _ = false

-- Preserve fixed positions when expanding a spread in tuple context.
-- A spread with unknown length introduces a rest slot, leaving any suffix
-- after it available to the structural tuple relation.
tupleLiteral :: Context -> (Expr -> Typed) -> (Type -> Expr -> Typed) -> Boolean -> Array Type -> Array Expr -> Typed
tupleLiteral env infer check readonly expected values =
  let prefix = A.takeWhile (not <<< restSlot) expected
      step state value =
        let position = A.length state.slots
            target = if state.variable then Nothing else A.index prefix position
            append slots variable errors =
              { slots: state.slots <> slots, variable: state.variable || variable, errors: state.errors <> errors }
        in case value of
          Spread at operand ->
            let raw = infer operand
                element = iterable env (first operand) raw.ty
                slots = case apparent env.defs raw.ty of
                  TTuple _ items -> items
                  _ -> [TSlot at "" false true (TArray element.ty)]
                errors = raw.errors <> element.errors
                firstError = case target, A.head slots of
                  Just t, Just x | not (restSlot x && A.length values == 1) && A.null errors && not (A.null (mismatch env.defs Assignment at (slotType x) (slotType t))) ->
                    mismatch env.defs Assignment at element.ty (slotType t)
                  _, _ -> []
            in append slots (A.any restSlot slots) (errors <> firstError)
          _ ->
            let checked = case target of
                  Nothing -> infer value
                  Just t -> check (slotType t) value
            in append [checked.ty] false checked.errors
      result = foldl step { slots: [], variable: false, errors: [] } values
      -- Once a dynamic spread occurs, a fixed position in the target can
      -- be filled by any element from the remaining source expressions.
      uncertain = case A.findIndex restSlot result.slots of
        Just start | start < A.length prefix && A.length values > 1 && A.null result.errors ->
          let suffix = union (map (widen <<< slotType) (A.drop start result.slots))
              checkPosition i t = case A.index values (start + i) of
                Just e -> mismatch env.defs Assignment (first e) suffix (slotType t)
                Nothing -> []
          in A.concat (A.mapWithIndex checkPosition (A.drop start prefix))
        _ -> []
      normalized = case A.findIndex restSlot result.slots, A.findLastIndex restSlot result.slots of
        Just left, Just right | left /= right ->
          let middle = union (map (widen <<< slotType) (A.slice left (right + 1) result.slots))
          in A.take left result.slots <> [TSlot (-1) "" false true (TArray middle)] <> A.drop (right + 1) result.slots
        _, _ -> result.slots
      ty = case normalized of
        [TSlot _ _ _ true array] -> array
        slots -> TTuple readonly slots
  in { ty, errors: result.errors <> uncertain }

iterable :: Context -> Int -> Type -> Typed
iterable env = iterableType env.defs

iterableType :: Definitions -> Int -> Type -> Typed
iterableType defs at ty = case widen (apparent defs ty) of
  TTuple _ ts -> ok (tupleElement ts)
  TReadonlyArray t -> ok t
  TArray t -> ok t
  TIntersection ts | Just member <- A.find isArray ts -> iterableType defs at member
  TString -> ok TString
  TAny -> ok TAny
  TNever -> ok TNever
  TObject fs | Just t <- iteratorElement defs fs -> ok t
  TUnion ts ->
    let values = map (iterableType defs at) ts
    in { ty: union (map _.ty values), errors: A.concatMap _.errors values }
  _ -> invalid (diagnostic at 2488 ("Type '" <> describeType ty <> "' must have a '[Symbol.iterator]()' method that returns an iterator."))

  where
  isArray (TArray _) = true
  isArray (TReadonlyArray _) = true
  isArray (TTuple _ _) = true
  isArray _ = false

iteratorElement :: Definitions -> Array Field -> Maybe Type
iteratorElement defs fs = do
  method <- indexField (resolve defs) Iterators.key fs
  iterator <- result method
  case Iterators.resultElement iterator of
    Just t -> Just t
    Nothing -> do
      members <- fieldsOf defs iterator
      item <- fieldNamed "next" members >>= result
      value item
  where
  result f = case resolve defs f.ty of
    TFunction _ ps t | required ps == 0 && not f.optional -> Just t
    _ -> Nothing
  value item = case resolve defs item of
    TObject fields -> map _.ty (fieldNamed "value" fields)
    TUnion parts ->
      let yielded t = case resolve defs t of
            TObject fields -> case fieldNamed "done" fields of
              Just {ty: TLiteral "true" TBoolean} -> Nothing
              _ -> map _.ty (fieldNamed "value" fields)
            _ -> Nothing
          values = A.mapMaybe yielded parts
      in if A.null values then Nothing else Just (union values)
    _ -> Nothing

withoutUndefined :: Type -> Type
withoutUndefined TUndefined = TNever
withoutUndefined (TUnion ts) = union (map withoutUndefined ts)
withoutUndefined t = t

-- A conditional spread contributes optional keys for members present on
-- only some branches. A falsy alternative such as undefined adds no keys.
objectFields :: Definitions -> Type -> Maybe (Array Field)
objectFields defs ty = case apparent defs ty of
  TAny -> Just []
  TNonPrimitive -> Just []
  TFunction _ _ _ -> Just []
  TReadonlyArray t -> objectFields defs (TArray t)
  TTuple _ ts -> Just (A.mapWithIndex (\i t -> { at: 0, name: show i, numeric: true, kind: NamedKey, optional: optionalSlot t, ty: slotType t }) (A.takeWhile (not <<< restSlot) ts))
  TArray t -> Just [{ at: 0, name: "", kind: IndexKey false TNumber, numeric: false, optional: false, ty: t }]
  TUnion ts ->
    let branch = case _ of
          TNull -> Just []
          TUndefined -> Just []
          TLiteral "false" TBoolean -> Just []
          TLiteral "0" TNumber -> Just []
          t -> objectFields defs t
        arms = A.mapMaybe branch ts
        combine f =
          let entries = A.mapMaybe (A.find (sameField f)) arms
          in f { ty = union (map _.ty entries)
               , optional = A.length entries < A.length arms || A.any _.optional entries }
    in if A.length arms == A.length ts then Just (map combine (A.nubByEq sameField (A.concat arms)))
       else Nothing
  t -> map (A.filter copyable) (fieldsOf defs t)
  where
  copyable f = case f.kind of
    ComputedKey _ _ -> true
    IndexKey _ _ -> true
    MethodKey -> false
    _ -> isNamed f && isPublic f

-- Properties are evaluated in source order. A required later property
-- replaces an earlier one, whereas an optional one leaves both possibilities.
objectLiteral :: Definitions -> (Expr -> Typed) ->
  (Property -> { field :: Field, errors :: Array Diagnostic }) -> Array Property -> Typed
objectLiteral defs infer property props =
  let add spread state field =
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
                A.snoc state.errors (diagnostic prev.at 2783 ("'" <> field.name <> "' is specified more than once, so this usage will be overwritten."))
              _ -> state.errors
        in state { fields = fields, errors = errors }
      -- A spread of A | B preserves the alternatives. Collapse an
      -- empty-object branch to optional fields, as for conditional spreads.
      mergeSpread state operandType fields =
        let writable f = if isReadonly f then copyReadonly false f else f
            append before fs = foldl (add true) before (map writable fs)
            combined = append state fields
            alternatives = case apparent defs operandType of
              TUnion ts ->
                let arms = A.mapMaybe (objectFields defs) ts
                in if A.length arms == A.length ts && A.all (not <<< A.null) arms then arms else [fields]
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
              -- Spreading a type parameter retains the caller's additional
              -- properties, even if its constraint lists none of them.
              bases = case value.ty of
                TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs -> A.snoc state.bases value.ty
                _ -> state.bases
              next = state { errors = state.errors <> value.errors, bases = bases }
          in if isAny (resolve defs value.ty) then next { dynamic = true }
             else case objectFields defs value.ty of
               Just fields -> mergeSpread next value.ty fields
               Nothing -> next { dynamic = true, errors = A.snoc next.errors (diagnostic at 2698 "Spread types may only be created from object types.") }
        _ ->
          let part = property p
              updated = add false (state { errors = state.errors <> part.errors, explicit = A.snoc state.explicit p.at }) part.field
              update fs = (add false (state { fields = fs }) part.field).fields
          in updated { cases = map update state.cases }
      result = foldl step { fields: [], cases: [], errors: [], explicit: [], dynamic: false, bases: [] } props
      shape = if A.null result.cases then TObject result.fields else union (map TObject result.cases)
      ty | result.dynamic = TAny
         | A.null result.bases = shape
         | otherwise = TIntersection (A.snoc result.bases shape)
  in { ty, errors: result.errors }
