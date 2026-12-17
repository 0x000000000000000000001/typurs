module Typurs.Check.Destructure (destructure) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String.Common (joinWith)
import Typurs.Check.Relation (Use(..))
import Typurs.Check.Scope (Context, Scope, Typed, invalid, ok, variable)
import Typurs.Check.Spread (isSpread, objectFields, withoutUndefined)
import Typurs.Check.Generators as Generators
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Expr(..), Type(..))

type Check = Context -> Use -> Int -> Type -> Expr -> Typed

-- The initializer is checked as one expression. Then walk the pattern
-- left to right, binding each name before checking later defaults.
destructure :: Check -> Context -> String -> Expr -> Type -> Expr -> Scope
destructure check env storage pattern annotation value =
  let names = bindings pattern
      at = first pattern
      pending = case names of
        [one] -> env { initializing = one.at }
        _ -> env
      source = case value of
        Missing _ | storage == "parameter" -> ok (if inferred annotation then TAny else annotation)
        Missing _ ->
          let implicit b = diagnostic b.at 7031 ("Binding element '" <> b.name <> "' implicitly has an 'any' type.")
          in { ty: TAny, errors: [diagnostic at 1182 "A destructuring declaration must have an initializer."]
                 <> (if inferred annotation then map implicit names else []) }
        _ -> check pending Assignment at annotation value
      initial = { env, errors: typeErrors env.defs annotation <> source.errors }
      annotated = not (inferred annotation)
  in if annotated then visit initial pattern annotation (Missing at)
     else visit initial pattern source.ty value
  where
  defs = env.defs
  infer ctx e = check ctx Assignment (first e) TInfer e
  note state issue = state { errors = A.snoc state.errors issue }
  restPosition state x i count = if i + 1 == count then state else
    note state (diagnostic (first x) 2462 "A rest element must be last in a destructuring pattern.")
  defaulted (Binary _ "=" _ _) = true
  defaulted _ = false

  visit :: Scope -> Expr -> Type -> Expr -> Scope
  visit state target ty source = case target of
    Identifier at name ->
      let actual = if storage == "const" || storage == "parameter" then ty else widen ty
          result = variable state.env at storage name actual true
      in result { errors = state.errors <> result.errors }
    Binary _ "=" lhs rhs ->
      let present = withoutUndefined (resolve defs ty)
          expected = case rhs of
            _ | inferred annotation -> TInfer
            ArrayLit _ _ -> present
            ObjectLit _ _ -> present
            _ -> ty
          fallback = check (state.env { initializing = first lhs }) Assignment (first lhs) expected rhs
          t = if inferred annotation then union [present, fallback.ty]
              else case fallback.ty of
                TUndefined -> ty
                _ -> present
      in visit (state { errors = state.errors <> fallback.errors }) lhs t source
    ObjectLit _ props ->
      let names = map _.name (A.filter (not <<< isSpread <<< _.value) props)
          fresh = case source of
            ObjectLit _ _ -> true
            _ -> false
          extra = case source of
            ObjectLit _ values | not (A.null props) && not (A.any (isSpread <<< _.value) props) ->
              case A.find (\p -> not (isSpread p.value || A.elem p.name names)) values of
                Just p -> note state (diagnostic p.at 2353 ("Object literal may only specify known properties, and '" <>
                  p.name <> "' does not exist in type '{ " <> joinWith " " (map (\n -> n <> ": any;") names) <> " }'."))
                Nothing -> state
            _ -> state
          member acc pair =
            let p = pair.prop
                key = TLiteral (show p.name) TString
                child = case source of
                  ObjectLit _ values -> case A.find (\q -> q.name == p.name && not (isSpread q.value)) values of
                    Just q -> q.value
                    Nothing -> Missing p.at
                  _ -> Missing p.at
            in case p.value of
              Spread _ lhs ->
                let result = if isAny ty then ok TAny else case objectFields defs ty of
                      Just fs -> ok (TObject (A.filter (\f -> not (isNamed f && A.elem f.name names)) fs))
                      Nothing -> invalid (diagnostic (first lhs) 2700 "Rest types may only be created from object types.")
                    next = restPosition acc lhs pair.i (A.length props)
                in visit (next { errors = next.errors <> result.errors }) lhs result.ty (Missing p.at)
              lhs ->
                let result = case project (apparent defs) (widen (apparent defs ty)) key of
                      Just t -> ok t
                      Nothing | fresh && defaulted lhs, TObject _ <- apparent defs ty -> ok TUndefined
                      Nothing -> invalid (diagnostic p.at 2339 ("Property '" <> p.name <> "' does not exist on type '" <> render ty <> "'."))
                in visit (acc { errors = acc.errors <> result.errors }) lhs result.ty child
      in foldl member extra (A.mapWithIndex (\i prop -> { i, prop }) props)
    ArrayLit at slots ->
      let element = Generators.consuming state.env.defs false 2765 at ty
          start = state { errors = state.errors <> element.errors }
          -- A fresh array matched against a pattern supplies positional
          -- evidence. A stored array supplies only its element type.
          tuple = case apparent defs ty, source of
            TTuple _ ts, _ -> Just (map (\t -> { ty: t, value: Missing at }) ts)
            _, ArrayLit _ xs | not (A.any isSpread xs) ->
              Just (map (\x -> { ty: widen (infer state.env x).ty, value: x }) xs)
            _, _ -> Nothing
          part acc pair =
            let i = pair.i
                absent = Missing at
                read t child = visit acc pair.slot t child
            in case pair.slot of
              Missing _ -> acc
              Spread _ lhs ->
                let rest = case tuple of
                      Just xs ->
                        let ts = map _.ty xs
                        in case A.findIndex restSlot ts of
                          Just pos | i >= pos && pos == A.length ts - 1 -> TArray (tupleElement (A.drop pos ts))
                          _ -> TTuple false (A.drop i ts)
                      Nothing -> TArray element.ty
                in visit (restPosition acc lhs i (A.length slots)) lhs rest absent
              _ -> case tuple of
                Nothing -> read (optional env.noUncheckedIndexedAccess element.ty) absent
                Just xs -> case tupleAt env.noUncheckedIndexedAccess (map _.ty xs) i of
                  Just x -> read x (fromMaybe absent (map _.value (A.index xs i)))
                  Nothing | defaulted pair.slot -> read TUndefined absent
                  Nothing ->
                    let msg = "Tuple type '[" <> joinWith ", " (map (render <<< _.ty) xs) <> "]' of length '" <>
                          show (A.length xs) <> "' has no element at index '" <> show i <> "'."
                    in visit (note acc (diagnostic (first pair.slot) 2493 msg)) pair.slot TUndefined absent
      in foldl part start (A.mapWithIndex (\i slot -> { i, slot }) slots)
    _ -> state
