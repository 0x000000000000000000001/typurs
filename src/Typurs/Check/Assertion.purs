module Typurs.Check.Assertion (constant, asserted, writable) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Typurs.Check.Bindings (propertyErrors)
import Typurs.Check.ObjectKeys as ObjectKeys
import Typurs.Check.Interpolation as Interpolation
import Typurs.Check.Relation (fieldsOf)
import Typurs.Check.Scope (Context, Typed, ok)
import Typurs.Check.Spread (iterable, isSpread, objectLiteral)
import Typurs.Check.Types
import Typurs.Syntax (Expr(..), FieldKind(..), Type(..))

asserted :: Expr -> Boolean
asserted (Cast _ _ (TNamed _ "const" [])) = true
asserted _ = false

-- Const context descends through the syntax of a literal. It never makes
-- an existing value referenced from that literal deeply immutable.
constant :: Context -> (Expr -> Typed) -> Int -> Expr -> Typed
constant env infer at expr =
  let result = visit expr
      valid = case expr of
        Literal _ _ TString -> true
        Literal _ _ TNumber -> true
        Literal _ _ TBoolean -> true
        Template _ _ -> true
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Unary _ op (Literal _ _ TNumber) -> op == "-" || op == "+"
        Member _ _ _ -> enum
        Index _ _ _ -> enum
        _ -> false
      enum = case result.ty of
        TEnumMember _ _ _ _ -> true
        _ -> false
      error = diagnostic at 1355 "A 'const' assertion can only be applied to references to enum members, or string, number, boolean, array, or object literals."
  in if valid then result else result { errors = A.cons error result.errors }
  where
  visit :: Expr -> Typed
  visit = case _ of
    Template _ template -> Interpolation.evaluate env infer true template
    ObjectLit _ raw ->
      let keys = ObjectKeys.prepare env.defs raw
          props = keys.props
          property p =
            let value = visit p.value
            in { field: { at: p.at, numeric: p.numeric, kind: ObjectKeys.kind p, name: p.name, optional: false, ty: value.ty }
               , errors: value.errors }
          result = objectLiteral env.defs visit property props
          readonly = copyReadonly true
          ty = case result.ty of
            TObject fs -> TObject (map readonly fs)
            _ -> result.ty
      in { ty, errors: keys.errors <> propertyErrors (A.filter (not <<< isSpread <<< _.value) props) <> result.errors }
    ArrayLit _ xs ->
      let part = case _ of
            Spread _ value ->
              let result = visit value
              in case apparent env.defs result.ty of
                TTuple _ elements -> { types: map slotType elements, fixed: not (A.any restSlot elements), errors: result.errors }
                _ ->
                  let element = iterable env (first value) result.ty
                  in { types: [element.ty], fixed: false, errors: result.errors <> element.errors }
            x ->
              let result = visit x
              in { types: [result.ty], fixed: true, errors: result.errors }
          parts = map part xs
          ts = A.concatMap _.types parts
      in { ty: if A.all _.fixed parts then TTuple true ts else TReadonlyArray (union ts)
         , errors: A.concatMap _.errors parts }
    Unary _ "-" (Literal _ raw TNumber) -> ok (TLiteral ("-" <> raw) TNumber)
    Unary _ "+" (Literal _ raw TNumber) -> ok (TLiteral raw TNumber)
    value -> infer value

-- A type parameter may be instantiated with narrower properties than
-- its constraint. A string or symbol index signature alone permits reads,
-- while declared properties and numeric array-like slots remain writable.
genericIndex :: Definitions -> Type -> Type -> Boolean
genericIndex defs owner key = case resolve defs owner of
  TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs -> needsIndex (apparent defs key)
  _ -> false
  where
  needsIndex (TUnion keys) = A.any (needsIndex <<< apparent defs) keys
  needsIndex k =
    let named fs = case k of
          TLiteral raw _ -> isJust (fieldNamed (unquote raw) fs)
          _ -> false
        numeric f = case f.kind of
          IndexKey _ ty -> case resolve defs ty of
            TNumber -> indexAccepts TNumber k
            _ -> false
          _ -> false
        explicit = case _ of
          TObject fs -> named fs || A.any numeric fs
          TArray _ -> indexAccepts TNumber k
          TReadonlyArray _ -> indexAccepts TNumber k
          TTuple _ _ -> indexAccepts TNumber k
          _ -> false
        indexed = case _ of
          TObject fs -> isJust (indexField (resolve defs) k fs)
          _ -> false
        parts = case apparent defs owner of
          TIntersection ts -> map (apparent defs) ts
          ty -> [ty]
    in not (A.any explicit parts) && A.any indexed parts

-- Read-only properties are checked on writes only. A dynamic readonly
-- array index points at the receiver; a known tuple slot is a named key.
writable :: Context -> Maybe String -> Expr -> Int -> Int -> Type -> Type -> Typed -> Typed
writable env member obj start at owner key result =
  let defs = env.defs
      initializing field = case obj, field.kind of
        Identifier _ "this", ClassProperty cls _ _ -> env.constructorFn == env.fn && env.className == cls
        _, _ -> false
      denied name = { ty: TAny, errors: A.snoc result.errors
        (diagnostic at 2540 ("Cannot assign to '" <> name <> "' because it is a read-only property.")) }
      -- A writable declared member shadows even a readonly dictionary.
      -- Use the same numeric-before-string lookup as reads.
      restricted fs k = case k of
        TUnion keys -> A.any (restricted fs) keys
        TLiteral raw _ | isJust (fieldNamed (unquote raw) fs) -> false
        _ -> case indexField (resolve defs) k fs of
          Just {kind: IndexKey true _} -> true
          _ -> false
      readonlyIndex = result { errors = A.cons
        (diagnostic start 2542 ("Index signature in type '" <> describeType owner <> "' only permits reading.")) result.errors }
  in case apparent defs owner, key of
    t, TLiteral raw TString | isReadonlyArray t && unquote raw == "length" -> denied "length"
    TTuple true ts, _ | Just i <- tuplePosition key, isJust (A.index ts i) -> denied (show i)
    t, _ | isReadonlyArray t && indexAccepts TNumber key -> readonlyIndex
    _, TLiteral raw _ | Just fs <- fieldsOf defs owner, Just field <- fieldNamed (unquote raw) fs, isReadonly field && not (initializing field) -> denied field.name
    _, TUnique _ _ | Just fs <- fieldsOf defs owner, Just field <- indexField (resolve defs) key fs,
                      ComputedKey true _ <- field.kind -> denied ("[" <> field.name <> "]")
    _, _ | Just fs <- fieldsOf defs owner, restricted fs (resolve defs key) -> readonlyIndex
    _, _ | A.null result.errors && genericIndex defs owner key -> case member, resolve defs key of
      Just name, _ -> { ty: TAny, errors: [diagnostic at 2339 ("Property '" <> name <> "' does not exist on type '" <> describeType owner <> "'.")] }
      _, TNamed _ k [] | Just (Parameter _) <- Map.lookup k defs -> result { ty = TIndexed at owner key }
      _, _ -> { ty: TAny, errors: [diagnostic start 2862 ("Type '" <> describeType owner <> "' is generic and can only be indexed for reading.")] }
    _, _ -> result
