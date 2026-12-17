module Typurs.Check.Generators
  ( consuming, signature, Evidence, suspend, collect, inferredType ) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Async as Async
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Iterators (Channels, generatorType)
import Typurs.Check.Relation (Use(..), assignable, fieldsOf, intersect, mismatch)
import Typurs.Check.Scope (Context, Typed, ok)
import Typurs.Check.Types
import Typurs.Syntax (Diagnostic, Expr(..), Stmt(..), Type(..))

type Evidence = { item :: Type, input :: Type, exact :: Boolean }
type Check = Context -> Use -> Int -> Type -> Expr -> Typed

unknown :: Channels
unknown = { yielded: TAny, returned: TAny, input: TUnknown }

-- Every resumption must be valid at every suspension point.
meet :: Definitions -> Type -> Type -> Type
meet defs a b = case a, b of
  TInfer, _ -> b
  _, TInfer -> a
  TUnknown, _ -> b
  _, TUnknown -> a
  _, _ | assignable defs a b -> a
  _, _ | assignable defs b a -> b
  TObject _, TObject _ -> intersect defs [a,b]
  _, _ -> TNever

combine :: Definitions -> Array Channels -> Maybe Channels
combine defs parts
  | A.null parts = Nothing
  | otherwise = Just
      { yielded: union (map _.yielded parts)
      , returned: union (map _.returned parts)
      , input: foldl (meet defs) TUnknown (map _.input parts) }

-- Prefer the symbol method when a type is both iterable and an iterator.
-- A standalone next method suffices for a generator's declared return type,
-- but yield* and consumers must be able to acquire the iterator.
protocol :: Definitions -> Boolean -> Boolean -> Type -> Maybe Channels
protocol defs async annotation ty =
  let expand = resolve defs
      builtin t = Just { yielded: t, returned: TUndefined, input: TUnknown }
      method f = case expand f.ty of
        TFunction _ ps result | not f.optional && required ps == 0 -> Just result
        _ -> Nothing
      resultValue finished value = case expand value of
        TObject fs ->
          let done = case fieldNamed "done" fs of
                Just {ty: TLiteral "true" TBoolean} -> true
                _ -> false
          in if done == finished then map _.ty (fieldNamed "value" fs) else Nothing
        _ -> Nothing
      next members = do
        step <- fieldNamed "next" members
        case expand step.ty of
          TFunction _ ps output | not step.optional ->
            let result = if async then (Async.unwrap expand union 0 0 output).ty else output
                input = case A.head ps of
                  Just { rest: true, ty: TUnion [TTuple _ [], TTuple _ [t]] } -> t
                  Just p -> optional p.optional p.ty
                  _ -> TUnknown
            in case result of
              TNamed _ "IteratorResult" args ->
                Just ((Iterators.channels "IteratorResult" (map _.ty args)) { input = input })
              _ ->
                let parts = case expand result of
                      TUnion ts -> ts
                      other -> [other]
                    items = A.mapMaybe (resultValue false) parts
                    finishes = A.mapMaybe (resultValue true) parts
                in if A.null items && A.null finishes then Nothing
                   else Just {yielded: union items, returned: union finishes, input}
          _ -> Nothing
      get fs key = do
        iterator <- indexField expand key fs >>= method
        case iterator of
          TNamed pos name args | (pos == -2 || not (Map.member name defs)) &&
            (Iterators.generic name || name == "MapIterator" || name == "SetIterator") ->
            Just (Iterators.channels name (map _.ty args))
          _ -> fieldsOf defs iterator >>= next
      fields fs = case get fs (if async then Iterators.asyncKey else Iterators.key) of
        Just result -> Just result
        Nothing | async && not annotation -> get fs Iterators.key
        Nothing | annotation -> next fs
        _ -> Nothing
  in case widen (apparent defs ty) of
    TAny -> Just (unknown { input = TAny })
    TArray t -> builtin t
    TReadonlyArray t -> builtin t
    TTuple _ ts -> builtin (tupleElement ts)
    TString -> builtin TString
    TObject fs -> fields fs
    TUnion ts ->
      let parts = A.mapMaybe (protocol defs async annotation) ts
      in if annotation || A.length parts == A.length ts then combine defs parts else Nothing
    TIntersection ts -> case fieldsOf defs ty of
      Just fs -> fields fs
      _ -> A.findMap (protocol defs async annotation) ts
    _ -> Nothing

-- For-await and async delegation adopt the values produced by sync
-- iterators as well. The argument sent to next() is never awaited.
iterate :: Definitions -> Boolean -> Int -> Type -> { types :: Channels, errors :: Array Diagnostic }
iterate defs async at ty = case protocol defs async false ty of
  Just types | async ->
    let unwrap = Async.unwrap (resolve defs) union at 1320
        item = unwrap types.yielded
        result = unwrap types.returned
    in { types: types { yielded = item.ty, returned = result.ty }, errors: item.errors <> result.errors }
  Just types -> { types, errors: [] }
  Nothing ->
    let requirement = if async then "'[Symbol.asyncIterator]()' method that returns an async iterator."
                      else "'[Symbol.iterator]()' method that returns an iterator."
    in { types: unknown, errors: [diagnostic at (if async then 2504 else 2488)
           ("Type '" <> describeType ty <> "' must have a " <> requirement)] }

consuming :: Definitions -> Boolean -> Int -> Int -> Type -> Typed
consuming defs _ 2764 _ ty | TNever <- resolve defs ty = ok TNever
consuming defs async code at ty =
  let result = iterate defs async at ty
      input = result.types.input
      operation = if code == 2763 then "for-of" else if code == 2764 then "array spread" else "array destructuring"
      errors = if assignable defs TUndefined input then result.errors else
        [diagnostic at code ("Cannot iterate value because the 'next' method of its iterator expects type '" <>
          describeType input <> "', but " <> operation <> " will always send 'undefined'.")]
  in { ty: result.types.yielded, errors }

signature :: Definitions -> Boolean -> Int -> Type -> Type ->
  { explicit :: Boolean, types :: Channels, errors :: Array Diagnostic }
signature defs async at result target =
  let explicit = not (inferred result)
      context t = case resolve defs t of
        TFunction _ _ r -> protocol defs async true r
        TUnion ts -> combine defs (A.mapMaybe context ts)
        _ -> Nothing
      fallback = {yielded: TInfer, returned: TInfer, input: TInfer}
      types = if explicit then fromMaybe unknown (protocol defs async true result)
              else fromMaybe fallback (context target)
      errors = if not explicit then [] else case resolve defs result of
        TVoid -> [diagnostic at 2505 "A generator cannot have a 'void' type annotation."]
        _ -> mismatch defs Assignment at (generatorType async types) result
  in { explicit, types, errors }

-- A suspension sends a value out and receives a different type back.
-- Delegation forwards next arguments and evaluates to the delegate's
-- completion value, never to its element type.
suspend :: Check -> Context -> Type -> Boolean -> Int -> String -> Expr ->
  { value :: Typed, evidence :: Evidence }
suspend check env context discarded at op operand =
  let delegate = op == "yield*"
      whereAt = first operand
      evaluate target = check env Assignment whereAt target operand
      answer item input exact ty errors =
        { value: {ty, errors}, evidence: {item, input, exact} }
      contextual = case _ of
        Arrow _ _ _ _ _ _ -> true
        ObjectLit _ _ -> true
        ArrayLit _ values -> A.any contextual values
        _ -> false
  in case env.generator of
    Nothing ->
      let raw = evaluate TInfer
      in answer TAny TInfer false TAny
         (A.cons (diagnostic at 1163 "A 'yield' expression is only allowed in a generator body.") raw.errors)
    Just g | delegate ->
      let hint = case operand of
            _ | inferred g.types.yielded -> TInfer
            ArrayLit _ _ | contextual operand -> TArray g.types.yielded
            ObjectLit _ _ -> TNamed (-2) "Iterable" [{at: -1, ty: g.types.yielded}]
            Call _ (Arrow _ _ _ _ spec _) _ _ | spec.generator ->
              TNamed (-2) (if spec.async then "AsyncIterable" else "Iterable") [{at: -1, ty: g.types.yielded}]
            _ -> TInfer
          -- A zero-argument generic factory can infer type arguments
          -- from the delegate's output and the use of its completion.
          raw = case operand of
            Call pos fn [] [] | not (inferred g.types.yielded), Identifier _ _ <- fn
              , TFunction names [] (TNamed _ name args) <- resolve env.defs (check env Assignment pos TInfer fn).ty
              , not (A.null names), name == "Generator" || name == "AsyncGenerator" ->
                let actual = [g.types.yielded, context, g.types.input]
                    infer p =
                      let matches arg = case arg.ty of
                            TNamed _ n [] -> n == p.name
                            _ -> false
                          fallback = if inferred p.defaultType then TUnknown else p.defaultType
                          ty = case A.findIndex matches args >>= A.index actual of
                            Just t | not (inferred t) && (inferred p.constraint || assignable env.defs t p.constraint) -> t
                            _ -> fallback
                      in { at: pos, ty }
                in check env Assignment whereAt TInfer (Call pos fn (map infer names) [])
            _ -> evaluate hint
          source = iterate env.defs env.async whereAt raw.ty
          types = source.types
          output = if g.explicit then mismatch env.defs Assignment whereAt types.yielded g.types.yielded else []
          sent = g.types.input
          input = if inferred sent || assignable env.defs sent types.input then [] else
            [diagnostic whereAt 2766 ("Cannot delegate iteration to value because the 'next' method of its iterator expects type '" <>
              describeType types.input <> "', but the containing generator will always send '" <> describeType sent <> "'.")]
      in answer types.yielded types.input false types.returned (raw.errors <> source.errors <> output <> input)
    Just g ->
      let hint = if (g.explicit && not env.async) || contextual operand then g.types.yielded else TInfer
          raw = evaluate hint
          adopted = if env.async then Async.unwrap (resolve env.defs) union whereAt 1320 raw.ty else ok raw.ty
          output = if g.explicit && inferred hint then mismatch env.defs Assignment whereAt adopted.ty g.types.yielded else []
          exact = case operand of
            Cast _ _ _ -> true
            _ -> false
          input = if inferred g.types.input then context else g.types.input
          implicit = if discarded || g.explicit || not (isAny input) then [] else
            [diagnostic at 7057 "'yield' expression implicitly results in an 'any' type because its containing generator lacks a return-type annotation."]
      in answer adopted.ty input exact (if inferred input then TAny else input)
         (raw.errors <> adopted.errors <> output <> implicit)

-- Collect evidence only for inferred generators, in each statement's
-- lexical flow scope. Nested statements are collected by their own flow
-- and nested functions are independent generators.
collect :: Check -> Context -> Stmt -> Array Evidence
collect check env stmt =
  let infer e = (check env Assignment (first e) TInfer e).ty
      walk e = visit TInfer e
      visit target expr = case expr of
        Unary at op x | op == "yield" || op == "yield*" ->
          A.cons (suspend check env target true at op x).evidence (walk x)
        Unary _ _ x -> walk x
        Binary _ "=" lhs rhs -> walk lhs <> visit (infer lhs) rhs
        Binary _ _ x y -> walk x <> walk y
        Conditional _ test yes no -> walk test <> visit target yes <> visit target no
        Cast _ e ty -> visit ty e
        Satisfies _ e ty -> visit ty e
        Template _ t -> A.concatMap walk t.values
        ObjectLit _ fields -> A.concatMap (walk <<< _.value) fields
        ArrayLit _ values -> A.concatMap walk values
        Spread _ x -> walk x
        Chain _ _ x -> walk x
        Optional x -> walk x
        Member _ obj _ -> walk obj
        Index _ obj key -> walk obj <> walk key
        Call _ fn _ args -> walk fn <> A.concatMap walk args
        New _ fn _ args -> walk fn <> A.concatMap walk args
        _ -> []
  in case stmt of
    Expression e -> walk e
    Var _ _ _ annotation e -> visit annotation e
    Destructure _ _ annotation e -> visit annotation e
    Return _ e -> visit env.result e
    Throw e -> walk e
    If cond _ _ -> walk cond.expr
    ForEach _ _ _ _ _ e _ -> walk e
    Loop _ cond step _ -> walk cond.expr <> walk step
    Switch subject clauses -> walk subject <> A.concatMap (walk <<< _.test) clauses
    _ -> []

inferredType :: Definitions -> Boolean -> Array Evidence -> Type -> Type
inferredType defs async evidence returned =
  let input = foldl (meet defs) TUnknown (map _.input evidence)
      items = map _.item evidence
      hasTrue = A.any (sameType (TLiteral "true" TBoolean)) items
      hasFalse = A.any (sameType (TLiteral "false" TBoolean)) items
      covered = case _ of
        TLiteral _ TBoolean | hasTrue && hasFalse -> true
        TLiteral _ primitive -> A.any (sameType primitive) items
        _ -> false
      raw = union (A.filter (not <<< covered) items <> (if hasTrue && hasFalse then [TBoolean] else []))
      yielded = if A.any _.exact evidence then raw else widen raw
  in generatorType async { yielded, returned, input }
