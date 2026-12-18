module Typurs.Check.Types
  ( module Model, minimumArguments, resolve, diagnosticType, inferencePattern, resolveTupleOperand, tupleTooLarge, resolveField, apparent, includesSymbol, propertyField, isKeyOf ) where

import Prelude
import Typurs.Memo (ComparisonInput(..), reuseComparison, reuseExpansion, reuseResolution)
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Async as Async
import Typurs.Check.Conditional as Conditional
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Web as Web
import Typurs.Check.Structural as Structural
import Typurs.Check.Library as Library
import Typurs.Check.Template as Template
import Typurs.Check.Mapped as Mapped
import Typurs.Check.TypeModel as Model
import Typurs.Check.TypeModel
import Typurs.Syntax (Type(..), Field, FieldKind(..), Param)

minimumArguments :: Definitions -> Array Param -> Int
minimumArguments = minimumArgumentsWith resolve

propertyField :: Definitions -> String -> Array Field -> Maybe Field
propertyField defs name fields = case fieldNamed name fields of
  Just field -> Just field
  Nothing -> indexField (resolve defs) (TLiteral (show name) TString) fields

isKeyOf :: Definitions -> Type -> Type -> Boolean
isKeyOf defs owner key = case apparent defs key of
  TKeyOf t -> render t == render (resolve defs owner)
  _ -> false

-- Keep the syntactic method/property distinction for declaration checks.
-- Once the key is resolved, lookups only need its type and writability.
resolveField :: (Type -> Type) -> Field -> Field
resolveField expand f = case f.kind of
  AccessorKey a | TQuery _ _ _ <- a.key ->
    case computed (AccessorKey (a { key = TInfer })) false a.key of
      current@{ kind: ComputedKey _ key } -> current { kind = AccessorKey (a { key = key }) }
      current -> current
  ComputedMethod q -> computed MethodKey false q
  ComputedKey ro q -> computed (if ro then ReadonlyKey else NamedKey) ro q
  _ -> f
  where
  computed tag ro q =
    let prop raw base = f { kind = tag, name = unquote raw
                          , numeric = case base of
                              TNumber -> true
                              _ -> false }
    in case expand q of
      TEnumMember _ _ { literal: Just raw } base -> prop raw base
      TLiteral raw TString -> prop raw TString
      TLiteral raw TNumber -> prop raw TNumber
      key@(TUnique _ _) -> f { kind = ComputedKey ro key }
      _ -> f { kind = ComputedKey ro q }

-- A type-level projection from T & Record can promise only what is
-- true of both sides. A yet-unknown T may further restrict any known
-- field, so keep its symbolic index alongside the concrete field type.
-- Ordinary property reads still use the apparent type in Operators.
deferred :: Definitions -> Type -> Boolean
deferred defs (TNamed _ n []) | Just (Parameter _) <- Map.lookup n defs = true
deferred _ _ = false

projectionOwner :: (Definitions -> Type -> Type) -> Definitions -> Type -> Type
projectionOwner expand defs (TIntersection parts) =
  let groups = A.partition (deferred defs) parts
      refine f
        | isNamed f =
            let key = if f.numeric then TLiteral f.name TNumber else TLiteral (show f.name) TString
                index base = TIndexed f.at base key
            in f { ty = TIntersection (A.snoc (map index groups.yes) f.ty) }
        | otherwise = f
  in case Structural.intersectWith expand defs groups.no of
    TObject fs | not (A.null groups.yes) && not (A.null groups.no) -> TObject (map refine fs)
    result | A.null groups.yes -> result
    _ -> TIntersection parts
projectionOwner _ _ other = other

-- Distribute a finite product of object unions without resolving the
-- properties of any constituent. Keep named leaves for recursion and
-- interface identity. For large products or an unresolved factor the
-- ordinary symbolic intersection is still available to the relation.
objectProduct :: Definitions -> Array Type -> Maybe Type
objectProduct defs parts =
  if A.length parts <= 64 && A.any choice parts then map combine (cross 0 parts) else Nothing
  where
  combine rows = case A.filter (Structural.viableProduct defs) rows of
    [] -> TNever
    [only] -> TIntersection only
    many -> TUnion (map TIntersection many)
  choice (TUnion _) = true
  choice (TNamed _ name []) | Just (AliasBody [] (TUnion _) _ _ _) <- Map.lookup name defs = true
  choice _ = false
  expand depth t
    | depth >= 64 = Nothing
    | otherwise = case t of
        -- A synthetic class member may give its getter and setter
        -- different visibility. Keep those access checks on the owner.
        TObject fs | A.all isPublic fs -> Just [[t]]
        TNamed _ name _ | Just (AliasBody _ (TObject fs) _ _ _) <- Map.lookup name defs ->
          if A.all isPublic fs then Just [[t]] else Nothing
        TNamed _ name [] | Just (AliasBody [] ty _ _ _) <- Map.lookup name defs -> expand (depth + 1) ty
        TUnion xs ->
          let append i acc = case A.index xs i of
                Nothing -> Just acc
                Just arm -> case expand (depth + 1) arm of
                  Just rows | A.length acc + A.length rows <= 64 -> append (i + 1) (acc <> rows)
                  _ -> Nothing
          in append 0 []
        -- Normalize nested intersections too. Repeating the same alias
        -- on both sides at every level must not double the row width.
        TIntersection xs -> cross (depth + 1) (components defs false xs)
        _ -> Nothing
  -- Limit width independently of the number of alternatives. Neither
  -- a flat list nor a series of nested products may grow a row past it.
  cross _ factors | A.length factors > 64 = Nothing
  cross depth factors =
    let fits acc row = A.all (\prefix -> A.length prefix + A.length row <= 64) acc
        step i acc = case A.index factors i of
          Nothing -> Just acc
          Just part -> case expand depth part of
            Just rows | A.length acc * A.length rows <= 64, A.all (fits acc) rows ->
              step (i + 1) (A.concatMap (\prefix -> map (prefix <> _) rows) acc)
            _ -> Nothing
    in step 0 [[]]

-- Only expand the outermost alias. Deferring member types preserves legal
-- recursive declarations such as type Node = { next?: Node }.
-- A root resolution has no active alias path or pending substitutions.
-- Recursive steps carry both, so they cannot share this key.
resolve :: Definitions -> Type -> Type
resolve defs ty = case ty of
  TNamed _ _ _ -> reuseResolution defs ty resolveRoot
  TIndexed _ _ _ -> reuseResolution defs ty resolveRoot
  TConditional _ _ _ _ _ -> reuseResolution defs ty resolveRoot
  TMapped _ -> reuseResolution defs ty resolveRoot
  TIntersection _ -> reuseResolution defs ty resolveRoot
  TQuery _ _ _ -> reuseResolution defs ty resolveRoot
  TInstantiation _ _ -> reuseResolution defs ty resolveRoot
  _ -> resolveRoot defs ty

resolveRoot :: Definitions -> Type -> Type
resolveRoot defs ty = case resolveAt false 0 [] defs ty of
  TTupleOverflow -> TAny
  t -> t

-- Preserve a failed spread when inspecting its immediate parent. The
-- rest-element grammar should not interpret a failed tuple as any[].
resolveTupleOperand :: Definitions -> Type -> Type
resolveTupleOperand = resolveAt false 0 []

tupleTooLarge :: Definitions -> Type -> Boolean
tupleTooLarge defs ty = case resolveAt false 0 [] defs ty of
  TTupleOverflow -> true
  _ -> false

-- When matching a parameter, preserve an inference barrier encountered
-- through aliases. Ordinary reads and applicability checks unwrap it.
inferencePattern :: Definitions -> Type -> Type
inferencePattern = resolveAt true 0 []

resolveAt :: Boolean -> Int -> Array String -> Definitions -> Type -> Type
resolveAt matching initial active defs input = resolveUsing Expand matching initial active defs input

-- Only the result of a conditional may keep a reference for display.
-- Evaluate the test and gather evidence exactly as for a type check,
-- including defaults on indexed generic arguments. Otherwise an infer
-- binder can escape its scope into a diagnostic.
data Selection = Expand | SelectMember String | PreserveReference

diagnosticType :: Definitions -> Type -> Type
diagnosticType defs ty = case ty of
  TNamed _ name _ | Just (AliasBody _ (TConditional _ _ _ _ _) _ _ _) <- lookupType defs name -> selected ty
  TConditional _ _ _ _ _ -> selected ty
  _ -> ty
  where
  selected t = case resolveUsing PreserveReference false 0 [] defs t of
    named@(TNamed _ name _) | Map.member name defs -> named
    value@(TLiteral _ _) -> value
    TString -> TString
    TBoolean -> TBoolean
    TNumber -> TNumber
    TBigInt -> TBigInt
    _ -> ty

-- In a single-property comparison of an intersection, a base without
-- that name can still make the intersection impossible. Keep literal
-- and primitive discriminants and possible type parameters. Computed keys
-- and the object contributing the member need the ordinary substitution,
-- including the original scope of polymorphic 'this'.
memberShape :: String -> Type -> Type
memberShape name = case _ of
  TIntersection ts -> TIntersection (map narrow ts)
  t -> narrow t
  where
  full f = f.name == name || case f.kind of
    AccessorKey a -> not (inferred a.key)
    ComputedKey _ _ -> true
    ComputedMethod _ -> true
    _ -> false
  candidate f = case f.ty of
    TNever -> f.optional
    TNonPrimitive -> true
    TObject _ -> true
    TIndexed _ _ _ -> true
    TUndefined -> true
    TNull -> true
    TNamed _ _ _ -> true
    TLiteral _ _ -> true
    TUnion _ -> true
    TString -> true
    TNumber -> true
    TBigInt -> true
    TBoolean -> true
    TSymbol -> true
    _ -> false
  narrow t@(TObject fs)
    | not (A.any full fs) =
        let fields = A.filter candidate fs
        -- Preserve the distinction between an empty object and a base
        -- with no matching names. Only {} strips null and undefined.
        in TObject (if A.null fields then A.take 1 fs else fields)
    | otherwise = t
  narrow t = t

-- Compare the original syntax, including declaration locations, before
-- expanding a fresh application of the same conditional pattern. Keep
-- symbols, queries, complex arguments and deeply nested types distinct.
sameComparison :: ComparisonInput -> ComparisonInput -> Boolean
sameComparison (ComparisonInput m d path a) (ComparisonInput n e other b) =
  d == e && m == n && path == other && exact 0 a b
  where
  exact depth _ _ | depth >= 16 = false
  exact depth left right = case left, right of
    TNamed i x xs, TNamed j y ys -> i == j && x == y && A.length xs == A.length ys &&
      A.all identity (A.zipWith (\p q -> p.at == q.at && exact (depth + 1) p.ty q.ty) xs ys)
    TLiteral x p, TLiteral y q -> x == y && exact (depth + 1) p q
    TArray p, TArray q -> exact (depth + 1) p q
    TReadonlyArray p, TReadonlyArray q -> exact (depth + 1) p q
    TTuple p xs, TTuple q ys -> p.readonly == q.readonly && A.length xs == A.length ys &&
      A.all identity (A.zipWith (exact (depth + 1)) xs ys)
    TSlot _ a1 o1 r1 p, TSlot _ a2 o2 r2 q ->
      a1 == a2 && o1 == o2 && r1 == r2 && exact (depth + 1) p q
    TUnion xs, TUnion ys -> A.length xs == A.length ys &&
      A.all identity (A.zipWith (exact (depth + 1)) xs ys)
    TIntersection xs, TIntersection ys -> A.length xs == A.length ys &&
      A.all identity (A.zipWith (exact (depth + 1)) xs ys)
    TKeyOf p, TKeyOf q -> exact (depth + 1) p q
    TIndexed _ a1 b1, TIndexed _ a2 b2 -> exact (depth + 1) a1 a2 && exact (depth + 1) b1 b2
    TString, TString -> true
    TNumber, TNumber -> true
    TBigInt, TBigInt -> true
    TBoolean, TBoolean -> true
    TNull, TNull -> true
    TUndefined, TUndefined -> true
    TAny, TAny -> true
    TUnknown, TUnknown -> true
    TNever, TNever -> true
    TVoid, TVoid -> true
    TSymbol, TSymbol -> true
    TNonPrimitive, TNonPrimitive -> true
    _, _ -> false

expandApplication :: Definitions -> ComparisonInput -> Type
expandApplication defs (ComparisonInput matching depth path target) =
  resolveAt matching depth path defs target

-- A cache miss recomputes the target from its key. Neither the expanded
-- object nor a closure over the current substitution escapes the check.
compareApplication :: Definitions -> Type -> ComparisonInput -> Boolean
compareApplication defs subject (ComparisonInput matching depth path target) =
  let resolveInner d t = case t of
        TNamed _ name _ -> reuseExpansion d name (ComparisonInput false depth path t) sameComparison expandApplication
        _ -> resolveAt false depth path d t
      project key = resolveUsing (SelectMember key) false depth path
      expanded = case target of
        TNamed _ name _ -> reuseExpansion defs name (ComparisonInput matching depth path target) sameComparison expandApplication
        _ -> resolveAt matching depth path defs target
  in Structural.assignableUsing (Just project) resolveInner defs subject expanded

compareTarget :: Definitions -> Type -> ComparisonInput -> Boolean
compareTarget defs subject (ComparisonInput _ depth path target) =
  let resolveInner d t = case t of
        TNamed _ name _ -> reuseExpansion d name (ComparisonInput false depth path t) sameComparison expandApplication
        _ -> resolveAt false depth path d t
      project key = resolveUsing (SelectMember key) false depth path
  in Structural.assignableUsing (Just project) resolveInner defs subject target

-- Propagate the selection through transparent aliases and non-null
-- intersections after the cycle check. Nested operations on arguments,
-- mapped types and conditions still need their complete inputs.
resolveUsing :: Selection -> Boolean -> Int -> Array String -> Definitions -> Type -> Type
resolveUsing select matching initial active defs input = step select initial Map.empty active input
  where
  -- Keep the recursive call fully applied so purust can compile the
  -- mutually recursive workers without a cycle retaining the symbol table.
  conditional selection depth path original ty =
    let resolveInner d t = case t of
          TNamed _ name _ -> reuseExpansion d name (ComparisonInput false (depth + 1) path t) sameComparison expandApplication
          _ -> resolveAt false (depth + 1) path d t
        project key = resolveUsing (SelectMember key) false (depth + 1) path
        compatible subject target = case target of
          TNamed _ _ _ ->
            reuseComparison defs subject (ComparisonInput false (depth + 1) path target) sameComparison compareTarget
          _ -> Structural.assignableUsing (Just project) resolveInner defs subject target
        objects subject target expanded = case target of
          TNamed _ _ _ ->
            reuseComparison defs subject (ComparisonInput matching (depth + 1) path target) sameComparison compareApplication
          _ -> Structural.assignableUsing (Just project) resolveInner defs subject expanded
        expand t = case t of
          TNamed _ name _ -> reuseExpansion defs name (ComparisonInput matching (depth + 1) path t) sameComparison expandApplication
          _ -> go (depth + 1) Map.empty path t
        match t = case t of
          TNamed _ name _ -> reuseExpansion defs name (ComparisonInput true (depth + 1) path t) sameComparison expandApplication
          _ -> resolveAt true (depth + 1) path defs t
        prepare = Structural.distributedSubject project resolveInner defs
        finish = case selection of
          PreserveReference -> identity
          _ -> expand
    in Conditional.reduce defs { expand, match, finish, compatible, objects, prepare } original ty
  -- A distributive binder is local to the alias. An argument supplied
  -- for a different parameter can refer to an outer type parameter
  -- with the same spelling. Rename the local binder before substituting
  -- those arguments, otherwise the distribution captures the caller.
  conditionBody env name at ty = case ty of
    TConditional "" probe bound yes no | Map.any clashes (Map.delete name env) ->
      let fresh = "@distributed#" <> show at
          local = Map.insert name (AliasArgument (TNamed at fresh []) Map.empty []) env
      in case materialize local (TConditional "" TInfer bound yes no) of
        TConditional _ _ test positive negative -> TConditional fresh (materialize env probe) test positive negative
        other -> other
    _ -> materialize env ty
    where
    clashes (AliasArgument (TNamed _ key []) _ _) = key == name
    clashes _ = false
  -- A progress tuple can pass through a helper's argument before
  -- reaching the next recursive instantiation.
  variadic (TNamed _ _ args) = A.any (variadic <<< _.ty) args
  variadic (TTuple _ slots) = A.any restSlot slots
  variadic _ = false
  -- Nested distributions can produce a new call to the same helper
  -- through a union member. A formula containing only parameters and
  -- primitives cannot call itself. Any reference to another declaration
  -- or a projection must still pass the ordinary cycle guard.
  closedFormula params = closed
    where
    closed = case _ of
      TNamed _ n [] -> A.any (\p -> p.name == n) params
      TConditional _ test bound yes no -> closed test && closed bound && closed yes && closed no
      TTemplate _ slots -> A.all (closed <<< _.ty) slots
      TUnion parts -> A.all closed parts
      TIntersection parts -> A.all closed parts
      TLiteral _ _ -> true
      TString -> true
      TNumber -> true
      TBoolean -> true
      TBigInt -> true
      TNever -> true
      TUnknown -> true
      TNull -> true
      TUndefined -> true
      _ -> false
  computed f = case f.kind of
    AccessorKey a -> not (inferred a.key)
    ComputedKey _ _ -> true
    ComputedMethod _ -> true
    _ -> false
  members env ts = if Map.isEmpty env then ts else map (materialize env) ts
  -- Keep the declaration behind an indexed read available to conditional
  -- inference. A symbolic owner or key must retain the original projection.
  projected depth env path owner key = case go (depth + 1) env path owner of
    TNamed _ _ _ -> Nothing
    TConditional _ _ _ _ _ -> Nothing
    obj -> case go (depth + 1) env path key of
      k@(TNamed _ _ _) -> Mapped.parameterRead defs (go (depth + 1) Map.empty path) obj k
      k ->
        let access = go (depth + 1) Map.empty path
            source = case obj of
              TIntersection parts | A.any (deferred defs) parts ->
                projectionOwner (resolveAt false (depth + 1) path) defs obj
              _ -> obj
        in case project access source k of
          Just result | usesReceiver result -> Just (receiverType (materialize env owner) result)
          Just result -> Just result
          -- A key such as `prefix-${K}` still depends on the caller.
          -- Its constraint validates the read without replacing the key.
          Nothing | TTemplate _ _ <- k, Conditional.pending defs k -> Nothing
          Nothing | TTuple _ _ <- source, Just _ <- tupleIndexName k -> Just TUndefined
          Nothing -> Just TAny
  -- Use the argument's original scope and path. Expanding a projected
  -- interface here would discard any unused generic arguments. Preserve
  -- the reference while still checking the expanded type.
  evidence depth env path raw ty = case ty of
    TNamed _ n [] | Just (AliasArgument arg parent outer) <- Map.lookup n env ->
      evidence depth parent outer raw arg
    TIndexed _ owner key | depth < 64 -> case projected depth env path owner key of
      Just item ->
        let original = case item of
              TNamed _ _ _ -> item
              _ -> raw
        in { original, tested: go (depth + 1) Map.empty path item }
      Nothing -> { original: raw, tested: materialize env ty }
    _ -> { original: raw, tested: go depth env path ty }
  -- Key remapping commonly restricts a key to its string part. Once
  -- instantiated, reduce that intersection before interpolating or
  -- applying an intrinsic. Unresolved and branded operands stay symbolic.
  stringOperand depth env path ty = case go depth env path ty of
    TUnion ts -> union ts
    TIntersection [x, y] | depth < 64 ->
      let operand = stringOperand (depth + 1) Map.empty path
      in intersectTypes [operand x, operand y]
    value -> value
  go depth env path ty = step Expand depth env path ty
  selectBody (SelectMember key) = memberShape key
  selectBody _ = identity
  step shape depth env path ty = case ty of
    TNonNullUnknown -> TObject []
    TNamed _ name args
      | Just (AliasArgument t parent outer) <- Map.lookup name env -> go depth parent outer t
      | Library.isLibrary ty ->
          case name, args of
            -- The library marker contributes no structural members. Its
            -- argument is read separately when checking an object literal.
            "ThisType", [_] -> TObject []
            "NoInfer", [t] -> if matching then materialize env ty else go depth env path t.ty
            "Readonly", [t] -> Mapped.readonly (go (depth + 1) env path t.ty)
            _, _
              | Standard.typeArity name > 0 -> Standard.application name (map (materialize env <<< _.ty) args)
              | Web.generic name -> Web.application name (map (materialize env <<< _.ty) args)
              | TypedArrays.generic name -> TypedArrays.instanceType name (map (materialize env <<< _.ty) args)
              | Iterators.generic name -> Iterators.application name (map (materialize env <<< _.ty) args)
              | Async.recognized name -> materialize env ty
              | name == "ImportMeta"
              , Just (AliasBody _ extension _ _ _) <- Map.lookup "@global#ImportMeta" defs ->
                  go (depth + 1) env path (TIntersection [Library.definition name, extension])
              -- Ambient.install preserves the built-in object as the first
              -- part of each augmented global interface, even under local shadowing.
              | A.null args
              , Just (AliasBody [] combined@(TIntersection _) _ _ true) <- Map.lookup ("#global#" <> name) defs
              , TObject _ <- Library.definition name ->
                  go (depth + 1) env path combined
              | otherwise -> Library.definition name
      | A.elem name path ->
          case Map.lookup name defs of
            Just (AliasBody names body@(TConditional _ test _ _ _) _ _ _)
              | depth < 64, A.length args == A.length names, closedFormula names body ->
                step shape depth (bindAliasArguments env path names args) path body
              -- For a recursive conditional, a compact tuple lets the next
              -- length test run without substituting a growing expression.
              | depth < 64, A.any (variadic <<< _.ty) args ->
                let normalize a = if variadic a.ty then a { ty = go (depth + 1) env path a.ty } else a
                    reduced = map normalize args
                    failed a = case a.ty of
                      TTupleOverflow -> true
                      _ -> false
                    next = bindAliasArguments env path names reduced
                    -- Re-entering a conditional that branches over an
                    -- unresolved input could fork at every recursive step.
                    deterministic = case go (depth + 1) next path test of
                      TUnion _ -> false
                      TBoolean -> false
                      t -> not (isAny t)
                in if A.any failed reduced then TTupleOverflow
                   else if deterministic then go depth next path body
                   else TAny
            _ -> TAny
      | otherwise -> case lookupType defs name of
          Just (Parameter _) -> ty
          Just StaticParameter -> TAny
          Just (AliasBody names body _ _ _) ->
            case body of
              TUnion _ | circularUnder defs names name body -> TAny
              TIntersection _ | circularUnder defs names name body -> TAny
              _ -> step shape depth (bindAliasArguments env path names args) (A.cons name path) (selectBody shape body)
          Nothing -> case name, args of
            "ThisType", [_] -> TObject []
            "NoInfer", [t] -> if matching then materialize env ty else go depth env path t.ty
            _, _ | Iterators.generic name -> Iterators.application name (map (materialize env <<< _.ty) args)
            "Array", [t] -> TArray (materialize env t.ty)
            "ReadonlyArray", [t] -> TReadonlyArray (materialize env t.ty)
            _, [_] | Async.recognized name -> materialize env ty
            "Awaited", [t] | depth < 64 ->
              (Async.unwrap (go (depth + 1) Map.empty path) union 0 0 (materialize env t.ty)).ty
            _, _ | depth >= 64 -> TAny
            _, [t, excluded] | name == "Exclude" || name == "Extract" ->
              let v = TNamed (-1) "@element" []
                  takeYes = name == "Extract"
              in conditional Expand depth path Nothing (TConditional "@element" (materialize env t.ty) (materialize env excluded.ty)
                (if takeYes then v else TNever) (if takeYes then TNever else v))
            "NonNullable", [t] ->
              conditional Expand depth path Nothing (TConditional "@element" (materialize env t.ty) (TUnion [TNull, TUndefined])
                TNever (TNamed (-1) "@element" []))
            _, [t] | A.elem name ["Uppercase", "Lowercase", "Capitalize", "Uncapitalize"] ->
              Template.intrinsic union name (stringOperand (depth + 1) env path t.ty)
            "Readonly", [t] -> Mapped.readonly (go (depth + 1) env path t.ty)
            "Record", [k, t] -> recordType (go (depth + 1) Map.empty path) (materialize env k.ty) (materialize env t.ty)
            _, [fn] | A.elem name ["ReturnType", "InstanceType", "Parameters", "ConstructorParameters"] ->
              let expand = go (depth + 1) Map.empty path
                  extract = signatureResult (name == "InstanceType" || name == "ConstructorParameters")
                    (name == "Parameters" || name == "ConstructorParameters")
                  -- ReturnType<T[K]> reads the callable promised by T's
                  -- constraint. Do not lose that information to the any
                  -- fallback while K is still a symbolic key.
                  bound t = case expand t of
                    TNamed _ n [] | Just (Parameter constraint) <- Map.lookup n defs
                      , not (inferred constraint) -> expand constraint
                    value -> value
                  subject t = case expand t of
                    TIndexed _ owner index ->
                      fromMaybe t (project expand (bound owner) (bound index))
                    value -> value
              in case extract subject (materialize env fn.ty) of
                Just result -> expand result
                Nothing -> TAny
            _, [t] | name == "Partial" || name == "Required" ->
              case projectionOwner (resolveAt false (depth + 1) path) defs (go (depth + 1) env path t.ty) of
                TObject fields -> TObject (map (\f -> f { optional = name == "Partial" }) fields)
                other -> other
            _, [t, k] | name == "Pick" || name == "Omit" ->
              let owner = projectionOwner (resolveAt false (depth + 1) path) defs (go (depth + 1) env path t.ty)
                  -- An object rest binding retains its Omit<T, K>
                  -- declaration, while reads see the remaining members
                  -- guaranteed by T's current constraint.
                  visible = case owner of
                    TNamed _ n [] | name == "Omit", depth < 64
                      , Just (Parameter constraint) <- Map.lookup n defs, not (inferred constraint) ->
                        go (depth + 1) Map.empty path constraint
                    _ -> owner
              in selectFields (go (depth + 1) Map.empty path) (name == "Pick") visible (materialize env k.ty)
            _, _ | Standard.typeArity name > 0 -> Standard.application name (map (materialize env <<< _.ty) args)
            _, _ | Web.generic name -> Web.application name (map (materialize env <<< _.ty) args)
            _, _ | TypedArrays.generic name -> TypedArrays.instanceType name (map (materialize env <<< _.ty) args)
            _, _ | Library.owner name -> Library.definition name
            _, _ -> fromMaybe TAny (qualified defs name)
    -- During inference the placeholders are the evidence sites.
    -- Resolving an unbound name here would erase it before matching.
    TTemplate _ _ | matching -> materialize env ty
    TTemplate head ps | depth < 64 ->
      Template.reduce (stringOperand (depth + 1) env path) head ps
    TObject fs | depth < 64 && A.any computed fs ->
      let field f = resolveField (go (depth + 1) Map.empty path) (mapField (materialize env) f)
      in TObject (map field fs)
    TTuple ro xs | depth < 64 && A.any restSlot xs ->
      let -- Check the running length before concatenating. Stop the
          -- traversal at the first failed operand even for shared aliases.
          -- The argument scope and alias path are fixed for this tuple.
          -- A repeated unqualified rest reference has exactly one value.
          -- Never reuse applications with potentially distinct arguments.
          operand cache t = case t of
            TNamed _ name [] -> case Map.lookup name cache of
              Just value -> { cache, value }
              Nothing ->
                let value = go (depth + 1) env path t
                in { cache: Map.insert name value cache, value }
            _ -> { cache, value: go (depth + 1) env path t }
          flatten i count chunks cache = case A.index xs i of
            Nothing -> normalizeTuple ro (A.concat chunks)
            -- Resolve each spread from its declaring scope. Substituting
            -- before expansion would mark nested uses of the same generic
            -- alias as recursive even in finite expressions like F<F<T>>.
            Just slot -> case slot of
              TSlot pos n o true t ->
                let result = operand cache t
                in case result.value of
                  TTupleOverflow -> TTupleOverflow
                  TTuple _ ts | tupleOverflow count (A.length ts) -> TTupleOverflow
                  TTuple _ ts -> flatten (i + 1) (count + A.length ts) (A.snoc chunks ts) result.cache
                  actual -> flatten (i + 1) (count + 1) (A.snoc chunks [TSlot pos n o true actual]) result.cache
              t -> flatten (i + 1) (count + 1) (A.snoc chunks [materialize env t]) cache
      in flatten 0 0 [] Map.empty
    TMapped _ | depth >= 64 -> TAny
    TMapped raw -> case materialize env ty of
      TMapped m ->
        let expand = go (depth + 1) Map.empty path
            -- Resolve the source with the caller's alias arguments. Substituting
            -- first can mistake the inner F in F<F<X>> for a declaration cycle.
            owner = case raw.keys of
              TKeyOf base -> projectionOwner (resolveAt false (depth + 1) path) defs (go (depth + 1) env path base)
              _ -> TInfer
            generic = case raw.keys of
              TKeyOf (TNamed _ name []) -> Map.member name env
              _ -> false
        in case owner of
          TUnion parts | generic -> union (map (\part -> Mapped.reduce (expand part) expand true raw m) parts)
          _ -> Mapped.reduce owner expand generic raw m
      other -> other
    TConditional _ _ _ _ _ | depth >= 64 -> TAny
    TConditional _ probe _ _ _
      | TNamed at n [] <- probe, Map.member n env
      , TConditional binder raw pat yes no <- conditionBody env n at ty ->
          -- A nested application such as Strip<Strip<S>> belongs to
          -- the argument's original alias path, not the outer body.
          let found = evidence (depth + 1) env path raw probe
          in conditional shape depth path (Just found.original) (TConditional binder found.tested pat yes no)
      | otherwise -> conditional shape depth path Nothing (materialize env ty)
    TInstantiation _ _ | depth >= 64 -> TAny
    TInstantiation target args ->
      let value = go (depth + 1) env path target
          types = map (\a -> a { ty = materialize env a.ty }) args
      in (specialize value types).ty
    -- Keep the intrinsic query for declarations. Resolve members against
    -- the global library, even when an importer shadows the value.
    TQuery (-2) "globalThis" [] -> go (depth + 1) env path (Library.reference "Window")
    TQuery at name parts ->
      -- A member may refer back to its owner. Only revisiting the same
      -- projection is a cycle, e.g. typeof node.next can yield typeof node.
      let key = queryKey name <> if A.null parts then "" else show parts
          expand = go (depth + 1) Map.empty (A.cons key path)
      in if depth >= 64 || A.elem key path then TAny
         else expand (queryTarget defs expand at name parts).ty
    -- A projection may re-enter the same property after leaving the
    -- owner's alias path. Bound expansion independently of that path.
    TKeyOf _ | depth >= 64 -> TAny
    TKeyOf t -> keyType (go (depth + 1) Map.empty path) (go (depth + 1) env path t)
    TIndexed _ _ _ | depth >= 64 -> TAny
    TIndexed _ owner key -> case projected depth env path owner key of
      Nothing -> materialize env ty
      Just item -> go (depth + 1) Map.empty path item
    TUnion ts -> TUnion (components defs true (members env ts))
    TIntersection ts ->
      let parts = components defs false (members env ts)
          -- Intersecting with {} removes null and undefined. Reduce a
          -- concrete projection before testing individual union arms.
          nonNull t = case step shape (depth + 1) Map.empty path t of
            TNull -> TNever
            TUndefined -> TNever
            TUnion choices -> union (map restrict choices)
            actual -> restrict actual
          restrict = case _ of
            TNull -> TNever
            TUndefined -> TNever
            TUnknown -> TObject []
            t@(TNamed _ _ _) -> TIntersection [t, TObject []]
            t@(TIndexed _ _ _) -> TIntersection [t, TObject []]
            t@(TConditional _ _ _ _ _) -> TIntersection [t, TObject []]
            t -> t
      in case parts of
        [t, TObject []] | depth < 64 -> nonNull t
        [TObject [], t] | depth < 64 -> nonNull t
        _ -> fromMaybe (TIntersection parts) (objectProduct defs parts)
    _ -> materialize env ty

-- Template substitutions, numeric coercion and concatenation also
-- reject a possible symbol in a union or type parameter constraint.
includesSymbol :: Definitions -> Type -> Boolean
includesSymbol defs = go []
  where
  go path t = case t of
    TSymbol -> true
    TUnique _ _ -> true
    TUnion ts -> A.any (go path) ts
    TIntersection ts -> A.any (go path) ts
    TNamed _ name _ | not (A.elem name path), A.length path < 64 -> go (A.cons name path) (apparent defs t)
    _ -> false

-- Read operations may use a type parameter's constraint. Assignment into
-- that same parameter still requires the exact type selected by the caller.
apparent :: Definitions -> Type -> Type
apparent = Structural.apparentWith resolve
