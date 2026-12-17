module Typurs.Check.Types
  ( module Model, resolve, resolveField, apparent, propertyField, isKeyOf ) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Async as Async
import Typurs.Check.Conditional as Conditional
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Structural as Structural
import Typurs.Check.Library as Library
import Typurs.Check.Template as Template
import Typurs.Check.Mapped as Mapped
import Typurs.Check.TypeModel as Model
import Typurs.Check.TypeModel
import Typurs.Syntax (Type(..), Field, FieldKind(..))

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
      TEnumMember _ _ raw base -> prop raw base
      TLiteral raw TString -> prop raw TString
      TLiteral raw TNumber -> prop raw TNumber
      key@(TUnique _ _) -> f { kind = ComputedKey ro key }
      _ -> f { kind = ComputedKey ro q }

-- Only expand the outermost alias. Deferring member types preserves legal
-- recursive declarations such as type Node = { next?: Node }.
resolve :: Definitions -> Type -> Type
resolve = resolveAt 0 []

resolveAt :: Int -> Array String -> Definitions -> Type -> Type
resolveAt initial active defs input = go initial Map.empty active input
  where
  conditional depth path ty = Conditional.reduce defs (go (depth + 1) Map.empty path)
    (Structural.assignableWith (resolveAt (depth + 1) path) defs) ty
  computed f = case f.kind of
    ComputedKey _ _ -> true
    ComputedMethod _ -> true
    _ -> false
  members env ts = if Map.isEmpty env then ts else map (materialize env) ts
  go depth env path ty = case ty of
    TNamed _ name args
      | Just (AliasArgument t parent outer) <- Map.lookup name env -> go depth parent outer t
      | Library.isLibrary ty && Standard.collection name -> Standard.application name (map (materialize env <<< _.ty) args)
      | Library.isLibrary ty && TypedArrays.generic name -> TypedArrays.instanceType name (map (materialize env <<< _.ty) args)
      | Library.isLibrary ty && Iterators.generic name -> Iterators.application name (map (materialize env <<< _.ty) args)
      | Library.isLibrary ty && Async.recognized name -> materialize env ty
      | Library.isLibrary ty -> Library.definition name
      | A.elem name path -> TAny
      | otherwise -> case Map.lookup name defs of
          Just (Parameter _) -> ty
          Just StaticParameter -> TAny
          Just (AliasBody names body _ _ _) ->
            case body of
              TUnion _ | circular (parameters defs names) name body -> TAny
              TIntersection _ | circular (parameters defs names) name body -> TAny
              _ -> go depth (bindAliasArguments env path names args) (A.cons name path) body
          Nothing -> case name, args of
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
              in conditional depth path (TConditional "@element" (materialize env t.ty) (materialize env excluded.ty)
                (if takeYes then v else TNever) (if takeYes then TNever else v))
            "NonNullable", [t] ->
              conditional depth path (TConditional "@element" (materialize env t.ty) (TUnion [TNull, TUndefined])
                TNever (TNamed (-1) "@element" []))
            _, [t] | A.elem name ["Uppercase", "Lowercase", "Capitalize", "Uncapitalize"] ->
              Template.intrinsic union name (go (depth + 1) env path t.ty)
            "Readonly", [t] -> Mapped.readonly (go (depth + 1) env path t.ty)
            "Record", [k, t] -> recordType (go (depth + 1) Map.empty path) (materialize env k.ty) (materialize env t.ty)
            _, [fn] | name == "ReturnType" || name == "InstanceType" ->
              let expand = go (depth + 1) Map.empty path
                  extract = if name == "InstanceType" then instanceResult else functionResult
              in case extract expand (materialize env fn.ty) of
                Just result -> expand result
                Nothing -> TAny
            _, [t] | name == "Partial" || name == "Required" ->
              case go (depth + 1) env path t.ty of
                TObject fields -> TObject (map (\f -> f { optional = name == "Partial" }) fields)
                other -> other
            _, [t, k] | name == "Pick" || name == "Omit" ->
              selectFields (go (depth + 1) Map.empty path) (name == "Pick") (go (depth + 1) env path t.ty) (materialize env k.ty)
            _, _ | Standard.collection name -> Standard.application name (map (materialize env <<< _.ty) args)
            _, _ | TypedArrays.generic name -> TypedArrays.instanceType name (map (materialize env <<< _.ty) args)
            _, _ | Library.owner name -> Library.definition name
            _, _ -> fromMaybe TAny (qualified defs name)
    TTemplate head ps | depth < 64 ->
      Template.reduce (go (depth + 1) env path) head ps
    TObject fs | depth < 64 && A.any computed fs ->
      let field f = resolveField (go (depth + 1) Map.empty path) (mapField (materialize env) f)
      in TObject (map field fs)
    TTuple ro xs | depth < 64 && A.any restSlot xs ->
      let flatten slot = case materialize env slot of
            TSlot at n o true t -> case go (depth + 1) Map.empty path t of
              TTuple _ ts -> ts
              actual -> [TSlot at n o true actual]
            t -> [t]
      in TTuple ro (A.concatMap flatten xs)
    TMapped _ | depth >= 64 -> TAny
    TMapped _ -> case materialize env ty of
      TMapped m ->
        let expand = go (depth + 1) Map.empty path
            owner t = case expand t of
              TIntersection parts -> Structural.intersectWith (resolveAt (depth + 1) path) defs parts
              other -> other
        in Mapped.reduce owner expand m
      other -> other
    TConditional _ _ _ _ _ | depth >= 64 -> TAny
    TConditional _ probe _ _ _
      | TNamed _ n [] <- probe, Map.member n env
      , TConditional binder _ pat yes no <- materialize env ty ->
          -- A nested application such as Strip<Strip<S>> belongs to
          -- the argument's original alias path, not the outer body.
          let tested = go (depth + 1) env path probe
          in conditional depth path (TConditional binder tested pat yes no)
      | otherwise -> conditional depth path (materialize env ty)
    TInstantiation _ _ | depth >= 64 -> TAny
    TInstantiation target args ->
      let value = go (depth + 1) env path target
          types = map (\a -> a { ty = materialize env a.ty }) args
      in (specialize value types).ty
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
    TIndexed _ owner key ->
      case go (depth + 1) env path owner of
        TNamed _ _ _ -> materialize env ty
        obj -> case go (depth + 1) env path key of
          TNamed _ _ _ -> materialize env ty
          k ->
            let access = go (depth + 1) Map.empty path
            in case project access obj k of
              Just result -> access result
              Nothing -> TAny
    TUnion ts -> TUnion (components defs true (members env ts))
    TIntersection ts ->
      let parts = components defs false (members env ts)
          -- Intersecting with {} removes null and undefined. Reduce a
          -- concrete projection before testing individual union arms.
          nonNull t = case go (depth + 1) Map.empty path t of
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
        _ -> TIntersection parts
    _ -> materialize env ty

-- Read operations may use a type parameter's constraint. Assignment into
-- that same parameter still requires the exact type selected by the caller.
apparent :: Definitions -> Type -> Type
apparent defs = go []
  where
  go path t = case resolve defs t of
    ref@(TNamed _ name _) -> case Map.lookup name defs of
      Just (Parameter bound) | not (inferred bound) && not (A.elem name path) -> go (A.cons name path) bound
      _ -> ref
    ty -> ty
