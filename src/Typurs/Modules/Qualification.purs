module Typurs.Modules.Qualification (Scope, binding) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits as CU
import Typurs.Check.Types (inferences, mapBound)
import Typurs.Checker (Binding)
import Typurs.NameIndex as Names
import Typurs.Syntax (Field, FieldKind(..), Param, TemplatePart, Type(..), TypeArg, TypeParam)

-- Resolve references before a declaration leaves its lexical scope.
-- Type parameters shadow the module's names only inside their binder.
type Scope =
  { file :: String
  , prefix :: String
  , linked :: Boolean
  , hasPrivate :: Boolean
  , localNames :: Names.Index String
  , queryNames :: Set.Set String
  , globalInterfaces :: Set.Set String
  }

binding :: Scope -> Binding -> Binding
binding scope b =
  let local = qualify scope (map _.name b.params)
  in b { ty = local b.ty, params = map (mapBound local) b.params }

-- Reuse an unchanged list of fields, parameters or arguments. Once
-- a replacement is found the prefix can be copied without visiting
-- its types again, even when the changed element is itself a tree.
rewriteWith :: forall s b a. (s -> b -> a -> Maybe a) -> s -> b -> Array a -> Maybe (Array a)
rewriteWith change s b values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case change s b value of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (change s b original)
        in Just (A.mapWithIndex replace values)

-- A missing replacement means the original subtree is already
-- valid outside the module. Inspect a name once, carrying changes
-- up through its parents instead of scanning nested types twice.
qualify :: Scope -> Array String -> Type -> Type
qualify scope bound t = fromMaybe t (rewrite scope bound t)

rewriteArg :: Scope -> Array String -> TypeArg -> Maybe TypeArg
rewriteArg scope bound arg = map (\ty -> arg { ty = ty }) (rewrite scope bound arg.ty)

rewriteParam :: Scope -> Array String -> Param -> Maybe Param
rewriteParam scope bound p = map (\ty -> p { ty = ty }) (rewrite scope bound p.ty)

rewriteTp :: Scope -> Array String -> TypeParam -> Maybe TypeParam
rewriteTp scope innerBound tp =
  let c = rewrite scope innerBound tp.constraint
      d = rewrite scope innerBound tp.defaultType
  in case c, d of
    Nothing, Nothing -> Nothing
    _, _ -> Just (tp { constraint = fromMaybe tp.constraint c, defaultType = fromMaybe tp.defaultType d })

rewritePart :: Scope -> Array String -> TemplatePart -> Maybe TemplatePart
rewritePart scope bound p = map (\ty -> p { ty = ty }) (rewrite scope bound p.ty)

rewriteProtected :: Scope -> Unit -> String -> Maybe String
rewriteProtected scope _ n = Names.lookup n scope.localNames

rewriteAccess :: forall r. Scope -> { owner :: String, protectedOwners :: Array String | r } -> Maybe { owner :: String, protectedOwners :: Array String | r }
rewriteAccess scope info =
  let o = Names.lookup info.owner scope.localNames
      ps = if A.null info.protectedOwners then Nothing else rewriteWith rewriteProtected scope unit info.protectedOwners
  in case o, ps of
    Nothing, Nothing -> Nothing
    _, _ -> Just (info { owner = fromMaybe info.owner o, protectedOwners = fromMaybe info.protectedOwners ps })

-- Computed keys, setters and visibility can reference the
-- declaring scope independently of the field's read type.
rewriteMember :: Scope -> Array String -> Field -> Maybe Field
rewriteMember scope bound f = case f.kind of
  ClassProperty n visibility info ->
    let n' = Names.lookup n scope.localNames
        d' = Names.lookup info.declaredBy scope.localNames
        w' = rewrite scope bound info.write
        t' = rewrite scope bound f.ty
    in case n', d', w', t' of
      Nothing, Nothing, Nothing, Nothing -> Nothing
      _, _, _, _ -> Just (f { ty = fromMaybe f.ty t'
                            , kind = ClassProperty (fromMaybe n n') visibility (info { declaredBy = fromMaybe info.declaredBy d', write = fromMaybe info.write w' }) })
  ClassConstructor info ->
    case rewriteAccess scope info, rewrite scope bound f.ty of
      Nothing, Nothing -> Nothing
      a', t' -> Just (f { ty = fromMaybe f.ty t', kind = ClassConstructor (fromMaybe info a') })
  AbstractClass info pending ->
    case rewriteAccess scope info, rewrite scope bound f.ty of
      Nothing, Nothing -> Nothing
      a', t' -> Just (f { ty = fromMaybe f.ty t', kind = AbstractClass (fromMaybe info a') pending })
  ComputedKey ro k ->
    case rewrite scope bound k, rewrite scope bound f.ty of
      Nothing, Nothing -> Nothing
      k', t' -> Just (f { ty = fromMaybe f.ty t', kind = ComputedKey ro (fromMaybe k k') })
  ComputedMethod k ->
    case rewrite scope bound k, rewrite scope bound f.ty of
      Nothing, Nothing -> Nothing
      k', t' -> Just (f { ty = fromMaybe f.ty t', kind = ComputedMethod (fromMaybe k k') })
  IndexKey ro k ->
    case rewrite scope bound k, rewrite scope bound f.ty of
      Nothing, Nothing -> Nothing
      k', t' -> Just (f { ty = fromMaybe f.ty t', kind = IndexKey ro (fromMaybe k k') })
  AccessorKey a ->
    case rewrite scope bound a.key, rewrite scope bound a.write, rewrite scope bound f.ty of
      Nothing, Nothing, Nothing -> Nothing
      k', w', t' -> Just (f { ty = fromMaybe f.ty t', kind = AccessorKey (a { key = fromMaybe a.key k', write = fromMaybe a.write w' }) })
  _ -> map (\ty -> f { ty = ty }) (rewrite scope bound f.ty)

rewrite :: Scope -> Array String -> Type -> Maybe Type
rewrite scope bound t = case t of
  TNamed at n args ->
    let changed = if A.null args then Nothing else rewriteWith rewriteArg scope bound args
        updated = fromMaybe args changed
    in if not scope.hasPrivate && CU.charAt 0 n == Just '#' then map (TNamed at n) changed
       else case Names.lookup n scope.localNames of
         -- A library intrinsic keeps its origin across imports.
         _ | n == "NoInfer" && at == -2 -> map (TNamed at n) changed
         Just target | A.null bound || not (A.elem n bound) ->
           let name = if Set.member n scope.globalInterfaces then "#global#" <> n else target
           in Just (TNamed at name updated)
         Nothing | n == "NoInfer" && not (A.null args) && not (A.elem n bound) -> Just (TNamed (-2) n updated)
         _ -> map (TNamed at n) changed
  TQuery at n path | at /= -2 && Set.member n scope.queryNames -> Just (TQuery at (scope.prefix <> n) path)
  TEnumMember owner key raw base
    | scope.linked, Just target <- Names.lookup owner scope.localNames ->
      Just (TEnumMember target key raw base)
  TUnique at "" -> Just (TUnique at scope.file)
  TArray el -> map TArray (rewrite scope bound el)
  TReadonlyArray el -> map TReadonlyArray (rewrite scope bound el)
  TSlot at n o r ty -> map (TSlot at n o r) (rewrite scope bound ty)
  TTuple ro ts -> if A.null ts then Nothing else map (TTuple ro) (rewriteWith rewrite scope bound ts)
  TUnion members -> if A.null members then Nothing else map TUnion (rewriteWith rewrite scope bound members)
  TIntersection members -> if A.null members then Nothing else map TIntersection (rewriteWith rewrite scope bound members)
  TKeyOf base -> map TKeyOf (rewrite scope bound base)
  TPredicate at n i assertion target -> map (TPredicate at n i assertion) (rewrite scope bound target)
  TIndexed at base key -> case rewrite scope bound base, rewrite scope bound key of
    Nothing, Nothing -> Nothing
    left, right -> Just (TIndexed at (fromMaybe base left) (fromMaybe key right))
  TObject fields -> if A.null fields then Nothing else map TObject (rewriteWith rewriteMember scope bound fields)
  TFunction names ps ret | A.null names ->
    let params = if A.null ps then Nothing else rewriteWith rewriteParam scope bound ps
    in case params, rewrite scope bound ret of
      Nothing, Nothing -> Nothing
      _, result -> Just (TFunction names (fromMaybe ps params) (fromMaybe ret result))
  TFunction names ps ret ->
    let innerBound = map _.name names <> bound
        tparams = rewriteWith rewriteTp scope innerBound names
        params = if A.null ps then Nothing else rewriteWith rewriteParam scope innerBound ps
        result = rewrite scope innerBound ret
    in case tparams, params, result of
      Nothing, Nothing, Nothing -> Nothing
      _, _, _ -> Just (TFunction (fromMaybe names tparams) (fromMaybe ps params) (fromMaybe ret result))
  TConditional n check constraint yes no ->
    let outer = if n == "" then bound else A.cons n bound
        names = map _.name (inferences constraint)
        c1 = rewrite scope bound check
        c2 = rewrite scope outer constraint
        c3 = rewrite scope (names <> outer) yes
        c4 = rewrite scope outer no
    in case c1, c2, c3, c4 of
      Nothing, Nothing, Nothing, Nothing -> Nothing
      _, _, _, _ -> Just (TConditional n (fromMaybe check c1) (fromMaybe constraint c2) (fromMaybe yes c3) (fromMaybe no c4))
  TInference at n constraint -> map (TInference at n) (rewrite scope bound constraint)
  TMapped m ->
    let inner = A.cons m.name bound
        k1 = rewrite scope bound m.keys
        r1 = rewrite scope inner m.rename
        v1 = rewrite scope inner m.value
    in case k1, r1, v1 of
      Nothing, Nothing, Nothing -> Nothing
      _, _, _ -> Just (TMapped (m { keys = fromMaybe m.keys k1, rename = fromMaybe m.rename r1, value = fromMaybe m.value v1 }))
  TInstantiation v args ->
    let v1 = rewrite scope bound v
        a1 = if A.null args then Nothing else rewriteWith rewriteArg scope bound args
    in case v1, a1 of
      Nothing, Nothing -> Nothing
      _, _ -> Just (TInstantiation (fromMaybe v v1) (fromMaybe args a1))
  TTemplate h ps -> if A.null ps then Nothing else map (TTemplate h) (rewriteWith rewritePart scope bound ps)
  _ -> Nothing
