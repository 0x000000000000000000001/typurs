module Typurs.Modules.Qualification (Scope, binding, keepBareGlobalType, collectGlobalNames) where

import Prelude
import Data.Array as A
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..))
import Data.String.CodeUnits as CU
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Types (Definitions, hasInference, inferences)
import Typurs.Checker (Binding)
import Typurs.Memo (memoTypeInScope)
import Typurs.NameIndex as Names
import Typurs.Syntax (Field, FieldKind(..), Param, TemplatePart, Type(..), TypeArg, TypeParam)

collectGlobalNames :: Definitions -> Names.Index Unit
collectGlobalNames defs
  | Map.isEmpty defs = Names.fromKeys []
  | otherwise =
      let go key acc = case Map.lookupGT key defs of
            Just item | CU.take 8 item.key == "#global#" ->
              go item.key (List.Cons (CU.drop 8 item.key) acc)
            _ -> acc
      in Names.fromKeys (A.fromFoldable (go "#global#" List.Nil))

keepBareGlobalIndex :: Names.Index Unit
keepBareGlobalIndex = Names.fromKeys
  ( [ "Array", "ReadonlyArray", "ArrayLike", "Partial", "Required", "Pick", "Omit", "Readonly", "Record"
    , "ReturnType", "Parameters", "ConstructorParameters", "InstanceType", "Exclude", "Extract"
    , "NonNullable", "Awaited", "ThisType", "ThisParameterType", "OmitThisParameter", "NoInfer"
    , "Uppercase", "Lowercase", "Capitalize", "Uncapitalize"
    , "Promise", "PromiseLike", "Iterable", "Iterator", "IterableIterator", "AsyncIterable", "AsyncIterator", "AsyncIterableIterator"
    , "Generator", "AsyncGenerator", "IteratorResult", "IteratorYieldResult", "IteratorReturnResult"
    , "Object", "Function", "Symbol", "String", "Number", "Boolean", "BigInt", "RegExp", "Date", "Error"
    , "PropertyKey", "IArguments", "TemplateStringsArray", "ImportMeta", "Disposable", "AsyncDisposable"
    ] <> Standard.names <> TypedArrays.names )

keepBareGlobalType :: String -> Boolean
keepBareGlobalType nm = Names.member nm keepBareGlobalIndex

-- Resolve references before a declaration leaves its lexical scope.
-- Type parameters shadow the module's names only inside their binder.
type Scope =
  { file :: String
  , prefix :: String
  , linked :: Boolean
  , hasPrivate :: Boolean
  , localNames :: Names.Index String
  , enumNames :: Set.Set String
  , queryNames :: Set.Set String
  , globalInterfaces :: Set.Set String
  , ambientGlobalNames :: Names.Index Unit
  }

binding :: Scope -> Binding -> Binding
binding scope b
  | CU.charAt 0 b.name == Just '@' && CU.take 11 b.name == "@namespace#"
  , TNamed at label [arg] <- b.ty = case rewrite scope [] arg.ty of
      Nothing -> b
      Just ty' -> b { ty = TNamed at label [arg { ty = ty' }] }
  | A.null b.params = case rewrite scope [] b.ty of
      Nothing -> b
      Just ty' -> b { ty = ty' }
  | otherwise =
      let bound = map _.name b.params
          ty' = rewrite scope bound b.ty
          ps' = rewriteTps scope bound b.params
      in case ty', ps' of
        Nothing, Nothing -> b
        _, _ -> b { ty = fromMaybe b.ty ty', params = fromMaybe b.params ps' }

-- Monomorphic structural-sharing array rewriters avoid polymorphic Value
-- boxing and higher-order callback dispatch on every qualified type tree.
rewriteTypes :: Scope -> Array String -> Array Type -> Maybe (Array Type)
rewriteTypes scope bound values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case rewrite scope bound value of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (rewrite scope bound original)
        in Just (A.mapWithIndex replace values)

rewriteFields :: Scope -> Array String -> Array Field -> Maybe (Array Field)
rewriteFields scope bound values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case rewriteMember scope bound value of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (rewriteMember scope bound original)
        in Just (A.mapWithIndex replace values)

rewriteArgs :: Scope -> Array String -> Array TypeArg -> Maybe (Array TypeArg)
rewriteArgs scope bound values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case rewriteArg scope bound value of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (rewriteArg scope bound original)
        in Just (A.mapWithIndex replace values)

rewriteParams :: Scope -> Array String -> Array Param -> Maybe (Array Param)
rewriteParams scope bound values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case rewriteParam scope bound value of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (rewriteParam scope bound original)
        in Just (A.mapWithIndex replace values)

rewriteTps :: Scope -> Array String -> Array TypeParam -> Maybe (Array TypeParam)
rewriteTps scope bound values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case rewriteTp scope bound value of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (rewriteTp scope bound original)
        in Just (A.mapWithIndex replace values)

rewriteParts :: Scope -> Array String -> Array TemplatePart -> Maybe (Array TemplatePart)
rewriteParts scope bound values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case rewritePart scope bound value of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (rewritePart scope bound original)
        in Just (A.mapWithIndex replace values)

rewriteStrings :: Scope -> Array String -> Maybe (Array String)
rewriteStrings scope values = first 0
  where
  first i = case A.index values i of
    Nothing -> Nothing
    Just value -> case Names.lookup value scope.localNames of
      Nothing -> first (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (Names.lookup original scope.localNames)
        in Just (A.mapWithIndex replace values)

-- A missing replacement means the original subtree is already
-- valid outside the module. Inspect a name once, carrying changes
-- up through its parents instead of scanning nested types twice.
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

rewriteAccess :: forall r. Scope -> { owner :: String, protectedOwners :: Array String | r } -> Maybe { owner :: String, protectedOwners :: Array String | r }
rewriteAccess scope info =
  let o = Names.lookup info.owner scope.localNames
      ps = if A.null info.protectedOwners then Nothing else rewriteStrings scope info.protectedOwners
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

rewriteCompound :: Scope -> Type -> Maybe Type
rewriteCompound scope = rewriteCore scope []

isComplexMemoArm :: Type -> Boolean
isComplexMemoArm = case _ of
  TObject _ -> true
  TFunction _ _ _ -> true
  TUnion _ -> true
  TIntersection _ -> true
  TConditional _ _ _ _ _ -> true
  TMapped _ -> true
  TIndexed _ _ _ -> true
  TTuple _ _ -> true
  TNamed _ _ args -> not (A.null args)
  _ -> false

rewrite :: Scope -> Array String -> Type -> Maybe Type
rewrite scope bound t
  | A.null bound = case t of
      TObject fields
        | A.null fields -> Nothing
        | A.length fields >= 2 -> memoTypeInScope scope t rewriteCompound
        | otherwise -> rewriteCore scope bound t
      TFunction names ps ret
        | not (A.null names) || A.length ps >= 2 || isComplexMemoArm ret || A.any (isComplexMemoArm <<< _.ty) ps ->
            memoTypeInScope scope t rewriteCompound
        | otherwise -> rewriteCore scope bound t
      TIntersection members
        | A.null members -> Nothing
        | A.length members >= 3 || A.any isComplexMemoArm members ->
            memoTypeInScope scope t rewriteCompound
        | otherwise -> rewriteCore scope bound t
      TUnion members
        | A.null members -> Nothing
        | A.length members >= 3 || A.any isComplexMemoArm members ->
            memoTypeInScope scope t rewriteCompound
        | otherwise -> rewriteCore scope bound t
      _ -> rewriteCore scope bound t
  | otherwise = rewriteCore scope bound t

rewriteCore :: Scope -> Array String -> Type -> Maybe Type
rewriteCore scope bound t = case t of
  TNamed at n args ->
    let hasArgs = not (A.null args)
        changed = if hasArgs then rewriteArgs scope bound args else Nothing
    in if not scope.hasPrivate && CU.charAt 0 n == Just '#' then map (TNamed at n) changed
       else if at == -2 && n == "NoInfer" then map (TNamed at n) changed
       else if not (A.null bound) && A.elem n bound then map (TNamed at n) changed
       else case Names.lookup n scope.localNames of
         Just target ->
           let name = if not (Set.isEmpty scope.globalInterfaces) && Set.member n scope.globalInterfaces then "#global#" <> n else target
           in Just (TNamed at name (fromMaybe args changed))
         Nothing | not hasArgs && not (Set.isEmpty scope.enumNames)
           , Just dot <- CU.lastIndexOf (Pattern ".") n
           , owner <- CU.take dot n
           , Set.member owner scope.enumNames
           , Just target <- Names.lookup owner scope.localNames ->
             Just (TNamed at (target <> CU.drop dot n) args)
         Nothing | hasArgs && n == "NoInfer" -> Just (TNamed (-2) n (fromMaybe args changed))
         Nothing | CU.charAt 0 n /= Just '#' && CU.charAt 0 n /= Just '@'
           && not (Names.isEmpty scope.ambientGlobalNames) && not (keepBareGlobalType n)
           && Names.member n scope.ambientGlobalNames ->
             Just (TNamed at ("#global#" <> n) (fromMaybe args changed))
         _ -> map (TNamed at n) changed
  TQuery at n path | at /= -2 && Set.member n scope.queryNames -> Just (TQuery at (scope.prefix <> n) path)
  TEnumMember owner key raw base
    | scope.linked, Just target <- Names.lookup owner scope.localNames ->
      Just (TEnumMember target key raw base)
  TUnique at "" -> Just (TUnique at scope.file)
  TArray el -> map TArray (rewrite scope bound el)
  TReadonlyArray el -> map TReadonlyArray (rewrite scope bound el)
  TSlot at n o r ty -> map (TSlot at n o r) (rewrite scope bound ty)
  TTuple ro ts -> if A.null ts then Nothing else map (TTuple ro) (rewriteTypes scope bound ts)
  TUnion members -> if A.null members then Nothing else map TUnion (rewriteTypes scope bound members)
  TIntersection members -> if A.null members then Nothing else map TIntersection (rewriteTypes scope bound members)
  TKeyOf base -> map TKeyOf (rewrite scope bound base)
  TPredicate at n i assertion target -> map (TPredicate at n i assertion) (rewrite scope bound target)
  TIndexed at base key -> case rewrite scope bound base, rewrite scope bound key of
    Nothing, Nothing -> Nothing
    left, right -> Just (TIndexed at (fromMaybe base left) (fromMaybe key right))
  TObject fields -> if A.null fields then Nothing else map TObject (rewriteFields scope bound fields)
  TFunction names ps ret | A.null names ->
    let params = if A.null ps then Nothing else rewriteParams scope bound ps
    in case params, rewrite scope bound ret of
      Nothing, Nothing -> Nothing
      _, result -> Just (TFunction names (fromMaybe ps params) (fromMaybe ret result))
  TFunction names ps ret ->
    let innerBound = map _.name names <> bound
        tparams = rewriteTps scope innerBound names
        params = if A.null ps then Nothing else rewriteParams scope innerBound ps
        result = rewrite scope innerBound ret
    in case tparams, params, result of
      Nothing, Nothing, Nothing -> Nothing
      _, _, _ -> Just (TFunction (fromMaybe names tparams) (fromMaybe ps params) (fromMaybe ret result))
  TConditional n check constraint yes no ->
    let outer = if n == "" then bound else A.cons n bound
        yesBound = if hasInference constraint then map _.name (inferences constraint) <> outer else outer
        c1 = rewrite scope bound check
        c2 = rewrite scope outer constraint
        c3 = rewrite scope yesBound yes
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
        a1 = if A.null args then Nothing else rewriteArgs scope bound args
    in case v1, a1 of
      Nothing, Nothing -> Nothing
      _, _ -> Just (TInstantiation (fromMaybe v v1) (fromMaybe args a1))
  TTemplate h ps -> if A.null ps then Nothing else map (TTemplate h) (rewriteParts scope bound ps)
  _ -> Nothing
