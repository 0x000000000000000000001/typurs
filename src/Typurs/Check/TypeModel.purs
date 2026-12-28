module Typurs.Check.TypeModel where

import Prelude
import Control.Monad.ST as ST
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (any, foldl)
import Data.List (List(..))
import Data.Set as Set
import Data.Map as Map
import Data.Int as Int
import Data.Int.Bits (xor)
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String.CodeUnits as CU
import Data.String.Common (joinWith, split)
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Typurs.Check.Library as Library
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Template as Template
import Typurs.Literal as Literal
import Typurs.Memo as Memo
import Typurs.Memo (ComparisonInput, hashStr, memoTypeInScope, reuseExpansionWith, reuseMemberResolutionWith, reuseMemberResolutionWithR, reuseRelationWith, reuseResolutionWith, reuseScopedRelationWith, reuseStepWith, reuseSubRelationWith, reuseSubScopedRelationWith, reuseTypeFlag, reuseTypeValue, reuseTypeValueAt, sameTypeRef, withTypeMemo)
import Typurs.NameIndex as Names
import Typurs.Parser.Enum (decimal, parseNumber)
import Typurs.Syntax (Definition(..), TupleInfo, typeParam, FieldKind(..), TypeParam, TypeArg, Diagnostic, Expr(..), Field, Param, Type(..))

-- Local declarations use the source token index. Qualified module
-- definitions have no local token. An exported type can be identified
-- by its import path in a diagnostic, a hidden declaration cannot.
hiddenDeclaration :: Int
hiddenDeclaration = -1

type Definitions = Map.Map String Definition
type Substitution = Map.Map String Type

lookupDef :: String -> Definitions -> Maybe Definition
lookupDef = Memo.lookupDef

memberDef :: String -> Definitions -> Boolean
memberDef = Memo.memberDef

observeDefDeps :: forall a. Definitions -> Array String -> a -> a
observeDefDeps = Memo.observeDefDeps

sameDef :: Definition -> Definition -> Boolean
sameDef d1 d2 | Memo.sameDefRef d1 d2 = true
sameDef (AliasBody ps1 b1 a1 l1 i1) (AliasBody ps2 b2 a2 l2 i2) =
  a1 == a2 && l1 == l2 && i1 == i2 && sameTypeRef b1 b2 && A.length ps1 == A.length ps2 && samePs 0
  where
  samePs i
    | i >= A.length ps1 = true
    | otherwise = case A.index ps1 i, A.index ps2 i of
        Just p1, Just p2 ->
          p1.name == p2.name && p1.at == p2.at && p1.modifier == p2.modifier
            && p1.constraintAt == p2.constraintAt && p1.defaultAt == p2.defaultAt
            && sameTypeRef p1.constraint p2.constraint && sameTypeRef p1.defaultType p2.defaultType
            && samePs (i + 1)
        _, _ -> false
sameDef (Parameter t1) (Parameter t2) = sameTypeRef t1 t2
sameDef StaticParameter StaticParameter = true
sameDef _ _ = false

matchDefPresentMiss :: Definitions -> String -> Definition -> Boolean
matchDefPresentMiss defs k prev = case Memo.lookupDefPeekMiss defs k of
  Just cur -> sameDef cur prev
  Nothing -> false

reuseDefResolution :: Definitions -> Type -> (Definitions -> Type -> Type) -> Type
reuseDefResolution = reuseResolutionWith sameType matchDefPresentMiss sameDef

reuseDefMemberResolution :: Int -> Definitions -> String -> Type -> (Definitions -> String -> Type -> Type) -> Type
reuseDefMemberResolution = reuseMemberResolutionWith sameType matchDefPresentMiss sameDef

reuseDefMemberResolutionWithR :: forall r. Int -> Definitions -> String -> Type -> r -> (r -> Definitions -> String -> Type -> Type) -> Type
reuseDefMemberResolutionWithR = reuseMemberResolutionWithR sameType matchDefPresentMiss sameDef

reuseDefStep :: Int -> Definitions -> Int -> Array String -> Type -> (Definitions -> Int -> Array String -> Type -> Type) -> Type
reuseDefStep = reuseStepWith sameType matchDefPresentMiss sameDef

reuseDefExpansion :: Definitions -> String -> ComparisonInput -> (Type -> Type -> Boolean) -> (Definitions -> ComparisonInput -> Type) -> Type
reuseDefExpansion = reuseExpansionWith sameType matchDefPresentMiss sameDef

reuseDefRelation :: forall r. Definitions -> Int -> Type -> Type -> r -> (r -> Definitions -> Int -> Type -> Type -> Boolean) -> Boolean
reuseDefRelation = reuseRelationWith matchDefPresentMiss sameDef

reuseDefSubRelation :: forall r p. Definitions -> Int -> Type -> Type -> r -> p -> (r -> p -> Definitions -> Int -> Type -> Type -> Boolean) -> Boolean
reuseDefSubRelation = reuseSubRelationWith matchDefPresentMiss sameDef

reuseDefScopedRelation :: Definitions -> Int -> Array String -> Type -> Type -> (Definitions -> Int -> Array String -> Type -> Type -> Boolean) -> Boolean
reuseDefScopedRelation = reuseScopedRelationWith matchDefPresentMiss sameDef

reuseDefSubScopedRelation :: forall p r s. Definitions -> Int -> Array String -> Type -> Type -> p -> r -> s -> (p -> r -> s -> Definitions -> Int -> Type -> Type -> Boolean) -> Boolean
reuseDefSubScopedRelation = reuseSubScopedRelationWith matchDefPresentMiss sameDef

isBuiltinDef :: Definitions -> String -> Boolean
isBuiltinDef defs name = case lookupDef name defs of
  Nothing -> true
  Just (AliasBody _ _ _ level _) -> level < 0
  _ -> false

diagnostic :: Int -> Int -> String -> Diagnostic
diagnostic at code message = { at, site: -1, code, message }

umdAccess :: Int -> String -> Diagnostic
umdAccess at name = diagnostic at 2686 ("'" <> name <> "' refers to a UMD global, but the current file is a module. Consider adding an import instead.")

unknownName :: Int -> String -> Diagnostic
unknownName at name
  | A.elem name ["module", "require", "process", "Buffer"] =
      diagnostic at 2591 ("Cannot find name '" <> name <> "'. Do you need to install type definitions for node? Try `npm i --save-dev @types/node` and then add 'node' to the types field in your tsconfig.")
  | name == "$" =
      diagnostic at 2592 "Cannot find name '$'. Do you need to install type definitions for jQuery? Try `npm i --save-dev @types/jquery` and then add 'jquery' to the types field in your tsconfig."
  | A.elem name ["describe", "it", "test", "suite"] =
      diagnostic at 2593 ("Cannot find name '" <> name <> "'. Do you need to install type definitions for a test runner? Try `npm i --save-dev @types/jest` or `npm i --save-dev @types/mocha` and then add 'jest' or 'mocha' to the types field in your tsconfig.")
  | otherwise = diagnostic at 2304 ("Cannot find name '" <> name <> "'.")

-- Member and operator nodes carry the property/operator token. AliasArgument and
-- operand diagnostics instead underline the expression from its left edge.
first :: Expr -> Int
first = case _ of
  Literal at _ _ -> at
  TemplateObject at -> at
  Template at _ -> at
  Identifier at _ -> at
  ObjectLit at _ -> at
  Spread at _ -> at
  ArrayLit at _ -> at
  Optional value -> first value
  Chain at _ _ -> at
  Member _ obj _ -> first obj
  Index _ obj _ -> first obj
  ClassExpr at _ -> at
  New at _ _ _ -> at
  Call at _ _ _ -> at
  Unary at _ _ -> at
  Binary _ _ _ left _ -> first left
  Conditional _ cond _ _ -> first cond
  Arrow at _ _ _ _ _ -> at
  Cast at value _ -> min at (first value)
  Satisfies _ value _ -> first value
  Instantiation _ value _ -> first value
  Missing at -> at

unquote :: String -> String
unquote = Literal.unquote

sameCooked :: String -> String -> Boolean
sameCooked = Literal.sameCooked

-- Keep module-qualified names for type comparisons. Only the diagnostic
-- printer removes a private module prefix. Literal text and field names
-- are never interpreted as identifiers.
render :: Type -> String
render ty = formatType false ty

describeType :: Type -> String
describeType ty = formatType true ty

formatType :: Boolean -> Type -> String
formatType pretty input = go (if pretty then 8 else 24) input
  where
  go depth ty = case ty of
    TInfer -> "any"
    TAny -> "any"
    TUnknown -> "unknown"
    TNonNullUnknown -> "{}"
    TNever -> "never"
    TVoid -> "void"
    TString -> "string"
    TNonPrimitive -> "object"
    TSymbol -> "symbol"
    TUnique _ _ -> "unique symbol"
    TTemplate head ps -> head <> joinWith "" (map (\p -> recur p.ty <> p.tail) ps)
    TNumber -> "number"
    TBigInt -> "bigint"
    TBoolean -> "boolean"
    TNull -> "null"
    TUndefined -> "undefined"
    TLiteral value TString -> Literal.quoted (unquote value)
    TLiteral value _ -> value
    TEnumMember name key _ _ -> label name <> "." <> key
    TNamed _ name args
      | A.null args -> label name
      | depth <= 0 -> label name <> "<...>"
      | otherwise -> label name <> renderParams (map (recur <<< _.ty) args)
    TInstantiation t args
      | depth <= 0 -> recur t <> "<...>"
      | otherwise -> recur t <> "<" <> joinWith ", " (map (recur <<< _.ty) args) <> ">"
    TQuery _ root path -> "typeof " <> joinWith "." (A.cons (label root) path)
    TConditional _ t bound yes no
      | depth <= 0 -> "(... ? ... : ...)"
      | otherwise -> "(" <> recur t <> " extends " <> recur bound <> " ? " <> recur yes <> " : " <> recur no <> ")"
    TInference _ n bound -> "infer " <> n <> (if inferred bound then "" else " extends " <> recur bound)
    TMapped m
      | depth <= 0 -> "{ ... }"
      | otherwise -> "{ " <> (if m.readonly == "" then "" else m.readonly <> " ") <> "[" <> m.name <> " in " <> recur m.keys <>
          (if inferred m.rename then "" else " as " <> recur m.rename) <> "]" <> m.optional <> ": " <> recur m.value <> " }"
    TPredicate _ name _ assertion target ->
      (if assertion then "asserts " else "") <> name <> (if inferred target then "" else " is " <> recur target)
    TKeyOf t -> "keyof " <> recur t
    TIndexed _ t key -> recur t <> "[" <> recur key <> "]"
    TSlot _ name opt spread t ->
      (if spread then "..." else "") <> (if name == "" then "" else name <> (if opt then "?: " else ": ")) <>
        recur t <> (if opt && name == "" then "?" else "")
    TTupleOverflow -> "any"
    TTuple { readonly: ro } ts
      | depth <= 0 -> (if ro then "readonly [...]" else "[...]")
      | otherwise -> (if ro then "readonly " else "") <> "[" <> joinWith ", " (map recur ts) <> "]"
    TReadonlyArray t -> "readonly " <> go depth (TArray t)
    TArray t -> case t of
      TUnion _ -> "(" <> recur t <> ")[]"
      TIntersection _ -> "(" <> recur t <> ")[]"
      _ -> recur t <> "[]"
    TUnion ts
      | depth <= 0 -> "..."
      | otherwise -> joinWith " | " (map recur ts)
    TIntersection ts
      | depth <= 0 -> "..."
      | otherwise -> joinWith " & " (map recur ts)
    TObject fs | Just {ty: TFunction _ _ (TNamed _ name _)} <- A.find isClassKey fs -> "typeof " <> label name
    TObject fs ->
      let field f = case f.kind of
            AccessorKey a | a.getter && not pretty ->
              "get " <> f.name <> "(): " <> recur f.ty <> "; set " <> f.name <> "(value: " <> recur a.write <> "); "
            CallKey -> recur f.ty <> "; "
            MergedCallKey _ -> recur f.ty <> "; "
            ConstructorTypeKey abstract -> (if abstract then "abstract new " else "new ") <> recur f.ty <> "; "
            ConstructKey -> "new " <> recur f.ty <> "; "
            IndexKey ro key -> (if ro then "readonly [" else "[") <> f.name <> ": " <> recur key <> "]: " <> recur f.ty <> "; "
            _ -> (if isReadonly f then "readonly " else "") <> f.name <> (if f.optional then "?" else "") <> ": " <> recur f.ty <> "; "
      in case enumName fs of
        Just name -> "typeof " <> label name
        Nothing ->
          if A.null fs then "{}"
          else if depth <= 0 then "{ ... }"
          else if pretty && A.length fs > 24 then "{ " <> joinWith "" (map field (A.take 24 fs)) <> "...; }"
          else "{ " <> joinWith "" (map field fs) <> "}"
    TFunction names ps result
      | depth <= 0 -> "(...) => ..."
      | otherwise ->
          let param p = (if p.rest then "..." else "") <> p.name <> (if p.optional then "?" else "") <> ": " <> recur p.ty
          in renderParams (map _.name names) <> "(" <> joinWith ", " (map param ps) <> ") => " <> recur result
    where
    recur t = go (depth - 1) t
  label n
    | pretty && CU.take 1 n == "#" && CU.contains (Pattern "#") (CU.drop 1 n) =
        fromMaybe n (A.last (split (Pattern "#") n))
    | otherwise = n

-- Calls expose the ordinary runtime value. The predicate itself belongs
-- to the signature and survives substitution until an overload is chosen.
returnValue :: Type -> Type
returnValue (TPredicate _ _ _ assertion _) = if assertion then TVoid else TBoolean
returnValue t = t

-- The initial "this" parameter declares the receiver. It is absent from
-- the JavaScript argument list and from predicate positions.
runtimeParameters :: Array Param -> Array Param
runtimeParameters ps = case A.head ps of
  Just p | p.name == "this" -> A.drop 1 ps
  _ -> ps

-- A callback supplies the entire remaining parameter list as evidence
-- for a variadic type parameter. Keep labels and optional positions.
parameterTuple :: Array Param -> Type
parameterTuple [p] | p.rest = p.ty
parameterTuple ps =
  let slot p = TSlot { at: -1, start: -1 } p.name p.optional p.rest p.ty
  in normalizeTuple { at: -1, starts: [], readonly: false } (map slot ps)

-- A concrete tuple in a rest position accepts each element separately.
-- An open tuple with a trailing array still has a variadic tail.
restParameters :: (Type -> Type) -> Array Param -> Param -> Type -> Array Param
restParameters wrap ps p ty =
  let fixed = A.dropEnd 1 ps
      slot t = case t of
        TSlot _ _ _ true (TArray el) -> p { rest = true, optional = false, ty = TArray (wrap el) }
        TSlot _ _ _ true (TReadonlyArray el) -> p { rest = true, optional = false, ty = TArray (wrap el) }
        TSlot _ _ _ true inner -> p { rest = true, optional = false, ty = wrap inner }
        _ -> p { rest = false, optional = optionalSlot t, ty = wrap (slotType t) }
      array t = A.snoc fixed (p { ty = TArray (wrap t) })
      tupleSlots = case _ of
        TTuple _ ts | not (A.any restSlot (A.dropEnd 1 ts)) -> Just ts
        _ -> Nothing
      unionTuples arms =
        let lists = A.mapMaybe tupleSlots arms
        in if A.length lists /= A.length arms || A.null lists then Nothing
           else
             let fixedOf ts = A.takeWhile (not <<< restSlot) ts
                 restOf ts = case A.last ts of
                   Just s | restSlot s -> Just (slotType s)
                   _ -> Nothing
                 fixedLists = map fixedOf lists
                 maxFixed = foldl (\m xs -> max m (A.length xs)) 0 fixedLists
                 atPos i =
                   let items = A.mapMaybe (\xs -> A.index xs i) fixedLists
                       opt = A.length items < A.length fixedLists || A.any optionalSlot items
                   in p { rest = false, optional = opt, ty = wrap (union (map slotType items)) }
                 built = A.mapWithIndex (\i _ -> atPos i) (A.replicate maxFixed unit)
                 rests = A.mapMaybe restOf lists
                 tail = if A.null rests then [] else [p { rest = true, optional = false, ty = TArray (wrap (union rests)) }]
             in Just (fixed <> built <> tail)
  in case ty of
    TTuple _ ts | not (A.any restSlot (A.dropEnd 1 ts)) -> fixed <> map slot ts
    TUnion arms | Just expanded <- unionTuples arms -> expanded
    TArray t -> array t
    TReadonlyArray t -> array t
    TAny -> A.snoc fixed (p { ty = TAny })
    _ -> ps

renderParams :: Array String -> String
renderParams names = if A.null names then "" else "<" <> joinWith ", " names <> ">"

widen :: Type -> Type
widen (TLiteral _ ty) = ty
widen (TEnumMember name _ _ _) = TNamed (-1) name []
widen ty = ty

-- An enum's value namespace contains its own nominal members.
enumName :: Array Field -> Maybe String
enumName fs = case A.head fs of
  Just {ty: TEnumMember name _ _ _} ->
    if A.all (\f -> case f.ty of
          TEnumMember owner key _ _ -> owner == name && key == f.name
          _ -> false) fs then Just name else Nothing
  _ -> Nothing

-- A re-export may point back to its containing namespace. Each edge
-- consumes a source segment, so lookup terminates even on a cycle.
namespaceTarget :: Definitions -> String -> Maybe String
namespaceTarget defs name = case lookupDef name defs of
  Just (AliasBody _ (TNamed _ "@namespace" [{ty: TNamed _ target []}]) _ _ _) -> Just target
  _ -> Nothing

lookupType :: Definitions -> String -> Maybe Definition
lookupType defs name = case lookupDef name defs of
  Nothing | Just dot1 <- CU.indexOf (Pattern ".") name, Just _ <- CU.indexOf' (Pattern ".") (dot1 + 1) name ->
    let parts = split (Pattern ".") name
        follow owner i = case A.index parts i of
          Just key ->
            let path = owner <> "." <> key
            in if i + 1 == A.length parts then lookupDef path defs
               else follow (fromMaybe path (namespaceTarget defs path)) (i + 1)
          Nothing -> Nothing
    in case A.head parts of
      Just root -> follow root 1
      Nothing -> Nothing
  direct -> direct

buildEnumMemberIndex :: Type -> Names.Index Type
buildEnumMemberIndex = case _ of
  TUnion ts ->
    let pairs = A.mapMaybe (\t -> case t of
          TEnumMember _ member _ _ -> Just (Tuple member t)
          _ -> Nothing) ts
    in Names.fromPairs pairs
  _ -> Names.fromPairs []

qualified :: Definitions -> String -> Maybe Type
qualified defs fullName = case CU.lastIndexOf (Pattern ".") fullName of
  Just idx | idx > 0 -> follow 0 (CU.take idx fullName)
    where
    key = CU.drop (idx + 1) fullName
    follow depth owner
      | depth >= 8 = Nothing
      | otherwise = case lookupDef owner defs of
          Just (AliasBody _ uTy@(TUnion ts) _ _ _) ->
            if A.length ts >= 8 then Names.lookup key (reuseTypeValue uTy buildEnumMemberIndex)
            else A.find (\t -> case t of
              TEnumMember _ member _ _ -> member == key
              _ -> false) ts
          Just (AliasBody _ t@(TEnumMember _ member _ _) _ _ _) | member == key -> Just t
          Just (AliasBody [] (TNamed at next []) _ _ _) | at < 0 && at /= -2 -> follow (depth + 1) next
          _ -> Nothing
  _ -> Nothing

inferred :: Type -> Boolean
inferred TInfer = true
inferred _ = false

isAny :: Type -> Boolean
isAny TAny = true
isAny TInfer = true
isAny _ = false

-- Collapse primitive repetitions while retaining the original union order.
union :: Array Type -> Type
union [] = TNever
union [t] = case t of
  TUnion _ -> unionMany [t]
  _ -> t
union types@[a, b] = case a, b of
  TNever, TUnion _ -> unionMany [b]
  TNever, _ -> b
  TUnion _, TNever -> unionMany [a]
  _, TNever -> a
  TAny, _ -> TAny
  _, TAny -> TAny
  TUnion _, _ -> unionMany types
  _, TUnion _ -> unionMany types
  TUnknown, TInfer -> TUnion types
  TInfer, TUnknown -> TUnion types
  TUnknown, _ -> TUnknown
  _, TUnknown -> TUnknown
  _, _ -> if sameType a b then a else TUnion types
union types = unionMany types

unionMany :: Array Type -> Type
unionMany types =
  let large (TUnion xs) = A.length xs > 16
      large _ = false
      parts =
        if A.length types > 16 || A.any large types then distinctUnion types
        else ST.run do
          out <- STA.new
          let hasSameArr t = go 0
                where
                go j = do
                  mb <- STA.peek j out
                  case mb of
                    Nothing -> pure false
                    Just x -> if sameTypeRef x t || sameType x t then pure true else go (j + 1)
              collect i arr = case A.index arr i of
                Nothing -> pure true
                Just t -> case t of
                  TNever -> collect (i + 1) arr
                  TAny -> pure false
                  TUnion nested -> do
                    ok <- collect 0 nested
                    if ok then collect (i + 1) arr else pure false
                  _ -> do
                    dup <- hasSameArr t
                    when (not dup) (void (STA.push t out))
                    collect (i + 1) arr
          ok <- collect 0 types
          if ok then STA.unsafeFreeze out else pure [ TAny ]
      isUnknown TUnknown = true
      isUnknown _ = false
      isInfer TInfer = true
      isInfer _ = false
  in case parts of
    [] -> TNever
    [t] -> t
    ts | A.any isUnknown ts && not (A.any isInfer ts) -> TUnknown
    ts -> TUnion ts

-- A printed type is only a bucket key. Two alternatives can print
-- alike despite different grouping or nested unique symbol identities.
-- Keep the first occurrence of each distinct type in source order.
distinctUnion :: Array Type -> Array Type
distinctUnion types = case types of
  [] -> []
  [TNever] -> []
  [TAny] -> [TAny]
  [t@(TUnion _)] -> distinctMany (flattenAll [t])
  [t] -> [t]
  [a, b] | not (needsFlat a) && not (needsFlat b) ->
    if sameTypeRef a b || sameType a b then [a] else [a, b]
  _ ->
    let values = if A.any needsFlat types then flattenAll types else types
    in distinctMany values
  where
  needsFlat = case _ of
    TNever -> true
    TUnion _ -> true
    TAny -> true
    _ -> false
  flattenAll arr = ST.run do
    out <- STA.new
    let pushFlat t = case t of
          TNever -> pure unit
          TUnion ts -> pushArr ts 0 (A.length ts)
          _ -> do
            _ <- STA.push t out
            pure unit
        pushArr xs i lim
          | i >= lim = pure unit
          | otherwise = case A.index xs i of
              Nothing -> pure unit
              Just x -> do
                pushFlat x
                pushArr xs (i + 1) lim
    pushArr arr 0 (A.length arr)
    STA.unsafeFreeze out
  anyType TAny = true
  anyType _ = false
  inBucket target = go
    where
    go Nil = false
    go (Cons x xs) = if sameTypeRef target x || sameType target x then true else go xs
  isSimpleStrLit = case _ of
    TLiteral raw TString ->
      let len = CU.length raw
      in len >= 2 && CU.charAt 0 raw == Just '"' && CU.charAt (len - 1) raw == Just '"' && not (hasBackslash 1 (len - 1) raw)
    _ -> false
  hasBackslash i lim s
    | i >= lim = false
    | otherwise = case CU.charAt i s of
        Just '\\' -> true
        _ -> hasBackslash (i + 1) lim s
  rawOfLit = case _ of
    TLiteral raw _ -> raw
    _ -> ""
  distinctMany values
    | A.any anyType values = [TAny]
    | A.length values <= 1 = values
    | A.length values <= 4 =
        let add acc t = if A.any (\x -> sameTypeRef x t || sameType x t) acc then acc else A.snoc acc t
        in foldl add [] values
    | A.all isSimpleStrLit values =
        Names.mergeByKey (\first _ -> first) (map rawOfLit values) values
    | otherwise =
        let mix h v = xor (h * 16777619) v
            shortHash = case _ of
              TString -> 11
              TNumber -> 12
              TBigInt -> 13
              TBoolean -> 14
              TNull -> 15
              TUndefined -> 16
              TVoid -> 17
              TSymbol -> 18
              TUnknown -> 19
              TAny -> 1
              TInfer -> 1
              TTupleOverflow -> 1
              TNever -> 21
              TNonPrimitive -> 22
              TNonNullUnknown -> 100
              TLiteral raw TString -> mix 2001 (hashStr (unquote raw))
              TLiteral raw TNumber -> mix 2002 (case parseNumber raw of
                Just x -> Int.floor x
                Nothing -> hashStr raw)
              TLiteral raw _ -> mix 2003 (hashStr raw)
              TEnumMember nm k _ _ -> mix (mix 2004 (hashStr nm)) (hashStr k)
              TNamed _ nm args -> mix (mix 2005 (hashStr nm)) (A.length args)
              TObject [] -> 100
              t@(TObject fs) ->
                if (if A.length fs <= 4 then hasObjectTag t else reuseTypeFlag 9 t hasObjectTag) then 2006
                else case A.head fs, A.last fs of
                  Just f, Just l ->
                    let hf = if isNamed f then hashStr f.name else 1
                        hl = if isNamed l then hashStr l.name else 1
                    in mix (mix (mix 2006 (A.length fs)) hf) hl
                  _, _ -> 100
              TArray _ -> 2007
              TReadonlyArray _ -> 2008
              TTuple _ xs -> mix 2009 (A.length xs)
              TFunction _ ps _ -> mix 2010 (A.length ps)
              TIntersection [x] -> shortHash x
              TIntersection xs -> mix 2011 (A.length xs)
              TUnion [x] -> shortHash x
              TUnion xs -> mix 2012 (A.length xs)
              TIndexed _ _ _ -> 2013
              TKeyOf _ -> 2014
              TConditional _ _ _ _ _ -> 2015
              TMapped _ -> 2016
              TUnique i _ -> mix 2017 i
              _ -> 2018
            hashKey = case _ of
              TString -> 11
              TNumber -> 12
              TBigInt -> 13
              TBoolean -> 14
              TNull -> 15
              TUndefined -> 16
              TVoid -> 17
              TSymbol -> 18
              TUnknown -> 19
              TAny -> 1
              TInfer -> 1
              TTupleOverflow -> 1
              TNever -> 21
              TNonPrimitive -> 22
              TNonNullUnknown -> 100
              TUnique i n -> mix (mix 3001 i) (hashStr n)
              TLiteral raw TString -> mix 2001 (hashStr (unquote raw))
              TLiteral raw TNumber -> mix 2002 (case parseNumber raw of
                Just x -> Int.floor x
                Nothing -> hashStr raw)
              TLiteral raw _ -> mix 2003 (hashStr raw)
              TEnumMember nm k _ _ -> mix (mix 3004 (hashStr nm)) (hashStr k)
              TNamed _ nm [] -> mix 3005 (hashStr nm)
              TNamed _ nm args -> case A.head args of
                Just a -> mix (mix (mix 3006 (hashStr nm)) (A.length args)) (shortHash a.ty)
                Nothing -> mix 3005 (hashStr nm)
              TObject [] -> 100
              t@(TObject fs) ->
                if (if A.length fs <= 4 then hasObjectTag t else reuseTypeFlag 9 t hasObjectTag) then 3007
                else
                  let hashField h f = case f.kind of
                        CallKey -> mix (mix h 11) (shortHash f.ty)
                        MergedCallKey _ -> mix (mix h 11) (shortHash f.ty)
                        ConstructorTypeKey a -> mix (mix (mix h 12) (if a then 1 else 0)) (shortHash f.ty)
                        ConstructKey -> mix (mix h 13) (shortHash f.ty)
                        IndexKey ro k -> mix (mix (mix (mix h 14) (if ro then 1 else 0)) (shortHash k)) (shortHash f.ty)
                        AccessorKey a | a.getter -> mix (mix (mix (mix h 15) (hashStr f.name)) (shortHash f.ty)) (shortHash a.write)
                        _ -> mix (mix (mix (mix h (if f.optional then 17 else 16)) (if isReadonly f then 1 else 0)) (hashStr f.name)) (shortHash f.ty)
                      len = A.length fs
                      lim = min len 12
                      goF i acc
                        | i >= lim = acc
                        | otherwise = case A.index fs i of
                            Just f -> goF (i + 1) (hashField acc f)
                            Nothing -> acc
                      h0 = goF 0 (mix 3007 len)
                  in if len > 12 then case A.index fs (len - 1) of
                       Just lf -> hashField h0 lf
                       Nothing -> h0
                     else h0
              TArray inner -> mix 3008 (shortHash inner)
              TReadonlyArray inner -> mix 3009 (shortHash inner)
              TTuple _ xs -> case A.head xs of
                Just x -> mix (mix 3010 (A.length xs)) (shortHash x)
                Nothing -> 3010
              TFunction _ ps ret -> mix (mix 3011 (A.length ps)) (shortHash ret)
              TIntersection [x] -> hashKey x
              TIntersection xs -> case A.head xs, A.last xs of
                Just f, Just l -> mix (mix (mix 3012 (A.length xs)) (shortHash f)) (shortHash l)
                _, _ -> 3012
              TUnion [x] -> hashKey x
              TIndexed _ o k -> mix (mix 3013 (shortHash o)) (shortHash k)
              TKeyOf inner -> mix 3014 (shortHash inner)
              TConditional _ p _ y _ -> mix (mix 3015 (shortHash p)) (shortHash y)
              TMapped m -> mix 3016 (shortHash m.keys)
              TTemplate h _ -> mix 3017 (hashStr h)
              _ -> 3018
            n = A.length values
        in ST.run do
             out <- STA.new
             let loop i seen
                   | i >= n = pure unit
                   | otherwise = case A.index values i of
                       Nothing -> pure unit
                       Just t ->
                         let h = hashKey t
                             bucket = fromMaybe Nil (Map.lookup h seen)
                         in if inBucket t bucket then loop (i + 1) seen
                            else do
                              _ <- STA.push t out
                              loop (i + 1) (Map.insert h (Cons t bucket) seen)
             loop 0 Map.empty
             STA.unsafeFreeze out

optional :: Boolean -> Type -> Type
optional false t = t
optional true t = case t of
  TUndefined -> TUndefined
  TNever -> TUndefined
  TAny -> TAny
  TUnion xs ->
    let scan i hasUndef = case A.index xs i of
          Nothing -> if hasUndef then 1 else 2
          Just TUndefined -> scan (i + 1) true
          Just TAny -> 0
          Just TInfer -> 0
          Just TTupleOverflow -> 0
          Just TUnknown -> 0
          Just TNever -> 0
          Just (TUnion _) -> 0
          Just _ -> scan (i + 1) hasUndef
    in case scan 0 false of
      1 -> t
      2 -> TUnion (A.snoc xs TUndefined)
      _ -> unionMany [ t, TUndefined ]
  _ -> TUnion [ t, TUndefined ]

-- A bare ? adds optionality just like +?. An unmodified mapping
-- preserves the source property when its declaration is available.
mappedOptional :: String -> Boolean -> Boolean
mappedOptional "" inherited = inherited
mappedOptional modifier _ = modifier /= "-?"

privateField :: Field -> Boolean
privateField f = case f.kind of
  ClassProperty _ "private-id" _ -> true
  _ -> false

fieldNamed :: String -> Array Field -> Maybe Field
fieldNamed name fields = find 0
  where
  -- Keep the ordered search local so each lookup needs no predicate closure.
  find i = case A.index fields i of
    -- A class constructor exposes its own instance, not the prototype of
    -- the base class. This property is not an ordinary static declaration.
    Nothing | name == "prototype", Just ctor <- A.find isClassKey fields
      , TFunction params _ instanceTy <- ctor.ty ->
        let ty = substitute (instantiate params (map (const TAny) params)) instanceTy
        in Just (ctor { kind = NamedKey, name = name, ty = ty })
    Nothing -> Nothing
    Just f
      | f.name == name && isNamed f && not (privateField f) -> Just f
      | otherwise -> find (i + 1)

isReadonly :: Field -> Boolean
isReadonly f = case f.kind of
  ClassProperty _ _ info -> info.readonly
  IndexKey ro _ -> ro
  ComputedKey ro _ -> ro
  ReadonlyKey -> true
  _ -> false

-- Copying a property may change its writability, but it does not change
-- which key (or set of keys) the property represents.
copyReadonly :: Boolean -> Field -> Field
copyReadonly ro f = case f.kind of
  IndexKey _ key -> f { kind = IndexKey ro key }
  ComputedKey _ key -> f { kind = ComputedKey ro key }
  AccessorKey _ | not ro -> f
  AccessorKey a | not (inferred a.key) -> f { kind = ComputedKey true a.key }
  _ | isNamed f -> f { kind = if ro then ReadonlyKey else NamedKey }
  _ -> f

isReadonlyArray :: Type -> Boolean
isReadonlyArray (TTuple { readonly: true } _) = true
isReadonlyArray (TReadonlyArray _) = true
isReadonlyArray _ = false

restSlot :: Type -> Boolean
restSlot (TSlot _ _ _ spread _) = spread
restSlot _ = false

optionalSlot :: Type -> Boolean
optionalSlot (TSlot _ _ opt _ _) = opt
optionalSlot _ = false

slotType :: Type -> Type
slotType = case _ of
  TSlot _ _ _ true (TArray el) -> el
  TSlot _ _ _ true (TReadonlyArray el) -> el
  TSlot pos _ _ true t -> TIndexed pos.at t TNumber
  TSlot _ _ opt false t -> optional opt t
  t -> t

-- TypeScript applies this bound when splicing a tuple into the
-- accumulated prefix. A fixed suffix alone does not trigger it.
tupleOverflow :: Int -> Int -> Boolean
tupleOverflow prefix count = prefix + count >= 10000

expressionOverflow :: Int -> Diagnostic
expressionOverflow at = diagnostic at 2800 "Expression produces a tuple type that is too large to represent."

tupleElement :: Array Type -> Type
tupleElement = union <<< map slotType

-- A required suffix turns preceding optional positions into fixed
-- positions whose value may still be undefined. Once a concrete rest
-- starts, all subsequent variable slots share one element union.
normalizeTuple :: TupleInfo -> Array Type -> Type
normalizeTuple info ts =
  let required t = not (optionalSlot t || restSlot t)
      lastFixed = fromMaybe (-1) (A.findLastIndex required ts)
      fix i t = case t of
        TSlot pos label true false item | i < lastFixed ->
          TSlot pos label false false (optional true item)
        _ -> t
      fixed = if A.any optionalSlot ts then A.mapWithIndex fix ts else ts
      dynamic = case _ of
        TSlot _ _ _ true (TArray _) -> true
        TSlot _ _ _ true (TReadonlyArray _) -> true
        _ -> false
      variable t = dynamic t || optionalSlot t
      normalized = case A.findIndex dynamic fixed, A.findLastIndex variable fixed of
        Just start, Just end | start < end ->
          let middle = tupleElement (A.slice start (end + 1) fixed)
              slot = TSlot { at: -1, start: -1 } "" false true (TArray middle)
          in A.take start fixed <> [slot] <> A.drop (end + 1) fixed
        _, _ -> fixed
  in case normalized of
    [slot] | dynamic slot -> if info.readonly then TReadonlyArray (slotType slot) else TArray (slotType slot)
    _ -> TTuple info normalized

tupleMinimum :: Array Type -> Int
tupleMinimum = A.length <<< A.filter (\t -> not (restSlot t || optionalSlot t))

tupleLength :: Array Type -> Type
tupleLength ts =
  if A.any restSlot ts then TNumber
  else union (map (\n -> TLiteral (show n) TNumber) (A.range (tupleMinimum ts) (A.length ts)))

-- Only the prefix has named positions. An access beyond it can
-- yield the repeated element or any of the trailing elements.
tupleAt :: Boolean -> Array Type -> Int -> Maybe Type
tupleAt strict ts i = case A.findIndex restSlot ts of
  Just pos | pos <= i ->
    Just (optional (strict && i >= A.length ts - 1) (tupleElement (A.drop pos ts)))
  _ -> map slotType (A.index ts i)

-- A nonnegative numeric key need not fit a machine index. Fractional
-- and large keys cannot name a fixed slot but still see the rest type.
tupleRead :: Boolean -> Array Type -> Type -> Maybe Type
tupleRead strict ts key = case tupleIndexName key of
  Just raw | Just i <- Int.fromString raw, i >= 0 -> tupleAt strict ts i
           | Just n <- parseNumber raw, n >= 0.0, Just pos <- A.findIndex restSlot ts ->
               Just (optional (strict && n >= Int.toNumber (A.length ts - 1)) (tupleElement (A.drop pos ts)))
  _ -> Nothing

-- Check a concrete source against a fixed prefix, repeated middle and
-- trailing required elements. Length and readonly checks are separate.
tupleFits :: (Type -> Type -> Boolean) -> Array Type -> Array Type -> Boolean
tupleFits compatible xs ys =
  let n = A.length xs
      m = A.length ys
      rest = A.findIndex restSlot ys
      check i x =
        let target = case rest of
              Just pos | i >= pos -> max pos (i - n + m)
              _ -> i
        in case A.index ys target of
          Just y -> compatible x y
          Nothing -> false
      -- A source rest cannot guarantee a required position before or
      -- after the target rest, even if the total minimum length suffices.
      lengths = tupleMinimum xs >= tupleMinimum ys && case A.findIndex restSlot xs, rest of
        Just start, Just pos -> start >= pos && n - start >= m - pos
        Just _, Nothing -> false
        Nothing, _ -> isJust rest || n <= m
      -- A slot comparison can recurse into more tuples through a
      -- method result. Stop at the first failure, before starting
      -- another branch of the relation or allocating a Boolean array.
      go i = case A.index xs i of
        Nothing -> true
        Just x | check i x -> go (i + 1)
        _ -> false
  in lengths && go 0

-- Numeric literal keys are canonicalized, while a quoted key must
-- already spell the numeric property exactly ("01" is a different key).
tupleIndexName :: Type -> Maybe String
tupleIndexName (TLiteral raw TNumber) = map decimal (parseNumber raw)
tupleIndexName (TLiteral raw TString) | numericName (unquote raw) = Just (unquote raw)
tupleIndexName _ = Nothing

tuplePosition :: Type -> Maybe Int
tuplePosition key = tupleIndexName key >>= Int.fromString

tupleIndexError :: Int -> Type -> Array Type -> Type -> Maybe Diagnostic
tupleIndexError at owner ts key = case tupleIndexName key of
  Just raw | not (A.any restSlot ts) ->
    case Int.fromString raw of
      Just i | i >= 0 && i < A.length ts -> Nothing
      _ | CU.take 1 raw == "-" -> Just (diagnostic at 2514 "A tuple type cannot be indexed with a negative value.")
      _ -> Just (diagnostic at 2493 ("Tuple type '" <> describeType owner <> "' of length '" <>
        show (A.length ts) <> "' has no element at index '" <> raw <> "'."))
  _ -> Nothing

isPublic :: Field -> Boolean
isPublic f = case f.kind of
  ClassProperty _ visibility _ -> visibility == "public"
  ClassConstructor _ -> false
  AbstractClass _ _ -> false
  _ -> true

hasLiteralParameter :: Type -> Boolean
hasLiteralParameter (TFunction _ ps _) = A.any (case _ of
  { ty: TLiteral _ _ } -> true
  _ -> false) ps
hasLiteralParameter _ = false

sameMethodOverload :: Field -> Field -> Boolean
sameMethodOverload f m = f.name == m.name && case f.kind, m.kind of
  MethodKey, MethodKey -> true
  ClassProperty o1 a1 i1, ClassProperty o2 a2 i2 -> i1.method && i2.method && o1 == o2 && a1 == a2
  _, _ -> false

isOverloadableMethod :: FieldKind -> Boolean
isOverloadableMethod = case _ of
  MethodKey -> true
  ClassProperty _ _ info -> info.method
  _ -> false

fieldNamedObj :: Type -> String -> Array Field -> Maybe Field
fieldNamedObj obj name fs
  | A.length fs < 16 || name == "prototype" = fieldNamed name fs
  | otherwise = Names.lookupFirst name (fieldIndexOf obj)

-- Indexed variant of `readField` for large object types.
readFieldObj :: Type -> String -> Array Field -> Maybe Field
readFieldObj obj name fs
  | A.length fs < 16 || name == "prototype" = readField name fs
  | otherwise = case Names.lookupGroup name (fieldIndexOf obj) of
      Names.GroupNone -> Nothing
      Names.GroupOne f -> Just f
      Names.GroupMany (Cons f rest) | isOverloadableMethod f.kind ->
        let methods = collectMethods f rest [f.ty]
        in case methods of
             [_] -> Just f
             _ -> Just (f { ty = TIntersection methods })
      Names.GroupMany (Cons f _) -> Just f
      Names.GroupMany Nil -> Nothing
  where
  collectMethods _ Nil acc = acc
  collectMethods first (Cons m ms) acc =
    if sameMethodOverload first m then collectMethods first ms (A.snoc acc m.ty)
    else collectMethods first ms acc

-- Method signatures with the same key form a single overloaded value.
-- Keep the individual fields intact for declaration and conflict checking.
readField :: String -> Array Field -> Maybe Field
readField name fs = find 0
  where
  n = A.length fs
  find i
    | i >= n = Nothing
    | otherwise = case A.index fs i of
        Nothing -> Nothing
        Just f | f.name == name && isNamed f && not (privateField f) ->
          if not (isOverloadableMethod f.kind) then Just f
          else scanMore f (i + 1)
        _ -> find (i + 1)
  scanMore f j
    | j >= n = Just f
    | otherwise = case A.index fs j of
        Nothing -> Just f
        Just m | m.name == name && sameMethodOverload f m ->
          Just (f { ty = TIntersection (collectRest f (j + 1) [f.ty, m.ty]) })
        _ -> scanMore f (j + 1)
  collectRest f k acc
    | k >= n = acc
    | otherwise = case A.index fs k of
        Nothing -> acc
        Just m | m.name == name && sameMethodOverload f m -> collectRest f (k + 1) (A.snoc acc m.ty)
        _ -> collectRest f (k + 1) acc

isNamed :: Field -> Boolean
isNamed f = case f.kind of
  ClassProperty _ _ _ -> true
  NamedKey -> true
  AccessorKey a -> inferred a.key
  ReadonlyKey -> true
  MethodKey -> true
  ComputedKey _ (TEnumMember _ _ { literal: Just _ } _) -> true
  _ -> false

-- Canonical identity key for named and fixed-key computed fields (unique
-- symbols, static queries, and enum members) shared between base-delegation
-- summaries and field verification without colliding across namespaces.
plainBaseFieldKey :: Field -> Maybe String
plainBaseFieldKey f
  | isNamed f = Just ("N:" <> f.name)
  | otherwise = case f.kind of
      ComputedKey _ (TUnique id name) -> Just ("U:" <> show id <> ":" <> name)
      ComputedKey _ (TQuery _ root parts) -> Just ("Q:" <> joinWith "." (A.cons root parts))
      ComputedKey _ (TEnumMember en mem _ _) -> Just ("E:" <> en <> "." <> mem)
      _ -> Nothing

isClassKey :: Field -> Boolean
isClassKey f = case f.kind of
  ClassConstructor _ -> true
  AbstractClass _ _ -> true
  ClassKey -> true
  _ -> false

isConstruct :: Field -> Boolean
isConstruct f = case f.kind of
  ConstructorTypeKey _ -> true
  ConstructKey -> true
  ClassConstructor _ -> true
  AbstractClass _ _ -> true
  ClassKey -> true
  _ -> false

abstractConstructor :: Field -> Boolean
abstractConstructor f = case f.kind of
  ConstructorTypeKey abstract -> abstract
  AbstractClass _ _ -> true
  _ -> false

isCall :: Field -> Boolean
isCall f = case f.kind of
  CallKey -> true
  MergedCallKey _ -> true
  _ -> false

-- Stop at the first differing component. Rendering loses the nesting
-- of unions and intersections and the identities of unique symbols.
sameElements :: forall a. (a -> a -> Boolean) -> Array a -> Array a -> Boolean
sameElements equal xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y -> if equal x y then go (i + 1) else false
    _, _ -> true

allZip :: forall a b. (a -> b -> Boolean) -> Array a -> Array b -> Boolean
allZip f xs ys = go 0
  where
  n = min (A.length xs) (A.length ys)
  go i
    | i >= n = true
    | otherwise = case A.index xs i, A.index ys i of
        Just x, Just y | f x y -> go (i + 1)
        _, _ -> false

foldZip :: forall a b c. (c -> a -> b -> c) -> c -> Array a -> Array b -> c
foldZip f init xs ys = go 0 init
  where
  n = min (A.length xs) (A.length ys)
  go i acc
    | i >= n = acc
    | otherwise = case A.index xs i, A.index ys i of
        Just x, Just y -> go (i + 1) (f acc x y)
        _, _ -> acc

primitiveMatch :: Type -> Type -> Boolean
primitiveMatch a b = case a, b of
  TNumber, TNumber -> true
  TBigInt, TBigInt -> true
  TString, TString -> true
  TBoolean, TBoolean -> true
  TSymbol, TSymbol -> true
  _, _ -> false

sameTypes :: Array Type -> Array Type -> Boolean
sameTypes xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y -> if sameType x y then go (i + 1) else false
    _, _ -> true

sameTypeArgs :: Array { at :: Int, ty :: Type } -> Array { at :: Int, ty :: Type } -> Boolean
sameTypeArgs xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y -> if sameType x.ty y.ty then go (i + 1) else false
    _, _ -> true

sameArguments :: Array Type -> Array Type -> Boolean
sameArguments xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y -> if sameArgument x y then go (i + 1) else false
    _, _ -> true

sameArgItems :: Array { at :: Int, ty :: Type } -> Array { at :: Int, ty :: Type } -> Boolean
sameArgItems xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y -> if sameArgument x.ty y.ty then go (i + 1) else false
    _, _ -> true

sameTParamNames :: Array TypeParam -> Array TypeParam -> Boolean
sameTParamNames xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y -> if x.name == y.name then go (i + 1) else false
    _, _ -> true

sameParams :: Array Param -> Array Param -> Boolean
sameParams xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y ->
      if x.rest == y.rest && x.name == y.name && x.optional == y.optional && sameType x.ty y.ty
        then go (i + 1) else false
    _, _ -> true

sameTemplateParts :: Array { headAt :: Int, ty :: Type, tail :: String } -> Array { headAt :: Int, ty :: Type, tail :: String } -> Boolean
sameTemplateParts xs ys = A.length xs == A.length ys && go 0
  where
  go i = case A.index xs i, A.index ys i of
    Just x, Just y -> if x.tail == y.tail && sameType x.ty y.ty then go (i + 1) else false
    _, _ -> true

sameRenderedFields :: Array Field -> Array Field -> Boolean
sameRenderedFields xs ys =
  let n = A.length xs
  in n == A.length ys &&
     (if n > 2 then
        case A.index xs 0, A.index ys 0, A.index xs (n - 1), A.index ys (n - 1) of
          Just fx, Just fy, Just lx, Just ly ->
            sameRenderedField fx fy && sameRenderedField lx ly && go 1 (n - 1)
          _, _, _, _ -> go 0 n
      else if n > 1 then
        case A.index xs (n - 1), A.index ys (n - 1) of
          Just lx, Just ly -> sameRenderedField lx ly && go 0 (n - 1)
          _, _ -> go 0 n
      else go 0 n)
  where
  sameRenderedField f g = case f.kind, g.kind of
    AccessorKey a, AccessorKey b | a.getter && b.getter ->
      f.name == g.name && sameType f.ty g.ty && sameType a.write b.write
    AccessorKey a, _ | a.getter -> false
    _, AccessorKey b | b.getter -> false
    CallKey, CallKey -> sameType f.ty g.ty
    CallKey, MergedCallKey _ -> sameType f.ty g.ty
    MergedCallKey _, CallKey -> sameType f.ty g.ty
    MergedCallKey _, MergedCallKey _ -> sameType f.ty g.ty
    CallKey, _ -> false
    _, CallKey -> false
    MergedCallKey _, _ -> false
    _, MergedCallKey _ -> false
    ConstructorTypeKey a, ConstructorTypeKey b -> a == b && sameType f.ty g.ty
    ConstructorTypeKey _, _ -> false
    _, ConstructorTypeKey _ -> false
    ConstructKey, ConstructKey -> sameType f.ty g.ty
    ConstructKey, _ -> false
    _, ConstructKey -> false
    IndexKey ro1 k1, IndexKey ro2 k2 ->
      ro1 == ro2 && f.name == g.name && sameType k1 k2 && sameType f.ty g.ty
    IndexKey _ _, _ -> false
    _, IndexKey _ _ -> false
    _, _ -> f.optional == g.optional && isReadonly f == isReadonly g && f.name == g.name && (sameTypeRef f.ty g.ty || sameType f.ty g.ty)
  go i lim
    | i >= lim = true
    | otherwise = case A.index xs i, A.index ys i of
        Just x, Just y -> if sameRenderedField x y then go (i + 1) lim else false
        _, _ -> true

-- Sibling comparisons under the same definitions may reuse a decision
-- for identical arguments. Only compare forms whose identity we can
-- check directly. A printed type can hide distinct symbols or scopes.
sameArgument :: Type -> Type -> Boolean
sameArgument a b | sameTypeRef a b = true
sameArgument a b = case a, b of
  TNamed i x xs, TNamed j y ys ->
    x == y && (i == j || i >= 0 && j >= 0) && sameArgItems xs ys
  TIntersection xs, TIntersection ys -> sameArguments xs ys
  TUnion xs, TUnion ys -> sameArguments xs ys
  TTuple p xs, TTuple q ys -> p.readonly == q.readonly && sameArguments xs ys
  TSlot _ n1 o1 r1 t1, TSlot _ n2 o2 r2 t2 -> n1 == n2 && o1 == o2 && r1 == r2 && sameArgument t1 t2
  TConditional b1 p1 t1 y1 n1, TConditional b2 p2 t2 y2 n2 ->
    b1 == b2 && sameArgument p1 p2 && sameArgument t1 t2 && sameArgument y1 y2 && sameArgument n1 n2
  TObject [], TObject [] -> true
  TLiteral x p, TLiteral y q -> x == y && primitiveMatch p q
  TUnique i x, TUnique j y -> i == j && x == y
  TArray p, TArray q -> sameArgument p q
  TReadonlyArray p, TReadonlyArray q -> sameArgument p q
  TKeyOf p, TKeyOf q -> sameArgument p q
  TIndexed _ a1 b1, TIndexed _ c1 d1 -> sameArgument a1 c1 && sameArgument b1 d1
  TUndefined, TUndefined -> true
  TNull, TNull -> true
  TVoid, TVoid -> true
  TUnknown, TUnknown -> true
  TNever, TNever -> true
  TAny, TAny -> true
  _, _ -> primitiveMatch a b

hasObjectTag :: Type -> Boolean
hasObjectTag (TObject fs) = A.any isClassKey fs || isJust (enumName fs)
hasObjectTag _ = false

isPlainDataField :: Field -> Boolean
isPlainDataField f = case f.kind of
  NamedKey -> true
  ReadonlyKey -> true
  _ -> false

isUnitLiteral :: Type -> Boolean
isUnitLiteral = case _ of
  TLiteral _ TString -> true
  TLiteral _ TBoolean -> true
  TLiteral _ TNumber -> true
  TEnumMember _ _ { literal: Just _ } TString -> true
  TEnumMember _ _ { literal: Just _ } TNumber -> true
  _ -> false

disjointUnitLiteral :: Type -> Type -> Boolean
disjointUnitLiteral a b = case a, b of
  TLiteral x TString, TLiteral y TString -> not (sameCooked x y)
  TLiteral x TBoolean, TLiteral y TBoolean -> x /= y
  TLiteral x TNumber, TLiteral y TNumber ->
    x /= y && case parseNumber x, parseNumber y of
      Just nx, Just ny -> nx /= ny
      _, _ -> false
  TLiteral _ TString, TLiteral _ TBoolean -> true
  TLiteral _ TString, TLiteral _ TNumber -> true
  TLiteral _ TString, TLiteral _ TBigInt -> true
  TLiteral _ TBoolean, TLiteral _ TString -> true
  TLiteral _ TBoolean, TLiteral _ TNumber -> true
  TLiteral _ TBoolean, TLiteral _ TBigInt -> true
  TLiteral _ TNumber, TLiteral _ TString -> true
  TLiteral _ TNumber, TLiteral _ TBoolean -> true
  TLiteral _ TNumber, TLiteral _ TBigInt -> true
  TLiteral _ TBigInt, TLiteral _ TString -> true
  TLiteral _ TBigInt, TLiteral _ TBoolean -> true
  TLiteral _ TBigInt, TLiteral _ TNumber -> true
  TEnumMember _ _ { literal: Just x } TString, TLiteral y TString -> not (sameCooked x y)
  TLiteral x TString, TEnumMember _ _ { literal: Just y } TString -> not (sameCooked x y)
  TEnumMember _ _ { literal: Just x } TString, TEnumMember _ _ { literal: Just y } TString -> not (sameCooked x y)
  TEnumMember _ _ { literal: Just x } TNumber, TEnumMember _ _ { literal: Just y } TNumber ->
    x /= y && case parseNumber x, parseNumber y of
      Just nx, Just ny -> nx /= ny
      _, _ -> false
  TLiteral x TNumber, TEnumMember _ _ { literal: Just y } TNumber ->
    x /= y && case parseNumber x, parseNumber y of
      Just nx, Just ny -> nx /= ny
      _, _ -> false
  TEnumMember _ _ { literal: Just x } TNumber, TLiteral y TNumber ->
    x /= y && case parseNumber x, parseNumber y of
      Just nx, Just ny -> nx /= ny
      _, _ -> false
  TEnumMember _ _ { literal: Just _ } TString, TEnumMember _ _ _ TNumber -> true
  TEnumMember _ _ _ TNumber, TEnumMember _ _ { literal: Just _ } TString -> true
  TEnumMember _ _ _ TNumber, TLiteral _ TString -> true
  TLiteral _ TString, TEnumMember _ _ _ TNumber -> true
  TEnumMember _ _ { literal: Just _ } TString, TLiteral _ TNumber -> true
  TLiteral _ TNumber, TEnumMember _ _ { literal: Just _ } TString -> true
  TEnumMember _ _ _ _, TLiteral _ TBoolean -> true
  TLiteral _ TBoolean, TEnumMember _ _ _ _ -> true
  _, _ -> false

uniquePlainField :: Type -> Array Field -> String -> Maybe Field
uniquePlainField obj fs nm
  | A.length fs >= 16 = case Names.lookupGroup nm (fieldIndexOf obj) of
      Names.GroupOne f | isPlainDataField f -> Just f
      _ -> Nothing
  | otherwise = scan 0 Nothing
  where
  n = A.length fs
  scan i found
    | i >= n = found
    | otherwise = case A.index fs i of
        Just f | isNamed f && f.name == nm -> case found of
          Nothing -> if isPlainDataField f then scan (i + 1) (Just f) else Nothing
          Just _ -> Nothing
        _ -> scan (i + 1) found

extractUnitDiscriminants :: Type -> Array Field -> Array Field
extractUnitDiscriminants obj fs = go 0 []
  where
  n = A.length fs
  go i acc
    | i >= n || A.length acc >= 3 = acc
    | otherwise = case A.index fs i of
        Just f | isPlainDataField f && isUnitLiteral f.ty -> case uniquePlainField obj fs f.name of
          Just _ -> go (i + 1) (A.snoc acc f)
          Nothing -> go (i + 1) acc
        _ -> go (i + 1) acc

objectsDisjointByDiscs :: Boolean -> Array Field -> Type -> Array Field -> Boolean
objectsDisjointByDiscs discsAreSrc discs otherObj otherFs = go 0
  where
  n = A.length discs
  disjointField df ofld =
    if discsAreSrc then case ofld.ty of
      TUnion parts | not (A.null parts) -> A.all (\p -> isUnitLiteral p && disjointUnitLiteral df.ty p) parts
      other -> disjointUnitLiteral df.ty other
    else case ofld.ty of
      TUnion parts | not (A.null parts) -> A.any (\p -> isUnitLiteral p && disjointUnitLiteral p df.ty) parts
      other -> disjointUnitLiteral other df.ty
  go i
    | i >= n = false
    | otherwise = case A.index discs i of
        Just df -> case uniquePlainField otherObj otherFs df.name of
          Just ofld | disjointField df ofld -> true
          _ -> go (i + 1)
        Nothing -> false

sameType :: Type -> Type -> Boolean
sameType a b | sameTypeRef a b = true
sameType a b = case a of
  TUndefined -> case b of
    TUndefined -> true
    _ -> false
  TUnion xs -> case b of
    TUndefined -> false
    TUnion ys -> sameTypes xs ys
    TIntersection _ -> false
    _ -> case xs of
      [x] -> sameType x b
      _ -> case b of
        TTemplate _ _ -> render a == render b
        _ -> false
  TIntersection xs -> case b of
    TUndefined -> false
    TIntersection ys -> sameTypes xs ys
    TUnion _ -> false
    _ -> case xs of
      [x] -> sameType x b
      _ -> case b of
        TTemplate _ _ -> render a == render b
        _ -> false
  TNamed _ na xs -> case b of
    TNamed _ nb ys -> na == nb && case xs, ys of
      [], [] -> true
      [x], [y] -> sameType x.ty y.ty
      _, _ -> sameTypeArgs xs ys
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TString -> case b of
    TString -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TNumber -> case b of
    TNumber -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TBoolean -> case b of
    TBoolean -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TNull -> case b of
    TNull -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TVoid -> case b of
    TVoid -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TUnknown -> case b of
    TUnknown -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TNever -> case b of
    TNever -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TAny -> sameAnyLike b
  TInfer -> sameAnyLike b
  TTupleOverflow -> sameAnyLike b
  TObject xs -> case b of
    TObject ys ->
      if A.null xs && A.null ys then true
      else sameObjectPair a xs b ys
    TNonNullUnknown -> A.null xs
    TQuery _ r [] -> objectMatchesQuery xs r
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TFunction n1 p1 r1 -> case b of
    TFunction n2 p2 r2 -> sameTParamNames n1 n2 && sameParams p1 p2 && sameType r1 r2
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TLiteral la k1 -> case b of
    TLiteral lb k2 -> case k1, k2 of
      TString, TString -> sameCooked la lb
      TNumber, TNumber -> la == lb || case parseNumber la, parseNumber lb of
        Just x, Just y -> x == y
        _, _ -> false
      _, _ -> la == lb
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TArray ia -> case b of
    TArray ib -> sameType ia ib
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TReadonlyArray ia -> case b of
    TReadonlyArray ib -> sameType ia ib
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TTuple ta xs -> case b of
    TTuple tb ys -> ta.readonly == tb.readonly && sameTypes xs ys
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TEnumMember a1 k1 _ _ -> case b of
    TEnumMember a2 k2 _ _ -> a1 == a2 && k1 == k2
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TSymbol -> case b of
    TSymbol -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TBigInt -> case b of
    TBigInt -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TNonPrimitive -> case b of
    TNonPrimitive -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TNonNullUnknown -> case b of
    TNonNullUnknown -> true
    TObject [] -> true
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TUnique i u -> case b of
    TUnique j v -> i == j && u == v
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TSlot _ la opt rest x -> case b of
    TSlot _ lb opt' rest' y -> la == lb && opt == opt' && rest == rest' && sameType x y
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TIndexed _ o1 k1 -> case b of
    TIndexed _ o2 k2 -> sameType o1 o2 && sameType k1 k2
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TKeyOf ia -> case b of
    TKeyOf ib -> sameType ia ib
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TQuery _ r ps -> case b of
    TQuery _ q qs -> r == q && ps == qs
    TObject fs | A.null ps -> objectMatchesQuery fs r
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TInstantiation t1 xs -> case b of
    TInstantiation t2 ys -> sameType t1 t2 && sameTypeArgs xs ys
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TInference _ n1 b1 -> case b of
    TInference _ n2 b2 -> n1 == n2 && inferred b1 == inferred b2 && (inferred b1 || sameType b1 b2)
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TPredicate _ a1 _ x1 t1 -> case b of
    TPredicate _ a2 _ x2 t2 -> a1 == a2 && x1 == x2 && inferred t1 == inferred t2 && (inferred t1 || sameType t1 t2)
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TConditional _ a1 b1 c1 d1 -> case b of
    TConditional _ a2 b2 c2 d2 -> sameType a1 a2 && sameType b1 b2 && sameType c1 c2 && sameType d1 d2
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TMapped m1 -> case b of
    TMapped m2 ->
      m1.readonly == m2.readonly && m1.name == m2.name && m1.optional == m2.optional &&
      sameType m1.keys m2.keys && inferred m1.rename == inferred m2.rename &&
      (inferred m1.rename || sameType m1.rename m2.rename) && sameType m1.value m2.value
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    TTemplate _ _ -> render a == render b
    _ -> false
  TTemplate h1 p1 -> case b of
    TUndefined -> false
    TTemplate h2 p2 -> h1 == h2 && sameTemplateParts p1 p2
    TUnion [y] -> sameType a y
    TIntersection [y] -> sameType a y
    _ -> render a == render b
  where
  sameAnyLike = case _ of
    TAny -> true
    TInfer -> true
    TTupleOverflow -> true
    TUnion [y] -> sameType TAny y
    TIntersection [y] -> sameType TAny y
    TTemplate _ _ -> render TAny == render b
    _ -> false
  objectMatchesQuery fs r = case A.find isClassKey fs of
    Just { ty: TFunction _ _ (TNamed _ nm _) } -> nm == r
    _ -> enumName fs == Just r
  sameObjectPair o1 xs o2 ys =
    let hasTag fs = A.any isClassKey fs || isJust (enumName fs)
        o1Tag = if A.length xs <= 4 then hasTag xs else reuseTypeFlag 9 o1 hasObjectTag
        o2Tag = if A.length ys <= 4 then hasTag ys else reuseTypeFlag 9 o2 hasObjectTag
        typeofName fs = case A.find isClassKey fs of
          Just { ty: TFunction _ _ (TNamed _ nm _) } -> Just nm
          _ -> enumName fs
    in if not o1Tag && not o2Tag then
         sameRenderedFields xs ys
       else if o1Tag /= o2Tag then false
       else case typeofName xs, typeofName ys of
         Just n1, Just n2 -> n1 == n2
         Just _, Nothing -> false
         Nothing, Just _ -> false
         Nothing, Nothing -> sameRenderedFields xs ys

sameField :: Field -> Field -> Boolean
sameField a b
  | a.name /= b.name = case a.kind of
      NamedKey -> false
      ReadonlyKey -> false
      MethodKey -> false
      ClassProperty _ _ _ -> false
      ComputedKey _ (TEnumMember _ _ { literal: Just _ } _) -> false
      ComputedKey _ x -> case b.kind of
        ComputedKey _ y -> sameType x y
        AccessorKey b1 -> sameType x b1.key
        _ -> false
      AccessorKey a1 -> case b.kind of
        ComputedKey _ y -> sameType a1.key y
        AccessorKey b1 | not (inferred a1.key) -> sameType a1.key b1.key
        _ -> false
      IndexKey _ x -> case b.kind of
        IndexKey _ y -> sameType x y
        _ -> false
      CallKey -> case b.kind of
        CallKey -> true
        MergedCallKey _ -> true
        _ -> false
      MergedCallKey _ -> case b.kind of
        CallKey -> true
        MergedCallKey _ -> true
        _ -> false
      _ -> not (privateField b) && isConstruct a && isConstruct b
  | otherwise = case a.kind, b.kind of
      -- Inherited methods and properties are usually rejected by spelling.
      -- Leave keys whose identity depends on a type or owner to the cases below.
      ClassProperty o1 a1 _, ClassProperty o2 a2 _ ->
        if a1 == "private-id" || a2 == "private-id" then a1 == "private-id" && a2 == "private-id" && o1 == o2 else true
      MethodKey, MethodKey -> true
      MethodKey, NamedKey -> true
      MethodKey, ReadonlyKey -> true
      NamedKey, NamedKey -> true
      NamedKey, MethodKey -> true
      NamedKey, ReadonlyKey -> true
      ReadonlyKey, ReadonlyKey -> true
      ReadonlyKey, NamedKey -> true
      ReadonlyKey, MethodKey -> true
      MethodKey, _ -> isNamed b && not (privateField b)
      NamedKey, _ -> isNamed b && not (privateField b)
      ReadonlyKey, _ -> isNamed b && not (privateField b)
      ComputedKey _ (TEnumMember _ _ { literal: Just _ } _), _ -> isNamed b && not (privateField b)
      ComputedKey _ x, ComputedKey _ y -> sameType x y
      AccessorKey a1, ComputedKey _ y -> sameType a1.key y
      ComputedKey _ x, AccessorKey b1 -> sameType x b1.key
      AccessorKey a1, AccessorKey b1 | not (inferred a1.key) -> sameType a1.key b1.key
      _, _ | privateField a || privateField b -> false
      IndexKey _ x, IndexKey _ y -> sameType x y
      CallKey, CallKey -> true
      CallKey, MergedCallKey _ -> true
      MergedCallKey _, CallKey -> true
      MergedCallKey _, MergedCallKey _ -> true
      _, _ | isConstruct a -> isConstruct b
      _, _ -> isNamed a && isNamed b

-- Repeated lookups on a large object share a table of overloads.
-- A contextual read selects the first visible declaration. Structural
-- comparisons can try the remaining overloads in declaration order.
type FieldIndex = Names.Grouped Field

isPlainPublicKind :: FieldKind -> Boolean
isPlainPublicKind = case _ of
  NamedKey -> true
  ReadonlyKey -> true
  MethodKey -> true
  ClassProperty _ "public" _ -> true
  CallKey -> true
  MergedCallKey _ -> true
  AccessorKey _ -> true
  ComputedKey _ _ -> true
  ComputedMethod _ -> true
  IndexKey _ _ -> true
  _ -> false

hasOverloadedObj :: Type -> Boolean
hasOverloadedObj (TObject fs) = hasOverloadedFields fs
hasOverloadedObj _ = false

hasOverloadedFields :: Array Field -> Boolean
hasOverloadedFields fs =
  if A.length fs <= 12 then scanSmall 0 0 0
  else ST.run do
    ks <- STA.new
    let go i calls ctors = case A.index fs i of
          Nothing -> do
            arr <- STA.unsafeFreeze ks
            pure (Names.hasDuplicate arr)
          Just f
            | isCall f -> if calls >= 1 then pure true else go (i + 1) (calls + 1) ctors
            | isConstruct f -> if ctors >= 1 then pure true else go (i + 1) calls (ctors + 1)
            | isNamed f -> do
                _ <- STA.push f.name ks
                go (i + 1) calls ctors
            | otherwise -> go (i + 1) calls ctors
    go 0 0 0
  where
  scanSmall i calls ctors = case A.index fs i of
    Nothing -> false
    Just f
      | isCall f -> if calls >= 1 then true else scanSmall (i + 1) (calls + 1) ctors
      | isConstruct f -> if ctors >= 1 then true else scanSmall (i + 1) calls (ctors + 1)
      | isNamed f -> if hasPrev f.name (i - 1) then true else scanSmall (i + 1) calls ctors
      | otherwise -> scanSmall (i + 1) calls ctors
  hasPrev nm j
    | j < 0 = false
    | otherwise = case A.index fs j of
        Just g | isNamed g && g.name == nm -> true
        _ -> hasPrev nm (j - 1)

indexByName :: Array Field -> FieldIndex
indexByName fields =
  let n = A.length fields
  in if n == 0 then Names.emptyGrouped
     else
       let allKept = scanAllKept 0
       in if allKept then
            let keys = ST.run do
                  ks <- STA.new
                  ST.for 0 n \i -> case A.index fields i of
                    Just f -> void (STA.push f.name ks)
                    Nothing -> pure unit
                  STA.unsafeFreeze ks
            in Names.groupPairs keys fields
          else
            let Tuple keys vals = ST.run do
                  ks <- STA.new
                  vs <- STA.new
                  ST.for 0 n \i -> case A.index fields i of
                    Just f | isNamed f && not (privateField f) -> do
                      _ <- STA.push f.name ks
                      void (STA.push f vs)
                    _ -> pure unit
                  kArr <- STA.unsafeFreeze ks
                  vArr <- STA.unsafeFreeze vs
                  pure (Tuple kArr vArr)
            in Names.groupPairs keys vals
  where
  n0 = A.length fields
  scanAllKept i
    | i >= n0 = true
    | otherwise = case A.index fields i of
        Just f | isNamed f && not (privateField f) -> scanAllKept (i + 1)
        _ -> false

type FieldIndexPack =
  { byName :: FieldIndex
  , specials :: Array Field
  , hasPrivate :: Boolean
  , allKeepDisc :: Boolean
  , discFields :: Array Field
  , discObj :: Type
  }

isMemberSpecialField :: Field -> Boolean
isMemberSpecialField f = isCall f || isConstruct f || case f.kind of
  IndexKey _ _ -> true
  _ -> false

isDiscCandidateField :: Field -> Boolean
isDiscCandidateField f = case f.ty of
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

isBaseKeepDiscField :: Field -> Boolean
isBaseKeepDiscField f = isMemberSpecialField f || isDiscCandidateField f

nonEmptyMemberSentinel :: Type
nonEmptyMemberSentinel =
  TObject [{ at: -1, name: "@nonempty", ty: TUnknown, optional: true, numeric: false, kind: NamedKey }]

emptyFieldIndexPack :: FieldIndexPack
emptyFieldIndexPack =
  { byName: Names.emptyGrouped
  , specials: []
  , hasPrivate: false
  , allKeepDisc: true
  , discFields: []
  , discObj: nonEmptyMemberSentinel
  }

buildFieldIndexPack :: Type -> FieldIndexPack
buildFieldIndexPack obj@(TObject fields) =
  let n = A.length fields
  in if n == 0 then emptyFieldIndexPack { discObj = obj }
     else
       let built = ST.run do
             sp <- STA.new
             df <- STA.new
             ST.for 0 n \i -> case A.index fields i of
               Nothing -> pure unit
               Just f -> do
                 let special = case f.kind of
                       NamedKey -> false
                       ReadonlyKey -> false
                       MethodKey -> false
                       ClassProperty _ _ _ -> false
                       AccessorKey _ -> false
                       ComputedKey _ _ -> false
                       ComputedMethod _ -> false
                       _ -> true
                 when special (void (STA.push f sp))
                 let keepDisc = special || case f.ty of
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
                 when keepDisc (void (STA.push f df))
             spArr <- STA.unsafeFreeze sp
             dfArr <- STA.unsafeFreeze df
             pure { spArr, dfArr }
           ad = A.length built.dfArr == n
           hp = A.any privateField fields
           discObj =
             if ad then obj
             else if A.null built.dfArr then nonEmptyMemberSentinel
             else TObject built.dfArr
       in { byName: fieldIndexOf obj
          , specials: built.spArr
          , hasPrivate: hp
          , allKeepDisc: ad
          , discFields: built.dfArr
          , discObj
          }
buildFieldIndexPack _ = emptyFieldIndexPack

fieldIndexPack :: Type -> FieldIndexPack
fieldIndexPack obj = reuseTypeValueAt 1 obj buildFieldIndexPack

fieldIndexOf :: Type -> FieldIndex
fieldIndexOf obj = reuseTypeValueAt 0 obj buildFieldIndex

buildFieldIndex :: Type -> FieldIndex
buildFieldIndex (TObject fields) = indexByName fields
buildFieldIndex _ = Names.emptyGrouped

findFieldIndexed :: Maybe FieldIndex -> Array Field -> Field -> Maybe Field
findFieldIndexed mbIdx fields p = case mbIdx of
  Just table | isPlainNamed p.kind -> Names.lookupFirst p.name table
  _ -> A.find (sameField p) fields
  where
  isPlainNamed = case _ of
    MethodKey -> true
    NamedKey -> true
    ReadonlyKey -> true
    ClassProperty _ access _ | access /= "private-id" -> true
    _ -> false

manyLookups :: Array Field -> Int -> Boolean
manyLookups fields probes = A.length fields >= 14 && probes * A.length fields >= 128

-- Single-pass ST-backed field merger preserving declaration order while
-- mutating duplicate entries in place without intermediate lists or
-- repeated map lookups.
mergeFieldsWith :: (Field -> Field -> Field) -> Array Field -> Array Field
mergeFieldsWith combine relevant =
  let n = A.length relevant
  in if n <= 1 then relevant
     else if n <= 8 then
       ST.run do
         out <- STA.new
         let findPrev f checkTy outLen j
               | j >= outLen = pure Nothing
               | otherwise = do
                   mbOld <- STA.peek j out
                   case mbOld of
                     Just old | sameField f old && (not checkTy || sameType old.ty f.ty) ->
                       pure (Just { idx: j, old })
                     _ -> findPrev f checkTy outLen (j + 1)
             loopSmall i outLen
               | i >= n = pure unit
               | otherwise = case A.index relevant i of
                   Nothing -> pure unit
                   Just f -> do
                     hit <- findPrev f (isCall f || isConstruct f) outLen 0
                     case hit of
                       Nothing -> do
                         nextLen <- STA.push f out
                         loopSmall (i + 1) nextLen
                       Just { idx, old } -> do
                         _ <- STA.poke idx (combine old f) out
                         loopSmall (i + 1) outLen
         loopSmall 0 0
         STA.unsafeFreeze out
     else
       let hasStringComputedKey = A.any (\f -> case f.kind of
             ComputedKey _ (TLiteral _ _) -> true
             ComputedKey _ (TEnumMember _ _ { literal: Just _ } _) -> true
             _ -> false) relevant
           plainNamed f = not hasStringComputedKey && case f.kind of
             NamedKey -> true
             ReadonlyKey -> true
             MethodKey -> true
             ClassProperty _ access _ -> access /= "private-id"
             AccessorKey a -> inferred a.key
             _ -> false
           allPlain = not hasStringComputedKey && A.all plainNamed relevant
       in if allPlain then
            let keys = ST.run do
                  ks <- STA.new
                  ST.for 0 n \i -> case A.index relevant i of
                    Just f -> void (STA.push f.name ks)
                    Nothing -> pure unit
                  STA.unsafeFreeze ks
            in Names.mergeByKey combine keys relevant
          else ST.run do
            out <- STA.new
            specIdx <- STA.new
            let findSpec f checkTy sLen j
                  | j >= sLen = pure Nothing
                  | otherwise = do
                      mbIdx <- STA.peek j specIdx
                      case mbIdx of
                        Nothing -> findSpec f checkTy sLen (j + 1)
                        Just idx -> do
                          mbOld <- STA.peek idx out
                          case mbOld of
                            Just old | sameField f old && (not checkTy || sameType old.ty f.ty) ->
                              pure (Just { idx, old })
                            _ -> findSpec f checkTy sLen (j + 1)
                loop i table specLen
                  | i >= n = pure unit
                  | otherwise = case A.index relevant i of
                      Nothing -> pure unit
                      Just f
                        | plainNamed f -> case Map.lookup f.name table of
                            Nothing -> do
                              len <- STA.push f out
                              loop (i + 1) (Map.insert f.name (len - 1) table) specLen
                            Just idx -> do
                              mbOld <- STA.peek idx out
                              case mbOld of
                                Just old -> void (STA.poke idx (combine old f) out)
                                Nothing -> pure unit
                              loop (i + 1) table specLen
                        | isCall f || isConstruct f -> do
                            dup <- findSpec f true specLen 0
                            case dup of
                              Just _ -> loop (i + 1) table specLen
                              Nothing -> do
                                len <- STA.push f out
                                sLen' <- STA.push (len - 1) specIdx
                                loop (i + 1) table sLen'
                        | otherwise -> do
                            found <- findSpec f false specLen 0
                            case found of
                              Just { idx, old } -> do
                                _ <- STA.poke idx (combine old f) out
                                loop (i + 1) table specLen
                              Nothing -> do
                                len <- STA.push f out
                                sLen' <- STA.push (len - 1) specIdx
                                loop (i + 1) table sLen'
            loop 0 Map.empty 0
            STA.unsafeFreeze out

-- Ordinary properties shadow one another by spelling. Private identifiers,
-- symbols and signatures can also depend on a type or owner, so retain
-- their full identity. Small merges do not need a separate name index.
type FieldSet = { fields :: Array Field, names :: Maybe (Set.Set String), special :: Array Field }

fieldSet :: Array Field -> Int -> FieldSet
fieldSet fields probes =
  let byNameKind f = isNamed f && not (privateField f)
      entry f | byNameKind f = Just f.name
      entry _ = Nothing
      indexed = manyLookups fields probes
      names = if indexed then Just (Set.fromFoldable (A.mapMaybe entry fields))
              else Nothing
      special = if indexed then A.filter (not <<< byNameKind) fields else fields
  in { fields, names, special }

hasField :: FieldSet -> Field -> Boolean
hasField set f = case set.names of
  Just names | isNamed f && not (privateField f) -> Set.member f.name names
  Just _ -> A.any (sameField f) set.special
  Nothing -> A.any (sameField f) set.fields

mapField :: (Type -> Type) -> Field -> Field
mapField f field =
  let kind = case field.kind of
        ComputedKey ro key -> ComputedKey ro (f key)
        AccessorKey a -> AccessorKey (a { write = f a.write, key = if inferred a.key then TInfer else f a.key })
        ClassProperty owner access info | not (inferred info.write) ->
          ClassProperty owner access (info { write = f info.write })
        ComputedMethod key -> ComputedMethod (f key)
        IndexKey ro key -> IndexKey ro (f key)
        other -> other
  in field { kind = kind, ty = f field.ty }

-- An explicit property wins over an index signature. Number-like property
-- names use the numeric signature first, falling back to a string signature.
numericName :: String -> Boolean
numericName name = case parseNumber name of
  Just n -> decimal n == name
  Nothing -> name == "Infinity" || name == "-Infinity" || name == "NaN"

-- Reduce the string domain before distributing a conditional or
-- comparing repeated declarations. Preserve the original evidence for
-- infer binders even when membership was tested on an expanded type.
stringAlternatives :: forall a. (a -> Type) -> Array a -> Array a
stringAlternatives value parts =
  let broad part = case value part of
        TString -> true
        _ -> false
      patterns = A.filter Template.closedPattern (map value parts)
      anyString = A.any broad parts
      keep part = case value part of
        literal@(TLiteral _ TString) -> not (anyString || A.any (flip indexAccepts literal) patterns)
        ty -> not (anyString && Template.isPattern ty)
  in if anyString || not (A.null patterns) then A.filter keep parts else parts

indexAccepts :: Type -> Type -> Boolean
indexAccepts signature key = case signature, key of
  TUnion ts, _ -> A.any (\t -> indexAccepts t key) ts
  TString, TString -> true
  TString, TTemplate _ _ -> true
  TString, TNamed (-3) _ _ -> true
  TString, TNumber -> true
  TNumber, TNumber -> true
  TNumber, TTemplate "`${" [{ ty: TNumber, tail: "}`" }] -> true
  TSymbol, TSymbol -> true
  TSymbol, TUnique _ _ -> true
  TUnique x owner, TUnique y other -> x == y && owner == other
  TEnumMember a1 k1 _ _, TEnumMember a2 k2 _ _ -> a1 == a2 && k1 == k2
  TEnumMember _ _ { literal: Just raw1 } base1, TLiteral raw2 base2 -> sameCooked raw1 raw2 && sameType base1 base2
  _, TEnumMember _ _ { literal: Just raw } base -> indexAccepts signature (TLiteral raw base)
  _, TEnumMember _ _ { literal: Nothing } base -> indexAccepts signature base
  TNamed (-3) name [t], TLiteral raw TString -> Template.mappedLiteral name t.ty (unquote raw)
  TTemplate h ps, TLiteral raw TString -> Template.matches h ps (unquote raw)
  TTemplate h ps, TTemplate k qs -> Template.included sameType k qs h ps
  TKeyOf owner, TKeyOf source -> sameType owner source
  TIndexed _ b1 k1, TIndexed _ b2 k2 -> sameType b1 b2 && sameType k1 k2
  TNamed _ n1 a1, TNamed _ n2 a2 -> n1 == n2 && A.length a1 == A.length a2 && A.all identity (A.zipWith (\x y -> sameArgument x.ty y.ty) a1 a2)
  TNumber, TLiteral value TString -> numericName (unquote value)
  _, TLiteral _ primitive -> indexAccepts signature primitive
  _, _ -> false

-- A string index also supplies numeric values when the source has
-- no more specific numeric index. This fallback relates two dictionaries,
-- without allowing an arbitrary string to index a numeric dictionary.
sourceIndexMatches :: (Type -> Type) -> Type -> Array Field -> Type -> Boolean
sourceIndexMatches expand key fields =
  let numeric f = case f.kind of
        IndexKey _ k | TNumber <- expand k -> true
        _ -> false
      fallback = case key of
        TNumber -> not (A.any numeric fields)
        _ -> false
      matches TString | fallback = true
      matches domain = indexAccepts key domain
  in \source -> case expand source of
    TUnion parts -> A.any matches parts
    domain -> matches domain

anyIndexOrComputedKey :: Array Field -> Boolean
anyIndexOrComputedKey fs = go 0
  where
  n = A.length fs
  go i
    | i >= n = false
    | otherwise = case A.index fs i of
        Nothing -> false
        Just f -> case f.kind of
          IndexKey _ _ -> true
          ComputedKey _ _ -> true
          AccessorKey a | not (inferred a.key) -> true
          _ -> go (i + 1)

hasIndexOrComputedKeyObj :: Type -> Boolean
hasIndexOrComputedKeyObj = case _ of
  TObject fs -> anyIndexOrComputedKey fs
  _ -> false

hasIndexOrComputedKey :: Type -> Array Field -> Boolean
hasIndexOrComputedKey obj fs
  | A.length fs >= 8 = reuseTypeFlag 17 obj hasIndexOrComputedKeyObj
  | otherwise = anyIndexOrComputedKey fs

indexFieldObj :: (Type -> Type) -> Type -> Type -> Array Field -> Maybe Field
indexFieldObj expand key obj fs
  | not (hasIndexOrComputedKey obj fs) = Nothing
  | otherwise = indexField expand key fs

indexField :: (Type -> Type) -> Type -> Array Field -> Maybe Field
-- An any-valued key can reach each index signature, but not an
-- arbitrary named or computed property. Prefer specific domains to
-- the string fallback, intersecting simultaneous constraints.
indexField expand TAny fs =
  let signature f = case f.kind of
        IndexKey _ _ -> true
        _ -> false
      specific f = case f.kind of
        IndexKey _ key -> case expand key of
          TString -> false
          _ -> true
        _ -> false
  in case A.filter specific fs of
    [] -> A.find signature fs
    [f] -> Just f
    many | Just f <- A.head many ->
      let types = A.nubByEq sameType (map _.ty many)
          ty = case types of
            [one] -> one
            _ -> intersectTypes types
      in Just (f { kind = IndexKey (A.all isReadonly many) TUnknown, ty = ty })
    _ -> Nothing
indexField expand key fs = go 0 Nothing
  where
  n = A.length fs
  go i fallback
    | i >= n = fallback
    | otherwise = case A.index fs i of
        Nothing -> fallback
        Just f -> case f.kind of
          ComputedKey _ q ->
            if indexAccepts (expand q) key then Just f else go (i + 1) fallback
          AccessorKey a | not (inferred a.key) ->
            if indexAccepts (expand a.key) key then Just f else go (i + 1) fallback
          IndexKey _ base ->
            let eb = expand base
            in case eb of
                 TNumber | indexAccepts TNumber key -> Just f
                 _ ->
                   let fb' = case fallback of
                         Just _ -> fallback
                         Nothing -> if indexAccepts eb key then Just f else Nothing
                   in go (i + 1) fb'
          _ -> go (i + 1) fallback

-- Read a shared property under both constraints. In particular,
-- an optional object intersected with a required undefined has only
-- its undefined branch left. Leave generic and oversized products
-- symbolic so lookup can defer them without alias expansion.
intersectTypes :: Array Type -> Type
intersectTypes [a] = a
intersectTypes [a, b] = meet 0 a b
  where
  domain = case _ of
    TString -> 1
    TNumber -> 2
    TBoolean -> 3
    TSymbol -> 4
    TBigInt -> 5
    TNonPrimitive -> 6
    _ -> 0
  definite = case _ of
    TObject _ -> true
    TTuple _ _ -> true
    TArray _ -> true
    TReadonlyArray _ -> true
    TFunction _ _ _ -> true
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TNonNullUnknown -> true
    TUnique _ _ -> true
    t -> domain t /= 0
  -- (T | undefined) & undefined is already known even when the
  -- other union arm is a recursive name or an unbound parameter.
  includes ts t = not (isAny t) && A.any (\p -> sameTypeRef p t || sameType p t) ts
  flatInter = case _ of
    TIntersection xs -> A.concatMap flatInter xs
    t -> [t]
  mkInter x y =
    let raw = flatInter x <> flatInter y
        deduped = A.foldl (\acc t ->
          if A.any (\p -> sameTypeRef p t || sameType p t) acc then acc else A.snoc acc t) [] raw
    in case deduped of
      [one] -> one
      many -> TIntersection many
  hasLiteral d t
    | d >= 4 = false
    | otherwise = case t of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnion us -> A.any (hasLiteral (d + 1)) us
        _ -> false
  hasUnionPart = case _ of
    TIntersection ps -> A.any (case _ of
      TUnion _ -> true
      _ -> false) ps
    _ -> false
  meet depth x y = case x, y of
    TNever, _ -> TNever
    _, TNever -> TNever
    TAny, _ | not (hasLiteral 0 y) -> TAny
    _, TAny | not (hasLiteral 0 x) -> TAny
    TUnknown, _ -> y
    _, TUnknown -> x
    _, _ | sameTypeRef x y || sameType x y -> x
    TIntersection xs, _ | includes xs y -> x
    _, TIntersection ys | includes ys x -> y
    TUnion xs, _ | includes xs y -> y
    _, TUnion ys | includes ys x -> x
    TUnion xs, TUnion ys | A.length xs * A.length ys > 64 -> mkInter x y
    TUnion _, _ | hasUnionPart y -> mkInter x y
    _, TUnion _ | hasUnionPart x -> mkInter x y
    TUnion xs, _ | depth < 2 && A.length xs <= 64 -> union (map (\part -> meet (depth + 1) part y) xs)
    _, TUnion ys | depth < 2 && A.length ys <= 64 -> union (map (meet (depth + 1) x) ys)
    TUndefined, TUndefined -> TUndefined
    TNull, TNull -> TNull
    TNull, TUndefined -> TNever
    TUndefined, TNull -> TNever
    TNull, _ | definite y -> TNever
    TUndefined, _ | definite y -> TNever
    _, TNull | definite x -> TNever
    _, TUndefined | definite x -> TNever
    TLiteral _ _, TLiteral _ _ -> if sameType x y then x else TNever
    TEnumMember _ _ _ _, TLiteral _ _ -> TNever
    TLiteral _ _, TEnumMember _ _ _ _ -> TNever
    TEnumMember o1 m1 _ _, TEnumMember o2 m2 _ _ -> if o1 == o2 && m1 == m2 then x else TNever
    TEnumMember owner _ _ _, TNamed _ n [] | n == owner || CU.takeRight (CU.length owner + 1) n == "#" <> owner -> x
    TNamed _ n [], TEnumMember owner _ _ _ | n == owner || CU.takeRight (CU.length owner + 1) n == "#" <> owner -> y
    _, _ ->
      let l = domain (widen x)
          r = domain (widen y)
      in if l == 0 || r == 0 then mkInter x y
         else if l /= r then TNever
         else case x, y of
           TLiteral _ _, _ -> x
           _, TLiteral _ _ -> y
           TEnumMember _ _ _ _, _ -> x
           _, TEnumMember _ _ _ _ -> y
           _, _ -> x
intersectTypes ts =
  let primDomain t = case widen t of
        TString -> 1
        TNumber -> 2
        TBoolean -> 3
        TBigInt -> 4
        TSymbol -> 5
        TUnique _ _ -> 5
        TNull -> 6
        TUndefined -> 7
        _ -> 0
      hasDisjointPrim =
        let ds = A.filter (_ /= 0) (map primDomain ts)
        in case A.head ds of
             Just d0 -> A.any (_ /= d0) ds
             Nothing -> false
      isNullish = case _ of
        TNull -> true
        TUndefined -> true
        TVoid -> true
        _ -> false
      hasDefiniteNonNull = A.any (\t -> case t of
        TObject _ -> true
        TFunction _ _ _ -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        TUnion arms | not (A.null arms) -> A.all (not <<< isNullish) arms
        _ -> primDomain t >= 1 && primDomain t <= 5) ts
      stripNullishArms t = case t of
        TUnion arms | A.any isNullish arms ->
          let kept = A.filter (not <<< isNullish) arms
          in if A.null kept then TNever else union kept
        _ -> t
      isFinitePart = case _ of
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnion arms | not (A.null arms) && A.length arms <= 32 -> A.all (\a -> case a of
          TLiteral _ _ -> true
          TEnumMember _ _ _ _ -> true
          TNull -> true
          TUndefined -> true
          _ -> false) arms
        _ -> false
      hasDisjointFinite =
        let finites = A.filter isFinitePart ts
        in A.length finites >= 2 && case A.uncons finites of
             Just { head, tail } -> sameType (foldl (\acc next -> intersectTypes [acc, next]) head tail) TNever
             Nothing -> false
  in if hasDisjointPrim || hasDisjointFinite then TNever
     else if hasDefiniteNonNull then
       let cleaned = map stripNullishArms ts
       in if A.any (sameType TNever) cleaned then TNever else TIntersection cleaned
     else TIntersection ts

-- Work with an expansion function that retains the active alias path. For
-- example type Self = { x: Self }["x"] must not restart alias expansion.
project :: (Type -> Type) -> Type -> Type -> Maybe Type
project expand = go 0
  where
  go depth owner key
    | depth > 64 = Nothing
    | otherwise =
        let access = go (depth + 1)
            allParts ts read =
              let members = A.mapMaybe read ts
              in if A.length members == A.length ts then Just (union members) else Nothing
            arrayElement t
              | indexAccepts TNumber key || isAny key = Just t
              | TUnique _ _ <- key, sameType key Iterators.key =
                  Just (Iterators.method (case owner of
                    TString -> "StringIterator"
                    _ -> "ArrayIterator") t)
              | otherwise = case key of
                  TLiteral value TString -> Library.memberWith expand owner (unquote value)
                  _ -> Nothing
            singleton (TLiteral _ TString) = true
            singleton (TLiteral _ TNumber) = true
            singleton (TUnique _ _) = true
            singleton _ = false
            lookupExplicit obj fs = case key of
              TLiteral raw TNumber
                | Just n <- parseNumber raw, Just f <- readFieldObj obj (decimal n) fs -> Just f
                | Just f <- readFieldObj obj raw fs -> Just f
              TLiteral raw _ | Just f <- readFieldObj obj (unquote raw) fs -> Just f
              _ -> Nothing
            lookup obj fs = case lookupExplicit obj fs of
              Just f -> Just f
              Nothing -> indexFieldObj expand key obj fs
        in case owner, key of
          _, TNever -> Just TNever
          TAny, _ -> Just TAny
          TInfer, _ -> Just TAny
          TNever, _ -> Just TNever
          _, TUnion keys -> allParts keys (access owner <<< expand)
          -- A narrowed key such as K & "id" or K & string has at most
          -- the values reachable through any constituent of the intersection.
          _, TIntersection parts | [one] <- A.filter singleton parts -> access owner one
          _, TIntersection parts -> case A.mapMaybe (access owner <<< expand) parts of
            [] -> Nothing
            [one] -> Just one
            multiple -> Just (intersectTypes multiple)
          _, TConditional binder probe _ yes no ->
            let scope = if binder == "" then Map.empty else Map.singleton binder probe
            in case access owner (expand (substitute scope yes)), access owner (expand (substitute scope no)) of
              Just a, Just b -> Just (union [a, b])
              _, _ -> Nothing
          TUnion parts, _ -> case allParts parts (\p -> access (expand p) key) of
            Just t -> Just t
            Nothing | Just i <- tuplePosition key, i >= 0 ->
              let expanded = map expand parts
                  isTuple (TTuple _ _) = true
                  isTuple _ = false
              in if not (A.null expanded) && A.all isTuple expanded then
                   let results = map (\p -> access p key) expanded
                   in if A.any isJust results then
                        Just (union (map (fromMaybe TUndefined) results))
                      else Nothing
                 else Nothing
            Nothing -> Nothing
          TConditional binder probe _ yes no, _ ->
            let scope = if binder == "" then Map.empty else Map.singleton binder probe
            in case access (expand (substitute scope yes)) key, access (expand (substitute scope no)) key of
              Just a, Just b -> Just (union [a, b])
              _, _ -> Nothing
          -- A deferred homomorphic map need not enumerate the owner's
          -- keys to apply its value template at the same symbolic domain.
          TMapped m, _ | inferred m.rename
            , (let dom = expand m.keys
                   isIndexDomain = case _ of
                     TString -> true
                     TNumber -> true
                     TSymbol -> true
                     TUnion ps -> not (A.null ps) && A.any isIndexDomain ps
                     _ -> false
               in sameType dom key
                  || (case dom of
                        TUnion parts -> A.any (sameType key) parts
                        _ -> false)
                  || (not (mentionsTypeName m.name m.value) && (indexAccepts dom key || (isAny key && isIndexDomain dom))))
            , (case key of
                TKeyOf _ -> true
                _ -> not (mentionsTypeName m.name m.value)) ->
            Just (optional (mappedOptional m.optional false) (substitute (Map.singleton m.name key) m.value))
          _, TEnumMember _ _ { literal: Just raw } base -> access owner (TLiteral raw base)
          _, TEnumMember _ _ { literal: Nothing } base -> access owner base
          TIntersection parts, _ ->
            let hits = case key of
                  TLiteral raw base ->
                    let propName = unquote raw
                        isStrLit = case base of
                          TString -> true
                          _ -> false
                        goParts i n expAcc idxAcc checkedLib
                          | i >= n = if not (A.null expAcc) then expAcc else idxAcc
                          | otherwise = case A.index parts i of
                              Nothing -> if not (A.null expAcc) then expAcc else idxAcc
                              Just rawP -> case expand rawP of
                                p@(TObject fs) -> case lookupExplicit p fs of
                                  Just f -> goParts (i + 1) n (A.snoc expAcc (optional f.optional f.ty)) idxAcc checkedLib
                                  Nothing -> case indexFieldObj expand key p fs of
                                    Just f -> goParts (i + 1) n expAcc (A.snoc idxAcc (optional f.optional f.ty)) checkedLib
                                    Nothing ->
                                      if isStrLit && not checkedLib then
                                        case Library.memberWith expand p propName of
                                          Just t -> goParts (i + 1) n (A.snoc expAcc t) idxAcc true
                                          Nothing -> goParts (i + 1) n expAcc idxAcc true
                                      else goParts (i + 1) n expAcc idxAcc checkedLib
                                p -> case access p key of
                                  Just t -> goParts (i + 1) n (A.snoc expAcc t) idxAcc checkedLib
                                  Nothing -> goParts (i + 1) n expAcc idxAcc checkedLib
                    in goParts 0 (A.length parts) [] [] false
                  _ -> A.mapMaybe (\rawP -> access (expand rawP) key) parts
            in case hits of
              [] -> Nothing
              [one] -> Just one
              -- An inherited field may be reached through more than one
              -- base. Equal projections retain their discriminant type.
              multiple ->
                let constraints = A.filter (case _ of
                      TUnknown -> false
                      _ -> true) multiple
                in case A.nubByEq sameType constraints of
                  [] -> Just TUnknown
                  [one] -> Just one
                  distinct -> Just (intersectTypes distinct)
          TObject fs, _ -> case lookup owner fs of
            Just f -> Just (optional f.optional f.ty)
            Nothing -> case key of
              TLiteral value TString -> Library.memberWith expand owner (unquote value)
              _ -> Nothing
          TTuple _ ts, TLiteral raw TString | unquote raw == "length" -> Just (tupleLength ts)
          TTuple _ ts, _ | Just t <- tupleRead false ts key -> Just t
          TTuple _ ts, _ | Just _ <- tupleIndexName key, not (A.any restSlot ts) -> Nothing
          TTuple { readonly: ro } ts, _ -> access (if ro then TReadonlyArray (tupleElement ts) else TArray (tupleElement ts)) key
          TReadonlyArray t, _ -> arrayElement t
          TArray t, _ -> arrayElement t
          TLiteral _ base, _ -> access base key
          TString, _ -> arrayElement TString
          _, TLiteral value TString -> Library.memberWith expand owner (unquote value)
          _, _ -> Nothing

keyType :: (Type -> Type) -> Type -> Type
keyType expand = go 0
  where
  key f | isClassKey f = TLiteral (show "prototype") TString
  key f | not (isPublic f) = TNever
  key f = case f.kind of
    ComputedKey _ q -> expand q
    AccessorKey a | not (inferred a.key) -> expand a.key
    IndexKey _ base -> case expand base of
      TString -> union [TString, TNumber]
      other -> other
    _ | f.numeric -> TLiteral f.name TNumber
    _ | isNamed f -> TLiteral (show f.name) TString
    _ -> TNever
  isSimpleKeyField f = not f.numeric && case f.kind of
    NamedKey -> true
    ReadonlyKey -> true
    MethodKey -> true
    ClassProperty _ "public" _ -> true
    _ -> false
  allSimpleKeyFields fs = goS 0 (A.length fs)
    where
    goS i n
      | i >= n = true
      | otherwise = case A.index fs i of
          Just f -> isSimpleKeyField f && goS (i + 1) n
          Nothing -> true
  go depth owner
    | depth > 64 = TKeyOf owner
    | otherwise = case owner of
        TObject [] -> TNever
        TObject [f] -> key f
        TObject fs | allSimpleKeyFields fs && not (if A.length fs <= 4 then hasOverloadedFields fs else reuseTypeFlag 12 owner hasOverloadedObj) ->
          TUnion (map (\f -> TLiteral (show f.name) TString) fs)
        TObject fs -> union (map key fs)
        TIntersection parts -> union (map (go (depth + 1) <<< expand) parts)
        TUnion parts ->
          -- Find candidate keys and check them against the same expanded
          -- alternatives. Expanding a mapped alias once per key can repeat
          -- a complete conditional type comparison for each property.
          let alternatives = map expand parts
              common k = A.all (\p -> isJust (project expand p k)) alternatives
              isSafeConcreteKey = case _ of
                TLiteral _ TString -> true
                TUnique _ _ -> true
                TNever -> true
                _ -> false
              allSafeConcrete = case _ of
                TUnion ks -> A.all isSafeConcreteKey ks
                k -> isSafeConcreteKey k
              keyCount = case _ of
                TNever -> 0
                TUnion ks -> A.length ks
                _ -> 1
              armKeys = map (go (depth + 1)) alternatives
              isSymbolicKey = case _ of
                TKeyOf _ -> true
                TNamed _ _ _ -> true
                TIndexed _ _ _ -> true
                TConditional _ _ _ _ _ -> true
                TMapped _ -> true
                TUnion ks -> A.any isSymbolicKey ks
                _ -> false
              candidates =
                if not (A.null armKeys) && A.all allSafeConcrete armKeys then
                  case A.head armKeys of
                    Nothing -> TNever
                    Just h -> foldl (\best k -> if keyCount k < keyCount best then k else best) h (A.drop 1 armKeys)
                else union armKeys
              reduced = case candidates of
                TNever -> TNever
                TUnion choices -> union (A.filter common choices)
                one -> if common one then one else TNever
          in case reduced of
            TNever | A.any isSymbolicKey armKeys -> TKeyOf (TUnion alternatives)
            _ -> reduced
        TTuple _ ts -> union ([TNumber, TLiteral "\"length\"" TString] <> A.mapWithIndex (\i _ -> TLiteral (show (show i)) TString) ts)
        TReadonlyArray _ -> union [TNumber, TLiteral "\"length\"" TString]
        TArray _ -> union [TNumber, TLiteral "\"length\"" TString]
        TString -> union [TNumber, TLiteral "\"length\"" TString]
        TAny -> union [TString, TNumber, TSymbol]
        TNever -> union [TString, TNumber, TSymbol]
        TNamed _ _ _ -> TKeyOf owner
        TIndexed _ _ _ -> TKeyOf owner
        TMapped m | inferred m.rename -> expand m.keys
        TMapped _ -> TKeyOf owner
        TConditional _ _ _ _ _ -> TKeyOf owner
        _ -> TNever

isGlobalThisQuery :: Definitions -> Type -> Boolean
isGlobalThisQuery defs = case _ of
  TQuery (-2) "globalThis" [] -> true
  TQuery _ "globalThis" [] -> not (memberDef (queryKey "globalThis") defs)
  _ -> false

-- When real standard lib.*.d.ts files are loaded (e.g. lib.es5.d.ts),
-- typeof globalThis must not fall back to the built-in Web.purs Window stub,
-- which would fabricate DOM globals like onabort/onmessage in non-DOM projects.
globalWindowFallback :: Definitions -> Maybe Type
globalWindowFallback defs
  | memberDef "@lib#nodom" defs || memberDef "@lib#dom" defs || memberDef "PropertyDescriptor" defs =
      if memberDef "Window" defs then Just (TNamed (-1) "Window" []) else Nothing
  | otherwise = Just (Library.reference "Window")

isErrorAny :: Definitions -> Type -> Boolean
isErrorAny defs = case _ of
  TAny -> true
  TNamed at n []
    | at >= 0
    -> case lookupType defs n of
         Just (AliasBody [] (TNamed _ "@unresolved" _) _ _ _) -> true
         Nothing | CU.contains (Pattern ".") n && CU.take 11 n /= "globalThis." && not (Library.owner n) ->
           isNothing (qualified defs n)
         _ -> false
  _ -> false

validKey :: Type -> Boolean
validKey = case _ of
  TString -> true
  TNumber -> true
  TSymbol -> true
  TUnique _ _ -> true
  TTemplate _ _ -> true
  TNamed (-3) _ _ -> true
  TNever -> true
  TLiteral _ t -> validKey t
  TEnumMember _ _ _ t -> validKey t
  TUnion ts -> A.all validKey ts
  TIntersection ts -> A.any validKey ts
  TConditional binder probe test yes no ->
    (validKey yes || ((binder /= "" && sameType yes (TNamed (-1) binder []) || sameType yes probe) && validKey test)) && validKey no
  TKeyOf _ -> true
  t -> isAny t

directParamDeps :: Type -> Array String
directParamDeps = case _ of
  TNamed _ dep [] -> [dep]
  TIntersection parts -> A.concatMap directParamDeps parts
  _ -> []

recordParamDeps :: String -> Array String -> Definitions -> Definitions
recordParamDeps name deps defs = foldl add defs deps
  where
  add d dep
    | dep == name = d
    | otherwise = case lookupDef dep d of
        Just (Parameter _) ->
          let k = "@paramDeps#" <> dep
              existing = case lookupDef k d of
                Just (AliasBody _ (TUnion xs) _ _ _) -> xs
                _ -> []
              hasName = A.any (\x -> case x of
                TNamed _ nm [] -> nm == name
                _ -> false) existing
          in if hasName then d
             else Map.insert k (AliasBody [] (TUnion (A.snoc existing (TNamed (-1) name []))) (-1) (-1) false) d
        _ -> d

insertParam :: String -> Type -> Definitions -> Definitions
insertParam name constraint defs =
  let d1 = Map.insert name (Parameter constraint) defs
      deps = directParamDeps constraint
  in if A.null deps then d1 else recordParamDeps name deps d1

parameters :: Definitions -> Array TypeParam -> Definitions
parameters defs [] = defs
parameters defs [p] =
  if inferred p.constraint then
    case Map.lookup p.name defs of
      Just (Parameter existing) | inferred existing -> defs
      _ -> Map.insert p.name (Parameter p.constraint) defs
  else case Map.lookup p.name defs of
    Just (Parameter existing) | sameTypeRef existing p.constraint ->
      let deps = directParamDeps p.constraint
      in if A.null deps then defs else recordParamDeps p.name deps defs
    _ -> insertParam p.name p.constraint defs
parameters defs ps =
  let d1 = foldl (\d p -> case Map.lookup p.name d of
        Just (Parameter cur) | sameTypeRef cur p.constraint || (inferred cur && inferred p.constraint) -> d
        _ -> Map.insert p.name (Parameter p.constraint) d) defs ps
  in foldl (\d p ->
       let deps = directParamDeps p.constraint
       in if A.null deps then d else recordParamDeps p.name deps d) d1 ps

minimumArity :: Array TypeParam -> Int
minimumArity ps = fromMaybe 0 (map (_ + 1) (A.findLastIndex (inferred <<< _.defaultType) ps))

mapBound :: (Type -> Type) -> TypeParam -> TypeParam
mapBound f p = p { constraint = f p.constraint, defaultType = f p.defaultType }

-- Retain the implicit receiver through inheritance. A concrete instance,
-- an intersection or a generic subtype can all supply the final type.
usesReceiver :: Type -> Boolean
usesReceiver ty = case ty of
  TNamed _ name [] -> name == "this"
  TNamed _ _ [a] -> usesReceiver a.ty
  TNamed _ _ [a, b] -> usesReceiver a.ty || usesReceiver b.ty
  TNamed _ _ _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TArray t -> usesReceiver t
  TReadonlyArray t -> usesReceiver t
  TKeyOf owner -> usesReceiver owner
  TSlot _ _ _ _ t -> usesReceiver t
  TPredicate _ _ _ _ t -> usesReceiver t
  TInference _ _ t -> usesReceiver t
  TIndexed _ owner key -> usesReceiver owner || usesReceiver key
  TFunction [] [] result -> usesReceiver result
  TFunction [] [p] result -> usesReceiver result || usesReceiver p.ty
  TFunction [] [p1, p2] result -> usesReceiver result || usesReceiver p1.ty || usesReceiver p2.ty
  TFunction _ _ _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TUnion [] -> false
  TUnion [a] -> usesReceiver a
  TUnion [a, b] -> usesReceiver a || usesReceiver b
  TUnion [a, b, c] -> usesReceiver a || usesReceiver b || usesReceiver c
  TUnion _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TIntersection [] -> false
  TIntersection [a] -> usesReceiver a
  TIntersection [a, b] -> usesReceiver a || usesReceiver b
  TIntersection _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TTuple _ [] -> false
  TTuple _ [a] -> usesReceiver a
  TTuple _ [a, b] -> usesReceiver a || usesReceiver b
  TTuple _ _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TTemplate _ _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TMapped _ -> reuseTypeFlag 2 ty usesReceiverWalk
  TObject [{ kind: ConstructorTypeKey _, ty: inner }] -> usesReceiver inner
  _ -> false

usesReceiverWalk :: Type -> Boolean
usesReceiverWalk = case _ of
  TNamed _ name [] -> name == "this"
  TNamed _ _ args -> A.any (usesReceiver <<< _.ty) args
  TFunction names ps result -> usesReceiver result || A.any (usesReceiver <<< _.ty) ps ||
    A.any (\p -> usesReceiver p.constraint || usesReceiver p.defaultType) names
  TIndexed _ owner key -> usesReceiver owner || usesReceiver key
  TKeyOf owner -> usesReceiver owner
  TArray t -> usesReceiver t
  TReadonlyArray t -> usesReceiver t
  TUnion ts -> A.any usesReceiver ts
  TIntersection ts -> A.any usesReceiver ts
  TTuple _ ts -> A.any usesReceiver ts
  TSlot _ _ _ _ t -> usesReceiver t
  TPredicate _ _ _ _ t -> usesReceiver t
  TConditional _ t pat yes no -> usesReceiver t || usesReceiver pat || usesReceiver yes || usesReceiver no
  TTemplate _ ps -> A.any (usesReceiver <<< _.ty) ps
  TMapped m -> usesReceiver m.keys || usesReceiver m.rename || usesReceiver m.value
  TInference _ _ t -> usesReceiver t
  TObject [{ kind: ConstructorTypeKey _, ty }] -> usesReceiver ty
  _ -> false

usesAnonReceiver :: Type -> Boolean
usesAnonReceiver ty = case ty of
  TNamed _ name [] -> name == "#anon#this"
  TNamed _ _ [a] -> usesAnonReceiver a.ty
  TNamed _ _ [a, b] -> usesAnonReceiver a.ty || usesAnonReceiver b.ty
  TNamed _ _ _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TArray t -> usesAnonReceiver t
  TReadonlyArray t -> usesAnonReceiver t
  TKeyOf owner -> usesAnonReceiver owner
  TSlot _ _ _ _ t -> usesAnonReceiver t
  TPredicate _ _ _ _ t -> usesAnonReceiver t
  TInference _ _ t -> usesAnonReceiver t
  TIndexed _ owner key -> usesAnonReceiver owner || usesAnonReceiver key
  TFunction [] [] result -> usesAnonReceiver result
  TFunction [] [p] result -> usesAnonReceiver result || usesAnonReceiver p.ty
  TFunction [] [p1, p2] result -> usesAnonReceiver result || usesAnonReceiver p1.ty || usesAnonReceiver p2.ty
  TFunction _ _ _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TUnion [] -> false
  TUnion [a] -> usesAnonReceiver a
  TUnion [a, b] -> usesAnonReceiver a || usesAnonReceiver b
  TUnion [a, b, c] -> usesAnonReceiver a || usesAnonReceiver b || usesAnonReceiver c
  TUnion _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TIntersection [] -> false
  TIntersection [a] -> usesAnonReceiver a
  TIntersection [a, b] -> usesAnonReceiver a || usesAnonReceiver b
  TIntersection _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TTuple _ [] -> false
  TTuple _ [a] -> usesAnonReceiver a
  TTuple _ [a, b] -> usesAnonReceiver a || usesAnonReceiver b
  TTuple _ _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TTemplate _ _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TMapped _ -> reuseTypeFlag 11 ty usesAnonReceiverWalk
  TObject [{ kind: ConstructorTypeKey _, ty: inner }] -> usesAnonReceiver inner
  _ -> false

usesAnonReceiverWalk :: Type -> Boolean
usesAnonReceiverWalk = case _ of
  TNamed _ name [] -> name == "#anon#this"
  TNamed _ _ args -> A.any (usesAnonReceiver <<< _.ty) args
  TFunction names ps result -> usesAnonReceiver result || A.any (usesAnonReceiver <<< _.ty) ps ||
    A.any (\p -> usesAnonReceiver p.constraint || usesAnonReceiver p.defaultType) names
  TIndexed _ owner key -> usesAnonReceiver owner || usesAnonReceiver key
  TKeyOf owner -> usesAnonReceiver owner
  TArray t -> usesAnonReceiver t
  TReadonlyArray t -> usesAnonReceiver t
  TUnion ts -> A.any usesAnonReceiver ts
  TIntersection ts -> A.any usesAnonReceiver ts
  TTuple _ ts -> A.any usesAnonReceiver ts
  TSlot _ _ _ _ t -> usesAnonReceiver t
  TPredicate _ _ _ _ t -> usesAnonReceiver t
  TConditional _ t pat yes no -> usesAnonReceiver t || usesAnonReceiver pat || usesAnonReceiver yes || usesAnonReceiver no
  TTemplate _ ps -> A.any (usesAnonReceiver <<< _.ty) ps
  TMapped m -> usesAnonReceiver m.keys || usesAnonReceiver m.rename || usesAnonReceiver m.value
  TInference _ _ t -> usesAnonReceiver t
  TObject [{ kind: ConstructorTypeKey _, ty }] -> usesAnonReceiver ty
  _ -> false

-- Replace `#anon#this` only in shallow positions belonging to the current
-- receiver, stopping at nested object types that carry their own receiver.
replaceAnonReceiver :: Type -> Type -> Type
replaceAnonReceiver self ty = fromMaybe ty (go 0 ty)
  where
  mapArr :: forall a. (a -> Maybe a) -> Array a -> Maybe (Array a)
  mapArr f xs = loop 0 false []
    where
    loop i changed acc = case A.index xs i of
      Nothing -> if changed then Just acc else Nothing
      Just x -> case f x of
        Just x' ->
          let acc' = if changed then acc else A.take i xs
          in loop (i + 1) true (A.snoc acc' x')
        Nothing -> loop (i + 1) changed (if changed then A.snoc acc x else acc)
  go d _ | d >= 32 = Nothing
  go d t = case t of
    TNamed _ "#anon#this" [] -> Just self
    TNamed at n args -> map (TNamed at n) (mapArr (\a -> map (\u -> a { ty = u }) (go (d + 1) a.ty)) args)
    TFunction ns ps ret ->
      let ns' = mapArr (\p ->
            let c' = go (d + 1) p.constraint
                df' = go (d + 1) p.defaultType
            in case c', df' of
                 Nothing, Nothing -> Nothing
                 _, _ -> Just (p { constraint = fromMaybe p.constraint c', defaultType = fromMaybe p.defaultType df' })) ns
          ps' = mapArr (\p -> map (\u -> p { ty = u }) (go (d + 1) p.ty)) ps
          ret' = go (d + 1) ret
      in case ns', ps', ret' of
           Nothing, Nothing, Nothing -> Nothing
           _, _, _ -> Just (TFunction (fromMaybe ns ns') (fromMaybe ps ps') (fromMaybe ret ret'))
    TIndexed at o k -> case go (d + 1) o, go (d + 1) k of
      Nothing, Nothing -> Nothing
      o', k' -> Just (TIndexed at (fromMaybe o o') (fromMaybe k k'))
    TKeyOf o -> map TKeyOf (go (d + 1) o)
    TArray u -> map TArray (go (d + 1) u)
    TReadonlyArray u -> map TReadonlyArray (go (d + 1) u)
    TUnion ts -> map TUnion (mapArr (go (d + 1)) ts)
    TIntersection ts -> map TIntersection (mapArr (go (d + 1)) ts)
    TTuple info ts -> map (TTuple info) (mapArr (go (d + 1)) ts)
    TSlot at n o r u -> map (TSlot at n o r) (go (d + 1) u)
    TPredicate at n i a u -> map (TPredicate at n i a) (go (d + 1) u)
    TConditional b x pat y n ->
      let x' = go (d + 1) x
          pat' = go (d + 1) pat
          y' = go (d + 1) y
          n' = go (d + 1) n
      in case x', pat', y', n' of
           Nothing, Nothing, Nothing, Nothing -> Nothing
           _, _, _, _ -> Just (TConditional b (fromMaybe x x') (fromMaybe pat pat') (fromMaybe y y') (fromMaybe n n'))
    TTemplate h ps -> map (TTemplate h) (mapArr (\p -> map (\u -> p { ty = u }) (go (d + 1) p.ty)) ps)
    TMapped m ->
      let k' = go (d + 1) m.keys
          r' = go (d + 1) m.rename
          v' = go (d + 1) m.value
      in case k', r', v' of
           Nothing, Nothing, Nothing -> Nothing
           _, _, _ -> Just (TMapped (m { keys = fromMaybe m.keys k', rename = fromMaybe m.rename r', value = fromMaybe m.value v' }))
    TInference at n u -> map (TInference at n) (go (d + 1) u)
    TObject [f@{ kind: ConstructorTypeKey _ }] -> map (\u -> TObject [f { ty = u }]) (go (d + 1) f.ty)
    _ -> Nothing

isReceiverLeaf :: Type -> Boolean
isReceiverLeaf = case _ of
  TString -> true
  TNumber -> true
  TBoolean -> true
  TVoid -> true
  TNull -> true
  TUndefined -> true
  TAny -> true
  TUnknown -> true
  TNever -> true
  TSymbol -> true
  TBigInt -> true
  TInfer -> true
  TNonPrimitive -> true
  TNonNullUnknown -> true
  TLiteral _ _ -> true
  TEnumMember _ _ _ _ -> true
  TUnique _ _ -> true
  TNamed _ name [] -> name /= "this" && name /= "#anon#this"
  _ -> false

usesAnyReceiver :: Type -> Boolean
usesAnyReceiver ty = case ty of
  TNamed _ name [] -> name == "this" || name == "#anon#this"
  TNamed _ _ [a] | isReceiverLeaf a.ty -> false
  TNamed _ _ [a, b] | isReceiverLeaf a.ty && isReceiverLeaf b.ty -> false
  TNamed _ _ _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TArray t -> not (isReceiverLeaf t) && usesAnyReceiver t
  TReadonlyArray t -> not (isReceiverLeaf t) && usesAnyReceiver t
  TKeyOf owner -> not (isReceiverLeaf owner) && usesAnyReceiver owner
  TSlot _ _ _ _ t -> not (isReceiverLeaf t) && usesAnyReceiver t
  TPredicate _ _ _ _ t -> not (isReceiverLeaf t) && usesAnyReceiver t
  TInference _ _ t -> not (isReceiverLeaf t) && usesAnyReceiver t
  TIndexed _ owner key -> (not (isReceiverLeaf owner) && usesAnyReceiver owner) || (not (isReceiverLeaf key) && usesAnyReceiver key)
  TFunction [] [] result -> not (isReceiverLeaf result) && usesAnyReceiver result
  TFunction [] [p] result | isReceiverLeaf result && isReceiverLeaf p.ty -> false
  TFunction [] [p1, p2] result | isReceiverLeaf result && isReceiverLeaf p1.ty && isReceiverLeaf p2.ty -> false
  TFunction _ _ _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TUnion [] -> false
  TUnion [a] -> not (isReceiverLeaf a) && usesAnyReceiver a
  TUnion [a, b] | isReceiverLeaf a && isReceiverLeaf b -> false
  TUnion [a, b, c] | isReceiverLeaf a && isReceiverLeaf b && isReceiverLeaf c -> false
  TUnion _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TIntersection [] -> false
  TIntersection [a] -> not (isReceiverLeaf a) && usesAnyReceiver a
  TIntersection [a, b] | isReceiverLeaf a && isReceiverLeaf b -> false
  TIntersection _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TTuple _ [] -> false
  TTuple _ [a] -> not (isReceiverLeaf a) && usesAnyReceiver a
  TTuple _ [a, b] | isReceiverLeaf a && isReceiverLeaf b -> false
  TTuple _ _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TTemplate _ _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TMapped _ -> reuseTypeFlag 13 ty usesAnyReceiverWalk
  TObject [{ kind: ConstructorTypeKey _, ty: inner }] -> not (isReceiverLeaf inner) && usesAnyReceiver inner
  _ -> false

usesAnyReceiverWalk :: Type -> Boolean
usesAnyReceiverWalk = case _ of
  TNamed _ name [] -> name == "this" || name == "#anon#this"
  TNamed _ _ args -> A.any (usesAnyReceiver <<< _.ty) args
  TFunction names ps result -> usesAnyReceiver result || A.any (usesAnyReceiver <<< _.ty) ps ||
    A.any (\p -> usesAnyReceiver p.constraint || usesAnyReceiver p.defaultType) names
  TIndexed _ owner key -> usesAnyReceiver owner || usesAnyReceiver key
  TKeyOf owner -> usesAnyReceiver owner
  TArray t -> usesAnyReceiver t
  TReadonlyArray t -> usesAnyReceiver t
  TUnion ts -> A.any usesAnyReceiver ts
  TIntersection ts -> A.any usesAnyReceiver ts
  TTuple _ ts -> A.any usesAnyReceiver ts
  TSlot _ _ _ _ t -> usesAnyReceiver t
  TPredicate _ _ _ _ t -> usesAnyReceiver t
  TConditional _ t pat yes no -> usesAnyReceiver t || usesAnyReceiver pat || usesAnyReceiver yes || usesAnyReceiver no
  TTemplate _ ps -> A.any (usesAnyReceiver <<< _.ty) ps
  TMapped m -> usesAnyReceiver m.keys || usesAnyReceiver m.rename || usesAnyReceiver m.value
  TInference _ _ t -> usesAnyReceiver t
  TObject [{ kind: ConstructorTypeKey _, ty }] -> usesAnyReceiver ty
  _ -> false

receiverType :: Type -> Type -> Type
receiverType self ty
  | not (usesAnyReceiver ty) = ty
  | otherwise =
      let t1 = if usesReceiver ty then replaceSingle "this" self ty else ty
      in if usesAnonReceiver t1 then replaceAnonReceiver self t1 else t1

replaceSingle :: String -> Type -> Type -> Type
replaceSingle name value ty = fromMaybe ty (replaceWithEnv (SubstSingle name value) ty)

inlineAlias :: String -> Array TypeParam -> Type -> Type -> Type
inlineAlias name params body ty = fromMaybe ty (replaceWithEnv (SubstInline name params body) ty)

hasEnumPrefix :: forall a. Map.Map String a -> Boolean
hasEnumPrefix m = case Map.lookupGE "@enum#" m of
  Just { key } -> CU.take 6 key == "@enum#"
  Nothing -> false

substitute :: Substitution -> Type -> Type
substitute table ty
  | Map.isEmpty table = ty
  | Map.size table == 1, Just { key, value } <- Map.findMin table =
      fromMaybe ty (replaceWithEnv (SubstSingle key value) ty)
  | otherwise = fromMaybe ty (replaceWithEnv (SubstMap (hasEnumPrefix table) table) ty)

-- Fresh `#captured#...` targets can never collide with inner generic binders,
-- so skip `hasGenericFn` and `wrapSubstFree` while keeping scoped memoization.
renameCaptured :: Substitution -> Type -> Type
renameCaptured table ty
  | Map.isEmpty table || isAtomicNoSubst ty = ty
  | Map.size table == 1, Just { key, value } <- Map.findMin table =
      fromMaybe ty (replaceWithEnvNoCapture (SubstSingle key value) ty)
  | otherwise = fromMaybe ty (replaceWithEnvNoCapture (SubstMap (hasEnumPrefix table) table) ty)

renameCapturedBatch :: forall a. Substitution -> ((Type -> Type) -> a) -> a
renameCapturedBatch table k
  | Map.isEmpty table = k identity
  | otherwise =
      let env = case Map.size table == 1, Map.findMin table of
            true, Just { key, value } -> SubstSingle key value
            _, _ -> SubstMap (hasEnumPrefix table) table
          apply ty
            | isAtomicNoSubst ty = ty
            | isLargeCompound ty = fromMaybe ty (replaceWithEnvNode (-2) env ty)
            | otherwise = fromMaybe ty (replaceWithEnvLoop 4 env ty)
      in withTypeMemo (\_ -> k apply)

materialize :: AliasArguments -> Type -> Type
materialize env ty
  | Map.isEmpty env = ty
  | Map.size env == 1, Just { key, value: AliasArgument t parent _ } <- Map.findMin env, Map.isEmpty parent =
      fromMaybe ty (replaceWithEnv (SubstSingle key t) ty)
  | otherwise = fromMaybe ty (replaceWithEnv (SubstAlias env) ty)

-- Evidence collection asks only whether a subtree binds an infer.
-- Avoid allocating intermediate arrays of names for each visited field.
-- Follow the same children as inferences, including slot and template
-- captures. Leave all other cases to that traversal's scoping rules.
hasInference :: Type -> Boolean
hasInference ty = case ty of
  TInference _ _ _ -> true
  TNamed _ _ [] -> false
  TNamed _ _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TInstantiation _ [] -> false
  TInstantiation _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TTemplate _ [] -> false
  TTemplate _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TArray _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TReadonlyArray _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TSlot _ _ _ _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TTuple _ [] -> false
  TTuple _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TUnion [] -> false
  TUnion _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TIntersection [] -> false
  TIntersection _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TFunction _ _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TObject [] -> false
  TObject _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TKeyOf _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TIndexed _ _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TMapped _ -> reuseTypeFlag 3 ty hasInferenceWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag 3 ty hasInferenceWalk
  _ -> false

hasInferenceWalk :: Type -> Boolean
hasInferenceWalk = case _ of
  TInference _ _ _ -> true
  TNamed _ _ args -> A.any (hasInference <<< _.ty) args
  TInstantiation _ args -> A.any (hasInference <<< _.ty) args
  TTemplate _ ps -> A.any (hasInference <<< _.ty) ps
  TArray t -> hasInference t
  TReadonlyArray t -> hasInference t
  TSlot _ _ _ _ t -> hasInference t
  TTuple _ ts -> A.any hasInference ts
  TUnion ts -> A.any hasInference ts
  TIntersection ts -> A.any hasInference ts
  TFunction _ ps result -> hasInference result || A.any (hasInference <<< _.ty) ps
  TObject fs -> A.any (hasInference <<< _.ty) fs
  TKeyOf owner -> hasInference owner
  TIndexed _ base key -> hasInference base || hasInference key
  TMapped m -> hasInference m.keys || hasInference m.rename || hasInference m.value
  TConditional _ probe _ yes no -> hasInference probe || hasInference yes || hasInference no
  _ -> false

-- Inferred names are scoped to the true branch of the nearest conditional.
inferences :: Type -> Array TypeParam
inferences = case _ of
  TInstantiation _ args -> A.concatMap (inferences <<< _.ty) args
  TInference at name constraint -> A.cons ((typeParam at name) { constraint = constraint }) (inferences constraint)
  TConditional _ probe _ yes no -> inferences probe <> inferences yes <> inferences no
  TNamed _ _ args -> A.concatMap (inferences <<< _.ty) args
  TKeyOf owner -> inferences owner
  TIndexed _ base key -> inferences base <> inferences key
  TMapped m -> inferences m.keys <> inferences m.rename <> inferences m.value
  TArray t -> inferences t
  TReadonlyArray t -> inferences t
  TTemplate _ ps ->
    let capture part = case part.ty of
          TInference at n TInfer -> [(typeParam at n) { constraint = TString }]
          ty -> inferences ty
    in A.concatMap capture ps
  TSlot _ _ _ true (TInference at n TInfer) -> [(typeParam at n) { constraint = TArray TUnknown }]
  TSlot _ _ _ _ t -> inferences t
  TTuple _ ts -> A.concatMap inferences ts
  TUnion ts -> A.concatMap inferences ts
  TIntersection ts -> A.concatMap inferences ts
  TFunction _ ps result ->
    let capture p = case p.ty of
          TInference at n TInfer | p.rest -> [(typeParam at n) { constraint = TArray TUnknown }]
          ty -> inferences ty
    in A.concatMap capture ps <> inferences result
  TObject fs -> A.concatMap (inferences <<< _.ty) fs
  _ -> []

-- An unconstrained `infer X` inside a generic type application or template
-- literal inherits the implicit constraint of that position.
impliedInferenceConstraint :: Definitions -> Type -> String -> Maybe Type
impliedInferenceConstraint defs test targetName = go test
  where
  argValue arg = case arg.ty of
    TInference _ n _ -> TNamed (-1) n []
    other -> other
  go = case _ of
    TNamed _ alias args ->
      let fromSelf = case lookupDef alias defs of
            Just (AliasBody ps _ _ _ _) ->
              let findArg i = case A.index ps i, A.index args i of
                    Just tp, Just arg | TInference _ n _ <- arg.ty, n == targetName, not (inferred tp.constraint) ->
                      Just (substitute (instantiate ps (map argValue args)) tp.constraint)
                    _, _ | i + 1 < A.length args -> findArg (i + 1)
                    _, _ -> Nothing
              in findArg 0
            _ -> Nothing
      in case fromSelf of
           Just c -> Just c
           Nothing -> A.findMap (go <<< _.ty) args
    TTemplate _ slots -> case A.findMap (go <<< _.ty) slots of
      Just c -> Just c
      Nothing ->
        if A.any (\s -> case s.ty of
            TInference _ n _ -> n == targetName
            _ -> false) slots
        then Just TString
        else Nothing
    TArray inner -> go inner
    TReadonlyArray inner -> go inner
    TTuple _ xs -> A.findMap go xs
    TSlot _ _ _ _ inner -> go inner
    TObject fs -> A.findMap (go <<< _.ty) fs
    TIntersection parts -> A.findMap go parts
    TUnion parts -> A.findMap go parts
    TFunction _ ps ret -> case go ret of
      Just c -> Just c
      Nothing -> A.findMap (go <<< _.ty) ps
    _ -> Nothing

-- A generic interface can expose a large family of methods independent
-- of its arguments. Keep those signatures shared across instantiations.
-- This predicate may overestimate free names under inner binders. Any
-- unhandled type goes through the full capture-avoiding substitution.
needsSubstitution :: (String -> Maybe Type) -> Type -> Boolean
needsSubstitution lookupArg = mayReferTo (isJust <<< lookupArg)

collectNamesIn :: Set.Set String -> Type -> Set.Set String -> Set.Set String
collectNamesIn targets ty acc0
  | Set.isEmpty targets = acc0
  | otherwise = go acc0 ty
  where
  addNm nm acc = if Set.member nm targets then Set.insert nm acc else acc
  go acc = case _ of
    TNamed _ nm args -> foldl (\a arg -> go a arg.ty) (addNm nm acc) args
    TEnumMember owner _ _ _ -> addNm (enumCaptureKey owner) acc
    TQuery _ owner _ -> addNm (enumCaptureKey owner) acc
    TInstantiation target args -> foldl (\a arg -> go a arg.ty) (go acc target) args
    TConditional _ probe test yes no -> go (go (go (go acc probe) test) yes) no
    TInference _ _ bound -> go acc bound
    TMapped m -> go (go (go acc m.keys) m.rename) m.value
    TTemplate _ ps -> foldl (\a p -> go a p.ty) acc ps
    TKeyOf owner -> go acc owner
    TIndexed _ owner key -> go (go acc owner) key
    TUnion ts -> foldl go acc ts
    TIntersection ts -> foldl go acc ts
    TTuple _ ts -> foldl go acc ts
    TSlot _ _ _ _ t -> go acc t
    TArray t -> go acc t
    TReadonlyArray t -> go acc t
    TPredicate _ _ _ _ t -> go acc t
    TFunction tps ps ret ->
      let a1 = foldl (\a tp -> go (go a tp.constraint) tp.defaultType) acc tps
          a2 = foldl (\a p -> go a p.ty) a1 ps
      in go a2 ret
    TObject fs -> foldl goField acc fs
    _ -> acc
  goField acc f =
    let a1 = go acc f.ty
    in case f.kind of
      IndexKey _ k -> go a1 k
      ComputedKey _ k -> go a1 k
      ComputedMethod k -> go a1 k
      AccessorKey a -> go (go a1 a.key) a.write
      ClassProperty _ _ info -> go a1 info.write
      _ -> a1

mayReferTo :: (String -> Boolean) -> Type -> Boolean
mayReferTo matches ty =
  if isLargeCompound ty then withTypeMemo (\_ -> goMemoNode unit ty) else go ty
  where
  goMemo t = case t of
    TNamed _ name args
      | matches name -> true
      | A.null args -> false
      | otherwise -> memoTypeInScope unit t goMemoNode
    _ | isCompoundType t -> memoTypeInScope unit t goMemoNode
    _ -> goMemoNode unit t
  goMemoNode _ = case _ of
    TNamed _ name args -> matches name || A.any (goMemo <<< _.ty) args
    TEnumMember owner _ _ _ -> matches (enumCaptureKey owner)
    TQuery _ owner _ -> matches (enumCaptureKey owner)
    TInstantiation target args -> goMemo target || A.any (goMemo <<< _.ty) args
    TConditional _ probe test yes no -> goMemo probe || goMemo test || goMemo yes || goMemo no
    TInference _ _ bound -> goMemo bound
    TMapped m -> goMemo m.keys || goMemo m.rename || goMemo m.value
    TTemplate _ ps -> A.any (goMemo <<< _.ty) ps
    TKeyOf owner -> goMemo owner
    TIndexed _ owner key -> goMemo owner || goMemo key
    TUnion ts -> A.any goMemo ts
    TIntersection ts -> A.any goMemo ts
    TTuple _ ts -> A.any goMemo ts
    TSlot _ _ _ _ t -> goMemo t
    TArray t -> goMemo t
    TReadonlyArray t -> goMemo t
    TPredicate _ _ _ _ t -> goMemo t
    TFunction ns ps ret ->
      goMemo ret || A.any (goMemo <<< _.ty) ps ||
        A.any (\p -> goMemo p.constraint || goMemo p.defaultType) ns
    TObject fs -> A.any fieldGoMemo fs
    _ -> false
  fieldGoMemo f = goMemo f.ty || case f.kind of
    IndexKey _ k -> goMemo k
    ComputedKey _ k -> goMemo k
    ComputedMethod k -> goMemo k
    AccessorKey a -> goMemo a.key || goMemo a.write
    ClassProperty _ _ info -> goMemo info.write
    _ -> false
  go = case _ of
    TNamed _ name args -> matches name || A.any (go <<< _.ty) args
    TEnumMember owner _ _ _ -> matches (enumCaptureKey owner)
    TQuery _ owner _ -> matches (enumCaptureKey owner)
    TInstantiation target args -> go target || A.any (go <<< _.ty) args
    TConditional _ probe test yes no -> go probe || go test || go yes || go no
    TInference _ _ bound -> go bound
    TMapped m -> go m.keys || go m.rename || go m.value
    TTemplate _ ps -> A.any (go <<< _.ty) ps
    TKeyOf owner -> go owner
    TIndexed _ owner key -> go owner || go key
    TUnion ts -> A.any go ts
    TIntersection ts -> A.any go ts
    TTuple _ ts -> A.any go ts
    TSlot _ _ _ _ t -> go t
    TArray t -> go t
    TReadonlyArray t -> go t
    TPredicate _ _ _ _ t -> go t
    TFunction ns ps ret ->
      go ret || A.any (go <<< _.ty) ps ||
        A.any (\p -> go p.constraint || go p.defaultType) ns
    TObject fs -> A.any fieldGo fs
    TInfer -> false
    TAny -> false
    TNever -> false
    TUnknown -> false
    TNonNullUnknown -> false
    TNonPrimitive -> false
    TVoid -> false
    TUndefined -> false
    TNull -> false
    TNumber -> false
    TBigInt -> false
    TString -> false
    TSymbol -> false
    TUnique _ _ -> false
    TBoolean -> false
    TLiteral _ _ -> false
    TTupleOverflow -> false
  fieldGo f = go f.ty || case f.kind of
    IndexKey _ k -> go k
    ComputedKey _ k -> go k
    ComputedMethod k -> go k
    AccessorKey a -> go a.key || go a.write
    ClassProperty _ _ info -> go info.write
    _ -> false

-- A substitution of a type parameter never changes the declaration
-- that owns an enum member. Lexical captures use a disjoint key.
enumCaptureKey :: String -> String
enumCaptureKey owner = "@enum#" <> owner

-- Structural-sharing array rewriter: copies the prefix once only if at least
-- one element changes, avoiding redundant allocations on untouched subtrees.
rewriteArray :: forall s a. (s -> a -> Maybe a) -> s -> Array a -> Maybe (Array a)
rewriteArray change s values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case change s value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (change s original)
        in Just (A.mapWithIndex replace values)

mapFieldMaybe :: forall s. (s -> Type -> Maybe Type) -> s -> Field -> Maybe Field
mapFieldMaybe f s field =
  let kind' = case field.kind of
        ComputedKey ro key -> map (ComputedKey ro) (f s key)
        AccessorKey a ->
          let w' = f s a.write
              k' = if inferred a.key then Nothing else f s a.key
          in case w', k' of
               Nothing, Nothing -> Nothing
               _, _ -> Just (AccessorKey (a { write = fromMaybe a.write w', key = if inferred a.key then TInfer else fromMaybe a.key k' }))
        ClassProperty owner access info | not (inferred info.write) ->
          map (\w -> ClassProperty owner access (info { write = w })) (f s info.write)
        ComputedMethod key -> map ComputedMethod (f s key)
        IndexKey ro key -> map (IndexKey ro) (f s key)
        _ -> Nothing
      ty' = f s field.ty
  in case kind', ty' of
       Nothing, Nothing -> Nothing
       _, _ -> Just (field { kind = fromMaybe field.kind kind', ty = fromMaybe field.ty ty' })

data SubstEnv
  = SubstEmpty
  | SubstMap Boolean Substitution
  | SubstAlias AliasArguments
  | SubstSingle String Type
  | SubstInline String (Array TypeParam) Type
  | SubstMask String SubstEnv
  | SubstMaskMany (Array String) SubstEnv
  | SubstRename (Map.Map String Type) SubstEnv
  | SubstFree (Set.Set String) SubstEnv
  | SubstErase (Set.Set String)
  | SubstFn (String -> Maybe Type)

lookupSubst :: SubstEnv -> String -> Maybe Type
lookupSubst env name = case env of
  SubstEmpty -> Nothing
  SubstMap _ table -> Map.lookup name table
  SubstAlias args -> case Map.lookup name args of
    Just (AliasArgument t parent _) -> Just (materialize parent t)
    Nothing -> Nothing
  SubstSingle k v -> if name == k then Just v else Nothing
  SubstInline _ _ _ -> Nothing
  SubstMask b inner -> if name == b then Nothing else lookupSubst inner name
  SubstMaskMany bs inner -> if A.any (_ == name) bs then Nothing else lookupSubst inner name
  SubstRename ren inner -> case Map.lookup name ren of
    Just v -> Just v
    Nothing -> lookupSubst inner name
  SubstFree _ inner -> lookupSubst inner name
  SubstErase s -> if Set.member name s then Just TAny else Nothing
  SubstFn f -> f name

lookupInline :: SubstEnv -> String -> Maybe { params :: Array TypeParam, body :: Type }
lookupInline env name = case env of
  SubstInline k ps b -> if name == k then Just { params: ps, body: b } else Nothing
  SubstMask b inner -> if name == b then Nothing else lookupInline inner name
  SubstMaskMany bs inner -> if A.any (_ == name) bs then Nothing else lookupInline inner name
  SubstRename _ inner -> lookupInline inner name
  SubstFree _ inner -> lookupInline inner name
  SubstErase _ -> Nothing
  _ -> Nothing

maskSubstOneMaybe :: String -> SubstEnv -> Maybe SubstEnv
maskSubstOneMaybe binder env = case env of
  SubstEmpty -> Nothing
  SubstMap hasEnum m ->
    if Map.member binder m then
      let m' = Map.delete binder m
      in Just (if Map.isEmpty m' then SubstEmpty else SubstMap (hasEnum && hasEnumPrefix m') m')
    else Nothing
  SubstAlias m ->
    if Map.member binder m then
      let m' = Map.delete binder m
      in Just (if Map.isEmpty m' then SubstEmpty else SubstAlias m')
    else Nothing
  SubstSingle k _ -> if k == binder then Just SubstEmpty else Nothing
  SubstInline k _ _ -> if k == binder then Just SubstEmpty else Nothing
  SubstRename ren inner ->
    let hasR = Map.member binder ren
        innerM = maskSubstOneMaybe binder inner
    in if not hasR && isNothing innerM then Nothing
       else
         let ren' = if hasR then Map.delete binder ren else ren
             inner' = fromMaybe inner innerM
         in Just (if Map.isEmpty ren' then inner' else SubstRename ren' inner')
  SubstFree free inner -> case maskSubstOneMaybe binder inner of
    Nothing -> Nothing
    Just SubstEmpty -> Just SubstEmpty
    Just inner' -> Just (SubstFree free inner')
  SubstErase s ->
    if Set.member binder s then
      let s' = Set.delete binder s
      in Just (if Set.isEmpty s' then SubstEmpty else SubstErase s')
    else Nothing
  other -> Just (SubstMask binder other)

maskSubstOne :: String -> SubstEnv -> SubstEnv
maskSubstOne binder env = fromMaybe env (maskSubstOneMaybe binder env)

substHasKey :: String -> SubstEnv -> Boolean
substHasKey name = case _ of
  SubstEmpty -> false
  SubstMap _ m -> Map.member name m
  SubstAlias m -> Map.member name m
  SubstSingle k _ -> k == name
  SubstInline k _ _ -> k == name
  SubstFree _ inner -> substHasKey name inner
  SubstErase s -> Set.member name s
  SubstRename ren inner -> Map.member name ren || substHasKey name inner
  SubstMask b inner -> name /= b && substHasKey name inner
  SubstMaskMany bs inner -> not (A.any (_ == name) bs) && substHasKey name inner
  SubstFn _ -> true

maskSubstMany :: Array TypeParam -> SubstEnv -> SubstEnv
maskSubstMany names env = case env of
  SubstEmpty -> SubstEmpty
  SubstMap hasEnum m ->
    if not (A.any (\p -> Map.member p.name m) names) then env
    else
      let m' = foldl (\acc p -> Map.delete p.name acc) m names
      in if Map.isEmpty m' then SubstEmpty else SubstMap (hasEnum && hasEnumPrefix m') m'
  SubstAlias m ->
    if not (A.any (\p -> Map.member p.name m) names) then env
    else
      let m' = foldl (\acc p -> Map.delete p.name acc) m names
      in if Map.isEmpty m' then SubstEmpty else SubstAlias m'
  SubstSingle k _ -> if A.any (\p -> p.name == k) names then SubstEmpty else env
  SubstInline k _ _ -> if A.any (\p -> p.name == k) names then SubstEmpty else env
  SubstRename ren inner ->
    let ren' = foldl (\acc p -> Map.delete p.name acc) ren names
        inner' = maskSubstMany names inner
    in if Map.isEmpty ren' then inner' else SubstRename ren' inner'
  SubstFree free inner ->
    if not (A.any (\p -> substHasKey p.name inner) names) then env
    else case maskSubstMany names inner of
      SubstEmpty -> SubstEmpty
      inner' -> SubstFree free inner'
  SubstErase s ->
    if not (A.any (\p -> Set.member p.name s) names) then env
    else
      let s' = foldl (\acc p -> Set.delete p.name acc) s names
      in if Set.isEmpty s' then SubstEmpty else SubstErase s'
  other -> SubstMaskMany (map _.name names) other

isCompoundType :: Type -> Boolean
isCompoundType = case _ of
  TObject _ -> true
  TFunction _ _ _ -> true
  TIntersection _ -> true
  TUnion _ -> true
  TInstantiation _ _ -> true
  TMapped _ -> true
  TConditional _ _ _ _ _ -> true
  TTuple _ _ -> true
  TNamed _ _ args -> not (A.null args)
  _ -> false

mentionsTypeNameGo :: String -> Type -> Boolean
mentionsTypeNameGo tgt t = case t of
  TNamed _ n args
    | n == tgt -> true
    | A.null args -> false
    | isMemoCompound t -> memoTypeInScope tgt t mentionsTypeNameNode
    | otherwise -> mentionsTypeNameNode tgt t
  _ | isMemoCompound t -> memoTypeInScope tgt t mentionsTypeNameNode
  _ -> mentionsTypeNameNode tgt t

mentionsTypeNameNode :: String -> Type -> Boolean
mentionsTypeNameNode tgt = case _ of
  TNamed _ n args -> n == tgt || A.any (mentionsTypeNameGo tgt <<< _.ty) args
  TInstantiation t args -> mentionsTypeNameGo tgt t || A.any (mentionsTypeNameGo tgt <<< _.ty) args
  TConditional binder c b y n ->
    mentionsTypeNameGo tgt c || (binder /= tgt && (mentionsTypeNameGo tgt b || mentionsTypeNameGo tgt y || mentionsTypeNameGo tgt n))
  TInference _ _ b -> mentionsTypeNameGo tgt b
  TMapped m -> mentionsTypeNameGo tgt m.keys || (m.name /= tgt && (mentionsTypeNameGo tgt m.rename || mentionsTypeNameGo tgt m.value))
  TTemplate _ ps -> A.any (mentionsTypeNameGo tgt <<< _.ty) ps
  TSlot _ _ _ _ t -> mentionsTypeNameGo tgt t
  TTuple _ xs -> A.any (mentionsTypeNameGo tgt) xs
  TReadonlyArray t -> mentionsTypeNameGo tgt t
  TArray t -> mentionsTypeNameGo tgt t
  TPredicate _ _ _ _ t -> mentionsTypeNameGo tgt t
  TKeyOf t -> mentionsTypeNameGo tgt t
  TIndexed _ t k -> mentionsTypeNameGo tgt t || mentionsTypeNameGo tgt k
  TUnion ts -> A.any (mentionsTypeNameGo tgt) ts
  TIntersection ts -> A.any (mentionsTypeNameGo tgt) ts
  TObject fs -> A.any (mentionsTypeNameGo tgt <<< _.ty) fs
  TFunction ns ps ret ->
    not (A.any (\p -> p.name == tgt) ns) &&
      (mentionsTypeNameGo tgt ret || A.any (mentionsTypeNameGo tgt <<< _.ty) ps || A.any (\p -> mentionsTypeNameGo tgt p.constraint || mentionsTypeNameGo tgt p.defaultType) ns)
  _ -> false

mentionsTypeNameLeaf :: String -> Type -> Boolean
mentionsTypeNameLeaf name = case _ of
  TNamed _ n [] -> n == name
  TInference _ _ b -> mentionsTypeName name b
  TSlot _ _ _ _ t -> mentionsTypeName name t
  TReadonlyArray t -> mentionsTypeName name t
  TArray t -> mentionsTypeName name t
  TPredicate _ _ _ _ t -> mentionsTypeName name t
  TKeyOf t -> mentionsTypeName name t
  TIndexed _ t k -> mentionsTypeName name t || mentionsTypeName name k
  TTemplate _ ps -> A.any (\p -> mentionsTypeName name p.ty) ps
  _ -> false

mentionsTypeName :: String -> Type -> Boolean
mentionsTypeName target ty = case ty of
  TNamed _ n [] -> n == target
  TNamed _ n [a] -> n == target || mentionsTypeName target a.ty
  TUnion [a, b] -> mentionsTypeName target a || mentionsTypeName target b
  TIntersection [a, b] -> mentionsTypeName target a || mentionsTypeName target b
  _ | isCompoundType ty -> withTypeMemo (\_ -> mentionsTypeNameNode target ty)
  _ -> mentionsTypeNameLeaf target ty

collectTypeNames :: Type -> Set.Set String
collectTypeNames = case _ of
  TNamed _ n [] -> Set.singleton n
  TNamed _ n [a] -> Set.insert n (collectTypeNames a.ty)
  TArray t -> collectTypeNames t
  TReadonlyArray t -> collectTypeNames t
  TKeyOf t -> collectTypeNames t
  t | isAtomicNoSubst t -> Set.empty
  t -> withTypeMemo (\_ -> collectTypeNamesNode unit t)

collectTypeNamesGo :: Unit -> Type -> Set.Set String
collectTypeNamesGo u t = case t of
  TNamed _ n [] -> Set.singleton n
  _ | isMemoCompound t -> memoTypeInScope u t collectTypeNamesNode
  _ -> collectTypeNamesNode u t

collectTypeNamesNode :: Unit -> Type -> Set.Set String
collectTypeNamesNode u = case _ of
  TNamed _ n args -> foldl (\acc a -> Set.union acc (collectTypeNamesGo u a.ty)) (Set.singleton n) args
  TInstantiation t args -> foldl (\acc a -> Set.union acc (collectTypeNamesGo u a.ty)) (collectTypeNamesGo u t) args
  TConditional binder c b y n ->
    let inner = Set.union (collectTypeNamesGo u b) (Set.union (collectTypeNamesGo u y) (collectTypeNamesGo u n))
        unmasked = if binder == "" then inner else Set.delete binder inner
    in Set.union (collectTypeNamesGo u c) unmasked
  TInference _ _ b -> collectTypeNamesGo u b
  TMapped m ->
    let inner = Set.delete m.name (Set.union (collectTypeNamesGo u m.rename) (collectTypeNamesGo u m.value))
    in Set.union (collectTypeNamesGo u m.keys) inner
  TTemplate _ ps -> foldl (\acc p -> Set.union acc (collectTypeNamesGo u p.ty)) Set.empty ps
  TSlot _ _ _ _ t -> collectTypeNamesGo u t
  TTuple _ xs -> foldl (\acc x -> Set.union acc (collectTypeNamesGo u x)) Set.empty xs
  TReadonlyArray t -> collectTypeNamesGo u t
  TArray t -> collectTypeNamesGo u t
  TPredicate _ _ _ _ t -> collectTypeNamesGo u t
  TKeyOf t -> collectTypeNamesGo u t
  TIndexed _ t k -> Set.union (collectTypeNamesGo u t) (collectTypeNamesGo u k)
  TUnion ts -> foldl (\acc x -> Set.union acc (collectTypeNamesGo u x)) Set.empty ts
  TIntersection ts -> foldl (\acc x -> Set.union acc (collectTypeNamesGo u x)) Set.empty ts
  TObject fs -> foldl (\acc f -> Set.union acc (collectTypeNamesGo u f.ty)) Set.empty fs
  TFunction ns ps ret ->
    let base = foldl (\acc p -> Set.union acc (collectTypeNamesGo u p.ty)) (collectTypeNamesGo u ret) ps
        withBounds = foldl (\acc p -> Set.union acc (Set.union (collectTypeNamesGo u p.constraint) (collectTypeNamesGo u p.defaultType))) base ns
    in foldl (\acc p -> Set.delete p.name acc) withBounds ns
  _ -> Set.empty

wrapSubstFree :: SubstEnv -> SubstEnv
wrapSubstFree env = case env of
  SubstEmpty -> SubstEmpty
  SubstFree _ _ -> env
  SubstFn _ -> env
  SubstSingle _ v -> SubstFree (collectTypeNames v) env
  SubstInline _ ps v ->
    let base = collectTypeNames v
    in SubstFree (foldl (\acc p -> Set.delete p.name acc) base ps) env
  SubstMap _ m ->
    if Map.isEmpty m then SubstEmpty
    else SubstFree (withTypeMemo (\_ -> foldl (\acc v -> Set.union acc (collectTypeNamesGo unit v)) Set.empty m)) env
  SubstAlias m ->
    if Map.isEmpty m then SubstEmpty
    else
      let values = map (\(AliasArgument t parent _) -> if Map.isEmpty parent then t else materialize parent t) m
      in SubstFree (withTypeMemo (\_ -> foldl (\acc v -> Set.union acc (collectTypeNamesGo unit v)) Set.empty values)) env
  _ -> env

substMentions :: SubstEnv -> String -> Boolean
substMentions env target = case env of
  SubstEmpty -> false
  SubstErase _ -> false
  SubstFree free inner -> Set.member target free && substMentions inner target
  SubstSingle _ v -> mentionsTypeName target v
  SubstInline _ ps v -> not (A.any (\p -> p.name == target) ps) && mentionsTypeName target v
  SubstMap _ m ->
    if Map.isEmpty m then false
    else withTypeMemo (\_ -> Map.any (mentionsTypeNameGo target) m)
  SubstAlias m ->
    if Map.isEmpty m then false
    else Map.any (\(AliasArgument t parent _) ->
      mentionsTypeName target (if Map.isEmpty parent then t else materialize parent t)) m
  SubstMask _ inner -> substMentions inner target
  SubstMaskMany _ inner -> substMentions inner target
  SubstRename ren inner ->
    (not (Map.isEmpty ren) && withTypeMemo (\_ -> Map.any (mentionsTypeNameGo target) ren)) || substMentions inner target
  SubstFn _ -> false

canMatchEnumSubst :: SubstEnv -> Boolean
canMatchEnumSubst = case _ of
  SubstEmpty -> false
  SubstMap hasEnum _ -> hasEnum
  SubstAlias _ -> false
  SubstErase _ -> false
  SubstSingle k _ -> CU.take 6 k == "@enum#"
  SubstInline _ _ _ -> false
  SubstFree _ inner -> canMatchEnumSubst inner
  SubstMask _ inner -> canMatchEnumSubst inner
  SubstMaskMany _ inner -> canMatchEnumSubst inner
  SubstRename _ inner -> canMatchEnumSubst inner
  SubstFn _ -> true

replaceFieldEnvMaybe :: Int -> SubstEnv -> Field -> Maybe Field
replaceFieldEnvMaybe mode env field = case field.kind of
  NamedKey -> map (\ty -> field { ty = ty }) (replaceWithEnvLoop mode env field.ty)
  ReadonlyKey -> map (\ty -> field { ty = ty }) (replaceWithEnvLoop mode env field.ty)
  MethodKey -> map (\ty -> field { ty = ty }) (replaceWithEnvLoop mode env field.ty)
  CallKey -> map (\ty -> field { ty = ty }) (replaceWithEnvLoop mode env field.ty)
  ConstructKey -> map (\ty -> field { ty = ty }) (replaceWithEnvLoop mode env field.ty)
  ClassProperty _ _ info | inferred info.write ->
    map (\ty -> field { ty = ty }) (replaceWithEnvLoop mode env field.ty)
  _ -> mapFieldMaybe (replaceWithEnvLoop mode) env field

replaceArgEnvMaybe :: Int -> SubstEnv -> TypeArg -> Maybe TypeArg
replaceArgEnvMaybe mode env arg = map (\ty -> arg { ty = ty }) (replaceWithEnvLoop mode env arg.ty)

replaceParamEnvMaybe :: Int -> SubstEnv -> Param -> Maybe Param
replaceParamEnvMaybe mode env p = map (\ty -> p { ty = ty }) (replaceWithEnvLoop mode env p.ty)

replaceBoundEnvMaybe :: Int -> SubstEnv -> TypeParam -> Maybe TypeParam
replaceBoundEnvMaybe mode env tp =
  let c' = replaceWithEnvLoop mode env tp.constraint
      d' = replaceWithEnvLoop mode env tp.defaultType
  in case c', d' of
       Nothing, Nothing -> Nothing
       _, _ -> Just (tp { constraint = fromMaybe tp.constraint c', defaultType = fromMaybe tp.defaultType d' })

replacePartEnvMaybe :: Int -> SubstEnv -> { headAt :: Int, ty :: Type, tail :: String } -> Maybe { headAt :: Int, ty :: Type, tail :: String }
replacePartEnvMaybe mode env p = map (\ty -> p { ty = ty }) (replaceWithEnvLoop mode env p.ty)

-- Monomorphic structural-sharing array rewriters keep SubstEnv unboxed/borrowed
-- without polymorphic Value boxing or Func2 indirect dispatch.
rewriteEnvTypes :: Int -> SubstEnv -> Array Type -> Maybe (Array Type)
rewriteEnvTypes mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceWithEnvLoop mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceWithEnvLoop mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvFields :: Int -> SubstEnv -> Array Field -> Maybe (Array Field)
rewriteEnvFields mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceFieldEnvMaybe mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceFieldEnvMaybe mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvArgs :: Int -> SubstEnv -> Array TypeArg -> Maybe (Array TypeArg)
rewriteEnvArgs mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceArgEnvMaybe mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceArgEnvMaybe mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvParams :: Int -> SubstEnv -> Array Param -> Maybe (Array Param)
rewriteEnvParams mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceParamEnvMaybe mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceParamEnvMaybe mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvBounds :: Int -> SubstEnv -> Array TypeParam -> Maybe (Array TypeParam)
rewriteEnvBounds mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceBoundEnvMaybe mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceBoundEnvMaybe mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvParts :: Int -> SubstEnv -> Array { headAt :: Int, ty :: Type, tail :: String } -> Maybe (Array { headAt :: Int, ty :: Type, tail :: String })
rewriteEnvParts mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replacePartEnvMaybe mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replacePartEnvMaybe mode env original)
        in Just (A.mapWithIndex replace values)

isLargeCompound :: Type -> Boolean
isLargeCompound = case _ of
  TObject fs -> A.length fs >= 4
  TUnion ts -> A.length ts >= 4
  TIntersection ts -> A.length ts >= 4
  TFunction ns _ _ -> A.length ns >= 4
  _ -> false

hasGenericFn :: Type -> Boolean
hasGenericFn ty = case ty of
  TFunction ns _ _ | not (A.null ns) -> true
  TFunction [] [] ret -> hasGenericFn ret
  TFunction [] [p] ret -> hasGenericFn p.ty || hasGenericFn ret
  TFunction [] [p1, p2] ret -> hasGenericFn p1.ty || hasGenericFn p2.ty || hasGenericFn ret
  TFunction _ _ _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TObject fs -> not (A.null fs) && reuseTypeFlag 7 ty hasGenericFnWalk
  TUnion [] -> false
  TUnion [a] -> hasGenericFn a
  TUnion [a, b] -> hasGenericFn a || hasGenericFn b
  TUnion _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TIntersection [] -> false
  TIntersection [a] -> hasGenericFn a
  TIntersection [a, b] -> hasGenericFn a || hasGenericFn b
  TIntersection _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TNamed _ _ [] -> false
  TNamed _ _ [a] -> hasGenericFn a.ty
  TNamed _ _ [a, b] -> hasGenericFn a.ty || hasGenericFn b.ty
  TNamed _ _ _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TArray t -> hasGenericFn t
  TReadonlyArray t -> hasGenericFn t
  TTuple _ _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TSlot _ _ _ _ t -> hasGenericFn t
  TConditional _ _ _ _ _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TMapped _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TIndexed _ o k -> hasGenericFn o || hasGenericFn k
  TKeyOf t -> hasGenericFn t
  TInstantiation _ _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TInference _ _ b -> hasGenericFn b
  TTemplate _ _ -> reuseTypeFlag 7 ty hasGenericFnWalk
  TPredicate _ _ _ _ t -> hasGenericFn t
  _ -> false

hasGenericFnWalk :: Type -> Boolean
hasGenericFnWalk = case _ of
  TFunction ns ps ret -> not (A.null ns) || A.any (hasGenericFn <<< _.ty) ps || hasGenericFn ret
  TObject fs -> A.any fieldHasGenericFn fs
  TUnion ts -> A.any hasGenericFn ts
  TIntersection ts -> A.any hasGenericFn ts
  TNamed _ _ args -> A.any (hasGenericFn <<< _.ty) args
  TArray t -> hasGenericFn t
  TReadonlyArray t -> hasGenericFn t
  TTuple _ ts -> A.any hasGenericFn ts
  TSlot _ _ _ _ t -> hasGenericFn t
  TConditional _ p b y n -> hasGenericFn p || hasGenericFn b || hasGenericFn y || hasGenericFn n
  TMapped m -> hasGenericFn m.keys || hasGenericFn m.rename || hasGenericFn m.value
  TIndexed _ o k -> hasGenericFn o || hasGenericFn k
  TKeyOf t -> hasGenericFn t
  TInstantiation t args -> hasGenericFn t || A.any (hasGenericFn <<< _.ty) args
  TInference _ _ b -> hasGenericFn b
  TTemplate _ ps -> A.any (hasGenericFn <<< _.ty) ps
  TPredicate _ _ _ _ t -> hasGenericFn t
  _ -> false
  where
  fieldHasGenericFn f = hasGenericFn f.ty || case f.kind of
    IndexKey _ k -> hasGenericFn k
    ComputedKey _ k -> hasGenericFn k
    ComputedMethod k -> hasGenericFn k
    AccessorKey a -> hasGenericFn a.key || hasGenericFn a.write
    ClassProperty _ _ info -> hasGenericFn info.write
    _ -> false

replaceWithEnv :: SubstEnv -> Type -> Maybe Type
replaceWithEnv SubstEmpty _ = Nothing
replaceWithEnv env ty
  | isLargeCompound ty =
      let env' = if hasGenericFn ty then wrapSubstFree env else env
      in withTypeMemo (\_ -> replaceWithEnvNode (-2) env' ty)
  | otherwise = replaceWithEnvLoop 4 env ty

replaceWithEnvNoCapture :: SubstEnv -> Type -> Maybe Type
replaceWithEnvNoCapture SubstEmpty _ = Nothing
replaceWithEnvNoCapture env ty
  | isLargeCompound ty = withTypeMemo (\_ -> replaceWithEnvNode (-2) env ty)
  | otherwise = replaceWithEnvLoop 4 env ty

replaceWithEnvMemoNode :: SubstEnv -> Type -> Maybe Type
replaceWithEnvMemoNode env ty = replaceWithEnvNode 0 env ty

replaceWithEnvMemoShallow :: SubstEnv -> Type -> Maybe Type
replaceWithEnvMemoShallow env ty = replaceWithEnvNode (-1) env ty

isAtomicNoSubst :: Type -> Boolean
isAtomicNoSubst = case _ of
  TString -> true
  TNumber -> true
  TBoolean -> true
  TVoid -> true
  TUndefined -> true
  TNull -> true
  TAny -> true
  TUnknown -> true
  TNever -> true
  TSymbol -> true
  TBigInt -> true
  TInfer -> true
  TLiteral _ _ -> true
  TUnique _ _ -> true
  TNonPrimitive -> true
  TNonNullUnknown -> true
  TTupleOverflow -> true
  _ -> false

isDeepMemoCompound :: Type -> Boolean
isDeepMemoCompound = case _ of
  TObject fs -> A.length fs >= 4
  TUnion ts -> A.length ts >= 4
  TIntersection ts -> A.length ts >= 4
  TMapped _ -> true
  TConditional _ _ _ _ _ -> true
  _ -> false

isMemoCompound :: Type -> Boolean
isMemoCompound = case _ of
  TObject fs -> A.length fs >= 4
  TFunction [] [] ret -> isCompoundType ret
  TFunction [] [p] ret -> isCompoundType p.ty || isCompoundType ret
  TFunction _ _ _ -> true
  TIntersection [a, b] -> isCompoundType a || isCompoundType b
  TIntersection ts -> A.length ts >= 4
  TUnion [a, b] -> isCompoundType a || isCompoundType b
  TUnion ts -> A.length ts >= 4
  TInstantiation _ _ -> true
  TMapped _ -> true
  TConditional _ _ _ _ _ -> true
  TTuple _ xs -> A.length xs >= 4
  TNamed _ _ [a] -> isCompoundType a.ty
  TNamed _ _ args -> A.length args >= 2
  _ -> false

-- mode < 0: inside active withTypeMemo frame at shallow depth (memoize only
-- large/recursive compounds, step toward 0 for children).
-- mode == 0: inside active withTypeMemo frame (memoize all compound nodes).
-- mode == 1: depth threshold reached; open a scoped memo frame on compound nodes.
-- mode > 1: shallow fast path with zero TLS/HashMap overhead.
replaceWithEnvLoop :: Int -> SubstEnv -> Type -> Maybe Type
replaceWithEnvLoop _ SubstEmpty _ = Nothing
replaceWithEnvLoop mode env ty
  | isAtomicNoSubst ty = Nothing
  | mode < 0 =
      if isDeepMemoCompound ty then memoTypeInScope env ty replaceWithEnvMemoShallow
      else replaceWithEnvNode (mode + 1) env ty
  | mode == 0 =
      if isMemoCompound ty then memoTypeInScope env ty replaceWithEnvMemoNode
      else replaceWithEnvNode 0 env ty
  | mode == 1 && isMemoCompound ty =
      withTypeMemo (\_ -> replaceWithEnvNode 0 env ty)
  | otherwise = replaceWithEnvNode (max 1 (mode - 1)) env ty

replaceWithEnvNode :: Int -> SubstEnv -> Type -> Maybe Type
replaceWithEnvNode _ SubstEmpty _ = Nothing
replaceWithEnvNode mode env ty = case ty of
  TNamed at name args ->
    let -- A lexical rename can target a generic alias. Its arguments
        -- still belong to the surrounding substitution.
        finishHit = case _ of
          TNamed _ owner [] | not (A.null args) ->
            Just (TNamed at owner (fromMaybe args (rewriteEnvArgs mode env args)))
          result -> Just result
        finishMiss =
          if A.null args then Nothing
          else map (TNamed at name) (rewriteEnvArgs mode env args)
    in case env of
      SubstMap _ table -> case Map.lookup name table of
        Just result -> finishHit result
        Nothing -> finishMiss
      SubstFree _ (SubstMap _ table) -> case Map.lookup name table of
        Just result -> finishHit result
        Nothing -> finishMiss
      SubstSingle k v ->
        if name == k then finishHit v else finishMiss
      SubstFree _ (SubstSingle k v) ->
        if name == k then finishHit v else finishMiss
      SubstAlias aMap -> case Map.lookup name aMap of
        Just (AliasArgument t parent _) -> finishHit (materialize parent t)
        Nothing -> finishMiss
      SubstFree _ (SubstAlias aMap) -> case Map.lookup name aMap of
        Just (AliasArgument t parent _) -> finishHit (materialize parent t)
        Nothing -> finishMiss
      SubstErase s ->
        if Set.member name s then Just TAny
        else finishMiss
      SubstInline k params body ->
        if name == k then
          let args' = if A.null args then args else fromMaybe args (rewriteEnvArgs mode env args)
          in Just (if A.null params then body else substitute (instantiate params (map _.ty args')) body)
        else finishMiss
      _ -> case lookupInline env name of
        Just { params, body } ->
          let args' = if A.null args then args else fromMaybe args (rewriteEnvArgs mode env args)
          in Just (if A.null params then body else substitute (instantiate params (map _.ty args')) body)
        Nothing -> case lookupSubst env name of
          Just result -> finishHit result
          Nothing -> finishMiss
  TEnumMember owner key info base ->
    if not (canMatchEnumSubst env) then Nothing
    else case lookupSubst env (enumCaptureKey owner) of
      Just (TNamed _ saved []) -> Just (TEnumMember saved key info base)
      _ -> Nothing
  TQuery at owner path ->
    if not (canMatchEnumSubst env) then Nothing
    else case lookupSubst env (enumCaptureKey owner) of
      Just (TNamed _ saved []) -> Just (TQuery at saved path)
      _ -> Nothing
  TInstantiation target args ->
    let t' = replaceWithEnvLoop mode env target
        a' = if A.null args then Nothing else rewriteEnvArgs mode env args
    in case t', a' of
         Nothing, Nothing -> Nothing
         _, _ -> Just (TInstantiation (fromMaybe target t') (fromMaybe args a'))
  TConditional binder check bound yes no ->
    let name = case check of
          TNamed _ n [] | binder == "", isJust (lookupSubst env n) -> n
          _ -> binder
        outerMaskedM = if name /= "" then maskSubstOneMaybe name env else Nothing
        outerMasked = isJust outerMaskedM
        outerEnv = fromMaybe env outerMaskedM
        outerMode = if outerMasked then 4 else mode
        infBounds = if hasInference bound then inferences bound else []
        scopedMasked = not (A.null infBounds) && A.any (\p -> substHasKey p.name outerEnv) infBounds
        scopedEnv = if scopedMasked then maskSubstMany infBounds outerEnv else outerEnv
        scopedMode = if outerMasked || scopedMasked then 4 else mode
        c' = replaceWithEnvLoop mode env check
        b' = replaceWithEnvLoop outerMode outerEnv bound
        y' = replaceWithEnvLoop scopedMode scopedEnv yes
        n' = replaceWithEnvLoop outerMode outerEnv no
    in if name == binder && isNothing c' && isNothing b' && isNothing y' && isNothing n' then Nothing
       else Just (TConditional name (fromMaybe check c') (fromMaybe bound b') (fromMaybe yes y') (fromMaybe no n'))
  TInference at n bound -> map (TInference at n) (replaceWithEnvLoop mode env bound)
  TMapped m ->
    let maskedM = maskSubstOneMaybe m.name env
        innerEnv = fromMaybe env maskedM
        innerMode = if isJust maskedM then 4 else mode
        k' = replaceWithEnvLoop mode env m.keys
        r' = replaceWithEnvLoop innerMode innerEnv m.rename
        v' = replaceWithEnvLoop innerMode innerEnv m.value
    in case k', r', v' of
         Nothing, Nothing, Nothing -> Nothing
         _, _, _ -> Just (TMapped (m { keys = fromMaybe m.keys k', rename = fromMaybe m.rename r', value = fromMaybe m.value v' }))
  TTemplate h ps -> if A.null ps then Nothing else map (TTemplate h) (rewriteEnvParts mode env ps)
  TSlot at n o r t -> map (TSlot at n o r) (replaceWithEnvLoop mode env t)
  TTuple ro xs -> if A.null xs then Nothing else map (TTuple ro) (rewriteEnvTypes mode env xs)
  TReadonlyArray t -> map TReadonlyArray (replaceWithEnvLoop mode env t)
  TArray element -> map TArray (replaceWithEnvLoop mode env element)
  TPredicate at name i assertion t -> map (TPredicate at name i assertion) (replaceWithEnvLoop mode env t)
  TKeyOf t -> map TKeyOf (replaceWithEnvLoop mode env t)
  TIndexed at t key ->
    case replaceWithEnvLoop mode env t, replaceWithEnvLoop mode env key of
      Nothing, Nothing -> Nothing
      t', k' ->
        let nextOwner = fromMaybe t t'
            nextKey = fromMaybe key k'
            isDynamicField f = case f.kind of
              ComputedKey _ _ -> true
              ComputedMethod _ -> true
              IndexKey _ _ -> true
              _ -> false
        in case t, nextOwner, nextKey of
          TNamed _ _ [], obj@(TObject fs), TLiteral raw TString
            | not (A.any isDynamicField fs)
            , isNothing (readFieldObj obj (unquote raw) fs)
            , isNothing (Library.member nextOwner (unquote raw)) -> Just TUnknown
          _, _, _ -> Just (TIndexed at nextOwner nextKey)
  TUnion ts -> if A.null ts then Nothing else map union (rewriteEnvTypes mode env ts)
  TIntersection ts -> if A.null ts then Nothing else map TIntersection (rewriteEnvTypes mode env ts)
  TObject fs -> if A.null fs then Nothing else map TObject (rewriteEnvFields mode env fs)
  TFunction names ps result ->
    let isUnmasked = A.null names
        didMask = not isUnmasked && A.any (\p -> substHasKey p.name env) names
        findEnv = if not didMask then env else maskSubstMany names env
        captured = not isUnmasked && case findEnv of
          SubstEmpty -> false
          _ -> A.any (\p -> substMentions findEnv p.name) names
    in if captured then
         let pickFresh base =
               let go cand =
                     if substMentions findEnv cand || A.any (\q -> q.name == cand) names
                     then go (cand <> "'") else cand
               in go base
             step acc p =
               if substMentions findEnv p.name then
                 let fresh = pickFresh ("#alpha#" <> p.name <> "#" <> show p.at)
                 in { ps: A.snoc acc.ps (p { name = fresh }), ren: Map.insert p.name (TNamed (-1) fresh []) acc.ren }
               else { ps: A.snoc acc.ps p, ren: acc.ren }
             renamed = foldl step { ps: [], ren: Map.empty } names
             bodyEnv = SubstRename renamed.ren findEnv
             ns' = fromMaybe renamed.ps (rewriteEnvBounds 4 bodyEnv renamed.ps)
             ps' = fromMaybe ps (rewriteEnvParams 4 bodyEnv ps)
             r' = fromMaybe result (replaceWithEnvLoop 4 bodyEnv result)
         in Just (TFunction ns' ps' r')
       else
         let innerMode = if didMask then 4 else mode
             ns' = if isUnmasked then Nothing else rewriteEnvBounds innerMode findEnv names
             ps' = if A.null ps then Nothing else rewriteEnvParams innerMode findEnv ps
             r' = replaceWithEnvLoop innerMode findEnv result
         in case ns', ps', r' of
              Nothing, Nothing, Nothing -> Nothing
              _, _, _ -> Just (TFunction (fromMaybe names ns') (fromMaybe ps ps') (fromMaybe result r'))
  _ -> Nothing

replaceParamsMaybe :: (String -> Maybe Type) -> Type -> Maybe Type
replaceParamsMaybe lookupArg = replaceWithEnv (SubstFn lookupArg)

replaceParams :: (String -> Maybe Type) -> Type -> Type
replaceParams lookupArg ty = fromMaybe ty (replaceWithEnv (SubstFn lookupArg) ty)

instantiate :: Array TypeParam -> Array Type -> Substitution
instantiate [] _ = Map.empty
instantiate [p] [arg] = Map.singleton p.name arg
instantiate params args =
  let nParams = A.length params
      nArgs = A.length args
      go i table
        | i >= nParams = table
        | otherwise = case A.index params i of
            Nothing -> table
            Just p
              | i < nArgs, Just arg <- A.index args i ->
                  go (i + 1) (Map.insert p.name arg table)
              | Map.member p.name table || inferred p.defaultType ->
                  go (i + 1) table
              | otherwise ->
                  go (i + 1) (Map.insert p.name (substitute table p.defaultType) table)
  in go 0 Map.empty

-- Union and intersection membership are idempotent. Walk each closed alias
-- once per flat component, including shared subgraphs. Do not distribute
-- across operators or collapse distinct generic specializations.
components :: Definitions -> Boolean -> Array Type -> Array Type
components defs isUnion ts = fromMaybe ts (componentsMaybe defs isUnion ts)

componentsMaybe :: Definitions -> Boolean -> Array Type -> Maybe (Array Type)
componentsMaybe defs isUnion ts =
  if not (if n <= 6 then needsFlattenSmall 0 else needsFlatten 0 Set.empty) then Nothing
  else Just $ ST.run do
    out <- STA.new
    let visit seen t = case t of
          TUnion ys | isUnion -> visitArr seen ys 0 (A.length ys)
          TIntersection ys | not isUnion -> visitArr seen ys 0 (A.length ys)
          TNamed _ name []
            | Set.member name seen -> pure seen
            | otherwise ->
                let next = Set.insert name seen
                in case lookupDef name defs of
                  Just (AliasBody [] (TUnion ys) _ _ _) | isUnion -> visitArr next ys 0 (A.length ys)
                  Just (AliasBody [] (TIntersection ys) _ _ _) | not isUnion -> visitArr next ys 0 (A.length ys)
                  _ -> do
                    _ <- STA.push t out
                    pure next
          _ -> do
            _ <- STA.push t out
            pure seen
        visitArr seen arr i lim
          | i >= lim = pure seen
          | otherwise = case A.index arr i of
              Nothing -> pure seen
              Just x -> do
                s' <- visit seen x
                visitArr s' arr (i + 1) lim
    _ <- visitArr Set.empty ts 0 (A.length ts)
    STA.unsafeFreeze out
  where
  n = A.length ts
  isAliasMatch name = case lookupDef name defs of
    Just (AliasBody [] (TUnion _) _ _ _) | isUnion -> true
    Just (AliasBody [] (TIntersection _) _ _ _) | not isUnion -> true
    _ -> false
  seenBefore name j
    | j < 0 = false
    | otherwise = case A.index ts j of
        Just (TNamed _ prev []) | prev == name -> true
        _ -> seenBefore name (j - 1)
  needsFlattenSmall i
    | i >= n = false
    | otherwise = case A.index ts i of
        Nothing -> false
        Just (TUnion _) | isUnion -> true
        Just (TIntersection _) | not isUnion -> true
        Just (TNamed _ name []) ->
          seenBefore name (i - 1) || isAliasMatch name || needsFlattenSmall (i + 1)
        _ -> needsFlattenSmall (i + 1)
  needsFlatten i seen
    | i >= n = false
    | otherwise = case A.index ts i of
        Nothing -> false
        Just (TUnion _) | isUnion -> true
        Just (TIntersection _) | not isUnion -> true
        Just (TNamed _ name []) ->
          Set.member name seen || isAliasMatch name || needsFlatten (i + 1) (Set.insert name seen)
        _ -> needsFlatten (i + 1) seen

-- An argument belongs to the caller's scope and declaration path. Following
-- it leaves the callee, so Id<Id<number>> does not recurse into Id's body.
-- Keeping the syntax unexpanded also lets us stop growing declaration cycles
-- such as Grow<T> = Grow<T | T> before constructing larger arguments.
data AliasArgument = AliasArgument Type (Map.Map String AliasArgument) (Array String)
type AliasArguments = Map.Map String AliasArgument

bindAliasArguments :: AliasArguments -> Array String -> Array TypeParam -> Array TypeArg -> AliasArguments
bindAliasArguments _ _ [] _ = Map.empty
bindAliasArguments env path [p] [arg] = Map.singleton p.name (AliasArgument arg.ty env path)
bindAliasArguments env path params args =
  let nParams = A.length params
      nArgs = A.length args
      go i table
        | i >= nParams = table
        | otherwise = case A.index params i of
            Nothing -> table
            Just p
              | i < nArgs, Just arg <- A.index args i ->
                  go (i + 1) (Map.insert p.name (AliasArgument arg.ty env path) table)
              | not (inferred p.defaultType) ->
                  go (i + 1) (Map.insert p.name (AliasArgument p.defaultType table path) table)
              | otherwise -> go (i + 1) table
  in go 0 Map.empty

-- Instantiation expressions select matching call and construct signatures,
-- retaining ordinary static properties. Substitute after removing the
-- signature's own binder, never through an unrelated nested binder.
specialize :: (Type -> Type) -> Type -> Array TypeArg -> { ty :: Type, candidates :: Array (Array TypeParam) }
specialize expand owner args =
  let signature = case _ of
        TFunction names ps ret | A.length args >= minimumArity names && A.length args <= A.length names ->
          let subst = instantiate names (map _.ty args)
          in Just { ty: substitute subst (TFunction [] ps ret), names }
        _ -> Nothing
      field f
        | not (isCall f || isConstruct f) = Just { field: f, candidates: [] }
        | otherwise = map (\s -> { field: f { ty = s.ty }, candidates: [s.names] }) (signature f.ty)
  in case expand owner of
    TObject fs ->
      let choices = A.mapMaybe field fs
      in { ty: TObject (map _.field choices), candidates: A.concatMap _.candidates choices }
    TUnion ts ->
      let hasSig d u
            | d >= 8 = false
            | otherwise = case expand u of
                TFunction _ _ _ -> true
                TObject fs -> A.any (\f -> isCall f || isConstruct f) fs
                TIntersection ps -> A.any (hasSig (d + 1)) ps
                TUnion ps -> A.any (hasSig (d + 1)) ps
                _ -> false
          step acc t =
            if not (hasSig 0 t) then acc { types = A.snoc acc.types t }
            else
              let r = specialize expand t args
              in if A.null r.candidates then acc { failed = true }
                 else { types: A.snoc acc.types r.ty, candidates: acc.candidates <> r.candidates, failed: acc.failed }
          res = foldl step { types: [], candidates: [], failed: false } ts
      in if res.failed || A.null res.candidates then { ty: TAny, candidates: [] }
         else { ty: union res.types, candidates: res.candidates }
    TIntersection ts ->
      let parts = map (\t ->
            let r = specialize expand t args
            in if A.null r.candidates then { ty: t, candidates: [] } else r) ts
          cands = A.concatMap _.candidates parts
      in if A.null cands then { ty: TAny, candidates: [] }
         else { ty: TIntersection (map _.ty parts), candidates: cands }
    resolved -> case signature resolved of
      Just s -> { ty: s.ty, candidates: [s.names] }
      Nothing -> { ty: TAny, candidates: [] }

-- Type queries use the value namespace, even when a type has the same
-- spelling. Hidden bindings remain inaccessible to ordinary type names.
queryKey :: String -> String
queryKey root = (if CU.take 1 root == "#" then "#typeof#" else "@typeof#") <> root

queryTarget :: Definitions -> (Type -> Type) -> Int -> String -> Array String -> { ty :: Type, errors :: Array Diagnostic }
queryTarget = qualifiedValue true

-- A type query can name a single type-only export without making
-- that property visible on the runtime namespace object.
qualifiedValue :: Boolean -> Definitions -> (Type -> Type) -> Int -> String -> Array String -> { ty :: Type, errors :: Array Diagnostic }
qualifiedValue query defs expand at root path =
  let read pos ty parts = case A.uncons parts of
        Nothing -> { ty, errors: [] }
        Just { head, tail } ->
          let owner = expand ty
              absent t = case expand t of
                TNull -> true
                TUndefined -> true
                _ -> false
          in case owner of
            TUnion choices | query && A.any absent choices ->
              let nil = A.any (case _ of
                    TNull -> true
                    _ -> false) choices
                  undef = A.any (case _ of
                    TUndefined -> true
                    _ -> false) choices
                  what = if nil && undef then "'null' or 'undefined'" else if nil then "'null'" else "'undefined'"
                  code = if nil && undef then 2533 else if nil then 2531 else 2532
                  next = read pos (union (A.filter (not <<< absent) choices)) parts
              in next { errors = A.cons (diagnostic at code ("Object is possibly " <> what <> ".")) next.errors }
            _ -> case project expand owner (TLiteral (show head) TString) of
              Just child -> read (pos + 2) child tail
              Nothing ->
                let hidden prefix = lookupDef (prefix <> root <> "." <> head) defs
                    missing _ = { ty: TAny, errors: [diagnostic pos 2339 ("Property '" <> head <> "' does not exist on type '" <> describeType owner <> "'.")] }
                in if not query || pos /= at + 2 then missing unit else case hidden "@exportOnly#", hidden "@importOnly#" of
                  Just (AliasBody _ child _ _ _), _ | not (inferred child) -> read (pos + 2) child tail
                  _, Just (AliasBody _ child _ _ _) | not (inferred child) -> read (pos + 2) child tail
                  _, _ -> missing unit
      value = case lookupDef (queryKey root) defs of
        Just (AliasBody _ ty _ _ _) -> Just ty
        _ | root == "undefined" -> Just TUndefined
          | root == "Infinity" || root == "NaN" -> Just TNumber
          | otherwise -> Library.global root
  in case value of
    Just t -> read (at + 2) t path
    Nothing | memberDef ("@namespace#" <> root) defs ->
      { ty: TAny, errors: [diagnostic at 2708 ("Cannot use namespace '" <> root <> "' as a value.")] }
    -- Anonymous default classes have a synthetic type facet, too.
    Nothing | root /= "default" && memberDef root defs ->
      { ty: TAny, errors: [diagnostic at 2693 ("'" <> root <> "' only refers to a type, but is being used as a value here.")] }
    _ -> { ty: TAny, errors: [unknownName at root] }

hasQueryType :: Type -> Boolean
hasQueryType ty = case ty of
  TQuery _ _ _ -> true
  TNamed _ _ [] -> false
  TNamed _ _ [a] -> hasQueryType a.ty
  TNamed _ _ [a, b] -> hasQueryType a.ty || hasQueryType b.ty
  TNamed _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TInstantiation _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TInference _ _ b -> hasQueryType b
  TMapped _ -> reuseTypeFlag 5 ty hasQueryWalk
  TKeyOf t -> hasQueryType t
  TIndexed _ o k -> hasQueryType o || hasQueryType k
  TTemplate _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TSlot _ _ _ _ t -> hasQueryType t
  TTuple _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TReadonlyArray t -> hasQueryType t
  TArray t -> hasQueryType t
  TUnion [] -> false
  TUnion [a] -> hasQueryType a
  TUnion [a, b] -> hasQueryType a || hasQueryType b
  TUnion _ -> reuseTypeFlag 5 ty hasQueryWalk
  TIntersection [] -> false
  TIntersection [a] -> hasQueryType a
  TIntersection [a, b] -> hasQueryType a || hasQueryType b
  TIntersection _ -> reuseTypeFlag 5 ty hasQueryWalk
  TObject fs -> not (A.null fs) && reuseTypeFlag 5 ty hasQueryWalk
  TFunction [] [] ret -> hasQueryType ret
  TFunction [] [p] ret -> hasQueryType p.ty || hasQueryType ret
  TFunction [] [p1, p2] ret -> hasQueryType p1.ty || hasQueryType p2.ty || hasQueryType ret
  TFunction _ _ _ -> reuseTypeFlag 5 ty hasQueryWalk
  TPredicate _ _ _ _ t -> hasQueryType t
  _ -> false

hasQueryWalk :: Type -> Boolean
hasQueryWalk = case _ of
  TQuery _ _ _ -> true
  TNamed _ _ args -> A.any (hasQueryType <<< _.ty) args
  TInstantiation t args -> hasQueryType t || A.any (hasQueryType <<< _.ty) args
  TConditional _ p b y n -> hasQueryType p || hasQueryType b || hasQueryType y || hasQueryType n
  TInference _ _ b -> hasQueryType b
  TMapped m -> hasQueryType m.keys || hasQueryType m.rename || hasQueryType m.value
  TKeyOf t -> hasQueryType t
  TIndexed _ b k -> hasQueryType b || hasQueryType k
  TTemplate _ ps -> A.any (hasQueryType <<< _.ty) ps
  TSlot _ _ _ _ t -> hasQueryType t
  TTuple _ ts -> A.any hasQueryType ts
  TReadonlyArray t -> hasQueryType t
  TArray t -> hasQueryType t
  TUnion ts -> A.any hasQueryType ts
  TIntersection ts -> A.any hasQueryType ts
  TObject fs -> A.any fieldHasQuery fs
  TFunction ps params ret ->
    A.any (\p -> hasQueryType p.constraint || hasQueryType p.defaultType) ps
      || A.any (hasQueryType <<< _.ty) params || hasQueryType ret
  TPredicate _ _ _ _ t -> hasQueryType t
  _ -> false
  where
  fieldHasQuery f = hasQueryType f.ty || case f.kind of
    IndexKey _ k -> hasQueryType k
    ComputedKey _ k -> hasQueryType k
    ComputedMethod k -> hasQueryType k
    AccessorKey a -> hasQueryType a.key || hasQueryType a.write
    ClassProperty _ _ info -> hasQueryType info.write
    _ -> false

-- Close a query over a local value before its type leaves the scope.
-- Keep generic parameters and projections symbolic until instantiation.
captureQueries :: (String -> Maybe Type) -> Type -> Type
captureQueries lookup ty =
  if not (hasQueryType ty) then ty
  else captureQueriesCore lookup ty

captureQueriesCore :: (String -> Maybe Type) -> Type -> Type
captureQueriesCore lookup ty =
  let sub t = if not (hasQueryType t) then t else captureQueriesCore lookup t
  in case ty of
    TInstantiation target args -> TInstantiation (sub target) (map (\arg -> arg { ty = sub arg.ty }) args)
    TQuery at name parts -> case lookup name of
      Nothing -> ty
      Just value ->
        let projectKey acc k = TIndexed at acc (TLiteral (show k) TString)
        in foldl projectKey value parts
    TNamed at n args -> TNamed at n (map (\a -> a { ty = sub a.ty }) args)
    TConditional n check bound yes no -> TConditional n (sub check) (sub bound) (sub yes) (sub no)
    TInference at n bound -> TInference at n (sub bound)
    TMapped m -> TMapped (m { keys = sub m.keys, rename = sub m.rename, value = sub m.value })
    TTemplate h ps -> TTemplate h (map (\p -> p { ty = sub p.ty }) ps)
    TSlot at n o r t -> TSlot at n o r (sub t)
    TTuple ro xs -> TTuple ro (map sub xs)
    TReadonlyArray t -> TReadonlyArray (sub t)
    TArray t -> TArray (sub t)
    TPredicate at name i assertion t -> TPredicate at name i assertion (sub t)
    TKeyOf t -> TKeyOf (sub t)
    TIndexed at t key -> TIndexed at (sub t) (sub key)
    TUnion ts -> TUnion (map sub ts)
    TIntersection ts -> TIntersection (map sub ts)
    TObject fs -> TObject (map (mapField sub) fs)
    TFunction names ps result ->
      let inner n = case A.find (\p -> p.name == n) ps of
            Just p -> Just (optional p.optional p.ty)
            Nothing -> lookup n
          close = captureQueries inner
      in TFunction (map (mapBound close) names) (map (\p -> p { ty = close p.ty }) ps) (close result)
    _ -> ty

-- Model the finite keys of a mapped Record as actual required properties.
-- Broad keys produce index signatures, so normal index checking still applies.
recordType :: (Type -> Type) -> Type -> Type -> Type
recordType expand keys value =
  let field kind name numeric = { at: -1, kind, name, numeric, ty: value, optional: false }
      fields depth ty
        | depth > 64 = []
        | otherwise = case expand ty of
            TLiteral literal TString -> [field NamedKey (unquote literal) false]
            TLiteral literal TNumber -> [field NamedKey literal true]
            q@(TUnique _ _) -> [field (ComputedKey false q) (render q) false]
            TEnumMember _ _ { literal: Just raw } base -> fields (depth + 1) (TLiteral raw base)
            TEnumMember _ _ { literal: Nothing } base -> fields (depth + 1) base
            TUnion choices -> A.nubByEq sameField (A.concatMap (fields (depth + 1)) choices)
            TNever -> []
            TAny -> [field (IndexKey false TString) "key" false]
            key -> [field (IndexKey false key) "key" false]
  in TObject (fields 0 keys)

-- Parameters scoped to a generic signature cannot escape into a
-- projection. Resolve dependent bounds across forward references too,
-- replacing any remaining cyclic references with unknown.
signatureBounds :: Array TypeParam -> Substitution
signatureBounds ps
  | A.null ps = Map.empty
  | otherwise =
      let initial = foldl (\m p -> Map.insert p.name (if inferred p.constraint then TUnknown else p.constraint) m) Map.empty ps
          step table = foldl (\acc p ->
            if inferred p.constraint then Map.insert p.name TUnknown acc
            else Map.insert p.name (substitute (Map.delete p.name table) p.constraint) acc) Map.empty ps
          iterate n table
            | n <= 0 = table
            | otherwise = iterate (n - 1) (step table)
          resolved = iterate (min (A.length ps) 6) initial
          scrub = foldl (\m p -> Map.insert p.name TUnknown m) Map.empty ps
      in map (substitute scrub) resolved

-- Conditional inference uses the last available overload. Uninstantiated
-- type parameters contribute their upper bound, or unknown if unbounded.
functionResult :: (Type -> Type) -> Type -> Maybe Type
functionResult = signatureResult false false

instanceResult :: (Type -> Type) -> Type -> Maybe Type
instanceResult = signatureResult true false

-- Call and construct signatures have separate overload lists. A plain
-- function cannot supply the construct signature required by InstanceType.
signatureResult :: Boolean -> Boolean -> (Type -> Type) -> Type -> Maybe Type
signatureResult construct arguments expand = go 0 false
  where
  publicConstructor f = case f.kind of
    ClassConstructor info -> info.access == "public"
    AbstractClass info _ -> info.access == "public"
    _ -> isConstruct f
  go depth signature t
    | depth >= 64 = Nothing
    | otherwise = case expand t of
        TFunction names params result | signature || not construct ->
          let projected = if arguments then parameterTuple (runtimeParameters params) else returnValue result
          in Just (substitute (signatureBounds names) projected)
        TObject fields -> case A.last (A.filter (if construct then publicConstructor else isCall) fields) of
          Just field -> go (depth + 1) true field.ty
          Nothing -> Nothing
        TIntersection parts -> A.last (A.mapMaybe (go (depth + 1) signature) parts)
        TUnion parts ->
          let results = A.mapMaybe (go (depth + 1) signature) parts
          in if A.length results == A.length parts then Just (union results) else Nothing
        TNever -> Just TNever
        other | isAny other -> Just (if arguments then TArray TUnknown else TAny)
        _ -> Nothing

selectFields :: (Type -> Type) -> Boolean -> Type -> Type -> Type
selectFields expand keep obj key = case obj of
  TObject fs ->
    if A.null fs then TObject []
    else
      let emptySpec = { any: false, str: false, num: false, names: Set.empty }
          collect depth acc t
            | depth > 64 || acc.any = acc
            | otherwise = case t of
                TLiteral raw _ -> acc { names = Set.insert (unquote raw) acc.names }
                TString -> acc { str = true }
                TNumber -> acc { num = true }
                TAny -> acc { any = true }
                TNever -> acc
                TUnion keys -> foldl (collect (depth + 1)) acc keys
                _ -> case expand t of
                  TUnion keys -> foldl (collect (depth + 1)) acc keys
                  TLiteral raw _ -> acc { names = Set.insert (unquote raw) acc.names }
                  TString -> acc { str = true }
                  TNumber -> acc { num = true }
                  TAny -> acc { any = true }
                  _ -> acc
          spec = collect 0 emptySpec key
          matches f =
            spec.any
              || (spec.str && not f.numeric)
              || (spec.num && f.numeric)
              || Set.member f.name spec.names
      in TObject (A.filter (\f -> matches f == keep) fs)
  TTuple { readonly: ro } _ | keep ->
      let literalKeys depth t
            | depth > 64 = Nothing
            | otherwise = case expand t of
                TLiteral raw base -> Just [{ raw, base }]
                TUnion ks -> map A.concat (A.foldM (\acc k -> map (\r -> A.snoc acc r) (literalKeys (depth + 1) k)) [] ks)
                TNever -> Just []
                _ -> Nothing
          toField { raw, base } =
            let name = unquote raw
                numeric = case base of
                  TNumber -> true
                  _ -> false
                k = TLiteral raw base
            in map (\ty -> { at: -1, name, numeric, kind: if ro then ReadonlyKey else NamedKey, optional: false, ty }) (project expand obj k)
      in case literalKeys 0 key of
        Just ks -> TObject (A.mapMaybe toField ks)
        Nothing -> TAny
  TUnion arms | keep && not (A.null arms) ->
      let literalKeys depth t
            | depth > 64 = Nothing
            | otherwise = case expand t of
                TLiteral raw base -> Just [{ raw, base }]
                TUnion ks -> map A.concat (A.foldM (\acc k -> map (\r -> A.snoc acc r) (literalKeys (depth + 1) k)) [] ks)
                TNever -> Just []
                _ -> Nothing
          expandedArms = map expand arms
          findArmField d name a
            | d >= 16 = Nothing
            | otherwise = case expand a of
                obj@(TObject fs) -> readFieldObj obj name fs
                TIntersection ps ->
                  let found = A.mapMaybe (findArmField (d + 1) name) ps
                  in case A.head found of
                       Nothing -> Nothing
                       Just firstF -> Just (firstF
                         { optional = A.all _.optional found
                         , kind = if A.all isReadonly found then ReadonlyKey else NamedKey
                         , ty = intersectTypes (map _.ty found) })
                TUnion ps ->
                  let found = A.mapMaybe (findArmField (d + 1) name) ps
                  in if not (A.null ps) && A.length found == A.length ps then
                       case A.head found of
                         Nothing -> Nothing
                         Just firstF -> Just (firstF
                           { optional = A.any _.optional found
                           , kind = if A.all isReadonly found then ReadonlyKey else NamedKey
                           , ty = union (map _.ty found) })
                     else Nothing
                _ -> Nothing
          toField { raw, base } =
            let name = unquote raw
                numeric = case base of
                  TNumber -> true
                  _ -> false
                k = TLiteral raw base
                armInfo a = case findArmField 0 name a of
                  Just f -> Just { ty: f.ty, opt: f.optional, ro: isReadonly f }
                  Nothing -> map (\ty -> { ty, opt: false, ro: false }) (project expand a k)
                infos = A.mapMaybe armInfo expandedArms
            in if A.length infos == A.length expandedArms
               then let isOpt = A.any _.opt infos
                        isRo = A.all _.ro infos
                        valTy = union (map (\i -> if isOpt then i.ty else optional i.opt i.ty) infos)
                    in Just { at: -1, name, numeric, kind: if isRo then ReadonlyKey else NamedKey, optional: isOpt, ty: valTy }
               else Nothing
      in case literalKeys 0 key of
        Just ks ->
          let built = A.mapMaybe toField ks
          in if A.length built == A.length ks then TObject built else TAny
        Nothing -> TAny
  _ -> TAny

-- Only an explicit void constituent permits omission. A union with
-- unknown or any loses that constituent, even if hidden behind an alias.
-- Keep these distinctions without expanding a product of unions.
data ArgumentKind = NoValues | AnyValue | UnknownValue | IncludesVoid | RequiredValue

unionKind :: ArgumentKind -> ArgumentKind -> ArgumentKind
unionKind AnyValue _ = AnyValue
unionKind _ AnyValue = AnyValue
unionKind UnknownValue _ = UnknownValue
unionKind _ UnknownValue = UnknownValue
unionKind IncludesVoid _ = IncludesVoid
unionKind _ IncludesVoid = IncludesVoid
unionKind NoValues x = x
unionKind x _ = x

intersectionKind :: ArgumentKind -> ArgumentKind -> ArgumentKind
intersectionKind NoValues _ = NoValues
intersectionKind _ NoValues = NoValues
intersectionKind AnyValue _ = AnyValue
intersectionKind _ AnyValue = AnyValue
intersectionKind UnknownValue x = x
intersectionKind x UnknownValue = x
intersectionKind IncludesVoid IncludesVoid = IncludesVoid
intersectionKind _ _ = RequiredValue

minimumArgumentsWith :: (Definitions -> Type -> Type) -> Definitions -> Array Param -> Int
minimumArgumentsWith resolve defs ps = trim (required ps)
  where
  classify depth t
    | depth >= 64 = RequiredValue
    | otherwise = case t of
        TVoid -> IncludesVoid
        TAny -> AnyValue
        TUnknown -> UnknownValue
        TNever -> NoValues
        TUnion xs -> foldl (\acc x -> unionKind acc (classify (depth + 1) x)) NoValues xs
        TIntersection xs -> foldl (\acc x -> intersectionKind acc (classify (depth + 1) x)) UnknownValue xs
        TNamed _ name _ | Just (AliasBody _ _ _ _ _) <- lookupDef name defs ->
          classify (depth + 1) (resolve defs t)
        TIndexed _ _ _ -> case resolve defs t of
          TIndexed _ _ _ -> RequiredValue
          value -> classify (depth + 1) value
        _ -> RequiredValue
  canBeEmptyRest depth ty
    | depth >= 16 = false
    | otherwise = case ty of
        TAny -> true
        TNever -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ ts -> tupleMinimum ts == 0
        TUnion ts -> A.any (canBeEmptyRest (depth + 1)) ts
        TConditional _ _ _ yes no -> canBeEmptyRest (depth + 1) yes || canBeEmptyRest (depth + 1) no
        TNamed _ name [] | Just (Parameter bound) <- lookupDef name defs ->
          canBeEmptyRest (depth + 1) (resolve defs bound)
        TNamed _ _ _ ->
          let r = resolve defs ty
          in not (sameType r ty) && canBeEmptyRest (depth + 1) r
        _ -> false
  trim n = case A.index ps (n - 1) of
    Just p | IncludesVoid <- classify 0 p.ty -> trim (n - 1)
    Just p | p.rest && canBeEmptyRest 0 p.ty -> trim (n - 1)
    _ -> n

required :: Array Param -> Int
required ps = fromMaybe 0 (map (_ + 1) (A.findLastIndex (\p -> not p.optional && isNothing (Library.restType p)) ps))

duplicate :: Int -> String -> Diagnostic
duplicate at name = diagnostic at 2300 ("Duplicate identifier '" <> name <> "'.")

-- A path crossing a field, function or array is guarded recursion. A bare
-- alias/union/intersection cycle, by contrast, has no type to expand to.
circular :: Definitions -> String -> Type -> Boolean
circular defs = circularUnder defs []

-- The root's parameters shadow declarations by name. Check them after
-- following arguments captured inside an alias, without constructing a
-- new global definitions map for each union or intersection resolution.
circularUnder :: Definitions -> Array TypeParam -> String -> Type -> Boolean
circularUnder defs locals root ty = (circularUnderObserved defs locals root ty).value

circularUnderObserved :: Definitions -> Array TypeParam -> String -> Type -> { value :: Boolean, deps :: Array String }
circularUnderObserved defs locals root ty =
  if not (follows ty) then { value: false, deps: [root] }
  else
    let done = go Map.empty [] { seen: Map.empty, deps: Set.singleton root, cycle: false } ty
    in { value: done.cycle, deps: Set.toUnfoldable done.deps }
  where
  hasLocals = not (A.null locals)
  follows = case _ of
    TNamed _ _ _ -> true
    TKeyOf _ -> true
    TIndexed _ _ _ -> true
    TUnion _ -> true
    TIntersection _ -> true
    _ -> false
  go env path state t
    | state.cycle = state
    | otherwise = case t of
        TNamed _ name _ | not (Map.isEmpty env), Just (AliasArgument arg parent outer) <- Map.lookup name env ->
          go parent outer state arg
        TNamed _ name _ | hasLocals && A.any (\p -> p.name == name) locals -> state
        TNamed _ name args ->
          let state' = state { deps = Set.insert name state.deps }
          in case lookupDef name defs of
            Just (AliasBody names body _ _ _)
              | name == root -> state' { cycle = true }
              | not (follows body) -> state'
              | A.elem name path || A.length path >= 64 -> state'
              | A.null names && Map.member name state'.seen -> state'
              | otherwise ->
                  let next = if A.null names then state' { seen = Map.insert name unit state'.seen } else state'
                  in go (bindAliasArguments env path names args) (A.cons name path) next body
            Nothing | name == "NoInfer", [arg] <- args -> go env path state' arg.ty
            _ -> state'
        TKeyOf arg -> go env path state arg
        TIndexed _ target key -> go env path (go env path state target) key
        TUnion ts -> foldl (go env path) state ts
        TIntersection ts -> foldl (go env path) state ts
        _ -> state

-- The implementation of an overload and the comparison of overload
-- lists both erase a signature's own parameters. Captured parameters
-- and type parameters on nested callbacks keep their original binding.
eraseSignature :: Type -> Type
eraseSignature t@(TFunction [] _ _) = t
eraseSignature t@(TFunction _ _ _) = reuseTypeValue t eraseSignatureCore
eraseSignature t = t

eraseSignatureCore :: Type -> Type
eraseSignatureCore (TFunction ns ps ret) =
  let env = SubstErase (Set.fromFoldable (map _.name ns))
      body = TFunction [] ps ret
  in fromMaybe body (withTypeMemo (\_ -> replaceWithEnvNode 0 env body))
eraseSignatureCore t = t
