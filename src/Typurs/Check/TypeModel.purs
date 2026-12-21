module Typurs.Check.TypeModel where

import Prelude
import Control.Monad.ST as ST
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (any, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List(..))
import Data.List as List
import Data.Set as Set
import Data.Map as Map
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String.CodeUnits as CU
import Data.String.Common (joinWith, split)
import Data.String.Pattern (Pattern(..))
import Data.Tuple (Tuple(..))
import Typurs.Check.Library as Library
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Template as Template
import Typurs.Literal as Literal
import Typurs.Memo (memoTypeInScope, reuseTypeFlag, reuseTypeValue, sameTypeRef, withTypeMemo)
import Typurs.NameIndex as Names
import Typurs.Parser.Enum (decimal, parseNumber)
import Typurs.Syntax (TupleInfo, typeParam, FieldKind(..), TypeParam, TypeArg, Diagnostic, Expr(..), Field, Param, Type(..))

data Definition = Parameter Type | StaticParameter | AliasBody (Array TypeParam) Type Int Int Boolean
-- Local declarations use the source token index. Qualified module
-- definitions have no local token. An exported type can be identified
-- by its import path in a diagnostic, a hidden declaration cannot.
hiddenDeclaration :: Int
hiddenDeclaration = -1

type Definitions = Map.Map String Definition
type Substitution = Map.Map String Type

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
  Missing at -> at

unquote :: String -> String
unquote = Literal.unquote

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
      slot t = p { rest = restSlot t, optional = optionalSlot t
                 , ty = if restSlot t then TArray (wrap (slotType t)) else wrap (slotType t) }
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
namespaceTarget defs name = case Map.lookup name defs of
  Just (AliasBody _ (TNamed _ "@namespace" [{ty: TNamed _ target []}]) _ _ _) -> Just target
  _ -> Nothing

lookupType :: Definitions -> String -> Maybe Definition
lookupType defs name = case Map.lookup name defs of
  Nothing | CU.contains (Pattern ".") name ->
    let parts = split (Pattern ".") name
        follow owner i = case A.index parts i of
          Just key ->
            let path = owner <> "." <> key
            in if i + 1 == A.length parts then Map.lookup path defs
               else follow (fromMaybe path (namespaceTarget defs path)) (i + 1)
          Nothing -> Nothing
    in case A.head parts of
      Just root -> follow root 1
      Nothing -> Nothing
  direct -> direct

qualified :: Definitions -> String -> Maybe Type
qualified defs fullName = case A.unsnoc (split (Pattern ".") fullName) of
  Just {init, last: key} | not (A.null init) -> follow 0 (joinWith "." init)
    where
    follow depth owner
      | depth >= 8 = Nothing
      | otherwise = case Map.lookup owner defs of
          Just (AliasBody _ (TUnion ts) _ _ _) ->
            A.find (\t -> case t of
              TEnumMember _ member _ _ -> member == key
              _ -> false) ts
          Just (AliasBody [] (TNamed at next []) _ _ _) | at /= -2 -> follow (depth + 1) next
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
union [a, b] = case a, b of
  TNever, TUnion _ -> unionMany [b]
  TNever, _ -> b
  TUnion _, TNever -> unionMany [a]
  _, TNever -> a
  TAny, _ -> TAny
  _, TAny -> TAny
  TUnion _, _ -> unionMany [a, b]
  _, TUnion _ -> unionMany [a, b]
  TUnknown, TInfer -> TUnion [a, b]
  TInfer, TUnknown -> TUnion [a, b]
  TUnknown, _ -> TUnknown
  _, TUnknown -> TUnknown
  _, _ -> if sameType a b then a else TUnion [a, b]
union types = unionMany types

unionMany :: Array Type -> Type
unionMany types =
  let large (TUnion xs) = A.length xs > 16
      large _ = false
      parts =
        if A.length types > 16 || A.any large types then distinctUnion types
        else case collectSmall 0 types Nil of
          Nothing -> [ TAny ]
          Just rev -> A.fromFoldable (List.reverse rev)
      isUnknown TUnknown = true
      isUnknown _ = false
      isInfer TInfer = true
      isInfer _ = false
  in case parts of
    [] -> TNever
    [t] -> t
    ts | A.any isUnknown ts && not (A.any isInfer ts) -> TUnknown
    ts -> TUnion ts
  where
  hasSame _ Nil = false
  hasSame t (Cons x xs) = if sameType t x then true else hasSame t xs
  collectSmall i arr acc = case A.index arr i of
    Nothing -> Just acc
    Just t -> case t of
      TNever -> collectSmall (i + 1) arr acc
      TAny -> Nothing
      TUnion nested -> case collectSmall 0 nested acc of
        Nothing -> Nothing
        Just acc' -> collectSmall (i + 1) arr acc'
      _ ->
        let acc' = if hasSame t acc then acc else Cons t acc
        in collectSmall (i + 1) arr acc'

-- A printed type is only a bucket key. Two alternatives can print
-- alike despite different grouping or nested unique symbol identities.
-- Keep the first occurrence of each distinct type in source order.
distinctUnion :: Array Type -> Array Type
distinctUnion types =
  let flatten TNever = []
      flatten (TUnion ts) = A.concatMap flatten ts
      flatten t = [t]
      anyType TAny = true
      anyType _ = false
      values = A.concatMap flatten types
      key = case _ of
        TString -> "P:s"
        TNumber -> "P:n"
        TBigInt -> "P:bi"
        TBoolean -> "P:b"
        TNull -> "P:null"
        TUndefined -> "P:u"
        TVoid -> "P:v"
        TSymbol -> "P:sym"
        TUnknown -> "P:unk"
        TNonPrimitive -> "P:obj"
        TUnique i n -> "U:" <> show i <> ":" <> n
        TLiteral raw TString -> "Ls:" <> unquote raw
        TLiteral raw TNumber -> "Ln:" <> raw
        TLiteral raw _ -> "Lo:" <> raw
        TEnumMember nm k _ _ -> "E:" <> nm <> "." <> k
        TNamed _ nm [] -> "N0:" <> nm
        TNamed _ nm args -> "N:" <> nm <> "#" <> show (A.length args)
        TObject fs -> case A.head fs of
          Just f -> "O:" <> show (A.length fs) <> ":" <> f.name
          Nothing -> "O:0"
        TArray _ -> "Arr"
        TReadonlyArray _ -> "RArr"
        TTuple _ xs -> "Tup:" <> show (A.length xs)
        TFunction _ ps _ -> "Fn:" <> show (A.length ps)
        TIntersection xs -> "Int:" <> show (A.length xs)
        TIndexed _ _ _ -> "Idx"
        TKeyOf _ -> "KeyOf"
        TConditional _ _ _ _ _ -> "Cond"
        TMapped _ -> "Map"
        TTemplate h _ -> "Tpl:" <> h
        _ -> "T:" <> render TAny
      collect state t =
        let name = key t
            bucket = fromMaybe Nil (Map.lookup name state.seen)
        in if any (sameType t) bucket then state
           else { seen: Map.insert name (Cons t bucket) state.seen, result: Cons t state.result }
  in if A.any anyType values then [TAny]
     else A.fromFoldable (List.reverse (foldl collect { seen: Map.empty, result: Nil } values).result)

optional :: Boolean -> Type -> Type
optional false t = t
optional true t = case t of
  TUndefined -> TUndefined
  TNever -> TUndefined
  TAny -> TAny
  TUnion _ -> unionMany [ t, TUndefined ]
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
          Just y -> compatible (slotType x) (slotType y)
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

-- Indexed variant of `readField` for large object types.
readFieldObj :: Type -> String -> Array Field -> Maybe Field
readFieldObj obj name fs
  | A.length fs < 12 || name == "prototype" = readField name fs
  | otherwise = case Names.lookup name (reuseTypeValue obj buildFieldIndex) of
      Nothing -> Nothing
      Just (Cons f rest) -> case f.kind of
        MethodKey -> case rest of
          Nil -> Just f
          _ ->
            let methods = collectMethods rest [f.ty]
            in case methods of
                 [_] -> Just f
                 _ -> Just (f { ty = TIntersection methods })
        _ -> Just f
      Just Nil -> Nothing
  where
  collectMethods Nil acc = acc
  collectMethods (Cons m ms) acc = case m.kind of
    MethodKey -> collectMethods ms (A.snoc acc m.ty)
    _ -> collectMethods ms acc

-- Method signatures with the same key form a single overloaded value.
-- Keep the individual fields intact for declaration and conflict checking.
readField :: String -> Array Field -> Maybe Field
readField name fs = case fieldNamed name fs of
  Just f@{ kind: MethodKey } ->
    let matches m = case m.kind of
          MethodKey -> m.name == name
          _ -> false
    in case A.filter matches fs of
      [_] -> Just f
      methods -> Just (f { ty = TIntersection (map _.ty methods) })
  other -> other

isNamed :: Field -> Boolean
isNamed f = case f.kind of
  ClassProperty _ _ _ -> true
  NamedKey -> true
  AccessorKey a -> inferred a.key
  ReadonlyKey -> true
  MethodKey -> true
  ComputedKey _ (TEnumMember _ _ { literal: Just _ } _) -> true
  _ -> false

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

-- Sibling comparisons under the same definitions may reuse a decision
-- for identical arguments. Only compare forms whose identity we can
-- check directly. A printed type can hide distinct symbols or scopes.
sameArgument :: Type -> Type -> Boolean
sameArgument a b = case a, b of
  TNamed i x xs, TNamed j y ys ->
    x == y && (i == j || i >= 0 && j >= 0) && sameElements (\p q -> sameArgument p.ty q.ty) xs ys
  TLiteral x p, TLiteral y q -> x == y && primitiveMatch p q
  TUnique i x, TUnique j y -> i == j && x == y
  TArray p, TArray q -> sameArgument p q
  TReadonlyArray p, TReadonlyArray q -> sameArgument p q
  TKeyOf p, TKeyOf q -> sameArgument p q
  TIndexed _ a b, TIndexed _ c d -> sameArgument a c && sameArgument b d
  TUndefined, TUndefined -> true
  TNull, TNull -> true
  TVoid, TVoid -> true
  TUnknown, TUnknown -> true
  TNever, TNever -> true
  TAny, TAny -> true
  _, _ -> primitiveMatch a b

sameType :: Type -> Type -> Boolean
sameType a b | sameTypeRef a b = true
sameType TUndefined TUndefined = true
sameType TUndefined _ = false
sameType _ TUndefined = false
sameType TString TString = true
sameType TNumber TNumber = true
sameType TBoolean TBoolean = true
sameType TBigInt TBigInt = true
sameType TNull TNull = true
sameType TVoid TVoid = true
sameType TSymbol TSymbol = true
sameType TUnknown TUnknown = true
sameType TNever TNever = true
sameType TNonPrimitive TNonPrimitive = true
sameType TAny TAny = true
sameType TInfer TInfer = true
sameType TAny TInfer = true
sameType TInfer TAny = true
sameType (TUnique i a) (TUnique j b) = i == j && a == b
sameType (TNamed _ a []) (TNamed _ b []) = a == b
sameType (TNamed _ a [x]) (TNamed _ b [y]) = a == b && sameType x.ty y.ty
sameType (TNamed _ a xs) (TNamed _ b ys) =
  a == b && sameElements (\x y -> sameType x.ty y.ty) xs ys
sameType (TArray a) (TArray b) = sameType a b
sameType (TReadonlyArray a) (TReadonlyArray b) = sameType a b
sameType (TTuple a xs) (TTuple b ys) = a.readonly == b.readonly && sameElements sameType xs ys
sameType (TSlot _ a opt rest x) (TSlot _ b opt' rest' y) =
  a == b && opt == opt' && rest == rest' && sameType x y
sameType (TUnion xs) (TUnion ys) = sameElements sameType xs ys
sameType (TIntersection xs) (TIntersection ys) = sameElements sameType xs ys
sameType (TUnion _) (TIntersection _) = false
sameType (TIntersection _) (TUnion _) = false
sameType (TLiteral a TString) (TLiteral b TString) = a == b || unquote a == unquote b
sameType (TLiteral a TNumber) (TLiteral b TNumber) = a == b || case parseNumber a, parseNumber b of
  Just x, Just y -> x == y
  _, _ -> false
sameType (TEnumMember a1 k1 _ _) (TEnumMember a2 k2 _ _) = a1 == a2 && k1 == k2
sameType (TIndexed _ a b) (TIndexed _ c d) = sameType a c && sameType b d
sameType (TKeyOf a) (TKeyOf b) = sameType a b
sameType (TQuery _ a ps) (TQuery _ b qs) = a == b && ps == qs
sameType (TInstantiation a xs) (TInstantiation b ys) =
  sameType a b && sameElements (\x y -> sameType x.ty y.ty) xs ys
sameType (TInference _ a b) (TInference _ c d) =
  a == c && inferred b == inferred d && (inferred b || sameType b d)
sameType (TPredicate _ a _ x t1) (TPredicate _ b _ y t2) =
  a == b && x == y && inferred t1 == inferred t2 && (inferred t1 || sameType t1 t2)
sameType (TConditional _ a1 b1 c1 d1) (TConditional _ a2 b2 c2 d2) =
  sameType a1 a2 && sameType b1 b2 && sameType c1 c2 && sameType d1 d2
sameType (TMapped a) (TMapped b) =
  a.readonly == b.readonly && a.name == b.name && a.optional == b.optional &&
  sameType a.keys b.keys && inferred a.rename == inferred b.rename &&
  (inferred a.rename || sameType a.rename b.rename) && sameType a.value b.value
sameType (TFunction n1 p1 r1) (TFunction n2 p2 r2) =
  sameElements (\x y -> x.name == y.name) n1 n2 &&
  sameElements (\x y -> x.rest == y.rest && x.name == y.name && x.optional == y.optional && sameType x.ty y.ty) p1 p2 &&
  sameType r1 r2
sameType (TObject []) (TObject []) = true
sameType (TObject xs) (TObject ys) =
  let typeofName fs = case A.find isClassKey fs of
        Just { ty: TFunction _ _ (TNamed _ nm _) } -> Just nm
        _ -> enumName fs
      sameRenderedField f g = case f.kind, g.kind of
        AccessorKey a, AccessorKey b | a.getter && b.getter ->
          f.name == g.name && sameType f.ty g.ty && sameType a.write b.write
        AccessorKey a, _ | a.getter -> false
        _, AccessorKey b | b.getter -> false
        CallKey, CallKey -> sameType f.ty g.ty
        CallKey, _ -> false
        _, CallKey -> false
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
        _, _ -> isReadonly f == isReadonly g && f.name == g.name && f.optional == g.optional && sameType f.ty g.ty
  in case typeofName xs, typeofName ys of
    Just n1, Just n2 -> n1 == n2
    Just _, Nothing -> false
    Nothing, Just _ -> false
    Nothing, Nothing -> sameElements sameRenderedField xs ys
sameType (TUnion [x]) b = sameType x b
sameType a (TUnion [y]) = sameType a y
sameType (TIntersection [x]) b = sameType x b
sameType a (TIntersection [y]) = sameType a y
sameType TTupleOverflow b = sameType TAny b
sameType a TTupleOverflow = sameType a TAny
sameType TNonNullUnknown TNonNullUnknown = true
sameType TNonNullUnknown (TObject []) = true
sameType (TObject []) TNonNullUnknown = true
sameType (TLiteral a k1) (TLiteral b k2) = case k1, k2 of
  TString, TString -> a == b || unquote a == unquote b
  TNumber, TNumber -> a == b || case parseNumber a, parseNumber b of
    Just x, Just y -> x == y
    _, _ -> false
  _, _ -> a == b
sameType (TTemplate h1 p1) (TTemplate h2 p2) =
  h1 == h2 && sameElements (\x y -> x.tail == y.tail && sameType x.ty y.ty) p1 p2
sameType (TQuery _ r []) (TObject fs) = case A.find isClassKey fs of
  Just { ty: TFunction _ _ (TNamed _ nm _) } -> nm == r
  _ -> enumName fs == Just r
sameType (TObject fs) (TQuery _ r []) = case A.find isClassKey fs of
  Just { ty: TFunction _ _ (TNamed _ nm _) } -> nm == r
  _ -> enumName fs == Just r
sameType a b =
  let ta = disjointTag a
      tb = disjointTag b
  in if ta > 0 && tb > 0 && ta /= tb then false else render a == render b
  where
  -- Unambiguous structural tags whose `formatType false` representations
  -- can never collide across distinct tags.
  disjointTag = case _ of
    TString -> 1
    TNumber -> 2
    TBigInt -> 3
    TBoolean -> 4
    TNull -> 5
    TUndefined -> 6
    TVoid -> 7
    TSymbol -> 8
    TUnknown -> 9
    TNever -> 10
    TNonPrimitive -> 11
    TArray _ -> 12
    TReadonlyArray _ -> 13
    TTuple _ _ -> 14
    TFunction _ _ _ -> 15
    TUnion _ -> 16
    TIntersection _ -> 17
    TConditional _ _ _ _ _ -> 18
    TMapped _ -> 19
    TUnique _ _ -> 20
    TLiteral _ TString -> 21
    TLiteral _ TNumber -> 22
    TLiteral _ _ -> 25
    TNamed _ _ _ -> 23
    TObject _ -> 24
    TNonNullUnknown -> 26
    TInstantiation _ _ -> 27
    TIndexed _ _ _ -> 28
    TKeyOf _ -> 29
    TInference _ _ _ -> 30
    TPredicate _ _ _ _ _ -> 31
    TSlot _ _ _ _ _ -> 32
    TEnumMember _ _ _ _ -> 33
    TQuery _ _ _ -> 34
    TAny -> 35
    TInfer -> 35
    TTupleOverflow -> 35
    _ -> 0

sameField :: Field -> Field -> Boolean
sameField a b = case a.kind, b.kind of
  -- Inherited methods and properties are usually rejected by spelling.
  -- Leave keys whose identity depends on a type or owner to the cases below.
  MethodKey, _ -> a.name == b.name && isNamed b && not (privateField b)
  NamedKey, _ -> a.name == b.name && isNamed b && not (privateField b)
  ReadonlyKey, _ -> a.name == b.name && isNamed b && not (privateField b)
  ClassProperty _ _ _, _ | a.name /= b.name -> false
  ComputedKey _ (TEnumMember _ _ { literal: Just _ } _), _ -> a.name == b.name && isNamed b && not (privateField b)
  ComputedKey _ x, ComputedKey _ y -> sameType x y
  AccessorKey a1, ComputedKey _ y -> sameType a1.key y
  ComputedKey _ x, AccessorKey b1 -> sameType x b1.key
  AccessorKey a1, AccessorKey b1 | not (inferred a1.key) -> sameType a1.key b1.key
  ClassProperty x "private-id" _, ClassProperty y "private-id" _ -> x == y && a.name == b.name
  _, _ | privateField a || privateField b -> false
  IndexKey _ x, IndexKey _ y -> sameType x y
  CallKey, CallKey -> true
  _, _ | isConstruct a -> isConstruct b
  _, _ -> isNamed a && isNamed b && a.name == b.name

-- Repeated lookups on a large object share a table of overloads.
-- A contextual read selects the first visible declaration. Structural
-- comparisons can try the remaining overloads in declaration order.
type FieldIndex = Names.Index (List Field)

isPlainPublicKind :: FieldKind -> Boolean
isPlainPublicKind = case _ of
  NamedKey -> true
  ReadonlyKey -> true
  MethodKey -> true
  CallKey -> true
  AccessorKey _ -> true
  ComputedKey _ _ -> true
  ComputedMethod _ -> true
  IndexKey _ _ -> true
  _ -> false

indexByName :: Array Field -> FieldIndex
indexByName fields =
  let n = A.length fields
  in if n == 0 then Names.fromPairs []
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

buildFieldIndex :: Type -> Names.Index (List Field)
buildFieldIndex (TObject fields) = indexByName fields
buildFieldIndex _ = Names.fromPairs []

findFieldIndexed :: Maybe (Names.Index (List Field)) -> Array Field -> Field -> Maybe Field
findFieldIndexed mbIdx fields p = case mbIdx of
  Just table | isPlainNamed p.kind -> case Names.lookup p.name table of
    Just (Cons f _) -> Just f
    _ -> Nothing
  _ -> A.find (sameField p) fields
  where
  isPlainNamed = case _ of
    MethodKey -> true
    NamedKey -> true
    ReadonlyKey -> true
    _ -> false

manyLookups :: Array Field -> Int -> Boolean
manyLookups fields probes = probes >= 16 && A.length fields >= 16

-- Ordinary properties shadow one another by spelling. Private identifiers,
-- symbols and signatures can also depend on a type or owner, so retain
-- their full identity. Small merges do not need a separate name index.
type FieldSet = { fields :: Array Field, names :: Maybe (Set.Set String) }

fieldSet :: Array Field -> Int -> FieldSet
fieldSet fields probes =
  let entry f | isNamed f && not (privateField f) = Just f.name
      entry _ = Nothing
      names = if manyLookups fields probes then Just (Set.fromFoldable (A.mapMaybe entry fields))
              else Nothing
  in { fields, names }

hasField :: FieldSet -> Field -> Boolean
hasField set f = case set.names of
  Just names | byName f.kind -> Set.member f.name names
  _ -> A.any (sameField f) set.fields
  where
  byName MethodKey = true
  byName NamedKey = true
  byName ReadonlyKey = true
  byName (ClassProperty _ _ _) = not (privateField f)
  byName _ = false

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
  TEnumMember _ _ { literal: Just raw1 } base1, TLiteral raw2 base2 -> unquote raw1 == unquote raw2 && sameType base1 base2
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
indexField expand key fs =
  let matches f = case f.kind of
        ComputedKey _ q -> indexAccepts (expand q) key
        AccessorKey a | not (inferred a.key) -> indexAccepts (expand a.key) key
        IndexKey _ base -> indexAccepts (expand base) key
        _ -> false
      preferred f = case f.kind of
        ComputedKey _ q -> indexAccepts (expand q) key
        AccessorKey a | not (inferred a.key) -> indexAccepts (expand a.key) key
        IndexKey _ base -> case expand base of
          TNumber -> indexAccepts TNumber key
          _ -> false
        _ -> false
  in case A.find preferred fs of
    Just f -> Just f
    Nothing -> A.find matches fs

-- Read a shared property under both constraints. In particular,
-- an optional object intersected with a required undefined has only
-- its undefined branch left. Leave generic and oversized products
-- symbolic so lookup can defer them without alias expansion.
intersectTypes :: Array Type -> Type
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
    TUnique _ _ -> true
    t -> domain t /= 0
  -- (T | undefined) & undefined is already known even when the
  -- other union arm is a recursive name or an unbound parameter.
  singleton = case _ of
    TUndefined -> true
    TNull -> true
    TLiteral _ _ -> true
    _ -> false
  includes ts t = singleton t && A.any (\s -> singleton s && sameType s t) ts
  meet depth x y = case x, y of
    TNever, _ -> TNever
    _, TNever -> TNever
    TUnknown, _ -> y
    _, TUnknown -> x
    TUnion xs, _ | includes xs y -> y
    _, TUnion ys | includes ys x -> x
    TUnion xs, TUnion ys | A.length xs * A.length ys > 64 -> TIntersection [x, y]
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
    _, _ ->
      let l = domain (widen x)
          r = domain (widen y)
      in if l == 0 || r == 0 then TIntersection [x, y]
         else if l /= r then TNever
         else case y of
           TLiteral _ _ -> y
           _ -> x
intersectTypes ts = TIntersection ts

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
              | indexAccepts TNumber key = Just t
              | TUnique _ _ <- key, sameType key Iterators.key =
                  Just (Iterators.method (case owner of
                    TString -> "StringIterator"
                    _ -> "ArrayIterator") t)
              | otherwise = case key of
                  TLiteral value TString -> Library.member owner (unquote value)
                  _ -> Nothing
            singleton (TLiteral _ TString) = true
            singleton (TLiteral _ TNumber) = true
            singleton (TUnique _ _) = true
            singleton _ = false
            lookup obj fs = case key of
              TLiteral raw TNumber
                | Just n <- parseNumber raw, Just f <- readFieldObj obj (decimal n) fs -> Just f
                | Just f <- readFieldObj obj raw fs -> Just f
              TLiteral raw _ | Just f <- readFieldObj obj (unquote raw) fs -> Just f
              _ -> indexField expand key fs
        in case owner, key of
          _, TNever -> Just TNever
          TAny, _ -> Just TAny
          TNever, _ -> Just TNever
          _, TUnion keys -> allParts keys (access owner <<< expand)
          -- A narrowed key such as K & "id" or K & string has at most
          -- the values reachable through any constituent of the intersection.
          _, TIntersection parts | [one] <- A.filter singleton parts -> access owner one
          _, TIntersection parts -> case A.mapMaybe (access owner <<< expand) parts of
            [] -> Nothing
            [one] -> Just one
            multiple -> Just (intersectTypes multiple)
          TUnion parts, _ -> allParts parts (\p -> access (expand p) key)
          -- A deferred homomorphic map need not enumerate the owner's
          -- keys to apply its value template at the same symbolic domain.
          TMapped m, _ | inferred m.rename
            , (let dom = expand m.keys
               in sameType dom key
                  || (case dom of
                        TUnion parts -> A.any (sameType key) parts
                        _ -> false)
                  || (not (mentionsTypeName m.name m.value) && indexAccepts dom key))
            , (case key of
                TKeyOf _ -> true
                _ -> not (mentionsTypeName m.name m.value)) ->
            Just (optional (mappedOptional m.optional false) (substitute (Map.singleton m.name key) m.value))
          TIntersection parts, _ ->
            case A.mapMaybe (\p -> access (expand p) key) parts of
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
              TLiteral value TString -> Library.member owner (unquote value)
              _ -> Nothing
          TTuple _ ts, TLiteral raw TString | unquote raw == "length" -> Just (tupleLength ts)
          TTuple _ ts, _ | Just t <- tupleRead false ts key -> Just t
          TTuple _ ts, _ | Just _ <- tupleIndexName key, not (A.any restSlot ts) -> Nothing
          TTuple { readonly: ro } ts, _ -> access (if ro then TReadonlyArray (tupleElement ts) else TArray (tupleElement ts)) key
          TReadonlyArray t, _ -> arrayElement t
          TArray t, _ -> arrayElement t
          TLiteral _ base, _ -> access base key
          TString, _ -> arrayElement TString
          _, TLiteral value TString -> Library.member owner (unquote value)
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
  go depth owner
    | depth > 64 = TKeyOf owner
    | otherwise = case owner of
        TObject fs -> union (map key fs)
        TIntersection parts -> union (map (go (depth + 1) <<< expand) parts)
        TUnion parts ->
          -- Find candidate keys and check them against the same expanded
          -- alternatives. Expanding a mapped alias once per key can repeat
          -- a complete conditional type comparison for each property.
          let alternatives = map expand parts
              common k = A.all (\p -> isJust (project expand p k)) alternatives
          in case union (map (go (depth + 1)) alternatives) of
            TUnion choices -> union (A.filter common choices)
            one -> if common one then one else TNever
        TTuple _ ts -> union ([TNumber, TLiteral "\"length\"" TString] <> A.mapWithIndex (\i _ -> TLiteral (show (show i)) TString) ts)
        TReadonlyArray _ -> union [TNumber, TLiteral "\"length\"" TString]
        TArray _ -> union [TNumber, TLiteral "\"length\"" TString]
        TString -> union [TNumber, TLiteral "\"length\"" TString]
        TAny -> union [TString, TNumber, TSymbol]
        TNever -> union [TString, TNumber, TSymbol]
        TNamed _ _ _ -> TKeyOf owner
        TIndexed _ _ _ -> TKeyOf owner
        _ -> TNever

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
  TUnion ts -> A.all validKey ts
  TKeyOf _ -> true
  t -> isAny t

parameters :: Definitions -> Array TypeParam -> Definitions
parameters = foldl (\defs p -> Map.insert p.name (Parameter p.constraint) defs)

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
  TNamed _ _ _ -> reuseTypeFlag ty usesReceiverWalk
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
  TFunction _ _ _ -> reuseTypeFlag ty usesReceiverWalk
  TUnion [] -> false
  TUnion [a] -> usesReceiver a
  TUnion [a, b] -> usesReceiver a || usesReceiver b
  TUnion [a, b, c] -> usesReceiver a || usesReceiver b || usesReceiver c
  TUnion _ -> reuseTypeFlag ty usesReceiverWalk
  TIntersection [] -> false
  TIntersection [a] -> usesReceiver a
  TIntersection [a, b] -> usesReceiver a || usesReceiver b
  TIntersection _ -> reuseTypeFlag ty usesReceiverWalk
  TTuple _ [] -> false
  TTuple _ [a] -> usesReceiver a
  TTuple _ [a, b] -> usesReceiver a || usesReceiver b
  TTuple _ _ -> reuseTypeFlag ty usesReceiverWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag ty usesReceiverWalk
  TTemplate _ _ -> reuseTypeFlag ty usesReceiverWalk
  TMapped _ -> reuseTypeFlag ty usesReceiverWalk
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

receiverType :: Type -> Type -> Type
receiverType self ty
  | usesReceiver ty = replaceSingle "this" self ty
  | otherwise = ty

replaceSingle :: String -> Type -> Type -> Type
replaceSingle name value ty = fromMaybe ty (replaceWithEnv (SubstSingle name value) ty)

inlineAlias :: String -> Array TypeParam -> Type -> Type -> Type
inlineAlias name params body ty = fromMaybe ty (replaceWithEnv (SubstInline name params body) ty)

substitute :: Substitution -> Type -> Type
substitute table ty
  | Map.isEmpty table = ty
  | otherwise = fromMaybe ty (replaceWithEnv (SubstMap table) ty)

materialize :: AliasArguments -> Type -> Type
materialize env ty
  | Map.isEmpty env = ty
  | otherwise = fromMaybe ty (replaceWithEnv (SubstAlias env) ty)

-- Evidence collection asks only whether a subtree binds an infer.
-- Avoid allocating intermediate arrays of names for each visited field.
-- Follow the same children as inferences, including slot and template
-- captures. Leave all other cases to that traversal's scoping rules.
hasInference :: Type -> Boolean
hasInference ty = case ty of
  TInference _ _ _ -> true
  TNamed _ _ [] -> false
  TNamed _ _ _ -> reuseTypeFlag ty hasInferenceWalk
  TInstantiation _ [] -> false
  TInstantiation _ _ -> reuseTypeFlag ty hasInferenceWalk
  TTemplate _ [] -> false
  TTemplate _ _ -> reuseTypeFlag ty hasInferenceWalk
  TArray _ -> reuseTypeFlag ty hasInferenceWalk
  TReadonlyArray _ -> reuseTypeFlag ty hasInferenceWalk
  TSlot _ _ _ _ _ -> reuseTypeFlag ty hasInferenceWalk
  TTuple _ [] -> false
  TTuple _ _ -> reuseTypeFlag ty hasInferenceWalk
  TUnion [] -> false
  TUnion _ -> reuseTypeFlag ty hasInferenceWalk
  TIntersection [] -> false
  TIntersection _ -> reuseTypeFlag ty hasInferenceWalk
  TFunction _ _ _ -> reuseTypeFlag ty hasInferenceWalk
  TObject [] -> false
  TObject _ -> reuseTypeFlag ty hasInferenceWalk
  TKeyOf _ -> reuseTypeFlag ty hasInferenceWalk
  TIndexed _ _ _ -> reuseTypeFlag ty hasInferenceWalk
  TMapped _ -> reuseTypeFlag ty hasInferenceWalk
  TConditional _ _ _ _ _ -> reuseTypeFlag ty hasInferenceWalk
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

-- A generic interface can expose a large family of methods independent
-- of its arguments. Keep those signatures shared across instantiations.
-- This predicate may overestimate free names under inner binders. Any
-- unhandled type goes through the full capture-avoiding substitution.
needsSubstitution :: (String -> Maybe Type) -> Type -> Boolean
needsSubstitution lookupArg = mayReferTo (isJust <<< lookupArg)

mayReferTo :: (String -> Boolean) -> Type -> Boolean
mayReferTo matches = go
  where
  go = case _ of
    TNamed _ name args -> matches name || A.any (go <<< _.ty) args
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
    TInfer -> false
    TAny -> false
    TNever -> false
    TUnknown -> false
    TVoid -> false
    TUndefined -> false
    TNull -> false
    TNumber -> false
    TBigInt -> false
    TString -> false
    TSymbol -> false
    TBoolean -> false
    TLiteral _ _ -> false
    _ -> true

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
  | SubstMap Substitution
  | SubstAlias AliasArguments
  | SubstSingle String Type
  | SubstInline String (Array TypeParam) Type
  | SubstMask String SubstEnv
  | SubstMaskMany (Array String) SubstEnv
  | SubstRename (Map.Map String Type) SubstEnv
  | SubstFn (String -> Maybe Type)

lookupSubst :: SubstEnv -> String -> Maybe Type
lookupSubst env name = case env of
  SubstEmpty -> Nothing
  SubstMap table -> Map.lookup name table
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
  SubstFn f -> f name

lookupInline :: SubstEnv -> String -> Maybe { params :: Array TypeParam, body :: Type }
lookupInline env name = case env of
  SubstInline k ps b -> if name == k then Just { params: ps, body: b } else Nothing
  SubstMask b inner -> if name == b then Nothing else lookupInline inner name
  SubstMaskMany bs inner -> if A.any (_ == name) bs then Nothing else lookupInline inner name
  SubstRename _ inner -> lookupInline inner name
  _ -> Nothing

maskSubstOne :: String -> SubstEnv -> SubstEnv
maskSubstOne binder env = case env of
  SubstEmpty -> SubstEmpty
  SubstMap m ->
    if Map.member binder m then
      let m' = Map.delete binder m
      in if Map.isEmpty m' then SubstEmpty else SubstMap m'
    else env
  SubstAlias m ->
    if Map.member binder m then
      let m' = Map.delete binder m
      in if Map.isEmpty m' then SubstEmpty else SubstAlias m'
    else env
  SubstSingle k _ -> if k == binder then SubstEmpty else env
  SubstInline k _ _ -> if k == binder then SubstEmpty else env
  SubstRename ren inner ->
    let ren' = Map.delete binder ren
        inner' = maskSubstOne binder inner
    in if Map.isEmpty ren' then inner' else SubstRename ren' inner'
  other -> SubstMask binder other

maskSubstMany :: Array TypeParam -> SubstEnv -> SubstEnv
maskSubstMany names env = case env of
  SubstEmpty -> SubstEmpty
  SubstMap m ->
    let m' = foldl (\acc p -> Map.delete p.name acc) m names
    in if Map.isEmpty m' then SubstEmpty else SubstMap m'
  SubstAlias m ->
    let m' = foldl (\acc p -> Map.delete p.name acc) m names
    in if Map.isEmpty m' then SubstEmpty else SubstAlias m'
  SubstSingle k _ -> if A.any (\p -> p.name == k) names then SubstEmpty else env
  SubstInline k _ _ -> if A.any (\p -> p.name == k) names then SubstEmpty else env
  SubstRename ren inner ->
    let ren' = foldl (\acc p -> Map.delete p.name acc) ren names
        inner' = maskSubstMany names inner
    in if Map.isEmpty ren' then inner' else SubstRename ren' inner'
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
    | otherwise -> memoTypeInScope tgt t mentionsTypeNameNode
  TObject _ -> memoTypeInScope tgt t mentionsTypeNameNode
  TFunction _ _ _ -> memoTypeInScope tgt t mentionsTypeNameNode
  TIntersection _ -> memoTypeInScope tgt t mentionsTypeNameNode
  TUnion _ -> memoTypeInScope tgt t mentionsTypeNameNode
  TInstantiation _ _ -> memoTypeInScope tgt t mentionsTypeNameNode
  TMapped _ -> memoTypeInScope tgt t mentionsTypeNameNode
  TConditional _ _ _ _ _ -> memoTypeInScope tgt t mentionsTypeNameNode
  TTuple _ _ -> memoTypeInScope tgt t mentionsTypeNameNode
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
  TInference _ _ b -> mentionsTypeNameDepth 0 name b
  TSlot _ _ _ _ t -> mentionsTypeNameDepth 0 name t
  TReadonlyArray t -> mentionsTypeNameDepth 0 name t
  TArray t -> mentionsTypeNameDepth 0 name t
  TPredicate _ _ _ _ t -> mentionsTypeNameDepth 0 name t
  TKeyOf t -> mentionsTypeNameDepth 0 name t
  TIndexed _ t k -> mentionsTypeNameDepth 0 name t || mentionsTypeNameDepth 0 name k
  TTemplate _ ps -> A.any (\p -> mentionsTypeNameDepth 0 name p.ty) ps
  _ -> false

mentionsTypeNameDepth :: Int -> String -> Type -> Boolean
mentionsTypeNameDepth d tgt ty
  | d <= 0 =
      if isCompoundType ty then withTypeMemo (\_ -> mentionsTypeNameGo tgt ty)
      else mentionsTypeNameLeaf tgt ty
  | otherwise = case ty of
      TNamed _ n [] -> n == tgt
      TNamed _ n args -> n == tgt || A.any (\a -> mentionsTypeNameDepth (d - 1) tgt a.ty) args
      TInstantiation t args -> mentionsTypeNameDepth (d - 1) tgt t || A.any (\a -> mentionsTypeNameDepth (d - 1) tgt a.ty) args
      TConditional binder c b y n ->
        mentionsTypeNameDepth (d - 1) tgt c || (binder /= tgt && (mentionsTypeNameDepth (d - 1) tgt b || mentionsTypeNameDepth (d - 1) tgt y || mentionsTypeNameDepth (d - 1) tgt n))
      TInference _ _ b -> mentionsTypeNameDepth (d - 1) tgt b
      TMapped m -> mentionsTypeNameDepth (d - 1) tgt m.keys || (m.name /= tgt && (mentionsTypeNameDepth (d - 1) tgt m.rename || mentionsTypeNameDepth (d - 1) tgt m.value))
      TTemplate _ ps -> A.any (\p -> mentionsTypeNameDepth (d - 1) tgt p.ty) ps
      TSlot _ _ _ _ t -> mentionsTypeNameDepth (d - 1) tgt t
      TTuple _ xs -> A.any (mentionsTypeNameDepth (d - 1) tgt) xs
      TReadonlyArray t -> mentionsTypeNameDepth (d - 1) tgt t
      TArray t -> mentionsTypeNameDepth (d - 1) tgt t
      TPredicate _ _ _ _ t -> mentionsTypeNameDepth (d - 1) tgt t
      TKeyOf t -> mentionsTypeNameDepth (d - 1) tgt t
      TIndexed _ t k -> mentionsTypeNameDepth (d - 1) tgt t || mentionsTypeNameDepth (d - 1) tgt k
      TUnion ts -> A.any (mentionsTypeNameDepth (d - 1) tgt) ts
      TIntersection ts -> A.any (mentionsTypeNameDepth (d - 1) tgt) ts
      TObject fs -> A.any (\f -> mentionsTypeNameDepth (d - 1) tgt f.ty) fs
      TFunction ns ps ret ->
        not (A.any (\p -> p.name == tgt) ns) &&
          (mentionsTypeNameDepth (d - 1) tgt ret || A.any (\p -> mentionsTypeNameDepth (d - 1) tgt p.ty) ps || A.any (\p -> mentionsTypeNameDepth (d - 1) tgt p.constraint || mentionsTypeNameDepth (d - 1) tgt p.defaultType) ns)
      _ -> false

mentionsTypeName :: String -> Type -> Boolean
mentionsTypeName target ty = mentionsTypeNameDepth 4 target ty

substMentions :: SubstEnv -> String -> Boolean
substMentions env target = case env of
  SubstEmpty -> false
  SubstSingle _ v -> mentionsTypeName target v
  SubstInline _ ps v -> not (A.any (\p -> p.name == target) ps) && mentionsTypeName target v
  SubstMap m -> Map.any (mentionsTypeName target) m
  SubstAlias m -> Map.any (\(AliasArgument t _ _) -> mentionsTypeName target t) m
  SubstMask _ inner -> substMentions inner target
  SubstMaskMany _ inner -> substMentions inner target
  SubstRename ren inner -> Map.any (mentionsTypeName target) ren || substMentions inner target
  SubstFn _ -> false

canMatchEnumSubst :: SubstEnv -> Boolean
canMatchEnumSubst = case _ of
  SubstEmpty -> false
  SubstSingle k _ -> CU.take 6 k == "@enum#"
  SubstInline _ _ _ -> false
  _ -> true

replaceFieldEnvMaybe :: Boolean -> Int -> SubstEnv -> Field -> Maybe Field
replaceFieldEnvMaybe plain mode env field = mapFieldMaybe (replaceWithEnvLoop plain mode) env field

replaceArgEnvMaybe :: Boolean -> Int -> SubstEnv -> TypeArg -> Maybe TypeArg
replaceArgEnvMaybe plain mode env arg = map (\ty -> arg { ty = ty }) (replaceWithEnvLoop plain mode env arg.ty)

replaceParamEnvMaybe :: Boolean -> Int -> SubstEnv -> Param -> Maybe Param
replaceParamEnvMaybe plain mode env p = map (\ty -> p { ty = ty }) (replaceWithEnvLoop plain mode env p.ty)

replaceBoundEnvMaybe :: Boolean -> Int -> SubstEnv -> TypeParam -> Maybe TypeParam
replaceBoundEnvMaybe plain mode env tp =
  let c' = replaceWithEnvLoop plain mode env tp.constraint
      d' = replaceWithEnvLoop plain mode env tp.defaultType
  in case c', d' of
       Nothing, Nothing -> Nothing
       _, _ -> Just (tp { constraint = fromMaybe tp.constraint c', defaultType = fromMaybe tp.defaultType d' })

replacePartEnvMaybe :: Boolean -> Int -> SubstEnv -> { headAt :: Int, ty :: Type, tail :: String } -> Maybe { headAt :: Int, ty :: Type, tail :: String }
replacePartEnvMaybe plain mode env p = map (\ty -> p { ty = ty }) (replaceWithEnvLoop plain mode env p.ty)

-- Monomorphic structural-sharing array rewriters keep SubstEnv unboxed/borrowed
-- without polymorphic Value boxing or Func2 indirect dispatch.
rewriteEnvTypes :: Boolean -> Int -> SubstEnv -> Array Type -> Maybe (Array Type)
rewriteEnvTypes plain mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceWithEnvLoop plain mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceWithEnvLoop plain mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvFields :: Boolean -> Int -> SubstEnv -> Array Field -> Maybe (Array Field)
rewriteEnvFields plain mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceFieldEnvMaybe plain mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceFieldEnvMaybe plain mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvArgs :: Boolean -> Int -> SubstEnv -> Array TypeArg -> Maybe (Array TypeArg)
rewriteEnvArgs plain mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceArgEnvMaybe plain mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceArgEnvMaybe plain mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvParams :: Boolean -> Int -> SubstEnv -> Array Param -> Maybe (Array Param)
rewriteEnvParams plain mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceParamEnvMaybe plain mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceParamEnvMaybe plain mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvBounds :: Boolean -> Int -> SubstEnv -> Array TypeParam -> Maybe (Array TypeParam)
rewriteEnvBounds plain mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replaceBoundEnvMaybe plain mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replaceBoundEnvMaybe plain mode env original)
        in Just (A.mapWithIndex replace values)

rewriteEnvParts :: Boolean -> Int -> SubstEnv -> Array { headAt :: Int, ty :: Type, tail :: String } -> Maybe (Array { headAt :: Int, ty :: Type, tail :: String })
rewriteEnvParts plain mode env values = scan 0
  where
  scan i = case A.index values i of
    Nothing -> Nothing
    Just value -> case replacePartEnvMaybe plain mode env value of
      Nothing -> scan (i + 1)
      Just result ->
        let replace j original
              | j < i = original
              | j == i = result
              | otherwise = fromMaybe original (replacePartEnvMaybe plain mode env original)
        in Just (A.mapWithIndex replace values)

isPlainSubstKey :: String -> Boolean
isPlainSubstKey k = case CU.charAt 0 k of
  Just '#' -> false
  Just '@' -> false
  _ -> true

isPlainSubstEnv :: SubstEnv -> Boolean
isPlainSubstEnv = case _ of
  SubstEmpty -> true
  SubstSingle k _ -> isPlainSubstKey k
  SubstInline k _ _ -> isPlainSubstKey k
  SubstMap m -> foldlWithIndex (\k ok _ -> ok && isPlainSubstKey k) true m
  SubstAlias m -> foldlWithIndex (\k ok _ -> ok && isPlainSubstKey k) true m
  SubstMask _ inner -> isPlainSubstEnv inner
  SubstMaskMany _ inner -> isPlainSubstEnv inner
  SubstRename ren inner -> foldlWithIndex (\k ok _ -> ok && isPlainSubstKey k) true ren && isPlainSubstEnv inner
  SubstFn _ -> false

fieldHasUnqualified :: Field -> Boolean
fieldHasUnqualified f =
  hasUnqualifiedNamed f.ty || case f.kind of
    AccessorKey a ->
      (not (inferred a.write) && hasUnqualifiedNamed a.write)
        || (not (inferred a.key) && hasUnqualifiedNamed a.key)
    ClassProperty _ _ info -> not (inferred info.write) && hasUnqualifiedNamed info.write
    ComputedMethod k -> hasUnqualifiedNamed k
    IndexKey _ k -> hasUnqualifiedNamed k
    _ -> false

hasUnqualifiedNamedNode :: Type -> Boolean
hasUnqualifiedNamedNode = case _ of
  TNamed _ name args ->
    CU.charAt 0 name /= Just '#' || A.any (\a -> hasUnqualifiedNamed a.ty) args
  TInstantiation t args ->
    hasUnqualifiedNamed t || A.any (\a -> hasUnqualifiedNamed a.ty) args
  TConditional _ c b y n ->
    hasUnqualifiedNamed c || hasUnqualifiedNamed b || hasUnqualifiedNamed y || hasUnqualifiedNamed n
  TMapped m ->
    hasUnqualifiedNamed m.keys || hasUnqualifiedNamed m.rename || hasUnqualifiedNamed m.value
  TTuple _ xs -> A.any hasUnqualifiedNamed xs
  TUnion ts -> A.any hasUnqualifiedNamed ts
  TIntersection ts -> A.any hasUnqualifiedNamed ts
  TObject fs -> A.any fieldHasUnqualified fs
  TFunction ns ps ret ->
    hasUnqualifiedNamed ret
      || A.any (\p -> hasUnqualifiedNamed p.ty) ps
      || A.any (\p -> hasUnqualifiedNamed p.constraint || hasUnqualifiedNamed p.defaultType) ns
  other -> hasUnqualifiedNamed other

hasUnqualifiedNamed :: Type -> Boolean
hasUnqualifiedNamed ty = case ty of
  TNamed _ name args ->
    if CU.charAt 0 name /= Just '#' then true
    else if A.null args then false
    else reuseTypeFlag ty hasUnqualifiedNamedNode
  TEnumMember _ _ _ _ -> true
  TQuery _ _ _ -> true
  TArray t -> hasUnqualifiedNamed t
  TReadonlyArray t -> hasUnqualifiedNamed t
  TKeyOf t -> hasUnqualifiedNamed t
  TSlot _ _ _ _ t -> hasUnqualifiedNamed t
  TPredicate _ _ _ _ t -> hasUnqualifiedNamed t
  TInference _ _ t -> hasUnqualifiedNamed t
  TIndexed _ t k -> hasUnqualifiedNamed t || hasUnqualifiedNamed k
  TTemplate _ ps -> A.any (\p -> hasUnqualifiedNamed p.ty) ps
  TObject fs -> not (A.null fs) && reuseTypeFlag ty hasUnqualifiedNamedNode
  TUnion ts -> not (A.null ts) && reuseTypeFlag ty hasUnqualifiedNamedNode
  TIntersection ts -> not (A.null ts) && reuseTypeFlag ty hasUnqualifiedNamedNode
  TFunction _ _ _ -> reuseTypeFlag ty hasUnqualifiedNamedNode
  TMapped _ -> reuseTypeFlag ty hasUnqualifiedNamedNode
  TConditional _ _ _ _ _ -> reuseTypeFlag ty hasUnqualifiedNamedNode
  TInstantiation _ _ -> reuseTypeFlag ty hasUnqualifiedNamedNode
  TTuple _ xs -> not (A.null xs) && reuseTypeFlag ty hasUnqualifiedNamedNode
  _ -> false

replaceWithEnv :: SubstEnv -> Type -> Maybe Type
replaceWithEnv SubstEmpty _ = Nothing
replaceWithEnv env ty
  | isPlainSubstEnv env =
      if not (hasUnqualifiedNamed ty) then Nothing
      else replaceWithEnvLoop true 4 env ty
  | otherwise = replaceWithEnvLoop false 4 env ty

replaceWithEnvMemoPlain :: SubstEnv -> Type -> Maybe Type
replaceWithEnvMemoPlain env ty = replaceWithEnvNode true 0 env ty

replaceWithEnvMemoAny :: SubstEnv -> Type -> Maybe Type
replaceWithEnvMemoAny env ty = replaceWithEnvNode false 0 env ty

-- mode == 0: inside active withTypeMemo frame (memoize compound nodes).
-- mode == 1: depth threshold reached; open a scoped memo frame on compound nodes.
-- mode > 1: shallow fast path with zero TLS/HashMap overhead.
replaceWithEnvLoop :: Boolean -> Int -> SubstEnv -> Type -> Maybe Type
replaceWithEnvLoop _ _ SubstEmpty _ = Nothing
replaceWithEnvLoop plain mode env ty
  | plain && isCompoundType ty && not (reuseTypeFlag ty hasUnqualifiedNamedNode) = Nothing
  | mode == 0 =
      if isCompoundType ty then memoTypeInScope env ty (if plain then replaceWithEnvMemoPlain else replaceWithEnvMemoAny)
      else replaceWithEnvNode plain 0 env ty
  | mode == 1 && isCompoundType ty =
      withTypeMemo (\_ -> memoTypeInScope env ty (if plain then replaceWithEnvMemoPlain else replaceWithEnvMemoAny))
  | otherwise = replaceWithEnvNode plain (max 1 (mode - 1)) env ty

replaceWithEnvNode :: Boolean -> Int -> SubstEnv -> Type -> Maybe Type
replaceWithEnvNode _ _ SubstEmpty _ = Nothing
replaceWithEnvNode plain mode env ty = case ty of
  TNamed at name args ->
    case lookupInline env name of
      Just { params, body } ->
        let args' = if A.null args then args else fromMaybe args (rewriteEnvArgs plain mode env args)
        in Just (if A.null params then body else substitute (instantiate params (map _.ty args')) body)
      Nothing -> case lookupSubst env name of
        -- A lexical rename can target a generic alias. Its arguments
        -- still belong to the surrounding substitution.
        Just (TNamed _ owner []) | not (A.null args) ->
          Just (TNamed at owner (fromMaybe args (rewriteEnvArgs plain mode env args)))
        Just result -> Just result
        Nothing | A.null args -> Nothing
        Nothing -> map (TNamed at name) (rewriteEnvArgs plain mode env args)
  TEnumMember owner key info base ->
    if plain || not (canMatchEnumSubst env) then Nothing
    else case lookupSubst env (enumCaptureKey owner) of
      Just (TNamed _ saved []) -> Just (TEnumMember saved key info base)
      _ -> Nothing
  TQuery at owner path ->
    if plain || not (canMatchEnumSubst env) then Nothing
    else case lookupSubst env (enumCaptureKey owner) of
      Just (TNamed _ saved []) -> Just (TQuery at saved path)
      _ -> Nothing
  TInstantiation target args ->
    let t' = replaceWithEnvLoop plain mode env target
        a' = if A.null args then Nothing else rewriteEnvArgs plain mode env args
    in case t', a' of
         Nothing, Nothing -> Nothing
         _, _ -> Just (TInstantiation (fromMaybe target t') (fromMaybe args a'))
  TConditional binder check bound yes no ->
    let name = case check of
          TNamed _ n [] | binder == "", isJust (lookupSubst env n) -> n
          _ -> binder
        outerEnv = maskSubstOne name env
        scopedEnv =
          if hasInference bound then maskSubstMany (inferences bound) outerEnv
          else outerEnv
        c' = replaceWithEnvLoop plain mode env check
        b' = replaceWithEnvLoop plain 4 outerEnv bound
        y' = replaceWithEnvLoop plain 4 scopedEnv yes
        n' = replaceWithEnvLoop plain 4 outerEnv no
    in if name == binder && isNothing c' && isNothing b' && isNothing y' && isNothing n' then Nothing
       else Just (TConditional name (fromMaybe check c') (fromMaybe bound b') (fromMaybe yes y') (fromMaybe no n'))
  TInference at n bound -> map (TInference at n) (replaceWithEnvLoop plain mode env bound)
  TMapped m ->
    let innerEnv = maskSubstOne m.name env
        k' = replaceWithEnvLoop plain mode env m.keys
        r' = replaceWithEnvLoop plain 4 innerEnv m.rename
        v' = replaceWithEnvLoop plain 4 innerEnv m.value
    in case k', r', v' of
         Nothing, Nothing, Nothing -> Nothing
         _, _, _ -> Just (TMapped (m { keys = fromMaybe m.keys k', rename = fromMaybe m.rename r', value = fromMaybe m.value v' }))
  TTemplate h ps -> if A.null ps then Nothing else map (TTemplate h) (rewriteEnvParts plain mode env ps)
  TSlot at n o r t -> map (TSlot at n o r) (replaceWithEnvLoop plain mode env t)
  TTuple ro xs -> if A.null xs then Nothing else map (TTuple ro) (rewriteEnvTypes plain mode env xs)
  TReadonlyArray t -> map TReadonlyArray (replaceWithEnvLoop plain mode env t)
  TArray element -> map TArray (replaceWithEnvLoop plain mode env element)
  TPredicate at name i assertion t -> map (TPredicate at name i assertion) (replaceWithEnvLoop plain mode env t)
  TKeyOf t -> map TKeyOf (replaceWithEnvLoop plain mode env t)
  TIndexed at t key ->
    case replaceWithEnvLoop plain mode env t, replaceWithEnvLoop plain mode env key of
      Nothing, Nothing -> Nothing
      t', k' -> Just (TIndexed at (fromMaybe t t') (fromMaybe key k'))
  TUnion ts -> if A.null ts then Nothing else map TUnion (rewriteEnvTypes plain mode env ts)
  TIntersection ts -> if A.null ts then Nothing else map TIntersection (rewriteEnvTypes plain mode env ts)
  TObject fs -> if A.null fs then Nothing else map TObject (rewriteEnvFields plain mode env fs)
  TFunction names ps result ->
    let isUnmasked = A.null names
        findEnv = if isUnmasked then env else maskSubstMany names env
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
             bodyPlain = plain && foldlWithIndex (\k ok _ -> ok && isPlainSubstKey k) true renamed.ren
             ns' = fromMaybe renamed.ps (rewriteEnvBounds bodyPlain 4 bodyEnv renamed.ps)
             ps' = fromMaybe ps (rewriteEnvParams bodyPlain 4 bodyEnv ps)
             r' = fromMaybe result (replaceWithEnvLoop bodyPlain 4 bodyEnv result)
         in Just (TFunction ns' ps' r')
       else
         let innerMode = if isUnmasked then mode else 4
             ns' = if isUnmasked then Nothing else rewriteEnvBounds plain 4 findEnv names
             ps' = if A.null ps then Nothing else rewriteEnvParams plain innerMode findEnv ps
             r' = replaceWithEnvLoop plain innerMode findEnv result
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
components defs isUnion ts =
  if not (A.any closed ts) then ts
  else A.fromFoldable (List.reverse (foldl visit { seen: Map.empty, parts: Nil } ts).parts)
  where
  closed (TNamed _ _ []) = true
  closed (TUnion _) = isUnion
  closed (TIntersection _) = not isUnion
  closed _ = false
  visit state t = case t of
    TUnion ys | isUnion -> foldl visit state ys
    TIntersection ys | not isUnion -> foldl visit state ys
    TNamed _ name []
      | Map.member name state.seen -> state
      | otherwise ->
          let next = state { seen = Map.insert name unit state.seen }
          in case Map.lookup name defs of
            Just (AliasBody [] (TUnion ys) _ _ _) | isUnion -> foldl visit next ys
            Just (AliasBody [] (TIntersection ys) _ _ _) | not isUnion -> foldl visit next ys
            _ -> next { parts = Cons t next.parts }
    _ -> state { parts = Cons t state.parts }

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
                let hidden prefix = Map.lookup (prefix <> root <> "." <> head) defs
                    missing _ = { ty: TAny, errors: [diagnostic pos 2339 ("Property '" <> head <> "' does not exist on type '" <> describeType owner <> "'.")] }
                in if not query || pos /= at + 2 then missing unit else case hidden "@exportOnly#", hidden "@importOnly#" of
                  Just (AliasBody _ child _ _ _), _ | not (inferred child) -> read (pos + 2) child tail
                  _, Just (AliasBody _ child _ _ _) | not (inferred child) -> read (pos + 2) child tail
                  _, _ -> missing unit
      value = case Map.lookup (queryKey root) defs of
        Just (AliasBody _ ty _ _ _) -> Just ty
        _ | root == "undefined" -> Just TUndefined
          | root == "Infinity" || root == "NaN" -> Just TNumber
          | otherwise -> Library.global root
  in case value of
    Just t -> read (at + 2) t path
    Nothing | Map.member ("@namespace#" <> root) defs ->
      { ty: TAny, errors: [diagnostic at 2708 ("Cannot use namespace '" <> root <> "' as a value.")] }
    -- Anonymous default classes have a synthetic type facet, too.
    Nothing | root /= "default" && Map.member root defs ->
      { ty: TAny, errors: [diagnostic at 2693 ("'" <> root <> "' only refers to a type, but is being used as a value here.")] }
    _ -> { ty: TAny, errors: [unknownName at root] }

-- Close a query over a local value before its type leaves the scope.
-- Keep generic parameters and projections symbolic until instantiation.
captureQueries :: (String -> Maybe Type) -> Type -> Type
captureQueries lookup ty =
  let sub = captureQueries lookup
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
-- projection. Resolve dependent bounds in declaration order.
signatureBounds :: Array TypeParam -> Substitution
signatureBounds = foldl bound Map.empty
  where
  bound table p = Map.insert p.name (if inferred p.constraint then TUnknown else substitute table p.constraint) table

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
selectFields expand keep obj key =
  let includes depth t f
        | depth > 64 = false
        | otherwise = case expand t of
            TUnion keys -> A.any (\k -> includes (depth + 1) k f) keys
            TLiteral raw _ -> unquote raw == f.name
            TString -> not f.numeric
            TNumber -> f.numeric
            TAny -> true
            _ -> false
  in case obj of
    TObject fs -> TObject (A.filter (\f -> includes 0 key f == keep) fs)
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
        TNamed _ name _ | Just (AliasBody _ _ _ _ _) <- Map.lookup name defs ->
          classify (depth + 1) (resolve defs t)
        TIndexed _ _ _ -> case resolve defs t of
          TIndexed _ _ _ -> RequiredValue
          value -> classify (depth + 1) value
        _ -> RequiredValue
  trim n = case A.index ps (n - 1) of
    Just p | IncludesVoid <- classify 0 p.ty -> trim (n - 1)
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
circularUnder defs locals root ty =
  if not (follows ty) then false
  else (go Map.empty [] { seen: Map.empty, cycle: false } ty).cycle
  where
  hasLocals = not (A.null locals)
  -- Only these forms continue an unguarded reference path. A guarded
  -- body cannot expose a cycle, regardless of its generic arguments.
  follows = case _ of
    TNamed _ _ _ -> true
    TKeyOf _ -> true
    TIndexed _ _ _ -> true
    TUnion _ -> true
    TIntersection _ -> true
    _ -> false
  -- Carry visited closed declarations across siblings. A shared alias is
  -- one graph node, even when many union or intersection paths lead to it.
  -- Generic instances still need independent checks for different arguments.
  go env path state t
    | state.cycle = state
    | otherwise = case t of
        TNamed _ name _ | not (Map.isEmpty env), Just (AliasArgument arg parent outer) <- Map.lookup name env ->
          go parent outer state arg
        TNamed _ name _ | hasLocals && A.any (\p -> p.name == name) locals -> state
        TNamed _ name args -> case Map.lookup name defs of
          Just (AliasBody names body _ _ _)
            | name == root -> state { cycle = true }
            | not (follows body) -> state
            | A.elem name path || A.length path >= 64 -> state
            | A.null names && Map.member name state.seen -> state
            | otherwise ->
                let next = if A.null names then state { seen = Map.insert name unit state.seen } else state
                in go (bindAliasArguments env path names args) (A.cons name path) next body
          Nothing | name == "NoInfer", [arg] <- args -> go env path state arg.ty
          _ -> state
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
eraseSignature (TFunction ns ps ret) =
  substitute (instantiate ns (map (const TAny) ns)) (TFunction [] ps ret)
eraseSignature t = t
