module Typurs.Check.TypeModel where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Int as Int
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String.CodeUnits as CU
import Data.String.Common (joinWith, split)
import Data.String.Pattern (Pattern(..))
import Typurs.Check.Library as Library
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Template as Template
import Typurs.Literal as Literal
import Typurs.Parser.Enum (decimal, parseNumber)
import Typurs.Syntax (typeParam, FieldKind(..), TypeParam, TypeArg, Diagnostic, Expr(..), Field, Param, Type(..))

data Definition = Parameter Type | StaticParameter | AliasBody (Array TypeParam) Type Int Int Boolean
type Definitions = Map.Map String Definition
type Substitution = Map.Map String Type

diagnostic :: Int -> Int -> String -> Diagnostic
diagnostic at code message = { at, code, message }

unknownName :: Int -> String -> Diagnostic
unknownName at name = diagnostic at 2304 ("Cannot find name '" <> name <> "'.")

-- Member and operator nodes carry the property/operator token. AliasArgument and
-- operand diagnostics instead underline the expression from its left edge.
first :: Expr -> Int
first = case _ of
  Literal at _ _ -> at
  Template at _ -> at
  Identifier at _ -> at
  ObjectLit at _ -> at
  Spread at _ -> at
  ArrayLit at _ -> at
  Optional value -> first value
  Chain at _ _ -> at
  Member _ obj _ -> first obj
  Index _ obj _ -> first obj
  New at _ _ _ -> at
  Call at _ _ _ -> at
  Unary at _ _ -> at
  Binary _ _ left _ -> first left
  Conditional _ cond _ _ -> first cond
  Arrow at _ _ _ _ _ -> at
  Cast _ value _ -> first value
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
formatType pretty input = case input of
  TInfer -> "any"
  TAny -> "any"
  TUnknown -> "unknown"
  TNever -> "never"
  TVoid -> "void"
  TString -> "string"
  TNonPrimitive -> "object"
  TSymbol -> "symbol"
  TUnique _ _ -> "unique symbol"
  TTemplate head ps -> head <> joinWith "" (map (\p -> recur p.ty <> p.tail) ps)
  TNumber -> "number"
  TBoolean -> "boolean"
  TNull -> "null"
  TUndefined -> "undefined"
  TLiteral value TString -> "\"" <> unquote value <> "\""
  TLiteral value _ -> value
  TEnumMember name key _ _ -> label name <> "." <> key
  TNamed _ name args -> label name <> renderParams (map (recur <<< _.ty) args)
  TInstantiation t args -> recur t <> "<" <> joinWith ", " (map (recur <<< _.ty) args) <> ">"
  TQuery _ root path -> "typeof " <> joinWith "." (A.cons (label root) path)
  TConditional _ t bound yes no -> "(" <> recur t <> " extends " <> recur bound <> " ? " <> recur yes <> " : " <> recur no <> ")"
  TInference _ n bound -> "infer " <> n <> (if inferred bound then "" else " extends " <> recur bound)
  TMapped m -> "{ " <> (if m.readonly == "" then "" else m.readonly <> " ") <> "[" <> m.name <> " in " <> recur m.keys <>
    (if inferred m.rename then "" else " as " <> recur m.rename) <> "]" <> m.optional <> ": " <> recur m.value <> " }"
  TPredicate _ name _ assertion target ->
    (if assertion then "asserts " else "") <> name <> (if inferred target then "" else " is " <> recur target)
  TKeyOf t -> "keyof " <> recur t
  TIndexed _ t key -> recur t <> "[" <> recur key <> "]"
  TSlot _ name opt spread ty ->
    (if spread then "..." else "") <> (if name == "" then "" else name <> (if opt then "?: " else ": ")) <>
      recur ty <> (if opt && name == "" then "?" else "")
  TTuple ro ts -> (if ro then "readonly " else "") <> "[" <> joinWith ", " (map recur ts) <> "]"
  TReadonlyArray t -> "readonly " <> recur (TArray t)
  TArray t -> case t of
    TUnion _ -> "(" <> recur t <> ")[]"
    TIntersection _ -> "(" <> recur t <> ")[]"
    _ -> recur t <> "[]"
  TUnion ts -> joinWith " | " (map recur ts)
  TIntersection ts -> joinWith " & " (map recur ts)
  TObject fs | Just {ty: TFunction _ _ (TNamed _ name _)} <- A.find isClassKey fs -> "typeof " <> label name
  TObject fs ->
    let field f = case f.kind of
          CallKey -> recur f.ty <> "; "
          ConstructKey -> "new " <> recur f.ty <> "; "
          IndexKey ro key -> (if ro then "readonly [" else "[") <> f.name <> ": " <> recur key <> "]: " <> recur f.ty <> "; "
          _ -> (if isReadonly f then "readonly " else "") <> f.name <> (if f.optional then "?" else "") <> ": " <> recur f.ty <> "; "
    in case enumName fs of
      Just name -> "typeof " <> label name
      Nothing -> if A.null fs then "{}" else "{ " <> joinWith "" (map field fs) <> "}"
  TFunction names ps result ->
    let param p = (if p.rest then "..." else "") <> p.name <> (if p.optional then "?" else "") <> ": " <> recur p.ty
    in renderParams (map _.name names) <> "(" <> joinWith ", " (map param ps) <> ") => " <> recur result
  where
  recur t = formatType pretty t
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

qualified :: Definitions -> String -> Maybe Type
qualified defs fullName = case A.unsnoc (split (Pattern ".") fullName) of
  Just {init, last: key} | not (A.null init) -> case Map.lookup (joinWith "." init) defs of
    Just (AliasBody _ (TUnion ts) _ _ _) ->
      A.find (\t -> case t of
        TEnumMember _ member _ _ -> member == key
        _ -> false) ts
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
union types =
  let large (TUnion xs) = A.length xs > 16
      large _ = false
      parts = if A.length types > 16 || A.any large types then distinctUnion types else foldl add [] types
  in case parts of
    [] -> TNever
    [t] -> t
    ts -> TUnion ts
  where
  add ts t = case t of
    TNever -> ts
    TUnion nested -> foldl add ts nested
    TAny -> [ TAny ]
    _ -> case ts of
      [ TAny ] -> ts
      _ -> if A.any (sameType t) ts then ts else A.snoc ts t

-- Type equality renders the complete type for every comparison. For a
-- large union, compute one comparison key per member. nubBy keeps the
-- first representative in source order. Unique symbols need the same
-- declaration identity as sameType, even when their display names agree.
distinctUnion :: Array Type -> Array Type
distinctUnion types =
  let flatten TNever = []
      flatten (TUnion ts) = A.concatMap flatten ts
      flatten t = [t]
      key (TUnique i n) = "U" <> show i <> ":" <> n
      key t = "T" <> render t
      anyType TAny = true
      anyType _ = false
      values = A.concatMap flatten types
      keyed t = { key: key t, value: t }
  in if A.any anyType values then [TAny]
     else map _.value (A.nubBy (\a b -> compare a.key b.key) (map keyed values))

optional :: Boolean -> Type -> Type
optional true t = union [ t, TUndefined ]
optional false t = t

privateField :: Field -> Boolean
privateField f = case f.kind of
  ClassProperty _ "private-id" _ -> true
  _ -> false

fieldNamed :: String -> Array Field -> Maybe Field
fieldNamed name fields = find 0
  where
  -- Keep the ordered search local so each lookup needs no predicate closure.
  find i = case A.index fields i of
    Nothing -> Nothing
    Just f
      | isNamed f && f.name == name && not (privateField f) -> Just f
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
  _ | isNamed f -> f { kind = if ro then ReadonlyKey else NamedKey }
  _ -> f

isReadonlyArray :: Type -> Boolean
isReadonlyArray (TTuple true _) = true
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
  TSlot at _ _ true t -> TIndexed at t TNumber
  TSlot _ _ opt false t -> optional opt t
  t -> t

tupleElement :: Array Type -> Type
tupleElement = union <<< map slotType

tupleMinimum :: Array Type -> Int
tupleMinimum = A.length <<< A.filter (\t -> not (restSlot t || optionalSlot t))

tupleLength :: Array Type -> Type
tupleLength ts =
  if A.any restSlot ts then TNumber
  else union (map (\n -> TLiteral (show n) TNumber) (A.range (tupleMinimum ts) (A.length ts)))

-- Known access before a rest position is exact. Later positions can
-- contain the repeated element or any trailing element reachable there.
tupleAt :: Boolean -> Array Type -> Int -> Maybe Type
tupleAt strict ts i = case A.findIndex restSlot ts of
  Just pos | pos <= i ->
    let after = A.drop pos ts
        candidates = A.take (i - pos + 2) after
    in Just (optional (strict && i >= A.length ts - 1) (tupleElement candidates))
  _ -> map slotType (A.index ts i)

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
  in lengths && A.all identity (A.mapWithIndex check xs)

tuplePosition :: Type -> Maybe Int
tuplePosition (TLiteral raw _) = Int.fromString (unquote raw)
tuplePosition _ = Nothing

isPublic :: Field -> Boolean
isPublic f = case f.kind of
  ClassProperty _ visibility _ -> visibility == "public"
  ClassConstructor _ -> false
  AbstractClass _ _ -> false
  _ -> true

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
  ReadonlyKey -> true
  MethodKey -> true
  _ -> false

isClassKey :: Field -> Boolean
isClassKey f = case f.kind of
  ClassConstructor _ -> true
  AbstractClass _ _ -> true
  ClassKey -> true
  _ -> false

isConstruct :: Field -> Boolean
isConstruct f = case f.kind of
  ConstructKey -> true
  ClassConstructor _ -> true
  AbstractClass _ _ -> true
  ClassKey -> true
  _ -> false

isCall :: Field -> Boolean
isCall f = case f.kind of
  CallKey -> true
  _ -> false

-- A unique symbol is identified by its declaration, never its printed spelling.
sameType :: Type -> Type -> Boolean
sameType (TUnique i a) (TUnique j b) = i == j && a == b
sameType a b = render a == render b

sameField :: Field -> Field -> Boolean
sameField a b = case a.kind, b.kind of
  ComputedKey _ x, ComputedKey _ y -> sameType x y
  ClassProperty x "private-id" _, ClassProperty y "private-id" _ -> x == y && a.name == b.name
  _, _ | privateField a || privateField b -> false
  IndexKey _ x, IndexKey _ y -> render x == render y
  CallKey, CallKey -> true
  _, _ | isConstruct a -> isConstruct b
  _, _ -> isNamed a && isNamed b && a.name == b.name

mapField :: (Type -> Type) -> Field -> Field
mapField f field =
  let kind = case field.kind of
        ComputedKey ro key -> ComputedKey ro (f key)
        ComputedMethod key -> ComputedMethod (f key)
        IndexKey ro key -> IndexKey ro (f key)
        other -> other
  in field { kind = kind, ty = f field.ty }

-- An explicit property wins over an index signature. Number-like property
-- names use the numeric signature first, falling back to a string signature.
numericName :: String -> Boolean
numericName name = case parseNumber name of
  Just n -> decimal n == name
  Nothing -> false

indexAccepts :: Type -> Type -> Boolean
indexAccepts signature key = case signature, key of
  TUnion ts, _ -> A.any (\t -> indexAccepts t key) ts
  TString, TString -> true
  TString, TNumber -> true
  TNumber, TNumber -> true
  TSymbol, TSymbol -> true
  TSymbol, TUnique _ _ -> true
  TUnique x owner, TUnique y other -> x == y && owner == other
  TNamed (-3) name [t], TLiteral raw TString -> Template.mappedLiteral name t.ty (unquote raw)
  TTemplate h ps, TLiteral raw TString -> Template.matches h ps (unquote raw)
  TTemplate _ _, TTemplate _ _ -> render signature == render key
  TNumber, TLiteral value TString -> numericName (unquote value)
  _, TLiteral _ primitive -> indexAccepts signature primitive
  _, _ -> false

indexField :: (Type -> Type) -> Type -> Array Field -> Maybe Field
indexField expand key fs =
  let matches f = case f.kind of
        ComputedKey _ q -> indexAccepts (expand q) key
        IndexKey _ base -> indexAccepts (expand base) key
        _ -> false
      preferred f = case f.kind of
        ComputedKey _ q -> indexAccepts (expand q) key
        IndexKey _ base -> case expand base of
          TNumber -> indexAccepts TNumber key
          _ -> false
        _ -> false
  in case A.find preferred fs of
    Just f -> Just f
    Nothing -> A.find matches fs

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
            lookup fs = case key of
              TLiteral raw _ | Just f <- readField (unquote raw) fs -> Just f
              _ -> indexField expand key fs
        in case owner, key of
          _, TNever -> Just TNever
          TAny, _ -> Just TAny
          TNever, _ -> Just TNever
          _, TUnion keys -> allParts keys (access owner <<< expand)
          TUnion parts, _ -> allParts parts (\p -> access (expand p) key)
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
                  [t@(TLiteral _ base), other] | sameType base other -> Just t
                  [other, t@(TLiteral _ base)] | sameType base other -> Just t
                  distinct -> Just (TIntersection distinct)
          TObject fs, _ -> case lookup fs of
            Just f -> Just (optional f.optional f.ty)
            Nothing -> case key of
              TLiteral value TString -> Library.member owner (unquote value)
              _ -> Nothing
          TTuple _ ts, TLiteral raw TString | unquote raw == "length" -> Just (tupleLength ts)
          TTuple _ ts, _ | Just i <- tuplePosition key -> tupleAt false ts i
          TTuple ro ts, _ -> access (if ro then TReadonlyArray (tupleElement ts) else TArray (tupleElement ts)) key
          TReadonlyArray t, _ -> arrayElement t
          TArray t, _ -> arrayElement t
          TString, _ -> arrayElement TString
          _, TLiteral value TString -> Library.member owner (unquote value)
          _, _ -> Nothing

keyType :: (Type -> Type) -> Type -> Type
keyType expand = go 0
  where
  key f | not (isPublic f) = TNever
  key f = case f.kind of
    ComputedKey _ q -> expand q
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

substitute :: Substitution -> Type -> Type
substitute table ty
  | Map.isEmpty table = ty
  | otherwise = replaceParams (\name -> Map.lookup name table) ty

materialize :: AliasArguments -> Type -> Type
materialize env ty
  | Map.isEmpty env = ty
  | otherwise = replaceParams lookupArg ty
  where
  lookupArg name = case Map.lookup name env of
    Just (AliasArgument t parent _) -> Just (materialize parent t)
    Nothing -> Nothing

-- Inferred names are scoped to the true branch of the nearest conditional.
inferences :: Type -> Array TypeParam
inferences = case _ of
  TInstantiation _ args -> A.concatMap (inferences <<< _.ty) args
  TInference at name constraint -> [(typeParam at name) { constraint = constraint }]
  TNamed _ _ args -> A.concatMap (inferences <<< _.ty) args
  TArray t -> inferences t
  TReadonlyArray t -> inferences t
  TTemplate _ ps ->
    let capture part = case part.ty of
          TInference at n TInfer -> [(typeParam at n) { constraint = TString }]
          ty -> inferences ty
    in A.concatMap capture ps
  TSlot _ _ _ _ t -> inferences t
  TTuple _ ts -> A.concatMap inferences ts
  TUnion ts -> A.concatMap inferences ts
  TIntersection ts -> A.concatMap inferences ts
  TFunction _ ps result -> A.concatMap (inferences <<< _.ty) ps <> inferences result
  TObject fs -> A.concatMap (inferences <<< _.ty) fs
  _ -> []

replaceParams :: (String -> Maybe Type) -> Type -> Type
replaceParams lookupArg ty = case ty of
  TNamed at name args -> case lookupArg name of
    Just result -> result
    Nothing -> TNamed at name (map (\arg -> arg { ty = sub arg.ty }) args)
  TInstantiation target args -> TInstantiation (sub target) (map (\arg -> arg { ty = sub arg.ty }) args)
  TConditional binder check bound yes no ->
    let name = case check of
          TNamed _ n [] | binder == "", Just _ <- lookupArg n -> n
          _ -> binder
        lookupOuter n = if n == name then Nothing else lookupArg n
        scoped = replaceParams (\n -> if A.any (\p -> p.name == n) (inferences bound) then Nothing else lookupOuter n)
    in TConditional name (sub check) (replaceParams lookupOuter bound) (scoped yes) (replaceParams lookupOuter no)
  TInference at n bound -> TInference at n (sub bound)
  TMapped m ->
    let inner = replaceParams (\n -> if n == m.name then Nothing else lookupArg n)
    in TMapped (m { keys = sub m.keys, rename = inner m.rename, value = inner m.value })
  TTemplate h ps -> TTemplate h (map (\p -> p { ty = sub p.ty }) ps)
  TSlot at n o r t -> TSlot at n o r (sub t)
  TTuple ro xs -> TTuple ro (map sub xs)
  TReadonlyArray t -> TReadonlyArray (sub t)
  TArray element -> TArray (sub element)
  TPredicate at name i assertion t -> TPredicate at name i assertion (sub t)
  TKeyOf t -> TKeyOf (sub t)
  TIndexed at t key -> TIndexed at (sub t) (sub key)
  TUnion ts -> TUnion (map sub ts)
  TIntersection ts -> TIntersection (map sub ts)
  TObject fs -> TObject (map (mapField sub) fs)
  TFunction names ps result ->
    let inner = replaceParams (\name -> if A.any (\p -> p.name == name) names then Nothing else lookupArg name)
    in TFunction (map (mapBound inner) names) (map (\p -> p { ty = inner p.ty }) ps) (inner result)
  _ -> ty
  where
  sub = replaceParams lookupArg

instantiate :: Array TypeParam -> Array Type -> Substitution
instantiate [] _ = Map.empty
instantiate params args =
  let add table p = case Map.lookup p.name table of
        Just _ -> table
        Nothing | inferred p.defaultType -> table
        _ -> Map.insert p.name (substitute table p.defaultType) table
      provided = foldl (\m f -> f m) Map.empty (A.zipWith (\p -> Map.insert p.name) params args)
  in foldl add provided (A.drop (A.length args) params)

-- Union and intersection membership are idempotent. Walk each closed alias
-- once per flat component, including shared subgraphs. Do not distribute
-- across operators or collapse distinct generic specializations.
components :: Definitions -> Boolean -> Array Type -> Array Type
components defs isUnion ts =
  if not (A.any closed ts) then ts
  else (foldl visit { seen: Map.empty, parts: [] } ts).parts
  where
  closed (TNamed _ _ []) = true
  closed _ = false
  visit state t = case t of
    TNamed _ name []
      | Map.member name state.seen -> state
      | otherwise ->
          let next = state { seen = Map.insert name unit state.seen }
          in case Map.lookup name defs of
            Just (AliasBody [] (TUnion ys) _ _ _) | isUnion -> foldl visit next ys
            Just (AliasBody [] (TIntersection ys) _ _ _) | not isUnion -> foldl visit next ys
            _ -> next { parts = A.snoc next.parts t }
    _ -> state { parts = A.snoc state.parts t }

-- An argument belongs to the caller's scope and declaration path. Following
-- it leaves the callee, so Id<Id<number>> does not recurse into Id's body.
-- Keeping the syntax unexpanded also lets us stop growing declaration cycles
-- such as Grow<T> = Grow<T | T> before constructing larger arguments.
data AliasArgument = AliasArgument Type (Map.Map String AliasArgument) (Array String)
type AliasArguments = Map.Map String AliasArgument

bindAliasArguments :: AliasArguments -> Array String -> Array TypeParam -> Array TypeArg -> AliasArguments
bindAliasArguments _ _ [] _ = Map.empty
bindAliasArguments env path params args =
  let bindExplicit p arg = Map.insert p.name (AliasArgument arg.ty env path)
      supplied = foldl (\m f -> f m) Map.empty (A.zipWith bindExplicit params args)
      -- A default is evaluated in the declaration's scope. Earlier type
      -- parameters are available, even when their arguments are aliases.
      add table p = if inferred p.defaultType then table
                    else Map.insert p.name (AliasArgument p.defaultType table path) table
  in foldl add supplied (A.drop (A.length args) params)

-- Instantiation expressions select matching call and construct signatures,
-- retaining ordinary static properties. Substitute after removing the
-- signature's own binder, never through an unrelated nested binder.
specialize :: Type -> Array TypeArg -> { ty :: Type, candidates :: Array (Array TypeParam) }
specialize owner args =
  let signature = case _ of
        TFunction names ps ret | A.length args >= minimumArity names && A.length args <= A.length names ->
          let subst = instantiate names (map _.ty args)
          in Just { ty: substitute subst (TFunction [] ps ret), names }
        _ -> Nothing
      field f
        | not (isCall f || isConstruct f) = Just { field: f, candidates: [] }
        | otherwise = map (\s -> { field: f { ty = s.ty }, candidates: [s.names] }) (signature f.ty)
  in case owner of
    TObject fs ->
      let choices = A.mapMaybe field fs
      in { ty: TObject (map _.field choices), candidates: A.concatMap _.candidates choices }
    _ -> case signature owner of
      Just s -> { ty: s.ty, candidates: [s.names] }
      Nothing -> { ty: TAny, candidates: [] }

-- Type queries use the value namespace, even when a type has the same
-- spelling. Hidden bindings remain inaccessible to ordinary type names.
queryKey :: String -> String
queryKey root = (if CU.take 1 root == "#" then "#typeof#" else "@typeof#") <> root

queryTarget :: Definitions -> (Type -> Type) -> Int -> String -> Array String -> { ty :: Type, errors :: Array Diagnostic }
queryTarget defs expand at root path =
  let read pos ty parts = case A.uncons parts of
        Nothing -> { ty, errors: [] }
        Just { head, tail } ->
          let owner = expand ty
          in case project expand owner (TLiteral (show head) TString) of
            Just child -> read (pos + 2) child tail
            Nothing -> { ty: TAny, errors: [diagnostic pos 2339 ("Property '" <> head <> "' does not exist on type '" <> describeType owner <> "'.")] }
      value = case Map.lookup (queryKey root) defs of
        Just (AliasBody _ ty _ _ _) -> Just ty
        _ | root == "undefined" -> Just TUndefined
          | root == "Infinity" || root == "NaN" -> Just TNumber
          | otherwise -> Library.global root
  in case value of
    Just t -> read (at + 2) t path
    Nothing | Map.member ("@namespace#" <> root) defs ->
      { ty: TAny, errors: [diagnostic at 2708 ("Cannot use namespace '" <> root <> "' as a value.")] }
    Nothing | Map.member root defs ->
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
            TEnumMember _ _ raw base -> fields (depth + 1) (TLiteral raw base)
            TUnion choices -> A.nubByEq sameField (A.concatMap (fields (depth + 1)) choices)
            TNever -> []
            TAny -> [field (IndexKey false TString) "key" false]
            key -> [field (IndexKey false key) "key" false]
  in TObject (fields 0 keys)

-- Conditional inference uses the last available overload. Uninstantiated
-- type parameters contribute their upper bound, or unknown if unbounded.
functionResult :: (Type -> Type) -> Type -> Maybe Type
functionResult = signatureResult false

instanceResult :: (Type -> Type) -> Type -> Maybe Type
instanceResult = signatureResult true

-- Call and construct signatures have separate overload lists. A plain
-- function cannot supply the construct signature required by InstanceType.
signatureResult :: Boolean -> (Type -> Type) -> Type -> Maybe Type
signatureResult construct expand = go 0 false
  where
  publicConstructor f = case f.kind of
    ClassConstructor info -> info.access == "public"
    AbstractClass info _ -> info.access == "public"
    _ -> isConstruct f
  go depth signature t
    | depth >= 64 = Nothing
    | otherwise = case expand t of
        TFunction names _ result | signature || not construct ->
          let bound table p = Map.insert p.name (if inferred p.constraint then TUnknown else substitute table p.constraint) table
          in Just (substitute (foldl bound Map.empty names) (returnValue result))
        TObject fields -> case A.last (A.filter (if construct then publicConstructor else isCall) fields) of
          Just field -> go (depth + 1) true field.ty
          Nothing -> Nothing
        TIntersection parts -> A.last (A.mapMaybe (go (depth + 1) signature) parts)
        TUnion parts ->
          let results = A.mapMaybe (go (depth + 1) signature) parts
          in if A.length results == A.length parts then Just (union results) else Nothing
        TNever -> Just TNever
        other | isAny other -> Just TAny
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
    _ -> TAny

required :: Array Param -> Int
required ps = fromMaybe 0 (map (_ + 1) (A.findLastIndex (\p -> not p.optional && isNothing (Library.restType p)) ps))

duplicate :: Int -> String -> Diagnostic
duplicate at name = diagnostic at 2300 ("Duplicate identifier '" <> name <> "'.")

-- A path crossing a field, function or array is guarded recursion. A bare
-- alias/union/intersection cycle, by contrast, has no type to expand to.
circular :: Definitions -> String -> Type -> Boolean
circular defs root ty = (go Map.empty [] { seen: Map.empty, cycle: false } ty).cycle
  where
  -- Carry visited closed declarations across siblings. A shared alias is
  -- one graph node, even when many union or intersection paths lead to it.
  -- Generic instances still need independent checks for different arguments.
  go env path state t
    | state.cycle = state
    | otherwise = case t of
        TNamed _ name _ | Just (AliasArgument arg parent outer) <- Map.lookup name env ->
          go parent outer state arg
        TNamed _ name args -> case Map.lookup name defs of
          Just (AliasBody names body _ _ _)
            | name == root -> state { cycle = true }
            | A.elem name path || A.length path >= 64 -> state
            | A.null names && Map.member name state.seen -> state
            | otherwise ->
                let next = if A.null names then state { seen = Map.insert name unit state.seen } else state
                in go (bindAliasArguments env path names args) (A.cons name path) next body
          _ -> state
        TKeyOf arg -> go env path state arg
        TIndexed _ target key -> go env path (go env path state target) key
        TUnion ts -> foldl (go env path) state ts
        TIntersection ts -> foldl (go env path) state ts
        _ -> state
