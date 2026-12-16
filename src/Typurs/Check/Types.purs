module Typurs.Check.Types where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isJust, isNothing)
import Data.String.Common (joinWith, split)
import Data.String.Pattern (Pattern(..))
import Typurs.Check.Library as Library
import Typurs.Literal as Literal
import Typurs.Parser.Enum (decimal, parseNumber)
import Typurs.Syntax (FieldKind(..), TypeParam, TypeArg, Diagnostic, Expr(..), Field, Param, Type(..))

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
  ArrayLit at _ -> at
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

render :: Type -> String
render = case _ of
  TInfer -> "any"
  TAny -> "any"
  TUnknown -> "unknown"
  TNever -> "never"
  TVoid -> "void"
  TString -> "string"
  TNonPrimitive -> "object"
  TSymbol -> "symbol"
  TNumber -> "number"
  TBoolean -> "boolean"
  TNull -> "null"
  TUndefined -> "undefined"
  TLiteral value TString -> "\"" <> unquote value <> "\""
  TLiteral value _ -> value
  TEnumMember name key _ _ -> name <> "." <> key
  TNamed _ name args -> name <> renderParams (map (render <<< _.ty) args)
  TKeyOf t -> "keyof " <> render t
  TIndexed _ t key -> render t <> "[" <> render key <> "]"
  TArray t -> case t of
    TUnion _ -> "(" <> render t <> ")[]"
    TIntersection _ -> "(" <> render t <> ")[]"
    _ -> render t <> "[]"
  TUnion ts -> joinWith " | " (map render ts)
  TIntersection ts -> joinWith " & " (map render ts)
  TObject fs | Just {ty: TFunction _ _ (TNamed _ name _)} <- A.find isClassKey fs -> "typeof " <> name
  TObject fs ->
    let field f = case f.kind of
          CallKey -> render f.ty <> "; "
          ConstructKey -> "new " <> render f.ty <> "; "
          IndexKey key -> "[" <> f.name <> ": " <> render key <> "]: " <> render f.ty <> "; "
          _ -> f.name <> (if f.optional then "?" else "") <> ": " <> render f.ty <> "; "
    in case enumName fs of
      Just name -> "typeof " <> name
      Nothing -> if A.null fs then "{}" else "{ " <> joinWith "" (map field fs) <> "}"
  TFunction names ps result ->
    let param p = (if p.rest then "..." else "") <> p.name <> (if p.optional then "?" else "") <> ": " <> render p.ty
    in renderParams (map _.name names) <> "(" <> joinWith ", " (map param ps) <> ") => " <> render result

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
qualified defs fullName = case split (Pattern ".") fullName of
  [name, key] -> case Map.lookup name defs of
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
union types = case foldl add [] types of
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
      _ -> if A.any (\x -> render x == render t) ts then ts else A.snoc ts t

optional :: Boolean -> Type -> Type
optional true t = union [ t, TUndefined ]
optional false t = t

fieldNamed :: String -> Array Field -> Maybe Field
fieldNamed name = A.find (\f -> isNamed f && f.name == name)

isNamed :: Field -> Boolean
isNamed f = case f.kind of
  NamedKey -> true
  MethodKey -> true
  _ -> false

isClassKey :: Field -> Boolean
isClassKey f = case f.kind of
  ClassKey -> true
  _ -> false

isConstruct :: Field -> Boolean
isConstruct f = case f.kind of
  ConstructKey -> true
  ClassKey -> true
  _ -> false

isCall :: Field -> Boolean
isCall f = case f.kind of
  CallKey -> true
  _ -> false

sameField :: Field -> Field -> Boolean
sameField a b = case a.kind, b.kind of
  IndexKey x, IndexKey y -> render x == render y
  CallKey, CallKey -> true
  _, _ | isConstruct a -> isConstruct b
  _, _ -> isNamed a && isNamed b && a.name == b.name

mapField :: (Type -> Type) -> Field -> Field
mapField f field =
  let kind = case field.kind of
        IndexKey key -> IndexKey (f key)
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
  TNumber, TLiteral value TString -> numericName (unquote value)
  _, TLiteral _ primitive -> indexAccepts signature primitive
  _, _ -> false

indexField :: (Type -> Type) -> Type -> Array Field -> Maybe Field
indexField expand key fs =
  let matches f = case f.kind of
        IndexKey base -> indexAccepts (expand base) key
        _ -> false
      numeric f = case f.kind of
        IndexKey base -> case expand base of
          TNumber -> indexAccepts TNumber key
          _ -> false
        _ -> false
  in case A.find numeric fs of
    Just f -> Just f
    Nothing -> A.find matches fs

propertyField :: Definitions -> String -> Array Field -> Maybe Field
propertyField defs name fields = case fieldNamed name fields of
  Just field -> Just field
  Nothing -> indexField (resolve defs) (TLiteral (show name) TString) fields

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
              | otherwise = case key of
                  TLiteral value TString -> Library.member owner (unquote value)
                  _ -> Nothing
            lookup fs = case key of
              TLiteral raw _ | Just f <- fieldNamed (unquote raw) fs -> Just f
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
              multiple -> Just (TIntersection multiple)
          TObject fs, _ -> map (\f -> optional f.optional f.ty) (lookup fs)
          TArray t, _ -> arrayElement t
          TString, _ -> arrayElement TString
          _, TLiteral value TString -> Library.member owner (unquote value)
          _, _ -> Nothing

keyType :: (Type -> Type) -> Type -> Type
keyType expand = go 0
  where
  key f = case f.kind of
    IndexKey base -> case expand base of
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
          let common k = A.all (\p -> isJust (project expand (expand p) k)) parts
          in case union (map (go (depth + 1) <<< expand) parts) of
            TUnion choices -> union (A.filter common choices)
            one -> if common one then one else TNever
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
  TNever -> true
  TLiteral _ t -> validKey t
  TUnion ts -> A.all validKey ts
  TKeyOf _ -> true
  t -> isAny t

isKeyOf :: Definitions -> Type -> Type -> Boolean
isKeyOf defs owner key = case apparent defs key of
  TKeyOf t -> render t == render (resolve defs owner)
  _ -> false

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

replaceParams :: (String -> Maybe Type) -> Type -> Type
replaceParams lookupArg ty = case ty of
  TNamed at name args -> case lookupArg name of
    Just result -> result
    Nothing -> TNamed at name (map (\arg -> arg { ty = sub arg.ty }) args)
  TArray element -> TArray (sub element)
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
bindAliasArguments env path params args =
  let bindExplicit p arg = Map.insert p.name (AliasArgument arg.ty env path)
      supplied = foldl (\m f -> f m) Map.empty (A.zipWith bindExplicit params args)
      -- A default is evaluated in the declaration's scope. Earlier type
      -- parameters are available, even when their arguments are aliases.
      add table p = if inferred p.defaultType then table
                    else Map.insert p.name (AliasArgument p.defaultType table path) table
  in foldl add supplied (A.drop (A.length args) params)

-- Only expand the outermost alias. Deferring member types preserves legal
-- recursive declarations such as type Node = { next?: Node }.
resolve :: Definitions -> Type -> Type
resolve defs = go 0 Map.empty []
  where
  members env ts = if Map.isEmpty env then ts else map (materialize env) ts
  go depth env path ty = case ty of
    TNamed _ name args
      | Just (AliasArgument t parent outer) <- Map.lookup name env -> go depth parent outer t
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
            "Array", [t] -> TArray (materialize env t.ty)
            "ReadonlyArray", [t] -> TArray (materialize env t.ty)
            _, _ | Library.owner name -> Library.definition name
            _, _ -> fromMaybe TAny (qualified defs name)
    -- A projection may re-enter the same property after leaving the
    -- owner's alias path. Bound expansion independently of that path.
    TKeyOf _ | depth >= 64 -> TAny
    TKeyOf t -> keyType (go (depth + 1) Map.empty path) (go (depth + 1) env path t)
    TIndexed _ _ _ | depth >= 64 -> TAny
    TIndexed at owner key ->
      let access = go (depth + 1) Map.empty path
          obj = go (depth + 1) env path owner
          k = go (depth + 1) env path key
          deferred = TIndexed at (materialize env owner) (materialize env key)
      in case obj, k of
        TNamed _ _ _, _ -> deferred
        _, TNamed _ _ _ -> deferred
        _, _ -> case project access obj k of
          Just result -> access result
          Nothing -> TAny
    TUnion ts -> TUnion (components defs true (members env ts))
    TIntersection ts -> TIntersection (components defs false (members env ts))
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
