module Typurs.Parser.Types
  ( parseType, heritage, typeArguments, typeParameters, parameters, annotation, fields, propertyName ) where

import Prelude
import Data.Array as A
import Data.Maybe (fromMaybe)
import Typurs.Literal (unquote)
import Typurs.Parser.Enum (decimal, parseNumber)
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
import Typurs.Syntax (FieldKind(..), TypeParam, TypeArg, Type(..), Param)

primitive :: Int -> String -> Array TypeArg -> Type
primitive pos word args = case word of
  "any" -> TAny
  "unknown" -> TUnknown
  "never" -> TNever
  "void" -> TVoid
  "string" -> TString
  "object" -> TNonPrimitive
  "symbol" -> TSymbol
  "number" -> TNumber
  "boolean" -> TBoolean
  "undefined" -> TUndefined
  "null" -> TNull
  "true" -> TLiteral word TBoolean
  "false" -> TLiteral word TBoolean
  _ -> TNamed pos word args

typeParameters :: Cursor -> Parsed (Array TypeParam)
typeParameters c
  | token c /= "<" = done [] c
  | peek c == ">" = done [] (problem 1098 "Type parameter list cannot be empty." c)
  | otherwise = separated ">" parameter (next c)
  where
  parameter p =
    let after = name (Names.typeName 2368 "Type parameter" p)
        bound = if token after == "extends" then parseType (next after) else done TInfer after
        value = if token bound.rest == "=" then parseType (next bound.rest) else done TInfer bound.rest
    in done { at: index p, name: token p, constraint: bound.node, defaultType: value.node
            , constraintAt: index after + 1, defaultAt: index bound.rest + 1 } value.rest

typeArguments :: Cursor -> Parsed (Array TypeArg)
typeArguments c
  | token c /= "<" = done [] c
  | peek c == ">" = done [] (problem 1099 "Type argument list cannot be empty." c)
  | otherwise = separated ">" argument (next c)
  where
  argument p =
    let t = parseType p
    in done { at: index p, ty: t.node } t.rest

-- Keep the position and spelling of a heritage name, even for keywords.
heritage :: Cursor -> Parsed Type
heritage c =
  let ref = qualifiedName (token c) (name c)
      args = typeArguments ref.rest
  in done (TNamed (index c) ref.node args.node) args.rest

parseType :: Cursor -> Parsed Type
parseType c
  | failed c = done TInfer c
  | otherwise =
      let first = intersection (eat "|" (enter c))
      in leave (sequenceOf "|" TUnion intersection first)

intersection :: Cursor -> Parsed Type
intersection c =
  let first = primary (eat "&" c)
  in sequenceOf "&" TIntersection primary first

sequenceOf :: String -> (Array Type -> Type) -> (Cursor -> Parsed Type) -> Parsed Type -> Parsed Type
sequenceOf separator build part first
  | token first.rest /= separator = first
  | otherwise = loop [first.node] first.rest
  where
  loop acc c
    | token c /= separator || failed c = done (build acc) c
    | otherwise =
        let p = part (next c)
        in loop (A.snoc acc p.node) p.rest

primary :: Cursor -> Parsed Type
primary c
  | failed c = done TInfer c
  | token c == "keyof" =
      let t = primary (enter (next c))
      in leave (done (TKeyOf t.node) t.rest)
  | token c == "{" = arrays (fields (next c))
  | token c == "<" || token c == "(" && (peek c == ")" || peek c == "..." || token (next (next c)) == ":" || token (next (next c)) == "?") =
      let generics = typeParameters c
          ps = parameters generics.rest
          ret = parseType (expect "=>" ps.rest)
      in done (TFunction generics.node ps.node ret.node) ret.rest
  | token c == "(" =
      let t = parseType (next c)
      in arrays (done t.node (expect ")" t.rest))
  | kind c == "number" = arrays (done (TLiteral (token c) TNumber) (next c))
  | kind c == "string" = arrays (done (TLiteral (token c) TString) (next c))
  | kind c == "identifier" =
      let ref = qualifiedName (token c) (next c)
          args = typeArguments ref.rest
      in arrays (done (primitive (index c) ref.node args.node) args.rest)
  | otherwise = done TInfer (problem 1110 "Type expected." c)

qualifiedName :: String -> Cursor -> Parsed String
qualifiedName prefix c
  | token c == "." && not (failed c) =
      let part = next c
      in qualifiedName (prefix <> "." <> token part) (name part)
  | otherwise = done prefix c

arrays :: Parsed Type -> Parsed Type
arrays p
  | not (failed p.rest) && token p.rest == "[" && not (lineBreak p.rest) && peek p.rest == "]" =
      arrays (done (TArray p.node) (next (next p.rest)))
  | not (failed p.rest) && token p.rest == "[" && not (lineBreak p.rest) =
      let key = parseType (next p.rest)
      in arrays (done (TIndexed (index p.rest + 1) p.node key.node) (expect "]" key.rest))
  | otherwise = p

propertyName :: Cursor -> String
propertyName c
  | kind c == "string" = unquote (token c)
  | kind c == "number" = fromMaybe (token c) (map decimal (parseNumber (token c)))
  | otherwise = token c

fields :: Cursor -> Parsed Type
fields = loop []
  where
  loop acc c
    | failed c || eof c || token c == "}" = done (TObject acc) (expect "}" c)
    | token c == ";" = loop acc (next c)
    | otherwise =
        let p = if token c == "readonly" && peek c /= ":" && peek c /= "?" then next c else c
            parsed = member p
            after = if token parsed.rest == "," then next parsed.rest else semi parsed.rest
        in loop (A.snoc acc parsed.node) after
  member p
    | token p == "[" =
        let arg = next p
            key = parseType (expect ":" (name arg))
            value = parseType (expect ":" (expect "]" key.rest))
        in done { at: index arg, numeric: false, kind: IndexKey key.node, name: token arg, ty: value.node, optional: false } value.rest
    | token p == "(" || token p == "<" = signature CallKey p p
    | token p == "new" && (peek p == "(" || peek p == "<") = signature ConstructKey p (next p)
    | otherwise =
        let k = kind p
            a = if k == "string" || k == "number" then next p else name p
            b = eat "?" a
            fn = token b == "(" || token b == "<"
            t = if fn then method b else parseType (expect ":" b)
        in done { at: index p, numeric: k == "number", kind: if fn then MethodKey else NamedKey
                , name: propertyName p, ty: t.node, optional: token a == "?" } t.rest
  signature tag start p =
    let t = method p
    in done { at: index start, numeric: false, kind: tag, name: "", ty: t.node, optional: false } t.rest
  method c =
    let generics = typeParameters c
        ps = parameters generics.rest
        ret = parseType (expect ":" ps.rest)
    in done (TFunction generics.node ps.node ret.node) ret.rest

annotation :: Cursor -> Parsed Type
annotation c
  | token c /= ":" = done TInfer c
  | otherwise =
      let t = parseType (next c)
      in done t.node (erase c t.rest)

parameters :: Cursor -> Parsed (Array Param)
parameters c = separated ")" param (expect "(" c)
  where
  param p =
    let id = eat "..." p
        variadic = token p == "..."
        after = Names.binding id
        optional = token after == "?"
        ann = annotation (eat "?" after)
        rest = if token ann.rest == "=" then unsupported "default parameters" ann.rest else ann.rest
    in done { at: index p, name: token id, ty: ann.node, optional, rest: variadic } (erase after rest)
