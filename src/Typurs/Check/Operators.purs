module Typurs.Check.Operators (binary, unary, member, index) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), isJust)
import Data.String.CodeUnits as CU
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignable, intersect)
import Typurs.Check.Scope (Typed, invalid, ok)
import Typurs.Check.Types
import Typurs.Syntax (Expr(..), Type(..))

unary :: Definitions -> String -> Type -> Type
unary defs op operand = case op of
  "nonNull" -> case resolve defs operand of
    TNull -> TNever
    TUndefined -> TNever
    TUnknown -> TObject []
    TUnion ts -> union (A.filter (\t -> case resolve defs t of
      TNull -> false
      TUndefined -> false
      _ -> true) ts)
    _ -> operand
  "!" -> TBoolean
  "typeof" -> TString
  "void" -> TUndefined
  "delete" -> TBoolean
  "-" -> case operand of
    TLiteral n TNumber -> TLiteral ("-" <> n) TNumber
    _ -> TNumber
  _ -> TNumber

binary :: Definitions -> String -> Expr -> Type -> Expr -> Type -> Typed
binary defs op a x b y =
  let left = widen (apparent defs x)
      right = widen (apparent defs y)
      label = "'" <> render left <> "' and '" <> render right <> "'"
      arithmetic side at code = diagnostic at code ("The " <> side <> "-hand side of an arithmetic operation must be of type 'any', 'number', 'bigint' or an enum type.")
      unsupported = invalid (diagnostic (first a) 2365 ("Operator '" <> op <> "' cannot be applied to types " <> label <> "."))
      numeric t = assignable defs t TNumber
  in case op of
    "+" -> case left, right of
      TString, _ -> ok TString
      _, TString -> ok TString
      _, _ | isAny left || isAny right -> ok TAny
      _, _ | assignable defs left TString || assignable defs right TString -> ok TString
      _, _ | numeric left && numeric right -> ok TNumber
      _, _ -> unsupported
    "&&" -> ok y
    "||" -> ok (union [x, y])
    "??" ->
      let present t = case t of
            TNull -> false
            TUndefined -> false
            _ -> true
      in case left of
        TUnion ts -> ok (union (A.snoc (A.filter present ts) y))
        _ -> ok (if present left then x else y)
    _ | A.elem op ["==", "===", "!=", "!=="] ->
        let precise = case x, y of
              TEnumMember aName _ _ _, TEnumMember bName _ _ _ -> aName == bName
              TEnumMember _ _ _ _, _ -> true
              _, TEnumMember _ _ _ _ -> true
              _, _ -> false
            lhs = if precise then x else left
            rhs = if precise then y else right
            pair = "'" <> render lhs <> "' and '" <> render rhs <> "'"
        in if assignable defs lhs rhs || assignable defs rhs lhs ||
              A.elem (render lhs) ["null", "undefined"] || A.elem (render rhs) ["null", "undefined"]
           then ok TBoolean
           else { ty: TBoolean, errors: [ diagnostic (first a) 2367 ("This comparison appears to be unintentional because the types " <> pair <> " have no overlap.") ] }
    _ | A.elem op ["<", ">", "<=", ">="] ->
        if assignable defs left right || assignable defs right left then ok TBoolean else unsupported
    _ | op == "in" || op == "instanceof" -> ok TBoolean
    _ ->
      let lhs = if numeric left then [] else [arithmetic "left" (first a) 2362]
          rhs = if numeric right then [] else [arithmetic "right" (first b) 2363]
      in { ty: TNumber, errors: lhs <> rhs }

member :: Definitions -> Boolean -> Int -> Expr -> Type -> String -> Typed
member defs strict at obj root name =
  let receiver = apparent defs root
      label = case obj of
        Identifier _ n -> "'" <> n <> "'"
        Member _ (Identifier _ n) key -> "'" <> n <> "." <> key <> "'"
        _ -> "Object"
      problem code suffix = invalid (diagnostic (first obj) code (label <> suffix))
      nullish values =
        let hasNull = A.any (\t -> case resolve defs t of
              TNull -> true
              _ -> false) values
            hasUndefined = A.any (\t -> case resolve defs t of
              TUndefined -> true
              _ -> false) values
        in if hasNull && hasUndefined then problem 18049 " is possibly 'null' or 'undefined'."
           else if hasNull then problem 18047 " is possibly 'null'."
           else if hasUndefined then problem 18048 " is possibly 'undefined'."
           else access 0 root
  in case receiver of
    TUnion ts -> nullish ts
    TUnknown -> problem 18046 " is of type 'unknown'."
    TNull -> problem 18047 " is possibly 'null'."
    TUndefined -> problem 18048 " is possibly 'undefined'."
    _ -> access 0 root
  where
  error = invalid (diagnostic at 2339 ("Property '" <> name <> "' does not exist on type '" <> render root <> "'."))
  access depth ty
    | depth > 64 = error
    | otherwise = case widen (apparent defs ty) of
        TAny -> ok TAny
        TInfer -> ok TAny
        TNever -> ok TNever
        TObject fs -> case propertyField defs name fs of
          Just field -> ok (optional (field.optional || strict && not (isNamed field)) field.ty)
          Nothing | name == "toString" -> ok (TFunction [] [] TString)
          Nothing -> error
        TUnion ts ->
          let results = map (access (depth + 1)) ts
          in if A.any (\t -> not (A.null t.errors)) results then error
             else ok (union (map _.ty results))
        TIntersection ts -> case intersect defs ts of
          TObject fs -> access (depth + 1) (TObject fs)
          _ -> error
        receiver -> case Library.member receiver name of
          Just builtin -> ok builtin
          Nothing | name == "toString" -> ok (TFunction [] [] TString)
          Nothing -> error

index :: Definitions -> Boolean -> Int -> Expr -> Type -> Type -> Typed
index defs strict at key obj ty = case widen (apparent defs obj) of
  TAny -> ok TAny
  TArray t -> atNumber t
  TString -> atNumber TString
  TObject fs | isJust (enumName fs) && A.any numericMember fs && numericKey -> ok (optional strict TString)
  _ | isKeyOf defs obj ty -> ok (TIndexed (first key) obj ty)
  base | Just t <- project (resolve defs) base (apparent defs ty) -> ok (optional (strict && unchecked base (apparent defs ty)) t)
  _ | not (validKey (apparent defs ty)) ->
    invalid (diagnostic (first key) 2538 ("Type '" <> render ty <> "' cannot be used as an index type."))
  _ -> invalid (diagnostic at 7053 ("Element implicitly has an 'any' type because expression of type '" <> render (widen ty) <> "' can't be used to index type '" <> render obj <> "'."))
  where
  unchecked base k = case base, k of
    _, TUnion keys -> A.any (unchecked base) keys
    TUnion parts, _ -> A.any (\p -> unchecked (resolve defs p) k) parts
    TObject fs, TLiteral raw _ -> not (isJust (fieldNamed (unquote raw) fs))
    TObject _, _ -> true
    _, _ -> false
  numericMember f = case f.ty of
    TEnumMember _ _ _ TNumber -> true
    _ -> false
  numericKey = case ty of
    TLiteral raw TString ->
      let digits = CU.toCharArray (unquote raw)
      in not (A.null digits) && A.all (\c -> c >= '0' && c <= '9') digits
    _ -> assignable defs ty TNumber
  atNumber t = case ty of
    _ | numericKey -> ok (optional strict t)
    TLiteral value TString -> member defs strict (first key) key obj (unquote value)
    _ -> invalid (diagnostic (first key) 7015 "Element implicitly has an 'any' type because index expression is not of type 'number'.")
