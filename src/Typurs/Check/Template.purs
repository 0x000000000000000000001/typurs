module Typurs.Check.Template (reduce, intrinsic, matches, splitLiteral) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..), isJust)
import Data.String (Pattern(..), toLower, toUpper)
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote)
import Typurs.Parser.Enum (parseNumber)
import Typurs.Syntax (TemplatePart, Type(..))

-- Keep the source spelling in the AST for declaration output. Matching
-- and interpolation use the cooked text between substitution markers.
chunk :: Int -> String -> String
chunk trim raw = unquote ("`" <> CU.drop 1 (CU.dropRight trim raw) <> "`")

intrinsic :: (Array Type -> Type) -> String -> Type -> Type
intrinsic union name = go
  where
  transform text = case name of
    "Uppercase" -> toUpper text
    "Lowercase" -> toLower text
    "Capitalize" -> toUpper (CU.take 1 text) <> CU.drop 1 text
    _ -> toLower (CU.take 1 text) <> CU.drop 1 text
  go = case _ of
    TLiteral raw TString -> TLiteral (show (transform (unquote raw))) TString
    TUnion ts -> union (map go ts)
    TNever -> TNever
    _ -> TString

-- Finite literal substitutions form a Cartesian product. Leave broader
-- patterns symbolic so string assignments can be checked without expansion.
reduce :: (Type -> Type) -> String -> Array TemplatePart -> Type
reduce expand head parts =
  let values = case _ of
        TLiteral raw _ -> Just [unquote raw]
        TEnumMember _ _ raw _ -> Just [unquote raw]
        TBoolean -> Just ["false", "true"]
        TNull -> Just ["null"]
        TUndefined -> Just ["undefined"]
        TNever -> Just []
        TUnion ts -> foldl append (Just []) ts
        _ -> Nothing
      append Nothing _ = Nothing
      append (Just acc) t = map (acc <> _) (values t)
      step Nothing _ = Nothing
      step (Just acc) slot = case values slot.ty of
        Just vs | A.length acc * A.length vs <= 4096 ->
          let tail = chunk (if CU.takeRight 1 slot.tail == "`" then 1 else 2) slot.tail
          in Just (A.concatMap (\s -> map (\v -> s <> v <> tail) vs) acc)
        _ -> Nothing
      slots = map (\p -> p { ty = expand p.ty }) parts
      start = chunk 2 head
  in case foldl step (Just [start]) slots of
    -- Every product is already a string literal. Deduplicate strings
    -- before constructing nodes, avoiding a quadratic rendered-type scan.
    Just results -> case map (\s -> TLiteral (show s) TString) (A.nub results) of
      [] -> TNever
      [one] -> one
      ts -> TUnion ts
    Nothing -> case slots of
      [{ ty: TString, tail: "}`" }] | start == "" -> TString
      _ -> TTemplate head slots

splitLiteral :: String -> Array TemplatePart -> String -> Maybe (Array String)
splitLiteral head parts text =
  let prefix = chunk 2 head
      -- A following literal fixes the end of a capture. Adjacent
      -- placeholders each capture one character except for the final one.
      loop i rest acc = case A.index parts i of
        Nothing -> if rest == "" then Just acc else Nothing
        Just slot ->
          let last = i + 1 == A.length parts
              delimiter = chunk (if last then 1 else 2) slot.tail
              n = CU.length delimiter
              stop
                | last && CU.takeRight n rest == delimiter = Just (CU.length rest - n)
                | last = Nothing
                | n == 0 = if CU.length rest == 0 then Nothing else Just 1
                | otherwise = CU.indexOf (Pattern delimiter) rest
          in case stop of
            Nothing -> Nothing
            Just k -> loop (i + 1) (CU.drop (k + n) rest) (A.snoc acc (CU.take k rest))
  in if CU.take (CU.length prefix) text == prefix then loop 0 (CU.drop (CU.length prefix) text) [] else Nothing

matches :: String -> Array TemplatePart -> String -> Boolean
matches head parts text = case splitLiteral head parts text of
  Nothing -> false
  Just captures -> A.all identity (A.zipWith (\p -> accepts p.ty) parts captures)
  where
  accepts t v = case t of
    TString -> true
    TAny -> true
    TNumber -> v /= "" && isJust (parseNumber v)
    TBoolean -> v == "true" || v == "false"
    TNull -> v == "null"
    TUndefined -> v == "undefined"
    TLiteral raw _ -> v == unquote raw
    TEnumMember _ _ raw _ -> v == unquote raw
    TUnion ts -> A.any (flip accepts v) ts
    TTemplate h ps -> matches h ps v
    _ -> false
