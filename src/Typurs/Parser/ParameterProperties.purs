module Typurs.Parser.ParameterProperties (property, declareFields, initialize) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (joinWith)
import Typurs.Parser.Cursor (Cursor(..))
import Typurs.Parser.Types (ClassParameter)
import Typurs.References (namespaceSites)
import Typurs.Scanner as S
import Typurs.Syntax (ClassMember, Expr(..), Stmt(..), Type(..))

property :: ClassParameter -> Maybe ClassMember
property p
  | p.start < 0 || p.param.name == "constructor" || p.param.rest = Nothing
  | otherwise =
      let param = p.param
          optional = case param.pattern of
            Just (Binary _ _ "=" _ _) -> false
            _ -> param.optional
      in Just
        { decorators: [], paramDecorators: [], start: p.start, at: param.at, name: param.name, numeric: false, isStatic: false
        , parameter: p.start, access: p.access, readonly: p.readonly, override: p.override
        , optional, literalName: false, definite: false, declared: false, method: false, bivariant: false, constructor: false, abstract: false
        , accessor: "", indexKey: TInfer, computed: TInfer, keyExpr: Nothing, ty: param.ty, value: Missing param.at
        }

-- Class edits are discovered after parsing their enclosing body. Merge
-- zero-width insertions into the descending list of token erasures.
insert :: Int -> String -> Cursor -> Cursor
insert pos text (Cursor s i d keep f h) =
  let parts = List.span (\e -> e.lo >= pos) h.edits
      edit = { lo: pos, hi: pos, text }
  in Cursor s i d keep f (h { edits = parts.init <> Cons edit parts.rest })

-- Native fields are defined before the other instance fields. Parameter
-- values are not copied until the constructor body begins executing.
declareFields :: Int -> Array ClassMember -> Cursor -> Cursor
declareFields open members c@(Cursor s _ _ keep _ _)
  | not keep = c
  | otherwise = case A.filter (\m -> m.parameter >= 0) members of
      [] -> c
      fields -> insert (S.end s open) (joinWith "" (map (\f -> f.name <> ";") fields)) c

initialize :: Boolean -> Int -> Array ClassMember -> Array Stmt -> Cursor -> Cursor
initialize derived open properties body c@(Cursor s _ _ keep _ _) = case unit of
  _ | not keep || A.null properties -> c
    | derived -> foldl wrap c (namespaceSites (Set.singleton "super") body)
    | otherwise ->
        let after = prologue open body
            separator = if after == open || S.lexeme s after == ";" then "" else ";"
        in insert (S.end s after) (separator <> statements) c
  where
  assignments = map (\m -> "this." <> m.name <> " = " <> m.name) properties
  statements = "\n" <> joinWith ";\n" assignments <> ";\n"
  prologue prev items = case A.uncons items of
    Just { head: Expression (Literal at _ TString), tail } | at == prev + 1 ->
      prologue (if S.lexeme s (at + 1) == ";" then at + 1 else at) tail
    _ -> prev

  -- Direct constructor calls can be followed by ordinary statements.
  -- Wrap other calls so a conditional or nested super executes its
  -- assignments on precisely the path that initializes this receiver.
  -- Parentheses inside comments, strings and templates are not tokens.
  closing depth i
    | i >= S.count s = i
    | otherwise = case S.lexeme s i of
        "(" -> closing (depth + 1) (i + 1)
        ")" | depth == 0 -> i
        ")" -> closing (depth - 1) (i + 1)
        _ -> closing depth (i + 1)
  -- Once a top-level super call has completed, another one cannot
  -- initialize the receiver again. Keep subsequent calls unchanged.
  direct = A.findMap (case _ of
    Expression (Call start (Identifier token "super") _ _) | start == token -> Just start
    _ -> Nothing) body
  wrap cursor site
    | Just at <- direct, site.at > at = cursor
    | S.lexeme s (site.at + 1) /= "(" = cursor
    | otherwise =
        let end = closing 0 (site.at + 2)
            suffix = ", " <> joinWith ", " assignments <> ", this)"
        in case S.lexeme s (end + 1) of
          ";" | direct == Just site.at -> insert (S.end s (end + 1)) statements cursor
          "}" | direct == Just site.at -> insert (S.end s end) (";" <> statements) cursor
          _ -> insert (S.end s end) suffix (insert (S.start s site.at) "(" cursor)
