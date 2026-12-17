module Typurs.Parser.Nullish (coalescing, literalComparison) where

import Prelude
import Typurs.Parser.Cursor (Cursor, issueAt, index, stream)
import Typurs.Scanner as S
import Typurs.Syntax (Expr(..), Type(..))

-- This diagnostic applies only to a literal directly used as an operand.
-- A parenthesized literal or a cast is a different syntax node in TS.
literalComparison :: Int -> Int -> String -> Expr -> Expr -> Cursor -> Cursor
literalComparison start rhs op left right rest =
  let fresh pos = case _ of
        ArrayLit at _ -> at == pos
        ObjectLit at _ -> at == pos
        Arrow at _ _ _ spec _ -> spec.dynamicThis && at == pos
        Literal at _ (TNamed _ "RegExp" _) -> at == pos
        _ -> false
      result = if op == "===" || op == "==" then "false" else "true"
  in if fresh start left || fresh rhs right then
       issueAt start 2839 ("This condition will always return '" <> result <>
         "' since JavaScript compares objects by reference, not value.") rest
     else rest

-- The expression parser normally discards parentheses. Consult the token
-- boundaries while they are still known, including for nested diagnostics.
coalescing :: Int -> Int -> String -> Expr -> Expr -> Cursor -> Cursor
coalescing start pos op left right rest =
  let text i = S.lexeme (stream rest) i
      grouped i end = i < end && text i == "(" && text (end - 1) == ")"
      mixed inner = (inner == "??" && (op == "||" || op == "&&"))
        || (op == "??" && (inner == "||" || inner == "&&"))
      conflict at a b = issueAt at 5076 ("'" <> a <> "' and '" <> b <> "' operations cannot be mixed without parentheses.") rest
  in case left, right of
    Binary _ _ inner _ _, _ | mixed inner && not (grouped start pos) -> conflict start inner op
    _, Binary _ _ inner _ _ | mixed inner && not (grouped (pos + 1) (index rest)) -> conflict (pos + 1) op inner
    _, _ -> rest
