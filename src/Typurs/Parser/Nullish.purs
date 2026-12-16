module Typurs.Parser.Nullish (coalescing) where

import Prelude
import Typurs.Parser.Cursor (Cursor, issueAt, index, stream)
import Typurs.Scanner as S
import Typurs.Syntax (Expr(..), Type(..))

data Outcome = Always | Never | Sometimes

-- This is a syntactic reachability diagnostic, independent of flow types.
outcome :: Expr -> Outcome
outcome = case _ of
  Literal _ _ TNull -> Always
  Literal _ _ TUndefined -> Always
  Identifier _ _ -> Sometimes
  Member _ _ _ -> Sometimes
  Index _ _ _ -> Sometimes
  Call _ _ _ _ -> Sometimes
  New _ _ _ _ -> Sometimes
  Chain _ _ _ -> Sometimes
  Unary _ "nonNull" _ -> Sometimes
  Unary _ "await" _ -> Sometimes
  Cast _ value _ -> outcome value
  Satisfies _ value _ -> outcome value
  Binary _ "??" a b -> case outcome a, outcome b of
    Never, _ -> Never
    _, Never -> Never
    Always, Always -> Always
    _, _ -> Sometimes
  Binary _ op _ _ | op == "||" || op == "&&" || op == "=" -> Sometimes
  Conditional _ _ a b -> case outcome a, outcome b of
    Never, Never -> Never
    Always, Always -> Always
    _, _ -> Sometimes
  _ -> Never

-- The expression parser normally discards parentheses. Consult the token
-- boundaries while they are still known, including for nested diagnostics.
coalescing :: Int -> Int -> String -> Expr -> Expr -> Cursor -> Cursor
coalescing start pos op left right rest =
  let text i = S.lexeme (stream rest) i
      skip i end = if i < end && text i == "(" && text (end - 1) == ")" then skip (i + 1) (end - 1) else i
      grouped i end = i < end && text i == "(" && text (end - 1) == ")"
      mixed inner = (inner == "??" && (op == "||" || op == "&&"))
        || (op == "??" && (inner == "||" || inner == "&&"))
      conflict at a b = issueAt at 5076 ("'" <> a <> "' and '" <> b <> "' operations cannot be mixed without parentheses.") rest
      checked = case left, right of
        Binary _ inner _ _, _ | mixed inner && not (grouped start pos) -> conflict start inner op
        _, Binary _ inner _ _ | mixed inner && not (grouped (pos + 1) (index rest)) -> conflict (pos + 1) op inner
        _, _ -> rest
  in if op /= "??" then checked else case outcome left of
       Never -> issueAt (skip start pos) 2869 "Right operand of ?? is unreachable because the left operand is never nullish." checked
       Always -> issueAt (skip start pos) 2871 "This expression is always nullish." checked
       Sometimes -> checked
