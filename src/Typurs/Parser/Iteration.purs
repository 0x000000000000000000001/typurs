module Typurs.Parser.Iteration (declarator, forLoop, sequenceExpr) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Parser.Cursor
import Typurs.Parser.Types (annotation, bindingPattern)
import Typurs.Syntax (assertedEnd, Expr(..), Stmt(..))

type ExpressionParser = Cursor -> Parsed Expr

-- Commas delimit declarators and arguments, but are operators in a
-- traditional for statement's test and increment expressions.
sequenceExpr :: ExpressionParser -> ExpressionParser
sequenceExpr parse start = loop (parse start)
  where
  loop left
    | failed left.rest || token left.rest /= "," = left
    | otherwise =
        let right = parse (next left.rest)
        in loop (done (Binary (index start) (index left.rest + 1) "," left.node right.node) right.rest)

-- An initializer in a for header excludes an unparenthesized "in".
-- Defaults nested in a binding pattern still admit the full expression.
declarator :: ExpressionParser -> ExpressionParser -> String -> Cursor -> Parsed Stmt
declarator expression initializer storage id =
  let pattern = bindingPattern expression storage id
      marker = pattern.rest
      definite = case pattern.node of
        Identifier _ _ -> token marker == "!" && not (lineBreak marker)
        _ -> false
      after = if definite then erase marker (next marker) else marker
      ann = annotation after
      checked
        | not definite = ann.rest
        | (history id).declarationFile = issueAt (index marker) 1255
            "A definite assignment assertion '!' is not permitted in this context." ann.rest
        | token ann.rest == "=" = issueAt (index marker) 1263
            "Declarations with initializers cannot also have definite assignment assertions." ann.rest
        | token after /= ":" = issueAt (index marker) 1264
            "Declarations with definite assignment assertions must also have type annotations." ann.rest
        | otherwise = ann.rest
      value = if token checked == "=" then initializer (next checked)
              else done ((if definite then assertedEnd else Missing) (index checked)) checked
      stmt = case pattern.node of
        Identifier at name -> Var at storage name ann.node value.node
        target -> Destructure storage target ann.node value.node
  in done stmt value.rest

targetOf :: Int -> Array Stmt -> Expr
targetOf at declarations = case A.head declarations of
  Just (Var pos _ name _ _) -> Identifier pos name
  Just (Destructure _ pattern _ _) -> pattern
  _ -> Missing at

forLoop :: ExpressionParser -> ExpressionParser -> (Cursor -> Parsed Stmt) -> Boolean -> Cursor -> Parsed Stmt
forLoop expression noIn statement async start =
  let keyword = token start
      declared = A.elem keyword ["const", "let", "var"]
      storage = if declared then keyword else ""
      id = if declared then next start else start
      -- "of" can itself be the variable in "for (var of of values)".
      empty = token id == "in" || token id == ";" ||
        (token id == "of" && kind (next id) == "identifier" &&
          (peek id /= "of" || peek (next id) == ")"))
      init = if declared then
               if empty then done [] (issueAfter (index start) 1123 "Variable declaration list cannot be empty." id)
               else declarations storage [] id
             else done [] start
      left = if declared then done (targetOf (index id) init.node) init.rest
             else if token start == ";" then done (Missing (index start)) start
             else
               let result = sequenceExpr noIn start
               in if failed result.rest && (token start == "{" || token start == "[")
                    then bindingPattern expression "" start
                    else result
      separator = token left.rest
      ofValues = separator == "of"
  in if async && not ofValues then done (Block []) (expect "of" left.rest)
     else if ofValues || separator == "in" then
       let after = if not async && not declared && ofValues && token id == "async"
                   then issueAt (index id) 1106 "The left-hand side of a 'for...of' statement may not be 'async'." left.rest
                   else left.rest
           collection = if ofValues then expression (next after) else sequenceExpr expression (next after)
           body = statement (expect ")" collection.rest)
       in done (ForEach {ofValues, async, collectionAt: index (next after)} (index id) storage left.node init.node collection.node [body.node]) body.rest
     else if declared && token left.rest == "[" then
       let comma = syntaxError 1005 "',' expected." left.rest
           afterOpen = next comma
           skipToClose p
             | eof p || token p == "]" || token p == ")" || token p == ";" = p
             | otherwise = skipToClose (next p)
           recovered = if A.elem (kind afterOpen) ["identifier"] || token afterOpen == "{" || token afterOpen == "[" || token afterOpen == "]"
                       then skipToClose afterOpen
                       else skipToClose (syntaxError 1181 "Array element destructuring pattern expected." afterOpen)
           afterBracket = if token recovered == "]" then next (syntaxError 1005 "';' expected." recovered) else expect ";" recovered
       in done (Block []) afterBracket
     else
       let initial = if declared then init.node else [Expression left.node]
           testAt = expect ";" left.rest
           test = optional ";" testAt
           update = optional ")" (expect ";" test.rest)
           body = statement (expect ")" update.rest)
       in done (Loop initial {at: index testAt, expr: test.node} update.node [body.node]) body.rest
  where
  optional stop c = if token c == stop then done (Missing (index c)) c else sequenceExpr expression c
  declarations storage nodes c =
    let parsed = declarator expression noIn storage c
        more = A.snoc nodes parsed.node
        after = parsed.rest
    in if failed after || token after /= "," then done more after
       else if A.elem (peek after) [";", "in"] then done more (next (issue 1009 "Trailing comma not allowed." after))
       else declarations storage more (next after)
