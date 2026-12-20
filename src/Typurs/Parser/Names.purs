module Typurs.Parser.Names (binding, parameter, reference, strictWord, typeName, declaration, keyword) where

import Prelude
import Data.String.CodeUnits as CU
import Typurs.Parser.Cursor (Cursor, history, issue, name, token)

-- IdentifierName includes keywords in property position. Check only identifiers
-- that introduce a binding or refer to one, never `obj.default` or `{ let: 1 }`.
keyword :: String -> Boolean
keyword word = case word of
  "break" -> true
  "case" -> true
  "catch" -> true
  "class" -> true
  "const" -> true
  "continue" -> true
  "debugger" -> true
  "default" -> true
  "delete" -> true
  "do" -> true
  "else" -> true
  "enum" -> true
  "export" -> true
  "extends" -> true
  "false" -> true
  "finally" -> true
  "for" -> true
  "function" -> true
  "if" -> true
  "import" -> true
  "in" -> true
  "instanceof" -> true
  "new" -> true
  "null" -> true
  "return" -> true
  "super" -> true
  "switch" -> true
  "this" -> true
  "throw" -> true
  "true" -> true
  "try" -> true
  "typeof" -> true
  "var" -> true
  "void" -> true
  "while" -> true
  "with" -> true
  _ -> false

reserved :: String -> Boolean
reserved word = case word of
  "implements" -> true
  "interface" -> true
  "let" -> true
  "package" -> true
  "private" -> true
  "protected" -> true
  "public" -> true
  "static" -> true
  "yield" -> true
  _ -> false

predefined :: String -> Boolean
predefined word = case word of
  "any" -> true
  "unknown" -> true
  "never" -> true
  "number" -> true
  "string" -> true
  "boolean" -> true
  "bigint" -> true
  "symbol" -> true
  "object" -> true
  "undefined" -> true
  _ -> false

strictWord :: Boolean -> Boolean -> String -> Cursor -> Cursor
strictWord inClassScope writes word c
  | (history c).declarationFile = c
  | reserved word =
      let inClass = inClassScope || (history c).inClass
          reason = if inClass then "Class definitions are automatically in strict mode."
                   else "Modules are automatically in strict mode."
      in issue (if inClass then 1213 else 1214)
        ("Identifier expected. '" <> word <> "' is a reserved word in strict mode. " <> reason) c
  | writes && (word == "eval" || word == "arguments") =
      let inClass = inClassScope || (history c).inClass
          reason = if inClass then "Class definitions are automatically in strict mode."
                   else "Modules are automatically in strict mode."
      in issue (if inClass then 1210 else 1215) ("Invalid use of '" <> word <> "'. " <> reason) c
  | otherwise = c

strict :: Boolean -> Boolean -> Cursor -> Cursor
strict inClassScope writes c
  | (history c).declarationFile = c
  | otherwise = strictWord inClassScope writes (token c) c

reference :: Cursor -> Cursor
reference = name <<< strict false false

binding :: Cursor -> Cursor
binding = name <<< strict false true

parameter :: Boolean -> Cursor -> Cursor
parameter inClass c
  | CU.take 1 (token c) == "#" = name (issue 18009 "Private identifiers cannot be used as parameters." c)
  | otherwise = name (strict inClass true c)

declaration :: String -> Cursor -> Cursor
declaration _ c | CU.take 1 (token c) == "#" = name (issue 18029 "Private identifiers are not allowed in variable declarations." c)
declaration storage c =
  let checked = strict false true c
  in if token c == "let" && (storage == "let" || storage == "const") then
       name (issue 2480 "'let' is not allowed to be used as a name in 'let' or 'const' declarations." checked)
     else name checked

typeName :: Int -> String -> Cursor -> Cursor
typeName code label c =
  let checked = strict (code == 2414) (code == 2414 || code == 2431) c
  in if predefined (token c) then
       issue code (label <> " name cannot be '" <> token c <> "'.") checked
     else checked
