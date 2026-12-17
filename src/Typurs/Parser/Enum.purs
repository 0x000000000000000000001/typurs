module Typurs.Parser.Enum (enumDecl, module Numbers) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.Map as Map
import Data.String (Pattern(..), joinWith)
import Data.String.CodeUnits as CU
import Typurs.Parser.EnumConstant (EnumValue(..), initializer, literal)
import Typurs.Parser.EnumConstant (decimal, parseNumber) as Numbers
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
  ( Cursor(..), Parsed, addExport, done, eat, eof, expect, failed, history, index
  , kind, name, next, problem, replaceSpan, token, unsupported
  )
import Typurs.Syntax (FieldKind(..), Expr(..), Stmt(..), Type(..))

type Member =
  { key :: String, quoted :: String, literal :: String, numeric :: Boolean }

-- An enum binds both a type alias and an initialized, read-only value. The
-- replacement edit owns the actual JavaScript initializer and reverse mapping.
enumDecl :: Cursor -> Cursor -> Parsed (Array Stmt)
enumDecl start id =
  let owner = token id
      at = index id
      exported = token start == "export"
      first = expect "{" (ownerName (Names.typeName 2431 "Enum" id))
      parsed = members owner first (Just 0.0) Map.empty Nil
      after = if (history start).declarationFile then parsed.rest else eat ";" parsed.rest
      field m =
        let ty = TEnumMember ((history start).namespacePath <> owner) m.key m.literal (if m.numeric then TNumber else TString)
        in { at, numeric: false, kind: NamedKey, name: m.key, ty, optional: false }
      fields = map field parsed.node
      alias = Alias at owner [] (TUnion (map _.ty fields)) false
      value = Var at "ambient" owner (TObject fields) (Missing at)
      edited = case start of
        Cursor _ _ _ true _ -> replaceSpan start after (emitEnum (exported && (history start).namespaceDepth == 0) owner parsed.node)
        _ -> after
  in if failed parsed.rest then done [] parsed.rest
     else done [alias, value] (if exported then addExport owner edited else edited)

-- The emitted binding is a JavaScript identifier in strict mode. A keyword
-- is legal as a member name, but cannot be used as the enum binding.
ownerName :: Cursor -> Cursor
ownerName id =
  let word = token id
      reserved = A.elem word
        [ "await", "break", "case", "catch", "class", "const", "continue", "debugger"
        , "default", "delete", "do", "else", "enum", "export", "extends", "false"
        , "finally", "for", "function", "if", "implements", "import", "in", "instanceof"
        , "interface", "let", "new", "null", "package", "private", "protected", "public"
        , "return", "static", "super", "switch", "this", "throw", "true", "try", "typeof"
        , "var", "void", "while", "with", "yield"
        ]
  in if reserved then problem 1359 ("Identifier expected. '" <> word <> "' is a reserved word that cannot be used here.") id
     else if CU.take 1 word == "#" then problem 1003 "Identifier expected." id
     else if CU.contains (Pattern "\\") word then unsupported "escaped enum binding names" id
     else name id

members :: String -> Cursor -> Maybe Number -> Map.Map String EnumValue -> List Member -> Parsed (Array Member)
members owner c auto names acc
  | failed c = done [] c
  | token c == "}" = done (A.fromFoldable (List.reverse acc)) (next c)
  | eof c = done [] (expect "}" c)
  | kind c == "number" = done [] (problem 2452 "An enum member cannot have a numeric name." c)
  | kind c /= "identifier" && kind c /= "string" = done [] (problem 1132 "Enum member expected." c)
  | otherwise =
      let raw = token c
          quoted = kind c == "string"
          key = if quoted then CU.drop 1 (CU.dropRight 1 raw) else raw
          parsed = initializer { owner, current: key, values: names } auto c
          after = parsed.rest
          spelling = if quoted then raw else "\"" <> raw <> "\""
          more numeric =
            Cons { key, quoted: spelling, literal: literal parsed.node, numeric } acc
          rest = eat "," after
          seen = Map.insert key parsed.node names
      in if not quoted && CU.take 1 key == "#" then
           done [] (problem 18024 "An enum member cannot be named with a private identifier." c)
         else if CU.contains (Pattern "\\") key then done [] (unsupported "escaped enum member names" c)
         else if quoted && numericName key then done [] (problem 2452 "An enum member cannot have a numeric name." c)
         else if Map.member key names then done [] (problem 2300 ("Duplicate identifier '" <> key <> "'.") c)
         else if failed after then done [] after
         else if eof after then done [] (expect "}" after)
         else if token after /= "," && token after /= "}" then
           if token (next c) == "=" then done [] (unsupported "computed enum initializers" after)
           else done [] (problem 1357 "An enum member name must be followed by a ',', '=', or '}'." after)
         else case parsed.node of
           Text _ -> members owner rest Nothing seen (more false)
           Numeric n -> members owner rest (Just (n + 1.0)) seen (more true)

numericName :: String -> Boolean
numericName key = case Number.fromString key of
  Just n -> Numbers.decimal n == key
  Nothing -> false

-- Numeric members receive both mappings, including last-writer-wins for
-- repeated values. Strings receive only the forward mapping.
emitEnum :: Boolean -> String -> Array Member -> String
emitEnum exported owner items =
  let assign m =
        let forward = owner <> "[" <> m.quoted <> "] = " <> m.literal
        in if m.numeric then "    " <> owner <> "[" <> forward <> "] = " <> m.quoted <> ";"
           else "    " <> forward <> ";"
      prefix = if exported then "export " else ""
  in prefix <> "var " <> owner <> ";\n(function (" <> owner <> ") {\n"
      <> joinWith "\n" (map assign items)
      <> "\n})(" <> owner <> " || (" <> owner <> " = {}));"
