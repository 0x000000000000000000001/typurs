module ScannerTest where

import Prelude
import Effect (Effect)
import Typurs.Scanner as S

foreign import check :: String -> Boolean -> Effect Unit
foreign import repeated :: Int -> String

invalid :: String -> Int -> String -> Effect Unit
invalid text expected pos =
  let s = S.scan text
  in check text (S.issueCode s == expected && S.issue s /= "" && S.position s (S.issueAt s) == pos)

main :: Effect Unit
main = do
  check "Unicode 15.1 starts" (S.identifierCode 0x2EBF0 true && not (S.identifierCode 0x1C89 true))
  check "identifier continuations" (S.identifierCode 0x30FB false && S.identifierCode 0xFF65 false && not (S.identifierCode 0x30FB true))
  check "identifier limits" (not (S.identifierCode (-1) false) && not (S.identifierCode 0x110000 true))

  let empty = S.scan ""
  check "empty source" (S.count empty == 0 && S.kind empty 0 == "eof" && S.position empty 0 == "1,1")

  let unicode = S.scan "\xFEFF let 𐐀 = '🦀'; /*a\r\nb*/\tπ\x2028β\x2029γ\rδ\n"
  check "UTF-16 offsets" (S.start unicode 1 == 6 && S.end unicode 1 == 8 && S.lexeme unicode 1 == "𐐀")
  check "UTF-16 slices" (S.slice unicode 11 15 == "'🦀'" && S.position unicode 4 == "1,16")
  check "comment and CRLF" (S.position unicode 5 == "2,5" && S.hasLineBreak unicode 5)
  check "Unicode line separators" (S.position unicode 7 == "4,1" && S.position unicode 8 == "5,1")
  check "EOF" (S.hasLineBreak unicode 9 && S.position unicode 9 == "6,1" && S.kind unicode (-1) == "eof" && S.lexeme unicode 42 == "")

  -- Revisit spellings after lookahead and collisions, including both
  -- UTF-16 halves of an astral letter and an escaped identifier.
  let words = S.scan ("α + β + \\u03B3 + 𐐀 + " <> repeated 300)
      first = S.lexeme words 0
      decodedName = S.lexeme words 4
      large = S.lexeme words 8
  check "token spelling aliases" (first == "α" && decodedName == "γ" && large == repeated 300)
  check "lookahead revisits" (S.lexeme words 6 == "𐐀" && S.lexeme words 4 == decodedName && S.lexeme words 0 == first)
  check "raw escaped spelling" (S.slice words (S.start words 4) (S.end words 4) == "\\u03B3")
  check "lookahead outside source" (S.lexeme words (-1) == "" && S.lexeme words (S.count words) == "" && S.lexeme words 8 == large)
  check "independent streams" (S.lexeme (S.scan "β") 0 == "β" && S.lexeme words 0 == first)

  let numbers = S.scan "0xFe_CA 0o72 0b10_11 12_345n .5 1. 3.14e-2"
  check "numeric bases and suffixes" (S.count numbers == 7 && S.lexeme numbers 3 == "12_345n" && S.kind numbers 6 == "number")

  let tokens = S.scan "#!/bin/ts\nclass C<T<U>> { #x = a?.b ??= 3 ** 4; }"
  check "hashbang and nested types" (S.lexeme tokens 0 == "class" && S.lexeme tokens 6 == ">" && S.lexeme tokens 7 == ">")
  check "private names and operators" (S.kind tokens 9 == "identifier" && S.lexeme tokens 9 == "#x" && S.lexeme tokens 12 == "?." && S.lexeme tokens 14 == "??=" && S.lexeme tokens 16 == "**")
  let escaped = S.scan "\\u0061 \\u{10400} x\\u200c"
  check "escaped identifiers" (S.count escaped == 3 && S.lexeme escaped 0 == "a" &&
    S.lexeme escaped 1 == "𐐀" && S.lexeme escaped 2 == "x\x200c" && S.issueCode escaped == 0)
  check "source span of escaped name" (S.escapedIdentifier escaped 1 &&
    S.slice escaped (S.start escaped 1) (S.end escaped 1) == "\\u{10400}" && S.position escaped 2 == "1,18")

  let literals = S.scan "const rx = /[\\/]/gi; a / b; '\\''; `raw ${{ a: '}' }.a + `${b}`}!`"
  check "regex vs division" (S.kind literals 3 == "regex" && S.lexeme literals 6 == "/")
  check "escaped strings" (S.lexeme literals 9 == "'\\''")
  check "nested templates" (S.kind literals 11 == "template" && S.count literals == 12 && S.issue literals == "")

  invalid "'dangling\n" 1002 "1,10"
  invalid "/* no end" 1010 "1,10"
  invalid "/nothing" 1161 "1,1"
  invalid "`bad" 1160 "1,5"
  invalid "'\\x0g'" 1125 "1,5"
  invalid "'\\u000'" 1125 "1,7"
  invalid "'\\u{}'" 1125 "1,5"
  invalid "'\\u{110000}'" 1198 "1,5"
  invalid "'\\u{abc'" 1199 "1,8"
  invalid "00012" 1121 "1,1"
  invalid "00019" 1489 "1,1"
  invalid "'\\08'" 1487 "1,2"
  invalid "'\\8'" 1488 "1,2"
  check "octal escape suggestion" (S.issue (S.scan "'\\477'") == "Octal escape sequences are not allowed. Use the syntax '\\x27'.")
  check "octal literal suggestion" (S.issue (S.scan "00012") == "Octal literals are not allowed. Use the syntax '0o12'.")
  invalid "1e+" 1124 "1,4"
  invalid "0x" 1125 "1,3"
  invalid "0b_" 6188 "1,3"
  invalid "1__2" 6189 "1,3"
  invalid "1abc" 1351 "1,2"
  invalid "🦀" 1127 "1,1"

  let long = S.scan ("`" <> repeated 4000000 <> "`")
  check "long template" (S.count long == 1 && S.end long 0 == 4000002)
  let shared = S.scan (repeated 256 <> " + " <> repeated 1024)
      held = S.lexeme shared 2
      other = S.slice shared 0 256
  check "stable source aliases" (held == repeated 1024 && other == repeated 256 && S.lexeme shared 2 == held)
  check "clamped slices" (S.slice shared (-1) 1 == "x" && S.slice shared 3 2 == "" && S.slice shared 1282 5000 == "x")
  check "surrogate boundary" (S.slice unicode 12 13 <> S.slice unicode 13 14 == "🦀")

  let template = S.scanProgram "`a ${x} b ${y + 1} c`"
  check "head with delimiters" (S.kind template 0 == "templateHead" && S.lexeme template 0 == "`a ${")
  check "middle and expression" (S.kind template 2 == "templateMiddle" && S.lexeme template 2 == "} b ${" && S.lexeme template 4 == "+")
  check "tail" (S.kind template 6 == "templateTail" && S.lexeme template 6 == "} c`")
  let nested = S.scanProgram "`${{ key: `inner ${x}` }.key}!`"
  check "nested substitutions" (S.kind nested 4 == "templateHead" && S.kind nested 6 == "templateTail" && S.lexeme nested 7 == "}" && S.kind nested 10 == "templateTail")
  let plain = S.scanProgram "`literal \\${x} and \\``"
  check "escaped interpolation and backtick" (S.count plain == 1 && S.kind plain 0 == "template" && S.issueCode plain == 0)
  let rx = S.scanProgram "`${/}/.test('}')} ${a /*}*/ / 2}`"
  check "regex, strings, comments and division" (S.kind rx 1 == "regex" && S.kind rx 7 == "templateMiddle" && S.lexeme rx 9 == "/" && S.kind rx 11 == "templateTail")
  check "unterminated raw chunk" (S.issueCode (S.scanProgram "`x${y}z") == 1160)
