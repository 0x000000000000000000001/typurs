module Typurs.Scanner
  ( Stream, scan, scanProgram, scanSource, shareStream, templateErrors, count, lexeme, tokenText, isToken, escapedIdentifier, hasEscaped, kind, tokenTag, start, end, position, lineStart, slice, hasLineBreak, containsAny
  , issue, issueAt, issueCode, positionAt, javascriptWhitespace
  , declarationRange, white, regexAt, unitAt, codePoint, identifierCode, digit, hexValue, hexEscape
  ) where

import Prelude
import Data.Array as A
import Data.String (Pattern(..), contains, joinWith)
import Data.Int (hexadecimal, toStringAs)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String.CodeUnits as CU
import Typurs.Literal as Literal
import Typurs.Syntax (Diagnostic)
import Typurs.Unicode as Unicode

-- Offsets count UTF-16 code units. Token indices exclude trivia, and index
-- (count s) is a zero-width EOF token, even in an empty source file.
foreign import data Stream :: Type
foreign import count :: Stream -> Int
foreign import start :: Stream -> Int -> Int
foreign import end :: Stream -> Int -> Int
foreign import lineStart :: Stream -> Int -> Int
foreign import positionAt :: Stream -> Int -> String
foreign import slice :: Stream -> Int -> Int -> String
foreign import hasLineBreak :: Stream -> Int -> Boolean
foreign import hasEscaped :: Stream -> Boolean
foreign import issueCode :: Stream -> Int

foreign import data Builder :: Type
foreign import newBuilder :: String -> Builder
foreign import builderSource :: Builder -> Stream
foreign import pushToken :: Builder -> Int -> Int -> Int -> Builder
foreign import pushRegex :: Builder -> Builder
foreign import stopBuilder :: Builder -> Int -> Int -> Builder
foreign import freezeBuilder :: Builder -> Stream
foreign import builderCount :: Builder -> Int
foreign import builderTag :: Builder -> Int -> Int
foreign import builderTokenText :: Builder -> Int -> String
foreign import shareStream :: Stream -> Stream
foreign import regexAt :: Stream -> Int -> Int
foreign import tokenText :: Stream -> Int -> String
foreign import tokenEquals :: Stream -> Int -> String -> Boolean
foreign import containsAny :: Stream -> Array String -> Boolean
foreign import tokenTag :: Stream -> Int -> Int
foreign import unitAt :: Stream -> Int -> Char
foreign import size :: Stream -> Int
foreign import codePoint :: Stream -> Int -> Int

position :: Stream -> Int -> String
position s i = positionAt s (start s i)

-- Keep the span in the original spelling, including both halves of a
-- surrogate pair. Names in the symbol table use the decoded spelling.
escapedIdentifier :: Stream -> Int -> Boolean
escapedIdentifier s i = tokenTag s i == 10

decodeEscaped :: String -> String
decodeEscaped raw = Literal.decode (CU.toCharArray raw)

decodeToken :: Stream -> Int -> String
decodeToken s i = decodeEscaped (tokenText s i)

lexeme :: Stream -> Int -> String
lexeme s i =
  if hasEscaped s && escapedIdentifier s i then decodeToken s i
  else tokenText s i

-- Compare a token's spelling without allocating a substring on unescaped tokens.
isToken :: Stream -> Int -> String -> Boolean
isToken s i expected =
  if hasEscaped s && escapedIdentifier s i then decodeToken s i == expected
  else tokenEquals s i expected

kind :: Stream -> Int -> String
kind s i = case tokenTag s i of
  1 -> "identifier"
  10 -> "identifier"
  2 -> "number"
  3 -> "string"
  4 -> "template"
  5 -> "regex"
  6 -> "punct"
  7 -> "templateHead"
  8 -> "templateMiddle"
  9 -> "templateTail"
  11 -> "invalid"
  _ -> "eof"

issueAt :: Stream -> Int
issueAt = count

issue :: Stream -> String
issue s = message s (start s (count s)) (issueCode s)

message :: Stream -> Int -> Int -> String
message s at = case _ of
  1002 -> "Unterminated string literal."
  1010 -> "'*/' expected."
  1121 -> "Octal literals are not allowed. Use the syntax '0o" <> octalText s at <> "'."
  1124 -> "Digit expected."
  1125 -> "Hexadecimal digit expected."
  1126 -> "Unexpected end of text."
  1127 -> "Invalid character."
  1160 -> "Unterminated template literal."
  1161 -> "Unterminated regular expression literal."
  1185 -> "Merge conflict marker encountered."
  1198 -> "An extended Unicode escape value must be between 0x0 and 0x10FFFF inclusive."
  1199 -> "Unterminated Unicode escape sequence."
  1177 -> "Binary digit expected."
  1178 -> "Octal digit expected."
  1351 -> "An identifier or keyword cannot immediately follow a numeric literal."
  1352 -> "A bigint literal cannot use exponential notation."
  1353 -> "A bigint literal must be an integer."
  1487 -> "Octal escape sequences are not allowed. Use the syntax '\\x" <>
    CU.takeRight 2 ("0" <> toStringAs hexadecimal (octalEscape s (at + 1))) <> "'."
  1488 -> "Escape sequence '" <> slice s at (at + 2) <> "' is not allowed."
  1489 -> "Decimals with leading zeros are not allowed."
  6188 -> "Numeric separators are not allowed here."
  6189 -> "Multiple consecutive numeric separators are not permitted."
  18026 -> "'#!' can only be used at the start of a file."
  _ -> ""

scan :: String -> Stream
scan text =
  let b = newBuilder text
  in (tokenize (builderSource b) b 0 (-2) Top false Nil).stream

scanProgram :: String -> Stream
scanProgram text =
  let b = newBuilder text
  in (tokenize (builderSource b) b 0 (-1) Top false Nil).stream

-- Configs and stand-alone scans stop at the first fault. Source files
-- retain absolute UTF-16 offsets and resume at the next literal boundary.
type Scanned = { stream :: Stream, errors :: List Diagnostic }

scanSource :: String -> Scanned
scanSource text =
  let b = newBuilder text
  in tokenize (builderSource b) b 0 (-1) Top true Nil

report :: Stream -> Int -> Int -> List Diagnostic -> List Diagnostic
report s at code = Cons { at, code, site: -1, message: message s at code }

skipAsciiWhite :: Stream -> Int -> Int
skipAsciiWhite s i =
  let c = unitAt s i
  in if c == ' ' || c >= '\x09' && c <= '\x0D' then skipAsciiWhite s (i + 1) else i

simplePunct :: Char -> Boolean
simplePunct c =
  c == ';' || c == ',' || c == ':' || c == '(' || c == ')' || c == '[' || c == ']' || c == '~'

-- Depth -2 preserves whole templates, -1 scans ordinary source, and >= 0
-- counts unmatched object/block braces inside the current substitution.
-- Push one context only for nested templates that have substitutions.
tokenize :: Stream -> Builder -> Int -> Int -> Context -> Boolean -> List Diagnostic -> Scanned
tokenize s b i depth outer recover errors
  | i >= size s = { stream: freezeBuilder b, errors }
  | otherwise =
      let c = unitAt s i
      in if c == ' ' || c >= '\x09' && c <= '\x0D' then
           tokenize s b (skipAsciiWhite s (i + 1)) depth outer recover errors
         else if asciiStart c then
           let prefix = idPrefix s (i + 1)
           in if unitAt s prefix == '\\' then
                let j = idSuffix s prefix
                in tokenize s (pushToken b i j (if j == prefix then 1 else 10)) j depth outer recover errors
              else tokenize s (pushToken b i prefix 1) prefix depth outer recover errors
         else if simplePunct c || depth < 0 && (c == '{' || c == '}') then
           tokenize s (pushToken b i (i + 1) 6) (i + 1) depth outer recover errors
         else if c == '"' || c == '\'' then
           let j = quotedEnd s (i + 1) c
           in if j.error == 0 then tokenize s (pushToken b i j.at 3) j.at depth outer recover errors
              else if not recover then { stream: freezeBuilder (stopBuilder b j.at j.error), errors }
              else
                let rest = recoverQuote s c j errors
                in tokenize s (pushToken b i rest.at 3) rest.at depth outer recover rest.errors
         else if digit c then
           let n = numeric s b i
           in case n.errors of
             Nil -> tokenize s (pushToken b i n.at 2) n.at depth outer recover errors
             _ | recover -> tokenize s (pushToken b i n.at 2) n.at depth outer recover (n.errors <> errors)
             Cons first rest ->
               let problem = case List.last rest of
                     Just last -> last
                     Nothing -> first
               in { stream: freezeBuilder (stopBuilder b problem.at problem.code), errors }
         else if c >= '\x80' && white c then
           tokenize s b (i + 1) depth outer recover errors
         else
           let next = unitAt s (i + 1)
           in if c == next && marker s i c then
                if recover then tokenize s b (skipMarker s i c) depth outer recover (report s i 1185 errors)
                else { stream: freezeBuilder (stopBuilder b i 1185), errors }
              else if c == '/' && next == '/' || i == 0 && c == '#' && next == '!' then
                tokenize s b (lineEnd s (i + 2)) depth outer recover errors
              else if c == '#' && next == '!' then
                if recover then tokenize s b (i + 2) depth outer recover (report s i 18026 errors)
                else { stream: freezeBuilder (stopBuilder b i 18026), errors }
              else if c == '/' && next == '*' then
                let j = blockEnd s (i + 2)
                in if j < 0 then { stream: freezeBuilder (stopBuilder b (size s) 1010), errors } else tokenize s b j depth outer recover errors
              else if c == '`' && depth == -2 then
                let j = templateEnd s (i + 1) 0 Top
                in if j < 0 then { stream: freezeBuilder (stopBuilder b (size s) 1160), errors } else tokenize s (pushToken b i j 4) j depth outer recover errors
              else if c == '`' || c == '}' && depth == 0 then
                let stop = templateChunk s (i + 1)
                in if stop == 0 then
                     let code = if dangling s (size s - 1) false then 1126 else 1160
                     in { stream: freezeBuilder (stopBuilder b (size s) code), errors }
                   else if stop < 0 then
                     let j = -stop
                         tag = if c == '`' then 7 else 8
                         stack = if c == '`' && depth >= 0 then Nested depth outer else outer
                     in tokenize s (pushToken b i j tag) j 0 stack recover errors
                   else if c == '`' then tokenize s (pushToken b i stop 4) stop depth outer recover errors
                   else case outer of
                     Top -> tokenize s (pushToken b i stop 9) stop (-1) Top recover errors
                     Nested previous rest -> tokenize s (pushToken b i stop 9) stop previous rest recover errors
              else if c == '/' && beginsRegex b then
                let j = regexEnd s (i + 1) false
                in if j < 0 then { stream: freezeBuilder (stopBuilder b i 1161), errors } else tokenize s (pushToken (pushRegex b) i j 5) j depth outer recover errors
              else if c == '.' && digit next then
                let n = numeric s b i
                in case n.errors of
                  Nil -> tokenize s (pushToken b i n.at 2) n.at depth outer recover errors
                  _ | recover -> tokenize s (pushToken b i n.at 2) n.at depth outer recover (n.errors <> errors)
                  Cons first rest ->
                    let problem = case List.last rest of
                          Just last -> last
                          Nothing -> first
                    in { stream: freezeBuilder (stopBuilder b problem.at problem.code), errors }
              else if idStart s i || c == '#' && idStart s (i + 1) then
                let prefix = idPrefix s (if c == '#' then i + 1 else i)
                    j = idSuffix s prefix
                    tag = if j == prefix then 1 else 10
                in tokenize s (pushToken b i j tag) j depth outer recover errors
              else if punct c then
                let j = i + opWidth s i c next
                    nesting = if depth < 0 then depth
                              else if c == '{' then depth + 1
                              else if c == '}' then depth - 1
                              else depth
                in tokenize s (pushToken b i j 6) j nesting outer recover errors
              else if recover then
                let width = if codePoint s i > 65535 then 2 else 1
                in tokenize s (pushToken b i (i + width) 11) (i + width) depth outer recover (report s i 1127 errors)
              else { stream: freezeBuilder (stopBuilder b i 1127), errors }

-- Only recognize a merge marker at the beginning of a physical line.
-- Opening and closing labels require a space. The separator does not.
marker :: Stream -> Int -> Char -> Boolean
marker s i c =
  (c == '<' || c == '=' || c == '>' || c == '|') &&
  (i == 0 || newline (unitAt s (i - 1))) && i + 7 < size s &&
  (c == '=' || unitAt s (i + 7) == ' ') && same (i + 1)
  where
  same j
    | j == i + 7 = true
    | unitAt s j /= c = false
    | otherwise = same (j + 1)

-- Keep the first side for parsing. Base and incoming sections can
-- contain unmatched quotes, comments or braces. Read them as raw text.
skipMarker :: Stream -> Int -> Char -> Int
skipMarker s i c
  | c == '<' || c == '>' = lineEnd s (i + 7)
  | otherwise = skip (i + 7)
  where
  skip j
    | j >= size s = size s
    | otherwise =
        let ch = unitAt s j
        in if (ch == '>' || ch == '=' && c == '|') && marker s j ch then j else skip (j + 1)

newline :: Char -> Boolean
newline c = c == '\n' || c == '\r' || c == '\x2028' || c == '\x2029'

white :: Char -> Boolean
white c =
  c == ' ' || c >= '\x09' && c <= '\x0D' || c == '\xA0' ||
  c == '\x85' || c == '\x1680' || c >= '\x2000' && c <= '\x200A' ||
  c == '\x2028' || c == '\x2029' || c == '\x202F' ||
  c == '\x205F' || c == '\x3000' || c == '\xFEFF'

lineEnd :: Stream -> Int -> Int
lineEnd s i
  | i >= size s || newline (unitAt s i) = i
  | otherwise = lineEnd s (i + 1)

blockEndGo :: Stream -> Int -> Int -> Int
blockEndGo s n i
  | i + 1 >= n = -1
  | otherwise =
      let c2 = unitAt s (i + 1)
      in if c2 == '/' then
           if unitAt s i == '*' then i + 2 else blockEndGo s n (i + 2)
         else if c2 == '*' then blockEndGo s n (i + 1)
         else blockEndGo s n (i + 2)

blockEnd :: Stream -> Int -> Int
blockEnd s startAt = blockEndGo s (size s) startAt

-- TypeScript accepts NEXT LINE as horizontal whitespace. JavaScript
-- engines do not. Replace only trivia in the emitted program, preserving
-- strings, template text, regular expressions, comments and UTF-16 spans.
javascriptWhitespace :: String -> String
javascriptWhitespace text
  | not (contains (Pattern "\x85") text) = text
  | otherwise =
      let s = scanProgram text
          walk token i from pieces
            | i >= size s || i >= start s (count s) =
                joinWith "" (A.fromFoldable (List.reverse (Cons (slice s from (size s)) pieces)))
            | i == start s token = walk (token + 1) (end s token) from pieces
            | unitAt s i == '\x85' =
                walk token (i + 1) (i + 1) (Cons " " (Cons (slice s from i) pieces))
            | unitAt s i == '/' && unitAt s (i + 1) == '/' || i == 0 && unitAt s i == '#' =
                walk token (lineEnd s (i + 2)) from pieces
            | unitAt s i == '/' && unitAt s (i + 1) == '*' =
                let stop = blockEnd s (i + 2)
                in walk token (if stop < 0 then size s else stop) from pieces
            | otherwise = walk token (i + 1) from pieces
      in walk 0 0 0 Nil

-- A declaration owns its same-line trailing comments and leading
-- comments starting on their own line. At the start of the file the
-- first group separated by a blank line is a detached file header.
declarationRange :: Stream -> Int -> Int -> { lo :: Int, hi :: Int }
declarationRange s first last =
  let before = if first == 0 then 0 else end s (first - 1)
      after = end s last
      left = start s first
      right = start s (last + 1)
      comment i
        | unitAt s i /= '/' = i
        | unitAt s (i + 1) == '/' = lineEnd s (i + 2)
        | unitAt s (i + 1) == '*' = blockEnd s (i + 2)
        | otherwise = i
      skipLine i = if unitAt s i == '\r' && unitAt s (i + 1) == '\n' then i + 2 else i + 1
      leading i lines group
        | i >= left = if lines >= 2 && first == 0 then left else group
        | newline (unitAt s i) = leading (skipLine i) (lines + 1) group
        | white (unitAt s i) = leading (i + 1) lines group
        | i == 0 && unitAt s i == '#' = leading (lineEnd s i) 0 group
        | otherwise =
            let stop = comment i
            in if stop <= i then left
               else if first /= 0 then
                 if lines == 0 then leading stop 0 group else i
               else if group < left && lines >= 2 then i
               else leading stop 0 (min group i)
      trailing i lastComment
        | i >= right || newline (unitAt s i) = lastComment
        | white (unitAt s i) = trailing (i + 1) lastComment
        | otherwise =
            let stop = comment i
            in if stop > i then trailing stop stop else lastComment
  in { lo: if left - before < 2 then left else leading before 0 left
     , hi: if right - after < 2 then after else trailing after after }

digit :: Char -> Boolean
digit c = c >= '0' && c <= '9'

asciiStart :: Char -> Boolean
asciiStart c =
  c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c == '$' || c == '_'

identifierCode :: Int -> Boolean -> Boolean
identifierCode cp first =
  cp == 36 || cp == 95 || not first && (cp == 8204 || cp == 8205) ||
  Unicode.identifier cp first

idStart :: Stream -> Int -> Boolean
idStart s i =
  let c = unitAt s i
  in asciiStart c || c >= '\x80' && identifierCode (codePoint s i) true ||
     c == '\\' && idEscape s i true > i

-- Scan the ordinary prefix only once. An invalid escape is left
-- untouched for the next token, just like any other delimiter.
idPrefix :: Stream -> Int -> Int
idPrefix s i =
  let c = unitAt s i
  in if asciiStart c || digit c then idPrefix s (i + 1)
     else if c >= '\x80' then
       let cp = codePoint s i
       in if identifierCode cp false then idPrefix s (i + if cp > 65535 then 2 else 1)
          else i
     else i

idSuffix :: Stream -> Int -> Int
idSuffix s i
  | unitAt s i == '\\' =
      let j = idEscape s i false
      in if j > i then idSuffix s (idPrefix s j) else i
  | otherwise = i

idEnd :: Stream -> Int -> Int
idEnd s i = idSuffix s (idPrefix s i)

idEscape :: Stream -> Int -> Boolean -> Int
idEscape s i first
  | unitAt s (i + 1) /= 'u' = i
  | otherwise =
      let braced = unitAt s (i + 2) == '{'
          begin = if braced then i + 3 else i + 2
          parsed = hexEscape s begin (if braced then size s else begin + 4) 0
          ok = if braced then parsed.at > begin && unitAt s parsed.at == '}'
               else parsed.at == begin + 4
      in if ok && identifierCode parsed.value first then parsed.at + if braced then 1 else 0
         else i

hexEscape :: Stream -> Int -> Int -> Int -> { at :: Int, value :: Int }
hexEscape s i limit value =
  let d = hexValue (unitAt s i)
  in if i >= limit || d >= 16 || value > 1114111 then { at: i, value }
     else hexEscape s (i + 1) limit (value * 16 + d)

hexValue :: Char -> Int
hexValue c = case c of
  '0' -> 0
  '1' -> 1
  '2' -> 2
  '3' -> 3
  '4' -> 4
  '5' -> 5
  '6' -> 6
  '7' -> 7
  '8' -> 8
  '9' -> 9
  'a' -> 10
  'A' -> 10
  'b' -> 11
  'B' -> 11
  'c' -> 12
  'C' -> 12
  'd' -> 13
  'D' -> 13
  'e' -> 14
  'E' -> 14
  'f' -> 15
  'F' -> 15
  _ -> 16

type ScanEnd = { at :: Int, error :: Int }

type LiteralEnd = { at :: Int, errors :: List Diagnostic }

octalText :: Stream -> Int -> String
octalText s begin =
  let skip i = if unitAt s i == '0' && digit (unitAt s (i + 1)) then skip (i + 1) else i
      finish i = if digit (unitAt s i) then finish (i + 1) else i
  in slice s (skip begin) (finish begin)

-- Leading separators are each misplaced. Once a digit was read, the
-- second separator of a run (and each subsequent one) is consecutive.
digits :: Stream -> Int -> Int -> Int -> List Diagnostic -> LiteralEnd
digits s i radix begin errors =
  let c = unitAt s i
  in if hexValue c < radix then digits s (i + 1) radix begin errors
     else if c /= '_' then { at: i, errors }
     else if i == begin then digits s (i + 1) radix (begin + 1) (report s i 6188 errors)
     else if unitAt s (i - 1) == '_' then digits s (i + 1) radix begin (report s i 6189 errors)
     else if unitAt s (i + 1) /= '_' && hexValue (unitAt s (i + 1)) >= radix then
       digits s (i + 1) radix begin (report s i 6188 errors)
     else digits s (i + 1) radix begin errors

numeric :: Stream -> Builder -> Int -> LiteralEnd
numeric s b i =
  let first = unitAt s i
      next = unitAt s (i + 1)
      radix = if first /= '0' then 10
              else if next == 'x' || next == 'X' then 16
              else if next == 'b' || next == 'B' then 2
              else if next == 'o' || next == 'O' then 8
              else 10
  in if first == '0' && digit next then legacy (i + 1) true
     else if radix /= 10 then
       let whole = digits s (i + 2) radix (i + 2) Nil
       in if noDigits (i + 2) whole.at then
            { at: if unitAt s whole.at == 'n' then whole.at + 1 else whole.at, errors: report s whole.at (if radix == 2 then 1177 else if radix == 8 then 1178 else 1125) whole.errors }
          else boundary (if unitAt s whole.at == 'n' then whole.at + 1 else whole.at) whole.errors
     else
       let initial = if first == '0' && next == '_' && (digit (unitAt s (i + 2)) || unitAt s (i + 2) == '_')
                     then report s (i + 1) 6188 Nil else Nil
           whole = digits s i 10 i initial
       in decimal whole.at false whole.errors
  where
  noDigits begin stop
    | begin == stop = true
    | unitAt s begin == '_' = noDigits (begin + 1) stop
    | otherwise = false

  -- A legacy octal consumes just the integer digits. A leading-zero
  -- decimal (containing 8 or 9) can still have a fraction or exponent.
  legacy j octal
    | digit (unitAt s j) = legacy (j + 1) (octal && unitAt s j <= '7')
    | octal && unitAt s j == 'n' = { at: j, errors: report s i 1121 Nil }
    | octal = boundary j (report s i 1121 Nil)
    | otherwise = decimal j true (report s i 1489 Nil)

  decimal j leading errors =
    let fractional = unitAt s j == '.'
        fraction = if fractional then digits s (j + 1) 10 (j + 1) errors else { at: j, errors }
        e = unitAt s fraction.at
    in if e == 'e' || e == 'E' then
         let sign = unitAt s (fraction.at + 1)
             exp = fraction.at + if sign == '+' || sign == '-' then 2 else 1
             power = digits s exp 10 exp fraction.errors
             missing = noDigits exp power.at
             es = if missing then report s power.at 1124 power.errors else power.errors
         in suffix power.at fractional true leading missing es
       else suffix fraction.at fractional false leading false fraction.errors

  suffix j fractional exponential leading missing errors
    | leading = boundary j errors
    | otherwise =
        let bigint = unitAt s j == 'n'
            at = if bigint then j + 1 else j
            es | bigint && exponential = report s i 1352 errors
               | bigint && fractional = report s i 1353 errors
               | otherwise = errors
        in if unitAt s at == '\\' && idStart s at then boundary at es
           else if idStart s at then { at, errors: if missing then es else report s at 1351 es }
           else if bigint then boundary at es
           else { at, errors: es }

  -- Radix integers stop before an adjacent identifier. In an expression
  -- that identifier may still be a binary operator or a type assertion.
  adjacentName at
    | not (idStart s at) = false
    | otherwise = case slice s at (idEnd s at) of
        "as" -> false
        "satisfies" -> false
        "in" -> false
        "instanceof" -> false
        "of" -> false
        _ -> true

  boundary at errors
    | digit (unitAt s at) || adjacentName at || unitAt s at == '.' && digit (unitAt s (at + 1)) =
        let previous = builderCount b - 1
            comma = case builderLexeme b previous of
              "=" -> true
              "," -> true
              "[" -> true
              "(" -> true
              _ -> false
            message' = if comma then "',' expected." else "';' expected."
        in { at, errors: Cons { at, site: -1, code: 1005, message: message' } errors }
    | otherwise = { at, errors }

-- Annex B octal escapes have at most three digits, and a third digit
-- is consumed only if the resulting value still fits into one byte.
octalEscape :: Stream -> Int -> Int
octalEscape s begin = loop begin 0
  where
  loop i n =
    let d = hexValue (unitAt s i)
    in if i < begin + 3 && n < 32 && d < 8 then loop (i + 1) (8 * n + d) else n

recoverQuote :: Stream -> Char -> ScanEnd -> List Diagnostic -> LiteralEnd
recoverQuote s quote result errors
  | result.error == 0 = { at: result.at, errors }
  | result.error == 1002 || result.error == 1126 =
      { at: result.at, errors: quoteError s result.at result.error errors }
  | result.error == 1198 =
      -- Overflow stops accumulation before the end of the escape.
      -- A missing closing brace is an independent fault at its end.
      let finish i = if hexValue (unitAt s i) < 16 then finish (i + 1) else i
          stop = finish result.at
          es = quoteError s result.at 1198 errors
      in if unitAt s stop == '}' then recoverQuote s quote (quotedEnd s (stop + 1) quote) es
         else recoverQuote s quote { at: stop, error: 1199 } es
  | otherwise =
      let after = if result.error == 1487 || result.error == 1488 then result.at + 2 else result.at
      in recoverQuote s quote (quotedEnd s after quote) (quoteError s result.at result.error errors)

-- TypeScript keeps the first lexical error at each offset. The next
-- escape may start exactly where a truncated hex escape failed.
quoteError :: Stream -> Int -> Int -> List Diagnostic -> List Diagnostic
quoteError s at code errors = case errors of
  Cons previous _ | previous.at == at -> errors
  _ -> report s at code errors

-- Only the parser knows whether a template has a tag. Substitutions
-- are lexed independently, even when their enclosing chunks are raw.
templateErrors :: Stream -> Int -> List Diagnostic
templateErrors s token =
  let begin = start s token + 1
      result = quotedEnd s begin '`'
  in if result.error == 0 then Nil else (recoverQuote s '`' result Nil).errors

quotedEnd :: Stream -> Int -> Char -> ScanEnd
quotedEnd s i quote =
  let c = unitAt s i
  in if i >= size s then { at: size s, error: 1002 }
     else if c == quote then { at: i + 1, error: 0 }
     else if quote == '`' && c == '$' && unitAt s (i + 1) == '{' then { at: i + 2, error: 0 }
     else if quote /= '`' && (c == '\n' || c == '\r') then { at: i, error: 1002 }
     else if c /= '\\' then quotedEnd s (i + 1) quote
     else if i + 1 == size s then { at: i + 1, error: 1126 }
     else case unitAt s (i + 1) of
       '\r' | unitAt s (i + 2) == '\n' -> quotedEnd s (i + 3) quote
       'u' | unitAt s (i + 2) == '{' ->
         let first = i + 3
             digits = hexEscape s first (size s) 0
         in if digits.at == first then { at: first, error: 1125 }
            else if digits.value > 1114111 then { at: first, error: 1198 }
            else if digits.at == size s then { at: digits.at, error: 1126 }
            else if unitAt s digits.at /= '}' then { at: digits.at, error: 1199 }
            else quotedEnd s (digits.at + 1) quote
       escape | escape == 'u' || escape == 'x' ->
         let limit = i + if escape == 'u' then 6 else 4
             digits = hexEscape s (i + 2) limit 0
         in if digits.at < limit then { at: digits.at, error: 1125 }
            else quotedEnd s limit quote
       escape | escape == '8' || escape == '9' -> { at: i, error: 1488 }
       escape | digit escape && (escape /= '0' || digit (unitAt s (i + 2))) -> { at: i, error: 1487 }
       _ -> quotedEnd s (i + 2) quote

dangling :: Stream -> Int -> Boolean -> Boolean
dangling s i odd
  | i < 0 || unitAt s i /= '\\' = odd
  | otherwise = dangling s (i - 1) (not odd)

-- Positive offsets end at a closing backtick. A negative offset follows
-- a substitution opener. Zero is reserved for an unterminated raw chunk.
templateChunk :: Stream -> Int -> Int
templateChunk s i
  | i >= size s = 0
  | unitAt s i == '`' = i + 1
  | unitAt s i == '\\' = templateChunk s (i + 2)
  | unitAt s i == '$' && unitAt s (i + 1) == '{' = -(i + 2)
  | otherwise = templateChunk s (i + 1)

-- A whole template occupies one span. Positive brace depth means we are in
-- a substitution. Only entering a nested template needs a stack entry, so
-- both long raw text and long substitutions use a constant-size call stack.
data Context = Top | Nested Int Context

templateEnd :: Stream -> Int -> Int -> Context -> Int
templateEnd s i braces outer
  | i >= size s || i < 0 = -1
  | otherwise =
      let c = unitAt s i
          next = unitAt s (i + 1)
      in if braces == 0 then
           if c == '`' then
             case outer of
               Top -> i + 1
               Nested previous rest -> templateEnd s (i + 1) previous rest
           else if c == '\\' then templateEnd s (i + 2) 0 outer
           else if c == '$' && next == '{' then templateEnd s (i + 2) 1 outer
           else templateEnd s (i + 1) 0 outer
         else if c == '}' then templateEnd s (i + 1) (braces - 1) outer
         else if c == '{' then templateEnd s (i + 1) (braces + 1) outer
         else if c == '`' then templateEnd s (i + 1) 0 (Nested braces outer)
         else if c == '"' || c == '\'' then
           let quoted = quotedEnd s (i + 1) c
           in if quoted.error == 0 then templateEnd s quoted.at braces outer else -1
         else if c == '/' && next == '*' then templateEnd s (blockEnd s (i + 2)) braces outer
         else if c == '/' && next == '/' then templateEnd s (lineEnd s (i + 2)) braces outer
         else templateEnd s (i + 1) braces outer

builderLexeme :: Builder -> Int -> String
builderLexeme b i =
  if builderTag b i == 10 then decodeEscaped (builderTokenText b i)
  else builderTokenText b i

-- A slash after a control header starts a new statement. Match the
-- preceding parenthesis pair without confusing a call like x.if() or
-- a nested call in the condition with the statement boundary.
controlHeader :: Builder -> Int -> Boolean
controlHeader b endToken = seek (endToken - 1) 0
  where
  seek i depth
    | i < 0 = false
    | builderTag b i /= 6 = seek (i - 1) depth
    | otherwise = case builderLexeme b i of
        ")" -> seek (i - 1) (depth + 1)
        "(" | depth > 0 -> seek (i - 1) (depth - 1)
        "(" ->
          let kw = if builderLexeme b (i - 1) == "await" && builderLexeme b (i - 2) == "for" then i - 2 else i - 1
              word = builderLexeme b kw
              prev = builderLexeme b (kw - 1)
          in (word == "if" || word == "while" || word == "for" || word == "with") &&
             prev /= "." && prev /= "?."
        _ -> seek (i - 1) depth

-- A slash starts a regex in expression-prefix contexts.
beginsRegex :: Builder -> Boolean
beginsRegex b = beginsRegexAt b (builderCount b - 1)

beginsRegexAt :: Builder -> Int -> Boolean
beginsRegexAt b idx =
  let skipInvalid k = if k >= 0 && builderTag b k == 11 then skipInvalid (k - 1) else k
      prev = skipInvalid idx
      text = if prev < 0 then "" else builderLexeme b prev
  in if prev < 0 then true else case builderTag b prev of
    0 -> true
    7 -> true
    8 -> true
    1 -> text == "return" || text == "throw" || text == "case" || text == "void" ||
         text == "typeof" || text == "delete" || text == "in" || text == "of" ||
         text == "yield" || text == "await" || text == "instanceof" || text == "default"
    6 | text == ")" -> controlHeader b prev
    6 | text == "!" -> beginsRegexAt b (prev - 1)
    6 -> text /= "]" && text /= "}" && text /= "++" && text /= "--" && text /= "."
    _ -> false

regexEnd :: Stream -> Int -> Boolean -> Int
regexEnd s i inClass =
  let c = unitAt s i
  in if i >= size s || newline c then -1
     else if c == '/' && not inClass then idEnd s (i + 1)
     else if c == '\\' then
       if newline (unitAt s (i + 1)) then -1 else regexEnd s (i + 2) inClass
     else regexEnd s (i + 1) (c == '[' || inClass && c /= ']')

punct :: Char -> Boolean
punct c =
  c >= '!' && c <= '/' || c >= ':' && c <= '@' ||
  c == '[' || c == ']' || c == '^' || c == '{' || c == '|' || c == '}' || c == '~'

-- A closing angle always stands alone. In Box<Box<T>>=x the equals
-- starts the initializer, while an expression can rescan the same tokens.
opWidth :: Stream -> Int -> Char -> Char -> Int
opWidth s i c next
  | c == '.' && next == '.' = if unitAt s (i + 2) == '.' then 3 else 1
  | c == '?' && next == '.' = if not (digit (unitAt s (i + 2))) then 2 else 1
  | c == '=' && next == '>' = 2
  | c == next && (c == '+' || c == '-') = 2
  | c == next && (c == '&' || c == '|' || c == '?' || c == '*') =
      if unitAt s (i + 2) == '=' then 3 else 2
  | (c == '!' || c == '=') && next == '=' =
      if unitAt s (i + 2) == '=' then 3 else 2
  | c == '<' && c == next && unitAt s (i + 2) == '=' = 3
  | next == '=' && (c == '+' || c == '-' || c == '*' || c == '/' || c == '%' ||
      c == '&' || c == '|' || c == '^' || c == '<') = 2
  | otherwise = 1
