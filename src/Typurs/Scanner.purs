module Typurs.Scanner
  ( Stream, scan, scanProgram, count, lexeme, kind, start, end, position, lineStart, slice, hasLineBreak
  , issue, issueAt, issueCode, positionAt
  , regexAt, unitAt, codePoint, identifierCode, digit, hexValue, hexEscape
  ) where

import Prelude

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
foreign import issueCode :: Stream -> Int

foreign import fromText :: String -> Stream
foreign import appendToken :: Stream -> Int -> Int -> Int -> Stream
foreign import markRegex :: Stream -> Stream
foreign import regexAt :: Stream -> Int -> Int
foreign import stopAt :: Stream -> Int -> Int -> Stream
foreign import tokenTag :: Stream -> Int -> Int
foreign import unitAt :: Stream -> Int -> Char
foreign import size :: Stream -> Int
foreign import codePoint :: Stream -> Int -> Int
foreign import unicodeIdentifier :: Int -> Boolean -> Boolean

position :: Stream -> Int -> String
position s i = positionAt s (start s i)

lexeme :: Stream -> Int -> String
lexeme s i = slice s (start s i) (end s i)

kind :: Stream -> Int -> String
kind s i = case tokenTag s i of
  1 -> "identifier"
  2 -> "number"
  3 -> "string"
  4 -> "template"
  5 -> "regex"
  6 -> "punct"
  7 -> "templateHead"
  8 -> "templateMiddle"
  9 -> "templateTail"
  _ -> "eof"

issueAt :: Stream -> Int
issueAt = count

issue :: Stream -> String
issue s = case issueCode s of
  1002 -> "Unterminated string literal."
  1005 -> "'*/' expected."
  1124 -> "Digit expected."
  1125 -> "Hexadecimal digit expected."
  1127 -> "Invalid character."
  1160 -> "Unterminated template literal."
  1161 -> "Unterminated regular expression literal."
  1177 -> "Binary digit expected."
  1178 -> "Octal digit expected."
  1351 -> "An identifier or keyword cannot immediately follow a numeric literal."
  1352 -> "A bigint literal cannot use exponential notation."
  1353 -> "A bigint literal must be an integer."
  1489 -> "Decimals with leading zeros are not allowed."
  6188 -> "Numeric separators are not allowed here."
  6189 -> "Multiple consecutive numeric separators are not permitted."
  _ -> ""

scan :: String -> Stream
scan text = tokenize (fromText text) 0 (-2) Top

scanProgram :: String -> Stream
scanProgram text = tokenize (fromText text) 0 (-1) Top

-- Depth -2 preserves whole templates, -1 scans ordinary source, and >= 0
-- counts unmatched object/block braces inside the current substitution.
-- Push one context only for nested templates that have substitutions.
tokenize :: Stream -> Int -> Int -> Context -> Stream
tokenize s i depth outer
  | i >= size s = s
  | otherwise =
      let c = unitAt s i
          next = unitAt s (i + 1)
      in if white c then tokenize s (i + 1) depth outer
         else if c == '/' && next == '/' || i == 0 && c == '#' && next == '!' then
           tokenize s (lineEnd s (i + 2)) depth outer
         else if c == '/' && next == '*' then
           let j = blockEnd s (i + 2)
           in if j < 0 then stopAt s (size s) 1005 else tokenize s j depth outer
         else if c == '"' || c == '\'' then
           let j = quotedEnd s (i + 1) c
           in if j < 0 then stopAt s (-j) 1002 else tokenize (appendToken s i j 3) j depth outer
         else if c == '`' && depth == -2 then
           let j = templateEnd s (i + 1) 0 Top
           in if j < 0 then stopAt s (size s) 1160 else tokenize (appendToken s i j 4) j depth outer
         else if c == '`' || c == '}' && depth == 0 then
           let stop = templateChunk s (i + 1)
           in if stop == 0 then stopAt s (size s) 1160
              else if stop < 0 then
                let j = -stop
                    tag = if c == '`' then 7 else 8
                    stack = if c == '`' && depth >= 0 then Nested depth outer else outer
                in tokenize (appendToken s i j tag) j 0 stack
              else if c == '`' then tokenize (appendToken s i stop 4) stop depth outer
              else case outer of
                Top -> tokenize (appendToken s i stop 9) stop (-1) Top
                Nested previous rest -> tokenize (appendToken s i stop 9) stop previous rest
         else if c == '/' && beginsRegex s then
           let j = regexEnd s (i + 1) false
           in if j < 0 then stopAt s i 1161 else tokenize (appendToken (markRegex s) i j 5) j depth outer
         else if digit c || c == '.' && digit next then
           let n = numeric s i
           in if n.error /= 0 then stopAt s n.at n.error else tokenize (appendToken s i n.at 2) n.at depth outer
         else if idStart s i || c == '#' && idStart s (i + 1) then
           let j = idEnd s (if c == '#' then i + 1 else i)
           in tokenize (appendToken s i j 1) j depth outer
         else if punct c then
           let j = i + opWidth s i c next
               nesting = if depth < 0 then depth
                         else if c == '{' then depth + 1
                         else if c == '}' then depth - 1
                         else depth
           in tokenize (appendToken s i j 6) j nesting outer
         else stopAt s i 1127

newline :: Char -> Boolean
newline c = c == '\n' || c == '\r' || c == '\x2028' || c == '\x2029'

white :: Char -> Boolean
white c =
  c == ' ' || c >= '\x09' && c <= '\x0D' || c == '\xA0' ||
  c == '\x1680' || c >= '\x2000' && c <= '\x200A' ||
  c == '\x2028' || c == '\x2029' || c == '\x202F' ||
  c == '\x205F' || c == '\x3000' || c == '\xFEFF'

lineEnd :: Stream -> Int -> Int
lineEnd s i
  | i >= size s || newline (unitAt s i) = i
  | otherwise = lineEnd s (i + 1)

blockEnd :: Stream -> Int -> Int
blockEnd s i
  | i >= size s = -1
  | unitAt s i == '*' && unitAt s (i + 1) == '/' = i + 2
  | otherwise = blockEnd s (i + 1)

digit :: Char -> Boolean
digit c = c >= '0' && c <= '9'

asciiStart :: Char -> Boolean
asciiStart c =
  c >= 'a' && c <= 'z' || c >= 'A' && c <= 'Z' || c == '$' || c == '_'

identifierCode :: Int -> Boolean -> Boolean
identifierCode cp first =
  cp == 36 || cp == 95 || not first && (cp == 8204 || cp == 8205) ||
  unicodeIdentifier cp first

idStart :: Stream -> Int -> Boolean
idStart s i =
  let c = unitAt s i
  in asciiStart c || c >= '\x80' && identifierCode (codePoint s i) true ||
     c == '\\' && idEscape s i true > i

idEnd :: Stream -> Int -> Int
idEnd s i =
  let c = unitAt s i
  in if asciiStart c || digit c then idEnd s (i + 1)
     else if c >= '\x80' then
       let cp = codePoint s i
       in if identifierCode cp false then idEnd s (i + if cp > 65535 then 2 else 1)
          else i
     else if c == '\\' then
       let j = idEscape s i false
       in if j > i then idEnd s j else i
     else i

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

type Numeric = { at :: Int, error :: Int }

digits :: Stream -> Int -> Int -> Int -> Numeric
digits s i radix begin =
  let c = unitAt s i
  in if hexValue c < radix then digits s (i + 1) radix begin
     else if c == '_' then
       if i == begin then { at: i, error: 6188 }
       else if unitAt s (i + 1) == '_' then { at: i + 1, error: 6189 }
       else if hexValue (unitAt s (i + 1)) >= radix then { at: i, error: 6188 }
       else digits s (i + 2) radix begin
     else { at: i, error: 0 }

numeric :: Stream -> Int -> Numeric
numeric s i =
  let first = unitAt s i
      next = unitAt s (i + 1)
      radix = if first /= '0' then 10
              else if next == 'x' || next == 'X' then 16
              else if next == 'b' || next == 'B' then 2
              else if next == 'o' || next == 'O' then 8
              else 10
      begin = if radix == 10 then i else i + 2
      whole = digits s begin radix begin
  in if first == '0' && next == '_' then { at: i + 1, error: 6188 }
     else if first == '0' && digit next then { at: i, error: 1489 }
     else if whole.error /= 0 then whole
     else if radix /= 10 && whole.at == begin then
       { at: begin, error: if radix == 2 then 1177 else if radix == 8 then 1178 else 1125 }
     else if radix /= 10 then suffix s i whole.at false false
     else
       let decimal = unitAt s whole.at == '.'
           fraction = if decimal then digits s (whole.at + 1) 10 (whole.at + 1) else whole
           e = unitAt s fraction.at
       in if fraction.error /= 0 then fraction
          else if e == 'e' || e == 'E' then
            let sign = unitAt s (fraction.at + 1)
                exp = fraction.at + if sign == '+' || sign == '-' then 2 else 1
                power = digits s exp 10 exp
            in if power.error /= 0 then power
               else if power.at == exp then { at: exp, error: 1124 }
               else suffix s i power.at decimal true
          else suffix s i fraction.at decimal false

suffix :: Stream -> Int -> Int -> Boolean -> Boolean -> Numeric
suffix s begin i fractional exponential
  | unitAt s i == 'n' && exponential = { at: begin, error: 1352 }
  | unitAt s i == 'n' && fractional = { at: begin, error: 1353 }
  | otherwise =
      let at = if unitAt s i == 'n' then i + 1 else i
      in { at, error: if idStart s at then 1351 else 0 }

quotedEnd :: Stream -> Int -> Char -> Int
quotedEnd s i quote =
  let c = unitAt s i
  in if i >= size s then -(size s)
     else if c == quote then i + 1
     else if c == '\n' || c == '\r' then -i
     else if c == '\\' then
       if unitAt s (i + 1) == '\r' && unitAt s (i + 2) == '\n' then quotedEnd s (i + 3) quote
       else quotedEnd s (i + 2) quote
     else quotedEnd s (i + 1) quote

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
         else if c == '"' || c == '\'' then templateEnd s (quotedEnd s (i + 1) c) braces outer
         else if c == '/' && next == '*' then templateEnd s (blockEnd s (i + 2)) braces outer
         else if c == '/' && next == '/' then templateEnd s (lineEnd s (i + 2)) braces outer
         else templateEnd s (i + 1) braces outer

-- A slash starts a regex in expression-prefix contexts. A full parser can
-- also disambiguate statement boundaries after a closing ')' or '}'.
beginsRegex :: Stream -> Boolean
beginsRegex s =
  let prev = count s - 1
      text = lexeme s prev
  in case tokenTag s prev of
    0 -> true
    7 -> true
    8 -> true
    1 -> text == "return" || text == "throw" || text == "case" || text == "void" ||
         text == "typeof" || text == "delete" || text == "in" || text == "of" ||
         text == "yield" || text == "await" || text == "instanceof" || text == "default"
    6 -> text /= ")" && text /= "]" && text /= "}" && text /= "++" && text /= "--" && text /= "."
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

-- Adjacent angle brackets remain separate so Foo<Bar<Baz>> closes twice.
-- The parser can combine contiguous brackets in expression context.
opWidth :: Stream -> Int -> Char -> Char -> Int
opWidth s i c next =
  let third = unitAt s (i + 2)
  in if c == '.' && next == '.' && third == '.' then 3
     else if c == '?' && next == '.' && not (digit third) then 2
     else if c == '=' && next == '>' then 2
     else if c == next && (c == '+' || c == '-') then 2
     else if c == next && (c == '&' || c == '|' || c == '?' || c == '*') then
       if third == '=' then 3 else 2
     else if (c == '!' || c == '=') && next == '=' then
       if third == '=' then 3 else 2
     else if c == '>' && next == '>' && third == '>' && unitAt s (i + 3) == '=' then 4
     else if (c == '>' || c == '<') && c == next && third == '=' then 3
     else if next == '=' && (c == '+' || c == '-' || c == '*' || c == '/' || c == '%' ||
             c == '&' || c == '|' || c == '^' || c == '<' || c == '>') then 2
     else 1
