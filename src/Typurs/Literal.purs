module Typurs.Literal (unquote, decode, synthesized) where

import Prelude
import Data.Array as A
import Data.Char (fromCharCode, toCharCode)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (fromMaybe)
import Data.String (Pattern(..), contains)
import Data.String.CodeUnits as CU

-- The emitter keeps the source spelling. Property lookup and literal type
-- comparisons instead need the cooked sequence of UTF-16 code units.
unquote :: String -> String
unquote text =
  let first = CU.take 1 text
  in if (first == "'" || first == "\"" || first == "`") && CU.length text >= 2 then
       let value = CU.dropRight 1 (CU.drop 1 text)
       in if contains (Pattern "\\") value then decode (CU.toCharArray value) else value
     else text

decode :: Array Char -> String
decode units = loop 0 Nil
  where
  at i = fromMaybe '\x0' (A.index units i)
  char n = fromMaybe '\xFFFD' (fromCharCode n)
  hex c
    | c >= '0' && c <= '9' = toCharCode c - 48
    | c >= 'A' && c <= 'F' = toCharCode c - 55
    | c >= 'a' && c <= 'f' = toCharCode c - 87
    | otherwise = -1
  escape c = case c of
    'n' -> '\n'
    'r' -> '\r'
    't' -> '\t'
    'b' -> '\x08'
    'v' -> '\x0B'
    'f' -> '\x0C'
    '0' -> '\x0'
    _ -> c

  -- A negative width denotes a braced Unicode escape.
  code i n width acc
    | n > 1114111 = loop i (Cons '\xFFFD' acc)
    | width == 0 || (width < 0 && at i == '}') =
        let next = if width < 0 then i + 1 else i
            pair = n - 65536
        in if pair < 0 then loop next (Cons (char n) acc)
           else loop next (Cons (char (56320 + mod pair 1024)) (Cons (char (55296 + pair / 1024)) acc))
    | hex (at i) < 0 = loop i (Cons '\xFFFD' acc)
    | otherwise = code (i + 1) (16 * n + hex (at i)) (width - 1) acc

  loop i acc
    | i >= A.length units = CU.fromCharArray (A.fromFoldable (List.reverse acc))
    | at i /= '\\' = loop (i + 1) (Cons (at i) acc)
    | otherwise = case at (i + 1) of
        '\r' | at (i + 2) == '\n' -> loop (i + 3) acc
        c | c == '\r' || c == '\n' || c == '\x2028' || c == '\x2029' -> loop (i + 2) acc
        'u' | at (i + 2) == '{' -> code (i + 3) 0 (-1) acc
        'u' -> code (i + 2) 0 4 acc
        'x' -> code (i + 2) 0 2 acc
        c -> loop (i + 2) (Cons (escape c) acc)

-- Synthesized JavaScript strings use uppercase UTF-16 escapes. Keep the
-- original spelling for source tokens and the cooked text for type identity.
synthesized :: String -> String
synthesized value = "\"" <> CU.fromCharArray (A.concat (A.mapWithIndex escape units)) <> "\""
  where
  units = CU.toCharArray value
  hex n = CU.take 1 (CU.drop (mod n 16) "0123456789ABCDEF")
  escape i c
    | c == '"' || c == '\\' = ['\\', c]
    | c == '\x0' =
        let next = fromMaybe ' ' (A.index units (i + 1))
        in if next >= '0' && next <= '9' then ['\\', 'x', '0', '0'] else ['\\', '0']
    | c == '\x08' = ['\\', 'b']
    | c == '\x0B' = ['\\', 'v']
    | c == '\x0C' = ['\\', 'f']
    | c == '\t' = ['\\', 't']
    | c == '\n' = ['\\', 'n']
    | c == '\r' = ['\\', 'r']
    | c < ' ' || c > '\x7F' =
        let n = toCharCode c
        in CU.toCharArray ("\\u" <> hex (n / 4096) <> hex (n / 256) <> hex (n / 16) <> hex n)
    | otherwise = [c]
