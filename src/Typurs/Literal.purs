module Typurs.Literal (unquote, sameCooked, decode, quoted, synthesized, bigInt) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Char (fromCharCode, toCharCode)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), contains)
import Data.String.CodeUnits as CU

-- The emitter keeps the source spelling. Property lookup and literal type
-- comparisons instead need the cooked sequence of UTF-16 code units.
unquote :: String -> String
unquote text =
  let len = CU.length text
  in if len >= 2 then case CU.charAt 0 text of
       Just ch | ch == '\'' || ch == '"' || ch == '`' ->
         let value = CU.slice 1 (len - 1) text
         in if contains (Pattern "\\") value || (ch == '`' && contains (Pattern "\r") value)
            then decode (CU.toCharArray value) else value
       _ -> text
     else text

sameCooked :: String -> String -> Boolean
sameCooked a b
  | a == b = true
  | otherwise =
      let la = CU.length a
          lb = CU.length b
      in case CU.charAt 0 a, CU.charAt 0 b of
           Just ca, Just cb ->
             if la >= 2 && lb >= 2 && (ca == '\'' || ca == '"') && (cb == '\'' || cb == '"') then
               if contains (Pattern "\\") a || contains (Pattern "\\") b then unquote a == unquote b
               else if la /= lb then false
               else if ca == cb && CU.charAt (la - 1) a == CU.charAt (lb - 1) b then false
               else CU.slice 1 (la - 1) a == CU.slice 1 (lb - 1) b
             else if ca /= '\'' && ca /= '"' && ca /= '`' && cb /= '\'' && cb /= '"' && cb /= '`' then
               false
             else unquote a == unquote b
           _, _ -> unquote a == unquote b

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
    -- Raw CR and CRLF in a template both cook to LF. Do this while
    -- scanning the source, before escaped carriage returns are decoded.
    | at i == '\r' = loop (if at (i + 1) == '\n' then i + 2 else i + 1) (Cons '\n' acc)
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
synthesized = quote true

-- TypeScript diagnostics preserve printable Unicode in a literal.
quoted :: String -> String
quoted = quote false

quote :: Boolean -> String -> String
quote ascii value = "\"" <> CU.fromCharArray (A.concat (A.mapWithIndex escape units)) <> "\""
  where
  units = CU.toCharArray value
  hex n = CU.take 1 (CU.drop (mod n 16) "0123456789ABCDEF")
  isHigh n = n >= 55296 && n <= 56319
  isLow n = n >= 56320 && n <= 57343
  loneSurrogate i n
    | isHigh n = case A.index units (i + 1) of
        Just next -> not (isLow (toCharCode next))
        Nothing -> true
    | isLow n = case A.index units (i - 1) of
        Just prev -> not (isHigh (toCharCode prev))
        Nothing -> true
    | otherwise = false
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
    | c < ' ' || c == '\x2028' || c == '\x2029' || loneSurrogate i (toCharCode c) || ascii && c > '\x7F' =
        let n = toCharCode c
        in CU.toCharArray ("\\u" <> hex (n / 4096) <> hex (n / 256) <> hex (n / 16) <> hex n)
    | otherwise = [c]

-- Literal types compare by integer value. Convert radix spellings with
-- small decimal limbs so neither Number rounding nor signed Int overflow
-- can conflate distinct values. The emitter retains the original tokens.
bigInt :: String -> String
bigInt raw =
  let negative = CU.take 1 raw == "-"
      text = CU.dropRight 1 (if negative then CU.drop 1 raw else raw)
      prefix = CU.take 2 text
      base
        | prefix == "0x" || prefix == "0X" = 16
        | prefix == "0b" || prefix == "0B" = 2
        | prefix == "0o" || prefix == "0O" = 8
        | otherwise = 10
      digits = A.filter (_ /= '_') (CU.toCharArray (if base == 10 then text else CU.drop 2 text))
      value c
        | c >= 'a' = toCharCode c - 87
        | c >= 'A' = toCharCode c - 55
        | otherwise = toCharCode c - 48
      step limbs c = advance limbs (value c) Nil
      advance Nil 0 acc = List.reverse acc
      advance Nil carry acc = List.reverse (Cons carry acc)
      advance (Cons x xs) carry acc =
        let n = base * x + carry
        in advance xs (n / 10000000) (Cons (mod n 10000000) acc)
      render Nil = "0"
      render (Cons x xs) = foldl (\s n -> s <> CU.takeRight 7 ("000000" <> show n)) (show x) xs
      decimal = if base == 10 then CU.fromCharArray digits else render (List.reverse (foldl step Nil digits))
  in (if negative && decimal /= "0" then "-" else "") <> decimal <> "n"
