module Typurs.SourceMap (mappings, document, relativePath) where

import Prelude
import Data.Array as A
import Data.Char (toCharCode)
import Data.List (List(..))
import Data.Maybe (fromMaybe)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as U
import Typurs.Parser.Cursor (Span)
import Typurs.Scanner as S

-- Offset of column zero in the generated line, measured in the original
-- source's UTF-16 coordinates. Each edit shifts this base until the next
-- retained line break. The scanner already indexes line starts and tokens.
type State =
  { token :: Int, line :: Int, base :: Int
  , prevGenerated :: Int, prevLine :: Int, prevColumn :: Int
  , chunks :: List String
  }

mappings :: S.Stream -> List Span -> String
mappings s edits = loop edits
  { token: 0, line: 0, base: 0
  , prevGenerated: -1, prevLine: 0, prevColumn: 0, chunks: Nil
  }
  where
  loop pending state = case pending of
    Nil ->
      let final = advance s true (S.end s (S.count s)) state
      in joinWith "" (A.reverse (A.fromFoldable final.chunks))
    Cons e rest
      | e.text /= "" && e.text == S.slice s e.lo e.hi -> loop rest state
      | otherwise ->
          let start = advance s true e.lo state
              after = if e.text == "" then start else replacement s e start
              skipped = advance s false e.hi after
          in loop rest (skipped { base = skipped.base + e.hi - e.lo })

-- Walk both sorted indexes only once. An erased newline advances just
-- the source line. A retained one also resets the generated column.
advance :: S.Stream -> Boolean -> Int -> State -> State
advance s keep stop z =
  let offset = S.start s z.token
      nextLine = S.lineStart s (z.line + 1)
  in if nextLine >= 0 && nextLine <= stop && nextLine <= offset then
       let moved = z { line = z.line + 1 }
           line = newline nextLine moved
           inside = z.token > 0 && S.end s (z.token - 1) > nextLine
           next = if not keep then moved
                  else if inside then segment 0 0 line
                  else line
       in advance s keep stop next
     else if offset < stop then
       let next = if keep then segment (offset - z.base) (offset - S.lineStart s z.line) z else z
       in advance s keep stop (next { token = z.token + 1 })
     else z

-- An elided import can retain a subset of its original names. Match those
-- tokens in order, even when several original lines collapse onto one.
-- Synthetic code (such as an enum wrapper) points back to its declaration.
replacement :: S.Stream -> Span -> State -> State
replacement s edit start =
  let output = S.scanProgram edit.text
      generated = edit.lo - start.base
      column = edit.lo - S.lineStart s start.line
      synthetic line z =
        let offset = S.lineStart output line
        in if offset < 0 then z else
             synthetic (line + 1) (segment 0 column (newline (edit.lo + offset) z))
      matches i j =
        S.lexeme output i == S.lexeme s j &&
          (S.lexeme s (j + 1) /= "as" ||
            (S.lexeme output (i + 1) == "as" && S.lexeme output (i + 2) == S.lexeme s (j + 2)))
      align i z
        | i >= S.count output || S.start s z.token >= edit.hi = z
        | not (matches i z.token) = align i (z { token = z.token + 1 })
        | otherwise =
            let offset = S.start s z.token
                moved = advance s false offset z
                token = segment (generated + S.start output i) (offset - S.lineStart s moved.line) moved
            in align (i + 1) (token { token = z.token + 1 })
      mapped = case S.lexeme s start.token of
        "import" -> align 0 start
        "export" | S.lexeme output 1 == "{" -> align 0 start
        _ -> synthetic 1 (segment generated column start)
  in mapped { base = mapped.base - U.length edit.text }

newline :: Int -> State -> State
newline base z = z { base = base, prevGenerated = -1, chunks = Cons ";" z.chunks }

-- Source Map v3 has one input file per output. The source index delta is
-- always zero ("A"). Only generated columns restart on each new line.
segment :: Int -> Int -> State -> State
segment generated column z =
  let previous = z.prevGenerated
      text = (if previous < 0 then "" else ",") <> vlq (generated - max 0 previous)
          <> "A" <> vlq (z.line - z.prevLine) <> vlq (column - z.prevColumn)
  in z { prevGenerated = generated, prevLine = z.line, prevColumn = column, chunks = Cons text z.chunks }

vlq :: Int -> String
vlq delta =
  let magnitude = if delta < 0 then -delta else delta
      first = mod magnitude 16 * 2 + if delta < 0 then 1 else 0
  in encode first (magnitude / 16)
  where
  encode bits remaining
    | remaining == 0 = digit bits
    | otherwise = digit (32 + bits) <> encode (mod remaining 32) (remaining / 32)
  digit n = U.take 1 (U.drop n "ABCDEFGHIJKLMNOPQRSTUVWXYZabcdefghijklmnopqrstuvwxyz0123456789+/")

document :: String -> String -> String -> String -> { js :: String, json :: String }
document source target js mapping =
  let path = split (Pattern "/") target
      file = fromMaybe "" (A.last path)
      relative = relativePath (A.dropEnd 1 path) (split (Pattern "/") source)
      break = if js == "" || U.takeRight 1 js == "\n" then "" else "\n"
  in { js: js <> break <> "//# sourceMappingURL=" <> url file <> ".map\n"
     , json: "{\"version\":3,\"file\":" <> quote file <> ",\"sourceRoot\":\"\",\"sources\":["
         <> quote relative <> "],\"names\":[],\"mappings\":\"" <> mapping <> "\"}"
     }

relativePath :: Array String -> Array String -> String
relativePath directory file = loop 0
  where
  loop i
    | i < A.length directory && A.index directory i == A.index file i = loop (i + 1)
    | otherwise = joinWith "/" (A.replicate (A.length directory - i) ".." <> A.drop i file)

hex :: Int -> String
hex n =
  let digit i = U.take 1 (U.drop i "0123456789ABCDEF")
  in digit (n / 16) <> digit (mod n 16)

quote :: String -> String
quote text = "\"" <> U.fromCharArray (A.concatMap escape (U.toCharArray text)) <> "\""
  where
  escape c
    | c == '"' || c == '\\' = [ '\\', c ]
    | c < ' ' = U.toCharArray ("\\u00" <> hex (toCharCode c))
    | otherwise = [ c ]

-- sourceMappingURL is a URL component. Encode UTF-8 bytes for names that
-- include spaces, Unicode or characters with URL or comment semantics.
url :: String -> String
url file = loop 0 ""
  where
  units = U.toCharArray file
  code i = toCharCode (fromMaybe '\x0' (A.index units i))
  byte n = "%" <> hex n
  tail n = byte (128 + mod n 64)
  loop i acc
    | i >= A.length units = acc
    | otherwise =
        let n = code i
            pair = n >= 55296 && n <= 56319 && i + 1 < A.length units
            full = if pair then 65536 + (n - 55296) * 1024 + code (i + 1) - 56320 else n
            part
              | n >= 65 && n <= 90 || n >= 97 && n <= 122 || n >= 48 && n <= 57 || A.elem n [45, 46, 95, 126] =
                  U.singleton (fromMaybe '\x0' (A.index units i))
              | full < 128 = byte full
              | full < 2048 = byte (192 + full / 64) <> tail full
              | full < 65536 = byte (224 + full / 4096) <> tail (full / 64) <> tail full
              | otherwise = byte (240 + full / 262144) <> tail (full / 4096) <> tail (full / 64) <> tail full
        in loop (i + if pair then 2 else 1) (acc <> part)
