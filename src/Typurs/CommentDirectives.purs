module Typurs.CommentDirectives (Directive, Rules, Pending, Issue, collect, suppressed, apply, finish) where

import Prelude hiding (apply)
import Data.Array as A
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..), isJust)
import Data.String (Pattern(..), contains, toLower)
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic)

type Directive = { at :: Int, expect :: Boolean }
type Rules = { unchecked :: Boolean, lines :: Map.Map Int Directive }

-- Comments are only in the gaps between tokens. A string, regex, or
-- template chunk containing a directive cannot introduce one.
collect :: Boolean -> S.Stream -> Rules
collect skip s =
  if skip then empty
  else
    let text = S.slice s 0 (S.start s count)
    in if contains (Pattern "@ts-") text || contains (Pattern "@TS-") text ||
          contains (Pattern "@Ts-") text || contains (Pattern "@tS-") text
       then tokens 0 0 empty else empty
  where
  empty = { unchecked: false, lines: Map.empty }
  count = S.count s
  ch = S.unitAt s
  tokens token from rules =
    let next = gap (token == 0) (S.start s token) from rules
    in if token == count then next else tokens (token + 1) (S.end s token) next
  gap leading stop i rules
    | i >= stop = rules
    | i == 0 && ch i == '#' && ch 1 == '!' = gap leading stop (lineEnd 2) rules
    | ch i == '/' && ch (i + 1) == '/' =
        let end = lineEnd (i + 2)
            open = markers false (i + 2)
            pos = blanks s open
            updated = if leading && open <= i + 3 && ch pos == '@' then pragma (pos + 1) rules else rules
        in gap leading stop end (insert i pos updated)
    | ch i == '/' && ch (i + 1) == '*' =
        let block = blockEnd (i + 2) i
            pos = blanks s (markers true (blanks s block.last))
        in gap leading stop block.after (insert block.last pos rules)
    | otherwise = gap leading stop (i + 1) rules
  endOfFile = S.start s count
  lineEnd i
    | i >= endOfFile || newline (ch i) = i
    | otherwise = lineEnd (i + 1)
  -- A block directive starts on the last line of the comment.
  blockEnd i last
    | i >= endOfFile = { last, after: i }
    | ch i == '*' && ch (i + 1) == '/' = { last, after: i + 2 }
    | otherwise = blockEnd (i + 1) (if newline (ch i) then i + 1 else last)
  markers block i
    | ch i == '/' || block && ch i == '*' = markers block (i + 1)
    | otherwise = i
  nameEnd i =
    let c = ch i
    in if c >= 'A' && c <= 'Z' || c >= 'a' && c <= 'z' || c == '-' then nameEnd (i + 1) else i
  pragma i rules = case toLower (S.slice s i (nameEnd i)) of
    "ts-nocheck" -> rules { unchecked = true }
    "ts-check" -> rules { unchecked = false }
    _ -> rules
  insert at i rules
    | ch i /= '@' = rules
    | otherwise =
        let expect = S.slice s i (i + 16) == "@ts-expect-error"
        in if expect || S.slice s i (i + 10) == "@ts-ignore"
           then rules { lines = Map.insert (lineOf s at) { at, expect } rules.lines }
           else rules

newline :: Char -> Boolean
newline c = c == '\n' || c == '\r' || c == '\x2028' || c == '\x2029'

blanks :: S.Stream -> Int -> Int
blanks s i
  | S.unitAt s i == ' ' || S.unitAt s i == '\t' = blanks s (i + 1)
  | otherwise = i

-- The scanner already indexes line starts in UTF-16 code units.
lineOf :: S.Stream -> Int -> Int
lineOf s at = search 0 (at + 1)
  where
  search lo hi
    | lo + 1 >= hi = lo
    | otherwise =
        let mid = lo + div (hi - lo) 2
            start = S.lineStart s mid
        in if start < 0 || start > at then search lo mid else search mid hi

preceding :: S.Stream -> Rules -> Int -> Maybe Int
preceding s rules at
  | Map.isEmpty rules.lines = Nothing
  | otherwise = seek (lineOf s at - 1)
  where
  seek line
    | line < 0 = Nothing
    | Map.member line rules.lines = Just line
    | otherwise =
        let pos = blanks s (S.lineStart s line)
            c = S.unitAt s pos
        in if c == '\r' || c == '\n' || c == '/' && S.unitAt s (pos + 1) == '/'
           then seek (line - 1) else Nothing

suppressed :: S.Stream -> Rules -> Diagnostic -> Boolean
suppressed s rules d = d.code < 90000 && (rules.unchecked || isJust (preceding s rules d.at))

-- Each directive covers every diagnostic on the target line. Reference
-- resolution is filtered separately and cannot consume an expectation.
apply :: S.Stream -> Rules -> Array Diagnostic -> Array Diagnostic ->
  { errors :: Array Diagnostic, unused :: Map.Map Int Diagnostic }
apply s rules semantic refs
  | rules.unchecked = { errors: A.filter (\d -> d.code >= 90000) (semantic <> refs), unused: Map.empty }
  | Map.isEmpty rules.lines = { errors: semantic <> refs, unused: Map.empty }
  | otherwise =
      let checked = A.foldl visit { unused: rules.lines, errors: Nil } semantic
      in { errors: A.fromFoldable checked.errors <> A.filter (not <<< suppressed s rules) refs
         , unused: Map.mapMaybe unused checked.unused }
  where
  visit state d = case preceding s rules d.at of
    Just line | d.code < 90000 -> state { unused = Map.delete line state.unused }
    _ -> state { errors = Cons d state.errors }
  unused dir
    | dir.expect = Just { at: dir.at, site: -1, code: 2578, message: "Unused '@ts-expect-error' directive." }
    | otherwise = Nothing

-- Global name conflicts are discovered only after all scripts have been
-- bound. A directive consumed locally can still suppress a second error.
type Issue = { at :: Int, text :: String }
type Pending = { stream :: S.Stream, rules :: Rules, unused :: Map.Map Int String }

finish :: Pending -> Array Issue -> Array String
finish pending issues
  | pending.rules.unchecked = []
  | otherwise =
      let checked = A.foldl visit { unused: pending.unused, errors: Nil } issues
      in A.fromFoldable (Map.values checked.unused) <> A.reverse (A.fromFoldable checked.errors)
  where
  visit state d = case preceding pending.stream pending.rules d.at of
    Just line -> state { unused = Map.delete line state.unused }
    Nothing -> state { errors = Cons d.text state.errors }
