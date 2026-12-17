module Typurs.Parser.Cursor where

import Prelude
import Data.List (List(..))
import Data.Array as Array
import Data.Set as Set
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, Stmt)

-- Each branch owns its token index and edit history. Speculative parses can
-- be discarded without leaking diagnostics or edits into the chosen branch.
type Span = { lo :: Int, hi :: Int, text :: String }
type Specifier = { at :: Int, source :: String, local :: String, typeOnly :: Boolean, defaultImport :: Boolean }
type Dependency =
  { at :: Int, path :: String, names :: Array Specifier
  , first :: Int, last :: Int, bare :: Boolean, forward :: Boolean
  }

-- A named export records source and public names separately. A from-token
-- of -1 denotes a local list. -2 marks a default declaration, -3 an
-- export assignment and -4 a re-exported import assignment.
type ExportClause =
  { names :: Array Specifier, first :: Int, last :: Int, from :: Int }

-- Namespace bodies have their own export list. Keep the lexical nesting
-- instead of leaking their declarations into the surrounding module.
type ExportedMember = { first :: Int, last :: Int, name :: String }

data Namespace = Namespace NamespaceInfo

type NamespaceInfo =
  { name :: String, at :: Int, first :: Int, open :: Int, last :: Int
  , ambient :: Boolean, exported :: Boolean, dotted :: Boolean
  , body :: Array Stmt, children :: List Namespace, members :: List ExportedMember
  , exports :: List String, clauses :: List ExportClause }

type History =
  { declarationFile :: Boolean, problem :: Diagnostic, issues :: List Diagnostic, edits :: List Span
  , queries :: Set.Set String
  , allowAwait :: Boolean, allowYield :: Boolean, namespaceDepth :: Int, namespacePath :: String, members :: List ExportedMember, namespaces :: List Namespace, globals :: List Int
  , imports :: List Dependency, exports :: List String, clauses :: List ExportClause
  }

-- Keep the hot fields (input, token, recursion depth and whether to emit)
-- directly in the constructor. An advance shares the unchanged history.
data Cursor = Cursor S.Stream Int Int Boolean History
type Parsed a = { node :: a, rest :: Cursor }

initial :: Boolean -> Boolean -> S.Stream -> Cursor
initial keep declarationFile s = Cursor s 0 0 keep
  { declarationFile, allowAwait: true, allowYield: false, namespaceDepth: 0, namespacePath: "", members: Nil, namespaces: Nil, globals: Nil, queries: Set.empty, edits: Nil, issues: Nil, imports: Nil, exports: Nil, clauses: Nil
  , problem: { at: 0, code: 0, message: "" }
  }

-- Only values mentioned by a type query need an entry in the type environment.
addQuery :: String -> Cursor -> Cursor
addQuery root (Cursor s i d keep h) =
  Cursor s i d keep (h { queries = Set.insert root h.queries })

-- Await and yield are scoped independently. Ordinary nested functions,
-- including arrow bodies, must restore both flags on exit.
functionBody :: forall a. Boolean -> Boolean -> (Cursor -> Parsed a) -> Cursor -> Parsed a
functionBody async generator parse c =
  let set a g (Cursor s i d keep h) = Cursor s i d keep (h { allowAwait = a, allowYield = g })
      outer = history c
  in if outer.allowAwait == async && outer.allowYield == generator then parse c
     else
       let p = parse (set async generator c)
       in done p.node (set outer.allowAwait outer.allowYield p.rest)

stream :: Cursor -> S.Stream
stream (Cursor s _ _ _ _) = s

history :: Cursor -> History
history (Cursor _ _ _ _ h) = h

index :: Cursor -> Int
index (Cursor _ i _ _ _) = i

depth :: Cursor -> Int
depth (Cursor _ _ d _ _) = d

topLevel :: Cursor -> Boolean
topLevel c = depth c == (history c).namespaceDepth

addExport :: String -> Cursor -> Cursor
addExport n (Cursor s i d keep h) = Cursor s i d keep (h { exports = Cons n h.exports })

-- Keep the source extent of a declaration. Function and class exports
-- become assignments immediately after the declaration inside the IIFE.
addMember :: Cursor -> String -> Cursor -> Cursor
addMember start name (Cursor s i d keep h) =
  let member = { first: index start, last: i - 1, name }
  in Cursor s i d keep (h { members = Cons member h.members })

addClause :: ExportClause -> Cursor -> Cursor
addClause clause (Cursor s i d keep h) = Cursor s i d keep (h { clauses = Cons clause h.clauses })

addImport :: Dependency -> Cursor -> Cursor
addImport dep (Cursor s i d keep h) = Cursor s i d keep (h { imports = Cons dep h.imports })

done :: forall a. a -> Cursor -> Parsed a
done node rest = { node, rest }

token :: Cursor -> String
token c = S.lexeme (stream c) (index c)

peek :: Cursor -> String
peek c = S.lexeme (stream c) (index c + 1)

kind :: Cursor -> String
kind c = S.kind (stream c) (index c)

next :: Cursor -> Cursor
next (Cursor s i d keep h) = Cursor s (i + 1) d keep h

failed :: Cursor -> Boolean
failed c = (history c).problem.code /= 0

eof :: Cursor -> Boolean
eof c = index c >= S.count (stream c)

lineBreak :: Cursor -> Boolean
lineBreak c = S.hasLineBreak (stream c) (index c)

problem :: Int -> String -> Cursor -> Cursor
problem code message c@(Cursor s i d keep h)
  | failed c = c
  | otherwise = Cursor s i d keep (h { problem = { at: i, code, message } })

-- Non-fatal grammar checks keep parsing so independent errors are retained.
-- Speculative parses share their input history and can discard their own issues.
issue :: Int -> String -> Cursor -> Cursor
issue code message c = issueAt (index c) code message c

-- A negative token reference denotes the preceding token's end, even
-- when comments or line breaks separate it from the next token.
issueAfter :: Int -> Int -> String -> Cursor -> Cursor
issueAfter at = issueAt (-1 - at)

issueAt :: Int -> Int -> String -> Cursor -> Cursor
issueAt at code message c@(Cursor s i d keep h)
  | failed c = c
  | otherwise = Cursor s i d keep (h { issues = Cons { at, code, message } h.issues })

unsupported :: String -> Cursor -> Cursor
unsupported feature c = problem 90001 ("Typurs does not support " <> feature <> " yet.") c

enter :: Cursor -> Cursor
enter c@(Cursor s i d keep h)
  | d >= 128 = problem 90002 "Nesting limit exceeded." c
  | otherwise = Cursor s i (d + 1) keep h

leave :: forall a. Parsed a -> Parsed a
leave p = case p.rest of
  Cursor s i d keep h -> done p.node (Cursor s i (d - 1) keep h)

eat :: String -> Cursor -> Cursor
eat s c = if token c == s then next c else c

expect :: String -> Cursor -> Cursor
expect s c =
  if token c == s then next c
  else problem 1005 ("'" <> s <> "' expected.") c

name :: Cursor -> Cursor
name c = if kind c == "identifier" then next c else problem 1003 "Identifier expected." c

semi :: Cursor -> Cursor
semi c
  | token c == ";" = next c
  | eof c || token c == "}" || lineBreak c = c
  | otherwise = problem 1005 "';' expected." c

-- Replace the whole range in one edit, subsuming edits made inside it.
erase :: Cursor -> Cursor -> Cursor
erase before after = replaceSpan before after ""

replaceSpan :: Cursor -> Cursor -> String -> Cursor
replaceSpan before after@(Cursor s i d keep h) text
  | not keep || index before >= i || failed after = after
  | otherwise =
      let lo = S.start s (index before)
          hi = S.end s (i - 1)
      in Cursor s i d keep (h { edits = Cons { lo, hi, text } (history before).edits })

-- The caller consumes the opening delimiter. Empty and trailing-comma
-- lists are permitted here. Productions with stricter rules check them.
separated :: forall a. String -> (Cursor -> Parsed a) -> Cursor -> Parsed (Array a)
separated close parseItem = loop []
  where
  loop acc c
    | failed c = done acc c
    | token c == close = done acc (next c)
    | eof c = done acc (expect close c)
    | otherwise =
        let p = parseItem c
            more = Array.snoc acc p.node
        in if token p.rest == "," then loop more (next p.rest)
           else done more (expect close p.rest)
