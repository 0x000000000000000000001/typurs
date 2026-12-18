module Typurs.Parser.Cursor where

import Prelude
import Data.List (List(..))
import Data.Array as Array
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Map as Map
import Data.Tuple (Tuple)
import Typurs.ExportNames as Exposed
import Typurs.Scanner as S
import Typurs.Syntax (Binding, Diagnostic, Stmt)

-- Each branch owns its token index and edit history. Speculative parses can
-- be discarded without leaking diagnostics or edits into the chosen branch.
type Span = { lo :: Int, hi :: Int, text :: String }
type Specifier = { at :: Int, source :: String, local :: String, typeOnly :: Boolean, defaultImport :: Boolean }
type Dependency =
  { at :: Int, path :: String, names :: Array Specifier
  , first :: Int, last :: Int, bare :: Boolean, forward :: Boolean
  }

-- Inline import types and import() calls are dependencies without
-- being module indicators. An export-from clause is a static edge.
staticDependency :: S.Stream -> Dependency -> Boolean
staticDependency s dep = not dep.forward || S.lexeme s dep.first /= "import"

-- A named export records source and public names separately. A from-token
-- of -1 denotes a local list. -2 marks a default declaration, -3 an
-- export assignment and -4 a re-exported import assignment.
type ExportClause =
  { names :: Array Specifier, first :: Int, last :: Int, from :: Int }

-- Namespace bodies have their own export list. Keep the lexical nesting
-- instead of leaking their declarations into the surrounding module.
type ExportedMember =
  { first :: Int, last :: Int, name :: String, enumAt :: Int, implicitFirst :: Boolean }

data Namespace = Namespace NamespaceInfo

type AttributeConstraint = { key :: String, values :: Array String }

type NamespaceInfo =
  { name :: String, at :: Int, first :: Int, open :: Int, last :: Int
  , ambient :: Boolean, exported :: Boolean, dotted :: Boolean
  , invalidImports :: List Dependency, recovered :: Array Binding
  , attributes :: Array AttributeConstraint, body :: Array Stmt, children :: List Namespace, members :: List ExportedMember
  , exports :: List Exposed.Name, clauses :: List ExportClause }

-- The first token of a statement list identifies its lexical scope.
-- All clauses of one switch use the same scope.
type EnumSite = { scope :: Int, name :: String, first :: Int, last :: Int }

-- A declaration starts numbering at zero, even when it reopens an
-- enum. References can still use constants from earlier declarations.
-- Dynamic members have no compile-time literal. Runtime references
-- preserve the read expression instead of folding a synthetic ordinal.
data EnumValue = Numeric Number | Text String | Dynamic String
type EnumEntry = { at :: Int, value :: EnumValue, duplicate :: Boolean }
type EnumGroup =
  { values :: Map.Map String EnumEntry, implicit :: Boolean
  , local :: List Int, exported :: List Int }

type History =
  { signatureInitializer :: Cursor -> Cursor
  , firstDecorator :: Int, emittedDecorator :: Int, lastNewTarget :: Int
  , declarationFile :: Boolean, reservedAngles :: Boolean, allowDefer :: Boolean, meta :: List Int, problem :: Diagnostic, recovery :: Array Diagnostic, issues :: List Diagnostic, syntaxErrors :: List Diagnostic, edits :: List Span
  , enumOwner :: { scope :: Int, parent :: Int }, enumGroups :: Map.Map (Tuple Int String) EnumGroup
  , typeMembers :: Map.Map String (List String)
  , enums :: List EnumSite, queries :: Set.Set String, hasConstEnums :: Boolean, retryEnums :: Boolean, hasAliases :: Boolean
  , inClass :: Boolean, allowAwait :: Boolean, allowYield :: Boolean, namespaceDepth :: Int, namespacePath :: String, members :: List ExportedMember, namespaces :: List Namespace, globals :: List Int
  , exportedVars :: Map.Map String Int, invalidImports :: List Dependency, imports :: List Dependency, exports :: List Exposed.Name, clauses :: List ExportClause
  }

-- Keep the hot fields (input, token, recursion depth and whether to emit)
-- directly in the constructor. An advance shares the unchanged history.
data Cursor = Cursor S.Stream Int Int Boolean History
type Parsed a = { node :: a, rest :: Cursor }

initial :: (Cursor -> Cursor) -> Boolean -> Boolean -> Boolean -> Boolean -> S.Stream -> Cursor
initial signatureInitializer keep declarationFile reservedAngles allowDefer s = Cursor s 0 0 keep
  { signatureInitializer, exportedVars: Map.empty
  , firstDecorator: -1, emittedDecorator: -1, lastNewTarget: -1
  , declarationFile, reservedAngles, allowDefer, meta: Nil, enumOwner: { scope: -1, parent: -1 }, enumGroups: Map.empty, enums: Nil
  , inClass: false, allowAwait: true, allowYield: false, namespaceDepth: 0, namespacePath: "", members: Nil, namespaces: Nil, globals: Nil
  , hasConstEnums: false, retryEnums: false, hasAliases: false, queries: Set.empty, typeMembers: Map.empty, edits: Nil, recovery: [], issues: Nil, syntaxErrors: Nil, invalidImports: Nil, imports: Nil, exports: Nil, clauses: Nil
  , problem: { at: 0, site: -1, code: 0, message: "" }
  }

-- A missing decorated declaration or expression is reported at the
-- previous token's end, before any trivia separating the next token.
afterDecorator :: Int -> String -> Cursor -> Cursor
afterDecorator code message (Cursor s i d keep h) =
  let err = { at: S.end s (i - 1), site: -1, code, message }
  in Cursor s i d keep (h { syntaxErrors = Cons err h.syntaxErrors })

rememberDecorator :: Int -> Boolean -> Cursor -> Cursor
rememberDecorator first ambientClass (Cursor s i d keep h) = Cursor s i d keep (h
  { firstDecorator = if h.firstDecorator < 0 then first else min first h.firstDecorator
  , emittedDecorator = if ambientClass then h.emittedDecorator else if h.emittedDecorator < 0 then first else min first h.emittedDecorator })

-- Only values mentioned by a type query need an entry in the type environment.
-- Qualified uses belong to the same speculative branch as their syntax.
addTypeMember :: String -> String -> Cursor -> Cursor
addTypeMember root member c@(Cursor s i d keep h)
  | h.declarationFile =
      let uses = Map.alter (Just <<< Cons member <<< fromMaybe Nil) root h.typeMembers
      in Cursor s i d keep (h { typeMembers = uses })
  | otherwise = c

addQuery :: String -> Cursor -> Cursor
addQuery root (Cursor s i d keep h) =
  Cursor s i d keep (h { queries = Set.insert root h.queries })

-- Ordinary functions and class bodies delimit new.target. Return the
-- previous marker so only lexical arrows propagate uses outwards.
endTargetScope :: Cursor -> Cursor -> Cursor
endTargetScope start end@(Cursor s i d keep h)
  | h.lastNewTarget < index start = end
  | otherwise = Cursor s i d keep (h { lastNewTarget = (history start).lastNewTarget })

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
addExport = addExportAs Exposed.Both

addExportAs :: Exposed.Meaning -> String -> Cursor -> Cursor
addExportAs meaning name (Cursor s i d keep h) = Cursor s i d keep (h { exports = Cons {name, meaning} h.exports })

-- Keep the source extent of a declaration. Function and class exports
-- become assignments immediately after the declaration inside the IIFE.
addMember :: Cursor -> String -> Cursor -> Cursor
addMember start name (Cursor s i d keep h) =
  let first = index start
      enumAt = if name /= "" && S.lexeme s (first + 1) == "enum" then first + 2 else -1
      implicitFirst = enumAt >= 0 && S.lexeme s (enumAt + 2) /= "}" && S.lexeme s (enumAt + 3) /= "="
      member = { first, last: i - 1, name, enumAt, implicitFirst }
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

-- A tag suppresses invalid-escape diagnostics in its own raw segments.
-- Preserve absolute offsets separately from token-based grammar errors.
nextChunk :: Cursor -> Cursor
nextChunk c@(Cursor s i d keep h) = case S.templateErrors s i of
  Nil -> next c
  errors -> Cursor s (i + 1) d keep (h { syntaxErrors = errors <> h.syntaxErrors })

failed :: Cursor -> Boolean
failed c = (history c).problem.code /= 0

eof :: Cursor -> Boolean
eof c = index c >= S.count (stream c)

lineBreak :: Cursor -> Boolean
lineBreak c = S.hasLineBreak (stream c) (index c)

problem :: Int -> String -> Cursor -> Cursor
problem code message c@(Cursor s i d keep h)
  | failed c = c
  | otherwise = Cursor s i d keep (h { problem = { at: i, site: -1, code, message } })

-- A failed production can still detect missing delimiters before the
-- next synchronization point. These are syntax errors even under noCheck.
recoverAt :: Int -> Int -> String -> Cursor -> Cursor
recoverAt at code message c@(Cursor s i d keep h)
  | not (failed c) = c
  | otherwise = Cursor s i d keep (h { recovery = Array.snoc h.recovery { at, site: -1, code, message } })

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
  | otherwise = Cursor s i d keep (h { issues = Cons { at, site: -1, code, message } h.issues })

unsupported :: String -> Cursor -> Cursor
unsupported feature c = problem 90001 ("Typurs does not support " <> feature <> " yet.") c

enter :: Cursor -> Cursor
enter c@(Cursor s i d keep h)
  | d >= 128 = problem 90002 "Nesting limit exceeded." c
  | otherwise = Cursor s i (d + 1) keep h

leave :: forall a. Parsed a -> Parsed a
leave p = case p.rest of
  Cursor s i d keep h -> done p.node (Cursor s i (d - 1) keep h)

-- Recoverable syntax diagnostics use source offsets, like scanner
-- errors. They remain visible under noCheck and bypass @ts-ignore.
syntaxError :: Int -> String -> Cursor -> Cursor
syntaxError code message c = syntaxErrorAt (index c) code message c

syntaxErrorAt :: Int -> Int -> String -> Cursor -> Cursor
syntaxErrorAt pos code message (Cursor s i d keep h) =
  let error = { at: S.start s pos, site: -1, code, message }
  in Cursor s i d keep (h { syntaxErrors = Cons error h.syntaxErrors })

-- A spelling such as typ\u0065 is legal as an IdentifierName. Only
-- diagnose it when the grammar actually consumes the word as a keyword.
keywordAt :: Cursor -> Cursor
keywordAt c@(Cursor s i _ _ _)
  | S.escapedIdentifier s i = syntaxError 1260 "Keywords cannot contain escape characters." c
  | otherwise = c

nextKeyword :: Cursor -> Cursor
nextKeyword c = next (keywordAt c)

eat :: String -> Cursor -> Cursor
eat s c = if token c == s then nextKeyword c else c

expect :: String -> Cursor -> Cursor
expect s c =
  if token c == s then nextKeyword c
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

-- Unlike an inline type annotation, a fully erased declaration takes
-- its own comments with it. Record the same range for source maps.
eraseDeclaration :: Cursor -> Cursor -> Cursor
eraseDeclaration before after@(Cursor s i d true h)
  | index before < i && not (failed after) =
      let range = S.declarationRange s (index before) (i - 1)
          lo = S.start s (index before)
          hi = S.end s (i - 1)
          -- Declaration emit indexes the exact token span. Keep leading
          -- and trailing trivia separate, in descending source order.
          trim a b edits = if a < b then Cons { lo: a, hi: b, text: "" } edits else edits
          previous = trim range.lo lo (history before).edits
          declaration = Cons { lo, hi, text: "" } previous
      in Cursor s i d true (h { edits = trim hi range.hi declaration })
eraseDeclaration _ after = after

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
separated = separatedWithRecovery true

-- Skip already diagnosed tokens when looking for a list element or a
-- delimiter. Type arguments end at the first unexpected token instead.
separatedWithRecovery :: forall a. Boolean -> String -> (Cursor -> Parsed a) -> Cursor -> Parsed (Array a)
separatedWithRecovery recover close parseItem = loop []
  where
  loop acc c
    | failed c = done acc c
    | token c == close = done acc (next c)
    | eof c = done acc (expect close c)
    | recover && kind c == "invalid" = loop acc (next c)
    | otherwise =
        let p = parseItem c
            more = Array.snoc acc p.node
        in if token p.rest == "," then loop more (next p.rest)
           else if recover && kind p.rest == "invalid" && not (failed p.rest) then loop more (next p.rest)
           else done more (expect close p.rest)
