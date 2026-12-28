module Typurs.Parser.Cursor where

import Prelude
import Data.List (List(..))
import Data.Array as Array
import Data.Maybe (Maybe(..))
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
staticDependency s dep = not dep.forward || not (S.isToken s dep.first "import")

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

type ParseConfig =
  { signatureInitializer :: Cursor -> Cursor
  , reservedAngles :: Boolean
  , allowDefer :: Boolean
  }

type ColdHistory =
  { firstDecorator :: Int
  , emittedDecorator :: Int
  , lastNewTarget :: Int
  , instantiation :: { start :: Int, end :: Int }
  , meta :: List Int
  , recovery :: Array Diagnostic
  , issues :: List Diagnostic
  , syntaxErrors :: List Diagnostic
  , enumOwner :: { scope :: Int, parent :: Int }
  , enumGroups :: Map.Map (Tuple Int String) EnumGroup
  , enums :: List EnumSite
  , retryEnums :: Boolean
  , queries :: Set.Set String
  , namespacePath :: String
  , members :: List ExportedMember
  , globals :: List Int
  , exportedVars :: Map.Map String Int
  , invalidImports :: List Dependency
  , thisTypes :: Int
  }

type History =
  { cfg :: ParseConfig
  , cold :: ColdHistory
  , declarationFile :: Boolean
  , allowAwait :: Boolean
  , allowYield :: Boolean
  , inClass :: Boolean
  , namespaceDepth :: Int
  , hasAliases :: Boolean
  , hasConstEnums :: Boolean
  , problem :: Diagnostic
  , edits :: List Span
  , typeMembers :: Map.Map String (Set.Set String)
  , imports :: List Dependency
  , exports :: List Exposed.Name
  , clauses :: List ExportClause
  , namespaces :: List Namespace
  }

-- Keep the hot fields (input, token, recursion depth, emit flag, and
-- failure status) directly in the constructor. An advance shares the
-- unchanged history, and `failed` reads a single inline boolean.
data Cursor = Cursor S.Stream Int Int Boolean Boolean History
type Parsed a = { node :: a, rest :: Cursor }

initial :: (Cursor -> Cursor) -> Boolean -> Boolean -> Boolean -> Boolean -> S.Stream -> Cursor
initial signatureInitializer keep declarationFile reservedAngles allowDefer s = Cursor s 0 0 keep false
  { cfg: { signatureInitializer, reservedAngles, allowDefer }
  , cold:
      { firstDecorator: -1, emittedDecorator: -1, lastNewTarget: -1
      , instantiation: { start: -1, end: -1 }
      , meta: Nil, recovery: [], issues: Nil, syntaxErrors: Nil
      , enumOwner: { scope: -1, parent: -1 }, enumGroups: Map.empty, enums: Nil
      , retryEnums: false, queries: Set.empty, namespacePath: ""
      , members: Nil, globals: Nil, exportedVars: Map.empty, invalidImports: Nil
      , thisTypes: 0
      }
  , declarationFile, allowAwait: true, allowYield: false, inClass: false, namespaceDepth: 0
  , hasAliases: false, hasConstEnums: false
  , problem: { at: 0, site: -1, code: 0, message: "" }
  , edits: Nil, typeMembers: Map.empty, imports: Nil, exports: Nil, clauses: Nil, namespaces: Nil
  }

-- A missing decorated declaration or expression is reported at the
-- previous token's end, before any trivia separating the next token.
afterDecorator :: Int -> String -> Cursor -> Cursor
afterDecorator code message (Cursor s i d keep f h) =
  let err = { at: S.end s (i - 1), site: -1, code, message }
  in Cursor s i d keep f (h { cold = h.cold { syntaxErrors = Cons err h.cold.syntaxErrors } })

rememberDecorator :: Int -> Boolean -> Cursor -> Cursor
rememberDecorator first ambientClass (Cursor s i d keep f h) =
  let cold = h.cold
  in Cursor s i d keep f (h { cold = cold
    { firstDecorator = if cold.firstDecorator < 0 then first else min first cold.firstDecorator
    , emittedDecorator = if ambientClass then cold.emittedDecorator else if cold.emittedDecorator < 0 then first else min first cold.emittedDecorator } })

-- Only values mentioned by a type query need an entry in the type environment.
-- Qualified uses belong to the same speculative branch as their syntax.
-- Skip recording inside namespaces or after a namespace has been declared, since
-- requestedMembers always falls back to full bindings when namespaces are present.
addTypeMember :: String -> String -> Cursor -> Cursor
addTypeMember root member c@(Cursor s i d keep f h)
  | h.declarationFile && h.namespaceDepth == 0, Nil <- h.namespaces = case Map.lookup root h.typeMembers of
      Just existing | Set.member member existing -> c
      Just existing -> Cursor s i d keep f (h { typeMembers = Map.insert root (Set.insert member existing) h.typeMembers })
      Nothing -> Cursor s i d keep f (h { typeMembers = Map.insert root (Set.singleton member) h.typeMembers })
  | otherwise = c

addQuery :: String -> Cursor -> Cursor
addQuery root (Cursor s i d keep f h) =
  Cursor s i d keep f (h { cold = h.cold { queries = Set.insert root h.cold.queries } })

addThisType :: Cursor -> Cursor
addThisType (Cursor s i d keep f h) =
  Cursor s i d keep f (h { cold = h.cold { thisTypes = h.cold.thisTypes + 1 } })

-- Ordinary functions and class bodies delimit new.target. Return the
-- previous marker so only lexical arrows propagate uses outwards.
endTargetScope :: Cursor -> Cursor -> Cursor
endTargetScope start end@(Cursor s i d keep f h)
  | h.cold.lastNewTarget < index start = end
  | otherwise = Cursor s i d keep f (h { cold = h.cold { lastNewTarget = (history start).cold.lastNewTarget } })

-- Await and yield are scoped independently. Ordinary nested functions,
-- including arrow bodies, must restore both flags on exit.
functionBody :: forall a. Boolean -> Boolean -> (Cursor -> Parsed a) -> Cursor -> Parsed a
functionBody async generator parse c =
  let set a g (Cursor s i d keep f h) = Cursor s i d keep f (h { allowAwait = a, allowYield = g })
      outer = history c
  in if outer.allowAwait == async && outer.allowYield == generator then parse c
     else
       let p = parse (set async generator c)
       in done p.node (set outer.allowAwait outer.allowYield p.rest)

stream :: Cursor -> S.Stream
stream (Cursor s _ _ _ _ _) = s

history :: Cursor -> History
history (Cursor _ _ _ _ _ h) = h

index :: Cursor -> Int
index (Cursor _ i _ _ _ _) = i

depth :: Cursor -> Int
depth (Cursor _ _ d _ _ _) = d

topLevel :: Cursor -> Boolean
topLevel c = depth c == (history c).namespaceDepth

addExport :: String -> Cursor -> Cursor
addExport = addExportAs Exposed.Both

addExportAs :: Exposed.Meaning -> String -> Cursor -> Cursor
addExportAs meaning name (Cursor s i d keep f h) = Cursor s i d keep f (h { exports = Cons {name, meaning} h.exports })

-- Keep the source extent of a declaration. Function and class exports
-- become assignments immediately after the declaration inside the IIFE.
addMember :: Cursor -> String -> Cursor -> Cursor
addMember start name (Cursor s i d keep f h) =
  let first = index start
      enumAt = if name /= "" && S.isToken s (first + 1) "enum" then first + 2 else -1
      implicitFirst = enumAt >= 0 && not (S.isToken s (enumAt + 2) "}") && not (S.isToken s (enumAt + 3) "=")
      member = { first, last: i - 1, name, enumAt, implicitFirst }
  in Cursor s i d keep f (h { cold = h.cold { members = Cons member h.cold.members } })

addClause :: ExportClause -> Cursor -> Cursor
addClause clause (Cursor s i d keep f h) = Cursor s i d keep f (h { clauses = Cons clause h.clauses })

addImport :: Dependency -> Cursor -> Cursor
addImport dep (Cursor s i d keep f h) = Cursor s i d keep f (h { imports = Cons dep h.imports })

done :: forall a. a -> Cursor -> Parsed a
done node rest = { node, rest }

token :: Cursor -> String
token c = S.lexeme (stream c) (index c)

peek :: Cursor -> String
peek c = S.lexeme (stream c) (index c + 1)

at :: String -> Cursor -> Boolean
at expected (Cursor s i _ _ _ _) = S.isToken s i expected

peekAt :: String -> Cursor -> Boolean
peekAt expected (Cursor s i _ _ _ _) = S.isToken s (i + 1) expected

kind :: Cursor -> String
kind c = S.kind (stream c) (index c)

tag :: Cursor -> Int
tag (Cursor s i _ _ _ _) = S.tokenTag s i

isIdent :: Cursor -> Boolean
isIdent (Cursor s i _ _ _ _) = let t = S.tokenTag s i in t == 1 || t == 10

isNumber :: Cursor -> Boolean
isNumber (Cursor s i _ _ _ _) = S.tokenTag s i == 2

isString :: Cursor -> Boolean
isString (Cursor s i _ _ _ _) = S.tokenTag s i == 3

isPunct :: Cursor -> Boolean
isPunct (Cursor s i _ _ _ _) = S.tokenTag s i == 6

isInvalid :: Cursor -> Boolean
isInvalid (Cursor s i _ _ _ _) = S.tokenTag s i == 11

next :: Cursor -> Cursor
next (Cursor s i d keep f h) = Cursor s (i + 1) d keep f h

-- A tag suppresses invalid-escape diagnostics in its own raw segments.
-- Preserve absolute offsets separately from token-based grammar errors.
nextChunk :: Cursor -> Cursor
nextChunk c@(Cursor s i d keep f h) = case S.templateErrors s i of
  Nil -> next c
  errors -> Cursor s (i + 1) d keep f (h { cold = h.cold { syntaxErrors = errors <> h.cold.syntaxErrors } })

failed :: Cursor -> Boolean
failed (Cursor _ _ _ _ f _) = f

eof :: Cursor -> Boolean
eof c = index c >= S.count (stream c)

lineBreak :: Cursor -> Boolean
lineBreak c = S.hasLineBreak (stream c) (index c)

problem :: Int -> String -> Cursor -> Cursor
problem code message c@(Cursor s i d keep f h)
  | f = c
  | otherwise = Cursor s i d keep (code /= 0) (h { problem = { at: i, site: -1, code, message } })

-- A failed production can still detect missing delimiters before the
-- next synchronization point. These are syntax errors even under noCheck.
recoverAt :: Int -> Int -> String -> Cursor -> Cursor
recoverAt at code message c@(Cursor s i d keep f h)
  | not f = c
  | otherwise = Cursor s i d keep f (h { cold = h.cold { recovery = Array.snoc h.cold.recovery { at, site: -1, code, message } } })

-- Non-fatal grammar checks keep parsing so independent errors are retained.
-- Speculative parses share their input history and can discard their own issues.
issue :: Int -> String -> Cursor -> Cursor
issue code message c = issueAt (index c) code message c

-- A negative token reference denotes the preceding token's end, even
-- when comments or line breaks separate it from the next token.
issueAfter :: Int -> Int -> String -> Cursor -> Cursor
issueAfter at = issueAt (-1 - at)

issueAt :: Int -> Int -> String -> Cursor -> Cursor
issueAt at code message c@(Cursor s i d keep f h)
  | f = c
  | otherwise = Cursor s i d keep f (h { cold = h.cold { issues = Cons { at, site: -1, code, message } h.cold.issues } })

unsupported :: String -> Cursor -> Cursor
unsupported feature c = problem 90001 ("Typurs does not support " <> feature <> " yet.") c

enter :: Cursor -> Cursor
enter c@(Cursor s i d keep f h)
  | d >= 128 = problem 90002 "Nesting limit exceeded." c
  | otherwise = Cursor s i (d + 1) keep f h

leave :: forall a. Parsed a -> Parsed a
leave p = case p.rest of
  Cursor s i d keep f h -> done p.node (Cursor s i (d - 1) keep f h)

-- Recoverable syntax diagnostics use source offsets, like scanner
-- errors. They remain visible under noCheck and bypass @ts-ignore.
syntaxError :: Int -> String -> Cursor -> Cursor
syntaxError code message c = syntaxErrorAt (index c) code message c

syntaxErrorAt :: Int -> Int -> String -> Cursor -> Cursor
syntaxErrorAt pos code message (Cursor s i d keep f h) =
  let error = { at: S.start s pos, site: -1, code, message }
  in Cursor s i d keep f (h { cold = h.cold { syntaxErrors = Cons error h.cold.syntaxErrors } })

syntaxErrorAfter :: Int -> Int -> String -> Cursor -> Cursor
syntaxErrorAfter pos code message (Cursor s i d keep f h) =
  let error = { at: S.end s pos, site: -1, code, message }
  in Cursor s i d keep f (h { cold = h.cold { syntaxErrors = Cons error h.cold.syntaxErrors } })

-- A spelling such as typ\u0065 is legal as an IdentifierName. Only
-- diagnose it when the grammar actually consumes the word as a keyword.
keywordAt :: Cursor -> Cursor
keywordAt c@(Cursor s i _ _ _ _)
  | S.hasEscaped s && S.escapedIdentifier s i = syntaxError 1260 "Keywords cannot contain escape characters." c
  | otherwise = c

nextKeyword :: Cursor -> Cursor
nextKeyword c = next (keywordAt c)

eat :: String -> Cursor -> Cursor
eat s c = if at s c then nextKeyword c else c

expect :: String -> Cursor -> Cursor
expect s c =
  if at s c then nextKeyword c
  else problem 1005 ("'" <> s <> "' expected.") c

name :: Cursor -> Cursor
name c = if isIdent c then next c else problem 1003 "Identifier expected." c

semi :: Cursor -> Cursor
semi c
  | at ";" c = next c
  | eof c || at "}" c || lineBreak c = c
  | otherwise = problem 1005 "';' expected." c

-- Replace the whole range in one edit, subsuming edits made inside it.
erase :: Cursor -> Cursor -> Cursor
erase before after = replaceSpan before after ""

-- Unlike an inline type annotation, a fully erased declaration takes
-- its own comments with it. Record the same range for source maps.
eraseDeclaration :: Cursor -> Cursor -> Cursor
eraseDeclaration before (Cursor s i d true false h)
  | index before < i =
      let range = S.declarationRange s (index before) (i - 1)
          lo = S.start s (index before)
          hi = S.end s (i - 1)
          -- Declaration emit indexes the exact token span. Keep leading
          -- and trailing trivia separate, in descending source order.
          trim a b edits = if a < b then Cons { lo: a, hi: b, text: "" } edits else edits
          previous = trim range.lo lo (history before).edits
          declaration = Cons { lo, hi, text: "" } previous
      in Cursor s i d true false (h { edits = trim hi range.hi declaration })
eraseDeclaration _ after = after

replaceSpan :: Cursor -> Cursor -> String -> Cursor
replaceSpan before after@(Cursor s i d keep f h) text
  | not keep || index before >= i || f = after
  | otherwise =
      let lo = S.start s (index before)
          hi = S.end s (i - 1)
      in Cursor s i d keep f (h { edits = Cons { lo, hi, text } (history before).edits })

-- The caller consumes the opening delimiter. Empty and trailing-comma
-- lists are permitted here. Productions with stricter rules check them.
separated :: forall a. String -> (Cursor -> Parsed a) -> Cursor -> Parsed (Array a)
separated = separatedWithRecovery true

-- Skip already diagnosed tokens when looking for a list element or a
-- delimiter. Type arguments end at the first unexpected token instead.
separatedWithRecovery :: forall a. Boolean -> String -> (Cursor -> Parsed a) -> Cursor -> Parsed (Array a)
separatedWithRecovery recover close parseItem = first
  where
  skipInvalid c
    | recover && tag c == 11 = skipInvalid (next c)
    | otherwise = c
  first c0 =
    let c = skipInvalid c0
    in if failed c then done [] c
       else if at close c then done [] (next c)
       else if eof c then done [] (expect close c)
       else
         let p1 = parseItem c
         in if at "," p1.rest then second p1.node (next p1.rest)
            else if recover && tag p1.rest == 11 && not (failed p1.rest) then second p1.node (next p1.rest)
            else done [ p1.node ] (expect close p1.rest)
  second a1 c0 =
    let c = skipInvalid c0
    in if failed c then done [ a1 ] c
       else if at close c then done [ a1 ] (next c)
       else if eof c then done [ a1 ] (expect close c)
       else
         let p2 = parseItem c
         in if at "," p2.rest then loop [ a1, p2.node ] (next p2.rest)
            else if recover && tag p2.rest == 11 && not (failed p2.rest) then loop [ a1, p2.node ] (next p2.rest)
            else done [ a1, p2.node ] (expect close p2.rest)
  loop acc c0 =
    let c = skipInvalid c0
    in if failed c then done acc c
       else if at close c then done acc (next c)
       else if eof c then done acc (expect close c)
       else
         let p = parseItem c
             more = Array.snoc acc p.node
         in if at "," p.rest then loop more (next p.rest)
            else if recover && tag p.rest == 11 && not (failed p.rest) then loop more (next p.rest)
            else done more (expect close p.rest)
