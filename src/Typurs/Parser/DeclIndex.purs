module Typurs.Parser.DeclIndex
  ( DeclSpan
  , DeclIndex
  , AmbientIndex
  , IndexResult(..)
  , indexStream
  , indexAmbientStream
  , materialize
  , keptSpansFor
  ) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Data.String (Pattern(..), contains)
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote)
import Typurs.Parser (initialDeclCursor, parse, parseRangeInto)
import Typurs.Parser.Cursor (Cursor(..), Dependency, Parsed, failed, history, index)
import Typurs.Parser.DeclValidate (validateAmbientModule, validateDecl)
import Typurs.Scanner as S
import Typurs.Syntax (Stmt)

type DeclSpan =
  { name :: String
  , lo :: Int
  , hi :: Int
  , exported :: Boolean
  , isNamespace :: Boolean
  , isClass :: Boolean
  , isDefault :: Boolean
  }

type AmbientIndex =
  { stream :: S.Stream
  , reservedAngles :: Boolean
  , allowDefer :: Boolean
  , ambientNames :: Array String
  , importedSpecs :: Array String
  }

type DeclIndex =
  { stream :: S.Stream
  , reservedAngles :: Boolean
  , allowDefer :: Boolean
  , headerCursor :: Cursor
  , headerStmts :: Array Stmt
  , decls :: Array DeclSpan
  , inlineDeps :: Array Dependency
  , hasDefaultDecl :: Boolean
  }

isTopStmtWord :: String -> Boolean
isTopStmtWord = case _ of
  "import" -> true
  "export" -> true
  "declare" -> true
  "interface" -> true
  "type" -> true
  "class" -> true
  "abstract" -> true
  "function" -> true
  "async" -> true
  "const" -> true
  "let" -> true
  "var" -> true
  "namespace" -> true
  "module" -> true
  "enum" -> true
  _ -> false

isContinuationPrev :: S.Stream -> Int -> Boolean
isContinuationPrev s prev
  | prev < 0 = true
  | otherwise =
      let t = S.tokenTag s prev
      in if t == 6 then
           let ch = S.unitAt s (S.start s prev)
           in ch == '=' || ch == '|' || ch == '&' || ch == ',' || ch == ':' || ch == '?'
             || ch == '.' || ch == '<' || ch == '(' || ch == '[' || ch == '{'
             || ch == '+' || ch == '-' || ch == '*' || ch == '/' || ch == '^'
             || ch == '!' || ch == '~'
         else if t == 1 then
           case S.tokenText s prev of
             "extends" -> true
             "infer" -> true
             "keyof" -> true
             "typeof" -> true
             "readonly" -> true
             "unique" -> true
             "in" -> true
             "out" -> true
             "is" -> true
             "asserts" -> true
             "from" -> true
             "as" -> true
             "with" -> true
             "default" -> true
             "new" -> true
             "return" -> true
             "import" -> true
             "export" -> true
             "declare" -> true
             "abstract" -> true
             "async" -> true
             _ -> false
         else false

-- Collect inline `import("spec")` type dependencies within a validated
-- declaration span `[lo, hi)`. Called only when the file contains `"import("`.
collectInlineDeps :: S.Stream -> Int -> Int -> List Dependency -> List Dependency
collectInlineDeps s lo hi acc0 = go lo acc0
  where
  go k acc
    | k + 3 >= hi = acc
    | S.tokenTag s k == 1 && S.isToken s k "import"
        && S.tokenTag s (k + 1) == 6 && S.unitAt s (S.start s (k + 1)) == '('
        && S.tokenTag s (k + 2) == 3
        && S.tokenTag s (k + 3) == 6 && S.unitAt s (S.start s (k + 3)) == ')' =
        let rawPath = S.tokenText s (k + 2)
            root = "import(" <> rawPath <> ")"
            dotted = k + 5 < hi && S.tokenTag s (k + 4) == 6 && S.unitAt s (S.start s (k + 4)) == '.'
              && (S.tokenTag s (k + 5) == 1 || S.tokenTag s (k + 5) == 10)
            keyIdx = if dotted then k + 5 else k + 4
            source = if dotted then S.tokenText s (k + 5) else "*"
            local = if dotted then root <> "." <> source else root
            spec = { at: keyIdx, source, local, typeOnly: true, defaultImport: false }
            dep = { at: k + 2, path: unquote rawPath, names: [spec], first: k, last: k + 3, bare: false, forward: true }
        in go (if dotted then k + 6 else k + 4) (Cons dep acc)
    | otherwise = go (k + 1) acc

-- Scan a semicolon/ASI-terminated top-level `import` or `export { ... }` / `export *`
-- header statement. These headers are immediately parsed by `parseHeader`, which
-- performs full syntax validation on them.
scanHeaderStmt :: S.Stream -> Int -> Int -> Boolean -> Maybe Int
scanHeaderStmt s n start rejectDepth0EqBeforeFrom = go start 0 0 0 0 false
  where
  go i braces parens brackets tpl seenFrom
    | i >= n =
        if braces /= 0 || parens /= 0 || brackets /= 0 || tpl /= 0 then Nothing
        else Just n
    | otherwise =
        let atZero = braces == 0 && parens == 0 && brackets == 0 && tpl == 0
            t = S.tokenTag s i
        in if t == 11 then Nothing
           else if atZero && i > start && t == 1 && S.hasLineBreak s i
             && isTopStmtWord (S.tokenText s i) && not (isContinuationPrev s (i - 1)) then
             Just i
           else if t == 6 then
             let lo = S.start s i
                 ch = S.unitAt s lo
             in case ch of
               ';' | atZero -> Just (i + 1)
               '=' | atZero && rejectDepth0EqBeforeFrom && not seenFrom && S.end s i - lo == 1 -> Nothing
               '{' -> go (i + 1) (braces + 1) parens brackets tpl seenFrom
               '}' -> if braces <= 0 then Nothing else go (i + 1) (braces - 1) parens brackets tpl seenFrom
               '(' -> go (i + 1) braces (parens + 1) brackets tpl seenFrom
               ')' -> if parens <= 0 then Nothing else go (i + 1) braces (parens - 1) brackets tpl seenFrom
               '[' -> go (i + 1) braces parens (brackets + 1) tpl seenFrom
               ']' -> if brackets <= 0 then Nothing else go (i + 1) braces parens (brackets - 1) tpl seenFrom
               '@' -> Nothing
               _ -> go (i + 1) braces parens brackets tpl seenFrom
           else if t == 1 then
             go (i + 1) braces parens brackets tpl (seenFrom || (atZero && S.isToken s i "from"))
           else if t == 7 then go (i + 1) braces parens brackets (tpl + 1) seenFrom
           else if t == 9 then
             if tpl <= 0 then Nothing else go (i + 1) braces parens brackets (tpl - 1) seenFrom
           else go (i + 1) braces parens brackets tpl seenFrom

-- Fast zero-AST indexer for pure ambient module declaration files
-- (e.g. `@types/node/*.d.ts` consisting solely of `declare module "spec" { ... }`
-- blocks without `global {`, wildcards, or relative imports).
indexAmbientStream :: Boolean -> Boolean -> S.Stream -> Maybe AmbientIndex
indexAmbientStream reservedAngles allowDefer s
  | S.issueCode s /= 0 || S.hasEscaped s = Nothing
  | otherwise =
      if n < 5 then Nothing
      else loop 0 Nil Set.empty
  where
  n = S.count s
  isRelative spec =
    spec == "." || spec == ".." || CU.take 2 spec == "./" || CU.take 3 spec == "../" || CU.take 1 spec == "/"
  -- Scan validated `[lo, hi)` for all `from "spec"`, `import "spec"`, `require("spec")`, and `import("spec")`.
  -- Returns `Nothing` if any relative specifier is encountered (falls back to full parser).
  collectSpecs lo hi seen0 = go lo seen0
    where
    addSpec raw acc =
      let spec = unquote raw
      in if isRelative spec then Nothing else Just (Set.insert spec acc)
    go k acc
      | k >= hi = Just acc
      | S.tokenTag s k == 1 =
          if S.isToken s k "from" && k + 1 < hi && S.tokenTag s (k + 1) == 3 then
            case addSpec (S.tokenText s (k + 1)) acc of
              Nothing -> Nothing
              Just acc' -> go (k + 2) acc'
          else if S.isToken s k "import" then
            if k + 1 < hi && S.tokenTag s (k + 1) == 3 then
              case addSpec (S.tokenText s (k + 1)) acc of
                Nothing -> Nothing
                Just acc' -> go (k + 2) acc'
            else if k + 3 < hi && S.isToken s (k + 1) "(" && S.tokenTag s (k + 2) == 3 && S.isToken s (k + 3) ")" then
              case addSpec (S.tokenText s (k + 2)) acc of
                Nothing -> Nothing
                Just acc' -> go (k + 4) acc'
            else go (k + 1) acc
          else if S.isToken s k "require" && k + 3 < hi && S.isToken s (k + 1) "(" && S.tokenTag s (k + 2) == 3 && S.isToken s (k + 3) ")" then
            case addSpec (S.tokenText s (k + 2)) acc of
              Nothing -> Nothing
              Just acc' -> go (k + 4) acc'
          else go (k + 1) acc
      | otherwise = go (k + 1) acc
  loop i names specs
    | i >= n =
        if List.null names then Nothing
        else Just
          { stream: s
          , reservedAngles
          , allowDefer
          , ambientNames: A.fromFoldable (List.reverse names)
          , importedSpecs: Set.toUnfoldable specs :: Array String
          }
    | S.isToken s i ";" = loop (i + 1) names specs
    | i + 3 < n && S.tokenTag s i == 1 && S.isToken s i "declare"
        && S.tokenTag s (i + 1) == 1 && S.isToken s (i + 1) "module"
        && S.tokenTag s (i + 2) == 3 && S.isToken s (i + 3) "{" =
        let modSpec = unquote (S.tokenText s (i + 2))
        in if modSpec == "" || contains (Pattern "*") modSpec || isRelative modSpec then Nothing
           else
             let hi = validateAmbientModule s n i
             in if hi <= i then Nothing
                else case collectSpecs (i + 4) (hi - 1) specs of
                  Nothing -> Nothing
                  Just specs' -> loop hi (Cons modSpec names) specs'
    | otherwise = Nothing

data IndexResult
  = IndexedDecl DeclIndex
  | IndexedFull (Parsed (Array Stmt))
  | IndexFallback

-- Fast single-pass top-level declaration indexer + zero-allocation syntax
-- validator for clean external `.d.ts` modules.
-- Parses contiguous import/export header blocks in a single pass and validates
-- every top-level declaration span without allocating ASTs, so unused files and
-- unused declarations never allocate ASTs under `--skipLibCheck` while still
-- preserving exact TS7 hard syntax diagnostics via transparent fallback.
-- Pure re-export barrel files (no local declarations) return their already-parsed
-- AST directly via `IndexedFull`, avoiding a redundant second parse.
indexStream :: Boolean -> Boolean -> S.Stream -> IndexResult
indexStream reservedAngles allowDefer s
  | S.issueCode s /= 0 || S.hasEscaped s = IndexFallback
  | otherwise =
      let n = S.count s
      in if n == 0 then IndexFallback
         else
           let initCur = initialDeclCursor reservedAngles allowDefer s
               hasInlineImport = S.containsAny s ["import("]
               parseHeader lo hi cur stmts =
                 let res = parseRangeInto lo hi cur
                     h = history res.rest
                 in if failed res.rest || index res.rest /= hi || not (List.null h.cold.syntaxErrors) || not (List.null h.cold.issues) then
                      Nothing
                    else Just { cur: res.rest, stmts: if A.null res.node then stmts else List.Cons res.node stmts }
               flushHeader hdrLo hdrHi cur stmts =
                 if hdrLo < 0 then Just { cur, stmts }
                 else parseHeader hdrLo hdrHi cur stmts
               finish hasMod hasDef hdrLo hdrHi cur0 stmts0 decls inlineDeps =
                 if not hasMod then IndexFallback
                 else case flushHeader hdrLo hdrHi cur0 stmts0 of
                   Nothing -> IndexFallback
                   Just { cur, stmts } ->
                     if List.null decls then
                       let rest = case cur of
                             Cursor s' _ d emit f h -> Cursor s' n d emit f h
                       in IndexedFull { node: A.concat (A.fromFoldable (List.reverse stmts)), rest }
                     else
                       let declArr = A.fromFoldable (List.reverse decls)
                           -- Standalone unmerged namespaces in small/medium files
                           -- (e.g. `declare namespace Errors`) benefit from member-level
                           -- `cleanNsDecls` pruning in `Demand`; keep huge or UMD
                           -- namespace declarations lazy so unused files skip full parsing.
                           hasUmd = not (List.null (history cur).cold.globals)
                           nonNsNames = foldl (\acc d -> if d.isNamespace then acc else Set.insert d.name acc) Set.empty declArr
                           hasStandaloneNs = not hasUmd && n < 8000 && A.any (\d -> d.isNamespace && not (Set.member d.name nonNsNames)) declArr
                       in if hasStandaloneNs then IndexFallback
                          else IndexedDecl
                            { stream: s
                            , reservedAngles
                            , allowDefer
                            , headerCursor: cur
                            , headerStmts: A.concat (A.fromFoldable (List.reverse stmts))
                            , decls: declArr
                            , inlineDeps: A.fromFoldable (List.reverse inlineDeps)
                            , hasDefaultDecl: hasDef
                            }
               scanOneDecl lo k exported isDefault =
                 if k >= n || S.tokenTag s k /= 1 then Nothing
                 else
                   let k1 = if S.isToken s k "declare" then k + 1 else k
                   in if k1 >= n || S.tokenTag s k1 /= 1 then Nothing
                      else
                        let w1 = S.tokenText s k1
                            Tuple k2 w2 =
                              if w1 == "abstract" && k1 + 1 < n && S.tokenTag s (k1 + 1) == 1 && S.isToken s (k1 + 1) "class" then
                                Tuple (k1 + 1) "class"
                              else if w1 == "async" && k1 + 1 < n && S.tokenTag s (k1 + 1) == 1 && S.isToken s (k1 + 1) "function" then
                                Tuple (k1 + 1) "function"
                              else Tuple k1 w1
                            isNs = w2 == "namespace" || w2 == "module"
                            isCls = w2 == "class"
                        in if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                           else
                             let nm = S.tokenText s (k2 + 1)
                             in if nm == "extends" || nm == "implements" then Nothing
                                else
                                  let hi = validateDecl s n k false
                                  in if hi <= lo then Nothing
                                     else Just { hi, sp: { name: nm, lo, hi, exported, isNamespace: isNs, isClass: isCls, isDefault } }
               addHeader i hi hasDef hdrLo cur stmts decls inlineDeps =
                 let lo' = if hdrLo < 0 then i else hdrLo
                 in loop hi true hasDef lo' hi cur stmts decls inlineDeps
               addDecl i lo k exported isDefault hasMod hasDef hdrLo hdrHi cur stmts decls inlineDeps =
                 case flushHeader hdrLo hdrHi cur stmts of
                   Nothing -> IndexFallback
                   Just h' -> case scanOneDecl lo k exported isDefault of
                     Nothing -> IndexFallback
                     Just d ->
                       let deps' = if hasInlineImport then collectInlineDeps s i d.hi inlineDeps else inlineDeps
                       in loop d.hi (hasMod || exported) (hasDef || isDefault) (-1) (-1) h'.cur h'.stmts (Cons d.sp decls) deps'
               loop i hasMod hasDef hdrLo hdrHi cur stmts decls inlineDeps
                 | i >= n = finish hasMod hasDef hdrLo hdrHi cur stmts decls inlineDeps
                 | otherwise =
                     let t = S.tokenTag s i
                     in if t == 6 && S.unitAt s (S.start s i) == ';' then
                          let hi' = if hdrLo < 0 then hdrHi else i + 1
                          in loop (i + 1) hasMod hasDef hdrLo hi' cur stmts decls inlineDeps
                        else if t /= 1 then IndexFallback
                        else case S.tokenText s i of
                          "import" ->
                            if i + 1 < n && S.tokenTag s (i + 1) == 6 && S.unitAt s (S.start s (i + 1)) == '(' then IndexFallback
                            else if i + 6 < n && (S.tokenTag s (i + 1) == 1 || S.tokenTag s (i + 1) == 10)
                              && S.tokenTag s (i + 2) == 6 && S.isToken s (i + 2) "="
                              && S.tokenTag s (i + 3) == 1 && S.isToken s (i + 3) "require"
                              && S.tokenTag s (i + 4) == 6 && S.unitAt s (S.start s (i + 4)) == '('
                              && S.tokenTag s (i + 5) == 3
                              && S.tokenTag s (i + 6) == 6 && S.unitAt s (S.start s (i + 6)) == ')' then
                              let hi = if i + 7 < n && S.tokenTag s (i + 7) == 6 && S.unitAt s (S.start s (i + 7)) == ';' then i + 8 else i + 7
                              in addHeader i hi hasDef hdrLo cur stmts decls inlineDeps
                            else case scanHeaderStmt s n (i + 1) true of
                              Nothing -> IndexFallback
                              Just hi -> addHeader i hi hasDef hdrLo cur stmts decls inlineDeps
                          "export" ->
                            if i + 1 >= n then IndexFallback
                            else
                              let t1 = S.tokenTag s (i + 1)
                              in if t1 == 6 then
                                   let ch = S.unitAt s (S.start s (i + 1))
                                   in if ch == '{' || ch == '*' then
                                        case scanHeaderStmt s n (i + 1) false of
                                          Nothing -> IndexFallback
                                          Just hi -> addHeader i hi hasDef hdrLo cur stmts decls inlineDeps
                                      else IndexFallback
                                 else if t1 /= 1 then IndexFallback
                                 else case S.tokenText s (i + 1) of
                                   "as" ->
                                     if i + 3 < n && S.tokenTag s (i + 2) == 1 && S.isToken s (i + 2) "namespace"
                                       && S.tokenTag s (i + 3) == 1 then
                                       let hi = if i + 4 < n && S.tokenTag s (i + 4) == 6 && S.unitAt s (S.start s (i + 4)) == ';' then i + 5 else i + 4
                                       in addHeader i hi hasDef hdrLo cur stmts decls inlineDeps
                                     else IndexFallback
                                   "type" | i + 2 < n && S.tokenTag s (i + 2) == 6
                                     && (let ch2 = S.unitAt s (S.start s (i + 2)) in ch2 == '{' || ch2 == '*') ->
                                       case scanHeaderStmt s n (i + 2) false of
                                         Nothing -> IndexFallback
                                         Just hi -> addHeader i hi hasDef hdrLo cur stmts decls inlineDeps
                                   "default" ->
                                     if i + 2 >= n || S.tokenTag s (i + 2) /= 1 then IndexFallback
                                     else
                                       let w2 = S.tokenText s (i + 2)
                                       in if w2 == "class" || w2 == "abstract" || w2 == "function" || w2 == "async" || w2 == "interface" then
                                            addDecl i i (i + 2) true true true true hdrLo hdrHi cur stmts decls inlineDeps
                                          else if i + 3 >= n || (S.tokenTag s (i + 3) == 6 && S.unitAt s (S.start s (i + 3)) == ';')
                                            || (S.hasLineBreak s (i + 3) && S.tokenTag s (i + 3) == 1 && isTopStmtWord (S.tokenText s (i + 3))) then
                                            let hi = if i + 3 < n && S.tokenTag s (i + 3) == 6 && S.unitAt s (S.start s (i + 3)) == ';' then i + 4 else i + 3
                                            in addHeader i hi hasDef hdrLo cur stmts decls inlineDeps
                                          else IndexFallback
                                   _ -> addDecl i i (i + 1) true false true hasDef hdrLo hdrHi cur stmts decls inlineDeps
                          _ -> addDecl i i i false false hasMod hasDef hdrLo hdrHi cur stmts decls inlineDeps
           in loop 0 false false (-1) (-1) initCur Nil Nil Nil

keptSpansFor
  :: forall r
   . { neededLocals :: Set.Set String
     , neededNamespaces :: Set.Set String
     , neededNsMembers :: Map.Map String (Set.Set String)
     , wantedExports :: Set.Set String
     | r
     }
  -> Array DeclSpan
  -> Array DeclSpan
keptSpansFor keep = A.filter (\d ->
  Set.member d.name keep.neededLocals
    || (d.isNamespace && (Set.member d.name keep.neededNamespaces || Map.member d.name keep.neededNsMembers))
    || (d.isDefault && Set.member "default" keep.wantedExports))

-- Materialize a lazily indexed `.d.ts` file, parsing only the declaration
-- spans retained by `Demand`. Falls back cleanly to a full parse if no
-- pruned plan is available or if any span does not parse cleanly to its boundary.
materialize
  :: forall r
   . DeclIndex
  -> Maybe
       { neededLocals :: Set.Set String
       , neededNamespaces :: Set.Set String
       , neededNsMembers :: Map.Map String (Set.Set String)
       , wantedExports :: Set.Set String
       | r
       }
  -> Parsed (Array Stmt)
materialize idx mbKeep = case mbKeep of
  Nothing -> fullParse unit
  Just keep ->
    let spans = keptSpansFor keep idx.decls
        step acc sp = case acc of
          Nothing -> Nothing
          Just st ->
            let res = parseRangeInto sp.lo sp.hi st.cur
                h = history res.rest
            in if failed res.rest || index res.rest /= sp.hi || not (List.null h.cold.syntaxErrors) then Nothing
               else Just { cur: res.rest, chunks: if A.null res.node then st.chunks else Cons res.node st.chunks }
    in case foldl step (Just { cur: idx.headerCursor, chunks: if A.null idx.headerStmts then Nil else Cons idx.headerStmts Nil }) spans of
         Nothing -> fullParse unit
         Just built ->
           let rest = case built.cur of
                 Cursor s _ d emit f h ->
                   let sortedImports = List.sortBy (\a b -> compare b.at a.at) h.imports
                   in Cursor s (S.count s) d emit f (h { imports = sortedImports })
           in { node: A.concat (A.fromFoldable (List.reverse built.chunks)), rest }
  where
  fullParse _ = parse false true idx.reservedAngles idx.allowDefer idx.stream
