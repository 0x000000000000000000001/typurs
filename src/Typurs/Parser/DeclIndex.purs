module Typurs.Parser.DeclIndex
  ( DeclSpan
  , DeclIndex
  , indexStream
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
import Typurs.Literal (unquote)
import Typurs.Parser (initialDeclCursor, parse, parseRangeInto)
import Typurs.Parser.Cursor (Cursor(..), Dependency, Parsed, failed, history, index)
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

-- Try to extract an inline `import("spec")` dependency starting at token `k`.
-- Returns `Just { dep, nextIdx }` if a plain inline import type is present,
-- `Nothing` if `k` is not an inline import, or bails via `abort` if attributes
-- or unexpected shapes follow.
checkInlineImport :: S.Stream -> Int -> Int -> Maybe { ok :: Boolean, dep :: Maybe Dependency, nextIdx :: Int }
checkInlineImport s n k
  | k + 3 < n && S.tokenTag s (k + 1) == 6 && S.unitAt s (S.start s (k + 1)) == '('
      && S.tokenTag s (k + 2) == 3 =
      if S.tokenTag s (k + 3) == 6 && S.unitAt s (S.start s (k + 3)) == ')' then
        let rawPath = S.tokenText s (k + 2)
            root = "import(" <> rawPath <> ")"
            dotted = k + 5 < n && S.tokenTag s (k + 4) == 6 && S.unitAt s (S.start s (k + 4)) == '.'
              && (S.tokenTag s (k + 5) == 1 || S.tokenTag s (k + 5) == 10)
            keyIdx = if dotted then k + 5 else k + 4
            source = if dotted then S.tokenText s (k + 5) else "*"
            local = if dotted then root <> "." <> source else root
            spec = { at: keyIdx, source, local, typeOnly: true, defaultImport: false }
            dep = { at: k + 2, path: unquote rawPath, names: [spec], first: k, last: k + 3, bare: false, forward: true }
        in Just { ok: true, dep: Just dep, nextIdx: if dotted then k + 6 else k + 4 }
      else
        -- Inline import with import attributes (`import("x", { with: ... })`): bail to full parser.
        Just { ok: false, dep: Nothing, nextIdx: k + 1 }
  | otherwise = Nothing

-- Scan a brace-delimited top-level declaration (`interface`, `class`, `enum`, `namespace`, `module`).
-- Tracks angle brackets before the opening `{` so `class C<T extends { a: number }> { ... }`
-- does not mistake the constraint's `{` for the class body.
scanBraceDecl :: S.Stream -> Int -> Int -> Boolean -> Maybe { hi :: Int, inlineDeps :: List Dependency }
scanBraceDecl s n start isNs = findBody start 0 0 0 0 Nil
  where
  findBody i parens brackets angles tpl deps
    | i >= n = Nothing
    | otherwise =
        let t = S.tokenTag s i
        in if t == 11 then Nothing
           else if t == 6 then
             let lo = S.start s i
                 ch = S.unitAt s lo
             in case ch of
               '{' | parens == 0 && brackets == 0 && angles == 0 && tpl == 0 ->
                     scanBody (i + 1) 1 0 0 0 deps
               '{' -> scanHeaderBrace (i + 1) 1 parens brackets angles tpl deps
               '(' -> findBody (i + 1) (parens + 1) brackets angles tpl deps
               ')' -> if parens <= 0 then Nothing else findBody (i + 1) (parens - 1) brackets angles tpl deps
               '[' -> findBody (i + 1) parens (brackets + 1) angles tpl deps
               ']' -> if brackets <= 0 then Nothing else findBody (i + 1) parens (brackets - 1) angles tpl deps
               '<' | S.end s i - lo == 1 -> findBody (i + 1) parens brackets (angles + 1) tpl deps
               '>' | angles > 0 -> findBody (i + 1) parens brackets (angles - 1) tpl deps
               ';' | parens == 0 && brackets == 0 && angles == 0 && tpl == 0 -> Nothing
               '@' -> Nothing
               _ -> findBody (i + 1) parens brackets angles tpl deps
           else if t == 1 then
             if S.tokenText s i == "import" then
               case checkInlineImport s n i of
                 Just { ok: false } -> Nothing
                 Just { dep: Just d, nextIdx } -> findBody nextIdx parens brackets angles tpl (Cons d deps)
                 _ -> findBody (i + 1) parens brackets angles tpl deps
             else findBody (i + 1) parens brackets angles tpl deps
           else if t == 7 then findBody (i + 1) parens brackets angles (tpl + 1) deps
           else if t == 9 then
             if tpl <= 0 then Nothing else findBody (i + 1) parens brackets angles (tpl - 1) deps
           else findBody (i + 1) parens brackets angles tpl deps

  scanHeaderBrace i b parens brackets angles tpl deps
    | i >= n = Nothing
    | b == 0 = findBody i parens brackets angles tpl deps
    | otherwise =
        let t = S.tokenTag s i
        in if t == 11 then Nothing
           else if t == 6 then
             case S.unitAt s (S.start s i) of
               '{' -> scanHeaderBrace (i + 1) (b + 1) parens brackets angles tpl deps
               '}' -> scanHeaderBrace (i + 1) (b - 1) parens brackets angles tpl deps
               '@' -> Nothing
               _ -> scanHeaderBrace (i + 1) b parens brackets angles tpl deps
           else if t == 1 && S.tokenText s i == "import" then
             case checkInlineImport s n i of
               Just { ok: false } -> Nothing
               Just { dep: Just d, nextIdx } -> scanHeaderBrace nextIdx b parens brackets angles tpl (Cons d deps)
               _ -> scanHeaderBrace (i + 1) b parens brackets angles tpl deps
           else scanHeaderBrace (i + 1) b parens brackets angles tpl deps

  scanBody i braces parens brackets tpl deps
    | braces == 0 =
        if parens /= 0 || brackets /= 0 || tpl /= 0 then Nothing
        else
          let hi = if i < n && S.tokenTag s i == 6 && S.unitAt s (S.start s i) == ';' then i + 1 else i
          in Just { hi, inlineDeps: deps }
    | i >= n = Nothing
    | otherwise =
        let t = S.tokenTag s i
        in if t == 11 then Nothing
           else if t == 6 then
             case S.unitAt s (S.start s i) of
               '{' -> scanBody (i + 1) (braces + 1) parens brackets tpl deps
               '}' -> scanBody (i + 1) (braces - 1) parens brackets tpl deps
               '(' -> scanBody (i + 1) braces (parens + 1) brackets tpl deps
               ')' -> if parens <= 0 then Nothing else scanBody (i + 1) braces (parens - 1) brackets tpl deps
               '[' -> scanBody (i + 1) braces parens (brackets + 1) tpl deps
               ']' -> if brackets <= 0 then Nothing else scanBody (i + 1) braces parens (brackets - 1) tpl deps
               '@' -> Nothing
               _ -> scanBody (i + 1) braces parens brackets tpl deps
           else if t == 1 then
             let w = S.tokenText s i
             in if w == "import" then
                  case checkInlineImport s n i of
                    Just { ok: false } -> Nothing
                    Just { dep: Just d, nextIdx } -> scanBody nextIdx braces parens brackets tpl (Cons d deps)
                    _ -> if isNs then Nothing else scanBody (i + 1) braces parens brackets tpl deps
                else if isNs && (
                  (w == "global" && i + 1 < n && S.tokenTag s (i + 1) == 6 && S.unitAt s (S.start s (i + 1)) == '{')
                    || (w == "module" && i + 1 < n && S.tokenTag s (i + 1) == 3)
                    || (w == "const" && i + 1 < n && S.tokenTag s (i + 1) == 1 && S.tokenText s (i + 1) == "enum")
                    || (w == "export" && i + 1 < n && S.tokenTag s (i + 1) == 6 && S.unitAt s (S.start s (i + 1)) == '=')
                ) then Nothing
                else scanBody (i + 1) braces parens brackets tpl deps
           else if t == 7 then scanBody (i + 1) braces parens brackets (tpl + 1) deps
           else if t == 9 then
             if tpl <= 0 then Nothing else scanBody (i + 1) braces parens brackets (tpl - 1) deps
           else scanBody (i + 1) braces parens brackets tpl deps

-- Scan a semicolon/ASI-terminated top-level statement or declaration
-- (`type`, `function`, `const`, `let`, `var`, `import`, `export { ... }`).
scanSemiStmt :: S.Stream -> Int -> Int -> Boolean -> Boolean -> Maybe { hi :: Int, inlineDeps :: List Dependency }
scanSemiStmt s n start rejectDepth0Comma rejectDepth0EqBeforeFrom = go start 0 0 0 0 false Nil
  where
  go i braces parens brackets tpl seenFrom deps
    | i >= n =
        if braces /= 0 || parens /= 0 || brackets /= 0 || tpl /= 0 then Nothing
        else Just { hi: n, inlineDeps: deps }
    | otherwise =
        let atZero = braces == 0 && parens == 0 && brackets == 0 && tpl == 0
            t = S.tokenTag s i
        in if t == 11 then Nothing
           else if atZero && i > start && t == 1 && S.hasLineBreak s i
             && isTopStmtWord (S.tokenText s i) && not (isContinuationPrev s (i - 1)) then
             Just { hi: i, inlineDeps: deps }
           else if t == 6 then
             let lo = S.start s i
                 ch = S.unitAt s lo
             in case ch of
               ';' | atZero -> Just { hi: i + 1, inlineDeps: deps }
               ',' | atZero && rejectDepth0Comma -> Nothing
               '=' | atZero && rejectDepth0EqBeforeFrom && not seenFrom && S.end s i - lo == 1 -> Nothing
               '{' -> go (i + 1) (braces + 1) parens brackets tpl seenFrom deps
               '}' -> if braces <= 0 then Nothing else go (i + 1) (braces - 1) parens brackets tpl seenFrom deps
               '(' -> go (i + 1) braces (parens + 1) brackets tpl seenFrom deps
               ')' -> if parens <= 0 then Nothing else go (i + 1) braces (parens - 1) brackets tpl seenFrom deps
               '[' -> go (i + 1) braces parens (brackets + 1) tpl seenFrom deps
               ']' -> if brackets <= 0 then Nothing else go (i + 1) braces parens (brackets - 1) tpl seenFrom deps
               '@' -> Nothing
               _ -> go (i + 1) braces parens brackets tpl seenFrom deps
           else if t == 1 then
             let w = S.tokenText s i
             in if w == "import" && i > start then
                  case checkInlineImport s n i of
                    Just { ok: false } -> Nothing
                    Just { dep: Just d, nextIdx } -> go nextIdx braces parens brackets tpl seenFrom (Cons d deps)
                    _ -> go (i + 1) braces parens brackets tpl seenFrom deps
                else go (i + 1) braces parens brackets tpl (seenFrom || (atZero && w == "from")) deps
           else if t == 7 then go (i + 1) braces parens brackets (tpl + 1) seenFrom deps
           else if t == 9 then
             if tpl <= 0 then Nothing else go (i + 1) braces parens brackets (tpl - 1) seenFrom deps
           else go (i + 1) braces parens brackets tpl seenFrom deps

-- Fast single-pass top-level declaration indexer for clean external `.d.ts` modules.
-- Parses only the small import/export header statements and records token ranges
-- for all top-level declarations so unused files and unused declarations never
-- allocate ASTs under `--skipLibCheck`. Returns `Nothing` on any complex or
-- non-module form so the caller falls back to the full parser transparently.
indexStream :: Boolean -> Boolean -> S.Stream -> Maybe DeclIndex
indexStream reservedAngles allowDefer s
  | S.issueCode s /= 0 || S.hasEscaped s = Nothing
  | otherwise =
      let n = S.count s
      in if n == 0 then Nothing
         else
           let initCur = initialDeclCursor reservedAngles allowDefer s
               parseHeader lo hi cur stmts =
                 let res = parseRangeInto lo hi cur
                     h = history res.rest
                 in if failed res.rest || index res.rest /= hi || not (List.null h.cold.syntaxErrors) || not (List.null h.cold.issues) then
                      Nothing
                    else Just { cur: res.rest, stmts: if A.null res.node then stmts else List.Cons res.node stmts }
               finish hasMod hasDef cur stmts decls inlineDeps =
                 if not hasMod || List.null decls then Nothing
                 else Just
                   { stream: s
                   , reservedAngles
                   , allowDefer
                   , headerCursor: cur
                   , headerStmts: A.concat (A.fromFoldable (List.reverse stmts))
                   , decls: A.fromFoldable (List.reverse decls)
                   , inlineDeps: A.fromFoldable (List.reverse inlineDeps)
                   , hasDefaultDecl: hasDef
                   }
               scanDecl lo k exported isDefault hasMod hasDef cur stmts decls inlineDeps =
                 if k >= n || S.tokenTag s k /= 1 then Nothing
                 else
                   let k1 = if S.tokenText s k == "declare" then k + 1 else k
                   in if k1 >= n || S.tokenTag s k1 /= 1 then Nothing
                      else
                        let w1 = S.tokenText s k1
                            Tuple k2 w2 =
                              if w1 == "abstract" && k1 + 1 < n && S.tokenTag s (k1 + 1) == 1 && S.tokenText s (k1 + 1) == "class" then
                                Tuple (k1 + 1) "class"
                              else if w1 == "async" && k1 + 1 < n && S.tokenTag s (k1 + 1) == 1 && S.tokenText s (k1 + 1) == "function" then
                                Tuple (k1 + 1) "function"
                              else Tuple k1 w1
                        in case w2 of
                          "global" -> Nothing
                          "module" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in case scanBraceDecl s n (k2 + 2) true of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: true, isClass: false, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          "namespace" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in case scanBraceDecl s n (k2 + 2) true of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: true, isClass: false, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          "interface" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in case scanBraceDecl s n (k2 + 2) false of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: false, isClass: false, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          "class" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in case scanBraceDecl s n (k2 + 2) false of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: false, isClass: true, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          "enum" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in case scanBraceDecl s n (k2 + 2) false of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: false, isClass: false, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          "type" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in case scanSemiStmt s n (k2 + 2) false false of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: false, isClass: false, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          "function" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in case scanSemiStmt s n (k2 + 2) false false of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: false, isClass: false, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          kw | kw == "const" || kw == "let" || kw == "var" ->
                            if k2 + 1 >= n || S.tokenTag s (k2 + 1) /= 1 then Nothing
                            else
                              let nm = S.tokenText s (k2 + 1)
                              in if kw == "const" && nm == "enum" then Nothing
                                 else case scanSemiStmt s n (k2 + 2) true false of
                                   Nothing -> Nothing
                                   Just { hi, inlineDeps: ds } ->
                                     let sp = { name: nm, lo, hi, exported, isNamespace: false, isClass: false, isDefault }
                                     in loop hi hasMod (hasDef || isDefault) cur stmts (Cons sp decls) (ds <> inlineDeps)
                          _ -> Nothing
               loop i hasMod hasDef cur stmts decls inlineDeps
                 | i >= n = finish hasMod hasDef cur stmts decls inlineDeps
                 | otherwise =
                     let t = S.tokenTag s i
                     in if t == 6 && S.unitAt s (S.start s i) == ';' then
                          loop (i + 1) hasMod hasDef cur stmts decls inlineDeps
                        else if t /= 1 then Nothing
                        else case S.tokenText s i of
                          "import" ->
                            if i + 1 < n && S.tokenTag s (i + 1) == 6 && S.unitAt s (S.start s (i + 1)) == '(' then Nothing
                            else case scanSemiStmt s n (i + 1) false true of
                              Nothing -> Nothing
                              Just { hi } -> case parseHeader i hi cur stmts of
                                Nothing -> Nothing
                                Just h' -> loop hi true hasDef h'.cur h'.stmts decls inlineDeps
                          "export" ->
                            if i + 1 >= n then Nothing
                            else
                              let t1 = S.tokenTag s (i + 1)
                              in if t1 == 6 then
                                   let ch = S.unitAt s (S.start s (i + 1))
                                   in if ch == '{' || ch == '*' then
                                        case scanSemiStmt s n (i + 1) false false of
                                          Nothing -> Nothing
                                          Just { hi } -> case parseHeader i hi cur stmts of
                                            Nothing -> Nothing
                                            Just h' -> loop hi true hasDef h'.cur h'.stmts decls inlineDeps
                                      else Nothing
                                 else if t1 /= 1 then Nothing
                                 else case S.tokenText s (i + 1) of
                                   "as" -> Nothing
                                   "type" | i + 2 < n && S.tokenTag s (i + 2) == 6
                                     && (let ch2 = S.unitAt s (S.start s (i + 2)) in ch2 == '{' || ch2 == '*') ->
                                       case scanSemiStmt s n (i + 2) false false of
                                         Nothing -> Nothing
                                         Just { hi } -> case parseHeader i hi cur stmts of
                                           Nothing -> Nothing
                                           Just h' -> loop hi true hasDef h'.cur h'.stmts decls inlineDeps
                                   "default" ->
                                     if i + 2 >= n || S.tokenTag s (i + 2) /= 1 then Nothing
                                     else
                                       let w2 = S.tokenText s (i + 2)
                                       in if w2 == "class" || w2 == "abstract" || w2 == "function" || w2 == "async" || w2 == "interface" then
                                            scanDecl i (i + 2) true true true true cur stmts decls inlineDeps
                                          else if i + 3 >= n || (S.tokenTag s (i + 3) == 6 && S.unitAt s (S.start s (i + 3)) == ';')
                                            || (S.hasLineBreak s (i + 3) && S.tokenTag s (i + 3) == 1 && isTopStmtWord (S.tokenText s (i + 3))) then
                                            let hi = if i + 3 < n && S.tokenTag s (i + 3) == 6 && S.unitAt s (S.start s (i + 3)) == ';' then i + 4 else i + 3
                                            in case parseHeader i hi cur stmts of
                                                 Nothing -> Nothing
                                                 Just h' -> loop hi true hasDef h'.cur h'.stmts decls inlineDeps
                                          else Nothing
                                   _ -> scanDecl i (i + 1) true false true hasDef cur stmts decls inlineDeps
                          _ -> scanDecl i i false false hasMod hasDef cur stmts decls inlineDeps
           in loop 0 false false initCur Nil Nil Nil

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
  Nothing -> fullParse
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
         Nothing -> fullParse
         Just built ->
           let rest = case built.cur of
                 Cursor s _ d emit f h ->
                   let sortedImports = List.sortBy (\a b -> compare b.at a.at) h.imports
                   in Cursor s (S.count s) d emit f (h { imports = sortedImports })
           in { node: A.concat (A.fromFoldable (List.reverse built.chunks)), rest }
  where
  fullParse = parse false true idx.reservedAngles idx.allowDefer idx.stream
