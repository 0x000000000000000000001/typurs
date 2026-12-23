module Typurs.Parser.DeclValidate
  ( validateDecl
  , validateType
  , validateAmbientModule
  , validateAmbientModuleWithGlobals
  , validateGlobalBlock
  , validateScriptDecl
  ) where

import Prelude
import Data.Array as A
import Typurs.Scanner as S

-- Zero-allocation recursive-descent syntax validator for clean external `.d.ts`
-- declarations under `--skipLibCheck`.
--
-- Soundness invariant: if `validateDecl s n lo` returns `hi >= 0`, then parsing
-- `[lo, hi)` with `Typurs.Parser` in declaration-file mode is guaranteed to
-- produce no hard syntax errors (`failed == false`, `syntaxErrors == Nil`).
-- On any syntax error or unsupported construct it returns `-1`, causing
-- `DeclIndex` to fall back transparently to the full parser.

maxDepth :: Int
maxDepth = 128

isP :: S.Stream -> Int -> Int -> String -> Boolean
isP s n i tok =
  i < n && S.tokenTag s i == 6 && S.isToken s i tok

isId :: S.Stream -> Int -> Int -> Boolean
isId s n i =
  i < n && (let t = S.tokenTag s i in t == 1 || t == 10)

isIdentTok :: S.Stream -> Int -> Int -> String -> Boolean
isIdentTok s n i expected =
  isId s n i && S.isToken s i expected

isPunctTok :: S.Stream -> Int -> Int -> String -> Boolean
isPunctTok s n i expected =
  i < n && S.tokenTag s i == 6 && S.isToken s i expected

isSemiEnd :: S.Stream -> Int -> Int -> Boolean
isSemiEnd s n i
  | i >= n = true
  | isP s n i ";" || isP s n i "}" = true
  | S.hasLineBreak s i = not (isP s n i "." || isPunctTok s n i "?.")
  | otherwise = false

eatSemi :: S.Stream -> Int -> Int -> Int
eatSemi s n i
  | i < 0 = -1
  | isP s n i ";" = i + 1
  | isSemiEnd s n i = i
  | otherwise = -1

eatMemberSep :: S.Stream -> Int -> Int -> Int
eatMemberSep s n i
  | i < 0 = -1
  | isP s n i "," || isP s n i ";" = i + 1
  | i >= n || isP s n i "}" = i
  | S.hasLineBreak s i = if isP s n i "." || isPunctTok s n i "?." then -1 else i
  | otherwise = -1

isKeyword :: S.Stream -> Int -> Boolean
isKeyword s i = case S.tokenText s i of
  "break" -> true
  "case" -> true
  "catch" -> true
  "class" -> true
  "const" -> true
  "continue" -> true
  "debugger" -> true
  "default" -> true
  "delete" -> true
  "do" -> true
  "else" -> true
  "enum" -> true
  "export" -> true
  "extends" -> true
  "false" -> true
  "finally" -> true
  "for" -> true
  "function" -> true
  "if" -> true
  "import" -> true
  "in" -> true
  "instanceof" -> true
  "new" -> true
  "null" -> true
  "return" -> true
  "super" -> true
  "switch" -> true
  "this" -> true
  "throw" -> true
  "true" -> true
  "try" -> true
  "typeof" -> true
  "var" -> true
  "void" -> true
  "while" -> true
  "with" -> true
  _ -> false

isObjStmtKw :: S.Stream -> Int -> Boolean
isObjStmtKw s i = case S.tokenText s i of
  "var" -> true
  "let" -> true
  "const" -> true
  "function" -> true
  "class" -> true
  "interface" -> true
  "enum" -> true
  "return" -> true
  "if" -> true
  "for" -> true
  "while" -> true
  "switch" -> true
  "try" -> true
  "throw" -> true
  _ -> false

isClassStmtKw :: S.Stream -> Int -> Boolean
isClassStmtKw s i = case S.tokenText s i of
  "class" -> true
  "interface" -> true
  "enum" -> true
  "function" -> true
  "var" -> true
  "let" -> true
  "type" -> true
  "namespace" -> true
  "module" -> true
  "global" -> true
  _ -> false

isFastPrim :: S.Stream -> Int -> Boolean
isFastPrim s i = case S.tokenText s i of
  "string" -> true
  "number" -> true
  "boolean" -> true
  "undefined" -> true
  "any" -> true
  "unknown" -> true
  "never" -> true
  "object" -> true
  "symbol" -> true
  "bigint" -> true
  _ -> false

isParamMod :: S.Stream -> Int -> Int -> Boolean
isParamMod s n i
  | not (isId s n i) = false
  | otherwise =
      let nxt = i + 1
          nt = if nxt < n then S.tokenTag s nxt else 0
          follows = nt == 1 || nt == 10 || (nt == 6 && (isPunctTok s n nxt "..." || isP s n nxt "{" || isP s n nxt "["))
      in follows && case S.tokenText s i of
           "public" -> true
           "private" -> true
           "protected" -> true
           "readonly" -> true
           "override" -> true
           _ -> false

-- Validate a single top-level or namespace declaration starting at `k`
-- (positioned at the declaration keyword after optional `export`/`default`,
-- or at `declare`). Returns the exact end token index `hi`, or `-1` on bail.
validateDecl :: S.Stream -> Int -> Int -> Boolean -> Int
validateDecl s n k inNamespace = vDecl s n 0 k inNamespace

validateType :: S.Stream -> Int -> Int -> Int
validateType s n i = vType s n 0 false i

vSpecList :: S.Stream -> Int -> Int -> Boolean -> Boolean -> Int
vSpecList s n pos allowType allowString = go pos
  where
  go p
    | p >= n = -1
    | isP s n p "}" = p + 1
    | otherwise =
        let p0 = if allowType && isIdentTok s n p "type" && p + 1 < n
                   && not (isP s n (p + 1) "," || isP s n (p + 1) "}" || isIdentTok s n (p + 1) "as")
                 then p + 1 else p
            okName = isId s n p0 || (allowString && S.tokenTag s p0 == 3)
        in if not okName then -1
           else
             let p1 = p0 + 1
                 p2 = if isIdentTok s n p1 "as" then
                        let a = p1 + 1
                        in if isId s n a || (allowString && S.tokenTag s a == 3) then a + 1 else -1
                      else p1
             in if p2 < 0 then -1
                else if isP s n p2 "," then go (p2 + 1)
                else if isP s n p2 "}" then p2 + 1
                else -1

-- Validate a single top-level `declare module "spec" { ... }` block starting at
-- the `"declare"` token `k`. Returns the exact end token index `hi` (past `}`),
-- or `-1` on any syntax error, `global {`, wildcard, or unsupported construct.
validateAmbientModule :: S.Stream -> Int -> Int -> Int
validateAmbientModule s n k =
  let res = validateAmbientModuleWithGlobals s n k
  in if res.hi <= k || not (A.null res.globalSpans) then -1 else res.hi

validateGlobalBlock :: S.Stream -> Int -> Int -> Int
validateGlobalBlock s n k =
  let p = if isIdentTok s n k "declare" then k + 1 else k
  in if isIdentTok s n p "global" && isP s n (p + 1) "{" then vGlobalBody s n 1 (p + 2) else -1

validateScriptDecl :: S.Stream -> Int -> Int -> Int
validateScriptDecl s n k = vDecl s n 0 k false

vGlobalBody :: S.Stream -> Int -> Int -> Int -> Int
vGlobalBody s n d p
  | d >= maxDepth || p >= n = -1
  | isP s n p "}" = p + 1
  | isP s n p ";" = vGlobalBody s n d (p + 1)
  | not (isId s n p) = -1
  | otherwise =
      let w = S.tokenText s p
      in if w == "global" && isP s n (p + 1) "{" then
           let nxt = vGlobalBody s n (d + 1) (p + 2)
           in if nxt < 0 then -1 else vGlobalBody s n d nxt
         else if w == "declare" && isIdentTok s n (p + 1) "global" && isP s n (p + 2) "{" then
           let nxt = vGlobalBody s n (d + 1) (p + 3)
           in if nxt < 0 then -1 else vGlobalBody s n d nxt
         else if w == "import" || w == "export" then -1
         else if w == "declare" && isIdentTok s n (p + 1) "module" && p + 2 < n && S.tokenTag s (p + 2) == 3 then -1
         else if w == "module" && p + 1 < n && S.tokenTag s (p + 1) == 3 then -1
         else
           let nxt = vDecl s n d p true
           in if nxt < 0 then -1 else vGlobalBody s n d nxt

validateAmbientModuleWithGlobals :: S.Stream -> Int -> Int -> { hi :: Int, globalSpans :: Array { lo :: Int, hi :: Int } }
validateAmbientModuleWithGlobals s n k
  | k + 3 >= n || not (isIdentTok s n k "declare") || not (isIdentTok s n (k + 1) "module")
      || S.tokenTag s (k + 2) /= 3 || not (isP s n (k + 3) "{") = { hi: -1, globalSpans: [] }
  | otherwise = loop (k + 4) []
  where
  vFromSpec pos =
    if pos < n && S.tokenTag s pos == 3 then
      let nxt = pos + 1
      in if isIdentTok s n nxt "with" || isIdentTok s n nxt "assert" then -1
         else eatSemi s n nxt
    else -1
  vImportStmt p0
    | p0 >= n = -1
    | S.tokenTag s p0 == 3 = vFromSpec p0
    | otherwise =
        let p = if isIdentTok s n p0 "type" && p0 + 1 < n
                  && not (isIdentTok s n (p0 + 1) "from" || isP s n (p0 + 1) "," || isP s n (p0 + 1) "=")
                then p0 + 1 else p0
        in if isP s n p "*" then
             if isIdentTok s n (p + 1) "as" && isId s n (p + 2) && isIdentTok s n (p + 3) "from" then
               vFromSpec (p + 4)
             else -1
           else if isP s n p "{" then
             let afterList = vSpecList s n (p + 1) true true
             in if afterList < 0 || not (isIdentTok s n afterList "from") then -1
                else vFromSpec (afterList + 1)
           else if isId s n p then
             let p1 = p + 1
             in if isIdentTok s n p1 "from" then vFromSpec (p1 + 1)
                else if isP s n p1 "," then
                  let p2 = p1 + 1
                  in if isP s n p2 "*" then
                       if isIdentTok s n (p2 + 1) "as" && isId s n (p2 + 2) && isIdentTok s n (p2 + 3) "from" then
                         vFromSpec (p2 + 4)
                       else -1
                     else if isP s n p2 "{" then
                       let afterList = vSpecList s n (p2 + 1) true true
                       in if afterList < 0 || not (isIdentTok s n afterList "from") then -1
                          else vFromSpec (afterList + 1)
                     else -1
                else if isP s n p1 "=" then
                  if isIdentTok s n (p1 + 1) "require" then
                    if isP s n (p1 + 2) "(" && p1 + 3 < n && S.tokenTag s (p1 + 3) == 3 && isP s n (p1 + 4) ")" then
                      eatSemi s n (p1 + 5)
                    else -1
                  else if isId s n (p1 + 1) then
                    let q = vQualName s n (p1 + 2)
                    in if q < 0 then -1 else eatSemi s n q
                  else -1
                else -1
           else -1
  vExportStmt p0
    | p0 >= n = -1
    | isP s n p0 "*" =
        let p1 = p0 + 1
            p2 = if isIdentTok s n p1 "as" then
                   if isId s n (p1 + 1) || (p1 + 1 < n && S.tokenTag s (p1 + 1) == 3) then p1 + 2 else -1
                 else p1
        in if p2 < 0 || not (isIdentTok s n p2 "from") then -1
           else vFromSpec (p2 + 1)
    | isP s n p0 "=" =
        if isId s n (p0 + 1) then
          let q = vQualName s n (p0 + 2)
          in if q < 0 then -1 else eatSemi s n q
        else -1
    | isP s n p0 "{" =
        let afterList = vSpecList s n (p0 + 1) true true
        in if afterList < 0 then -1
           else if isIdentTok s n afterList "from" then vFromSpec (afterList + 1)
           else eatSemi s n afterList
    | isIdentTok s n p0 "import" = vImportStmt (p0 + 1)
    | isIdentTok s n p0 "type" && (isP s n (p0 + 1) "{" || isP s n (p0 + 1) "*") =
        vExportStmt (p0 + 1)
    | isIdentTok s n p0 "as" = -1
    | isIdentTok s n p0 "default" =
        let p1 = p0 + 1
        in if not (isId s n p1) then -1
           else
             let w = S.tokenText s p1
             in if w == "class" || w == "abstract" || w == "function" || w == "async" || w == "interface" then
                  vDecl s n 1 p1 true
                else if not (isKeyword s p1) then
                  eatSemi s n (p1 + 1)
                else -1
    | otherwise = vDecl s n 1 p0 true
  loop p gSpans
    | p >= n = { hi: -1, globalSpans: [] }
    | isP s n p "}" = { hi: p + 1, globalSpans: gSpans }
    | isP s n p ";" = loop (p + 1) gSpans
    | not (isId s n p) = { hi: -1, globalSpans: [] }
    | otherwise =
        let w = S.tokenText s p
        in if w == "global" && isP s n (p + 1) "{" then
             let nextP = vGlobalBody s n 1 (p + 2)
             in if nextP < 0 then { hi: -1, globalSpans: [] }
                else loop nextP (A.snoc gSpans { lo: p + 2, hi: nextP - 1 })
           else if w == "declare" && isIdentTok s n (p + 1) "global" && isP s n (p + 2) "{" then
             let nextP = vGlobalBody s n 1 (p + 3)
             in if nextP < 0 then { hi: -1, globalSpans: [] }
                else loop nextP (A.snoc gSpans { lo: p + 3, hi: nextP - 1 })
           else if w == "global" || (w == "declare" && isIdentTok s n (p + 1) "global") then
             { hi: -1, globalSpans: [] }
           else if w == "import" then
             let nextP = vImportStmt (p + 1)
             in if nextP < 0 then { hi: -1, globalSpans: [] } else loop nextP gSpans
           else if w == "export" then
             let nextP = vExportStmt (p + 1)
             in if nextP < 0 then { hi: -1, globalSpans: [] } else loop nextP gSpans
           else if w == "declare" && isIdentTok s n (p + 1) "module" && p + 2 < n && S.tokenTag s (p + 2) == 3 then
             { hi: -1, globalSpans: [] }
           else if w == "module" && p + 1 < n && S.tokenTag s (p + 1) == 3 then
             { hi: -1, globalSpans: [] }
           else
             let nextP = vDecl s n 1 p true
             in if nextP < 0 then { hi: -1, globalSpans: [] } else loop nextP gSpans

vDecl :: S.Stream -> Int -> Int -> Int -> Boolean -> Int
vDecl s n d k inNs
  | d >= maxDepth || not (isId s n k) = -1
  | otherwise =
      let k1 = if S.isToken s k "declare" then k + 1 else k
      in if not (isId s n k1) then -1
         else
           let w1 = S.tokenText s k1
           in if w1 == "abstract" && isIdentTok s n (k1 + 1) "class" then
                vClass s n d (k1 + 2)
              else if w1 == "async" && isIdentTok s n (k1 + 1) "function" then
                vFunction s n d (k1 + 2)
              else case w1 of
                "interface" -> vInterface s n d (k1 + 1)
                "type" -> vTypeAlias s n d (k1 + 1)
                "class" -> vClass s n d (k1 + 1)
                "function" -> vFunction s n d (k1 + 1)
                "enum" -> vEnum s n (k1 + 1)
                "namespace" -> vNamespace s n d (k1 + 1)
                "module" -> vNamespace s n d (k1 + 1)
                "const" -> vVar s n d true (k1 + 1)
                "let" -> vVar s n d false (k1 + 1)
                "var" -> vVar s n d false (k1 + 1)
                _ | inNs && w1 == "export" -> -1
                _ -> -1

vInterface :: S.Stream -> Int -> Int -> Int -> Int
vInterface s n d i
  | not (isId s n i) || S.hasLineBreak s i = -1
  | otherwise =
      let afterTp = vTypeParams s n d (i + 1)
      in if afterTp < 0 then -1
         else
           let afterExt = if isIdentTok s n afterTp "extends" then vHeritageList s n d (afterTp + 1) else afterTp
           in if afterExt < 0 || not (isP s n afterExt "{") then -1
              else vObjectMembers s n (d + 1) (afterExt + 1)

vTypeAlias :: S.Stream -> Int -> Int -> Int -> Int
vTypeAlias s n d i
  | not (isId s n i) || S.hasLineBreak s i = -1
  | otherwise =
      let afterTp = vTypeParams s n d (i + 1)
      in if afterTp < 0 || not (isP s n afterTp "=") then -1
         else
           let rhs = afterTp + 1
               afterTy =
                 if isIdentTok s n rhs "intrinsic" && not (isP s n (rhs + 1) "." || isP s n (rhs + 1) "<") then
                   rhs + 1
                 else vType s n d false rhs
           in eatSemi s n afterTy

vFunction :: S.Stream -> Int -> Int -> Int -> Int
vFunction s n d i
  | not (isId s n i) = -1
  | otherwise =
      let afterTp = vTypeParams s n d (i + 1)
      in if afterTp < 0 then -1
         else
           let afterPs = vParams s n d false afterTp
           in if afterPs < 0 then -1
              else
                let afterRet = if isP s n afterPs ":" then vReturnType s n d (afterPs + 1) else afterPs
                in if afterRet < 0 || isP s n afterRet "{" then -1
                   else eatSemi s n afterRet

vVar :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vVar s n d isConst i
  | not (isId s n i) = -1
  | isConst && S.isToken s i "enum" = -1
  | isKeyword s i = -1
  | otherwise =
      let a0 = i + 1
      in if isP s n a0 "!" then -1
         else
           let a1 = if isP s n a0 ":" then vType s n d false (a0 + 1) else a0
           in if a1 < 0 then -1
              else
                let a2 = if isP s n a1 "=" then vAmbientInit s n (a1 + 1) else a1
                in if a2 < 0 || isP s n a2 "," then -1
                   else eatSemi s n a2

vAmbientInit :: S.Stream -> Int -> Int -> Int
vAmbientInit s n i
  | i >= n = -1
  | otherwise = case S.tokenTag s i of
      2 -> i + 1
      3 -> i + 1
      4 -> i + 1
      6 | isP s n i "-" && i + 1 < n && S.tokenTag s (i + 1) == 2 -> i + 2
      1 ->
        let w = S.tokenText s i
        in if w == "true" || w == "false" || w == "null" || w == "undefined" then i + 1
           else if isKeyword s i then -1
           else vInitChain (i + 1)
      _ -> -1
  where
  vInitChain k
    | isP s n k "." && isId s n (k + 1) = vInitChain (k + 2)
    | otherwise = k

vEnum :: S.Stream -> Int -> Int -> Int
vEnum s n i
  | not (isId s n i) || isKeyword s i || S.unitAt s (S.start s i) == '#' = -1
  | not (isP s n (i + 1) "{") = -1
  | otherwise = loop (i + 2)
  where
  loop k
    | k >= n = -1
    | isP s n k "}" = k + 1
    | otherwise =
        let t = S.tokenTag s k
            keyOk = (t == 1 && S.unitAt s (S.start s k) /= '#') || t == 3
        in if not keyOk then -1
           else
             let a1 = k + 1
                 a2 = if isP s n a1 "=" then vEnumInit (a1 + 1) else a1
             in if a2 < 0 then -1
                else if isP s n a2 "," then loop (a2 + 1)
                else if isP s n a2 "}" then a2 + 1
                else -1
  vEnumInit k
    | k >= n = -1
    | otherwise = case S.tokenTag s k of
        2 -> k + 1
        3 -> k + 1
        6 | (isP s n k "-" || isP s n k "+") && k + 1 < n && S.tokenTag s (k + 1) == 2 -> k + 2
        _ -> -1

vNamespace :: S.Stream -> Int -> Int -> Int -> Int
vNamespace s n d i
  | d >= maxDepth || not (isId s n i) || S.hasLineBreak s i = -1
  | otherwise =
      let afterName = vDottedName (i + 1)
      in if afterName < 0 || not (isP s n afterName "{") then -1
         else loop (afterName + 1)
  where
  vDottedName k
    | isP s n k "." = if isId s n (k + 1) then vDottedName (k + 2) else -1
    | otherwise = k
  loop k
    | k >= n = -1
    | isP s n k "}" = k + 1
    | isP s n k ";" = loop (k + 1)
    | not (isId s n k) = -1
    | otherwise =
        let w = S.tokenText s k
        in if w == "import" || w == "global" then -1
           else if w == "export" then
             if isP s n (k + 1) "{" then
               let afterList = vSpecList s n (k + 2) true false
               in if afterList < 0 || isIdentTok s n afterList "from" then -1
                  else
                    let nextK = eatSemi s n afterList
                    in if nextK < 0 then -1 else loop nextK
             else if isIdentTok s n (k + 1) "type" && isP s n (k + 2) "{" then
               let afterList = vSpecList s n (k + 3) false false
               in if afterList < 0 || isIdentTok s n afterList "from" then -1
                  else
                    let nextK = eatSemi s n afterList
                    in if nextK < 0 then -1 else loop nextK
             else if isIdentTok s n (k + 1) "default" || isIdentTok s n (k + 1) "as"
               || isP s n (k + 1) "=" || isP s n (k + 1) "*" then -1
             else
               let nextK = vDecl s n (d + 1) (k + 1) true
               in if nextK < 0 then -1 else loop nextK
           else if w == "module" && k + 1 < n && S.tokenTag s (k + 1) == 3 then -1
           else
             let nextK = vDecl s n (d + 1) k true
             in if nextK < 0 then -1 else loop nextK

vClass :: S.Stream -> Int -> Int -> Int -> Int
vClass s n d i
  | d >= maxDepth || not (isId s n i) = -1
  | otherwise =
      let w = S.tokenText s i
      in if w == "void" || w == "null" || w == "true" || w == "false" then -1
         else
           let afterTp = vTypeParams s n d (i + 1)
           in if afterTp < 0 then -1
              else
                let afterExt =
                      if isIdentTok s n afterTp "extends" then
                        let base = vHeritage s n d (afterTp + 1)
                        in if base < 0 || isP s n base "(" || isP s n base "[" || isPunctTok s n base "?." || isP s n base "," then -1
                           else base
                      else afterTp
                in if afterExt < 0 then -1
                   else
                     let afterImpl =
                           if isIdentTok s n afterExt "implements" then vHeritageList s n d (afterExt + 1)
                           else afterExt
                     in if afterImpl < 0 || not (isP s n afterImpl "{") then -1
                        else vClassMembers s n (d + 1) (afterImpl + 1)

vHeritage :: S.Stream -> Int -> Int -> Int -> Int
vHeritage s n d i
  | not (isId s n i) = -1
  | otherwise =
      let q = vQualName s n (i + 1)
      in if q < 0 then -1
         else if isP s n q "<" then vTypeArgs s n d (q + 1)
         else q

vHeritageList :: S.Stream -> Int -> Int -> Int -> Int
vHeritageList s n d i = loop i
  where
  loop k =
    let after = vHeritage s n d k
    in if after < 0 then -1
       else if isP s n after "(" || isPunctTok s n after "?." then -1
       else if isP s n after "," then loop (after + 1)
       else after

vClassMembers :: S.Stream -> Int -> Int -> Int -> Int
vClassMembers s n d start = loop start
  where
  isModFollows k isStatic =
    let nxt = k + 1
        nt = if nxt < n then S.tokenTag s nxt else 0
    in (isStatic || not (S.hasLineBreak s nxt))
         && (nt == 1 || nt == 10 || nt == 2 || nt == 3 || (nt == 6 && (isP s n nxt "[" || isP s n nxt "*")))

  skipMods k =
    if not (isId s n k) then k
    else case S.tokenText s k of
      "static" | isModFollows k true -> skipMods (k + 1)
      "public" | isModFollows k false -> skipMods (k + 1)
      "private" | isModFollows k false -> skipMods (k + 1)
      "protected" | isModFollows k false -> skipMods (k + 1)
      "readonly" | isModFollows k false -> skipMods (k + 1)
      "abstract" | isModFollows k false -> skipMods (k + 1)
      "override" | isModFollows k false -> skipMods (k + 1)
      "declare" | isModFollows k false -> skipMods (k + 1)
      "accessor" | isModFollows k false -> skipMods (k + 1)
      "async" | isModFollows k false -> skipMods (k + 1)
      _ -> k

  loop k
    | k >= n = -1
    | isP s n k "}" = k + 1
    | isP s n k ";" = loop (k + 1)
    | isP s n k "@" = -1
    | isIdentTok s n k "static" && isP s n (k + 1) "{" = -1
    | isId s n k && isClassStmtKw s k && isId s n (k + 1) && not (S.hasLineBreak s (k + 1)) = -1
    | otherwise =
        let m0 = skipMods k
            hasGetSet = isId s n m0 && (S.isToken s m0 "get" || S.isToken s m0 "set") && isModFollows m0 false
            m1 = if hasGetSet then m0 + 1 else m0
        in if isP s n m1 "[" then
             if not hasGetSet && isIndexParamStart s n (m1 + 1) then
               let afterIdx = vIndexSig s n d (m1 + 1)
               in if afterIdx < 0 then -1
                  else
                    let afterSep = eatSemi s n afterIdx
                    in if afterSep < 0 then -1 else loop afterSep
             else
               let afterKey = vComputedKey s n d (m1 + 1)
               in if afterKey < 0 then -1
                  else if hasGetSet && not (isP s n afterKey "(") then -1
                  else
                    let nextK = vClassMemberBody false afterKey
                    in if nextK < 0 then -1 else loop nextK
           else
             let kt = if m1 < n then S.tokenTag s m1 else 0
             in if kt == 1 || kt == 10 || kt == 2 || kt == 3 then
                  if hasGetSet && not (isP s n (m1 + 1) "(") then -1
                  else
                    let isCtor = not hasGetSet && kt == 1 && S.isToken s m1 "constructor"
                        nextK = vClassMemberBody isCtor (m1 + 1)
                    in if nextK < 0 then -1 else loop nextK
                else -1

  vClassMemberBody isCtor afterKey
    | isP s n afterKey "!" = -1
    | otherwise =
        let a = if isP s n afterKey "?" then afterKey + 1 else afterKey
        in if isCtor then
             if not (isP s n a "(") then -1
             else
               let afterPs = vParams s n d true a
               in if afterPs < 0 || isP s n afterPs "{" || isP s n afterPs ":" then -1
                  else eatSemi s n afterPs
           else if isP s n a "(" || isP s n a "<" then
             let afterTp = vTypeParams s n d a
             in if afterTp < 0 then -1
                else
                  let afterPs = vParams s n d true afterTp
                  in if afterPs < 0 then -1
                     else
                       let afterRet = if isP s n afterPs ":" then vReturnType s n d (afterPs + 1) else afterPs
                       in if afterRet < 0 || isP s n afterRet "{" then -1
                          else eatSemi s n afterRet
           else
             let a1 = if isP s n a ":" then vType s n d false (a + 1) else a
             in if a1 < 0 then -1
                else
                  let a2 = if isP s n a1 "=" then vAmbientInit s n (a1 + 1) else a1
                  in if a2 < 0 || isP s n a2 "@" then -1
                     else eatSemi s n a2

vTypeParams :: S.Stream -> Int -> Int -> Int -> Int
vTypeParams s n d i
  | not (isP s n i "<") = i
  | isP s n (i + 1) ">" = -1
  | otherwise = loop (i + 1)
  where
  skipVar k
    | isId s n k && (S.isToken s k "in" || S.isToken s k "out" || S.isToken s k "const")
        && isId s n (k + 1) && not (isIdentTok s n (k + 1) "extends") =
        if S.isToken s k "in" && isIdentTok s n (k + 1) "out"
           && isId s n (k + 2) && not (isIdentTok s n (k + 2) "extends")
        then k + 2 else k + 1
    | otherwise = k
  loop k
    | k >= n = -1
    | isP s n k ">" = k + 1
    | otherwise =
        let p = skipVar k
        in if not (isId s n p) then -1
           else
             let a1 = p + 1
                 a2 = if isIdentTok s n a1 "extends" then vType s n d false (a1 + 1) else a1
             in if a2 < 0 then -1
                else
                  let a3 = if isP s n a2 "=" then vType s n d false (a2 + 1) else a2
                  in if a3 < 0 then -1
                     else if isP s n a3 "," then loop (a3 + 1)
                     else if isP s n a3 ">" then a3 + 1
                     else -1

vTypeArgs :: S.Stream -> Int -> Int -> Int -> Int
vTypeArgs s n d i
  | d >= maxDepth || i >= n || isP s n i ">" = -1
  | otherwise = loop i
  where
  loop k
    | k >= n = -1
    | isP s n k ">" = k + 1
    | isP s n k "," = -1
    | otherwise =
        let after = vType s n (d + 1) false k
        in if after < 0 then -1
           else if isP s n after "," then loop (after + 1)
           else if isP s n after ">" then after + 1
           else -1

vParams :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vParams s n d allowMods i
  | d >= maxDepth || not (isP s n i "(") = -1
  | isP s n (i + 1) ")" = i + 2
  | otherwise = loop true (i + 1)
  where
  skipPMods k
    | allowMods && isParamMod s n k = skipPMods (k + 1)
    | otherwise = k
  loop isFirst k
    | k >= n = -1
    | isP s n k ")" = k + 1
    | isP s n k "," || isP s n k "@" = -1
    | otherwise =
        let k0 = if isFirst && isIdentTok s n k "this" then k else skipPMods k
            hasRest = isPunctTok s n k0 "..."
            k1 = if hasRest then k0 + 1 else k0
            afterPat =
              if isId s n k1 then
                if S.unitAt s (S.start s k1) == '#' then -1 else k1 + 1
              else if isP s n k1 "{" || isP s n k1 "[" then vSimplePattern s n (d + 1) k1
              else -1
        in if afterPat < 0 then -1
           else
             let a1 = if isP s n afterPat "?" then afterPat + 1 else afterPat
                 a2 = if isP s n a1 ":" then vType s n (d + 1) false (a1 + 1) else a1
             in if a2 < 0 || isP s n a2 "=" then -1
                else if isP s n a2 "," then loop false (a2 + 1)
                else if isP s n a2 ")" then a2 + 1
                else -1

vSimplePattern :: S.Stream -> Int -> Int -> Int -> Int
vSimplePattern s n d i
  | d >= maxDepth = -1
  | otherwise =
      if isP s n i "{" then loopObj (i + 1)
      else if isP s n i "[" then loopArr (i + 1)
      else if isId s n i && not (isKeyword s i) then i + 1
      else -1
  where
  loopObj k
    | k >= n = -1
    | isP s n k "}" = k + 1
    | isPunctTok s n k "..." =
        if isId s n (k + 1) && not (isKeyword s (k + 1)) && isP s n (k + 2) "}" then k + 3 else -1
    | isId s n k =
        let nxt =
              if isP s n (k + 1) ":" then vSimplePattern s n (d + 1) (k + 2)
              else if isKeyword s k then -1
              else k + 1
        in if nxt < 0 then -1
           else if isP s n nxt "," then loopObj (nxt + 1)
           else if isP s n nxt "}" then nxt + 1
           else -1
    | otherwise = -1
  loopArr k
    | k >= n = -1
    | isP s n k "]" = k + 1
    | isP s n k "," = loopArr (k + 1)
    | isPunctTok s n k "..." =
        let nxt = vSimplePattern s n (d + 1) (k + 1)
        in if nxt < 0 || not (isP s n nxt "]") then -1 else nxt + 1
    | otherwise =
        let nxt = vSimplePattern s n (d + 1) k
        in if nxt < 0 then -1
           else if isP s n nxt "," then loopArr (nxt + 1)
           else if isP s n nxt "]" then nxt + 1
           else -1

vReturnType :: S.Stream -> Int -> Int -> Int -> Int
vReturnType s n d i
  | d >= maxDepth || i >= n = -1
  | not (isId s n i) = vType s n d false i
  | otherwise =
      let isAsserts = S.isToken s i "asserts" && isId s n (i + 1)
            && not (S.isToken s (i + 1) "is") && not (S.hasLineBreak s (i + 1))
          subj = if isAsserts then i + 1 else i
          after = subj + 1
          hasIs = isIdentTok s n after "is" && not (S.hasLineBreak s after)
      in if not isAsserts && not hasIs then vType s n d false i
         else if hasIs then vType s n d false (after + 1)
         else after

vQualName :: S.Stream -> Int -> Int -> Int
vQualName s n i
  | isP s n i "." =
      if isId s n (i + 1) then vQualName s n (i + 2) else -1
  | otherwise = i

vType :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vType s n d inTuple i
  | d >= maxDepth || i >= n = -1
  | S.tokenTag s i == 1 && i + 1 < n && S.tokenTag s (i + 1) == 6 && isFastPrim s i =
      let ch = S.unitAt s (S.start s (i + 1))
      in if S.end s (i + 1) - S.start s (i + 1) == 1 && (ch == ',' || ch == ')' || ch == ';' || ch == '}' || ch == '>' || ch == ':') then
           i + 1
         else vTypeFull s n d inTuple i
  | otherwise = vTypeFull s n d inTuple i

vTypeFull :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vTypeFull s n d inTuple i =
  let u = vUnion s n (d + 1) true i
  in if u < 0 then -1
     else if isIdentTok s n u "extends" && not (S.hasLineBreak s u) then
       let bound = vUnion s n (d + 1) false (u + 1)
       in if bound < 0 || not (isP s n bound "?") then -1
          else
            let yes = vType s n (d + 1) false (bound + 1)
            in if yes < 0 || not (isP s n yes ":") then -1
               else vType s n (d + 1) false (yes + 1)
     else if not (S.hasLineBreak s u) && (isP s n u "!" || (not inTuple && isP s n u "?" && isJsdocEnd u)) then -1
     else u
  where
  isJsdocEnd k =
    let p = k + 1
    in p >= n || (S.tokenTag s p == 6 && S.end s p - S.start s p == 1 && (
         let ch = S.unitAt s (S.start s p)
         in ch == ',' || ch == ')' || ch == ';' || ch == '=' || ch == '>' || ch == '}'))

vUnion :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vUnion s n d allowCond i =
  let start = if isP s n i "|" then i + 1 else i
      first = vIntersection s n d allowCond start
  in if first < 0 then -1 else loop first
  where
  loop k
    | isP s n k "|" =
        let nxt = vIntersection s n d allowCond (k + 1)
        in if nxt < 0 then -1 else loop nxt
    | otherwise = k

vIntersection :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vIntersection s n d allowCond i =
  let start = if isP s n i "&" then i + 1 else i
      first = vPrimary s n d allowCond start
  in if first < 0 then -1 else loop first
  where
  loop k
    | isP s n k "&" =
        let nxt = vPrimary s n d allowCond (k + 1)
        in if nxt < 0 then -1 else loop nxt
    | otherwise = k

vPrimary :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vPrimary s n d allowCond i
  | d >= maxDepth || i >= n = -1
  | otherwise = case S.tokenTag s i of
      t | t == 1 || t == 10 ->
        case S.tokenText s i of
          "readonly" -> vPrimary s n (d + 1) false (i + 1)
          "unique" | isIdentTok s n (i + 1) "symbol" -> vArrays s n d (i + 2)
          "keyof" -> vPrimary s n (d + 1) false (i + 1)
          "infer" | isId s n (i + 1) ->
            let after = i + 2
            in if isIdentTok s n after "extends" then
                 let bound = vUnion s n (d + 1) false (after + 1)
                 in if bound < 0 then -1
                    else if allowCond && isP s n bound "?" then vArrays s n d after
                    else vArrays s n d bound
               else vArrays s n d after
          "import" | isP s n (i + 1) "(" || isP s n (i + 1) "." -> vImportType s n d false i
          "typeof" ->
            if isIdentTok s n (i + 1) "import" then vImportType s n d true (i + 1)
            else if not (isId s n (i + 1)) then -1
            else
              let q = vQualName s n (i + 2)
                  afterArgs = if q >= 0 && isP s n q "<" && not (S.hasLineBreak s q) then vTypeArgs s n d (q + 1) else q
              in if afterArgs < 0 then -1 else vArrays s n d afterArgs
          "abstract" | isIdentTok s n (i + 1) "new" -> vCtorType s n d (i + 2)
          "new" | isP s n (i + 1) "(" || isP s n (i + 1) "<" -> vCtorType s n d (i + 1)
          "true" -> vArrays s n d (i + 1)
          "false" -> vArrays s n d (i + 1)
          "null" -> vArrays s n d (i + 1)
          "void" -> vArrays s n d (i + 1)
          "this" -> vArrays s n d (i + 1)
          _ ->
            let q = vQualName s n (i + 1)
                afterArgs = if q >= 0 && isP s n q "<" then vTypeArgs s n d (q + 1) else q
            in if afterArgs < 0 then -1 else vArrays s n d afterArgs
      6 ->
        if S.end s i - S.start s i /= 1 then -1
        else case S.unitAt s (S.start s i) of
          '{' ->
            let obj = vObjectType s n (d + 1) (i + 1)
            in if obj < 0 then -1 else vArrays s n d obj
          '(' -> vParenOrFn s n d i
          '[' ->
            let tup = vTuple s n (d + 1) (i + 1)
            in if tup < 0 then -1 else vArrays s n d tup
          '<' -> vFnType s n d i
          '-' | i + 1 < n && S.tokenTag s (i + 1) == 2 -> vArrays s n d (i + 2)
          _ -> -1
      2 -> vArrays s n d (i + 1)
      3 -> vArrays s n d (i + 1)
      4 -> vArrays s n d (i + 1)
      7 ->
        let tpl = vTemplateType s n (d + 1) (i + 1)
        in if tpl < 0 then -1 else vArrays s n d tpl
      _ -> -1

vCtorType :: S.Stream -> Int -> Int -> Int -> Int
vCtorType s n d i =
  let afterTp = vTypeParams s n d i
  in if afterTp < 0 then -1
     else
       let afterPs = vParams s n d false afterTp
       in if afterPs < 0 || not (isPunctTok s n afterPs "=>") then -1
          else vType s n (d + 1) false (afterPs + 1)

vFnType :: S.Stream -> Int -> Int -> Int -> Int
vFnType s n d i =
  let afterTp = vTypeParams s n d i
  in if afterTp < 0 then -1
     else
       let afterPs = vParams s n d false afterTp
       in if afterPs < 0 || not (isPunctTok s n afterPs "=>") then -1
          else vReturnType s n (d + 1) (afterPs + 1)

vParenOrFn :: S.Stream -> Int -> Int -> Int -> Int
vParenOrFn s n d i =
  let n1 = i + 1
  in if isP s n n1 "{" || isP s n n1 "[" || isParamMod s n n1 then
       let afterPs = vParams s n d false i
       in if afterPs >= 0 && isPunctTok s n afterPs "=>" then
            vReturnType s n (d + 1) (afterPs + 1)
          else
            let inner = vType s n (d + 1) false n1
            in if inner < 0 || not (isP s n inner ")") then -1
               else vArrays s n d (inner + 1)
     else if isP s n n1 ")" || isPunctTok s n n1 "..." ||
         (isId s n n1 && (isP s n (n1 + 1) ":" || isP s n (n1 + 1) "?" || isP s n (n1 + 1) ","
           || (isP s n (n1 + 1) ")" && isPunctTok s n (n1 + 2) "=>"))) then
       vFnType s n d i
     else
       let inner = vType s n (d + 1) false n1
       in if inner < 0 || not (isP s n inner ")") then -1
          else vArrays s n d (inner + 1)

vImportType :: S.Stream -> Int -> Int -> Boolean -> Int -> Int
vImportType s n d isQuery i
  | not (isP s n (i + 1) "(") = -1
  | i + 3 >= n || S.tokenTag s (i + 2) /= 3 || not (isP s n (i + 3) ")") = -1
  | otherwise =
      let after = i + 4
          q = if isP s n after "." then
                if isId s n (after + 1) then vQualName s n (after + 2) else -1
              else after
      in if q < 0 then -1
         else
           let afterArgs =
                 if isP s n q "<" && (not isQuery || not (S.hasLineBreak s q)) then
                   vTypeArgs s n d (q + 1)
                 else q
           in if afterArgs < 0 then -1 else vArrays s n d afterArgs

vTemplateType :: S.Stream -> Int -> Int -> Int -> Int
vTemplateType s n d start = loop start
  where
  loop k =
    let after = vType s n d false k
    in if after < 0 || after >= n then -1
       else case S.tokenTag s after of
         9 -> after + 1
         8 -> loop (after + 1)
         _ -> -1

vTuple :: S.Stream -> Int -> Int -> Int -> Int
vTuple s n d start = loop start
  where
  loop k
    | k >= n = -1
    | isP s n k "]" = k + 1
    | otherwise =
        let k1 = if isPunctTok s n k "..." then k + 1 else k
            isLabel = isId s n k1 && (isP s n (k1 + 1) ":" || (isP s n (k1 + 1) "?" && isP s n (k1 + 2) ":"))
            valStart = if isLabel then (if isP s n (k1 + 1) "?" then k1 + 3 else k1 + 2) else k1
            afterTy = vType s n d true valStart
        in if afterTy < 0 then -1
           else
             let afterOpt = if isP s n afterTy "?" then afterTy + 1 else afterTy
             in if isP s n afterOpt "," then loop (afterOpt + 1)
                else if isP s n afterOpt "]" then afterOpt + 1
                else -1

vArrays :: S.Stream -> Int -> Int -> Int -> Int
vArrays s n d i
  | isP s n i "[" && not (S.hasLineBreak s i) =
      if isP s n (i + 1) "]" then vArrays s n d (i + 2)
      else
        let key = vType s n (d + 1) false (i + 1)
        in if key < 0 || not (isP s n key "]") then -1
           else vArrays s n d (key + 1)
  | otherwise = i

isIndexParamStart :: S.Stream -> Int -> Int -> Boolean
isIndexParamStart s n i =
  isId s n i && isP s n (i + 1) ":"

vIndexSig :: S.Stream -> Int -> Int -> Int -> Int
vIndexSig s n d i
  | not (isId s n i) || not (isP s n (i + 1) ":") = -1
  | otherwise =
      let afterKey = vType s n d false (i + 2)
      in if afterKey < 0 || not (isP s n afterKey "]") then -1
         else
           let a = afterKey + 1
           in if isP s n a ":" then vType s n d false (a + 1) else a

vComputedKey :: S.Stream -> Int -> Int -> Int -> Int
vComputedKey s n _ i
  | i >= n = -1
  | otherwise = case S.tokenTag s i of
      2 -> if isP s n (i + 1) "]" then i + 2 else -1
      3 -> if isP s n (i + 1) "]" then i + 2 else -1
      4 -> if isP s n (i + 1) "]" then i + 2 else -1
      6 | isP s n i "-" && i + 1 < n && S.tokenTag s (i + 1) == 2 && isP s n (i + 2) "]" -> i + 3
      1 ->
        let q = vQualName s n (i + 1)
        in if q >= 0 && isP s n q "]" then q + 1 else -1
      _ -> -1

vObjectType :: S.Stream -> Int -> Int -> Int -> Int
vObjectType s n d i =
  let k0 =
        if (isP s n i "+" || isP s n i "-") && isIdentTok s n (i + 1) "readonly" then i + 2
        else if isIdentTok s n i "readonly" then i + 1
        else i
  in if isP s n k0 "[" && isId s n (k0 + 1) && isIdentTok s n (k0 + 2) "in" then
       let keys = vType s n d false (k0 + 3)
       in if keys < 0 then -1
          else
            let afterAs = if isIdentTok s n keys "as" then vType s n d false (keys + 1) else keys
            in if afterAs < 0 || not (isP s n afterAs "]") then -1
               else
                 let m1 = afterAs + 1
                     m2 =
                       if (isP s n m1 "+" || isP s n m1 "-") && isP s n (m1 + 1) "?" then m1 + 2
                       else if isP s n m1 "?" then m1 + 1
                       else m1
                     afterVal = if isP s n m2 ":" then vType s n d false (m2 + 1) else m2
                 in if afterVal < 0 then -1
                    else
                      let afterSemi = if isP s n afterVal ";" then afterVal + 1 else afterVal
                      in if isP s n afterSemi "}" then afterSemi + 1 else -1
     else vObjectMembers s n d i

vObjectMembers :: S.Stream -> Int -> Int -> Int -> Int
vObjectMembers s n d start = loop start
  where
  loop k
    | k >= n = -1
    | isP s n k "}" = k + 1
    | isP s n k ";" = loop (k + 1)
    | isP s n k "(" || isP s n k "<" =
        let nextK = vCallOrMethod k
        in if nextK < 0 then -1 else loop nextK
    | isIdentTok s n k "new" && (isP s n (k + 1) "(" || isP s n (k + 1) "<") =
        let nextK = vCallOrMethod (k + 1)
        in if nextK < 0 then -1 else loop nextK
    | isP s n k "[" =
        if isIndexParamStart s n (k + 1) then
          let afterIdx = vIndexSig s n d (k + 1)
          in if afterIdx < 0 then -1
             else
               let nextK = eatMemberSep s n afterIdx
               in if nextK < 0 then -1 else loop nextK
        else
          let afterKey = vComputedKey s n d (k + 1)
          in if afterKey < 0 then -1
             else
               let nextK = vPropOrMethod afterKey
               in if nextK < 0 then -1 else loop nextK
    | isId s n k =
        let w = S.tokenText s k
            nxt = k + 1
            nt = if nxt < n then S.tokenTag s nxt else 0
            hasFollow = not (S.hasLineBreak s nxt) && (nt == 1 || nt == 10 || nt == 2 || nt == 3 || (nt == 6 && isP s n nxt "["))
        in if isObjStmtKw s k && not (isP s n nxt ":" || isP s n nxt "?" || isP s n nxt "(" || isP s n nxt "<" || isP s n nxt ";" || isP s n nxt "," || isP s n nxt "}") then
             -1
           else if w == "readonly" && hasFollow then
             if isP s n nxt "[" then
               if isIndexParamStart s n (nxt + 1) then
                 let afterIdx = vIndexSig s n d (nxt + 1)
                 in if afterIdx < 0 then -1
                    else
                      let nextK = eatMemberSep s n afterIdx
                      in if nextK < 0 then -1 else loop nextK
               else
                 let afterKey = vComputedKey s n d (nxt + 1)
                 in if afterKey < 0 then -1
                    else
                      let nextK = vPropOrMethod afterKey
                      in if nextK < 0 then -1 else loop nextK
             else
               let nextK = vPropOrMethod (nxt + 1)
               in if nextK < 0 then -1 else loop nextK
           else if (w == "get" || w == "set") && not (S.hasLineBreak s nxt) then
             if isP s n nxt "[" then
               let afterKey = vComputedKey s n d (nxt + 1)
               in if afterKey >= 0 && isP s n afterKey "(" then
                    let nextK = vAccessorBody afterKey
                    in if nextK < 0 then -1 else loop nextK
                  else -1
             else if (nt == 1 || nt == 10 || nt == 2 || nt == 3) && isP s n (nxt + 1) "(" then
               let nextK = vAccessorBody (nxt + 1)
               in if nextK < 0 then -1 else loop nextK
             else
               let nextK = vPropOrMethod nxt
               in if nextK < 0 then -1 else loop nextK
           else
             let nextK = vPropOrMethod nxt
             in if nextK < 0 then -1 else loop nextK
    | S.tokenTag s k == 2 || S.tokenTag s k == 3 =
        let nextK = vPropOrMethod (k + 1)
        in if nextK < 0 then -1 else loop nextK
    | otherwise = -1

  vAccessorBody parenIdx =
    let afterPs = vParams s n d false parenIdx
    in if afterPs < 0 then -1
       else
         let afterRet = if isP s n afterPs ":" then vReturnType s n d (afterPs + 1) else afterPs
         in if afterRet < 0 || isP s n afterRet "{" then -1
            else eatMemberSep s n afterRet

  vCallOrMethod k =
    let afterTp = vTypeParams s n d k
    in if afterTp < 0 then -1
       else
         let afterPs = vParams s n d false afterTp
         in if afterPs < 0 then -1
            else
              let afterRet = if isP s n afterPs ":" then vReturnType s n d (afterPs + 1) else afterPs
              in if afterRet < 0 then -1
                 else eatMemberSep s n afterRet

  vPropOrMethod afterKey =
    let a = if isP s n afterKey "?" then afterKey + 1 else afterKey
    in if isP s n a "(" || isP s n a "<" then vCallOrMethod a
       else if isP s n a ":" then
         let afterTy = vType s n d false (a + 1)
         in if afterTy < 0 || isP s n afterTy "=" then -1
            else eatMemberSep s n afterTy
       else eatMemberSep s n a
