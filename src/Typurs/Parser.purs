module Typurs.Parser (parse, parseWithEnums, parseRange, initialDeclCursor, parseRangeInto) where

import Prelude
import Data.Array as A
import Data.Either (Either(..))
import Data.Tuple (Tuple(..))
import Data.Set as Set
import Data.Foldable (any, foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.Map as Map
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll)
import Data.String.CodeUnits as CU
import Typurs.ExportNames as Exposed
import Typurs.Literal (bigInt, unquote)
import Typurs.Parser.EnumConstant (operator, afterOperator, decimal, literal, parseNumber)
import Typurs.Parser.Class (classDecl, classExpression, construct, ambientInitializer, interfaceBases, elementKey)
import Typurs.Parser.Enum (enumDecl)
import Typurs.Parser.Cursor
import Typurs.Parser.Names as Names
import Typurs.Parser.Iteration as Iteration
import Typurs.Parser.Nullish (coalescing, literalComparison)
import Typurs.Parser.Modules (defaultClause, deferError, recoverModuleExpression, exportAssignment, exportList, globalExport, importDecl, namespaceDecl)
import Typurs.Parser.Types
import Typurs.Scanner as S
import Typurs.Pattern (bindings)
import Typurs.Syntax (Decorator, Condition, CatchClause, TypeArg, TypeParam, Type(..), Expr(..), Stmt(..), Property, Param)

parse :: Boolean -> Boolean -> Boolean -> Boolean -> S.Stream -> Parsed (Array Stmt)
parse = parseWithEnums Map.empty

-- Parse a half-open token range [lo, hi) of a declaration file in isolation.
-- Used to parse large declaration files across parallel chunks.
parseRange :: Boolean -> Boolean -> Boolean -> Boolean -> Int -> Int -> S.Stream -> Parsed (Array Stmt)
parseRange keep declarationFile reservedAngles allowDefer lo hi s =
  let start = case initial signatureInitializer keep declarationFile reservedAngles allowDefer s of
        Cursor input _ d emit f h -> Cursor input lo d emit f h
  in statementListRange hi false false Nothing [] start

initialDeclCursor :: Boolean -> Boolean -> S.Stream -> Cursor
initialDeclCursor reservedAngles allowDefer s =
  initial signatureInitializer false true reservedAngles allowDefer s

parseRangeInto :: Int -> Int -> Cursor -> Parsed (Array Stmt)
parseRangeInto lo hi cur =
  let start = case cur of
        Cursor input _ d emit f h -> Cursor input lo d emit f h
  in statementListRange hi false false Nothing [] start

-- Retry a qualified enum initializer after its imports have
-- been bound. A negative scope identifies the imported constants.
parseWithEnums :: Map.Map (Tuple Int String) EnumGroup -> Boolean -> Boolean -> Boolean -> Boolean -> S.Stream -> Parsed (Array Stmt)
parseWithEnums groups keep declarationFile reservedAngles allowDefer s =
  let start = initial signatureInitializer keep declarationFile reservedAngles allowDefer s
      seeded = case start of
        Cursor input i d emit f h | not (Map.isEmpty groups) -> Cursor input i d emit f (h { cold = h.cold { enumGroups = groups } })
        _ -> start
      result = statements false false seeded
  -- A cached tree already contains the folded constants. The lookup
  -- table is needed only while reading subsequent declarations.
  in case result.rest of
    Cursor stream' i d emit _ h | not (Map.isEmpty h.cold.enumGroups && List.null h.cold.issues) ->
      -- Enum name recovery is for binding only. Restore the first fatal
      -- diagnostic before the tree can be cached or sent to the emitter.
      let first acc issue = if issue.code == 90001 then issue else acc
          fatal = foldl first h.problem h.cold.issues
      in result { rest = Cursor stream' i d emit (fatal.code /= 0) (h { cold = h.cold { enumGroups = Map.empty }, problem = fatal }) }
    _ -> result

-- Even under noCheck an initializer in a type member must parse as
-- an assignment expression. Keep its syntax diagnostics, but discard
-- imports and edits from this erased part of the declaration.
signatureInitializer :: Cursor -> Cursor
signatureInitializer (Cursor s i d keep f h) =
  case (expression (Cursor s i d false f h)).rest of
    Cursor _ end _ _ f' result -> Cursor s end d keep f'
      (h { problem = result.problem, cold = h.cold { recovery = result.cold.recovery, syntaxErrors = result.cold.syntaxErrors } })

-- Binding powers. Assignment and exponentiation associate to the right.
precedence :: String -> Int
precedence op = case op of
  "=" -> 1
  "+=" -> 1
  "-=" -> 1
  "*=" -> 1
  "/=" -> 1
  "%=" -> 1
  "**=" -> 1
  "&=" -> 1
  "|=" -> 1
  "^=" -> 1
  "<<=" -> 1
  ">>=" -> 1
  ">>>=" -> 1
  "&&=" -> 1
  "||=" -> 1
  "??=" -> 1
  "?" -> 2
  "??" -> 3
  "||" -> 3
  "&&" -> 4
  "|" -> 5
  "^" -> 6
  "&" -> 7
  "===" -> 8
  "!==" -> 8
  "==" -> 8
  "!=" -> 8
  "<" -> 9
  ">" -> 9
  "in" -> 9
  "instanceof" -> 9
  "<=" -> 9
  ">=" -> 9
  "as" -> 9
  "satisfies" -> 9
  "<<" -> 10
  ">>" -> 10
  ">>>" -> 10
  "+" -> 11
  "-" -> 11
  "*" -> 12
  "/" -> 12
  "%" -> 12
  "**" -> 13
  _ -> 0

expression :: Cursor -> Parsed Expr
expression c = binary 1 c

binary :: Int -> Cursor -> Parsed Expr
binary limit c = binaryWith true limit c

binaryWith :: Boolean -> Int -> Cursor -> Parsed Expr
binaryWith allowIn limit c
  | failed c = done (Missing (index c)) c
  | (tag c == 1 || tag c == 10) && at "yield" c && ((history c).allowYield || not (lineBreak (next c)) &&
      (let nt = tag (next c) in nt == 1 || nt == 10 || nt == 2 || nt == 3 || nt == 4 || nt == 7)) =
      if limit > 1 then done (Missing (index c)) (problem 1109 "Expression expected." c)
      else leave (yieldExpression (enter (keywordAt c)))
  | otherwise = leave (operators allowIn (index c) limit (prefix (enter c)))

-- Yield has assignment precedence. A line terminator ends the expression
-- before either an operand or a delegation star.
yieldExpression :: Cursor -> Parsed Expr
yieldExpression c =
  let a = next c
      bare = lineBreak a || eof a || A.elem (token a) [";", "}", ")", "]", ",", ":"]
      delegate = not bare && token a == "*"
      value = if bare then done (Missing (index c)) a else expression (if delegate then next a else a)
  in done (Unary (index c) (if delegate then "yield*" else "yield") value.node) value.rest

operators :: Boolean -> Int -> Int -> Parsed Expr -> Parsed Expr
operators allowIn start limit lhs = case unit of
  _
    | failed c || power < limit || not allowIn && op == "in" -> lhs
    | Arrow at _ _ _ spec _ <- lhs.node, at == start && not spec.dynamicThis -> lhs
    | Binary at _ prev _ _ <- lhs.node, at == start && precedence prev == 1 && power > 1 -> lhs
    | op == "**", Unary at prefixOp _ <- lhs.node, at == start
    , A.elem prefixOp ["+", "-", "!", "~", "typeof", "void", "await", "delete"] ->
        let message = "A unary expression with the '" <> prefixOp <> "' operator is not allowed in the left-hand side of an exponentiation expression. Consider enclosing the expression in parentheses."
        in done lhs.node (case c of
          Cursor tokens _ depth keep f h -> problem 17006 message (Cursor tokens start depth keep f h))
    | op == "?" ->
        let yes = expression (next c)
            no = binaryWith allowIn 1 (expect ":" yes.rest)
        in done (Conditional start lhs.node yes.node no.node) no.rest
    | op == "as" || op == "satisfies" ->
        if lineBreak c then lhs
        else
          let t = parseType (next (keywordAt c))
              node = if op == "as" then Cast start lhs.node t.node else Satisfies (index c) lhs.node t.node
              after = erase c t.rest
              -- An erased assertion cannot change which binary operator binds first.
              -- A parenthesized operand has a different start, so it remains grouped.
              unwrapped = case _ of
                Cast _ inner _ -> unwrapped inner
                Satisfies _ inner _ -> unwrapped inner
                Binary at _ before _ _ | at == start -> precedence before
                _ -> 14
              following = operator after
              prior = unwrapped lhs.node
              changed = precedence following > prior || following == "**" && prior == 13
              delimiter = case S.lexeme (stream c) (start - 1) of
                "=" -> ","
                "(" -> ")"
                _ -> ";"
              checked = if changed then issue 1005 ("'" <> delimiter <> "' expected.") after else after
          in operators allowIn start limit (done node checked)
    | otherwise ->
        let operand
              | op == "in" || op == "instanceof" = next (keywordAt c)
              | otherwise = afterOperator op c
            rhs = binaryWith allowIn (if power == 1 || op == "**" then power else power + 1) operand
            unwrapParens count cur
              | token cur == "(" = unwrapParens (count + 1) (next cur)
              | otherwise = { count, cur }
            checked
              | op == "instanceof" =
                  let unwrapped = unwrapParens 0 operand
                      inst = (history rhs.rest).cold.instantiation
                  in if inst.start == index unwrapped.cur && inst.end == index rhs.rest - unwrapped.count
                     then issueAt (index unwrapped.cur) 2848 "The right-hand side of an 'instanceof' expression must not be an instantiation expression." rhs.rest
                     else rhs.rest
              | op == "??" || op == "||" || op == "&&" = coalescing start (index c) op lhs.node rhs.node rhs.rest
              | op == "==" || op == "===" || op == "!=" || op == "!==" =
                  literalComparison start (index c + 1) op lhs.node rhs.node rhs.rest
              | otherwise = rhs.rest
        in operators allowIn start limit (done (Binary start (index operand) op lhs.node rhs.node) checked)
  where
  c = lhs.rest
  op = operator c
  power = precedence op

prefix :: Cursor -> Parsed Expr
prefix c
  | failed c = done (Missing (index c)) c
  | otherwise =
      let t = tag c
      in if t == 1 || t == 10 then
           let op = token c
           in case op of
             "new" -> postfix (index c) (construct argument atom taggedTemplate (keywordAt c))
             "await"
               | not (history c).allowAwait &&
                   (lineBreak (next c) || not (let nt = tag (next c) in nt == 1 || nt == 10 || nt == 2 || nt == 3 || nt == 4 || nt == 7)) ->
                   postfix (index c) (atomIdent op c c)
               | otherwise ->
                   let operand = binary 14 (next (keywordAt c))
                   in done (Unary (index c) op operand.node) operand.rest
             "typeof" ->
               let operand = binary 14 (next (keywordAt c))
               in done (Unary (index c) op operand.node) operand.rest
             "void" ->
               let operand = binary 14 (next (keywordAt c))
               in done (Unary (index c) op operand.node) operand.rest
             "delete" ->
               let operand = binary 14 (next (keywordAt c))
               in done (Unary (index c) op operand.node) operand.rest
             "async" | not (lineBreak (next c)) && not (peekAt "=>" c) ->
               let head = next c
                   ht = tag head
               in if (ht == 1 || ht == 10) && at "function" head then
                    postfix (index c) (functionExpression true (index c) (next head))
                  else if (ht == 1 || ht == 10) && peekAt "=>" head then
                    arrowBody true (index c) [] [singleParam head] TInfer 0 (next (Names.binding head))
                  else if ht == 6 && (at "(" head || at "<" head) then
                    let arrow = signatureHead true head
                    in if not (failed arrow.rest) && sameSyntaxErrors head arrow.rest && at "=>" arrow.rest then
                         arrowBody true (index c) arrow.node.generics arrow.node.params arrow.node.result arrow.node.returnAt (next arrow.rest)
                       else postfix (index c) (atomIdent op c c)
                  else postfix (index c) (atomIdent op c c)
             _ | peekAt "=>" c ->
               arrowBody false (index c) [] [singleParam c] TInfer 0 (next (Names.binding c))
             _ -> postfix (index c) (atomIdent op c c)
         else if t == 6 then
           let op = token c
           in case op of
             "++" -> prefixUpdate op c
             "--" -> prefixUpdate op c
             "!" -> let operand = binary 14 (next (keywordAt c)) in done (Unary (index c) op operand.node) operand.rest
             "-" -> let operand = binary 14 (next (keywordAt c)) in done (Unary (index c) op operand.node) operand.rest
             "+" -> let operand = binary 14 (next (keywordAt c)) in done (Unary (index c) op operand.node) operand.rest
             "~" -> let operand = binary 14 (next (keywordAt c)) in done (Unary (index c) op operand.node) operand.rest
             "(" -> prefixParenOrAngle op c
             "<" -> prefixParenOrAngle op c
             _ -> postfix (index c) (atomPunct op c c)
         else postfix (index c) (atom c)
  where
  prefixUpdate op cur =
    let pk = peek cur
    in if A.elem pk ["delete", "void", "typeof", "++", "--", "~", "+", "-"]
          || pk == "await" && (history cur).allowAwait
       then binary 14 (syntaxError 1109 "Expression expected." (next cur))
       else let operand = binary 14 (next (keywordAt cur)) in done (Unary (index cur) op operand.node) operand.rest
  prefixParenOrAngle op cur =
    let arrow = signatureHead true cur
    in if not (failed arrow.rest) && sameSyntaxErrors cur arrow.rest && at "=>" arrow.rest then
         arrowBody false (index cur) arrow.node.generics arrow.node.params arrow.node.result arrow.node.returnAt (next arrow.rest)
       else if op == "(" && (history arrow.rest).problem.code == 1110 && at "=>" arrow.rest &&
               (history arrow.rest).problem.at < index arrow.rest then
         done (Missing (index cur)) arrow.rest
       else if op == "(" && (history arrow.rest).problem.code == 1005 && at "=>" arrow.rest &&
               A.any (\p -> case p.ty of
                 TInfer -> false
                 _ -> true) arrow.node.params then
         let cleared = case arrow.rest of
               Cursor s i d keep _ h -> Cursor s i d keep false (h { problem = { at: 0, site: -1, code: 0, message: "" } })
             comma = syntaxError 1005 "',' expected." cleared
             afterArrow = next comma
             skipped = if at "{" afterArrow then (functionBody false false (functionStatements arrow.node.params) (next afterArrow)).rest else afterArrow
             closed = if at ")" skipped then next skipped else syntaxError 1005 "')' expected." skipped
         in done (Missing (index cur)) closed
       else if op == "(" && peekAt ")" cur && not (failed arrow.rest) &&
               (arrow.node.returnAt /= 0 || at "{" arrow.rest) then
         let missing = syntaxError 1005 "'=>' expected." arrow.rest
         in if at "{" missing then
              arrowBody false (index cur) [] [] arrow.node.result arrow.node.returnAt missing
            else done (Missing (index cur)) missing
       else if op == "(" && peekAt ")" cur then
         postfix (index cur) (done (Missing (index cur)) (next (syntaxError 1109 "Expression expected." (next cur))))
       else if op == "<" then
         let asserted = parseType (next cur)
             value = if (history cur).cfg.reservedAngles then
               issueAt (index cur) 7059 (reservedMessage <> "Use an `as` expression instead.") (expect ">" asserted.rest)
               else expect ">" asserted.rest
             expressionContext = index cur > 0 &&
               A.elem (S.lexeme (stream cur) (index cur - 1)) ["=", "(", "[", ",", "?"]
             group = not expressionContext && case token value of
               "{" -> true
               "function" -> true
               "class" -> true
               "async" | peekAt "function" value -> true
               _ -> lineBreak value
             start = replaceSpan cur value (if group then "(" else "")
             operand = binary 14 start
             after = if group then closeGroup operand.rest else operand.rest
             site = case asserted.node of
               TNamed _ "const" [] -> index asserted.rest + 1
               _ -> index cur
         in done (Cast site operand.node asserted.node) after
       else
         let inside = Iteration.sequenceExpr expression (next cur)
             grouped = case inside.node of
               Chain _ _ value -> Chain (index cur) true value
               other -> other
             closed = case inside.node of
               Arrow _ _ _ _ spec _ | not spec.dynamicThis && not (failed inside.rest) && not (at ")" inside.rest) && precedence (operator inside.rest) > 0 ->
                 syntaxError 1005 "')' expected." inside.rest
               _ -> expect ")" inside.rest
         in postfix (index cur) (done grouped (assertionGroup cur inside.node closed))
  sameSyntaxErrors before after = case (history before).cold.syntaxErrors, (history after).cold.syntaxErrors of
    Nil, Nil -> true
    Cons a _, Cons b _ -> a.at == b.at && a.code == b.code
    _, _ -> false

-- Erasing a type assertion often leaves a redundant grouping. Restrict
-- removal to expression contexts where the operand is already atomic.
-- Chains, operators and arrow functions can change their meaning.
assertionGroup :: Cursor -> Expr -> Cursor -> Cursor
assertionGroup (Cursor s i _ true _ _) expr end@(Cursor _ j depth true false h) =
  if j > i + 2 && asserted expr && (bareName || (i > 0 && context)) then
      -- Erasure must leave a token boundary in 'typeof(x as T)'
      -- and 'extends(Base as Constructor)', even without trivia.
      let space = keyword && S.end s (i - 1) == S.start s i
          open = { lo: S.start s i, hi: S.end s i, text: if space then " " else "" }
          close = { lo: S.start s (j - 1), hi: S.end s (j - 1), text: "" }
          insert acc (Cons e es) | e.lo >= open.hi = insert (Cons e acc) es
          insert acc edits = foldl (flip Cons) (Cons open edits) acc
      in Cursor s j depth true false (h { edits = Cons close (insert Nil h.edits) })
    else end
  where
  previous = if i == 0 then "" else S.lexeme s (i - 1)
  following = S.lexeme s j
  -- At a statement boundary, an asserted identifier can stand alone
  -- or start a member access. Keep the two edits token-local so that
  -- comments between the parentheses and the operand survive erasure.
  bareName =
    (i == 0 || previous == ";" || previous == "{") &&
    A.elem following [";", ".", "?.", "["] &&
    case expr of
      Cast _ (Identifier _ _) _ -> true
      Satisfies _ (Identifier _ _) _ -> true
      _ -> false
  sameLine k
    | k >= j = true
    | S.hasLineBreak s k = false
    | otherwise = sameLine (k + 1)
  keyword = A.elem previous ["extends", "typeof", "void", "delete"]
  -- Inner parentheses around an assertion may already have been
  -- erased. Inspect the expression to identify a receiver at the start
  -- of a statement, even through nested assertions or property reads.
  receiver = case _ of
    Identifier _ name -> name == "this" || name == "super"
    Cast _ x _ -> receiver x
    Satisfies _ x _ -> receiver x
    Member _ base _ -> receiver base
    Index _ base _ -> receiver base
    Call _ base _ _ -> receiver base
    _ -> false
  context =
    (keyword || A.elem previous ["=", "(", "[", ",", "?", ":", "=>", "==", "!=", "===", "!==", "+"] ||
     A.elem previous ["{", ";"] && receiver expr ||
     previous == "return" && S.end s (i - 1) < S.start s i && sameLine i) &&
    (not (A.elem following ["in", "instanceof", "of"]) || S.end s (j - 1) < S.start s j)
  asserted (Cast _ x _) = atomic x
  asserted (Satisfies _ x _) = atomic x
  asserted _ = false
  atomic = case _ of
    Cast _ x _ -> atomic x
    Satisfies _ x _ -> atomic x
    Identifier _ _ -> true
    Arrow _ _ _ _ signature _ -> signature.dynamicThis
    -- Erasing a cast may expose the opening brace of an object literal.
    -- Keep grouping in an arrow body and after a possible statement label.
    -- A nested group only protects the literal if it survived erasure.
    ObjectLit at _ ->
      (previous /= "=>" && previous /= ":" && previous /= "{" && previous /= ";") ||
      (at > i + 1 && S.lexeme s (at - 1) == "(" &&
        not (any (\e -> e.lo == S.start s (at - 1) && e.text == "") h.edits))
    Literal _ _ TNumber -> following /= "."
    Literal _ _ _ -> true
    Member _ base _ -> atomic base
    Index _ base _ -> atomic base
    Call _ base _ _ -> atomic base
    New _ _ _ _ -> A.elem following ["", ";", ",", ")", "]", "}"]
    _ -> false
assertionGroup _ _ end = end

-- Append at the end of the last operand token, before trailing comments.
-- At this point all inner erasures are already in descending source order.
closeGroup :: Cursor -> Cursor
closeGroup (Cursor s i d true false h) | i > 0 =
  let pos = S.end s (i - 1)
  in Cursor s i d true false (h { edits = Cons { lo: pos, hi: pos, text: ")" } h.edits })
closeGroup c = c

singleParam :: Cursor -> Param
singleParam c = { pattern: Nothing, at: index c, name: token c, ty: TInfer, optional: false, rest: false }

-- An unambiguous module extension reserves the JSX-like forms of
-- assertions and generic arrows. Only a successful arrow parse keeps
-- these diagnostics, which are suppressed by --noCheck.
reservedMessage :: String
reservedMessage = "This syntax is reserved in files with the .mts or .cts extension. "

signatureHead :: Boolean -> Cursor -> Parsed { generics :: Array TypeParam, params :: Array Param, result :: Type, returnAt :: Int }
signatureHead arrow c =
  let generics = typeParameters c
      checked = case generics.node of
        [{ constraint: TInfer }] | arrow && (history c).cfg.reservedAngles &&
          S.lexeme (stream c) (index generics.rest - 2) /= "," ->
            issueAt (index c + 1) 7060 (reservedMessage <> "Add a trailing comma or explicit constraint.") generics.rest
        _ -> generics.rest
      ps = parametersWith expression (erase c checked)
      result = returnAnnotation ps.node ps.rest
  in done { generics: generics.node, params: ps.node, result: result.node, returnAt: returnToken ps.rest } result.rest

returnToken :: Cursor -> Int
returnToken c = if token c == ":" then (index c) + 1 else 0

arrowBody :: Boolean -> Int -> Array TypeParam -> Array Param -> Type -> Int -> Cursor -> Parsed Expr
arrowBody async at generics ps result returnAt c
  | token c == "{" =
      let block = functionBody async false (functionStatements ps) (next c)
      in done (Arrow at generics ps result { at: returnAt, async, generator: false, declaration: false, dynamicThis: false, ownsNewTarget: false, concise: false, self: Nothing } block.node) block.rest
  | otherwise =
      let body = functionBody async false expression c
      in done (Arrow at generics ps result { at: returnAt, async, generator: false, declaration: false, dynamicThis: false, ownsNewTarget: false, concise: true, self: Nothing } [Return (index c) body.node]) body.rest

atom :: Cursor -> Parsed Expr
atom original =
  let skipBad cur = if tag cur == 11 then skipBad (next cur) else cur
      c0 = skipBad original
  in case tag c0 of
    1 -> atomIdent (token c0) original c0
    10 -> atomIdent (token c0) original c0
    2 ->
      let tok = token c0
      in if CU.takeRight 1 tok == "n" then done (Literal (index c0) (bigInt tok) TBigInt) (next c0)
         else done (Literal (index c0) tok TNumber) (next c0)
    3 -> done (Literal (index c0) (token c0) TString) (next c0)
    4 -> done (Literal (index c0) (token c0) TString) (nextChunk c0)
    7 -> template false c0
    5 -> done (Literal (index c0) (token c0) (TNamed (index c0) "RegExp" [])) (next c0)
    6 -> atomPunct (token c0) original c0
    _ ->
      if index c0 /= index original then done (Missing (index c0)) c0
      else done (Missing (index c0)) (problem 1109 "Expression expected." c0)

atomIdent :: String -> Cursor -> Cursor -> Parsed Expr
atomIdent tok original c0 =
  let c = if tag c0 == 10 && Names.keyword tok then keywordAt c0 else c0
  in case tok of
    "import"
      | peekAt "." c ->
          let key = next (next c)
              keyTok = token key
              after = name key
              callee = if at "?." after then next after else after
              called = at "(" callee || at "<" callee && at "(" (typeArguments callee).rest
              detail = "'" <> keyTok <> "' is not a valid meta-property for keyword 'import'. Did you mean 'meta'"
              invalid = done (Identifier (index c) "#invalidImport")
          in case after of
            Cursor s j depth keep f h | keyTok == "meta" ->
              done (Identifier (index c) "import.meta") (Cursor s j depth keep f (h { cold = h.cold { meta = Cons (index c) h.cold.meta } }))
            _ | keyTok == "defer" && called -> done (Identifier (index c) "import.defer") after
              | keyTok == "defer" -> invalid (issueAfter (index key) 1005 "'(' expected." after)
              | called -> invalid (issueAt (index key) 18061 (detail <> " or 'defer'?") after)
              | otherwise -> invalid (issueAt (index key) 17012 (detail <> "?") after)
      | not (peekAt "(" c) && not (peekAt "<" c) ->
          done (Missing (index c)) (problem 1109 "Expression expected." c)
      | otherwise -> done (Identifier (index c) tok) (Names.reference c)
    "class" -> classExpression functionStatements expression prefix decoratorList c
    "function" -> functionExpression false (index c) (next c)
    "super" ->
      let after = next c
          checked = if tag after == 6 then case token after of
            "(" -> after
            "." -> after
            "[" -> after
            "<" | not (failed (typeArguments after).rest) ->
              syntaxError 2754 "'super' may not use type arguments." after
            _ -> syntaxError 1034 "'super' must be followed by an argument list or member access." after
          else syntaxError 1034 "'super' must be followed by an argument list or member access." after
      in done (Identifier (index c) "super") checked
    "true" -> done (Literal (index c) tok TBoolean) (next c)
    "false" -> done (Literal (index c) tok TBoolean) (next c)
    "null" -> done (Literal (index c) tok TNull) (next c)
    "undefined" -> done (Literal (index c) tok TUndefined) (next c)
    "case" ->
      if index c0 /= index original then done (Missing (index c)) c
      else done (Missing (index c)) (syntaxError 1109 "Expression expected." c)
    "default" ->
      if index c0 /= index original then done (Missing (index c)) c
      else done (Missing (index c)) (syntaxError 1109 "Expression expected." c)
    _ | not (statementKeyword tok) -> done (Identifier (index c) tok) (Names.reference c)
    _ ->
      if index c0 /= index original then done (Missing (index c)) c
      else done (Missing (index c)) (syntaxError 1109 "Expression expected." c)

atomPunct :: String -> Cursor -> Cursor -> Parsed Expr
atomPunct tok original c0 = case tok of
  "@" ->
    let list = decoratorList c0
    in if failed list.rest then done (Missing (index c0)) list.rest
       else if not (at "class" list.rest) then done (Missing (index c0)) (afterDecorator 1109 "Expression expected." list.rest)
       else
         let parsed = classExpression functionStatements expression prefix decoratorList list.rest
         in case parsed.node of
           ClassExpr _ cls -> done (ClassExpr (index c0) (cls { decorators = list.node }))
             (rememberDecorator (index c0) false parsed.rest)
           _ -> parsed
  "{" ->
    let fields = objectProperties (next c0)
    in done (ObjectLit (index c0) fields.node) fields.rest
  "[" ->
    let elems = arrayElements (next c0)
    in done (ArrayLit (index c0) elems.node) elems.rest
  ";" ->
    if index c0 /= index original then done (Missing (index c0)) c0
    else done (Missing (index c0)) (syntaxError 1109 "Expression expected." c0)
  ")" ->
    if index c0 /= index original then done (Missing (index c0)) c0
    else done (Missing (index c0)) (problem 1109 "Expression expected." c0)
  "]" ->
    if index c0 /= index original then done (Missing (index c0)) c0
    else done (Missing (index c0)) (problem 1109 "Expression expected." c0)
  "}" ->
    if index c0 /= index original then done (Missing (index c0)) c0
    else done (Missing (index c0)) (problem 1109 "Expression expected." c0)
  "," ->
    if index c0 /= index original then done (Missing (index c0)) c0
    else done (Missing (index c0)) (problem 1109 "Expression expected." c0)
  _ -> done (Missing (index c0)) (problem 1109 "Expression expected." c0)

template :: Boolean -> Cursor -> Parsed Expr
template tagged start = loop [] [] (if tagged then Nothing else Just (chunk start 2)) (advance start)
  where
  advance = if tagged then next else nextChunk
  -- Preserve the source for emission. If every substitution is itself a
  -- string or numeric literal, comparisons can use the exact cooked value.
  chunk cur trim =
    let raw = CU.drop 1 (CU.dropRight trim (token cur))
        lf = replaceAll (Pattern "\r") (Replacement "\n") (replaceAll (Pattern "\r\n") (Replacement "\n") raw)
    in unquote ("`" <> lf <> "`")
  substitution = case _ of
    Literal _ value TString -> Just (unquote value)
    Template _ {literal: Just value} -> Just (unquote value)
    Literal _ value TNumber -> map decimal (parseNumber value)
    Unary _ "-" (Literal _ value TNumber) -> map (decimal <<< negate) (parseNumber value)
    _ -> Nothing
  loop acc tails cooked c =
    let expr
          | kind c == "templateMiddle" || kind c == "templateTail" =
              done (Missing (index c)) (syntaxError 1109 "Expression expected." c)
          | eof c, Cursor s i d keep f h <- c =
              -- The expression is missing at the end of the opening
              -- chunk. A distinct EOF after trivia also lacks the brace.
              let at = S.end s (i - 1)
                  err = { at, site: -1, code: 1109, message: "Expression expected." }
                  missing = Cursor s i d keep f (h { cold = h.cold { syntaxErrors = Cons err h.cold.syntaxErrors } })
              in done (Missing i) (if at == S.start s i then missing else syntaxError 1005 "'}' expected." missing)
          | otherwise = expression c
        more = A.snoc acc expr.node
        nextTails = A.snoc tails (token expr.rest)
        append trim = do
          prefixText <- cooked
          value <- substitution expr.node
          pure (prefixText <> value <> chunk expr.rest trim)
        templateValue cookedText = Template (index start)
          { head: token start, tails: nextTails, values: more, literal: map (literal <<< Text) cookedText }
    in case kind expr.rest of
      "templateTail" -> done (templateValue (append 1)) (advance expr.rest)
      "templateMiddle" | not (failed expr.rest) -> loop more nextTails (append 2) (advance expr.rest)
      _ -> done (templateValue Nothing) (problem 1005 "'}' expected." expr.rest)

functionExpression :: Boolean -> Int -> Cursor -> Parsed Expr
functionExpression async at c =
  let generator = token c == "*"
      start = eat "*" c
  -- Object method keys never introduce a lexical binding.
  in if kind start == "identifier" then
       methodExpression true async generator at (Just { at: index start, name: token start }) (Names.binding start)
     else methodExpression true async generator at Nothing start

methodExpression :: Boolean -> Boolean -> Boolean -> Int -> Maybe { at :: Int, name :: String } -> Cursor -> Parsed Expr
methodExpression ownsNewTarget async generator at self c =
  let signature = functionBody async generator (signatureHead false) c
      fn = signature.node
      body = functionBody async generator (functionStatements fn.params) (expect "{" signature.rest)
      spec = { at: fn.returnAt, async, generator, declaration: false, dynamicThis: true
             , ownsNewTarget: ownsNewTarget && (history body.rest).cold.lastNewTarget >= at, concise: false, self }
  in done (Arrow at fn.generics fn.params fn.result spec body.node) (endTargetScope c body.rest)

arrayElements :: Cursor -> Parsed (Array Expr)
arrayElements = loop []
  where
  skipBad cur = if kind cur == "invalid" then skipBad (next cur) else cur
  loop acc c0 =
    let c = skipBad c0
    in if failed c then done acc c
       else if at "]" c then done acc (next c)
       else if eof c then done acc (expect "]" c)
       else
         let p = element c
             more = A.snoc acc p.node
         in if at "," p.rest then loop more (next p.rest)
            else if kind p.rest == "invalid" && not (failed p.rest) then loop more (next p.rest)
            else if at ";" p.rest && not (failed p.rest) then done more (syntaxError 1005 "',' expected." p.rest)
            else done more (expect "]" p.rest)

element :: Cursor -> Parsed Expr
element c | at "," c = done (Missing (index c)) c
element c = argument c

argument :: Cursor -> Parsed Expr
argument c = case tag c of
  6 -> case token c of
    "..." ->
      let value = expression (next c)
      in done (Spread (index c) value.node) value.rest
    ";" -> done (Missing (index c)) (problem 1005 "')' expected." c)
    "," ->
      let missing = syntaxError 1135 "Argument expression expected." c
          checked = if eof (next c) then syntaxErrorAt (index c + 1) 1005 "')' expected." missing else missing
      in done (Missing (index c)) checked
    "}" -> done (Missing (index c)) (problem 1135 "Argument expression expected." c)
    "]" -> done (Missing (index c)) (problem 1135 "Argument expression expected." c)
    _ -> expression c
  1 | statementKeyword (token c) -> done (Missing (index c)) (problem 1135 "Argument expression expected." c)
  10 | statementKeyword (token c) -> done (Missing (index c)) (problem 1135 "Argument expression expected." c)
  _ -> expression c

-- Reserved words may still begin literals, unary operators and special
-- expressions. Property names after a dot are not expression starts.
statementKeyword :: String -> Boolean
statementKeyword word = Names.keyword word && not (A.elem word
  ["this", "super", "true", "false", "null", "new", "typeof", "void", "delete", "class", "function", "import"])

-- A same-line semicolon often separates two otherwise well-formed
-- properties. Keep collecting missing commas, then return a hard syntax
-- error so even noCheck cannot pass the broken object to the emitter.
objectProperties :: Cursor -> Parsed (Array Property)
objectProperties = loop [] []
  where
  loop acc missing c
    | failed c || eof c || token c == "}" =
        let end = if failed c then c else expect "}" c
        in case end of
          Cursor s i d keep f h | Just { head, tail } <- A.uncons missing ->
            let rest = if f then A.snoc tail h.problem <> h.cold.recovery else tail
            in done acc (Cursor s i d keep (head.code /= 0) (h { problem = head, cold = h.cold { recovery = rest } }))
          _ -> done acc end
    -- A stray comma leaves a hole in the property list. A template,
    -- however, can start a tagged expression on the recovered object.
    -- Leave it to the outer postfix parser, including any substitutions.
    | token c == "," = loop acc missing (next (syntaxError 1136 "Property assignment expected." c))
    | isTag c = done acc (syntaxError 1136 "Property assignment expected." c)
    -- A reserved word can name a property but cannot be shorthand.
    | Names.keyword (token c) && A.elem (peek c) [",", ";", "}"] =
        let err = { at: index c + 1, site: -1, code: 1005, message: "':' expected." }
            after = if peek c == "}" then next c else next (next c)
        in loop acc (A.snoc missing err) after
    | otherwise =
        let p = property c
            more = A.snoc acc p.node
            after = p.rest
            err = (history after).problem
        in if err.code == 1109 && err.at == index after && index after > index c && Names.keyword (token after) &&
              A.elem (peek after) [",", ";", "}"] then
             case after of
               Cursor s i d keep _ h -> loop more (A.snoc missing err) (Cursor s i d keep (failed c) (h { problem = (history c).problem }))
           else if failed after then loop more missing after
           else if token after == "," then loop more missing (next after)
           else if token after == ";" && not (lineBreak after) then
             let err = { at: index after, site: -1, code: 1005, message: "',' expected." }
             in loop more (A.snoc missing err) (next after)
           else if token after == "}" then loop more missing after
           else if token after == "{" then
             loop more missing (next (syntaxError 1005 "',' expected." after))
           else if token after == "]" then
             let c1 = next (syntaxError 1005 "',' expected." after)
                 c2 = if token c1 == ":" then next (syntaxError 1136 "Property assignment expected." c1) else c1
             in loop more missing c2
           else if A.elem (kind after) ["identifier", "number", "string"] && index after > index c then
             let comma = { at: index after, site: -1, code: 1005, message: "',' expected." }
             in loop more (A.snoc missing comma) after
           else loop more missing (expect "}" after)

property :: Cursor -> Parsed Property
property c | token c == "..." =
  let value = argument c
  in done { at: index c, numeric: false, name: "", computed: TInfer, keyExpr: Nothing, accessor: "", method: false, value: value.node } value.rest
property root =
  -- Contextual modifiers are still legal names in { readonly: 1 } and
  -- { async() {} }. Consume them only before a separate property key.
  let hasName c = not (lineBreak (next c)) &&
        (peek c == "[" || A.elem (kind (next c)) ["identifier", "number", "string"])
      modifiers c
        | A.elem (token c) ["public", "private", "protected", "abstract", "readonly", "override", "static", "declare", "export", "accessor", "async"] &&
          (hasName c || peek c == "*" && not (lineBreak (next c))) = modifiers (next c)
        | otherwise = c
      start = modifiers root
      accessor = if A.elem (token start) ["get", "set"] && hasName start then token start else ""
      beforeKey = if accessor /= "" then next start else start
      generator = token beforeKey == "*"
      c = publicKey (eat "*" beforeKey)
      bracket = token c == "["
      -- Parentheses allow a comma operator inside a computed name.
      -- Only a sequence starting directly after the bracket is invalid.
      keyExpression cur =
        let parsed = Iteration.sequenceExpr expression cur
        in case parsed.node of
          Binary at _ "," _ _ | at == index cur -> done parsed.node (issueAt at 1171
            "A comma expression is not allowed in a computed property name." parsed.rest)
          _ -> parsed
      keyPart = expressionKey keyExpression c
      key = case keyPart.computed of
        TQuery _ root path -> joinWith "." (A.cons root path)
        TLiteral _ _ -> propertyName (next c)
        _ -> propertyName c
      numeric = case keyPart.computed of
        TLiteral _ TNumber -> true
        _ -> kind c == "number"
      afterKey = if bracket then keyPart.rest else if kind c == "number" || kind c == "string" then next c else name c
      a = case token afterKey of
        "?" -> erase afterKey (next (issue 1162 "An object member cannot be declared optional." afterKey))
        "!" -> erase afterKey (next (issue 1255 "A definite assignment assertion '!' is not permitted in this context." afterKey))
        _ -> afterKey
      method = token a == "(" || token a == "<"
      async = index start > index root && S.lexeme (stream start) (index start - 1) == "async" && method && accessor == ""
      report seenAsync cursor end
        | index cursor >= index start = end
        | async && token cursor == "async" =
            if seenAsync then issueAt (index cursor) 1030 "'async' modifier already seen." end
            else report true (next cursor) end
        | otherwise =
            let word = token cursor
                site = index cursor
                err = issueAt site 1042 ("'" <> word <> "' modifier cannot be used here.") end
                checked
                  | not method || accessor /= "" || site /= index root = err
                  | word == "abstract" = issueAt site 1244 "Abstract methods can only appear within an abstract class." err
                  | word == "readonly" = issueAt site 1024 "'readonly' modifier can only appear on a property declaration or index signature." err
                  | otherwise = issueAt site 1184 "Modifiers cannot appear here." err
            in report seenAsync (next cursor) checked
      value = if method || generator || accessor /= "" then methodExpression false async generator (index c) Nothing a
              else if token a == ":" then expression (next a)
              -- A keyword cannot be shorthand. If a value follows, keep
              -- it as the initializer and report the missing colon.
              else if Names.keyword (token c) && A.elem (kind a) ["identifier", "number", "string"] then
                expression (syntaxError 1005 "':' expected." a)
              -- Object literals and assignment patterns share a cover
              -- grammar. Only the enclosing expression decides validity.
              else if token a == "=" && kind c == "identifier" then expression c
              else done (Identifier (index c) key)
                (if kind c /= "identifier" then syntaxError 1005 "':' expected." a
                 else if index a > index c + 1 then a else Names.reference c)
  in done { at: index c, name: key, numeric, computed: keyPart.computed, keyExpr: keyPart.keyExpr, accessor, method, value: value.node } (report false root value.rest)

isTag :: Cursor -> Boolean
isTag c = kind c == "template" || kind c == "templateHead"

-- JavaScript constructs and interns the template object. Keep chunks
-- untouched and pass substitutions as separate arguments for inference,
-- overload resolution and diagnostics at their original token positions.
taggedTemplate :: Int -> Expr -> Array TypeArg -> Cursor -> Parsed Expr
taggedTemplate start tag types c =
  let call values = Call start tag types (A.cons (TemplateObject (index c)) values)
  in if kind c == "template" then done (call []) (next c)
     else
       let parsed = template true c
       in case parsed.node of
         Template _ t -> done (call t.values) parsed.rest
         _ -> parsed

-- A dynamic import remains an expression in JavaScript. Only a
-- literal specifier contributes an edge to the static module graph.
importCall :: Int -> Int -> Boolean -> Array TypeArg -> Array Expr -> Cursor -> Cursor
importCall at open deferred types args rest =
  let spread (Spread _ _) = true
      spread _ = false
      legacy p = p.name == "assert" && S.lexeme (stream rest) p.at /= "["
      syntax
        | deferred && not (history rest).cfg.allowDefer = deferError at rest
        | not (A.null types) = issueAt at 1326 "This use of 'import' is invalid. 'import()' calls can be written, but they must have parentheses and cannot have type arguments." rest
        | A.null args || A.length args > 2 = issueAt at 1450 "Dynamic imports can only accept a module specifier and an optional set of attributes as arguments" rest
        | Just (Spread pos _) <- A.find spread args =
            issueAt pos 1325 "Argument of dynamic import cannot be spread element." rest
        | otherwise = rest
      checked = case A.index args 1 of
        Just (ObjectLit _ ps) | Just p <- A.find legacy ps ->
          issueAt p.at 2880 "Import assertions have been replaced by import attributes. Use 'with' instead of 'assert'." syntax
        _ -> syntax
  in case A.head args of
    Just (Literal pos text TString) | pos == open + 1 ->
      let path = unquote text
          local = "import(" <> show path <> ")"
          spec = { at: pos, source: "*", local, typeOnly: false, defaultImport: false }
          dep = { at: pos, path, names: [spec], first: at, last: index rest - 1, bare: false, forward: true }
      in addQuery local (addImport dep checked)
    _ -> checked

postfix :: Int -> Parsed Expr -> Parsed Expr
postfix start p =
  let result = memberExpression false start p
  in done result.node result.rest

memberExpression :: Boolean -> Int -> Parsed Expr -> { node :: Expr, rest :: Cursor, typeArgs :: Array TypeArg }
memberExpression decorator start = continue false
  where
  finish node rest = { node, rest, typeArgs: [] }
  continue active p =
    let c = p.rest
    in if failed c then finish p.node c
       else
         let t = tag c
             result = finish (if active then Chain start false p.node else p.node) c
         in if t == 4 || t == 7 then
              let checked = if active then issue 1358 "Tagged template expressions are not permitted in an optional chain." c else c
                  tagNode = if active then Chain start false p.node else p.node
              in continue false (taggedTemplate start tagNode [] checked)
            else if t /= 6 then result
            else
              let tok0 = token c
                  guarded = tok0 == "?."
                  nextToken = if guarded then next c else c
                  owner = if guarded then Optional p.node else p.node
                  resume = continue (active || guarded)
                  call ts cur =
                    let args = separated ")" argument (next cur)
                        deferred at = done (Call start (Identifier at "import") ts args.node)
                          (importCall at (index cur) true ts args.node args.rest)
                    in case owner of
                      Identifier at "import" -> resume (done (Call start owner ts args.node)
                        (importCall at (index cur) false ts args.node args.rest))
                      Identifier at "import.defer" -> resume (deferred at)
                      Optional (Identifier at "import.defer") -> continue active (deferred at)
                      _ -> resume (done (Call start owner ts args.node) args.rest)
                  tagged ts cur =
                    let checked = if active || guarded then issue 1358 "Tagged template expressions are not permitted in an optional chain." cur else cur
                        tagNode = if active then Chain start false p.node else p.node
                    in continue false (taggedTemplate start tagNode ts checked)
                  dotAccess _ =
                    let key = next c
                        keyTok = token key
                        unfinished = eof key || (lineBreak key && (statementKeyword keyTok || A.elem keyTok ["namespace", "module", "interface", "type", "enum", "declare", "abstract", "async"]) &&
                          not (A.elem (peek key) [";", ",", ")", "]", "}", ".", "=", "?", ":", "<", ">", "+", "-", "*", "/", "&", "|", "^", "!", "~"]))
                    in if guarded && CU.take 1 keyTok == "#" then
                         finish p.node (problem 18030 "An optional chain cannot contain private identifiers." key)
                       else if unfinished then
                         finish p.node (syntaxErrorAfter (index c) 1003 "Identifier expected." key)
                       else resume (done (Member (index key) owner keyTok) (name key))
                  angleAccess cur =
                    let ts = typeArguments cur
                    in if not (failed ts.rest) && at "(" ts.rest then call ts.node (erase cur ts.rest)
                       else if not (failed ts.rest) && isTag ts.rest then tagged ts.node (erase cur ts.rest)
                       else if not (failed ts.rest) && at "." ts.rest then
                         continue active (done p.node (syntaxErrorAt (index cur) 1477 "An instantiation expression cannot be followed by a property access." (erase cur ts.rest)))
                       else if guarded then finish p.node (expect "(" ts.rest)
                       else if decorator && not (failed ts.rest) && (lineBreak ts.rest || at "*" ts.rest) then
                         { node: result.node, typeArgs: ts.node, rest: erase cur ts.rest }
                       else if not (failed ts.rest) && not guarded && (eof ts.rest || (let tr = token ts.rest in precedence tr == 1 || A.elem tr
                                 [";", ",", ")", "]", "}", ":", "?", "instanceof", "in", "==", "===", "!=", "!==", "&&", "||", "??", "as", "satisfies"]
                                 || (lineBreak ts.rest && (statementKeyword tr || A.elem tr ["export", "declare", "interface", "type", "enum", "namespace", "abstract"])))) then
                         let erased = erase cur ts.rest
                             marked = case erased of
                               Cursor s i d keep f h -> Cursor s i d keep f (h { cold = h.cold { instantiation = { start, end: index ts.rest } } })
                             node = Instantiation start p.node ts.node
                         in finish node marked
                       else result
              in if guarded then
                   let nt = tag nextToken
                   in if nt == 4 || nt == 7 then tagged [] nextToken
                      else if nt == 6 then case token nextToken of
                        "[" ->
                          let key = elementKey expression nextToken
                          in resume (done (Index start owner key.node) (expect "]" key.rest))
                        "(" -> call [] nextToken
                        "<" -> angleAccess nextToken
                        _ -> dotAccess unit
                      else dotAccess unit
                 else case tok0 of
                   "." -> dotAccess unit
                   "(" -> call [] c
                   "[" | decorator -> result
                   "[" ->
                     let key = elementKey expression c
                     in resume (done (Index start owner key.node) (expect "]" key.rest))
                   "<" -> angleAccess c
                   "!" | not (lineBreak c) ->
                     resume (done (Unary (index c) "nonNull" owner) (erase c (next c)))
                   "++" | not (lineBreak c) ->
                     finish (Unary start "post++" result.node) (next c)
                   "--" | not (lineBreak c) ->
                     finish (Unary start "post--" result.node) (next c)
                   _ -> result

statements :: Boolean -> Boolean -> Cursor -> Parsed (Array Stmt)
statements nested inFunction = statementList nested inFunction Nothing []

functionStatements :: Array Param -> Cursor -> Parsed (Array Stmt)
functionStatements ps c = statementList true true Nothing ps c

-- Decorators can occur on either side of export. Check the same
-- modifier restrictions once the export token is known.
startsDecorated :: Cursor -> Boolean
startsDecorated c = at "@" c || (at "export" c && at "@" (eat "default" (next c)))

removeNestedExport :: Cursor -> Cursor
removeNestedExport c = erase c (next (issue 1184 "Modifiers cannot appear here." c))

checkModifiers :: Boolean -> Cursor -> Cursor
checkModifiers ambientBody c
    | not ambientBody && topLevel c && (history c).namespaceDepth > 0 && token c == "export" =
        case peek c of
          "default" -> issueAt (if defaultDeclaration (next (next c)) || token (next (next c)) == "@" then index c + 1 else index c)
            1319 "A default export can only be used in an ECMAScript-style module." c
          "=" -> issue 1063 "An export assignment cannot be used in a namespace." c
          _ | A.elem (token (eat "type" (next c))) ["{", "*"] -> issue 1194 "Export declarations are not permitted in a namespace." c
          _ -> c
    | ambientBody && (history c).namespaceDepth > 0 && token (eat "export" c) == "declare" =
        issueAt (index (eat "export" c)) 1038 "A 'declare' modifier cannot be used in an already ambient context." c
    | otherwise = c

statementList :: Boolean -> Boolean -> Maybe Int -> Array Param -> Cursor -> Parsed (Array Stmt)
statementList nested inFunction caseScope params start =
  statementListRange (S.count (stream start)) nested inFunction caseScope params start

statementListRange :: Int -> Boolean -> Boolean -> Maybe Int -> Array Param -> Cursor -> Parsed (Array Stmt)
statementListRange endLimit nested inFunction caseScope params start = loop Nil false start
  where
  scope = case caseScope of
    Just block -> block
    Nothing -> index start
  -- Ambient bodies allow declarations only. Report the first statement
  -- in each body, including a standalone semicolon after a declaration.
  ambientBody = topLevel start && (history start).declarationFile
  isDeclarationWord = case _ of
    "declare" -> true
    "export" -> true
    "import" -> true
    "interface" -> true
    "type" -> true
    "class" -> true
    "abstract" -> true
    "enum" -> true
    "namespace" -> true
    "module" -> true
    "global" -> true
    "function" -> true
    "const" -> true
    "var" -> true
    "let" -> true
    _ -> false
  declarationStart c = isDeclarationWord (token c)
  isMemberModifier = case _ of
    "public" -> true
    "private" -> true
    "protected" -> true
    "static" -> true
    _ -> false
  checked c
    | startsDecorated c = c
    | otherwise = checkModifiers ambientBody c
  parseOneStmt tok acc c =
    let p = statement inFunction (checked c)
        rest = if (index p.rest) <= (index c) then problem 1128 "Declaration or statement expected." p.rest else p.rest
    in if not (failed rest) && at "," rest then
         case p.node of
           Destructure storage _ _ _ -> more (Cons p.node acc) storage (tok == "export") rest
           Var _ storage _ _ _ -> more (Cons p.node acc) storage (tok == "export") rest
           _ -> { acc: Cons p.node acc, rest }
       else { acc: Cons p.node acc, rest }
  parseAmbientEnumStmt acc c =
    let result = enumDecl expression params acc scope false c (next (keywordAt (eat "const" (eat "declare" (eat "export" (checked c))))))
    in { acc: foldl (flip Cons) acc result.node, rest: erase c result.rest }
  parseNormalEnumStmt tok acc c =
    let id = next (keywordAt (eat "export" c))
        result = enumDecl expression params acc scope true c id
        rest = if tok == "export" && (history c).namespaceDepth > 0 then addMember c (token id) result.rest else result.rest
    in { acc: foldl (flip Cons) acc result.node, rest }
  stepBadMemberMod tok acc reported c =
    if peekAt "export" c && at "as" (next (next c)) && not (lineBreak (next c)) then
      Right { acc, reported, rest: erase c (next (issue 1184 "Modifiers cannot appear here." c)) }
    else if ambientBody && not reported then
      Right { acc, reported: true, rest: issue 1036 "Statements are not allowed in ambient contexts." c }
    else if isIdent (next c) && not (lineBreak (next c)) && precedence (peek c) == 0 then
      let skip p = if isMemberModifier (token p) then skip (next p) else p
          checkedModifier = issue 1044 ("'" <> tok <> "' modifier cannot appear on a module or namespace element.") c
          after = skip (next checkedModifier)
      in if declarationStart after || asyncFunction after then Right { acc, reported, rest: erase c after }
         else if inFunction && (history c).inClass then Left (finish acc (syntaxError 1128 "Declaration or statement expected." c))
         else Left (finish acc (problem 1128 "Declaration or statement expected." c))
    else
      let r = parseOneStmt tok acc c
      in Right { acc: r.acc, reported, rest: r.rest }
  loop acc reported c
    | failed c = finish acc c
    | index c >= endLimit = finish acc (if nested then expect "}" c else c)
    | isInvalid c = loop acc reported (next c)
    | eof c = finish acc (if nested then expect "}" c else c)
    | otherwise =
        let tok = token c
        in case tok of
          "}" ->
            if caseScope /= Nothing then finish acc c
            else if nested then finish acc (next c)
            else if nested then finish acc (problem 1128 "Declaration or statement expected." c)
            else loop acc reported (next (syntaxError 1128 "Declaration or statement expected." c))
          ";" ->
            if ambientBody && not reported then
              loop acc true (issue 1036 "Statements are not allowed in ambient contexts." c)
            else loop acc reported (next c)
          "export" ->
            if peekAt "export" c then
              let duplicate = issueAt (index c + 1) 1030 "'export' modifier already seen." c
              in loop acc reported (erase c (next duplicate))
            else if not (topLevel c) && declarationStart (next c) then
              loop acc reported (removeNestedExport c)
            else if at "enum" (eat "const" (eat "declare" (next c))) &&
              ((topLevel c && (peekAt "declare" c || (history c).declarationFile)) || peekAt "const" c) then
              let r = parseAmbientEnumStmt acc c in loop r.acc reported r.rest
            else if peekAt "enum" c && topLevel c then
              let r = parseNormalEnumStmt tok acc c in loop r.acc reported r.rest
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "declare" ->
            if peekAt "export" c && at "as" (next (next c)) && not (lineBreak (next c)) then
              loop acc reported (erase c (next (issue 1184 "Modifiers cannot appear here." c)))
            else if topLevel c && at "enum" (eat "const" (next c)) then
              let r = parseAmbientEnumStmt acc c in loop r.acc reported r.rest
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "interface" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "type" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "import" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "class" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "function" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "namespace" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "module" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "global" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "let" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "@" -> let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "const" ->
            if peekAt "export" c && (let t2 = token (next (next c)) in isDeclarationWord t2 || t2 == "as" || t2 == "default" || t2 == "*" || t2 == "{" || t2 == "=") then
              loop acc reported (syntaxError 1389 "'export' is not allowed as a variable declaration name." (next c))
            else if peekAt "enum" c then
              let r = parseAmbientEnumStmt acc c in loop r.acc reported r.rest
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "var" ->
            if peekAt "export" c && (let t2 = token (next (next c)) in isDeclarationWord t2 || t2 == "as" || t2 == "default" || t2 == "*" || t2 == "{" || t2 == "=") then
              loop acc reported (syntaxError 1389 "'export' is not allowed as a variable declaration name." (next c))
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "enum" ->
            if topLevel c && (history c).declarationFile then
              let r = parseAmbientEnumStmt acc c in loop r.acc reported r.rest
            else
              let r = parseNormalEnumStmt tok acc c in loop r.acc reported r.rest
          "abstract" ->
            if peekAt "export" c && at "as" (next (next c)) && not (lineBreak (next c)) then
              loop acc reported (erase c (next (issue 1184 "Modifiers cannot appear here." c)))
            else if peekAt "abstract" c then
              let duplicate = issueAt (index c + 1) 1030 "'abstract' modifier already seen." c
              in loop acc reported (erase c (next duplicate))
            else if not (peekAt "class" c) && declarationStart (next c) && not (lineBreak (next c)) then
              loop acc reported (erase c (next (issue 1242 "'abstract' modifier can only appear on a class, method, or property declaration." c)))
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "readonly" ->
            if peekAt "export" c && at "as" (next (next c)) && not (lineBreak (next c)) then
              loop acc reported (erase c (next (issue 1184 "Modifiers cannot appear here." c)))
            else if ambientBody && not reported then
              loop acc true (issue 1036 "Statements are not allowed in ambient contexts." c)
            else if declarationStart (next c) && not (lineBreak (next c)) then
              loop acc reported (erase c (next (issue 1024 "'readonly' modifier can only appear on a property declaration or index signature." c)))
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "async" ->
            if peekAt "export" c && at "as" (next (next c)) && not (lineBreak (next c)) then
              loop acc reported (erase c (next (issue 1184 "Modifiers cannot appear here." c)))
            else if ambientBody && not reported then
              loop acc true (issue 1036 "Statements are not allowed in ambient contexts." c)
            else if not (peekAt "function" c) && declarationStart (next c) && not (lineBreak (next c)) then
              loop acc reported (erase c (next (issue 1042 "'async' modifier cannot be used here." c)))
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "public" -> case stepBadMemberMod tok acc reported c of
            Left res -> res
            Right r -> loop r.acc r.reported r.rest
          "private" -> case stepBadMemberMod tok acc reported c of
            Left res -> res
            Right r -> loop r.acc r.reported r.rest
          "protected" -> case stepBadMemberMod tok acc reported c of
            Left res -> res
            Right r -> loop r.acc r.reported r.rest
          "static" -> case stepBadMemberMod tok acc reported c of
            Left res -> res
            Right r -> loop r.acc r.reported r.rest
          "case" ->
            if caseScope /= Nothing then finish acc c
            else if (case (history c).cold.syntaxErrors of
              Cons err _ -> err.code == 1109 && err.at == S.start (stream c) (index c)
              _ -> false) then finish acc c
            else if nested then finish acc (problem 1128 "Declaration or statement expected." c)
            else loop acc reported (next (syntaxError 1128 "Declaration or statement expected." c))
          "default" ->
            if caseScope /= Nothing then finish acc c
            else if (case (history c).cold.syntaxErrors of
              Cons err _ -> err.code == 1109 && err.at == S.start (stream c) (index c)
              _ -> false) then finish acc c
            else if ambientBody && not reported then
              loop acc true (issue 1036 "Statements are not allowed in ambient contexts." c)
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest
          "." ->
            if nested then finish acc (problem 1128 "Declaration or statement expected." c)
            else loop acc reported (next (syntaxError 1128 "Declaration or statement expected." c))
          "?." ->
            if nested then finish acc (problem 1128 "Declaration or statement expected." c)
            else loop acc reported (next (syntaxError 1128 "Declaration or statement expected." c))
          ")" ->
            if nested then finish acc (problem 1128 "Declaration or statement expected." c)
            else loop acc reported (next (syntaxError 1128 "Declaration or statement expected." c))
          "]" ->
            if nested then finish acc (problem 1128 "Declaration or statement expected." c)
            else loop acc reported (next (syntaxError 1128 "Declaration or statement expected." c))
          "else" ->
            if nested then finish acc (problem 1128 "Declaration or statement expected." c)
            else loop acc reported (next (syntaxError 1128 "Declaration or statement expected." c))
          _ ->
            if ambientBody && not reported then
              loop acc true (issue 1036 "Statements are not allowed in ambient contexts." c)
            else
              let r = parseOneStmt tok acc c in loop r.acc reported r.rest

  more acc storage exported comma
    | eof (next comma) || (let pk = peek comma in pk == ";" || pk == "}") || lineBreak (next comma) && Names.keyword (peek comma) =
        { acc, rest: semi (next (issue 1009 "Trailing comma not allowed." comma)) }
    | otherwise =
        let id = next comma
            ambientList = storage == "ambient" || storage == "ambient-let" || storage == "ambient-var"
        in if not ambientList && kind id /= "identifier" && token id /= "{" && token id /= "[" then
             let err = next (syntaxError 1134 "Variable declaration expected." id)
             in if token err == "," then more acc storage exported err
                else { acc, rest: declarationEnd true err }
           else
             let p = if ambientList && kind id == "identifier" then ambientVariable storage id else declarator storage id
                 rest = if ambientList then erase comma p.rest else p.rest
                 published = case p.node of
                   Destructure _ _ _ _ | exported && (history comma).namespaceDepth > 0 -> addMember id "" rest
                   _ -> rest
                 after = if exported then exportNames p.node (token id) published else published
                 nodes = Cons (if exported then directExport p.node else p.node) acc
             in if not (failed after) && token after == "," then more nodes storage exported after
                else { acc: nodes, rest: after }

  finish acc c@(Cursor s i d keep f h) =
    let body = A.fromFoldable (List.reverse acc)
        implicit issue = issue.code == 7008 && issue.at >= index start
    in if not (any implicit h.cold.issues) then done body c else
        let sites = (foldl collect { seen: Set.empty, repeated: Set.empty } body).repeated
            retain issue = issue.code /= 7008 || not (Set.member issue.at sites)
        in if Set.isEmpty sites then done body c
           else done body (Cursor s i d keep f (h { cold = h.cold { issues = List.filter retain h.cold.issues } }))

  -- A property symbol gets its implicit-any diagnostic at its first
  -- declaration. Count only direct declarations in this lexical scope.
  -- Method overloads, inherited properties and nested types are separate.
  visibility at
    | at < index start = ""
    | otherwise = case S.lexeme (stream start) at of
        "declare" -> visibility (at - 1)
        "default" -> "default"
        "export" -> "export"
        _ -> ""
  collect state (Alias at owner _ {ty} true) =
    let own = case ty of
          TIntersection bases | Just last <- A.last bases -> last
          _ -> ty
        scopeName = Tuple owner (visibility (at - 2))
        add acc field = case propertyKey field.kind of
          Nothing -> acc
          Just computed ->
            let key = Tuple scopeName (Tuple computed field.name)
            in if Set.member key acc.seen then acc { repeated = Set.insert field.at acc.repeated }
               else acc { seen = Set.insert key acc.seen }
    in case own of
      TObject fs -> foldl add state fs
      _ -> state
  collect state _ = state

statement :: Boolean -> Cursor -> Parsed Stmt
statement inFunction c
  | failed c = done (Block []) c
  | startsDecorated c = decoratedStatement inFunction c
  -- An abstract modifier must follow decorators. An intervening export
  -- default parses the identifier as an expression instead.
  | at "abstract" c && peekAt "@" c && not (lineBreak (next c)) =
      done (Block []) (next (syntaxError 1434 "Unexpected keyword or identifier." c))
  | at "export" c =
      let n1 = next c
      in if at "abstract" n1 && peekAt "@" n1 then
           done (Block []) (next (syntaxError 1128 "Declaration or statement expected." c))
         else if at "default" n1 && peekAt "abstract" n1 && peekAt "@" (next n1)
           && not (lineBreak (next (next (next c)))) then
           done (Block []) (syntaxError 1005 "';' expected." (next (next (next c))))
         else if topLevel c && (let afterType = eat "type" n1 in at "{" afterType || at "*" afterType) then
           exportList (keywordAt c)
         else if at "as" n1 then globalExport (keywordAt c)
         else if at "=" n1 then
           if topLevel c then exportAssignment expression (keywordAt c)
           else
             let r = exportAssignment expression (keywordAt c)
             in done (Block []) (if failed r.rest then r.rest else issueAt (index c) 1231 "An export assignment must be at the top level of a file or module declaration." r.rest)
         else if topLevel c && at "default" n1 && (history c).namespaceDepth > 0 &&
           not (history c).declarationFile && not (defaultDeclaration (next n1)) then
           let value = expression (next n1)
           in done (Expression value.node) (semi value.rest)
         else if topLevel c && at "default" n1 then
           let body = next (keywordAt (next (keywordAt c)))
               abstract = at "abstract" body && peekAt "class" body
               id = eat "*" (if asyncFunction body || abstract then next (next body) else next body)
           in if (at "function" body || asyncFunction body) && (at "(" id || at "<" id) then
                anonymousDefault c body id
              else if defaultDeclaration body then
                let result = declaration false (enter c) (enter body)
                in case result.node of
                  Function _ _ _ _ _ spec _ | spec.overload -> leave result
                  Class cls | cls.name == "default" -> leave (done result.node (addExport "default" result.rest))
                  _ -> leave (done result.node (defaultClause c id result.rest))
              else
                let parsed = expression (enter body)
                    after = semi parsed.rest
                in case parsed.node of
                  Identifier _ _ | index parsed.rest == index body + 1 ->
                    let read = Expression (Unary (index c + 1) "default" parsed.node)
                    in leave (done read (defaultClause c body after))
                  _ -> leave (done (Var (index c + 1) "const" "default" TInfer parsed.node) (addExport "default" after))
         else statementGeneral inFunction true c
  | otherwise = statementGeneral inFunction false c

statementGeneral :: Boolean -> Boolean -> Cursor -> Parsed Stmt
statementGeneral inFunction startsExport c =
      let entered = enter c
          body = if startsExport then next entered else entered
          keyword = if at "declare" body && not (lineBreak (next body)) then next body else body
          staticImport = at "import" keyword && not (peekAt "(" keyword || peekAt "." keyword || peekAt "<" keyword)
          result = if staticImport then importDecl (keywordAt entered)
                   else declaration inFunction entered body
          rest = result.rest
      -- A decimal beginning with a dot is one numeric token, not a
      -- member access. A lone identifier before it is a separate error.
      in if ((failed rest && (history rest).problem.code == 1005 && (history rest).problem.at == index c + 1) ||
             case (history rest).cold.syntaxErrors of
               Cons err _ -> err.code == 1005 && err.at == S.start (stream c) (index c + 1)
               Nil -> false) &&
            isIdent c && not (Names.keyword (token c)) && isNumber (next c) &&
            S.unitAt (stream c) (S.start (stream c) (index c + 1)) == '.' && not (lineBreak (next c)) then
            done (Block []) (next (syntaxError 1434 "Unexpected keyword or identifier." c))
         else if not (topLevel c) && (staticImport || startsExport) then
            let err = if failed rest then rest else issueAt (index c) 1233 "An import or export declaration is only allowed at the top level." rest
            in done (Block []) err
         else if startsExport && not staticImport && not (peekAt "}" body) then
            let id = if at "declare" body || asyncFunction body then peek (next body) else peek body
                member = if (history c).namespaceDepth > 0 && not (history c).declarationFile then
                  case result.node of
                    Destructure _ _ _ _ -> addMember (next body) "" rest
                    Function _ key _ _ _ spec _ | not spec.overload -> addMember c key rest
                    Class cls -> addMember c cls.name rest
                    _ -> rest
                  else rest
            in leave (done (directExport result.node) (exportNames result.node id member))
         else leave result

-- A bare decorator can end in one call. Optional chains, intermediate
-- calls and other left-hand-side expressions require parentheses.
decoratorMember :: Boolean -> Expr -> Boolean
decoratorMember allowCall = case _ of
  Identifier _ name -> name /= "this" && name /= "super" && name /= "import"
  Member _ base _ -> decoratorMember false base
  Unary _ "nonNull" value -> decoratorMember allowCall value
  Call _ callee _ args | allowCall -> case A.head args of
    Just (TemplateObject _) -> false
    _ -> decoratorMember false callee
  _ -> false

-- Keep the output syntactically valid when --noCheck suppresses TS1497.
-- Insert the parentheses around, not inside, any type erasures.
groupDecorator :: Int -> Cursor -> Cursor
groupDecorator start (Cursor s i d true false h) | i > start =
  let pos = S.start s start
      open = { lo: pos, hi: pos, text: "(" }
      insert acc (Cons e es) | e.lo >= pos = insert (Cons e acc) es
      insert acc edits = foldl (flip Cons) (Cons open edits) acc
  in closeGroup (Cursor s i d true false (h { edits = insert Nil h.edits }))
groupDecorator _ c = c

decoratorList :: Cursor -> Parsed (Array Decorator)
decoratorList = loop []
  where
  loop acc c
    | failed c || token c /= "@" = done acc c
    | otherwise =
        let head = next c
            grouped = token head == "("
            inner = if grouped then
                      let p = Iteration.sequenceExpr expression (next head)
                      in done p.node (expect ")" p.rest)
                    else if token head == "new" then prefix head else atom head
            result = memberExpression true (index head) inner
            wrapped = grouped && index inner.rest == index result.rest
            valid = if grouped then wrapped else decoratorMember true result.node
            checked = if valid then result.rest else issueAt (index head) 1497
              "Expression must be enclosed in parentheses to be used as a decorator." (groupDecorator (index head) result.rest)
            s = stream head
            label = S.slice s (S.start s (index head)) (S.end s (index result.rest - 1))
            decorator = { at: index c, value: result.node, typeArgs: result.typeArgs, name: label, grouped: wrapped }
            missingExpr = case result.node of
              Missing _ -> true
              _ -> false
        in if failed result.rest || missingExpr then done acc result.rest else loop (A.snoc acc decorator) checked

decoratedStatement :: Boolean -> Cursor -> Parsed Stmt
decoratedStatement inFunction c =
  let before = decoratorList c
      start = checkModifiers (history c).declarationFile before.rest
      hasExport = token start == "export"
      exported = hasExport && topLevel start
      modifier = if exported then nextKeyword start else if hasExport then removeNestedExport start else start
      hasDefault = hasExport && token modifier == "default"
      defaulted = hasDefault && exported && (history start).namespaceDepth == 0
      tail = if defaulted then nextKeyword modifier else if hasDefault then erase modifier (next modifier) else modifier
      trailing = hasExport && token tail == "@"
      both = trailing && not (A.null before.node)
      after = decoratorList (if both then issue 8038
        "Decorators may not appear after 'export' or 'export default' if they also appear before 'export'." tail else tail)
      misplaced = trailing && token after.rest == "default"
      body = if misplaced then next (issueAt (index tail) 1206 "Decorators are not valid here." after.rest)
             else after.rest
      head = eat "declare" body
      decorators = before.node <> after.node
      first = if exported && A.null before.node then index tail else index c
      -- A non-class decorator is a checker error. Erase it even with
      -- --noCheck, otherwise it could attach to the next declaration.
      invalid = issueAt first 1206 "Decorators are not valid here."
        (if trailing then erase tail body else erase c start)
      -- Import-equals diagnostics point at the first decorator. Preserve
      -- the declaration itself so the linker can still check its target.
      markImport (Cursor s i d keep f h) = case h.imports of
        Cons dep rest | dep.first == index body -> Cursor s i d keep f (h { imports = Cons (dep { first = first }) rest })
        _ -> Cursor s i d keep f h
  in case unit of
    _ | failed body -> done (Block []) body
      | token head == "class" || token head == "abstract" && peek head == "class" && not (lineBreak (next head)) ->
          let parsed = leave (declaration inFunction (enter start) (enter body))
          in case parsed.node of
            Class cls ->
              let identifier = next (eat "abstract" head)
                  rest
                    | (defaulted || misplaced) && cls.name /= "default" = defaultClause start identifier parsed.rest
                    | exported && (history start).namespaceDepth > 0 && not cls.ambient = addMember start cls.name (addExport cls.name parsed.rest)
                    | exported = addExport cls.name parsed.rest
                    | otherwise = parsed.rest
                  checked = if cls.ambient then erase c rest else rest
              in done (Class (cls { decorators = decorators })) (rememberDecorator first cls.ambient checked)
            _ -> parsed
      | exported && trailing && A.elem (token body) ["interface", "type", "function", "var", "let", "const", "namespace", "module", "declare"] ->
          -- Erasure and namespace tracking must see the export token
          -- as part of the declaration even if its decorator is invalid.
          let parsed = declaration inFunction (enter start) (enter invalid)
          in leave (done (directExport parsed.node) (exportNames parsed.node (peek body) parsed.rest))
      | exported && not trailing -> statement inFunction invalid
      | token body == "import" ->
          let parsed = statement inFunction invalid
          in done parsed.node (markImport parsed.rest)
      | token body == "enum" || token body == "const" && peek body == "enum" ->
          let parsed = enumDecl expression [] Nil (index c) true invalid (nextKeyword (eat "const" invalid))
          in done (Block parsed.node) parsed.rest
      | A.elem (token body) ["interface", "type", "function", "var", "let", "const", "namespace", "module", "declare"] ->
          statement inFunction invalid
      | otherwise -> done (Block []) (afterDecorator 1146 "Declaration expected." body)

-- The reserved export name gives the anonymous signature an identity
-- for module consumers without introducing a visible JavaScript name.
anonymousDefault :: Cursor -> Cursor -> Cursor -> Parsed Stmt
anonymousDefault start body head =
  let at = index start + 1
      finish stmt after = leave (done stmt (addExport "default" after))
  in if (history start).declarationFile then
       let generics = typeParameters (enter head)
           ps = parameters generics.rest
           ret = returnAnnotation ps.node ps.rest
       in finish (Var at "ambient-fn" "default" (TFunction generics.node ps.node ret.node) (Missing at)) (eraseDeclaration start (semi ret.rest))
     else
       let async = asyncFunction body
           fn = if async then next body else body
           result = functionWithName start async (peek fn == "*") (next start) (enter head)
       in finish result.node result.rest

-- A default declaration is diagnosed at the default keyword in a
-- namespace. A default export assignment is diagnosed at export.
defaultDeclaration :: Cursor -> Boolean
defaultDeclaration body = A.elem (token body) ["interface", "function", "class"] ||
  asyncFunction body || token body == "abstract" && peek body == "class"

asyncFunction :: Cursor -> Boolean
asyncFunction c = token c == "async" && peek c == "function" && not (lineBreak (next c))

-- A declaration list creates a lexical scope. The body of a loop or
-- conditional without braces accepts only a statement.
singleStatement :: Boolean -> Cursor -> Parsed Stmt
singleStatement inFunction cur =
  let result = statement inFunction cur
      issueAtName at word = done result.node (issueAt at 1156 ("'" <> word <> "' declarations can only be declared inside a block.") result.rest)
  in case result.node of
    Alias at _ _ _ _ -> issueAtName at (token cur)
    Var _ storage _ _ _ | storage == "const" || storage == "let" -> issueAtName (index cur) storage
    Destructure storage _ _ _ | storage /= "var" -> issueAtName (index cur) storage
    _ -> result

condition :: Cursor -> Parsed Condition
condition c =
  let value = Iteration.sequenceExpr expression c
  in done {at: index c, expr: value.node} value.rest

-- A missing namespace name leaves the brace for the body parser. A
-- template is otherwise a legal tag call, so require a same-line body.
invalidNamespace :: Cursor -> Maybe (Parsed Stmt)
invalidNamespace c = case next c of
  id | token id == "{" && not (lineBreak id) -> Just (body (syntaxError 1437 "Namespace must be given a name." id))
  id | isTag id ->
      let end = if kind id == "template" then nextChunk id else (template false id).rest
      in if failed end || token end /= "{" || lineBreak end then Nothing
         else Just (body (syntaxErrorAt (index id) 1443 "Module declaration names may only use ' or \" quoted strings." end))
  _ -> Nothing
  where
  body brace =
    let parsed = statements true false (next (enter brace))
    in leave (done (Block parsed.node) parsed.rest)

declaration :: Boolean -> Cursor -> Cursor -> Parsed Stmt
declaration inFunction start c = case token c of
  "type" | not (lineBreak (next c)) && kind (next c) == "identifier" -> alias false start (nextKeyword c)
  "interface" | not (lineBreak (next c)) && (kind (next c) == "identifier" || token (next c) == "{") -> alias true start (nextKeyword c)
  word | (word == "namespace" || word == "module"), Just invalid <- invalidNamespace c -> invalid
  -- Declaration files allow exported members without an explicit declare.
  word | (history c).declarationFile && (A.elem word ["class", "function", "const", "var", "let", "namespace", "module"] || word == "global" && peek c == "{") ->
    ambient start (keywordAt c)
  "module" | kind (next c) == "string" && not (lineBreak (next c)) ->
    let keyword = nextKeyword c
        scope (Cursor s i d keep f h) = Cursor s i d keep f (h { declarationFile = true })
        parsed = namespaceDecl (statements true false) start (scope (issue 1035 "Only ambient modules can use quoted names." keyword))
        restore (Cursor s i d keep f h) = Cursor s i d keep f (h { declarationFile = false })
    in done parsed.node (restore parsed.rest)
  word | (word == "namespace" || word == "module") && kind (next c) == "identifier" &&
         precedence (peek c) == 0 && not (lineBreak (next c)) ->
    let checked = if depth start == (history c).namespaceDepth + 1 then c
                  else issue 1235 "A namespace declaration is only allowed at the top level of a namespace or module." c
    in namespaceDecl (statements true false) start (nextKeyword checked)
  "abstract" | peek c == "class" && not (lineBreak (next c)) ->
    classDecl functionStatements expression prefix decoratorList (history c).declarationFile start (keywordAt c)
  "class" -> classDecl functionStatements expression prefix decoratorList false start (keywordAt c)
  -- In expression position declare is an ordinary identifier.
  "declare" | not (lineBreak (next c)) && A.elem (peek c)
    ["class", "abstract", "function", "var", "let", "const", "type", "interface", "enum", "namespace", "module", "global", "export"] ->
    let scope flag (Cursor s i d keep f h) = Cursor s i d keep f (h { declarationFile = flag })
        allowed = depth c == (history c).namespaceDepth + 1
        modifier = nextKeyword (if allowed then c else issue 1184 "Modifiers cannot appear here." c)
        keyword = if token modifier /= "export" then modifier else nextKeyword
          (if allowed then issue 1029 "'export' modifier must precede 'declare' modifier." modifier else modifier)
        result = ambient start (scope true keyword)
    in done result.node (scope (history c).declarationFile result.rest)
  "const" | peek c == "enum" ->
    let parsed = enumDecl expression [] Nil (index c) false c (nextKeyword (nextKeyword c))
    in done (Block parsed.node) (replaceSpan c parsed.rest ";")
  "const" -> variable (keywordAt c)
  "let" | kind (next c) == "identifier" || peek c == "{" || peek c == "[" -> variable (keywordAt c)
  "using" | kind (next c) == "identifier" && not (lineBreak (next c)) && not (Names.keyword (peek c)) -> declarator "const" (next (keywordAt c))
  "await" | peek c == "using" && kind (next (next c)) == "identifier" && not (lineBreak (next c)) && not (lineBreak (next (next c))) && not (Names.keyword (peek (next c))) -> declarator "const" (next (keywordAt (next c)))
  "var" -> variable (keywordAt c)
  "function" -> functionDecl start false (nextKeyword c)
  "async" | asyncFunction c -> functionDecl start true (nextKeyword (nextKeyword c))
  "default" | index start == index c && defaultDeclaration (next c) ->
    statement inFunction (next (syntaxError 1005 "'export' expected." c))
  "{" | index start /= index c && peek c == "}" -> done (Block []) (semi (next (next c)))
  "{" | (index start) == (index c) ->
    let body = statements true inFunction (next c)
    in if not (failed body.rest) && token body.rest == "=" then
         let err = syntaxError 2809 "Declaration or statement expected. This '=' follows a block of statements, so if you intended to write a destructuring assignment, you might need to wrap the whole assignment in parentheses." body.rest
             rhs = Iteration.sequenceExpr expression (next err)
         in done (Block body.node) (semi rhs.rest)
       else done (Block body.node) body.rest
  "debugger" -> done (Block []) (semi (nextKeyword c))
  "return" ->
    let a = nextKeyword (if inFunction then c else issue 1108 "A 'return' statement can only be used within a function body." c)
        value = if lineBreak a || eof a || token a == ";" || token a == "}"
                  then done (Missing (index a)) a else Iteration.sequenceExpr expression a
    in done (if inFunction then Return (index c) value.node else Expression value.node) (semi value.rest)
  "switch" -> switchStatement inFunction (nextKeyword c)
  "try" -> tryStatement inFunction true (nextKeyword c)
  "catch" -> tryStatement inFunction false c
  "finally" -> tryStatement inFunction false c
  "throw" | lineBreak (next c) ->
    done (Block []) (issueAfter (index c) 1142 "Line break not permitted here." (nextKeyword c))
  "throw" ->
    let value = Iteration.sequenceExpr expression (nextKeyword c)
    in done (Throw value.node) (semi value.rest)
  word | word == "break" || word == "continue" ->
    let after = nextKeyword c
        named = kind after == "identifier" && not (lineBreak after)
        label = if named then token after else ""
        rest = if named then Names.reference after else after
    in done (Jump (index c) (word == "break") label) (semi rest)
  "for" ->
    let async = peek c == "await"
        checked = if async && not (history c).allowAwait
                  then issue 1103 "'for await' loops are only allowed within async functions and at the top levels of modules." (nextKeyword c)
                  else nextKeyword c
    in Iteration.forLoop expression (binaryWith false 1) (singleStatement inFunction) async (expect "(" (eat "await" checked))
  "with" ->
    -- TS checks the receiver but does not check names in the dynamic
    -- body. Parse that body for syntax, retaining nested strict errors.
    let strict = issue 1101 "'with' statements are not allowed in strict mode." c
        checked = if inFunction && (history c).allowAwait
          then issue 1300 "'with' statements are not allowed in an async function block." strict else strict
        invalid = issue 2410 "The 'with' statement is not supported. All symbols in a 'with' block will have type 'any'." checked
        receiver = condition (expect "(" (nextKeyword invalid))
        input = expect ")" receiver.rest
        clear (Cursor s i d keep f h) = Cursor s i d keep f (h { cold = h.cold { issues = Nil } })
        body = singleStatement inFunction (clear input)
        restore (Cursor s i d keep f h) =
          Cursor s i d keep f (h { cold = h.cold { issues = List.filter (\err -> err.code == 1101 || err.code >= 90000) h.cold.issues <> (history input).cold.issues } })
    in done (Expression receiver.node.expr) (restore body.rest)
  "while" ->
    let test = condition (expect "(" (nextKeyword c))
        body = singleStatement inFunction (expect ")" test.rest)
    in done (Loop [] test.node (Missing (index c)) [body.node]) body.rest
  "do" ->
    let body = singleStatement inFunction (nextKeyword c)
        test = condition (expect "(" (expect "while" body.rest))
    in done (Loop [] test.node (Missing (-1 - index c)) [body.node]) (eat ";" (expect ")" test.rest))
  ";" -> done (Block []) (next c)
  "if" ->
    let cond = condition (expect "(" (nextKeyword c))
        body = expect ")" cond.rest
        yes = singleStatement inFunction (if token body == ";" then
          issue 1313 "The body of an 'if' statement cannot be the empty statement." body else body)
        no = if token yes.rest == "else" then singleStatement inFunction (nextKeyword yes.rest)
             else done (Block []) yes.rest
    in done (If cond.node [yes.node] [no.node]) no.rest
  word
    | index start /= index c && kind c == "identifier" && peek c == "*" ->
        done (Block []) (recoverModuleExpression (next c) (problem 1128 "Declaration or statement expected." start))
    | (index start) /= (index c) -> done (Block []) (unsupported "this export form" c)
    | word == "enum" ->
        done (Block []) (unsupported ("'" <> word <> "' statements") c)
    | kind c == "identifier" && peek c == ":" ->
        let body = next (Names.reference c)
            -- Diagnose the label once. A declaration under a label
            -- does not also trigger the single-statement block rule.
            nested = if token body == "enum" then
                       let result = enumDecl expression [] Nil (index body) true body (nextKeyword body)
                       in done (Block result.node) result.rest
                     else statement inFunction body
            invalid = case nested.node of
              Var _ _ _ _ _ -> true
              Destructure _ _ _ _ -> true
              Class _ -> true
              Function _ _ _ _ _ _ _ -> true
              Alias _ _ _ _ _ -> true
              _ -> A.elem (token body) ["enum", "const"] ||
                   (A.elem (token body) ["namespace", "module"] && kind (next body) == "identifier" && not (lineBreak (next body)))
            checked = if invalid then issueAt (index c) 1344 "A label is not allowed here." nested.rest else nested.rest
        in done (Labelled (index c) word nested.node) checked
    | otherwise ->
        let p = Iteration.sequenceExpr expression c
            end = expressionStatement c p.node p.rest
            rest
              | Cons err _ <- (history end).cold.syntaxErrors, err.at == S.start (stream end) (index end) = end
              | not (failed end) && not (at ";" end || eof end || at "}" end || lineBreak end) =
                  let err = syntaxError 1005 "';' expected." end
                  in if token end == ":" || token end == "?" || token end == ")" || token end == "]" then next err else err
              | otherwise = semi end
        in done (Expression p.node) rest

-- With a type assertion removed, a function at the start of a statement
-- would parse as a declaration. Keep the direct IIFE form. For a longer
-- expression put the closing parenthesis after the complete statement,
-- before any trailing comments. Plain user-written groups stay intact.
expressionStatement :: Cursor -> Expr -> Cursor -> Cursor
expressionStatement start expr end@(Cursor s j depth true false h) =
  if token start == "(" && (peek start == "function" || asyncFunction (next start)) &&
    not (direct expr) && begins expr then
      let close = matching 0 (index start + 1)
          lo = S.start s close
          eraseClose = { lo, hi: S.end s close, text: "" }
          insert acc (Cons e es) | e.lo > lo = insert (Cons e acc) es
          insert acc edits = foldl (flip Cons) (Cons eraseClose edits) acc
      in if close >= j - 1 then end
         else closeGroup (Cursor s j depth true false (h { edits = insert Nil h.edits }))
  else end
  where
  matching level i
    | i >= j = j
    | otherwise = case S.lexeme s i of
        "(" -> matching (level + 1) (i + 1)
        ")" | level == 0 -> i
        ")" -> matching (level - 1) (i + 1)
        _ -> matching level (i + 1)
  asserted (Cast _ x _) = function x
  asserted (Satisfies _ x _) = function x
  asserted _ = false
  function (Arrow _ _ _ _ spec _) = spec.dynamicThis
  function x = asserted x
  direct (Call _ (Optional x) _ _) = asserted x
  direct (Call _ x _ _) = asserted x
  direct (Chain _ _ x) = direct x
  direct _ = false
  begins (Call _ x _ _) = begins x
  begins (Index _ x _) = begins x
  begins (Member _ x _) = begins x
  begins (Optional x) = begins x
  begins (Chain _ _ x) = begins x
  begins (Binary _ _ _ x _) = begins x
  begins (Conditional _ x _ _) = begins x
  begins x = asserted x
expressionStatement _ _ end = end

switchStatement :: Boolean -> Cursor -> Parsed Stmt
switchStatement inFunction c =
  let subject = Iteration.sequenceExpr expression (expect "(" c)
  in clauses subject.node Nil 0 (expect "{" (expect ")" subject.rest))
  where
  clauses subject acc defaults cur
    | failed cur || eof cur || token cur == "}" =
        done (Switch subject (A.fromFoldable (List.reverse acc))) (expect "}" cur)
    | token cur == "case" || token cur == "default" =
        let fallback = token cur == "default"
            checked = if fallback && defaults == 1 then issue 1113
              "A 'default' clause cannot appear more than once in a 'switch' statement." cur else cur
            label = if fallback then done (Missing (index cur)) (nextKeyword checked) else expression (nextKeyword checked)
            body = statementList true inFunction (Just (index c)) [] (expect ":" label.rest)
            clause = { at: index (next checked), test: label.node, body: body.node }
        in clauses subject (Cons clause acc) (if fallback then defaults + 1 else defaults) body.rest
    | otherwise = done (Switch subject (A.fromFoldable (List.reverse acc))) (syntaxError 1130 "'case' or 'default' expected." cur)

tryStatement :: Boolean -> Boolean -> Cursor -> Parsed Stmt
tryStatement inFunction hasTry c =
  let block cur = statements true inFunction (expect "{" cur)
      alreadyFailed = case (history c).cold.syntaxErrors of
        Cons err _ -> err.at == S.start (stream c) (index c)
        _ -> false
      attempt = if hasTry then block c
                else if alreadyFailed then done [] c
                else done [] (syntaxError 1005 "'try' expected." c)
      caught = if token attempt.rest == "catch" then handler inFunction (next attempt.rest)
               else done Nothing attempt.rest
      cleanup = if token caught.rest == "finally" then block (next caught.rest)
                else case caught.node of
                  Nothing | not (failed caught.rest) -> done [] (syntaxError 1472 "'catch' or 'finally' expected." caught.rest)
                  _ -> done [] caught.rest
  in done (Try attempt.node caught.node cleanup.node) cleanup.rest

handler :: Boolean -> Cursor -> Parsed (Maybe CatchClause)
handler inFunction c =
  let bound = token c == "("
      id = next c
      ann = if not bound then done TInfer c
            else if token id == ")" then done TInfer (syntaxError 1003 "Identifier expected." id)
            else annotation (Names.binding id)
      start = next ann.rest
      init = if bound && token ann.rest == "=" then
               let marked = if peek id /= ":" then issue 1197
                     "Catch clause variable cannot have an initializer." start else start
               in expression marked
             else done (Missing (index start)) ann.rest
      body = statements true inFunction (expect "{" (if bound then expect ")" init.rest else init.rest))
  in done (Just { at: index id, name: if bound then token id else "", ty: ann.node
                , typeAt: index id + 2, init: init.node, body: body.node }) body.rest

variable :: Cursor -> Parsed Stmt
variable c
  | eof (next c) || A.elem (peek c) [";", "}"] = done (Block [])
      (semi (issueAfter (index c) 1123 "Variable declaration list cannot be empty." (next c)))
  | otherwise = declarator (token c) (next c)

-- Export modifiers fix the public type at the declaration. An inferred
-- empty array here has the same contract as an explicit never[], unlike
-- a local later included in an export list.
directExport :: Stmt -> Stmt
directExport (Var at storage name TInfer value) = Var at storage name ty value
  where
  ty = case value of
    ArrayLit _ [] -> TArray TNever
    Missing _ | storage == "var" || storage == "let" -> TAny
    Literal _ _ TNull -> TNull
    Literal _ _ TUndefined -> TUndefined
    _ -> TInfer
directExport node = node

exportNames :: Stmt -> String -> Cursor -> Cursor
exportNames (Alias _ name _ _ _) _ c = addExportAs Exposed.TypeName name c
-- Top-level exported var declarations cannot merge as two exports.
-- Ordinary script vars and repeated members of a namespace may merge.
exportNames (Var at storage name TInfer (Missing _)) id c
  | storage == "var" || storage == "let" =
      -- A direct export has no local evolving type. Its public contract
      -- must be known before importers can inspect the declaration.
      exportNames (Var at storage name TAny (Missing at)) id
        (issueAt at 7005 ("Variable '" <> name <> "' implicitly has an 'any' type.") c)
exportNames (Var at storage name _ _) _ c@(Cursor s i d keep f h)
  | (storage == "var" || storage == "ambient-var") && h.namespaceDepth == 0 =
      let conflict pos = issueAt pos 2323 ("Cannot redeclare exported variable '" <> name <> "'.")
          checked = case Map.lookup name h.cold.exportedVars of
            Nothing -> Cursor s i d keep f (h { cold = h.cold { exportedVars = Map.insert name at h.cold.exportedVars } })
            Just previous | previous < 0 -> conflict at c
            Just previous ->
              let marked = Cursor s i d keep f (h { cold = h.cold { exportedVars = Map.insert name (-1) h.cold.exportedVars } })
              in conflict at (conflict previous marked)
      in addExportAs Exposed.ValueName name checked
  | otherwise = addExportAs Exposed.ValueName name c
exportNames (Function _ name _ _ _ _ _) _ c = addExportAs Exposed.ValueName name c
exportNames (Class cls) _ c = addExport cls.name c
exportNames (Destructure _ pattern _ _) _ c = foldl (\cur b -> addExportAs Exposed.ValueName b.name cur) c (bindings pattern)
exportNames _ nameAt c = addExport nameAt c

declarator :: String -> Cursor -> Parsed Stmt
declarator storage id | Names.keyword (token id) =
  let word = token id
      reason = if storage == "let" then issueAt (index id - 1) 1440 "Variable declaration not allowed at this location." id
               else issue 1389 ("'" <> word <> "' is not allowed as a variable declaration name.") id
      after = case word of
        "class" -> issue 1005 "'{' expected." (next reason)
        "enum" -> issue 1003 "Identifier expected." (next reason)
        "function" -> issue 1003 "Identifier expected." (next reason)
        "if" -> issue 1005 "'(' expected." (next reason)
        _ -> next reason
      rest = if token after == "=" then (expression (next after)).rest else after
  in done (Block []) (semi rest)
declarator storage id =
  let result = Iteration.declarator expression expression storage id
      after = case result.node of
        Var _ _ key _ (Arrow _ _ _ _ spec _) | spec.ownsNewTarget -> addQuery key result.rest
        _ -> result.rest
  in done result.node (declarationEnd true after)

-- A dot after a complete declaration cannot join an expression to a
-- type. In a variable list the parser expects a comma, then tries to
-- read another binding. A type alias instead ends the statement and
-- resumes at the next expression. Keep later syntax errors in the file.
declarationEnd :: Boolean -> Cursor -> Cursor
declarationEnd variableList c = case unit of
  _
    | failed c || variableList && token c == "," -> c
    | token c == ";" -> next c
    | eof c || token c == "}" -> c
    -- A missing operand, as in an incomplete type query, already
    -- reported this token. Let it start a fresh statement.
    | Cons err _ <- (history c).cold.syntaxErrors, err.at == S.start (stream c) (index c) -> c
    | token c == "." || token c == "?." ->
        if lineBreak c then next (syntaxError 1128 "Declaration or statement expected." c)
        else
          let member = next (expected c)
          in if not variableList || kind member /= "identifier" then member
             else if Names.keyword (token member) then
               syntaxError 1389 ("'" <> token member <> "' is not allowed as a variable declaration name.") member
             else declarationEnd true (binding member)
    | lineBreak c -> c
    | variableList && token c == "function" -> expected c
    | variableList && token c == "=>" -> next (syntaxError 1005 "';' expected." c)
    | variableList && kind c == "identifier" && token c /= "of" && not (Names.keyword (token c)) ->
        declarationEnd true (binding (expected c))
    -- After a complete initializer a colon cannot start a type
    -- annotation. Recover at the next binding or expression.
    | variableList && token c == ":" ->
        let start = next (expected c)
        in case token start of
          "=>" -> next (syntaxError 1005 "';' expected." start)
          ";" -> next start
          _ | eof start || token start == "}" -> start
            | Names.keyword (token start) -> syntaxError 1389 ("'" <> token start <> "' is not allowed as a variable declaration name.") start
            | kind start == "identifier" || A.elem (token start) ["{", "["] -> declarationEnd true (binding start)
            | otherwise -> syntaxError 1134 "Variable declaration expected." start
    | variableList && kind c == "invalid" ->
        let skipInv cur = if kind cur == "invalid" then skipInv (next cur) else cur
            afterInv = skipInv c
            drain cur
              | failed cur || eof cur || lineBreak cur || token cur == ";" || token cur == "}" = cur
              | otherwise = drain (next (syntaxError 1134 "Variable declaration expected." cur))
        in if eof afterInv || lineBreak afterInv || token afterInv == ";" || token afterInv == "}" then afterInv
           else if kind afterInv == "identifier" then next afterInv
           else drain afterInv
    | variableList && token c == "delete" -> syntaxError 1005 "';' expected." c
    | variableList && (token c == "-" || token c == "~") -> syntaxError 1005 "',' expected." c
    | variableList && token c == "]" ->
        let after = next (expected c)
        in if token after == "=" then next (syntaxError 1128 "Declaration or statement expected." after)
           else if not (eof after) && not (lineBreak after) && token after /= ";" && token after /= "}" && kind after /= "identifier" && token after /= "{" && token after /= "["
           then next (syntaxError 1134 "Variable declaration expected." after)
           else after
    | token c == "(" -> expected c
    | otherwise -> semi c
  where
  expected at = syntaxError 1005 (if variableList then "',' expected." else "';' expected.") at
  binding at = (Iteration.declarator expression expression "" at).rest

ambient :: Cursor -> Cursor -> Parsed Stmt
ambient start c = case token c of
  word | (word == "namespace" || word == "module"), Just invalid <- invalidNamespace c -> invalid
  "global" | peek c == "{" -> namespaceDecl (statements true false) start c
  "module" | kind id == "string" || kind id == "identifier" -> namespaceDecl (statements true false) start id
  "namespace" -> namespaceDecl (statements true false) start id
  "abstract" | peek c == "class" -> classDecl functionStatements expression prefix decoratorList true start c
  "class" -> classDecl functionStatements expression prefix decoratorList true start c
  "function" ->
    let generics = typeParameters (name id)
        ps = parameters generics.rest
        ret = returnAnnotation ps.node ps.rest
        ty = TFunction generics.node ps.node ret.node
    in if token ret.rest == "{" && not (failed ret.rest) then
         let body = functionBody false false (statements true true)
               (next (issue 1183 "An implementation cannot be declared in ambient contexts." ret.rest))
             signature = { at: returnToken ps.rest, async: false, generator: false, declaration: true, dynamicThis: false, ownsNewTarget: true, concise: false, self: Nothing }
             fn = Function (index id) (token id) generics.node ps.node ret.node
               { signature, overload: false, exported: token start == "export" } body.node
         in done fn (eraseDeclaration start body.rest)
       else binding ty ret.rest
  "interface" -> alias true start id
  "type" -> alias false start (if lineBreak id then issue 1142 "Line break not permitted here." id else id)
  storage | A.elem storage ["const", "let", "var"] && A.elem (token id) ["[", "{"] ->
    let pattern = bindingPattern expression storage id
        ann = annotation pattern.rest
        finish value rest =
          let after = declarationEnd true rest
          in done (Destructure ambientStorage pattern.node ann.node value) (eraseDeclaration start after)
    in if token ann.rest /= "=" then finish (Missing (index ann.rest)) ann.rest else
         let value = expression (next ann.rest)
         in finish value.node (ambientInitializer (storage == "const" && token pattern.rest /= ":") ann.rest value)
  storage | storage == "const" || storage == "let" || storage == "var" ->
    let declaration = ambientVariable ambientStorage id
    in done declaration.node (eraseDeclaration start declaration.rest)
  _ -> done (Block []) (unsupported "this ambient declaration" c)
  where
  id = if token c == "function" && peek c == "*" then
         next (issue 1221 "Generators are not allowed in an ambient context." (next c))
       else next c
  ambientStorage = case token c of
    "function" -> "ambient-fn"
    "let" -> "ambient-let"
    "var" -> "ambient-var"
    _ -> "ambient"
  binding ty rest =
    let storage = ambientStorage
        after = if storage == "ambient-fn" then semi rest else declarationEnd true rest
    in done (Var (index id) storage (token id) ty (Missing (index rest))) (eraseDeclaration start after)

-- Every declarator in an ambient variable list follows the same rules.
-- Leave a comma for the statement parser to publish the next binding.
ambientVariable :: String -> Cursor -> Parsed Stmt
ambientVariable storage id =
  let marker = name id
      after = if token marker == "!" && not (lineBreak marker)
              then next (issue 1255 "A definite assignment assertion '!' is not permitted in this context." marker)
              else marker
      ann = annotation after
      finish value rest = done (Var (index id) storage (token id) ann.node value) (declarationEnd true rest)
  in if token ann.rest /= "=" then finish (Missing (index ann.rest)) ann.rest else
       let value = expression (next ann.rest)
       in finish value.node (ambientInitializer (storage == "ambient" && peek id == "=") ann.rest value)

functionDecl :: Cursor -> Boolean -> Cursor -> Parsed Stmt
functionDecl start async head =
  let generator = token head == "*"
      id = eat "*" head
      after = if token id == "(" then syntaxError 1003 "Identifier expected." id else Names.binding id
  in functionWithName start async generator id after

functionWithName :: Cursor -> Boolean -> Boolean -> Cursor -> Cursor -> Parsed Stmt
functionWithName start async generator id a =
  let generics = typeParameters a
      ps = functionBody async generator (parametersWith expression) (erase a generics.rest)
      ret = returnAnnotation ps.node ps.rest
      signature = { at: returnToken ps.rest, async, generator, declaration: true, dynamicThis: false, ownsNewTarget: false, concise: false, self: Nothing }
      make overload usesTarget = Function (index id) (token id) generics.node ps.node ret.node
        { signature: signature { ownsNewTarget = usesTarget }, overload, exported: token start == "export" }
  in if token ret.rest == "=>" then
       done (make false false []) (problem 1144 "'{' or ';' expected." ret.rest)
     else if token ret.rest /= "{" && (token ret.rest == ";" || eof ret.rest || lineBreak ret.rest || token ret.rest == "}") then
       let after = eraseDeclaration start (semi ret.rest)
           checked = if generator then issueAt (index id - 1) 1222 "An overload signature cannot be declared as a generator." after else after
       in done (make true false []) checked
     else
       let body = functionBody async generator (functionStatements ps.node) (expect "{" ret.rest)
           usesTarget = (history body.rest).cold.lastNewTarget >= index id
           after = if usesTarget then addQuery (token id) (endTargetScope id body.rest) else body.rest
       in done (make false usesTarget body.node) after

alias :: Boolean -> Cursor -> Cursor -> Parsed Stmt
alias isInterface start id | isInterface && token id == "{" =
  done (Alias (index id) "" [] { at: index id, ty: TObject [] } true) (problem 1438 "Interface must be given a name." id)
alias isInterface start id =
  let checked = if isInterface then Names.typeName 2427 "Interface" id else Names.typeName 2457 "Type alias" id
      generics = declarationParameters true false (name checked)
      begin = if isInterface then generics.rest else expect "=" generics.rest
      ty = if isInterface then interfaceBody begin
           else if token begin == "intrinsic" && token (next begin) /= "." && token (next begin) /= "<" then
             done TAny (issueAt (index begin) 2795 "The 'intrinsic' keyword can only be used to declare compiler provided intrinsic types." (next begin))
           else parseType begin
      body = { at: index (eat "readonly" begin), ty: ty.node }
      after = if isInterface then ty.rest else declarationEnd false ty.rest
  in done (Alias (index id) (token id) generics.node body isInterface) (eraseDeclaration start after)

interfaceBody :: Cursor -> Parsed Type
interfaceBody c
  | token c == "extends" || token c == "implements" =
      let bases = interfaceBases expression c
          own = fields (expect "{" bases.rest)
      in if A.null bases.node then own
         else done (TIntersection (A.snoc bases.node own.node)) own.rest
  | otherwise = fields (expect "{" c)
