module Typurs.Parser (parse, parseWithEnums) where

import Prelude
import Data.Array as A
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
import Typurs.Literal (unquote)
import Typurs.Parser.EnumConstant (operator, decimal, literal, parseNumber)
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
import Typurs.Syntax (Condition, CatchClause, TypeArg, TypeParam, Type(..), Expr(..), Stmt(..), Property, Param)

parse :: Boolean -> Boolean -> Boolean -> Boolean -> S.Stream -> Parsed (Array Stmt)
parse = parseWithEnums Map.empty

-- Retry only a failed qualified enum initializer, after its imports have
-- been bound. A negative scope identifies the imported constants.
parseWithEnums :: Map.Map (Tuple Int String) EnumGroup -> Boolean -> Boolean -> Boolean -> Boolean -> S.Stream -> Parsed (Array Stmt)
parseWithEnums groups keep declarationFile reservedAngles allowDefer s =
  let start = initial signatureInitializer keep declarationFile reservedAngles allowDefer s
      seeded = case start of
        Cursor input i d emit h | not (Map.isEmpty groups) -> Cursor input i d emit (h { enumGroups = groups })
        _ -> start
      result = statements false false seeded
  -- A cached tree already contains the folded constants. The lookup
  -- table is needed only while reading subsequent declarations.
  in case result.rest of
    Cursor stream' i d emit h | not (Map.isEmpty h.enumGroups && List.null h.issues) ->
      -- Enum name recovery is for binding only. Restore the first fatal
      -- diagnostic before the tree can be cached or sent to the emitter.
      let first acc issue = if issue.code == 90001 then issue else acc
          fatal = foldl first h.problem h.issues
      in result { rest = Cursor stream' i d emit (h { enumGroups = Map.empty, problem = fatal }) }
    _ -> result

-- Even under noCheck an initializer in a type member must parse as
-- an assignment expression. Keep its syntax diagnostics, but discard
-- imports and edits from this erased part of the declaration.
signatureInitializer :: Cursor -> Cursor
signatureInitializer (Cursor s i d keep h) =
  case (expression (Cursor s i d false h)).rest of
    Cursor _ end _ _ result -> Cursor s end d keep
      (h { problem = result.problem, recovery = result.recovery, syntaxErrors = result.syntaxErrors })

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
  | token c == "yield" && ((history c).allowYield || not (lineBreak (next c)) &&
      A.elem (kind (next c)) ["identifier", "number", "string", "template", "templateHead"]) =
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
    | op == "**", Unary at prefixOp _ <- lhs.node, at == start
    , A.elem prefixOp ["+", "-", "!", "~", "typeof", "void", "await", "delete"] ->
        let message = "A unary expression with the '" <> prefixOp <> "' operator is not allowed in the left-hand side of an exponentiation expression. Consider enclosing the expression in parentheses."
        in done lhs.node (case c of
          Cursor tokens _ depth keep h -> problem 17006 message (Cursor tokens start depth keep h))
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
              | op == ">>>" = next (next (next c))
              | power == 10 = next (next c)
              | op == "in" || op == "instanceof" = next (keywordAt c)
              | otherwise = next c
            rhs = binaryWith allowIn (if power == 1 || op == "**" then power else power + 1) operand
            checked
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
prefix c = case unit of
  _
    | failed c -> done (Missing (index c)) c
    | op == "new" -> postfix (index c) (construct argument atom taggedTemplate (keywordAt c))
    | op == "await" && not (history c).allowAwait &&
        (lineBreak (next c) || not (A.elem (kind (next c)) ["identifier", "number", "string", "template", "templateHead"])) ->
        postfix (index c) (atom c)
    | (op == "++" || op == "--") && A.elem (peek c) ["delete", "void", "typeof"] ->
        done (Missing (index c)) (problem 1109 "Expression expected." (next c))
    | op == "await" || op == "++" || op == "--" || op == "!" || op == "-" || op == "+" || op == "~" || op == "typeof" || op == "void" || op == "delete" ->
        let operand = binary 14 (next (keywordAt c))
        in done (Unary (index c) op operand.node) operand.rest
    | op == "async" && not (lineBreak (next c)) && peek c /= "=>" ->
        let head = next c
        in case token head of
          "function" -> postfix (index c) (functionExpression true (index c) (next head))
          _ | kind head == "identifier" && peek head == "=>" ->
            arrowBody true (index c) [] [singleParam head] TInfer 0 (next (Names.binding head))
          _ | token head == "(" || token head == "<" ->
            let arrow = signatureHead true head
            in if not (failed arrow.rest) && token arrow.rest == "=>" then
                 arrowBody true (index c) arrow.node.generics arrow.node.params arrow.node.result arrow.node.returnAt (next arrow.rest)
               else postfix (index c) (atom c)
          _ -> postfix (index c) (atom c)
    | op == "(" || op == "<" ->
        let arrow = signatureHead true c
        in if not (failed arrow.rest) && token arrow.rest == "=>" then
             arrowBody false (index c) arrow.node.generics arrow.node.params arrow.node.result arrow.node.returnAt (next arrow.rest)
           else if op == "(" && (history arrow.rest).problem.code == 1110 && token arrow.rest == "=>" &&
                   (history arrow.rest).problem.at < index arrow.rest then
             done (Missing (index c)) arrow.rest
           else if op == "<" then
             let asserted = parseType (next c)
                 value = if (history c).reservedAngles then
                   issueAt (index c) 7059 (reservedMessage <> "Use an `as` expression instead.") (expect ">" asserted.rest)
                   else expect ">" asserted.rest
                 -- Erasure can turn an expression into a block or declaration.
                 -- A newline after the assertion can also terminate a return.
                 -- An assignment, argument or array element already expects
                 -- an expression. In those positions a literal cannot be
                 -- mistaken for a block, including after a line break.
                 expressionContext = index c > 0 &&
                   A.elem (S.lexeme (stream c) (index c - 1)) ["=", "(", "[", ",", "?"]
                 group = not expressionContext && case token value of
                   "{" -> true
                   "function" -> true
                   "class" -> true
                   "async" | peek value == "function" -> true
                   _ -> lineBreak value
                 start = replaceSpan c value (if group then "(" else "")
                 operand = binary 14 start
                 after = if group then closeGroup operand.rest else operand.rest
                 -- An incompatible conversion points at the assertion.
                 -- A const assertion instead checks its operand.
                 site = case asserted.node of
                   TNamed _ "const" [] -> index asserted.rest + 1
                   _ -> index c
             in done (Cast site operand.node asserted.node) after
           else
             let inside = Iteration.sequenceExpr expression (next c)
                 grouped = case inside.node of
                   Chain _ _ value -> Chain (index c) true value
                   other -> other
             in postfix (index c) (done grouped (assertionGroup c inside.node (expect ")" inside.rest)))
    | kind c == "identifier" && peek c == "=>" ->
        arrowBody false (index c) [] [singleParam c] TInfer 0 (next (Names.binding c))
    | otherwise -> postfix (index c) (atom c)
  where
  op = token c

-- Erasing a type assertion often leaves a redundant grouping. Restrict
-- removal to expression contexts where the operand is already atomic.
-- Chains, operators and arrow functions can change their meaning.
assertionGroup :: Cursor -> Expr -> Cursor -> Cursor
assertionGroup (Cursor s i _ true _) expr end@(Cursor _ j depth true h) =
  if j > i + 2 && not (failed end) && asserted expr && (bareName || (i > 0 && context)) then
      -- Erasure must leave a token boundary in 'typeof(x as T)'
      -- and 'extends(Base as Constructor)', even without trivia.
      let space = keyword && S.end s (i - 1) == S.start s i
          open = { lo: S.start s i, hi: S.end s i, text: if space then " " else "" }
          close = { lo: S.start s (j - 1), hi: S.end s (j - 1), text: "" }
          insert acc (Cons e es) | e.lo >= open.hi = insert (Cons e acc) es
          insert acc edits = foldl (flip Cons) (Cons open edits) acc
      in Cursor s j depth true (h { edits = Cons close (insert Nil h.edits) })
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
  context =
    (keyword || A.elem previous ["=", "(", "[", ",", "?", ":", "=>", "==", "!=", "===", "!==", "+"] ||
     A.elem previous ["{", ";"] && A.elem (S.lexeme s (i + 1)) ["super", "this"] ||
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
closeGroup c@(Cursor s i d true h) | not (failed c) && i > 0 =
  let pos = S.end s (i - 1)
  in Cursor s i d true (h { edits = Cons { lo: pos, hi: pos, text: ")" } h.edits })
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
        [{ constraint: TInfer }] | arrow && (history c).reservedAngles &&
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
      let block = functionBody async false (statements true true) (next c)
      in done (Arrow at generics ps result { at: returnAt, async, generator: false, declaration: false, dynamicThis: false, concise: false, self: Nothing } block.node) block.rest
  | otherwise =
      let body = functionBody async false expression c
      in done (Arrow at generics ps result { at: returnAt, async, generator: false, declaration: false, dynamicThis: false, concise: true, self: Nothing } [Return (index c) body.node]) body.rest

atom :: Cursor -> Parsed Expr
atom original = case unit of
  _
    | token c == "import" && peek c == "." ->
        let key = next (next c)
            after = name key
            callee = if token after == "?." then next after else after
            called = token callee == "(" || token callee == "<" && token (typeArguments callee).rest == "("
            detail = "'" <> token key <> "' is not a valid meta-property for keyword 'import'. Did you mean 'meta'"
            invalid = done (Identifier (index c) "#invalidImport")
        in case after of
          Cursor s j depth keep h | token key == "meta" ->
            done (Identifier (index c) "import.meta") (Cursor s j depth keep (h { meta = Cons (index c) h.meta }))
          _ | token key == "defer" && called -> done (Identifier (index c) "import.defer") after
            | token key == "defer" -> invalid (issueAfter (index key) 1005 "'(' expected." after)
            | called -> invalid (issueAt (index key) 18061 (detail <> " or 'defer'?") after)
            | otherwise -> invalid (issueAt (index key) 17012 (detail <> "?") after)
    | token c == "import" && peek c /= "(" && peek c /= "<" ->
        done (Missing (index c)) (problem 1109 "Expression expected." c)
    | token c == "class" -> classExpression (statements true true) expression prefix c
    | token c == "function" -> functionExpression false (index c) (next c)
    | token c == "{" ->
        let fields = objectProperties (next c)
        in done (ObjectLit (index c) fields.node) fields.rest
    | token c == "[" ->
        let elems = separated "]" element (next c)
        in done (ArrayLit (index c) elems.node) elems.rest
    | token c == "true" || token c == "false" -> literal TBoolean
    | token c == "null" -> literal TNull
    | token c == "undefined" -> literal TUndefined
    | kind c == "number" -> literal TNumber
    | kind c == "string" -> literal TString
    | kind c == "template" -> done (Literal (index c) (token c) TString) (nextChunk c)
    | kind c == "templateHead" -> template false c
    | kind c == "regex" -> literal (TNamed (index c) "RegExp" [])
    | kind c == "identifier" && not (statementKeyword (token c)) ->
        done (Identifier (index c) (token c)) (Names.reference c)
    | otherwise -> done (Missing (index c)) (problem 1109 "Expression expected." c)
  where
  c
    | S.escapedIdentifier (stream original) (index original) && Names.keyword (token original) = keywordAt original
    | otherwise = original
  literal ty = done (Literal (index c) (token c) ty) (next c)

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
    let expr = expression c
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
       methodExpression async generator at (Just { at: index start, name: token start }) (Names.binding start)
     else methodExpression async generator at Nothing start

methodExpression :: Boolean -> Boolean -> Int -> Maybe { at :: Int, name :: String } -> Cursor -> Parsed Expr
methodExpression async generator at self c =
  let signature = functionBody async generator (signatureHead false) c
      fn = signature.node
      body = functionBody async generator (statements true true) (expect "{" signature.rest)
  in done (Arrow at fn.generics fn.params fn.result { at: fn.returnAt, async, generator, declaration: false, dynamicThis: true, concise: false, self } body.node) body.rest

element :: Cursor -> Parsed Expr
element c | token c == "," = done (Missing (index c)) c
element c = argument c

argument :: Cursor -> Parsed Expr
argument c | token c == "..." =
  let value = expression (next c)
  in done (Spread (index c) value.node) value.rest
argument c =
  let value = expression c
  in if not (failed value.rest) then value
     else if token c == ";" then done (Missing (index c)) (problem 1005 "')' expected." c)
     else if token c == "," || statementKeyword (token c) then
       done (Missing (index c)) (problem 1135 "Argument expression expected." c)
     else value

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
          Cursor s i d keep h | Just { head, tail } <- A.uncons missing ->
            let rest = if failed end then A.snoc tail h.problem <> h.recovery else tail
            in done acc (Cursor s i d keep (h { problem = head, recovery = rest }))
          _ -> done acc end
    | otherwise =
        let p = property c
            more = A.snoc acc p.node
            after = p.rest
        in if failed after then loop more missing after
           else if token after == "," then loop more missing (next after)
           else if token after == ";" && not (lineBreak after) then
             let err = { at: index after, site: -1, code: 1005, message: "',' expected." }
             in loop more (A.snoc missing err) (next after)
           else if token after == "}" then loop more missing after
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
      -- Keep the compact representation for literal and qualified keys.
      -- Other expressions run in the enclosing scope, before the value.
      keyPart
        | not bracket = { computed: TInfer, keyExpr: Nothing, rest: c }
        | otherwise =
            let simple = computedKey (next c)
            in if not (failed simple.rest) then { computed: simple.node, keyExpr: Nothing, rest: simple.rest }
               else
                 let parsed = expression (next c)
                     after = expect "]" parsed.rest
                 in { computed: TInfer, keyExpr: Just parsed.node, rest: after }
      key = case keyPart.computed of
        TQuery _ root path -> joinWith "." (A.cons root path)
        TLiteral _ _ -> propertyName (next c)
        _ -> propertyName c
      query = case keyPart.computed of
        TQuery _ _ _ -> keyPart.computed
        _ -> TInfer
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
      value = if method || generator || accessor /= "" then methodExpression async generator (index c) Nothing a
              else if token a == ":" then expression (next a)
              -- Object literals and assignment patterns share a cover
              -- grammar. Only the enclosing expression decides validity.
              else if token a == "=" && kind c == "identifier" then expression c
              else done (Identifier (index c) key)
                (if kind c /= "identifier" then expect ":" a
                 else if index a > index c + 1 then a else Names.reference c)
  in done { at: index c, name: key, numeric, computed: query, keyExpr: keyPart.keyExpr, accessor, method, value: value.node } (report false root value.rest)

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
        | deferred && not (history rest).allowDefer = deferError at rest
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
postfix start = continue false
  where
  continue active p =
    let c = p.rest
        guarded = token c == "?."
        nextToken = if guarded then next c else c
        owner = if guarded then Optional p.node else p.node
        resume = continue (active || guarded)
        result = if active then done (Chain start false p.node) c else p
        call ts cur =
          let args = separated ")" argument (next cur)
              -- Both forms evaluate to the same module namespace promise.
              -- Retain the actual opening parenthesis for literal detection
              -- even for a deferred, optional or generic import call.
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
              tag = if active then Chain start false p.node else p.node
          in continue false (taggedTemplate start tag ts checked)
    in case token nextToken of
      _ | failed c -> p
      "[" ->
        let key = elementKey expression nextToken
        in resume (done (Index start owner key.node) (expect "]" key.rest))
      "(" -> call [] nextToken
      _ | isTag nextToken -> tagged [] nextToken
      "<" ->
        let ts = typeArguments nextToken
        in if not (failed ts.rest) && token ts.rest == "(" then call ts.node (erase nextToken ts.rest)
           else if not (failed ts.rest) && isTag ts.rest then tagged ts.node (erase nextToken ts.rest)
           else if not (failed ts.rest) && token ts.rest == "." then
             done p.node (problem 1477 "An instantiation expression cannot be followed by a property access." nextToken)
           else if guarded then done p.node (expect "(" ts.rest)
           else result
      _ | guarded || token c == "." ->
        let key = next c
        in if guarded && CU.take 1 (token key) == "#" then
             done p.node (problem 18030 "An optional chain cannot contain private identifiers." key)
           else resume (done (Member (index key) owner (token key)) (name key))
      "!" | not (lineBreak c) ->
        resume (done (Unary (index c) "nonNull" owner) (erase c (next c)))
      op | (op == "++" || op == "--") && not (lineBreak c) ->
        done (Unary start ("post" <> op) result.node) (next c)
      _ -> result

statements :: Boolean -> Boolean -> Cursor -> Parsed (Array Stmt)
statements nested inFunction = statementList nested inFunction Nothing

statementList :: Boolean -> Boolean -> Maybe Int -> Cursor -> Parsed (Array Stmt)
statementList nested inFunction caseScope start = loop Nil false start
  where
  scope = case caseScope of
    Just block -> block
    Nothing -> index start
  -- Ambient bodies allow declarations only. Report the first statement
  -- in each body, including a standalone semicolon after a declaration.
  ambientBody = topLevel start && (history start).declarationFile
  declarationStart c = A.elem (token c)
    ["declare", "export", "import", "interface", "type", "class", "abstract",
     "enum", "namespace", "module", "global", "function", "const", "var", "let"]
  checked c
    | not ambientBody && topLevel c && (history c).namespaceDepth > 0 && token c == "export" =
        case peek c of
          "default" -> issueAt (if defaultDeclaration (next (next c)) then index c + 1 else index c)
            1319 "A default export can only be used in an ECMAScript-style module." c
          "=" -> issue 1063 "An export assignment cannot be used in a namespace." c
          _ | A.elem (token (eat "type" (next c))) ["{", "*"] -> issue 1194 "Export declarations are not permitted in a namespace." c
          _ -> c
    | ambientBody && (history c).namespaceDepth > 0 && token (eat "export" c) == "declare" =
        issueAt (index (eat "export" c)) 1038 "A 'declare' modifier cannot be used in an already ambient context." c
    | otherwise = c
  loop acc reported c
    | failed c = finish acc c
    | Just _ <- caseScope, (token c == "case" || token c == "default" || token c == "}") = finish acc c
    | nested && token c == "}" = finish acc (next c)
    | token c == "." || token c == "}" || token c == ")" || token c == "]" || token c == "else" =
        finish acc (problem 1128 "Declaration or statement expected." c)
    | eof c = finish acc (if nested then expect "}" c else c)
    -- A new export declaration may immediately follow a variable
    -- statement with a missing name. Keep the export for the outer loop.
    | peek c == "export" && A.elem (token c) ["const", "var"]
      && (declarationStart (next (next c)) || A.elem (token (next (next c))) ["as", "default", "*", "{", "="]) =
        loop acc reported (syntaxError 1389 "'export' is not allowed as a variable declaration name." (next c))
    | peek c == "export" && token (next (next c)) == "as" && not (lineBreak (next c))
      && A.elem (token c) ["public", "private", "protected", "static", "declare", "readonly", "abstract", "async"] =
        loop acc reported (erase c (next (issue 1184 "Modifiers cannot appear here." c)))
    | ambientBody && not reported && not (declarationStart c) =
        loop acc true (issue 1036 "Statements are not allowed in ambient contexts." c)
    | token c == ";" = loop acc reported (next c)
    | (token c == "export" || token c == "abstract") && peek c == token c =
        let duplicate = issueAt (index c + 1) 1030 ("'" <> token c <> "' modifier already seen.") c
        in loop acc reported (erase c (next duplicate))
    | not (topLevel c) && token c == "export" && declarationStart (next c) =
        loop acc reported (erase c (next (issue 1184 "Modifiers cannot appear here." c)))
    | token c == "readonly" && declarationStart (next c) && not (lineBreak (next c)) =
        loop acc reported (erase c (next (issue 1024 "'readonly' modifier can only appear on a property declaration or index signature." c)))
    | token c == "abstract" && peek c /= "class" && declarationStart (next c) && not (lineBreak (next c)) =
        loop acc reported (erase c (next (issue 1242 "'abstract' modifier can only appear on a class, method, or property declaration." c)))
    | token c == "async" && peek c /= "function" && declarationStart (next c) && not (lineBreak (next c)) =
        loop acc reported (erase c (next (issue 1042 "'async' modifier cannot be used here." c)))
    | A.elem (token c) ["public", "private", "protected", "static"]
      && kind (next c) == "identifier" && not (lineBreak (next c)) && precedence (peek c) == 0 =
        let skip p = if A.elem (token p) ["public", "private", "protected", "static"] then skip (next p) else p
            checkedModifier = issue 1044 ("'" <> token c <> "' modifier cannot appear on a module or namespace element.") c
            after = skip (next checkedModifier)
        in if declarationStart after || asyncFunction after then loop acc reported (erase c after)
           else finish acc (problem 1128 "Declaration or statement expected." c)
    | (topLevel c && (token (eat "export" c) == "declare" || (history c).declarationFile)
       || token (eat "export" c) == "const")
      && token (eat "const" (eat "declare" (eat "export" c))) == "enum" =
        let result = enumDecl scope false c (next (keywordAt (eat "const" (eat "declare" (eat "export" (checked c))))))
        in loop (foldl (flip Cons) acc result.node) reported (erase c result.rest)
    | token c == "enum" || (token c == "export" && peek c == "enum" && topLevel c) =
        let id = next (keywordAt (eat "export" c))
            result = enumDecl scope true c id
            rest = if token c == "export" && (history c).namespaceDepth > 0 then addMember c (token id) result.rest else result.rest
        in loop (foldl (flip Cons) acc result.node) reported rest
    | otherwise =
        let p = statement inFunction (checked c)
            rest = if (index p.rest) <= (index c) then problem 1128 "Declaration or statement expected." p.rest else p.rest
        in if token rest == "," && not (failed rest) then
             case p.node of
               Destructure storage _ _ _ -> more reported (Cons p.node acc) storage (token c == "export") rest
               Var _ storage _ _ _ -> more reported (Cons p.node acc) storage (token c == "export") rest
               _ -> loop (Cons p.node acc) reported rest
           else loop (Cons p.node acc) reported rest

  more reported acc _ _ comma
    | eof (next comma) || A.elem (peek comma) [";", "}"] || lineBreak (next comma) && Names.keyword (peek comma) =
        loop acc reported (semi (next (issue 1009 "Trailing comma not allowed." comma)))
  more reported acc storage exported comma =
    let id = next comma
        p = declarator storage id
        rest = if A.elem storage ["ambient", "ambient-let", "ambient-var"] then erase comma p.rest else p.rest
        published = case p.node of
          Destructure _ _ _ _ | exported && (history comma).namespaceDepth > 0 -> addMember id "" rest
          _ -> rest
        after = if exported then exportNames p.node (token id) published else published
        nodes = Cons (if exported then directExport p.node else p.node) acc
    in if token after == "," && not (failed after) then more reported nodes storage exported after
       else loop nodes reported after

  finish acc c@(Cursor s i d keep h) =
    let body = A.fromFoldable (List.reverse acc)
        implicit issue = issue.code == 7008 && issue.at >= index start
    in if not (any implicit h.issues) then done body c else
        let sites = (foldl collect { seen: Set.empty, repeated: Set.empty } body).repeated
            retain issue = issue.code /= 7008 || not (Set.member issue.at sites)
        in if Set.isEmpty sites then done body c
           else done body (Cursor s i d keep (h { issues = List.filter retain h.issues }))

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
  | topLevel c && token c == "export" && A.elem (token (eat "type" (next c))) ["{", "*"] = exportList (keywordAt c)
  | token c == "export" && peek c == "as" = globalExport (keywordAt c)
  | topLevel c && token c == "export" && peek c == "=" = exportAssignment expression (keywordAt c)
  | topLevel c && token c == "export" && peek c == "default" && (history c).namespaceDepth > 0 &&
    not (history c).declarationFile && not (defaultDeclaration (next (next c))) =
      let value = expression (next (next c))
      in done (Expression value.node) (semi value.rest)
  | topLevel c && token c == "export" && peek c == "default" =
      let body = next (keywordAt (next (keywordAt c)))
          abstract = token body == "abstract" && peek body == "class"
          id = eat "*" (if asyncFunction body || abstract then next (next body) else next body)
      in if (token body == "function" || asyncFunction body) && A.elem (token id) ["(", "<"] then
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
               -- Keep the local alias for module linking and also record
               -- where the default assignment evaluates its operand.
               let read = Expression (Unary (index c + 1) "default" parsed.node)
               in leave (done read (defaultClause c body after))
             _ -> leave (done (Var (index c + 1) "const" "default" TInfer parsed.node) (addExport "default" after))
  | otherwise =
      let entered = enter c
          body = eat "export" entered
          keyword = if token body == "declare" && not (lineBreak (next body)) then next body else body
          staticImport = token keyword == "import" && not (A.elem (peek keyword) ["(", ".", "<"])
          result = if staticImport then importDecl (keywordAt entered)
                   else declaration inFunction entered body
          rest = result.rest
      -- A decimal beginning with a dot is one numeric token, not a
      -- member access. A lone identifier before it is a separate error.
      in if (history rest).problem.code == 1005 && (history rest).problem.at == index c + 1 &&
            kind c == "identifier" && not (Names.keyword (token c)) && kind (next c) == "number" &&
            CU.take 1 (peek c) == "." && not (lineBreak (next c)) then
            done (Block []) (next (syntaxError 1434 "Unexpected keyword or identifier." c))
         else if not (topLevel c) && (staticImport || token c == "export") then
            done (Block []) (problem 1233 "An import or export declaration is only allowed at the top level." c)
         else if (index body) /= (index entered) && not staticImport && peek body /= "}" then
            let id = if token body == "declare" || asyncFunction body then peek (next body) else peek body
                member = if (history c).namespaceDepth > 0 && not (history c).declarationFile then
                  case result.node of
                    Destructure _ _ _ _ -> addMember (next body) "" rest
                    Function _ key _ _ _ spec _ | not spec.overload -> addMember c key rest
                    Class cls -> addMember c cls.name rest
                    _ -> rest
                  else rest
            in leave (done (directExport result.node) (exportNames result.node id member))
         else leave result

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

declaration :: Boolean -> Cursor -> Cursor -> Parsed Stmt
declaration inFunction start c = case token c of
  "type" | not (lineBreak (next c)) && kind (next c) == "identifier" -> alias false start (nextKeyword c)
  "interface" | not (lineBreak (next c)) && kind (next c) == "identifier" -> alias true start (nextKeyword c)
  -- Declaration files allow exported members without an explicit declare.
  word | (history c).declarationFile && (A.elem word ["class", "function", "const", "var", "let", "namespace", "module"] || word == "global" && peek c == "{") ->
    ambient start (keywordAt c)
  "module" | kind (next c) == "string" && not (lineBreak (next c)) ->
    let keyword = nextKeyword c
        scope (Cursor s i d keep h) = Cursor s i d keep (h { declarationFile = true })
        parsed = namespaceDecl (statements true false) start (scope (issue 1035 "Only ambient modules can use quoted names." keyword))
        restore (Cursor s i d keep h) = Cursor s i d keep (h { declarationFile = false })
    in done parsed.node (restore parsed.rest)
  word | (word == "namespace" || word == "module") && kind (next c) == "identifier" &&
         precedence (peek c) == 0 && not (lineBreak (next c)) ->
    let checked = if depth start == (history c).namespaceDepth + 1 then c
                  else issue 1235 "A namespace declaration is only allowed at the top level of a namespace or module." c
    in namespaceDecl (statements true false) start (nextKeyword checked)
  "abstract" | peek c == "class" && not (lineBreak (next c)) ->
    classDecl (statements true true) expression prefix (history c).declarationFile start (keywordAt c)
  "class" -> classDecl (statements true true) expression prefix false start (keywordAt c)
  "declare" | not (lineBreak (next c)) && not (isTag (next c)) ->
    let scope flag (Cursor s i d keep h) = Cursor s i d keep (h { declarationFile = flag })
        keyword = if depth c == (history c).namespaceDepth + 1 then c else issue 1184 "Modifiers cannot appear here." c
        result = ambient start (scope true (nextKeyword keyword))
    in done result.node (scope (history c).declarationFile result.rest)
  "const" | peek c == "enum" ->
    let parsed = enumDecl (index c) false c (nextKeyword (nextKeyword c))
    in done (Block parsed.node) (replaceSpan c parsed.rest ";")
  "const" -> variable (keywordAt c)
  "let" | kind (next c) == "identifier" || peek c == "{" || peek c == "[" -> variable (keywordAt c)
  "var" -> variable (keywordAt c)
  "function" -> functionDecl start false (nextKeyword c)
  "async" | asyncFunction c -> functionDecl start true (nextKeyword (nextKeyword c))
  "{" | index start /= index c && peek c == "}" -> done (Block []) (semi (next (next c)))
  "{" | (index start) == (index c) ->
    let body = statements true inFunction (next c)
    in done (Block body.node) body.rest
  "debugger" -> done (Block []) (semi (nextKeyword c))
  "return" ->
    let a = nextKeyword (if inFunction then c else issue 1108 "A 'return' statement can only be used within a function body." c)
        value = if lineBreak a || eof a || token a == ";" || token a == "}"
                  then done (Missing (index a)) a else Iteration.sequenceExpr expression a
    in done (if inFunction then Return (index c) value.node else Expression value.node) (semi value.rest)
  "switch" -> switchStatement inFunction (nextKeyword c)
  "try" -> tryStatement inFunction (nextKeyword c)
  "catch" -> done (Block []) (problem 1005 "'try' expected." c)
  "finally" -> done (Block []) (problem 1005 "'try' expected." c)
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
        clear (Cursor s i d keep h) = Cursor s i d keep (h { issues = Nil })
        body = singleStatement inFunction (clear input)
        restore (Cursor s i d keep h) =
          Cursor s i d keep (h { issues = List.filter (\err -> err.code == 1101 || err.code >= 90000) h.issues <> (history input).issues })
    in done (Expression receiver.node.expr) (restore body.rest)
  "while" ->
    let test = condition (expect "(" (nextKeyword c))
        body = singleStatement inFunction (expect ")" test.rest)
    in done (Loop [] test.node (Missing (index c)) [body.node]) body.rest
  "do" ->
    let body = singleStatement inFunction (nextKeyword c)
        test = condition (expect "(" (expect "while" body.rest))
    in done (Loop [] test.node (Missing (index c)) [body.node]) (eat ";" (expect ")" test.rest))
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
        let invalid = A.elem (token (next (next c))) ["let", "var", "const", "class", "function"]
            checked = if invalid then issue 1344 "A label is not allowed here." c else c
            nested = singleStatement inFunction (next (Names.reference checked))
        in done (Labelled (index c) word nested.node) nested.rest
    | otherwise ->
        let p = Iteration.sequenceExpr expression c
        in done (Expression p.node) (semi (expressionStatement c p.node p.rest))

-- With a type assertion removed, a function at the start of a statement
-- would parse as a declaration. Keep the direct IIFE form. For a longer
-- expression put the closing parenthesis after the complete statement,
-- before any trailing comments. Plain user-written groups stay intact.
expressionStatement :: Cursor -> Expr -> Cursor -> Cursor
expressionStatement start expr end@(Cursor s j depth true h) =
  if token start == "(" && (peek start == "function" || asyncFunction (next start)) &&
    not (failed end) && not (direct expr) && begins expr then
      let close = matching 0 (index start + 1)
          lo = S.start s close
          eraseClose = { lo, hi: S.end s close, text: "" }
          insert acc (Cons e es) | e.lo > lo = insert (Cons e acc) es
          insert acc edits = foldl (flip Cons) (Cons eraseClose edits) acc
      in if close >= j - 1 then end
         else closeGroup (Cursor s j depth true (h { edits = insert Nil h.edits }))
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
            label = if fallback then done (Missing (index cur)) (next checked) else expression (next checked)
            body = statementList true inFunction (Just (index c)) (expect ":" label.rest)
            clause = { test: label.node, body: body.node }
        in clauses subject (Cons clause acc) (if fallback then defaults + 1 else defaults) body.rest
    | otherwise = done (Block []) (problem 1130 "'case' or 'default' expected." cur)

tryStatement :: Boolean -> Cursor -> Parsed Stmt
tryStatement inFunction c =
  let block cur = statements true inFunction (expect "{" cur)
      attempt = block c
      caught = if token attempt.rest == "catch" then handler inFunction (next attempt.rest)
               else done Nothing attempt.rest
      cleanup = if token caught.rest == "finally" then block (next caught.rest)
                else case caught.node of
                  Nothing -> done [] (problem 1472 "'catch' or 'finally' expected." caught.rest)
                  Just _ -> done [] caught.rest
  in done (Try attempt.node caught.node cleanup.node) cleanup.rest

handler :: Boolean -> Cursor -> Parsed (Maybe CatchClause)
handler inFunction c =
  let bound = token c == "("
      id = next c
      ann = if bound then annotation (Names.binding id) else done TInfer c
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
exportNames (Var at storage name _ _) _ c@(Cursor s i d keep h)
  | (storage == "var" || storage == "ambient-var") && h.namespaceDepth == 0 =
      let conflict pos = issueAt pos 2323 ("Cannot redeclare exported variable '" <> name <> "'.")
          checked = case Map.lookup name h.exportedVars of
            Nothing -> Cursor s i d keep (h { exportedVars = Map.insert name at h.exportedVars })
            Just previous | previous < 0 -> conflict at c
            Just previous ->
              let marked = Cursor s i d keep (h { exportedVars = Map.insert name (-1) h.exportedVars })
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
  in done result.node (if token result.rest == "," then result.rest else semi result.rest)

ambient :: Cursor -> Cursor -> Parsed Stmt
ambient start c = case token c of
  "global" | peek c == "{" -> namespaceDecl (statements true false) start c
  "module" | kind id == "string" || kind id == "identifier" -> namespaceDecl (statements true false) start id
  "namespace" -> namespaceDecl (statements true false) start id
  "abstract" | peek c == "class" -> classDecl (statements true true) expression prefix true start c
  "class" -> classDecl (statements true true) expression prefix true start c
  "function" ->
    let generics = typeParameters (name id)
        ps = parameters generics.rest
        ret = returnAnnotation ps.node ps.rest
        ty = TFunction generics.node ps.node ret.node
    in if token ret.rest == "{" && not (failed ret.rest) then
         let body = functionBody false false (statements true true)
               (next (issue 1183 "An implementation cannot be declared in ambient contexts." ret.rest))
             signature = { at: returnToken ps.rest, async: false, generator: false, declaration: true, dynamicThis: false, concise: false, self: Nothing }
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
          let after = if token rest == "," then rest else semi rest
          in done (Destructure ambientStorage pattern.node ann.node value) (eraseDeclaration start after)
    in if token ann.rest /= "=" then finish (Missing (index ann.rest)) ann.rest else
         let value = expression (next ann.rest)
         in finish value.node (ambientInitializer (storage == "const" && token pattern.rest /= ":") ann.rest value)
  storage | storage == "const" || storage == "let" || storage == "var" ->
    let marker = name id
        after = if token marker == "!" && not (lineBreak marker)
                then next (issue 1255 "A definite assignment assertion '!' is not permitted in this context." marker)
                else marker
        ann = annotation after
    in if token ann.rest /= "=" then binding ann.node ann.rest else
         let value = expression (next ann.rest)
             checked = ambientInitializer (storage == "const" && peek id == "=") ann.rest value
         in done (Var (index id) storage (token id) ann.node value.node) (eraseDeclaration start (semi checked))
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
        after = if token rest == "," then rest else semi rest
    in done (Var (index id) storage (token id) ty (Missing (index rest))) (eraseDeclaration start after)

functionDecl :: Cursor -> Boolean -> Cursor -> Parsed Stmt
functionDecl start async head =
  let generator = token head == "*"
      id = eat "*" head
  in functionWithName start async generator id (Names.binding id)

functionWithName :: Cursor -> Boolean -> Boolean -> Cursor -> Cursor -> Parsed Stmt
functionWithName start async generator id a =
  let generics = typeParameters a
      ps = functionBody async generator (parametersWith expression) (erase a generics.rest)
      ret = returnAnnotation ps.node ps.rest
      signature = { at: returnToken ps.rest, async, generator, declaration: true, dynamicThis: false, concise: false, self: Nothing }
      make overload = Function (index id) (token id) generics.node ps.node ret.node
        { signature, overload, exported: token start == "export" }
  in if token ret.rest == "=>" then
       done (make false []) (problem 1144 "'{' or ';' expected." ret.rest)
     else if token ret.rest /= "{" && (token ret.rest == ";" || eof ret.rest || lineBreak ret.rest || token ret.rest == "}") then
       let after = eraseDeclaration start (semi ret.rest)
           checked = if generator then issueAt (index id - 1) 1222 "An overload signature cannot be declared as a generator." after else after
       in done (make true []) checked
     else
       let body = functionBody async generator (statements true true) (expect "{" ret.rest)
       in done (make false body.node) body.rest

alias :: Boolean -> Cursor -> Cursor -> Parsed Stmt
alias isInterface start id =
  let checked = if isInterface then Names.typeName 2427 "Interface" id else Names.typeName 2457 "Type alias" id
      generics = declarationParameters true false (name checked)
      begin = if isInterface then generics.rest else expect "=" generics.rest
      ty = if isInterface then interfaceBody begin else parseType begin
      body = { at: index (eat "readonly" begin), ty: ty.node }
      after = if isInterface then ty.rest else semi ty.rest
  in done (Alias (index id) (token id) generics.node body isInterface) (eraseDeclaration start after)

interfaceBody :: Cursor -> Parsed Type
interfaceBody c
  | token c == "extends" || token c == "implements" =
      let bases = interfaceBases expression c
          own = fields (expect "{" bases.rest)
      in if A.null bases.node then own
         else done (TIntersection (A.snoc bases.node own.node)) own.rest
  | otherwise = fields (expect "{" c)
