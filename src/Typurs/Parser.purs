module Typurs.Parser (parse) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), Replacement(..), joinWith, replaceAll)
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote)
import Typurs.Parser.EnumConstant (EnumValue(..), decimal, literal, parseNumber)
import Typurs.Parser.Class (classDecl, construct, ambientInitializer)
import Typurs.Parser.Enum (enumDecl)
import Typurs.Parser.Cursor
import Typurs.Parser.Names as Names
import Typurs.Parser.Nullish (coalescing, literalComparison)
import Typurs.Parser.Modules (defaultClause, exportAssignment, exportList, globalExport, importDecl, namespaceDecl)
import Typurs.Parser.Types
import Typurs.Scanner as S
import Typurs.Pattern (bindings)
import Typurs.Syntax (Condition, CatchClause, TypeParam, Type(..), Expr(..), Stmt(..), Property, Param)

parse :: Boolean -> Boolean -> S.Stream -> Parsed (Array Stmt)
parse keep declarationFile s = statements false false (initial keep declarationFile s)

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
binary limit c
  | failed c = done (Missing (index c)) c
  | token c == "yield" && ((history c).allowYield || not (lineBreak (next c)) &&
      A.elem (kind (next c)) ["identifier", "number", "string", "template", "templateHead"]) =
      if limit > 1 then done (Missing (index c)) (problem 1109 "Expression expected." c)
      else leave (yieldExpression (enter c))
  | otherwise = leave (operators (index c) limit (prefix (enter c)))

-- Yield has assignment precedence. A line terminator ends the expression
-- before either an operand or a delegation star.
yieldExpression :: Cursor -> Parsed Expr
yieldExpression c =
  let a = next c
      bare = lineBreak a || eof a || A.elem (token a) [";", "}", ")", "]", ",", ":"]
      delegate = not bare && token a == "*"
      value = if bare then done (Missing (index c)) a else expression (if delegate then next a else a)
  in done (Unary (index c) (if delegate then "yield*" else "yield") value.node) value.rest

operators :: Int -> Int -> Parsed Expr -> Parsed Expr
operators start limit lhs = case unit of
  _
    | failed c || power < limit -> lhs
    | op == "?" ->
        let yes = expression (next c)
            no = expression (expect ":" yes.rest)
        in done (Conditional start lhs.node yes.node no.node) no.rest
    | op == "as" || op == "satisfies" ->
        if lineBreak c then lhs
        else
          let t = parseType (next c)
              node = if op == "as" then Cast start lhs.node t.node else Satisfies (index c) lhs.node t.node
          in operators start limit (done node (erase c t.rest))
    | otherwise ->
        let rhs = binary (if power == 1 || op == "**" then power else power + 1) (next c)
            checked
              | op == "??" || op == "||" || op == "&&" = coalescing start (index c) op lhs.node rhs.node rhs.rest
              | op == "==" || op == "===" || op == "!=" || op == "!==" =
                  literalComparison start (index c + 1) op lhs.node rhs.node rhs.rest
              | otherwise = rhs.rest
        in operators start limit (done (Binary start op lhs.node rhs.node) checked)
  where
  c = lhs.rest
  op = token c
  power = precedence op

prefix :: Cursor -> Parsed Expr
prefix c = case unit of
  _
    | failed c -> done (Missing (index c)) c
    | op == "new" -> postfix (index c) (construct argument c)
    | op == "await" && not (history c).allowAwait &&
        (lineBreak (next c) || not (A.elem (kind (next c)) ["identifier", "number", "string", "template", "templateHead"])) ->
        postfix (index c) (atom c)
    | op == "await" || op == "++" || op == "--" || op == "!" || op == "-" || op == "+" || op == "~" || op == "typeof" || op == "void" ->
        let operand = binary 14 (next c)
        in done (Unary (index c) op operand.node) operand.rest
    | op == "async" && not (lineBreak (next c)) && peek c /= "=>" ->
        let head = next c
        in case token head of
          "function" -> postfix (index c) (functionExpression true (index c) (next head))
          _ | kind head == "identifier" && peek head == "=>" ->
            arrowBody true (index c) [] [singleParam head] TInfer 0 (next (Names.binding head))
          _ | token head == "(" || token head == "<" ->
            let arrow = arrowHead head
            in if not (failed arrow.rest) && token arrow.rest == "=>" then
                 arrowBody true (index c) arrow.node.generics arrow.node.params arrow.node.result arrow.node.returnAt (next arrow.rest)
               else postfix (index c) (atom c)
          _ -> postfix (index c) (atom c)
    | op == "(" || op == "<" ->
        let arrow = arrowHead c
        in if not (failed arrow.rest) && token arrow.rest == "=>" then
             arrowBody false (index c) arrow.node.generics arrow.node.params arrow.node.result arrow.node.returnAt (next arrow.rest)
           else if op == "<" then
             let asserted = parseType (next c)
                 operand = binary 14 (erase c (expect ">" asserted.rest))
             in done (Cast (index asserted.rest + 1) operand.node asserted.node) operand.rest
           else
             let inside = expression (next c)
                 grouped = case inside.node of
                   Chain _ _ value -> Chain (index c) true value
                   other -> other
             in postfix (index c) (done grouped (expect ")" inside.rest))
    | kind c == "identifier" && peek c == "=>" ->
        arrowBody false (index c) [] [singleParam c] TInfer 0 (next (Names.binding c))
    | otherwise -> postfix (index c) (atom c)
  where
  op = token c

singleParam :: Cursor -> Param
singleParam c = { pattern: Nothing, at: index c, name: token c, ty: TInfer, optional: false, rest: false }

arrowHead :: Cursor -> Parsed { generics :: Array TypeParam, params :: Array Param, result :: Type, returnAt :: Int }
arrowHead c =
  let generics = typeParameters c
      ps = parametersWith expression (erase c generics.rest)
      result = returnAnnotation ps.node ps.rest
  in done { generics: generics.node, params: ps.node, result: result.node, returnAt: returnToken ps.rest } result.rest

returnToken :: Cursor -> Int
returnToken c = if token c == ":" then (index c) + 1 else 0

arrowBody :: Boolean -> Int -> Array TypeParam -> Array Param -> Type -> Int -> Cursor -> Parsed Expr
arrowBody async at generics ps result returnAt c
  | token c == "{" =
      let block = functionBody async false (statements true true) (next c)
      in done (Arrow at generics ps result { at: returnAt, async, generator: false, dynamicThis: false, concise: false } block.node) block.rest
  | otherwise =
      let body = functionBody async false expression c
      in done (Arrow at generics ps result { at: returnAt, async, generator: false, dynamicThis: false, concise: true } [Return (index c) body.node]) body.rest

atom :: Cursor -> Parsed Expr
atom c = case unit of
  _
    | token c == "function" && (peek c == "(" || peek c == "<" || peek c == "*") -> functionExpression false (index c) (next c)
    | token c == "{" ->
        let fields = separated "}" property (next c)
        in done (ObjectLit (index c) fields.node) fields.rest
    | token c == "[" ->
        let elems = separated "]" element (next c)
        in done (ArrayLit (index c) elems.node) elems.rest
    | token c == "true" || token c == "false" -> literal TBoolean
    | token c == "null" -> literal TNull
    | token c == "undefined" -> literal TUndefined
    | kind c == "number" -> literal TNumber
    | kind c == "string" -> literal TString
    | kind c == "template" -> literal TString
    | kind c == "templateHead" -> template c
    | kind c == "regex" -> literal (TNamed (index c) "RegExp" [])
    | kind c == "identifier" -> done (Identifier (index c) (token c)) (Names.reference c)
    | otherwise -> done (Missing (index c)) (problem 1109 "Expression expected." c)
  where
  literal ty = done (Literal (index c) (token c) ty) (next c)

template :: Cursor -> Parsed Expr
template start = loop [] [] (Just (chunk start 2)) (next start)
  where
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
      "templateTail" -> done (templateValue (append 1)) (next expr.rest)
      "templateMiddle" | not (failed expr.rest) -> loop more nextTails (append 2) (next expr.rest)
      _ -> done (templateValue Nothing) (problem 1005 "'}' expected." expr.rest)

functionExpression :: Boolean -> Int -> Cursor -> Parsed Expr
functionExpression async at c =
  let generator = token c == "*"
      start = eat "*" c
      head = if generator && kind start == "identifier" then Names.binding start else start
  in methodExpression async generator at head

methodExpression :: Boolean -> Boolean -> Int -> Cursor -> Parsed Expr
methodExpression async generator at c =
  let signature = functionBody async generator arrowHead c
      fn = signature.node
      body = functionBody async generator (statements true true) (expect "{" signature.rest)
  in done (Arrow at fn.generics fn.params fn.result { at: fn.returnAt, async, generator, dynamicThis: true, concise: false } body.node) body.rest

element :: Cursor -> Parsed Expr
element c | token c == "," = done (Missing (index c)) c
element c = argument c

argument :: Cursor -> Parsed Expr
argument c | token c == "..." =
  let value = expression (next c)
  in done (Spread (index c) value.node) value.rest
argument c = expression c

property :: Cursor -> Parsed Property
property c | token c == "..." =
  let value = argument c
  in done { at: index c, numeric: false, name: "", computed: TInfer, method: false, value: value.node } value.rest
property start =
  let async = token start == "async" && not (lineBreak (next start)) &&
        (peek start == "*" || peek start == "[" || A.elem (kind (next start)) ["identifier", "number", "string"] && A.elem (peek (next start)) ["(", "<"])
      beforeKey = if async then next start else start
      generator = token beforeKey == "*"
      c = publicKey (eat "*" beforeKey)
      computed = if token c == "[" then computedKey (next c) else done TInfer c
      key = case computed.node of
        TQuery _ root path -> joinWith "." (A.cons root path)
        TLiteral _ _ -> propertyName (next c)
        _ -> propertyName c
      query = case computed.node of
        TQuery _ _ _ -> computed.node
        _ -> TInfer
      numeric = case computed.node of
        TLiteral _ TNumber -> true
        _ -> kind c == "number"
      a = if token c == "[" then computed.rest else if kind c == "number" || kind c == "string" then next c else name c
      method = token a == "(" || token a == "<"
      value = if token a == ":" then expression (next a)
              else if method || generator then methodExpression async generator (index c) a
              else done (Identifier (index c) key) (if kind c == "identifier" then Names.reference c else expect ":" a)
  in done { at: index c, name: key, numeric, computed: query, method, value: value.node } value.rest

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
          in resume (done (Call start owner ts args.node) args.rest)
    in case token nextToken of
      _ | failed c -> p
      "[" ->
        let key = expression (next nextToken)
        in resume (done (Index start owner key.node) (expect "]" key.rest))
      "(" -> call [] nextToken
      "<" ->
        let ts = typeArguments nextToken
        in if not (failed ts.rest) && token ts.rest == "(" then call ts.node (erase nextToken ts.rest)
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
        done (Unary start op result.node) (next c)
      _ -> result

statements :: Boolean -> Boolean -> Cursor -> Parsed (Array Stmt)
statements nested inFunction = statementList nested inFunction false

statementList :: Boolean -> Boolean -> Boolean -> Cursor -> Parsed (Array Stmt)
statementList nested inFunction clause start = loop Nil false start
  where
  -- Ambient bodies allow declarations only. Report the first statement
  -- in each body, including a standalone semicolon after a declaration.
  ambientBody = topLevel start && (history start).declarationFile
  declarationStart c = A.elem (token c)
    ["declare", "export", "import", "interface", "type", "class", "abstract",
     "enum", "namespace", "module", "global", "function", "const", "var", "let"]
  checked c
    | not ambientBody && topLevel c && (history c).namespaceDepth > 0 && token c == "export" =
        case peek c of
          "default" -> issueAt (if peek (next c) == "function" || peek (next c) == "class" then index c + 1 else index c)
            1319 "A default export can only be used in an ECMAScript-style module." c
          "=" -> issue 1063 "An export assignment cannot be used in a namespace." c
          _ | A.elem (token (eat "type" (next c))) ["{", "*"] -> issue 1194 "Export declarations are not permitted in a namespace." c
          _ -> c
    | ambientBody && (history c).namespaceDepth > 0 && token (eat "export" c) == "declare" =
        issueAt (index (eat "export" c)) 1038 "A 'declare' modifier cannot be used in an already ambient context." c
    | otherwise = c
  loop acc reported c
    | failed c = finish acc c
    | clause && (token c == "case" || token c == "default" || token c == "}") = finish acc c
    | nested && token c == "}" = finish acc (next c)
    | eof c = finish acc (if nested then expect "}" c else c)
    | ambientBody && not reported && not (declarationStart c) =
        loop acc true (issue 1036 "Statements are not allowed in ambient contexts." c)
    | token c == ";" = loop acc reported (next c)
    | topLevel c && (token (eat "export" c) == "declare" || (history c).declarationFile)
      && token (eat "const" (eat "declare" (eat "export" c))) == "enum" =
        let result = enumDecl c (next (eat "const" (eat "declare" (eat "export" (checked c)))))
        in loop (foldl (flip Cons) acc result.node) reported (erase c result.rest)
    | token c == "enum" || (token c == "export" && peek c == "enum" && topLevel c) =
        let id = next (eat "export" c)
            result = enumDecl c id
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

  more reported acc storage exported comma =
    let id = next comma
        p = declarator storage id
        rest = if A.elem storage ["ambient", "ambient-let", "ambient-var"] then erase comma p.rest else p.rest
        published = case p.node of
          Destructure _ _ _ _ | exported && (history comma).namespaceDepth > 0 -> addMember id "" rest
          _ -> rest
        after = if exported then exportNames p.node (token id) published else published
        nodes = Cons p.node acc
    in if token after == "," && not (failed after) then more reported nodes storage exported after
       else loop nodes reported after

  finish acc c = done (A.fromFoldable (List.reverse acc)) c

statement :: Boolean -> Cursor -> Parsed Stmt
statement inFunction c
  | failed c = done (Block []) c
  | topLevel c && token c == "export" && A.elem (token (eat "type" (next c))) ["{", "*"] = exportList c
  | token c == "export" && peek c == "as" = globalExport c
  | topLevel c && token c == "export" && peek c == "=" = exportAssignment c
  | topLevel c && token c == "export" && peek c == "default" && (history c).namespaceDepth > 0 &&
    not (history c).declarationFile && not (A.elem (peek (next c)) ["function", "class", "interface", "async", "abstract"]) =
      let value = expression (next (next c))
      in done (Expression value.node) (semi value.rest)
  | topLevel c && token c == "export" && peek c == "default" =
      let body = next (next c)
          abstract = token body == "abstract" && peek body == "class"
          id = eat "*" (if asyncFunction body || abstract then next (next body) else next body)
          named = token body == "interface" || token body == "function" || token body == "class" || asyncFunction body || abstract
          result = if named then declaration false (enter c) (enter body)
                   else done (Block []) (semi (name (enter body)))
          local = if named then id else body
      in leave (done result.node (defaultClause c local result.rest))
  | otherwise =
      let entered = enter c
          body = eat "export" entered
          result = if token body == "import" then importDecl entered
                   else declaration inFunction entered body
          rest = result.rest
      in if not (topLevel c) && (token c == "import" || token c == "export") then
            done (Block []) (problem 1233 "An import or export declaration is only allowed at the top level." c)
         else if (index body) /= (index entered) && token body /= "import" && peek body /= "}" then
            let id = if token body == "declare" || asyncFunction body then peek (next body) else peek body
                member = if (history c).namespaceDepth > 0 && not (history c).declarationFile then
                  case result.node of
                    Destructure _ _ _ _ -> addMember (next body) "" rest
                    Function _ key _ _ _ _ _ -> addMember c key rest
                    Class cls -> addMember c cls.name rest
                    _ -> rest
                  else rest
            in leave (done result.node (exportNames result.node id member))
         else leave result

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
  let value = expression c
  in done {at: index c, expr: value.node} value.rest

declaration :: Boolean -> Cursor -> Cursor -> Parsed Stmt
declaration inFunction start c = case token c of
  "type" | kind (next c) == "identifier" -> alias false start (next c)
  "interface" | not (lineBreak (next c)) && kind (next c) == "identifier" -> alias true start (next c)
  -- Declaration files allow exported members without an explicit declare.
  word | (history c).declarationFile && (A.elem word ["class", "function", "const", "var", "let", "namespace", "module"] || word == "global" && peek c == "{") ->
    ambient start c
  "module" | kind (next c) == "string" && not (lineBreak (next c)) ->
    let keyword = next c
        scope (Cursor s i d keep h) = Cursor s i d keep (h { declarationFile = true })
        parsed = namespaceDecl (statements true false) start (scope (issue 1035 "Only ambient modules can use quoted names." keyword))
        restore (Cursor s i d keep h) = Cursor s i d keep (h { declarationFile = false, namespaces = (history start).namespaces })
    in done parsed.node (restore parsed.rest)
  word | (word == "namespace" || word == "module") && kind (next c) == "identifier" &&
         precedence (peek c) == 0 && not (lineBreak (next c)) ->
    let checked = if depth start == (history c).namespaceDepth + 1 then c
                  else issue 1235 "A namespace declaration is only allowed at the top level of a namespace or module." c
    in namespaceDecl (statements true false) start (next checked)
  "abstract" | peek c == "class" && not (lineBreak (next c)) ->
    classDecl (statements true true) expression (history c).declarationFile start c
  "class" -> classDecl (statements true true) expression false start c
  "declare" | not (lineBreak (next c)) ->
    let scope flag (Cursor s i d keep h) = Cursor s i d keep (h { declarationFile = flag })
        result = ambient start (scope true (next c))
    in done result.node (scope (history c).declarationFile result.rest)
  "const" | peek c == "enum" -> done (Block []) (unsupported "const enums" c)
  "const" -> variable c
  "let" | kind (next c) == "identifier" || peek c == "{" || peek c == "[" -> variable c
  "var" -> variable c
  "function" -> functionDecl false (next c)
  "async" | asyncFunction c -> functionDecl true (next (next c))
  "{" | index start /= index c && peek c == "}" -> done (Block []) (semi (next (next c)))
  "{" | (index start) == (index c) ->
    let body = statements true inFunction (next c)
    in done (Block body.node) body.rest
  "return" | inFunction ->
    let a = next c
        value = if lineBreak a || eof a || token a == ";" || token a == "}"
                  then done (Missing (index a)) a else expression a
    in done (Return (index c) value.node) (semi value.rest)
  "return" -> done (Block []) (problem 1108 "A 'return' statement can only be used within a function body." c)
  "switch" -> switchStatement inFunction (next c)
  "try" -> tryStatement inFunction (next c)
  "catch" -> done (Block []) (problem 1005 "'try' expected." c)
  "finally" -> done (Block []) (problem 1005 "'try' expected." c)
  "throw" ->
    let value = expression (next c)
        rest = if lineBreak (next c) then problem 1142 "Line break not permitted here." (next c) else semi value.rest
    in done (Throw value.node) rest
  word | word == "break" || word == "continue" ->
    let after = next c
        named = kind after == "identifier" && not (lineBreak after)
        label = if named then token after else ""
        rest = if named then Names.reference after else after
    in done (Jump (index c) (word == "break") label) (semi rest)
  "for" ->
    let async = peek c == "await"
        checked = if async && not (history c).allowAwait
                  then issue 1103 "'for await' loops are only allowed within async functions and at the top levels of modules." (next c)
                  else next c
    in forLoop inFunction async (expect "(" (eat "await" checked))
  "while" ->
    let test = condition (expect "(" (next c))
        body = singleStatement inFunction (expect ")" test.rest)
    in done (Loop [] test.node (Missing (index c)) [body.node]) body.rest
  "do" ->
    let body = singleStatement inFunction (next c)
        test = condition (expect "(" (expect "while" body.rest))
    in done (Loop [] test.node (Missing (index c)) [body.node]) (eat ";" (expect ")" test.rest))
  ";" -> done (Block []) (next c)
  "if" ->
    let cond = condition (expect "(" (next c))
        yes = singleStatement inFunction (expect ")" cond.rest)
        no = if token yes.rest == "else" then singleStatement inFunction (next yes.rest)
             else done (Block []) yes.rest
    in done (If cond.node [yes.node] [no.node]) no.rest
  word
    | (index start) /= (index c) -> done (Block []) (unsupported "this export form" c)
    | word == "enum" ->
        done (Block []) (unsupported ("'" <> word <> "' statements") c)
    | kind c == "identifier" && peek c == ":" ->
        let invalid = A.elem (token (next (next c))) ["let", "var", "const", "class", "function"]
            checked = if invalid then issue 1344 "A label is not allowed here." c else c
            nested = singleStatement inFunction (next (Names.reference checked))
        in done (Labelled (index c) word nested.node) nested.rest
    | otherwise ->
        let p = expression c
        in done (Expression p.node) (semi p.rest)

switchStatement :: Boolean -> Cursor -> Parsed Stmt
switchStatement inFunction c =
  let subject = expression (expect "(" c)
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
            body = statementList true inFunction true (expect ":" label.rest)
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

forLoop :: Boolean -> Boolean -> Cursor -> Parsed Stmt
forLoop inFunction async c =
  let storage = token c
      declared = storage == "const" || storage == "let" || storage == "var"
      id = if declared then next c else c
      ann = if declared then annotation (Names.declaration storage id) else done TInfer (next id)
      kindOfLoop = token ann.rest
      optional stop a = if token a == stop then done (Missing (index a)) a else expression a
  in if (declared || kind c == "identifier") && (kindOfLoop == "of" || kindOfLoop == "in") then
       let after = if not async && not declared && kindOfLoop == "of" && token id == "async"
                   then issueAt (index id) 1106 "The left-hand side of a 'for...of' statement may not be 'async'." ann.rest
                   else ann.rest
           collection = expression (next after)
           body = singleStatement inFunction (expect ")" collection.rest)
       in done (ForEach {ofValues: kindOfLoop == "of", async} (index id) (if declared then storage else "") (token id) ann.node collection.node [body.node]) body.rest
     else
       let init = if declared then variable c else
                    let value = optional ";" c
                    in done (Expression value.node) (expect ";" value.rest)
           test = optional ";" init.rest
           update = optional ")" (expect ";" test.rest)
           body = singleStatement inFunction (expect ")" update.rest)
       in done (Loop [init.node] {at: index init.rest, expr: test.node} update.node [body.node]) body.rest

variable :: Cursor -> Parsed Stmt
variable c = declarator (token c) (next c)

exportNames :: Stmt -> String -> Cursor -> Cursor
exportNames (Function _ name _ _ _ _ _) _ c = addExport name c
exportNames (Class cls) _ c = addExport cls.name c
exportNames (Destructure _ pattern _ _) _ c = foldl (\cur b -> addExport b.name cur) c (bindings pattern)
exportNames _ nameAt c = addExport nameAt c

declarator :: String -> Cursor -> Parsed Stmt
declarator storage id | token id == "{" || token id == "[" =
  let pattern = bindingPattern expression storage id
      ann = annotation pattern.rest
      value = if token ann.rest == "=" then expression (next ann.rest)
              else done (Missing (index ann.rest)) ann.rest
      after = if token value.rest == "," then value.rest else semi value.rest
  in done (Destructure storage pattern.node ann.node value.node) after
declarator storage id =
  let ann = annotation (Names.declaration storage id)
      value = if token ann.rest == "=" then expression (next ann.rest)
              else done (Missing (index ann.rest)) ann.rest
      after = if token value.rest == "," then value.rest else semi value.rest
  in done (Var (index id) storage (token id) ann.node value.node) after

ambient :: Cursor -> Cursor -> Parsed Stmt
ambient start c = case token c of
  "global" | peek c == "{" -> namespaceDecl (statements true false) start c
  "module" | kind id == "string" || kind id == "identifier" -> namespaceDecl (statements true false) start id
  "namespace" -> namespaceDecl (statements true false) start id
  "abstract" | peek c == "class" -> classDecl (statements true true) expression true start c
  "class" -> classDecl (statements true true) expression true start c
  "function" ->
    let generics = typeParameters (name id)
        ps = parameters generics.rest
        ret = returnAnnotation ps.node ps.rest
    in binding (TFunction generics.node ps.node ret.node) ret.rest
  "interface" -> alias true start id
  "type" -> alias false start id
  storage | storage == "const" || storage == "let" || storage == "var" ->
    let ann = annotation (name id)
    in if token ann.rest /= "=" then binding ann.node ann.rest else
         let value = expression (next ann.rest)
             after = ambientInitializer (storage == "const" && peek id == "=") ann.rest value
         in done (Var (index id) storage (token id) ann.node value.node) (erase start (semi after))
  _ -> done (Block []) (unsupported "this ambient declaration" c)
  where
  id = if token c == "function" && peek c == "*" then
         next (issue 1221 "Generators are not allowed in an ambient context." (next c))
       else next c
  binding ty rest =
    let storage = case token c of
          "function" -> "ambient-fn"
          "let" -> "ambient-let"
          "var" -> "ambient-var"
          _ -> "ambient"
        after = if token rest == "," then rest else semi rest
    in done (Var (index id) storage (token id) ty (Missing (index rest))) (erase start after)

functionDecl :: Boolean -> Cursor -> Parsed Stmt
functionDecl async head =
  let generator = token head == "*"
      id = eat "*" head
      a = Names.binding id
      generics = typeParameters a
      ps = functionBody async generator (parametersWith expression) (erase a generics.rest)
      ret = returnAnnotation ps.node ps.rest
  in if generator && token ret.rest == ";" then
       done (Block []) (issueAt (index head) 1222 "An overload signature cannot be declared as a generator." (next ret.rest))
     else
       let body = functionBody async generator (statements true true) (expect "{" ret.rest)
       in done (Function (index id) (token id) generics.node ps.node ret.node { at: returnToken ps.rest, async, generator, dynamicThis: false, concise: false } body.node) body.rest

alias :: Boolean -> Cursor -> Cursor -> Parsed Stmt
alias isInterface start id =
  let checked = if isInterface then Names.typeName 2427 "Interface" id else Names.typeName 2457 "Type alias" id
      generics = declarationParameters true false (name checked)
      ty = if isInterface then interfaceBody generics.rest
           else parseType (expect "=" generics.rest)
      after = if isInterface then ty.rest else semi ty.rest
  in done (Alias (index id) (token id) generics.node ty.node isInterface) (erase start after)

interfaceBody :: Cursor -> Parsed Type
interfaceBody c = case token c of
  "extends" -> inherit [] (next c)
  _ -> fields (expect "{" c)
  where
  inherit bases cursor =
    let base = heritage cursor
        all = A.snoc bases base.node
    in if token base.rest == "," && not (failed base.rest) then inherit all (next base.rest)
       else
         let own = fields (expect "{" base.rest)
         in done (TIntersection (A.snoc all own.node)) own.rest
