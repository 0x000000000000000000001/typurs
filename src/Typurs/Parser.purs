module Typurs.Parser (parse) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Typurs.Parser.Class (classDecl, construct)
import Typurs.Parser.Enum (enumDecl)
import Typurs.Parser.Cursor
import Typurs.Parser.Names as Names
import Typurs.Parser.Modules (defaultClause, exportList, importDecl)
import Typurs.Parser.Types
import Typurs.Scanner as S
import Typurs.Syntax (CatchClause, TypeParam, TypeArg, Type(..), Expr(..), Stmt(..), Property, Param)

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
  | otherwise = leave (operators limit (prefix (enter c)))

operators :: Int -> Parsed Expr -> Parsed Expr
operators limit lhs = case unit of
  _
    | failed c || power < limit -> lhs
    | op == "?" ->
        let yes = expression (next c)
            no = expression (expect ":" yes.rest)
        in done (Conditional (index c) lhs.node yes.node no.node) no.rest
    | op == "as" || op == "satisfies" ->
        if lineBreak c then lhs
        else
          let t = parseType (next c)
              node = if op == "as" then Cast (index c) lhs.node t.node else Satisfies (index c) lhs.node t.node
          in operators limit (done node (erase c t.rest))
    | otherwise ->
        let rhs = binary (if power == 1 || op == "**" then power else power + 1) (next c)
        in operators limit (done (Binary (index c) op lhs.node rhs.node) rhs.rest)
  where
  c = lhs.rest
  op = token c
  power = precedence op

prefix :: Cursor -> Parsed Expr
prefix c = case unit of
  _
    | failed c -> done (Missing (index c)) c
    | op == "new" -> postfix (index c) (construct expression c)
    | op == "++" || op == "--" || op == "!" || op == "-" || op == "+" || op == "~" || op == "typeof" || op == "void" ->
        let operand = binary 14 (next c)
        in done (Unary (index c) op operand.node) operand.rest
    | op == "(" || op == "<" ->
        let arrow = arrowHead c
        in if not (failed arrow.rest) && token arrow.rest == "=>" then
             arrowBody (index c) arrow.node.generics arrow.node.params arrow.node.result arrow.node.returnAt (next arrow.rest)
           else if op == "<" then
             let asserted = parseType (next c)
                 operand = binary 14 (erase c (expect ">" asserted.rest))
             in done (Cast (index c) operand.node asserted.node) operand.rest
           else
             let inside = expression (next c)
             in postfix (index c) (done inside.node (expect ")" inside.rest))
    | kind c == "identifier" && peek c == "=>" ->
        arrowBody (index c) [] [{ at: (index c), name: op, ty: TInfer, optional: false, rest: false }] TInfer 0 (next (Names.binding c))
    | otherwise -> postfix (index c) (atom c)
  where
  op = token c

arrowHead :: Cursor -> Parsed { generics :: Array TypeParam, params :: Array Param, result :: Type, returnAt :: Int }
arrowHead c =
  let generics = typeParameters c
      ps = parameters (erase c generics.rest)
      result = annotation ps.rest
  in done { generics: generics.node, params: ps.node, result: result.node, returnAt: returnToken ps.rest } result.rest

returnToken :: Cursor -> Int
returnToken c = if token c == ":" then (index c) + 1 else 0

arrowBody :: Int -> Array TypeParam -> Array Param -> Type -> Int -> Cursor -> Parsed Expr
arrowBody at generics ps result returnAt c
  | token c == "{" =
      let block = statements true true (next c)
      in done (Arrow at generics ps result returnAt block.node) block.rest
  | otherwise =
      let body = expression c
      in done (Arrow at generics ps result returnAt [Return (index c) body.node]) body.rest

atom :: Cursor -> Parsed Expr
atom c = case unit of
  _
    | token c == "function" && (peek c == "(" || peek c == "<") -> functionExpression (index c) (next c)
    | token c == "{" ->
        let fields = separated "}" property (next c)
        in done (ObjectLit (index c) fields.node) fields.rest
    | token c == "[" ->
        let elems = separated "]" expression (next c)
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
template start = loop [] (next start)
  where
  loop acc c =
    let expr = expression c
        more = A.snoc acc expr.node
        finish rest = done (Template (index start) more) rest
    in case kind expr.rest of
      "templateTail" -> finish (next expr.rest)
      "templateMiddle" | not (failed expr.rest) -> loop more (next expr.rest)
      _ -> finish (problem 1005 "'}' expected." expr.rest)

functionExpression :: Int -> Cursor -> Parsed Expr
functionExpression at c =
  let signature = arrowHead c
      fn = signature.node
      body = statements true true (expect "{" signature.rest)
  in done (Arrow at fn.generics fn.params fn.result fn.returnAt body.node) body.rest

property :: Cursor -> Parsed Property
property c =
  let key = propertyName c
      a = if kind c == "number" || kind c == "string" then next c else name c
      value = if token a == ":" then expression (next a)
              else if token a == "(" || token a == "<" then functionExpression (index c) a
              else done (Identifier (index c) key) (if kind c == "identifier" then Names.reference c else expect ":" a)
  in done { at: (index c), name: key, numeric: kind c == "number", value: value.node } value.rest

postfix :: Int -> Parsed Expr -> Parsed Expr
postfix start p = case unit of
  _
    | failed c -> p
    | (token c == "++" || token c == "--") && not (lineBreak c) ->
        done (Unary start (token c) p.node) (next c)
    | token c == "!" && not (lineBreak c) ->
        postfix start (done (Unary (index c) "nonNull" p.node) (erase c (next c)))
    | token c == "." ->
        let key = next c
        in postfix start (done (Member (index key) p.node (token key)) (name key))
    | token c == "[" ->
        let keyExpr = expression (next c)
        in postfix start (done (Index (index c) p.node keyExpr.node) (expect "]" keyExpr.rest))
    | token c == "(" -> call start p.node [] c
    | token c == "<" ->
        let ts = typeArguments c
        in if not (failed ts.rest) && token ts.rest == "("
              then call start p.node ts.node (erase c ts.rest)
              else p
    | otherwise -> p
  where
  c = p.rest

call :: Int -> Expr -> Array TypeArg -> Cursor -> Parsed Expr
call at callee ts c =
  let args = separated ")" expression (next c)
  in postfix at (done (Call at callee ts args.node) args.rest)

statements :: Boolean -> Boolean -> Cursor -> Parsed (Array Stmt)
statements nested inFunction = statementList nested inFunction false

statementList :: Boolean -> Boolean -> Boolean -> Cursor -> Parsed (Array Stmt)
statementList nested inFunction clause = loop Nil
  where
  loop acc c
    | failed c = finish acc c
    | clause && (token c == "case" || token c == "default" || token c == "}") = finish acc c
    | nested && token c == "}" = finish acc (next c)
    | eof c = finish acc (if nested then expect "}" c else c)
    | token c == ";" = loop acc (next c)
    | not nested && token (eat "export" c) == "declare" && peek (eat "export" c) == "enum" =
        let result = enumDecl c (next (next (eat "export" c)))
        in loop (foldl (flip Cons) acc result.node) (erase c result.rest)
    | token c == "enum" || (token c == "export" && peek c == "enum" && not nested) =
        let result = enumDecl c (next (eat "export" c))
        in loop (foldl (flip Cons) acc result.node) result.rest
    | otherwise =
        let p = statement inFunction c
            rest = if (index p.rest) <= (index c) then problem 1128 "Declaration or statement expected." p.rest else p.rest
        in if token rest == "," && not (failed rest) then
             case p.node of
               Var _ storage _ _ _ -> more (Cons p.node acc) storage (token c == "export") rest
               _ -> loop (Cons p.node acc) rest
           else loop (Cons p.node acc) rest

  more acc storage exported comma =
    let id = next comma
        p = declarator storage id
        after = if exported then addExport (token id) p.rest else p.rest
        nodes = Cons p.node acc
    in if token after == "," && not (failed after) then more nodes storage exported after
       else loop nodes after

  finish acc c = done (A.fromFoldable (List.reverse acc)) c

statement :: Boolean -> Cursor -> Parsed Stmt
statement inFunction c
  | failed c = done (Block []) c
  | depth c == 0 && token c == "export" && token (eat "type" (next c)) == "{" = exportList c
  | depth c == 0 && token c == "export" && peek c == "default" =
      let body = next (next c)
          id = next body
          named = token body == "function" || token body == "class"
          result = if named then declaration false (enter c) (enter body)
                   else done (Block []) (semi (name (enter body)))
          local = if named then id else body
      in leave (done result.node (defaultClause c local result.rest))
  | otherwise =
      let entered = enter c
          body = eat "export" entered
          result = if token entered == "import" then importDecl entered
                   else declaration inFunction entered body
          rest = result.rest
      in if (depth c) > 0 && (token c == "import" || token c == "export") then
            done (Block []) (problem 1233 "An import or export declaration is only allowed at the top level." c)
         else if (index body) /= (index entered) && peek body /= "}" then
            let id = if token body == "declare" then peek (next body) else peek body
            in leave (done result.node (addExport id rest))
         else leave result

declaration :: Boolean -> Cursor -> Cursor -> Parsed Stmt
declaration inFunction start c = case token c of
  "type" | kind (next c) == "identifier" -> alias false start (next c)
  "interface" | not (lineBreak (next c)) && kind (next c) == "identifier" -> alias true start (next c)
  -- Declaration files allow exported members without an explicit declare.
  word | (history c).declarationFile && A.elem word ["class", "function", "const", "var", "let"] ->
    ambient start c
  "class" -> classDecl (statements true true) expression false start (next c)
  "declare" -> ambient start (next c)
  "const" | peek c == "enum" -> done (Block []) (unsupported "const enums" c)
  "const" -> variable c
  "let" | kind (next c) == "identifier" || peek c == "{" || peek c == "[" -> variable c
  "var" -> variable c
  "function" -> functionDecl (next c)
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
  "for" -> forLoop inFunction (expect "(" (next c))
  "while" ->
    let test = expression (expect "(" (next c))
        body = statement inFunction (expect ")" test.rest)
    in done (Loop [] test.node (Missing (index c)) [body.node]) body.rest
  "do" ->
    let body = statement inFunction (next c)
        test = expression (expect "(" (expect "while" body.rest))
    in done (Loop [] test.node (Missing (index c)) [body.node]) (eat ";" (expect ")" test.rest))
  ";" -> done (Block []) (next c)
  "if" ->
    let cond = expression (expect "(" (next c))
        yes = statement inFunction (expect ")" cond.rest)
        no = if token yes.rest == "else" then statement inFunction (next yes.rest)
             else done (Block []) yes.rest
    in done (If cond.node [yes.node] [no.node]) no.rest
  word
    | (index start) /= (index c) -> done (Block []) (unsupported "this export form" c)
    | word == "enum" || word == "namespace" ->
        done (Block []) (unsupported ("'" <> word <> "' statements") c)
    | kind c == "identifier" && peek c == ":" ->
        let invalid = A.elem (token (next (next c))) ["let", "var", "const", "class", "function"]
            checked = if invalid then issue 1344 "A label is not allowed here." c else c
            nested = statement inFunction (next (Names.reference checked))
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

forLoop :: Boolean -> Cursor -> Parsed Stmt
forLoop inFunction c =
  let storage = token c
      declared = storage == "const" || storage == "let" || storage == "var"
      id = next c
      ann = annotation (Names.declaration storage id)
      kindOfLoop = token ann.rest
      optional stop a = if token a == stop then done (Missing (index a)) a else expression a
  in if declared && (kindOfLoop == "of" || kindOfLoop == "in") then
       let collection = expression (next ann.rest)
           body = statement inFunction (expect ")" collection.rest)
       in done (ForEach (kindOfLoop == "of") (index id) storage (token id) ann.node collection.node [body.node]) body.rest
     else
       let init = if declared then variable c else
                    let value = optional ";" c
                    in done (Expression value.node) (expect ";" value.rest)
           test = optional ";" init.rest
           update = optional ")" (expect ";" test.rest)
           body = statement inFunction (expect ")" update.rest)
       in done (Loop [init.node] test.node update.node [body.node]) body.rest

variable :: Cursor -> Parsed Stmt
variable c = declarator (token c) (next c)

declarator :: String -> Cursor -> Parsed Stmt
declarator storage id =
  let ann = annotation (Names.declaration storage id)
      value = if token ann.rest == "=" then expression (next ann.rest)
              else done (Missing (index ann.rest)) ann.rest
      after = if token value.rest == "," then value.rest else semi value.rest
  in done (Var (index id) storage (token id) ann.node value.node) after

ambient :: Cursor -> Cursor -> Parsed Stmt
ambient start c = case token c of
  "class" -> classDecl (statements true true) expression true start id
  "function" ->
    let generics = typeParameters (name id)
        ps = parameters generics.rest
        ret = annotation ps.rest
    in binding (TFunction generics.node ps.node ret.node) ret.rest
  "interface" -> alias true start id
  "type" -> alias false start id
  "const" | (history c).declarationFile && peek id == "=" -> variable c
  storage | storage == "const" || storage == "let" || storage == "var" ->
    let ann = annotation (name id)
    in binding ann.node ann.rest
  _ -> done (Block []) (unsupported "this ambient declaration" c)
  where
  id = next c
  binding ty rest =
    let storage = case token c of
          "function" -> "ambient-fn"
          "var" -> "ambient-var"
          _ -> "ambient"
    in done (Var (index id) storage (token id) ty (Missing (index rest))) (erase start (semi rest))

functionDecl :: Cursor -> Parsed Stmt
functionDecl id =
  let a = Names.binding id
      generics = typeParameters a
      ps = parameters (erase a generics.rest)
      ret = annotation ps.rest
      body = statements true true (expect "{" ret.rest)
  in done (Function (index id) (token id) generics.node ps.node ret.node (returnToken ps.rest) body.node) body.rest

alias :: Boolean -> Cursor -> Cursor -> Parsed Stmt
alias isInterface start id =
  let checked = if isInterface then Names.typeName 2427 "Interface" id else Names.typeName 2457 "Type alias" id
      generics = typeParameters (name checked)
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
