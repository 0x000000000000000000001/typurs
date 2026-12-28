module Typurs.Parser.Types
  ( parseType, qualifiedName, heritage, typeArguments, typeParameters, declarationParameters, parameters, parametersWith, ClassParameter, classParameters, bindingPattern, annotation, returnAnnotation, fields, propertyKey, propertyName, computedKey, expressionKey, publicKey, indexSignature ) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Literal (bigInt, unquote)
import Typurs.Pattern as Pattern
import Typurs.Scanner as S
import Typurs.Parser.Enum (decimal, parseNumber)
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
import Typurs.Syntax (Decorator, Expr(..), FieldKind(..), TypeParam, TypeArg, Type(..), Param)

primitive :: Int -> String -> Array TypeArg -> Type
primitive pos word args = case word of
  "any" -> TAny
  "unknown" -> TUnknown
  "never" -> TNever
  "void" -> TVoid
  "string" -> TString
  "object" -> TNonPrimitive
  "symbol" -> TSymbol
  "number" -> TNumber
  "bigint" -> TBigInt
  "boolean" -> TBoolean
  "undefined" -> TUndefined
  "null" -> TNull
  "true" -> TLiteral word TBoolean
  "false" -> TLiteral word TBoolean
  _ -> TNamed pos word args

typeParameters :: Cursor -> Parsed (Array TypeParam)
typeParameters c = declarationParameters false true c

-- "out" remains a legal parameter name when followed by a delimiter
-- or extends. Variance and const have distinct declaration contexts.
declarationParameters :: Boolean -> Boolean -> Cursor -> Parsed (Array TypeParam)
declarationParameters variance constAllowed c
  | not (at "<" c) = done [] c
  | peekAt ">" c = done [] (next (next (issue 1098 "Type parameter list cannot be empty." c)))
  | otherwise = separated ">" parameter (next c)
  where
  parameter start =
    let modified pos = (at "in" pos || at "out" pos || at "const" pos) && isIdent (next pos) && not (peekAt "extends" pos)
        modifier
          | not (modified start) = ""
          | at "in" start && peekAt "out" start && modified (next start) = "in out"
          | otherwise = token start
        checked
          | modifier == "const" && not constAllowed = issue 1277 "'const' modifier can only appear on a type parameter of a function, method or class" start
          | modifier /= "" && modifier /= "const" && not variance = issue 1274 ("'" <> token start <> "' modifier can only appear on a type parameter of a class, interface or type alias") start
          | otherwise = start
        p = case modifier of
          "" -> checked
          "in out" -> next (next checked)
          _ -> next checked
        after = name (Names.typeName 2368 "Type parameter" p)
        bound = if at "extends" after then parseType (next after) else done TInfer after
        value = if at "=" bound.rest then parseType (next bound.rest) else done TInfer bound.rest
    in done { modifier, at: index p, name: token p, constraint: bound.node, defaultType: value.node
            , constraintAt: index after + 1, defaultAt: index bound.rest + 1 } value.rest

typeQuery :: Type -> Cursor -> Parsed Type
typeQuery target c
  | at "<" c && not (lineBreak c) =
      let args = typeArguments c
      in done (TInstantiation target args.node) args.rest
  | otherwise = done target c

typeArguments :: Cursor -> Parsed (Array TypeArg)
typeArguments c
  | not (at "<" c) = done [] c
  | peekAt ">" c = done [] (next (next (issue 1099 "Type argument list cannot be empty." c)))
  | otherwise = first (next c)
  where
  first p
    | failed p = done [] p
    | at ">" p = done [] (next p)
    | eof p = done [] (expect ">" p)
    | at "," p =
        let rest = syntaxError 1110 "Type expected." p
            arg1 = { at: index p, ty: TInfer }
        in if at "," rest then second arg1 (next rest) else done [ arg1 ] (expect ">" rest)
    | otherwise =
        let t = parseType p
            arg1 = { at: index p, ty: t.node }
        in if at "," t.rest then second arg1 (next t.rest) else done [ arg1 ] (expect ">" t.rest)
  second arg1 p
    | failed p = done [ arg1 ] p
    | at ">" p = done [ arg1 ] (next p)
    | eof p = done [ arg1 ] (expect ">" p)
    | at "," p =
        let rest = syntaxError 1110 "Type expected." p
            arg2 = { at: index p, ty: TInfer }
        in if at "," rest then loop [ arg1, arg2 ] (next rest) else done [ arg1, arg2 ] (expect ">" rest)
    | otherwise =
        let t = parseType p
            arg2 = { at: index p, ty: t.node }
        in if at "," t.rest then loop [ arg1, arg2 ] (next t.rest) else done [ arg1, arg2 ] (expect ">" t.rest)
  loop acc p
    | failed p = done acc p
    | at ">" p = done acc (next p)
    | eof p = done acc (expect ">" p)
    | at "," p =
        let rest = syntaxError 1110 "Type expected." p
            more = A.snoc acc { at: index p, ty: TInfer }
        in if at "," rest then loop more (next rest) else done more (expect ">" rest)
    | otherwise =
        let t = parseType p
            more = A.snoc acc { at: index p, ty: t.node }
        in if at "," t.rest then loop more (next t.rest) else done more (expect ">" t.rest)

-- Keep the position and spelling of a heritage name, even for keywords.
heritage :: Cursor -> Parsed Type
heritage c =
  let ref = qualifiedName (token c) (Names.reference c)
      args = typeArguments ref.rest
  in done (TNamed (index c) ref.node args.node) args.rest

numericLiteral :: String -> Type
numericLiteral raw | CU.takeRight 1 raw == "n" = TLiteral (bigInt raw) TBigInt
numericLiteral raw = TLiteral raw TNumber

parseType :: Cursor -> Parsed Type
parseType c = typeInContext false c

-- JSDoc nullability notation is diagnosed by the checker, so retain
-- its meaning when checking assignments and type predicates.
jsdocType :: Boolean -> Cursor -> Cursor -> Parsed Type -> Parsed Type
jsdocType prefix start marker value =
  let word = token marker
      code = if prefix then 17020 else 17019
      side = if prefix then "start" else "end"
      message = "'" <> word <> "' at the " <> side <> " of a type is not valid TypeScript syntax."
      ty = if word == "?" then TUnion [value.node, TNull] else value.node
  in done ty (issueAt (index start) code message value.rest)

fastPrimitiveLeaf :: String -> Maybe Type
fastPrimitiveLeaf = case _ of
  "string" -> Just TString
  "number" -> Just TNumber
  "boolean" -> Just TBoolean
  "undefined" -> Just TUndefined
  "any" -> Just TAny
  "unknown" -> Just TUnknown
  "never" -> Just TNever
  "object" -> Just TNonPrimitive
  "symbol" -> Just TSymbol
  "bigint" -> Just TBigInt
  _ -> Nothing

typeInContext :: Boolean -> Cursor -> Parsed Type
typeInContext tuple c
  | failed c = done TInfer c
  | tag c == 1 && depth c < 128 =
      let n1 = next c
      in if tag n1 == 6 && (at "," n1 || at ")" n1 || at ";" n1 || at "}" n1 || at ">" n1 || at ":" n1) then
           case fastPrimitiveLeaf (token c) of
             Just prim -> done prim n1
             Nothing -> typeInContextFull tuple c
         else typeInContextFull tuple c
  | otherwise = typeInContextFull tuple c

typeInContextFull :: Boolean -> Cursor -> Parsed Type
typeInContextFull tuple c =
      let c1 = enter c
          parsed = if tag c1 == 6 then case S.tokenText (stream c1) (index c1) of
              "|" ->
                let u = unionAfterWith true [] (next c1)
                in postfix u.node u.rest
              "&" ->
                let inter = interAfterWith true [] (next c1)
                in if not (failed inter.rest) && at "|" inter.rest then
                     let u = unionLoopWith true [inter.node] inter.rest
                     in postfix u.node u.rest
                   else postfix inter.node inter.rest
              _ ->
                let raw = primaryWith true c1
                in afterPrimary raw.node raw.rest
            else
              let raw = primaryWith true c1
              in afterPrimary raw.node raw.rest
      in leave parsed
  where
  conditional node r =
    let constraint = unionType (next r)
        yes = parseType (expect "?" constraint.rest)
        no = parseType (expect ":" yes.rest)
    in done (TConditional "" node constraint.node yes.node no.node) no.rest
  jsdocEnd rest =
    let n = next rest
    in eof n || (isPunct n && case S.tokenText (stream n) (index n) of
         "," -> true
         ")" -> true
         ";" -> true
         "=" -> true
         ">" -> true
         "}" -> true
         _ -> false)
  postfix node r
    | failed r = done node r
    | otherwise =
        let t = tag r
        in if t == 6 then case S.tokenText (stream r) (index r) of
             "!" | not (lineBreak r) -> jsdocType false c r (done node (next r))
             "?" | not tuple && not (lineBreak r) && jsdocEnd r -> jsdocType false c r (done node (next r))
             _ -> done node r
           else if (t == 1 || t == 10) && at "extends" r && not (lineBreak r) then conditional node r
           else done node r
  afterPrimary node r
    | failed r = done node r
    | otherwise =
        let t = tag r
        in if t == 6 then case S.tokenText (stream r) (index r) of
             "|" ->
               let u = unionLoopWith true [node] r
               in postfix u.node u.rest
             "&" ->
               let inter = interLoopWith true [node] r
               in if not (failed inter.rest) && at "|" inter.rest then
                    let u = unionLoopWith true [inter.node] inter.rest
                    in postfix u.node u.rest
                  else postfix inter.node inter.rest
             "!" | not (lineBreak r) -> jsdocType false c r (done node (next r))
             "?" | not tuple && not (lineBreak r) && jsdocEnd r -> jsdocType false c r (done node (next r))
             _ -> done node r
           else if (t == 1 || t == 10) && at "extends" r && not (lineBreak r) then conditional node r
           else done node r

-- The arrow return type consumes all following union/intersection terms.
-- When a separator introduces a signature, require parentheses around
-- the entire signature, including after a leading separator.
checkMemberSig :: Boolean -> Cursor -> Type -> Cursor -> Parsed Type
checkMemberSig isUnion c node rest = case node of
  TObject [{ kind: ConstructorTypeKey _ }] | at "new" c || at "abstract" c -> problemAt true
  TFunction _ _ _ | at "<" c || at "(" c && not (peekAt "(" c) && not (peekAt "<" c) -> problemAt false
  _ -> done node rest
  where
  problemAt constructor =
    let code = (if isUnion then 1385 else 1387) + (if constructor then 1 else 0)
        label = if constructor then "Constructor" else "Function"
        target = if isUnion then "a union" else "an intersection"
    in done node (issueAfter (index c - 1) code (label <> " type notation must be parenthesized when used in " <> target <> " type.") rest)

interAfterWith :: Boolean -> Array Type -> Cursor -> Parsed Type
interAfterWith allowCond acc c =
  let raw = primaryWith allowCond c
      p = checkMemberSig false c raw.node raw.rest
  in if A.null acc && not (at "&" p.rest) then done p.node p.rest else interLoopWith allowCond (A.snoc acc p.node) p.rest

interLoopWith :: Boolean -> Array Type -> Cursor -> Parsed Type
interLoopWith allowCond acc c
  | failed c || not (at "&" c) = done (TIntersection acc) c
  | otherwise =
      let n = next c
          raw = primaryWith allowCond n
          p = checkMemberSig false n raw.node raw.rest
      in interLoopWith allowCond (A.snoc acc p.node) p.rest

unionAfterWith :: Boolean -> Array Type -> Cursor -> Parsed Type
unionAfterWith allowCond acc c =
  let raw = intersectionWith allowCond c
      p = checkMemberSig true c raw.node raw.rest
  in if A.null acc && not (at "|" p.rest) then done p.node p.rest else unionLoopWith allowCond (A.snoc acc p.node) p.rest

unionLoopWith :: Boolean -> Array Type -> Cursor -> Parsed Type
unionLoopWith allowCond acc c
  | failed c || not (at "|" c) = done (TUnion acc) c
  | otherwise =
      let n = next c
          raw = intersectionWith allowCond n
          p = checkMemberSig true n raw.node raw.rest
      in unionLoopWith allowCond (A.snoc acc p.node) p.rest

unionType :: Cursor -> Parsed Type
unionType c
  | at "|" c = unionAfterWith false [] (next c)
  | otherwise =
      let first = intersectionWith false c
      in if not (failed first.rest) && at "|" first.rest then unionLoopWith false [first.node] first.rest else done first.node first.rest

intersectionWith :: Boolean -> Cursor -> Parsed Type
intersectionWith allowCond c
  | at "&" c = interAfterWith allowCond [] (next c)
  | otherwise =
      let first = primaryWith allowCond c
      in if not (failed first.rest) && at "&" first.rest then interLoopWith allowCond [first.node] first.rest else done first.node first.rest

primary :: Cursor -> Parsed Type
primary c = primaryWith false c

primaryCtorType :: Boolean -> Cursor -> Parsed Type
primaryCtorType abstract c =
  let generics = typeParameters (if abstract then next (next c) else next c)
      ps = signatureParameters generics.rest
      ret = parseType (expect "=>" ps.rest)
      ty = TFunction generics.node ps.node ret.node
  in done (TObject [{ at: index c, kind: ConstructorTypeKey abstract, numeric: false, optional: false, name: "", ty }]) ret.rest

primaryFnType :: Cursor -> Parsed Type
primaryFnType c =
  let generics = typeParameters c
      ps = signatureParameters generics.rest
      ret = returnType ps.node (expect "=>" ps.rest)
  in done (TFunction generics.node ps.node ret.node) ret.rest

primaryIdentRef :: String -> Cursor -> Parsed Type
primaryIdentRef tok c =
  let r1 = next (Names.strictWord false false tok c)
  in if failed r1 || tag r1 /= 6 then done (primitive (index c) tok []) r1
     else case S.tokenText (stream r1) (index r1) of
       "<" ->
         let args = typeArguments r1
         in arrays (primitive (index c) tok args.node) args.rest
       "." ->
         let ref = qualifiedName tok r1
             args = typeArguments ref.rest
         in arrays (primitive (index c) ref.node args.node) args.rest
       "[" -> arrays (primitive (index c) tok []) r1
       _ -> done (primitive (index c) tok []) r1

primaryWith :: Boolean -> Cursor -> Parsed Type
primaryWith allowCond c
  | failed c = done TInfer c
  | otherwise =
      let t = tag c
      in case t of
        _ | t == 1 || t == 10 ->
          let tok = token c
          in case tok of
          "readonly" ->
            let t = primary (enter (next c))
                result = case t.node of
                  TTuple info xs -> done (TTuple (info { readonly = true }) xs) t.rest
                  TArray inner -> done (TNamed (index c) "ReadonlyArray" [{at: index c + 1, ty: inner}]) t.rest
                  _ -> done t.node (issueAt (index c) 1354 "'readonly' type modifier is only permitted on array and tuple literal types." t.rest)
            in leave result
          "unique" | peekAt "symbol" c -> arrays (TUnique (index c) "") (next (next c))
          "infer" | tag (next c) == 1 || tag (next c) == 10 ->
            let p = next c
                after = name p
                bound = if at "extends" after then
                    let constraint = leave (unionType (next (enter after)))
                    in if allowCond && not (failed constraint.rest) && at "?" constraint.rest
                       then done TInfer after
                       else constraint
                  else done TInfer after
            in arrays (TInference (index c) (token p) bound.node) bound.rest
          "import" | peekAt "(" c || peekAt "." c -> importedType false c
          "typeof" ->
            let n1 = next c
            in if peekAt "import" c then importedType true n1
               else if tag n1 /= 1 && tag n1 /= 10 then arrays TInfer (syntaxError 1003 "Identifier expected." n1)
               else
                 let more parts pos
                       | not (failed pos) && at "." pos =
                           let part = next pos
                           in more (A.snoc parts (token part)) (name part)
                       | otherwise =
                           let q = typeQuery (TQuery (index n1) (token n1) parts) pos
                           in arrays q.node q.rest
                 in more [] (addQuery (token n1) (Names.reference n1))
          "keyof" ->
            let t = primary (enter (next c))
            in leave (done (TKeyOf t.node) t.rest)
          "abstract" | peekAt "new" c -> primaryCtorType true c
          "new" | peekAt "(" c || peekAt "<" c -> primaryCtorType false c
          -- Literal and keyword types end before a dot or a type argument list.
          -- Indexed accesses and arrays can still follow the completed type.
          "true" -> arrays (TLiteral "true" TBoolean) (nextKeyword c)
          "false" -> arrays (TLiteral "false" TBoolean) (nextKeyword c)
          "null" -> arrays TNull (nextKeyword c)
          "void" -> arrays TVoid (nextKeyword c)
          "this" -> arrays (TNamed (index c) "this" []) (nextKeyword (addThisType c))
          _ -> primaryIdentRef tok c
        6 -> case S.tokenText (stream c) (index c) of
          "{" ->
            let obj = objectType (next c)
            in arrays obj.node obj.rest
          "(" ->
            let n1 = next c
            in if peekAt "{" c || peekAt "[" c || parameterModifier n1 then
                 -- A parenthesized tuple/object type and a destructured parameter
                 -- have the same prefix. A modifier may also start a readonly array
                 -- type, so commit only after finding the arrow.
                 let ps = signatureParameters c
                 in if not (failed ps.rest) && at "=>" ps.rest then
                      let ret = returnType ps.node (next ps.rest)
                      in done (TFunction [] ps.node ret.node) ret.rest
                    else
                      let t = parseType n1
                      in arrays t.node (expect ")" t.rest)
               else if peekAt ")" c || peekAt "..." c ||
                   (let n2 = next n1
                    in at ":" n2 || at "?" n2 || at "," n2 || (isIdent n1 && at ")" n2 && peekAt "=>" n2)) then
                 primaryFnType c
               else
                 let t = parseType n1
                 in arrays t.node (expect ")" t.rest)
          "[" ->
            let items = tupleItems (index c) (next (enter c))
                unwrapped = leave (done (TTuple { at: index c, starts: items.node.starts, readonly: false } items.node.parts) items.rest)
            in arrays unwrapped.node unwrapped.rest
          "<" -> primaryFnType c
          "!" -> jsdocType true c c (leave (primary (enter (next c))))
          "?" ->
            if peekAt ">" c then done TAny (syntaxError 1110 "Type expected." (next c))
            else jsdocType true c c (leave (primary (enter (next c))))
          "-" | isNumber (next c) -> arrays (numericLiteral ("-" <> peek c)) (next (next c))
          _ -> done TInfer (problem 1110 "Type expected." c)
        3 -> arrays (TLiteral (token c) TString) (next c)
        2 -> arrays (numericLiteral (token c)) (next c)
        -- TS retains invalid escapes as raw text in a no-substitution literal
        -- type. Spans of a template literal type are checked separately below.
        4 -> arrays (TLiteral (token c) TString) (next c)
        7 ->
          let tpl = templateType c
          in arrays tpl.node tpl.rest
        _ -> done TInfer (problem 1110 "Type expected." c)

-- Keep delimiters in the raw chunks so declarations can reproduce
-- source escapes and nested template literal types without requoting.
templateType :: Cursor -> Parsed Type
templateType start = loop [] (nextChunk start)
  where
  loop acc pos =
    let value = parseType pos
        rest = value.rest
        more = A.snoc acc { headAt: index start, ty: value.node, tail: token rest }
    in if failed rest then done TInfer rest
       else case tag rest of
         9 -> done (TTemplate (token start) more) (nextChunk rest)
         8 -> loop more (nextChunk rest)
         _ -> done TInfer (problem 1005 "'}' expected." rest)

tupleItems :: Int -> Cursor -> Parsed { parts :: Array Type, starts :: Array Int }
tupleItems open startC = loop [] [] false false startC
  where
  isRestArray (TArray _) = true
  isRestArray (TReadonlyArray _) = true
  isRestArray _ = false
  loop acc starts optional variadic c
    | failed c || eof c || at "]" c = done { parts: acc, starts } (expect "]" c)
    | kind c == "invalid" = loop acc starts optional variadic (next c)
    | otherwise =
        let spread = at "..." c
            key = eat "..." c
            label = kind key == "identifier" && (peekAt ":" key || peekAt "?" key && at ":" (next (next key)))
            start = if label then next (eat "?" (next key)) else key
            value = typeInContext true start
            suffix = at "?" value.rest
            opt = if label then peekAt "?" key else suffix
            after = eat "?" value.rest
            checked
              | label && suffix = issueAt (index start) 5086 "A labeled tuple element is declared as optional with a question mark after the name and before the colon, rather than after the type." after
              | spread && suffix = issueAt (index start) 17019 "'?' at the end of a type is not valid TypeScript syntax." after
              | opt && variadic = issueAt (index key) 1266 "An optional element cannot follow a rest element." after
              | not opt && not spread && optional = issueAt (index key) 1257 "A required element cannot follow an optional element." after
              | otherwise = after
            slot = if not label && not opt && not spread then value.node
                   else TSlot { at: index c, start: open } (if label then token key else "") opt spread value.node
            more = A.snoc acc slot
            positions = A.snoc starts (index start)
        in if at "," checked || kind checked == "invalid" && not (failed checked) then
             loop more positions (optional || opt) (variadic || (spread && isRestArray value.node)) (next checked)
           else done { parts: more, starts: positions } (expect "]" checked)

-- An import type creates a type-only dependency at its own position.
-- It is part of the surrounding erasure span and never a runtime import.
importedType :: Boolean -> Cursor -> Parsed Type
-- Import types have no phase qualifier. Recover a dotted type name up
-- to the call site so both missing delimiters are located precisely.
importedType _ start | peek start == "." =
  let dot = next start
      key = next dot
      end = (qualifiedName (token key) (name key)).rest
      broken = expect "(" dot
  in done TInfer (if failed end || token end == ")" then broken else recoverAt (index end) 1005 "')' expected." broken)
importedType query start =
  let path = expect "(" (next start)
      literal = kind path == "string"
      -- The argument is a type syntactically. Only a string literal
      -- contributes a module dependency during checking.
      after = if literal then expect ")" (next path)
              else issueAt (index path) 1141 "String literal expected." (expect ")" (parseType path).rest)
      root = "import(" <> token path <> ")"
      dotted = token after == "."
      key = if dotted then next after else after
      source = if dotted then token key else "*"
      local = if dotted then root <> "." <> source else root
      spec = { at: index key, source, local, typeOnly: true, defaultImport: false }
      dep = { at: index path, path: unquote (token path), names: [spec]
            , first: index start, last: index after - 1, bare: false, forward: true }
      rest = addImport dep (if dotted then name key else after)
      more parts pos
        | not (failed pos) && token pos == "." =
            let part = next pos
            in more (A.snoc parts (token part)) (name part)
        | otherwise =
            let q = typeQuery (TQuery (index key) local parts) pos
            in arrays q.node q.rest
  in if not literal then
       let end = if dotted then (qualifiedName source (name key)).rest else after
       in arrays TAny (typeArguments end).rest
     else if query then more [] (addQuery local rest)
     else if not dotted then
       let args = typeArguments rest
       in arrays (TNamed (index start) root args.node) args.rest
     else
       let ref = qualifiedName local rest
           args = typeArguments ref.rest
       in arrays (TNamed (index key) ref.node args.node) args.rest

qualifiedName :: String -> Cursor -> Parsed String
qualifiedName root c =
  if not (failed c) && at "." c then member "" (index c) (next c)
  else done root c
  where
  declStop word = A.elem word
    [ "namespace", "module", "interface", "type", "class", "enum", "declare"
    , "export", "import", "var", "let", "const", "function", "abstract", "async" ]
  unfinished part = eof part || (lineBreak part && declStop (token part) &&
    not (A.elem (peek part) [";", ",", ")", "]", "}", ".", "<", "=", "|", "&", "?", ":"]))
  member prefix dotAt part
    | unfinished part =
        let nameSoFar = if prefix == "" then root else root <> "." <> CU.dropRight 1 prefix
        in done nameSoFar (syntaxErrorAfter dotAt 1003 "Identifier expected." part)
    | otherwise =
        let path = prefix <> token part
            rest = addTypeMember root path (name part)
        in if not (failed rest) && at "." rest
           then member (path <> ".") (index rest) (next rest)
           else done (root <> "." <> path) rest

arrays :: Type -> Cursor -> Parsed Type
arrays node rest
  | not (failed rest) && tag rest == 6 && at "[" rest && not (lineBreak rest) =
      let n1 = next rest
      in if at "]" n1 then
           arrays (TArray node) (next n1)
         else
           let key = parseType n1
           in arrays (TIndexed (index rest + 1) node key.node) (expect "]" key.rest)
  | otherwise = done node rest

propertyName :: Cursor -> String
propertyName c = case tag c of
  3 -> unquote (token c)
  4 -> unquote (token c)
  2 -> let raw = token c in fromMaybe raw (map decimal (parseNumber raw))
  6 | at "-" c && isNumber (next c) ->
      let raw = propertyName (next c)
      in if raw == "0" then raw else "-" <> raw
  _ -> token c

-- Preserve the expression in JavaScript and keep its identity available
-- to both class checking and type member lookup.
computedKey :: Cursor -> Parsed Type
computedKey root =
  let literal raw ty after = done (TLiteral raw ty) (expect "]" after)
  in case kind root of
    "number" -> done (numericLiteral (token root)) (expect "]" (next root))
    "string" -> literal (token root) TString (next root)
    "template" -> literal (token root) TString (nextChunk root)
    _ | token root == "-" && kind (next root) == "number" ->
      done (numericLiteral ("-" <> peek root)) (expect "]" (next (next root)))
    _ ->
      let ref = qualifiedName (token root) (addQuery (token root) (Names.reference root))
          q = TQuery (index root) (token root) (A.drop 1 (split (Pattern ".") ref.node))
      in if token ref.rest == "in" && kind (next ref.rest) == "identifier" then
           let rhsStart = next ref.rest
               rhs = qualifiedName (token rhsStart) (addQuery (token rhsStart) (Names.reference rhsStart))
               q2 = TQuery (index rhsStart) (token rhsStart) (A.drop 1 (split (Pattern ".") rhs.node))
           in done (TInstantiation TBoolean [{ at: index root, ty: q }, { at: index rhsStart, ty: q2 }]) (expect "]" rhs.rest)
         else if token ref.rest == "<" || token ref.rest == "(" then
           let targs = if token ref.rest == "<" then typeArguments ref.rest else done [] ref.rest
               skipCall depth cur
                 | eof cur || failed cur = cur
                 | token cur == "(" = skipCall (depth + 1) (next cur)
                 | token cur == ")" = if depth <= 1 then next cur else skipCall (depth - 1) (next cur)
                 | otherwise = skipCall depth (next cur)
               afterCall = if token targs.rest == "(" then skipCall 0 targs.rest else targs.rest
           in done (TInstantiation q targs.node) (expect "]" afterCall)
         else done q (expect "]" ref.rest)

-- Qualified keys retain their declaration identity. Other computed
-- expressions require ordinary value checking in the surrounding scope.
expressionKey :: (Cursor -> Parsed Expr) -> Cursor ->
  { computed :: Type, keyExpr :: Maybe Expr, rest :: Cursor }
expressionKey expression c
  | token c /= "[" = { computed: TInfer, keyExpr: Nothing, rest: c }
  | otherwise =
      let simple = computedKey (next c)
          isCallKey = case simple.node of
            TInstantiation _ _ -> true
            _ -> false
      in if not (failed simple.rest) && not isCallKey && not (A.elem (peek c) ["this", "super"]) then { computed: simple.node, keyExpr: Nothing, rest: simple.rest }
         else
           let parsed = expression (next c)
               afterBracket = if token parsed.rest == ":"
                              then syntaxError 1005 "']' expected." parsed.rest
                              else expect "]" parsed.rest
           in { computed: TInfer, keyExpr: Just parsed.node, rest: afterBracket }

-- The expression parser is supplied by the enclosing parser so a
-- nested call or generic argument list consumes its own commas.
parseInitializer :: Cursor -> Cursor
parseInitializer c = (history c).cfg.signatureInitializer c

-- Index signatures share their opening bracket with computed names.
-- A question mark before a value starts a conditional expression.
indexParameters :: Cursor -> Boolean
indexParameters c =
  at "..." c || parameterModifier c ||
    (isIdent c && (peekAt ":" c || peekAt "," c ||
      (peekAt "?" c && (let p2 = next (next c) in at ":" p2 || at "," p2 || at "]" p2))))

type IndexSignature =
  { at :: Int, name :: String, key :: Type, ty :: Type
  , readonly :: Boolean, isStatic :: Boolean, override :: Boolean }

isIndexMod :: String -> Boolean
isIndexMod = case _ of
  "readonly" -> true
  "static" -> true
  "public" -> true
  "private" -> true
  "protected" -> true
  "abstract" -> true
  "override" -> true
  "declare" -> true
  "export" -> true
  "async" -> true
  "accessor" -> true
  "const" -> true
  "in" -> true
  "out" -> true
  _ -> false

isDisallowedTypeMod :: String -> Boolean
isDisallowedTypeMod = case _ of
  "public" -> true
  "private" -> true
  "protected" -> true
  "abstract" -> true
  "static" -> true
  "override" -> true
  "declare" -> true
  "export" -> true
  "async" -> true
  "accessor" -> true
  _ -> false

isMemberKeyKind :: String -> Boolean
isMemberKeyKind = case _ of
  "identifier" -> true
  "number" -> true
  "string" -> true
  _ -> false

indexSignature :: Boolean -> Cursor -> Maybe (Parsed IndexSignature)
indexSignature inClass start = scan false false false false start
  where
  scan readonly isStatic override reported c =
    let t = tag c
    in if t == 6 && at "[" c then
      let first = next c
      in if isPunct first && at "]" first then
           let after = next first
               value = annotation after
               checked = issueAt (index start) 1096 "An index signature must have exactly one parameter." value.rest
           in Just (done { at: index c, name: "", key: TInfer, ty: value.node, readonly, isStatic, override } checked)
         else if indexParameters first then
           let arg = skipModifiers first
               id = eat "..." arg
               rest = at "..." arg
               modified = index arg /= index first
               optional = peekAt "?" id
               key = annotation (eat "?" (name id))
               initialized = at "=" key.rest
               end = parameterEnd first id key.rest
               multiple = at "," end && not (peekAt "]" end)
               trailing = at "," end && peekAt "]" end
               after = if multiple then remaining (next end) else expect "]" (eat "," end)
               missing = not (at ":" after)
               value = annotation after
               checked
                 | reported = value.rest
                 | multiple = issueAt (index id) 1096 "An index signature must have exactly one parameter." value.rest
                 | rest = issueAt (index arg) 1017 "An index signature cannot have a rest parameter." value.rest
                 | modified = issueAt (index id) 1018 "An index signature parameter cannot have an accessibility modifier." value.rest
                 | optional = issueAt (index id + 1) 1019 "An index signature parameter cannot have a question mark." value.rest
                 | initialized = issueAt (index id) 1020 "An index signature parameter cannot have an initializer." value.rest
                 | TInfer <- key.node = issueAt (index id) 1022 "An index signature parameter must have a type annotation." value.rest
                 -- Classes infer unannotated fields before checking their
                 -- index signatures. Keep this location while it is available.
                 | missing && inClass && plausible key.node =
                     issueAt (index start) 1021 "An index signature must have a type annotation." value.rest
                 | otherwise = value.rest
               cursor = if trailing && not reported then
                          issueAt (index end) 1025 "An index signature cannot have a trailing comma." checked else checked
               malformed = rest || modified || optional || initialized || multiple || not (at ":" (eat "?" (next id)))
               usable = not multiple && (not malformed || plausible key.node)
               item = { at: index id, name: if usable then token id else "", key: key.node
                      , ty: if missing && (reported || malformed) then TAny else value.node
                      , readonly, isStatic, override }
           in Just (done item cursor)
         else Nothing
    else if t == 1 || t == 10 then
      let word = token c
          s = stream c
          nIdx = index c + 1
          nt = S.tokenTag s nIdx
      in if isIndexMod word && (word == "static" || not (S.hasLineBreak s nIdx))
            && (nt == 1 || nt == 10 || (nt == 6 && S.isToken s nIdx "[")) then
           let duplicate = (word == "readonly" && readonly) || (word == "static" && isStatic)
               invalid = word /= "readonly" && (not inClass || word /= "static")
               misplaced = word == "static" && readonly
               checked
                 | reported = c
                 | invalid = issue 1071 ("'" <> word <> "' modifier cannot appear on an index signature.") c
                 | duplicate = issue 1030 ("'" <> word <> "' modifier already seen.") c
                 | misplaced = issue 1029 "'static' modifier must precede 'readonly' modifier." c
                 | otherwise = c
           in scan (readonly || word == "readonly") (isStatic || word == "static") (override || word == "override")
                (reported || invalid || duplicate || misplaced) (next checked)
         else Nothing
    else Nothing

  -- A malformed parameter short-circuits key-type checks. Keep
  -- signatures that can still contribute ordinary indexed accesses.
  plausible = case _ of
    TString -> true
    TNumber -> true
    TSymbol -> true
    TTemplate _ _ -> true
    TUnion keys -> A.all plausible keys
    TNamed _ _ _ -> true
    _ -> false
  skipModifiers p = if parameterModifier p then skipModifiers (next p) else p
  parameterEnd first id end =
    let after
          | token end == "=" = issueAt (index first) 2371
              "A parameter initializer is only allowed in a function or constructor implementation." (parseInitializer (next end))
          | token (eat "?" (next id)) /= ":" = issueAt (index first) 7006
              ("Parameter '" <> token id <> "' implicitly has an 'any' type.") end
          | otherwise = end
    in if parameterModifier first then issueAt (index first) 2369
         "A parameter property is only allowed in a constructor implementation." after else after
  remaining first
    | failed first || token first == "]" = expect "]" first
    | otherwise =
        let id = eat "..." (skipModifiers first)
            after = parameterEnd first id (annotation (eat "?" (name id))).rest
        in if token after == "," then remaining (next after) else expect "]" after

-- A quoted "#key" is an ordinary property. Only the unquoted token
-- declares a private identifier, and only a class may declare one.
publicKey :: Cursor -> Cursor
publicKey c
  | kind c == "number" && CU.takeRight 1 (token c) == "n" =
      issue 1539 "A 'bigint' literal cannot be used as a property name." c
  | CU.take 1 (token c) == "#" = issue 18016 "Private identifiers are not allowed outside class bodies." c
  | otherwise = c

-- Recognize a mapped member before parsing an ordinary object. The
-- "in" token distinguishes a binder from an index signature.
objectType :: Cursor -> Parsed Type
objectType c =
  let t = tag c
      maybeMapped =
        if t == 6 then
          let s = S.tokenText (stream c) (index c)
          in s == "[" || s == "+" || s == "-"
        else (t == 1 || t == 10) && at "readonly" c
  in if not maybeMapped then typeFields false c
     else
       let modifier text p
             | at text p = done text (next p)
             | (at "+" p || at "-" p) && peekAt text p =
                 done (token p <> text) (next (next p))
             | otherwise = done "" p
           ro = modifier "readonly" c
           key = next ro.rest
       in if at "[" ro.rest && kind key == "identifier" && peekAt "in" key then
            let keys = parseType (next (next key))
                rename = if at "as" keys.rest then parseType (next keys.rest) else done TInfer keys.rest
                opt = modifier "?" (expect "]" rename.rest)
                value = if at ":" opt.rest then parseType (next opt.rest)
                        else done TAny (issueAt (index c - 1) 7039 "Mapped object type implicitly has an 'any' template type." opt.rest)
                result = TMapped { at: index key, name: token key, keys: keys.node, rename: rename.node, renameAt: index keys.rest + 1, value: value.node
                                 , readonly: ro.node, optional: opt.node }
            in done result (expect "}" (eat ";" value.rest))
          else typeFields false c

-- Literal names are canonicalized in the parser. A computed reference
-- still belongs to a distinct key space until its symbol is resolved.
propertyKey :: FieldKind -> Maybe Boolean
propertyKey = case _ of
  NamedKey -> Just false
  ReadonlyKey -> Just false
  AccessorKey _ -> Just false
  ComputedKey _ _ -> Just true
  _ -> Nothing

fields :: Cursor -> Parsed Type
fields c = typeFields true c

typeFields :: Boolean -> Cursor -> Parsed Type
typeFields isInterface startC = loop false [] [] startC
  where
  -- Paired accessors share a type even if the annotation comes second.
  -- Defer implicit-any diagnostics until both halves are known.
  incomplete f = case f.ty of
    TInfer -> true
    _ -> false
  missing cursor f
    | not (incomplete f) = cursor
    | otherwise =
        let message = "Property '" <> f.name <> "' implicitly has type 'any', because its "
        in case f.kind of
          kind | isRead kind -> issueAt f.at 7033 (message <> "get accessor lacks a return type annotation.") cursor
          AccessorKey a ->
            let after = issueAt f.at 7032 (message <> "set accessor lacks a parameter type annotation.") cursor
                p = if S.lexeme (stream cursor) f.at == "[" then closeKey f.at + 2 else f.at + 2
                closeKey n
                  | n >= index cursor || S.lexeme (stream cursor) n == "]" = n
                  | otherwise = closeKey (n + 1)
            in if a.getter then after else issueAt p 7006
                 ("Parameter '" <> S.lexeme (stream cursor) p <> "' implicitly has an 'any' type.") after
          _ -> cursor
  isRead ReadonlyKey = true
  isRead (ComputedKey true _) = true
  isRead _ = false
  query (ComputedKey _ (TQuery _ _ _)) = true
  query (AccessorKey { key: TQuery _ _ _ }) = true
  query _ = false
  -- A contextual get/set can also be the member name. Commit only
  -- after a complete property name followed by a parameter list.
  -- Keep the lookahead in this helper. A compound pattern guard on
  -- loop can retain the previous member array across recursive calls.
  accessorKey key
    | lineBreak key = Nothing
    | kind key == "punct" && token key == "[" =
        let parsed = computedKey (next key)
        in if failed parsed.rest || token parsed.rest /= "(" then Nothing else Just parsed
    | isMemberKeyKind (kind key) && peek key == "(" = Just (done TInfer (next key))
    | otherwise = Nothing
  parseOrdinaryId acc c tok =
    let s = stream c
        nIdx = index c + 1
        nt = S.tokenTag s nIdx
        p = if tok == "readonly" && not (S.hasLineBreak s nIdx)
                 && (nt == 1 || nt == 10 || nt == 2 || nt == 3 || (nt == 6 && S.isToken s nIdx "["))
            then next c else c
        pSame = index c == index p
        checkedP = if pSame && S.unitAt s (S.start s (index c)) /= '#' then p else publicKey p
        parsed = if pSame && tok /= "new" then
                   let a = next checkedP
                       aOpt = at "?" a
                       b = if aOpt then next a else a
                       fn = at "(" b || at "<" b
                       t = if fn then method MethodKey c checkedP a b else property acc tok false checkedP a b
                   in done { at: index checkedP, numeric: false, kind: if fn then MethodKey else NamedKey
                           , name: tok, ty: t.node, optional: aOpt } t.rest
                 else member acc c checkedP
        item = case parsed.node.kind of
          ComputedKey _ key | not pSame -> parsed.node { kind = ComputedKey true key }
          NamedKey | not pSame -> parsed.node { kind = ReadonlyKey }
          _ -> parsed.node
        after = if at "," parsed.rest then next parsed.rest else semi parsed.rest
        readonlyMethod = case parsed.node.kind of
          ComputedMethod _ -> true
          MethodKey -> true
          _ -> false
        checked = if not pSame && readonlyMethod
          then issueAt (index c) 1024 "'readonly' modifier can only appear on a property declaration or index signature." after
          else after
    in done item checked
  parseOrdinary acc c =
    let parsed = member acc c (publicKey c)
        after = if at "," parsed.rest then next parsed.rest else semi parsed.rest
    in done parsed.node after
  loop pending paired acc c
    | failed c || eof c =
        let checked = if pending then foldl missing c acc else c
        in done (TObject acc) (expect "}" checked)
    | otherwise = case tag c of
          6 -> case S.tokenText (stream c) (index c) of
            "}" ->
              let checked = if pending then foldl missing c acc else c
              in done (TObject acc) (expect "}" checked)
            ";" -> loop pending paired acc (next c)
            "[" -> case indexSignature false c of
              Just sig ->
                let f = sig.node
                    item = { at: f.at, numeric: false, kind: IndexKey f.readonly f.key, name: f.name, ty: f.ty, optional: false }
                    after = if at "," sig.rest then next sig.rest else semi sig.rest
                in loop pending paired (if f.name == "" then acc else A.snoc acc item) after
              Nothing ->
                let r = parseOrdinary acc c
                in loop pending paired (A.snoc acc r.node) r.rest
            _ ->
              let r = parseOrdinary acc c
              in loop pending paired (A.snoc acc r.node) r.rest
          tTag | tTag == 1 || tTag == 10 ->
            let tok = token c
                isStmtKw = case tok of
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
            in if isStmtKw && not (let n1 = next c in isPunct n1 && (at ":" n1 || at "?" n1 || at "(" n1 || at "<" n1 || at ";" n1 || at "," n1 || at "}" n1)) then
              let skipToBrace p
                    | eof p || at "}" p = p
                    | otherwise = skipToBrace (next p)
                  err = syntaxError 1131 "Property or signature expected." c
              in done (TObject acc) (skipToBrace (next err))
            else if (tok == "get" || tok == "set") then case accessorKey (next c) of
              Just parsedKey ->
                let key = next c
                    raw = if token key == "[" then next key else key
                    label = case parsedKey.node of
                      TQuery _ root path -> joinWith "." (A.cons root path)
                      _ -> propertyName raw
                    q = case parsedKey.node of
                      named@(TQuery _ _ _) -> named
                      inst@(TInstantiation _ _) -> inst
                      _ -> TInfer
                    getter = tok == "get"
                    readKey = case q of
                      TInfer -> ReadonlyKey
                      _ -> ComputedKey true q
                    ps = parameters parsedKey.rest
                    parsed = returnAnnotation ps.node ps.rest
                    hasBody = token parsed.rest == "{"
                    skipBlock depth cur
                      | eof cur || failed cur = cur
                      | token cur == "{" = skipBlock (depth + 1) (next cur)
                      | token cur == "}" = if depth <= 1 then next cur else skipBlock (depth - 1) (next cur)
                      | otherwise = skipBlock depth (next cur)
                    afterBody = if hasBody then skipBlock 0 (issueAt (index parsed.rest) 1183 "An implementation cannot be declared in ambient contexts." parsed.rest) else parsed.rest
                    args = ps.node
                    first = case A.head args of
                      Just arg -> arg.ty
                      Nothing -> TAny
                    checked
                      | getter && not (A.null args) = issueAt (index key) 1054 "A 'get' accessor cannot have parameters." afterBody
                      | getter = afterBody
                      | A.length args /= 1 =
                          let err = issueAt (index key) 1049 "A 'set' accessor must have exactly one parameter." afterBody
                          in if A.null args then issueAt (index key) 7032 ("Property '" <> label <> "' implicitly has type 'any', because its set accessor lacks a parameter type annotation.") err else err
                      | token ps.rest == ":" = issueAt (index key) 1095 "A 'set' accessor cannot have a return type annotation." afterBody
                      | otherwise = afterBody
                    getterTy = case parsed.node of
                      TInfer | hasBody -> TAny
                      other -> other
                    item = { at: index key, numeric: kind raw == "number" || token raw == "-", name: label, optional: false
                           , kind: if getter then readKey else AccessorKey { key: q, write: first, getter: false, otherAt: -1 }
                           , ty: if getter then getterTy else first }
                    counterpart f = f.name == label && query f.kind == query item.kind &&
                      (case f.kind of
                        AccessorKey a -> not a.getter
                        other -> isRead other) &&
                      S.lexeme (stream c) (f.at - 1) == (if getter then "set" else "get")
                    pair f =
                      let get = if getter then item else f
                          set = if getter then f else item
                          write = case set.ty of
                            TInfer -> get.ty
                            _ -> set.ty
                          otherAt = if incomplete get && incomplete set then get.at else set.at
                      in get { kind = AccessorKey { key: q, write, getter: true, otherAt }
                             , ty = if incomplete get then write else get.ty
                             , at = if incomplete get && incomplete set then set.at else get.at }
                    merged = case A.findIndex counterpart acc of
                      Just i ->
                        let prev = fromMaybe item (A.index acc i)
                            get = if getter then item else prev
                            set = if getter then prev else item
                            otherAt = if incomplete get && incomplete set then get.at else set.at
                        in { acc: fromMaybe acc (A.modifyAt i pair acc)
                           , paired: A.snoc paired { name: label, query: query item.kind, otherAt } }
                      Nothing -> { acc: A.snoc acc item, paired }
                in loop (pending || incomplete item) merged.paired merged.acc (if token checked == "," then next checked else semi checked)
              Nothing ->
                let r = parseOrdinaryId acc c tok
                in loop pending paired (A.snoc acc r.node) r.rest
            else if isIndexMod tok then case indexSignature false c of
              Just sig ->
                let f = sig.node
                    item = { at: f.at, numeric: false, kind: IndexKey f.readonly f.key, name: f.name, ty: f.ty, optional: false }
                    after = if at "," sig.rest then next sig.rest else semi sig.rest
                in loop pending paired (if f.name == "" then acc else A.snoc acc item) after
              Nothing ->
                let n1 = next c
                in if isDisallowedTypeMod tok && not (lineBreak n1) && (isMemberKeyKind (kind n1) || (isPunct n1 && at "[" n1)) then
                     loop pending paired acc (next (issue 1070 ("'" <> tok <> "' modifier cannot appear on a type member.") c))
                   else
                     let r = parseOrdinaryId acc c tok
                     in loop pending paired (A.snoc acc r.node) r.rest
            else
              let r = parseOrdinaryId acc c tok
              in loop pending paired (A.snoc acc r.node) r.rest
          _ ->
            let r = parseOrdinary acc c
            in loop pending paired (A.snoc acc r.node) r.rest
  member acc start p
    | token p == "[" =
        let key = next p
            parsed = computedKey key
            after = parsed.rest
            args = eat "?" after
            fn = token args == "(" || token args == "<"
            t = if fn then method MethodKey start p after args else property acc label (propertyKey tag == Just true) p after args
            tag = case parsed.node of
              TQuery _ _ _ -> if fn then ComputedMethod parsed.node else ComputedKey false parsed.node
              TInstantiation _ _ -> if fn then ComputedMethod parsed.node else ComputedKey false parsed.node
              TLiteral _ TBigInt -> if fn then ComputedMethod parsed.node else ComputedKey false parsed.node
              _ -> if fn then MethodKey else NamedKey
            label = case parsed.node of
              TQuery _ root path -> joinWith "." (A.cons root path)
              _ -> propertyName key
        in done { at: index p, numeric: kind key == "number" || token key == "-", kind: tag, name: label, ty: t.node, optional: token after == "?" } t.rest
    | token p == "(" || token p == "<" = signature CallKey p p
    | token p == "new" && (peek p == "(" || peek p == "<") = signature ConstructKey p (next p)
    | otherwise =
        let k = kind p
            a = if k == "string" || k == "number" then next p else name p
            b = eat "?" a
            fn = token b == "(" || token b == "<"
            t = if fn then method MethodKey start p a b else property acc (propertyName p) false p a b
        in done { at: index p, numeric: k == "number", kind: if fn then MethodKey else NamedKey
                , name: propertyName p, ty: t.node, optional: token a == "?" } t.rest
  -- Preserve the complete name (including quotes and computed brackets)
  -- for diagnostics. A missing annotation does not end the member list.
  spelling key after = S.slice (stream key) (S.start (stream key) (index key)) (S.end (stream key) (index after - 1))
  property acc label computed key after c
    | at ":" c =
        let value = parseType (next c)
        in if failed value.rest || not (at "=" value.rest) then value else
             let first = next value.rest
                 checked = if isInterface then issue 1246 "An interface property cannot have an initializer." first
                           else issue 1247 "A type literal property cannot have an initializer." first
             in done value.node (parseInitializer checked)
    | A.any (\f -> f.name == label && propertyKey f.kind == Just computed) acc = done TAny c
    | otherwise = done TAny (issueAt (index key) 7008
        ("Member '" <> spelling key after <> "' implicitly has an 'any' type.") c)
  signature tag start p =
    let t = method tag start start p p
    in done { at: index start, numeric: false, kind: tag, name: "", ty: t.node, optional: false } t.rest
  method tag start key after c =
    let generics = typeParameters c
        ps = signatureParameters generics.rest
        absent code label = done TAny (issueAt (index start) code
          (label <> ", which lacks return-type annotation, implicitly has an 'any' return type.") ps.rest)
        ret = if at ":" ps.rest then returnType ps.node (next ps.rest) else case tag of
          CallKey -> absent 7020 "Call signature"
          ConstructKey -> absent 7013 "Construct signature"
          _ -> absent 7010 ("'" <> spelling key after <> "'")
    in done (TFunction generics.node ps.node ret.node) ret.rest

-- "is" is contextual and cannot be separated from the subject by a
-- line terminator. An ordinary type named "asserts" remains legal.
returnType :: Array Param -> Cursor -> Parsed Type
returnType ps c
  | failed c || not (isIdent c) = parseType c
  | otherwise =
      let n1 = next c
          assertion = at "asserts" c && isIdent n1 &&
            not (at "is" n1) && not (lineBreak n1)
          subject = if assertion then n1 else c
          after = next subject
          guardType = at "is" after && not (lineBreak after)
      in if not assertion && not guardType then parseType c
         else
           let args = case A.head ps of
                 Just p | p.name == "this" -> A.drop 1 ps
                 _ -> ps
               pos = fromMaybe (-1) (A.findIndex (\p -> p.name == token subject) args)
               target = if guardType then parseType (next after) else done TInfer after
           in done (TPredicate (index subject) (token subject) pos assertion target.node) target.rest

returnAnnotation :: Array Param -> Cursor -> Parsed Type
returnAnnotation ps c
  | not (at ":" c) = done TInfer c
  | otherwise =
      let t = returnType ps (next c)
      in done t.node (erase c t.rest)

annotation :: Cursor -> Parsed Type
annotation c
  | not (at ":" c) = done TInfer c
  | otherwise =
      let t = parseType (next c)
      in done t.node (erase c t.rest)

-- Object and array patterns share literal syntax, but each leaf must
-- declare a binding. Initializers and computed keys are ordinary expressions.
bindingPattern :: (Cursor -> Parsed Expr) -> String -> Cursor -> Parsed Expr
bindingPattern expression storage c = case unit of
  _
    | failed c -> done (Missing (index c)) c
    | token c == "{" ->
        let ps = separated "}" field (next (enter c))
        in leave (done (ObjectLit (index c) ps.node) ps.rest)
    | token c == "[" ->
        let arraySlots acc cur
              | failed cur = done acc cur
              | token cur == "]" = done acc (next cur)
              | eof cur = done acc (expect "]" cur)
              | token cur == "," = arraySlots (A.snoc acc (Missing (index cur))) (next cur)
              | token cur /= "..." && token cur /= "{" && token cur /= "[" && kind cur /= "identifier" =
                  done acc (next (syntaxError 1181 "Array element destructuring pattern expected." cur))
              | otherwise =
                  let p = slot cur
                      more = A.snoc acc p.node
                  in if failed p.rest then done more p.rest
                     else if token p.rest == "," then arraySlots more (next p.rest)
                     else if token p.rest == "]" then done more (next p.rest)
                     else done more (expect "]" p.rest)
            xs = arraySlots [] (next (enter c))
        in leave (done (ArrayLit (index c) xs.node) xs.rest)
    | otherwise -> done (Identifier (index c) (token c)) (Names.declaration storage c)
  where
  slot cur | token cur == "," = done (Missing (index cur)) cur
  slot cur | token cur == "..." = rest "]" cur
  slot cur = defaulted false cur
  -- Property names accept IdentifierName, whereas a shorthand or an
  -- explicit target must be an identifier accepted in binding position.
  field cur | token cur == "[" =
    let key = expression (next cur)
        target = expect ":" (expect "]" key.rest)
        value = defaulted false target
    in done { at: index cur, numeric: false, name: propertyName (next cur), computed: TInfer
            , keyExpr: Just key.node, accessor: "", method: false, value: value.node } value.rest
  field cur =
    let spread = token cur == "..."
        missing target = done (Missing (index target)) (issue 1005 "':' expected." (next target))
        missingKey target = done (Missing (index target)) (syntaxError 1005 "':' expected." (next target))
        value = if spread then rest "}" cur
                else if peek cur == ":" then
                  let target = next (next cur)
                  in if Names.keyword (token target) then missing (issue 1359 ("Identifier expected. '" <> token target <>
                      "' is a reserved word that cannot be used here.") target)
                     else defaulted false target
                else if kind cur == "string" || kind cur == "number" then missingKey cur
                else if Names.keyword (token cur) then missing cur
                else
                  let parsed = defaulted false cur
                  in if token parsed.rest == "?" then done parsed.node (next (syntaxError 1005 "',' expected." parsed.rest))
                     else parsed
        keyType = if kind cur == "number" && CU.takeRight 1 (token cur) == "n" then TBigInt else TInfer
    in done { at: index cur, numeric: kind cur == "number", name: propertyName cur, computed: keyType, keyExpr: Nothing, accessor: "", method: false, value: value.node } value.rest
  defaulted spread cur =
    let lhs = bindingPattern expression storage cur
        eq = lhs.rest
    in if token eq /= "=" then lhs else
      let rhs = expression (next (if spread then issue 1186 "A rest element cannot have an initializer." eq else eq))
      in done (Binary (index eq) (index eq + 1) "=" lhs.node rhs.node) rhs.rest
  rest close cur =
    let key = next cur
        target = if close == "}" && peek key == ":" && A.elem (kind key) ["identifier", "string", "number"]
                 then issue 2566 "A rest element cannot have a property name." (next (next key))
                 else key
        value = defaulted true target
        after = value.rest
        checked = if token after == "," && peek after == close then
                    issue 1013 "A rest parameter or binding pattern may not have a trailing comma." after
                  else after
    in done (Spread (index cur) value.node) checked

-- Type signatures have no implementation body to infer parameter types.
-- Ordinary parameters and paired accessors are checked with their context.
signatureParameters :: Cursor -> Parsed (Array Param)
signatureParameters c =
  let ps = parameters c
      binding cursor b = issueAt b.at 7031 ("Binding element '" <> b.name <> "' implicitly has an 'any' type.") cursor
      inspect cursor p = case p.ty, p.pattern of
        TInfer, Just pattern -> foldl binding cursor (Pattern.bindings pattern)
        TInfer, _ | p.rest -> issueAt p.at 7019 ("Rest parameter '" <> p.name <> "' implicitly has an 'any[]' type.") cursor
        TInfer, _ -> issueAt p.at 7006 ("Parameter '" <> p.name <> "' implicitly has an 'any' type.") cursor
        _, _ -> cursor
      annotate p = case p.ty of
        TInfer -> p { ty = if p.rest then TArray TAny else TAny }
        _ -> p
      missing p = case p.ty of
        TInfer -> true
        _ -> false
  in if A.any missing ps.node then done (map annotate ps.node) (foldl inspect ps.rest ps.node) else ps

parameters :: Cursor -> Parsed (Array Param)
parameters cursor =
  let ps = parametersWith (\c -> done (Missing (index c)) (parseInitializer c)) cursor
      exprAt = case _ of
        Identifier at _ -> at
        ObjectLit at _ -> at
        ArrayLit at _ -> at
        Spread at _ -> at
        Binary at _ _ _ _ -> at
        Missing at -> at
        _ -> 0
      checkPattern cur = case _ of
        Binary _ _ "=" lhs _ ->
          let pos = exprAt lhs
              cur1 = issueAt pos 2371 "A parameter initializer is only allowed in a function or constructor implementation." cur
          in checkPattern cur1 lhs
        ObjectLit _ props -> foldl (\acc prop -> checkPattern acc prop.value) cur props
        ArrayLit _ elems -> foldl checkPattern cur elems
        Spread _ inner -> checkPattern cur inner
        _ -> cur
      checkParam cur p = case p.pattern of
        Just pat -> checkPattern cur pat
        Nothing -> cur
  in done ps.node (foldl checkParam ps.rest ps.node)

parametersWith :: (Cursor -> Parsed Expr) -> Cursor -> Parsed (Array Param)
parametersWith expression = parameterList expression plain
  where
  noDecs c = done [] c
  plain c
    | parameterModifier c =
        let p = classParameter false noDecs expression c
        in done (p.node.param { at = index c }) (if p.node.start < 0 then p.rest else issueAt (index c) 2369 "A parameter property is only allowed in a constructor implementation." p.rest)
    | otherwise = parameter false expression c

type ClassParameter =
  { decorators :: Array Decorator, param :: Param, start :: Int, access :: String, readonly :: Boolean, override :: Boolean }

classParameters :: (Cursor -> Parsed (Array Decorator)) -> (Cursor -> Parsed Expr) -> Cursor -> Parsed (Array ClassParameter)
classParameters decoratorList expression = parameterList expression (classParameter true decoratorList expression)

isParamMod :: String -> Boolean
isParamMod = case _ of
  "public" -> true
  "private" -> true
  "protected" -> true
  "readonly" -> true
  "override" -> true
  "static" -> true
  "export" -> true
  "declare" -> true
  "abstract" -> true
  _ -> false

-- A modifier needs a following binding. In particular readonly and
-- override remain valid parameter names when followed by ':' or '='.
-- Check the next token's tag first: 99%+ of parameters are followed by ':',
-- '?', ',', ')', or '=', rejecting immediately without slicing any lexeme.
parameterModifier :: Cursor -> Boolean
parameterModifier p =
  let n = next p
      nt = tag n
  in (nt == 1 || nt == 10 || (nt == 6 && (at "..." n || at "{" n || at "[" n)))
       && isIdent p
       && isParamMod (token p)

classParameter :: Boolean -> (Cursor -> Parsed (Array Decorator)) -> (Cursor -> Parsed Expr) -> Cursor -> Parsed ClassParameter
classParameter inClass decoratorList expression start =
  let decs = if inClass && at "@" start then decoratorList start else done [] start
      modStart = decs.rest
  in scan decs.node modStart "" false false modStart
  where
  scan decorators modStart access ro override p
    | parameterModifier p =
        let word = token p
            visibility = word == "public" || word == "protected" || word == "private"
            checked
              | word == "abstract" = issue 1242 "'abstract' modifier can only appear on a class, method, or property declaration." p
              | not visibility && word /= "readonly" && word /= "override" =
                  issue 1090 ("'" <> word <> "' modifier cannot appear on a parameter.") p
              | visibility && access /= "" = issue 1028 "Accessibility modifier already seen." p
              | word == "readonly" && ro || word == "override" && override =
                  issue 1030 ("'" <> word <> "' modifier already seen.") p
              | word /= "readonly" && ro = issue 1029 ("'" <> word <> "' modifier must precede 'readonly' modifier.") p
              | visibility && override = issue 1029 ("'" <> word <> "' modifier must precede 'override' modifier.") p
              | otherwise = p
        in scan decorators modStart (if visibility then word else access) (ro || word == "readonly") (override || word == "override") (next checked)
    | otherwise =
        let parsed = parameter inClass expression (erase start p)
            first = if access == "" && not (ro || override) then -1 else index modStart
            checked
              | first < 0 = parsed.rest
              | at "..." p = issueAt first 1317 "A parameter property cannot be declared using a rest parameter." parsed.rest
              | at "{" p || at "[" p = issueAt first 1187 "A parameter property may not be declared using a binding pattern." parsed.rest
              | at "constructor" p = issueAt (index p) 2398 "'constructor' cannot be used as a parameter property name." parsed.rest
              | otherwise = parsed.rest
            paramNode = if first >= 0 && at "..." p then parsed.node { at = first } else parsed.node
        in done { decorators, param: paramNode, start: first, access: if access == "" then "public" else access, readonly: ro, override } checked

-- A receiver may be preceded by invalid modifiers or decorators.
-- Only commit the lookahead for a receiver. Ordinary constructor
-- parameters still need their own accessibility and modifier checks.
parameterList :: forall a. (Cursor -> Parsed Expr) -> (Cursor -> Parsed a) -> Cursor -> Parsed (Array a)
parameterList expression param c =
  let start = expect "(" c
      skip p
        | failed p = p
        | at "@" p =
            let value = expression (next p)
            in if index value.rest > index p then skip value.rest else p
        | parameterModifier p = skip (next p)
        | otherwise = p
      head = skip start
  in if not (failed head) && isIdent head && at "this" head then
       let checked = if index head == index start then head else syntaxErrorAt (index start) 1433
             "Neither decorators nor modifiers may be applied to 'this' parameters." head
           receiver = param checked
           rest = receiver.rest
           after = if at ")" rest then rest else expect "," rest
           ps = separated ")" param (erase start after)
       in done (A.cons receiver.node ps.node) ps.rest
     else separated ")" param start

parameter :: Boolean -> (Cursor -> Parsed Expr) -> Cursor -> Parsed Param
-- A leading or repeated comma is a missing parameter. The surrounding
-- list consumes the delimiter and can continue to the next binding.
parameter _ _ p | at "," p =
  done { at: index p, name: "", ty: TInfer, optional: false, rest: false, pattern: Nothing }
    (syntaxError 1138 "Parameter declaration expected." p)
parameter inClass expression p =
    let pPunct = tag p == 6
        variadic = pPunct && at "..." p
        id = if variadic then next p else p
        destructured = tag id == 6 && (at "{" id || at "[" id)
        idTok = if destructured then "" else token id
        parsed = if destructured then bindingPattern expression "parameter" id
                 else done (Identifier (index id) idTok) (Names.parameter inClass id)
        pattern = if destructured then Just parsed.node else Nothing
        name = if destructured then "__" <> show (index p) else idTok
        after = parsed.rest
        optional = at "?" after
        ann = annotation (if optional then next after else after)
        rest = erase after ann.rest
        base = { at: index p, name, ty: ann.node, optional, rest: variadic, pattern }
    in if not (at "=" rest) then done base rest else
         let value = expression (next rest)
             checked
               | optional = issueAt (index p) 1015 "Parameter cannot have question mark and initializer." value.rest
               | variadic = issueAt (index id) 1048 "A rest parameter cannot have an initializer." value.rest
               | otherwise = value.rest
             binding = Binary (index rest) (index rest + 1) "=" parsed.node value.node
         in done (base { optional = not variadic, pattern = Just binding }) checked
