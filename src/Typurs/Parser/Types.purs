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
import Typurs.Syntax (Expr(..), FieldKind(..), TypeParam, TypeArg, Type(..), Param)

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
  | token c /= "<" = done [] c
  | peek c == ">" = done [] (next (next (issue 1098 "Type parameter list cannot be empty." c)))
  | otherwise = separated ">" parameter (next c)
  where
  parameter start =
    let modified pos = A.elem (token pos) ["in", "out", "const"] && kind (next pos) == "identifier" && peek pos /= "extends"
        modifier
          | not (modified start) = ""
          | token start == "in" && peek start == "out" && modified (next start) = "in out"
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
        bound = if token after == "extends" then parseType (next after) else done TInfer after
        value = if token bound.rest == "=" then parseType (next bound.rest) else done TInfer bound.rest
    in done { modifier, at: index p, name: token p, constraint: bound.node, defaultType: value.node
            , constraintAt: index after + 1, defaultAt: index bound.rest + 1 } value.rest

typeQuery :: Type -> Cursor -> Parsed Type
typeQuery target c
  | token c == "<" && not (lineBreak c) =
      let args = typeArguments c
      in done (TInstantiation target args.node) args.rest
  | otherwise = done target c

typeArguments :: Cursor -> Parsed (Array TypeArg)
typeArguments c
  | token c /= "<" = done [] c
  | peek c == ">" = done [] (next (next (issue 1099 "Type argument list cannot be empty." c)))
  | otherwise = separatedWithRecovery false ">" argument (next c)
  where
  argument p | token p == "," = done { at: index p, ty: TInfer } (syntaxError 1110 "Type expected." p)
  argument p =
    let t = parseType p
    in done { at: index p, ty: t.node } t.rest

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

typeInContext :: Boolean -> Cursor -> Parsed Type
typeInContext tuple c
  | failed c = done TInfer c
  | otherwise =
      let test = unionType (enter c)
          result
            | token test.rest == "extends" && not (failed test.rest) && not (lineBreak test.rest) =
                let constraint = unionType (next test.rest)
                    yes = parseType (expect "?" constraint.rest)
                    no = parseType (expect ":" yes.rest)
                in done (TConditional "" test.node constraint.node yes.node no.node) no.rest
            -- A question mark before a new operand introduces a
            -- conditional expression. In a tuple it marks an optional slot.
            | not (failed test.rest) && not (lineBreak test.rest) &&
              (token test.rest == "!" || not tuple && token test.rest == "?" &&
                (eof (next test.rest) || A.elem (peek test.rest) [",", ")", ";", "=", ">", "}"])) =
                jsdocType false c test.rest (done test.node (next test.rest))
            | otherwise = test
      in leave result

unionType :: Cursor -> Parsed Type
unionType c = sequenceOf "|" TUnion intersection c

intersection :: Cursor -> Parsed Type
intersection c = sequenceOf "&" TIntersection primary c

-- The arrow return type consumes all following union/intersection terms.
-- When a separator introduces a signature, require parentheses around
-- the entire signature, including after a leading separator.
sequenceOf :: String -> (Array Type -> Type) -> (Cursor -> Parsed Type) -> Cursor -> Parsed Type
sequenceOf separator build part start =
  let first = if token start == separator then following (next start) else part start
  in if token first.rest /= separator then first else loop [first.node] first.rest
  where
  following c =
    let parsed = part c
        problemAt constructor =
          let union = separator == "|"
              code = (if union then 1385 else 1387) + (if constructor then 1 else 0)
              label = if constructor then "Constructor" else "Function"
              target = if union then "a union" else "an intersection"
          in parsed { rest = issueAfter (index c - 1) code (label <> " type notation must be parenthesized when used in " <> target <> " type.") parsed.rest }
    in case parsed.node of
      TObject [{ kind: ConstructorTypeKey _ }] | token c == "new" || token c == "abstract" -> problemAt true
      TFunction _ _ _ | token c == "<" || token c == "(" && peek c /= "(" && peek c /= "<" -> problemAt false
      _ -> parsed
  loop acc c
    | token c /= separator || failed c = done (build acc) c
    | otherwise =
        let p = following (next c)
        in loop (A.snoc acc p.node) p.rest

primary :: Cursor -> Parsed Type
primary c
  | failed c = done TInfer c
  | token c == "!" || token c == "?" =
      jsdocType true c c (leave (primary (enter (next c))))
  | token c == "readonly" =
      let t = primary (enter (next c))
          result = case t.node of
            TTuple info xs -> done (TTuple (info { readonly = true }) xs) t.rest
            TArray inner -> done (TNamed (index c) "ReadonlyArray" [{at: index c + 1, ty: inner}]) t.rest
            _ -> done t.node (issueAt (index c) 1354 "'readonly' type modifier is only permitted on array and tuple literal types." t.rest)
      in leave result
  | token c == "unique" && peek c == "symbol" = arrays (done (TUnique (index c) "") (next (next c)))
  -- TS retains invalid escapes as raw text in a no-substitution literal
  -- type. Spans of a template literal type are checked separately below.
  | kind c == "template" = arrays (done (TLiteral (token c) TString) (next c))
  | kind c == "templateHead" = arrays (templateType c)
  | token c == "infer" && kind (next c) == "identifier" =
      let p = next c
          after = name p
          constraint = if token after == "extends" then unionType (next (enter after)) else done TInfer after
          bound = if token after == "extends" then leave constraint else constraint
      in arrays (done (TInference (index c) (token p) bound.node) bound.rest)
  | token c == "import" && A.elem (peek c) ["(", "."] = importedType false c
  | token c == "typeof" && peek c == "import" = importedType true (next c)
  | token c == "typeof" && kind (next c) /= "identifier" =
      arrays (done TInfer (syntaxError 1003 "Identifier expected." (next c)))
  | token c == "typeof" =
      let root = next c
          more parts pos
            | token pos == "." && not (failed pos) =
                let part = next pos
                in more (A.snoc parts (token part)) (name part)
            | otherwise = typeQuery (TQuery (index root) (token root) parts) pos
      in arrays (more [] (addQuery (token root) (Names.reference root)))
  | token c == "keyof" =
      let t = primary (enter (next c))
      in leave (done (TKeyOf t.node) t.rest)
  | token c == "[" =
      let items = tupleItems (index c) (next (enter c))
      in arrays (leave (done (TTuple { at: index c, starts: items.node.starts, readonly: false } items.node.parts) items.rest))
  | token c == "-" && kind (next c) == "number" =
      arrays (done (numericLiteral ("-" <> peek c)) (next (next c)))
  | token c == "{" = arrays (objectType (next c))
  | token c == "abstract" && peek c == "new" || token c == "new" && (peek c == "(" || peek c == "<") =
      let abstract = token c == "abstract"
          generics = typeParameters (if abstract then next (next c) else next c)
          ps = signatureParameters generics.rest
          ret = parseType (expect "=>" ps.rest)
          ty = TFunction generics.node ps.node ret.node
      in done (TObject [{ at: index c, kind: ConstructorTypeKey abstract, numeric: false, optional: false, name: "", ty }]) ret.rest
  | token c == "(" && (peek c == "{" || peek c == "[" || parameterModifier (next c)) =
      -- A parenthesized tuple/object type and a destructured parameter
      -- have the same prefix. A modifier may also start a readonly array
      -- type, so commit only after finding the arrow.
      let ps = signatureParameters c
      in if not (failed ps.rest) && token ps.rest == "=>" then
           let ret = returnType ps.node (next ps.rest)
           in done (TFunction [] ps.node ret.node) ret.rest
         else
           let t = parseType (next c)
           in arrays (done t.node (expect ")" t.rest))
  | token c == "<" || token c == "(" && (peek c == ")" || peek c == "..." || A.elem (token (next (next c))) [":", "?", ","] ||
      kind (next c) == "identifier" && token (next (next c)) == ")" && token (next (next (next c))) == "=>") =
      let generics = typeParameters c
          ps = signatureParameters generics.rest
          ret = returnType ps.node (expect "=>" ps.rest)
      in done (TFunction generics.node ps.node ret.node) ret.rest
  | token c == "(" =
      let t = parseType (next c)
      in arrays (done t.node (expect ")" t.rest))
  | kind c == "number" = arrays (done (numericLiteral (token c)) (next c))
  | kind c == "string" = arrays (done (TLiteral (token c) TString) (next c))
  -- Literal and keyword types end before a dot or a type argument list.
  -- Indexed accesses and arrays can still follow the completed type.
  | A.elem (token c) ["true", "false", "null", "void", "this"] =
      arrays (done (primitive (index c) (token c) []) (nextKeyword c))
  | kind c == "identifier" =
      let ref = qualifiedName (token c) (Names.reference c)
          args = typeArguments ref.rest
      in arrays (done (primitive (index c) ref.node args.node) args.rest)
  | otherwise = done TInfer (problem 1110 "Type expected." c)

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
       else case kind rest of
         "templateTail" -> done (TTemplate (token start) more) (nextChunk rest)
         "templateMiddle" -> loop more (nextChunk rest)
         _ -> done TInfer (problem 1005 "'}' expected." rest)

tupleItems :: Int -> Cursor -> Parsed { parts :: Array Type, starts :: Array Int }
tupleItems open = loop [] [] false false
  where
  isRestArray (TArray _) = true
  isRestArray (TReadonlyArray _) = true
  isRestArray _ = false
  loop acc starts optional variadic c
    | failed c || eof c || token c == "]" = done { parts: acc, starts } (expect "]" c)
    | kind c == "invalid" = loop acc starts optional variadic (next c)
    | otherwise =
        let spread = token c == "..."
            key = eat "..." c
            label = kind key == "identifier" && (peek key == ":" || peek key == "?" && token (next (next key)) == ":")
            start = if label then next (eat "?" (next key)) else key
            value = typeInContext true start
            suffix = token value.rest == "?"
            opt = if label then peek key == "?" else suffix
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
        in if token checked == "," || kind checked == "invalid" && not (failed checked) then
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
        | otherwise = typeQuery (TQuery (index key) local parts) pos
  in if not literal then
       let end = if dotted then (qualifiedName source (name key)).rest else after
       in arrays (done TAny (typeArguments end).rest)
     else if query then arrays (more [] (addQuery local rest))
     else if not dotted then
       let args = typeArguments rest
       in arrays (done (TNamed (index start) root args.node) args.rest)
     else
       let ref = qualifiedName local rest
           args = typeArguments ref.rest
       in arrays (done (TNamed (index key) ref.node args.node) args.rest)

qualifiedName :: String -> Cursor -> Parsed String
qualifiedName root c =
  if token c == "." && not (failed c) then member "" (next c)
  else done root c
  where
  member prefix part =
    let path = prefix <> token part
        rest = addTypeMember root path (name part)
    in if token rest == "." && not (failed rest)
       then member (path <> ".") (next rest)
       else done (root <> "." <> path) rest

arrays :: Parsed Type -> Parsed Type
arrays p
  | not (failed p.rest) && token p.rest == "[" && not (lineBreak p.rest) && peek p.rest == "]" =
      arrays (done (TArray p.node) (next (next p.rest)))
  | not (failed p.rest) && token p.rest == "[" && not (lineBreak p.rest) =
      let key = parseType (next p.rest)
      in arrays (done (TIndexed (index p.rest + 1) p.node key.node) (expect "]" key.rest))
  | otherwise = p

propertyName :: Cursor -> String
propertyName c
  | kind c == "string" || kind c == "template" = unquote (token c)
  | kind c == "number" = fromMaybe (token c) (map decimal (parseNumber (token c)))
  | token c == "-" && kind (next c) == "number" =
      let raw = propertyName (next c)
      in if raw == "0" then raw else "-" <> raw
  | otherwise = token c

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
      in done (TQuery (index root) (token root) (A.drop 1 (split (Pattern ".") ref.node))) (expect "]" ref.rest)

-- Qualified keys retain their declaration identity. Other computed
-- expressions require ordinary value checking in the surrounding scope.
expressionKey :: (Cursor -> Parsed Expr) -> Cursor ->
  { computed :: Type, keyExpr :: Maybe Expr, rest :: Cursor }
expressionKey expression c
  | token c /= "[" = { computed: TInfer, keyExpr: Nothing, rest: c }
  | otherwise =
      let simple = computedKey (next c)
      in if not (failed simple.rest) && not (A.elem (peek c) ["this", "super"]) then { computed: simple.node, keyExpr: Nothing, rest: simple.rest }
         else
           let parsed = expression (next c)
           in { computed: TInfer, keyExpr: Just parsed.node, rest: expect "]" parsed.rest }

-- The expression parser is supplied by the enclosing parser so a
-- nested call or generic argument list consumes its own commas.
parseInitializer :: Cursor -> Cursor
parseInitializer c = (history c).signatureInitializer c

-- Index signatures share their opening bracket with computed names.
-- A question mark before a value starts a conditional expression.
indexParameters :: Cursor -> Boolean
indexParameters c =
  token c == "..." || parameterModifier c ||
    (kind c == "identifier" && (peek c == ":" || peek c == "," ||
      (peek c == "?" && A.elem (peek (next c)) [":", ",", "]"])))

type IndexSignature =
  { at :: Int, name :: String, key :: Type, ty :: Type
  , readonly :: Boolean, isStatic :: Boolean, override :: Boolean }

indexSignature :: Boolean -> Cursor -> Maybe (Parsed IndexSignature)
indexSignature inClass start = scan false false false false start
  where
  scan readonly isStatic override reported c
    | token c == "[" && peek c == "]" =
        let after = next (next c)
            value = annotation after
            checked = issueAt (index start) 1096 "An index signature must have exactly one parameter." value.rest
        in Just (done { at: index c, name: "", key: TInfer, ty: value.node, readonly, isStatic, override } checked)
    | token c == "[" && indexParameters (next c) =
        let first = next c
            arg = skipModifiers first
            id = eat "..." arg
            rest = token arg == "..."
            modified = index arg /= index first
            optional = peek id == "?"
            key = annotation (eat "?" (name id))
            initialized = token key.rest == "="
            end = parameterEnd first id key.rest
            multiple = token end == "," && peek end /= "]"
            trailing = token end == "," && peek end == "]"
            after = if multiple then remaining (next end) else expect "]" (eat "," end)
            missing = token after /= ":"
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
            malformed = rest || modified || optional || initialized || multiple || token (eat "?" (next id)) /= ":"
            usable = not multiple && (not malformed || plausible key.node)
            item = { at: index id, name: if usable then token id else "", key: key.node
                   , ty: if missing && (reported || malformed) then TAny else value.node
                   , readonly, isStatic, override }
        in Just (done item cursor)
    | kind c == "identifier" && (peek c == "[" || kind (next c) == "identifier")
      && A.elem (token c)
        ["readonly", "static", "public", "private", "protected", "abstract", "override",
         "declare", "export", "async", "accessor", "const", "in", "out"]
      && (token c == "static" || not (lineBreak (next c))) =
        let word = token c
            duplicate = (word == "readonly" && readonly) || (word == "static" && isStatic)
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
    | otherwise = Nothing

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
  let modifier text p
        | token p == text = done text (next p)
        | (token p == "+" || token p == "-") && peek p == text =
            done (token p <> text) (next (next p))
        | otherwise = done "" p
      ro = modifier "readonly" c
      key = next ro.rest
  in if token ro.rest == "[" && kind key == "identifier" && peek key == "in" then
       let keys = parseType (next (next key))
           rename = if token keys.rest == "as" then parseType (next keys.rest) else done TInfer keys.rest
           opt = modifier "?" (expect "]" rename.rest)
           value = if token opt.rest == ":" then parseType (next opt.rest)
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
fields = typeFields true

typeFields :: Boolean -> Cursor -> Parsed Type
typeFields isInterface = loop false []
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
  accessorName c
    | token c /= "get" && token c /= "set" = Nothing
    | otherwise = accessorKey (next c)
  accessorKey key
    | lineBreak key = Nothing
    | token key == "[" =
        let parsed = computedKey (next key)
        in if failed parsed.rest || token parsed.rest /= "(" then Nothing else Just parsed
    | peek key == "(" && A.elem (kind key) ["identifier", "number", "string"] = Just (done TInfer (next key))
    | otherwise = Nothing
  loop pending acc c
    | failed c || eof c || token c == "}" =
        let checked = if pending then foldl missing c acc else c
        in done (TObject acc) (expect "}" checked)
    | Just parsedKey <- accessorName c =
        let key = next c
            raw = if token key == "[" then next key else key
            label = case parsedKey.node of
              TQuery _ root path -> joinWith "." (A.cons root path)
              _ -> propertyName raw
            q = case parsedKey.node of
              named@(TQuery _ _ _) -> named
              _ -> TInfer
            getter = token c == "get"
            readKey = case q of
              TInfer -> ReadonlyKey
              _ -> ComputedKey true q
            ps = parameters parsedKey.rest
            parsed = returnAnnotation ps.node ps.rest
            args = ps.node
            first = case A.head args of
              Just arg -> arg.ty
              Nothing -> TAny
            checked
              | getter && not (A.null args) = issueAt (index key) 1054 "A 'get' accessor cannot have parameters." parsed.rest
              | getter = parsed.rest
              | A.length args /= 1 =
                  let err = issueAt (index key) 1049 "A 'set' accessor must have exactly one parameter." parsed.rest
                  in if A.null args then issueAt (index key) 7032 ("Property '" <> label <> "' implicitly has type 'any', because its set accessor lacks a parameter type annotation.") err else err
              | token ps.rest == ":" = issueAt (index key) 1095 "A 'set' accessor cannot have a return type annotation." parsed.rest
              | otherwise = parsed.rest
            item = { at: index key, numeric: kind raw == "number" || token raw == "-", name: label, optional: false
                   , kind: if getter then readKey else AccessorKey { key: q, write: first, getter: false }
                   , ty: if getter then parsed.node else first }
            -- Match only the opposite accessor. Leave duplicate declarations
            -- for the ordinary duplicate-member check.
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
              in get { kind = AccessorKey { key: q, write, getter: true }
                     , ty = if incomplete get then write else get.ty
                     , at = if incomplete get && incomplete set then set.at else get.at }
            result = case A.findIndex counterpart acc of
              Just i -> fromMaybe acc (A.modifyAt i pair acc)
              Nothing -> A.snoc acc item
        in loop (pending || incomplete item) result (if token checked == "," then next checked else semi checked)
    | token c == ";" = loop pending acc (next c)
    | Just sig <- indexSignature false c =
        let f = sig.node
            item = { at: f.at, numeric: false, kind: IndexKey f.readonly f.key, name: f.name, ty: f.ty, optional: false }
            after = if token sig.rest == "," then next sig.rest else semi sig.rest
        in loop pending (if f.name == "" then acc else A.snoc acc item) after
    | A.elem (token c) ["public", "private", "protected", "abstract", "static", "override", "declare", "export", "async", "accessor"] &&
      not (lineBreak (next c)) && (peek c == "[" || A.elem (kind (next c)) ["identifier", "number", "string"]) =
        loop pending acc (next (issue 1070 ("'" <> token c <> "' modifier cannot appear on a type member.") c))
    | otherwise =
        let p = if token c == "readonly" && not (lineBreak (next c)) &&
                  (peek c == "[" || A.elem (kind (next c)) ["identifier", "number", "string"]) then next c else c
            parsed = member acc c (publicKey p)
            item = case parsed.node.kind of
              ComputedKey _ key | index c /= index p -> parsed.node { kind = ComputedKey true key }
              NamedKey | index c /= index p -> parsed.node { kind = ReadonlyKey }
              _ -> parsed.node
            after = if token parsed.rest == "," then next parsed.rest else semi parsed.rest
            readonlyMethod = case parsed.node.kind of
              ComputedMethod _ -> true
              MethodKey -> true
              _ -> false
            checked = if index c /= index p && readonlyMethod
              then issueAt (index c) 1024 "'readonly' modifier can only appear on a property declaration or index signature." after
              else after
        in loop pending (A.snoc acc item) checked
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
    | token c == ":" =
        let value = parseType (next c)
        in if token value.rest /= "=" || failed value.rest then value else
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
        ret = if token ps.rest == ":" then returnType ps.node (next ps.rest) else case tag of
          CallKey -> absent 7020 "Call signature"
          ConstructKey -> absent 7013 "Construct signature"
          _ -> absent 7010 ("'" <> spelling key after <> "'")
    in done (TFunction generics.node ps.node ret.node) ret.rest

-- "is" is contextual and cannot be separated from the subject by a
-- line terminator. An ordinary type named "asserts" remains legal.
returnType :: Array Param -> Cursor -> Parsed Type
returnType ps c
  | failed c || kind c /= "identifier" = parseType c
  | otherwise =
      let assertion = token c == "asserts" && kind (next c) == "identifier" &&
            peek c /= "is" && not (lineBreak (next c))
          subject = if assertion then next c else c
          after = next subject
          guardType = token after == "is" && not (lineBreak after)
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
  | token c /= ":" = done TInfer c
  | otherwise =
      let t = returnType ps (next c)
      in done t.node (erase c t.rest)

annotation :: Cursor -> Parsed Type
annotation c
  | token c /= ":" = done TInfer c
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
        let xs = separated "]" slot (next (enter c))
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
        value = if spread then rest "}" cur
                else if peek cur == ":" then
                  let target = next (next cur)
                  in if Names.keyword (token target) then missing (issue 1359 ("Identifier expected. '" <> token target <>
                      "' is a reserved word that cannot be used here.") target)
                     else defaulted false target
                else if Names.keyword (token cur) || kind cur == "string" || kind cur == "number" then missing cur
                else defaulted false cur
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
parameters cursor = parametersWith (\c -> done (Missing (index c)) (unsupported "defaults in a signature" c)) cursor

parametersWith :: (Cursor -> Parsed Expr) -> Cursor -> Parsed (Array Param)
parametersWith expression = parameterList expression plain
  where
  plain c
    | parameterModifier c =
        let p = classParameter false expression c
        in done (p.node.param { at = index c }) (if p.node.start < 0 then p.rest else issueAt (index c) 2369 "A parameter property is only allowed in a constructor implementation." p.rest)
    | otherwise = parameter false expression c

type ClassParameter =
  { param :: Param, start :: Int, access :: String, readonly :: Boolean, override :: Boolean }

classParameters :: (Cursor -> Parsed Expr) -> Cursor -> Parsed (Array ClassParameter)
classParameters expression = parameterList expression (classParameter true expression)

-- A modifier needs a following binding. In particular readonly and
-- override remain valid parameter names when followed by ':' or '='.
parameterModifier :: Cursor -> Boolean
parameterModifier p =
  A.elem (token p) ["public", "private", "protected", "readonly", "override", "static", "export", "declare", "abstract"] &&
    (kind (next p) == "identifier" || A.elem (peek p) ["...", "{", "["])

classParameter :: Boolean -> (Cursor -> Parsed Expr) -> Cursor -> Parsed ClassParameter
classParameter inClass expression start = scan "" false false start
  where
  scan access ro override p
    | parameterModifier p =
        let word = token p
            visibility = A.elem word ["public", "protected", "private"]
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
        in scan (if visibility then word else access) (ro || word == "readonly") (override || word == "override") (next checked)
    | otherwise =
        let parsed = parameter inClass expression (erase start p)
            first = if access == "" && not (ro || override) then -1 else index start
            checked
              | first < 0 = parsed.rest
              | token p == "..." = issueAt first 1317 "A parameter property cannot be declared using a rest parameter." parsed.rest
              | token p == "{" || token p == "[" = issueAt first 1187 "A parameter property may not be declared using a binding pattern." parsed.rest
              | token p == "constructor" = issueAt (index p) 2398 "'constructor' cannot be used as a parameter property name." parsed.rest
              | otherwise = parsed.rest
        in done { param: parsed.node, start: first, access: if access == "" then "public" else access, readonly: ro, override } checked

-- A receiver may be preceded by invalid modifiers or decorators.
-- Only commit the lookahead for a receiver. Ordinary constructor
-- parameters still need their own accessibility and modifier checks.
parameterList :: forall a. (Cursor -> Parsed Expr) -> (Cursor -> Parsed a) -> Cursor -> Parsed (Array a)
parameterList expression param c =
  let start = expect "(" c
      skip p
        | failed p = p
        | token p == "@" =
            let value = expression (next p)
            in if index value.rest > index p then skip value.rest else p
        | parameterModifier p = skip (next p)
        | otherwise = p
      head = skip start
  in if token head == "this" && not (failed head) then
       let checked = if index head == index start then head else syntaxErrorAt (index start) 1433
             "Neither decorators nor modifiers may be applied to 'this' parameters." head
           receiver = param checked
           rest = receiver.rest
           after = if token rest == ")" then rest else expect "," rest
           ps = separated ")" param (erase start after)
       in done (A.cons receiver.node ps.node) ps.rest
     else separated ")" param start

parameter :: Boolean -> (Cursor -> Parsed Expr) -> Cursor -> Parsed Param
-- A leading or repeated comma is a missing parameter. The surrounding
-- list consumes the delimiter and can continue to the next binding.
parameter _ _ p | token p == "," =
  done { at: index p, name: "", ty: TInfer, optional: false, rest: false, pattern: Nothing }
    (syntaxError 1138 "Parameter declaration expected." p)
parameter inClass expression p =
    let id = eat "..." p
        variadic = token p == "..."
        destructured = token id == "{" || token id == "["
        parsed = if destructured then bindingPattern expression "parameter" id
                 else done (Identifier (index id) (token id)) (Names.parameter inClass id)
        pattern = if destructured then Just parsed.node else Nothing
        name = if destructured then "__" <> show (index p) else token id
        after = parsed.rest
        optional = token after == "?"
        ann = annotation (eat "?" after)
        rest = erase after ann.rest
        base = { at: index p, name, ty: ann.node, optional, rest: variadic, pattern }
    in if token rest /= "=" then done base rest else
         let value = expression (next rest)
             checked
               | optional = issueAt (index p) 1015 "Parameter cannot have question mark and initializer." value.rest
               | variadic = issueAt (index id) 1048 "A rest parameter cannot have an initializer." value.rest
               | otherwise = value.rest
             binding = Binary (index rest) (index rest + 1) "=" parsed.node value.node
         in done (base { optional = not variadic, pattern = Just binding }) checked
