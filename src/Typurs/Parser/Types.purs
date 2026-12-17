module Typurs.Parser.Types
  ( parseType, qualifiedName, heritage, typeArguments, typeParameters, declarationParameters, parameters, parametersWith, classParameters, bindingPattern, annotation, returnAnnotation, fields, propertyName, computedKey, publicKey, indexSignature ) where

import Prelude
import Data.Array as A
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Literal (unquote)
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
  | peek c == ">" = done [] (problem 1098 "Type parameter list cannot be empty." c)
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
  | peek c == ">" = done [] (problem 1099 "Type argument list cannot be empty." c)
  | otherwise = separated ">" argument (next c)
  where
  argument p =
    let t = parseType p
    in done { at: index p, ty: t.node } t.rest

-- Keep the position and spelling of a heritage name, even for keywords.
heritage :: Cursor -> Parsed Type
heritage c =
  let ref = qualifiedName (token c) (name c)
      args = typeArguments ref.rest
  in done (TNamed (index c) ref.node args.node) args.rest

parseType :: Cursor -> Parsed Type
parseType c
  | failed c = done TInfer c
  | otherwise =
      let test = unionType (enter c)
          result
            | token test.rest == "extends" && not (failed test.rest) && not (lineBreak test.rest) =
                let constraint = unionType (next test.rest)
                    yes = parseType (expect "?" constraint.rest)
                    no = parseType (expect ":" yes.rest)
                in done (TConditional "" test.node constraint.node yes.node no.node) no.rest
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
      TObject [{ kind: ConstructKey }] | token c == "new" || token c == "abstract" -> problemAt true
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
  | token c == "readonly" =
      let t = primary (enter (next c))
          result = case t.node of
            TTuple _ xs -> done (TTuple true xs) t.rest
            TArray inner -> done (TNamed (index c) "ReadonlyArray" [{at: index c + 1, ty: inner}]) t.rest
            _ -> done t.node (issueAt (index c) 1354 "'readonly' type modifier is only permitted on array and tuple literal types." t.rest)
      in leave result
  | token c == "unique" && peek c == "symbol" = arrays (done (TUnique (index c) "") (next (next c)))
  | kind c == "template" = arrays (done (TLiteral (token c) TString) (next c))
  | kind c == "templateHead" = arrays (templateType c)
  | token c == "infer" && kind (next c) == "identifier" =
      let p = next c
          after = name p
          constraint = if token after == "extends" then unionType (next (enter after)) else done TInfer after
          bound = if token after == "extends" then leave constraint else constraint
      in arrays (done (TInference (index c) (token p) bound.node) bound.rest)
  | token c == "import" && peek c == "(" = importedType false c
  | token c == "typeof" && peek c == "import" = importedType true (next c)
  | token c == "typeof" =
      let root = next c
          more parts pos
            | token pos == "." && not (failed pos) =
                let part = next pos
                in more (A.snoc parts (token part)) (name part)
            | otherwise = typeQuery (TQuery (index root) (token root) parts) pos
      in arrays (more [] (addQuery (token root) (name root)))
  | token c == "keyof" =
      let t = primary (enter (next c))
      in leave (done (TKeyOf t.node) t.rest)
  | token c == "[" =
      let items = tupleItems (next (enter c))
      in arrays (leave (done (TTuple false items.node) items.rest))
  | token c == "-" && kind (next c) == "number" =
      arrays (done (TLiteral ("-" <> peek c) TNumber) (next (next c)))
  | token c == "{" = arrays (objectType (next c))
  | token c == "abstract" && peek c == "new" = primary (next c)
  | token c == "new" && (peek c == "(" || peek c == "<") =
      let generics = typeParameters (next c)
          ps = parameters generics.rest
          ret = parseType (expect "=>" ps.rest)
          ty = TFunction generics.node ps.node ret.node
      in done (TObject [{ at: index c, kind: ConstructKey, numeric: false, optional: false, name: "", ty }]) ret.rest
  | token c == "(" && (peek c == "{" || peek c == "[") =
      -- A parenthesized tuple/object type and a destructured parameter
      -- have the same prefix. Commit only after finding the arrow.
      let ps = parameters c
      in if not (failed ps.rest) && token ps.rest == "=>" then
           let ret = returnType ps.node (next ps.rest)
           in done (TFunction [] ps.node ret.node) ret.rest
         else
           let t = parseType (next c)
           in arrays (done t.node (expect ")" t.rest))
  | token c == "<" || token c == "(" && (peek c == ")" || peek c == "..." || token (next (next c)) == ":" || token (next (next c)) == "?") =
      let generics = typeParameters c
          ps = parameters generics.rest
          ret = returnType ps.node (expect "=>" ps.rest)
      in done (TFunction generics.node ps.node ret.node) ret.rest
  | token c == "(" =
      let t = parseType (next c)
      in arrays (done t.node (expect ")" t.rest))
  | kind c == "number" = arrays (done (TLiteral (token c) TNumber) (next c))
  | kind c == "string" = arrays (done (TLiteral (token c) TString) (next c))
  | kind c == "identifier" =
      let ref = qualifiedName (token c) (next c)
          args = typeArguments ref.rest
      in arrays (done (primitive (index c) ref.node args.node) args.rest)
  | otherwise = done TInfer (problem 1110 "Type expected." c)

-- Keep delimiters in the raw chunks so declarations can reproduce
-- source escapes and nested template literal types without requoting.
templateType :: Cursor -> Parsed Type
templateType start = loop [] (next start)
  where
  loop acc pos =
    let value = parseType pos
        rest = value.rest
        more = A.snoc acc { ty: value.node, tail: token rest }
    in if failed rest then done TInfer rest
       else case kind rest of
         "templateTail" -> done (TTemplate (token start) more) (next rest)
         "templateMiddle" -> loop more (next rest)
         _ -> done TInfer (problem 1005 "'}' expected." rest)

tupleItems :: Cursor -> Parsed (Array Type)
tupleItems = loop [] false false
  where
  isRestArray (TArray _) = true
  isRestArray (TReadonlyArray _) = true
  isRestArray _ = false
  loop acc optional variadic c
    | failed c || eof c || token c == "]" = done acc (expect "]" c)
    | otherwise =
        let spread = token c == "..."
            key = eat "..." c
            label = kind key == "identifier" && (peek key == ":" || peek key == "?" && token (next (next key)) == ":")
            start = if label then next (eat "?" (next key)) else key
            value = parseType start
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
                   else TSlot (index c) (if label then token key else "") opt spread value.node
            more = A.snoc acc slot
        in if token checked == "," then loop more (optional || opt) (variadic || (spread && isRestArray value.node)) (next checked)
           else done more (expect "]" checked)

-- An import type creates a type-only dependency at its own position.
-- It is part of the surrounding erasure span and never a runtime import.
importedType :: Boolean -> Cursor -> Parsed Type
importedType query start =
  let path = expect "(" (next start)
      after = if kind path == "string" then expect ")" (next path)
              else problem 1141 "String literal expected." path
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
  in if query then arrays (more [] (addQuery local rest))
     else if not dotted then done TAny (issueAt (index start) 1340 "Module does not refer to a type, but is used as a type here." rest)
     else
       let ref = qualifiedName local rest
           args = typeArguments ref.rest
       in arrays (done (TNamed (index key) ref.node args.node) args.rest)

qualifiedName :: String -> Cursor -> Parsed String
qualifiedName prefix c
  | token c == "." && not (failed c) =
      let part = next c
      in qualifiedName (prefix <> "." <> token part) (name part)
  | otherwise = done prefix c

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
  | kind c == "string" = unquote (token c)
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
    "number" -> literal (token root) TNumber (next root)
    "string" -> literal (token root) TString (next root)
    _ | token root == "-" && kind (next root) == "number" ->
      literal ("-" <> peek root) TNumber (next (next root))
    _ ->
      let ref = qualifiedName (token root) (addQuery (token root) (name root))
      in done (TQuery (index root) (token root) (A.drop 1 (split (Pattern ".") ref.node))) (expect "]" ref.rest)

-- Class and type members share the index signature grammar. Speculate
-- through contextual modifiers, committing only after "[name:" so a
-- normal property called "private" or a computed name stays untouched.
type IndexSignature =
  { at :: Int, name :: String, key :: Type, ty :: Type
  , readonly :: Boolean, isStatic :: Boolean, override :: Boolean }

indexSignature :: Boolean -> Cursor -> Maybe (Parsed IndexSignature)
indexSignature inClass start = scan false false false false start
  where
  scan readonly isStatic override reported c
    | token c == "[" && token (next (next c)) == ":" =
        let arg = next c
            key = parseType (expect ":" (name arg))
            after = expect "]" key.rest
            value = if token after == ":" then parseType (next after)
                    else done TInfer (if reported then after else issueAt (index start) 1021 "An index signature must have a type annotation." after)
        in Just (done { at: index arg, name: token arg, key: key.node, ty: value.node, readonly, isStatic, override } value.rest)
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

-- A quoted "#key" is an ordinary property. Only the unquoted token
-- declares a private identifier, and only a class may declare one.
publicKey :: Cursor -> Cursor
publicKey c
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
     else fields c

fields :: Cursor -> Parsed Type
fields = loop []
  where
  loop acc c
    | failed c || eof c || token c == "}" = done (TObject acc) (expect "}" c)
    | (token c == "get" || token c == "set") && token (next (next c)) == "(" &&
        A.elem (kind (next c)) ["identifier", "number", "string"] =
        let key = next c
            label = propertyName key
            getter = token c == "get"
            ps = parameters (next key)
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
            item = { at: index key, numeric: kind key == "number", name: label, optional: false
                   , kind: if getter then ReadonlyKey else NamedKey, ty: if getter then parsed.node else first }
            -- Match only the opposite accessor. Leave duplicate declarations
            -- for the ordinary duplicate-member check.
            counterpart f = f.name == label && S.lexeme (stream c) (f.at - 1) == (if getter then "set" else "get")
            result = case A.findIndex counterpart acc of
              Just i -> fromMaybe acc (A.modifyAt i (\f -> if getter then item { kind = NamedKey } else f { kind = NamedKey }) acc)
              Nothing -> A.snoc acc item
        in loop result (if token checked == "," then next checked else semi checked)
    | token c == ";" = loop acc (next c)
    | Just sig <- indexSignature false c =
        let f = sig.node
            item = { at: f.at, numeric: false, kind: IndexKey f.readonly f.key, name: f.name, ty: f.ty, optional: false }
            after = if token sig.rest == "," then next sig.rest else semi sig.rest
        in loop (A.snoc acc item) after
    | otherwise =
        let p = if token c == "readonly" && not (lineBreak (next c)) && peek c /= ":" && peek c /= "?" then next c else c
            parsed = member (publicKey p)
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
        in loop (A.snoc acc item) checked
  member p
    | token p == "[" =
        let key = next p
            parsed = computedKey key
            after = parsed.rest
            args = eat "?" after
            fn = token args == "(" || token args == "<"
            t = if fn then method args else parseType (expect ":" args)
            tag = case parsed.node of
              TQuery _ _ _ -> if fn then ComputedMethod parsed.node else ComputedKey false parsed.node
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
            t = if fn then method b else parseType (expect ":" b)
        in done { at: index p, numeric: k == "number", kind: if fn then MethodKey else NamedKey
                , name: propertyName p, ty: t.node, optional: token a == "?" } t.rest
  signature tag start p =
    let t = method p
    in done { at: index start, numeric: false, kind: tag, name: "", ty: t.node, optional: false } t.rest
  method c =
    let generics = typeParameters c
        ps = parameters generics.rest
        ret = returnType ps.node (expect ":" ps.rest)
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
-- declare a binding. Only a default initializer is an ordinary expression.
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
  keyword word = A.elem word
    [ "break", "case", "catch", "class", "const", "continue", "debugger", "default", "delete"
    , "do", "else", "enum", "export", "extends", "false", "finally", "for", "function", "if"
    , "import", "in", "instanceof", "new", "null", "return", "super", "switch", "this", "throw"
    , "true", "try", "typeof", "var", "void", "while", "with" ]
  field cur =
    let spread = token cur == "..."
        missing target = done (Missing (index target)) (issue 1005 "':' expected." (next target))
        value = if spread then rest "}" cur
                else if peek cur == ":" then
                  let target = next (next cur)
                  in if keyword (token target) then missing (issue 1359 ("Identifier expected. '" <> token target <>
                      "' is a reserved word that cannot be used here.") target)
                     else defaulted false target
                else if keyword (token cur) || kind cur == "string" || kind cur == "number" then missing cur
                else defaulted false cur
    in done { at: index cur, numeric: kind cur == "number", name: propertyName cur, computed: TInfer, method: false, value: value.node } value.rest
  defaulted spread cur =
    let lhs = bindingPattern expression storage cur
        eq = lhs.rest
    in if token eq /= "=" then lhs else
      let rhs = expression (next (if spread then issue 1186 "A rest element cannot have an initializer." eq else eq))
      in done (Binary (index eq) "=" lhs.node rhs.node) rhs.rest
  rest close cur =
    let value = defaulted true (next cur)
        after = value.rest
        checked = if token after == "," && peek after == close then
                    issue 1013 "A rest parameter or binding pattern may not have a trailing comma." after
                  else after
    in done (Spread (index cur) value.node) checked

parameters :: Cursor -> Parsed (Array Param)
parameters cursor = parametersWith (\c -> done (Missing (index c)) (unsupported "defaults in a signature" c)) cursor

parametersWith :: (Cursor -> Parsed Expr) -> Cursor -> Parsed (Array Param)
parametersWith expression c = paramsIn false expression c

classParameters :: (Cursor -> Parsed Expr) -> Cursor -> Parsed (Array Param)
classParameters expression c = paramsIn true expression c

paramsIn :: Boolean -> (Cursor -> Parsed Expr) -> Cursor -> Parsed (Array Param)
paramsIn inClass expression c =
  let start = expect "(" c
  in if token start == "this" && not (failed start) then
       let receiver = param start
           rest = receiver.rest
           after = if token rest == ")" then rest else expect "," rest
           ps = separated ")" param (erase start after)
       in done (A.cons receiver.node ps.node) ps.rest
     else separated ")" param start
  where
  param p =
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
             binding = Binary (index rest) "=" parsed.node value.node
         in done (base { optional = not variadic, pattern = Just binding }) checked
