module Typurs.Parser.Class (classDecl, classExpression, construct, ambientInitializer, interfaceBases, elementKey) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.String (joinWith)
import Data.String.CodeUnits as CU
import Data.List (List(..))
import Data.Maybe (Maybe(..))
import Data.List as List
import Typurs.Parser.Names as Names
import Typurs.Parser.ParameterProperties as Properties
import Typurs.Parser.Cursor
import Typurs.Parser.Types (annotation, returnAnnotation, classParameters, qualifiedName, heritage, expressionKey, indexSignature, propertyName, publicKey, typeArguments, typeParameters, declarationParameters)
import Typurs.Scanner as S
import Typurs.Syntax (Decorator, Param, ParamDecorator, TypeArg, ClassDecl, ClassMember, Expr(..), Stmt(..), Type(..))

type ExpressionParser = Cursor -> Parsed Expr
type DecoratorParser = Cursor -> Parsed (Array Decorator)
type BodyParser = Array Param -> Cursor -> Parsed (Array Stmt)

-- A class contributes both an instance type and a constructor value. Preserve
-- the JavaScript extends expression but discard its type arguments.
classDecl :: BodyParser -> ExpressionParser -> ExpressionParser -> DecoratorParser -> Boolean -> Cursor -> Cursor -> Parsed Stmt
classDecl block expression base decoratorList ambient start head =
  let result = parseClass block expression base decoratorList false ambient start head
  in done (Class result.node) result.rest

classExpression :: BodyParser -> ExpressionParser -> ExpressionParser -> DecoratorParser -> Cursor -> Parsed Expr
classExpression block expression base decoratorList head =
  let result = parseClass block expression base decoratorList true false head head
  in done (ClassExpr (index head) result.node) result.rest

parseClass :: BodyParser -> ExpressionParser -> ExpressionParser -> DecoratorParser -> Boolean -> Boolean -> Cursor -> Cursor -> Parsed ClassDecl
parseClass block expression base decoratorList asValue ambient start head =
  let -- Class strict mode includes annotations and nested functions.
      inClass = (history head).inClass
      mark flag c@(Cursor s i d keep f h) = if inClass then c else Cursor s i d keep f (h { inClass = flag })
      abstract = token head == "abstract"
      keyword = if abstract then erase head (next head) else head
      id = mark true (next keyword)
      defaulted = not asValue && token start == "export" && peek start == "default"
      anonymous = (asValue || defaulted) && A.elem (token id) ["extends", "implements", "{", "<"]
      afterName = if anonymous then id else if A.elem (token id) ["void", "null", "true", "false"] then problem 1005 "'{' expected." id
                  else name (Names.typeName 2414 "Class" id)
      generics = declarationParameters true true afterName
      heritageStart = erase afterName generics.rest
      bases = clauses false base heritageStart
      thisTypesBefore = (history bases.rest).cold.thisTypes
      body = members block expression decoratorList ambient abstract bases.node.derived (expect "{" bases.rest)
      decl =
        { at: if anonymous then index head else index id
        , name: if not anonymous then token id else if defaulted then "default" else "#class" <> show (index head)
        , params: generics.node
        , decorators: [], parent: bases.node.ty, baseExpression: bases.node.value, implements: bases.node.contracts
        , members: body.node.members, staticBlocks: body.node.blocks, ambient, abstract
        , hasThisType: (history body.rest).cold.thisTypes > thisTypesBefore
        }
      after = if ambient then eraseDeclaration start body.rest else Properties.declareFields (index bases.rest) body.node.members body.rest
  in done decl (endTargetScope bases.rest (mark false after))

parent :: ExpressionParser -> Cursor -> Parsed { ty :: Type, value :: Maybe Expr }
parent expression c
  | token c /= "extends" = done { ty: TInfer, value: Nothing } c
  | A.elem (peek c) ["void", "typeof", "delete"] =
      done { ty: TInfer, value: Nothing } (next (syntaxError 1109 "Expression expected." (next c)))
  | A.elem (peek c) ["class", "function", "new", "(", "[", "{"] ||
    A.elem (kind (next c)) ["number", "string", "template", "templateHead", "regex"] =
      dynamicBase expression (next c)
  | otherwise =
      let id = next c
          qualified = qualifiedName (token id) (Names.reference id)
          args = typeArguments qualified.rest
      -- A following call consumes the type arguments as its own.
      -- Optional and computed access also require a runtime expression.
      in if not (failed args.rest) && A.elem (token args.rest) ["(", "?.", "["] then dynamicBase expression id
         else done { ty: TNamed (index id) qualified.node args.node, value: Nothing } (erase qualified.rest args.rest)

-- Parse only the left-hand side, leaving the class's own type
-- arguments out of the expression and removing them from JavaScript.
dynamicBase :: ExpressionParser -> Cursor -> Parsed { ty :: Type, value :: Maybe Expr }
dynamicBase expression id =
  let parsed = expression id
      args = typeArguments parsed.rest
      at = index id
      ty = TNamed at ("#base" <> show at) args.node
  in done { ty, value: Just parsed.node } (erase parsed.rest args.rest)

type Heritage =
  { ty :: Type, value :: Maybe Expr, derived :: Boolean, contracts :: Array Type }

interfaceBases :: ExpressionParser -> Cursor -> Parsed (Array Type)
interfaceBases expression c =
  let result = clauses true expression c
  in done result.node.contracts result.rest

-- Bind only the first occurrence of each clause. A duplicate clause is
-- consumed for recovery but its names are not part of the declaration.
clauses :: Boolean -> ExpressionParser -> Cursor -> Parsed Heritage
clauses isInterface expression = loop false false { ty: TInfer, value: Nothing, derived: false, contracts: [] }
  where
  end c = A.elem (token c) ["{", "extends", "implements"]
  loop implemented reported acc c
    | failed c || token c /= "extends" && token c /= "implements" = done acc c
    | otherwise =
        let base = token c == "extends"
            duplicate = if base then acc.derived else implemented
            skip = duplicate || isInterface && not base
            single = base && not isInterface
            checked
              | reported = c
              | isInterface && not base = issue 1176 "Interface declaration cannot have 'implements' clause." c
              | base && duplicate = issue 1172 "'extends' clause already seen." c
              | duplicate = issue 1175 "'implements' clause already seen." c
              | base && implemented = issue 1173 "'extends' clause must precede 'implements' clause." c
              | otherwise = c
            first = next checked
            -- A nonempty object literal can itself be the base. For
            -- an empty literal, require another class body or clause.
            objectBase = single && token first == "{" &&
              (peek first /= "}" || end (next (next first)) || peek (next first) == ",")
            empty = end first && not objectBase
            missing = if empty && not skip then issueAfter (index c) 1097
              ("'" <> token c <> "' list cannot be empty.") first else first
            parsed
              | empty = done acc missing
              | single =
                  let result = parent expression checked
                      tail = if token result.rest == "," && not (failed result.rest)
                             then more skip result.rest else result.rest
                  in done (acc { ty = result.node.ty, value = result.node.value }) tail
              | otherwise =
                  let refs = references skip [] first
                  in done (acc { contracts = refs.node }) refs.rest
            rest = if single && not skip then parsed.rest else erase c parsed.rest
            updated = if skip then acc else parsed.node { derived = acc.derived || base }
        in loop (implemented || not base) (reported || skip || base && implemented) updated rest
  -- Keep the first runtime base expression and discard the extra list.
  more skip comma
    | end (next comma) = erase comma (next (if skip then comma else issue 1009 "Trailing comma not allowed." comma))
    | otherwise =
        let start = next comma
            refs = references true [] (if skip then start else issue 1174 "Classes can only extend a single class." start)
        in erase comma refs.rest
  -- Optional access is a runtime expression. Keep resolving its
  -- qualified name after reporting the invalid type-only heritage path.
  optionalPath first ref
    | failed ref.rest || token ref.rest /= "?." = ref
    | TNamed _ root _ <- ref.node =
        let part = next ref.rest
            path = qualifiedName (root <> "." <> token part) (name part)
            args = typeArguments path.rest
        in optionalPath first (done (TNamed first path.node args.node) args.rest)
    | otherwise = ref
  skipCall depth c
    | failed c || eof c = c
    | token c == "(" = skipCall (depth + 1) (next c)
    | token c == ")" = if depth <= 1 then next c else skipCall (depth - 1) (next c)
    | otherwise = skipCall depth (next c)
  references skip acc c =
    let raw = heritage c
        ref = if not (failed raw.rest) && token raw.rest == "?." then
                let code = if isInterface then 2499 else 2500
                    label = if isInterface then "An interface can only extend" else "A class can only implement"
                    after = issueAt (index c) code (label <> " an identifier/qualified-name with optional type arguments.") raw.rest
                in optionalPath (index c) (done raw.node after)
              else if not (failed raw.rest) && token raw.rest == "(" then
                let code = if isInterface then 2499 else 2500
                    label = if isInterface then "An interface can only extend" else "A class can only implement"
                    after = issueAt (index c) code (label <> " an identifier/qualified-name with optional type arguments.") (skipCall 0 raw.rest)
                in done raw.node after
              else raw
        items = A.snoc acc ref.node
        comma = ref.rest
    in if failed comma || token comma /= "," then done items comma
       else if end (next comma) then
         done items (next (if skip then comma else issue 1009 "Trailing comma not allowed." comma))
       else references skip items (next comma)

type ClassBody = { members :: Array ClassMember, blocks :: Array { at :: Int, body :: Array Stmt } }

members :: BodyParser -> ExpressionParser -> DecoratorParser -> Boolean -> Boolean -> Boolean -> Cursor -> Parsed ClassBody
members block expression decoratorList ambient abstractClass derived = loop Nil []
  where
  isClassLeadingKw = case _ of
    "static" -> true
    "private" -> true
    "public" -> true
    "protected" -> true
    "readonly" -> true
    "abstract" -> true
    "declare" -> true
    "override" -> true
    "async" -> true
    "accessor" -> true
    "get" -> true
    "set" -> true
    "const" -> true
    "in" -> true
    "out" -> true
    "export" -> true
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
  staticStart c
    | at "static" c && peekAt "{" c = Just c
    | isIdent c && (case token c of
        "private" -> true
        "public" -> true
        "protected" -> true
        "readonly" -> true
        "abstract" -> true
        "declare" -> true
        "override" -> true
        "async" -> true
        _ -> false) =
        staticStart (next c)
    | otherwise = Nothing
  -- Constructors, static blocks and index signatures have no decorator
  -- target. Remove the prefix even under --noCheck and parse the member.
  invalidTarget c
    | Just _ <- staticStart c = true
    | Just _ <- indexSignature true c = true
    | otherwise =
        let key = if accessibility c then next c else c
        in propertyName key == "constructor"
  plainMember acc c tok =
    let privateId = S.unitAt (stream c) (S.start (stream c) (index c)) == '#'
        access = if privateId then "private-id" else "public"
        constructor = tok == "constructor"
        after = if constructor then nextKeyword c else name c
        optional = at "?" after
        definite = at "!" after
        a = if optional || definite then erase after (next after) else after
        method = at "(" a || at "<" a
        result = if method then methodBody block expression decoratorList
                   { ambient, declared: false, abstract: false, async: false, generator: false, constructor, derived, accessor: false } c a
                 else field expression ambient false a
        implemented = case result.node.value of
          Missing _ -> false
          _ -> true
        erased = method && not implemented
        item =
          { decorators: [], paramDecorators: if erased then [] else result.node.paramDecorators, start: index c, at: index c, name: tok, numeric: false, isStatic: false
          , literalName: false, optional, definite, declared: false, method, bivariant: false
          , abstract: false, override: false, indexKey: TInfer, computed: TInfer, keyExpr: Nothing
          , parameter: -1, access, readonly: false, accessor: "", constructor: method && constructor, ty: result.node.ty, value: result.node.value
          }
        checked
          | definite && ambient = issueAt (index after) 1255 "A definite assignment assertion '!' is not permitted in this context." result.rest
          | definite && implemented = issueAt (index after) 1263 "Declarations with initializers cannot also have definite assignment assertions." result.rest
          | definite && not (at ":" a) = issueAt (index after) 1264 "Declarations with definite assignment assertions must also have type annotations." result.rest
          | constructor && not method = problem 1005 "'(' expected." after
          | constructor && at "<" a = issueAfter (index a) 1092 "Type parameters cannot appear on a constructor declaration." result.rest
          | constructor && peekAt "this" a = issueAt (index a + 1) 2681 "A constructor cannot have a 'this' parameter." result.rest
          | tok == "#constructor" = issueAt (index c) 18012 "'#constructor' is a reserved word." result.rest
          | otherwise = result.rest
        output = if erased then erase c checked else checked
    in done (foldl (flip Cons) (Cons item acc) result.node.properties) output
  loop acc blocks c
    | failed c || eof c =
        done { members: A.fromFoldable (List.reverse acc), blocks } (expect "}" c)
    | otherwise =
        let tTag = tag c
        in if tTag == 1 || tTag == 10 then
             let tok = token c
             in if not (isClassLeadingKw tok) then
                  let parsed = plainMember acc c tok
                  in loop parsed.node blocks parsed.rest
                else case staticStart c of
                  Just word ->
                    let start = if index word == index c then word else issueAt (index c) 1184 "Modifiers cannot appear here." word
                        body = functionBody true false (block []) (next (next start))
                        item = { at: index word, body: body.node }
                    in loop acc (A.snoc blocks item) body.rest
                  Nothing -> case indexSignature true c of
                    Just sig ->
                      let f = sig.node
                          item =
                            { decorators: [], paramDecorators: [], start: index c, at: if f.override then index c else f.at, name: f.name, numeric: false
                            , isStatic: f.isStatic, optional: false, literalName: false, definite: false, declared: false, method: false, bivariant: false, constructor: false
                            , abstract: false, override: f.override, indexKey: f.key, computed: TInfer, keyExpr: Nothing
                            , parameter: -1, access: "public", readonly: f.readonly, accessor: "", ty: f.ty, value: Missing f.at
                            }
                      in loop (if f.name == "" then acc else Cons item acc) blocks (erase c (semi sig.rest))
                    Nothing ->
                      if (case tok of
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
                        _ -> false) && isIdent (next c) && not (lineBreak (next c)) then
                        -- The declaration starts a statement outside the class. Leave its
                        -- first token for the enclosing list, which can recover the extra brace.
                        done { members: A.fromFoldable (List.reverse acc), blocks }
                          (syntaxError 1068 "Unexpected token. A constructor, method, accessor, or property was expected." c)
                      else if modifier c "const" || modifier c "in" || modifier c "out" then
                        loop acc blocks (invalidModifiers c)
                      else if modifier c "export" then
                        loop acc blocks (erase c (next (issue 1031 "'export' modifier cannot appear on class elements of this kind." c)))
                      else
                        let parsed = member acc c [] c
                        in loop parsed.node blocks parsed.rest
           else if tTag == 6 then
             if at "}" c then
               done { members: A.fromFoldable (List.reverse acc), blocks } (expect "}" c)
             else if at ";" c then loop acc blocks (next c)
             else if at "@" c then
               let list = decoratorList c
                   word = list.rest
               in case unit of
                 _ | failed word -> loop acc blocks word
                   | at "}" word || at ";" word || eof word ->
                       loop acc blocks (afterDecorator 1146 "Declaration expected." word)
                   | invalidTarget word ->
                       let invalid = issueAt (index c) 1206 "Decorators are not valid here." (erase c word)
                       in loop acc blocks (rememberDecorator (index c) true invalid)
                   | otherwise ->
                       let parsed = member acc c list.node word
                       in loop parsed.node blocks parsed.rest
             else if at "[" c then
               case indexSignature true c of
                 Just sig ->
                   let f = sig.node
                       item =
                         { decorators: [], paramDecorators: [], start: index c, at: if f.override then index c else f.at, name: f.name, numeric: false
                         , isStatic: f.isStatic, optional: false, literalName: false, definite: false, declared: false, method: false, bivariant: false, constructor: false
                         , abstract: false, override: f.override, indexKey: f.key, computed: TInfer, keyExpr: Nothing
                         , parameter: -1, access: "public", readonly: f.readonly, accessor: "", ty: f.ty, value: Missing f.at
                         }
                   in loop (if f.name == "" then acc else Cons item acc) blocks (erase c (semi sig.rest))
                 Nothing ->
                   let parsed = member acc c [] c
                   in loop parsed.node blocks parsed.rest
             else
               let parsed = member acc c [] c
               in loop parsed.node blocks parsed.rest
           else
             let parsed = member acc c [] c
             in loop parsed.node blocks parsed.rest
  member acc first decorators c =
        let skipDeclare p = if modifier p "declare" then next p else p
            start = skipDeclare c
            visibility = accessibility start
            afterVisibility = if visibility then erase start (recoverAccess true "" (invalidModifiers (next start))) else start
            place = skipDeclare afterVisibility
            isStatic = modifier place "static"
            beforeReadonly = if isStatic then recoverAccess visibility "static" (invalidModifiers (next place)) else place
            afterStatic = skipDeclare beforeReadonly
            afterReadonly = if modifier afterStatic "readonly" then
                erase afterStatic (recoverAccess visibility (if isStatic then "static" else "readonly") (next afterStatic))
              else afterStatic
            beforeAbstract = skipDeclare afterReadonly
            declareAt
              | index start /= index c = index c
              | index place /= index afterVisibility = index afterVisibility
              | index afterStatic /= index beforeReadonly = index beforeReadonly
              | index beforeAbstract /= index afterReadonly = index afterReadonly
              | otherwise = -1
            abstract = modifier beforeAbstract "abstract"
            afterAbstract = if abstract then erase beforeAbstract (next beforeAbstract) else beforeAbstract
            incompatible = abstract && (modifier afterAbstract "private" || modifier afterAbstract "static")
            beforeOverride = if incompatible then next afterAbstract else afterAbstract
            override = modifier beforeOverride "override"
            afterOverride = if override then erase beforeOverride (next beforeOverride) else beforeOverride
            readonly = modifier afterStatic "readonly" || modifier afterOverride "readonly"
            beforeAccessor = if modifier afterOverride "readonly" then
                let checked = if modifier afterStatic "readonly" then issue 1030 "'readonly' modifier already seen." afterOverride else afterOverride
                in erase afterOverride (next checked)
              else afterOverride
            -- An auto-accessor has a field initializer and a prototype
            -- accessor. ESNext preserves the modifier in JavaScript.
            auto = modifier beforeAccessor "accessor"
            afterAuto = if auto then recoverAuto (next beforeAccessor) else beforeAccessor
            -- An async modifier before a getter or setter is invalid.
            -- Consume it so that the actual property name is preserved.
            beforePair = if modifier afterAuto "async" && (modifier (next afterAuto) "get" || modifier (next afterAuto) "set")
                         then next (issue 1042 "'async' modifier cannot be used here." afterAuto) else afterAuto
            pair = modifier beforePair "get" || modifier beforePair "set"
            accessor
              | pair = token beforePair
              | auto = "accessor"
              | otherwise = ""
            modifierAt = if pair then next beforePair else beforePair
            async = modifier modifierAt "async" && not (lineBreak (next modifierAt))
            beforeStar = if async then next (if propertyName (next modifierAt) == "constructor" && not isStatic
                     then issue 1089 "'async' modifier cannot appear on a constructor declaration." modifierAt else modifierAt)
                  else modifierAt
            generator = token beforeStar == "*"
            key = eat "*" beforeStar
            privateId = CU.take 1 (token key) == "#"
            access
              | privateId = "private-id"
              | visibility = token start
              | isStatic && accessibility (next place) = peek place
              | readonly && accessibility (next afterStatic) = peek afterStatic
              | otherwise = "public"
            computed = expressionKey expression key
            keyName = case computed.computed of
              TQuery _ root parts -> "[" <> joinWith "." (A.cons root parts) <> "]"
              TLiteral _ _ -> propertyName (next key)
              _ | Just _ <- computed.keyExpr ->
                S.slice (stream key) (S.start (stream key) (index key)) (S.end (stream key) (index computed.rest - 1))
              _ -> propertyName key
            numberKey = case computed.computed of
              TLiteral _ TNumber -> true
              _ -> kind key == "number"
            -- A leading star selects a method, even when its key spells
            -- "constructor". Computed keys never declare constructors.
            constructor = not (generator || pair) && keyName == "constructor" && token key /= "["
            after = if token key == "[" then computed.rest
                    else if kind key == "string" || kind key == "number" then next (publicKey key)
                    else if constructor then nextKeyword key else name key
            optional = token after == "?"
            definite = token after == "!"
            a = if optional || definite then erase after (next after) else after
            method = generator || token a == "(" || token a == "<"
            declared = declareAt >= 0
            result = if method then methodBody block expression decoratorList
                       { ambient, declared, abstract, async, generator, constructor, derived, accessor: pair } key a
                     else field expression (ambient || declared) readonly a
            erased = abstract || declared || method && not implemented
            item =
              { decorators: if erased then [] else decorators, paramDecorators: if erased then [] else result.node.paramDecorators, start: index c, at: index key, name: keyName, numeric: numberKey, isStatic
              , literalName: kind key == "string" || kind key == "number"
              , optional: optional && not auto, definite, declared, method, bivariant: false
              , abstract, override: override && declareAt < 0, indexKey: TInfer, computed: computed.computed, keyExpr: computed.keyExpr
              , parameter: -1, access, readonly, accessor, constructor: method && constructor, ty: result.node.ty, value: result.node.value
              }
            implemented = case result.node.value of
              Missing _ -> false
              _ -> true
            forbidden word at = issueAt at 1243 ("'" <> word <> "' modifier cannot be used with 'abstract' modifier.") result.rest
            -- An illegal decorator on an overload takes precedence over
            -- generator grammar errors. The signature still participates in
            -- overload matching, including a possible missing implementation.
            decoratedSignature = not (A.null decorators) && method && not pair && not implemented
            checked
              | generator && decoratedSignature = result.rest
              | generator && ambient = issueAt (index beforeStar) 1221 "Generators are not allowed in an ambient context." result.rest
              | generator && not implemented = issueAt (index beforeStar) 1222 "An overload signature cannot be declared as a generator." result.rest
              | generator && token key == "constructor" = issueAt (index key) 1368 "Class constructor may not be a generator." result.rest
              | definite && (declared || ambient || abstract) = issueAt (index after) 1255 "A definite assignment assertion '!' is not permitted in this context." result.rest
              | definite && implemented = issueAt (index after) 1263 "Declarations with initializers cannot also have definite assignment assertions." result.rest
              | definite && token a /= ":" = issueAt (index after) 1264 "Declarations with definite assignment assertions must also have type annotations." result.rest
              | constructor && not method && kind key /= "string" = problem 1005 "'(' expected." after
              | constructor && not method = issueAt (index key) 18006 "Classes may not have a field named 'constructor'." result.rest
              | constructor && isStatic = issueAt (index place) 1089 "'static' modifier cannot appear on a constructor declaration." result.rest
              | constructor && token a == "<" = issueAfter (index a) 1092 "Type parameters cannot appear on a constructor declaration." result.rest
              | constructor && peek a == "this" = issueAt (index a + 1) 2681 "A constructor cannot have a 'this' parameter." result.rest
              | auto && (method || pair) = issueAt (index beforeAccessor) 1275 "'accessor' modifier can only appear on a property declaration." result.rest
              | auto && (readonly || declared) = issueAt (index beforeAccessor) 1243
                  ("'accessor' modifier cannot be used with '" <> (if readonly then "readonly" else "declare") <> "' modifier.") result.rest
              | auto && optional = issueAt (index after) 1276 "An 'accessor' property cannot be declared optional." result.rest
              | declareAt >= 0 && method = issueAt declareAt 1031 "'declare' modifier cannot appear on class elements of this kind." result.rest
              | declareAt >= 0 && override = issueAt (index beforeOverride) 1243 "'override' modifier cannot be used with 'declare' modifier." result.rest
              | incompatible = forbidden (token afterAbstract) (index afterAbstract)
              | abstract && isStatic = forbidden "static" (index beforeAbstract)
              | abstract && access == "private" = forbidden access (index beforeAbstract)
              | abstract && async = forbidden "async" (index modifierAt)
              | abstract && token key == "constructor" = issueAt (index beforeAbstract) 1242 "'abstract' modifier can only appear on a class, method, or property declaration." result.rest
              | abstract && not abstractClass && method = issueAt (index beforeAbstract) 1244 "Abstract methods can only appear within an abstract class." result.rest
              | abstract && not abstractClass = issueAt (index beforeAbstract) 1253 "Abstract properties can only appear within an abstract class." result.rest
              | abstract && implemented && method = issueAt (index key) 1245 ("Method '" <> item.name <> "' cannot have an implementation because it is marked abstract.") result.rest
              | abstract && implemented = issueAt (index key) 1267 ("Property '" <> item.name <> "' cannot have an initializer because it is marked abstract.") result.rest
              | privateId && visibility = issueAt (index c) 18010 "An accessibility modifier cannot be used with a private identifier." result.rest
              | token key == "constructor" && accessor /= "" = issueAt (index key) 1341 "Class constructor may not be an accessor." result.rest
              | token key == "#constructor" = issueAt (index key) 18012 "'#constructor' is a reserved word." result.rest
              | method && readonly = issueAt (index afterStatic) 1024 "'readonly' modifier can only appear on a property declaration or index signature." result.rest
              | otherwise = result.rest
            privateCheck
              | privateId && abstract = issueAt (index beforeAbstract) 18019 "'abstract' modifier cannot be used with a private identifier." checked
              | privateId && declared && not method = issueAt declareAt 18019 "'declare' modifier cannot be used with a private identifier." checked
              | otherwise = checked
            decorated
              | A.null decorators = privateCheck
              | decoratedSignature = issueAt (index first) 1249
                  "A decorator can only decorate a method implementation, not an overload." privateCheck
              | erased = issueAt (index first) 1206 "Decorators are not valid here." privateCheck
              | otherwise = privateCheck
            output = if erased then erase first decorated else decorated
            rest = if A.null decorators then output else rememberDecorator (index first) (ambient || erased) output
        in done (foldl (flip Cons) (Cons item acc) result.node.properties) rest

  -- A contextual word followed by a delimiter is the member name.
  -- Diagnose a run of out-of-order modifiers once, then parse the member.
  invalidModifiers c
    | modifier c "const" = invalidModifiers (erase c (issue 1248 "A class member cannot have the 'const' keyword." (next c)))
    | modifier c "in" || modifier c "out" =
        let after = if token c == "in" && modifier (next c) "out" then next (next c) else next c
            message = "'" <> token c <> "' modifier can only appear on a type parameter of a class, interface or type alias"
        in invalidModifiers (erase c (issueAt (index c) 1274 message after))
    | otherwise = c
  recoverAuto p
    | modifier p "accessor" = recoverAuto (next (issue 1030 "'accessor' modifier already seen." p))
    | modifier p "readonly" || modifier p "declare" = recoverAuto (next (issue 1243
        ("'" <> token p <> "' modifier cannot be used with 'accessor' modifier.") p))
    | accessibility p || modifier p "static" || modifier p "override" || modifier p "abstract" =
        recoverAuto (next (issue 1029 ("'" <> token p <> "' modifier must precede 'accessor' modifier.") p))
    | otherwise = p
  accessibility c = modifier c "public" || modifier c "private" || modifier c "protected"
  recoverAccess seen earlier c
    | not (accessibility c) = c
    | otherwise =
        let checked = if seen then issue 1028 "Accessibility modifier already seen." c
                      else issue 1029 ("'" <> token c <> "' modifier must precede '" <> earlier <> "' modifier.") c
            skip p = if accessibility p then skip (next p) else p
        in erase c (skip (next checked))
  modifier c word =
    at word c &&
      (let s = stream c
           nIdx = index c + 1
           nt = S.tokenTag s nIdx
       in (word == "static" || not (S.hasLineBreak s nIdx))
            && (nt == 1 || nt == 10 || nt == 3 || nt == 2 || (nt == 6 && (S.isToken s nIdx "[" || S.isToken s nIdx "*"))))

type Content = { ty :: Type, value :: Expr, properties :: Array ClassMember, paramDecorators :: Array ParamDecorator }

type MethodContext =
  { ambient :: Boolean, declared :: Boolean, abstract :: Boolean, async :: Boolean
  , generator :: Boolean, constructor :: Boolean, derived :: Boolean, accessor :: Boolean }

methodBody :: BodyParser -> ExpressionParser -> DecoratorParser -> MethodContext -> Cursor -> Cursor -> Parsed Content
methodBody block expression decoratorList { ambient, declared, abstract, async, generator, constructor, derived, accessor } key c =
  let generics = typeParameters c
      parsed = functionBody async generator (classParameters decoratorList expression) (erase c generics.rest)
      ps = map _.param parsed.node
      hasThis = case A.head parsed.node of
        Just p -> p.param.name == "this"
        Nothing -> false
      paramDecorators = A.mapMaybe identity (A.mapWithIndex (\idx cp ->
        if A.null cp.decorators then Nothing
        else Just { index: if hasThis then idx - 1 else idx, decorators: cp.decorators }) parsed.node)
      firstParamDec = case A.head paramDecorators >>= (A.head <<< _.decorators) of
        Just d -> d.at
        Nothing -> -1
      annotationType = returnAnnotation ps parsed.rest
      invalid = constructor && at ":" parsed.rest
      ret = if invalid then done TInfer (issueAt (index parsed.rest + 1) 1093 "Type annotation cannot appear on a constructor declaration." annotationType.rest)
            else annotationType
      returnAt = if at ":" parsed.rest && not invalid then index parsed.rest + 1 else 0
      -- A recovered signature may contain an illegal initializer.
      -- Use its literal type for overload comparison and avoid reporting
      -- a second implicit-any error for the same invalid parameter.
      recover p = case p.pattern, p.ty of
        Just (Binary _ _ "=" _ value), TInfer -> p { ty = case value of
          Literal _ _ base -> base
          _ -> TAny }
        _, _ -> p
      -- Private names in ambient declarations have no public
      -- signature. Omitted annotations there do not imply a diagnostic.
      privateSignature = signature && not accessor && (ambient || declared) && CU.take 1 (token key) == "#"
      annotated TInfer | privateSignature = TAny
      annotated other = other
      recovered = if signature then map recover ps else ps
      args = if privateSignature then map (\p -> p { ty = annotated p.ty }) recovered else recovered
      ty = TFunction generics.node args (annotated ret.node)
      signature = not (at "{" ret.rest) && (not accessor || ambient || declared || abstract)
      allowed = constructor && not (signature || ambient || declared || abstract)
      validate cursor p =
        let noProperty = if not allowed && p.start >= 0 then issueAt p.start 2369
                "A parameter property is only allowed in a constructor implementation." cursor else cursor
            noParamDec = case A.head p.decorators of
              Just d | signature || ambient || declared || abstract ->
                issueAt d.at 1206 "Decorators are not valid here." noProperty
              _ -> noProperty
        in case p.param.pattern of
          Just (Binary _ _ "=" _ _) | signature -> issueAt p.param.at 2371
            "A parameter initializer is only allowed in a function or constructor implementation." noParamDec
          _ -> noParamDec
      valid0 = foldl validate ret.rest parsed.node
      valid = if firstParamDec < 0 then valid0
              else rememberDecorator firstParamDec (signature || ambient || declared || abstract) valid0
  in if signature then done { ty, value: Missing (index key)
                            , properties: if constructor then A.mapMaybe Properties.property parsed.node else []
                            , paramDecorators: [] } (semi valid)
     else
       let start = if ambient || declared && not constructor then issue 1183 "An implementation cannot be declared in ambient contexts." valid else valid
           body = functionBody async generator (block ps) (expect "{" start)
           value = Arrow (index key) generics.node ps ret.node { at: returnAt, async, generator, declaration: true, dynamicThis: false, ownsNewTarget: constructor && (history body.rest).cold.lastNewTarget >= index key, concise: false, self: Nothing } body.node
           properties = if allowed then A.mapMaybe Properties.property parsed.node else []
           rest = Properties.initialize derived (index start) properties body.node body.rest
       in done { ty, value, properties, paramDecorators } rest

field :: ExpressionParser -> Boolean -> Boolean -> Cursor -> Parsed Content
field expression ambient readonly c =
  let t = annotation c
      present = token t.rest == "="
      init = if present then expression (next t.rest) else done (Missing (index t.rest)) t.rest
      checked = if ambient && present then ambientInitializer (readonly && index c == index t.rest) t.rest init else init.rest
      -- With no line break a misplaced decorator follows an incomplete
      -- field. Recover at the decorator so the next member stays intact.
      rest = if token checked == "@" && not (lineBreak checked)
             then syntaxError 1436 "Decorators must precede the name and all keywords of property declarations." checked
             else semi checked
  in done { ty: t.node, value: init.node, properties: [], paramDecorators: [] } rest

-- Ambient constants and readonly fields may supply a literal in place of
-- a type annotation. Keep the initializer available for type inference.
ambientInitializer :: Boolean -> Cursor -> Parsed Expr -> Cursor
ambientInitializer literalOnly eq init =
  let entity (Identifier _ name) = name /= "this" && name /= "super"
      entity (Member _ parent _) = entity parent
      entity _ = false
      literal = case _ of
        Literal _ _ TString -> true
        Literal _ _ TNumber -> true
        Unary _ "-" (Literal _ _ TNumber) -> true
        _ -> false
      -- Parentheses are erased in the expression tree, but disqualify an
      -- ambient literal. A member must still resolve to an enum in the checker.
      ends = S.lexeme (stream eq) (index init.rest - 1)
      allowed = case init.node of
        Literal _ _ TBigInt -> true
        Unary _ "-" (Literal _ _ TBigInt) -> true
        Literal _ _ TBoolean -> true
        Member _ _ _ -> true
        Index _ owner key -> entity owner && literal key && peek eq /= "(" &&
          S.lexeme (stream eq) (index init.rest - 2) /= ")"
        other -> literal other
  in if not literalOnly then issueAt (index eq + 1) 1039 "Initializers are not allowed in ambient contexts." init.rest
     else if not allowed || ends == ")" then issueAt (index eq + 1) 1254
       "A 'const' initializer in an ambient context must be a string or numeric literal or literal enum reference." init.rest
     else init.rest

-- A missing key is diagnosed at the end of the opening bracket, even
-- when comments separate the brackets.
elementKey :: ExpressionParser -> Cursor -> Parsed Expr
elementKey expression c
  | peek c == "]" =
      done (Missing (index c)) (syntaxErrorAfter (index c) 1011 "An element access expression should take an argument." (next c))
  | otherwise = expression (next c)

construct :: ExpressionParser -> ExpressionParser -> (Int -> Expr -> Array TypeArg -> ExpressionParser) -> ExpressionParser
construct _ _ _ c | failed c = done (Missing (index c)) c
-- A meta-property is an expression in its own right, including as
-- the operand of another new expression. Its name cannot be shadowed.
construct _ _ _ c | peek c == "." =
  let key = next (next c)
      after = name key
      checked = if token key == "target" then after else issueAt (index key) 17012
        ("'" <> token key <> "' is not a valid meta-property for keyword 'new'. Did you mean 'target'?") after
      marked (Cursor s i d keep f h) = Cursor s i d keep f (h { cold = h.cold { lastNewTarget = index c } })
  in done (Identifier (index c) "new.target") (marked checked)
construct expression atom tagged c =
  let initial
        | token id == "new" = leave (construct expression atom tagged (enter id))
        | token id == "(" =
            let inside = expression (next id)
            in done inside.node (expect ")" inside.rest)
        | otherwise = atom id
  in go initial.node initial.rest
  where
  id = next c
  go value cursor
    | failed cursor = done value cursor
    | token cursor == "[" =
        let key = elementKey expression cursor
        in go (Index (index id) value key.node) (expect "]" key.rest)
    | token cursor == "." =
        let member = next cursor
        in go (Member (index member) value (token member)) (name member)
    | otherwise =
        let -- A less-than operator can immediately follow a constructor
            -- without an argument list. Commit only to closed type arguments.
            trial = typeArguments cursor
            ts = if failed trial.rest && (history trial.rest).problem.code == 1005 then done [] cursor else trial
            a = erase cursor ts.rest
            args = case token a of
              "(" -> separated ")" expression (next a)
              "?." ->
                let tokens = stream id
                    callee = S.slice tokens (S.start tokens (index id)) (S.end tokens (index cursor - 1))
                in done [] (problem 1209 ("Invalid optional chain from new expression. Did you mean to call '" <> callee <> "()'?") a)
              _ -> done [] a
        in if not (failed a) && (kind a == "template" || kind a == "templateHead") then
             let tag = tagged (index id) value ts.node a
             in go tag.node tag.rest
           else done (New (index c) value ts.node args.node) args.rest
