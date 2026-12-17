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
import Typurs.Parser.Types (annotation, returnAnnotation, classParameters, qualifiedName, heritage, computedKey, indexSignature, propertyName, typeArguments, typeParameters, declarationParameters)
import Typurs.Scanner as S
import Typurs.Syntax (TypeArg, ClassDecl, ClassMember, Expr(..), Stmt(..), Type(..))

type ExpressionParser = Cursor -> Parsed Expr
type BodyParser = Cursor -> Parsed (Array Stmt)

-- A class contributes both an instance type and a constructor value. Preserve
-- the JavaScript extends expression but discard its type arguments.
classDecl :: BodyParser -> ExpressionParser -> ExpressionParser -> Boolean -> Cursor -> Cursor -> Parsed Stmt
classDecl block expression base ambient start head =
  let result = parseClass block expression base false ambient start head
  in done (Class result.node) result.rest

classExpression :: BodyParser -> ExpressionParser -> ExpressionParser -> Cursor -> Parsed Expr
classExpression block expression base head =
  let result = parseClass block expression base true false head head
  in done (ClassExpr (index head) result.node) result.rest

parseClass :: BodyParser -> ExpressionParser -> ExpressionParser -> Boolean -> Boolean -> Cursor -> Cursor -> Parsed ClassDecl
parseClass block expression base asValue ambient start head =
  let -- Class strict mode includes annotations and nested functions.
      inClass = (history head).inClass
      mark flag c@(Cursor s i d keep h) = if inClass then c else Cursor s i d keep (h { inClass = flag })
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
      body = members block expression ambient abstract bases.node.derived (expect "{" bases.rest)
      decl =
        { at: if anonymous then index head else index id
        , name: if not anonymous then token id else if defaulted then "default" else "#class" <> show (index head)
        , params: generics.node
        , parent: bases.node.ty, baseExpression: bases.node.value, implements: bases.node.contracts
        , members: body.node.members, staticBlocks: body.node.blocks, ambient, abstract
        }
      after = if ambient then eraseDeclaration start body.rest else Properties.declareFields (index bases.rest) body.node.members body.rest
  in done decl (mark false after)

parent :: ExpressionParser -> Cursor -> Parsed { ty :: Type, value :: Maybe Expr }
parent expression c
  | token c /= "extends" = done { ty: TInfer, value: Nothing } c
  | peek c == "class" || peek c == "(" || peek (next c) == "(" =
      let at = index c + 1
          -- The heritage expression stops before the class's type
          -- arguments. An unrestricted binary expression would parse
          -- the angle brackets as relational operators.
          parsed = expression (next c)
          args = typeArguments parsed.rest
          ty = TNamed at ("#base" <> show at) args.node
      in done { ty, value: Just parsed.node } (erase parsed.rest args.rest)
  | otherwise =
      let id = next c
          qualified = qualifiedName (token id) (Names.reference id)
          args = typeArguments qualified.rest
      in done { ty: TNamed (index id) qualified.node args.node, value: Nothing } (erase qualified.rest args.rest)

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
            empty = end first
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
  references skip acc c =
    let ref = heritage c
        items = A.snoc acc ref.node
        comma = ref.rest
    in if failed comma || token comma /= "," then done items comma
       else if end (next comma) then
         done items (next (if skip then comma else issue 1009 "Trailing comma not allowed." comma))
       else references skip items (next comma)

type ClassBody = { members :: Array ClassMember, blocks :: Array { at :: Int, body :: Array Stmt } }

members :: BodyParser -> ExpressionParser -> Boolean -> Boolean -> Boolean -> Cursor -> Parsed ClassBody
members block expression ambient abstractClass derived = loop Nil []
  where
  staticStart c
    | token c == "static" && peek c == "{" = Just c
    | A.elem (token c) ["private", "public", "protected", "readonly", "abstract", "declare", "override", "async"] =
        staticStart (next c)
    | otherwise = Nothing
  loop acc blocks c
    | failed c || eof c || token c == "}" =
        done { members: A.fromFoldable (List.reverse acc), blocks } (expect "}" c)
    | token c == ";" = loop acc blocks (next c)
    | Just word <- staticStart c =
        let start = if index word == index c then word else issueAt (index c) 1184 "Modifiers cannot appear here." word
            body = functionBody true false block (next (next start))
            item = { at: index word, body: body.node }
        in loop acc (A.snoc blocks item) body.rest
    | Just sig <- indexSignature true c =
        let f = sig.node
            item =
              { start: index c, at: if f.override then index c else f.at, name: f.name, numeric: false
              , isStatic: f.isStatic, optional: false, definite: false, declared: false, method: false
              , abstract: false, override: f.override, indexKey: f.key, computed: TInfer
              , parameter: -1, access: "public", readonly: f.readonly, accessor: "", ty: f.ty, value: Missing f.at
              }
        in loop (if f.name == "" then acc else Cons item acc) blocks (erase c (semi sig.rest))
    | A.elem (token c) ["class", "interface", "enum", "function", "var", "let"] &&
      kind (next c) == "identifier" && not (lineBreak (next c)) =
        done { members: A.fromFoldable (List.reverse acc), blocks }
          (problem 1068 "Unexpected token. A constructor, method, accessor, or property was expected." c)
    | modifier c "const" =
        loop acc blocks (erase c (issue 1248 "A class member cannot have the 'const' keyword." (next c)))
    | modifier c "export" =
        loop acc blocks (erase c (next (issue 1031 "'export' modifier cannot appear on class elements of this kind." c)))
    | otherwise =
        let skipDeclare p = if modifier p "declare" then next p else p
            start = skipDeclare c
            visibility = accessibility start
            afterVisibility = if visibility then erase start (recoverAccess true "" (next start)) else start
            place = skipDeclare afterVisibility
            isStatic = modifier place "static"
            beforeReadonly = if isStatic then recoverAccess visibility "static" (next place) else place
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
            beforeAccessor = if modifier afterOverride "readonly" then erase afterOverride (next afterOverride) else afterOverride
            accessor = if modifier beforeAccessor "get" || modifier beforeAccessor "set" then token beforeAccessor else ""
            modifierAt = if accessor == "" then beforeAccessor else next beforeAccessor
            async = modifier modifierAt "async" && not (lineBreak (next modifierAt))
            beforeStar = if async then next (if token (next modifierAt) == "constructor" && not isStatic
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
            computed = if token key == "[" then computedKey (next key) else done TInfer key
            keyName = case computed.node of
              TQuery _ root parts -> "[" <> joinWith "." (A.cons root parts) <> "]"
              TLiteral _ _ -> propertyName (next key)
              _ -> propertyName key
            numberKey = case computed.node of
              TLiteral _ TNumber -> true
              _ -> kind key == "number"
            after = if token key == "[" then computed.rest
                    else if kind key == "string" || kind key == "number" then next key else name key
            optional = token after == "?"
            definite = token after == "!"
            a = if optional || definite then erase after (next after) else after
            method = token a == "(" || token a == "<"
            declared = declareAt >= 0
            constructor = accessor == "" && keyName == "constructor" && token key /= "["
            result = if method then methodBody block expression
                       { ambient, declared, abstract, async, generator, constructor, derived, accessor: accessor /= "" } key a
                     else field expression (ambient || declared) readonly a
            item =
              { start: index c, at: index key, name: keyName, numeric: numberKey, isStatic, optional, definite, declared, method
              , abstract, override: override && declareAt < 0, indexKey: TInfer, computed: computed.node
              , parameter: -1, access, readonly, accessor, ty: result.node.ty, value: result.node.value
              }
            implemented = case result.node.value of
              Missing _ -> false
              _ -> true
            forbidden word at = issueAt at 1243 ("'" <> word <> "' modifier cannot be used with 'abstract' modifier.") result.rest
            checked
              | generator && ambient = issueAt (index beforeStar) 1221 "Generators are not allowed in an ambient context." result.rest
              | generator && constructor = issueAt (index key) 1368 "Class constructor may not be a generator." result.rest
              | generator && not implemented = issueAt (index beforeStar) 1222 "An overload signature cannot be declared as a generator." result.rest
              | definite && (declared || ambient || abstract) = issueAt (index after) 1255 "A definite assignment assertion '!' is not permitted in this context." result.rest
              | definite && implemented = issueAt (index after) 1263 "Declarations with initializers cannot also have definite assignment assertions." result.rest
              | definite && token a /= ":" = issueAt (index after) 1264 "Declarations with definite assignment assertions must also have type annotations." result.rest
              | constructor && not method && kind key /= "string" = problem 1005 "'(' expected." after
              | constructor && not method = issueAt (index key) 18006 "Classes may not have a field named 'constructor'." result.rest
              | constructor && isStatic = issueAt (index place) 1089 "'static' modifier cannot appear on a constructor declaration." result.rest
              | constructor && token a == "<" = issueAfter (index a) 1092 "Type parameters cannot appear on a constructor declaration." result.rest
              | constructor && peek a == "this" = issueAt (index a + 1) 2681 "A constructor cannot have a 'this' parameter." result.rest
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
            rest = if abstract || declared || method && not implemented then erase c checked else checked
        in if generator && not implemented && not (ambient || abstract)
           then loop acc blocks (erase c rest)
           else loop (foldl (flip Cons) (Cons item acc) result.node.properties) blocks rest

  -- A contextual word followed by a delimiter is the member name.
  -- Diagnose a run of out-of-order modifiers once, then parse the member.
  accessibility c = modifier c "public" || modifier c "private" || modifier c "protected"
  recoverAccess seen earlier c
    | not (accessibility c) = c
    | otherwise =
        let checked = if seen then issue 1028 "Accessibility modifier already seen." c
                      else issue 1029 ("'" <> token c <> "' modifier must precede '" <> earlier <> "' modifier.") c
            skip p = if accessibility p then skip (next p) else p
        in erase c (skip (next checked))
  modifier c word = token c == word && (word == "static" || not (lineBreak (next c))) && (kind (next c) == "identifier" || kind (next c) == "string" || kind (next c) == "number" || peek c == "[" || peek c == "*")

type Content = { ty :: Type, value :: Expr, properties :: Array ClassMember }

type MethodContext =
  { ambient :: Boolean, declared :: Boolean, abstract :: Boolean, async :: Boolean
  , generator :: Boolean, constructor :: Boolean, derived :: Boolean, accessor :: Boolean }

methodBody :: BodyParser -> ExpressionParser -> MethodContext -> Cursor -> Cursor -> Parsed Content
methodBody block expression { ambient, declared, abstract, async, generator, constructor, derived, accessor } key c =
  let generics = typeParameters c
      parsed = functionBody async generator (classParameters expression) (erase c generics.rest)
      ps = map _.param parsed.node
      annotationType = returnAnnotation ps parsed.rest
      invalid = constructor && token parsed.rest == ":"
      ret = if invalid then done TInfer (issueAt (index parsed.rest + 1) 1093 "Type annotation cannot appear on a constructor declaration." annotationType.rest)
            else annotationType
      returnAt = if token parsed.rest == ":" && not invalid then index parsed.rest + 1 else 0
      -- A recovered signature may contain an illegal initializer.
      -- Use its literal type for overload comparison and avoid reporting
      -- a second implicit-any error for the same invalid parameter.
      recover p = case p.pattern, p.ty of
        Just (Binary _ _ "=" _ value), TInfer -> p { ty = case value of
          Literal _ _ base -> base
          _ -> TAny }
        _, _ -> p
      ty = TFunction generics.node (if signature then map recover ps else ps) ret.node
      signature = token ret.rest /= "{" && (not accessor || ambient || declared || abstract)
      allowed = constructor && not (signature || ambient || declared || abstract)
      validate cursor p =
        let noProperty = if not allowed && p.start >= 0 then issueAt p.start 2369
                "A parameter property is only allowed in a constructor implementation." cursor else cursor
        in case p.param.pattern of
          Just (Binary _ _ "=" _ _) | signature -> issueAt p.param.at 2371
            "A parameter initializer is only allowed in a function or constructor implementation." noProperty
          _ -> noProperty
      valid = foldl validate ret.rest parsed.node
  in if signature then done { ty, value: Missing (index key)
                            , properties: if constructor then A.mapMaybe Properties.property parsed.node else [] } (semi valid)
     else
       let start = if ambient || declared && not constructor then issue 1183 "An implementation cannot be declared in ambient contexts." valid else valid
           body = functionBody async generator block (expect "{" start)
           value = Arrow (index key) generics.node ps ret.node { at: returnAt, async, generator, declaration: true, dynamicThis: false, concise: false, self: Nothing } body.node
           properties = if allowed then A.mapMaybe Properties.property parsed.node else []
           rest = Properties.initialize derived (index start) properties body.node body.rest
       in done { ty, value, properties } rest

field :: ExpressionParser -> Boolean -> Boolean -> Cursor -> Parsed Content
field expression ambient readonly c =
  let t = annotation c
      present = token t.rest == "="
      init = if present then expression (next t.rest) else done (Missing (index t.rest)) t.rest
      checked = if ambient && present then ambientInitializer (readonly && index c == index t.rest) t.rest init else init.rest
  in done { ty: t.node, value: init.node, properties: [] } (semi checked)

-- Ambient constants and readonly fields may supply a literal in place of
-- a type annotation. Keep the initializer available for type inference.
ambientInitializer :: Boolean -> Cursor -> Parsed Expr -> Cursor
ambientInitializer literalOnly eq init =
  let allowed = case init.node of
        Literal _ _ TString -> true
        Literal _ _ TNumber -> true
        Literal _ _ TBoolean -> true
        Unary _ "-" (Literal _ _ TNumber) -> true
        Member _ _ _ -> true
        _ -> false
  in if not literalOnly then issueAt (index eq + 1) 1039 "Initializers are not allowed in ambient contexts." init.rest
     else if not allowed then issueAt (index eq + 1) 1254
       "A 'const' initializer in an ambient context must be a string or numeric literal or literal enum reference." init.rest
     else init.rest

-- A missing key is diagnosed at the end of the opening bracket, even
-- when comments separate the brackets.
elementKey :: ExpressionParser -> Cursor -> Parsed Expr
elementKey expression c
  | peek c == "]" =
      let malformed = problem 1011 "An element access expression should take an argument." (next c)
          point (Cursor s i d keep h) = Cursor s i d keep (h { problem = h.problem { at = -1 - index c } })
      in done (Missing (index c)) (point malformed)
  | otherwise = expression (next c)

construct :: ExpressionParser -> ExpressionParser -> (Int -> Expr -> Array TypeArg -> ExpressionParser) -> ExpressionParser
construct _ _ _ c | failed c = done (Missing (index c)) c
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
