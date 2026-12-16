module Typurs.Parser.Class (classDecl, construct) where

import Prelude
import Data.Array as A
import Data.String (joinWith)
import Data.String.CodeUnits as CU
import Data.List (List(..))
import Data.List as List
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
import Typurs.Parser.Types (annotation, returnAnnotation, classParameters, qualifiedName, heritage, parseType, computedKey, propertyName, typeArguments, typeParameters, declarationParameters)
import Typurs.Scanner as S
import Typurs.Syntax (ClassMember, Expr(..), Stmt(..), Type(..))

type ExpressionParser = Cursor -> Parsed Expr
type BodyParser = Cursor -> Parsed (Array Stmt)

-- A class contributes both an instance type and a constructor value. Preserve
-- the JavaScript extends expression but discard its type arguments.
classDecl :: BodyParser -> ExpressionParser -> Boolean -> Cursor -> Cursor -> Parsed Stmt
classDecl block expression ambient start head =
  let abstract = token head == "abstract"
      keyword = if abstract then erase head (next head) else head
      id = next keyword
      afterName = name (Names.typeName 2414 "Class" id)
      generics = declarationParameters true true afterName
      base = parent (erase afterName generics.rest)
      contracts = interfaces base.rest
      body = members block expression ambient abstract (expect "{" contracts.rest)
      decl =
        { at: index id, name: token id, params: generics.node
        , parent: base.node, implements: contracts.node, members: body.node, ambient, abstract
        }
  in done (Class decl) (if ambient then erase start body.rest else body.rest)

parent :: Cursor -> Parsed Type
parent c
  | token c /= "extends" = done TInfer c
  | otherwise =
      let id = next c
          qualified = qualifiedName (token id) (name id)
          args = typeArguments qualified.rest
      in done (TNamed (index id) qualified.node args.node) (erase qualified.rest args.rest)

interfaces :: Cursor -> Parsed (Array Type)
interfaces start = if token start == "implements" then loop [] (next start) else done [] start
  where
  loop acc c =
    let ref = heritage c
        more = A.snoc acc ref.node
    in if token ref.rest == "," && not (failed ref.rest) then loop more (next ref.rest)
       else done more (erase start ref.rest)

members :: BodyParser -> ExpressionParser -> Boolean -> Boolean -> Cursor -> Parsed (Array ClassMember)
members block expression ambient abstractClass = loop Nil
  where
  loop acc c
    | failed c || eof c || token c == "}" = done (A.fromFoldable (List.reverse acc)) (expect "}" c)
    | token c == ";" = loop acc (next c)
    | otherwise =
        let visibility = modifier c "public" || modifier c "private" || modifier c "protected"
            place = if visibility then erase c (next c) else c
            isStatic = modifier place "static"
            afterStatic = if isStatic then next place else place
            beforeAbstract = if modifier afterStatic "readonly" then erase afterStatic (next afterStatic) else afterStatic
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
            key = if async then next (if token (next modifierAt) == "constructor" && not isStatic
                     then issue 1089 "'async' modifier cannot appear on a constructor declaration." modifierAt else modifierAt)
                  else modifierAt
            privateId = CU.take 1 (token key) == "#"
            access = if privateId then "private-id" else if visibility then token c else "public"
            indexed = token key == "[" && token (next (next key)) == ":"
            arg = if indexed then next key else key
            keyType = if indexed then parseType (next (next arg)) else done TInfer key
            computed = if token key == "[" && not indexed then computedKey (next key) else done TInfer key
            keyName = case computed.node of
              TQuery _ root parts -> "[" <> joinWith "." (A.cons root parts) <> "]"
              TLiteral _ _ -> propertyName (next key)
              _ -> propertyName arg
            numberKey = case computed.node of
              TLiteral _ TNumber -> true
              _ -> kind key == "number"
            after = if indexed then expect "]" keyType.rest
                    else if token key == "[" then computed.rest
                    else if kind key == "string" || kind key == "number" then next key else name key
            optional = token after == "?"
            definite = token after == "!"
            a = if optional || definite then erase after (next after) else after
            method = token a == "(" || token a == "<"
            result = if method then methodBody block expression ambient abstract async key a else field expression ambient readonly a
            item =
              { at: index arg, name: keyName, numeric: numberKey, isStatic, optional, definite, method
              , abstract, override, indexKey: keyType.node, computed: computed.node
              , access, readonly, accessor, ty: result.node.ty, value: result.node.value
              }
            implemented = case result.node.value of
              Missing _ -> false
              _ -> true
            forbidden word at = issueAt at 1243 ("'" <> word <> "' modifier cannot be used with 'abstract' modifier.") result.rest
            checked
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
            rest = if abstract || indexed then erase c checked else checked
        in if modifier key "declare" then
             done [] (unsupported ("the '" <> token key <> "' class modifier") key)
           else loop (Cons item acc) rest

  modifier c word = token c == word && (kind (next c) == "identifier" || kind (next c) == "string" || kind (next c) == "number" || peek c == "[")

type Content = { ty :: Type, value :: Expr }

methodBody :: BodyParser -> ExpressionParser -> Boolean -> Boolean -> Boolean -> Cursor -> Cursor -> Parsed Content
methodBody block expression ambient abstract async key c =
  let generics = typeParameters c
      ps = classParameters expression (erase c generics.rest)
      ret = returnAnnotation ps.node ps.rest
      returnAt = if token ps.rest == ":" then index ps.rest + 1 else 0
      ty = TFunction generics.node ps.node ret.node
  in if ambient || abstract && token ret.rest /= "{" then done { ty, value: Missing (index key) } (semi ret.rest)
     else
       let body = functionBody async block (expect "{" ret.rest)
           value = Arrow (index key) generics.node ps.node ret.node { at: returnAt, async, dynamicThis: false, concise: false } body.node
       in done { ty, value } body.rest

field :: ExpressionParser -> Boolean -> Boolean -> Cursor -> Parsed Content
field expression ambient readonly c =
  let t = annotation c
      present = token t.rest == "="
      init = if present then expression (next t.rest) else done (Missing (index t.rest)) t.rest
      allowed = case init.node of
        Literal _ _ TString -> true
        Literal _ _ TNumber -> true
        Literal _ _ TBoolean -> true
        Unary _ "-" (Literal _ _ TNumber) -> true
        Member _ _ _ -> true
        _ -> false
      checked
        | not ambient || not present = init.rest
        | not readonly || index c /= index t.rest =
            issueAt (index t.rest + 1) 1039 "Initializers are not allowed in ambient contexts." init.rest
        | not allowed = issueAt (index t.rest + 1) 1254
            "A 'const' initializer in an ambient context must be a string or numeric literal or literal enum reference." init.rest
        | otherwise = init.rest
  in done { ty: t.node, value: init.node } (semi checked)

construct :: ExpressionParser -> Cursor -> Parsed Expr
construct expression c = go (Identifier (index id) (token id)) (name id)
  where
  id = next c
  go value cursor
    | token cursor == "." && not (failed cursor) =
        let member = next cursor
        in go (Member (index member) value (token member)) (name member)
    | otherwise =
        let ts = typeArguments cursor
            a = erase cursor ts.rest
            args = case token a of
              "(" -> separated ")" expression (next a)
              "?." ->
                let tokens = stream id
                    callee = S.slice tokens (S.start tokens (index id)) (S.end tokens (index cursor - 1))
                in done [] (problem 1209 ("Invalid optional chain from new expression. Did you mean to call '" <> callee <> "()'?") a)
              _ -> done [] a
        in done (New (index c) value ts.node args.node) args.rest
