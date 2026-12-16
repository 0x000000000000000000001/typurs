module Typurs.Parser.Class (classDecl, construct) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
import Typurs.Parser.Types (annotation, parameters, heritage, propertyName, typeArguments, typeParameters)
import Typurs.Syntax (ClassMember, Expr(..), Stmt(..), Type(..))

type ExpressionParser = Cursor -> Parsed Expr
type BodyParser = Cursor -> Parsed (Array Stmt)

-- A class contributes both an instance type and a constructor value. Preserve
-- the JavaScript extends expression but discard its type arguments.
classDecl :: BodyParser -> ExpressionParser -> Boolean -> Cursor -> Cursor -> Parsed Stmt
classDecl block expression ambient start id =
  let afterName = name (Names.typeName 2414 "Class" id)
      generics = typeParameters afterName
      base = parent (erase afterName generics.rest)
      contracts = interfaces base.rest
      body = members block expression ambient (expect "{" contracts.rest)
      decl =
        { at: index id, name: token id, params: generics.node
        , parent: base.node, implements: contracts.node, members: body.node, ambient
        }
  in done (Class decl) (if ambient then erase start body.rest else body.rest)

parent :: Cursor -> Parsed Type
parent c
  | token c /= "extends" = done TInfer c
  | otherwise =
      let id = next c
          a = name id
          args = typeArguments a
      in done (TNamed (index id) (token id) args.node) (erase a args.rest)

interfaces :: Cursor -> Parsed (Array Type)
interfaces start = if token start == "implements" then loop [] (next start) else done [] start
  where
  loop acc c =
    let ref = heritage c
        more = A.snoc acc ref.node
    in if token ref.rest == "," && not (failed ref.rest) then loop more (next ref.rest)
       else done more (erase start ref.rest)

members :: BodyParser -> ExpressionParser -> Boolean -> Cursor -> Parsed (Array ClassMember)
members block expression ambient = loop Nil
  where
  loop acc c
    | failed c || eof c || token c == "}" = done (A.fromFoldable (List.reverse acc)) (expect "}" c)
    | token c == ";" = loop acc (next c)
    | otherwise =
        let access = if modifier c "public" then erase c (next c) else c
            isStatic = modifier access "static"
            key = if isStatic then next access else access
            after = if kind key == "string" || kind key == "number" then next key else name key
            optional = token after == "?"
            definite = token after == "!"
            a = if optional || definite then erase after (next after) else after
            method = token a == "(" || token a == "<"
            result = if method then methodBody block ambient key a else field expression ambient a
            item =
              { at: index key, name: propertyName key, numeric: kind key == "number", isStatic, optional, definite, method
              , ty: result.node.ty, value: result.node.value
              }
        in if modifier key "private" || modifier key "protected" || modifier key "readonly"
              || modifier key "abstract" || modifier key "override" then
             done [] (unsupported ("the '" <> token key <> "' class modifier") key)
           else loop (Cons item acc) result.rest

  modifier c word = token c == word && (kind (next c) == "identifier" || kind (next c) == "string")

type Content = { ty :: Type, value :: Expr }

methodBody :: BodyParser -> Boolean -> Cursor -> Cursor -> Parsed Content
methodBody block ambient key c =
  let generics = typeParameters c
      ps = parameters (erase c generics.rest)
      ret = annotation ps.rest
      returnAt = if token ps.rest == ":" then index ps.rest + 1 else 0
      ty = TFunction generics.node ps.node ret.node
  in if ambient then done { ty, value: Missing (index key) } (semi ret.rest)
     else
       let body = block (expect "{" ret.rest)
           value = Arrow (index key) generics.node ps.node ret.node returnAt body.node
       in done { ty, value } body.rest

field :: ExpressionParser -> Boolean -> Cursor -> Parsed Content
field expression ambient c =
  let t = annotation c
      init = if token t.rest /= "=" then done (Missing (index t.rest)) t.rest
             else if ambient then done (Missing (index t.rest)) (problem 1039 "Initializers are not allowed in ambient contexts." t.rest)
             else expression (next t.rest)
  in done { ty: t.node, value: init.node } (semi init.rest)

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
            args = if token a == "(" then separated ")" expression (next a) else done [] a
        in done (New (index c) value ts.node args.node) args.rest
