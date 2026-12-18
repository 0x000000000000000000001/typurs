module Typurs.Declarations (declarations, declarationsFor) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl, foldr)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as CU
import Typurs.Literal as Literal
import Typurs.ExportNames as Exposed
import Typurs.Checker (Binding, defaultName)
import Typurs.Check.Types as Types
import Typurs.Check.Expando as Expando
import Typurs.Parser.Names as ParserNames
import Typurs.Check.Web as Web
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Defaults as Defaults
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Library as Library
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Types (Definition(..), enumName, fieldNamed, inferred, inferences, instantiate, isClassKey, isCall, sameType, substitute, indexAccepts, isNamed, union)
import Typurs.DeclarationNames as Names
import Typurs.Exports (clauseText)
import Typurs.Parser.Cursor (Cursor, Dependency, Namespace(..), Span, history, staticDependency)
import Typurs.Scanner as S
import Typurs.Parser.Modules (modulePath, specifierText, typePhase)
import Typurs.Pattern as Pattern
import Typurs.Syntax (widens, Diagnostic, Expr(..), Field, FieldKind(..), TypeArg, TypeParam, ClassDecl, ClassMember, Param, Stmt(..), Type(..))

type Result = { text :: String, error :: String, issues :: Array Diagnostic }

-- Track referenced names while printing. This retains private types needed
-- by public signatures without leaking unrelated implementation details.
type Piece = { text :: String, refs :: Array String, error :: String, issues :: Array Diagnostic }
type Item = { at :: Int, name :: String, assignment :: Boolean, meaning :: Exposed.Meaning, piece :: Piece }

isExported :: Exposed.Table -> Item -> Boolean
isExported table item = Exposed.allows table item.name item.meaning

plain :: String -> Piece
plain text = { text, refs: [], error: "", issues: [] }

reject :: String -> Piece
reject reason = { text: "", refs: [], error: reason, issues: [] }

wrap :: String -> String -> Piece -> Piece
wrap before after p = p { text = before <> p.text <> after }

combine :: String -> Array Piece -> Piece
combine delimiter parts =
  let bad = A.find (\p -> p.error /= "") parts
  in { text: joinWith delimiter (map _.text parts)
     , refs: A.concatMap _.refs parts
     , issues: A.concatMap _.issues parts
     , error: case bad of
         Nothing -> ""
         Just p -> p.error
     }

parameters :: Names.Context -> Array String -> Array TypeParam -> Piece
parameters context outer ps =
  let bound = map _.name ps <> outer
      clause prefix t = case t of
        TInfer -> plain ""
        _ -> wrap prefix "" (typeText context bound t)
      emitParam p = combine ""
        [ plain (if p.modifier == "" then p.name else p.modifier <> " " <> p.name), clause " extends " p.constraint, clause " = " p.defaultType ]
  in if A.null ps then plain "" else wrap "<" ">" (combine ", " (map emitParam ps))

optional :: Boolean -> String
optional flag = if flag then "?" else ""

reference :: Array String -> String -> String -> Piece
reference bound name text =
  let root = fromMaybe name (A.head (split (Pattern ".") name))
  in if CU.take 7 name == "import(" then plain text
     else if CU.contains (Pattern "#") name then reject "an external type has no local name"
     else if A.elem root bound then plain text
     else { text, refs: [root], error: "", issues: [] }

-- A non-identifier property can come from an inferred object literal. Emit
-- its string spelling, without turning a quote into a declaration delimiter.
property :: String -> Piece
property name =
  let scanned = S.scan name
  in if S.count scanned == 1 && S.kind scanned 0 == "identifier" && S.lexeme scanned 0 == name
        && CU.take 1 name /= "#" then plain name
     else plain (Literal.synthesized name)

signature :: Names.Context -> Array String -> Array TypeParam -> Array Param -> Piece
signature context bound names params =
  let param p = wrap ((if p.rest then "..." else "") <> p.name <> optional p.optional <> ": ") "" (typeText context (map _.name names <> bound) p.ty)
  in combine "" [parameters context bound names, wrap "(" ")" (combine ", " (map param params))]

-- Multiple computed keys can denote the same property. Emit one index
-- per domain and include each value observable through that index,
-- including the values of compatible statically named properties.
indexFields :: Array Field -> Array Field
indexFields fields
  | not (A.any indexDomain fields) = fields
  | otherwise =
      let grouped = A.partition indexDomain fields
          same a b = case a.kind, b.kind of
            IndexKey _ k, IndexKey _ k' -> sameType k k'
            _, _ -> false
          merge f = case f.kind of
            IndexKey _ k ->
              let covered other = case other.kind of
                    IndexKey _ key -> indexAccepts k key
                    ComputedKey _ key -> indexAccepts k key
                    _ | other.numeric -> indexAccepts k TNumber
                    _ | isNamed other -> indexAccepts k (TLiteral (show other.name) TString)
                    _ -> false
                  values = map _.ty (A.filter covered fields)
              in f { ty = union values }
            _ -> f
      in map merge (A.nubByEq same grouped.yes) <> grouped.no

indexDomain :: Field -> Boolean
indexDomain f = f.name == "" && case f.kind of
  IndexKey _ TString -> true
  IndexKey _ TNumber -> true
  IndexKey _ TSymbol -> true
  _ -> false

-- A mapped or distributive alias needs its own parameter binder. Copy
-- that structural definition into the consuming module under a private
-- spelling instead of substituting a union or indexed access into it.
-- Nominal types, hidden values and unsupported shapes remain errors.
privateAlias :: Names.Context -> String -> Maybe { label :: String, params :: Array TypeParam, body :: Type }
privateAlias context name =
  let allowed (TMapped _) = true
      allowed (TConditional _ _ _ _ _) = true
      allowed (TNamed _ base _) = A.elem base ["Record", "Pick", "Omit", "Exclude", "Extract", "Partial", "Required", "Readonly"]
      allowed _ = false
  in case Map.lookup name context.shared of
    Just (AliasBody params body _ _ false) | allowed body -> do
      -- The module's own edge order and the declaration's source
      -- order are independent of root order and worker scheduling.
      let locate edge = A.findIndex (\b -> b.name == name) edge.surface.definitions
      owner <- A.findIndex (\edge -> locate edge /= Nothing) context.edges
      edge <- A.index context.edges owner
      index <- locate edge
      let label = "__typurs_" <> show owner <> "_" <> show index
          imported source = A.any (\spec -> spec.local == label) source.dep.names
      if Set.member label context.shadowed || Map.member label context.shared || A.any imported context.edges then Nothing
      else Just { label, params, body }
    _ -> Nothing

-- Replacing a naked type parameter by an expression such as keyof O
-- suppresses distribution. Introduce a fresh inferred parameter, then
-- constrain it to the original input so that an indexed read stays legal.
-- Recursive references continue to use a named private helper.
inlineConditional :: Names.Context -> Array String -> String ->
  { label :: String, params :: Array TypeParam, body :: Type } -> Array TypeArg -> Maybe Type
inlineConditional context bound name entry args = case entry.body of
  TConditional _ (TNamed _ key []) test yes no
    | not (A.elem name bound), A.length entry.params == A.length args
    , Just i <- A.findIndex (\p -> p.name == key) entry.params
    , Just arg <- A.index args i ->
      let original = Types.render entry.body
          used = original <> joinWith " " (map (Types.render <<< _.ty) args)
          -- A naked parameter already distributes. Reuse it directly
          -- when that substitution would not capture an inferred name.
          naked = case arg.ty of
            TNamed _ n [] | A.elem n bound -> Just n
            _ -> Nothing
          captures = map _.name (inferences test)
          collision p a = (p.name /= key || naked /= Nothing)
            && A.any (\n -> CU.contains (Pattern n) (Types.render a.ty)) captures
          fresh n =
            let id = if n == 0 then "T" else "T_" <> show n
            in if A.elem id bound || Set.member id context.shadowed || CU.contains (Pattern id) used
                 then fresh (n + 1) else id
          variable = case naked of
            Just n -> n
            Nothing -> fresh 0
          ref = TNamed (-1) variable []
          table = Map.insert key ref (instantiate entry.params (map _.ty args))
          -- Substitute in the branches without rebinding the checked name.
          substituted = substitute table (TConditional "" TInfer test yes no)
      in case substituted of
        _ | CU.contains (Pattern name) original || A.any identity (A.zipWith collision entry.params args) -> Nothing
        TConditional _ _ condition positive negative ->
          let body = TConditional "" ref condition positive negative
              guard = TConditional "" ref arg.ty body TNever
          in Just (case naked of
            Just _ -> body
            Nothing -> TConditional "" arg.ty (TInference (-1) variable TInfer) guard TNever)
        _ -> Nothing
  _ -> Nothing

-- An indexed access such as A[number] must stay conditional when it
-- instantiates a homomorphic map. Bind the input with infer so the alias
-- can keep referring to private types and to itself.
mappedProjection :: Names.Context -> Array String -> String ->
  { label :: String, params :: Array TypeParam, body :: Type } -> Array TypeArg -> Maybe Type
mappedProjection context bound name entry args = case entry.params, args, entry.body of
  [p], [arg], TMapped m
    | TIndexed _ _ _ <- arg.ty
    , TKeyOf (TNamed _ source []) <- m.keys, source == p.name
    , not (A.elem name bound) ->
      let constraint = substitute (Map.singleton p.name arg.ty) p.constraint
          -- A self-referential constraint now mentions the outer argument.
          -- Its names must remain visible in the scope of the infer binder.
          used = if inferred constraint then [] else (typeText context hidden constraint).refs
          fresh n | A.elem n bound || A.elem n used = fresh (n <> "_")
                  | otherwise = n
          input = fresh (entry.label <> "_input")
          capture = TInference p.at input constraint
          result = TNamed (-1) name [arg { ty = TNamed p.at input [] }]
          -- A constraint from the defining module must not refer to a
          -- same-named parameter in the consuming signature.
          hidden = A.cons name (A.filter (\n -> CU.take 1 n == "#") bound)
          collision n = A.elem n bound
      in if not (inferred p.constraint) && A.any collision (typeText context (A.cons p.name hidden) p.constraint).refs
            then Nothing
            else Just (TConditional "" arg.ty capture result TNever)
  _, _, _ -> Nothing

-- Keep the surrounding operator when expanding a private name. A callback
-- needs parentheses as a union member or array element, but not as the
-- result of another callback. Prefix operators bind less tightly than [].
data TypePosition = FullType | ConditionalOperand | UnionMember | IntersectionMember | PrefixOperand | PostfixBase

parenthesize :: TypePosition -> Type -> Boolean
parenthesize position ty = case position, ty of
  FullType, _ -> false
  _, TFunction _ _ _ -> true
  _, TObject [{ kind: ConstructorTypeKey _ }] -> true
  _, TConditional _ _ _ _ _ -> true
  ConditionalOperand, _ -> false
  UnionMember, _ -> false
  _, TUnion _ -> true
  IntersectionMember, _ -> false
  _, TIntersection _ -> true
  PostfixBase, TKeyOf _ -> true
  PostfixBase, TTuple { readonly: true } _ -> true
  PostfixBase, TInference _ _ _ -> true
  _, _ -> false

typeText :: Names.Context -> Array String -> Type -> Piece
typeText context bound = typeAt FullType context bound

typeAt :: TypePosition -> Names.Context -> Array String -> Type -> Piece
typeAt position context bound ty =
  let renderAt site = typeAt site context bound
      render = renderAt FullType
      group = if parenthesize position ty then wrap "(" ")" else identity
      external query name =
        let visible = if CU.take 1 name /= "#" then name
                      else fromMaybe name (Names.resolve context bound query name)
        in reference bound visible visible
      queryName name path =
        let base = external true name
        in case path of
          [] | base.error /= "", Just value <- Names.expand context true name -> renderAt position value
          _ -> wrap "typeof " (joinWith "" (map ("." <> _) path)) base
      member prefix names ps result = combine ""
        [ prefix, signature context bound names ps, plain ": ", typeText context (map _.name ps <> map _.name names <> bound) result, plain ";" ]
      keyName f
        | not f.numeric = property f.name
        | CU.take 1 f.name == "-" = plain ("[" <> f.name <> "]")
        | otherwise = plain f.name
      field f = case f.kind, f.ty of
        AccessorKey a, _ ->
          let key = if inferred a.key then keyName f else
                let root = fromMaybe f.name (A.head (split (Pattern ".") f.name))
                in wrap "[" "]" (reference bound root f.name)
          in if a.getter && not (sameType f.ty a.write) then combine ""
               [plain "get ", key, plain "(): ", render f.ty, plain "; set ", key, plain "(value: ", render a.write, plain ");"]
             else combine "" [key, plain (optional f.optional <> ": "), render f.ty, plain ";"]
        ComputedMethod (TQuery _ root path), TFunction names ps result ->
          member (wrap "[" ("]" <> optional f.optional) (reference bound root (joinWith "." (A.cons root path)))) names ps result
        ComputedKey ro (TQuery _ root path), _ -> combine ""
          [plain (if ro then "readonly [" else "["), reference bound root (joinWith "." (A.cons root path)),
           plain ("]" <> optional f.optional <> ": "), render f.ty, plain ";"]
        ComputedKey ro (TUnique _ _), _ ->
          let root = fromMaybe f.name (A.head (split (Pattern ".") f.name))
          in combine "" [plain (if ro then "readonly [" else "["), reference bound root f.name,
                         plain ("]" <> optional f.optional <> ": "), render f.ty, plain ";"]
        CallKey, TFunction names ps result -> member (plain "") names ps result
        ConstructKey, TFunction names ps result -> member (plain "new ") names ps result
        ClassKey, TFunction names ps result -> member (plain "new ") names ps result
        ClassProperty _ access _, _ | access /= "public" -> reject "a class expression has a private or protected property"
        ClassProperty _ _ info, _ | info.readonly -> combine ""
          [ plain "readonly ", keyName f, plain (optional f.optional <> ": "), render f.ty, plain ";" ]
        MethodKey, TFunction names ps result -> member (wrap "" (optional f.optional) (keyName f)) names ps result
        ReadonlyKey, _ -> combine ""
          [ plain "readonly ", keyName f, plain (optional f.optional <> ": "), render f.ty, plain ";" ]
        IndexKey ro key, _ -> combine ""
          [ plain ((if ro then "readonly [" else "[") <> (if f.name == "" then "x" else f.name) <> ": "), render key, plain "]: ", render f.ty, plain ";" ]
        _, _ -> combine ""
          [ keyName f, plain (optional f.optional <> ": "), render f.ty, plain ";" ]
  in group case ty of
    TInfer -> reject "a required type could not be inferred"
    TAny -> plain "any"
    TUnknown -> plain "unknown"
    TNonNullUnknown -> plain "{}"
    TNever -> plain "never"
    TVoid -> plain "void"
    TString -> plain "string"
    TNonPrimitive -> plain "object"
    TSymbol -> plain "symbol"
    TUnique _ _ -> plain "unique symbol"
    TTemplate head ps -> combine "" (A.cons (plain head) (map (\p -> wrap "" p.tail (render p.ty)) ps))
    TNumber -> plain "number"
    TBigInt -> plain "bigint"
    TBoolean -> plain "boolean"
    TNull -> plain "null"
    TUndefined -> plain "undefined"
    TLiteral literal _ -> plain literal
    TEnumMember owner key _ _ ->
      let prop = property key
      in if prop.text == key then wrap "" ("." <> key) (external false owner)
         else combine "" [wrap "(" ")[" (queryName owner []), prop, plain "]"]
    TNamed at name _ | at == Shape.receiverSite && A.elem ("@receiver#" <> name) bound -> plain "this"
    TNamed _ name args ->
      let base = external false name
          apply target = if A.null args then target else
            combine "" [target, wrap "<" ">" (combine ", " (map (render <<< _.ty) args))]
      in case args of
        [] | base.error /= "", Just value <- Names.expand context false name -> renderAt position value
        _ | base.error /= "", Just entry <- privateAlias context name, not (A.elem entry.label bound) ->
          let expansion = case entry.body of
                TMapped _ -> mappedProjection context bound name entry args
                _ -> inlineConditional context bound name entry args
          in case expansion of
            Just expanded -> typeAt position context (A.cons name bound) expanded
            Nothing -> apply { text: entry.label, refs: [name], error: "", issues: [] }
        _ -> apply base
    TInstantiation v args -> combine "" [renderAt PostfixBase v, wrap "<" ">" (combine ", " (map (render <<< _.ty) args))]
    TQuery _ root path -> queryName root path
    TConditional _ t constraint yes no ->
      let names = map _.name (inferences constraint)
      in combine "" [renderAt ConditionalOperand t, plain " extends ", renderAt ConditionalOperand constraint, plain " ? ",
           typeText context (names <> bound) yes, plain " : ", render no]
    TInference _ name TInfer -> plain ("infer " <> name)
    TInference _ name constraint -> wrap ("infer " <> name <> " extends ") "" (renderAt ConditionalOperand constraint)
    TMapped m ->
      let inner = typeText context (A.cons m.name bound)
          ro = if m.readonly == "" then "" else m.readonly <> " "
          rename = case m.rename of
            TInfer -> plain ""
            _ -> wrap " as " "" (inner m.rename)
      in combine "" [plain ("{ " <> ro <> "[" <> m.name <> " in "), render m.keys, rename,
          plain ("]" <> m.optional <> ": "), inner m.value, plain " }"]
    TPredicate _ name _ assertion target ->
      let subject = (if assertion then "asserts " else "") <> name
      in case target of
        TInfer -> plain subject
        _ -> wrap (subject <> " is ") "" (typeText context (A.cons "this" bound) target)
    TKeyOf base -> wrap "keyof " "" (renderAt PrefixOperand base)
    TIndexed _ base key -> combine "" [renderAt PostfixBase base, wrap "[" "]" (render key)]
    TSlot _ name opt spread t ->
      let label = if name == "" then "" else name <> optional opt <> ": "
      in wrap ((if spread then "..." else "") <> label) (if name == "" then optional opt else "")
           (if name == "" && opt then renderAt PostfixBase t else render t)
    TTupleOverflow -> reject "tuple type too large to represent"
    TTuple { readonly: ro } xs -> wrap (if ro then "readonly [" else "[") "]" (combine ", " (map render xs))
    TReadonlyArray t -> wrap "ReadonlyArray<" ">" (render t)
    TArray element -> wrap "" "[]" (renderAt PostfixBase element)
    TUnion [] -> plain "never"
    TUnion ts -> combine " | " (map (renderAt UnionMember) ts)
    TIntersection [] -> reject "empty intersection"
    TIntersection ts -> combine " & " (map (renderAt IntersectionMember) ts)
    TObject [{ kind: ConstructorTypeKey abstract, ty: TFunction names ps result }] ->
      wrap (if abstract then "abstract new " else "new ") "" (combine " => " [signature context bound names ps, typeText context (map _.name names <> bound) result])
    TObject fs -> case map _.ty (A.find isClassKey fs), enumName fs of
      Just (TFunction _ _ (TNamed _ name _)), _ -> queryName name []
      Just (TFunction _ _ (TObject _)), _ | Just {kind: ClassKey} <- A.find isClassKey fs ->
        wrap "{ " " }" (combine " " (map field (indexFields fs)))
      Just _, _ -> reject "a constructor signature has no named class"
      _, Just name -> queryName name []
      _, _ -> wrap "{ " " }" (combine " " (map field (indexFields fs)))
    TFunction names ps ret -> combine " => "
      [signature context bound names ps, typeText context (map _.name ps <> map _.name names <> bound) ret]

functionText :: Names.Context -> String -> Type -> Piece
functionText context name ty = case ty of
  TFunction names ps ret ->
    wrap (if name == "default" then "default function " else "declare function " <> name) ";" (combine ": " [signature context [] names ps, typeText context (map _.name ps <> map _.name names) ret])
  TObject fields | Just call <- A.find isCall fields -> functionText context name call.ty
  _ -> reject "missing function signature"

enumText :: Boolean -> String -> Type -> Piece
enumText constant name ty = case ty of
  TUnion members ->
    let field = case _ of
          TEnumMember _ key { literal: Just raw } _ -> wrap "" (" = " <> raw) (property key)
          TEnumMember _ key _ _ -> property key
          _ -> reject "invalid enum member"
    in wrap ("declare " <> (if constant then "const " else "") <> "enum " <> name <> " { ") " }" (combine ", " (map field members))
  _ -> reject "invalid enum declaration"

classText :: Names.Context -> S.Stream -> Map.Map String Type -> Map.Map String Type -> ClassDecl -> Piece
classText context s instances values c =
  let kind = if c.abstract then "abstract class" else "class"
      prefix = if c.name == "default" then "default " <> kind else "declare " <> kind <> " " <> c.name
      header = wrap prefix "" (parameters context [] c.params)
      -- A member read from an unrelated class denotes its instance,
      -- not the polymorphic receiver of the class being printed.
      bound = ["this", "@receiver#" <> c.name] <> map _.name c.params
      parent = case c.parent of
        TInfer -> plain ""
        base -> wrap " extends " "" (typeText context bound base)
      contracts = if A.null c.implements then plain ""
                  else wrap " implements " "" (combine ", " (map (typeText context bound) c.implements))
      -- The checker exposes instance members on the type binding and
      -- static members on the constructor binding. Keep declaration order.
      lookupField m fields = if inferred m.computed then fieldNamed m.name fields
                             else A.find (\f -> f.at == m.at) fields
      checked m | not (inferred m.indexKey) || Shape.signatureOnly m = m
      checked m | Shape.isConstructor m = case Map.lookup c.name values >>= Shape.constructSignature of
        Just (TFunction _ ps _) -> m { ty = TFunction [] ps TInfer }
        _ -> m
      checked m =
        case Map.lookup c.name (if m.isStatic then values else instances) of
          Just (TObject fields) -> case lookupField m fields of
            Just f | m.accessor == "get" -> m { ty = TFunction [] [] f.ty }
            Just f | m.accessor == "set" -> case m.ty of
              TFunction names [p] result | inferred p.ty -> m { ty = TFunction names [p { ty = f.ty }] result }
              _ -> m
            Just f -> m { ty = signatureType m f.ty }
            Nothing -> m
          _ -> m
      -- A public method may return the receiver, whose concrete class
      -- name is unavailable to a consumer of an anonymous export.
      signatureType m ty = case m.ty, ty of
        TFunction _ _ (TNamed _ "this" []), TFunction names ps _ | not m.isStatic ->
          TFunction names ps (TNamed m.at "this" [])
        TFunction _ _ TInfer, TFunction names ps result
          | not m.isStatic, sameType result (Shape.reference c)
          , Arrow _ _ _ _ _ statements <- m.value
          , Just (Return _ (Identifier _ "this")) <- A.last statements ->
              TFunction names ps (TNamed m.at "this" [])
        _, _ -> ty
      visible = A.partition (\m -> m.parameter >= 0) (Shape.surfaceMembers c)
      parts = A.partition (\m -> m.access == "private-id") (visible.yes <> visible.no)
      brand = if A.null parts.yes then [] else [plain "    #private;"]
      -- An anonymous object in the emitted signature would rebind this
      -- to itself. Arrays, unions and callback signatures do not introduce
      -- a new receiver, but their nested object types still can.
      inaccessible nested ty = case ty of
        TNamed at name _ | at == Shape.receiverSite -> nested && name == c.name
        TNamed _ _ args -> A.any (inaccessible nested <<< _.ty) args
        TObject fields -> A.any (inaccessible true <<< _.ty) fields
        TFunction _ ps result -> inaccessible nested result || A.any (inaccessible nested <<< _.ty) ps
        TArray t -> inaccessible nested t
        TReadonlyArray t -> inaccessible nested t
        TTuple _ ts -> A.any (inaccessible nested) ts
        TUnion ts -> A.any (inaccessible nested) ts
        TIntersection ts -> A.any (inaccessible nested) ts
        _ -> false
      member raw =
        let m = checked raw
            piece = classMember context s bound m
            implicit = case raw.ty of
              TFunction _ _ result | raw.method -> inferred result
              ty -> inferred ty
        in if implicit && not m.isStatic && m.access /= "private" && not (Shape.isConstructor m) && inaccessible false m.ty then
             piece { issues = [Types.diagnostic m.at 2527 ("The inferred type of '" <> m.name <>
               "' references an inaccessible 'this' type. A type annotation is necessary.")] }
           else piece
      body = combine "\n" (brand <> map member parts.no)
  in if c.name == "default" && A.elem "default" body.refs then reject "an anonymous class has no local name"
     else combine "" [header, parent, contracts, wrap " {\n" "\n}" body]

classMember :: Names.Context -> S.Stream -> Array String -> ClassMember -> Piece
classMember context s bound m =
  let visibility = if m.access == "public" then "" else m.access <> " "
      modifier = if m.accessor /= "" then m.accessor <> " " else if m.readonly then "readonly " else ""
      common = "    " <> visibility <> (if m.isStatic then "static " else "") <> (if m.abstract then "abstract " else "")
      key = case m.computed of
        _ | m.constructor -> plain "constructor"
        TQuery _ root path -> reference bound root ("[" <> joinWith "." (A.cons root path) <> "]")
        TLiteral raw _ -> plain ("[" <> raw <> "]")
        _ -> plain (S.lexeme s m.at)
      prefix = wrap (common <> modifier) (optional m.optional) key
  in case m.ty of
    _ | not (inferred m.indexKey) ->
      combine "" [plain (common <> modifier <> "[" <> m.name <> ": "), typeText context bound m.indexKey, plain "]: ", typeText context bound m.ty, plain ";"]
    _ | m.access == "private" && not m.constructor -> wrap common ";" key
    TFunction names ps ret | m.method ->
      let args = signature context bound names ps
          result = if m.accessor == "set" || m.constructor then args
                   else combine ": " [args, typeText context (map _.name names <> bound) ret]
      in combine "" [prefix, wrap "" ";" result]
    _ -> combine "" [prefix, wrap ": " ";" (typeText context bound m.ty)]

-- Whole erased aliases preserve the source spelling of readonly/optional
-- properties, method signatures and heritage clauses. The AST supplies edges.
aliasText :: Names.Context -> S.Stream -> Map.Map Int Span -> Int -> Array TypeParam -> Type -> Piece
aliasText context s spans at params ty =
  let start = if S.lexeme s (at - 2) == "declare" then at - 2 else at - 1
      lo = case S.lexeme s (start - 1) of
        "export" -> start - 1
        "default" -> start - 2
        _ -> start
      bound = if S.lexeme s (at - 1) == "interface" then A.cons "this" (map _.name params) else map _.name params
      rendered = combine "" [parameters context [] params, typeText context bound ty]
  in case Map.lookup (S.start s lo) spans of
    Just span -> rendered { text = S.slice s (S.start s (at - 1)) span.hi }
    Nothing -> reject "missing type declaration source range"

describe :: Set.Set String -> Names.Context -> S.Stream -> Map.Map Int Span -> Map.Map String Type -> Map.Map String Type -> Stmt -> Maybe Item
describe literals context s spans instances types stmt =
  let inferred name = fromMaybe TInfer (Map.lookup name types)
      meaning = case stmt of
        Alias at _ _ _ _ | S.lexeme s (at - 1) /= "enum" -> Exposed.TypeName
        Function _ _ _ _ _ _ _ -> Exposed.ValueName
        Var _ _ _ _ _ -> Exposed.ValueName
        _ -> Exposed.Both
      item at name piece = Just { at, name, meaning, piece, assignment: false }
  in case stmt of
    ImportAlias a -> item a.at a.name (reference [] a.root ("import " <> a.name <> " = " <> a.target <> ";"))
    Alias at name params { ty } _ ->
      item at name (if S.lexeme s (at - 1) == "enum" then enumText (S.lexeme s (at - 2) == "const") name ty else aliasText context s spans at params ty)
    Class cls -> item cls.at cls.name (classText context s instances types cls)
    Function at name names ps result _ _ ->
      let ty = case result of
            TInfer -> inferred name
            _ | A.any Defaults.defaulted ps -> inferred name
            _ -> TFunction names ps result
      in item at name (functionText context name ty)
    -- A default assignment can denote a type, a value, a namespace
    -- or a combination of the three. Keep the qualified symbol and
    -- retain its declaring namespace through the dependency graph.
    Var at _ "default" _ term@(Member _ _ _)
      | Just path <- defaultName at term, Map.member "default" instances || Map.member "@namespace#default" instances ->
        let piece = reference [] path ("export default " <> path <> ";")
        in Just { at, name: "default", meaning, piece, assignment: true }
    Var at storage name annotation _ ->
      let word = case storage of
            "ambient" -> "const"
            "ambient-let" -> "let"
            "ambient-var" -> "var"
            "ambient-fn" -> "function"
            _ -> storage
          ty = case annotation of
            TInfer -> inferred name
            _ -> annotation
          constant id = case annotation, ty of
            TInfer, TLiteral raw _ | Set.member name literals ->
              plain ("declare const " <> id <> " = " <> raw <> ";")
            _, _ -> wrap ("declare const " <> id <> ": ") ";" (typeText context [] ty)
      in case word of
        _ | name == "default", TFunction _ _ _ <- ty -> item at name (functionText context name ty)
        _ | name == "default" || name == "=" ->
          let fresh candidate = if Map.member candidate types || Map.member candidate instances then fresh (candidate <> "_1") else candidate
              local = fresh "_default"
              piece = wrap "" ("\nexport " <> name <> " " <> local <> ";") (constant local)
          in Just { at, name, meaning, piece, assignment: true }
        "const" -> item at name (constant name)
        "enum" -> Nothing
        "ambient-enum" -> Nothing
        "const-enum" -> Nothing
        "function" -> item at name (functionText context name ty)
        _ -> item at name (wrap ("declare " <> word <> " " <> name <> ": ") ";" (typeText context [] ty))
    _ -> Nothing

-- A public name is not a request for all private declarations of the
-- same spelling. Start reachability at public signatures and at symbols
-- named by export clauses, which can retain both sides of a declaration.
dependencies :: Exposed.Table -> Array Item -> List String -> Set.Set String
dependencies table items aliases =
  let add roots item = if isExported table item then foldl (flip Cons) roots item.piece.refs else roots
  in reachable items (foldl add aliases items)

-- Build the closure with a worklist, so recursive and mutually recursive
-- declarations are retained once, in source order. Merge interface edges.
reachable :: Array Item -> List String -> Set.Set String
reachable items roots = loop Set.empty roots
  where
  graph = foldl (\g item -> Map.insertWith (<>) item.name item.piece.refs g) Map.empty items
  loop seen Nil = seen
  loop seen (Cons n rest)
    | Set.member n seen = loop seen rest
    | otherwise =
        let deps = fromMaybe [] (Map.lookup n graph)
        in loop (Set.insert n seen) (foldl (flip Cons) rest deps)

importText :: S.Stream -> Set.Set Int -> Set.Set String -> Dependency -> Maybe String
importText s augmenting needed dep =
  let names = A.filter (\n -> Set.member n.local needed) dep.names
      typeClause = typePhase s (dep.first + 1)
      spec n = (if n.typeOnly && not typeClause then "type " else "") <> specifierText s n
      path = modulePath s dep.at dep.last <> ";"
  in if dep.forward then Nothing
     -- A reference to an augmenting module must remain reachable even
     -- when every binding was used exclusively by the implementation.
     else if dep.bare || A.null names && Set.member dep.at augmenting then Just ("import " <> path)
     else if A.null names then Nothing
     else if S.lexeme s (dep.at - 1) == "(" then Just (S.slice s (S.start s dep.first) (S.end s dep.last))
     else case A.find (\n -> n.source == "*") names of
       Just item ->
         let prefix = if item.typeOnly then "type " else ""
             defaultName = case A.find _.defaultImport names of
               Just d -> d.local <> ", "
               _ -> ""
         in Just ("import " <> prefix <> defaultName <> "* as " <> item.local <> " from " <> path)
       Nothing | [item] <- names, item.defaultImport ->
         Just ((if item.typeOnly then "import type " else "import ") <> item.local <> " from " <> path)
       Nothing ->
         let defaultName = case A.find _.defaultImport names of
               Just item -> item.local <> ", "
               Nothing -> ""
             rest = A.filter (not <<< _.defaultImport) names
         in Just ((if typeClause then "import type " else "import ") <> defaultName <> "{ " <> joinWith ", " (map spec rest) <> " } from " <> path)

declarations :: S.Stream -> Cursor -> Array Stmt -> Array Binding -> Result
declarations = declarationsFor Names.empty Set.empty false [] [] Map.empty

-- The checker qualifies namespace-local aliases when they escape their
-- block. A public type has a spellable name in the surrounding module.
describeBlock :: Names.Context -> Set.Set String -> S.Stream -> Map.Map Int Span -> Map.Map Int (Array Binding) ->
  Array Binding -> Array Stmt -> Array Item
describeBlock context imported s spans snapshots bindings body =
  let restore table b = case b.ty of
        TNamed _ hidden [] | b.typeOnly && CU.take 10 hidden == "#namespace" && CU.take 1 b.name /= "#" ->
          Map.insert hidden (TNamed (-1) b.name []) table
        _ -> table
      names = foldl restore Map.empty bindings
      -- A private enum in an emitted namespace is named locally. Using
      -- its qualified name here would lose the dependency on the local
      -- declaration and might resolve to a public enum in another block.
      enumNames table = case _ of
        Alias _ name _ { ty: TUnion members } _
          | Just (TEnumMember owner _ _ _) <- A.head members, owner /= name ->
            Map.insert owner name table
        _ -> table
      enums = foldl enumNames Map.empty body
      localEnum ty = case ty of
        TEnumMember owner key raw base | Just name <- Map.lookup owner enums ->
          TEnumMember name key raw base
        TNamed pos owner [] | Just name <- Map.lookup owner enums -> TNamed pos name []
        TObject fields | Just owner <- enumName fields, Map.member owner enums ->
          TObject (map (\f -> f { ty = localEnum f.ty }) fields)
        _ -> ty
      collect only m b = if b.typeOnly == only then Map.insert b.name (localEnum (substitute names b.ty)) m else m
      types = foldl (collect false) Map.empty bindings
      instances = foldl (collect true) Map.empty bindings
      literals = Set.fromFoldable (A.mapMaybe (\b -> if widens b.origin && not b.typeOnly then Just b.name else Nothing) bindings)
      one = describe literals context s spans instances types
      signatures = Set.fromFoldable (A.mapMaybe (case _ of
        Function _ name _ _ _ spec _ | spec.overload -> Just name
        _ -> Nothing) body)
      importedPath :: Expr -> Maybe { pos :: Int, name :: String, path :: Array String }
      importedPath = case _ of
        Identifier pos name | Set.member name imported -> Just { pos, name, path: [] }
        Member _ owner key -> map (\v -> v { path = A.snoc v.path key }) (importedPath owner)
        _ -> Nothing
      aliasable = case _ of
        TFunction _ _ _ -> true
        TQuery _ _ _ -> true
        _ -> false
      -- A declaration cannot put a call in an extends clause. Give the
      -- evaluated constructor a private name, retaining the expression's
      -- referenced types through the ordinary dependency graph.
      fresh name
        | Set.member name imported || Map.member name types || Map.member name instances = fresh (name <> "_1")
        | otherwise = name
      all = case _ of
        Class cls | Just _ <- cls.baseExpression, TNamed pos _ args <- cls.parent
                  , Just [base] <- Map.lookup cls.at snapshots ->
          let name = fresh ((if cls.name == "default" then "_default" else cls.name) <> "_base")
              piece = wrap ("declare const " <> name <> ": ") ";" (typeText context [] base.ty)
              helper = { at: cls.at, name, piece, assignment: false, meaning: Exposed.ValueName }
              derived = cls { parent = TNamed pos name args }
          in A.cons helper (A.fromFoldable (one (Class derived)))
        -- An imported callable or query may mention private types from
        -- another module. A const alias can name the original value,
        -- including through a namespace import, with a type query.
        Var at "const" name TInfer value
          | Just source <- importedPath value, Just ty <- Map.lookup name types, aliasable ty ->
            A.fromFoldable (one (Var at "const" name (TQuery source.pos source.name source.path) (Missing source.pos)))
        Function _ name _ _ _ spec _ | not spec.overload && Set.member name signatures -> []
        Destructure storage pattern _ value ->
          A.mapMaybe (\b -> one (Var b.at storage b.name TInfer value)) (Pattern.bindings pattern)
        stmt -> A.fromFoldable (one stmt)
      -- Function declarations carry added properties through a merged
      -- namespace. A const callable already prints its full object type.
      declared name = A.any (case _ of
        Function _ n _ _ _ _ _ -> n == name
        Var _ "ambient-fn" n _ _ -> n == name
        _ -> false) body
      expando stmt = do
        site <- Expando.assignment stmt
        fields <- case Map.lookup site.owner types of
          Just (TObject fs) | A.any isCall fs && declared site.owner -> Just fs
          _ -> Nothing
        field <- fieldNamed site.key fields
        if field.at /= site.at then Nothing else
          let label = (property site.key).text
              alias source =
                let suffix = if label == source then "" else " as " <> label
                in reference [] source ("export { " <> source <> suffix <> " };")
              member = case site.value, field.ty of
                Identifier _ source, TFunction _ _ _ -> alias source
                Identifier _ source, TObject fs | A.any isClassKey fs || A.any isCall fs -> alias source
                _, _ | label == site.key && not (ParserNames.keyword site.key) ->
                  wrap ("export var " <> label <> ": ") ";" (typeText context [] field.ty)
                _, _ -> wrap "var _member: " ("; export { _member as " <> label <> " };") (typeText context [] field.ty)
              piece = wrap ("declare namespace " <> site.owner <> " { ") " }" member
          in Just { at: site.at, name: site.owner, assignment: false, meaning: Exposed.ValueName, piece }
  in A.concatMap all body <> A.mapMaybe expando body

withoutDeclare :: String -> String
withoutDeclare text = if CU.take 8 text == "declare " then CU.drop 8 text else text

-- Ambient source can be reused verbatim. Runtime blocks require a fresh
-- declaration body with inferred signatures and no executable statements.
-- Retain referenced private types under an explicit export list so an
-- unexported helper cannot become public through ambient default exports.
namespaceItems :: Names.Context -> Maybe String -> S.Stream -> Map.Map Int Span -> Map.Map Int (Array Binding) ->
  Set.Set String -> List Namespace -> Array Item
namespaceItems context ancestor s spans snapshots visible spaces =
  let entries = A.fromFoldable (List.reverse spaces)
      include table (Namespace n) = Map.insertWith Set.union n.name (Set.fromFoldable (map _.name n.exports)) table
      groups = foldl include Map.empty entries
      ambient n =
        let start = if n.name == "@global" then n.at else n.at - 1
            ending = if n.open < 0 && S.lexeme s n.last /= ";" then ";" else ""
            text = "declare " <> S.slice s (S.start s start) (S.end s n.last) <> ending
            candidate i = Set.member (S.lexeme s i) visible && S.lexeme s (i - 1) /= "."
            refs = map (S.lexeme s) (A.filter candidate (A.range (n.at + 2) n.last))
        in { text, refs, error: "", issues: [] }
      render (Namespace n) | n.ambient = { at: n.at, name: n.name, assignment: false, meaning: Exposed.Both, piece: ambient n }
      render (Namespace n) =
        let bindings = fromMaybe [] (Map.lookup n.at snapshots)
            scope = context { shadowed = Set.union context.shadowed (Set.fromFoldable (map _.name bindings)) }
            path = map (\p -> p <> n.name <> ".") ancestor
            ordinary = describeBlock scope Set.empty s spans snapshots bindings n.body
            locals = Set.fromFoldable (map _.name ordinary <> map (\(Namespace child) -> child.name) (A.fromFoldable n.children))
            nested = namespaceItems scope path s spans snapshots (Set.union locals visible) n.children
            items = ordinary <> nested
            exported = Exposed.index n.exports
            names = Set.union locals (fromMaybe Set.empty (Map.lookup n.name groups))
            needed = dependencies exported items Nil
            inside item =
              let content = item.piece
                  text = withoutDeclare content.text
                  prefix = if isExported exported item then "export " else ""
              in content { text = prefix <> text, refs = A.filter (\r -> not (Set.member r names || case path of
                    Just root -> Map.member (root <> r) context.shared
                    Nothing -> false)) content.refs }
            retained = A.filter (\item -> isExported exported item || Set.member item.name needed) items
            private = A.any (\item -> not (isExported exported item)) retained
            members = map inside retained <> (if private then [plain "export {};"] else [])
            piece = wrap ("declare namespace " <> n.name <> " {\n") "\n}" (combine "\n" members)
        in { at: n.at, name: n.name, assignment: false, meaning: Exposed.Both, piece }
  in map render entries

-- Follow hidden dependencies once, including private constraints on the
-- mapped type's parameters. The ordinary reachability pass below still
-- drops any declaration unreachable from a public signature.
privateItems :: Names.Context -> Array Item -> Array Item
privateItems context items = collect Set.empty Nil (foldl enqueue Set.empty items)
  where
  -- A signature may repeat the same dependency in many places. Queue
  -- each qualified name once, including references from constraints.
  enqueue pending item = foldl add pending item.piece.refs
  add pending name
    | CU.take 1 name == "#" = Set.insert name pending
    | otherwise = pending
  collect seen result pending = case Set.findMin pending of
    Nothing -> A.fromFoldable (List.reverse result)
    Just name ->
      let rest = Set.delete name pending
          visited = Set.insert name seen
      in if Set.member name seen then collect seen result rest else case privateAlias context name of
        Nothing -> collect visited result rest
        Just entry ->
          let rendered = combine "" [plain ("type " <> entry.label), parameters context [] entry.params, plain " = ",
                typeText context (map _.name entry.params) entry.body, plain ";"]
              -- A built-in in the original definition must not resolve
              -- to a same-named local declaration in the consumer.
              piece = if A.any (flip Set.member context.shadowed) rendered.refs then
                        reject "a private alias depends on a shadowed name" else rendered
              item = { at: -1, name, piece, assignment: false, meaning: Exposed.TypeName }
          in collect visited (Cons item result) (enqueue rest item)

declarationsFor :: Names.Context -> Set.Set Int -> Boolean -> Array Binding -> Array Binding -> Map.Map Int (Array Binding) -> S.Stream -> Cursor -> Array Stmt -> Array Binding -> Result
declarationsFor context augmenting forceModule ambientValues importedValues snapshots s cursor statements bindings =
  let h = history cursor
      exported = Exposed.index h.exports
      clauses = A.fromFoldable (List.reverse h.clauses)
      roots = foldl (\acc clause -> if clause.from >= 0 then acc else foldl (\rest spec -> Cons spec.source rest) acc clause.names) Nil clauses
      external = forceModule || not (A.null clauses) || not (Map.isEmpty exported) || any (staticDependency s) h.imports
      spans = foldl (\m e -> Map.insert e.lo e m) Map.empty h.edits
      -- Inferred enum members use the declaring symbol internally.
      -- At a module boundary only its locally imported alias is visible.
      remember table b = case b.ty of
        TObject fields | not b.typeOnly && CU.take 1 b.name /= "@"
          , Just owner <- enumName fields, owner /= b.name, CU.take 1 owner /= "#" ->
            Map.insert owner b.name table
        _ -> table
      names = foldl remember Map.empty importedValues
      restore ty = case ty of
        TEnumMember owner key raw base | Just name <- Map.lookup owner names -> TEnumMember name key raw base
        TUnion items -> TUnion (map restore items)
        TFunction params args result -> TFunction params args (restore result)
        TArray element -> TArray (restore element)
        _ -> ty
      exposed = if Map.isEmpty names then bindings else map (\b -> b { ty = restore b.ty }) bindings
      ordinary = describeBlock context (Set.fromFoldable (imported <> map _.name ambientValues)) s spans snapshots exposed statements
      imported = A.concatMap (\d -> map _.local d.names) (A.fromFoldable h.imports)
      spaceDecls = A.fromFoldable (List.reverse h.namespaces)
      visible = if A.null spaceDecls then Set.empty else
        Set.fromFoldable (imported <> map _.name ordinary <> map (\(Namespace n) -> n.name) spaceDecls)
      spaces = namespaceItems context (if external then Nothing else Just "") s spans snapshots visible h.namespaces
      declared = ordinary <> spaces
      items = if not external || A.null context.edges then declared else privateItems context declared <> declared
      -- A quoted declaration inside an external module augments its target
      -- even when the file exports no local binding.
      retain (Namespace n) acc = if CU.take 8 n.name == "@module#" then Cons n.name acc else acc
      needed = if external then dependencies exported items (foldr retain (Cons "@global" roots) h.namespaces) else Set.fromFoldable (map _.name items)
      included = A.filter (\item -> isExported exported item || Set.member item.name needed) items
      available = Set.fromFoldable (Iterators.names <> ["Symbol", "SymbolConstructor", "Array", "ReadonlyArray", "Record", "ReturnType", "InstanceType", "Parameters", "ConstructorParameters", "Partial", "Required", "Pick", "Omit"
        , "Readonly", "Exclude", "Extract", "NonNullable", "NoInfer", "Uppercase", "Lowercase", "Capitalize", "Uncapitalize"
        , "Promise", "PromiseLike", "Awaited", "PromiseConstructor"] <> Web.names <> Standard.names <> TypedArrays.names <> ["fetch", "globalThis", "Intl"] <> imported <> map _.name items <> map _.name ambientValues)
      -- A public signature may refer to an ambient interface supplied by
      -- another file. Imported private types have internal qualified names
      -- and cannot be written into a declaration without a public alias.
      globalName n = CU.take 1 n /= "#" && Map.member n context.shared
      validate item =
        if item.piece.error /= "" then item
        else case A.find (\n -> not (Set.member n available || Library.owner n || globalName n)) item.piece.refs of
          Just n -> item { piece = reject ("type '" <> n <> "' is not visible at module scope") }
          Nothing -> item
      issues = A.concatMap (\item -> item.piece.issues) included
      failed = A.find (\item -> item.piece.error /= "") (map validate included)
      imports = A.mapMaybe (\dep -> map (\text -> { at: dep.first, text }) (importText s augmenting needed dep))
        (A.fromFoldable (List.reverse h.imports))
      -- A default assignment to a local identifier is itself a scope
      -- marker. A named default class or function has a different span.
      assignment clause = case clause.names of
        [spec] -> clause.from == -2 && spec.at == clause.first + 2
        _ -> false
      -- The parser links named default declarations through a local alias.
      -- Print the modifier on the declaration itself when the symbol has
      -- a single declaration. Merged symbols still need the export clause.
      namedDefault = do
        clause <- A.find (\c -> c.from == -2 && not (assignment c)) clauses
        spec <- A.head clause.names
        case A.filter (\item -> item.name == spec.source) included of
          [_] -> Just spec.source
          _ -> Nothing
      direct item = namedDefault == Just item.name
      line item
        | direct item = "export default " <> withoutDeclare item.piece.text
        | isExported exported item && not item.assignment = "export " <> item.piece.text
        | otherwise = item.piece.text
      includedClause clause = case clause.names of
        [spec] | clause.from == -2 && namedDefault == Just spec.source -> false
        [{ source: "=" }] | clause.from == -3 -> false
        _ -> clause.from /= -4
      clauseLine clause
        | assignment clause, [spec] <- clause.names = "export default " <> spec.source <> ";"
        -- Local and forwarded lists keep the author's type modifiers
        -- even when the JavaScript emitter elides a type-only binding.
        | clause.from >= -1 = S.slice s (S.start s clause.first) (S.end s clause.last)
            <> (if S.lexeme s clause.last == ";" then "" else ";")
        | otherwise = clauseText s clause
      lists = A.filter includedClause clauses
      scoped = not (A.null lists) || A.any _.assignment included
      -- A surviving import marks a module, but cannot keep a local
      -- helper private in an ambient declaration. An export list or
      -- assignment provides both guarantees.
      public item = direct item || isExported exported item
      local item = not (public item || item.name == "@global" || CU.take 8 item.name == "@module#")
      indicator = not (A.null imports) || A.any public included
      marker = external && not scoped && (not indicator || A.any local included)
      ending = if marker then ["export {};"] else []
      -- Merge retained statements by token position. Stable ordering
      -- keeps a synthesized base directly before its derived class.
      lines = imports <> map (\item -> { at: item.at, text: line item }) included
        <> map (\clause -> { at: clause.first, text: clauseLine clause }) lists
  in case failed of
    Just item -> { issues, text: "", error: "Cannot emit declaration for '" <> item.name <> "': " <> item.piece.error <> "." }
    Nothing -> { issues, text: joinWith "\n" (map _.text (A.sortWith _.at lines) <> ending) <> "\n", error: "" }
