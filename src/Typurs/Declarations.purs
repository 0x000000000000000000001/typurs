module Typurs.Declarations (declarations, declarationsFor) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..), joinWith, split)
import Data.String.CodeUnits as CU
import Typurs.Checker (Binding)
import Typurs.Check.Web as Web
import Typurs.Check.Defaults as Defaults
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Library as Library
import Typurs.Check.Standard as Standard
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Types (enumName, fieldNamed, inferred, inferences, isClassKey, isCall, substitute)
import Typurs.Exports (clauseText)
import Typurs.Parser.Cursor (Cursor, Dependency, Namespace(..), Span, history)
import Typurs.Scanner as S
import Typurs.Parser.Modules (resolutionMode)
import Typurs.Pattern as Pattern
import Typurs.Syntax (FieldKind(..), TypeParam, ClassDecl, ClassMember, Param, Stmt(..), Type(..))

type Result = { text :: String, error :: String }

-- Track referenced names while printing. This retains private types needed
-- by public signatures without leaking unrelated implementation details.
type Piece = { text :: String, refs :: Array String, error :: String }
type Item = { name :: String, piece :: Piece }

plain :: String -> Piece
plain text = { text, refs: [], error: "" }

reject :: String -> Piece
reject reason = { text: "", refs: [], error: reason }

wrap :: String -> String -> Piece -> Piece
wrap before after p = p { text = before <> p.text <> after }

combine :: String -> Array Piece -> Piece
combine delimiter parts =
  let bad = A.find (\p -> p.error /= "") parts
  in { text: joinWith delimiter (map _.text parts)
     , refs: A.concatMap _.refs parts
     , error: case bad of
         Nothing -> ""
         Just p -> p.error
     }

parameters :: Array String -> Array TypeParam -> Piece
parameters outer ps =
  let bound = map _.name ps <> outer
      clause prefix t = case t of
        TInfer -> plain ""
        _ -> wrap prefix "" (typeText bound t)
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
     else { text, refs: [root], error: "" }

-- A non-identifier property can come from an inferred object literal. Emit
-- its string spelling, without turning a quote into a declaration delimiter.
property :: String -> Piece
property name =
  let scanned = S.scan name
  in if S.count scanned == 1 && S.kind scanned 0 == "identifier" && S.lexeme scanned 0 == name
        && CU.take 1 name /= "#" then plain name
     else if CU.contains (Pattern "\\") name then reject "escaped inferred property name"
     else plain (show name)

signature :: Array String -> Array TypeParam -> Array Param -> Piece
signature bound names params =
  let param p = wrap ((if p.rest then "..." else "") <> p.name <> optional p.optional <> ": ") "" (typeText (map _.name names <> bound) p.ty)
  in combine "" [parameters bound names, wrap "(" ")" (combine ", " (map param params))]

typeText :: Array String -> Type -> Piece
typeText bound ty =
  let render = typeText bound
      member prefix names ps result = combine ""
        [ prefix, signature bound names ps, plain ": ", typeText (map _.name ps <> map _.name names <> bound) result, plain ";" ]
      keyName f
        | not f.numeric = property f.name
        | CU.take 1 f.name == "-" = plain ("[" <> f.name <> "]")
        | otherwise = plain f.name
      field f = case f.kind, f.ty of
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
        MethodKey, TFunction names ps result -> member (wrap "" (optional f.optional) (keyName f)) names ps result
        ReadonlyKey, _ -> combine ""
          [ plain "readonly ", keyName f, plain (optional f.optional <> ": "), render f.ty, plain ";" ]
        IndexKey ro key, _ -> combine ""
          [ plain ((if ro then "readonly [" else "[") <> f.name <> ": "), render key, plain "]: ", render f.ty, plain ";" ]
        _, _ -> combine ""
          [ keyName f, plain (optional f.optional <> ": "), render f.ty, plain ";" ]
  in case ty of
    TInfer -> reject "a required type could not be inferred"
    TAny -> plain "any"
    TUnknown -> plain "unknown"
    TNever -> plain "never"
    TVoid -> plain "void"
    TString -> plain "string"
    TNonPrimitive -> plain "object"
    TSymbol -> plain "symbol"
    TUnique _ _ -> plain "unique symbol"
    TTemplate head ps -> combine "" (A.cons (plain head) (map (\p -> wrap "" p.tail (render p.ty)) ps))
    TNumber -> plain "number"
    TBoolean -> plain "boolean"
    TNull -> plain "null"
    TUndefined -> plain "undefined"
    TLiteral literal _ -> plain literal
    TEnumMember owner key _ _ ->
      let prop = property key
      in if prop.text == key then reference bound owner (owner <> "." <> key)
         else combine "" [reference bound owner ("(typeof " <> owner <> ")["), prop, plain "]"]
    TNamed _ name args ->
      let base = reference bound name name
      in if A.null args then base
         else combine "" [base, wrap "<" ">" (combine ", " (map (render <<< _.ty) args))]
    TInstantiation v args -> combine "" [render v, wrap "<" ">" (combine ", " (map (render <<< _.ty) args))]
    TQuery _ root path -> reference bound root ("typeof " <> joinWith "." (A.cons root path))
    TConditional _ t constraint yes no ->
      let names = map _.name (inferences constraint)
      in wrap "(" ")" (combine "" [render t, plain " extends ", render constraint, plain " ? ",
           typeText (names <> bound) yes, plain " : ", render no])
    TInference _ name TInfer -> plain ("infer " <> name)
    TInference _ name constraint -> wrap ("infer " <> name <> " extends ") "" (render constraint)
    TMapped m ->
      let inner = typeText (A.cons m.name bound)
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
        _ -> wrap (subject <> " is ") "" (typeText (A.cons "this" bound) target)
    TKeyOf base -> wrap "keyof " "" (render base)
    TIndexed _ base key -> combine "" [wrap "(" ")" (render base), wrap "[" "]" (render key)]
    TSlot _ name opt spread t ->
      let label = if name == "" then "" else name <> optional opt <> ": "
      in wrap ((if spread then "..." else "") <> label) (if name == "" then optional opt else "") (render t)
    TTuple ro xs -> wrap (if ro then "readonly [" else "[") "]" (combine ", " (map render xs))
    TReadonlyArray t -> wrap "ReadonlyArray<" ">" (render t)
    TArray element -> wrap "(" ")[]" (render element)
    TUnion [] -> plain "never"
    TUnion ts -> wrap "(" ")" (combine " | " (map render ts))
    TIntersection [] -> reject "empty intersection"
    TIntersection ts -> wrap "(" ")" (combine " & " (map render ts))
    TObject fs -> case map _.ty (A.find isClassKey fs), enumName fs of
      Just (TFunction _ _ (TNamed _ name _)), _ -> reference bound name ("typeof " <> name)
      Just _, _ -> reject "a constructor signature has no named class"
      _, Just name -> reference bound name ("typeof " <> name)
      _, _ -> wrap "{ " " }" (combine " " (map field fs))
    TFunction names ps ret -> wrap "(" ")" (combine " => "
      [signature bound names ps, typeText (map _.name ps <> map _.name names <> bound) ret])

functionText :: String -> Type -> Piece
functionText name ty = case ty of
  TFunction names ps ret ->
    wrap ("declare function " <> name) ";" (combine ": " [signature [] names ps, typeText (map _.name ps <> map _.name names) ret])
  TObject fields | Just call <- A.find isCall fields -> functionText name call.ty
  _ -> reject "missing function signature"

enumText :: String -> Type -> Piece
enumText name ty = case ty of
  TUnion members ->
    let field = case _ of
          TEnumMember _ key raw _ -> wrap "" (" = " <> raw) (property key)
          _ -> reject "invalid enum member"
    in wrap ("declare enum " <> name <> " { ") " }" (combine ", " (map field members))
  _ -> reject "invalid enum declaration"

classText :: S.Stream -> Map.Map String Type -> Map.Map String Type -> ClassDecl -> Piece
classText s instances values c =
  let header = wrap ((if c.abstract then "declare abstract class " else "declare class ") <> c.name) "" (parameters [] c.params)
      bound = map _.name c.params
      parent = case c.parent of
        TInfer -> plain ""
        base -> wrap " extends " "" (typeText bound base)
      contracts = if A.null c.implements then plain ""
                  else wrap " implements " "" (combine ", " (map (typeText bound) c.implements))
      -- The checker exposes instance members on the type binding and
      -- static members on the constructor binding. Keep declaration order.
      lookupField m fields = if inferred m.computed then fieldNamed m.name fields
                             else A.find (\f -> f.at == m.at) fields
      checked m | not (inferred m.indexKey) = m
      checked m =
        case Map.lookup c.name (if m.isStatic then values else instances) of
          Just (TObject fields) -> case lookupField m fields of
            Just f | m.accessor == "get" -> m { ty = TFunction [] [] f.ty }
            Just _ | m.accessor == "set" -> m
            Just f -> m { ty = f.ty }
            Nothing -> m
          _ -> m
      parts = A.partition (\m -> m.access == "private-id") c.members
      brand = if A.null parts.yes then [] else [plain "    #private;"]
      body = combine "\n" (brand <> map (classMember s bound <<< checked) parts.no)
  in combine "" [header, parent, contracts, wrap " {\n" "\n}" body]

classMember :: S.Stream -> Array String -> ClassMember -> Piece
classMember s bound m =
  let visibility = if m.access == "public" then "" else m.access <> " "
      modifier = if m.accessor /= "" then m.accessor <> " " else if m.readonly then "readonly " else ""
      common = "    " <> visibility <> (if m.isStatic then "static " else "") <> (if m.abstract then "abstract " else "")
      key = case m.computed of
        TQuery _ root path -> reference bound root ("[" <> joinWith "." (A.cons root path) <> "]")
        TLiteral raw _ -> plain ("[" <> raw <> "]")
        _ -> plain (S.lexeme s m.at)
      prefix = wrap (common <> modifier) (optional m.optional) key
  in case m.ty of
    _ | not (inferred m.indexKey) ->
      combine "" [plain (common <> modifier <> "[" <> m.name <> ": "), typeText bound m.indexKey, plain "]: ", typeText bound m.ty, plain ";"]
    _ | m.access == "private" && m.name /= "constructor" -> wrap common ";" key
    TFunction names ps ret | m.method ->
      let args = signature bound names ps
          result = if m.accessor == "set" || m.name == "constructor" && not m.isStatic then args
                   else combine ": " [args, typeText (map _.name names <> bound) ret]
      in combine "" [prefix, wrap "" ";" result]
    _ -> combine "" [prefix, wrap ": " ";" (typeText bound m.ty)]

-- Whole erased aliases preserve the source spelling of readonly/optional
-- properties, method signatures and heritage clauses. The AST supplies edges.
aliasText :: S.Stream -> Map.Map Int Span -> Int -> Array TypeParam -> Type -> Piece
aliasText s spans at params ty =
  let start = if S.lexeme s (at - 2) == "declare" then at - 2 else at - 1
      lo = case S.lexeme s (start - 1) of
        "export" -> start - 1
        "default" -> start - 2
        _ -> start
      rendered = combine "" [parameters [] params, typeText (map _.name params) ty]
  in case Map.lookup (S.start s lo) spans of
    Just span -> rendered { text = S.slice s (S.start s (at - 1)) span.hi }
    Nothing -> reject "missing type declaration source range"

describe :: S.Stream -> Map.Map Int Span -> Map.Map String Type -> Map.Map String Type -> Stmt -> Maybe Item
describe s spans instances types stmt =
  let inferred name = fromMaybe TInfer (Map.lookup name types)
      item name piece = Just {name, piece}
  in case stmt of
    Alias at name params ty _ ->
      item name (if S.lexeme s (at - 1) == "enum" then enumText name ty else aliasText s spans at params ty)
    Class cls -> item cls.name (classText s instances types cls)
    Function _ name names ps result _ _ ->
      let ty = case result of
            TInfer -> inferred name
            _ | A.any Defaults.defaulted ps -> inferred name
            _ -> TFunction names ps result
      in item name (functionText name ty)
    Var at storage name annotation _ ->
      let word = if CU.take 7 storage == "ambient" then S.lexeme s (at - 1) else storage
          ty = case annotation of
            TInfer -> inferred name
            _ -> annotation
      in case word of
        "enum" -> Nothing
        "function" -> item name (functionText name ty)
        _ -> item name (wrap ("declare " <> word <> " " <> name <> ": ") ";" (typeText [] ty))
    _ -> Nothing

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

importText :: S.Stream -> Set.Set String -> Dependency -> Maybe String
importText s needed dep =
  let names = A.filter (\n -> Set.member n.local needed) dep.names
      attributed = resolutionMode s dep.at /= ""
      spec n = (if n.typeOnly && not attributed then "type " else "") <> n.source <>
        (if n.source == n.local then "" else " as " <> n.local)
      path = if attributed then S.slice s (S.start s dep.at) (S.end s dep.last) else S.lexeme s dep.at <> ";"
  in if dep.forward then Nothing
     else if dep.bare then Just ("import " <> path)
     else if A.null names then Nothing
     else if S.lexeme s (dep.at - 1) == "(" then Just (S.slice s (S.start s dep.first) (S.end s dep.last))
     else case A.find (\n -> n.source == "*") names of
       Just item ->
         let prefix = if item.typeOnly then "type " else ""
             defaultName = case A.find _.defaultImport names of
               Just d -> d.local <> ", "
               _ -> ""
         in Just ("import " <> prefix <> defaultName <> "* as " <> item.local <> " from " <> path)
       Nothing -> Just ((if attributed then "import type { " else "import { ") <> joinWith ", " (map spec names) <> " } from " <> path)

hasModuleMarker :: S.Stream -> Int -> Boolean
hasModuleMarker s i
  | i >= S.count s = false
  | S.lexeme s i == "export" && S.lexeme s (i + 1) == "{" = true
  | otherwise = hasModuleMarker s (i + 1)

declarations :: S.Stream -> Cursor -> Array Stmt -> Array Binding -> Result
declarations = declarationsFor false Map.empty

-- The checker qualifies namespace-local aliases when they escape their
-- block. A public type has a spellable name in the surrounding module.
describeBlock :: S.Stream -> Map.Map Int Span -> Array Binding -> Array Stmt -> Array Item
describeBlock s spans bindings body =
  let restore table b = case b.ty of
        TNamed _ hidden [] | b.typeOnly && CU.take 10 hidden == "#namespace" && CU.take 1 b.name /= "#" ->
          Map.insert hidden (TNamed (-1) b.name []) table
        _ -> table
      names = foldl restore Map.empty bindings
      collect only m b = if b.typeOnly == only then Map.insert b.name (substitute names b.ty) m else m
      types = foldl (collect false) Map.empty bindings
      instances = foldl (collect true) Map.empty bindings
      one = describe s spans instances types
      all = case _ of
        Destructure storage pattern _ value ->
          A.mapMaybe (\b -> one (Var b.at storage b.name TInfer value)) (Pattern.bindings pattern)
        stmt -> A.fromFoldable (one stmt)
  in A.concatMap all body

-- Ambient source can be reused verbatim. Runtime blocks require a fresh
-- declaration body with inferred signatures and no executable statements.
-- Retain referenced private types under an explicit export list so an
-- unexported helper cannot become public through ambient default exports.
namespaceItems :: S.Stream -> Map.Map Int Span -> Map.Map Int (Array Binding) ->
  Set.Set String -> List Namespace -> Array Item
namespaceItems s spans snapshots visible spaces =
  let entries = A.fromFoldable (List.reverse spaces)
      include table (Namespace n) = Map.insertWith Set.union n.name (Set.fromFoldable n.exports) table
      groups = foldl include Map.empty entries
      ambient n =
        let start = if n.name == "@global" then n.at else n.at - 1
            text = "declare " <> S.slice s (S.start s start) (S.end s n.last)
            candidate i = Set.member (S.lexeme s i) visible && S.lexeme s (i - 1) /= "."
            refs = map (S.lexeme s) (A.filter candidate (A.range (n.at + 2) n.last))
        in { text, refs, error: "" }
      render (Namespace n) | n.ambient = { name: n.name, piece: ambient n }
      render (Namespace n) =
        let bindings = fromMaybe [] (Map.lookup n.at snapshots)
            ordinary = describeBlock s spans bindings n.body
            locals = Set.fromFoldable (map _.name ordinary <> map (\(Namespace child) -> child.name) (A.fromFoldable n.children))
            nested = namespaceItems s spans snapshots (Set.union locals visible) n.children
            items = ordinary <> nested
            exported = Set.fromFoldable n.exports
            names = Set.union locals (fromMaybe Set.empty (Map.lookup n.name groups))
            needed = reachable items n.exports
            inside item =
              let content = item.piece
                  text = if CU.take 8 content.text == "declare " then CU.drop 8 content.text else content.text
                  prefix = if Set.member item.name exported then "export " else ""
              in content { text = prefix <> text, refs = A.filter (\r -> not (Set.member r names)) content.refs }
            retained = A.filter (\item -> Set.member item.name needed) items
            private = A.any (\item -> not (Set.member item.name exported)) retained
            members = map inside retained <> (if private then [plain "export {};"] else [])
            piece = wrap ("declare namespace " <> n.name <> " {\n") "\n}" (combine "\n" members)
        in { name: n.name, piece }
  in map render entries

declarationsFor :: Boolean -> Map.Map Int (Array Binding) -> S.Stream -> Cursor -> Array Stmt -> Array Binding -> Result
declarationsFor forceModule snapshots s cursor statements bindings =
  let h = history cursor
      exported = Set.fromFoldable h.exports
      clauses = A.fromFoldable (List.reverse h.clauses)
      roots = foldl (\acc clause -> if clause.from >= 0 then acc else foldl (\rest spec -> Cons spec.source rest) acc clause.names) h.exports clauses
      external = forceModule || not (A.null clauses) || not (Set.isEmpty exported) || not (List.null h.imports) || hasModuleMarker s 0
      spans = foldl (\m e -> Map.insert e.lo e m) Map.empty h.edits
      ordinary = describeBlock s spans bindings statements
      imported = A.concatMap (\d -> map _.local d.names) (A.fromFoldable h.imports)
      spaceDecls = A.fromFoldable (List.reverse h.namespaces)
      visible = if A.null spaceDecls then Set.empty else
        Set.fromFoldable (imported <> map _.name ordinary <> map (\(Namespace n) -> n.name) spaceDecls)
      spaces = namespaceItems s spans snapshots visible h.namespaces
      items = ordinary <> spaces
      needed = if external then reachable items (Cons "@global" roots) else Set.fromFoldable (map _.name items)
      included = A.filter (\item -> Set.member item.name needed) items
      available = Set.fromFoldable (Iterators.names <> ["Symbol", "SymbolConstructor", "Array", "ReadonlyArray", "Record", "ReturnType", "InstanceType", "Partial", "Required", "Pick", "Omit"
        , "Readonly", "Exclude", "Extract", "NonNullable", "Uppercase", "Lowercase", "Capitalize", "Uncapitalize"
        , "Promise", "PromiseLike", "Awaited", "PromiseConstructor"] <> Web.names <> Standard.names <> TypedArrays.names <> ["fetch"] <> imported <> map _.name items)
      validate item =
        if item.piece.error /= "" then item
        else case A.find (\n -> not (Set.member n available || Library.owner n)) item.piece.refs of
          Just n -> item { piece = reject ("type '" <> n <> "' is not visible at module scope") }
          Nothing -> item
      failed = A.find (\item -> item.piece.error /= "") (map validate included)
      imports = A.mapMaybe (importText s needed) (A.fromFoldable (List.reverse h.imports))
      line item = (if Set.member item.name exported then "export " else "") <> item.piece.text
      clauseLine clause = if clause.from >= 0 && resolutionMode s clause.from /= ""
                          then S.slice s (S.start s clause.first) (S.end s clause.last)
                          else clauseText s clause
      ending = if external && not (A.any (\c -> c.from == -3) clauses) then ["export {};"] else []
  in case failed of
    Just item -> { text: "", error: "Cannot emit declaration for '" <> item.name <> "': " <> item.piece.error <> "." }
    Nothing -> { text: joinWith "\n" (imports <> map line included <> map clauseLine (A.filter (\c -> c.from /= -4) clauses) <> ending) <> "\n", error: "" }
