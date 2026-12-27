module Typurs.Parser.Enum (enumDecl, module Numbers) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Data.Number as Number
import Data.Set as Set
import Data.Map as Map
import Data.String (Pattern(..), joinWith)
import Data.String.CodeUnits as CU
import Typurs.Parser.EnumConstant (EnumValue(..), initializer, literal)
import Typurs.Parser.EnumConstant (decimal, parseNumber) as Numbers
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
  ( Cursor(..), EnumEntry, Parsed, Span, addExport, done, eat, eof, expect, failed, history, index, issueAt
  , kind, name, next, peek, problem, syntaxError, token, unsupported
  )
import Typurs.Scanner as S
import Typurs.References (namespaceSites)
import Typurs.Literal as Literal
import Typurs.Pattern as Pattern
import Typurs.Syntax (Param, FieldKind(..), Expr(..), Stmt(..), Type(..))

type Runtime = { first :: Int, last :: Int, expr :: Expr }

type Member =
  { at :: Int, key :: String, quoted :: String, value :: EnumValue, numeric :: Boolean, runtime :: Maybe Runtime }

-- Only bindings established in this very statement list are safe at
-- parse time. An outer name can be shadowed by a later local declaration.
-- A type annotation can widen a const, making its initializer computed.
localValue :: Array Param -> List Stmt -> String -> String -> Maybe EnumValue
localValue params previous owner key
  | owner == key || A.elem key ["undefined", "arguments"] = Nothing
  | otherwise = find previous
  where
  find Nil
    | A.any (\p -> p.name == key && p.name /= "this") params = Just (Dynamic key)
    | key == "Infinity" = Just (Numeric Number.infinity)
    | key == "NaN" = Just (Numeric Number.nan)
    | otherwise = Nothing
  find (Cons (Destructure _ pattern _ _) rest)
    | A.any (\b -> b.name == key) (Pattern.bindings pattern) = Just (Dynamic key)
    | otherwise = find rest
  find (Cons (Var _ storage name ty value) _) | name == key =
    case storage, ty, value of
      "const", TInfer, Literal _ raw TNumber -> map Numeric (Numbers.parseNumber raw)
      "const", TInfer, Literal _ raw TString -> Just (Text (Literal.unquote raw))
      "const", TInfer, Unary _ "-" (Literal _ raw TNumber) -> map (Numeric <<< negate) (Numbers.parseNumber raw)
      "const", TNumber, _ -> Just (Dynamic key)
      "const", TString, _ -> Just (Dynamic key)
      "let", _, _ -> Just (Dynamic key)
      "var", _, _ -> Just (Dynamic key)
      _, _, _ -> Nothing
  find (Cons _ rest) = find rest

-- An enum binds both a type alias and an initialized, read-only value. The
-- replacement edit owns the actual JavaScript initializer and reverse mapping.
enumDecl :: (Cursor -> Parsed Expr) -> Array Param -> List Stmt -> Int -> Boolean -> Cursor -> Cursor -> Parsed (Array Stmt)
enumDecl parse params previous scope runtime start id =
  let owner = token id
      at = index id
      exported = token start == "export"
      first = expect "{" (ownerName (Names.typeName 2431 "Enum" id))
      h = history start
      constant = case start of
        Cursor s _ _ _ _ _ -> S.lexeme s (at - 2) == "const"
      published = (exported || h.declarationFile) && h.namespaceDepth > 0
      -- Visibility is checked within one lexical block. Only public enum
      -- members are also visible across reopenings of the same namespace.
      localKey = Tuple scope owner
      publicKey = Tuple h.cold.enumOwner.scope (h.cold.namespacePath <> owner)
      lookup key = fromMaybe { values: Map.empty, implicit: false, local: Nil, exported: Nil }
        (Map.lookup key h.cold.enumGroups)
      local = lookup localKey
      prior = if published then lookup publicKey else local
      implicit = token first /= "}" && token (next first) /= "="
      checked = if not (published && runtime) && implicit && prior.implicit then
          issueAt (index first) 2432 "In an enum with multiple declarations, only one declaration can omit an initializer for its first enum element." first
        else first
      conflict pos = issueAt pos 2395 ("Individual declarations in merged declaration '" <> owner <> "' must be all exported or all local.")
      same = if exported then local.exported else local.local
      other = if exported then local.local else local.exported
      visible
        | List.null other = checked
        | List.null same = foldl (flip conflict) (conflict at checked) other
        | otherwise = conflict at checked
      incompatible pos = issueAt pos 2567 "Enum declarations can only merge with namespace or other enum declarations."
      compatible = case start, local.local <> local.exported of
        Cursor s _ _ _ _ _, Cons old rest | (S.lexeme s (old - 2) == "const") /= constant ->
          incompatible at (if List.null rest then incompatible old visible else visible)
        _, _ -> visible
      parsed = members parse (localValue params previous owner) scope constant (not (runtime || constant)) owner compatible (Just 0.0) prior.values Nil
      remember (Cursor s i d keep f info) =
        let group = local
              { values = if published then local.values else parsed.node.values
              , implicit = local.implicit || implicit
              , exported = if exported then Cons at local.exported else local.exported
              , local = if exported then local.local else Cons at local.local }
            locals = Map.insert localKey group info.cold.enumGroups
            groups = if published then Map.insert publicKey (prior { values = parsed.node.values, implicit = prior.implicit || implicit }) locals else locals
        in Cursor s i d keep f (info { cold = info.cold { enumGroups = groups }, hasConstEnums = info.hasConstEnums || constant })
      after = remember parsed.rest
      memberType key v =
        let known = case v of
              Dynamic _ -> Nothing
              _ -> Just (literal v)
            base = case v of
              Text _ -> TString
              _ -> TNumber
        in TEnumMember (h.cold.namespacePath <> owner) key { constant, exported, literal: known } base
      field m = { at: m.at, numeric: false, kind: ReadonlyKey, name: m.key
                , ty: memberType m.key m.value, optional: false }
      namedItems = A.filter (\m -> m.at >= 0) parsed.node.items
      fields = map field namedItems
      alias = Alias at owner [] { at, ty: TUnion (map _.ty fields) } false
      storage = if constant then "const-enum" else if runtime then "enum" else "ambient-enum"
      value = Var at storage owner (TObject fields) (Missing at)
      -- Member names are in scope throughout an initializer, including in
      -- calls. Use the normal lexical reference walker so that nested
      -- parameters and object keys never become enum member accesses.
      expressions = A.mapMaybe (\m -> map (\r -> { first: r.first, expr: r.expr, key: m.key }) m.runtime) parsed.node.items
      check e = Expression (if runtime then Unary e.first ("enum-initializer:" <> owner <> ":" <> e.key) e.expr else e.expr)
      checks = map check expressions
      sites = if A.null checks then Nil else namespaceSites (Map.keys parsed.node.values) checks
      bindMember name = do
        entry <- Map.lookup name parsed.node.values
        pure (Var entry.at "ambient" name (memberType name entry.value) (Missing entry.at))
      scoped = if List.null sites then checks else
        [Block (A.mapMaybe bindMember (Set.toUnfoldable (Set.fromFoldable (map _.name sites))) <> checks)]
      edited = case after of
        Cursor s i d true false info | runtime ->
          let site = { scope, name: owner, first: index start, last: i - 1 }
              qualify ref =
                let prefix = if ref.shorthand then ref.name <> ": " else ""
                in { lo: S.start s ref.at, hi: S.end s ref.at, text: prefix <> owner <> "." <> ref.name }
              spans = emitEnum s site.first site.last published owner namedItems
          in Cursor s i d true false (info { cold = info.cold { enums = Cons site info.cold.enums }, edits = spans <> map qualify sites <> info.edits })
        _ -> after
  in if failed parsed.rest then recoverReference start owner parsed.rest
     else done ([alias, value] <> scoped) (if exported then addExport owner edited else edited)

-- An unresolved constant might be a valid reference outside the enum.
-- Keep its location in the original lexical scope for the checker, then
-- resume after this enum so later declarations can also bind the name.
recoverReference :: Cursor -> String -> Cursor -> Parsed (Array Stmt)
recoverReference (Cursor s _ depth keep f h) owner failure =
  let issue = (history failure).problem
      start = Cursor s issue.at depth keep f h
      key = token start
      close nested c
        | eof c = done [] failure
        | token c == "{" = close (nested + 1) (next c)
        | token c == "}" && nested > 0 = close (nested - 1) (next c)
        | token c == "}" = done [Expression (Identifier issue.at key)]
            (issueAt issue.at issue.code issue.message (next c))
        | otherwise = close nested (next c)
  in if issue.code == 90001 && kind start == "identifier" && key /= owner &&
           not (Names.keyword key || CU.contains (Pattern "\\") key || A.elem (peek start) ["(", ".", "["])
     then close 0 (next start)
     else done [] failure

-- The emitted binding is a JavaScript identifier in strict mode. A keyword
-- is legal as a member name, but cannot be used as the enum binding.
ownerName :: Cursor -> Cursor
ownerName id =
  let word = token id
      -- Strict-mode names were already diagnosed by typeName. Keep
      -- parsing the remaining members and unrelated declarations.
      reserved = word == "await" || Names.keyword word
  in if reserved then problem 1359 ("Identifier expected. '" <> word <> "' is a reserved word that cannot be used here.") id
     else if CU.take 1 word == "#" then problem 1003 "Identifier expected." id
     else name id

type Members = { items :: Array Member, values :: Map.Map String EnumEntry }

invalidMembers :: Cursor -> Parsed Members
invalidMembers = done { items: [], values: Map.empty }

members :: (Cursor -> Parsed Expr) -> (String -> Maybe EnumValue) -> Int -> Boolean -> Boolean -> String -> Cursor -> Maybe Number -> Map.Map String EnumEntry -> List Member -> Parsed Members
members parse binding scope constant ambient owner c auto names acc
  | failed c = invalidMembers c
  | kind c == "invalid" = members parse binding scope constant ambient owner (next c) auto names acc
  | token c == "}" = done { items: A.fromFoldable (List.reverse acc), values: names } (next c)
  | eof c = invalidMembers (expect "}" c)
  | token c == "[" =
      let key = parse (next c)
          afterKey = expect "]" key.rest
          hasInit = token afterKey == "="
          initParsed = if hasInit then Just (parse (next afterKey)) else Nothing
          afterInit = case initParsed of
            Just p -> p.rest
            Nothing -> afterKey
          diagnosed = issueAt (index c) 1164 "Computed property names are not allowed in enums." afterInit
          nextAcc = case initParsed of
            Just p ->
              let rt = { first: index (next afterKey), last: index p.rest - 1, expr: p.node }
              in Cons { at: -1, key: "", quoted: "", value: Dynamic "", numeric: true, runtime: Just rt } acc
            Nothing -> acc
      in if failed diagnosed then invalidMembers diagnosed
         else if token diagnosed /= "," && token diagnosed /= "}" then
           invalidMembers (if eof diagnosed then expect "}" diagnosed else problem 1357 "An enum member name must be followed by a ',', '=', or '}'." diagnosed)
         else members parse binding scope constant ambient owner (eat "," diagnosed) auto names nextAcc
  | token c == "@" =
      done { items: A.fromFoldable (List.reverse acc), values: names } (syntaxError 1132 "Enum member expected." c)
  | kind c /= "identifier" && kind c /= "string" && kind c /= "number" = invalidMembers (problem 1132 "Enum member expected." c)
  | otherwise =
      let raw = token c
          quoted = kind c == "string"
          key = if quoted then Literal.unquote raw else raw
          folded = initializer ambient { binding, scope, owner, current: key, values: names } auto c
          code = (history folded.rest).problem.code
          incomplete = if failed folded.rest then A.elem code [90001, 1005, 1109, 18033]
                       else not (A.elem (token folded.rest) [",", "}"])
          dynamic = case folded.node of
            Dynamic _ -> true
            _ -> false
          runtime = if peek c == "=" && (incomplete || dynamic) then
              let start = next (next c)
                  result = parse start
                  extended = code == 0 && index result.rest > index folded.rest
              in if not (failed result.rest) && (dynamic || computed result.node || extended || code == 18033) then
                   Just { first: index start, last: index result.rest - 1, expr: result.node, rest: result.rest }
                 else Nothing
            else Nothing
          parsed = case runtime of
            Just expr ->
              -- A provisional property read may fold after imported enum
              -- bindings are linked. The first pass still parses the file.
              let resumed = case expr.rest of
                    Cursor s i d keep f h | scope == 0 && code == 90001
                      , A.elem (S.lexeme s ((history folded.rest).problem.at + 1)) [".", "["] ->
                        Cursor s i d keep f (h { cold = h.cold { retryEnums = true } })
                    other -> other
              in done (Dynamic "") resumed
            Nothing | code == 1061 -> done (Dynamic "void 0") (issueAt (index c) 1061 "Enum member must have initializer." (next c))
            Nothing -> folded
          after = case parsed.node of
            Dynamic _ | constant && peek c == "=" ->
              issueAt (index c + 2) 2474 "const enum member initializers must be constant expressions." parsed.rest
            Dynamic _ | ambient && peek c == "=" ->
              issueAt (index c + 2) 1066 "In ambient enum declarations member initializer must be constant expression." parsed.rest
            _ | constant && failed parsed.rest, token (next c) == "="
              , (history parsed.rest).problem.code == 18033 || ((history parsed.rest).problem.code == 90001 && invocation parsed.rest) ->
                problem 2474 "const enum member initializers must be constant expressions." (next (next c))
            Numeric n | constant && not (failed parsed.rest) && not (Number.isFinite n) ->
              let pos = index c + 2
              in if Number.isNaN n then issueAt pos 2478 "'const' enum member initializer was evaluated to disallowed value 'NaN'." parsed.rest
                 else issueAt pos 2477 "'const' enum member initializer was evaluated to a non-finite value." parsed.rest
            _ -> parsed.rest
          spelling = Literal.synthesized key
          more numeric =
            let expression e = { first: e.first, last: e.last, expr: e.expr }
            in Cons { at: index c, key, quoted: spelling, value: parsed.node, numeric, runtime: map expression runtime } acc
          rest = if kind c == "number" || quoted && numericName key then
                   issueAt (index c) 2452 "An enum member cannot have a numeric name." (eat "," after)
                 else eat "," after
          duplicate pos = issueAt pos 2300 ("Duplicate identifier '" <> key <> "'.")
          previous = Map.lookup key names
          diagnosed = case previous of
            Just prev -> duplicate (index c) (if prev.duplicate then rest else duplicate prev.at rest)
            Nothing -> rest
          entry = case previous of
            Just prev -> prev { duplicate = true }
            Nothing -> { at: index c, value: parsed.node, duplicate: false }
          seen = Map.insert key entry names
      in if not quoted && CU.take 1 key == "#" then
           invalidMembers (problem 18024 "An enum member cannot be named with a private identifier." c)
         else if failed after then invalidMembers after
         else if eof after then invalidMembers (expect "}" after)
         else if token after /= "," && token after /= "}" then
           -- Resume a malformed comma-separated list at the next member.
           -- An initializer can instead end in an unsupported operator.
           let starts = A.elem (kind after) ["identifier", "string", "number"]
               report = syntaxError 1357 "An enum member name must be followed by a ',', '=', or '}'." after
               resume = if starts then report else next report
           in if peek c == "=" && not (A.elem (token after) [";", ":"] || starts && not (A.elem (token after) ["as", "satisfies", "in", "instanceof"]))
              then invalidMembers (unsupported "computed enum initializers" after)
              else members parse binding scope constant ambient owner resume auto names acc
         else case parsed.node of
           Text _ -> members parse binding scope constant ambient owner diagnosed Nothing seen (more false)
           Dynamic _ -> members parse binding scope constant ambient owner diagnosed Nothing seen (more true)
           Numeric n -> members parse binding scope constant ambient owner diagnosed (Just (n + 1.0)) seen (more true)


-- A bare identifier may still fold to a constant after linking. Keep
-- that recovery separate from expressions requiring runtime evaluation.
computed :: Expr -> Boolean
computed = case _ of
  Literal _ _ TBigInt -> true
  Call _ _ _ _ -> true
  Member _ _ _ -> true
  Index _ _ _ -> true
  New _ _ _ _ -> true
  ObjectLit _ _ -> true
  ArrayLit _ _ -> true
  Optional x -> computed x
  Chain _ _ x -> computed x
  Cast _ x _ -> computed x
  Satisfies _ x _ -> computed x
  Instantiation _ x _ -> computed x
  Unary _ op x -> case op of
    "+" -> nonNumeric x || computed x
    "-" -> nonNumeric x || computed x
    "~" -> nonNumeric x || computed x
    _ -> true
  Binary _ _ _ a b -> computed a || computed b
  Conditional _ _ _ _ -> true
  _ -> false
  where
  nonNumeric = case _ of
    Literal _ _ TNumber -> false
    Literal _ _ _ -> true
    Template _ _ -> true
    _ -> false

-- A failed reference may denote an imported enum. Only a call is
-- unambiguously nonconstant before linking the enclosing file.
invocation :: Cursor -> Boolean
invocation c
  | peek c == "(" = true
  | peek c == "." && kind (next (next c)) == "identifier" = invocation (next (next c))
  | otherwise = false

numericName :: String -> Boolean
numericName key = case Number.fromString key of
  Just n -> Numbers.decimal n == key
  Nothing -> false

-- Numeric members receive both mappings, including last-writer-wins for
-- repeated values. Strings receive only the forward mapping.
-- Split the replacement around each runtime expression. Its original
-- source is retained exactly once, with type erasures, namespace edits
-- and const-enum substitutions still applied at their own positions.
emitEnum :: S.Stream -> Int -> Int -> Boolean -> String -> Array Member -> List Span
emitEnum s start end published owner items =
  let add state m =
        let forward = owner <> "[" <> m.quoted <> "] = "
            prefix = if m.numeric then owner <> "[" <> forward else forward
            suffix = if m.numeric then "] = " <> m.quoted <> ";" else ";"
            head = Cons ("\n    " <> prefix) state.parts
        in case m.runtime of
          Nothing -> state { parts = Cons (literal m.value <> suffix) head }
          Just expr ->
            let span = { lo: state.lo, hi: S.start s expr.first, text: render head }
            in { lo: S.end s expr.last, parts: Cons suffix Nil, spans: Cons span state.spans }
      render parts = joinWith "" (A.fromFoldable (List.reverse parts))
      initial = { lo: S.start s start, parts: Cons ("(function (" <> owner <> ") {") Nil, spans: Nil }
      final = foldl add initial items
      argument = if published then "" else owner <> " || (" <> owner <> " = {}));"
      close = { lo: final.lo, hi: S.end s end, text: render final.parts <> "\n})(" <> argument }
  in Cons close final.spans
