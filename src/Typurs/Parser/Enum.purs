module Typurs.Parser.Enum (enumDecl, module Numbers) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Tuple (Tuple(..))
import Data.Number as Number
import Data.Map as Map
import Data.String (Pattern(..), joinWith)
import Data.String.CodeUnits as CU
import Typurs.Parser.EnumConstant (EnumValue(..), initializer, literal)
import Typurs.Parser.EnumConstant (decimal, parseNumber) as Numbers
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
  ( Cursor(..), EnumEntry, Parsed, addExport, done, eat, eof, expect, failed, history, index, issueAt
  , kind, name, next, peek, problem, replaceSpan, token, unsupported
  )
import Typurs.Scanner as S
import Typurs.Literal as Literal
import Typurs.Syntax (FieldKind(..), Expr(..), Stmt(..), Type(..))

type Member =
  { at :: Int, key :: String, quoted :: String, literal :: String, numeric :: Boolean }

-- An enum binds both a type alias and an initialized, read-only value. The
-- replacement edit owns the actual JavaScript initializer and reverse mapping.
enumDecl :: Int -> Boolean -> Cursor -> Cursor -> Parsed (Array Stmt)
enumDecl scope runtime start id =
  let owner = token id
      at = index id
      exported = token start == "export"
      first = expect "{" (ownerName (Names.typeName 2431 "Enum" id))
      h = history start
      constant = case start of
        Cursor s _ _ _ _ -> S.lexeme s (at - 2) == "const"
      published = (exported || h.declarationFile) && h.namespaceDepth > 0
      -- Visibility is checked within one lexical block. Only public enum
      -- members are also visible across reopenings of the same namespace.
      localKey = Tuple scope owner
      publicKey = Tuple h.enumOwner.scope (h.namespacePath <> owner)
      lookup key = fromMaybe { values: Map.empty, implicit: false, local: Nil, exported: Nil }
        (Map.lookup key h.enumGroups)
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
        Cursor s _ _ _ _, Cons old rest | (S.lexeme s (old - 2) == "const") /= constant ->
          incompatible at (if List.null rest then incompatible old visible else visible)
        _, _ -> visible
      parsed = members scope constant owner compatible (Just 0.0) prior.values Nil
      remember (Cursor s i d keep info) =
        let group = local
              { values = if published then local.values else parsed.node.values
              , implicit = local.implicit || implicit
              , exported = if exported then Cons at local.exported else local.exported
              , local = if exported then local.local else Cons at local.local }
            locals = Map.insert localKey group info.enumGroups
            groups = if published then Map.insert publicKey (prior { values = parsed.node.values, implicit = prior.implicit || implicit }) locals else locals
        in Cursor s i d keep (info { enumGroups = groups, hasConstEnums = info.hasConstEnums || constant })
      after = remember parsed.rest
      field m =
        let ty = TEnumMember ((history start).namespacePath <> owner) m.key m.literal (if m.numeric then TNumber else TString)
        in { at: m.at, numeric: false, kind: ReadonlyKey, name: m.key, ty, optional: false }
      fields = map field parsed.node.items
      alias = Alias at owner [] { at, ty: TUnion (map _.ty fields) } false
      storage = if constant then "const-enum" else if runtime then "enum" else "ambient-enum"
      value = Var at storage owner (TObject fields) (Missing at)
      -- The namespace emitter supplies one binding for all runtime
      -- declarations of the same name. Each initializer stays in place.
      edited = case after of
        Cursor s i d true info | runtime ->
          let site = { scope, name: owner, first: index start, last: i - 1 }
              cursor = Cursor s i d true (info { enums = Cons site info.enums })
          in replaceSpan start cursor (emitEnum published owner parsed.node.items)
        _ -> after
  in if failed parsed.rest then recoverReference start owner parsed.rest
     else done [alias, value] (if exported then addExport owner edited else edited)

-- An unresolved constant might be a valid reference outside the enum.
-- Keep its location in the original lexical scope for the checker, then
-- resume after this enum so later declarations can also bind the name.
recoverReference :: Cursor -> String -> Cursor -> Parsed (Array Stmt)
recoverReference (Cursor s _ depth keep h) owner failure =
  let issue = (history failure).problem
      start = Cursor s issue.at depth keep h
      key = token start
      close c
        | eof c || token c == "{" = done [] failure
        | token c == "}" = done [Expression (Identifier issue.at key)]
            (issueAt issue.at issue.code issue.message (next c))
        | otherwise = close (next c)
  in if issue.code == 90001 && kind start == "identifier" && key /= owner &&
           not (Names.keyword key || CU.contains (Pattern "\\") key || A.elem (peek start) ["(", ".", "["])
     then close (next start)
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

members :: Int -> Boolean -> String -> Cursor -> Maybe Number -> Map.Map String EnumEntry -> List Member -> Parsed Members
members scope constant owner c auto names acc
  | failed c = invalidMembers c
  | token c == "}" = done { items: A.fromFoldable (List.reverse acc), values: names } (next c)
  | eof c = invalidMembers (expect "}" c)
  | kind c == "number" = invalidMembers (problem 2452 "An enum member cannot have a numeric name." c)
  | kind c /= "identifier" && kind c /= "string" = invalidMembers (problem 1132 "Enum member expected." c)
  | otherwise =
      let raw = token c
          quoted = kind c == "string"
          key = if quoted then Literal.unquote raw else raw
          parsed = initializer { scope, owner, current: key, values: names } auto c
          after = case parsed.node of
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
            Cons { at: index c, key, quoted: spelling, literal: literal parsed.node, numeric } acc
          rest = eat "," after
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
         else if quoted && numericName key then invalidMembers (problem 2452 "An enum member cannot have a numeric name." c)
         else if failed after then invalidMembers after
         else if eof after then invalidMembers (expect "}" after)
         else if token after /= "," && token after /= "}" then
           if token (next c) == "=" then invalidMembers (unsupported "computed enum initializers" after)
           else invalidMembers (problem 1357 "An enum member name must be followed by a ',', '=', or '}'." after)
         else case parsed.node of
           Text _ -> members scope constant owner diagnosed Nothing seen (more false)
           Numeric n -> members scope constant owner diagnosed (Just (n + 1.0)) seen (more true)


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
emitEnum :: Boolean -> String -> Array Member -> String
emitEnum published owner items =
  let assign m =
        let forward = owner <> "[" <> m.quoted <> "] = " <> m.literal
        in if m.numeric then "    " <> owner <> "[" <> forward <> "] = " <> m.quoted <> ";"
           else "    " <> forward <> ";"
      -- The namespace emitter supplies the argument once it has chosen
      -- a collision-free name for the enclosing namespace parameter.
      argument = if published then "" else owner <> " || (" <> owner <> " = {}));"
  in "(function (" <> owner <> ") {\n"
      <> joinWith "\n" (map assign items)
      <> "\n})(" <> argument
