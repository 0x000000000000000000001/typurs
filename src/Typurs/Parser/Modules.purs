module Typurs.Parser.Modules (importDecl, recoverModuleExpression, typePhase, deferError, namespaceDecl, globalExport, exportAssignment, exportList, defaultClause, internalName, specifierText, resolutionMode, hasAttributes, modulePath, attributes) where

import Prelude
import Data.Array as A
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..), fromMaybe)
import Data.List (List(..))
import Data.Foldable (foldl)
import Typurs.ExportNames as Exposed
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
import Typurs.Parser.Types (fields, propertyName, qualifiedName)
import Typurs.Scanner as S
import Typurs.Literal (unquote)
import Typurs.Syntax (Expr(..), FieldKind(..), Stmt(..), Type(..))

-- Check the local name, never the imported property or a named re-export.
-- TS accepts eval and arguments here, unlike variable declarations.
importBinding :: Cursor -> Cursor
importBinding c
  | token c == "await" && (history c).namespaceDepth == 0 && not (history c).declarationFile =
      name (issue 1262 "Identifier expected. 'await' is a reserved word at the top-level of a module." c)
  | otherwise = Names.reference c

-- Both phase modifiers are contextual. The default binding in
-- `import type from "x"` is named type, but the one in
-- `import type from from "x"` is named from and is type-only.
typePhase :: S.Stream -> Int -> Boolean
typePhase s pos = S.lexeme s pos == "type" && case S.lexeme s (pos + 1) of
  "from" -> A.elem (S.lexeme s (pos + 2)) ["from", "="]
  "*" -> true
  "{" -> true
  _ -> S.kind s (pos + 1) == "identifier"

deferPhase :: Cursor -> Boolean
deferPhase c = token c == "defer" && case peek c of
  "from" -> S.kind (stream c) (index c + 2) /= "string"
  "," -> false
  "=" -> false
  _ -> true

deferError :: Int -> Cursor -> Cursor
deferError at = issueAt at 18060 "Deferred imports are only supported when the '--module' flag is set to 'esnext' or 'preserve'."

-- A misplaced namespace import after a default binding is parsed as
-- multiplication. The right operand ends before the namespace name.
-- Report the next statement boundary without publishing a partial import.
recoverModuleExpression :: Cursor -> Cursor -> Cursor
recoverModuleExpression start broken
  | token start == "*" && kind (next start) == "identifier" =
      let name = next (next start)
          after = next name
          checked = recoverAt (index name) 1005 "';' expected." broken
      in if lineBreak name || not (A.elem (kind name) ["identifier", "string"]) then broken
         else if kind name == "identifier" && kind after == "identifier" && not (lineBreak after)
              then recoverAt (index after) 1434 "Unexpected keyword or identifier." checked
         else checked
  | otherwise = broken

-- An explicit type import disappears in JavaScript, but still contributes a
-- module edge to the checker. A bare side-effect import always survives.
importDecl :: Cursor -> Parsed Stmt
importDecl start | token start == "import" && peek start == "," =
  let invalid = syntaxError 1128 "Declaration or statement expected."
      open = next (invalid (next (invalid start)))
      clause = separated "}" (specifier ImportName false) (expect "{" open)
      keyword = clause.rest
      after = if token keyword == "from" && kind (next keyword) == "string" then
                semi (next (next (syntaxError 1434 "Unexpected keyword or identifier." keyword)))
              else keyword
  in done (Block []) after
importDecl start | token start == "import" && peek start == "import" =
  done (Block []) (problem 1109 "Expression expected." (next start))
importDecl start =
  let exported = token start == "export"
      modifier = eat "export" start
      declared = token modifier == "declare"
      c = next (eat "declare" modifier)
      only = typePhase (stream c) (index c)
      deferred = deferPhase c
      head = if only || deferred then next c else c
      bare = kind head == "string"
      namespace local = { at: index local, source: "*", local: token local, typeOnly: only, defaultImport: false }
      named a
        | token a == "from" && kind (next a) == "string" =
            done [] (syntaxError 1005 "'{' expected." a)
        | token a == "*" =
            let id = expect "as" (next a)
                -- Recover a missing 'as' using the identifier as the
                -- namespace binding, then check the next delimiter.
                recovery
                  | failed id && kind id == "identifier" && peek id /= "from" =
                      let missing = recoverAt (index id + 1) 1005 "'from' expected." id
                          end = next (next id)
                      in if kind (next id) == "identifier" && token end == "from" && not (lineBreak end)
                         then recoverAt (index end) 1005 "';' expected." missing else missing
                  | otherwise = importBinding id
            in done [namespace id] recovery
        | otherwise = separated "}" (specifier ImportName only) (expect "{" a)
      requireImport = not deferred && kind head == "identifier" && peek head == "="
      names
        | bare = done [] (if deferred then erase c head else head)
        | requireImport && token (next (next head)) == "require" =
            done [(namespace head) { source = "=" }] (expect "(" (next (next (importBinding head))))
        | requireImport = done [] head
        | kind head == "identifier" =
            let first = { at: index head, source: "default", local: token head, typeOnly: only, defaultImport: true }
                afterName = importBinding head
                more = if token afterName == "," then named (next afterName) else done [] afterName
            in done (A.cons first more.node) more.rest
        | otherwise = named head
      path
        | bare || requireImport = names.rest
        | token names.rest == "," && peek names.rest == "from", kind (next (next names.rest)) == "string" =
            syntaxError 1005 "';' expected." (next (next (syntaxError 1005 "'from' expected." names.rest)))
        | otherwise =
            let assignment = not deferred && kind head == "identifier" && not (A.elem (peek head) [",", "from"])
                expected = expect (if assignment then "=" else "from") names.rest
            in if failed expected then recoverModuleExpression names.rest expected else expected
      after = if requireImport && kind path == "string" then semi (expect ")" (next path)) else pathEnd false only path
      dep = { at: index path, path: propertyName path, names: names.node
            , first: index start, last: index after - 1, bare, forward: false }
      publish = { at: index head, source: token head, local: token head, typeOnly: only, defaultImport: false }
      clause = { first: dep.first, last: dep.last, names: [publish], from: -4 }
      grammar
        | only && peek head == "," = issueAt (index c) 1363 "A type-only import can specify a default import or named bindings, but not both." after
        | not deferred || bare = after
        | kind head == "identifier" = issueAt (index c) 18058 "Default imports are not allowed in a deferred import." after
        | token head == "{" = issueAt (index c) 18059 "Named imports are not allowed in a deferred import." after
        | not (history c).cfg.allowDefer = deferError (index c) after
        | otherwise = after
      -- Invalid import modifiers are grammar errors. The local bindings
      -- still participate in module resolution, but are never re-exported.
      report
        | declared = issueAt (index modifier) 1079 "A 'declare' modifier cannot be used with an import declaration."
        | exported && not requireImport = issueAt (index start) 1191 "An import declaration cannot have modifiers."
        | otherwise = identity
      rest
        | declared && bare = report (erase start grammar)
        | otherwise = report (if exported && requireImport then addClause clause grammar else grammar)
  in if requireImport && token (next (next head)) /= "require" then
       let rhs = next (importBinding head)
           source = qualifiedName (token rhs) (name rhs)
           end = semi source.rest
           alias = ImportAlias { first: index start, last: index end - 1, at: index head
                               , name: token head, root: token rhs, target: source.node, exported }
           mark (Cursor s i d keep f h) = Cursor s i d keep f (h { hasAliases = true })
           edit = if (history start).declarationFile then erase start end else mark end
           checked = if only then issueAt (index start) 1392 "An import alias cannot use 'import type'" edit else edit
       in done alias (report (if exported then addExport (token head) checked else checked))
     else if (history start).namespaceDepth > 0 && not (history start).declarationFile then
       let save (Cursor s i d keep f h) = Cursor s i d keep f (h { cold = h.cold { invalidImports = Cons dep h.cold.invalidImports } })
           recovered = if bare then rest else save rest
       in done (Block []) (issueAt (index path) 1147 "Import declarations in a namespace cannot reference a module." (erase start recovered))
     else done (Block []) (addImport dep rest)

-- Runtime and ambient namespace bodies have distinct export rules.
-- Parse its exports in a new lexical scope. Dependencies and diagnostics
-- still belong to the enclosing file, including inline import() types.
namespaceDecl :: (Cursor -> Parsed (Array Stmt)) -> Cursor -> Cursor -> Parsed Stmt
namespaceDecl parseBody start id =
  let quoted = kind id == "string"
      ambient = (history id).declarationFile
      legacy = not quoted && S.lexeme (stream id) (index id - 1) == "module"
      parts keys c =
        let checked = if legacy then issue 1540 "A 'namespace' declaration should not be declared using the 'module' keyword. Please use the 'namespace' keyword instead." c else c
        in if not (failed c) && peek c == "." then
             let validated = if quoted || ambient then next checked else Names.binding checked
             in parts (Cons c keys) (next validated)
           else { keys, final: checked }
      initial =
        if (history start).declarationFile && (history id).namespaceDepth == 0 && A.elem (token start) ["module", "namespace"]
        then issueAt (index start) 1046 "Top-level declarations in .d.ts files must start with either a 'declare' or 'export' modifier." id
        else id
      names = parts Nil initial
      quotedId = if (history id).namespaceDepth > 0 then issue 2435 "Ambient modules cannot be nested in other modules or namespaces." initial else initial
      checkedId = if token start == "export" then issueAt (index start) 2668 "'export' modifier cannot be applied to ambient modules and module augmentations since they are always visible." quotedId else quotedId
      first = if quoted then next checkedId else if ambient then name names.final else Names.binding names.final
      required = if quoted && token first == "with" then attributeType first else done [] first
      -- A quoted declaration may end after its name. An empty block
      -- still has an opening brace and declares a finite export table.
      shorthand = quoted && token required.rest /= "{"
      open = if shorthand then required.rest else expect "{" required.rest
      outer = history open
      -- Enum member types capture their full enclosing path, including
      -- segments introduced by a dotted namespace declaration.
      prefix = if quoted || token id == "global" && S.lexeme (stream id) (index id - 1) /= "namespace" then ""
               else outer.cold.namespacePath <> foldl (\rest part -> token part <> "." <> rest) (token names.final <> ".") names.keys
      -- A non-exported child namespace belongs to its enclosing block.
      -- Its public enums cannot join a child of another reopening.
      scope = if outer.namespaceDepth > 0 && not ambient && token start /= "export"
              then outer.cold.enumOwner.parent else outer.cold.enumOwner.scope
      begin (Cursor s i d keep f h) = Cursor s i d keep f
        (h { exports = Nil, clauses = Nil, namespaces = Nil, namespaceDepth = d
           , cold = h.cold { invalidImports = Nil, members = Nil, namespacePath = prefix, enumOwner = { scope, parent: i } } })
      result = if shorthand then done [] (semi (begin open)) else parseBody (begin open)
      finish (Cursor s i d keep f h) =
        let node c key body children exports clauses members =
              let dotted = index c /= index id
              in Namespace { name: key, at: index c, first: if dotted then index c else index start
                           , open: if shorthand then -1 else index open - 1, last: i - 1, attributes: required.node, body, children, exports, clauses, members, ambient
                           , invalidImports: if index c == index names.final then h.cold.invalidImports else Nil
                           , recovered: [], dotted, exported: dotted || token start == "export" }
            wrap child@(Namespace n) c = node c (token c) [] (Cons child Nil) (Cons (Exposed.both n.name) Nil) Nil Nil
            label
              | quoted = "@module#" <> propertyName id
              | token id == "global" && S.lexeme s (index id - 1) /= "namespace" = "@global"
              | otherwise = token names.final
            inner = node names.final label result.node h.namespaces h.exports h.clauses h.cold.members
            item = foldl wrap inner names.keys
        in Cursor s i d keep f (h { namespaces = Cons item outer.namespaces
             , exports = outer.exports, clauses = outer.clauses
             , declarationFile = outer.declarationFile
             , namespaceDepth = outer.namespaceDepth
             , cold = h.cold { invalidImports = outer.cold.invalidImports, members = outer.cold.members
                             , namespacePath = outer.cold.namespacePath, enumOwner = outer.cold.enumOwner } })
      after = finish result.rest
  in done (Block []) (if ambient then erase start after else after)

-- A UMD export names the global script binding. It must not be added
-- to the module's named exports or shadow a local declaration.
globalExport :: Cursor -> Parsed Stmt
globalExport start =
  let id = expect "namespace" (next (next start))
      record (Cursor s i d keep f h) = Cursor s i d keep f (h { cold = h.cold { globals = Cons (index start) h.cold.globals } })
      after = semi (name id)
      checked
        | depth start /= 0 = issueAt (index start) 1316 "Global module exports may only appear at top level." after
        | not (history start).declarationFile = issueAt (index start) 1315 "Global module exports may only appear in declaration files." after
        | otherwise = record after
  in done (Block []) (erase start checked)

exportAssignment :: (Cursor -> Parsed Expr) -> Cursor -> Parsed Stmt
exportAssignment expression start =
  let id = next (next start)
      target = qualifiedName (token id) (name id)
      publish source node after =
        let spec = { at: index id, source, local: "=", typeOnly: false, defaultImport: false }
            clause = { first: index start, last: index after - 1, names: [spec], from: -3 }
        in done node (addClause clause (erase start after))
  -- A named assignment aliases a symbol. Other expressions introduce
  -- a private value that an import assignment can retrieve by type.
  in if not (Names.keyword (token id)) && token id /= "undefined" && not (failed (semi target.rest)) then
       let read = if target.node == token id && not (history start).declarationFile then
                    Expression (Unary (index start + 1) "export=" (Identifier (index id) (token id)))
                  else Block []
       in publish target.node read (semi target.rest)
     else
       let value = expression id
       in publish "=" (Var (index id) "const" "=" TInfer value.node) (semi value.rest)

-- Pattern module declarations constrain which attribute sets they match.
-- Keep literal unions for binding when skipLibCheck skips grammar errors.
attributeType :: Cursor -> Parsed (Array AttributeConstraint)
attributeType start =
  let parsed = fields (expect "{" (next start))
      values = case _ of
        TLiteral raw TString -> [unquote raw]
        TUnion types -> A.concatMap values types
        _ -> []
      check field =
        let report at code message = Just (issueAt at code message parsed.rest)
            property = case field.kind of
              NamedKey -> true
              ReadonlyKey -> true
              ComputedKey _ _ -> true
              _ -> false
        in if not property then report field.at 1552 "An import attributes type may only contain property signatures."
           else if S.lexeme (stream start) (field.at - 1) == "readonly" then
             report (field.at - 1) 1558 "An import attributes property cannot have a 'readonly' modifier."
           else if field.optional then report field.at 1556 "An import attributes property cannot be optional."
           else if field.numeric then report field.at 1554 "An import attributes property must have a string literal or identifier name."
           else if field.name == "resolution-mode" then report field.at 1557 "'resolution-mode' is not a valid key for an import attributes type."
           else case field.ty of
             TLiteral _ TString -> Nothing
             _ -> report (field.at + 2) 1555 "An import attributes property must have a string literal type annotation."
      incompatible = case _ of
        TNumber -> true
        TBoolean -> true
        TObject _ -> true
        TFunction _ _ _ -> true
        TArray _ -> true
        TLiteral _ ty -> incompatible ty
        TUnion types -> A.any incompatible types
        _ -> false
  in case parsed.node of
    TObject fs ->
      let checked = fromMaybe parsed.rest (A.head (A.mapMaybe check fs))
          rest = if A.any (incompatible <<< _.ty) fs then issueAt (index start + 1) 2322 "Import attributes are not assignable to type 'ImportAttributes'." checked else checked
      in done (map (\f -> { key: f.name, values: values f.ty }) fs) rest
    _ -> done [] parsed.rest

attributes :: S.Stream -> Int -> Array { key :: String, value :: String }
attributes s at = read (at + 3) []
  where
  read key acc
    | key >= S.count s || S.lexeme s key == "}" = acc
    | otherwise =
        let item = { key: unquote (S.lexeme s key), value: unquote (S.lexeme s (key + 2)) }
            result = A.snoc acc item
        in if S.lexeme s (key + 3) == "," then read (key + 4) result else result

-- An import allows a newline before 'with'. Re-exports and the retired
-- 'assert' spelling require the keyword on the module specifier's line.
pathEnd :: Boolean -> Boolean -> Cursor -> Cursor
pathEnd exporting typeOnly path =
  let attr = next path
      legacy = token attr == "assert"
      start = if legacy then issue 2880 "Import assertions have been replaced by import attributes. Use 'with' instead of 'assert'." attr else attr
      more bad seen c
        | failed c = c
        | token c == "}" = semi (next c)
        | not (A.elem (kind c) ["identifier", "string"]) = problem 1478 "Identifier or string literal expected." c
        | otherwise =
            let key = propertyName c
                value = expect ":" (next c)
                mode = not seen && key == "resolution-mode"
                literal = kind value == "string"
                invalid = kind value == "number" || A.elem (token value) ["true", "false", "null"]
                checked
                  | failed value = value
                  | not (literal || invalid || kind value == "template") = unsupported "this import attribute expression" value
                  | legacy = value
                  | not literal = issue 2858 "Import attribute values must be string literal expressions." value
                  | typeOnly && mode && not (A.elem (propertyName value) ["require", "import"]) =
                      issue 1453 "`resolution-mode` should be either `require` or `import`." value
                  | otherwise = value
                linked = if invalid && not bad && not legacy then
                    issueAt (index attr) 2322 "Import attributes are not assignable to type 'ImportAttributes'." checked
                  else checked
                after = next linked
            in if failed linked then linked
               else if token after == "," then more (bad || invalid) (seen || mode) (next after)
               else semi (expect "}" after)
  in if kind path /= "string" then problem 1141 "String literal expected." path
     else if (token attr /= "with" && not legacy) || ((exporting || legacy) && lineBreak attr) then semi attr
     else more false false (expect "{" (next start))

hasAttributes :: S.Stream -> Int -> Int -> Boolean
hasAttributes s at last = at < last && A.elem (S.lexeme s (at + 1)) ["with", "assert"]

-- A rewritten clause still owns the original specifier, comments and
-- attribute list. Its caller supplies the final semicolon.
modulePath :: S.Stream -> Int -> Int -> String
modulePath s at last
  | hasAttributes s at last =
      let end = if S.lexeme s last == ";" then last - 1 else last
      in S.slice s (S.start s at) (S.end s end)
  | otherwise = S.lexeme s at

-- Only a valid resolution-mode entry overrides module lookup. Attribute
-- keys and values have already been parsed as individual tokens.
resolutionMode :: S.Stream -> Int -> String
resolutionMode s at =
  let read key
        | S.lexeme s key == "}" || key >= S.count s = ""
        | unquote (S.lexeme s key) == "resolution-mode" =
            let value = unquote (S.lexeme s (key + 2))
            in if A.elem value ["require", "import"] then value else ""
        | S.lexeme s (key + 3) == "," = read (key + 4)
        | otherwise = ""
  in if A.elem (S.lexeme s (at + 1)) ["with", "assert"] then read (at + 3) else ""

-- A direct re-export creates an edge without introducing any name that can
-- be used in local source. Its private slot belongs to just this specifier.
internalName :: Specifier -> String
internalName spec = "@export" <> show spec.at

-- Preserve quoted spellings in rewritten clauses (including when
-- the only change was removing a sibling type-only specifier). The
-- module linker uses the decoded names instead.
specifierText :: S.Stream -> Specifier -> String
specifierText s n =
  let spelled i fallback = if S.kind s i == "string" then S.lexeme s i else fallback
      source = spelled n.at n.source
      target = if S.lexeme s (n.at + 1) == "as" then spelled (n.at + 2) n.local else n.local
  in if source == target then source else source <> " as " <> target

-- The two unquoted symbols denote a star and an export assignment
-- internally. Keep literal names distinct, including escaped spellings.
externalName :: Cursor -> String
externalName c
  | kind c /= "string" = token c
  | otherwise =
      let text = propertyName c
      in if text == "*" || text == "=" || CU.take 1 text == "\x00" then "\x00" <> text else text

moduleExportName :: Cursor -> Cursor
moduleExportName c = if kind c == "string" then next c else name c

exportList :: Cursor -> Parsed Stmt
exportList start =
  let only = peek start == "type"
      open = eat "type" (next start)
      star = token open == "*"
      namespace = peek open == "as"
      id = next (next open)
      names
        | star =
            let spec = { at: index open, source: "*", local: if namespace then externalName id else "*"
                       , typeOnly: only, defaultImport: false }
            in done [spec] (if not namespace then next open
                 else if kind id == "string" then next id else importBinding id)
        | otherwise = separated "}" (specifier ExportName only) (expect "{" open)
      forward = star || token names.rest == "from"
      path = if forward then expect "from" names.rest else next names.rest
      after = if forward then pathEnd true only path else semi names.rest
      clause = { first: index start, last: index after - 1, from: if forward then index path else -1, names: names.node }
      imported spec = if spec.local == "*" then spec else spec { local = internalName spec }
      dep = { at: index path, path: propertyName path, names: map imported names.node
            , first: clause.first, last: clause.last, bare: false, forward: true }
  in done (Block []) (addClause clause (if forward then addImport dep after else after))

defaultClause :: Cursor -> Cursor -> Cursor -> Cursor
defaultClause start id after =
  let spec = { at: index id, source: token id, local: "default", typeOnly: false, defaultImport: false }
  in addClause { first: index start, last: index after - 1, names: [spec], from: -2 } after

data NameRole = ImportName | ExportName

-- A numeric or template literal starts an expression instead of a
-- module export name. The closing brace no longer belongs to a valid
-- list and a following 'from' starts a separate statement.
literalSpecifier :: Cursor -> Boolean
literalSpecifier c = kind c == "number" || kind c == "template" ||
  (A.elem (token c) ["+", "-"] && kind (next c) == "number")

recoverLiteral :: Cursor -> Cursor
recoverLiteral c =
  let skip p
        | eof p || token p == ";" || token p == "{" = p
        | token p /= "}" = skip (next p)
        | otherwise =
            let close = if token c == "*" && index p == index c + 1 then p
                        else syntaxError 1128 "Declaration or statement expected." p
                keyword = next close
            in if token keyword == "from" && kind (next keyword) == "string" && not (lineBreak (next keyword))
               then syntaxErrorAt (index keyword) 1434 "Unexpected keyword or identifier." close
               else close
      invalid = syntaxError 1003 "Identifier expected." c
      -- A star within braces is parsed as a binary operator.
      -- Synchronize at the end of the list and continue with later imports.
      rest
        | token c /= "*" = invalid
        | peek c == "as" = syntaxError 1005 "';' expected." (next (next invalid))
        | otherwise = syntaxError 1109 "Expression expected." (next invalid)
  in skip rest

specifier :: NameRole -> Boolean -> Cursor -> Parsed Specifier
specifier _ _ c | token c == "from" && kind (next c) == "string" =
  done { at: index c, local: "", source: "", typeOnly: false, defaultImport: false } (expect "}" c)
specifier role only c =
  -- "type as" names a type-only import of as. "type as as" renames
  -- type to as, unless another local name follows that second as.
  let ends word = word == "," || word == "}"
      isMarker unit
        | peek unit /= "as" = not (ends (peek unit))
        | otherwise =
            let third = next (next unit)
            in ends (token third) || (token third == "as" && not (ends (peek third)))
      marker = token c == "type" && isMarker c
      modifier = case role of
        ImportName -> issue 2206 "The 'type' modifier cannot be used on a named import when 'import type' is used on its import statement."
        ExportName -> issue 2207 "The 'type' modifier cannot be used on a named export when 'export type' is used on its export statement."
      first = if marker then next (if only then modifier c else c) else c
      local = if peek first == "as" then next (moduleExportName first) else first
      end = case role of
        ImportName | kind local == "string" || Names.keyword (token local) -> next (syntaxError 1003 "Identifier expected." local)
        ImportName -> importBinding local
        ExportName -> moduleExportName local
      item = { at: index first, source: externalName first, local: externalName local, typeOnly: only || marker, defaultImport: false }
      rest
        | token first == "*" || literalSpecifier first = recoverLiteral first
        | literalSpecifier local = recoverLiteral local
        | otherwise = end
  in done item rest
