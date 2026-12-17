module Typurs.Parser.Modules (importDecl, namespaceDecl, globalExport, exportAssignment, exportList, defaultClause, internalName, resolutionMode) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.Foldable (foldl)
import Typurs.Parser.Names as Names
import Typurs.Parser.Cursor
import Typurs.Parser.Types (propertyName, qualifiedName)
import Typurs.Scanner as S
import Typurs.Literal (unquote)
import Typurs.Syntax (Stmt(..))

-- An explicit type import disappears in JavaScript, but still contributes a
-- module edge to the checker. A bare side-effect import always survives.
importDecl :: Cursor -> Parsed Stmt
importDecl start =
  let exported = token start == "export"
      c = next (eat "export" start)
      only = token c == "type" && peek c /= "from" && peek c /= ","
      head = if only then next c else c
      bare = kind c == "string"
      namespace local = { at: index local, source: "*", local: token local, typeOnly: only, defaultImport: false }
      named a
        | token a == "*" =
            let id = expect "as" (next a)
            in done [namespace id] (name id)
        | otherwise = separated "}" (specifier only) (expect "{" a)
      requireImport = kind head == "identifier" && peek head == "="
      names
        | bare = done [] c
        | requireImport && token (next (next head)) == "require" =
            done [(namespace head) { source = "=" }] (expect "(" (next (next (next head))))
        | requireImport = done [] head
        | kind head == "identifier" =
            let first = { at: index head, source: "default", local: token head, typeOnly: only, defaultImport: true }
                more = if peek head == "," then named (next (next head)) else done [] (name head)
            in done (A.cons first more.node) more.rest
        | otherwise = named head
      path = if bare || requireImport then names.rest else expect "from" names.rest
      after = if requireImport && kind path == "string" then semi (expect ")" (next path)) else pathEnd path
      dep = { at: index path, path: propertyName path, names: names.node
            , first: index start, last: index after - 1, bare, forward: false }
      publish = { at: index head, source: token head, local: token head, typeOnly: only, defaultImport: false }
      clause = { first: dep.first, last: dep.last, names: [publish], from: -4 }
      rest = if exported then addClause clause after else after
  in if exported && not requireImport then done (Block []) (problem 1191 "An import declaration cannot have modifiers." start)
     else if requireImport && token (next (next head)) /= "require" then
       let rhs = next (next head)
           source = qualifiedName (token rhs) (name rhs)
           end = semi source.rest
           alias = ImportAlias (index head) (token head) source.node
           edit = if (history start).declarationFile then erase start end
                  else unsupported "runtime namespace alias imports" head
       in done alias (if exported then addExport (token head) edit else edit)
     else if (history start).namespaceDepth > 0 && not (history start).declarationFile then
       done (Block []) (issueAt (index path) 1147 "Import declarations in a namespace cannot reference a module." (erase start rest))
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
        in if not (failed c) && peek c == "." then parts (Cons c keys) (next (next checked))
           else { keys, final: checked }
      names = parts Nil id
      quotedId = if (history id).namespaceDepth > 0 then issue 2435 "Ambient modules cannot be nested in other modules or namespaces." id else id
      checkedId = if token start == "export" then issueAt (index start) 2668 "'export' modifier cannot be applied to ambient modules and module augmentations since they are always visible." quotedId else quotedId
      first = if quoted then next checkedId else if ambient then name names.final else Names.binding names.final
      open = expect "{" first
      outer = history open
      -- Enum member types capture their full enclosing path, including
      -- segments introduced by a dotted namespace declaration.
      prefix = if quoted || token id == "global" && S.lexeme (stream id) (index id - 1) /= "namespace" then ""
               else outer.namespacePath <> foldl (\rest part -> token part <> "." <> rest) (token names.final <> ".") names.keys
      begin (Cursor s i d keep h) = Cursor s i d keep
        (h { exports = Nil, clauses = Nil, namespaces = Nil, members = Nil, namespaceDepth = d, namespacePath = prefix })
      result = parseBody (begin open)
      finish (Cursor s i d keep h) =
        let node c key body children exports clauses members =
              let dotted = index c /= index id
              in Namespace { name: key, at: index c, first: if dotted then index c else index start
                           , open: index open - 1, last: i - 1, body, children, exports, clauses, members, ambient
                           , dotted, exported: dotted || token start == "export" }
            wrap child@(Namespace n) c = node c (token c) [] (Cons child Nil) (Cons n.name Nil) Nil Nil
            label
              | quoted = "@module#" <> propertyName id
              | token id == "global" && S.lexeme s (index id - 1) /= "namespace" = "@global"
              | otherwise = token names.final
            inner = node names.final label result.node h.namespaces h.exports h.clauses h.members
            item = foldl wrap inner names.keys
        in Cursor s i d keep (h { namespaces = Cons item outer.namespaces
             , exports = outer.exports, clauses = outer.clauses
             , members = outer.members, declarationFile = outer.declarationFile
             , namespaceDepth = outer.namespaceDepth, namespacePath = outer.namespacePath })
      after = finish result.rest
  in done (Block []) (if ambient then erase start after else after)

-- A UMD export names the global script binding. It must not be added
-- to the module's named exports or shadow a local declaration.
globalExport :: Cursor -> Parsed Stmt
globalExport start =
  let id = expect "namespace" (next (next start))
      record (Cursor s i d keep h) = Cursor s i d keep (h { globals = Cons (index start) h.globals })
      after = semi (name id)
      checked
        | depth start /= 0 = issueAt (index start) 1316 "Global module exports may only appear at top level." after
        | not (history start).declarationFile = issueAt (index start) 1315 "Global module exports may only appear in declaration files." after
        | otherwise = record after
  in done (Block []) (erase start checked)

exportAssignment :: Cursor -> Parsed Stmt
exportAssignment start =
  let id = next (next start)
      target = qualifiedName (token id) (name id)
      after = semi target.rest
      spec = { at: index id, source: target.node, local: "=", typeOnly: false, defaultImport: false }
      clause = { first: index start, last: index after - 1, names: [spec], from: -3 }
  in done (Block []) (addClause clause (erase start after))

pathEnd :: Cursor -> Cursor
pathEnd path =
  if kind path /= "string" then problem 1141 "String literal expected." path
  else if peek path /= "with" && peek path /= "assert" then semi (next path)
  else
    let attr = next path
        key = expect "{" (next attr)
        value = expect ":" (next key)
        after = eat "," (next value)
    in if propertyName key /= "resolution-mode" || token after /= "}" then unsupported "these import attributes" attr
       else if kind value /= "string" || not (A.elem (propertyName value) ["import", "require"]) then
         problem 1453 "`resolution-mode` should be either `require` or `import`." value
       else semi (next after)

-- Only the single resolution-mode attribute is accepted by pathEnd.
-- Keep it on the original token span for declaration generation.
resolutionMode :: S.Stream -> Int -> String
resolutionMode s at =
  if A.elem (S.lexeme s (at + 1)) ["with", "assert"]
  then unquote (S.lexeme s (at + 5))
  else ""

-- A direct re-export creates an edge without introducing any name that can
-- be used in local source. Its private slot belongs to just this specifier.
internalName :: Specifier -> String
internalName spec = "@export" <> show spec.at

exportList :: Cursor -> Parsed Stmt
exportList start =
  let only = peek start == "type"
      open = eat "type" (next start)
      star = token open == "*"
      namespace = peek open == "as"
      id = next (next open)
      names
        | star =
            let spec = { at: index open, source: "*", local: if namespace then token id else "*"
                       , typeOnly: only, defaultImport: false }
            in done [spec] (if namespace then name id else next open)
        | otherwise = separated "}" (specifier only) (expect "{" open)
      forward = star || token names.rest == "from"
      path = if forward then expect "from" names.rest else next names.rest
      after = if forward then pathEnd path else semi names.rest
      clause = { first: index start, last: index after - 1, from: if forward then index path else -1, names: names.node }
      imported spec = if spec.local == "*" then spec else spec { local = internalName spec }
      dep = { at: index path, path: propertyName path, names: map imported names.node
            , first: clause.first, last: clause.last, bare: false, forward: true }
  in done (Block []) (addClause clause (if forward then addImport dep after else after))

defaultClause :: Cursor -> Cursor -> Cursor -> Cursor
defaultClause start id after =
  let spec = { at: index id, source: token id, local: "default", typeOnly: false, defaultImport: false }
  in addClause { first: index start, last: index after - 1, names: [spec], from: -2 } after

specifier :: Boolean -> Cursor -> Parsed Specifier
specifier only c =
  let marker = token c == "type" && peek c /= "as" && peek c /= "," && peek c /= "}"
      first = if marker then next c else c
      a = name first
      renamed = token a == "as"
      local = if renamed then next a else first
      end = if renamed then name local else a
      item = { at: index first, source: token first, local: token local, typeOnly: only || marker, defaultImport: false }
  in done item end
