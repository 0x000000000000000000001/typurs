module Typurs.NamespaceEmit (Table, edits) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (EnumSite, History, Namespace(..), Span)
import Typurs.References (namespaceSites)
import Typurs.Scanner as S
import Typurs.Pattern (bindings)
import Typurs.Syntax (declarationEnd, Expr(..), Stmt(..))

-- Collect all public value names before lowering. A function in an earlier
-- block can close over exported members of a later reopening.
type Table = Map.Map String (Set.Set String)

path :: String -> String -> String
path parent name = parent <> "." <> name

collect :: String -> Table -> Namespace -> Table
collect parent table (Namespace n)
  | n.ambient = table
  | otherwise =
      let key = path parent n.name
          nested (Namespace c) = if c.exported && Members.instantiated c then Just c.name else Nothing
          names = Set.intersection (Members.valueExports n) (Map.keys (Members.kinds n.body))
          children = Set.fromFoldable (List.mapMaybe nested n.children)
          next = Map.insertWith Set.union key (Set.union names children) table
      in foldl (collect key) next n.children

-- Enums share a binding with a preceding instantiated namespace, but
-- declarations in two different namespace bodies have separate locals.
-- Keep var at file scope and create a fresh lexical binding in each block.
enumBindings :: S.Stream -> List Namespace -> List EnumSite -> List Span
enumBindings _ _ Nil = Nil
enumBindings s spaces sites =
  let record table site =
        { first: Map.insertWith min (Tuple site.scope site.name) site.first table.first
        , ends: Set.insert site.last table.ends }
      earlier _ table (Namespace n) | not (Members.instantiated n) = table
      earlier scope table (Namespace n) =
        let key = Tuple scope n.name
            moved = case Map.lookup key table.first of
              Just pos | not n.dotted && n.first < pos -> Map.insert key n.first table.first
              _ -> table.first
        in foldl (earlier (n.open + 1)) { first: moved, ends: Set.insert n.last table.ends } n.children
      enums = foldl record { first: Map.empty, ends: Set.empty } sites
      declarations = foldl (earlier 0) enums spaces
      before i text = let pos = S.start s i in { lo: pos, hi: pos, text }
      declare (Tuple (Tuple scope name) i) =
        let keyword
              | scope /= 0 = "let "
              | S.lexeme s i == "export" = "export var "
              | otherwise = "var "
        in before i (keyword <> name <> ";\n")
      -- A later initializer starts with '('. Keep a preceding expression
      -- without a trailing semicolon from becoming a function call.
      separate site
        | Just pos <- Map.lookup (Tuple site.scope site.name) declarations.first
        , pos /= site.first
        , not (Set.member (site.first - 1) declarations.ends)
        , S.lexeme s (site.first - 1) /= ";" = Just (before site.first ";")
        | otherwise = Nothing
  in map declare (Map.toUnfoldable declarations.first) <> List.mapMaybe separate sites

-- A generated parameter must remain visible through every descendant
-- scope where a reference to an exported variable may be emitted. Only
-- value bindings can capture it. Property names, types and reads cannot.
shadows :: String -> Namespace -> Boolean
shadows name (Namespace n) = statements n.body || any child n.children
  where
  child space@(Namespace c) = (c.name == name && Members.instantiated c) || shadows name space
  pattern e = A.any (\b -> b.name == name) (bindings e) || expression e
  param p = case p.pattern of
    Just pat -> pattern pat
    Nothing -> p.name == name
  statements body = A.any statement body
  statement = case _ of
    Var _ _ id _ value -> id == name || expression value
    Destructure _ pat _ value -> pattern pat || expression value
    Function _ id _ ps _ _ body -> id == name || A.any param ps || statements body
    ImportAlias a -> a.name == name
    Class c -> c.name == name || any expression c.baseExpression || A.any (expression <<< _.value) c.decorators ||
      A.any (\m -> expression m.value || A.any (expression <<< _.value) m.decorators) c.members || A.any (statements <<< _.body) c.staticBlocks
    Block body -> statements body
    Return _ e -> expression e
    Expression e -> expression e
    Throw e -> expression e
    If cond yes no -> expression cond.expr || statements yes || statements no
    Loop init cond step body -> statements init || expression cond.expr || expression step || statements body
    ForEach _ _ _ e init source body -> expression e || statements init || expression source || statements body
    Switch e clauses -> expression e || A.any (\c -> expression c.test || statements c.body) clauses
    Try body handler final -> statements body || statements final ||
      any (\h -> h.name == name || expression h.init || statements h.body) handler
    Labelled _ _ stmt -> statement stmt
    _ -> false
  expression = case _ of
    Arrow _ _ ps _ spec body -> any (\id -> id.name == name) spec.self || A.any param ps || statements body
    ClassExpr _ c -> statement (Class c)
    ObjectLit _ fs -> A.any (\p -> any expression p.keyExpr || expression p.value) fs
    Template _ t -> A.any expression t.values
    ArrayLit _ xs -> A.any expression xs
    Spread _ e -> expression e
    Optional e -> expression e
    Chain _ _ e -> expression e
    Member _ e _ -> expression e
    Index _ e key -> expression e || expression key
    New _ e _ xs -> expression e || A.any expression xs
    Call _ e _ xs -> expression e || A.any expression xs
    Unary _ _ e -> expression e
    Binary _ _ _ x y -> expression x || expression y
    Conditional _ cond yes no -> expression cond || expression yes || expression no
    Cast _ e _ -> expression e
    Satisfies _ e _ -> expression e
    Instantiation _ e _ -> expression e
    _ -> false

-- Preserve the scanner's original source ranges. A type-only namespace
-- erases its entire body, subsuming the parser edits for its members.
edits :: Table -> S.Stream -> Array Stmt -> History -> List Span
edits external s body h
  | List.null h.cold.enums && not (any (\(Namespace n) -> not n.ambient) h.namespaces) = h.edits
  | otherwise =
      let spaces = h.namespaces
          names = foldl (collect "") Map.empty spaces
          tokens = if List.null spaces then Set.empty else Set.fromFoldable (map (S.lexeme s) (A.range 0 (S.count s - 1)))
          -- Reserve generated names in source order across reopenings.
          -- A generated suffix must also avoid existing identifiers in
          -- other blocks, including names used only inside closures.
          fresh name i =
            let candidate = name <> "_" <> show i
            in if Set.member candidate tokens then fresh name (i + 1)
               else { candidate, next: i + 1 }
          reserve state space@(Namespace n)
            | not (Members.instantiated n) = state
            | otherwise =
                let current
                      | shadows n.name space =
                          let chosen = fresh n.name (fromMaybe 1 (Map.lookup n.name state.next))
                          in { next: Map.insert n.name chosen.next state.next
                             , aliases: Map.insert n.at chosen.candidate state.aliases }
                      | otherwise = state
                in foldl reserve current (List.reverse n.children)
          aliases = (foldl reserve { next: Map.empty, aliases: Map.empty } (List.reverse spaces)).aliases
          span first last text = { lo: S.start s first, hi: S.end s last, text }
          insert at text = { lo: S.end s at, hi: S.end s at, text }
          scope _ _ _ _ _ Nil = Nil
          scope shared parent receiver outer statements declarations =
            let seen = Members.runtimeBindings statements
                block state item@(Namespace n)
                  | n.ambient = state
                  | not (Members.instantiated n) = state { out = Cons (span n.first n.last "") state.out }
                  | otherwise =
                      let out = lower shared (receiver /= "") parent receiver outer state.seen n.first "" "" item
                      in { seen: Set.insert n.name state.seen, out: out <> state.out }
            in (foldl block { seen, out: Nil } (List.reverse declarations)).out
          -- Dotted names inherit the binding kind of the declaration
          -- as a whole. A dotted namespace inside another block is lexical.
          lower shared lexical parent receiver outer seen first prefix suffix (Namespace n) =
            let key = path parent n.name
                alias = fromMaybe n.name (Map.lookup n.at aliases)
                target = if receiver /= "" && n.exported then receiver <> "." <> n.name else n.name
                assign = if target == n.name then "" else n.name <> " = "
                binding
                  | Set.member n.name seen = ""
                  | receiver == "" && n.exported = "export var " <> n.name <> ";\n"
                  | lexical = "let " <> n.name <> ";\n"
                  | otherwise = "var " <> n.name <> ";\n"
                opening = prefix <> binding <> "(function (" <> alias <> ") {\n"
                closing = "\n})(" <> assign <> target <> " || (" <> target <> " = {}));" <> suffix
                public = Members.valueExports n
                local = fromMaybe Set.empty (Map.lookup key names)
                -- A private child and all its descendants are distinct
                -- from a public namespace with the same qualified name.
                visible = shared && (receiver == "" || n.exported)
                members = if not visible then local else
                  Set.union local (fromMaybe Set.empty (Map.lookup key external))
                add acc name = Map.insert name (alias <> "." <> name) acc
                candidates = foldl add outer members
                exportedVar storage name = A.elem storage ["const", "let", "var"] && Set.member name public
                hide acc d = if d.storage == "type" || exportedVar d.storage d.name then acc else Map.delete d.name acc
                hidden = foldl hide candidates (A.concatMap Members.declared n.body)
                available = foldl (\acc (Namespace c) -> Map.delete c.name acc) hidden n.children
                -- Exported variables live directly on the namespace object,
                -- so reads and writes stay live across closures and blocks.
                -- A declaration without an initializer must not read a getter.
                -- Missing points just past the annotation, even for types
                -- with commas. Drop the following comma until the first
                -- initializer, then drop the preceding comma instead.
                variable acc (Var at storage name _ (Missing end)) | exportedVar storage name =
                  let stop = declarationEnd end
                      beginsList = S.lexeme s (at - 1) == storage
                      leading = beginsList || acc.leading
                      after = S.lexeme s stop
                      lo = if beginsList then at - 2 else if leading then at else at - 1
                      hi = if leading && A.elem after [",", ";"] then stop else stop - 1
                      -- Erasure must not join two expressions across a newline.
                      separate = beginsList && not (A.elem (S.lexeme s (at - 3)) ["{", ";"])
                              || not leading && not (A.elem after [",", ";", "}"])
                      skip = span lo hi (if separate then ";" else "")
                  in { leading: leading && after == ",", out: Cons skip acc.out }
                variable acc (Var at storage name _ _) | exportedVar storage name =
                  let replace = Cons (span at at (alias <> "." <> name)) acc.out
                      out = if S.lexeme s (at - 1) == storage then Cons (span (at - 2) (at - 1) "") replace else replace
                  in { leading: false, out }
                variable acc _ = acc { leading = false }
                variables = (foldl variable { leading: false, out: Nil } n.body).out
                visit = case _ of
                  Var _ storage name _ value | exportedVar storage name -> Expression value
                  Destructure storage pattern _ value | A.any (exportedVar storage <<< _.name) (bindings pattern) ->
                    Block [Expression pattern, Expression value]
                  stmt -> stmt
                rewrite site =
                  let ref = fromMaybe site.name (Map.lookup site.name available)
                      value = if site.shorthand then site.name <> ": " <> ref else ref
                  in span site.at site.at value
                references = map rewrite (namespaceSites (Map.keys available) (map visit n.body))
                -- A binding pattern becomes a parenthesized assignment to
                -- namespace properties. Keep surrounding declarator commas.
                publish m | m.name == "" =
                  let firstToken = if A.elem (S.lexeme s (m.first - 1)) ["let", "var", "const"] then m.first - 2 else m.first
                      begin = { lo: S.start s firstToken, hi: S.start s m.first, text: "(" }
                      last = if S.lexeme s m.last == ";" then m.last - 1 else m.last
                  in Cons begin (Cons (insert last ")") Nil)
                -- Leave the entire export declare class span to the parser's
                -- erasure. A shorter export edit would mask it.
                publish m | S.lexeme s (m.first + 1) == "declare" = Nil
                publish m | m.enumAt >= 0 =
                  let member = alias <> "." <> m.name
                      argument = m.name <> " = " <> member <> " || (" <> member <> " = {}));"
                  in Cons (insert m.last argument) Nil
                publish m =
                  let exported = insert m.last ("\n" <> alias <> "." <> m.name <> " = " <> m.name <> ";")
                  in Cons (span m.first m.first "") (Cons exported Nil)
            in case n.children of
              Cons child@(Namespace c) Nil | c.dotted ->
                lower visible lexical key alias available Set.empty first opening closing child
              _ ->
                Cons (span first n.open opening) (Cons (span n.last n.last closing)
                  (List.concatMap publish n.members <> variables
                   <> references <> scope visible key alias available n.body n.children))
          generated = enumBindings s spaces h.cold.enums <> scope true "" "" Map.empty body spaces
          order a b = compare a.lo b.lo <> compare a.hi b.hi
          retain state e
            | e.lo < state.high = state
            | otherwise = { high: e.hi, out: Cons e state.out }
      in (foldl retain { high: 0, out: Nil } (List.sortBy order (generated <> h.edits))).out
