module Typurs.References (referencedImports, referencedNames, referencedTop, usedIn, sameReference, enumSites, enumSitesNoLocal, EnumValues, namespaceSites, assignments, plainAssignments, lastWrites, ifBranchLastWrites, laterConstants, laterConstantsIn, forwardReferences, forwardOrder) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl, foldr)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), split)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Typurs.Parser.Cursor (ExportClause, History, Namespace(..))
import Typurs.Pattern (bindings)
import Typurs.Syntax (ClassDecl, isUpdate, Param, Stmt(..), Type(..), Expr(..))

-- Track value reads only. Type references and property keys cannot keep an
-- import alive. Shadowing applies to the whole scope, including the TDZ.
type Names = Set.Set String

-- The import elider needs names. Namespace lowering needs the exact
-- unshadowed source occurrences, including object shorthand positions.
type Site = { at :: Int, name :: String, shorthand :: Boolean }

type EnumValues = Map.Map String (Map.Map String (Maybe String))
type EnumRead = { at :: Int, name :: String, values :: EnumValues }

data Uses = Names Names | Assigned Boolean Names | Sites (List Site) | Candidates (Int -> String -> Boolean) Names
          | CandidatesIn (Int -> String -> Boolean) Names
          | Enums (Array Stmt -> EnumValues) EnumValues (List EnumRead)
          | EnumsNoLocal EnumValues (List EnumRead)
          | Writes Boolean Int (Map.Map String Int)

names :: Uses -> Names
names (Names collected) = collected
names (Assigned _ collected) = collected
names (CandidatesIn _ collected) = collected
names _ = Set.empty

-- Local const enums are lexical bindings. Reuse the normal reference
-- walk for hoisting, parameter masking and nested function scopes.
enumSites :: (Array Stmt -> EnumValues) -> EnumValues -> Names -> Array Stmt -> List EnumRead
enumSites collect values roots body = case statements roots (Enums collect values Nil) body of
  Enums _ _ found -> found
  _ -> Nil

enumSitesNoLocal :: EnumValues -> Names -> Array Stmt -> List EnumRead
enumSitesNoLocal values roots body
  | Set.isEmpty roots || A.null body = Nil
  | otherwise = enumScanStmts values (shadowAll roots body) Nil body

enumScanStmts :: EnumValues -> Names -> List EnumRead -> Array Stmt -> List EnumRead
enumScanStmts values locals found body
  | Set.isEmpty locals || A.null body = found
  | otherwise = go 0 found
  where
  n = A.length body
  go i acc
    | i >= n = acc
    | otherwise = case A.index body i of
        Nothing -> acc
        Just s -> go (i + 1) (enumScanStmt values locals acc s)

enumScanBlock :: EnumValues -> Names -> List EnumRead -> Array Stmt -> List EnumRead
enumScanBlock values locals found body
  | Set.isEmpty locals || A.null body = found
  | otherwise = enumScanStmts values (shadowAll locals body) found body

enumScanFn :: EnumValues -> Names -> List EnumRead -> Array Param -> Array Stmt -> List EnumRead
enumScanFn values locals found ps body =
  let remove names p = case p.pattern of
        Just pattern -> withoutParameters names (bindings pattern)
        Nothing -> Set.delete p.name names
      available = foldl remove locals ps
      defaults acc p = case p.pattern of
        Just pattern -> enumScanExpr values available acc pattern
        Nothing -> acc
  in if Set.isEmpty available then found
     else enumScanBlock values available (foldl defaults found ps) body

enumScanClass :: EnumValues -> Names -> List EnumRead -> ClassDecl -> List EnumRead
enumScanClass values locals found cls =
  let start = case cls.baseExpression, cls.parent of
        Just base, _ -> enumScanExpr values locals found base
        _, TNamed at name _ ->
          let root = fromMaybe name (A.head (split (Pattern ".") name))
          in if Set.member root locals then Cons { at, name: root, values } found else found
        _, _ -> found
      goDecs j arr acc
        | j >= A.length arr = acc
        | otherwise = case A.index arr j of
            Nothing -> acc
            Just d -> goDecs (j + 1) arr (enumScanExpr values locals acc d.value)
      decorated = goDecs 0 cls.decorators start
      nested = Set.delete "super" locals
      goMembers j acc
        | j >= A.length cls.members = acc
        | otherwise = case A.index cls.members j of
            Nothing -> acc
            Just m ->
              let refs = goDecs 0 m.decorators acc
                  usedKey = case m.computed of
                    _ | Just key <- m.keyExpr, not m.abstract -> enumScanExpr values locals refs key
                    TQuery at root _ | not m.abstract ->
                      if Set.member root locals then Cons { at, name: root, values } refs else refs
                    _ -> refs
              in goMembers (j + 1) (enumScanExpr values nested usedKey m.value)
      goBlocks j acc
        | j >= A.length cls.staticBlocks = acc
        | otherwise = case A.index cls.staticBlocks j of
            Nothing -> acc
            Just b -> goBlocks (j + 1) (enumScanBlock values nested acc b.body)
  in goBlocks 0 (goMembers 0 decorated)

enumScanStmt :: EnumValues -> Names -> List EnumRead -> Stmt -> List EnumRead
enumScanStmt values locals acc = case _ of
  Destructure _ pattern _ e -> enumScanExpr values locals (enumScanExpr values locals acc e) pattern
  Var _ _ _ _ e -> enumScanExpr values locals acc e
  Expression e -> enumScanExpr values locals acc e
  Return _ e -> enumScanExpr values locals acc e
  Block nested -> enumScanBlock values locals acc nested
  Function _ _ _ ps _ _ nested -> enumScanFn values locals acc ps nested
  Labelled _ _ nested -> enumScanStmt values locals acc nested
  Switch subject clauses ->
    let afterSubject = enumScanExpr values locals acc subject
        swLocals = foldl (\l clause -> shadowAll l clause.body) locals clauses
    in if Set.isEmpty swLocals then afterSubject
       else foldl (\a clause -> enumScanStmts values swLocals (enumScanExpr values swLocals a clause.test) clause.body) afterSubject clauses
  Try attempt handler cleanup ->
    let tried = enumScanBlock values locals acc attempt
        caught = case handler of
          Nothing -> tried
          Just h ->
            let names = Set.delete h.name locals
            in enumScanBlock values names (enumScanExpr values names tried h.init) h.body
    in enumScanBlock values locals caught cleanup
  Throw value -> enumScanExpr values locals acc value
  Loop init test step nested ->
    let loopLocals = shadowAll locals init
    in if Set.isEmpty loopLocals then acc
       else
         let a1 = enumScanStmts values loopLocals acc init
             a2 = enumScanExpr values loopLocals (enumScanExpr values loopLocals a1 test.expr) step
         in enumScanBlock values loopLocals a2 nested
  ForEach _ _ storage target declarations collection nested ->
    if storage == "" then
      let after = enumScanExpr values locals (enumScanExpr values locals acc target) collection
      in enumScanBlock values locals after nested
    else
      let feLocals = shadowAll locals declarations
      in if Set.isEmpty feLocals then acc
         else
           let a1 = enumScanStmts values feLocals acc declarations
               a2 = enumScanExpr values feLocals a1 collection
           in enumScanBlock values feLocals a2 nested
  If cond yes no -> enumScanBlock values locals (enumScanBlock values locals (enumScanExpr values locals acc cond.expr) yes) no
  Class cls | not cls.ambient -> enumScanClass values locals acc cls
  _ -> acc

enumScanExprs :: EnumValues -> Names -> List EnumRead -> Array Expr -> List EnumRead
enumScanExprs values locals init xs = go 0 init
  where
  n = A.length xs
  go i acc
    | i >= n = acc
    | otherwise = case A.index xs i of
        Nothing -> acc
        Just x -> go (i + 1) (enumScanExpr values locals acc x)

enumScanExpr :: EnumValues -> Names -> List EnumRead -> Expr -> List EnumRead
enumScanExpr values locals acc = case _ of
  Identifier at name -> if Set.member name locals then Cons { at, name, values } acc else acc
  Literal _ _ _ -> acc
  TemplateObject _ -> acc
  Missing _ -> acc
  Member _ obj _ -> enumScanExpr values locals acc obj
  Call _ fn _ args -> enumScanExprs values locals (enumScanExpr values locals acc fn) args
  Binary _ _ _ x y -> enumScanExpr values locals (enumScanExpr values locals acc x) y
  Unary _ _ x -> enumScanExpr values locals acc x
  Index _ obj key -> enumScanExpr values locals (enumScanExpr values locals acc obj) key
  Optional value -> enumScanExpr values locals acc value
  Chain _ _ value -> enumScanExpr values locals acc value
  Conditional _ cond yes no -> enumScanExpr values locals (enumScanExpr values locals (enumScanExpr values locals acc cond) yes) no
  Template _ template -> enumScanExprs values locals acc template.values
  Spread _ value -> enumScanExpr values locals acc value
  ArrayLit _ vs -> enumScanExprs values locals acc vs
  New _ fn _ args -> enumScanExprs values locals (enumScanExpr values locals acc fn) args
  Cast _ x _ -> enumScanExpr values locals acc x
  Satisfies _ x _ -> enumScanExpr values locals acc x
  Instantiation _ x _ -> enumScanExpr values locals acc x
  ObjectLit _ fields -> goFields 0 acc
    where
    n = A.length fields
    goFields i cur
      | i >= n = cur
      | otherwise = case A.index fields i of
          Nothing -> cur
          Just p ->
            let next = case p.computed of
                  _ | Just key <- p.keyExpr -> enumScanExpr values locals (enumScanExpr values locals cur key) p.value
                  TQuery at root _ ->
                    let r1 = if Set.member root locals then Cons { at, name: root, values } cur else cur
                    in enumScanExpr values locals r1 p.value
                  _ | Identifier at name <- p.value, at == p.at ->
                    if Set.member name locals then Cons { at, name, values } cur else cur
                  _ | Binary _ _ "=" (Identifier at name) rhs <- p.value, at == p.at ->
                    let r1 = if Set.member name locals then Cons { at, name, values } cur else cur
                    in enumScanExpr values locals r1 rhs
                  _ -> enumScanExpr values locals cur p.value
            in goFields (i + 1) next
  ClassExpr _ cls ->
    if cls.ambient then acc
    else
      let clsLocals = if cls.name == "" then locals else Set.delete cls.name locals
      in if Set.isEmpty clsLocals then acc else enumScanClass values clsLocals acc cls
  Arrow _ _ ps _ spec body ->
    let scope = case spec.self of
          Just id -> Set.delete id.name locals
          _ -> locals
    in enumScanFn values scope acc ps body

namespaceSites :: Names -> Array Stmt -> List Site
namespaceSites candidates body = case statements candidates (Sites Nil) body of
  Sites found -> found
  _ -> Nil

referencedImports :: History -> Array Stmt -> Names
referencedImports h body =
  let add names d = foldl (\acc spec -> Set.insert spec.local acc) names d.names
  in referencedNames (foldl add Set.empty h.imports) h.clauses body h.namespaces

referencedNames :: Names -> List ExportClause -> Array Stmt -> List Namespace -> Names
referencedNames candidates clauses body spaces =
  let visible = foldl shadow candidates body
      exported seen clause
        | clause.from >= 0 = seen
        | otherwise = foldl (\acc spec -> if spec.typeOnly || not (Set.member spec.source visible) then acc else Set.insert spec.source acc) seen clause.names
      used = visitStatements visible (Names (foldl exported Set.empty clauses)) body
      visit available acc (Namespace n)
        | n.ambient = acc
        | otherwise =
            let inner = foldl shadow available n.body
            in foldl (visit inner) (statements available acc n.body) n.children
  in names (foldl (visit visible) used spaces)

referencedTop :: Names -> Array Stmt -> Names
referencedTop candidates body =
  if Set.isEmpty candidates then Set.empty
  else names (visitStatements candidates (Names Set.empty) body)

-- A condition that guards a function or promise is intentional when the
-- same binding is used in the guarded body. Track a property path as well
-- as its root, so a different method on the same object does not count.
pathOf :: Expr -> Maybe { root :: String, path :: String }
pathOf (Identifier _ name) = Just {root: name, path: name}
pathOf (Member _ owner name) = do
  key <- pathOf owner
  pure (key { path = key.path <> "." <> name })
pathOf (Call _ fn _ _) = do
  key <- pathOf fn
  pure (key { path = key.path <> "()" })
pathOf _ = Nothing

sameReference :: Expr -> Expr -> Boolean
sameReference a b = case pathOf a, pathOf b of
  Just x, Just y -> x.path == y.path
  _, _ -> false

usedIn :: Expr -> Array Stmt -> Boolean
usedIn target body = case pathOf target of
  Just key ->
    let names = if key.root == key.path then Set.singleton key.root
                else Set.fromFoldable [".", key.root, key.path]
    in Set.member key.path (case statements names (Names Set.empty) body of
         Names found -> found
         _ -> Set.empty)
  _ -> false

-- A declaration's inferred result matters to earlier statements only
-- when they read its binding. Walk backwards so each statement is
-- visited once, with its own local declarations still shadowing names.
forwardReferences :: Array Stmt -> Names
forwardReferences body =
  if not (A.any isInferFn body) then Set.empty
  else
    let step stmt state =
          let used = if Set.isEmpty state.pending then state.used
                     else visitStmtWith writeFlags state.pending state.used stmt
              foundNow = names used
              pending0 = if Set.isEmpty state.pending || Set.isEmpty foundNow then state.pending
                         else Set.difference state.pending foundNow
              pending = case stmt of
                Function _ name _ _ TInfer _ _ ->
                  if Set.member name foundNow then pending0 else Set.insert name pending0
                _ -> pending0
          in { pending, used }
    in names (foldr step { pending: Set.empty, used: Names Set.empty } body).used
  where
  isInferFn (Function _ _ _ _ TInfer _ _) = true
  isInferFn _ = false

-- A closure can read the type of a later constant. Find candidates by
-- position first, then apply the usual lexical shadowing rules to that
-- small set. No full symbol-table copy is needed in the common case.
laterConstants :: (Int -> String -> Boolean) -> Array Stmt -> Names
laterConstants accept body =
  let closures = collectClosures body
      step acc stmt = case statements Set.empty (Candidates accept Set.empty) [stmt] of
        Candidates _ possible | not (Set.isEmpty possible) -> statements possible acc [stmt]
        _ -> acc
  in names (foldl step (Names Set.empty) closures)

-- Single-pass variant when the set of candidate constant names is already known:
-- applies lexical shadowing and early-exit in one walk per closure.
laterConstantsIn :: Names -> (Int -> String -> Boolean) -> Array Stmt -> Names
laterConstantsIn candidates accept body
  | Set.isEmpty candidates = Set.empty
  | otherwise =
      let closures = collectClosures body
          step acc stmt =
            let scoped = shadow candidates stmt
            in if Set.isEmpty scoped then acc
               else visitStmtWith writeFlags scoped acc stmt
      in names (foldl step (CandidatesIn accept Set.empty) closures)

collectClosures :: Array Stmt -> Array Stmt
collectClosures body = foldl collectStmt [] body
  where
  deferredExpr = case _ of
    Arrow _ _ _ _ _ _ -> true
    ClassExpr _ _ -> true
    _ -> false
  collectExpr acc e
    | deferredExpr e = A.snoc acc (Expression e)
    | otherwise = case e of
        Template _ t -> foldl collectExpr acc t.values
        ObjectLit _ fs -> foldl (\a p -> collectExpr (case p.keyExpr of
          Just k -> collectExpr a k
          Nothing -> a) p.value) acc fs
        Spread _ v -> collectExpr acc v
        ArrayLit _ vs -> foldl collectExpr acc vs
        New _ fn _ args -> foldl collectExpr (collectExpr acc fn) args
        Call _ fn _ args -> foldl collectExpr (collectExpr acc fn) args
        Optional v -> collectExpr acc v
        Chain _ _ v -> collectExpr acc v
        Member _ o _ -> collectExpr acc o
        Index _ o k -> collectExpr (collectExpr acc o) k
        Unary _ _ x -> collectExpr acc x
        Binary _ _ _ x y -> collectExpr (collectExpr acc x) y
        Conditional _ c y n -> collectExpr (collectExpr (collectExpr acc c) y) n
        Cast _ x _ -> collectExpr acc x
        Satisfies _ x _ -> collectExpr acc x
        Instantiation _ x _ -> collectExpr acc x
        _ -> acc
  collectStmt acc stmt = case stmt of
    Function _ _ _ _ _ _ _ -> A.snoc acc stmt
    Class _ -> A.snoc acc stmt
    Block xs -> foldl collectStmt acc xs
    Var _ _ _ _ e -> collectExpr acc e
    Destructure _ p _ e -> collectExpr (collectExpr acc p) e
    Expression e -> collectExpr acc e
    Return _ e -> collectExpr acc e
    Throw e -> collectExpr acc e
    If c y n -> foldl collectStmt (foldl collectStmt (collectExpr acc c.expr) y) n
    Labelled _ _ s -> collectStmt acc s
    Try a h c ->
      let acc1 = foldl collectStmt acc a
          acc2 = case h of
            Just ch -> foldl collectStmt (collectExpr acc1 ch.init) ch.body
            Nothing -> acc1
      in foldl collectStmt acc2 c
    Switch s cs -> foldl (\a cl -> foldl collectStmt (collectExpr a cl.test) cl.body) (collectExpr acc s) cs
    Loop init test step xs -> foldl collectStmt (collectExpr (collectExpr (foldl collectStmt acc init) test.expr) step) xs
    ForEach _ _ _ t ds col xs -> foldl collectStmt (collectExpr (foldl collectStmt (collectExpr acc t) ds) col) xs
    _ -> acc

-- Traverse only inferred declarations reachable through an
-- earlier read. A postorder traversal seeds each dependency before its
-- caller even when the declarations alternate in source order. The
-- explicit work list keeps long chains off the native call stack.
data Visit = Need String | Emit Stmt

forwardOrder :: Names -> Array Stmt -> Array Stmt
forwardOrder roots body =
  let add entries stmt = case stmt of
        Function _ name _ _ TInfer _ _ -> Map.insert name stmt entries
        Var _ "const" name TInfer _ -> Map.insert name stmt entries
        _ -> entries
      functions = foldl add Map.empty body
      candidates = Map.keys functions
      need name queue = Cons (Need name) queue
      visit seen queue order = case queue of
        Nil -> A.fromFoldable (List.reverse order)
        Cons (Emit stmt) rest -> visit seen rest (Cons stmt order)
        Cons (Need name) rest | Set.member name seen -> visit seen rest order
        Cons (Need name) rest -> case Map.lookup name functions of
          Nothing -> visit seen rest order
          Just stmt ->
            let refs = names (statements candidates (Names Set.empty) [stmt])
            in visit (Set.insert name seen) (foldr need (Cons (Emit stmt) rest) refs) order
  in visit Set.empty (foldr need Nil roots) Nil

-- A captured binding without an initializer can only become assigned
-- through a write. One pass over its scope finds all possible writes,
-- including those in closures invoked after their declaration.
assignFlags :: WalkFlags
assignFlags = { dot: false, assign: true, plain: false }

plainAssignFlags :: WalkFlags
plainAssignFlags = { dot: false, assign: false, plain: true }

assignments :: Array Stmt -> Names
assignments body =
  if A.null body then Set.empty
  else names (visitStatementsWith assignFlags Set.empty (Assigned false Set.empty) body)

-- Plain assignments (and destructuring/for-in/for-of targets) can initialize
-- an unassigned variable. Compound assignments (+=, |=, ++, --) read first.
plainAssignments :: Array Stmt -> Names
plainAssignments body =
  if A.null body then Set.empty
  else names (visitStatementsWith plainAssignFlags Set.empty (Assigned true Set.empty) body)

-- A closure preserves a narrowed variable only after its last write.
-- A write inside another function has no fixed invocation position.
lastWrites :: Names -> Array Stmt -> Map.Map String Int
lastWrites candidates body = (lastWritesTracked candidates body).writes

writeFlags :: WalkFlags
writeFlags = { dot: false, assign: false, plain: false }

addWrite :: Boolean -> Names -> { writes :: Map.Map String Int, last :: Int } -> Expr -> { writes :: Map.Map String Int, last :: Int }
addWrite nested locals acc = case _ of
  Identifier at name ->
    if Set.member name locals
    then acc { writes = Map.insertWith max name (if nested then 2147483647 else at) acc.writes }
    else acc
  Member _ _ _ -> acc
  Index _ _ _ -> acc
  target ->
    let add seen b
          | not (Set.member b.name locals) = seen
          | otherwise = Map.insertWith max b.name (if nested then 2147483647 else b.at) seen
    in acc { writes = foldl add acc.writes (bindings target) }

writeScanStmts :: Boolean -> Names -> { writes :: Map.Map String Int, last :: Int } -> Array Stmt -> { writes :: Map.Map String Int, last :: Int }
writeScanStmts nested locals init body
  | Set.isEmpty locals || A.null body = init
  | otherwise = go 0 init
  where
  n = A.length body
  go i acc
    | i >= n = acc
    | otherwise = case A.index body i of
        Nothing -> acc
        Just s -> go (i + 1) (writeScanStmt nested locals acc s)

writeScanBlock :: Boolean -> Names -> { writes :: Map.Map String Int, last :: Int } -> Array Stmt -> { writes :: Map.Map String Int, last :: Int }
writeScanBlock nested locals init body
  | Set.isEmpty locals || A.null body = init
  | otherwise = writeScanStmts nested (shadowAll locals body) init body

writeScanFn :: Names -> { writes :: Map.Map String Int, last :: Int } -> Array Param -> Array Stmt -> { writes :: Map.Map String Int, last :: Int }
writeScanFn locals acc ps body =
  let remove names p = case p.pattern of
        Just pattern -> withoutParameters names (bindings pattern)
        Nothing -> Set.delete p.name names
      available = foldl remove locals ps
      defaults a p = case p.pattern of
        Just pattern -> writeScanExpr true available a pattern
        Nothing -> a
  in if Set.isEmpty available then acc
     else writeScanBlock true available (foldl defaults acc ps) body

writeScanClass :: Boolean -> Names -> { writes :: Map.Map String Int, last :: Int } -> ClassDecl -> { writes :: Map.Map String Int, last :: Int }
writeScanClass nested locals acc cls =
  let start = case cls.baseExpression of
        Just base -> writeScanExpr nested locals acc base
        Nothing -> acc
      goDecs j arr cur
        | j >= A.length arr = cur
        | otherwise = case A.index arr j of
            Nothing -> cur
            Just d -> goDecs (j + 1) arr (writeScanExpr nested locals cur d.value)
      decorated = goDecs 0 cls.decorators start
      inner = Set.delete "super" locals
      goMembers j cur
        | j >= A.length cls.members = cur
        | otherwise = case A.index cls.members j of
            Nothing -> cur
            Just m ->
              let refs = goDecs 0 m.decorators cur
                  usedKey = case m.keyExpr of
                    Just key | not m.abstract -> writeScanExpr nested locals refs key
                    _ -> refs
              in goMembers (j + 1) (writeScanExpr nested inner usedKey m.value)
      goBlocks j cur
        | j >= A.length cls.staticBlocks = cur
        | otherwise = case A.index cls.staticBlocks j of
            Nothing -> cur
            Just b -> goBlocks (j + 1) (writeScanBlock nested inner cur b.body)
  in goBlocks 0 (goMembers 0 decorated)

writeScanStmt :: Boolean -> Names -> { writes :: Map.Map String Int, last :: Int } -> Stmt -> { writes :: Map.Map String Int, last :: Int }
writeScanStmt nested locals acc = case _ of
  Destructure _ pattern _ e -> writeScanExpr nested locals (writeScanExpr nested locals acc e) pattern
  Var _ _ _ _ e -> writeScanExpr nested locals acc e
  Expression e -> writeScanExpr nested locals acc e
  Return _ e -> writeScanExpr nested locals acc e
  Block items -> writeScanBlock nested locals acc items
  Function _ _ _ ps _ _ items -> writeScanFn locals acc ps items
  Labelled _ _ item -> writeScanStmt nested locals acc item
  Switch subject clauses ->
    let afterSubject = writeScanExpr nested locals acc subject
        swLocals = foldl (\l clause -> shadowAll l clause.body) locals clauses
    in if Set.isEmpty swLocals then afterSubject
       else foldl (\a clause -> writeScanStmts nested swLocals (writeScanExpr nested swLocals a clause.test) clause.body) afterSubject clauses
  Try attempt handler cleanup ->
    let tried = writeScanBlock nested locals acc attempt
        caught = case handler of
          Nothing -> tried
          Just h ->
            let hNames = Set.delete h.name locals
            in writeScanBlock nested hNames (writeScanExpr nested hNames tried h.init) h.body
    in writeScanBlock nested locals caught cleanup
  Throw value -> writeScanExpr nested locals acc value
  Loop init test step items ->
    let loopLocals = shadowAll locals init
    in if Set.isEmpty loopLocals then acc
       else
         let a1 = writeScanStmts nested loopLocals acc init
             a2 = writeScanExpr nested loopLocals (writeScanExpr nested loopLocals a1 test.expr) step
         in writeScanBlock nested loopLocals a2 items
  ForEach _ _ storage target declarations collection items ->
    if storage == "" then
      let assigned = addWrite nested locals acc target
          after = writeScanExpr nested locals (writeScanExpr nested locals assigned target) collection
      in writeScanBlock nested locals after items
    else
      let feLocals = shadowAll locals declarations
      in if Set.isEmpty feLocals then acc
         else
           let a1 = writeScanStmts nested feLocals acc declarations
               a2 = writeScanExpr nested feLocals a1 collection
           in writeScanBlock nested feLocals a2 items
  If cond yes no -> writeScanBlock nested locals (writeScanBlock nested locals (writeScanExpr nested locals acc cond.expr) yes) no
  Class cls | not cls.ambient -> writeScanClass nested locals acc cls
  _ -> acc

writeScanExprs :: Boolean -> Names -> { writes :: Map.Map String Int, last :: Int } -> Array Expr -> { writes :: Map.Map String Int, last :: Int }
writeScanExprs nested locals init xs = go 0 init
  where
  n = A.length xs
  go i acc
    | i >= n = acc
    | otherwise = case A.index xs i of
        Nothing -> acc
        Just x -> go (i + 1) (writeScanExpr nested locals acc x)

writeScanExpr :: Boolean -> Names -> { writes :: Map.Map String Int, last :: Int } -> Expr -> { writes :: Map.Map String Int, last :: Int }
writeScanExpr nested locals acc = case _ of
  Identifier _ _ -> acc
  Literal _ _ _ -> acc
  TemplateObject _ -> acc
  Missing _ -> acc
  Member _ obj _ -> writeScanExpr nested locals acc obj
  Call _ fn _ args -> writeScanExprs nested locals (writeScanExpr nested locals acc fn) args
  Binary _ _ op x y ->
    let assigned = if op == "=" || isCompoundAssign op then addWrite nested locals acc x else acc
    in writeScanExpr nested locals (writeScanExpr nested locals assigned x) y
  Unary _ op x | isUpdate op -> writeScanExpr nested locals (addWrite nested locals acc x) x
  Unary _ _ x -> writeScanExpr nested locals acc x
  Index _ obj key -> writeScanExpr nested locals (writeScanExpr nested locals acc obj) key
  Optional value -> writeScanExpr nested locals acc value
  Chain _ _ value -> writeScanExpr nested locals acc value
  Conditional _ cond yes no -> writeScanExpr nested locals (writeScanExpr nested locals (writeScanExpr nested locals acc cond) yes) no
  Template _ template -> writeScanExprs nested locals acc template.values
  Spread _ value -> writeScanExpr nested locals acc value
  ArrayLit _ vs -> writeScanExprs nested locals acc vs
  New _ fn _ args -> writeScanExprs nested locals (writeScanExpr nested locals acc fn) args
  Cast _ x _ -> writeScanExpr nested locals acc x
  Satisfies _ x _ -> writeScanExpr nested locals acc x
  Instantiation _ x _ -> writeScanExpr nested locals acc x
  ObjectLit _ fields -> goFields 0 acc
    where
    n = A.length fields
    goFields i cur
      | i >= n = cur
      | otherwise = case A.index fields i of
          Nothing -> cur
          Just p ->
            let next = case p.keyExpr of
                  Just key -> writeScanExpr nested locals (writeScanExpr nested locals cur key) p.value
                  Nothing -> case p.value of
                    Identifier _ _ | p.at == firstId p.value -> cur
                    Binary _ _ "=" (Identifier at _) rhs | at == p.at -> writeScanExpr nested locals cur rhs
                    _ -> writeScanExpr nested locals cur p.value
            in goFields (i + 1) next
    firstId (Identifier at _) = at
    firstId _ = -1
  ClassExpr _ cls ->
    if cls.ambient then acc
    else
      let clsLocals = if cls.name == "" then locals else Set.delete cls.name locals
      in if Set.isEmpty clsLocals then acc else writeScanClass nested clsLocals acc cls
  Arrow at _ ps _ spec body ->
    let scope = case spec.self of
          Just id -> Set.delete id.name locals
          _ -> locals
    in writeScanFn scope (acc { last = max acc.last at }) ps body

lastWritesTracked :: Names -> Array Stmt -> { writes :: Map.Map String Int, last :: Int }
lastWritesTracked candidates body
  | Set.isEmpty candidates || A.null body = { writes: Map.empty, last: 0 }
  | otherwise = foldl (scan candidates) { writes: Map.empty, last: 0 } body
  where
  -- A write in a compound statement precludes preserving an outer
  -- narrowing anywhere inside that statement. Only closure creation
  -- sites query these positions, so the last such site suffices.
  -- An ordinary nested block introduces scope without grouping writes.
  scan names acc (Block items) =
    let inner = shadowAll names items
    in if Set.isEmpty inner then acc else foldl (scan inner) acc items
  scan names acc (Try attempt handler cleanup) =
    let innerAttempt = shadowAll names attempt
        attemptRes = if Set.isEmpty innerAttempt then { writes: Map.empty, last: 0 }
                     else foldl (scan innerAttempt) { writes: Map.empty, last: 0 } attempt
        handlerW = case handler of
          Nothing -> { writes: Map.empty, last: attemptRes.last }
          Just h ->
            let hNames = Set.delete h.name names
            in writeScanBlock false hNames (writeScanExpr false hNames { writes: Map.empty, last: attemptRes.last } h.init) h.body
        tailW = writeScanBlock false names handlerW cleanup
        fullLast = max attemptRes.last tailW.last
        merged = if Map.isEmpty tailW.writes then attemptRes.writes
                 else Map.unionWith max attemptRes.writes (map (max fullLast) tailW.writes)
    in { writes: Map.unionWith max acc.writes merged, last: max acc.last fullLast }
  scan names acc item
    | Set.isEmpty names = acc
    | otherwise =
        let res = writeScanStmt false names { writes: Map.empty, last: 0 } item
            writes' = if Map.isEmpty res.writes then acc.writes
                      else Map.unionWith max acc.writes (map (max res.last) res.writes)
        in { writes: writes', last: max acc.last res.last }

ifBranchLastWrites :: Names -> Stmt -> Array Stmt -> Array Stmt -> { full :: Map.Map String Int, yes :: Map.Map String Int, no :: Map.Map String Int }
ifBranchLastWrites candidates stmt yes no = case stmt of
  If cond _ _ | not (A.any declares yes || A.any declares no) ->
    if Set.isEmpty candidates then { full: Map.empty, yes: Map.empty, no: Map.empty }
    else
      let condW = writeScanExpr false candidates { writes: Map.empty, last: 0 } cond.expr
          yesRes = lastWritesTracked candidates yes
          noRes = lastWritesTracked candidates no
          fullLast = max condW.last (max yesRes.last noRes.last)
          combined = Map.unionWith max condW.writes (Map.unionWith max yesRes.writes noRes.writes)
          full = if Map.isEmpty combined then Map.empty else map (max fullLast) combined
      in { full, yes: yesRes.writes, no: noRes.writes }
  _ ->
    { full: lastWrites candidates [stmt]
    , yes: lastWrites candidates yes
    , no: lastWrites candidates no
    }
  where
  declares = case _ of
    Destructure _ _ _ _ -> true
    Var _ _ _ _ _ -> true
    Class _ -> true
    Function _ _ _ _ _ _ _ -> true
    _ -> false

recordWrite :: Names -> Uses -> Expr -> Uses
recordWrite locals (Writes nested at found) target = case target of
  Identifier pos name ->
    if Set.member name locals
    then Writes nested at (Map.insertWith max name (if nested then 2147483647 else pos) found)
    else Writes nested at found
  Member _ _ _ -> Writes nested at found
  Index _ _ _ -> Writes nested at found
  _ ->
    let add seen b
          | not (Set.member b.name locals) = seen
          | otherwise = Map.insertWith max b.name (if nested then 2147483647 else b.at) seen
    in Writes nested at (foldl add found (bindings target))
recordWrite _ (Assigned plain found) target = case target of
  Identifier _ name -> Assigned plain (Set.insert name found)
  Member _ _ _ -> Assigned plain found
  Index _ _ _ -> Assigned plain found
  _ -> Assigned plain (foldl (\acc b -> Set.insert b.name acc) found (bindings target))
recordWrite locals (Names found) target | Set.member "=" locals || Set.member ":=" locals = case target of
  Identifier _ name -> Names (Set.insert name found)
  Member _ _ _ -> Names found
  Index _ _ _ -> Names found
  _ -> Names (foldl (\acc b -> Set.insert b.name acc) found (bindings target))
recordWrite _ used _ = used

shadow :: Names -> Stmt -> Names
shadow available = case _ of
  Destructure _ pattern _ _ -> withoutParameters available (bindings pattern)
  Var _ _ n _ _ -> Set.delete n available
  Class cls -> Set.delete cls.name available
  Function _ n _ _ _ _ _ -> Set.delete n available
  _ -> available

type WalkFlags = { dot :: Boolean, assign :: Boolean, plain :: Boolean }

flagsFor :: Names -> WalkFlags
flagsFor locals =
  { dot: Set.member "." locals
  , assign: Set.member "=" locals
  , plain: Set.member ":=" locals
  }

statements :: Names -> Uses -> Array Stmt -> Uses
statements candidates used body =
  if A.null body then used
  else statementsWith (flagsFor candidates) candidates used body

statementsWith :: WalkFlags -> Names -> Uses -> Array Stmt -> Uses
statementsWith fl _ used@(Assigned _ _) body =
  if A.null body then used
  else visitStatementsWith fl Set.empty used body
statementsWith fl candidates (Enums collect outer found) body =
  if A.null body then Enums collect outer found
  else
    let local = collect body
        names = Set.union (Map.keys local) (shadowAll candidates body)
        scope = if Map.isEmpty local then outer else Map.union local outer
    in case visitStatementsWith fl names (Enums collect scope found) body of
         Enums _ _ reads -> Enums collect outer reads
         other -> other
statementsWith fl candidates used body =
  if A.null body then used
  else visitStatementsWith fl (shadowAll candidates body) used body

shadowAll :: Names -> Array Stmt -> Names
shadowAll init body
  | Set.isEmpty init = init
  | otherwise = go 0 init
  where
  n = A.length body
  go i acc
    | i >= n || Set.isEmpty acc = acc
    | otherwise = case A.index body i of
        Nothing -> acc
        Just s -> go (i + 1) (shadow acc s)

visitStatements :: Names -> Uses -> Array Stmt -> Uses
visitStatements locals used body =
  if A.null body then used
  else visitStatementsWith (flagsFor locals) locals used body

visitStmtWith :: WalkFlags -> Names -> Uses -> Stmt -> Uses
visitStmtWith fl locals acc = case _ of
  Destructure _ pattern _ e -> exprWith fl locals (exprWith fl locals acc e) pattern
  Var _ _ _ _ e -> exprWith fl locals acc e
  Expression e -> exprWith fl locals acc e
  Return _ e -> exprWith fl locals acc e
  Block nested -> statementsWith fl locals acc nested
  Function _ _ _ ps _ _ nested -> functionBodyWith fl locals acc ps nested
  Labelled _ _ nested -> visitStmtWith fl locals acc nested
  Switch subject clauses ->
    -- Labels and bodies share one lexical scope. The discriminant
    -- evaluates before entering that scope.
    let afterSubject = exprWith fl locals acc subject
    in case afterSubject of
      Enums _ _ _ ->
        let items = A.concatMap (\clause -> A.cons (Expression clause.test) clause.body) clauses
        in statementsWith fl locals afterSubject items
      Assigned _ _ ->
        foldl (\a clause -> visitStatementsWith fl Set.empty (exprWith fl Set.empty a clause.test) clause.body) afterSubject clauses
      _ ->
        let swLocals = foldl (\l clause -> shadowAll l clause.body) locals clauses
            skip = case afterSubject of
              Candidates _ _ -> false
              _ -> Set.isEmpty swLocals
        in if skip then afterSubject
           else foldl (\a clause -> visitStatementsWith fl swLocals (exprWith fl swLocals a clause.test) clause.body) afterSubject clauses
  Try attempt handler cleanup ->
    let tried = statementsWith fl locals acc attempt
        caught = case handler of
          Nothing -> tried
          Just h ->
            let names = Set.delete h.name locals
            in statementsWith fl names (exprWith fl names tried h.init) h.body
    in statementsWith fl locals caught cleanup
  Throw value -> exprWith fl locals acc value
  Loop init test step nested -> case acc of
    Enums _ _ _ ->
      statementsWith fl locals acc (init <> [Expression test.expr, Expression step, Block nested])
    Assigned _ _ ->
      let a1 = visitStatementsWith fl Set.empty acc init
          a2 = exprWith fl Set.empty (exprWith fl Set.empty a1 test.expr) step
      in visitStatementsWith fl Set.empty a2 nested
    _ ->
      let loopLocals = shadowAll locals init
          skip = case acc of
            Candidates _ _ -> false
            _ -> Set.isEmpty loopLocals
      in if skip then acc
         else
           let a1 = visitStatementsWith fl loopLocals acc init
               a2 = exprWith fl loopLocals (exprWith fl loopLocals a1 test.expr) step
           in statementsWith fl loopLocals a2 nested
  ForEach _ _ storage target declarations collection nested ->
    -- An assignment target writes existing names. Declaration
    -- patterns instead shadow names and may read outer defaults.
    if storage == "" then
      let assigned = case acc of
            Assigned _ _ -> recordWrite locals acc target
            Writes _ _ _ -> recordWrite locals acc target
            Names _ | fl.assign || fl.plain -> recordWrite locals acc target
            _ -> acc
          after = exprWith fl locals (exprWith fl locals assigned target) collection
      in statementsWith fl locals after nested
    else case acc of
      Enums _ _ _ ->
        statementsWith fl locals acc (declarations <> [Expression collection, Block nested])
      Assigned _ _ ->
        let a1 = visitStatementsWith fl Set.empty acc declarations
            a2 = exprWith fl Set.empty a1 collection
        in visitStatementsWith fl Set.empty a2 nested
      _ ->
        let feLocals = shadowAll locals declarations
            skip = case acc of
              Candidates _ _ -> false
              _ -> Set.isEmpty feLocals
        in if skip then acc
           else
             let a1 = visitStatementsWith fl feLocals acc declarations
                 a2 = exprWith fl feLocals a1 collection
             in statementsWith fl feLocals a2 nested
  If cond yes no -> statementsWith fl locals (statementsWith fl locals (exprWith fl locals acc cond.expr) yes) no
  Class cls | not cls.ambient -> visitClassWith fl locals acc cls
  _ -> acc

visitClassWith :: WalkFlags -> Names -> Uses -> ClassDecl -> Uses
visitClassWith fl locals acc cls =
  let start = case cls.baseExpression, cls.parent of
        Just base, _ -> exprWith fl locals acc base
        _, TNamed at name _ -> reference locals acc at false (fromMaybe name (A.head (split (Pattern ".") name)))
        _, _ -> acc
      decorated = foldExprs fl locals start (map _.value cls.decorators)
      nested = Set.delete "super" locals
      visitMember prior m =
        let refs = foldExprs fl locals prior (map _.value m.decorators)
            usedKey = case m.computed of
              _ | Just key <- m.keyExpr, not m.abstract -> exprWith fl locals refs key
              TQuery at root _ | not m.abstract -> reference locals refs at false root
              _ -> refs
        -- A nested class owns its own super calls.
        in exprWith fl nested usedKey m.value
      goMembers j r
        | j >= A.length cls.members = r
        | otherwise = case A.index cls.members j of
            Nothing -> r
            Just m -> goMembers (j + 1) (visitMember r m)
      goBlocks j r
        | j >= A.length cls.staticBlocks = r
        | otherwise = case A.index cls.staticBlocks j of
            Nothing -> r
            Just b -> goBlocks (j + 1) (statementsWith fl nested r b.body)
  in goBlocks 0 (goMembers 0 decorated)

visitStatementsWith :: WalkFlags -> Names -> Uses -> Array Stmt -> Uses
visitStatementsWith fl locals used body =
  let n = A.length body
      go i acc
        | i >= n = acc
        | otherwise = case A.index body i of
            Nothing -> acc
            Just s -> go (i + 1) (visitStmtWith fl locals acc s)
  in case used of
    Assigned _ _ -> go 0 used
    Candidates _ _ -> go 0 used
    Enums _ _ _ -> go 0 used
    _ | Set.isEmpty locals -> used
    _ -> go 0 used

functionBodyWith :: WalkFlags -> Names -> Uses -> Array Param -> Array Stmt -> Uses
functionBodyWith fl _ used@(Assigned _ _) ps body =
  let defaults acc p = case p.pattern of
        Just pattern -> exprWith fl Set.empty acc pattern
        Nothing -> acc
  in visitStatementsWith fl Set.empty (foldl defaults used ps) body
functionBodyWith fl locals used ps body =
  let remove names p = case p.pattern of
        Just pattern -> withoutParameters names (bindings pattern)
        Nothing -> Set.delete p.name names
      available = foldl remove locals ps
      defaults acc p = case p.pattern of
        Just pattern -> exprWith fl available acc pattern
        Nothing -> acc
      visit start = statementsWith fl available (foldl defaults start ps) body
  in case used of
    Writes nested at found -> case visit (Writes true at found) of
      Writes _ last after -> Writes nested last after
      _ -> used
    _ -> visit used

withoutParameters :: forall r. Names -> Array { name :: String | r } -> Names
withoutParameters = foldl (\acc p -> Set.delete p.name acc)

reference :: Names -> Uses -> Int -> Boolean -> String -> Uses
reference _ used@(Assigned _ _) _ _ _ = used
reference _ used@(Writes _ _ _) _ _ _ = used
reference _ used@(Candidates accept found) at _ name =
  if accept at name then Candidates accept (Set.insert name found) else used
reference locals used@(CandidatesIn accept found) at _ name =
  if Set.member name locals && not (Set.member name found) && accept at name
  then CandidatesIn accept (Set.insert name found) else used
reference locals used at shorthand name =
  if not (Set.member name locals) then used else case used of
    Names found -> Names (Set.insert name found)
    Sites found -> Sites (Cons { at, name, shorthand } found)
    Enums collect scope found -> Enums collect scope (Cons { at, name, values: scope } found)
    EnumsNoLocal scope found -> EnumsNoLocal scope (Cons { at, name, values: scope } found)
    _ -> used

isCompoundAssign :: String -> Boolean
isCompoundAssign = case _ of
  "+=" -> true
  "-=" -> true
  "*=" -> true
  "/=" -> true
  "%=" -> true
  "**=" -> true
  "&=" -> true
  "|=" -> true
  "^=" -> true
  "<<=" -> true
  ">>=" -> true
  ">>>=" -> true
  "&&=" -> true
  "||=" -> true
  "??=" -> true
  _ -> false

foldExprs :: WalkFlags -> Names -> Uses -> Array Expr -> Uses
foldExprs fl locals init xs = go 0 init
  where
  n = A.length xs
  go i acc
    | i >= n = acc
    | otherwise = case A.index xs i of
        Nothing -> acc
        Just x -> go (i + 1) (exprWith fl locals acc x)

expr :: Names -> Uses -> Expr -> Uses
expr locals used e = exprWith (flagsFor locals) locals used e

exprWith :: WalkFlags -> Names -> Uses -> Expr -> Uses
exprWith fl locals used e = case e of
    Identifier at name -> reference locals used at false name
    Template _ template -> foldExprs fl locals used template.values
    ObjectLit _ fields -> goFields 0 used
      where
      n = A.length fields
      goFields i acc
        | i >= n = acc
        | otherwise = case A.index fields i of
            Nothing -> acc
            Just p ->
              let next = case p.computed of
                    _ | Just key <- p.keyExpr -> exprWith fl locals (exprWith fl locals acc key) p.value
                    TQuery at root _ -> exprWith fl locals (reference locals acc at false root) p.value
                    _ | Identifier at name <- p.value, at == p.at -> reference locals acc at true name
                    _ | Binary _ _ "=" (Identifier at name) rhs <- p.value, at == p.at -> exprWith fl locals (reference locals acc at true name) rhs
                    _ -> exprWith fl locals acc p.value
              in goFields (i + 1) next
    Spread _ value -> exprWith fl locals used value
    ArrayLit _ values -> foldExprs fl locals used values
    ClassExpr _ cls ->
      if cls.ambient then used
      else case used of
        Assigned _ _ -> visitClassWith fl Set.empty used cls
        _ ->
          let clsLocals = if cls.name == "" then locals else Set.delete cls.name locals
              skip = case used of
                Candidates _ _ -> false
                Enums _ _ _ -> false
                _ -> Set.isEmpty clsLocals
          in if skip then used else visitClassWith fl clsLocals used cls
    New _ fn _ args -> foldExprs fl locals (exprWith fl locals used fn) args
    Call _ fn _ args -> foldExprs fl locals (exprWith fl locals used fn) args
    Optional value -> exprWith fl locals used value
    Chain _ _ value -> exprWith fl locals used value
    Member _ obj _ ->
      let refs = exprWith fl locals used obj
      in if fl.dot then case pathOf e of
        Just key | Set.member key.root locals -> reference locals refs (-1) false key.path
        _ -> refs
      else refs
    Index _ obj key -> exprWith fl locals (exprWith fl locals used obj) key
    Unary _ op x | isUpdate op ->
      let next = if fl.plain then used else recordWrite locals used x
      in exprWith fl locals next x
    Unary _ _ x -> exprWith fl locals used x
    Binary _ _ op x y ->
      let assigned = case used of
            Assigned plain _ -> update (not plain)
            Writes _ _ _ -> update true
            Names _ | fl.assign -> update true
            Names _ | fl.plain -> update false
            _ -> used
          update compound
            | op == "=" || (compound && isCompoundAssign op) =
                recordWrite locals used x
            | otherwise = used
      in exprWith fl locals (exprWith fl locals assigned x) y
    Conditional _ cond yes no -> exprWith fl locals (exprWith fl locals (exprWith fl locals used cond) yes) no
    Arrow at _ ps _ spec body ->
      let scope = case spec.self of
            Just id -> Set.delete id.name locals
            _ -> locals
          seen = case used of
            Writes nested pos found -> Writes nested (max pos at) found
            _ -> used
      in functionBodyWith fl scope seen ps body
    Cast _ x _ -> exprWith fl locals used x
    Satisfies _ x _ -> exprWith fl locals used x
    Instantiation _ x _ -> exprWith fl locals used x
    Literal _ _ _ -> used
    TemplateObject _ -> used
    Missing _ -> used
