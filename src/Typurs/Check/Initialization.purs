module Typurs.Check.Initialization (analyze, analyzeWith, inferFields, inferFieldsCached, Analysis) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, maybe)
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Typurs.Check.Relation (assignable, fieldsOfMember)
import Typurs.Check.FieldWrites (Writes)
import Typurs.Check.Scope (findValue, Context, foldVars, isEnum)
import Typurs.Check.Types (Definition(..), Definitions, diagnostic, first, inferred, lookupDef, queryKey, resolve, unquote)
import Typurs.Memo (sameTypeRef)
import Typurs.Pattern (bindings)
import Typurs.Syntax (LiteralOrigin(..), ClassDecl, ClassMember, Diagnostic, Expr(..), FieldKind(..), Stmt(..), Type(..))

type Analysis =
  { pending :: Set.Set Int
  , errors :: Array Diagnostic
  , dependencies :: Map.Map Int (Array Int)
  , softDependencies :: Map.Map Int (Array Int)
  }

data Key = Property String | SymbolKey Int String

derive instance eqKey :: Eq Key

-- Only a singleton known at the declaration can identify a named field.
-- Symbols use their declaration and origin, even across imports.
keyOf :: Type -> Maybe Key
keyOf = case _ of
  TLiteral raw TString -> Just (Property (unquote raw))
  TLiteral raw TNumber -> Just (Property raw)
  TUnique at owner -> Just (SymbolKey at owner)
  TEnumMember _ _ { literal: Just raw } _ -> Just (Property (unquote raw))
  _ -> Nothing

type Locals = Map.Map String { stable :: Boolean, key :: Maybe Key, initializer :: Maybe Key }

-- Store source positions so a quoted "#x" and a private #x never share
-- an initialization state. A return completes a construction, a throw does
-- not. Both end the path on which later assignments could take effect.
type Flow =
  { locals :: Locals
  , pending :: Set.Set Int, returned :: Set.Set Int, exits :: Boolean
  , beforeSuper :: Boolean, callsSuper :: Boolean
  , errors :: Array Diagnostic, reads :: Set.Set Int
  }

start :: Flow
start = { locals: Map.empty, pending: Set.empty, returned: Set.empty, exits: false, beforeSuper: false
        , callsSuper: false, errors: [], reads: Set.empty }

merge :: Flow -> Flow -> Flow
merge a b =
  let live s = if s.exits then Set.empty else s.pending
  in { locals: a.locals, pending: Set.union (live a) (live b), returned: Set.union a.returned b.returned
     , exits: a.exits && b.exits, beforeSuper: (not a.exits && a.beforeSuper) || (not b.exits && b.beforeSuper)
     , callsSuper: a.callsSuper || b.callsSuper, errors: a.errors <> b.errors
     , reads: Set.union a.reads b.reads }

analyze :: Context -> Definitions -> ClassDecl -> Maybe ClassMember -> Array Stmt -> Writes -> Analysis
analyze = analyzeWith Nothing

analyzeWith :: Maybe (Set.Set String) -> Context -> Definitions -> ClassDecl -> Maybe ClassMember -> Array Stmt -> Writes -> Analysis
analyzeWith mbInheritedAbstract env defs cls constructor body writes =
  let isDefiniteNonUndefined d = case _ of
        TString -> true
        TNumber -> true
        TBoolean -> true
        TBigInt -> true
        TSymbol -> true
        TNull -> true
        TNever -> true
        TLiteral _ _ -> true
        TEnumMember _ _ _ _ -> true
        TUnique _ _ -> true
        TTemplate _ _ -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        TFunction _ _ _ -> true
        TObject _ -> true
        TNonPrimitive -> true
        TNonNullUnknown -> true
        TIntersection parts | d < 4 -> A.any (isDefiniteNonUndefined (d + 1)) parts
        TNamed at nm _ | d < 4 ->
          if at == -2 && (nm == "Array" || nm == "ReadonlyArray" || nm == "Promise" || nm == "PromiseLike"
            || nm == "Map" || nm == "ReadonlyMap" || nm == "Set" || nm == "ReadonlySet"
            || nm == "WeakMap" || nm == "WeakSet" || nm == "RegExp" || nm == "Date" || nm == "Error"
            || nm == "Object" || nm == "Function") then true
          else case lookupDef nm defs of
            Just (AliasBody _ _ _ _ true) -> true
            Just (AliasBody _ inner _ _ false) -> isDefiniteNonUndefined (d + 1) inner
            _ -> false
        _ -> false
      isDefiniteUndefined = case _ of
        TAny -> true
        TUnknown -> true
        TUndefined -> true
        TVoid -> true
        _ -> false
      acceptsUndefined ty
        | isDefiniteUndefined ty = true
        | isDefiniteNonUndefined 0 ty = false
        | TUnion parts <- ty =
            if A.any isDefiniteUndefined parts then true
            else if not (A.null parts) && A.all (isDefiniteNonUndefined 0) parts then false
            else assignable defs TUndefined ty
        | otherwise = assignable defs TUndefined ty
      hasUnannotatedField = A.any (\m -> not m.method && inferred m.indexKey && inferred m.ty) cls.members
      required m = m.parameter < 0 && not cls.ambient && not m.isStatic && not m.method && not m.declared &&
        not m.abstract && inferred m.indexKey && not m.optional && not m.definite &&
        missing m.value && not (acceptsUndefined m.ty)
      pending = Set.fromFoldable (map _.at (A.filter required cls.members))
      derived = case cls.parent of
        TInfer -> false
        TNamed _ "null" _ -> false
        _ -> case constructor of
          Just { value: Arrow _ _ _ _ _ _ } -> true
          _ -> false
      -- Defaults run before a derived constructor can call super().
      -- A deferred arrow or nested class has its own execution point.
      defaults = case constructor of
        Just { value: Arrow _ _ ps _ _ _ } ->
          let checkDefault p = case p.pattern of
                Just (Binary _ _ "=" _ rhs) ->
                  let prop = A.find (\m -> m.parameter >= 0 && m.at == p.at) cls.members
                      result = expression (map site prop) (start { beforeSuper = derived }) rhs
                      add d = if d.code == 17011 then [diagnostic d.at 2336 "'super' cannot be referenced in constructor arguments.", d] else [d]
                  in A.concatMap add result.errors
                _ -> []
          in A.concatMap checkDefault ps
        _ -> []
      params = case constructor of
        Just { value: Arrow _ _ ps _ _ _ } ->
          let add locals p = case p.pattern of
                Just pattern -> hidePattern locals pattern
                Nothing -> Map.insert p.name { stable: false, initializer: Nothing, key: declaredKey locals p.ty } locals
          in foldl add Map.empty ps
        _ -> Map.empty
      shadows = foldl (foldVars (\local _ name _ -> hide name local)) params body
      end = block Nothing (start { pending = pending, beforeSuper = derived, locals = shadows }) body
      static b =
        let source = Just { at: b.at, parameter: -1, isStatic: true }
        in (block source start b.body).errors
      requiredCall = case constructor of
        Just m | derived && not end.callsSuper ->
          [diagnostic m.at 2377 "Constructors for derived classes must contain a 'super' call."]
        _ -> []
      remaining = if end.exits then end.returned else Set.union end.pending end.returned
      field acc m
        | missing m.value, Just entry <- Map.lookup m.at writes =
            let add known source = Set.union known (expression (Just (site m)) start source.value).reads
                reads = foldl add (foldl add Set.empty (Map.values entry.sources)) (Map.values entry.elements)
                addSoft known source = Set.union known (deferredReads (site m) source.value)
                rawSoft = if not hasUnannotatedField then Set.empty
                          else foldl addSoft (foldl addSoft Set.empty (Map.values entry.sources)) (Map.values entry.elements)
                soft = if Set.isEmpty rawSoft then Set.empty
                       else if Set.isEmpty reads then rawSoft
                       else Set.difference rawSoft reads
                deps = if Set.isEmpty reads then acc.dependencies
                       else Map.insert m.at (Set.toUnfoldable reads) acc.dependencies
                softDeps = if Set.isEmpty soft then acc.softDependencies
                           else Map.insert m.at (Set.toUnfoldable soft) acc.softDependencies
            in acc { dependencies = deps, softDependencies = softDeps }
        | m.method || missing m.value = acc
        | otherwise =
            let result = expression (Just (site m)) start m.value
                rawSoft = if not hasUnannotatedField then Set.empty else deferredReads (site m) m.value
                soft = if Set.isEmpty rawSoft then Set.empty
                       else if Set.isEmpty result.reads then rawSoft
                       else Set.difference rawSoft result.reads
                deps = if Set.isEmpty result.reads then acc.dependencies
                       else Map.insert m.at (Set.toUnfoldable result.reads) acc.dependencies
                softDeps = if Set.isEmpty soft then acc.softDependencies
                           else Map.insert m.at (Set.toUnfoldable soft) acc.softDependencies
            in acc { errors = acc.errors <> result.errors, dependencies = deps, softDependencies = softDeps }
  in foldl field { pending: remaining, errors: defaults <> requiredCall <> end.errors <> A.concatMap static cls.staticBlocks, dependencies: Map.empty, softDependencies: Map.empty } cls.members
  where
  -- Unannotated sibling fields referenced inside arrow/function callbacks in a
  -- field initializer do not trigger eager TS2729, but their inferred types
  -- must still be resolved before checking the callback body.
  deferredReads current = exprReads false
    where
    addMember obj name acc =
      let recv = receiver obj
          isStaticRecv = recv == cls.name
      in if (recv == "this" && not current.isStatic) || (isStaticRecv && current.isStatic) then
           case A.find (\m -> m.isStatic == isStaticRecv && inferred m.indexKey && fieldKey m == Just (Property name)) cls.members of
             Just target | not target.method && target.at /= current.at && inferred target.ty -> Set.insert target.at acc
             _ -> acc
         else acc
    exprReads insideFn e = case e of
      Arrow _ _ ps _ _ stmts ->
        let fromParams = foldl (\acc p -> case p.pattern of
              Nothing -> acc
              Just pat -> Set.union acc (exprReads true pat)) Set.empty ps
        in foldl (\acc s -> Set.union acc (stmtReads s)) fromParams stmts
      Member _ obj name ->
        let base = exprReads insideFn obj
        in if insideFn then addMember obj name base else base
      Index _ obj key -> Set.union (exprReads insideFn obj) (exprReads insideFn key)
      Binary _ _ _ a b -> Set.union (exprReads insideFn a) (exprReads insideFn b)
      Conditional _ c a b -> Set.union (exprReads insideFn c) (Set.union (exprReads insideFn a) (exprReads insideFn b))
      Call _ fn _ args -> foldl (\acc a -> Set.union acc (exprReads insideFn a)) (exprReads insideFn fn) args
      New _ fn _ args -> foldl (\acc a -> Set.union acc (exprReads insideFn a)) (exprReads insideFn fn) args
      ObjectLit _ props -> foldl (\acc p -> Set.union acc (Set.union (maybe Set.empty (exprReads insideFn) p.keyExpr) (exprReads insideFn p.value))) Set.empty props
      ArrayLit _ items -> foldl (\acc x -> Set.union acc (exprReads insideFn x)) Set.empty items
      Template _ tpl -> foldl (\acc x -> Set.union acc (exprReads insideFn x)) Set.empty tpl.values
      Unary _ _ x -> exprReads insideFn x
      Cast _ x _ -> exprReads insideFn x
      Satisfies _ x _ -> exprReads insideFn x
      Instantiation _ x _ -> exprReads insideFn x
      Optional x -> exprReads insideFn x
      Chain _ _ x -> exprReads insideFn x
      Spread _ x -> exprReads insideFn x
      _ -> Set.empty
    stmtReads = case _ of
      Expression e -> exprReads true e
      Var _ _ _ _ e -> exprReads true e
      Destructure _ _ _ e -> exprReads true e
      Return _ e -> exprReads true e
      Throw e -> exprReads true e
      Block xs -> foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty xs
      If c t f -> Set.union (exprReads true c.expr) (Set.union (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty t) (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty f))
      Loop ini c upd b -> Set.union (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty ini)
        (Set.union (exprReads true c.expr) (Set.union (exprReads true upd) (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty b)))
      ForEach _ _ _ _ ini col b -> Set.union (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty ini)
        (Set.union (exprReads true col) (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty b))
      Switch d cs -> foldl (\acc cl -> Set.union acc (Set.union (exprReads true cl.test) (foldl (\a s -> Set.union a (stmtReads s)) Set.empty cl.body))) (exprReads true d) cs
      Try b mc f -> Set.union (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty b)
        (Set.union (maybe Set.empty (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty <<< _.body) mc)
          (foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty f))
      Function _ _ _ _ _ _ b -> foldl (\acc s -> Set.union acc (stmtReads s)) Set.empty b
      Labelled _ _ s -> stmtReads s
      _ -> Set.empty
  isInheritedAbstract name = case mbInheritedAbstract of
    Just s -> not (Set.isEmpty s) && Set.member name s
    Nothing -> case cls.parent of
      TInfer -> false
      TNamed _ "null" _ -> false
      _ -> case fieldsOfMember defs name cls.parent of
        Nothing -> false
        Just fs -> A.any (\f -> f.name == name && case f.kind of
          ClassProperty _ _ info -> info.abstract && not info.method
          _ -> false) fs
  hasComputedQueryMember = A.any (\m -> case m.computed of
    TQuery _ _ _ -> true
    _ -> false) cls.members
  membersByName =
    if A.length cls.members < 12 || hasComputedQueryMember then Map.empty
    else foldl (\acc m ->
      if inferred m.indexKey && (not m.method || (m.isStatic && m.accessor /= ""))
      then Map.insertWith (<>) m.name [m] acc
      else acc) Map.empty cls.members
  findAccessMember static private key =
    let scan arr = go 0
          where
          n = A.length arr
          go i
            | i >= n = Nothing
            | otherwise = case A.index arr i of
                Nothing -> Nothing
                Just m ->
                  if (not m.method || static && m.accessor /= "") &&
                     inferred m.indexKey && m.isStatic == static &&
                     (m.access == "private-id") == private && fieldKey m == Just key
                  then Just m
                  else go (i + 1)
    in case key of
      Property name | not (Map.isEmpty membersByName) ->
        case Map.lookup name membersByName of
          Just bucket -> scan bucket
          Nothing -> Nothing
      _ -> scan cls.members
  site m = { at: m.at, parameter: m.parameter, isStatic: m.isStatic }
  missing (Missing _) = true
  missing _ = false
  receiver = case _ of
    Optional x -> receiver x
    Cast _ x _ -> receiver x
    Identifier _ name -> name
    _ -> ""

  hide name = Map.insert name { stable: false, initializer: Nothing, key: Nothing }
  hidePattern locals pattern = foldl (\acc b -> hide b.name acc) locals (bindings pattern)
  shadow locals = case _ of
    Var _ _ name _ _ -> hide name locals
    Destructure _ pattern _ _ -> hidePattern locals pattern
    Function _ name _ _ _ _ _ -> hide name locals
    Class c -> hide c.name locals
    _ -> locals

  -- A local query must not pick up a hidden outer symbol from defs.
  declaredKey locals ty = case ty of
    TInfer -> Nothing
    TQuery _ name path | Just local <- Map.lookup name locals ->
      if A.null path then local.key else Nothing
    _ -> keyOf (resolve defs ty)

  -- A const initializer may name another constant. Parameter and mutable
  -- bindings can identify a read but cannot establish a definite write.
  indexKey locals write value = case value of
    Literal _ raw TString -> Just (Property (unquote raw))
    Literal _ raw TNumber -> Just (Property raw)
    _ -> entity [] value
    where
    entity path (Member _ parent child) = entity (A.cons child path) parent
    entity path (Identifier at name) = case Map.lookup name locals of
      Just local | A.null path && not write -> local.key
      Just local | A.null path && local.stable -> local.initializer
      Just _ | A.null path || not write -> Nothing
      -- A qualified write resolves its prefix in the namespace space,
      -- independently of a same-named local value.
      _ -> case findValue name env of
        Just b | write && A.null path, WidenedKey ty <- b.origin -> keyOf ty
        Just b | A.null path ->
          if not write || b.storage == "const" || b.storage == "ambient" || b.storage == "import"
          then keyOf (resolve defs b.declared) else Nothing
        Just b | not write || b.storage == "namespace" || b.storage == "import" || isEnum b.storage ->
          let table = Map.insert (queryKey name) (AliasBody [] b.declared b.at b.level false) defs
          in keyOf (resolve table (TQuery at name path))
        Nothing | not write -> keyOf (resolve defs (TQuery at name path))
        _ -> Nothing
    entity _ _ = Nothing
  fieldKey m = case m.computed of
    query@(TQuery _ _ _) -> keyOf (resolve defs query)
    _ -> Just (Property m.name)
  block source state stmts
    | A.null stmts = state
    | otherwise =
        let local = state { locals = foldl shadow state.locals stmts }
        in (visitStmts source local stmts) { locals = state.locals }

  visitStmts source init stmts = go 0 init
    where
    n = A.length stmts
    go i acc
      | i >= n = acc
      | otherwise = case A.index stmts i of
          Nothing -> acc
          Just s -> go (i + 1) (statement source acc s)

  visitExprs source init xs = go 0 init
    where
    n = A.length xs
    go i acc
      | i >= n = acc
      | otherwise = case A.index xs i of
          Nothing -> acc
          Just x -> go (i + 1) (expression source acc x)

  -- Initializers execute in source order. Even when a base class created
  -- a property of the same name, a derived declaration owns a fresh field.
  access source write dot at obj key state =
    let root = receiver obj
    in if root /= "this" && root /= cls.name then state
       else
         let static = root == cls.name || case source of
               Just current -> current.isStatic
               Nothing -> false
             private = case key of
               Property name -> dot && CU.take 1 name == "#"
               _ -> false
         in case findAccessMember static private key of
           Nothing -> case key of
             Property name | not static && dot && isInheritedAbstract name ->
               state { errors = A.snoc state.errors (diagnostic at 2715
                 ("Abstract property '" <> name <> "' in class '" <> cls.name <> "' cannot be accessed in the constructor.")) }
             _ -> state
           Just target ->
             let name = target.name
                 problem code text = [diagnostic at code text]
                 abstract = if target.abstract && dot then problem 2715
                   ("Abstract property '" <> name <> "' in class '" <> cls.name <> "' cannot be accessed in the constructor.") else []
                 label = "Property '" <> name <> "' is used before "
             in case source of
               Just current | current.parameter >= 0 ->
                 let errors = if current.at == target.at && inferred target.ty && not write then problem 7022
                       ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.") else []
                 in state { errors = state.errors <> map (\d -> d { at = current.parameter }) errors }
               Just current ->
                 -- An eager write can also be overwritten by the later
                 -- field definition. Constructor writes are handled below.
                 let early = dot && (target.parameter >= 0 || not target.optional &&
                       (target.at >= current.at || missing target.value && not target.definite && not current.isStatic))
                     errors = if early then problem 2729 (label <> "its initialization.") else []
                     reads = if not write && inferred target.ty then Set.insert target.at state.reads else state.reads
                 in state { reads = reads, errors = state.errors <> abstract <> errors }
               Nothing ->
                 let errors = if not write && Set.member target.at state.pending
                              then problem 2565 (label <> "being assigned.") else []
                 in state { pending = if write then Set.delete target.at state.pending else state.pending
                          , errors = state.errors <> abstract <> errors }

  -- Function bodies, including arrow bodies, have their own execution
  -- point. Only visit expressions evaluated by this initializer or ctor.
  expression source state value = case value of
      Identifier at "this" | state.beforeSuper ->
        state { errors = A.snoc state.errors (diagnostic at 17009 "'super' must be called before accessing 'this' in the constructor of a derived class.") }
      Identifier at "super" | state.beforeSuper ->
        state { errors = A.snoc state.errors (diagnostic at 17011 "'super' must be called before accessing a property of 'super' in the constructor of a derived class.") }
      Identifier _ _ -> state
      Member at obj name -> access source false true at obj (Property name) (expression source state obj)
      Index _ obj key ->
        let after = expression source (expression source state obj) key
            r = receiver obj
        in if r /= "this" && r /= cls.name then after
           else case indexKey state.locals false key of
             Just known -> access source false false (first key) obj known after
             Nothing -> after
      Binary _ _ "=" pattern@(ObjectLit _ _) rhs ->
        let afterRhs = readDestructure (expression source state rhs) rhs pattern
        in writeTarget afterRhs pattern
      Binary _ _ "=" pattern@(ArrayLit _ _) rhs -> writeTarget (expression source state rhs) pattern
      Binary _ _ "=" (Member at obj name) rhs ->
        access source true true at obj (Property name) (expression source (expression source state obj) rhs)
      Binary _ _ "=" (Index _ obj key) rhs ->
        let after = expression source (expression source (expression source state obj) key) rhs
            r = receiver obj
        in if r /= "this" && r /= cls.name then after
           else case indexKey state.locals true key of
             Just known -> access source true false (first key) obj known after
             Nothing -> after
      Binary _ _ op a b | op == "&&" || op == "||" || op == "??" ->
        let left = expression source state a
        in merge left (expression source (left { errors = [] }) b)
      Binary _ _ _ a b -> expression source (expression source state a) b
      Conditional _ condition yes no ->
        let base = expression source state condition
        in merge (expression source base yes) (expression source (base { errors = [] }) no)
      Call _ (Identifier _ "super") _ args -> (visitExprs source state args) { beforeSuper = false, callsSuper = true }
      Call _ fn _ args -> visitExprs source (expression source state fn) args
      New _ fn _ args -> visitExprs source (expression source state fn) args
      ObjectLit _ props ->
        let n = A.length props
            goProps i s
              | i >= n = s
              | otherwise = case A.index props i of
                  Nothing -> s
                  Just prop ->
                    let s1 = case prop.keyExpr, prop.computed of
                          Just expr, _ -> expression source s expr
                          Nothing, TQuery qAt root path | root == cls.name, Just propName <- A.head path ->
                            access source false true (qAt + 2) (Identifier qAt root) (Property propName) s
                          _, _ -> s
                    in goProps (i + 1) (expression source s1 prop.value)
        in goProps 0 state
      ClassExpr _ nested ->
        let afterBase = case nested.baseExpression, nested.parent of
              Just expr, _ -> expression source state expr
              Nothing, TNamed baseAt baseName _ -> case A.uncons (split (Pattern ".") baseName) of
                Just { head, tail } | head == cls.name, Just prop <- A.head tail ->
                  access source false true (baseAt + 2) (Identifier baseAt head) (Property prop) state
                _ -> state
              _, _ -> state
            goMembers i s
              | i >= A.length nested.members = s
              | otherwise = case A.index nested.members i of
                  Nothing -> s
                  Just m ->
                    let s1 = case m.keyExpr, m.computed of
                          Just expr, _ -> expression source s expr
                          Nothing, TQuery qAt root path | root == cls.name, Just propName <- A.head path ->
                            access source false true (qAt + 2) (Identifier qAt root) (Property propName) s
                          _, _ -> s
                    in goMembers (i + 1) s1
        in goMembers 0 afterBase
      Template _ template -> visitExprs source state template.values
      ArrayLit _ items -> visitExprs source state items
      Unary at "await" x | Just {isStatic: true} <- source ->
        expression source (state { errors = A.snoc state.errors (diagnostic at 18037 "'await' expression cannot be used inside a class static block.") }) x
      Unary _ _ x -> expression source state x
      Cast _ x _ -> expression source state x
      Satisfies _ x _ -> expression source state x
      Instantiation _ x _ -> expression source state x
      Optional x -> expression source state x
      Chain _ _ x -> expression source state x
      Spread _ x -> expression source state x
      _ -> state
    where
    readDestructure after rhs pat = case pat of
      ObjectLit _ props | receiver rhs == "this" ->
        let checkAbstract s p = case A.find (\m -> not m.isStatic && inferred m.indexKey && fieldKey m == Just (Property p.name)) cls.members of
              Just target | target.abstract ->
                s { errors = A.snoc s.errors (diagnostic p.at 2715 ("Abstract property '" <> target.name <> "' in class '" <> cls.name <> "' cannot be accessed in the constructor.")) }
              Nothing | isInheritedAbstract p.name ->
                s { errors = A.snoc s.errors (diagnostic p.at 2715 ("Abstract property '" <> p.name <> "' in class '" <> cls.name <> "' cannot be accessed in the constructor.")) }
              _ -> s
        in foldl checkAbstract after props
      _ -> after
    writeTarget after lhs = case lhs of
      Member at obj name -> access source true true at obj (Property name) (expression source after obj)
      Index _ obj key ->
        let a1 = expression source (expression source after obj) key
            r = receiver obj
        in if r /= "this" && r /= cls.name then a1
           else case indexKey state.locals true key of
             Just known -> access source true false (first key) obj known a1
             Nothing -> a1
      ObjectLit _ props -> foldl (\s prop -> writeTarget (case prop.keyExpr of
        Just k -> expression source s k
        Nothing -> s) prop.value) after props
      ArrayLit _ slots -> foldl writeTarget after slots
      Spread _ nested -> writeTarget after nested
      Binary _ _ "=" nested fallback ->
        writeTarget (merge after (expression source (after { errors = [] }) fallback)) nested
      _ -> expression source after lhs

  statement source state stmt = case stmt of
      Expression value -> expression source state value
      Var _ kind name ty value ->
        let after = expression source state value
            declared = declaredKey state.locals ty
            stable = kind == "const"
            initializer = case declared of
              Nothing | stable -> indexKey state.locals false value
              _ -> declared
            -- An inferred alias of a unique symbol widens to symbol.
            -- It can initialize the field directly, but a second alias
            -- sees only the widened type.
            key = case initializer of
              Just (Property _) | inferred ty -> initializer
              _ -> declared
            local = { stable, key, initializer }
        in after { locals = Map.insert name local state.locals }
      Destructure _ pattern _ value ->
        let afterValue = expression source state value
        in case pattern of
          ObjectLit _ props | receiver value == "this" ->
            let checkAbstract s p = case A.find (\m -> not m.isStatic && inferred m.indexKey && fieldKey m == Just (Property p.name)) cls.members of
                  Just target | target.abstract ->
                    s { errors = A.snoc s.errors (diagnostic p.at 2715 ("Abstract property '" <> target.name <> "' in class '" <> cls.name <> "' cannot be accessed in the constructor.")) }
                  Nothing | isInheritedAbstract p.name ->
                    s { errors = A.snoc s.errors (diagnostic p.at 2715 ("Abstract property '" <> p.name <> "' in class '" <> cls.name <> "' cannot be accessed in the constructor.")) }
                  _ -> s
            in foldl checkAbstract afterValue props
          _ -> afterValue
      Block body' -> block source state body'
      Throw value -> (expression source state value) { exits = true }
      Return at value ->
        let done = expression source state value
            errors = case source of
              Just _ -> A.snoc done.errors (diagnostic at 18041 "A 'return' statement cannot be used inside a class static block.")
              _ -> done.errors
        in done { exits = true, returned = Set.union done.returned done.pending, errors = errors }
      If {expr: condition} yes no ->
        let branch = expression source state condition
            a = block source branch yes
            b = block source (branch { errors = [] }) no
            selected = case condition of
              Literal _ "true" TBoolean -> a
              Literal _ "false" TBoolean -> b
              _ -> merge a b
        in selected { errors = a.errors <> b.errors, callsSuper = a.callsSuper || b.callsSuper }
      Loop init {expr: test} step nested ->
        let base = expression source (visitStmts source state init) test
        in (merge base (expression source (block source (base { errors = [] }) nested) step)) { locals = state.locals }
      ForEach _ _ _ target _ collection nested ->
        let base = expression source state collection
        in merge base (block source (base { errors = [], locals = hidePattern base.locals target }) nested)
      Switch test clauses ->
        let base = expression source state test
            isDefault c = case c.test of
              Missing _ -> true
              _ -> false
            hasDefault = A.any isDefault clauses
            branch acc clause = merge acc (block source (expression source (state { errors = [] }) clause.test) clause.body)
            nonEmpty = A.filter (\c -> not (A.null c.body)) clauses
        in case A.uncons nonEmpty of
             Just { head, tail } | hasDefault ->
               let firstBranch = block source (expression source (base { errors = [] }) head.test) head.body
                   res = foldl branch firstBranch tail
               in res { errors = base.errors <> res.errors }
             _ -> foldl branch base clauses
      Try attempt handler cleanup ->
        let tried = block source state attempt
            caught = case handler of
              Just h -> merge tried (block source (state { errors = [], locals = hide h.name state.locals }) h.body)
              Nothing -> tried
        in block source caught cleanup
      Labelled _ _ nested -> statement source state nested
      _ -> state

type Result r = { item :: ClassMember, errors :: Array Diagnostic | r }

-- Follow unannotated property references before checking their users.
-- Declared types break cycles. Keep declaration order for output and use
-- the ordinary class environment for fields with no dependencies.
inferFields :: forall r. ClassDecl -> Analysis -> (Maybe ClassDecl -> ClassMember -> Result r) -> Array (Result r)
inferFields cls analysis evaluate =
  inferFieldsCached cls analysis identity (\mb m -> evaluate (map _.decl mb) m)

inferFieldsCached :: forall ctx r. ClassDecl -> Analysis -> (ClassDecl -> ctx) -> (Maybe { decl :: ClassDecl, ctx :: ctx } -> ClassMember -> Result r) -> Array (Result r)
inferFieldsCached cls analysis buildCtx evaluate
  | Map.isEmpty analysis.dependencies && Map.isEmpty analysis.softDependencies = map (evaluate Nothing) cls.members
  | otherwise =
      let byIndex = foldl (\m item -> Map.insert item.at item m) Map.empty cls.members
          visit eagerStack allStack state at
            | Map.member at state.results = state
            | A.elem at eagerStack =
                let cycle = A.cons at (A.takeWhile (_ /= at) eagerStack)
                in state { circular = Set.union state.circular (Set.fromFoldable cycle) }
            | A.elem at allStack = state
            | Just m <- Map.lookup at byIndex =
                let hardDeps = fromMaybe [] (Map.lookup at analysis.dependencies)
                    softDeps = fromMaybe [] (Map.lookup at analysis.softDependencies)
                    next1 = foldl (visit (A.cons at eagerStack) (A.cons at allStack)) state hardDeps
                    next = foldl (visit [] (A.cons at allStack)) next1 softDeps
                    known item = case Map.lookup item.at next.results of
                      Just prior -> prior.item
                      Nothing -> item
                    needsRefresh = next.version > 0 && not (A.null hardDeps && A.null softDeps)
                    refreshedState =
                      if not needsRefresh then { entry: Nothing, cachedVer: next.cachedVer, cached: next.cached }
                      else if next.cachedVer == next.version then { entry: next.cached, cachedVer: next.cachedVer, cached: next.cached }
                      else
                        let d = cls { members = map known cls.members }
                            e = Just { decl: d, ctx: buildCtx d }
                        in { entry: e, cachedVer: next.version, cached: e }
                    result = evaluate refreshedState.entry m
                    cycle = diagnostic at 7022 ("'" <> m.name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")
                    entry = if Set.member at next.circular then
                        result { item = m { ty = TAny }, errors = A.cons cycle (A.filter (\d -> d.code /= 7008 || d.at /= at) result.errors) }
                      else result
                    changedNow = not (sameTypeRef m.ty entry.item.ty) || m.bivariant /= entry.item.bivariant
                    nextVersion = if changedNow then next.version + 1 else next.version
                in next { results = Map.insert at entry next.results, version = nextVersion, cachedVer = refreshedState.cachedVer, cached = refreshedState.cached }
            | otherwise = state
          final = foldl (visit [] []) { results: Map.empty, circular: Set.empty, version: 0, cachedVer: -1, cached: Nothing } (map _.at cls.members)
      in A.mapMaybe (\m -> Map.lookup m.at final.results) cls.members
