module Typurs.Check.Initialization (analyze, inferFields, Analysis) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits as CU
import Typurs.Check.Relation (assignable)
import Typurs.Check.FieldWrites (Writes)
import Typurs.Check.Types (Definitions, diagnostic, inferred, unquote)
import Typurs.Syntax (ClassDecl, ClassMember, Diagnostic, Expr(..), Stmt(..), Type(..))

type Analysis =
  { pending :: Set.Set Int
  , errors :: Array Diagnostic
  , dependencies :: Map.Map Int (Array Int)
  }

-- Store source positions so a quoted "#x" and a private #x never share
-- an initialization state. A return completes a construction, a throw does
-- not. Both end the path on which later assignments could take effect.
type Flow =
  { pending :: Set.Set Int, returned :: Set.Set Int, exits :: Boolean
  , beforeSuper :: Boolean, callsSuper :: Boolean
  , errors :: Array Diagnostic, reads :: Set.Set Int
  }

start :: Flow
start = { pending: Set.empty, returned: Set.empty, exits: false, beforeSuper: false
        , callsSuper: false, errors: [], reads: Set.empty }

merge :: Flow -> Flow -> Flow
merge a b =
  let live s = if s.exits then Set.empty else s.pending
  in { pending: Set.union (live a) (live b), returned: Set.union a.returned b.returned
     , exits: a.exits && b.exits, beforeSuper: (not a.exits && a.beforeSuper) || (not b.exits && b.beforeSuper)
     , callsSuper: a.callsSuper || b.callsSuper, errors: a.errors <> b.errors
     , reads: Set.union a.reads b.reads }

analyze :: Definitions -> ClassDecl -> Maybe ClassMember -> Array Stmt -> Writes -> Analysis
analyze defs cls constructor body writes =
  let required m = m.parameter < 0 && not cls.ambient && not m.isStatic && not m.method && not m.declared &&
        not m.abstract && inferred m.indexKey && not m.optional && not m.definite &&
        missing m.value && not (assignable defs TUndefined m.ty)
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
      end = foldl (statement Nothing) (start { pending = pending, beforeSuper = derived }) body
      static b =
        let source = Just { at: b.at, parameter: -1, isStatic: true }
        in (foldl (statement source) start b.body).errors
      requiredCall = case constructor of
        Just m | derived && not end.callsSuper ->
          [diagnostic m.at 2377 "Constructors for derived classes must contain a 'super' call."]
        _ -> []
      remaining = if end.exits then end.returned else Set.union end.pending end.returned
      field acc m
        | missing m.value, Just entry <- Map.lookup m.at writes =
            let add known source = Set.union known (expression (Just (site m)) start source.value).reads
                reads = foldl add (foldl add Set.empty (Map.values entry.sources)) (Map.values entry.elements)
            in if Set.isEmpty reads then acc else acc { dependencies = Map.insert m.at (Set.toUnfoldable reads) acc.dependencies }
        | m.method || missing m.value = acc
        | otherwise =
            let result = expression (Just (site m)) start m.value
                deps = if Set.isEmpty result.reads then acc.dependencies
                       else Map.insert m.at (Set.toUnfoldable result.reads) acc.dependencies
            in acc { errors = acc.errors <> result.errors, dependencies = deps }
  in foldl field { pending: remaining, errors: defaults <> requiredCall <> end.errors <> A.concatMap static cls.staticBlocks, dependencies: Map.empty } cls.members
  where
  site m = { at: m.at, parameter: m.parameter, isStatic: m.isStatic }
  missing (Missing _) = true
  missing _ = false
  receiver = case _ of
    Optional x -> receiver x
    Cast _ x _ -> receiver x
    Identifier _ name -> name
    _ -> ""

  -- Initializers execute in source order. Even when a base class created
  -- a property of the same name, a derived declaration owns a fresh field.
  access source write dot at obj name state =
    let root = receiver obj
        static = root == cls.name || case source of
          Just current -> current.isStatic
          Nothing -> false
        private = dot && CU.take 1 name == "#"
        matches m = not m.method && inferred m.indexKey && m.isStatic == static &&
          m.name == name && (m.access == "private-id") == private
    in if root /= "this" && root /= cls.name then state else case A.find matches cls.members of
      Nothing -> state
      Just target ->
        let problem code text = [diagnostic at code text]
            abstract = if target.abstract && dot then problem 2715
              ("Abstract property '" <> name <> "' in class '" <> cls.name <> "' cannot be accessed in the constructor.") else []
            label = "Property '" <> name <> "' is used before "
        in case source of
          Just current | current.parameter >= 0 ->
            let errors = if current.at == target.at && inferred target.ty && not write then problem 7022
                  ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.") else []
            in state { errors = state.errors <> map (\d -> d { at = current.parameter }) errors }
          Just current ->
            let early = dot && not write && (target.parameter >= 0 || not target.optional &&
                  (target.at >= current.at || missing target.value && not target.definite && not current.isStatic))
                errors = if early then problem 2729 (label <> "its initialization.") else []
                reads = if not write && inferred target.ty then Set.insert target.at state.reads else state.reads
            in state { reads = reads, errors = state.errors <> abstract <> errors }
          Nothing ->
            let errors = if not write && dot && Set.member target.at state.pending
                         then problem 2565 (label <> "being assigned.") else []
            in state { pending = if write then Set.delete target.at state.pending else state.pending
                     , errors = state.errors <> abstract <> errors }

  -- Function bodies, including arrow bodies, have their own execution
  -- point. Only visit expressions evaluated by this initializer or ctor.
  expression source state value =
    let visit = expression source
        many = foldl visit
        issue at code text = state { errors = A.snoc state.errors (diagnostic at code text) }
        member write obj key after = case key of
          Literal pos raw TString -> access source write false pos obj (unquote raw) after
          Literal pos raw TNumber -> access source write false pos obj raw after
          _ -> after
    in case value of
      Identifier at "this" | state.beforeSuper ->
        issue at 17009 "'super' must be called before accessing 'this' in the constructor of a derived class."
      Identifier at "super" | state.beforeSuper ->
        issue at 17011 "'super' must be called before accessing a property of 'super' in the constructor of a derived class."
      Member at obj name -> access source false true at obj name (visit state obj)
      Index _ obj key -> member false obj key (visit (visit state obj) key)
      Binary _ _ "=" (Member at obj name) rhs -> access source true true at obj name (visit (visit state obj) rhs)
      Binary _ _ "=" (Index _ obj key) rhs -> member true obj key (visit (visit (visit state obj) key) rhs)
      Binary _ _ op a b | op == "&&" || op == "||" || op == "??" ->
        let left = visit state a
        in merge left (visit (left { errors = [] }) b)
      Binary _ _ _ a b -> visit (visit state a) b
      Conditional _ condition yes no ->
        let base = visit state condition
        in merge (visit base yes) (visit (base { errors = [] }) no)
      Call _ (Identifier _ "super") _ args -> (many state args) { beforeSuper = false, callsSuper = true }
      Call _ fn _ args -> many (visit state fn) args
      New _ fn _ args -> many (visit state fn) args
      ObjectLit _ props -> foldl (\s prop -> visit s prop.value) state props
      Template _ template -> many state template.values
      ArrayLit _ items -> many state items
      Unary at "await" x | Just {isStatic: true} <- source ->
        visit (issue at 18037 "'await' expression cannot be used inside a class static block.") x
      Unary _ _ x -> visit state x
      Cast _ x _ -> visit state x
      Satisfies _ x _ -> visit state x
      Optional x -> visit state x
      Chain _ _ x -> visit state x
      Spread _ x -> visit state x
      _ -> state

  statement source state stmt =
    let visit = expression source
        block = foldl (statement source)
    in case stmt of
      Expression value -> visit state value
      Var _ _ _ _ value -> visit state value
      Destructure _ _ _ value -> visit state value
      Block body' -> block state body'
      Throw value -> (visit state value) { exits = true }
      Return at value ->
        let done = visit state value
            errors = case source of
              Just _ -> A.snoc done.errors (diagnostic at 18041 "A 'return' statement cannot be used inside a class static block.")
              _ -> done.errors
        in done { exits = true, returned = Set.union done.returned done.pending, errors = errors }
      If {expr: condition} yes no ->
        let branch = visit state condition
            a = block branch yes
            b = block (branch { errors = [] }) no
            selected = case condition of
              Literal _ "true" TBoolean -> a
              Literal _ "false" TBoolean -> b
              _ -> merge a b
        in selected { errors = a.errors <> b.errors, callsSuper = a.callsSuper || b.callsSuper }
      Loop init {expr: test} step nested ->
        let base = visit (block state init) test
        in merge base (visit (block (base { errors = [] }) nested) step)
      ForEach _ _ _ _ _ collection nested ->
        let base = visit state collection
        in merge base (block (base { errors = [] }) nested)
      Switch test clauses ->
        let branch acc clause = merge acc (block (visit (state { errors = [] }) clause.test) clause.body)
        in foldl branch (visit state test) clauses
      Try attempt handler cleanup ->
        let tried = block state attempt
            caught = case handler of
              Just h -> merge tried (block (state { errors = [] }) h.body)
              Nothing -> tried
        in block caught cleanup
      Labelled _ _ nested -> statement source state nested
      _ -> state

type Result = { item :: ClassMember, errors :: Array Diagnostic }

-- Follow unannotated property references before checking their users.
-- Declared types break cycles. Keep declaration order for output and use
-- the ordinary class environment for fields with no dependencies.
inferFields :: ClassDecl -> Analysis -> (Maybe ClassDecl -> ClassMember -> Result) -> Array Result
inferFields cls analysis evaluate
  | Map.isEmpty analysis.dependencies = map (evaluate Nothing) cls.members
  | otherwise =
      let byIndex = foldl (\m item -> Map.insert item.at item m) Map.empty cls.members
          visit stack state at
            | Map.member at state.results = state
            | A.elem at stack =
                let cycle = A.cons at (A.takeWhile (_ /= at) stack)
                in state { circular = Set.union state.circular (Set.fromFoldable cycle) }
            | Just m <- Map.lookup at byIndex =
                let deps = fromMaybe [] (Map.lookup at analysis.dependencies)
                    next = foldl (visit (A.cons at stack)) state deps
                    known item = case Map.lookup item.at next.results of
                      Just prior -> prior.item
                      Nothing -> item
                    refreshed = if A.null deps then Nothing else Just (cls { members = map known cls.members })
                    result = evaluate refreshed m
                    cycle = diagnostic at 7022 ("'" <> m.name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")
                    entry = if Set.member at next.circular then
                        result { item = m { ty = TAny }, errors = A.cons cycle (A.filter (\d -> d.code /= 7008 || d.at /= at) result.errors) }
                      else result
                in next { results = Map.insert at entry next.results }
            | otherwise = state
          final = foldl (visit []) { results: Map.empty, circular: Set.empty } (map _.at cls.members)
      in A.mapMaybe (\m -> Map.lookup m.at final.results) cls.members
