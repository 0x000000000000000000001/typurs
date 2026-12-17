module Typurs.Checker (Binding, Pass(..), checker, checkModule, scopedModule, namespaceBody) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Data.Foldable (foldl)
import Data.Map as Map
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Async as Async
import Typurs.Check.Assertion as Assertion
import Typurs.Check.Bindings (ambientErrors, forInErrors, propertyErrors)
import Typurs.Check.Calls (invoke)
import Typurs.Check.Conditions as Conditions
import Typurs.Check.Library as Library
import Typurs.Check.Classes (checkClass, construct)
import Typurs.Check.Defaults as Defaults
import Typurs.Check.Destructure (destructure)
import Typurs.Check.Interpolation as Interpolation
import Typurs.Check.Generators as Generators
import Typurs.Check.Heritage (classCycles, interfaceErrors)
import Typurs.Check.Operators as Ops
import Typurs.Check.ObjectKeys as ObjectKeys
import Typurs.Check.Optional as Optional
import Typurs.Check.Relation (Use(..), assignable, assignableMember, fieldsOf, mismatch)
import Typurs.Check.Scope as Scope
import Typurs.Check.Scope (Context, Typed, accessErrors, beforeDeclaration, bind, carryVars, empty, fixedBinding, hoist, invalid, ok, put, readValue, variable)
import Typurs.Check.Validation (varianceErrors, aliasCycles, parameterErrors, returnErrors, typeErrors)
import Typurs.Check.Spread (iterable, isSpread, objectLiteral, tupleLiteral)
import Typurs.Check.Types
import Typurs.Pattern (bindings)
import Typurs.References (assignments, sameReference)
import Typurs.Syntax (Field, FieldKind(..), ReturnSpec, CaseClause, CatchClause, TypeParam, Diagnostic, Expr(..), Param, Property, Type(..), Stmt(..))

type Binding = { name :: String, ty :: Type, typeOnly :: Boolean, isInterface :: Boolean, params :: Array TypeParam }

type Flow =
  { env :: Context
  , errors :: Array Diagnostic
  , returns :: Array Type
  , yields :: Array Generators.Evidence
  , exits :: Boolean
  , breaks :: Breaks
  , writes :: Boolean
  }

checker :: Set.Set String -> Boolean -> Array Stmt -> Array Diagnostic
checker queries strictIndex statements = ordered (block (empty { queries = queries, noUncheckedIndexedAccess = strictIndex }) statements).errors

ordered :: Array Diagnostic -> Array Diagnostic
ordered errors
  | A.length errors < 2 = errors
  | otherwise = foldl distinct [] (A.sortBy (\a b -> compare a.at b.at <> compare a.code b.code) errors)
  where
  distinct acc d = case A.last acc of
    -- Nested ?? nodes can have the same left edge but different spans.
    -- Each contributes its own reachability error.
    Just prev | prev.at == d.at && prev.code == d.code && prev.message == d.message
              , d.code /= 2869 && d.code /= 2871 -> acc
    _ -> A.snoc acc d

data Pass = Forward | Declarations | Check

checkModule :: Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
checkModule = scopedModule Check Map.empty

-- A declaration pass supplies forward references for ambient namespaces.
-- Reuse the ordinary checker for the final pass, including overloads and
-- class/interface merging. Namespace values augment, never replace, calls.
scopedModule :: Pass -> Map.Map String (Array Field) -> Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
scopedModule pass namespaces = namespaceBody Nothing pass (map (\fields -> { fields, active: not (A.null fields) }) namespaces)

-- Each namespace block forms a new lexical scope. Outer names remain
-- available with their original assignment rules and may be shadowed.
namespaceBody :: Maybe (Map.Map String String) -> Pass -> Map.Map String { fields :: Array Field, active :: Boolean } ->
  Definitions -> Set.Set String -> Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
namespaceBody outer pass namespaces shared queries strictIndex imports statements =
  let level = case outer of
        Just _ -> -1
        Nothing -> 0
      initial = foldl addImport (empty { level = level, defs = shared, queries = queries, noUncheckedIndexedAccess = strictIndex }) imports
      lexical = case outer of
        Just _ -> bind initial 0 "namespace-this" "this" TAny true
        Nothing -> initial
      scope = hoist (lexical { level = 0 }) statements
      namespaceFields name env = case Map.lookup name namespaces of
        Just { fields, active: true } -> case Map.lookup name env.values of
          Just old | old.level == env.level ->
            let ty = augment fields old.ty
            in put env name (old { ty = ty, declared = ty })
          _ -> bind env 0 "namespace" name (TObject fields) true
        _ -> env
      start = foldl (flip namespaceFields) scope.env (Map.keys namespaces)
      step flow stmt =
        let next = statement flow stmt
            update name = next { env = namespaceFields name next.env }
        in case stmt of
          Class cls ->
            let augmented = update cls.name
                inherited = case Map.lookup cls.name namespaces, Scope.parentValue next.env cls of
                  Just space, TObject fields ->
                    let invalidMember member = case fieldNamed member.name fields of
                          Just base -> not (assignableMember next.env.defs member.ty base)
                          _ -> false
                    in A.any invalidMember space.fields
                  _, _ -> false
            in if inherited then augmented { errors = A.snoc augmented.errors (diagnostic cls.at 2417
                 ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'typeof " <> describeType cls.parent <> "'.")) }
               else augmented
          Function _ name _ _ _ _ _ -> update name
          _ -> next
      run = if Map.isEmpty namespaces then statement else step
      -- skipLibCheck still needs overloads, forward class references and
      -- literal value types. Hoisting supplies annotated declarations, so
      -- avoid traversing their constraints just to discard the diagnostics.
      bindDeclaration flow stmt = case stmt of
        Class cls ->
          let bound = Scope.defineClass flow.env cls true
          in flow { env = namespaceFields cls.name bound }
        Var _ _ _ _ (Missing _) -> flow
        Var _ _ _ _ _ -> run flow stmt
        Destructure _ _ _ _ -> run flow stmt
        _ -> flow
      result = case pass of
        Forward -> startFlow start []
        Declarations -> foldl bindDeclaration (startFlow start []) statements
        Check -> foldl run (startFlow (seedQueries start statements) (scope.errors <> classCycles start statements)) statements
      value name = map (\v -> {name, ty: v.ty, isInterface: false, typeOnly: false, params: []}) (Map.lookup name result.env.values)
      alias at name = case Map.lookup name result.env.defs of
        Just (AliasBody params ty pos _ isInterface) | pos == at -> Just { name, ty, isInterface, typeOnly: true, params }
        _ -> Nothing
      expose = case _ of
        Destructure _ pattern _ _ -> A.mapMaybe (value <<< _.name) (bindings pattern)
        -- Hoisting has already combined all ambient signatures in the
        -- first binding. Export it once, including through namespace imports.
        Var at "ambient-fn" name _ _ -> case Map.lookup name result.env.values of
          Just fn | fn.at == at -> [{ name, ty: fn.ty, isInterface: false, typeOnly: false, params: [] }]
          _ -> []
        Var _ _ name _ _ -> A.fromFoldable (value name)
        Function _ name _ _ _ _ _ -> A.fromFoldable (value name)
        Class cls -> A.catMaybes [alias cls.at cls.name, value cls.name]
        ImportAlias at name _ -> A.catMaybes [alias at name, value name]
        Alias at name _ _ _ -> A.fromFoldable (alias at name)
        _ -> []
      locals = A.concatMap expose statements
      extra (Tuple name space)
        | not space.active && not (A.any (\b -> b.name == name) locals) =
            [{ name, ty: TNamed (-1) "@namespace" [], isInterface: false, typeOnly: true, params: [] }]
        | not space.active || A.any (\b -> b.name == name && not b.typeOnly) locals = []
        | otherwise = A.fromFoldable (value name)
  in { diagnostics: ordered result.errors, bindings: locals <> A.concatMap extra (Map.toUnfoldable namespaces) }
  where
  augment fields ty = case ty of
    TObject fs -> TObject (fields <> fs)
    TFunction _ _ _ -> TObject (A.cons (call ty) fields)
    TIntersection ts -> TObject (map call ts <> fields)
    _ -> TIntersection [ty, TObject fields]
  call ty = { at: -1, numeric: false, kind: CallKey, name: "", ty, optional: false }
  addImport env binding =
    if binding.typeOnly then env { defs = Map.insert binding.name (AliasBody binding.params binding.ty 0 (-1) binding.isInterface) env.defs }
    else
      let storage = case outer of
            Just kinds -> fromMaybe "outer" (Map.lookup binding.name kinds)
            Nothing -> "import"
      in bind env 0 storage binding.name binding.ty true

block :: Context -> Array Stmt -> Flow
block env statements =
  let uninitialized = case _ of
        -- A captured let that has no writes cannot be initialized by the
        -- time the closure runs. Function-scoped var is exempt.
        Var at "let" name t (Missing _) | not (inferred t) -> Just {at, name}
        _ -> Nothing
      candidates = A.mapMaybe uninitialized statements
      base = if A.null candidates then env else
        let writes = assignments statements
            record acc p = if Set.member p.name writes then acc else Set.insert p.at acc
        in env { neverAssigned = foldl record env.neverAssigned candidates }
      scope = hoist base statements
  in foldl statement (startFlow (seedQueries scope.env statements) (scope.errors <> classCycles scope.env statements)) statements

-- A type alias can be used before its queried factory is declared. Infer
-- the factory and preceding initializers in declaration order, publishing
-- only the query types. Value bindings keep their temporal dead zones and
-- the normal pass still checks every declaration in its lexical scope.
seedQueries :: Context -> Array Stmt -> Context
seedQueries env statements
  | Set.isEmpty env.queries = env
  | otherwise = case A.findLastIndex queried statements of
      Nothing -> env
      Just i ->
        let collect scope stmt = case stmt of
              Var _ _ _ TInfer _ -> (statement (startFlow scope []) stmt).env
              Function _ _ _ _ TInfer _ _ -> (statement (startFlow scope []) stmt).env
              Destructure _ _ _ _ -> (statement (startFlow scope []) stmt).env
              _ -> scope
            provisional = foldl collect env (A.take (i + 1) statements)
            publish defs name = case Map.lookup (queryKey name) provisional.defs of
              Just binding -> Map.insert (queryKey name) binding defs
              _ -> defs
        in env { defs = foldl publish env.defs env.queries }
  where
  queried = case _ of
    Var _ _ _ _ (Missing _) -> false
    Var _ _ name TInfer _ -> Set.member name env.queries
    Function _ name _ _ TInfer _ _ -> Set.member name env.queries
    _ -> false

startFlow :: Context -> Array Diagnostic -> Flow
startFlow env errors = { env, errors, returns: [], yields: [], exits: false, breaks: Map.empty, writes: false }

statement :: Flow -> Stmt -> Flow
statement before stmt =
  let env = before.env
      flow = case env.generator of
        Just g | not g.explicit -> before { yields = before.yields <> Generators.collect check env stmt }
        _ -> before
      append errors = flow.errors <> errors
  in case stmt of
    ImportAlias _ _ _ -> flow
    Alias at name names ty true ->
      flow { errors = append (parameterErrors env.defs names <> varianceErrors env.defs true name names ty <> interfaceErrors (env { defs = parameters env.defs names }) at name ty) }
    Alias at name names ty false ->
      let defs = parameters env.defs names
          cycle = aliasCycles defs at name ty
          lookup root = case Map.lookup root env.values of
            Just b | not (inferred b.ty) -> Just b.ty
            _ -> Nothing
          next = if Set.isEmpty env.queries then env else case Map.lookup name env.defs of
            Just (AliasBody ps body pos level false) | pos == at ->
              env { defs = Map.insert name (AliasBody ps (captureQueries lookup body) pos level false) env.defs }
            _ -> env
      in flow { env = next, errors = append (parameterErrors env.defs names <> varianceErrors env.defs false name names ty <> cycle <> typeErrors defs ty) }
    Class cls ->
      let result = checkClass check env cls
      in flow { errors = append (parameterErrors env.defs cls.params <> result.errors), env = result.env }
    Var at storage name annotation _ | storage == "ambient" || storage == "ambient-let" || storage == "ambient-fn" ->
      let issues = if storage == "ambient-fn" then ambientErrors at name annotation else []
      in flow { errors = append (issues <> typeErrors env.defs annotation) }
    Destructure storage pattern annotation value ->
      let result = destructure check env storage pattern annotation value
      in flow { env = result.env, errors = append result.errors }
    Var at storage name annotation value ->
      let present = case value of
            Missing _ -> false
            _ -> true
          symbol = storage == "const" && case value of
            Call _ (Identifier _ "Symbol") _ _ -> not (Map.member "Symbol" env.values)
            Call _ (Member _ (Identifier _ "Symbol") "for") _ _ -> not (Map.member "Symbol" env.values)
            _ -> false
          target = case annotation of
            TUnique _ _ | symbol -> TSymbol
            _ -> annotation
          checked = if present then check (env { initializing = at }) Assignment at target value
                    else if storage == "const" then invalid (diagnostic at 1155 "'const' declarations must be initialized.")
                    else ok TAny
          ty = if not (inferred annotation) then annotation
               else if symbol then TUnique at ""
               else if (case checked.ty of
                    TUnique _ _ -> true
                    _ -> false) then TSymbol
               else if storage == "const" || Assertion.asserted value then checked.ty
               else if isAny checked.ty && not (A.null checked.errors) then TInfer
               else case checked.ty of
                 TNull -> TAny
                 TUndefined -> TAny
                 TArray TNever -> TArray TAny
                 _ -> widen checked.ty
          issues = typeErrors env.defs annotation <> checked.errors
          decl = if fixedBinding env storage annotation value then { env, errors: [] }
                 else
                   let fresh = storage == "const" && inferred annotation && Interpolation.fresh env value ty
                   in Scope.declareVariable (not (inferred annotation)) fresh env at storage name ty (present || storage == "ambient-var")
      in flow { errors = append (issues <> decl.errors), env = decl.env }
    Function at name names ps result returnAt body ->
      let fn = signature env at (returnAt { dynamicThis = true }) names ps result body TInfer
      in flow { env = bind env at "function" name fn.ty true, errors = append fn.errors }
    Return at value ->
      let checked = case value of
            Missing _ | Just g <- env.generator, not g.explicit -> ok TVoid
            Missing _ | env.constructorFn == env.fn -> ok TUndefined
            _ | env.constructorFn == env.fn ->
              let actual = check env Assignment at (readValue env at "this").ty value
                  incompatible d = A.elem d.code [2322, 2353, 2739, 2740, 2741]
              in if A.any incompatible actual.errors then actual { errors = A.cons (diagnostic at 2409
                    "Return type of constructor signature must be assignable to the instance type of the class.") actual.errors }
                 else actual
            _ | env.async -> asyncReturn env at value
            _ -> check env Assignment at env.result value
      in flow { errors = append checked.errors, returns = A.snoc flow.returns (if Assertion.asserted value then checked.ty else widen checked.ty), exits = true }
    Expression value ->
      let checked = case value of
            Unary at op x | op == "yield" || op == "yield*" ->
              (Generators.suspend check env TInfer true at op x).value
            _ -> testValue env value
          fact = case value, checked.ty of
            Call _ callee _ _, TPredicate _ _ _ true _ | A.null checked.errors ->
              case assertionError env callee of
                Just d -> { env, errors: [d], writes: false }
                Nothing -> { env: applyPredicate env value true checked.ty, errors: [], writes: true }
            _, _ -> { env, errors: [], writes: false }
          next = case value of
            Binary _ "=" (Identifier at name) _ -> case Map.lookup name env.values of
              Just b | not (beforeDeclaration env at b) ->
                let ty = case resolve env.defs b.declared of
                      TUnion _ | A.null checked.errors && not (isAny checked.ty) -> checked.ty
                      _ -> b.declared
                in put env name (b { assigned = true, ty = ty })
              _ -> env
            _ -> fact.env
          writes = case value of
            Binary _ "=" (Identifier _ _) _ -> true
            _ -> false
      in flow { env = next, errors = append (Optional.discarded value checked.errors <> fact.errors), writes = flow.writes || writes || fact.writes }
    Switch subject clauses -> checkSwitch flow subject clauses
    Try attempt handler cleanup -> checkTry flow attempt handler cleanup
    Block body ->
      let result = block (env { level = env.level + 1 }) body
          outside = carryVars env result.env true stmt
      in flow { env = if result.writes then project outside result.env else outside
              , writes = flow.writes || result.writes
              , breaks = addBreaks flow result.breaks
              , errors = append result.errors, yields = flow.yields <> result.yields, returns = flow.returns <> result.returns, exits = flow.exits || result.exits }
    Throw value -> flow { errors = append (infer env value).errors, exits = true }
    Labelled at name nested ->
      let repeated = case Map.lookup name env.labels of
            Just prior | prior.fn == env.fn -> [diagnostic at 1114 ("Duplicate label '" <> name <> "'.")]
            _ -> []
          target = { fn: env.fn, iteration: iteration nested }
          local = env { labels = Map.insert name target env.labels }
          result = statement (startFlow local repeated) nested
          paths = joinPaths (normal result) (Map.lookup name result.breaks)
      in flow { env = maybeProject env paths, errors = append result.errors, writes = flow.writes || result.writes
              , yields = flow.yields <> result.yields, returns = flow.returns <> result.returns, exits = flow.exits || noPath paths
              , breaks = addBreaks flow (Map.delete name result.breaks) }
    Jump at stop label ->
      let invalidJump = if stop then diagnostic at 1105 "A 'break' statement can only be used within an enclosing iteration or switch statement."
                        else diagnostic at 1104 "A 'continue' statement can only be used within an enclosing iteration statement."
          invalidLabel = if stop then diagnostic at 1116 "A 'break' statement can only jump to a label of an enclosing statement."
                         else diagnostic at 1115 "A 'continue' statement can only jump to a label of an enclosing iteration statement."
          issue | label == "" && env.fn == 0 = invalidJump
                | env.fn == 0 || known = invalidLabel
                | otherwise = diagnostic at 1107 "Jump target cannot cross function boundary."
          known = case Map.lookup label env.labels of
            Just target -> target.fn == env.fn
            Nothing -> false
          valid = if label == "" then env.loop == env.fn || (stop && env.switchDepth == env.fn)
                  else case Map.lookup label env.labels of
                    Just target -> target.fn == env.fn && (stop || target.iteration)
                    Nothing -> false
      in if not valid then flow { errors = A.snoc flow.errors issue }
         else flow { exits = true, breaks = if stop then addBreaks flow (Map.singleton label env) else flow.breaks }
    Loop init { at, expr: condition } step body ->
      let head = block (env { level = env.level + 1, loop = env.fn }) init
          test = Conditions.test head.env at condition (testValue head.env condition)
          scope = narrowResult test head.env condition true
          update = infer scope step
          checked = block scope body
          infinite = case condition of
            Missing _ -> true
            Literal _ "true" TBoolean -> true
            _ -> false
          afterInit = carryVars env head.env true (Block init)
      in flow { env = carryVars afterInit checked.env false (Block body)
              , exits = flow.exits || (infinite && not (Map.member "" checked.breaks))
              , breaks = addBreaks flow (Map.delete "" checked.breaks)
              , errors = append (head.errors <> test.errors <> update.errors <> checked.errors)
              , yields = flow.yields <> head.yields <> checked.yields, returns = flow.returns <> checked.returns }
    ForEach {ofValues, async} at storage name annotation collection body ->
      let inner = env { level = env.level + 1, loop = env.fn }
          pending = if storage == "var" || storage == "" then inner else bind inner at storage name TInfer false
          value = infer (pending { initializing = at }) collection
          annotated = if inferred annotation then [] else if ofValues
            then [diagnostic at 2483 "The left-hand side of a 'for...of' statement cannot use a type annotation."]
            else [diagnostic at 2404 "The left-hand side of a 'for...in' statement cannot use a type annotation."]
          cycle d = if d.at == at && d.code == 7022 && not (inferred annotation) then
              diagnostic at 2502 ("'" <> name <> "' is referenced directly or indirectly in its own type annotation.")
            else d
          element = if ofValues then Generators.consuming env.defs async 2763 (first collection) value.ty
                    else { ty: TString, errors: forInErrors env.defs (first collection) value.ty }
          decl = if storage /= "" then variable inner at storage name element.ty true else
            let target = writeBinding env "=" at name
                errors = if ofValues then mismatch env.defs Assignment at element.ty target.ty
                         else if assignable env.defs TString target.ty then []
                         else [diagnostic at 2405 "The left-hand side of a 'for...in' statement must be of type 'string' or 'any'."]
                assigned = case Map.lookup name env.values of
                  Just b -> put inner name (b { assigned = true, ty = if isAny b.declared then b.declared else element.ty })
                  Nothing -> inner
            in { env: assigned, errors: target.errors <> errors }
          checked = block decl.env body
      in flow { env = carryVars env checked.env false stmt
              , breaks = addBreaks flow (Map.delete "" checked.breaks)
              , errors = append (annotated <> typeErrors env.defs annotation <> map cycle value.errors <> element.errors <> decl.errors <> checked.errors)
              , yields = flow.yields <> checked.yields, returns = flow.returns <> checked.returns }
    If { at, expr: condition } yes no ->
      let test = guardValue env at condition yes true
          nested = env { level = env.level + 1 }
          a = block (narrowResult test nested condition true) yes
          left = carryVars env a.env (case condition of
            Literal _ "true" TBoolean -> true
            _ -> false) (Block yes)
          b = block (narrowResult test (left { level = nested.level }) condition false) no
          merged = carryVars left b.env (case condition of
            Literal _ "false" TBoolean -> true
            _ -> false) (Block no)
          next = if a.exits /= b.exits then narrowResult test merged condition b.exits else merged
          exits = case condition of
            Literal _ "true" TBoolean -> a.exits
            Literal _ "false" TBoolean -> b.exits
            _ -> a.exits && b.exits
          writes = a.writes || b.writes
          updated = if not writes then next else maybeProject next (case condition of
            Literal _ "true" TBoolean -> normal a
            Literal _ "false" TBoolean -> normal b
            _ -> joinPaths (normal a) (normal b))
      in { env: updated, writes: flow.writes || writes
         , errors: append (test.errors <> a.errors <> b.errors)
         , yields: flow.yields <> a.yields <> b.yields
         , returns: flow.returns <> a.returns <> b.returns
         , exits: flow.exits || exits
         , breaks: addBreaks flow (case condition of
             Literal _ "true" TBoolean -> a.breaks
             Literal _ "false" TBoolean -> b.breaks
             _ -> joinBreaks a.breaks b.breaks)
         }

iteration :: Stmt -> Boolean
iteration (Loop _ _ _ _) = true
iteration (ForEach _ _ _ _ _ _ _) = true
iteration (Labelled _ _ nested) = iteration nested
iteration _ = false

-- Each statement can complete normally, break to the innermost loop or
-- switch, or exit by return, throw or continue. Keep the environment at a
-- break so later (unreachable) assignments do not affect the join.
noPath :: Maybe Context -> Boolean
noPath Nothing = true
noPath _ = false

normal :: Flow -> Maybe Context
normal flow = if flow.exits then Nothing else Just flow.env

-- The empty key denotes the nearest unlabelled target. A named jump
-- crosses intervening loops and switches until its own label consumes it.
type Breaks = Map.Map String Context

addBreaks :: Flow -> Breaks -> Breaks
addBreaks flow paths = if flow.exits then flow.breaks else joinBreaks flow.breaks paths

joinBreaks :: Breaks -> Breaks -> Breaks
joinBreaks a b
  | Map.isEmpty a = b
  | Map.isEmpty b = a
  | otherwise = Map.unionWith joinContext a b

joinPaths :: Maybe Context -> Maybe Context -> Maybe Context
joinPaths Nothing right = right
joinPaths left Nothing = left
joinPaths (Just left) (Just right) = Just (joinContext left right)

joinContext :: Context -> Context -> Context
joinContext left right =
  let merge a b = a { assigned = a.assigned && b.assigned, ty = union [a.ty, b.ty] }
      common = Map.mapMaybeWithKey (\name a -> case Map.lookup name right.values of
        Just b | a.at == b.at -> Just (merge a b)
        _ -> Nothing) left.values
  in left { values = common }

maybeProject :: Context -> Maybe Context -> Context
maybeProject ctx Nothing = ctx
maybeProject ctx (Just inner) = project ctx inner

-- Discard local bindings even when they shadow the variable being narrowed.
project :: Context -> Context -> Context
project outer inner =
  let restore name original = case Map.lookup name inner.values of
        Just local | local.at == original.at -> Just local
        _ -> Just original
  in outer { values = Map.mapMaybeWithKey restore outer.values }

checkTry :: Flow -> Array Stmt -> Maybe CatchClause -> Array Stmt -> Flow
checkTry flow attempt handler cleanup =
  let env = flow.env
      nested = env { level = env.level + 1 }
      tried = block nested attempt
      afterTry = carryVars env tried.env false (Block attempt)
      caught = case handler of
        Nothing -> (startFlow afterTry []) { exits = true }
        Just h -> catchBlock (afterTry { level = nested.level }) h
      outside = case handler of
        Nothing -> afterTry
        Just h -> carryVars afterTry caught.env false (Block h.body)
      -- Finally runs even if evaluation of the very first term threw.
      final = block (outside { level = nested.level }) cleanup
      branches = joinPaths (normal tried) (normal caught)
      next = case branches of
        Nothing -> outside
        Just paths -> project outside paths
      combined = carryVars next final.env true (Block cleanup)
      -- A write in finally also reaches a pending break target.
      complete ctx = if not final.writes then ctx else
        let update name original = case Map.lookup name final.env.values of
              Just b | b.at == original.at && b.assigned -> Just b
              _ -> Just original
        in ctx { values = Map.mapMaybeWithKey update ctx.values }
      exits = final.exits || noPath branches
      jumps = if final.exits then final.breaks else joinBreaks final.breaks (map complete (joinBreaks tried.breaks caught.breaks))
  in { env: complete combined, writes: flow.writes || tried.writes || caught.writes || final.writes
     , errors: flow.errors <> tried.errors <> caught.errors <> final.errors
     , yields: flow.yields <> tried.yields <> caught.yields <> final.yields
     , returns: flow.returns <> tried.returns <> caught.returns <> final.returns
     , exits: flow.exits || exits, breaks: addBreaks flow jumps }

catchBlock :: Context -> CatchClause -> Flow
catchBlock env h =
  let invalidType = typeErrors env.defs h.ty
      binding = case resolve env.defs h.ty of
        TInfer -> ok TUnknown
        TUnknown -> ok TUnknown
        TAny -> ok TAny
        _ | not (A.null invalidType) -> ok TAny
        _ -> invalid (diagnostic h.typeAt 1196 "Catch clause variable type annotation must be 'any' or 'unknown' if specified.")
      local = if h.name == "" then env else bind env h.at "catch" h.name binding.ty true
      checked = block (local { level = env.level + 1 }) h.body
      conflict = case _ of
        Var at kind name _ _ | name == h.name && (kind == "let" || kind == "const") ->
          [diagnostic at 2492 ("Cannot redeclare identifier '" <> name <> "' in catch clause.")]
        _ -> []
      issues = if inferred h.ty then A.concatMap conflict h.body else []
  in checked { errors = invalidType <> binding.errors <> (infer local h.init).errors <> issues <> checked.errors }

type Label = { test :: Expr, body :: Array Stmt, ty :: Type, errors :: Array Diagnostic }

fallback :: Label -> Boolean
fallback label = case label.test of
  Missing _ -> true
  _ -> false

checkSwitch :: Flow -> Expr -> Array CaseClause -> Flow
checkSwitch flow subject clauses =
  let env = flow.env
      value = infer env subject
      nested = env { level = env.level + 1, switchDepth = env.fn }
      scope = hoist nested (A.concatMap _.body clauses)
      ty = case subject of
        Unary _ "typeof" _ -> TUnion (map (\s -> TLiteral ("\"" <> s <> "\"") TString)
          ["bigint", "boolean", "function", "number", "object", "string", "symbol", "undefined"])
        _ -> value.ty
      labels = map (checkLabel scope.env ty) clauses
      exhaustive = A.any fallback labels || covered env.defs labels ty
      skip ctx = foldl (\acc l -> if fallback l then acc else caseScope subject l false acc) ctx labels
      start = { scope: scope.env, fall: Nothing, after: Map.empty, writes: flow.writes, yields: flow.yields, returns: flow.returns
              , errors: flow.errors <> value.errors <> scope.errors }
      visit state label =
        let direct = if fallback label then skip state.scope else caseScope subject label true state.scope
            entry = fromMaybe direct (joinPaths state.fall (Just direct))
            checked = foldl statement (startFlow entry label.errors) label.body
            next = carryVars state.scope checked.env false (Block label.body)
            -- Clauses share one lexical scope. Direct entry into the next
            -- clause sees a declaration's type without its initializer.
            remember ctx = case _ of
              Var _ storage name _ _ | storage /= "var" -> case Map.lookup name checked.env.values of
                Just b -> put ctx name (b { assigned = false })
                Nothing -> ctx
              _ -> ctx
        in { scope: foldl remember next label.body, fall: normal checked
           , after: joinBreaks state.after checked.breaks, writes: state.writes || checked.writes
           , yields: state.yields <> checked.yields
           , returns: state.returns <> checked.returns, errors: state.errors <> checked.errors }
      result = foldl visit start labels
      paths = joinPaths (Map.lookup "" result.after) result.fall
      end = if exhaustive then paths else joinPaths paths (Just (skip result.scope))
      outside = carryVars env result.scope false (Switch subject clauses)
  in flow { env = maybeProject outside end, writes = result.writes
          , breaks = addBreaks flow (Map.delete "" result.after)
          , errors = result.errors, yields = result.yields, returns = result.returns, exits = flow.exits || noPath end }

checkLabel :: Context -> Type -> CaseClause -> Label
checkLabel env subject clause =
  let value = infer env clause.test
      errors = case clause.test, value.ty of
        Missing _, _ -> []
        _, TNull -> []
        _, TUndefined -> []
        _, _ | Ops.comparable env.defs subject value.ty -> value.errors
        _, _ ->
          let actual = case resolve env.defs subject of
                TString -> widen value.ty
                TBoolean -> widen value.ty
                TNumber -> widen value.ty
                _ -> value.ty
          in value.errors <> [diagnostic (first clause.test) 2678
                ("Type '" <> describeType actual <> "' is not comparable to type '" <> describeType subject <> "'.")]
  in { test: clause.test, body: clause.body, errors, ty: value.ty }

-- Only singleton case values prove coverage. A string variable may match
-- one string at runtime, never the entire domain.
covered :: Definitions -> Array Label -> Type -> Boolean
covered defs labels = visit []
  where
  visit path ty = case ty of
    TNamed _ name _ | A.elem name path -> false
    _ -> case apparent defs ty of
      TUnion ts ->
        let seen = case ty of
              TNamed _ name _ -> A.cons name path
              _ -> path
        in not (A.null ts) && A.all (visit seen) ts
      TBoolean -> matches (TLiteral "true" TBoolean) && matches (TLiteral "false" TBoolean)
      t -> case unitValue defs t of
        Just _ -> matches t
        Nothing -> false
  matches ty = A.any (\l -> not (fallback l) && case unitValue defs l.ty of
    Just _ -> assignable defs ty l.ty
    _ -> false) labels

unitValue :: Definitions -> Type -> Maybe Expr
unitValue defs ty = case resolve defs ty of
  TLiteral text base -> Just (Literal 0 text base)
  TEnumMember _ _ text base -> Just (Literal 0 text base)
  TNull -> Just (Literal 0 "null" TNull)
  TUndefined -> Just (Literal 0 "undefined" TUndefined)
  _ -> Nothing

caseScope :: Expr -> Label -> Boolean -> Context -> Context
caseScope subject label positive env = case subject of
  Literal _ "true" TBoolean -> narrow env label.test positive
  _ -> case unitValue env.defs label.ty of
    Just lit -> narrow env (Binary 0 "===" subject lit) positive
    Nothing | positive ->
      let guardType name = narrow env (Binary 0 "===" (Unary 0 "typeof" subject)
            (Literal 0 ("\"" <> name <> "\"") TString)) true
      in case resolve env.defs label.ty of
        TString -> guardType "string"
        TNumber -> guardType "number"
        TBoolean -> guardType "boolean"
        _ -> env
    Nothing -> env

-- Async functions adopt their return value, including returned thenables.
-- Preserve contextual typing for fresh literals and function expressions.
asyncReturn :: Context -> Int -> Expr -> Typed
asyncReturn env at value =
  let contextual = case value of
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Arrow _ _ _ _ _ _ -> true
        _ -> false
      checked = case value of
        Call pos callee@(Member _ (Identifier _ "Promise") "resolve") [] [obj@(ObjectLit _ _)]
          | not (Map.member "Promise" env.values), not (inferred env.result) ->
            infer env (Call pos callee [{at: pos, ty: env.result}] [obj])
        _ | contextual -> check env Assignment at env.result value
        _ -> infer env value
      result = Async.unwrap (resolve env.defs) union at 1058 checked.ty
      issues = if contextual || inferred env.result || not (A.null result.errors) then []
               else mismatch env.defs Assignment at result.ty env.result
      ty = case value of
        Missing _ -> TVoid
        _ -> result.ty
  in { ty, errors: checked.errors <> result.errors <> issues }

signature :: Context -> Int -> ReturnSpec -> Array TypeParam -> Array Param -> Type -> Array Stmt -> Type -> Typed
signature env origin spec names raw result body target =
  let at = spec.at
      defs = parameters env.defs names
      -- The receiver is a pseudo-parameter. Contextual argument positions
      -- count only runtime values. Arrows retain their lexical receiver.
      signatureParams = case resolve env.defs target of
        TFunction _ params _ -> params
        _ -> []
      contextual = case A.head raw of
        Just p | p.name == "this" -> signatureParams
        _ -> runtimeParameters signatureParams
      canInfer = required (runtimeParameters raw) <= A.length (runtimeParameters signatureParams)
      param i p = case A.index contextual i of
        Just t | canInfer && inferred p.ty -> p { ty = t.ty }
        _ -> p
      ps = A.mapWithIndex param raw
      declarations p = case p.pattern of
        Just pattern -> bindings pattern
        Nothing -> [{ at: p.at, name: p.name }]
      validateName state p =
        let repeated = case Map.lookup p.name state.seen of
              Just old -> [duplicate old p.name, duplicate p.at p.name]
              Nothing -> []
        in state { seen = Map.insert p.name p.at state.seen, errors = state.errors <> repeated }
      validate state p =
        let next = foldl validateName state (declarations p)
            misplaced = if state.optional && not p.optional && not p.rest then
                [diagnostic p.at 1016 "A required parameter cannot follow an optional parameter."]
              else []
        in next { optional = state.optional || p.optional && not (Defaults.defaulted p), errors = next.errors <> misplaced }
      patterned = A.any (\p -> case p.pattern of
        Just _ -> true
        Nothing -> false) ps
      validity = if A.length ps < 2 && not patterned then [] else
          (foldl validate { seen: Map.empty, optional: false, errors: [] } ps).errors
      implicit = case _ of
        Identifier pos name -> [diagnostic pos 7031 ("Binding element '" <> name <> "' implicitly has an 'any' type.")]
        ObjectLit _ fs -> A.concatMap (implicit <<< _.value) fs
        ArrayLit _ xs -> A.concatMap implicit xs
        Spread _ x -> implicit x
        _ -> []
      issues i p
        | not p.rest && inferred p.ty, Just pattern <- p.pattern = implicit pattern
        | spec.async && p.name == "await" = [diagnostic p.at 1359 "Identifier expected. 'await' is a reserved word that cannot be used here."]
        | not p.rest && inferred p.ty =
            [diagnostic p.at 7006 ("Parameter '" <> p.name <> "' implicitly has an 'any' type.")]
        | not p.rest = typeErrors defs p.ty
        | otherwise =
            let position = if i + 1 < A.length ps then [diagnostic p.at 1014 "A rest parameter must be last in a parameter list."] else []
                opt = if p.optional then [diagnostic (p.at + 2) 1047 "A rest parameter cannot be optional."] else []
                array = case resolve defs p.ty of
                  TInfer -> [diagnostic p.at 7019 ("Rest parameter '" <> p.name <> "' implicitly has an 'any[]' type.")]
                  TArray _ | not p.optional -> []
                  TAny -> []
                  _ -> [diagnostic p.at 2370 "A rest parameter must be of an array type."]
            in position <> array <> opt <> typeErrors defs p.ty
      arg scope p = case p.pattern of
        Nothing -> scope { env = bind scope.env p.at "parameter" p.name (optional p.optional p.ty) true }
        Just pattern ->
          let declared = destructure check scope.env "parameter" pattern (optional p.optional p.ty) (Missing p.at)
          in declared { errors = scope.errors <> declared.errors }
      generator = if spec.generator then Just (Generators.signature defs spec.async at result target) else Nothing
      expected = case generator of
        Just g -> g.types.returned
        Nothing | spec.async && not (inferred result) -> (Async.unwrap (resolve defs) union at 1058 result).ty
        _ -> returnValue result
      annotation = case generator of
        Just g -> g.errors
        Nothing | not spec.async || inferred result -> []
        _ -> case resolve defs result of
          TNamed _ "Promise" [_] -> []
          _ | TNamed _ "Promise" _ <- result -> []
          _ -> [diagnostic at 1064 ("The return type of an async function or method must be the global Promise<T> type. Did you mean to write 'Promise<" <> describeType expected <> ">'?")]
      inner = env { level = env.level + 1, fn = env.fn + 1, fnLevel = env.level + 1, defs = defs
                  , result = expected, async = spec.async
                  , generator = map (\g -> { explicit: g.explicit, types: g.types }) generator }
      receiver = if not spec.dynamicThis then inner else
        let fresh = inner { values = Map.delete "super" (Map.delete "this" inner.values) }
        in case A.head signatureParams of
          Just p | p.name == "this" -> bind fresh origin "this" "this" p.ty true
          _ -> fresh
      bound = Defaults.parameters check arg receiver ps
      locals = bound.scope
      checked = block locals.env body
      inferredResult = if A.null checked.returns then (if spec.async && checked.exits && not spec.generator then TNever else TVoid)
                       else optional (not checked.exits) (union checked.returns)
      actual
        | not (inferred result || tupleHint result) = result
        | spec.generator = Generators.inferredType defs spec.async checked.yields inferredResult
        | spec.async = Async.promise inferredResult
        | otherwise = inferredPredicate locals.env (runtimeParameters ps) body inferredResult
      move d = if spec.async && inferred result && (d.code == 1058 || d.code == 1062) then d { at = origin } else d
      missing = case resolve defs expected of
        _ | checked.exits || spec.generator && inferred result -> []
        TUnknown | spec.async && not spec.generator && A.null checked.returns ->
          [diagnostic at 2355 "A function whose declared type is neither 'undefined', 'void', nor 'any' must return a value."]
        _ | assignable defs TUndefined expected -> []
        TNever -> [diagnostic at 2534 "A function returning 'never' cannot have a reachable end point."]
        _ | A.null checked.returns ->
          [diagnostic at 2355 "A function whose declared type is neither 'undefined', 'void', nor 'any' must return a value."]
        _ -> [diagnostic at 2366 "Function lacks ending return statement and return type does not include 'undefined'."]
  in { ty: TFunction names bound.params actual
     , errors: parameterErrors env.defs names <> validity <> A.concat (A.mapWithIndex issues ps) <> returnErrors checked.env.defs ps result <> locals.errors <> annotation <> map move checked.errors <> missing
     }

-- Infer a guard only from a single return testing a parameter directly.
-- An explicit boolean annotation or additional control flow opts out.
inferredPredicate :: Context -> Array Param -> Array Stmt -> Type -> Type
inferredPredicate env ps [Return _ test@(Binary _ op left right)] TBoolean
  | A.elem op ["===", "==", "!==", "!="] =
      let subject = case left, right of
            Unary _ "typeof" x, Literal _ _ TString -> Just x
            Literal _ _ TString, Unary _ "typeof" x -> Just x
            x, Literal _ _ _ -> Just x
            Literal _ _ _, x -> Just x
            _, _ -> Nothing
          args = A.filter (\p -> not p.rest) ps
      in case subject of
        Just (Identifier at name) | Just i <- A.findIndex (\p -> p.name == name) args, Just p <- A.index args i ->
          let after = Scope.narrow env test true
              input = optional p.optional p.ty
          in case Map.lookup name after.values of
            Just b | not (isAny input) && not (assignable env.defs input b.ty) -> case b.ty of
              TNever -> TBoolean
              narrowed -> TPredicate at name i false narrowed
            _ -> TBoolean
        _ -> TBoolean
inferredPredicate _ _ _ other = other

-- Keep the selected signature's instantiated predicate while testing a
-- call. Other expressions and value contexts see boolean or void.
testValue :: Context -> Expr -> Typed
testValue env call@(Call _ _ _ _) = expression env TInfer call
testValue env value = infer env value

assertionError :: Context -> Expr -> Maybe Diagnostic
assertionError env callee =
  let root = case _ of
        Identifier _ name -> case Map.lookup name env.values of
          Just b | not b.explicit -> Just (diagnostic (first callee) 2775 "Assertions require every name in the call target to be declared with an explicit type annotation.")
          _ -> Nothing
        Member _ owner _ -> root owner
        _ -> Just (diagnostic (first callee) 2776 "Assertions require the call target to be an identifier or qualified name.")
  in root callee

applyPredicate :: Context -> Expr -> Boolean -> Type -> Context
applyPredicate env expr positive result = case expr, result of
  Call _ fn _ args, TPredicate _ name i _ target ->
    let receiver = case fn of
          Member _ owner _ -> Just owner
          Index _ owner _ -> Just owner
          _ -> Nothing
        subject = if name == "this" then receiver else A.index args i
    in case subject of
      Just arg | inferred target -> narrow env arg true
      Just arg ->
        let ty = if name == "this" then substitute (Map.singleton "this" (infer env arg).ty) target else target
        in Scope.narrowBy env arg positive (Just ty)
      Nothing -> env
  _, _ -> env

narrow :: Context -> Expr -> Boolean -> Context
narrow env expr positive = case expr of
  Call _ _ _ _ -> narrowResult (testValue env expr) env expr positive
  Unary _ "!" condition -> narrow env condition (not positive)
  Binary _ op a b | (op == "&&" && positive) || (op == "||" && not positive) ->
    narrow (narrow env a positive) b positive
  _ -> Scope.narrow env expr positive

narrowResult :: Typed -> Context -> Expr -> Boolean -> Context
narrowResult test env expr positive = case expr, test.ty of
  Call _ _ _ _, TPredicate _ _ _ false _ | A.null test.errors -> applyPredicate env expr positive test.ty
  Call _ _ _ _, _ -> Scope.narrow env expr positive
  _, _ -> narrow env expr positive

infer :: Context -> Expr -> Typed
infer env = check env Assignment 0 TInfer

-- A fresh discriminated literal has a contextual type when its tags select
-- exactly one member. Retain the union if there is no unique selection.
objectContext :: Definitions -> Type -> Array Property -> Type
objectContext defs target props = case resolve defs target of
  TUnion ts ->
    let candidate t = case fieldsOf defs t of
          Nothing -> false
          Just fs -> A.all (matches fs) props
        tag (Literal _ raw primitive) = Just (TLiteral raw primitive)
        tag (Template _ {literal: Just raw}) = Just (TLiteral raw TString)
        tag _ = Nothing
        -- A tag may represent several alternatives within one arm.
        -- Open types like string are compatible, but cannot select an arm.
        finite t = case resolve defs t of
          TLiteral _ _ -> true
          TUnion parts -> A.all (case _ of
            TLiteral _ _ -> true
            _ -> false) parts
          _ -> false
        matches fs prop = case tag prop.value, fieldNamed prop.name fs of
          Just literal, Just field | finite field.ty -> assignable defs literal field.ty
          _, _ -> true
        tagged t = case fieldsOf defs t of
          Nothing -> false
          Just fs -> A.any (\prop -> case tag prop.value, fieldNamed prop.name fs of
            Just _, Just field | finite field.ty -> true
            _, _ -> false) props
        -- If the discriminants are inconclusive, missing required keys
        -- can still rule out an arm of an options union. A spread may
        -- provide those keys, so keep the full union in that case.
        complete t = case fieldsOf defs t of
          Nothing -> false
          Just fs -> A.all (\f -> not (isNamed f) || f.optional || A.any (\p -> p.name == f.name) props) fs
        -- A failed literal test can leave just an unrelated branch
        -- without the tested member. Prefer the branch that supplies
        -- the literal's keys so we can diagnose the bad value there.
        fallback _ = case A.filter complete ts of
          [t] -> t
          _ -> target
    in case A.filter candidate ts of
      [t] | tagged t || complete t || A.any (isSpread <<< _.value) props -> t
      choices | not (A.any (isSpread <<< _.value) props) -> case A.filter complete choices of
        [t] -> t
        _ -> fallback unit
      _ -> target
  _ -> target

-- A tuple of inference slots asks for positional inference without
-- imposing a concrete return type or discarding a candidate's own type.
tupleHint :: Type -> Boolean
tupleHint (TTuple _ slots) = not (A.null slots) && A.all inferred slots
tupleHint _ = false

arrayHint :: Type -> Boolean
arrayHint (TReadonlyArray t) = tupleHint t
arrayHint _ = false

-- Contextual checking descends into fresh literals so errors point to
-- individual members/elements. Stored object values use structural typing.
check :: Context -> Use -> Int -> Type -> Expr -> Typed
check env use at target expr =
  let finish result =
        if inferred target || tupleHint target || arrayHint target || not (A.null result.errors) then result
        else result { errors = mismatch env.defs use at result.ty target }
      contextual value = case value of
        ObjectLit _ _ -> true
        ArrayLit _ _ -> true
        Arrow _ _ _ _ _ _ -> true
        Conditional _ _ yes no -> contextual yes || contextual no
        _ -> false
  in case expr of
    Conditional start condition yes no | not (inferred target) && contextual expr ->
      let test = guardValue env start condition [Expression yes] false
          branch positive = check (narrowResult test env condition positive) use at target
          a = branch true yes
          b = branch false no
      in { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
    ObjectLit _ raw ->
      let keys = ObjectKeys.prepare env raw
          props = keys.props
          context = objectContext env.defs target props
          fields = fromMaybe [] (fieldsOf env.defs context)
          property p =
            let match = ObjectKeys.expected env.defs p fields
                expected = case match of
                  Just f -> optional f.optional f.ty
                  Nothing -> case context of
                    TNamed _ "Object" [] | TNamed (-2) "Object" [] <- resolve env.defs context ->
                      fromMaybe TInfer (Library.member (Library.reference "Object") p.name)
                    _ -> TInfer
                checked = check env Assignment p.at expected p.value
                ty = case use of
                  Satisfaction -> if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ | inferred expected -> if Assertion.asserted p.value then checked.ty else widen checked.ty
                  -- A contextual type guides a fresh object's inference.
                  -- Preserve its own members and discriminants when a
                  -- generic parameter captures this literal.
                  _ | ObjectLit _ _ <- p.value -> checked.ty
                  _ | TLiteral _ _ <- checked.ty ->
                    if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ -> expected
            in { field: {at: p.at, numeric: p.numeric, kind: ObjectKeys.kind p, name: p.name, optional: false, ty}, errors: ObjectKeys.valueErrors p checked.ty expected checked.errors }
          spread = A.any (isSpread <<< _.value) props
          own = if spread then A.filter (not <<< isSpread <<< _.value) props else props
          result = if spread then objectLiteral env.defs (infer env) property props else
            let parts = map property props
            in { ty: TObject (map _.field parts), errors: A.concatMap _.errors parts }
          errors = keys.errors <> propertyErrors own <> result.errors
          extra = if A.null fields || not (A.null errors) then [] else
            case A.find (\p -> case ObjectKeys.expected env.defs p fields of
                    Just _ -> false
                    Nothing -> true) own of
              Nothing -> []
              Just p -> [diagnostic p.at 2353 ("Object literal may only specify known properties, and '" <> ObjectKeys.label p <> "' does not exist in type '" <> describeType context <> "'.")]
      in finish (result { errors = errors <> extra })
    Cast pos value@(ArrayLit _ _) (TNamed _ "const" []) ->
      let result = Assertion.constant env (infer env) pos value
          ty = case resolve env.defs target, result.ty of
            TArray _, TTuple _ ts -> TTuple false ts
            TTuple false _, TTuple _ ts -> TTuple false ts
            _, _ -> result.ty
      in finish (result { ty = ty })
    ArrayLit _ values | TTuple ro ts <- resolve env.defs target, A.any isSpread values ->
      finish (tupleLiteral env (infer env) (\t e -> check env Assignment (first e) t e) ro ts values)
    ArrayLit _ values | TTuple ro ts <- resolve env.defs target ->
      let fixed = A.takeWhile (not <<< restSlot) ts
          item i e = check env Assignment (first e) (fromMaybe TInfer (map slotType (A.index fixed i))) e
          parts = A.mapWithIndex item values
          slots = if tupleHint target then map (widen <<< _.ty) parts else map _.ty parts
      in finish { ty: TTuple ro slots, errors: A.concatMap _.errors parts }
    ArrayLit _ values ->
      let expected = case resolve env.defs target of
            TReadonlyArray t -> t
            TArray t -> t
            TObject fs -> case indexField (resolve env.defs) TNumber fs of
              Just {kind: IndexKey _ TNumber, ty} -> ty
              _ -> TInfer
            _ -> TInfer
          dynamic (Spread _ (ArrayLit _ _)) = false
          dynamic e = isSpread e
          allSpread = A.all dynamic values
          item e = if allSpread then infer env e else check env Assignment (first e) expected e
          results = map item values
          elementOf e r = if Assertion.asserted e then r.ty else widen r.ty
          element = if inferred expected || tupleHint expected || allSpread then union (A.zipWith elementOf values results) else expected
          -- A non-tuple spread makes the remaining positions variable.
          -- TypeScript falls back to the suffix element type when reporting
          -- a failed positional check, and to the array for pure spreads.
          errors = case A.findIndex dynamic values of
            Just i | not allSpread && not (inferred expected) ->
              let suffix = union (map (widen <<< _.ty) (A.drop i results))
                  issues j r = case A.index values j of
                    Just e | j >= i && A.null r.errors -> mismatch env.defs Assignment (first e) suffix expected
                    _ -> r.errors
              in A.concat (A.mapWithIndex issues results)
            _ -> A.concatMap _.errors results
      in finish { ty: TArray element, errors }
    Arrow start names ps result spec body ->
      let callback = case resolve env.defs target of
            TObject fs | Just f <- A.find isCall fs -> f.ty
            TUnion choices -> case A.filter isFunction choices of
              [candidate] -> candidate
              _ -> target
            t -> t
          isFunction = case _ of
            TFunction _ _ _ -> true
            _ -> false
          context = case callback of
            _ | spec.async || spec.generator -> result
            TFunction _ _ (TUnion ts) | A.any inferred ts -> result
            TFunction _ _ TVoid -> result
            -- An unknown return context imposes no result constraint.
            -- Infer the body so a callback can preserve its type predicate.
            TFunction _ _ TUnknown -> result
            TFunction _ _ (TPredicate _ _ _ _ _) -> result
            TFunction _ _ t | inferred result && A.any (\p -> inferred p.ty) ps -> t
            _ -> result
          checked = signature env (if spec.concise || at == 0 then start else at) spec names ps context body callback
      in case callback of
        TFunction _ contextualParams _ | spec.async && spec.concise && inferred result && A.null checked.errors && required ps <= A.length contextualParams ->
          let pos = case body of
                [Return ret _] -> ret
                _ -> at
          in checked { errors = mismatch env.defs use pos checked.ty target }
        TFunction _ params _ | required ps > A.length params ->
          checked { errors = checked.errors <> mismatch env.defs use at checked.ty target }
        _ -> finish checked
    _ ->
      let raw = expression env target expr
          value = case raw.ty of
            TPredicate _ _ _ _ _ -> raw { ty = returnValue raw.ty }
            _ -> raw
      in if inferred target || tupleHint target || arrayHint target then value else
           value { errors = value.errors <> mismatch env.defs use at value.ty target }

logical :: String -> Boolean
logical op = op == "&&" || op == "||" || op == "??"

type Guard = { body :: Array Stmt, statement :: Boolean }

guardValue :: Context -> Int -> Expr -> Array Stmt -> Boolean -> Typed
guardValue env at condition body statement =
  let value = case condition of
        Binary start op a b | logical op -> shortCircuit env TInfer (Just {body, statement}) start op a b
        _ -> Conditions.known env condition body (testValue env condition)
  in Conditions.test env at condition value

-- Pass the guarded body down the logical chain. Evaluate each operand
-- once, in the flow environment that can actually reach it.
shortCircuit :: Context -> Type -> Maybe Guard -> Int -> String -> Expr -> Expr -> Typed
shortCircuit env context guard at op a b =
  let operand scope target body value = case value of
        Binary start inner x y | logical inner -> shortCircuit scope target body start inner x y
        _ ->
          let typed = case value of
                ObjectLit _ _ | not (inferred target) -> check scope Assignment (first value) target value
                _ -> infer scope value
          in case body of
            Just g -> Conditions.known scope value g.body typed
            _ -> typed
      guarded = if op /= "&&" then guard else
        let outer = case guard of
              Just g | g.statement -> g.body
              _ -> []
            body = case b of
              Identifier _ _ -> outer
              _ -> A.cons (Expression b) outer
        in Just { body, statement: true }
      initial = operand env (if op == "&&" then TInfer else context) guarded a
      left = if op == "??" then Conditions.coalescing env a initial else Conditions.test env at a initial
      next = if op == "??" then env else narrow env a (op == "&&")
      reach = Ops.reaches env.defs op left.ty
      -- A repeated identifier in an unreachable fallback has already
      -- been tested and is narrowed to never on this branch.
      fallback = if op == "||" && not reach && sameReference a b then Nothing else guard
      right = operand next (if reach then context else TInfer) fallback b
      result = Optional.binary env at op a left b right
  -- In an OR chain the whole result can be a known callable, promise
  -- or enum member even when the first operand by itself is optional.
  in case a, guard of
    Binary _ inner _ _, _ | logical inner -> result
    _, Just g | op /= "&&", reach -> Conditions.known env a g.body result
    _, _ -> result

writeBinding :: Context -> String -> Int -> String -> Typed
writeBinding env op at name =
  let update = op == "++" || op == "--"
  in case Map.lookup name env.values of
    Just binding ->
      let forbid code reason =
            { ty: TAny, errors: A.snoc (accessErrors env at name binding false)
              (diagnostic at code ("Cannot assign to '" <> name <> "' because it is " <> reason <> ".")) }
      in case binding.storage of
        kind | kind == "const" || kind == "ambient" -> forbid 2588 "a constant"
        kind | kind == "class" || kind == "ambient-class" -> forbid 2629 "a class"
        kind | kind == "ambient-fn" || kind == "function" -> forbid 2630 "a function"
        "import" -> forbid 2632 "an import"
        "namespace" -> forbid 2631 "a namespace"
        _ -> { ty: if update then binding.ty else binding.declared
             , errors: accessErrors env at name binding (op /= "=") }
    Nothing | Map.member ("@namespace#" <> name) env.defs -> readValue env at name
    Nothing -> invalid (unknownName at name)

expression :: Context -> Type -> Expr -> Typed
expression env context expr =
  let with errors result = result { errors = errors <> result.errors }
      eval = infer env
      -- The option only adds undefined to a read. A write still checks
      -- the value against the declared type, including nested receivers.
      property writes strict at obj name =
        let value = Optional.receiver env false obj (eval obj)
            result = Ops.member env strict at obj value.ty name
        in with value.errors (if not writes then result
            else if CU.take 1 name == "#" then Ops.privateWrite env obj at name result
            else Assertion.writable env (Just name) obj (first obj) at value.ty (TLiteral (show name) TString) result)
      indexed writes strict start obj key =
        let value = Optional.receiver env false obj (eval obj)
            index = eval key
            result = Ops.index env strict start obj key value.ty index.ty
        in with (value.errors <> index.errors) (if writes then Assertion.writable env Nothing obj start (first key) value.ty index.ty result else result)
      writable op lhs =
        let update = op == "++" || op == "--"
        in case lhs of
            Identifier at name -> writeBinding env op at name
            Chain _ _ _ -> Optional.write env op lhs (eval lhs)
            Member at obj name -> property true (update && env.noUncheckedIndexedAccess) at obj name
            Index start obj key -> indexed true (update && env.noUncheckedIndexedAccess) start obj key
            _ | update -> invalid (diagnostic (first lhs) 2357 "The operand of an increment or decrement operator must be a variable or a property access.")
            _ -> invalid (diagnostic (first lhs) 2364 "The left-hand side of an assignment expression must be a variable or a property access.")
  in case expr of
    Chain _ _ value -> Optional.chain check env value
    Optional owner -> eval owner
    Spread _ operand ->
      let value = eval operand
      in with value.errors (iterable env (first operand) value.ty)
    Missing _ -> ok TUndefined
    Template _ template -> Interpolation.evaluate env eval (Interpolation.contextual env.defs context) template
    Literal at "undefined" TUndefined | Map.member "undefined" env.values -> readValue env at "undefined"
    Literal _ value ty -> case ty of
      TString -> ok (TLiteral value ty)
      TBoolean -> ok (TLiteral value ty)
      TNumber -> ok (TLiteral value ty)
      _ -> ok ty
    Identifier at name -> readValue env at name
    Member at obj name -> property false env.noUncheckedIndexedAccess at obj name
    Index start obj key -> indexed false env.noUncheckedIndexedAccess start obj key
    New at callee types args ->
      let fn = eval callee
          arg target e = check env Argument (first e) target e
          targetType = if not (A.null fn.errors) && isAny fn.ty then TInfer else fn.ty
      in with fn.errors (construct env arg at targetType types args)
    Call at callee types args ->
      let fn = case callee of
            Arrow start ns ps _ spec _ | spec.generator && not (inferred context) ->
              check env Assignment start (TFunction ns ps context) callee
            Identifier pos "super" | env.fn /= env.constructorFn ->
              invalid (diagnostic pos 2337 "Super calls are not permitted outside constructors or in nested functions inside constructors.")
            Identifier pos "super" -> case env.superCall of
              TInfer -> invalid (diagnostic pos 2335 "'super' can only be referenced in a derived class.")
              TNull -> invalid (diagnostic pos 17005 "A constructor cannot contain a 'super' call when its class extends 'null'.")
              signatureType -> ok signatureType
            Identifier pos "await" | not env.async && env.fn /= 0 && not (Map.member "await" env.values) ->
              invalid (diagnostic pos 2311 "Cannot find name 'await'. Did you mean to write this in an async function?")
            _ -> Optional.receiver env true callee (eval callee)
          -- Project an array's tuple context through a generic callback
          -- returning its element type (for instance Array.map).
          arg target e = case context, fn.ty, target of
            TReadonlyArray item, TFunction [v] _ (TArray (TNamed _ n [])), TFunction ns ps TInfer
              | tupleHint item && n == v.name -> check env Argument (first e) (TFunction ns ps item) e
            _, _, _ -> check env Argument (first e) target e
      in with fn.errors (invoke env.defs arg at callee fn types args)
    Unary at op operand | op == "yield" || op == "yield*" ->
      (Generators.suspend check env context false at op operand).value
    Unary at "await" operand ->
      let value = eval operand
          scope = if env.async || env.fn == 0 then []
                  else [diagnostic at 1308 "'await' expressions are only allowed within async functions and at the top levels of modules."]
      in with (scope <> value.errors) (Async.unwrap (resolve env.defs) union at 1320 value.ty)
    Unary _ op operand | op == "++" || op == "--" ->
      let value = writable op operand
          errors = if assignable env.defs value.ty TNumber then []
                   else [diagnostic (first operand) 2356 "An arithmetic operand must be of type 'any', 'number', 'bigint' or an enum type."]
      in { ty: TNumber, errors: value.errors <> errors }
    Unary at op operand ->
      let value = if op == "!" then Conditions.test env (at + 1) operand (eval operand) else eval operand
      in value { ty = Ops.unary env.defs op value.ty }
    Binary _ "=" (ArrayLit at slots) rhs ->
      let source = eval rhs
          element = Generators.consuming env.defs false 2765 at source.ty
          slot i target = case target of
            Missing _ -> []
            Spread _ value ->
              let dest = writable "=" value
              in dest.errors <> mismatch env.defs Assignment (first value) (TArray element.ty) dest.ty
            _ ->
              let dest = writable "=" target
                  current = case apparent env.defs source.ty of
                    TTuple _ ts -> fromMaybe TUndefined (tupleAt env.noUncheckedIndexedAccess ts i)
                    _ -> optional env.noUncheckedIndexedAccess element.ty
              in dest.errors <> mismatch env.defs Assignment (first target) current dest.ty
      in with (element.errors <> A.concat (A.mapWithIndex slot slots)) source
    Binary _ "=" lhs rhs ->
      let left = writable "=" lhs
      in with left.errors (check env Assignment (first lhs) left.ty rhs)
    Binary at op a b | A.elem op ["+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^="] ->
      let left = writable op a
          right = eval b
          operation = Ops.binary env.defs at (CU.dropRight 1 op) a left.ty b right.ty
          errors = mismatch env.defs Assignment (first a) operation.ty left.ty
      in with (left.errors <> right.errors <> errors) operation
    Binary at op a b | logical op -> shortCircuit env context Nothing at op a b
    Binary at op a b ->
      with (Conditions.comparison env at op a b) (Optional.binary env at op a (eval a) b (eval b))
    Conditional at condition yes no ->
      let test = guardValue env at condition [Expression yes] false
          a = infer (narrowResult test env condition true) yes
          b = infer (narrowResult test env condition false) no
      in { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
    Cast at value (TNamed _ "const" []) -> Assertion.constant env eval at value
    Cast _ value ty ->
      let result = case value of
            Unary _ "yield" _ -> expression env ty value
            _ -> eval value
          unrelated = if assignable env.defs (widen result.ty) ty || assignable env.defs ty (widen result.ty) then []
                      else [diagnostic (first value) 2352 ("Conversion of type '" <> describeType (widen result.ty) <> "' to type '" <> describeType ty <> "' may be a mistake because neither type sufficiently overlaps with the other. If this was intentional, convert the expression to 'unknown' first.")]
      in { ty, errors: result.errors <> typeErrors env.defs ty <> unrelated }
    Satisfies at value ty -> with (typeErrors env.defs ty) (check env Satisfaction at ty value)
    ObjectLit _ _ -> eval expr
    ArrayLit _ _ -> eval expr
    Arrow _ _ _ _ _ _ -> eval expr
