module Typurs.Checker (Binding, checker, checkModule) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.Bindings (ambientErrors, forInErrors, propertyErrors)
import Typurs.Check.Calls (call)
import Typurs.Check.Classes (checkClass, construct)
import Typurs.Check.Heritage (interfaceErrors)
import Typurs.Check.Operators as Ops
import Typurs.Check.Relation (Use(..), assignable, fieldsOf, mismatch)
import Typurs.Check.Scope (Context, Typed, bind, carryVars, empty, fixedBinding, hoist, invalid, narrow, ok, put, readValue, variable)
import Typurs.Check.Validation (aliasCycles, parameterErrors, typeErrors)
import Typurs.Check.Types
import Typurs.Syntax (FieldKind(..), CaseClause, CatchClause, TypeParam, Diagnostic, Expr(..), Param, Property, Type(..), Stmt(..))

type Binding = { name :: String, ty :: Type, typeOnly :: Boolean, params :: Array TypeParam }

type Flow =
  { env :: Context
  , errors :: Array Diagnostic
  , returns :: Array Type
  , exits :: Boolean
  , breaks :: Breaks
  , writes :: Boolean
  }

checker :: Boolean -> Array Stmt -> Array Diagnostic
checker strictIndex statements = ordered (block (empty { noUncheckedIndexedAccess = strictIndex }) statements).errors

ordered :: Array Diagnostic -> Array Diagnostic
ordered errors
  | A.length errors < 2 = errors
  | otherwise = foldl distinct [] (A.sortBy (\a b -> compare a.at b.at <> compare a.code b.code) errors)
  where
  distinct acc d = case A.last acc of
    Just prev | prev.at == d.at && prev.code == d.code && prev.message == d.message -> acc
    _ -> A.snoc acc d

checkModule :: Boolean -> Array Binding -> Array Stmt -> { diagnostics :: Array Diagnostic, bindings :: Array Binding }
checkModule strictIndex imports statements =
  let result = block (foldl addImport (empty { noUncheckedIndexedAccess = strictIndex }) imports) statements
      value name = map (\v -> {name, ty: v.ty, typeOnly: false, params: []}) (Map.lookup name result.env.values)
      alias at name = case Map.lookup name result.env.defs of
        Just (AliasBody params ty pos _ _) | pos == at -> Just { name, ty, typeOnly: true, params }
        _ -> Nothing
      expose = case _ of
        Var _ _ name _ _ -> A.fromFoldable (value name)
        Function _ name _ _ _ _ _ -> A.fromFoldable (value name)
        Class cls -> A.catMaybes [alias cls.at cls.name, value cls.name]
        Alias at name _ _ _ -> A.fromFoldable (alias at name)
        _ -> []
  in { diagnostics: ordered result.errors, bindings: A.concatMap expose statements }
  where
  addImport env binding =
    if binding.typeOnly then env { defs = Map.insert binding.name (AliasBody binding.params binding.ty 0 (-1) false) env.defs }
    else bind env 0 "import" binding.name binding.ty true

block :: Context -> Array Stmt -> Flow
block env statements =
  let scope = hoist env statements
  in foldl statement (startFlow scope.env scope.errors) statements

startFlow :: Context -> Array Diagnostic -> Flow
startFlow env errors = { env, errors, returns: [], exits: false, breaks: Map.empty, writes: false }

statement :: Flow -> Stmt -> Flow
statement flow stmt =
  let env = flow.env
      append errors = flow.errors <> errors
  in case stmt of
    Alias at name names ty true ->
      flow { errors = append (parameterErrors env.defs names <> interfaceErrors (env { defs = parameters env.defs names }) at name ty) }
    Alias at name names ty false ->
      let defs = parameters env.defs names
          cycle = aliasCycles defs at name ty
      in flow { errors = append (parameterErrors env.defs names <> cycle <> typeErrors defs ty) }
    Class cls ->
      let result = checkClass check env cls
      in flow { errors = append (parameterErrors env.defs cls.params <> result.errors), env = result.env }
    Var at storage name annotation _ | storage == "ambient" || storage == "ambient-fn" ->
      let issues = if storage == "ambient-fn" then ambientErrors at name annotation else []
      in flow { errors = append (issues <> typeErrors env.defs annotation) }
    Var at storage name annotation value ->
      let present = case value of
            Missing _ -> false
            _ -> true
          checked = if present then check (env { initializing = at }) Assignment at annotation value
                    else if storage == "const" then invalid (diagnostic at 1155 "'const' declarations must be initialized.")
                    else ok TAny
          ty = if not (inferred annotation) then annotation
               else if storage == "const" then checked.ty
               else if isAny checked.ty && not (A.null checked.errors) then TInfer
               else case checked.ty of
                 TNull -> TAny
                 TUndefined -> TAny
                 TArray TNever -> TArray TAny
                 _ -> widen checked.ty
          issues = typeErrors env.defs annotation <> checked.errors
          decl = if fixedBinding env storage annotation value then { env, errors: [] }
                 else variable env at storage name ty (present || storage == "ambient-var")
      in flow { errors = append (issues <> decl.errors), env = decl.env }
    Function at name names ps result returnAt body ->
      let fn = signature env returnAt names ps result body TInfer
      in flow { env = bind env at "function" name fn.ty true, errors = append fn.errors }
    Return at value ->
      let checked = check env Assignment at env.result value
      in flow { errors = append checked.errors, returns = A.snoc flow.returns checked.ty, exits = true }
    Expression value ->
      let checked = infer env value
          next = case value of
            Binary _ "=" (Identifier _ name) _ -> case Map.lookup name env.values of
              Just b ->
                let ty = case resolve env.defs b.declared of
                      TUnion _ | A.null checked.errors && not (isAny checked.ty) -> checked.ty
                      _ -> b.declared
                in put env name (b { assigned = true, ty = ty })
              Nothing -> env
            _ -> env
          writes = case value of
            Binary _ "=" (Identifier _ _) _ -> true
            _ -> false
      in flow { env = next, errors = append checked.errors, writes = flow.writes || writes }
    Switch subject clauses -> checkSwitch flow subject clauses
    Try attempt handler cleanup -> checkTry flow attempt handler cleanup
    Block body ->
      let result = block (env { level = env.level + 1 }) body
          outside = carryVars env result.env true stmt
      in flow { env = if result.writes then project outside result.env else outside
              , writes = flow.writes || result.writes
              , breaks = addBreaks flow result.breaks
              , errors = append result.errors, returns = flow.returns <> result.returns, exits = flow.exits || result.exits }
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
              , returns = flow.returns <> result.returns, exits = flow.exits || noPath paths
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
    Loop init condition step body ->
      let head = block (env { level = env.level + 1, loop = env.fn }) init
          test = infer head.env condition
          scope = narrow head.env condition true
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
              , returns = flow.returns <> checked.returns }
    ForEach ofValues at storage name annotation collection body ->
      let inner = env { level = env.level + 1, loop = env.fn }
          pending = if storage == "var" then inner else bind inner at storage name TInfer false
          value = infer (pending { initializing = at }) collection
          annotated = if inferred annotation then [] else if ofValues
            then [diagnostic at 2483 "The left-hand side of a 'for...of' statement cannot use a type annotation."]
            else [diagnostic at 2404 "The left-hand side of a 'for...in' statement cannot use a type annotation."]
          cycle d = if d.at == at && d.code == 7022 && not (inferred annotation) then
              diagnostic at 2502 ("'" <> name <> "' is referenced directly or indirectly in its own type annotation.")
            else d
          element = if ofValues then iterable env (first collection) value.ty
                    else { ty: TString, errors: forInErrors env.defs (first collection) value.ty }
          decl = variable inner at storage name element.ty true
          checked = block decl.env body
      in flow { env = carryVars env checked.env false stmt
              , breaks = addBreaks flow (Map.delete "" checked.breaks)
              , errors = append (annotated <> typeErrors env.defs annotation <> map cycle value.errors <> element.errors <> decl.errors <> checked.errors)
              , returns = flow.returns <> checked.returns }
    If condition yes no ->
      let test = infer env condition
          nested = env { level = env.level + 1 }
          a = block (narrow nested condition true) yes
          left = carryVars env a.env (case condition of
            Literal _ "true" TBoolean -> true
            _ -> false) (Block yes)
          b = block (narrow (left { level = nested.level }) condition false) no
          merged = carryVars left b.env (case condition of
            Literal _ "false" TBoolean -> true
            _ -> false) (Block no)
          next = if a.exits /= b.exits then narrow merged condition b.exits else merged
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
      start = { scope: scope.env, fall: Nothing, after: Map.empty, writes: flow.writes, returns: flow.returns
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
           , returns: state.returns <> checked.returns, errors: state.errors <> checked.errors }
      result = foldl visit start labels
      paths = joinPaths (Map.lookup "" result.after) result.fall
      end = if exhaustive then paths else joinPaths paths (Just (skip result.scope))
      outside = carryVars env result.scope false (Switch subject clauses)
  in flow { env = maybeProject outside end, writes = result.writes
          , breaks = addBreaks flow (Map.delete "" result.after)
          , errors = result.errors, returns = result.returns, exits = flow.exits || noPath end }

checkLabel :: Context -> Type -> CaseClause -> Label
checkLabel env subject clause =
  let value = infer env clause.test
      errors = case clause.test, value.ty of
        Missing _, _ -> []
        _, TNull -> []
        _, TUndefined -> []
        _, _ | comparable env.defs subject value.ty -> value.errors
        _, _ ->
          let actual = case resolve env.defs subject of
                TString -> widen value.ty
                TBoolean -> widen value.ty
                TNumber -> widen value.ty
                _ -> value.ty
          in value.errors <> [diagnostic (first clause.test) 2678
                ("Type '" <> render actual <> "' is not comparable to type '" <> render subject <> "'.")]
  in { test: clause.test, body: clause.body, errors, ty: value.ty }

comparable :: Definitions -> Type -> Type -> Boolean
comparable defs x y =
  let parts t = case apparent defs t of
        TUnion members -> members
        other -> [other]
      compatible a b = assignable defs a b || assignable defs b a
  in A.any (\a -> A.any (compatible a) (parts y)) (parts x)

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

iterable :: Context -> Int -> Type -> Typed
iterable env at ty = case widen (resolve env.defs ty) of
  TArray t -> ok t
  TString -> ok TString
  TAny -> ok TAny
  TNever -> ok TNever
  TUnion ts ->
    let values = map (iterable env at) ts
    in { ty: union (map _.ty values), errors: A.concatMap _.errors values }
  _ -> invalid (diagnostic at 2488 ("Type '" <> render ty <> "' must have a '[Symbol.iterator]()' method that returns an iterator."))

signature :: Context -> Int -> Array TypeParam -> Array Param -> Type -> Array Stmt -> Type -> Typed
signature env at names raw result body target =
  let defs = parameters env.defs names
      contextual = case resolve env.defs target of
        TFunction _ params _ | required raw <= A.length params -> params
        _ -> []
      param i p = case A.index contextual i of
        Just t | inferred p.ty -> p { ty = t.ty }
        _ -> p
      ps = A.mapWithIndex param raw
      validate state p =
        let repeated = case Map.lookup p.name state.seen of
              Just old -> [duplicate old p.name, duplicate p.at p.name]
              Nothing -> []
            misplaced = if state.optional && not p.optional && not p.rest then
                [diagnostic p.at 1016 "A required parameter cannot follow an optional parameter."]
              else []
        in { seen: Map.insert p.name p.at state.seen, optional: state.optional || p.optional
           , errors: state.errors <> repeated <> misplaced }
      validity = if A.length ps < 2 then [] else
          (foldl validate { seen: Map.empty, optional: false, errors: [] } ps).errors
      issues i p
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
      arg scope p = bind scope p.at "parameter" p.name (optional p.optional p.ty) true
      inner = env { level = env.level + 1, fn = env.fn + 1, fnLevel = env.level + 1, defs = defs, result = result }
      checked = block (foldl arg inner ps) body
      inferredResult = if A.null checked.returns then TVoid
                       else optional (not checked.exits) (union (map widen checked.returns))
      actual = if inferred result then inferredResult else result
      missing = case resolve defs result of
        _ | checked.exits || assignable defs TUndefined result -> []
        TNever -> [diagnostic at 2534 "A function returning 'never' cannot have a reachable end point."]
        _ | A.null checked.returns ->
          [diagnostic at 2355 "A function whose declared type is neither 'undefined', 'void', nor 'any' must return a value."]
        _ -> [diagnostic at 2366 "Function lacks ending return statement and return type does not include 'undefined'."]
  in { ty: TFunction names ps actual
     , errors: parameterErrors env.defs names <> validity <> A.concat (A.mapWithIndex issues ps) <> typeErrors defs result <> checked.errors <> missing
     }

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
        matches fs prop = case prop.value, fieldNamed prop.name fs of
          Literal _ raw primitive, Just field -> case resolve defs field.ty of
            TLiteral _ _ -> assignable defs (TLiteral raw primitive) field.ty
            _ -> true
          _, _ -> true
    in case A.filter candidate ts of
      [t] -> t
      _ -> target
  _ -> target

-- Contextual checking descends into fresh literals so errors point to
-- individual members/elements. Stored object values use structural typing.
check :: Context -> Use -> Int -> Type -> Expr -> Typed
check env use at target expr =
  let finish result =
        if inferred target || not (A.null result.errors) then result
        else result { errors = mismatch env.defs use at result.ty target }
  in case expr of
    ObjectLit _ props ->
      let context = objectContext env.defs target props
          fields = fromMaybe [] (fieldsOf env.defs context)
          property p =
            let match = propertyField env.defs p.name fields
                expected = case match of
                  Just f -> optional f.optional f.ty
                  Nothing -> TInfer
                checked = check env Assignment p.at expected p.value
                ty = case use of
                  Satisfaction -> if assignable env.defs (widen checked.ty) expected then widen checked.ty else checked.ty
                  _ -> if inferred expected then widen checked.ty else expected
            in { field: {at: p.at, numeric: p.numeric, kind: NamedKey, name: p.name, optional: false, ty}, errors: checked.errors }
          parts = map property props
          errors = propertyErrors props <> A.concatMap _.errors parts
          extra = if A.null fields || not (A.null errors) then [] else
            case A.find (\p -> case propertyField env.defs p.name fields of
                    Just _ -> false
                    Nothing -> true) props of
              Nothing -> []
              Just p -> [diagnostic p.at 2353 ("Object literal may only specify known properties, and '" <> p.name <> "' does not exist in type '" <> render context <> "'.")]
      in finish { ty: TObject (map _.field parts), errors: errors <> extra }
    ArrayLit _ values ->
      let expected = case resolve env.defs target of
            TArray t -> t
            _ -> TInfer
          results = map (\e -> check env Assignment (first e) expected e) values
          element = if inferred expected then union (map (widen <<< _.ty) results) else expected
      in finish { ty: TArray element, errors: A.concatMap _.errors results }
    Arrow _ names ps result returnAt body ->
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
            TFunction _ _ TVoid -> result
            TFunction _ _ t | inferred result && A.any (\p -> inferred p.ty) ps -> t
            _ -> result
          checked = signature env returnAt names ps context body callback
      in case callback of
        TFunction _ params _ | required ps > A.length params ->
          checked { errors = checked.errors <> mismatch env.defs use at checked.ty target }
        _ -> finish checked
    _ ->
      let value = expression env expr
      in if inferred target then value else
           value { errors = value.errors <> mismatch env.defs use at value.ty target }

expression :: Context -> Expr -> Typed
expression env expr =
  let with errors result = result { errors = errors <> result.errors }
      eval = infer env
      -- The option only adds undefined to a read. A write still checks
      -- the value against the declared type, including nested receivers.
      property strict at obj name =
        let value = eval obj
        in with value.errors (Ops.member env.defs strict at obj value.ty name)
      indexed strict obj key =
        let value = eval obj
            index = eval key
        in with (value.errors <> index.errors) (Ops.index env.defs strict (first obj) key value.ty index.ty)
      writable update lhs = case lhs of
            Identifier at name -> case Map.lookup name env.values of
              Just binding | binding.storage == "const" || binding.storage == "ambient" -> invalid (diagnostic at 2588 ("Cannot assign to '" <> name <> "' because it is a constant."))
              Just binding | binding.storage == "ambient-fn" || binding.storage == "function" -> invalid (diagnostic at 2630 ("Cannot assign to '" <> name <> "' because it is a function."))
              Just binding | binding.storage == "import" -> invalid (diagnostic at 2632 ("Cannot assign to '" <> name <> "' because it is an import."))
              Just binding -> ok (if update then binding.ty else binding.declared)
              Nothing -> invalid (unknownName at name)
            Member at obj name -> property (update && env.noUncheckedIndexedAccess) at obj name
            Index _ obj key -> indexed (update && env.noUncheckedIndexedAccess) obj key
            _ | update -> invalid (diagnostic (first lhs) 2357 "The operand of an increment or decrement operator must be a variable or a property access.")
            _ -> invalid (diagnostic (first lhs) 2364 "The left-hand side of an assignment expression must be a variable or a property access.")
  in case expr of
    Missing _ -> ok TUndefined
    Template _ values -> { ty: TString, errors: A.concatMap (\value -> (eval value).errors) values }
    Literal _ value ty -> case ty of
      TString -> ok (TLiteral value ty)
      TBoolean -> ok (TLiteral value ty)
      TNumber -> ok (TLiteral value ty)
      _ -> ok ty
    Identifier at name -> readValue env at name
    Member at obj name -> property env.noUncheckedIndexedAccess at obj name
    Index _ obj key -> indexed env.noUncheckedIndexedAccess obj key
    New at callee types args ->
      let fn = eval callee
          arg target e = check env Argument (first e) target e
      in with fn.errors (construct env.defs arg at fn.ty types args)
    Call at callee types args ->
      let fn = eval callee
          arg target e = check env Argument (first e) target e
          callAt = case callee of
            Member key _ _ -> key
            _ -> at
      in with fn.errors (call env.defs arg callAt fn.ty types args)
    Unary _ op operand | op == "++" || op == "--" ->
      let value = writable true operand
          errors = if assignable env.defs value.ty TNumber then []
                   else [diagnostic (first operand) 2356 "An arithmetic operand must be of type 'any', 'number', 'bigint' or an enum type."]
      in { ty: TNumber, errors: value.errors <> errors }
    Unary _ op operand ->
      let value = eval operand
      in value { ty = Ops.unary env.defs op value.ty }
    Binary _ "=" lhs rhs ->
      let left = writable false lhs
      in with left.errors (check env Assignment (first lhs) left.ty rhs)
    Binary _ op a b | A.elem op ["+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^="] ->
      let left = writable false a
          right = eval b
          operation = Ops.binary env.defs (CU.dropRight 1 op) a left.ty b right.ty
          errors = mismatch env.defs Assignment (first a) operation.ty left.ty
      in with (left.errors <> right.errors <> errors) operation
    Binary _ op a b ->
      let left = eval a
          right = if op == "&&" || op == "||" then infer (narrow env a (op == "&&")) b else eval b
      in with (left.errors <> right.errors) (Ops.binary env.defs op a left.ty b right.ty)
    Conditional _ condition yes no ->
      let test = eval condition
          a = infer (narrow env condition true) yes
          b = infer (narrow env condition false) no
      in { ty: union [a.ty, b.ty], errors: test.errors <> a.errors <> b.errors }
    Cast _ value ty ->
      let result = eval value
          unrelated = if assignable env.defs (widen result.ty) ty || assignable env.defs ty (widen result.ty) then []
                      else [diagnostic (first value) 2352 ("Conversion of type '" <> render (widen result.ty) <> "' to type '" <> render ty <> "' may be a mistake because neither type sufficiently overlaps with the other. If this was intentional, convert the expression to 'unknown' first.")]
      in { ty, errors: result.errors <> typeErrors env.defs ty <> unrelated }
    Satisfies at value ty -> with (typeErrors env.defs ty) (check env Satisfaction at ty value)
    ObjectLit _ _ -> eval expr
    ArrayLit _ _ -> eval expr
    Arrow _ _ _ _ _ _ -> eval expr
