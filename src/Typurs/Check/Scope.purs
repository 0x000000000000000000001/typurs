module Typurs.Check.Scope where

import Prelude
import Data.Array as A
import Data.Set as Set
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List(..))
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), split)
import Typurs.Check.Implicit as Implicit
import Typurs.Check.Async as Async
import Typurs.Check.Bindings (functionScoped, mergedFieldErrors, mergeParameters, valueConflict, variableTypeErrors)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Complexity as Complexity
import Typurs.Check.Library as Library
import Typurs.Check.Standard as Standard
import Typurs.ExportSuggestion as Suggestion
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Overloads as Overloads
import Typurs.Check.Recursion (Cycle)
import Typurs.Check.Qualified as Qualified
import Typurs.Check.Relation (assignable, fieldsOf)
import Typurs.Check.Types
import Typurs.Check.Validation (typeErrors)
import Typurs.Parser.Enum (parseNumber)
import Typurs.Pattern (bindings)
import Typurs.References (referencedNames)
import Typurs.NamespaceMembers (isEnumStorage)
import Typurs.Syntax (Field, NamespaceAlias, ClassDecl, Diagnostic, Param, TypeParam, Expr(..), Stmt(..), Type(..), FieldKind(..), typeParam)

data ArrayState = Ordinary | Growing Int (Map.Map String Type) | Replaced | Incomplete

-- A singleton inferred from a call can widen even though a template
-- interpolation will not fold it. Keep an explicit literal annotation
-- or assertion distinct from both of these cases.
data LiteralOrigin = InferredLiteral | FreshLiteral | FixedLiteral

type Binding =
  { at :: Int
  , ty :: Type
  , storage :: String
  , level :: Int
  , fn :: Int
  , explicit :: Boolean
  , origin :: LiteralOrigin
  , arrayState :: ArrayState
  , assigned :: Boolean
  , declared :: Type
  , repeated :: Array Int
  }

-- Each column is a direct binding of a destructured discriminated
-- union. The same index in each column denotes the same constituent.
type Column = { at :: Int, name :: String, types :: Array Type }
type Correlations = Map.Map String { tag :: Column, siblings :: Array Column }
type Globals = { kinds :: Map.Map String String, correlations :: Correlations }

-- Guarded reads belong to a declaration and a property path. A literal
-- index denotes the same property as a dotted read. A stable variable
-- index is identified by its own declaration, not just its type.
data AccessPath = Root String Int | Fixed AccessPath String | Dynamic AccessPath String Int
  | Discriminant AccessPath Int

derive instance eqAccessPath :: Eq AccessPath

type ReadGuard = { path :: AccessPath, ty :: Type }

type Context =
  { defs :: Definitions
  , classBases :: Map.Map Int Int
  , reads :: Array ReadGuard
  , queries :: Set.Set String
  , lastWrites :: Map.Map Int Int
  , correlations :: Correlations
  , globalCorrelations :: Correlations
  , narrowed :: Set.Set String
  , neverAssigned :: Set.Set Int
  , implicit :: Map.Map String { at :: Int, initialized :: Boolean }
  , values :: Map.Map String Binding
  , level :: Int
  , fn :: Int
  , fnLevel :: Int
  , initializing :: Int
  , loop :: Int
  , switchDepth :: Int
  , labels :: Map.Map String { fn :: Int, iteration :: Boolean }
  , noUncheckedIndexedAccess :: Boolean
  , superCall :: Type
  , className :: String, protectedOwners :: Array String, constructorFn :: Int, privateNames :: Array Shape.PrivateName
  , async :: Boolean
  , generator :: Maybe { explicit :: Boolean, types :: Iterators.Channels }
  , cycle :: Maybe Cycle, returnHint :: Type
  , result :: Type
  }

asserted :: Expr -> Boolean
-- An explicitly asserted singleton has a non-widening literal type,
-- including in a mutable variable, object property or array element.
asserted (Cast _ _ (TLiteral _ _)) = true
asserted (Cast _ _ (TNamed _ "const" [])) = true
asserted _ = false

fixedArgument :: Context -> Expr -> Boolean
fixedArgument env (Identifier _ name) = case Map.lookup name env.values of
  Just { declared: TLiteral _ _, origin: FixedLiteral } -> true
  _ -> false
fixedArgument _ expr = asserted expr

type Typed = { ty :: Type, errors :: Array Diagnostic }

ok :: Type -> Typed
ok ty = { ty, errors: [] }

invalid :: Diagnostic -> Typed
invalid problem = { ty: TAny, errors: [problem] }

empty :: Context
empty = { classBases: Map.empty, reads: [], superCall: TInfer, className: "", protectedOwners: [], privateNames: [], constructorFn: -1, async: false, generator: Nothing, noUncheckedIndexedAccess: false, queries: Set.empty, lastWrites: Map.empty, correlations: Map.empty, globalCorrelations: Map.empty, narrowed: Set.empty, neverAssigned: Set.empty, implicit: Map.empty, defs: Map.empty, values: Map.empty, level: 0, fn: 0, fnLevel: 0, initializing: -1, loop: -1, switchDepth: -1, labels: Map.empty, result: TInfer, cycle: Nothing, returnHint: TInfer }

put :: Context -> String -> Binding -> Context
put env name binding =
  -- Anonymous declarations and expressions have a synthetic "default"
  -- binding for module consumers, never a local value for type queries.
  let defs = if Set.member name env.queries && name /= "default" then
               let ty = AliasBody [] binding.ty binding.at binding.level false
                   scope = Map.insert (queryKey name) ty env.defs
               in if binding.storage == "umd" then Map.insert ("@umd#" <> name) ty scope else scope
             else env.defs
  in env { values = Map.insert name binding env.values, defs = defs }

bind :: Context -> Int -> String -> String -> Type -> Boolean -> Context
bind = declareBinding true FixedLiteral

declareBinding :: Boolean -> LiteralOrigin -> Context -> Int -> String -> String -> Type -> Boolean -> Context
declareBinding explicit origin env at storage name ty assigned =
  let local = env.fn > 0 && explicit && (storage == "const" || storage == "let" || storage == "function")
      lookup n = case Map.lookup n env.values of
        Just b | local && b.fn > 0 && not (inferred b.declared) -> Just b.declared
        _ -> Nothing
      -- A member signature introduces a static function scope.
      -- Plain property annotations retain the surrounding flow facts.
      closeMember f = case f.ty of
        TFunction _ _ _ -> f { ty = captureQueries lookup f.ty }
        _ -> f
      closed = case ty of
        TFunction _ _ _ | not (Set.isEmpty env.queries) -> captureQueries lookup ty
        TObject fs | local && not (Set.isEmpty env.queries) -> TObject (map closeMember fs)
        _ -> ty
  in put env name { at, ty: closed, declared: closed, repeated: [], storage, explicit, origin, arrayState: Ordinary, assigned, level: env.level, fn: env.fn }

-- Remember the small subset of values with flow facts. Entering a
-- closure or crossing a loop edge can invalidate these facts.
refined :: Context -> String -> Binding -> Context
refined env name b = put (env { narrowed = Set.insert name env.narrowed }) name b

restoreDeclared :: Context -> String -> Context
restoreDeclared env name = case Map.lookup name env.values of
  Just b | Set.member name env.narrowed ->
    put (env { narrowed = Set.delete name env.narrowed }) name
      (b { ty = b.declared, assigned = b.assigned && not (Set.member b.at env.neverAssigned) })
  _ -> env

-- An assignment can select union constituents. Keep the declared
-- alternatives to preserve readonly fields, widening and aliases.
assignedType :: Definitions -> Type -> Typed -> Type
assignedType defs declared checked
  | not (A.null checked.errors) || isAny checked.ty = declared
  -- Preserve the alias when a union explicitly includes it. Expanding
  -- that alias here can recheck every member against the same large union.
  | TUnion ts <- declared, TNamed _ name [] <- checked.ty, A.any (case _ of
      TNamed _ key [] -> name == key
      _ -> false) ts = checked.ty
  | otherwise = case resolve defs declared of
      TUnion _ | Complexity.Included narrowed <- Complexity.compareIntersection defs checked.ty declared -> narrowed
      TUnion ts ->
        -- For a union source retain each declared arm that accepts at
        -- least one possible source. Comparing the entire union against
        -- each arm can discard all but undefined for an any projection.
        let source = resolve defs checked.ty
            possible t = case source of
              TUnion choices -> A.any (flip (assignable defs) t) choices
              _ -> assignable defs checked.ty t
            matches = A.filter possible ts
        in case source, matches of
          TNever, _ -> TNever
          _, [] -> declared
          TLiteral _ TBoolean, [TBoolean] -> checked.ty
          _, _ | A.length matches == A.length ts -> declared
          _, _ ->
            let result = union matches
            in if assignable defs checked.ty result then result else declared
      _ -> declared

initialize :: Context -> Int -> String -> Type -> Typed -> Context
initialize env at name annotation checked =
  let apply _ = case Map.lookup name env.values of
        Just b | b.at == at -> refined env name (b { ty = assignedType env.defs b.declared checked })
        _ -> env
  in case annotation of
    -- A mutable nullish initializer can later evolve to another type.
    -- Retain the nullish flow fact until that assignment, while leaving
    -- the declared type open for subsequent writes and closures.
    TInfer | A.null checked.errors, Just b <- Map.lookup name env.values
           , b.at == at && (b.storage == "var" || b.storage == "let")
           , TAny <- b.declared -> case checked.ty of
      TNull -> refined env name (b { ty = TNull })
      TUndefined -> refined env name (b { ty = TUndefined })
      _ -> env
    TUnion _ -> apply unit
    -- A local query annotation captures its source at the declaration.
    -- Later writes to the source cannot change the type of the copy.
    TQuery _ key _ | env.fn > 0 && key /= name
                   , Just b <- Map.lookup name env.values, b.at == at
                   , Just source <- Map.lookup key env.values
                   , not (inferred source.ty), A.null checked.errors ->
      let shape = case Map.lookup (queryKey key) env.defs of
            Just (AliasBody _ t site _ _) | source.at == site -> t
            _ -> source.ty
          snapshot = captureQueries (const (Just shape)) annotation
      in put env name (b { ty = snapshot, declared = snapshot })
    TNamed _ key [] | Just (AliasBody [] (TUnion _) _ _ _) <- Map.lookup key env.defs -> apply unit
    _ -> env

-- Function declarations are hoisted. A function expression instead
-- observes the narrowing at its creation point when no later write
-- can invalidate that fact before it runs.
closureScope :: Context -> Int -> Context
closureScope env at =
  let restore ctx name = if at < 0 || later name then restoreDeclared ctx name else ctx
      -- Function-scoped var is never a stable lexical capture. Track
      -- other writes by declaration position, not just spelling.
      later name = case Map.lookup name env.values of
        Just b | b.storage == "var" -> true
               | Just write <- Map.lookup b.at env.lastWrites -> write >= at
        _ -> false
      restored = if Set.isEmpty env.narrowed then env else foldl restore env env.narrowed
      -- A let without an initializer or any writes stays undefined.
      -- Otherwise, crossing a flow boundary can lose the variable's
      -- inferred type. Mark that binding only, including for typeof.
      capture name defs source = case Map.lookup name env.values of
        Just b | source.at == b.at
          , b.storage == "var" || source.initialized || Map.member b.at env.lastWrites
          , at < 0 || later name || not b.assigned ->
            Map.insert ("@implicit#" <> name) (AliasBody [] (TNamed b.at "any" []) b.at b.level false) defs
        _ -> defs
      scope = if A.null restored.reads then restored else restored { reads = [] }
  in if Map.isEmpty env.implicit then scope else
       scope { defs = foldlWithIndex capture scope.defs env.implicit }

-- The constructor originates at the class name, even when the class is
-- reached through a namespace. A forwarded alias need not be local.
classSite :: Type -> Int
classSite (TObject fields) = case A.find isClassKey fields of
  Just field -> field.at
  Nothing -> 0
classSite _ = 0

-- Only a declaration in the current source can precede its own use.
-- Check the namespace field's declaration site as well as its constructor
-- to exclude imported aliases, ambient members and ordinary properties.
namespaceClass :: Context -> Int -> Expr -> Field -> Array Diagnostic
namespaceClass env at obj field =
  if field.at > at && env.fn == 0 && classSite field.ty == field.at && local obj then
    -- Instance fields run when constructed. Static fields and blocks
    -- evaluate immediately, while the class itself is being initialized.
    case Map.lookup "this" env.values of
      Just { ty: TObject _ } | env.className /= "" ->
        [diagnostic at 2729 ("Property '" <> field.name <> "' is used before its initialization.")]
      _ | env.className /= "" -> []
      _ -> [diagnostic at 2449 ("Class '" <> field.name <> "' used before its declaration.")]
  else []
  where
  local = case _ of
    Member _ base _ -> local base
    Index _ base (Literal _ _ _) -> local base
    Identifier _ root | Just b <- Map.lookup root env.values ->
      b.storage == "namespace" || b.at > 0 && (b.storage == "class" || b.storage == "function")
    _ -> false

-- Heritage is a value expression. A dotted name walks the actual static
-- properties of its root, including constructors from namespace imports.
parentReference :: Context -> Boolean -> Int -> String -> Maybe Typed
parentReference env ambient at name = lookupParent true env ambient at name

-- A preliminary class binding needs the same inheritance and failure
-- paths as the diagnostic pass. It never uses a spelling suggestion.
lookupParent :: Boolean -> Context -> Boolean -> Int -> String -> Maybe Typed
lookupParent suggest env ambient at name = case A.uncons (split (Pattern ".") name) of
  Just {head, tail} | not (A.null tail) ->
    let root = parent head
        table = Map.insert (queryKey head) (AliasBody [] root.ty at env.level false) env.defs
        read = qualifiedValue false table (resolve env.defs) at head
        checked
          | A.null root.errors = read tail
          | A.all (\issue -> issue.code == 2686) root.errors =
              let member = read tail
              in member { errors = root.errors <> member.errors }
          | otherwise = root
        pos = at + 2 * A.length tail
    in Just (case checked.ty of
      ty | classSite ty > pos, env.fn == 0, Just {init, last} <- A.unsnoc tail
         , TObject fs <- resolve env.defs (read init).ty, Just field <- fieldNamed last fs ->
           checked { errors = namespaceClass env pos (Identifier at head) field <> checked.errors }
      _ -> checked)
  _ | Map.member name env.values || Map.member (queryKey name) env.defs -> Just (parent name)
  _ -> Nothing
  where
  parent key
    | ambient && not (Map.member key env.values), Just (AliasBody _ ty _ _ _) <- Map.lookup (queryKey key) env.defs = ok ty
    | otherwise = lookupValue suggest env at key

parentValue :: Context -> ClassDecl -> Type
parentValue env cls = case cls.parent of
  TNamed at name _ -> case lookupParent false env cls.ambient at name of
    Just binding -> Shape.baseConstructor env.defs cls binding.ty
    Nothing -> case Library.parent name of
      Just value -> value
      Nothing -> TAny
  _ -> TInfer

defineClass :: Context -> ClassDecl -> Boolean -> Context
defineClass env cls assigned =
  let base = parentValue env cls
      ty = Shape.instanceType env.defs cls base
      -- A mixin's local class symbol cannot escape its function.
      -- Keep the inferred instance shape together with the original
      -- constructor parameter, not only its constraint.
      own = Shape.classValue cls base
      value = case cls.parent of
        TNamed _ parent [] | Just b <- Map.lookup parent env.values, TNamed _ _ _ <- b.ty
          , TNamed _ parameter [] <- resolve env.defs b.ty, Just (Parameter _) <- Map.lookup parameter env.defs
          , Just signature <- Shape.constructSignature base, Shape.mixinSignature env.defs signature ->
            TIntersection [substitute (Map.singleton cls.name ty) own, b.ty]
        _ -> own
      entry = case Map.lookup cls.name env.defs of
        Just (AliasBody names old _ level true) | level == env.level ->
          let merged = mergeParameters env.defs names cls.params
              members = if assigned && not cls.ambient then mergeClassMembers ty old else mergeClassMembers old ty
          in AliasBody merged.params members cls.at env.level true
        _ -> AliasBody cls.params ty cls.at env.level false
      defs = Map.insert cls.name entry env.defs
      -- Structural shapes alone cannot tell an empty subclass apart
      -- from an unrelated class with the same fields. Record the direct
      -- link by declaration site so shadowing cannot rewrite ancestry.
      classBases = case classReference env (Shape.baseType cls base) of
        Just parent -> Map.insert cls.at parent env.classBases
        Nothing -> env.classBases
  in bind (env { defs = defs, classBases = classBases }) cls.at (if cls.ambient then "ambient-class" else "class") cls.name value assigned

-- Preserve declaration syntax for emit. Call and construct overloads
-- on the instance precede all inherited signatures, in base list order.
ownSignaturesFirst :: Type -> Type
ownSignaturesFirst body@(TIntersection ts) = case A.unsnoc ts of
  Just {init, last: direct@(TObject fs)} | A.any (\f -> isCall f || isConstruct f) fs ->
    TIntersection (A.cons direct init)
  _ -> body
ownSignaturesFirst other = other

-- Declarations contribute whole overload groups. A later interface has
-- priority for ordinary signatures. Literal signatures keep source order
-- across groups. Preserve the order of the signatures within each group.
mergeInterface :: Boolean -> Type -> Type -> Type
mergeInterface withClass (TObject previous) (TObject current) =
  let signature f = case f.kind of
        MethodKey -> true
        CallKey -> true
        ConstructKey -> true
        _ -> false
      older = A.partition signature previous
      newer = A.partition signature current
      ordered = A.partition (hasLiteralParameter <<< _.ty) older.yes
      base = if withClass then newer.no else older.no
      added = if withClass then older.no else newer.no
      keep f = case f.kind of
        IndexKey _ _ -> true
        _ -> not (A.any (sameField f) base)
  in TObject (base <> A.filter keep added <> ordered.yes <> newer.yes <> ordered.no)
mergeInterface false previous current =
  let parts (TIntersection ts) = A.concatMap parts ts
      parts t = [t]
      objects = A.partition (case _ of
        TObject _ -> true
        _ -> false) (parts previous <> parts current)
      overloaded (TObject fs) = A.any (\f -> isCall f || isConstruct f) fs
      overloaded _ = false
  in if A.any overloaded objects.yes then
       TIntersection (A.cons (foldl (mergeInterface false) (TObject []) objects.yes) objects.no)
     else mergeMembers previous current
mergeInterface withClass previous current =
  if withClass then mergeMembers current previous else mergeMembers previous current

-- A class is prebound and subsequently checked with inferred fields.
-- On the second visit replace its provisional members, retaining fields
-- contributed by any interface with the same name.
mergeMembers :: Type -> Type -> Type
mergeMembers (TObject own) (TObject other) =
  let extra field = case field.kind of
        IndexKey _ _ -> true
        _ -> not (A.any (sameField field) own)
  in TObject (own <> A.filter extra other)
mergeMembers left right = TIntersection [left, right]

mergeClassMembers :: Type -> Type -> Type
mergeClassMembers a@(TObject _) b@(TObject _) = mergeMembers a b
mergeClassMembers left right =
  -- A class can merge with an interface that extends other interfaces.
  -- Keep the named bases visible to the intersection resolver and replace
  -- provisional class members when their inferred types become available.
  let parts (TIntersection ts) = A.concatMap parts ts
      parts t = [t]
      objects = A.partition (case _ of
        TObject _ -> true
        _ -> false) (parts left <> parts right)
      fields = foldl mergeMembers (TObject []) objects.yes
  in if A.null objects.no then fields else TIntersection (A.cons fields objects.no)

type Scope = { env :: Context, errors :: Array Diagnostic }

-- A lexical declaration with both a type and an initializer needs no
-- inference or later update to the binding. Its position still guards
-- reads before the initializer. Switch cases have multiple entry points
-- and must track initialization independently on each path.
fixedBinding :: Context -> String -> Type -> Expr -> Boolean
fixedBinding env storage ty value =
  env.fn /= env.switchDepth && (storage == "const" || storage == "let")
    && not (inferred ty) && case value of
      Missing _ -> false
      _ -> true

-- The parameter list is known before the function body is checked.
-- Use it for recursion and calls that precede a function declaration.
provisional :: forall r. { generator :: Boolean, async :: Boolean | r } -> Array TypeParam -> Array Param -> Type -> Type
provisional spec names ps result =
  let ty | spec.generator && inferred result = Iterators.generatorType spec.async {yielded: TAny, returned: TAny, input: TUnknown}
         | spec.async && inferred result = Async.promise result
         | otherwise = result
  in TFunction names ps ty

-- Local import assignments are resolved after hoisting. Their targets can
-- appear later, and a chain of aliases must preserve both meanings of a
-- symbol, including any public types qualified through that symbol.
bindAliases :: Array Stmt -> Scope -> { env :: Context, errors :: Array Diagnostic, aliases :: Array NamespaceAlias }
bindAliases statements scope =
  let collect = case _ of
        ImportAlias item -> Just item
        _ -> Nothing
      pending = A.mapMaybe collect statements
      visit current [] = current
      visit current rest =
        let keys = Set.fromFoldable (map _.name rest)
            groups = A.partition (\item -> Set.member item.root keys) rest
            cyclic state item = recover state item (diagnostic item.first 2303 ("Circular definition of import alias '" <> item.name <> "'."))
        in if A.null groups.no then foldl cyclic current rest
           else visit (foldl declare current groups.no) groups.yes
      recover state item issue =
        let env = state.env
            -- Preserve the failed alias across namespace boundaries.
            -- Other aliases through it must not report a fresh TS2702.
            unresolved = TNamed (-1) "@unresolved" []
            defs = Map.insert item.name (AliasBody [] unresolved item.at env.level false) env.defs
        in { env: bind (env { defs = defs }) item.at "import" item.name unresolved true, errors: A.snoc state.errors issue }
      declare state item =
        let env = state.env
            name = item.name
            target = item.target
            parts = A.drop 1 (split (Pattern ".") target)
            root = Qualified.namespace env.defs item.root
            base = Map.lookup item.root env.values
            typeImport = case base of
              Nothing -> Map.member (queryKey item.root) env.defs
              _ -> false
            asEnum = case base of
              Just b | TObject fields <- b.ty, Just _ <- enumName fields -> true
              _ -> false
            child parent key = project (resolve env.defs) (resolve env.defs parent) (TLiteral (show key) TString)
            -- The global namespace has no local value binding. Keep a
            -- query so declarations can name it without expanding Window.
            globalRoot = case root of
              Just space -> space.label == "globalThis"
              _ -> false
            rootType = if globalRoot then Just (TQuery (-1) "globalThis" []) else map _.ty base
            value = foldl (\prev key -> prev >>= flip child key) rootType parts
            declared = case qualified env.defs target of
              Just memberType -> Just (AliasBody [] memberType item.at env.level false)
              _ | globalRoot, [key] <- parts -> globalType key
              _ -> lookupType env.defs target
            members = Qualified.members env.defs target
            globalType key =
              let single body = Just (asType [typeParam (-1) "T"] body)
                  t = TNamed (-1) "T" []
              in case key of
                "Array" -> single (TArray t)
                "ReadonlyArray" -> single (TReadonlyArray t)
                "Promise" -> single (TNamed (-2) key [{ at: -1, ty: t }])
                _ | Standard.typeArity key == 1 -> single (Standard.ref key [t])
                _ | Standard.typeArity key == 2 ->
                  let args = ["K", "V"]
                  in Just (asType (map (typeParam (-1)) args) (Standard.ref key (map (\k -> TNamed (-1) k []) args)))
                _ | Library.owner key -> Just (asType [] (Library.reference key))
                _ -> Nothing
            own = case root of
              Just _ -> A.null parts || not (A.null members)
              _ -> false
            add def table = Map.insert name def table
            asType ps ty = AliasBody ps ty item.at env.level false
            types = case declared of
              Just (AliasBody ps ty _ _ _) -> add (asType ps ty) env.defs
              _ | own, Nothing <- value -> add (asType [] (TNamed (-1) "@namespace" [])) env.defs
              _ -> env.defs
            copy table entry = Map.insert (name <> "." <> entry.name) entry.definition table
            defs = case root of
              Just space | own ->
                let label = foldl (\acc key -> acc <> "." <> key) space.label parts
                    shape = case value of
                      Just ty -> ty
                      _ -> TInfer
                    marker = Qualified.marker label shape
                    copyGlobal table field = case globalType field.name of
                      Just definition -> Map.insert (name <> "." <> field.name) definition table
                      _ -> table
                    local = case globalRoot, parts of
                      true, [] | TObject fields <- Library.definition "Window" -> foldl copyGlobal types fields
                      _, _ -> types
                in Map.insert ("@namespace#" <> name) (asType [] marker) (foldl copy local members)
              _ | Just ty <- value, Nothing <- declared -> Map.insert ("@aliasValue#" <> name) (asType [] ty) types
              _ | Nothing <- value, Just _ <- declared -> Map.insert ("@aliasType#" <> name) (asType [] TAny) types
              _ -> types
            valid = case root of
              Just _ -> true
              _ -> asEnum
            conflict = case Map.lookup name env.values of
              Just b -> b.level == env.level && b.storage /= "import"
              _ -> false
            save next = case base of
              Just _ | item.root == "globalThis" && globalRoot ->
                { env: next, errors: A.snoc state.errors (diagnostic (item.at + 2) 2437 "Module 'globalThis' is hidden by a local declaration with the same name.") }
              Just b | b.storage == "umd" ->
                { env: next, errors: A.snoc state.errors (umdAccess (item.at + 2) item.root) }
              _ -> state { env = next }
            -- Reading an unresolved alias at runtime also requires its
            -- root to exist in value space. An erased alias never reads it.
            failed _ =
              let issue = Qualified.missing env.defs (item.at + 2) target
                  recovered = recover state item issue
                  used _ = Set.member name (referencedNames (Set.singleton name) Nil statements Nil)
              in case base of
                Nothing | issue.code == 2503 && (item.exported || used unit) ->
                  recovered { errors = A.snoc recovered.errors (unknownName (item.at + 2) item.root) }
                _ -> recovered
            -- Alias resolution checks the first restricted segment.
            -- It can occur past a namespace that is itself a value.
            restriction owner keys = case A.uncons keys of
              Nothing -> Nothing
              Just { head, tail } ->
                let path = owner <> "." <> head
                in case Map.lookup ("@exportOnly#" <> path) env.defs, Map.lookup ("@importOnly#" <> path) env.defs of
                  Just (AliasBody _ ty _ _ _), _ -> Just { ty, imported: false, leaf: A.null tail }
                  _, Just (AliasBody _ ty _ _ _) -> Just { ty, imported: true, leaf: A.null tail }
                  _, _ -> restriction path tail
            blocked site =
              let info = if site.imported then diagnostic (item.at + 2) 1380 "An import alias cannot reference a declaration that was imported using 'import type'."
                         else diagnostic (item.at + 2) 1379 "An import alias cannot reference a declaration that was exported using 'export type'."
                  hidden
                    | not site.leaf || inferred site.ty = defs
                    | otherwise =
                        let types = Map.insert (queryKey name) (asType [] site.ty) (Map.delete ("@aliasType#" <> name) defs)
                        in if site.imported then types else Map.insert ("@typeExport#" <> name) (asType [] TAny) types
              in { env: env { defs = hidden }, errors: A.snoc state.errors info }
            restricted _ =
              let info = diagnostic (item.at + 2) 1380 "An import alias cannot reference a declaration that was imported using 'import type'."
                  hidden = if A.null parts then Map.insert (queryKey name) (asType [] TAny) defs else defs
                  next = env { defs = hidden }
              in { env: if A.null parts || Map.member name defs then next else bind next item.at "import" name TAny true
                 , errors: A.snoc state.errors info }
        in case value, declared of
          _, _ | conflict -> state { errors = A.snoc state.errors (diagnostic item.first 2440 ("Import declaration conflicts with local declaration of '" <> name <> "'.")) }
          _, _ | typeImport -> restricted unit
          _, _ | Just _ <- root, Just site <- restriction item.root parts -> blocked site
          _, _ | Just b <- base, ty@(TNamed _ "@unresolved" _) <- b.ty ->
            save (bind (env { defs = add (asType [] ty) env.defs }) item.at "import" name ty true)
          _, _ | not valid -> failed unit
          Just ty, _ -> save (bind (env { defs = defs }) item.at "import" name ty true)
          _, Just _ -> save (env { defs = defs })
          _, _ | own -> save (env { defs = defs })
          _, _ -> failed unit
      result = visit scope pending
  in { env: result.env, errors: result.errors, aliases: pending }

isEnum :: String -> Boolean
isEnum = isEnumStorage

-- Prebind both namespaces. An unevaluated lexical binding shadows outer
-- declarations even before execution reaches the declaration.
hoist :: Context -> Array Stmt -> Scope
hoist env statements = foldl declare { env, errors: overloads.errors } statements
  where
  overloads = Overloads.collect statements
  publish scope name at signatures
    | signatures.first /= at = scope
    | otherwise = case A.uncons signatures.positions of
        Nothing -> scope
        Just {head, tail} ->
          let declared = symbol scope head "function" name signatures.public true
              shared = case Map.lookup name declared.env.values of
                Just binding | binding.at == head -> put declared.env name (binding { repeated = tail })
                _ -> declared.env
          in {env: shared, errors: declared.errors <> signatures.errors}
  -- A mismatch on one declaration is reported on all declarations of
  -- that symbol, including any earlier compatible reopenings.
  inconsistent name =
    let problem at = diagnostic at 2428 ("All declarations of '" <> name <> "' must have identical type parameters.")
    in A.mapMaybe (case _ of
      Class cls | cls.name == name -> Just (problem cls.at)
      Alias at key _ _ true | key == name -> Just (problem at)
      _ -> Nothing) statements

  enumError pos = diagnostic pos 2567 "Enum declarations can only merge with namespace or other enum declarations."
  enumConflict first at = [enumError first, enumError at]
  aliasConflict ctx name first at = case Map.lookup name ctx.values of
    Just old | old.at == first -> enumConflict first at <> map enumError old.repeated
    _ -> enumConflict first at
  enumAt ctx pos name = case Map.lookup name ctx.values of
    Just old -> old.at == pos && isEnum old.storage
    _ -> false

  declare scope stmt = case stmt of
    Alias at name names { at: annotation, ty: body } isInterface ->
      let define params ty = Map.insert name (AliasBody params ty at scope.env.level isInterface) scope.env.defs
          prior = Map.lookup name scope.env.defs
      in case prior of
        -- The synthetic enum alias and its annotation both point at the
        -- name. Keep the first location for early reads and export it once.
        Just (AliasBody [] (TUnion previous) pos level false)
          | level == scope.env.level, annotation == at, TUnion current <- body
          , enumAt scope.env pos name ->
              let entry = AliasBody [] (TUnion (previous <> current)) pos level false
              in scope { env = scope.env { defs = Map.insert name entry scope.env.defs } }
        Just (AliasBody _ _ pos level _) | level == scope.env.level, annotation == at || enumAt scope.env pos name ->
          scope { errors = scope.errors <> aliasConflict scope.env name pos at }
        Just (AliasBody params old pos level canMerge) | level == scope.env.level ->
          if isInterface && (canMerge || classAt scope.env pos name) then
            let merged = mergeParameters scope.env.defs params names
                errors = if merged.valid then scope.errors else scope.errors <> inconsistent name
                issues = mergedFieldErrors (parameters scope.env.defs merged.params) old body
                withClass = classAt scope.env pos name
                -- Keep the first interface location for heritage errors. Each
                -- index signature must survive merging for duplicate checks.
                members = mergeInterface withClass old body
                entry = AliasBody merged.params members (if withClass then at else pos) level true
            in { errors: errors <> issues, env: scope.env { defs = Map.insert name entry scope.env.defs } }
          else scope { errors = scope.errors <> [duplicate pos name, duplicate at name] }
        _ -> scope { env = scope.env { defs = define names (if isInterface then ownSignaturesFirst body else body) } }
    Class cls ->
      let storage = if cls.ambient then "ambient-class" else "class"
          clash = case Map.lookup cls.name scope.env.defs of
            Just (AliasBody _ _ pos level false) | level == scope.env.level ->
              if enumAt scope.env pos cls.name then aliasConflict scope.env cls.name pos cls.at
              else [duplicate pos cls.name, duplicate cls.at cls.name]
            Just (AliasBody params _ _ level true) | level == scope.env.level &&
                not (mergeParameters scope.env.defs params cls.params).valid -> inconsistent cls.name
            _ ->
              let issues = conflicts scope.env cls.at storage cls.name
                  merged = case _ of
                    Alias at key _ _ true | key == cls.name && at < cls.at -> Just (duplicate at key)
                    _ -> Nothing
              in if A.any (\d -> d.code == 2300) issues then issues <> A.mapMaybe merged statements else issues
      in { errors: scope.errors <> clash, env: if A.null clash then defineClass scope.env cls cls.ambient else scope.env }
    Function at name names ps result spec _ -> case Map.lookup name overloads.groups of
      Just signatures -> publish scope name at signatures
      _ -> symbol scope at "function" name (provisional spec.signature names ps result) true
    Destructure storage pattern _ _
      | storage == "var" && scope.env.level /= scope.env.fnLevel -> scope
      | otherwise -> foldl (\s b -> symbol s b.at storage b.name TInfer false) scope (bindings pattern)
    Var at storage name ty value
      -- Handle both ambient cases here. A fall-through pattern guard
      -- would retain the old persistent scope on every ordinary insertion.
      | isEnum storage -> case Map.lookup name scope.env.values of
          Just old | old.level == scope.env.level, isEnum old.storage
                   , TObject earlier <- old.ty, TObject fields <- ty ->
            let merged = TObject (earlier <> fields)
            in scope { env = put scope.env name (old { ty = merged, declared = merged, repeated = A.snoc old.repeated at }) }
          _ | A.any (\d -> d.at == at && d.code == 2567) scope.errors -> scope
          _ -> symbol scope at storage name ty true
      | storage == "ambient-fn" -> case Map.lookup name overloads.groups of
          Just signatures -> publish scope name at signatures
          Nothing -> symbol scope at storage name ty true
      | storage == "var" && scope.env.level /= scope.env.fnLevel -> scope
      | TInfer <- ty, Just Implicit.Scalar <- Implicit.evolving storage value ->
          let ctx = scope.env
              initialized = case value of
                Missing _ -> false
                _ -> true
              implicit = Map.insert name { at, initialized } ctx.implicit
          in symbol (scope { env = ctx { implicit = implicit } }) at storage name ty false
      | fixedBinding scope.env storage ty value -> symbol scope at storage name ty true
      | otherwise -> symbol scope at storage name ty (A.elem storage ["ambient", "ambient-let", "ambient-var"])
    _ | scope.env.level == scope.env.fnLevel -> foldVars (\s at name ty -> symbol s at "var" name ty false) scope stmt
    _ -> scope

  classAt ctx pos name = case Map.lookup name ctx.values of
    Just old -> old.at == pos && (old.storage == "class" || old.storage == "ambient-class")
    _ -> false

  conflicts ctx at storage name = conflictWith (Map.lookup name ctx.values) ctx at storage name

  conflictWith prior ctx at storage name = case prior of
    Just old | old.storage == "import", TNamed _ "@unresolved" _ <- old.ty -> []
    Just old | old.level == ctx.level ->
      let issues = if isEnum old.storage || isEnum storage then enumConflict old.at at
                   else valueConflict old.at old.storage at storage name
      in case A.head issues of
        Just problem | not (A.null old.repeated) -> issues <> map (\pos -> problem { at = pos }) old.repeated
        _ -> issues
    _ -> []

  symbol scope at storage name ty assigned =
    case Map.lookup name scope.env.values of
      Nothing -> register scope Nothing at storage name ty assigned
      prior@(Just old)
        | old.level == scope.env.level && functionScoped old.storage && functionScoped storage ->
            scope { env = put scope.env name (old { repeated = A.snoc old.repeated at }) }
        | old.level == scope.env.level && old.storage == "ambient-fn" && storage == "ambient-fn" ->
            let signatures = case old.ty of
                  TIntersection ts -> A.snoc ts ty
                  _ -> [old.ty, ty]
            in scope { env = put scope.env name (old { ty = TIntersection signatures }) }
        | otherwise -> register scope prior at storage name ty assigned

  -- Consume the environment when registering a new name. Retaining a
  -- snapshot here forces a persistent map to copy the path on every insert.
  register scope prior at storage name ty assigned =
    let reserved
          | name /= "await" = []
          | scope.env.async = [diagnostic at 1359 "Identifier expected. 'await' is a reserved word that cannot be used here."]
          | scope.env.fn == 0 = [diagnostic at 1262 "Identifier expected. 'await' is a reserved word at the top-level of a module."]
          | otherwise = []
        issues = reserved <> conflictWith prior scope.env at storage name
    in { errors: scope.errors <> issues
       , env: if A.null issues then bind scope.env at storage name ty assigned else scope.env
       }

-- Walk only statements sharing a function scope. A nested function or
-- class owns its declarations, including every var inside its blocks.
foldVars :: forall a. (a -> Int -> String -> Type -> a) -> a -> Stmt -> a
foldVars add state stmt =
  let visit = foldl (foldVars add)
  in case stmt of
    Destructure "var" pattern _ _ -> foldl (\s b -> add s b.at b.name TInfer) state (bindings pattern)
    Var at "var" name ty _ -> add state at name ty
    Block body -> visit state body
    If _ yes no -> visit (visit state yes) no
    Labelled _ _ nested -> foldVars add state nested
    Switch _ clauses -> foldl (\acc clause -> visit acc clause.body) state clauses
    Try body handler cleanup ->
      let attempt = visit state body
          caught = case handler of
            Just h -> visit attempt h.body
            Nothing -> attempt
      in visit caught cleanup
    Loop init _ _ body -> visit (visit state init) body
    ForEach _ _ _ _ declarations _ body -> visit (visit state declarations) body
    _ -> state

-- Only a declaration in the same function can finish the prebound var.
-- Conditional branches contribute types even when they may never execute.
carryVars :: Context -> Context -> Boolean -> Stmt -> Context
carryVars outer inner definite = foldVars carry outer
  where
  carry ctx at name _ = case Map.lookup name ctx.values, Map.lookup name inner.values of
    Just old, Just b | old.at == at && b.at == at ->
      put ctx name (b { assigned = old.assigned || (definite && b.assigned) })
    _, _ -> ctx

variable :: Context -> Int -> String -> String -> Type -> Boolean -> Scope
variable = declareVariable true FixedLiteral

declareVariable :: Boolean -> LiteralOrigin -> Context -> Int -> String -> String -> Type -> Boolean -> Scope
declareVariable explicit origin env at storage name ty assigned
  | storage == "var" || storage == "ambient-var" = case Map.lookup name env.values of
      Just b | b.fn == env.fn && functionScoped b.storage ->
        let first = b.at == at
            -- Invalid type references are already diagnosed at their source.
            conflicts = if first then [] else variableTypeErrors env.defs at name b.declared ty
            errors = if A.null conflicts || (A.null (typeErrors env.defs b.declared) && A.null (typeErrors env.defs ty))
                     then conflicts else []
            current = if first then b { declared = ty, ty = ty, explicit = explicit, origin = origin } else b
            value = current { assigned = assigned || b.assigned }
        in { errors, env: put env name value }
      Just b | b.fn == env.fn && b.level > env.fnLevel && (b.storage == "let" || b.storage == "const") ->
        { env, errors: [diagnostic at 2481 ("Cannot initialize outer scoped variable '" <> name <> "' in the same scope as block scoped declaration '" <> name <> "'.")] }
      _ -> { env, errors: [] }
  | otherwise = { env: declareBinding explicit origin env at storage name ty assigned, errors: [] }

-- TypeScript's flow checker limits a reference to 2000 nested flow
-- steps. Each mutation of an evolving array takes one step when the
-- next reference resolves its type. A replacement starts a new chain.
arrayDepthErrors :: Binding -> Array Diagnostic
arrayDepthErrors b = case b.arrayState of
  Growing 2000 _ -> [diagnostic (if b.fn == 0 then 0 else b.at - 1) 2563
    "The containing function or module body is too large for control flow analysis."]
  _ -> []

-- Ordinary methods introduce arguments independently of their this
-- binding. Lexical arrows in fields and static blocks inherit the class
-- restriction until a nested non-arrow function opens a new scope.
classArguments :: Context -> Int -> Boolean -> Context
classArguments env at method
  | method = bind env at "arguments" "arguments" (Library.reference "IArguments") true
  | Map.member "arguments" env.values = bind env at "class-arguments" "arguments" TAny true
  | otherwise = env

missingValue :: Context -> Int -> String -> Diagnostic
missingValue env at name
  | A.elem name ["any", "string", "number", "boolean", "never", "unknown"] ||
    name /= "default" && Map.member name env.defs =
      diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here.")
  -- Instance members are visible through lexical arrows, but a
  -- nested ordinary function no longer has the class receiver.
  | env.className /= "", Just self <- Map.lookup "this" env.values
  , Just fields <- fieldsOf env.defs self.ty
  , not (A.any isClassKey fields), Just _ <- fieldNamed name fields =
      diagnostic at 2663 ("Cannot find name '" <> name <> "'. Did you mean the instance member 'this." <> name <> "'?")
  | env.className /= "", Just cls <- Map.lookup env.className env.values
  , Just fields <- fieldsOf env.defs cls.ty, Just _ <- fieldNamed name fields =
      diagnostic at 2662 ("Cannot find name '" <> name <> "'. Did you mean the static member '" <> env.className <> "." <> name <> "'?")
  | otherwise =
      let locals = Map.keys env.values
          nearby = Suggestion.local name (A.fromFoldable locals)
          candidate = case nearby of
            Just found -> Just found
            _ -> Suggestion.local name Library.globalNames
      in case candidate of
        Just found -> diagnostic at 2552 ("Cannot find name '" <> name <> "'. Did you mean '" <> found <> "'?")
        _ -> unknownName at name

readValue :: Context -> Int -> String -> Typed
readValue env at name = lookupValue true env at name

lookupValue :: Boolean -> Context -> Int -> String -> Typed
lookupValue suggest env at name = case Map.lookup name env.values of
  Just b | b.storage == "umd" ->
    { ty: b.ty, errors: [umdAccess at name] }
  Just b | TNamed _ "@unresolved" _ <- b.ty -> ok TInfer
  Nothing | Map.member ("@namespace#" <> name) env.defs && not (Map.member (queryKey name) env.defs) ->
    invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
  Nothing | Map.member ("@aliasType#" <> name) env.defs ->
    invalid (diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here."))
  Nothing | Just (AliasBody _ (TNamed _ "@namespace" _) _ _ _) <- Map.lookup name env.defs, not (Map.member (queryKey name) env.defs) ->
    invalid (diagnostic at 2708 ("Cannot use namespace '" <> name <> "' as a value."))
  Nothing | Map.member ("@typeExport#" <> name) env.defs ->
    invalid (diagnostic at 1362 ("'" <> name <> "' cannot be used as a value because it was exported using 'export type'."))
  Nothing | Map.member (queryKey name) env.defs ->
    invalid (diagnostic at 1361 ("'" <> name <> "' cannot be used as a value because it was imported using 'import type'."))
  Just b | b.storage == "class-arguments" ->
    invalid (diagnostic at 2815 "'arguments' cannot be referenced in property initializers or class static initialization blocks.")
  Nothing -> case name of
    "arguments" | env.className /= "" ->
      let owner = if A.head (split (Pattern "#") env.className) == Just "" then "this.constructor" else env.className
      in invalid (diagnostic at 2662 ("Cannot find name 'arguments'. Did you mean the static member '" <> owner <> ".arguments'?"))
    "this" | env.fn > 0 -> invalid (diagnostic at 2683 "'this' implicitly has type 'any' because it does not have a type annotation.")
    "super" -> invalid (diagnostic at 2660 "'super' can only be referenced in members of derived classes or object literal expressions.")
    "undefined" -> ok TUndefined
    "NaN" -> ok TNumber
    "Infinity" -> ok TNumber
    _ -> case Library.global name of
      Just ty -> ok ty
      Nothing -> invalid (if suggest then missingValue env at name else unknownName at name)
  Just binding | binding.storage == "namespace-this" ->
    { ty: TAny, errors:
        [ diagnostic at 2331 "'this' cannot be referenced in a module or namespace body."
        , diagnostic at 2683 "'this' implicitly has type 'any' because it does not have a type annotation." ] }
  Just binding | binding.storage == "super" && inferred binding.ty ->
    invalid (diagnostic at 2335 "'super' can only be referenced in a derived class.")
  Just binding | ambiguous binding ->
    { ty: binding.declared, errors: Implicit.ambiguous binding.at at name "any[]" }
  Just binding ->
    let implicit
          | binding.storage == "import" && possible binding.declared = Implicit.read env.defs binding.at at name
          | env.fn /= binding.fn && Map.member name env.implicit
          , not (binding.assigned && Set.member name env.narrowed) = Implicit.read env.defs binding.at at name
          | otherwise = []
        errors = accessErrors env at name binding true <> arrayDepthErrors binding <> implicit
        -- A use before assignment is checked against the declared type.
        -- An invalid guard cannot establish a more specific value.
        value
          | env.fn /= binding.fn && binding.storage == "const" && inferred binding.ty = binding.declared
          | A.any (\d -> d.code == 2454) errors = binding.declared
          | otherwise = binding.ty
    in { ty: if inferred value then TAny else value, errors }
  where
  possible TAny = true
  possible (TArray TAny) = true
  possible _ = false
  -- A capture is independent of writes in the enclosing function.
  ambiguous binding = case binding.arrayState, binding.ty of
    Ordinary, _ -> false
    Growing _ _, TArray TNever -> true
    Incomplete, _ -> true
    _, _ -> env.fn /= binding.fn

-- Reads, writes and refinements all use the identifier's source position.
-- A nested function can capture the binding before its initializer runs.
beforeDeclaration :: Context -> Int -> Binding -> Boolean
beforeDeclaration env at binding =
  env.fn == binding.fn && (at < binding.at || env.initializing == binding.at)
    && (binding.storage == "let" || binding.storage == "const" || binding.storage == "class")

-- A plain assignment does not need a previous value. Compound assignments
-- and increments read the target as well, unless the write is forbidden.
accessErrors :: Context -> Int -> String -> Binding -> Boolean -> Array Diagnostic
accessErrors env at name binding reads =
  let before = beforeDeclaration env at binding
      pending = before || not binding.assigned && (env.fn == binding.fn || Set.member binding.at env.neverAssigned)
      self = pending && env.initializing == binding.at
      cycle = if self && inferred binding.ty then
          [diagnostic binding.at 7022 ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")]
        else []
      early = if before then [ diagnostic at 2448 ("Block-scoped variable '" <> name <> "' used before its declaration.") ] else []
      uninitialized = if reads && pending && ((before && not self && inferred binding.ty) || not (assignable env.defs TUndefined binding.ty))
        then [ diagnostic at 2454 ("Variable '" <> name <> "' is used before being assigned.") ] else []
  in if isEnum binding.storage then
       if binding.storage == "enum" && env.fn == binding.fn && at < binding.at then
         [diagnostic at 2450 ("Enum '" <> name <> "' used before its declaration.")]
       else []
     else if binding.storage == "class" then
       if before then [ diagnostic at 2449 ("Class '" <> name <> "' used before its declaration.") ] else []
     else cycle <> early <> uninitialized

-- Preserve binding identity through shadowing. Script globals have no
-- token position in this file, so compare them only to other globals.
correlate :: Context -> String -> Binding -> (Type -> Type) -> Context
correlate env name key transform
  | key.storage /= "const" && key.storage /= "parameter" = env
  | otherwise = case Map.lookup name table of
      Just link | global || link.tag.at == key.at ->
        let keep t = case transform t of
              TNever -> false
              _ -> assignable env.defs t key.ty
            -- An arm can have multiple tags. It survives if the same
            -- tag satisfies this guard and the previous exclusions.
            retain t = case resolve env.defs t of
              TUnion parts -> A.any keep parts
              _ -> keep t
            mask = map retain link.tag.types
            select ctx sibling = case Map.lookup sibling.name ctx.values of
              Just b | b.storage == key.storage, sibling.name /= name
                     , if global then b.level < 0 else b.level >= 0 && b.at == sibling.at ->
                let ty = union (A.catMaybes (A.zipWith (\keep t -> if keep then Just t else Nothing) mask sibling.types))
                in if assignable ctx.defs ty b.ty then refined ctx sibling.name (b { ty = ty }) else ctx
              _ -> ctx
        in if A.all identity mask then env else foldl select env link.siblings
      _ -> env
  where
  global = key.level < 0
  table = if global then env.globalCorrelations else env.correlations

accessPath :: Context -> Expr -> Maybe AccessPath
accessPath env = go
  where
  go (Identifier at name) | Just b <- Map.lookup name env.values, not (beforeDeclaration env at b) =
    Just (Root name b.at)
  go (Binary _ _ "," _ right) = go right
  go (Unary _ "nonNull" value) = go value
  go (Optional value) = go value
  go (Member _ owner name) = map (flip Fixed name) (go owner)
  go (Index _ owner key) | Just path <- go owner = case key of
    Literal _ raw TString -> Just (Fixed path (unquote raw))
    Literal _ raw TNumber -> Just (Fixed path raw)
    Identifier at name | Just b <- Map.lookup name env.values, not (beforeDeclaration env at b) ->
      case resolve env.defs b.ty of
        TLiteral raw _ | b.storage == "const" || b.storage == "ambient" -> Just (Fixed path (unquote raw))
        TEnumMember _ _ raw _ | b.storage == "const" || b.storage == "ambient" -> Just (Fixed path (unquote raw))
        _ | b.storage == "const" || b.storage == "ambient" ||
            ((b.storage == "let" || b.storage == "parameter") && not (Map.member b.at env.lastWrites)) ->
              Just (Dynamic path name b.at)
        _ -> Nothing
    Member _ (Identifier _ name) prop | Just b <- Map.lookup name env.values
      , TObject fields <- resolve env.defs b.ty, Just field <- fieldNamed prop fields
      , TEnumMember _ _ raw _ <- field.ty -> Just (Fixed path (unquote raw))
    _ -> Nothing
  go _ = Nothing

-- Record<K, V> can be read with the very same parameter K even
-- though the caller has not yet chosen its concrete keys.
indexedDomain :: Context -> Type -> Type -> Maybe Type
indexedDomain env owner key@(TNamed _ n [])
  | Just (Parameter _) <- Map.lookup n env.defs, TObject fs <- apparent env.defs owner =
      A.findMap (case _ of
        {kind: IndexKey _ k, ty} | sameType k key -> Just ty
        _ -> Nothing) fs
indexedDomain _ _ _ = Nothing

guarded :: Context -> Expr -> Typed -> Typed
guarded env expr value
  | not (A.null env.reads), A.null value.errors, Just path <- accessPath env expr
  , Just fact <- A.find (\g -> g.path == path) env.reads = value { ty = fact.ty }
  | otherwise = value

-- Read each segment from the already guarded prefix. No field on the
-- declaration is changed by a guard, especially not a setter's input.
pathType :: Context -> AccessPath -> Maybe Type
pathType env path = case A.find (\g -> g.path == path) env.reads of
  Just fact -> Just fact.ty
  Nothing -> case path of
    Root name at | Just b <- Map.lookup name env.values, b.at == at -> Just b.ty
    Fixed parent name -> read parent (TLiteral (show name) TString)
    Dynamic parent name at | Just b <- Map.lookup name env.values, b.at == at ->
      case pathType env parent of
        Just owner | Just ty <- indexedDomain env owner b.ty -> Just ty
        _ -> read parent (apparent env.defs b.ty)
    _ -> Nothing
  where
  read parent key = case pathType env parent of
    Just owner -> project (resolve env.defs) (apparent env.defs owner) key
    _ -> Nothing

remember :: Context -> AccessPath -> Type -> Context
remember env path ty =
  let reads = A.cons {path,ty} (A.filter (\g -> g.path /= path) env.reads)
      -- Qualified typeof queries read the same guarded property as
      -- expressions. Only materialize an updated shape for queried roots.
      replace t keys = case A.uncons keys of
        Nothing -> ty
        Just {head,tail} | Just fields <- fieldsOf env.defs t ->
          let update f = if f.name == head && isNamed f
                then f { ty = replace f.ty tail, optional = false } else f
          in TObject (map update fields)
        _ -> t
      refresh (Fixed parent key) keys = refresh parent (A.cons key keys)
      refresh (Root name site) keys | Set.member name env.queries
        , Just (AliasBody ps t at level own) <- Map.lookup (queryKey name) env.defs
        , site == at = Map.insert (queryKey name) (AliasBody ps (replace t keys) at level own) env.defs
      refresh _ _ = env.defs
  in if Set.isEmpty env.queries then env { reads = reads }
     else env { reads = reads, defs = refresh path [] }

-- Removing a read also removes it from the view used by qualified
-- typeof queries. Rebuild only affected query roots, then replay any
-- surviving sibling paths from oldest to newest.
retainReads :: Context -> Array ReadGuard -> Context
retainReads env kept
  | Set.isEmpty env.queries || A.length kept == A.length env.reads = env { reads = kept }
  | otherwise =
    let reset defs (Fixed parent _) = reset defs parent
        reset defs (Root name site) | Set.member name env.queries
          , Just b <- Map.lookup name env.values, b.at == site =
            Map.insert (queryKey name) (AliasBody [] b.ty site b.level false) defs
        reset defs _ = defs
        fresh = foldl (\defs g -> reset defs g.path) env.defs env.reads
    in foldl (\ctx g -> remember ctx g.path g.ty) (env { reads = [], defs = fresh }) (A.reverse kept)

-- Writing a prefix invalidates its descendants, not its receiver.
-- A dynamic index can denote any fixed key on the same object.
forgetRead :: Context -> Expr -> Context
forgetRead env expr | A.null env.reads = env
forgetRead env expr =
  let overlaps (Dynamic p _ _) (Fixed q _) = p == q
      overlaps (Fixed p _) (Dynamic q _ _) = p == q
      overlaps (Dynamic p _ _) (Dynamic q _ _) = p == q
      overlaps a b = a == b
      touches written path = overlaps written path || case path of
        Discriminant parent _ -> touches written parent
        Fixed parent _ -> touches written parent
        Dynamic parent n at -> written == Root n at || touches written parent
        _ -> false
  in case accessPath env expr of
    Just path -> retainReads env (A.filter (\g -> not (touches path g.path)) env.reads)
    Nothing -> retainReads env []

-- An unannotated const can preserve the link from a literal tag to
-- its owner. Store the declaration site, not the spelling. The ordinary
-- guarded-read invalidation and branch join then apply to aliases too.
aliasTag :: Context -> Int -> Expr -> Context
aliasTag env at expr = case accessPath env expr of
  Just path@(Fixed parent _) | stable parent, Just owner <- pathType env parent
    , TUnion _ <- apparent env.defs owner, Just ty <- pathType env path
    , TUnion tags <- resolve env.defs ty, A.any unitType tags ->
      remember env (Discriminant path at) ty
  _ -> env
  where
  stable (Root name site) | Just b <- Map.lookup name env.values, b.at == site =
    b.storage == "const" || name == "this" || not (Map.member site env.lastWrites)
  stable (Fixed parent _) = stable parent
  stable _ = false
  unitType t = case resolve env.defs t of
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TUnique _ _ -> true
    TBoolean -> true
    TNull -> true
    TUndefined -> true
    _ -> false

-- Resolve transparent aliases and constrained parameters back to the
-- declaration that supplies a runtime class constructor, if any.
classReference :: Context -> Type -> Maybe Int
classReference env = go []
  where
  go path (TNamed _ name _) | not (A.elem name path) =
    case Map.lookup name env.values, Map.lookup name env.defs of
      _, Just (Parameter ty) -> go (A.cons name path) ty
      Just b, Just (AliasBody _ _ at _ _) | b.at == at && (b.storage == "class" || b.storage == "ambient-class") -> Just at
      _, Just (AliasBody _ ty _ _ _) -> go (A.cons name path) ty
      _, _ -> Nothing
  go _ _ = Nothing

derivedClass :: Context -> Int -> Int -> Boolean
derivedClass env child parent = go child []
  where
  go at seen
    | at == parent = true
    | A.elem at seen = false
    | otherwise = case Map.lookup at env.classBases of
        Just base -> go base (A.cons at seen)
        Nothing -> false

-- Keep an instantiated subclass's type arguments on a successful test.
-- For an unrelated source, a positive guard may still describe a value
-- implementing both structural shapes. Its negative branch stays intact.
instanceNarrow :: Context -> Int -> Type -> Boolean -> Type -> Type
instanceNarrow env site target positive source =
  let arms = case resolve env.defs source of
        TUnion types -> types
        _ -> [source]
      select t = case classReference env t of
        Just cls | derivedClass env cls site -> if positive then t else TNever
        Just cls | positive && derivedClass env site cls -> target
        _ -> if positive then TNever else t
      -- Test a constrained parameter against the actual instantiated
      -- classes in its bound before falling back to the constructor.
      related t = case resolve env.defs t of
        TNamed _ n [] | Just (Parameter _) <- Map.lookup n env.defs ->
          let retain ty = case select ty of
                TNever -> TNever
                narrowed | sameType narrowed t -> t
                narrowed -> TIntersection [t, narrowed]
          in case apparent env.defs t of
            TUnion choices -> union (map retain choices)
            _ -> retain t
        _ -> select t
      filtered = union (map related arms)
  in case filtered of
    TNever | positive && (case resolve env.defs source of
      TUndefined -> true
      TNull -> true
      TNever -> true
      _ -> false) -> TNever
    TNever | positive ->
      if assignable env.defs target source then target
      else if assignable env.defs source target then source
      else TIntersection [source, target]
    _ -> filtered

-- Each edge sees an independent scope, so a refinement cannot leak into
-- sibling branches or change the declared type in the enclosing scope.
narrow :: Context -> Expr -> Boolean -> Context
narrow env expr positive = narrowBy env expr positive Nothing

narrowBy :: Context -> Expr -> Boolean -> Maybe Type -> Context
narrowBy env expr positive predicate = case expr of
  _ | Just target <- predicate -> refine expr positive target
  Chain _ _ inner | positive -> reached env inner
  Unary _ "!" cond -> narrow env cond (not positive)
  Unary _ "nonNull" cond -> narrow env cond positive
  Binary _ _ "in" key subject ->
    let prop = case key of
          Literal _ raw base -> Just (TLiteral raw base)
          Identifier at name -> Just (resolve env.defs (lookupValue false env at name).ty)
          _ -> Nothing
    in case prop of
      Just k@(TLiteral raw base) | Just path <- accessPath env subject
        , Just source <- pathType env path ->
          let name = unquote raw
              numeric = case base of
                TNumber -> true
                _ -> false
              -- An optional property or applicable index signature can
              -- be present or absent. A required named field cannot.
              present arm =
                let builtIn _ = case Library.member (widen (apparent env.defs arm)) name of
                      Just _ -> Just false
                      Nothing -> Nothing
                    -- A numeric index signature says how to read an
                    -- element, not that the element is present. Only
                    -- required slots before a rest are always present.
                    indexed = case apparent env.defs arm of
                      TArray _ -> Just true
                      TReadonlyArray _ -> Just true
                      TTuple _ slots -> case tuplePosition k of
                        Just i | Just slot <- A.index slots i
                          , not (A.any restSlot (A.take (i + 1) slots)) -> Just (optionalSlot slot)
                        _ -> Just true
                      _ -> Nothing
                in case fieldsOf env.defs arm of
                  Just fs | Just f <- readField name fs -> Just f.optional
                  Just fs | Just _ <- indexField (resolve env.defs) k fs -> Just true
                  _ | indexAccepts TNumber k, Just optionalIndex <- indexed -> Just optionalIndex
                  _ | Just _ <- project (resolve env.defs) (apparent env.defs arm) k -> Just false
                  _ -> builtIn unit
              known arm = case present arm of
                Just _ -> true
                Nothing -> false
              viable arm = case present arm of
                Just optionalField -> positive || optionalField
                Nothing -> not positive
              parts = case apparent env.defs source of
                TUnion ts -> ts
                _ -> [source]
              extra = TObject [{ at: first key, name, kind: NamedKey, ty: TUnknown, numeric, optional: false }]
              narrowed
                | A.any known parts = distribute (\arm -> if viable arm then arm else TNever) source
                | positive = TIntersection [source, extra]
                | otherwise = source
          in if isAny source then env else case path of
            Root n _ -> update (first subject) n (const narrowed)
            _ -> remember env path narrowed
      _ -> env
  Binary _ _ "instanceof" subject (Identifier at name) ->
    let binding = (lookupValue false env at name).ty
        actual = Shape.constructorType env.defs binding
        returns (TFunction ns _ target) =
          Just (if A.null ns then target else substitute (signatureBounds ns) target)
        returns _ = Nothing
        -- Only a concrete object instance can exclude alternatives on
        -- the negative edge. A broad or union prototype cannot do so.
        instanceGuard target
          | Just site <- classReference env target =
              let transform = instanceNarrow env site target positive
              in case subject of
                Identifier pos n -> update pos n transform
                _ | Just path <- accessPath env subject
                  , Just source <- pathType env path -> remember env path (transform source)
                _ -> env
          | positive = refine subject true target
          | otherwise = case resolve env.defs target of
              TUnknown -> env
              TUnion _ -> env
              _ -> refine subject false target
    -- A declared prototype has priority. Otherwise all constructor
    -- signatures can contribute an instance. A negative guard cannot
    -- rule out each alternative of an overloaded constructor.
    in case Shape.constructSignatures actual of
      _ | Just fs <- fieldsOf env.defs binding, Just field <- fieldNamed "prototype" fs
        , A.any (\f -> isCall f || isConstruct f) fs
        , not (isAny field.ty) && not field.optional -> instanceGuard field.ty
      [] -> env
      [signature] | Just target <- returns signature -> instanceGuard target
      signatures | positive
        , targets <- A.mapMaybe returns signatures
        , A.length targets == A.length signatures -> refine subject true (union targets)
      _ -> env
  Call _ (Member _ (Identifier _ "Error") "isError") _ [subject]
    | not (Map.member "Error" env.values) -> refine subject positive (Library.reference "Error")
  Binary _ _ op a b
    | A.elem op ["===", "==", "!==", "!="] ->
      let equal = positive == (op == "===" || op == "==")
          loose = op == "==" || op == "!="
          construct subject at name =
            let binding = (lookupValue false env at name).ty
                actual = Shape.constructorType env.defs binding
                instanceTy = case actual of
                  TObject fs
                    | Just f <- fieldNamed "prototype" fs
                    , not f.optional && A.any (\g -> isCall g || isConstruct g) fs -> Just f.ty
                    | A.any isClassKey fs
                    , Just (TFunction _ _ result) <- Shape.constructSignature actual -> Just result
                  _ -> Nothing
                -- Comparing constructor objects checks the exact class.
                -- A subclass and an unrelated structurally identical class
                -- both have their own distinct constructor objects.
                constructedBy target t
                  | isAny t = target
                  | Just right <- classReference env target =
                      if classReference env t == Just right then t else TNever
                  | Just _ <- classReference env t = TNever
                  | assignable env.defs t target = t
                  | otherwise = TNever
            in case instanceTy of
              Nothing -> env
              Just (TNamed (-2) "Object" []) -> env
              Just (TNamed (-2) "Function" []) -> env
              Just target | not (isAny target) -> case subject of
                Identifier pos n -> update pos n (distribute (constructedBy target))
                _ -> guardRead subject (constructedBy target)
              _ -> env
          test x value = case x, value of
            Member _ subject "constructor", Identifier at name | equal -> construct subject at name
            Index _ subject (Literal _ raw TString), Identifier at name
              | equal && unquote raw == "constructor" -> construct subject at name
            Unary _ "typeof" subject, Literal _ text TString ->
              case unquote text of
                "string" -> refine subject equal TString
                "number" -> refine subject equal TNumber
                "boolean" -> refine subject equal TBoolean
                "symbol" -> refine subject equal TSymbol
                "object" -> case subject of
                  Identifier at name -> update at name (distribute (objectGuard equal))
                  _ -> env
                "undefined" -> refine subject equal TUndefined
                "function" -> refine subject equal (Library.reference "Function")
                "bigint" -> env
                _ -> if equal then refine subject true TNever else env
            _, Literal _ _ TNull -> refine x equal (nullable loose TNull)
            _, Literal _ _ TUndefined -> refine x equal (nullable loose TUndefined)
            _, Literal _ text ty -> refine x equal (TLiteral text ty)
            _, Member _ (Identifier at owner) key
              | Just binding <- Map.lookup owner env.values
              , not (beforeDeclaration env at binding)
              , TObject fields <- resolve env.defs binding.ty
              , Just _ <- enumName fields
              , Just member <- fieldNamed key fields -> refine x equal member.ty
            _, _ -> env
      in case a, b of
        Literal _ _ _, _ -> test b a
        Identifier _ _, Member _ _ "constructor" -> test b a
        Identifier _ _, Index _ _ (Literal _ raw TString) | unquote raw == "constructor" -> test b a
        _, _ -> test a b
  Identifier at name -> updateAlias at name truthy
  Member _ _ _ -> guardRead expr truthy
  Index _ _ _ -> guardRead expr truthy
  _ | positive -> refine expr false (TUnion [TUndefined, TNull])
  _ -> env
  where
  -- Reaching a truthy chain result proves that every receiver was
  -- present. Also refine the final property when it has a simple owner.
  reached ctx = case _ of
    Unary _ "nonNull" value -> reached ctx value
    Optional owner -> reached ctx owner
    Member at (Optional owner) name -> narrow (reached ctx owner) (Member at owner name) true
    Member at owner name -> narrow (reached ctx owner) (Member at owner name) true
    Index _ owner _ -> reached ctx owner
    Call _ fn _ _ -> reached ctx fn
    value -> narrow ctx value true
  nullable loose ty = if loose then TUnion [TNull, TUndefined] else ty
  objectGuard keep ty = case apparent env.defs ty of
    TUnion ts -> union (map (objectGuard keep) ts)
    TObject fs | A.any (\f -> isCall f || isConstruct f) fs -> if keep then TNever else ty
    TObject _ -> if keep then ty else TNever
    TTuple _ _ -> if keep then ty else TNever
    TReadonlyArray _ -> if keep then ty else TNever
    TArray _ -> if keep then ty else TNever
    TNull -> if keep then ty else TNever
    TUnknown -> if keep then union [TNonPrimitive, TNull] else ty
    TNonPrimitive -> ty
    TAny -> ty
    TInfer -> ty
    _ -> if keep then TNever else ty
  update at name transform = updateWith env at name transform
  updateWith ctx at name transform = case Map.lookup name ctx.values of
    Just b | not (beforeDeclaration ctx at b) ->
      -- An unassigned variable has an implicit undefined alternative.
      -- Keep the error on its first read, but let a guard exclude that
      -- alternative on the branch that proves the value is present.
      let assigned = b.assigned || case transform TUndefined of
            TNever -> true
            _ -> false
          current = correlate ctx name b transform
      in refined current name (b { ty = transform b.ty, assigned = assigned })
    _ -> ctx
  -- Discriminate a union through a property's truthiness. A missing
  -- optional property belongs on the falsy path, as in IteratorResult.
  truthy ty =
    let retain yes = if yes == positive then ty else TNever
    in case resolve env.defs ty of
      TNull -> retain false
      TUndefined -> retain false
      TBoolean -> TLiteral (if positive then "true" else "false") TBoolean
      TLiteral value TBoolean -> retain (value == "true")
      TLiteral value TString -> retain (unquote value /= "")
      TLiteral value TNumber | Just n <- parseNumber value -> retain (n /= 0.0)
      TEnumMember _ _ value TString -> retain (unquote value /= "")
      TEnumMember _ _ value TNumber | Just n <- parseNumber value -> retain (n /= 0.0)
      TUnknown | positive -> TNonNullUnknown
      TNonPrimitive -> retain true
      TObject fs | not (A.null fs) -> retain true
      -- A structural intersection with fields is an object. A branded
      -- primitive can still be falsy, so require a complete object shape.
      TIntersection _ | Just fs <- fieldsOf env.defs ty, not (A.null fs) -> retain true
      TTuple _ _ -> retain true
      TArray _ -> retain true
      TReadonlyArray _ -> retain true
      TSymbol -> retain true
      TUnique _ _ -> retain true
      TFunction _ _ _ -> retain true
      _ -> ty
  -- Narrow the constraint of a type parameter without forgetting its
  -- identity. Otherwise even the positive branch of a typeof check can
  -- appear impossible because the caller may pass a narrower subtype.
  distribute f t =
    let filterArm arm = case resolve env.defs arm of
          TNamed _ name [] | Just (Parameter _) <- Map.lookup name env.defs
            , TUnion choices <- apparent env.defs arm ->
              let parts = map f choices
                  narrowed part = case part of
                    TNever -> TNever
                    _ -> TIntersection [arm, part]
              in if A.all identity (A.zipWith sameType choices parts) then arm
                 else union (map narrowed parts)
          _ -> f arm
    in case resolve env.defs t of
      TUnion types -> union (map filterArm types)
      _ -> filterArm t
  updateAlias at name narrowOne =
    let linked b fact = case fact.path of
          Discriminant path site | b.at == site -> Just path
          _ -> Nothing
        current = case A.null env.reads of
          false | Just b <- Map.lookup name env.values, b.storage == "const"
            , Just path <- A.findMap (linked b) env.reads ->
            guardPath at false path narrowOne
          _ -> env
    in updateWith current at name (distribute narrowOne)
  guardPath at throughOptional path narrowOne =
    let scope = case path of
          Fixed (Root name site) key | Just binding <- Map.lookup name env.values
            , binding.at == site -> update at name (guardField throughOptional narrowOne key binding.declared)
          Fixed parent key | Just owner <- pathType env parent
            , TUnion _ <- apparent env.defs owner ->
              remember env parent (guardField throughOptional narrowOne key owner owner)
          _ -> env
    in case pathType env path of
      Just source | not (isAny source) -> remember scope path (distribute narrowOne source)
      _ -> scope
  guardRead subject narrowOne = case accessPath env subject of
    Just path -> guardPath (first subject) false path narrowOne
    Nothing -> env
  -- The declared member of an interface takes precedence over its
  -- inherited signature. Tuples instead use a positional projection.
  fieldType key arm = case fieldsOf env.defs arm of
    Just fields | Just field <- fieldNamed key fields -> Just (optional field.optional field.ty)
    _ -> project (resolve env.defs) (apparent env.defs arm) (TLiteral (show key) TString)
  -- A property guard can select an entire union member only when
  -- the property exists in every arm and has a non-uniform, literal
  -- discriminant. A typeof check on string | number tests the property
  -- itself, not the shape of the rest of the object.
  discriminant key arms =
    let read = fieldType key
        unitType ty = case resolve env.defs ty of
          TLiteral _ _ -> true
          TEnumMember _ _ _ _ -> true
          TUnique _ _ -> true
          TNull -> true
          TUndefined -> true
          TBoolean -> true
          _ -> false
        literal ty = case resolve env.defs ty of
          TUnion parts -> A.all unitType parts
          TTemplate _ _ -> true
          _ -> unitType ty
        generic depth _ | depth > 16 = true
        generic depth ty = case resolve env.defs ty of
          TNamed _ n [] | Just (Parameter _) <- Map.lookup n env.defs -> true
          TIndexed _ _ _ -> true
          TConditional _ _ _ _ _ -> true
          TKeyOf _ -> true
          TUnion parts -> A.any (generic (depth + 1)) parts
          _ -> false
        properties = A.mapMaybe read arms
    in case A.find literal properties of
      Just tag -> A.length properties == A.length arms && not (A.any (generic 0) properties)
        && A.any (not <<< sameType tag) properties
      Nothing -> false
  -- Discriminate a constrained generic without forgetting the caller's
  -- actual subtype. Indexed tests can eliminate union arms but cannot
  -- replace the writable property type of an ordinary object.
  guardField throughOptional narrowOne key declared t =
    let viable arm = case fieldType key arm of
          Just field | TNever <- distribute narrowOne field -> false
          _ -> true
        -- A non-null assertion suppresses a diagnostic on the read.
        -- Only an optional chain can exclude nullish receivers by
        -- ruling out undefined as the result of the entire chain.
        nullish arm = case resolve env.defs arm of
          TNull -> true
          TUndefined -> true
          _ -> false
        -- A previous exclusion may have left a single constituent.
        -- Its property still discriminates the original union. A literal
        -- property on a standalone object only narrows the property.
        prior _ = case apparent env.defs declared of
          TUnion options -> discriminant key (A.filter (not <<< nullish) options)
          _ -> false
        choose wrap arms =
          let parts = A.partition nullish arms
              nullableArms = case narrowOne TUndefined of
                TNever | throughOptional -> []
                _ -> parts.yes
              present = if discriminant key parts.no || (A.length parts.no == 1 && prior unit)
                        then A.filter viable parts.no else parts.no
              kept = present <> nullableArms
          in if A.length kept == A.length arms then t else union (map wrap kept)
    in case resolve env.defs t of
      TNamed _ name [] | Just (Parameter _) <- Map.lookup name env.defs
        , TUnion arms <- apparent env.defs t -> choose (\arm -> TIntersection [t, arm]) arms
      -- A homomorphic Partial distributes across union arms. An
      -- optional tag may be absent even after excluding its literal.
      TUnion arms | TNamed at "Partial" [arg] <- t, not (Map.member "Partial" env.defs) ->
        choose identity (map (\arm -> TNamed at "Partial" [arg { ty = arm }]) arms)
      TUnion arms -> choose identity arms
      TIntersection _ -> t
      _ -> if viable t || not (prior unit) then t else TNever
  refineField narrowOne name t = case fieldsOf env.defs t of
    Just fs -> case fieldNamed name fs of
      Just field ->
        let constrained = distribute narrowOne (optional field.optional field.ty)
        in case constrained of
          TNever -> TNever
          _ -> TObject (map (\f -> if sameField f field then f { ty = constrained, optional = false } else f) fs)
      _ -> t
    _ -> t
  refine subject keep target =
    let -- A primitive typeof test or a specific class narrows any.
        -- Object and Function only test broad runtime categories.
        narrowsAny = case predicate, expr, target of
          Just _, _, _ -> true
          _, _, TNamed (-2) "Object" [] -> false
          _, _, TNamed (-2) "Function" [] -> false
          _, Binary _ _ "instanceof" _ _, _ -> true
          _, _, TString -> true
          _, _, TBoolean -> true
          _, _, TNumber -> true
          _, _, TSymbol -> true
          _, Binary _ _ _ (Unary _ "typeof" _) _, TUndefined -> true
          _, Binary _ _ _ _ (Unary _ "typeof" _), TUndefined -> true
          _, _, _ -> false
        -- Assignment accepts missing optional properties. A predicate
        -- adding them still narrows a broader shape on its positive edge,
        -- and the broader alternative remains possible on its negative edge.
        addsMembers t = case predicate of
          Just _
            | Just before <- fieldsOf env.defs t
            , Just after <- fieldsOf env.defs target
            , A.length after > A.length before
            , A.all (\f -> isNamed f && A.any (sameField f) after) before
            , A.null before || A.any (\f -> isNamed f && not (A.any (sameField f) before)) after ->
                assignable env.defs target t
          _ -> false
        refineOne t
          | isAny t, keep && narrowsAny = target
          | isAny t = t
          | not keep, TUnknown <- resolve env.defs t = case target of
              TUnion [TNull, TUndefined] -> TNonNullUnknown
              TUnion [TUndefined, TNull] -> TNonNullUnknown
              TNull -> TUnion [TNonNullUnknown, TUndefined]
              TUndefined -> TUnion [TNonNullUnknown, TNull]
              _ -> t
          -- The Object interface also accepts primitives structurally.
          -- instanceof tests their runtime representation instead.
          | TNamed (-2) "Object" [] <- target, Binary _ _ "instanceof" _ _ <- expr
          , assignable env.defs t (TUnion [TString, TBoolean, TNumber, TSymbol]) =
              if keep then TNever else t
          | TNamed (-2) "Object" [] <- target, Binary _ _ "instanceof" _ _ <- expr
          , TObject [] <- resolve env.defs t =
              if keep then target else t
          -- An enum member equals its runtime literal in comparisons,
          -- even when the reverse assignment to the enum is forbidden.
          | TEnumMember _ _ raw base <- target, Nothing <- predicate
          , actual@(TLiteral _ _) <- resolve env.defs t, sameType actual (TLiteral raw base) =
              if keep then t else TNever
          | TBoolean <- t, TLiteral value TBoolean <- target, not keep =
              TLiteral (if value == "true" then "false" else "true") TBoolean
          | assignable env.defs t target =
              if addsMembers t then (if keep then target else t)
              else if keep then t else TNever
          | keep && assignable env.defs target t = target
          | keep, TNamed (-2) "Function" [] <- target = case resolve env.defs t of
              TNonPrimitive -> target
              TObject [] -> target
              -- Retain the original generic type alongside the guard.
              TNamed _ name [] | Just (Parameter bound) <- Map.lookup name env.defs ->
                case resolve env.defs bound of
                  TInfer -> TIntersection [t, target]
                  TUnknown -> TIntersection [t, target]
                  TObject [] -> TIntersection [t, target]
                  _ -> TNever
              TIndexed _ _ _ -> TIntersection [t, target]
              _ -> TNever
          | keep, Just _ <- predicate, TObject _ <- resolve env.defs t, TObject _ <- resolve env.defs target =
              TIntersection [t, target]
          | keep = TNever
          | otherwise = t
    in case subject of
      Chain _ _ (Member _ (Optional (Identifier at name)) key)
        | keep /= assignable env.defs TUndefined target ->
          let present t = case resolve env.defs t of
                TNull -> TNever
                TUndefined -> TNever
                _ -> refineField refineOne key t
          in update at name (distribute present)
      Chain _ _ inner@(Member _ (Optional _) _)
        | Nothing <- predicate, Just path <- accessPath env inner ->
        guardPath (first inner) true path refineOne
      Chain _ _ inner | keep /= assignable env.defs TUndefined target -> reached env inner
      Identifier at name -> updateAlias at name refineOne
      Member _ _ _ -> guardRead subject refineOne
      Index _ _ _ -> guardRead subject refineOne
      _ -> env
