module Typurs.Check.Heritage (interfaceErrors, implementsErrors, extendsErrors, classCycles) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.Foldable (foldl)
import Typurs.Check.Async as Async
import Typurs.Check.Bindings (sameDeclarationType, fixedField, fieldLabel)
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.ClassShape (constructSignature, baseConstructor, constructSignatures, mixinSignature, constructor, receiverSite)
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignable, assignableMember, fieldsOf)
import Typurs.Check.Scope (hasValue, Context, lookupParent, parentReference)
import Typurs.Check.Validation (KeyContext(..), typeErrors, objectMemberErrors, indexSignatureErrors)
import Typurs.Check.Types
import Typurs.Syntax (ClassDecl, Diagnostic, Stmt(..), Type(..), FieldKind(..))

primitive :: String -> Boolean
primitive name = A.elem name ["any", "unknown", "never", "string", "number", "boolean", "bigint", "symbol"]

-- Interfaces and implements clauses need a known set of members. A type
-- parameter, even one in scope, cannot supply that set at declaration time.
known :: Definitions -> Type -> Boolean
known defs = go 0
  where
  go d ty
    | d >= 16 = false
    | otherwise = case resolve defs ty of
        TObject _ -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        TFunction _ _ _ -> true
        TNamed (-2) name [] | Just _ <- Library.wrapper name -> true
        TNamed (-2) "Function" [] -> true
        r@(TNamed _ name [_]) | Async.recognized name && (Library.isLibrary r || not (memberDef name defs)) -> true
        TIntersection ts -> A.all (go (d + 1)) ts
        TAny -> true
        _ -> false

valueOnly :: Context -> String -> Boolean
valueOnly env name = not (memberDef name env.defs) &&
  not (A.elem name Library.typeNames) &&
  not (memberDef ("#global#" <> name) env.defs) &&
  (hasValue name env || name == "undefined")

asType :: Int -> String -> Diagnostic
asType at name = diagnostic at 2749 ("'" <> name <> "' refers to a value, but is being used as a type here. Did you mean 'typeof " <> name <> "'?")

implementsErrors :: Context -> Type -> Array Diagnostic
implementsErrors env ty = case ty of
  TNamed at name _
    | primitive name -> [ diagnostic at 2864 ("A class cannot implement a primitive type like '" <> name <> "'. It can only implement other named object types.") ]
    | A.elem name ["null", "true", "false"] -> [ diagnostic at 2500 "A class can only implement an identifier/qualified-name with optional type arguments." ]
    | memberDef ("@namespace#" <> name) env.defs && not (memberDef name env.defs) && not (A.elem name Library.typeNames) && not (memberDef ("#global#" <> name) env.defs) -> typeErrors env.defs ty
    | valueOnly env name -> [ asType at name ]
    | not (known env.defs ty) -> [ diagnostic at 2422 "A class can only implement an object type or intersection of object types with statically known members." ]
  _ -> typeErrors env.defs ty

bodyMentionsThis :: Type -> Boolean
bodyMentionsThis = case _ of
  TNamed _ "this" _ -> true
  TNamed _ _ [] -> false
  TNamed _ _ args -> A.any (bodyMentionsThis <<< _.ty) args
  TInstantiation target args -> bodyMentionsThis target || A.any (bodyMentionsThis <<< _.ty) args
  TConditional _ probe test yes no -> bodyMentionsThis probe || bodyMentionsThis test || bodyMentionsThis yes || bodyMentionsThis no
  TInference _ _ bound -> bodyMentionsThis bound
  TMapped m -> bodyMentionsThis m.keys || bodyMentionsThis m.rename || bodyMentionsThis m.value
  TTemplate _ ps -> A.any (bodyMentionsThis <<< _.ty) ps
  TKeyOf owner -> bodyMentionsThis owner
  TIndexed _ owner key -> bodyMentionsThis owner || bodyMentionsThis key
  TUnion ts -> A.any bodyMentionsThis ts
  TIntersection ts -> A.any bodyMentionsThis ts
  TTuple _ ts -> A.any bodyMentionsThis ts
  TSlot _ _ _ _ t -> bodyMentionsThis t
  TArray t -> bodyMentionsThis t
  TReadonlyArray t -> bodyMentionsThis t
  TPredicate _ _ _ _ t -> bodyMentionsThis t
  TFunction ns ps ret ->
    bodyMentionsThis ret || A.any (bodyMentionsThis <<< _.ty) ps
      || A.any (\p -> bodyMentionsThis p.constraint || bodyMentionsThis p.defaultType) ns
  TObject fs -> A.any fieldThis fs
  _ -> false
  where
  fieldThis f = bodyMentionsThis f.ty || case f.kind of
    IndexKey _ k -> bodyMentionsThis k
    ComputedKey _ k -> bodyMentionsThis k
    ComputedMethod k -> bodyMentionsThis k
    AccessorKey a -> bodyMentionsThis a.key || bodyMentionsThis a.write
    ClassProperty _ _ info -> bodyMentionsThis info.write
    _ -> false

interfaceErrors :: Context -> Int -> String -> Type -> Array Diagnostic
interfaceErrors env at name body
  | circular env.defs name body = [ diagnostic at 2310 ("Type '" <> name <> "' recursively references itself as a base type.") ]
  | otherwise =
      let localErrs = local body
          mergedErrs = case lookupDef name env.defs of
            Just (AliasBody _ merged first _ true) | first == at -> checkMerged merged
            _ -> []
      in if A.null localErrs then mergedErrs else if A.null mergedErrs then localErrs else localErrs <> mergedErrs
  where
  -- The implicit instance parameter is scoped to the interface's own
  -- members, including index signatures and methods with type parameters.
  withThisDefs _ = case lookupDef name env.defs of
    Just (AliasBody ps _ _ _ _) ->
      let self = TNamed at name (map (\p -> { at: p.at, ty: TNamed p.at p.name [] }) ps)
      in Map.insert "this" (Parameter self) env.defs
    _ -> env.defs
  hasThisQ = Set.member "this" env.cold.queries
  localDefs = if hasThisQ || bodyMentionsThis body then withThisDefs unit else env.defs
  localMany ts = go 0 []
    where
    n = A.length ts
    go i acc
      | i >= n = acc
      | otherwise = case A.index ts i of
          Nothing -> acc
          Just t ->
            let errs = local t
            in go (i + 1) (if A.null errs then acc else if A.null acc then errs else acc <> errs)
  local = case _ of
    TObject fs -> objectMemberErrors localDefs InterfaceKey fs
    TIntersection ts -> localMany ts
    base@(TNamed pos key _)
      | primitive key -> [ diagnostic pos 2840 ("An interface cannot extend a primitive type like '" <> key <> "'. It can only extend other named object types.") ]
      | A.elem key ["null", "true", "false"] -> [ diagnostic pos 2499 "An interface can only extend an identifier/qualified-name with optional type arguments." ]
      | memberDef ("@namespace#" <> key) localDefs && not (memberDef key localDefs) && not (A.elem key Library.typeNames) && not (memberDef ("#global#" <> key) localDefs) -> typeErrors localDefs base
      | valueOnly env key -> [ asType pos key ]
      | not (known localDefs base) -> [ diagnostic pos 2312 "An interface can only extend an object type or intersection of object types with statically known members." ]
    base -> typeErrors env.defs base

  -- A reopened interface can introduce more parents or override a member
  -- inherited by an earlier declaration. Evaluate all parents together.
  parts (TIntersection ts) = A.concatMap parts ts
  parts ty = [ty]
  isIndexField f = case f.kind of
    IndexKey _ _ -> true
    _ -> false
  hasAnyIndexField = A.any (case _ of
    TObject fs -> A.any isIndexField fs
    _ -> false)
  checkMerged merged =
    let all = case merged of
          TIntersection _ -> parts merged
          _ -> [merged]
        hasBase = A.any (case _ of
          TNamed _ _ _ -> true
          _ -> false) all
    in if not hasBase && not (hasAnyIndexField all) then []
       else
    let defs = if hasBase || hasThisQ || bodyMentionsThis merged then withThisDefs unit else env.defs
        normalizeReceiverTy = case _ of
          TFunction ns ps (TNamed site _ _) | site == receiverSite -> TFunction ns ps (TNamed (-1) "this" [])
          TIntersection ts -> TIntersection (map normalizeReceiverTy ts)
          TNamed site _ _ | site == receiverSite -> TNamed (-1) "this" []
          other -> other
        normalizeThisField f = f { ty = normalizeReceiverTy f.ty }
        allOwn = A.concatMap (case _ of
          TObject fs -> map (normalizeThisField <<< resolveField (resolve defs)) fs
          _ -> []) all
        inheritedFrom f = case f.kind of
          ClassProperty _ _ info | info.declaredBy /= name && info.declaredBy /= "" -> Just info.declaredBy
          _ -> Nothing
        own = A.filter (\f -> case inheritedFrom f of
          Just _ -> false
          Nothing -> true) allOwn
        interfaceBases = if not hasBase then [] else A.filter (case _ of
          TNamed _ _ _ -> true
          _ -> false) all
        classOwners = if A.null interfaceBases then []
                      else A.nub (A.mapMaybe inheritedFrom allOwn)
        classParents = map (\owner ->
          { base: TNamed at owner []
          , fromClass: true
          , classFields: Just (A.filter (\f -> inheritedFrom f == Just owner) allOwn)
          }) classOwners
        bases = classParents <>
                map (\b -> { base: b, fromClass: false, classFields: Nothing }) interfaceBases
        invalid base = diagnostic at 2430 ("Interface '" <> name <> "' incorrectly extends interface '" <> describeType base <> "'.")
        conflict first base key = diagnostic at 2320 ("Interface '" <> name <> "' cannot simultaneously extend types '" <>
          describeType first <> "' and '" <> describeType base <> "'.\n  Named property '" <> key <> "' of types '" <>
          describeType first <> "' and '" <> describeType base <> "' are not identical.")
        incompatible actual expected = (actual.optional && not expected.optional) || not (assignableMember defs actual.ty expected)
        -- Public declarations can coincide structurally. Two inherited
        -- non-public members are the same only when neither path
        -- redeclares the original symbol.
        sameVisibility a b = case a.kind, b.kind of
          ClassProperty _ left x, ClassProperty _ right y | left /= "public" ->
            left == right && x.declaredBy == y.declaredBy
          _, _ -> isPublic a && isPublic b
        identical a b = sameVisibility a b && a.optional == b.optional &&
          isReadonly a == isReadonly b && sameDeclarationType defs (optional a.optional a.ty) (optional b.optional b.ty)
        simpleNameKey f = case f.kind of
          NamedKey -> Just f.name
          ReadonlyKey -> Just f.name
          MethodKey -> Just f.name
          ClassProperty _ acc _ | acc /= "private-id" -> Just f.name
          AccessorKey a | inferred a.key -> Just f.name
          _ -> Nothing
        ownByName = if not hasBase || A.length own < 16 then Map.empty
                    else A.foldl (\m f -> case simpleNameKey f of
                      Just k -> Map.insertWith (<>) k [f] m
                      Nothing -> m) Map.empty own
        lookupOwn field = case simpleNameKey field of
          Just k | not (Map.isEmpty ownByName) ->
            A.filter (sameField field) (fromMaybe [] (Map.lookup k ownByName))
          _ -> A.filter (sameField field) own
        add state { base, fromClass, classFields } =
          let fields = case classFields of
                Just fs -> fs
                Nothing -> map normalizeThisField (fromMaybe [] (fieldsOf defs base))
              -- Own call and construct signatures add overloads. They
              -- never replace or constrain inherited signatures.
              compareField acc field | isCall field || isConstruct field = acc
              compareField acc field = case lookupOwn field of
                [actual] ->
                  if fromClass then acc
                  else acc { bad = acc.bad || not (isPublic field) || incompatible actual field }
                matches | not (A.null matches) ->
                  if fromClass then acc
                  else
                    let isMethod f = case f.kind of
                          MethodKey -> true
                          ClassProperty _ _ info -> info.method
                          _ -> false
                        failed =
                          if A.all isMethod matches then
                            case A.head matches of
                              Just first -> incompatible (first { optional = A.all _.optional matches, ty = intersectTypes (map _.ty matches) }) field
                              Nothing -> false
                          else A.any (\actual -> incompatible actual field) matches
                    in acc { bad = acc.bad || not (isPublic field) || failed }
                _ ->
                  let found = case simpleNameKey field of
                        Just k -> Map.lookup k state.inheritedByName >>= A.find (sameField field <<< _.field)
                        Nothing -> A.find (sameField field <<< _.field) state.inherited
                  in case found of
                    Just other | fixedField field ->
                      if identical other.field field then
                        let record e = if sameField field e.field && not (A.elem state.owner e.owners)
                                       then e { owners = A.snoc e.owners state.owner } else e
                            byName' = case simpleNameKey field of
                              Just k -> Map.update (Just <<< map record) k acc.inheritedByName
                              Nothing -> acc.inheritedByName
                        in acc { inherited = map record acc.inherited, inheritedByName = byName' }
                      else acc { errors = A.snoc acc.errors (conflict other.base base (fieldLabel field)) }
                    Just other -> case field.kind of
                      IndexKey _ _ -> acc { bad = acc.bad || (not fromClass && incompatible other.field field) }
                      _ -> acc
                    Nothing ->
                      let entry = { owners: [state.owner], base, field }
                          byName' = case simpleNameKey field of
                            Just k -> Map.insertWith (<>) k [entry] acc.inheritedByName
                            Nothing -> acc.inheritedByName
                      in acc { inherited = A.snoc acc.inherited entry, inheritedByName = byName' }
              next = foldl compareField (state { bad = false }) fields
          in next { owner = state.owner + 1, errors = if next.bad && not fromClass then A.snoc next.errors (invalid base) else next.errors }
        result = if not hasBase then { owner: 0, inherited: [], inheritedByName: Map.empty, bad: false, errors: [] }
                 else foldl add { owner: 0, inherited: [], inheritedByName: Map.empty, bad: false, errors: [] } bases
        inherited = map (\v -> { owners: v.owners, field: v.field }) result.inherited
        -- A redeclared property is one symbol for index compatibility.
        indexed = case merged of
          TIntersection _ -> A.nubByEq (\a b -> isNamed a && sameField a b) own
          _ -> own
    in result.errors <> indexSignatureErrors defs at indexed inherited

-- Resolve the value side of each base after prebinding the whole scope.
-- Only the declarations on the cycle participate. A class deriving from
-- one of those classes must not be reported just for reaching a cycle.
classCycles :: Context -> Array Stmt -> Array Diagnostic
classCycles env statements = case unit of
  _ | not (A.any derived statements) -> []
    | otherwise ->
      let edge table = case _ of
            Class cls | TNamed pos name _ <- cls.parent,
                        Just parent <- lookupParent false env cls.ambient pos name,
                        Just (TFunction _ _ (TNamed at owner _)) <- constructSignature parent.ty ->
              let local = fromMaybe owner (A.last (split (Pattern "#") owner))
              in Map.insert cls.at { name: cls.name, target: at, local } table
            _ -> table
          graph = foldl edge Map.empty statements
          follow path acc at = case Map.lookup at graph of
            Just step
              | Set.member at acc.seen -> acc
              | A.elem at path ->
                  let cycle = A.cons at (A.takeWhile (_ /= at) path)
                  in acc { circular = Set.union acc.circular (Set.fromFoldable cycle) }
              | Just next <- Map.lookup step.target graph, next.name == step.local ->
                  let nextState = follow (A.cons at path) acc step.target
                  in nextState { seen = Set.insert at nextState.seen }
            _ -> acc
          visited = foldl (follow []) { seen: Set.empty, circular: Set.empty } (Map.keys graph)
          issue at = case Map.lookup at graph of
            Just cls -> Just (diagnostic at 2506 ("'" <> cls.name <> "' is referenced directly or indirectly in its own base expression."))
            _ -> Nothing
      in A.mapMaybe issue (Set.toUnfoldable visited.circular)
  where
  derived (Class cls) = not (inferred cls.parent)
  derived _ = false

-- Class heritage is a runtime expression. Its constructor may be bound to a
-- different identifier, or be a value with no entry in the type namespace.
extendsErrors :: Context -> ClassDecl -> Array Diagnostic
extendsErrors env cls = case cls.parent of
  TNamed at name args
    | name == cls.name -> [ diagnostic cls.at 2506 ("'" <> name <> "' is referenced directly or indirectly in its own base expression.") ]
    | name == "null" -> []
    | A.elem name ["true", "false", "undefined"] -> [ diagnostic at 2507 ("Type '" <> name <> "' is not a constructor function type.") ]
    | primitive name -> [ diagnostic at 2863 ("A class cannot extend a primitive type like '" <> name <> "'. Classes can only extend constructable values.") ]
    | otherwise -> case parentReference env cls.ambient at name of
        Just binding
          | A.any (\e -> e.code == 2708 || e.code == 2339) binding.errors
          , Just (AliasBody _ _ _ _ true) <- lookupType env.defs name ->
              [ diagnostic at 2689 ("Cannot extend an interface '" <> name <> "'. Did you mean 'implements'?") ]
        Just binding ->
          -- A declaration references the constructor's type without
          -- evaluating its value at the declaration site.
          let issues = if cls.ambient then A.filter (\d -> not (A.elem d.code [2448, 2449, 2450, 2454])) binding.errors
                       else binding.errors
              notConstructor _ = [ diagnostic at 2507 ("Type '" <> describeType binding.ty <> "' is not a constructor function type.") ]
              defs = parameters env.defs cls.params
              actual = baseConstructor defs cls binding.ty
              mixin = case resolve defs binding.ty of
                TNamed _ key _ | Just (Parameter _) <- lookupDef key defs -> true
                _ -> false
              validMixin = case constructSignatures actual, constructor cls of
                [base], Nothing -> mixinSignature defs base
                [base], Just own -> mixinSignature defs base && mixinSignature defs own.ty
                _, _ -> false
          in issues <> case constructSignature actual of
            Just (TFunction names _ result) ->
              let table = Map.insert name (AliasBody names TAny at env.level false) defs
                  accessibleOwner owner =
                    owner == env.cold.className || A.any (\e -> e.name == owner) env.cold.enclosingClasses
                  privateOwner f = case f.kind of
                    AbstractClass info _ | info.access == "private" && not (accessibleOwner info.owner) -> Just info.owner
                    ClassConstructor info | info.access == "private" && not (accessibleOwner info.owner) -> Just info.owner
                    _ -> Nothing
                  access = case actual of
                    TObject fs | Just owner <- A.head (A.mapMaybe privateOwner fs) ->
                      [diagnostic at 2675 ("Cannot extend a class '" <> fromMaybe owner (A.last (split (Pattern "#") owner)) <> "'. Class constructor is marked as private.")]
                    _ -> []
                  instanceResult ns ty = substitute (instantiate ns (map _.ty args)) ty
                  initial = instanceResult names result
                  mentionsSelf = case _ of
                    TNamed _ n xs -> n == cls.name || A.any (mentionsSelf <<< _.ty) xs
                    TArray t -> mentionsSelf t
                    TReadonlyArray t -> mentionsSelf t
                    TUnion ts -> A.any mentionsSelf ts
                    TIntersection ts -> A.any mentionsSelf ts
                    TIndexed _ a b -> mentionsSelf a || mentionsSelf b
                    _ -> false
                  indexesParam targetNames = case _ of
                    TIndexed _ (TNamed _ pName []) _ -> A.elem pName targetNames
                    TNamed _ _ xs -> A.any (indexesParam targetNames <<< _.ty) xs
                    TUnion ts -> A.any (indexesParam targetNames) ts
                    TIntersection ts -> A.any (indexesParam targetNames) ts
                    _ -> false
                  selfParams = A.catMaybes (A.zipWith (\p a -> if mentionsSelf a.ty then Just p.name else Nothing) names args)
                  circularDefault = if not (A.null selfParams) && A.any (\p -> indexesParam selfParams p.defaultType) (A.drop (A.length args) names)
                    then [diagnostic cls.at 2310 ("Type '" <> cls.name <> "' recursively references itself as a base type.")]
                    else []
                  different (TFunction ns _ ty) =
                    let other = instanceResult ns ty
                    in not (sameType initial other || assignable defs initial other && assignable defs other initial)
                  different _ = false
                  overloads = case A.uncons (constructSignatures actual) of
                    Just {tail} | not mixin && A.any different tail ->
                      [diagnostic at 2510 "Base constructors must all have the same return type."]
                    _ -> []
                  -- Constructor signatures, unlike class declarations,
                  -- report a missing instantiation at the base expression.
                  classType = case actual of
                    TObject fs -> A.any isClassKey fs
                    _ -> false
                  arguments = typeErrors table cls.parent
                  shape depth t | depth >= 64 = true
                  shape depth t = case apparent defs t of
                    TNever -> false
                    TUnknown -> false
                    TNull -> false
                    TUndefined -> false
                    TString -> false
                    TNumber -> false
                    TBoolean -> false
                    TSymbol -> false
                    TVoid -> false
                    TLiteral _ _ -> false
                    TUnion _ -> false
                    TIntersection ts -> A.all (shape (depth + 1)) ts
                    _ -> true
                  invalid
                    | not (shape 0 initial) = [diagnostic at 2509 ("Base constructor return type '" <> describeType result <> "' is not an object type or intersection of object types with statically known members.")]
                    | mixin && not validMixin = [diagnostic cls.at 2545 "A mixin class must have a constructor with a single rest parameter of type 'any[]'."]
                    | otherwise = []
              in if not classType && A.any (\d -> d.code == 2314 || d.code == 2315 || d.code == 2707) arguments then
                   [diagnostic at 2508 "No base constructor has the specified number of type arguments."]
                 else circularDefault <> invalid <> access <> overloads <> arguments
            _ | TNull <- actual -> []
            _ | isAny binding.ty -> A.concatMap (typeErrors defs <<< _.ty) args
            _ -> notConstructor unit
        Nothing -> case Library.parent name >>= constructSignature of
          Just _ | name == "Array" && A.null args -> []
          Just _ -> typeErrors (parameters env.defs cls.params) cls.parent
          Nothing -> case lookupDef name env.defs of
            Just (AliasBody _ _ _ _ true) -> [ diagnostic at 2689 ("Cannot extend an interface '" <> name <> "'. Did you mean 'implements'?") ]
            Just (AliasBody _ _ _ _ false) -> [ diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here.") ]
            _ -> A.cons (unknownName at name) (A.concatMap (typeErrors (parameters env.defs cls.params) <<< _.ty) args)
  _ -> []
