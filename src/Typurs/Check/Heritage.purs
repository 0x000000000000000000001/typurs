module Typurs.Check.Heritage (interfaceErrors, implementsErrors, extendsErrors, classCycles) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.Foldable (foldl)
import Typurs.Check.Bindings (sameDeclarationType, fixedField, fieldLabel)
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.ClassShape (constructSignature)
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignableMember, fieldsOf)
import Typurs.Check.Scope (Context, parentReference)
import Typurs.Check.Validation (KeyContext(..), typeErrors, objectMemberErrors, indexSignatureErrors)
import Typurs.Check.Types
import Typurs.Syntax (ClassDecl, Diagnostic, Stmt(..), Type(..), FieldKind(..))

primitive :: String -> Boolean
primitive name = A.elem name ["any", "unknown", "never", "string", "number", "boolean", "bigint", "symbol"]

-- Interfaces and implements clauses need a known set of members. A type
-- parameter, even one in scope, cannot supply that set at declaration time.
known :: Definitions -> Type -> Boolean
known defs ty = case resolve defs ty of
  TObject _ -> true
  TArray _ -> true
  TFunction _ _ _ -> true
  TIntersection ts -> A.all (known defs) ts
  TAny -> true
  _ -> false

valueOnly :: Context -> String -> Boolean
valueOnly env name = not (Map.member name env.defs) &&
  (Map.member name env.values || name == "undefined")

asType :: Int -> String -> Diagnostic
asType at name = diagnostic at 2749 ("'" <> name <> "' refers to a value, but is being used as a type here. Did you mean 'typeof " <> name <> "'?")

implementsErrors :: Context -> Type -> Array Diagnostic
implementsErrors env ty = case ty of
  TNamed at name _
    | primitive name -> [ diagnostic at 2864 ("A class cannot implement a primitive type like '" <> name <> "'. It can only implement other named object types.") ]
    | A.elem name ["null", "true", "false"] -> [ diagnostic at 2500 "A class can only implement an identifier/qualified-name with optional type arguments." ]
    | valueOnly env name -> [ asType at name ]
    | not (known env.defs ty) -> [ diagnostic at 2422 "A class can only implement an object type or intersection of object types with statically known members." ]
  _ -> typeErrors env.defs ty

interfaceErrors :: Context -> Int -> String -> Type -> Array Diagnostic
interfaceErrors env at name body
  | circular env.defs name body = [ diagnostic at 2310 ("Type '" <> name <> "' recursively references itself as a base type.") ]
  | otherwise = local body <> case Map.lookup name defs of
      Just (AliasBody _ merged first _ true) | first == at -> checkMerged merged
      _ -> []
  where
  defs = env.defs
  local = case _ of
    TObject fs -> objectMemberErrors defs InterfaceKey fs
    TIntersection ts -> A.concatMap local ts
    base@(TNamed pos key _)
      | primitive key -> [ diagnostic pos 2840 ("An interface cannot extend a primitive type like '" <> key <> "'. It can only extend other named object types.") ]
      | A.elem key ["null", "true", "false"] -> [ diagnostic pos 2499 "An interface can only extend an identifier/qualified-name with optional type arguments." ]
      | valueOnly env key -> [ asType pos key ]
      | not (known defs base) -> [ diagnostic pos 2312 "An interface can only extend an object type or intersection of object types with statically known members." ]
    base -> typeErrors defs base

  -- A reopened interface can introduce more parents or override a member
  -- inherited by an earlier declaration. Evaluate all parents together.
  parts (TIntersection ts) = A.concatMap parts ts
  parts ty = [ty]
  checkMerged merged =
    let all = parts merged
        own = A.concatMap (case _ of
          TObject fs -> map (resolveField (resolve defs)) fs
          _ -> []) all
        bases = A.filter (case _ of
          TNamed _ _ _ -> true
          _ -> false) all
        invalid base = diagnostic at 2430 ("Interface '" <> name <> "' incorrectly extends interface '" <> describeType base <> "'.")
        conflict first base key = diagnostic at 2320 ("Interface '" <> name <> "' cannot simultaneously extend types '" <>
          describeType first <> "' and '" <> describeType base <> "'.\n  Named property '" <> key <> "' of types '" <>
          describeType first <> "' and '" <> describeType base <> "' are not identical.")
        incompatible actual expected = (actual.optional && not expected.optional) || not (assignableMember defs actual.ty expected)
        add state base =
          let fields = fromMaybe [] (fieldsOf defs base)
              compareField acc field = case A.find (sameField field) own of
                Just actual -> acc { bad = acc.bad || not (isPublic field) || incompatible actual field }
                Nothing -> case A.find (sameField field <<< _.field) state.inherited of
                  Just other | fixedField field ->
                    if other.field.optional == field.optional && sameDeclarationType defs other.field.ty field.ty then acc
                    else acc { errors = A.snoc acc.errors (conflict other.base base (fieldLabel field)) }
                  Just other -> case field.kind of
                    IndexKey _ _ -> acc { bad = acc.bad || incompatible other.field field }
                    _ -> acc
                  Nothing -> acc { inherited = A.snoc acc.inherited { owner: state.owner, base, field } }
              next = foldl compareField (state { bad = false }) fields
          in next { owner = state.owner + 1, errors = if next.bad then A.snoc next.errors (invalid base) else next.errors }
        result = foldl add { owner: 0, inherited: [], bad: false, errors: [] } bases
        inherited = map (\v -> { owner: v.owner, field: v.field }) result.inherited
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
                        Just parent <- parentReference env pos name,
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
    | otherwise -> case parentReference env at name of
        Just binding ->
          let issues = binding.errors
              notConstructor = [ diagnostic at 2507 ("Type '" <> describeType binding.ty <> "' is not a constructor function type.") ]
              defs = parameters env.defs cls.params
          in issues <> case constructSignature binding.ty of
            Just (TFunction names _ _) ->
              let table = Map.insert name (AliasBody names TAny at env.level false) defs
                  access = case binding.ty of
                    TObject fs | Just {kind: AbstractClass {access: "private"} _} <- A.find isClassKey fs ->
                      [diagnostic at 2675 ("Cannot extend a class '" <> name <> "'. Class constructor is marked as private.")]
                    TObject fs | Just {kind: ClassConstructor {access: "private"}} <- A.find isClassKey fs ->
                      [diagnostic at 2675 ("Cannot extend a class '" <> name <> "'. Class constructor is marked as private.")]
                    _ -> []
              in access <> typeErrors table cls.parent
            _ | isAny binding.ty -> A.concatMap (typeErrors defs <<< _.ty) args
            _ -> notConstructor
        Nothing -> case Map.lookup name env.defs of
          Just (AliasBody _ _ _ _ true) -> [ diagnostic at 2689 ("Cannot extend an interface '" <> name <> "'. Did you mean 'implements'?") ]
          Just (AliasBody _ _ _ _ false) -> [ diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here.") ]
          _ -> case Library.global name >>= constructSignature of
            Just _ -> typeErrors env.defs cls.parent
            Nothing -> [ unknownName at name ]
  _ -> []
