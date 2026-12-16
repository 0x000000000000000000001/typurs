module Typurs.Check.Heritage (interfaceErrors, implementsErrors, extendsErrors) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Typurs.Check.ClassShape (constructSignature)
import Typurs.Check.Library as Library
import Typurs.Check.Relation (assignable, fieldsOf)
import Typurs.Check.Scope (Context, readValue)
import Typurs.Check.Validation (typeErrors)
import Typurs.Check.Types
import Typurs.Syntax (ClassDecl, Diagnostic, Type(..))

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
  | otherwise = case body of
      TIntersection parts -> case A.unsnoc parts of
        Just {init, last: TObject fields} ->
          let defs = env.defs
              conflict base f = case A.find (sameField f) (fromMaybe [] (fieldsOf defs base)) of
                Nothing -> false
                Just expected -> (f.optional && not expected.optional) || not (assignable defs f.ty expected.ty)
              check base = case base of
                TNamed pos key _
                  | primitive key -> [ diagnostic pos 2840 ("An interface cannot extend a primitive type like '" <> key <> "'. It can only extend other named object types.") ]
                  | A.elem key ["null", "true", "false"] -> [ diagnostic pos 2499 "An interface can only extend an identifier/qualified-name with optional type arguments." ]
                  | valueOnly env key -> [ asType pos key ]
                  | not (known defs base) -> [ diagnostic pos 2312 "An interface can only extend an object type or intersection of object types with statically known members." ]
                  | A.any (conflict base) fields -> [ diagnostic at 2430 ("Interface '" <> name <> "' incorrectly extends interface '" <> render base <> "'.") ]
                _ -> typeErrors defs base
          in A.concatMap check init <> typeErrors defs (TObject fields)
        _ -> typeErrors env.defs body
      _ -> typeErrors env.defs body

-- Class heritage is a runtime expression. Its constructor may be bound to a
-- different identifier, or be a value with no entry in the type namespace.
extendsErrors :: Context -> ClassDecl -> Array Diagnostic
extendsErrors env cls = case cls.parent of
  TNamed at name args
    | name == cls.name -> [ diagnostic cls.at 2506 ("'" <> name <> "' is referenced directly or indirectly in its own base expression.") ]
    | name == "null" -> []
    | A.elem name ["true", "false", "undefined"] -> [ diagnostic at 2507 ("Type '" <> name <> "' is not a constructor function type.") ]
    | primitive name -> [ diagnostic at 2863 ("A class cannot extend a primitive type like '" <> name <> "'. Classes can only extend constructable values.") ]
    | otherwise -> case Map.lookup name env.values of
        Just binding ->
          let issues = (readValue env at name).errors
              notConstructor = [ diagnostic at 2507 ("Type '" <> render binding.ty <> "' is not a constructor function type.") ]
              defs = parameters env.defs cls.params
          in issues <> case constructSignature binding.ty of
            Just (TFunction names _ _) ->
              let table = Map.insert name (AliasBody names TAny at env.level false) defs
              in typeErrors table cls.parent
            _ | isAny binding.ty -> A.concatMap (typeErrors defs <<< _.ty) args
            _ -> notConstructor
        Nothing -> case Map.lookup name env.defs of
          Just (AliasBody _ _ _ _ true) -> [ diagnostic at 2689 ("Cannot extend an interface '" <> name <> "'. Did you mean 'implements'?") ]
          Just (AliasBody _ _ _ _ false) -> [ diagnostic at 2693 ("'" <> name <> "' only refers to a type, but is being used as a value here.") ]
          _ -> case Library.global name >>= constructSignature of
            Just _ -> typeErrors env.defs cls.parent
            Nothing -> [ unknownName at name ]
  _ -> []
