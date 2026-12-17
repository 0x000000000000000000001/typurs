module Typurs.Syntax where

import Data.Maybe (Maybe)

-- Source locations are token indices. Only diagnostic rendering needs to
-- convert them to a line and UTF-16 column.
type Diagnostic = { at :: Int, code :: Int, message :: String }

data Type
  = TInfer
  | TAny
  | TUnknown
  | TNever
  | TVoid
  | TString
  | TNonPrimitive
  | TSymbol
  | TUnique Int String
  | TTemplate String (Array TemplatePart)
  | TNumber
  | TBoolean
  | TNull
  | TUndefined
  | TLiteral String Type
  | TEnumMember String String String Type
  | TNamed Int String (Array TypeArg)
  | TArray Type
  | TReadonlyArray Type
  | TTuple Boolean (Array Type)
  -- A tuple element with a label, optional marker or rest modifier.
  | TSlot Int String Boolean Boolean Type
  | TInstantiation Type (Array TypeArg)
  | TQuery Int String (Array String)
  | TKeyOf Type
  | TIndexed Int Type Type
  -- Substitution retains the binder for distributive conditional types.
  | TConditional String Type Type Type Type
  | TInference Int String Type
  | TMapped Mapped
  | TUnion (Array Type)
  | TIntersection (Array Type)
  | TObject (Array Field)
  -- Only a signature result can name a predicate. Keep the parameter
  -- position for calls through aliases with different parameter names.
  -- A missing target represents a bare truth assertion (asserts x).
  | TPredicate Int String Int Boolean Type
  | TFunction (Array TypeParam) (Array Param) Type

-- Keep source positions even for primitive type arguments. This lets a
-- constraint failure point directly at the offending argument.
-- Modifier spellings distinguish addition, removal and preservation.
type Mapped =
  { at :: Int, name :: String, keys :: Type, rename :: Type, renameAt :: Int, value :: Type
  , readonly :: String, optional :: String }

-- Keep the source delimiters so a non-literal substitution can still
-- produce a template literal type at checking time.
type TemplateExpression =
  { head :: String, tails :: Array String, values :: Array Expr, literal :: Maybe String }

type TemplatePart = { ty :: Type, tail :: String }

type TypeArg = { at :: Int, ty :: Type }
type TypeParam =
  { name :: String, at :: Int, constraint :: Type, defaultType :: Type
  , modifier :: String, constraintAt :: Int, defaultAt :: Int }

typeParam :: Int -> String -> TypeParam
typeParam at name =
  { at, name, constraint: TInfer, defaultType: TInfer, modifier: "", constraintAt: at, defaultAt: at }

-- A subclass inherits access to protected constructors in its ancestry,
-- even when an intermediate subclass declares a public constructor.
type ConstructorAccess = { owner :: String, access :: String, protectedOwners :: Array String }

-- Keep structural signatures separate from ordinary properties. Even a
-- quoted property can have an arbitrary spelling, including the empty string.
data FieldKind = ComputedKey Boolean Type | ComputedMethod Type | NamedKey | ReadonlyKey | MethodKey | IndexKey Boolean Type | CallKey | ConstructKey | ClassKey
  | ClassProperty String String { readonly :: Boolean, method :: Boolean, accessor :: Boolean, abstract :: Boolean, isStatic :: Boolean }
  | ClassConstructor ConstructorAccess
  -- Constructor metadata follows imports and value aliases. The remaining
  -- names must be implemented by the first concrete subclass.
  | AbstractClass ConstructorAccess (Array String)
type Field = { at :: Int, numeric :: Boolean, kind :: FieldKind, name :: String, ty :: Type, optional :: Boolean }
type Param = { at :: Int, name :: String, ty :: Type, optional :: Boolean, rest :: Boolean, pattern :: Maybe Expr }
type Property = { at :: Int, numeric :: Boolean, name :: String, computed :: Type, method :: Boolean, value :: Expr }

-- A zero position denotes an inferred return type. Concise arrows have
-- an implicit return whose expression is also the diagnostic location.
type ReturnSpec = { at :: Int, async :: Boolean, generator :: Boolean, concise :: Boolean, dynamicThis :: Boolean }

-- Literals carry their raw source spelling and widened type.
data Expr
  = Literal Int String Type
  | Identifier Int String
  | Template Int TemplateExpression
  | ObjectLit Int (Array Property)
  | Spread Int Expr
  | ArrayLit Int (Array Expr)
  -- Optional guards its immediate receiver. Chain encloses all subsequent
  -- postfix operations up to the end of the chain; parentheses close it.
  | Optional Expr
  | Chain Int Boolean Expr
  | Member Int Expr String
  | Index Int Expr Expr
  | New Int Expr (Array TypeArg) (Array Expr)
  | Call Int Expr (Array TypeArg) (Array Expr)
  | Unary Int String Expr
  -- Preserve the start of the left operand, including parentheses.
  | Binary Int String Expr Expr
  | Conditional Int Expr Expr Expr
  | Arrow Int (Array TypeParam) (Array Param) Type ReturnSpec (Array Stmt)
  | Cast Int Expr Type
  | Satisfies Int Expr Type
  | Missing Int

type ClassDecl =
  { at :: Int, name :: String, params :: Array TypeParam, parent :: Type
  , implements :: Array Type, members :: Array ClassMember, ambient :: Boolean, abstract :: Boolean
  }

type ClassMember =
  { at :: Int, name :: String, numeric :: Boolean, isStatic :: Boolean, optional :: Boolean
  , access :: String, readonly :: Boolean, accessor :: String
  , abstract :: Boolean, override :: Boolean, indexKey :: Type, computed :: Type
  , definite :: Boolean, declared :: Boolean, method :: Boolean, ty :: Type, value :: Expr
  }

-- Truthiness diagnostics include the parentheses around a condition.
type Condition = { at :: Int, expr :: Expr }

-- Missing marks a default label. An absent catch differs from a catch
-- without a binding, whose name is empty.
type CaseClause = { test :: Expr, body :: Array Stmt }
type CatchClause = { at :: Int, name :: String, ty :: Type, typeAt :: Int, init :: Expr, body :: Array Stmt }

-- Var token, storage class, name, declared type, initializer.
-- Function token, name, type parameters, parameters, return type, return metadata, body.
-- The final Alias flag identifies interfaces, which support declaration merging.
data Stmt
  = Var Int String String Type Expr
  | Destructure String Expr Type Expr
  | Class ClassDecl
  | Function Int String (Array TypeParam) (Array Param) Type ReturnSpec (Array Stmt)
  | ImportAlias Int String String
  | Alias Int String (Array TypeParam) Type Boolean
  | Return Int Expr
  | Expression Expr
  | Block (Array Stmt)
  | If Condition (Array Stmt) (Array Stmt)
  | Loop (Array Stmt) Condition Expr (Array Stmt)
  | ForEach { ofValues :: Boolean, async :: Boolean } Int String String Type Expr (Array Stmt)
  | Switch Expr (Array CaseClause)
  | Try (Array Stmt) (Maybe CatchClause) (Array Stmt)
  | Throw Expr
  | Labelled Int String Stmt
  | Jump Int Boolean String
