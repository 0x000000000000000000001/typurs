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
  | TNumber
  | TBoolean
  | TNull
  | TUndefined
  | TLiteral String Type
  | TEnumMember String String String Type
  | TNamed Int String (Array TypeArg)
  | TArray Type
  | TKeyOf Type
  | TIndexed Int Type Type
  | TUnion (Array Type)
  | TIntersection (Array Type)
  | TObject (Array Field)
  | TFunction (Array TypeParam) (Array Param) Type

-- Keep source positions even for primitive type arguments. This lets a
-- constraint failure point directly at the offending argument.
type TypeArg = { at :: Int, ty :: Type }
type TypeParam =
  { name :: String, at :: Int, constraint :: Type, defaultType :: Type
  , constraintAt :: Int, defaultAt :: Int }

typeParam :: Int -> String -> TypeParam
typeParam at name =
  { at, name, constraint: TInfer, defaultType: TInfer, constraintAt: at, defaultAt: at }

-- Keep structural signatures separate from ordinary properties. Even a
-- quoted property can have an arbitrary spelling, including the empty string.
data FieldKind = NamedKey | MethodKey | IndexKey Type | CallKey | ConstructKey | ClassKey
type Field = { at :: Int, numeric :: Boolean, kind :: FieldKind, name :: String, ty :: Type, optional :: Boolean }
type Param = { at :: Int, name :: String, ty :: Type, optional :: Boolean, rest :: Boolean }
type Property = { at :: Int, numeric :: Boolean, name :: String, value :: Expr }

-- Literals carry their raw source spelling and widened type.
data Expr
  = Literal Int String Type
  | Identifier Int String
  | Template Int (Array Expr)
  | ObjectLit Int (Array Property)
  | ArrayLit Int (Array Expr)
  | Member Int Expr String
  | Index Int Expr Expr
  | New Int Expr (Array TypeArg) (Array Expr)
  | Call Int Expr (Array TypeArg) (Array Expr)
  | Unary Int String Expr
  | Binary Int String Expr Expr
  | Conditional Int Expr Expr Expr
  | Arrow Int (Array TypeParam) (Array Param) Type Int (Array Stmt)
  | Cast Int Expr Type
  | Satisfies Int Expr Type
  | Missing Int

type ClassDecl =
  { at :: Int, name :: String, params :: Array TypeParam, parent :: Type
  , implements :: Array Type, members :: Array ClassMember, ambient :: Boolean
  }

type ClassMember =
  { at :: Int, name :: String, numeric :: Boolean, isStatic :: Boolean, optional :: Boolean
  , definite :: Boolean, method :: Boolean, ty :: Type, value :: Expr
  }

-- Missing marks a default label. An absent catch differs from a catch
-- without a binding, whose name is empty.
type CaseClause = { test :: Expr, body :: Array Stmt }
type CatchClause = { at :: Int, name :: String, ty :: Type, typeAt :: Int, init :: Expr, body :: Array Stmt }

-- Var token, storage class, name, declared type, initializer.
-- Function token, name, type parameters, parameters, return type, return annotation token (0 for inferred), body.
-- The final Alias flag identifies interfaces, which support declaration merging.
data Stmt
  = Var Int String String Type Expr
  | Class ClassDecl
  | Function Int String (Array TypeParam) (Array Param) Type Int (Array Stmt)
  | Alias Int String (Array TypeParam) Type Boolean
  | Return Int Expr
  | Expression Expr
  | Block (Array Stmt)
  | If Expr (Array Stmt) (Array Stmt)
  | Loop (Array Stmt) Expr Expr (Array Stmt)
  | ForEach Boolean Int String String Type Expr (Array Stmt)
  | Switch Expr (Array CaseClause)
  | Try (Array Stmt) (Maybe CatchClause) (Array Stmt)
  | Throw Expr
  | Labelled Int String Stmt
  | Jump Int Boolean String
