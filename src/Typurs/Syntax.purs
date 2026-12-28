module Typurs.Syntax where

import Data.Map (Map)
import Data.Maybe (Maybe)
import Prelude (negate, (<))

-- Source locations are token indices. Only diagnostic rendering needs to
-- convert them to a line and UTF-16 column.
-- A second token identifies the originating expression when spans share
-- a start. Single-token diagnostics leave the site unspecified.
type Diagnostic = { at :: Int, site :: Int, code :: Int, message :: String }

data Type
  = TInfer
  | TAny
  | TUnknown
  -- Truthiness and non-null assertions remove null and undefined from
  -- unknown. The result prints as {}, but can still be a primitive.
  | TNonNullUnknown
  | TNever
  | TVoid
  | TString
  | TNonPrimitive
  | TSymbol
  | TUnique Int String
  | TTemplate String (Array TemplatePart)
  | TNumber
  | TBigInt
  | TBoolean
  | TNull
  | TUndefined
  | TLiteral String Type
  -- An ambient numeric member can have an unknown value. Keep that
  -- separate from a known literal, including the empty string and zero.
  | TEnumMember String String { constant :: Boolean, exported :: Boolean, literal :: Maybe String } Type
  | TNamed Int String (Array TypeArg)
  | TArray Type
  | TReadonlyArray Type
  | TTuple TupleInfo (Array Type)
  -- The spread token and the enclosing tuple have distinct error spans.
  | TSlot { at :: Int, start :: Int } String Boolean Boolean Type
  -- Resolution recovers to any after the validation pass reports the
  -- overflowing instantiation. Never expand a failed tuple again.
  | TTupleOverflow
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

-- An alias may contain many tuple literals. Keep each opening bracket
-- through substitutions. Inferred and library tuples have no source token.
type TupleInfo = { at :: Int, starts :: Array Int, readonly :: Boolean }

syntheticTuple :: Boolean -> Array Type -> Type
syntheticTuple readonly = TTuple { at: -1, starts: [], readonly }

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

type TemplatePart = { headAt :: Int, ty :: Type, tail :: String }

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
data FieldKind = ComputedKey Boolean Type | ComputedMethod Type | NamedKey | ReadonlyKey | MethodKey | IndexKey Boolean Type | CallKey | MergedCallKey Int | ConstructKey | ConstructorTypeKey Boolean | ClassKey
  -- A property can accept values of a different type from the one it
  -- returns. Field.ty remains its read type for structural comparisons.
  | AccessorKey { key :: Type, write :: Type, getter :: Boolean, otherAt :: Int }
  | ClassProperty String String { declaredBy :: String, readonly :: Boolean, method :: Boolean, bivariant :: Boolean, accessor :: Boolean, abstract :: Boolean, isStatic :: Boolean, write :: Type, writeAccess :: String }
  | ClassConstructor ConstructorAccess
  -- Constructor metadata follows imports and value aliases. The remaining
  -- names must be implemented by the first concrete subclass.
  | AbstractClass ConstructorAccess (Array String)
type Field = { at :: Int, numeric :: Boolean, kind :: FieldKind, name :: String, ty :: Type, optional :: Boolean }
type Param = { at :: Int, name :: String, ty :: Type, optional :: Boolean, rest :: Boolean, pattern :: Maybe Expr }
type Property = { at :: Int, numeric :: Boolean, name :: String, computed :: Type
                , keyExpr :: Maybe Expr, accessor :: String, method :: Boolean, value :: Expr }

-- A zero position denotes an inferred return type. Concise arrows have
-- an implicit return whose expression is also the diagnostic location.
type ReturnSpec = { at :: Int, async :: Boolean, generator :: Boolean, concise :: Boolean, declaration :: Boolean, dynamicThis :: Boolean, ownsNewTarget :: Boolean
                  , self :: Maybe { at :: Int, name :: String } }

-- Literals carry their raw source spelling and widened type.
data Expr
  = Literal Int String Type
  | Identifier Int String
  | Template Int TemplateExpression
  -- The implicit first argument of a tagged template invocation.
  | TemplateObject Int
  | ObjectLit Int (Array Property)
  | Spread Int Expr
  | ArrayLit Int (Array Expr)
  -- Optional guards its immediate receiver. Chain encloses all subsequent
  -- postfix operations up to the end of the chain; parentheses close it.
  | Optional Expr
  | Chain Int Boolean Expr
  | Member Int Expr String
  | Index Int Expr Expr
  | ClassExpr Int ClassDecl
  | New Int Expr (Array TypeArg) (Array Expr)
  | Call Int Expr (Array TypeArg) (Array Expr)
  | Unary Int String Expr
  -- Preserve the start of the left operand, including parentheses.
  -- Keep both operand starts. Parentheses are erased during parsing
  -- but can change the location and kind of a diagnostic.
  | Binary Int Int String Expr Expr
  | Conditional Int Expr Expr Expr
  | Arrow Int (Array TypeParam) (Array Param) Type ReturnSpec (Array Stmt)
  | Cast Int Expr Type
  | Satisfies Int Expr Type
  | Instantiation Int Expr (Array TypeArg)
  | Missing Int

-- Missing stores the token just past an uninitialized declarator. A
-- definite assignment assertion still has no initializer to emit. Tag
-- its positive end position by sign to retain both facts.
assertedEnd :: Int -> Expr
assertedEnd stop = Missing (negate stop)

declarationEnd :: Int -> Int
declarationEnd stop = if stop < 0 then negate stop else stop

definite :: Expr -> Boolean
definite (Missing stop) = stop < 0
definite _ = false

-- Both forms write the same reference. They have different source
-- starts for diagnostics on a parenthesized operand.
isUpdate :: String -> Boolean
isUpdate = case _ of
  "++" -> true
  "--" -> true
  "post++" -> true
  "post--" -> true
  _ -> false

type Decorator = { at :: Int, name :: String, value :: Expr, typeArgs :: Array TypeArg, grouped :: Boolean }

type ClassDecl =
  { at :: Int, name :: String, params :: Array TypeParam, parent :: Type
  , decorators :: Array Decorator, baseExpression :: Maybe Expr, staticBlocks :: Array { at :: Int, body :: Array Stmt }
  , implements :: Array Type, members :: Array ClassMember, ambient :: Boolean, abstract :: Boolean, hasThisType :: Boolean
  }

type ParamDecorator = { index :: Int, decorators :: Array Decorator }

type ClassMember =
  { decorators :: Array Decorator, paramDecorators :: Array ParamDecorator, start :: Int, at :: Int, name :: String, numeric :: Boolean, isStatic :: Boolean, optional :: Boolean
  -- For a parameter property, the first modifier token precedes the name.
  , parameter :: Int, access :: String, readonly :: Boolean, accessor :: String
  , abstract :: Boolean, override :: Boolean, indexKey :: Type, computed :: Type, keyExpr :: Maybe Expr
  , literalName :: Boolean, definite :: Boolean, declared :: Boolean, method :: Boolean, bivariant :: Boolean, constructor :: Boolean, ty :: Type, value :: Expr
  }

-- Truthiness diagnostics include the parentheses around a condition.
type Condition = { at :: Int, expr :: Expr }

-- Missing marks a default label. An absent catch differs from a catch
-- without a binding, whose name is empty.
type CaseClause = { at :: Int, test :: Expr, body :: Array Stmt }
type CatchClause = { at :: Int, name :: String, ty :: Type, typeAt :: Int, init :: Expr, body :: Array Stmt }

-- Var token, storage class, name, declared type, initializer.
type FunctionSpec = { signature :: ReturnSpec, overload :: Boolean, exported :: Boolean }

-- Resolved type declarations and in-scope type parameters.
data Definition = Parameter Type | StaticParameter | AliasBody (Array TypeParam) Type Int Int Boolean

-- Resolved module bindings can be attached to a lexical namespace.
-- A direct literal can be folded by a template. An inferred expression
-- may widen without being foldable. A literal annotation prevents both.
data LiteralOrigin = FixedLiteral | InferredLiteral | FreshLiteral | WidenedKey Type
  | NamespaceLiterals (Map String LiteralOrigin)

widens :: LiteralOrigin -> Boolean
widens FreshLiteral = true
widens InferredLiteral = true
widens _ = false

-- A singleton may be widened when copied to a mutable variable. Preserve
-- its origin together with its type across import and export aliases.
type Binding = { name :: String, ty :: Type, typeOnly :: Boolean, isInterface :: Boolean, params :: Array TypeParam, origin :: LiteralOrigin }

-- Preserve the declaration span for alias elision and its root for value reads.
type NamespaceAlias =
  { first :: Int, last :: Int, at :: Int, name :: String, root :: String, target :: String, exported :: Boolean }

-- Function token, name, type parameters, parameters, return type, metadata, body.
-- The final Alias flag identifies interfaces, which support declaration merging.
data Stmt
  = Var Int String String Type Expr
  | Destructure String Expr Type Expr
  | Class ClassDecl
  | Function Int String (Array TypeParam) (Array Param) Type FunctionSpec (Array Stmt)
  | ImportAlias NamespaceAlias
  | Alias Int String (Array TypeParam) TypeArg Boolean
  | Return Int Expr
  | Expression Expr
  | Block (Array Stmt)
  | If Condition (Array Stmt) (Array Stmt)
  | Loop (Array Stmt) Condition Expr (Array Stmt)
  | ForEach { ofValues :: Boolean, async :: Boolean, collectionAt :: Int } Int String Expr (Array Stmt) Expr (Array Stmt)
  | Switch Expr (Array CaseClause)
  | Try (Array Stmt) (Maybe CatchClause) (Array Stmt)
  | Throw Expr
  | Labelled Int String Stmt
  | Jump Int Boolean String
