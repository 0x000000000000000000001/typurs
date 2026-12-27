module Typurs.Check.LiteralOrigin (fresh, wideningNames) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.Check.Operators as Operators
import Typurs.Check.Scope (findValue, Context, literalOrigin)
import Typurs.Check.Types (inferred)
import Typurs.Syntax (Expr(..), LiteralOrigin(..), Stmt(..), Type(..), widens)

-- Plain interpolations fold fresh string and numeric literals. A literal
-- retained by a type annotation or assertion instead needs a literal context.
fresh :: Context -> Expr -> Type -> Boolean
fresh env value ty = case ty of
  TLiteral _ TString -> source
  TLiteral _ TNumber -> source
  TLiteral _ TBigInt -> source
  TEnumMember _ _ _ _ -> source
  TUnion ts | not (A.null ts) && A.all isFreshAtom ts -> unionSource value
  _ -> false
  where
  isFreshAtom = case _ of
    TLiteral _ _ -> true
    TEnumMember _ _ _ _ -> true
    TNull -> true
    TUndefined -> true
    _ -> false
  source = literalSource reference value
  unionSource = case _ of
    Conditional _ _ yes no -> unionSource yes && unionSource no
    Binary _ _ op lhs rhs | op == "||" || op == "??" -> case lhs of
      Identifier _ name | Just { ty: lt@(TLiteral _ _) } <- findValue name env ->
        unionSource (if Operators.reaches Map.empty op lt then rhs else lhs)
      _ -> unionSource lhs && unionSource rhs
    expr -> literalSource reference expr
  reference (Identifier _ name) = case findValue name env of
    Just { origin: FreshLiteral } -> true
    _ -> false
  reference (Member _ _ _) | TEnumMember _ _ _ _ <- ty = true
  reference (Index _ _ _) | TEnumMember _ _ _ _ <- ty = true
  reference member@(Member _ _ _) = case literalOrigin env member of
    Just FreshLiteral -> true
    _ -> false
  reference _ = false

-- Both a template expression and an emitted declaration distinguish
-- inferred constants from literal types fixed by an assertion.
literalSource :: (Expr -> Boolean) -> Expr -> Boolean
literalSource known = case _ of
  Literal _ _ _ -> true
  Template _ _ -> true
  Unary _ "-" (Literal _ _ TNumber) -> true
  Unary _ "-" (Literal _ _ TBigInt) -> true
  expr -> known expr

-- An initializer lets a mutable copy widen. Literal annotations and const
-- assertions pin the type instead. Track this distinction through local
-- bindings before erasing the private declarations that supplied them.
type LiteralSources =
  { names :: Set.Set String
  , fields :: Set.Set { owner :: String, isStatic :: Boolean, name :: String }
  }

widening :: (String -> Maybe Type) -> (Expr -> Boolean) -> LiteralSources -> Expr -> Boolean
widening lookup imported sources = go
  where
  go expr = literalSource origin expr
  origin = case _ of
    -- These expressions preserve widening in declarations even though
    -- an uncontextualized template cannot fold them as plain literals.
    Unary _ "nonNull" value -> go value
    Satisfies _ value _ -> go value
    Instantiation _ value _ -> go value
    Conditional _ _ yes no -> go yes && go no
    Binary _ _ "=" _ value -> go value
    term@(Identifier _ name) -> Set.member name sources.names || imported term
    term@(Member _ _ _) | imported term -> true
    term@(Index _ _ _) -> imported term
    Member _ (Identifier _ owner) name -> Set.member { owner, name, isStatic: true } sources.fields
    Member _ (New _ (Identifier _ owner) _ _) name -> Set.member { owner, name, isStatic: false } sources.fields
    Binary _ _ op lhs rhs | op == "??" || op == "||" || op == "&&" -> case lhs of
      Identifier _ name | Just ty@(TLiteral _ _) <- lookup name ->
        go (if Operators.reaches Map.empty op ty then rhs else lhs)
      _ -> go lhs && go rhs
    -- A directly inferred, unconstrained return parameter carries the
    -- literal origin of its arguments. Explicit type arguments do not.
    Call _ (Identifier _ name) [] args
      | Just (TFunction params slots (TNamed _ result [])) <- lookup name
      , A.any (\t -> t.name == result && t.modifier == "" && inferred t.constraint) params ->
        let direct slot = case slot.ty of
              TNamed _ n [] -> n == result
              _ -> false
            inputs = A.catMaybes (A.zipWith (\slot arg -> if direct slot then Just arg else Nothing) slots args)
        in not (A.null inputs) && A.all go inputs
    _ -> false

wideningNames :: Context -> Array Stmt -> Set.Set String
wideningNames env statements = (foldl remember { names: Set.empty, fields: Set.empty } statements).names
  where
  lookup name = map _.ty (findValue name env)
  imported term = case term of
    Identifier _ name | Just b <- findValue name env, b.level == env.level && b.storage /= "import" -> false
    _ -> case literalOrigin env term of
      Just source -> widens source
      _ -> false
  remember sources = case _ of
    Var _ storage name TInfer value
      | storage == "const" || storage == "ambient" -> case lookup name of
          Just (TLiteral _ _) | widening lookup imported sources value ->
            sources { names = Set.insert name sources.names }
          Just (TEnumMember _ _ _ _) | (case value of
            Member _ _ _ -> true
            Index _ _ _ -> true
            _ -> widening lookup imported sources value) ->
            sources { names = Set.insert name sources.names }
          Just (TUnion ts) | not (A.null ts)
            , A.all (\u -> case u of
                TLiteral _ _ -> true
                TEnumMember _ _ _ _ -> true
                _ -> false) ts
            , widening lookup imported sources value ->
            sources { names = Set.insert name sources.names }
          _ -> sources
    Class cls ->
      let field fields m
            | m.readonly && inferred m.ty && widening lookup imported sources m.value =
                Set.insert { owner: cls.name, name: m.name, isStatic: m.isStatic } fields
            | otherwise = fields
      in sources { fields = foldl field sources.fields cls.members }
    _ -> sources
