module Typurs.Check.Evolving (begin, receiver, direct, slot, append, update, merge, loop) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.Literal (unquote)
import Typurs.Check.Relation (assignable)
import Typurs.Check.Scope (findValue, putValue, ArrayState(..), Binding, Context, Typed, arrayDepthErrors, put)
import Typurs.Check.Types (inferred, isAny, union, widen)
import Typurs.Syntax (Expr(..), Type(..))

-- An inferred local [] collects element evidence until a whole-array
-- assignment replaces it. The empty evidence set is distinct from an
-- explicitly declared never[] and from a fixed array obtained by aliasing.
begin :: Int -> String -> Type -> Expr -> Context -> Context
begin at name TInfer (ArrayLit _ []) env = case findValue name env of
  Just b | b.at == at -> put env name (b { arrayState = Growing 0 Map.empty, ty = TArray TNever, declared = TArray TAny })
  _ -> env
begin _ _ _ _ env = env

growing :: Context -> Expr -> Maybe Binding
growing env (Identifier _ name)
  | Set.isEmpty env.cold.evolvingOwners = Nothing
  | not (Set.member name env.cold.evolvingOwners) = Nothing
  | otherwise = case findValue name env of
      Just b -> case b.arrayState of
        Growing _ _ -> Just b
        Incomplete -> Just b
        _ -> Nothing
      Nothing -> Nothing
growing _ _ = Nothing

-- The receiver of a direct insertion is a write target. Other reads,
-- including reads of the arguments themselves, use the flow type.
receiver :: Context -> Expr -> Maybe Typed
receiver env obj = map (\b -> { ty: TArray TUnknown, errors: arrayDepthErrors b }) (growing env obj)

insertion :: String -> Boolean
insertion method = method == "push" || method == "unshift"

append :: Context -> Expr -> Maybe Typed
append env (Member _ obj name) | insertion name = receiver env obj
append _ _ = Nothing

-- The local is a definite array and these are definite members. Strip
-- optional boundaries only on the direct receiver and insertion method.
direct :: Context -> Expr -> Maybe Expr
direct env expr =
  let unwrap (Optional x) = x
      unwrap x = x
      member (Member at obj name) | Just _ <- growing env (unwrap obj) = Just (Member at (unwrap obj) name)
      member _ = Nothing
  in case expr of
    Call at callee types args -> case member (unwrap callee) of
      Just fn@(Member _ _ name) | insertion name -> Just (Call at fn types args)
      _ -> Nothing
    Member _ _ "length" -> member expr
    _ -> Nothing

-- A write to a stable index supplies a flow fact for that index, in
-- addition to its contribution to the aggregate element type. The fact
-- belongs to the original variable and does not transfer to aliases.
keyOf :: Context -> Expr -> Type -> Maybe String
keyOf env key ty = case ty, key of
  TLiteral raw TNumber, _ -> Just raw
  TLiteral raw TString, _ -> Just (unquote raw)
  _, Identifier _ name | Just b <- findValue name env, b.storage == "const" || b.storage == "ambient" ->
    Just ("@" <> show b.at)
  _, _ -> Nothing

slot :: Context -> Expr -> Expr -> Type -> Maybe Type
slot env obj key ty = case growing env obj of
  Just b | b.fn == env.fn, Growing _ slots <- b.arrayState -> keyOf env key ty >>= flip Map.lookup slots
  _ -> Nothing

update :: (Context -> Expr -> Typed) -> Context -> Expr -> Maybe Context
update infer env value
  | Set.isEmpty env.cold.evolvingOwners = Nothing
  | otherwise =
  let add obj@(Identifier _ name) index args = case growing env obj of
        Just b | Growing depth slots <- b.arrayState, b.fn == env.fn, TArray old <- b.ty ->
          let element (TUnion ts) = union (map element ts)
              element t = widen t
              values = map (\arg -> (infer env arg).ty) args
              ty = TArray (union (A.cons old (map element values)))
              facts = case index, A.head values of
                Just key, Just t -> Map.insert key (case t of
                  TLiteral _ TBoolean -> t
                  _ -> element t) slots
                _, _ -> slots
          in Just (put env name (b { ty = ty, arrayState = Growing (depth + 1) facts }))
        _ -> Nothing
      add _ _ _ = Nothing
  in case value of
    Call _ (Member _ obj name) _ args | insertion name -> add obj Nothing args
    Binary _ _ "=" (Index _ obj key) rhs | Just _ <- growing env obj
      , index <- (infer env key).ty, assignable env.defs index TNumber -> add obj (keyOf env key index) [rhs]
    Binary _ _ "=" (Identifier _ name) rhs -> case findValue name env of
      Just b -> case b.arrayState of
        Ordinary -> Nothing
        _ | b.storage /= "const", b.fn == env.fn ->
          let ty = (infer env rhs).ty
          in if assignable env.defs ty b.declared then Just (put env name (replace b rhs ty)) else Nothing
        _ -> Nothing
      _ -> Nothing
    Binary _ _ "," left right -> case update infer env left of
      Just next -> case update infer next right of
        Just result -> Just result
        Nothing -> Just next
      Nothing -> update infer env right
    Chain _ _ inner -> direct env inner >>= update infer env
    _ -> Nothing

replace :: Binding -> Expr -> Type -> Binding
replace b rhs ty = case b.arrayState of
  Ordinary -> b
  _ -> case rhs of
    ArrayLit _ [] -> b { arrayState = Growing 0 Map.empty, ty = TArray TNever }
    _ -> b { arrayState = Replaced, ty = if inferred ty then b.declared else ty }

-- Branches contributing to the same evolving array combine their
-- elements. Fixed arrays remain a union of distinct possible arrays.
merge :: Binding -> Binding -> Binding
merge a b = case a.arrayState, b.arrayState, a.ty, b.ty of
  Growing i xs, Growing j ys, TArray x, TArray y ->
    let common = Map.intersectionWith (\p q -> union [p,q]) xs ys
    in a { ty = TArray (union [x,y]), arrayState = Growing (max i j) common }
  Ordinary, _, _, _ -> a { ty = union [a.ty,b.ty] }
  _, _, _, _ ->
    let pending value = case value.arrayState, value.ty of
          Incomplete, _ -> true
          Growing _ _, TArray TNever -> true
          _, _ -> false
        replacedAny value = case value.arrayState of
          Replaced -> isAny value.ty
          _ -> false
    in if replacedAny a || replacedAny b then a { ty = TAny, arrayState = Replaced }
       else if pending a || pending b then a { ty = a.declared, arrayState = Incomplete }
       else a { ty = union [a.ty,b.ty], arrayState = Replaced }

-- A loop may execute zero times. Keep all other bindings' established
-- assignment state, and discard names introduced by the loop body.
loop :: Context -> Context -> Context
loop outer body
  | Set.isEmpty outer.cold.evolvingOwners = outer
  | otherwise =
      let combineKey ctx name = case findValue name ctx of
            Just old -> case old.arrayState of
              Ordinary -> ctx
              _ -> case findValue name body of
                Just recent | recent.at == old.at -> putValue ctx name (merge old recent)
                _ -> ctx
            Nothing -> ctx
      in foldl combineKey outer outer.cold.evolvingOwners
