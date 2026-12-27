module Typurs.Check.Recursion (Name, Cycle, enter, initializer, argument, callback, returns) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.TypeModel (diagnostic, runtimeParameters)
import Typurs.Syntax (Diagnostic, Expr(..), ReturnSpec, Stmt(..), Type(..), TypeArg)

type Name = { at :: Int, name :: String }
-- A named expression reports recursion at its private name. Its value,
-- including later property assignments, belongs to the outer binding.
type Cycle = { diagnostic :: Name, target :: Name, direct :: Int, outer :: Int, tail :: Boolean
             , aliases :: Map.Map String Int, functions :: Map.Map String Int }

-- A named expression can call itself through two different bindings.
-- Calling through an explicitly typed outer variable has no dependency
-- on the function's inferred return type.
enter :: Maybe Name -> Maybe Name -> Maybe Cycle
enter local owner = case local, owner of
  Just name, _ -> Just
    { diagnostic: name, direct: name.at, tail: false, aliases: Map.empty, functions: Map.empty
    , target: case owner of
        Just v -> v
        _ -> name
    , outer: case owner of
        Just v -> v.at
        _ -> -1 }
  Nothing, Just v -> Just { diagnostic: v, target: v, direct: -1, tail: false, outer: v.at, aliases: Map.empty, functions: Map.empty }
  _, _ -> Nothing

-- When the returned type parameter is inferred from a function argument,
-- the initialized variable has the callback's signature. The signature
-- can be known before its return type, so the variable itself is acyclic.
argument :: Name -> Type -> Array TypeArg -> Array Expr -> Int -> ReturnSpec -> Maybe Cycle
argument owner (TFunction names params (TNamed _ result [])) [] args start spec
  | A.any (\param -> param.name == result) names =
      let matches p (Arrow at _ _ _ _ _) | at == start, TNamed _ name [] <- p.ty = name == result
          matches _ _ = false
          -- An anonymous arrow and its first parameter can start at the
          -- same offset. Only a function name introduces a self binding.
          id = case spec.self of
            Just name -> name
            _ -> {at: start, name: ""}
      in if A.any identity (A.zipWith matches (runtimeParameters params) args) then
           map (\cycle -> cycle { diagnostic = id, tail = not spec.concise }) (enter spec.self (Just owner))
         else Nothing
argument _ _ _ _ _ _ = Nothing

type Lookup = String -> Int

-- Track function aliases separately from variables storing a call result.
-- Shadowing is resolved by declaration position, including parameters.
alias :: Lookup -> Cycle -> String -> Boolean
alias lookup cycle name = case Map.lookup name cycle.functions of
  Just at -> lookup name == at
  _ -> false

self :: Lookup -> Cycle -> String -> Boolean
self lookup cycle name =
  let at = lookup name
  in at >= 0 && (at == cycle.direct || at == cycle.outer || alias lookup cycle name)

-- Only a call demands the return type. Passing the function itself as a
-- value, or creating a nested closure, does not complete this cycle.
dependency :: Lookup -> Cycle -> Expr -> Maybe Name
dependency lookup cycle = go
  where
  go expr = case expr of
    Identifier _ name | Just at <- Map.lookup name cycle.aliases, lookup name == at -> Just {at, name}
    Call _ (Identifier _ name) _ _ | self lookup cycle name -> Just cycle.diagnostic
    Call _ fn _ args -> some (A.cons fn args)
    New _ fn _ args -> some (A.cons fn args)
    Unary _ "void" _ -> Nothing
    Unary _ _ x -> go x
    Binary _ _ _ x y -> some [x,y]
    Conditional _ x y z -> some [x,y,z]
    ObjectLit _ fs -> some (map _.value fs)
    ArrayLit _ xs -> some xs
    Template _ t -> some t.values
    Member _ obj _ -> go obj
    Index _ obj key -> some [obj, key]
    Cast _ x ty -> case go x of
      Just found -> Just found
      Nothing -> typeDep ty
    Satisfies _ x ty -> case go x of
      Just found -> Just found
      Nothing -> typeDep ty
    Instantiation _ x args -> case go x of
      Just found -> Just found
      Nothing -> A.findMap (typeDep <<< _.ty) args
    Chain _ _ x -> go x
    Optional x -> go x
    Spread _ x -> go x
    _ -> Nothing
  some values = A.findMap go values
  typeDep ty = case ty of
    TQuery _ name _ | self lookup cycle name -> Just cycle.diagnostic
    TNamed _ _ args -> A.findMap (typeDep <<< _.ty) args
    TInstantiation t args -> case typeDep t of
      Just found -> Just found
      Nothing -> A.findMap (typeDep <<< _.ty) args
    TArray t -> typeDep t
    TReadonlyArray t -> typeDep t
    TTuple _ ts -> A.findMap typeDep ts
    TSlot _ _ _ _ t -> typeDep t
    TUnion ts -> A.findMap typeDep ts
    TIntersection ts -> A.findMap typeDep ts
    TObject fs -> A.findMap (typeDep <<< _.ty) fs
    TFunction _ ps r -> case A.findMap (typeDep <<< _.ty) ps of
      Just found -> Just found
      Nothing -> typeDep r
    TIndexed _ o k -> case typeDep o of
      Just found -> Just found
      Nothing -> typeDep k
    TKeyOf t -> typeDep t
    TConditional _ a b c d -> A.findMap typeDep [a, b, c, d]
    TMapped m -> A.findMap typeDep [m.keys, m.rename, m.value]
    TInference _ _ c -> typeDep c
    TPredicate _ _ _ _ t -> typeDep t
    _ -> Nothing

initializer :: Lookup -> Int -> String -> Expr -> Cycle -> Cycle
initializer lookup at name (Identifier _ source) cycle | self lookup cycle source =
  cycle { functions = Map.insert name at cycle.functions }
initializer lookup at name value cycle = case dependency lookup cycle value of
  Nothing -> cycle
  Just _ -> cycle { aliases = Map.insert name at cycle.aliases }

-- Direct tail returns of a named function contribute no additional
-- return candidate. With no reachable base case their type is never.
returns :: Lookup -> Maybe Cycle -> Expr -> Type -> { ty :: Type, errors :: Array Diagnostic }
returns lookup current value ty =
  let ok actual = {ty: actual, errors: []}
  in case current of
    Nothing -> ok ty
    Just cycle -> case value of
      Call _ (Identifier _ name) _ _ | (cycle.direct >= 0 && lookup name == cycle.direct) ||
        (cycle.tail && lookup name == cycle.outer) || alias lookup cycle name -> ok TNever
      _ -> case dependency lookup cycle value of
        Nothing -> ok ty
        Just via ->
          let id = cycle.diagnostic
              variable = if via.at == id.at then [] else [diagnostic via.at 7022 ("'" <> via.name <>
                "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")]
              anonymous = id.name == ""
              prefix = if anonymous then "Function" else "'" <> id.name <> "'"
          in { ty: TAny, errors: A.cons (diagnostic id.at (if anonymous then 7024 else 7023) (prefix <>
               " implicitly has return type 'any' because it does not have a return type annotation and is referenced directly or indirectly in one of its return expressions.")) variable }

-- Inferring a generic call may require a callback's return type before
-- the variable being initialized has a type. Contexts that ignore the
-- result, explicit returns and shadowed names have no such dependency.
callback :: (String -> Maybe Type) -> Int -> String -> Expr -> Array Diagnostic
callback lookup at name (Call _ callee _ args) =
  let calleeType = case callee of
        Identifier _ fn -> lookup fn
        Call _ (Identifier _ fn) _ _ -> case lookup fn of
          Just (TFunction _ _ ret) -> Just ret
          _ -> Nothing
        _ -> Nothing
  in case calleeType of
    Just (TFunction names params _) | not (A.null names) ->
      let tpNames = map _.name names
          mentionsTp = case _ of
            TNamed _ n ts -> A.elem n tpNames || A.any (mentionsTp <<< _.ty) ts
            TArray t -> mentionsTp t
            TReadonlyArray t -> mentionsTp t
            TTuple _ ts -> A.any mentionsTp ts
            TSlot _ _ _ _ t -> mentionsTp t
            TUnion ts -> A.any mentionsTp ts
            TIntersection ts -> A.any mentionsTp ts
            TObject fs -> A.any (mentionsTp <<< _.ty) fs
            TFunction _ ps r -> mentionsTp r || A.any (mentionsTp <<< _.ty) ps
            TConditional _ a b c d -> mentionsTp a || mentionsTp b || mentionsTp c || mentionsTp d
            TIndexed _ a b -> mentionsTp a || mentionsTp b
            _ -> false
          callableNeedsReturn = case _ of
            TFunction _ _ TVoid -> false
            TFunction _ _ TAny -> false
            TFunction _ _ TUnknown -> false
            TFunction _ _ _ -> true
            TUnion arms -> A.any callableNeedsReturn arms
            _ -> false
          callableInferredReturn = case _ of
            TFunction _ _ r -> mentionsTp r
            TUnion arms -> A.any callableInferredReturn arms
            _ -> false
          dependent param arg = case param.ty, arg of
            ty, Arrow start _ _ _ _ _ | callableNeedsReturn ty && returnedDirect arg ->
              Just { at: start, label: Nothing }
            TObject fields, ObjectLit _ props ->
              let checkProp prop = case prop.value of
                    Arrow _ _ _ _ _ _ | returnedNested prop.value ->
                      case A.find (\f -> f.name == prop.name) fields of
                        Just f | callableNeedsReturn f.ty && callableInferredReturn f.ty ->
                          Just { at: prop.at, label: Just prop.name }
                        _ -> Nothing
                    _ -> Nothing
              in A.findMap checkProp props
            _, _ -> Nothing
      in case A.findMap identity (A.zipWith dependent (runtimeParameters params) args) of
        Just hit ->
          let msg = case hit.label of
                Nothing -> diagnostic hit.at 7024 "Function implicitly has return type 'any' because it does not have a return type annotation and is referenced directly or indirectly in one of its return expressions."
                Just lbl -> diagnostic hit.at 7023 ("'" <> lbl <> "' implicitly has return type 'any' because it does not have a return type annotation and is referenced directly or indirectly in one of its return expressions.")
          in [ diagnostic at 7022 ("'" <> name <> "' implicitly has type 'any' because it does not have a type annotation and is referenced directly or indirectly in its own initializer.")
             , msg ]
        _ -> []
    _ -> []
  where
  unshadowed params spec =
    not (A.any (\param -> param.name == name) params) && case spec.self of
      Just own -> own.name /= name
      Nothing -> true
  returnedDirect (Arrow _ _ params TInfer spec [Return _ (Identifier _ referenced)]) =
    referenced == name && unshadowed params spec
  returnedDirect _ = false
  mentionsName = case _ of
    Identifier _ referenced -> referenced == name
    Call _ fn _ args' -> mentionsName fn || A.any mentionsName args'
    New _ fn _ args' -> mentionsName fn || A.any mentionsName args'
    ObjectLit _ ps -> A.any (mentionsName <<< _.value) ps
    ArrayLit _ xs -> A.any mentionsName xs
    Unary _ "void" _ -> false
    Unary _ _ x -> mentionsName x
    Binary _ _ _ l r -> mentionsName l || mentionsName r
    Conditional _ c t f -> mentionsName c || mentionsName t || mentionsName f
    Member _ o _ -> mentionsName o
    Index _ o k -> mentionsName o || mentionsName k
    Chain _ _ x -> mentionsName x
    Optional x -> mentionsName x
    Spread _ x -> mentionsName x
    Template _ t -> A.any mentionsName t.values
    _ -> false
  bodyReturnsName stmts = A.any (case _ of
    Return _ expr -> mentionsName expr
    If _ t f -> bodyReturnsName t || bodyReturnsName f
    Block xs -> bodyReturnsName xs
    _ -> false) stmts
  returnedNested (Arrow _ _ params TInfer spec body) =
    unshadowed params spec && bodyReturnsName body
  returnedNested _ = false
callback _ _ _ _ = []
