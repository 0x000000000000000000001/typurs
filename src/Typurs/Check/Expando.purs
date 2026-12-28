module Typurs.Check.Expando (KeySpec(..), Site, assignment, assignmentExpr, exprSites, allAssignments, annotated, extend, merge, restore) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String.CodeUnits as CU
import Typurs.Check.Relation (Use(..), mismatch)
import Typurs.Check.Scope (findValue, putValue, Context, Typed, put)
import Typurs.Check.Types (diagnostic, fieldNamed, isCall, isNamed, optional, resolve, sameType, union, widen)
import Typurs.Literal (unquote)
import Typurs.Parser.EnumConstant (decimal, parseNumber)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Diagnostic, Expr(..), Field, FieldKind(..), Stmt(..), Type(..))

data KeySpec
  = StaticKey String Boolean
  | DynamicKey Expr

type Site = { owner :: String, start :: Int, at :: Int, key :: KeySpec, value :: Expr }

type ResolvedKey = { name :: String, numeric :: Boolean, kind :: FieldKind }

-- Only direct property writes in the declaring function scope contribute a
-- callable's public properties. An alias does not acquire this ability.
assignmentExpr :: Expr -> Maybe Site
assignmentExpr (Binary _ _ "=" lhs value) = case lhs of
  Member at (Identifier start owner) key | CU.take 1 key /= "#" ->
    Just { owner, start, at, key: StaticKey key false, value }
  Index at (Identifier start owner) (Literal _ raw TString) ->
    Just { owner, start, at, key: StaticKey (unquote raw) false, value }
  Index at (Identifier start owner) (Literal _ raw TNumber) ->
    Just { owner, start, at, key: StaticKey (fromMaybe raw (map decimal (parseNumber raw))) true, value }
  Index at (Identifier start owner) keyExpr ->
    Just { owner, start, at, key: DynamicKey keyExpr, value }
  _ -> Nothing
assignmentExpr _ = Nothing

assignment :: Stmt -> Maybe Site
assignment (Expression expr) = assignmentExpr expr
assignment _ = Nothing

-- Collect expando assignments embedded inside an expression (e.g.
-- `let d = (Foo.inInitializer = 2)`), without crossing function/class scopes.
exprSites :: Expr -> Array Site
exprSites = go []
  where
  go acc expr =
    let acc1 = case expr of
          Binary _ _ _ a b -> go (go acc a) b
          Unary _ _ a -> go acc a
          Conditional _ c y n -> go (go (go acc c) y) n
          Call _ f _ args -> foldl go (go acc f) args
          New _ f _ args -> foldl go (go acc f) args
          Member _ o _ -> go acc o
          Index _ o k -> go (go acc o) k
          ArrayLit _ xs -> foldl go acc xs
          ObjectLit _ ps -> foldl (\a p -> case p.keyExpr of
            Just k -> go (go a p.value) k
            Nothing -> go a p.value) acc ps
          Cast _ e _ -> go acc e
          Satisfies _ e _ -> go acc e
          Instantiation _ e _ -> go acc e
          Spread _ e -> go acc e
          Optional e -> go acc e
          Chain _ _ e -> go acc e
          Template _ parts -> foldl go acc parts.values
          _ -> acc
    in case assignmentExpr expr of
      Just site -> A.snoc acc1 site
      Nothing -> acc1

-- Collect all expando assignment sites in a statement block, including
-- nested blocks/conditionals where the owner is not shadowed locally,
-- and embedded assignments inside variable initializers.
allAssignments :: Array Stmt -> Array Site
allAssignments = collect Set.empty
  where
  declaredNames = A.concatMap case _ of
    Var _ _ n _ _ -> [n]
    Destructure _ pat _ _ -> map _.name (bindings pat)
    Function _ n _ _ _ _ _ -> [n]
    Class cls -> [cls.name]
    _ -> []
  collect shadowed stmts =
    let here = Set.union shadowed (Set.fromFoldable (declaredNames stmts))
        unshadowed s = not (Set.member s.owner shadowed)
        fromStmt = case _ of
          Expression expr -> A.filter unshadowed (exprSites expr)
          Var _ _ _ _ value -> A.filter unshadowed (exprSites value)
          Destructure _ _ _ value -> A.filter unshadowed (exprSites value)
          Block body -> collect here body
          If test yes no ->
            A.filter unshadowed (exprSites test.expr) <> collect here yes <> collect here no
          _ -> []
    in A.concatMap fromStmt stmts

resolveKey :: (Context -> Expr -> Typed) -> Context -> KeySpec -> Maybe ResolvedKey
resolveKey _ _ (StaticKey name numeric) = Just { name, numeric, kind: NamedKey }
resolveKey infer env (DynamicKey expr) =
  let keyName = case expr of
        Identifier _ n -> n
        _ -> ""
      checked = infer env expr
  in case resolve env.defs checked.ty of
    TLiteral raw TString -> Just { name: unquote raw, numeric: false, kind: NamedKey }
    TLiteral raw TNumber -> Just { name: fromMaybe raw (map decimal (parseNumber raw)), numeric: true, kind: NamedKey }
    TEnumMember _ _ { literal: Just raw } TString -> Just { name: unquote raw, numeric: false, kind: NamedKey }
    TEnumMember _ _ { literal: Just raw } TNumber -> Just { name: fromMaybe raw (map decimal (parseNumber raw)), numeric: true, kind: NamedKey }
    sym@(TUnique _ _) -> Just { name: keyName, numeric: false, kind: ComputedKey false sym }
    _ -> Nothing

matchesKey :: ResolvedKey -> Field -> Boolean
matchesKey rk f = case rk.kind, f.kind of
  ComputedKey _ sym, ComputedKey _ other -> sameType sym other
  NamedKey, _ -> isNamed f && f.name == rk.name
  _, _ -> false

-- A function is hoisted. A write before its declaration must survive
-- the replacement of the provisional signature with the checked one.
restore :: Array Stmt -> String -> Array Field -> Context -> Context
restore statements owner fields env = case findValue owner env of
  Just b | Just current <- callable b.ty ->
    let keep site = if site.owner == owner then A.find (\field -> field.at == site.at) fields else Nothing
        extra = A.mapMaybe keep (allAssignments statements)
        ty = TObject (current <> extra)
    in if A.null extra then env
       else (put env owner (b { ty = ty, declared = ty })) { cold = env.cold { expandoOwners = Set.insert owner env.cold.expandoOwners } }
  _ -> env

-- Propagate expando properties added to an outer function inside a nested
-- block or conditional branch back to the enclosing scope.
merge :: Context -> Context -> Context
merge outer inner
  | Set.isEmpty inner.cold.expandoOwners = outer
  | otherwise =
      let carry ctx name = case findValue name ctx, findValue name inner of
            Just old, Just recent | recent.at == old.at && recent.level <= outer.level
              , Just before <- callable old.declared
              , Just after <- callable recent.declared
              , A.length after > A.length before ->
                let added = A.filter (\f -> not (A.any (\g -> g.at == f.at && g.name == f.name) before)) after
                in if A.null added then ctx else
                  let updated = TObject (before <> added)
                      ty' = case callable old.ty of
                        Just cur -> TObject (cur <> added)
                        Nothing -> updated
                  in putValue ctx name (old { ty = ty', declared = updated })
            _, _ -> ctx
          owners' = Set.union outer.cold.expandoOwners inner.cold.expandoOwners
          merged = foldl carry outer inner.cold.expandoOwners
      in merged { cold = merged.cold { expandoOwners = owners' } }

-- A checked function may already carry members of a merged namespace
-- or multiple overload signatures. Preserve all call signatures.
callable :: Type -> Maybe (Array Field)
callable ty = case ty of
  TFunction _ _ _ -> Just [signature ty]
  TIntersection parts | not (A.null parts) && A.all isFn parts -> Just (map signature parts)
  TObject fields | A.any isCall fields -> Just fields
  _ -> Nothing
  where
  isFn (TFunction _ _ _) = true
  isFn _ = false

signature :: Type -> Field
signature ty = { at: -1, numeric: false, kind: CallKey, name: "", ty, optional: false }

-- Direct property assignments also contribute to the source type of
-- an annotated const arrow. Compare the full callable once, preserving
-- the annotation for all reads and for checking the writes themselves.
annotated :: (Context -> Use -> Int -> Type -> Expr -> Typed) ->
  Context -> Array Stmt -> Int -> String -> Type -> Expr -> Maybe Typed
annotated check env statements at name target value = do
  let members t = case resolve env.defs t of
        TObject fs -> A.filter isNamed fs
        _ -> []
      props = case resolve env.defs target of
        TIntersection parts -> A.concatMap members parts
        TObject fs | A.any isCall fs -> A.filter isNamed fs
        _ -> []
      collect stmt = do
        site <- assignment stmt
        if site.owner /= name then Nothing else case site.key of
          StaticKey keyName numeric -> do
            field <- fieldNamed keyName props
            let expected = optional field.optional field.ty
                actual = check env Assignment site.start expected site.value
                -- Excess properties are checked at the fresh literal.
                -- The declaration compares the structural source type.
                ty = if A.any (\d -> d.code == 2322) actual.errors then
                       (check env Assignment site.start TInfer site.value).ty
                     else actual.ty
            pure { at: site.at, name: keyName, kind: NamedKey, optional: false, numeric, ty }
          DynamicKey _ -> Nothing
      add fields field = case fieldNamed field.name fields of
        Nothing -> A.snoc fields field
        Just prior -> map (\f -> if f.name == field.name then f { ty = union [prior.ty, field.ty] } else f) fields
  if A.null props then Nothing else case A.mapMaybe collect statements of
    [] -> Nothing
    written ->
      let callback = check env Assignment (-1) target value
          actual = TObject (A.foldl add [signature callback.ty] written)
      in Just (callback { errors = callback.errors <> mismatch env.defs Assignment at actual target })

extend :: (Context -> Expr -> Typed) -> Array Stmt -> Context -> Site ->
  Maybe { env :: Context, errors :: Array Diagnostic, ty :: Type }
extend infer statements env site
  | env.fn > 0 && not (Set.member site.owner env.cold.expandoCandidates) = Nothing
  | otherwise = case findValue site.owner env of
  Just b | b.level <= env.level && b.fn == env.fn && eligible b -> do
    fields <- callable b.ty
    original <- callable b.declared
    rk <- resolveKey infer env site.key
    let previous = A.find (matchesKey rk) original
        own write = case previous of
          Just field -> write.at == field.at && write.owner == site.owner
          _ -> false
    if (case previous of
         Just _ -> not (A.any own (allAssignments statements))
         _ -> false)
      then Nothing
      else
        let actual = infer env site.value
            empty = case site.value of
              ArrayLit _ [] -> true
              _ -> false
            ty = if empty then TArray TAny else widen actual.ty
            declared = case previous of
              Just old -> union [old.ty, ty]
              _ -> ty
            replace prior t =
              let member = { name: rk.name, at: site.at, numeric: rk.numeric, optional: false, kind: rk.kind, ty: t }
              in TObject (A.snoc (A.filter (\f -> not (matchesKey rk f) || isCall f) prior) member)
            updated = b { ty = replace fields ty, declared = replace original declared }
            issues = if empty then [diagnostic site.start 7008 ("Member '" <> rk.name <> "' implicitly has an 'any[]' type.")] else []
            env' = (put env site.owner updated) { cold = env.cold { expandoOwners = Set.insert site.owner env.cold.expandoOwners } }
        in Just { env: env', errors: actual.errors <> issues, ty: actual.ty }
  _ -> Nothing
  where
  eligible b = case b.storage of
    "function" -> true
    "ambient-fn" -> true
    "const" | not b.explicit && b.level == env.level && not (A.null statements) ->
      Set.member b.at env.cold.expandoConstArrows
    _ -> false
