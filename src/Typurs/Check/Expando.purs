module Typurs.Check.Expando (assignment, annotated, extend, restore) where

import Prelude
import Data.Array as A
import Data.Map as Map
import Data.String.CodeUnits as CU
import Data.Maybe (Maybe(..))
import Typurs.Check.Relation (Use(..), mismatch)
import Typurs.Check.Scope (Context, Typed, put)
import Typurs.Check.Types (diagnostic, fieldNamed, isCall, isNamed, optional, resolve, union, widen)
import Typurs.Literal (unquote)
import Typurs.Syntax (Diagnostic, Expr(..), Field, FieldKind(..), Stmt(..), Type(..))

type Site = { owner :: String, start :: Int, at :: Int, key :: String, value :: Expr }

-- Only direct property writes in the declaring scope contribute a
-- callable's public properties. An alias does not acquire this ability.
assignment :: Stmt -> Maybe Site
assignment (Expression (Binary _ _ "=" lhs value)) = case lhs of
  Member at (Identifier start owner) key | CU.take 1 key /= "#" -> Just { owner, start, at, key, value }
  Index at (Identifier start owner) (Literal _ raw TString) -> Just { owner, start, at, key: unquote raw, value }
  _ -> Nothing
assignment _ = Nothing

-- A function is hoisted. A write before its declaration must survive
-- the replacement of the provisional signature with the checked one.
restore :: Array Stmt -> String -> Array Field -> Context -> Context
restore statements owner fields env = case Map.lookup owner env.values of
  Just b | Just current <- callable b.ty ->
    let keep f = case assignment f of
          Just site | site.owner == owner -> A.find (\field -> field.at == site.at) fields
          _ -> Nothing
        extra = A.mapMaybe keep statements
        ty = TObject (current <> extra)
    in if A.null extra then env else put env owner (b { ty = ty, declared = ty })
  _ -> env

-- A checked function may already carry members of a merged namespace.
-- Preserve those fields when restoring writes before the declaration.
callable :: Type -> Maybe (Array Field)
callable ty = case ty of
  TFunction _ _ _ -> Just [signature ty]
  TObject fields | A.any isCall fields -> Just fields
  _ -> Nothing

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
        if site.owner /= name then Nothing else do
          field <- fieldNamed site.key props
          let expected = optional field.optional field.ty
              actual = check env Assignment site.start expected site.value
              -- Excess properties are checked at the fresh literal.
              -- The declaration compares the structural source type.
              ty = if A.any (\d -> d.code == 2322) actual.errors then
                     (check env Assignment site.start TInfer site.value).ty
                   else actual.ty
          pure { at: site.at, name: site.key, kind: NamedKey, optional: false, numeric: false, ty }
      add fields field = case fieldNamed field.name fields of
        Nothing -> A.snoc fields field
        Just prior -> map (\f -> if f.name == field.name then f { ty = union [prior.ty, field.ty] } else f) fields
  if A.null props then Nothing else case A.mapMaybe collect statements of
    [] -> Nothing
    written ->
      let callback = check env Assignment 0 target value
          actual = TObject (A.foldl add [signature callback.ty] written)
      in Just (callback { errors = callback.errors <> mismatch env.defs Assignment at actual target })

extend :: (Context -> Expr -> Typed) -> Array Stmt -> Context -> Site ->
  Maybe { env :: Context, errors :: Array Diagnostic }
extend infer statements env site = case Map.lookup site.owner env.values of
  Just b | b.level == env.level && b.fn == env.fn && eligible b -> do
    fields <- callable b.ty
    original <- callable b.declared
    let previous = fieldNamed site.key original
        own stmt = case assignment stmt, previous of
          Just write, Just field -> write.at == field.at && write.owner == site.owner
          _, _ -> false
    if (case previous of
         Just _ -> not (A.any own statements)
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
              let member = { name: site.key, at: site.at, numeric: false, optional: false, kind: NamedKey, ty: t }
              in TObject (A.snoc (A.filter (\f -> f.name /= site.key || isCall f) prior) member)
            updated = b { ty = replace fields ty, declared = replace original declared }
            issues = if empty then [diagnostic site.start 7008 ("Member '" <> site.key <> "' implicitly has an 'any[]' type.")] else []
        in Just { env: put env site.owner updated, errors: actual.errors <> issues }
  _ -> Nothing
  where
  eligible b = case b.storage of
    "function" -> true
    "ambient-fn" -> true
    "const" | not b.explicit -> A.any (case _ of
      Var at "const" _ TInfer (Arrow _ _ _ _ _ _) -> at == b.at
      _ -> false) statements
    _ -> false
