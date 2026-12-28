module Typurs.DeclarationNames (Context, empty, resolve, expand) where

import Prelude
import Control.Alt ((<|>))
import Data.Array as A
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Typurs.Check.Types (Definition(..), Definitions, queryKey)
import Typurs.Check.Types as Types
import Typurs.Checker (Binding)
import Typurs.Modules (Edge, Surface)
import Typurs.ModuleResolution (javascriptName)
import Typurs.SourceMap (relativePath)
import Typurs.Syntax (Type(..), FieldKind(..))

type Context = { file :: String, filePath :: String, extensionless :: Boolean, edges :: Array Edge, lookup :: String -> Maybe { path :: String, surface :: Surface }
               , shared :: Definitions, shadowed :: Set.Set String }

empty :: Context
empty = { file: "", filePath: "", extensionless: false, edges: [], lookup: const Nothing, shared: Map.empty, shadowed: Set.empty }

-- The exported spelling can differ from both the private symbol and the
-- importer's local binding. Only use identities proven by the public surface.
symbol :: String -> Surface -> Binding -> String
symbol file surface b =
  let forwarded param arg = case arg.ty of
        TNamed (-1) n [] -> param.name == n
        _ -> false
  in case b.ty of
    TNamed (-1) target args | b.typeOnly && CU.take 1 target == "#"
      && A.length args == A.length b.params && A.all identity (A.zipWith forwarded b.params args) -> target
    _ -> case Map.lookup b.name surface.origins of
      Just item -> "#" <> item.id
      Nothing -> "#" <> file <> "#" <> b.name

-- An indirect dependency has no source specifier here. Its declaration
-- is emitted at the same relative path, including any index filename.
-- Never manufacture a deep import into a package's private files.
relative :: Boolean -> String -> String -> Maybe String
relative extensionless file target
  | file == "" || file == target || CU.contains (Pattern "/node_modules/") target = Nothing
  | otherwise =
      let parts = split (Pattern "/")
          rawTarget
            | not extensionless = javascriptName target
            | CU.takeRight 5 target == ".d.ts" = CU.dropRight 5 target
            | CU.takeRight 3 target == ".ts" = CU.dropRight 3 target
            | CU.takeRight 4 target == ".tsx" = CU.dropRight 4 target
            | otherwise = javascriptName target
          path0 = relativePath (A.dropEnd 1 (parts file)) (parts rawTarget)
          path1 = if CU.take 3 path0 == "../" then path0 else "./" <> path0
          path = if extensionless && CU.length path1 > 7 && CU.takeRight 6 path1 == "/index"
                 then CU.dropRight 6 path1 else path1
      in Just path

qualified :: String -> String -> String
qualified root name = if name == "=" then root else root <> "." <> name

-- A hidden literal alias can be expanded without referring to its private
-- spelling. Reject nominal types, recursive references, symbols and classes.
expand :: Context -> Boolean -> String -> Maybe Type
expand context query name =
  let closed = case _ of
        TLiteral _ _ -> true
        TUnion members -> A.all closed members
        TObject fields -> not (A.null fields) && A.all (\f -> case f.kind of
          NamedKey -> closed f.ty
          ReadonlyKey -> closed f.ty
          _ -> false) fields
        _ -> false
  in case Types.lookupDef (if query then queryKey name else name) context.shared of
    Just (AliasBody [] ty _ _ false) | closed ty -> Just ty
    _ -> Nothing

resolve :: Context -> Array String -> Boolean -> String -> Maybe String
-- A query must not bypass the serialization error on an inferred mapped
-- object whose property keys are symbols from the originating module.
resolve context bound query name
  | not query, CU.take 8 name == "#global#" =
      let bare = CU.drop 8 name
      in if Set.member bare context.shadowed || A.elem bare bound then Nothing else Just bare
  | query, Just (AliasBody _ (TMapped m) _ _ _) <- Types.lookupDef (queryKey name) context.shared
  , Types.includesSymbol context.shared (Types.resolve context.shared m.keys) = Nothing
  | otherwise =
  let matches file surface b = b.typeOnly /= query && symbol file surface b == name
      exported file surface =
        let nested b = do
              owner <- Map.lookup b.name surface.origins
              -- Nested bindings have their own scope. Never equate a
              -- same-named member with a private top-level declaration.
              -- The assigned value can carry the declared name of a
              -- namespace member directly, including an inherited interface.
              let assigned m = b.name == "=" && not query && m.typeOnly &&
                    name == "#" <> owner.id <> "." <> m.name
                  visible m = assigned m || case m.ty of
                    TNamed (-1) target _ -> target == name && matches file surface m
                    TUnion members | Just (TEnumMember target _ _ _) <- A.head members -> target == name
                    _ -> false
              member <- A.find visible owner.members
              pure (if b.name == "=" then member.name else qualified b.name member.name)
        in case A.find (matches file surface) surface.public of
          Just b -> Just b.name
          Nothing -> A.findMap nested surface.public
      shadowed alias = Set.member alias context.shadowed || A.elem alias bound
      -- A barrel can re-export the same declaration under several names.
      -- Prefer the actual imported spelling, not the first public alias.
      local edge =
        let via spec
              | spec.local == "*" || shadowed spec.local = Nothing
              | spec.source == "*" = case exported edge.key edge.surface of
                  Just member | member /= "=" -> Just (qualified spec.local member)
                  _ -> Nothing
              | otherwise =
                  let selected b = (spec.source == b.name || (b.name == "=" && spec.source == "default"))
                        && matches edge.key edge.surface b
                      prefix = spec.source <> "."
                  in if A.any selected edge.surface.public then Just spec.local
                     else case exported edge.key edge.surface of
                       Just member | CU.take (CU.length prefix) member == prefix ->
                         Just (spec.local <> CU.drop (CU.length spec.source) member)
                       _ -> Nothing
        in if edge.dep.forward then Nothing else A.findMap via edge.dep.names
      imported path member = qualified ("import(" <> show path <> ")") member
      direct edge = map (imported edge.dep.path) (exported edge.key edge.surface)
      indirect _ = do
        end <- CU.lastIndexOf (Pattern "#") name
        let file = CU.drop 1 (CU.take end name)
            usesJs = A.any (\edge ->
              let p = edge.dep.path
              in CU.takeRight 3 p == ".js" || CU.takeRight 4 p == ".mjs" || CU.takeRight 4 p == ".cjs") context.edges
        found <- context.lookup file
        member <- exported file found.surface
        path <- relative (context.extensionless && not usesJs) context.filePath found.path
        pure (imported path member)
      -- A public member of a global namespace has an ordinary qualified
      -- spelling even when its definition is keyed to a different file.
      ambient _ =
        let visible (Tuple key body) = case body of
              AliasBody [] (TNamed (-1) target []) _ _ _ | target == name
                && CU.contains (Pattern ".") key && not (CU.contains (Pattern "#") key)
                , Just root <- A.head (split (Pattern ".") key), not (shadowed root) -> Just key
              _ -> Nothing
        in if query || CU.take 10 name /= "#namespace" then Nothing
           else A.findMap visible (Map.toUnfoldable context.shared)
  in case A.findMap local context.edges of
    Just alias -> Just alias
    Nothing -> case A.findMap direct context.edges of
      Just path -> Just path
      Nothing -> indirect unit <|> ambient unit
