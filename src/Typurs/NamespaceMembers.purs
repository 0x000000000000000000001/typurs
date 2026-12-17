module Typurs.NamespaceMembers (Member, declared, instantiated, exports, kinds, mergeErrors) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Typurs.Check.Types (diagnostic, duplicate)
import Typurs.Parser.Cursor (Namespace(..), NamespaceInfo)
import Typurs.Pattern (bindings)
import Typurs.Syntax (Diagnostic, Stmt(..))

type Member = { at :: Int, name :: String, storage :: String }

declared :: Stmt -> Array Member
declared stmt = case stmt of
  Var at storage name _ _ -> [{ at, name, storage }]
  Destructure storage pattern _ _ -> map (\p -> {at: p.at, name: p.name, storage}) (bindings pattern)
  Function at name _ _ _ _ _ -> [{ at, name, storage: "function" }]
  Class cls -> [{ at: cls.at, name: cls.name, storage: if cls.ambient then "ambient-class" else "class" }]
  Alias at name _ _ _ -> [{ at, name, storage: "type" }]
  ImportAlias at name _ -> [{ at, name, storage: "import" }]
  _ -> []

kinds :: Array Stmt -> Map.Map String String
kinds body =
  let add acc member = if member.storage == "type" then acc else Map.insert member.name member.storage acc
  in foldl add Map.empty (A.concatMap declared body)

-- A namespace containing only erased declarations has no value. Conversely,
-- even a block containing only private executable statements creates one.
instantiated :: NamespaceInfo -> Boolean
instantiated n = not n.ambient && (A.any runtime n.body || any (\(Namespace child) -> instantiated child) n.children)
  where
  runtime (Alias _ _ _ _ _) = false
  runtime (Block []) = false
  runtime _ = true

exports :: NamespaceInfo -> Set.Set String
exports n = Set.fromFoldable n.exports

mergeErrors :: Array Stmt -> Array NamespaceInfo -> Array Diagnostic
mergeErrors body parts =
  let entries = A.concatMap declared body
      mixed n = A.any (\p -> p.exported /= n.exported) parts
      staticMembers name = A.concatMap (case _ of
        Class cls | cls.name == name -> A.filter _.isStatic cls.members
        _ -> []) body
      errors n =
        let matching d = d.name == n.name
            both at = [duplicate n.at n.name, duplicate at n.name]
            clash d
              | d.storage == "class" || d.storage == "function" =
                  if d.at > n.at then [diagnostic n.at 2434 "A namespace declaration cannot be located prior to a class or function with which it is merged."] else []
              | d.storage == "type" || d.storage == "ambient" || d.storage == "ambient-fn" || d.storage == "ambient-class" = []
              | d.at < n.at && (d.storage == "const" || d.storage == "let") =
                  let issue pos = diagnostic pos 2451 ("Cannot redeclare block-scoped variable '" <> n.name <> "'.")
                  in [issue d.at, issue n.at]
              | otherwise = both d.at
            visible = exports n
            member m | m.storage == "type" || not (Set.member m.name visible) = []
            member m = case A.find (\p -> p.name == m.name) (staticMembers n.name) of
              Just prev -> [duplicate prev.at m.name, duplicate m.at m.name]
              Nothing -> []
            visibility = if mixed n then [diagnostic n.at 2395 ("Individual declarations in merged declaration '" <>
                        n.name <> "' must be all exported or all local.")] else []
        in visibility <> if not (instantiated n) then []
           else A.concatMap clash (A.filter matching entries) <> A.concatMap member (A.concatMap declared n.body)
  in A.concatMap errors parts
