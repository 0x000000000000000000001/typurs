module Typurs.Directives (Reference, references, declarationText, resolveTypes, resolvePathReference) where

import Prelude
import Data.Array as A
import Data.List (List(..))
import Data.List as List
import Data.Maybe (Maybe(..))
import Data.String (Pattern(..), joinWith, split, toLower)
import Data.String.CodeUnits as CU
import Effect (Effect)
import Typurs.Literal (unquote)
import Typurs.SourceMap as SourceMap
import Typurs.ModuleResolution (fileMode, isDeclaration, isJavaScript, resolveFile, relativePath)
import Typurs.Options (Options)
import Typurs.Project (resolvePath)
import Typurs.Scanner as S
import Typurs.System as IO
import Typurs.Lookup as Lookup

-- The scanner strips all trivia. Only the leading trivia of a source file
-- can introduce references. Keep code-unit offsets for the path diagnostics.
type Reference = { kind :: String, name :: String, at :: Int, preserve :: Boolean, mode :: String }

references :: S.Stream -> Array Reference
references s = scan Nil 0
  where
  stop = S.start s 0
  at = S.unitAt s
  newline c = c == '\n' || c == '\r' || c == '\x2028' || c == '\x2029'
  end i
    | i >= stop || newline (at i) = i
    | otherwise = end (i + 1)
  block i
    | i >= stop = stop
    | at i == '*' && at (i + 1) == '/' = i + 2
    | otherwise = block (i + 1)
  scan acc i
    | i >= stop = A.fromFoldable (List.reverse acc)
    | at i == '/' && at (i + 1) == '*' = scan acc (block (i + 2))
    | at i == '/' && at (i + 1) == '/' =
        let last = end (i + 2)
            result = if i + 2 < last && at (i + 2) == '/' then directive i last else Nothing
        in scan (case result of
              Nothing -> acc
              Just ref -> Cons ref acc) last
    | otherwise = scan acc (i + 1)
  directive start last =
    let line = S.scan (S.slice s (start + 3) last)
        word i = toLower (S.lexeme line i)
        attribute name i
          | i >= S.count line = ""
          | word i == name && word (i + 1) == "=" = unquote (S.lexeme line (i + 2))
          | otherwise = attribute name (i + 1)
        mode i
          | i >= S.count line = ""
          | word i == "resolution" && word (i + 1) == "-" && word (i + 2) == "mode" = attribute "mode" (i + 2)
          | otherwise = mode (i + 1)
        find i
          | i >= S.count line = Just { kind: "invalid", name: "", at: start, preserve: false, mode: "" }
          | A.elem (word i) ["path", "types", "lib"] && word (i + 1) == "=" && S.kind line (i + 2) == "string" =
              Just { kind: word i, name: unquote (S.lexeme line (i + 2)), at: start + 4 + S.start line (i + 2)
                   , preserve: attribute "preserve" 2 == "true", mode: if word i == "types" then mode 2 else "" }
          | word i == "no" && word (i + 1) == "-" && word (i + 2) == "default" = Nothing
          | otherwise = find (i + 1)
    in if word 0 == "<" && word 1 == "reference" then find 2 else Nothing

-- Declaration inputs remain in place. A referenced source file follows
-- its own declaration output, relative to the importing declaration.
declarationText :: String -> (String -> String) -> Array Reference -> String -> String
declarationText _ _ [] body = body
declarationText output destination refs body =
  let parts = split (Pattern "/")
      directory = A.dropEnd 1 (parts output)
      name r = if r.kind /= "path" then r.name else
        SourceMap.relativePath directory (parts (if isDeclaration r.name then r.name else destination r.name))
      line r =
        let mode = if A.elem r.mode ["import", "require"] then " resolution-mode=" <> show r.mode else ""
        in "/// <reference " <> r.kind <> "=" <> show (name r) <> mode <> " preserve=\"true\" />\n"
      group kind = map line (A.filter (\r -> r.kind == kind) refs)
      header = joinWith "" (A.concatMap group ["path", "types", "lib"])
  in if CU.take 2 body == "#!" then case CU.indexOf (Pattern "\n") body of
       Just i -> CU.take (i + 1) body <> header <> CU.drop (i + 1) body
       Nothing -> body <> "\n" <> header
     else header <> body

resolvePathReference :: String -> String -> Effect (Maybe String)
resolvePathReference parent name =
  let base = relativePath parent name
      search paths = case A.uncons paths of
        Nothing -> pure Nothing
        Just { head, tail } -> do
          hit <- IO.fileExists head
          if hit then pure (Just head) else search tail
  in search (map (base <> _) ["", ".ts", ".d.ts", ".mts", ".cts"])

-- Type reference directives search default typeRoots from the project config
-- directory first (matching tsc), then fall back to the containing file's
-- ancestors. A configured typeRoot is relative to its declaring config.
resolveTypes :: Lookup.Cache -> Options -> String -> String -> Effect (Maybe String)
resolveTypes cache opts parent name = roots 0
  where
  scoped = CU.take 1 name == "@"
  key = if scoped then joinWith "__" (split (Pattern "/") (CU.drop 1 name)) else name
  typed path = case path of
    Just file | isJavaScript file -> Nothing
    _ -> path
  resolveFrom base path = do
    mode <- fileMode cache opts.moduleKind parent
    map typed (resolveFile cache opts mode base path)
  resolve path = resolveFrom parent path
  roots i = case A.index opts.typeRoots i of
    Just root -> do
      base <- Lookup.canonical cache root
      hit <- resolve (resolvePath base key)
      case hit of
        Just _ -> pure hit
        Nothing -> roots (i + 1)
    Nothing | A.null opts.typeRoots -> do
      primary <-
        if opts.configFile /= "" && opts.configFile /= parent
        then resolveFrom opts.configFile ("@types/" <> key)
        else pure Nothing
      case primary of
        Just _ -> pure primary
        Nothing -> do
          hit <- resolve ("@types/" <> key)
          case hit of
            Just _ -> pure hit
            Nothing -> resolve name
    Nothing -> pure Nothing
