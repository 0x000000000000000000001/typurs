module Typurs.Project.Config (Config, Reference, parse, defaults, overlay, decode) where

import Prelude
import Typurs.Project.Paths as Paths
import Data.Array as A
import Data.Char (fromCharCode, toCharCode)
import Data.List (List(..))
import Data.List as L
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (toLower)
import Data.String.CodeUnits as U
import Typurs.Options (validModule, validResolution, validDetection)
import Typurs.Scanner as S

type Config =
  { files :: Array String, include :: Array String, exclude :: Array String
  , typePackages :: Array String, typeRoots :: Array String, libs :: Array String
  , bases :: Array Reference, rootDirs :: Array String, specified :: Array String
  , mappings :: Array Paths.Entry, pathsBase :: String, optionSite :: Paths.Site, parseIssues :: Array Paths.Issue
  , baseUrl :: String, baseUrlSite :: Paths.Site
  , hasFiles :: Boolean, hasInclude :: Boolean
  , outDir :: String, rootDir :: String
  , moduleKind :: String, moduleResolution :: String, moduleDetection :: String, skipLibCheck :: Boolean
  , target :: String, experimentalDecorators :: Boolean
  , noEmit :: Boolean, noEmitOnError :: Boolean, noCheck :: Boolean, noUncheckedIndexedAccess :: Boolean, allowUmdGlobalAccess :: Boolean, allowImportingTsExtensions :: Boolean, resolveJsonModule :: Boolean
  , useUnknownInCatchVariables :: Boolean, useDefineForClassFields :: Boolean
  , allowUnreachableCode :: Boolean, noUnusedLocals :: Boolean
  , declaration :: Boolean, emitDeclarationOnly :: Boolean, sourceMap :: Boolean
  , error :: String
  }

defaults :: Config
defaults =
  { files: [], include: [], exclude: [], typePackages: [], typeRoots: [], libs: []
  , hasFiles: false, hasInclude: false, bases: [], rootDirs: [], specified: []
  , mappings: [], pathsBase: "", optionSite: { file: "", index: 0, position: "" }, parseIssues: []
  , baseUrl: "", baseUrlSite: { file: "", index: 0, position: "" }
  , outDir: "", rootDir: ""
  , moduleKind: "", moduleResolution: "", moduleDetection: "", skipLibCheck: false
  , target: "", experimentalDecorators: false
  , noEmit: false, noEmitOnError: false, noCheck: false, noUncheckedIndexedAccess: false, allowUmdGlobalAccess: false, allowImportingTsExtensions: false, resolveJsonModule: false, useUnknownInCatchVariables: true, useDefineForClassFields: true, allowUnreachableCode: true, noUnusedLocals: false, declaration: false, emitDeclarationOnly: false
  , sourceMap: false, error: ""
  }

-- JSONC permits comments and trailing commas. The scanner already consumes
-- trivia. Require JSON string escapes and double quotes for keys and paths.
decode :: String -> Maybe String
decode raw
  | U.take 1 raw /= "\"" || U.takeRight 1 raw /= "\"" = Nothing
  | otherwise = loop 1 Nil
  where
  units = U.toCharArray raw
  at i = fromMaybe '\x0' (A.index units i)
  loop i acc
    | i == A.length units - 1 = Just (U.fromCharArray (A.fromFoldable (L.reverse acc)))
    | i >= A.length units || at i < ' ' = Nothing
    | at i /= '\\' = loop (i + 1) (Cons (at i) acc)
    | otherwise =
        case at (i + 1) of
          '\\' -> loop (i + 2) (Cons '\\' acc)
          '/' -> loop (i + 2) (Cons '/' acc)
          '"' -> loop (i + 2) (Cons '"' acc)
          'n' -> loop (i + 2) (Cons '\n' acc)
          'r' -> loop (i + 2) (Cons '\r' acc)
          't' -> loop (i + 2) (Cons '\t' acc)
          'b' -> loop (i + 2) (Cons '\x08' acc)
          'f' -> loop (i + 2) (Cons '\x0C' acc)
          'u' ->
            let a = hex (at (i + 2))
                b = hex (at (i + 3))
                c = hex (at (i + 4))
                d = hex (at (i + 5))
            in if a < 0 || b < 0 || c < 0 || d < 0 then Nothing
               else case fromCharCode (a * 4096 + b * 256 + c * 16 + d) of
                 Nothing -> Nothing
                 Just ch -> loop (i + 6) (Cons ch acc)
          _ -> Nothing
  hex c
    | c >= '0' && c <= '9' = toCharCode c - 48
    | c >= 'A' && c <= 'F' = toCharCode c - 55
    | c >= 'a' && c <= 'f' = toCharCode c - 87
    | otherwise = -1

type Reference = { name :: String, site :: Paths.Site }

-- The extends and rootDirs arrays can retain valid strings even when
-- another element is malformed. Preserve the token for each diagnostic.
references :: String -> S.Stream -> String -> Int ->
  { refs :: Array Reference, issues :: Array Paths.Issue, next :: Int, error :: String }
references file s key start =
  let token = S.lexeme s
      extending = key == "extends"
      issue i shape =
        { site: Paths.site file s i, code: 5024
        , message: "Compiler option '" <> key <> "' requires a value of type " <> shape <> "." }
      finish refs issues next = { refs: A.fromFoldable (L.reverse refs), issues: A.fromFoldable (L.reverse issues), next, error: "" }
      -- The JSON converter drops nulls before indexing the original
      -- array for errors. Keep the token indices, including nested values.
      collect keys next =
        let allKeys = A.fromFoldable (L.reverse keys)
            values = A.filter (\i -> token i /= "null") allKeys
            entry offset i =
              let pos = fromMaybe i (A.index allKeys offset)
              in case decode (token i) of
                Just name -> { refs: [{ name, site: Paths.site file s pos }], issues: [] }
                Nothing -> { refs: [], issues: [issue pos "string"] }
            items = A.mapWithIndex entry values
        in { refs: A.concatMap _.refs items, issues: A.concatMap _.issues items, next, error: "" }
      read i keys
        | token i == "]" = collect keys (i + 1)
        | otherwise =
            let after = Paths.skipValue s i
            in case token after of
              "," -> read (after + 1) (Cons i keys)
              "]" -> collect (Cons i keys) (after + 1)
              _ -> { refs: [], issues: [], next: after, error: "Expected ',' or ']'." }
  in case token start of
    "[" -> read (start + 1) Nil
    "null" | not extending -> finish Nil Nil (start + 1)
    raw | extending, Just name <- decode raw ->
      finish (Cons { name, site: Paths.site file s start } Nil) Nil (start + 1)
    _ -> finish Nil (Cons (issue start (if extending then "string or Array" else "Array")) Nil) (Paths.skipValue s start)

type Paths = { values :: Array String, next :: Int, error :: String }

paths :: S.Stream -> Int -> Array String -> Paths
paths s i values
  | S.lexeme s i == "]" = { values, next: i + 1, error: "" }
  | otherwise =
      case decode (S.lexeme s i) of
        Nothing -> { values, next: i, error: "Expected a path in double quotes." }
        Just path ->
          let after = S.lexeme s (i + 1)
          in if after == "," || after == "]" then
               paths s (i + if after == "," then 2 else 1) (A.snoc values path)
             else { values, next: i + 1, error: "Expected ',' or ']'." }

option :: Config -> String -> String -> Config
option cfg key raw =
  let value = fromMaybe "" (decode raw)
      flag = raw == "true"
      bool = flag || raw == "false"
      unsupported = cfg { error = "Unsupported compiler option or value '" <> key <> "' = " <> raw <> "." }
  in case key of
    "outDir" | value /= "" -> cfg { outDir = value }
    "rootDir" | value /= "" -> cfg { rootDir = value }
    "declaration" | bool -> cfg { declaration = flag }
    "emitDeclarationOnly" | bool -> cfg { emitDeclarationOnly = flag }
    "sourceMap" | bool -> cfg { sourceMap = flag }
    "noEmit" | bool -> cfg { noEmit = flag }
    "noEmitOnError" | bool -> cfg { noEmitOnError = flag }
    "allowUmdGlobalAccess" | bool -> cfg { allowUmdGlobalAccess = flag }
    "allowImportingTsExtensions" | bool -> cfg { allowImportingTsExtensions = flag }
    "noUncheckedIndexedAccess" | bool -> cfg { noUncheckedIndexedAccess = flag }
    "useUnknownInCatchVariables" | bool -> cfg { useUnknownInCatchVariables = flag }
    "useDefineForClassFields" | bool -> cfg { useDefineForClassFields = flag }
    "allowUnreachableCode" | bool -> cfg { allowUnreachableCode = flag }
    "noUnusedLocals" | bool -> cfg { noUnusedLocals = flag }
    "resolveJsonModule" | bool -> cfg { resolveJsonModule = flag }
    "noCheck" | bool -> cfg { noCheck = flag }
    "strict" | flag -> cfg
    "skipLibCheck" | bool -> cfg { skipLibCheck = flag }
    "experimentalDecorators" | bool -> cfg { experimentalDecorators = flag }
    "pretty" | bool -> cfg
    "module" | validModule (toLower value) -> cfg { moduleKind = toLower value }
    "moduleDetection" | validDetection (toLower value) -> cfg { moduleDetection = toLower value }
    "moduleDetection" -> cfg { error = "error TS6046: Argument for '--moduleDetection' option must be: 'auto', 'legacy', 'force'." }
    "moduleResolution" | validResolution (toLower value) -> cfg { moduleResolution = toLower value }
    "target" | A.elem (toLower value) ["esnext", "es2022", "es2023", "es2024"] -> cfg { target = toLower value }
    _ | flag && A.elem key
        [ "isolatedModules", "stripInternal", "allowSyntheticDefaultImports", "esModuleInterop"
        , "forceConsistentCasingInFileNames", "noImplicitAny", "strictNullChecks"
        , "strictFunctionTypes", "strictBindCallApply", "strictPropertyInitialization"
        , "noImplicitThis", "alwaysStrict"
        , "noImplicitReturns", "noFallthroughCasesInSwitch", "noImplicitOverride"
        , "noPropertyAccessFromIndexSignature", "noErrorTruncation", "allowJs", "checkJs"
        , "removeComments", "preserveConstEnums"
        , "noUnusedLocals", "noUnusedParameters", "noUncheckedSideEffectImports"
        ] -> cfg
    _ | raw == "false" && A.elem key
        [ "declarationMap", "allowJs", "checkJs", "composite", "incremental"
        , "exactOptionalPropertyTypes", "allowUnusedLabels", "allowUnreachableCode"
        , "isolatedModules", "stripInternal", "noErrorTruncation"
        , "removeComments", "preserveConstEnums"
        , "noUnusedLocals", "noUnusedParameters", "noUncheckedSideEffectImports"
        ] -> cfg
    _ -> unsupported

parse :: String -> String -> Config
parse file text =
  let s = S.scan text
  in if S.issueCode s /= 0 then defaults { error = file <> "(" <> S.position s (S.issueAt s) <> "): " <> S.issue s }
     else if S.lexeme s 0 /= "{" then defaults { error = file <> " must contain a JSON object." }
     else fields file s 1 false defaults

-- The paths object consumes its own nested arrays before resuming here.
-- The two states avoid building an intermediate JSON tree.
fields :: String -> S.Stream -> Int -> Boolean -> Config -> Config
fields file s i compiler cfg = case token of
  "}" | not compiler ->
      if i + 1 == S.count s then cfg else failAt (i + 1) "Unexpected tokens after the project configuration."
  "}" -> resume (i + 1) false cfg
  _ | S.lexeme s (i + 1) /= ":" -> failAt i "Expected a property and ':'."
  _ -> case decode token of
      Nothing -> failAt i "Expected a property in double quotes."
      Just key
        | compiler && key == "rootDirs" || not compiler && key == "extends" ->
            let result = references file s key (i + 2)
                changed = if compiler then (mark key) { rootDirs = map _.name result.refs } else cfg { bases = result.refs }
            in if result.error == "" then resume result.next compiler (changed { parseIssues = cfg.parseIssues <> result.issues })
               else failAt result.next result.error
        | compiler && key == "paths" ->
            let result = Paths.parse decode file s (i + 2)
                changed = (mark key) { mappings = result.entries, parseIssues = cfg.parseIssues <> result.issues }
            in if result.syntax == "" then resume result.next true changed else failAt result.next result.syntax
        | compiler && (key == "baseUrl" || key == "ignoreDeprecations") ->
            let next url | key == "baseUrl" = (mark key) { baseUrl = url, baseUrlSite = Paths.site file s i }
                next _ = cfg
                issue = { site: Paths.site file s (i + 2), code: 5024, message: "Compiler option '" <> key <> "' requires a value of type string." }
            in case decode value of
              Just url -> resume (i + 3) true (next (if url == "" then "." else url))
              Nothing | value == "null" -> resume (i + 3) true (next "")
              _ -> resume (Paths.skipValue s (i + 2)) true ((next "") { parseIssues = A.snoc cfg.parseIssues issue })
        | compiler && key == "plugins" ->
            if value /= "[" then failAt (i + 2) "Expected an array for 'plugins'."
            else resume (Paths.skipValue s (i + 2)) true cfg
        | compiler && (key == "types" || key == "typeRoots" || key == "lib") ->
            if value /= "[" then failAt (i + 2) ("Expected an array for '" <> key <> "'.")
            else
              let items = paths s (i + 3) []
                  changed = case key of
                    "types" -> (mark key) { typePackages = items.values }
                    "typeRoots" -> (mark key) { typeRoots = items.values }
                    "lib" -> (mark key) { libs = items.values }
                    _ -> cfg
              in if items.error /= "" then failAt items.next items.error
                 else resume items.next true changed
        | compiler -> resume (i + 3) true (option (mark key) key value)
        | key == "compilerOptions" && value == "{" -> fields file s (i + 3) true (cfg { optionSite = Paths.site file s i })
        | key == "$schema" && S.kind s (i + 2) == "string" -> resume (i + 3) false cfg
        | key == "compileOnSave" && value == "false" -> resume (i + 3) false cfg
        | key == "files" || key == "include" || key == "exclude" ->
            if value /= "[" then failAt (i + 2) ("Expected an array for '" <> key <> "'.")
            else
              let items = paths s (i + 3) []
                  changed = case key of
                    "files" -> cfg { files = items.values, hasFiles = true }
                    "include" -> cfg { include = items.values, hasInclude = true }
                    _ -> (mark key) { exclude = items.values }
              in if items.error /= "" then failAt items.next items.error
                 else resume items.next false changed
        | otherwise -> failAt i ("Unsupported project property '" <> key <> "'.")
  where
  mark key = cfg { specified = A.snoc cfg.specified key }
  token = S.lexeme s i
  value = S.lexeme s (i + 2)
  failAt index message = cfg { error = file <> "(" <> S.position s index <> "): " <> message }
  resume next inOptions changed
    | changed.error /= "" = failAt i changed.error
    | S.lexeme s next == "," = fields file s (next + 1) inOptions changed
    | S.lexeme s next == "}" = fields file s next inOptions changed
    | otherwise = failAt next "Expected ',' or '}'."

-- An absent flag inherits. An explicit false overrides a true in a base.
-- Paths are made absolute at their declaring file before merging.
overlay :: Config -> Config -> Config
overlay parent child =
  let pick :: forall a. String -> a -> a -> a
      pick flag value fallback = if A.elem flag child.specified then value else fallback
  in { files: if child.hasFiles then child.files else parent.files
     , include: if child.hasInclude then child.include else parent.include
     , exclude: pick "exclude" child.exclude parent.exclude
     , hasFiles: child.hasFiles || parent.hasFiles
     , hasInclude: child.hasInclude || parent.hasInclude
     , typePackages: pick "types" child.typePackages parent.typePackages
     , rootDirs: pick "rootDirs" child.rootDirs parent.rootDirs
     , typeRoots: pick "typeRoots" child.typeRoots parent.typeRoots
     , libs: pick "lib" child.libs parent.libs
     , mappings: pick "paths" child.mappings parent.mappings
     , pathsBase: pick "paths" child.pathsBase parent.pathsBase
     , optionSite: child.optionSite, parseIssues: A.nub (parent.parseIssues <> child.parseIssues)
     , baseUrl: pick "baseUrl" child.baseUrl parent.baseUrl
     , baseUrlSite: pick "baseUrl" child.baseUrlSite parent.baseUrlSite
     , outDir: pick "outDir" child.outDir parent.outDir
     , rootDir: pick "rootDir" child.rootDir parent.rootDir
     , moduleKind: pick "module" child.moduleKind parent.moduleKind
     , moduleDetection: pick "moduleDetection" child.moduleDetection parent.moduleDetection
     , moduleResolution: pick "moduleResolution" child.moduleResolution parent.moduleResolution
     , skipLibCheck: pick "skipLibCheck" child.skipLibCheck parent.skipLibCheck
     , noEmit: pick "noEmit" child.noEmit parent.noEmit
     , target: pick "target" child.target parent.target
     , experimentalDecorators: pick "experimentalDecorators" child.experimentalDecorators parent.experimentalDecorators
     , allowUmdGlobalAccess: pick "allowUmdGlobalAccess" child.allowUmdGlobalAccess parent.allowUmdGlobalAccess
     , allowImportingTsExtensions: pick "allowImportingTsExtensions" child.allowImportingTsExtensions parent.allowImportingTsExtensions
     , resolveJsonModule: pick "resolveJsonModule" child.resolveJsonModule parent.resolveJsonModule
     , noUncheckedIndexedAccess: pick "noUncheckedIndexedAccess" child.noUncheckedIndexedAccess parent.noUncheckedIndexedAccess
     , useUnknownInCatchVariables: pick "useUnknownInCatchVariables" child.useUnknownInCatchVariables parent.useUnknownInCatchVariables
     , useDefineForClassFields: pick "useDefineForClassFields" child.useDefineForClassFields parent.useDefineForClassFields
     , allowUnreachableCode: pick "allowUnreachableCode" child.allowUnreachableCode parent.allowUnreachableCode
     , noUnusedLocals: pick "noUnusedLocals" child.noUnusedLocals parent.noUnusedLocals
     , noCheck: pick "noCheck" child.noCheck parent.noCheck
     , noEmitOnError: pick "noEmitOnError" child.noEmitOnError parent.noEmitOnError
     , sourceMap: pick "sourceMap" child.sourceMap parent.sourceMap
     , declaration: pick "declaration" child.declaration parent.declaration
     , emitDeclarationOnly: pick "emitDeclarationOnly" child.emitDeclarationOnly parent.emitDeclarationOnly
     , specified: A.nub (parent.specified <> child.specified), bases: []
     , error: if parent.error == "" then child.error else parent.error
     }
