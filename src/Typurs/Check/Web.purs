module Typurs.Check.Web (names, events, global, definition) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Check.Async (promise)
import Typurs.Syntax (FieldKind(..), Field, Type(..))

-- Keep references lazy. Recursive instance methods like Response.clone()
-- must not recursively construct their own return type.
ref :: String -> Type
ref name = TNamed (-2) name []

names :: Array String
names = [ "Event", "MessageEvent", "Window", "URL", "URLSearchParams", "Headers", "Request", "Response", "RequestInit"
        , "ResponseInit", "RequestRedirect", "RequestCredentials", "RequestMode"
        , "RequestInfo", "HeadersInit", "BodyInit", "JSON" ]

field :: FieldKind -> String -> Type -> Field
field kind name ty = { at: -1, kind, name, ty, numeric: false, optional: false }

prop :: String -> Type -> Field
prop = field NamedKey

opt :: String -> Type -> Field
opt name ty = (prop name ty) { optional = true }

fn :: Array Type -> Array Type -> Type -> Type
fn required optional result =
  let p flag ty = { at: -1, name: "value", ty, optional: flag, rest: false, pattern: Nothing }
  in TFunction [] (map (p false) required <> map (p true) optional) result

method :: String -> Array Type -> Array Type -> Type -> Field
method key required optional result = field MethodKey key (fn required optional result)

constructor :: String -> Array Type -> Array Type -> Type
constructor name args options =
  TObject [field ClassKey "" (fn args options (ref name)), prop "prototype" (ref name)]

dictionary :: Type
dictionary = TObject [field (IndexKey false TString) "key" TString]

choices :: Array String -> Type
choices values = TUnion (map (\s -> TLiteral (show s) TString) values)

events :: Array String
events = [ "onmessage", "onmessageerror", "ononline", "onoffline", "onload", "onunload", "onfocus", "onblur"
         , "onresize", "onchange", "oninput", "onabort", "onscroll", "onbeforeprint", "onafterprint" ]

global :: String -> Maybe Type
global = case _ of
  name | A.elem name events ->
    let event = if name == "onmessage" || name == "onmessageerror" then ref "MessageEvent" else ref "Event"
    in Just (TUnion [fn [event] [] TAny, TNull])
  "fetch" -> Just (fn [ref "RequestInfo"] [ref "RequestInit"] (promise (ref "Response")))
  "URL" -> Just (constructor "URL" [TUnion [TString, ref "URL"]] [TUnion [TString, ref "URL"]])
  "URLSearchParams" -> Just (constructor "URLSearchParams" []
    [TUnion [TString, dictionary, TArray (TArray TString), ref "URLSearchParams"]])
  "Headers" -> Just (constructor "Headers" [] [ref "HeadersInit"])
  "Request" -> Just (constructor "Request" [ref "RequestInfo"] [ref "RequestInit"])
  "Response" -> Just (constructor "Response" [] [TUnion [ref "BodyInit", TNull], ref "ResponseInit"])
  "JSON" -> Just (ref "JSON")
  _ -> Nothing

definition :: String -> Type
definition name =
  let body = [ prop "bodyUsed" TBoolean, method "text" [] [] (promise TString)
             , method "json" [] [] (promise TAny), method "clone" [] [] (ref name)
             , prop "headers" (ref "Headers"), prop "url" TString ]
      strings = [ method "append" [TString, TString] [] TVoid, method "set" [TString, TString] [] TVoid
                , method "get" [TString] [] (TUnion [TString, TNull]) ]
      event = [prop "bubbles" TBoolean, prop "cancelable" TBoolean, prop "defaultPrevented" TBoolean
              , prop "timeStamp" TNumber, prop "type" TString, method "preventDefault" [] [] TVoid
              , method "stopPropagation" [] [] TVoid, method "stopImmediatePropagation" [] [] TVoid]
  in case name of
    "Event" -> TObject event
    "MessageEvent" -> TObject (event <> [prop "data" TAny, prop "lastEventId" TString, prop "origin" TString])
    "RequestInfo" -> TUnion [TString, ref "URL", ref "Request"]
    "RequestRedirect" -> choices ["error", "follow", "manual"]
    "RequestCredentials" -> choices ["include", "omit", "same-origin"]
    "RequestMode" -> choices ["cors", "navigate", "no-cors", "same-origin"]
    "HeadersInit" -> TUnion [dictionary, ref "Headers", TArray (TArray TString)]
    "BodyInit" -> TUnion [TString, ref "URLSearchParams"]
    "RequestInit" -> TObject
      [ opt "method" TString, opt "headers" (ref "HeadersInit"), opt "body" (TUnion [ref "BodyInit", TNull])
      , opt "redirect" (ref "RequestRedirect"), opt "credentials" (ref "RequestCredentials")
      , opt "mode" (ref "RequestMode"), opt "keepalive" TBoolean, opt "referrer" TString
      , opt "integrity" TString, opt "cache" (choices ["default", "force-cache", "no-cache", "no-store", "only-if-cached", "reload"]) ]
    "Request" -> TObject (body <> [prop "method" TString, prop "redirect" (ref "RequestRedirect"),
      prop "credentials" (ref "RequestCredentials"), prop "mode" (ref "RequestMode")])
    "ResponseInit" -> TObject [opt "headers" (ref "HeadersInit"), opt "status" TNumber, opt "statusText" TString]
    "Response" -> TObject (body <> [prop "status" TNumber, prop "statusText" TString, prop "ok" TBoolean,
      prop "redirected" TBoolean, prop "type" (choices ["basic", "cors", "default", "error", "opaque", "opaqueredirect"])])
    "Headers" -> TObject (strings <> [method "has" [TString] [] TBoolean, method "delete" [TString] [] TVoid,
      method "getSetCookie" [] [] (TArray TString)])
    "URLSearchParams" -> TObject (strings <> [method "has" [TString] [TString] TBoolean, method "delete" [TString] [TString] TVoid,
      method "getAll" [TString] [] (TArray TString), prop "size" TNumber, method "sort" [] [] TVoid])
    "URL" -> TObject ([prop "searchParams" (ref "URLSearchParams"), method "toJSON" [] [] TString] <>
      map (\key -> prop key TString) ["hash", "host", "hostname", "href", "origin", "password", "pathname", "port", "protocol", "search", "username"])
    "JSON" ->
      let callback = fn [TString, TAny] [] TAny
          replacer = TUnion [callback, TArray (TUnion [TNumber, TString]), TNull]
      in TObject [method "parse" [TString] [callback] TAny, method "stringify" [TAny] [replacer, TUnion [TNumber, TString]] TString]
    _ -> ref name
