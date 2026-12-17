module Typurs.Check.Web (names, events, timers, global, definition) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Check.Async (promise)
import Typurs.Syntax (FieldKind(..), Field, Type(..), typeParam)

-- Keep references lazy. Recursive instance methods like Response.clone()
-- must not recursively construct their own return type.
ref :: String -> Type
ref name = TNamed (-2) name []

names :: Array String
names = [ "Event", "MessageEvent", "Window", "URL", "URLSearchParams", "Headers", "Request", "Response", "RequestInit"
        , "ResponseInit", "RequestRedirect", "RequestCredentials", "RequestMode"
        , "RequestInfo", "HeadersInit", "BodyInit", "JSON", "Element", "HTMLElement", "HTMLButtonElement"
        , "TextEncoder", "TextEncoderCommon", "TextEncoderEncodeIntoResult", "TextDecoder", "TextDecoderCommon"
        , "TextDecoderOptions", "TextDecodeOptions", "Crypto"
        , "TimerHandler", "ResizeObserver", "ResizeObserverCallback", "ResizeObserverEntry", "ResizeObserverSize"
        , "ResizeObserverOptions", "ResizeObserverBoxOptions", "DOMRectReadOnly", "DOMRectInit" ]

timers :: Array String
timers = ["setTimeout", "setInterval", "clearTimeout", "clearInterval"]

field :: FieldKind -> String -> Type -> Field
field kind name ty = { at: -1, kind, name, ty, numeric: false, optional: false }

prop :: String -> Type -> Field
prop = field NamedKey

opt :: String -> Type -> Field
opt name ty = (prop name ty) { optional = true }

fn :: Array Type -> Array Type -> Type -> Type
fn required optional result =
  -- A method can escape into a declaration as a standalone function.
  -- Each parameter then needs a distinct binding name.
  let p i ty =
        let name = if i == 0 then "value" else "value" <> show (i + 1)
        in { at: -1, name, ty, optional: i >= A.length required, rest: false, pattern: Nothing }
  in TFunction [] (A.mapWithIndex p (required <> optional)) result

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
  name | name == "setTimeout" || name == "setInterval" ->
    let arg key ty optional rest = { at: -1, name: key, ty, optional, rest, pattern: Nothing }
    in Just (TFunction [] [arg "handler" (ref "TimerHandler") false false, arg "timeout" TNumber true false,
          arg "args" (TArray TAny) false true] TNumber)
  name | name == "clearTimeout" || name == "clearInterval" -> Just (fn [TUnion [TNumber, TUndefined]] [] TVoid)
  "TextEncoder" -> Just (constructor "TextEncoder" [] [])
  "TextDecoder" -> Just (constructor "TextDecoder" [] [TString, ref "TextDecoderOptions"])
  "Crypto" -> Just (constructor "Crypto" [] [])
  "crypto" -> Just (ref "Crypto")
  "ResizeObserver" -> Just (constructor "ResizeObserver" [ref "ResizeObserverCallback"] [])
  "ResizeObserverEntry" -> Just (constructor "ResizeObserverEntry" [] [])
  "ResizeObserverSize" -> Just (constructor "ResizeObserverSize" [] [])
  "DOMRectReadOnly" ->
    let rect = ref "DOMRectReadOnly"
    in Just (TObject [field ClassKey "" (fn [] (A.replicate 4 TNumber) rect),
         prop "prototype" rect, method "fromRect" [] [ref "DOMRectInit"] rect])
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
  name | A.elem name ["Element", "HTMLElement", "HTMLButtonElement"] -> Just (constructor name [] [])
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
      element = [ prop "id" TString, prop "className" TString, field ReadonlyKey "tagName" TString
                , prop "innerHTML" TString, prop "textContent" (TUnion [TString, TNull])
                , method "remove" [] [] TVoid, method "getAttribute" [TString] [] (TUnion [TString, TNull])
                , method "setAttribute" [TString, TString] [] TVoid, method "removeAttribute" [TString] [] TVoid ]
      handler key = prop key (TUnion [fn [ref "Event"] [] TAny, TNull])
      html = element <> map handler ["onclick", "onkeydown", "onkeyup", "onchange", "oninput", "onfocus", "onblur"] <>
                        [ prop "title" TString, prop "innerText" TString, prop "hidden" TBoolean
                        , prop "tabIndex" TNumber, method "click" [] [] TVoid, method "blur" [] [] TVoid
                        , method "focus" [] [] TVoid ]
      encoding = field ReadonlyKey "encoding" TString
      decoding = [ encoding, field ReadonlyKey "fatal" TBoolean, field ReadonlyKey "ignoreBOM" TBoolean ]
      buffered key kind = TNamed (-2) key [{ at: -1, ty: ref kind }]
  in case name of
    "TextDecodeOptions" -> TObject [opt "stream" TBoolean]
    "TextDecoderOptions" -> TObject [opt "fatal" TBoolean, opt "ignoreBOM" TBoolean]
    "TextDecoderCommon" -> TObject decoding
    "TextDecoder" -> TObject (decoding <>
      [method "decode" [] [ref "AllowSharedBufferSource", ref "TextDecodeOptions"] TString])
    "TextEncoderEncodeIntoResult" -> TObject [prop "read" TNumber, prop "written" TNumber]
    "TextEncoderCommon" -> TObject [encoding]
    "TextEncoder" -> TObject
      [ encoding, method "encode" [] [TString] (buffered "Uint8Array" "ArrayBuffer")
      , method "encodeInto" [TString, buffered "Uint8Array" "ArrayBufferLike"] [] (ref "TextEncoderEncodeIntoResult") ]
    "Crypto" ->
      -- Exclude<BufferSource, ArrayBuffer> leaves the non-shared view.
      -- Preserve the concrete view supplied by the caller in the result.
      let view = (typeParam (-1) "T") { constraint = buffered "ArrayBufferView" "ArrayBuffer" }
          t = TNamed (-1) "T" []
          array = { at: -1, name: "array", ty: t, optional: false, rest: false, pattern: Nothing }
          chunk tail = { headAt: -1, ty: TString, tail }
          uuid = TTemplate "`${" (A.snoc (A.replicate 4 (chunk "}-${")) (chunk "}`"))
      in TObject [ field MethodKey "getRandomValues" (TFunction [view] [array] t)
                 , method "randomUUID" [] [] uuid ]
    "Element" -> TObject element
    "HTMLElement" -> TObject html
    "HTMLButtonElement" -> TObject (html <> [ prop "disabled" TBoolean, prop "name" TString, prop "value" TString
      , prop "type" (choices ["button", "reset", "submit"]), method "checkValidity" [] [] TBoolean
      , method "reportValidity" [] [] TBoolean, method "setCustomValidity" [TString] [] TVoid ])
    "TimerHandler" -> TUnion [TString, ref "Function"]
    "ResizeObserver" -> TObject
      [method "disconnect" [] [] TVoid, method "observe" [ref "Element"] [ref "ResizeObserverOptions"] TVoid,
       method "unobserve" [ref "Element"] [] TVoid]
    "ResizeObserverCallback" -> fn [TArray (ref "ResizeObserverEntry"), ref "ResizeObserver"] [] TVoid
    "ResizeObserverEntry" ->
      let size key = field ReadonlyKey key (TReadonlyArray (ref "ResizeObserverSize"))
      in TObject [size "borderBoxSize", size "contentBoxSize", size "devicePixelContentBoxSize",
           field ReadonlyKey "contentRect" (ref "DOMRectReadOnly"), field ReadonlyKey "target" (ref "Element")]
    "ResizeObserverSize" -> TObject [field ReadonlyKey "blockSize" TNumber, field ReadonlyKey "inlineSize" TNumber]
    "ResizeObserverOptions" -> TObject [opt "box" (ref "ResizeObserverBoxOptions")]
    "ResizeObserverBoxOptions" -> choices ["border-box", "content-box", "device-pixel-content-box"]
    "DOMRectReadOnly" ->
      let value key = field ReadonlyKey key TNumber
      in TObject (A.cons (method "toJSON" [] [] TAny) (map value ["bottom", "height", "left", "right", "top", "width", "x", "y"]))
    "DOMRectInit" -> TObject (map (flip opt TNumber) ["height", "width", "x", "y"])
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
