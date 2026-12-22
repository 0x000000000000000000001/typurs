module Typurs.Check.Web (names, events, timers, eventTarget, global, definition, generic, application) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..))
import Typurs.Check.Async (promise)
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Standard as Standard
import Typurs.Syntax (FieldKind(..), Field, Type(..), typeParam, syntheticTuple)

-- Keep references lazy. Recursive instance methods like Response.clone()
-- must not recursively construct their own return type.
ref :: String -> Type
ref name = TNamed (-2) name []

elements :: Array String
elements = [ "Element", "HTMLElement", "HTMLButtonElement", "HTMLSpanElement", "HTMLDivElement", "HTMLCanvasElement"
           , "SVGElement", "SVGGraphicsElement", "SVGGeometryElement", "SVGRectElement", "SVGCircleElement" ]

names :: Array String
names = [ "EventTarget", "Event", "EventInit", "CustomEvent", "CustomEventInit", "MessageEvent", "Storage", "Window", "URL", "URLSearchParams", "Headers", "Request", "Response", "RequestInit"
        , "KeyboardEvent", "MouseEvent", "PointerEvent", "FocusEvent"
        , "WindowEventMap", "EventListener", "EventListenerObject", "EventListenerOrEventListenerObject"
        , "AddEventListenerOptions", "EventListenerOptions", "AbortSignal", "Document"
        , "SVGAnimatedLength", "SVGLength", "SVGAnimatedNumber"
        , "ResponseInit", "RequestRedirect", "RequestCredentials", "RequestMode"
        , "RequestInfo", "HeadersInit", "BodyInit", "JSON"
        , "FormData", "FormDataEntryValue", "WebSocket", "CloseEvent"
        , "Blob", "File", "FileList", "BlobPart", "EndingType", "BlobPropertyBag", "FilePropertyBag"
        , "ReadableStream", "ReadableStreamDefaultReader", "ReadableStreamReadResult"
        , "TextEncoder", "TextEncoderCommon", "TextEncoderEncodeIntoResult", "TextDecoder", "TextDecoderCommon"
        , "TextDecoderOptions", "TextDecodeOptions", "Crypto", "SubtleCrypto", "CryptoKey", "JsonWebKey"
        , "AlgorithmIdentifier", "HashAlgorithmIdentifier", "KeyFormat", "KeyUsage"
        , "Node", "ParentNode", "ChildNode", "AnimationFrameProvider", "FrameRequestCallback", "DOMHighResTimeStamp"
        , "TimerHandler", "ResizeObserver", "ResizeObserverCallback", "ResizeObserverEntry", "ResizeObserverSize"
        , "ResizeObserverOptions", "ResizeObserverBoxOptions", "DOMRectReadOnly", "DOMRectInit" ] <> elements

timers :: Array String
timers = ["setTimeout", "setInterval", "clearTimeout", "clearInterval", "cancelAnimationFrame", "requestAnimationFrame"]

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

animationFrame :: Array Field
animationFrame =
  [ method "cancelAnimationFrame" [TNumber] [] TVoid
  , method "requestAnimationFrame" [ref "FrameRequestCallback"] [] TNumber ]

-- EventTarget is shared by nodes, windows and abort signals.
eventTarget :: Array Field
eventTarget =
  let listener = TUnion [ref "EventListener", ref "EventListenerObject", TNull]
      options entry = TUnion [TBoolean, ref entry]
  in [ method "addEventListener" [TString, listener] [options "AddEventListenerOptions"] TVoid
     , method "removeEventListener" [TString, listener] [options "EventListenerOptions"] TVoid
     , method "dispatchEvent" [ref "Event"] [] TBoolean ]

-- Mutation methods return the same subtype that was inserted or removed.
-- Use lazy library references for the parent and child relationships.
node :: Array Field
node =
  let child = (typeParam (-1) "T") { constraint = ref "Node" }
      t = TNamed (-1) "T" []
      mutate key = field MethodKey key (TFunction [child] [Standard.param false t] t)
      nullable name = TUnion [ref name, TNull]
  in eventTarget <> [ field ReadonlyKey "nodeName" TString, field ReadonlyKey "nodeType" TNumber
     , field ReadonlyKey "parentNode" (nullable "ParentNode"), field ReadonlyKey "parentElement" (nullable "HTMLElement")
     , field ReadonlyKey "isConnected" TBoolean, prop "textContent" (TUnion [TString, TNull])
     , method "contains" [nullable "Node"] [] TBoolean, method "hasChildNodes" [] [] TBoolean
     , mutate "appendChild", mutate "removeChild" ]

-- Literal tag overloads precede the general contextual selector.
selector :: Type
selector =
  let nullable t = TUnion [t, TNull]
      tag key name = field CallKey "" (fn [TLiteral (show key) TString] [] (nullable (ref name)))
      element = ref "Element"
      param = (typeParam (-1) "E") { constraint = element, defaultType = element }
      general = TFunction [param] [Standard.param false TString] (nullable (TNamed (-1) "E" []))
  in TObject
    [ tag "div" "HTMLDivElement", tag "span" "HTMLSpanElement", tag "button" "HTMLButtonElement"
    , tag "canvas" "HTMLCanvasElement", tag "rect" "SVGRectElement", tag "circle" "SVGCircleElement"
    , field CallKey "" general ]

parentNode :: Array Field
parentNode = node <> [field ReadonlyKey "childElementCount" TNumber, field MethodKey "querySelector" selector]

childNode :: Array Field
childNode = node <> [method "remove" [] [] TVoid]

global :: String -> Maybe Type
global = case _ of
  name | name == "setTimeout" || name == "setInterval" ->
    let arg key ty optional rest = { at: -1, name: key, ty, optional, rest, pattern: Nothing }
    in Just (TFunction [] [arg "handler" (ref "TimerHandler") false false, arg "timeout" TNumber true false,
          arg "args" (TArray TAny) false true] TNumber)
  name | name == "clearTimeout" || name == "clearInterval" -> Just (fn [TUnion [TNumber, TUndefined]] [] TVoid)
  name | Just entry <- A.find (\f -> f.name == name) animationFrame -> Just entry.ty
  "alert" -> Just (fn [] [TAny] TVoid)
  "EventTarget" -> Just (constructor "EventTarget" [] [])
  "Event" -> Just (constructor "Event" [TString] [ref "EventInit"])
  "CustomEvent" -> Just (constructor "CustomEvent" [TString] [ref "CustomEventInit"])
  "document" -> Just (ref "Document")
  "Document" -> Just (constructor "Document" [] [])
  "Node" -> Just (constructor "Node" [] [])
  "Blob" -> Just (constructor "Blob" [] [TArray (ref "BlobPart"), ref "BlobPropertyBag"])
  "File" -> Just (constructor "File" [TArray (ref "BlobPart"), TString] [ref "FilePropertyBag"])
  "FileList" -> Just (constructor "FileList" [] [])
  "TextEncoder" -> Just (constructor "TextEncoder" [] [])
  "TextDecoder" -> Just (constructor "TextDecoder" [] [TString, ref "TextDecoderOptions"])
  "Storage" -> Just (constructor "Storage" [] [])
  "localStorage" -> Just (ref "Storage")
  "sessionStorage" -> Just (ref "Storage")
  "Crypto" -> Just (constructor "Crypto" [] [])
  "crypto" -> Just (ref "Crypto")
  "SubtleCrypto" -> Just (constructor "SubtleCrypto" [] [])
  "CryptoKey" -> Just (constructor "CryptoKey" [] [])
  "FormData" -> Just (constructor "FormData" [] [ref "HTMLElement"])
  "WebSocket" ->
    let ws = ref "WebSocket"
        code key = field ReadonlyKey key TNumber
    in Just (TObject
         [ field ClassKey "" (fn [TUnion [TString, ref "URL"]] [TUnion [TString, TArray TString]] ws)
         , prop "prototype" ws
         , code "CONNECTING", code "OPEN", code "CLOSING", code "CLOSED" ])
  "btoa" -> Just (fn [TString] [] TString)
  "atob" -> Just (fn [TString] [] TString)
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
  name | A.elem name elements -> Just (constructor name [] [])
  "JSON" -> Just (ref "JSON")
  _ -> Nothing

-- Blob.stream() carries the backing buffer through the stream, reader
-- and read result. Keep recursive stream references lazy, like Response.
generic :: String -> Boolean
generic n = A.elem n ["ReadableStream", "ReadableStreamDefaultReader", "ReadableStreamReadResult", "MessageEvent", "CustomEvent", "CustomEventInit"]

application :: String -> Array Type -> Type
application name types =
  let item = case A.head types of
        Just t -> t
        Nothing -> TAny
      stream = Standard.ref "ReadableStream" [item]
      reader = Standard.ref "ReadableStreamDefaultReader" [item]
      done finished result = TObject
        [ prop "done" (TLiteral (show finished) TBoolean), prop "value" result ]
      cancel = method "cancel" [] [TAny] (promise TVoid)
      iteratorOptions = TObject [opt "preventCancel" TBoolean]
      iterator = fn [] [iteratorOptions] (Standard.ref "AsyncIteratorObject" [item, TUndefined, TUnknown])
  in case name of
    "MessageEvent" -> TObject (eventFields <> [field ReadonlyKey "data" item, field ReadonlyKey "lastEventId" TString
      , field ReadonlyKey "origin" TString])
    "CustomEvent" -> TObject (eventFields <>
      [ field ReadonlyKey "detail" item
      , method "initCustomEvent" [TString] [TBoolean, TBoolean, item] TVoid ])
    "CustomEventInit" -> TObject
      [ opt "bubbles" TBoolean, opt "cancelable" TBoolean, opt "composed" TBoolean, opt "detail" item ]
    "ReadableStreamReadResult" -> TUnion
      [done false item, done true (TUnion [item, TUndefined])]
    "ReadableStreamDefaultReader" -> TObject
      [ field ReadonlyKey "closed" (promise TVoid), cancel
      , method "read" [] [] (promise (Standard.ref "ReadableStreamReadResult" [item]))
      , method "releaseLock" [] [] TVoid ]
    _ -> TObject
      [ field ReadonlyKey "locked" TBoolean, cancel, method "getReader" [] [] reader
      , method "tee" [] [] (syntheticTuple false [stream, stream])
      , field MethodKey "values" iterator
      , field (ComputedKey false Iterators.asyncKey) "Symbol.asyncIterator" iterator ]

blob :: Array Field
blob =
  let bytes = Standard.ref "Uint8Array" [ref "ArrayBuffer"]
  in
    [ field ReadonlyKey "size" TNumber, field ReadonlyKey "type" TString
    , method "text" [] [] (promise TString)
    , method "arrayBuffer" [] [] (promise (ref "ArrayBuffer"))
    , method "bytes" [] [] (promise bytes)
    , method "slice" [] [TNumber, TNumber, TString] (ref "Blob")
    , method "stream" [] [] (Standard.ref "ReadableStream" [bytes]) ]

bag :: Array Field
bag = [opt "endings" (ref "EndingType"), opt "type" TString]

eventFields :: Array Field
eventFields =
  [field ReadonlyKey "bubbles" TBoolean, field ReadonlyKey "cancelable" TBoolean, field ReadonlyKey "defaultPrevented" TBoolean
  , field ReadonlyKey "target" (TUnion [ref "EventTarget", TNull])
  , field ReadonlyKey "currentTarget" (TUnion [ref "EventTarget", TNull])
  , field ReadonlyKey "composed" TBoolean
  , field ReadonlyKey "timeStamp" TNumber, field ReadonlyKey "type" TString, method "preventDefault" [] [] TVoid
  , method "stopPropagation" [] [] TVoid, method "stopImmediatePropagation" [] [] TVoid]

relatedTarget :: Field
relatedTarget = field ReadonlyKey "relatedTarget" (TUnion [ref "EventTarget", TNull])

modifiers :: Array Field
modifiers = map (\key -> field ReadonlyKey key TBoolean) ["shiftKey", "altKey", "ctrlKey", "metaKey"]

mouseFields :: Array Field
mouseFields = eventFields <> modifiers <> [relatedTarget] <>
  map (\key -> field ReadonlyKey key TNumber)
    ["button", "buttons", "clientX", "clientY", "offsetX", "offsetY", "pageX", "pageY", "screenX", "screenY"]

definition :: String -> Type
definition name =
  let bytes = Standard.ref "Uint8Array" [ref "ArrayBuffer"]
      body = [ field ReadonlyKey "body" (TUnion [Standard.ref "ReadableStream" [bytes], TNull])
             , prop "bodyUsed" TBoolean, method "text" [] [] (promise TString)
             , method "json" [] [] (promise TAny), method "arrayBuffer" [] [] (promise (ref "ArrayBuffer"))
             , method "blob" [] [] (promise (ref "Blob")), method "bytes" [] [] (promise bytes)
             , method "formData" [] [] (promise (ref "FormData"))
             , method "clone" [] [] (ref name)
             , prop "headers" (ref "Headers"), prop "url" TString ]
      strings = [ method "append" [TString, TString] [] TVoid, method "set" [TString, TString] [] TVoid
                , method "get" [TString] [] (TUnion [TString, TNull]) ]
      element = parentNode <> [ prop "id" TString, prop "className" TString, field ReadonlyKey "tagName" TString
                , prop "innerHTML" TString
                , method "remove" [] [] TVoid, method "getAttribute" [TString] [] (TUnion [TString, TNull])
                , method "setAttribute" [TString, TString] [] TVoid, method "removeAttribute" [TString] [] TVoid ]
      eventFor = case _ of
        "onclick" -> "PointerEvent"
        "onkeydown" -> "KeyboardEvent"
        "onkeyup" -> "KeyboardEvent"
        "onfocus" -> "FocusEvent"
        "onblur" -> "FocusEvent"
        _ -> "Event"
      handler key = prop key (TUnion [fn [ref (eventFor key)] [] TAny, TNull])
      html = element <> map handler ["onclick", "onkeydown", "onkeyup", "onchange", "oninput", "onfocus", "onblur"] <>
                        [ prop "title" TString, prop "innerText" TString, prop "hidden" TBoolean
                        , prop "tabIndex" TNumber, method "click" [] [] TVoid, method "blur" [] [] TVoid
                        , method "focus" [] [] TVoid ]
      svg = element <> [field ReadonlyKey "ownerSVGElement" (TUnion [ref "SVGElement", TNull])
                       , field ReadonlyKey "viewportElement" (TUnion [ref "SVGElement", TNull])]
      graphics = svg <> [method "getBBox" [] [] (ref "DOMRectReadOnly")]
      geometry = graphics <> [field ReadonlyKey "pathLength" (ref "SVGAnimatedNumber"), method "getTotalLength" [] [] TNumber]
      shape keys = TObject (geometry <> map (\key -> field ReadonlyKey key (ref "SVGAnimatedLength")) keys)
      animated ty = TObject [field ReadonlyKey "baseVal" ty, field ReadonlyKey "animVal" ty]
      encoding = field ReadonlyKey "encoding" TString
      decoding = [ encoding, field ReadonlyKey "fatal" TBoolean, field ReadonlyKey "ignoreBOM" TBoolean ]
      buffered key kind = TNamed (-2) key [{ at: -1, ty: ref kind }]
  in case name of
    "EndingType" -> choices ["transparent", "native"]
    "BlobPart" -> TUnion [ref "BufferSource", ref "Blob", TString]
    "BlobPropertyBag" -> TObject bag
    "FilePropertyBag" -> TObject (A.snoc bag (opt "lastModified" TNumber))
    "Blob" -> TObject blob
    "File" -> TObject (blob <>
      [ field ReadonlyKey "name" TString, field ReadonlyKey "lastModified" TNumber
      , field ReadonlyKey "webkitRelativePath" TString ])
    "FileList" -> TObject
      [ field ReadonlyKey "length" TNumber, field (IndexKey false TNumber) "index" (ref "File")
      , method "item" [TNumber] [] (TUnion [ref "File", TNull])
      , field (ComputedKey false Iterators.key) "Symbol.iterator" (Iterators.method "ArrayIterator" (ref "File")) ]
    "Storage" -> TObject
      [ field ReadonlyKey "length" TNumber, field (IndexKey false TString) "key" TAny
      , method "clear" [] [] TVoid, method "key" [TNumber] [] (TUnion [TString, TNull])
      , method "getItem" [TString] [] (TUnion [TString, TNull])
      , method "setItem" [TString, TString] [] TVoid, method "removeItem" [TString] [] TVoid ]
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
      in TObject [ field ReadonlyKey "subtle" (ref "SubtleCrypto")
                 , field MethodKey "getRandomValues" (TFunction [view] [array] t)
                 , method "randomUUID" [] [] uuid ]
    "AlgorithmIdentifier" -> TUnion [TString, TObject [prop "name" TString]]
    "HashAlgorithmIdentifier" -> ref "AlgorithmIdentifier"
    "KeyFormat" -> choices ["jwk", "pkcs8", "raw", "spki"]
    "KeyUsage" -> choices ["decrypt", "deriveBits", "deriveKey", "encrypt", "sign", "unwrapKey", "verify", "wrapKey"]
    "JsonWebKey" -> TObject
      [ opt "alg" TString, opt "crv" TString, opt "d" TString, opt "dp" TString, opt "dq" TString
      , opt "e" TString, opt "ext" TBoolean, opt "k" TString, opt "key_ops" (TArray TString)
      , opt "kty" TString, opt "n" TString, opt "p" TString, opt "q" TString, opt "qi" TString
      , opt "use" TString, opt "x" TString, opt "y" TString ]
    "CryptoKey" -> TObject
      [ field ReadonlyKey "algorithm" (TObject [prop "name" TString])
      , field ReadonlyKey "extractable" TBoolean
      , field ReadonlyKey "type" (choices ["private", "public", "secret"])
      , field ReadonlyKey "usages" (TArray (ref "KeyUsage")) ]
    "SubtleCrypto" ->
      let alg = ref "AlgorithmIdentifier"
          buf = ref "BufferSource"
          key = ref "CryptoKey"
          usages = TReadonlyArray (ref "KeyUsage")
          ab = promise (ref "ArrayBuffer")
          importKey = TIntersection
            [ fn [TLiteral "\"jwk\"" TString, ref "JsonWebKey", alg, TBoolean, usages] [] (promise key)
            , fn [choices ["pkcs8", "raw", "spki"], buf, alg, TBoolean, usages] [] (promise key) ]
          exportKey = TIntersection
            [ fn [TLiteral "\"jwk\"" TString, key] [] (promise (ref "JsonWebKey"))
            , fn [choices ["pkcs8", "raw", "spki"], key] [] ab ]
      in TObject
           [ method "digest" [ref "AlgorithmIdentifier", buf] [] ab
           , method "sign" [alg, key, buf] [] ab
           , method "verify" [alg, key, buf, buf] [] (promise TBoolean)
           , method "encrypt" [alg, key, buf] [] ab
           , method "decrypt" [alg, key, buf] [] ab
           , field MethodKey "importKey" importKey
           , field MethodKey "exportKey" exportKey
           , method "generateKey" [alg, TBoolean, usages] [] (promise TAny)
           , method "deriveBits" [alg, key, TNumber] [] ab
           , method "deriveKey" [alg, key, alg, TBoolean, usages] [] (promise key)
           , method "wrapKey" [ref "KeyFormat", key, key, alg] [] ab
           , method "unwrapKey" [ref "KeyFormat", buf, key, alg, alg, TBoolean, usages] [] (promise key) ]
    "FormDataEntryValue" -> TUnion [ref "File", TString]
    "FormData" ->
      let val = ref "FormDataEntryValue"
          pair = syntheticTuple false [TString, val]
          iter ty = fn [] [] (Standard.ref "ArrayIterator" [ty])
          cb = fn [val, TString, ref "FormData"] [] TVoid
      in TObject
           [ method "append" [TString, TUnion [TString, ref "Blob"]] [TString] TVoid
           , method "delete" [TString] [] TVoid
           , method "get" [TString] [] (TUnion [val, TNull])
           , method "getAll" [TString] [] (TArray val)
           , method "has" [TString] [] TBoolean
           , method "set" [TString, TUnion [TString, ref "Blob"]] [TString] TVoid
           , method "forEach" [cb] [TAny] TVoid
           , field MethodKey "entries" (iter pair)
           , field MethodKey "keys" (iter TString)
           , field MethodKey "values" (iter val)
           , field (ComputedKey false Iterators.key) "Symbol.iterator" (iter pair) ]
    "CloseEvent" -> TObject (eventFields <>
      [ field ReadonlyKey "code" TNumber, field ReadonlyKey "reason" TString, field ReadonlyKey "wasClean" TBoolean ])
    "WebSocket" ->
      let code key = field ReadonlyKey key TNumber
          cb ev = TUnion [fn [ref ev] [] TAny, TNull]
      in TObject (eventTarget <>
           [ field ReadonlyKey "binaryType" (choices ["arraybuffer", "blob"])
           , field ReadonlyKey "bufferedAmount" TNumber
           , field ReadonlyKey "extensions" TString
           , field ReadonlyKey "protocol" TString
           , field ReadonlyKey "readyState" TNumber
           , field ReadonlyKey "url" TString
           , prop "onclose" (cb "CloseEvent"), prop "onerror" (cb "Event")
           , prop "onmessage" (cb "MessageEvent"), prop "onopen" (cb "Event")
           , method "close" [] [TNumber, TString] TVoid
           , method "send" [TUnion [TString, ref "ArrayBufferLike", ref "Blob", ref "ArrayBufferView"]] [] TVoid
           , code "CONNECTING", code "OPEN", code "CLOSING", code "CLOSED" ])
    "Node" -> TObject node
    "ParentNode" -> TObject parentNode
    "ChildNode" -> TObject childNode
    "AnimationFrameProvider" -> TObject animationFrame
    "FrameRequestCallback" -> fn [TNumber] [] TVoid
    "DOMHighResTimeStamp" -> TNumber
    "Document" -> TObject (parentNode <> [field ReadonlyKey "body" (ref "HTMLElement")
      , method "getElementById" [TString] [] (TUnion [ref "HTMLElement", TNull]), prop "title" TString])
    "SVGLength" -> TObject [prop "value" TNumber, prop "valueAsString" TString, prop "valueInSpecifiedUnits" TNumber]
    "SVGAnimatedLength" -> animated (ref "SVGLength")
    "SVGAnimatedNumber" -> TObject [prop "baseVal" TNumber, field ReadonlyKey "animVal" TNumber]
    "SVGElement" -> TObject svg
    "SVGGraphicsElement" -> TObject graphics
    "SVGGeometryElement" -> TObject geometry
    "SVGRectElement" -> shape ["x", "y", "width", "height", "rx", "ry"]
    "SVGCircleElement" -> shape ["cx", "cy", "r"]
    "Element" -> TObject element
    "HTMLElement" -> TObject html
    "HTMLSpanElement" -> TObject html
    "HTMLDivElement" -> TObject (html <> [prop "align" TString])
    "HTMLCanvasElement" -> TObject (html <> [prop "width" TNumber, prop "height" TNumber,
      method "toDataURL" [] [TString, TNumber] TString])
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
    "EventTarget" -> TObject eventTarget
    "EventInit" -> TObject [opt "bubbles" TBoolean, opt "cancelable" TBoolean, opt "composed" TBoolean]
    "Event" -> TObject eventFields
    "KeyboardEvent" -> TObject (eventFields <> modifiers <>
      [ field ReadonlyKey "key" TString, field ReadonlyKey "code" TString, field ReadonlyKey "repeat" TBoolean
      , field ReadonlyKey "isComposing" TBoolean, field ReadonlyKey "location" TNumber ])
    "FocusEvent" -> TObject (eventFields <> [relatedTarget])
    "MouseEvent" -> TObject mouseFields
    "PointerEvent" -> TObject (mouseFields <>
      [ field ReadonlyKey "pointerId" TNumber, field ReadonlyKey "pointerType" TString, field ReadonlyKey "pressure" TNumber
      , field ReadonlyKey "isPrimary" TBoolean, field ReadonlyKey "width" TNumber, field ReadonlyKey "height" TNumber ])
    "MessageEvent" -> application name []
    "CustomEvent" -> application name []
    "CustomEventInit" -> application name []
    "WindowEventMap" ->
      let entry key = prop key (if key == "message" || key == "messageerror" then ref "MessageEvent" else ref "Event")
      in TObject (map entry ["message", "messageerror", "online", "offline", "load", "unload", "focus", "blur"
          , "resize", "change", "input", "abort", "scroll", "beforeprint", "afterprint"])
    "EventListener" -> fn [ref "Event"] [] TVoid
    "EventListenerObject" -> TObject [method "handleEvent" [ref "Event"] [] TVoid]
    "EventListenerOrEventListenerObject" -> TUnion [ref "EventListener", ref "EventListenerObject"]
    "EventListenerOptions" -> TObject [opt "capture" TBoolean]
    "AddEventListenerOptions" -> TObject [opt "capture" TBoolean, opt "once" TBoolean, opt "passive" TBoolean, opt "signal" (ref "AbortSignal")]
    "AbortSignal" -> TObject (eventTarget <>
      [field ReadonlyKey "aborted" TBoolean, field ReadonlyKey "reason" TAny, method "throwIfAborted" [] [] TVoid])
    "RequestInfo" -> TUnion [TString, ref "URL", ref "Request"]
    "RequestRedirect" -> choices ["error", "follow", "manual"]
    "RequestCredentials" -> choices ["include", "omit", "same-origin"]
    "RequestMode" -> choices ["cors", "navigate", "no-cors", "same-origin"]
    "HeadersInit" -> TUnion [dictionary, ref "Headers", TArray (syntheticTuple false [TString, TString])]
    "BodyInit" -> TUnion [TString, ref "URLSearchParams", ref "Blob", ref "BufferSource", ref "FormData", ref "ReadableStream"]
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
    "Headers" ->
      let pair = syntheticTuple false [TString, TString]
          iter ty = fn [] [] (Standard.ref "ArrayIterator" [ty])
          cb = fn [TString, TString, ref "Headers"] [] TVoid
      in TObject (strings <> [method "has" [TString] [] TBoolean, method "delete" [TString] [] TVoid,
           method "getSetCookie" [] [] (TArray TString), method "forEach" [cb] [TAny] TVoid,
           field MethodKey "entries" (iter pair), field MethodKey "keys" (iter TString),
           field MethodKey "values" (iter TString),
           field (ComputedKey false Iterators.key) "Symbol.iterator" (iter pair)])
    "URLSearchParams" ->
      let pair = syntheticTuple false [TString, TString]
          iter ty = fn [] [] (Standard.ref "ArrayIterator" [ty])
          cb = fn [TString, TString, ref "URLSearchParams"] [] TVoid
      in TObject (strings <> [method "has" [TString] [TString] TBoolean, method "delete" [TString] [TString] TVoid,
           method "getAll" [TString] [] (TArray TString), prop "size" TNumber, method "sort" [] [] TVoid,
           method "forEach" [cb] [TAny] TVoid, field MethodKey "entries" (iter pair),
           field MethodKey "keys" (iter TString), field MethodKey "values" (iter TString),
           field (ComputedKey false Iterators.key) "Symbol.iterator" (iter pair)])
    "URL" -> TObject ([prop "searchParams" (ref "URLSearchParams"), method "toJSON" [] [] TString] <>
      map (\key -> prop key TString) ["hash", "host", "hostname", "href", "origin", "password", "pathname", "port", "protocol", "search", "username"])
    "JSON" ->
      let callback = fn [TString, TAny] [] TAny
          replacer = TUnion [callback, TArray (TUnion [TNumber, TString]), TNull]
      in TObject [method "parse" [TString] [callback] TAny, method "stringify" [TAny] [replacer, TUnion [TNumber, TString]] TString]
    _ -> ref name
