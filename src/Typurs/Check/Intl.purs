module Typurs.Check.Intl (global, owner, definition) where

import Prelude
import Data.Array as A
import Data.String.CodeUnits as CU
import Typurs.Check.Standard (field, method, ref, fn)
import Typurs.Syntax (Type(..), FieldKind(..))

-- Keep the qualified public names intact in inferred declarations. Only
-- expand the options and parts when a structural comparison needs them.
named :: String -> Type
named name = ref ("Intl." <> name) []

choice :: Array String -> Type
choice xs = TUnion (map (\x -> TLiteral (show x) TString) xs)

locales :: Type
locales = TUnion [TString, TArray TString]

owner :: String -> Boolean
owner name = CU.take 5 name == "Intl." && A.elem (CU.drop 5 name)
  [ "DateTimeFormat", "DateTimeFormatConstructor", "DateTimeFormatOptions", "DateTimeFormatPart"
  , "DateTimeRangeFormatPart", "DateTimeFormatPartTypes", "ResolvedDateTimeFormatOptions"
  , "NumberFormat", "NumberFormatConstructor", "NumberFormatOptions", "NumberFormatPart"
  , "NumberRangeFormatPart", "NumberFormatPartTypes", "ResolvedNumberFormatOptions"
  , "RelativeTimeFormat", "RelativeTimeFormatConstructor", "RelativeTimeFormatOptions"
  , "RelativeTimeFormatUnit", "RelativeTimeFormatUnitSingular", "RelativeTimeFormatNumeric"
  , "RelativeTimeFormatStyle", "RelativeTimeFormatLocaleMatcher", "RelativeTimeFormatPart"
  , "ResolvedRelativeTimeFormatOptions" ]

global :: Type
global = TObject
  [ field NamedKey "DateTimeFormat" (named "DateTimeFormatConstructor")
  , field NamedKey "NumberFormat" (named "NumberFormatConstructor")
  , field NamedKey "RelativeTimeFormat" (named "RelativeTimeFormatConstructor")
  , method "getCanonicalLocales" [] [locales] (TArray TString) ]

options :: Boolean -> Boolean -> Type
options isDate resolved =
  let optional key ty = (field NamedKey key ty) { optional = true }
      choices key xs = optional key (choice xs)
      numeric key = choices key ["numeric","2-digit"]
      period key = choices key ["narrow","short","long"]
      style key = choices key ["full","long","medium","short"]
      digits = TUnion (map (\n -> TLiteral n TNumber) ["1","2","3"])
      format = [ choices "localeMatcher" ["lookup","best fit"], optional "numberingSystem" TString ]
      dateFields =
        [ period "weekday", period "era", period "dayPeriod", numeric "year", numeric "day"
        , choices "month" ["numeric","2-digit","long","short","narrow"]
        , numeric "hour", numeric "minute", numeric "second", optional "fractionalSecondDigits" digits
        , choices "timeZoneName" ["short","long","shortOffset","longOffset","shortGeneric","longGeneric"]
        , choices "formatMatcher" ["basic","best fit"], choices "hourCycle" ["h11","h12","h23","h24"]
        , style "dateStyle", style "timeStyle", optional "hour12" TBoolean
        , optional "calendar" TString, optional "timeZone" TString ]
      numberFields =
        [ choices "style" ["decimal","percent","currency","unit"], optional "currency" TString
        , choices "currencyDisplay" ["code","symbol","narrowSymbol","name"]
        , choices "currencySign" ["standard","accounting"], optional "unit" TString
        , period "unitDisplay", choices "compactDisplay" ["short","long"]
        , choices "notation" ["standard","scientific","engineering","compact"]
        , choices "signDisplay" ["auto","always","never","exceptZero","negative"]
        , optional "useGrouping" (TUnion [TBoolean, choice ["always","auto","min2","true","false"]])
        , choices "roundingPriority" ["auto","morePrecision","lessPrecision"]
        , choices "roundingMode" ["ceil","floor","expand","trunc","halfCeil","halfFloor","halfExpand","halfTrunc","halfEven"]
        , choices "trailingZeroDisplay" ["auto","stripIfInteger"]
        , optional "roundingIncrement" (TUnion (map (\n -> TLiteral n TNumber)
            ["1","2","5","10","20","25","50","100","200","250","500","1000","2000","2500","5000"])) ]
        <> map (\key -> optional key TNumber)
          ["minimumIntegerDigits","minimumFractionDigits","maximumFractionDigits","minimumSignificantDigits","maximumSignificantDigits"]
      input = format <> (if isDate then dateFields else numberFields)
      output f = f { optional = not (A.elem f.name
         [ "numberingSystem", "calendar", "timeZone", "style", "minimumIntegerDigits", "useGrouping"
         , "notation", "signDisplay", "roundingPriority", "roundingMode", "roundingIncrement", "trailingZeroDisplay" ]) }
  in if not resolved then TObject input else
       TObject (A.cons (field NamedKey "locale" TString)
         (map output (A.filter (\f -> f.name /= "localeMatcher" && f.name /= "formatMatcher") input)))

formatPart :: String -> Boolean -> Type
formatPart kind range = TObject
  ([ field NamedKey "type" (named (kind <> "FormatPartTypes")), field NamedKey "value" TString ]
   <> if range then [field NamedKey "source" (choice ["startRange","endRange","shared"])] else [])

formatConstructor :: String -> Type
formatConstructor kind =
  let opts = named (kind <> "FormatOptions")
      instanceType = named (kind <> "Format")
      signature = fn [] [locales,opts] instanceType
  in TObject
       [ field ClassKey "" signature, field CallKey "" signature
       , field ReadonlyKey "prototype" instanceType
       , method "supportedLocalesOf" [locales] [opts] (TArray TString) ]

formatter :: String -> Type
formatter kind =
  let date = kind == "DateTime"
      value = if date then TUnion [TNumber, ref "Date" []] else TUnion [TNumber, TBigInt]
      single key result = if date then method key [] [value] result else method key [value] [] result
  in TObject
       [ single "format" TString, single "formatToParts" (TArray (named (kind <> "FormatPart")))
       , method "formatRange" [value,value] [] TString
       , method "formatRangeToParts" [value,value] [] (TArray (named (kind <> "RangeFormatPart")))
       , method "resolvedOptions" [] [] (named ("Resolved" <> kind <> "FormatOptions")) ]

definition :: String -> Type
definition = case _ of
  "Intl.DateTimeFormat" -> formatter "DateTime"
  "Intl.NumberFormat" -> formatter "Number"
  "Intl.DateTimeFormatConstructor" -> formatConstructor "DateTime"
  "Intl.NumberFormatConstructor" -> formatConstructor "Number"
  "Intl.DateTimeFormatOptions" -> options true false
  "Intl.NumberFormatOptions" -> options false false
  "Intl.ResolvedDateTimeFormatOptions" -> options true true
  "Intl.ResolvedNumberFormatOptions" -> options false true
  "Intl.DateTimeFormatPart" -> formatPart "DateTime" false
  "Intl.DateTimeRangeFormatPart" -> formatPart "DateTime" true
  "Intl.NumberFormatPart" -> formatPart "Number" false
  "Intl.NumberRangeFormatPart" -> formatPart "Number" true
  "Intl.DateTimeFormatPartTypes" -> choice
    [ "day","dayPeriod","era","hour","literal","minute","month","second","timeZoneName","weekday","year"
    , "fractionalSecond","unknown" ]
  "Intl.NumberFormatPartTypes" -> choice
    [ "literal","nan","infinity","percent","integer","group","decimal","fraction","plusSign","minusSign"
    , "percentSign","currency","compact","exponentInteger","exponentMinusSign","exponentSeparator","unit","unknown" ]
  "Intl.RelativeTimeFormatLocaleMatcher" -> choice ["lookup","best fit"]
  "Intl.RelativeTimeFormatNumeric" -> choice ["always","auto"]
  "Intl.RelativeTimeFormatStyle" -> choice ["long","short","narrow"]
  "Intl.RelativeTimeFormatUnitSingular" -> choice ["year","quarter","month","week","day","hour","minute","second"]
  "Intl.RelativeTimeFormatUnit" -> choice
    [ "year","years","quarter","quarters","month","months","week","weeks"
    , "day","days","hour","hours","minute","minutes","second","seconds" ]
  "Intl.RelativeTimeFormatOptions" ->
    let opt key ty = (field NamedKey key ty) { optional = true }
    in TObject
         [ opt "localeMatcher" (named "RelativeTimeFormatLocaleMatcher")
         , opt "numeric" (named "RelativeTimeFormatNumeric")
         , opt "style" (named "RelativeTimeFormatStyle") ]
  "Intl.ResolvedRelativeTimeFormatOptions" -> TObject
    [ field NamedKey "locale" TString
    , field NamedKey "style" (named "RelativeTimeFormatStyle")
    , field NamedKey "numeric" (named "RelativeTimeFormatNumeric")
    , field NamedKey "numberingSystem" TString ]
  "Intl.RelativeTimeFormatPart" -> TUnion
    [ TObject [field NamedKey "type" (TLiteral (show "literal") TString), field NamedKey "value" TString]
    , TObject [field NamedKey "type" (named "NumberFormatPartTypes"), field NamedKey "value" TString, field NamedKey "unit" (named "RelativeTimeFormatUnitSingular")] ]
  "Intl.RelativeTimeFormatConstructor" ->
    let opts = named "RelativeTimeFormatOptions"
        inst = named "RelativeTimeFormat"
        sig = fn [] [locales, opts] inst
    in TObject
         [ field ClassKey "" sig
         , field ReadonlyKey "prototype" inst
         , method "supportedLocalesOf" [locales] [opts] (TArray TString) ]
  "Intl.RelativeTimeFormat" -> TObject
    [ method "format" [TNumber, named "RelativeTimeFormatUnit"] [] TString
    , method "formatToParts" [TNumber, named "RelativeTimeFormatUnit"] [] (TArray (named "RelativeTimeFormatPart"))
    , method "resolvedOptions" [] [] (named "ResolvedRelativeTimeFormatOptions") ]
  _ -> TUnknown
