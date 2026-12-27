module Typurs.Check.Template (reduce, intrinsic, matches, mappedLiteral, sameShape, included, splitLiteral, capture, isPattern, closedPattern) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Int (toNumber)
import Data.Maybe (Maybe(..), isJust)
import Data.Number as Number
import Data.String (Pattern(..), Replacement(..), replaceAll, toLower, toUpper, trim)
import Data.String.CodePoints as CP
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote)
import Typurs.Parser.EnumConstant (EnumValue(..), decimal, literal) as Numeric
import Typurs.Scanner (digit, hexValue)
import Typurs.Syntax (TemplatePart, Type(..))

-- Keep the source spelling in the AST for declaration output. Matching
-- and interpolation use the cooked text between substitution markers.
chunk :: Int -> String -> String
chunk width raw = unquote ("`" <> CU.drop 1 (CU.dropRight width raw) <> "`")

transform :: String -> String -> String
transform name text = case name of
  "Uppercase" -> toUpper text
  "Lowercase" -> toLower text
  "Capitalize" -> toUpper (CP.take 1 text) <> CP.drop 1 text
  "Uncapitalize" -> toLower (CP.take 1 text) <> CP.drop 1 text
  _ -> text

intrinsic :: (Array Type -> Type) -> String -> Type -> Type
intrinsic union name = go
  where
  go = case _ of
    TLiteral raw TString -> TLiteral (show (transform name (unquote raw))) TString
    TUnion ts -> union (map go ts)
    TNever -> TNever
    t -> TNamed (-3) name [{ at: -1, ty: t }]

-- Finite literal substitutions form a Cartesian product. Leave broader
-- patterns symbolic so string assignments can be checked without expansion.
reduce :: (Type -> Type) -> String -> Array TemplatePart -> Type
reduce expand head parts =
  let values = case _ of
        TLiteral raw TBigInt -> Just [CU.dropRight 1 raw]
        TLiteral raw _ -> Just [unquote raw]
        TEnumMember _ _ { literal: Just raw } _ -> Just [unquote raw]
        TBoolean -> Just ["false", "true"]
        TNull -> Just ["null"]
        TUndefined -> Just ["undefined"]
        TNever -> Just []
        TUnion ts -> foldl append (Just []) ts
        _ -> Nothing
      append Nothing _ = Nothing
      append (Just acc) t = map (acc <> _) (values t)
      step Nothing _ = Nothing
      step (Just acc) slot = case values slot.ty of
        Just vs | A.length acc * A.length vs <= 4096 ->
          let tail = chunk (if CU.takeRight 1 slot.tail == "`" then 1 else 2) slot.tail
          in Just (A.concatMap (\s -> map (\v -> s <> v <> tail) vs) acc)
        _ -> Nothing
      slots = map (\p -> p { ty = expand p.ty }) parts
      start = chunk 2 head
      escaped text =
        replaceAll (Pattern "${") (Replacement "\\${")
          (replaceAll (Pattern "`") (Replacement "\\`") (CU.drop 1 (CU.dropRight 1 (Numeric.literal (Numeric.Text text)))))
      -- Normalize a single symbolic template (flattening nested TTemplate,
      -- literal slots, and adjacent `${string}${string}`).
      normalizeSingle h ps =
        let append st trim suffix =
              let join raw = CU.dropRight trim raw <> suffix
              in case A.unsnoc st.slots of
                Nothing -> st { head = join st.head }
                Just { init, last } -> st { slots = A.snoc init (last { tail = join last.tail }) }
            stepOne st slot =
              let merge text = append st 2 (escaped text <> CU.drop 1 slot.tail)
              in case slot.ty of
                TLiteral raw TBigInt -> merge (CU.dropRight 1 raw)
                TLiteral raw _ -> merge (unquote raw)
                TEnumMember _ _ { literal: Just raw } _ -> merge (unquote raw)
                TNull -> merge "null"
                TUndefined -> merge "undefined"
                TTemplate subHead subParts ->
                  let front = append st 2 (CU.drop 1 subHead)
                  in append (front { slots = front.slots <> subParts }) 1 (CU.drop 1 slot.tail)
                TString -> case A.unsnoc st.slots of
                  Just { init, last } | TString <- last.ty, last.tail == "}${" ->
                    st { slots = A.snoc init (last { tail = slot.tail }) }
                  _ -> st { slots = A.snoc st.slots slot }
                _ -> st { slots = A.snoc st.slots slot }
            res = foldl stepOne { head: h, slots: [] } ps
            resStart = chunk 2 res.head
        in case res.slots of
          [] -> TLiteral (show (chunk 1 res.head)) TString
          [{ ty: TString, tail: "}`" }] | resStart == "" -> TString
          _ -> TTemplate res.head res.slots
      hasNever = A.any (\p -> case p.ty of
        TNever -> true
        TUnion [] -> true
        _ -> false) slots
      armsOf t = case t of
        TUnion ts ->
          let hasStr = A.any (\a -> case a of
                TString -> true
                _ -> false) ts
              hasNum = A.any (\a -> case a of
                TNumber -> true
                _ -> false) ts
              hasBig = A.any (\a -> case a of
                TBigInt -> true
                _ -> false) ts
              hasBool = A.any (\a -> case a of
                TBoolean -> true
                _ -> false) ts
              keep a = case a of
                TLiteral _ TString | hasStr -> false
                TTemplate _ _ | hasStr -> false
                TEnumMember _ _ { literal: Just _ } TString | hasStr -> false
                TLiteral _ TNumber | hasNum -> false
                TEnumMember _ _ { literal: Just _ } TNumber | hasNum -> false
                TLiteral _ TBigInt | hasBig -> false
                TLiteral _ TBoolean | hasBool -> false
                _ -> true
          in A.concatMap (\a -> case a of
               TBoolean -> [TLiteral "false" TBoolean, TLiteral "true" TBoolean]
               other -> [other]) (A.filter keep ts)
        TBoolean -> [TLiteral "false" TBoolean, TLiteral "true" TBoolean]
        _ -> [t]
      hasUnionOrNested = A.any (\p -> case p.ty of
        TUnion _ -> true
        TTemplate _ _ -> true
        TBoolean -> true
        _ -> false) slots
      distributeSlots =
        let addArm Nothing _ = Nothing
            addArm (Just acc) slot =
              let arms = armsOf slot.ty
              in if A.length acc * A.length arms > 4096 then Nothing
                 else Just (A.concatMap (\prev -> map (\a -> A.snoc prev (slot { ty = a })) arms) acc)
        in foldl addArm (Just [[]]) slots
  in if hasNever then TNever
     else case foldl step (Just [start]) slots of
       -- Every product is already a string literal. Deduplicate strings
       -- before constructing nodes, avoiding a quadratic rendered-type scan.
       Just results -> case map (\s -> TLiteral (show s) TString) (A.nub results) of
         [] -> TNever
         [one] -> one
         ts -> TUnion ts
       Nothing | hasUnionOrNested, Just combos <- distributeSlots ->
         case map (normalizeSingle head) combos of
           [] -> TNever
           [one] -> one
           ts -> TUnion ts
       Nothing -> normalizeSingle head slots

-- Only align placeholders when every intervening literal agrees.
sameShape :: String -> Array TemplatePart -> String -> Array TemplatePart -> Boolean
sameShape h ps k qs = h == k && A.length ps == A.length qs &&
  A.all identity (A.zipWith (\p q -> p.tail == q.tail) ps qs)

-- Every substitution produces text. A string slot therefore accepts
-- narrower placeholders, including numbers, literals, and multi-slot spans.
included :: (Type -> Type -> Boolean) -> String -> Array TemplatePart -> String -> Array TemplatePart -> Boolean
included check h ps k qs =
  let acceptsSlot _ { ty: TString } = true
      acceptsSlot p q = check p.ty q.ty
  in if sameShape h ps k qs && A.all identity (A.zipWith acceptsSlot ps qs) then true
     else spanIncluded check h ps k qs

spanIncluded :: (Type -> Type -> Boolean) -> String -> Array TemplatePart -> String -> Array TemplatePart -> Boolean
spanIncluded check h ps k qs =
  let decompose head parts =
        let n = A.length parts
            tailText i p = chunk (if i + 1 == n then 1 else 2) p.tail
        in { texts: A.cons (chunk 2 head) (A.mapWithIndex tailText parts), types: map _.ty parts }
      src = decompose h ps
      dst = decompose k qs
      sn = A.length src.types
      tm = A.length dst.types
      t0 = case A.head dst.texts of
        Just x -> x
        Nothing -> ""
      tEnd = case A.last dst.texts of
        Just x -> x
        Nothing -> ""
      s0 = case A.head src.texts of
        Just x -> x
        Nothing -> ""
      sEnd = case A.last src.texts of
        Just x -> x
        Nothing -> ""
      l0 = CU.length t0
      lEnd = CU.length tEnd
      prefixOk = CU.take l0 s0 == t0
      suffixOk = CU.takeRight lEnd sEnd == tEnd
      trimmedTexts =
        if sn == 0 then [CU.dropRight lEnd (CU.drop l0 s0)]
        else case A.updateAt 0 (CU.drop l0 s0) src.texts >>= A.updateAt sn (CU.dropRight lEnd sEnd) of
          Just xs -> xs
          Nothing -> src.texts
      isStringTy = case _ of
        TString -> true
        _ -> false
      textAt i = case A.index trimmedTexts i of
        Just s -> s
        Nothing -> ""
      typeAt i = case A.index src.types i of
        Just t -> t
        Nothing -> TNever
      tTextAt i = case A.index dst.texts i of
        Just s -> s
        Nothing -> ""
      tTypeAt i = case A.index dst.types i of
        Just t -> t
        Nothing -> TNever
      -- Find all occurrences of non-empty needle in haystack starting at `from`.
      findAll needle haystack from = goFind from []
        where
        nLen = CU.length needle
        hLen = CU.length haystack
        goFind pos acc
          | pos + nLen > hLen = acc
          | otherwise = case CU.indexOf' (Pattern needle) pos haystack of
              Just idx -> goFind (idx + 1) (A.snoc acc idx)
              Nothing -> acc
      matchFrom ti si sOff
        | ti == tm - 1 =
            let tt = tTypeAt ti
            in if isStringTy tt then true
               else (si == sn - 1 && sOff == CU.length (textAt si) && textAt sn == "" && check (typeAt si) tt)
                 || (si == sn && check (TLiteral (show (CU.drop sOff (textAt sn))) TString) tt)
        | otherwise =
            let tt = tTypeAt ti
                delim = tTextAt (ti + 1)
                dLen = CU.length delim
            in if isStringTy tt then
                 if dLen == 0 then
                   -- Empty delimiter: advance either within current chunk or after a later slot.
                   matchFrom (ti + 1) si sOff
                     || (si < sn && matchFrom (ti + 1) (si + 1) 0)
                 else
                   -- The target's literal delimiter must be guaranteed by a literal source chunk.
                   let searchChunk idx
                         | idx > sn = false
                         | otherwise =
                             let startOff = if idx == si then sOff else 0
                                 hits = findAll delim (textAt idx) startOff
                             in A.any (\pos -> matchFrom (ti + 1) idx (pos + dLen)) hits || searchChunk (idx + 1)
                   in searchChunk si
               else
                 -- Non-string target placeholder aligns with a single source slot
                 -- or a literal text span within the current chunk before `delim`.
                 let slotMatch =
                       si < sn && sOff == CU.length (textAt si) && check (typeAt si) tt
                         && CU.take dLen (textAt (si + 1)) == delim
                         && matchFrom (ti + 1) (si + 1) dLen
                     litMatch = dLen > 0 &&
                       A.any (\pos ->
                         let spanText = CU.slice sOff pos (textAt si)
                         in check (TLiteral (show spanText) TString) tt && matchFrom (ti + 1) si (pos + dLen)
                       ) (findAll delim (textAt si) sOff)
                 in slotMatch || litMatch
  in tm > 0 && prefixOk && suffixOk && (sn > 0 || CU.length s0 >= l0 + lEnd) && matchFrom 0 0 0

splitLiteral :: String -> Array TemplatePart -> String -> Maybe (Array String)
splitLiteral head parts text = splitMapped "" head parts text

splitMapped :: String -> String -> Array TemplatePart -> String -> Maybe (Array String)
splitMapped mode head parts text =
  let prefix = transform mode (chunk 2 head)
      inner = if mode == "Uppercase" || mode == "Lowercase" then mode else ""
      -- A literal interpolation is part of the surrounding delimiter.
      -- Keep its position in the result for callers that zip captures
      -- against the original template slots.
      fixed ty = case ty of
        TLiteral raw TBigInt -> Just (CU.dropRight 1 raw)
        TLiteral raw _ -> Just (transform inner (unquote raw))
        TNull -> Just (transform inner "null")
        TUndefined -> Just (transform inner "undefined")
        _ -> Nothing
      following i textSoFar acc = case A.index parts i of
        Just part | Just value <- fixed part.ty ->
          following (i + 1) (textSoFar <> value <> suffix i part.tail) (A.snoc acc value)
        _ -> { next: i, delimiter: textSoFar, captures: acc }
      suffix i raw = transform inner (chunk (if i + 1 == A.length parts then 1 else 2) raw)
      loop i rest acc = case A.index parts i of
        Nothing -> if rest == "" then Just acc else Nothing
        Just slot ->
          let after = following (i + 1) (suffix i slot.tail) []
              last = after.next == A.length parts
              delimiter = after.delimiter
              n = CU.length delimiter
              stop
                | last && CU.takeRight n rest == delimiter = Just (CU.length rest - n)
                | last = Nothing
                -- Adjacent captures consume one code point. The offsets
                -- used by the delimiter search are UTF-16 code units.
                | n == 0 = if CU.length rest == 0 then Nothing else Just (CU.length (CP.take 1 rest))
                | otherwise = CU.indexOf (Pattern delimiter) rest
          in case stop of
            Nothing -> Nothing
            Just k -> loop after.next (CU.drop (k + n) rest) (A.snoc acc (CU.take k rest) <> after.captures)
      start = following 0 prefix []
      width = CU.length start.delimiter
  in if CU.take width text == start.delimiter then loop start.next (CU.drop width text) start.captures else Nothing

matches :: String -> Array TemplatePart -> String -> Boolean
matches head parts text = matchesMapped "" head parts text

matchesMapped :: String -> String -> Array TemplatePart -> String -> Boolean
matchesMapped mode head parts text = case splitMapped mode head parts text of
  Nothing -> false
  Just captures -> A.all identity (A.zipWith (\p -> accepts mode p.ty) parts captures)

isPattern :: Type -> Boolean
isPattern (TTemplate _ _) = true
isPattern (TNamed (-3) _ _) = true
isPattern _ = false

-- A failed literal match only proves disjointness for fully known
-- placeholders. Generic or branded slots may still admit the literal.
closedPattern :: Type -> Boolean
closedPattern t = isPattern t && known t
  where
  known = case _ of
    TTemplate _ slots -> A.all (known <<< _.ty) slots
    TNamed (-3) _ [arg] -> known arg.ty
    TUnion ts -> A.all known ts
    TLiteral _ _ -> true
    TString -> true
    TBoolean -> true
    TNumber -> true
    TBigInt -> true
    TNull -> true
    TUndefined -> true
    _ -> false

-- A literal assigned to Uppercase<string> must be unchanged by uppercase.
-- Nested transforms apply to the same input character set. Numeric slots
-- and other non-string restrictions still constrain each interpolation.
mappedLiteral :: String -> Type -> String -> Boolean
mappedLiteral name inner text = transform name text == text && accepts name inner text

accepts :: String -> Type -> String -> Boolean
accepts mode t v = case t of
  TString -> true
  TAny -> true
  TNumber -> numberText v
  TBigInt -> bigintText v
  TBoolean -> v == transform mode "true" || v == transform mode "false"
  TNull -> v == transform mode "null"
  TUndefined -> v == transform mode "undefined"
  TLiteral raw TBigInt -> v == CU.dropRight 1 raw
  TLiteral raw _ -> v == transform mode (unquote raw)
  TEnumMember _ _ { literal: Just raw } _ -> v == transform mode (unquote raw)
  TUnion ts -> A.any (flip (accepts mode) v) ts
  TIntersection ts -> A.all (flip (accepts mode) v) ts
  TTemplate h ps -> matchesMapped mode h ps v
  TNamed (-3) name [inner] | mode == "" -> mappedLiteral name inner.ty v
  TNamed (-3) _ [inner] -> accepts mode inner.ty v
  _ -> false

-- Inference from a literal keeps the text when strings are allowed. A
-- primitive constraint can recover a literal if it prints exactly as read.
-- Other valid spellings, such as 1.0, give the wider primitive type.
capture :: (Type -> Type) -> Type -> String -> Type
capture expand bound raw =
  let text = TLiteral (show raw) TString
      candidate = case _ of
        TLiteral _ base -> candidate base
        TNumber | numberText raw -> case Number.fromString raw of
          Just n | Numeric.decimal n == raw -> TLiteral raw TNumber
          _ -> TNumber
        TBigInt | bigintText raw ->
          let digits = if CU.take 1 raw == "-" then CU.drop 1 raw else raw
          in if raw /= "-0" && CU.dropWhile digit digits == "" then TLiteral (raw <> "n") TBigInt else TBigInt
        TBoolean | raw == "true" || raw == "false" -> TLiteral raw TBoolean
        TNull | raw == "null" -> TNull
        TUndefined | raw == "undefined" -> TUndefined
        _ -> text
      -- Constraint order does not decide which interpretation wins.
      -- A matching string domain keeps the original text. When both
      -- numeric domains match, TypeScript prefers number over bigint.
      stringDomain TString = true
      stringDomain TAny = true
      stringDomain (TLiteral _ TString) = true
      stringDomain t = isPattern t
      numeric TNumber = true
      numeric (TLiteral _ TNumber) = true
      numeric _ = false
  in case expand bound of
    TUnion ts ->
      let options = A.filter (\t -> accepts "" t raw) (map expand ts)
      in case unit of
        _ | A.any stringDomain options -> text
          | A.any numeric options -> candidate TNumber
          | Just alternative <- A.head options -> candidate alternative
          | otherwise -> text
    other -> candidate other

-- Number placeholders use finite string conversions. Unlike source tokens,
-- the entire capture must parse and numeric separators are not allowed.
numberText :: String -> Boolean
numberText "" = false
numberText raw =
  let text = trim raw
      radix base =
        let step n c =
              let d = hexValue c
              in if d < base then n * toNumber base + toNumber d else Number.nan
        in CU.length text > 2 && Number.isFinite (foldl step 0.0 (CU.toCharArray (CU.drop 2 text)))
      unsigned s = case CU.take 1 s of
        "+" -> CU.drop 1 s
        "-" -> CU.drop 1 s
        _ -> s
      digits = CU.dropWhile digit
      complete s =
        let fraction = digits (unsigned s)
            rest = if CU.take 1 fraction == "." then digits (CU.drop 1 fraction) else fraction
            power = unsigned (CU.drop 1 rest)
        in rest == "" || toLower (CU.take 1 rest) == "e" && power /= "" && digits power == ""
  in case toLower (CU.take 2 text) of
    "0x" -> radix 16
    "0b" -> radix 2
    "0o" -> radix 8
    _ -> text == "" || complete text && isJust (Number.fromString text)

-- A bigint placeholder matches an integer spelling without the literal
-- suffix, separators, a leading plus, or extra leading decimal zeroes.
bigintText :: String -> Boolean
bigintText raw =
  let text = if CU.take 1 raw == "-" then CU.drop 1 raw else raw
      digits s valid = s /= "" && A.all valid (CU.toCharArray s)
      decimal c = c >= '0' && c <= '9'
      rest = CU.drop 2 text
  in case toLower (CU.take 2 text) of
    "0x" -> digits rest (\c -> decimal c || c >= 'a' && c <= 'f' || c >= 'A' && c <= 'F')
    "0o" -> digits rest (\c -> c >= '0' && c <= '7')
    "0b" -> digits rest (\c -> c == '0' || c == '1')
    _ -> text == "0" || CU.take 1 text /= "0" && digits text decimal
