module Typurs.RegExp (validate) where

import Prelude
import Data.Array as A
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Int (hexadecimal, toStringAs)
import Data.List (List(..))
import Data.Set as Set
import Data.String as String
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote)
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic)

-- Parser and checker diagnostics use token indices. Errors inside a literal
-- carry absolute UTF-16 offsets in their at fields for S.positionAt.
validate :: S.Stream -> Array Diagnostic
validate s = loop 0 Nil
  where
  loop index errors =
    let token = S.regexAt s index
    in if token < 0 then A.fromFoldable errors
       else
         let end = S.end s token
             stop = delimiter (end - 1)
             flags = readFlags s (stop + 1) end false errors
             sets = A.elem 'v' flags.seen
             pattern = { s, stop, sets, unicode: sets || A.elem 'u' flags.seen }
         in loop (index + 1) (body pattern (S.start s token + 1) flags.errors)
  delimiter i
    | i <= 0 || S.unitAt s i == '/' = i
    | otherwise = delimiter (i - 1)

type Pattern = { s :: S.Stream, stop :: Int, sets :: Boolean, unicode :: Boolean }
type Errors = List Diagnostic

report :: Int -> Int -> String -> Errors -> Errors
report at code message errors = case errors of
  -- A malformed escape can leave the next atom at the same error position.
  Cons previous _ | previous.at == at -> errors
  _ -> Cons { at, site: -1, code, message } errors

expected :: Int -> String -> Errors -> Errors
expected i what = report i 1005 ("'" <> what <> "' expected.")

unexpected :: S.Stream -> Int -> Errors -> Errors
unexpected s i = report i 1508 ("Unexpected '" <> S.slice s i (i + 1) <> "'. Did you mean to escape it with backslash?")

width :: Int -> Int
width cp = if cp > 65535 then 2 else 1

readFlags :: S.Stream -> Int -> Int -> Boolean -> Errors -> { at :: Int, seen :: Array Char, errors :: Errors }
readFlags s begin end local = loop begin false []
  where
  loop i minus seen errors =
    let c = S.unitAt s i
        cp = S.codePoint s i
    in if local && c == '-' && not minus then loop (i + 1) true seen errors
       else if i >= end || (local && not (S.identifierCode cp false)) then
         let es = if minus && i == begin + 1 then report begin 1504 "Subpattern flags must be present when there is a minus sign." errors else errors
         in { at: i, seen, errors: es }
       else if not (A.elem c ['d', 'g', 'i', 'm', 's', 'u', 'v', 'y']) then
         loop (i + width cp) minus seen (report i 1499 "Unknown regular expression flag." errors)
       else if local && not (A.elem c ['i', 'm', 's']) then
         loop (i + 1) minus seen (report i 1509 "This regular expression flag cannot be toggled within a subpattern." errors)
       else if A.elem c seen then loop (i + 1) minus seen (report i 1500 "Duplicate regular expression flag." errors)
       else if (c == 'u' && A.elem 'v' seen) || (c == 'v' && A.elem 'u' seen) then
         loop (i + 1) minus seen (report i 1502 "The Unicode (u) flag and the Unicode Sets (v) flag cannot be set simultaneously." errors)
       else loop (i + 1) minus (A.cons c seen) errors

-- Alternatives are mutually exclusive inside this group. Each one inherits
-- the names visible on entry. A following term must account for all branches.
type Names = Set.Set String
type Group = { inherited :: Names, branch :: Names, earlier :: Names, repeatable :: Boolean }

group :: Names -> Boolean -> Group
group inherited repeatable = { inherited, branch: inherited, earlier: Set.empty, repeatable }

allNames :: Group -> Names
allNames g = Set.union g.branch g.earlier

-- Both kinds of backreference may precede the group they refer to.
data Reference = Named Int String | Numbered Int Int | BareK Int

type State =
  { at :: Int, errors :: Errors, atom :: Boolean
  , current :: Group, outer :: List Group, captures :: Int, refs :: List Reference
  }

body :: Pattern -> Int -> Errors -> Errors
body p at errors = loop
  { at, errors, atom: false, current: group Set.empty false, outer: Nil, captures: 0, refs: Nil }
  where
  loop st
    | st.at >= p.stop =
        let names = foldl (\acc g -> Set.union acc (allNames g)) (allNames st.current) st.outer
            es = case st.outer of
              Nil -> st.errors
              _ -> expected p.stop ")" st.errors
        in foldl (resolve p.unicode names st.captures) es st.refs
    | otherwise = loop (term p st)

resolve :: Boolean -> Names -> Int -> Errors -> Reference -> Errors
resolve unicode names total errors = case _ of
  Named i name | not (Set.member name names) ->
    report i 1532 ("There is no capturing group named '" <> name <> "' in this regular expression.") errors
  Numbered i n | n > total ->
    let prefix = "This backreference refers to a group that does not exist. There are "
    in if total == 0 then report i 1534 (prefix <> "no capturing groups in this regular expression.") errors
       else report i 1533 (prefix <> "only " <> show total <> " capturing groups in this regular expression.") errors
  BareK i | unicode || not (Set.isEmpty names) ->
    report i 1510 "'\\k' must be followed by a capturing group name enclosed in angle brackets." errors
  _ -> errors

term :: Pattern -> State -> State
term p st =
  let i = st.at
      s = p.s
      next = i + 1
      consume atom = st { at = next, atom = atom }
      takeAtom (r :: Character) = st { at = r.at, errors = r.errors, atom = true }
      g = st.current
  in case S.unitAt s i of
    '(' -> openGroup p st
    ')' -> case st.outer of
      Nil -> st { at = next, atom = true, errors = unexpected s i st.errors }
      Cons parent rest ->
        st { at = next, atom = g.repeatable, current = parent { branch = allNames g }, outer = rest }
    '|' -> st { at = next, atom = false, current = g { earlier = allNames g, branch = g.inherited } }
    '[' -> takeAtom (characterClass p 0 next st.errors)
    '\\' -> escapedTerm p st
    '^' -> consume false
    '$' -> consume false
    '{' -> braces p st
    c | c == '+' || c == '*' || c == '?' -> quantify p st next st.errors
      | p.unicode && (c == ']' || c == '}') -> st { at = next, atom = true, errors = unexpected s i st.errors }
      | otherwise -> consume true

openGroup :: Pattern -> State -> State
openGroup p st =
  let i = st.at
      s = p.s
      begin at capture repeatable inherited errors =
        st { at = at, atom = false, errors = errors, outer = Cons st.current st.outer
           , current = group inherited repeatable, captures = st.captures + if capture then 1 else 0 }
      names = st.current.branch
      assertion c = c == '=' || c == '!'
  in if S.unitAt s (i + 1) /= '?' then begin (i + 1) true true names st.errors
     else case S.unitAt s (i + 2) of
       ':' -> begin (i + 3) false true names st.errors
       c | assertion c -> begin (i + 3) false (not p.unicode) names st.errors
       '<' | assertion (S.unitAt s (i + 3)) -> begin (i + 4) false false names st.errors
       '<' ->
         let r = groupName p (i + 3) st.errors
             updated = if r.name == "" then names else Set.insert r.name names
             es = if Set.member r.name names then report (i + 3) 1515
                    "Named capturing groups with the same name must be mutually exclusive to each other." r.errors
                  else r.errors
         in begin r.at true true updated es
       _ ->
         let flags = readFlags s (i + 2) p.stop true st.errors
         in if S.unitAt s flags.at == ':' then begin (flags.at + 1) false true names flags.errors
            else begin flags.at false true names (expected flags.at ":" flags.errors)

escapedTerm :: Pattern -> State -> State
escapedTerm p st =
  let i = st.at
      s = p.s
  in case S.unitAt s (i + 1) of
    c | c == 'B' || c == 'b' -> st { at = i + 2, atom = false }
      | S.digit c && c /= '0' ->
          let at = decimals s (i + 1)
              n = readNumber s (i + 1) at 0
          in st { at = at, atom = true, refs = Cons (Numbered (i + 1) n) st.refs }
    'k' | S.unitAt s (i + 2) == '<' ->
      let r = groupName p (i + 3) st.errors
          refs = if r.name == "" then st.refs else Cons (Named (i + 3) r.name) st.refs
      in st { at = r.at, atom = true, errors = r.errors, refs = refs }
    'k' -> st { at = i + 2, atom = true, refs = Cons (BareK i) st.refs }
    _ -> let r = escape p false i st.errors
         in st { at = r.at, atom = true, errors = r.errors }

decimals :: S.Stream -> Int -> Int
decimals s i
  | S.digit (S.unitAt s i) = decimals s (i + 1)
  | otherwise = i

readNumber :: S.Stream -> Int -> Int -> Int -> Int
readNumber s i end acc
  | i == end = acc
  | acc > 214748363 = 2147483647
  | otherwise = readNumber s (i + 1) end (acc * 10 + S.hexValue (S.unitAt s i))

quantify :: Pattern -> State -> Int -> Errors -> State
quantify p st end errors =
  let at = if S.unitAt p.s end == '?' then end + 1 else end
      es = if st.atom then errors else report st.at 1507 "There is nothing available for repetition." errors
  in st { at = at, atom = false, errors = es }

braces :: Pattern -> State -> State
braces p st =
  let s = p.s
      start = st.at + 1
      loEnd = decimals s start
      comma = S.unitAt s loEnd == ','
      hi = if comma then loEnd + 1 else loEnd
      end = decimals s hi
      closed = S.unitAt s end == '}'
      low = loEnd > start
      high = end > hi
      -- Compare arbitrarily large decimal bounds without rounding or overflow.
      trim i = if S.unitAt s i == '0' then trim (i + 1) else i
      a = trim start
      b = trim hi
      reversed = loEnd - a > end - b ||
        (loEnd - a == end - b && S.slice s a loEnd > S.slice s b end)
  in if (low && closed) || (p.unicode && (low || high || (comma && closed))) then
       let bounds
             | not low = report start 1505 "Incomplete quantifier. Digit expected." st.errors
             | high && reversed = report start 1506 "Numbers out of order in quantifier." st.errors
             | otherwise = st.errors
       in if closed then quantify p st (end + 1) bounds
          else quantify p st end (expected end "}" bounds)
     -- Annex B permits literal braces in non-Unicode mode.
     else st { at = start, atom = true, errors = if p.unicode then unexpected s st.at st.errors else st.errors }

groupName :: Pattern -> Int -> Errors -> { at :: Int, errors :: Errors, name :: String }
groupName p begin = loop begin
  where
  s = p.s
  loop i errors =
    let c = S.unitAt s i
        escaped = c == '\\' && S.unitAt s (i + 1) == 'u'
        cp = S.codePoint s i
        r = if escaped then hexCharacter (p { unicode = true }) i errors
            else { at: i + width cp, errors, value: cp }
    in if i < p.stop && S.identifierCode r.value (i == begin) then loop r.at r.errors
       else
         let name = unquote ("\"" <> S.slice s begin i <> "\"")
             es | i == begin = report i 1514 "Expected a capturing group name." r.errors
                | c == '>' = errors
                | otherwise = expected i ">" r.errors
             at | i >= p.stop || c == ')' = i
                | otherwise = r.at
         in { at, name, errors: es }

-- A non-negative value is a single character. Classes like \d denote a
-- whole set (-1). Invalid escapes (-2) do not participate in range checks.
-- String properties and class alternatives may match several characters (-3).
type Character = { at :: Int, value :: Int, errors :: Errors }

hexCharacter :: Pattern -> Int -> Errors -> Character
hexCharacter p i errors =
  let s = p.s
      x = S.unitAt s (i + 1) == 'x'
      braced = not x && S.unitAt s (i + 2) == '{'
      begin = i + if braced then 3 else 2
      limit = if braced then p.stop else begin + if x then 2 else 4
      parsed = S.hexEscape s begin limit 0
      es = if braced && not p.unicode then report i 1538
             "Unicode escape sequences are only available when the Unicode (u) flag or the Unicode Sets (v) flag is set." errors
           else errors
      finish at value errors' = { at, value, errors: errors' }
      skip k = if S.hexValue (S.unitAt s k) < 16 then skip (k + 1) else k
      j = parsed.at
  in if (braced && begin == j) || (not braced && j < limit) then
       finish j (-2) (report j 1125 "Hexadecimal digit expected." es)
     else if braced then
       let end = skip j
           closed = S.unitAt s end == '}'
           issues
             | parsed.value > 1114111 = report begin 1198
                 "An extended Unicode escape value must be between 0x0 and 0x10FFFF inclusive." es
             | end >= p.stop = report end 1126 "Unexpected end of text." es
             | not closed = report end 1199 "Unterminated Unicode escape sequence." es
             | otherwise = es
       in finish (if closed then end + 1 else end) parsed.value issues
     -- Only adjacent fixed-width escapes can form a surrogate pair.
     else if p.unicode && parsed.value >= 55296 && parsed.value <= 56319 &&
             S.unitAt s j == '\\' && S.unitAt s (j + 1) == 'u' then
       let trail = S.hexEscape s (j + 2) (j + 6) 0
       in if trail.at == j + 6 && trail.value >= 56320 && trail.value <= 57343 then
            finish trail.at (65536 + (parsed.value - 55296) * 1024 + trail.value - 56320) es
          else finish j parsed.value es
     else finish j parsed.value es

letter :: Char -> Boolean
letter c = (c >= 'A' && c <= 'Z') || (c >= 'a' && c <= 'z')

escape :: Pattern -> Boolean -> Int -> Errors -> Character
escape p inside i errors =
  let s = p.s
      c = S.unitAt s (i + 1)
      next = S.unitAt s (i + 2)
      simple value = { at: i + 2, value, errors }
      invalid code message = { at: i + 2, value: -2, errors: report i code message errors }
      punctuation = A.elem c ['^', '$', '\\', '.', '*', '+', '?', '(', ')', '[', ']', '{', '}', '|', '/']
      classEscape = inside && (c == '-' || (p.sets && A.elem c
        ['&', '!', '#', '%', ',', ':', ';', '<', '=', '>', '@', '`', '~']))
  in case c of
    'u' -> hexCharacter p i errors
    'x' -> hexCharacter p i errors
    'b' -> simple 8
    't' -> simple 9
    'n' -> simple 10
    'v' -> simple 11
    'f' -> simple 12
    'r' -> simple 13
    '0' | not (S.digit next) -> simple 0
    'c' | letter next || (inside && not p.unicode && (S.digit next || next == '_')) ->
      { at: i + 3, value: mod (toCharCode next) 32, errors }
    'c' | p.unicode -> invalid 1512 "'\\c' must be followed by an ASCII letter."
    'q' | p.sets && not inside -> invalid 1511 "'\\q' is only available inside character class."
    'q' | p.sets && next /= '{' -> invalid 1521 "'\\q' must be followed by string alternatives enclosed in braces."
    'q' | p.sets -> classString p (i + 3) errors
    _ | A.elem c ['w', 'W', 'd', 'D', 's', 'S'] -> simple (-1)
      | S.digit c -> octal s i errors
      | (c == 'p' || c == 'P') && next == '{' -> property p i errors
      | (c == 'p' || c == 'P') && p.unicode -> invalid 1531
          ("'" <> S.slice s i (i + 2) <> "' must be followed by a Unicode property value expression enclosed in braces.")
      | p.unicode && not (punctuation || classEscape) ->
          invalid 1535 "This character cannot be escaped in a regular expression."
      | otherwise -> simple (toCharCode c)

octal :: S.Stream -> Int -> Errors -> Character
octal s i errors = loop (i + 1) 0
  where
  loop j n =
    let d = S.hexValue (S.unitAt s j)
    in if j < i + 4 && n < 32 && d < 8 then loop (j + 1) (8 * n + d)
       else
         let suggestion = "'\\x" <> CU.takeRight 2 ("0" <> toStringAs hexadecimal n) <> "'"
             es | j == i + 1 = report i 1537
                    "Decimal escape sequences and backreferences are not allowed in a character class." errors
                | S.unitAt s (i + 1) == '0' = report i 1487
                    ("Octal escape sequences are not allowed. Use the syntax " <> suggestion <> ".") errors
                | otherwise = report i 1536
                    ("Octal escape sequences and backreferences are not allowed in a character class. If this was intended as an escape sequence, use the syntax " <> suggestion <> " instead.") errors
         in { at: max (i + 2) j, errors: es, value: -2 }

classString :: Pattern -> Int -> Errors -> Character
classString p begin = loop begin 0 false
  where
  s = p.s
  loop i count multiple errors
    | i >= p.stop = { at: i, errors: expected i "}" errors, value: -2 }
    | S.unitAt s i == '}' = { at: i + 1, errors, value: if multiple || count /= 1 then -3 else -1 }
    | S.unitAt s i == '|' = loop (i + 1) 0 (multiple || count /= 1) errors
    | S.unitAt s i == '\\' =
        if A.elem (S.unitAt s (i + 1)) ['q', 'p', 'P', 'd', 'D', 'w', 'W', 's', 'S'] then
          loop (i + 2) (count + 1) multiple (report i 1535 "This character cannot be escaped in a regular expression." errors)
        else let r = escape p true i errors
             in loop r.at (count + 1) multiple r.errors
    | otherwise =
        let r = classChar p i errors
        in loop r.at (count + 1) multiple r.errors

property :: Pattern -> Int -> Errors -> Character
property p i errors =
  let s = p.s
      scan j =
        let c = S.unitAt s j
        in if letter c || S.digit c || c == '_' then scan (j + 1) else j
      begin = i + 3
      nameEnd = scan begin
      name = S.slice s begin nameEnd
      pair = S.unitAt s nameEnd == '='
      valueAt = nameEnd + 1
      end = if pair then scan valueAt else nameEnd
      closed = S.unitAt s end == '}'
      strings = not pair && A.elem name
        [ "Basic_Emoji", "Emoji_Keycap_Sequence", "RGI_Emoji_Modifier_Sequence"
        , "RGI_Emoji_Flag_Sequence", "RGI_Emoji_Tag_Sequence", "RGI_Emoji_ZWJ_Sequence", "RGI_Emoji" ]
      category = name == "gc" || name == "General_Category"
      script = A.elem name ["sc", "Script", "scx", "Script_Extensions"]
      es = if p.unicode then errors else report i 1530
        "Unicode property value expressions are only available when the Unicode (u) flag or the Unicode Sets (v) flag is set." errors
      key
        | pair && name == "" = report begin 1523 "Expected a Unicode property name." es
        | pair && not (category || script) = report begin 1524 "Unknown Unicode property name." es
        | pair = es
        | name == "" = report begin 1527 "Expected a Unicode property name or value." es
        | strings && not p.sets = report begin 1528
            "Any Unicode property that would possibly match more than a single character is only available when the Unicode Sets (v) flag is set." es
        | strings && S.unitAt s (i + 1) == 'P' = noStrings begin es
        | strings || generalCategory name || binaryProperty name = es
        | otherwise = report begin 1529 "Unknown Unicode property name or value." es
      -- Script and Script_Extensions values still need a Unicode script table.
      value
        | pair && valueAt == end = report valueAt 1525 "Expected a Unicode property value." key
        | pair && category && not (generalCategory (S.slice s valueAt end)) = report valueAt 1526 "Unknown Unicode property value." key
        | otherwise = key
  in { at: if closed then end + 1 else end, value: if strings then -3 else -1
     , errors: if closed then value else expected end "}" value }

-- ECMAScript property aliases are case-sensitive, with no loose matching.
generalCategory :: String -> Boolean
generalCategory name = CU.contains (String.Pattern (" " <> name <> " "))
  (" C Other Cc Control cntrl Cf Format Cn Unassigned Co Private_Use Cs Surrogate L Letter LC Cased_Letter " <>
   "Ll Lowercase_Letter Lm Modifier_Letter Lo Other_Letter Lt Titlecase_Letter Lu Uppercase_Letter " <>
   "M Mark Combining_Mark Mc Spacing_Mark Me Enclosing_Mark Mn Nonspacing_Mark N Number Nd Decimal_Number digit " <>
   "Nl Letter_Number No Other_Number P Punctuation punct Pc Connector_Punctuation Pd Dash_Punctuation Pe Close_Punctuation " <>
   "Pf Final_Punctuation Pi Initial_Punctuation Po Other_Punctuation Ps Open_Punctuation S Symbol Sc Currency_Symbol " <>
   "Sk Modifier_Symbol Sm Math_Symbol So Other_Symbol Z Separator Zl Line_Separator Zp Paragraph_Separator Zs Space_Separator ")

binaryProperty :: String -> Boolean
binaryProperty name = CU.contains (String.Pattern (" " <> name <> " "))
  (" ASCII ASCII_Hex_Digit AHex Alphabetic Alpha Any Assigned Bidi_Control Bidi_C Bidi_Mirrored Bidi_M Case_Ignorable CI Cased " <>
   "Changes_When_Casefolded CWCF Changes_When_Casemapped CWCM Changes_When_Lowercased CWL Changes_When_NFKC_Casefolded CWKCF " <>
   "Changes_When_Titlecased CWT Changes_When_Uppercased CWU Dash Default_Ignorable_Code_Point DI Deprecated Dep Diacritic Dia " <>
   "Emoji Emoji_Component EComp Emoji_Modifier EMod Emoji_Modifier_Base EBase Emoji_Presentation EPres Extended_Pictographic ExtPict " <>
   "Extender Ext Grapheme_Base Gr_Base Grapheme_Extend Gr_Ext Hex_Digit Hex IDS_Binary_Operator IDSB IDS_Trinary_Operator IDST " <>
   "ID_Continue IDC ID_Start IDS Ideographic Ideo Join_Control Join_C Logical_Order_Exception LOE Lowercase Lower Math " <>
   "Noncharacter_Code_Point NChar Pattern_Syntax Pat_Syn Pattern_White_Space Pat_WS Quotation_Mark QMark Radical Regional_Indicator RI " <>
   "Sentence_Terminal STerm Soft_Dotted SD Terminal_Punctuation Term Unified_Ideograph UIdeo Uppercase Upper Variation_Selector VS " <>
   "White_Space space XID_Continue XIDC XID_Start XIDS ")

classChar :: Pattern -> Int -> Errors -> Character
classChar p i errors =
  let s = p.s
      c = S.unitAt s i
      cp = S.codePoint s i
      reserved = A.elem c ['!', '#', '%', '*', '+', ',', '.', ':', ';', '<', '=', '>', '?', '@', '^', '`', '~']
  in if p.sets && reserved && S.unitAt s (i + 1) == c then
       { at: i + 2, value: -2, errors: report i 1522
           "A character class must not contain a reserved double punctuator. Did you mean to escape it with backslash?" errors }
     else if p.sets && A.elem c ['(', ')', '[', ']', '{', '}', '/', '-', '|'] then
       { at: i + 1, value: -2, errors: unexpected s i errors }
     else { at: i + width cp, value: cp, errors }

data Operation = Empty | Single | Union | Intersection | Difference

derive instance eqOperation :: Eq Operation

-- In v mode class operands may themselves be classes. The operators && and
-- -- require explicit nesting to combine with each other or with a union.
characterClass :: Pattern -> Int -> Int -> Errors -> Character
characterClass p depth begin errors
  | depth >= 128 = { at: p.stop, value: -2, errors: report begin 90002 "Nesting limit exceeded." errors }
  | otherwise = loop first Empty false (-1) errors
  where
  s = p.s
  negated = S.unitAt s begin == '^'
  first = if negated then begin + 1 else begin
  mixed i = report i 1519 "Operators must not be mixed within a character class. Wrap it in a nested class instead."
  missing i = report i 1520 "Expected a class set operand."
  atom i es = case S.unitAt s i of
    '\\' -> escape p true i es
    '[' | p.sets -> characterClass p (depth + 1) (i + 1) es
    _ -> classChar p i es
  loop i op need strings es =
    let c = S.unitAt s i
        next = S.unitAt s (i + 1)
        binary = op == Intersection || op == Difference
    in if i >= p.stop || c == ']' then
         let issues | need = missing i es
                    | i >= p.stop = expected i "]" es
                    | negated && strings >= 0 = noStrings strings es
                    | otherwise = es
         in { at: min p.stop (i + 1), value: if not negated && strings >= 0 then -3 else -1, errors: issues }
       else if p.sets && (c == '&' || c == '-') && c == next then
         let kind = if c == '&' then Intersection else Difference
             -- Once a class chooses union, intersection or subtraction, an
             -- incompatible operator does not change how later operands parse.
             active = if op == Empty || op == Single then kind else op
             issues | need || op == Empty = missing i es
                    | op == Union || (binary && kind /= op) = mixed i es
                    | otherwise = es
         in if c == '&' && S.unitAt s (i + 2) == '&' then
              loop (i + 3) active (active /= Union) strings (unexpected s (i + 2) issues)
            else loop (i + 2) active (active /= Union) strings issues
       else
         let issues = if binary && not need then expected i (if op == Intersection then "&&" else "--") es else es
             left = atom i issues
             dash = left.at
             rightAt = dash + 1
             afterDash = S.unitAt s rightAt
             hasDash = S.unitAt s dash == '-' && not (p.sets && afterDash == '-')
             hasRange = hasDash && afterDash /= ']' && rightAt < p.stop
             stringAt
               | op == Difference = strings
               | op == Intersection = if left.value == -3 then strings else -1
               | left.value == -3 = i
               | otherwise = strings
         in if hasRange then
              let right = atom rightAt (if binary then mixed dash left.errors else left.errors)
                  checked = range p i left rightAt right
              in loop right.at (if binary then op else Union) false strings checked
            else
              let kind = if op == Empty then Single else if binary then op else Union
              in loop (if hasDash then rightAt else dash) kind false stringAt left.errors

range :: Pattern -> Int -> Character -> Int -> Character -> Errors
range p start left end right =
  let boundary i n errors =
        if p.unicode && (n == -1 || n == -3) then report i 1516
          "A character class range must not be bounded by another character class." errors
        else errors
      -- In legacy mode a raw astral character spans two class atoms. Its
      -- trailing (leading) surrogate touches the dash on the left (right).
      split i n = not p.unicode && n >= 65536 && S.unitAt p.s i /= '\\'
      lo = if split start left.value then 56320 + mod (left.value - 65536) 1024 else left.value
      hi = if split end right.value then 55296 + (right.value - 65536) / 1024 else right.value
  in if lo < 0 || hi < 0 then boundary end hi (boundary start lo right.errors)
     else if lo > hi then report start 1517 "Range out of order in character class." right.errors
     else right.errors

noStrings :: Int -> Errors -> Errors
noStrings i = report i 1518
  "Anything that would possibly match more than a single character is invalid inside a negated character class."
