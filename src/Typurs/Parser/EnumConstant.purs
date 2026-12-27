module Typurs.Parser.EnumConstant (module Values, initializer, operator, afterOperator, decimal, parseNumber, literal) where

import Prelude
import Data.Array as A
import Data.Tuple (Tuple(..))
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Int (toNumber, trunc)
import Data.Int.Bits as Bits
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Number as Number
import Data.String (Pattern(..), Replacement(..), replaceAll, toLower)
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote)
import Typurs.Parser.Cursor (EnumValue(..)) as Values
import Typurs.Parser.Cursor
  ( Cursor(..), EnumValue(..), EnumEntry, Parsed, at, done, enter, eof, expect, failed, history, index, issue
  , issueAt, kind, leave, next, nextChunk, peek, problem, stream, tag, token, unsupported
  )
import Typurs.Scanner as S

type Scope = { binding :: String -> Maybe EnumValue, scope :: Int, owner :: String, current :: String, values :: Map.Map String EnumEntry }

decimal :: Number -> String
decimal n | n == 0.0 = "0"
decimal n =
  let text = show n
  in if CU.takeRight 2 text == ".0" then CU.dropRight 2 text else text

-- Decimal literals use the same floating-point domain as ECMAScript.
-- Radix literals (0x, 0b, 0o) are converted with exact IEEE-754 double
-- round-to-nearest-even semantics, including overflow to Infinity.
parseNumber :: String -> Maybe Number
parseNumber raw =
  let text = replaceAll (Pattern "_") (Replacement "") raw
      -- The scanner separates a unary sign from its token, but literal
      -- types also arrive here with the sign attached to the spelling.
      negative = CU.take 1 text == "-"
      magnitude = if negative then CU.drop 1 text else text
      bitsPerDigit = case toLower (CU.take 2 magnitude) of
        "0x" -> 4
        "0b" -> 1
        "0o" -> 3
        _ -> 0
      digit c
        | c >= 'a' = toCharCode c - 87
        | c >= 'A' = toCharCode c - 55
        | otherwise = toCharCode c - 48
      toBits w d = case w of
        1 -> [d]
        3 -> [Bits.and (Bits.shr d 2) 1, Bits.and (Bits.shr d 1) 1, Bits.and d 1]
        _ -> [Bits.and (Bits.shr d 3) 1, Bits.and (Bits.shr d 2) 1, Bits.and (Bits.shr d 1) 1, Bits.and d 1]
      pow2 0 = 1.0
      pow2 n =
        let h = pow2 (n / 2)
        in if mod n 2 == 0 then h * h else h * h * 2.0
      radixValue chars =
        let bits = A.dropWhile (_ == 0) (A.concatMap (toBits bitsPerDigit <<< digit) chars)
            len = A.length bits
            accum = foldl (\acc b -> acc * 2.0 + toNumber b) 0.0
        in if len == 0 then 0.0
           else if len > 1024 then Number.infinity
           else if len <= 53 then accum bits
           else
             let mantissa = accum (A.take 53 bits)
                 lsb = fromMaybe 0 (A.index bits 52)
                 guard = fromMaybe 0 (A.index bits 53)
                 sticky = A.any (_ == 1) (A.drop 54 bits)
                 rounded = if guard == 1 && (sticky || lsb == 1) then mantissa + 1.0 else mantissa
             in rounded * pow2 (len - 53)
  in if CU.takeRight 1 text == "n" then Nothing
     else if bitsPerDigit == 0 then case Number.fromString text of
       Just n -> Just n
       Nothing | overflowDecimal magnitude -> Just (if negative then negate Number.infinity else Number.infinity)
       Nothing -> Nothing
     else
       let n = radixValue (CU.toCharArray (CU.drop 2 magnitude))
       in Just (if negative then negate n else n)
  where
  -- Decimal literals that exceed IEEE-754 finite double range (e.g. 1e999)
  -- evaluate to Infinity in ECMAScript, whereas Data.Number.fromString rejects
  -- non-finite results.
  overflowDecimal s =
    let chars = CU.toCharArray s
        isDigit c = c >= '0' && c <= '9'
        expIdx = A.findIndex (\c -> c == 'e' || c == 'E') chars
        mantissa = case expIdx of
          Just idx -> A.take idx chars
          Nothing -> chars
        exponent = case expIdx of
          Just idx -> Just (A.drop (idx + 1) chars)
          Nothing -> Nothing
        dotIdx = A.findIndex (_ == '.') mantissa
        validMantissa = case dotIdx of
          Nothing -> not (A.null mantissa) && A.all isDigit mantissa
          Just idx ->
            let pre = A.take idx mantissa
                post = A.drop (idx + 1) mantissa
            in (not (A.null pre) || not (A.null post)) && A.all isDigit pre && A.all isDigit post
        nonzero = A.any (\c -> c >= '1' && c <= '9') mantissa
        validExp = case exponent of
          Nothing -> true
          Just expChars -> case A.uncons expChars of
            Just { head: '-', tail } -> false
            Just { head: '+', tail } -> not (A.null tail) && A.all isDigit tail
            _ -> not (A.null expChars) && A.all isDigit expChars
    in validMantissa && nonzero && validExp

-- Keep one representation for enum identity, declarations and runtime values.
literal :: EnumValue -> String
literal (Numeric n) = decimal n
literal (Dynamic expression) = expression
literal (Text s) = "\"" <> CU.fromCharArray (A.concatMap escape (CU.toCharArray s)) <> "\""
  where
  digit n = CU.take 1 (CU.drop n "0123456789abcdef")
  escape c
    | c == '"' || c == '\\' = ['\\', c]
    | c < ' ' =
        let n = toCharCode c
        in CU.toCharArray ("\\u00" <> digit (n / 16) <> digit (mod n 16))
    | otherwise = [c]

-- A short chain of aliases can otherwise double the emitted text at
-- each step. Count UTF-16 code units before allocating the concatenation.
maxExpansion :: Int
maxExpansion = 1048576

exceedsLimit :: String -> String -> Boolean
exceedsLimit left right = CU.length right > maxExpansion - CU.length left

tooLarge :: Cursor -> Parsed EnumValue
tooLarge = invalid <<< problem 90002 "Enum string expansion limit exceeded."

asText :: EnumValue -> String
asText (Numeric n) = decimal n
asText (Text s) = s
asText (Dynamic expression) = expression

-- ToInt32 truncates toward zero and wraps, including on fractional and
-- out-of-range operands. PureScript's ordinary Int conversion clamps.
int32 :: Number -> Int
int32 n
  | not (Number.isFinite n) = 0
  | otherwise =
      let low = Number.remainder (Number.trunc n) 4294967296.0
      in trunc (if low >= 2147483648.0 then low - 4294967296.0
                else if low < -2147483648.0 then low + 4294967296.0 else low)

arithmetic :: String -> Number -> Number -> Number
arithmetic op x y = case op of
  "+" -> x + y
  "-" -> x - y
  "*" -> x * y
  "/" -> x / y
  "%" -> Number.remainder x y
  "**" | Number.abs x == 1.0 && not (Number.isFinite y) -> Number.nan
  "**" -> Number.pow x y
  _ ->
    let left = int32 x
        right = int32 y
        shift = Bits.and right 31
    in case op of
      "&" -> toNumber (Bits.and left right)
      "|" -> toNumber (Bits.or left right)
      "^" -> toNumber (Bits.xor left right)
      "<<" -> toNumber (Bits.shl left shift)
      ">>" -> toNumber (Bits.shr left shift)
      _ ->
        let unsigned = toNumber (Bits.zshr left shift)
        in if unsigned < 0.0 then unsigned + 4294967296.0 else unsigned

-- Reassemble only adjacent expression tokens. A comment or whitespace
-- between two greater-than signs prevents them forming a shift.
operator :: Cursor -> String
operator c =
  let t = tag c
  in if t == 6 then
       if at ")" c || at "," c || at ";" c || at "}" c || at "]" c || at ":" c then ""
       else
         let op = token c
             s = stream c
             i = index c
             joined n text = S.end s (n - 1) == S.start s n && S.isToken s n text
             right shift n = if joined n "=" then shift <> "=" else shift
         in case op of
           "<" | joined (i + 1) "<" -> "<<"
           ">" | joined (i + 1) ">" ->
             if joined (i + 2) ">" then right ">>>" (i + 3) else right ">>" (i + 2)
           ">" -> right ">" (i + 1)
           _ -> op
     else if t == 1 || t == 10 then
       if at "in" c then "in"
       else if at "as" c then "as"
       else if at "instanceof" c then "instanceof"
       else if at "satisfies" c then "satisfies"
       else ""
     else ""

afterOperator :: String -> Cursor -> Cursor
afterOperator op c = case op of
  "<<" -> next (next c)
  ">=" -> next (next c)
  ">>" -> next (next c)
  ">>>" -> next (next (next c))
  ">>=" -> next (next (next c))
  ">>>=" -> next (next (next (next c)))
  _ -> next c

precedence :: String -> Int
precedence = case _ of
  "|" -> 1
  "^" -> 2
  "&" -> 3
  "<<" -> 4
  ">>" -> 4
  ">>>" -> 4
  "+" -> 5
  "-" -> 5
  "*" -> 6
  "/" -> 6
  "%" -> 6
  "**" -> 7
  _ -> 0

invalid :: Cursor -> Parsed EnumValue
invalid = done (Numeric 0.0)

initializer :: Boolean -> Scope -> Maybe Number -> Cursor -> Parsed EnumValue
initializer ambient scope auto member =
  let eq = next member
  in if token eq == "=" then expression scope 1 (next eq)
     else if ambient then done (Dynamic "") eq
     else case auto of
       Nothing -> invalid (problem 1061 "Enum member must have initializer." member)
       Just n -> done (Numeric n) eq

-- Fold only side-effect-free constants. Nonconstant expressions must never
-- acquire a made-up value by running user code or treating a name as zero.
expression :: Scope -> Int -> Cursor -> Parsed EnumValue
expression scope limit start
  | failed start = invalid start
  | otherwise = leave (operators scope limit start (prefix scope (enter start)))

operators :: Scope -> Int -> Cursor -> Parsed EnumValue -> Parsed EnumValue
operators scope limit start lhs =
  let c = lhs.rest
      op = operator c
      power = precedence op
  in if failed c || power < limit then lhs
     else if op == "**" && A.elem (token start) ["+", "-", "~"] then
       invalid (problem 17006 ("An unary expression with the '" <> token start <>
         "' operator is not allowed in the left-hand side of an exponentiation expression. Consider enclosing the expression in parentheses.") start)
     else
       let right = afterOperator op c
           rhs = expression scope (if op == "**" then power else power + 1) right
       in if failed rhs.rest then rhs
          else case lhs.node, rhs.node of
            Numeric a, Numeric b ->
              let value = Numeric (arithmetic op a b)
                  after = if power == 4 && Number.abs b >= 32.0 then
                            redundantShift start c op b rhs.rest
                          else rhs.rest
              in operators scope limit start (done value after)
            Dynamic _, Text _ | op == "+" -> invalid (unsupported "a dynamic string enum initializer" start)
            Text _, Dynamic _ | op == "+" -> invalid (unsupported "a dynamic string enum initializer" start)
            Dynamic _, Numeric _ -> dynamic op rhs
            Numeric _, Dynamic _ -> dynamic op rhs
            Dynamic _, Dynamic _ -> dynamic op rhs
            _, _ | op == "+" ->
              let prefix = asText lhs.node
                  suffix = asText rhs.node
              in if exceedsLimit prefix suffix then tooLarge c
                 else operators scope limit start (done (Text (prefix <> suffix)) rhs.rest)
            Text _, Text _ ->
              let left = issueAt (index start) 2362 ("The left-hand side" <> arithmeticError) rhs.rest
                  both = issueAt (index right) 2363 ("The right-hand side" <> arithmeticError) left
              in operators scope limit start (done (Numeric 0.0) both)
            Text _, _ ->
              operators scope limit start (done (Numeric 0.0) (issueAt (index start) 2362 ("The left-hand side" <> arithmeticError) rhs.rest))
            _, Text _ ->
              operators scope limit start (done (Numeric 0.0) (issueAt (index right) 2363 ("The right-hand side" <> arithmeticError) rhs.rest))
  where
  dynamic op rhs =
    let left = literal lhs.node
        right = literal rhs.node
    in if exceedsLimit left right then tooLarge start
       else operators scope limit start (done (Dynamic ("(" <> left <> ") " <> op <> " (" <> right <> ")")) rhs.rest)
  arithmeticError = " of an arithmetic operation must be of type 'any', 'number', 'bigint' or an enum type."

redundantShift :: Cursor -> Cursor -> String -> Number -> Cursor -> Cursor
redundantShift start opAt op b (Cursor s i d keep f h) =
  let left = S.slice s (S.start s (index start)) (S.end s (index opAt - 1))
      message = "This operation can be simplified. This shift is identical to " <> "\x60" <>
        left <> " " <> op <> " " <> decimal (Number.remainder b 32.0) <> "\x60."
  in case issue 6807 message (Cursor s (index start) d keep f h) of
    Cursor _ _ _ _ f' changed -> Cursor s i d keep f' changed

prefix :: Scope -> Cursor -> Parsed EnumValue
prefix scope c = case token c of
  _ | failed c -> invalid c
  "(" ->
    let inner = expression scope 1 (next c)
    in done inner.node (expect ")" inner.rest)
  sign | sign == "-" || sign == "+" || sign == "~" ->
    let arg = expression scope 8 (next c)
    in case arg.node of
      Dynamic value -> done (Dynamic (sign <> "(" <> value <> ")")) arg.rest
      Text _ -> invalid (unsupported "nonconstant enum initializers" c)
      Numeric n ->
        let value = if sign == "-" then -n else if sign == "+" then n else toNumber (Bits.complement (int32 n))
        in done (Numeric value) arg.rest
  raw | kind c == "number" -> case parseNumber raw of
    Nothing -> invalid (unsupported "this numeric enum initializer" c)
    Just n -> done (Numeric n) (next c)
  raw | kind c == "string" -> done (Text (unquote raw)) (next c)
  raw | kind c == "template" -> done (Text (unquote raw)) (nextChunk c)
  _ | kind c == "templateHead" -> template scope c
  raw | A.elem raw ["null", "true", "false"] && A.elem (peek c) [",", "}"] ->
    let ty = if raw == "null" then "null" else "boolean"
    in invalid (problem 18033 ("Type '" <> ty <> "' is not assignable to type 'number' as required for computed enum member values.") c)
  _ | kind c == "identifier" -> reference scope c
  _ -> invalid (problem 1109 "Expression expected." c)

template :: Scope -> Cursor -> Parsed EnumValue
template scope start = piece "" start
  where
  dynamic (Dynamic _) = true
  dynamic _ = false
  piece acc c =
    let tail = kind c == "templateTail"
        raw = CU.dropRight (if tail then 1 else 2) (CU.drop 1 (token c))
        literalPart = unquote ("`" <> raw <> "`")
    in if exceedsLimit acc literalPart then tooLarge c
       else if tail then done (Text (acc <> literalPart)) (nextChunk c)
       else
         let sub = expression scope 1 (nextChunk c)
         in if failed sub.rest then sub
            else if dynamic sub.node then invalid (unsupported "a dynamic enum template" c)
            else if kind sub.rest == "templateMiddle" || kind sub.rest == "templateTail" then
              let value = asText sub.node
                  remaining = maxExpansion - CU.length acc - CU.length literalPart
              in if CU.length value > remaining then tooLarge c
                 else piece (acc <> literalPart <> value) sub.rest
            else invalid (problem 1005 "'}' expected." sub.rest)

reference :: Scope -> Cursor -> Parsed EnumValue
reference scope c =
  let owner path cursor
        | token cursor == scope.owner && (peek cursor == "." || peek cursor == "[")
        , path == "" || path == (history c).cold.namespacePath = Just cursor
        | kind cursor == "identifier" && peek cursor == "." && path /= (history c).cold.namespacePath =
            owner (path <> token cursor <> ".") (next (next cursor))
        | otherwise = Nothing
      outer = owner "" c
      qualified = case outer of
        Just _ -> true
        Nothing -> false
      access = case outer of
        Just base -> next base
        Nothing -> next c
      item = next access
      -- Earlier enum declarations in this lexical scope and imported
      -- enum objects are safe to fold. Never execute arbitrary getters.
      peer = case Map.lookup (Tuple scope.scope (token c)) (history c).cold.enumGroups of
        Just group -> Just group
        Nothing | scope.scope == 0 -> Map.lookup (Tuple (-2) (token c)) (history c).cold.enumGroups
        _ -> Nothing
      peerMember group key after = case Map.lookup key group.values of
        -- Preserve the reference in the expression tree. A runtime
        -- read can be the only use keeping an import alive.
        Just { value: Dynamic _ } -> invalid (unsupported "nonconstant enum initializers" c)
        Just result -> done result.value after
        Nothing -> invalid (problem 2339 ("Property '" <> key <> "' does not exist on type 'typeof " <> token c <> "'.") item)
      lookup key after = case Map.lookup key scope.values of
        Just { value: Dynamic _ } -> done (Dynamic (scope.owner <> "[" <> literal (Text key) <> "]")) after
        Just result -> done result.value after
        Nothing | key == scope.current ->
          done (Numeric 0.0) (issueAt (index c) 2565 ("Property '" <> key <> "' is used before being assigned.") after)
        Nothing | declaredLater scope.owner key after ->
          done (Numeric 0.0) (issueAt (index c) 2651 "A member initializer in a enum declaration cannot reference members declared after it, including members defined in other enums." after)
        Nothing | qualified -> invalid (problem 2339 ("Property '" <> key <> "' does not exist on type 'typeof " <> scope.owner <> "'.") item)
        -- Both compilers serialize non-finite numeric values this way.
        -- In source code these names may instead refer to local bindings.
        Nothing | Just value <- scope.binding key -> done value after
        Nothing | (history c).declarationFile && key == "Infinity" -> done (Numeric Number.infinity) after
        Nothing | (history c).declarationFile && key == "NaN" -> done (Numeric Number.nan) after
        Nothing -> invalid (unsupported "nonconstant enum initializers" c)
  in if qualified && token access == "." && kind item == "identifier" then lookup (token item) (next item)
     else if qualified && token access == "[" && kind item == "string" then
       lookup (unquote (token item)) (expect "]" (next item))
     else case peer of
       Just group | token access == "." && kind item == "identifier" ->
         peerMember group (token item) (next item)
       Just group | token access == "[" && kind item == "string" ->
         peerMember group (unquote (token item)) (expect "]" (next item))
       _ -> lookup (token c) (next c)

-- Look ahead only for an unresolved name. A later declaration in
-- the same lexical block contributes names but cannot supply a value.
declaredLater :: String -> String -> Cursor -> Boolean
declaredLater owner key = members
  where
  members c
    | eof c = false
    | token c == "}" = search 0 (next c)
    | token c == "," && unquote (peek c) == key = true
    | otherwise = members (next c)
  search depth c
    | eof c = false
    | token c == "}" = depth > 0 && search (depth - 1) (next c)
    | token c == "{" = search (depth + 1) (next c)
    | depth == 0 && token c == "enum" && peek c == owner =
        let open = next (next c)
        in token open == "{" && (unquote (peek open) == key || members (next open))
    | otherwise = search depth (next c)
