module Typurs.Parser.EnumConstant (EnumValue(..), initializer, decimal, parseNumber, literal) where

import Prelude
import Data.Array as A
import Data.Char (toCharCode)
import Data.Foldable (foldl)
import Data.Int (toNumber, trunc)
import Data.Int.Bits as Bits
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Number as Number
import Data.String (Pattern(..), Replacement(..), replaceAll, toLower)
import Data.String.CodeUnits as CU
import Typurs.Literal (unquote)
import Typurs.Parser.Cursor
  ( Cursor(..), Parsed, done, enter, eof, expect, failed, history, index, issue
  , kind, leave, next, peek, problem, stream, token, unsupported
  )
import Typurs.Scanner as S

data EnumValue = Numeric Number | Text String

type Scope = { owner :: String, current :: String, values :: Map.Map String EnumValue }

decimal :: Number -> String
decimal n | n == 0.0 = "0"
decimal n =
  let text = show n
  in if CU.takeRight 2 text == ".0" then CU.dropRight 2 text else text

-- Decimal literals use the same floating-point domain as ECMAScript.
-- Radix literals are already validated by the scanner. Restrict explicit
-- accumulation to integers that can be represented exactly as doubles.
parseNumber :: String -> Maybe Number
parseNumber raw =
  let text = replaceAll (Pattern "_") (Replacement "") raw
      base = case toLower (CU.take 2 text) of
        "0x" -> 16.0
        "0b" -> 2.0
        "0o" -> 8.0
        _ -> 10.0
      digit c
        | c >= 'a' = toCharCode c - 87
        | c >= 'A' = toCharCode c - 55
        | otherwise = toCharCode c - 48
      step n c = n * base + toNumber (digit c)
  in if CU.takeRight 1 text == "n" then Nothing
     else if base == 10.0 then Number.fromString text
     else
       let n = foldl step 0.0 (CU.toCharArray (CU.drop 2 text))
       in if n > 9007199254740991.0 then Nothing else Just n

-- Keep one representation for enum identity, declarations and runtime values.
literal :: EnumValue -> String
literal (Numeric n) = decimal n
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

-- The scanner splits angles to disambiguate nested type arguments. Only
-- adjacent tokens can form one shift operator in an expression.
operator :: Cursor -> String
operator c =
  let op = token c
      s = stream c
      i = index c
      adjacent n = S.end s n == S.start s (n + 1)
  in if (op == "<" || op == ">") && peek c == op && adjacent i then
       if op == ">" && S.lexeme s (i + 2) == ">" && adjacent (i + 1) then ">>>"
       else op <> op
     else op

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

initializer :: Scope -> Maybe Number -> Cursor -> Parsed EnumValue
initializer scope auto member =
  let eq = next member
  in if token eq == "=" then expression scope 1 (next eq)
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
       let right = if op == ">>>" then next (next (next c))
                   else if power == 4 then next (next c)
                   else next c
           rhs = expression scope (if op == "**" then power else power + 1) right
       in if failed rhs.rest then rhs
          else case lhs.node, rhs.node of
            Numeric a, Numeric b ->
              let value = Numeric (arithmetic op a b)
                  after = if power == 4 && Number.abs b >= 32.0 then
                            redundantShift start c op b rhs.rest
                          else rhs.rest
              in operators scope limit start (done value after)
            _, _ | op == "+" ->
              let prefix = asText lhs.node
                  suffix = asText rhs.node
              in if exceedsLimit prefix suffix then tooLarge c
                 else operators scope limit start (done (Text (prefix <> suffix)) rhs.rest)
            Text _, _ -> invalid (problem 2362 ("The left-hand side" <> arithmeticError) start)
            _, Text _ -> invalid (problem 2363 ("The right-hand side" <> arithmeticError) right)
  where
  arithmeticError = " of an arithmetic operation must be of type 'any', 'number', 'bigint' or an enum type."

redundantShift :: Cursor -> Cursor -> String -> Number -> Cursor -> Cursor
redundantShift start opAt op b (Cursor s i d keep h) =
  let left = S.slice s (S.start s (index start)) (S.end s (index opAt - 1))
      message = "This operation can be simplified. This shift is identical to " <> "\x60" <>
        left <> " " <> op <> " " <> decimal (Number.remainder b 32.0) <> "\x60."
  in case issue 6807 message (Cursor s (index start) d keep h) of
    Cursor _ _ _ _ changed -> Cursor s i d keep changed

prefix :: Scope -> Cursor -> Parsed EnumValue
prefix scope c = case token c of
  _ | failed c -> invalid c
  "(" ->
    let inner = expression scope 1 (next c)
    in done inner.node (expect ")" inner.rest)
  sign | sign == "-" || sign == "+" || sign == "~" ->
    let arg = expression scope 8 (next c)
    in case arg.node of
      Text _ -> invalid (unsupported "nonconstant enum initializers" c)
      Numeric n ->
        let value = if sign == "-" then -n else if sign == "+" then n else toNumber (Bits.complement (int32 n))
        in done (Numeric value) arg.rest
  raw | kind c == "number" -> case parseNumber raw of
    Nothing -> invalid (unsupported "this numeric enum initializer" c)
    Just n -> done (Numeric n) (next c)
  raw | kind c == "string" || kind c == "template" -> done (Text (unquote raw)) (next c)
  _ | kind c == "templateHead" -> template scope c
  raw | A.elem raw ["null", "true", "false"] && A.elem (peek c) [",", "}"] ->
    let ty = if raw == "null" then "null" else "boolean"
    in invalid (problem 18033 ("Type '" <> ty <> "' is not assignable to type 'number' as required for computed enum member values.") c)
  _ | kind c == "identifier" -> reference scope c
  _ -> invalid (problem 1109 "Expression expected." c)

template :: Scope -> Cursor -> Parsed EnumValue
template scope start = piece "" start
  where
  piece acc c =
    let tail = kind c == "templateTail"
        raw = CU.dropRight (if tail then 1 else 2) (CU.drop 1 (token c))
        literalPart = unquote ("\"" <> raw <> "\"")
    in if exceedsLimit acc literalPart then tooLarge c
       else if tail then done (Text (acc <> literalPart)) (next c)
       else
         let sub = expression scope 1 (next c)
         in if failed sub.rest then sub
            else if kind sub.rest == "templateMiddle" || kind sub.rest == "templateTail" then
              let value = asText sub.node
                  remaining = maxExpansion - CU.length acc - CU.length literalPart
              in if CU.length value > remaining then tooLarge c
                 else piece (acc <> literalPart <> value) sub.rest
            else invalid (problem 1005 "'}' expected." sub.rest)

reference :: Scope -> Cursor -> Parsed EnumValue
reference scope c =
  let qualified = token c == scope.owner && (peek c == "." || peek c == "[")
      item = next (next c)
      lookup key after = case Map.lookup key scope.values of
        Just result -> done result after
        Nothing | key == scope.current ->
          invalid (problem 2565 ("Property '" <> key <> "' is used before being assigned.") c)
        Nothing | declaredLater key after ->
          invalid (problem 2651 "A member initializer in a enum declaration cannot reference members declared after it, including members defined in other enums." c)
        Nothing | qualified -> invalid (problem 2339 ("Property '" <> key <> "' does not exist on type 'typeof " <> scope.owner <> "'.") item)
        -- Both compilers serialize non-finite numeric values this way.
        -- In source code these names may instead refer to local bindings.
        Nothing | (history c).declarationFile && key == "Infinity" -> done (Numeric Number.infinity) after
        Nothing | (history c).declarationFile && key == "NaN" -> done (Numeric Number.nan) after
        Nothing -> invalid (unsupported "nonconstant enum initializers" c)
  in if qualified && peek c == "." && kind item == "identifier" then lookup (token item) (next item)
     else if qualified && peek c == "[" && kind item == "string" then
       lookup (unquote (token item)) (expect "]" (next item))
     else lookup (token c) (next c)

-- Look ahead only for an unresolved name. A supported initializer has
-- no comma operators or nested declarations.
declaredLater :: String -> Cursor -> Boolean
declaredLater key c
  | eof c || token c == "}" = false
  | token c == "," && unquote (peek c) == key = true
  | otherwise = declaredLater key (next c)
