module Typurs.Check.Operators (binary, unary, unused, enumIndex, member, privateWrite, index, comparable, reaches) where

import Prelude
import Typurs.Check.Iterators as Iterators
import Data.Array as A
import Data.Map as Map
import Typurs.Parser.Enum (decimal, parseNumber)
import Data.Maybe (Maybe(..), isJust)
import Data.String.CodeUnits as CU
import Typurs.Check.Library as Library
import Typurs.Check.ClassShape (abstractNames)
import Typurs.Check.Relation (assignable, fieldsOf)
import Typurs.Check.Scope (Context, Typed, invalid, isEnum, namespaceClass, ok)
import Typurs.Check.Types
import Typurs.Syntax (FieldKind(..), Expr(..), Type(..))

unary :: Definitions -> String -> Type -> Type
unary defs op operand = case op of
  "nonNull" ->
    let present t = case resolve defs t of
          TNull -> TNever
          TUndefined -> TNever
          TUnknown -> TNonNullUnknown
          TNamed _ name [] | Just (Parameter _) <- Map.lookup name defs -> TIntersection [t, TObject []]
          _ -> t
    in case resolve defs operand of
      TUnion ts -> union (map present ts)
      _ -> present operand
  "!" -> case resolve defs operand of
    TNever -> TBoolean
    _ | not (reaches defs "&&" operand) -> TLiteral "true" TBoolean
      | not (reaches defs "||" operand) -> TLiteral "false" TBoolean
    _ -> TBoolean
  "typeof" -> TUnion (map (\s -> TLiteral (show s) TString)
    ["bigint", "boolean", "function", "number", "object", "string", "symbol", "undefined"])
  "void" -> TUndefined
  "delete" -> TBoolean
  _ -> TNumber

-- A discarded comma operand may be intentional when it performs a
-- write, calls a function or reads a getter. Unary coercions and typeof
-- discard their result even when the operand itself was a call.
unused :: Expr -> Boolean
unused = case _ of
  Identifier _ name -> name /= "this" && name /= "super"
  Literal _ _ _ -> true
  Template _ _ -> true
  Arrow _ _ _ _ _ _ -> true
  ClassExpr _ _ -> true
  ArrayLit _ _ -> true
  ObjectLit _ _ -> true
  Unary _ op _ -> A.elem op ["!", "+", "-", "~", "typeof", "nonNull"]
  Call _ _ _ args | Just (TemplateObject _) <- A.head args -> true
  Binary _ _ op a b -> not (A.elem op ["=", "+=", "-=", "*=", "/=", "%=", "**=", "&=", "|=", "^=", "<<=", ">>=", ">>>=", "&&=", "||=", "??="])
    && unused a && unused b
  Conditional _ _ yes no -> unused yes && unused no
  _ -> false

-- Equality and case labels need an overlapping pair, even when neither
-- complete union can be assigned to the other. Preserve literal constraints
-- and nominal enum members while looking through aliases.
comparable :: Definitions -> Type -> Type -> Boolean
comparable defs x y =
  let parameter t = case resolve defs t of
        TNamed _ name _ | Just (Parameter _) <- Map.lookup name defs -> true
        _ -> false
      members t = case apparent defs t of
        TUnion ts -> ts
        other -> [other]
      normalize t = case t of
        TLiteral raw TNumber | Just n <- parseNumber raw -> TLiteral (decimal n) TNumber
        TNamed _ name _ | Just (Parameter TInfer) <- Map.lookup name defs -> TUnknown
        _ -> t
      overlap a b = assignable defs a b || assignable defs b a
      ys = map normalize (members y)
  -- Two type parameters are unrelated even when their constraints agree.
  -- A declared relationship such as U extends T still establishes overlap.
  in if parameter x && parameter y then overlap x y
     else A.any (\a -> A.any (overlap (normalize a)) ys) (members x)

-- Logical operators return one of their operands. Keep exactly the
-- alternatives of the left type that can short-circuit the expression.
part :: Definitions -> String -> Boolean -> Type -> Type
part defs op keep t =
  let select stop = if stop == keep then t else TNever
      test truth = select (if op == "??" then true else truth == (op == "||"))
      numeric raw = case parseNumber raw of
        Just n -> test (n /= 0.0)
        Nothing -> t
      broad falsy = if op == "??" then select true
                    else if keep == (op == "&&") then falsy else t
  in case resolve defs t of
    TUnion ts -> union (map (part defs op keep) ts)
    TNever -> TNever
    TNull -> select (op == "&&")
    TUndefined -> select (op == "&&")
    TVoid -> select (op == "&&")
    TLiteral raw TBoolean -> test (raw == "true")
    TLiteral raw TNumber -> numeric raw
    TEnumMember _ _ raw TNumber -> numeric raw
    TLiteral raw TString -> test (unquote raw /= "")
    TEnumMember _ _ raw TString -> test (unquote raw /= "")
    TBoolean | op /= "??" -> TLiteral (if keep == (op == "||") then "true" else "false") TBoolean
    TString -> broad (TLiteral "\"\"" TString)
    TNumber -> broad (TLiteral "0" TNumber)
    TAny -> t
    TUnknown -> t
    TNamed _ name _ | Just (Parameter _) <- Map.lookup name defs -> t
    _ -> test true

reaches :: Definitions -> String -> Type -> Boolean
reaches defs op t = case part defs op false t of
  TNever -> false
  _ -> true

binary :: Definitions -> Int -> Int -> String -> Expr -> Type -> Expr -> Type -> Typed
binary defs start rightAt op a x b y =
  -- Check a known member by its primitive type. Widening a numeric
  -- member of a heterogeneous enum would admit unrelated string members.
  let rawLeft = apparent defs x
      rawRight = apparent defs y
      operand = case _ of
        TEnumMember _ _ _ base -> base
        other -> widen other
      left = operand rawLeft
      right = operand rawRight
      label = "'" <> describeType (widen rawLeft) <> "' and '" <> describeType (widen rawRight) <> "'"
      arithmetic side at code = diagnostic at code ("The " <> side <> "-hand side of an arithmetic operation must be of type 'any', 'number', 'bigint' or an enum type.")
      unsupported = invalid (diagnostic start 2365 ("Operator '" <> op <> "' cannot be applied to types " <> label <> "."))
      symbol at = diagnostic at 2469 ("The '" <> op <> "' operator cannot be applied to type 'symbol'.")
      converted ty
        | includesSymbol defs left = { ty, errors: [symbol start] }
        | includesSymbol defs right = { ty, errors: [symbol rightAt] }
        | otherwise = ok ty
      numeric t = assignable defs t TNumber
      boolean t = not (isAny t) && assignable defs t TBoolean
  in case op of
    _ | op == "+" || op == "+=" -> case left, right of
      TString, _ -> converted TString
      _, TString -> converted TString
      _, _ | isAny left || isAny right -> converted TAny
      _, _ | assignable defs left TString || assignable defs right TString -> converted TString
      _, _ | numeric left && numeric right -> ok TNumber
      _, _ -> unsupported
    _ | op == "&&" || op == "||" || op == "??" ->
        ok (if reaches defs op x then union [part defs op true x, y] else x)
    _ | A.elem op ["==", "===", "!=", "!=="] ->
        let nullish t = case apparent defs t of
              TNull -> true
              TUndefined -> true
              _ -> false
            -- A fresh {} describes a value with no own properties.
            -- After storage the same shape denotes the wider empty type.
            fresh (ObjectLit _ []) target = case apparent defs target of
              TFunction _ _ _ -> true
              TNamed _ name _ | Just (Parameter _) <- Map.lookup name defs -> true
              _ -> assignable defs (TObject []) target
            fresh _ _ = true
            narrowPair = case x, y of
              TEnumMember aName _ _ _, TEnumMember bName _ _ _ -> aName == bName
              TLiteral _ _, TLiteral _ _ -> true
              TNamed _ _ _, _ -> true
              _, TNamed _ _ _ -> true
              TUnion _, _ -> true
              _, TUnion _ -> true
              _, _ -> false
            describe t = describeType (if narrowPair then t else widen t)
            pair = "'" <> describe x <> "' and '" <> describe y <> "'"
        in if nullish x || nullish y || comparable defs x y && fresh a y && fresh b x
           then ok TBoolean
           else { ty: TBoolean, errors: [ diagnostic start 2367 ("This comparison appears to be unintentional because the types " <> pair <> " have no overlap.") ] }
    _ | A.elem op ["<", ">", "<=", ">="] ->
        let result = converted TBoolean
            n = numeric left
            m = numeric right
            -- Every alternative must be numeric when the other operand is.
            -- Other ordered types need overlap after literal widening.
            base (TUnion ts) = union (map widen ts)
            base t = widen t
            compatible = if n || m then n && m else comparable defs (base x) (base y)
        in if not (A.null result.errors) || isAny left || isAny right || compatible then result
           else { ty: TBoolean, errors: unsupported.errors }
    "in" ->
      let check at t target = if assignable defs t target then [] else
            [diagnostic at 2322 ("Type '" <> describeType t <> "' is not assignable to type '" <> describeType target <> "'.")]
          object = case y of
            TNonNullUnknown ->
              [diagnostic rightAt 2638 "Type '{}' may represent a primitive value, which is not permitted as the right operand of the 'in' operator."]
            _ -> check rightAt right TNonPrimitive
      in { ty: TBoolean, errors: check start left (TUnion [TString, TNumber, TSymbol]) <> object }
    "instanceof" ->
      let -- One possible object constituent suffices on the left. The
          -- right operand must be callable in every union alternative.
          object t = case resolve defs t of
            TUnion choices -> A.any object choices
            TUnknown -> true
            TNamed _ n _ | Just (Parameter _) <- Map.lookup n defs -> true
            _ -> assignable defs t TNonPrimitive
          callable t = case apparent defs t of
            TUnion choices -> A.all callable choices
            TIntersection members -> A.any callable members
            TNamed (-2) "Function" [] -> true
            TFunction _ _ _ -> true
            TObject fs -> A.any (\f -> isClassKey f || isConstruct f || isCall f || case f.kind of
              ComputedKey _ key -> case resolve defs key of
                TUnique (-2) "Symbol.hasInstance" -> true
                _ -> false
              _ -> false) fs
            _ -> isAny t
          lhs = if object x then [] else [diagnostic start 2358 "The left-hand side of an 'instanceof' expression must be of type 'any', an object type or a type parameter."]
          rhs = if callable right then [] else [diagnostic rightAt 2359 "The right-hand side of an 'instanceof' expression must be a function, class or object with a 'Symbol.hasInstance' method."]
      in { ty: TBoolean, errors: lhs <> rhs }
    -- These operators occupy one token. TS2447 points there,
    -- even when the operand begins with several parentheses.
    _ | A.elem op ["&", "|", "^", "&=", "|=", "^="] && boolean left && boolean right ->
      let suggestion = case CU.take 1 op of
            "&" -> "&&"
            "|" -> "||"
            _ -> "!=="
      in { ty: TNumber, errors: [diagnostic (rightAt - 1) 2447 ("The '" <> op <> "' operator is not allowed for boolean types. Consider using '" <> suggestion <> "' instead.")] }
    _ ->
      let lhs = if numeric left then [] else [arithmetic "left" start 2362]
          rhs = if numeric right then [] else [arithmetic "right" rightAt 2363]
      in { ty: TNumber, errors: lhs <> rhs }

privateWrite :: Context -> Expr -> Int -> String -> Typed -> Typed
privateWrite env obj at name result =
  let initializing owner = case obj of
        Identifier _ "this" -> env.constructorFn == env.fn && owner == env.className
        _ -> false
  in if not (A.null result.errors) then result else case A.find (\m -> m.name == name) env.privateNames of
    Just m | m.method -> invalid (diagnostic at 2803 ("Cannot assign to private method '" <> name <> "'. Private methods are not writable."))
    Just m | m.getter || m.readonly && not (initializing m.owner) ->
      invalid (diagnostic at 2540 ("Cannot assign to '" <> name <> "' because it is a read-only property."))
    _ -> result

member :: Context -> Boolean -> Int -> Expr -> Type -> String -> Typed
member env strict at obj root name =
  let receiver = apparent defs root
      label = case obj of
        Identifier _ n -> "'" <> n <> "'"
        Member _ (Identifier _ n) key -> "'" <> n <> "." <> key <> "'"
        _ -> "Object"
      problem code suffix =
        let named = case _ of
              Member _ parent _ -> named parent
              Identifier _ _ -> true
              _ -> false
            actual | named obj = code
                   | code == 18047 = 2531
                   | code == 18048 = 2532
                   | code == 18049 = 2533
                   | otherwise = code
        in invalid (diagnostic (first obj) actual (label <> suffix))
      nullish values =
        let hasNull = A.any (\t -> case resolve defs t of
              TNull -> true
              _ -> false) values
            hasUndefined = A.any (\t -> case resolve defs t of
              TUndefined -> true
              _ -> false) values
        in if hasNull && hasUndefined then problem 18049 " is possibly 'null' or 'undefined'."
           else if hasNull then problem 18047 " is possibly 'null'."
           else if hasUndefined then problem 18048 " is possibly 'undefined'."
           else accessResolved 0 root receiver
  in case receiver of
    TNull | Literal _ _ TNull <- obj -> invalid (diagnostic (first obj) 18050 "The value 'null' cannot be used here.")
    TUndefined | Literal _ _ TUndefined <- obj -> invalid (diagnostic (first obj) 18050 "The value 'undefined' cannot be used here.")
    TNull | Identifier _ "super" <- obj -> invalid (diagnostic (first obj) 2531 "Object is possibly 'null'.")
    _ | Identifier _ "super" <- obj, TNamed _ owner _ <- root,
        Just binding <- Map.lookup owner env.values, A.elem name (abstractNames binding.ty) ->
      invalid (diagnostic at 2513 ("Abstract method '" <> name <> "' in class '" <> owner <> "' cannot be accessed via super expression."))
    TUnion ts -> nullish ts
    TUnknown ->
      let unknown = problem 18046 " is of type 'unknown'."
      in if privateId then unknown { errors = unknown.errors <> (access 0 TAny).errors } else unknown
    TNull -> problem 18047 " is possibly 'null'."
    TUndefined -> problem 18048 " is possibly 'undefined'."
    _ -> accessResolved 0 root receiver
  where
  defs = env.defs
  privateId = CU.take 1 name == "#"
  -- A field must be both present on the receiver and in lexical scope.
  -- In particular, a subclass can add a second private slot of its own.
  privateAccess fs =
    let matches f = f.name == name && privateField f
        visible f = case f.kind, A.find (\m -> m.name == name) env.privateNames of
          ClassProperty owner _ _, Just m -> owner == m.owner
          _, _ -> false
    in case A.find (\f -> matches f && visible f) fs of
      Just f -> ok (optional f.optional f.ty)
      Nothing -> case A.find matches fs of
        Just { kind: ClassProperty owner _ _ }
          | A.any (\m -> m.name == name && m.owner == owner) env.privateNames ->
              invalid (diagnostic at 18014 ("The property '" <> name <> "' cannot be accessed on type '" <> describeType root <> "' within this class because it is shadowed by another private identifier with the same spelling."))
          | otherwise -> invalid (diagnostic at 18013 ("Property '" <> name <> "' is not accessible outside class '" <> owner <> "' because it has a private identifier."))
        _ -> error
  inherited owner = case Map.lookup "this" env.values of
    Just binding | env.className /= "" -> case apparent defs binding.ty of
      TObject fs -> A.any (\f -> case f.kind of
        ClassProperty base _ _ -> base == owner
        _ -> false) fs
      _ -> false
    _ -> false
  -- Preserve the intrinsic global object's identity through aliases.
  -- A local binding named globalThis can still be an ordinary object.
  global = case root of
    TQuery _ "globalThis" [] -> true
    _ | Identifier _ "globalThis" <- obj, Just b <- Map.lookup "globalThis" env.values ->
      b.storage == "namespace" && b.level < 0
    _ -> false
  error
    | global = invalid (diagnostic at 7017 "Element implicitly has an 'any' type because type 'typeof globalThis' has no index signature.")
    | otherwise = invalid (diagnostic at 2339 ("Property '" <> name <> "' does not exist on type '" <> describeType root <> "'."))
  access depth ty
    | depth > 64 = error
    | otherwise = accessResolved depth ty (apparent defs ty)
  -- Reuse the apparent receiver from the nullability check. Keep its
  -- original type for class visibility, inherited fields and diagnostics.
  accessResolved depth ty apparentType =
    case widen apparentType of
        TAny | privateId && env.className == "" -> invalid (diagnostic at 18016 "Private identifiers are not allowed outside class bodies.")
        TAny | privateId && not (A.any (\m -> m.name == name) env.privateNames) -> error
        TAny | TNamed _ owner _ <- ty, Just (AliasBody _ (TNamed _ "@unresolved" _) _ _ _) <- Map.lookup owner defs -> ok TInfer
        TAny -> ok TAny
        -- Preserve an unresolved receiver across a property chain. A
        -- subsequent generic call only reports TS2347 for an actual any.
        TInfer -> ok TInfer
        TNever -> error
        TTuple _ ts | name == "length" -> ok (tupleLength ts)
        TTuple { readonly: ro } ts -> access (depth + 1) (if ro then TReadonlyArray (tupleElement ts) else TArray (tupleElement ts))
        TObject fs | privateId -> privateAccess fs
        object@(TObject fs) -> case readField name fs of
          Just {kind: ClassProperty owner "private" _} | env.className /= owner ->
            invalid (diagnostic at 2341 ("Property '" <> name <> "' is private and only accessible within class '" <> owner <> "'."))
          Just {kind: ClassProperty owner "protected" _} | env.className /= owner && not (inherited owner) ->
            invalid (diagnostic at 2445 ("Property '" <> name <> "' is protected and only accessible within class '" <> owner <> "' and its subclasses."))
          Just field@{kind: ClassProperty _ _ { method: false, isStatic: false, abstract: false }}
            | Identifier _ "super" <- obj ->
              { ty: optional field.optional field.ty
              , errors: [diagnostic at 2855 ("Class field '" <> name <> "' defined by the parent class is not accessible in the child class via super.")] }
          Just field -> { ty: optional field.optional (receiverType ty field.ty), errors: namespaceClass env at obj field }
          Nothing | Just t <- Library.member object name -> ok t
          Nothing -> case indexField (resolve defs) (TLiteral (show name) TString) fs of
            Just field -> ok (optional (strict || field.optional) (receiverType ty field.ty))
            Nothing -> error
        TUnion ts ->
          let results = map (access (depth + 1)) ts
              errors = A.concatMap _.errors results
          in case A.head errors of
            Nothing -> ok (union (map _.ty results))
            Just d | privateId && A.length errors == A.length results && A.all (\e -> e.message == d.message) errors -> invalid d
            _ -> error
        TIntersection ts -> case fieldsOf defs ty of
          Just fs -> accessResolved (depth + 1) ty (TObject fs)
          _ | not privateId, Just t <- project (resolve defs) (TIntersection ts) (TLiteral (show name) TString) -> ok (receiverType ty t)
          _ -> error
        receiver -> case Library.member receiver name of
          Just builtin -> ok builtin
          Nothing -> case receiver of
            TArray t -> extension depth "Array" t
            TReadonlyArray t -> extension depth "ReadonlyArray" t
            _ -> error
  extension depth array element =
    let key = "@augment#" <> array
    in if Map.member key defs then access (depth + 1) (TNamed (-1) key [{ at: -1, ty: element }]) else error

-- Numeric enums expose a readonly reverse index even before the first
-- member is declared. An ordinary empty object has no such signature.
enumIndex :: Context -> Expr -> Type -> Type -> Boolean
enumIndex env receiver owner key = case apparent env.defs owner of
  TObject fs | numericKey -> case fs, receiver of
    [], Identifier _ name | Just b <- Map.lookup name env.values -> isEnum b.storage
    _, _ -> isJust (enumName fs) && A.any numericMember fs
  _ -> false
  where
  numericMember f = case f.ty of
    TEnumMember _ _ _ TNumber -> true
    _ -> false
  numericKey = case key of
    TLiteral raw TString -> numericName (unquote raw)
    _ -> assignable env.defs key TNumber

index :: Context -> Boolean -> Int -> Expr -> Expr -> Type -> Type -> Typed
index env strict at receiver key obj (TEnumMember _ _ raw primitive) =
  index env strict at receiver key obj (TLiteral raw primitive)
index env strict at receiver key obj ty = case widen (apparent defs obj) of
  TAny -> ok TAny
  TInfer -> ok TInfer
  TUnknown -> unavailable
  TNull -> unavailable
  TUndefined -> unavailable
  TUnion parts | A.any nullish parts -> unavailable
  TTuple _ ts | Just issue <- tupleIndexError (first key) obj ts (apparent defs ty) ->
    { ty: TUndefined, errors: [issue] }
  TTuple _ ts | Just t <- tupleRead strict ts (apparent defs ty) -> ok t
  TTuple _ ts | iterator -> ok (Iterators.method "ArrayIterator" (tupleElement ts))
  TTuple _ ts | numericKey -> ok (optional strict (tupleElement ts))
  TReadonlyArray t -> atNumber t
  TArray t -> atNumber t
  TString | iterator -> ok (Iterators.method "StringIterator" TString)
  TString -> atNumber TString
  t@(TObject _) | enumIndex env receiver t ty -> ok (optional strict TString)
  -- One constituent may provide a readable index signature while the
  -- others impose constraints on writes for keys not yet instantiated.
  -- Keep the projection's identity until the relation knows its variance.
  TIntersection _ | TKeyOf _ <- resolve defs ty, Just _ <- project (resolve defs) (resolve defs obj) (resolve defs ty) ->
    ok (TIndexed (first key) obj ty)
  TIntersection ts | A.any (\t -> isKeyOf defs t ty) ts ->
    ok (TIndexed (first key) obj ty)
  _ | isKeyOf defs obj ty -> ok (TIndexed (first key) obj ty)
  base | Just t <- project (resolve defs) base (apparent defs ty) -> ok (optional (strict && unchecked base (apparent defs ty)) (receiverType obj t))
  _ | ObjectLit _ _ <- receiver, TLiteral raw _ <- ty ->
    invalid (diagnostic at 2339 ("Property '" <> unquote raw <> "' does not exist on type '" <> describeType obj <> "'."))
  _ | not (validKey (apparent defs ty)) -> badIndex
  TTuple _ ts -> atNumber (tupleElement ts)
  _ -> invalid (diagnostic at 7053 ("Element implicitly has an 'any' type because expression of type '" <> describeType (widen ty) <> "' can't be used to index type '" <> describeType obj <> "'."))
  where
  nullish t = case resolve defs t of
    TNull -> true
    TUndefined -> true
    _ -> false
  defs = env.defs
  unavailable = member env strict at receiver obj ""
  unchecked base k = case base, k of
    _, TUnion keys -> A.any (unchecked base) keys
    TUnion parts, _ -> A.any (\p -> unchecked (resolve defs p) k) parts
    TObject fs, TLiteral raw _ -> not (isJust (fieldNamed (unquote raw) fs))
      && isJust (indexField (resolve defs) k fs)
    TObject fs, _ -> case indexField (resolve defs) k fs of
      Just {kind: ComputedKey _ _} -> false
      Just {kind: AccessorKey _} -> false
      _ -> true
    _, _ -> false
  numericKey = case ty of
    TLiteral raw TString -> numericName (unquote raw)
    _ -> assignable defs ty TNumber
  iterator = case apparent defs ty of
    k@(TUnique _ _) -> sameType k Iterators.key
    _ -> false
  badIndex = invalid (diagnostic (first key) 2538 ("Type '" <> describeType ty <> "' cannot be used as an index type."))
  atNumber t = case ty of
    _ | iterator -> ok (Iterators.method "ArrayIterator" t)
    _ | numericKey -> ok (optional strict t)
    TLiteral value TString | Just method <- Library.member (widen (apparent defs obj)) (unquote value) -> ok method
    _ | not (validKey (apparent defs ty)) -> badIndex
    _ -> invalid (diagnostic (first key) 7015 "Element implicitly has an 'any' type because index expression is not of type 'number'.")
