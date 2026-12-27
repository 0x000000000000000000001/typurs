module Typurs.Check.Bindings
  ( variableTypeErrors, ambientErrors, valueConflict, forInErrors, functionScoped
  , classMemberErrors, bindProperties, memberKey, namedFieldErrors, mergedFieldErrors, fixedField, fieldLabel, mergeParameters, sameDeclarationType ) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String.CodeUnits as CU
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Template as Template
import Typurs.Check.Types
import Typurs.Memo (sameTypeRef)
import Typurs.Syntax (ClassDecl, Expr(..), Field, FieldKind(..), Property, Diagnostic, Type(..), TypeParam, typeParam)

functionScoped :: String -> Boolean
functionScoped kind = kind == "var" || kind == "ambient-var" || kind == "parameter"

valueConflict :: Int -> String -> Int -> String -> String -> Array Diagnostic
valueConflict prev prior at kind name = case unit of
  _
    | functionScoped prior && functionScoped kind -> []
    | prior == "ambient-fn" && kind == "ambient-fn" -> []
    | prior == "function" && kind == "function" ->
        both (\pos -> diagnostic pos 2393 "Duplicate function implementation.")
    | prior == "function" && kind == "ambient-fn" -> [mixed at]
    | prior == "ambient-fn" && kind == "function" -> [mixed prev]
    | prior == "class" && callable kind -> overload prev at
    | kind == "class" && callable prior -> overload at prev
    | prior == "ambient-class" && callable kind || kind == "ambient-class" && callable prior -> []
    | prior == "ambient-let" || prior == "let" || prior == "const" || prior == "ambient" ->
        both (\pos -> diagnostic pos 2451 ("Cannot redeclare block-scoped variable '" <> name <> "'."))
    | otherwise -> both (\pos -> duplicate pos name)
  where
  both problem = [problem prev, problem at]
  callable storage = storage == "function" || storage == "ambient-fn"
  mixed pos = diagnostic pos 2384 "Overload signatures must all be ambient or non-ambient."
  overload cls fn =
    [ diagnostic cls 2813 ("Class declaration cannot implement overload list for '" <> name <> "'.")
    , diagnostic fn 2814 "Function with bodies can only merge with classes that are ambient."
    ]

ambientErrors :: Int -> String -> Type -> Array Diagnostic
ambientErrors at name (TFunction _ ps result) =
  let implicit = if inferred result then
          [diagnostic at 7010 ("'" <> name <> "', which lacks return-type annotation, implicitly has an 'any' return type.")]
        else []
      parameter p
        | not (inferred p.ty) = []
        | p.rest = [diagnostic p.at 7019 ("Rest parameter '" <> p.name <> "' implicitly has an 'any[]' type.")]
        | otherwise = [diagnostic p.at 7006 ("Parameter '" <> p.name <> "' implicitly has an 'any' type.")]
  in implicit <> A.concatMap parameter ps
ambientErrors _ _ _ = []

-- Compare each declaration with the first in its own namespace. A third
-- occurrence can still agree with the first after a conflicting second.
duplicates :: forall a. (a -> String) -> (a -> a -> Array Diagnostic) -> Array a -> Array Diagnostic
duplicates key conflict items
  | A.length items < 2 = []
  | otherwise = (foldl add { seen: Map.empty, errors: [] } items).errors
  where
  add state item =
    let k = key item
    in case Map.lookup k state.seen of
      Nothing -> state { seen = Map.insert k item state.seen }
      Just old -> state { errors = state.errors <> conflict old item }

-- Syntax diagnostics stop at the first incompatible accessor. Binding
-- still visits every declaration, including both halves of a valid pair.
-- Keep unpaired duplicates separate so their bodies get checked too.
bindProperties :: Array Property -> { pairs :: Map.Map Int Property, errors :: Array Diagnostic }
bindProperties props
  | A.length props < 2 = { pairs: Map.empty, errors: [] }
  | otherwise =
      let result = foldl add { seen: Map.empty, pairs: Map.empty, errors: [], grammar: true } props
      in { pairs: result.pairs, errors: result.errors }
  where
  fixed p = case p.computed of
    TInfer -> true
    TUnique _ _ -> true
    TLiteral _ _ -> true
    TEnumMember _ _ { literal: Just _ } _ -> true
    _ -> false
  label p = case p.computed of
    TUnique _ _ -> "[" <> p.name <> "]"
    _ -> p.name
  report p = duplicate p.at (label p)
  add state p | Spread _ _ <- p.value = state
  add state p | not (fixed p) = state
  add state p =
    let key = memberKey p.name p.computed
        method = p.method && p.accessor == ""
        getter = p.accessor == "get"
        setter = p.accessor == "set"
    in case Map.lookup key state.seen of
      Nothing -> state { seen = Map.insert key
        { method, getter, setter, reported: false, declarations: [p] } state.seen }
      Just old ->
        let access = getter || setter
            wasAccessor = old.getter || old.setter
            repeated = getter && old.getter || setter && old.setter
            clash = method || old.method || repeated
            mixed = method /= old.method || access /= wasAccessor
            grammar
              | not state.grammar || method && old.method = []
              | repeated = [diagnostic p.at 1118 "An object literal cannot have multiple get/set accessors with the same name."]
              | mixed = [diagnostic p.at 1119 "An object literal cannot have property and accessor with the same name."]
              | not p.method = [diagnostic p.at 1117 "An object literal cannot have multiple properties with the same name."]
              | otherwise = []
            prior = case p.computed of
              _ | method && old.method && (not (inferred p.computed) || A.any (not <<< inferred <<< _.computed) old.declarations) -> []
              _ | old.reported -> []
              _ -> map report old.declarations
            conflicts = if clash then A.snoc prior (report p) else []
            pairs = case access && not clash && wasAccessor of
              true | Just q <- A.find (\d -> d.accessor /= "") old.declarations ->
                Map.insert q.at p (Map.insert p.at q state.pairs)
              _ -> state.pairs
            group = if clash then old { reported = true, method = old.method || method && wasAccessor }
                    else old { declarations = A.cons p old.declarations
                             , getter = getter || old.getter, setter = setter || old.setter }
        in { seen: Map.insert key group state.seen, pairs
           , grammar: state.grammar && not (repeated || mixed)
           , errors: state.errors <> grammar <> conflicts }

-- A dynamic key can denote a different property on every evaluation. Only
-- literal names and unique symbols participate in declaration conflicts.
fixedField :: Field -> Boolean
fixedField f = case f.kind of
  ComputedKey _ (TUnique _ _) -> true
  _ -> isNamed f

fieldLabel :: Field -> String
fieldLabel f = case f.kind of
  ComputedKey _ _ -> "[" <> f.name <> "]"
  _ -> f.name

-- Symbols and strings have disjoint namespaces even for identical spellings.
memberKey :: String -> Type -> String
memberKey _ (TUnique at owner) = "symbol:" <> show at <> ":" <> owner
memberKey name _ = "name:" <> name

classMemberErrors :: Definitions -> ClassDecl -> Array Diagnostic
classMemberErrors defs cls =
  let members = A.mapMaybe fixed cls.members
      baseErrors = duplicates key conflict members
      conflicted = Set.fromFoldable (A.mapMaybe (\m ->
        if A.any (\d -> d.code == 2300 && d.at == m.at) baseErrors then Just (key m) else Nothing) members)
      extraAccessors = A.concatMap (\m ->
        if m.accessor /= "" && Set.member (key m) conflicted && not (A.any (\d -> d.code == 2300 && d.at == m.at) baseErrors)
        then [duplicate m.at m.name] else []) members
  in baseErrors <> extraAccessors <> A.concatMap reserved members <> merged
  where
  reserved m
    | m.isStatic && m.name == "prototype" && m.access /= "private-id" =
        (if m.method && m.accessor == "" then [duplicate m.at m.name] else []) <>
          [diagnostic m.at 2699 ("Static property 'prototype' conflicts with built-in property 'Function.prototype' of constructor function '" <> cls.name <> "'.")]
    | otherwise = []
  fixed m
    -- Constructor declarations have their own overload set. A property
    -- named "constructor" may coexist with that set.
    | Shape.isConstructor m = Nothing
    | Just _ <- m.keyExpr = Nothing
    | not (inferred m.indexKey) = Nothing
    | TQuery _ _ _ <- m.computed = case resolve defs m.computed of
        q@(TUnique _ _) -> Just (m { computed = q })
        TEnumMember _ _ { literal: Just raw } _ -> Just (m { name = unquote raw })
        TLiteral raw TString -> Just (m { name = unquote raw })
        TLiteral raw TNumber -> Just (m { name = unquote raw })
        _ -> Nothing
    | otherwise = Just m
  -- Type inference has now filled in unannotated class properties. Compare
  -- them with the interface contribution retained during prebinding.
  merged = case Map.lookup cls.name defs of
    Just (AliasBody _ old _ _ true) ->
      let field m = { at: m.at, numeric: m.numeric, name: m.name, optional: m.optional, ty: m.ty
                    , kind: case m.computed of
                        q@(TQuery _ _ _) -> if m.method then ComputedMethod q else ComputedKey m.readonly q
                        _ | m.access /= "public" -> Shape.instanceMember cls.name m.readonly m
                          | m.method -> MethodKey
                          | otherwise -> NamedKey }
          instanceMembers = A.filter (\m -> not m.isStatic && inferred m.indexKey && not (Shape.isConstructor m)) cls.members
      in mergedFieldErrors defs old (TObject (map field instanceMembers))
    _ -> []
  key m = (if m.access == "private-id" then "private-id:" else if m.isStatic then "static:" else "instance:") <> memberKey m.name m.computed
  conflict old member
    | old.isStatic /= member.isStatic =
        let problem at = diagnostic at 2804 ("Duplicate identifier '" <> member.name <> "'. Static and instance elements cannot share the same private name.")
        in [problem old.at, problem member.at]
    | (old.accessor == "get" && member.accessor == "set") || (old.accessor == "set" && member.accessor == "get") =
        let rank access = if access == "public" then 2 else if access == "protected" then 1 else 0
            getter = if old.accessor == "get" then old else member
            setter = if old.accessor == "set" then old else member
            issue at = diagnostic at 2808 "A get accessor must be at least as accessible as the setter"
        in if rank getter.access < rank setter.access then [issue old.at, issue member.at] else []
    -- Getter/setter pairs were handled above. A second accessor
    -- or an ordinary method sharing their name is a symbol conflict.
    | old.method && member.method && old.accessor == "" && member.accessor == "" =
        let problem pos = diagnostic pos 2393 "Duplicate function implementation."
        in if cls.ambient || Shape.signatureOnly member then []
           else if Shape.signatureOnly old then
             -- The first declaration in an overloaded group has no body.
             -- A second implementation invalidates the entire group.
             let group = A.filter (Shape.sameMethod old) cls.members
             in case A.filter (not <<< Shape.signatureOnly) group of
               bodies | Just second <- A.index bodies 1, second.at == member.at -> map (problem <<< _.at) group
               _ -> []
           else [problem old.at, problem member.at]
    | (old.accessor /= "" && not member.method) || (not old.method && member.accessor /= "") =
        memberConflict defs false (old { ty = Shape.propertyType old }) (member { ty = Shape.propertyType member })
    | old.method || member.method = [duplicate old.at old.name, duplicate member.at member.name]
    | old.parameter >= 0 || member.parameter >= 0 =
        let revise d = if old.parameter >= 0 && member.parameter >= 0 && d.code == 2717 then
                diagnostic member.at 2403 ("Subsequent variable declarations must have the same type.  Variable '" <>
                  member.name <> "' must be of type '" <> describeType old.ty <> "', but here has type '" <> describeType member.ty <> "'.")
              else d
            modifier at = diagnostic at 2687 ("All declarations of '" <> old.name <> "' must have identical modifiers.")
            modifiers = if old.access /= member.access || old.readonly /= member.readonly then [modifier old.at, modifier member.at] else []
        in modifiers <> map revise (memberConflict defs false old member)
    | otherwise = memberConflict defs false old member

declarations :: Definitions -> Array Field -> Array { key :: String, field :: Field }
declarations defs = A.mapMaybe declare
  where
  declare raw =
    let f = resolveField (resolve defs) raw
    in case f.kind of
      AccessorKey a | TUnique _ _ <- a.key ->
        Just { key: memberKey f.name a.key, field: f { kind = AccessorKey (a { key = TInfer }), name = "[" <> f.name <> "]" } }
      ComputedKey ro q@(TUnique _ _) ->
        let kind = case raw.kind of
              ComputedMethod _ -> MethodKey
              _ -> if ro then ReadonlyKey else NamedKey
        in Just { key: memberKey f.name q, field: f { kind = kind, name = fieldLabel f } }
      _ | isNamed f -> Just { key: memberKey f.name TInfer, field: f }
      _ -> Nothing

namedFieldErrors :: Definitions -> Array Field -> Array Diagnostic
namedFieldErrors defs fields
  | A.length fields < 2 = []
  | otherwise = duplicates _.key (\a b -> fieldConflict defs false a.field b.field) (declarations defs fields)

-- Separate interface declarations may repeat a property if its type and
-- modifiers agree. A method and a property cannot share the same name.
mergedFieldErrors :: Definitions -> Type -> Type -> Array Diagnostic
mergedFieldErrors defs previous current =
  let named ty = case ty of
        TObject fs -> declarations defs fs
        TIntersection parts -> A.concatMap named parts
        _ -> []
      before = named previous
      check { key, field } = case A.find (\item -> key == item.key) before of
        Just { field: old } | old.at < field.at -> fieldConflict defs true old field
        Just { field: old } | field.at < old.at -> fieldConflict defs true field old
        _ -> []
  in A.concatMap check (named current)

fieldConflict :: Definitions -> Boolean -> Field -> Field -> Array Diagnostic
fieldConflict defs merged old field =
  let extraPair f = case f.kind of
        AccessorKey a | not merged && a.otherAt >= 0 -> [duplicate a.otherAt f.name]
        _ -> []
      base = case old.kind, field.kind of
        _, _ | merged && (isPublic old /= isPublic field || isReadonly old /= isReadonly field) ->
          let issue at = diagnostic at 2687 ("All declarations of '" <> old.name <> "' must have identical modifiers.")
          in [issue old.at, issue field.at]
        MethodKey, MethodKey ->
          if old.optional == field.optional then []
          else [diagnostic field.at 2386 "Overload signatures must all be optional or required."]
        MethodKey, _ -> [duplicate old.at old.name, duplicate field.at field.name]
        _, MethodKey -> [duplicate old.at old.name, duplicate field.at field.name]
        _, _ -> memberConflict defs merged old field
  in if A.any (\d -> d.code == 2300) base then base <> extraPair old <> extraPair field else base

memberConflict :: forall r. Definitions -> Boolean ->
  { at :: Int, name :: String, ty :: Type, optional :: Boolean | r } ->
  { at :: Int, name :: String, ty :: Type, optional :: Boolean | r } -> Array Diagnostic
memberConflict defs merged old field =
  let duplicateName = if merged then [] else [duplicate old.at old.name, duplicate field.at field.name]
      modifier pos = diagnostic pos 2687 ("All declarations of '" <> old.name <> "' must have identical modifiers.")
      modifiers = if old.optional == field.optional then [] else [modifier old.at, modifier field.at]
      before = optional old.optional old.ty
      after = optional field.optional field.ty
      changed = if sameDeclarationType defs before after then []
                else [diagnostic field.at 2717 ("Subsequent property declarations must have the same type.  Property '" <>
                  field.name <> "' must be of type '" <> describeType before <> "', but here has type '" <> describeType after <> "'.")]
  in duplicateName <> modifiers <> changed

sameDeclarationType :: Definitions -> Type -> Type -> Boolean
sameDeclarationType defs old ty = inferred old || inferred ty || identical defs 0 [] old ty

-- Reopened interfaces can add defaults or new defaulted parameters.
-- Names are part of declaration identity (unlike signature identity).
mergeParameters :: Definitions -> Array TypeParam -> Array TypeParam -> { params :: Array TypeParam, valid :: Boolean }
mergeParameters defs left right =
  let inner = parameters defs left
      compatible t u = inferred t || inferred u || identical inner 0 [] t u
      pair p q = p.name == q.name && compatible p.constraint q.constraint && compatible p.defaultType q.defaultType
      merge p q =
        let constrained = if inferred p.constraint then
              p { constraint = q.constraint, constraintAt = q.constraintAt } else p
        in if inferred p.defaultType then
             constrained { defaultType = q.defaultType, defaultAt = q.defaultAt } else constrained
      common = A.zipWith merge left right
      extra = A.drop (A.length common) (if A.length left > A.length right then left else right)
      valid = A.all identity (A.zipWith pair left right) && A.all (not <<< inferred <<< _.defaultType) extra
  in { params: common <> extra, valid }

variableTypeErrors :: Definitions -> Int -> String -> Type -> Type -> Array Diagnostic
variableTypeErrors defs at name old ty
  | sameDeclarationType defs old ty = []
  | otherwise =
      [ diagnostic at 2403 ("Subsequent variable declarations must have the same type.  Variable '" <>
          name <> "' must be of type '" <> describeType old <> "', but here has type '" <> describeType ty <> "'.") ]

-- Identity is stricter than mutual assignability. For example, 'any' can
-- be assigned to a number in either direction but cannot redeclare one.
-- Compare recursive declarations coinductively. The same query may
-- occur at several source positions, so identify it by symbol and path.
-- A type alias can be recursive on the opposite side of a query.
data Reference = AliasRef Int String | QueryRef String (Array String)

derive instance eqReference :: Eq Reference

type Pair = { left :: Reference, right :: Reference, arguments :: Array Boolean }

-- A type query and its instantiation share the same definitions on
-- both sides of a redeclaration. Identical references can be compared
-- before expanding a constructor and all of its inherited members.
-- Ignore token offsets, but preserve qualified names, argument order
-- and unique symbol identity. A miss still needs structural comparison.
sameReference :: Type -> Type -> Boolean
sameReference left right = case left, right of
  TQuery _ x px, TQuery _ y py -> x == y && px == py
  TNamed _ x xs, TNamed _ y ys -> x == y && args xs ys
  TInstantiation x xs, TInstantiation y ys -> sameReference x y && args xs ys
  TUnique i x, TUnique j y -> i == j && x == y
  TString, TString -> true
  TNumber, TNumber -> true
  TBigInt, TBigInt -> true
  TBoolean, TBoolean -> true
  TUnknown, TUnknown -> true
  TAny, TAny -> true
  TNever, TNever -> true
  _, _ -> false
  where
  args xs ys = A.length xs == A.length ys && A.all identity (A.zipWith (\x y -> sameReference x.ty y.ty) xs ys)

canonicalName :: Definitions -> String -> String
canonicalName defs n
  | CU.take 8 n == "#global#" =
      let bare = CU.drop 8 n
      in case Map.lookup bare defs of
        Just (AliasBody _ _ _ level _) | level < 0 -> bare
        _ -> n
  | otherwise = n

identical :: Definitions -> Int -> Array Pair -> Type -> Type -> Boolean
identical defs depth seen left right
  | depth > 64 = false
  | sameTypeRef left right = true
  | otherwise = case left, right of
      TInstantiation _ _, TInstantiation _ _ ->
        sameReference left right || compareParts seen
      TNamed _ lhs xs, TNamed _ rhs ys ->
        -- A recursive edge can keep growing both arguments (e.g.
        -- Node<T[]>). Track which slots agree at each pair of nominal
        -- references. A permutation can reveal a later mismatch, while
        -- differing unused parameters do not change structural identity.
        let clhs = canonicalName defs lhs
            crhs = canonicalName defs rhs
            sameArg a b = identical defs (depth + 1) seen a.ty b.ty
            arguments = A.zipWith sameArg xs ys
            pair = { left: AliasRef 0 clhs, right: AliasRef 0 crhs, arguments }
            same = clhs == crhs && A.length xs == A.length ys && A.all identity arguments
        in same || A.elem pair seen || compareParts (A.cons pair seen)
      TQuery _ x px, TQuery _ y py ->
        x == y && px == py || revisit (QueryRef x px) (QueryRef y py)
      TQuery _ x px, TNamed _ _ _ -> revisit (QueryRef x px) (AliasRef 0 (render right))
      TNamed _ _ _, TQuery _ y py -> revisit (AliasRef 0 (render left)) (QueryRef y py)
      _, _ -> compareParts seen
  where
  revisit x y =
    let pair = { left: x, right: y, arguments: [] }
    in A.elem pair seen || compareParts (A.cons pair seen)

  compareParts path =
    let same = identical defs (depth + 1) path
        -- Tuple labels do not affect identity. Optional slots include
        -- undefined in their read types but retain their arity flag.
        slotValue (TSlot _ _ _ true item) = item
        slotValue t = slotType t
        element x y = optionalSlot x == optionalSlot y && restSlot x == restSlot y &&
          same (slotValue x) (slotValue y)
        subset xs ys = A.all (\x -> A.any (same x) ys) xs
        members xs ys = subset xs ys && subset ys xs
        -- Public fields compare structurally. A private or protected
        -- field must also come from the same declaration. An override
        -- retains its protected owner but has its own declaration site.
        origin f g = case f.kind, g.kind of
          ClassProperty x a _, ClassProperty y b _ ->
            a == b && (a == "public" || x == y && f.at == g.at)
          ClassProperty _ a _, _ -> a == "public"
          _, ClassProperty _ b _ -> b == "public"
          _, _ -> true
        -- Member order is insignificant except within an overload list.
        field xs ys i f =
          let prior = A.length (A.filter (sameField f) (A.take i xs))
          in case A.index (A.filter (sameField f) ys) prior of
            Just g -> origin f g && f.optional == g.optional && isReadonly f == isReadonly g &&
              same (optional f.optional f.ty) (optional g.optional g.ty)
            _ -> false
    in case normalized defs left, normalized defs right of
      TTuple a xs, TTuple b ys -> a.readonly == b.readonly && A.length xs == A.length ys && A.all identity (A.zipWith element xs ys)
      x@(TLiteral _ TNumber), y@(TLiteral _ TNumber) -> sameType x y
      TReadonlyArray x, TReadonlyArray y -> same x y
      TArray x, TArray y -> same x y
      TPredicate _ n i a x, TPredicate _ m j b y ->
        a == b && (n == "this") == (m == "this") && i == j && same x y
      TKeyOf x, TKeyOf y -> same x y
      TIndexed _ x k, TIndexed _ y l -> same x y && same k l
      TUnion xs, TUnion ys -> members xs ys
      TIntersection xs, TIntersection ys -> members xs ys
      TObject xs, TObject ys -> A.length xs == A.length ys && A.all identity (A.mapWithIndex (field xs ys) xs)
      TFunction xs ps a, TFunction ys qs b ->
        -- Instantiate both sets of bound parameters with the same fresh
        -- names, so renaming keeps identity and swapping arguments breaks it.
        let fresh = A.zipWith (\x y -> typeParam (-1) ("#type" <> show x.at <> "." <> show y.at)) xs ys
            args = map (\arg -> TNamed (-1) arg.name []) fresh
            lhs = substitute (instantiate xs args)
            rhs = substitute (instantiate ys args)
            inner = identical (parameters defs fresh) (depth + 1) path
            slot p q = inferred p == inferred q && inner (lhs p) (rhs q)
            bounds x y = slot x.constraint y.constraint && slot x.defaultType y.defaultType
            param p q = p.optional == q.optional && p.rest == q.rest &&
              inner (lhs (optional p.optional p.ty)) (rhs (optional q.optional q.ty))
        in A.length xs == A.length ys && A.length ps == A.length qs &&
           A.all identity (A.zipWith bounds xs ys) && A.all identity (A.zipWith param ps qs) && inner (lhs a) (rhs b)
      TEnumMember a ka la ba, TEnumMember b kb lb bb ->
        let canon d name
              | d >= 8 = name
              | otherwise = case Map.lookup name defs of
                  Just (AliasBody [] (TNamed _ target []) _ _ _) | target /= name -> canon (d + 1) target
                  _ -> name
        in ka == kb && canon 0 a == canon 0 b && la == lb && same ba bb
      x, y -> render x == render y

normalized :: Definitions -> Type -> Type
normalized defs = go 0
  where
  go d ty
    | d >= 16 = ty
    | otherwise = case ty of
        TNamed _ "ReadonlyArray" [_] | not (Map.member "ReadonlyArray" defs) -> ty
        _ -> case resolve defs ty of
          TObject [{ kind: CallKey, ty: fn }] -> fn
          TObject [{ kind: MergedCallKey _, ty: fn }] -> fn
          TIntersection ts ->
            let parts t@(TQuery _ _ _) = case resolve defs t of
                  TIntersection xs -> xs
                  _ -> [t]
                parts t = [t]
                flat = map (go (d + 1)) (A.concatMap parts ts)
                -- A concrete string pattern either contains the literal or
                -- excludes it. In a union the wider pattern absorbs the literal.
                restrict literal other =
                  let pattern = resolve defs other
                  in if not (Template.closedPattern pattern) then TIntersection flat
                     else if indexAccepts pattern literal then literal else TNever
            in case flat of
              _ | Just head <- A.head flat, A.all (\t -> render t == render head) flat -> head
              [literal@(TLiteral _ TString), other] -> restrict literal other
              [other, literal@(TLiteral _ TString)] -> restrict literal other
              _ -> TIntersection flat
          TUnion ts ->
            let parts = map (\t -> case resolve defs t of
                  inter@(TIntersection _) -> go (d + 1) inter
                  other -> other) ts
                contains text = A.any (\t -> render t == text) parts
                primitive t = case t of
                  TLiteral _ base -> not (contains (render base))
                  _ -> true
                -- Keep the reference at a recursive edge. Eagerly expanding
                -- both sides of an optional field would discard the query pair
                -- before the next comparison can recognize it.
                retain original expanded = case expanded of
                  TObject _ -> original
                  TFunction _ _ _ -> original
                  TArray _ -> original
                  TReadonlyArray _ -> original
                  TTuple _ _ -> original
                  _ -> expanded
                retained = A.zipWith retain ts parts
                bools = if contains "true" && contains "false"
                        then A.cons TBoolean (A.filter (\t -> case t of
                          TLiteral _ TBoolean -> false
                          _ -> true) retained)
                        else retained
            in if contains "any" then TAny
               else if contains "unknown" then TUnknown
               else union (stringAlternatives identity (A.filter primitive bools))
          t -> t

forInErrors :: Definitions -> Int -> Type -> Array Diagnostic
forInErrors defs at ty =
  let parts = case resolve defs ty of
        TUnion ts -> ts
        t -> [t]
      add ts t = case resolve defs t of
        TNull -> ts
        TUndefined -> ts
        TNever -> ts
        _ -> A.snoc ts t
      values = foldl add [] parts
      valid t = case resolve defs t of
        TAny -> true
        TInfer -> true
        TNonPrimitive -> true
        TIndexed _ _ _ -> true
        TObject _ -> true
        TArray _ -> true
        TReadonlyArray _ -> true
        TTuple _ _ -> true
        TFunction _ _ _ -> true
        TMapped _ -> true
        TIntersection _ -> true
        TNamed _ _ _ -> true
        _ -> false
  in if not (A.null values) && A.all valid values then []
     else [diagnostic at 2407 ("The right-hand side of a 'for...in' statement must be of type 'any', an object type or a type parameter, but here has type '" <> describeType (union values) <> "'.")]
