module Typurs.Check.Bindings
  ( variableTypeErrors, ambientErrors, valueConflict, forInErrors, functionScoped
  , classMemberErrors, propertyErrors, namedFieldErrors, mergedFieldErrors, fixedField, fieldLabel, mergeParameters, sameDeclarationType ) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Types
import Typurs.Syntax (ClassDecl, Field, FieldKind(..), Property, Diagnostic, Type(..), TypeParam, typeParam)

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

propertyErrors :: Array Property -> Array Diagnostic
propertyErrors props
  | A.length props < 2 = []
  | otherwise = duplicates key conflict (A.filter fixed props)
  where
  fixed p = case p.computed of
    TInfer -> true
    TUnique _ _ -> true
    TLiteral _ _ -> true
    _ -> false
  key p = memberKey p.name p.computed
  label p = case p.computed of
    TUnique _ _ -> "[" <> p.name <> "]"
    _ -> p.name
  conflict old p
    | not old.method && not p.method = [diagnostic p.at 1117 "An object literal cannot have multiple properties with the same name."]
    | otherwise =
        let mixed = old.method /= p.method
            issue = if mixed then [diagnostic p.at 1119 "An object literal cannot have property and accessor with the same name."] else []
            prior = case p.computed of
              TUnique _ _ | not mixed -> []
              _ -> [duplicate old.at (label old)]
        in prior <> issue <> [duplicate p.at (label p)]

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
classMemberErrors defs cls = duplicates key conflict (A.mapMaybe fixed cls.members) <> merged
  where
  fixed m
    | not (inferred m.indexKey) = Nothing
    | TQuery _ _ _ <- m.computed = case resolve defs m.computed of
        q@(TUnique _ _) -> Just (m { computed = q })
        TEnumMember _ _ raw _ -> Just (m { name = unquote raw })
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
          instanceMembers = A.filter (\m -> not m.isStatic && inferred m.indexKey && m.name /= "constructor") cls.members
      in mergedFieldErrors defs old (TObject (map field instanceMembers))
    _ -> []
  key m = (if m.access == "private-id" then "private-id:" else if m.isStatic then "static:" else "instance:") <> memberKey m.name m.computed
  conflict old member
    | old.isStatic /= member.isStatic =
        let problem at = diagnostic at 2804 ("Duplicate identifier '" <> member.name <> "'. Static and instance elements cannot share the same private name.")
        in [problem old.at, problem member.at]
    | old.accessor /= "" && member.accessor /= "" && member.accessor /= old.accessor =
        let rank access = if access == "public" then 2 else if access == "protected" then 1 else 0
            getter = if old.accessor == "get" then old else member
            setter = if old.accessor == "set" then old else member
            issue at = diagnostic at 2808 "A get accessor must be at least as accessible as the setter"
        in if rank getter.access < rank setter.access then [issue old.at, issue member.at] else []
    | old.method && member.method =
        let problem pos = if member.name == "constructor" && not member.isStatic
              then diagnostic pos 2392 "Multiple constructor implementations are not allowed."
              else diagnostic pos 2393 "Duplicate function implementation."
        in if cls.ambient || old.abstract && member.abstract then [] else [problem old.at, problem member.at]
    | old.method || member.method = [duplicate old.at old.name, duplicate member.at member.name]
    | otherwise = memberConflict defs false old member

declarations :: Definitions -> Array Field -> Array { key :: String, field :: Field }
declarations defs = A.mapMaybe declare
  where
  declare raw =
    let f = resolveField (resolve defs) raw
    in case f.kind of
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
fieldConflict defs merged old field = case old.kind, field.kind of
  _, _ | merged && (isPublic old /= isPublic field || isReadonly old /= isReadonly field) ->
    let issue at = diagnostic at 2687 ("All declarations of '" <> old.name <> "' must have identical modifiers.")
    in [issue old.at, issue field.at]
  MethodKey, MethodKey ->
    if old.optional == field.optional then []
    else [diagnostic field.at 2386 "Overload signatures must all be optional or required."]
  MethodKey, _ -> [duplicate old.at old.name, duplicate field.at field.name]
  _, MethodKey -> [duplicate old.at old.name, duplicate field.at field.name]
  _, _ -> memberConflict defs merged old field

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

identical :: Definitions -> Int -> Array Pair -> Type -> Type -> Boolean
identical defs depth seen left right
  | depth > 64 = false
  | otherwise = case left, right of
      TNamed x lhs xs, TNamed y rhs ys ->
        -- A recursive edge can keep growing both arguments (e.g.
        -- Node<T[]>). Track which slots agree at each pair of source
        -- references. A permutation can reveal a later mismatch, while
        -- differing unused parameters do not change structural identity.
        let sameArg a b = identical defs (depth + 1) seen a.ty b.ty
            arguments = A.zipWith sameArg xs ys
            pair = { left: AliasRef x lhs, right: AliasRef y rhs, arguments }
            same = lhs == rhs && A.length xs == A.length ys && A.all identity arguments
        in same || A.elem pair seen || compareParts (A.cons pair seen)
      TQuery _ x px, TQuery _ y py ->
        x == y && px == py || revisit (QueryRef x px) (QueryRef y py)
      TQuery _ x px, TNamed at _ _ -> revisit (QueryRef x px) (AliasRef at (render right))
      TNamed at _ _, TQuery _ y py -> revisit (AliasRef at (render left)) (QueryRef y py)
      _, _ -> compareParts seen
  where
  revisit x y =
    let pair = { left: x, right: y, arguments: [] }
    in A.elem pair seen || compareParts (A.cons pair seen)

  compareParts path =
    let same = identical defs (depth + 1) path
        subset xs ys = A.all (\x -> A.any (same x) ys) xs
        members xs ys = subset xs ys && subset ys xs
        -- Member order is insignificant except within an overload list.
        field xs ys i f =
          let prior = A.length (A.filter (sameField f) (A.take i xs))
          in case A.index (A.filter (sameField f) ys) prior of
            Just g -> f.optional == g.optional && same (optional f.optional f.ty) (optional g.optional g.ty)
            _ -> false
    in case normalized defs left, normalized defs right of
      TTuple a xs, TTuple b ys -> a == b && A.length xs == A.length ys && A.all identity (A.zipWith same xs ys)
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
      x, y -> render x == render y

normalized :: Definitions -> Type -> Type
normalized defs ty = case ty of
  TNamed _ "ReadonlyArray" [_] | not (Map.member "ReadonlyArray" defs) -> ty
  _ -> case resolve defs ty of
    TObject [{ kind: CallKey, ty: fn }] -> fn
    TIntersection ts -> case A.head ts of
      Just head | A.all (\t -> render t == render head) ts -> head
      _ -> TIntersection ts
    TUnion ts ->
      let parts = map (resolve defs) ts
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
         else union (A.filter primitive bools)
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
        TFunction _ _ _ -> true
        TIntersection _ -> true
        TNamed _ _ _ -> true
        _ -> false
  in if not (A.null values) && A.all valid values then []
     else [diagnostic at 2407 ("The right-hand side of a 'for...in' statement must be of type 'any', an object type or a type parameter, but here has type '" <> describeType (union values) <> "'.")]
