module Typurs.Check.ClassShape
  ( constructor, isConstructor, propertyType, signatureOnly, sameMethod, surfaceMembers, instanceMember, reference, receiverSite, abstractNames, protectedOwners, members, membersWithOwn, membersWithPrepared, collectProtectedNames, rebindInheritedFields, extractStaticInherited, dynamicFields, PrivateName, privateNames, instanceType, instanceTypeWithOwn, instanceTypeWithInherited, instanceTypeWithPrepared, baseType, classValue, classValueWithPrepared, baseConstructor, constructorType, mixinSignature, constructSignature, constructSignatures, superParameters ) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.Set as Set
import Data.String (joinWith)
import Data.String.CodeUnits as CU
import Typurs.Check.Async as Async
import Typurs.Check.Relation (assignable, fieldsOf)
import Typurs.Check.Types (Definitions, apparent, resolve, resolveField, fieldNamed, fieldSet, hasField, privateField, sameField, sameType, inferred, isNamed, isConstruct, instantiate, substitute)
import Typurs.Syntax (FieldKind(..), ClassDecl, ClassMember, ConstructorAccess, Expr(..), Field, Param, Stmt(..), Type(..))

constructor :: ClassDecl -> Maybe ClassMember
constructor cls = case A.find (\m -> isConstructor m && not (signatureOnly m)) cls.members of
  Just m -> Just m
  Nothing -> A.find isConstructor cls.members

propertyType :: ClassMember -> Type
propertyType m = case m.accessor, m.ty of
  "get", TFunction _ _ result -> result
  "set", TFunction _ [p] _ -> p.ty
  _, _ -> m.ty

signatureOnly :: ClassMember -> Boolean
signatureOnly m = case m.value of
  Missing _ -> m.method && m.accessor == ""
  _ -> false

sameMethod :: ClassMember -> ClassMember -> Boolean
sameMethod a b = a.method && b.method && a.accessor == "" && b.accessor == "" &&
  a.isStatic == b.isStatic && a.constructor == b.constructor && a.name == b.name && (a.access == "private-id") == (b.access == "private-id")

-- An implementation has a body to check, but contributes no additional
-- callable signature when the method has explicit overloads.
surfaceMembers :: ClassDecl -> Array ClassMember
surfaceMembers cls =
  let implementation m = case m.value of
        Missing _ -> false
        _ -> m.method && m.accessor == ""
      -- Runtime expressions have no statically nameable member in the
      -- instance type or in a declaration file.
      dynamic m = not (isNothing m.keyExpr)
      named = if A.any dynamic cls.members then A.filter (not <<< dynamic) cls.members else cls.members
  in if A.any implementation named then
       let methodKey m =
             (if m.isStatic then "S" else "I")
               <> (if m.constructor then "C" else "M")
               <> (if m.access == "private-id" then "#" else "")
               <> m.name
           sigKeys = foldl (\acc m -> if signatureOnly m then Set.insert (methodKey m) acc else acc) Set.empty named
           visible m = not (implementation m) || not (Set.member (methodKey m) sigKeys)
       in if Set.isEmpty sigKeys then named else A.filter visible named
     else named

isConstructor :: ClassMember -> Boolean
isConstructor m = m.constructor && not m.isStatic

-- Class fields are initialized on each instance. Methods and accessors
-- live on the prototype and remain available through super.
instanceMember :: String -> Boolean -> ClassMember -> FieldKind
instanceMember owner readonly m = ClassProperty owner m.access
  { declaredBy: owner, readonly, method: m.method, bivariant: m.bivariant, accessor: m.accessor /= "", abstract: m.abstract, isStatic: m.isStatic, write: TInfer, writeAccess: m.access }

-- Synthetic type site for the implicit polymorphic class receiver.
-- Keep it distinct from class instances constructed inside the method.
receiverSite :: Int
receiverSite = -4

reference :: ClassDecl -> Type
reference cls = referenceAt cls.at cls

referenceAt :: Int -> ClassDecl -> Type
referenceAt at cls = TNamed at cls.name (map (\p -> { at: p.at, ty: TNamed p.at p.name [] }) cls.params)

-- Lexical lookup is independent of the receiver. A nested class can
-- use an enclosing class's names until it declares the same identifier.
type PrivateName = { owner :: String, name :: String, method :: Boolean, getter :: Boolean, setter :: Boolean, readonly :: Boolean }

privateNames :: ClassDecl -> Array PrivateName
privateNames cls = A.mapMaybe entry cls.members
  where
  entry m
    | m.access /= "private-id" = Nothing
    | otherwise =
        let paired kind = A.any (\s -> s.access == m.access && s.name == m.name && s.accessor == kind) cls.members
            getter = m.accessor == "get" && not (paired "set")
            setter = m.accessor == "set" && not (paired "get")
        in Just { owner: cls.name, name: m.name, method: m.method && m.accessor == "", getter, setter, readonly: m.readonly }

-- A forward reference can see literal initializers and methods without
-- value returns before their declaring class is checked. Mutable members
-- widen their literals, while readonly properties retain the exact type.
provisionalType :: ClassMember -> Type
provisionalType m = case m.ty, m.value of
  TInfer, Literal _ raw base | not m.method -> case base of
    TNull -> TNull
    -- An enclosing binding can shadow the identifier undefined.
    TUndefined -> TInfer
    _ -> if m.readonly then TLiteral raw base else base
  TFunction names ps TInfer, Arrow _ _ _ _ spec body
    | m.method && not spec.generator && not (A.any returns body) ->
        TFunction names ps (if spec.async then Async.promise TVoid else TVoid)
  _, _ -> m.ty
  where
  returns = case _ of
    Return _ (Missing _) -> false
    Return _ _ -> true
    Block nested -> A.any returns nested
    If _ yes no -> A.any returns yes || A.any returns no
    Loop _ _ _ nested -> A.any returns nested
    ForEach _ _ _ _ _ _ nested -> A.any returns nested
    Switch _ clauses -> A.any (A.any returns <<< _.body) clauses
    Labelled _ _ stmt -> returns stmt
    Try b h c -> A.any returns b || A.any returns c || fromMaybe false (map (A.any returns <<< _.body) h)
    _ -> false

collectProtectedNames :: Array Field -> Set.Set String
collectProtectedNames inherited =
  let hasProtected = A.any (\f -> case f.kind of
        ClassProperty _ "protected" _ -> true
        _ -> false) inherited
  in if not hasProtected then Set.empty
     else foldl (\acc f -> case f.kind of
       ClassProperty _ "protected" _ -> Set.insert f.name acc
       _ -> acc) Set.empty inherited

rebindInheritedFields :: ClassDecl -> Array Field -> Array Field
rebindInheritedFields cls inherited
  | A.null inherited = []
  | otherwise =
      let instanceMethod f = case f.kind of
            MethodKey -> true
            ComputedMethod _ -> true
            ClassProperty _ _ info -> info.method
            _ -> false
          needsRebind = case _ of
            TFunction _ _ (TNamed site _ _) -> site == receiverSite
            TIntersection parts -> A.any needsRebind parts
            _ -> false
          rebindReturn = case _ of
            TFunction names ps (TNamed site _ _) | site == receiverSite ->
              TFunction names ps (referenceAt receiverSite cls)
            TIntersection parts -> TIntersection (map rebindReturn parts)
            other -> other
      in if not (A.any (\f -> instanceMethod f && needsRebind f.ty) inherited) then inherited
         else map (\f -> if instanceMethod f && needsRebind f.ty then f { ty = rebindReturn f.ty } else f) inherited

extractStaticInherited :: Type -> Array Field
extractStaticInherited parentValue =
  let namedStatic f = case f.kind of
        CallKey -> false
        MergedCallKey _ -> false
        IndexKey _ _ -> false
        _ -> not (f.at == -2 && isNamed f && f.name == "prototype")
  in case parentValue of
    TAny -> dynamicFields
    TObject fs -> A.filter namedStatic fs
    _ -> []

-- A class contributes an instance type and a constructor value. Member
-- lookup favors declared overrides. The checker validates them separately.
members :: ClassDecl -> Boolean -> Array Field -> Array Field
members cls static inherited = (membersWithOwn cls static inherited).all

membersWithOwn :: ClassDecl -> Boolean -> Array Field -> { own :: Array Field, all :: Array Field }
membersWithOwn cls static inherited =
  membersWithPrepared cls (surfaceMembers cls) static (collectProtectedNames inherited) inherited

membersWithPrepared :: ClassDecl -> Array ClassMember -> Boolean -> Set.Set String -> Array Field -> { own :: Array Field, all :: Array Field }
membersWithPrepared cls surface static protectedNames inherited =
  let hasAccessors = A.any (\m -> m.isStatic == static && m.accessor /= "") cls.members
      accessorKey m = (if m.access == "private-id" then "#" else "") <> m.name
      getters =
        if not hasAccessors then Set.empty
        else foldl (\acc m -> if m.isStatic == static && m.accessor == "get" then Set.insert (accessorKey m) acc else acc) Set.empty cls.members
      setters =
        if not hasAccessors then Map.empty
        else foldl (\acc m -> if m.isStatic == static && m.accessor == "set" && not (Map.member (accessorKey m) acc) then Map.insert (accessorKey m) m acc else acc) Map.empty cls.members
      hasGet m = hasAccessors && Set.member (accessorKey m) getters
      hasSet m = hasAccessors && Map.member (accessorKey m) setters
      findSetter m = if hasAccessors then Map.lookup (accessorKey m) setters else Nothing
      own = A.mapMaybe field surface
      field m
        | m.isStatic /= static || isConstructor m = Nothing
        | m.accessor == "set" && hasGet m = Nothing
        | otherwise =
            let readonly = m.readonly || (m.accessor == "get" && not (hasSet m))
                -- A protected override (including one widened to public) still
                -- descends from the original declaration when comparing the
                -- subclass structurally against its base class.
                protectedOrigin =
                  if m.access == "private" || Set.isEmpty protectedNames || not (Set.member m.name protectedNames) then Nothing
                  else case fieldNamed m.name inherited of
                    Just {kind: ClassProperty owner "protected" _} -> Just owner
                    _ -> Nothing
                origin = fromMaybe cls.name protectedOrigin
                kind
                  | not (inferred m.indexKey) = IndexKey m.readonly m.indexKey
                  | TQuery _ _ _ <- m.computed = ComputedKey readonly m.computed
                  | m.access == "public" && m.method && m.accessor == "" && isNothing protectedOrigin = MethodKey
                  | otherwise = case instanceMember cls.name readonly m of
                      ClassProperty _ visibility info | m.accessor == "get"
                        , Just setter <- findSetter m ->
                        let writeTy = case setter.ty of
                              TFunction _ [arg] _ -> arg.ty
                              _ -> info.write
                        in ClassProperty origin visibility (info { write = writeTy, writeAccess = setter.access })
                      ClassProperty _ visibility info -> ClassProperty origin visibility info
                      member -> member
                name = case m.computed of
                  TQuery _ root path -> joinWith "." (A.cons root path)
                  _ -> m.name
                -- Keep a concrete class reference for structural checks,
                -- marked just like the result of an inferred return this.
                ty = case m.accessor, m.ty of
                  "get", TFunction _ _ (TNamed _ "this" []) | not static -> referenceAt receiverSite cls
                  "get", TFunction _ _ result -> result
                  _, TFunction names ps (TNamed _ "this" []) | not static -> TFunction names ps (referenceAt receiverSite cls)
                  "set", TFunction _ [param] _ -> param.ty
                  _, _ -> provisionalType m
            in Just {at: m.at, numeric: m.numeric, kind, name, ty, optional: m.optional}
      -- A constructor owns its prototype. Inheriting the base field
      -- hides the instance type synthesized by fieldNamed, including
      -- when a built-in or imported class supplied that field explicitly.
      all = if A.null inherited then own else
        let declared = fieldSet own (A.length inherited)
            keep f = not (isConstruct f)
              && not (static && (privateField f || f.name == "prototype" && isNamed f))
              && not (hasField declared f)
        in own <> A.filter keep inherited
  in { own, all }

-- A value alias of a class has no corresponding type declaration. Its
-- constructor's result identifies the instance type to inherit.
baseType :: ClassDecl -> Type -> Type
baseType cls value = case cls.parent, constructSignature value of
  TNamed at _ args, Just (TFunction names _ result) ->
    case substitute (instantiate names (map _.ty args)) result of
      TNamed _ name actual -> TNamed at name actual
      ty -> ty
  _, _ -> cls.parent

-- An explicitly dynamic base permits arbitrary string keys while
-- preserving the declarations the subclass actually provides. Static
-- index signatures belong to this constructor alone.
dynamicFields :: Array Field
dynamicFields = [{at: -1, numeric: false, kind: IndexKey false TString, name: "key", optional: false, ty: TAny}]

instanceType :: Definitions -> ClassDecl -> Type -> Type
instanceType defs cls base = (instanceTypeWithOwn defs cls base).ty

instanceTypeWithOwn :: Definitions -> ClassDecl -> Type -> { ty :: Type, own :: Array Field }
instanceTypeWithOwn defs cls base =
  let parent = baseType cls base
      -- A member key refers to the declaration scope. A parameter with
      -- the same name must not change the key seen through this.
      inherited = case base of
        TAny -> dynamicFields
        _ -> fromMaybe [] (fieldsOf defs parent)
  in instanceTypeWithInherited defs cls parent inherited

instanceTypeWithInherited :: Definitions -> ClassDecl -> Type -> Array Field -> { ty :: Type, own :: Array Field }
instanceTypeWithInherited defs cls parent inherited =
  let rebound = rebindInheritedFields cls inherited
  in instanceTypeWithPrepared defs cls (surfaceMembers cls) parent (collectProtectedNames rebound) rebound

instanceTypeWithPrepared :: Definitions -> ClassDecl -> Array ClassMember -> Type -> Set.Set String -> Array Field -> { ty :: Type, own :: Array Field }
instanceTypeWithPrepared defs cls surface parent protectedNames reboundInherited =
  let res = membersWithPrepared cls surface false protectedNames reboundInherited
      named f = case f.kind of
        ComputedKey _ (TQuery _ _ _) -> true
        _ -> false
      shape = TObject (if A.any named res.all then map (resolveField (resolve defs)) res.all else res.all)
      ty = case parent of
        TArray _ -> TIntersection [parent, shape]
        TNamed _ "Function" [] | TNamed (-2) "Function" [] <- resolve defs parent -> TIntersection [parent, shape]
        _ -> shape
  in { ty, own: res.own }

-- A mixin contributes its instance type to each ordinary construct
-- signature. Preserve the latter's argument list and access restrictions.
mixinSignature :: Definitions -> Type -> Boolean
mixinSignature defs (TFunction [] [p] _) | p.rest && not p.optional = case resolve defs p.ty of
  TAny -> true
  TArray TAny -> true
  TReadonlyArray TAny -> true
  _ -> false
mixinSignature _ _ = false

-- An instance cannot satisfy two declarations of a private property
-- with different origins. Inherited copies of the same declaration
-- still describe one compatible property.
mixedResult :: Definitions -> Array Type -> Type
mixedResult defs parts =
  let membersOf = A.concat (A.mapMaybe (fieldsOf defs) parts)
      incompatible field = case field.kind of
        ClassProperty owner "private" _ ->
          let other f = sameField field f && case f.kind of
                ClassProperty original "private" _ -> original /= owner
                _ -> true
          in A.any other membersOf
        _ -> false
  in if A.any incompatible membersOf then TNever else TIntersection parts

constructorType :: Definitions -> Type -> Type
constructorType defs value = case apparent defs value of
  resolved@(TIntersection ts) ->
    let group depth t
          | depth >= 64 = []
          | otherwise = case apparent defs t of
              TIntersection parts -> A.concatMap (group (depth + 1)) parts
              TObject fields -> fields
              _ -> []
        split = A.partition isConstruct (A.concatMap (group 0) ts)
        -- Identical overloads contribute just the first declaration,
        -- including its constructor visibility.
        sameParam p q = p.rest == q.rest && p.optional == q.optional && sameType p.ty q.ty
        identical a b = case a.ty, b.ty of
          TFunction [] ps x, TFunction [] qs y ->
            A.length ps == A.length qs && A.all identity (A.zipWith sameParam ps qs)
              && sameType (resolve defs x) (resolve defs y) && assignable defs x y && assignable defs y x
          _, _ -> false
        unique = A.nubByEq identical split.yes
        signatures = A.partition (mixinSignature defs <<< _.ty) unique
        combine primary mixins = case primary.ty of
          TFunction ns ps result ->
            let returns f = case f.ty of
                  TFunction _ _ ty -> Just ty
                  _ -> Nothing
            in primary { ty = TFunction ns ps (mixedResult defs (A.snoc (A.mapMaybe returns mixins) result)) }
          _ -> primary
        constructors = case signatures.no, A.uncons signatures.yes of
          _, Nothing -> unique
          [], Just {head, tail} | A.null tail -> [head]
          [], Just {head, tail} -> [combine head tail]
          ordinary, Just _ -> map (\f -> combine f signatures.yes) ordinary
        -- Multiple inheritance paths often reach the same static member.
        -- Copying every occurrence into each derived constructor would
        -- multiply inherited aliases at every level of a diamond.
        duplicate a b = a.at == b.at && a.optional == b.optional && sameField a b && sameType a.ty b.ty
    in if A.null constructors then resolved else TObject (constructors <> A.nubByEq duplicate split.no)
  other -> other

-- Class heritage supplies a type argument list once, before a super
-- call chooses an overload by its value arguments. If no signature
-- matches, leave the original in place for the arity diagnostic.
baseConstructor :: Definitions -> ClassDecl -> Type -> Type
baseConstructor defs cls value = case constructorType defs value, cls.parent of
  resolved@(TObject fs), TNamed _ _ args ->
    let count = A.length args
        applicable f = case f.ty of
          TFunction ps _ _ -> count <= A.length ps && A.all (not <<< inferred <<< _.defaultType) (A.drop count ps)
          _ -> false
    in if A.any (\f -> isConstruct f && not (applicable f)) fs && A.any (\f -> isConstruct f && applicable f) fs
       then TObject (A.filter (\f -> not (isConstruct f) || applicable f) fs)
       else resolved
  resolved, _ -> resolved

flattenConstruct :: Type -> Array Type
flattenConstruct = case _ of
  TIntersection parts -> A.concatMap flattenConstruct parts
  other -> [other]

constructSignature :: Type -> Maybe Type
constructSignature (TObject fs) = A.head (constructSignatures (TObject fs))
constructSignature _ = Nothing

constructSignatures :: Type -> Array Type
constructSignatures (TObject fs) = A.concatMap (flattenConstruct <<< _.ty) (A.filter isConstruct fs)
constructSignatures _ = []

-- A derived class without a constructor inherits every construct
-- signature. Instantiate the parent before substituting the child result.
superParameters :: ClassDecl -> Type -> Array (Array Param)
superParameters cls parentValue =
  let apply t = case t, cls.parent of
        TFunction names ps _, TNamed _ _ args ->
          let count = A.length args
              valid = A.null names || (count <= A.length names && A.all (not <<< inferred <<< _.defaultType) (A.drop count names))
          in if not valid then Nothing
             else let table = instantiate names (map _.ty args)
                  in Just (map (\p -> p { ty = substitute table p.ty }) ps)
        _, _ -> Just []
  in case constructSignatures parentValue of
    [] -> [[]]
    signatures -> A.mapMaybe apply signatures

abstractNames :: Type -> Array String
abstractNames (TObject fields) = case A.find isConstruct fields of
  Just { kind: AbstractClass _ pending } -> pending
  _ -> []
abstractNames _ = []

constructorAccess :: Type -> Maybe ConstructorAccess
constructorAccess (TObject fields) = case A.find isConstruct fields of
  Just { kind: ClassConstructor info } -> Just info
  Just { kind: AbstractClass info _ } -> Just info
  _ -> Nothing
constructorAccess _ = Nothing

protectedOwners :: Type -> Array String
protectedOwners (TIntersection parts) = A.nub (A.concatMap protectedOwners parts)
protectedOwners parent = case constructorAccess parent of
  Just info -> info.protectedOwners
  Nothing -> []

classValue :: ClassDecl -> Type -> Type
classValue cls parentValue =
  let inherited = extractStaticInherited parentValue
  in classValueWithPrepared cls (surfaceMembers cls) parentValue (collectProtectedNames inherited) inherited

classValueWithPrepared :: ClassDecl -> Array ClassMember -> Type -> Set.Set String -> Array Field -> Type
classValueWithPrepared cls surface parentValue staticProtected inherited =
  -- A subclass inherits static members and can forward construction.
  -- Calling its base as a function does not make the subclass callable.
  let parameters m = case m.ty of
        TFunction _ ps _ | isConstructor m -> Just ps
        _ -> Nothing
      signatures = case A.mapMaybe parameters surface of
        [] -> superParameters cls parentValue
        ownParams -> ownParams
      visibility = case constructor cls of
        Just m ->
          let owners = protectedOwners parentValue
          in { owner: cls.name, access: m.access
             , protectedOwners: if m.access == "protected" then A.cons cls.name owners else owners }
        _ -> fromMaybe {owner: cls.name, access: "public", protectedOwners: []} (constructorAccess parentValue)
      kind
        | cls.abstract =
            let concrete name = A.any (\m -> not m.isStatic && not m.abstract && inferred m.indexKey && m.name == name) cls.members
                pending = A.filter (not <<< concrete) (abstractNames parentValue)
                own = map _.name (A.filter _.abstract cls.members)
            in AbstractClass visibility (A.nub (pending <> own))
        | visibility.access /= "public" || not (A.null visibility.protectedOwners) = ClassConstructor visibility
        | otherwise = ClassKey
      instanceTy = reference cls
      construct ps = {at: cls.at, numeric: false, kind, name: "", optional: false, ty: TFunction cls.params ps instanceTy}
      statics = (membersWithPrepared cls surface true staticProtected inherited).all
      hasProto = A.any (\f -> isNamed f && f.name == "prototype") statics
      protoField =
        if cls.name == "" || CU.take 6 cls.name == "#class" || hasProto || not (A.null cls.params) then []
        else [{ at: -2, numeric: false, kind: NamedKey, name: "prototype", optional: false, ty: instanceTy }]
  in TObject (map construct signatures <> protoField <> statics)
