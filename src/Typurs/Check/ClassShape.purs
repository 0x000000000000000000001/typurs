module Typurs.Check.ClassShape
  ( constructor, reference, abstractNames, protectedOwners, members, PrivateName, privateNames, instanceType, baseType, classValue, constructSignature, superParameters ) where

import Prelude
import Data.Array as A
import Data.String (joinWith)
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Typurs.Check.Relation (fieldsOf)
import Typurs.Check.Types (Definitions, fieldNamed, privateField, sameField, inferred, isConstruct, instantiate, substitute)
import Typurs.Syntax (FieldKind(..), ClassDecl, ClassMember, ConstructorAccess, Field, Param, Type(..))

constructor :: ClassDecl -> Maybe ClassMember
constructor cls = A.find (\m -> not m.isStatic && m.method && m.name == "constructor") cls.members

reference :: ClassDecl -> Type
reference cls = TNamed cls.at cls.name (map (\p -> { at: p.at, ty: TNamed p.at p.name [] }) cls.params)

-- Lexical lookup is independent of the receiver. A nested class can
-- use an enclosing class's names until it declares the same identifier.
type PrivateName = { owner :: String, name :: String, method :: Boolean, getter :: Boolean, readonly :: Boolean }

privateNames :: ClassDecl -> Array PrivateName
privateNames cls = A.mapMaybe entry cls.members
  where
  entry m
    | m.access /= "private-id" = Nothing
    | otherwise =
        let getter = m.accessor == "get" && not (A.any (\s ->
              s.access == m.access && s.name == m.name && s.accessor == "set") cls.members)
        in Just { owner: cls.name, name: m.name, method: m.method && m.accessor == "", getter, readonly: m.readonly }

-- A class contributes an instance type and a constructor value. Member
-- lookup favors declared overrides. The checker validates them separately.
members :: ClassDecl -> Boolean -> Array Field -> Array Field
members cls static inherited =
  let own = A.mapMaybe field cls.members
      field m
        | m.isStatic /= static || (not static && m.name == "constructor") = Nothing
        | m.accessor == "set" && has "get" m = Nothing
        | otherwise =
            let readonly = m.readonly || (m.accessor == "get" && not (has "set" m))
                -- A protected override still descends from the original
                -- declaration when comparing the subclass structurally.
                origin = if m.access /= "protected" then cls.name else case fieldNamed m.name inherited of
                  Just {kind: ClassProperty owner "protected" _} -> owner
                  _ -> cls.name
                kind
                  | not (inferred m.indexKey) = IndexKey m.readonly m.indexKey
                  | TQuery _ _ _ <- m.computed = ComputedKey readonly m.computed
                  | m.access /= "public" || readonly = ClassProperty origin m.access readonly
                  | m.method && m.accessor == "" = MethodKey
                  | otherwise = NamedKey
                name = case m.computed of
                  TQuery _ root path -> joinWith "." (A.cons root path)
                  _ -> m.name
                ty = case m.accessor, m.ty of
                  "get", TFunction _ _ result -> result
                  "set", TFunction _ [param] _ -> param.ty
                  _, _ -> m.ty
            in Just {at: m.at, numeric: m.numeric, kind, name, ty, optional: m.optional}
      has accessor key = A.any (\m -> m.name == key.name && (m.access == "private-id") == (key.access == "private-id") && m.isStatic == static && m.accessor == accessor) cls.members
      keep f = not (isConstruct f) && not (static && privateField f) && isNothing (A.find (sameField f) own)
  in own <> A.filter keep inherited

-- A value alias of a class has no corresponding type declaration. Its
-- constructor's result identifies the instance type to inherit.
baseType :: ClassDecl -> Type -> Type
baseType cls value = case cls.parent, constructSignature value of
  TNamed at _ args, Just (TFunction _ _ (TNamed _ name _)) -> TNamed at name args
  _, _ -> cls.parent

instanceType :: Definitions -> ClassDecl -> Type -> Type
instanceType defs cls base = TObject (members cls false (fromMaybe [] (fieldsOf defs (baseType cls base))))

constructSignature :: Type -> Maybe Type
constructSignature (TObject fs) = map _.ty (A.find isConstruct fs)
constructSignature _ = Nothing

superParameters :: ClassDecl -> Type -> Array Param
superParameters cls parentValue = case constructSignature parentValue, cls.parent of
  Just (TFunction names ps _), TNamed _ _ args ->
    let table = instantiate names (map _.ty args)
    in map (\p -> p { ty = substitute table p.ty }) ps
  _, _ -> []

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
protectedOwners parent = case constructorAccess parent of
  Just info -> info.protectedOwners
  Nothing -> []

classValue :: ClassDecl -> Type -> Type
classValue cls parentValue =
  let inherited = case parentValue of
        TObject fs -> fs
        _ -> []
      params = case constructor cls of
        Just { ty: TFunction _ ps _ } -> ps
        _ -> superParameters cls parentValue
      signature = TFunction cls.params params (reference cls)
      concrete name = A.any (\m -> not m.isStatic && not m.abstract && inferred m.indexKey && m.name == name) cls.members
      pending = A.filter (not <<< concrete) (abstractNames parentValue)
      own = map _.name (A.filter _.abstract cls.members)
      visibility = case constructor cls of
        Just m ->
          let owners = protectedOwners parentValue
          in { owner: cls.name, access: m.access
             , protectedOwners: if m.access == "protected" then A.cons cls.name owners else owners }
        _ -> fromMaybe {owner: cls.name, access: "public", protectedOwners: []} (constructorAccess parentValue)
      kind
        | cls.abstract = AbstractClass visibility (A.nub (pending <> own))
        | visibility.access /= "public" || not (A.null visibility.protectedOwners) = ClassConstructor visibility
        | otherwise = ClassKey
      construct = {at: cls.at, numeric: false, kind, name: "", optional: false, ty: signature}
  in TObject (A.cons construct (members cls true inherited))
