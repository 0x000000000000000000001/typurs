module Typurs.Check.ClassShape
  ( constructor, reference, instanceType, baseType, classValue, constructSignature, superParameters ) where

import Prelude
import Data.Array as A
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Typurs.Check.Relation (fieldsOf)
import Typurs.Check.Types (Definitions, sameField, isConstruct, instantiate, substitute)
import Typurs.Syntax (FieldKind(..), ClassDecl, ClassMember, Field, Param, Type(..))

constructor :: ClassDecl -> Maybe ClassMember
constructor cls = A.find (\m -> not m.isStatic && m.method && m.name == "constructor") cls.members

reference :: ClassDecl -> Type
reference cls = TNamed cls.at cls.name (map (\p -> { at: p.at, ty: TNamed p.at p.name [] }) cls.params)

-- A class contributes an instance type and a constructor value. Member
-- lookup favors declared overrides. The checker validates them separately.
members :: ClassDecl -> Boolean -> Array Field -> Array Field
members cls static inherited =
  let own = A.mapMaybe field cls.members
      field m
        | m.isStatic /= static || (not static && m.name == "constructor") = Nothing
        | otherwise = Just {at: m.at, numeric: m.numeric, kind: if m.method then MethodKey else NamedKey, name: m.name, ty: m.ty, optional: m.optional}
      keep f = not (isConstruct f) && isNothing (A.find (sameField f) own)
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

classValue :: ClassDecl -> Type -> Type
classValue cls parentValue =
  let inherited = case parentValue of
        TObject fs -> fs
        _ -> []
      params = case constructor cls of
        Just { ty: TFunction _ ps _ } -> ps
        _ -> superParameters cls parentValue
      signature = TFunction cls.params params (reference cls)
      construct = {at: cls.at, numeric: false, kind: ClassKey, name: "", optional: false, ty: signature}
  in TObject (A.cons construct (members cls true inherited))
