module Typurs.Check.Classes (checkClass, construct) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Set as Set
import Typurs.Check.Initialization as Init
import Data.Maybe (Maybe(..), fromMaybe)
import Data.String (Pattern(..), joinWith, split)
import Typurs.Check.Bindings (ambientErrors, classMemberErrors)
import Typurs.Check.Calls (call)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Collection as Collection
import Typurs.Check.Heritage (extendsErrors, implementsErrors)
import Typurs.Check.Relation (Use(..), assignable, assignableMember, fieldsOf)
import Typurs.Check.Scope (Context, Scope, Typed, bind, defineClass, parentValue)
import Typurs.Check.Validation (KeyContext(..), computedKeyErrors, typeErrors, indexSignatureErrors)
import Typurs.Check.Types
import Typurs.Syntax (Field, FieldKind(..), TypeArg, ClassDecl, ClassMember, Diagnostic, Expr(..), Stmt(..), Type(..))

type Evaluate = Context -> Use -> Int -> Type -> Expr -> Typed

construct :: Context -> (Type -> Expr -> Typed) -> Int -> Type -> Array TypeArg -> Array Expr -> Typed
construct env arg at value types args =
  let defs = env.defs
      actual = resolve defs value
      accessible info = info.access == "public" || info.owner == env.className ||
        (info.access == "protected" && A.elem info.owner env.protectedOwners)
      denied info =
        let name = fromMaybe info.owner (A.last (split (Pattern "#") info.owner))
        in [diagnostic at (if info.access == "private" then 2673 else 2674)
             ("Constructor of class '" <> name <> "' is " <> info.access <> " and only accessible within the class declaration.")]
      restricted = case actual of
        TObject fs -> case A.find isClassKey fs of
          Just {kind: ClassConstructor info} | not (accessible info) -> denied info
          Just {kind: AbstractClass info _} | not (accessible info) -> denied info
          Just {kind: AbstractClass _ _} -> [diagnostic at 2511 "Cannot create an instance of an abstract class."]
          _ -> []
        _ -> []
  in case Shape.constructSignature actual of
    Just signature ->
      let checked = call defs arg at (Collection.signature defs arg types args signature) types args
      in if A.null restricted then checked else checked { errors = restricted }
    Nothing ->
      let fallback = call defs arg at (if isAny actual then actual else TInfer) types args
          issues = case value of
            _ | isAny actual -> []
            TFunction _ _ _ -> [diagnostic at 7009 "'new' expression, whose target lacks a construct signature, implicitly has an 'any' type."]
            _ -> [diagnostic (at + 1) 2351 ("This expression is not constructable.\n  Type '" <> describeType value <> "' has no construct signatures.")]
      in fallback { errors = issues <> fallback.errors }

-- Field initializers precede method inference. A method can therefore use
-- fields declared later, including fields without type annotations.
checkClass :: Evaluate -> Context -> ClassDecl -> Scope
checkClass check env cls =
  let base = parentValue env cls
      defs = parameters env.defs cls.params
      privateNames = Shape.privateNames cls <> env.privateNames
      protectedOwners = Shape.protectedOwners base
      self = Shape.reference cls
      nullBase = case cls.parent of
        TNamed _ "null" _ -> true
        _ -> false
      memberDefs current static =
        if static then foldl (\table p -> Map.insert p.name StaticParameter table) current.defs cls.params
        else parameters current.defs cls.params
      context current decl m =
        let receiver = if m.isStatic then Shape.classValue decl base else self
            super = if nullBase then TNull else if m.isStatic then base else Shape.baseType cls base
            ctorFn = if Shape.isConstructor m then current.fn + 1 else -1
            superCall = if ctorFn < 0 || inferred cls.parent || nullBase then super else TFunction [] (Shape.superParameters decl base) TVoid
            receiverEnv = bind (current { defs = memberDefs current m.isStatic, className = cls.name, protectedOwners = protectedOwners, privateNames = privateNames, constructorFn = ctorFn, superCall = superCall }) m.at "this" "this" receiver true
        in bind receiverEnv m.at "super" "super" super true
      ctor = Shape.constructor cls
      body = case ctor of
        Just {value: Arrow _ _ _ _ _ stmts} -> stmts
        _ -> []
      analysis = Init.analyze defs cls ctor body
      field updated m =
        let keyContext
              | not m.method = ClassField
              | cls.ambient = AmbientMethod
              | m.abstract = MethodOverload
              | otherwise = Method
            keyErrors = computedKeyErrors defs keyContext m.computed
            annotation = keyErrors <> typeErrors (memberDefs env m.isStatic) m.ty
            implicit = inferred m.ty
            uninitialized = case m.value of
              Missing _ -> true
              _ -> false
            assigned = not (Set.member m.at analysis.pending)
            issues = if assigned then [] else [diagnostic m.at 2564 ("Property '" <> m.name <> "' has no initializer and is not definitely assigned in the constructor.")]
            signatures = if m.abstract && m.name /= "constructor" && m.accessor == "" then ambientErrors m.at m.name m.ty else []
        in if m.method then { item: m, errors: if cls.ambient || m.abstract then annotation <> signatures else keyErrors }
           else if uninitialized then
             let ty = if implicit then inferProperty ctor m.name body else m.ty
                 missing = if inferred ty && inferred m.indexKey && not (cls.ambient && (m.access == "private" || m.access == "private-id")) then [diagnostic m.at 7008 ("Member '" <> m.name <> "' implicitly has an 'any' type.")] else []
             in { item: m { ty = ty }, errors: annotation <> issues <> missing }
           else
             let local = case updated of
                   Just current -> context (defineClass env current true) current m
                   Nothing -> context env cls m
                 checked = check local Assignment m.at m.ty m.value
             in { item: m { ty = if not implicit then m.ty else if m.readonly then checked.ty else widen checked.ty }, errors: annotation <> checked.errors }
      fields = Init.inferFields cls analysis field
      typed = cls { members = map _.item fields }
      scope = defineClass env typed true
      -- Accessors share a type when only one side has an annotation.
      -- Two explicit annotations may legitimately differ.
      counterpart kind m = A.find (\s -> s.accessor == kind && s.name == m.name && s.isStatic == m.isStatic
          && (s.access == "private-id") == (m.access == "private-id")) typed.members
      getterBody m = case m.accessor, m.value of
        "get", Arrow at names ps TInfer spec getterStatements -> case counterpart "set" m of
          Just { ty: TFunction _ [p] _ } | not (inferred p.ty) ->
            Arrow at names ps p.ty (spec { at = at }) getterStatements
          _ -> m.value
        _, _ -> m.value
      contextual m = case m.accessor, m.ty of
        "set", TFunction _ [p] _ | inferred p.ty ->
          case counterpart "get" m of
            Just getter -> case (evaluate getter TInfer).ty of
              TFunction _ _ result -> TFunction [] [p { ty = result }] TVoid
              _ -> TInfer
            Nothing -> TInfer
        _, _ -> TInfer
      evaluate m target = check (context scope typed m) Assignment m.at target (getterBody m)
      method m = if m.method && not cls.ambient && not m.abstract then
          let target = contextual m
              checked = evaluate m target
              implicit = case m.accessor, m.ty of
                "set", TFunction _ [p] _ | inferred p.ty && inferred target ->
                  [diagnostic m.at 7032 ("Property '" <> m.name <> "' implicitly has type 'any', because its set accessor lacks a parameter type annotation.")]
                _, _ -> []
          in { item: m { ty = checked.ty }, errors: checked.errors <> implicit <> accessorErrors m }
        else { item: m, errors: accessorErrors m }
      methods = map method typed.members
      final = cls { members = map _.item methods }
      derived = final { parent = Shape.baseType cls base }
      validate = contract (env { defs = defs }) derived
      inherited = fromMaybe [] (fieldsOf defs derived.parent)
      statics = fromMaybe [] (fieldsOf defs base)
      instanceErrors = (if inferred cls.parent then [] else validate true derived.parent) <>
                       A.concatMap (validate false) cls.implements
      staticErrors = if A.any (\d -> d.code == 2415 || d.code == 2416) instanceErrors then []
                     else staticContract defs final base
      indices table static parents =
        let index f = case f.kind of
              IndexKey _ _ -> true
              _ -> false
        in if A.any index parents || A.any (\m -> m.isStatic == static && not (inferred m.indexKey)) final.members then
             let own = Shape.members final static []
                 shadowed f = A.any (sameField f) own
                 extra = map (\f -> { owner: 0, field: f }) (A.filter (not <<< shadowed) parents)
             in indexSignatureErrors table final.at own extra
           else []
      indexErrors = indices defs false inherited <> indices env.defs true statics
      errors = classMemberErrors defs final <> extendsErrors env cls <> instanceErrors <> staticErrors <>
               inheritedErrors defs derived base <> overrideErrors defs derived inherited analysis.pending <> indexErrors <>
               A.concatMap _.errors fields <> A.concatMap _.errors methods <> analysis.errors
  in { errors, env: defineClass env final true }

-- Only the immediate superclass supplies inherited obligations. A subclass
-- may implement some now and pass the rest to a further subclass if abstract.
inheritedErrors :: Definitions -> ClassDecl -> Type -> Array Diagnostic
inheritedErrors defs cls base =
  let implemented name = A.any (\m -> not m.isStatic && inferred m.indexKey && m.name == name) cls.members
      remaining = if cls.abstract then [] else A.filter (not <<< implemented) (Shape.abstractNames base)
      source = case cls.parent of
        TNamed at name args -> render (TNamed at (fromMaybe name (A.last (split (Pattern "#") name))) args)
        _ -> render cls.parent
      missing code message = [diagnostic cls.at code ("Non-abstract class '" <> cls.name <> "' " <> message)]
      requiredErrors = case remaining of
        [] -> []
        [name] -> missing 2515 ("does not implement inherited abstract member " <> name <> " from class '" <> source <> "'.")
        names ->
          let count = A.length names
              detail = joinWith ", " (map (\s -> "'" <> s <> "'") (A.take 4 names))
              rest = if count > 4 then " and " <> show (count - 4) <> " more" else ""
          in missing (if count > 4 then 2655 else 2654)
              ("is missing implementations for the following members of '" <> source <> "': " <> detail <> rest <> ".")
      checkOverride m
        | not m.override = Nothing
        | inferred cls.parent = Just (diagnostic m.at 4112 ("This member cannot have an 'override' modifier because its containing class '" <> cls.name <> "' does not extend another class."))
        | not (inferred m.indexKey) = Nothing
        | Just fields <- fieldsOf defs (if m.isStatic then base else cls.parent), Nothing <- fieldNamed m.name fields =
            Just (diagnostic m.at 4113 ("This member cannot have an 'override' modifier because it is not declared in the base class '" <> source <> "'."))
        | otherwise = Nothing
  in requiredErrors <> A.mapMaybe checkOverride cls.members

accessorErrors :: ClassMember -> Array Diagnostic
accessorErrors member
  | member.accessor == "" = []
  | otherwise = case member.ty of
      TFunction names ps ret
        | not (A.null names) -> problem 1094 "An accessor cannot have type parameters."
        | member.accessor == "get" && not (A.null ps) -> problem 1054 "A 'get' accessor cannot have parameters."
        | member.accessor == "get" -> case member.value of
            Arrow _ _ _ _ _ body | not (A.any exits body) -> problem 2378 "A 'get' accessor must return a value."
            _ -> []
        | not (inferred ret) -> problem 1095 "A 'set' accessor cannot have a return type annotation."
        | otherwise -> case ps of
            [p] | p.optional -> [diagnostic (p.at + 1) 1051 "A 'set' accessor cannot have an optional parameter."]
            [p] | p.rest -> [diagnostic p.at 1053 "A 'set' accessor cannot have rest parameter."]
            [_] -> case member.value of
              Arrow _ _ _ _ _ body -> A.concatMap returned body
              _ -> []
            _ -> problem 1049 "A 'set' accessor must have exactly one parameter."
      _ -> []
  where
  problem code message = [diagnostic member.at code message]
  exits = case _ of
    Return _ _ -> true
    Throw _ -> true
    stmt -> A.any exits (nested stmt)
  returned = case _ of
    Return _ (Missing _) -> []
    Return at _ -> [diagnostic at 2408 "Setters cannot return a value."]
    stmt -> A.concatMap returned (nested stmt)
  -- A nested function or class owns its own return statements.
  nested = case _ of
    Block body -> body
    If _ yes no -> yes <> no
    Loop _ _ _ body -> body
    ForEach _ _ _ _ _ _ body -> body
    Switch _ clauses -> A.concatMap _.body clauses
    Labelled _ _ stmt -> [stmt]
    Try body handler cleanup -> body <> fromMaybe [] (map _.body handler) <> cleanup
    _ -> []

-- Repeating a private name creates a distinct member, even if the types
-- agree. Protected members can be widened to public by a derived class.
inaccessible :: Boolean -> ClassMember -> Field -> Boolean
inaccessible derived member expected = case expected.kind of
  ClassProperty _ "private" _ -> true
  ClassProperty _ "protected" _ -> not derived || member.access == "private"
  _ -> member.access /= "public"

propertyType :: ClassMember -> Type
propertyType m = case m.accessor, m.ty of
  "get", TFunction _ _ result -> result
  "set", TFunction _ [p] _ -> p.ty
  _, _ -> m.ty

staticContract :: Definitions -> ClassDecl -> Type -> Array Diagnostic
staticContract defs cls base = case base of
  _ | TNamed _ "null" _ <- cls.parent,
      Just (AliasBody _ merged _ _ true) <- Map.lookup cls.name defs,
      hasBase merged ->
    [diagnostic cls.at 2417 ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'null'.")]
  TObject fs ->
    let incompatible m = m.isStatic && inferred m.indexKey && m.access /= "private-id" && case fieldNamed m.name fs of
          Just f -> inaccessible true m f || not (assignableMember defs (propertyType m) f)
          _ -> false
    in if A.any incompatible cls.members then
        [diagnostic cls.at 2417 ("Class static side 'typeof " <> cls.name <> "' incorrectly extends base class static side 'typeof " <> describeType cls.parent <> "'.")]
       else []
  _ -> []

  where
  -- Merging an interface with its own heritage adds a second base to
  -- the class. A class extending null cannot inherit that static side.
  hasBase (TIntersection parts) = A.any hasBase parts
  hasBase (TNamed _ _ _) = true
  hasBase _ = false

-- Structural compatibility alone cannot detect an instance field hiding
-- a prototype method, or an uninitialized field erasing its parent's value.
overrideErrors :: Definitions -> ClassDecl -> Array Field -> Set.Set Int -> Array Diagnostic
overrideErrors defs cls inherited pending
  | inferred cls.parent = []
  | otherwise = A.mapMaybe check cls.members
  where
  parent = describeType cls.parent
  check m
    | m.isStatic || m.access == "private" || m.access == "private-id" || not (inferred m.indexKey) || Shape.isConstructor m = Nothing
    | otherwise = case fieldNamed m.name inherited of
        Just f ->
          let issue code text = Just (diagnostic m.at code text)
              kind code from to = issue code ("Class '" <> parent <> "' defines instance member " <> from <>
                " '" <> m.name <> "', but extended class '" <> cls.name <> "' defines it as instance member " <> to <> ".")
              replace code from to = issue code ("'" <> m.name <> "' is defined as " <> from <> " in class '" <>
                parent <> "', but is overridden here in '" <> cls.name <> "' as an " <> to <> ".")
              accessor = m.accessor /= ""
              method = m.method && not accessor
              unassigned = m.definite || m.optional || assignable defs TUndefined m.ty || Set.member m.at pending
          in case f.kind of
            ClassProperty _ "private" _ -> Nothing
            ClassProperty _ _ info
              | not info.method && method -> kind 2425 "property" "function"
              | info.accessor && method -> kind 2426 "accessor" "function"
              | info.method && not info.accessor && accessor -> kind 2423 "function" "accessor"
              | info.abstract -> Nothing
              | info.accessor && not m.method -> replace 2610 "an accessor" "instance property"
              | not info.method && accessor -> replace 2611 "a property" "accessor"
              | not info.method && not m.method && not cls.ambient && not m.abstract && not m.declared &&
                unassigned, Missing _ <- m.value ->
                issue 2612 ("Property '" <> m.name <> "' will overwrite the base property in '" <> parent <>
                  "'. If this is intentional, add an initializer. Otherwise, add a 'declare' modifier or remove the redundant declaration.")
            MethodKey | accessor -> kind 2423 "function" "accessor"
            _ -> Nothing
        _ -> Nothing

contract :: Context -> ClassDecl -> Boolean -> Type -> Array Diagnostic
contract env cls atBase target =
  let defs = env.defs
      inherited = fromMaybe [] (fieldsOf defs cls.parent)
      requiredFields = fromMaybe [] (fieldsOf defs target)
      verify acc expected =
        case A.find (\m -> not m.isStatic && m.access /= "private-id" && not (privateField expected) &&
            (case expected.kind of
               IndexKey _ key -> not (inferred m.indexKey) && render key == render m.indexKey
               ComputedKey _ key -> sameType (resolve defs m.computed) (resolve defs key)
               _ -> inferred m.indexKey && isNamed expected && m.name == expected.name)) cls.members of
          Just member
            | atBase && not (inferred member.indexKey) && not (assignable defs member.ty expected.ty) ->
                acc { inaccessible = true }
            | not (assignableMember defs (propertyType member) expected) || (member.optional && not expected.optional) ->
                let issue = diagnostic member.at 2416 ("Property '" <> member.name <> "' in type '" <> cls.name <> "' is not assignable to the same property in base type '" <> describeType target <> "'.")
                in acc { errors = A.snoc acc.errors issue }
            | inaccessible atBase member expected -> acc { inaccessible = true }
          Nothing | not expected.optional ->
             case A.find (sameField expected) inherited of
               Just f | assignableMember defs f.ty expected -> acc
               _ -> acc { missing = true }
          _ -> acc
      callable = case resolve defs target of
        TFunction _ _ _ -> true
        _ -> false
      issues = foldl verify { missing: callable, inaccessible: false, errors: [] } requiredFields
      missing = if issues.inaccessible && atBase && A.null issues.errors then
          [diagnostic cls.at 2415 ("Class '" <> cls.name <> "' incorrectly extends base class '" <> describeType target <> "'.")]
        else if (issues.missing || issues.inaccessible) && not atBase then
          [diagnostic cls.at 2420 ("Class '" <> cls.name <> "' incorrectly implements interface '" <> describeType target <> "'.")]
        else []
      invalid = if atBase then [] else implementsErrors env target
  in if A.null invalid then missing <> issues.errors else invalid

inferProperty :: Maybe ClassMember -> String -> Array Stmt -> Type
inferProperty ctor name body =
  let params = case ctor of
        Just {ty: TFunction _ ps _} -> ps
        _ -> []
      source = case _ of
        Expression (Binary _ "=" (Member _ (Identifier _ "this") key) value) | key == name ->
          case value of
            Literal _ _ ty -> Just ty
            Identifier _ n -> map _.ty (A.find (\p -> p.name == n) params)
            _ -> Just TAny
        _ -> Nothing
  in case A.mapMaybe source body of
    [] -> TInfer
    ts -> union ts
