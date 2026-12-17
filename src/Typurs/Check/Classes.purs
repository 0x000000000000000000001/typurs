module Typurs.Check.Classes (checkClass, classExpression, construct, accessorErrors) where

import Prelude hiding (bind)
import Data.Array as A
import Data.Foldable (foldl)
import Data.Map as Map
import Data.Set as Set
import Typurs.Check.Initialization as Init
import Typurs.Check.FieldWrites as Writes
import Data.Maybe (Maybe(..), fromMaybe, isNothing)
import Data.String (Pattern(..), joinWith, split)
import Typurs.Check.AccessorCycles as AccessorCycles
import Typurs.Check.Bindings (ambientErrors, classMemberErrors)
import Typurs.Check.Calls (call, callWith, sharedSignatures)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.ClassOverloads as Overloads
import Typurs.Check.Defaults as Defaults
import Typurs.Check.Collection as Collection
import Typurs.Check.Library as Library
import Typurs.Check.Heritage (extendsErrors, implementsErrors)
import Typurs.Check.Relation (Use(..), assignable, assignableMember, fieldsOf)
import Typurs.Check.Scope (Context, Scope, Typed, bind, classArguments, defineClass, parentValue)
import Typurs.Check.Validation (KeyContext(..), computedKeyErrors, typeErrors, indexSignatureErrors)
import Typurs.Check.Types
import Typurs.Syntax (Field, FieldKind(..), TypeArg, ClassDecl, ClassMember, Diagnostic, Expr(..), Stmt(..), Type(..))

type Evaluate = Context -> Use -> Int -> Type -> Expr -> Typed

construct :: Context -> (Type -> Expr -> Typed) -> Int -> Type -> Type -> Array TypeArg -> Array Expr -> Typed
construct env arg at expected value types args =
  let defs = env.defs
      actual = Shape.constructorType defs value
      accessible info = info.access == "public" || info.owner == env.className ||
        (info.access == "protected" && A.elem info.owner env.protectedOwners)
      denied info =
        let name = fromMaybe info.owner (A.last (split (Pattern "#") info.owner))
        in [diagnostic at (if info.access == "private" then 2673 else 2674)
             ("Constructor of class '" <> name <> "' is " <> info.access <> " and only accessible within the class declaration.")]
      blocked f = case f.kind of
        ClassConstructor info -> not (accessible info)
        _ -> abstractConstructor f
      blockedIssues actualType = case actualType of
        TObject fs -> case A.find blocked fs of
          Just {kind: ClassConstructor info} | not (accessible info) -> denied info
          Just {kind: AbstractClass info _} | not (accessible info) -> denied info
          Just f | abstractConstructor f -> [diagnostic at 2511 "Cannot create an instance of an abstract class."]
          _ -> []
        _ -> []
      typesOf owner = Shape.constructorType defs owner
      restricted = case actual of
        TUnion parts -> A.take 1 (A.concatMap (blockedIssues <<< typesOf) parts)
        other -> blockedIssues other
      available = case actual of
        TUnion parts -> case sharedSignatures defs (map (Shape.constructSignatures <<< typesOf) parts) of
          Just fn -> [fn]
          Nothing -> []
        _ -> Shape.constructSignatures actual
  in case available of
    signatures | not (A.null signatures) ->
      let signature = case signatures of
            [one] -> one
            _ -> TIntersection signatures
          checked = callWith TInfer expected defs arg at (Collection.signature defs arg types args (receiverType value signature)) types args
      in if A.null restricted then checked else checked { errors = restricted }
    _ ->
      let fallback = call defs arg at (if isAny actual then actual else TInfer) types args
          issues = case value of
            _ | isAny actual -> []
            TFunction _ _ _ -> [diagnostic at 7009 "'new' expression, whose target lacks a construct signature, implicitly has an 'any' type."]
            _ -> [diagnostic (at + 1) 2351 ("This expression is not constructable.\n  Type '" <> describeType value <> "' has no construct signatures.")]
      in fallback { errors = issues <> fallback.errors }

type RunBlock = Context -> Context -> Array Stmt -> Scope

-- A class expression binds its optional name only within its own body.
-- Carry the instance shape in the constructor result across that boundary.
classExpression :: Evaluate -> RunBlock -> Context -> ClassDecl -> Typed
classExpression check run env cls =
  let local = env { level = env.level + 1, defs = Map.delete cls.name env.defs }
      result = checkClass check run (defineClass local cls true) cls
      value = case Map.lookup cls.name result.env.values, Map.lookup cls.name result.env.defs of
        Just binding, Just (AliasBody _ instanceTy _ _ _) ->
          substitute (Map.singleton cls.name instanceTy) binding.ty
        _, _ -> TAny
  in { ty: value, errors: result.errors }

checkClass :: Evaluate -> RunBlock -> Context -> ClassDecl -> Scope
checkClass check run env cls =
  let prepared = case cls.baseExpression, cls.parent of
        Just expr, TNamed at name _ ->
          let actual = check env Assignment at TInfer expr
              local = bind env at "const" name actual.ty true
          in { env: defineClass local cls true, errors: actual.errors }
        _, _ -> { env, errors: [] }
      result = checkMembers check prepared.env cls
      base = parentValue prepared.env cls
      initialize state b =
        let receiver = case Map.lookup cls.name state.env.values of
              Just binding -> binding.ty
              Nothing -> TAny
            defs = foldl (\table p -> Map.insert p.name StaticParameter table) state.env.defs cls.params
            current = state.env
            local = current { level = current.level + 1, defs = defs, className = cls.name
                            , privateNames = Shape.privateNames cls <> current.privateNames
                            , protectedOwners = Shape.protectedOwners base, constructorFn = -1
                            , generator = Nothing, async = true, result = TInfer
                            , loop = -1, switchDepth = -1, labels = Map.empty }
            self = bind (classArguments local b.at false) b.at "this" "this" receiver true
            block = run current (bind self b.at "super" "super" base true) b.body
        in block { errors = state.errors <> block.errors }
      -- The synthetic binding is inaccessible to source identifiers.
      -- Keep its inferred constructor for declaration emission.
      checked = foldl initialize result cls.staticBlocks
  in checked { errors = prepared.errors <> checked.errors }

-- Field initializers precede method inference. A method can therefore use
-- fields declared later, including fields without type annotations.
checkMembers :: Evaluate -> Context -> ClassDecl -> Scope
checkMembers check env cls =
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
        else Map.insert "this" (Parameter self) (parameters current.defs cls.params)
      receiverField f = case f.ty of
        TNamed _ "this" [] -> not f.isStatic
        _ -> false
      context current decl m =
        let receiver = case m.ty of
              _ | m.isStatic -> Shape.classValue decl base
              TFunction _ _ (TNamed _ "this" []) -> TNamed m.at "this" []
              _ | Shape.isConstructor m && A.any receiverField decl.members -> TNamed m.at "this" []
              _ -> self
            super = if nullBase then TNull else if m.isStatic then base else Shape.baseType cls base
            ctorFn = if Shape.isConstructor m then current.fn + 1 else -1
            superCall = if ctorFn < 0 || inferred cls.parent || nullBase then super else
              case map (\ps -> TFunction [] ps TVoid) (Shape.superParameters decl base) of
                [one] -> one
                signatures -> TIntersection signatures
            receiverEnv = bind (current { defs = memberDefs current m.isStatic, className = cls.name, protectedOwners = protectedOwners, privateNames = privateNames, constructorFn = ctorFn, superCall = superCall }) m.at "this" "this" receiver true
        in bind (classArguments receiverEnv m.at m.method) m.at "super" "super" super true
      ctor = Shape.constructor cls
      body = case ctor of
        Just {value: Arrow _ _ _ _ _ stmts} -> stmts
        _ -> []
      -- Default expressions are evaluated in parameter order, including
      -- references to earlier bindings. Infer their types before checking
      -- fields and methods that read those properties through this.
      propertyTypes = case ctor of
        Just m@{value: Arrow at ns ps ret spec _}
          | A.any (\f -> not f.method && inferred f.ty) cls.members && A.any Defaults.defaulted ps ->
              case (check (context env cls m) Assignment at TInfer (Arrow at ns ps ret spec [])).ty of
                TFunction _ params _ -> params
                _ -> []
        _ -> []
      inferredCtor = if A.null propertyTypes then ctor else map (\m -> m { ty = TFunction [] propertyTypes TInfer }) ctor
      evaluateWrite local value = (check local Assignment (first value) TInfer value).ty
      writes = Writes.collect evaluateWrite (context env cls) cls inferredCtor body
      analysis = Init.analyze (Map.insert "this" (Parameter self) defs) cls ctor body writes
      -- The first property declaration determines the symbol's type for
      -- implicit-any and definite assignment. Keep each subsequent type
      -- intact for declaration compatibility diagnostics.
      earlier m =
        let matches f = f.at < m.at && f.name == m.name && not f.method && f.isStatic == m.isStatic &&
              inferred f.indexKey && inferred f.computed && (f.access == "private-id") == (m.access == "private-id")
        in A.find matches cls.members
      field updated m =
        let keyContext
              | not m.method = ClassField
              | cls.ambient = AmbientMethod
              | m.abstract = MethodOverload
              | otherwise = Method
            keyErrors = case m.computed of
              TQuery at name _ | name == cls.name -> [diagnostic at 2449 ("Class '" <> cls.name <> "' used before its declaration.")]
              _ -> computedKeyErrors defs keyContext m.computed
            annotation = keyErrors <> typeErrors (memberDefs env m.isStatic) m.ty
            implicit = inferred m.ty
            uninitialized = case m.value of
              Missing _ -> true
              _ -> false
            assigned = not (Set.member m.at analysis.pending)
            signatures = case m.ty of
              _ | cls.ambient && m.access == "private" -> []
              TFunction names ps _ | Shape.signatureOnly m && Shape.isConstructor m ->
                ambientErrors m.at m.name (TFunction names ps TVoid)
              _ | Shape.signatureOnly m -> ambientErrors m.at m.name m.ty
              _ -> []
        in if m.parameter >= 0 then
             let ty = if not implicit then m.ty else case A.find (\p -> p.at == m.at) propertyTypes of
                   Just p | not (inferred p.ty) -> p.ty
                   _ -> TAny
             in { item: m { ty = ty }, errors: [] }
           else if m.method && uninitialized && m.accessor /= "" then
             let sibling kind = A.find (\s -> s.accessor == kind && s.name == m.name && s.isStatic == m.isStatic
                   && (s.access == "private-id") == (m.access == "private-id")) cls.members
                 message = "Property '" <> m.name <> "' implicitly has type 'any', because its "
                 complete ty issues' = { item: m { ty = ty }
                                      , errors: if cls.ambient && m.access == "private" then [] else annotation <> issues' }
             in case m.accessor, m.ty of
               "get", TFunction ns ps TInfer -> case sibling "set" of
                 Just {ty: TFunction _ [p] _} -> complete (TFunction ns ps (if inferred p.ty then TAny else p.ty)) []
                 _ -> complete (TFunction ns ps TAny) [diagnostic m.at 7033 (message <> "get accessor lacks a return type annotation.")]
               "set", TFunction ns [p] ret | inferred p.ty ->
                 let fill ty = TFunction ns [p { ty = ty }] ret
                     issue = diagnostic m.at 7032 (message <> "set accessor lacks a parameter type annotation.")
                 in case sibling "get" of
                   Just {ty: TFunction _ _ ty} | not (inferred ty) -> complete (fill ty) []
                   Just _ -> complete (fill TAny) [issue]
                   Nothing -> complete (fill TAny) [issue, diagnostic p.at 7006 ("Parameter '" <> p.name <> "' implicitly has an 'any' type.")]
               _, _ -> complete m.ty []
           else if m.method then { item: m, errors: if cls.ambient || m.abstract || Shape.signatureOnly m then annotation <> signatures else keyErrors }
           else if uninitialized then
             let ty
                   | not implicit = m.ty
                   | m.isStatic && m.name == "prototype" && m.access /= "private-id" = TAny
                   | otherwise = Writes.infer source writes m
                 source local value = case updated of
                   Just current -> evaluateWrite (context (defineClass local current true) current m) value
                   Nothing -> evaluateWrite local value
                 implicitType = case ty of
                   TInfer -> "any"
                   TArray TInfer -> "any[]"
                   _ -> ""
                 prior = if (implicitType /= "" || not assigned) && inferred m.indexKey && inferred m.computed
                         then earlier m else Nothing
                 pending = case prior of
                   Just f -> Set.member f.at analysis.pending ||
                     (A.null body && not cls.ambient && not m.isStatic && not m.definite && not m.declared &&
                      not m.abstract && not f.optional && not (assignable defs TUndefined f.ty))
                   Nothing -> not assigned
                 issues = if not pending then [] else [diagnostic m.at 2564 ("Property '" <> m.name <> "' has no initializer and is not definitely assigned in the constructor.")]
                 missing = if implicitType /= "" && isNothing prior && inferred m.indexKey && not (cls.ambient && (m.access == "private" || m.access == "private-id")) then
                     [diagnostic m.at 7008 ("Member '" <> m.name <> "' implicitly has an '" <> implicitType <> "' type.")]
                   else []
                 actual = case ty of
                   TInfer -> TAny
                   TArray TInfer -> TArray TAny
                   _ -> ty
             in { item: m { ty = actual }, errors: annotation <> issues <> missing }
           else
             let local = case updated of
                   Just current -> context (defineClass env current true) current m
                   Nothing -> context env cls m
                 checked = check local Assignment m.at m.ty m.value
                 -- Class fields adopt the declaration-site type of an
                 -- explicitly annotated initializer reference.
                 source = case m.value of
                   Identifier _ key | Just b <- Map.lookup key env.values, b.explicit, not (inferred b.declared) -> b.declared
                   _ -> checked.ty
             in { item: m { ty = if not implicit then m.ty else if m.readonly then source else widen source }, errors: annotation <> checked.errors }
      fields = Init.inferFields cls analysis field
      typed = cls { members = map _.item fields }
      -- Instance methods can run after flow refinements have expired.
      -- Keep the class and its fields, but use declared outer types.
      captured = if env.level == 0 then env else env { values = map (\b -> b { ty = b.declared }) env.values }
      scope = defineClass captured typed true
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
      method m = if m.method && not cls.ambient && not m.abstract && not (Shape.signatureOnly m) then
          let target = contextual m
              checked = evaluate m target
              implicit = case m.accessor, m.ty of
                "set", TFunction _ [p] _ | inferred p.ty && inferred target ->
                  [diagnostic m.at 7032 ("Property '" <> m.name <> "' implicitly has type 'any', because its set accessor lacks a parameter type annotation.")]
                _, _ -> []
              relocate d
                | Shape.isConstructor m && A.elem d.code [7006, 1015, 2322]
                , Just prop <- A.find (\f -> f.parameter >= 0 && f.at == d.at) typed.members = d { at = prop.parameter }
                | otherwise = d
          in { item: m { ty = checked.ty }, errors: map relocate checked.errors <> implicit <> accessorErrors m }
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
      -- A newly inferred type can make a constructor read unsafe. Run
      -- definite-assignment checks with the completed member types.
      initialization = if Map.isEmpty writes then analysis.errors
                       else (Init.analyze defs typed ctor body Map.empty).errors
      cycles = AccessorCycles.classMembers env cls.name getterBody typed.members
      errors = cycles <> Overloads.validate defs final <> classMemberErrors defs final <> extendsErrors env cls <> instanceErrors <> staticErrors <>
               inheritedErrors defs derived base <> overrideErrors defs derived inherited analysis.pending <> indexErrors <>
               A.concatMap _.errors fields <> A.concatMap _.errors methods <> initialization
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
      position m = if m.parameter >= 0 then m.parameter else m.at
      checkOverride m
        | not m.override = Nothing
        | inferred cls.parent = Just (diagnostic (position m) 4112 ("This member cannot have an 'override' modifier because its containing class '" <> cls.name <> "' does not extend another class."))
        | not (inferred m.indexKey) = Nothing
        | Just fields <- fieldsOf defs (if m.isStatic then base else cls.parent), Nothing <- fieldNamed m.name fields =
            Just (diagnostic (position m) 4113 ("This member cannot have an 'override' modifier because it is not declared in the base class '" <> source <> "'."))
        | otherwise = Nothing
  in requiredErrors <> A.mapMaybe checkOverride cls.members

accessorErrors :: forall r. { accessor :: String, at :: Int, ty :: Type, value :: Expr | r } -> Array Diagnostic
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
            [p] | Defaults.defaulted p -> problem 1052 "A 'set' accessor parameter cannot have an initializer."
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
        wrongPrototype = case A.uncons (A.filter isClassKey fs) of
          Just {tail} | not (A.null tail) ->
            let instanceType = Shape.instanceType defs cls base
                wrong f = case f.ty of
                  TFunction [] _ ty -> not (assignable defs instanceType ty)
                  _ -> false
            in A.any wrong tail
          _ -> false
    in if A.any incompatible cls.members || wrongPrototype then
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
                m.parameter < 0 && unassigned, Missing _ <- m.value ->
                issue 2612 ("Property '" <> m.name <> "' will overwrite the base property in '" <> parent <>
                  "'. If this is intentional, add an initializer. Otherwise, add a 'declare' modifier or remove the redundant declaration.")
            MethodKey | accessor -> kind 2423 "function" "accessor"
            _ -> Nothing
        _ -> Nothing

contract :: Context -> ClassDecl -> Boolean -> Type -> Array Diagnostic
contract env cls atBase target =
  let defs = env.defs
      inherited = fromMaybe [] (fieldsOf defs cls.parent)
      resolved = resolve defs target
      members = if isNothing array then [] else Shape.members cls false inherited
      array = case resolved of
        TArray _ -> Just false
        TReadonlyArray _ -> Just true
        TTuple info _ -> Just info.readonly
        _ -> Nothing
      -- A member declared only once is checked directly against the
      -- prototype. An overload list must be compared as a group.
      prototype f
        | not (isNamed f) || not (isPublic f) = Nothing
        | A.length (A.filter (sameField f) members) > 1 = Nothing
        | otherwise = case Library.member resolved f.name of
            Just value -> Just (f { kind = if f.name == "length" then NamedKey else MethodKey, ty = value, optional = false })
            Nothing -> Nothing
      -- An interface can supply instance members from a local declaration
      -- or a module augmentation. They can satisfy an implements contract
      -- without a corresponding field declaration in the class body.
      providedFields = case Map.lookup cls.name defs of
        Just (AliasBody _ _ _ _ true) | not atBase -> fromMaybe inherited (fieldsOf defs (Shape.reference cls))
        _ -> inherited
      requiredFields = case array of
        Just _ -> A.mapMaybe prototype members
        Nothing -> fromMaybe [] (fieldsOf defs target)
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
                in if atBase && member.parameter >= 0 then acc { inaccessible = true }
                   else acc { errors = A.snoc acc.errors issue }
            | inaccessible atBase member expected -> acc { inaccessible = true }
          Nothing | not expected.optional ->
             case A.find (sameField expected) providedFields of
               Just f | not f.optional && assignableMember defs f.ty expected -> acc
               _ -> acc { missing = true }
          _ -> acc
      -- Array contracts have indexed elements and prototype members even
      -- when they have no ordinary object fields. An array subclass inherits
      -- those members. An implements clause alone supplies no implementation.
      arrayContract ro =
        let indexed = case _ of
              {kind: IndexKey _ TNumber} -> true
              _ -> false
            provided key = A.any (\f -> f.name == key && isPublic f && not f.optional) members
        in not atBase && (inferred cls.parent || not (assignable defs cls.parent target))
           && (not (A.any indexed members) || not (A.all provided (Library.arrayKeys ro)))
      special = case resolved of
        TFunction _ _ _ -> true
        _ -> fromMaybe false (map arrayContract array)
      issues = foldl verify { missing: special, inaccessible: false, errors: [] } requiredFields
      missing = if issues.inaccessible && atBase && A.null issues.errors then
          [diagnostic cls.at 2415 ("Class '" <> cls.name <> "' incorrectly extends base class '" <> describeType target <> "'.")]
        else if (issues.missing || issues.inaccessible) && not atBase && (A.null issues.errors || isNothing array) then
          [diagnostic cls.at 2420 ("Class '" <> cls.name <> "' incorrectly implements interface '" <> describeType target <> "'.")]
        else []
      invalid = if atBase then [] else implementsErrors env target
  in if A.null invalid then missing <> issues.errors else invalid
