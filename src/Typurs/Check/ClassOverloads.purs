module Typurs.Check.ClassOverloads (OverloadCheck, validate, validateParts) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Typurs.Check.ClassShape (isConstructor, sameMethod, signatureOnly)
import Typurs.Check.Relation (assignable, assignableMember)
import Typurs.Check.Types (Definitions, diagnostic, eraseSignature, inferred, isAny, resolve, sameType)
import Typurs.Memo (sameTypeRef)
import Typurs.Syntax (ClassDecl, ClassMember, Diagnostic, FieldKind(..), Type(..), TypeParam)

type OverloadCheck = { weight :: Int, run :: Definitions -> Array Diagnostic }

-- An implementation can ignore arguments and accept either a narrower
-- or wider parameter type. Like TypeScript's isImplementationCompatibleWithOverload,
-- erase both signatures' own type parameters (plus class type parameters for
-- constructors) before comparing return types (in either direction, except void)
-- and parameter lists.
compatible :: Definitions -> Array TypeParam -> ClassMember -> ClassMember -> Boolean
compatible defs clsParams impl sig =
  let erase m = case m.ty of
        TFunction ns ps ret | isConstructor m && not (A.null clsParams) ->
          eraseSignature (TFunction (clsParams <> ns) ps ret)
        ty -> eraseSignature ty
  in case erase impl, erase sig of
  erasedImpl@(TFunction _ _ result), TFunction _ ps expected ->
    let target = { at: sig.at, name: sig.name, ty: TFunction [] ps TVoid
                 , numeric: false, optional: false, kind: MethodKey }
        returns = case expected of
          TVoid -> true
          _ | isConstructor sig || inferred expected || isAny result || isAny expected
              || sameTypeRef expected result || sameType expected result -> true
          _ -> assignable defs expected result || assignable defs result expected
    in returns && assignableMember defs erasedImpl target
  _, _ -> true

-- Split overload validation into independent per-method checks so large
-- classes with many overloaded methods can check groups in parallel.
validateParts :: ClassDecl -> Array OverloadCheck
validateParts cls = if cls.ambient then [] else
  let constructors = A.filter isConstructor cls.members
      repeated = if A.length (A.filter (not <<< signatureOnly) constructors) < 2 then [] else
        [{ weight: 1, run: \_ -> map (\m -> diagnostic m.start 2392 "Multiple constructor implementations are not allowed.") constructors }]
      position m = if isConstructor m then m.start else m.at
      -- A body fixes the group's modifiers. Without a body the first
      -- signature is the reference, including for abstract overloads.
      modifiers origin sig
        | sig.access /= origin.access = [diagnostic (position sig) 2385 "Overload signatures must all be public, private or protected."]
        | sig.abstract /= origin.abstract = [diagnostic (position sig) 2512 "Overload signatures must all be abstract or non-abstract."]
        | sig.optional /= origin.optional = [diagnostic (position sig) 2386 "Overload signatures must all be optional or required."]
        | otherwise = []
      finish pending next = case A.last pending of
        Nothing -> []
        Just prev -> case next of
          Just impl | sameMethod prev impl && not (signatureOnly impl) ->
            let modErrs = A.concatMap (modifiers impl) pending
                runGroup defs =
                  let mismatch = case A.find (not <<< compatible defs cls.params impl) pending of
                        Just bad -> [diagnostic (position bad) 2394 "This overload signature is not compatible with its implementation signature."]
                        Nothing -> []
                  in modErrs <> mismatch
                genericReturnArity = case impl.ty of
                  TFunction _ _ (TNamed _ _ args) -> A.length args
                  _ -> 0
                w = if genericReturnArity > 0 then 40 + 20 * genericReturnArity + 16 * A.length pending else 4 + 4 * A.length pending
            in [{ weight: w, run: runGroup }]
          _ | Just { head, tail } <- A.uncons pending ->
            let modErrs = A.concatMap (modifiers head) tail
            in [{ weight: 1, run: \defs -> modErrs <> missing defs prev next }]
          _ -> []
      invalidComputed defs m = case m.computed of
        TQuery _ _ _ -> case resolve defs m.computed of
          TLiteral _ _ -> false
          TUnique _ _ -> false
          TEnumMember _ _ _ _ -> false
          _ -> true
        _ -> false
      missing defs prev next = case next of
          _ | prev.abstract || prev.optional || invalidComputed defs prev -> []
          _ | isConstructor prev -> [diagnostic prev.start 2390 "Constructor implementation is missing."]
          Just impl | impl.method && impl.name == prev.name && impl.isStatic /= prev.isStatic ->
            if prev.isStatic then [diagnostic impl.at 2387 "Function overload must be static."]
            else [diagnostic impl.at 2388 "Function overload must not be static."]
          Just impl | impl.method && not (signatureOnly impl) && not (isConstructor impl) ->
            [diagnostic impl.at 2389 ("Function implementation name must be '" <> prev.name <> "'.")]
          _ -> [diagnostic prev.at 2391 "Function implementation is missing or not immediately following the declaration."]
      step state m | m.parameter >= 0 = state
      step state m = case A.last state.pending of
        Just prev | required m && sameMethod prev m -> state { pending = A.snoc state.pending m }
        _ -> { pending: if required m then [m] else [], parts: state.parts <> finish state.pending (Just m) }
      grouped = foldl step { pending: [], parts: [] } cls.members
  in repeated <> grouped.parts <> finish grouped.pending Nothing
  where
  required m = signatureOnly m && not m.declared

-- Only consecutive signatures belong to an implementation. The last
-- signature identifies a missing body; the first incompatible one owns
-- TS2394. An ambient or abstract declaration has no body obligation.
validate :: Definitions -> ClassDecl -> Array Diagnostic
validate defs cls = A.concatMap (\p -> p.run defs) (validateParts cls)
