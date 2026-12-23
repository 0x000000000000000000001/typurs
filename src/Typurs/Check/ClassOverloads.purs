module Typurs.Check.ClassOverloads (validate) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Typurs.Check.ClassShape (isConstructor, sameMethod, signatureOnly)
import Typurs.Check.Relation (assignable, assignableMember)
import Typurs.Check.Types (Definitions, diagnostic, inferred, resolve)
import Typurs.Syntax (ClassDecl, ClassMember, Diagnostic, FieldKind(..), Type(..))

-- An implementation can ignore arguments and accept either a narrower
-- or wider parameter type. The returns still have to overlap, except for
-- a void overload whose caller deliberately ignores the result.
compatible :: Definitions -> ClassMember -> ClassMember -> Boolean
compatible defs impl sig = case impl.ty, sig.ty of
  TFunction _ _ result, TFunction names ps expected ->
    let target = { at: sig.at, name: sig.name, ty: TFunction names ps TVoid
                 , numeric: false, optional: false, kind: MethodKey }
        returns = case expected of
          TVoid -> true
          _ -> isConstructor sig || inferred expected || assignable defs expected result || assignable defs result expected
    in returns && assignableMember defs impl.ty target
  _, _ -> true

-- Only consecutive signatures belong to an implementation. The last
-- signature identifies a missing body; the first incompatible one owns
-- TS2394. An ambient or abstract declaration has no body obligation.
validate :: Definitions -> ClassDecl -> Array Diagnostic
validate defs cls = if cls.ambient then [] else
  let constructors = A.filter isConstructor cls.members
      repeated = if A.length (A.filter (not <<< signatureOnly) constructors) < 2 then [] else
        map (\m -> diagnostic m.start 2392 "Multiple constructor implementations are not allowed.") constructors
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
            let mismatch = case A.find (not <<< compatible defs impl) pending of
                  Just bad -> [diagnostic (position bad) 2394 "This overload signature is not compatible with its implementation signature."]
                  Nothing -> []
            in A.concatMap (modifiers impl) pending <> mismatch
          _ | Just { head, tail } <- A.uncons pending ->
            A.concatMap (modifiers head) tail <> missing prev next
          _ -> []
      invalidComputed m = case m.computed of
        TQuery _ _ _ -> case resolve defs m.computed of
          TLiteral _ _ -> false
          TUnique _ _ -> false
          TEnumMember _ _ _ _ -> false
          _ -> true
        _ -> false
      missing prev next = case next of
          _ | prev.abstract || prev.optional || invalidComputed prev -> []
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
        _ -> { pending: if required m then [m] else [], errors: state.errors <> finish state.pending (Just m) }
      grouped = foldl step {pending: [], errors: []} cls.members
  in repeated <> grouped.errors <> finish grouped.pending Nothing
  where
  required m = signatureOnly m && not m.declared
