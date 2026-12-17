module Typurs.Check.ClassOverloads (validate) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.Maybe (Maybe(..))
import Typurs.Check.ClassShape (isConstructor, sameMethod, signatureOnly)
import Typurs.Check.Relation (assignable, assignableMember)
import Typurs.Check.Types (Definitions, diagnostic, inferred)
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
          _ -> isConstructor sig || inferred expected || assignable defs result expected || assignable defs expected result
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
      finish pending next = case A.last pending of
        Nothing -> []
        Just prev -> case next of
          Just impl | sameMethod prev impl && not (signatureOnly impl) ->
            let modifiers sig = if sig.access /= impl.access then
                    [diagnostic (position sig) 2385 "Overload signatures must all be public, private or protected."]
                  else if sig.optional /= impl.optional then
                    [diagnostic sig.at 2386 "Overload signatures must all be optional or required."]
                  else []
                mismatch = case A.find (not <<< compatible defs impl) pending of
                  Just bad -> [diagnostic (position bad) 2394 "This overload signature is not compatible with its implementation signature."]
                  Nothing -> []
            in A.concatMap modifiers pending <> mismatch
          _ | isConstructor prev -> [diagnostic prev.start 2390 "Constructor implementation is missing."]
          Just impl | impl.method && impl.name == prev.name && impl.isStatic /= prev.isStatic ->
            if prev.isStatic then [diagnostic impl.start 2387 "Function overload must be static."]
            else [diagnostic impl.start 2388 "Function overload must not be static."]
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
  required m = signatureOnly m && not (m.abstract || m.declared)
