module Typurs.Ambient (Registry, Variant, Fragments, Routes, emptyRoutes, route, applyRoutes, routeErrors, localClasses, invalidAssignment, mergeFields, extendAssignment, extend, extendDeclared, install, installDeferred, materializeFragments, blocks, inside, register, lookup, lookupIndexed, siblingPublic, sameSlot, reopened, reopenedDefinitions, allReopenedDefinitions, reopenedDefinitionsForSlots, patternSlot, bind, bindWith) where

import Prelude
import Data.Array as A
import Data.Foldable (all, any, foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.List (List)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Typurs.ExportNames as Exposed
import Typurs.Checker (Binding, Pass)
import Typurs.Check.Scope (CheckFlags, ValueSeed)
import Typurs.Check.Bindings (mergedFieldErrors)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Iterators as Iterators
import Typurs.Check.Library as Library
import Typurs.Check.Standard as Standard
import Typurs.Check.Structural (mergeFieldsAll)
import Typurs.Check.TypedArrays as TypedArrays
import Typurs.Check.Web as Web
import Typurs.Check.Types (Definition(..), Definitions, diagnostic, enumName, fieldIndexOf, findFieldIndexed, inferred, isClassKey, isNamed, sameField, sameType)
import Typurs.Exports as Exports
import Typurs.Memo (lookupDef, reuseMapKeyObserved, sameTypeRef)
import Typurs.Modules (BindingIndex, Surface, Edge, Origin, bindingIndex, emptySurface, exposeAmbient, withLocals)
import Typurs.Modules.Qualification as Qualification
import Typurs.NameIndex as Names
import Typurs.Namespaces as Namespaces
import Typurs.NamespaceMembers as Members
import Typurs.NamespaceValues as Values
import Typurs.Parser.Cursor (AttributeConstraint, Cursor(..), Dependency, Namespace(..), history, stream)
import Typurs.Scanner as S
import Typurs.Syntax (LiteralOrigin(..), Diagnostic, FieldKind(..), Stmt(..), Type(..))

-- A quoted ambient module owns its imports and exports. Each declaration
-- contributes to the same module, and a second pass replaces its contribution.
type Variant =
  { attributes :: Array AttributeConstraint, surface :: Surface, original :: Surface
  , nested :: Boolean, sequence :: Int, order :: Int }
type Registry = Map.Map String (Map.Map String Variant)

-- Type-only declarations share one persistent environment. Track each
-- interface fragment by its file, so a cycle retry replaces it in place.
type Fragments = Map.Map String (Map.Map String Binding)

materializeFragment :: Definitions -> Fragments -> String -> Definitions
materializeFragment defs parts name = case Map.lookup name parts of
  Nothing -> defs
  Just fragment ->
    let declarations = Map.values fragment
        longest acc item = if A.length item.params > A.length acc then item.params else acc
        builtinParams
          | TypedArrays.generic name = [TypedArrays.parameter name]
          | Standard.typeArity name > 0 = Standard.parameters name
          | Iterators.generic name = Iterators.parameters name
          | otherwise = []
        rawParams = foldl longest [] declarations
        mergeParam p bp =
          p { defaultType = if inferred p.defaultType then bp.defaultType else p.defaultType
            , constraint = if inferred p.constraint then bp.constraint else p.constraint }
        params
          | A.null rawParams = builtinParams
          | A.null builtinParams = rawParams
          | A.length rawParams <= A.length builtinParams =
              A.zipWith mergeParam rawParams builtinParams <> A.drop (A.length rawParams) builtinParams
          | otherwise = rawParams
        hasStdLib = Map.member "@lib#nodom" defs || Map.member "@lib#dom" defs || Map.member "PropertyDescriptor" defs
        skipWebStub = hasStdLib && A.elem name Web.names
        skipIteratorStub = Map.member "@lib#es2015.iterable" defs && (Iterators.generic name || name == "SetIterator" || name == "MapIterator")
        includeHelpers = not (Map.member "@lib#noes2025iter" defs)
        includeDispose = not (Map.member "@lib#nodispose" defs)
        builtin =
          if A.null params && Library.owner name && not skipWebStub then
            case Library.definition name of
              object@(TObject _) -> [object]
              _ -> []
          else if not (A.null builtinParams) && not skipIteratorStub then
            let args = map (\p -> TNamed (-1) p.name []) (A.take (A.length builtinParams) params)
                inst
                  | TypedArrays.generic name = TypedArrays.instanceType name args
                  | Standard.typeArity name > 0 = Standard.applicationWith includeHelpers includeDispose name args
                  | otherwise = Iterators.applicationWith includeHelpers includeDispose name args
            in case inst of
                 object@(TObject _) -> [object]
                 inter@(TIntersection _) -> [inter]
                 _ -> []
          else []
        builtinUniqueNames = case builtin of
          [TObject bfs] -> A.foldl (\s f -> case f.ty of
            TUnique (-2) _ -> Set.insert f.name s
            _ -> s) Set.empty bfs
          _ -> Set.empty
        stripDupUnique ty = case ty of
          TObject fs | not (Set.isEmpty builtinUniqueNames) ->
            TObject (A.filter (\f -> case f.ty of
              TUnique pos _ | pos >= 0 && Set.member f.name builtinUniqueNames -> false
              _ -> true) fs)
          TIntersection ps | not (Set.isEmpty builtinUniqueNames) ->
            TIntersection (map stripDupUnique ps)
          other -> other
        isTObject (TObject _) = true
        isTObject _ = false
        objectFields (TObject fs) = fs
        objectFields _ = []
        maybeFinite = case _ of
          TLiteral _ _ -> true
          TBoolean -> true
          TNull -> true
          TUndefined -> true
          TUnion _ -> true
          TNever -> true
          _ -> false
        canPreMerge objs = A.all isTObject objs
          && not (A.any (A.any (\f -> maybeFinite f.ty) <<< objectFields) (A.drop 1 objs))
        flattenI d = case _ of
          TIntersection ps | d < 16 -> A.concatMap (flattenI (d + 1)) ps
          TNamed _ n [] | d < 16 && CU.take 9 n == "#@global#"
            , Just (AliasBody [] body _ _ true) <- lookupDef n defs ->
              flattenI (d + 1) body
          other -> [other]
        dedupArms xs = A.foldl (\acc x -> if A.any (sameType x) acc then acc else A.snoc acc x) [] xs
        isSelfRef = case _ of
          TNamed _ n as -> (n == name || n == "#global#" <> name) && A.length as == A.length params
          _ -> false
        rawArms = A.filter (not <<< isSelfRef) (dedupArms (A.concatMap (flattenI 0) (builtin <> map (stripDupUnique <<< _.ty) (A.fromFoldable declarations))))
        combined = case rawArms of
          [one] -> one
          many | canPreMerge many -> TObject (mergeFieldsAll (A.concatMap objectFields many))
          many ->
            let splitArms = A.partition isTObject many
            in TIntersection (splitArms.yes <> splitArms.no)
        key = if A.elem name ["Array", "ReadonlyArray"] then "@augment#" <> name else name
        definition = AliasBody params combined 0 (-1) true
        table = Map.insert ("#global#" <> name) definition defs
    in Map.insert key definition table

installDeferred :: String -> Set.Set String -> Definitions -> Fragments -> Set.Set String -> Array Binding ->
  { defs :: Definitions, parts :: Fragments, pending :: Set.Set String }
installDeferred id merge defs parts pending bindings = foldl add { defs, parts, pending } bindings
  where
  sameFragment a b =
    a.name == b.name && a.typeOnly == b.typeOnly && a.isInterface == b.isInterface
      && A.length a.params == A.length b.params && sameType a.ty b.ty
  add state b
    | not (Set.member b.name merge) =
        let def = AliasBody b.params b.ty 0 (-1) b.isInterface
            defs1 = Map.insert b.name def state.defs
            defs2 = if CU.take 1 b.name /= "#" && CU.take 1 b.name /= "@"
                    then Map.insert ("#global#" <> b.name) def defs1
                    else defs1
        in state { defs = defs2 }
    | otherwise =
        case Map.lookup b.name state.parts of
          Nothing ->
            state { parts = Map.insert b.name (Map.singleton id b) state.parts
                  , pending = Set.insert b.name state.pending }
          Just entries -> case Map.lookup id entries of
            Just old | sameFragment old b -> state
            _ ->
              state { parts = Map.insert b.name (Map.insert id b entries) state.parts
                    , pending = Set.insert b.name state.pending }

materializeFragments :: Definitions -> Fragments -> Set.Set String -> Definitions
materializeFragments defs parts pending =
  foldl (\d name -> materializeFragment d parts name) defs pending

install :: String -> Set.Set String -> Definitions -> Fragments -> Array Binding ->
  { defs :: Definitions, parts :: Fragments }
install id merge defs parts bindings =
  let res = installDeferred id merge defs parts Set.empty bindings
  in { defs: materializeFragments res.defs res.parts res.pending, parts: res.parts }

blocks :: List Namespace -> { external :: List Namespace, local :: List Namespace }
blocks spaces =
  let external (Namespace item) = CU.take 8 item.name == "@module#"
  in { external: List.reverse (List.filter external spaces), local: List.filter (not <<< external) spaces }

inside :: Namespace -> Dependency -> Boolean
inside (Namespace n) d = d.first > n.at && d.first < n.last

register :: String -> String -> Array AttributeConstraint -> Boolean -> Surface -> Surface -> Registry -> Registry
register name id attributes nested original surface registry =
  -- Preserve declaration order across graph retries. Map keys identify
  -- files and token positions and have no source-order significance.
  let current = case Map.lookup name registry of
        Just entries -> entries
        Nothing -> Map.empty
      sequence = case Map.findMin current of
        Just entry -> entry.value.sequence
        Nothing -> Map.size registry
      order = case Map.lookup id current of
        Just prior -> prior.order
        Nothing -> Map.size current
      variant = { attributes, surface, original, nested, sequence, order }
  in Map.insert name (Map.insert id variant current) registry

-- Each concrete name matching a pattern has its own augmentations.
-- Never attach one site's additions to the shared wildcard declaration.
patternSlot :: String -> String
patternSlot path = "@pattern#" <> path

-- Fast structural equality on a registry slot's raw variants. When every
-- variant is unchanged, merged lookup results are guaranteed identical
-- without rebuilding or re-merging surfaces.
sameSlot :: (Surface -> Surface -> Boolean) -> String -> Registry -> Registry -> Boolean
sameSlot sameSurface slot before after =
  let sameMap m1 m2 =
        Map.size m1 == Map.size m2 &&
        all (\(Tuple id v1) -> case Map.lookup id m2 of
          Just v2 -> v1.order == v2.order && v1.sequence == v2.sequence
            && v1.nested == v2.nested && v1.attributes == v2.attributes
            && sameSurface v1.surface v2.surface
          Nothing -> false) (Map.toUnfoldable m1 :: Array (Tuple String Variant))
      sameKey k = case Map.lookup k before, Map.lookup k after of
        Nothing, Nothing -> true
        Just m1, Just m2 -> sameMap m1 m2
        _, _ -> false
  in sameKey slot && sameKey (patternSlot slot)

sameSurfacePtr :: Surface -> Surface -> Boolean
sameSurfacePtr a b =
  a.shorthand == b.shorthand && a.renamed == b.renamed
    && A.length a.public == A.length b.public
    && A.length a.definitions == A.length b.definitions
    && Map.size a.origins == Map.size b.origins
    && A.all identity (A.zipWith sameBindPtr a.public b.public)
    && A.all identity (A.zipWith sameBindPtr a.definitions b.definitions)
    && all (\(Tuple k o1) -> case Map.lookup k b.origins of
         Just o2 -> sameOriginPtr o1 o2
         Nothing -> false) (Map.toUnfoldable a.origins :: Array (Tuple String _))
  where
  sameBindPtr x y =
    x.name == y.name && x.typeOnly == y.typeOnly && x.isInterface == y.isInterface
      && A.length x.params == A.length y.params && sameTypeRef x.ty y.ty
  sameOriginPtr o1 o2 =
    o1.id == o2.id && o1.namespace == o2.namespace && o1.constEnum == o2.constEnum
      && o1.immutable == o2.immutable && o1.restricted == o2.restricted
      && o1.importedOnly == o2.importedOnly && A.length o1.members == A.length o2.members
      && (case o1.implicit, o2.implicit of
            Nothing, Nothing -> true
            _, _ -> false)
      && A.all identity (A.zipWith sameBindPtr o1.members o2.members)

-- Prefer the more specific attribute set, then the longest matching path
-- prefix. Only declarations with equivalent constraints are merged.
lookupIndexed :: String -> Array { key :: String, value :: String } -> Registry -> Maybe { surface :: Surface, index :: BindingIndex }
lookupIndexed path attrs registry =
  let wrap s = { surface: s, index: bindingIndex (A.length s.public) s.public }
  in if A.null attrs && Map.member path registry then
       reuseMapKeyObserved 6 registry path (\r1 r2 _ -> sameSlot sameSurfacePtr path r1 r2) (\r p -> map wrap (lookupUncached p [] r))
     else map wrap (lookupUncached path attrs registry)

lookup :: String -> Array { key :: String, value :: String } -> Registry -> Maybe Surface
lookup path attrs registry = map _.surface (lookupIndexed path attrs registry)

lookupUncached :: String -> Array { key :: String, value :: String } -> Registry -> Maybe Surface
lookupUncached path attrs registry =
  let latest = A.reverse attrs
      accepts requirement = case A.find (\a -> a.key == requirement.key) latest of
        Just item -> A.elem item.value requirement.values
        _ -> false
      subtype left right = A.all (\r -> A.any (\l ->
        l.key == r.key && A.all (flip A.elem r.values) l.values) left) right
      candidate prefix variants best item
        | not (A.all accepts item.attributes) = best
        | otherwise =
          let selected = Just { prefix, required: item.attributes, variants, sequence: item.sequence }
          in case best of
            Nothing -> selected
            Just prior ->
              let narrower = subtype item.attributes prior.required
                  wider = subtype prior.required item.attributes
                  preferred = prefix > prior.prefix || prefix == prior.prefix && item.sequence < prior.sequence
              in if (narrower && not wider) || (narrower == wider && preferred) then selected else best
      choose best (Tuple name variants) = case split (Pattern "*") name of
        [before, after] | CU.length before + CU.length after <= CU.length path &&
            CU.take (CU.length before) path == before && CU.takeRight (CU.length after) path == after ->
          foldl (candidate (CU.length before) variants) best variants
        _ -> best
      candidates = case Map.lookup path registry of
        Just items -> Just items
        Nothing ->
          let selected = foldl choose Nothing (Map.toUnfoldable registry :: Array (Tuple String (Map.Map String Variant)))
              equivalent m v = subtype v.attributes m.required && subtype m.required v.attributes
          in map (\m -> Map.filter (equivalent m) m.variants) selected
      -- Keep the references qualified by their original declarations
      -- when a matched path extends an interface from the wildcard.
      combine variants =
        let base = collectVariants variants
        in case Map.lookup (patternSlot path) registry of
          Just additions | not (Map.member path registry) -> foldl mergeVariant base additions
          _ -> base
  in map combine candidates

reopened :: String -> Array AttributeConstraint -> Registry -> Maybe Surface
reopened slot attrs registry = case Map.lookup slot registry of
  Just variants | Map.size variants > 1 ->
    let matching = Map.filter (\v -> v.attributes == attrs) variants
    in if Map.size matching > 1 then Just (collectVariants matching) else Nothing
  _ -> Nothing

-- Every registered variant already installed its own definitions into shared.
-- Class+interface and interface+interface merges across distinct variants
-- synthesize updated definitions that must be written back into shared so
-- internal references inside each variant see the merged declarations.
reopenedDefinitions :: String -> Array AttributeConstraint -> Registry -> Array Binding
reopenedDefinitions slot attrs registry = case Map.lookup slot registry of
  Just variants | Map.size variants > 1 ->
    let matching = Map.filter (\v -> v.attributes == attrs) variants
    in if Map.size matching <= 1 then []
       else
         let ordered = A.sortWith _.order (A.fromFoldable matching)
         in if not (hasCrossVariantMerge ordered) then []
            else (collectVariantsWithUpdates matching).updatedDefs
  _ -> []

type SiblingPublicIndex =
  { bindings :: Array Binding
  , typeMulti :: Map.Map String (Array (Tuple String Binding))
  , valMulti :: Map.Map String (Array (Tuple String Binding))
  , hasCanons :: Boolean
  }

siblingEnumOwner :: Type -> Maybe String
siblingEnumOwner = case _ of
  TEnumMember owner _ _ _ -> Just owner
  TUnion ts -> case A.head ts of
    Just (TEnumMember owner _ _ _) -> Just owner
    _ -> Nothing
  _ -> Nothing

mergeSiblingBinding :: Binding -> Binding -> { binding :: Binding, canon :: Maybe String }
mergeSiblingBinding prev b
  | b.typeOnly && b.isInterface && prev.isInterface && map _.name b.params == map _.name prev.params =
      let nextTy = case prev.ty of
            TIntersection ps -> TIntersection (A.snoc ps b.ty)
            _ -> TIntersection [prev.ty, b.ty]
      in { binding: b { ty = nextTy }, canon: Nothing }
  | b.typeOnly && not b.isInterface && A.null b.params && A.null prev.params
    && isEnumBody prev.ty && isEnumBody b.ty
    , Just canon <- siblingEnumOwner prev.ty =
      { binding: b { ty = collectEnumMembers canon [prev.ty, b.ty] }, canon: Just canon }
  | not b.typeOnly = { binding: b { ty = Values.merge prev.ty b.ty }, canon: Nothing }
  | otherwise = { binding: b, canon: Nothing }

buildSiblingPublicIndex :: String -> Registry -> SiblingPublicIndex
buildSiblingPublicIndex modName registry = case Map.lookup modName registry of
  Nothing -> { bindings: [], typeMulti: Map.empty, valMulti: Map.empty, hasCanons: false }
  Just variants ->
    let ordered = A.sortWith (\t -> case t of Tuple _ v -> v.order) (Map.toUnfoldable variants :: Array (Tuple String Variant))
        pushEntry k b m = Map.alter (Just <<< case _ of
          Nothing -> List.Cons (Tuple k b) List.Nil
          Just xs -> List.Cons (Tuple k b) xs) b.name m
        step k acc b =
          if b.typeOnly then case Map.lookup b.name acc.types of
            Nothing -> acc
              { order = List.Cons { typeOnly: true, name: b.name } acc.order
              , types = Map.insert b.name b acc.types
              , typeEntries = pushEntry k b acc.typeEntries
              }
            Just prev ->
              let merged = mergeSiblingBinding prev b
                  canons' = case merged.canon of
                    Just c -> Map.insert b.name c acc.enumCanons
                    Nothing -> acc.enumCanons
              in acc
                { types = Map.insert b.name merged.binding acc.types
                , typeEntries = pushEntry k b acc.typeEntries
                , enumCanons = canons'
                }
          else case Map.lookup b.name acc.vals of
            Nothing -> acc
              { order = List.Cons { typeOnly: false, name: b.name } acc.order
              , vals = Map.insert b.name b acc.vals
              , valEntries = pushEntry k b acc.valEntries
              }
            Just prev ->
              let merged = mergeSiblingBinding prev b
              in acc
                { vals = Map.insert b.name merged.binding acc.vals
                , valEntries = pushEntry k b acc.valEntries
                }
        built = foldl (\st (Tuple k v) -> foldl (step k) st v.surface.public)
          { order: List.Nil, types: Map.empty, vals: Map.empty, typeEntries: Map.empty, valEntries: Map.empty, enumCanons: Map.empty } ordered
        hasCanons = not (Map.isEmpty built.enumCanons)
        finalize b = if not hasCanons || b.typeOnly then b else case Map.lookup b.name built.enumCanons of
          Just canon -> b { ty = reownEnumMembers canon b.ty }
          Nothing -> b
        bindings = A.mapMaybe (\k -> map finalize (Map.lookup k.name (if k.typeOnly then built.types else built.vals))) (A.fromFoldable (List.reverse built.order))
        keepMulti m = foldlWithIndex (\nm acc xs -> case xs of
          List.Cons _ (List.Cons _ _) -> Map.insert nm (A.fromFoldable (List.reverse xs)) acc
          _ -> acc) Map.empty m
    in { bindings, typeMulti: keepMulti built.typeEntries, valMulti: keepMulti built.valEntries, hasCanons }

siblingPublic :: String -> String -> Registry -> Array Binding
siblingPublic excludeId modName registry = case Map.lookup modName registry of
  Nothing -> []
  Just variants ->
    let full = reuseMapKeyObserved 7 registry modName (\r1 r2 _ -> sameSlot sameSurfacePtr modName r1 r2) (\r m -> buildSiblingPublicIndex m r)
    in if excludeId == "" then full.bindings
       else case Map.lookup excludeId variants of
         Nothing -> full.bindings
         Just excluded ->
           if full.hasCanons || A.null excluded.surface.public then
             if A.null excluded.surface.public then full.bindings
             else siblingPublicUncached excludeId modName registry
           else
             let exSplit = foldl (\st b ->
                   if b.typeOnly then st { types = Set.insert b.name st.types }
                   else st { vals = Set.insert b.name st.vals }) { types: Set.empty, vals: Set.empty } excluded.surface.public
                 firstMoved multiMap nameSet = any (\nm -> case Map.lookup nm multiMap of
                   Just entries -> case A.head entries of
                     Just (Tuple k _) -> k == excludeId
                     Nothing -> false
                   Nothing -> false) (Set.toUnfoldable nameSet :: Array String)
             in if firstMoved full.typeMulti exSplit.types || firstMoved full.valMulti exSplit.vals then
                  siblingPublicUncached excludeId modName registry
                else
                  let remerge entries =
                        let kept = A.mapMaybe (\(Tuple k b) -> if k == excludeId then Nothing else Just b) entries
                        in case A.uncons kept of
                          Nothing -> Nothing
                          Just { head, tail } -> Just (foldl (\prev b -> (mergeSiblingBinding prev b).binding) head tail)
                  in A.mapMaybe (\b ->
                       if b.typeOnly then
                         if not (Set.member b.name exSplit.types) then Just b
                         else case Map.lookup b.name full.typeMulti of
                           Nothing -> Nothing
                           Just entries -> remerge entries
                       else
                         if not (Set.member b.name exSplit.vals) then Just b
                         else case Map.lookup b.name full.valMulti of
                           Nothing -> Nothing
                           Just entries -> remerge entries) full.bindings

siblingPublicUncached :: String -> String -> Registry -> Array Binding
siblingPublicUncached excludeId modName registry = case Map.lookup modName registry of
  Nothing -> []
  Just variants ->
    let others = A.sortWith _.order (A.mapMaybe (\(Tuple k v) -> if k == excludeId then Nothing else Just v)
          (Map.toUnfoldable variants :: Array (Tuple String Variant)))
    in case others of
       [] -> []
       [only] | not (hasDupBinding only.surface.public) -> only.surface.public
       _ ->
         let step acc b =
               if b.typeOnly then case Map.lookup b.name acc.types of
                 Nothing -> acc { order = List.Cons { typeOnly: true, name: b.name } acc.order, types = Map.insert b.name b acc.types }
                 Just prev ->
                   let merged = mergeSiblingBinding prev b
                       canons' = case merged.canon of
                         Just c -> Map.insert b.name c acc.enumCanons
                         Nothing -> acc.enumCanons
                   in acc { types = Map.insert b.name merged.binding acc.types, enumCanons = canons' }
               else case Map.lookup b.name acc.vals of
                 Nothing -> acc { order = List.Cons { typeOnly: false, name: b.name } acc.order, vals = Map.insert b.name b acc.vals }
                 Just prev ->
                   let merged = mergeSiblingBinding prev b
                   in acc { vals = Map.insert b.name merged.binding acc.vals }
             built = foldl (\st v -> foldl step st v.surface.public) { order: List.Nil, types: Map.empty, vals: Map.empty, enumCanons: Map.empty } others
             hasCanons = not (Map.isEmpty built.enumCanons)
             finalize b = if not hasCanons || b.typeOnly then b else case Map.lookup b.name built.enumCanons of
               Just canon -> b { ty = reownEnumMembers canon b.ty }
               Nothing -> b
         in A.mapMaybe (\k -> map finalize (Map.lookup k.name (if k.typeOnly then built.types else built.vals))) (A.fromFoldable (List.reverse built.order))
  where
  hasDupBinding xs =
    let split = A.partition _.typeOnly xs
    in Names.hasDuplicate (map _.name split.yes) || Names.hasDuplicate (map _.name split.no)

reopenedDefinitionsForSlots :: Set.Set String -> Registry -> Array Binding
reopenedDefinitionsForSlots slots registry
  | Set.isEmpty slots = []
  | otherwise =
      foldl (\acc slot -> case Map.lookup slot registry of
        Just variants | Map.size variants > 1 ->
          let byAttrs = foldlWithIndex (\k m v -> Map.alter (Just <<< case _ of
                Nothing -> Map.singleton k v
                Just g -> Map.insert k v g) v.attributes m) Map.empty variants
          in foldl (\acc2 matching ->
               if Map.size matching <= 1 then acc2
               else
                 let ordered = A.sortWith _.order (A.fromFoldable matching)
                 in if not (hasCrossVariantMerge ordered) then acc2
                    else acc2 <> (collectVariantsWithUpdates matching).updatedDefs) acc byAttrs
        _ -> acc) [] (Set.toUnfoldable slots :: Array String)

allReopenedDefinitions :: Registry -> Array Binding
allReopenedDefinitions registry =
  foldlWithIndex (\_ acc variants ->
    if Map.size variants <= 1 then acc
    else
      let byAttrs = foldlWithIndex (\k m v -> Map.alter (Just <<< case _ of
            Nothing -> Map.singleton k v
            Just g -> Map.insert k v g) v.attributes m) Map.empty variants
      in foldl (\acc2 matching ->
           if Map.size matching <= 1 then acc2
           else
             let ordered = A.sortWith _.order (A.fromFoldable matching)
             in if not (hasCrossVariantMerge ordered) then acc2
                else acc2 <> (collectVariantsWithUpdates matching).updatedDefs) acc byAttrs) [] registry

hasCrossVariantMerge :: Array Variant -> Boolean
hasCrossVariantMerge ordered =
  let addNames i acc v =
        let step st b =
              let st1 = if not b.typeOnly && isClassObject b.ty
                        then st { classes = Map.insertWith (\old _ -> old) b.name i st.classes }
                        else st
                  st2 = if b.typeOnly && not b.isInterface && A.null b.params
                        then st1 { nonIfaceTypes = Map.insert b.name (case Map.lookup b.name st1.nonIfaceTypes of
                                     Nothing -> i
                                     Just j -> if j == i then i else -1) st1.nonIfaceTypes }
                        else st1
              in if b.typeOnly && b.isInterface
                 then st2 { ifaces = Map.insert b.name (case Map.lookup b.name st2.ifaces of
                              Nothing -> i
                              Just j -> if j == i then i else -1) st2.ifaces }
                 else st2
        in foldl step acc v.surface.public
      nameInfo = foldl (\acc (Tuple i v) -> addNames i acc v)
        { classes: Map.empty, ifaces: Map.empty, nonIfaceTypes: Map.empty } (A.mapWithIndex Tuple ordered)
      hasMultiIface = any (\idx -> idx == -1) nameInfo.ifaces
      hasMultiNonIface = any (\idx -> idx == -1) nameInfo.nonIfaceTypes
      hasClsIface = not (Map.isEmpty nameInfo.classes) && not (Map.isEmpty nameInfo.ifaces)
        && any (\(Tuple nm clsIdx) -> case Map.lookup nm nameInfo.ifaces of
             Just ifaceIdx -> ifaceIdx == -1 || ifaceIdx /= clsIdx
             Nothing -> false) (Map.toUnfoldable nameInfo.classes :: Array (Tuple String Int))
  in hasMultiIface || hasMultiNonIface || hasClsIface

isEnumBody :: Type -> Boolean
isEnumBody (TEnumMember _ _ _ _) = true
isEnumBody (TUnion ts) = not (A.null ts) && A.all (\t -> case t of
  TEnumMember _ _ _ _ -> true
  _ -> false) ts
isEnumBody _ = false

reownEnumMembers :: String -> Type -> Type
reownEnumMembers canon = case _ of
  TEnumMember _ member info base -> TEnumMember canon member info base
  TUnion ts -> TUnion (map (reownEnumMembers canon) ts)
  TObject fs -> TObject (map (\f -> case f.ty of
    TEnumMember _ member info base -> f { ty = TEnumMember canon member info base }
    _ -> f) fs)
  other -> other

collectEnumMembers :: String -> Array Type -> Type
collectEnumMembers canon bodies =
  let one acc t = case t of
        TEnumMember _ member info base ->
          if A.any (\x -> case x of
               TEnumMember _ m _ _ -> m == member
               _ -> false) acc
          then acc
          else A.snoc acc (TEnumMember canon member info base)
        TUnion ts -> foldl one acc ts
        _ -> acc
      members = foldl one [] bodies
  in case members of
       [single] -> single
       many -> TUnion many

isClassObject :: Type -> Boolean
isClassObject (TObject fs) = A.any isClassKey fs
isClassObject _ = false

mergeBindingLists :: Array Binding -> Array Binding -> Array Binding
mergeBindingLists left right =
  let hasIfaces = A.any _.isInterface left && A.any _.isInterface right
      priorVals = foldl (\m item -> if not item.typeOnly then Map.insert item.name item m else m) Map.empty left
      hasSharedVals = not (Map.isEmpty priorVals) && A.any (\item -> not item.typeOnly && Map.member item.name priorVals) right
  in if not hasIfaces && not hasSharedVals then left <> right
     else
       let priorIfaces = foldl (\m item -> if item.isInterface then Map.insert item.name item m else m) Map.empty left
           addedIfaces = foldl (\s item -> if item.isInterface then Set.insert item.name s else s) Set.empty right
           addedVals = foldl (\s item -> if not item.typeOnly then Set.insert item.name s else s) Set.empty right
           mergeItem item
             | item.isInterface, Just other <- Map.lookup item.name priorIfaces
             , map _.name item.params == map _.name other.params =
                 item { ty = TIntersection [other.ty, item.ty] }
             | not item.typeOnly, Just other <- Map.lookup item.name priorVals =
                 item { ty = Values.merge other.ty item.ty }
             | otherwise = item
           keepLeft item =
             not (item.isInterface && Set.member item.name addedIfaces)
               && not (not item.typeOnly && Set.member item.name addedVals)
       in A.filter keepLeft left <> map mergeItem right

mergeOrigin :: Origin -> Origin -> Origin
mergeOrigin old val =
  let ns = if old.namespace /= "" then old.namespace else val.namespace
      members
        | A.null val.members = old.members
        | A.null old.members = val.members
        | otherwise = mergeBindingLists old.members val.members
  in old { namespace = ns, members = members }

mergeVariant :: Surface -> Variant -> Surface
mergeVariant a { surface: b } =
  let classNames pub = Set.fromFoldable (A.mapMaybe (\v -> if not v.typeOnly && isClassObject v.ty then Just v.name else Nothing) pub)
      defRef item = case item.ty of
        TNamed _ ref _ -> Just ref
        _ -> Nothing
      defBody defMap item = case defRef item of
        Just ref -> fromMaybe item.ty (Map.lookup ref defMap)
        Nothing -> item.ty
      joined = mergeBindingLists
      defs0 = a.definitions <> b.definitions
      aIfaces = A.any _.isInterface a.public
      bIfaces = A.any _.isInterface b.public
      mergeClassWith clsSide clsDefs ifaceSide ifaceDefs =
        let classes = classNames clsSide
            clsTypes = foldl (\m c -> if c.typeOnly && not c.isInterface && Set.member c.name classes then Map.insert c.name c m else m) Map.empty clsSide
            clsDefMap = foldl (\m d -> if Map.member d.name m then m else Map.insert d.name d.ty m) Map.empty clsDefs
            ifaceDefMap = foldl (\m d -> if Map.member d.name m then m else Map.insert d.name d.ty m) Map.empty ifaceDefs
            step acc item = case Map.lookup item.name clsTypes of
              Just cls | item.typeOnly && item.isInterface && map _.name cls.params == map _.name item.params ->
                case defRef cls of
                  Just clsRef ->
                    let mergedTy = mergeFields (defBody clsDefMap cls) (defBody ifaceDefMap item)
                        updates1 = Map.insert clsRef mergedTy acc.updates
                        updates2 = case defRef item of
                          Just ifaceRef -> Map.insert ifaceRef mergedTy updates1
                          Nothing -> updates1
                    in { updates: updates2, dropped: Set.insert item.name acc.dropped }
                  Nothing -> acc
              _ -> acc
        in if Set.isEmpty classes then { updates: Map.empty, dropped: Set.empty }
           else foldl step { updates: Map.empty, dropped: Set.empty } ifaceSide
      fromB = if bIfaces then mergeClassWith a.public a.definitions b.public b.definitions else { updates: Map.empty, dropped: Set.empty }
      fromA = if aIfaces then mergeClassWith b.public b.definitions a.public a.definitions else { updates: Map.empty, dropped: Set.empty }
      updates = Map.union fromB.updates fromA.updates
      aPub = if Set.isEmpty fromA.dropped then a.public else A.filter (\x -> not (x.typeOnly && x.isInterface && Set.member x.name fromA.dropped)) a.public
      bPub = if Set.isEmpty fromB.dropped then b.public else A.filter (\x -> not (x.typeOnly && x.isInterface && Set.member x.name fromB.dropped)) b.public
      defs = if Map.isEmpty updates then defs0 else A.mapMaybe (\d ->
        if CU.take 6 d.name == "@base#" && Map.member (CU.drop 6 d.name) updates then Nothing
        else Just (case Map.lookup d.name updates of
          Just ty -> d { ty = ty }
          Nothing -> d)) defs0
  in { shorthand: false, public: joined aPub bPub, definitions: defs
     , origins: Map.unionWith mergeOrigin a.origins b.origins, locals: a.locals <> b.locals
     , renamed: Map.union a.renamed b.renamed }

-- Linear-time merge of multiple variants of an ambient module.
-- Preserves exact mergeVariant semantics without O(K^2 * N) array copying
-- or linear definition scans.
collectVariantsWithUpdates :: Map.Map String Variant -> { surface :: Surface, updatedDefs :: Array Binding }
collectVariantsWithUpdates variants =
  let ordered = if Map.size variants <= 1 then A.fromFoldable variants
                else A.sortWith _.order (A.fromFoldable variants)
  in case A.uncons ordered of
    Nothing -> { surface: emptySurface, updatedDefs: [] }
    Just { head: single, tail: [] } ->
      let s = single.surface
          out = if s.shorthand
                then s { shorthand = true, public = A.filter (\b -> b.name == "default" || b.name == "=") s.public }
                else s
      in { surface: out, updatedDefs: [] }
    Just { head: first, tail: rest } ->
      let -- Check in O(total public items) whether any class name in one variant
          -- collides with an interface name in another variant.
          addNames i acc v =
            let step st b =
                  let st1 = if not b.typeOnly && isClassObject b.ty
                            then st { classes = Map.insertWith (\old _ -> old) b.name i st.classes }
                            else st
                      st2 = if b.typeOnly && not b.isInterface && A.null b.params
                            then st1 { nonIfaceTypes = Map.insert b.name (case Map.lookup b.name st1.nonIfaceTypes of
                                         Nothing -> i
                                         Just j -> if j == i then i else -1) st1.nonIfaceTypes }
                            else st1
                  in if b.typeOnly && b.isInterface
                     then st2 { ifaces = Map.insert b.name (case Map.lookup b.name st2.ifaces of
                                  Nothing -> i
                                  Just j -> if j == i then i else -1) st2.ifaces }
                     else st2
            in foldl step acc v.surface.public
          nameInfo = foldl (\acc (Tuple i v) -> addNames i acc v)
            { classes: Map.empty, ifaces: Map.empty, nonIfaceTypes: Map.empty } (A.mapWithIndex Tuple ordered)
          hasMultiIfaceCollision = any (\idx -> idx == -1) nameInfo.ifaces
          hasMultiNonIfaceCollision = any (\idx -> idx == -1) nameInfo.nonIfaceTypes
          hasClassIfaceCollision =
            not (Map.isEmpty nameInfo.classes) && not (Map.isEmpty nameInfo.ifaces)
              && any (\(Tuple nm clsIdx) -> case Map.lookup nm nameInfo.ifaces of
                   Just ifaceIdx -> ifaceIdx == -1 || ifaceIdx /= clsIdx
                   Nothing -> false) (Map.toUnfoldable nameInfo.classes :: Array (Tuple String Int))
          insertAbsent :: forall v. String -> Map.Map String v -> v -> Map.Map String v
          insertAbsent k acc val = if Map.member k acc then acc else Map.insert k val acc
          insertOrigin k acc val = case Map.lookup k acc of
            Nothing -> Map.insert k val acc
            Just old -> Map.insert k (mergeOrigin old val) acc
          origins = foldl (\acc v -> foldlWithIndex insertOrigin acc v.surface.origins) first.surface.origins rest
          renamed = foldl (\acc v -> foldlWithIndex insertAbsent acc v.surface.renamed) first.surface.renamed rest
          locals = A.concatMap (_.locals <<< _.surface) ordered
          allDefs0 = A.concatMap (_.definitions <<< _.surface) ordered
          classMerge =
            if not hasClassIfaceCollision && not hasMultiIfaceCollision && not hasMultiNonIfaceCollision then
              { defs: allDefs0, updatedDefs: [], droppedByVar: Map.empty, enumCanons: Map.empty }
            else
              let defRef item = case item.ty of
                    TNamed _ ref _ -> Just ref
                    _ -> Nothing
                  defMap0 = foldl (\m d -> if Map.member d.name m then m else Map.insert d.name d.ty m) Map.empty allDefs0
                  -- Collect class type bindings per variant (index -> Map name Binding).
                  clsTypeMap = if not hasClassIfaceCollision then Map.empty else foldl (\m (Tuple i v) ->
                    let clsNames = Set.fromFoldable (A.mapMaybe (\b -> if not b.typeOnly && isClassObject b.ty then Just b.name else Nothing) v.surface.public)
                    in if Set.isEmpty clsNames then m
                       else foldl (\m2 b ->
                         if b.typeOnly && not b.isInterface && Set.member b.name clsNames && not (Map.member b.name m2)
                         then Map.insert b.name { idx: i, binding: b } m2
                         else m2) m v.surface.public) Map.empty (A.mapWithIndex Tuple ordered)
                  stepVar st (Tuple i v) =
                    foldl (\acc item -> case Map.lookup item.name clsTypeMap of
                      Just cls | cls.idx /= i && item.typeOnly && item.isInterface
                        && map _.name cls.binding.params == map _.name item.params ->
                          case defRef cls.binding of
                            Just clsRef ->
                              let curClsTy = fromMaybe cls.binding.ty (Map.lookup clsRef acc.defMap)
                                  ifaceTy = case defRef item of
                                    Just r -> fromMaybe item.ty (Map.lookup r acc.defMap)
                                    Nothing -> item.ty
                                  mergedTy = if cls.idx < i then mergeFields curClsTy ifaceTy else mergeFields ifaceTy curClsTy
                                  dm1 = Map.insert clsRef mergedTy acc.defMap
                                  up1 = Map.insert clsRef mergedTy acc.updates
                                  dm2 = case defRef item of
                                    Just r -> Map.insert r mergedTy dm1
                                    Nothing -> dm1
                                  up2 = case defRef item of
                                    Just r -> Map.insert r mergedTy up1
                                    Nothing -> up1
                                  dr' = Map.alter (Just <<< case _ of
                                    Nothing -> Set.singleton item.name
                                    Just s -> Set.insert item.name s) i acc.dropped
                              in { defMap: dm2, updates: up2, dropped: dr' }
                            Nothing -> acc
                      _ -> acc) st v.surface.public
                  res0 = if not hasClassIfaceCollision
                         then { defMap: defMap0, updates: Map.empty, dropped: Map.empty }
                         else foldl stepVar { defMap: defMap0, updates: Map.empty, dropped: Map.empty } (A.mapWithIndex Tuple ordered)
                  ifaceUpdates = if not hasMultiIfaceCollision then res0.updates else
                    let groups = foldl (\m (Tuple _ v) ->
                          foldl (\m2 item ->
                            if item.typeOnly && item.isInterface && Map.lookup item.name nameInfo.ifaces == Just (-1)
                               && not (Map.member item.name clsTypeMap)
                            then case defRef item of
                              Just r -> case Map.lookup r defMap0 of
                                Just body -> Map.alter (Just <<< case _ of
                                  Nothing -> { params: map _.name item.params, refs: [r], bodies: [body] }
                                  Just g | g.params == map _.name item.params && not (A.elem r g.refs) ->
                                    g { refs = A.snoc g.refs r, bodies = A.snoc g.bodies body }
                                  Just g -> g) item.name m2
                                Nothing -> m2
                              Nothing -> m2
                            else m2) m v.surface.public) Map.empty (A.mapWithIndex Tuple ordered)
                    in foldl (\up g ->
                         case A.uncons g.refs of
                           Just { head: canon, tail: rest } | not (A.null rest) ->
                             let flattenI = case _ of
                                   TIntersection ps -> A.concatMap flattenI ps
                                   other -> [other]
                                 flatBodies = A.concatMap flattenI g.bodies
                                 isObj = case _ of
                                   TObject _ -> true
                                   _ -> false
                                 objFields = case _ of
                                   TObject fs -> fs
                                   _ -> []
                                 maybeFinite = case _ of
                                   TLiteral _ _ -> true
                                   TBoolean -> true
                                   TNull -> true
                                   TUndefined -> true
                                   TUnion _ -> true
                                   TNever -> true
                                   _ -> false
                                 canPreMerge = A.all isObj flatBodies
                                   && not (A.any (A.any (\f -> maybeFinite f.ty) <<< objFields) (A.drop 1 flatBodies))
                                 combined = if canPreMerge
                                            then TObject (mergeFieldsAll (A.concatMap objFields flatBodies))
                                            else TIntersection flatBodies
                                 aliasTarget = TNamed (-1) canon (map (\p -> { at: -1, ty: TNamed (-1) p [] }) g.params)
                             in foldl (\u r -> Map.insert r aliasTarget u) (Map.insert canon combined up) rest
                           _ -> up) res0.updates groups
                  enumRef item = case item.ty of
                    TNamed _ r _ -> Just r
                    TEnumMember owner _ _ _ -> Just owner
                    TUnion ts -> case A.head ts of
                      Just (TEnumMember owner _ _ _) -> Just owner
                      _ -> Nothing
                    _ -> Nothing
                  enumResult = if not hasMultiNonIfaceCollision then { updates: ifaceUpdates, canons: Map.empty, extraDefs: [] } else
                    let groups = foldl (\m (Tuple _ v) ->
                          foldl (\m2 item ->
                            if item.typeOnly && not item.isInterface && A.null item.params
                               && Map.lookup item.name nameInfo.nonIfaceTypes == Just (-1)
                            then case enumRef item of
                              Just r ->
                                let body = fromMaybe item.ty (Map.lookup r defMap0)
                                in if isEnumBody body then Map.alter (Just <<< case _ of
                                     Nothing -> { refs: [r], bodies: [body] }
                                     Just g | not (A.elem r g.refs) ->
                                       g { refs = A.snoc g.refs r, bodies = A.snoc g.bodies body }
                                     Just g -> g) item.name m2
                                   else m2
                              Nothing -> m2
                            else m2) m v.surface.public) Map.empty (A.mapWithIndex Tuple ordered)
                    in foldlWithIndex (\nm acc g ->
                         case A.head g.refs of
                           Just canon | A.length g.refs >= 2 ->
                             let combined = collectEnumMembers canon g.bodies
                                 up' = foldl (\u r -> Map.insert r combined u) acc.updates g.refs
                                 missing = A.mapMaybe (\r ->
                                   if Map.member r defMap0 then Nothing
                                   else Just { name: r, ty: combined, params: [], origin: FixedLiteral, isInterface: false, typeOnly: true }) g.refs
                             in { updates: up', canons: Map.insert nm { canon, combined } acc.canons, extraDefs: acc.extraDefs <> missing }
                           _ -> acc) { updates: ifaceUpdates, canons: Map.empty, extraDefs: [] } groups
                  allUpdates = enumResult.updates
                  defs0 = if Map.isEmpty allUpdates then allDefs0 else A.mapMaybe (\d ->
                    if CU.take 6 d.name == "@base#" && Map.member (CU.drop 6 d.name) res0.updates then Nothing
                    else Just (case Map.lookup d.name allUpdates of
                      Just ty -> d { ty = ty }
                      Nothing -> d)) allDefs0
                  defs' = if A.null enumResult.extraDefs then defs0 else defs0 <> enumResult.extraDefs
                  updDefs = if Map.isEmpty allUpdates then []
                            else A.filter (\d -> Map.member d.name allUpdates) defs'
              in { defs: defs', updatedDefs: updDefs, droppedByVar: res0.dropped, enumCanons: enumResult.canons }
          pubOf i v = case Map.lookup i classMerge.droppedByVar of
            Nothing -> v.surface.public
            Just dropSet -> A.filter (\x -> not (x.typeOnly && x.isInterface && Set.member x.name dropSet)) v.surface.public
          scanMeta = foldl (\st (Tuple i v) ->
            foldl (\acc (Tuple j b) ->
              let st1 = if b.isInterface
                        then acc { lastIface = Map.insert b.name (Tuple i j) acc.lastIface }
                        else acc
                  st2 = if b.typeOnly && not b.isInterface && Map.member b.name classMerge.enumCanons
                        then st1 { lastEnum = Map.insert b.name (Tuple i j) st1.lastEnum }
                        else st1
              in if not b.typeOnly
                 then let multi' = if Map.member b.name st2.lastVal
                                   then Set.insert b.name st2.multiVals
                                   else st2.multiVals
                      in st2 { lastVal = Map.insert b.name (Tuple i j) st2.lastVal, multiVals = multi' }
                 else st2) st (A.mapWithIndex Tuple (pubOf i v)))
            { lastIface: Map.empty, lastEnum: Map.empty, lastVal: Map.empty, multiVals: Set.empty } (A.mapWithIndex Tuple ordered)
          public =
            if Map.isEmpty scanMeta.lastIface && Map.isEmpty scanMeta.lastEnum && Set.isEmpty scanMeta.multiVals
            then A.concatMap (\(Tuple i v) -> pubOf i v) (A.mapWithIndex Tuple ordered)
            else
              let stepVar st (Tuple i v) =
                    let stepItem acc (Tuple j b)
                          | b.isInterface =
                              let merged = case Map.lookup b.name st.prior of
                                    Just other | map _.name b.params == map _.name other.params ->
                                      b { ty = case other.ty of
                                            TIntersection ps -> TIntersection (A.snoc ps b.ty)
                                            _ -> TIntersection [other.ty, b.ty] }
                                    _ -> b
                                  nextPrior' = Map.insert b.name merged acc.nextPrior
                                  out' = if Map.lookup b.name scanMeta.lastIface == Just (Tuple i j)
                                         then List.Cons merged acc.out
                                         else acc.out
                              in acc { nextPrior = nextPrior', out = out' }
                          | b.typeOnly && not b.isInterface
                          , Just entry <- Map.lookup b.name classMerge.enumCanons =
                              let out' = if Map.lookup b.name scanMeta.lastEnum == Just (Tuple i j)
                                         then List.Cons (b { ty = entry.combined }) acc.out
                                         else acc.out
                              in acc { out = out' }
                          | not b.typeOnly && Set.member b.name scanMeta.multiVals =
                              let rawMerged = case Map.lookup b.name acc.priorVal of
                                    Just other -> b { ty = Values.merge other.ty b.ty }
                                    Nothing -> b
                                  merged = case Map.lookup b.name classMerge.enumCanons of
                                    Just entry -> rawMerged { ty = reownEnumMembers entry.canon rawMerged.ty }
                                    Nothing -> rawMerged
                                  priorVal' = Map.insert b.name merged acc.priorVal
                                  out' = if Map.lookup b.name scanMeta.lastVal == Just (Tuple i j)
                                         then List.Cons merged acc.out
                                         else acc.out
                              in acc { priorVal = priorVal', out = out' }
                          | otherwise = acc { out = List.Cons b acc.out }
                        res = foldl stepItem { nextPrior: st.prior, priorVal: st.priorVal, out: st.out } (A.mapWithIndex Tuple (pubOf i v))
                    in { prior: res.nextPrior, priorVal: res.priorVal, out: res.out }
                  final = foldl stepVar { prior: Map.empty, priorVal: Map.empty, out: List.Nil } (A.mapWithIndex Tuple ordered)
              in A.fromFoldable (List.reverse final.out)
          pubOut = if first.surface.shorthand
                   then A.filter (\b -> b.name == "default" || b.name == "=") public
                   else public
      in { surface: { shorthand: first.surface.shorthand, public: pubOut, definitions: classMerge.defs, origins, locals, renamed }
         , updatedDefs: classMerge.updatedDefs }

-- A bodyless first declaration makes the whole module untyped.
-- A later shorthand cannot erase an earlier block's signatures.
collectVariants :: Map.Map String Variant -> Surface
collectVariants variants = (collectVariantsWithUpdates variants).surface

-- A barrel can expose an interface owned by another file. Resolve its
-- declaration identity from the completed graph before rechecking any
-- importer, including files that import the original declaration directly.
type Routes =
  { additions :: Map.Map String (Array Binding)
  , enums :: Map.Map String (Array Binding)
  , conflicts :: Map.Map String Int
  , targets :: Map.Map String String
  , links :: Definitions }

emptyRoutes :: Routes
emptyRoutes = { additions: Map.empty, enums: Map.empty, conflicts: Map.empty, targets: Map.empty, links: Map.empty }

route :: (String -> Maybe Surface) -> Registry -> Routes
route findModule registry = foldl owner emptyRoutes (Map.toUnfoldable registry :: Array (Tuple String (Map.Map String Variant)))
  where
  isNamespace (TNamed _ "@namespace" _) = true
  isNamespace _ = false
  enumeration b = case b.ty of
    TObject fields -> not b.typeOnly && enumName fields /= Nothing
    _ -> false
  insertFirst k v m = if Map.member k m then m else Map.insert k v m
  owner routes (Tuple slot parts)
    | CU.take 14 slot == "@augmentation#", key <- CU.drop 14 slot
    , Just base <- findModule key =
        let prefix = "#" <> key <> "#"
            prefixLen = CU.length prefix
            renamedSet = Set.fromFoldable (Map.values base.renamed)
            baseInfo = foldl (\st b ->
              let ns' = if b.typeOnly && isNamespace b.ty then Set.insert b.name st.nsTypeOnly else st.nsTypeOnly
                  to' = if b.typeOnly then Set.insert b.name st.typeOnly else st.typeOnly
                  en' = if enumeration b then Set.insert b.name st.enums else st.enums
                  orig0 = if b.typeOnly then insertFirst b.name b st.originals else st.originals
              in { nsTypeOnly: ns', typeOnly: to', enums: en', originals: orig0 })
              { nsTypeOnly: Set.empty, typeOnly: Set.empty, enums: Set.empty, originals: Map.empty }
              base.public
            originals = foldl (\m b -> case Map.lookup b.name base.origins of
              Just entry -> foldl (\m2 member ->
                if member.typeOnly then insertFirst (b.name <> "." <> member.name) (member { name = b.name <> "." <> member.name }) m2
                else m2) m entry.members
              Nothing -> m) baseInfo.originals base.public
        in foldl (extendPart key prefix prefixLen base renamedSet baseInfo originals) routes (Map.toUnfoldable parts :: Array (Tuple String Variant))
    | otherwise = routes
  extendPart key prefix prefixLen base renamedSet baseInfo originals routes (Tuple id { surface: part }) =
    let partEnumSet = foldl (\s b -> if enumeration b then Set.insert b.name s else s) Set.empty part.public
        partDefsByName = foldl (\m b -> insertFirst b.name b m) Map.empty part.definitions
        conflict acc added =
          let explicit = Set.member added.name renamedSet
              local = key <> "#" <> added.name
              target = case Map.lookup added.name base.origins of
                Just origin | not explicit -> origin.id
                _ -> local
              code = if explicit && not (enumeration added) then 2300 else 2567
              both = Map.insert target code (Map.insert (id <> "#" <> added.name) code acc.conflicts)
          in acc { conflicts = both }
        visit acc added
          | enumeration added
          , Just origin <- Map.lookup added.name base.origins, origin.namespace /= ""
          , Set.member added.name baseInfo.nsTypeOnly =
              acc { enums = Map.insert origin.id (A.filter (\b -> b.name == added.name) part.public) acc.enums }
          | enumeration added
          , Set.member added.name baseInfo.typeOnly
          , not (Set.member added.name baseInfo.enums) = conflict acc added
          | added.typeOnly, not (isNamespace added.ty)
          , not (Set.member added.name partEnumSet)
          , Set.member added.name baseInfo.enums = conflict acc added
          | added.isInterface, TNamed _ ref _ <- added.ty
          , CU.take prefixLen ref == prefix
          , Just original <- Map.lookup added.name originals
          , TNamed _ dest _ <- original.ty, CU.take 1 dest == "#"
          , Just fragment <- Map.lookup ("#" <> id <> "#" <> CU.drop prefixLen ref) partDefsByName
          , fragment.isInterface, map _.name original.params == map _.name fragment.params =
              -- Two separately augmented aliases can have different sets
              -- of members. Only share a definition across imports when
              -- the fragments all refer to a single augmentation target.
              let same a b = if a == b then a else ""
                  targets = Map.insertWith same dest ref acc.targets
                  link = AliasBody original.params original.ty 0 (-1) true
                  links = if dest == ref then acc.links else Map.insert ref link acc.links
                  additions = case Map.lookup dest targets of
                    Just "" -> Map.delete dest acc.additions
                    _ | dest == prefix <> added.name -> acc.additions
                    _ -> Map.insertWith (flip append) dest [fragment] acc.additions
              in acc { additions = additions, targets = targets, links = links }
          | otherwise = acc
    in foldl visit routes part.public

-- Export stars preserve the original declaration's location. Named
-- re-exports introduce an explicit alias with its own diagnostic site.
routeErrors :: Routes -> String -> Cursor -> Array Stmt -> List Namespace -> Array Diagnostic
routeErrors routes file cursor body spaces
  | Map.isEmpty routes.conflicts = []
  | otherwise =
      let report key at name = case Map.lookup (key <> "#" <> name) routes.conflicts of
            Just 2567 -> Just (diagnostic at 2567 "Enum declarations can only merge with namespace or other enum declarations.")
            Just code -> Just (diagnostic at code ("Duplicate identifier '" <> name <> "'."))
            _ -> Nothing
          declarations key nodes = A.mapMaybe (\m -> report key m.at m.name) (A.concatMap Members.declared nodes)
          block (Namespace n) = declarations (file <> "#" <> show n.at) n.body
          alias spec = report file (if S.lexeme (stream cursor) (spec.at + 1) == "as" then spec.at + 2 else spec.at) spec.local
          clauses = A.fromFoldable (history cursor).clauses
      in A.nubByEq (\a b -> a.at == b.at && a.code == b.code)
           (declarations file body <> A.concatMap block (A.fromFoldable spaces) <> A.mapMaybe alias (A.concatMap _.names clauses))

applyRoutes :: Routes -> Surface -> Surface
applyRoutes routes surface
  | Map.isEmpty routes.additions && Map.isEmpty routes.enums = surface
  | otherwise =
  let classValue key b = case b.ty of
        TObject fields -> not b.typeOnly && A.any (\f -> isClassKey f && case f.ty of
          TFunction _ _ (TNamed _ name _) -> key == name
          _ -> false) fields
        _ -> false
      extendType b
        | CU.take 6 b.name == "@base#" && Map.member (CU.drop 6 b.name) routes.additions = Nothing
        | otherwise = Just (case Map.lookup b.name routes.additions of
            Just additions | b.isInterface || A.any (classValue b.name) surface.public -> b { ty = foldl (\ty item -> mergeFields ty item.ty) b.ty additions }
            _ -> b)
      extendNamespace b = case Map.lookup b.name surface.origins of
        Just origin | TNamed _ "@namespace" _ <- b.ty, Just entries <- Map.lookup origin.id routes.enums ->
          map (\item -> item { name = b.name }) entries
        _ -> [b]
  in surface
      { definitions = if Map.isEmpty routes.additions then surface.definitions else A.mapMaybe extendType surface.definitions
      , public = if Map.isEmpty routes.enums then surface.public else A.concatMap extendNamespace surface.public }

mergeFields :: Type -> Type -> Type
mergeFields old additional = case old, additional of
  TObject own, TObject more ->
    let mbIdx = if A.length own >= 16 && A.length more >= 4 then Just (fieldIndexOf old) else Nothing
        fresh f = case findFieldIndexed mbIdx own f of
          Just _ -> false
          Nothing -> true
    in TObject (own <> A.filter fresh more)
  _, _ -> TIntersection [old, additional]

-- An exported class can be reopened by a module augmentation. Its
-- constructor, instance methods and prototype in the owner must see the
-- same interface that importing files see. Seed only matching declarations
-- in the owner's lexical scope. Shared definitions use qualified names.
localClasses :: String -> Array Exposed.Name -> Array Stmt -> Registry -> Definitions -> Definitions
localClasses key names body registry defs = case Map.lookup ("@augmentation#" <> key) registry of
  Nothing -> defs
  Just parts ->
    let exported = Exposed.index names
        extendClass scope (Class cls) | Exposed.allows exported cls.name Exposed.TypeName =
          let add ty (Tuple id { surface: part }) =
                case A.find (\b -> b.name == "#" <> id <> "#" <> cls.name) part.definitions of
                  Just item | item.isInterface, map _.name cls.params == map _.name item.params
                    , A.any (\b -> b.typeOnly && b.name == cls.name) part.public ->
                    Just (case ty of
                      Just prior -> mergeFields prior item.ty
                      Nothing -> item.ty)
                  _ -> ty
          in case foldl add Nothing (Map.toUnfoldable parts :: Array (Tuple String Variant)) of
            Just added ->
              -- The original field wins, and bind reports a conflict at
              -- the augmentation. Never compare positions across files.
              let own = Shape.members cls false []
                  extra field = not (A.any (sameField field) own)
                  fresh (TObject fields) = TObject (A.filter extra fields)
                  fresh (TIntersection parts') = TIntersection (map fresh parts')
                  fresh t = t
              in Map.insert cls.name (AliasBody cls.params (fresh added) cls.at 0 true) scope
            Nothing -> scope
        extendClass scope _ = scope
    in foldl extendClass defs body

-- An export assignment resolves to its symbol. A plain function, class
-- or value has no namespace to augment, even when it has properties.
invalidAssignment :: Surface -> Boolean
invalidAssignment surface = case Map.lookup "=" surface.origins of
  Just origin | origin.namespace == "" ->
    let enum b = case b.ty of
          TUnion ts | b.name == "=" && b.typeOnly, Just (TEnumMember _ _ _ _) <- A.head ts -> true
          TObject fs | b.name == "=" && not b.typeOnly -> enumName fs /= Nothing
          _ -> false
    in not (A.any enum surface.public)
  _ -> false

-- Keep value members on the assigned object and type members on its
-- namespace origin. The augmentation can be visited again on graph retry.
extendAssignment :: String -> String -> Surface -> Surface -> Surface
extendAssignment key id part base = case Map.lookup "=" base.origins of
  Just origin | not (invalidAssignment base) ->
    let own b = A.elem b.name part.locals && b.name /= "="
        additions = A.partition _.typeOnly (A.filter own part.public)
        kind b = case Map.lookup b.name part.origins of
          Just entry | entry.immutable -> ReadonlyKey
          _ -> NamedKey
        value b = { name: b.name, ty: b.ty, at: -1, numeric: false, optional: false, kind: kind b }
        fields = map value additions.no
        nested f = case f.ty of
          TObject _ | A.any (\b -> b.name == "@namespace#" <> f.name) part.public
            , Just extra <- A.find (\b -> b.name == f.name) fields -> f { ty = mergeFields f.ty extra.ty }
          _ -> f
        object = case A.find (\b -> b.name == "=" && not b.typeOnly) base.public of
          Just {ty: TObject fs} -> fs
          _ -> []
        extendValue b
          | b.name /= "=" || A.null fields = b
          | otherwise = case b.ty of
              TObject fs | not b.typeOnly -> b { ty = mergeFields (TObject (map nested fs)) (TObject fields) }
              TFunction _ _ _ | not b.typeOnly ->
                b { ty = TObject (A.cons ((value b) { name = "", kind = CallKey }) fields) }
              TNamed _ "@namespace" _ -> b { ty = TObject fields, typeOnly = false }
              _ -> b
        add members b =
          let actual = case A.find (\d -> d.name == "#" <> id <> "#" <> b.name) part.definitions of
                Just d | b.isInterface -> d.ty
                _ -> b.ty
              classMember f = f.name == b.name && case f.ty of
                TObject fs -> A.any isClassKey fs
                _ -> false
              present (TIntersection ts) = A.any present ts || sameType (TIntersection ts) actual
              present t = sameType t actual
              merge old = if present old.ty then old else old { ty = mergeFields old.ty actual }
          in case A.findIndex (\old -> old.name == b.name && old.typeOnly) members of
            Nothing -> A.snoc members (b { ty = actual })
            Just i | Just old <- A.index members i, b.isInterface && (old.isInterface || A.any classMember object)
              , map _.name old.params == map _.name b.params -> case A.modifyAt i merge members of
                Just updated -> updated
                Nothing -> members
            _ -> members
        merged = foldl add origin.members additions.yes
        -- Also merge augmented interfaces directly into the target namespace's
        -- existing qualified definitions referenced by functions inside `export =`.
        refUpdates = foldl (\acc b ->
          let actual = case A.find (\d -> d.name == "#" <> id <> "#" <> b.name) part.definitions of
                Just d | b.isInterface -> d.ty
                _ -> b.ty
              classMember f = f.name == b.name && case f.ty of
                TObject fs -> A.any isClassKey fs
                _ -> false
              refsOf (TNamed _ ref _) = if CU.take 1 ref == "#" then [ref] else []
              refsOf (TIntersection ts) = A.concatMap refsOf ts
              refsOf _ = []
          in case A.find (\old -> old.name == b.name && old.typeOnly) origin.members of
               Just old | b.isInterface && (old.isInterface || A.any classMember object)
                 , map _.name old.params == map _.name b.params ->
                   let nsKey = if origin.namespace == "" then [] else ["#" <> key <> "#" <> origin.namespace <> "." <> b.name]
                       keys = A.nub (refsOf old.ty <> nsKey)
                   in foldl (\m k -> Map.insertWith mergeFields k actual m) acc keys
               _ -> acc) Map.empty additions.yes
        patchDef d = case Map.lookup d.name refUpdates of
          Nothing -> d
          Just extraTy ->
            let present (TIntersection ts) = A.any present ts || sameType (TIntersection ts) extraTy
                present t = sameType t extraTy
            in if present d.ty then d else d { ty = mergeFields d.ty extraTy }
        -- Recursive references in each fragment need a shared target
        -- distinct from any private type of the same name in the file.
        prefix = "#" <> key <> "#assigned#"
        ordinary b = CU.take (CU.length prefix) b.name /= prefix
        qualify b = b { name = prefix <> b.name }
    in base { public = map extendValue base.public, origins = Map.insert "=" (origin { members = merged }) base.origins
            , definitions = map patchDef (A.filter ordinary base.definitions) <> map qualify merged }
  _ -> base

-- Keep the qualified definition shared by imports, constructor return
-- types and references in the declaring module. A graph retry starts
-- from the unextended surface and uses each augmentation exactly once.
extend :: String -> Registry -> Surface -> Surface
extend key registry surface = case Map.lookup ("@augmentation#" <> key) registry of
  Nothing -> surface
  Just parts ->
    let add base (Tuple id { surface: part }) =
          let prefix = "#" <> key <> "#"
              named name b = b.name == name
              classValue name b = named name b && not b.typeOnly && case b.ty of
                TObject fields -> A.any isClassKey fields
                _ -> false
              definition b | CU.take (CU.length prefix) b.name /= prefix = b
              definition b =
                let name = CU.drop (CU.length prefix) b.name
                    exported item = named name item && item.typeOnly
                in case A.find (named ("#" <> id <> "#" <> name)) part.definitions of
                  -- An explicit export list can leave the matching
                  -- interface private to the augmentation.
                  Just item | item.isInterface && A.any exported base.public && A.any exported part.public
                    , b.isInterface || A.any (classValue name) base.public
                    , map _.name b.params == map _.name item.params ->
                      b { ty = mergeFields b.ty item.ty }
                  _ -> b
              extra b = case b.ty of
                TObject own | not b.typeOnly, Just item <- A.find (\c -> not c.typeOnly && named b.name c) part.public
                  , TObject fields <- item.ty, A.any (named ("@namespace#" <> b.name)) part.public ->
                    b { ty = mergeFields (TObject own) (TObject (A.filter isNamed fields)) }
                _ -> b
              -- New declarations in a module augmentation are visible to
              -- imports of that module. Export lists cannot turn private
              -- declarations from the containing file into new members.
              declared b = A.elem b.name part.locals || case A.head (split (Pattern ".") b.name) of
                Just root -> A.elem root part.locals && A.any (named ("@namespace#" <> root)) part.public
                _ -> false
              fresh b = b.name /= "default" && b.name /= "=" && declared b
                && not (A.any (\old -> old.name == b.name && old.typeOnly == b.typeOnly) base.public)
              -- Keep a newly exported interface separate from a private
              -- declaration of the same name. Nested declarations use
              -- their own namespace's lexical key as well.
              distinct b
                | b.typeOnly && b.isInterface, TNamed at ref args <- b.ty
                , CU.take (CU.length prefix) ref == prefix
                , ref /= prefix <> b.name || A.any (named ref) base.definitions =
                    b { ty = TNamed at ("#" <> id <> "#" <> CU.drop (CU.length prefix) ref) args }
                | otherwise = b
              added = map distinct (A.filter fresh part.public)
              definitionFor b
                | b.typeOnly && b.isInterface, TNamed _ ref _ <- b.ty, ref == prefix <> b.name
                , Just item <- A.find (named ("#" <> id <> "#" <> b.name)) part.definitions =
                    Just (item { name = ref })
                | otherwise = Nothing
              origin acc b = case Map.lookup b.name part.origins of
                Just item | not (Map.member b.name acc) ->
                  Map.insert b.name (item { members = map distinct item.members }) acc
                _ -> acc
          in if Map.member "=" base.origins then extendAssignment key id part base
             else base { definitions = map definition base.definitions <> A.mapMaybe definitionFor added
                       , public = map extra base.public <> added
                       , origins = foldl origin base.origins added }
    in foldl add surface (Map.toUnfoldable parts :: Array (Tuple String Variant))

-- Named ambient modules can also contribute exports via export lists.
extendDeclared :: String -> Registry -> Surface -> Surface
extendDeclared key registry surface = case Map.lookup ("@augmentation#" <> key) registry of
  Nothing -> surface
  Just parts ->
    let add base { surface: part } =
          let fresh b = not (A.any (\old -> old.name == b.name && old.typeOnly == b.typeOnly) base.public)
          in base { public = base.public <> A.filter fresh part.public
                  , origins = Map.union base.origins part.origins }
        linked = extend key registry surface
    in if linked.shorthand || Map.member "=" linked.origins then linked else foldl add linked parts

bind :: Maybe String -> Pass -> Boolean -> CheckFlags -> String -> Definitions -> Cursor -> Namespace ->
  Array Binding -> Array Binding -> Array Edge ->
  { name :: String, id :: String, surface :: Surface, bindings :: Array Binding, globals :: Array Binding, merge :: Set.Set String, errors :: Array Diagnostic }
bind = bindWith Nothing

bindWith :: Maybe { values :: Array Binding, seed :: ValueSeed, globalNames :: Names.Index Unit } ->
  Maybe String -> Pass -> Boolean -> CheckFlags -> String -> Definitions -> Cursor -> Namespace ->
  Array Binding -> Array Binding -> Array Edge ->
  { name :: String, id :: String, surface :: Surface, bindings :: Array Binding, globals :: Array Binding, merge :: Set.Set String, errors :: Array Diagnostic }
bindWith _ _ _ _ _ file _ _ (Namespace n) _ _ _ | n.open < 0 =
  { name: CU.drop 8 n.name, id: file <> "#" <> show n.at, surface: emptySurface { shorthand = true }
  , bindings: [], globals: [], merge: Set.empty, errors: [] }
bindWith mbAmbSeed target pass checking strict file shared cursor (Namespace n) outer imports edges =
  let id = file <> "#" <> show n.at
      name = CU.drop 8 n.name
      queries = (history cursor).cold.queries
      fullOuter _ = case mbAmbSeed of
        Just av -> av.values <> outer
        Nothing -> outer
      -- The augmentation has its own declaration scope. A member can
      -- shadow an import of that same member in the surrounding file.
      hasGlobalChild = any (\(Namespace c) -> c.name == "global") n.children
      extra = Namespaces.augmentations true pass id shared queries strict (if hasGlobalChild then fullOuter unit else outer) imports n.body n.children
      localSpaces = Set.fromFoldable (map (\(Namespace c) -> c.name) (A.fromFoldable extra.local))
      declared = Set.union (Set.fromFoldable (map _.name (A.concatMap Members.declared n.body))) localSpaces
      shadowed b = Set.member b.name declared || (not (Set.isEmpty localSpaces) && case A.head (split (Pattern ".") b.name) of
        Just root -> Set.member root localSpaces
        Nothing -> false)
      useAmbSeed = Set.isEmpty localSpaces
      effAmbSeed = if useAmbSeed then mbAmbSeed else Nothing
      active = A.filter (not <<< shadowed) (if useAmbSeed then outer else fullOuter unit) <> imports
      filteredSeed = map (\av ->
        if Set.isEmpty declared then av.seed
        else
          let hide m = foldl (flip Map.delete) m declared
          in { values: hide av.seed.values
             , queryValues: hide av.seed.queryValues
             , nsValues: hide av.seed.nsValues
             , nsQueryValues: hide av.seed.nsQueryValues }) effAmbSeed
      dropPrefix prefix table =
        let go key acc = case Map.lookupGT key acc of
              Just item | CU.take (CU.length prefix) item.key == prefix -> go item.key (Map.delete item.key acc)
              _ -> acc
        in go prefix table
      moduleShared = if Set.isEmpty localSpaces then shared
        else foldl (\d k -> dropPrefix (k <> ".") (Map.delete ("@namespace#" <> k) (Map.delete k d))) shared localSpaces
      checked = Namespaces.checkWithGlobals "" Map.empty Map.empty { kinds: Map.empty, hasRuntimeClass: false, correlations: Map.empty, seed: filteredSeed } Map.empty pass moduleShared queries strict (active <> extra.names) n.body extra.local
      local (Cursor s i depth _ f h) = Cursor s i depth false f
        (h { clauses = n.clauses, exports = n.exports, namespaces = n.children, edits = List.Nil })
      -- An export list in an ambient module can name a global type.
      global spec = case Map.lookup spec.source shared of
        Just (AliasBody params ty _ _ isInterface) -> Just { name: spec.source, params, ty, origin: FixedLiteral, isInterface, typeOnly: true }
        _ | spec.local == "=", Just root <- A.head (split (Pattern ".") spec.source)
          , not (A.any (\b -> b.name == root) checked.bindings) ->
            A.find (\b -> b.name == spec.source && b.typeOnly) outer
        _ -> Nothing
      augmentedNames = extra.published
      accessible = augmentedNames <> A.mapMaybe global (A.concatMap _.names (A.fromFoldable n.clauses))
      hasClause = not (List.null n.clauses)
      resolveOuter = if hasClause then fullOuter unit else outer
      resolved = Exports.resolve checking shared resolveOuter (imports <> accessible) checked.bindings (local cursor)
      explicit = any (\c -> c.from >= -1 || c.from == -3) n.clauses
      names = if explicit then A.fromFoldable n.exports else map (Exposed.both <<< _.name) checked.bindings
      noQueries = Set.isEmpty queries
      exposeGlobals = if noQueries then [] else fullOuter unit
      linked = case target of
        Just _ -> imports <> (if noQueries then outer else fullOuter unit)
        Nothing -> imports <> A.filter (\b -> b.typeOnly && not (shadowed b)) outer
      ambGlobNames = case mbAmbSeed of
        Just av -> av.globalNames
        Nothing -> Qualification.collectGlobalNames shared
      published = exposeAmbient ambGlobNames target n.body exposeGlobals accessible queries id names resolved.aliases (linked <> resolved.globals) checked.bindings edges (Map.union checked.members resolved.members)
      -- The old fields belong to another stream. Never interpret their
      -- token positions as locations in this augmentation.
      previous (TObject fields) = TObject (map (\f -> f { at = -1 }) fields)
      previous (TIntersection parts) = TIntersection (map previous parts)
      previous t@(TNamed _ ref _) = case lookupDef ref shared of
        Just (AliasBody _ obj@(TObject _) _ _ _) -> previous obj
        _ -> t
      previous t = t
      prior qualified = case lookupDef qualified shared of
        Just (AliasBody _ (TNamed _ ref _) _ _ _) | CU.take 1 ref == "#" -> lookupDef ref shared
        found -> found
      conflict b
        | Just owner <- target, b.typeOnly && b.isInterface
        , A.any (\entry -> entry.typeOnly && entry.name == b.name) published.surface.public
        , Just (AliasBody _ old _ _ _) <- prior ("#" <> owner <> "#" <> b.name)
        , Just current <- A.find (\item -> item.name == "#" <> id <> "#" <> b.name) published.surface.definitions =
            A.filter (\d -> d.code == 2717) (mergedFieldErrors shared (previous old) current.ty)
        | otherwise = []
  in { name, id, surface: withLocals n.body extra.local edges resolved.aliases published.surface, bindings: checked.bindings, globals: augmentedNames, merge: extra.merge
     , errors: if checking then checked.diagnostics <> extra.diagnostics <> resolved.errors <> published.errors <> A.concatMap conflict checked.bindings else [] }
