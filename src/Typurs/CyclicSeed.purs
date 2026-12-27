module Typurs.CyclicSeed (SeedNode, SeedResult, build) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.FoldableWithIndex (foldlWithIndex)
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Typurs.Check.Types (Definition(..), Definitions, minimumArity)
import Typurs.Checker (Binding)
import Typurs.Demand as Demand
import Typurs.ExportNames as Exposed
import Typurs.Modules (Origin, Surface, emptySurface)
import Typurs.Parser.Cursor (Cursor, Namespace(..), history)
import Typurs.Syntax (FieldKind(..), LiteralOrigin(..), Stmt(..), Type(..), TypeParam)

type SeedNode =
  { key :: String
  , body :: Array Stmt
  , cursor :: Cursor
  , edges :: Array Demand.EdgeInfo
  }

type SeedResult =
  { surfaces :: Map.Map String Surface
  , shared :: Definitions
  , arities :: Map.Map String { len :: Int, min :: Int }
  }

data LocalDecl
  = SharedDecl { params :: Array TypeParam, isInterface :: Boolean }
  | InlineDecl { params :: Array TypeParam, ty :: Type }

type StubEntry =
  { binding :: Binding
  , origin :: Maybe Origin
  }

newOrigin :: String -> Origin
newOrigin id =
  { id, restricted: false, importedOnly: false, immutable: false, constEnum: false
  , implicit: Nothing, namespace: "", members: [] }

isSharedShape :: Array TypeParam -> Type -> Boolean -> Boolean
isSharedShape params ty isIface =
  isIface || case ty of
    TObject _ -> true
    TConditional _ _ _ _ _ -> false
    _ -> not (A.null params)

collectInferParams :: Type -> Set.Set String -> Set.Set String
collectInferParams ty acc = case ty of
  TInference _ nm c -> collectInferParams c (Set.insert nm acc)
  TNamed _ _ args -> foldl (\s a -> collectInferParams a.ty s) acc args
  TArray t -> collectInferParams t acc
  TReadonlyArray t -> collectInferParams t acc
  TTuple _ ts -> foldl (flip collectInferParams) acc ts
  TSlot _ _ _ _ t -> collectInferParams t acc
  TInstantiation t args -> foldl (\s a -> collectInferParams a.ty s) (collectInferParams t acc) args
  TKeyOf t -> collectInferParams t acc
  TIndexed _ o k -> collectInferParams k (collectInferParams o acc)
  TConditional _ check ext yes no ->
    collectInferParams no (collectInferParams yes (collectInferParams ext (collectInferParams check acc)))
  TMapped m ->
    collectInferParams m.value (collectInferParams m.rename (collectInferParams m.keys acc))
  TUnion ts -> foldl (flip collectInferParams) acc ts
  TIntersection ts -> foldl (flip collectInferParams) acc ts
  TObject fs -> foldl (\s f -> collectInferParams f.ty s) acc fs
  TPredicate _ _ _ _ t -> collectInferParams t acc
  TFunction _ ps ret -> collectInferParams ret (foldl (\s p -> collectInferParams p.ty s) acc ps)
  TTemplate _ parts -> foldl (\s p -> collectInferParams p.ty s) acc parts
  _ -> acc

isClosedType :: Set.Set String -> Type -> Boolean
isClosedType bound = go bound
  where
  closedParams b ps =
    let b' = foldl (\s p -> Set.insert p.name s) b ps
    in A.all (\p -> go b' p.constraint && go b' p.defaultType) ps
  closedKind b = case _ of
    NamedKey -> true
    ReadonlyKey -> true
    MethodKey -> true
    CallKey -> true
    MergedCallKey _ -> true
    ConstructKey -> true
    ConstructorTypeKey _ -> true
    IndexKey _ kt -> go b kt
    ComputedKey _ kt -> go b kt
    ComputedMethod kt -> go b kt
    _ -> false
  go b = case _ of
    TInfer -> true
    TAny -> true
    TUnknown -> true
    TNonNullUnknown -> true
    TNever -> true
    TVoid -> true
    TString -> true
    TNonPrimitive -> true
    TSymbol -> true
    TNumber -> true
    TBigInt -> true
    TBoolean -> true
    TNull -> true
    TUndefined -> true
    TLiteral _ base -> go b base
    TTemplate _ parts -> A.all (\p -> go b p.ty) parts
    TNamed _ nm args -> nm /= "this" && Set.member nm b && A.all (\a -> go b a.ty) args
    TArray t -> go b t
    TReadonlyArray t -> go b t
    TTuple _ ts -> A.all (go b) ts
    TSlot _ _ _ _ t -> go b t
    TInstantiation t args -> go b t && A.all (\a -> go b a.ty) args
    TKeyOf t -> go b t
    TIndexed _ o k -> go b o && go b k
    TConditional _ check ext yes no ->
      let bYes = collectInferParams ext b
      in go b check && go b ext && go bYes yes && go b no
    TInference _ _ c -> go b c
    TMapped m ->
      let b' = Set.insert m.name b
      in go b m.keys && go b' m.rename && go b' m.value
    TUnion ts -> A.all (go b) ts
    TIntersection ts -> A.all (go b) ts
    TObject fs -> A.all (\f -> closedKind b f.kind && go b f.ty) fs
    TPredicate _ _ _ _ t -> go b t
    TFunction ns ps ret ->
      let b' = foldl (\s p -> Set.insert p.name s) b ns
      in closedParams b ns && A.all (\p -> go b' p.ty) ps && go b' ret
    _ -> false

argOf :: TypeParam -> { at :: Int, ty :: Type }
argOf p = { at: -1, ty: TNamed (-1) p.name [] }

collectDecls :: Set.Set String -> Array Stmt -> Map.Map String (Maybe LocalDecl)
collectDecls nsNames stmts = foldl step Map.empty stmts
  where
  addShared name params isIface acc
    | name == "" || Set.member name nsNames = Map.insert name Nothing acc
    | otherwise = case Map.lookup name acc of
        Nothing -> Map.insert name (Just (SharedDecl { params, isInterface: isIface })) acc
        Just Nothing -> acc
        Just (Just (SharedDecl prev)) ->
          if A.length prev.params == A.length params && minimumArity prev.params == minimumArity params then
            Map.insert name (Just (SharedDecl (prev { isInterface = prev.isInterface || isIface }))) acc
          else
            Map.insert name Nothing acc
        Just (Just (InlineDecl _)) -> Map.insert name Nothing acc
  addInline name params ty acc
    | name == "" || Set.member name nsNames = Map.insert name Nothing acc
    | otherwise = case Map.lookup name acc of
        Nothing ->
          let bound = Set.fromFoldable (map _.name params)
              closed = isClosedType bound ty && A.all (\p -> isClosedType bound p.constraint && isClosedType bound p.defaultType) params
          in Map.insert name (if closed then Just (InlineDecl { params, ty }) else Nothing) acc
        _ -> Map.insert name Nothing acc
  isEnumTy = case _ of
    TEnumMember _ _ _ _ -> true
    TUnion xs -> not (A.null xs) && A.all (\x -> case x of
      TEnumMember _ _ _ _ -> true
      _ -> false) xs
    _ -> false
  step acc = case _ of
    Block xs -> foldl step acc xs
    Alias _ name params { ty } isIface ->
      if isSharedShape params ty isIface then addShared name params isIface acc
      else if not isIface && A.null params && isEnumTy ty then addShared name [] false acc
      else if not isIface then addInline name params ty acc
      else Map.insert name Nothing acc
    Class cls ->
      addShared cls.name cls.params false acc
    Var _ storage name _ _
      | storage == "enum" || storage == "const-enum" || storage == "ambient-enum" || storage == "ambient-const-enum" ->
        addShared name [] false acc
    _ -> acc

-- Build syntactic type-identity stubs and placeholder shared definitions for a
-- cyclic implementation SCC so a single value-dependency DAG pass can resolve
-- type-only back-edges and star re-exports without multi-round provisional work.
build :: Array SeedNode -> Definitions -> SeedResult
build nodes baseShared =
  let nodeKeys = Set.fromFoldable (map _.key nodes)
      initNode node =
        let hist = history node.cursor
            nsNames = foldl (\s (Namespace n) -> Set.insert n.name s) Set.empty hist.namespaces
            expIdx = Exposed.index (A.fromFoldable hist.exports)
            decls = collectDecls nsNames node.body
            mkEntry localName exportName explicitOrigin = case _ of
              SharedDecl decl ->
                let targetKey = "#" <> node.key <> "#" <> localName
                    binding =
                      { name: exportName
                      , ty: TNamed (-1) targetKey (map argOf decl.params)
                      , params: decl.params
                      , typeOnly: true
                      , isInterface: decl.isInterface
                      , origin: FixedLiteral
                      }
                    orig = if explicitOrigin then Just (newOrigin (node.key <> "#" <> localName)) else Nothing
                in { entry: { binding, origin: orig }
                   , shared: Just (Tuple targetKey (AliasBody decl.params TAny 0 (-1) decl.isInterface))
                   , arity: Just (Tuple targetKey { len: A.length decl.params, min: minimumArity decl.params }) }
              InlineDecl decl ->
                let binding =
                      { name: exportName
                      , ty: decl.ty
                      , params: decl.params
                      , typeOnly: true
                      , isInterface: false
                      , origin: FixedLiteral
                      }
                    orig = if explicitOrigin then Just (newOrigin (node.key <> "#" <> localName)) else Nothing
                in { entry: { binding, origin: orig }, shared: Nothing, arity: Nothing }
            addBuilt exportName built acc =
              { map: Map.insert exportName built.entry acc.map
              , shared: case built.shared of
                  Just pair -> A.snoc acc.shared pair
                  Nothing -> acc.shared
              , arities: case built.arity of
                  Just pair -> A.snoc acc.arities pair
                  Nothing -> acc.arities }
            direct = foldlWithIndex (\name acc mbDecl -> case mbDecl of
              Just decl | name /= "default" && Exposed.allows expIdx name Exposed.TypeName ->
                addBuilt name (mkEntry name name false decl) acc
              _ -> acc) { map: Map.empty, shared: [], arities: [] } decls
            withClauses = foldl (\acc clause ->
              if clause.from /= -1 then acc
              else foldl (\st spec ->
                if spec.local == "default" || spec.source == "*" || Map.member spec.local st.map then st
                else case Map.lookup spec.source decls of
                  Just (Just decl) ->
                    addBuilt spec.local (mkEntry spec.source spec.local true decl) st
                  _ -> st) acc clause.names) direct hist.clauses
            forwardEdges = A.filter (\e -> e.forward && case e.target of
              Just t -> Set.member t nodeKeys && t /= node.key
              Nothing -> false) node.edges
            blocked = Set.union nsNames (Map.keys decls)
        in { key: node.key, entries: withClauses.map, shared: withClauses.shared, arities: withClauses.arities, forwardEdges, blocked }
      inits = map initNode nodes
      initMaps = foldl (\m x -> Map.insert x.key x.entries m) Map.empty inits
      hasForwards = A.any (\x -> not (A.null x.forwardEdges)) inits
      propagate round curMaps =
        if round <= 0 then curMaps
        else
          let stepNode st x =
                if A.null x.forwardEdges then st
                else
                  let baseMap = fromMaybe Map.empty (Map.lookup x.key st.maps)
                      addEdge acc e = case e.target of
                        Nothing -> acc
                        Just tgt -> case Map.lookup tgt curMaps of
                          Nothing -> acc
                          Just tgtMap ->
                            if e.star then
                              foldlWithIndex (\nm a entry ->
                                if nm == "default" || Set.member nm x.blocked || Map.member nm a.m then a
                                else
                                  let orig = Just (fromMaybe (newOrigin (tgt <> "#" <> nm)) entry.origin)
                                  in { m: Map.insert nm (entry { origin = orig }) a.m, chg: true }) acc tgtMap
                            else
                              foldl (\a sp ->
                                if sp.local == "default" || sp.source == "*" || Map.member sp.local a.m then a
                                else case Map.lookup sp.source tgtMap of
                                  Nothing -> a
                                  Just entry ->
                                    let orig = Just (fromMaybe (newOrigin (tgt <> "#" <> sp.source)) entry.origin)
                                        renamed = { binding: entry.binding { name = sp.local }, origin: orig }
                                    in { m: Map.insert sp.local renamed a.m, chg: true }) acc e.names
                      res = foldl addEdge { m: baseMap, chg: false } x.forwardEdges
                  in if res.chg then { maps: Map.insert x.key res.m st.maps, chg: true } else st
              next = foldl stepNode { maps: curMaps, chg: false } inits
          in if next.chg then propagate (round - 1) next.maps else next.maps
      finalMaps = if hasForwards then propagate 6 initMaps else initMaps
      toSurface entries =
        let vals = A.fromFoldable (Map.values entries)
            origs = foldlWithIndex (\nm acc entry -> case entry.origin of
              Just o -> Map.insert nm o acc
              Nothing -> acc) Map.empty entries
        in emptySurface { public = map _.binding vals, origins = origs }
      surfaces = map toSurface finalMaps
      shared = foldl (\m x -> foldl (\acc (Tuple k v) -> if Map.member k acc then acc else Map.insert k v acc) m x.shared) baseShared inits
      arities = foldl (\m x -> foldl (\acc (Tuple k v) -> Map.insert k v acc) m x.arities) Map.empty inits
  in { surfaces, shared, arities }
