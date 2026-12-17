module Typurs.Ambient (Registry, Variant, Fragments, Routes, emptyRoutes, route, applyRoutes, routeErrors, localClasses, invalidAssignment, extend, extendDeclared, install, blocks, inside, register, lookup, patternSlot, bind) where

import Prelude
import Data.Array as A
import Data.Foldable (any, foldl)
import Data.List (List)
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..))
import Data.Set as Set
import Data.String (Pattern(..), split)
import Data.String.CodeUnits as CU
import Data.Tuple (Tuple(..))
import Typurs.ExportNames as Exposed
import Typurs.Checker (Binding, Pass)
import Typurs.Check.Bindings (mergedFieldErrors)
import Typurs.Check.ClassShape as Shape
import Typurs.Check.Library as Library
import Typurs.Check.Types (Definition(..), Definitions, diagnostic, enumName, isClassKey, isNamed, sameField, sameType)
import Typurs.Exports as Exports
import Typurs.Modules (Surface, Edge, emptySurface, exposeAmbient, withLocals)
import Typurs.Namespaces as Namespaces
import Typurs.NamespaceMembers as Members
import Typurs.Parser.Cursor (AttributeConstraint, Cursor(..), Dependency, Namespace(..), history, stream)
import Typurs.Scanner as S
import Typurs.Syntax (Diagnostic, FieldKind(..), Stmt(..), Type(..))

-- A quoted ambient module owns its imports and exports. Each declaration
-- contributes to the same module, and a second pass replaces its contribution.
type Variant =
  { attributes :: Array AttributeConstraint, surface :: Surface, original :: Surface
  , nested :: Boolean, sequence :: Int, order :: Int }
type Registry = Map.Map String (Map.Map String Variant)

-- Type-only declarations share one persistent environment. Track each
-- interface fragment by its file, so a cycle retry replaces it in place.
type Fragments = Map.Map String (Map.Map String Binding)

install :: String -> Set.Set String -> Definitions -> Fragments -> Array Binding ->
  { defs :: Definitions, parts :: Fragments }
install id merge defs parts bindings = foldl add { defs, parts } bindings
  where
  add state b
    | not (Set.member b.name merge) =
        state { defs = Map.insert b.name (AliasBody b.params b.ty 0 (-1) b.isInterface) state.defs }
    | otherwise =
        let fragment = case Map.lookup b.name state.parts of
              Nothing -> Map.singleton id b
              Just entries -> Map.insert id b entries
            declarations = Map.values fragment
            longest acc item = if A.length item.params > A.length acc then item.params else acc
            params = foldl longest [] declarations
            builtin = if A.null params && Library.owner b.name then
                case Library.definition b.name of
                  object@(TObject _) -> [object]
                  _ -> []
              else []
            combined = case builtin <> map _.ty (A.fromFoldable declarations) of
              [one] -> one
              many -> TIntersection many
            key = if A.elem b.name ["Array", "ReadonlyArray"] then "@augment#" <> b.name else b.name
            definition = AliasBody params combined 0 (-1) true
            table = Map.insert ("#global#" <> b.name) definition state.defs
        in { defs: Map.insert key definition table
           , parts: Map.insert b.name fragment state.parts }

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

-- Prefer the more specific attribute set, then the longest matching path
-- prefix. Only declarations with equivalent constraints are merged.
lookup :: String -> Array { key :: String, value :: String } -> Registry -> Maybe Surface
lookup path attrs registry =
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
      joined left right
        | not (A.any _.isInterface left && A.any _.isInterface right) = left <> right
        | otherwise =
            let index table b = if b.isInterface then Map.insert b.name b table else table
                prior = foldl index Map.empty left
                both b = case Map.lookup b.name prior of
                  Just other | b.isInterface && map _.name b.params == map _.name other.params ->
                    b { ty = TIntersection [other.ty, b.ty] }
                  _ -> b
                additions = foldl index Map.empty right
            in A.filter (\b -> not (b.isInterface && Map.member b.name additions)) left <> map both right
      merge a { surface: b } = { shorthand: false, public: joined a.public b.public, definitions: a.definitions <> b.definitions
                              , origins: Map.union a.origins b.origins, locals: a.locals <> b.locals
                              , renamed: Map.union a.renamed b.renamed }
      -- A bodyless first declaration makes the whole module untyped.
      -- A later shorthand cannot erase an earlier block's signatures.
      collect variants =
        let earlier prev v = case prev of
              Just first | first.order <= v.order -> prev
              _ -> Just v
        in case foldl earlier Nothing variants of
          Just first | first.surface.shorthand ->
            let result = foldl merge emptySurface variants
                -- Explicit defaults and export assignments are resolved
                -- separately from named exports of an untyped module.
                kept b = b.name == "default" || b.name == "="
            in result { shorthand = true, public = A.filter kept result.public }
          _ -> foldl merge emptySurface variants
      combine variants =
        let base = collect variants
        in case Map.lookup (patternSlot path) registry of
          Just additions | not (Map.member path registry) -> foldl merge base additions
          _ -> base
  in map combine candidates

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
  owner routes (Tuple slot parts)
    | CU.take 14 slot == "@augmentation#", key <- CU.drop 14 slot
    , Just base <- findModule key =
        foldl (extendPart key base) routes (Map.toUnfoldable parts :: Array (Tuple String Variant))
    | otherwise = routes
  extendPart key base routes (Tuple id { surface: part }) =
    let prefix = "#" <> key <> "#"
        -- Namespace members use hidden qualified keys. Match their public
        -- paths first, then follow each side's own key to its definition.
        nested b = case Map.lookup b.name base.origins of
          Just entry -> map (\member -> member { name = b.name <> "." <> member.name }) entry.members
          Nothing -> []
        names = base.public <> A.concatMap nested base.public
        enumeration b = case b.ty of
          TObject fields -> not b.typeOnly && enumName fields /= Nothing
          _ -> false
        conflict acc added =
          let explicit = A.elem added.name (A.fromFoldable (Map.values base.renamed))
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
          , Just _ <- A.find (\b -> b.name == added.name && b.typeOnly && isNamespace b.ty) base.public =
              acc { enums = Map.insert origin.id (A.filter (\b -> b.name == added.name) part.public) acc.enums }
          | enumeration added
          , A.any (\b -> b.name == added.name && b.typeOnly) base.public
          , not (A.any (\b -> b.name == added.name && enumeration b) base.public) = conflict acc added
          | added.typeOnly, not (isNamespace added.ty)
          , not (A.any (\b -> b.name == added.name && enumeration b) part.public)
          , A.any (\b -> b.name == added.name && enumeration b) base.public = conflict acc added
          | added.isInterface, TNamed _ ref _ <- added.ty
          , CU.take (CU.length prefix) ref == prefix
          , Just original <- A.find (\b -> b.typeOnly && b.name == added.name) names
          , TNamed _ dest _ <- original.ty, CU.take 1 dest == "#"
          , Just fragment <- A.find (\b -> b.name == "#" <> id <> "#" <> CU.drop (CU.length prefix) ref) part.definitions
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
  isNamespace (TNamed _ "@namespace" _) = true
  isNamespace _ = false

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
applyRoutes routes surface =
  let classValue key b = case b.ty of
        TObject fields -> not b.typeOnly && A.any (\f -> isClassKey f && case f.ty of
          TFunction _ _ (TNamed _ name _) -> key == name
          _ -> false) fields
        _ -> false
      extendType b = case Map.lookup b.name routes.additions of
        Just additions | b.isInterface || A.any (classValue b.name) surface.public -> b { ty = foldl (\ty item -> mergeFields ty item.ty) b.ty additions }
        _ -> b
      extendNamespace b = case Map.lookup b.name surface.origins of
        Just origin | TNamed _ "@namespace" _ <- b.ty, Just entries <- Map.lookup origin.id routes.enums ->
          map (\item -> item { name = b.name }) entries
        _ -> [b]
  in surface
      { definitions = if Map.isEmpty routes.additions then surface.definitions else map extendType surface.definitions
      , public = if Map.isEmpty routes.enums then surface.public else A.concatMap extendNamespace surface.public }

mergeFields :: Type -> Type -> Type
mergeFields old additional = case old, additional of
  TObject own, TObject more ->
    let fresh f = not (A.any (sameField f) own)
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
        value b = { name: b.name, ty: b.ty, at: -1, numeric: false, optional: false, kind: NamedKey }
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
        -- Recursive references in each fragment need a shared target
        -- distinct from any private type of the same name in the file.
        prefix = "#" <> key <> "#assigned#"
        ordinary b = CU.take (CU.length prefix) b.name /= prefix
        qualify b = b { name = prefix <> b.name }
    in base { public = map extendValue base.public, origins = Map.insert "=" (origin { members = merged }) base.origins
            , definitions = A.filter ordinary base.definitions <> map qualify merged }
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
          in if Map.member "=" base.origins then extendAssignment key id part base
             else base { definitions = map definition base.definitions, public = map extra base.public }
    in foldl add surface (Map.toUnfoldable parts :: Array (Tuple String Variant))

-- A named ambient module can gain new exported members, while a
-- module backed by a file keeps the original module's export list.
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

bind :: Maybe String -> Pass -> Boolean -> Boolean -> String -> Definitions -> Cursor -> Namespace ->
  Array Binding -> Array Binding -> Array Edge ->
  { name :: String, id :: String, surface :: Surface, bindings :: Array Binding, globals :: Array Binding, merge :: Set.Set String, errors :: Array Diagnostic }
bind _ _ _ _ file _ _ (Namespace n) _ _ _ | n.open < 0 =
  { name: CU.drop 8 n.name, id: file <> "#" <> show n.at, surface: emptySurface { shorthand = true }
  , bindings: [], globals: [], merge: Set.empty, errors: [] }
bind target pass checking strict file shared cursor (Namespace n) outer imports edges =
  let id = file <> "#" <> show n.at
      name = CU.drop 8 n.name
      queries = (history cursor).queries
      -- The augmentation has its own declaration scope. A member can
      -- shadow an import of that same member in the surrounding file.
      declared = Set.fromFoldable (map _.name (A.concatMap Members.declared n.body))
      active = A.filter (\b -> not (Set.member b.name declared)) outer <> imports
      extra = Namespaces.augmentations true pass id shared queries strict outer imports n.body n.children
      checked = Namespaces.check pass shared queries strict (active <> extra.names) n.body extra.local
      local (Cursor s i depth _ h) = Cursor s i depth false
        (h { clauses = n.clauses, exports = n.exports, namespaces = n.children, edits = List.Nil })
      -- An export list in an ambient module can name a global type.
      global spec = case Map.lookup spec.source shared of
        Just (AliasBody params ty _ _ isInterface) -> Just { name: spec.source, params, ty, isInterface, typeOnly: true }
        _ | spec.local == "=", Just root <- A.head (split (Pattern ".") spec.source)
          , not (A.any (\b -> b.name == root) checked.bindings) ->
            A.find (\b -> b.name == spec.source && b.typeOnly) outer
        _ -> Nothing
      accessible = extra.names <> A.mapMaybe global (A.concatMap _.names (A.fromFoldable n.clauses))
      resolved = Exports.resolve checking shared outer (imports <> accessible) checked.bindings (local cursor)
      explicit = any (\c -> c.from >= -1 || c.from == -3) n.clauses
      names = if explicit then A.fromFoldable n.exports else map (Exposed.both <<< _.name) checked.bindings
      linked = case target of
        Just _ -> imports <> outer
        Nothing -> imports
      published = exposeAmbient target n.body outer accessible queries id names resolved.aliases (linked <> resolved.globals) checked.bindings edges (Map.union checked.members resolved.members)
      -- The old fields belong to another stream. Never interpret their
      -- token positions as locations in this augmentation.
      previous (TObject fields) = TObject (map (\f -> f { at = -1 }) fields)
      previous (TIntersection parts) = TIntersection (map previous parts)
      previous t@(TNamed _ ref _) = case Map.lookup ref shared of
        Just (AliasBody _ obj@(TObject _) _ _ _) -> previous obj
        _ -> t
      previous t = t
      prior qualified = case Map.lookup qualified shared of
        Just (AliasBody _ (TNamed _ ref _) _ _ _) | CU.take 1 ref == "#" -> Map.lookup ref shared
        found -> found
      conflict b
        | Just owner <- target, b.typeOnly && b.isInterface
        , A.any (\entry -> entry.typeOnly && entry.name == b.name) published.surface.public
        , Just (AliasBody _ old _ _ _) <- prior ("#" <> owner <> "#" <> b.name)
        , Just current <- A.find (\item -> item.name == "#" <> id <> "#" <> b.name) published.surface.definitions =
            A.filter (\d -> d.code == 2717) (mergedFieldErrors shared (previous old) current.ty)
        | otherwise = []
  in { name, id, surface: withLocals n.body extra.local edges resolved.aliases published.surface, bindings: checked.bindings, globals: extra.names, merge: extra.merge
     , errors: if checking then checked.diagnostics <> extra.diagnostics <> resolved.errors <> published.errors <> A.concatMap conflict checked.bindings else [] }
