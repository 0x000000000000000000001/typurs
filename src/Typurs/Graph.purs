module Typurs.Graph (stronglyConnected, waves) where

import Prelude
import Data.Array as A
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))

-- Iterative Tarjan's strongly connected components algorithm.
-- Given nodes and outgoing dependency edges (u -> dependencies of u),
-- returns SCCs in bottom-up topological order: every dependency SCC
-- appears strictly before any SCC that depends on it.
type Frame = { node :: String, deps :: Array String, pos :: Int }

type TarjanState =
  { next :: Int
  , index :: Map.Map String Int
  , low :: Map.Map String Int
  , onStack :: Set.Set String
  , stack :: List String
  , components :: List (Array String)
  }

stronglyConnected :: Array String -> (String -> Array String) -> Array (Array String)
stronglyConnected nodes depsOf =
  let initial = { next: 0, index: Map.empty, low: Map.empty, onStack: Set.empty, stack: Nil, components: Nil }
      final = foldl visitRoot initial nodes
  in A.fromFoldable (List.reverse final.components)
  where
  visitRoot st v
    | Map.member v st.index = st
    | otherwise = run (Cons { node: v, deps: depsOf v, pos: 0 } Nil) (enter v st)

  enter v st =
    { next: st.next + 1
    , index: Map.insert v st.next st.index
    , low: Map.insert v st.next st.low
    , onStack: Set.insert v st.onStack
    , stack: Cons v st.stack
    , components: st.components
    }

  updateLow v candidate st =
    let cur = fromMaybe candidate (Map.lookup v st.low)
    in if candidate < cur then st { low = Map.insert v candidate st.low } else st

  popComponent root st = go Nil st.stack st.onStack
    where
    go acc Nil onSt = st { stack = Nil, onStack = onSt, components = Cons (A.fromFoldable acc) st.components }
    go acc (Cons w rest) onSt =
      let acc' = Cons w acc
          onSt' = Set.delete w onSt
      in if w == root
         then st { stack = rest, onStack = onSt', components = Cons (A.fromFoldable acc') st.components }
         else go acc' rest onSt'

  run Nil st = st
  run (Cons frame rest) st = case A.index frame.deps frame.pos of
    Just w ->
      let nextFrame = frame { pos = frame.pos + 1 }
      in case Map.lookup w st.index of
        Nothing ->
          run (Cons { node: w, deps: depsOf w, pos: 0 } (Cons nextFrame rest)) (enter w st)
        Just wIdx ->
          let st' = if Set.member w st.onStack then updateLow frame.node wIdx st else st
          in run (Cons nextFrame rest) st'
    Nothing ->
      let vIdx = fromMaybe 0 (Map.lookup frame.node st.index)
          vLow = fromMaybe vIdx (Map.lookup frame.node st.low)
          st1 = if vLow == vIdx then popComponent frame.node st else st
          st2 = case rest of
            Cons parent _ -> updateLow parent.node vLow st1
            Nil -> st1
      in run rest st2

-- Group bottom-up SCCs into parallelizable DAG waves where every SCC in
-- wave k depends only on SCCs in waves < k.
waves :: Array (Array String) -> (String -> Array String) -> Array (Array (Array String))
waves sccs depsOf =
  let owner = foldlWithIdx (\acc i comp -> foldl (\m n -> Map.insert n i m) acc comp) Map.empty sccs
      step acc i comp =
        let depLevel accLvl n = foldl (\best dep -> case Map.lookup dep owner of
              Just j | j < i -> max best (1 + fromMaybe 0 (Map.lookup j acc.levels))
              _ -> best) accLvl (depsOf n)
            lvl = foldl depLevel 0 comp
            levels = Map.insert i lvl acc.levels
            groups = Map.insertWith (\old _ -> Cons comp old) lvl (Cons comp Nil) acc.groups
        in { levels, groups }
      built = foldlWithIdx step { levels: Map.empty, groups: Map.empty } sccs
  in map (\(Tuple _ g) -> A.fromFoldable (List.reverse g)) (Map.toUnfoldable built.groups)
  where
  foldlWithIdx :: forall a b. (b -> Int -> a -> b) -> b -> Array a -> b
  foldlWithIdx f init xs = go 0 init
    where
    go i acc = case A.index xs i of
      Nothing -> acc
      Just x -> go (i + 1) (f acc i x)
