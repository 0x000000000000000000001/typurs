module Typurs.Graph (stronglyConnected, waves, wavesAsap, feedbackBatches) where

import Prelude
import Control.Monad.ST as ST
import Control.Monad.ST.Ref as STRef
import Data.Array as A
import Data.Array.ST as STA
import Data.Foldable (foldl)
import Data.List (List(..))
import Data.List as List
import Data.Map as Map
import Data.Maybe (Maybe(..), fromMaybe)
import Data.Set as Set
import Data.Tuple (Tuple(..))
import Typurs.NameIndex as Names

-- Iterative Tarjan's strongly connected components algorithm.
-- Given nodes and outgoing dependency edges (u -> dependencies of u),
-- returns SCCs in bottom-up topological order: every dependency SCC
-- appears strictly before any SCC that depends on it.
stronglyConnected :: Array String -> (String -> Array String) -> Array (Array String)
stronglyConnected nodes depsOf
  | A.null nodes = []
  | otherwise = ST.run do
      let n0 = A.length nodes
          baseIdx = Names.fromPairs (A.mapWithIndex (\i k -> Tuple k i) nodes)
      namesArr <- STA.thaw nodes
      extraMapRef <- STRef.new (Map.empty :: Map.Map String Int)
      indexArr <- STA.unsafeThaw (A.replicate n0 (-1))
      lowArr <- STA.unsafeThaw (A.replicate n0 (-1))
      onStackArr <- STA.unsafeThaw (A.replicate n0 false)
      nextIdxRef <- STRef.new 0
      tarjanStack <- STA.new
      frameNode <- STA.new
      frameDeps <- STA.new
      framePos <- STA.new
      compsArr <- STA.new
      let idOf s = case Names.lookup s baseIdx of
            Just id -> pure id
            Nothing -> do
              em <- STRef.read extraMapRef
              case Map.lookup s em of
                Just id -> pure id
                Nothing -> do
                  id <- STA.length namesArr
                  _ <- STA.push s namesArr
                  _ <- STA.push (-1) indexArr
                  _ <- STA.push (-1) lowArr
                  _ <- STA.push false onStackArr
                  _ <- STRef.write Map.empty extraMapRef
                  _ <- STRef.write (Map.insert s id em) extraMapRef
                  pure id
          enterNode id name = do
            ni <- STRef.read nextIdxRef
            _ <- STRef.write (ni + 1) nextIdxRef
            _ <- STA.poke id ni indexArr
            _ <- STA.poke id ni lowArr
            _ <- STA.poke id true onStackArr
            _ <- STA.push id tarjanStack
            _ <- STA.push id frameNode
            _ <- STA.push (depsOf name) frameDeps
            _ <- STA.push 0 framePos
            pure unit
          updateLow id candidate = do
            cur <- fromMaybe candidate <$> STA.peek id lowArr
            when (candidate < cur) do
              _ <- STA.poke id candidate lowArr
              pure unit
          popComponent rootId = do
            acc <- STA.new
            doneRef <- STRef.new false
            ST.while (not <$> STRef.read doneRef) do
              mW <- STA.pop tarjanStack
              case mW of
                Nothing -> do
                  _ <- STRef.write true doneRef
                  pure unit
                Just wId -> do
                  _ <- STA.poke wId false onStackArr
                  wName <- fromMaybe "" <$> STA.peek wId namesArr
                  _ <- STA.push wName acc
                  when (wId == rootId) do
                    _ <- STRef.write true doneRef
                    pure unit
            rawComp <- STA.unsafeFreeze acc
            _ <- STA.push (A.reverse rawComp) compsArr
            pure unit
      ST.for 0 n0 \rootId -> do
        curIdx <- fromMaybe (-1) <$> STA.peek rootId indexArr
        when (curIdx < 0) do
          rootName <- fromMaybe "" <$> STA.peek rootId namesArr
          enterNode rootId rootName
          ST.while ((_ > 0) <$> STA.length frameNode) do
            top <- (\l -> l - 1) <$> STA.length frameNode
            vId <- fromMaybe 0 <$> STA.peek top frameNode
            deps <- fromMaybe [] <$> STA.peek top frameDeps
            pos <- fromMaybe 0 <$> STA.peek top framePos
            case A.index deps pos of
              Just wName -> do
                _ <- STA.poke top (pos + 1) framePos
                wId <- idOf wName
                wIdx <- fromMaybe (-1) <$> STA.peek wId indexArr
                if wIdx < 0 then
                  enterNode wId wName
                else do
                  onSt <- fromMaybe false <$> STA.peek wId onStackArr
                  when onSt (updateLow vId wIdx)
              Nothing -> do
                _ <- STA.pop frameNode
                _ <- STA.pop frameDeps
                _ <- STA.pop framePos
                vIdx <- fromMaybe 0 <$> STA.peek vId indexArr
                vLow <- fromMaybe vIdx <$> STA.peek vId lowArr
                when (vLow == vIdx) (popComponent vId)
                remLen <- STA.length frameNode
                when (remLen > 0) do
                  pId <- fromMaybe 0 <$> STA.peek (remLen - 1) frameNode
                  updateLow pId vLow
      STA.unsafeFreeze compsArr

-- Group bottom-up SCCs into parallelizable DAG waves where every SCC in
-- wave k depends only on SCCs in waves < k.
-- Scheduling by reverse critical-path height (ALAP: placing SCCs with
-- dependents in earlier waves and independent leaf SCCs in the final wave)
-- prevents heavy leaf modules from blocking upstream dependencies that are
-- needed by subsequent waves.
waves :: Array (Array String) -> (String -> Array String) -> Array (Array (Array String))
waves sccs depsOf =
  let nSccs = A.length sccs
      owner = foldlWithIdx (\acc i comp -> foldl (\m n -> Map.insert n i m) acc comp) Map.empty sccs
      -- Reverse pass (i = nSccs - 1 down to 0): every dependency j of i
      -- satisfies j < i, so height[i] is finalized before updating height[j].
      computeHeights i accH
        | i < 0 = accH
        | otherwise =
            let h = fromMaybe 0 (Map.lookup i accH)
                comp = fromMaybe [] (A.index sccs i)
                bump m node = foldl (\acc dep -> case Map.lookup dep owner of
                  Just j | j < i ->
                    let cur = fromMaybe 0 (Map.lookup j acc)
                    in if h + 1 > cur then Map.insert j (h + 1) acc else acc
                  _ -> acc) m (depsOf node)
                nextH = foldl bump accH comp
            in computeHeights (i - 1) nextH
      heights = computeHeights (nSccs - 1) Map.empty
      maxH = foldl max 0 (Map.values heights)
      addGroup acc i comp =
        let h = fromMaybe 0 (Map.lookup i heights)
            waveIdx = maxH - h
        in Map.insertWith (\old _ -> Cons comp old) waveIdx (Cons comp Nil) acc
      groups = foldlWithIdx addGroup Map.empty sccs
  in map (\(Tuple _ g) -> A.fromFoldable (List.reverse g)) (Map.toUnfoldable groups)

-- Group bottom-up SCCs into parallelizable ASAP DAG waves where every SCC in
-- wave k depends only on SCCs in waves < k, placing zero-dependency SCCs in
-- wave 0 so foundational declarations become visible to all later waves early.
wavesAsap :: Array (Array String) -> (String -> Array String) -> Array (Array (Array String))
wavesAsap sccs depsOf =
  let owner = foldlWithIdx (\acc i comp -> foldl (\m n -> Map.insert n i m) acc comp) Map.empty sccs
      assignWave st i comp =
        let depLevel node = foldl (\mx dep -> case Map.lookup dep owner of
              Just j | j < i -> max mx (1 + fromMaybe 0 (Map.lookup j st.levels))
              _ -> mx) 0 (depsOf node)
            lvl = foldl (\mx node -> max mx (depLevel node)) 0 comp
            levels' = Map.insert i lvl st.levels
            groups' = Map.insertWith (\old _ -> Cons comp old) lvl (Cons comp Nil) st.groups
        in { levels: levels', groups: groups' }
      final = foldlWithIdx assignWave { levels: Map.empty, groups: Map.empty } sccs
  in map (\(Tuple _ g) -> A.fromFoldable (List.reverse g)) (Map.toUnfoldable final.groups)

-- Partition a cyclic SCC into topological feedback batches for Block Gauss-Seidel
-- parallel convergence. Peels zero-unresolved-dependency layers first and breaks
-- residual cycles by choosing nodes with minimal unresolved in-degree (tie-breaking
-- by highest remaining out-degree), grouping layers up to targetWidth so most
-- forward edges resolve within Round 1 while keeping wide parallel batches.
feedbackBatches :: Array String -> (String -> Array String) -> Int -> Array (Array String)
feedbackBatches nodes depsOf targetWidth
  | A.length nodes <= max 1 targetWidth = if A.null nodes then [] else [nodes]
  | otherwise =
      let n = A.length nodes
          idxMap = Names.fromPairs (A.mapWithIndex (\i k -> Tuple k i) nodes)
          depsArr = map (\k ->
            let ds = A.mapMaybe (\d -> case Names.lookup d idxMap of
                  Just j -> if d /= k then Just j else Nothing
                  Nothing -> Nothing) (depsOf k)
            in (Set.toUnfoldable (Set.fromFoldable ds) :: Array Int)) nodes
          rdepsMap = foldlWithIdx (\m i ds ->
            foldl (\m2 d -> Map.insertWith (\a _ -> Cons i a) d (Cons i Nil) m2) m ds) Map.empty depsArr
          rdepsOf i = A.fromFoldable (fromMaybe Nil (Map.lookup i rdepsMap))
          initRem = foldl (\s i -> Set.insert i s) Set.empty (A.range 0 (n - 1))
          initInDeg = foldlWithIdx (\m i ds -> Map.insert i (A.length ds) m) Map.empty depsArr
          initOutDeg = foldlWithIdx (\m i _ -> Map.insert i (A.length (rdepsOf i)) m) Map.empty nodes
          minBatch = max 8 targetWidth
          peel rem inDeg outDeg curBatch curLen accBatches
            | Set.isEmpty rem =
                let finalBatches = if List.null curBatch then accBatches else Cons (A.fromFoldable (List.reverse curBatch)) accBatches
                in A.fromFoldable (List.reverse finalBatches)
            | otherwise =
                let remArr = (Set.toUnfoldable rem :: Array Int)
                    ready0 = A.filter (\i -> fromMaybe 0 (Map.lookup i inDeg) <= 0) remArr
                    layer =
                      if not (A.null ready0) then ready0
                      else
                        let pickBest best i =
                              let ind = fromMaybe 0 (Map.lookup i inDeg)
                                  outd = fromMaybe 0 (Map.lookup i outDeg)
                              in if best.idx < 0 || ind < best.ind || (ind == best.ind && outd > best.outd)
                                 then { idx: i, ind, outd } else best
                            chosen = foldl pickBest { idx: -1, ind: 1000000000, outd: -1 } remArr
                        in if chosen.idx < 0 then [] else [chosen.idx]
                    layerSet = Set.fromFoldable layer
                    rem' = Set.difference rem layerSet
                    inDeg' = foldl (\m u ->
                      foldl (\m2 v ->
                        if Set.member v rem' then Map.alter (map (_ - 1)) v m2 else m2) m (rdepsOf u)) inDeg layer
                    outDeg' = foldl (\m u ->
                      foldl (\m2 d ->
                        if Set.member d rem' then Map.alter (map (_ - 1)) d m2 else m2) m (fromMaybe [] (A.index depsArr u))) outDeg layer
                    layerNames = A.mapMaybe (A.index nodes) layer
                    nextBatch = foldl (flip Cons) curBatch layerNames
                    nextLen = curLen + A.length layerNames
                in if nextLen >= minBatch then
                     peel rem' inDeg' outDeg' Nil 0 (Cons (A.fromFoldable (List.reverse nextBatch)) accBatches)
                   else
                     peel rem' inDeg' outDeg' nextBatch nextLen accBatches
      in peel initRem initInDeg initOutDeg Nil 0 Nil

foldlWithIdx :: forall a b. (b -> Int -> a -> b) -> b -> Array a -> b
foldlWithIdx f init xs = go 0 init
  where
  go i acc = case A.index xs i of
    Nothing -> acc
    Just x -> go (i + 1) (f acc i x)
