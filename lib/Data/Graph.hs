module Data.Graph
  ( Graph
  , WGraph
  , empty
  , addVertex
  , addEdge
  , fromEdges
  , vertices
  , neighbors
  , transpose
  , bfs
  , dfs
  , reachable
  , shortestPath
  , topSort
  , hasCycle
  , scc
  , emptyW
  , addWeightedEdge
  , fromWeightedEdges
  , neighborsW
  , dijkstra
  , shortestWeightedPath
  ) where

import FastPrelude
import qualified Data.Map as M
import qualified Data.Set as S
import qualified Data.Sequence as Seq
import qualified Data.Heap as H

-- Pure functional directed and weighted graphs with BFS, DFS, shortestPath,
-- Kahn topological sort, cycle detection, Kosaraju SCC, and Dijkstra's algorithm.

newtype Graph v = Graph (M.Map v [v])
newtype WGraph v = WGraph (M.Map v [(v, Int)])

empty :: Graph v
empty = Graph M.empty

addVertex :: Ord v => v -> Graph v -> Graph v
addVertex v (Graph m) =
  if M.member v m then Graph m else Graph (M.insert v [] m)

addEdge :: Ord v => v -> v -> Graph v -> Graph v
addEdge u v (Graph m) =
  let m1 = if M.member v m then m else M.insert v [] m
      adj = case M.lookup u m1 of { Just xs -> xs ++ [v]; Nothing -> [v] }
  in Graph (M.insert u adj m1)

fromEdges :: Ord v => [(v, v)] -> Graph v
fromEdges es = foldl (\g (u, v) -> addEdge u v g) empty es

vertices :: Graph v -> [v]
vertices (Graph m) = M.keys m

neighbors :: Ord v => v -> Graph v -> [v]
neighbors v (Graph m) =
  case M.lookup v m of
    Just xs -> xs
    Nothing -> []

transpose :: Ord v => Graph v -> Graph v
transpose g@(Graph m) =
  let g0 = foldl (\acc v -> addVertex v acc) empty (vertices g)
      addAdj acc (u, vs) = foldl (\a v -> addEdge v u a) acc vs
  in foldl addAdj g0 (M.toList m)

bfs :: Ord v => v -> Graph v -> [v]
bfs start g = go (Seq.singleton start) (S.singleton start) []
  where
    go q vis acc =
      case Seq.viewl q of
        Seq.EmptyL -> reverse acc
        u Seq.:< q1 ->
          let step (qq, vv) w =
                if S.member w vv then (qq, vv)
                else (qq Seq.|> w, S.insert w vv)
              (q2, vis2) = foldl step (q1, vis) (neighbors u g)
          in go q2 vis2 (u : acc)

dfs :: Ord v => v -> Graph v -> [v]
dfs start g = go [start] S.empty []
  where
    go [] _ acc = reverse acc
    go (u:stk) vis acc =
      if S.member u vis then go stk vis acc
      else go (neighbors u g ++ stk) (S.insert u vis) (u : acc)

reachable :: Ord v => v -> Graph v -> S.Set v
reachable start g = S.fromList (bfs start g)

shortestPath :: Ord v => v -> v -> Graph v -> Maybe [v]
shortestPath start goal g =
  if start == goal then Just [start]
  else go (Seq.singleton start) (S.singleton start) M.empty
  where
    reconstruct cur parent acc =
      if cur == start then start : acc
      else case M.lookup cur parent of
             Just p  -> reconstruct p parent (cur : acc)
             Nothing -> cur : acc
    go q vis parent =
      case Seq.viewl q of
        Seq.EmptyL -> Nothing
        u Seq.:< q1 ->
          let step (qq, vv, pp, found) w =
                if found || S.member w vv then (qq, vv, pp, found)
                else
                  let pp' = M.insert w u pp
                  in if w == goal then (qq, S.insert w vv, pp', True)
                     else (qq Seq.|> w, S.insert w vv, pp', False)
              (q2, vis2, parent2, hit) = foldl step (q1, vis, parent, False) (neighbors u g)
          in if hit then Just (reconstruct goal parent2 [])
             else go q2 vis2 parent2

topSort :: Ord v => Graph v -> Maybe [v]
topSort g@(Graph m) =
  let vs = vertices g
      indeg0 = foldl (\acc v -> M.insert v 0 acc) M.empty vs
      bump mp w =
        case M.lookup w mp of
          Just k  -> M.insert w (k + 1) mp
          Nothing -> M.insert w 1 mp
      indeg = foldl (\acc (_, ns) -> foldl bump acc ns) indeg0 (M.toList m)
      zeros = filter (\v -> case M.lookup v indeg of { Just 0 -> True; _ -> False }) vs
      q0 = Seq.fromList zeros
      go q deg acc =
        case Seq.viewl q of
          Seq.EmptyL ->
            let res = reverse acc
            in if length res == length vs then Just res else Nothing
          u Seq.:< q1 ->
            let step (qq, dd) w =
                  let d' = (case M.lookup w dd of { Just k -> k - 1; Nothing -> 0 })
                      dd' = M.insert w d' dd
                  in if d' == 0 then (qq Seq.|> w, dd') else (qq, dd')
                (q2, deg2) = foldl step (q1, deg) (neighbors u g)
            in go q2 deg2 (u : acc)
  in go q0 indeg []

hasCycle :: Ord v => Graph v -> Bool
hasCycle g =
  case topSort g of
    Just _  -> False
    Nothing -> True

-- Kosaraju's strongly connected components (returns components in reverse topological order).
scc :: Ord v => Graph v -> [[v]]
scc g =
  let vs = vertices g
      dfsFinish [] vis ord = (vis, ord)
      dfsFinish (v:rs) vis ord =
        if S.member v vis then dfsFinish rs vis ord
        else
          let (vis1, ord1) = visit1 v (S.insert v vis) ord
          in dfsFinish rs vis1 ord1
      visit1 u vis ord =
        let (vis1, ord1) = foldl (\(vv, oo) w ->
                                    if S.member w vv then (vv, oo)
                                    else visit1 w (S.insert w vv) oo)
                                 (vis, ord) (neighbors u g)
        in (vis1, u : ord1)
      (_, finishOrder) = dfsFinish vs S.empty []
      gt = transpose g
      collectComp [] _ comps = reverse comps
      collectComp (v:rs) vis comps =
        if S.member v vis then collectComp rs vis comps
        else
          let (vis1, comp) = visit2 v (S.insert v vis) []
          in collectComp rs vis1 (reverse comp : comps)
      visit2 u vis acc =
        foldl (\(vv, aa) w ->
                 if S.member w vv then (vv, aa)
                 else visit2 w (S.insert w vv) aa)
              (vis, u : acc) (neighbors u gt)
  in collectComp finishOrder S.empty []

-- Weighted graphs & Dijkstra's shortest path (non-negative weights)

emptyW :: WGraph v
emptyW = WGraph M.empty

addWeightedEdge :: Ord v => v -> v -> Int -> WGraph v -> WGraph v
addWeightedEdge u v w (WGraph m) =
  let m1 = if M.member v m then m else M.insert v [] m
      adj = case M.lookup u m1 of { Just xs -> xs ++ [(v, w)]; Nothing -> [(v, w)] }
  in WGraph (M.insert u adj m1)

fromWeightedEdges :: Ord v => [(v, v, Int)] -> WGraph v
fromWeightedEdges es = foldl (\g (u, v, w) -> addWeightedEdge u v w g) emptyW es

neighborsW :: Ord v => v -> WGraph v -> [(v, Int)]
neighborsW v (WGraph m) =
  case M.lookup v m of
    Just xs -> xs
    Nothing -> []

dijkstra :: Ord v => v -> WGraph v -> M.Map v (Int, Maybe v)
dijkstra start g = go (H.singleton (0, start)) (M.singleton start (0, Nothing))
  where
    go heap dist =
      case H.viewMin heap of
        Nothing -> dist
        Just ((d, u), heap1) ->
          let best = case M.lookup u dist of { Just (bd, _) -> bd; Nothing -> d + 1 }
          in if d > best then go heap1 dist
             else
               let relax (hp, dm) (v, w) =
                     let nd = d + w
                         better = case M.lookup v dm of
                                    Nothing      -> True
                                    Just (od, _) -> nd < od
                     in if better then (H.insert (nd, v) hp, M.insert v (nd, Just u) dm)
                        else (hp, dm)
                   (heap2, dist2) = foldl relax (heap1, dist) (neighborsW u g)
               in go heap2 dist2

shortestWeightedPath :: Ord v => v -> v -> WGraph v -> Maybe (Int, [v])
shortestWeightedPath start goal g =
  let dist = dijkstra start g
      build cur acc =
        if cur == start then start : acc
        else case M.lookup cur dist of
               Just (_, Just p) -> build p (cur : acc)
               _                -> cur : acc
  in case M.lookup goal dist of
       Nothing     -> Nothing
       Just (d, _) -> Just (d, build goal [])
