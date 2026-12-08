-- | Breadth-first search retained from 2022/2023, with duplicate-safe discovery.
-- Paths intentionally run from goal to start for compatibility with earlier years.
module Search (bfs, bfsWithCount, bfsParents) where

import Data.Map.Strict qualified as M
import Data.Sequence qualified as Q

-- | Given neighbours, a goal predicate and a start, return a shortest reversed
-- path, or Nothing when no reachable node satisfies the predicate.
bfs :: (Ord a) => (a -> [a]) -> (a -> Bool) -> a -> Maybe [a]
bfs neighbours goal start = fst (bfsParents neighbours goal start)
{-# INLINABLE bfs #-}

-- | As bfs, also return the historical count: newly discovered non-goal nodes,
-- excluding the start. Discovery stops when the first goal is dequeued.
bfsWithCount :: (Ord a) => (a -> [a]) -> (a -> Bool) -> a -> Maybe ([a], Int)
bfsWithCount neighbours goal start = do
  let (path, parents) = bfsParents neighbours goal start
  found <- path
  pure (found, length (filter (\node -> node /= start && not (goal node)) (M.keys parents)))
{-# INLINABLE bfsWithCount #-}

-- | Return a shortest reversed path and discovered node-to-parent map.
-- The start maps to Nothing; visited nodes are enqueued exactly once.
bfsParents :: forall a. (Ord a) => (a -> [a]) -> (a -> Bool) -> a -> (Maybe [a], M.Map a (Maybe a))
bfsParents neighbours goal start = search (M.singleton start Nothing) (Q.singleton start)
  where
    -- Dequeue nodes until a goal is reached or no reachable nodes remain.
    search :: M.Map a (Maybe a) -> Q.Seq a -> (Maybe [a], M.Map a (Maybe a))
    search parents queue = case Q.viewl queue of
      Q.EmptyL -> (Nothing, parents)
      node Q.:< rest
        | goal node -> (Just (path parents node), parents)
        | otherwise ->
            let (parents', queue') = foldl' (enqueue node) (parents, rest) (neighbours node)
             in search parents' queue'
    -- Add an unseen neighbour with its parent to the FIFO frontier.
    enqueue :: a -> (M.Map a (Maybe a), Q.Seq a) -> a -> (M.Map a (Maybe a), Q.Seq a)
    enqueue parent (parents, queue) node
      | M.member node parents = (parents, queue)
      | otherwise = (M.insert node (Just parent) parents, queue Q.|> node)
    -- Reconstruct a goal-to-start path through known parent links.
    path :: M.Map a (Maybe a) -> a -> [a]
    path parents node = node : maybe [] (path parents) (M.findWithDefault Nothing node parents)
{-# INLINABLE bfsParents #-}
