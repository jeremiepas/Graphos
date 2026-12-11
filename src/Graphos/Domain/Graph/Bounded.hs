-- | Bounded graph expansion (mcp-request-resilience).
--
-- Pure helpers that stop expanding a neighbourhood or a community once a node
-- cap is reached and report how much was left out, so a request touching a hub
-- or a mega-community does bounded work and returns a partial, well-formed
-- result instead of hanging.
module Graphos.Domain.Graph.Bounded
  ( -- * Capped results
    Capped(..)
  , cappedTruncated
  , capList
    -- * Bounded expansion
  , boundedNeighbors
  , boundedExpand
  , boundedCommunityMembers
  ) where

import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Graphos.Domain.Types (NodeId)
import Graphos.Domain.Graph.Core (Graph(..))
import Graphos.Domain.Graph.Query (neighbors)

-- | A result cut at a cap: the items kept and how many were left out.
data Capped a = Capped
  { cappedItems   :: [a]   -- ^ The items kept, at most the cap
  , cappedOmitted :: !Int  -- ^ Items left out because of the cap
  } deriving (Eq, Show)

-- | Whether the cap removed anything.
cappedTruncated :: Capped a -> Bool
cappedTruncated c = cappedOmitted c > 0

-- | Keep at most @cap@ items (a negative cap keeps none); the rest is counted
-- as omitted. @length kept + omitted == length xs@.
capList :: Int -> [a] -> Capped a
capList cap xs =
  let (kept, rest) = splitAt (max 0 cap) xs
  in Capped kept (length rest)

-- | The neighbours of a node (ascending id order), at most @cap@ of them.
-- @kept + omitted == degree@; an unknown node has no neighbours.
boundedNeighbors :: Int -> Graph -> NodeId -> Capped NodeId
boundedNeighbors cap g nid =
  let nbs = neighbors g nid
      kept = take (max 0 cap) (Set.toAscList nbs)
  in Capped kept (Set.size nbs - length kept)

-- | Breadth-first expansion from @seeds@ up to @maxDepth@ hops, admitting at
-- most @cap@ nodes. Seeds come first, then each layer in discovery order;
-- unknown seeds are ignored and duplicates are admitted once.
--
-- When the cap stops the expansion, 'cappedOmitted' counts the distinct nodes
-- discovered in the layer being admitted that did not fit — a lower bound on
-- what was left unexpanded (deeper layers are never computed, which is the
-- point). An untruncated result (@omitted == 0@) is exactly the set of nodes
-- within @maxDepth@ hops of the seeds.
boundedExpand :: Int -> Int -> Graph -> [NodeId] -> Capped NodeId
boundedExpand cap maxDepth g seeds =
  let start = dedupe Set.empty [s | s <- seeds, Map.member s (gNodes g)]
      (seedKept, seedRest) = splitAt capN start
  in if not (null seedRest)
       then Capped seedKept (length seedRest)
       else go 0 (Set.fromList seedKept) (length seedKept) (reverse seedKept) seedKept
  where
    capN = max 0 cap
    go depth visited count acc frontier
      | depth >= maxDepth || null frontier = Capped (reverse acc) 0
      | otherwise =
          let next = dedupe visited
                       [ n | f <- frontier, n <- Set.toAscList (neighbors g f) ]
              (admit, over) = splitAt (capN - count) next
              acc' = reverse admit ++ acc
          in if not (null over)
               then Capped (reverse acc') (length over)
               else go (depth + 1) (foldr Set.insert visited admit)
                       (count + length admit) acc' admit

-- | Lazily drop elements already in @seen@ or earlier in the list.
dedupe :: Ord a => Set.Set a -> [a] -> [a]
dedupe _ [] = []
dedupe seen (x:xs)
  | x `Set.member` seen = dedupe seen xs
  | otherwise           = x : dedupe (Set.insert x seen) xs

-- | The members of a community, at most @cap@ of them, in their stored order
-- (duplicates dropped). @kept + omitted@ is the number of distinct members.
boundedCommunityMembers :: Int -> [NodeId] -> Capped NodeId
boundedCommunityMembers cap members = capList cap (dedupe Set.empty members)
