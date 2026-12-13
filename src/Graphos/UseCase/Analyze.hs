-- | Analysis orchestration
module Graphos.UseCase.Analyze
  ( analyzeGraph
  , analyzeGraphWith
  ) where

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph)
import Graphos.Domain.Analysis (analyze, analyzeWith)
import Graphos.Domain.Critique (SurpriseScoring)

-- | Run full analysis on a graph with communities
analyzeGraph :: Graph -> CommunityMap -> CohesionMap -> Analysis
analyzeGraph = analyze

-- | 'analyzeGraph' with the critique scoring backend chosen at run start
-- (AVI-1677, "Graphos.Infrastructure.Critique.Backend").
analyzeGraphWith :: SurpriseScoring -> Graph -> CommunityMap -> CohesionMap -> Analysis
analyzeGraphWith = analyzeWith
