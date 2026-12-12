-- | MCP server configuration types.
-- MCPConfig and its defaults.
-- Pure data types — no IO.
{-# LANGUAGE DeriveGeneric #-}
module Graphos.Domain.Config.MCP
  ( MCPConfig(..)
  , defaultMCPConfig
  , mergeMCPConfig
  , validateMCPConfig
  ) where

import Control.Applicative ((<|>))
import Data.Aeson (ToJSON(..), FromJSON(..), genericToJSON, withObject, (.:?), (.!=))
import Data.Aeson.Types (defaultOptions, fieldLabelModifier)
import Graphos.Domain.Config.Extraction (lowerFirst)
import GHC.Generics (Generic)

-- ───────────────────────────────────────────────
-- MCP Server Configuration
-- ───────────────────────────────────────────────

-- | Per-request limits for the MCP server.
-- All fields are optional in graphos.yaml — missing values fall back to defaults.
--
-- Defaults are chosen to comfortably exceed typical requests; the node cap
-- bounds worst-case expansions (e.g. a 40k-member community) and the timeout
-- is a safety net so a request never hangs (mcp-request-resilience).
--
-- graphos.yaml:
--
-- > mcp:
-- >   maxRequestNodes: 5000   # nodes a request may expand or return
-- >   requestTimeout: 30      # seconds per tool call; 0 disables the timeout
-- >   recluster_after: 50     # structural mutations before a background re-cluster; 0 disables it
--
-- The first two are ceilings: a tool call may lower them with its own
-- @maxRequestNodes@ / @requestTimeoutMs@ arguments, never raise them.
-- @recluster_after@ (also spelt @reclusterAfter@) counts the @cypher_mutate@
-- calls that create or delete nodes or relationships; when the count reaches
-- it, the server re-clusters the code graph off the request path
-- (mcp-graph-mutation-tools).
data MCPConfig = MCPConfig
  { mcMaxRequestNodes :: Int   -- ^ Per-request cap on nodes expanded/returned (neighbourhoods, community members, context)
  , mcRequestTimeout  :: Int   -- ^ Per-request wall-clock timeout in seconds (0 or less disables it)
  , mcReclusterAfter  :: Int   -- ^ Structural mutations before a background re-cluster (0 or less disables it)
  } deriving (Eq, Show, Generic)

instance ToJSON MCPConfig where
  -- Field names minus the two-letter @mc@ prefix, as graphos.yaml spells them
  toJSON = genericToJSON defaultOptions { fieldLabelModifier = lowerFirst . drop 2 }

instance FromJSON MCPConfig where
  parseJSON = withObject "MCPConfig" $ \v -> MCPConfig
    <$> v .:? "maxRequestNodes" .!= mcMaxRequestNodes defaultMCPConfig
    <*> v .:? "requestTimeout"  .!= mcRequestTimeout defaultMCPConfig
    <*> ((<|>) <$> v .:? "recluster_after" <*> v .:? "reclusterAfter") .!= mcReclusterAfter defaultMCPConfig

defaultMCPConfig :: MCPConfig
defaultMCPConfig = MCPConfig
  { mcMaxRequestNodes = 5000
  , mcRequestTimeout  = 30
  , mcReclusterAfter  = 50
  }

-- | Reject a negative @recluster_after@ (0 disables re-clustering; a
-- negative value is a mistake, not another way to say so).
validateMCPConfig :: MCPConfig -> Either String ()
validateMCPConfig c
  | mcReclusterAfter c < 0 =
      Left ("mcp.recluster_after must be 0 (disabled) or a positive number of mutations, got "
            ++ show (mcReclusterAfter c))
  | otherwise = Right ()

-- | Merge two MCPConfig values: project overrides global.
-- A field in project is considered "explicit" if it differs from the default.
mergeMCPConfig :: MCPConfig -> MCPConfig -> MCPConfig
mergeMCPConfig global project = MCPConfig
  { mcMaxRequestNodes = if mcMaxRequestNodes project /= mcMaxRequestNodes defaultMCPConfig
                           then mcMaxRequestNodes project
                           else mcMaxRequestNodes global
  , mcRequestTimeout  = if mcRequestTimeout project /= mcRequestTimeout defaultMCPConfig
                           then mcRequestTimeout project
                           else mcRequestTimeout global
  , mcReclusterAfter  = if mcReclusterAfter project /= mcReclusterAfter defaultMCPConfig
                           then mcReclusterAfter project
                           else mcReclusterAfter global
  }
