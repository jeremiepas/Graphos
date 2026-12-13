{-# LANGUAGE CPP #-}
-- | Critique backend selection for the pipeline (AVI-1677, rollout).
--
-- Two switches decide which implementation scores surprising connections:
--
-- 1. the Cabal flag @lean-critique@ (build time, default off) decides
--    whether @graphos-lean-critique@ is linked at all;
-- 2. @GRAPHOS_CRITIQUE_BACKEND@ (@auto@ | @haskell@ | @lean@, run time)
--    chooses among what the build provides.
--
-- Without the flag every request resolves to the Haskell reference. With it,
-- @auto@ and @lean@ select Lean after the ABI check, and @haskell@ is the
-- kill switch that needs no rebuild. The decision itself is the pure
-- 'decideCritiqueBackend'; this module only gathers the inputs.
module Graphos.Infrastructure.Critique.Backend
  ( selectCritiqueBackend
  , linkedLeanCritique
  , leanCritiqueLinked
  , leanCritiqueAdapterAbi
  , pinnedLeanCritiqueVersion
  , pinnedLeanCritiqueSemver
  ) where

import Data.Text (Text)
import Data.Word (Word32)
import System.Environment (lookupEnv)

import Graphos.Domain.Critique
#ifdef LEAN_CRITIQUE
import Graphos.Infrastructure.Critique.Lean
  ( leanCritiqueAbiVersion, leanCritiqueSemver
  , leanCritiqueHeaderAbiVersion, leanCritiqueHeaderSemver
  , leanSurpriseScorer )
#endif

-- | The C ABI version this adapter implements (ABI v0).
leanCritiqueAdapterAbi :: Word32
leanCritiqueAdapterAbi = 0

-- | The release Graphos pins. Must equal @LEAN_CRITIQUE_VERSION@ in
-- @scripts/lean-critique/pin.env@ (checked by the default test suite).
pinnedLeanCritiqueVersion :: Text
pinnedLeanCritiqueVersion = "0.2.1"

-- | 'pinnedLeanCritiqueVersion' packed as @major*10000 + minor*100 + patch@.
pinnedLeanCritiqueSemver :: Word32
pinnedLeanCritiqueSemver = 201

-- | 'True' when this build links @graphos-lean-critique@ (the
-- @lean-critique@ Cabal flag), known at compile time.
leanCritiqueLinked :: Bool
#ifdef LEAN_CRITIQUE
leanCritiqueLinked = True
#else
leanCritiqueLinked = False
#endif

-- | What the linked library reports, or 'Nothing' when the build does not
-- link it.
linkedLeanCritique :: IO (Maybe LinkedLeanCritique)
#ifdef LEAN_CRITIQUE
linkedLeanCritique = do
  libAbi <- leanCritiqueAbiVersion
  libSemver <- leanCritiqueSemver
  pure $ Just LinkedLeanCritique
    { llcHeaderAbi     = leanCritiqueHeaderAbiVersion
    , llcLibraryAbi    = libAbi
    , llcHeaderSemver  = leanCritiqueHeaderSemver
    , llcLibrarySemver = libSemver
    , llcPinnedSemver  = pinnedLeanCritiqueSemver
    , llcScorer        = leanSurpriseScorer
    }
#else
linkedLeanCritique = pure Nothing
#endif

-- | Read @GRAPHOS_CRITIQUE_BACKEND@ and select the backend. An unparsable
-- value falls back to the Haskell reference
-- ('decideCritiqueBackendFromSetting').
selectCritiqueBackend :: IO CritiqueBackendSelection
selectCritiqueBackend = do
  raw <- lookupEnv critiqueBackendEnvVar
  linked <- linkedLeanCritique
  pure (decideCritiqueBackendFromSetting leanCritiqueAdapterAbi linked raw)
