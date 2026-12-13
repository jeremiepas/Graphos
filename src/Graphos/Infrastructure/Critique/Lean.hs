{-# LANGUAGE CApiFFI #-}
{-# LANGUAGE ForeignFunctionInterface #-}

-- | Compile-time bridge to the Lean 4 critique library (AVI-1677).
--
-- This module is only compiled when the @lean-critique@ Cabal flag is
-- enabled.  In that mode Graphos links @libgraphoslean@ (produced from the
-- @graphos-lean-critique@ project, pinned in @scripts/lean-critique/pin.env@)
-- at build time and calls the exported C ABI through @foreign import@.
-- When the flag is disabled the Haskell critique implementation in
-- "Graphos.Domain.Analysis" remains the sole backend, which keeps the default
-- build free of any Lean toolchain dependency.
--
-- The header constants are read with @capi@ imports, so they are the values
-- of the @graphos_lean_critique.h@ this build compiled against, while the
-- function imports report what the linked library implements. Comparing the
-- two is the version check of the @lean-critique-bridge@ spec.
module Graphos.Infrastructure.Critique.Lean
  ( leanCritiqueAvailable
  , leanCritiqueAbiVersion
  , leanCritiqueSemver
  , leanCritiqueHeaderAbiVersion
  , leanCritiqueHeaderSemver
  , leanSurpriseScore
  , leanSurpriseScorer
  , leanCritiqueConfig
  ) where

import Data.Word (Word8, Word32, Word64)

import Graphos.Domain.Critique (SurpriseScorer(..))

-- | 'True' only when this module has been compiled against the linked Lean
-- library.  Callers use it to select between the Lean backend and the Haskell
-- reference implementation.
leanCritiqueAvailable :: Bool
leanCritiqueAvailable = True

-- | ABI version reported by the linked library.  Must agree with
-- 'leanCritiqueHeaderAbiVersion'.
leanCritiqueAbiVersion :: IO Word32
leanCritiqueAbiVersion = c_leanCritiqueAbiVersion

-- | Packed SemVer (@major*10000 + minor*100 + patch@) of the linked release.
leanCritiqueSemver :: IO Word32
leanCritiqueSemver = c_leanCritiqueSemver

-- | @GRAPHOS_LEAN_CRITIQUE_ABI_VERSION@ from the header used at build time.
leanCritiqueHeaderAbiVersion :: Word32
leanCritiqueHeaderAbiVersion = c_headerAbiVersion

-- | @GRAPHOS_LEAN_CRITIQUE_SEMVER@ from the header used at build time.
leanCritiqueHeaderSemver :: Word32
leanCritiqueHeaderSemver = c_headerSemver

-- | Numeric score arm mirroring 'Graphos.Domain.Analysis.surpriseScore'.
-- Arguments are the frozen ABI v0 encoding (see contract-inventory.md).
-- The C entry point is pure, allocation free and needs no Lean runtime
-- initialisation (header contract), so it is imported as a pure function.
leanSurpriseScore :: Word8 -> Word8 -> Word8 -> Word8 -> Word64
leanSurpriseScore = c_leanSurpriseScore

-- | 'leanSurpriseScore' as a scorer for 'Graphos.Domain.Analysis.analyzeWith'.
leanSurpriseScorer :: SurpriseScorer
leanSurpriseScorer = SurpriseScorer leanSurpriseScore

-- | Configuration query for the Lean critique bridge: availability and the
-- ABI version of the linked library.
{-# NOINLINE leanCritiqueConfig #-}
leanCritiqueConfig :: IO (Bool, Word32)
leanCritiqueConfig = do
  v <- leanCritiqueAbiVersion
  pure (leanCritiqueAvailable, v)

foreign import ccall unsafe "graphos_lean_critique_abi_version"
  c_leanCritiqueAbiVersion :: IO Word32

foreign import ccall unsafe "graphos_lean_critique_semver"
  c_leanCritiqueSemver :: IO Word32

foreign import ccall unsafe "graphos_surprise_score"
  c_leanSurpriseScore :: Word8 -> Word8 -> Word8 -> Word8 -> Word64

foreign import capi "graphos_lean_critique.h value GRAPHOS_LEAN_CRITIQUE_ABI_VERSION"
  c_headerAbiVersion :: Word32

foreign import capi "graphos_lean_critique.h value GRAPHOS_LEAN_CRITIQUE_SEMVER"
  c_headerSemver :: Word32
