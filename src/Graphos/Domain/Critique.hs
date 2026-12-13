-- | The critique-scoring contract shared by the Haskell reference and the
-- Lean 4 bridge (AVI-1677).
--
-- 'Graphos.Domain.Analysis.surpriseScore' is the reference implementation of
-- the surprise score. The Lean library @graphos-lean-critique@ exposes the
-- same numeric arm through a scalar C ABI (ABI v0, frozen in
-- @openspec/changes/AVI-1677-lean4-critique-replacement/contract-inventory.md@).
-- This module holds the parts of that contract that do not depend on the
-- library being linked, so the default build can test them:
--
-- * 'SurpriseInputs' / 'confidenceX10': the ABI v0 argument encoding.
-- * 'abiV0ReferenceScore': a Haskell model of the ABI, normalisation
--   included, used as the oracle over the full @uint8_t@ input domain.
-- * 'SurpriseScoring': which implementation scores surprises.
-- * 'CritiqueBackend' and 'decideCritiqueBackend': rollout and fallback
--   selection, pure so every branch is testable without the library.
module Graphos.Domain.Critique
  ( -- * ABI v0 encoding
    SurpriseInputs(..)
  , confidenceX10
  , normaliseSurpriseInputs
  , abiV0ReferenceScore
  , abiV0Domain
    -- * Scoring implementations
  , SurpriseScorer(..)
  , SurpriseScoring(..)
  , scoreSurpriseInputs
    -- * Backend selection
  , CritiqueBackend(..)
  , critiqueBackendText
  , CritiqueBackendRequest(..)
  , parseCritiqueBackendRequest
  , critiqueBackendEnvVar
  , LinkedLeanCritique(..)
  , CritiqueBackendSelection(..)
  , decideCritiqueBackend
  , decideCritiqueBackendFromSetting
  , packedSemverText
  ) where

import Data.Char (toLower)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Word (Word8, Word32, Word64)

-- ───────────────────────────────────────────────
-- ABI v0 encoding
-- ───────────────────────────────────────────────

-- | The four scalar arguments of @graphos_surprise_score@ (ABI v0).
data SurpriseInputs = SurpriseInputs
  { siConfX10       :: !Word8  -- ^ confidence * 10, floored, clamped to 0..10
  , siCrossFiletype :: !Word8  -- ^ 1 when the endpoints differ in file category
  , siCrossComm     :: !Word8  -- ^ 1 when both endpoints have different communities
  , siInferred      :: !Word8  -- ^ 1 when the edge relation is 'Inferred'
  } deriving (Eq, Ord, Show)

-- | Confidence encoded as @floor (c * 10)@ clamped to @0..10@.
--
-- The value is computed by counting the decimal thresholds @0.1 .. 1.0@ that
-- @c@ reaches rather than by multiplying: @c * 10@ rounds in binary floating
-- point (the largest double below 0.9 times 10 floors to 9, not 8), so
-- @floor (c * 10)@ only matches the reference comparisons @c < 0.3@ /
-- @c < 0.8@ by numeric accident. Comparing against the same 'Double' literals
-- the reference uses makes the encoding exact by construction.
--
-- NaN fails every comparison in the reference (bonus 1, the "otherwise"
-- bucket), so it encodes as 10.
confidenceX10 :: Double -> Word8
confidenceX10 c
  | isNaN c   = 10
  | otherwise = fromIntegral (length (takeWhile (<= c) thresholds))
  where
    thresholds :: [Double]
    thresholds = [0.1, 0.2, 0.3, 0.4, 0.5, 0.6, 0.7, 0.8, 0.9, 1.0]

-- | The normalisation the library's C shim applies before scoring:
-- confidence clamps to 10, a flag is set only when it is exactly 1.
normaliseSurpriseInputs :: SurpriseInputs -> SurpriseInputs
normaliseSurpriseInputs (SurpriseInputs c f m i) =
  SurpriseInputs (min 10 c) (flag f) (flag m) (flag i)
  where flag x = if x == 1 then 1 else 0

-- | Haskell model of @graphos_surprise_score@ (ABI v0), total over every
-- @uint8_t@ argument. Equal to the reference 'surpriseScore' on encoded
-- inputs (tested), and the oracle the Lean library is compared against.
abiV0ReferenceScore :: SurpriseInputs -> Word64
abiV0ReferenceScore raw =
  let SurpriseInputs c f m i = normaliseSurpriseInputs raw
      confBonus | c < 3 = 3
                | c < 8 = 2
                | otherwise = 1
      semBonus | i == 1 = case confBonus of
                            3 -> 4
                            2 -> 3
                            _ -> 2
               | otherwise = 0
  in confBonus + 2 * fromIntegral f + fromIntegral m + semBonus

-- | Every normalised ABI v0 input: 11 confidence values times three flags
-- (88 rows). The golden score table covers exactly this domain.
abiV0Domain :: [SurpriseInputs]
abiV0Domain =
  [ SurpriseInputs c f m i | c <- [0 .. 10], f <- [0, 1], m <- [0, 1], i <- [0, 1] ]

-- ───────────────────────────────────────────────
-- Scoring implementations
-- ───────────────────────────────────────────────

-- | A scalar scorer with the ABI v0 shape. The Lean adapter provides one
-- backed by @graphos_surprise_score@.
newtype SurpriseScorer = SurpriseScorer
  { runSurpriseScorer :: Word8 -> Word8 -> Word8 -> Word8 -> Word64 }

-- | Which implementation scores surprising connections.
data SurpriseScoring
  = ReferenceScoring
    -- ^ the Haskell 'Graphos.Domain.Analysis.surpriseScore' (default)
  | AbiScoring !SurpriseScorer
    -- ^ an ABI v0 scorer over 'SurpriseInputs' (the Lean library)

-- | Score encoded inputs with an ABI scorer.
scoreSurpriseInputs :: SurpriseScorer -> SurpriseInputs -> Word64
scoreSurpriseInputs (SurpriseScorer f) (SurpriseInputs c ft cm inf) = f c ft cm inf

-- ───────────────────────────────────────────────
-- Backend selection (rollout + fallback)
-- ───────────────────────────────────────────────

-- | The backend that serves the critique surface.
data CritiqueBackend = HaskellBackend | LeanBackend
  deriving (Eq, Show, Enum, Bounded)

critiqueBackendText :: CritiqueBackend -> Text
critiqueBackendText HaskellBackend = "haskell"
critiqueBackendText LeanBackend    = "lean"

-- | What the configuration asks for.
--
-- * 'RequestAuto' (default): Lean when the build linked a compatible
--   library, Haskell otherwise.
-- * 'RequestHaskell': the Haskell reference, even when Lean is linked
--   (the rollout kill switch, no rebuild needed).
-- * 'RequestLean': Lean; falls back to Haskell with a reason when the
--   library is absent or incompatible.
data CritiqueBackendRequest = RequestAuto | RequestHaskell | RequestLean
  deriving (Eq, Show, Enum, Bounded)

-- | Environment variable read by the pipeline to pick the backend.
critiqueBackendEnvVar :: String
critiqueBackendEnvVar = "GRAPHOS_CRITIQUE_BACKEND"

-- | Parse the configured request. Unset or empty means 'RequestAuto'; an
-- unknown value is an error ('decideCritiqueBackendFromSetting' falls back to
-- the Haskell reference on it).
parseCritiqueBackendRequest :: Maybe String -> Either Text CritiqueBackendRequest
parseCritiqueBackendRequest Nothing = Right RequestAuto
parseCritiqueBackendRequest (Just raw) =
  case map toLower (T.unpack (T.strip (T.pack raw))) of
    ""        -> Right RequestAuto
    "auto"    -> Right RequestAuto
    "haskell" -> Right RequestHaskell
    "lean"    -> Right RequestLean
    other     -> Left (T.pack ("unknown " ++ critiqueBackendEnvVar ++ " value "
                               ++ show other ++ " (expected auto, haskell or lean)"))

-- | What the linked Lean library reports, next to what this build expects.
data LinkedLeanCritique = LinkedLeanCritique
  { llcHeaderAbi    :: !Word32  -- ^ @GRAPHOS_LEAN_CRITIQUE_ABI_VERSION@ (compile time)
  , llcLibraryAbi   :: !Word32  -- ^ @graphos_lean_critique_abi_version()@ (link time)
  , llcHeaderSemver :: !Word32  -- ^ @GRAPHOS_LEAN_CRITIQUE_SEMVER@ (compile time)
  , llcLibrarySemver :: !Word32 -- ^ @graphos_lean_critique_semver()@ (link time)
  , llcPinnedSemver :: !Word32  -- ^ the release Graphos pins
  , llcScorer       :: !SurpriseScorer
  }

-- | The outcome of backend selection, logged by the pipeline.
data CritiqueBackendSelection = CritiqueBackendSelection
  { cbsBackend  :: !CritiqueBackend
  , cbsScoring  :: SurpriseScoring
  , cbsReason   :: !Text    -- ^ why this backend serves the critique surface
  , cbsWarnings :: ![Text]  -- ^ non-fatal findings (version drift)
  }

-- | Pick the backend. ABI mismatch (header vs library, or either vs ABI 0)
-- forces the Haskell fallback; a release-version mismatch only warns, per
-- the @lean-critique-bridge@ spec ("Consumer detects a stale build").
decideCritiqueBackend
  :: Word32                     -- ^ the ABI version this Graphos adapter implements
  -> Maybe LinkedLeanCritique   -- ^ 'Nothing' when built without @lean-critique@
  -> CritiqueBackendRequest
  -> CritiqueBackendSelection
decideCritiqueBackend _ _ RequestHaskell =
  haskellWith "Haskell reference requested (GRAPHOS_CRITIQUE_BACKEND=haskell)" []
decideCritiqueBackend _ Nothing req =
  haskellWith (case req of
                 RequestLean -> "fallback: Lean backend requested but this build does not link graphos-lean-critique (cabal flag lean-critique is off)"
                 _           -> "Lean backend not linked (cabal flag lean-critique is off)")
              []
decideCritiqueBackend expectedAbi (Just l) _
  | llcHeaderAbi l /= expectedAbi || llcLibraryAbi l /= expectedAbi =
      haskellWith ("fallback: graphos-lean-critique ABI mismatch (adapter "
                   <> showT expectedAbi <> ", header " <> showT (llcHeaderAbi l)
                   <> ", library " <> showT (llcLibraryAbi l) <> ")")
                  []
  | otherwise =
      CritiqueBackendSelection
        { cbsBackend  = LeanBackend
        , cbsScoring  = AbiScoring (llcScorer l)
        , cbsReason   = "graphos-lean-critique " <> packedSemverText (llcLibrarySemver l)
                        <> " linked (ABI " <> showT (llcLibraryAbi l) <> ")"
        , cbsWarnings = semverWarnings
        }
  where
    semverWarnings =
      [ "graphos-lean-critique release drift: library " <> packedSemverText (llcLibrarySemver l)
        <> ", header " <> packedSemverText (llcHeaderSemver l)
      | llcLibrarySemver l /= llcHeaderSemver l ] ++
      [ "graphos-lean-critique " <> packedSemverText (llcLibrarySemver l)
        <> " differs from the pinned " <> packedSemverText (llcPinnedSemver l)
      | llcLibrarySemver l /= llcPinnedSemver l ]

-- | 'decideCritiqueBackend' on the raw @GRAPHOS_CRITIQUE_BACKEND@ value. An
-- unparsable value selects the Haskell reference as a fallback (never Lean):
-- a typo must not switch backends.
decideCritiqueBackendFromSetting
  :: Word32 -> Maybe LinkedLeanCritique -> Maybe String -> CritiqueBackendSelection
decideCritiqueBackendFromSetting expectedAbi linked raw =
  case parseCritiqueBackendRequest raw of
    Right req -> decideCritiqueBackend expectedAbi linked req
    Left err  -> haskellWith ("fallback: " <> err <> "; serving the Haskell reference") []

-- | The Haskell reference, with the reason it was selected.
haskellWith :: Text -> [Text] -> CritiqueBackendSelection
haskellWith reason ws = CritiqueBackendSelection HaskellBackend ReferenceScoring reason ws

-- | Render a packed SemVer (@major*10000 + minor*100 + patch@) as @M.m.p@.
packedSemverText :: Word32 -> Text
packedSemverText v =
  T.intercalate "." (map showT [v `div` 10000, (v `div` 100) `mod` 100, v `mod` 100])

showT :: Show a => a -> Text
showT = T.pack . show
