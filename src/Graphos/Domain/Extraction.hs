-- | Extraction schema and validation.
module Graphos.Domain.Extraction
  ( -- * Type classes for extraction
    Extractor(..)
  , ExtractionResult(..)

    -- * External command extraction outcomes
  , CommandOutcome(..)

    -- * Corpus context of the per-file import resolvers
  , ImportContext(..)
  , RootNames(..)
  , emptyImportContext

    -- * Validation
  , validateExtraction

    -- * LSP extraction types
  , LSPSymbol(..)
  , LSPDocumentSymbol(..)
  , LSPReference(..)
  , LSPCallHierarchyItem(..)
  ) where

import Data.Aeson (FromJSON(..), ToJSON, withObject, (.:), (.:?), (.!=))
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import GHC.Generics (Generic)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (toText)
import Graphos.Domain.Types

class Extractor a where
  extract :: a -> FilePath -> IO Extraction

data ExtractionResult a = ExtractionResult
  { resultData    :: a
  , resultTokens  :: (Int, Int)
  } deriving (Eq, Show)

-- | Outcome of one external-command extraction (custom-extractors 3.3).
--
-- 'CommandProduced' carries the decoded, id-qualified extraction; the other
-- constructors say why a file contributed nothing: it was gated (sensitive,
-- ignored, or command extractors disabled — no process was spawned) or the
-- invocation failed (non-zero exit, timeout, oversized/malformed output). The
-- build never aborts on either: the caller records the error on the result
-- and falls back to a stub node for that file.
data CommandOutcome
  = CommandProduced Extraction
  | CommandSkipped Text
  | CommandFailed ExtractionError
  deriving (Eq, Show)

-- | What a per-file import resolver needs to know about the whole corpus,
-- computed once per build before the files are extracted
-- (python-import-resolution D2), and saved with the build so watch mode
-- resolves the changed files against the same roots.
--
-- 'icPythonRoots' are the Python source roots, in the path form of the
-- extracted files. When 'icPythonRootsConfigured' is set they come from a
-- @resolve: { ".py": { kind: package, roots } }@ entry and are tried in the
-- order written; otherwise they were discovered from the corpus and each
-- importing file tries them nearest first. 'icPythonNames' holds the
-- top-level names of every root and script directory, read off the Python
-- files of the corpus (so a data directory offers no name).
-- 'icCorpusBounds' are the directories discovery stays within.
--
-- 'icIncludeRoots' and 'icIncludeFiles' serve the C/C++ @#include@ resolver
-- (tree-sitter-missing-grammars): the include roots, in lookup order, and
-- every C/C++ file of the corpus keyed by its normalised path (no leading
-- @./@, no @..@), mapped to the path as extracted. Both are in normalised
-- form; a context saved before they existed reads back with both empty.
--
-- 'icCobolFiles' and 'icCobolFormats' serve COBOL (cobol-language-support):
-- every COBOL file of the corpus in the path form of the extracted files
-- (sorted), which the @COPY@ resolver indexes, and the source format chosen
-- for each (@"fixed"@ / @"free"@, spec rules 1–5, from the extractor setting
-- and the corpus majority). A context saved before they existed reads back
-- with both empty.
data ImportContext = ImportContext
  { icPythonRoots           :: ![FilePath]
  , icPythonRootsConfigured :: !Bool
  , icPythonNames           :: !(Map.Map FilePath RootNames)
  , icCorpusBounds          :: ![FilePath]
  , icIncludeRoots          :: ![FilePath]
  , icIncludeFiles          :: !(Map.Map FilePath FilePath)
  , icCobolFiles            :: ![FilePath]
  , icCobolFormats          :: !(Map.Map FilePath Text)
  } deriving (Eq, Show, Generic)

instance ToJSON ImportContext

instance FromJSON ImportContext where
  parseJSON = withObject "ImportContext" $ \o -> ImportContext
    <$> o .: "icPythonRoots"
    <*> o .: "icPythonRootsConfigured"
    <*> o .: "icPythonNames"
    <*> o .: "icCorpusBounds"
    <*> o .:? "icIncludeRoots" .!= []
    <*> o .:? "icIncludeFiles" .!= Map.empty
    <*> o .:? "icCobolFiles" .!= []
    <*> o .:? "icCobolFormats" .!= Map.empty

-- | The top-level names a directory offers to an absolute import: module
-- files (@x.py@) and packages (a directory holding Python files, with or
-- without an @__init__.py@).
data RootNames = RootNames
  { rnModules  :: !(Set Text)
  , rnPackages :: !(Set Text)
  } deriving (Eq, Show, Generic)

instance ToJSON RootNames
instance FromJSON RootNames

-- | No corpus knowledge: the Python resolver then discovers the roots of the
-- importing file alone.
emptyImportContext :: ImportContext
emptyImportContext = ImportContext [] False Map.empty [] [] Map.empty [] Map.empty

validateExtraction :: Extraction -> Either [Text] Extraction
validateExtraction ext =
  let nodes = Map.elems (extractionNodes ext)
      edges = Map.elems (extractionEdges ext)
      errors = []
        <> validateNodeIds nodes
        <> validateEdges edges
  in if null errors
     then Right ext
     else Left errors
  where
    validateNodeIds nodes =
      let duplicateIds = [toText nid | nid <- nodeLabel <$> nodes
                               , length (filter (== nid) (nodeLabel <$> nodes)) > 1]
      in ["Duplicate node labels: " <> T.intercalate ", " (take 5 duplicateIds) | not (null duplicateIds)]
        ++ ["Empty node ID in extraction" | any (T.null . nodeId) nodes]
    validateEdges edges =
      ["Empty source in edge" | any (T.null . edgeSource) edges]
      ++ ["Empty target in edge" | any (T.null . edgeTarget) edges]
      ++ ["Invalid confidence score" | any (\e -> let Confidence c = edgeConfidence e in c < 0 || c > 1) edges]

-- ───────────────────────────────────────────────
-- LSP extraction types
-- ───────────────────────────────────────────────

-- | A symbol extracted via LSP documentSymbol
data LSPSymbol = LSPSymbol
  { lspSymName           :: Text
  , lspSymKind           :: Int  -- LSP SymbolKind
  , lspSymRange          :: (Int, Int)  -- (startLine, endLine)
  , lspSymChildren       :: [LSPSymbol]
  } deriving (Eq, Show)

-- | Document symbols response from LSP
data LSPDocumentSymbol = LSPDocumentSymbol
  { lspDocSymName      :: Text
  , lspDocSymKind      :: Int
  , lspDocSymDetail    :: Maybe Text
  , lspDocSymStartLine :: Int
  , lspDocSymEndLine   :: Int
  } deriving (Eq, Show)

-- | A reference location from LSP
data LSPReference = LSPReference
  { lspRefUri        :: Text
  , lspRefStartLine  :: Int
  , lspRefStartChar  :: Int
  } deriving (Eq, Show)

-- | Call hierarchy item from LSP
data LSPCallHierarchyItem = LSPCallHierarchyItem
  { lspCallName :: Text
  , lspCallKind :: Int
  , lspCallUri  :: Text
  , lspCallRange :: (Int, Int)  -- (startLine, endLine)
  } deriving (Eq, Show)