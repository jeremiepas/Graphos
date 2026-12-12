-- | @graphos research@ command runner, kept out of @app/Main.hs@ so the
-- output contract (which files are written, what reaches stdout) is
-- testable.
--
-- Output rules:
--
-- * no flag            -> HTML file only (unchanged default);
-- * @--json@           -> one 'ResearchView' JSON document on stdout, no file;
-- * @--json --html@    -> JSON on stdout and the HTML file;
-- * @--html@           -> HTML file only.
--
-- Progress and errors go to stderr, never to stdout.
module Graphos.CLI.Research
  ( ResearchRun(..)
  , runResearch
  , resolveResearchTerms
  , researchOptionsFromCli
  , researchHtmlPath
  , researchSlug
  , wantsHtml
  ) where

import Control.Exception (IOException, try)
import Data.Aeson (encode)
import qualified Data.ByteString.Lazy as BL
import Data.Char (isAsciiLower, isAsciiUpper, isDigit)
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Time.Clock as Clock
import qualified Data.Time.Format as TF
import System.Directory (createDirectoryIfMissing, doesFileExist)
import System.FilePath ((</>), takeDirectory)

import Graphos.CLI.Parser (ResearchArgs(..))
import Graphos.Domain.Query.Research (ResearchView)
import Graphos.Infrastructure.Export.HTML (renderResearchHtmlTitled)
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeTextFileAtomic)
import Graphos.UseCase.Load (LoadResult)
import Graphos.UseCase.Query.Render (CommonQueryOpts(..))
import Graphos.UseCase.Query.Research
  ( ResearchOptions(..), defaultResearchOptions, researchFromLoadIO
  , normaliseTerms, parseTermsFileContent )

-- | What a research run produced.
data ResearchRun = ResearchRun
  { rrView     :: ResearchView
  , rrHtmlPath :: Maybe FilePath   -- ^ the HTML file written, if any
  , rrJson     :: Maybe BL.ByteString  -- ^ the JSON document for stdout, if requested
  }

-- | HTML is written when asked for, or when JSON was not asked for.
wantsHtml :: ResearchArgs -> CommonQueryOpts -> Bool
wantsHtml ra cqo = raHtml ra || not (cqoJson cqo)

-- | Map the uniform query-family flags onto the research options.
researchOptionsFromCli :: CommonQueryOpts -> ResearchOptions
researchOptionsFromCli cqo = defaultResearchOptions
  { roBudget     = cqoBudget cqo
  , roEdgeMode   = cqoEdges cqo
  , roLabelWidth = case cqoMaxLabelChars cqo of
      Just n | n > 0 -> n
      _              -> cqoLabelWidth cqo
  , roMaxNodes   = cqoMaxNodes cqo
  , roScope      = cqoPath cqo
  }

-- | Positional terms followed by the @--terms-file@ terms; duplicates and
-- blanks removed, first-seen order kept. A missing or unreadable file, or
-- an empty resulting term list, is an error.
resolveResearchTerms :: [Text] -> Maybe FilePath -> IO (Either Text [Text])
resolveResearchTerms positional mFile = do
  fileTerms <- case mFile of
    Nothing -> pure (Right [])
    Just path -> do
      exists <- doesFileExist path
      if not exists
        then pure (Left (T.pack ("terms file not found: " ++ path)))
        else do
          r <- try (TIO.readFile path) :: IO (Either IOException Text)
          pure $ case r of
            Left e  -> Left (T.pack ("cannot read terms file " ++ path ++ ": " ++ show e))
            Right c -> Right (parseTermsFileContent c)
  pure $ do
    fts <- fileTerms
    case normaliseTerms (positional ++ fts) of
      [] -> Left "no query terms: give at least one non-empty TERM"
      ts -> Right ts

-- | Filename-safe form of a label: characters outside @[A-Za-z0-9._-]@
-- become @-@, and a leading dot is replaced so the file is never hidden or
-- a path component.
researchSlug :: Text -> String
researchSlug lbl =
  case map safe (T.unpack (T.strip lbl)) of
    []       -> "research"
    ('.':cs) -> '-' : cs
    cs       -> cs
  where
    safe c
      | isAsciiLower c || isAsciiUpper c || isDigit c || c `elem` ("._-" :: String) = c
      | otherwise = '-'

-- | HTML output path: @--output@ wins; otherwise
-- @<outDir>/research-<slug(label) or timestamp>.html@.
researchHtmlPath :: FilePath -> Maybe FilePath -> Maybe Text -> String -> FilePath
researchHtmlPath _ (Just out) _ _ = out
researchHtmlPath outDir Nothing mLabel ts =
  let suffix = case mLabel of
        Just l | not (T.null (T.strip l)) -> researchSlug l
        _ -> ts
   in outDir </> ("research-" ++ suffix ++ ".html")

-- | Build the view and write the requested outputs. The caller prints
-- 'rrJson' to stdout.
runResearch
  :: FilePath        -- ^ effective output directory
  -> ResearchArgs
  -> CommonQueryOpts
  -> LoadResult
  -> IO (Either Text ResearchRun)
runResearch outDir ra cqo lr = do
  eTerms <- resolveResearchTerms (raTerms ra) (raTermsFile ra)
  case eTerms of
    Left err -> pure (Left err)
    Right terms -> do
      rv <- researchFromLoadIO (researchOptionsFromCli cqo) lr terms (raSeeds ra)
      mHtml <-
        if wantsHtml ra cqo
          then do
            now <- Clock.getCurrentTime
            let ts = TF.formatTime TF.defaultTimeLocale "%Y%m%dT%H%M%S" now
                path = researchHtmlPath outDir (raOutput ra) (raLabel ra) ts
            createDirectoryIfMissing True (takeDirectory path)
            writeTextFileAtomic path (renderResearchHtmlTitled (raLabel ra) rv)
            pure (Just path)
          else pure Nothing
      pure (Right ResearchRun
        { rrView = rv
        , rrHtmlPath = mHtml
        , rrJson = if cqoJson cqo then Just (encode rv) else Nothing
        })
