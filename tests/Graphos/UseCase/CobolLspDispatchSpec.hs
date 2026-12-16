{-# LANGUAGE OverloadedStrings #-}
-- | Upper-case COBOL extensions reach the COBOL language server and its
-- @lsp:@ entry (cobol-language-support, extraction "Built-in COBOL
-- extractor": the three extensions are matched without case in
-- language-server dispatch). A mixed-case group (@a.cbl@ and @Z.CBL@) is one
-- group whose session is found and configured whichever file comes first.
module Graphos.UseCase.CobolLspDispatchSpec (spec) where

import Test.Hspec
import Data.IORef (newIORef, modifyIORef', readIORef)
import Data.List (sort)
import qualified Data.Map.Strict as Map
import System.IO.Temp (withSystemTempDirectory)
import System.FilePath ((</>))

import Graphos.Domain.Config (defaultOtelConfig)
import Graphos.Domain.Config.Extraction (LSPServerConfig(..), lspServer)
import Graphos.Domain.Logging (LogLevel(..))
import Graphos.Infrastructure.Logging (defaultLogEnv)
import Graphos.Infrastructure.Observability.SDK (initObservability)
import Graphos.Infrastructure.Wiring (productionAppEnv)
import Graphos.UseCase.AppEnv (AppEnv(..))
import Graphos.UseCase.Extract.LSP
  ( LSPGroupResult(..), LSPFallback(..), LSPFallbackReason(..)
  , doExtractWithSharedLSP, extractFromFile, groupByLSPServer )
import Graphos.UseCase.Port.ExtractionPort (ExtractionPort(..), LSPSessionOptions(..))

spec :: Spec
spec = describe "COBOL language-server dispatch with upper-case extensions" $ do
  let servers = Map.fromList [(".cbl", ("superbol-free", ["lsp"])), (".py", ("pylsp", []))]

  it "groups a.cbl and Z.CBL under one server" $
    [ (cmd, sort fs) | (cmd, fs) <- groupByLSPServer servers ["Z.CBL", "a.cbl", "x.py", "notes.CBLX"] ]
      `shouldMatchList` [("superbol-free", ["Z.CBL", "a.cbl"]), ("pylsp", ["x.py"]), ("stub", ["notes.CBLX"])]

  it "finds and configures the session by the lower-case extension, upper-case file first" $
    withSystemTempDirectory "graphos-cobol-lsp" $ \tmp -> do
      (appEnv, looked, sessions) <- fakeEnv tmp
      fbs <- lgrFallbacks <$> doExtractWithSharedLSP appEnv tmp "superbol-free" ["Z.CBL", "a.cbl"]
      readIORef looked `shouldReturn` [".cbl"]
      map lsoTimeoutSeconds <$> readIORef sessions `shouldReturn` [77]
      -- the fake server refuses the connection: both files fall back with
      -- the connection's error, not "no longer available"
      map (\f -> (lfReason f, lfMessage f)) fbs
        `shouldBe` replicate 2 (FallbackConnectionFailed, "connection to 'superbol-free' failed: no server in this test")

  it "reads a single upper-case file through the .cbl entry" $
    withSystemTempDirectory "graphos-cobol-lsp" $ \tmp -> do
      (appEnv, looked, sessions) <- fakeEnv tmp
      _ <- extractFromFile appEnv "PAYROLL.CBL"
      readIORef looked `shouldReturn` [".cbl"]
      map lsoTimeoutSeconds <$> readIORef sessions `shouldReturn` [77]
  where
    -- The production env with an LSP port that knows only @.cbl@ (and an
    -- @lsp:@ entry with a 77 s timeout for it), records every lookup and
    -- every session it is asked for, and connects to nothing.
    fakeEnv tmp = do
      logEnv <- defaultLogEnv LogError
      obsEnv <- initObservability LogError defaultOtelConfig Nothing (tmp </> "debug")
      looked <- newIORef []
      sessions <- newIORef []
      let base = productionAppEnv logEnv obsEnv
          cfg = (lspServer "superbol-free" ["lsp"] "cobol") { lspTimeoutSeconds = 77 }
          ep = (extractionPort base)
            { epFindLSPServer = \ext -> do
                modifyIORef' looked (++ [ext])
                pure (if ext == ".cbl" then Just ("superbol-free", ["lsp"]) else Nothing)
            , epLSPServerConfig = \ext -> if ext == ".cbl" then Just cfg else Nothing
            , epConnectLSP = \opts -> do
                modifyIORef' sessions (++ [opts])
                pure (Left "no server in this test")
            }
      pure (base { extractionPort = ep }, looked, sessions)
