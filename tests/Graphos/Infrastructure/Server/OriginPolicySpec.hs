{-# LANGUAGE OverloadedStrings #-}
-- | Origin and Host policy of @graphos serve@ (#383): the Host guard against
-- DNS rebinding and the read policy of the static files (@graph.json@).
module Graphos.Infrastructure.Server.OriginPolicySpec (spec) where

import Test.Hspec
import Control.Exception (bracket)
import Control.Monad (forM_)
import qualified Data.ByteString.Builder as B
import qualified Data.ByteString.Lazy as BSL
import Data.ByteString (ByteString)
import Data.IORef (newIORef, readIORef, writeIORef, modifyIORef)
import Network.HTTP.Types
  ( Method, Status, ResponseHeaders, RequestHeaders, methodGet, methodOptions
  , status200, status403, decodePathSegments )
import Network.Wai
import Network.Wai.Internal (ResponseReceived(..))
import System.Environment (lookupEnv, setEnv, unsetEnv)
import System.FilePath ((</>))
import System.IO.Temp (withSystemTempDirectory)

import Graphos.Infrastructure.Server.OriginPolicy
  ( OriginCheck(..), classifyOrigin, hostAllowed, hostGuard, isLoopbackOrigin
  , parseAllowedOrigins, rewriteOriginHeaders )
import Graphos.Infrastructure.Server.Static (staticApp, serveAppGuarded)
import Graphos.Infrastructure.Server.ViewAPI (newViewCatalog)
import Graphos.UseCase.Query.SliceSpec (pagingFixture)

runReq :: Application -> Method -> ByteString -> Maybe ByteString -> RequestHeaders
       -> IO (Status, ResponseHeaders, BSL.ByteString)
runReq app method path host hdrs = do
  let req = defaultRequest
        { requestMethod     = method
        , rawPathInfo       = path
        , pathInfo          = decodePathSegments path
        , requestHeaders    = hdrs
        , requestHeaderHost = host
        }
  out <- newIORef Nothing
  _ <- app req $ \resp -> do
    let (st, hs, withStream) = responseToStream resp
    acc <- newIORef []
    withStream $ \stream -> stream (\b -> modifyIORef acc (B.toLazyByteString b :)) (pure ())
    b <- BSL.concat . reverse <$> readIORef acc
    writeIORef out (Just (st, hs, b))
    pure ResponseReceived
  readIORef out >>= maybe (fail "no response") pure

withEnv :: String -> String -> IO a -> IO a
withEnv k v act = bracket (lookupEnv k <* setEnv k v) (maybe (unsetEnv k) (setEnv k)) (const act)

-- | An application that records that it ran.
okApp :: Application
okApp _ respond = respond (responseLBS status200 [] "ran")

spec :: Spec
spec = describe "serve origin policy (#383)" $ do
  describe "classifyOrigin" $ do
    it "allows loopback and listed origins, refuses others" $ do
      classifyOrigin [] Nothing `shouldBe` NoOrigin
      classifyOrigin [] (Just "http://127.0.0.1:8090") `shouldBe` OriginAllowed "http://127.0.0.1:8090"
      classifyOrigin ["https://studio.example"] (Just "https://studio.example")
        `shouldBe` OriginAllowed "https://studio.example"
      classifyOrigin [] (Just "https://evil.example") `shouldBe` OriginRefused "https://evil.example"
    it "never treats the * opt-in as an allowed origin" $ do
      classifyOrigin ["*"] (Just "https://evil.example") `shouldBe` OriginRefused "https://evil.example"
      classifyOrigin ["*"] (Just "*") `shouldBe` OriginRefused "*"

  describe "GRAPHOS_SERVE_ALLOWED_ORIGINS entries" $ do
    it "rejects null (any case) and entries without scheme://" $
      parseAllowedOrigins "null, NULL ,studio.example,https://ok.example"
        `shouldBe` (["https://ok.example"], ["null", "NULL", "studio.example"])
    it "keeps * and normalises scheme, host case and trailing slashes" $
      parseAllowedOrigins "*,HTTPS://Studio.Example/,http://Graphs.LAN:8080//"
        `shouldBe` (["*", "https://studio.example", "http://graphs.lan:8080"], [])
    it "a normalised entry admits the browser's origin and its Host" $ do
      let (listed, _) = parseAllowedOrigins "HTTPS://Studio.Example/"
      classifyOrigin listed (Just "https://studio.example") `shouldBe` OriginAllowed "https://studio.example"
      hostAllowed "127.0.0.1" listed "studio.example" `shouldBe` True
    it "never lets a listed null admit Origin: null" $ do
      let (listed, _) = parseAllowedOrigins "null"
      classifyOrigin listed (Just "null") `shouldBe` OriginRefused "null"

  describe "isLoopbackOrigin" $
    it "is case-insensitive over the whole origin, scheme included" $ do
      isLoopbackOrigin "HTTP://LOCALHOST:5173" `shouldBe` True
      isLoopbackOrigin "Https://127.0.0.1" `shouldBe` True
      isLoopbackOrigin "HTTP://evil.example" `shouldBe` False

  describe "rewriteOriginHeaders" $ do
    it "merges a handler's Vary values with Origin, each once" $
      rewriteOriginHeaders [("Vary", "Origin")]
        [("Vary", "Accept-Encoding, origin"), ("Access-Control-Allow-Origin", "*"), ("Content-Type", "x")]
        `shouldBe` [("Content-Type", "x"), ("Vary", "Accept-Encoding, origin")]
    it "replaces the handler's allow-origin by the policy's" $
      rewriteOriginHeaders [("Access-Control-Allow-Origin", "http://localhost"), ("Vary", "Origin")]
        [("Access-Control-Allow-Origin", "*")]
        `shouldBe` [("Access-Control-Allow-Origin", "http://localhost"), ("Vary", "Origin")]

  describe "hostAllowed" $ do
    let bind = "127.0.0.1"
    it "accepts loopback names and IP literals, with or without a port" $
      forM_ [ "localhost", "localhost:8080", "LOCALHOST:8080", "localhost.:8080", "127.0.0.1:8080"
            , "[::1]:8080", "[::1]", "192.168.1.5:8080", "10.0.0.2" ] $ \h ->
        (h, hostAllowed bind [] h) `shouldBe` (h, True)
    it "refuses a rebinding name and malformed IP-looking hosts" $
      forM_ [ "attacker.example:8080", "attacker.example", "localhost.attacker.example"
            , "127.0.0.1.attacker.example", "256.1.1.1", "1.2.3", "[evil]", "" ] $ \h ->
        (h, hostAllowed bind [] h) `shouldBe` (h, False)
    it "accepts the bind host name" $ do
      hostAllowed "myhost.lan" [] "myhost.lan:8080" `shouldBe` True
      hostAllowed "myhost.lan" [] "other.lan:8080" `shouldBe` False
    it "accepts the host of a listed origin" $ do
      hostAllowed bind ["https://studio.example:8443", "http://graphs.lan"] "studio.example" `shouldBe` True
      hostAllowed bind ["https://studio.example:8443", "http://graphs.lan"] "graphs.lan:8080" `shouldBe` True
      hostAllowed bind ["https://studio.example"] "attacker.example" `shouldBe` False
    it "accepts every host under the * opt-in" $
      hostAllowed bind ["*"] "attacker.example" `shouldBe` True

  describe "hostGuard" $ do
    it "refuses a rebinding Host with 403 before the application runs" $ do
      (st, _, body) <- runReq (hostGuard "127.0.0.1" okApp) methodGet "/api/query" (Just "attacker.example:8080") []
      st `shouldBe` status403
      body `shouldNotBe` "ran"
    it "marks the 403 body nosniff" $ do
      (_, hs, _) <- runReq (hostGuard "127.0.0.1" okApp) methodGet "/" (Just "attacker.example") []
      lookup "X-Content-Type-Options" hs `shouldBe` Just "nosniff"
    it "serves the graphos-studio dev stack host and requests without Host" $ do
      (st1, _, b1) <- runReq (hostGuard "127.0.0.1" okApp) methodGet "/api/query" (Just "127.0.0.1:8080") []
      (st1, b1) `shouldBe` (status200, "ran")
      (st2, _, b2) <- runReq (hostGuard "127.0.0.1" okApp) methodGet "/api/query" Nothing []
      (st2, b2) `shouldBe` (status200, "ran")
    it "serves a host listed through GRAPHOS_SERVE_ALLOWED_ORIGINS" $
      withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" "https://studio.example" $ do
        (st, _, _) <- runReq (hostGuard "127.0.0.1" okApp) methodGet "/" (Just "studio.example") []
        st `shouldBe` status200
    it "is skipped under the * opt-in" $
      withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" "*" $ do
        (st, _, _) <- runReq (hostGuard "127.0.0.1" okApp) methodGet "/" (Just "attacker.example") []
        st `shouldBe` status200

  describe "graphos serve application (serveAppGuarded)" $ do
    let withServe k = withSystemTempDirectory "graphos-serve-guard" $ \dir -> do
          writeFile (dir </> "graph.json") "{}"
          ref <- newIORef pagingFixture
          catalog <- newViewCatalog (dir </> "views")
          k (serveAppGuarded "127.0.0.1" dir Nothing (dir </> "graph.json") ref catalog False False)
    it "refuses a rebinding Host on API routes and static files" $ withServe $ \app ->
      forM_ ["/api/slice/overview", "/graph.json"] $ \p -> do
        (st, _, _) <- runReq app methodGet p (Just "attacker.example:8080") []
        (p, st) `shouldBe` (p, status403)
    it "serves the graphos-studio dev stack (Host 127.0.0.1:8080, Origin 127.0.0.1:8090)" $ withServe $ \app -> do
      (st, hs, _) <- runReq app methodGet "/api/slice/overview" (Just "127.0.0.1:8080")
                       [("Origin", "http://127.0.0.1:8090")]
      st `shouldBe` status200
      lookup "Access-Control-Allow-Origin" hs `shouldBe` Just "http://127.0.0.1:8090"

  describe "static files (graph.json)" $ do
    let withOut k = withSystemTempDirectory "graphos-static-origin" $ \dir -> do
          writeFile (dir </> "graph.json") "{\"nodes\":[]}"
          k (staticApp dir Nothing)
        getFrom app hdrs = runReq app methodGet "/graph.json" (Just "127.0.0.1:8080") hdrs
        acao = lookup "Access-Control-Allow-Origin"
    it "serves graph.json without an allow-origin to a refused origin" $ withOut $ \app -> do
      (st, hs, body) <- getFrom app [("Origin", "https://evil.example")]
      st `shouldBe` status200
      body `shouldBe` "{\"nodes\":[]}"
      acao hs `shouldBe` Nothing
      lookup "Vary" hs `shouldBe` Just "Origin"
    it "echoes the graphos-studio dev origin (loopback)" $ withOut $ \app -> do
      (_, hs, _) <- getFrom app [("Origin", "http://127.0.0.1:8090")]
      acao hs `shouldBe` Just "http://127.0.0.1:8090"
    it "never answers * without the opt-in, even without Origin or on OPTIONS" $ withOut $ \app -> do
      (_, hs, _) <- getFrom app []
      acao hs `shouldBe` Nothing
      (st, ho, _) <- runReq app methodOptions "/graph.json" Nothing [("Origin", "https://evil.example")]
      st `shouldBe` status200
      acao ho `shouldBe` Nothing
    it "answers * under the opt-in, but never on a preflight" $ withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" "*" $ withOut $ \app -> do
      (_, hs, _) <- getFrom app [("Origin", "https://evil.example")]
      acao hs `shouldBe` Just "*"
      (_, ho, _) <- runReq app methodOptions "/graph.json" Nothing [("Origin", "https://evil.example")]
      acao ho `shouldBe` Nothing
    it "ignores a listed null" $ withEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS" "null" $ withOut $ \app -> do
      (_, hs, _) <- getFrom app [("Origin", "null")]
      acao hs `shouldBe` Nothing
