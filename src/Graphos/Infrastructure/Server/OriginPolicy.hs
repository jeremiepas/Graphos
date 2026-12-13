{-# LANGUAGE OverloadedStrings #-}
-- | Browser-facing access policy of @graphos serve@ (#372, #383).
--
-- * Origins: a request's @Origin@ is allowed when it is loopback
--   (@http(s)://localhost@, @127.0.0.1@, @[::1]@ on any port) or listed in the
--   comma-separated @GRAPHOS_SERVE_ALLOWED_ORIGINS@. Every response echoes an
--   allowed origin (never @*@) with @Vary: Origin@; any other origin gets no
--   @Access-Control-Allow-Origin@, so the browser withholds the response.
-- * Opt-in wildcard: a @*@ entry in @GRAPHOS_SERVE_ALLOWED_ORIGINS@ makes read
--   responses answer @Access-Control-Allow-Origin: *@ and disables the Host
--   check. It is unsafe (any web page can read the graph) and never widens
--   preflights or writes.
-- * Host: 'hostGuard' refuses a request whose @Host@ is not a loopback name,
--   an IP literal, the bind host or a listed origin's host, which defeats DNS
--   rebinding (a hostile name resolving to 127.0.0.1).
module Graphos.Infrastructure.Server.OriginPolicy
  ( OriginCheck(..)
  , RequestPolicy(..)
  , requestPolicy
  , classifyOrigin
  , isLoopbackOrigin
  , allowedOriginsFromEnv
  , parseAllowedOrigins
  , normaliseOrigin
  , warnRejectedOrigins
  , allowedOriginHeaders
  , readOriginHeaders
  , rewriteOriginHeaders
  , hostAllowed
  , hostGuard
  ) where

import Control.Applicative ((<|>))
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import Data.Char (isDigit, isHexDigit, toLower)
import Control.Monad (forM_)
import Data.List (nubBy)
import Data.Maybe (mapMaybe)
import System.IO (hPutStrLn, stderr)
import Network.HTTP.Types (Header, HeaderName, status403, hContentType, hHost)
import Network.Wai (Middleware, Request, requestHeaders, requestHeaderHost, responseLBS)
import System.Environment (lookupEnv)

-- | The browser origin of a request, checked against the allowed origins.
data OriginCheck
  = NoOrigin                     -- ^ no @Origin@ header (curl, same-origin GET)
  | OriginAllowed BS.ByteString
  | OriginRefused BS.ByteString
  deriving (Eq, Show)

-- | The origin verdict of one request and the origin headers its read
-- responses carry.
data RequestPolicy = RequestPolicy
  { rpOrigin      :: OriginCheck
  , rpReadHeaders :: [Header]
  } deriving (Eq, Show)

-- | Entries of @GRAPHOS_SERVE_ALLOWED_ORIGINS@, trimmed, empty ones dropped.
-- Read per request, so a test (or an operator restarting nothing) sees the
-- current value; the cost is one environment lookup.
allowedOriginsFromEnv :: IO [BS.ByteString]
allowedOriginsFromEnv = maybe [] (fst . parseAllowedOrigins) <$> lookupEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS"

-- | Split a @GRAPHOS_SERVE_ALLOWED_ORIGINS@ value into the accepted entries
-- (normalised with 'normaliseOrigin') and the rejected ones. Accepted: @*@
-- and @scheme://host[:port]@ values. Rejected: @null@ (the origin of every
-- sandboxed iframe and @file://@ page, on any site, so listing it would
-- allow them all) and any entry without @://@.
parseAllowedOrigins :: String -> ([BS.ByteString], [BS.ByteString])
parseAllowedOrigins raw = foldr sortEntry ([], []) entries
  where
    entries = filter (not . BS.null) (map BSC.strip (BSC.split ',' (BSC.pack raw)))
    sortEntry e (ok, bad)
      | e == "*"                                        = (e : ok, bad)
      | BSC.map toLower e == "null"                     = (ok, e : bad)
      | not ("://" `BS.isInfixOf` e)                    = (ok, e : bad)
      | otherwise                                       = (normaliseOrigin e : ok, bad)

-- | Lowercase the scheme and authority of an origin and drop trailing
-- slashes, so @HTTPS://Studio.Example/@ and @https://studio.example@ compare
-- equal (browsers send the latter form).
normaliseOrigin :: BS.ByteString -> BS.ByteString
normaliseOrigin = BSC.map toLower . dropTrailingSlashes
  where
    dropTrailingSlashes o = case BSC.unsnoc o of
      Just (o', '/') -> dropTrailingSlashes o'
      _              -> o

-- | Report, on stderr, the @GRAPHOS_SERVE_ALLOWED_ORIGINS@ entries that are
-- ignored. Called once at server start; the per-request reads drop them
-- silently.
warnRejectedOrigins :: IO ()
warnRejectedOrigins = do
  raw <- lookupEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS"
  forM_ (maybe [] (snd . parseAllowedOrigins) raw) $ \e ->
    hPutStrLn stderr ("[serve] warning: ignoring GRAPHOS_SERVE_ALLOWED_ORIGINS entry " ++ show (BSC.unpack e)
      ++ ": expected scheme://host[:port] or *; null is never allowed (every sandboxed iframe sends it)")

-- | Whether the operator opted into @*@ for reads.
wildcardListed :: [BS.ByteString] -> Bool
wildcardListed = elem "*"

requestPolicy :: Request -> IO RequestPolicy
requestPolicy req = do
  listed <- allowedOriginsFromEnv
  let origin = classifyOrigin listed (lookup "Origin" (requestHeaders req))
  pure (RequestPolicy origin (readOriginHeaders listed origin))

-- | Classify an @Origin@ value against the listed origins. The @*@ entry
-- never matches an origin: it widens reads only ('readOriginHeaders').
classifyOrigin :: [BS.ByteString] -> Maybe BS.ByteString -> OriginCheck
classifyOrigin _ Nothing = NoOrigin
classifyOrigin listed (Just o)
  | isLoopbackOrigin o                 = OriginAllowed o
  | o /= "*" && normaliseOrigin o `elem` listed = OriginAllowed o
  | otherwise                          = OriginRefused o

-- | @http(s)://@ followed by @localhost@, @127.0.0.1@ or @[::1]@, then an
-- optional @:port@ and nothing else.
isLoopbackOrigin :: BS.ByteString -> Bool
isLoopbackOrigin o0 =
  case BSC.stripPrefix "http://" o <|> BSC.stripPrefix "https://" o of
    Nothing -> False
    Just rest ->
      let (host, port) = splitHostPort rest
      in host `elem` ["localhost", "127.0.0.1", "[::1]"] && validPort port
  where
    validPort p = BS.null p
      || (case BSC.uncons p of
            Just (':', digits) -> not (BS.null digits) && BSC.all isDigit digits
            _                  -> False)
    o = BSC.map toLower o0

-- | Split @host[:port]@ (the host possibly a bracketed IPv6 literal) into the
-- host and the rest, the rest starting at the @:@ if any.
splitHostPort :: BS.ByteString -> (BS.ByteString, BS.ByteString)
splitHostPort s
  | "[" `BS.isPrefixOf` s = let (h, t) = BSC.break (== ']') s in (h <> BS.take 1 t, BS.drop 1 t)
  | otherwise             = BSC.break (== ':') s

-- | The origin headers of a preflight or write response: an allowed origin
-- echoed (never @*@) and @Vary: Origin@ so caches keep answers apart.
allowedOriginHeaders :: OriginCheck -> [Header]
allowedOriginHeaders (OriginAllowed o) = [("Access-Control-Allow-Origin", o), ("Vary", "Origin")]
allowedOriginHeaders _                 = [("Vary", "Origin")]

-- | The origin headers of a read response: @*@ under the explicit opt-in,
-- otherwise the same as 'allowedOriginHeaders'.
readOriginHeaders :: [BS.ByteString] -> OriginCheck -> [Header]
readOriginHeaders listed origin
  | wildcardListed listed = [("Access-Control-Allow-Origin", "*"), ("Vary", "Origin")]
  | otherwise             = allowedOriginHeaders origin

-- | Replace whatever allow-origin header a handler set by the policy's, and
-- merge the @Vary@ values of the handler and the policy into one header
-- (each value once, case-insensitively).
rewriteOriginHeaders :: [Header] -> [Header] -> [Header]
rewriteOriginHeaders policy hs =
  filter ((`notElem` [acao, vary]) . fst) hs
    ++ filter ((/= vary) . fst) policy
    ++ [ (vary, BS.intercalate ", " merged) | not (null merged) ]
  where
    acao, vary :: HeaderName
    acao = "Access-Control-Allow-Origin"
    vary = "Vary"
    varyValues src = [ BSC.strip v | (n, vs) <- src, n == vary, v <- BSC.split ',' vs, not (BS.null (BSC.strip v)) ]
    merged = nubBy (\a b -> BSC.map toLower a == BSC.map toLower b) (varyValues hs ++ varyValues policy)

-- | Whether a @Host@ header value may be served. Accepted: @localhost@, an
-- IPv4 literal, a bracketed IPv6 literal (an IP literal cannot be rebound:
-- the page's origin is then that IP), the bind host, and the host of every
-- listed origin. Everything is accepted under the @*@ opt-in.
hostAllowed :: String -> [BS.ByteString] -> BS.ByteString -> Bool
hostAllowed bindHost listed hostHeader
  | wildcardListed listed = True
  | otherwise =
      h == "localhost" || isIPv4 h || isBracketedIPv6 h
        || (not (BS.null h) && h `elem` names)
  where
    h = normaliseHost (fst (splitHostPort (BSC.map toLower hostHeader)))
    names = normaliseHost (BSC.map toLower (BSC.pack bindHost)) : mapMaybe originHost listed

-- | The host of an origin such as @https://studio.example:8443@.
originHost :: BS.ByteString -> Maybe BS.ByteString
originHost o = case BS.breakSubstring "://" o of
  (_, rest) | BS.null rest -> Nothing
  (_, rest) ->
    let authority = BSC.takeWhile (/= '/') (BS.drop 3 rest)
        h = normaliseHost (fst (splitHostPort (BSC.map toLower authority)))
    in if BS.null h then Nothing else Just h

-- | Drop one trailing dot (@localhost.@ names the same host).
normaliseHost :: BS.ByteString -> BS.ByteString
normaliseHost h = case BSC.unsnoc h of
  Just (h', '.') -> h'
  _              -> h

isIPv4 :: BS.ByteString -> Bool
isIPv4 h = case BSC.split '.' h of
  parts@[_, _, _, _] -> all octet parts
  _                  -> False
  where
    octet p = not (BS.null p) && BS.length p <= 3 && BSC.all isDigit p
                && maybe False ((<= 255) . fst) (BSC.readInt p)

isBracketedIPv6 :: BS.ByteString -> Bool
isBracketedIPv6 h = case BSC.stripPrefix "[" h >>= BSC.stripSuffix "]" of
  Just inner -> BSC.elem ':' inner && BSC.all (\c -> isHexDigit c || c == ':' || c == '.') inner
  Nothing    -> False

-- | Refuse, with 403 and before the application runs, a request whose
-- @Host@ is not allowed ('hostAllowed'). A request without @Host@ passes.
hostGuard :: String -> Middleware
hostGuard bindHost app req respond = do
  listed <- allowedOriginsFromEnv
  case requestHeaderHost req <|> lookup hHost (requestHeaders req) of
    Just h | not (hostAllowed bindHost listed h) ->
      respond $ responseLBS status403
        [(hContentType, "text/plain; charset=utf-8"), ("X-Content-Type-Options", "nosniff")]
        (BSL.fromStrict ("Forbidden: Host " <> BS.take 256 h <> " is not allowed; use localhost or an IP address, "
                         <> "or list the origin you browse from in GRAPHOS_SERVE_ALLOWED_ORIGINS"))
    _ -> app req respond
