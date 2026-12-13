{-# LANGUAGE OverloadedStrings #-}
-- | HTTP API for the query family.
--
-- Routes: /api/query, /api/path, /api/explain, /api/symbols, /api/neighbors,
-- /api/around, /api/cluster (explorer-queries),
-- /api/research (research-view; see "Graphos.Infrastructure.Server.ResearchAPI"),
-- /api/cypher/mutate (POST; explicit write surface, opencypher-write-mutations),
-- and the bounded slice + query-group routes of
-- "Graphos.Infrastructure.Server.SliceAPI" (/api/slice/*, /api/groups*).
-- All responses: Content-Type application/json; charset=utf-8 + CORS header.
-- OPTIONS -> 200; unknown /api/* -> 404; reads are GET, the mutation route is POST.
module Graphos.Infrastructure.Server.QueryAPI
  ( apiApp
  , apiAppRef
  , SharedLoad(..)
  , startQueryServer
  ) where

import Network.Wai
import Network.Wai.Handler.Warp (runSettings, setPort, setHost, defaultSettings)
import qualified Data.ByteString.Lazy as BSL
import Network.HTTP.Types
  ( Status
  , status200
  , status400
  , status401
  , status403
  , status404
  , status409
  , status405
  , Header
  , hContentType
  , hAuthorization
  , methodGet
  , methodOptions
  , methodPost
  , methodPut
  )
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE

import Data.Aeson (object, (.=), (.:), (.:?), (.!=), eitherDecode, withObject, FromJSON(..))
import Data.IORef (IORef, readIORef, writeIORef)
import System.Environment (lookupEnv)
import Control.Applicative ((<|>))
import Data.Char (isDigit, toLower)
import Graphos.Domain.Graph (gNodes)
import Graphos.Domain.Graph.Mutation (MutationSummary(..))
import Graphos.Domain.Query.Cypher.Parser (parseStatement)
import Graphos.Domain.Query.Cypher.AST (CypherStatement(..))
import Graphos.Domain.Query.Cypher.Eval (evaluateStatement, MutationResult(..), CypherResult(..))
import Graphos.Infrastructure.Export.PersistMutation (persistMutatedGraph)
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.Infrastructure.Server.ResearchAPI (handleResearch)
import Graphos.UseCase.Query
  ( queryGraphWithIndexScored
  , pathQueryWithIndex
  , explainNodeWithIndex
  , symbolLookup
  , neighborhoodExpansion
  )
import Graphos.UseCase.Query.Refine
  ( defaultRefineConfig, refineResponse, EdgeMode(..)
  , ExplorerFilterOpts(..), emptyExplorerFilterOpts, resolveExplorerFilter, parseFileTypeName )
import Graphos.UseCase.Query.Explorer
  ( ExplorerOpts(..), defaultExplorerOpts, maxAroundDepth, ExplorerError(..)
  , explorerContext, aroundNode, clusterDetail
  , renderAroundJSON, renderClusterJSON, renderExplorerErrorJSON )
import Graphos.UseCase.Query.Slice (defaultSliceLimits)
import Graphos.Infrastructure.Server.SliceAPI
  ( handleSliceOverview
  , handleSliceCommunity
  , handleSliceNeighborhood
  , handleGroupEvaluate
  , handleGroupResolve
  , handleGroupsGet
  , handleGroupsPut
  )
import Graphos.UseCase.Query.Render
   ( renderQueryResponseJSON
   , renderSymbolResultJSON
   , renderNeighborsResultJSON
   , renderPathResultJSON
   , renderExplainResultJSON
   , encodeText
   , enforceResponseBudget
   )
import Graphos.Domain.Graph.Score (defaultMaxLabelChars)

-- | Shared mutable load state. Pure-read deployments hold a constant;
-- mutations replace the in-memory graph for subsequent reads.
data SharedLoad
  = SharedLoad LoadResult
  | SharedLoadRef (IORef LoadResult) FilePath

readShared :: SharedLoad -> IO LoadResult
readShared (SharedLoad lr)   = pure lr
readShared (SharedLoadRef r _) = readIORef r

sharedGraphPath :: SharedLoad -> Maybe FilePath
sharedGraphPath (SharedLoad _)     = Nothing
sharedGraphPath (SharedLoadRef _ p) = Just p

replaceSharedGraph :: SharedLoad -> LoadResult -> IO ()
replaceSharedGraph (SharedLoadRef r _) lr' = writeIORef r lr'
replaceSharedGraph (SharedLoad _) _        = pure ()

-- | Application serving the query API from a pre-loaded LoadResult.
apiApp :: LoadResult -> Application
apiApp lr = apiAppRef (SharedLoad lr)

-- | Mutable view over the shared load state: mutations via
-- /api/cypher/mutate replace the in-memory graph for subsequent reads.
apiAppRef :: SharedLoad -> Application
apiAppRef shared req respond = do
  let method = requestMethod req
      path   = pathInfo req
  origin <- checkOrigin req
  -- Write routes answer with the caller's origin only when it is allowed,
  -- never with @*@ (#372 review): a page on any other origin must not read
  -- the result of a write it could not have sent through a preflight.
  let respondWrite = respond . mapResponseHeaders (writeCorsHeaders origin)
  if method == methodOptions
    then respond (preflightResponse origin)
    else case path of
      ["api", "cypher", "mutate"] -> handleCypherMutate origin shared req respondWrite
      -- Query groups: resolve is a read with a body (POST); saving a group
      -- set is the one write here (PUT, token-gated like mutations).
      ["api", "groups", "resolve"] | method == methodPost -> do
        lr <- readShared shared
        handleGroupResolve defaultSliceLimits lr req >>= respond
      ["api", "groups"] | method == methodPut -> do
        tokResult <- mutationAuthTokenOK origin req
        case tokResult of
          Left (st, msg) -> respondWrite $ jsonResponseWithStatus st (encodeText (object ["error" .= msg]))
          Right () -> do
            lr <- readShared shared
            handleGroupsPut defaultSliceLimits (sharedGraphPath shared) lr req >>= respondWrite
      _ | method /= methodGet -> respond $ corsResponse status405 "Method not allowed"
        | otherwise -> do
            lr <- readShared shared
            case path of
              ["api", "query"]    -> handleQuery lr req respond
              ["api", "path"]     -> handlePath lr req respond
              ["api", "explain"]  -> handleExplain lr req respond
              ["api", "symbols"]  -> handleSymbols lr req respond
              ["api", "neighbors"] -> handleNeighbors lr req respond
              ["api", "around"]   -> handleAround lr req respond
              ["api", "cluster"]  -> handleCluster lr req respond
              ["api", "research"]              -> handleResearch lr req respond
              ["api", "slice", "overview"]     -> respond (handleSliceOverview lr)
              ["api", "slice", "community"]    -> respond (handleSliceCommunity defaultSliceLimits lr req)
              ["api", "slice", "neighborhood"] -> respond (handleSliceNeighborhood defaultSliceLimits lr req)
              ["api", "groups", "evaluate"]    -> respond (handleGroupEvaluate defaultSliceLimits lr req)
              ["api", "groups", "resolve"]     -> respond $ corsResponse status405 "Method not allowed (POST)"
              ["api", "groups"]                -> handleGroupsGet (sharedGraphPath shared) False >>= respond
              ["api", "groups", "export"]      -> handleGroupsGet (sharedGraphPath shared) True >>= respond
              _ -> respond $ corsResponse status404 "Not found"

-- | GET /api/query?q=<question>&mode=bfs|dfs&budget=<n>
handleQuery :: LoadResult -> Application
handleQuery lr req respond = do
  let params = queryString req
      q = paramValue "q" params
      mode = paramValueWithDefault "mode" "bfs" params
      budget = readIntParam 2000 "budget" params
      maxLabelChars = readIntParam defaultMaxLabelChars "max_label_chars" params
      maxNodes = readIntParam 0 "max_nodes" params
      g = lrGraph lr
      idx = lrIndex lr
      resp = queryGraphWithIndexScored g idx q mode budget
      refined = refineResponse defaultRefineConfig (gNodes g) resp
      budgeted = enforceResponseBudget maxLabelChars budget maxNodes refined
      body = renderQueryResponseJSON budgeted
  respond $ jsonResponse body

-- | GET /api/path?from=<a>&to=<b>
handlePath :: LoadResult -> Application
handlePath lr req respond = do
  let params = queryString req
      from = paramValue "from" params
      to = paramValue "to" params
      g = lrGraph lr
      idx = lrIndex lr
      result = pathQueryWithIndex g idx from to
      body = renderPathResultJSON result
  respond $ jsonResponse body

-- | GET /api/explain?node=<id>
handleExplain :: LoadResult -> Application
handleExplain lr req respond = do
  let params = queryString req
      node = paramValue "node" params
      g = lrGraph lr
      idx = lrIndex lr
      result = explainNodeWithIndex g idx node
      body = renderExplainResultJSON result
  respond $ jsonResponse body

-- | GET /api/symbols?name=<n>
handleSymbols :: LoadResult -> Application
handleSymbols lr req respond = do
  let params = queryString req
      name = paramValue "name" params
      g = lrGraph lr
      idx = lrIndex lr
      result = symbolLookup name g idx
      body = renderSymbolResultJSON result
  respond $ jsonResponse body

-- | GET /api/neighbors?id=<id>&depth=<n>
handleNeighbors :: LoadResult -> Application
handleNeighbors lr req respond = do
  let params = queryString req
      nid = paramValue "id" params
      depth = readIntParam 2 "depth" params
      g = lrGraph lr
      idx = lrIndex lr
      result = neighborhoodExpansion nid depth g idx
      body = renderNeighborsResultJSON result
  respond $ jsonResponse body

-- | GET /api/around?node=<id|label>&depth=<1..10>&filetype=&kind=&mixed-only=1
--   &code-only=1&doc-only=1&edges=semantic|all&label_width=<n>&max_items=<n>
--
-- Same 'AroundResponse' document as @graphos around NODE --json@ for the
-- same parameters (the defaults are the CLI's). Every parameter is
-- validated: a malformed one is a 400 naming it; an unknown node is a 404,
-- an ambiguous one a 409 listing the candidates. The work is bounded by
-- @max_items@ (at most 'maxApiItems') and @depth@.
handleAround :: LoadResult -> Application
handleAround lr req respond =
  case parseAroundParams (queryString req) of
    Left msg -> respond $ badRequest msg
    Right (node, eo) -> respondExplorer respond renderAroundJSON
                          (aroundNode (explorerContext lr) eo node)

-- | GET /api/cluster?id=<n>&filetype=&kind=&mixed-only=1&code-only=1&doc-only=1
--   &label_width=<n>&max_items=<n>
--
-- Same 'ClusterResponse' document as @graphos cluster ID --json@. An unknown
-- community is a 404.
handleCluster :: LoadResult -> Application
handleCluster lr req respond =
  case parseClusterParams (queryString req) of
    Left msg -> respond $ badRequest msg
    Right (cid, eo) -> respondExplorer respond renderClusterJSON
                         (clusterDetail (explorerContext lr) eo cid)

respondExplorer :: (Response -> IO ResponseReceived) -> (a -> Text) -> Either ExplorerError a -> IO ResponseReceived
respondExplorer respond render result = respond $ case result of
  Right r -> jsonResponse (render r)
  Left err@(NodeAmbiguous _)     -> jsonResponseWithStatus status409 (renderExplorerErrorJSON err)
  Left err@(NodeNotFound _)      -> jsonResponseWithStatus status404 (renderExplorerErrorJSON err)
  Left err@(CommunityNotFound _) -> jsonResponseWithStatus status404 (renderExplorerErrorJSON err)

badRequest :: Text -> Response
badRequest msg = jsonResponseWithStatus status400 (encodeText (object ["error" .= msg]))

-- | Upper bound of @max_items@ on the HTTP port.
maxApiItems :: Int
maxApiItems = 5000

-- | Longest accepted text parameter (node argument, kind).
maxParamChars :: Int
maxParamChars = 1024

type Params = [(BS.ByteString, Maybe BS.ByteString)]

parseAroundParams :: Params -> Either Text (Text, ExplorerOpts)
parseAroundParams ps = do
  node <- textParam "node" ps >>= maybe (Left "missing required parameter: node") Right
  depth <- boundedParam "depth" 1 maxAroundDepth 1 ps
  edges <- case textParamRaw "edges" ps of
    Nothing         -> Right Semantic
    Just "semantic" -> Right Semantic
    Just "all"      -> Right All
    Just other      -> Left ("invalid edges: " <> other <> " (expected semantic or all)")
  eo <- explorerParams ps
  pure (node, eo { eoDepth = depth, eoEdgeMode = edges })

parseClusterParams :: Params -> Either Text (Int, ExplorerOpts)
parseClusterParams ps = do
  cid <- case textParamRaw "id" ps of
    Nothing -> Left "missing required parameter: id"
    Just t  -> case reads (T.unpack t) of
      [(n, "")] | n >= 0 -> Right n
      _ -> Left ("invalid id: " <> T.take 64 t <> " (expected a community id >= 0)")
  eo <- explorerParams ps
  pure (cid, eo)

-- | Filter, label-width and item-cap parameters shared by both routes.
explorerParams :: Params -> Either Text ExplorerOpts
explorerParams ps = do
  ft <- case textParamRaw "filetype" ps of
    Nothing -> Right Nothing
    Just t  -> maybe (Left ("invalid filetype: " <> T.take 64 t)) (Right . Just) (parseFileTypeName t)
  kind <- textParam "kind" ps
  mixed <- boolParam "mixed-only" ps
  codeOnly <- boolParam "code-only" ps
  docOnly <- boolParam "doc-only" ps
  ef <- resolveExplorerFilter emptyExplorerFilterOpts
          { efoFiletype = ft, efoKind = kind, efoMixedOnly = mixed
          , efoCodeOnly = codeOnly, efoDocOnly = docOnly }
  lw <- boundedParam "label_width" 0 100000 (eoLabelWidth defaultExplorerOpts) ps
  cap <- boundedParam "max_items" 1 maxApiItems (eoMaxItems defaultExplorerOpts) ps
  pure defaultExplorerOpts { eoFilter = ef, eoLabelWidth = lw, eoMaxItems = cap }

-- | A parameter's raw value (UTF-8 decoded leniently); absent or valueless is 'Nothing'.
textParamRaw :: BS.ByteString -> Params -> Maybe Text
textParamRaw key ps = case lookup key ps of
  Just (Just v) -> Just (TE.decodeUtf8With (\_ _ -> Just '\xFFFD') v)
  _             -> Nothing

-- | A non-empty text parameter of bounded length.
textParam :: BS.ByteString -> Params -> Either Text (Maybe Text)
textParam key ps = case textParamRaw key ps of
  Nothing -> Right Nothing
  Just t
    | T.null t -> Right Nothing
    | T.length t > maxParamChars -> Left (T.pack (BSC.unpack key) <> " too long (max " <> T.pack (show maxParamChars) <> " characters)")
    | otherwise -> Right (Just t)

-- | An integer parameter within @[lo, hi]@, @def@ when absent.
boundedParam :: BS.ByteString -> Int -> Int -> Int -> Params -> Either Text Int
boundedParam key lo hi def ps = case textParamRaw key ps of
  Nothing -> Right def
  Just t  -> case reads (T.unpack (T.take 32 t)) of
    [(n, "")] | n >= lo && n <= hi -> Right n
    _ -> Left ("invalid " <> T.pack (BSC.unpack key) <> ": expected an integer in ["
               <> T.pack (show lo) <> "," <> T.pack (show hi) <> "]")

-- | A boolean flag parameter: absent = false; present without a value, @1@ or
-- @true@ = true; @0@ or @false@ = false; anything else is an error.
boolParam :: BS.ByteString -> Params -> Either Text Bool
boolParam key ps = case lookup key ps of
  Nothing        -> Right False
  Just Nothing   -> Right True
  Just (Just v)
    | v `elem` ["", "1", "true"] -> Right True
    | v `elem` ["0", "false"]    -> Right False
    | otherwise -> Left ("invalid " <> T.pack (BSC.unpack key) <> ": expected 1, true, 0 or false")

-- | POST /api/cypher/mutate — body {"query": ..., "persist": false}.
-- Evaluates an openCypher statement against the shared in-memory graph;
-- mutations replace the graph for subsequent reads. With persist=true,
-- the mutated graph is written back to the loaded graph.json (with a
-- timestamped backup).
-- | Read the full request body (chunked).
fullBody :: Request -> IO BSL.ByteString
fullBody req = go []
  where
    go acc = do
      chunk <- getRequestBodyChunk req
      if BS.null chunk
        then pure (BSL.fromChunks (reverse acc))
        else go (chunk : acc)

handleCypherMutate :: OriginCheck -> SharedLoad -> Application
handleCypherMutate origin shared req respond = do
  tokResult <- mutationAuthTokenOK origin req
  case tokResult of
    Left (st, msg) -> respond $ jsonResponseWithStatus st (encodeText (object ["error" .= msg]))
    Right () -> do
      body <- fullBody req
      case eitherDecode body :: Either String MutateBody of
        Left err -> respond $ jsonResponseWithStatus status400 (encodeText (object ["error" .= ("Invalid JSON body: " ++ err :: String)]))
        Right mb -> case parseStatement (mubQuery mb) of
          Left err -> respond $ jsonResponseWithStatus status400 (encodeText (object ["error" .= ("Cypher parse error: " <> err :: Text)]))
          Right st -> do
            lr <- readShared shared
            let g = lrGraph lr
                idx = lrIndex lr
            case evaluateStatement 2000 st g idx of
              Left err -> respond $ jsonResponseWithStatus status400 (encodeText (object ["error" .= err]))
              Right mr -> do
                let lr' = lr { lrGraph = mrGraph mr }
                replaceSharedGraph shared lr'
                backupMsg <- case (mubPersist mb, mMutationOf st, sharedGraphPath shared) of
                  (True, Just _, Just path) -> do
                    res <- persistMutatedGraph path (mcpLoadResultFor lr') (mrGraph mr)
                    pure (either (Just . T.unpack) Just res)
                  _ -> pure Nothing
                respond $ jsonResponse $ encodeText $ object $
                  [ "summary"   .= object
                      [ "nodes_created"      .= msNodesCreated (mrSummary mr)
                      , "rels_created"       .= msRelsCreated (mrSummary mr)
                      , "rels_upserted"      .= msRelsUpserted (mrSummary mr)
                      , "properties_set"     .= msPropertiesSet (mrSummary mr)
                      , "properties_removed" .= msPropertiesRemoved (mrSummary mr)
                      , "nodes_deleted"      .= msNodesDeleted (mrSummary mr)
                      , "rels_deleted"       .= msRelsDeleted (mrSummary mr)
                      ]
                  , "columns"   .= crColumns (mrResult mr)
                  , "rows"      .= crRows (mrResult mr)
                  , "truncated" .= crTruncated (mrResult mr)
                  ] ++ maybe [] (\b -> ["backup" .= b]) backupMsg

-- | Decoded POST body for the mutation route.
data MutateBody = MutateBody { mubQuery :: Text, mubPersist :: Bool }

instance FromJSON MutateBody where
  parseJSON = withObject "MutateBody" $ \v -> MutateBody
    <$> v .:  "query"
    <*> v .:? "persist" .!= False

-- | Whether the statement mutates (Nothing = read-only).
mMutationOf :: CypherStatement -> Maybe ()
mMutationOf (MutStatement _) = Just ()
mMutationOf (ReadStatement _) = Nothing

-- | LoadResult for persistence carry-over.
mcpLoadResultFor :: LoadResult -> LoadResult
mcpLoadResultFor = id

-- | Start a query API server on the given port.
startQueryServer :: Int -> LoadResult -> IO ()
startQueryServer port lr = do
  let app = apiApp lr
      warpSettings = setPort port
                   $ setHost "127.0.0.1"
                   $ defaultSettings
  runSettings warpSettings app

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

-- | Decide whether the caller may perform a mutation.
-- A configured token (env GRAPHOS_API_KEY / GRAPHOS_API_TOKEN) is
-- required verbatim, from any origin; otherwise a well-known local dev
-- token is accepted so that the test/loopback workflow keeps working, but
-- not from a browser page on a non-allowed origin: the token is public, so
-- accepting it there would let any site the user visits write to the
-- served graph. Unauthenticated requests are rejected.
mutationAuthTokenOK :: OriginCheck -> Request -> IO (Either (Status, Text) ())
mutationAuthTokenOK origin req = do
  mTok <- configuredMutationToken
  let provided = providedToken req
  case mTok of
    Just configured | not (null configured) ->
      if Just configured == provided
        then pure (Right ())
        else pure (Left (status401, "Unauthorized: valid API token required (see GRAPHOS_API_KEY)"))
    _ | OriginRefused _ <- origin ->
          pure (Left (status403, "Forbidden: the graphos-dev token is not accepted from this origin; use a loopback origin, list it in GRAPHOS_SERVE_ALLOWED_ORIGINS, or set GRAPHOS_API_KEY"))
    _ ->
      if provided == Just "graphos-dev"
        then pure (Right ())
        else pure (Left (status403, "Forbidden: set GRAPHOS_API_KEY to enable mutation, or send X-API-Key: graphos-dev for local dev"))

-- | Resolve the configured mutation token from the environment.
configuredMutationToken :: IO (Maybe String)
configuredMutationToken = do
  firstNonEmpty
    [ "GRAPHOS_SERVE_API_KEY"
    , "GRAPHOS_API_KEY"
    , "GRAPHOS_API_TOKEN"
    , "GRAPHOS_API_SECRET"
    ]
  where
    firstNonEmpty [] = pure Nothing
    firstNonEmpty (k:ks) = do
      v <- lookupEnv k
      case v of
        Just t | not (null t) -> pure (Just t)
        _ -> firstNonEmpty ks

-- | Extract the bearer token presented by the client.
providedToken :: Request -> Maybe String
providedToken req =
  case lookup "X-API-Key" (requestHeaders req) <|> lookup "X-Api-Key" (requestHeaders req) <|> lookup "X-Api-Token" (requestHeaders req) of
    Just v -> Just (BSC.unpack v)
    Nothing -> case lookup hAuthorization (requestHeaders req) of
      Just v -> case BSC.stripPrefix "Bearer " v of
        Just rest -> Just (BSC.unpack (BSC.strip rest))
        Nothing -> Just (BSC.unpack v)
      Nothing -> Nothing

-- | Get a required query parameter value (empty if missing).
paramValue :: BS.ByteString -> [(BS.ByteString, Maybe BS.ByteString)] -> Text
paramValue key params =
  case lookup key params of
    Just (Just v) -> T.pack (BSC.unpack v)
    _ -> T.empty

-- | Get a query parameter with a default value.
paramValueWithDefault :: BS.ByteString -> Text -> [(BS.ByteString, Maybe BS.ByteString)] -> Text
paramValueWithDefault key def params =
  case lookup key params of
    Just (Just v) -> T.pack (BSC.unpack v)
    _ -> def

-- | Read an integer query parameter with a default.
readIntParam :: Int -> BS.ByteString -> [(BS.ByteString, Maybe BS.ByteString)] -> Int
readIntParam def key params =
  case lookup key params of
    Just (Just v) -> case reads (BSC.unpack v) of
      [(n, _)] -> n
      _ -> def
    _ -> def

-- | Build a JSON response with CORS headers.
jsonResponse :: Text -> Response
jsonResponse = jsonResponseWithStatus status200

-- | Build a JSON response with an explicit status and CORS headers.
jsonResponseWithStatus :: Status -> Text -> Response
jsonResponseWithStatus status body =
  responseLBS status
    [ (hContentType, "application/json; charset=utf-8")
    , ("Access-Control-Allow-Origin", "*")
    ]
    (BSL.fromStrict (TE.encodeUtf8 body))

-- ───────────────────────────────────────────────
-- CORS
-- ───────────────────────────────────────────────

-- | The browser origin of a request, checked against the allowed origins:
-- loopback (@http(s)://localhost@, @127.0.0.1@, @[::1]@ on any port) and
-- the comma-separated list in @GRAPHOS_SERVE_ALLOWED_ORIGINS@.
data OriginCheck
  = NoOrigin                     -- ^ no @Origin@ header (curl, same-origin GET)
  | OriginAllowed BS.ByteString
  | OriginRefused BS.ByteString
  deriving (Eq, Show)

checkOrigin :: Request -> IO OriginCheck
checkOrigin req = case lookup "Origin" (requestHeaders req) of
  Nothing -> pure NoOrigin
  Just o
    | isLoopbackOrigin o -> pure (OriginAllowed o)
    | otherwise -> do
        listed <- maybe [] parseOriginList <$> lookupEnv "GRAPHOS_SERVE_ALLOWED_ORIGINS"
        pure (if o `elem` listed then OriginAllowed o else OriginRefused o)
  where
    parseOriginList = filter (not . BS.null) . map (BSC.strip . BSC.pack) . splitOnComma
    splitOnComma str = case break (== ',') str of
      (a, [])       -> [a]
      (a, _ : rest) -> a : splitOnComma rest

-- | @http(s)://@ followed by @localhost@, @127.0.0.1@ or @[::1]@, then an
-- optional @:port@ and nothing else.
isLoopbackOrigin :: BS.ByteString -> Bool
isLoopbackOrigin o =
  case BSC.stripPrefix "http://" o <|> BSC.stripPrefix "https://" o of
    Nothing -> False
    Just rest ->
      let lower = BSC.map toLower rest
          (host, port)
            | "[" `BS.isPrefixOf` lower =
                let (h, t) = BSC.break (== ']') lower in (h <> BS.take 1 t, BS.drop 1 t)
            | otherwise = BSC.break (== ':') lower
      in host `elem` ["localhost", "127.0.0.1", "[::1]"] && validPort port
  where
    validPort p = BS.null p
      || (case BSC.uncons p of
            Just (':', digits) -> not (BS.null digits) && BSC.all isDigit digits
            _                  -> False)

-- | Request headers the API reads cross-origin: the body type and every
-- header 'providedToken' accepts a token from.
corsAllowHeaders :: BS.ByteString
corsAllowHeaders = "Content-Type, X-API-Key, X-Api-Token, Authorization"

corsAllowMethods :: BS.ByteString
corsAllowMethods = "GET, POST, PUT, OPTIONS"

-- | Plain-text body headers shared by 'corsResponse' and 'preflightResponse'.
textHeaders :: [Header]
textHeaders = [(hContentType, "text/plain; charset=utf-8")]

-- | The origin headers of a response to an allowed origin: the origin
-- echoed (never @*@) and @Vary: Origin@ so caches keep answers apart.
allowedOriginHeaders :: OriginCheck -> [Header]
allowedOriginHeaders (OriginAllowed o) = [("Access-Control-Allow-Origin", o), ("Vary", "Origin")]
allowedOriginHeaders _                 = [("Vary", "Origin")]

-- | Answer to a CORS preflight (@OPTIONS@). An allowed origin gets itself
-- echoed with the methods and request headers the API accepts, so a Studio
-- on another allowed origin can @POST /api/groups/resolve@ (JSON body) and
-- @PUT /api/groups@ (token header). Any other origin gets a 403 without
-- @Access-Control-Allow-Origin@, so the browser never sends the request.
preflightResponse :: OriginCheck -> Response
preflightResponse origin@(OriginRefused _) =
  responseLBS status403 (textHeaders ++ allowedOriginHeaders origin) "Origin not allowed"
preflightResponse origin =
  responseLBS status200
    (textHeaders ++ allowedOriginHeaders origin ++
      [ ("Access-Control-Allow-Methods", corsAllowMethods)
      , ("Access-Control-Allow-Headers", corsAllowHeaders) ])
    ""

-- | Rewrite the origin headers of a write response: drop the @*@ and echo
-- the origin only when it is allowed.
writeCorsHeaders :: OriginCheck -> [Header] -> [Header]
writeCorsHeaders origin hs =
  filter ((`notElem` ["Access-Control-Allow-Origin", "Vary"]) . fst) hs ++ allowedOriginHeaders origin

-- | Build a CORS response with a status and plain text body.
corsResponse :: Status -> BS.ByteString -> Response
corsResponse status body =
  responseLBS status
    (textHeaders ++ [("Access-Control-Allow-Origin", "*")])
    (BSL.fromStrict body)