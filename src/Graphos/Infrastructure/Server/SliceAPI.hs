{-# LANGUAGE OverloadedStrings #-}
-- | HTTP surface of the slice API and query groups
-- (progressive-graph-interface §1 and §4).
--
-- Routes (wired by "Graphos.Infrastructure.Server.QueryAPI", sharing its
-- CORS, OPTIONS and 405 behaviour):
--
-- * @GET  /api/slice/overview@ — aggregates + totals + graph hash
-- * @GET  /api/slice/community?id=&size=&cursor=@ — one community page
-- * @GET  /api/slice/neighborhood?id=&depth=&limit=@ — a capped BFS
-- * @GET  /api/groups/evaluate?q=&scope=&size=&cursor=@ — one group's members
-- * @POST /api/groups/resolve@ — a group set with first-match-wins precedence
-- * @GET  /api/groups@ — the group set saved beside graph.json
-- * @GET  /api/groups/export@ — the same document as a download
-- * @PUT  /api/groups@ — save (import) a group set (token-gated write)
--
-- Every slice response is bounded by 'SliceLimits' and carries the graph
-- hash; errors are JSON objects with an @error@ field (404 unknown id,
-- 400 bad parameter, 409 stale cursor).
module Graphos.Infrastructure.Server.SliceAPI
  ( handleSliceOverview
  , handleSliceCommunity
  , handleSliceNeighborhood
  , handleGroupEvaluate
  , handleGroupResolve
  , handleGroupsGet
  , handleGroupsPut
  , groupsFileFor
  ) where

import Control.Exception (IOException, try)
import Data.Aeson
  ( FromJSON(..), ToJSON, Value(..), Result(..), encode, eitherDecode, fromJSON
  , object, withObject, (.:), (.:?), (.!=), (.=) )
import qualified Data.Aeson.KeyMap as KM
import Data.Char (toLower)
import qualified Data.Vector as V
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BSC
import qualified Data.ByteString.Lazy as BSL
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Encoding as TE
import Network.HTTP.Types
  ( Status, status200, status400, status404, status409, status413, status415
  , status500, status501, ResponseHeaders, hContentType, hContentLength )
import Network.Wai
  ( Request, Response, getRequestBodyChunk, queryString, requestHeaders, responseLBS )
import System.Directory (doesFileExist)
import System.FilePath (takeDirectory, (</>))
import Text.Read (readMaybe)

import Graphos.Domain.Types (NodeId)
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeFileAtomic)
import Graphos.UseCase.Load (LoadResult(..))
import Graphos.UseCase.Query.Groups
  ( GroupSet(..), QueryGroup, emptyGroupSet, validateGroupSet
  , evaluateGroup, resolveGroups )
import Graphos.UseCase.Query.Slice
  ( SliceLimits(..), SliceError(..)
  , overviewSlice, communitySlice, neighborhoodSlice, sliceGraphHash )

type Params = [(BS.ByteString, Maybe BS.ByteString)]

-- ───────────────────────────────────────────────
-- Slices
-- ───────────────────────────────────────────────

-- | @GET /api/slice/overview@.
handleSliceOverview :: LoadResult -> Response
handleSliceOverview lr = jsonOk (overviewSlice lr)

-- | @GET /api/slice/community?id=<community>&size=<n>&cursor=<c>@.
handleSliceCommunity :: SliceLimits -> LoadResult -> Request -> Response
handleSliceCommunity lim lr req = either errorResponse id $ do
  let ps = queryString req
  cid <- requiredInt "id" ps
  size <- optionalInt "size" ps
  sliceResult (communitySlice lim lr cid size (textParam "cursor" ps))

-- | @GET /api/slice/neighborhood?id=<node>&depth=<d>&limit=<n>@.
handleSliceNeighborhood :: SliceLimits -> LoadResult -> Request -> Response
handleSliceNeighborhood lim lr req = either errorResponse id $ do
  let ps = queryString req
  nid <- requiredText "id" ps
  depth <- optionalInt "depth" ps
  limit <- optionalInt "limit" ps
  sliceResult (neighborhoodSlice lim lr nid depth limit)

-- ───────────────────────────────────────────────
-- Groups
-- ───────────────────────────────────────────────

-- | @GET /api/groups/evaluate?q=<query>&scope=<glob>&size=<n>&cursor=<c>@.
handleGroupEvaluate :: SliceLimits -> LoadResult -> Request -> Response
handleGroupEvaluate lim lr req = either errorResponse id $ do
  let ps = queryString req
  q <- requiredText "q" ps
  size <- optionalInt "size" ps
  sliceResult (evaluateGroup lim lr q (textParam "scope" ps) size (textParam "cursor" ps))

-- | Body of @POST /api/groups/resolve@: the ordered groups, and optionally
-- the node ids whose winning group the client wants (its resident nodes).
data ResolveBody = ResolveBody [QueryGroup] [NodeId]

instance FromJSON ResolveBody where
  parseJSON = withObject "ResolveBody" $ \v -> ResolveBody
    <$> v .:  "groups"
    <*> v .:? "node_ids" .!= []

-- | @POST /api/groups/resolve@.
--
-- Bounded before any group is evaluated: the body must be declared
-- @application/json@ (so a cross-site form post cannot reach it without a
-- CORS preflight; 415 otherwise), is read up to 'slMaxRequestBytes' (413
-- beyond, without buffering the rest), and @node_ids@ is cut to the group
-- page cap + 1 at the JSON-value level before it is decoded into ids (the
-- extra element makes the response report @truncated.node_ids@).
-- 'resolveGroups' then bounds the evaluation work itself.
handleGroupResolve :: SliceLimits -> LoadResult -> Request -> IO Response
handleGroupResolve lim lr req
  | not (isJsonRequest req) =
      pure (errorJSON status415 "Content-Type must be application/json")
  | otherwise = do
      mBody <- readBodyLimited (slMaxRequestBytes lim) req
      pure $ case mBody of
        Nothing -> tooLarge lim
        Just body -> case eitherDecode body of
          Left err -> errorJSON status400 ("Invalid JSON body: " <> T.pack err)
          Right v -> case fromJSON (boundNodeIds (slMaxGroupPage lim + 1) v) of
            Error err -> errorJSON status400 ("Invalid resolve body: " <> T.pack err)
            Success (ResolveBody groups ids) -> either errorResponse id $
              sliceResult (resolveGroups lim lr groups ids)

-- | Keep at most @n@ entries of a top-level @node_ids@ array.
boundNodeIds :: Int -> Value -> Value
boundNodeIds n (Object o) = case KM.lookup "node_ids" o of
  Just (Array a) | V.length a > n -> Object (KM.insert "node_ids" (Array (V.take n a)) o)
  _ -> Object o
boundNodeIds _ v = v

-- | Whether the request declares a JSON body.
isJsonRequest :: Request -> Bool
isJsonRequest req = case lookup hContentType (requestHeaders req) of
  Just ct -> "application/json" `BS.isPrefixOf` BSC.map toLower (BSC.strip ct)
  Nothing -> False

-- | Read a request body up to @limit@ bytes; 'Nothing' as soon as it is
-- known to be larger (declared Content-Length, or the running total), so an
-- oversized body is never buffered.
readBodyLimited :: Int -> Request -> IO (Maybe BSL.ByteString)
readBodyLimited limit req
  | Just n <- declared, n > toInteger limit = pure Nothing
  | otherwise = go 0 []
  where
    declared :: Maybe Integer
    declared = lookup hContentLength (requestHeaders req) >>= readMaybe . BSC.unpack
    go n acc = do
      c <- getRequestBodyChunk req
      if BS.null c
        then pure (Just (BSL.fromChunks (reverse acc)))
        else
          let n' = n + BS.length c
          in if n' > limit then pure Nothing else go n' (c : acc)

tooLarge :: SliceLimits -> Response
tooLarge lim = errorJSON status413
  ("request body exceeds " <> T.pack (show (slMaxRequestBytes lim)) <> " bytes")

-- | Where a graph's group set lives: beside its graph.json.
groupsFileFor :: FilePath -> FilePath
groupsFileFor graphPath = takeDirectory graphPath </> "query-groups.json"

-- | @GET /api/groups@ (and @/api/groups/export@ with @download = True@):
-- the saved set, or an empty set when none was saved yet.
handleGroupsGet :: Maybe FilePath -> Bool -> IO Response
handleGroupsGet Nothing _ = pure noBackingFile
handleGroupsGet (Just graphPath) download = do
  let path = groupsFileFor graphPath
  exists <- doesFileExist path
  if not exists
    then pure (respondSet emptyGroupSet)
    else do
      r <- try (BSL.readFile path) :: IO (Either IOException BSL.ByteString)
      pure $ case r of
        Left e -> errorJSON status500 ("cannot read " <> T.pack path <> ": " <> T.pack (show e))
        Right bs -> case eitherDecode bs of
          Left err -> errorJSON status500 ("corrupt group set " <> T.pack path <> ": " <> T.pack err)
          Right gs -> respondSet gs
  where
    respondSet gs = responseLBS status200 (jsonHeaders ++ downloadHeader) (encode (gs :: GroupSet))
    downloadHeader
      | download  = [("Content-Disposition", "attachment; filename=\"query-groups.json\"")]
      | otherwise = []

-- | @PUT /api/groups@: validate and save (import) a group set beside
-- graph.json, stamped with the current graph hash. The caller has already
-- checked the write token.
handleGroupsPut :: SliceLimits -> Maybe FilePath -> LoadResult -> Request -> IO Response
handleGroupsPut _ Nothing _ _ = pure noBackingFile
handleGroupsPut lim (Just graphPath) lr req = do
  mBody <- readBodyLimited (slMaxRequestBytes lim) req
  case mBody of
    Nothing -> pure (tooLarge lim)
    Just body -> saveGroupSet lim graphPath lr body

saveGroupSet :: SliceLimits -> FilePath -> LoadResult -> BSL.ByteString -> IO Response
saveGroupSet lim graphPath lr body =
  case eitherDecode body of
    Left err -> pure (errorJSON status400 ("Invalid group set: " <> T.pack err))
    Right gs -> case validateGroupSet (slMaxGroups lim) gs of
      Left err -> pure (errorJSON status400 err)
      Right valid -> do
        let stamped = valid { gsGraphHash = Just (sliceGraphHash lr) }
            path = groupsFileFor graphPath
        r <- try (writeFileAtomic path (encode stamped)) :: IO (Either IOException ())
        pure $ case r of
          Left e -> errorJSON status500 ("cannot write " <> T.pack path <> ": " <> T.pack (show e))
          Right () -> jsonOk (object
            [ "saved"  .= path
            , "groups" .= length (gsGroups stamped)
            , "graph_hash" .= gsGraphHash stamped
            ])

noBackingFile :: Response
noBackingFile = errorJSON status501
  "group persistence needs a file-backed graph (run graphos serve with a graph.json)"

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

sliceResult :: ToJSON a => Either SliceError a -> Either SliceError Response
sliceResult = fmap jsonOk

errorResponse :: SliceError -> Response
errorResponse e = case e of
  SliceNotFound what ids -> responseLBS status404 jsonHeaders $ encode $ object
    [ "error" .= (what <> " not found: " <> T.intercalate ", " ids)
    , "kind"  .= what
    , "ids"   .= ids
    ]
  SliceBadRequest msg   -> errorJSON status400 msg
  SliceStaleCursor msg  -> errorJSON status409 msg

errorJSON :: Status -> Text -> Response
errorJSON st msg = responseLBS st jsonHeaders (encode (object ["error" .= msg]))

jsonOk :: ToJSON a => a -> Response
jsonOk = responseLBS status200 jsonHeaders . encode

jsonHeaders :: ResponseHeaders
jsonHeaders =
  [ (hContentType, "application/json; charset=utf-8")
  , ("Access-Control-Allow-Origin", "*")
  ]

textParam :: BS.ByteString -> Params -> Maybe Text
textParam key ps = case lookup key ps of
  Just (Just v) | not (BS.null v) -> Just (TE.decodeUtf8With (\_ _ -> Just '\xFFFD') v)
  _ -> Nothing

requiredText :: BS.ByteString -> Params -> Either SliceError Text
requiredText key ps = maybe (Left (SliceBadRequest ("missing parameter: " <> keyText key))) Right (textParam key ps)

optionalInt :: BS.ByteString -> Params -> Either SliceError (Maybe Int)
optionalInt key ps = case lookup key ps of
  Just (Just v) | not (BS.null v) -> case readMaybe (BSC.unpack v) :: Maybe Integer of
    -- parsed as Integer and saturated, so a huge request clamps (and is
    -- reported as capped) instead of wrapping around Int
    Just n -> Right (Just (fromInteger (max (toInteger (minBound :: Int)) (min (toInteger (maxBound :: Int)) n))))
    Nothing -> Left (SliceBadRequest ("parameter " <> keyText key <> " must be an integer"))
  _ -> Right Nothing

requiredInt :: BS.ByteString -> Params -> Either SliceError Int
requiredInt key ps = optionalInt key ps >>= maybe (Left (SliceBadRequest ("missing parameter: " <> keyText key))) Right

keyText :: BS.ByteString -> Text
keyText = TE.decodeUtf8
