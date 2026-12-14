-- | View catalog (view-catalog-api): what @GET /api/views@ says about each
-- view file. Pure: the server lists the directory and reads the bytes, this
-- module turns a normalization result into a catalog entry and the entries
-- into the catalog document.
module Graphos.UseCase.IngestView
  ( ViewSummary(..)
  , summarizeView
  , summarizeViewBytes
  , viewSourcePath
  , catalogLimit
  , catalogJSON
  , viewErrorJSON
  ) where

import Data.Aeson (Value, object, (.=))
import qualified Data.ByteString as BS
import Data.List (sortOn)
import Data.Text (Text)

import Graphos.Domain.View

-- | One catalog entry. A valid entry carries its counts; an invalid one its
-- error message.
data ViewSummary = ViewSummary
  { vsId     :: !ViewId
  , vsBytes  :: !Integer
  , vsResult :: !(Either ViewError (Text, Int, Int))  -- ^ title, nodes, edges
  } deriving (Eq, Show)

-- | Summarize a normalization result for a file of the given size.
summarizeView :: ViewId -> Integer -> Either ViewError ViewGraph -> ViewSummary
summarizeView vid size result = ViewSummary
  { vsId = vid
  , vsBytes = size
  , vsResult = fmap (\g -> (viewGraphTitle g, length (viewGraphNodes g), length (viewGraphEdges g))) result
  }

-- | Normalize the bytes of a view file and summarize the result.
summarizeViewBytes :: ViewLimits -> ViewId -> BS.ByteString -> ViewSummary
summarizeViewBytes lim vid bytes =
  summarizeView vid (fromIntegral (BS.length bytes)) (normalizeView lim vid bytes)

-- | Where a view lives, relative to the served directory. Never absolute,
-- so the catalog does not reveal the server's file system layout.
viewSourcePath :: ViewId -> Text
viewSourcePath vid = "views/" <> viewIdText vid <> ".json"

-- | Most entries one catalog lists.
catalogLimit :: Int
catalogLimit = 200

-- | The catalog document: entries sorted by identifier, at most
-- 'catalogLimit' of them, @truncated@ when more exist.
catalogJSON :: [ViewSummary] -> Value
catalogJSON summaries =
  let sorted = sortOn vsId summaries
      shown = take catalogLimit sorted
  in object
       [ "views"     .= map entryJSON shown
       , "truncated" .= (length sorted > catalogLimit)
       , "limit"     .= catalogLimit
       ]

entryJSON :: ViewSummary -> Value
entryJSON s =
  let common =
        [ "id"     .= viewIdText (vsId s)
        , "source" .= viewSourcePath (vsId s)
        , "bytes"  .= vsBytes s
        ]
  in object $ common ++ case vsResult s of
       Right (title, n, e) ->
         [ "title" .= title, "valid" .= True, "nodes" .= n, "edges" .= e ]
       Left err ->
         [ "title" .= viewIdText (vsId s), "valid" .= False, "error" .= viewErrorMessage err ]

-- | Error body of @GET /api/view@: the message and the requested id.
viewErrorJSON :: Text -> Maybe Text -> Value
viewErrorJSON msg mId = object $ ("error" .= msg) : maybe [] (\i -> ["id" .= i]) mId
