-- | View catalog (view-catalog-api): what @GET /api/views@ says about each
-- view file. Pure: the server lists the directory and reads the bytes, this
-- module turns a normalization result into a catalog entry and the entries
-- into the catalog document.
module Graphos.UseCase.IngestView
  ( ViewSummary(..)
  , SummaryResult(..)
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
import qualified Data.Text as T

import Graphos.Domain.View

-- | One catalog entry. A valid entry carries its counts; an invalid one its
-- error message. Every field is strict, so evaluating a summary to weak head
-- normal form evaluates it fully and drops the decoded view it came from
-- (the catalog caches summaries, never graphs).
data ViewSummary = ViewSummary
  { vsId     :: !ViewId
  , vsBytes  :: !Integer
  , vsResult :: !SummaryResult
  } deriving (Eq, Show)

data SummaryResult
  = SummaryValid !Text !Int !Int   -- ^ title, nodes, edges
  | SummaryInvalid !Text           -- ^ error message
  deriving (Eq, Show)

-- | Summarize a normalization result for a file of the given size.
summarizeView :: ViewId -> Integer -> Either ViewError ViewGraph -> ViewSummary
summarizeView vid size result = ViewSummary
  { vsId = vid
  , vsBytes = size
  , vsResult = case result of
      Right g  -> SummaryValid (T.copy (viewGraphTitle g)) (length (viewGraphNodes g)) (length (viewGraphEdges g))
      Left err -> SummaryInvalid (viewErrorMessage err)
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
-- 'catalogLimit' of them, @truncated@ when more exist (@moreExist@ says that
-- entries beyond the given ones were not even considered).
catalogJSON :: Bool -> [ViewSummary] -> Value
catalogJSON moreExist summaries =
  let sorted = sortOn vsId summaries
      shown = take catalogLimit sorted
  in object
       [ "views"     .= map entryJSON shown
       , "truncated" .= (moreExist || length sorted > catalogLimit)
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
       SummaryValid title n e ->
         [ "title" .= title, "valid" .= True, "nodes" .= n, "edges" .= e ]
       SummaryInvalid msg ->
         [ "title" .= viewIdText (vsId s), "valid" .= False, "error" .= msg ]

-- | Error body of @GET /api/view@: the message and the requested id.
viewErrorJSON :: Text -> Maybe Text -> Value
viewErrorJSON msg mId = object $ ("error" .= msg) : maybe [] (\i -> ["id" .= i]) mId
