{-# LANGUAGE OverloadedStrings #-}
-- | GraphML export (for Gephi, yEd).
--
-- Nodes carry label, source file, kind, file type and community; edges carry
-- relation, weight and confidence. Streamed through a lazy 'TB.Builder' so
-- the document is never materialised as one strict string.
module Graphos.Infrastructure.Export.GraphML
  ( exportGraphML
  , generateGraphML
  ) where

import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Builder as TB
import qualified Data.Text.Lazy.Encoding as TLE
import Data.Text.Short (toText)

import Graphos.Domain.Types
import Graphos.Domain.Graph.Core (Graph(..))
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeFileAtomic)

-- | Export graph as GraphML.
exportGraphML :: Graph -> FilePath -> IO ()
exportGraphML g path =
  writeFileAtomic path (TLE.encodeUtf8 (generateGraphML g))

-- | The GraphML document of a graph (nodes and edges in id order).
generateGraphML :: Graph -> TL.Text
generateGraphML g = TB.toLazyText $ mconcat
  [ "<?xml version=\"1.0\" encoding=\"UTF-8\"?>\n"
  , "<graphml xmlns=\"http://graphml.graphdrawing.org/xmlns\">\n"
  , key "label" "node" "string"
  , key "source_file" "node" "string"
  , key "kind" "node" "string"
  , key "file_type" "node" "string"
  , key "community" "node" "int"
  , key "relation" "edge" "string"
  , key "weight" "edge" "double"
  , key "confidence" "edge" "double"
  , "  <graph id=\"G\" edgedefault=\"" <> (if gDirected g then "directed" else "undirected") <> "\">\n"
  , foldMap nodeXml (Map.elems (gNodes g))
  , foldMap edgeXml (Map.elems (gEdges g))
  , "  </graph>\n"
  , "</graphml>\n"
  ]
  where
    key :: Text -> Text -> Text -> TB.Builder
    key name for ty = "  <key id=\"" <> TB.fromText name <> "\" for=\"" <> TB.fromText for
      <> "\" attr.name=\"" <> TB.fromText name <> "\" attr.type=\"" <> TB.fromText ty <> "\"/>\n"

    nodeXml n = mconcat
      [ "    <node id=\"", esc (nodeId n), "\">\n"
      , dat "label" (toText (nodeLabel n))
      , dat "source_file" (toText (nodeSourceFile n))
      , maybe mempty (dat "kind" . toText) (nodeKind n)
      , dat "file_type" (T.pack (show (nodeFileType n)))
      , maybe mempty (dat "community" . T.pack . show) (nodeCommunityId n)
      , "    </node>\n"
      ]

    edgeXml e = mconcat
      [ "    <edge source=\"", esc (edgeSource e), "\" target=\"", esc (edgeTarget e), "\">\n"
      , dat "relation" (relationToText (edgeRelation e))
      , dat "weight" (T.pack (show (edgeWeight e)))
      , dat "confidence" (let Confidence c = edgeConfidence e in T.pack (show c))
      , "    </edge>\n"
      ]

    dat :: Text -> Text -> TB.Builder
    dat k v = "      <data key=\"" <> TB.fromText k <> "\">" <> esc v <> "</data>\n"

    esc :: Text -> TB.Builder
    esc = TB.fromText . T.concatMap escChar
    escChar c = case c of
      '&'  -> "&amp;"
      '<'  -> "&lt;"
      '>'  -> "&gt;"
      '"'  -> "&quot;"
      '\'' -> "&apos;"
      _ | c < ' ' && c `notElem` ("\t\n\r" :: String) -> ""   -- not representable in XML 1.0
        | otherwise -> T.singleton c
