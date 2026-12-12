{-# LANGUAGE OverloadedStrings #-}
-- | The one canvas writer (consumable-graph-outputs, canvas-export).
--
-- Two renderings share this module:
--
-- * 'writeVaultCanvas' — the @graph.canvas@ of the @--obsidian@ vault export,
--   moved here unchanged from "Graphos.Infrastructure.Export.Obsidian" (same
--   bytes as before the extraction).
-- * 'subgraphCanvas' / 'diffCanvas' — focused Obsidian JSON Canvas documents
--   for @subgraph --canvas@ and @diff --canvas@: one text node per source
--   file, colored by category (sub-graph) or change status (diff), one edge
--   per pair of files with cross-file relations, and a deterministic grid
--   layout so the same input yields byte-identical output.
module Graphos.Infrastructure.Export.Canvas
  ( -- * Vault canvas
    writeVaultCanvas
  , renderVaultCanvas
    -- * File categories
  , PathCategory(..)
  , fileCategory
  , categoryName
  , categoryColor
  , statusColor
    -- * Focused canvas
  , CanvasFile(..)
  , CanvasLink(..)
  , fileLinks
  , renderCanvas
  , subgraphCanvas
  , diffCanvas
  , writeCanvas
  ) where

import Data.Aeson (Value, object, (.=), encode)
import Data.Char (toLower)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Text.Encoding as TE
import Data.Text.Short (toText)
import System.FilePath (takeExtension, takeFileName, takeDirectory)

import Graphos.Domain.Types
import Graphos.Domain.Graph (Graph, gNodes, gEdges)
import Graphos.Infrastructure.FileSystem.AtomicWrite (writeStringFileAtomic, writeFileAtomic)
import Graphos.UseCase.Diff (FileStatus(..), fileStatusName)
import qualified Data.ByteString.Lazy as BL

-- ───────────────────────────────────────────────
-- Vault canvas (the --obsidian graph.canvas, unchanged)
-- ───────────────────────────────────────────────

-- | Write @graph.canvas@ into an Obsidian vault directory.
writeVaultCanvas :: Graph -> FilePath -> CommunityMap -> IO ()
writeVaultCanvas g dir commMap =
  writeStringFileAtomic (dir ++ "/graph.canvas") (renderVaultCanvas g commMap)

-- | The vault canvas body (members per community, then every edge).
renderVaultCanvas :: Graph -> CommunityMap -> String
renderVaultCanvas g commMap =
  let nodesSection = concatMap (uncurry formatCanvasNodesInCommunity) (Map.toList commMap)
      edgesSection = [formatCanvasEdge src tgt | ((src, tgt), _) <- Map.toList (gEdges g)]
  in unlines (["---", "nodes:"] ++ nodesSection ++ ["edges:"] ++ edgesSection)

formatCanvasNodesInCommunity :: CommunityId -> [NodeId] -> [String]
formatCanvasNodesInCommunity cid members =
  [ "  - id: " ++ show (cid * 1000 + idx) ++ "\n    node: " ++ T.unpack nid ++ "\n    community: " ++ show cid
  | (idx, nid) <- zip [0..] members
  ]

formatCanvasEdge :: NodeId -> NodeId -> String
formatCanvasEdge src tgt =
  "  - from: " ++ T.unpack src ++ "\n    to: " ++ T.unpack tgt

-- ───────────────────────────────────────────────
-- File categories
-- ───────────────────────────────────────────────

-- | Path-convention category of a source file.
data PathCategory = SourceCategory | TestCategory | DocCategory | ConfigCategory
  deriving (Eq, Ord, Show, Enum, Bounded)

categoryName :: PathCategory -> Text
categoryName SourceCategory = "source"
categoryName TestCategory   = "test"
categoryName DocCategory    = "doc"
categoryName ConfigCategory = "config"

-- | Classify a path: test (test directories, @*Spec@/@*_test@/@*.test.*@
-- files), then doc (docs directories, prose extensions), then config
-- (configuration/manifest extensions and well-known build files), otherwise
-- source.
fileCategory :: Text -> PathCategory
fileCategory path
  | any (`elem` testDirs) dirs || isTestName = TestCategory
  | any (`elem` docDirs) dirs || ext `elem` docExts = DocCategory
  | ext `elem` configExts || base `elem` configNames = ConfigCategory
  | otherwise = SourceCategory
  where
    p     = map toLower (T.unpack path)
    base  = takeFileName p
    ext   = takeExtension p
    stem  = take (length base - length ext) base
    dirs  = init' (T.splitOn "/" (T.pack p))
    init' xs = if null xs then [] else init xs
    testDirs = ["test", "tests", "spec", "specs", "__tests__", "testing"]
    docDirs  = ["doc", "docs"]
    origStem = let ob = takeFileName (T.unpack path) in take (length ob - length ext) ob
    isTestName =
         any (`T.isSuffixOf` T.pack origStem) ["Spec", "Test", "Tests"]
      || any (`T.isSuffixOf` T.pack stem) ["_test", ".test", "-test", ".spec", "_spec", "-spec"]
      || "test_" `T.isPrefixOf` T.pack base
    docExts    = [".md", ".markdown", ".rst", ".adoc", ".txt", ".org"]
    configExts = [".yaml", ".yml", ".json", ".toml", ".ini", ".cfg", ".conf", ".cabal", ".nix"
                 , ".lock", ".env", ".xml", ".properties"]
    configNames = ["dockerfile", "makefile", "cabal.project", ".gitignore", ".dockerignore", "justfile"]

-- | Obsidian canvas preset colors ("1" red … "6" purple).
categoryColor :: PathCategory -> Text
categoryColor SourceCategory = "5"   -- cyan
categoryColor TestCategory   = "4"   -- green
categoryColor DocCategory    = "6"   -- purple
categoryColor ConfigCategory = "3"   -- yellow

statusColor :: FileStatus -> Text
statusColor FileAdded   = "4"   -- green
statusColor FileRemoved = "1"   -- red
statusColor FileChanged = "3"   -- yellow

-- ───────────────────────────────────────────────
-- Focused canvas
-- ───────────────────────────────────────────────

-- | One file node: its path, the tag shown under it (category or status)
-- and its preset color.
data CanvasFile = CanvasFile
  { cfPath  :: !Text
  , cfTag   :: !Text
  , cfColor :: !Text
  } deriving (Eq, Show)

-- | A directed file-to-file link carrying the number of node-level relations
-- it aggregates.
data CanvasLink = CanvasLink
  { clFrom  :: !Text
  , clTo    :: !Text
  , clCount :: !Int
  } deriving (Eq, Show)

-- | Aggregate a graph's cross-file edges between the given files: one pass
-- over the edge map, O(E log F).
fileLinks :: Set Text -> Graph -> Map.Map (Text, Text) Int
fileLinks files g = Map.fromListWith (+)
  [ ((fs, ft), 1)
  | ((s, t), _) <- Map.toList (gEdges g)
  , Just fs <- [fileOfId s]
  , Just ft <- [fileOfId t]
  , fs /= ft
  , fs `Set.member` files
  , ft `Set.member` files
  ]
  where
    fileOfId nid = do
      n <- Map.lookup nid (gNodes g)
      let f = toText (nodeSourceFile n)
      if T.null f then Nothing else Just f

-- Layout constants (canvas pixels).
nodeWidth, nodeHeight, gapX, gapY :: Int
nodeWidth  = 400
nodeHeight = 120
gapX       = 80
gapY       = 60

-- | Render a JSON Canvas document. Files are sorted by path and placed on a
-- near-square grid in that order (files of one directory stay adjacent);
-- links are sorted; every element sits on its own line so canvases diff
-- cleanly. A legend text node sits above the grid.
renderCanvas :: Text -> [CanvasFile] -> [CanvasLink] -> Text
renderCanvas legend files0 links0 =
  T.unlines $
       ["{", "\"nodes\":["]
    ++ commaLines (legendNode : zipWith placeNode [0 :: Int ..] files)
    ++ ["],", "\"edges\":["]
    ++ commaLines (map edgeValue links)
    ++ ["]", "}"]
  where
    files = sortOn cfPath files0
    links = sortOn (\l -> (clFrom l, clTo l)) [ l | l <- links0, clFrom l `Set.member` known, clTo l `Set.member` known ]
    known = Set.fromList (map cfPath files)
    cols  = max 1 (ceiling (sqrt (fromIntegral (length files) :: Double)) :: Int)
    nodeIdOf p = "file:" <> p
    legendNode = object
      [ "id" .= ("legend" :: Text), "type" .= ("text" :: Text), "text" .= legend
      , "x" .= (0 :: Int), "y" .= negate (nodeHeight + gapY)
      , "width" .= max nodeWidth (cols * (nodeWidth + gapX) - gapX), "height" .= nodeHeight ]
    placeNode i f =
      let (row, col) = i `divMod` cols
          dir = T.pack (takeDirectory (T.unpack (cfPath f)))
      in object
           [ "id"     .= nodeIdOf (cfPath f)
           , "type"   .= ("text" :: Text)
           , "text"   .= ("**" <> T.pack (takeFileName (T.unpack (cfPath f))) <> "**\n\n`"
                          <> (if dir == "." then "" else dir <> "/") <> "`\n\n_" <> cfTag f <> "_")
           , "x"      .= (col * (nodeWidth + gapX))
           , "y"      .= (row * (nodeHeight + gapY))
           , "width"  .= nodeWidth
           , "height" .= nodeHeight
           , "color"  .= cfColor f
           ]
    edgeValue l = object $
      [ "id"       .= ("edge:" <> clFrom l <> "->" <> clTo l)
      , "fromNode" .= nodeIdOf (clFrom l)
      , "toNode"   .= nodeIdOf (clTo l)
      , "toEnd"    .= ("arrow" :: Text)
      ] ++ [ "label" .= T.pack (show (clCount l)) | clCount l > 1 ]
    commaLines vs = case reverse (map (("\t" <>) . encodeLine) vs) of
      []          -> []
      (lst : rest) -> reverse (lst : map (<> ",") rest)

encodeLine :: Value -> Text
encodeLine = TL.toStrict . TLE.decodeUtf8 . encode

-- | Canvas of a sub-graph: every source file of its nodes, colored by
-- category, linked by the sub-graph's cross-file relations.
subgraphCanvas :: Graph -> Text
subgraphCanvas g =
  renderCanvas legend
    [ CanvasFile f (categoryName c) (categoryColor c) | f <- Set.toList files, let c = fileCategory f ]
    (toLinks (fileLinks files g))
  where
    files = Set.fromList [ f | n <- Map.elems (gNodes g), let f = toText (nodeSourceFile n), not (T.null f) ]
    legend = "**Sub-graph files** (" <> T.pack (show (Set.size files)) <> ")\n\n"
          <> "cyan: source · green: test · purple: doc · yellow: config"

-- | Canvas of a diff: only files with differences, colored by change status,
-- linked by cross-file relations present in either graph.
diffCanvas :: Graph -> Graph -> [(Text, FileStatus)] -> Text
diffCanvas old new statuses =
  renderCanvas legend
    [ CanvasFile f (fileStatusName st) (statusColor st) | (f, st) <- statuses ]
    (toLinks (Map.unionWith max (fileLinks files old) (fileLinks files new)))
  where
    files = Set.fromList (map fst statuses)
    legend = "**Changed files** (" <> T.pack (show (Set.size files)) <> ")\n\n"
          <> "green: added · red: removed · yellow: changed"

toLinks :: Map.Map (Text, Text) Int -> [CanvasLink]
toLinks m = [ CanvasLink a b c | ((a, b), c) <- Map.toList m ]

-- | Write a rendered canvas atomically (UTF-8).
writeCanvas :: FilePath -> Text -> IO ()
writeCanvas path = writeFileAtomic path . BL.fromStrict . TE.encodeUtf8
