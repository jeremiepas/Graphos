-- | Conversation persistence across MCP server sessions
-- (mcp-conversation-persistence): conversation files round-trip any text and
-- are written atomically, startup restores every stored conversation into
-- the live state as a graph node, and add_conversation /
-- conversation_history use the one memory directory startup read.
module Graphos.Infrastructure.Server.MCPConversationPersistenceSpec (spec) where

import Control.Concurrent (forkIO)
import Control.Concurrent.MVar (newEmptyMVar, putMVar, takeMVar)
import Control.Exception (IOException, try)
import Control.Monad (forM, forM_)
import Data.Aeson (Value(..), decodeStrict, encode, toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as C8
import qualified Data.ByteString.Lazy as BSL
import Data.List (isPrefixOf, nub, sort)
import qualified Data.Map.Strict as Map
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import Data.Text.Encoding (encodeUtf8)
import Data.Text.Short (fromText)
import qualified Data.Vector as V
import System.Directory (createDirectoryIfMissing, listDirectory, removeFile, getPermissions
                        , setPermissions, setOwnerWritable, writable)
import System.FilePath ((</>))
import System.IO (IOMode(..), withBinaryFile)
import System.IO.Temp (withSystemTempDirectory)
import Test.Hspec
import Test.QuickCheck hiding (Confidence)

import Graphos.Domain.Config (GraphosConfig(..), effectiveOutputDir, defaultTemporalConfig, defaultHistoryBoostConfig, resolveOutputDir)
import Graphos.Domain.Context (ConversationNode(..), chatCommunityId)
import Graphos.Domain.Graph (buildGraph, gNodes, gEdges)
import Graphos.Domain.Types (Node(..), FileType(..), Edge(..), EdgeId(..), Relation(..)
                            , Confidence(..), extractionFromLists)
import Graphos.UseCase.Conversation (ConversationOverlay(..), legacyIdSuffix)
import Graphos.UseCase.LiveGraph (LiveGraph(..), RestoreSummary(..), restoreConversations, refreshDerived)
import Graphos.Infrastructure.Config (loadConfigFrom)
import Graphos.Infrastructure.FileSystem.Conversation
import Graphos.Infrastructure.Server.MCP

-- ───────────────────────────────────────────────
-- Fixtures
-- ───────────────────────────────────────────────

mkNode :: T.Text -> T.Text -> Node
mkNode i lbl = Node
  { nodeId = i, nodeLabel = fromText lbl
  , nodeFileType = CodeFile, nodeSourceFile = fromText "src/Auth.hs", nodeSource = Nothing
  , nodeLineStart = Nothing, nodeLineEnd = Nothing, nodeCommunityId = Nothing
  , nodeDegree = Nothing, nodeIsBridge = Nothing, nodeExtra = Nothing
  , nodeKind = Nothing, nodeSignature = Nothing, nodePresentBits = 0 }

mkEdge :: T.Text -> T.Text -> Edge
mkEdge s t = Edge (EdgeId (s <> "->" <> t)) s t Calls 1.0 (Confidence 1.0) Nothing

fixtureNodes :: [Node]
fixtureNodes = [ mkNode "node_X" "SessionValidator", mkNode "router" "RequestRouter" ]

fixtureEdges :: [Edge]
fixtureEdges = [ mkEdge "router" "node_X" ]

-- | Write the fixture graph as a (legacy-layout) graph.json in @dir@.
writeGraphFile :: FilePath -> IO FilePath
writeGraphFile dir = writeGraphFileWith dir fixtureNodes

-- | 'writeGraphFile' with other nodes (the fixture edges kept).
writeGraphFileWith :: FilePath -> [Node] -> IO FilePath
writeGraphFileWith dir nodes = do
  let path = dir </> "graph.json"
  BSL.writeFile path $ encode $ Object $ KM.fromList
    [ ("schema_version", String "1")
    , ("nodes", Array (V.fromList (map toJSON nodes)))
    , ("edges", Array (V.fromList (map toJSON fixtureEdges))) ]
  pure path

conv :: T.Text -> T.Text -> [T.Text] -> ConversationNode
conv cid q nodes = ConversationNode
  { convId = cid, convQuestion = q, convSummary = "a summary"
  , convTimestamp = "2026-04-17T180000Z", convRelevantNodes = nodes, convTokensUsed = 0 }

-- | Open a server on the fixture graph and a memory directory.
openServer :: FilePath -> FilePath -> IO (McpServer, RestoreReport)
openServer graphPath memDir = do
  r <- openMcpServerFromFile defaultMcpLimits defaultTemporalConfig defaultHistoryBoostConfig
         defaultSemanticSearchSetup memDir graphPath
  either (\e -> fail ("graph did not load: " ++ T.unpack e)) pure r

-- | The file content exactly as the writer before mcp-conversation-persistence
-- produced it (origin/main before #349: values wrapped in quotes, unescaped).
legacyRender :: ConversationNode -> T.Text
legacyRender c =
  let quoteWrap t = "\"" <> t <> "\""
      frontmatter = T.unlines
        [ "---"
        , "id: " <> quoteWrap (convId c)
        , "question: " <> quoteWrap (convQuestion c)
        , "summary: " <> quoteWrap (convSummary c)
        , "timestamp: " <> quoteWrap (convTimestamp c)
        , "relevant_nodes: [" <> T.intercalate ", " (map quoteWrap (convRelevantNodes c)) <> "]"
        , "tokens_used: " <> T.pack (show (convTokensUsed c))
        , "---"
        ]
  in frontmatter <> "\n# Q: " <> convQuestion c <> "\n\n" <> convSummary c <> "\n"

-- | Conversations the legacy writer could store faithfully: any question
-- and summary text without a colon (so no line of theirs can pose as a
-- front-matter key), single-line ids, timestamps and node ids.
newtype LegacyConversation = LegacyConversation ConversationNode deriving Show

instance Arbitrary LegacyConversation where
  arbitrary = do
    let free = T.pack <$> listOf (elements "ab \"\\\n\t-[],#'{}é→")
        simple = T.pack <$> listOf1 (elements "abcXYZ019_.")
    cid <- simple
    q <- free
    sm <- free
    ts <- simple
    ns <- listOf simple
    tok <- arbitrary
    pure $ LegacyConversation ConversationNode
      { convId = cid, convQuestion = q, convSummary = sm, convTimestamp = ts
      , convRelevantNodes = ns, convTokensUsed = tok }

-- ───────────────────────────────────────────────
-- Tool-call helpers
-- ───────────────────────────────────────────────

args :: [(T.Text, Value)] -> KM.KeyMap Value
args kvs = KM.fromList [ (Key.fromText k, v) | (k, v) <- kvs ]

toolObject :: McpServer -> T.Text -> [(T.Text, Value)] -> IO (KM.KeyMap Value)
toolObject srv name kvs = do
  out <- callTool srv name (args kvs)
  case out of
    ToolDone (Right (Object o)) -> pure o
    ToolDone r -> expectationFailure ("unexpected result: " ++ show r) >> pure KM.empty
    ToolFailed m -> expectationFailure ("tool failed: " ++ show m) >> pure KM.empty
    ToolTimedOut _ -> expectationFailure "tool timed out" >> pure KM.empty

addConv :: McpServer -> T.Text -> [T.Text] -> IO T.Text
addConv srv q nodes = do
  o <- toolObject srv "add_conversation"
         [ ("question", String q), ("answer_summary", String "kept across sessions")
         , ("source_nodes", Array (V.fromList (map String nodes))) ]
  case KM.lookup "conversation_id" o of
    Just (String c) -> pure c
    _ -> expectationFailure "no conversation_id" >> pure ""

selectedIds :: McpServer -> T.Text -> IO [T.Text]
selectedIds srv q = do
  o <- toolObject srv "select_context"
         [ ("question", String q), ("include_history", Bool True), ("verbose", Bool True) ]
  pure $ case KM.lookup "node_metadata" o of
    Just (Array xs) -> [ t | Object m <- V.toList xs, Just (String t) <- [KM.lookup "id" m] ]
    _ -> []

history :: McpServer -> T.Text -> IO ([T.Text], Value)
history srv q = do
  o <- toolObject srv "conversation_history" [("query", String q)]
  let inMem = case KM.lookup "in_memory" o of
        Just (Array xs) -> [ t | String t <- V.toList xs ]
        _ -> []
  pure (inMem, maybe Null id (KM.lookup "from_disk" o))

convFiles :: FilePath -> IO [FilePath]
convFiles memDir = sort . filter ("conv_" `isPrefixOf`) <$> listDirectory memDir

-- ───────────────────────────────────────────────
-- Arbitrary text
-- ───────────────────────────────────────────────

newtype AwkwardText = AwkwardText T.Text deriving Show

instance Arbitrary AwkwardText where
  arbitrary = AwkwardText . T.pack <$> listOf (frequency
    [ (4, arbitrary)
    , (3, elements "\"\\\n\r\t:-[],#'{}é→ ")
    , (1, elements ["---", "\"]", "\\\"", "id: x", "\n---\n"] >>= elements) ])
  shrink (AwkwardText t) = AwkwardText . T.pack <$> shrink (T.unpack t)

newtype AnyConversation = AnyConversation ConversationNode deriving Show

instance Arbitrary AnyConversation where
  arbitrary = do
    AwkwardText cid <- arbitrary
    AwkwardText q <- arbitrary
    AwkwardText s <- arbitrary
    AwkwardText ts <- arbitrary
    ns <- listOf (arbitrary >>= \(AwkwardText n) -> pure n)
    tok <- arbitrary
    pure $ AnyConversation ConversationNode
      { convId = "c" <> cid, convQuestion = q, convSummary = s, convTimestamp = ts
      , convRelevantNodes = ns, convTokensUsed = tok }

-- ───────────────────────────────────────────────
-- Spec
-- ───────────────────────────────────────────────

spec :: Spec
spec = describe "MCP conversation persistence (mcp-conversation-persistence)" $ do
  fileSpec
  restoreSpec
  startupSpec
  toolSpec

fileSpec :: Spec
fileSpec = describe "conversation files" $ do
  it "round-trips every field of any conversation (QuickCheck)" $
    property $ \(AnyConversation c) ->
      parseConversationFile (renderConversationFile c) === Right c

  it "round-trips awkward text through the memory directory (Round-trip of awkward text)" $
    withSystemTempDirectory "conv-file" $ \dir -> do
      let c = (conv "conv_20260417T180000Z" "say \"hi\"\nthen leave" ["a\"b", "c\\d"])
                { convSummary = "line one\n---\nline \"two\"" }
      saveConversationToFile (dir </> "memory") c
      loaded <- loadConversationsFromDir (dir </> "memory")
      lcConversations loaded `shouldBe` [c]
      lcRejected loaded `shouldBe` []

  it "marks its files with format: 2" $
    T.lines (renderConversationFile (conv "c" "q" [])) `shouldSatisfy` (\ls -> take 2 ls == ["---", "format: 2"])

  it "reads any file of the legacy writer back unchanged (QuickCheck)" $
    property $ \(LegacyConversation c) ->
      parseConversationFile (legacyRender c) === Right c

  it "keeps quotes and backslashes of a legacy file literally" $ do
    let c = (conv "conv_20260101T000000Z" "what does \\n mean in C:\\temp, say \"hi\"" ["Mod.f", "a\\b"])
              { convSummary = "a \"quoted\" \\t tab-less answer", convTokensUsed = 7 }
    parseConversationFile (legacyRender c) `shouldBe` Right c

  it "restores multi-line legacy values, including a --- line in the summary" $ do
    let c = (conv "conv_20260101T000000Z" "first line\nsecond \"line\"" ["node_X"])
              { convSummary = "part one\n---\npart two\n\nend" }
    parseConversationFile (legacyRender c) `shouldBe` Right c

  it "rejects a legacy file whose front matter lacks timestamp or relevant_nodes" $ do
    parseConversationFile (T.unlines ["---", "id: \"conv_a\"", "question: \"q\"", "summary: \"s\"", "---"])
      `shouldSatisfy` either (const True) (const False)
    parseConversationFile (T.unlines ["---", "id: \"conv_a\"", "question: \"q\"", "timestamp: \"t\"", "tokens_used: 0", "---"])
      `shouldSatisfy` either (const True) (const False)

  it "rejects a format 2 file without timestamp or relevant_nodes" $ do
    let full = T.lines (renderConversationFile (conv "conv_a" "q" ["n"]))
        without k = T.unlines (filter (not . T.isPrefixOf k) full)
    parseConversationFile (without "timestamp:") `shouldSatisfy` either (const True) (const False)
    parseConversationFile (without "relevant_nodes:") `shouldSatisfy` either (const True) (const False)

  it "ignores a leading UTF-8 byte-order mark (both formats)" $ do
    let c = conv "conv_a" "with a BOM" ["n"]
    parseConversationFile ("\xFEFF" <> renderConversationFile c) `shouldBe` Right c
    parseConversationFile ("\xFEFF" <> legacyRender c) `shouldBe` Right c

  it "loads a BOM-prefixed file from disk" $
    withSystemTempDirectory "conv-bom" $ \dir -> do
      let c = conv "conv_a" "with a BOM" ["n"]
      BS.writeFile (dir </> "conv_a.md") ("\xEF\xBB\xBF" <> encodeUtf8 (renderConversationFile c))
      lcConversations <$> loadConversationsFromDir dir `shouldReturn` [c]

  it "still reads a file written before escaping (current-format fixture)" $
    parseConversationFile (T.unlines
      [ "---"
      , "id: \"conv_20260417T180000Z\""
      , "question: \"How does MCP server work?\""
      , "summary: \"It exposes tools\""
      , "timestamp: \"2026-04-17T180000Z\""
      , "relevant_nodes: [\"node1\", \"node2\"]"
      , "tokens_used: 1500"
      , "---"
      , ""
      , "# Q: How does MCP server work?" ])
      `shouldBe` Right ConversationNode
        { convId = "conv_20260417T180000Z", convQuestion = "How does MCP server work?"
        , convSummary = "It exposes tools", convTimestamp = "2026-04-17T180000Z"
        , convRelevantNodes = ["node1", "node2"], convTokensUsed = 1500 }

  it "a failed write leaves no file at the target path (read-only directory)" $
    withSystemTempDirectory "conv-atomic" $ \dir -> do
      let memDir = dir </> "memory"
      createDirectoryIfMissing True memDir
      p <- getPermissions memDir
      setPermissions memDir (setOwnerWritable False p)
      stillWritable <- writable <$> getPermissions memDir
      if stillWritable
        then setPermissions memDir p >> pendingWith "permissions not enforced (running as root)"
        else do
          r <- try (saveConversationToFile memDir (conv "conv_x" "q" [])) :: IO (Either IOException ())
          setPermissions memDir p
          either (const True) (const False) r `shouldBe` True
          listDirectory memDir `shouldReturn` []

  it "loads the valid file and names the invalid one" $
    withSystemTempDirectory "conv-load" $ \dir -> do
      let memDir = dir </> "memory"
          good = conv "conv_20260417T180000Z" "a valid question" ["node_X"]
      saveConversationToFile memDir good
      TIO.writeFile (memDir </> "conv_broken.md") "no front matter here\n"
      loaded <- loadConversationsFromDir memDir
      lcConversations loaded `shouldBe` [good]
      map fst (lcRejected loaded) `shouldBe` [memDir </> "conv_broken.md"]

  it "claims a new id exclusively: an existing file is never overwritten" $
    withSystemTempDirectory "conv-claim" $ \dir -> do
      let memDir = dir </> "memory"
          mk cid = conv cid "mine" []
      createDirectoryIfMissing True memDir
      -- another process already wrote the file the clock picks
      TIO.writeFile (memDir </> "conv_T.md") "theirs\n"
      c <- saveNewConversation memDir (const False) "conv_T" mk
      convId c `shouldBe` "conv_T_2"
      TIO.readFile (memDir </> "conv_T.md") `shouldReturn` "theirs\n"
      lcConversations <$> loadConversationsFromDir memDir `shouldReturn` [mk "conv_T_2"]
      sort <$> listDirectory memDir `shouldReturn` ["conv_T.md", "conv_T_2.md"]

  it "gives racing writers on one directory distinct ids and files" $
    withSystemTempDirectory "conv-race" $ \dir -> do
      let memDir = dir </> "memory"
          writers = 16 :: Int
      dones <- forM [1 .. writers] $ \i -> do
        v <- newEmptyMVar
        _ <- forkIO $ saveNewConversation memDir (const False) "conv_T"
               (\cid -> conv cid (T.pack ("writer " ++ show i)) []) >>= putMVar v
        pure v
      saved <- mapM takeMVar dones
      length (nub (map convId saved)) `shouldBe` writers
      loaded <- lcConversations <$> loadConversationsFromDir memDir
      sort (map convQuestion loaded) `shouldBe` sort (map convQuestion saved)
      filter (not . (".md" `T.isSuffixOf`) . T.pack) <$> listDirectory memDir `shouldReturn` []

  it "a missing memory directory holds no conversation" $
    withSystemTempDirectory "conv-load" $ \dir ->
      loadConversationsFromDir (dir </> "nope") `shouldReturn` LoadedConversations [] []

restoreSpec :: Spec
restoreSpec = describe "restoreConversations (pure)" $ do
  let g = buildGraph False (extractionFromLists fixtureNodes fixtureEdges)
      live0 = mcpLive (emptyMcpState g)

  it "has no edge to a node gone after re-extraction and keeps the conversation (Dangling reference after re-extraction)" $ do
    let c = conv "conv_1" "old question" ["node_X", "node_gone"]
        (live, summary) = restoreConversations [c] live0
    summary `shouldBe` RestoreSummary { rsRestored = 1, rsDroppedEdges = 1, rsRemappedLinks = 0, rsUnresolvedLegacyLinks = 0 }
    Map.member "conv_1" (gNodes (lgHistory live)) `shouldBe` True
    Map.keys (gEdges (lgHistory live)) `shouldSatisfy` elem ("conv_1", "node_X")
    Map.keys (gEdges (lgHistory live)) `shouldNotSatisfy` any ((== "node_gone") . snd)
    Map.findWithDefault [] chatCommunityId (lgCommunities live) `shouldBe` ["conv_1"]
    -- the reference itself is kept, as on the in-session path
    Map.lookup "conv_1" (coConversations (lgOverlay live)) `shouldBe` Just c

  it "gives the edge back when the vanished node is re-created" $ do
    let (live, _) = restoreConversations [conv "conv_1" "old question" ["node_X", "node_gone"]] live0
        g' = buildGraph False (extractionFromLists (fixtureNodes ++ [mkNode "node_gone" "Back"]) fixtureEdges)
        live' = refreshDerived True g' live
    Map.keys (gEdges (lgHistory live')) `shouldSatisfy` elem ("conv_1", "node_gone")

  it "leaves the code graph, its analysis inputs and the version alone" $ do
    let (live, _) = restoreConversations [conv "conv_1" "q" ["node_X"], conv "conv_2" "r" []] live0
    gNodes (lgGraph live) `shouldBe` gNodes (lgGraph live0)
    lgVersion live `shouldBe` lgVersion live0
    Map.findWithDefault [] chatCommunityId (lgCommunities live) `shouldBe` ["conv_1", "conv_2"]

  -- #362: links saved under the 16-bit id scheme
  it "remaps an old-scheme link to the one current node with the same suffix, and counts the others" $ do
    let dbA = "79588d18feba99d2_db_Function:dbGetById"   -- src/db.ts
        auth = "8eabebcbc7a182f5_base_Module:base.py"     -- src/auth/base.py
        authB = "17b3a1cd1aaba946_base_Module:base.py"    -- another base.py
        gl = buildGraph False (extractionFromLists
               (fixtureNodes ++ map (`mkNode` "n") [dbA, auth, authB]) fixtureEdges)
        liveL = mcpLive (emptyMcpState gl)
        c = conv "conv_1" "q" [ "65227_db_Function:dbGetById"  -- one match: remapped
                              , "63407_base_Module:base.py"    -- two matches: left alone
                              , "12_nowhere_Function:f"        -- no match: left alone
                              , "node_X" ]                     -- current id: untouched
        (live, summary) = restoreConversations [c] liveL
    rsRemappedLinks summary `shouldBe` 1
    rsUnresolvedLegacyLinks summary `shouldBe` 2
    rsDroppedEdges summary `shouldBe` 2
    convRelevantNodes <$> Map.lookup "conv_1" (coConversations (lgOverlay live))
      `shouldBe` Just [dbA, "63407_base_Module:base.py", "12_nowhere_Function:f", "node_X"]
    Map.keys (gEdges (lgHistory live)) `shouldSatisfy` elem ("conv_1", dbA)
    Map.keys (gEdges (lgHistory live)) `shouldSatisfy` elem ("conv_1", "node_X")

  it "leaves a link alone when its old-scheme id is still present in the graph" $ do
    let gl = buildGraph False (extractionFromLists
               (fixtureNodes ++ map (`mkNode` "n") ["65227_db_Function:f", "79588d18feba99d2_db_Function:f"]) fixtureEdges)
        (live, summary) = restoreConversations [conv "conv_1" "q" ["65227_db_Function:f"]] (mcpLive (emptyMcpState gl))
    (rsRemappedLinks summary, rsUnresolvedLegacyLinks summary) `shouldBe` (0, 0)
    convRelevantNodes <$> Map.lookup "conv_1" (coConversations (lgOverlay live))
      `shouldBe` Just ["65227_db_Function:f"]

  it "recognises only a 1-5 digit prefix as the old scheme" $ do
    legacyIdSuffix "65227_db_Function:f" `shouldBe` Just "db_Function:f"
    legacyIdSuffix "0_doc_README" `shouldBe` Just "doc_README"
    legacyIdSuffix "123456_db_Function:f" `shouldBe` Nothing
    legacyIdSuffix "79588d18feba99d2_db_Function:f" `shouldBe` Nothing
    legacyIdSuffix "node_X" `shouldBe` Nothing
    legacyIdSuffix "65227" `shouldBe` Nothing

  it "restores nothing from an empty list" $ do
    let (live, summary) = restoreConversations [] live0
    summary `shouldBe` RestoreSummary 0 0 0 0
    lgOverlay live `shouldBe` lgOverlay live0

startupSpec :: Spec
startupSpec = describe "startup restore" $ do
  it "restores a valid file, names a corrupt one and still answers initialize (Corrupt conversation file)" $
    withSystemTempDirectory "conv-startup" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      saveConversationToFile memDir (conv "conv_20260417T180000Z" "how is the session validated" ["node_X"])
      TIO.writeFile (memDir </> "conv_broken.md") "no front matter\n"
      (srv, report) <- openServer graphPath memDir
      rrRestored report `shouldBe` 1
      map fst (rrRejected report) `shouldBe` [memDir </> "conv_broken.md"]
      restoreReportLines report `shouldSatisfy` any (T.isInfixOf (T.pack (memDir </> "conv_broken.md")))
      let inP = dir </> "in"
          outP = dir </> "out"
      BS.writeFile inP "{\"jsonrpc\":\"2.0\",\"id\":1,\"method\":\"initialize\",\"params\":{}}\n"
      withBinaryFile inP ReadMode $ \inH -> withBinaryFile outP WriteMode $ \outH ->
        serveMcpServer srv inH outH
      out <- BS.readFile outP
      case [ o | l <- C8.lines out, Just (Object o) <- [decodeStrict l] ] of
        [o] -> KM.member "result" o `shouldBe` True
        other -> expectationFailure ("expected one response, got " ++ show other)

  it "logs the old-scheme links it remapped and leaves the saved file as it was (#362)" $
    withSystemTempDirectory "conv-startup" $ \dir -> do
      let memDir = dir </> "memory"
          dbA = "79588d18feba99d2_db_Function:dbGetById"
      path <- writeGraphFileWith dir (fixtureNodes ++ [mkNode dbA "dbGetById"])
      saveConversationToFile memDir (conv "conv_20260417T180000Z" "q" ["65227_db_Function:dbGetById", "7_gone_Function:g"])
      files <- listDirectory memDir
      saved <- mapM (BS.readFile . (memDir </>)) files
      (srv, report) <- openServer path memDir
      (rrRemappedLinks report, rrUnresolvedLegacyLinks report) `shouldBe` (1, 1)
      restoreReportLines report `shouldSatisfy`
        elem "[graphos] 1 conversation link(s) remapped to the new id scheme, 1 unresolved"
      st <- readMcpState srv
      Map.keys (gEdges (lgHistory (mcpLive st))) `shouldSatisfy` elem ("conv_20260417T180000Z", dbA)
      reread <- mapM (BS.readFile . (memDir </>)) files
      reread `shouldBe` saved

  it "logs no remap line when no link uses the old scheme" $
    withSystemTempDirectory "conv-startup" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      saveConversationToFile memDir (conv "conv_20260417T180000Z" "q" ["node_X"])
      (_, report) <- openServer graphPath memDir
      restoreReportLines report `shouldNotSatisfy` any (T.isInfixOf "remapped to the new id scheme")

  it "reports one dropped conversation edge for a reference to a vanished node" $
    withSystemTempDirectory "conv-startup" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      saveConversationToFile memDir (conv "conv_20260417T180000Z" "q" ["node_X", "node_gone"])
      (srv, report) <- openServer graphPath memDir
      rrDroppedEdges report `shouldBe` 1
      take 1 (restoreReportLines report) `shouldSatisfy` any (T.isInfixOf "dropped 1 conversation edge")
      st <- readMcpState srv
      Map.member "conv_20260417T180000Z" (gNodes (lgHistory (mcpLive st))) `shouldBe` True
      convRelevantNodes <$> Map.lookup "conv_20260417T180000Z" (coConversations (lgOverlay (mcpLive st)))
        `shouldBe` Just ["node_X", "node_gone"]

  it "restores files of the legacy writer and rejects a half front matter" $
    withSystemTempDirectory "conv-startup" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
          old = (conv "conv_20260101T000000Z" "where is C:\\temp\nread" ["node_X"])
                  { convSummary = "see \"router\"\n---\ndone" }
      createDirectoryIfMissing True memDir
      TIO.writeFile (memDir </> "conv_20260101T000000Z.md") (legacyRender old)
      TIO.writeFile (memDir </> "conv_20260102T000000Z.md")
        (T.unlines ["---", "id: \"conv_20260102T000000Z\"", "question: \"q\"", "---"])
      (srv, report) <- openServer graphPath memDir
      rrRestored report `shouldBe` 1
      map fst (rrRejected report) `shouldBe` [memDir </> "conv_20260102T000000Z.md"]
      st <- readMcpState srv
      Map.lookup "conv_20260101T000000Z" (coConversations (lgOverlay (mcpLive st))) `shouldBe` Just old

toolSpec :: Spec
toolSpec = describe "tools over the one memory directory" $ do
  it "a conversation saved in one session is a graph node in the next (Conversation from a previous session is selectable)" $
    withSystemTempDirectory "conv-restart" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      -- session 1
      (srv1, _) <- openServer graphPath memDir
      cid <- addConv srv1 "how does zanzibar validation work" ["node_X"]
      convFiles memDir `shouldReturn` [T.unpack cid <> ".md"]
      -- session 2: a fresh server on the same graph and memory directory
      (srv2, report) <- openServer graphPath memDir
      rrRestored report `shouldBe` 1
      st <- readMcpState srv2
      let live = mcpLive st
      Map.member cid (gNodes (lgHistory live)) `shouldBe` True
      Map.member cid (gNodes (lgGraph live)) `shouldBe` False
      Map.keys (gEdges (lgHistory live)) `shouldSatisfy` elem (cid, "node_X")
      selectedIds srv2 "zanzibar validation" >>= (`shouldContain` [cid])
      (inMem, fromDisk) <- history srv2 "zanzibar"
      inMem `shouldSatisfy` any (T.isInfixOf "how does zanzibar validation work")
      inMem `shouldSatisfy` any (T.isInfixOf "kept across sessions")
      fromDisk `shouldBe` Array V.empty
      -- the relevant-node list survives the restart unchanged
      st2 <- readMcpState srv2
      convRelevantNodes <$> Map.lookup cid (coConversations (lgOverlay (mcpLive st2)))
        `shouldBe` Just ["node_X"]

  it "two conversations in one second get two ids and two files (Two conversations in one second)" $
    withSystemTempDirectory "conv-ids" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      (srv, _) <- openServer graphPath memDir
      c1 <- addConv srv "first quokka" []
      c2 <- addConv srv "second quokka" []
      c1 `shouldNotBe` c2
      length <$> convFiles memDir `shouldReturn` 2

  it "never reuses the id of a file the restore skipped" $
    withSystemTempDirectory "conv-ids" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      (srv, _) <- openServer graphPath memDir
      c1 <- addConv srv "first" []
      -- the live state forgets nothing, so emulate a skipped file: a fresh
      -- server over a corrupted copy of the first file
      TIO.writeFile (memDir </> T.unpack c1 <> ".md") "corrupt\n"
      (srv2, report) <- openServer graphPath memDir
      length (rrRejected report) `shouldBe` 1
      c2 <- addConv srv2 "second" []
      c2 `shouldNotBe` c1
      TIO.readFile (memDir </> T.unpack c1 <> ".md") `shouldReturn` "corrupt\n"

  it "conversation_history honours a limit above 10, defaulting to 10" $
    withSystemTempDirectory "conv-limit" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      forM_ [1 .. 15 :: Int] $ \i ->
        saveConversationToFile memDir
          (conv (T.pack ("conv_2026010" ++ show (i `div` 10) ++ "T0000" ++ show (i `mod` 10) ++ "Z")) "narwhal question" [])
      (srv, report) <- openServer graphPath memDir
      rrRestored report `shouldBe` 15
      (dflt, _) <- history srv "narwhal"
      length dflt `shouldBe` 10
      o <- toolObject srv "conversation_history" [("query", String "narwhal"), ("limit", Number 12)]
      KM.lookup "total_matches" o `shouldBe` Just (Number 12)
      all15 <- toolObject srv "conversation_history" [("query", String "narwhal"), ("limit", Number 50)]
      KM.lookup "total_matches" all15 `shouldBe` Just (Number 15)

  it "conversation_history answers from the live state: deleting a file mid-session changes nothing" $
    withSystemTempDirectory "conv-live" $ \dir -> do
      graphPath <- writeGraphFile dir
      let memDir = dir </> "memory"
      saveConversationToFile memDir (conv "conv_20260417T180000Z" "where are walrus tokens checked" ["node_X"])
      (srv, _) <- openServer graphPath memDir
      hBefore <- history srv "walrus"
      fst hBefore `shouldSatisfy` (not . null)
      files <- listDirectory memDir
      forM_ files (removeFile . (memDir </>))
      hAfter <- history srv "walrus"
      hAfter `shouldBe` hBefore
      snd hAfter `shouldBe` Array V.empty

  it "uses <output>/memory for a configured output: build/graph (Configured output directory)" $
    withSystemTempDirectory "conv-output" $ \dir -> do
      graphPath <- writeGraphFile dir
      TIO.writeFile (dir </> "graphos.yaml") "output: build/graph\n"
      cfg <- loadConfigFrom (dir </> "graphos.yaml")
      effectiveOutputDir cfg `shouldBe` "build/graph"
      mcpMemoryDir (effectiveOutputDir cfg) `shouldBe` "build/graph/memory"
      let memDir = dir </> mcpMemoryDir (effectiveOutputDir cfg)
      (srv, _) <- openServer graphPath memDir
      cid <- addConv srv "where is the router" ["router"]
      listDirectory (dir </> "build" </> "graph" </> "memory") `shouldReturn` [T.unpack cid <> ".md"]
      (_, report) <- openServer graphPath memDir
      rrRestored report `shouldBe` 1
      rrMemoryDir report `shouldBe` memDir

  it "lets -o win over output: for the memory directory (the resolution graphos --mcp uses)" $
    withSystemTempDirectory "conv-output" $ \dir -> do
      TIO.writeFile (dir </> "graphos.yaml") "output: build/graph\n"
      cfg <- loadConfigFrom (dir </> "graphos.yaml")
      mcpMemoryDir (resolveOutputDir True "cli-out" (gcOutput cfg)) `shouldBe` "cli-out/memory"
      mcpMemoryDir (resolveOutputDir False "graphos-out" (gcOutput cfg)) `shouldBe` "build/graph/memory"
      mcpMemoryDir (resolveOutputDir False "graphos-out" Nothing) `shouldBe` "graphos-out/memory"
