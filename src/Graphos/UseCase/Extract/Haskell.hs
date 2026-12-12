-- | Haskell stub extraction — parses module name, imports, top-level declarations
-- and the calls between them (haskell-call-edges).
-- Used as fallback when HLS returns 0 symbols (e.g., not yet indexed).
{-# LANGUAGE ScopedTypeVariables #-}
module Graphos.UseCase.Extract.Haskell
  ( extractHaskellStub
  , parseHaskellModule
  , parseHaskellImports
  , parseHaskellDecls
  , parseHaskellDeclNames
  , HaskellDecl(..)
  , haskellDeclsVersion
  , isTopLevelDecl
  , extractDeclName
  , extractImportName
  , haskellStubNodes
  , haskellStubNodesIO
  , haskellStubNodesWith
  , haskellStubEdges
  , haskellCallsWith
  , parseHaskellDeclBodies
  , BodyToken(..)
  , bodyTokens
  , HaskellImport(..)
  , parseHaskellImportDecls
  , resolveHaskellModule
  , resolveHaskellImport
  , resolveHaskellImportPath
  ) where

import Control.Concurrent.MVar (MVar, modifyMVar_, newMVar, withMVar)
import Control.Exception (SomeException, catch, try)
import Control.Monad (filterM)
import Data.Char (isAlpha, isAlphaNum, isDigit, isSpace, isUpper)
import Data.List (dropWhileEnd, find, intercalate, isInfixOf, isPrefixOf, isSuffixOf, nub, sort)

import qualified Data.IntMap.Strict as IM
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Maybe (listToMaybe)
import System.Directory (doesDirectoryExist, doesFileExist, listDirectory)
import System.FilePath (dropExtension, makeRelative, takeDirectory, (</>), takeExtension)
import System.IO.Unsafe (unsafePerformIO)
import Data.Bits ((.|.))
import qualified Data.Text as T
import Data.Text.Short (fromText)

import Graphos.Domain.Types
import Graphos.Domain.Graph (makeStubNode)
import Graphos.UseCase.CallResolution (inferredCallConfidence)

-- | Haskell-aware stub extraction
extractHaskellStub :: FilePath -> IO Extraction
extractHaskellStub filePath = catch (do
  content <- readFile filePath
  resolved <- mapM (resolveHaskellModule filePath) (parseHaskellImports content)
  let allNodes = haskellStubNodesWith filePath content resolved
      edges = haskellStubEdges filePath allNodes
      (callEdges, pending) = haskellCallsWith filePath content resolved
  pure ((extractionFromLists allNodes (edges ++ callEdges)) { extractionPendingCalls = pending })
  ) $ \(_ :: SomeException) -> pure (extractionFromLists [makeStubNode filePath] [])

-- | Build a canonical module node ID.
-- Module IDs are shared across all files that import or declare the same module
-- name, which enables cross-file import edges. The special module name 'Main' is
-- kept directory-scoped to avoid merging unrelated executable entry points.
canonicalModuleId :: T.Text -> FilePath -> NodeId
canonicalModuleId name filePath
  | name == T.pack "Main" =
      let dirPart = reverse $ dropWhile (/= '/') $ reverse filePath
          dirHash = abs (T.foldl' (\acc c -> acc * 31 + fromEnum c) (0 :: Int) (T.pack dirPart) `mod` 65536)
      in T.pack (show dirHash) <> T.pack "_" <> name
  | otherwise = T.pack "mod_" <> name

-- | The directory hash that prefixes the declaration node ids of a file.
dirHashPrefix :: FilePath -> T.Text
dirHashPrefix filePath =
  let dirPart = reverse $ dropWhile (/= '/') $ reverse filePath
      dirHash = abs (T.foldl' (\acc c -> acc * 31 + fromEnum c) (0 :: Int) (T.pack dirPart) `mod` 65536)
  in T.pack (show dirHash)

-- | Parse Haskell source for module name, imports, and top-level decl names
haskellStubNodes :: FilePath -> String -> [Node]
haskellStubNodes filePath content = unsafePerformIO (haskellStubNodesIO filePath content)

-- | IO-aware variant: resolves imported modules to their @.hs@/@.lhs@ files when
-- they exist, so an import target never carries another file's path.
haskellStubNodesIO :: FilePath -> String -> IO [Node]
haskellStubNodesIO filePath content = do
  let imports = parseHaskellImports content
  resolved <- mapM (resolveHaskellModule filePath) imports
  pure (haskellStubNodesWith filePath content resolved)

-- | Pure core, taking the resolution of each parsed import ('Nothing' means the
-- module is external / unresolved).
haskellStubNodesWith :: FilePath -> String -> [Maybe FilePath] -> [Node]
haskellStubNodesWith filePath content resolvedImports =
  let hashPrefix = dirHashPrefix filePath
      modName = parseHaskellModule content
      imports = parseHaskellImports content
      decls = parseHaskellDeclNames content
      -- The first top-level declaration of each name gives the node its
      -- location; names seen only on indented lines keep no range.
      positions = Map.fromListWith (\_new old -> old)
        [ (hdName d, d) | d <- parseHaskellDecls content ]
      resolved = resolvedImports
      modNode = case modName of
        Just mn ->
          let mnText = T.pack mn
          in [ Node
               { nodeId           = canonicalModuleId mnText filePath
               , nodeLabel        = fromText mnText
               , nodeFileType     = CodeFile
        , nodeSourceFile   = fromText (T.pack filePath)
        , nodeSource       = Nothing
               , nodeLineStart    = Just 1
               , nodeCommunityId  = Nothing
               , nodeDegree       = Nothing
               , nodeIsBridge     = Nothing
               , nodeExtra        = Nothing
               , nodeLineEnd      = Nothing
               , nodeKind         = Just (fromText "Module")
               , nodeSignature    = Nothing
               , nodePresentBits  = bitNodeLineStart .|. bitNodeKind
               }
              ]
        Nothing -> []
      impNodes = [ Node
        { nodeId           = canonicalModuleId (T.pack imp) filePath
        , nodeLabel        = fromText (T.pack imp)
        , nodeFileType     = CodeFile
        , nodeSourceFile   = fromText (T.pack (maybe "" id mpath))
        , nodeSource       = Nothing
   , nodeLineStart    = Nothing
   , nodeCommunityId  = Nothing
   , nodeDegree       = Nothing
   , nodeIsBridge     = Nothing
   , nodeExtra        = Nothing
        , nodeLineEnd      = Nothing
        , nodeKind         = Just (fromText (maybe "External" (const "Module") mpath))
        , nodeSignature    = Nothing
        , nodePresentBits  = bitNodeKind
        }
        | (imp, mpath) <- zip imports resolved
        ]
      declNodes = [ Node
        { nodeId           = hashPrefix <> T.pack "_" <> T.pack declName
        , nodeLabel        = fromText (T.pack declName)
        , nodeFileType     = CodeFile
        , nodeSourceFile   = fromText (T.pack filePath)
        , nodeSource       = Nothing
        , nodeLineStart    = hdLineStart <$> pos
        , nodeCommunityId  = Nothing
        , nodeDegree       = Nothing
        , nodeIsBridge     = Nothing
        , nodeExtra        = Nothing
        , nodeLineEnd      = hdLineEnd <$> pos
        , nodeKind         = Just (fromText declKind')
        , nodeSignature    = fromText . T.pack . hdSignature <$> pos
        , nodePresentBits  = bitNodeKind .|. maybe 0 (const locationBits) pos
        }
        | (declName, declKind') <- decls
        , let pos = Map.lookup declName positions
        ]
      locationBits = bitNodeLineStart .|. bitNodeLineEnd .|. bitNodeSignature
  in modNode ++ impNodes ++ declNodes

-- | Build edges from Haskell stub nodes: module→import, module→decl.
-- Uses "_import_" in the node ID to distinguish import targets from declarations.
haskellStubEdges :: FilePath -> [Node] -> [Edge]
haskellStubEdges _filePath nodes =
  let modNodeM = find (\n -> nodeKind n == Just "Module") nodes
  in case modNodeM of
    Just mn ->
      let importNodes = filter (\n -> (nodeKind n == Just "Module" || nodeKind n == Just "External") && nodeId n /= nodeId mn) nodes
          declNodes = filter (\n -> nodeKind n /= Just "Module" && nodeKind n /= Just "External") nodes
          mkEdge rel other =
            Edge
              { edgeId        = EdgeId (nodeId mn <> "->" <> nodeId other <> ":" <> relName rel)
              , edgeSource    = nodeId mn
              , edgeTarget    = nodeId other
              , edgeRelation  = rel
              , edgeConfidence = Confidence 0.7
              , edgeWeight    = 0.7
              , edgeExtra     = Nothing
              }
      in map (mkEdge Imports) importNodes ++ map (mkEdge Contains) declNodes
    Nothing -> []
  where
    relName Imports  = "imports"
    relName Contains = "contains"
    relName r        = T.pack (show r)

{- | Parse the module name from a Haskell source file -}
parseHaskellModule :: String -> Maybe String
parseHaskellModule content =
  case [line | line <- lines content, "module " `isPrefixOf` dropWhile (== ' ') line] of
    (line:_) -> Just $ extractModuleName line
    [] -> Nothing
  where
    extractModuleName line =
      let afterModule = dropWhile (== ' ') $ drop 7 line
          name = takeWhile (\c -> isAlphaNum c || c `elem` ("._" :: String)) afterModule
      in if null name then "Main" else name

-- | Parse import declarations from a Haskell source file
parseHaskellImports :: String -> [String]
parseHaskellImports content =
  [ extractImportName line
  | line <- lines content
  , "import " `isPrefixOf` dropWhile (== ' ') line
  ]

-- | Extract import name from a line
extractImportName :: String -> String
extractImportName line =
  let trimmed = dropWhile (== ' ') line
      afterImport = dropWhile (== ' ') $ drop 7 trimmed
      isQualified = "qualified " `isPrefixOf` afterImport
      afterQual = if isQualified then dropWhile (== ' ') $ drop 9 afterImport else afterImport
      name = takeWhile (\c -> isAlphaNum c || c `elem` ("._" :: String)) afterQual
  in if null name then "Unknown" else name

-- | Version of the Haskell declaration output, mixed into the extraction
-- fingerprint so cached extractions made before a change are not reused.
-- 2: declaration nodes carry line range and signature (function-source-access).
-- 3: @calls@ edges and pending call records (haskell-call-edges).
haskellDeclsVersion :: String
haskellDeclsVersion = "3"

-- | Names and kinds of the declaration lines of a Haskell source file, one
-- pair per matching line (a name may repeat). This list decides the node ids
-- and is kept as it was before declarations carried positions.
parseHaskellDeclNames :: String -> [(String, T.Text)]
parseHaskellDeclNames content =
  [ (name, declKind line)
  | line <- lines content
  , isTopLevelDecl line
  , Just name <- [extractDeclName line]
  ]

-- | A top-level declaration with its location: 1-based first and last line,
-- and its signature (the type signature when one precedes the definition,
-- otherwise the first definition line), at most 200 characters.
data HaskellDecl = HaskellDecl
  { hdName      :: String
  , hdKind      :: T.Text
  , hdLineStart :: Int
  , hdLineEnd   :: Int
  , hdSignature :: String
  } deriving (Eq, Show)

-- | Top-level (column 0) declarations of a Haskell source file, in file order.
--
-- A type signature and the clauses of the same name that follow it form one
-- declaration. A declaration ends at its last non-blank, non-comment line
-- before the next top-level item, so a comment or pragma that documents the
-- next declaration never extends the previous one. Declarations inside block
-- comments are not reported.
parseHaskellDecls :: String -> [HaskellDecl]
parseHaskellDecls = map fst . parseHaskellDeclsWithBody

-- | 'parseHaskellDecls' with each declaration's body: its code lines after
-- the type signature head (haskell-call-edges D1), comment, pragma, CPP and
-- blank lines dropped. A declaration without a type signature has all its
-- code lines as body; a type signature without a clause has none.
parseHaskellDeclsWithBody :: String -> [(HaskellDecl, [String])]
parseHaskellDeclsWithBody content = map finish (groupItems items)
  where
    classified = classifyLines (map stripCR (lines content))
    lineCount = length classified
    byLine = IM.fromList (zip [1 ..] classified)
    lineAt i = IM.findWithDefault LBlank i byLine
    items = [ (n, it) | (n, LCode0 l) <- IM.toList byLine, Just it <- [topItem l] ]

    -- A group is a declaration's clause lines; the item after it bounds it.
    finish (name, kind, clauseLines, next) =
      let start = minimum clauseLines
          limit = maybe lineCount (subtract 1) next
          end = lastContentLine start limit
          nextClause = listToMaybe (filter (> start) clauseLines)
          headLast = maybe end (subtract 1) nextClause
          (isSig, sig) = signatureOf start headLast kind
          bodyStart
            | isSig     = maybe (end + 1) id nextClause
            | otherwise = start
          body = [ lineText c | i <- [bodyStart .. end], let c = lineAt i, isContent c ]
      in ( HaskellDecl
             { hdName      = name
             , hdKind      = kind
             , hdLineStart = start
             , hdLineEnd   = end
             , hdSignature = take 200 sig
             }
         , body )

    groupItems :: [(Int, TopItem)] -> [(String, T.Text, [Int], Maybe Int)]
    groupItems [] = []
    groupItems ((_, Boundary) : rest) = groupItems rest
    groupItems ((n, Decl name kind) : rest) =
      let (same, others) = span (sameDecl name kind . snd) rest
          next = fst <$> listToMaybe others
      in (name, kind, n : map fst same, next) : groupItems others

    -- A type signature and the clauses that follow it share one name.
    sameDecl name kind (Decl name' kind') =
      kind == "Function" && kind' == "Function" && name == name'
    sameDecl _ _ Boundary = False

    lastContentLine start limit =
      case [ i | i <- [limit, limit - 1 .. start], isContent (lineAt i) ] of
        (i : _) -> i
        []      -> start

    signatureOf start headLast kind =
      let headLines = [ lineText (lineAt i) | i <- [start .. headLast], isContent (lineAt i) ]
          joined = unwords (concatMap words headLines)
          isSig = kind == "Function" && "::" `isInfixOf` takeWhile (/= '=') joined
      in (isSig, if isSig then joined else trim (lineText (lineAt start)))

-- | One column-0 item: a named declaration line, or another top-level line
-- (import, operator definition, standalone deriving, …) that only ends the
-- declaration before it.
data TopItem = Decl String T.Text | Boundary

topItem :: String -> Maybe TopItem
topItem line
  | any (`isPrefixOf` line) continuations = Nothing
  | "module " `isPrefixOf` line || "import " `isPrefixOf` line = Just Boundary
  | "deriving" `isPrefixOf` line = Just Boundary
  | otherwise = case line of
      (c : _) | isAlpha c || c == '(' ->
        Just (maybe Boundary (\n -> Decl n (declKind line)) (extractDeclName line))
      _ -> Just Boundary
  where
    continuations = ["where", "then", "else", "in "]

-- | A source line, classified for declaration ranges.
data LineClass
  = LBlank
  | LComment String   -- ^ line comment, block comment or pragma
  | LCpp String       -- ^ preprocessor directive
  | LCode0 String     -- ^ code starting at column 0
  | LIndented String  -- ^ indented code

isContent :: LineClass -> Bool
isContent (LCode0 _)    = True
isContent (LIndented _) = True
isContent _             = False

lineText :: LineClass -> String
lineText c = case c of
  LBlank      -> ""
  LComment s  -> s
  LCpp s      -> s
  LCode0 s    -> s
  LIndented s -> s

-- | Classify each line, following the nesting of block comments.
classifyLines :: [String] -> [LineClass]
classifyLines = go 0
  where
    go :: Int -> [String] -> [LineClass]
    go _ [] = []
    go depth (l : ls) =
      let trimmed = dropWhile isSpace l
          depth'
            | depth == 0 && isLineComment trimmed = 0
            | otherwise = max 0 (depth + countSub "{-" l - countSub "-}" l)
          cls
            | depth > 0                     = LComment l
            | all isSpace l                 = LBlank
            | "{-" `isPrefixOf` trimmed     = LComment l
            | isLineComment trimmed         = LComment l
            | "#" `isPrefixOf` l            = LCpp l
            | startsWithSpace l             = LIndented l
            | otherwise                     = LCode0 l
      in cls : go depth' ls

    startsWithSpace (c : _) = isSpace c
    startsWithSpace []      = False

    -- "--" followed by more dashes, then anything but a symbol: "-->" is an
    -- operator, not a comment.
    isLineComment s =
      let (dashes, rest) = span (== '-') s
      in length dashes >= 2 && case rest of
           (c : _) -> c `notElem` ("!#$%&*+./<=>?@\\^|~:" :: String)
           []      -> True

countSub :: String -> String -> Int
countSub pat = go
  where
    go [] = 0
    go s@(_ : rest)
      | pat `isPrefixOf` s = 1 + go (drop (length pat) s)
      | otherwise          = go rest

stripCR :: String -> String
stripCR s = case reverse s of
  ('\r' : r) -> reverse r
  _          -> s

trim :: String -> String
trim = dropWhileEnd isSpace . dropWhile isSpace
-- | Check if a line is a top-level declaration.
-- Only column-0 lines beginning with a letter or '(' are considered.
-- This excludes indented continuations, guards ('|'), braces, string literals,
-- comments, pragmas, and control keywords.
isTopLevelDecl :: String -> Bool
isTopLevelDecl line =
  case dropWhile (== ' ') line of
    [] -> False
    trimmed@(c:_) ->
      (isAlpha c || c == '(')
      && not ("module " `isPrefixOf` trimmed)
      && not ("import " `isPrefixOf` trimmed)
      && not ("where" `isPrefixOf` trimmed)
      && not ("deriving" `isPrefixOf` trimmed)
      && not ("else" `isPrefixOf` trimmed)
      && not ("then" `isPrefixOf` trimmed)
      && not ("in " `isPrefixOf` trimmed)
      && not ("do" == trimmed)
      && not ("let" `isPrefixOf` trimmed)
      && not ("=" == dropWhile (/= '=') trimmed)

-- | Extract declaration name from a line. Returns 'Nothing' when the line
-- does not start with a recognizable declaration form.
extractDeclName :: String -> Maybe String
extractDeclName line =
  let trimmed = dropWhile (== ' ') line
      (_prefixLen, rest) = case trimmed of
        s | "data family " `isPrefixOf` s -> (12 :: Int, drop 12 s)
          | "type family " `isPrefixOf` s -> (12, drop 12 s)
          | "newtype " `isPrefixOf` s -> (8, drop 8 s)
          | "data " `isPrefixOf` s -> (5, drop 5 s)
          | "type " `isPrefixOf` s -> (5, drop 5 s)
          | "class " `isPrefixOf` s -> (6, drop 6 s)
          | "instance " `isPrefixOf` s -> (9, drop 9 s)
          | otherwise -> (0, s)
      nameRest = dropWhile (== ' ') rest
      name = takeWhile (\c -> isAlphaNum c || c `elem` ("'_" :: String)) nameRest
  in if null name then Nothing else Just name

-- | Classify a declaration line into a node kind.
-- All identifier declarations that are not data/newtype/type/class/instance
-- are treated as functions (bindings or type signatures).
declKind :: String -> T.Text
declKind line
  | "data family " `isPrefixOf` trimmed = "Type"
  | "type family " `isPrefixOf` trimmed = "Type"
  | "data " `isPrefixOf` trimmed = "Type"
  | "newtype " `isPrefixOf` trimmed = "Type"
  | "type " `isPrefixOf` trimmed = "Type"
  | "class " `isPrefixOf` trimmed = "Class"
  | "instance " `isPrefixOf` trimmed = "Instance"
  | otherwise = "Function"
  where trimmed = dropWhile (== ' ') line

resolveHaskellModule :: FilePath -> String -> IO (Maybe FilePath)
resolveHaskellModule importer modName = do
  let modRelHs  = dotToPath modName ++ ".hs"
      modRelLhs = dotToPath modName ++ ".lhs"
      dir = takeDirectory importer
      safeDir = if null dir then "." else dir
      ancestorBases = nub (safeDir : ancestors safeDir)
      ancestorCands = [ base </> rel | base <- ancestorBases, rel <- [modRelHs, modRelLhs] ]
  direct <- firstExistingIO ancestorCands
  case direct of
    Just p -> pure (Just p)
    Nothing -> do
      root <- projectRootFor (if null importer then "." else importer)
      srcDirs <- sourceDirsFromManifest root
      let manCands = [ d </> rel | d <- srcDirs, rel <- [modRelHs, modRelLhs] ]
      direct2 <- firstExistingIO manCands
      case direct2 of
        Just p -> pure (Just p)
        Nothing -> do
          files <- getFileList root
          let matches = [ f | f <- files
                            , let m = toModuleName (makeRelative root f)
                            , m == modName || ("." ++ modName) `isSuffixOf` m ]
          pure (listToMaybe matches)

resolveHaskellImport :: FilePath -> String -> IO (Maybe FilePath)
resolveHaskellImport = resolveHaskellModule

resolveHaskellImportPath :: FilePath -> String -> IO (Maybe FilePath)
resolveHaskellImportPath = resolveHaskellModule

projectRootFor :: FilePath -> IO FilePath
projectRootFor importer = do
  let start = takeDirectory importer
      s = if null start then "." else start
  mman <- findManifestDir s
  case mman of
    Just r -> pure r
    Nothing -> do
      mgit <- findGitRoot s
      case mgit of
        Just r -> pure r
        Nothing -> pure "."

findManifestDir :: FilePath -> IO (Maybe FilePath)
findManifestDir start = go (ancestors (if null start then "." else start))
  where
    go [] = pure Nothing
    go (d:ds) = do
      here <- manifestHere d
      if here then pure (Just d) else go ds

manifestHere :: FilePath -> IO Bool
manifestHere d = do
  r <- tryIO (listDirectory d)
  case r of
    Left _ -> pure False
    Right es -> pure (any (".cabal" `isSuffixOf`) es
                    || elem "package.yaml" es
                    || elem "package.yml" es
                    || elem "hpack.yaml" es)

findGitRoot :: FilePath -> IO (Maybe FilePath)
findGitRoot start = go (ancestors (if null start then "." else start))
  where
    go [] = pure Nothing
    go (d:ds) = do
      gd <- doesDirectoryExist (d </> ".git")
      gf <- doesFileExist (d </> ".git")
      if gd || gf then pure (Just d) else go ds

sourceDirsFromManifest :: FilePath -> IO [FilePath]
sourceDirsFromManifest root = do
  r <- tryIO (listDirectory root)
  case r of
    Left _ -> pure [root]
    Right es -> do
      let manifests = [ root </> e | e <- es
                      , ".cabal" `isSuffixOf` e
                      || elem e ["package.yaml", "package.yml", "hpack.yaml"] ]
      texts <- mapM (fmap (either (const "") id) . tryIO . readFile) manifests
      let dirs = nub (concatMap parseSourceDirs (map T.pack texts))
          absDirs = [ if isAbsolute p then p else root </> p | p <- dirs ]
      pure (root : absDirs)

parseSourceDirs :: T.Text -> [String]
parseSourceDirs src = concatMap tokens (collectFields (T.lines src))

collectFields :: [T.Text] -> [T.Text]
collectFields [] = []
collectFields (l:rest) =
  let s = T.stripStart l
      keysT = map T.pack ["hs-source-dirs", "source-dirs"]
      matches = any (\k -> T.isPrefixOf (k `T.append` ":") s) keysT
  in if matches
       then let after = T.strip (snd (T.breakOn ":" l))
                more = takeWhile (\x -> not (T.null (T.strip x)) && T.isPrefixOf " " x) rest
                val = if T.null after then T.unlines more else after
            in val : collectFields (drop (length more) rest)
       else collectFields rest

tokens :: T.Text -> [String]
tokens t = [ T.unpack (T.strip (T.replace "," "" x))
           | x <- T.words (T.replace "," " " t)
           , not (T.null (T.strip x)) ]

getFileList :: FilePath -> IO [FilePath]
getFileList root = do
  cached <- tryTakeCache root
  case cached of
    Just xs -> pure xs
    Nothing -> do
      xs <- walkFiles root 10
      putCache root xs
      pure xs

tryTakeCache :: FilePath -> IO (Maybe [FilePath])
tryTakeCache root = withMVar fileIndexCacheVar (pure . Map.lookup root)

putCache :: FilePath -> [FilePath] -> IO ()
putCache root xs = modifyMVar_ fileIndexCacheVar (pure . Map.insert root xs)

walkFiles :: FilePath -> Int -> IO [FilePath]
walkFiles root depth
  | depth < 0 = pure []
  | otherwise = do
      r <- tryIO (listDirectory root)
      case r of
        Left _ -> pure []
        Right es -> do
          let full = [ root </> e | e <- es, not (skipName e) ]
          files <- filterM doesFileExist full
          let hsFiles = [ f | f <- files, takeExtension f `elem` [".hs", ".lhs"] ]
          dirs <- filterM doesDirectoryExist full
          sub <- concat <$> mapM (\d -> walkFiles d (depth - 1)) dirs
          pure (sort (hsFiles ++ sub))

skipName :: FilePath -> Bool
skipName n =
  elem n [".git", "dist", "dist-newstyle", "node_modules", ".stack-work", "target"]
  || (not (null n) && take 1 n == ".")

firstExistingIO :: [FilePath] -> IO (Maybe FilePath)
firstExistingIO xs = fmap listToMaybe (filterM doesFileExist xs)

dotToPath :: String -> String
dotToPath = map (\c -> if c == '.' then '/' else c)

toModuleName :: FilePath -> String
toModuleName p = map (\c -> if c == '/' || c == '\\' then '.' else c) (dropExtension p)

ancestors :: FilePath -> [FilePath]
ancestors d =
  let p = takeDirectory d
  in if p == d || null d then [d] else d : ancestors p

tryIO :: IO a -> IO (Either SomeException a)
tryIO = try

isAbsolute :: FilePath -> Bool
isAbsolute p = case p of
  (x:_) -> x == '/'
  _     -> False

{-# NOINLINE fileIndexCacheVar #-}
fileIndexCacheVar :: MVar (Map.Map FilePath [FilePath])
fileIndexCacheVar = unsafePerformIO (newMVar Map.empty)

-- ───────────────────────────────────────────────
-- Call edges (haskell-call-edges)
-- ───────────────────────────────────────────────

-- | A lower-case identifier of a declaration body, with its module qualifier
-- (@T.pack@ is @BodyToken (Just "T") "pack"@).
data BodyToken = BodyToken
  { btQualifier :: Maybe String
  , btName      :: String
  } deriving (Eq, Ord, Show)

-- | One lexeme of a line of Haskell code. Comments, string and character
-- literals and numbers produce none.
data Lexeme
  = LxVar (Maybe String) String  -- ^ variable identifier, optionally qualified
  | LxCon String                 -- ^ constructor, type, class or module name (dotted)
  | LxSym String                 -- ^ operator
  | LxPunct Char                 -- ^ @( ) , ; [ ] { }@ and backquote
  deriving (Eq, Show)

-- | Lex one line of code (D1). A line comment ends the line; a block comment
-- left open runs to its end (the lines after it are already classified as
-- comment lines); a string literal left open (a string gap) does too.
lexLine :: String -> [Lexeme]
lexLine = go
  where
    go [] = []
    go s@(c : rest)
      | "{-" `isPrefixOf` s = go (skipBlock (0 :: Int) s)
      | c == '"'            = go (skipString rest)
      | c == '\''           = go (skipQuote rest)
      | isDigit c           = go (skipNumber rest)
      | isIdStart c         = let (lx, after) = identifier s in maybe id (:) lx (go after)
      | isSymbolChar c      =
          let (op, after) = span isSymbolChar s
          in if length op >= 2 && all (== '-') op then [] else LxSym op : go after
      | c `elem` ("(),;[]{}`" :: String) = LxPunct c : go rest
      | otherwise           = go rest

    skipBlock _ [] = []
    skipBlock d s@(_ : r)
      | "{-" `isPrefixOf` s = skipBlock (d + 1) (drop 2 s)
      | "-}" `isPrefixOf` s = if d <= 1 then drop 2 s else skipBlock (d - 1) (drop 2 s)
      | otherwise           = skipBlock d r

    skipString ('\\' : _ : r) = skipString r
    skipString ('"' : r)      = r
    skipString (_ : r)        = skipString r
    skipString []             = []

    -- A character literal, or a Template Haskell / promotion quote, which is
    -- dropped on its own.
    skipQuote ('\\' : r) = drop 1 (dropWhile (/= '\'') (drop 1 r))
    skipQuote (_ : '\'' : r) = r
    skipQuote r = r

    skipNumber s = case s of
      ('.' : d : r) | isDigit d -> skipNumber r
      (x : r) | isAlphaNum x || x == '_' -> skipNumber r
      _ -> s

    identifier s =
      let (seg, r) = span isIdChar s
      in case seg of
           (h : _) | isUpper h -> qualified [seg] r
           _ -> (Just (LxVar Nothing seg), r)

    -- After an upper-case segment: another segment behind a dot continues
    -- the qualified name; a lower-case one ends it as a variable.
    qualified quals r = case r of
      ('.' : r'@(c : _)) | isIdStart c ->
        let (seg, r'') = span isIdChar r'
        in case seg of
             (h : _) | isUpper h -> qualified (quals ++ [seg]) r''
             _ -> (Just (LxVar (Just (intercalate "." quals)) seg), r'')
      _ -> (Just (LxCon (intercalate "." quals)), r)

isIdStart, isIdChar, isSymbolChar :: Char -> Bool
isIdStart c = isAlpha c || c == '_'
isIdChar c = isAlphaNum c || c == '_' || c == '\''
isSymbolChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

-- | Lower-case identifiers of a body, keywords and @_@ excluded (D1, D2).
bodyTokens :: [String] -> [BodyToken]
bodyTokens ls =
  [ BodyToken q n
  | LxVar q n <- concatMap lexLine ls
  , n /= "_"
  , q /= Nothing || n `notElem` reservedWords ]

reservedWords :: [String]
reservedWords =
  [ "case", "class", "data", "default", "deriving", "do", "else", "foreign"
  , "if", "import", "in", "infix", "infixl", "infixr", "instance", "let"
  , "mdo", "module", "newtype", "of", "proc", "rec", "then", "type", "where" ]

-- | Top-level declarations of a file with the identifier tokens of their
-- bodies (D1).
parseHaskellDeclBodies :: String -> [(HaskellDecl, [BodyToken])]
parseHaskellDeclBodies content =
  [ (d, bodyTokens body) | (d, body) <- parseHaskellDeclsWithBody content ]

-- | One import declaration (D4).
data HaskellImport = HaskellImport
  { hiModule    :: String
  , hiQualified :: Bool
  , hiAlias     :: Maybe String
  , hiList      :: Maybe [String]  -- ^ names of an import list, when present
  , hiHiding    :: [String]        -- ^ names of a @hiding@ list
  } deriving (Eq, Show)

-- | Import declarations of a source file, with their qualification, alias
-- and import or hiding list. An import list may span the indented lines
-- after its @import@ line. 'parseHaskellImports' stays the module-name list
-- the import edges use.
parseHaskellImportDecls :: String -> [HaskellImport]
parseHaskellImportDecls content = go (classifyLines (map stripCR (lines content)))
  where
    go [] = []
    go (LCode0 l : rest)
      | "import " `isPrefixOf` l =
          let (cont, rest') = span continuation rest
              lexemes = concatMap lexLine (l : [ s | LIndented s <- cont ])
          in maybe id (:) (importDecl lexemes) (go rest')
    go (_ : rest) = go rest

    continuation c = case c of
      LCode0 _ -> False
      _        -> True

importDecl :: [Lexeme] -> Maybe HaskellImport
importDecl lexemes = case lexemes of
  (LxVar Nothing "import" : rest) -> header False rest
  _ -> Nothing
  where
    header q (LxVar Nothing w : rest)
      | w == "qualified"          = header True rest
      | w == "safe"               = header q rest
    header q (LxCon m : rest) = Just (afterModule (HaskellImport m q Nothing Nothing []) rest)
    header _ _ = Nothing

    afterModule hi (LxVar Nothing "qualified" : rest) = afterModule hi { hiQualified = True } rest
    afterModule hi (LxVar Nothing "as" : LxCon a : rest) = afterModule hi { hiAlias = Just a } rest
    afterModule hi (LxVar Nothing "hiding" : rest@(LxPunct '(' : _)) =
      afterModule hi { hiHiding = listNames rest } (dropList rest)
    afterModule hi rest@(LxPunct '(' : _) =
      afterModule hi { hiList = Just (listNames rest) } (dropList rest)
    afterModule hi _ = hi

    -- Every lower-case name of a parenthesised list, at any depth: a class
    -- method or a record field listed under its type is importable too.
    listNames ls = [ n | LxVar Nothing n <- takeList ls ]
    takeList = fst . splitList
    dropList = snd . splitList
    splitList = spanDepth (0 :: Int) []
    spanDepth _ acc [] = (reverse acc, [])
    spanDepth d acc (x : xs) = case x of
      LxPunct '(' -> spanDepth (d + 1) (x : acc) xs
      LxPunct ')' | d <= 1    -> (reverse (x : acc), xs)
                  | otherwise -> spanDepth (d - 1) (x : acc) xs
      _ -> spanDepth d (x : acc) xs

-- | The call edges a file gives on its own, and its pending call records
-- (D2–D4). Same-file: an edge from each ranged function declaration to each
-- other ranged function of the file its body names unqualified. Other
-- names: one record per (caller, name, qualifier) whose candidate modules
-- are the imports that may bring the name into scope, restricted to the
-- imports resolved to a file ('Nothing' in the resolution list is external);
-- the build stage decides. The resolution list is aligned with
-- 'parseHaskellImports'.
haskellCallsWith :: FilePath -> String -> [Maybe FilePath] -> ([Edge], [PendingCall])
haskellCallsWith filePath content resolvedImports =
  let hashPrefix = dirHashPrefix filePath
      idOf name = hashPrefix <> T.pack "_" <> T.pack name
      -- Names that get a node: a caller or callee must have one.
      nodeNames = Set.fromList (map fst (parseHaskellDeclNames content))
      fnBodies = Map.fromListWith Set.union
        [ (hdName d, Set.fromList toks)
        | (d, toks) <- parseHaskellDeclBodies content
        , hdKind d == T.pack "Function"
        , hdName d `Set.member` nodeNames ]
      localFns = Map.keysSet fnBodies
      inCorpus = Set.fromList [ m | (m, Just _) <- zip (parseHaskellImports content) resolvedImports ]
      imports = [ i | i <- parseHaskellImportDecls content, hiModule i `Set.member` inCorpus ]
      visible name i = maybe True (name `elem`) (hiList i) && name `notElem` hiHiding i
      candidates (BodyToken Nothing name) =
        nub [ hiModule i | i <- imports, not (hiQualified i), visible name i ]
      candidates (BodyToken (Just q) name) =
        nub [ hiModule i | i <- imports, maybe (hiModule i == q) (== q) (hiAlias i), visible name i ]
      sameFile =
        [ callEdgeTo (idOf caller) (idOf callee)
        | (caller, toks) <- Map.toList fnBodies
        , BodyToken Nothing callee <- Set.toList toks
        , callee /= caller, callee `Set.member` localFns ]
      pending =
        [ PendingCall (idOf caller) firstMod (T.pack (btName tok)) mods Nothing ScopeCandidates
        | (caller, toks) <- Map.toList fnBodies
        , tok <- Set.toList toks
        , btQualifier tok /= Nothing || not (btName tok `Set.member` localFns)
        , let mods = map (\m -> canonicalModuleId (T.pack m) filePath) (candidates tok)
        , firstMod : _ <- [mods] ]
  in (nubOrdEdges sameFile, Set.toList (Set.fromList pending))
  where
    nubOrdEdges es = Map.elems (Map.fromList [ (edgeId e, e) | e <- es ])

-- | A @calls@ edge inferred from a name, with the id scheme of tree-sitter
-- call edges (D5).
callEdgeTo :: NodeId -> NodeId -> Edge
callEdgeTo src tgt = Edge
  { edgeId         = EdgeId (src <> T.pack "->call:" <> tgt)
  , edgeSource     = src
  , edgeTarget     = tgt
  , edgeRelation   = Calls
  , edgeConfidence = Confidence inferredCallConfidence
  , edgeWeight     = inferredCallConfidence
  , edgeExtra      = Nothing
  }
