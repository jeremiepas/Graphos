{-# LANGUAGE OverloadedStrings #-}
-- | COBOL source reading without a parser (cobol-language-support, design D1
-- "Lexical extraction" and D2): the source-format choice, a lexical scanner
-- for @COPY@, @CALL "…"@, @SET … TO ENTRY "…"@ and @END PROGRAM@ sites, the
-- @PROGRAM-ID@ / @FUNCTION-ID@ definitions and procedure-division labels, and
-- the program spans rebuilt from @END PROGRAM@ markers. Pure: the extract stage
-- hands in file text.
--
-- Line numbers are 1-based throughout.
module Graphos.Domain.Cobol
  ( -- * Source format
    CobolFormat(..)
  , FormatSetting(..)
  , parseFormatSetting
  , formatEvidence
  , corpusMajority
  , chooseFormat
    -- * Lexical sites
  , SiteKind(..)
  , CobolSite(..)
  , cobolSites
    -- * Definitions
  , LabelKind(..)
  , ProcedureLabel(..)
  , CobolDefinitions(..)
  , cobolDefinitions
    -- * Program spans
  , ProgramStart(..)
  , ProgramSpan(..)
  , programSpans
  , innermostSpan
    -- * COPY resolution
  , CopyIndex
  , copyIndex
  , CopyResolution(..)
  , resolveCopy
  , isCobolPath
  , normaliseCobolExtension
  ) where

import Data.Char (isAlphaNum, isDigit, isSpace, toLower, toUpper)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T
import System.FilePath (splitDirectories, takeBaseName, takeDirectory, takeExtension, takeFileName)

-- ───────────────────────────────────────────────
-- Source format
-- ───────────────────────────────────────────────

-- | The two source formats Graphos parses.
data CobolFormat = CobolFixed | CobolFree
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | The @source_format@ key of an extractor entry.
data FormatSetting = FormatAuto | FormatFixed | FormatFree
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | Parse a @source_format@ value: @auto@, @fixed@ or @free@, case-insensitive.
parseFormatSetting :: Text -> Either Text FormatSetting
parseFormatSetting t = case T.toLower (T.strip t) of
  "auto"  -> Right FormatAuto
  "fixed" -> Right FormatFixed
  "free"  -> Right FormatFree
  other   -> Left ("source_format must be auto, fixed or free, not " <> other)

-- | Rules 2 and 3 of the spec: a @>>SOURCE [FORMAT] [IS] FREE|FIXED@ directive
-- among the first 50 non-blank lines decides; otherwise a line among them with
-- a character in columns 1–6 that is neither a digit nor a space means free,
-- and lines with only digits and spaces there, one of them a digit (sequence
-- numbers), mean fixed. 'Nothing' when no rule decides (for example a
-- copybook indented with spaces only).
formatEvidence :: Text -> Maybe CobolFormat
formatEvidence src =
  case mapMaybe directive firstLines of
    (f : _) -> Just f
    []      | any freeEvidence firstLines -> Just CobolFree
            | any (T.any isDigit . T.take 6) firstLines -> Just CobolFixed
            | otherwise                   -> Nothing
  where
    firstLines = take 50 (filter (not . T.all isSpace) (T.lines src))
    directive line =
      case map T.toUpper (T.words (T.strip line)) of
        (w : rest) | w `elem` [">>SOURCE", ">>"] -> formatWord (dropNoise (if w == ">>" then drop 1 rest else rest))
        _ -> Nothing
    dropNoise = filter (`notElem` ["FORMAT", "IS", "SOURCE"])
    formatWord (x : _) | x == "FREE"  = Just CobolFree
                       | x == "FIXED" = Just CobolFixed
    formatWord _ = Nothing
    freeEvidence line = T.any (\c -> not (isDigit c) && c /= ' ') (T.take 6 line)

-- | Rule 4: the format most of the decided files of the corpus have.
-- 'Nothing' when no file is decided or the two counts tie.
corpusMajority :: [Maybe CobolFormat] -> Maybe CobolFormat
corpusMajority decided =
  let free  = length (filter (== Just CobolFree) decided)
      fixed = length (filter (== Just CobolFixed) decided)
  in if free > fixed then Just CobolFree
     else if fixed > free then Just CobolFixed
     else Nothing

-- | The format of one file: the setting (rule 1), the file's own evidence
-- (rules 2–3), the corpus majority (rule 4), then fixed (rule 5).
chooseFormat :: FormatSetting -> Maybe CobolFormat -> Text -> CobolFormat
chooseFormat FormatFixed _ _ = CobolFixed
chooseFormat FormatFree  _ _ = CobolFree
chooseFormat FormatAuto majority src =
  case formatEvidence src of
    Just f  -> f
    Nothing -> maybe CobolFixed id majority

-- ───────────────────────────────────────────────
-- Lexical sites
-- ───────────────────────────────────────────────

-- | What a site is.
data SiteKind
  = SiteCopy        -- ^ @COPY name@ / @COPY "name"@
  | SiteCall        -- ^ @CALL "literal"@
  | SiteEntry       -- ^ @SET … TO ENTRY "literal"@
  | SiteEndProgram  -- ^ @END PROGRAM name@ / @END FUNCTION name@
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | One site: its kind, the name or literal it carries, and its line.
data CobolSite = CobolSite
  { csKind :: !SiteKind
  , csName :: !Text
  , csLine :: !Int
  } deriving (Eq, Show)

-- | A token of the code area: a word or a string literal, with its line.
-- 'TPeriod' is a period that ends a sentence (followed by a space or the end
-- of the line), 'TDot' any other period.
data Token = TWord !Text !Int | TString !Text !Int | TPeriod !Int | TDot !Int | TOther !Int
  deriving (Eq, Show)

-- | The sites of a file, in source order. Comments (@*>@, fixed-format
-- indicator lines), compiler-directive lines (@>>@), the fixed-format sequence
-- area and the text past column 72 are skipped, and a keyword inside a string
-- literal is not a keyword. @CALL identifier@ (a dynamic call) is not a site.
cobolSites :: CobolFormat -> Text -> [CobolSite]
cobolSites fmt src = go (concat [ toks | (_, _, toks) <- codeLines fmt src ])
  where
    go toks = case toks of
      (TWord k ln : TWord n _ : rest)
        | kw k == "COPY" -> CobolSite SiteCopy n ln : go rest
      (TWord k ln : TString s _ : rest)
        | kw k == "COPY" -> CobolSite SiteCopy s ln : go rest
        | kw k == "CALL" -> CobolSite SiteCall s ln : go rest
      (TWord t _ : TWord e ln : TString s _ : rest)
        | kw t == "TO" && kw e == "ENTRY" -> CobolSite SiteEntry s ln : go rest
      (TWord e ln : TWord p _ : TWord n _ : rest)
        | kw e == "END" && kw p `elem` ["PROGRAM", "FUNCTION"] -> CobolSite SiteEndProgram n ln : go rest
      (_ : rest) -> go rest
      [] -> []
    kw = T.map toUpper

-- | The code area of every line: its number, the indentation of the code
-- area, and its tokens. In fixed format, comment-indicator lines (@*@, @/@)
-- and debugging lines (@D@, @d@) are empty, the sequence area and the text
-- past column 72 are dropped, and a continuation line (@-@ in column 7) is
-- joined to the code line before it: that line carries the joined text and
-- the continuation line is empty.
codeLines :: CobolFormat -> Text -> [(Int, Int, [Token])]
codeLines fmt src = [ (n, indent area, tokenize (n, area)) | (n, area) <- areas ]
  where
    numbered = zip [1 ..] (T.lines src)
    areas = case fmt of
      CobolFree  -> numbered
      CobolFixed -> joinContinuations [ (n, indicator line, T.take 65 (T.drop 7 line)) | (n, line) <- numbered ]
    indicator line = if T.length line >= 7 then T.index line 6 else ' '
    indent = T.length . T.takeWhile (== ' ')

-- | Fixed format: join each continuation line (@-@ in column 7) to the last
-- code line before it (comment and blank lines in between are skipped). A
-- continued literal goes on after the opening quote of the continuation
-- line; a continued word goes on at the first non-blank character. Comment
-- and debugging lines become empty; one line per input line, in order.
joinContinuations :: [(Int, Char, Text)] -> [(Int, Text)]
joinContinuations = sortOn fst . finish . foldl' step (Nothing, [])
  where
    -- state: (the open code line, the lines already final)
    step (open, done) (n, ind, area)
      | ind `elem` ("*/Dd" :: String) = (open, (n, "") : done)
      | ind == '-' = case open of
          Just (m, prev) -> (Just (m, continue prev area), (n, "") : done)
          Nothing        -> (Nothing, (n, area) : done)
      | T.all isSpace area = (open, (n, area) : done)
      | otherwise = (Just (n, area), maybe done (: done) open)
    finish (open, done) = maybe done (: done) open
    continue prev area
      | openLiteral prev = case T.uncons (T.stripStart area) of
          Just (q, rest) | q == '"' || q == '\'' -> prev <> rest
          _ -> prev <> T.stripStart area
      | otherwise = T.stripEnd prev <> T.stripStart area

-- | Whether a line of code area ends inside a string literal (outside a
-- @*>@ comment).
openLiteral :: Text -> Bool
openLiteral = go Nothing . T.unpack
  where
    go q s = case (q, s) of
      (Nothing, '*' : '>' : _) -> False
      (Nothing, c : cs) | c == '"' || c == '\'' -> go (Just c) cs
      (Nothing, _ : cs) -> go Nothing cs
      (Just c, d : cs) | c == d -> go Nothing cs
      (Just _, _ : cs) -> go q cs
      (_, []) -> q /= Nothing

-- | Tokens of one line of code area: words, string literals and other
-- characters, cut at a @*>@ comment outside a literal. A line whose first
-- token starts with @>>@ is a directive and yields nothing.
tokenize :: (Int, Text) -> [Token]
tokenize (ln, line)
  | ">>" `T.isPrefixOf` T.stripStart line = []
  | otherwise = scan (T.unpack line)
  where
    scan [] = []
    scan ('*' : '>' : _) = []
    scan s@(c : cs)
      | c == '"' || c == '\'' =
          let (body, rest) = break (== c) cs
          in case rest of
               -- an unterminated literal (cut by a continuation the format
               -- does not join) names nothing
               [] -> [TOther ln]
               _  -> TString (T.pack body) ln : scan (drop 1 rest)
      | isWordChar c =
          let (w, rest) = span isWordChar s
          in TWord (T.pack w) ln : scan rest
      | isSpace c || c == ',' || c == ';' = scan cs
      | c == '.' && all isSpace (take 1 cs) = TPeriod ln : scan cs
      | c == '.' = TDot ln : scan cs
      | otherwise = TOther ln : scan cs
    -- A COBOL word: letters, digits, hyphens and underscores. A period ends a
    -- sentence and is never part of a word.
    isWordChar ch = isAlphaNum ch || ch == '-' || ch == '_'

-- ───────────────────────────────────────────────
-- Definitions
-- ───────────────────────────────────────────────

-- | A label of the procedure division.
data LabelKind = LabelSection | LabelParagraph
  deriving (Eq, Ord, Show, Enum, Bounded)

-- | A section or paragraph header: its kind, name and line.
data ProcedureLabel = ProcedureLabel
  { plKind :: !LabelKind
  , plName :: !Text
  , plLine :: !Int
  } deriving (Eq, Show)

-- | What a file defines: programs (@PROGRAM-ID. name@), functions
-- (@FUNCTION-ID. name@), and the section and paragraph headers of each
-- procedure division, in source order.
data CobolDefinitions = CobolDefinitions
  { cdPrograms  :: ![ProgramStart]
  , cdFunctions :: ![ProgramStart]
  , cdLabels    :: ![ProcedureLabel]
  } deriving (Eq, Show)

-- | Read the definitions of a file. A @PROGRAM-ID@ or @FUNCTION-ID@ must be
-- followed by a period and a name or literal (a template placeholder such as
-- @$progid$@ is not a program). A label is a header line that starts a
-- sentence inside a procedure division: @name SECTION [n].@ or @name.@ alone
-- on its line, the name not a statement (@GOBACK@, @EXIT@, @CONTINUE@,
-- @ELSE@, @END-…@); in fixed format it must start in area A (columns 8–11).
cobolDefinitions :: CobolFormat -> Text -> CobolDefinitions
cobolDefinitions fmt src = finish (foldl' step (False, False, [], [], []) (codeLines fmt src))
  where
    finish (_, _, ps, fs, ls) = CobolDefinitions (reverse ps) (reverse fs) (reverse ls)

    -- state: (in a procedure division, a sentence is open, programs, functions, labels)
    step st@(inProc, open, ps, fs, ls) (n, ind, toks)
      | null toks = st
      | otherwise =
          let defn = definitionOf toks
              ps' = case defn of Just ("PROGRAM-ID", name) -> ProgramStart name n : ps; _ -> ps
              fs' = case defn of Just ("FUNCTION-ID", name) -> ProgramStart name n : fs; _ -> fs
              startsProc = case toks of
                (TWord a _ : TWord b _ : _) -> kw a == "PROCEDURE" && kw b == "DIVISION"
                _ -> False
              endsProc = case toks of
                (TWord a _ : TWord b _ : _) ->
                  (kw a `elem` ["IDENTIFICATION", "ID"] && kw b == "DIVISION")
                  || (kw a == "END" && kw b `elem` ["PROGRAM", "FUNCTION"])
                _ -> False
              label | inProc && not open && not startsProc && areaA ind = labelOf n toks
                    | otherwise = Nothing
              ls' = maybe ls (: ls) label
              inProc' = (inProc || startsProc) && not endsProc && null defn
              open' = case last toks of TPeriod _ -> False; _ -> True
          in (inProc', open', ps', fs', ls')

    areaA ind = fmt == CobolFree || ind < 4

    definitionOf toks = case toks of
      (TWord k _ : sep : nameTok : _) | kw k `elem` ["PROGRAM-ID", "FUNCTION-ID"], isPeriod sep ->
        (,) (kw k) <$> nameOf nameTok
      (_ : rest) -> definitionOf rest
      [] -> Nothing
    -- @PROGRAM-ID.HELLO.@ is read as @PROGRAM-ID. HELLO.@
    isPeriod t = case t of TPeriod _ -> True; TDot _ -> True; _ -> False
    nameOf (TWord w _) = Just w
    nameOf (TString s _) | not (T.null (T.strip s)) = Just (T.strip s)
    nameOf _ = Nothing

    labelOf n toks = case toks of
      [TWord name _, TWord s _, TPeriod _] | kw s == "SECTION" -> Just (ProcedureLabel LabelSection name n)
      [TWord name _, TWord s _, TWord p _, TPeriod _] | kw s == "SECTION", T.all isDigit p ->
        Just (ProcedureLabel LabelSection name n)
      [TWord name _, TPeriod _] | not (isStatement name) -> Just (ProcedureLabel LabelParagraph name n)
      _ -> Nothing
    isStatement w = let u = kw w in "END-" `T.isPrefixOf` u
      || u `elem` ["GOBACK", "EXIT", "CONTINUE", "ELSE", "DECLARATIVES", "THEN"]
    kw = T.map toUpper

-- ───────────────────────────────────────────────
-- Program spans
-- ───────────────────────────────────────────────

-- | A program or function definition: its name and the line of its
-- @PROGRAM-ID@ / @FUNCTION-ID@ paragraph.
data ProgramStart = ProgramStart
  { psName :: !Text
  , psLine :: !Int
  } deriving (Eq, Show)

-- | A program with its full span and the index (in the result list) of the
-- program that contains it.
data ProgramSpan = ProgramSpan
  { spName   :: !Text
  , spStart  :: !Int
  , spEnd    :: !Int
  , spParent :: !(Maybe Int)
  } deriving (Eq, Show)

-- | Rebuild nesting from @END PROGRAM@ markers (design D3). A program runs from its start to the @END PROGRAM@ that
-- names it (name compared without case), and contains every program that
-- starts inside it. A program with no later marker ends on the line before
-- the next program that does not nest in it, or on the last line. The result
-- is in start order, one span per start.
programSpans :: [ProgramStart] -> [CobolSite] -> Int -> [ProgramSpan]
programSpans starts sites lastLine =
  map snd (sortOn fst (finish (foldl' step ([], [], []) events)))
  where
    indexed = zip [0 :: Int ..] (sortOn psLine starts)
    ends = [ (csLine s, T.toUpper (csName s)) | s <- sites, csKind s == SiteEndProgram ]
    -- An event is a program start or an END PROGRAM marker, in line order;
    -- a start sorts before a marker on the same line.
    events = sortOn evKey ([ Left (i, p) | (i, p) <- indexed ] ++ map Right ends)
    evKey (Left (_, p)) = (psLine p, 0 :: Int)
    evKey (Right (l, _)) = (l, 1)

    hasMarkerAfter p = any (\(l, n) -> l > psLine p && n == T.toUpper (psName p)) ends

    -- state: (open stack of (index, start, parent), closed spans, unused)
    step (open, done, u) (Left (i, p)) =
      let (open', done') = closeUnmarked (psLine p) open done
          parent = case open' of
            ((j, _, _) : _) -> Just j
            []              -> Nothing
      in ((i, p, parent) : open', done', u)
    step (open, done, u) (Right (l, n)) =
      case break (\(_, p, _) -> T.toUpper (psName p) == n) open of
        (inner, (j, p, par) : outer) ->
          (outer, close l (inner ++ [(j, p, par)]) ++ done, u)
        (_, []) -> (open, done, u)

    -- Programs on the stack that will never see their marker end before a
    -- new start at the same level.
    closeUnmarked l open done = case open of
      ((j, p, par) : rest) | not (hasMarkerAfter p) ->
        closeUnmarked l rest ((j, ProgramSpan (psName p) (psLine p) (max (psLine p) (l - 1)) par) : done)
      _ -> (open, done)

    close l = map (\(j, p, par) -> (j, ProgramSpan (psName p) (psLine p) l par))

    finish (open, done, _) = close lastLine open ++ done

-- | The index of the innermost span that holds a line: the one with the
-- latest start among those containing it.
innermostSpan :: [ProgramSpan] -> Int -> Maybe Int
innermostSpan spans line =
  case sortOn (negate . spStart . snd)
         [ (i, s) | (i, s) <- zip [0 ..] spans, spStart s <= line, line <= spEnd s ] of
    ((i, _) : _) -> Just i
    []           -> Nothing

-- ───────────────────────────────────────────────
-- COPY resolution (import-resolution "COBOL COPY statements resolve to
-- copybooks of the corpus", design D4)
-- ───────────────────────────────────────────────

-- | The COBOL files of a corpus by lower-cased base name, and by lower-cased
-- full file name, each to the paths that carry it (sorted).
data CopyIndex = CopyIndex
  { ciByBase :: !(Map.Map String [FilePath])
  , ciByFull :: !(Map.Map String [FilePath])
  } deriving (Eq, Show)

-- | A file of a COBOL extension (@.cob@, @.cbl@, @.cpy@, case-insensitive).
isCobolPath :: FilePath -> Bool
isCobolPath f = map toLower (takeExtension f) `elem` [".cob", ".cbl", ".cpy"]

-- | The extension that selects a file's extractor, server and settings: a
-- COBOL extension in lower case (@.CBL@ is @.cbl@: mainframe sources are
-- often upper case), any other unchanged.
normaliseCobolExtension :: String -> String
normaliseCobolExtension ext
  | lower `elem` [".cob", ".cbl", ".cpy"] = lower
  | otherwise = ext
  where lower = map toLower ext

-- | Index the COBOL files of a corpus.
copyIndex :: [FilePath] -> CopyIndex
copyIndex files = CopyIndex (build takeBaseName) (build takeFileName)
  where
    cobol = filter isCobolPath files
    build key = Map.map (sortOn id) (Map.fromListWith (++) [ (map toLower (key f), [f]) | f <- cobol ])

-- | Where one @COPY@ goes.
data CopyResolution
  = CopyFile !FilePath          -- ^ one copybook of the corpus
  | CopyAmbiguous ![FilePath]   -- ^ several candidates tied on the shared directory prefix
  | CopyUnresolved              -- ^ no file of the corpus carries the name
  deriving (Eq, Show)

-- | Resolve the copybook a @COPY@ in @file@ names. A name with an extension
-- of its own (@"dd-x.cpy"@) matches the full file name, any other the base
-- name; both without case. Several candidates: the one sharing the longest
-- leading directory path with @file@, when exactly one does. A candidate is
-- never @file@ itself.
resolveCopy :: CopyIndex -> FilePath -> Text -> CopyResolution
resolveCopy idx file name =
  case filter (/= file) candidates of
    []  -> CopyUnresolved
    [f] -> CopyFile f
    fs  ->
      let scored = [ (shared f, f) | f <- fs ]
          best = maximum (map fst scored)
      in case [ f | (n, f) <- scored, n == best ] of
           [f] -> CopyFile f
           tied -> CopyAmbiguous tied
  where
    key = map toLower (T.unpack name)
    candidates
      | isCobolPath key = Map.findWithDefault [] key (ciByFull idx)
      | otherwise       = Map.findWithDefault [] key (ciByBase idx)
    dirOf = filter (/= ".") . splitDirectories . takeDirectory
    shared f = length (takeWhile id (zipWith (==) (dirOf file) (dirOf f)))
