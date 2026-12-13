{-# LANGUAGE OverloadedStrings #-}
-- | Kotlin function declarations recovered from the Java grammar's parse
-- (kotlin-expression-body-functions, GH #384).
--
-- Kotlin is parsed with the Java grammar (see @Wiring.getGrammarPtr@). A
-- block-bodied member function (@fun f(): Int { … }@ inside a class) happens
-- to parse as a Java @method_declaration@, but the other shapes do not:
--
--   * a member with an expression body (@fun run(): Int = 1@) parses as a
--     @field_declaration@ of type @fun@ whose name sits in an ERROR node (or
--     in the declarator, when there is no return type), so it came out as a
--     @Field@ / @Variable@ named after its return type, or not at all;
--   * a top-level function, with either body, parses as a
--     @local_variable_declaration_statement@ @fun <name>@ followed by an
--     ERROR node holding the parameters (and, for a block body, the body),
--     then, for an expression body, an @expression_statement@ holding it —
--     a @Variable@.
--
-- 'normalizeKotlinTree' rewrites those shapes into the declaration a
-- well-formed parse would give: a member becomes a @method_declaration@ (as
-- its block-bodied sibling already is) and a top-level function a
-- @function_declaration@, each with a @name@, its @parameters@ and a @body@
-- node holding the expression or block, so the function is a definition, a
-- caller of the calls in its body, and its signature stops before the body.
-- Shapes the Java grammar's error recovery scatters further (a generic
-- @fun <T> f@, a declaration after a one-line block body @{ return 1 }@,
-- whose last statement has no @;@) are left as they are.
--
-- Two passes around the parse support it: 'kotlinParseInput' ends an
-- expression body with the @;@ the Java grammar expects before the next
-- declaration, and 'normalizeKotlinRoot' keeps the file's module node when
-- the grammar reads the whole file as an error.
module Graphos.Infrastructure.Extract.TreeSitter.Kotlin
  ( normalizeKotlinTree
  , normalizeKotlinRoot
  , kotlinParseInput
  ) where

import qualified Data.ByteString as BS
import qualified Data.ByteString.Char8 as BC
import Data.Char (isAlphaNum, isSpace)
import Data.List (find)
import Data.Maybe (fromMaybe, listToMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..), childByField)

-- | The bytes handed to the Java grammar for a Kotlin file. A Kotlin
-- statement ends at the end of its line, a Java one at its @;@: without it the
-- Java grammar reads an expression body and the next declaration as one
-- expression (@fun area() = w * h@ followed by @fun twice(…)@ becomes
-- @w * h fun twice(…)@), and loses both functions. A @;@ is therefore
-- inserted at the end of the last line of an expression-bodied function
-- (@fun …(…)… = …@, its header possibly spread over several lines): the line
-- that is followed by a line opening a declaration (a declaration keyword or
-- modifier, an annotation, or a closing @}@) and does not visibly continue
-- (it does not end with an operator, an opening bracket, a comma or a @;@,
-- and is no annotation, comment or blank line).
--
-- The lines are read through 'kotlinLines', which blanks string literals
-- (@"…"@ with escapes, raw @"""…"""@ over several lines, character
-- literals) and comments (@//@, nested @/* */@): a @fun@, a parenthesis or an
-- @=@ inside them counts for nothing, a line inside a raw string or a block
-- comment is no declaration, and no @;@ is ever written inside a string or a
-- comment — when the line ends in a @//@ comment, the @;@ goes right before
-- it. Nothing else changes: only such line ends gain a byte, so every line
-- keeps its number and every token before the @;@ its column.
kotlinParseInput :: BS.ByteString -> BS.ByteString
kotlinParseInput src = BC.intercalate "\n" (go NoFunction (kotlinLines src))
  where
    go _ [] = []
    go st (l : ls) =
      let code = klCode l
          st0 | opensDeclaration code = if isFunHeader code then scan (Params 0) (afterFun code) else NoFunction
              | otherwise = scan st code
          next = fmap klCode (nextCode ls)
          terminate = klEndsInCode l && st0 == ExpressionBody && endsStatement code
                      && maybe False (\n -> opensDeclaration n || closesBlock n) next
      in if terminate then addSemicolon l : go NoFunction ls else klBytes l : go st0 ls
    -- where the line stands in a function header: before or inside the
    -- parameters, after them, or in an expression body
    scan st l = case st of
      Params d -> case l of
        [] -> Params d
        ('(' : r) -> scan (Params (d + 1)) r
        (')' : r) | d <= 1 -> scan AfterParams r
                  | otherwise -> scan (Params (d - 1)) r
        (_ : r) -> scan (Params d) r
      AfterParams -> case l of
        [] -> AfterParams
        ('{' : _) -> NoFunction
        ('=' : r) | take 1 r /= "=" -> ExpressionBody
        (_ : r) -> scan AfterParams r
      other -> other
    isFunHeader l = "fun" `elem` takeWhile ('(' `notElem`) (words l)
    afterFun l = dropFun l
    dropFun l = case l of
      [] -> []
      ('f' : 'u' : 'n' : r) -> r
      (_ : r) -> dropFun r
    nextCode = find (not . all isSpace . klCode)
    addSemicolon l = case klCommentAt l of
      Just i  -> let (a, b) = BS.splitAt i (klBytes l) in a <> ";" <> b
      Nothing -> case BC.unsnoc (klBytes l) of
        Just (body, '\r') -> body <> ";\r"
        _                  -> klBytes l <> ";"
    endsStatement l =
      let t = dropWhileEnd' isSpace l
          lead = dropWhile isSpace t
      in case lastMaybe t of
           Nothing -> False
           Just c -> take 1 lead /= "@" && c `notElem` ("{([,;=.+-*/%&|!?:<>\\" :: String)
    opensDeclaration l =
      let t = dropWhile isSpace l
      in take 1 t == "@" || takeWhile isAlphaNum t `elem` declarationWords
    closesBlock l = take 1 (dropWhile isSpace l) == "}"
    dropWhileEnd' p = reverse . dropWhile p . reverse
    declarationWords =
      [ "fun", "val", "var", "class", "interface", "object", "enum", "data", "sealed"
      , "abstract", "open", "final", "private", "protected", "public", "internal"
      , "override", "suspend", "inline", "companion", "typealias", "const", "lateinit"
      , "operator", "infix", "tailrec", "external", "annotation", "inner", "value" ]

-- | Where 'kotlinParseInput' stands in a function declaration.
data HeaderState
  = NoFunction      -- ^ not in a function header or expression body
  | Params !Int     -- ^ before the parameters' closing parenthesis (depth)
  | AfterParams     -- ^ after the parameters, before the body
  | ExpressionBody  -- ^ in an expression body (after @=@)
  deriving (Eq, Show)

-- | One line of a Kotlin file as 'kotlinParseInput' reads it.
data KotlinLine = KotlinLine
  { klBytes      :: !BS.ByteString  -- ^ the line handed to the Java grammar (no newline)
  , klCode       :: String          -- ^ the line with string contents and comments blanked
  , klEndsInCode :: !Bool           -- ^ the line ends outside any string and block comment
  , klCommentAt  :: !(Maybe Int)    -- ^ byte offset of a @//@ comment that ends the line
  }

-- | Lexical state at a point of a Kotlin file.
data LexState
  = LCode
  | LString                 -- ^ inside @"…"@
  | LRawString              -- ^ inside @"""…"""@
  | LBlockComment !Int      -- ^ inside nested @/* */@ (depth)
  deriving (Eq, Show)

-- | The lines of a Kotlin file, each with its code view: the contents of
-- string and character literals become spaces (their quotes stay, so a
-- literal still reads as a value), comments become spaces.
--
-- The bytes handed to the Java grammar are the file's, except for raw
-- strings, which Java cannot read (it lexes @"""@ as @""@ then an unclosed
-- @"@, and the error swallows the code after it): a raw string becomes the
-- empty string @""@ padded with spaces to its length, its other lines
-- blank, so every line keeps its length and every token outside it its
-- position.
kotlinLines :: BS.ByteString -> [KotlinLine]
kotlinLines src = goLines LCode (BC.split '\n' src)
  where
    goLines _ [] = []
    goLines st (l : ls) =
      let (chars, st', commentAt) = lexLine st (BC.unpack l)
          -- a "…" string cannot span lines: an unclosed one ends here
          stNext = if st' == LString then LCode else st'
      in KotlinLine (BC.pack (map snd chars)) (map fst chars) (st' == LCode) commentAt
           : goLines stNext ls

    -- per byte of the line, its code view and its byte for the Java
    -- grammar; the state at the line's end; where a line comment starts
    lexLine :: LexState -> String -> ([(Char, Char)], LexState, Maybe Int)
    lexLine st0 = walk st0 0
      where
        walk st _ [] = ([], st, Nothing)
        walk st i cs = case st of
          LCode -> case cs of
            ('/' : '/' : _) -> ([ (' ', c) | c <- cs ], LCode, Just i)
            ('/' : '*' : r) -> blank "/*" (LBlockComment 1) r
            ('"' : '"' : '"' : r) -> emit (zip "\"\"\"" "\"\" ") LRawString r
            ('"' : r) -> same "\"" LString r
            ('\'' : '\\' : '\'' : '\'' : r) -> literal "'\\''" r
            ('\'' : '\\' : c : '\'' : r) | c /= '\'' -> literal ['\'', '\\', c, '\''] r
            ('\'' : '\\' : r) -> let (lit, rest) = break (== '\'') r
                                  in literal ("'\\" ++ lit ++ take 1 rest) (drop 1 rest)
            ('\'' : c : '\'' : r) -> literal ['\'', c, '\''] r
            (c : r) -> same [c] LCode r
          LString -> case cs of
            ('\\' : c : r) -> blank ['\\', c] LString r
            ('"' : r) -> same "\"" LCode r
            (c : r) -> blank [c] LString r
          LRawString -> case cs of
            -- a raw string closes on the last three quotes of a run, the
            -- quotes before them are content (`"""x""""` holds `x"`)
            ('"' : '"' : '"' : _) ->
              let run = length (takeWhile (== '"') cs)
              in emit (replicate (run - 3) (' ', ' ') ++ zip "\"\"\"" "   ") LCode (drop run cs)
            (c : r) -> emit [(' ', if c == '\r' then c else ' ')] LRawString r
          LBlockComment d -> case cs of
            -- Java does not nest comments: it would close the outer one at
            -- the first inner `*/`, so the inner delimiters are blanked in
            -- the bytes handed to the grammar too
            ('*' : '/' : r) | d <= 1 -> blank "*/" LCode r
                            | otherwise -> emit (zip "  " "  ") (LBlockComment (d - 1)) r
            ('/' : '*' : r) -> emit (zip "  " "  ") (LBlockComment (d + 1)) r
            (c : r) -> blank [c] (LBlockComment d) r
          where
            emit out st' r = let (more, stE, cm) = walk st' (i + length out) r in (out ++ more, stE, cm)
            -- kept as written, in the code view too
            same orig = emit [ (c, c) | c <- orig ]
            -- blank in the code view, kept for the grammar
            blank orig = emit [ (' ', c) | c <- orig ]
            -- a character literal: its quotes stay in the code view
            literal orig r = emit [ (if k == 0 || k == length orig - 1 then c else ' ', c)
                                  | (k, c) <- zip [0 :: Int ..] orig ] LCode r

-- | 'normalizeKotlinTree' for the root of a file's parse. When the Java
-- grammar cannot read the file as a whole, its root is an ERROR node, and the
-- file would get no module node (and so no @contains@ / @imports@ edge from
-- it); the root of a Kotlin file always stands for the file, so it is read as
-- the @program@ it is.
normalizeKotlinRoot :: TSNodeInfo -> TSNodeInfo
normalizeKotlinRoot n
  | tsnType n == "ERROR" = normalizeKotlinTree n { tsnType = "program" }
  | otherwise = normalizeKotlinTree n

-- | Rewrite the Kotlin function shapes of a Java-grammar parse (see the
-- module header); every other node is kept, its children normalized.
normalizeKotlinTree :: TSNodeInfo -> TSNodeInfo
normalizeKotlinTree n = n { tsnChildren = normalizeSiblings (tsnChildren n) }

-- | One pass over a children list: a member declaration is rewritten in
-- place, a declaration statement absorbs the siblings holding its
-- parameters and body.
normalizeSiblings :: [TSNodeInfo] -> [TSNodeInfo]
normalizeSiblings [] = []
normalizeSiblings (s : rest)
  | Just (fun, rest') <- statementFunction s rest = fun : normalizeSiblings rest'
  | Just (fun, rest') <- inlineFunction s rest = fun : normalizeSiblings rest'
  | Just m <- memberFunction s = m : normalizeSiblings rest
  | (x : rest') <- rest, Just s' <- absorbTrailing s x = normalizeSiblings (s' : rest')
  | otherwise = normalizeKotlinTree s : normalizeSiblings rest

-- ───────────────────────────────────────────────
-- Shapes
-- ───────────────────────────────────────────────

-- | @fun name(…)…@ read as a statement (at the top level of a file): a
-- @local_variable_declaration_statement@ declaring @name@ of type @fun@,
-- with no initialiser, directly followed by an ERROR node that opens with
-- the parameters. A block body sits inside that ERROR node or in the
-- @block@ after it; an expression body (the ERROR node ends on @=@ or on the
-- @:@ of a return type, possibly followed by the return type itself) is the
-- next expression. With a Kotlin-only modifier first (@override fun
-- name(…)@) the statement declares @fun@ of type @override@ and the ERROR
-- node opens with @name(…)@ read as a call.
statementFunction :: TSNodeInfo -> [TSNodeInfo] -> Maybe (TSNodeInfo, [TSNodeInfo])
statementFunction s rest = do
  True <- Just (tsnType s == "local_variable_declaration_statement")
  decl <- find ((== "local_variable_declaration") . tsnType) (tsnChildren s)
  declarator <- childByField "declarator" decl
  declName <- childByField "name" declarator
  True <- Just (all (\c -> c == declName || not (tsnIsNamed c)) (tsnChildren declarator))
  (err : rest1) <- Just rest
  True <- Just (tsnType err == "ERROR")
  firstNamed <- find tsnIsNamed (tsnChildren err)
  (name, params) <-
    if isFunKeyword (childByField "type" decl) && tsnType firstNamed == "formal_parameters"
      then Just (declName, firstNamed)
      else do
        True <- Just (maybe False isKotlinModifier (childByField "type" decl)
                      && isFunKeyword (Just declName)
                      && tsnType firstNamed == "method_invocation")
        nm <- childByField "name" firstNamed
        args <- childByField "arguments" firstNamed
        Just (nm, args)
  let -- a return type the parser left after the ERROR node, on its line
      (retType, rest1') = span (\x -> tsnStartRow x == tsnEndRow err
                                     && tsnType x `elem` typeNodeTypes) rest1
      lastToken | null retType = fmap tsnText (lastMaybe (tsnChildren err))
                | otherwise    = Just ":"
      hasBlock = any (\c -> not (tsnIsNamed c) && tsnText c == "{") (tsnChildren err)
      (extra, rest2) = case rest1' of
        (x : xs)
          | not hasBlock, tsnType x == "block" -> ([x], xs)
          | not hasBlock, lastToken `elem` [Just "=", Just ":"], isExpression x -> ([x], xs)
        _ -> ([], rest1')
      modifiers = filter ((== "modifiers") . tsnType) (tsnChildren decl)
  pure (rebuild "function_declaration" (s : err : retType ++ extra) modifiers name params, rest2)
  where
    typeNodeTypes = ["identifier", "type_identifier", "generic_type", "scoped_type_identifier"]
    -- an expression body: a statement, or the bare expression the parser
    -- leaves when the file ends without a statement end
    isExpression x = tsnType x == "expression_statement" || tsnType x == "method_invocation"
                     || "_expression" `T.isSuffixOf` T.pack (tsnType x)

-- | @fun name(…)…@ inside an ERROR node (a class the Java grammar could not
-- read, such as one with a primary constructor): a bare
-- @local_variable_declaration@ of @name@ of type @fun@ followed by sibling
-- @formal_parameters@. The declaration takes the siblings that follow on
-- the parameters' last line, the line after a trailing @=@, and a braced
-- body up to its closing brace; it stops at the next declaration.
inlineFunction :: TSNodeInfo -> [TSNodeInfo] -> Maybe (TSNodeInfo, [TSNodeInfo])
inlineFunction d rest = do
  True <- Just (tsnType d == "local_variable_declaration")
  True <- Just (isFunKeyword (childByField "type" d))
  declarator <- childByField "declarator" d
  name <- childByField "name" declarator
  True <- Just (all (\c -> c == name || not (tsnIsNamed c)) (tsnChildren declarator))
  (params : rest1) <- Just rest
  True <- Just (tsnType params == "formal_parameters")
  let (taken, rest2) = takeBody (tsnEndRow params) (0 :: Int) Nothing rest1
      modifiers = filter ((== "modifiers") . tsnType) (tsnChildren d)
  pure (rebuild "function_declaration" (d : params : taken) modifiers name params, rest2)
  where
    takeBody _ _ _ [] = ([], [])
    takeBody row depth prev (x : xs)
      | depth == 0, tsnType x `elem` ["local_variable_declaration", "modifiers"] = ([], x : xs)
      | depth > 0 || tsnStartRow x == row || prev == Just "=" =
          let depth' = depth + braceDelta x
              (more, rest') = if depth' == 0 && tsnText x == "}"
                                then ([], xs)
                                else takeBody (tsnEndRow x) depth' (Just (tsnText x)) xs
          in (x : more, rest')
      | otherwise = ([], x : xs)
    braceDelta x
      | tsnIsNamed x = 0
      | tsnText x == "{" = 1
      | tsnText x == "}" = -1
      | otherwise = 0

-- | An ERROR node ending on the @:@ of a return type or on @=@, whose
-- function's expression body the parser put in the next sibling: the
-- sibling (an @expression_statement@ on the same line) moves into it, so
-- 'inlineFunction' sees the body.
absorbTrailing :: TSNodeInfo -> TSNodeInfo -> Maybe TSNodeInfo
absorbTrailing e x = do
  True <- Just (tsnType e == "ERROR" && tsnType x == "expression_statement")
  True <- Just (tsnStartRow x == tsnEndRow e)
  lastChild <- lastMaybe (tsnChildren e)
  True <- Just (not (tsnIsNamed lastChild) && tsnText lastChild `elem` [":", "="])
  True <- Just (any ((== "formal_parameters") . tsnType) (tsnChildren e))
  pure e { tsnChildren = tsnChildren e ++ [x], tsnEndRow = tsnEndRow x, tsnEndCol = tsnEndCol x }

-- | A member @fun name(…)… = expr@ parsed as a @field_declaration@ whose
-- type is @fun@ (or a Kotlin-only modifier such as @override@, with @fun@
-- then opening the ERROR node). The name is the ERROR node's @name@ when a
-- return type follows the parameters, the declarator's name otherwise.
memberFunction :: TSNodeInfo -> Maybe TSNodeInfo
memberFunction f = do
  True <- Just (tsnType f == "field_declaration")
  let typeNode = childByField "type" f
      errs = filter ((== "ERROR") . tsnType) (tsnChildren f)
      funInError = any (any (isFunKeyword . Just) . tsnChildren) errs
  True <- Just (isFunKeyword typeNode || (maybe False isKotlinModifier typeNode && funInError))
  let fromError = listToMaybe
        [ (nm, ps) | e <- errs
                   , Just nm <- [childByField "name" e]
                   , Just ps <- [find ((== "formal_parameters") . tsnType) (tsnChildren e)] ]
      fromDeclarator = do
        d <- childByField "declarator" f
        nm <- childByField "name" d
        ps <- listToMaybe
          [ p | e <- tsnChildren d, tsnType e == "ERROR"
              , p <- tsnChildren e, tsnType p == "formal_parameters" ]
        pure (nm, ps)
  (name, params) <- maybe fromDeclarator Just fromError
  let modifiers = filter ((== "modifiers") . tsnType) (tsnChildren f)
  pure (rebuild "method_declaration" [f] modifiers name params)

isFunKeyword :: Maybe TSNodeInfo -> Bool
isFunKeyword = maybe False (\t -> tsnText t == "fun" && null (tsnChildren t))

-- | Kotlin modifiers the Java grammar does not know, read as a type name.
isKotlinModifier :: TSNodeInfo -> Bool
isKotlinModifier t = null (tsnChildren t) && tsnText t `elem`
  [ "override", "open", "internal", "suspend", "inline", "operator", "infix"
  , "tailrec", "external", "actual", "expect" ]

-- ───────────────────────────────────────────────
-- Rebuilding the declaration
-- ───────────────────────────────────────────────

-- | The declaration spanning @parts@: its @name@, @parameters@ and, when the
-- parts hold one, a @body@ node starting at the first @=@ or @{@ after the
-- parameters (a default value inside the parameters is not the body).
rebuild :: String -> [TSNodeInfo] -> [TSNodeInfo] -> TSNodeInfo -> TSNodeInfo -> TSNodeInfo
rebuild ty parts modifiers name params =
  let leaves = concatMap leavesOf parts
      afterParams l = pos l >= endPos params
      bodyStart = find (\l -> afterParams l && not (tsnIsNamed l) && tsnText l `elem` ["=", "{"]) leaves
      body = fmap (\b -> mkBody (pos b) (filter (\l -> pos l >= pos b) leaves)
                              (concatMap (from (pos b)) parts)) bodyStart
      firstPart = head' parts
      lastPart = last' parts
  in TSNodeInfo
       { tsnType      = ty
       , tsnFieldName = tsnFieldName firstPart
       , tsnText      = render leaves
       , tsnStartRow  = tsnStartRow firstPart
       , tsnStartCol  = tsnStartCol firstPart
       , tsnEndRow    = tsnEndRow lastPart
       , tsnEndCol    = tsnEndCol lastPart
       , tsnIsNamed   = True
       , tsnChildren  = map normalizeKotlinTree modifiers
                        ++ [ name { tsnFieldName = Just "name" }
                           , params { tsnFieldName = Just "parameters" } ]
                        ++ maybe [] pure body
       }
  where
    head' (x : _) = x
    head' []      = name
    last' xs = fromMaybe name (lastMaybe xs)
    mkBody (r, c) bodyLeaves nodes =
      let end = maybe (r, c) endPos (lastMaybe bodyLeaves)
      in TSNodeInfo
           { tsnType      = "block"
           , tsnFieldName = Just "body"
           , tsnText      = render bodyLeaves
           , tsnStartRow  = r
           , tsnStartCol  = c
           , tsnEndRow    = fst end
           , tsnEndCol    = snd end
           , tsnIsNamed   = True
           , tsnChildren  = map normalizeKotlinTree nodes
           }

-- | The parts of a subtree that start at or after a position: the subtree
-- itself when it does, else its children's parts.
from :: (Int, Int) -> TSNodeInfo -> [TSNodeInfo]
from p n
  | pos n >= p = [n]
  | endPos n <= p = []
  | otherwise = concatMap (from p) (tsnChildren n)

pos, endPos :: TSNodeInfo -> (Int, Int)
pos n = (tsnStartRow n, tsnStartCol n)
endPos n = (tsnEndRow n, tsnEndCol n)

-- | Tokens of a subtree in source order, without the zero-width tokens the
-- parser inserts as MISSING.
leavesOf :: TSNodeInfo -> [TSNodeInfo]
leavesOf n
  | null (tsnChildren n) = [ n | pos n /= endPos n ]
  | otherwise = concatMap leavesOf (tsnChildren n)

-- | Source text of a token run, its whitespace restored from the positions
-- (comments between the tokens are not kept).
render :: [TSNodeInfo] -> Text
render [] = ""
render (t : ts) = tsnText t <> T.concat (zipWith gap (t : ts) ts)
  where
    gap a b =
      let (r1, c1) = endPos a
          (r2, c2) = pos b
          sep | r2 > r1   = T.replicate (r2 - r1) "\n" <> T.replicate c2 " "
              | otherwise = T.replicate (max 0 (c2 - c1)) " "
      in sep <> tsnText b

lastMaybe :: [a] -> Maybe a
lastMaybe = foldl (\_ x -> Just x) Nothing
