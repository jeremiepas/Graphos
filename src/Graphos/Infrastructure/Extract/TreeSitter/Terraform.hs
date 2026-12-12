{-# LANGUAGE OverloadedStrings #-}
-- | Terraform and HCL files (vendored @tree-sitter-hcl@,
-- terraform-hcl-extraction): the conversion of a @config_file@ tree into
-- nodes, and the readers the import resolver needs.
--
-- HCL has one generic @block@ node (a type identifier, string or identifier
-- labels, a body), so the generic whitelist of
-- "Graphos.Infrastructure.Extract.TreeSitter.Convert" cannot name or kind
-- it; 'hclExtraction' does, from the block type and labels:
--
-- @
-- resource "T" "N"   -> T.N        Resource
-- data "T" "N"       -> data.T.N   DataSource
-- variable "N"       -> var.N      Variable
-- output "N"         -> output.N   Output
-- locals { N = … }   -> local.N    Local      (one per attribute)
-- module "N"         -> module.N   ModuleCall
-- provider "P"       -> provider.P Provider
-- anything else      -> type.labels Block
-- @
--
-- Only top-level blocks of a @.tf@ file become nodes; nested blocks
-- (@lifecycle@, @ingress@, @dynamic@) never do. A @.tfvars@ file yields one
-- @VariableValue@ node @var.N@ per top-level attribute, and any other HCL
-- file (Terragrunt, Packer, Nomad) its top-level blocks as @Block@ nodes.
--
-- The Terraform addresses an expression of a block references
-- (@aws_vpc.this@, @data.T.N@, @var.N@, @local.N@, @module.N@) are kept on
-- the block's node (@extra.tf_references@); the corpus pass
-- "Graphos.UseCase.TerraformReferences" turns them into @references@ edges
-- to the blocks declared in the same directory.
module Graphos.Infrastructure.Extract.TreeSitter.Terraform
  ( HclFlavour(..)
  , hclFlavour
  , isHclTree
  , hclExtraction
  , blockAddress
  , expressionReferences
  , tfReferencesKey
  , TerraformModuleSource(..)
  , terraformModuleSources
  , isLocalModuleSource
  , hclParseErrorsKey
  , hclParseErrorCounts
  ) where

import Data.Aeson (Value(..), object, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.Aeson.Key as Key
import Data.Bits ((.|.))
import Data.Char (isAlpha, isAlphaNum, isAscii, isSpace, toLower)
import Data.List (groupBy, nub, sortBy, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText)
import System.FilePath (takeExtension, takeFileName)

import Graphos.Domain.Config (Granularity(..))
import qualified Data.Map.Strict as Map
import Graphos.Domain.Types
  ( Node(..), Edge(..), Extraction(..), extractionFromLists, NodeId, FileType(..)
  , Relation(..), Confidence(..), EdgeId(..)
  , bitNodeKind, bitNodeLineStart, bitNodeLineEnd, bitNodeSignature, bitNodeExtra )
import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( TSNodeInfo(..), SourceFile, makeNodeId, sourceFilePathStr, normalizeText
  , truncateText, defaultTruncationBudget )

-- | What a file of the @hcl@ grammar holds, by extension.
data HclFlavour
  = TerraformFile   -- ^ @.tf@: Terraform blocks
  | TfVarsFile      -- ^ @.tfvars@: variable assignments
  | GenericHclFile  -- ^ @.hcl@ and any other: generic blocks
  deriving (Eq, Show)

hclFlavour :: FilePath -> HclFlavour
hclFlavour fp = case map toLower (takeExtension fp) of
  ".tf"     -> TerraformFile
  ".tfvars" -> TfVarsFile
  _         -> GenericHclFile

-- | Whether a parse is an HCL tree (its root is the grammar's @config_file@).
isHclTree :: [TSNodeInfo] -> Bool
isHclTree = any ((== "config_file") . tsnType)

-- | The @extra@ key holding the Terraform addresses a node references.
tfReferencesKey :: Text
tfReferencesKey = "tf_references"

named :: TSNodeInfo -> [TSNodeInfo]
named = filter tsnIsNamed . tsnChildren

-- | One emitted block (or @locals@ attribute, or @.tfvars@ assignment).
data HclItem = HclItem
  { hiKind  :: !Text
  , hiLabel :: !Text
  , hiNode  :: !TSNodeInfo
  , hiSig   :: !Text
  , hiRefs  :: ![Text]
  }

-- | The extraction of one HCL file: its module node and, above file
-- granularity, its top-level blocks contained in it.
hclExtraction :: SourceFile -> Granularity -> Int -> [TSNodeInfo] -> Extraction
hclExtraction sf gran budget roots = case filter ((== "config_file") . tsnType) roots of
  [] -> extractionFromLists [] []
  (root : _) ->
    let fileName = truncateText defaultTruncationBudget (T.pack (takeFileName path))
        modId = makeNodeId sf "Module" fileName
        modNode = Node
          { nodeId = modId
          , nodeLabel = fromText fileName
          , nodeFileType = CodeFile
          , nodeSourceFile = fromText (T.pack path)
          , nodeSource = Nothing
          , nodeLineStart = Just (tsnStartRow root + 1)
          , nodeLineEnd = Just (tsnEndRow root + 1)
          , nodeSignature = Nothing
          , nodeCommunityId = Nothing
          , nodeKind = Just "Module"
          , nodeDegree = Nothing
          , nodeIsBridge = Nothing
          , nodeExtra = if nErrors == 0 then Nothing
                        else Just (object [ Key.fromText hclParseErrorsKey .= nErrors ])
          , nodePresentBits = bitNodeLineStart .|. bitNodeLineEnd .|. bitNodeKind
                              .|. (if nErrors == 0 then 0 else bitNodeExtra)
          }
        nErrors = errorCount root
        items | gran == GranularityFile = []
              | otherwise = concatMap (itemsOf (hclFlavour path)) (bodyItems root)
        nodes = withFinalIds [ (makeNodeId sf (hiKind i) (hiLabel i), i) | i <- items ]
        contains = [ containEdge modId (nodeId n) | n <- nodes ]
    in extractionFromLists (modNode : nodes) contains
  where
    path = sourceFilePathStr sf

    withFinalIds keyed =
      concatMap finalGroup
        (groupBy (\a b -> fst a == fst b) (sortBy (comparing fst) keyed))
    -- the first of a repeated base id keeps it, the others take `#L<row>`,
    -- as in 'Convert.resolveCollisions'
    finalGroup grp = case sortOn (tsnStartRow . hiNode . snd) grp of
      [] -> []
      (first : rest) ->
        mkNode (fst first) (snd first)
          : [ mkNode (bid <> "#L" <> T.pack (show (tsnStartRow (hiNode i)))) i | (bid, i) <- rest ]

    mkNode nid i =
      let n = hiNode i
          sig = truncateText budget (hiSig i)
          -- a block naming its own address (a variable's `validation`) is
          -- no reference; a `.tfvars` assignment's is the declaration it sets
          refs | hiKind i == "VariableValue" = hiRefs i
               | otherwise = nub (filter (/= hiLabel i) (hiRefs i))
          extra = if null refs then Nothing else Just (object [ Key.fromText tfReferencesKey .= refs ])
      in Node
           { nodeId = nid
           , nodeLabel = fromText (truncateText defaultTruncationBudget (hiLabel i))
           , nodeFileType = CodeFile
           , nodeSourceFile = fromText (T.pack path)
           , nodeSource = Nothing
           , nodeLineStart = Just (tsnStartRow n + 1)
           , nodeLineEnd = Just (tsnEndRow n + 1)
           , nodeSignature = Just (fromText sig)
           , nodeCommunityId = Nothing
           , nodeKind = Just (fromText (hiKind i))
           , nodeDegree = Nothing
           , nodeIsBridge = Nothing
           , nodeExtra = extra
           , nodePresentBits = bitNodeLineStart .|. bitNodeLineEnd .|. bitNodeKind .|. bitNodeSignature
                               .|. maybe 0 (const bitNodeExtra) extra
           }

-- | The attributes and blocks of a file's top-level body.
bodyItems :: TSNodeInfo -> [TSNodeInfo]
bodyItems root =
  [ c | b <- named root, tsnType b == "body", c <- named b
      , tsnType c `elem` ["attribute", "block"] ]

-- | The items one top-level attribute or block yields. A block whose header
-- holds a parse error is first repaired ('repairBlock'), or yields nothing.
itemsOf :: HclFlavour -> TSNodeInfo -> [HclItem]
itemsOf flavour n0
  | tsnType n0 == "block" = maybe [] (itemsOf' flavour) (repairBlock n0)
  | otherwise = itemsOf' flavour n0

itemsOf' :: HclFlavour -> TSNodeInfo -> [HclItem]
itemsOf' flavour n = case (flavour, tsnType n) of
  (TfVarsFile, "attribute")
    | Just name <- attributeName n ->
        let label = "var." <> name
        in [HclItem "VariableValue" label n (attributeSig n) [label]]
  (TerraformFile, "block")
    | Just ("locals", []) <- blockHeader n ->
        [ HclItem "Local" ("local." <> name) a (attributeSig a) (expressionReferences a)
        | b <- named n, tsnType b == "body", a <- named b, tsnType a == "attribute"
        , Just name <- [attributeName a] ]
    | Just (ty, labels) <- blockHeader n ->
        let (kind, label0) = fromMaybe' ("Block", genericLabel ty labels) (blockAddress ty labels)
            -- an aliased provider configuration is its own node
            label = case (kind, literalAttribute "alias" n) of
              ("Provider", Just a) -> label0 <> "." <> a
              _ -> label0
        in [HclItem kind label n (blockSig n) (expressionReferences n)]
  (GenericHclFile, "block")
    | Just (ty, labels) <- blockHeader n ->
        [HclItem "Block" (genericLabel ty labels) n (blockSig n) []]
  _ -> []
  where
    fromMaybe' d = maybe d id
    genericLabel ty labels = T.intercalate "." (ty : labels)

-- | A block as the parser left it, or, when its header (the children before
-- @block_start@) holds an @ERROR@ or a missing (zero-width) node, the block
-- error recovery merged into it. The grammar rejects an identifier outside
-- Latin-1 / Latin Extended-A, and the recovery then glues what follows into
-- one block: @locals { 名前 = "x" }@ followed by
-- @resource "aws_vpc" "b" {}@ parses as a single block whose header is
-- @locals@, an @ERROR@, the string @"x"@, an @ERROR@ ending in @resource@,
-- and the labels of the resource. When the last @ERROR@ of the header ends,
-- on a new line, with an identifier and only well-formed labels follow it,
-- that identifier and those labels are the block (the resource is kept, the
-- broken block before it is lost). Otherwise the block yields no node, never
-- a label made of error text.
repairBlock :: TSNodeInfo -> Maybe TSNodeInfo
repairBlock n
  | not (any broken header) = Just n
  | otherwise = case break isErr (reverse header) of
      (revAfter, err : _)
        | let after = reverse revAfter
        , all (\c -> tsnType c `elem` ["identifier", "string_lit"] && not (zeroWidth c)) after
        , Just (w, row, col) <- trailingKeyword err ->
            let kw = TSNodeInfo "identifier" Nothing w row col (tsnEndRow err) (tsnEndCol err) True []
            in Just n { tsnStartRow = row, tsnStartCol = col, tsnChildren = kw : after ++ rest }
      _ -> Nothing
  where
    (header, rest) = break ((== "block_start") . tsnType) (tsnChildren n)
    isErr c = tsnType c == "ERROR"
    broken c = isErr c || zeroWidth c
    zeroWidth c = tsnStartRow c == tsnEndRow c && tsnStartCol c == tsnEndCol c
    -- the identifier an ERROR ends with, when a line break precedes it
    trailingKeyword err =
      let t = tsnText err
          w = T.takeWhileEnd (\c -> isAscii c && (isAlphaNum c || c == '_' || c == '-')) t
          before = T.dropEnd (T.length w) t
      in case T.uncons w of
           Just (c0, _) | isAlpha c0 || c0 == '_'
                        , "\n" `T.isSuffixOf` T.dropWhileEnd (\c -> isSpace c && c /= '\n') before ->
             Just (w, tsnEndRow err, tsnEndCol err - T.length w)
           _ -> Nothing

-- | The @extra@ key of a module node counting the @ERROR@ nodes of its tree.
hclParseErrorsKey :: Text
hclParseErrorsKey = "hcl_parse_errors"

errorCount :: TSNodeInfo -> Int
errorCount n = (if tsnType n == "ERROR" then 1 else 0) + sum (map errorCount (tsnChildren n))

-- | (files with a parse error, @ERROR@ nodes) over the HCL module nodes of
-- an extraction.
hclParseErrorCounts :: Extraction -> (Int, Int)
hclParseErrorCounts ex = foldl add (0, 0) (Map.elems (extractionNodes ex))
  where
    add (f, e) node = case nodeExtra node of
      Just (Object o) | Just (Number x) <- KM.lookup (Key.fromText hclParseErrorsKey) o ->
        (f + 1, e + round x)
      _ -> (f, e)

-- | Kind and Terraform address of a top-level block, by its type and labels
-- ('Nothing': a generic @Block@).
blockAddress :: Text -> [Text] -> Maybe (Text, Text)
blockAddress ty labels = case (ty, labels) of
  ("resource", [t, n]) -> Just ("Resource", t <> "." <> n)
  ("data", [t, n])     -> Just ("DataSource", "data." <> t <> "." <> n)
  ("variable", [n])    -> Just ("Variable", "var." <> n)
  ("output", [n])      -> Just ("Output", "output." <> n)
  ("module", [n])      -> Just ("ModuleCall", "module." <> n)
  ("provider", [p])    -> Just ("Provider", "provider." <> p)
  _                    -> Nothing

-- | A block's type and labels (string labels unquoted).
blockHeader :: TSNodeInfo -> Maybe (Text, [Text])
blockHeader n = case headerParts n of
  (t : ls) | tsnType t == "identifier" -> Just (tsnText t, map labelText ls)
  _ -> Nothing
  where
    labelText l
      | tsnType l == "string_lit" = stripQuotes (tsnText l)
      | otherwise = tsnText l

-- | The children of a block before its body: type identifier and labels.
headerParts :: TSNodeInfo -> [TSNodeInfo]
headerParts n =
  [ c | c <- takeWhile ((/= "block_start") . tsnType) (tsnChildren n)
      , tsnType c `elem` ["identifier", "string_lit"] ]

blockSig :: TSNodeInfo -> Text
blockSig n = normalizeText (T.unwords (map tsnText (headerParts n)))

attributeName :: TSNodeInfo -> Maybe Text
attributeName a = listToMaybe [ tsnText c | c <- named a, tsnType c == "identifier" ]

attributeSig :: TSNodeInfo -> Text
attributeSig = normalizeText . tsnText

stripQuotes :: Text -> Text
stripQuotes t
  | T.length t >= 2, T.head t == '"', T.last t == '"' = T.init (T.tail t)
  | otherwise = t

-- | The Terraform addresses referenced anywhere under a node, in order of
-- appearance, repeats removed. A traversal is a @variable_expr@ followed by
-- its sibling @get_attr@ / @index@ / @splat@ steps (the grammar flattens
-- the hidden @_expr_term@); the address is cut from its leading attribute
-- names: @var.N@, @local.N@, @module.N@, @data.T.N@, else @T.N@ (a
-- resource). The roots @each@, @count@, @path@, @self@ and @terraform@ are
-- meta-arguments and name no block.
expressionReferences :: TSNodeInfo -> [Text]
expressionReferences = nub . go
  where
    go n =
      let cs = tsnChildren n
          here = [ addr | (i, c) <- zip [0 :: Int ..] cs, tsnType c == "variable_expr"
                        , Just addr <- [address c (drop (i + 1) cs)] ]
      in here ++ concatMap go cs
    address v rest = do
      root <- listToMaybe [ tsnText c | c <- named v, tsnType c == "identifier" ]
      let attrs = mapMaybe attrName (takeWhile ((== "get_attr") . tsnType) rest)
      case (root, attrs) of
        (r, _) | r `elem` metaRoots -> Nothing
        ("data", t : n : _) -> Just ("data." <> t <> "." <> n)
        ("data", _) -> Nothing
        (r, a : _) -> Just (r <> "." <> a)
        _ -> Nothing
    attrName g = listToMaybe [ tsnText c | c <- named g, tsnType c == "identifier" ]
    metaRoots = ["each", "count", "path", "self", "terraform"]

-- | One @module@ block's @source@, when it is a plain string literal.
data TerraformModuleSource = TerraformModuleSource
  { tmsName   :: !Text  -- ^ the module block's name
  , tmsSource :: !Text  -- ^ the @source@ string, unquoted, verbatim
  , tmsLine   :: !Int   -- ^ 1-based line of the module block
  } deriving (Eq, Show)

-- | The @module@ blocks of a @.tf@ tree whose @source@ is a string literal
-- (an interpolated source names no fixed module and yields none).
terraformModuleSources :: [TSNodeInfo] -> [TerraformModuleSource]
terraformModuleSources roots =
  [ TerraformModuleSource name src (tsnStartRow b + 1)
  | root <- roots, tsnType root == "config_file", b <- bodyItems root
  , tsnType b == "block", Just b' <- [repairBlock b], Just ("module", [name]) <- [blockHeader b']
  , Just src <- [literalAttribute "source" b'] ]

-- | The value of a block attribute that is a plain, non-empty string literal.
literalAttribute :: Text -> TSNodeInfo -> Maybe Text
literalAttribute name b =
  listToMaybe (mapMaybe valueOf [ a | body <- named b, tsnType body == "body", a <- named body, tsnType a == "attribute" ])
  where
    valueOf a = case named a of
      (k : e : _) | tsnText k == name, tsnType e == "expression" -> literal e
      _ -> Nothing
    literal e = case named e of
      [lv] | tsnType lv == "literal_value", [s] <- named lv, tsnType s == "string_lit" ->
        let v = stripQuotes (tsnText s) in if T.null v then Nothing else Just v
      _ -> Nothing

-- | A local module source: a path starting with @./@ or @../@.
isLocalModuleSource :: Text -> Bool
isLocalModuleSource s = "./" `T.isPrefixOf` s || "../" `T.isPrefixOf` s

containEdge :: NodeId -> NodeId -> Edge
containEdge src tgt = Edge
  { edgeId = EdgeId (src <> "->" <> tgt <> ":contains")
  , edgeSource = src
  , edgeTarget = tgt
  , edgeRelation = Contains
  , edgeConfidence = Confidence 1.0
  , edgeWeight = 1.0
  , edgeExtra = Nothing
  }
