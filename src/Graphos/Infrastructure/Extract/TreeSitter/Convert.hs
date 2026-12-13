-- | Convert tree-sitter AST nodes into Graphos domain types.
-- Pure conversion — no IO.
--
-- Node identity (D1) is derived from the file path, the node kind and the
-- declared identifier:
--
--   * id          = `<dirHash>_<stem>_<kind>:<identifier>`
--   * label       = identifier (file name for modules, resolved specifier for
--                   imports / re-exports)
--   * signature   = normalized declaration text under the truncation budget
--
-- Identifier-less wrapper nodes (`export_statement`, `decorated_definition`)
-- are suppressed; their inner declaration is emitted once and flagged
-- exported. See the `extraction-quality` / `identifier-resolution` specs.
{-# LANGUAGE OverloadedStrings #-}
module Graphos.Infrastructure.Extract.TreeSitter.Convert
  ( tsNodesToExtraction
  , tsNodesToExtractionWith
  , CallBindings(..)
  , ScopedBindings(..)
  , noCallBindings
  , makeNodeId
  , makeNode
  , tsNodeLabel
  , tsNodeSignature
  , nodeIdentifier
  , definitionTypes
  , structureTypes
  , apiSurfaceTypes
  , wrapperTypes
  , importExportTypes
  , implementationDetailTypes
  , functionBoundaryTypes
  , normalizeTree
    ) where

import Data.Char (isAlpha, toLower)
import Data.List (sortBy, groupBy, sortOn)
import Data.Ord (comparing)
import Data.Text (Text)
import qualified Data.Text as T
import Data.Text.Short (fromText, toText)
import Data.Maybe (catMaybes, fromMaybe, isJust, isNothing, mapMaybe, listToMaybe)
import Data.Aeson (object, (.=), Value(..), toJSON)
import qualified Data.Aeson.Key as Key
import qualified Data.Aeson.KeyMap as KM
import Data.Word (Word64)
import System.FilePath (takeFileName, takeExtension)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import Graphos.Domain.Config (Granularity(..))
import Graphos.Domain.Types
  ( Node(..), Edge(..), Extraction(..), extractionFromLists, PendingCall(..), PendingScope(..)
  , NodeId, FileType(..), Relation(..), Confidence(..), EdgeId(..)
  , bitNodeKind, bitNodeLineStart, bitNodeLineEnd
  , bitNodeSignature, bitNodeExtra )
import Data.Bits ((.|.))
import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( TSNodeInfo(..), SourceFile(..), mkSourceFile
  , normalizeText, makeNodeId, sourceFilePathStr
  , extractIdentifier, defaultTruncationBudget, truncateText, truncateWithElision , nodeIdentityBudget
  , childByField, childrenByField )
import Graphos.Infrastructure.Extract.TreeSitter.Resolver (resolveImport)
import Graphos.Infrastructure.Extract.TreeSitter.Terraform (isHclTree, hclExtraction)
import Graphos.Infrastructure.Extract.TreeSitter.Reshape
  ( reshapedTypes, reshapedBoundaryTypes, reshapedImportType, reshapedKind, isAbsoluteSpec )
import Graphos.Infrastructure.Extract.TreeSitter.Shape
  ( ShapeFamily(..), bindingShape, shapeFamilyOf
  , cConstantDeclaratorType, cVariableDeclaratorType, cDeclaredTypeType )

-- ───────────────────────────────────────────────
-- Whitelisted AST types (unchanged tiers)
-- ───────────────────────────────────────────────

-- | Tier 1 — file/module structure. Emitted at every granularity level.
structureTypes :: [String]
structureTypes =
  [ "module", "program", "source_file", "translation_unit"
  , "compilation_unit"      -- C#, Scala
  , "source"                -- Elixir
  , "source_code"           -- Nix
  , "chunk"                 -- Lua
  , "package_clause"        -- Go
  , "mod_item"              -- Rust
  , "document"              -- JSON
  ]

-- | Tier 2 — API surface: definitions visible from outside a function body.
-- Emitted at 'GranularityFunction' and 'GranularityFine'.
apiSurfaceTypes :: [String]
apiSurfaceTypes =
  [ "function_declaration", "function_definition", "function"
  , "method_declaration", "method_definition"
  , "class_declaration", "class_definition", "class"
  , "interface_declaration", "interface_definition", "interface"
  , "type_declaration", "type_alias_declaration", "type_definition"
  , "type_alias", "type_item"
  -- `type_identifier` deliberately excluded (AVI-1440 /
  -- extraction-semantic-enrichment): it is a bare type *reference* in a
  -- method/field/param type position; the few declarations whose own name is
  -- a `type_identifier` (e.g. TS `interface`/`type`) are identified via their
  -- wrapping `interface_declaration`/`type_alias_declaration` node, never via
  -- this bare node type itself.
  , "enum_declaration", "enum_definition", "enum"
  , "enum_item"
  , "variable_declaration", "lexical_declaration", "variable_declarator"
  , "var_declaration"
  , "const_declaration", "const_item"
  , "let_declaration"
  , "import_declaration", "import_statement", "import_from_statement"
  , importCallType, exportFromType  -- JS/TS require(…), import(…), export … from (normalizeTree)
  , "export_statement", "export_default_declaration"
  , "property_signature", "property_definition", "property_declaration"
  , "arrow_function", "generator_function_declaration"

  , "constructor", "field_declaration"
  , "trait", "trait_item", "impl_block", "impl_item"
  , "data_type", "new_type", "type_synonym"
  , "decorated_definition"
  , "namespace_definition", "namespace"
  , "class_specifier", "struct_specifier"
  , "method"
  , "singleton_method"
  , "create_table", "create_index"
  , "create_table_stmt", "create_index_stmt"
  , "create_table_statement", "create_index_statement"
  , "preproc_include"
     -- Rust

  , "function_item", "struct_item", "use_declaration"
  , "static_item", "extern_item", "attribute_item"
     -- Haskell
  , "declarations", "instance_declaration", "pattern_declaration", "type_signature"
     -- C# / PHP / Perl (AVI-1765) — node names verified against
     -- vendored parser.c (ABI 11) and tree-sitter-php 0.5.0.2 vendor/src/parser.c.
     -- C#: record_declaration does NOT exist in ABI 11 grammar (grep 0 hits);
     --      records were added after vendored revision. Not claimed.
  , "namespace_declaration"       -- C#: namespace N { } (parser.c: "namespace_declaration")
  , "using_directive"             -- C#: using System;   (parser.c: "using_directive")
  , "constructor_declaration"     -- C#: ctor            (parser.c: "constructor_declaration")
  , "destructor_declaration"      -- C#: ~T()            (parser.c: "destructor_declaration")
  , "struct_declaration"          -- C#: struct S { }    (parser.c: "struct_declaration")
  , "delegate_declaration"        -- C#                  (parser.c: "delegate_declaration")
  , "enum_member_declaration"     -- C# enum member      (parser.c: "enum_member_declaration")
  , "trait_declaration"           -- PHP: trait T { }    (tree-sitter-php: "trait_declaration")
  , "namespace_use_declaration"   -- PHP: use Foo\Bar;
  , "include_expression"          -- PHP: include 'f.php' — the import forms are
  , "include_once_expression"     --      expressions, nested in an
  , "require_expression"          --      expression_statement, so they are
  , "require_once_expression"     --      whitelisted in their own right
  , "subroutine"                  -- Perl: anonymous `sub { }` (a named `sub f { }`
                                  --       parses as "function_definition")
  , "package_statement"           -- Perl: package Foo;  (parser.c: "package_statement")
  , "use_no_statement"            -- Perl: use Foo; / no Foo; (parser.c: "use_no_statement")
  , "use_constant_statement"      -- Perl: use constant PI => 3;
  , "use_parent_statement"        -- Perl: use parent 'Base'; (parser.c: "use_parent_statement")
  , "require_statement"           -- Perl: require Foo::Bar; (a quoted `require 'x'`
                                  --       does not parse at this ABI)
     -- C / C++ (tree-sitter-missing-grammars): a specifier with a body; the
     -- body-less reference (`struct item *p`) is renamed by 'normalizeTree'
  , "enum_specifier", "union_specifier"
     -- C / C++ (declaration-symbol-shapes): a file- or namespace-level
     -- `init_declarator`, renamed by 'normalizeTree'
  , cConstantDeclaratorType, cVariableDeclaratorType
     -- C / C++ (c-declaration-prototypes): a file- or namespace-level
     -- function prototype, renamed by 'normalizeTree'
  , cFunctionDeclaratorType
     -- Scala (vendored tree-sitter-scala 211bb72, node-types.json)
  , "object_definition", "trait_definition"
     -- Elixir: `call` nodes renamed by 'normalizeTree'
  ] ++ elixirDefinitionTypes
     -- Nix, Lua, Zig, Julia, Swift, Dart, Objective-C, PowerShell: the
     -- synthetic definitions of "Graphos.Infrastructure.Extract.TreeSitter.Reshape"
    ++ map fst reshapedTypes

importExportTypes :: [String]
importExportTypes =
  [ "import_declaration", "import_statement", "import_from_statement"
  , importCallType, exportFromType
  , "export_statement", "export_default_declaration"
  , "using_directive"             -- C#: using System;
  , "use_no_statement"            -- Perl: use Foo; (see apiSurfaceTypes comment)
  , "use_constant_statement"      -- Perl: use constant PI => 3;
  , "use_parent_statement"        -- Perl: use parent 'Base';
  , "require_statement"           -- Perl: require Foo::Bar;
  , "include_expression"          -- PHP: include 'file.php' (tree-sitter-php: "include_expression")
  , "include_once_expression"     -- PHP: include_once 'file.php'
  , "require_expression"          -- PHP: require 'file.php' (tree-sitter-php: "require_expression")
  , "require_once_expression"     -- PHP: require_once 'file.php'
  , "namespace_use_declaration"   -- PHP: use Foo\Bar;
  , reshapedImportType            -- Reshape: specifier in its first child
  ]

-- | Tier 3 — implementation detail: statements, parameters, locals, JSON
-- values. Emitted only at 'GranularityFine'.
implementationDetailTypes :: [String]
implementationDetailTypes =
  [ "decorator"
  , "expression_statement", "assignment", "augmented_assignment"
  , "return_statement", "parameter", "default_parameter", "typed_parameter"
  , "for_statement", "while_statement", "if_statement"
  , "with_statement", "try_statement", "except_clause"
  , "select", "select_stmt", "select_statement"
     -- JSON values: every pair/object/array of every JSON file
  , "object", "array", "pair"
  ]

-- | AST types that delimit a function body. At 'GranularityFunction' the
-- walker does not descend past these, making function bodies opaque.
functionBoundaryTypes :: [String]
functionBoundaryTypes =
  [ "function_declaration", "function_definition", "function"
  , "method_declaration", "method_definition"
  , "arrow_function", "generator_function_declaration"
  , "constructor"
  , "function_item"       -- Rust
  , "subroutine"                  -- Perl: anonymous sub
  , "use_no_statement"            -- Perl
  , "use_constant_statement"      -- Perl
  , "use_parent_statement"        -- Perl
  , "require_statement"           -- Perl
  , "constructor_declaration"     -- C#
  , elixirFunctionType            -- Elixir: def / defp / defmacro (see 'normalizeTree')
  , "method", "singleton_method"  -- Ruby (node-types.json: distinct from
                                  -- "method_declaration"/"method_definition";
                                  -- omitted here made every Ruby call's
                                  -- enclosing scope resolve to the module
                                  -- instead of the method — extraction-semantic-enrichment)
  ] ++ reshapedBoundaryTypes      -- Reshape: functions, methods, constructors, macros

-- | AST types that carry no identifier of their own and must never be emitted
-- as a node in their own right. Their single inner declaration is emitted
-- once (flagged exported); callers recurse through them unchanged.
wrapperTypes :: [String]
wrapperTypes = [ "export_statement", "decorated_definition" ]

-- | Declaration lists (`const a = 1, b = 2`, `var x`): the names live on
-- their declarators, which are emitted themselves.
declarationListTypes :: [String]
declarationListTypes = [ "lexical_declaration", "variable_declaration" ]

-- | A node that is never emitted and whose children are walked in its place:
-- a wrapper, or a declaration list with no identifier of its own (emitting
-- it would duplicate its declarators under an id with no name).
isTransparent :: TSNodeInfo -> Bool
isTransparent n =
  tsnType n `elem` wrapperTypes
  || (tsnType n `elem` declarationListTypes && isNothing (extractIdentifier n))

-- | Identifier of a definition that has no name of its own (an arrow
-- function passed as an argument, an anonymous class). The id keeps the
-- file prefix (`<dirHash>_<stem>_<kind>:anonymous`), and in-file repeats take
-- the usual `#L<line>` suffix.
anonymousIdentifier :: Text
anonymousIdentifier = "anonymous"

-- | Identifier an emitted definition's id is built from: its own, or
-- 'anonymousIdentifier' (the label keeps the declaration text).
emittedIdentifier :: SourceFile -> Granularity -> TSNodeInfo -> Text
emittedIdentifier sf gran node = fromMaybe anonymousIdentifier (nodeIdentifier sf gran node)

-- | AST types whose identifier is the file name rather than a declared name.
moduleTypes :: [String]
moduleTypes =
  [ "module", "program", "source_file", "translation_unit"
  , "compilation_unit"
  , "source"            -- Elixir
  , "source_code"       -- Nix
  , "chunk"             -- Lua
  , "package_clause", "mod_item"
  -- A YAML/JSON `document` *is* its file, so it names itself after the file
  -- like any other root. Without this it has no identifier child, so every
  -- YAML and JSON file in a corpus shared the node id "" and collapsed into
  -- a single surviving node (AVI-1765).
  , "document"
  ]

-- | All node types that can represent definitions (fine level).
definitionTypes :: [String]
definitionTypes = structureTypes ++ apiSurfaceTypes ++ implementationDetailTypes

-- | Whitelist for a granularity level.
typesFor :: Granularity -> [String]
typesFor GranularityFunction = structureTypes ++ apiSurfaceTypes
typesFor GranularityFine     = definitionTypes
typesFor GranularityFile     = structureTypes

-- | Whether to recurse into a node's children at the given level.
-- @isDef@ tells whether the current node was emitted as a definition.
descendInto :: Granularity -> Bool -> TSNodeInfo -> Bool
descendInto GranularityFile     _     _    = False
descendInto GranularityFunction isDef node =
  not (isDef && tsnType node `elem` functionBoundaryTypes)
descendInto GranularityFine     _     _    = True

-- ───────────────────────────────────────────────
-- Identifier, label, signature (D1 / labels)
-- ───────────────────────────────────────────────

-- | The identifier component shared by a node's id and its label:
--
--   * module nodes        — the file stem
--   * import / re-export  — the resolved specifier
--   * everything else     — the first named identifier-class child
nodeIdentifier :: SourceFile -> Granularity -> TSNodeInfo -> Maybe Text
nodeIdentifier sf _ node =
  case tsnType node of
    t | t `elem` moduleTypes       -> Just (truncateText defaultTruncationBudget (T.pack (takeFileName (sourceFilePathStr sf))))
      | t `elem` importExportTypes ->
          Just (truncateText defaultTruncationBudget
                  (fromMaybe (resolverOwnedLabel node) (extractSpecifier sf node)))
      | otherwise                  -> fmap (truncateText defaultTruncationBudget) (extractIdentifier node)

-- | Label for an import whose edge belongs to a repository-context resolver
-- ("Graphos.Infrastructure.Extract.TreeSitter.Imports"), not to
-- 'importPartsFor': the specifier is unquoted, so 'extractSpecifier'
-- deliberately yields nothing (emitting an edge here would duplicate the
-- resolver's), but the node still needs a label instead of the empty string.
resolverOwnedLabel :: TSNodeInfo -> Text
resolverOwnedLabel node
  | tsnType node `elem` resolverOwnedImportTypes =
      fromMaybe "" (bareSpecifier (normalizeText (tsnText node)))
  | otherwise = ""

-- | Java and Kotlin @import a.b.C;@ — resolved in Imports.hs.
resolverOwnedImportTypes :: [String]
resolverOwnedImportTypes = ["import_declaration"]

-- | Display label for a node: its identifier (falling back to the normalized
-- node text when no identifier resolves).
tsNodeLabel :: SourceFile -> Granularity -> TSNodeInfo -> Text
tsNodeLabel sf gran node =
  fromMaybe (normalizeText (tsnText node)) (nodeIdentifier sf gran node)

-- | Normalized declaration text stored in `nodeSignature`:
--
--   * module nodes        — 'Nothing' (a module node carries no signature)
--   * import / re-export  — the normalized declaration with the trailing
--                           `from '<specifier>'` clause preserved, eliding the
--                           middle only when it exceeds the budget
--   * everything else     — the normalized declaration, elided in the middle
--                           only when it exceeds the budget
tsNodeSignature :: SourceFile -> Granularity -> Int -> TSNodeInfo -> Maybe Text
tsNodeSignature _sf _gran budget node =
  case tsnType node of
    t | t `elem` moduleTypes -> Nothing
      | t `elem` importExportTypes ->
          Just $ sigWithTail budget (normalizeText (tsnText node))
               (extractImportTail (tsnText node))
      | otherwise ->
          let norm = T.stripEnd (headerOnly node (normalizeText (tsnText node)))
          in if T.length norm <= budget then Just norm
               else Just (truncateText budget norm)
  where
    sigWithTail :: Int -> Text -> Text -> Text
    sigWithTail b raw tailText
      | T.length raw <= b = raw
      | T.null tailText   = truncateWithElision b raw raw
      | otherwise         = truncateWithElision b raw tailText

-- | Truncate a normalized declaration's text to its *header* — up to (not
-- including) its body — for any grammar whose body is reachable via the
-- `body` field (java, python, typescript, go, rust, php, c/cpp all expose
-- one). Keeps annotations/decorators/modifiers/name/params/return type in
-- the signature while dropping the body text that used to swallow the
-- truncation budget. Falls back to the full text when no `body` field is
-- present — notably Ruby's `method`/`singleton_method`, whose statements are
-- direct, field-less children rather than a single body node (verified via
-- node-types.json; no reliable field-free truncation point exists there).
headerOnly :: TSNodeInfo -> Text -> Text
headerOnly node norm =
  case childByField "body" node of
    Just bodyField ->
      let bodyNorm = normalizeText (tsnText bodyField)
      in if T.null bodyNorm then norm else fst (T.breakOn bodyNorm norm)
    Nothing -> norm

-- | Extract the trailing `from '<specifier>'` clause of an import declaration
-- for signature preservation. Returns "" when absent.
extractImportTail :: Text -> Text
extractImportTail t =
  let norm = normalizeText t
      (_, tailClause) = T.breakOn "from " norm
  in if T.null tailClause then "" else tailClause

-- | Resolve the module specifier carried by an import-like declaration.
--
-- Prefers the declaration's string-literal child (the structured form the
-- `import-resolution` spec requires); falls back to the last quoted token in
-- the node text for fixtures that carry no children, then to the unquoted
-- form used by 'bareSpecifierTypes'. Never scans arbitrary text for the
-- `from ` keyword, so template literals inside a body yield nothing.
extractSpecifier :: SourceFile -> TSNodeInfo -> Maybe Text
extractSpecifier _ node
  | tsnType node `notElem` importExportTypes = Nothing
  | otherwise =
  case findStringLiteral (tsnChildren node) of
    Just s -> Just (stripQuotes (T.strip s))
    Nothing ->
      let t = normalizeText (tsnText node)
      in case lastQuoted t of
           Just q -> Just (stripQuotes (T.strip q))
           Nothing
             | tsnType node `elem` bareSpecifierTypes -> bareSpecifier t
             | otherwise -> Nothing

-- | Import forms whose grammar writes the specifier unquoted (AVI-1765):
-- C# @using System.Text;@, PHP @use Foo\Bar;@, Perl @use Foo;@. Without a
-- specifier these nodes are emitted as @Import@ nodes with no @imports@
-- edge, which the `import-resolution` spec forbids.
bareSpecifierTypes :: [String]
bareSpecifierTypes =
  [ "using_directive"             -- C#
  , "namespace_use_declaration"   -- PHP
  , "use_no_statement"            -- Perl
  , "use_constant_statement"      -- Perl
  , "use_parent_statement"        -- Perl
  , "require_statement"           -- Perl
  ]

-- | Import-like forms that bring a module in rather than re-export it.
-- Everything else in 'importExportTypes' is a re-export (TypeScript
-- @export ... from@).
plainImportTypes :: [String]
plainImportTypes =
  [ "import_declaration", "import_statement", "import_from_statement", importCallType
  , "include_expression", "include_once_expression"
  , "require_expression", "require_once_expression"
  , reshapedImportType
  ] ++ bareSpecifierTypes

-- | Specifier of an unquoted import: drop the leading keyword and its
-- modifiers (@static@, @function@, @const@), follow a C# alias directive
-- (@using Alias = Namespace.Type;@) to its right-hand side, and keep the
-- dotted / backslashed path up to an alias, a group brace or the terminator.
bareSpecifier :: Text -> Maybe Text
bareSpecifier raw =
  case afterAlias (dropWhile isKeyword (T.words (T.map unSemi raw))) of
    (w : _) | let s = trimSeps (T.takeWhile (`notElem` ("{(,=" :: String)) w)
            , startsIdent s -> Just s
    _ -> Nothing
  where
    unSemi c = if c == ';' then ' ' else c
    isKeyword w = T.toLower w `elem`
      [ "use", "no", "using", "require", "include", "import"
      , "static", "function", "const", "global" ]
    afterAlias ws = case break (== "=") ws of
      (_, _ : rhs@(_ : _)) -> rhs
      _                    -> ws
    trimSeps = T.dropWhileEnd (`elem` ("\\.:" :: String))
    startsIdent s = case T.uncons s of
      Just (c, _) -> isAlpha c || c == '_' || c == '\\'
      Nothing     -> False

-- | First named child whose type names a string literal.
findStringLiteral :: [TSNodeInfo] -> Maybe Text
findStringLiteral = go
  where
    isStringType ty = any (`T.isPrefixOf` T.toLower (T.pack ty))
                      [ "string", "simple_string", "quote", "fragment" ]
    go [] = Nothing
    go (c : cs)
      | tsnIsNamed c && isStringType (tsnType c) = Just (tsnText c)
      | otherwise = go cs

-- | The last single- or double-quoted token in a declaration (backticks are
-- excluded: they denote template literals, never module specifiers).
lastQuoted :: Text -> Maybe Text
lastQuoted t =
  case T.unsnoc t of
    Just (_, q) | q == '\'' || q == '"' ->
      let headPart = T.init t
          prev = lastQuoteIdx q headPart
      in case prev of
           Just j  -> Just (T.drop j t)
           Nothing -> Nothing
    _ -> Nothing

-- | Strip matching surrounding single / double quotes from a specifier.
stripQuotes :: Text -> Text
stripQuotes t0
  | T.null t0 = t0
  | h `elem` qs && T.last t0 `elem` qs && T.length t0 >= 2 = T.init (T.tail t0)
  | h `elem` qs = T.tail t0
  | otherwise = t0
  where
    h = T.head t0
    qs :: [Char]
    qs = "'\""

-- ───────────────────────────────────────────────
-- Node identity (new layout)
-- ───────────────────────────────────────────────

-- ───────────────────────────────────────────────
makeNode :: FilePath -> TSNodeInfo -> Node
makeNode filePath node =
  let sf = mkSourceFile filePath ""
      kindText = T.pack (tsTypeToKind (tsnType node))
      kind = fromText kindText
      line = tsnStartRow node + 1
      rawIdent = fromMaybe (normalizeText (tsnText node)) (extractIdentifier node)
      identText = normalizeText rawIdent
      ident = truncateText (nodeIdentityBudget - 3) identText
      declText = normalizeText (tsnText node)
      isModuleNode = tsTypeToKind (tsnType node) == "Module"
      isImportExport = tsnType node `elem` importExportTypes
      sigText
        | isModuleNode = Nothing
        | isImportExport = Just (truncateWithElision defaultTruncationBudget declText (extractImportTail declText))
        | otherwise = Just (truncateText defaultTruncationBudget declText)
  in Node
       { nodeId           = makeNodeId sf kindText ident
       , nodeLabel        = fromText ident
       , nodeFileType     = CodeFile
       , nodeSourceFile   = fromText (T.pack filePath)
       , nodeSource       = Nothing
       , nodeLineStart    = Just line
       , nodeLineEnd      = Just (tsnEndRow node + 1)
       , nodeSignature    = fmap fromText sigText
       , nodeCommunityId  = Nothing
       , nodeDegree       = Nothing
       , nodeIsBridge     = Nothing
       , nodeExtra        = Nothing
       , nodeKind         = Just kind
       , nodePresentBits  = bitNodeLineStart .|. bitNodeLineEnd .|. bitNodeKind .|.
                             if isJust sigText then bitNodeSignature else 0
       }

-- Two-phase traversal: collect raw nodes, then resolve collisions
-- ───────────────────────────────────────────────

-- | A node candidate with its base id, before collision resolution.
data RawNode = RawNode
  { rnNode     :: Node            -- nodeId = base id (replaced after resolution)
  , rnBaseId   :: NodeId
  , rnLine     :: Int             -- start row (0-based) for `#L` suffix
  , rnCol      :: Int             -- start column (0-based): tells apart two
                                  -- nodes of one base id on one line
  , rnBare     :: Bool            -- a C/C++ declarator without initialiser
                                  -- (c-declaration-prototypes): yields its
                                  -- plain id to a definition of its base id
  }

-- | A containment edge referencing a (base id, start line) key for both
-- source and target — the same key 'resolveCollisions' disambiguates
-- duplicate base ids by, so two sibling overloads sharing a base id each
-- keep their own distinct containment edge instead of collapsing onto
-- whichever overload happens to resolve last.
data ContainEdge = ContainEdge { ceSource :: (NodeId, Int), ceTarget :: (NodeId, Int) }

-- | A resolved import target used to materialize an edge endpoint node.
data ImportTarget = ImportTarget
  { itPath       :: FilePath      -- resolved path (or "external:...")
  , itName       :: Text          -- resolved name
  , itIsReExport :: Bool
  }

-- | Accumulator threaded through a single tree traversal.
type Acc = ([RawNode], [ContainEdge], [((NodeId, Int), ImportTarget)])

-- | Convert tree-sitter AST nodes into an Extraction at a given granularity.
--
-- Phase 1 walks the tree collecting raw node candidates plus containment and
-- import edges (keyed by base id + start line). Phase 2 resolves in-file
-- base-id collisions to assign final ids, then threads those final ids
-- through every edge so that `contains` endpoints equal the exact emitted
-- node ids — disambiguated per (base id, line) so overloaded siblings each
-- keep their own edge instead of one silently shadowing the other.
tsNodesToExtraction :: SourceFile -> Granularity -> Int -> [TSNodeInfo] -> Extraction
tsNodesToExtraction = tsNodesToExtractionWith noCallBindings

-- | 'tsNodesToExtraction' with the import bindings a repository-aware
-- resolver found for the file ('CallBindings'), so a call to an imported
-- name gets its @calls@ edge to the imported module node and a pending call
-- record, exactly as a TypeScript import binding does. The module nodes the
-- bindings name are not added here: the caller adds them with the file's
-- @imports@ edges (@Imports.withImportEdges@).
tsNodesToExtractionWith :: CallBindings -> SourceFile -> Granularity -> Int -> [TSNodeInfo] -> Extraction
tsNodesToExtractionWith bindings sf gran budget rawRoots
  -- HCL names and kinds its generic `block` nodes from their type and
  -- labels (terraform-hcl-extraction)
  | isHclTree rawRoots = hclExtraction sf gran budget rawRoots
  | otherwise =
  let nodes = withImportCalls sf (map normalizeTree rawRoots)
      (rawsAll, containsAll, imports) =
        foldr (\n (r, c, i) ->
          let (ns, ces, ies) = traverseNode sf gran budget Nothing False n
          in (r ++ ns, c ++ ces, i ++ ies)) ([], [], []) nodes

      -- C/C++ declaration marks and parameter signatures
      -- (c-declaration-prototypes), keyed by (base id, row, column): a
      -- declaration and a definition of one name can share a line
      -- (`int g(int); int g(int a) { … }`). Empty for every other language.
      cDefs = [ (n, bid) | any ((== "translation_unit") . tsnType) nodes
                         , n <- concatMap (allDefinitions gran) nodes
                         , Just bid <- [definitionBaseId sf gran n] ]
      markMap = Map.fromList
        [ ((bid, tsnStartRow n, tsnStartCol n), marks)
        | (n, bid) <- cDefs, let marks = cDeclarationMarks n, not (null marks) ]
      -- C has no overloads, and attribute macros in parameter lists
      -- (`__unused int fd`) differ between a prototype and its definition:
      -- parameter lists only tell C++ overloads apart.
      paramsMap = Map.fromList
        [ ((bid, tsnStartRow n, tsnStartCol n), ps)
        | map toLower (takeExtension (sourceFilePathStr sf)) /= ".c"
        , (n, bid) <- cDefs, Just ps <- [cParameterSignature n] ]
      -- D3: a declaration of a name the file defines (a forward
      -- declaration), or repeating an earlier declaration, is not emitted,
      -- so a file never holds two nodes of one name, kind family, scope and
      -- parameter list.
      dropped = forwardDeclarations markMap paramsMap rawsAll
      -- A non-empty parameter list is also written to `extra.parameters`,
      -- so the link pass does not link C++ overloads that differ.
      exportedMarks = Map.unionWith (++) markMap
        (Map.fromList [ (k, [("parameters", String ps)]) | (k, ps) <- Map.toList paramsMap, not (T.null ps) ])
      raws = [ r | r <- rawsAll, not (Set.member (rawKey r) dropped) ]
      -- A dropped node takes its `contains` edge with it, unless a kept node
      -- of the same (base id, row) key shares that edge.
      keptRowKeys = Set.fromList [ (rnBaseId r, rnLine r) | r <- raws ]
      droppedRowKeys = Set.fromList [ (b, l) | (b, l, _) <- Set.toList dropped ]
                       `Set.difference` keptRowKeys
      contains = [ e | e <- containsAll, not (Set.member (ceTarget e) droppedRowKeys) ]

      -- Phase 2: resolve per-file collisions → (RawNode, finalId)
      resolved = resolveCollisions sf raws
      -- Text-keyed map: last-base-id-instance-wins. Used only where an exact
      -- per-instance key isn't available (call-edge resolution is already
      -- best-effort/name-based, so this ambiguity is accepted there).
      -- A C/C++ declarator without initialiser comes first, so a
      -- definition of the same base id wins the name (c-declaration-prototypes).
      idAt     = Map.fromList [ (rnBaseId r, fid) | (r, fid) <- sortOn (not . rnBare . fst) resolved ]
      remap x  = case Map.lookup x idAt of Just f -> f; Nothing -> x
      -- (base id, line)-keyed map: exact per-instance resolution, used for
      -- `contains`/`imports` so duplicate base ids never collide.
      idAt2    = Map.fromList [ ((rnBaseId r, rnLine r), fid) | (r, fid) <- resolved ]
      remap2 (bid, ln) = case Map.lookup (bid, ln) idAt2 of Just f -> f; Nothing -> bid
      -- Annotations (extraction-semantic-enrichment): keyed by the same
      -- (base id, line) pair as the collision-safe remaps above, so a node's
      -- annotations attach to the exact raw node they were collected from.
      annMap = Map.fromList
        [ ((bid, tsnStartRow n), anns)
        | (n, anns) <- concatMap (definitionsWithAnnotations gran) nodes
        , not (null anns)
        , Just bid <- [definitionBaseId sf gran n] ]
      -- Notable strings (extraction-semantic-enrichment): canonical env/
      -- config/topic nodes, added to the node set before 'nodeIds' is
      -- computed so their reference edges validate like any other edge.
      -- Shapes of module-level constants and variables
      -- (declaration-symbol-shapes), keyed like 'annMap'.
      shapeMap = Map.fromList
        [ ((bid, tsnStartRow n, tsnStartCol n), shape)
        | n <- concatMap (moduleLevelBindings gran) nodes
        , let shape = bindingShape n
        , not (null shape)
        , let bid = makeNodeId sf (T.pack (tsTypeToKind (tsnType n))) (emittedIdentifier sf gran n) ]
      notables = notableTriples sf gran nodes
      graphNodes = [ rnFinalNode annMap shapeMap exportedMarks r fid | (r, fid) <- resolved ]
                 ++ importTargetNodes sf [ t | (_src, t) <- imports ]
                 ++ notableNodes notables
      nodeIds = Set.fromList (map nodeId graphNodes)
      -- Module nodes named by the resolver's bindings: added with the
      -- file's import edges, after this conversion.
      boundModules = Set.fromList $
        map fst (Map.elems (cbNames bindings)) ++ Map.elems (cbModules bindings)
        ++ concat [ map fst (Map.elems (sbNames sb)) ++ Map.elems (sbModules sb) | sb <- cbScoped bindings ]
      -- one walk over the call sites gives both the resolved calls and the
      -- unbound ones (c-declaration-prototypes D5)
      calls = callResolutions bindings sf gran nodes
      callTriples = [ (s', t', orig)
                    | (s, _, _, Just (t, orig)) <- calls
                    , let s' = remap2 s
                    , let t' = remap t
                    , s' `Set.member` nodeIds
                    , t' `Set.member` nodeIds || t' `Set.member` boundModules ]
      callEdges = [ mkCallEdge s' t' | (s', t', _) <- callTriples ]
      -- c-declaration-prototypes D5: in a C/C++ file, an unqualified call
      -- to a name the file neither defines nor binds is looked up through
      -- the file's includes by the build stage; no edge yet.
      moduleIds = [ remap2 (bid, tsnStartRow r)
                  | r <- nodes, tsnType r == "translation_unit"
                  , Just bid <- [definitionBaseId sf gran r] ]
      includeCalls =
        [ PendingCall s' m callee [] Nothing ScopeIncludes
        | m : _ <- [filter (`Set.member` nodeIds) moduleIds]
        , (s, callee) <- Set.toList (Set.fromList [ (s0, c) | (s0, c, False, Nothing) <- calls ])
        , let s' = remap2 s
        , s' `Set.member` nodeIds ]
      pendingCalls = Set.toList $ Set.fromList $
        [ PendingCall s' t' name [] Nothing ScopeImport | (s', t', Just name) <- callTriples ]
        ++ includeCalls
      annRefEdges = [ mkReferencesEdge 1.0 s' tid
                    | (srcKey, tid) <- annotationRefPairs sf gran nodes
                    , let s' = remap2 srcKey
                    , s' `Set.member` nodeIds, tid `Set.member` nodeIds ]
      notableRefEdges = [ mkReferencesEdge 0.9 s' (notablePrefix kind <> name)
                        | (srcKey, kind, name) <- notables
                        , let s' = remap2 srcKey
                        , s' `Set.member` nodeIds ]
      edges = [ mkContainEdge (remap2 (ceSource e)) (remap2 (ceTarget e))
              | e <- contains ]
            ++ [ mkImportEdge sf (remap2 src) tgt | (src, tgt) <- imports ]
            ++ callEdges
            ++ annRefEdges
            ++ notableRefEdges
  in (extractionFromLists graphNodes edges) { extractionPendingCalls = pendingCalls }

-- | Given a file's raw nodes, assign each a final id: the first occurrence
-- (by ascending start line) of a base id keeps the plain base id; every
-- subsequent occurrence carries `#L<line>`. Deterministic and independent of
-- display labels.
resolveCollisions :: SourceFile -> [RawNode] -> [(RawNode, NodeId)]
resolveCollisions _sf raws =
  concatMap resolveGroup
    (groupBy (\a b -> rnBaseId a == rnBaseId b) (sortBy (comparing rnBaseId) raws))
  where
    resolveGroup rs =
      -- A C/C++ declarator without initialiser sorts after every other
      -- node, so a definition of its base id keeps the plain id
      -- (c-declaration-prototypes); no other node has the flag.
      let sorted = sortBy (comparing (\r -> (rnBare r, rnLine r, rnCol r))) rs
          go [] = []
          go (r : rest)
            | null rest  = [ (r, rnBaseId r) ]
            | otherwise  = ( r, rnBaseId r ) : suffixed Set.empty rest
          -- `#L<line>`; a C/C++ declarator without initialiser whose line
          -- suffix an earlier node of the group already took (two overload
          -- prototypes on one line) also gets `C<column>`. No other node
          -- changes, so every id emitted before stays byte-identical.
          suffixed _ [] = []
          suffixed used (r' : more) =
            let lineId = rnBaseId r' <> "#L" <> T.pack (show (rnLine r'))
                fid | rnBare r' && Set.member (rnLine r') used = lineId <> "C" <> T.pack (show (rnCol r'))
                    | otherwise = lineId
            in (r', fid) : suffixed (Set.insert (rnLine r') used) more
      in go sorted

-- ───────────────────────────────────────────────
-- Traversal
-- ───────────────────────────────────────────────

-- | Walk one node and its (descendable) children.
--
-- @parentEmitted@ is the (base id, start line) of the nearest ancestor that
-- was emitted as a node — the line disambiguates which exact instance of a
-- possibly-duplicated base id is the parent, so two sibling overloads never
-- shadow each other's containment edge. It threads unchanged through
-- suppressed wrappers so an inner declaration keeps its containment edge
-- from the same ancestor. @isExported@ records whether the node lies within
-- a suppressed `export` / `@decorator` chain and is flagged on the emitted
-- node.
traverseNode :: SourceFile -> Granularity -> Int -> Maybe (NodeId, Int) -> Bool -> TSNodeInfo
             -> ([RawNode], [ContainEdge], [((NodeId, Int), ImportTarget)])
traverseNode sf gran budget parentEmitted isExported node =
  let tType   = tsnType node
      isDef   = tType `elem` typesFor gran && tsnIsNamed node
      kind    = T.pack (tsTypeToKind tType)
      baseId  = makeNodeId sf kind (emittedIdentifier sf gran node)
      thisLine = tsnStartRow node
      sig     = tsNodeSignature sf gran budget node
      marker  = if isExported then Just (object ["exported" .= (True :: Bool)]) else Nothing
      parentKey = fromMaybe ("", 0) parentEmitted
      containEdge = [ ContainEdge pk (baseId, thisLine) | Just pk <- [parentEmitted] ]
      childAcc = if descendInto gran True node
                 then foldChildren sf gran budget (Just (baseId, thisLine)) False (tsnChildren node)
                 else ([], [], [])
      (csns, cces, cims) = childAcc
  in if not isDef || isTransparent node
        -- Suppress wrappers and non-definition nodes; recurse unchanged.
        then foldChildren sf gran budget parentEmitted
               (isExported || tType `elem` wrapperTypes)
               (tsnChildren node)
        else
          let emitNode = Node
                { nodeId           = baseId
                , nodeLabel        = fromText (tsNodeLabel sf gran node)
                , nodeFileType     = CodeFile
                , nodeSourceFile   = fromText (T.pack (sourceFilePathStr sf))
                , nodeSource       = Nothing
                , nodeLineStart    = Just (tsnStartRow node + 1)
                , nodeLineEnd      = Just (tsnEndRow node + 1)
                , nodeSignature    = fmap fromText sig
                , nodeCommunityId  = Nothing
                , nodeDegree       = Nothing
                , nodeIsBridge     = Nothing
                , nodeExtra        = marker
                , nodeKind         = Just (fromText kind)
                , nodePresentBits  = presentBits sig isExported
                }
              rawNode = RawNode { rnNode = emitNode, rnBaseId = baseId, rnLine = tsnStartRow node
                                , rnCol = tsnStartCol node, rnBare = isBareCDeclarator node }
              importParts = importPartsFor sf parentKey tType node
          in (rawNode : csns, containEdge ++ cces, importParts ++ cims)

-- | Build the (source key, ImportTarget) pair for an import/export node, using
-- the enclosing emitted node's (base id, line) as the edge source.
importPartsFor :: SourceFile -> (NodeId, Int) -> String -> TSNodeInfo -> [((NodeId, Int), ImportTarget)]
importPartsFor sf parentKey tType node =
  case extractSpecifier sf node of
    Just spec
      -- a reshaped import of an absolute path (`import /etc/x.nix`,
      -- `. C:\Scripts\x.ps1`) is never a repository file
      | tType == reshapedImportType, isAbsoluteSpec spec ->
          [ (parentKey, ImportTarget
              { itPath = "external:" ++ T.unpack spec
              , itName = spec
              , itIsReExport = False }) ]
    Just spec ->
      let impPath = case resolveImport (sourceFilePathStr sf) (T.unpack spec) of
                      Just (p, _) -> p
                      Nothing -> "external:" ++ T.unpack spec
          impName = case resolveImport (sourceFilePathStr sf) (T.unpack spec) of
                      Just (_, n) -> n
                      Nothing -> spec
      in [ (parentKey, ImportTarget
            { itPath = impPath
            , itName = impName
            , itIsReExport = not (tType `elem` plainImportTypes)
                              || T.isInfixOf "export" (tsnText node) }) ]
    Nothing -> []

-- | Fold over children, threading a parent (base id, line) key and exported flag.
foldChildren :: SourceFile -> Granularity -> Int -> Maybe (NodeId, Int) -> Bool -> [TSNodeInfo]
             -> Acc
foldChildren sf gran budget parentEmitted isExported children =
  foldr (\c (ns, ce, im) ->
          let (n, c_, i_) = traverseNode sf gran budget parentEmitted isExported c
          in (ns ++ n, ce ++ c_, im ++ i_)) ([], [], []) children

-- ───────────────────────────────────────────────
-- Call edges (AVI-1447)
-- ───────────────────────────────────────────────

-- | File-wide context for best-effort, name-based `calls` resolution.
data CallsCtx = CallsCtx
  { callsCtxImports :: Map.Map Text NodeId  -- ^ import binding name -> import target node id
  , callsCtxImportNames :: Map.Map Text Text  -- ^ import binding name -> name in the imported file
  , callsCtxLocal   :: Map.Map Text NodeId  -- ^ top-level definition name -> base node id
  }

-- | Import bindings of one file found by a repository-aware resolver
-- (@Imports.hs@) for grammars whose import statements carry no quoted
-- specifier, so 'collectCallsCtx' cannot read them (Python, issue #361).
-- Only unambiguous bindings to a repository file belong here: a name bound
-- twice, or bound by an import that did not resolve to one file, is left
-- out, so it yields no edge rather than a guessed one.
data CallBindings = CallBindings
  { cbNames   :: !(Map.Map Text (NodeId, Text))
    -- ^ local name -> (module node of the imported file, name in that file):
    --   @from m import f as g@ binds @g@ to (@m@, @f@); a bare call @g()@
    --   resolves through it
  , cbModules :: !(Map.Map Text NodeId)
    -- ^ receiver text -> module node of the imported file:
    --   @import a.b as m@ binds @m@, @import a.b@ binds @a.b@; a qualified
    --   call @m.f()@ resolves to @f@ of that module
  , cbScoped  :: ![ScopedBindings]
    -- ^ bindings of imports inside a function body, seen only by the calls
    --   inside that function; the two maps above are module-level imports
  } deriving (Eq, Show)

-- | The bindings of the imports of one function body: they apply to the
-- calls whose start lies in the (row, column) range of that function.
data ScopedBindings = ScopedBindings
  { sbFrom    :: !(Int, Int)
  , sbTo      :: !(Int, Int)
  , sbNames   :: !(Map.Map Text (NodeId, Text))
  , sbModules :: !(Map.Map Text NodeId)
  } deriving (Eq, Show)

-- | No resolver bindings: the conversion every grammar but Python uses.
noCallBindings :: CallBindings
noCallBindings = CallBindings Map.empty Map.empty []

-- | AST types that denote a call, across every supported grammar's own
-- vocabulary (extraction-semantic-enrichment). Verified against each pinned
-- grammar's `node-types.json` (java 0.7.0.3, python 0.9.0.4, ruby 0.5.0.4, go
-- 0.5.0.3, rust 0.1.0.2, php 0.5.0.2, typescript 0.5.0.3) except c-sharp and
-- perl, which have no vendored `node-types.json` and are confirmed only at
-- the type-name-string-presence level (grep against `parser.c`, the AVI-1765
-- bar). Safe to keep as one flat list rather than a per-grammar dispatch
-- table: tree-sitter node-type strings are each grammar's own vocabulary, and
-- none of the names below is reused by another supported grammar for a
-- non-call construct, so a file's AST only ever matches the entries that
-- belong to its own grammar.
callTypes :: [String]
callTypes =
  [ "call_expression", "new_expression"    -- typescript/tsx/javascript, go, rust, c, cpp
  , "call"                                 -- python; ruby (no-paren dotted form, ambiguous
                                            -- with attribute access — see 'method_call')
  , "method_call"                          -- ruby: the real invocation node
  , "method_invocation", "object_creation_expression"  -- java (+ .kt via java grammar)
  , "invocation_expression"                -- c-sharp (type name only, see note above)
  , "function_call_expression", "member_call_expression"
  , "scoped_call_expression"               -- php
  ]

-- | The callee's name for a call-denoting node. Tries each known grammar
-- field in turn — exactly one will be present, since a node belongs to
-- exactly one grammar's vocabulary — applying 'rightmostName' to resolve a
-- member/qualified callee down to its final segment. Falls back to the
-- first-identifier-in-preorder heuristic when no known field matches
-- (field-less grammars/node types: PHP's `object_creation_expression`,
-- c-sharp pending independent field-id verification, perl).
--
-- The second component says whether the callee is qualified: a member, field or
-- scoped expression (@this.cache.save()@, @svc.save()@, Go @pkg.F()@), or a
-- call node carrying a receiver field (Java @obj.save()@, PHP @$o->save()@,
-- @Foo::save()@, Ruby @obj.save@). A qualified callee names a member of its
-- receiver, never an import binding of the file.
calleeOf :: TSNodeInfo -> Maybe (Text, Bool)
calleeOf node =
  case listToMaybe (mapMaybe (`childByField` node) calleeFields) of
    Just field -> Just (rightmostName field, hasReceiver || tsnType field `notElem` nameLeafTypes)
    Nothing    -> fmap (\t -> (t, hasReceiver)) (firstIdentifierInList (tsnChildren node))
  where
    calleeFields = ["function", "name", "type", "method", "constructor"]
    hasReceiver = any (isJust . (`childByField` node)) ["object", "receiver", "scope"]

-- | The rightmost name-like leaf under a callee-field subtree: for a member
-- or qualified callee (`svc.save`, `new a.b.C()`, Ruby's `obj.foo` nested
-- inside `method_call.method`) this is the final segment (`save`, `C`,
-- `foo`); for a bare identifier it is the node's own text. Prefers a known
-- "final segment" field (TS `member_expression.property`, Java
-- `field_access.field`, Ruby `call.method`/`method_call.method`, PHP
-- `scoped_call_expression.name`) before falling back to the last named
-- child positionally, which holds for every verified grammar since a
-- member/qualified expression always writes its receiver/qualifier before
-- its final segment.
rightmostName :: TSNodeInfo -> Text
rightmostName node
  | tsnType node `elem` nameLeafTypes = tsnText node
  | otherwise = case listToMaybe (mapMaybe (`childByField` node) rightmostFields) of
      Just field -> rightmostName field
      Nothing -> case filter tsnIsNamed (tsnChildren node) of
        []     -> tsnText node
        cs     -> rightmostName (last cs)
  where
    -- "attribute" covers Python's `attribute.attribute` field (`obj.attr`).
    rightmostFields = ["property", "field", "method", "name", "attribute"]

-- | AST types of a bare name leaf.
nameLeafTypes :: [String]
nameLeafTypes = [ "identifier", "property_identifier", "field_identifier"
                , "type_identifier", "name", "constant" ]

-- | Id of the node a resolved import points at (matches 'mkImportEdge' and
-- 'importTargetNodes').
importTargetIdOf :: SourceFile -> TSNodeInfo -> Maybe NodeId
importTargetIdOf sf node = do
  spec <- extractSpecifier sf node
  let fp = sourceFilePathStr sf
      (p, name) = case resolveImport fp (T.unpack spec) of
        Just (rp, rn) -> (rp, rn)
        Nothing       -> ("external:" ++ T.unpack spec, spec)
  pure (makeNodeId (mkSourceFile p "") "Module" name)

-- | Base node id of an emitted definition node.
definitionBaseId :: SourceFile -> Granularity -> TSNodeInfo -> Maybe NodeId
definitionBaseId sf gran node =
  fmap (makeNodeId sf (T.pack (tsTypeToKind (tsnType node)))) (nodeIdentifier sf gran node)

-- | Every definition node reachable in the tree, mirroring the exact
-- emission rules 'traverseNode' uses (wrapper unwrapping, opaque function
-- bodies at coarser granularities) so the index matches precisely what ends
-- up emitted as graph nodes. Needed so a call from inside a class method can
-- resolve to a *sibling* method — not only to a top-level function — which
-- is the normal shape of a call in Java/C#/PHP/Kotlin.
allDefinitions :: Granularity -> TSNodeInfo -> [TSNodeInfo]
allDefinitions gran = go
  where
    go n =
      let tType = tsnType n
          isDef = tsnIsNamed n && tType `elem` typesFor gran
      in if not isDef || isTransparent n
           then concatMap go (tsnChildren n)
           else n : if descendInto gran True n then concatMap go (tsnChildren n) else []

-- | Collect a file's import bindings and every definition name (top-level or
-- nested inside a class/namespace/impl/module).
--
-- KNOWN GAP: @callsCtxImports@ is populated only via 'extractSpecifier' —
-- the generic "quoted specifier" path TS/JS import syntax exposes. Python
-- is covered by the resolver's 'CallBindings' instead (issue #361), which
-- 'callResolutions' consults after this map.
-- Java/Kotlin/C#/PHP/Perl import declarations carry an *unquoted* path
-- (@import a.b.C;@) that 'extractSpecifier' deliberately returns 'Nothing'
-- for (see its doc comment): their real resolution lives entirely in the
-- separate, repository-aware @Imports.hs@ pipeline, which this calls/
-- references machinery does not consult. Practically: an *imported* callee
-- (`new ClientData()` where `ClientData` comes from another file) or an
-- *imported* annotation (`@GET` from `javax.ws.rs.GET`) never resolves for
-- these five grammars in production — only same-file resolution does. Both
-- 'callResolutions' and 'annotationRefPairs' inherit this limitation; wiring
-- @Imports.hs@'s resolved bindings into this map is unimplemented.
collectCallsCtx :: SourceFile -> Granularity -> [TSNodeInfo] -> CallsCtx
collectCallsCtx sf gran roots = CallsCtx
  { callsCtxImports = Map.fromList (concatMap importBindings top)
  , callsCtxImportNames = Map.fromList
      [ pair | n <- top, tsnType n `elem` importExportTypes
             , isJust (importTargetIdOf sf n)
             , pair <- importNamePairs (bindingRuns n) ]
  , callsCtxLocal   = Map.fromList
      [ (name, nid)
      | n <- concatMap (allDefinitions gran) roots
      , tsnType n `notElem` importExportTypes
      , tsnType n `notElem` moduleTypes
      , Just name <- [nodeIdentifier sf gran n]
      , Just nid  <- [definitionBaseId sf gran n] ]
  }
  where
    children = concatMap tsnChildren roots
    top = children ++ [ k | c <- children, isTransparent c, k <- tsnChildren c ]

    importBindings n
      | tsnType n `elem` importExportTypes =
          case importTargetIdOf sf n of
            Just tid -> [ (b, tid) | b <- bindingNames n ]
            Nothing  -> []
      | otherwise = []

    -- The local names an import clause binds: @verdict as v@ binds @v@ only,
    -- so a same-file @verdict@ is not taken for the import.
    bindingNames = map fst . importNamePairs . bindingRuns

    bindingRuns n =
      let txt  = normalizeText (tsnText n)
          body = T.strip (fst (T.breakOnEnd "from" (T.drop (T.length "import") txt)))
      in identifierRuns body

    identChars :: String
    identChars = ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "_$"

    identifierRuns t =
      let t' = T.dropWhile (\c -> c /= '*' && c `notElem` identChars) t
      in case T.uncons t' of
           Just (c, rest) | c `elem` identChars ->
             (T.cons c (T.takeWhile (`elem` identChars) rest))
               : identifierRuns (T.dropWhile (`elem` identChars) rest)
                          | c == '*' -> "*" : identifierRuns rest
           _ -> []

-- | (enclosing definition key, callee name, qualified, (callee target id,
-- imported name, if the call resolves)) for every
-- call, including calls nested in another call's arguments
-- (@parse({ x: f(y) })@) or receiver (@f(x).map(g)@, Java
-- @helper(1).other()@, PHP @helper()->go()@). The one call node skipped is the
-- @method@ field of a Ruby @method_call@: that pair is a grammar wrapper
-- around one call, not a second call.
-- Unresolvable callees (globals) are dropped. For a callee bound by
-- an import, the third component is its name in the imported file (the
-- original name of a renamed import): the data of a 'PendingCall'
-- (function-call-graph D2).
--
-- At @function@ granularity the walk descends into the bodies that are
-- opaque for node emission (function-call-graph D1), as 'envRefPairs' does,
-- so a call inside a function body is attributed to that function. Inside
-- an opaque body no definition becomes the edge source: a nested function
-- emits no node at this level, so the nearest emitted definition stays the
-- source. @file@ granularity keeps its gate: its bodies are not walked.
--
-- The source is the nearest emitted /caller/ ('isCallerNode',
-- anonymous-and-module-level-callers D1-D3): a named function, method or
-- constructor, a binding whose value is a nameless function
-- (@const h = () => f()@ gives @h -> f@), or the module node. A nameless
-- function (a callback, an IIFE, @export default () => ...@) is never the
-- source at any granularity: its calls go to the caller around it.
--
-- The source is returned as its (base id, start row) key, the key of the raw
-- node it was emitted as, so the caller resolves it per instance: two
-- same-named local bindings in two functions (@const cb = () => ...@ at
-- @fine@) stay two sources instead of merging into the last one.
--
-- Every call site is listed, with whether its callee is qualified and its
-- target in the file if any: the calls without a target and with an
-- unqualified callee are the ones a C/C++ file looks up through its
-- includes (c-declaration-prototypes D5; @obj.f()@, @p->f()@ and @ns::f()@
-- are qualified).
callResolutions :: CallBindings -> SourceFile -> Granularity -> [TSNodeInfo]
                -> [((NodeId, Int), Text, Bool, Maybe (NodeId, Maybe Text))]
callResolutions bindings sf gran roots = concatMap (walk Nothing False False) roots
  where
    ctx = collectCallsCtx sf gran roots

    -- @wrapped@: @n@ is the @method@ field of a Ruby @method_call@ (see above).
    walk enc wrapped opaque n =
      let tType   = tsnType n
          isCall  = tType `elem` callTypes
          emitted = not opaque && tsnIsNamed n && tType `elem` typesFor gran && not (isTransparent n)
          enc'    = if emitted && isCallerNode n
                      then maybe enc (\bid -> Just (bid, tsnStartRow n)) (definitionBaseId sf gran n)
                      else enc
          here    = [ (src, callee, qualified, resolveCallee n qualified callee)
                    | isCall, not wrapped
                    , Just src <- [enc]
                    , Just (callee, qualified) <- [calleeOf n] ]
          gate    = descendInto gran emitted n
          kids    = if gate || gran == GranularityFunction
                      then concatMap (\k -> walk enc' (wrapperOf n k) (opaque || not gate) k) (tsnChildren n)
                      else []
      in here ++ kids

    wrapperOf parent k = tsnType parent == "method_call" && tsnFieldName k == Just "method"

    -- A qualified callee skips the import bindings: @this.cache.save()@ is
    -- not a call to an imported @save@. Its receiver may name an imported
    -- module, though (Python @m.f()@ after @import a.b as m@): the call is
    -- then to @f@ of that module, whatever the file itself defines.
    --
    -- For a bare callee the resolver's bindings (issue #361) come in scope
    -- order: an import in the enclosing function body (innermost first),
    -- then a definition of the file, then a module-level import. A file's
    -- own definition thus keeps winning over a module-level import of the
    -- same name (@try: from _speedups import f@ / @except ImportError:
    -- def f(): ...@), as it did before those bindings existed.
    resolveCallee n qualified callee
      | qualified =
          case receiverOf n >>= lookupScoped sbModules (cbModules bindings) of
            Just m  -> Just (m, Just callee)
            Nothing -> local
      | otherwise =
          case Map.lookup callee (callsCtxImports ctx) of
            Just i  -> Just (i, Just (Map.findWithDefault callee callee (callsCtxImportNames ctx)))
            Nothing -> case firstJust [ Map.lookup callee (sbNames sb) | sb <- scopesAt ] of
              Just (m, orig) -> Just (m, Just orig)
              Nothing -> case local of
                Just l  -> Just l
                Nothing -> fmap (\(m, orig) -> (m, Just orig)) (Map.lookup callee (cbNames bindings))
      where
        local = fmap (\l -> (l, Nothing)) (Map.lookup callee (callsCtxLocal ctx))
        pos = (tsnStartRow n, tsnStartCol n)
        -- the function scopes around the call, innermost first
        scopesAt = sortBy (flip (comparing sbFrom))
                     [ sb | sb <- cbScoped bindings, sbFrom sb <= pos, pos <= sbTo sb ]
        lookupScoped field top key =
          firstJust ([ Map.lookup key (field sb) | sb <- scopesAt ] ++ [Map.lookup key top])
        firstJust = listToMaybe . catMaybes

    -- The receiver of a member callee (Python @attribute.object@), spaces
    -- removed: @pkg.mod@ for @pkg.mod.f()@. Read only when the resolver
    -- bound a module.
    receiverOf n
      | Map.null (cbModules bindings) && all (Map.null . sbModules) (cbScoped bindings) = Nothing
      | otherwise = do
          fn  <- childByField "function" n
          obj <- childByField "object" fn
          pure (T.filter (\c -> c /= ' ' && c /= '\n' && c /= '\t') (tsnText obj))

-- | Whether an emitted node can be the source of a @calls@ edge
-- (anonymous-and-module-level-callers D1): a module, a function boundary
-- that is not a nameless function, or a named binding whose value is a
-- nameless function.
isCallerNode :: TSNodeInfo -> Bool
isCallerNode n =
  tsnType n `elem` moduleTypes
  || (tsnType n `elem` functionBoundaryTypes && not (isNamelessFunction n))
  || isFunctionBinding n

-- | Function forms the grammars emit without a name of their own (design
-- M7): TS/JS arrow functions and function expressions (`function` in the
-- pinned typescript and tsx grammars; `function_expression` is the name in
-- later grammar releases), nameless generators, and Perl's anonymous
-- @sub { }@. A form whose grammar
-- gives it a @name@ field is named when that field is present
-- (@const f = function g() {}@ is the function @g@).
namelessFunctionTypes :: [String]
namelessFunctionTypes =
  [ "arrow_function", "function", "function_expression"
  , "generator_function", "generator_function_declaration"
  , "subroutine" ]

isNamelessFunction :: TSNodeInfo -> Bool
isNamelessFunction n =
  tsnType n `elem` namelessFunctionTypes && isNothing (childByField "name" n)

-- | A variable binding whose @value@ is a nameless function:
-- @const h = (x) => f(x)@, @let g = function () {}@. Its node is the one
-- calls *to* @h@ end on, so it is the caller of the calls inside that
-- function (D2). A binding whose value is anything else (@const cfg =
-- load()@, @memo(() => f())@) is not a caller. Class fields and object
-- properties (@run = () => f()@) emit no node, so their calls go to the
-- caller around them.
isFunctionBinding :: TSNodeInfo -> Bool
isFunctionBinding n =
  tsnType n == "variable_declarator"
  && maybe False isNamelessFunction (childByField "value" n)

-- | Pair each local binding of an import clause with its name in the
-- imported file: @verdict as v@ gives @(v, verdict)@, a plain @verdict@
-- gives @(verdict, verdict)@. Input is the identifier runs of the clause.
--
-- A namespace import @* as ns@ binds @ns@; the @*@ token keeps it apart from
-- a preceding default binding (@import d, * as ns@ binds both @d@ and @ns@).
importNamePairs :: [Text] -> [(Text, Text)]
importNamePairs ("*" : "as" : local : rest)  = (local, local) : importNamePairs rest
importNamePairs ("*" : rest)                 = importNamePairs rest
importNamePairs (orig : "as" : local : rest) = (local, orig) : importNamePairs rest
importNamePairs ("as" : local : rest)        = (local, local) : importNamePairs rest
importNamePairs (x : rest)
  | x `elem` ["type", "typeof"] = importNamePairs rest
  | otherwise                   = (x, x) : importNamePairs rest
importNamePairs []                            = []

-- | First `identifier` text in a preorder walk of a list of nodes.
firstIdentifierInList :: [TSNodeInfo] -> Maybe Text
firstIdentifierInList [] = Nothing
firstIdentifierInList (k : rest) =
  case firstIdentifierIn k of
    Just r  -> Just r
    Nothing -> firstIdentifierInList rest
  where
    firstIdentifierIn n
      | tsnType n == "identifier" && not (T.null (tsnText n)) = Just (tsnText n)
      | otherwise = firstIdentifierInList (tsnChildren n)

mkCallEdge :: NodeId -> NodeId -> Edge
mkCallEdge src tgt =
  Edge
    { edgeId        = EdgeId (src <> "->call:" <> tgt)
    , edgeSource    = src
    , edgeTarget    = tgt
    , edgeRelation  = Calls
    , edgeConfidence = Confidence 0.9
    , edgeWeight    = 0.9
    , edgeExtra     = Nothing
    }

-- ───────────────────────────────────────────────
-- Annotations / decorators / attributes (extraction-semantic-enrichment)
-- ───────────────────────────────────────────────

-- | One captured annotation/decorator: its name and the normalized text of
-- its argument list, if any.
data Annotation = Annotation { annName :: Text, annArgs :: Maybe Text }

-- | Java `annotation`/`marker_annotation`: both expose `name` as a field
-- (verified via `tree-sitter-java` 0.7.0.3 `node-types.json`); `annotation`
-- additionally exposes `arguments`.
javaAnnotation :: TSNodeInfo -> Annotation
javaAnnotation a =
  Annotation
    { annName = maybe (tsnText a) tsnText (childByField "name" a)
    , annArgs = fmap (normalizeText . tsnText) (childByField "arguments" a)
    }

-- | Python and TypeScript decorators expose no `name` field (verified: only
-- Python's carries an `arguments` field, and only on the call-shaped form;
-- TypeScript's carries no field at all) — parsed from the decorator's own
-- source text instead (`@name`, `@name(args)`, `@a.b.name(args)`), which is
-- robust across both grammars without assuming either one's internal
-- decorator shape.
parseDecoratorText :: Text -> (Text, Maybe Text)
parseDecoratorText raw =
  let t = T.dropWhile (== '@') (T.strip raw)
      (namePart, argsPart) = T.break (== '(') t
      segments = T.splitOn "." (T.strip namePart)
      name = case segments of [] -> T.strip namePart; xs -> last xs
      args = if T.null argsPart then Nothing else Just (T.strip argsPart)
  in (name, args)

decoratorAnnotation :: TSNodeInfo -> Annotation
decoratorAnnotation dec =
  let (name, args) = parseDecoratorText (normalizeText (tsnText dec))
  in Annotation name args

-- | Annotations carried directly by a Java declaration's `modifiers` child
-- (confirmed via `node-types.json`: `modifiers.children` explicitly allows
-- `annotation`/`marker_annotation`).
javaModifierAnnotations :: TSNodeInfo -> [Annotation]
javaModifierAnnotations node =
  [ javaAnnotation a
  | m <- tsnChildren node, tsnType m == "modifiers"
  , a <- tsnChildren m, tsnType a `elem` ["annotation", "marker_annotation"] ]

-- | TypeScript class decorators: a repeatable `decorator` field directly on
-- `class_declaration` (confirmed `multiple: true` via `node-types.json`).
-- Method/property-level TS decorators are not covered here — unlike the
-- class case, their exact grammar placement was not verified this pass.
tsClassDecorators :: TSNodeInfo -> [Annotation]
tsClassDecorators node = map decoratorAnnotation (childrenByField "decorator" node)

-- | (definition, its annotations) pairs for every definition reachable in
-- the tree. Handles both self-contained carriers (Java modifiers, TS class
-- decorator field) and the one wrapper-derived case this pass covers:
-- Python's `decorated_definition`, whose `decorator` children precede its
-- `definition` field and must be carried down to whichever inner
-- declaration ends up emitted — mirroring how 'traverseNode' threads
-- @isExported@ through that same wrapper. PHP carries no annotations here:
-- its pinned grammar (`tree-sitter-php` 0.5.0.2) has no attribute-syntax
-- node at all. Capped at 16 annotations per node.
definitionsWithAnnotations :: Granularity -> TSNodeInfo -> [(TSNodeInfo, [Annotation])]
definitionsWithAnnotations gran = go []
  where
    go pending n =
      let tType = tsnType n
          isDef = tsnIsNamed n && tType `elem` typesFor gran
      in if tType == "decorated_definition"
           then let decs = [ decoratorAnnotation d | d <- tsnChildren n, tsnType d == "decorator" ]
                in concatMap (go (pending ++ decs)) (tsnChildren n)
           else if not isDef || isTransparent n
             then concatMap (go pending) (tsnChildren n)
             else (n, take 16 (pending ++ javaModifierAnnotations n ++ tsClassDecorators n))
                  : if descendInto gran True n then concatMap (go []) (tsnChildren n) else []

-- | Strip a `(...)`-wrapped argument list's outer parens, then any
-- surrounding quotes, yielding a clean scalar value for simple
-- single-argument annotations (`@Path("/x")`, `@GET`).
unwrapSingleArg :: Text -> Text
unwrapSingleArg raw =
  stripQuotes (T.strip (T.dropWhileEnd (== ')') (T.dropWhile (== '(') (T.strip raw))))

-- | The value bound to a named argument in a parenthesized argument list
-- (`cron = "0 0 * * * *"` inside `@Scheduled(cron = "0 0 * * * *")`). A
-- best-effort, name-based split — like the rest of this extractor's
-- annotation handling, not a full expression parser.
namedArg :: Text -> Text -> Maybe Text
namedArg key argsRaw =
  let body = T.dropWhileEnd (== ')') (T.dropWhile (== '(') (T.strip argsRaw))
      parts = T.splitOn "," body
      matching = [ v0 | p <- parts
                       , let (k, v0) = T.breakOn "=" p
                       , T.strip k == key, not (T.null v0) ]
  in case matching of
       (v : _) -> Just (stripQuotes (T.strip (T.drop 1 v)))
       []      -> Nothing

-- | Well-known annotation families distilled to flat, queryable
-- `nodeExtra` keys. Scoped to the JAX-RS / Spring vocabulary verified
-- against the motivating Java corpus (route, httpVerb, cron, fixedDelay,
-- topics, configKeys); Python/TypeScript decorator-based routing
-- equivalents (flask/fastapi, NestJS) are a documented gap, not implemented
-- this pass. Unknown annotations are captured (by 'definitionsWithAnnotations')
-- but not distilled.
-- | `${a.b.c}` / `${a.b.c:default}` placeholder -> config key `a.b.c`.
-- Shared by the `configKeys` nodeExtra distillation and the canonical
-- `config:` node pass (notable-string-extraction) so both stay in sync.
configKeysOf :: Text -> [Text]
configKeysOf t =
  case T.stripPrefix "${" t of
    Just rest ->
      let key = fst (T.breakOn ":" (fst (T.breakOn "}" rest)))
      in [key | not (T.null key)]
    Nothing -> []

distillAnnotations :: [Annotation] -> [(Text, Value)]
distillAnnotations = concatMap distillOne
  where
    distillOne (Annotation name margs) = case name of
      "Path" -> maybe [] (\a -> [("route", String (unwrapSingleArg a))]) margs
      "RequestMapping" -> maybe [] (\a -> [("route", String (unwrapSingleArg a))]) margs
      "GetMapping" -> ("httpVerb", String "GET") : routeFrom margs
      "PostMapping" -> ("httpVerb", String "POST") : routeFrom margs
      "PutMapping" -> ("httpVerb", String "PUT") : routeFrom margs
      "DeleteMapping" -> ("httpVerb", String "DELETE") : routeFrom margs
      "PatchMapping" -> ("httpVerb", String "PATCH") : routeFrom margs
      "GET" -> [("httpVerb", String "GET")]
      "POST" -> [("httpVerb", String "POST")]
      "PUT" -> [("httpVerb", String "PUT")]
      "DELETE" -> [("httpVerb", String "DELETE")]
      "PATCH" -> [("httpVerb", String "PATCH")]
      "Scheduled" -> maybe [] (\a -> catMaybesKV
                       [ fmap (\v -> ("cron", String v)) (namedArg "cron" a)
                       , fmap (\v -> ("fixedDelay", String v)) (namedArg "fixedDelay" a) ]) margs
      "KafkaListener" -> maybe [] (\a -> [("topics", toJSON [unwrapSingleArg a])]) margs
      "RabbitListener" -> maybe [] (\a -> [("topics", toJSON [unwrapSingleArg a])]) margs
      "Value" -> case margs of
        Just a | keys@(_:_) <- configKeysOf (unwrapSingleArg a) -> [("configKeys", toJSON keys)]
        _ -> []
      _ -> []
    routeFrom = maybe [] (\a -> [("route", String (unwrapSingleArg a))])
    catMaybesKV = foldr (\mkv acc -> maybe acc (: acc) mkv) []

-- | Merge distilled keys and the raw `annotations` array into a node's
-- existing `nodeExtra` (which may already carry an `exported`/`re-export`
-- marker) without discarding it.
mergeAnnotationExtra :: [Annotation] -> Maybe Value -> Maybe Value
mergeAnnotationExtra [] existing = existing
mergeAnnotationExtra anns existing =
  let base = case existing of Just (Object o) -> o; _ -> KM.empty
      annsJson = toJSON
        [ object (("name" .= annName a) : maybe [] (\x -> ["args" .= x]) (annArgs a))
        | a <- anns ]
      withAnns = KM.insert (Key.fromText "annotations") annsJson base
      withDistilled = foldr (\(k, v) acc -> KM.insert (Key.fromText k) v acc) withAnns (distillAnnotations anns)
  in Just (Object withDistilled)

-- | Merge string keys into a node's @extra@ object, keeping the keys it
-- already carries (the @exported@ marker, annotations).
mergeExtraKeys :: [(Text, Text)] -> Maybe Value -> Maybe Value
mergeExtraKeys [] existing = existing
mergeExtraKeys kvs existing =
  let base = case existing of Just (Object o) -> o; _ -> KM.empty
  in Just (Object (foldr (\(k, v) acc -> KM.insert (Key.fromText k) (String v) acc) base kvs))

-- | Merge keys into a node's @extra@ object, keeping the keys it already
-- carries.
mergeExtraValues :: [(Text, Value)] -> Maybe Value -> Maybe Value
mergeExtraValues [] existing = existing
mergeExtraValues kvs existing =
  let base = case existing of Just (Object o) -> o; _ -> KM.empty
  in Just (Object (foldr (\(k, v) acc -> KM.insert (Key.fromText k) v acc) base kvs))

-- | The (base id, row, column) key of a raw node.
rawKey :: RawNode -> (NodeId, Int, Int)
rawKey r = (rnBaseId r, rnLine r, rnCol r)

-- | The keys of the raw nodes a C/C++ file does not emit
-- (c-declaration-prototypes D3). Nodes are grouped by label, kind family
-- (@Function@; @Variable@ / @Constant@) and scope (@extra.scope@: the
-- enclosing namespaces and the qualifier of a qualified name). Within a
-- group, a node of a declarator without initialiser (a prototype, an
-- @extern@ declaration, a tentative definition):
--
--   * is dropped when the group holds a function definition or an
--     initialised declarator of a compatible parameter list (a forward
--     declaration of a function the file defines; @static const T tbl[];@
--     ahead of @static const T tbl[] = {…};@);
--   * otherwise, among the declarators without initialiser of one parameter
--     list, a tentative definition wins over the declarations (@extern int
--     x;@ then @int x;@ keeps @int x;@), and the earliest is kept (a
--     repeated prototype).
--
-- Parameter lists tell C++ overloads apart (@int f(int); int f(double);@
-- keeps both); an empty one (@()@, @(void)@) is compatible with any.
-- Objects have none. Per file and order-independent. Only nodes of
-- declarators without initialiser are ever dropped.
forwardDeclarations :: Map.Map (NodeId, Int, Int) [(Text, Value)] -> Map.Map (NodeId, Int, Int) Text
                    -> [RawNode] -> Set.Set (NodeId, Int, Int)
forwardDeclarations markMap paramsMap rs
  | not (any rnBare rs) = Set.empty
  | otherwise = Set.fromList (map rawKey (concatMap droppedOf (Map.elems groups)))
  where
    marksOf r = Map.findWithDefault [] (rawKey r) markMap
    isDecl r = lookup "declaration" (marksOf r) == Just (Bool True)
    scopeOf r = case lookup "scope" (marksOf r) of
      Just (String t) -> t
      _               -> ""
    paramsOf r = Map.findWithDefault "" (rawKey r) paramsMap
    compatible a b = T.null (paramsOf a) || T.null (paramsOf b) || paramsOf a == paramsOf b
    family r = case fmap toText (nodeKind (rnNode r)) of
      Just "Function" -> Just (0 :: Int)
      Just k | k `elem` ["Variable", "Constant"] -> Just 1
      _ -> Nothing
    groups = Map.fromListWith (++)
      [ ((toText (nodeLabel (rnNode r)), f, scopeOf r), [r]) | r <- rs, Just f <- [family r] ]
    byPosition = sortBy (comparing (\r -> (rnLine r, rnCol r)))
    droppedOf grp =
      let (bare, full) = (filter rnBare grp, filter (not . rnBare) grp)
          (forward, rest) = partitionBy (\b -> any (compatible b) full) bare
          lists = Map.elems (Map.fromListWith (flip (++)) [ (paramsOf r, [r]) | r <- byPosition rest ])
      in forward ++ concatMap keepOne lists
    keepOne rs' = case filter (not . isDecl) rs' of
      (_ : later) -> later ++ filter isDecl rs'
      []          -> drop 1 rs'
    partitionBy p xs = (filter p xs, filter (not . p) xs)

-- | The binding forms of a tree that stand at module or namespace level and
-- are emitted at @gran@ (declaration-symbol-shapes): the walk does not enter
-- a function body ('functionBoundaryTypes') nor a Rust @impl@ / @trait@
-- body, so a local or an associated constant carries no shape. Mirrors
-- 'traverseNode''s emission test, so every binding returned is a raw node.
moduleLevelBindings :: Granularity -> TSNodeInfo -> [TSNodeInfo]
moduleLevelBindings gran = go True
  where
    -- @jsTop@: no block lies between the root and @n@. A TS/JS binding
    -- counts only then — at the top of the program, under an @export@ /
    -- @declare@, or in a namespace body — so @if (c) { const x = 1 }@ at the
    -- top of a file carries no shape. The other families' bindings are
    -- module-level by their grammar position.
    go jsTop n
      | tsnType n `elem` functionBoundaryTypes = []
      | tsnType n `elem` ["impl_item", "trait_item"] = []
      | otherwise =
          [ n | tsnIsNamed n, tsnType n `elem` typesFor gran, not (isTransparent n)
              , Just fam <- [shapeFamilyOf (tsnType n)]
              , fam /= FamilyJs || jsTop ]
          ++ concatMap (\c -> go (jsTop && jsScopeChild n c) c) (tsnChildren n)
    jsScopeChild n c
      | tsnType n `elem` ["internal_module", "module"] = tsnFieldName c == Just "body"
      | otherwise = tsnType n `elem` jsScopeTypes && tsnType c /= "statement_block"
    jsScopeTypes =
      [ "program", "export_statement", "ambient_declaration", "expression_statement"
      , "lexical_declaration", "variable_declaration", "statement_block" ]

-- | (definition's (base id, line) key, resolved annotation-import id) pairs
-- — one `references` edge per annotation whose name resolves through the
-- file's import bindings (reusing the same best-effort import index the
-- `calls` resolver builds). Unresolvable annotation names emit no edge.
annotationRefPairs :: SourceFile -> Granularity -> [TSNodeInfo] -> [((NodeId, Int), NodeId)]
annotationRefPairs sf gran roots =
  let ctx = collectCallsCtx sf gran roots
  in [ ((bid, tsnStartRow n), tid)
     | (n, anns) <- concatMap (definitionsWithAnnotations gran) roots
     , Just bid <- [definitionBaseId sf gran n]
     , Annotation { annName = name } <- anns
     , Just tid <- [Map.lookup name (callsCtxImports ctx)] ]

-- ───────────────────────────────────────────────
-- Notable strings: env / config / topic (extraction-semantic-enrichment)
-- ───────────────────────────────────────────────

-- | The three canonical rendezvous-node families a gated string literal can
-- resolve to. Ids carry no directory hash — the same name from any file in
-- the corpus is the same node (`env:CLIENTS_TABLE`, not one per reader).
data NotableKind = EnvVar | ConfigKey | Topic deriving (Eq, Ord, Show)

notablePrefix :: NotableKind -> Text
notablePrefix EnvVar    = "env:"
notablePrefix ConfigKey = "config:"
notablePrefix Topic     = "topic:"

notableNodeKind :: NotableKind -> Text
notableNodeKind EnvVar    = "Env"
notableNodeKind ConfigKey = "Config"
notableNodeKind Topic     = "Topic"

-- | Environment-variable read forms, matched by normalized node text prefix
-- — best-effort and name-based, consistent with the rest of this file's
-- call/annotation resolution rather than a full per-grammar AST model.
-- Covers: @System.getenv("X")@ (java), @os.getenv("X")@ / @os.environ["X"]@
-- (python), @process.env.X@ (javascript/typescript — a member access, not a
-- call), @std::env::var("X")@ (rust), @getenv("X")@ (c/cpp/perl),
-- @ENV["X"]@ (ruby), @$_ENV["X"]@ (php).
envVarName :: TSNodeInfo -> Maybe Text
envVarName n =
  let txt = normalizeText (tsnText n)
  in if any (`T.isPrefixOf` txt) callPrefixes then firstStringArgOf n
     else case lookupPrefix txt memberPrefixes of
            Just p  -> memberSuffix txt p
            Nothing -> case lookupPrefix txt subscriptPrefixes of
              Just p  -> subscriptKey txt p
              Nothing -> Nothing
  where
    callPrefixes = ["System.getenv(", "os.getenv(", "os.environ.get(", "std::env::var(", "getenv("]
    memberPrefixes = ["process.env."]
    subscriptPrefixes = ["ENV[", "$_ENV[", "os.environ["]
    lookupPrefix t ps = case filter (`T.isPrefixOf` t) ps of (p : _) -> Just p; [] -> Nothing
    -- The string literal lives inside the call's `arguments` field value
    -- (an `argument_list`/`argument_list`-shaped node), not as a direct
    -- child of the call itself; fall back to scanning the call's own direct
    -- children for grammars/node shapes with no `arguments` field.
    firstStringArgOf node =
      let cs = maybe (tsnChildren node) tsnChildren (childByField "arguments" node)
      in fmap (stripQuotes . T.strip) (findStringLiteral cs)
    identChars = ['a'..'z'] ++ ['A'..'Z'] ++ ['0'..'9'] ++ "_"
    memberSuffix t prefix =
      let name = T.takeWhile (`elem` identChars) (T.drop (T.length prefix) t)
      in if T.null name then Nothing else Just name
    subscriptKey t prefix =
      let key = T.takeWhile (/= ']') (T.drop (T.length prefix) t)
      in if T.null key then Nothing else Just (stripQuotes (T.strip key))

-- | (enclosing definition's (base id, line) key, env var name) pairs for
-- every environment-read reachable anywhere in the file. Unlike
-- 'callResolutions' this walk ignores the granularity's opaque-body gating
-- entirely, so a `System.getenv(...)` deep in a method body still surfaces
-- even when that method's body would otherwise be opaque at Function
-- granularity.
envRefPairs :: SourceFile -> Granularity -> [TSNodeInfo] -> [((NodeId, Int), Text)]
envRefPairs sf gran roots = concatMap (walk Nothing) roots
  where
    walk enc n =
      let tType = tsnType n
          emitted = tsnIsNamed n && tType `elem` typesFor gran && not (isTransparent n)
          enc' = if emitted && (tType `elem` functionBoundaryTypes || tType `elem` moduleTypes)
                   then fmap (\bid -> (bid, tsnStartRow n)) (definitionBaseId sf gran n)
                   else enc
          here = [ (key, name) | Just key <- [enc'], Just name <- [envVarName n] ]
      in here ++ concatMap (walk enc') (tsnChildren n)

-- | (definition's (base id, line) key, kind, name) triples for config keys
-- (`@Value`) and topics (`@KafkaListener`/`@RabbitListener`) — reusing the
-- same annotation data 'distillAnnotations' derives from, so the
-- human-readable `nodeExtra` keys and these graph nodes/edges never drift
-- apart.
annotationNotablePairs :: SourceFile -> Granularity -> [TSNodeInfo] -> [((NodeId, Int), NotableKind, Text)]
annotationNotablePairs sf gran roots =
  [ ((bid, tsnStartRow n), kind, name)
  | (n, anns) <- concatMap (definitionsWithAnnotations gran) roots
  , Just bid <- [definitionBaseId sf gran n]
  , a@Annotation { annName = annNm } <- anns
  , (kind, name) <- case annNm of
      "Value" -> [ (ConfigKey, k) | Just args <- [annArgs a], k <- configKeysOf (unwrapSingleArg args) ]
      "KafkaListener" -> topicOf a
      "RabbitListener" -> topicOf a
      _ -> [] ]
  where
    topicOf a = [ (Topic, t) | Just args <- [annArgs a], let t = unwrapSingleArg args, not (T.null t) ]

-- | Every (key, kind, name) triple — env-reads plus annotation-derived
-- config/topic refs — bounded to 32 distinct (kind, name) pairs per file
-- (notable-string-extraction spec); names outside 1-80 characters are
-- ignored. Over-cap entries are dropped silently: this module is pure (no
-- IO), so the spec's "logged at debug level" is not implemented here.
notableTriples :: SourceFile -> Granularity -> [TSNodeInfo] -> [((NodeId, Int), NotableKind, Text)]
notableTriples sf gran roots =
  let envs = [ (k, EnvVar, n) | (k, n) <- envRefPairs sf gran roots ]
      all' = envs ++ annotationNotablePairs sf gran roots
      sized = [ t | t@(_, _, n) <- all', let len = T.length n, len >= 1, len <= 80 ]
      keptKeys = Set.fromList (take 32 (ordNubOn (\(_, k, n) -> (k, n)) sized))
  in [ t | t@(_, k, n) <- sized, (k, n) `Set.member` keptKeys ]
  where
    ordNubOn f = go Set.empty
      where go _ [] = []
            go seen (x : xs)
              | f x `Set.member` seen = go seen xs
              | otherwise = f x : go (Set.insert (f x) seen) xs

-- | One canonical node per distinct (kind, name) — corpus-global identity,
-- no per-file directory hash, so every reader of the same env var/config
-- key/topic converges on the same node.
notableNodes :: [((NodeId, Int), NotableKind, Text)] -> [Node]
notableNodes triples =
  [ Node
      { nodeId = notablePrefix kind <> name
      , nodeLabel = fromText name
      , nodeFileType = CodeFile
      , nodeSourceFile = fromText ""
      , nodeSource = Nothing
      , nodeLineStart = Nothing
      , nodeLineEnd = Nothing
      , nodeSignature = Nothing
      , nodeCommunityId = Nothing
      , nodeDegree = Nothing
      , nodeIsBridge = Nothing
      , nodeExtra = Nothing
      , nodeKind = Just (fromText (notableNodeKind kind))
      , nodePresentBits = bitNodeKind
      }
  | (kind, name) <- Set.toList (Set.fromList [ (k, n) | (_, k, n) <- triples ]) ]

-- | @confidence@ is 1.0 for an annotation resolving to its imported symbol
-- (structural: the import binding is exact) and 0.9 for a notable-string
-- reference (best-effort, name-based — matches the `calls` resolver's own
-- confidence for the same reason).
mkReferencesEdge :: Double -> NodeId -> NodeId -> Edge
mkReferencesEdge conf src tgt =
  Edge
    { edgeId        = EdgeId (src <> "->ref:" <> tgt)
    , edgeSource    = src
    , edgeTarget    = tgt
    , edgeRelation  = References
    , edgeConfidence = Confidence conf
    , edgeWeight    = conf
    , edgeExtra     = Nothing
    }

-- ───────────────────────────────────────────────
-- Edge + endpoint-node construction
-- ───────────────────────────────────────────────

rnFinalNode :: Map.Map (NodeId, Int) [Annotation] -> Map.Map (NodeId, Int, Int) [(Text, Text)]
            -> Map.Map (NodeId, Int, Int) [(Text, Value)] -> RawNode -> NodeId -> Node
rnFinalNode annMap shapeMap markMap r fid =
  let anns = Map.findWithDefault [] (rnBaseId r, rnLine r) annMap
      shape = Map.findWithDefault [] (rawKey r) shapeMap
      marks = Map.findWithDefault [] (rawKey r) markMap
      base = rnNode r
      extra' = mergeExtraValues marks (mergeExtraKeys shape (mergeAnnotationExtra anns (nodeExtra base)))
  in base
       { nodeId = fid
       , nodeExtra = extra'
       , nodePresentBits = if isJust extra' then nodePresentBits base .|. bitNodeExtra else nodePresentBits base
       }

mkContainEdge :: NodeId -> NodeId -> Edge
mkContainEdge src tgt =
  Edge
    { edgeId        = EdgeId (src <> "->" <> tgt <> ":contains")
    , edgeSource    = src
    , edgeTarget    = tgt
    , edgeRelation  = Contains
    , edgeConfidence = Confidence 1.0
    , edgeWeight    = 1.0
    , edgeExtra     = Nothing
    }

mkImportEdge :: SourceFile -> NodeId -> ImportTarget -> Edge
mkImportEdge _sf src tgt =
  Edge
    { edgeId        = EdgeId (src <> "->" <> targetId <> ":imports")
    , edgeSource    = src
    , edgeTarget    = targetId
    , edgeRelation  = Imports
    , edgeConfidence = Confidence 1.0
    , edgeWeight    = 1.0
    , edgeExtra     = if itIsReExport tgt
                      then Just (object ["re-export" .= (True :: Bool)])
                      else Nothing
    }
  where
    targetId = makeNodeId (mkSourceFile (itPath tgt) "") "Module" (itName tgt)

-- | Materialize import-target endpoint nodes so edges have valid endpoints.
-- Relative imports resolve to the target file's module node; package / builtin
-- specifiers resolve to a single canonical external node identity.
importTargetNodes :: SourceFile -> [ImportTarget] -> [Node]
importTargetNodes _sf targets =
  [ let p = itPath t
        knd = fromText (if "external:" `T.isPrefixOf` T.pack p
                         then "External" else "Module")
    in Node
        { nodeId           = makeNodeId (mkSourceFile p "") "Module" (itName t)
        , nodeLabel        = fromText (itName t)
        , nodeFileType     = CodeFile
        , nodeSourceFile   = fromText (T.pack p)
        , nodeSource       = Nothing
        , nodeLineStart    = Nothing
        , nodeLineEnd      = Nothing
        , nodeSignature    = Nothing
        , nodeCommunityId  = Nothing
        , nodeDegree       = Nothing
        , nodeIsBridge     = Nothing
        , nodeExtra        = if itIsReExport t
                             then Just (object ["re-export" .= (True :: Bool)])
                             else Nothing
        , nodeKind         = Just knd
        , nodePresentBits  = bitNodeKind
        }
  | t <- targets ]

-- ───────────────────────────────────────────────
-- Helpers
-- ───────────────────────────────────────────────

-- | Presence bit-field for an emitted node.
presentBits :: Maybe Text -> Bool -> Word64
presentBits sig isExported =
  bitNodeLineStart .|. bitNodeLineEnd .|. bitNodeKind
  .|. maybe 0 (\_ -> bitNodeSignature) sig
  .|. (if isExported then bitNodeExtra else 0)


-- | Index of the last occurrence of a character in a text, 0-based.
lastQuoteIdx :: Char -> Text -> Maybe Int
lastQuoteIdx q t =
  let go i acc
        | i < 0     = acc
        | T.index t i == q = go (i - 1) (Just i)
        | otherwise        = go (i - 1) acc
  in go (T.length t - 1) Nothing

-- | Convert tree-sitter type to human-readable kind.
tsTypeToKind :: String -> String
tsTypeToKind t = case t of
  "function_declaration" -> "Function"
  "function" -> "Function"
  "function_definition" -> "Function"
  "function_item" -> "Function"
  "method_declaration" -> "Method"
  "method_definition" -> "Method"
  "arrow_function" -> "Function"
  "generator_function_declaration" -> "Function"
  "constructor" -> "Constructor"
  "class_declaration" -> "Class"
  "class_definition" -> "Class"
  "class" -> "Class"
  "abstract_class_declaration" -> "Class"
  "namespace_definition" -> "Namespace"
  "namespace" -> "Namespace"
  "class_specifier" -> "Class"
  "struct_specifier" -> "Struct"
  "method" -> "Method"
  "singleton_method" -> "Method"
  "create_table" -> "Table"
  "create_index" -> "Index"
  "select" -> "Query"
  "select_statement" -> "Query"
  "create_table_stmt" -> "Table"
  "create_table_statement" -> "Table"
  "create_index_stmt" -> "Index"
  "create_index_statement" -> "Index"
  "select_stmt" -> "Query"
  "preproc_include" -> "Import"
  "interface_declaration" -> "Interface"
  "interface_definition" -> "Interface"
  "interface" -> "Interface"
  "trait" -> "Trait"
  "trait_item" -> "Trait"
  "impl_block" -> "Impl"
  "impl_item" -> "Impl"
  "struct_item" -> "Struct"
  "type_declaration" -> "Type"
  "type_alias_declaration" -> "Type"
  "type_definition" -> "Type"
  "type_alias" -> "Type"
  "type_item" -> "Type"
  "type_synonym" -> "Type"
  "data_type" -> "Type"
  "new_type" -> "Type"
  "enum_declaration" -> "Enum"
  "enum_definition" -> "Enum"
  "enum" -> "Enum"
  "enum_item" -> "Enum"
  "variable_declaration" -> "Variable"
  "lexical_declaration" -> "Variable"
  "variable_declarator" -> "Variable"
  "var_declaration" -> "Variable"
  "const_declaration" -> "Constant"
  "const_item" -> "Constant"
  "let_declaration" -> "Variable"
  "static_item" -> "Constant"
  "import_declaration" -> "Import"
  "import_statement" -> "Import"
  "import_call" -> "Import"
  "export_from_statement" -> "Export"
  "import_from_statement" -> "Import"
  "use_declaration" -> "Import"
  "export_statement" -> "Export"
  "export_default_declaration" -> "Export"
  "property_signature" -> "Property"
  "property_definition" -> "Property"
  "property_declaration" -> "Property"
  "field_declaration" -> "Field"
  "parameter" -> "Parameter"
  "default_parameter" -> "Parameter"
  "typed_parameter" -> "Parameter"
  "decorator" -> "Decorator"
  "decorated_definition" -> "Definition"
  "expression_statement" -> "Statement"
  "assignment" -> "Assignment"
  "augmented_assignment" -> "Assignment"
  "return_statement" -> "Return"
  "for_statement" -> "Loop"
  "while_statement" -> "Loop"
  "if_statement" -> "Conditional"
  "with_statement" -> "Context"
  "try_statement" -> "Try"
  "except_clause" -> "Except"
  "package_clause" -> "Module"
  -- `type_identifier` is intentionally *not* mapped here (AVI-1440). A bare
  -- type reference — the `type_identifier` node under a field annotation like
  -- `role: UserRole`, or the declared name of an `interface`/`type`/`enum` —
  -- is a *reference*, not a declaration, so it produces no node. Only declared
  -- types yield `kind: "Type"`: `type_declaration`, `type_alias_declaration`,
  -- `type_definition`, `type_alias`, `type_item`, `type_synonym`,
  -- `data_type`, `new_type`, and (C++) `alias_declaration`.
  -- Rust-specific
  "extern_item" -> "Extern"
  "attribute_item" -> "Attribute"
  "mod_item" -> "Module"
  "declarations" -> "Declarations"
  "instance_declaration" -> "Instance"
  "pattern_declaration" -> "Pattern"
  "type_signature" -> "Signature"
  "module" -> "Module"
  "translation_unit" -> "Module"
  "program" -> "Module"
  "source_file" -> "Module"
  "compilation_unit" -> "Module"
  "source" -> "Module"   -- Elixir
  "source_code" -> "Module"  -- Nix
  "chunk" -> "Module"        -- Lua
  "document" -> "Document"
  "object" -> "Object"
  "array" -> "Array"
  "pair" -> "Property"
  -- C# / PHP / Perl (AVI-1765) — verified node names (see apiSurfaceTypes)
  "namespace_declaration" -> "Namespace"
  "using_directive" -> "Import"
  "constructor_declaration" -> "Constructor"
  "destructor_declaration" -> "Destructor"
  "struct_declaration" -> "Struct"
  "delegate_declaration" -> "Delegate"
  "enum_member_declaration" -> "EnumMember"
  "trait_declaration" -> "Trait"
  "subroutine" -> "Function"
  "package_statement" -> "Module"
  "use_no_statement" -> "Import"
  "use_constant_statement" -> "Import"
  "use_parent_statement" -> "Import"
  "require_statement" -> "Import"
  "include_expression" -> "Import"
  "include_once_expression" -> "Import"
  "require_expression" -> "Import"
  "require_once_expression" -> "Import"
  "namespace_use_declaration" -> "Import"
  -- C / C++ (tree-sitter-missing-grammars)
  "enum_specifier" -> "Enum"
  "union_specifier" -> "Union"
  -- C / C++ (declaration-symbol-shapes, synthetic types, see 'normalizeTree')
  "c_constant_declarator" -> "Constant"
  "c_variable_declarator" -> "Variable"
  "c_function_declarator" -> "Function"  -- c-declaration-prototypes
  -- Scala
  "object_definition" -> "Object"
  "trait_definition" -> "Trait"
  -- Elixir (synthetic types, see 'normalizeTree')
  "elixir_defmodule" -> "Module"
  "elixir_def" -> "Function"
  "elixir_import" -> "Import"
  -- Nix, Lua, Zig, Julia, Swift, Dart, Objective-C, PowerShell (synthetic
  -- types, see "Graphos.Infrastructure.Extract.TreeSitter.Reshape")
  _ | Just k <- reshapedKind t -> k
  _ -> t

-- ───────────────────────────────────────────────
-- Grammar-specific tree reshaping (tree-sitter-missing-grammars)
-- ───────────────────────────────────────────────

-- | Synthetic node type of an Elixir @defmodule@ / @defprotocol@ /
-- @defimpl@ call.
elixirModuleType :: String
elixirModuleType = "elixir_defmodule"

-- | Synthetic node type of an Elixir @def@ / @defp@ / @defmacro@ /
-- @defmacrop@ / @defguard@ / @defdelegate@ call.
elixirFunctionType :: String
elixirFunctionType = "elixir_def"

-- | Synthetic node type of an Elixir @alias@ / @import@ / @require@ / @use@
-- call.
elixirImportType :: String
elixirImportType = "elixir_import"

elixirDefinitionTypes :: [String]
elixirDefinitionTypes = [elixirModuleType, elixirFunctionType, elixirImportType]

-- | C/C++ specifiers that declare a type only when they carry a body.
bodiedSpecifierTypes :: [String]
bodiedSpecifierTypes = ["struct_specifier", "union_specifier", "enum_specifier", "class_specifier"]

-- | Reshape a parsed tree before the whitelist walk, for the grammars whose
-- definitions are not told apart by node type alone:
--
--   * Elixir writes every definition as a @call@ whose @target@ field is the
--     macro name (@defmodule Shop.Cart do … end@, @def total(c), do: 0@,
--     @alias Shop.Item@). Such a call is renamed to a synthetic type
--     ('elixirModuleType', 'elixirFunctionType', 'elixirImportType') and gets
--     a leading @name@-field child holding the defined name, so the
--     type-driven tables (kind, identifier, function boundary) apply. Only
--     the Elixir grammar has a @call@ with a @target@ field.
--   * C and C++ write a type reference (@struct item *p@) and a forward
--     declaration (@struct fwd;@, @class Fwd;@) with the same specifier node
--     as the definition; a @struct@ / @union@ / @enum@ / @class@ specifier
--     without a @body@ field is renamed @<type>_reference@ so only
--     definitions are emitted.
normalizeTree :: TSNodeInfo -> TSNodeInfo
normalizeTree n
  | tsnType n == "translation_unit" = markCFileScope (normalizeNode n)
  | otherwise = normalizeNode n

-- | The per-node reshaping of 'normalizeTree' (Elixir definitions, C/C++
-- body-less specifiers).
normalizeNode :: TSNodeInfo -> TSNodeInfo
normalizeNode n =
  case elixirDefinition n of
    Just n' -> n' { tsnChildren = map normalizeNode (tsnChildren n') }
    Nothing
      | tsnType n == "export_statement", isJust (childByField "source" n)
      , isNothing (childByField "declaration" n) ->
          n { tsnType = exportFromType, tsnChildren = map normalizeNode (tsnChildren n) }
      | tsnType n `elem` bodiedSpecifierTypes, isNothing (childByField "body" n) ->
          n { tsnType = tsnType n ++ "_reference", tsnChildren = map normalizeNode (tsnChildren n) }
      | otherwise -> n { tsnChildren = map normalizeNode (tsnChildren n) }

-- | Synthetic node type of a JavaScript / TypeScript @require("./x")@ or
-- dynamic @import("./x")@ with a literal specifier (GH #393): an @Import@
-- node whose only child is the specifier string, so it gets an @imports@
-- edge like an @import@ statement. 'withImportCalls' adds one per
-- specifier as a child of the file's root, wherever the calls stand.
importCallType :: String
importCallType = "import_call"

-- | Synthetic node type of a JavaScript / TypeScript re-export
-- @export { x } from "./y"@ / @export * from "./y"@ (an @export_statement@
-- with a @source@ and no declaration): an @Export@ node with a re-export
-- @imports@ edge, instead of a transparent wrapper with no edge (GH #393).
exportFromType :: String
exportFromType = "export_from_statement"

-- | The require / dynamic-import calls of a JavaScript-family file
-- (@.ts@, @.tsx@, @.js@, @.jsx@, @.mjs@, @.cjs@, @.mts@, @.cts@, and the
-- script blocks of @.svelte@ / @.vue@ files), found anywhere in the tree —
-- in function bodies and arrow functions too (@lazy(() => import('./Page'))@),
-- which are opaque at function granularity — become 'importCallType' nodes
-- under the file's root: one per specifier, none for a specifier an
-- @import@ statement of the file already names, so the file's module is the
-- source of every @imports@ edge, ESM or CommonJS, and no specifier gets two
-- nodes. Other languages are returned unchanged (a Scala @require("…")@ is
-- an assertion, not an import).
withImportCalls :: SourceFile -> [TSNodeInfo] -> [TSNodeInfo]
withImportCalls sf roots
  | map toLower (takeExtension (sourceFilePathStr sf)) `notElem` jsFamilyExts = roots
  | otherwise = map addCalls roots
  where
    jsFamilyExts = [".ts", ".tsx", ".js", ".jsx", ".mjs", ".cjs", ".mts", ".cts", ".svelte", ".vue"]
    addCalls root
      | tsnType root `notElem` moduleTypes = root
      | otherwise =
          let calls = [ (n, str) | n <- descendants root, Just str <- [importCallSpecifier n] ]
              specOf str = stripQuotes (T.strip (tsnText str))
              esm = Set.fromList
                [ sp | n <- descendants root, tsnType n == "import_statement"
                     , Just sp <- [extractSpecifier sf n] ]
              firstPerSpec = Map.elems (Map.fromListWith (\_ older -> older)
                [ (specOf str, (n, str)) | (n, str) <- calls, not (Set.member (specOf str) esm) ])
              synthetic (n, str) = n { tsnType = importCallType, tsnFieldName = Nothing, tsnChildren = [str] }
          in root { tsnChildren = tsnChildren root ++ map synthetic firstPerSpec }
    descendants n = n : concatMap descendants (tsnChildren n)

-- | The specifier string of a @require("…")@ / @import("…")@ call whose one
-- argument is a string literal.
importCallSpecifier :: TSNodeInfo -> Maybe TSNodeInfo
importCallSpecifier n = do
  True <- Just (tsnType n == "call_expression")
  fn <- childByField "function" n
  True <- Just ((tsnType fn == "identifier" && tsnText fn == "require") || tsnType fn == "import")
  args <- childByField "arguments" n
  [str] <- Just (filter tsnIsNamed (tsnChildren args))
  True <- Just (tsnType str == "string")
  pure str

-- | C / C++ nodes whose children stand at file scope when they do
-- (declaration-symbol-shapes): preprocessor conditionals (include guards),
-- namespaces and their bodies, @extern "C"@ blocks and templates.
cFileScopeTypes :: [String]
cFileScopeTypes =
  [ "preproc_if", "preproc_ifdef", "preproc_else", "preproc_elif", "preproc_elifdef"
  , "namespace_definition", "declaration_list", "linkage_specification"
  , "template_declaration" ]

-- | Rename every declarator of a C / C++ @declaration@ that stands at file
-- scope or in a namespace (declaration-symbol-shapes D1,
-- c-declaration-prototypes D1-D2):
--
--   * an @init_declarator@, and a bare declarator that is not a function
--     (an @extern@ object, a tentative definition, @b@ of @int a = 1, b;@),
--     becomes 'cConstantDeclaratorType' when the declaration carries a
--     @const@ or @constexpr@ qualifier (@const char *p@, a pointer to const,
--     included) or the pointer nearest the name is @*const@ (@char *const
--     q@), 'cVariableDeclaratorType' otherwise;
--   * a bare declarator whose name sits directly in a function declarator
--     (@int f(void);@, @char *xstrdup(const char *);@, not the function
--     pointer @void (*cb)(int);@) becomes 'cFunctionDeclaratorType', and its
--     text the declaration's text up to the declarator plus the declarator
--     (its signature, @char *xstrdup(const char *)@).
--
-- The name comes from the declarator chain only ('cDeclaratorChain') and is
-- attached as the declarator's @name@ field. A prototype, and a bare object
-- declarator of an @extern@ declaration (or of the one-declaration form
-- @extern "C" int x;@), gets a 'cDeclarationMarkType' child; any declarator of
-- a @static@ declaration gets a 'cInternalLinkageMarkType' child, and so does
-- a @static@ file-scope @function_definition@. A declaration holding a parse
-- error outside its initialisers, or whose declarator is named by a keyword,
-- is a macro the parser misread and is left alone. Function bodies and class
-- bodies are never entered, so locals and members stay out at every
-- granularity. The declaration's @type@ specifier is copied, childless, onto
-- each renamed object declarator under the @type@ field
-- ('cDeclaredTypeType'), for its declared type.
--
-- Every renamed declarator and file-scope function definition inside a
-- namespace, or named by a qualified name (@void A::f() {}@, @int
-- Query::mode_ = 0;@), gets a 'cScopeMarkType' child holding its scope
-- (@a::b@, @A@), read back as @extra.scope@; one inside an anonymous
-- namespace has internal linkage. A prototype and a function definition get
-- a 'cParamsMarkType' child holding their parameter list without names, for
-- 'forwardDeclarations'.
markCFileScope :: TSNodeInfo -> TSNodeInfo
markCFileScope = markCScope [] False

-- | 'markCFileScope' within the namespaces @path@ (outermost first);
-- @anonymous@: inside an anonymous namespace.
markCScope :: [Text] -> Bool -> TSNodeInfo -> TSNodeInfo
markCScope path anonymous scope = scope { tsnChildren = map visit (tsnChildren scope) }
  where
    -- `extern "C" int x;`: the linkage specification's body is the one
    -- declaration, which is then an extern declaration.
    externBody c = tsnType scope == "linkage_specification" && tsnFieldName c == Just "body"
    visit c
      | tsnType c == "declaration"         = markDeclaration (externBody c) c
      | tsnType c == "function_definition" = markDefinition c
      | tsnType c == "namespace_definition" =
          case childByField "name" c of
            Just nm -> markCScope (path ++ [T.filter (/= ' ') (normalizeText (tsnText nm))]) anonymous c
            Nothing -> markCScope (path ++ ["(anonymous)"]) True c
      | tsnType c `elem` cFileScopeTypes   = markCScope path anonymous c
      | otherwise                          = c
    -- The scope mark of a node named through @declarator@: the enclosing
    -- namespaces, then the qualifier of a qualified name.
    scopeMark at declarator =
      case path ++ maybe [] pure (declarator >>= qualifierOf) of
        [] -> []
        segs -> [ (markNode at cScopeMarkType) { tsnText = T.intercalate "::" (filter (not . T.null) segs) } ]
    paramsMark at declarator =
      [ (markNode at cParamsMarkType) { tsnText = ps } | Just ps <- [declarator >>= parameterSignature] ]
    markDefinition f =
      let decl = childByField "declarator" f
          internal = anonymous || "static" `elem` storageClasses f
      in f { tsnChildren = tsnChildren f
                           ++ [ markNode f cInternalLinkageMarkType | internal ]
                           ++ scopeMark f decl ++ paramsMark f decl }
    markDeclaration externC d
      | misparsed d = d
      | otherwise =
          let storage = storageClasses d
              isExtern = externC || "extern" `elem` storage
              linkMark = [ markNode d cInternalLinkageMarkType | anonymous || "static" `elem` storage ]
              typeCopy = [ t { tsnType = cDeclaredTypeType, tsnFieldName = Just "type"
                             , tsnText = specifierHeader t, tsnChildren = [] }
                         | Just t <- [childByField "type" d] ]
              objectType nearestPointer =
                if isConstQualified d || maybe False isConstQualified nearestPointer
                  then cConstantDeclaratorType else cVariableDeclaratorType
              nameNode nameLeaf = nameLeaf { tsnFieldName = Just "name", tsnChildren = [] }
              named nameLeaf = normalizeText (tsnText nameLeaf) `notElem` cKeywords
              -- The declaration's text before its first declarator: its
              -- specifiers (`static char *`'s `static char`).
              specText = case [ k | k <- tsnChildren d, tsnFieldName k == Just "declarator" ] of
                (k0 : _) | (pre, rest) <- T.breakOn (tsnText k0) (tsnText d), not (T.null rest) -> T.strip pre
                _ -> ""
              rename k
                | tsnType k == "init_declarator"
                , Just (nameLeaf, nearestPointer, _) <- childByField "declarator" k >>= cDeclaratorChain
                , named nameLeaf =
                    k { tsnType = objectType nearestPointer
                      , tsnChildren = nameNode nameLeaf : typeCopy ++ tsnChildren k ++ linkMark
                                      ++ scopeMark k (childByField "declarator" k) }
                | tsnFieldName k == Just "declarator"
                , not (hasMissing d)
                , Just (nameLeaf, nearestPointer, isFunction) <- cDeclaratorChain k
                , named nameLeaf
                  -- `T A::f(…);` declares no prototype at namespace scope:
                  -- a member is declared in its class, so a qualified
                  -- prototype is a macro the parser misread
                , not (isFunction && qualifiedChain k) =
                    if isFunction
                      then k { tsnType = cFunctionDeclaratorType
                             , tsnText = T.strip (specText <> " " <> tsnText k)
                             , tsnChildren = nameNode nameLeaf : tsnChildren k
                                             ++ markNode k cBareDeclaratorMarkType
                                             : markNode k cDeclarationMarkType : linkMark
                                             ++ scopeMark k (Just k) ++ paramsMark k (Just k) }
                      else k { tsnType = objectType nearestPointer
                             , tsnChildren = nameNode nameLeaf : typeCopy ++ tsnChildren k
                                             ++ markNode k cBareDeclaratorMarkType
                                             : [ markNode k cDeclarationMarkType | isExtern ] ++ linkMark
                                             ++ scopeMark k (Just k) }
                | otherwise = k
          in d { tsnChildren = map rename (tsnChildren d) }
    storageClasses n = [ T.strip (tsnText c) | c <- tsnChildren n, tsnType c == "storage_class_specifier" ]
    -- The qualifier of a qualified declarator name (`A::f` gives `A`,
    -- `a::B::f` gives `a::B`), if the chain reaches one.
    qualifierOf n
      | tsnType n `elem` ["qualified_identifier", "scoped_identifier"] =
          let t = T.filter (/= ' ') (normalizeText (tsnText n))
              (pre, _) = T.breakOnEnd "::" t
          in if T.null pre then Nothing else Just (T.dropEnd 2 pre)
      | otherwise = declaratorChild n >>= qualifierOf
    declaratorChild n = case childByField "declarator" n of
      Just c  -> Just c
      Nothing | tsnType n `elem` ["reference_declarator", "parenthesized_declarator"] ->
        listToMaybe [ c | c <- tsnChildren n, tsnIsNamed c
                        , "_declarator" `T.isSuffixOf` T.pack (tsnType c)
                          || tsnType c `elem` ["identifier", "qualified_identifier", "scoped_identifier"] ]
              | otherwise -> Nothing
    -- The parameter list of the function declarator nearest the name, each
    -- parameter without its name and whitespace (`const char *s` gives
    -- `constchar*`); `(void)` is the empty list.
    parameterSignature n =
      case [ f | f <- chainOf n, tsnType f == "function_declarator" ] of
        [] -> Nothing
        fs -> do
          plist <- childByField "parameters" (last fs)
          let ps = [ paramText p | p <- tsnChildren plist, tsnIsNamed p, tsnType p /= "comment" ]
          pure (if ps == ["void"] then "" else T.intercalate "," ps)
    chainOf n = n : maybe [] chainOf (declaratorChild n)
    -- The parameter's tokens without the name its declarator declares
    -- (found by position, so `int a[na]` keeps `na`), a default value,
    -- comments and namespace qualifiers (`fmt::file&` and `file&` are one
    -- type written two ways).
    paramText p =
      let nameAt = case childByField "declarator" p >>= cDeclaratorChain of
            Just (leaf, _, _) -> Just (tsnType leaf, tsnStartRow leaf, tsnStartCol leaf)
            Nothing           -> Nothing
          render n
            | Just (tsnType n, tsnStartRow n, tsnStartCol n) == nameAt = ""
            | tsnFieldName n `elem` [Just "default_value", Just "scope", Just "namespace"] = ""
            | tsnType n == "comment" = ""
            | not (tsnIsNamed n) && tsnText n `elem` ["=", "::"] = ""
            | null (tsnChildren n) = tsnText n
            | otherwise = T.concat (map render (tsnChildren n))
      in T.filter (\c -> c /= ' ' && c /= '\t' && c /= '\n') (render p)
    qualifiedChain n = tsnType n `elem` ["qualified_identifier", "scoped_identifier"]
                       || maybe False qualifiedChain (childByField "declarator" n)
    markNode at ty = at { tsnType = ty, tsnFieldName = Nothing, tsnText = "", tsnIsNamed = False, tsnChildren = [] }
    -- A parse error in the declaration's specifiers or declarators (not in
    -- an initialiser: tmux's `.usage = "…" CMD_TARGET_SESSION_USAGE` holds
    -- one, and its entry is still a real definition): an ERROR node, or a
    -- token the parser inserted as MISSING, which is the only zero-width node
    -- a declaration holds (gtest's `T A::f(…)` followed by a lock-annotation
    -- macro and a body parses as a declaration closed by a missing `;`).
    misparsed n = tsnType n == "ERROR" || any misparsed (filter (not . isValue) (tsnChildren n))
    -- c-declaration-prototypes: a declaration without initialiser is also
    -- misread when the parser inserted a MISSING token, the only zero-width
    -- node a declaration holds (gtest's `T A::f(…)` followed by a
    -- lock-annotation macro and a body parses as a declaration closed by a
    -- missing `;`). Only bare declarators are held to it, so no node emitted
    -- before that change is dropped.
    hasMissing n = zeroWidth n || any hasMissing (filter (not . isValue) (tsnChildren n))
    zeroWidth n = tsnStartRow n == tsnEndRow n && tsnStartCol n == tsnEndCol n
    isValue c = tsnFieldName c == Just "value"
    isConstQualified n = any (\q -> tsnType q == "type_qualifier"
                                    && T.strip (tsnText q) `elem` ["const", "constexpr"])
                             (tsnChildren n)

-- | Synthetic node type of a C/C++ file- or namespace-level function
-- prototype (c-declaration-prototypes D1), see 'markCFileScope'.
cFunctionDeclaratorType :: String
cFunctionDeclaratorType = "c_function_declarator"

-- | Synthetic, unnamed and childless child of a renamed C/C++ declarator that
-- declares without defining: a prototype or an @extern@ object without
-- initialiser. Read back as @extra.declaration = true@ ('cDeclarationMarks').
cDeclarationMarkType :: String
cDeclarationMarkType = "c_declaration_mark"

-- | Synthetic, unnamed and childless child of a renamed C/C++ declarator or
-- file-scope function definition whose storage class is @static@. Read back
-- as @extra.linkage = "internal"@ ('cDeclarationMarks').
cInternalLinkageMarkType :: String
cInternalLinkageMarkType = "c_internal_linkage_mark"

-- | Synthetic, unnamed and childless child of a renamed C/C++ declarator
-- without initialiser (a prototype, an @extern@ declaration, a tentative
-- definition), for the per-file filter 'forwardDeclarations'; no @extra@ key.
cBareDeclaratorMarkType :: String
cBareDeclaratorMarkType = "c_bare_declarator_mark"

-- | Synthetic, unnamed and childless child of a C/C++ symbol inside a
-- namespace or named by a qualified name; its text is the scope (@a::b@).
-- Read back as @extra.scope@ ('cDeclarationMarks').
cScopeMarkType :: String
cScopeMarkType = "c_scope_mark"

-- | Synthetic, unnamed and childless child of a C/C++ prototype or function
-- definition; its text is the parameter list without names, for
-- 'forwardDeclarations' ('cParameterSignature'); no @extra@ key.
cParamsMarkType :: String
cParamsMarkType = "c_params_mark"

-- | The parameter list a C/C++ prototype or function definition carries.
cParameterSignature :: TSNodeInfo -> Maybe Text
cParameterSignature n = listToMaybe [ tsnText c | c <- tsnChildren n, tsnType c == cParamsMarkType ]

-- | Whether a node is a renamed C/C++ declarator without initialiser.
isBareCDeclarator :: TSNodeInfo -> Bool
isBareCDeclarator n = any (\c -> tsnType c == cBareDeclaratorMarkType) (tsnChildren n)

-- | The @extra@ keys of a node's declaration marks ('markCFileScope'); empty
-- for every node that carries none, which is every non-C/C++ node.
cDeclarationMarks :: TSNodeInfo -> [(Text, Value)]
cDeclarationMarks n =
  [ ("declaration", Bool True) | has cDeclarationMarkType ]
  ++ [ ("linkage", String "internal") | has cInternalLinkageMarkType ]
  ++ [ ("scope", String (tsnText c)) | c <- take 1 (filter ((== cScopeMarkType) . tsnType) (tsnChildren n)) ]
  where has t = any (\c -> tsnType c == t) (tsnChildren n)

-- | The declared type of a C / C++ declaration as written before its
-- declarators: a specifier with a body is cut before the body
-- (@struct pt { int x; }@ gives @struct pt@, an anonymous
-- @struct { … }@ gives @struct <anonymous>@); any other specifier is kept.
specifierHeader :: TSNodeInfo -> Text
specifierHeader t = case childByField "body" t of
  Just body | tsnType t `elem` bodiedSpecifierTypes ->
    let header = T.strip (normalizeText (fst (T.breakOn (tsnText body) (tsnText t))))
    in if isJust (childByField "name" t) then header else header <> " <anonymous>"
  _ -> tsnText t

-- | The name a C / C++ declarator declares, found through its declarator
-- chain only — never in an initialiser — with the pointer declarator nearest
-- the name, if any, and whether the name stands directly in a function
-- declarator (a prototype: @f@ of @int f(void)@ and of @char *f(void)@, not
-- @cb@ of @void (*cb)(int)@, whose nearest layer is the pointer). The chain
-- descends a @declarator@ field (@pointer_declarator@, @array_declarator@,
-- @function_declarator@) or, for the field-less layers (@reference_declarator@
-- @&r@, @parenthesized_declarator@ @(*cb)@), the first named child that is a
-- name or a declarator; parenthesised layers are transparent to the function
-- test (@int (f)(void)@ is a prototype). 'Nothing' when the chain ends
-- elsewhere (a @template_function@ or a structured binding): such a
-- declarator is not emitted.
cDeclaratorChain :: TSNodeInfo -> Maybe (TSNodeInfo, Maybe TSNodeInfo, Bool)
cDeclaratorChain = go Nothing Nothing
  where
    go ptr layer n
      -- `Query::mode_` is named `mode_`, as a member function defined out of
      -- its class is ('extractIdentifier').
      | tsnType n `elem` ["qualified_identifier", "scoped_identifier"]
      , Just nm <- childByField "name" n = go ptr layer nm
      | tsnType n `elem` nameLeaves = Just (n, ptr, layer == Just "function_declarator")
      | otherwise =
          let ptr' = case tsnType n of
                "pointer_declarator"       -> Just n
                "parenthesized_declarator" -> ptr
                _                          -> Nothing
              layer' = if tsnType n == "parenthesized_declarator" then layer else Just (tsnType n)
          in case childByField "declarator" n of
               Just c -> go ptr' layer' c
               Nothing
                 | tsnType n `elem` ["reference_declarator", "parenthesized_declarator"] ->
                     case filter (\c -> tsnIsNamed c && (tsnType c `elem` nameLeaves
                                                         || "_declarator" `T.isSuffixOf` T.pack (tsnType c)))
                                 (tsnChildren n) of
                       (c : _) -> go ptr' layer' c
                       []      -> Nothing
                 | otherwise -> Nothing
    nameLeaves = [ "identifier", "field_identifier", "qualified_identifier", "scoped_identifier"
                 , "destructor_name", "operator_name" ]

-- | C and C++ keywords: a declarator "named" by one is a macro the parser
-- misread (@FMT_END_NAMESPACE static_assert(…);@ parses as a declaration of
-- @static_assert@), never a symbol.
cKeywords :: [Text]
cKeywords =
  [ "alignas", "alignof", "asm", "auto", "bool", "break", "case", "catch", "char"
  , "char8_t", "char16_t", "char32_t", "class", "co_await", "co_return", "co_yield"
  , "concept", "const", "consteval", "constexpr", "constinit", "const_cast", "continue"
  , "decltype", "default", "delete", "do", "double", "dynamic_cast", "else", "enum"
  , "explicit", "export", "extern", "false", "float", "for", "friend", "goto", "if"
  , "inline", "int", "long", "mutable", "namespace", "new", "noexcept", "nullptr"
  , "operator", "private", "protected", "public", "register", "reinterpret_cast"
  , "requires", "restrict", "return", "short", "signed", "sizeof", "static"
  , "static_assert", "static_cast", "struct", "switch", "template", "this"
  , "thread_local", "throw", "true", "try", "typedef", "typeid", "typename", "union"
  , "unsigned", "using", "virtual", "void", "volatile", "wchar_t", "while"
  , "_Alignas", "_Alignof", "_Atomic", "_Bool", "_Complex", "_Generic", "_Imaginary"
  , "_Noreturn", "_Static_assert", "_Thread_local" ]

-- | The renamed node of an Elixir definition call, if @n@ is one.
elixirDefinition :: TSNodeInfo -> Maybe TSNodeInfo
elixirDefinition n
  | tsnType n /= "call" = Nothing
  | otherwise = do
      target <- childByField "target" n
      guard' (tsnType target == "identifier")
      newType <- lookup (tsnText target) elixirMacros
      let args = [ a | c <- tsnChildren n, tsnType c == "arguments", a <- filter tsnIsNamed (tsnChildren c) ]
      nameNode <- case args of
        (a : _) -> definedName a
        []      -> Nothing
      pure n { tsnType = newType
             , tsnChildren = nameNode { tsnFieldName = Just "name", tsnChildren = [] }
                             : tsnChildren n }
  where
    guard' b = if b then Just () else Nothing
    elixirMacros =
      [ ("defmodule", elixirModuleType), ("defprotocol", elixirModuleType)
      , ("defimpl", elixirModuleType)
      , ("def", elixirFunctionType), ("defp", elixirFunctionType)
      , ("defmacro", elixirFunctionType), ("defmacrop", elixirFunctionType)
      , ("defguard", elixirFunctionType), ("defguardp", elixirFunctionType)
      , ("defdelegate", elixirFunctionType)
      , ("alias", elixirImportType), ("import", elixirImportType)
      , ("require", elixirImportType), ("use", elixirImportType)
      ]
    -- `Shop.Cart` (alias), `helper` (identifier), `total(c)` (call whose
    -- target is the name), `total(c) when c > 0` (binary operator whose left
    -- operand is the head).
    definedName a = case tsnType a of
      t | t `elem` ["alias", "identifier", "atom"] -> Just a
      "call" -> childByField "target" a >>= \t ->
                  if tsnType t `elem` ["identifier", "alias"] then Just t else Nothing
      "binary_operator" -> childByField "left" a >>= definedName
      _ -> Nothing
