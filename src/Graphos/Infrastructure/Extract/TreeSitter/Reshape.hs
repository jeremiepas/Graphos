{-# LANGUAGE OverloadedStrings #-}
-- | Per-grammar reshaping of a parsed tree before the whitelist walk of
-- "Graphos.Infrastructure.Extract.TreeSitter.Convert"
-- (remaining-language-grammars).
--
-- The Nix, Lua, Zig, Julia, Swift, Dart, Objective-C and PowerShell grammars
-- do not tell their definitions apart by node type alone, or name them
-- through a path the shared identifier lookup does not follow (a Julia
-- function is named by the callee of its signature, a Swift @struct@ is a
-- @class_declaration@ whose keyword says @struct@, a Dart method body is the
-- sibling of its signature). 'reshapeFor' renames each definition to one of
-- the synthetic 'reshapedTypes' and gives it a leading @name@-field child
-- holding the defined name, so the type-driven tables of @Convert@ (kind,
-- identifier, function boundary, import specifier) apply unchanged. An import
-- becomes a 'reshapedImportType' node whose first child is a @string@ node
-- holding the specifier, which @Convert@ resolves like any quoted specifier
-- (a relative path against the importing file, anything else to
-- @external:<specifier>@).
--
-- Every other grammar is returned as parsed.
module Graphos.Infrastructure.Extract.TreeSitter.Reshape
  ( reshapeFor
  , reshapedTypes
  , reshapedBoundaryTypes
  , reshapedImportType
  , reshapedKind
  , isAbsoluteSpec
  , isForeignDotM
  ) where

import Data.Char (isSpace, toLower)
import Data.List (find)
import Data.Maybe (fromMaybe, isJust, listToMaybe, mapMaybe)
import Data.Text (Text)
import qualified Data.Text as T

import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..), childByField)

-- ───────────────────────────────────────────────
-- Synthetic node types
-- ───────────────────────────────────────────────

-- | The synthetic node types 'reshapeFor' produces, with the node kind each
-- maps to. They are API-surface definitions at 'GranularityFunction'.
reshapedTypes :: [(String, String)]
reshapedTypes =
  [ ("def_function", "Function")
  , ("def_method", "Method")
  , ("def_constructor", "Constructor")
  , ("def_macro", "Macro")
  , ("def_class", "Class")
  , ("def_struct", "Struct")
  , ("def_union", "Union")
  , ("def_enum", "Enum")
  , ("def_interface", "Interface")
  , ("def_mixin", "Mixin")
  , ("def_impl", "Impl")
  , ("def_type", "Type")
  , ("def_module", "Module")
  , ("def_variable", "Variable")
  , ("def_constant", "Constant")
  , ("def_property", "Property")
  , (reshapedImportType, "Import")
  ]

-- | Synthetic types whose body is opaque at 'GranularityFunction'.
reshapedBoundaryTypes :: [String]
reshapedBoundaryTypes = ["def_function", "def_method", "def_constructor", "def_macro"]

-- | Synthetic type of an import whose first child holds the specifier.
reshapedImportType :: String
reshapedImportType = "def_import"

-- | Node kind of a synthetic type.
reshapedKind :: String -> Maybe String
reshapedKind t = lookup t reshapedTypes

-- ───────────────────────────────────────────────
-- Entry point
-- ───────────────────────────────────────────────

-- | Reshape the roots of a tree parsed with @grammar@ (the grammar name of
-- @getGrammarPtr@). Grammars without rules are returned unchanged.
reshapeFor :: String -> [TSNodeInfo] -> [TSNodeInfo]
reshapeFor grammar = case grammar of
  "nix"        -> map (walk nixRules . nixTopLevel)
  "lua"        -> map (walk luaRules)
  "zig"        -> map (walk zigRules)
  "julia"      -> map (walk juliaRules)
  "swift"      -> map (walk swiftRules)
  "dart"       -> map (walk dartRules . dartTopLevel)
  "objc"       -> map (walk objcRules)
  "powershell" -> map (walk psRules)
  _            -> id

-- | A node rule (a replacement for a node, read on the node as parsed) and a
-- sibling rule (applied to every child list before its nodes).
data Rules = Rules
  { rNode     :: TSNodeInfo -> Maybe TSNodeInfo
  , rSiblings :: [TSNodeInfo] -> [TSNodeInfo]
  }

nodeRules :: (TSNodeInfo -> Maybe TSNodeInfo) -> Rules
nodeRules f = Rules f id

-- | Top-down rewrite: a node is replaced by its rule, then the children of
-- the result are rewritten (so a replacement keeps its definitions nested).
walk :: Rules -> TSNodeInfo -> TSNodeInfo
walk rules n =
  let n' = fromMaybe n (rNode rules n)
  in n' { tsnChildren = map (walk rules) (rSiblings rules (tsnChildren n')) }

-- ───────────────────────────────────────────────
-- Builders
-- ───────────────────────────────────────────────

-- | A definition of synthetic type @ty@ named by @name@ (a leading
-- @name@-field child; the node's other children are kept).
--
-- A name that is empty once stripped (the zero-width @MISSING@ identifier
-- tree-sitter inserts in @const = struct {};@) is no name: the node is left
-- as parsed, so it is no definition.
define :: String -> Maybe TSNodeInfo -> TSNodeInfo -> TSNodeInfo
define ty name n = case name of
  Just nm | blank nm -> n
  _ -> n { tsnType = ty, tsnChildren = maybe [] pure name ++ tsnChildren n }

-- | 'define' for a definition that must be named: 'Nothing' (no reshaping)
-- when the name is absent or blank.
defineNamed :: String -> Maybe TSNodeInfo -> TSNodeInfo -> Maybe TSNodeInfo
defineNamed ty name n = case name of
  Just nm | not (blank nm) -> Just (define ty name n)
  _ -> Nothing

blank :: TSNodeInfo -> Bool
blank = T.null . T.strip . tsnText

-- | A @name@-field leaf holding the text of @at@.
nameOf :: TSNodeInfo -> TSNodeInfo
nameOf at = at { tsnFieldName = Just "name", tsnChildren = [], tsnIsNamed = True }

-- | A @name@-field leaf holding @t@, positioned at @at@.
nameText :: TSNodeInfo -> Text -> TSNodeInfo
nameText at t = (nameOf at) { tsnType = "identifier", tsnText = t }

-- | An import of @spec@ spanning @at@ (its text is the import's signature).
importOf :: TSNodeInfo -> Text -> TSNodeInfo
importOf at spec =
  at { tsnType = reshapedImportType
     , tsnIsNamed = True
     , tsnChildren = [ (nameOf at) { tsnType = "string", tsnFieldName = Nothing, tsnText = spec } ] }

-- | A non-whitelisted node grouping several imports of one statement.
importGroup :: TSNodeInfo -> [TSNodeInfo] -> TSNodeInfo
importGroup at imps = at { tsnType = "import_group", tsnChildren = imps }

named :: TSNodeInfo -> [TSNodeInfo]
named = filter tsnIsNamed . tsnChildren

firstNamed :: TSNodeInfo -> Maybe TSNodeInfo
firstNamed = listToMaybe . named

childOfType :: String -> TSNodeInfo -> Maybe TSNodeInfo
childOfType ty = find ((== ty) . tsnType) . tsnChildren

childrenOfType :: String -> TSNodeInfo -> [TSNodeInfo]
childrenOfType ty = filter ((== ty) . tsnType) . tsnChildren

-- | First descendant (pre-order, @n@ included) of one of the types.
descendantOf :: [String] -> TSNodeInfo -> Maybe TSNodeInfo
descendantOf tys n
  | tsnType n `elem` tys = Just n
  | otherwise = listToMaybe (mapMaybe (descendantOf tys) (tsnChildren n))

-- | Text of a string-literal node, without its quotes.
unquote :: Text -> Text
unquote t0 =
  let t = T.strip t0
  in case T.uncons t of
       Just (q, rest) | q `elem` ("\"'`" :: String), Just (body, q') <- T.unsnoc rest, q' == q -> body
       _ -> t

-- | A relative-path specifier: kept when it already starts with @.@ or @/@,
-- prefixed with @./@ otherwise.
relativeSpec :: Text -> Text
relativeSpec s
  | "." `T.isPrefixOf` s || isAbsoluteSpec s = s
  | otherwise = "./" <> s

-- | An absolute path (@/etc/x@, @C:\\x@, @C:/x@): never a repository file,
-- so its import goes to @external:<path>@.
isAbsoluteSpec :: Text -> Bool
isAbsoluteSpec s = "/" `T.isPrefixOf` s || "\\" `T.isPrefixOf` s || drive
  where
    drive = case T.unpack (T.take 3 s) of
      [c, ':', sep] -> isAsciiLetter c && sep `elem` ("/\\" :: String)
      [c, ':']      -> isAsciiLetter c
      _             -> False
    isAsciiLetter c = (c >= 'a' && c <= 'z') || (c >= 'A' && c <= 'Z')

-- ───────────────────────────────────────────────
-- Nix
-- ───────────────────────────────────────────────

-- | The bindings of a Nix file's top-level attribute set and @let@ block,
-- looked for through the file's function header, @let … in@, @with …;@ and
-- parentheses, become 'def_variable' (or 'def_function' when the value is a
-- function), named by their attribute path. Nested attribute sets are
-- values, not definitions.
nixTopLevel :: TSNodeInfo -> TSNodeInfo
nixTopLevel root
  | tsnType root == "source_code" = root { tsnChildren = map top (tsnChildren root) }
  | otherwise = root
  where
    top e = case tsnType e of
      "function_expression"      -> onField "body" top e
      "with_expression"          -> onField "body" top e
      "parenthesized_expression" -> e { tsnChildren = map top (tsnChildren e) }
      "let_expression"           -> onField "body" top (e { tsnChildren = map bindingSet (tsnChildren e) })
      t | t `elem` ["attrset_expression", "rec_attrset_expression", "let_attrset_expression"] ->
            e { tsnChildren = map bindingSet (tsnChildren e) }
      _ -> e
    onField f g e = e { tsnChildren = [ if tsnFieldName c == Just f then g c else c | c <- tsnChildren e ] }
    bindingSet s
      | tsnType s == "binding_set" = s { tsnChildren = map binding (tsnChildren s) }
      | otherwise = s
    binding b
      | tsnType b == "binding", Just path <- childByField "attrpath" b =
          let ty = case childByField "expression" b of
                     Just v | tsnType v == "function_expression" -> "def_function"
                     _ -> "def_variable"
          in define ty (Just (nameOf path)) b
      | otherwise = b

-- | @import <path>@ and @callPackage <path>@: an import of the path (a
-- relative path resolves to the repository file, @<nixpkgs>@ to
-- @external:nixpkgs@).
nixRules :: Rules
nixRules = nodeRules $ \n -> case tsnType n of
  "apply_expression" -> do
    f <- childByField "function" n
    arg <- childByField "argument" n
    let callee = T.strip (tsnText f)
    if callee == "import" || "callPackage" `T.isSuffixOf` callee
      then case tsnType arg of
        "path_expression"  -> Just (importOf n (nixPath (T.strip (tsnText arg))))
        "spath_expression" -> Just (importOf n (T.dropAround (`elem` ("<>" :: String)) (T.strip (tsnText arg))))
        _                  -> Nothing
      else Nothing
  _ -> Nothing

-- | The written path of a Nix import with redundant @.@ segments removed
-- (@././x.nix@ → @./x.nix@, @./.@ → @.@). Whether an extension-less path is
-- a directory (read as @<path>/default.nix@) is decided by the corpus import
-- pass, which knows the files of the build.
nixPath :: Text -> Text
nixPath p0 =
  let p = T.dropWhileEnd (== '/') p0
      (lead, segs) = case T.splitOn "/" p of
        ("" : rest) -> ("/", rest)
        ("." : rest) -> ("./", rest)
        rest@(x : _) | x /= "..", not ("~" `T.isPrefixOf` x) -> ("./", rest)  -- `lib/x.nix` is relative
        rest -> ("", rest)
      kept = filter (\x -> x /= "." && not (T.null x)) segs
  in case (lead, kept) of
       ("./", []) -> "."
       ("/", [])  -> "/"
       _          -> lead <> T.intercalate "/" kept

-- ───────────────────────────────────────────────
-- Lua
-- ───────────────────────────────────────────────

-- | Lua: @function a.b:c() end@ is already a named @function_declaration@;
-- @x = function() end@ (an assignment of one function) and @{ f = function()
-- end }@ (a table field) become 'def_function' named by the target;
-- @require "m"@ / @require("m")@ is an import of @m@. Every function
-- expression is renamed @lua_function_body@: the definition is the
-- assignment or field holding it, and a callback (@pcall(function() end)@)
-- is no definition at all.
luaRules :: Rules
luaRules = nodeRules $ \n -> case tsnType n of
  "function_definition" -> Just (n { tsnType = "lua_function_body" })
  "function_call"
    | Just f <- childByField "name" n, T.strip (tsnText f) == "require" -> do
        s <- childByField "arguments" n >>= descendantOf ["string"]
        let content = maybe (unquote (tsnText s)) tsnText (childByField "content" s)
        pure (importOf n content)
  "assignment_statement"
    | [vl] <- childrenOfType "variable_list" n
    , [el] <- childrenOfType "expression_list" n
    , [target] <- named vl
    , [value] <- named el
    , tsnType value == "function_definition" ->
        defineNamed "def_function" (Just (nameOf target)) n
  "field"
    | Just k <- childByField "name" n
    , Just v <- childByField "value" n
    , tsnType v == "function_definition" ->
        defineNamed "def_function" (Just (nameOf k)) n
  _ -> Nothing

-- ───────────────────────────────────────────────
-- Zig
-- ───────────────────────────────────────────────

-- | Zig: a @Decl@ holding an @FnProto@ is a 'def_function'; a @Decl@ holding
-- a @VarDecl@ is named by the declared identifier and classified by its value
-- (a @struct@ / @enum@ / @union@ / @opaque@ container, an error set, an
-- @@import("…")@, else a constant or a variable); a @test "name" {}@ block is
-- a 'def_function' named @test "name"@.
zigRules :: Rules
zigRules = nodeRules $ \n -> case tsnType n of
  "Decl"
    | Just fp <- childOfType "FnProto" n ->
        defineNamed "def_function" (nameOf <$> childByField "function" fp) n
    | Just vd <- childOfType "VarDecl" n -> do
        nameNode <- childByField "variable_type_function" vd
        if blank nameNode then Nothing else case zigValue vd of
          Just (ZigImport spec) -> Just (importOf n spec)
          Just (ZigContainer ty) -> defineNamed ty (Just (nameOf nameNode)) n
          Nothing ->
            let ty = if "const" `elem` take 3 (T.words (tsnText vd)) then "def_constant" else "def_variable"
            in defineNamed ty (Just (nameOf nameNode)) n
  "TestDecl" ->
    let label = T.strip (T.takeWhile (/= '{') (tsnText n))
    in Just (define "def_function" (Just (nameText n label)) n)
  _ -> Nothing

data ZigValue = ZigImport Text | ZigContainer String

-- | What a @VarDecl@'s value (its last @ErrorUnionExpr@; a type annotation
-- comes first) declares.
zigValue :: TSNodeInfo -> Maybe ZigValue
zigValue vd = do
  value <- listToMaybe (reverse (childrenOfType "ErrorUnionExpr" vd))
  suffix <- firstNamed value
  case named suffix of
    (c : rest)
      | tsnType c == "ContainerDecl" ->
          let kw = maybe "" (T.toLower . tsnText) (childOfType "ContainerDeclType" c)
              -- `union(enum)` is a tagged union, so `union` is tested first
              ty | "struct" `T.isInfixOf` kw = "def_struct"
                 | "union" `T.isInfixOf` kw  = "def_union"
                 | "enum" `T.isInfixOf` kw   = "def_enum"
                 | otherwise                 = "def_type"
          in Just (ZigContainer ty)
      | tsnType c == "ErrorSetDecl" -> Just (ZigContainer "def_type")
      | tsnType c == "BUILTINIDENTIFIER", T.strip (tsnText c) == "@import"
      , (args : _) <- rest, tsnType args == "FnCallArguments"
      , Just s <- descendantOf ["STRINGLITERALSINGLE"] args ->
          Just (ZigImport (zigSpec (unquote (tsnText s))))
    _ -> Nothing
  where
    -- @@import("std")@ names a package, @@import("util.zig")@ a file
    -- relative to the importing one.
    zigSpec s
      | ".zig" `T.isSuffixOf` s || ".zon" `T.isSuffixOf` s = relativeSpec s
      | otherwise = s

-- ───────────────────────────────────────────────
-- Julia
-- ───────────────────────────────────────────────

-- | Julia: @module@ ('def_module'), @function@ / @macro@ (named by the callee
-- of their signature, through @where@ and return-type annotations), the
-- short form @f(x) = …@, @struct@ ('def_struct'), @abstract type@ /
-- @primitive type@ ('def_type'), @const@ ('def_constant'); @using@ /
-- @import@ give one import per module (leading dots dropped), and
-- @include("file.jl")@ an import of that file.
juliaRules :: Rules
juliaRules = nodeRules $ \n -> case tsnType n of
  "module_definition" -> Just (n { tsnType = "def_module" })
  "function_definition" -> Just (define "def_function" (signatureName n) n)
  "macro_definition" -> Just (define "def_macro" (signatureName n) n)
  "assignment"
    | Just lhs <- firstNamed n, isCallLike lhs, Just nm <- juliaHead lhs ->
        Just (define "def_function" (Just (nameOf nm)) n)
  "struct_definition" -> defineNamed "def_struct" (typeHeadName n) n
  "abstract_definition" -> defineNamed "def_type" (typeHeadName n) n
  "primitive_definition" -> defineNamed "def_type" (typeHeadName n) n
  "const_statement"
    | Just a <- childOfType "assignment" n, Just lhs <- firstNamed a ->
        Just (n { tsnType = "def_constant"
                , tsnChildren = [nameOf (fromMaybe lhs (juliaPlainName lhs))] })
  t | t `elem` ["import_statement", "using_statement"] ->
        Just (importGroup n [ importOf p (T.dropWhile (== '.') spec)
                            | p <- named n, Just spec <- [importedModule p] ])
  "call_expression"
    | Just f <- firstNamed n, tsnType f == "identifier", tsnText f == "include"
    , Just s <- childOfType "argument_list" n >>= descendantOf ["string_literal"] ->
        Just (importOf n (relativeSpec (unquote (tsnText s))))
  _ -> Nothing
  where
    signatureName n = childOfType "signature" n >>= juliaHead >>= pure . nameOf
    typeHeadName n = childOfType "type_head" n >>= juliaTypeName >>= pure . nameOf
    importedModule p = case tsnType p of
      "import_path"     -> Just (T.strip (tsnText p))
      "identifier"      -> Just (T.strip (tsnText p))
      "import_alias"    -> firstNamed p >>= importedModule
      "selected_import" -> firstNamed p >>= importedModule
      _                 -> Nothing

-- | Whether a left-hand side is a call head (@f(x)@, @f(x) where T@,
-- @f(x)::T@), i.e. the assignment defines a function.
isCallLike :: TSNodeInfo -> Bool
isCallLike n = case tsnType n of
  "call_expression" -> True
  t | t `elem` ["where_expression", "typed_expression"] -> maybe False isCallLike (firstNamed n)
  _ -> False

-- | The function name of a signature or call head: the callee of the call,
-- through @where@ clauses, return-type annotations and type parameters.
juliaHead :: TSNodeInfo -> Maybe TSNodeInfo
juliaHead n = case tsnType n of
  "identifier"       -> Just n
  "field_expression" -> Just n
  "operator"         -> Just n
  t | t `elem` ["signature", "call_expression", "where_expression", "typed_expression"
               , "parametrized_type_expression"] -> firstNamed n >>= juliaHead
  _ -> Nothing

-- | The type name of a @type_head@ (@P{T} <: Q@ is named @P@).
juliaTypeName :: TSNodeInfo -> Maybe TSNodeInfo
juliaTypeName n = case tsnType n of
  "identifier" -> Just n
  t | t `elem` ["type_head", "binary_expression", "parametrized_type_expression"] ->
        firstNamed n >>= juliaTypeName
  _ -> Nothing

-- | The bare name of @x::T@.
juliaPlainName :: TSNodeInfo -> Maybe TSNodeInfo
juliaPlainName n = case tsnType n of
  "identifier"       -> Just n
  "typed_expression" -> firstNamed n >>= juliaPlainName
  _                  -> Nothing

-- ───────────────────────────────────────────────
-- Swift
-- ───────────────────────────────────────────────

-- | Swift: @class_declaration@ is renamed by its keyword (@class@ / @actor@
-- → 'def_class', @struct@, @enum@, @extension@ → 'def_impl'); @protocol@ is
-- a 'def_interface', @typealias@ a 'def_type', @init@ a 'def_constructor';
-- @import M@ is an import of @M@. @func@ is already a named
-- @function_declaration@.
swiftRules :: Rules
swiftRules = nodeRules $ \n -> case tsnType n of
  "class_declaration" ->
    let kw = maybe (keywordOf n) (T.strip . tsnText) (childByField "declaration_kind" n)
        ty = case kw of
               "struct"    -> "def_struct"
               "enum"      -> "def_enum"
               "extension" -> "def_impl"
               _           -> "def_class"
    in Just (n { tsnType = ty })
  "protocol_declaration" -> Just (n { tsnType = "def_interface" })
  "typealias_declaration" -> Just (n { tsnType = "def_type" })
  "init_declaration" -> Just (define "def_constructor" (Just (nameText n "init")) n)
  "import_declaration" ->
    Just (importOf n (maybe (T.strip (lastWord (tsnText n))) (T.strip . tsnText) (childOfType "identifier" n)))
  _ -> Nothing
  where
    keywordOf n = fromMaybe "" (listToMaybe [ T.strip (tsnText c) | c <- tsnChildren n, not (tsnIsNamed c) ])
    lastWord t = fromMaybe t (listToMaybe (reverse (T.words t)))

-- ───────────────────────────────────────────────
-- Dart
-- ───────────────────────────────────────────────

-- | Dart writes a function or method as a signature followed by a sibling
-- @function_body@: the pair becomes one 'def_function' (or
-- 'def_constructor') holding both, so the body is the definition's own.
-- A body-less signature (an abstract method) is a definition too.
dartRules :: Rules
dartRules = Rules dartNode dartSiblings
  where
    dartNode n = case tsnType n of
      "declaration"
        | Just sig <- find (isSignature . tsnType) (tsnChildren n) -> Just (dartDefinition sig n)
      "mixin_declaration" -> defineNamed "def_mixin" (nameOf <$> childOfType "identifier" n) n
      "extension_declaration" -> Just (n { tsnType = "def_impl" })
      "import_or_export" -> dartImport n
      "part_directive" -> dartImport n
      _ -> Nothing
    dartSiblings (s : b : rest)
      | tsnType s `elem` ["method_signature", "function_signature", "getter_signature", "setter_signature"]
      , tsnType b == "function_body" =
          -- the signature is renamed inside the merged node, so the pair is
          -- not merged again when the walk reaches the node's own children
          let merged = s { tsnEndRow = tsnEndRow b, tsnEndCol = tsnEndCol b
                         , tsnChildren = [s { tsnType = "definition_signature" }, b] }
          in dartDefinition (signatureOf s) merged : dartSiblings rest
    dartSiblings (c : rest) = c : dartSiblings rest
    dartSiblings [] = []
    -- @method_signature@ wraps the actual signature
    signatureOf s
      | tsnType s == "method_signature", Just inner <- find (isSignature . tsnType) (tsnChildren s) = inner
      | otherwise = s
    isSignature t = t `elem`
      [ "function_signature", "getter_signature", "setter_signature", "constructor_signature"
      , "factory_constructor_signature", "redirecting_factory_constructor_signature"
      , "constant_constructor_signature", "operator_signature", "method_signature" ]

-- | The definition of signature @sig@, spanning @n@.
dartDefinition :: TSNodeInfo -> TSNodeInfo -> TSNodeInfo
dartDefinition sig0 n =
  let sig = case tsnType sig0 of
              "method_signature" -> fromMaybe sig0 (firstNamed sig0)
              _ -> sig0
      ctor = tsnType sig `elem` [ "constructor_signature", "factory_constructor_signature"
                                , "redirecting_factory_constructor_signature"
                                , "constant_constructor_signature" ]
      nameNode
        | ctor = case filter ((== "identifier") . tsnType) (tsnChildren sig) of
            [] -> Nothing
            ids@(i : _) -> Just (nameText i (T.intercalate "." (map (T.strip . tsnText) ids)))
        | otherwise = nameOf <$> childByField "name" sig
  in define (if ctor then "def_constructor" else "def_function") nameNode n

-- | @import 'uri'@ / @export 'uri'@ / @part 'uri'@: an import of the URI; a
-- URI without a scheme (@package:@, @dart:@) is relative to the file.
dartImport :: TSNodeInfo -> Maybe TSNodeInfo
dartImport n = do
  s <- descendantOf ["string_literal"] n
  let uri = unquote (tsnText s)
  pure (importOf n (if ":" `T.isInfixOf` uri then uri else relativeSpec uri))

-- | Top-level variables of a Dart file (@final x = 1;@, @const y = 2;@,
-- @var z;@): 'def_constant' after @const@, 'def_variable' otherwise.
dartTopLevel :: TSNodeInfo -> TSNodeInfo
dartTopLevel root
  | tsnType root == "program" = root { tsnChildren = go False (tsnChildren root) }
  | otherwise = root
  where
    go _ [] = []
    go isConst (c : cs) = case tsnType c of
      "const_builtin" -> c : go True cs
      t | t `elem` ["static_final_declaration_list", "initialized_identifier_list"] ->
            c { tsnChildren = map (declare isConst) (tsnChildren c) } : go False cs
      t | tsnIsNamed c && t `notElem` ["final_builtin", "type_identifier", "inferred_type", "nullable_type"] ->
            c : go False cs
      _ -> c : go isConst cs
    declare isConst d
      | tsnType d `elem` ["static_final_declaration", "initialized_identifier"] =
          define (if isConst then "def_constant" else "def_variable")
                 (nameOf <$> childOfType "identifier" d) d
      | otherwise = d

-- ───────────────────────────────────────────────
-- Objective-C
-- ───────────────────────────────────────────────

-- | Objective-C: @\@interface@ is a 'def_class', @\@implementation@ a
-- 'def_impl' and @\@protocol@ a 'def_interface' (a category is named
-- @Class(Category)@); a method keeps its node type and is named by its full
-- selector (@greet:with:@); an @\@property@ is a property named by its
-- declarator; @\@import M;@ is an import of @M@. @#import@ / @#include@ are
-- C includes, resolved by the C include resolver.
objcRules :: Rules
objcRules = nodeRules $ \n -> case tsnType n of
  "class_interface" -> defineNamed "def_class" (className n) n
  "class_implementation" -> defineNamed "def_impl" (className n) n
  "protocol_declaration" -> defineNamed "def_interface" (nameOf <$> childOfType "identifier" n) n
  t | t `elem` ["method_declaration", "method_definition"] ->
        Just (n { tsnChildren = maybe [] pure (selector n) ++ tsnChildren n })
  "property_declaration" ->
    let declared = childOfType "struct_declaration" n >>= descendantOf ["struct_declarator"]
                     >>= descendantOf ["identifier", "field_identifier"]
    in Just (n { tsnChildren = maybe [] (pure . nameOf) declared })
  -- an instance-variable or property type; not a C# struct
  "struct_declaration" -> Just (n { tsnType = "objc_struct_declaration" })
  "module_import" ->
    let parts = [ T.strip (tsnText p) | p <- childrenByFieldName "path" n, tsnIsNamed p ]
    in if null parts then Nothing else Just (importOf n (T.intercalate "." parts))
  _ -> Nothing
  where
    childrenByFieldName f = filter ((== Just f) . tsnFieldName) . tsnChildren
    className n = do
      base <- find (\c -> tsnType c == "identifier" && tsnFieldName c == Nothing) (tsnChildren n)
      let label = case childByField "category" n of
            Just cat -> T.strip (tsnText base) <> "(" <> T.strip (tsnText cat) <> ")"
            Nothing  -> T.strip (tsnText base)
      pure (nameText base label)
    -- @- (void)greet:(id)a with:(id)b@ is @greet:with:@; @- (void)run@ is @run@
    selector n =
      let go (c : rest)
            | tsnType c == "identifier" =
                let takesArg = case rest of
                      (r : _) -> tsnType r == "method_parameter"
                      []      -> False
                in (T.strip (tsnText c) <> (if takesArg then ":" else "")) : go rest
          go (_ : rest) = go rest
          go [] = []
          parts = go (tsnChildren n)
      in case filter ((== "identifier") . tsnType) (tsnChildren n) of
           (i : _) | not (null parts) -> Just (nameText i (T.concat parts))
           _ -> Nothing

-- | A @.m@ file that is MATLAB, Octave or Mercury, not Objective-C: no line
-- starts with @\@interface@ / @\@implementation@ / @\@protocol@ /
-- @#import@ / @#include@ (a marker inside a comment does not count), and its
-- first significant line, after a UTF-8 byte-order mark, starts with
-- @function@, @classdef@, a @%@ comment, an Octave @#@ comment (@# …@,
-- @##@, @#!@) or @:- module@. Such a file is extracted at file level.
isForeignDotM :: Text -> Bool
isForeignDotM src0 = not objc && otherLanguage
  where
    src = fromMaybe src0 (T.stripPrefix "\xFEFF" src0)
    significant = filter (not . T.null) (map T.strip (T.lines src))
    objc = any (\l -> any (`T.isPrefixOf` l) ["@interface", "@implementation", "@protocol", "#import", "#include"])
               significant
    firstLine = fromMaybe "" (listToMaybe significant)
    firstWord = T.takeWhile (\c -> c /= '(' && c /= '[' && not (isSpace c)) firstLine
    octaveComment = case T.unpack (T.take 2 firstLine) of
      ['#']    -> True
      ['#', c] -> isSpace c || c == '#' || c == '!'
      _        -> False
    otherLanguage = "%" `T.isPrefixOf` firstLine
              || octaveComment
              || ":- module" `T.isPrefixOf` firstLine
              || firstWord `elem` ["function", "classdef"]

-- ───────────────────────────────────────────────
-- PowerShell
-- ───────────────────────────────────────────────

-- | PowerShell: @function@ / @filter@ ('def_function'), @class@, its
-- methods ('def_method') and properties, @enum@; @Import-Module m@,
-- @using module m@ and dot-sourcing (@. ./lib.ps1@) are imports (a path is
-- relative to the script, @$PSScriptRoot@ included).
psRules :: Rules
psRules = nodeRules $ \n -> case tsnType n of
  "function_statement" -> defineNamed "def_function" (nameOf <$> childOfType "function_name" n) n
  "class_statement" -> defineNamed "def_class" (nameOf <$> childOfType "simple_name" n) n
  "class_method_definition" -> defineNamed "def_method" (nameOf <$> childOfType "simple_name" n) n
  "class_property_definition" ->
    Just (define "def_property" ((\v -> nameText v (T.dropWhile (== '$') (T.strip (tsnText v))))
                                   <$> childOfType "variable" n) n)
  "enum_statement" -> defineNamed "def_enum" (nameOf <$> childOfType "simple_name" n) n
  "command" -> psImport n
  _ -> Nothing

psImport :: TSNodeInfo -> Maybe TSNodeInfo
psImport n
  | isJust (find (\c -> tsnType c == "command_invokation_operator" && T.strip (tsnText c) == ".") (tsnChildren n)) = do
      target <- childByField "command_name" n
      pure (importOf n (psPath (unquote (tsnText target))))
  | otherwise = do
      cmd <- T.toLower . T.strip . tsnText <$> childByField "command_name" n
      let args = [ unquote (tsnText a)
                 | els <- maybe [] pure (childByField "command_elements" n)
                 , a <- tsnChildren els
                 , tsnType a `elem` ["generic_token", "string_literal", "array_literal_expression"] ]
      spec <- case (cmd, args) of
        (c, a : _) | c `elem` ["import-module", "ipmo"] -> Just a
        ("using", kw : m : _) | T.toLower kw == "module" -> Just m
        _ -> Nothing
      pure (importOf n (psPath spec))

-- | A module name stays as is; a path (a separator or a script/module
-- extension) is made relative to the importing script.
psPath :: Text -> Text
psPath raw
  | isPath = relativeSpec (T.replace "\\" "/" stripped)
  | otherwise = stripped
  where
    s = T.strip raw
    stripped = fromMaybe s (stripRoot s)
    stripRoot t = do
      rest <- T.stripPrefix "$psscriptroot" (T.toLower (T.take 13 t)) >> Just (T.drop 13 t)
      pure ("." <> rest)
    lower = T.map toLower stripped
    isPath = T.any (`elem` ("/\\" :: String)) stripped
             || any (`T.isSuffixOf` lower) [".ps1", ".psm1", ".psd1", ".dll"]
             || T.all (not . isSpace) stripped && "." `T.isPrefixOf` stripped
