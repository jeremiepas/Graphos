-- | Shape of a module-level constant or variable (declaration-symbol-shapes):
-- the type its declaration writes and the kind of its initialiser, from one
-- cross-language vocabulary. Pure; the caller decides which nodes are
-- module-level bindings.
--
-- The initialiser node types below were listed from each grammar's
-- @node-types.json@ (the @_expression@ supertype and the @value@ field of the
-- binding): vendored @tree-sitter-c@ and @tree-sitter-cpp@, the vendored
-- @tree-sitter-tsx@ (JavaScript, JSX) and Hackage @tree-sitter-typescript@
-- 0.5.0.3 (same expression names), @tree-sitter-go@ 0.5.0.3 and
-- @tree-sitter-rust@ 0.1.0.2. A type absent from a family's table is @other@.
--
-- > | Kind        | C / C++                                   | TS / JS                         | Go                                          | Rust                                      |
-- > |-------------|-------------------------------------------|---------------------------------|---------------------------------------------|-------------------------------------------|
-- > | aggregate   | initializer_list, compound_literal_expression | object                      | composite_literal                           | struct_expression, tuple_expression       |
-- > | array       | — (brace lists are aggregate)             | array                           | —                                           | array_expression                          |
-- > | string      | string_literal, concatenated_string, raw_string_literal | string, template_string | interpreted_string_literal, raw_string_literal | string_literal, raw_string_literal |
-- > | number      | number_literal                            | number                          | int_literal, float_literal, imaginary_literal | integer_literal, float_literal          |
-- > | boolean     | true, false                               | true, false                     | true, false                                 | boolean_literal                           |
-- > | function    | lambda_expression                         | arrow_function, function, function_expression, generator_function | func_literal | closure_expression          |
-- > | call        | call_expression, new_expression, argument_list | call_expression, new_expression | call_expression, type_conversion_expression | call_expression                   |
-- > | reference   | identifier, field_expression, qualified_identifier, scoped_identifier, pointer_expression | identifier, member_expression | identifier, selector_expression | identifier, scoped_identifier, field_expression |
--
-- Wrappers are looked through: a parenthesised expression (every family),
-- TS @as@ / non-null (@{…} as const@), Rust @&expr@, Go @&T{…}@, and a
-- unary minus or plus on a number (@-1@ is a number). C++ @argument_list@ is
-- the initialiser of a constructor-call declaration (@Foo x(1, 2);@).
-- Character literals are @other@: they are neither a string nor a number in
-- the vocabulary. TS @satisfies@ is not looked through: the pinned
-- TypeScript and TSX grammars predate it and do not parse it as one
-- expression.
{-# LANGUAGE OverloadedStrings #-}
module Graphos.Infrastructure.Extract.TreeSitter.Shape
  ( ShapeFamily(..)
  , InitializerKind(..)
  , initializerKindName
  , shapeFamilyOf
  , classifyInitializer
  , initializerKindOf
  , declaredTypeOf
  , bindingShape
  , cConstantDeclaratorType
  , cVariableDeclaratorType
  , cDeclaredTypeType
  ) where

import Data.Text (Text)
import qualified Data.Text as T

import Graphos.Infrastructure.Extract.TreeSitter.Core
  ( TSNodeInfo(..), childByField, normalizeText, truncateText, defaultTruncationBudget )

-- | Grammar family of a binding, told by the binding's own node type.
data ShapeFamily = FamilyC | FamilyJs | FamilyGo | FamilyRust
  deriving (Eq, Show, Enum, Bounded)

-- | The cross-language initialiser vocabulary.
data InitializerKind
  = KindAggregate | KindArray | KindString | KindNumber | KindBoolean
  | KindFunction | KindCall | KindReference | KindOther
  deriving (Eq, Show, Enum, Bounded)

-- | The serialised name of a kind (@extra.initializer_kind@).
initializerKindName :: InitializerKind -> Text
initializerKindName k = case k of
  KindAggregate -> "aggregate"
  KindArray     -> "array"
  KindString    -> "string"
  KindNumber    -> "number"
  KindBoolean   -> "boolean"
  KindFunction  -> "function"
  KindCall      -> "call"
  KindReference -> "reference"
  KindOther     -> "other"

-- | Synthetic node type of a C/C++ file- or namespace-level @init_declarator@
-- whose declaration is @const@ / @constexpr@ (see @normalizeTree@ in
-- "Graphos.Infrastructure.Extract.TreeSitter.Convert").
cConstantDeclaratorType :: String
cConstantDeclaratorType = "c_constant_declarator"

-- | Synthetic node type of any other file- or namespace-level
-- @init_declarator@.
cVariableDeclaratorType :: String
cVariableDeclaratorType = "c_variable_declarator"

-- | Synthetic, childless copy of the declaration's @type@ specifier, attached
-- to a renamed declarator under the @type@ field so its declared type is
-- read like the other families'.
cDeclaredTypeType :: String
cDeclaredTypeType = "c_declared_type"

-- | The family of a binding node type, if it is a module-level binding form.
shapeFamilyOf :: String -> Maybe ShapeFamily
shapeFamilyOf t
  | t `elem` [cConstantDeclaratorType, cVariableDeclaratorType] = Just FamilyC
  | t == "variable_declarator"                                  = Just FamilyJs
  | t `elem` ["var_declaration", "const_declaration"]           = Just FamilyGo
  | t `elem` ["const_item", "static_item"]                      = Just FamilyRust
  | otherwise                                                   = Nothing

-- | The kind of an initialiser node type in a family's table, before
-- wrappers are looked through ('initializerKindOf').
classifyInitializer :: ShapeFamily -> String -> InitializerKind
classifyInitializer fam t =
  case [ k | (k, tys) <- table fam, t `elem` tys ] of
    (k : _) -> k
    []      -> KindOther

-- | Per-family table (see the module header).
table :: ShapeFamily -> [(InitializerKind, [String])]
table FamilyC =
  [ (KindAggregate, ["initializer_list", "compound_literal_expression"])
  , (KindString,    ["string_literal", "concatenated_string", "raw_string_literal"])
  , (KindNumber,    ["number_literal"])
  , (KindBoolean,   ["true", "false"])
  , (KindFunction,  ["lambda_expression"])
  , (KindCall,      ["call_expression", "new_expression", "argument_list"])
  , (KindReference, ["identifier", "field_expression", "qualified_identifier"
                    , "scoped_identifier", "pointer_expression"])
  ]
table FamilyJs =
  [ (KindAggregate, ["object"])
  , (KindArray,     ["array"])
  , (KindString,    ["string", "template_string"])
  , (KindNumber,    ["number"])
  , (KindBoolean,   ["true", "false"])
  , (KindFunction,  ["arrow_function", "function", "function_expression", "generator_function"])
  , (KindCall,      ["call_expression", "new_expression"])
  , (KindReference, ["identifier", "member_expression"])
  ]
table FamilyGo =
  [ (KindAggregate, ["composite_literal"])
  , (KindString,    ["interpreted_string_literal", "raw_string_literal"])
  , (KindNumber,    ["int_literal", "float_literal", "imaginary_literal"])
  , (KindBoolean,   ["true", "false"])
  , (KindFunction,  ["func_literal"])
  , (KindCall,      ["call_expression", "type_conversion_expression"])
  , (KindReference, ["identifier", "selector_expression"])
  ]
table FamilyRust =
  [ (KindAggregate, ["struct_expression", "tuple_expression"])
  , (KindArray,     ["array_expression"])
  , (KindString,    ["string_literal", "raw_string_literal"])
  , (KindNumber,    ["integer_literal", "float_literal"])
  , (KindBoolean,   ["boolean_literal"])
  , (KindFunction,  ["closure_expression"])
  , (KindCall,      ["call_expression"])
  , (KindReference, ["identifier", "scoped_identifier", "field_expression"])
  ]

-- | The kind of an initialiser node, looking through the wrappers listed in
-- the module header.
initializerKindOf :: ShapeFamily -> TSNodeInfo -> InitializerKind
initializerKindOf fam n
  | tsnType n `elem` wrappers, Just inner <- firstNamed n = initializerKindOf fam inner
  | fam == FamilyGo, tsnType n == "unary_expression"
  , T.take 1 (T.strip (tsnText n)) == "&"
  , Just inner <- operand n = initializerKindOf fam inner
  | tsnType n == "unary_expression"
  , T.take 1 (T.strip (tsnText n)) `elem` ["-", "+"]
  , Just inner <- operand n
  , initializerKindOf fam inner == KindNumber = KindNumber
  | otherwise = classifyInitializer fam (tsnType n)
  where
    wrappers = [ "parenthesized_expression", "as_expression"
               , "non_null_expression", "reference_expression" ]
    firstNamed x = case filter tsnIsNamed (tsnChildren x) of
      (c : _) -> Just c
      []      -> Nothing
    operand x = case childByField "argument" x of
      Just c  -> Just c
      Nothing -> case childByField "operand" x of
        Just c  -> Just c
        Nothing -> case filter tsnIsNamed (tsnChildren x) of
          [c] -> Just c
          _   -> Nothing

-- | The type a binding's declaration writes, whitespace-normalised and kept
-- within the signature truncation budget: the @type@ field (a TS
-- @type_annotation@ loses its leading colon). 'Nothing' when no type is
-- written.
declaredTypeOf :: TSNodeInfo -> Maybe Text
declaredTypeOf n = do
  ty <- childByField "type" n
  let raw = normalizeText (tsnText ty)
      txt = if tsnType ty == "type_annotation" then T.strip (T.dropWhile (== ':') raw) else raw
  if T.null txt then Nothing else Just (truncateText defaultTruncationBudget txt)

-- | @declared_type@ and @initializer_kind@ of a binding node, as the
-- @(key, value)@ pairs to merge into its @extra@; empty for a node that is
-- no binding form.
--
-- Go emits the whole @var@ / @const@ declaration as one node, so its shape is
-- the shape of its one @var_spec@ / @const_spec@ when it declares exactly one
-- name (@var Default = Config{…}@); a grouped or multi-name declaration
-- (@var ( a = 1; b = 2 )@, @var a, b = 1, 2@) has no single shape and gets
-- none. A spec's value is an @expression_list@ holding the initialiser.
bindingShape :: TSNodeInfo -> [(Text, Text)]
bindingShape n = case shapeFamilyOf (tsnType n) of
  Nothing  -> []
  Just FamilyGo -> case [ c | c <- tsnChildren n, tsnType c `elem` ["var_spec", "const_spec"] ] of
    [sp] | length (filter ((== Just "name") . tsnFieldName) (tsnChildren sp)) == 1 ->
      shapeFrom FamilyGo sp (childByField "value" sp >>= firstNamed)
    _ -> []
  Just fam -> shapeFrom fam n (childByField "value" n)
  where
    shapeFrom fam b value =
      [ ("declared_type", t) | Just t <- [declaredTypeOf b] ]
      ++ [ ("initializer_kind", initializerKindName (initializerKindOf fam v)) | Just v <- [value] ]
    firstNamed x = case filter tsnIsNamed (tsnChildren x) of
      (c : _) -> Just c
      []      -> Nothing
