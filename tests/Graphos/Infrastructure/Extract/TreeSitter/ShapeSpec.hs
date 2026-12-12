{-# LANGUAGE OverloadedStrings #-}
-- | The pure initialiser classifier and declared-type reader
-- (declaration-symbol-shapes D2): every row of the per-family table in the
-- module header of "Graphos.Infrastructure.Extract.TreeSitter.Shape" is
-- pinned here, plus the wrappers it looks through.
module Graphos.Infrastructure.Extract.TreeSitter.ShapeSpec (spec) where

import Test.Hspec
import Data.Text (Text)

import Graphos.Infrastructure.Extract.TreeSitter.Core (TSNodeInfo(..))
import Graphos.Infrastructure.Extract.TreeSitter.Shape

-- | A named node with an optional field name, text and children.
node :: String -> Maybe String -> Text -> [TSNodeInfo] -> TSNodeInfo
node ty field txt kids = TSNodeInfo
  { tsnType = ty, tsnFieldName = field, tsnText = txt
  , tsnStartRow = 0, tsnStartCol = 0, tsnEndRow = 0, tsnEndCol = 0
  , tsnIsNamed = True, tsnChildren = kids }

-- | Each (family, node type, expected kind) row of the table.
rows :: [(ShapeFamily, String, InitializerKind)]
rows =
  -- C / C++
  [ (FamilyC, "initializer_list", KindAggregate)
  , (FamilyC, "compound_literal_expression", KindAggregate)
  , (FamilyC, "string_literal", KindString)
  , (FamilyC, "concatenated_string", KindString)
  , (FamilyC, "raw_string_literal", KindString)
  , (FamilyC, "number_literal", KindNumber)
  , (FamilyC, "true", KindBoolean)
  , (FamilyC, "false", KindBoolean)
  , (FamilyC, "lambda_expression", KindFunction)
  , (FamilyC, "call_expression", KindCall)
  , (FamilyC, "new_expression", KindCall)
  , (FamilyC, "argument_list", KindCall)
  , (FamilyC, "identifier", KindReference)
  , (FamilyC, "field_expression", KindReference)
  , (FamilyC, "qualified_identifier", KindReference)
  , (FamilyC, "scoped_identifier", KindReference)
  , (FamilyC, "pointer_expression", KindReference)
  , (FamilyC, "char_literal", KindOther)
  , (FamilyC, "binary_expression", KindOther)
  -- TS / JS
  , (FamilyJs, "object", KindAggregate)
  , (FamilyJs, "array", KindArray)
  , (FamilyJs, "string", KindString)
  , (FamilyJs, "template_string", KindString)
  , (FamilyJs, "number", KindNumber)
  , (FamilyJs, "true", KindBoolean)
  , (FamilyJs, "false", KindBoolean)
  , (FamilyJs, "arrow_function", KindFunction)
  , (FamilyJs, "function", KindFunction)
  , (FamilyJs, "function_expression", KindFunction)
  , (FamilyJs, "generator_function", KindFunction)
  , (FamilyJs, "call_expression", KindCall)
  , (FamilyJs, "new_expression", KindCall)
  , (FamilyJs, "identifier", KindReference)
  , (FamilyJs, "member_expression", KindReference)
  , (FamilyJs, "class", KindOther)
  -- Go
  , (FamilyGo, "composite_literal", KindAggregate)
  , (FamilyGo, "interpreted_string_literal", KindString)
  , (FamilyGo, "raw_string_literal", KindString)
  , (FamilyGo, "int_literal", KindNumber)
  , (FamilyGo, "float_literal", KindNumber)
  , (FamilyGo, "imaginary_literal", KindNumber)
  , (FamilyGo, "true", KindBoolean)
  , (FamilyGo, "false", KindBoolean)
  , (FamilyGo, "func_literal", KindFunction)
  , (FamilyGo, "call_expression", KindCall)
  , (FamilyGo, "type_conversion_expression", KindCall)
  , (FamilyGo, "identifier", KindReference)
  , (FamilyGo, "selector_expression", KindReference)
  , (FamilyGo, "nil", KindOther)
  -- Rust
  , (FamilyRust, "struct_expression", KindAggregate)
  , (FamilyRust, "tuple_expression", KindAggregate)
  , (FamilyRust, "array_expression", KindArray)
  , (FamilyRust, "string_literal", KindString)
  , (FamilyRust, "raw_string_literal", KindString)
  , (FamilyRust, "integer_literal", KindNumber)
  , (FamilyRust, "float_literal", KindNumber)
  , (FamilyRust, "boolean_literal", KindBoolean)
  , (FamilyRust, "closure_expression", KindFunction)
  , (FamilyRust, "call_expression", KindCall)
  , (FamilyRust, "identifier", KindReference)
  , (FamilyRust, "scoped_identifier", KindReference)
  , (FamilyRust, "field_expression", KindReference)
  , (FamilyRust, "macro_invocation", KindOther)
  ]

spec :: Spec
spec = describe "declaration-symbol-shapes: initialiser classifier" $ do
  it "classifies every row of the per-family table" $
    [ (f, t, classifyInitializer f t) | (f, t, _) <- rows ] `shouldBe` rows

  it "covers every kind of the vocabulary" $
    [ k | k <- [minBound .. maxBound], k `notElem` [ e | (_, _, e) <- rows ] ] `shouldBe` []

  it "serialises the vocabulary" $
    map initializerKindName [minBound .. maxBound] `shouldBe`
      [ "aggregate", "array", "string", "number", "boolean"
      , "function", "call", "reference", "other" ]

  it "tells the family from the binding node type" $
    map shapeFamilyOf
      [ cConstantDeclaratorType, cVariableDeclaratorType, "variable_declarator"
      , "var_declaration", "const_declaration", "const_item", "static_item"
      , "init_declarator", "lexical_declaration" ]
      `shouldBe` map Just [FamilyC, FamilyC, FamilyJs, FamilyGo, FamilyGo, FamilyRust, FamilyRust]
                 ++ [Nothing, Nothing]

  it "looks through parentheses, TS `as`, Rust and Go `&` and a signed number" $ do
    let obj = node "object" Nothing "{ a }" []
    initializerKindOf FamilyJs (node "as_expression" (Just "value") "{ a } as const"
      [obj, node "type_identifier" Nothing "const" []]) `shouldBe` KindAggregate
    initializerKindOf FamilyJs (node "parenthesized_expression" Nothing "(1)"
      [node "number" Nothing "1" []]) `shouldBe` KindNumber
    initializerKindOf FamilyRust (node "reference_expression" Nothing "&[1]"
      [node "array_expression" Nothing "[1]" []]) `shouldBe` KindArray
    initializerKindOf FamilyJs (node "unary_expression" Nothing "-1"
      [node "number" (Just "argument") "1" []]) `shouldBe` KindNumber
    initializerKindOf FamilyGo (node "unary_expression" Nothing "&Config{}"
      [node "composite_literal" (Just "operand") "Config{}" []]) `shouldBe` KindAggregate
    initializerKindOf FamilyJs (node "unary_expression" Nothing "!x"
      [node "identifier" (Just "argument") "x" []]) `shouldBe` KindOther

  it "reads the declared type, dropping a TS annotation's colon" $ do
    declaredTypeOf (node "variable_declarator" Nothing "h: Record<string, H> = {}"
      [ node "identifier" (Just "name") "h" []
      , node "type_annotation" (Just "type") ":  Record<string,\n H>" [] ])
      `shouldBe` Just "Record<string, H>"
    declaredTypeOf (node "variable_declarator" Nothing "x = 1"
      [node "identifier" (Just "name") "x" []]) `shouldBe` Nothing

  it "gives a Go declaration the shape of its single spec, and none to a group" $ do
    let spec1 nm val = node "var_spec" Nothing "" (node "identifier" (Just "name") nm [] : val)
        vals v = [node "expression_list" (Just "value") "" [v]]
        lit = node "composite_literal" Nothing "Config{}" []
    bindingShape (node "var_declaration" Nothing "" [spec1 "Default" (vals lit)])
      `shouldBe` [("initializer_kind", "aggregate")]
    bindingShape (node "var_declaration" Nothing "" [spec1 "a" (vals lit), spec1 "b" (vals lit)])
      `shouldBe` []
