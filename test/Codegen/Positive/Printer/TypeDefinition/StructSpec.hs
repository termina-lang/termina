module Codegen.Positive.Printer.TypeDefinition.StructSpec (spec) where

import Test.Hspec
import Semantic.AST
import Data.Text
import Semantic.Types
import Parser.Types (undocumented)
import Utils.Annotations
import Generator.Monadic

import Codegen.Positive.Printer.Common
import qualified Data.Set as S
import qualified Data.Map.Strict as M

{- | Struct type with a single field.
In Termina's concrete sytax:
struct id0 {
    field0 : u8;
};
-}
structWithOneField :: AnnASTElement SemanticAnn
structWithOneField = internalTypeDefinition 
  (Struct (internalBinderIdent "id0") [
    FieldDefinition (internalBinderIdent "field0") (internalResolvedType TUInt8) (buildExpAnn (undocumented Internal) TUInt8)
  ] [])

{- | Struct type with two fields.
In Termina's concrete sytax:
struct id0 {
    field0 : u8;
    field1 : u16;
};
-}
structWithTwoFields :: AnnASTElement SemanticAnn
structWithTwoFields = internalTypeDefinition
  (Struct (internalBinderIdent "id0") [
    FieldDefinition (internalBinderIdent "field0") (internalResolvedType TUInt8) (buildExpAnn (undocumented Internal) TUInt8),
    FieldDefinition (internalBinderIdent "field1") (internalResolvedType TUInt16) (buildExpAnn (undocumented Internal) TUInt16)
  ] [])

{- | Packed Struct type.
In Termina's concrete sytax:
#[packed]
struct id0 {
    field0 : u8;
    field1 : u16;
    field2 : [u16; 10 : u32];
};
-}
packedStruct :: AnnASTElement SemanticAnn
packedStruct = internalTypeDefinition
  (Struct (internalBinderIdent "id0") [
    FieldDefinition (internalBinderIdent "field0") (internalResolvedType TUInt8) (buildExpAnn (undocumented Internal) TUInt8),
    FieldDefinition (internalBinderIdent "field1") (internalResolvedType TUInt16) (buildExpAnn (undocumented Internal) TUInt16),
    FieldDefinition (internalBinderIdent "field2") (internalResolvedType (TArray TUInt32 (buildConstExprTUSize 10)))
      (buildExpAnn (undocumented Internal) (TArray TUInt32 (buildConstExprTUSize 10)))
  ] [Modifier "packed" Nothing])

spec :: Spec
spec = do
  describe "Pretty printing Structs" $ do
    it "Prints a struct with just one field" $ do
       renderTypeDefinitionDecl (MonadicTypes (S.fromList [TStruct "id0"]) (S.fromList [TStruct "id0"]) M.empty M.empty) structWithOneField `shouldBe`
        pack (
            "\ntypedef struct {\n" ++
            "    uint8_t field0;\n" ++
            "} id0;\n" ++
            "\n" ++
            "typedef struct {\n" ++
            "    id0 _0;\n" ++
            "} termina__enum__Option__id0__Some_params_t;\n" ++
            "\n" ++     
            "typedef struct {\n" ++
            "    termina__enum__Option__id0__Some_params_t Some;\n" ++
            "    termina__enum__Option_t _variant;\n" ++
            "} Option__id0;\n" ++
            "\n" ++
            "typedef struct {\n" ++
            "    id0 _0;\n" ++
            "} termina__enum__Status__id0__Failure_params_t;\n" ++
            "\n" ++     
            "typedef struct {\n" ++
            "    termina__enum__Status__id0__Failure_params_t Failure;\n" ++
            "    termina__enum__Status_t _variant;\n" ++
            "} Status__id0;")
    it "Prints a struct with two fields" $ do
      renderTypeDefinitionDecl (MonadicTypes S.empty (S.fromList [TStruct "id0"]) M.empty M.empty) structWithTwoFields `shouldBe`
        pack (
            "\ntypedef struct {\n" ++
            "    uint8_t field0;\n" ++
            "    uint16_t field1;\n" ++
            "} id0;\n" ++
            "\n" ++
            "typedef struct {\n" ++
            "    id0 _0;\n" ++
            "} termina__enum__Status__id0__Failure_params_t;\n" ++
            "\n" ++     
            "typedef struct {\n" ++
            "    termina__enum__Status__id0__Failure_params_t Failure;\n" ++
            "    termina__enum__Status_t _variant;\n" ++
            "} Status__id0;")
    it "Prints a packed struct" $ do
      renderTypeDefinitionDecl emptyMonadicTypes packedStruct `shouldBe`
        pack (
            "\ntypedef struct {\n" ++
            "    uint8_t field0;\n" ++
            "    uint16_t field1;\n" ++
            "    uint32_t field2[10U];\n" ++
            "} __attribute__((packed)) id0;")