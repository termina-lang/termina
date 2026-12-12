module Codegen.Positive.Printer.Statement.VariableInitializationSpec (spec) where

import Codegen.Positive.Printer.Common

import Test.Hspec
import Semantic.AST
import Data.Text
import Semantic.Types

tmDescriptorTS, messageTS :: TerminaType SemanticAnn
tmDescriptorTS = TStruct "TMDescriptor"
messageTS = TStruct "Message"

optionBoxUInt32TS :: TerminaType SemanticAnn
optionBoxUInt32TS = TOption (TBoxSubtype TUInt32)

arrayTS, twoDimArrayTS :: TerminaType SemanticAnn
arrayTS = TArray TUInt32 (buildConstExprTUSize 10)
twoDimArrayTS = TArray (TArray TInt64 (buildConstExprTUSize 2)) (buildConstExprTUSize 2)

optionBoxUInt32ExprSemAnn :: SemanticAnn
optionBoxUInt32ExprSemAnn = optionBoxExprSemAnn TUInt32

arrayExprAnn, twoDymArrayExprAnn, twoDymArrayRowExprAnn :: SemanticAnn
arrayExprAnn = arrayExprSemAnn TUInt32 (buildConstExprTUSize 10)
twoDymArrayRowExprAnn = arrayExprSemAnn TInt64 (buildConstExprTUSize 2)
twoDymArrayExprAnn = twoDymArrayExprSemAnn TInt64 (buildConstExprTUSize 2) (buildConstExprTUSize 2)

array3, array4 :: Statement SemanticAnn
array3 = DeclarationStmt (internalBinderIdent "array3") Mutable (internalResolvedType arrayTS) (Just (ArrayInitializer uint32Const0 (buildConstExprTUSize 10) arrayExprAnn)) stmtSemAnn
array4 = DeclarationStmt (internalBinderIdent "array4") Mutable (internalResolvedType twoDimArrayTS) (Just (ArrayInitializer (ArrayInitializer uint32Const0 (buildConstExprTUSize 2) twoDymArrayRowExprAnn) (buildConstExprTUSize 2) twoDymArrayExprAnn)) stmtSemAnn

foo0 :: Expression SemanticAnn
foo0 = AccessObject (Name "foo0" (objSemAnn Mutable TUInt32))

foo1, foo2 :: Statement SemanticAnn
foo1 = DeclarationStmt (internalBinderIdent "foo1") Mutable (internalResolvedType TUInt32) (Just foo0) stmtSemAnn
foo2 = DeclarationStmt (internalBinderIdent "foo2") Mutable (internalResolvedType TUInt32) (Just uint32Const0) stmtSemAnn

tmDescriptorObjSemAnn :: SemanticAnn
tmDescriptorObjSemAnn = structObjSemAnn Mutable "TMDescriptor"

structAExprSemAnn, tmDescriptorExprSemAnn, messageExprSemAnn :: SemanticAnn
structAExprSemAnn = structExprSemAnn "StructA"
tmDescriptorExprSemAnn = structExprSemAnn "TMDescriptor"
messageExprSemAnn = structExprSemAnn "Message"

uint32Const0, uint32Const0xFFFF0000 :: Expression SemanticAnn
uint32Const0 = Literal (I (TInteger 0 DecRepr) (Just (internalResolvedType TUInt32))) uint32ExprSemAnn
uint32Const0xFFFF0000 = Literal (I (TInteger 4294901760 DecRepr) (Just (internalResolvedType TUInt32))) uint32ExprSemAnn

-- | Initialization expression:
-- { field_a = 0 : u32, field_b = 0xFFFF0000 : u32 } : StructA
structAFieldsInit0 :: Expression SemanticAnn
structAFieldsInit0 =
    StructInitializer 
        [FieldValueAssignment (internalMemberRefIdent "StructA" "field_a") uint32Const0 undefined,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_b") (ArrayInitializer uint32Const0 (buildConstExprTUSize 10) arrayExprAnn) stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_c") uint32Const0xFFFF0000 stmtSemAnn] Nothing structAExprSemAnn

tmDescriptorFieldsInit0 :: Expression SemanticAnn
tmDescriptorFieldsInit0 =
    StructInitializer
        [FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field0") uint32Const0 undefined,
         FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field1") structAFieldsInit0 undefined] Nothing tmDescriptorExprSemAnn

struct0, struct1 :: Statement SemanticAnn
struct0 = DeclarationStmt (internalBinderIdent "struct0") Mutable (internalResolvedType tmDescriptorTS) (Just tmDescriptorFieldsInit0) stmtSemAnn
struct1 = DeclarationStmt (internalBinderIdent "struct1") Mutable (internalResolvedType tmDescriptorTS) (Just (AccessObject (Name "struct0" tmDescriptorObjSemAnn))) stmtSemAnn

enum0, enum1 :: Statement SemanticAnn
enum0 = DeclarationStmt (internalBinderIdent "enum0") Mutable (internalResolvedType messageTS) (Just (EnumVariantInitializer (internalTopLevelRefIdent "Message") (internalMemberRefIdent "Message" "Reset") [] messageExprSemAnn)) stmtSemAnn
enum1 = DeclarationStmt (internalBinderIdent "enum1") Mutable (internalResolvedType messageTS) (Just (EnumVariantInitializer (internalTopLevelRefIdent "Message") (internalMemberRefIdent "Message" "In") [uint32Const0, uint32Const0] messageExprSemAnn)) stmtSemAnn

boxVar0 :: Expression SemanticAnn
boxVar0 = AccessObject (Name "box_var0" boxUInt32SemAnn)

option0, option1 :: Statement SemanticAnn
option0 = DeclarationStmt (internalBinderIdent "option0") Mutable (internalResolvedType optionBoxUInt32TS) (Just (MonadicVariantInitializer (Some boxVar0) optionBoxUInt32ExprSemAnn)) stmtSemAnn
option1 = DeclarationStmt (internalBinderIdent "option1") Mutable (internalResolvedType optionBoxUInt32TS) (Just (MonadicVariantInitializer None optionBoxUInt32ExprSemAnn)) stmtSemAnn

spec :: Spec
spec = do
  describe "Pretty printing scalar variable declarations" $ do
    it "Initializes a u32 variable from another variable" $ do
      renderStatement foo1 `shouldBe`
        pack "\nuint32_t foo1 = foo0;"
    it "Initializes a u32 variable with a constant" $ do
      renderStatement foo2 `shouldBe`
        pack "\nuint32_t foo2 = 0U;"
  describe "Pretty printing option variable declarations" $ do
    it "Initializes an option-box with Some" $ do
      renderStatement option0 `shouldBe`
        pack "\nOption__box option0 = { ._variant = Option__Some, .Some = { ._0 = box_var0 } };"
    it "Initializes an option-box with None" $ do
      renderStatement option1 `shouldBe`
        pack "\nOption__box option1 = { ._variant = Option__None };"
  describe "Pretty printing enum variable declarations" $ do
    it "Initializes an enum variable with a parameterless variant" $ do
      renderStatement enum0 `shouldBe`
        pack "\nMessage enum0 = { ._variant = Message__Reset };"
    it "Initializes an enum variable with a parameterized variant" $ do
      renderStatement enum1 `shouldBe`
        pack "\nMessage enum1 = { ._variant = Message__In, .In = { ._0 = 0U, ._1 = 0U } };"
  describe "Pretty printing struct variable declarations" $ do
    it "Initializes a struct variable with a nested initializer" $ do
      renderStatement struct0 `shouldBe`
        pack "\nTMDescriptor struct0 = { .field0 = 0U, .field1 = { .field_a = 0U,\n                                                   .field_b = { 0U, 0U, 0U, 0U,\n                                                                0U, 0U, 0U, 0U,\n                                                                0U, 0U },\n                                                   .field_c = 4294901760U } };"
    it "Initializes a struct variable from another struct" $ do
      renderStatement struct1 `shouldBe`
        pack "\nTMDescriptor struct1 = struct0;"
  describe "Pretty printing array variable declarations" $ do
    -- | A declaration's array fill is emitted as a C initializer list (after
    -- constant folding every array size is a literal). Sizes are kept small so
    -- the golden stays a single readable line.
    it "Initializes a one-dimensional array with a fill" $ do
      renderStatement array3 `shouldBe`
        pack "\nuint32_t array3[10U] = { 0U, 0U, 0U, 0U, 0U, 0U, 0U, 0U, 0U, 0U };"
    it "Initializes a two-dimensional array with a fill" $ do
      renderStatement array4 `shouldBe`
        pack "\nint64_t array4[2U][2U] = { { 0U, 0U }, { 0U, 0U } };"
