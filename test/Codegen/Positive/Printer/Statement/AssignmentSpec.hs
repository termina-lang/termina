module Codegen.Positive.Printer.Statement.AssignmentSpec (spec) where

import Codegen.Positive.Printer.Common

import Test.Hspec
import Semantic.AST
import Data.Text
import Semantic.Types

tmDescriptorTS :: TerminaType SemanticAnn
tmDescriptorTS = TStruct "TMDescriptor"

optionBoxUInt32ObjSemAnn :: SemanticAnn
optionBoxUInt32ObjSemAnn = optionBoxObjSemAnn Mutable TUInt32

optionBoxUInt32ExprSemAnn :: SemanticAnn
optionBoxUInt32ExprSemAnn = optionBoxExprSemAnn TUInt32

arrayObjAnn, arrayTMDescriptorObjAnn, twoDymArrayRowObjAnn, twoDymArrayObjAnn :: SemanticAnn
arrayObjAnn = arrayObjSemAnn Mutable TUInt32 (buildConstExprTUSize 10)
arrayTMDescriptorObjAnn = arrayObjSemAnn Mutable tmDescriptorTS (buildConstExprTUSize 20)
twoDymArrayRowObjAnn = arrayObjSemAnn Mutable TInt64 (buildConstExprTUSize 5)
twoDymArrayObjAnn = twoDymArrayObjSemAnn Mutable TInt64 (buildConstExprTUSize 5) (buildConstExprTUSize 10)

arrayExprAnn, arrayTMDescriptorExprAnn, twoDymArrayRowExprAnn, twoDymArrayExprAnn  :: SemanticAnn
arrayExprAnn = arrayExprSemAnn TUInt32 (buildConstExprTUSize 10)
arrayTMDescriptorExprAnn = arrayExprSemAnn tmDescriptorTS (buildConstExprTUSize 20)
twoDymArrayRowExprAnn = arrayExprSemAnn TInt64 (buildConstExprTUSize 5)
twoDymArrayExprAnn = twoDymArrayExprSemAnn TInt64 (buildConstExprTUSize 5) (buildConstExprTUSize 10)

array1, array2, array3, array4, array5, array6 :: Object SemanticAnn
array1 = Name "array1" arrayObjAnn
array2 = Name "array2" twoDymArrayObjAnn
array3 = Name "array3" arrayObjAnn
array4 = Name "array4" twoDymArrayObjAnn
array5 = Name "array5" twoDymArrayObjAnn
array6 = Name "array6" arrayTMDescriptorObjAnn

array1Assign, array2Assign, array3Assign, array4Assign, array5Assign, array6Assign :: Statement SemanticAnn
array1Assign = AssignmentStmt array1 (AccessObject (Name "array0" arrayObjAnn)) stmtSemAnn
array2Assign = AssignmentStmt array2 (AccessObject (Name "array1" twoDymArrayObjAnn)) stmtSemAnn
array3Assign = AssignmentStmt array3 (ArrayInitializer uint32Const0 (buildConstExprTUSize 10) arrayExprAnn) stmtSemAnn
array4Assign = AssignmentStmt array4 (ArrayInitializer (ArrayInitializer uint32Const0 (buildConstExprTUSize 5) twoDymArrayRowExprAnn) (buildConstExprTUSize 10) twoDymArrayExprAnn) stmtSemAnn
array5Assign = AssignmentStmt array5 (ArrayInitializer (AccessObject (Name "array_row" twoDymArrayRowObjAnn)) (buildConstExprTUSize 10) twoDymArrayExprAnn) stmtSemAnn
array6Assign = AssignmentStmt array6 (ArrayInitializer tmDescriptorFieldsInit0 (buildConstExprTUSize 10) arrayTMDescriptorExprAnn) stmtSemAnn

foo1, foo2 :: Object SemanticAnn
foo1 = Name "foo1" (objSemAnn Mutable TUInt32)
foo2 = Name "foo2" (objSemAnn Mutable TUInt32)

foo1Assign, foo2Assign :: Statement SemanticAnn
foo1Assign = AssignmentStmt foo1 (AccessObject (Name "foo0" (objSemAnn Mutable TUInt32))) stmtSemAnn
foo2Assign = AssignmentStmt foo2 uint32Const0 stmtSemAnn

tmDescriptorObjSemAnn, messageObjSemAnn :: SemanticAnn
tmDescriptorObjSemAnn = structObjSemAnn Mutable "TMDescriptor"
messageObjSemAnn = structObjSemAnn Mutable "Message"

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
        [FieldValueAssignment (internalMemberRefIdent "StructA" "field_a") uint32Const0 stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_b") (ArrayInitializer uint32Const0 (buildConstExprTUSize 10) arrayExprAnn) stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_c") uint32Const0xFFFF0000 stmtSemAnn] Nothing structAExprSemAnn

tmDescriptorFieldsInit0 :: Expression SemanticAnn
tmDescriptorFieldsInit0 = 
    StructInitializer
        [FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field0") uint32Const0 stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field1") structAFieldsInit0 stmtSemAnn] Nothing tmDescriptorExprSemAnn


struct0, struct1 :: Object SemanticAnn
struct0 = Name "struct0" tmDescriptorObjSemAnn
struct1 = Name "struct1" tmDescriptorObjSemAnn

struct0Assign, struct1Assign :: Statement SemanticAnn
struct0Assign = AssignmentStmt struct0 tmDescriptorFieldsInit0 stmtSemAnn
struct1Assign = AssignmentStmt struct1 (AccessObject struct0) stmtSemAnn

enum0, enum1 :: Object SemanticAnn
enum0 = Name "enum0" messageObjSemAnn
enum1 = Name "enum1" messageObjSemAnn

enum0Assign, enum1Assign :: Statement SemanticAnn
enum0Assign = AssignmentStmt enum0 (EnumVariantInitializer (internalTopLevelRefIdent "Message") (internalMemberRefIdent "Message" "Reset") [] messageExprSemAnn) stmtSemAnn
enum1Assign = AssignmentStmt enum1 (EnumVariantInitializer (internalTopLevelRefIdent "Message") (internalMemberRefIdent "Message" "In") [uint32Const0, uint32Const0] messageExprSemAnn) stmtSemAnn

boxVar0 :: Object SemanticAnn
boxVar0 = Name "box_var0" boxUInt32SemAnn

option0, option1 :: Object SemanticAnn
option0 =  Name "option0" optionBoxUInt32ObjSemAnn
option1 =  Name "option1" optionBoxUInt32ObjSemAnn

unboxVar0 :: Object SemanticAnn
unboxVar0 = Unbox boxVar0 (objSemAnn Mutable TUInt32)

unboxVar0AssignFoo1, unboxVar0AssignConst :: Statement SemanticAnn
unboxVar0AssignFoo1 = AssignmentStmt unboxVar0 (AccessObject foo1) stmtSemAnn
unboxVar0AssignConst = AssignmentStmt unboxVar0 (Literal (I (TInteger 1024 DecRepr) (Just (internalResolvedType TUInt32))) uint32ExprSemAnn) stmtSemAnn

option0Assign, option1Assign :: Statement SemanticAnn
option0Assign = AssignmentStmt option0 (MonadicVariantInitializer (Some (AccessObject boxVar0)) optionBoxUInt32ExprSemAnn) stmtSemAnn
option1Assign = AssignmentStmt option1 (MonadicVariantInitializer None optionBoxUInt32ExprSemAnn) stmtSemAnn

str0 :: Object SemanticAnn
str0 = Name "str0" (objSemAnn Mutable (TArray TChar (buildConstExprTUSize 12)))

str0Assign :: Statement SemanticAnn
str0Assign = AssignmentStmt str0 (StringInitializer "Hello world!" (arrayExprSemAnn TUInt32 (buildConstExprTUSize 12))) stmtSemAnn

spec :: Spec
spec = do
  describe "Pretty printing scalar assignments" $ do
    it "Copies a u32 variable" $ do
      renderStatement foo1Assign `shouldBe`
        pack "\nfoo1 = foo0;"
    it "Assigns a u32 constant" $ do
      renderStatement foo2Assign `shouldBe`
        pack "\nfoo2 = 0U;"
  describe "Pretty printing option-box assignments" $ do
    it "Assigns Some to an option-box" $ do
      renderStatement option0Assign `shouldBe`
        pack ("\n" ++
              "option0._variant = Option__Some;\n" ++
              "option0.Some._0 = box_var0;")
    it "Assigns None to an option-box" $ do
      renderStatement option1Assign `shouldBe`
        pack "\noption1._variant = Option__None;"
  describe "Pretty printing enum assignments" $ do
    it "Assigns a parameterless enum variant" $ do
      renderStatement enum0Assign `shouldBe`
        pack "\nenum0._variant = Message__Reset;"
    it "Assigns an enum variant with parameters" $ do
      renderStatement enum1Assign `shouldBe`
        pack (
          "\nenum1._variant = Message__In;\n" ++
          "enum1.In._0 = 0U;\n" ++
          "enum1.In._1 = 0U;")
  describe "Pretty printing struct assignments" $ do
    it "Assigns a nested struct initializer" $ do
      renderStatement struct0Assign `shouldBe`
        pack ("\n" ++
              "struct0.field0 = 0U;\n" ++
              "struct0.field1.field_a = 0U;\n" ++
              "for (size_t termina__i0 = 0U;\n" ++
              "     termina__i0 < 10U;\n" ++
              "     termina__i0 = termina__i0 + 1U) {\n" ++
              "    struct0.field1.field_b[termina__i0] = 0U;\n" ++
              "}\n" ++
              "struct0.field1.field_c = 4294901760U;")
    it "Copies a struct variable" $ do
      renderStatement struct1Assign `shouldBe`
        pack "\nstruct1 = struct0;"
  describe "Pretty printing array assignments" $ do
    it "Copies a one-dimensional array element-wise" $ do
      renderStatement array1Assign `shouldBe`
        pack ("\n" ++
              "for (size_t termina__i0 = 0U;\n" ++
              "     termina__i0 < 10U;\n" ++
              "     termina__i0 = termina__i0 + 1U) {\n" ++
              "    array1[termina__i0] = array0[termina__i0];\n" ++
              "}")
    it "Copies a two-dimensional array element-wise" $ do
      renderStatement array2Assign `shouldBe`
        pack ("\n" ++
              "for (size_t termina__i0 = 0U;\n" ++
              "     termina__i0 < 10U;\n" ++
              "     termina__i0 = termina__i0 + 1U) {\n" ++
              "    for (size_t termina__i1 = 0U;\n" ++
              "         termina__i1 < 5U;\n" ++
              "         termina__i1 = termina__i1 + 1U) {\n" ++
              "        array2[termina__i0][termina__i1] = array1[termina__i0][termina__i1];\n" ++
              "    }\n" ++
              "}")
    it "Fills a one-dimensional array with a constant" $ do
      renderStatement array3Assign `shouldBe`
        pack ("\n" ++
              "for (size_t termina__i0 = 0U;\n" ++
              "     termina__i0 < 10U;\n" ++
              "     termina__i0 = termina__i0 + 1U) {\n" ++
              "    array3[termina__i0] = 0U;\n" ++
              "}")
    it "Fills a two-dimensional array with a constant" $ do
      renderStatement array4Assign `shouldBe`
        pack ("\n" ++
              "for (size_t termina__i0 = 0U;\n" ++
              "     termina__i0 < 10U;\n" ++
              "     termina__i0 = termina__i0 + 1U) {\n" ++
              "    for (size_t termina__i1 = 0U;\n" ++
              "         termina__i1 < 5U;\n" ++
              "         termina__i1 = termina__i1 + 1U) {\n" ++
              "        array4[termina__i0][termina__i1] = 0U;\n" ++
              "    }\n" ++
              "}")
    it "Fills a two-dimensional array from a row variable" $ do
      renderStatement array5Assign `shouldBe`
        pack ("\n" ++
              "for (size_t termina__i0 = 0U;\n" ++
              "     termina__i0 < 10U;\n" ++
              "     termina__i0 = termina__i0 + 1U) {\n" ++
              "    for (size_t termina__i1 = 0U;\n" ++
              "         termina__i1 < 5U;\n" ++
              "         termina__i1 = termina__i1 + 1U) {\n" ++
              "        array5[termina__i0][termina__i1] = array_row[termina__i1];\n" ++
              "    }\n" ++
              "}")
    it "Fills an array with a struct initializer" $ do
      renderStatement array6Assign `shouldBe`
        pack ("\n" ++
              "for (size_t termina__i0 = 0U;\n" ++
              "     termina__i0 < 10U;\n" ++
              "     termina__i0 = termina__i0 + 1U) {\n" ++
              "    array6[termina__i0].field0 = 0U;\n" ++
              "    array6[termina__i0].field1.field_a = 0U;\n" ++
              "    for (size_t termina__i1 = 0U;\n" ++
              "         termina__i1 < 10U;\n" ++
              "         termina__i1 = termina__i1 + 1U) {\n" ++
              "        array6[termina__i0].field1.field_b[termina__i1] = 0U;\n" ++
              "    }\n" ++
              "    array6[termina__i0].field1.field_c = 4294901760U;\n" ++
              "}")
    it "Assigns a string literal element-wise" $ do
      renderStatement str0Assign `shouldBe`
        pack (
          "\nstr0[0U] = 'H';\n" ++
          "str0[1U] = 'e';\n" ++
          "str0[2U] = 'l';\n" ++
          "str0[3U] = 'l';\n" ++
          "str0[4U] = 'o';\n" ++
          "str0[5U] = ' ';\n" ++
          "str0[6U] = 'w';\n" ++
          "str0[7U] = 'o';\n" ++
          "str0[8U] = 'r';\n" ++
          "str0[9U] = 'l';\n" ++
          "str0[10U] = 'd';\n" ++
          "str0[11U] = '!';")
  describe "Pretty printing unbox assignments" $ do
    it "Assigns a variable through an unbox" $ do
      renderStatement unboxVar0AssignFoo1 `shouldBe`
        pack "\n*(uint32_t *)box_var0.data = foo1;"
    it "Assigns a constant through an unbox" $ do
      renderStatement unboxVar0AssignConst `shouldBe`
        pack "\n*(uint32_t *)box_var0.data = 1024U;"