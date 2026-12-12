module Codegen.Positive.Printer.FunctionSpec (spec) where

import Test.Hspec
import Semantic.AST
import Data.Text
import Generator.Monadic
import Semantic.Types
import Codegen.Positive.Printer.Common
import Semantic.Environment (builtinParameter)

tmDescriptorTS :: TerminaType SemanticAnn
tmDescriptorTS = TStruct "TMDescriptor"

constUInt32 :: Expression SemanticAnn
-- | 1024 : u32
constUInt32 = Literal (I (TInteger 1024 DecRepr) (Just (internalResolvedType TUInt32))) uint32ExprSemAnn

arrayObjAnn :: SemanticAnn
arrayObjAnn = arrayObjSemAnn Mutable TUInt32 (buildConstExprTUSize 10)

arrayExprAnn :: SemanticAnn
arrayExprAnn = arrayExprSemAnn TUInt32 (buildConstExprTUSize 10)

refArrayAnn :: SemanticAnn
refArrayAnn = refArraySemAnn TUInt32 (buildConstExprTUSize 10)

tmDescriptorObjSemAnn :: SemanticAnn
tmDescriptorObjSemAnn = structObjSemAnn Mutable "TMDescriptor"

structAExprSemAnn, tmDescriptorExprSemAnn :: SemanticAnn
structAExprSemAnn = structExprSemAnn "StructA"
tmDescriptorExprSemAnn = structExprSemAnn "TMDescriptor"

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

structAFieldsInit1 :: Expression SemanticAnn
structAFieldsInit1 = 
    StructInitializer
        [FieldValueAssignment (internalMemberRefIdent "StructA" "field_a") (AccessObject (Name "param0" (objSemAnn Mutable TUInt32))) stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_b") (ArrayInitializer uint32Const0 (buildConstExprTUSize 10) arrayExprAnn) stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_c") uint32Const0xFFFF0000 stmtSemAnn] Nothing structAExprSemAnn

structAFieldsInit3 :: Expression SemanticAnn
structAFieldsInit3 = 
    StructInitializer
        [FieldValueAssignment (internalMemberRefIdent "StructA" "field_a") (AccessObject (Name "param0" (objSemAnn Mutable TUInt32))) stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_b") (AccessObject (Dereference (Name "param1" refArrayAnn) arrayObjAnn)) stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "StructA" "field_c") uint32Const0xFFFF0000 stmtSemAnn] Nothing structAExprSemAnn

tmDescriptorFieldsInit0 :: Expression SemanticAnn
tmDescriptorFieldsInit0 = 
    StructInitializer
        [FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field0") uint32Const0 stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field1") structAFieldsInit0 stmtSemAnn] Nothing tmDescriptorExprSemAnn

tmDescriptorFieldsInit1 :: Expression SemanticAnn
tmDescriptorFieldsInit1 = 
    StructInitializer
        [FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field0") uint32Const0 stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field1") structAFieldsInit1 stmtSemAnn] Nothing tmDescriptorExprSemAnn

tmDescriptorFieldsInit3 :: Expression SemanticAnn
tmDescriptorFieldsInit3 = 
    StructInitializer
        [FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field0") uint32Const0 stmtSemAnn,
         FieldValueAssignment (internalMemberRefIdent "TMDescriptor" "field1") structAFieldsInit3 stmtSemAnn] Nothing tmDescriptorExprSemAnn

struct0Declaration0, struct0Declaration1, struct0Declaration2, struct1Declaration :: Statement SemanticAnn
struct0Declaration0 = DeclarationStmt (internalBinderIdent "struct0") Mutable (internalResolvedType tmDescriptorTS) (Just tmDescriptorFieldsInit0) stmtSemAnn
struct0Declaration1 = DeclarationStmt (internalBinderIdent "struct0") Mutable (internalResolvedType tmDescriptorTS) (Just tmDescriptorFieldsInit1) stmtSemAnn
struct0Declaration2 = DeclarationStmt (internalBinderIdent "struct0") Mutable (internalResolvedType tmDescriptorTS) (Just tmDescriptorFieldsInit3) stmtSemAnn
struct1Declaration = DeclarationStmt (internalBinderIdent "struct1") Mutable (internalResolvedType tmDescriptorTS) (Just (AccessObject (Name "struct0" tmDescriptorObjSemAnn))) stmtSemAnn

struct0 :: Object SemanticAnn
struct0 = Name "struct0" tmDescriptorObjSemAnn

struct0field0 :: Expression SemanticAnn
struct0field0 = AccessObject (MemberAccess struct0 (internalMemberRefIdent "TMDescriptor" "field0") (objSemAnn Mutable TUInt32))

struct0Assignment0 :: Statement SemanticAnn
struct0Assignment0 = AssignmentStmt (MemberAccess struct0 (internalMemberRefIdent "TMDescriptor" "field0") (objSemAnn Mutable TUInt32)) (BinOp Addition struct0field0 constUInt32 uint32ExprSemAnn) unitSemAnn

returnVoid :: Statement SemanticAnn
returnVoid = ReturnStmt Nothing unitSemAnn

returnStructField0 :: Statement SemanticAnn
returnStructField0 = ReturnStmt (Just struct0field0) uint32ExprSemAnn

function0 :: AnnASTElement SemanticAnn
function0 = Function (internalBinderIdent "function0") [] Nothing (Block [struct0Declaration0, struct1Declaration, struct0Assignment0, returnVoid] stmtSemAnn) [] unitSemAnn

function1 :: AnnASTElement SemanticAnn
function1 = Function (internalBinderIdent "function1") [] (Just (internalResolvedType TUInt32)) (Block [struct0Declaration0, struct1Declaration, struct0Assignment0, returnStructField0] stmtSemAnn) [] unitSemAnn

function2 :: AnnASTElement SemanticAnn
function2 = Function (internalBinderIdent "function2") [builtinParameter "param0" TUInt32] (Just (internalResolvedType TUInt32))
  (Block [
    struct0Declaration1, 
    struct1Declaration, 
    struct0Assignment0, 
    returnStructField0] stmtSemAnn) [] unitSemAnn

function3 :: AnnASTElement SemanticAnn
function3 = Function (internalBinderIdent "function3") [builtinParameter "param0" TUInt32, builtinParameter "param1" (TReference Mutable (TArray TUInt32 (buildConstExprTUSize 10)))] (Just (internalResolvedType TUInt32)) 
  (Block [
    struct0Declaration2, 
    struct1Declaration, 
    struct0Assignment0,
    returnStructField0] stmtSemAnn) [] unitSemAnn

spec :: Spec
spec = do
  describe "Pretty printing function declarations" $ do
    it "Declares a void function with no parameters" $ do
      renderFunctionDecl emptyMonadicTypes function0 `shouldBe`
        pack "\nvoid function0(void);"
    it "Declares a function returning u32 with no parameters" $ do
      renderFunctionDecl emptyMonadicTypes function1 `shouldBe`
        pack "\nuint32_t function1(void);"
    it "Declares a function with one scalar parameter" $ do
      renderFunctionDecl emptyMonadicTypes function2 `shouldBe`
        pack "\nuint32_t function2(const uint32_t param0);"
    it "Declares a function with a scalar and an array parameter" $ do
      renderFunctionDecl emptyMonadicTypes function3 `shouldBe`
        pack "\nuint32_t function3(const uint32_t param0, uint32_t param1[10U]);"
  describe "Pretty printing function definitions" $ do
    it "Defines a void function with a struct body" $ do
      renderFunction function0 `shouldBe`
        pack "\nvoid function0(void) {\n    \n    TMDescriptor struct0 = { .field0 = 0U,\n                             .field1 = { .field_a = 0U, .field_b = { 0U, 0U, 0U,\n                                                                     0U, 0U, 0U,\n                                                                     0U, 0U, 0U,\n                                                                     0U },\n                                         .field_c = 4294901760U } };\n\n    TMDescriptor struct1 = struct0;\n\n    struct0.field0 = struct0.field0 + 1024U;\n\n    return;\n\n}"
    it "Defines a function returning a struct field" $ do
      renderFunction function1 `shouldBe`
        pack "\nuint32_t function1(void) {\n    \n    TMDescriptor struct0 = { .field0 = 0U,\n                             .field1 = { .field_a = 0U, .field_b = { 0U, 0U, 0U,\n                                                                     0U, 0U, 0U,\n                                                                     0U, 0U, 0U,\n                                                                     0U },\n                                         .field_c = 4294901760U } };\n\n    TMDescriptor struct1 = struct0;\n\n    struct0.field0 = struct0.field0 + 1024U;\n\n    return struct0.field0;\n\n}"
    it "Defines a function using a parameter in a struct field" $ do
      renderFunction function2 `shouldBe`
        pack "\nuint32_t function2(const uint32_t param0) {\n    \n    TMDescriptor struct0 = { .field0 = 0U,\n                             .field1 = { .field_a = param0, .field_b = { 0U, 0U,\n                                                                         0U, 0U,\n                                                                         0U, 0U,\n                                                                         0U, 0U,\n                                                                         0U,\n                                                                         0U },\n                                         .field_c = 4294901760U } };\n\n    TMDescriptor struct1 = struct0;\n\n    struct0.field0 = struct0.field0 + 1024U;\n\n    return struct0.field0;\n\n}"
