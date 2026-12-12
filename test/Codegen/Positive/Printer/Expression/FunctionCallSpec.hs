module Codegen.Positive.Printer.Expression.FunctionCallSpec (spec) where

import Codegen.Positive.Printer.Common

import Test.Hspec
import Semantic.AST
import Data.Text
import Semantic.Types
import Semantic.Environment (builtinParameter)

var0, var1, pVar :: Object SemanticAnn
-- | var0 : u16
var0 = Name "var0" (objSemAnn Mutable TUInt16)
-- | boxVar1 : 'box u16
var1 = Name "var1" boxUInt16SemAnn
-- | p_var : &u16
pVar = Name "p_var" refUInt16SemAnn

unboxVar1 :: Expression SemanticAnn
unboxVar1 = AccessObject (Unbox var1 (objSemAnn Mutable TUInt16))

referenceVar0, referenceVar1 :: Expression SemanticAnn
-- | &mut var0 : &u16
referenceVar0 = ReferenceExpression Mutable var0 refUInt16SemAnn
-- | &mut var1 : &u16
referenceVar1 = ReferenceExpression Mutable var1 refUInt16SemAnn

dereferencepVar :: Object SemanticAnn
-- | *p_var : u16
dereferencepVar = Dereference pVar (objSemAnn Mutable TUInt16)

array0, boxArray0 :: Object SemanticAnn
array0 = Name "array0" (arrayObjSemAnn Mutable TUInt32 (buildConstExprTUSize 10))
boxArray0 = Name "boxArray0" (boxArrayObjSemAnn TUInt32 (buildConstExprTUSize 10))

pArray1 :: Expression SemanticAnn
pArray1 = AccessObject (Name "p_array1" (refArraySemAnn TUInt32 (buildConstExprTUSize 10)))

referenceArray0 :: Expression SemanticAnn
referenceArray0 = ReferenceExpression Mutable array0 (refArraySemAnn TUInt32 (buildConstExprTUSize 10))

uint16Const :: Expression SemanticAnn
uint16Const = Literal (I (TInteger 1024 DecRepr) (Just (internalResolvedType TUInt16))) uint16ExprSemAnn

var0PlusConstant, var1PlusConstant :: Expression SemanticAnn
var0PlusConstant = BinOp Addition (AccessObject var0) uint16Const uint16ExprSemAnn
var1PlusConstant = BinOp Addition unboxVar1 uint16Const uint16ExprSemAnn

dereferencepVarPlusConstant :: Expression SemanticAnn
dereferencepVarPlusConstant = BinOp Addition (AccessObject dereferencepVar) uint16Const uint16ExprSemAnn

var0PlusVar1, dereferencepVar2PlusVar1 :: Expression SemanticAnn
var0PlusVar1 = BinOp Addition (AccessObject var0) unboxVar1 uint16ExprSemAnn
dereferencepVar2PlusVar1 = BinOp Addition (AccessObject dereferencepVar) unboxVar1 uint16ExprSemAnn

functionCallSingleVar0, functionCallSingleBoxVar1,
  functionCallSinglepVar :: Expression SemanticAnn
functionCallSingleVar0 = FunctionCall (internalTopLevelRefIdent "foo") [AccessObject var0] (funSemAnn [builtinParameter "bar" TUInt16] TUInt16)
functionCallSingleBoxVar1 = FunctionCall (internalTopLevelRefIdent "foo") [AccessObject var1] (funSemAnn [builtinParameter "element" (TBoxSubtype TUInt16)] TUnit)
functionCallSinglepVar = FunctionCall (internalTopLevelRefIdent "foo") [AccessObject pVar] (funSemAnn [builtinParameter "p" (TReference Mutable TUInt16)] TUnit)

functionCallSingleRefVar0, functionCallSingleRefBoxVar1,
  functionCallSingleDerefpVar :: Expression SemanticAnn
functionCallSingleRefVar0 = FunctionCall (internalTopLevelRefIdent "foo") [referenceVar0] (funSemAnn [builtinParameter "p" (TReference Mutable TUInt16)] TUnit)
functionCallSingleRefBoxVar1 = FunctionCall (internalTopLevelRefIdent "foo") [referenceVar1] (funSemAnn [builtinParameter "p" (TReference Mutable TUInt16)] TUnit)
functionCallSingleDerefpVar = FunctionCall (internalTopLevelRefIdent "foo") [AccessObject dereferencepVar] (funSemAnn [builtinParameter "bar" TInt16] TUnit)

functionCallSingleVar0PlusConstant, functionCallSingleBoxVar1PlusConstant,
  functionCallSingleVar0PlusVar1,
  functionCallSingleDerefpVarPlusConstant,
  functionCallSingleDerefpVarPlusDerefRefVar1 :: Expression SemanticAnn
functionCallSingleVar0PlusConstant = FunctionCall (internalTopLevelRefIdent "foo") [var0PlusConstant] (funSemAnn [builtinParameter "bar" TUInt16] TUnit)
functionCallSingleBoxVar1PlusConstant = FunctionCall (internalTopLevelRefIdent "foo") [var1PlusConstant] (funSemAnn [builtinParameter "bar" TUInt16] TUnit)
functionCallSingleVar0PlusVar1 = FunctionCall (internalTopLevelRefIdent "foo") [var0PlusVar1] (funSemAnn [builtinParameter "bar" TUInt16] TUnit)
functionCallSingleDerefpVarPlusConstant = FunctionCall (internalTopLevelRefIdent "foo") [dereferencepVarPlusConstant] (funSemAnn [builtinParameter "bar" TUInt16] TUnit)
functionCallSingleDerefpVarPlusDerefRefVar1 = FunctionCall (internalTopLevelRefIdent "foo") [dereferencepVar2PlusVar1] (funSemAnn [builtinParameter "bar" TUInt16] TUnit)

functionCallSingleBoxArray0, functionCallSinglepArray1 :: Expression SemanticAnn
functionCallSingleBoxArray0 = FunctionCall (internalTopLevelRefIdent "foo") [AccessObject boxArray0] (funSemAnn [builtinParameter "element" (TBoxSubtype (TArray TUInt32 (buildConstExprTUSize 10)))] TUnit)
functionCallSinglepArray1 = FunctionCall (internalTopLevelRefIdent "foo") [pArray1] (funSemAnn [builtinParameter "p" (TReference Mutable (TArray TUInt32 (buildConstExprTUSize 10)))] TUnit)

functionCallSingleRefArray0 :: Expression SemanticAnn
functionCallSingleRefArray0 = FunctionCall (internalTopLevelRefIdent "foo") [referenceArray0] (funSemAnn [builtinParameter "p" (TReference Mutable (TArray TUInt32 (buildConstExprTUSize 10)))] TUnit)

call2Parameters, call3Parameters :: Expression SemanticAnn
call2Parameters = FunctionCall (internalTopLevelRefIdent "foo2") [var0PlusConstant, var0PlusVar1] (funSemAnn [builtinParameter "bar0" TUInt16, builtinParameter "bar1" TUInt16] TUInt16)
call3Parameters = FunctionCall (internalTopLevelRefIdent "foo4")
  [
    AccessObject boxArray0,
    referenceVar1,
    functionCallSingleVar0,
    call2Parameters
  ] (funSemAnn [
      builtinParameter "element" (TBoxSubtype (TArray TUInt32 (buildConstExprTUSize 10))),
      builtinParameter "p" (TReference Mutable TUInt16),
      builtinParameter "bar0" TUInt16,
      builtinParameter "bar1" TUInt16
    ] TUnit)

spec :: Spec
spec = do
  describe "Pretty printing function call expressions with one parameter" $ do
    it "Prints the expression: foo(var0)" $ do
      renderExpression functionCallSingleVar0 `shouldBe`
        pack "foo(var0)"
    it "Prints the expression: foo(var1)" $ do
      renderExpression functionCallSingleBoxVar1 `shouldBe`
        pack "foo(var1)"
    it "Prints the expression: foo(p_var)" $ do
      renderExpression functionCallSinglepVar `shouldBe`
        pack "foo(p_var)"
    it "Prints the expression: foo(&var0)" $ do
      renderExpression functionCallSingleRefVar0 `shouldBe`
        pack "foo(&var0)"
    it "Prints the expression: foo(&var1)" $ do
      renderExpression functionCallSingleRefBoxVar1 `shouldBe`
        pack "foo((uint16_t *)var1.data)"
    it "Prints the expression: foo(*p_var)" $ do
      renderExpression functionCallSingleDerefpVar `shouldBe`
        pack "foo(*p_var)"
    it "Prints the expression: foo(var0 + 1024U : u16)" $ do
      renderExpression functionCallSingleVar0PlusConstant `shouldBe`
        pack "foo((uint16_t)(((uint32_t)var0 + 1024U) & 0xFFFFU))"
    it "Prints the expression: foo(var1 + 1024U : u16)" $ do
      renderExpression functionCallSingleBoxVar1PlusConstant `shouldBe`
        pack "foo((uint16_t)(((uint32_t)*(uint16_t *)var1.data + 1024U) & 0xFFFFU))"
    it "Prints the expression: foo(var0 + boxVar1)" $ do
      renderExpression functionCallSingleVar0PlusVar1 `shouldBe`
        pack "foo((uint16_t)(((uint32_t)var0 + *(uint16_t *)var1.data) & 0xFFFFU))"
    it "Prints the expression: foo(*p_var + 1024U : u16)" $ do
      renderExpression functionCallSingleDerefpVarPlusConstant `shouldBe`
        pack "foo((uint16_t)(((uint32_t)*p_var + 1024U) & 0xFFFFU))"
    it "Prints the expression: foo(*p_var + *p_boxVar3)" $ do
      renderExpression functionCallSingleDerefpVarPlusDerefRefVar1 `shouldBe`
        pack "foo((uint16_t)(((uint32_t)*p_var + *(uint16_t *)var1.data) & 0xFFFFU))"
    it "Prints the expression: foo(&array0)" $ do
      renderExpression functionCallSingleRefArray0 `shouldBe`
        pack "foo(array0)"
    it "Prints the expression: foo(boxArray0)" $ do
      renderExpression functionCallSingleBoxArray0 `shouldBe`
        pack "foo(boxArray0)"
    it "Prints the expression: foo(p_array1)" $ do
      renderExpression functionCallSinglepArray1 `shouldBe`
        pack "foo(p_array1)"
  describe "Pretty printing function call expressions with multiple parameters" $ do
    it "Prints the expression: foo2(var0 + 1024U, var0 + var1)" $ do
      renderExpression call2Parameters `shouldBe`
        pack ("foo2((uint16_t)(((uint32_t)var0 + 1024U) & 0xFFFFU),\n     " ++
              "(uint16_t)(((uint32_t)var0 + *(uint16_t *)var1.data) & 0xFFFFU))")
    it "Prints the expression: foo4(boxArray0, &boxVar1, foo(var0), foo2(var0 + 1024U, var0 + boxVar1))" $ do
      renderExpression call3Parameters `shouldBe`
        pack (
          "foo4(boxArray0, (uint16_t *)var1.data, foo(var0),\n     " ++
          "foo2((uint16_t)(((uint32_t)var0 + 1024U) & 0xFFFFU),\n          " ++
          "(uint16_t)(((uint32_t)var0 + *(uint16_t *)var1.data) & 0xFFFFU)))")
