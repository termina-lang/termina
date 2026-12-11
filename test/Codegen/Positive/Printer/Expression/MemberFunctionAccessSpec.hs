module Codegen.Positive.Printer.Expression.MemberFunctionAccessSpec (spec) where

import Codegen.Positive.Printer.Common

import Test.Hspec
import Semantic.AST
import Data.Text
import Semantic.Types
import Semantic.Environment (builtinParameter)

self, tmChannel, bar0, bar1 :: Object SemanticAnn
self = Name "self" (refGlobalResourceSemAnn "Resource")
tmChannel = Name "tm_channel" (msgQueueSemAnn (TStruct "TMDescriptor"))
bar0 = Name "bar0" (objSemAnn Mutable TUInt16)
bar1 = Name "bar1" boxUInt16SemAnn

selfDereference :: Object SemanticAnn
selfDereference = Dereference self (resourceObjSemAnn Mutable "Resource")

tmChannelsend, selfFoo0 :: Expression SemanticAnn
tmChannelsend = MemberFunctionCall tmChannel (internalMemberRefIdent "OutPort" "send") [AccessObject bar0] (funSemAnn [builtinParameter "element" TUInt16] TUnit)
selfFoo0 = MemberFunctionCall selfDereference (internalMemberRefIdent "Resource" "foo0") [AccessObject bar0, AccessObject bar1] (funSemAnn [builtinParameter "bar0" TUInt16, builtinParameter "bar1" TUInt16] TUnit)

tmChannelSendStmt, selfFoo0Stmt :: Statement SemanticAnn
tmChannelSendStmt = SingleExpStmt tmChannelsend stmtSemAnn
selfFoo0Stmt = SingleExpStmt selfFoo0 stmtSemAnn

spec :: Spec
spec = do
  describe "Pretty printing method call expressions" $ do
    it "Prints the expression: tm_channel.foo0(bar0)" $ do
      renderStatement tmChannelSendStmt `shouldBe`
        pack "\ntermina__out_port__send(termina__ev, tm_channel, (const void *)&bar0);"
    it "Prints the expression: (*self).foo0(bar0, bar1)" $ do
      renderStatement selfFoo0Stmt `shouldBe`
        pack "\nResource__foo0(termina__ev, self, bar0, bar1);"
