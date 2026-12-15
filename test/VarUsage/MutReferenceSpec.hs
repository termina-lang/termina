{-# LANGUAGE OverloadedStrings #-}
-- | The value that a &mut parameter of a function or a method brings in: some
-- path uses it before the parameter is assigned as a whole (VUE-011). A
-- procedure takes its signature from an interface and is not checked.
module VarUsage.MutReferenceSpec (spec) where

import VarUsage.Common (varUsageErrorCode)

import Test.Hspec

spec :: Spec
spec = describe "Variable usage: the value of a &mut parameter" $ do

  it "rejects a parameter assigned before its value is used (VUE-011)" $
    varUsageErrorCode
      ("function f(x : &mut u32) {\n" ++
       "    *x = 5 : u32;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-011"

  it "rejects a parameter assigned on both branches before its value is used (VUE-011)" $
    varUsageErrorCode
      ("function f(c : bool, x : &mut u32) {\n" ++
       "    if (c) {\n" ++
       "        *x = 1 : u32;\n" ++
       "    } else {\n" ++
       "        *x = 2 : u32;\n" ++
       "    }\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-011"

  it "rejects a parameter handed on by &out before its value is used (VUE-011)" $
    varUsageErrorCode
      ("function one(r : &out u32) {\n" ++
       "    *r = 1 : u32;\n" ++
       "    return;\n" ++
       "}\n" ++
       "function f(x : &mut u32) {\n" ++
       "    one(&out *x);\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-011"

  it "accepts a parameter that one path leaves as it came" $
    varUsageErrorCode
      ("function f(c : bool, x : &mut u32) {\n" ++
       "    if (c) {\n" ++
       "        *x = 5 : u32;\n" ++
       "    }\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Nothing

  it "accepts a field written, with the rest of the parameter as it came" $
    varUsageErrorCode
      ("struct S {\n" ++
       "    a : u32;\n" ++
       "    b : u32;\n" ++
       "};\n" ++
       "function f(s : &mut S) {\n" ++
       "    s->a = 1 : u32;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Nothing

  it "accepts a parameter read before it is assigned" $
    varUsageErrorCode
      ("function f(x : &mut u32) {\n" ++
       "    let y : u32 = *x;\n" ++
       "    *x = y + 1 : u32;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Nothing

  it "rejects a parameter assigned twice without a read between (VUE-006)" $
    varUsageErrorCode
      ("function f(x : &mut u32) {\n" ++
       "    let y : u32 = *x;\n" ++
       "    *x = y;\n" ++
       "    *x = y + 1 : u32;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-006"

  it "rejects a parameter that is not used at all as such (VUE-002)" $
    varUsageErrorCode
      ("function f(x : &mut u32) {\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-002"

  it "rejects the parameter of a method (VUE-011)" $
    varUsageErrorCode
      ("interface I {\n" ++
       "    procedure p(&mut self);\n" ++
       "};\n" ++
       "resource class C provides I {\n" ++
       "    n : u32;\n" ++
       "    method m(&mut self, x : &mut u32) {\n" ++
       "        *x = self->n;\n" ++
       "        return;\n" ++
       "    }\n" ++
       "    procedure p(&mut self) {\n" ++
       "        var v : u32 = 0 : u32;\n" ++
       "        self->m(&mut v);\n" ++
       "        self->n = v;\n" ++
       "        return;\n" ++
       "    }\n" ++
       "};\n") `shouldBe` Just "VUE-011"

  it "accepts a procedure that assigns its &mut parameter, whose signature the interface gives" $
    varUsageErrorCode
      ("interface I {\n" ++
       "    procedure p(&mut self, x : &mut u32);\n" ++
       "};\n" ++
       "resource class C provides I {\n" ++
       "    n : u32;\n" ++
       "    procedure p(&mut self, x : &mut u32) {\n" ++
       "        *x = self->n;\n" ++
       "        return;\n" ++
       "    }\n" ++
       "};\n") `shouldBe` Nothing
