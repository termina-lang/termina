{-# LANGUAGE OverloadedStrings #-}
-- | The &out mode in the variable usage check: the caller passes an object
-- that may be unassigned and is assigned by the call, and the receiver
-- assigns it on every path before it returns.
module VarUsage.OutReferenceSpec (spec) where

import VarUsage.Common (varUsageErrorCode)

import Test.Hspec

-- | A function that assigns its &out parameter.
one :: String
one =
  "function one(r : &out u8) {\n" ++
  "    *r = 1 : u8;\n" ++
  "    return;\n" ++
  "}\n"

spec :: Spec
spec = describe "Variable usage: &out references" $ do

  it "accepts an unassigned object passed by &out and read after the call" $
    varUsageErrorCode (one ++
      "function use() -> u8 {\n" ++
      "    var x : u8;\n" ++
      "    one(&out x);\n" ++
      "    return x;\n" ++
      "}\n") `shouldBe` Nothing

  it "accepts an &out parameter assigned on both branches" $
    varUsageErrorCode
      ("function pick(c : bool, r : &out u8) {\n" ++
       "    if (c) {\n" ++
       "        *r = 1 : u8;\n" ++
       "    } else {\n" ++
       "        *r = 2 : u8;\n" ++
       "    }\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Nothing

  it "accepts an &out parameter handed on to another one" $
    varUsageErrorCode (one ++
      "function two(r : &out u8) {\n" ++
      "    one(r);\n" ++
      "    return;\n" ++
      "}\n" ++
      "function use() -> u8 {\n" ++
      "    var x : u8;\n" ++
      "    two(&out x);\n" ++
      "    return x;\n" ++
      "}\n") `shouldBe` Nothing

  it "accepts the fields of an &out parameter written once it is assigned" $
    varUsageErrorCode
      ("struct Pair {\n" ++
       "    a : u8;\n" ++
       "    b : u8;\n" ++
       "};\n" ++
       "function fill(r : &out Pair) {\n" ++
       "    *r = {a = 0 : u8, b = 0 : u8} : Pair;\n" ++
       "    r->b = 3 : u8;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Nothing

  it "rejects a read of an &out parameter before it is assigned (VUE-007)" $
    varUsageErrorCode
      ("function inc(r : &out u8) {\n" ++
       "    *r = *r + 1 : u8;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-007"

  it "rejects a field of an &out parameter written before it is assigned (VUE-008)" $
    varUsageErrorCode
      ("struct Pair {\n" ++
       "    a : u8;\n" ++
       "    b : u8;\n" ++
       "};\n" ++
       "function fill(r : &out Pair) {\n" ++
       "    r->a = 1 : u8;\n" ++
       "    *r = {a = 0 : u8, b = 0 : u8} : Pair;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-008"

  it "rejects an &out parameter assigned twice without a read between (VUE-006)" $
    varUsageErrorCode
      ("function two(r : &out u8) {\n" ++
       "    *r = 1 : u8;\n" ++
       "    *r = 2 : u8;\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-006"

  it "rejects an assignment that an &out overwrites before it is read (VUE-006)" $
    varUsageErrorCode (one ++
      "function use() -> u8 {\n" ++
      "    var x : u8;\n" ++
      "    x = 5 : u8;\n" ++
      "    one(&out x);\n" ++
      "    return x;\n" ++
      "}\n") `shouldBe` Just "VUE-006"

  it "rejects an initializer that an &out overwrites before it is read (VUE-009)" $
    varUsageErrorCode (one ++
      "function use() -> u8 {\n" ++
      "    var x : u8 = 0 : u8;\n" ++
      "    one(&out x);\n" ++
      "    return x;\n" ++
      "}\n") `shouldBe` Just "VUE-009"

  it "rejects a return on a path that does not assign the &out parameter (VUE-010)" $
    varUsageErrorCode
      ("function pick(c : bool, r : &out u8) {\n" ++
       "    if (c) {\n" ++
       "        *r = 1 : u8;\n" ++
       "    }\n" ++
       "    return;\n" ++
       "}\n") `shouldBe` Just "VUE-010"
