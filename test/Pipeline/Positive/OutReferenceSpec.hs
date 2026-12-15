-- | The &out mode through the whole pipeline: where it is written, which
-- objects it takes, and the aliasing of the references by which a call writes.
module Pipeline.Positive.OutReferenceSpec (spec) where

import Pipeline.Common (compileErrorCode)

import Data.Text (pack)
import Test.Hspec

-- | Two functions with &out parameters, and a driver whose body each case
-- gives.
prog :: String -> String
prog body =
    "function one(r : &out u8) {\n" ++
    "    *r = 1 : u8;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function two(a : &out u8, b : &out u8) {\n" ++
    "    *a = 1 : u8;\n" ++
    "    *b = 2 : u8;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function use() -> u8 {\n" ++
    body ++
    "}\n"

spec :: Spec
spec = describe "Pipeline: &out references" $ do

  it "compiles a call that assigns two unassigned objects" $
    compileErrorCode (prog
      ("    var x : u8;\n" ++
       "    var y : u8;\n" ++
       "    two(&out x, &out y);\n" ++
       "    return x + y;\n")) `shouldBe` Nothing

  it "compiles an &out parameter of a procedure of an interface and of its class" $
    compileErrorCode
      ("interface ISource {\n" ++
       "    procedure next(&mut self, value : &out u32);\n" ++
       "};\n" ++
       "resource class CSource provides ISource {\n" ++
       "    count : u32;\n" ++
       "    procedure next(&mut self, value : &out u32) {\n" ++
       "        self->count = self->count + 1 : u32;\n" ++
       "        *value = self->count;\n" ++
       "        return;\n" ++
       "    }\n" ++
       "};\n") `shouldBe` Nothing

  it "compiles an &out option-box parameter that the procedure fills with None" $
    compileErrorCode
      ("interface ISource {\n" ++
       "    procedure next(&mut self, result : &out Option<box u32>);\n" ++
       "};\n" ++
       "resource class CSource provides ISource {\n" ++
       "    count : u32;\n" ++
       "    procedure next(&mut self, result : &out Option<box u32>) {\n" ++
       "        self->count = self->count + 1 : u32;\n" ++
       "        *result = None;\n" ++
       "        return;\n" ++
       "    }\n" ++
       "};\n") `shouldBe` Nothing

  it "rejects an &out option-box parameter left unfilled on a path (VUE-010)" $
    compileErrorCode
      ("interface ISource {\n" ++
       "    procedure next(&mut self, result : &out Option<box u32>);\n" ++
       "};\n" ++
       "resource class CSource provides ISource {\n" ++
       "    count : u32;\n" ++
       "    procedure next(&mut self, result : &out Option<box u32>) {\n" ++
       "        self->count = self->count + 1 : u32;\n" ++
       "        if (self->count > 3 : u32) {\n" ++
       "            *result = None;\n" ++
       "        }\n" ++
       "        return;\n" ++
       "    }\n" ++
       "};\n") `shouldBe` Just (pack "VUE-010")

  it "rejects a &mut parameter passed where an &out one is expected, and accepts &out of what it points to" $ do
    let swap call =
          "function twice(r : &mut u8) {\n" ++
          "    if (*r > 3 : u8) {\n" ++
          "        " ++ call ++ "\n" ++
          "    }\n" ++
          "    return;\n" ++
          "}\n"
    compileErrorCode (prog ("    var x : u8;\n    one(&out x);\n    return x;\n") ++ swap "one(r);")
      `shouldBe` Just (pack "SE-037")
    compileErrorCode (prog ("    var x : u8;\n    one(&out x);\n    return x;\n") ++ swap "one(&out *r);")
      `shouldBe` Nothing

  it "rejects a &mut reference where the parameter is &out (SE-037)" $
    compileErrorCode (prog
      ("    var x : u8 = 0 : u8;\n" ++
       "    one(&mut x);\n" ++
       "    return x;\n")) `shouldBe` Just (pack "SE-037")

  it "rejects an &out reference to an immutable object (SE-039)" $
    compileErrorCode (prog
      ("    let x : u8 = 0 : u8;\n" ++
       "    one(&out x);\n" ++
       "    return x;\n")) `shouldBe` Just (pack "SE-039")

  it "rejects two &out references to the same object in one call (VUE-006)" $
    compileErrorCode (prog
      ("    var x : u8;\n" ++
       "    two(&out x, &out x);\n" ++
       "    return x;\n")) `shouldBe` Just (pack "VUE-006")

  it "rejects two &out references to the same element in one call (SEF-001)" $
    compileErrorCode (prog
      ("    var a : [u8; 2] = [0 : u8; 2];\n" ++
       "    two(&out a[0], &out a[0]);\n" ++
       "    return a[0];\n")) `shouldBe` Just (pack "SEF-001")
