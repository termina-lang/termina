-- | End-to-end tests for the aliasing check of the references that one call
-- receives: two @&mut@ references to the same object are rejected (SEF-001),
-- and so is a @&mut@ together with a @&@ (SEF-008), while distinct objects,
-- and the same object across separate statements, are fine. Driven through
-- the whole pipeline, which runs the side-effect pass.
module SideEffects.AliasingSpec (spec) where

import Pipeline.Common (compileErrorCode)

import Data.Text (pack)
import Test.Hspec

-- Two functions taking mutable references, and a driver whose body is supplied
-- per case (each case declares exactly the objects it uses, so the unused-
-- variable check does not fire first).
prog :: String -> String
prog triggerBody =
    "function set2(a : &mut u32, b : &mut u32) {\n" ++
    "    *a = 0 : u32;\n" ++
    "    *b = 1 : u32;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function set1(a : &mut u32) {\n" ++
    "    *a = 0 : u32;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function trigger() {\n" ++
    triggerBody ++
    "    return;\n" ++
    "}\n"

-- A struct plus functions taking a whole-struct reference and a field
-- reference, to exercise overlapping (prefix) access paths.
progStruct :: String -> String
progStruct triggerBody =
    "struct S {\n" ++
    "    a : u32;\n" ++
    "    b : u32;\n" ++
    "};\n" ++
    "function useS(s : &mut S, v : &mut u32) {\n" ++
    "    (*s).a = *v;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function set2(a : &mut u32, b : &mut u32) {\n" ++
    "    *a = 0 : u32;\n" ++
    "    *b = 1 : u32;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function trigger() {\n" ++
    triggerBody ++
    "    return;\n" ++
    "}\n"

-- A resource with a &mut self method and a procedure that drives it, to
-- exercise the implicit mutable borrow of the receiver.
progMethod :: String -> String
progMethod runBody =
    "interface IR {\n" ++
    "    procedure run(&mut self);\n" ++
    "};\n" ++
    "resource class R provides IR {\n" ++
    "    counter : u32;\n" ++
    "    method update(&mut self, v : &mut u32) {\n" ++
    "        *v = self->counter;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "    procedure run(&mut self) {\n" ++
    runBody ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- Functions taking a mutable and an immutable reference, two immutable ones
-- and a reference together with a value, and a driver that receives a mutable
-- reference as a parameter.
progMixed :: String -> String
progMixed triggerBody =
    "struct S {\n" ++
    "    a : u32;\n" ++
    "    b : u32;\n" ++
    "};\n" ++
    "function copy(a : &mut u32, b : &u32) {\n" ++
    "    *a = *b;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function copyB(a : &mut u32, s : &S) {\n" ++
    "    *a = (*s).b;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function copy2(a : &mut [u32; 2], b : &[u32; 2]) {\n" ++
    "    a[0] = b[0];\n" ++
    "    return;\n" ++
    "}\n" ++
    "function add(a : &u32, b : &u32) -> u32 {\n" ++
    "    return *a + *b;\n" ++
    "}\n" ++
    "function get(v : &u32) -> u32 {\n" ++
    "    return *v;\n" ++
    "}\n" ++
    "function set(a : &mut u32, v : u32) {\n" ++
    "    *a = v;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function set2(a : &mut u32, b : &mut u32) {\n" ++
    "    *a = 0 : u32;\n" ++
    "    *b = 1 : u32;\n" ++
    "    return;\n" ++
    "}\n" ++
    "function trigger(p : &mut u32, x0 : u32) -> u32 {\n" ++
    "    var x : u32 = x0;\n" ++
    "    var s : S = {a = x0, b = x0};\n" ++
    "    var arr : [u32; 4] = [x0; 4];\n" ++
    triggerBody ++
    "    return x + s.a + s.b + arr[0] + *p;\n" ++
    "}\n"

-- A resource with one method, supplied per case, and a procedure that calls
-- it, to exercise the reference to the receiver that the call carries.
progReceiver :: String -> String -> String
progReceiver method runBody =
    "interface IR {\n" ++
    "    procedure run(&mut self);\n" ++
    "};\n" ++
    "resource class R provides IR {\n" ++
    "    counter : u32;\n" ++
    method ++
    "    procedure run(&mut self) {\n" ++
    runBody ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

spec :: Spec
spec = do
  describe "SEF-008: a mutable and an immutable reference to the same object in one call" $ do
    it "rejects &mut x and &x" $
      compileErrorCode (progMixed
        "    copy(&mut x, &x);\n")
        `shouldBe` Just (pack "SEF-008")
    it "rejects &mut s.a and &s (a field and the whole object)" $
      compileErrorCode (progMixed
        "    copyB(&mut s.a, &s);\n")
        `shouldBe` Just (pack "SEF-008")
    it "rejects a mutable and an immutable slice of the same array" $
      compileErrorCode (progMixed
        "    copy2(&mut arr[0 : usize .. 2 : usize], &arr[2 : usize .. 4 : usize]);\n")
        `shouldBe` Just (pack "SEF-008")
    it "rejects a &mut parameter passed on together with a & to what it points to" $
      compileErrorCode (progMixed
        "    copy(p, &(*p));\n")
        `shouldBe` Just (pack "SEF-008")
    it "accepts &mut s.a and &s.b (distinct fields)" $
      compileErrorCode (progMixed
        "    copy(&mut s.a, &s.b);\n")
        `shouldBe` Nothing
    it "accepts two immutable references to the same object" $
      compileErrorCode (progMixed
        "    set(p, add(&s.a, &s.a));\n")
        `shouldBe` Nothing
    it "accepts &mut x together with the value of x" $
      compileErrorCode (progMixed
        "    set(&mut x, x);\n")
        `shouldBe` Nothing
    it "accepts &x in a nested call, which has returned when the outer one starts" $
      compileErrorCode (progMixed
        "    set(&mut x, get(&x));\n")
        `shouldBe` Nothing

  describe "SEF-008: the receiver of a method aliases an argument" $ do
    it "rejects a &self method that receives &mut self->counter" $
      compileErrorCode (progReceiver
        "    method read(&self, v : &mut u32) {\n\
        \        *v = self->counter;\n\
        \        return;\n\
        \    }\n"
        "        self->read(&mut self->counter);\n")
        `shouldBe` Just (pack "SEF-008")
    it "rejects a &mut self method that receives &self->counter" $
      compileErrorCode (progReceiver
        "    method bump(&mut self, v : &u32) {\n\
        \        self->counter = *v;\n\
        \        return;\n\
        \    }\n"
        "        self->bump(&self->counter);\n")
        `shouldBe` Just (pack "SEF-008")
    it "accepts a &self method that receives &self->counter" $
      compileErrorCode (progReceiver
        "    method same(&self, v : &u32) -> bool {\n\
        \        return self->counter == *v;\n\
        \    }\n"
        "        var equal : bool = self->same(&self->counter);\n\
        \        if (equal) {\n\
        \            self->counter = 0 : u32;\n\
        \        }\n")
        `shouldBe` Nothing

  describe "SEF-001: a &mut parameter passed on twice" $ do
    it "rejects p and p" $
      compileErrorCode (progMixed
        "    set2(p, p);\n")
        `shouldBe` Just (pack "SEF-001")
    it "rejects p and &mut (*p)" $
      compileErrorCode (progMixed
        "    set2(p, &mut (*p));\n")
        `shouldBe` Just (pack "SEF-001")

  describe "SEF-001: implicit &mut self receiver aliases a &mut argument" $ do
    it "rejects self->update(&mut self->counter)" $
      compileErrorCode (progMethod
        "        self->update(&mut self->counter);\n")
        `shouldBe` Just (pack "SEF-001")
    it "accepts self->update(&mut x) on an unrelated local" $
      compileErrorCode (progMethod
        "        var x : u32 = 0 : u32;\n\
        \        self->update(&mut x);\n")
        `shouldBe` Nothing

  describe "SEF-001: overlapping mutable references (prefix)" $ do
    it "rejects &mut s and &mut s.a (whole object and its field)" $
      compileErrorCode (progStruct
        "    var s : S = {a = 0 : u32, b = 0 : u32};\n\
        \    useS(&mut s, &mut s.a);\n")
        `shouldBe` Just (pack "SEF-001")
    it "accepts &mut s.a and &mut s.b (distinct fields)" $
      compileErrorCode (progStruct
        "    var s : S = {a = 0 : u32, b = 0 : u32};\n\
        \    set2(&mut s.a, &mut s.b);\n")
        `shouldBe` Nothing

  describe "SEF-001: two mutable references to the same object" $ do
    it "rejects &mut x passed twice to one call" $
      compileErrorCode (prog
        "    var x : u32 = 0 : u32;\n\
        \    set2(&mut x, &mut x);\n")
        `shouldBe` Just (pack "SEF-001")

  describe "SEF-001: well-formed mutable references are accepted" $ do
    it "accepts &mut x and &mut y (distinct objects)" $
      compileErrorCode (prog
        "    var x : u32 = 0 : u32;\n\
        \    var y : u32 = 0 : u32;\n\
        \    set2(&mut x, &mut y);\n")
        `shouldBe` Nothing
    it "accepts &mut x in two separate statements (per-expression scope)" $
      compileErrorCode (prog
        "    var x : u32 = 0 : u32;\n\
        \    set1(&mut x);\n\
        \    set1(&mut x);\n")
        `shouldBe` Nothing
