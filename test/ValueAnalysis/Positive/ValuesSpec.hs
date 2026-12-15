-- | Value analysis positive tests: a condition the pass cannot show to be
-- invariant raises no error.
--
-- These are the cases that decide whether the pass is usable at all, since
-- VAE-001 stops a build: a value the walk of a loop has not settled yet, a
-- variable two branches disagree on, one that a call may have written behind
-- the pass's back, and one whose value comes from outside the body.
module ValueAnalysis.Positive.ValuesSpec (spec) where

import Pipeline.Common (compileErrorCode)

import Test.Hspec

spec :: Spec
spec = do
  describe "ValueAnalysis: a condition that is not invariant raises no error" $ do

    it "accepts a condition that only the first turn of a loop decides" $ do
      let src = "function f() -> u32 {\n" ++
                "    var x : u32 = 0 : u32;\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    for i : usize in 0 : usize .. 4 : usize {\n" ++
                "        if (x == 0 : u32) {\n" ++
                "            y = y + 1 : u32;\n" ++
                "        }\n" ++
                "        x = 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a break condition the body of the loop falsifies" $ do
      let src = "function f() -> u32 {\n" ++
                "    var x : u32 = 0 : u32;\n" ++
                "    var go : bool = true;\n" ++
                "    for i : usize in 0 : usize .. 4 : usize while (go) {\n" ++
                "        x = x + 1 : u32;\n" ++
                "        go = false;\n" ++
                "    }\n" ++
                "    return x;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a variable the two paths before it disagree on" $ do
      let src = "function f(flag : bool) -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    var x : u32 = 1 : u32;\n" ++
                "    if (flag) {\n" ++
                "        x = 2 : u32;\n" ++
                "    }\n" ++
                "    if (x == 2 : u32) {\n" ++
                "        y = y + 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a variable a call may have written through a mutable reference" $ do
      let src = "function g(dest : &mut u32) {\n" ++
                "    *dest = *dest + 1 : u32;\n" ++
                "    return;\n" ++
                "}\n" ++
                "function f() -> u32 {\n" ++
                "    var x : u32 = 0 : u32;\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    g(&mut x);\n" ++
                "    if (x == 0 : u32) {\n" ++
                "        y = y + 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a condition on a value that comes from a parameter" $ do
      let src = "function f(n : u32) -> u32 {\n" ++
                "    var x : u32 = 0 : u32;\n" ++
                "    if (n == 0 : u32) {\n" ++
                "        x = 1 : u32;\n" ++
                "    }\n" ++
                "    return x;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a variable a loop leaves at a value it did not start from" $ do
      let src = "function f() -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    var x : u32 = 0 : u32;\n" ++
                "    for i : usize in 0 : usize .. 4 : usize {\n" ++
                "        x = x + 1 : u32;\n" ++
                "    }\n" ++
                "    if (x == 0 : u32) {\n" ++
                "        y = y + 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a comparison the branch it is nested in does not decide" $ do
      let src = "function f(n : u32) -> u32 {\n" ++
                "    var x : u32 = 0 : u32;\n" ++
                "    if (n == 3 : u32) {\n" ++
                "        x = 1 : u32;\n" ++
                "    } else {\n" ++
                "        if (n == 4 : u32) {\n" ++
                "            x = 2 : u32;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return x;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | One branch leaves the option at Some and the other at None, so the
    -- test of the variant goes both ways.
    it "accepts a variant test of an option only some paths decide" $ do
      let src = "function f(n : u32) -> u32 {\n" ++
                "    var y : u32;\n" ++
                "    var opt : Option<u32>;\n" ++
                "    if (n == 1 : u32) {\n" ++
                "        opt = Some(3 : u32);\n" ++
                "    } else {\n" ++
                "        opt = None;\n" ++
                "    }\n" ++
                "    if (opt is None) {\n" ++
                "        y = 7 : u32;\n" ++
                "    } else {\n" ++
                "        y = 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | Every case of the match is a variant the callee gives back, so the
    -- match says no more than the type does.
    it "accepts a match every case of which the discriminant may hold" $ do
      let src = "enum Range { Above, Below, Within };\n" ++
                "function check(n : u32) -> Range {\n" ++
                "    var s : Range;\n" ++
                "    if (n == 1 : u32) {\n" ++
                "        s = Range::Above;\n" ++
                "    } else if (n == 2 : u32) {\n" ++
                "        s = Range::Below;\n" ++
                "    } else {\n" ++
                "        s = Range::Within;\n" ++
                "    }\n" ++
                "    return s;\n" ++
                "}\n" ++
                "function f(n : u32) -> u32 {\n" ++
                "    var y : u32;\n" ++
                "    var s : Range = check(n);\n" ++
                "    match s {\n" ++
                "        case Above => {\n" ++
                "            y = 1 : u32;\n" ++
                "        }\n" ++
                "        case Below => {\n" ++
                "            y = 2 : u32;\n" ++
                "        }\n" ++
                "        case Within => {\n" ++
                "            y = 3 : u32;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | One of the two branches leaves the enumeration at the variant the
    -- condition asks about and the other does not.
    it "accepts a variant test only some paths decide" $ do
      let src = "enum State { Init, Running, Exit };\n" ++
                "function f(n : u32) -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    var s : State = State::Init;\n" ++
                "    if (n == 1 : u32) {\n" ++
                "        s = State::Exit;\n" ++
                "    }\n" ++
                "    if (s is State::Exit) {\n" ++
                "        y = 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | The body of the callee gives back a parameter, which the walk knows
    -- nothing about, so the function is left without values and the call says
    -- nothing. A summary that missed one of the values a function gives back
    -- would have the call site claim more than the callee does.
    it "accepts a condition on a call whose value the callee does not fix" $ do
      let src = "function passthrough(n : u32) -> u32 {\n" ++
                "    return n;\n" ++
                "}\n" ++
                "function f(n : u32) -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    if (passthrough(n) < 5 : u32) {\n" ++
                "        y = 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | The two values the callee gives back decide the comparison in opposite
    -- ways.
    it "accepts a condition only some of the values a call gives back decide" $ do
      let src = "function pick(b : bool) -> u32 {\n" ++
                "    var r : u32 = 1 : u32;\n" ++
                "    if (b) {\n" ++
                "        r = 2 : u32;\n" ++
                "    }\n" ++
                "    return r;\n" ++
                "}\n" ++
                "function f(b : bool) -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    if (pick(b) < 2 : u32) {\n" ++
                "        y = 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | The walk of the pass never sees the increment of a loop, which lives
    -- only in the generated C, so an iterator seeded with the value it starts
    -- at would keep that value for ever and this condition would be reported.
    -- It is seeded with the whole range instead, and this pins that.
    it "accepts a condition on the value a loop iterator starts at" $ do
      let src = "function f() -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    for i : usize in 0 : usize .. 4 : usize {\n" ++
                "        if (i == 0 : usize) {\n" ++
                "            y = y + 1 : u32;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | The condition holds on the first two turns and fails on the other two.
    it "accepts a condition only some turns of a loop decide" $ do
      let src = "function f() -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    for i : usize in 0 : usize .. 4 : usize {\n" ++
                "        if (i < 2 : usize) {\n" ++
                "            y = y + 1 : u32;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | From a disjunction that holds, all that follows is that one of its two
    -- halves does, and which one is not known. Learning either of them would
    -- be a finding on correct code, so this pins the silence.
    it "accepts a condition under a disjunction, which bounds nothing" $ do
      let src = "function f(x : u32) -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    if (x > 5 : u32 || x < 3 : u32) {\n" ++
                "        if (x < 30 : u32) {\n" ++
                "            y = 1 : u32;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | The mirror of the case above: from a conjunction that fails, all that
    -- follows is that one of its halves does, so the else learns nothing.
    it "accepts a condition in the else of a conjunction, which bounds nothing" $ do
      let src = "function f(x : u32) -> u32 {\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    if (x > 0 : u32 && x < 20 : u32) {\n" ++
                "        y = 1 : u32;\n" ++
                "    } else {\n" ++
                "        if (x < 30 : u32) {\n" ++
                "            y = 2 : u32;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a condition that only part of an interval from an addition decides" $ do
      let src = "function f(x : u8) -> u8 {\n" ++
                "    var r : u8 = 0 : u8;\n" ++
                "    if (x > 5 : u8 && x < 10 : u8) {\n" ++
                "        let y : u8 = x + 17 : u8;\n" ++
                "        if (y > 25 : u8) {\n" ++
                "            r = 1 : u8;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return r;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a condition on an unsigned addition that may wrap" $ do
      let src = "function f(x : u8) -> u8 {\n" ++
                "    var r : u8 = 0 : u8;\n" ++
                "    if (x > 5 : u8) {\n" ++
                "        let y : u8 = x + 250 : u8;\n" ++
                "        if (y < 10 : u8) {\n" ++
                "            r = 1 : u8;\n" ++
                "        }\n" ++
                "    }\n" ++
                "    return r;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | The two values the paths leave decide the comparison in opposite ways,
    -- which is the case the abstract evaluator has to leave alone.
    it "accepts a comparison only some of the values a variable may hold decide" $ do
      let src = "function f(flag : bool) -> u32 {\n" ++
                "    var x : u32 = 0 : u32;\n" ++
                "    if (flag) {\n" ++
                "        x = 1 : u32;\n" ++
                "    }\n" ++
                "    var y : u32 = 0 : u32;\n" ++
                "    if (x < 1 : u32) {\n" ++
                "        y = 1 : u32;\n" ++
                "    }\n" ++
                "    return y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

  -- | An operation whose check some of the values of the path pass and others
  -- fail keeps its check and raises no error (VAE-003 needs all of them to
  -- fail), and so does one on which the path says nothing.
  describe "ValueAnalysis: operations that may pass their check" $ do

    it "accepts a shift by an amount only some of whose values reach the width" $ do
      let src = "function f(s : u32) -> u32 {\n" ++
                "    var mask : u32 = 0;\n" ++
                "    if s > 20 : u32 && s < 40 : u32 {\n" ++
                "        mask = 1 : u32 << s;\n" ++
                "    }\n" ++
                "    return mask;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts an access by a loop index that runs past the array" $ do
      let src = "function f(buf : &[u32; 4]) -> u32 {\n" ++
                "    var total : u32 = 0;\n" ++
                "    for i : usize in 0 .. 8 {\n" ++
                "        total = total + buf[i];\n" ++
                "    }\n" ++
                "    return total;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a division by a divisor the path says nothing about" $ do
      let src = "function f(x : u32, y : u32) -> u32 {\n" ++
                "    return x / y;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    -- | The runtime gives 0 for the remainder of the minimum by -1.
    it "accepts the remainder of the minimum of the type by -1" $ do
      let src = "function f() -> i8 {\n" ++
                "    let a : i8 = -128 : i8;\n" ++
                "    return a % -1 : i8;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing

    it "accepts a signed addition only some of whose results overflow" $ do
      let src = "function f(a : i8) -> i8 {\n" ++
                "    var r : i8 = 0;\n" ++
                "    if a > 0 : i8 {\n" ++
                "        r = a + 100 : i8;\n" ++
                "    }\n" ++
                "    return r;\n" ++
                "}"
      compileErrorCode src `shouldBe` Nothing
