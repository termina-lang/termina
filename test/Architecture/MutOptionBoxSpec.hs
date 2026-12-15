-- | The sources of the boxes that go through an &mut option-box parameter: the
-- box of the caller enters the procedure, and what comes back is what the
-- procedure writes, and also the box that entered when a path leaves it as it
-- came.
module Architecture.MutOptionBoxSpec (spec) where

import Pipeline.Common (compileErrorCode)

import Data.Text (pack)
import Test.Hspec

-- | A resource with a procedure that takes an &mut option-box, whose body is
-- given, with pool_a on pool0 and pool_b on the pool given, and a task that
-- allocates a box from pool0, hands it to the procedure and frees what comes
-- back to the pool given.
program :: String -> String -> String -> String
program body poolB freePool =
    "interface ISwap {\n" ++
    "    procedure swap(&mut self, slot : &mut Option<box u32>);\n" ++
    "};\n" ++
    "resource class Swapper provides ISwap {\n" ++
    "    pool_a : access Allocator<u32>;\n" ++
    "    pool_b : access Allocator<u32>;\n" ++
    "    count : u32;\n" ++
    "    procedure swap(&mut self, slot : &mut Option<box u32>) {\n" ++
    "        self->count = self->count + 1;\n" ++
    body ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "task class BoxTask {\n" ++
    "    timer_port : sink TimeVal triggers tick;\n" ++
    "    swapper : access ISwap;\n" ++
    "    data_pool : access Allocator<u32>;\n" ++
    "    free_pool : access Allocator<u32>;\n" ++
    "    action tick(&priv self, _t : TimeVal) {\n" ++
    "        var opt : Option<box u32>;\n" ++
    "        self->data_pool.alloc(&out opt);\n" ++
    "        self->swapper.swap(&mut opt);\n" ++
    "        match opt {\n" ++
    "            case Some(b) => { self->free_pool.free(b); }\n" ++
    "            case None => { }\n" ++
    "        }\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "resource pool0 : Pool<u32, 10>;\n" ++
    (if "pool1" `elem` [poolB, freePool] then "resource pool1 : Pool<u32, 10>;\n" else "") ++
    "resource swapper_res : Swapper = { pool_a <-> pool0, pool_b <-> " ++ poolB ++ ", count = 0 };\n" ++
    "emitter timer : PeriodicTimer = { period = {tv_sec = 10, tv_usec = 0} };\n" ++
    "#[priority(10)]\n" ++
    "task t : BoxTask = { timer_port <- timer, swapper <-> swapper_res, data_pool <-> pool0, free_pool <-> " ++ freePool ++ " };\n"

-- | Frees the box that came in to pool_a and allocates a new one from pool_b.
replace :: String
replace =
    "        match *slot {\n" ++
    "            case Some(old) => { self->pool_a.free(old); }\n" ++
    "            case None => { }\n" ++
    "        }\n" ++
    "        self->pool_b.alloc(&out *slot);\n"

-- | A resource whose procedure leaves the &mut option-box as it came, and a
-- task that allocates a box from pool0 and frees what comes back to pool0.
keeping :: String
keeping =
    "interface IKeep {\n" ++
    "    procedure keep(&mut self, slot : &mut Option<box u32>);\n" ++
    "};\n" ++
    "resource class Keeper provides IKeep {\n" ++
    "    count : u32;\n" ++
    "    procedure keep(&mut self, _slot : &mut Option<box u32>) {\n" ++
    "        self->count = self->count + 1;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "task class BoxTask {\n" ++
    "    timer_port : sink TimeVal triggers tick;\n" ++
    "    keeper : access IKeep;\n" ++
    "    data_pool : access Allocator<u32>;\n" ++
    "    action tick(&priv self, _t : TimeVal) {\n" ++
    "        var opt : Option<box u32>;\n" ++
    "        self->data_pool.alloc(&out opt);\n" ++
    "        self->keeper.keep(&mut opt);\n" ++
    "        match opt {\n" ++
    "            case Some(b) => { self->data_pool.free(b); }\n" ++
    "            case None => { }\n" ++
    "        }\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "resource pool0 : Pool<u32, 10>;\n" ++
    "resource keeper_res : Keeper = { count = 0 };\n" ++
    "emitter timer : PeriodicTimer = { period = {tv_sec = 10, tv_usec = 0} };\n" ++
    "#[priority(10)]\n" ++
    "task t : BoxTask = { timer_port <- timer, keeper <-> keeper_res, data_pool <-> pool0 };\n"

spec :: Spec
spec = describe "Architecture: &mut option-box parameters" $ do

  it "accepts a procedure that always replaces the box with one of another pool" $
    compileErrorCode (program replace "pool1" "pool1") `shouldBe` Nothing

  it "rejects freeing the replaced box to the pool of the one that came in (AE-003)" $
    compileErrorCode (program replace "pool1" "pool0") `shouldBe` Just (pack "AE-003")

  it "accepts a procedure that leaves the box as it came" $
    compileErrorCode keeping `shouldBe` Nothing

  it "accepts a box replaced on one path only by one of the same pool" $
    compileErrorCode (program ("        if self->count > 3 {\n" ++ replace ++ "        }\n") "pool0" "pool0")
      `shouldBe` Nothing

  it "rejects a box replaced on one path only by one of another pool (AE-003)" $
    compileErrorCode (program ("        if self->count > 3 {\n" ++ replace ++ "        }\n") "pool1" "pool1")
      `shouldBe` Just (pack "AE-003")
