-- | A task class with two ports that trigger the same action.
module Pipeline.Positive.SharedActionSpec (spec) where

import Pipeline.Common
import Golden

import Test.Hspec

-- | Two timers trigger the same action of a task.
sharedAction :: String
sharedAction =
    "task class CTwo {\n" ++
    "    first : sink TimeVal triggers tick;\n" ++
    "    second : sink TimeVal triggers tick;\n" ++
    "    count : u32;\n" ++
    "\n" ++
    "    action tick(&priv self, _now : TimeVal) {\n" ++
    "        self->count = (self->count + 1 : u32) % 1000 : u32;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "\n" ++
    "emitter fast : PeriodicTimer = { period = {tv_sec = 0 : u32, tv_usec = 50000 : u32} : TimeVal } : PeriodicTimer;\n" ++
    "emitter slow : PeriodicTimer = { period = {tv_sec = 0 : u32, tv_usec = 100000 : u32} : TimeVal } : PeriodicTimer;\n" ++
    "\n" ++
    "#[priority(10)]\n" ++
    "task two : CTwo = { first <- fast, second <- slow, count = 0 : u32 };"

spec :: Spec
spec = do
  describe "Full pipeline: two ports that trigger the same action" $ do
    it "Declares the datum of the action once in the loop of the task" $
      goldenC "shared_action" (buildAndRenderModule "test" [("test", sharedAction)])
