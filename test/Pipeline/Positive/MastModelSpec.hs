{-# LANGUAGE OverloadedStrings #-}

-- | The MAST model that @termina sched@ writes for an application.
module Pipeline.Positive.MastModelSpec (spec) where

import Pipeline.Common
import Golden

import Configuration.Platform (Platform(..))
import qualified Data.Text as T
import Test.Hspec

-- | A resource that two tasks share.
storeModule :: String
storeModule =
    "interface IStore {\n" ++
    "    procedure add(&mut self, v : u32);\n" ++
    "};\n" ++
    "\n" ++
    "resource class CStore provides IStore {\n" ++
    "    total : u32;\n" ++
    "\n" ++
    "    procedure add(&mut self, v : u32) {\n" ++
    "        self->total = self->total + v;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};"

-- | A task class whose action, triggered by a timer, calls the procedure of the resource.
workerModule :: String
workerModule =
    "import resources.store;\n" ++
    "\n" ++
    "task class CWorker {\n" ++
    "    timer : sink TimeVal triggers work;\n" ++
    "    counter : access IStore;\n" ++
    "\n" ++
    "    action work(&priv self, _now : TimeVal) {\n" ++
    "        self->counter.add(1 : u32);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};"

-- | Two tasks of different priority, each with its periodic timer, and the resource they share.
appModule :: String
appModule =
    "import resources.store;\n" ++
    "import tasks.worker;\n" ++
    "\n" ++
    "emitter fast : PeriodicTimer = {\n" ++
    "    period = {tv_sec = 0 : u32, tv_usec = 50000 : u32} : TimeVal\n" ++
    "} : PeriodicTimer;\n" ++
    "\n" ++
    "emitter slow : PeriodicTimer = {\n" ++
    "    period = {tv_sec = 0 : u32, tv_usec = 100000 : u32} : TimeVal\n" ++
    "} : PeriodicTimer;\n" ++
    "\n" ++
    "resource store : CStore = { total = 0 : u32 };\n" ++
    "\n" ++
    "#[priority(10)]\n" ++
    "task worker : CWorker = { timer <- fast, counter <-> store };\n" ++
    "\n" ++
    "#[priority(20)]\n" ++
    "task monitor : CWorker = { timer <- slow, counter <-> store };"

sources :: [(String, String)]
sources = [("resources/store", storeModule), ("tasks/worker", workerModule), ("app", appModule)]

-- | The times of the paths of the two modules on a platform.
times :: String -> [(String, String)]
times plt =
    [ ("resources/store", "{ \"format\": 1, \"module\": \"resources/store\", \"" ++ plt ++ "\": { \"CStore\": { \"add\": {\
        \ \"path0\": { \"value\": 2.0e-6 } } } } }")
    , ("tasks/worker", "{ \"format\": 1, \"module\": \"tasks/worker\", \"" ++ plt ++ "\": { \"CWorker\": { \"work\": {\
        \ \"path0\": { \"value\": 5.0e-5 } } } } }") ]

scenario :: String
scenario =
    "transaction tr_fast = step0#worker.work::path0 -> step1#end;\n" ++
    "transaction tr_slow = step2#monitor.work::path0 -> step3#end;\n" ++
    "\n" ++
    "rts sit0 = {\n" ++
    "    periodic ev_fast = {\n" ++
    "        emitter = fast,\n" ++
    "        transaction = tr_fast,\n" ++
    "        deadlines = { step1 = 0.05 }\n" ++
    "    },\n" ++
    "    periodic ev_slow = {\n" ++
    "        emitter = slow,\n" ++
    "        transaction = tr_slow,\n" ++
    "        deadlines = { step3 = 0.1 }\n" ++
    "    }\n" ++
    "};"

spec :: Spec
spec = do
  describe "MAST model of an application" $ do
    it "Gives the model of two tasks with periodic timers that share a resource on the Nexys A7" $
      case runMastModels RTEMS5LEON3SFNEXYSA7 sources (times "rtems5-leon3sf-nexysa7") scenario of
        Left err -> expectationFailure (T.unpack err)
        Right models -> do
          map fst models `shouldBe` ["sit0tr_fasttr_slow__0"]
          mapM_ (goldenModel "mast_two_tasks_nexysa7" . snd) models
