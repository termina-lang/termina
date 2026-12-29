{-# LANGUAGE OverloadedStrings #-}

-- | The MAST model that @termina sched@ writes for an application.
module Pipeline.Positive.MastModelSpec (spec) where

import Pipeline.Common
import Golden

import Configuration.Platform (Platform(..))
import Data.Aeson (Value, object, (.=))
import qualified Data.Aeson.Key as K
import qualified Data.Text as T
import EFP.Schedulability.MAST.Platform.Model (PlatformTimes(..))
import EFP.Schedulability.MAST.Platform.Timing (TimeSource(..), platformTimes)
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

-- | A file of the timing of a platform with a value, in microseconds, for each of the names given.
timingWith :: [(String, Double)] -> Value
timingWith values = object
    [ "format" .= (1 :: Int), "platform" .= ("rtems6-zynq7000-pynqz2" :: String)
    , "values" .= object [ K.fromString name .= object [ "worst" .= (microseconds * 1.0e-6), "osal" .= ("0.8.1" :: String) ]
                         | (name, microseconds) <- values ] ]

-- | Every time that the model of a platform takes from the file of its timing.
everyTime :: [(String, Double)]
everyTime =
    [ ("tick", 3.2), ("isr-switch", 1.19), ("context-switch", 1.61), ("timer-to-task", 2.41), ("interrupt-to-task", 1.56)
    , ("lock-irq", 0.46), ("unlock-irq", 0.4), ("lock-mutex", 1.87), ("unlock-mutex", 1.35)
    , ("alloc-none", 0.49), ("free-none", 0.56), ("alloc-irq", 0.54), ("free-irq", 0.6), ("alloc-mutex", 1.74), ("free-mutex", 1.77) ]

spec :: Spec
spec = do
  describe "MAST model of an application" $ do
    it "Gives the model of two tasks with periodic timers that share a resource on the Nexys A7" $
      case runMastModels RTEMS5LEON3SFNEXYSA7 Nothing sources (times "rtems5-leon3sf-nexysa7") scenario of
        Left err -> expectationFailure (T.unpack err)
        Right models -> do
          map fst models `shouldBe` ["sit0tr_fasttr_slow__0"]
          mapM_ (goldenModel "mast_two_tasks_nexysa7" . snd) models
    it "Gives the model of the same application on the PYNQ-Z2 with the times of the file of its timing" $
      case runMastModels RTEMS6ZYNQ7000PYNQZ2 (Just (timingWith everyTime)) sources (times "rtems6-zynq7000-pynqz2") scenario of
        Left err -> expectationFailure (T.unpack err)
        Right models -> mapM_ (goldenModel "mast_two_tasks_pynqz2" . snd) models

  describe "Times of a platform from the files of its timing" $ do
    it "Takes each time from the first file that holds it, and says where each comes from" $ do
      let project = timingWith [("tick", 5.0)]
          osal = timingWith everyTime
      case platformTimes [("efp/pynq.timing.json", project), ("osal/pynq.timing.json", osal)] of
        Left err -> expectationFailure err
        Right (platform, origins) -> do
          timeTick platform `shouldBe` 5.0 * 1.0e-6
          timeContextSwitch platform `shouldBe` 1.61 * 1.0e-6
          lookup "tick" [ (sourceTime s, sourceFile s) | s <- origins ] `shouldBe` Just "efp/pynq.timing.json"
          lookup "context-switch" [ (sourceTime s, sourceFile s) | s <- origins ] `shouldBe` Just "osal/pynq.timing.json"
          map sourceOsal origins `shouldSatisfy` all (== Just "0.8.1")
    it "Names the times that no file holds" $
      either id (const "") (platformTimes [("osal/pynq.timing.json", timingWith (filter ((`notElem` ["timer-to-task", "interrupt-to-task"]) . fst) everyTime))])
        `shouldBe` "the timing of the platform does not give timer-to-task, interrupt-to-task: looked in osal/pynq.timing.json"
