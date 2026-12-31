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
    [ ("resources/store", "{ \"format\": 1, \"module\": \"resources/store\", \"" ++ plt ++ "\": { \"members\": {\
        \ \"CStore\": { \"add\": { \"path0\": { \"value\": 2.0e-6 } } } } } }")
    , ("tasks/worker", "{ \"format\": 1, \"module\": \"tasks/worker\", \"" ++ plt ++ "\": { \"members\": {\
        \ \"CWorker\": { \"work\": { \"path0\": { \"value\": 5.0e-5 } } } },\
        \ \"dispatch\": { \"CWorker\": { \"work\": { \"value\": 7.2e-7 } } } } }") ]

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

-- | A resource, a handler that a timer triggers and that sends a message to a task, and a task that an interrupt
-- triggers; each task calls the procedure of a resource.
eventsModule :: String
eventsModule =
    "interface IJournal {\n" ++
    "    procedure note(&mut self, v : u32);\n" ++
    "};\n" ++
    "\n" ++
    "resource class CJournal provides IJournal {\n" ++
    "    total : u32;\n" ++
    "\n" ++
    "    procedure note(&mut self, v : u32) {\n" ++
    "        self->total = self->total + v;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "\n" ++
    "handler class CTicker {\n" ++
    "    timer : sink TimeVal triggers on_timer;\n" ++
    "    ticks : out u32;\n" ++
    "\n" ++
    "    action on_timer(&priv self, _now : TimeVal) {\n" ++
    "        self->ticks.send(1 : u32);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "\n" ++
    "task class CCounter {\n" ++
    "    ticks : in u32 triggers count;\n" ++
    "    journal : access IJournal;\n" ++
    "    sys : access SystemAPI;\n" ++
    "\n" ++
    "    action count(&priv self, n : u32) {\n" ++
    "        var now : TimeVal;\n" ++
    "        self->sys.clock_get_uptime(&out now);\n" ++
    "        self->journal.note(n + now.tv_sec);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "\n" ++
    "task class CChain {\n" ++
    "    timer : sink TimeVal triggers first;\n" ++
    "    again_out : out u32;\n" ++
    "    again_in : in u32 triggers third;\n" ++
    "    total : u32;\n" ++
    "\n" ++
    "    action first(&priv self, now : TimeVal) {\n" ++
    "        continue self->second(now.tv_sec);\n" ++
    "    }\n" ++
    "\n" ++
    "    action second(&priv self, n : u32) {\n" ++
    "        self->again_out.send(n);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "\n" ++
    "    action third(&priv self, n : u32) {\n" ++
    "        self->total = self->total + n;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n" ++
    "\n" ++
    "task class CReceiver {\n" ++
    "    irq : sink u32 triggers on_irq;\n" ++
    "    journal : access IJournal;\n" ++
    "    pool : access Allocator<u32>;\n" ++
    "\n" ++
    "    action on_irq(&priv self, _vector : u32) {\n" ++
    "        var slot : Option<box u32>;\n" ++
    "        for i : usize in 0 : usize .. 4 : usize {\n" ++
    "            self->journal.note(i as u32);\n" ++
    "        }\n" ++
    "        self->pool.alloc(&out slot);\n" ++
    "        match slot {\n" ++
    "            case Some(b) => {\n" ++
    "                self->pool.free(b);\n" ++
    "            }\n" ++
    "            case None => {\n" ++
    "            }\n" ++
    "        }\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};"

-- | The application of the events, with the interrupt of the platform that triggers the task; each resource has a
-- single user.
eventsApp :: String -> String
eventsApp interrupt =
    "import demo.events;\n" ++
    "\n" ++
    "emitter beat : PeriodicTimer = {\n" ++
    "    period = {tv_sec = 0 : u32, tv_usec = 100000 : u32} : TimeVal\n" ++
    "} : PeriodicTimer;\n" ++
    "\n" ++
    "channel ticks_channel : MsgQueue<u32, 4>;\n" ++
    "\n" ++
    "resource ticks_journal : CJournal = { total = 0 : u32 };\n" ++
    "\n" ++
    "resource irq_journal : CJournal = { total = 0 : u32 };\n" ++
    "\n" ++
    "resource irq_pool : Pool<u32, 4>;\n" ++
    "\n" ++
    "emitter chain_timer : PeriodicTimer = {\n" ++
    "    period = {tv_sec = 0 : u32, tv_usec = 200000 : u32} : TimeVal\n" ++
    "} : PeriodicTimer;\n" ++
    "\n" ++
    "channel again_channel : MsgQueue<u32, 2>;\n" ++
    "\n" ++
    "#[priority(15)]\n" ++
    "task chain : CChain = { timer <- chain_timer, again_out -> again_channel, again_in <- again_channel, total = 0 : u32 };\n" ++
    "\n" ++
    "handler ticker : CTicker = { timer <- beat, ticks -> ticks_channel };\n" ++
    "\n" ++
    "#[priority(10)]\n" ++
    "task counter : CCounter = { ticks <- ticks_channel, journal <-> ticks_journal, sys <-> system_entry };\n" ++
    "\n" ++
    "#[priority(5)]\n" ++
    "task receiver : CReceiver = { irq <- " ++ interrupt ++ ", journal <-> irq_journal, pool <-> irq_pool };"

-- | The times of the paths of the events on a platform, with the dispatches given.
eventsTimes :: String -> String -> [(String, String)]
eventsTimes plt dispatches =
    [ ("demo/events", "{ \"format\": 1, \"module\": \"demo/events\", \"" ++ plt ++ "\": { \"members\": {\
        \ \"CJournal\": { \"note\": { \"path0\": { \"value\": 1.0e-6 } } },\
        \ \"CTicker\": { \"on_timer\": { \"path0\": { \"value\": 3.0e-6 } } },\
        \ \"CCounter\": { \"count\": { \"path0\": { \"value\": 2.0e-5 } } },\
        \ \"CReceiver\": { \"on_irq\": { \"path0\": { \"value\": 2.0e-5 } } },\
        \ \"CChain\": { \"first\": { \"path0\": { \"value\": 4.0e-6 } }, \"second\": { \"path0\": { \"value\": 5.0e-6 } },\
        \ \"third\": { \"path0\": { \"value\": 6.0e-6 } } } },\
        \ \"dispatch\": {" ++ dispatches ++ " } } }") ]

-- | The dispatches of the actions of the events that a port triggers: the action second of the chain has none.
eventsDispatches :: String
eventsDispatches =
    " \"CCounter\": { \"count\": { \"value\": 7.0e-7 } }, \"CReceiver\": { \"on_irq\": { \"value\": 8.0e-7 } },\
    \ \"CChain\": { \"first\": { \"value\": 6.0e-7 }, \"third\": { \"value\": 6.5e-7 } }"

-- | A timer that triggers a handler, whose message triggers a task, and bursts of an interrupt that triggers a task.
eventsScenario :: String -> String
eventsScenario interrupt =
    "transaction tr_beat = step0#ticker.on_timer::path0 -> step1#counter.count::path0 -> step2#end;\n" ++
    "transaction tr_irq = step3#receiver.on_irq::path0 -> step4#end;\n" ++
    "transaction tr_chain = step5#chain.first::path0 -> step6#chain.second::path0\n" ++
    "    -> step7#chain.third::path0 -> step8#end;\n" ++
    "\n" ++
    "rts sit0 = {\n" ++
    "    periodic ev_chain = {\n" ++
    "        emitter = chain_timer,\n" ++
    "        transaction = tr_chain,\n" ++
    "        deadlines = { step8 = 0.2 }\n" ++
    "    },\n" ++
    "    periodic ev_beat = {\n" ++
    "        emitter = beat,\n" ++
    "        transaction = tr_beat,\n" ++
    "        deadlines = { step2 = 0.1 }\n" ++
    "    },\n" ++
    "    bursty ev_irq = {\n" ++
    "        emitter = " ++ interrupt ++ ",\n" ++
    "        arrivals = 2,\n" ++
    "        interval = 0.5,\n" ++
    "        transaction = tr_irq,\n" ++
    "        deadlines = { step4 = 0.01 }\n" ++
    "    }\n" ++
    "};"

-- | A file of the timing of a platform with a value, in microseconds, for each of the names given.
timingWith :: [(String, Double)] -> Value
timingWith values = object
    [ "format" .= (1 :: Int), "platform" .= ("rtems6-zynq7000-pynqz2" :: String)
    , "values" .= object [ K.fromString name .= object [ "worst" .= (microseconds * 1.0e-6), "osal" .= ("0.8.1" :: String) ]
                         | (name, microseconds) <- values ] ]

-- | A file of the timing of a platform with a value written by hand, in seconds, for each of the names given.
estimatedWith :: [(String, Double)] -> Value
estimatedWith values = object
    [ "format" .= (1 :: Int), "platform" .= ("rtems5-leon3sf-nexysa7" :: String)
    , "values" .= object [ K.fromString name .= object [ "worst" .= seconds, "origin" .= ("manual" :: String) ]
                         | (name, seconds) <- values ] ]

-- | The times of the Nexys A7, which are estimates.
nexysTimes :: [(String, Double)]
nexysTimes =
    [ ("tick", 1.0e-5), ("isr-switch", 1.0e-5), ("context-switch", 1.0e-5), ("timer-to-task", 1.0e-5), ("interrupt-to-task", 1.0e-5)
    , ("lock-none", 1.0e-5), ("unlock-none", 1.0e-5), ("lock-irq", 1.0e-5), ("unlock-irq", 1.0e-5)
    , ("lock-mutex", 2.0e-5), ("unlock-mutex", 2.0e-5), ("alloc-none", 1.0e-4), ("free-none", 1.0e-4)
    , ("alloc-irq", 1.2e-4), ("free-irq", 1.2e-4), ("alloc-mutex", 1.2e-4), ("free-mutex", 1.2e-4)
    , ("syscall-clock_get_uptime", 5.0e-5), ("event-reception", 1.0e-5) ]

-- | Every time that the model of a platform takes from the file of its timing.
everyTime :: [(String, Double)]
everyTime =
    [ ("tick", 3.2), ("isr-switch", 1.19), ("context-switch", 1.61), ("timer-to-task", 2.41), ("interrupt-to-task", 1.56)
    , ("lock-none", 0.37), ("unlock-none", 0.41), ("lock-irq", 0.46), ("unlock-irq", 0.4), ("lock-mutex", 1.87), ("unlock-mutex", 1.35)
    , ("alloc-none", 0.49), ("free-none", 0.56), ("alloc-irq", 0.54), ("free-irq", 0.6), ("alloc-mutex", 1.74), ("free-mutex", 1.77)
    , ("syscall-clock_get_uptime", 0.3), ("event-reception", 0.66) ]

spec :: Spec
spec = do
  describe "MAST model of an application" $ do
    it "Gives the model of two tasks with periodic timers that share a resource on the Nexys A7" $
      case runMastModels RTEMS5LEON3SFNEXYSA7 (estimatedWith nexysTimes) sources (times "rtems5-leon3sf-nexysa7") scenario of
        Left err -> expectationFailure (T.unpack err)
        Right models -> do
          map fst models `shouldBe` ["sit0tr_fasttr_slow__0"]
          mapM_ (goldenModel "mast_two_tasks_nexysa7" . snd) models
    it "Gives the model of the same application on the PYNQ-Z2 with the times of the file of its timing" $
      case runMastModels RTEMS6ZYNQ7000PYNQZ2 (timingWith everyTime) sources (times "rtems6-zynq7000-pynqz2") scenario of
        Left err -> expectationFailure (T.unpack err)
        Right models -> mapM_ (goldenModel "mast_two_tasks_pynqz2" . snd) models
    it "Gives the model of a timer with a handler and of an interrupt with a task on the Nexys A7" $
      case runMastModels RTEMS5LEON3SFNEXYSA7 (estimatedWith nexysTimes) [("demo/events", eventsModule), ("app", eventsApp "irq_2")]
             (eventsTimes "rtems5-leon3sf-nexysa7" eventsDispatches) (eventsScenario "irq_2") of
        Left err -> expectationFailure (T.unpack err)
        Right models -> mapM_ (goldenModel "mast_events_nexysa7" . snd) models
    it "Gives the model of a timer with a handler and of an interrupt with a task on the PYNQ-Z2" $
      case runMastModels RTEMS6ZYNQ7000PYNQZ2 (timingWith everyTime) [("demo/events", eventsModule), ("app", eventsApp "uart_0_irq")]
             (eventsTimes "rtems6-zynq7000-pynqz2" eventsDispatches) (eventsScenario "uart_0_irq") of
        Left err -> expectationFailure (T.unpack err)
        Right models -> mapM_ (goldenModel "mast_events_pynqz2" . snd) models
    it "Stops when the dispatch of an action that a port triggers has no time" $
      either T.unpack (const "") (runMastModels RTEMS6ZYNQ7000PYNQZ2 (timingWith everyTime)
          [("demo/events", eventsModule), ("app", eventsApp "uart_0_irq")]
          (eventsTimes "rtems6-zynq7000-pynqz2" " \"CCounter\": { \"count\": { \"value\": 7.0e-7 } }") (eventsScenario "uart_0_irq"))
        `shouldBe` "MSTE-004: no time of the dispatch found"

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
          map sourceMeasured origins `shouldSatisfy` and
    it "Tells the times written by hand from those measured" $
      fmap (map sourceMeasured . snd) (platformTimes [("osal/nexys.timing.json", estimatedWith nexysTimes)])
        `shouldBe` Right (replicate (length nexysTimes) False)
    it "Names the times that no file holds" $
      either id (const "") (platformTimes [("osal/pynq.timing.json", timingWith (filter ((`notElem` ["timer-to-task", "interrupt-to-task"]) . fst) everyTime))])
        `shouldBe` "the timing of the platform does not give timer-to-task, interrupt-to-task: looked in osal/pynq.timing.json"
