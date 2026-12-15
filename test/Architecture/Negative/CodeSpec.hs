-- | Architecture (application wiring) negative tests, *code* flavour. The
-- reusable source fragments are exported for 'Architecture.Negative.DetailSpec'
-- and 'Architecture.Positive.WiringSpec'.
module Architecture.Negative.CodeSpec
  ( spec
  , timerTaskClass, periodicEmitter
  , monitorClass, monitorTestClass, monitorTest
  , executorClass, executorTestClass, executorWiring, scenarioClass
  ) where

import Pipeline.Common (compileErrorCode, compileTestErrorCode, compileProjectErrorCode, compileTestProjectErrorCode)

import Test.Hspec
import Data.Text (pack)

-- A minimal valid task class triggered by a periodic timer. Reused, with
-- different wiring, to violate one architecture rule at a time.
timerTaskClass :: String
timerTaskClass =
    "task class TimerTask {\n" ++
    "    ticks : u32;\n" ++
    "    timer_port : sink TimeVal triggers timeout;\n" ++
    "    action timeout(&priv self, _t : TimeVal) {\n" ++
    "        self->ticks = self->ticks + 1 : u32;\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- | A task class that sends on its out port each message it receives, and,
-- when it starts, a first one on each timeout.
relayClass :: String -> Bool -> String
relayClass name starts =
    "task class " ++ name ++ " {\n" ++
    (if starts then "    start_port : sink TimeVal triggers start;\n" else "") ++
    "    msg_in : in u32 triggers on_msg;\n" ++
    "    msg_out : out u32;\n" ++
    (if starts then
        "    action start(&priv self, _t : TimeVal) {\n" ++
        "        self->msg_out.send(0 : u32);\n" ++
        "        return;\n" ++
        "    }\n" else "") ++
    "    action on_msg(&priv self, v : u32) {\n" ++
    "        self->msg_out.send(v);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- | A task class with two in ports, which keeps what it receives and, when it
-- forwards, sends it on its out port
twoInputsClass :: Bool -> String
twoInputsClass forwards =
    "task class TwoInputs {\n" ++
    "    last : u32;\n" ++
    "    in_a : in u32 triggers on_a;\n" ++
    "    in_b : in u32 triggers on_b;\n" ++
    (if forwards then "    msg_out : out u32;\n" else "") ++
    "    action on_a(&priv self, v : u32) {\n" ++
    "        self->last = self->last + v;\n" ++
    (if forwards then "        self->msg_out.send(v);\n" else "") ++
    "        return;\n" ++
    "    }\n" ++
    "    action on_b(&priv self, v : u32) {\n" ++
    "        self->last = self->last + v;\n" ++
    (if forwards then "        self->msg_out.send(v);\n" else "") ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

periodicEmitter :: String -> Integer -> String
periodicEmitter name secs =
    "emitter " ++ name ++ " : PeriodicTimer = { period = {tv_sec = " ++
    show secs ++ ", tv_usec = 0} };\n"

spec :: Spec
spec = do
  describe "Architecture: application wiring errors" $ do

    it "AE-004: emitter not connected to any sink" $ do
      -- Two emitters declared, only one wired; the other is disconnected.
      let src = timerTaskClass
             ++ periodicEmitter "timer" 1
             ++ periodicEmitter "spare" 2
             ++ "#[priority(10)]\n"
             ++ "task t : TimerTask = { ticks = 0, timer_port <- timer };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-004")

    it "AE-007: resource instance used by nobody" $ do
      let src =
            "interface IFoo {\n" ++
            "    procedure get(&mut self, result : &mut u32);\n" ++
            "};\n" ++
            "resource class FooRes provides IFoo {\n" ++
            "    value : u32;\n" ++
            "    procedure get(&mut self, result : &mut u32) {\n" ++
            "        *result = self->value;\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            timerTaskClass
            ++ periodicEmitter "timer" 1
            ++ "#[priority(10)]\n"
            ++ "task t : TimerTask = { ticks = 0, timer_port <- timer };\n"
            ++ "resource foo : FooRes = { value = 0 };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-007")

    it "AE-008: pool used by nobody" $ do
      let src = timerTaskClass
             ++ periodicEmitter "timer" 1
             ++ "#[priority(10)]\n"
             ++ "task t : TimerTask = { ticks = 0, timer_port <- timer };\n"
             ++ "resource mypool : Pool<u32, 4>;\n"
      compileErrorCode src `shouldBe` Just (pack "AE-008")

    it "AE-006: channel with a source but no target" $ do
      -- The task feeds a channel through an out port, but nothing consumes it.
      let src =
            "task class ProducerTask {\n" ++
            "    timer_port : sink TimeVal triggers timeout;\n" ++
            "    out_port : out u32;\n" ++
            "    action timeout(&priv self, _t : TimeVal) {\n" ++
            "        self->out_port.send(0 : u32);\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            periodicEmitter "timer" 1
            ++ "channel chan : MsgQueue<u32, 10>;\n"
            ++ "#[priority(10)]\n"
            ++ "task t : ProducerTask = { timer_port <- timer, out_port -> chan };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-006")

    it "AE-005: channel with a target but no source" $ do
      -- The task consumes a channel through an in port, but nothing feeds it.
      let src =
            "task class ConsumerTask {\n" ++
            "    last : u32;\n" ++
            "    in_port : in u32 triggers handle;\n" ++
            "    action handle(&priv self, msg : u32) {\n" ++
            "        self->last = self->last + msg;\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "channel chan : MsgQueue<u32, 10>;\n"
            ++ "#[priority(10)]\n"
            ++ "task t : ConsumerTask = { last = 0, in_port <- chan };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-005")

    it "AE-001: same emitter connected to two sinks" $ do
      let src = timerTaskClass
             ++ periodicEmitter "timer" 1
             ++ "#[priority(10)]\n"
             ++ "task t1 : TimerTask = { ticks = 0, timer_port <- timer };\n"
             ++ "#[priority(11)]\n"
             ++ "task t2 : TimerTask = { ticks = 0, timer_port <- timer };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-001")

    it "AE-010: reboot in the action that attends system_except" $ do
      let src =
            "handler class FaultHandler {\n" ++
            "    faults : u32;\n" ++
            "    except_port : sink Exception triggers on_fault;\n" ++
            "    action on_fault(&priv self, _ex : Exception) {\n" ++
            "        self->faults = self->faults + 1 : u32;\n" ++
            "        reboot;\n" ++
            "    }\n" ++
            "};\n" ++
            "handler fault_handler : FaultHandler = { faults = 0, except_port <- system_except };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-010")

    it "AE-010: noreturn call in the action that attends system_except" $ do
      let src =
            "extern noreturn function jump_to_safe_image();\n" ++
            "handler class FaultHandler {\n" ++
            "    faults : u32;\n" ++
            "    except_port : sink Exception triggers on_fault;\n" ++
            "    action on_fault(&priv self, _ex : Exception) {\n" ++
            "        self->faults = self->faults + 1 : u32;\n" ++
            "        jump_to_safe_image();\n" ++
            "    }\n" ++
            "};\n" ++
            "handler fault_handler : FaultHandler = { faults = 0, except_port <- system_except };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-010")

    it "AE-011: send in the action that attends system_except" $ do
      let src =
            "handler class FaultHandler {\n" ++
            "    faults : u32;\n" ++
            "    except_port : sink Exception triggers on_fault;\n" ++
            "    report_port : out u32;\n" ++
            "    action on_fault(&priv self, _ex : Exception) {\n" ++
            "        self->faults = self->faults + 1 : u32;\n" ++
            "        self->report_port.send(self->faults);\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "task class FdirTask {\n" ++
            "    last : u32;\n" ++
            "    reports : in u32 triggers on_report;\n" ++
            "    action on_report(&priv self, code : u32) {\n" ++
            "        self->last = self->last + code;\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "channel report_chan : MsgQueue<u32, 4>;\n" ++
            "handler fault_handler : FaultHandler = { faults = 0, except_port <- system_except, report_port -> report_chan };\n" ++
            "#[priority(10)]\n" ++
            "task fdir : FdirTask = { last = 0, reports <- report_chan };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-011")

    it "accepts a system_except action that neither reboots nor hands over" $ do
      let src =
            "handler class FaultHandler {\n" ++
            "    faults : u32;\n" ++
            "    except_port : sink Exception triggers on_fault;\n" ++
            "    action on_fault(&priv self, _ex : Exception) {\n" ++
            "        self->faults = self->faults + 1 : u32;\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "handler fault_handler : FaultHandler = { faults = 0, except_port <- system_except };\n"
      compileErrorCode src `shouldBe` Nothing

    it "AE-015: two tasks that keep sending messages to each other" $ do
      let src = relayClass "Starter" True
             ++ relayClass "Relay" False
             ++ periodicEmitter "timer" 1
             ++ "channel to_relay : MsgQueue<u32, 1>;\n"
             ++ "channel to_starter : MsgQueue<u32, 1>;\n"
             ++ "#[priority(10)]\n"
             ++ "task starter : Starter = { start_port <- timer, msg_in <- to_starter, msg_out -> to_relay };\n"
             ++ "#[priority(11)]\n"
             ++ "task relay : Relay = { msg_in <- to_relay, msg_out -> to_starter };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-015")

    it "AE-016: message queue connected to the out ports of two tasks" $ do
      let src = relayClass "Starter" True
             ++ "task class SinkTask {\n"
             ++ "    last : u32;\n"
             ++ "    msg_in : in u32 triggers on_msg;\n"
             ++ "    action on_msg(&priv self, v : u32) {\n"
             ++ "        self->last = self->last + v;\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ periodicEmitter "timer_a" 1
             ++ periodicEmitter "timer_b" 2
             ++ "channel unused_a : MsgQueue<u32, 1>;\n"
             ++ "channel unused_b : MsgQueue<u32, 1>;\n"
             ++ "channel shared : MsgQueue<u32, 4>;\n"
             ++ "#[priority(10)]\n"
             ++ "task a : Starter = { start_port <- timer_a, msg_in <- unused_a, msg_out -> shared };\n"
             ++ "#[priority(11)]\n"
             ++ "task b : Starter = { start_port <- timer_b, msg_in <- unused_b, msg_out -> shared };\n"
             ++ "#[priority(12)]\n"
             ++ "task s : SinkTask = { last = 0, msg_in <- shared };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-016")

    it "AE-015: a task that sends messages to itself" $ do
      let src = relayClass "Starter" True
             ++ periodicEmitter "timer" 1
             ++ "channel loop_chan : MsgQueue<u32, 1>;\n"
             ++ "#[priority(10)]\n"
             ++ "task starter : Starter = { start_port <- timer, msg_in <- loop_chan, msg_out -> loop_chan };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-015")

    it "accepts a response that reaches a task through two paths" $ do
      -- The starter sends to two relays, and both send to the same sink task,
      -- each through a channel of its own: the sink task runs twice, but the
      -- response ends.
      let src = "task class FanOut {\n"
             ++ "    start_port : sink TimeVal triggers start;\n"
             ++ "    out_a : out u32;\n"
             ++ "    out_b : out u32;\n"
             ++ "    action start(&priv self, _t : TimeVal) {\n"
             ++ "        self->out_a.send(1 : u32);\n"
             ++ "        self->out_b.send(2 : u32);\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ relayClass "Relay" False
             ++ twoInputsClass False
             ++ periodicEmitter "timer" 1
             ++ "channel to_a : MsgQueue<u32, 1>;\n"
             ++ "channel to_b : MsgQueue<u32, 1>;\n"
             ++ "channel from_a : MsgQueue<u32, 1>;\n"
             ++ "channel from_b : MsgQueue<u32, 1>;\n"
             ++ "#[priority(10)]\n"
             ++ "task fan_out : FanOut = { start_port <- timer, out_a -> to_a, out_b -> to_b };\n"
             ++ "#[priority(11)]\n"
             ++ "task relay_a : Relay = { msg_in <- to_a, msg_out -> from_a };\n"
             ++ "#[priority(12)]\n"
             ++ "task relay_b : Relay = { msg_in <- to_b, msg_out -> from_b };\n"
             ++ "#[priority(13)]\n"
             ++ "task collector : TwoInputs = { last = 0, in_a <- from_a, in_b <- from_b };\n"
      compileErrorCode src `shouldBe` Nothing

    it "AE-009: two tasks with the same priority" $ do
      let src = timerTaskClass
             ++ periodicEmitter "timer1" 1
             ++ periodicEmitter "timer2" 2
             ++ "#[priority(10)]\n"
             ++ "task t1 : TimerTask = { ticks = 0, timer_port <- timer1 };\n"
             ++ "#[priority(10)]\n"
             ++ "task t2 : TimerTask = { ticks = 0, timer_port <- timer2 };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-009")

    it "AE-002: same channel connected to two in ports" $ do
      let src =
            "task class ConsumerTask {\n" ++
            "    last : u32;\n" ++
            "    in_port : in u32 triggers handle;\n" ++
            "    action handle(&priv self, msg : u32) {\n" ++
            "        self->last = self->last + msg;\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "channel chan : MsgQueue<u32, 10>;\n"
            ++ "#[priority(10)]\n"
            ++ "task t1 : ConsumerTask = { last = 0, in_port <- chan };\n"
            ++ "#[priority(11)]\n"
            ++ "task t2 : ConsumerTask = { last = 0, in_port <- chan };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-002")

    it "AE-003: mismatched box source" $ do
      -- A box is allocated from pool0 but freed through pool1, so the source the
      -- box is returned to does not match the one it came from.
      let src =
            "task class BoxTask {\n" ++
            "    data_pool0 : access Allocator<u32>;\n" ++
            "    data_pool1 : access Allocator<u32>;\n" ++
            "    timer_port : sink TimeVal triggers tick;\n" ++
            "    action tick(&priv self, _t : TimeVal) {\n" ++
            "        var alloc_data : Option<box u32>;\n" ++
            "        self->data_pool0.alloc(&out alloc_data);\n" ++
            "        match alloc_data {\n" ++
            "            case Some(data) => {\n" ++
            "                self->data_pool1.free(data);\n" ++
            "            }\n" ++
            "            case None => {\n" ++
            "            }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pool0 : Pool<u32, 10>;\n" ++
            "resource pool1 : Pool<u32, 10>;\n" ++
            periodicEmitter "timer" 10
            ++ "#[priority(10)]\n"
            ++ "task t : BoxTask = { timer_port <- timer, data_pool0 <-> pool0, data_pool1 <-> pool1 };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-003")

    it "AE-003: mismatched box source through a deque" $ do
      -- A box allocated from pool0 is parked in a deque by one action and
      -- freed through pool1 by the other one.
      let src =
            "task class BoxTask {\n" ++
            "    data_pool0 : access Allocator<u32>;\n" ++
            "    data_pool1 : access Allocator<u32>;\n" ++
            "    pending : access DequeAccess<u32>;\n" ++
            "    timer_port : sink TimeVal triggers park;\n" ++
            "    drain_port : sink TimeVal triggers drain;\n" ++
            "    action park(&priv self, _t : TimeVal) {\n" ++
            "        var old : Option<box u32>;\n" ++
            "        self->pending.take(&out old);\n" ++
            "        match old {\n" ++
            "            case Some(o) => { self->data_pool0.free(o); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        var alloc_data : Option<box u32>;\n" ++
            "        self->data_pool0.alloc(&out alloc_data);\n" ++
            "        match alloc_data {\n" ++
            "            case Some(data) => { self->pending.put(data); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        var other_data : Option<box u32>;\n" ++
            "        self->data_pool1.alloc(&out other_data);\n" ++
            "        match other_data {\n" ++
            "            case Some(d) => { self->data_pool1.free(d); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "    action drain(&priv self, _t : TimeVal) {\n" ++
            "        var old : Option<box u32>;\n" ++
            "        self->pending.take(&out old);\n" ++
            "        match old {\n" ++
            "            case Some(o) => { self->data_pool1.free(o); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pool0 : Pool<u32, 10>;\n" ++
            "resource pool1 : Pool<u32, 10>;\n" ++
            "resource pending_deque : Deque<u32, 1>;\n" ++
            periodicEmitter "timer" 10 ++
            periodicEmitter "timer2" 20
            ++ "#[priority(10)]\n"
            ++ "task t : BoxTask = { timer_port <- timer, drain_port <- timer2, data_pool0 <-> pool0, data_pool1 <-> pool1, pending <-> pending_deque };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-003")

    it "AE-012: deque not connected to any access port" $ do
      let src = timerTaskClass ++ periodicEmitter "timer" 1
            ++ "resource orphan : Deque<u32, 1>;\n"
            ++ "#[priority(10)]\n"
            ++ "task t : TimerTask = { ticks = 0, timer_port <- timer };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-012")

    it "AE-014: deque that only gets back the boxes taken from it" $ do
      let src =
            "task class DequeTask {\n" ++
            "    timer_port : sink TimeVal triggers tick;\n" ++
            "    pending : access DequeAccess<u32>;\n" ++
            "    action tick(&priv self, _t : TimeVal) {\n" ++
            "        var old : Option<box u32>;\n" ++
            "        self->pending.take(&out old);\n" ++
            "        match old {\n" ++
            "            case Some(o) => { self->pending.put(o); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pending_deque : Deque<u32, 1>;\n" ++
            periodicEmitter "timer" 10
            ++ "#[priority(10)]\n"
            ++ "task t : DequeTask = { timer_port <- timer, pending <-> pending_deque };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-014")

    it "AE-013: deque connected to the access ports of two tasks" $ do
      let src =
            "task class DequeTask {\n" ++
            "    timer_port : sink TimeVal triggers tick;\n" ++
            "    pool : access Allocator<u32>;\n" ++
            "    pending : access DequeAccess<u32>;\n" ++
            "    action tick(&priv self, _t : TimeVal) {\n" ++
            "        var old : Option<box u32>;\n" ++
            "        self->pending.take(&out old);\n" ++
            "        match old {\n" ++
            "            case Some(o) => { self->pool.free(o); }\n" ++
            "            case None => {\n" ++
            "                var fresh : Option<box u32>;\n" ++
            "                self->pool.alloc(&out fresh);\n" ++
            "                match fresh {\n" ++
            "                    case Some(f) => { self->pending.put(f); }\n" ++
            "                    case None => { }\n" ++
            "                }\n" ++
            "            }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pool0 : Pool<u32, 4>;\n" ++
            "resource shared_deque : Deque<u32, 1>;\n" ++
            periodicEmitter "timer" 10 ++
            periodicEmitter "timer2" 20
            ++ "#[priority(10)]\n"
            ++ "task t1 : DequeTask = { timer_port <- timer, pool <-> pool0, pending <-> shared_deque };\n"
            ++ "#[priority(11)]\n"
            ++ "task t2 : DequeTask = { timer_port <- timer2, pool <-> pool0, pending <-> shared_deque };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-013")

    it "AE-003: mismatched box source inside a for loop" $ do
      -- The same mismatch, with the box allocated and freed in the body of a loop.
      let src =
            "task class BoxTask {\n" ++
            "    data_pool0 : access Allocator<u32>;\n" ++
            "    data_pool1 : access Allocator<u32>;\n" ++
            "    timer_port : sink TimeVal triggers tick;\n" ++
            "    action tick(&priv self, _t : TimeVal) {\n" ++
            "        for i : usize in 0 : usize .. 3 : usize {\n" ++
            "            var alloc_data : Option<box u32>;\n" ++
            "            self->data_pool0.alloc(&out alloc_data);\n" ++
            "            match alloc_data {\n" ++
            "                case Some(data) => {\n" ++
            "                    self->data_pool1.free(data);\n" ++
            "                }\n" ++
            "                case None => {\n" ++
            "                }\n" ++
            "            }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pool0 : Pool<u32, 10>;\n" ++
            "resource pool1 : Pool<u32, 10>;\n" ++
            periodicEmitter "timer" 10
            ++ "#[priority(10)]\n"
            ++ "task t : BoxTask = { timer_port <- timer, data_pool0 <-> pool0, data_pool1 <-> pool1 };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-003")

    it "AE-003: mismatched box source through an option-box parameter" $ do
      -- The procedure of Source fills the option-box with a box from pool0,
      -- through Inner, on one branch, and with a box from pool1 on the other.
      -- The task frees every box it gets back to pool0.
      let src =
            "interface IGet {\n" ++
            "    procedure get(&mut self, result : &out Option<box u32>);\n" ++
            "};\n" ++
            "resource class Inner provides IGet {\n" ++
            "    pool : access Allocator<u32>;\n" ++
            "    procedure get(&mut self, result : &out Option<box u32>) {\n" ++
            "        self->pool.alloc(result);\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource class Source provides IGet {\n" ++
            "    inner : access IGet;\n" ++
            "    pool : access Allocator<u32>;\n" ++
            "    procedure get(&mut self, result : &out Option<box u32>) {\n" ++
            "        var tmp : Option<box u32>;\n" ++
            "        self->inner.get(&out tmp);\n" ++
            "        match tmp {\n" ++
            "            case Some(b) => { *result = Some(b); }\n" ++
            "            case None => { self->pool.alloc(result); }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "task class BoxTask {\n" ++
            "    timer_port : sink TimeVal triggers tick;\n" ++
            "    src : access IGet;\n" ++
            "    data_pool : access Allocator<u32>;\n" ++
            "    action tick(&priv self, _t : TimeVal) {\n" ++
            "        var opt : Option<box u32>;\n" ++
            "        self->src.get(&out opt);\n" ++
            "        match opt {\n" ++
            "            case Some(b) => { self->data_pool.free(b); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pool0 : Pool<u32, 10>;\n" ++
            "resource pool1 : Pool<u32, 10>;\n" ++
            "resource inner_res : Inner = { pool <-> pool0 };\n" ++
            "resource src_res : Source = { inner <-> inner_res, pool <-> pool1 };\n" ++
            periodicEmitter "timer" 10
            ++ "#[priority(10)]\n"
            ++ "task t : BoxTask = { timer_port <- timer, src <-> src_res, data_pool <-> pool0 };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-003")

    it "AE-003: mismatched box source through an option-box argument" $ do
      -- The task moves an option-box allocated from pool0 into the procedure,
      -- which frees its box to pool1.
      let src =
            "interface ISink {\n" ++
            "    procedure consume(&mut self, data : Option<box u32>);\n" ++
            "};\n" ++
            "resource class Sink provides ISink {\n" ++
            "    pool : access Allocator<u32>;\n" ++
            "    procedure consume(&mut self, data : Option<box u32>) {\n" ++
            "        match data {\n" ++
            "            case Some(v) => { self->pool.free(v); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "task class BoxTask {\n" ++
            "    timer_port : sink TimeVal triggers tick;\n" ++
            "    snk : access ISink;\n" ++
            "    data_pool0 : access Allocator<u32>;\n" ++
            "    data_pool1 : access Allocator<u32>;\n" ++
            "    action tick(&priv self, _t : TimeVal) {\n" ++
            "        var a : Option<box u32>;\n" ++
            "        self->data_pool0.alloc(&out a);\n" ++
            "        self->snk.consume(a);\n" ++
            "        var b : Option<box u32>;\n" ++
            "        self->data_pool1.alloc(&out b);\n" ++
            "        match b {\n" ++
            "            case Some(x) => { self->data_pool1.free(x); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pool0 : Pool<u32, 10>;\n" ++
            "resource pool1 : Pool<u32, 10>;\n" ++
            "resource sink_res : Sink = { pool <-> pool1 };\n" ++
            periodicEmitter "timer" 10
            ++ "#[priority(10)]\n"
            ++ "task t : BoxTask = { timer_port <- timer, snk <-> sink_res, data_pool0 <-> pool0, data_pool1 <-> pool1 };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-003")

    it "AE-003: mismatched box source through Some in an argument" $ do
      -- The task moves a box allocated from pool0 into the procedure inside
      -- Some, and the procedure frees it to pool1.
      let src =
            "interface ISink {\n" ++
            "    procedure consume(&mut self, data : Option<box u32>);\n" ++
            "};\n" ++
            "resource class Sink provides ISink {\n" ++
            "    pool : access Allocator<u32>;\n" ++
            "    procedure consume(&mut self, data : Option<box u32>) {\n" ++
            "        match data {\n" ++
            "            case Some(v) => { self->pool.free(v); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "task class BoxTask {\n" ++
            "    timer_port : sink TimeVal triggers tick;\n" ++
            "    snk : access ISink;\n" ++
            "    data_pool0 : access Allocator<u32>;\n" ++
            "    data_pool1 : access Allocator<u32>;\n" ++
            "    action tick(&priv self, _t : TimeVal) {\n" ++
            "        var a : Option<box u32>;\n" ++
            "        self->data_pool0.alloc(&out a);\n" ++
            "        match a {\n" ++
            "            case Some(y) => { self->snk.consume(Some(y)); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        var b : Option<box u32>;\n" ++
            "        self->data_pool1.alloc(&out b);\n" ++
            "        match b {\n" ++
            "            case Some(x) => { self->data_pool1.free(x); }\n" ++
            "            case None => { }\n" ++
            "        }\n" ++
            "        return;\n" ++
            "    }\n" ++
            "};\n" ++
            "resource pool0 : Pool<u32, 10>;\n" ++
            "resource pool1 : Pool<u32, 10>;\n" ++
            "resource sink_res : Sink = { pool <-> pool1 };\n" ++
            periodicEmitter "timer" 10
            ++ "#[priority(10)]\n"
            ++ "task t : BoxTask = { timer_port <- timer, snk <-> sink_res, data_pool0 <-> pool0, data_pool1 <-> pool1 };\n"
      compileErrorCode src `shouldBe` Just (pack "AE-003")

  describe "Architecture: deployment of a test" $ do

    it "AE-001: test emitter connected to the sinks of two tasks" $ do
      let src = monitorClass "CMonitor" ++ monitorTestClass
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "channel spare : MsgQueue<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> alarms };\n"
             ++ "#[priority(6)]\n"
             ++ "task other : CMonitor = { tick_ev <- tick, alarm_out -> spare };\n"
             ++ monitorTest
      compileTestErrorCode src `shouldBe` Just (pack "AE-001")

    it "AE-004: test emitter that no sink of the unit is connected to" $ do
      let src = monitorClass "CMonitor" ++ monitorTestClass
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "emitter other_tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- other_tick, alarm_out -> alarms };\n"
             ++ monitorTest
      compileTestErrorCode src `shouldBe` Just (pack "AE-004")

    it "AE-005: test channel that no out port of the unit is connected to" $ do
      let src = monitorClass "CMonitor" ++ monitorTestClass
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "channel other_alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> other_alarms };\n"
             ++ monitorTest
      compileTestErrorCode src `shouldBe` Just (pack "AE-005")

    it "AE-016: test channel connected to the out ports of two tasks" $ do
      let src = monitorClass "CMonitor" ++ monitorTestClass
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "emitter other_tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> alarms };\n"
             ++ "#[priority(6)]\n"
             ++ "task other : CMonitor = { tick_ev <- other_tick, alarm_out -> alarms };\n"
             ++ monitorTest
      compileTestErrorCode src `shouldBe` Just (pack "AE-016")

    it "AE-017: test emitter that no test instance reaches" $ do
      let src = monitorClass "CMonitor"
             ++ "test class CAlarmTests {\n"
             ++ "    alarms : access TestChannelAccess<u32>;\n"
             ++ "    t : access TestChecks;\n"
             ++ "    case none_pending(&mut self) {\n"
             ++ "        var n : usize;\n"
             ++ "        self->alarms.pending(&out n);\n"
             ++ "        self->t.check_eq_usize(n, 0 : usize);\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> alarms };\n"
             ++ "test alarm_tests : CAlarmTests = { alarms <-> alarms, t <-> test_checks };\n"
      compileTestErrorCode src `shouldBe` Just (pack "AE-017")

    it "AE-017: test pool that no test instance reaches through TestPoolAccess" $ do
      let src = executorClass ++ executorTestClass False
             ++ "resource tm_pool : TestPool<TMPacket, 4>;\n"
             ++ executorWiring False
      compileTestErrorCode src `shouldBe` Just (pack "AE-017")

    it "AE-018: test pool that the unit does not reach through an allocator" $ do
      let src = executorClass ++ executorTestClass True
             ++ "resource tm_pool : TestPool<TMPacket, 4>;\n"
             ++ "resource unit_pool : Pool<TMPacket, 4>;\n"
             ++ "channel tcs : MsgQueue<TCCommand, 1>;\n"
             ++ "channel tms : TestChannel<box TMPacket, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CTCExecutor = { tc_in <- tcs, tm_out -> tms, tm_pool <-> unit_pool };\n"
             ++ "test exec_tests : CTCExecutorTests = {\n"
             ++ "    tc_out -> tcs, tm_rx <-> tms, tm_pool <-> unit_pool,\n"
             ++ "    tm_pool_state <-> tm_pool, t <-> test_checks\n"
             ++ "};\n"
      compileTestErrorCode src `shouldBe` Just (pack "AE-018")

    it "AE-019: periodic timer in a unit test" $ do
      let src = monitorClass "CMonitor" ++ monitorTestClass ++ timerTaskClass
             ++ periodicEmitter "timer" 1
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> alarms };\n"
             ++ "#[priority(6)]\n"
             ++ "task other : TimerTask = { ticks = 0, timer_port <- timer };\n"
             ++ monitorTest
      compileTestErrorCode src `shouldBe` Just (pack "AE-019")

    it "AE-019: handler of system_except in a unit test" $ do
      let src = monitorClass "CMonitor" ++ monitorTestClass
             ++ "handler class FaultHandler {\n"
             ++ "    faults : u32;\n"
             ++ "    except_port : sink Exception triggers on_fault;\n"
             ++ "    action on_fault(&priv self, _ex : Exception) {\n"
             ++ "        self->faults = self->faults + 1 : u32;\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> alarms };\n"
             ++ "handler fault_handler : FaultHandler = { faults = 0, except_port <- system_except };\n"
             ++ monitorTest
      compileTestErrorCode src `shouldBe` Just (pack "AE-019")

    it "AE-023: a resource declared in a module that the main module imports" $ do
      let lib = "interface IValue {\n"
             ++ "    procedure set(&mut self, v : u32);\n"
             ++ "};\n"
             ++ "resource class CValue provides IValue {\n"
             ++ "    value : u32;\n"
             ++ "    procedure set(&mut self, v : u32) {\n"
             ++ "        self->value = self->value + v;\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ "resource value : CValue = { value = 0 };\n"
          app = "import lib.value;\n"
             ++ "task class CWriter {\n"
             ++ "    tick_ev : sink TimeVal triggers run;\n"
             ++ "    value : access IValue;\n"
             ++ "    action run(&priv self, _now : TimeVal) {\n"
             ++ "        self->value.set(1 : u32);\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ periodicEmitter "timer" 1
             ++ "#[priority(5)]\n"
             ++ "task writer : CWriter = { tick_ev <- timer, value <-> value };\n"
      compileProjectErrorCode [("lib/value", lib), ("app", app)] `shouldBe` Just (pack "AE-023")

    it "AE-023: a test instance declared in a module that the test.fin imports" $ do
      let lib = monitorTestClass
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ monitorTest
          test = "import lib.tests;\n"
             ++ monitorClass "CMonitor"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> alarms };\n"
      compileTestProjectErrorCode [("lib/tests", lib), ("test", test)] `shouldBe` Just (pack "AE-023")

    it "AE-020: test channel in a concurrent test" $ do
      let src = monitorClass "CMonitor"
             ++ periodicEmitter "timer" 1
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- timer, alarm_out -> alarms };\n"
      compileTestErrorCode src `shouldBe` Just (pack "AE-020")

    it "AE-020: test_scenario in a unit test" $ do
      let src = monitorClass "CMonitor"
             ++ "test class CMonitorTests {\n"
             ++ "    tick : access TestEmitterAccess<TimeVal>;\n"
             ++ "    alarms : access TestChannelAccess<u32>;\n"
             ++ "    s : access TestScenario;\n"
             ++ "    t : access TestChecks;\n"
             ++ "    case fires(&mut self) {\n"
             ++ "        var n : usize;\n"
             ++ "        self->tick.fire({tv_sec = 1, tv_usec = 0} : TimeVal);\n"
             ++ "        self->alarms.pending(&out n);\n"
             ++ "        self->t.check_eq_usize(n, 1 : usize);\n"
             ++ "        self->s.finish();\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ "emitter tick : TestEmitter<TimeVal>;\n"
             ++ "channel alarms : TestChannel<u32, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CMonitor = { tick_ev <- tick, alarm_out -> alarms };\n"
             ++ "test monitor_tests : CMonitorTests = { tick <-> tick, alarms <-> alarms, s <-> test_scenario, t <-> test_checks };\n"
      compileTestErrorCode src `shouldBe` Just (pack "AE-020")

    it "AE-015: a case sends a message to two tasks that keep sending it to each other" $ do
      let src = relayClass "Relay" False
             ++ twoInputsClass True
             ++ "test class CRelayTests {\n"
             ++ "    msg_out : out u32;\n"
             ++ "    t : access TestChecks;\n"
             ++ "    case sends(&mut self) {\n"
             ++ "        self->msg_out.send(1 : u32);\n"
             ++ "        self->t.check(true);\n"
             ++ "        return;\n"
             ++ "    }\n"
             ++ "};\n"
             ++ "channel from_case : MsgQueue<u32, 1>;\n"
             ++ "channel to_relay : MsgQueue<u32, 1>;\n"
             ++ "channel from_relay : MsgQueue<u32, 1>;\n"
             ++ "#[priority(10)]\n"
             ++ "task two : TwoInputs = { last = 0, in_a <- from_case, in_b <- from_relay, msg_out -> to_relay };\n"
             ++ "#[priority(11)]\n"
             ++ "task relay : Relay = { msg_in <- to_relay, msg_out -> from_relay };\n"
             ++ "test relay_tests : CRelayTests = { msg_out -> from_case, t <-> test_checks };\n"
      compileTestErrorCode src `shouldBe` Just (pack "AE-015")

    it "AE-003: box taken from a test channel and freed to another pool" $ do
      let src = executorClass ++ executorTestClass True
             ++ "resource tm_pool : TestPool<TMPacket, 4>;\n"
             ++ "resource other_pool : Pool<TMPacket, 4>;\n"
             ++ "channel tcs : MsgQueue<TCCommand, 1>;\n"
             ++ "channel tms : TestChannel<box TMPacket, 4>;\n"
             ++ "#[priority(5)]\n"
             ++ "task uut : CTCExecutor = { tc_in <- tcs, tm_out -> tms, tm_pool <-> tm_pool };\n"
             ++ "test exec_tests : CTCExecutorTests = {\n"
             ++ "    tc_out -> tcs, tm_rx <-> tms, tm_pool <-> other_pool,\n"
             ++ "    tm_pool_state <-> tm_pool, t <-> test_checks\n"
             ++ "};\n"
      compileTestErrorCode src `shouldBe` Just (pack "AE-003")

-- | A task under test that sends an alarm on each event of its sink
monitorClass :: String -> String
monitorClass name =
    "task class " ++ name ++ " {\n" ++
    "    tick_ev : sink TimeVal triggers sample;\n" ++
    "    alarm_out : out u32;\n" ++
    "    action sample(&priv self, now : TimeVal) {\n" ++
    "        self->alarm_out.send(now.tv_sec);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- | The cases of the monitor, which fire its emitter and read its channel
monitorTestClass :: String
monitorTestClass =
    "test class CMonitorTests {\n" ++
    "    tick : access TestEmitterAccess<TimeVal>;\n" ++
    "    alarms : access TestChannelAccess<u32>;\n" ++
    "    t : access TestChecks;\n" ++
    "    case one_alarm(&mut self) {\n" ++
    "        var n : usize;\n" ++
    "        self->tick.fire({tv_sec = 1, tv_usec = 0} : TimeVal);\n" ++
    "        self->alarms.pending(&out n);\n" ++
    "        self->t.check_eq_usize(n, 1 : usize);\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

monitorTest :: String
monitorTest = "test monitor_tests : CMonitorTests = { tick <-> tick, alarms <-> alarms, t <-> test_checks };\n"

-- | A task under test that answers a telecommand with a packet in a box
executorClass :: String
executorClass =
    "struct TCCommand {\n" ++
    "    service : u8;\n" ++
    "};\n" ++
    "struct TMPacket {\n" ++
    "    service : u8;\n" ++
    "};\n" ++
    "task class CTCExecutor {\n" ++
    "    tc_in : in TCCommand triggers execute;\n" ++
    "    tm_out : out box TMPacket;\n" ++
    "    tm_pool : access Allocator<TMPacket>;\n" ++
    "    action execute(&priv self, tc : TCCommand) {\n" ++
    "        var tm_opt : Option<box TMPacket>;\n" ++
    "        self->tm_pool.alloc(&out tm_opt);\n" ++
    "        match tm_opt {\n" ++
    "            case Some(b) => {\n" ++
    "                b.service = tc.service;\n" ++
    "                self->tm_out.send(b);\n" ++
    "            }\n" ++
    "            case None => {}\n" ++
    "        }\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

-- | The cases of the executor, which take the packet from a test channel and
-- free it, with or without a port to observe the pool
executorTestClass :: Bool -> String
executorTestClass withPoolState =
    "test class CTCExecutorTests {\n" ++
    "    tc_out : out TCCommand;\n" ++
    "    tm_rx : access TestChannelAccess<box TMPacket>;\n" ++
    "    tm_pool : access Allocator<TMPacket>;\n" ++
    (if withPoolState then "    tm_pool_state : access TestPoolAccess;\n" else "") ++
    "    t : access TestChecks;\n" ++
    "    case answers(&mut self) {\n" ++
    "        var tm_opt : Option<box TMPacket>;\n" ++
    "        let tc : TCCommand = { service = 17 } : TCCommand;\n" ++
    (if withPoolState then "        self->tm_pool_state.fail_allocs(0 : usize);\n" else "") ++
    "        self->tc_out.send(tc);\n" ++
    "        self->tm_rx.take(&out tm_opt);\n" ++
    "        match tm_opt {\n" ++
    "            case Some(b) => {\n" ++
    "                self->t.check_eq_u8(b.service, 17 : u8);\n" ++
    "                self->tm_pool.free(b);\n" ++
    "            }\n" ++
    "            case None => {\n" ++
    "                self->t.fail();\n" ++
    "            }\n" ++
    "        }\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"

executorWiring :: Bool -> String
executorWiring withPoolState =
    "channel tcs : MsgQueue<TCCommand, 1>;\n" ++
    "channel tms : TestChannel<box TMPacket, 4>;\n" ++
    "#[priority(5)]\n" ++
    "task uut : CTCExecutor = { tc_in <- tcs, tm_out -> tms, tm_pool <-> tm_pool };\n" ++
    "test exec_tests : CTCExecutorTests = {\n" ++
    "    tc_out -> tcs, tm_rx <-> tms, tm_pool <-> tm_pool,\n" ++
    (if withPoolState then "    tm_pool_state <-> tm_pool,\n" else "") ++
    "    t <-> test_checks\n" ++
    "};\n"

-- | The scenario of a concurrent test, which calls a procedure of
-- TestScenario on each period
scenarioClass :: String -> String
scenarioClass call =
    "task class CScenario {\n" ++
    "    tick_ev : sink TimeVal triggers run;\n" ++
    "    t : access TestScenario;\n" ++
    "    action run(&priv self, _now : TimeVal) {\n" ++
    "        self->t." ++ call ++ ";\n" ++
    "        return;\n" ++
    "    }\n" ++
    "};\n"
