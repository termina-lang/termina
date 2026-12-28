-- | The cause of a reboot of the application, from stacks reported by GDB on the PYNQ-Z2.
module Runner.GdbSpec (spec) where

import Runner.Gdb (rebootCause)

import Test.Hspec

spec :: Spec
spec =
  describe "rebootCause" $ do
    it "gives the exception raised by the OSAL" $
      rebootCause [ "termina__exec__reboot", "termina__shared__except__raise", "termina__except__msg_queue_send_error"
                  , "termina__shared__msg_queue__deliver", "termina__rtems__timer__task_connection_handler" ]
        `shouldBe` "exception msg_queue_send_error"
    it "gives the member that executes the reboot statement" $
      rebootCause [ "termina__exec__reboot", "CMonitor__check", "termina__task_entry__CMonitor" ]
        `shouldBe` "reboot statement in CMonitor.check"
    it "gives no member when the stack has no caller" $
      rebootCause [ "termina__exec__reboot" ] `shouldBe` "reboot statement"
