-- | The structure of the model of the PYNQ-Z2 with a Cortex-A9 and RTEMS 6.
module EFP.Schedulability.MAST.Platform.RTEMS6ZYNQ7000PYNQZ2 (model) where

import Configuration.Platform (Platform(..), getPlatformInterruptMap)
import qualified Data.Map.Strict as M
import EFP.Schedulability.MAST.AST
import EFP.Schedulability.MAST.Platform.Model

-- | The tasks take the priorities up to 255. The board support package leaves every vector of the interrupt
-- controller with the same priority, and the OSAL does not change it, so the interrupts and the clock, whose
-- interrupt runs the timers, share a single priority above the tasks.
model :: PlatformModel
model = PlatformModel {
    modelProcessor = "cpu0",
    modelScheduler = "RTEMS",
    modelInterruptPriorities = (interrupts, interrupts),
    modelPriorities = (1, 255),
    modelTaskPriority = \priority -> 256 - priority,
    modelInterruptPriority = \emitter ->
        if M.member emitter (getPlatformInterruptMap RTEMS6ZYNQ7000PYNQZ2) then Just interrupts else Nothing,
    modelTimerServer = MASTIrqFixedPrioPolicy interrupts,
    modelInterruptCeiling = interrupts,
    modelMutexCeiling = \priority -> 256 - priority
  }

  where

    interrupts = 256
