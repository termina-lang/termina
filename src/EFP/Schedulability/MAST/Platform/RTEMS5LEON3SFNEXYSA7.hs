-- | The model of the Nexys A7 with a LEON3 and RTEMS 5.
module EFP.Schedulability.MAST.Platform.RTEMS5LEON3SFNEXYSA7 (model, times) where

import EFP.Schedulability.MAST.AST
import EFP.Schedulability.MAST.Platform.Model
import Text.Read (readMaybe)

-- | The tasks take the priorities up to 255, and the interrupts irq_1 to irq_15 the fifteen above them. The timers
-- run in the interrupt of the clock, with the priority of irq_8.
model :: PlatformModel
model = PlatformModel {
    modelProcessor = "cpu0",
    modelScheduler = "RTEMS",
    modelInterruptPriorities = (1, 256 + 16),
    modelPriorities = (1, 256 + 16),
    modelTaskPriority = \priority -> 256 - priority,
    modelInterruptPriority = interruptPriority,
    modelTimerServer = MASTIrqFixedPrioPolicy (256 + 16 - 8),
    modelInterruptCeiling = 256 + 16,
    modelMutexCeiling = \priority -> 256 - priority
  }

  where

    interruptPriority emitter =
        case splitAt 4 emitter of
            ("irq_", number) -> case readMaybe number :: Maybe Integer of
                Just level -> if level >= 1 && level <= 15 && show level == number then Just (256 + 16 - level) else Nothing
                Nothing -> Nothing
            _ -> Nothing

-- | Times estimated by hand, to be replaced by those of the file of the timing of the platform once it is measured.
times :: PlatformTimes
times = PlatformTimes {
    timeInterruptSwitch = 1.0E-5,
    timeTick = 1.0E-5,
    timeContextSwitch = 1.0E-5,
    timesNone = LockTimes { timeLock = 1.0E-5, timeUnlock = 1.0E-5, timeAlloc = 1.0E-4, timeFree = 1.0E-4 },
    timesIrq = LockTimes { timeLock = 1.0E-5, timeUnlock = 1.0E-5, timeAlloc = 1.2E-4, timeFree = 1.2E-4 },
    timesMutex = LockTimes { timeLock = 2.0E-5, timeUnlock = 2.0E-5, timeAlloc = 1.2E-4, timeFree = 1.2E-4 },
    timeTimerToTask = 1.0E-5,
    timeInterruptToTask = 1.0E-5,
    timeSystemCalls = [("clock_get_uptime", 5.0E-5)]
  }
