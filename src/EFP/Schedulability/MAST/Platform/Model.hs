-- | The model of a platform for the schedulability analysis: its structure and its times.
module EFP.Schedulability.MAST.Platform.Model where

import EFP.Schedulability.MAST.AST

-- | The structure of the MAST model of a platform, which follows from its processor, its board support package and
-- the way the OSAL installs the interrupts and the timers.
data PlatformModel = PlatformModel {
    -- | The name of the processor
    modelProcessor :: Identifier,
    -- | The name of the scheduler
    modelScheduler :: Identifier,
    -- | The least and the greatest priority of the interrupts
    modelInterruptPriorities :: (InterruptPriority, InterruptPriority),
    -- | The least and the greatest priority of the scheduler
    modelPriorities :: (Priority, Priority),
    -- | The priority of a task, from the one of its declaration
    modelTaskPriority :: Integer -> Priority,
    -- | The priority of an interrupt, by the name of its emitter
    modelInterruptPriority :: Identifier -> Maybe InterruptPriority,
    -- | The policy and the priority of the server that runs the periodic timers
    modelTimerServer :: MASTSchedParameters,
    -- | The ceiling of a resource locked by disabling the interrupts
    modelInterruptCeiling :: AnyPriority,
    -- | The ceiling of a resource locked with a mutex, from the ceiling of its declaration
    modelMutexCeiling :: Integer -> AnyPriority
  }

-- | The times of a platform, in seconds.
data PlatformTimes = PlatformTimes {
    -- | The switch to an interrupt or back from it
    timeInterruptSwitch :: NormalizedExecutionTime,
    -- | The overhead of the tick of the system timer
    timeTick :: NormalizedExecutionTime,
    -- | The context switch between two tasks
    timeContextSwitch :: NormalizedExecutionTime,
    timeLockIrq :: NormalizedExecutionTime,
    timeUnlockIrq :: NormalizedExecutionTime,
    timeLockMutex :: NormalizedExecutionTime,
    timeUnlockMutex :: NormalizedExecutionTime,
    timeAllocNone :: NormalizedExecutionTime,
    timeFreeNone :: NormalizedExecutionTime,
    timeAllocIrq :: NormalizedExecutionTime,
    timeFreeIrq :: NormalizedExecutionTime,
    timeAllocMutex :: NormalizedExecutionTime,
    timeFreeMutex :: NormalizedExecutionTime,
    -- | The routine of a periodic timer connected to a task
    timeTimerToTask :: NormalizedExecutionTime,
    -- | The routine of an interrupt connected to a task
    timeInterruptToTask :: NormalizedExecutionTime,
    -- | The system calls, by name
    timeSystemCalls :: [(Identifier, NormalizedExecutionTime)]
  }
