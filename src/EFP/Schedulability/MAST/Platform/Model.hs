-- | The model of a platform for the schedulability analysis: its structure and its times.
module EFP.Schedulability.MAST.Platform.Model where

import ControlFlow.Architecture.Types (ResourceLock(..))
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

-- | The times of the operations on a resource or a pool locked in one way, in seconds.
data LockTimes = LockTimes {
    timeLock :: NormalizedExecutionTime,
    timeUnlock :: NormalizedExecutionTime,
    timeAlloc :: NormalizedExecutionTime,
    timeFree :: NormalizedExecutionTime
  } deriving Show

-- | The times of a platform, in seconds.
data PlatformTimes = PlatformTimes {
    -- | The switch to an interrupt or back from it
    timeInterruptSwitch :: NormalizedExecutionTime,
    -- | The overhead of the tick of the system timer
    timeTick :: NormalizedExecutionTime,
    -- | The context switch between two tasks
    timeContextSwitch :: NormalizedExecutionTime,
    -- | A resource or a pool with a single user
    timesNone :: LockTimes,
    -- | A resource or a pool locked by disabling the interrupts
    timesIrq :: LockTimes,
    -- | A resource or a pool locked with a mutex
    timesMutex :: LockTimes,
    -- | The routine of a periodic timer connected to a task
    timeTimerToTask :: NormalizedExecutionTime,
    -- | The routine of an interrupt connected to a task
    timeInterruptToTask :: NormalizedExecutionTime,
    -- | The reception of an event that a task finds in its queue, with no thread switch
    timeEventReception :: NormalizedExecutionTime,
    -- | The system calls, by name
    timeSystemCalls :: [(Identifier, NormalizedExecutionTime)]
  } deriving Show

-- | The times of the operations on a resource or a pool, by the way it is locked.
lockTimes :: PlatformTimes -> ResourceLock -> LockTimes
lockTimes times lock =
    case lock of
        ResourceLockNone -> timesNone times
        ResourceLockIrq -> timesIrq times
        ResourceLockMutex _ -> timesMutex times
