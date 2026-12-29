-- | The parts of a MAST model that depend on the platform, built from its structure and its times.
module EFP.Schedulability.MAST.Platform where

import EFP.Schedulability.MAST.AST
import qualified Data.Map.Strict as M
import Configuration.Platform
import ControlFlow.Architecture.Types
import ControlFlow.Architecture.Utils
import EFP.Schedulability.MAST.Monad
import Control.Monad.Except
import Configuration.Configuration
import Utils.Annotations
import EFP.Schedulability.MAST.Errors
import EFP.Schedulability.MAST.Platform.Model
import qualified EFP.Schedulability.MAST.Platform.RTEMS5LEON3SFNEXYSA7 as RTEMS5LEON3SFNEXYSA7
import qualified EFP.Schedulability.MAST.Platform.RTEMS6ZYNQ7000PYNQZ2 as RTEMS6ZYNQ7000PYNQZ2
import Control.Monad.State
import EFP.Schedulability.MAST.Utils

-- | The structure of the model of a platform, if it has one.
platformModel :: Platform -> Maybe PlatformModel
platformModel plt =
    case plt of
        RTEMS5LEON3SFNEXYSA7 -> Just RTEMS5LEON3SFNEXYSA7.model
        RTEMS6ZYNQ7000PYNQZ2 -> Just RTEMS6ZYNQ7000PYNQZ2.model
        _ -> Nothing

-- | The times of a platform that are written in the transpiler, if it has them; those of the others come from the
-- files of their timing.
builtinTimes :: Platform -> Maybe PlatformTimes
builtinTimes plt =
    case plt of
        RTEMS5LEON3SFNEXYSA7 -> Just RTEMS5LEON3SFNEXYSA7.times
        _ -> Nothing

getProcessingResources :: MASTGenMonad (M.Map Identifier MASTProcessingResource)
getProcessingResources = do
    model <- gets envModel
    times <- gets envTimes
    tick <- gets (microsecondsPerTick . configParams)
    let (lowest, highest) = modelInterruptPriorities model
    return $ M.singleton (modelProcessor model) MASTRegularProcessor
        { prName = modelProcessor model
        , prSpeedFactor = 1.0
        , prWorstISRSwitch = timeInterruptSwitch times
        , prMaxInterruptPriority = highest
        , prMinInterruptPriority = lowest
        , prSytemTimer = MASTTicker (timeTick times) (fromIntegral tick / 1.0e6)
        }

getSchedulers :: MASTGenMonad (M.Map Identifier MASTScheduler)
getSchedulers = do
    model <- gets envModel
    times <- gets envTimes
    let (lowest, highest) = modelPriorities model
    return $ M.singleton (modelScheduler model) (MASTPrimaryScheduler (modelScheduler model)
        (MASTFixedPriority (timeContextSwitch times) highest lowest) (modelProcessor model))

genTaskSchedulingServer :: TPTask a -> MASTGenMonad MASTSchedulingServer
genTaskSchedulingServer task = do
    model <- gets envModel
    let TInteger priority _ = getPriority task
    return $ MASTRegularSchedulingServer
        { serverName = taskName task
        , serverSchedParams = MASTFixedPrioPolicy (modelTaskPriority model priority)
        , severScheduler = modelScheduler model
        }

-- | The operations that lock and unlock a resource, and the resource with its ceiling.
genSharedResource :: Identifier -> Identifier -> (PlatformTimes -> NormalizedExecutionTime) -> (PlatformTimes -> NormalizedExecutionTime)
    -> Identifier -> AnyPriority -> MASTGenMonad ()
genSharedResource lockId unlockId lockTime unlockTime resourceId ceil = do
    times <- gets envTimes
    insertOperation (MASTSimpleOperation lockId (lockTime times) [resourceId] [])
    insertOperation (MASTSimpleOperation unlockId (unlockTime times) [] [resourceId])
    insertSharedResource (MASTImmediateCeilingResource resourceId ceil)

genIrqLockSharedResource :: Identifier -> MASTGenMonad ()
genIrqLockSharedResource resourceId = do
    model <- gets envModel
    genSharedResource (getIrqLockMASTOperationId resourceId) (getIrqUnlockMASTOperationId resourceId)
        timeLockIrq timeUnlockIrq resourceId (modelInterruptCeiling model)

genMutexLockSharedResource :: Identifier -> AnyPriority -> MASTGenMonad ()
genMutexLockSharedResource resourceId ceil = do
    model <- gets envModel
    genSharedResource (getMutexLockMASTOperationId resourceId) (getMutexUnlockMASTOperationId resourceId)
        timeLockMutex timeUnlockMutex resourceId (modelMutexCeiling model ceil)

-- | The operations of the alloc and the free of a pool, which lock the resources given during the call.
genPoolOperations :: (PlatformTimes -> NormalizedExecutionTime) -> (PlatformTimes -> NormalizedExecutionTime) -> [Identifier]
    -> Identifier -> MASTGenMonad ()
genPoolOperations allocTime freeTime locked poolId = do
    times <- gets envTimes
    insertOperation (MASTSimpleOperation (getAllocBoxMASTOperationId poolId) (allocTime times) locked locked)
    insertOperation (MASTSimpleOperation (getFreeBoxMASTOperationId poolId) (freeTime times) locked locked)

genUnprotectedPool :: Identifier -> MASTGenMonad ()
genUnprotectedPool = genPoolOperations timeAllocNone timeFreeNone []

genIrqLockSharedPool :: Identifier -> MASTGenMonad ()
genIrqLockSharedPool poolId = do
    model <- gets envModel
    genPoolOperations timeAllocIrq timeFreeIrq [poolId] poolId
    insertSharedResource (MASTImmediateCeilingResource poolId (modelInterruptCeiling model))

genMutexLockSharedPool :: Identifier -> AnyPriority -> MASTGenMonad ()
genMutexLockSharedPool poolId ceil = do
    model <- gets envModel
    genPoolOperations timeAllocMutex timeFreeMutex [poolId] poolId
    insertSharedResource (MASTImmediateCeilingResource poolId (modelMutexCeiling model ceil))

genTimerTopHalfMASTOperation :: MASTGenMonad MASTOperation
genTimerTopHalfMASTOperation = do
    times <- gets envTimes
    return (MASTSimpleOperation timerTopHalfMASTOperationId (timeTimerToTask times) [] [])

genTimerTopHalfSchedulingServer :: MASTGenMonad MASTSchedulingServer
genTimerTopHalfSchedulingServer = do
    model <- gets envModel
    return (MASTRegularSchedulingServer timerTopHalfSchedulingServerId (modelTimerServer model) (modelScheduler model))

genIrqTopHalfMASTOperation :: Identifier -> MASTGenMonad MASTOperation
genIrqTopHalfMASTOperation emitterId = do
    times <- gets envTimes
    return (MASTSimpleOperation (irqTopHalfMASTOperationId emitterId) (timeInterruptToTask times) [] [])

genIrqHandlerSchedulingServer :: Identifier -> MASTGenMonad MASTSchedulingServer
genIrqHandlerSchedulingServer emitterId = do
    model <- gets envModel
    case modelInterruptPriority model emitterId of
        Just priority -> return (MASTRegularSchedulingServer (irqHandlerSchedulerServerId emitterId)
            (MASTIrqFixedPrioPolicy priority) (modelScheduler model))
        Nothing -> throwError . annotateError Internal $ EUnknownEmitter emitterId

genSystemCallMASTOperations :: MASTGenMonad (M.Map Identifier MASTOperation)
genSystemCallMASTOperations = do
    times <- gets envTimes
    return $ M.fromList
        [ (opId, MASTSimpleOperation opId time [] [])
        | (call, time) <- timeSystemCalls times, let opId = getSystemCallMASTOperationId call ]
