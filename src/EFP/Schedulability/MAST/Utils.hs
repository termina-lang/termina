module EFP.Schedulability.MAST.Utils where
import EFP.Schedulability.Core.AST
import EFP.Schedulability.MAST.Monad
import qualified Data.Map.Strict as M
import Control.Monad.Except
import ControlFlow.Architecture.Types
import Utils.Annotations
import EFP.Schedulability.MAST.Errors
import Control.Monad.State
import Control.Monad
import EFP.Schedulability.MAST.AST
import qualified Semantic.AST as SAST
import Data.Bits

(<::>) :: Identifier -> Identifier -> Identifier
(<::>) i1 i2 = i1 ++ "__" ++ i2

getMASTSchedulingServerId :: Identifier -> Identifier
getMASTSchedulingServerId componentId = "server" <::> componentId

getMASTExternalEventId :: Identifier -> Identifier
getMASTExternalEventId eventId = "ext_evt" <::> eventId

getMASTInternalEventId :: Identifier -> Identifier
getMASTInternalEventId stepName = "int_evt" <::> stepName

genMASTMulticastEventId :: Identifier -> Identifier
genMASTMulticastEventId stepName = "mc_evt" <::> stepName

getAllocBoxMASTOperationId :: Identifier -> Identifier
getAllocBoxMASTOperationId poolId = "alloc_box_op" <::> poolId

getFreeBoxMASTOperationId :: Identifier -> Identifier
getFreeBoxMASTOperationId poolId = "free_box_op" <::> poolId

getSystemCallMASTOperationId :: Identifier -> Identifier
getSystemCallMASTOperationId sysCallName = "syscall_op" <::> sysCallName

timerTopHalfMASTOperationId :: Identifier
timerTopHalfMASTOperationId = "timer_top_half__op"

irqTopHalfMASTOperationId :: Identifier -> Identifier
irqTopHalfMASTOperationId emitterId = "irq_top_half__" <> emitterId <::> "op"

timerTopHalfSchedulingServerId :: Identifier
timerTopHalfSchedulingServerId = "timer_top_half__server"

irqHandlerSchedulerServerId :: Identifier -> Identifier
irqHandlerSchedulerServerId emitterId = "irq_handler_" <> emitterId <::> "server"

getResourceMASTOperationId :: Identifier 
    -> Identifier
    -> Identifier -> Identifier -> Identifier -> MASTGenMonad Identifier
getResourceMASTOperationId transactionId stepId targetComponent targetAction targetPath = do
    return $ "op" <::> transactionId <::> stepId <::> targetComponent <::> targetAction <::> targetPath

getTargetAction :: Identifier -> Identifier -> MASTGenMonad Identifier
getTargetAction componentName sinkPort = do
    arch <- gets progArch
    cmpCls <- case M.lookup componentName (tasks arch) of
            Just tsk -> return $ taskClasses arch M.! taskClass tsk
            Nothing -> case M.lookup componentName (handlers arch) of
                Just hdl -> return $ handlerClasses arch M.! handlerClass hdl
                Nothing -> throwError . annotateError Internal $ EUnknownComponent componentName
    case M.lookup sinkPort (sinkPorts cmpCls) of
        Just (_, actionId) -> return actionId
        Nothing -> throwError . annotateError Internal $ EUnknownSinkPort componentName sinkPort

getMASTOperationId :: MASTOperation -> Identifier
getMASTOperationId (MASTSimpleOperation opId _ _ _) = opId
getMASTOperationId (MASTCompositeOperation opId _ ) = opId
getMASTOperationId (MASTEnclosingOperation opId _ _) = opId

bodyMASTOperationId :: Identifier -> Identifier
bodyMASTOperationId parentOpId = parentOpId <::> "body"

-- | The operation of the action of a step, inside the operation of the step with its dispatch
actionMASTOperationId :: Identifier -> Identifier
actionMASTOperationId parentOpId = parentOpId <::> "action"

-- | The operation of the dispatch of an action of a task class
dispatchMASTOperationId :: Identifier -> Identifier -> Identifier
dispatchMASTOperationId taskClassId actionId = "dispatch_op" <::> taskClassId <::> actionId

-- | The operation of the reception of an event that a task finds in its queue
eventReceptionMASTOperationId :: Identifier
eventReceptionMASTOperationId = "event_reception__op"

getTaskMASTOperationId :: Identifier 
    -> Identifier 
    -> Identifier
    -> Identifier -> Identifier -> Identifier
getTaskMASTOperationId transactionId stepId taskId actionId pathId = "op" <::> transactionId <::> stepId <::> taskId <::> actionId <::> pathId

getHandlerMASTOperationId :: Identifier 
    -> Identifier 
    -> Identifier
    -> Identifier -> Identifier -> Identifier
getHandlerMASTOperationId transactionId stepId handlerId actionId pathId = "op" <::> transactionId <::> stepId <::> handlerId <::> actionId <::> pathId

getIrqLockMASTOperationId :: Identifier -> Identifier
getIrqLockMASTOperationId resourceId = "irq_lock_op" <::> resourceId

getIrqUnlockMASTOperationId :: Identifier -> Identifier
getIrqUnlockMASTOperationId resourceId = "irq_unlock_op" <::> resourceId

getMutexLockMASTOperationId :: Identifier -> Identifier
getMutexLockMASTOperationId resourceId = "mutex_lock_op" <::> resourceId

getMutexUnlockMASTOperationId :: Identifier -> Identifier
getMutexUnlockMASTOperationId resourceId = "mutex_unlock_op" <::> resourceId

insertOperation :: MASTOperation -> MASTGenMonad ()
insertOperation operation = do
    ops <- gets operations
    let opId = getMASTOperationId operation
    modify $ \s -> s { operations = M.insert opId operation ops }

insertSharedResource :: MASTSharedResource -> MASTGenMonad ()
insertSharedResource shRes@(MASTImmediateCeilingResource resName _ceilingPriority) = do
    shres <- gets sharedResources
    modify $ \s -> s { sharedResources = M.insert resName shRes shres }

insertSchedulingServer :: MASTSchedulingServer -> MASTGenMonad ()
insertSchedulingServer server@(MASTRegularSchedulingServer serverId _ _) = do
    servers <- gets schedulingServers
    modify $ \s -> s { schedulingServers = M.insert serverId server servers }

getTimerPeriod :: SAST.Expression a -> MASTGenMonad Time
getTimerPeriod (SAST.StructInitializer [FieldValueAssignment (Ident "period" _) (SAST.StructInitializer fields _ _) _] _ _) = do
    fieldMap <- foldM (\acc field ->
        case field of 
            FieldValueAssignment fname fexpr _ -> return $ M.insert (identName fname) fexpr acc
            _ -> throwError . annotateError Internal $ EInvalidTimerPeriodExpression
        )  M.empty fields
    seconds <- case M.lookup "tv_sec" fieldMap of
        Just expr -> evalExpression expr
        Nothing -> throwError . annotateError Internal $ EInvalidTimerPeriodExpression
    microseconds <- case M.lookup "tv_usec" fieldMap of
        Just expr -> evalExpression expr
        Nothing -> throwError . annotateError Internal $ EInvalidTimerPeriodExpression
    -- | In seconds, as the execution times and the deadlines of the model
    return $ fromIntegral seconds + (fromIntegral microseconds / 1.0e6)

    where

        evalExpression :: SAST.Expression a -> MASTGenMonad TInteger
        evalExpression (SAST.Literal (I val _) _) = return val
        evalExpression (SAST.AccessObject (SAST.Name obj _)) = do
            glbMap <- gets (globalConstants . progArch)
            case M.lookup obj glbMap of
                Just (TPGlobalConstant _ _ (SAST.Literal (I val _) _) _) -> return val
                _ -> throwError . annotateError Internal $ EInvalidTimerPeriodExpression
        evalExpression (SAST.BinOp op lhs rhs _) = do
            lval <- evalExpression lhs
            rval <- evalExpression rhs
            case op of
                SAST.Addition -> return $ lval + rval
                SAST.Subtraction -> return $ lval - rval
                SAST.Multiplication -> return $ lval * rval
                SAST.Division -> return $ lval `div` rval
                SAST.Modulo -> return $ lval `mod` rval
                SAST.BitwiseAnd -> return $ lval .&. rval
                SAST.BitwiseOr -> return $ lval .|. rval
                SAST.BitwiseXor -> return $ lval `xor` rval
                SAST.BitwiseRightShift -> return $ lval `shiftR` fromIntegral rval
                SAST.BitwiseLeftShift -> return $ lval `shiftL` fromIntegral rval
                _ -> throwError . annotateError Internal $ EInvalidTimerPeriodExpression
        evalExpression _ = throwError . annotateError Internal $ EInvalidTimerPeriodExpression
    
getTimerPeriod _ = throwError . annotateError Internal $ EInvalidTimerPeriodExpression
