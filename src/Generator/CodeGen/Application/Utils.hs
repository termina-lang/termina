{-# LANGUAGE FlexibleContexts #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}

module Generator.CodeGen.Application.Utils where

import Lowering.AST
import Control.Monad
import Control.Monad.Except
import Generator.CodeGen.Common
import ControlFlow.Architecture.Types
import Semantic.Types
import Parser.Types (undocumented)
import Generator.LanguageC.AST
import qualified Data.Map.Strict as M
import Generator.LanguageC.Embedded
import Generator.CodeGen.Expression
import Generator.CodeGen.Types
import Utils.Annotations
import ControlFlow.Architecture.Utils (isUnitTest)
import ControlFlow.Architecture.Errors (TestLevel(..))

-- | The tasks in the order of their identifiers, the harness of a test last
taskIdOrder :: Bool -> TerminaProgArch a -> [Identifier]
taskIdOrder testBuild tp = M.keys (tasks tp) ++ [testHarness | testBuild]

-- | The emitters in the order of their identifiers: system_except, the emitters
-- of the deployment, the harness of a unit test and its test emitters
emitterIdOrder :: TerminaProgArch a -> [Identifier]
emitterIdOrder tp = "system_except" : filter (/= "system_except") (M.keys (emitters tp))
    ++ [testHarness | isUnitTest tp] ++ M.keys (testEmitters tp)

-- | Data type used to represent a message queue in OSAL
--  There are different types depending on the original source code element that
--  generated the message queue
data OSALMsgQueue =
    OSALTaskMsgQueue
      Identifier -- ^ task identifier
      Identifier -- ^ task class identifier
      (Expression SemanticAnn) -- ^ message queue size
    | OSALChannelMsgQueue
      Identifier -- ^ name of the channel
      (TerminaType SemanticAnn) -- ^ type of the elements of the message queue
      (Expression SemanticAnn) -- ^ message queue size
      Identifier -- ^ name of the task that will receive the messages
      Identifier -- ^ name of the port to wich the messages will be sent
    | OSALSinkPortMsgQueue
      Identifier -- ^ identifier of the receiving task
      Identifier -- ^ identifier of the class of the receiving task
      Identifier -- ^ identifier of the port that will receive the messages
      (TerminaType SemanticAnn) -- ^ type of the elements of the message queue
      (Expression SemanticAnn) -- ^ message queue size
    -- | The messages of a TestChannel, which no task receives
    | OSALTestChannelMsgQueue
      Identifier -- ^ name of the channel
      (TerminaType SemanticAnn) -- ^ type of the elements of the message queue
      (Expression SemanticAnn) -- ^ message queue size
    -- | The events of a TestChannel, in place of the queue of a receiving task
    | OSALTestEventMsgQueue
      Identifier -- ^ name of the channel
      (Expression SemanticAnn) -- ^ message queue size
    -- | The queue on which the harness of a concurrent test waits for finish()
    | OSALTestHarnessMsgQueue
    deriving Show

-- | This function generates the list of OSAL message queues that must be created
-- from the list of tasks in the program architecture. For each task, a message queue
-- is created for each sink port of the task.
getSinkPortMessageQueues :: (MonadError CGeneratorError m) => TerminaProgArch SemanticAnn -> m [OSALMsgQueue]
getSinkPortMessageQueues progArchitecture = return $ foldr (\glb acc ->
        case glb of
            TPTask identifier classId _ sinkPConns _ _ _ _ _ -> 
                let tpClass = taskClasses progArchitecture M.! classId in
                foldr (\portId acc' ->
                    let (ts, _) = sinkPorts tpClass M.! portId in
                    OSALSinkPortMsgQueue identifier classId portId ts (Constant (I (TInteger 1 DecRepr) Nothing) (buildExpAnn (undocumented Internal) (TConstSubtype TUSize))) : acc'
                ) acc (M.keys sinkPConns)
    ) [] (tasks progArchitecture)

getTasksMessageQueues :: (MonadError CGeneratorError m) => TerminaProgArch SemanticAnn -> [OSALMsgQueue] -> m [OSALMsgQueue]
getTasksMessageQueues progArchitecture msgqs = do
    foldM (\acc (TPTask identifier classId _ _ _ _ _ _ _) -> do
        filteredQueues <- filterM (\case {
            OSALTaskMsgQueue {} -> throwError $ InternalError "getTasksMessageQueues: there is already a task message queue";
            OSALChannelMsgQueue _ _ _ target _ -> return $ target == identifier;
            OSALSinkPortMsgQueue target _ _ _ _  -> return $ target == identifier;
            OSALTestChannelMsgQueue {} -> return False;
            OSALTestEventMsgQueue {} -> return False;
            OSALTestHarnessMsgQueue -> return False;
        }) msgqs
        curr <- getTaskMessageQueue identifier classId filteredQueues
        return $ curr : acc) [] (tasks progArchitecture)
    
    where 

        getTaskMessageQueue :: (MonadError CGeneratorError m) => Identifier -> Identifier -> [OSALMsgQueue] -> m OSALMsgQueue
        getTaskMessageQueue identifier classId (queue : msgQueues) = do
            size <- case queue of 
                OSALTaskMsgQueue {} -> throwError $ InternalError "getTaskMessageQueue: there is already a task message queue"
                OSALChannelMsgQueue _ _ size' _ _ -> return size'
                OSALSinkPortMsgQueue _ _ _ _ size' -> return size'
                _ -> throwError $ InternalError "getTaskMessageQueue: a queue of a test channel reaches no task"
            size' <- foldM (\acc q ->
                case q of
                    OSALTaskMsgQueue {} -> throwError $ InternalError "getTaskMessageQueue: there is already a task message queue"
                    OSALChannelMsgQueue _ _ size' _ _ -> return $ BinOp Addition acc size' (buildExpAnn (undocumented Internal) (TConstSubtype TUSize))
                    OSALSinkPortMsgQueue _ _ _ _ size' -> return $ BinOp Addition acc size' (buildExpAnn (undocumented Internal) (TConstSubtype TUSize))
                    _ -> throwError $ InternalError "getTaskMessageQueue: a queue of a test channel reaches no task"
                ) size msgQueues
            return $ OSALTaskMsgQueue identifier classId size'
        getTaskMessageQueue _ _ _ = throwError $ InternalError "getTaskMessageQueue: the task does not have message queues"


-- | This function generates the list of OSAL message queues that must be created
-- from the list of channels in the program architecture. For each channel, a message
-- queue is created for the channel itself.
getChannelsMessageQueues :: (MonadError CGeneratorError m) => TerminaProgArch SemanticAnn -> m [OSALMsgQueue]
getChannelsMessageQueues progArchitecture = 
    foldM (\acc (TPMsgQueue identifier ts size _ _) ->
        case M.lookup identifier (channelTargets progArchitecture) of
            Just (task, port, _) -> return (OSALChannelMsgQueue identifier ts size task port : acc)
            Nothing -> throwError $ InternalError ("channel not connected: " ++ show identifier)
    ) [] (channels progArchitecture)

-- | The size and the C type of the elements of a queue, or nothing for a channel of unit type
msgQueueElements :: OSALMsgQueue -> CGenerator (Maybe (Expression SemanticAnn, CType))
msgQueueElements (OSALTaskMsgQueue _ _ size) = return $ Just (size, termina__event_t)
msgQueueElements (OSALChannelMsgQueue _ TUnit _ _ _) = return Nothing
msgQueueElements (OSALChannelMsgQueue _ ty size _ _) = Just . (size,) <$> genType noqual ty
msgQueueElements (OSALSinkPortMsgQueue _ _ _ ty size) = Just . (size,) <$> genType noqual ty
msgQueueElements (OSALTestChannelMsgQueue _ TUnit _) = return Nothing
msgQueueElements (OSALTestChannelMsgQueue _ ty size) = Just . (size,) <$> genType noqual ty
msgQueueElements (OSALTestEventMsgQueue _ size) = return $ Just (size, termina__event_t)
msgQueueElements OSALTestHarnessMsgQueue =
    return $ Just (Constant (I (TInteger 1 DecRepr) Nothing) (buildExpAnn (undocumented Internal) (TConstSubtype TUSize)), uint8_t)

-- | The queue of the messages and the queue of the events of each TestChannel
getTestChannelsMessageQueues :: TerminaProgArch SemanticAnn -> [OSALMsgQueue]
getTestChannelsMessageQueues progArchitecture =
    concat [ [OSALTestChannelMsgQueue identifier ts size, OSALTestEventMsgQueue identifier size]
           | TPMsgQueue identifier ts size _ _ <- M.elems (testChannels progArchitecture) ]

-- | The queue of the harness, only in a concurrent test
getTestHarnessMessageQueues :: Maybe TestLevel -> [OSALMsgQueue]
getTestHarnessMessageQueues level = [OSALTestHarnessMsgQueue | level == Just ConcurrentTest]

genVariantForPort ::
    -- | Name of the task class
    Identifier
    -- | Name of the port
    -> Identifier -> CGenerator Identifier
genVariantForPort taskCls port = return $ taskCls <::> port

genPoolMemoryArea :: Bool -> TPPool SemanticAnn -> CGenerator CFileItem
genPoolMemoryArea before (TPPool identifier ts size _ _) = do
    cSize <- genConstExpression size
    cType <- genType noqual ts
    let areaLength = termina__pool__area_length @@ [_sizeOfType cType, cSize]
    if before then
        return $ pre_cr $ static_global (var (poolMemoryArea identifier) (CTArray max_align_t areaLength))
    else
        return $ static_global (var (poolMemoryArea identifier) (CTArray max_align_t areaLength))

genPoolMemoryAreas :: [TPPool SemanticAnn] -> CGenerator [CFileItem]
genPoolMemoryAreas [] = return []
genPoolMemoryAreas (obj : objs) = do
    memArea <- genPoolMemoryArea True obj
    rest <- mapM (genPoolMemoryArea False) objs
    return $ memArea : rest

genAtomicDeclaration :: Bool -> TPAtomic SemanticAnn -> CGenerator CFileItem
genAtomicDeclaration before (TPAtomic identifier ts _ _) = do
    let declStmt = internalAnn (CDeclarationAnn before Nothing)
    cType <- genType atomic ts
    return $ CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cType) (Just identifier) Nothing)) declStmt

genAtomicDeclarations :: [TPAtomic SemanticAnn] -> CGenerator [CFileItem]
genAtomicDeclarations [] = return []
genAtomicDeclarations (obj : objs) = do
    decl <- genAtomicDeclaration True obj
    rest <- mapM (genAtomicDeclaration False) objs
    return $ decl : rest

genAtomicArrayDeclaration :: Bool -> TPAtomicArray SemanticAnn -> CGenerator CFileItem
genAtomicArrayDeclaration before (TPAtomicArray identifier ts size _ _) = do
    let declStmt = internalAnn (CDeclarationAnn before Nothing)
    cSize <- genConstExpression size
    cType <- genType atomic ts
    return $ CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec (CTArray cType cSize)) (Just identifier) Nothing)) declStmt

genAtomicArrayDeclarations :: [TPAtomicArray SemanticAnn] -> CGenerator [CFileItem]
genAtomicArrayDeclarations [] = return []
genAtomicArrayDeclarations (obj : objs) = do
    decl <- genAtomicArrayDeclaration True obj
    rest <- mapM (genAtomicArrayDeclaration False) objs
    return $ decl : rest

genDefineMutexIdLabel :: Identifier -> CGenerator Identifier
genDefineMutexIdLabel m = return $ m <::> "mutex_id"

genDefineMutexId :: [Identifier] -> CGenerator [CFileItem]
genDefineMutexId [] = return []
genDefineMutexId (mutex : xs) = do
    this_mutex <- genDefineMutexIdLabel mutex
    rest <- genDefineMutexId' xs 1
    return $ pre_cr (_define this_mutex (Just [show (0 :: Integer)])) : rest

    where

        genDefineMutexId' :: [Identifier] -> Integer -> CGenerator [CFileItem]
        genDefineMutexId' [] _ = return []
        genDefineMutexId' (m : xm) value = do
            rest <- genDefineMutexId' xm (value + 1)
            this_mutex <- genDefineMutexIdLabel m
            return $ _define this_mutex (Just [show value]) : rest

genDefineIrqLockIdLabel :: Identifier -> CGenerator Identifier
genDefineIrqLockIdLabel r = return $ r <::> "irq_lock_id"

genDefineIrqLockId :: [Identifier] -> CGenerator [CFileItem]
genDefineIrqLockId [] = return []
genDefineIrqLockId (lock : xs) = do
    this_lock <- genDefineIrqLockIdLabel lock
    rest <- genDefineIrqLockId' xs 1
    return $ pre_cr (_define this_lock (Just [show (0 :: Integer)])) : rest

    where

        genDefineIrqLockId' :: [Identifier] -> Integer -> CGenerator [CFileItem]
        genDefineIrqLockId' [] _ = return []
        genDefineIrqLockId' (l : xl) value = do
            rest <- genDefineIrqLockId' xl (value + 1)
            this_lock <- genDefineIrqLockIdLabel l
            return $ _define this_lock (Just [show value]) : rest

genDefineTaskIdLabel :: Identifier -> CGenerator Identifier
genDefineTaskIdLabel t = return $ t <::> "task_id"

genDefineHandlerIdLabel :: Identifier -> CGenerator Identifier
genDefineHandlerIdLabel t = return $ t <::> "handler_id"

-- | Identifier 0 is reserved in every build for the handler of system_except
-- of the runtime, and the handlers of the application take 1 onwards.
genDefineHandlerId :: [Identifier] -> CGenerator [CFileItem]
genDefineHandlerId handlerIds = do
    systemExcept <- genDefineHandlerIdLabel "system_except"
    rest <- genDefineHandlerId' handlerIds 1
    return $ pre_cr (_define systemExcept (Just [show (0 :: Integer)])) : rest

    where

        genDefineHandlerId' :: [Identifier] -> Integer -> CGenerator [CFileItem]
        genDefineHandlerId' [] _ = return []
        genDefineHandlerId' (t : xt) value = do
            rest <- genDefineHandlerId' xt (value + 1)
            this_task <- genDefineHandlerIdLabel t
            return $ _define this_task (Just [show value]) : rest


genDefineTaskId :: [Identifier] -> CGenerator [CFileItem]
genDefineTaskId [] = return []
genDefineTaskId (task : xs) = do
    this_task <- genDefineTaskIdLabel task
    rest <- genDefineTaskId' xs 1
    return $ pre_cr (_define this_task (Just [show (0 :: Integer)])) : rest

    where

        genDefineTaskId' :: [Identifier] -> Integer -> CGenerator [CFileItem]
        genDefineTaskId' [] _ = return []
        genDefineTaskId' (t : xt) value = do
            rest <- genDefineTaskId' xt (value + 1)
            this_task <- genDefineTaskIdLabel t
            return $ _define this_task (Just [show value]) : rest

genDefinePoolIdLabel :: Identifier -> CGenerator Identifier
genDefinePoolIdLabel p = return $ p <::> "pool_id"

genDefinePoolId :: [Identifier] -> CGenerator [CFileItem]
genDefinePoolId [] = return []
genDefinePoolId (pl : xs) = do
    this_pool <- genDefinePoolIdLabel pl
    rest <- genDefinePoolId' xs 1
    return $ pre_cr (_define this_pool (Just [show (0 :: Integer)])) : rest

    where

        genDefinePoolId' :: [Identifier] -> Integer -> CGenerator [CFileItem]
        genDefinePoolId' [] _ = return []
        genDefinePoolId' (p : xp) value = do
            rest <- genDefinePoolId' xp (value + 1)
            this_pool <- genDefinePoolIdLabel p
            return $ _define this_pool (Just [show value]) : rest

genDefineEmitterIdLabel :: Identifier -> CGenerator Identifier
genDefineEmitterIdLabel e = return $ e <::> "emitter" <:> "id"

-- | system_except takes identifier 0 in every build, connected or not, and the
-- other emitters take 1 onwards.
genDefineEmitterId :: [Identifier] -> CGenerator [CFileItem]
genDefineEmitterId emitterIds = do
    systemExcept <- genDefineEmitterIdLabel "system_except"
    rest <- genDefineEmitterId' (filter (/= "system_except") emitterIds) 1
    return $ pre_cr (_define systemExcept (Just [show (0 :: Integer)])) : rest

    where

        genDefineEmitterId' :: [Identifier] -> Integer -> CGenerator [CFileItem]
        genDefineEmitterId' [] _ = return []
        genDefineEmitterId' (e : xe) value = do
            rest <- genDefineEmitterId' xe (value + 1)
            this_emitter <- genDefineEmitterIdLabel e
            return $ _define this_emitter (Just [show value]) : rest

genDefineTimerIdLabel :: Identifier -> CGenerator Identifier
genDefineTimerIdLabel t = return $ t <::> "timer" <:> "id"

genDefineTimerId :: [Identifier] -> CGenerator [CFileItem]
genDefineTimerId [] = return []
genDefineTimerId (timer : xmp) = do
    this_timer <- genDefineTimerIdLabel timer
    rest <- genDefineTimerId' xmp 1
    return $ pre_cr (_define this_timer (Just [show (0 :: Integer)])) : rest

    where

        genDefineTimerId' :: [Identifier] -> Integer -> CGenerator [CFileItem]
        genDefineTimerId' [] _ = return []
        genDefineTimerId' (timer' : xmp') value = do
            rest <- genDefineTimerId' xmp' (value + 1)
            this_timer <- genDefineTimerIdLabel timer'
            return $ _define this_timer (Just [show value]) : rest

genDefineTaskMsgQueueIdLabel :: Identifier -> CGenerator Identifier
genDefineTaskMsgQueueIdLabel t = return $ t <::> "task_msg_queue_id"

genDefineChannelMsgQueueIdLabel :: Identifier -> CGenerator Identifier
genDefineChannelMsgQueueIdLabel c = return $ c <::> "channel_msg_queue_id"

genDefineSinkMsgQueueIdLabel :: Identifier -> Identifier -> CGenerator Identifier
genDefineSinkMsgQueueIdLabel t p = return $ t <::> p <::> "sink_msg_queue_id"

genDefineMsgQueueIdLabel :: OSALMsgQueue -> CGenerator Identifier
genDefineMsgQueueIdLabel (OSALTaskMsgQueue t _ _) = genDefineTaskMsgQueueIdLabel t
genDefineMsgQueueIdLabel (OSALChannelMsgQueue c _ _ _ _) = genDefineChannelMsgQueueIdLabel c
genDefineMsgQueueIdLabel (OSALSinkPortMsgQueue t _ p _ _) = genDefineSinkMsgQueueIdLabel t p
genDefineMsgQueueIdLabel (OSALTestChannelMsgQueue c _ _) = genDefineChannelMsgQueueIdLabel c
genDefineMsgQueueIdLabel (OSALTestEventMsgQueue c _) = genDefineTestEventMsgQueueIdLabel c
genDefineMsgQueueIdLabel OSALTestHarnessMsgQueue = return $ testHarness <::> "msg_queue_id"

genDefineTestEventMsgQueueIdLabel :: Identifier -> CGenerator Identifier
genDefineTestEventMsgQueueIdLabel c = return $ c <::> "event_msg_queue_id"

genDefineMsgQueueId :: [OSALMsgQueue] -> CGenerator [CFileItem]
genDefineMsgQueueId [] = return []
genDefineMsgQueueId (mq : xmp) = do
    this_msg_queue <- genDefineMsgQueueIdLabel mq
    rest <- genDefineMsgQueueId' xmp 1
    return $ pre_cr (_define this_msg_queue (Just [show (0 :: Integer)])) : rest

    where

        genDefineMsgQueueId' :: [OSALMsgQueue] -> Integer -> CGenerator [CFileItem]
        genDefineMsgQueueId' [] _ = return []
        genDefineMsgQueueId' (mq' : xmq') value = do
            rest <- genDefineMsgQueueId' xmq' (value + 1)
            this_msg_queue <- genDefineMsgQueueIdLabel mq'
            return $ _define this_msg_queue (Just [show value]) : rest