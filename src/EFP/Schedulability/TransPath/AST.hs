module EFP.Schedulability.TransPath.AST
    (module EFP.Schedulability.Core.AST
    , module EFP.Schedulability.TransPath.AST) where

import EFP.Schedulability.Core.AST
import qualified Data.Map.Strict as M
import Utils.Annotations

type WCETime = Double
type TRPOperationMap a = M.Map Identifier [TRPOperation a]
type TRPStepMap a = M.Map Identifier (TRPOperation a)

-- | Worst-case execution path block
data TransPathBlock a
    = 
    TPBlockCondIf
        [TransPathBlock a] -- ^ blocks in the if block
        BlockPosition
        a
    -- | Else-if block
    | TPBlockCondElseIf
        [TransPathBlock a] -- ^ blocks in the else-if block
        BlockPosition
        a
    -- | Else block
    | TPBlockCondElse
        [TransPathBlock a] -- ^ blocks in the else block
        BlockPosition
        a
    -- | For-loop basic block
    | TPBlockForLoop
        Integer -- ^ Number of iterations
        [TransPathBlock a] -- ^ blocks in the for loop body.
        BlockPosition
        a
    -- | Match case block
    | TPBlockMatchCase
        [TransPathBlock a] -- ^ blocks in the case block
        BlockPosition
        a
    | TPBlockMemberFunctionCall 
        (TRPOperation a) -- ^ Operation being called
        BlockPosition
        a
    -- | Invoke a resource procedure
    | TPBlockProcedureInvoke 
        (TRPOperation a) -- ^ Operation being called
        BlockPosition
        a
    | TPBlockAllocBox 
        Identifier -- ^ Pool resource name
        BlockPosition
        a
    -- | Call to the free procedure of a memory allocator 
    | TPBlockFreeBox 
        Identifier -- ^ Pool resource name
        BlockPosition
        a
    | TPBlockReturn BlockPosition a
    | TPBlockReboot BlockPosition a
    | TPBlockNoReturnCall
        Identifier -- ^ Function name
        BlockPosition
        a
    | TPBlockSystemCall 
        Identifier
        BlockPosition
        a
    deriving Show

-- | How the activation of a task reaches an action.
data Arrival
    = ByEmitter -- ^ A timer or an interrupt triggers it
    | ByMessage -- ^ A message of a handler or of another task triggers it
    | ByOwnMessage -- ^ A message of the task itself triggers it, with no thread switch before it
    | ByContinue -- ^ The previous action of the task continues to it, without going through the loop of the task
    deriving (Eq, Show)

data TRPOperation a
    =
    TRPTaskOperation
        Identifier -- ^ step name
        Identifier -- ^ task name
        Identifier -- ^ action name
        Identifier -- ^ path name
        [TransPathBlock a] -- ^ Blocks in the operation
        [Identifier] -- ^ Continuation operations
        WCETime -- ^ Worst-case execution time
        Arrival -- ^ How the action is reached
        a -- ^ Annotation
    | TRPHandlerOperation
        Identifier -- ^ step name
        Identifier -- ^ handler name
        Identifier -- ^ action name
        Identifier -- ^ path name
        [TransPathBlock a] -- ^ Blocks in the operation
        [Identifier] -- ^ Continuation operations
        WCETime -- ^ Worst-case execution time
        a -- ^ Annotation
    | TRPResourceOperation
        Identifier -- ^ resource name
        Identifier -- ^ procedure/method name
        Identifier -- ^ path name
        [TransPathBlock a] -- ^ Blocks in the operation
        WCETime -- ^ Worst-case execution time
        a -- ^ Annotation
    deriving Show

instance Annotated TRPOperation where
    getAnnotation (TRPTaskOperation _ _ _ _ _ _ _ _ ann) = ann
    getAnnotation (TRPHandlerOperation _ _ _ _ _ _ _ ann) = ann
    getAnnotation (TRPResourceOperation _ _ _ _ _ ann) = ann

    updateAnnotation (TRPTaskOperation s t a p blks cont wcet arrival _) ann =
        TRPTaskOperation s t a p blks cont wcet arrival ann
    updateAnnotation (TRPHandlerOperation s h a p blks cont wcet _) ann =
        TRPHandlerOperation s h a p blks cont wcet ann
    updateAnnotation (TRPResourceOperation r m p blks wcet _) ann =
        TRPResourceOperation r m p blks wcet ann

data TransactionPath a =
    SimpleTransactionPath
        Identifier -- ^ Initial step identifier
        (TRPOperationMap a) -- ^ Map of operations
        a -- ^ Annotation
    | CondTransactionPath
        [(TInteger, Identifier, TRPOperationMap a)] -- ^ Conditional branches
        a -- ^ Annotation