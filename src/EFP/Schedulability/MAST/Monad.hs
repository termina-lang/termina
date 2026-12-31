module EFP.Schedulability.MAST.Monad where
import ControlFlow.Architecture.Types
import Semantic.Types
import Configuration.Configuration
import Control.Monad.Except
import EFP.Schedulability.MAST.Errors
import EFP.Schedulability.TransPath.AST
import EFP.Schedulability.RT.Semantic.Types
import qualified Data.Map.Strict as M
import EFP.Schedulability.MAST.AST
import EFP.Schedulability.MAST.Platform.Model
import qualified Control.Monad.State as ST
import EFP.Schedulability.RT.Semantic.AST
import EFP.Schedulability.TransPath.Types (TRPSemAnn)

type MASTProcessingResourceMap = M.Map Identifier MASTProcessingResource
type MASTOperationMap = M.Map Identifier MASTOperation
type MASTSchedulingServerMap = M.Map Identifier MASTSchedulingServer
type MASTSharedResourceMap = M.Map Identifier MASTSharedResource
type MASTTransactionMap = M.Map Identifier MASTTransaction

data MASTGenEnv = MASTGenEnv
    {
        progArch :: TerminaProgArch SemanticAnn
        , configParams :: TerminaConfig
        , envModel :: PlatformModel
        , envTimes :: PlatformTimes
        -- | The time of the dispatch of each action that a port triggers, by task class and action
        , envDispatches :: M.Map (Identifier, Identifier) NormalizedExecutionTime
        , resourceLockingMap :: ResourceLockingMap
        , stepMap :: TRPStepMap TRPSemAnn 
        , deadlinesMap :: RTDeadlineMap RTSemAnn
        , operations :: MASTOperationMap
        , schedulingServers :: MASTSchedulingServerMap
        , sharedResources :: MASTSharedResourceMap
        , transactions :: MASTTransactionMap
    }

type MASTGenMonad = ExceptT MASTGenErrors (ST.State MASTGenEnv)