module EFP.Schedulability.WCET.AST
    (module EFP.Schedulability.WCET.AST
    , module EFP.Schedulability.Core.AST) where

import EFP.Schedulability.Core.AST

data TransactionalWCET a
    = TransactionalWCET
        Identifier -- ^ class name
        Identifier -- ^ action/procedure name
        Identifier -- ^ path name
        Double -- ^ WCET, in seconds
        (Maybe String) -- ^ hash of the code of the member the value was taken on
        a -- ^ annotation
    deriving Show

data WCETPlatformAssignment a
    = WCETPlatformAssignment
        Identifier -- ^ platform name
        [TransactionalWCET a] -- ^ WCETs assigned to this platform
        a -- ^ annotation
    deriving Show
