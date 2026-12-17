module EFP.Schedulability.WCET.Types where

import Utils.Annotations
import qualified Data.Map.Strict as M
import EFP.Schedulability.WCET.AST

newtype WCETSemAnn = WCETTy Location
    deriving Show

instance Located WCETSemAnn where
    getLocation (WCETTy loc) = loc
    updateLocation (WCETTy _) loc = WCETTy loc

type WCETimesMap a = M.Map Identifier (M.Map (Identifier, Identifier) (M.Map Identifier (TransactionalWCET a)))
