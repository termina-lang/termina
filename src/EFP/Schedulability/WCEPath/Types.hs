module EFP.Schedulability.WCEPath.Types where

import Utils.Annotations
import qualified Data.Map.Strict as M
import EFP.Schedulability.WCEPath.AST

-- | The annotation of a path and of its blocks, with their location in the source.
data WCEPSemAnn =
    WCEPBlock Location
    | WCEPPathTy Location
    deriving Show

instance Located WCEPSemAnn where
    getLocation (WCEPBlock loc) = loc
    getLocation (WCEPPathTy loc) = loc

    updateLocation (WCEPBlock _) loc = WCEPBlock loc
    updateLocation (WCEPPathTy _) loc = WCEPPathTy loc

type WCEPathMap a = M.Map (Identifier, Identifier) (M.Map Identifier (WCEPath a))
