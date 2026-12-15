{-# LANGUAGE OverloadedStrings #-}

module ControlFlow.BoxUsage.Types where
import Utils.Annotations
import Utils.Printer

-- | What the rest of the body, walked backwards, asks of an option-box at a
-- point: that it is assigned before it is consumed (Allocated), so that it
-- holds no box here, or that it is consumed before it is assigned (Moved), so
-- that it has a value here; Defined once its declaration is reached.
data MVars
  = Defined Location
  | Allocated Location
  | Moved Location
  deriving (Show)

instance Located MVars where
  getLocation (Defined loc) = loc
  getLocation (Allocated loc) = loc
  getLocation (Moved loc) = loc

  updateLocation (Defined _) loc = Defined loc
  updateLocation (Allocated _) loc = Allocated loc
  updateLocation (Moved _) loc = Moved loc

sameState :: MVars -> MVars -> Bool
sameState (Defined _) (Defined _) = True
sameState (Allocated _) (Allocated _) = True
sameState (Moved _) (Moved _) = True
sameState _ _ = False

isAllocated :: MVars -> Bool
isAllocated (Allocated _) = True
isAllocated _ = False

instance ShowText MVars where
    showText (Defined _) = "defined"
    showText (Allocated _) = "assigned"
    showText (Moved _) = "consumed"