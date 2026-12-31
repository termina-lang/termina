{-# LANGUAGE OverloadedStrings #-}

-- | The times of a platform from the files of its timing, <platform>.timing.json.
module EFP.Schedulability.MAST.Platform.Timing (
    TimeSource(..),
    timingFileName,
    platformTimes,
    readPlatformTimes
) where

import Control.Monad (filterM)
import Data.Aeson (Value(..), eitherDecode)
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Lazy as BL
import Data.List (intercalate)
import qualified Data.Text as T
import System.Directory (doesFileExist)
import System.FilePath ((</>), (<.>))

import Configuration.Configuration (LockKind(..), PlatformCost(..), platformCostName)
import EFP.Schedulability.MAST.Platform.Model

-- | Where a time of a platform comes from: its name, its file, whether it was measured or written by hand, and the
-- version of the OSAL it was measured with.
data TimeSource = TimeSource {
    sourceTime :: String,
    sourceFile :: FilePath,
    sourceMeasured :: Bool,
    sourceOsal :: Maybe String
  } deriving (Eq, Show)

-- | The file of the timing of a platform under the folder given
timingFileName :: FilePath -> String -> FilePath
timingFileName folder plt = folder </> plt <.> "timing" <.> "json"

-- | The times of a platform from the files of its timing, each one the worst value of the first file that holds it,
-- with where each comes from, or the times that no file holds. A value whose origin is manual was written by hand.
platformTimes :: [(FilePath, Value)] -> Either String (PlatformTimes, [TimeSource])
platformTimes files =
    case [ name | (name, Nothing) <- found ] of
        [] -> Right (times, [ TimeSource name file measured osal | (name, Just (_, file, measured, osal)) <- found ])
        missing -> Left ("the timing of the platform does not give " ++ intercalate ", " missing ++ ": looked in "
            ++ (if null files then "no file" else intercalate ", " (map fst files)))

  where

    unlock kind = "un" ++ platformCostName (CostLock kind)

    -- | The names of the times of a way of locking: its lock, its unlock, its alloc and its free
    lockNames kind = [platformCostName (CostLock kind), unlock kind, platformCostName (CostAlloc kind), platformCostName (CostFree kind)]

    -- | The system calls of the platforms with a model
    systemCalls = ["clock_get_uptime"]

    names = map platformCostName ([CostIsrSwitch, CostTick, CostContextSwitch, CostTimerToTask, CostInterruptToTask, CostEventReception]
            ++ map CostSystemCall systemCalls)
        ++ concatMap lockNames [minBound .. maxBound]

    found = [ (name, firstOf name files) | name <- names ]

    firstOf name candidates =
        case candidates of
            [] -> Nothing
            (file, content) : rest -> case field "values" content >>= field (K.fromString name) of
                Just value -> case field "worst" value of
                    Just (Number worst) -> Just (realToFrac worst :: Double, file,
                        textOf (field "origin" value) /= Just "manual", textOf (field "osal" value))
                    _ -> firstOf name rest
                Nothing -> firstOf name rest

    field key v = case v of
        Object o -> KM.lookup key o
        _ -> Nothing

    textOf v = case v of
        Just (String s) -> Just (T.unpack s)
        _ -> Nothing

    timeOf name = maybe 0 (\(value, _, _, _) -> value) (firstOf name files)

    time = timeOf . platformCostName

    locking kind = LockTimes {
        timeLock = time (CostLock kind),
        timeUnlock = timeOf (unlock kind),
        timeAlloc = time (CostAlloc kind),
        timeFree = time (CostFree kind)
      }

    times = PlatformTimes {
        timeInterruptSwitch = time CostIsrSwitch,
        timeTick = time CostTick,
        timeContextSwitch = time CostContextSwitch,
        timesNone = locking LockNone,
        timesIrq = locking LockIrq,
        timesMutex = locking LockMutex,
        timeTimerToTask = time CostTimerToTask,
        timeInterruptToTask = time CostInterruptToTask,
        timeEventReception = time CostEventReception,
        timeSystemCalls = [ (call, time (CostSystemCall call)) | call <- systemCalls ]
      }

-- | The times of a platform from those of the files given that exist, in their order. A file that cannot be read is
-- an error.
readPlatformTimes :: [FilePath] -> IO (Either String (PlatformTimes, [TimeSource]))
readPlatformTimes candidates = do
    files <- filterM doesFileExist candidates
    contents <- mapM (\file -> either (\e -> Left (file ++ ": " ++ e)) (Right . (,) file) . eitherDecode . BL.fromStrict <$> BS.readFile file) files
    return (sequence contents >>= platformTimes)
