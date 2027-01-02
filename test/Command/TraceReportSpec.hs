{-# LANGUAGE OverloadedStrings #-}

-- | termina trace --report-only: the runs kept are decoded again with the maps and the paths kept with each.
module Command.TraceReportSpec (spec) where

import Command.TraceRun (reportTraces)
import Command.Utils (Output(..))
import Runner.Trace (TraceHeader(..), readTraceRun, writeTraceRun)
import Utils.InstrumentationMap (ModuleMap)

import Control.Exception (SomeException, try)
import Data.Aeson (Value(..), eitherDecode, (.=))
import qualified Data.Aeson.KeyMap as KM
import qualified Data.ByteString as BS
import qualified Data.ByteString.Builder as BB
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BLC
import Data.Word (Word32)
import System.Directory
import System.FilePath
import Test.Hspec

-- | The map of the points of a module: the loop of the task of CWorker and its action work.
pointsMap :: BL.ByteString
pointsMap = BLC.pack
    "{ \"module\": \"demo\", \"stamp\": \"sha256:01\", \"termina\": \"0.8.0\", \"source\": \"src/demo.fin\", \"points\": [\
    \ { \"id\": 1, \"kind\": \"reception\", \"class\": \"CWorker\" },\
    \ { \"id\": 2, \"kind\": \"entry\", \"class\": \"CWorker\", \"member\": \"work\" },\
    \ { \"id\": 8, \"kind\": \"exit\", \"class\": \"CWorker\", \"member\": \"work\", \"start\": [39, 9], \"end\": [39, 15] },\
    \ { \"id\": 13, \"kind\": \"next-reception\", \"class\": \"CWorker\" } ] }"

-- | The paths of the module: work has a single path.
pathsFile :: BL.ByteString
pathsFile = BLC.pack
    "{ \"format\": 1, \"module\": \"demo\", \"members\": [ { \"class\": \"CWorker\", \"member\": \"work\", \"hash\": \"sha256:aa\",\
    \ \"paths\": [ { \"name\": \"path0\", \"blocks\": [] } ] } ] }"

-- | The items of a core: an UPTIME, two calibration points, and an activation of work on a thread.
items :: BS.ByteString
items = BL.toStrict . BB.toLazyByteString $ foldMap (\(time, kind, value) -> BB.word32LE (time * 16 + kind) <> BB.word32LE value)
    [ (0, 5, 0), (16, 0, 0), (26, 0, 0), (100, 2, 7), (110, 1, 3), (120, 0, 1), (150, 0, 2), (3000, 0, 8), (3050, 0, 13)
      :: (Word32, Word32, Word32) ]

-- | A project folder with a run of the application kept in it, and whether the run keeps its maps and its paths.
withRun :: Bool -> (FilePath -> FilePath -> IO a) -> IO a
withRun keepsMaps action = do
    tmp <- getTemporaryDirectory >>= canonicalizePath
    let root = tmp </> "termina-trace-report-spec"
    removePathForcibly root
    createDirectoryIfMissing True root
    maps <- either fail return (mapM eitherDecode [pointsMap] :: Either String [ModuleMap Value])
    withCurrentDirectory root $ do
        (folder, _, _) <- writeTraceRun "output" "app-rtems6-zynq7000-pynqz2-2026-12-22T10-32-05"
            [ "kind" .= ("app" :: String), "platform" .= ("rtems6-zynq7000-pynqz2" :: String)
            , "started" .= ("2026-12-22T10-32-05" :: String), "osal" .= ("0.8.1" :: String) ]
            "0.8.0" BS.empty maps (TraceHeader 1 64 1000000 10000) [(items, 0)]
        if keepsMaps
            then do
                createDirectoryIfMissing True (folder </> "map")
                createDirectoryIfMissing True (folder </> "paths")
                BL.writeFile (folder </> "map" </> "demo.json") pointsMap
                BL.writeFile (folder </> "paths" </> "demo.twcep.json") pathsFile
            else return ()
        action root folder

-- | Decodes the runs of the project again, and tells whether the command ended without an error.
report :: IO Bool
report = either (const False) (const True) <$> (try (reportTraces (Output False False)) :: IO (Either SomeException ()))

-- | The value at some keys of a JSON file, one inside another.
valueAt :: FilePath -> [KM.Key] -> IO (Maybe Value)
valueAt file keys = do
    exists <- doesFileExist file
    if not exists then return Nothing else do
        decoded <- eitherDecode . BL.fromStrict <$> BS.readFile file
        return (either (const Nothing) (\v -> foldl step (Just v) keys) decoded)

  where

    step (Just (Object o)) key = KM.lookup key o
    step _ _ = Nothing

spec :: Spec
spec = describe "termina trace --report-only" $ do
    it "reads the items of a run as they were kept" $
      withRun True (\_ folder -> fmap (fmap snd) (readTraceRun folder))
        `shouldReturn` Right (TraceHeader 1 64 1000000 10000, [(items, 0)])
    it "decodes a run with the maps and the paths kept with it and merges the times of its members" $
      withRun True (\root folder -> do
          ok <- report
          decoded <- valueAt (folder </> "decoded.json") ["members", "CWorker.work", "paths", "path0", "samples"]
          merged <- valueAt (root </> "efp" </> "demo.wcet.json")
              ["rtems6-zynq7000-pynqz2", "members", "CWorker", "work", "path0", "run"]
          osal <- valueAt (root </> "efp" </> "demo.wcet.json")
              ["rtems6-zynq7000-pynqz2", "members", "CWorker", "work", "path0", "osal"]
          return (ok, decoded, merged, osal))
        `shouldReturn` (True, Just (Number 1), Just (String "app-rtems6-zynq7000-pynqz2-2026-12-22T10-32-05"), Just (String "0.8.1"))
    it "leaves a run that keeps no maps when the build has none of its own" $
      withRun False (\root folder -> do
          ok <- report
          decoded <- doesFileExist (folder </> "decoded.json")
          merged <- doesFileExist (root </> "efp" </> "demo.wcet.json")
          return (ok, decoded, merged))
        `shouldReturn` (True, False, False)
