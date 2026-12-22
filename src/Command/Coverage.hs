-- | termina coverage: runs the application or the tests built with the
-- coverage, and writes the report from every result that matches the build.
module Command.Coverage (
    coverageCmdArgsParser, coverageCommand, CoverageCmdArgs
) where

import Command.Build (BuildCmdArgs(..), Selection(..), announce, buildDeployment, nothingSelected, runSelectionParser, selectDeployments,
    selectedDeployments, selectedTest)
import Command.Provenance (terminaVersion)
import Command.Run (ApplicationRun(..), runApplication, timeoutParser)
import Command.Test (TestOptions(..), TestRun(..), modeOf, runTests, testOptionsGiven, testOptionsParser)
import Command.Utils
import Configuration.Configuration
import Configuration.Manifest (Deployment(..), instrumentationConfigFor)
import Configuration.Platform (Platform(..))
import Runner.Coverage (coverageArrays, readDumps, readMaps, writeAppResult, writeTestResult)
import Runner.Servers (ServerOptions, serverOptionsGiven, serverOptionsParser)

import Control.Monad (forM_, when)
import Data.List (intercalate)
import Data.Maybe (isJust)
import qualified Data.Text as T
import qualified Options.Applicative as O
import System.Directory (doesDirectoryExist)
import System.FilePath ((</>))
import System.Info (os)

data CoverageCmdArgs =
    CoverageCmdArgs
        Selection -- ^ The application, a test or every test
        TestOptions
        (Maybe ProjectProfile) -- ^ Profile of what runs
        (Maybe Integer) -- ^ Seconds after which the application stops
        Bool -- ^ Run the binary of posix-gcc without the coverage under gdb
        ServerOptions
        Bool -- ^ Fail instead of fetching the dependencies
        Bool -- ^ Instrument also the modules of the dependencies
        Bool -- ^ Only write the report again
        Bool -- ^ Only build with the coverage
        (Maybe FilePath) -- ^ The folder of the flags dumped outside the command
    deriving Show

coverageCmdArgsParser :: O.Parser CoverageCmdArgs
coverageCmdArgsParser = CoverageCmdArgs
    <$> runSelectionParser
    <*> testOptionsParser
    <*> O.optional (O.option (O.eitherReader readProfile)
          ( O.long "profile" <> O.metavar "debug|release"
          <> O.help "Profile of what runs (default: the one of the application, debug for the tests of a library)"))
    <*> timeoutParser
    <*> O.switch (O.long "with-gdb"
        <> O.help "On posix-gcc, run also the binary without coverage under gdb")
    <*> serverOptionsParser
    <*> O.switch (O.long "offline"
        <> O.help "Fail instead of fetching when termina.lock does not match termina.yaml")
    <*> O.switch (O.long "include-deps"
        <> O.help "Instrument also the modules of the dependencies")
    <*> O.switch (O.long "report-only"
        <> O.help "Write the report again from the results in output/coverage/runs, without building nor running")
    <*> O.switch (O.long "build-only"
        <> O.help "Build with coverage in output/coverage, without running, with the GDB scripts that clear and dump the flags")
    <*> O.optional (O.strOption
          ( O.long "record" <> O.metavar "FOLDER"
          <> O.help "Take the flags that the dump.gdb of the build dumped to FOLDER as a run, without building nor running"))

-- | Runs the application or the tests with the coverage, builds them, or writes the report again
coverageCommand :: Output -> CoverageCmdArgs -> IO ()
coverageCommand console (CoverageCmdArgs selection options mProfile seconds withGdb servers offline withDeps reportOnly buildOnly mRecord)
    | reportOnly = refuseOptions console "--report-only"
        (given ++ [ "--build-only" | buildOnly ] ++ [ "--record" | isJust mRecord ] ++ [ "--test or --tests" | notApplication ])
        >> report
    | Just folder <- mRecord = refuseOptions console "--record"
        (filter (`notElem` ["--platform", "--profile"]) given ++ [ "--build-only" | buildOnly ] ++ [ "--tests" | isEveryTest ])
        >> record folder
    | buildOnly = refuseOptions console "--build-only" (filter (`notElem` ["--platform", "--profile", "--offline", "--include-deps"]) given)
        >> buildWithScripts
    | otherwise = refuseMachO >> case selection of
        SelectApp -> do
            refuseOptions console "the application" (givenOptions (testOptionsGiven options))
            runApplication console (ApplicationRun instr mProfile offline seconds withGdb servers)
        _ -> do
            refuseOptions console "the tests" (filter (== "--timeout") given)
            either (cannotRun console)
                (runTests console . TestRun (selectedTest selection) mPlatform mProfile withGdb servers offline instr)
                (modeOf (selectedTest selection) options Nothing offline)

  where

    instr = if withDeps then CoverageWithDeps else Coverage

    mPlatform = optionPlatform options

    -- | The names of the options given
    given = givenOptions (testOptionsGiven options ++
        [ (isJust mProfile, "--profile"), (isJust seconds, "--timeout"), (withGdb, "--with-gdb") ]
        ++ serverOptionsGiven servers ++ [ (offline, "--offline"), (withDeps, "--include-deps") ])

    notApplication = case selection of { SelectApp -> False; _ -> True }

    isEveryTest = case selection of { SelectTests -> True; _ -> False }

    -- | Builds the selected deployments with coverage and says where the GDB scripts of each are
    buildWithScripts = do
        let args = BuildCmdArgs False Nothing selection mPlatform mProfile offline instr
        (project, deployments) <- selectedDeployments console args
        forM_ deployments $ \deployment -> do
            announce console deployments ("Building " ++ deploymentLabel deployment)
            _ <- buildDeployment console args project deployment
            putStrLn (infoMessage console ("The GDB scripts of " ++ deploymentLabel deployment ++ " are in "
                ++ (outputFolder (deploymentConfig deployment) </> "gdb")))

    -- | Stops on macOS when posix-gcc is among the selected deployments
    refuseMachO = when (os == "darwin") $ do
        manifest <- loadManifest projectRoot >>= either (dieWithFirstError console) return
        deployments <- either (cannotRun console) return (selectDeployments manifest selection mPlatform mProfile)
        when (POSIXGCC `elem` map deploymentPlatform deployments) $
            cannotRun console ("termina coverage cannot run " ++ show POSIXGCC ++ " on macOS: run it in the container, or choose a board with --platform")

    -- | A run from the flags dumped to a folder, on the build with the coverage of one platform
    record folder = do
        manifest <- loadManifest projectRoot >>= either (dieWithFirstError console) return
        deployments <- either (cannotRun console) return (selectDeployments manifest selection mPlatform mProfile)
        deployment <- case deployments of
            [d] -> return d
            [] -> cannotRun console (nothingSelected manifest selection mPlatform)
            ds -> cannotRun console ("--record takes the flags of one platform, and the test has "
                ++ intercalate ", " (map (show . deploymentPlatform) ds) ++ "; choose one with --platform")
        let config = instrumentationConfigFor instr (deploymentConfig deployment)
        maps <- readMaps (outputFolder config) >>= either (cannotRun console) return
        dumps <- readDumps folder (coverageArrays maps) >>= either (cannotRun console) return
        when (null dumps) $ cannotRun console (folder ++ " has no coverage dump of " ++ outputFolder config)
        now <- timestamp
        file <- case selection of
            SelectApp -> writeAppResult outputFolderName (show (deploymentPlatform deployment)) now now "recorded" Nothing maps dumps
            _ -> writeTestResult outputFolderName (T.unpack (name config)) (T.unpack (platform config)) now now "recorded" maps dumps
        putStrLn (infoMessage console ("The coverage of the record is in " ++ file))
        report

    report = do
        let runs = outputFolderName </> "coverage" </> "runs"
        found <- doesDirectoryExist runs
        if not found
            then cannotRun console ("there are no coverage results in " ++ runs)
            else writeCoverageReport console terminaVersion
