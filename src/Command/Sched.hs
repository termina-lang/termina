{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE BangPatterns #-}

module Command.Sched (
    schedCmdArgsParser, schedCommand, SchedCmdArgs, MASTModelReduction(..), selectEvents
) where

import Configuration.Configuration
import Command.Utils
import Command.Types

import qualified Options.Applicative as O
import Control.Monad
import Control.Concurrent.STM
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import System.FilePath
import System.Exit
import System.Directory
import Parser.Errors
import Text.Parsec (runParser)
import qualified Data.Map.Strict as M
import Modules.Modules
import Utils.Errors
import Utils.Annotations
import Text.Parsec.Error
import qualified Data.ByteString as BS
import qualified Data.Text.Encoding as TE
import Command.Build (CheckedDeployment(..), checkDeployment)
import Command.Pipeline (CheckedModules(..))
import Command.Dependencies (Fetching(..), FetchingCommand(..))
import Command.Project (Dependencies(..), loadProject)
import Command.Sources (LoadedProject(..))
import Configuration.Manifest (Deployment(..), appDeployment)
import EFP.Schedulability.WCEPath.Model (MemberPaths(..), pathsMap, projectPaths)
import Semantic.Types
import EFP.Schedulability.WCEPath.Types
import ControlFlow.Architecture.Types
import EFP.Schedulability.WCET.AST (TransactionalWCET(..))
import EFP.Schedulability.WCET.Parsing (DispatchTime(..), readDispatchTimes, readWCETFile, wcetFileName)
import EFP.Schedulability.WCET.TypeChecking
import EFP.Schedulability.WCET.Types
import Options.Applicative
import EFP.Schedulability.RT.Parsing (terminaRTParser)
import EFP.Schedulability.RT.TypeChecking
import EFP.Schedulability.RT.Semantic.Types
import EFP.Schedulability.RT.Semantic.AST
import EFP.Schedulability.RT.Flatten
import EFP.Schedulability.TransPath.Generator (runTransPathGenerator)
import EFP.Schedulability.TransPath.Types
import EFP.Schedulability.TransPath.AST
import EFP.Schedulability.TransPath.PlantUML
import Extras.PlantUML.Printer
import Text.Printf
import EFP.Schedulability.RT.Printer
import EFP.Schedulability.MAST.Generator
import EFP.Schedulability.MAST.Platform (platformModel)
import EFP.Schedulability.MAST.Platform.Model (PlatformTimes)
import EFP.Schedulability.MAST.Platform.Timing (TimeSource(..), readPlatformTimes, timingFileName)
import Command.Provenance (readOsalVersion)
import Configuration.Platform (checkPlatform)
import Data.Maybe (fromMaybe, isJust, isNothing)
import System.Environment (lookupEnv)
import EFP.Schedulability.MAST.Printer
import EFP.Schedulability.TransPath.Utils
import Control.Concurrent.Async
import System.Process
import Control.Concurrent
import Control.Exception
import System.IO.Temp
import System.IO
import Data.Time
import EFP.Schedulability.MAST.AST
import System.IO.Error
import qualified Data.List as L

data MASTModelReduction =
    NoReduction
    | GroupOperations
    | MergeOperations
    deriving (Show, Eq)

-- | Data type for the "sched" command arguments
data SchedCmdArgs =
    SchedCmdArgs
        FilePath -- ^ Path to the RT model file
        Bool -- ^ Verbose mode
        Bool -- ^ Generate PlantUML diagrams
        Bool -- ^ Write intermediate RT model
        Bool -- ^ Write MAST models
        MASTModelReduction
    deriving (Show,Eq)

parseReduction :: String -> Either String MASTModelReduction
parseReduction "none" = Right NoReduction
parseReduction "group" = Right GroupOperations
parseReduction "merge" = Right MergeOperations
parseReduction _ = Left "Invalid reduction option"

-- | Parser for the "sched" command arguments
schedCmdArgsParser :: O.Parser SchedCmdArgs
schedCmdArgsParser = SchedCmdArgs
    <$> argument str (metavar "RT_MODEL_FILE"
        <> help "Path to the RT model file")
    <*> O.switch (O.long "verbose"
        <> O.short 'v'
        <> O.help "Enable verbose mode")
    <*> O.switch (O.long "gen-plantuml"
        <> O.help "Generate PlantUML diagrams for the transactional worst-case execution paths")
    <*> O.switch (O.long "write-intermediate-rt"
        <> O.help "Write intermediate RT model after type checking and flattening")
    <*> O.switch (O.long "write-mast-models"
        <> O.help "Write MAST models for all generated scheduling scenarios")
    <*> O.option (O.eitherReader parseReduction)
         (O.long "reduction"
         <> O.short 'r'
         <> O.value NoReduction
         <> O.showDefaultWith (const "none")
         <> O.help "Specify the type of reduction to apply (none, group, merge)")

loadRTModule :: Output -> FilePath -> IO ParsedRTModule
loadRTModule console rtModelFile = do
  -- | Check RT model file extension
  when (takeExtension rtModelFile /= ".rt") $
      dieWithError console $ "RT model file must have .rt extension"
  -- | Check that RT model file exists
  sourceFileExists <- doesFileExist rtModelFile
  unless sourceFileExists (dieWithError console $ "RT model file \"" ++ rtModelFile ++ "\" does not exist")
  src_code <- TE.decodeUtf8 <$> BS.readFile rtModelFile
  -- parse it
  case runParser terminaRTParser rtModelFile rtModelFile (T.unpack src_code) of
    Left err ->
      let pErr = annotateError (Position rtModelFile (errorPos err) (errorPos err)) (EParseError err)
          fileMap = M.singleton rtModelFile src_code
      in
      dieWithReport (toText (outputColor console) pErr fileMap)
    Right term -> return $ TerminaModuleData rtModelFile rtModelFile [] [] src_code Nothing (ParsingRTData term)

typeRTModule :: Output
  -> TerminaProgArch SemanticAnn
  -> WCEPathMap WCEPSemAnn
  -> LoweredProject
  -> ParsedRTModule -> IO TypedRTModule
typeRTModule console arch trPathMap loweredProject rtModule = do
  let result = runRTTypeChecking arch trPathMap (parsedRTAST . metadata $ rtModule)
  case result of
    (Left err) ->
      -- | Create the source files map. This map will be used to obtain the source files that
      -- will be feed to the error pretty printer. The source files map must use as key the
      -- path of the source file and as element the text of the source file.
      let fileMap = M.singleton (fullPath rtModule) (sourcecode rtModule)
          sourceFilesMap =
            M.foldrWithKey (\_ item prevmap -> M.insert (fullPath item) (sourcecode item) prevmap)
                fileMap loweredProject in
      dieWithReport (toText (outputColor console) err sourceFilesMap)
    (Right tyElems) -> return $ TerminaModuleData
        (qualifiedName rtModule)
        (fullPath rtModule)
        []
        []
        (sourcecode rtModule)
        Nothing
        (SemanticRTData tyElems)

flattenRTModule :: Output
  -> TerminaProgArch SemanticAnn
  -> WCEPathMap WCEPSemAnn
  -> TypedRTModule -> IO (RTTransactionMap RTSemAnn, RTSituationMap RTSemAnn)
flattenRTModule console arch wcepMap rtModule = do
    let flattenResult = runFlattenModule arch wcepMap (typedRTAST . metadata $ rtModule)
    case flattenResult of
        Left err ->
            -- | Create the source files map. This map will be used to obtain the source files that
            -- will be feed to the error pretty printer. The source files map must use as key the
            -- path of the source file and as element the text of the source file.
            let fileMap = M.singleton (fullPath rtModule) (sourcecode rtModule) in
            dieWithReport (toText (outputColor console) err fileMap)
        Right result -> return result

genTransPath :: Output
  -> TypedRTModule
  -> LoweredProject
  -> TerminaProgArch SemanticAnn
  -> TerminaConfig
  -> PlatformTimes
  -> WCEPathMap WCEPSemAnn
  -> WCETimesMap WCETSemAnn
  -> RTElement RTSemAnn -> IO (TransactionPath TRPSemAnn)
genTransPath console rtModule loweredProject arch config times wcepMap wcetMap transaction = do
    let transPathResult = runTransPathGenerator arch config times wcepMap wcetMap transaction
    case transPathResult of
        Left err ->
            -- | Create the source files map. This map will be used to obtain the source files that
            -- will be feed to the error pretty printer. The source files map must use as key the
            -- path of the source file and as element the text of the source file.
            let fileMap = M.singleton (fullPath rtModule) (sourcecode rtModule)
                sourceFilesMap =
                  M.foldrWithKey (\_ item prevmap -> M.insert (fullPath item) (sourcecode item) prevmap)
                      fileMap loweredProject in
            dieWithReport (toText (outputColor console) err sourceFilesMap)
        Right trPaths -> return trPaths

-- | Loads the file of the worst-case execution times of each module that has one.
loadWCETModules
  :: Output
  -> LoweredProject
    -> FilePath
  -> IO WCETProject
loadWCETModules console loweredProject efpPath = do
  foldM loadWCETModules' M.empty (M.elems loweredProject)

  where

  loadWCETModules' :: WCETProject
    -- Module whose worst-case execution times are being loaded
    -> BasicBlocksModule
    -> IO WCETProject
  loadWCETModules' fsLoaded bbModule = do
    let fullP = wcetFileName efpPath (qualifiedName bbModule)
        filePath = qualifiedName bbModule
    sourceFileExists <- doesFileExist fullP
    if not sourceFileExists
      then return fsLoaded
      else do
        src_code <- TE.decodeUtf8 <$> BS.readFile fullP
        case readWCETFile filePath fullP src_code of
          Left err -> dieWithError console err
          Right term -> pure $ M.insert filePath (TerminaModuleData filePath fullP [] [] src_code Nothing (WCETData term)) fsLoaded

-- | Type check the transactional worst-case execution paths of the project modules
typeWCETModules :: Output
  -> TerminaProgArch SemanticAnn
  -> WCEPathMap WCEPSemAnn
  -> LoweredProject
  -> WCETProject
  -> IO (WCETimesMap WCETSemAnn)
typeWCETModules console arch wcepMap loweredProject wcetProject =
  foldM typeWCETModules' M.empty (M.elems wcetProject)

  where

    typeWCETModules' :: WCETimesMap WCETSemAnn -> WCETModule -> IO (WCETimesMap WCETSemAnn)
    typeWCETModules' wcetTimesMap wcetModule = do
      let result = runWCETTypeChecking arch wcepMap wcetTimesMap (wcetAST . metadata $ wcetModule)
      case result of
        (Left err) ->
          -- | Create the source files map. This map will be used to obtain the source files that
          -- will be feed to the error pretty printer. The source files map must use as key the
          -- path of the source file and as element the text of the source file.
          let sourceFilesMap =
                M.foldrWithKey (\_ item prevmap -> M.insert (fullPath item) (sourcecode item) prevmap)
                    M.empty loweredProject
              pathFilesMap =
                M.foldrWithKey (\_ item prevmap -> M.insert (fullPath item) (sourcecode item) prevmap)
                    sourceFilesMap wcetProject in
          dieWithReport (toText (outputColor console) err pathFilesMap)
        (Right newMap) -> return newMap

-- | The paths of the project, named after its files of paths, and the hash of each member.
loadWCEPaths :: Output -> ElaboratedProject -> FilePath -> IO (WCEPathMap WCEPSemAnn, M.Map (Identifier, Identifier) String)
loadWCEPaths console elaboratedProject efpPath = do
  result <- projectPaths efpPath [ (qualifiedName m, elaboratedAST (metadata m)) | m <- M.elems elaboratedProject ]
  case result of
    Left err -> dieWithError console err
    Right named -> return (pathsMap named,
      M.fromList [ ((memberClass m, memberName m), memberHash m) | (_, members) <- named, m <- members ])

-- | Warns of each time taken on other code, and counts the times with no hash.
warnStaleTimes :: Output -> M.Map (Identifier, Identifier) String -> WCETimesMap WCETSemAnn -> IO ()
warnStaleTimes console hashes wcetMap = do
  let times = [ (plt, t) | (plt, members) <- M.toList wcetMap, paths <- M.elems members, t <- M.elems paths ]
      unknown = length [ () | (_, TransactionalWCET _ _ _ _ Nothing _) <- times ]
  forM_ times $ \(plt, TransactionalWCET cls member path _ hash _) ->
    case hash of
      Just h | Just h /= M.lookup (cls, member) hashes ->
        putStrLn . warnMessage console $ "the time of " ++ cls ++ "::" ++ member ++ "::" ++ path ++
          " on " ++ plt ++ " was taken on another version of the code of the member"
      _ -> return ()
  when (unknown > 0) $
    putStrLn . warnMessage console $ show unknown ++ " of " ++ show (length times) ++
      " times have no hash of the code they were taken on"

-- | The time of the dispatch of each action on the platform of the project, by task class and action, from the files
-- of the times of the modules. Warns of each dispatch taken on other code of its action.
loadDispatchTimes :: Output -> TerminaConfig -> M.Map (Identifier, Identifier) String -> WCETProject
  -> IO (M.Map (Identifier, Identifier) Double)
loadDispatchTimes console config hashes wcetProject = do
  let pltName = T.unpack (platform config)
  dispatches <- fmap concat . forM (M.elems wcetProject) $ \wcetModule ->
    either (dieWithError console) return (readDispatchTimes (fullPath wcetModule) (sourcecode wcetModule))
  let ours = filter ((== pltName) . dispatchPlatform) dispatches
  forM_ ours $ \d ->
    when (isJust (dispatchHash d) && dispatchHash d /= M.lookup (dispatchClass d, dispatchAction d) hashes) $
      putStrLn . warnMessage console $ "the dispatch of " ++ dispatchClass d ++ "::" ++ dispatchAction d ++
        " on " ++ pltName ++ " was taken on another version of the code of the action"
  return (M.fromList [ ((dispatchClass d, dispatchAction d), dispatchValue d) | d <- ours ])

genPlantUMLModels :: Output -> MASTModelReduction -> TerminaConfig -> RTSituationMap RTSemAnn -> TransPathMap TRPSemAnn -> IO ()
genPlantUMLModels console reduction config sitMap trPathMap = do
  let destinationPath = outputFolder config </> efpFolder config
  forM_ (M.elems sitMap) $ \case
    RTSituation situationName evMap (RTSitTy _) -> do
      let base = destinationPath </> situationName 
      pickedEvents <- concat <$> mapM (genPickedEvents console reduction trPathMap) (M.elems evMap) 
      mapM_ (genPlantUMLModelForTransaction base) pickedEvents
    _ -> dieWithError console "Unexpected RT element when generating PlantUML diagrams for transactional paths"

genPlantUMLModelForTransaction :: FilePath -> SelectedEvent TRPSemAnn -> IO ()
genPlantUMLModelForTransaction base (SelectedEventBursty _ _ transactionId initialStep stMap _ _ _) = do
  let result = runPlantUMLGenerator transactionId initialStep stMap
  case result of
    Left err ->
      dieWithReport err
    Right diagram -> do
      let targetFile = base </> "plantuml" </> transactionId <.> "plantuml"
      createDirectoryIfMissing True (takeDirectory targetFile)
      TIO.writeFile targetFile (runPlantUMLPrinter diagram)
genPlantUMLModelForTransaction base (SelectedEventPeriodic _ _ transactionId initialStep stMap _) = do
  let result = runPlantUMLGenerator transactionId initialStep stMap
  case result of
    Left err ->
      dieWithReport err
    Right diagram -> do
      let targetFile = base </> "plantuml" </> transactionId <.> "plantuml"
      createDirectoryIfMissing True (takeDirectory targetFile)
      TIO.writeFile targetFile (runPlantUMLPrinter diagram)

writeIntermediateRTModel :: FilePath
  -> TerminaConfig
  -> RTTransactionMap RTSemAnn
  -> RTSituationMap RTSemAnn
  -> IO ()
writeIntermediateRTModel rtModelFile config flatTrMap sitMap = do
    let destinationPath = outputFolder config </> efpFolder config
        targetFile = destinationPath </> "flat__" ++ takeBaseName rtModelFile <.> "rt"
    createDirectoryIfMissing True (takeDirectory targetFile)
    TIO.writeFile targetFile (runRTPrinter (M.elems flatTrMap ++ M.elems sitMap))

-- | The events selected for an event of a situation, one for each combination of the paths of the steps of its
-- transaction after the reduction, with the number of combinations before and after it.
selectEvents ::MASTModelReduction -> TransPathMap TRPSemAnn -> RTEvent RTSemAnn -> Either String (Int, Int, [SelectedEvent TRPSemAnn])
selectEvents reduction trPathMap event =
  case M.lookup transactionId trPathMap of
    Just (SimpleTransactionPath initialStep opMap _) ->
      let finalOpMap = case reduction of
            NoReduction -> opMap
            GroupOperations -> groupOperations <$> opMap
            MergeOperations -> mergeOperations <$> opMap
          picked = product (map length (M.elems finalOpMap))
          width = length (show (max 0 (picked - 1)))
          named idx = transactionId ++ "__" ++ printf "%0*d" width idx
      in Right (product (map length (M.elems opMap)), picked,
                zipWith (selected initialStep . named) [0 :: Integer ..] (sequenceA finalOpMap))
    Just _ -> Left ("Invalid transactional path for transaction " ++ transactionId ++ " when generating picked events")
    Nothing -> Left ("No transactional path found for transaction " ++ transactionId ++ " when generating picked events")

  where

    transactionId = case event of
      RTEventBursty _ _ trId _ _ _ _ -> trId
      RTEventPeriodic _ _ trId _ _ -> trId

    selected initialStep trName stMap = case event of
      RTEventBursty eventId emitterId _ interval (TInteger arrivals _) deadlines _ ->
        SelectedEventBursty eventId emitterId trName initialStep stMap interval arrivals deadlines
      RTEventPeriodic eventId emitterId _ deadlines _ ->
        SelectedEventPeriodic eventId emitterId trName initialStep stMap deadlines

genPickedEvents :: Output
  -> MASTModelReduction
  -> TransPathMap TRPSemAnn
  -> RTEvent RTSemAnn
  -> IO [SelectedEvent TRPSemAnn]
genPickedEvents console reduction trPathMap event =
  case selectEvents reduction trPathMap event of
    Left err -> dieWithError console err
    Right (totalEvents, picked, events) -> do
      let transactionId = case event of
            RTEventBursty _ _ trId _ _ _ _ -> trId
            RTEventPeriodic _ _ trId _ _ -> trId
          reductionMsg = case reduction of
            NoReduction -> ""
            _ -> ", after reduction: " ++ show picked
      putStrLn $ "Generating picked events for transaction " ++ transactionId ++ " -> total combinations: " ++ show totalEvents ++ reductionMsg
      return events

-- | The times of the platform of the project, from the files of its timing: the one of the project before the one of
-- the tests of costs of the OSAL.
loadPlatformTimes :: Output -> TerminaConfig -> IO PlatformTimes
loadPlatformTimes console config = do
  let pltName = T.unpack (platform config)
  plt <- maybe (dieWithError console ("unknown platform " ++ pltName)) return (checkPlatform pltName)
  when (isNothing (platformModel plt)) $
    dieWithError console ("the platform " ++ pltName ++ " has no model for the schedulability analysis")
  osalDir <- fromMaybe "/opt/termina/osal" <$> lookupEnv "TERMINA_OSAL_DIR"
  result <- readPlatformTimes
    [ timingFileName (efpFolder config) pltName
    , timingFileName (osalDir </> "tests" </> "costs" </> efpFolderName) pltName ]
  case result of
    Left err -> dieWithError console err
    Right (times, sources) -> do
      installed <- readOsalVersion osalDir
      forM_ (L.nub (map sourceFile sources)) $ \file -> do
        putStrLn (infoMessage console ("The times of the platform come from " ++ file))
        let estimated = length [ () | source <- sources, sourceFile source == file, not (sourceMeasured source) ]
        when (estimated > 0) $
          putStrLn (warnMessage console (show estimated ++ " times of the platform in " ++ file ++ " are written by hand and not measured"))
      forM_ (filter sourceMeasured sources) $ \source ->
        when (isJust installed && sourceOsal source /= installed) $
          putStrLn (warnMessage console ("the time " ++ sourceTime source ++ " of the platform was measured with the OSAL "
            ++ fromMaybe "of an unknown version" (sourceOsal source) ++ ", and the OSAL of " ++ osalDir ++ " is the "
            ++ fromMaybe "" installed))
      return times

writeMASTModels :: Output -> MASTModelReduction -> TerminaConfig -> PlatformTimes -> M.Map (Identifier, Identifier) Double
  -> TerminaProgArch SemanticAnn -> RTSituationMap RTSemAnn -> TransPathMap TRPSemAnn -> IO ()
writeMASTModels console reduction config times dispatches arch sitMap trPathMap = do
  let destinationPath = outputFolder config </> efpFolder config
  forM_ (M.elems sitMap) $ \case
    RTSituation situationName evMap (RTSitTy _) -> do
      let base = destinationPath </> situationName
      pickedEvents <- mapM (genPickedEvents console reduction trPathMap) (M.elems evMap)
      let numPickedEvents = numCombos pickedEvents
          width_pickedEvents = length (show (max 0 (numPickedEvents - 1)))
      putStrLn . infoMessage console $ "Generating scheduling models for situation " ++ situationName
        ++ " -> event combinations: " ++ show numPickedEvents
      zipWithM_ (\peList modelName ->
        let result = runMASTModelGenerator config times dispatches arch modelName peList in
        case result of
          Left err -> dieWithReport (toText (outputColor console) err M.empty)
          Right model -> do
            let targetFile = base </> modelName <.> "mast"
            createDirectoryIfMissing True (takeDirectory targetFile)
            TIO.writeFile targetFile (runMASTPrinter model))
        (sequenceA pickedEvents) [situationName ++ "__" ++ printf "%0*d" width_pickedEvents idx | idx <- [(0 :: Integer) ..]]
    _ -> dieWithError console "Unexpected RT element when generating MAST models for transactional paths"

fmtSec :: Double -> String
fmtSec s =
  if isInfinite s
    then "?"
    else
      case (s < 60, s < 3600) of
        (True, _) -> printf "%.0fs" s
        (_, True) ->
          let m = floor (s/60) :: Int
              r = s - fromIntegral (m*60)
          in printf "%dm%.0fs" m r
        _ ->
          let h = floor (s/3600) :: Int
              r1 = s - fromIntegral (h*3600)
              m = floor (r1/60) :: Int
              r2 = r1 - fromIntegral (m*60)
          in printf "%dh%dm%.0fs" h m r2

-- Total number of combinations of sequenceA pickedEvents, without enumerating.
numCombos :: [[a]] -> Int
numCombos = product . map length

--------------------------------------------------------------------------------
-- Core: streaming producer + bounded worker pool
--------------------------------------------------------------------------------

-- A job is either "work" or "stop".
data Job a = Job !Int !a | Stop

runMASTAnalyzer :: Output -> FilePath -> String -> MASTModel -> IO ()
runMASTAnalyzer console base modelName model = do
  let mastText = runMASTPrinter model

  -- temp file + mast-analysis
  withSystemTempFile "tmp.mast" $ \tmpPath h -> do
    TIO.hPutStr h mastText
    hFlush h

    let cmd  = "mast_analysis"   -- or "mast-analysis" depending on your binary name
        args = ["default", tmpPath]

    eRes <- try (readProcessWithExitCode cmd args "")  -- :: IO (Either IOException (ExitCode,String,String))

    case eRes of
      Left ioex -> do
        dieWithError console $ if isDoesNotExistError ioex
          then "Cannot run " ++ cmd ++ " (command not found). Is it in your PATH?"
          else "Failed to start " ++ cmd ++ ": " ++ show ioex

      Right (ec, out, err) ->
        case ec of
          ExitSuccess ->
            if isSchedulable out
            then
              -- OK: schedulable
              pure ()
            else do
              -- NOT schedulable
              let targetFile = base </> modelName <.> "mast"
              createDirectoryIfMissing True (takeDirectory targetFile)
              TIO.writeFile targetFile mastText

              dieWithError console $ "System NOT schedulable for " ++ modelName
                ++ " (mast-analysis completed but did not end with DONE).\n" ++ out
          ExitFailure code -> do
            -- Optional: keep failing model for debugging
            let targetFile = base </> modelName <.> "mast"
            createDirectoryIfMissing True (takeDirectory targetFile)
            TIO.writeFile targetFile mastText

            dieWithError console $ "Error when running MAST for " ++ modelName ++ " (exit " ++ show code ++ ")."
              ++ concat ["\n" ++ text | text <- [err, out], not (null text)]
  
  where

    isSchedulable :: String -> Bool
    isSchedulable out =
      case L.dropWhileEnd null (lines out) of
        []   -> False
        xs   -> last xs == "Final analysis status: DONE"

genMASTModels
  ::
  Output
  -> MASTModelReduction
  -> TerminaConfig
  -> PlatformTimes
  -> M.Map (Identifier, Identifier) Double
  -> TerminaProgArch SemanticAnn
  -> RTSituationMap RTSemAnn
  -> TransPathMap TRPSemAnn
  -> IO ()
genMASTModels console reduction config times dispatches arch sitMap trPathMap = do
  let destinationPath = outputFolder config </> efpFolder config

  forM_ (M.elems sitMap) $ \case
    RTSituation situationName evMap (RTSitTy _) -> do
      let base = destinationPath </> situationName

      pickedEvents <- mapM (genPickedEvents console reduction trPathMap) (M.elems evMap)
      let total = numCombos pickedEvents
          width = length (show (max 0 (total - 1)))
          parN   = min 4 total
          qBound = 16 * parN

      TIO.putStrLn $
        T.pack (tagged console Reference "[info]") <> ": Analyzing scheduling models for situation "
        <> T.pack situationName
        <> " -> event combinations: " <> T.pack (show total)
        <> ", number of workers: " <> T.pack (show parN)

      start   <- getCurrentTime
      doneVar <- newTVarIO (0 :: Int)

      isTTY <- hIsTerminalDevice stdout

      let reportProgress :: IO ()
          reportProgress = do

            done <- readTVarIO doneVar
            now  <- getCurrentTime
            let elapsed   = realToFrac (diffUTCTime now start) :: Double
                rate      = if elapsed <= 0 then 0 else fromIntegral done / elapsed
                remaining = total - done
                etaSec    = if rate <= 0 then 1 / 0 else fromIntegral remaining / rate

                msg =
                  T.pack (tagged console Reference "[info]") <> ": "
                  <> T.pack situationName
                  <> " progress "
                  <> T.pack (show done)
                  <> "/"
                  <> T.pack (show total)
                  <> " | ETA "
                  <> T.pack (fmtSec etaSec)

            if isTTY
              then do
                -- overwrite same line
                TIO.putStr $ "\r" <> msg
                hFlush stdout
              else
                -- normal logging (one line per update)
                TIO.putStrLn msg

      -- bounded queue for jobs (backpressure!)
      q <- newTBQueueIO (fromIntegral qBound)

      -- Producer: streams combinations and enqueues them.
      -- IMPORTANT: This does NOT build the list of combinations in memory.
      producer <- async $ do
        let combos = sequenceA pickedEvents  -- lazy list, generated on demand
        -- Feed jobs with indices
        let go !i = \case
              []      -> pure ()
              (x:xs)  -> atomically (writeTBQueue q (Job i x)) >> go (i+1) xs
        go 0 combos
        -- Send stop tokens (one per worker)
        atomically $ replicateM_ parN (writeTBQueue q Stop)

      -- Worker action (one model)
      let runOne :: Int -> [SelectedEvent TRPSemAnn] -> IO ()
          runOne idx peList = do
            let modelName =
                  situationName ++ "__" ++ printf "%0*d" width idx

            case runMASTModelGenerator config times dispatches arch modelName peList of
              Left err ->
                dieWithReport (toText (outputColor console) err M.empty)
              Right model -> runMASTAnalyzer console base modelName model

            -- progress
            atomically $ modifyTVar' doneVar (+1)

      -- Workers
      workers <- replicateM parN $ async $
            let loop = (atomically (readTBQueue q) >>= \case
                          Stop -> pure ()
                          Job idx peList -> runOne idx peList >> loop)
            in loop

      -- Progress ticker (prints every few seconds)
      ticker <- async $
            let loop = (threadDelay 1000000 >>
                  reportProgress >>
                  readTVarIO doneVar >>= \done ->
                  when (done < total) loop)
          in loop

      -- Wait for workers; if any fails it will raise and kill the rest.
      -- Ensure producer/ticker are stopped.
      waitAnyCancel workers
        `finally` do
          cancel producer
          cancel ticker
          reportProgress
          when isTTY $
              TIO.putStrLn ""

    _ -> dieWithError console "Unexpected RT element when generating MAST models for transactional paths"

-- | Command handler for the "sched" command
schedCommand :: Output -> SchedCmdArgs -> IO ()
schedCommand base (SchedCmdArgs rtModelFile chatty plantUML writeIntermediateRT writeMAST reduction) = do
    let console = chattyWhen chatty base
    logDebug console $ "Reading project configuration from \"termina.yaml\""
    project <- loadProject console (Update (Reuse SchedCommand))
    deployment <- maybe (dieWithError console "the project is a library and has no application") return
        (appDeployment (loadedManifest project))
    let config = deploymentConfig deployment
    -- | Create output header and source folder if it does not exist
    let outputSrcFolder = outputFolder config </> "src"
    let outputIncludeFolder = outputFolder config </> "include"
    logDebug console $ "Creating output source folder (if missing): \"" ++ outputSrcFolder ++ "\""
    createDirectoryIfMissing True outputSrcFolder
    logDebug console $ "Creating output include folder (if missing): \"" ++ outputIncludeFolder ++ "\""
    createDirectoryIfMissing True outputIncludeFolder
    checked <- checkDeployment console project deployment
    let loweredProject = checkedLowered (checkedResult checked)
        elaboratedProject = checkedElaborated (checkedResult checked)
        programArchitecture = checkedArchitecture (checkedResult checked)
    -- | Load the transactional worst-case execution paths
    logDebug console $ "Loading transactional worst-case execution paths"
    (wcepMap, hashes) <- loadWCEPaths console elaboratedProject (efpFolder config)
    -- | Load the transactional worst-case execution times
    logDebug console $ "Loading transactional worst-case execution times"
    wcetProject <- loadWCETModules console loweredProject (efpFolder config)
    wcetMap <- typeWCETModules console programArchitecture wcepMap loweredProject wcetProject
    logDebug console $ "Transactional worst-case execution times type checked successfully"
    warnStaleTimes console hashes wcetMap
    logDebug console $ "Loading RT model"
    rtModule <- loadRTModule console rtModelFile
    typedRTModule <- typeRTModule console programArchitecture wcepMap loweredProject rtModule
    logDebug console $ "RT model type checked successfully"
    logDebug console $ "Flattening RT model transactions"
    (flatTrMap, sitMap) <- flattenRTModule console programArchitecture wcepMap typedRTModule
    logDebug console $ "RT model flattened successfully"
    when writeIntermediateRT $ writeIntermediateRTModel rtModelFile config flatTrMap sitMap
    times <- loadPlatformTimes console config
    logDebug console $ "Generating transactional paths"
    trPathMap <- mapM (genTransPath console typedRTModule loweredProject programArchitecture config times wcepMap wcetMap) flatTrMap
    when plantUML (genPlantUMLModels console reduction config sitMap trPathMap)
    dispatches <- loadDispatchTimes console config hashes wcetProject
    if writeMAST then (do
      logDebug console $ "Writing MAST models"
      writeMASTModels console reduction config times dispatches programArchitecture sitMap trPathMap)
    else (do
      logDebug console $ "Performing schedulability analysis"
      genMASTModels console reduction config times dispatches programArchitecture sitMap trPathMap
      logDebug console "Schedulability analysis completed")
