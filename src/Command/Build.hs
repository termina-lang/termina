{-# LANGUAGE OverloadedStrings #-}

module Command.Build (
    buildCmdArgsParser, buildCommand, generateCommand, BuildCmdArgs(..),
    Selection(..), runSelectionParser, selectedTest, selectDeployments, selectedDeployments, nothingSelected, warnLocalFolders,
    refuseLocalFoldersInRelease,
    localFoldersInRelease, buildDeployment, announce, runMake, failedSummary,
    CheckedDeployment(..), checkDeployment, checkExportedModules
) where

import Configuration.Configuration
import Configuration.Manifest
import Configuration.Local (localFolderOf)
import Command.Dependencies (Fetching(..), FetchingCommand(..))
import Command.Project (Dependencies(..), loadProject)
import Command.Sources (LoadedProject(..), Sources, buildSources, dependencyModulesOf, localFolders)
import Command.Utils
import Control.Exception (IOException, try)
import Data.Maybe (fromMaybe, isJust)
import System.Process (rawSystem)
import Command.Types

import qualified Options.Applicative as O
import Control.Monad
import qualified Data.Text as T
import qualified Data.Text.IO as TIO

import System.FilePath
import System.Exit
import System.Directory

import qualified Data.Map.Strict as M
import Runner.Coverage (coverageArrays, gdbScripts, linkedArrays, readMaps)
import Modules.Modules
import Generator.Monadic
import Data.List (intercalate, nub)
import Generator.CodeGen.Module (runGenSourceFile, runGenHeaderFile)
import Generator.LanguageC.AST (definesNothing)
import Generator.CodeGen.Coverage (renderCoverageMap)
import Generator.CodeGen.Trace (renderTraceMap)
import Doc.Facts (DocFact, instanceFacts)
import Semantic.Types (SemanticAnn)
import Generator.LanguageC.Printer (CPrinterConfig(..), runCPrinter, runCPrinterWith)
import Generator.CodeGen.Application.Initialization (runGenInitFile)
import Generator.CodeGen.Application.Option (runGenOptionHeaderFile, genOptionPathName)
import Generator.CodeGen.Application.Config (genConfigPathName)
import Core.AST
    ( Identifier, TerminaType'(TEnum, TStruct) )
import Generator.CodeGen.Platform
import Configuration.Platform
import Utils.Annotations
import Utils.Hash (sha256File)
import qualified Data.Set as S
import Generator.CodeGen.Application.Status (runGenStatusHeaderFile, genStatusPathName)
import Generator.CodeGen.Application.Result (runGenResultHeaderFile, genResultPathName)
import EFP.Schedulability.WCEPath.Model (pathsFileName, projectPaths, renderPathsFile)
import Command.Common
import Command.Pipeline (CheckedModules(..), checkModules)
import Command.Provenance (buildInfo, provenanceFields, readHashes, terminaVersion, writeProvenanceFile)
import Command.Extern (ExternGroup, parsedExterns, prepareExtern, verifyLoadedExterns)
import Configuration.ExternCheck (SectionOwner(..), checkExternModules)
import ControlFlow.Architecture.Types
import ControlFlow.Architecture.PlantUML
import Extras.PlantUML.Printer
import Text.Read
import Data.Char
import qualified Data.ByteString.Lazy as BL
import Elaboration (ElaborationReport)
import Elaboration.Report (checksReport)


data CmpDiagramParam =
  CmpDiagramParamRange CmpDiagramRange
  | CmpDiagramParamFlag
   deriving Show


-- | The deployments a command works on
data Selection =
    SelectApp
    | SelectTest String
    | SelectTests
    | SelectAll
    deriving Show

-- | The options of the commands that run one thing: --test, --tests, or neither for the application.
runSelectionParser :: O.Parser Selection
runSelectionParser =
          (SelectTest <$> O.strOption (O.long "test" <> O.metavar "NAME" <> O.help "One test, on every platform of its list"))
    O.<|> O.flag' SelectTests (O.long "tests" <> O.help "Every test")
    O.<|> pure SelectApp

-- | The test that a selection names, and none for every test.
selectedTest :: Selection -> Maybe String
selectedTest selection = case selection of
    SelectTest testName -> Just testName
    _ -> Nothing

-- | Data type for the "generate" and "build" command arguments
data BuildCmdArgs =
    BuildCmdArgs
        Bool -- ^ Verbose mode
        (Maybe CmpDiagramParam)
        Selection
        (Maybe Platform) -- ^ Only the tests on this platform
        (Maybe ProjectProfile) -- ^ Profile of what is built
        Bool -- ^ Offline: fail instead of fetching when the lock does not match the manifest
        Instrumentation -- ^ Instrument the C for coverage, with the modules of the dependencies or without them
    deriving Show

-- | Parser for the "generate" and "build" command arguments
buildCmdArgsParser :: O.Parser BuildCmdArgs
buildCmdArgsParser = BuildCmdArgs
    <$> O.switch (O.long "verbose"
        <> O.short 'v'
        <> O.help "Enable verbose mode")
    <*> O.optional paramParser
    <*> selectionParser
    <*> O.optional (O.option (O.maybeReader checkPlatform)
          ( O.long "platform"
          <> O.metavar "PLATFORM"
          <> O.help "Only the tests on this platform"))
    <*> O.optional (O.option (O.eitherReader readProfile)
          ( O.long "profile"
          <> O.metavar "debug|release"
          <> O.help "Profile of what is built (default: the one of the application, and debug for the tests of a library)"))
    <*> O.switch (O.long "offline"
        <> O.help "Fail instead of fetching when termina.lock does not match termina.yaml")
    -- | The build with the coverage is the one of termina coverage --build-only
    <*> pure NoInstrumentation

  where

    selectionParser :: O.Parser Selection
    selectionParser =
          (SelectTest <$> O.strOption (O.long "test" <> O.metavar "NAME" <> O.help "One test, on every platform of its list"))
      O.<|> O.flag' SelectTests (O.long "tests" <> O.help "Every test")
      O.<|> O.flag' SelectAll (O.long "all" <> O.help "The application and every test")
      O.<|> pure SelectApp

    paramParser :: O.Parser CmpDiagramParam
    paramParser =
      paramFlagOnly
      O.<|> paramWithValue

    paramWithValue :: O.Parser CmpDiagramParam
    paramWithValue =
          O.option (O.eitherReader (fmap CmpDiagramParamRange . parseCmpDiagramParam))
            ( O.long "gen-component-diagram"
          <> O.metavar "RNG"
          <> O.help "Use --gen-component-diagram=[list][:depth]]"
            )

    paramFlagOnly :: O.Parser CmpDiagramParam
    paramFlagOnly =
          O.flag' CmpDiagramParamFlag
            ( O.long "gen-component-diagram"
          <> O.help "Use --gen-component-diagram"
            )

    parseCmpDiagramParam :: String -> Either String CmpDiagramRange
    parseCmpDiagramParam s =
      case break (== ':') (trim s) of
        (left, "") ->
          -- no ':': either a pure integer OR a comma list
          case readMaybe left of
            Just n  -> Right (CmpDiagramRange [] (Just n))
            Nothing ->
              let xs = parseItems left
              in if null xs
                  then Left "Expected an integer (e.g. 1) or a non-empty list (e.g. a,b)"
                  else Right (CmpDiagramRange xs Nothing)

        (left, ':' : right) -> do
          -- has ':': must be list on left, int on right
          let xs = parseItems left
          if null xs
            then Left "Expected a non-empty list before ':' (e.g. a,b:2)"
            else case readMaybe (trim right) of
                  Nothing -> Left "Expected an integer after ':' (e.g. a,b:2)"
                  Just n  ->
                    if n <= 0
                      then Left "Depth must be a positive integer"
                      else Right (CmpDiagramRange xs (Just n))

        _ -> Left "Invalid format"

    parseItems :: String -> [String]
    parseItems =
      filter (not . null) . map trim . splitBy ',' . trim

    splitBy :: Char -> String -> [String]
    splitBy _ "" = []
    splitBy c s  =
      let (a, rest) = break (== c) s
      in a : case rest of
              []     -> []
              (_:xs) -> splitBy c xs

    trim :: String -> String
    trim = f . f
      where f = reverse . dropWhile isSpace

-- | Writes the file of the paths of each module of the project, not of its dependencies, that has members with a body.
genTWCEPFiles ::
  Output
  -> TerminaConfig
  -- | The modules of the dependencies
  -> S.Set QualifiedName
  -> ElaboratedProject
  -> IO ()
genTWCEPFiles console params dependencies elaboratedProject = do
  result <- projectPaths (efpFolder params) [ (qualifiedName m, elaboratedAST (metadata m)) | m <- M.elems elaboratedProject ]
  case result of
    Left err -> dieWithError console err
    Right modules -> forM_ modules $ \(mName, members) ->
      unless (null members || S.member mName dependencies) $ do
        let twcepFile = pathsFileName (efpFolder params) mName
        createDirectoryIfMissing True (takeDirectory twcepFile)
        writeIfChanged twcepFile (renderPathsFile mName members)

genComponentDiagramFile ::
  Output
  -> TerminaConfig
  -> TerminaProgArch a
  -> CmpDiagramParam
  -> IO ()
genComponentDiagramFile console params progArch param = do
    let destinationPath = outputFolder params
        cmpFile = destinationPath </> T.unpack (name params) <.> "plantuml"
        result = runPlantUMLCmpGenerator progArch $ case param of
            CmpDiagramParamFlag -> Nothing
            CmpDiagramParamRange range -> Just range
    case result of
        Left err -> dieWithError console $ T.unpack err
        Right diagram -> do
            createDirectoryIfMissing True (takeDirectory cmpFile)
            TIO.writeFile cmpFile $ runPlantUMLPrinter diagram

genChecksReportFile ::
  TerminaConfig
  -> LoweredProject
  -> M.Map QualifiedName ElaborationReport
  -> IO ()
genChecksReportFile params loweredProject reports = do
    let reportFile = outputFolder params </> "checks" <.> "json"
    createDirectoryIfMissing True (takeDirectory reportFile)
    BL.writeFile reportFile $ checksReport reports (fullPath <$> loweredProject)

genModules ::
  -- | Whether the messages are coloured
  Output
  -> TerminaConfig
  -> Platform
  -- | The modules that carry the flags of the coverage
  -> (QualifiedName -> Bool)
  -- | The map with the option types to generate from defined types
  -> MonadicTypes
  -- | The facts of the instances of the deployment
  -> M.Map Identifier [DocFact SemanticAnn]
  -- | The project to generate the code from
  -> ElaboratedProject
  -- | The modules that have a source file
  -> IO [QualifiedName]
genModules console params plt instrumented initialMonadicTypes facts loweredProject =
  snd <$> foldM printModule (initialMonadicTypes, []) (zip [1 ..] (M.elems loweredProject))

  where

    -- | Source of each module, for the error messages
    files = projectSourceFiles loweredProject

    -- | The C of the modules, with #line pragmas or plain, and with the
    -- documentation comments when the configuration asks for them
    moduleConfig config = CPrinterConfig (lineDirectives config) False (docComments config)

    printModule :: (MonadicTypes, [QualifiedName]) -> (Integer, ElaboratedModule) -> IO (MonadicTypes, [QualifiedName])
    printModule (currentMonadicTypes, withSource) (mNumber, bbModule) = do
      written <- printSource mNumber bbModule
      newMonadicTypes <- printHeader currentMonadicTypes bbModule
      return (newMonadicTypes, if written then qualifiedName bbModule : withSource else withSource)

    -- | No source file for a module that defines nothing, whose C would only include its header
    printSource :: Integer -> ElaboratedModule -> IO Bool
    printSource mNumber bbModule = do
      let destinationPath = outputFolder params
          sourceFile = destinationPath </> "src" </> qualifiedName bbModule <.> "c"
          tAST = elaboratedAST . metadata $ bbModule
          moduleParams = params { instrumentation = if instrumented (qualifiedName bbModule) then instrumentation params else NoInstrumentation }
      case runGenSourceFile moduleParams plt mNumber (qualifiedName bbModule) tAST of
        Left err -> dieWithError console $ show err
        Right (cSourceFile, coveragePoints, tracePoints)
          | definesNothing cSourceFile -> return False
          | otherwise -> do
              checkCNames console files plt cSourceFile
              writeIfChanged sourceFile $ runCPrinterWith (moduleConfig params) cSourceFile
              -- | The map of the points of an instrumented module
              when (isInstrumented moduleParams) $ do
                let mapFile = destinationPath </> "map" </> qualifiedName bbModule <.> "json"
                sourceHash <- sha256File (fullPath bbModule)
                writeIfChanged mapFile $ if isTraced moduleParams
                    then renderTraceMap terminaVersion (fullPath bbModule) sourceHash (qualifiedName bbModule) tracePoints
                    else renderCoverageMap terminaVersion (fullPath bbModule) sourceHash (qualifiedName bbModule) coveragePoints
              return True

    printHeader :: MonadicTypes -> ElaboratedModule -> IO MonadicTypes
    printHeader currentMonadicTypes bbModule = do
      let destinationPath = outputFolder params
          tAST = elaboratedAST . metadata $ bbModule
          moduleDeps = (\(ModuleDependency qname _) -> qname) <$> importedModules bbModule
      case runGenHeaderFile params plt (qualifiedName bbModule) moduleDeps (moduleComment bbModule) tAST currentMonadicTypes facts of
        Left err -> dieWithError console $ show err
        Right (cHeaderFile, newMonadicTypes) -> do
          let headerFile = destinationPath </> "include" </> qualifiedName bbModule <.> "h"
          checkCNames console files plt cHeaderFile
          writeIfChanged headerFile $ runCPrinterWith (moduleConfig params) cHeaderFile
          return newMonadicTypes

genInitFile :: Output -> TerminaConfig -> Platform -> ElaboratedProject -> IO ()
genInitFile console params plt loweredProject = do
  let initFile = outputFolder params </> "init" <.> "c"
      projectModules = M.toList $ elaboratedAST . metadata <$> loweredProject
  case runGenInitFile params plt initFile projectModules of
    Left err -> dieWithError console $ show err
    Right cInitFile -> checkCNames console M.empty plt cInitFile >> writeIfChanged initFile (runCPrinter False cInitFile)

-- | The headers of the option, status and result types, each when the project
-- uses one of them. A header that is not generated is not expected in the
-- output folder.
genMonadicHeaderFiles :: Output -> TerminaConfig -> Platform -> MonadicTypes -> IO [FilePath]
genMonadicHeaderFiles console params plt monadicTypes = do
  option <- gen genOptionPathName usesOptions runGenOptionHeaderFile
  status <- gen genStatusPathName usesStatus runGenStatusHeaderFile
  result <- gen genResultPathName usesResults runGenResultHeaderFile
  return (option ++ status ++ result)

  where

    gen headerName needed generator
      | not needed = return []
      | otherwise = do
          let file = outputFolder params </> "include" </> headerName
          case generator params plt file monadicTypes of
            Left err -> dieWithError console $ show err
            Right cFile -> do
              checkCNames console M.empty plt cFile
              writeIfChanged file (runCPrinter (lineDirectives params) cFile)
              return [file]

    notStructOrEnum (TStruct _) = False
    notStructOrEnum (TEnum _) = False
    notStructOrEnum _ = True

    usesOptions = not . S.null . S.filter notStructOrEnum . optionTypes $ monadicTypes
    usesStatus = not . S.null . S.filter notStructOrEnum . statusTypes $ monadicTypes
    usesResults = not . S.null . S.unions . M.elems . M.filterWithKey (\k _ -> notStructOrEnum k) . resultTypes $ monadicTypes

-- | Load the project and give the deployments that the arguments select.
selectedDeployments :: Output -> BuildCmdArgs -> IO (LoadedProject, [Deployment])
selectedDeployments console (BuildCmdArgs _ _ selection mPlatform mProfile offline instr) = do
    logDebug console $ "Reading project configuration from \"termina.yaml\""
    refuseLocalFoldersInRelease console selection mPlatform mProfile
    project <- loadProject console (Update (if offline then Offline else Reuse BuildCommand))
    case manifestNature (loadedManifest project) of
        Library _ -> checkExportedModules console project
        Application _ -> return ()
    let manifest = loadedManifest project
    selected <- either (dieWithError console) return $ selectDeployments manifest selection mPlatform mProfile
    let deployments = [ d { deploymentConfig = instrumentationConfigFor instr (deploymentConfig d) } | d <- selected ]
    when (null deployments) (putStrLn . infoMessage console $ nothingSelected manifest selection mPlatform)
    warnLocalFolders console project deployments
    return (project, deployments)

-- | The test of a deployment, whose main module is in tests/<name>, or
-- nothing for the application.
deploymentTest :: Deployment -> Maybe String
deploymentTest deployment =
    case splitDirectories (deploymentMainFolder deployment) of
        ["tests", testName] -> Just testName
        _ -> Nothing

-- | Warn once of each local folder that the deployments see, nested ones
-- included. Those in release stopped before loading.
warnLocalFolders :: Output -> LoadedProject -> [Deployment] -> IO ()
warnLocalFolders console project deployments =
    forM_ (nub seen) $ \folder ->
        putStrLn . warnMessage console $ folder ++ " is a local folder, so this build cannot be reproduced from termina.lock."

  where

    seen = [ folder
           | deployment <- deployments
           , folder <- localFolders (buildSources project (deploymentTest deployment) (deploymentMainFolder deployment)) ]

-- | The path dependencies that the manifest gives to the deployments in
-- release. Only the root and the tests declare them: a fetched package with
-- one is refused, and a local library is reached from one of these.
localFoldersInRelease :: Manifest -> [Deployment] -> [FilePath]
localFoldersInRelease manifest deployments =
    nub [ localFolderOf "." path
        | deployment <- deployments, profile (deploymentConfig deployment) == Release
        , DepPath path <- manifestDependencies manifest ++ testDeps deployment ]

  where

    testDeps deployment = maybe [] testDependencies
        (deploymentTest deployment >>= \t -> M.lookup (T.pack t) (manifestTests manifest))

-- | Stop before termina.lock is reconciled when a deployment in release has a
-- local folder, so that the lock stays as it was.
refuseLocalFoldersInRelease :: Output -> Selection -> Maybe Platform -> Maybe ProjectProfile -> IO ()
refuseLocalFoldersInRelease console selection mPlatform mProfile = do
    manifest <- loadManifest projectRoot >>= either (dieWithFirstError console) return
    case selectDeployments manifest selection mPlatform mProfile of
        Right deployments | (folder : _) <- localFoldersInRelease manifest deployments ->
            dieWithError console $ folder ++ " is a local folder, and a release is built only from tagged dependencies. "
                ++ "Point it to a tag of its repository."
        _ -> return ()

-- | The deployments of a selection. The application of a library gives none,
-- and so do the tests of a project without tests or of a platform on which no
-- test runs.
selectDeployments :: Manifest -> Selection -> Maybe Platform -> Maybe ProjectProfile -> Either String [Deployment]
selectDeployments manifest selection mPlatform mProfile =
    case selection of
        SelectApp
            | isJust mPlatform ->
                Left "--platform selects the platform of tests: use it with --test, --tests or --all"
            | otherwise -> Right (maybe [] pure (appDeploymentIn mProfile manifest))
        SelectTest testName ->
            case M.lookup (T.pack testName) tests of
                Nothing -> Left $ "the manifest declares no test " ++ testName
                Just entry -> case testOn (T.pack testName, entry) of
                    [] -> Left $ "the test " ++ testName ++ " does not run on " ++ maybe "" show mPlatform
                    ds -> Right ds
        SelectTests -> Right (concatMap testOn (M.toList tests))
        SelectAll -> Right (maybe [] pure (appDeploymentIn mProfile manifest) ++ concatMap testOn (M.toList tests))

  where

    tests = manifestTests manifest

    prf = fromMaybe (defaultTestProfile manifest) mProfile

    testOn (testName, entry) =
        [ testDeployment manifest testName entry plt prf
        | plt <- testPlatforms entry, maybe True (== plt) mPlatform ]

-- | The message for a selection that gives no deployment.
nothingSelected :: Manifest -> Selection -> Maybe Platform -> String
nothingSelected manifest selection mPlatform =
    case selection of
        SelectApp -> "the project is a library. Build its tests with --test, --tests or --all"
        _ | M.null (manifestTests manifest) -> "the project has no tests"
          | otherwise -> "no test runs on " ++ maybe "" show mPlatform

-- | Command handler for the "generate" command
generateCommand :: Output -> BuildCmdArgs -> IO ()
generateCommand base args@(BuildCmdArgs chatty _ _ _ _ _ _) = do
    let console = chattyWhen chatty base
    (project, deployments) <- selectedDeployments console args
    forEachDeployment console deployments "Generating" (void . generateDeployment console args project)

-- | Command handler for the "build" command: it generates each deployment
-- and runs make on the folder of its C with the #line pragmas
buildCommand :: Output -> BuildCmdArgs -> IO ()
buildCommand base args@(BuildCmdArgs chatty _ _ _ _ _ _) = do
    let console = chattyWhen chatty base
    (project, deployments) <- selectedDeployments console args
    forEachDeployment console deployments "Building" (void . buildDeployment console args project)

-- | Runs the action on each deployment. Among several, a deployment that fails
-- does not stop the next ones, and the deployments that failed are listed at
-- the end with an error.
forEachDeployment :: Output -> [Deployment] -> String -> (Deployment -> IO ()) -> IO ()
forEachDeployment _ [deployment] _ action = action deployment
forEachDeployment console deployments verb action = do
    failed <- fmap concat $ forM deployments $ \deployment -> do
        announce console deployments (verb ++ " " ++ deploymentLabel deployment)
        result <- try (action deployment)
        case result of
            Left (ExitFailure _) -> return [deployment]
            _ -> return []
    unless (null failed) $ dieWithError console (failedSummary (length deployments) (map deploymentLabel failed))

-- | The line that lists the deployments that failed, among how many.
failedSummary :: Int -> [String] -> String
failedSummary total labels =
    show (length labels) ++ " of " ++ show total ++ " deployments failed: " ++ intercalate ", " labels

-- | Generate a deployment of a project, run make on the folder of its C with
-- the #line pragmas and write its provenance.json. It gives the modules of the
-- deployment with their source files, and its groups of C.
buildDeployment :: Output -> BuildCmdArgs -> LoadedProject -> Deployment -> IO ([(QualifiedName, FilePath)], [ExternGroup])
buildDeployment console args project deployment = do
    built@(modules, _) <- generateDeployment console args project deployment
    let config = deploymentConfig deployment
    runMake console (deploymentLabel deployment) (outputFolder config) []
    runMake console (deploymentLabel deployment) (outputFolder config) ["-s", "stripped-hashes"]
    info <- buildInfo console (deploymentLabel deployment) (outputFolder config)
    hashes <- readHashes (outputFolder config </> "bin" </> "stripped.sha256")
    provenanceFields (outputFolder config) config info hashes modules >>= writeProvenanceFile (outputFolder config)
    when (hasCoverage config) (writeGdbScripts config)
    return built

  where

    -- | The scripts that clear and dump the arrays of the coverage that the binary has
    writeGdbScripts config = do
        maps <- readMaps (outputFolder config)
        let binary = outputFolder config </> "bin" </> T.unpack (name config)
            arrays = either (const []) coverageArrays maps
        (linked, warning) <- linkedArrays binary arrays
        maybe (return ()) (putStrLn . warnMessage console) warning
        let (clearScript, dumpScript) = gdbScripts linked
            folder = outputFolder config </> "gdb"
        createDirectoryIfMissing True folder
        writeFile (folder </> "clear.gdb") clearScript
        writeFile (folder </> "dump.gdb") dumpScript

-- | Say which deployment comes next when there are several.
announce :: Output -> [Deployment] -> String -> IO ()
announce console deployments msg = when (length deployments > 1) (putStrLn . infoMessage console $ msg)

-- | Run make on a folder, for the deployment that the label names.
runMake :: Output -> String -> FilePath -> [String] -> IO ()
runMake console label folder targets = do
    result <- try (rawSystem "make" (["-C", folder] ++ targets))
    case result of
        Left err -> dieWithError console $ "Could not run make: " ++ show (err :: IOException)
        Right ExitSuccess -> return ()
        Right (ExitFailure _) -> dieWithError console $ "make failed for " ++ label ++ " in " ++ folder

-- | A deployment loaded, type checked and analysed, up to the checks of its
-- architecture.
data CheckedDeployment = CheckedDeployment {
    checkedSources :: !Sources,
    checkedModules :: !ParsedProject,
    -- | The modules in the order in which they are type checked
    checkedOrder :: ![QualifiedName],
    checkedResult :: !CheckedModules,
    -- | The typed AST of the modules, which the metrics are taken on
    checkedTyped :: !TypedProject
  }

-- | Load the modules of a deployment of a project and check them up to its
-- architecture. It stops at the first error.
checkDeployment :: Output -> LoadedProject -> Deployment -> IO CheckedDeployment
checkDeployment console project deployment = do
    let config = deploymentConfig deployment
        plt = deploymentPlatform deployment
        mainFolder = deploymentMainFolder deployment
        mTest = deploymentTest deployment
    logDebug console $ "Selected platform: \"" ++ show plt ++ "\""
    let sources = buildSources project mTest mainFolder
        files = sourceTexts sources
    -- | Load the module that wires the deployment and the modules it imports
    let mainModulePath = mainFolder </> deploymentMainModule deployment <.> "fin"
    logDebug console $ "Loading the main module: \"" ++ mainModulePath ++ "\""
    (appModule, parsedProject) <- loadMainModule sources mainFolder (deploymentMainModule deployment) >>= orDieWithFailure console files
    -- | The modules of the deployment with extern functions have their entries
    verifyLoadedExterns console appModule (maybe externFolder (\t -> "tests" </> t </> externFolder) mTest)
      parsedProject (deploymentExterns deployment)
    -- | Detect any possible loops in the project
    logDebug console $ "Ordering project modules"
    orderedDependencies <- orDieWithFailure console files (orderedModules parsedProject)
    logDebug console $ "Checking project modules"
    let (typedProject, result) = checkModules config plt (dependencyModulesOf sources) parsedProject orderedDependencies
    checked <- orDieWithFailure console (projectSourceFiles parsedProject) result
    return (CheckedDeployment sources parsedProject orderedDependencies checked typedProject)

-- | Type check the exported modules of a library and the modules they import.
-- The modules are checked on each platform of the tests of the library, or on
-- the test platform when it has no tests.
-- The modules are checked as those of a test build.
checkExportedModules :: Output -> LoadedProject -> IO ()
checkExportedModules console project = do
    let sources = buildSources project Nothing "src"
        files = sourceTexts sources
    (parsedModules, order) <- loadExportedModules project >>= orDieWithFailure console files
    -- | Check that each module of the library with extern functions has its
    -- entry in the manifest. Those of the dependencies are in their own.
    let projectModules = filter (\m -> fullPath m == src </> qualifiedName m <.> "fin") (M.elems parsedModules)
    case checkExternModules ProjectSection "src" (manifestExtern manifest) Nothing (map parsedExterns projectModules) of
        [] -> return ()
        errs -> dieWithFirstError console errs
    forM_ (libraryPlatforms manifest) $ \plt -> do
        logDebug console $ "Type checking the exported modules on " ++ show plt
        orDieWithFailure console (projectSourceFiles parsedModules)
          (maybe (Right ()) Left (snd (typeLibrary manifest plt (dependencyModulesOf sources) parsedModules order)))

  where

    manifest = loadedManifest project

    src = normalise (loadedRoot project </> "src")

-- | Generate the C and the Makefile of a deployment of a project. It gives the
-- modules of the deployment with their source files, and its groups of C.
generateDeployment :: Output -> BuildCmdArgs -> LoadedProject -> Deployment -> IO ([(QualifiedName, FilePath)], [ExternGroup])
generateDeployment console (BuildCmdArgs _ genCmpDiag _ _ _ _ _) project deployment = do
    CheckedDeployment sources parsedProject _ (CheckedModules monadicTypes loweredProject elaboratedProject checksReports programArchitecture) _
        <- checkDeployment console project deployment
    let config = deploymentConfig deployment
        plt = deploymentPlatform deployment
        -- | An instrumented deployment generates only the instrumented C
        outConfigs = if isInstrumented config
            then [config]
            else [config, deploymentPlainConfig deployment]
        -- | The modules that carry the instrumentation
        instrumented qname = isInstrumented config
            && (instrumentsDependencies config || not (S.member qname (dependencyModulesOf sources)))
    -- | Copy the C of the deployment to the output folders of the code with the
    -- #line pragmas and of the plain C, which have the same groups of C
    externs <- prepareExtern console config (map outputFolder outConfigs) parsedProject sources (deploymentExterns deployment)
    forM_ outConfigs $ \outConfig -> do
      logDebug console $ "Generating code into \"" ++ outputFolder outConfig ++ "\""
      withSource <- genModules console outConfig plt instrumented monadicTypes (instanceFacts plt programArchitecture) elaboratedProject
      genInitFile console outConfig plt elaboratedProject
      genPlatformCode console outConfig plt loweredProject programArchitecture externs
      monadicHeaders <- genMonadicHeaderFiles console outConfig plt monadicTypes
      -- | The C of a module that is no longer in the project, or that no
      -- longer defines anything, would still be compiled and linked
      let out = outputFolder outConfig
          moduleNames = M.keys elaboratedProject
      removeStaleFiles (out </> "src") [".c"] [out </> "src" </> m <.> "c" | m <- withSource]
      removeStaleFiles (out </> "include") [".h"]
        ([out </> "include" </> m <.> "h" | m <- moduleNames] ++ [out </> "include" </> genConfigPathName] ++ monadicHeaders)
      when (isInstrumented outConfig) $
        removeStaleFiles (out </> "map") [".json"] [out </> "map" </> m <.> "json" | m <- withSource, instrumented m]
    genChecksReportFile config loweredProject checksReports
    -- | Only the application without instrumentation writes the files of the paths
    when (deploymentKind config == ApplicationBuild && not (isInstrumented config)) $ do
      logDebug console "Generating transactional worst-case execution paths"
      genTWCEPFiles console config (dependencyModulesOf sources) elaboratedProject
    case genCmpDiag of
      Nothing -> return ()
      Just param -> do
        logDebug console "Generating component diagram"
        genComponentDiagramFile console config programArchitecture param
    logDebug console "Build completed successfully"
    return ([(qualifiedName m, fullPath m) | m <- M.elems elaboratedProject], externs)
