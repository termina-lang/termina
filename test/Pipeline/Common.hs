module Pipeline.Common
  ( runFullBuild
  , runFullProjectBuild
  , runChecksReport
  , runFullProjectApp
  , runTypedModule
  , runTypedModules
  , renderMainFile
  , renderMainFileOn
  , renderInitFile
  , renderConfigFile
  , renderTestConfigFile
  , buildAndRenderModule
  , runCoverageBuild
  , renderDocumentedFiles
  , renderDocumentedFilesOn
  , generatedNameErrorOn
  , sourceDefinesNothing
  , runMemberHashes
  , runMastModels
  , compileErrorCode
  , compileTestErrorCode
  , compileTestProjectErrorCode
  , runTestArchitecture
  , runProjectArchitecture
  , runTestApp
  , runTestBuild
  , runTestDescriptor
  , renderTestMainFile
  , compileProjectErrorCode
  , compileErrorMessage
  , compilePlainErrorMessage
  , compileProjectErrorMessage
  , Failure(..)
  ) where

import Elaboration (ElaborationReport, elaborateProgram)
import Elaboration.Report (checksReport)
import EFP.Schedulability.WCEPath.Model (memberHashes, modulePaths, pathsMap)
import EFP.Schedulability.WCET.Parsing (DispatchTime(..), readDispatchTimes, readWCETFile)
import EFP.Schedulability.WCET.TypeChecking (runWCETTypeChecking)
import EFP.Schedulability.RT.Parsing (terminaRTParser)
import EFP.Schedulability.RT.TypeChecking (runRTTypeChecking)
import EFP.Schedulability.RT.Flatten (runFlattenModule)
import EFP.Schedulability.RT.Semantic.AST (RTElement(..))
import EFP.Schedulability.TransPath.Generator (runTransPathGenerator)
import EFP.Schedulability.MAST.Generator (runMASTModelGenerator)
import EFP.Schedulability.MAST.Platform.Timing (platformTimes)
import Data.Aeson (Value)
import EFP.Schedulability.MAST.Printer (runMASTPrinter)
import Command.Sched (MASTModelReduction(..), selectEvents)
import Control.Monad (foldM, forM)
import Text.Parsec (runParser)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Text.Encoding as TE
import Data.Text (Text, pack)
import qualified Data.Text as T
import qualified Data.Map.Strict as M
import Doc.Facts (instanceFacts)
import qualified Data.Set as S

import Parser.Parsing (parseTerminaModule)
import Core.AST (TerminaModule'(..), ModuleImport'(..))

import Semantic.Environment (makeInitialGlobalEnv, Environment)
import Semantic.Types (SemanticAnn)

import Configuration.Configuration (defaultConfig, TerminaConfig (..), DeploymentKind (..), Instrumentation (..))
import Configuration.Platform (Platform(..))
import Generator.Environment (getPlatformInitialGlobalEnv)
import Generator.CodeGen.Module (runGenSourceFile, runGenHeaderFile)
import Generator.CodeGen.Coverage (renderCoverageMap)
import Generator.Monadic (MonadicTypes)
import Generator.CodeGen.Application.Glue (runGenMainFile)
import Generator.TestDescriptor (genTestDescriptor)
import Core.TestCases (NumberedCase, typedCases)
import Data.Word (Word32)
import Generator.CodeGen.Application.Config (runGenConfigFile)
import Generator.CodeGen.Application.Initialization (runGenInitFile)
import Generator.LanguageC.Printer (CPrinterConfig(..), runCPrinter, runCPrinterWith)
import Lowering.AST (AnnotatedProgram)
import qualified Semantic.AST as SAST

import Command.Types
import Command.Utils (CheckFailure(..), sortProjectDepsOrLoop)
import Modules.Modules (TerminaModuleData(..), ModuleDependency(..))
import Modules.Utils (buildModuleName)
import Parser.Errors (Error(..), ParsingErrors, parseError)
import Utils.Annotations (QualifiedName, annotateError, Location(Internal), Located(..), getError)
import Generator.Names (checkGeneratedNames)
import Generator.LanguageC.AST (CFile, definesNothing)
import qualified Generator.Names.Errors as Names
import Data.Maybe (listToMaybe, mapMaybe)

import Command.Pipeline (CheckedModules(..), checkModules, typeProject)
import ControlFlow.Architecture.Types (TerminaProgArch)
import Utils.Errors (ErrorMessage(errorIdent, errorTitle, toText))

-- | Drives a set of in-memory modules through the *full* transpiler pipeline,
-- exactly as @Command.Build.buildCommand@ does, and renders the C source of
-- every module. The input is a list of @(qualified name, source)@ pairs; a
-- module's @import@ clauses are resolved against the other names in the list,
-- so multi-module projects (cross-module types, visibility, imports) are
-- exercised without touching disk.
--
-- Unlike @Codegen.Common.renderSource@ (parse -> typecheck -> basic blocks ->
-- codegen, the slice the IT golden specs exercise), this runs the stages that
-- operate on the whole project: dependency ordering, project-wide type
-- checking with the environment threaded across modules, exit-path checking,
-- variable-usage checking, constant simplification, architecture generation
-- with its connection/usage/box checks, and the depth constant folding pass.
--
-- The pipeline stages are pure; @Command.Common@ only wraps them in IO to print
-- errors and @exitFailure@. We call the pure runners directly so a failure is a
-- comparable 'Text' (@Left@) the spec can assert on, never a process exit.
runFullProjectBuild :: [(QualifiedName, String)] -> Either Failure (M.Map QualifiedName Text)
runFullProjectBuild = runFullProjectBuildWith configParams

-- | 'runFullProjectBuild' under a given configuration.
runFullProjectBuildWith :: TerminaConfig -> [(QualifiedName, String)]
  -> Either Failure (M.Map QualifiedName Text)
runFullProjectBuildWith cfg sources = do
  result <- runProjectPipeline cfg sources
  mapM (renderModule cfg) (elaboratedModules result)

-- | The report of the run-time checks that @termina build@ writes to
-- @output/checks.json@, for a single module named @test@.
runChecksReport :: String -> Text
runChecksReport input =
  case runProjectPipeline configParams [("test", input)] of
    Left err -> failMessage err
    Right result ->
      TE.decodeUtf8 . BL.toStrict $
        checksReport (checksReports result) (fullPath <$> foldedModules result)

-- | Drives the same full pipeline as 'runFullProjectBuild' but stops before
-- per-module source rendering, returning the whole-program architecture and
-- the per-module basic-block programs in dependency order. The application
-- glue (the @main@ and @init@ files) is generated from these two artifacts
-- rather than from a single source module, so a spec that wants to exercise
-- the glue renders it via 'renderMainFile' / 'renderInitFile'.
runFullProjectApp ::
  [(QualifiedName, String)]
  -> Either Failure (TerminaProgArch SemanticAnn, [(QualifiedName, AnnotatedProgram SemanticAnn)])
runFullProjectApp = runFullProjectAppWith configParams

-- | 'runFullProjectApp' under a given configuration.
runFullProjectAppWith ::
  TerminaConfig
  -> [(QualifiedName, String)]
  -> Either Failure (TerminaProgArch SemanticAnn, [(QualifiedName, AnnotatedProgram SemanticAnn)])
runFullProjectAppWith cfg sources = do
  result <- runProjectPipeline cfg sources
  let prjprogs = [ (m, loweredAST . metadata $ foldedModules result M.! m) | m <- moduleOrder result ]
  pure (programArch result, prjprogs)

-- | What the pipeline leaves for the specs to render or inspect.
data PipelineResult = PipelineResult
  {
    foldedModules :: LoweredProject
  , moduleOrder :: [QualifiedName]
  , programArch :: TerminaProgArch SemanticAnn
  , elaboratedModules :: ElaboratedProject
  , checksReports :: M.Map QualifiedName ElaborationReport
  , pipelineMonadicTypes :: MonadicTypes
  }

-- | The header and the source file of a module of a project, printed with
-- their documentation comments, as @termina deliver --docs@ writes them, or
-- the message of the error that stops the build.
renderDocumentedFiles :: QualifiedName -> [(QualifiedName, String)] -> Either Text (Text, Text)
renderDocumentedFiles = renderDocumentedFilesOn TestPlatform

-- | 'renderDocumentedFiles' on a given platform.
renderDocumentedFilesOn :: Platform -> QualifiedName -> [(QualifiedName, String)] -> Either Text (Text, Text)
renderDocumentedFilesOn plt target sources = either (Left . failMessage) Right $ do
  result <- runProjectPipelineOn plt configParams sources
  (cHeaderFile, cSourceFile) <- generatedFilesOn plt result target
  let printed = runCPrinterWith (CPrinterConfig False False True)
  return (printed cHeaderFile, printed cSourceFile)

-- | First reserved name in the C of the modules of a project, generated on a platform.
generatedNameErrorOn :: Platform -> [(QualifiedName, String)] -> Either Text (Maybe Names.Error)
generatedNameErrorOn plt sources = either (Left . failMessage) Right $ do
  result <- runProjectPipelineOn plt configParams sources
  files <- mapM (generatedFilesOn plt result) (M.keys (elaboratedModules result))
  return (getError <$> listToMaybe (mapMaybe (checkGeneratedNames plt) (concatMap (\(h, c) -> [h, c]) files)))

-- | Whether the source file of a module holds nothing but includes.
sourceDefinesNothing :: QualifiedName -> [(QualifiedName, String)] -> Either Text Bool
sourceDefinesNothing target sources = either (Left . failMessage) Right $ do
  result <- runProjectPipelineOn TestPlatform configParams sources
  (_, cSourceFile) <- generatedFilesOn TestPlatform result target
  return (definesNothing cSourceFile)

-- | The hash of the code of each member of the classes of a project, by class and member.
runMemberHashes :: [(QualifiedName, String)] -> Either Text (M.Map (String, String) String)
runMemberHashes sources = either (Left . failMessage) Right $ do
  result <- runProjectPipeline configParams sources
  return (memberHashes [ elaboratedAST (metadata m) | m <- M.elems (elaboratedModules result) ])

-- | The MAST models that @termina sched@ writes for a project on a platform, by name, given the files of the times of
-- its modules, its scenario and the file of the timing of the platform.
runMastModels :: Platform -> Value -> [(QualifiedName, String)] -> [(QualifiedName, String)] -> String -> Either Text [(String, Text)]
runMastModels plt timing sources times scenario = do
  let cfg = defaultConfig "test" plt
  platformTimesOf <- either (Left . pack) (Right . fst) (platformTimes [("timing.json", timing)])
  let
      titled :: ErrorMessage e => Either e a -> Either Text a
      titled = either (\e -> Left (errorIdent e <> pack ": " <> errorTitle e)) Right
  result <- either (Left . failMessage) Right (runProjectPipelineOn plt cfg sources)
  let arch = programArch result
      programs = [ (qualifiedName m, elaboratedAST (metadata m)) | m <- M.elems (elaboratedModules result) ]
      hashes = memberHashes (map snd programs)
      wcepMap = pathsMap [ (mName, modulePaths hashes Nothing program) | (mName, program) <- programs ]
  assignments <- either (Left . pack) Right
    (mapM (\(mName, content) -> readWCETFile mName (mName ++ ".wcet.json") (pack content)) times)
  wcetMap <- titled (foldM (runWCETTypeChecking arch wcepMap) M.empty assignments)
  dispatchTimes <- either (Left . pack) Right
    (mapM (\(mName, content) -> readDispatchTimes (mName ++ ".wcet.json") (pack content)) times)
  let dispatches = M.fromList [ ((dispatchClass d, dispatchAction d), dispatchValue d)
                              | d <- concat dispatchTimes, dispatchPlatform d == show plt ]
  parsed <- either (Left . pack . show) Right (runParser terminaRTParser "scenario.rt" "scenario.rt" scenario)
  typed <- titled (runRTTypeChecking arch wcepMap parsed)
  (transactions, situations) <- titled (runFlattenModule arch wcepMap typed)
  paths <- titled (mapM (runTransPathGenerator arch cfg platformTimesOf wcepMap wcetMap) transactions)
  fmap concat . forM (M.elems situations) $ \situation -> case situation of
    RTSituation situationName events _ -> do
      picked <- either (Left . pack) Right (mapM (selectEvents NoReduction paths) (M.elems events))
      forM (zip [(0 :: Integer) ..] (mapM (\(_, _, selected) -> selected) picked)) $ \(index, selected) -> do
        let modelName = situationName ++ "__" ++ show index
        model <- titled (runMASTModelGenerator cfg platformTimesOf dispatches arch modelName selected)
        return (modelName, runMASTPrinter model)
    _ -> Left (pack "the scenario holds an element that is not a situation")

-- | Header and source file of a module, generated on a platform.
generatedFilesOn :: Platform -> PipelineResult -> QualifiedName -> Either Failure (CFile, CFile)
generatedFilesOn plt result target = do
  let eModule = elaboratedModules result M.! target
      program = elaboratedAST . metadata $ eModule
      deps = [ qname | ModuleDependency qname _ <- importedModules eModule ]
      generatorError err = Failure (T.pack (show err)) (T.pack (show err)) (T.pack (show err))
  (cHeaderFile, _) <- either (Left . generatorError) Right
    (runGenHeaderFile configParams plt target deps (moduleComment eModule) program (pipelineMonadicTypes result)
      (instanceFacts plt (programArch result)))
  (cSourceFile, _, _) <- either (Left . generatorError) Right
    (runGenSourceFile configParams plt 1 target program)
  return (cHeaderFile, cSourceFile)

-- | The full pipeline up to (and including) the architecture checks, shared by
-- 'runFullProjectBuild' (which renders each source module) and
-- 'runFullProjectApp' (which renders the application glue).
runProjectPipeline ::
  TerminaConfig
  -> [(QualifiedName, String)]
  -> Either Failure PipelineResult
runProjectPipeline = runProjectPipelineOn TestPlatform

-- | 'runProjectPipeline' on a given platform.
runProjectPipelineOn ::
  Platform
  -> TerminaConfig
  -> [(QualifiedName, String)]
  -> Either Failure PipelineResult
runProjectPipelineOn plt cfg sources = do
  let files = M.fromList [ (qname, pack src) | (qname, src) <- sources ]
  parsedProject <- M.fromList <$> mapM parseModule sources
  ordered <- orderModules parsedProject
  checked <- checkedOrFailure files (snd (checkModules cfg plt S.empty parsedProject ordered))
  pure (PipelineResult (checkedLowered checked) ordered (checkedArchitecture checked)
    (checkedElaborated checked) (checkedReports checked) (checkedMonadicTypes checked))

-- | The architecture of a project after its checks, and the basic-block AST
-- of each of its modules.
runProjectArchitecture :: [(QualifiedName, String)]
  -> Either Failure (TerminaProgArch SemanticAnn, M.Map QualifiedName (AnnotatedProgram SemanticAnn))
runProjectArchitecture sources = do
  result <- runProjectPipeline configParams sources
  return (programArch result, M.map (loweredAST . metadata) (foldedModules result))

-- | The modules of a project that keep their types after its checks, and the
-- code of the error that stops them.
runTypedModules :: [(QualifiedName, String)] -> ([QualifiedName], Maybe String)
runTypedModules sources = either (\f -> ([], Just (code f))) id $ do
  let files = M.fromList [ (qname, pack src) | (qname, src) <- sources ]
  parsedProject <- M.fromList <$> mapM parseModule sources
  ordered <- orderModules parsedProject
  let (typedProject, result) = checkModules configParams TestPlatform S.empty parsedProject ordered
  pure (M.keys typedProject, either (Just . code) (const Nothing) (checkedOrFailure files result))

  where

    code = T.unpack . failCode

-- | The typed AST of one module of a project, which is the stage the language
-- server keeps and the one its index is built from. The stages after it, basic
-- blocks included, produce a different AST and answer other questions.
runTypedModule :: QualifiedName -> [(QualifiedName, String)]
  -> Either Failure (SAST.AnnotatedProgram SemanticAnn)
runTypedModule target sources = do
  let files = M.fromList [ (qname, pack src) | (qname, src) <- sources ]
  parsedProject <- M.fromList <$> mapM parseModule sources
  ordered <- orderModules parsedProject
  let (typedProject, typeFailure) = typeProject S.empty (initialEnv configParams) parsedProject ordered
  checkedOrFailure files (maybe (Right ()) Left typeFailure)
  pure (typedAST . metadata $ typedProject M.! target)

-- | Render the generated @main@ file (task/emitter installation, the app init
-- entry point) from a program architecture, collapsing a codegen failure into
-- the returned 'Text'.
renderMainFile :: TerminaProgArch SemanticAnn -> Either Text Text
renderMainFile = renderMainFileWith configParams

-- | 'renderMainFile' under a given configuration.
renderMainFileWith :: TerminaConfig -> TerminaProgArch SemanticAnn -> Either Text Text
renderMainFileWith cfg = renderMainFileWithOn cfg TestPlatform

-- | 'renderMainFile' for a given target platform.
renderMainFileOn :: Platform -> TerminaProgArch SemanticAnn -> Either Text Text
renderMainFileOn = renderMainFileWithOn configParams

renderMainFileWithOn :: TerminaConfig -> Platform -> TerminaProgArch SemanticAnn -> Either Text Text
renderMainFileWithOn cfg plt = renderMainFileWithCases cfg plt []

-- | 'renderMainFile' with the cases of a unit test.
renderMainFileWithCases :: TerminaConfig -> Platform -> [NumberedCase] -> TerminaProgArch SemanticAnn -> Either Text Text
renderMainFileWithCases cfg plt cases progArch =
  case runGenMainFile cfg plt "main" 0 cases progArch of
    Left err -> Left . T.pack $ show err
    Right cFile -> Right $ runCPrinter False cFile

-- | Render the generated @config.h@ (the identifiers of the deployment) from a
-- program architecture, collapsing a codegen failure into the returned 'Text'.
renderConfigFile :: TerminaProgArch SemanticAnn -> Either Text Text
renderConfigFile = renderConfigFileWith configParams

-- | 'renderConfigFile' for the deployment of a test.
renderTestConfigFile :: TerminaProgArch SemanticAnn -> Either Text Text
renderTestConfigFile = renderConfigFileWith testConfigParams

renderConfigFileWith :: TerminaConfig -> TerminaProgArch SemanticAnn -> Either Text Text
renderConfigFileWith cfg progArch =
  case runGenConfigFile cfg TestPlatform "config" progArch of
    Left err -> Left . T.pack $ show err
    Right cFile -> Right $ runCPrinter False cFile

-- | Render the generated @init@ file (global object initialization and port
-- wiring) from the per-module basic-block programs, collapsing a codegen
-- failure into the returned 'Text'.
renderInitFile :: [(QualifiedName, AnnotatedProgram SemanticAnn)] -> Either Text Text
renderInitFile prjprogs =
  case runGenInitFile configParams TestPlatform "init" (fmap (fst . elaborateProgram M.empty) <$> prjprogs) of
    Left err -> Left . T.pack $ show err
    Right cFile -> Right $ runCPrinter False cFile

-- | The error code (@errorIdent@: \"SE-042\", \"BE-001\", \"AE-007\",
-- \"CF-…\") raised by the first failing pipeline stage for a single-module
-- program named @test@, or 'Nothing' if it compiles cleanly. This is the
-- single assertion point for every negative test, whatever stage the error
-- belongs to.
compileErrorCode :: String -> Maybe Text
compileErrorCode input = compileProjectErrorCode [("test", input)]

-- | Multi-module variant of 'compileErrorCode'.
compileProjectErrorCode :: [(QualifiedName, String)] -> Maybe Text
compileProjectErrorCode = compileProjectErrorCodeWith configParams

-- | 'compileErrorCode' for the deployment of a test, the only one that may
-- use test classes, test instances and the components of a unit test.
compileTestErrorCode :: String -> Maybe Text
compileTestErrorCode input =
  compileProjectErrorCodeWith testConfigParams [("test", input)]

-- | Multi-module variant of 'compileTestErrorCode'.
compileTestProjectErrorCode :: [(QualifiedName, String)] -> Maybe Text
compileTestProjectErrorCode = compileProjectErrorCodeWith testConfigParams

-- | The checked architecture of the deployment of a test.
runTestArchitecture :: String -> Either Failure (TerminaProgArch SemanticAnn)
runTestArchitecture input = fst <$> runFullProjectAppWith testConfigParams [("test", input)]

-- | 'runFullProjectApp' for the deployment of a test, in a module named @test@.
runTestApp :: String
  -> Either Failure (TerminaProgArch SemanticAnn, [(QualifiedName, AnnotatedProgram SemanticAnn)])
runTestApp input = runFullProjectAppWith testConfigParams [("test", input)]

-- | 'renderMainFile' for the deployment of a test.
renderTestMainFile :: (TerminaProgArch SemanticAnn, [(QualifiedName, AnnotatedProgram SemanticAnn)]) -> Either Text Text
renderTestMainFile (progArch, prjprogs) = do
  cases <- either (Left . pack) Right (typedCases (concatMap snd prjprogs))
  renderMainFileWithCases testConfigParams TestPlatform cases progArch

-- | The descriptor of a unit test in a module named @test@, and its stamp.
runTestDescriptor :: String -> Either Failure (BL.ByteString, Word32)
runTestDescriptor input = do
  result <- runProjectPipeline testConfigParams [("test", input)]
  cases <- either (\err -> Left (Failure (pack err) (pack err) (pack err))) Right
    (typedCases (concatMap (loweredAST . metadata) (M.elems (foldedModules result))))
  pure (genTestDescriptor testConfigParams (foldedModules result) (programArch result) cases)

-- | 'runFullProjectBuild' for the deployment of a test, in a module named @test@.
runTestBuild :: String -> Either Failure (M.Map QualifiedName Text)
runTestBuild input = runFullProjectBuildWith testConfigParams [("test", input)]

testConfigParams :: TerminaConfig
testConfigParams = configParams { deploymentKind = TestBuild (pack "test") }

-- | 'compileProjectErrorCode' under a given configuration, for an error that
-- only a project with a feature switched on can reach.
compileProjectErrorCodeWith :: TerminaConfig -> [(QualifiedName, String)] -> Maybe Text
compileProjectErrorCodeWith cfg =
  either (Just . failCode) (const Nothing) . runFullProjectBuildWith cfg

-- | The message the compiler prints for the first failing stage, which is what
-- the golden of messages fixes.
compileErrorMessage :: String -> Maybe Text
compileErrorMessage input = compileProjectErrorMessage [("test", input)]

-- | The message of the error of a one-module program without colour, as an
-- editor or a pipe gets it.
compilePlainErrorMessage :: String -> Maybe Text
compilePlainErrorMessage input =
  either (Just . failPlainMessage) (const Nothing) (runFullProjectBuild [("test", input)])

-- | Multi-module variant of 'compileErrorMessage'.
compileProjectErrorMessage :: [(QualifiedName, String)] -> Maybe Text
compileProjectErrorMessage =
  either (Just . failMessage) (const Nothing) . runFullProjectBuild

-- | Single-module convenience: build a one-module project named @test@ (the
-- name the IT/Codegen specs use) and return the rendered C for it, collapsing
-- any pipeline failure into the returned 'Text' so a spec can assert on it.
runFullBuild :: String -> Text
runFullBuild input = buildAndRenderModule "test" [("test", input)]

-- | The instrumented C of @target@ and the map of its coverage, or a failure in both.
runCoverageBuild :: QualifiedName -> [(QualifiedName, String)] -> (Text, Text)
runCoverageBuild target sources =
  let cfg = configParams { instrumentation = Coverage } in
  case runProjectPipeline cfg sources of
    Left err -> (failMessage err, failMessage err)
    Right result ->
      case M.lookup target (elaboratedModules result) of
        Nothing ->
          let msg = pack $ "Module not found in project: " ++ target in (msg, msg)
        Just eModule ->
          case runGenSourceFile cfg TestPlatform 1 target (elaboratedAST . metadata $ eModule) of
            Left err -> let msg = T.pack (show err) in (msg, msg)
            Right (cSourceFile, points, _) ->
              (runCPrinter False cSourceFile, renderCoverageMap "0.0.0" target "source-hash" target points)

-- | Build a project and return the rendered C of @target@, collapsing a
-- pipeline failure (or a missing target) into the returned 'Text'.
buildAndRenderModule :: QualifiedName -> [(QualifiedName, String)] -> Text
buildAndRenderModule target sources =
  case runFullProjectBuild sources of
    Left err -> failMessage err
    Right rendered ->
      M.findWithDefault
        (pack $ "Module not found in project: " ++ target)
        target rendered

-- Pipeline stages -----------------------------------------------------------

parseModule :: (QualifiedName, String) -> Either Failure (QualifiedName, ParsedModule)
parseModule (qname, src) =
  -- | The source name the parser stamps on every position is the name of the
  -- module, as in a real build, so that the error printer finds its source.
  case parseTerminaModule qname qname src of
    Left err -> Left (failure (M.singleton qname (pack src))
      (annotateError Internal (parseError err) :: ParsingErrors))
    Right (Termina comment imports prog) -> do
      deps <- mapM toDep imports
      pure (qname, TerminaModuleData qname qname deps [] (pack src) comment (ParsingData prog))

  where

    toDep (ModuleImport ident parsedAnn) =
      let ann = getLocation parsedAnn in
      case buildModuleName ann ident of
        Left perr ->
          let text = pack $ "Import error in " ++ qname ++ ": " ++ show perr
          in Left (Failure text text text)
        Right dep -> Right (ModuleDependency dep ann)

orderModules :: ParsedProject -> Either Failure [QualifiedName]
orderModules parsedProject =
  case sortProjectDepsOrLoop (M.map importedModules parsedProject) of
    Left loop -> Left (failure
      (M.map sourcecode (M.mapKeys id parsedProject))
      (annotateError Internal (EImportedFilesLoop loop) :: ParsingErrors))
    Right ordered -> Right ordered

renderModule :: TerminaConfig -> ElaboratedModule -> Either Failure Text
renderModule cfg eModule =
  case runGenSourceFile cfg TestPlatform 1 (qualifiedName eModule)
         (elaboratedAST . metadata $ eModule) of
    Left err -> Left (Failure (T.pack (show err)) (T.pack (show err)) (T.pack (show err)))
    Right (cSourceFile, _, _) ->Right $ runCPrinter False cSourceFile

-- Shared configuration ------------------------------------------------------

configParams :: TerminaConfig
configParams = defaultConfig "test" TestPlatform

initialEnv :: TerminaConfig -> Environment
initialEnv cfg = makeInitialGlobalEnv (Just cfg) TestPlatform
               (getPlatformInitialGlobalEnv cfg TestPlatform)


-- Error plumbing ------------------------------------------------------------

-- | The diagnostic code of an error (@errorIdent@: \"SE-042\", \"AE-007\"…).
--
-- Every internal/defensive constructor shares the code \"Internal\", which is
-- useless when a test fails on one. So for that single case we also append the
-- error's @show@ (which carries the actual constructor, e.g. @ENotConstant@),
-- truncated to keep the failure readable: \"Internal: ...ENotConstant...\".
-- | What a failing stage reports: the code every negative test asserts on, and
-- the message the user reads, coloured as a terminal shows it, which the golden
-- of messages fixes, and without colour, as an editor shows it.
data Failure = Failure
  {
    failCode :: Text
  , failMessage :: Text
  , failPlainMessage :: Text
  }

-- | The message is coloured, as a terminal shows it, so that the goldens keep
-- the escapes of the colour.
failure :: (ErrorMessage e, Show e) => M.Map FilePath Text -> e -> Failure
failure files err = Failure (errCode err) (toText True err files) (toText False err files)

errCode :: (ErrorMessage e, Show e) => e -> Text
errCode err =
  let code = errorIdent err in
  if code == pack "Internal"
    then code <> pack ": " <> pack (take 240 (show err))
    else code

-- | The result of a stage of the transpiler, or what its failure reports.
checkedOrFailure :: M.Map FilePath Text -> Either CheckFailure a -> Either Failure a
checkedOrFailure files =
  either (\f -> Left (Failure (code f) (failureMessage f True files) (failureMessage f False files))) Right

  where

    code :: CheckFailure -> Text
    code checkFailure =
      if failureCode checkFailure == pack "Internal"
        then failureCode checkFailure <> pack ": "
               <> pack (take 240 (failureShown checkFailure))
        else failureCode checkFailure
