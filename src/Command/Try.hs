module Command.Try (
    tryCmdArgsParser, tryCommand, TryCmdArgs
) where

import Options.Applicative
import Control.Monad
import Command.Utils
import Modules.Modules
import Command.Types
import System.FilePath
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified Data.Map.Strict as M
import Parser.Parsing (parseTerminaModule)
import Generator.LanguageC.Printer (runCPrinter)
import Semantic.TypeChecking (runTypeChecking, typeTerminaModule)
import Generator.CodeGen.Module (runGenSourceFile, runGenHeaderFile)
import Command.Pipeline (foldProject, analyseValues)
import Core.AST
import Configuration.Configuration 
import Configuration.Platform
import Utils.Errors
import Parser.Errors
import Utils.Annotations
import Text.Parsec.Error
import Semantic.Environment
import Generator.Monadic (emptyMonadicTypes)
import qualified Data.Set as S

-- | Data type for the "try" command arguments
data TryCmdArgs =
    TryCmdArgs
        FilePath -- ^ Path of the file to translate
        Bool -- ^ Check variable usage
        Bool -- ^ Print header file
        Bool -- ^ Debug build
    deriving (Show,Eq)

-- | Parser for the "new" command arguments
tryCmdArgsParser :: Parser TryCmdArgs
tryCmdArgsParser = TryCmdArgs
    <$> argument str (metavar "FILE"
        <> help "Path of the file to translate")
    <*> switch (long "no-usage-checking" <> help "Disable variable usage checking")
    <*> switch (long "print-header" <> help "Print header file")
    <*> switch (long "debug" <> help "Debug build")

-- | Load Termina file 
loadSingleModule ::
  -- | Whether the messages are coloured
  Output
  -- | Path of the file to load
  -> FilePath
  -> IO ParsedModule
loadSingleModule console filePath = do
    let noExtension = dropExtension filePath
    -- read it
    src_code <- TIO.readFile filePath
    -- parse it
    case parseTerminaModule noExtension filePath (T.unpack src_code) of
        Left err -> 
            let pErr = annotateError (Position filePath (errorPos err) (parseErrorEnd src_code err)) (parseError err)
                fileMap = M.singleton filePath src_code
            in
            dieWithReport (toText (outputColor console) pErr fileMap)
        Right term -> do
            -- Imported modules are ignored
            return $ TerminaModuleData noExtension filePath [] [] src_code (moduleDoc term) (ParsingData . frags $ term)

typeSingleModule :: Output -> ParsedModule -> IO TypedModule
typeSingleModule console parsedModule = do
    let config = defaultConfig "test" TestPlatform
        result = runTypeChecking (makeInitialGlobalEnv (Just config) TestPlatform []) (typeTerminaModule (S.singleton (qualifiedName parsedModule)) . parsedAST . metadata $ parsedModule)
    case result of
        (Left err) ->
            let sourceFilesMap = M.fromList [(fullPath parsedModule, sourcecode parsedModule)] in
            dieWithReport (toText (outputColor console) err sourceFilesMap)
        (Right (typedProgram, _)) -> 
            return $ TerminaModuleData
                    (qualifiedName parsedModule)
                    (fullPath parsedModule)
                    [] []
                    (sourcecode parsedModule)
                    (moduleComment parsedModule)
                    (SemanticData typedProgram)

-- | Folds the constants of the module, analyses its values, elaborates its
-- run-time checks and checks its side effects, as the build does, so the code
-- generator receives the program it expects.
elaborateSingleModule :: Output -> BasicBlocksModule -> IO ElaboratedModule
elaborateSingleModule console bbModule = do
    let config = defaultConfig "test" TestPlatform
        qname = qualifiedName bbModule
        project = M.singleton qname bbModule
        files = projectSourceFiles project
    (foldedProject, constEnvs, constProofs) <- orDieWithFailure console files (foldProject config TestPlatform project [qname])
    valueProofs <- orDieWithFailure console files (analyseValues TestPlatform constEnvs foldedProject [qname])
    let (elaboratedProject, _) = elaborateProject [constProofs, valueProofs] foldedProject
    orDieWithFailure console files (maybe (Right ()) (Left . checkFailure) (sideEffectCheckModules TestPlatform elaboratedProject))
    return $ elaboratedProject M.! qname

printSourceModule :: Output -> Bool -> ElaboratedModule -> IO ()
printSourceModule console debugBuild eModule = do
    let tAST = elaboratedAST . metadata $ eModule
        config = defaultConfig "test" TestPlatform
    case runGenSourceFile config TestPlatform 1 (qualifiedName eModule) tAST of
        Left err -> dieWithError console $ show err
        Right (cSourceFile, _, _) ->TIO.putStrLn $ runCPrinter debugBuild cSourceFile

printHeaderModule :: Output -> Bool -> ElaboratedModule -> IO ()
printHeaderModule console debugBuild eModule = do
    let tAST = elaboratedAST . metadata $ eModule
        configParams = defaultConfig "test" TestPlatform
        moduleDeps = (\(ModuleDependency qname _) -> qname) <$> importedModules eModule
    case runGenHeaderFile configParams TestPlatform (qualifiedName eModule) moduleDeps (moduleComment eModule) tAST emptyMonadicTypes M.empty of
        Left err -> dieWithError console $ show err
        Right (cHeaderFile, _) -> TIO.putStrLn $ runCPrinter debugBuild cHeaderFile

-- | Command handler for the "try" command
tryCommand :: Output -> TryCmdArgs -> IO ()
tryCommand console (TryCmdArgs targetFile noUsageChecking printHeader debugBuild) = do
    -- | Load and parse the module
    terminaModule <- loadSingleModule console targetFile
    -- | Type check the module
    typedModule <- typeSingleModule console terminaModule
    -- | Lower the module
    case lowerTypedModule typedModule of
        Left err ->
            let sourceFilesMap = M.fromList [(fullPath typedModule, sourcecode typedModule)] in
            dieWithReport (toText (outputColor console) err sourceFilesMap)
        Right bbModule -> do
            mapM_
                (\err ->
                    let sourceFilesMap = M.fromList [(fullPath bbModule, sourcecode bbModule)] in
                    dieWithReport (toText (outputColor console) err sourceFilesMap))
                $ basicBlockPathsCheckModule bbModule
            -- | Check variable usage (if enabled)
            unless noUsageChecking (
                    mapM_
                        (\err ->
                            let sourceFilesMap = M.fromList [(fullPath bbModule, sourcecode bbModule)] in
                            dieWithReport (toText (outputColor console) err sourceFilesMap))
                        $ boxUsageCheckModule bbModule
                )
            eModule <- elaborateSingleModule console bbModule
            if printHeader then
                -- | Print the resulting header file into the standard output
                printHeaderModule console debugBuild eModule
            else
                -- | Print the resulting source file into the standard output
                printSourceModule console debugBuild eModule




