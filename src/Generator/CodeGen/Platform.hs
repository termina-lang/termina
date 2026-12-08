{-# LANGUAGE ScopedTypeVariables #-}

module Generator.CodeGen.Platform where


import Configuration.Configuration
import ControlFlow.Architecture.Types
import ControlFlow.Architecture.Utils (isUnitTest)
import Semantic.Types

import System.FilePath
import Command.Utils
import Generator.LanguageC.Printer
import Command.Types
import Configuration.Platform
import Generator.CodeGen.Application.Glue
import Generator.CodeGen.Application.Makefile
import Command.Extern (ExternGroup)
import Generator.Makefile.Printer
import Generator.CodeGen.Application.Config
import Generator.TestDescriptor (genTestDescriptor)
import Core.TestCases (typedCases)
import Modules.Modules (metadata)
import qualified Data.ByteString.Lazy as BL
import qualified Data.Map.Strict as M
import qualified Data.Text.Encoding as TE

genPlatformCode :: Output -> TerminaConfig -> Platform -> LoweredProject -> TerminaProgArch SemanticAnn -> [ExternGroup] -> IO ()
genPlatformCode _ _ TestPlatform _ _ _ = return ()
genPlatformCode console params plt loweredProject progArchitecture externs = do
  cases <- if isTestBuild params
    then either (dieWithError console) return $ typedCases (concatMap (loweredAST . metadata) (M.elems loweredProject))
    else return []
  stamp <- if isTestBuild params
    then do
      let (descriptor, stamp) = genTestDescriptor params loweredProject progArchitecture cases
      writeIfChanged (destinationPath </> "test" <.> "json") (TE.decodeUtf8 (BL.toStrict descriptor))
      return stamp
    else return 0

  case runGenMainFile params plt mainFile stamp cases progArchitecture of
    Left err -> dieWithError console $ show err
    Right cMainFile -> checkCNames console M.empty plt cMainFile >> writeIfChanged mainFile (runCPrinter (lineDirectives params) cMainFile)

  case runGenConfigFile params plt configFile progArchitecture of
    Left err -> dieWithError console $ show err
    Right cConfigFile -> checkCNames console M.empty plt cConfigFile >> writeIfChanged configFile (runCPrinter (lineDirectives params) cConfigFile)

  writeIfChanged (destinationPath </> "Makefile") $
    runMakefilePrinter (genMakefile params loweredProject externs (isUnitTest progArchitecture))

  where

    destinationPath = outputFolder params
    mainFile = destinationPath </> "main" <.> "c"
    configFile = destinationPath </> "include" </> genConfigPathName
