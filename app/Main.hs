module Main (main) where

import Options.Applicative
import Utils.Version (terminaVersionLine)
import Command.New
import Command.Add
import Command.Restore
import Command.Update
import Command.Build
import Command.Deliver
import Command.Test
import Command.Run
import Command.Coverage
import Command.Trace
import Command.Try
import Command.LSP
import Command.Sched
import Command.Doctor
import Command.Platforms
import Command.Clean
import Command.Metrics
import Command.Utils (enterProject, runOutput)
import System.IO (BufferMode(LineBuffering), hSetBuffering, hSetEncoding, stderr, stdin, stdout, utf8)
import GHC.IO.Encoding (setLocaleEncoding)

data Command =
    New NewCmdArgs
    | Generate BuildCmdArgs
    | Build BuildCmdArgs
    | Deliver DeliverCmdArgs
    | Test TestCmdArgs
    | Run RunCmdArgs
    | Coverage CoverageCmdArgs
    | Trace TraceCmdArgs
    | Try TryCmdArgs
    | LSP LSPCmdArgs
    | Sched SchedCmdArgs
    | Add AddCmdArgs
    | Restore RestoreCmdArgs
    | Update UpdateCmdArgs
    | Verify VerifyCmdArgs
    | Doctor DoctorCmdArgs
    | Platforms PlatformsCmdArgs
    | Clean CleanCmdArgs
    | Metrics MetricsCmdArgs
    deriving Show

newCommandParser :: Parser Command
newCommandParser = New
    <$> newCmdArgsParser

addCommandParser :: Parser Command
addCommandParser = Add
    <$> addCmdArgsParser

restoreCommandParser :: Parser Command
restoreCommandParser = Restore
    <$> restoreCmdArgsParser

updateCommandParser :: Parser Command
updateCommandParser = Update
    <$> updateCmdArgsParser

verifyCommandParser :: Parser Command
verifyCommandParser = Verify
    <$> verifyCmdArgsParser

doctorCommandParser :: Parser Command
doctorCommandParser = Doctor
    <$> doctorCmdArgsParser

platformsCommandParser :: Parser Command
platformsCommandParser = Platforms
    <$> platformsCmdArgsParser

metricsCommandParser :: Parser Command
metricsCommandParser = Metrics
    <$> metricsCmdArgsParser

cleanCommandParser :: Parser Command
cleanCommandParser = Clean
    <$> cleanCmdArgsParser

generateCommandParser :: Parser Command
generateCommandParser = Generate
    <$> buildCmdArgsParser

buildCommandParser :: Parser Command
buildCommandParser = Build
    <$> buildCmdArgsParser

deliverCommandParser :: Parser Command
deliverCommandParser = Deliver
    <$> deliverCmdArgsParser

testCommandParser :: Parser Command
testCommandParser = Test
    <$> testCmdArgsParser

runCommandParser :: Parser Command
runCommandParser = Run
    <$> runCmdArgsParser

coverageCommandParser :: Parser Command
coverageCommandParser = Coverage
    <$> coverageCmdArgsParser

traceCommandParser :: Parser Command
traceCommandParser = Trace
    <$> traceCmdArgsParser

schedCommandParser :: Parser Command
schedCommandParser = Sched
    <$> schedCmdArgsParser

tryCommandParser :: Parser Command
tryCommandParser = Try
    <$> tryCmdArgsParser

lspCommandParser :: Parser Command
lspCommandParser = LSP
    <$> lspCmdArgsParser

commandParser :: Parser Command
commandParser = subparser
  ( withHelp "new" newCommandParser "Setup a new project"
 <> withHelp "add" addCommandParser "Add a dependency to the project or to one of its tests"
 <> withHelp "restore" restoreCommandParser "Bring back the copies in vendor/ that do not match termina.lock"
 <> withHelp "update" updateCommandParser "Resolve the tags of termina.yaml again, also those that termina.lock already has"
 <> withHelp "verify" verifyCommandParser "Check without network that vendor/ and termina.lock match termina.yaml"
 <> withHelp "generate" generateCommandParser "Generate the C code and the Makefile of the project"
 <> withHelp "build" buildCommandParser "Generate and compile the project"
 <> withHelp "deliver" deliverCommandParser "Build the self-contained deliverable of the project"
 <> withHelp "test" testCommandParser "Build and run the tests of the project, or list them"
 <> withHelp "run" runCommandParser "Build the application if needed and run it on its platform"
 <> withHelp "coverage" coverageCommandParser "Run the application or the tests with coverage, and write the report"
 <> withHelp "trace" traceCommandParser "Build the application with the points of the trace and run it, keeping the trace of the run"
 <> withHelp "metrics" metricsCommandParser "Measure the lines, the complexity and the coupling of the source, and write the report"
 <> withHelp "try" tryCommandParser "Translate a single file"
 <> withHelp "lsp" lspCommandParser "Start language server"
 <> withHelp "sched" schedCommandParser "Generate scheduling models"
 <> withHelp "doctor" doctorCommandParser "Report the OSAL, the tools and the toolchain of each platform found"
 <> withHelp "platforms" platformsCommandParser "List the supported platforms, and how GDB loads the boards"
 <> withHelp "clean" cleanCommandParser "Remove output/ and .termina/ of the project"
  )

  where

    -- | A command whose own --help lists its options
    withHelp name parser desc = command name (info (parser <**> helper) (progDesc desc))

main :: IO ()
main = do
    -- | Files, messages and the LSP channel are UTF-8 whatever the locale
    setLocaleEncoding utf8
    mapM_ (`hSetEncoding` utf8) [stdin, stdout, stderr]
    -- | The messages go in order with the errors and the output of make
    hSetBuffering stdout LineBuffering
    cmd <- customExecParser (prefs showHelpOnEmpty) $ info (commandParser <**> simpleVersioner ("termina " ++ terminaVersionLine) <**> helper)
        (fullDesc
            <> header "termina: a domain-specific language for real-time critical systems" )
    -- | The commands on a project run from its folder, which they look for
    -- from the current one up. The language server looks for it itself, and
    -- keeps running when there is none.
    -- | How the messages are written is decided once, for the whole run
    console <- runOutput
    case cmd of
        New cmdargs -> newCommand console cmdargs
        Generate cmdargs -> enterProject console >> generateCommand console cmdargs
        Build cmdargs -> enterProject console >> buildCommand console cmdargs
        Deliver cmdargs -> enterProject console >> deliverCommand console cmdargs
        Test cmdargs -> enterProject console >> testCommand console cmdargs
        Run cmdargs -> enterProject console >> runCommand console cmdargs
        Coverage cmdargs -> enterProject console >> coverageCommand console cmdargs
        Trace cmdargs -> enterProject console >> traceCommand console cmdargs
        Try cmdargs -> tryCommand console cmdargs
        LSP cmdargs -> lspCommand console cmdargs
        Sched cmdargs -> enterProject console >> schedCommand console cmdargs
        Add cmdargs -> enterProject console >> addCommand console cmdargs
        Restore cmdargs -> enterProject console >> restoreCommand console cmdargs
        Update cmdargs -> enterProject console >> updateCommand console cmdargs
        Verify cmdargs -> enterProject console >> verifyCommand console cmdargs
        Doctor cmdargs -> doctorCommand console cmdargs
        Platforms cmdargs -> platformsCommand console cmdargs
        Clean cmdargs -> enterProject console >> cleanCommand cmdargs
        Metrics cmdargs -> enterProject console >> metricsCommand console cmdargs
