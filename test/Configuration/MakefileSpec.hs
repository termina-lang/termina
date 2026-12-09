-- | The parts of the generated Makefile that come from the configuration of
-- the project and not from its modules.
module Configuration.MakefileSpec (spec) where

import Configuration.Configuration
import Configuration.Platform (Platform(TestPlatform))
import Generator.CodeGen.Application.Makefile (genMakefile)
import Generator.Makefile.Printer (runMakefilePrinter)

import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Test.Hspec

makefileFor :: TerminaConfig -> String
makefileFor config = T.unpack . runMakefilePrinter $ genMakefile config M.empty [] False

spec :: Spec
spec = describe "Makefile: project configuration" $ do

  it "lets the environment choose the OSAL directory" $
    makefileFor (defaultConfig "test" TestPlatform) `shouldContain` "TERMINA_OSAL_DIR ?= /opt/termina/osal\n"

  it "passes no buffer size when the project keeps the defaults" $
    makefileFor (defaultConfig "test" TestPlatform) `shouldNotContain` "BUFFER_SIZE"

  it "passes the buffer sizes of sys_print and sys_read as flags" $ do
    let config = (defaultConfig "test" TestPlatform) {
            sysPrintOutputBufferSize = 512,
            sysReadInputBufferSize = 64
          }
    mapM_ (\line -> makefileFor config `shouldContain` line)
      [ "CFLAGS+=-DTERMINA__SYS_PRINT__OUTPUT_BUFFER_SIZE=512\n"
      , "CFLAGS+=-DTERMINA__SYS_READ__INPUT_BUFFER_SIZE=64\n"
      ]

  it "passes the sizes of the path and of the data of sys_file as flags" $ do
    let config = (defaultConfig "test" TestPlatform) {
            sysFilePathSize = 128,
            sysFileBufferSize = 1024
          }
    mapM_ (\line -> makefileFor config `shouldContain` line)
      [ "CFLAGS+=-DTERMINA__SYS_FILE__PATH_SIZE=128\n"
      , "CFLAGS+=-DTERMINA__SYS_FILE__BUFFER_SIZE=1024\n"
      ]

  it "names the files of the project relative to its folder in the debugging information" $
    mapM_ (\line -> makefileFor (defaultConfig "test" TestPlatform) { outputFolder = "output/tests/hk/posix-gcc" } `shouldContain` line)
      [ "TERMINA_PROJECT_DIR:=$(abspath $R/../../../..)\n"
      , "CFLAGS+=-ffile-prefix-map=$(TERMINA_PROJECT_DIR)=.\n"
      , "@cd $(TERMINA_PROJECT_DIR) && $(CC) $(CFLAGS)"
      ]

  it "rebuilds every object and the binary when the tools or the flags change" $
    mapM_ (\line -> makefileFor (defaultConfig "test" TestPlatform) `shouldContain` line)
      [ "TERMINA_FLAGS_FILE:=$(OBJ_DIR_NAME)/flags\n"
      , "TERMINA_FLAGS=$(CC) $(AS) $(CFLAGS) $(CPPFLAGS) $(ASMFLAGS) $(LDFLAGS) $(TERMINA_OSAL_ID)\n"
      , "$(TERMINA_FLAGS_FILE): termina-flags\n"
      , "$(OBJ_DIR_NAME)/termina/%.o: $(TERMINA_OSAL_DIR)/%.c $(TERMINA_FLAGS_FILE)\n"
      , "$(OBJ_DIR_NAME)/%.o: $(R)/%.c $(TERMINA_FLAGS_FILE)\n"
      , "$(TARGET): $(OBJS) $(TERMINA_FLAGS_FILE) $(TERMINA_LINKER_SCRIPTS)\n"
      ]

  it "rebuilds everything when another OSAL is behind the same path" $
    makefileFor (defaultConfig "test" TestPlatform) `shouldContain`
      "TERMINA_OSAL_ID:=$(realpath $(TERMINA_OSAL_DIR)) $(shell cat $(TERMINA_OSAL_DIR)/VERSION 2>/dev/null)\n"

  it "links the binary again when a linker script of the flags changes" $
    makefileFor (defaultConfig "test" TestPlatform) `shouldContain`
      "TERMINA_LINKER_SCRIPTS=$(patsubst -T%, %, $(filter -T%, $(LDFLAGS)))\n"

  it "names the linker script of the project before the platform.mk, which reads it" $ do
    let makefile = makefileFor (defaultConfig "test" TestPlatform) { outputFolder = "output/app", linkerScript = Just "ld/linkcmds" }
    makefile `shouldContain` "TERMINA_LINKER_SCRIPT:=$(abspath $R/../../ld/linkcmds)\n\ninclude $(TERMINA_OSAL_DIR)/platform/$(PLATFORM)/platform.mk\n"
    makefileFor (defaultConfig "test" TestPlatform) `shouldNotContain` "TERMINA_LINKER_SCRIPT:="

  it "puts the binary alone in bin and the files of the build in obj" $
    mapM_ (\line -> makefileFor (defaultConfig "test" TestPlatform) `shouldContain` line)
      [ "TARGET_DIR_NAME:=$R/bin\n"
      , "OBJ_DIR_NAME:=$R/obj\n"
      , "TARGET:=$(TARGET_DIR_NAME)/$(PROJECT_NAME)\n"
      , "MODULE_OBJS:=$(patsubst $R/%.c, $(OBJ_DIR_NAME)/%.o, $(filter $R/src/%, $(SRCS)))\n"
      ]

  it "deletes the target of a recipe that fails" $
    makefileFor (defaultConfig "test" TestPlatform) `shouldContain` ".DELETE_ON_ERROR:"

  it "builds the test runtime only in a test, and the test clock only in a unit test" $ do
    let testConfig = (defaultConfig "test" TestPlatform) { deploymentKind = TestBuild (T.pack "hk") }
        unitMakefile = T.unpack . runMakefilePrinter $ genMakefile testConfig M.empty [] True
        concurrentMakefile = T.unpack . runMakefilePrinter $ genMakefile testConfig M.empty [] False
    -- Before the platform.mk, which reads it
    unitMakefile `shouldContain` "TERMINA_TEST:=1\nCFLAGS+=-DTERMINA__TEST__CLOCK\n"
    concurrentMakefile `shouldContain` "TERMINA_TEST:=1\n"
    concurrentMakefile `shouldNotContain` "TERMINA__TEST__CLOCK"
    makefileFor (defaultConfig "test" TestPlatform) `shouldNotContain` "TERMINA_TEST"

  it "adds the descriptor of a test of either level to its binary" $ do
    let testConfig = (defaultConfig "test" TestPlatform) { deploymentKind = TestBuild (T.pack "hk") }
        unitMakefile = T.unpack . runMakefilePrinter $ genMakefile testConfig M.empty [] True
        concurrentMakefile = makefileFor testConfig
    unitMakefile `shouldContain` "$(TARGET): $(OBJS) $(TERMINA_FLAGS_FILE) $(TERMINA_LINKER_SCRIPTS) $R/test.json\n"
    unitMakefile `shouldContain` "$(OBJCOPY) --add-section .termina_test=$R/test.json $@;"
    concurrentMakefile `shouldContain` "$(TARGET): $(OBJS) $(TERMINA_FLAGS_FILE) $(TERMINA_LINKER_SCRIPTS) $R/test.json\n"
    concurrentMakefile `shouldContain` "$(OBJCOPY) --add-section .termina_test=$R/test.json $@;"
    makefileFor (defaultConfig "test" TestPlatform) `shouldNotContain` "test.json"

  it "hashes the binary without the descriptor of a test, which the deliverable does not add" $
    makefileFor (defaultConfig "test" TestPlatform) `shouldContain` "$(OBJCOPY) --strip-debug --remove-section=.termina_test $$o $$o.stripped"
