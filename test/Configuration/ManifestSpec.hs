-- | The manifest, "termina.yaml": its parsing, the configuration of each
-- deployment derived from it, and the check of the folders of the project.
module Configuration.ManifestSpec (spec) where

import Configuration.Configuration
import Configuration.Manifest
import Configuration.Platform

import Control.Monad (forM_)
import qualified Data.ByteString.Char8 as BS
import Data.Either (isLeft, isRight)
import Data.List (isInfixOf)
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Yaml (decodeEither')
import System.Directory
import System.FilePath
import Test.Hspec

project, app, pynqApp :: String
project = "project:\n  name: test\n  version: 0.1.0\n  manifest-version: 1\n"
app = "app:\n  platform: rtems5-leon3sf-nexysa7\n  profile: release\n"
pynqApp = "app:\n  platform: rtems6-zynq7000-pynqz2\n  profile: release\n"

parsed :: String -> Either String Manifest
parsed = either (Left . show) parseManifest . decodeEither' . BS.pack

failsWith :: String -> String -> Expectation
failsWith input message =
  case parsed input of
    Left err -> err `shouldSatisfy` isInfixOf message
    Right _ -> expectationFailure "the manifest was accepted"

-- | A project in a fresh folder, made of the given files.
withProject :: String -> [FilePath] -> String -> (FilePath -> Manifest -> IO a) -> IO a
withProject label files yaml action = do
  tmp <- getTemporaryDirectory
  let root = tmp </> "termina-manifest-spec" </> label
  removePathForcibly root
  forM_ files $ \f -> do
    createDirectoryIfMissing True (root </> takeDirectory f)
    writeFile (root </> f) ""
  case parsed yaml of
    Left err -> fail err
    Right manifest -> action root manifest

spec :: Spec
spec = describe "Manifest" $ do

  describe "parsing" $ do

    it "reads an application" $
      fmap manifestNature (parsed (project ++ app))
        `shouldBe` Right (Application (AppDeployment RTEMS5LEON3SFNEXYSA7 Release Nothing Nothing Nothing))

    it "reads the linker script of an application" $
      fmap manifestNature (parsed (project ++ app ++ "  linker-script: ld/linkcmds\n"))
        `shouldBe` Right (Application (AppDeployment RTEMS5LEON3SFNEXYSA7 Release Nothing (Just "ld/linkcmds") Nothing))

    it "rejects a linker script on a platform that takes none" $
      (project ++ "app:\n  platform: posix-gcc\n  profile: release\n  linker-script: ld/linkcmds\n")
        `failsWith` "app.linker-script: the platform posix-gcc takes no linker script"

    it "rejects a linker script outside the project" $
      (project ++ app ++ "  linker-script: ../linkcmds\n")
        `failsWith` "app.linker-script: ../linkcmds is outside the project"

    it "reads a library" $
      fmap manifestNature (parsed (project ++ "exports:\n  - drivers.gaisler\n"))
        `shouldBe` Right (Library [Prefix [T.pack "drivers", T.pack "gaisler"]])

    it "rejects an output section, since the output is fixed" $
      (project ++ "output:\n  folder: build\n" ++ app) `failsWith` "unknown field \"output\""

    it "rejects a manifest without manifest-version" $
      ("project:\n  name: test\n  version: 0.1.0\n" ++ app) `failsWith` "no project.manifest-version"

    it "rejects the flat manifest of earlier versions" $
      "name: test\nplatform: posix-gcc\nsource-modules: src\noutput-folder: output\nbuilder: make\n"
        `failsWith` "no project.manifest-version"

    it "rejects an unknown manifest-version" $
      ("project:\n  name: test\n  version: 0.1.0\n  manifest-version: 2\n" ++ app)
        `failsWith` "manifest-version 2 is not supported"

    it "reads the stylesheet of the coverage report" $
      fmap (coverageStyle . manifestCoverage) (parsed (project ++ app ++ "coverage:\n  style: docs/coverage.css\n"))
        `shouldBe` Right (Just "docs/coverage.css")

    it "rejects a stylesheet outside the project" $
      (project ++ app ++ "coverage:\n  style: ../coverage.css\n")
        `failsWith` "coverage.style: ../coverage.css is outside the project"

    it "rejects an unknown field in the coverage section" $
      (project ++ app ++ "coverage:\n  css: docs/coverage.css\n")
        `failsWith` "unknown field \"css\""

    it "suggests the field closest to an unknown one" $
      (project ++ "app:\n  paltform: posix-gcc\n  profile: release\n")
        `failsWith` "did you mean \"platform\"?"

    it "rejects a project with both exports and app" $
      (project ++ app ++ "exports:\n  - drivers\n") `failsWith` "not both"

    it "rejects a project with neither exports nor app" $
      project `failsWith` "needs either exports"

    it "rejects an SSH dependency, with its https:// form and the rule to keep SSH" $ do
      let ssh = "Use https://github.com/uah/drivers instead.\n"
            ++ "If you want git to clone it over SSH, run this once on your computer:\n"
            ++ "  git config --global url.\"git@github.com:\".insteadOf \"https://github.com/\"\n"
      (project ++ app ++ "dependencies:\n  - git: git@github.com:uah/drivers\n    tag: v1\n") `failsWith` ssh
      (project ++ app ++ "dependencies:\n  - git: ssh://git@github.com/uah/drivers\n    tag: v1\n") `failsWith` ssh

    it "rejects a rev that YAML reads as a number" $
      (project ++ app ++ "dependencies:\n  - git: https://github.com/a/b\n    tag: 1.10\n")
        `failsWith` "dependencies[0].tag: is read as a number. Write the tag in quotes, as in tag: \"1.10\""

    it "rejects a dependency that is not https" $
      (project ++ app ++ "dependencies:\n  - git: http://example.com/a/b\n    tag: v1\n")
        `failsWith` "dependencies[0].git: http://example.com/a/b is not an https:// URL, and dependencies are fetched with https://"

    it "rejects a tick that does not divide 1000000" $
      (project ++ "app:\n  platform: posix-gcc\n  profile: release\n  microseconds-per-tick: 7\n")
        `failsWith` "app.microseconds-per-tick: must divide 1000000 exactly"

    it "rejects a test without platforms" $
      (project ++ app ++ "tests:\n  hk:\n    platforms: []\n    timeout: 10\n")
        `failsWith` "tests.hk.platforms: lists no platform"

    it "rejects a test name that is not snake_case" $
      (project ++ app ++ "tests:\n  HkTask:\n    platforms: [posix-gcc]\n    timeout: 10\n")
        `failsWith` "tests.HkTask: the name of a test is lowercase snake_case"

    it "reads the entry of a test" $
      fmap (M.toList . manifestTests)
        (parsed (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc, rtems5-leon3sf-nexysa7]\n    timeout: 10\n"))
        `shouldBe` Right [(T.pack "hk", TestEntry [POSIXGCC, RTEMS5LEON3SFNEXYSA7] 10 defaultTestLogSize Nothing Nothing emptyExternConfig [] M.empty M.empty [])]

    it "reads the times of the platform that a test measures" $
      fmap (M.map testPlatformTiming . manifestTests)
        (parsed (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"
                   ++ "    platform-timing: [tick, lock-irq]\n"))
        `shouldBe` Right (M.fromList [(T.pack "hk", [CostTick, CostLock LockIrq])])

    it "rejects a time of the platform that does not exist" $
      (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n    platform-timing: [lock-spin]\n")
        `failsWith` ("tests.hk.platform-timing[0]: lock-spin is not a time of the platform: tick, context-switch, isr-switch, "
                     ++ "event-reception, timer-to-task, interrupt-to-task, lock, alloc or free with the type of lock, as lock-irq, "
                     ++ "or syscall with the name of the system call, as syscall-clock_get_uptime")

    it "reads the linker script of a test on one of its platforms" $
      fmap (M.map testLinkerScripts . manifestTests)
        (parsed (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc, rtems5-leon3sf-nexysa7]\n    timeout: 10\n"
                   ++ "    linker-script:\n      rtems5-leon3sf-nexysa7: ld/linkcmds\n"))
        `shouldBe` Right (M.fromList [(T.pack "hk", M.fromList [(T.pack "rtems5-leon3sf-nexysa7", "ld/linkcmds")])])

    it "rejects the linker script of a test on a platform it does not run on" $
      (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"
         ++ "    linker-script:\n      rtems5-leon3sf-nexysa7: ld/linkcmds\n")
        `failsWith` "tests.hk.linker-script.rtems5-leon3sf-nexysa7: the test does not run on rtems5-leon3sf-nexysa7"

    it "rejects the linker script of a test on a platform that takes none" $
      (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"
         ++ "    linker-script:\n      posix-gcc: ld/linkcmds\n")
        `failsWith` "tests.hk.linker-script.posix-gcc: the platform posix-gcc takes no linker script"

    it "reads the XSDB script of an application on the PYNQ" $
      fmap manifestNature (parsed (project ++ pynqApp ++ "  xsdb-init: assets/xsdb/init.tcl\n"))
        `shouldBe` Right (Application (AppDeployment RTEMS6ZYNQ7000PYNQZ2 Release Nothing Nothing (Just "assets/xsdb/init.tcl")))

    it "rejects an XSDB script on a platform not prepared through XSDB" $
      (project ++ app ++ "  xsdb-init: assets/xsdb/init.tcl\n")
        `failsWith` "app.xsdb-init: the platform rtems5-leon3sf-nexysa7 is not prepared through XSDB"

    it "rejects the XSDB script of a test on a platform it does not run on" $
      (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"
         ++ "    xsdb-init:\n      rtems6-zynq7000-pynqz2: assets/xsdb/init.tcl\n")
        `failsWith` "tests.hk.xsdb-init.rtems6-zynq7000-pynqz2: the test does not run on rtems6-zynq7000-pynqz2"

  describe "deployments" $ do

    let withXsdb = project ++ pynqApp ++ "  xsdb-init: assets/xsdb/init.tcl\n"
          ++ "tests:\n  hk:\n    platforms: [posix-gcc, rtems6-zynq7000-pynqz2]\n    timeout: 10\n"
          ++ "  own:\n    platforms: [rtems6-zynq7000-pynqz2]\n    timeout: 10\n"
          ++ "    xsdb-init:\n      rtems6-zynq7000-pynqz2: assets/xsdb/other.tcl\n"
        xsdbOf m t plt = xsdbInit (testConfig m (T.pack t) (manifestTests m M.! T.pack t) plt Debug)

    it "gives a test on the platform of the application its XSDB script" $
      fmap (\m -> (xsdbOf m "hk" RTEMS6ZYNQ7000PYNQZ2, xsdbOf m "hk" POSIXGCC)) (parsed withXsdb)
        `shouldBe` Right (Just "assets/xsdb/init.tcl", Nothing)

    it "keeps the XSDB script of a test that has its own" $
      fmap (\m -> xsdbOf m "own" RTEMS6ZYNQ7000PYNQZ2) (parsed withXsdb)
        `shouldBe` Right (Just "assets/xsdb/other.tcl")

    let withTick = project ++ "app:\n  platform: rtems5-leon3sf-nexysa7\n  profile: release\n  microseconds-per-tick: 1000\n"
          ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"
          ++ "  timing:\n    platforms: [posix-gcc]\n    timeout: 10\n    microseconds-per-tick: 500\n"

    it "gives a test without a tick the one of the application" $
      case parsed withTick of
        Right m -> microsecondsPerTick (testConfig m (T.pack "hk") (manifestTests m M.! T.pack "hk") POSIXGCC Debug) `shouldBe` 1000
        Left err -> expectationFailure err

    it "keeps the tick of a test that sets its own" $
      case parsed withTick of
        Right m -> microsecondsPerTick (testConfig m (T.pack "timing") (manifestTests m M.! T.pack "timing") POSIXGCC Debug) `shouldBe` 500
        Left err -> expectationFailure err

    it "gives a test the size of its record and the stack of its harness" $
      case parsed (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"
                     ++ "    test-log-size: 2048\n    harness-stack-size: 8192\n") of
        Right m -> do
          let config = testConfig m (T.pack "hk") (manifestTests m M.! T.pack "hk") POSIXGCC Debug
          recordCapacity config `shouldBe` 2048
          harnessStackSize config `shouldBe` Just 8192
        Left err -> expectationFailure err

    it "gives a test that says nothing the default record and the stack of the platform" $
      case parsed withTick of
        Right m -> do
          let config = testConfig m (T.pack "hk") (manifestTests m M.! T.pack "hk") POSIXGCC Debug
          recordCapacity config `shouldBe` defaultTestLogSize
          harnessStackSize config `shouldBe` Nothing
        Left err -> expectationFailure err

    it "rejects a harness stack size that is not positive" $
      failsWith (project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n    harness-stack-size: 0\n")
        "tests.hk.harness-stack-size: must be positive"

    it "builds each test on each platform into its own folder" $
      case parsed withTick of
        Right m -> outputFolder (testConfig m (T.pack "hk") (manifestTests m M.! T.pack "hk") POSIXGCC Debug)
          `shouldBe` "output" </> "tests" </> "hk" </> "posix-gcc"
        Left err -> expectationFailure err

    it "prints every deployment with the #line pragmas and as plain C, each in its folder" $
      case parsed withTick of
        Right m -> map (\d -> map (\c -> (outputFolder c, lineDirectives c)) [deploymentConfig d, deploymentPlainConfig d])
            (maybe [] pure (appDeployment m) ++ [testDeployment m (T.pack "hk") (manifestTests m M.! T.pack "hk") POSIXGCC Release])
          `shouldBe`
            [ [("output" </> "app", True), ("output" </> "plain" </> "app", False)]
            , [ ("output" </> "tests" </> "hk" </> "posix-gcc", True)
              , ("output" </> "plain" </> "tests" </> "hk" </> "posix-gcc", False) ] ]
        Left err -> expectationFailure err

    it "has no application in a library" $
      fmap appConfig (parsed (project ++ "exports:\n  - drivers\n")) `shouldBe` Right Nothing

  describe "layout" $ do

    let testsYaml = project ++ app ++ "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"

    it "accepts a project that matches its manifest" $
      withProject "ok" ["app/app.fin", "src/obdh/tasks/hk.fin", "tests/hk/test.fin", "tests/hk/src/fakes/clock.fin"] testsYaml
        (\root m -> checkLayout root m) `shouldReturn` []

    it "reports every mismatch at once" $ do
      errors <- withProject "bad" ["app/app.fin", "app/other.fin", "src/top.fin", "src/Obdh/hk.fin", "tests/extra/test.fin"] testsYaml
        (\root m -> checkLayout root m)
      -- app/other.fin, src/top.fin, src/Obdh, tests/extra undeclared, tests/hk missing
      length errors `shouldBe` 5

    it "rejects a module of a test with the name of one of the project" $ do
      errors <- withProject "shadow" ["app/app.fin", "src/util/maths.fin", "tests/hk/test.fin", "tests/hk/src/util/maths.fin"] testsYaml
        (\root m -> checkLayout root m)
      errors `shouldBe` ["tests/hk/src/util/maths.fin: the project has a module with the same name in src/"]

    it "rejects an app/ folder in a library" $ do
      errors <- withProject "lib" ["app/app.fin"] (project ++ "exports:\n  - drivers\n")
        (\root m -> checkLayout root m)
      errors `shouldSatisfy` any (isInfixOf "cannot have an app/ folder")

    it "rejects an application without app/" $ do
      errors <- withProject "noapp" ["src/obdh/hk.fin"] (project ++ app)
        (\root m -> checkLayout root m)
      errors `shouldSatisfy` any (isInfixOf "there is no app/ folder")

    it "rejects a linker script that does not exist" $ do
      errors <- withProject "noscript" ["app/app.fin"] (project ++ app ++ "  linker-script: ld/linkcmds\n")
        (\root m -> checkLayout root m)
      errors `shouldBe` ["termina.yaml: the linker script ld/linkcmds does not exist"]

    it "rejects a stylesheet of the coverage report that does not exist" $ do
      errors <- withProject "nostyle" ["app/app.fin"] (project ++ app ++ "coverage:\n  style: docs/coverage.css\n")
        (\root m -> checkLayout root m)
      errors `shouldBe` ["termina.yaml: the stylesheet docs/coverage.css does not exist"]

    it "reports once a missing linker script that the application and a test share" $ do
      errors <- withProject "sharedscript" ["app/app.fin", "tests/hk/test.fin"]
        (project ++ app ++ "  linker-script: ld/linkcmds\n"
           ++ "tests:\n  hk:\n    platforms: [rtems5-leon3sf-nexysa7]\n    timeout: 10\n"
           ++ "    linker-script:\n      rtems5-leon3sf-nexysa7: ld/linkcmds\n")
        (\root m -> checkLayout root m)
      errors `shouldBe` ["termina.yaml: the linker script ld/linkcmds does not exist"]

  it "writes a manifest for a new application that it reads back" $
    parsed (newApplicationManifest "demo" POSIXGCC) `shouldSatisfy` isRight

  it "writes a manifest for a new library that it reads back, with the prefix given or with none" $ do
    fmap manifestNature (parsed (newLibraryManifest "drivers-stm32" (Just "drivers.stm32")))
      `shouldBe` Right (Library [Prefix [T.pack "drivers", T.pack "stm32"]])
    fmap manifestNature (parsed (newLibraryManifest "drivers-stm32" Nothing)) `shouldBe` Right (Library [])

  it "keeps as text a name or a prefix that YAML would read as a boolean or a number" $ do
    fmap (projectName . manifestProject) (parsed (newApplicationManifest "n" POSIXGCC)) `shouldBe` Right (T.pack "n")
    fmap (projectName . manifestProject) (parsed (newApplicationManifest "123" POSIXGCC)) `shouldBe` Right (T.pack "123")
    fmap manifestNature (parsed (newLibraryManifest "on" (Just "no")))
      `shouldBe` Right (Library [Prefix [T.pack "no"]])

  describe "new tests" $ do

    let nexys = project ++ app

    it "runs a new test on the host and on the platform of the application" $
      fmap defaultTestPlatforms (parsed nexys) `shouldBe` Right [POSIXGCC, RTEMS5LEON3SFNEXYSA7]

    it "adds a tests section at the end when there is none" $
      addTestEntry nexys "hk" [POSIXGCC] 10
        `shouldBe` Right (nexys ++ "\ntests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n")

    it "adds the entry at the end of the tests section, keeping the rest" $ do
      let original = project ++ "tests:   # unit tests\n    old:\n        platforms: [posix-gcc]\n        timeout: 5\n\n# the application\n" ++ app
      addTestEntry original "hk" [POSIXGCC] 10
        `shouldBe` Right (project ++ "tests:   # unit tests\n    old:\n        platforms: [posix-gcc]\n        timeout: 5\n"
          ++ "    hk:\n        platforms: [posix-gcc]\n        timeout: 10\n\n# the application\n" ++ app)

    it "gives a manifest that reads back with the new test" $
      (addTestEntry nexys "hk" [POSIXGCC, RTEMS5LEON3SFNEXYSA7] 10 >>= parsed) `shouldSatisfy`
        either (const False) (M.member (T.pack "hk") . manifestTests)

    it "refuses a tests section in flow style" $
      addTestEntry (project ++ app ++ "tests: {}\n") "hk" [POSIXGCC] 10 `shouldSatisfy` isLeft

  describe "new dependencies" $ do

    let nexys = project ++ app
        pus = T.pack "https://github.com/acme/pus"
        v1 = T.pack "v0.3.1"
        hk = "tests:\n  hk:\n    platforms: [posix-gcc]\n    timeout: 10\n"

    it "adds a dependencies section at the end when there is none" $
      addDependencyEntry nexys Nothing pus v1
        `shouldBe` Right (nexys ++ "\ndependencies:\n  - git: https://github.com/acme/pus\n    tag: \"v0.3.1\"\n")

    it "adds the entry at the end of the dependencies, keeping the rest" $ do
      let original = project ++ "dependencies:   # flight\n    - git: https://github.com/acme/ccsds\n      tag: v1.0\n\n# the application\n" ++ app
      addDependencyEntry original Nothing pus v1
        `shouldBe` Right (project ++ "dependencies:   # flight\n    - git: https://github.com/acme/ccsds\n      tag: v1.0\n"
          ++ "    - git: https://github.com/acme/pus\n      tag: \"v0.3.1\"\n\n# the application\n" ++ app)

    it "adds the entry to an indentless sequence" $
      addDependencyEntry (nexys ++ "dependencies:\n- git: https://github.com/acme/ccsds\n  tag: v1.0\n") Nothing pus v1
        `shouldBe` Right (nexys ++ "dependencies:\n- git: https://github.com/acme/ccsds\n  tag: v1.0\n- git: https://github.com/acme/pus\n  tag: \"v0.3.1\"\n")

    it "adds the dependencies of a test, keeping the tests after it" $
      addDependencyEntry (nexys ++ hk ++ "  tm:\n    platforms: [posix-gcc]\n    timeout: 10\n") (Just "hk") pus v1
        `shouldBe` Right (nexys ++ hk ++ "    dependencies:\n      - git: https://github.com/acme/pus\n        tag: \"v0.3.1\"\n"
          ++ "  tm:\n    platforms: [posix-gcc]\n    timeout: 10\n")

    it "gives a manifest that reads back with the new dependency" $ do
      let deps m = (manifestDependencies m, map testDependencies (M.elems (manifestTests m)))
          dep = DepGit (GitDependency pus v1)
      fmap deps (addDependencyEntry (nexys ++ hk) Nothing pus v1 >>= parsed) `shouldBe` Right ([dep], [[]])
      fmap deps (addDependencyEntry (nexys ++ hk) (Just "hk") pus v1 >>= parsed) `shouldBe` Right ([], [[dep]])

    it "refuses a dependencies section in flow style, and a test that does not exist" $ do
      addDependencyEntry (nexys ++ "dependencies: []\n") Nothing pus v1 `shouldSatisfy` isLeft
      addDependencyEntry (nexys ++ hk) (Just "tm") pus v1 `shouldBe` Left "the manifest declares no test tm"

    it "rejects the overrides of a test, which apply to the whole project" $
      (nexys ++ hk ++ "    overrides:\n      - git: https://github.com/acme/pus\n        tag: v1\n")
        `failsWith` "tests.hk: overrides go at the top level of the manifest"
