{-# LANGUAGE OverloadedStrings #-}

-- | The manifest of a project, "termina.yaml": what the project is, what it
-- produces (a library with "exports" or an application with "app/"), what it
-- depends on, and the deployments it builds (the application and the tests).
module Configuration.Manifest (
    Manifest(..),
    CoverageSettings(..),
    ProjectInfo(..),
    Assurance(..),
    Standard(..),
    Nature(..),
    Prefix(..),
    Dependency(..),
    GitDependency(..),
    AppDeployment(..),
    TestEntry(..),
    knownManifestVersions,
    defaultTestLogSize,
    parseManifest,
    decodeManifest,
    decodeManifestFile,
    checkLayout,
    Deployment(..),
    appDeployment,
    appDeploymentIn,
    Instrumentation(..),
    instrumentationConfigFor,
    appConfig,
    defaultTestProfile,
    testDeployment,
    testConfig,
    testXsdbInitOn,
    newApplicationManifest,
    newLibraryManifest,
    defaultTestPlatforms,
    addTestEntry,
    addDependencyEntry,
    checkGitUrl,
    isSnakeCase,
    onlyFields
) where

import Control.Monad
import qualified Data.Aeson.Key as K
import qualified Data.Aeson.KeyMap as KM
import Data.Aeson.Types (JSONPath, JSONPathElement(..), iparseEither, explicitParseField, explicitParseFieldMaybe, (<?>))
import qualified Data.ByteString as BS
import Data.Char (isAsciiLower, isDigit)
import Data.List (intercalate, isPrefixOf, nub, sort, stripPrefix, (\\))
import qualified Data.Map.Strict as M
import Data.Maybe (fromMaybe, isNothing, maybeToList)
import qualified Data.Text as T
import Data.Yaml
import System.Directory
import System.FilePath

import Configuration.Configuration
import Configuration.Platform
import Utils.Files (filesUnder, isHidden)

-- | The versions of the format of the manifest that this transpiler reads.
knownManifestVersions :: [Int]
knownManifestVersions = [1]

data Manifest = Manifest {
    manifestProject :: !ProjectInfo,
    manifestNature :: !Nature,
    manifestDependencies :: ![Dependency],
    manifestOverrides :: ![GitDependency],
    manifestPrintBufSize :: !Integer,
    manifestReadBufSize :: !Integer,
    manifestFilePathSize :: !Integer,
    manifestFileBufSize :: !Integer,
    manifestExtern :: !ExternConfig,
    manifestTests :: !(M.Map T.Text TestEntry),
    manifestCoverage :: !CoverageSettings
  } deriving (Eq, Show)

-- | The section coverage: the stylesheet of the project, loaded after the one of the report
newtype CoverageSettings = CoverageSettings {
    coverageStyle :: Maybe FilePath
  } deriving (Eq, Show)

data ProjectInfo = ProjectInfo {
    projectName :: !T.Text,
    projectVersion :: !T.Text,
    projectManifestVersion :: !Int,
    projectAssurance :: ![Assurance],
    -- | One sentence on what the project is, which documents its package
    projectDescription :: !(Maybe T.Text)
  } deriving (Eq, Show)

data Standard = ECSSEST40 | DO178C
  deriving (Eq, Show)

data Assurance = Assurance {
    assuranceStandard :: !Standard,
    assuranceLevel :: !Char
  } deriving (Eq, Show)

-- | A namespace prefix that a library owns, such as "drivers.gaisler".
newtype Prefix = Prefix [T.Text]
  deriving (Eq, Show)

-- | A project is a library, with "exports" and no "app/", or an application,
-- with "app/" and no "exports".
data Nature = Library ![Prefix] | Application !AppDeployment
  deriving (Eq, Show)

data GitDependency = GitDependency {
    gitUrl :: !T.Text,
    gitTag :: !T.Text
  } deriving (Eq, Show)

data Dependency = DepGit !GitDependency | DepPath !FilePath
  deriving (Eq, Show)

data AppDeployment = AppDeployment {
    appPlatform :: !Platform,
    appProfile :: !ProjectProfile,
    appMicrosecondsPerTick :: !(Maybe Integer),
    -- | The linker script of the application, relative to the root of the
    -- project, in place of the one of the platform
    appLinkerScript :: !(Maybe FilePath),
    -- | The XSDB script that prepares the board before each load, relative to
    -- the root of the project, which the tests on the same platform inherit
    appXsdbInit :: !(Maybe FilePath)
  } deriving (Eq, Show)

data TestEntry = TestEntry {
    testPlatforms :: ![Platform],
    testTimeout :: !Integer,
    testLogSize :: !Integer,
    testHarnessStackSize :: !(Maybe Integer),
    testMicrosecondsPerTick :: !(Maybe Integer),
    testExtern :: !ExternConfig,
    testDependencies :: ![Dependency],
    -- | The linker script of the test on each platform that has one, under
    -- the name of the platform
    testLinkerScripts :: !(M.Map T.Text FilePath),
    -- | The XSDB script of the test on each platform prepared through XSDB,
    -- under the name of the platform
    testXsdbInits :: !(M.Map T.Text FilePath),
    -- | The times of the platform that the test is built to measure
    testPlatformTiming :: ![PlatformCost]
  } deriving (Eq, Show)

-- | Parse a manifest. The version of the format is checked first, so that a
-- manifest of another version is rejected for its version and not for the
-- first field this transpiler does not know.
parseManifest :: Value -> Either String Manifest
parseManifest v = do
    ver <- parseWithPath manifestVersion v
    unless (ver `elem` knownManifestVersions) $
        Left $ "manifest-version " ++ show ver ++ " is not supported by this version of termina (supported: "
            ++ unwords (map show knownManifestVersions) ++ ")"
    parseWithPath manifestParser v

  where

    -- | The field at fault goes before the message, as in tests.hk.timeout
    parseWithPath p = either (\(path, msg) -> Left (withPath path msg)) Right . iparseEither p

    withPath [] msg = msg
    withPath path msg = showPath path ++ ": " ++ msg

    manifestVersion :: Value -> Parser Int
    manifestVersion = withObject "manifest" $ \o -> do
        mProject <- o .:? "project"
        mVersion <- maybe (return Nothing) (withObject "project" (.:? "manifest-version")) mProject
        maybe (fail "the manifest has no project.manifest-version") return mVersion

-- | Parse the bytes of a manifest.
decodeManifest :: BS.ByteString -> Either String Manifest
decodeManifest = fromYaml . decodeEither'

-- | Parse the manifest in a file; a missing file is an error, not an exception.
decodeManifestFile :: FilePath -> IO (Either String Manifest)
decodeManifestFile path = fromYaml <$> decodeFileEither path

fromYaml :: Either ParseException Value -> Either String Manifest
fromYaml = either (Left . prettyPrintParseException) parseManifest

-- | A path of the manifest as it is written in it: project.name,
-- dependencies[0].
showPath :: JSONPath -> String
showPath = foldl step ""

  where

    step "" (Key k) = K.toString k
    step acc (Key k) = acc ++ "." ++ K.toString k
    step acc (Index i) = acc ++ "[" ++ show i ++ "]"

-- | A list whose elements are read with a parser, each under its index in
-- the path.
listOf :: (Value -> Parser a) -> Value -> Parser [a]
listOf p v = parseJSON v >>= zipWithM (\i x -> p x <?> Index i) [0 ..]

-- | Fail on a field that the object does not admit, suggesting the admitted
-- one closest to it.
onlyFields :: [K.Key] -> Object -> Parser ()
onlyFields allowed o =
    case filter (`notElem` allowed) (KM.keys o) of
        [] -> return ()
        (k : _) -> fail $ "unknown field \"" ++ K.toString k ++ "\"" ++ suggestion (K.toString k)

  where

    suggestion field =
        case [a | a <- map K.toString allowed, editDistance field a <= 2] of
            (a : _) -> ", did you mean \"" ++ a ++ "\"?"
            [] -> ""

editDistance :: String -> String -> Int
editDistance a b = last (foldl step [0 .. length a] b)

  where

    step prev@(p : ps) c = scanl compute (p + 1) (zip3 a prev ps)
      where compute left (ca, diag, up) = minimum [up + 1, left + 1, diag + fromEnum (ca /= c)]
    step [] _ = []

-- | Lowercase snake_case, the form of every segment of a module name.
isSnakeCase :: String -> Bool
isSnakeCase (c : cs) = isAsciiLower c && all (\x -> isAsciiLower x || isDigit x || x == '_') cs
isSnakeCase [] = False

manifestParser :: Value -> Parser Manifest
manifestParser = withObject "manifest" $ \o -> do
    onlyFields ["project", "exports", "dependencies", "overrides",
        "sys-print-output-buffer-size", "sys-read-input-buffer-size", "sys-file-path-size",
        "sys-file-buffer-size", "extern", "app", "tests", "coverage"] o
    project <- explicitParseField projectParser o "project"
    mExports <- o .:? "exports" :: Parser (Maybe Value)
    mApp <- o .:? "app" :: Parser (Maybe Value)
    nature <- case (mExports, mApp) of
        (Just _, Just _) -> fail "a project has either exports (a library) or app (an application), not both"
        (Nothing, Nothing) -> fail "a project needs either exports (a library) or app (an application)"
        (Just _, Nothing) -> Library <$> explicitParseField (listOf (parseJSON >=> prefixParser)) o "exports"
        (Nothing, Just _) -> Application <$> explicitParseField appParser o "app"
    Manifest project nature
        <$> (explicitParseFieldMaybe (listOf dependencyParser) o "dependencies" .!= [])
        <*> (explicitParseFieldMaybe (listOf gitDependencyParser) o "overrides" .!= [])
        <*> (explicitParseFieldMaybe positive o "sys-print-output-buffer-size" .!= defaultSysPrintOutputBufferSize)
        <*> (explicitParseFieldMaybe positive o "sys-read-input-buffer-size" .!= defaultSysReadInputBufferSize)
        <*> (explicitParseFieldMaybe positive o "sys-file-path-size" .!= defaultSysFilePathSize)
        <*> (explicitParseFieldMaybe positive o "sys-file-buffer-size" .!= defaultSysFileBufferSize)
        <*> (explicitParseFieldMaybe externParser o "extern" .!= emptyExternConfig)
        <*> (explicitParseFieldMaybe testsParser o "tests" .!= M.empty)
        <*> (explicitParseFieldMaybe coverageParser o "coverage" .!= CoverageSettings Nothing)

  where

    testsParser v = parseJSON v >>= M.traverseWithKey (\t tv -> testParser t tv <?> Key (K.fromText t))

    coverageParser = withObject "coverage" $ \c -> do
        onlyFields ["style"] c
        CoverageSettings <$> explicitParseFieldMaybe styleParser c "style"

-- | The stylesheet of the coverage report: a path inside the project. Whether the
-- file exists is a check of the layout.
styleParser :: Value -> Parser FilePath
styleParser v = do
    path <- parseJSON v
    if insideFolder path then return path else fail $ path ++ " is outside the project"

projectParser :: Value -> Parser ProjectInfo
projectParser = withObject "project" $ \o -> do
    onlyFields ["name", "version", "manifest-version", "assurance", "description"] o
    ProjectInfo
        <$> o .: "name"
        <*> o .: "version"
        <*> o .: "manifest-version"
        <*> (explicitParseFieldMaybe (listOf assuranceParser >=> noRepeatedStandard) o "assurance" .!= [])
        <*> o .:? "description"

  where

    noRepeatedStandard assurances = do
        let standards = map assuranceStandard assurances
        when (length (nub standards) /= length standards) $
            fail "a standard appears twice"
        return assurances

assuranceParser :: Value -> Parser Assurance
assuranceParser = withObject "assurance" $ \o -> do
    onlyFields ["standard", "level"] o
    standard <- o .: "standard"
    level <- o .: "level"
    case (standard :: T.Text, T.unpack level) of
        ("ecss-e-st-40", [l]) | l `elem` ['A' .. 'D'] -> return (Assurance ECSSEST40 l)
        ("do-178c", [l]) | l `elem` ['A' .. 'E'] -> return (Assurance DO178C l)
        ("ecss-e-st-40", _) -> fail $ "the level of ecss-e-st-40 is a criticality from A to D, not " ++ T.unpack level
        ("do-178c", _) -> fail $ "the level of do-178c is a DAL from A to E, not " ++ T.unpack level
        _ -> fail $ "unknown standard \"" ++ T.unpack standard ++ "\" (known: ecss-e-st-40, do-178c)"

prefixParser :: T.Text -> Parser Prefix
prefixParser txt =
    let segments = T.splitOn "." txt in
    if all (isSnakeCase . T.unpack) segments
        then return (Prefix segments)
        else fail $ "\"" ++ T.unpack txt ++ "\" is not a module prefix (lowercase snake_case segments separated by dots)"

dependencyParser :: Value -> Parser Dependency
dependencyParser = withObject "dependency" $ \o ->
    if KM.member "path" o
        then do
            onlyFields ["path"] o
            DepPath <$> o .: "path"
        else DepGit <$> gitDependencyParser (Object o)

gitDependencyParser :: Value -> Parser GitDependency
gitDependencyParser = withObject "dependency" $ \o -> do
    onlyFields ["git", "tag"] o
    GitDependency
        <$> explicitParseField urlParser o "git"
        <*> explicitParseField tagParser o "tag"

  where

    urlParser v = do
        url <- parseJSON v
        either fail return (checkGitUrl url)
        return url

    tagParser value = case value of
        String tag -> return tag
        -- YAML reads 1.0 or 1.10 as a number, and 1.10 becomes 1.1, so the tag is lost.
        Number _ -> fail "is read as a number. Write the tag in quotes, as in tag: \"1.10\""
        _ -> fail "is not a tag"

-- | A dependency is written with https://. An SSH address gets its https://
-- form and the rule that makes git use SSH for it on this machine.
checkGitUrl :: T.Text -> Either String ()
checkGitUrl url
    | "https://" `T.isPrefixOf` url = Right ()
    | otherwise = Left (notHttps (T.unpack url))

  where

    notHttps u = case sshParts u of
        Just (host, path) -> intercalate "\n" [
            u ++ " is an SSH address; dependencies only take https:// addresses.",
            "Use https://" ++ host ++ "/" ++ path ++ " instead.",
            "If you want git to clone it over SSH, run this once on your computer:",
            "  git config --global url.\"git@" ++ host ++ ":\".insteadOf \"https://" ++ host ++ "/\"",
            "git will then use SSH for every https://" ++ host ++ "/ address." ]
        Nothing -> u ++ " is not an https:// URL, and dependencies are fetched with https://"

    sshParts s
        | Just rest <- stripPrefix "ssh://" s = case break (== '/') (dropUser rest) of
            (host, _ : path) -> Just (host, path)
            _ -> Nothing
        | (user, '@' : rest) <- break (== '@') s, not (null user), '/' `notElem` user = case break (== ':') rest of
            (host, _ : path) -> Just (host, path)
            _ -> Nothing
        | otherwise = Nothing

    dropUser s = case break (== '@') s of
        (_, _ : host) -> host
        _ -> s

platformParser :: T.Text -> Parser Platform
platformParser pltName =
    maybe (fail $ "unsupported platform \"" ++ T.unpack pltName ++ "\"") return (checkPlatform (T.unpack pltName))

profileParser :: T.Text -> Parser ProjectProfile
profileParser "debug" = return Debug
profileParser "release" = return Release
profileParser other = fail $ "unknown profile \"" ++ T.unpack other ++ "\" (known: debug, release)"

-- | The length of the tick, which has to divide 1000000 exactly because the
-- runtime derives the ticks per second from it.
tickParser :: Value -> Parser Integer
tickParser v = do
    ticks <- parseJSON v
    if ticks > 0 && 1000000 `mod` ticks == 0
        then return ticks
        else fail "must divide 1000000 exactly"

positive :: Value -> Parser Integer
positive v = do
    n <- parseJSON v
    if n > 0 then return n else fail "must be positive"

-- | The extern section: the C of each module, under its name with dots.
externParser :: Value -> Parser ExternConfig
externParser = withObject "extern" $ \o -> do
    -- | Until 0.7.0 the section listed its files without their module
    when (oldForm o) $
        fail "lists the files without their module. List them under the module that declares their extern functions, as in crc.crc: {sources: [crc.c]}"
    ExternConfig . M.fromList <$> mapM (\(key, v) -> entryParser key v <?> Key key) (KM.toList o)

  where

    oldForm o = case (KM.lookup "sources" o, KM.lookup "libraries" o) of
        (Just (Array _), _) -> True
        (_, Just (Object libs)) -> any ((/= Nothing) . checkPlatform . K.toString) (KM.keys libs)
        _ -> False

    entryParser key v = do
        let modName = K.toText key
        unless (all (isSnakeCase . T.unpack) (T.splitOn "." modName)) $
            fail "is not the name of a module"
        entry <- withObject "extern entry" (\eo -> do
            onlyFields ["sources", "headers", "libraries"] eo
            srcs <- explicitParseFieldMaybe (listOf (listedPath ".c" True)) eo "sources" .!= []
            hdrs <- explicitParseFieldMaybe (listOf (listedPath ".h" True)) eo "headers" .!= []
            libs <- explicitParseFieldMaybe librariesParser eo "libraries" .!= M.empty
            when (null srcs && M.null libs) $
                fail "has neither sources nor libraries"
            return (ExternEntry srcs hdrs libs)) v
        return (modName, entry)

    librariesParser v = parseJSON v >>= M.traverseWithKey (\plt pltLibs ->
        (platformParser plt >> listOf (listedPath ".a" False) pltLibs) <?> Key (K.fromText plt))

    -- | A path inside its folder, not hidden and with its extension; a source
    -- or a header may have a * in its file name, which matches the files of
    -- one folder.
    listedPath ext patterns v = parseJSON v >>= checkPath ext patterns

    checkPath ext patterns path
        | not (insideFolder path) = fail $ path ++ " is outside its folder"
        | isHidden path = fail $ path ++ " is a hidden file, and the build leaves hidden files out"
        | takeExtension path /= ext = fail $ path ++ " is not a " ++ ext ++ " file"
        | '*' `elem` takeDirectory path = fail $ path ++ " has its * in a folder: a pattern matches the files of one folder"
        | not patterns && '*' `elem` path = fail $ path ++ " is a pattern, and the libraries take no patterns"
        | otherwise = return path

appParser :: Value -> Parser AppDeployment
appParser = withObject "app" $ \o -> do
    onlyFields ["platform", "profile", "microseconds-per-tick", "linker-script", "xsdb-init"] o
    plt <- explicitParseField (parseJSON >=> platformParser) o "platform"
    AppDeployment plt
        <$> explicitParseField (parseJSON >=> profileParser) o "profile"
        <*> explicitParseFieldMaybe tickParser o "microseconds-per-tick"
        <*> explicitParseFieldMaybe (linkerScriptParser plt) o "linker-script"
        <*> explicitParseFieldMaybe (xsdbInitParser plt) o "xsdb-init"

-- | A time of the platform that a test measures, by its name.
platformCostParser :: Value -> Parser PlatformCost
platformCostParser v = do
    costName <- parseJSON v
    maybe (fail (costName ++ " is not a time of the platform: tick, context-switch, isr-switch, event-reception, "
                 ++ "timer-to-task, interrupt-to-task, lock, alloc or free with the type of lock, as lock-irq, "
                 ++ "or syscall with the name of the system call, as syscall-clock_get_uptime"))
          return (readPlatformCost costName)

-- | An XSDB script: a path inside the project, on a platform prepared through
-- XSDB. Whether the file exists is a check of the layout.
xsdbInitParser :: Platform -> Value -> Parser FilePath
xsdbInitParser plt v = do
    path <- parseJSON v
    if isNothing (xsdbServerPort plt) then
        fail $ "the platform " ++ show plt ++ " is not prepared through XSDB"
    else if not (insideFolder path) then
        fail $ path ++ " is outside the project"
    else if isHidden path then
        fail $ path ++ " is a hidden file"
    else
        return path

-- | A linker script: a path inside the project, on a platform that takes one.
-- Whether the file exists is a check of the layout.
linkerScriptParser :: Platform -> Value -> Parser FilePath
linkerScriptParser plt v = do
    path <- parseJSON v
    if not (customLinkerScript plt) then
        fail $ "the platform " ++ show plt ++ " takes no linker script"
    else if not (insideFolder path) then
        fail $ path ++ " is outside the project"
    else if isHidden path then
        fail $ path ++ " is a hidden file"
    else
        return path

testParser :: T.Text -> Value -> Parser TestEntry
testParser testName v = do
    unless (isSnakeCase (T.unpack testName)) $
        fail "the name of a test is lowercase snake_case"
    withObject "test" (\o -> do
        -- One resolution serves the whole project, so an override is forced in every build.
        when (KM.member "overrides" o) $
            fail "overrides go at the top level of the manifest and apply to the whole project"
        onlyFields ["platforms", "timeout", "test-log-size", "harness-stack-size",
            "microseconds-per-tick", "extern", "dependencies", "linker-script", "xsdb-init", "platform-timing"] o
        plts <- explicitParseField platformsParser o "platforms"
        TestEntry plts
            <$> explicitParseField positive o "timeout"
            <*> (explicitParseFieldMaybe positive o "test-log-size" .!= defaultTestLogSize)
            <*> explicitParseFieldMaybe positive o "harness-stack-size"
            <*> explicitParseFieldMaybe tickParser o "microseconds-per-tick"
            <*> (explicitParseFieldMaybe externParser o "extern" .!= emptyExternConfig)
            <*> (explicitParseFieldMaybe (listOf dependencyParser) o "dependencies" .!= [])
            <*> (explicitParseFieldMaybe (perPlatform linkerScriptParser plts) o "linker-script" .!= M.empty)
            <*> (explicitParseFieldMaybe (perPlatform xsdbInitParser plts) o "xsdb-init" .!= M.empty)
            <*> (explicitParseFieldMaybe (listOf platformCostParser) o "platform-timing" .!= [])) v

  where

    -- | One file for each platform that needs one, among those of the test.
    perPlatform fileParser plts sv = parseJSON sv >>= M.traverseWithKey (\pltName path -> (do
        plt <- platformParser pltName
        unless (plt `elem` plts) $
            fail $ "the test does not run on " ++ show plt
        fileParser plt path) <?> Key (K.fromText pltName))

    platformsParser pv = do
        platformNames <- parseJSON pv :: Parser [T.Text]
        when (null platformNames) $ fail "lists no platform"
        when (length (nub platformNames) /= length platformNames) $
            fail "lists a platform twice"
        listOf (parseJSON >=> platformParser) pv

-- | Check the folders of the project against the manifest, and give every
-- mismatch found.
checkLayout :: FilePath -> Manifest -> IO [String]
checkLayout root manifest = do
    appErrors <- checkApp
    scriptErrors <- checkLinkerScript
    xsdbErrors <- checkXsdbInit
    styleErrors <- checkStyle
    testsErrors <- checkTests
    srcErrors <- checkSources "src"
    testSrcErrors <- concat <$> mapM (\t -> checkSources ("tests" </> T.unpack t </> "src")) (M.keys (manifestTests manifest))
    shadowErrors <- concat <$> mapM (checkShadowing . T.unpack) (M.keys (manifestTests manifest))
    return (appErrors ++ scriptErrors ++ xsdbErrors ++ styleErrors ++ testsErrors ++ srcErrors ++ testSrcErrors ++ shadowErrors)

  where

    checkStyle = do
        let styles = maybeToList (coverageStyle (manifestCoverage manifest))
        missing <- filterM (fmap not . doesFileExist . (root </>)) styles
        return ["termina.yaml: the stylesheet " ++ style ++ " does not exist" | style <- missing]

    checkXsdbInit = do
        let appScripts = case manifestNature manifest of
                Application AppDeployment { appXsdbInit = Just script } -> [script]
                _ -> []
            scripts = nub (appScripts ++ concatMap (M.elems . testXsdbInits) (M.elems (manifestTests manifest)))
        missing <- filterM (fmap not . doesFileExist . (root </>)) scripts
        return ["termina.yaml: the XSDB script " ++ script ++ " does not exist" | script <- missing]

    checkLinkerScript = do
        let appScripts = case manifestNature manifest of
                Application AppDeployment { appLinkerScript = Just script } -> [script]
                _ -> []
            scripts = nub (appScripts ++ concatMap (M.elems . testLinkerScripts) (M.elems (manifestTests manifest)))
        missing <- filterM (fmap not . doesFileExist . (root </>)) scripts
        return ["termina.yaml: the linker script " ++ script ++ " does not exist" | script <- missing]

    -- | A module of a test with the name of a module of the project would
    -- leave one of the two out of the build.
    checkShadowing t = do
        let testSrc = "tests" </> t </> "src"
        modules <- filter ((== ".fin") . takeExtension) <$> filesUnder (root </> testSrc)
        clashes <- filterM (\m -> doesFileExist (root </> "src" </> m)) modules
        return [testSrc </> m ++ ": the project has a module with the same name in src/" | m <- clashes]

    visible = filter (not . isHidden)

    checkApp = do
        hasApp <- doesDirectoryExist (root </> appFolder)
        case manifestNature manifest of
            Library _ ->
                return ["app/: a library, with exports, cannot have an app/ folder" | hasApp]
            Application _ | not hasApp ->
                return ["termina.yaml: the manifest has an app section but there is no app/ folder"]
            Application _ -> do
                entries <- visible <$> listDirectory (root </> appFolder)
                let appFile = appFilename <.> "fin"
                return $ ["app/: has no " ++ appFile | appFile `notElem` entries]
                    ++ ["app/" ++ e ++ ": app/ may only contain " ++ appFile | e <- entries, e /= appFile]

    checkTests = do
        hasTests <- doesDirectoryExist (root </> "tests")
        entries <- if hasTests then sort . visible <$> listDirectory (root </> "tests") else return []
        let declared = map T.unpack (M.keys (manifestTests manifest))
        entryErrors <- forM entries $ \e -> do
            isDir <- doesDirectoryExist (root </> "tests" </> e)
            hasTestFile <- doesFileExist (root </> "tests" </> e </> "test.fin")
            return $ if not isDir
                then ["tests/" ++ e ++ ": is not a folder"]
                else ["tests/" ++ e ++ ": has no test.fin" | not hasTestFile]
                    ++ ["tests/" ++ e ++ ": is not declared in the tests section of the manifest" | e `notElem` declared]
        return $ concat entryErrors
            ++ ["termina.yaml: the test " ++ t ++ " has no folder tests/" ++ t | t <- declared \\ entries]

    -- | No module directly under the folder, and every segment of a module
    -- name in lowercase snake_case.
    checkSources dir = do
        exists <- doesDirectoryExist (root </> dir)
        if not exists then return [] else do
            entries <- visible <$> listDirectory (root </> dir)
            topErrors <- forM entries $ \e -> do
                isDir <- doesDirectoryExist (root </> dir </> e)
                return [dir </> e ++ ": a module cannot live directly under " ++ dir ++ "/" | not isDir && takeExtension e == ".fin"]
            nameErrors <- concat <$> mapM (checkNames dir) entries
            return (concat topErrors ++ nameErrors)

    checkNames parent e = do
        let path = parent </> e
        isDir <- doesDirectoryExist (root </> path)
        if isDir
            then do
                children <- visible <$> listDirectory (root </> path)
                rest <- concat <$> mapM (checkNames path) children
                return $ [path ++ ": the folders of modules are lowercase snake_case" | not (isSnakeCase e)] ++ rest
            else return [path ++ ": the names of modules are lowercase snake_case"
                | takeExtension e == ".fin", not (isSnakeCase (dropExtension e))]

-- | What the build of one deployment needs: the application, or a test on one
-- of its platforms.
data Deployment = Deployment {
    -- | How messages name the deployment
    deploymentLabel :: !String,
    deploymentConfig :: !TerminaConfig,
    deploymentPlatform :: !Platform,
    -- | Folder and name of the module that wires the deployment
    deploymentMainFolder :: !FilePath,
    deploymentMainModule :: !FilePath,
    -- | Folders where the imported modules are looked up
    deploymentSources :: ![FilePath],
    -- | Folders of C, each one with its section of the manifest
    deploymentExterns :: ![(FilePath, ExternConfig)],
    -- | The C without #line pragmas of the deployment, for static analysis
    -- and for delivery
    deploymentPlainConfig :: !TerminaConfig
  } deriving (Eq, Show)

-- | The configuration of a deployment, in the form the rest of the transpiler
-- reads. The application is built into the "app" folder of the output and its
-- binary takes the name of the project; each test on each of its platforms
-- into "tests/<name>/<platform>", and its binary takes the name of the test.
configFor :: Manifest -> DeploymentKind -> Platform -> ProjectProfile -> Maybe Integer -> TerminaConfig
configFor manifest kind plt prf tick = TerminaConfig {
    name = binaryName,
    platform = T.pack (show plt),
    sourceModulesFolder = "src",
    outputFolder = output,
    efpFolder = efpFolderName,
    profile = prf,
    sysPrintOutputBufferSize = manifestPrintBufSize manifest,
    sysReadInputBufferSize = manifestReadBufSize manifest,
    sysFilePathSize = manifestFilePathSize manifest,
    sysFileBufferSize = manifestFileBufSize manifest,
    microsecondsPerTick = fromMaybe defaultMicrosecondsPerTick tick,
    deploymentKind = kind,
    recordCapacity = defaultTestLogSize,
    harnessStackSize = Nothing,
    runTimeout = Nothing,
    linkerScript = Nothing,
    xsdbInit = Nothing,
    lineDirectives = True,
    instrumentation = NoInstrumentation,
    docComments = False,
    platformTiming = []
  }

  where

    (binaryName, output) = case kind of
        ApplicationBuild -> (projectName (manifestProject manifest), outputFolderName </> "app")
        TestBuild testName -> (testName, outputFolderName </> "tests" </> T.unpack testName </> show plt)

-- | The application, or nothing in a library.
appDeployment :: Manifest -> Maybe Deployment
appDeployment = appDeploymentIn Nothing

-- | The application in the given profile, or in the one of the manifest.
appDeploymentIn :: Maybe ProjectProfile -> Manifest -> Maybe Deployment
appDeploymentIn mProfile manifest =
    case manifestNature manifest of
        Library _ -> Nothing
        Application app ->
          let config = (configFor manifest ApplicationBuild (appPlatform app) (fromMaybe (appProfile app) mProfile) (appMicrosecondsPerTick app)) {
                  linkerScript = appLinkerScript app,
                  xsdbInit = appXsdbInit app
                }
          in Just Deployment {
            deploymentLabel = "the application",
            deploymentConfig = config,
            deploymentPlatform = appPlatform app,
            deploymentMainFolder = appFolder,
            deploymentMainModule = appFilename,
            deploymentSources = ["src"],
            deploymentExterns = [("extern", manifestExtern manifest)],
            deploymentPlainConfig = plainConfigFor config
          }

-- | The configuration of the plain C of a deployment, which goes to the same
-- folder under "plain" in the output: "plain/app", "plain/tests/<name>/<platform>".
plainConfigFor :: TerminaConfig -> TerminaConfig
plainConfigFor config = config {
    lineDirectives = False,
    outputFolder = outputFolderName </> "plain" </> makeRelative outputFolderName (outputFolder config)
  }

-- | The configuration of a deployment with its instrumentation; an instrumented
-- one is built in the folder of its instrumentation under the output, as
-- output/coverage for the coverage.
instrumentationConfigFor :: Instrumentation -> TerminaConfig -> TerminaConfig
instrumentationConfigFor instr config = case instrumentationFolderName instr of
    Nothing -> config { instrumentation = NoInstrumentation }
    Just folder -> config {
        instrumentation = instr,
        outputFolder = outputFolderName </> folder </> makeRelative outputFolderName (outputFolder config)
      }

-- | The configuration of the application, or nothing in a library.
appConfig :: Manifest -> Maybe TerminaConfig
appConfig = fmap deploymentConfig . appDeployment

-- | The profile of a test when the run does not choose one: the one of the
-- application, and debug in a library.
defaultTestProfile :: Manifest -> ProjectProfile
defaultTestProfile manifest =
    case manifestNature manifest of
        Application app -> appProfile app
        Library _ -> Debug

-- | A test on one of its platforms, built with the given profile. Its modules
-- are looked up in the "src" of the project and in its own, and its C is the
-- one of the project plus its own.
testDeployment :: Manifest -> T.Text -> TestEntry -> Platform -> ProjectProfile -> Deployment
testDeployment manifest testName entry plt prf = Deployment {
    deploymentLabel = "the test " ++ T.unpack testName ++ " on " ++ show plt,
    deploymentConfig = config,
    deploymentPlatform = plt,
    deploymentMainFolder = testFolder,
    deploymentMainModule = testFilename,
    deploymentSources = ["src", testFolder </> "src"],
    deploymentExterns = [("extern", manifestExtern manifest), (testFolder </> "extern", testExtern entry)],
    deploymentPlainConfig = plainConfigFor config
  }

  where

    config = testConfig manifest testName entry plt prf

    testFolder = "tests" </> T.unpack testName

-- | The XSDB script of a test on a platform: its own, or the one of the
-- application when the test runs on the platform of the application
testXsdbInitOn :: Manifest -> TestEntry -> Platform -> Maybe FilePath
testXsdbInitOn manifest entry plt =
    case (M.lookup (T.pack (show plt)) (testXsdbInits entry), manifestNature manifest) of
        (Just script, _) -> Just script
        (Nothing, Application app) | appPlatform app == plt -> appXsdbInit app
        _ -> Nothing

-- | The configuration of a test on one of its platforms, built with the given
-- profile. A test without its own tick takes the one of the application.
testConfig :: Manifest -> T.Text -> TestEntry -> Platform -> ProjectProfile -> TerminaConfig
testConfig manifest testName entry plt prf =
    (configFor manifest (TestBuild testName) plt prf tick) {
        recordCapacity = testLogSize entry,
        linkerScript = M.lookup (T.pack (show plt)) (testLinkerScripts entry),
        xsdbInit = testXsdbInitOn manifest entry plt,
        harnessStackSize = testHarnessStackSize entry,
        runTimeout = Just (testTimeout entry),
        platformTiming = testPlatformTiming entry
    }

  where

    tick = case (testMicrosecondsPerTick entry, manifestNature manifest) of
        (Just t, _) -> Just t
        (Nothing, Application app) -> appMicrosecondsPerTick app
        (Nothing, Library _) -> Nothing

-- | The manifest of a new library, which exports the given prefix, or none
-- yet. The name and the prefix go in quotes: unquoted, YAML reads "no" or
-- "123" as a boolean or a number.
newLibraryManifest :: String -> Maybe String -> String
newLibraryManifest projectNameStr prefix = unlines $ [
        "project:",
        "  name: " ++ show projectNameStr,
        "  version: 0.1.0",
        "  manifest-version: " ++ show (maximum knownManifestVersions),
        ""
    ] ++ maybe ["exports: []"] (\p -> ["exports:", "  - " ++ show p]) prefix

-- | The platforms of a new test: the host, and the platform of the
-- application when it is another one, so that the test passes on both.
defaultTestPlatforms :: Manifest -> [Platform]
defaultTestPlatforms manifest =
    case manifestNature manifest of
        Application app | appPlatform app /= POSIXGCC -> [POSIXGCC, appPlatform app]
        _ -> [POSIXGCC]

-- | Add the entry of a test at the end of the "tests" section of the text of
-- a manifest, or in a new section at the end of the text. The rest of the
-- text is kept as it is, comments included.
addTestEntry :: String -> String -> [Platform] -> Integer -> Either String String
addTestEntry original testName plts timeout =
    case break (isSectionLine "tests") ls of
        (_, []) -> Right $ unlines (ls ++ ["", "tests:"] ++ entry "  ")
        (before, header : rest)
            | not (isBlockHeader header) -> Left "the tests section of termina.yaml is not written in block style"
            | otherwise ->
                let (block, after) = break startsSection rest
                    (content, blanks) = splitTrailingBlanks block
                    unit = case filter (not . all (== ' ')) content of
                        (l : _) -> takeWhile (== ' ') l
                        [] -> "  "
                in Right $ unlines (before ++ [header] ++ content ++ entry unit ++ blanks ++ after)

  where

    ls = lines original

    entry unit = [
        unit ++ testName ++ ":",
        unit ++ unit ++ "platforms: [" ++ intercalate ", " (map show plts) ++ "]",
        unit ++ unit ++ "timeout: " ++ show timeout
      ]

    isSectionLine key l = (key ++ ":") `isPrefixOf` l

    isBlockHeader l = all (== ' ') (takeWhile (/= '#') (drop (length ("tests:" :: String)) l))

    startsSection (c : _) = c /= ' '
    startsSection [] = False

-- | The lines of a block without its trailing blank lines, and those lines.
splitTrailingBlanks :: [String] -> ([String], [String])
splitTrailingBlanks block =
    let (blanks, content) = span (all (== ' ')) (reverse block)
    in (reverse content, reverse blanks)

-- | Add a git dependency at the end of the "dependencies" of the text of a
-- manifest, or of those of one of its tests, and add the section when there
-- is none. The rest of the text is kept as it is, comments included.
addDependencyEntry :: String -> Maybe String -> T.Text -> T.Text -> Either String String
addDependencyEntry original mTest url tag =
    unlines <$> insertUnder (maybe ["dependencies"] (\t -> ["tests", t, "dependencies"]) mTest) "" (lines original)

  where

    item ind = [ind ++ "- git: " ++ T.unpack url, ind ++ "  tag: \"" ++ T.unpack tag ++ "\""]

    -- | Insert the item under the path of keys, in a block whose keys are
    -- indented by "cur".
    insertUnder [] _ block = Right block
    insertUnder (key : rest) cur block =
        case break (isKey cur key) block of
            (_, [])
                | null rest -> Right (appendEnd block (["" | null cur] ++ [cur ++ key ++ ":"] ++ item (cur ++ "  ")))
                | otherwise -> Left $ "the manifest declares no test " ++ fromMaybe "" mTest
            (before, header : after)
                | not (isBlockHeader cur key header) ->
                    Left $ "the " ++ key ++ " section of termina.yaml is not written in block style"
                | otherwise -> do
                    let (child, others) = span (inside cur) after
                        ind = childIndent cur child
                    child' <- if null rest then Right (appendEnd child (item ind)) else insertUnder rest ind child
                    Right (before ++ [header] ++ child' ++ others)

    isKey cur key l = (cur ++ key ++ ":") `isPrefixOf` l

    isBlockHeader cur key l = all (== ' ') (takeWhile (/= '#') (drop (length cur + length key + 1) l))

    -- | A line of the block under a key: blank, more indented, or an item of
    -- a sequence at the indentation of the key.
    inside cur l =
        let (spaces, text) = span (== ' ') l
        in null text || length spaces > length cur || (length spaces == length cur && "-" `isPrefixOf` text)

    childIndent cur child =
        case [takeWhile (== ' ') l | l <- child, let text = dropWhile (== ' ') l, not (null text), not ("#" `isPrefixOf` text)] of
            (ind : _) -> ind
            [] -> cur ++ "  "

    appendEnd block new = let (content, blanks) = splitTrailingBlanks block in content ++ new ++ blanks

-- | The manifest of a new application, with the name in quotes.
newApplicationManifest :: String -> Platform -> String
newApplicationManifest projectNameStr plt = unlines [
        "project:",
        "  name: " ++ show projectNameStr,
        "  version: 0.1.0",
        "  manifest-version: " ++ show (maximum knownManifestVersions),
        "",
        "app:",
        "  platform: " ++ show plt,
        "  profile: debug"
    ]
