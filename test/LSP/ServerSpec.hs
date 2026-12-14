{-# LANGUAGE OverloadedLabels #-}
{-# LANGUAGE OverloadedStrings #-}

-- | The language server, driven as an editor drives it: a session opens the
-- files of a project, changes them and asks about them, and checks what the
-- server answers.
module LSP.ServerSpec (spec) where

import LSP.Server (lspRunServerWith)

import Control.Applicative.Combinators (skipManyTill)
import Control.Concurrent (forkIO, killThread)
import Control.Exception (bracket)
import Control.Lens ((^.))
import Control.Monad (forM_)
import Control.Monad.IO.Class (liftIO)
import Data.Row ((.==))
import Data.List (sort)
import Data.Aeson (object, toJSON, (.=))
import qualified Data.Text as T
import qualified Language.LSP.Protocol.Lens as L
import Language.LSP.Protocol.Message (SMethod(SMethod_TextDocumentPublishDiagnostics, SMethod_WorkspaceExecuteCommand, SMethod_WindowShowMessage, SMethod_WorkspaceDidChangeWatchedFiles))
import Language.LSP.Protocol.Types
import Language.LSP.Test
import System.Directory
import System.FilePath
import System.Process (createPipe)
import Test.Hspec

-- | The main module of the application, which calls a function of src/ and
-- one of the library of the local folder ../lib.
appModule :: T.Text
appModule = T.unlines
  [ "import util.twice;"
  , "import lib.half;"
  , ""
  , "handler class CInit {"
  , "    count : u32;"
  , "    init_ev : sink TimeVal triggers go;"
  , ""
  , "    action go(&priv self, _now : TimeVal) {"
  , "        self->count = twice(half(self->count));"
  , "        return;"
  , "    }"
  , "};"
  , ""
  , "handler init : CInit = { count = 0, init_ev <- system_init };" ]

-- | The deployment of the test of the library.
testModule :: T.Text
testModule = "import half_test.cases;\n\ntest half_tests : CHalfTests = {\n    chk <-> test_checks\n};\n"

-- | A module of the library with an interface that extends another one, and a
-- class that provides it.
charDevModule :: T.Text
charDevModule = T.unlines
  [ "interface IReader {"
  , "    procedure read_byte(&mut self, byte : &mut Option<u8>);"
  , "};"
  , ""
  , "interface ICharDev extends IReader {"
  , "    procedure write_byte(&mut self, byte : u8);"
  , "    procedure write_words(&mut self, first_value : u32, second_value : u32, third_value : u32, status : &mut Status<u32>);"
  , "};"
  , ""
  , "resource class CCharDev provides ICharDev {"
  , ""
  , "    procedure read_byte(&mut self, byte : &mut Option<u8>) {"
  , "        *byte = None;"
  , "        return;"
  , "    }"
  , ""
  , "    procedure write_byte(&mut self, _byte : u8) {"
  , "        return;"
  , "    }"
  , ""
  , "    procedure write_words(&mut self, _first_value : u32, _second_value : u32, _third_value : u32, _status : &mut Status<u32>) {"
  , "        return;"
  , "    }"
  , ""
  , "};" ]

-- | The cases of the test of the library.
casesModule :: T.Text
casesModule = T.unlines
  [ "import lib.half;"
  , ""
  , "test class CHalfTests {"
  , "    chk : access TestChecks;"
  , ""
  , "    case half_of_four(&mut self) {"
  , "        self->chk.check(half(4) == 2);"
  , "        return;"
  , "    }"
  , "};" ]

-- | A module of the library with an interface whose procedures take every
-- kind of data that a mock holds.
deviceModule :: T.Text
deviceModule = T.unlines
  [ "struct Pair {"
  , "    a : u8;"
  , "    b : [u16; 3];"
  , "    c : f32;"
  , "};"
  , ""
  , "enum Mode {"
  , "    Idle,"
  , "    Busy(u16, Pair)"
  , "};"
  , ""
  , "interface IDevice {"
  , "    procedure send(&mut self, value : u32, pair : Pair, mode : Mode);"
  , "    procedure receive(&mut self, data : &mut Option<u8>, status : &mut Status<i32>);"
  , "    procedure fill(&mut self, buf : &mut [u8; 4]);"
  , "    procedure peek(&self, level : &mut u16, key : u8);"
  , "    procedure reset(&mut self);"
  , "    procedure measure(&mut self, value : &out u32);"
  , "};" ]

-- | An application in app/ and a library in lib/ with a test, which the application
-- declares as a local folder.
project :: [(FilePath, T.Text)]
project =
  [ ("app/termina.yaml", T.unlines
      [ "project:", "  name: app", "  version: 0.1.0", "  manifest-version: 1"
      , "app:", "  platform: posix-gcc", "  profile: release"
      , "dependencies:", "  - path: ../lib" ])
  , ("app/src/util/twice.fin", "function twice(x : u32) -> u32 {\n    return x + x;\n}\n")
  , ("app/src/util/alone.fin", "function alone(x : u32) -> u32 {\n    return true;\n}\n")
  , ("app/app/app.fin", appModule)
  , ("lib/termina.yaml", T.unlines
      [ "project:", "  name: lib", "  version: 0.1.0", "  manifest-version: 1"
      , "exports: [lib]"
      , "tests:", "  half:", "    platforms: [posix-gcc]", "    timeout: 30" ])
  , ("lib/src/lib/half.fin", "/**\n * Half of a number, rounded down.\n *\n * @param[in] x The number.\n */\nfunction half(x : u32) -> u32 {\n    return x / 2;\n}\n")
  , ("lib/src/lib/chardev.fin", charDevModule)
  , ("lib/src/lib/device.fin", deviceModule)
  , ("lib/tests/half/test.fin", testModule)
  , ("lib/tests/half/src/half_test/cases.fin", casesModule)
  , ("loose/main.fin", "import util.twice;\n\nfunction four() -> u32 {\n    return twice(2);\n}\n") ]

-- | Run a session against a server on the application of the project.
withServer :: (FilePath -> Session a) -> IO a
withServer = withServerIn "app"

-- | Run a session against a server on a folder of the project, written to a
-- temporary folder. The server runs in this process, through two pipes, with
-- that folder as its working folder, as the editor starts it. The session is
-- given the folder that holds the project.
withServerIn :: FilePath -> (FilePath -> Session a) -> IO a
withServerIn folder session = do
    tmp <- getTemporaryDirectory >>= canonicalizePath
    let base = tmp </> "termina-lsp-spec"
        root = base </> folder
    removePathForcibly base
    forM_ project $ \(path, text) -> do
        createDirectoryIfMissing True (base </> takeDirectory path)
        writeFile (base </> path) (T.unpack text)
    withCurrentDirectory root $ do
        (serverIn, clientOut) <- createPipe
        (clientIn, serverOut) <- createPipe
        bracket (forkIO (lspRunServerWith serverIn serverOut)) killThread $ \_ ->
            runSessionWithHandles clientOut clientIn defaultConfig { messageTimeout = 10, ignoreLogNotifications = False } fullCaps root (session base)

-- | A change that replaces the whole text of a document.
replaceAll :: T.Text -> TextDocumentContentChangeEvent
replaceAll text = TextDocumentContentChangeEvent (InR (#text .== text))

-- | The next diagnostics that the server publishes for a document.
diagnosticsOf :: TextDocumentIdentifier -> Session [Diagnostic]
diagnosticsOf doc = do
    published <- skipManyTill anyMessage (message SMethod_TextDocumentPublishDiagnostics)
    let params = published ^. L.params
    if params ^. L.uri == doc ^. L.uri
        then return (params ^. L.diagnostics)
        else diagnosticsOf doc

-- | The codes of the first diagnostics that the server publishes for a
-- document and that are not empty.
errorCodesOf :: TextDocumentIdentifier -> Session [T.Text]
errorCodesOf doc = do
    diags <- diagnosticsOf doc
    if null diags
        then errorCodesOf doc
        else return [ code | Just (InR code) <- map (^. L.code) diags ]

-- | The position of the first occurrence of a piece of text in a text.
positionOf :: T.Text -> T.Text -> Position
positionOf needle text =
    case [ (n, T.length prefix) | (n, line) <- zip [0 ..] (T.lines text), let (prefix, rest) = T.breakOn needle line, not (T.null rest) ] of
        ((n, column) : _) -> Position n (fromIntegral column)
        [] -> error ("no " ++ T.unpack needle)

-- | A position some columns to the right.
shiftedBy :: Int -> Position -> Position
shiftedBy n (Position line column) = Position line (column + fromIntegral n)

-- | A text with another one inserted at a position at the start of a line.
insertedAt :: Position -> T.Text -> T.Text -> T.Text
insertedAt (Position line _) inserted text =
    let (above, below) = splitAt (fromIntegral line) (T.lines text)
    in T.unlines above <> inserted <> T.unlines below

-- | The result of a command that writes source for an interface into a
-- document at a position; the session applies the edit.
runCommand :: T.Text -> TextDocumentIdentifier -> Position -> T.Text -> Session (Either String ())
runCommand command doc at name = do
    answer <- request SMethod_WorkspaceExecuteCommand
        (ExecuteCommandParams Nothing command (Just [toJSON (doc ^. L.uri), toJSON name, toJSON at]))
    return (either (Left . show) (const (Right ())) (answer ^. L.result))

-- | The source that the implementation of ICharDev writes, with a name for
-- its class.
charDevClass :: T.Text -> T.Text
charDevClass cls = T.unlines
  [ ""
  , "resource class " <> cls <> " provides ICharDev {"
  , ""
  , "    procedure read_byte(&mut self, _byte : &mut Option<u8>) {"
  , "        return;"
  , "    }"
  , ""
  , "    procedure write_byte(&mut self, _byte : u8) {"
  , "        return;"
  , "    }"
  , ""
  , "    procedure write_words(&mut self, _first_value : u32, _second_value : u32,"
  , "                          _third_value : u32, _status : &mut Status<u32>) {"
  , "        return;"
  , "    }"
  , ""
  , "};" ]

spec :: Spec
spec = describe "language server" $ do

  it "marks a type error in a file that is not saved, and clears it once it is fixed" $
    withServer $ \_ -> do
      twice <- openDoc "src/util/twice.fin" "termina"
      changeDoc twice [replaceAll "function twice(x : u32) -> u32 {\n    return true;\n}\n"]
      codes <- errorCodesOf twice
      changeDoc twice [replaceAll "function twice(x : u32) -> u32 {\n    return x + x;\n}\n"]
      cleared <- diagnosticsOf twice
      liftIO $ do
        codes `shouldBe` ["SE-238"]
        cleared `shouldBe` []

  it "keeps the text of a file saved and closed, read again from disk" $
    withServer $ \base -> do
      let broken = "function twice(x : u32) -> u32 {\n    return true;\n}\n"
      twice <- openDoc "src/util/twice.fin" "termina"
      changeDoc twice [replaceAll broken]
      _ <- errorCodesOf twice
      liftIO (writeFile (base </> "app" </> "src" </> "util" </> "twice.fin") (T.unpack broken))
      closeDoc twice
      codes <- errorCodesOf twice
      liftIO (codes `shouldBe` ["SE-238"])

  it "marks an error in a module of a local folder" $
    withServer $ \base -> do
      half <- openDoc (base </> "lib" </> "src" </> "lib" </> "half.fin") "termina"
      changeDoc half [replaceAll "function half(x : u32) -> u32 {\n    return true;\n}\n"]
      codes <- errorCodesOf half
      liftIO (codes `shouldBe` ["SE-238"])

  it "marks a type error in an exported module of a library" $
    withServerIn "lib" $ \_ -> do
      half <- openDoc "src/lib/half.fin" "termina"
      changeDoc half [replaceAll "function half(x : u32) -> u32 {\n    return true;\n}\n"]
      codes <- errorCodesOf half
      liftIO (codes `shouldBe` ["SE-238"])

  it "marks an import of a module that no folder of the build has" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      changeDoc app [replaceAll ("import util.nothing;\n" <> appModule)]
      codes <- errorCodesOf app
      liftIO (codes `shouldBe` ["PE-003"])

  it "checks the project of the nearest folder above with a termina.yaml" $
    withServerIn "app/src" $ \_ -> do
      twice <- openDoc "util/twice.fin" "termina"
      changeDoc twice [replaceAll "function twice(x : u32) -> u32 {\n    return true;\n}\n"]
      codes <- errorCodesOf twice
      liftIO (codes `shouldBe` ["SE-238"])

  it "tells the editor that there is no termina.yaml, and marks nothing" $
    withServerIn "loose" $ \_ -> do
      shown <- skipManyTill anyMessage (message SMethod_WindowShowMessage)
      main <- openDoc "main.fin" "termina"
      changeDoc main [replaceAll "import util.twice;\n\nfunction four() -> u32 {\n    return twice(4);\n}\n"]
      _ <- getHover main (Position 3 11)
      diags <- getCurrentDiagnostics main
      liftIO $ do
        shown ^. L.params . L.type_ `shouldBe` MessageType_Error
        T.unpack (shown ^. L.params . L.message) `shouldContain` "termina.yaml"
        diags `shouldBe` []

  it "marks an error of the architecture" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      changeDoc app [replaceAll (appModule <> "handler other : CInit = { count = 0, init_ev <- system_init };\n")]
      codes <- errorCodesOf app
      liftIO (codes `shouldBe` ["AE-001"])

  it "gives the type of a field on a hover" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      assigned <- getHover app (positionOf "count = twice" appModule)
      passed <- getHover app (positionOf "count))" appModule)
      onSelf <- getHover app (positionOf "self->count = twice" appModule)
      liftIO $ do
        fmap (^. L.contents) assigned `shouldBe` Just (InL (MarkupContent MarkupKind_Markdown "```termina\napp::CInit\n```\n```termina\nu32\n```"))
        fmap (^. L.contents) passed `shouldBe` Just (InL (MarkupContent MarkupKind_Markdown "```termina\napp::CInit\n```\n```termina\nu32\n```"))
        fmap (^. L.contents) onSelf `shouldNotBe` fmap (^. L.contents) assigned

  it "keeps the hover of a module while it has a type error" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      let broken = T.replace "twice(half" "thrice(half" appModule
      changeDoc app [replaceAll broken]
      codes <- errorCodesOf app
      kept <- getHover app (positionOf "count = thrice" broken)
      liftIO $ do
        codes `shouldBe` ["SE-092"]
        fmap (^. L.contents) kept `shouldBe` Just (InL (MarkupContent MarkupKind_Markdown "```termina\napp::CInit\n```\n```termina\nu32\n```"))

  it "goes to the definition of a function of a local folder" $
    withServer $ \base -> do
      app <- openDoc "app/app.fin" "termina"
      definitions <- getDefinitions app (positionOf "half(" appModule)
      liftIO $ case definitions of
        InL (Definition (InL location)) ->
          uriToFilePath (location ^. L.uri) `shouldBe` Just (base </> "lib" </> "src" </> "lib" </> "half.fin")
        other -> expectationFailure ("no single definition: " ++ show other)

  it "gives the module, the signature and the comment of a function of a local folder on a hover" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      called <- getHover app (positionOf "half(" appModule)
      liftIO $ fmap (^. L.contents) called `shouldBe` Just (InL (MarkupContent MarkupKind_Markdown (T.intercalate "\n"
        [ "```termina", "lib.half", "```"
        , "```termina", "function half(x : u32) -> u32", "```"
        , "", "---", ""
        , "Half of a number, rounded down."
        , "", "**Parameters**", ""
        , "- `x` [in]: The number." ])))

  it "lists the declaration among the references only when the editor asks for it" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      let field = positionOf "count))" appModule
      withDeclaration <- getReferences app field True
      withoutDeclaration <- getReferences app field False
      liftIO $ do
        length withoutDeclaration `shouldBe` 3
        [ location ^. L.range | location <- withDeclaration, location `notElem` withoutDeclaration ]
          `shouldBe` [Range (positionOf "count :" appModule) (shiftedBy 5 (positionOf "count :" appModule))]

  it "selects the name of a declaration in the outline" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      symbols <- getDocumentSymbols app
      liftIO $ case symbols of
        Right [cls, _] -> do
          cls ^. L.selectionRange `shouldBe` Range (positionOf "CInit {" appModule) (shiftedBy 5 (positionOf "CInit {" appModule))
          sort (map (^. L.selectionRange) (concat (cls ^. L.children)))
            `shouldBe` [ Range (positionOf needle appModule) (shiftedBy (T.length name) (positionOf needle appModule))
                       | (name, needle) <- [("count", "count :"), ("init_ev", "init_ev :"), ("go", "go(")] ]
        other -> expectationFailure ("not the class and the handler: " ++ show other)

  it "lists the interfaces of the project with their modules" $
    withServerIn "lib" $ \_ -> do
      _ <- openDoc "src/lib/chardev.fin" "termina"
      listed <- request SMethod_WorkspaceExecuteCommand (ExecuteCommandParams Nothing "termina-lsp.interfaces" Nothing)
      liftIO $ listed ^. L.result `shouldBe` Right (InL (toJSON
        [ object ["name" .= ("ICharDev" :: T.Text), "module" .= ("lib.chardev" :: T.Text)]
        , object ["name" .= ("IDevice" :: T.Text), "module" .= ("lib.device" :: T.Text)]
        , object ["name" .= ("IReader" :: T.Text), "module" .= ("lib.chardev" :: T.Text)] ]))

  it "implements an interface, with the procedures of the one it extends, at the cursor or after the element that holds it" $
    withServerIn "lib" $ \_ -> do
      chardev <- openDoc "src/lib/chardev.fin" "termina"
      atBlankLine <- runCommand "termina-lsp.implement" chardev (Position 8 0) "ICharDev"
      implemented <- documentContents chardev
      -- The class written is typed: the hover of its name is in the new index.
      typed <- getHover chardev (positionOf "CCharDev2" implemented)
      insideElement <- runCommand "termina-lsp.implement" chardev (positionOf "write_byte(" implemented) "ICharDev"
      twice <- documentContents chardev
      liftIO $ do
        atBlankLine `shouldBe` Right ()
        implemented `shouldBe` insertedAt (Position 8 0) (charDevClass "CCharDev2") charDevModule
        fmap (^. L.contents) typed `shouldBe` Just (InL (MarkupContent MarkupKind_Markdown "```termina\nlib.chardev\n```\n```termina\nresource class CCharDev2\n```"))
        insideElement `shouldBe` Right ()
        twice `shouldBe` insertedAt (Position 8 0) (charDevClass "CCharDev3") implemented

  it "leaves a blank line around what it writes, after a last line without a line break and before an element right below" $
    withServerIn "lib" $ \_ -> do
      chardev <- openDoc "src/lib/chardev.fin" "termina"
      let unterminated = T.dropWhileEnd (== '\n') charDevModule
          adjacent = T.replace "};\n\nresource class" "};\nresource class" charDevModule
      changeDoc chardev [replaceAll unterminated]
      _ <- runCommand "termina-lsp.implement" chardev (positionOf "*byte = None" unterminated) "ICharDev"
      atEnd <- documentContents chardev
      changeDoc chardev [replaceAll adjacent]
      _ <- runCommand "termina-lsp.implement" chardev (positionOf "write_byte(" adjacent) "ICharDev"
      between <- documentContents chardev
      liftIO $ do
        atEnd `shouldBe` unterminated <> "\n" <> charDevClass "CCharDev2"
        between `shouldBe` insertedAt (Position 8 0) (charDevClass "CCharDev2" <> "\n") adjacent

  it "lists the interfaces of a dependency that the application does not import, and imports the module of the one implemented" $
    withServer $ \_ -> do
      app <- openDoc "app/app.fin" "termina"
      listed <- request SMethod_WorkspaceExecuteCommand (ExecuteCommandParams Nothing "termina-lsp.interfaces" Nothing)
      result <- runCommand "termina-lsp.implement" app (Position 13 0) "IDevice"
      implemented <- documentContents app
      liftIO $ do
        listed ^. L.result `shouldBe` Right (InL (toJSON
          [ object ["name" .= ("ICharDev" :: T.Text), "module" .= ("lib.chardev" :: T.Text)]
          , object ["name" .= ("IDevice" :: T.Text), "module" .= ("lib.device" :: T.Text)]
          , object ["name" .= ("IReader" :: T.Text), "module" .= ("lib.chardev" :: T.Text)] ]))
        result `shouldBe` Right ()
        implemented `shouldSatisfy` T.isPrefixOf "import util.twice;\nimport lib.half;\nimport lib.device;\n\nhandler class CInit {"
        implemented `shouldSatisfy` T.isInfixOf "};\n\nresource class CDevice provides IDevice {\n"

  it "writes the mock of an interface in a module of a test, with the import of its module" $
    withServerIn "lib" $ \_ -> do
      cases <- openDoc "tests/half/src/half_test/cases.fin" "termina"
      result <- runCommand "termina-lsp.mock" cases (Position 10 0) "IDevice"
      mocked <- documentContents cases
      typed <- getHover cases (positionOf "CDeviceMock provides" mocked)
      liftIO $ do
        result `shouldBe` Right ()
        mocked `shouldSatisfy` T.isPrefixOf "import lib.half;\nimport lib.device;\n\ntest class CHalfTests {"
        case fmap (^. L.contents) typed of
          Just (InL (MarkupContent _ text)) -> text `shouldSatisfy` T.isPrefixOf "```termina\nhalf_test.cases\n```\n```termina\nresource class CDeviceMock\n```"
          other -> expectationFailure ("no hover: " ++ show other)

  it "writes no mock outside a test" $
    withServerIn "lib" $ \_ -> do
      chardev <- openDoc "src/lib/chardev.fin" "termina"
      result <- runCommand "termina-lsp.mock" chardev (Position 8 0) "ICharDev"
      unchanged <- documentContents chardev
      liftIO $ do
        result `shouldSatisfy` either (const True) (const False)
        unchanged `shouldBe` charDevModule

  it "goes to the definition of the test class of an open test of a library" $
    withServerIn "lib" $ \base -> do
      deployment <- openDoc "tests/half/test.fin" "termina"
      definitions <- getDefinitions deployment (positionOf "CHalfTests" testModule)
      liftIO $ case definitions of
        InL (Definition (InL location)) ->
          uriToFilePath (location ^. L.uri) `shouldBe` Just (base </> "lib" </> "tests" </> "half" </> "src" </> "half_test" </> "cases.fin")
        other -> expectationFailure ("no single definition: " ++ show other)

  it "marks a type error in a module of an open test" $
    withServerIn "lib" $ \_ -> do
      cases <- openDoc "tests/half/src/half_test/cases.fin" "termina"
      changeDoc cases [replaceAll "import lib.half;\n\ntest class CHalfTests {\n    chk : access TestChecks;\n\n    case half_of_four(&mut self) {\n        self->chk.check(half(true) == 2);\n        return;\n    }\n};\n"]
      codes <- errorCodesOf cases
      liftIO (codes `shouldBe` ["SE-037"])

  it "marks a type error in an open module of the application that no import reaches" $
    withServer $ \_ -> do
      alone <- openDoc "src/util/alone.fin" "termina"
      codes <- errorCodesOf alone
      liftIO (codes `shouldBe` ["SE-238"])

  it "sees a module created on disk after it started, once the editor reports it" $
    withServer $ \base -> do
      let file = base </> "app" </> "src" </> "util" </> "thrice.fin"
      liftIO (writeFile file "function thrice(x : u32) -> u32 {\n    return true;\n}\n")
      sendNotification SMethod_WorkspaceDidChangeWatchedFiles
        (DidChangeWatchedFilesParams [FileEvent (filePathToUri file) FileChangeType_Created])
      app <- openDoc "app/app.fin" "termina"
      changeDoc app [replaceAll ("import util.thrice;\n" <> appModule)]
      codes <- errorCodesOf (TextDocumentIdentifier (filePathToUri file))
      liftIO (codes `shouldBe` ["SE-238"])
