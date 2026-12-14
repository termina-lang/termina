{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module LSP.Handlers where

import Control.Lens ((^.))
import Language.LSP.Server
import Language.LSP.Protocol.Message
import LSP.Check (openProject, checkProject, reloadFile, filesChanged)
import LSP.Monad
import Language.LSP.Protocol.Types
import Control.Monad (forM_, void)
import System.FilePath (normalise)
import Control.Monad.State

import qualified Language.LSP.Protocol.Lens as J
import qualified Data.Text as T
import LSP.Utils
import qualified Data.Map.Strict as M
import LSP.Modules
import LSP.Index
import Utils.Errors (loc2Location)
import Utils.Annotations (QualifiedName)
import qualified Utils.Annotations as Ann
import Command.Types (typedAST)
import Data.Maybe (mapMaybe, maybeToList)
import Control.Applicative ((<|>))
import Doc.Markdown (docMarkdown)
import LSP.Commands (interfaces, implementEdits, mockEdits)
import Data.Aeson (Result(..), fromJSON, object, toJSON, (.=))
import Language.LSP.VFS (virtualFileText)

initializeHandler :: TMessage Method_Initialize -> HandlerM ()
initializeHandler _req = openProject

documentChange :: Handlers HandlerM
documentChange = notificationHandler SMethod_TextDocumentDidChange $ \_msg -> checkProject

requestSymbols :: Handlers HandlerM
requestSymbols = requestHandler SMethod_TextDocumentDocumentSymbol $ \req responder -> do
  let fileURI = req ^. J.params . J.textDocument . J.uri
  case uriToFilePath fileURI of
    Nothing ->
      sendNotification SMethod_WindowShowMessage
        (ShowMessageParams MessageType_Error $ T.pack ("Internal error: unknown file: " ++ show (uriToFilePath fileURI)))
    Just filePath -> do
      typed_modules <- gets project_modules
      let mLoadedModule = M.lookup filePath typed_modules
      case mLoadedModule of
        Nothing -> do
          responder (Right (InL []))
        Just loadedModule -> do
          case semantic loadedModule of
            Nothing -> responder (Right (InL []))
            Just semanticData -> do
              let symbols = getDocumentSymbols (typedAST semanticData)
              responder (Right (InR (InL symbols)))

-- | Where the name under the cursor is defined.
requestDefinition :: Handlers HandlerM
requestDefinition = requestHandler SMethod_TextDocumentDefinition $ \req responder -> do
  let fileURI = req ^. J.params . J.textDocument . J.uri
      pos = req ^. J.params . J.position
      here = (fromIntegral (pos ^. J.line) + 1, fromIntegral (pos ^. J.character) + 1)
  case uriToFilePath fileURI of
    Nothing -> responder (Right (InR (InR Null)))
    Just filePath -> do
      modules <- gets project_modules
      case M.lookup filePath modules of
        Nothing -> responder (Right (InR (InR Null)))
        Just loadedModule -> do
          let idx = moduleIndex loadedModule
          responder (Right (maybe (InR (InR Null)) InL (referenceAt idx here >>= locate modules idx >>= definitionOf)))

  where

    -- | A local is already resolved; a name is looked up in the project.
    locate :: M.Map QualifiedName TerminaStoredModule -> ModuleIndex -> Target -> Maybe Ann.Location
    locate _ _ (Local loc) = Just loc
    locate modules idx (TopLevel ident) =
      lookupAcross modules (M.lookup ident . indexTopLevel) idx
    locate modules idx (Member owner ident) =
      lookupAcross modules (M.lookup (owner, ident) . indexMembers) idx

    definitionOf :: Ann.Location -> Maybe Definition
    definitionOf loc = Definition . InL . collapse <$> loc2Location loc

-- | Something found about a name in the module that holds the cursor or,
-- failing that, in the rest of the project, which is where an imported name
-- lives.
lookupAcross :: M.Map QualifiedName TerminaStoredModule
  -> (ModuleIndex -> Maybe a) -> ModuleIndex -> Maybe a
lookupAcross modules search idx =
  case search idx of
    Just found -> Just found
    Nothing ->
      case mapMaybe (search . moduleIndex) (M.elems modules) of
        (found:_) -> Just found
        [] -> Nothing

-- | Every use of the name under the cursor, across the project, and its
-- declaration when the editor asks for it. Two uses are the same name when they
-- resolve to the same target, which is what makes a local of one body
-- different from a local of another with the same name.
requestReferences :: Handlers HandlerM
requestReferences = requestHandler SMethod_TextDocumentReferences $ \req responder -> do
  let fileURI = req ^. J.params . J.textDocument . J.uri
      pos = req ^. J.params . J.position
      here = (fromIntegral (pos ^. J.line) + 1, fromIntegral (pos ^. J.character) + 1)
      withDeclaration = req ^. J.params . J.context . J.includeDeclaration
  modules <- gets project_modules
  case uriToFilePath fileURI >>= flip M.lookup modules of
    Nothing -> responder (Right (InR Null))
    Just loadedModule ->
      case referenceAt (moduleIndex loadedModule) here of
        Nothing -> responder (Right (InR Null))
        Just target ->
          responder (Right (InL (usesOf withDeclaration modules target)))

-- | The uses of a target in every module of the project, and the names that
-- declare it if asked.
usesOf :: Bool -> M.Map QualifiedName TerminaStoredModule -> Target -> [Location]
usesOf withDeclaration modules target =
  [ lspLoc
  | loadedModule <- M.elems modules
  , let idx = moduleIndex loadedModule
  , (loc, found) <- (if withDeclaration then indexDefs idx else []) ++ indexRefs idx
  , found == target
  , Just lspLoc <- [loc2Location loc] ]

-- | A location the editor only jumps to, with nothing to highlight.
collapse :: Location -> Location
collapse (Location uri range) = Location uri (collapseRange range)

collapseRange :: Range -> Range
collapseRange (Range start _) = Range start start

-- | The same name highlighted wherever it appears in the file being read.
requestHighlight :: Handlers HandlerM
requestHighlight = requestHandler SMethod_TextDocumentDocumentHighlight $ \req responder -> do
  let fileURI = req ^. J.params . J.textDocument . J.uri
      pos = req ^. J.params . J.position
      here = (fromIntegral (pos ^. J.line) + 1, fromIntegral (pos ^. J.character) + 1)
  modules <- gets project_modules
  case uriToFilePath fileURI >>= flip M.lookup modules of
    Nothing -> responder (Right (InR Null))
    Just loadedModule -> do
      let idx = moduleIndex loadedModule
      case referenceAt idx here of
        Nothing -> responder (Right (InR Null))
        Just target ->
          responder (Right (InL
            [ DocumentHighlight range (Just DocumentHighlightKind_Text)
            | (loc, found) <- indexDefs idx ++ indexRefs idx
            , found == target
            , Just (Location _ range) <- [loc2Location loc] ]))

-- | The definitions of the project whose name matches what is typed, which is
-- what answers the "go to symbol in workspace" of the editor.
requestWorkspaceSymbols :: Handlers HandlerM
requestWorkspaceSymbols = requestHandler SMethod_WorkspaceSymbol $ \req responder -> do
  let query = T.toLower (req ^. J.params . J.query)
  modules <- gets project_modules
  responder (Right (InL
    [ SymbolInformation (T.pack ident) SymbolKind_Object Nothing Nothing Nothing (collapse lspLoc)
    | loadedModule <- M.elems modules
    , (ident, loc) <- M.toList (indexTopLevel (moduleIndex loadedModule))
    , T.null query || query `T.isInfixOf` T.toLower (T.pack ident)
    , Just lspLoc <- [loc2Location loc] ]))

-- | Where the name under the cursor is declared, its type or, for a function or
-- a member that is called, its signature, and the comment of its declaration.
requestHover :: Handlers HandlerM
requestHover = requestHandler SMethod_TextDocumentHover $ \req responder -> do
  let fileURI = req ^. J.params . J.textDocument . J.uri
      pos = req ^. J.params . J.position
      here = (fromIntegral (pos ^. J.line) + 1, fromIntegral (pos ^. J.character) + 1)
  modules <- gets project_modules
  case uriToFilePath fileURI >>= flip M.lookup modules of
    Nothing -> responder (Right (InR Null))
    Just loadedModule -> do
      let idx = moduleIndex loadedModule
          about = referenceAt idx here >>= \target -> lookupAcross modules (lookup target . indexAbout) idx
          code = (about >>= aboutSignature) <|> typeAt idx here
          doc = docMarkdown <$> (about >>= aboutDoc)
          -- Where the name is declared, above its signature or its type.
          blocks = [ "```termina\n" <> c <> "\n```" | c <- maybeToList (aboutPlace <$> about) ++ maybeToList code ]
          sections = [ T.intercalate "\n" blocks | not (null blocks) ] ++ maybeToList doc
      case sections of
        [] -> responder (Right (InR Null))
        _ ->
          responder (Right (InL (Hover
            (InL (MarkupContent MarkupKind_Markdown (T.intercalate "\n\n---\n\n" sections)))
            Nothing)))

-- | The commands of the editor: the interfaces of the project, and the
-- implementation or the mock of one, applied to a file as a workspace edit.
requestCommand :: Handlers HandlerM
requestCommand = requestHandler SMethod_WorkspaceExecuteCommand $ \req responder -> do
  let ExecuteCommandParams _ command arguments = req ^. J.params
  modules <- gets project_modules
  case (command, maybe [] id arguments) of
    ("termina-lsp.interfaces", []) ->
      responder (Right (InL (toJSON [ object ["name" .= name, "module" .= place] | (name, place) <- interfaces modules ])))
    ("termina-lsp.implement", [uriArg, nameArg, positionArg]) ->
      write (implementEdits modules) uriArg nameArg positionArg responder
    ("termina-lsp.mock", [uriArg, nameArg, positionArg]) ->
      write (mockEdits modules) uriArg nameArg positionArg responder
    _ -> responder (Left (ResponseError (InR ErrorCodes_InvalidParams) ("Unknown command: " <> command) Nothing))

  where

    write edits uriArg nameArg positionArg responder =
      case (fromJSON uriArg, fromJSON nameArg, fromJSON positionArg) of
        (Success fileURI, Success name, Success position) -> do
          file <- getVirtualFile (toNormalizedUri fileURI)
          let text = maybe "" virtualFileText file
          case uriToFilePath fileURI of
            Nothing -> responder (Left (ResponseError (InR ErrorCodes_InvalidParams) "Not a file." Nothing))
            Just filePath ->
              case edits filePath text position (T.unpack name) of
                Left problem -> responder (Left (ResponseError (InR ErrorCodes_InvalidParams) problem Nothing))
                Right changes -> do
                  void (sendRequest SMethod_WorkspaceApplyEdit
                    (ApplyWorkspaceEditParams Nothing (WorkspaceEdit (Just (M.singleton fileURI changes)) Nothing Nothing))
                    (const (return ())))
                  responder (Right (InR Null))
        _ -> responder (Left (ResponseError (InR ErrorCodes_InvalidParams) "Expected a file, a name and a position." Nothing))

initialized :: Handlers HandlerM
initialized = notificationHandler SMethod_Initialized $ \_msg -> watchFiles >> checkProject

-- | Ask the client to report the Termina files created, changed or deleted on
-- disk, which the editor does not report as open documents.
watchFiles :: HandlerM ()
watchFiles = void $ registerCapability SMethod_WorkspaceDidChangeWatchedFiles
  (DidChangeWatchedFilesRegistrationOptions [FileSystemWatcher (GlobPattern (InL (Pattern "**/*.fin"))) Nothing])
  (\msg -> let DidChangeWatchedFilesParams events = msg ^. J.params
           in filesChanged [ (normalise path, kind) | FileEvent uri kind <- events, Just path <- [uriToFilePath uri] ])

didOpen :: Handlers HandlerM
didOpen = notificationHandler SMethod_TextDocumentDidOpen $ \_msg -> checkProject

-- | A file saved or closed in the editor is read again from disk.
didSave :: Handlers HandlerM
didSave = notificationHandler SMethod_TextDocumentDidSave $ \msg -> do
  forM_ (uriToFilePath (msg ^. J.params . J.textDocument . J.uri)) reloadFile
  checkProject

didClose :: Handlers HandlerM
didClose = notificationHandler SMethod_TextDocumentDidClose $ \msg -> do
  forM_ (uriToFilePath (msg ^. J.params . J.textDocument . J.uri)) reloadFile
  checkProject

handlers :: Handlers HandlerM
handlers =
  mconcat
    [
      notificationHandler SMethod_WorkspaceDidChangeConfiguration $ \_not ->
        return ()
      , initialized
      , didOpen
      , didSave
      , didClose
      , requestDefinition
      , requestReferences
      , requestHighlight
      , requestWorkspaceSymbols
      , requestHover
      , requestCommand
      , documentChange
      , requestSymbols
    ]


