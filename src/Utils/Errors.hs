{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE FlexibleInstances #-}

module Utils.Errors where

import qualified Data.Text as T
import Errata
import Errata.Styles

import Utils.Annotations
import Text.Parsec.Pos
import qualified Language.LSP.Protocol.Types as LSP
import qualified Data.Map.Strict as M
import qualified Data.Text.Lazy as TL
import Data.Char (toUpper)
import Data.List (sortOn)
import Data.Maybe (mapMaybe)
import Prettyprinter (Doc, LayoutOptions(..), PageWidth(Unbounded), SimpleDocStream(..), annotate, concatWith, layoutPretty, pretty)


-- | What a part of a message is, which decides how a terminal shows it: a name
-- or a value quoted from the source, which is also how an error is tagged; a
-- reference to another element, which is also how a note is tagged; and the
-- tags of a warning and of a debug message.
data Highlight = Emphasis | Reference | Warning | Debug

-- | The text of a message, with its highlighted parts marked.
type Message = Doc Highlight

-- | What an error says to whoever reads it. Besides the text, it carries what an
-- editor needs to do more than print it: whether the code it points at is
-- unnecessary, which is what greys it out, and the other places in the source
-- that explain the error.
data Diagnostic = Diagnostic
    {
      diagCode :: T.Text
    , diagTitle :: T.Text
    , diagDetail :: Maybe Message
    , diagUnnecessary :: Bool
    , diagRelated :: [(Location, Message)]
    }

-- | An error with a code, a title and an explanation.
diagnostic :: T.Text -> T.Text -> Message -> Diagnostic
diagnostic code title detail = Diagnostic code title (Just detail) False []

-- | An error whose title says everything there is to say.
diagnosticWithoutDetail :: T.Text -> T.Text -> Diagnostic
diagnosticWithoutDetail code title = Diagnostic code title Nothing False []

-- | Marks an error that points at code nobody needs, which an editor greys out
-- instead of underlining.
unnecessary :: Diagnostic -> Diagnostic
unnecessary d = d { diagUnnecessary = True }

-- | Adds another place in the source that explains the error, such as where a
-- box was moved before or which previous borrow is in the way.
relatedTo :: Location -> Message -> Diagnostic -> Diagnostic
relatedTo loc what d = d { diagRelated = diagRelated d ++ [(loc, what)] }

-- | An error that answers with one table, a row per constructor, instead of with
-- one case analysis per question.
class Show e => Diagnosable e where

    describe :: e -> Diagnostic

-- | Highlights a name quoted inside the explanation of an error.
emph :: T.Text -> Message
emph = annotate Emphasis . pretty

-- | Highlights a reference to another element inside the explanation of an
-- error.
reference :: T.Text -> Message
reference = annotate Reference . pretty

-- | The parts of a message one after the other, separated by commas.
commaSeparated :: [Message] -> Message
commaSeparated = concatWith (\a b -> a <> ", " <> b)

-- | The text of a message, with the escapes that color its highlighted parts
-- in a terminal or without them. It is laid out without a page width, so that
-- its lines are the ones it was written with.
renderMessage :: Bool -> Message -> T.Text
renderMessage color = T.concat . go . layoutPretty (LayoutOptions Unbounded)

    where

        go stream = case stream of
            SFail -> error "Internal error: a message that cannot be laid out"
            SEmpty -> []
            SChar c rest -> T.singleton c : go rest
            SText _ text rest -> text : go rest
            SLine indent rest -> "\n" : T.replicate indent " " : go rest
            SAnnPush mark rest -> escape (open mark) : go rest
            SAnnPop rest -> escape "\x1b[0m" : go rest

        escape code = if color then code else ""

        open Emphasis = "\x1b[31m"
        open Reference = "\x1b[34m"
        open Warning = "\x1b[33m"
        open Debug = "\x1b[32m"

-- | The message of an annotated error, from its description, with or without
-- color.
errorToText :: Diagnosable e
    => Bool -> AnnotatedError e Location -> M.Map FilePath T.Text -> T.Text
-- | The source of the file the error points at is quoted when it is at hand.
-- It is not when the error comes from a stage that is given no sources, such
-- as the generation of the scheduling model, and then the message prints
-- alone. An internal error has no message either, and then the value that
-- produced it is the only clue there is.
errorToText color (AnnotatedError err pos) files =
    if quotable
        then pprintError color files title pos (diagRelated diag) detail
        else
            case detail of
                Just text -> title <> "\n" <> text
                Nothing -> title <> "\n" <> T.pack (show pos ++ ": " ++ show err)

    where

        diag = describe err

        detail = renderMessage color <$> diagDetail diag

        title = renderMessage color (emph ("error [" <> diagCode diag <> "]") <> ": "
            <> pretty (diagTitle diag) <> ".")

        quotable = case pos of
            Position _ start _end -> M.member (sourceName start) files
            _ -> False

-- | The same text with its first letter in upper case.
capitalize :: T.Text -> T.Text
capitalize text =
    case T.uncons text of
        Nothing -> text
        Just (c, rest) -> T.cons (toUpper c) rest

-- | The source every diagnostic of the transpiler carries. The server groups
-- the diagnostics it publishes by this field and clears them by it too, so both
-- read it from here.
diagnosticSource :: Maybe T.Text
diagnosticSource = Just "termina"

-- | The LSP diagnostic of an annotated error, from its description. The fields
-- are, in order, range, severity, code, code description, source, message, tags,
-- related information and data.
errorToDiagnostics :: Diagnosable e
    => AnnotatedError e Location -> M.Map FilePath T.Text -> [LSP.Diagnostic]
errorToDiagnostics (AnnotatedError err pos) _files =
    [LSP.Diagnostic (loc2Range pos)
        (Just LSP.DiagnosticSeverity_Error)
        (Just (LSP.InR (diagCode diag)))
        Nothing
        diagnosticSource
        message
        (Just tags)
        (Just related)
        Nothing]

    where

        diag = describe err

        -- | The editor shows the explanation alone, without the color escapes
        -- the terminal reads, since it already says what the title says and the
        -- code of the error goes next to it. An error with no explanation shows
        -- its title, which opens the message here and so takes a capital: the
        -- terminal writes it after "error [SE-150]: " and keeps it lowercase.
        message =
            case diagDetail diag of
                Nothing -> capitalize (diagTitle diag) <> "."
                Just detail -> T.strip (renderMessage False detail)

        tags = [LSP.DiagnosticTag_Unnecessary | diagUnnecessary diag]

        related =
            [ LSP.DiagnosticRelatedInformation lspLoc (relatedMessage what)
            | (loc, what) <- diagRelated diag
            , Just lspLoc <- [loc2Location loc] ]

        -- | The terminal writes a related message before the excerpt of the
        -- source it points at, so it may open with a line break and close with a
        -- colon. The editor writes it after the link to the position, with no
        -- excerpt below, as clangd and rust-analyzer do with theirs: without the
        -- line break and the colon.
        relatedMessage what =
            capitalize (T.dropWhileEnd (== ':') (T.strip (renderMessage False what)))

-- | The LSP location of a position in the source, which a related piece of
-- information needs so that the editor can navigate to it.
loc2Location :: Location -> Maybe LSP.Location
loc2Location pos@(Position _ start _) = Just (LSP.Location (LSP.filePathToUri (sourceName start)) (loc2Range pos))
loc2Location _ = Nothing

class ErrorMessage a where

    -- | Error identifier 
    errorIdent :: a -> T.Text

    -- | Error title
    errorTitle :: a -> T.Text

    -- | Generates a message from a given error, with or without color.
    toText ::
        Bool -- ^ Whether the message is colored
        -> a -- ^ The error
        -> M.Map FilePath T.Text -- ^ Map of the project's source files to their contents
        -> T.Text

    -- | Generates an LSP diagnostic from a given error
    toDiagnostics :: 
        a -- ^ The error
        -> M.Map FilePath T.Text -- ^ Map of the project's source files to their contents
        -> [LSP.Diagnostic]
    
emptyRange :: LSP.Range
emptyRange = LSP.Range (LSP.Position 0 0) (LSP.Position 0 0)

loc2Range :: Location -> LSP.Range
loc2Range (Position _ start end) = 
    LSP.Range 
        (LSP.Position (fromIntegral (sourceLine start) - 1) (fromIntegral (sourceColumn start) - 1))
        (LSP.Position (fromIntegral (sourceLine end) - 1) (fromIntegral (sourceColumn end) - 1))
loc2Range _ = emptyRange

-- | The message of an error that quotes one piece of source and nothing else.
pprintSimpleError :: Bool -> T.Text -> T.Text -> String -> Location -> Maybe T.Text -> T.Text
pprintSimpleError color sourceLines errorMessage fileName pos =
    pprintError color (M.singleton fileName sourceLines) errorMessage pos []

-- | The message of an error: the piece of source it points at, one more pointer
-- for each position related to it, and the explanation underneath. A related
-- position carries its own label, and one that quotes another file goes in a
-- block of its own, since a block quotes a single source. Without color, the
-- source is drawn with the same characters and no escapes.
pprintError :: Bool -> M.Map FilePath T.Text -> T.Text -> Location
    -> [(Location, Message)] -> Maybe T.Text -> T.Text
pprintError color files errorMessage pos related msg =
    mainMessage <> T.concat (map otherFileMessage otherFile)

    where

        sourceLines = M.findWithDefault "" fileName files

        fileName =
            case pos of
                Position _ start _ -> sourceName start
                _ -> ""

        mainMessage =
            case mkPointer Nothing pos of
                Nothing -> error "Internal error: invalid error position"
                Just mainPointer ->
                    let pointers = sortOn pointerLine
                            (mainPointer : mapMaybe (\(loc, what) -> mkPointer (Just what) loc) sameFile)
                    in
                        TL.toStrict $ prettyErrors sourceLines [genErrata mainPointer pointers]

        -- | A position in another file is quoted on its own, with its label as
        -- the heading.
        otherFileMessage :: (Location, Message) -> T.Text
        otherFileMessage (loc@(Position _ start _), what) =
            pprintSimpleError color (M.findWithDefault "" (sourceName start) files)
                ("\n" <> renderMessage color (annotate Emphasis what) <> ":") (sourceName start) loc Nothing
        otherFileMessage _ = ""

        (sameFile, otherFile) = span' related

        -- | A related position is drawn in the same block only when it quotes the
        -- same source.
        span' rs = ([ r | r@(loc, _) <- rs, sameSource pos loc ]
                   ,[ r | r@(loc, _) <- rs, not (sameSource pos loc), isPosition loc ])

        isPosition (Position {}) = True
        isPosition _ = False

        merged = not (null sameFile)

        mkPointer :: Maybe Message -> Location -> Maybe Pointer
        mkPointer label (Position _ start end) =
            let startLine = sourceLine start
                endLine = sourceLine end
                startColumn = sourceColumn start
                endColumn =
                    if startLine == endLine then
                        sourceColumn end
                    else
                        T.length (T.lines sourceLines !! (startLine - 1)) + 1
            in
                Just $ Pointer startLine startColumn endColumn merged
                    ((\what -> " " <> renderMessage color (annotate Emphasis what)) <$> label)
                    (if color then fancyRedPointer else fancyPointer)
        mkPointer _ _ = Nothing

        -- | The pointers are drawn in line order, but the heading of the block
        -- names the position the error is about, which is what a reader and an
        -- editor go to first. A related position that sits above it, such as
        -- the assignment that gave a variable its value, would otherwise put
        -- its own line in the heading.
        genErrata :: Pointer -> [Pointer] -> Errata
        genErrata mainPointer pointers = Errata
            (Just errorMessage)
            [Errata.Block
                (if color then fancyRedStyle else fancyStyle)
                (fileName, pointerLine mainPointer, pointerColStart mainPointer)
                Nothing
                pointers
                Nothing]
            msg
