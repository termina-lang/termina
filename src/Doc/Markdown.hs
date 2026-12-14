{-# LANGUAGE OverloadedStrings #-}
-- | The documentation of an element as Markdown, which is what the hover of
-- the language server shows under the signature.
module Doc.Markdown (docMarkdown, codeSpan) where

import Data.Text (Text)
import qualified Data.Text as T

import Doc.Model

-- | The summary, the body and the tags of a comment. The parameters and the
-- errors go in a list each, and every other tag in a paragraph that starts
-- with its title.
docMarkdown :: DocModel -> Text
docMarkdown (DocModel summary body tags _) =
    T.intercalate "\n\n" (filter (not . T.null) sections)

    where

        sections =
            inlines summary
            : map block body
            ++ [ list "Parameters" [ item (codeSpan (T.pack name) <> mode m) text | DocTag _ (TagParam m name) text <- tags ]
               , list "Errors" [ item (codeSpan (T.pack name)) text | DocTag _ (TagError name) text <- tags ] ]
            ++ [ "**" <> title <> "** " <> blocks text | DocTag _ kind text <- tags, Just title <- [titleOf kind] ]

        mode ParamPlain = ""
        mode m = " " <> T.pack (paramModeText m)

        titleOf kind = case kind of
            TagReturn -> Just "Returns"
            TagPre -> Just "Precondition"
            TagPost -> Just "Postcondition"
            TagInvariant -> Just "Invariant"
            TagRange -> Just "Range"
            TagUnit -> Just "Unit"
            TagNote -> Just "Note"
            TagWarning -> Just "Warning"
            TagSee -> Just "See"
            TagDeprecated -> Just "Deprecated"
            TagSince -> Just "Since"
            TagExample -> Just "Example"
            TagSatisfies req -> Just ("Satisfies " <> codeSpan (T.pack req))
            TagVerifies req -> Just ("Verifies " <> codeSpan (T.pack req))
            TagParam _ _ -> Nothing
            TagError _ -> Nothing

-- | A list under a title, or nothing if it has no items.
list :: Text -> [Text] -> Text
list _ [] = ""
list title items = "**" <> title <> "**\n\n" <> T.intercalate "\n" items

-- | An item of a list: its label and, after it, its text.
item :: Text -> [DocBlock] -> Text
item label text =
    case blocks text of
        "" -> "- " <> label
        rest -> "- " <> label <> ": " <> indented rest

-- | Blocks separated by a blank line.
blocks :: [DocBlock] -> Text
blocks = T.intercalate "\n\n" . map block

-- | A block of Markdown.
block :: DocBlock -> Text
block b = case b of
    DPara is -> inlines is
    DHeading level is -> T.replicate level "#" <> " " <> inlines is
    DList kind items -> T.intercalate "\n" (zipWith (\marker i -> marker <> indented (blocks i)) (markers kind) items)
    DCodeBlock lang src -> "```" <> lang <> "\n" <> T.dropWhileEnd (== '\n') src <> "\n```"
    DQuote bs -> T.intercalate "\n" (map ("> " <>) (T.lines (blocks bs)))
    DRule -> "---"
    DTable aligns header rows -> T.intercalate "\n" (row header : row (map alignment aligns) : map row rows)

    where

        markers DBullets = repeat "- "
        markers (DNumbered n) = [ T.pack (show k) <> ". " | k <- [n ..] ]
        row cells = "| " <> T.intercalate " | " (map inlines cells) <> " |"
        alignment DAlignDefault = [DText "---"]
        alignment DAlignLeft = [DText ":--"]
        alignment DAlignCenter = [DText ":-:"]
        alignment DAlignRight = [DText "--:"]

-- | The lines after the first one indented by two spaces, which keeps them
-- inside the item of a list.
indented :: Text -> Text
indented = T.intercalate "\n  " . T.lines

-- | Inline elements of Markdown. A link to a name of the program is shown as
-- the name in code.
inlines :: [DocInline] -> Text
inlines = T.concat . map one

    where

        one i = case i of
            DText t -> escape t
            DCode t -> codeSpan t
            DSoftBreak -> " "
            DLineBreak -> "  \n"
            DEmph is -> "*" <> inlines is <> "*"
            DStrong is -> "**" <> inlines is <> "**"
            DLink (DocRef parts) -> codeSpan (T.intercalate "::" parts)
            DUrl url is -> "[" <> inlines is <> "](" <> url <> ")"
            DImage url is -> "![" <> inlines is <> "](" <> url <> ")"
            DMath t -> "$" <> t <> "$"
            DDisplayMath t -> "$$" <> t <> "$$"

        escape = T.concatMap (\c -> if c `elem` ("\\`*_[]<>#|" :: String) then T.pack ['\\', c] else T.singleton c)

-- | A code span, with more backticks around it than in any run inside.
codeSpan :: Text -> Text
codeSpan t =
    let fence = T.replicate (1 + maximum (0 : map T.length (filter ("`" `T.isPrefixOf`) (T.group t)))) "`"
        pad = if "`" `T.isPrefixOf` t || "`" `T.isSuffixOf` t then " " else ""
    in fence <> pad <> t <> pad <> fence
