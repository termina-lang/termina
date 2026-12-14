{-# LANGUAGE OverloadedStrings #-}

-- | The commands that write into the file open in the editor the
-- implementation of an interface or its mock, with the imports they need.
module LSP.Commands (interfaces, implementEdits, mockEdits) where

import Data.Char (isAlpha, isAlphaNum, isDigit, isLower, isUpper, toLower, toUpper)
import Data.List (nub, sortOn)
import qualified Data.Map.Strict as M
import Data.Maybe (listToMaybe, maybeToList)
import qualified Data.Text as T
import qualified Language.LSP.Protocol.Types as LSP
import Prettyprinter (pretty, (<+>))
import System.FilePath (splitDirectories)
import Text.Parsec.Pos (sourceLine, sourceColumn)

import Command.Types (SemanticData(typedAST))
import Core.AST (Identifier)
import LSP.Index (About(..), ModuleIndex(..), Target(..), self)
import LSP.Mock (MockNames(..), Types(..), mockSource)
import LSP.Modules (TerminaStoredModule(..))
import qualified Semantic.AST as SAST
import Semantic.Types (SemanticAnn)
import Utils.Annotations (Annotated(getAnnotation), Location(..), getLocation)
import Utils.Printer (ShowText(showText), filledParams, render)

type Modules = M.Map FilePath TerminaStoredModule

-- | The interfaces declared by the programmer in the project, with the module
-- that declares each one, by name.
interfaces :: Modules -> [(Identifier, T.Text)]
interfaces modules =
    sortOn fst
        [ (SAST.identName ident, aboutPlace about)
        | m <- M.elems modules, sd <- maybeToList (semantic m)
        , SAST.TypeDefinition (SAST.Interface SAST.RegularInterface ident _ _ _) _ <- typedAST sd
        , about <- maybeToList (lookup (TopLevel (SAST.identName ident)) (indexAbout (moduleIndex m))) ]

-- | The edits that write a resource class that provides an interface into a
-- file, given its text and the position of the cursor.
implementEdits :: Modules -> FilePath -> T.Text -> LSP.Position -> Identifier -> Either T.Text [LSP.TextEdit]
implementEdits modules path text cursor iface =
    withInterface modules iface $
        let procs = procedures modules iface
            cls = "C" <> stripped iface <> freeSuffix modules (\suffix -> ["C" <> stripped iface <> suffix])
            names = iface : concatMap (paramTypeNames False modules) procs
        in Right (insertion modules path text cursor names (implementation cls iface procs))

-- | The edits that write the mock of an interface into a file under tests/,
-- given its text and the position of the cursor.
mockEdits :: Modules -> FilePath -> T.Text -> LSP.Position -> Identifier -> Either T.Text [LSP.TextEdit]
mockEdits modules path text cursor iface =
    withInterface modules iface $
        if "tests" `elem` splitDirectories path
            then Right (insertion modules path text cursor names source)
            else Left "A mock is written in a module of a test, under tests/."

    where

        procs = procedures modules iface
        base = stripped iface
        namesWith suffix =
            [ "C" <> base <> "Mock" <> suffix, "I" <> base <> "Mock" <> suffix
            , map toUpper (snake base) <> "_MOCK" <> suffix <> "_DEPTH" ]
        suffix' = freeSuffix modules namesWith
        mockNames =
            case namesWith suffix' of
                [cls, ctl, depth] -> MockNames (T.pack cls) (T.pack ctl) (T.pack depth) (T.pack (snake base <> "_mock" <> suffix'))
                _ -> MockNames "" "" "" ""
        names = iface : concatMap (paramTypeNames True modules) procs
        source = mockSource (Types (structFieldsOf modules) (enumVariantsOf modules)) mockNames iface procs

-- | A result if the project declares the interface, an error otherwise.
withInterface :: Modules -> Identifier -> Either T.Text a -> Either T.Text a
withInterface modules iface result =
    case interfaceOf modules iface of
        Just _ -> result
        Nothing -> Left ("No interface " <> T.pack iface <> " in the project.")

----------------------------------------
-- Where the source goes

-- | The edits that write a source into a file: the missing imports after the
-- existing ones, and the source at the line of the cursor, after the
-- top-level element that holds the cursor, or at the end of the file when the
-- cursor is among the imports.
insertion :: Modules -> FilePath -> T.Text -> LSP.Position -> [Identifier] -> T.Text -> [LSP.TextEdit]
insertion modules path text (LSP.Position line column) names source =
    [ LSP.TextEdit (LSP.Range importsAt importsAt)
        (T.unlines (map (\m -> "import " <> m <> ";") missing) <> (if null imported then "\n" else ""))
    | not (null missing) ]
    ++ [ LSP.TextEdit (LSP.Range sourceAt sourceAt) (above <> source <> below) ]

    where

        textLines = T.lines text
        -- A blank line around the source, unless there is one already.
        LSP.Position at _ = sourceAt
        blankAt n = maybe True (T.null . T.strip) (listToMaybe (drop n textLines))
        unterminated = fromIntegral at >= length textLines && not (T.null text) && not ("\n" `T.isSuffixOf` text)
        above = (if unterminated then "\n" else "") <> (if at == 0 || blankAt (fromIntegral at - 1) then "" else "\n")
        below = if blankAt (fromIntegral at) then "" else "\n"
        imported = [ (n, T.strip l) | (n, l) <- zip [0 :: Int ..] textLines, "import " `T.isPrefixOf` T.stripStart l ]
        afterImports = case reverse imported of
            (n, _) : _ -> n + 1
            [] -> 0
        importsAt = LSP.Position (fromIntegral afterImports) 0
        missing =
            nub [ m | name <- names, (declaring, m) <- maybeToList (moduleOf modules name)
                    , declaring /= path, ("import " <> m <> ";") `notElem` map snd imported ]
        endOfFile = LSP.Position (fromIntegral (length textLines)) 0
        here = (fromIntegral line + 1, fromIntegral column + 1)
        -- The line after the element: sourceLine counts from one.
        holding =
            listToMaybe
                [ LSP.Position (fromIntegral (sourceLine end)) 0
                | m <- maybeToList (M.lookup path modules), sd <- maybeToList (semantic m)
                , element <- typedAST sd, Position _ start end <- [getLocation (getAnnotation element)]
                , (sourceLine start, sourceColumn start) <= here && here <= (sourceLine end, sourceColumn end) ]
        sourceAt =
            case holding of
                Just after -> after
                Nothing -> if fromIntegral line < afterImports then endOfFile else LSP.Position line 0

-- | The file and the name of the module that declare a top-level name.
moduleOf :: Modules -> Identifier -> Maybe (FilePath, T.Text)
moduleOf modules name =
    listToMaybe
        [ (path, aboutPlace about)
        | (path, m) <- M.toList modules, let idx = moduleIndex m
        , M.member name (indexTopLevel idx)
        , about <- maybeToList (lookup (TopLevel name) (indexAbout idx)) ]

-- | The structs, enums and array size constants in the parameter types of a
-- procedure; walked, also those in the fields and the variant data.
paramTypeNames :: Bool -> Modules -> SAST.InterfaceMember SemanticAnn -> [Identifier]
paramTypeNames walked modules (SAST.InterfaceProcedure _ _ params _ _) =
    concat [ typeNames (SAST.terminaType ty) | SAST.Parameter _ ty _ <- params ]

    where

        typeNames ty =
            case ty of
                SAST.TStruct s -> s : (if walked then concatMap (typeNames . snd) (structFieldsOf modules s) else [])
                SAST.TEnum e -> e : (if walked then concatMap (concatMap typeNames . snd) (enumVariantsOf modules e) else [])
                SAST.TArray t size -> typeNames t ++ identifiersIn (showText size)
                SAST.TOption t -> typeNames t
                SAST.TStatus t -> typeNames t
                SAST.TResult t e -> typeNames t ++ typeNames e
                SAST.TReference _ t -> typeNames t
                SAST.TBoxSubtype t -> typeNames t
                SAST.TConstSubtype t -> typeNames t
                _ -> []

        identifiersIn source =
            [ T.unpack w | w <- T.split (\c -> not (isAlphaNum c || c == '_')) source
                         , Just (c, _) <- [T.uncons w], isAlpha c || c == '_' ]

----------------------------------------
-- The declarations of the project

-- | The interface declared by the programmer with a name: the interfaces it
-- extends and its own procedures.
interfaceOf :: Modules -> Identifier -> Maybe ([SAST.Ident SemanticAnn], [SAST.InterfaceMember SemanticAnn])
interfaceOf modules name =
    listToMaybe
        [ (extends, members)
        | m <- M.elems modules, sd <- maybeToList (semantic m)
        , SAST.TypeDefinition (SAST.Interface SAST.RegularInterface ident extends members _) _ <- typedAST sd
        , SAST.identName ident == name ]

-- | The procedures of an interface, those of the interfaces it extends first.
procedures :: Modules -> Identifier -> [SAST.InterfaceMember SemanticAnn]
procedures modules name =
    case interfaceOf modules name of
        Just (extends, members) -> concatMap (procedures modules . SAST.identName) extends ++ members
        Nothing -> []

-- | The fields of a struct of the project.
structFieldsOf :: Modules -> Identifier -> [(Identifier, SAST.TerminaType SemanticAnn)]
structFieldsOf modules name =
    concat (take 1
        [ [ (SAST.identName f, SAST.terminaType ty) | SAST.FieldDefinition f ty _ <- fs ]
        | m <- M.elems modules, sd <- maybeToList (semantic m)
        , SAST.TypeDefinition (SAST.Struct ident fs _) _ <- typedAST sd
        , SAST.identName ident == name ])

-- | The variants of an enum of the project, with the types of their data.
enumVariantsOf :: Modules -> Identifier -> [(Identifier, [SAST.TerminaType SemanticAnn])]
enumVariantsOf modules name =
    concat (take 1
        [ [ (SAST.identName v, map SAST.terminaType ts) | SAST.EnumVariant v ts _ <- vs ]
        | m <- M.elems modules, sd <- maybeToList (semantic m)
        , SAST.TypeDefinition (SAST.Enum ident vs _) _ <- typedAST sd
        , SAST.identName ident == name ])

----------------------------------------
-- Names

-- | The name of an interface without its I.
stripped :: Identifier -> Identifier
stripped iface =
    case iface of
        'I' : rest@(c : _) -> if isUpper c then rest else iface
        _ -> iface

-- | A name in snake case: CharDev is char_dev, and UARTDev is uart_dev.
snake :: Identifier -> Identifier
snake name =
    concat [ (if boundary before c after then "_" else "") ++ [toLower c]
           | (before, c, after) <- zip3 (' ' : name) name (drop 1 name ++ " ") ]

    where

        boundary before c after = isUpper c && (isLower before || isDigit before || (isUpper before && isLower after))

-- | The first suffix (none, then 2, 3...) that leaves every name undeclared.
freeSuffix :: Modules -> (String -> [Identifier]) -> String
freeSuffix modules namesWith = fresh (1 :: Int)

    where

        taken name = any (M.member name . indexTopLevel . moduleIndex) (M.elems modules)
        fresh n =
            let suffix = if n == 1 then "" else show n
            in if any taken (namesWith suffix) then fresh (n + 1) else suffix

----------------------------------------
-- The implementation

-- | The source of a resource class that provides an interface, with an empty
-- body in each procedure and a _ before the name of each parameter.
implementation :: Identifier -> Identifier -> [SAST.InterfaceMember SemanticAnn] -> T.Text
implementation cls iface members =
    T.unlines (("resource class " <> T.pack cls <> " provides " <> T.pack iface <> " {") : "" : concatMap procedure members ++ ["};"])

    where

        -- Parameters filled up to 80 columns.
        procedure (SAST.InterfaceProcedure ak ident params _ _) =
            [ render (pretty ("    procedure " <> T.pack (SAST.identName ident))
                <> filledParams (map pretty (maybeToList (self ak) ++ map param params)) <+> "{")
            , "        return;"
            , "    }"
            , "" ]

        param (SAST.Parameter ident ty _) =
            "_" <> T.pack (SAST.identName ident) <> " : " <> showText (SAST.terminaType ty)
