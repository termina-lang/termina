{-# LANGUAGE LambdaCase #-}
-- | Parser-stage error *detail*: asserts the error constructor and payload, not
-- just the PE-NNN code. Complements 'Parser.Negative.CodeSpec'.
module Parser.Negative.DetailSpec (spec) where

import Parser.Common (parserStageError, moduleStageError)
import Modules.Modules (ModuleDependency(..))
import Parser.Errors (Error(..), parseError, parseErrorEnd)
import qualified Data.Text as T
import Parser.Parsing (parseTerminaModule)
import Core.AST (DocPlacement(..))
import Utils.Annotations (AnnotatedError(..))
import Text.Parsec (errorPos, sourceLine, sourceColumn)
import Text.Parsec.Error (errorMessages, messageString)
import qualified Data.List as L

import Test.Hspec

modA, modB :: String
modA = unlines ["import pkg.b;", "", "function fa() -> u32 { return 0 : u32; }"]
modB = unlines ["import pkg.a;", "", "function fb() -> u32 { return 0 : u32; }"]

-- | app/main imports pkg/x, which imports the cycle between pkg/a and pkg/b.
cycleBehindX :: [(String, String)]
cycleBehindX =
  [ ("app/main", unlines ["import pkg.x;", "", "function fm() -> u32 { return 0 : u32; }"])
  , ("pkg/x", unlines ["import pkg.a;", "", "function fx() -> u32 { return 0 : u32; }"])
  , ("pkg/a", modA)
  , ("pkg/b", modB) ]

-- | The messages of the parse error of a single module, or Nothing if the
-- module parses or fails for another reason.
parseMessages :: String -> Maybe [String]
parseMessages src =
  case moduleStageError src of
    Just (AnnotatedError (EParseError err) _) -> Just (map messageString (errorMessages err))
    _ -> Nothing

-- | One source per place where a name is declared, each with a name that
-- contains two consecutive underscores.
doubleUnderscore :: [(String, String, String)]
doubleUnderscore =
  [ ("a struct", "struct foo__bar { a : u32; };", identifierMsg "foo__bar")
  , ("a field", "struct Foo { a__b : u32; };", identifierMsg "a__b")
  , ("an enum variant", "enum E { Va__r, Other };", identifierMsg "Va__r")
  , ("a function", "function do__it() -> u32 { return 0 : u32; }", identifierMsg "do__it")
  , ("a parameter", "function f(x__y : u32) -> u32 { return x__y; }", identifierMsg "x__y")
  , ("an ignored parameter", "function f(_x__y : u32) -> u32 { return 0 : u32; }", identifierMsg "_x__y")
  , ("a local", "function f() -> u32 { var t__v : u32 = 0 : u32; return t__v; }", identifierMsg "t__v")
  , ("a method", "resource class C { method m__n(&priv self) { return; } };", identifierMsg "m__n")
  , ("a case argument", "function f(o : Option<u32>) -> u32 { var r : u32 = 0 : u32; match o { case Some(a__b) => { r = a__b; } case None => { r = 1 : u32; } } return r; }", identifierMsg "a__b")
  , ("a module", "import foo__bar.baz;", "Namespace and module names cannot contain two consecutive underscores: foo__bar.baz.")
  ]
  where
    identifierMsg name = "Identifiers cannot contain two consecutive underscores: " ++ name ++ "."

-- | The placement, line and column of a misplaced documentation comment in a
-- module, or Nothing if the module parses or fails for another reason.
misplacedAt :: [String] -> Maybe (DocPlacement, Int, Int)
misplacedAt src =
  case parseTerminaModule "test" "test" (unlines src) of
    Left err | EMisplacedDocComment placement _ <- parseError err ->
      Just (placement, sourceLine (errorPos err), sourceColumn (errorPos err))
    _ -> Nothing

-- | Whether a misplaced documentation comment in a module is one before an
-- element with a space before a <, or Nothing if the module parses or fails
-- for another reason.
spacedAt :: [String] -> Maybe Bool
spacedAt src =
  case parseTerminaModule "test" "test" (unlines src) of
    Left err | EMisplacedDocComment _ hasSpace <- parseError err -> Just hasSpace
    _ -> Nothing

-- | The line and column where a parse error starts and ends in a module, or
-- Nothing if the module parses.
spanAt :: [String] -> Maybe (Int, Int, Int, Int)
spanAt src =
  case parseTerminaModule "test" "test" (unlines src) of
    Left err -> let end = parseErrorEnd (T.pack (unlines src)) err
                in Just (sourceLine (errorPos err), sourceColumn (errorPos err), sourceLine end, sourceColumn end)
    Right _ -> Nothing

-- | Modules with an error in a documentation comment, each with the start and
-- the end of what the error points at.
spans :: [(String, [String], (Int, Int, Int, Int))]
spans =
  [ ("a misplaced block comment", ["enum E {", "    A, /**< a */", "    B /** < b */", "};"], (3, 7, 3, 17))
  , ("a misplaced line comment", ["struct S {", "    x : u32; ///  < x", "};"], (2, 14, 2, 22))
  , ("a misplaced comment of two lines", ["function f() {", "    return;", "    /** One.", "        Two. */", "}"], (3, 5, 4, 16))
  , ("a second comment", ["struct S {", "    /// Before.", "    x : u32; ///< After.", "};"], (3, 14, 3, 25))
  , ("an unknown tag", ["/**", " * @foo bar", " */", "function f() { return; }"], (2, 4, 2, 8))
  , ("an error that is not in a comment", ["function f( { return; }"], (1, 13, 1, 13))
  ]

-- | Modules with a misplaced comment before an element, each with whether the
-- comment has a space between its opener and a <.
spaced :: [(String, [String], Bool)]
spaced =
  [ ("a block comment after the last variant", ["enum E {", "    A, /**< a */", "    B /** < b */", "};"], True)
  , ("a line comment after a field", ["struct S {", "    x : u32; ///  < x", "};"], True)
  , ("a comment that no case follows", [ "function f(o : Option<u32>) -> u32 {", "    var r : u32 = 0;"
                                       , "    match o {", "        case Some(x) => { r = x; }"
                                       , "        case None => { r = 1; } /// < none", "    }"
                                       , "    return r;", "}" ], True)
  , ("a comment inside an expression", ["function f() -> u32 {", "    let x : u32 = /** mid */ 3;", "    return x;", "}"], False)
  ]

-- | One module per kind of misplaced documentation comment, with the placement
-- and the position of the comment.
misplaced :: [(String, [String], (DocPlacement, Int, Int))]
misplaced =
  [ ("a block comment before the imports", ["/** Header. */", "import foo.bar;"], (DocBefore, 1, 1))
  , ("a module comment after a declaration", ["function f() { return; }", "//! Late."], (DocModule, 2, 1))
  , ("a comment that no statement follows", ["function f() {", "    return;", "    /// Nothing.", "}"], (DocBefore, 3, 5))
  , ("a comment at the end of the module", ["function f() { return; }", "/// Nothing."], (DocBefore, 2, 1))
  , ("a comment that no case follows", [ "function f(o : Option<u32>) -> u32 {", "    var r : u32 = 0;"
                                       , "    match o {", "        case Some(x) => { r = x; }"
                                       , "        case None => { r = 1; }", "        /// Nothing.", "    }"
                                       , "    return r;", "}" ], (DocBefore, 6, 9))
  , ("a comment inside an expression", ["function f() -> u32 {", "    let x : u32 = /** mid */ 3;", "    return x;", "}"], (DocBefore, 2, 19))
  , ("a comment after with nothing before", ["function f() {", "    ///< After nothing.", "    return;", "}"], (DocAfter, 2, 5))
  , ("a comment before on the side of after", ["struct S {", "    x : u32 /// Wrong side.", "    ;", "};"], (DocBefore, 2, 13))
  , ("a comment after an import", ["import foo.bar; ///< Wrong.", "function f() { return; }"], (DocAfter, 1, 17))
  , ("a comment before a parameter", ["function f(/// The value.", "    v : u32) { return; }"], (DocBefore, 1, 12))
  , ("a comment after on the line below its field", ["struct S {", "    x : u32;", "    ///< Below.", "};"], (DocAfter, 3, 5))
  , ("a second line of a comment after", ["struct S {", "    x : u32; ///< First.", "             ///< Second.", "};"], (DocAfter, 3, 14))
  , ("a comment after a function", ["function f() {", "    return;", "} ///< A function."], (DocAfter, 3, 3))
  , ("a comment after a method", ["resource class C provides I {", "    method m(&priv self) { return; } ///< A method.", "};"], (DocAfter, 2, 38))
  , ("a comment after an interface procedure", ["interface I {", "    procedure p(&mut self); ///< A procedure.", "};"], (DocAfter, 2, 29))
  , ("a comment after the brace of a branch", ["function f(v : u32) {", "    if (v == 0) { ///< First.", "        return;", "    }", "    return;", "}"], (DocAfter, 2, 19))
  , ("a comment that no statement of a branch follows", ["function f(v : u32) {", "    if (v == 0) {", "        return;", "        /// Nothing.", "    }", "    return;", "}"], (DocBefore, 4, 9))
  , ("a comment that no field follows", ["struct S {", "    x : u32;", "    /// Nothing.", "};"], (DocBefore, 3, 5))
  , ("a comment that no variant follows", ["enum E {", "    A", "    /// Nothing.", "};"], (DocBefore, 3, 5))
  , ("a comment that no procedure follows", ["interface I {", "    procedure p(&mut self);", "    /// Nothing.", "};"], (DocBefore, 3, 5))
  , ("a comment that no member follows", ["resource class C provides I {", "    method m(&priv self) { return; }", "    /// Nothing.", "};"], (DocBefore, 3, 5))
  , ("a comment before what is not an element", ["/// Doc.", "123;"], (DocBefore, 1, 1))
  , ("a comment before an element that does not start", ["function f() {", "    /// Doc.", "    = 1;", "}"], (DocBefore, 2, 5))
  ]

-- | The line and column of the second documentation comment of an element, or
-- Nothing if the module parses or fails for another reason.
secondCommentAt :: [String] -> Maybe (Int, Int)
secondCommentAt src =
  case parseTerminaModule "test" "test" (unlines src) of
    Left err | ETwoDocComments <- parseError err ->
      Just (sourceLine (errorPos err), sourceColumn (errorPos err))
    _ -> Nothing

-- | One module per kind of element with a comment before it and another one
-- after it, with the position of the comment after it.
twoComments :: [(String, [String], (Int, Int))]
twoComments =
  [ ("a field", ["struct S {", "    /// Before.", "    x : u32; ///< After.", "};"], (3, 14))
  , ("a port", ["task class T {", "    /// Before.", "    i : in u32 triggers a; ///< After."
               , "    action a(&priv self, v : u32) { return; }", "};"], (3, 28))
  , ("a statement", ["function f() {", "    /// Before.", "    return; ///< After.", "}"], (3, 13))
  , ("a constant", ["/// Before.", "const a : u32 = 1; ///< After."], (2, 20))
  , ("a variant", ["enum E {", "    /// Before.", "    A, ///< After.", "    B", "};"], (3, 8))
  ]

-- | The error in the tags of a documentation comment and its line and column,
-- or Nothing if the module parses or fails for another reason.
docTagErrorAt :: [String] -> Maybe (Error, (Int, Int))
docTagErrorAt src =
  case parseTerminaModule "test" "test" (unlines src) of
    Left err -> case parseError err of
      e@(EUnknownDocTag _) -> Just (e, at err)
      e@(EMalformedDocTag _) -> Just (e, at err)
      _ -> Nothing
    Right _ -> Nothing

  where

    at err = (sourceLine (errorPos err), sourceColumn (errorPos err))

-- | One module per kind of error in the tags, with the error and its position.
docTagErrors :: [(String, [String], (String, (Int, Int)))]
docTagErrors =
  [ ("an unknown tag in a block comment", ["/**", " * Summary.", " *", " * @brief Nope.", " */", "function f() { return; }"], ("EUnknownDocTag \"brief\"", (4, 4)))
  , ("an unknown tag in a run of line comments", ["/// Summary.", "///", "/// @brief Nope.", "function f() { return; }"], ("EUnknownDocTag \"brief\"", (3, 5)))
  , ("an unknown tag after a tab", ["struct S {", "\t/**", "\t * @brief Nope.", "\t */", "\tx : u32;", "};"], ("EUnknownDocTag \"brief\"", (3, 5)))
  , ("an unknown tag on the line of the delimiter", ["/** @brief Nope. */", "function f() { return; }"], ("EUnknownDocTag \"brief\"", (1, 5)))
  , ("an unknown tag in a comment after a field", ["struct S {", "    x : u32; /**< @todo Later. */", "};"], ("EUnknownDocTag \"todo\"", (2, 19)))
  , ("a parameter without a name", ["/**", " * Summary.", " * @param", " */", "function f() { return; }"], ("EMalformedDocTag (MissingArgument \"param\")", (3, 4)))
  , ("text after the tags", ["/**", " * Summary.", " * @pre Never.", " *", " * Loose text.", " */", "function f() { return; }"], ("EMalformedDocTag TextAfterTags", (5, 4)))
  ]

-- | The line and column of a parse error that is not about documentation
-- comments, or Nothing if the module parses or fails for another reason.
plainErrorAt :: [String] -> Maybe (Int, Int)
plainErrorAt src =
  case parseTerminaModule "test" "test" (unlines src) of
    Left err -> case parseError err of
      EParseError _ -> Just (sourceLine (errorPos err), sourceColumn (errorPos err))
      _ -> Nothing
    Right _ -> Nothing

-- | Initializers with a parse error in the value of a field, each with the
-- position of the error.
errorsInInitializers :: [(String, [String], (Int, Int))]
errorsInInitializers =
  [ ("a field of a resource", ["resource r : C = {", "    a = 1 +,", "    b = 0", "};"], (2, 12))
  , ("a field of a struct inside a field", ["resource r : C = {", "    a = { x = 0, y 0 } : S,", "    b = 0", "};"], (2, 20))
  , ("a struct filling an array", ["resource r : C = {", "    a = [{", "        x = 0,", "        y 0", "    } : S; 4],", "    b = 0", "};"], (4, 11))
  , ("an unknown operator after a field", ["resource r : C = {", "    a : 0", "};"], (2, 7))
  ]

-- | One module per kind of documented element with a parse error inside it,
-- with the position of the error.
errorsInDocumented :: [(String, [String], (Int, Int))]
errorsInDocumented =
  [ ("a function", ["/// Doc.", "function f() -> u32 {", "    return x + ;", "}"], (3, 16))
  , ("a function, at its second token", ["/// Doc.", "function 1f() { return; }"], (2, 10))
  , ("an extern function", ["/// Doc.", "extern function f(x : ) -> u8;"], (2, 23))
  , ("a global constant", ["/// Doc.", "const a : u32 = ;"], (2, 17))
  , ("a struct", ["/// Doc.", "struct S {", "    x : u32", "};"], (4, 1))
  , ("a statement", ["function f() {", "    /// Doc.", "    let x : u8 = ;", "}"], (3, 18))
  , ("a statement in a branch", ["function f(v : u32) {", "    if (v == 0) {", "        /// Doc.", "        let x : u8 = ;", "    }", "    return;", "}"], (4, 22))
  , ("a case of a match", [ "function f(o : Option<u32>) -> u32 {", "    var r : u32 = 0;", "    match o {", "        /// Doc."
                          , "        case Some(x) => { r = ; }", "        case None => { r = 1; }", "    }", "    return r;", "}" ], (5, 29))
  , ("a field", ["struct S {", "    /// Doc.", "    x : ;", "};"], (3, 9))
  , ("a variant", ["enum E {", "    /// Doc.", "    A(,", "};"], (3, 7))
  , ("an interface procedure", ["interface I {", "    /// Doc.", "    procedure p(&mut self, x : );", "};"], (3, 32))
  , ("a method", ["resource class C provides I {", "    /// Doc.", "    method m(&priv self) { return 1 + ; }", "};"], (3, 39))
  , ("a field of a class", ["resource class C provides I {", "    /// Doc.", "    x : ;", "};"], (3, 9))
  , ("a port", ["task class T {", "    /// Doc.", "    i : in u32 triggers ;", "    action a(&priv self, v : u32) { return; }", "};"], (3, 25))
  ]

-- | A module with its documentation comments, which take a line of their own
-- in 'errorsInDocumented', blanked, so that the other lines keep their place.
withoutDocs :: [String] -> [String]
withoutDocs = map (\line -> if "///" `L.isPrefixOf` dropWhile (== ' ') line then "" else line)

spec :: Spec
spec = describe "Parser stage: error detail" $ do
  describe "PE-001 points at the error inside a documented element" $
    mapM_ (\(what, src, expected) -> it ("for " ++ what) $ plainErrorAt src `shouldBe` Just expected) errorsInDocumented
  describe "PE-001 points at the error inside the value of a field" $
    mapM_ (\(what, src, expected) -> it ("for " ++ what) $ plainErrorAt src `shouldBe` Just expected) errorsInInitializers
  describe "A documented element fails as it does without its comment" $
    mapM_ (\(what, src, _) -> it ("for " ++ what) $ plainErrorAt src `shouldBe` plainErrorAt (withoutDocs src)) errorsInDocumented
  describe "PE-011 and PE-012 point at the tag" $
    mapM_ (\(what, src, (expected, pos)) -> it ("for " ++ what) $
      fmap (\(e, p) -> (show e, p)) (docTagErrorAt src) `shouldBe` Just (expected, pos)) docTagErrors
  describe "PE-009 points at the comment" $
    mapM_ (\(what, src, expected) -> it ("for " ++ what) $ misplacedAt src `shouldBe` Just expected) misplaced
  describe "an error in a documentation comment spans the comment or the tag" $
    mapM_ (\(what, src, expected) -> it ("for " ++ what) $ spanAt src `shouldBe` Just expected) spans
  describe "PE-009 tells a space between the opener and a <" $
    mapM_ (\(what, src, expected) -> it ("for " ++ what) $ spacedAt src `shouldBe` Just expected) spaced
  describe "PE-010 points at the comment after the element" $
    mapM_ (\(what, src, expected) -> it ("for " ++ what) $ secondCommentAt src `shouldBe` Just expected) twoComments
  it "PE-001 wraps the underlying parse error" $
    moduleStageError "function f() -> { return; }" `shouldSatisfy` \case
      Just (AnnotatedError (EParseError _) _) -> True
      _ -> False
  it "PE-001 rejects an action with a return type" $
    moduleStageError "task class T { s : sink u32 triggers a; action a(&priv self, x : u32) -> u32 { return x; } };" `shouldSatisfy` \case
      Just (AnnotatedError (EParseError _) _) -> True
      _ -> False
  it "PE-004 carries the detected import cycle" $
    parserStageError [("pkg/a", modA), ("pkg/b", modB)] `shouldSatisfy` \case
      Just (AnnotatedError (EImportedFilesLoop deps) _) -> not (null deps)
      _ -> False
  it "PE-004 gives the modules of the cycle in the order of the imports" $
    (case parserStageError cycleBehindX of
      Just (AnnotatedError (EImportedFilesLoop deps) _) -> Just [ qname | ModuleDependency qname _ <- deps ]
      _ -> Nothing) `shouldBe` Just ["pkg/a", "pkg/b", "pkg/a"]
  describe "PE-001 rejects an invalid module path, with that message alone" $ do
    it "when it begins with termina" $
      parseMessages "import termina.types;" `shouldBe` Just ["User-defined modules are not allowed in the termina namespace: termina.types."]
    it "when a name begins with an uppercase letter" $
      parseMessages "import Drivers.uart;" `shouldBe` Just ["Namespace and module names begin with a lowercase letter: Drivers.uart."]
    it "when a name begins with a digit" $
      parseMessages "import drivers.9uart;" `shouldBe` Just ["Namespace and module names begin with a lowercase letter: drivers.9uart."]
    it "when a name contains an uppercase letter" $
      parseMessages "import drivers.uArt;" `shouldBe` Just ["Namespace and module names only contain lowercase letters, digits and underscores: drivers.uArt."]
  describe "PE-001 rejects two consecutive underscores, with that message alone" $
    mapM_ (\(place, src, msg) -> it ("in " ++ place) $
              parseMessages src `shouldBe` Just [msg])
      doubleUnderscore
