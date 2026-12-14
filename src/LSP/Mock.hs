{-# LANGUAGE OverloadedStrings #-}

-- | The mock of an interface as Termina source: a resource class that provides
-- it and an interface of control through which a case programs it. A call
-- checks its inputs against the head of a queue and writes its outputs.
module LSP.Mock (Types(..), MockNames(..), mockSource) where

import qualified Data.Text as T
import Prettyprinter (pretty, (<+>))

import Core.AST (Identifier)
import qualified Semantic.AST as SAST
import Semantic.Types (SemanticAnn)
import Utils.Printer (ShowText(showText), filledParams, render)

type Ty = SAST.TerminaType SemanticAnn

-- | The declarations of the project that the mock reads, by name.
data Types = Types
  { structFields :: Identifier -> [(Identifier, Ty)]
  , enumVariants :: Identifier -> [(Identifier, [Ty])]
  }

-- | The names of what the mock declares.
data MockNames = MockNames
  { mockClass :: T.Text
  , mockInterface :: T.Text
  , mockDepth :: T.Text
  , mockInstance :: T.Text
  }

----------------------------------------
-- Statements

-- | A statement of a body: a line, a block with its first and last lines, or
-- a chain of if, else if and else.
data Stmt = Line T.Text | Block T.Text [Stmt] T.Text | Chain [(T.Text, [Stmt])]

-- | The lines of a statement at an indentation.
stmtLines :: Int -> Stmt -> [T.Text]
stmtLines n stmt =
    case stmt of
        Line l -> [pad <> l]
        Block open body close -> (pad <> open) : concatMap (stmtLines (n + 4)) body ++ [pad <> close]
        Chain branches ->
            concat (zipWith branch (pad : repeat (pad <> "} ")) branches) ++ [pad <> "}"]

    where

        pad = T.replicate n " "
        branch lead (open, body) = (lead <> open) : concatMap (stmtLines (n + 4)) body

-- | A value that the mock reads or writes: an expression, or what a
-- reference points to.
data Obj = Value T.Text | Deref T.Text

whole :: Obj -> T.Text
whole (Value o) = o
whole (Deref o) = "*" <> o

field :: Obj -> Identifier -> Obj
field (Value o) f = Value (o <> "." <> T.pack f)
field (Deref o) f = Value (o <> "->" <> T.pack f)

element :: Obj -> T.Text -> Obj
element (Value o) i = Value (o <> "[" <> i <> "]")
element (Deref o) i = Value ("(*" <> o <> ")[" <> i <> "]")

-- | The checks that two values are equal: check_eq on basic types, field by
-- field on structs, variant and data on enums, and element by element on
-- arrays, with the check_eq_*_at of the index of the innermost array. Reals
-- unchecked.
compareValues :: Types -> Int -> Maybe T.Text -> Obj -> Obj -> Ty -> [Stmt]
compareValues types depth index actual expected ty =
    case ty of
        SAST.TStruct s ->
            concat [ compareValues types depth index (field actual f) (field expected f) fty | (f, fty) <- structFields types s ]
        SAST.TArray t size ->
            let i = "i_" <> T.pack (show depth)
                checks = compareValues types (depth + 1) (Just i) (element actual i) (element expected i) t
            in [ Block ("for " <> i <> " : usize in 0 .. " <> showText size <> " {") checks "}" | not (null checks) ]
        SAST.TEnum e ->
            variants [ (T.pack v, T.pack e <> "::" <> T.pack v, ts) | (v, ts) <- enumVariants types e ]
        SAST.TOption t -> variants [ ("Some", "Some", [t]), ("None", "None", []) ]
        SAST.TStatus t -> variants [ ("Success", "Success", []), ("Failure", "Failure", [t]) ]
        SAST.TResult t e -> variants [ ("Ok", "Ok", [t]), ("Error", "Error", [e]) ]
        _ ->
            case checkSuffix ty of
                Just suffix -> [Line (checkEq suffix <> whole actual <> ", " <> whole expected <> ");")]
                Nothing -> []

    where

        -- The call of a check_eq up to its values, with the index if any.
        checkEq suffix = "self->t.check_eq_" <> suffix <> maybe "(" (\i -> "_at(" <> i <> ", ") index
        bound side k = side <> "_" <> T.pack (show depth) <> "_" <> T.pack (show k)
        dataChecks ts =
            [ compareValues types (depth + 1) index (Value (bound "actual" k)) (Value (bound "expected" k)) t
            | (k, t) <- zip [0 :: Int ..] ts ]
        -- A pattern of a variant; a _ before each name its arm does not read.
        pattern v side readsData =
            case readsData of
                [] -> "case " <> v
                _ -> "case " <> v <> "(" <> T.intercalate ", "
                        [ (if r then "" else "_") <> bound side k | (k, r) <- zip [0 :: Int ..] readsData ] <> ")"
        variants vs =
            [ Line (checkEq "bool" <> whole actual <> " is " <> name <> ", " <> whole expected <> " is " <> name <> ");")
            | (_, name, _) <- vs ]
            ++ (if all (\(_, _, ts) -> all null (dataChecks ts)) vs
                    then []
                    else [Block ("match " <> whole actual <> " {") (map (outer vs) vs) "}"])
        outer vs (v, _, ts) =
            let checks = dataChecks ts
            in if all null checks
                then Block (pattern v "actual" (map (const False) ts) <> " => {") [] "}"
                else Block (pattern v "actual" (map (not . null) checks) <> " => {")
                        [Block ("match " <> whole expected <> " {") (map (inner v checks) vs) "}"] "}"
        inner v checks (v', _, ts') =
            if v' == v
                then Block (pattern v' "expected" (map (not . null) checks) <> " => {") (concat checks) "}"
                else Block (pattern v' "expected" (map (const False) ts') <> " => {") [] "}"

-- | The copy of a value of a type, element by element in an array.
assign :: Int -> Obj -> Obj -> Ty -> [Stmt]
assign depth target source ty =
    case ty of
        SAST.TArray t size ->
            let i = "i_" <> T.pack (show depth)
            in [Block ("for " <> i <> " : usize in 0 .. " <> showText size <> " {")
                    (assign (depth + 1) (element target i) (element source i) t) "}"]
        _ -> [Line (whole target <> " = " <> whole source <> ";")]

-- | A value of a type to start a field with: zero, false, the first variant.
initialValue :: Types -> Ty -> T.Text
initialValue types ty =
    case ty of
        SAST.TBool -> "false"
        SAST.TChar -> "'\\0'"
        SAST.TFloat32 -> "0.0"
        SAST.TFloat64 -> "0.0"
        SAST.TStruct s ->
            "{" <> T.intercalate ", " [ T.pack f <> " = " <> initialValue types fty | (f, fty) <- structFields types s ]
                <> "} : " <> T.pack s
        SAST.TEnum e ->
            case enumVariants types e of
                (v, ts) : _ -> T.pack e <> "::" <> T.pack v <> arguments ts
                [] -> T.pack e
        SAST.TOption _ -> "None"
        SAST.TStatus _ -> "Success"
        SAST.TResult t _ -> "Ok" <> arguments [t]
        SAST.TArray t size -> "[" <> initialValue types t <> "; " <> showText size <> "]"
        _ -> "0"

    where

        arguments [] = ""
        arguments ts = "(" <> T.intercalate ", " (map (initialValue types) ts) <> ")"

----------------------------------------
-- The procedures of the interface

-- | A parameter of a procedure of the interface.
data Param = Param
  { paramName :: T.Text
  , paramTy :: Ty -- ^ the type of its value
  , paramRead :: Bool -- ^ its value enters the procedure: all but &out
  , paramWritten :: Bool -- ^ passed by &mut or &out: the procedure writes it
  , paramActual :: Obj -- ^ its value in the body
  }

-- | A value that a case programs for a call: an input or an output.
data Slot = Slot { slotName :: T.Text, slotTy :: Ty }

-- | A procedure of the interface. Its parameters are Nothing when one is not
-- data, such as a box; its body is then empty.
data Procedure = Procedure
  { procName :: T.Text
  , procAccess :: SAST.AccessKind
  , procParams :: Maybe [Param]
  , procSource :: [SAST.Parameter SemanticAnn]
  }

-- | A procedure of the interface, with what the mock does with each parameter.
procedureOf :: SAST.InterfaceMember SemanticAnn -> Procedure
procedureOf (SAST.InterfaceProcedure ak ident params _ _) =
    Procedure (T.pack (SAST.identName ident)) ak (mapM paramOf params) params

    where

        paramOf (SAST.Parameter pident ty _) =
            let name = T.pack (SAST.identName pident)
                held value param = if isData value then Just param else Nothing
            in case SAST.terminaType ty of
                SAST.TReference SAST.Mutable value -> held value (Param name value True True (Deref name))
                SAST.TReference SAST.Out value -> held value (Param name value False True (Deref name))
                SAST.TReference SAST.Immutable value -> held value (Param name value True False (Deref name))
                value -> held value (Param name value True False (Value name))

-- | A type whose values the mock can hold in a queue.
isData :: Ty -> Bool
isData ty =
    case ty of
        SAST.TStruct _ -> True
        SAST.TEnum _ -> True
        SAST.TArray t _ -> isData t
        SAST.TOption t -> isData t
        SAST.TStatus t -> isData t
        SAST.TResult t e -> isData t && isData e
        SAST.TFloat32 -> True
        SAST.TFloat64 -> True
        _ -> maybe False (const True) (checkSuffix ty)

-- | The type in the name of the check_eq of TestChecks for a type.
checkSuffix :: Ty -> Maybe T.Text
checkSuffix ty =
    case ty of
        SAST.TUInt8 -> Just "u8"
        SAST.TUInt16 -> Just "u16"
        SAST.TUInt32 -> Just "u32"
        SAST.TUInt64 -> Just "u64"
        SAST.TInt8 -> Just "i8"
        SAST.TInt16 -> Just "i16"
        SAST.TInt32 -> Just "i32"
        SAST.TInt64 -> Just "i64"
        SAST.TUSize -> Just "usize"
        SAST.TBool -> Just "bool"
        SAST.TChar -> Just "char"
        _ -> Nothing

-- | Whether the procedure keeps a queue of calls: &mut self and data only.
queued :: Procedure -> Bool
queued p = procAccess p == SAST.Mutable && maybe False (const True) (procParams p)

-- | The parameters of a procedure that the mock holds.
heldParams :: Procedure -> [Param]
heldParams = concat . procParams

-- | The checks of the value of an input against an expected one.
checksOf :: Types -> Param -> Obj -> [Stmt]
checksOf types x expected = compareValues types 0 Nothing (paramActual x) expected (paramTy x)

-- | Whether the value of an input is checked.
checked :: Types -> Param -> Bool
checked types x = paramRead x && not (null (checksOf types x (Value "")))

-- | The values of a call that a case programs: each input that is checked,
-- and each output, with _out after its name.
expectSlots :: Types -> Procedure -> [Slot]
expectSlots types p =
    concat [ [ Slot (paramName x) (paramTy x) | checked types x ] ++ [ outSlot x | paramWritten x ]
           | x <- heldParams p ]

-- | The outputs that a call writes while the procedure is ignored.
ignoreSlots :: Procedure -> [Slot]
ignoreSlots p = [ outSlot x | x <- heldParams p, paramWritten x ]

outSlot :: Param -> Slot
outSlot x = Slot (paramName x <> "_out") (paramTy x)

-- | The name of a field of the mock for a procedure.
fieldName :: Procedure -> T.Text -> T.Text
fieldName p name = procName p <> "_" <> name

-- | The first line of a procedure, parameters filled up to 80 columns.
header :: T.Text -> T.Text -> [T.Text] -> T.Text
header name receiver params =
    render (pretty ("    procedure " <> name) <> filledParams (map pretty (receiver : params)))

-- | A parameter of a procedure of control; an array goes by reference.
slotText :: Slot -> T.Text
slotText s =
    case slotTy s of
        SAST.TArray _ _ -> slotName s <> " : &" <> showText (slotTy s)
        ty -> slotName s <> " : " <> showText ty

-- | The value of a parameter of a procedure of control.
slotValue :: Slot -> Obj
slotValue s =
    case slotTy s of
        SAST.TArray _ _ -> Deref (slotName s)
        _ -> Value (slotName s)

----------------------------------------
-- The source

-- | The source of the mock of an interface with its procedures, those of the
-- interfaces it extends included.
mockSource :: Types -> MockNames -> Identifier -> [SAST.InterfaceMember SemanticAnn] -> T.Text
mockSource types names iface members =
    T.unlines $
        [ "constexpr " <> mockDepth names <> " : usize = 8;"
        , ""
        , "interface " <> mockInterface names <> " {" ]
        ++ concatMap (controlDeclarations types) procs
        ++ [ "    procedure verify(&mut self);"
           , "};"
           , "" ]
        ++ initializerComment types names iface procs
        ++ [ "resource class " <> mockClass names <> " provides " <> T.pack iface <> ", " <> mockInterface names <> " {"
           , ""
           , "    t : access TestChecks;"
           , "" ]
        ++ concat [ fs ++ [""] | p <- procs, let fs = fields types names p, not (null fs) ]
        ++ concatMap (\p -> procedureLines types names p ++ [""]) procs
        ++ concatMap (\p -> controlLines types names p ++ [""]) procs
        ++ verifyLines procs
        ++ [ ""
           , "};" ]

    where

        procs = map procedureOf members

-- | The declarations of the procedures of control of a procedure.
controlDeclarations :: Types -> Procedure -> [T.Text]
controlDeclarations types p =
    [ header (procName p <> "_expect") "&mut self" (map slotText (expectSlots types p)) <> ";" | queued p ]
    ++ [ header (procName p <> "_ignore") "&mut self" (map slotText (ignoreSlots p)) <> ";" | ignorable p ]

-- | Whether the procedure has an _ignore: one with a queue, or with &self and
-- outputs.
ignorable :: Procedure -> Bool
ignorable p = queued p || not (null (ignoreSlots p))

-- | The fields of the mock for a procedure: queue, head, count, ignored flag
-- and the outputs of the ignore.
fields :: Types -> MockNames -> Procedure -> [T.Text]
fields types names p =
    [ "    " <> fieldName p (slotName s) <> " : [" <> showText (slotTy s) <> "; " <> mockDepth names <> "];"
    | queued p, s <- expectSlots types p ]
    ++ [ "    " <> fieldName p "head" <> " : usize;" | queued p, not (null (expectSlots types p)) ]
    ++ [ "    " <> fieldName p "count" <> " : usize;" | queued p ]
    ++ [ "    " <> fieldName p "ignored" <> " : bool;" | queued p ]
    ++ [ "    " <> fieldName p ("ignored_" <> slotName s) <> " : " <> showText (slotTy s) <> ";" | s <- ignoreSlots p ]

-- | The procedure of the interface. Ignored, it writes the outputs of the
-- ignore; otherwise it takes the head of the queue, or fails when it is empty.
procedureLines :: Types -> MockNames -> Procedure -> [T.Text]
procedureLines types names p =
    render (pretty (header (procName p) receiver (map signature (procSource p))) <+> "{")
        : concatMap (stmtLines 8) body
        ++ [ "        return;"
           , "    }" ]

    where

        receiver = if procAccess p == SAST.Mutable then "&mut self" else "&self"
        held = heldParams p
        -- A parameter the body does not use has a _ before its name.
        signature (SAST.Parameter ident ty _) =
            let name = T.pack (SAST.identName ident)
                isUsed = any (\x -> paramName x == name && (paramWritten x || (queued p && checked types x))) held
            in (if isUsed then name else "_" <> name) <> " : " <> showText (SAST.terminaType ty)
        field' name = "self->" <> fieldName p name
        writes source = concat [ assign 0 (paramActual x) (source (outSlot x)) (paramTy x) | x <- held, paramWritten x ]
        ignoredWrites = writes (\s -> Value (field' ("ignored_" <> slotName s)))
        -- A failed call still assigns each &out parameter, with the value of
        -- the ignore.
        failedWrites =
            concat [ assign 0 (paramActual x) (Value (field' ("ignored_" <> slotName (outSlot x)))) (paramTy x)
                   | x <- held, paramWritten x, not (paramRead x) ]
        atHead s = Value (field' (slotName s) <> "[" <> field' "head" <> "]")
        taken =
            concat [ checksOf types x (atHead (Slot (paramName x) (paramTy x))) | x <- held, paramRead x ]
            ++ writes atHead
            ++ [ Line (field' "head" <> " = (" <> field' "head" <> " + 1) % " <> mockDepth names <> ";")
               | not (null (expectSlots types p)) ]
            ++ [ Line (field' "count" <> " = " <> field' "count" <> " - 1;") ]
        body =
            if queued p
                then [Chain [ ("if " <> field' "ignored" <> " {", ignoredWrites)
                            , ("else if " <> field' "count" <> " == 0 {", Line "self->t.fail();" : failedWrites)
                            , ("else {", taken) ]]
                else ignoredWrites

-- | The procedures of control of a procedure: the one that queues a call and
-- the one that ignores the calls.
controlLines :: Types -> MockNames -> Procedure -> [T.Text]
controlLines types names p =
    (if queued p then expectLines else [])
    ++ (if queued p && ignorable p then [""] else [])
    ++ (if ignorable p then ignoreLines else [])

    where

        field' name = "self->" <> fieldName p name
        slots = expectSlots types p
        expectLines =
            render (pretty (header (procName p <> "_expect") "&mut self" (map slotText slots)) <+> "{")
                : concatMap (stmtLines 8)
                    [ Chain [ ("if " <> field' "count" <> " == " <> mockDepth names <> " {", [Line "self->t.fail();"])
                            , ("else {", stored) ]
                    , Line (field' "ignored" <> " = false;") ]
                ++ [ "        return;"
                   , "    }" ]
        stored =
            (if null slots
                then []
                else [Line ("let tail : usize = (" <> field' "head" <> " + " <> field' "count" <> ") % " <> mockDepth names <> ";")])
            ++ concat [ assign 0 (Value (field' (slotName s) <> "[tail]")) (slotValue s) (slotTy s) | s <- slots ]
            ++ [ Line (field' "count" <> " = " <> field' "count" <> " + 1;") ]
        ignoreLines =
            render (pretty (header (procName p <> "_ignore") "&mut self" (map slotText (ignoreSlots p))) <+> "{")
                : concatMap (stmtLines 8)
                    ([ Line (field' "ignored" <> " = true;") | queued p ]
                     ++ concat [ assign 0 (Value (field' ("ignored_" <> slotName s))) (slotValue s) (slotTy s)
                               | s <- ignoreSlots p ])
                ++ [ "        return;"
                   , "    }" ]

-- | The procedure that checks that every call queued has been made.
verifyLines :: [Procedure] -> [T.Text]
verifyLines procs =
    [ "    procedure verify(&mut self) {" ]
    ++ [ "        self->t.check_eq_usize(self->" <> fieldName p "count" <> ", 0);" | p <- procs, queued p ]
    ++ [ "        return;"
       , "    }" ]

-- | The comment of the class, with the declaration of a resource of it.
initializerComment :: Types -> MockNames -> Identifier -> [Procedure] -> [T.Text]
initializerComment types names iface procs =
    [ "/**"
    , " * Mock of `" <> T.pack iface <> "`, programmed through `" <> mockInterface names <> "`. A test"
    , " * declares it in its deployment as:"
    , " *"
    , " * ```termina"
    , " * resource " <> mockInstance names <> " : " <> mockClass names <> " = {" ]
    ++ zipWith (\i l -> " *     " <> l <> (if i == length entries then "" else ",")) [1 :: Int ..] entries
    ++ [ " * };"
       , " * ```"
       , " */" ]

    where

        entries = "t <-> test_checks" : initializers
        initializers =
            concat
                [ [ fieldName p (slotName s) <> " = [" <> initialValue types (slotTy s) <> "; " <> mockDepth names <> "]"
                  | queued p, s <- expectSlots types p ]
                  ++ [ fieldName p "head" <> " = 0" | queued p, not (null (expectSlots types p)) ]
                  ++ [ fieldName p "count" <> " = 0" | queued p ]
                  ++ [ fieldName p "ignored" <> " = false" | queued p ]
                  ++ [ fieldName p ("ignored_" <> slotName s) <> " = " <> initialValue types (slotTy s) | s <- ignoreSlots p ]
                | p <- procs ]
