{-# LANGUAGE OverloadedStrings #-}

-- | Where each name of a module is defined and what each use of a name points
-- at, which is what answers "go to the definition", "find every reference" and
-- the highlight of a name. The index is built from the typed AST, so a name
-- that the type checker rejected has no entry and nothing to jump to.
--
-- Every name written in the source is an identifier with its own position and
-- the tag that the type checker gave it: the one a declaration introduces, a
-- reference to a top-level element, or a reference to a member of a type. The
-- names of types written in a type come with the resolved type.
module LSP.Index (
    Target(..),
    About(..),
    ModuleIndex(..),
    emptyIndex,
    indexModule,
    referenceAt,
    typeAt,
    self
  ) where

import qualified Data.Map.Strict as M
import Data.List (minimumBy)
import Data.Maybe (mapMaybe, maybeToList)
import Data.Ord (comparing)
import qualified Data.Text as T
import System.FilePath (splitDirectories)
import Text.Parsec.Pos (sourceLine, sourceColumn)

import Core.AST (Identifier)
import Doc.Model (DocModel, docModel, inheritDoc)
import Parser.Types (ParserAnn(..))
import qualified Semantic.AST as SAST
import Semantic.Types
import Utils.Annotations
import Utils.Printer (ShowText(showText))

-- | What a name refers to. A local is resolved while the body is walked, so it
-- carries the position of the name that declares it; everything else is
-- resolved by name, which the server looks up in this module first and in the
-- rest of the project afterwards.
data Target
  = TopLevel Identifier
  | Member Identifier Identifier
  | Local Location
  deriving (Eq, Show)

-- | What a hover shows of a declaration besides the type: where it is
-- declared, the signature of a function or of a member that is called, and the
-- documentation comment.
data About = About
  { aboutPlace :: T.Text
  , aboutSignature :: Maybe T.Text
  , aboutDoc :: Maybe DocModel
  } deriving Show

-- | What one step of the walk produces: the name a declaration introduces, a
-- use of a name, the type of a piece of source, which is what a hover shows,
-- or what a hover shows of the declaration of a name.
data Entry
  = Def Location Target
  | Ref Location Target
  | Ty Location T.Text
  | Described Target (Maybe T.Text) (Maybe DocModel)
  deriving Show

-- | The names a module defines, the names its declarations introduce and the
-- uses it makes of a name, and the type of each name it declares or reads.
data ModuleIndex = ModuleIndex
  {
    indexTopLevel :: M.Map Identifier Location
  , indexMembers :: M.Map (Identifier, Identifier) Location
  , indexDefs :: [(Location, Target)]
  , indexRefs :: [(Location, Target)]
  , indexTypes :: [(Location, T.Text)]
  , indexAbout :: [(Target, About)]
  } deriving Show

emptyIndex :: ModuleIndex
emptyIndex = ModuleIndex M.empty M.empty [] [] [] []

-- | The environment of a body: the locals in scope with the position of the
-- name that declares each one.
type Locals = M.Map Identifier Location

-- | The index of a typed module, given its name.
indexModule :: QualifiedName -> SAST.AnnotatedProgram SemanticAnn -> ModuleIndex
indexModule qname program =
    ModuleIndex
      (M.fromList [ (ident, loc) | (loc, TopLevel ident) <- defs ])
      (M.fromList [ ((owner, ident), loc) | (loc, Member owner ident) <- defs ])
      defs
      [ (loc, target) | Ref loc target <- entries ]
      [ (loc, rendered) | Ty loc rendered <- entries ]
      [ (target, About (place target) sig doc) | Described target sig doc <- entries ]

    where

        entries = concatMap elemRefs program

        -- The module as an import writes it, and the type for a member.
        moduleName = T.intercalate "." (map T.pack (splitDirectories qname))
        place (Member owner _) = moduleName <> "::" <> T.pack owner
        place _ = moduleName
        defs = [ (loc, target) | Def loc target <- entries ]

----------------------------------------
-- Names

-- | The position of a name.
identLoc :: SAST.Ident SemanticAnn -> Location
identLoc = getLocation . SAST.identAnnotation

-- | The use that a name written in the source makes, by its tag. The name a
-- declaration introduces is a definition, which its declaration records.
identRef :: SAST.Ident SemanticAnn -> [Entry]
identRef ident@(SAST.Ident name (SemanticAnn (ISem tag) _)) =
    case tag of
        TopLevelRef -> [Ref (identLoc ident) (TopLevel name)]
        MemberRef owner -> [Ref (identLoc ident) (Member owner name)]
        Binder -> []
identRef _ = []

-- | The name of a top-level declaration.
topLevelDef :: SAST.Ident SemanticAnn -> Entry
topLevelDef ident = Def (identLoc ident) (TopLevel (SAST.identName ident))

-- | The name of a member of a type.
memberDef :: Identifier -> SAST.Ident SemanticAnn -> Entry
memberDef owner ident = Def (identLoc ident) (Member owner (SAST.identName ident))

-- | The name of a local, with the type it is declared with.
localDef :: SAST.Ident SemanticAnn -> SAST.TerminaType SemanticAnn -> [Entry]
localDef ident ty =
    [Def (identLoc ident) (Local (identLoc ident)), typed ident ty]

-- | The type of a declared name, which a hover over it shows.
typed :: SAST.Ident SemanticAnn -> SAST.TerminaType SemanticAnn -> Entry
typed ident ty = Ty (identLoc ident) (showText ty)

-- | The documentation comment of a declaration. A comment whose tags are
-- wrong was rejected when the module was parsed.
docOf :: SemanticAnn -> Maybe DocModel
docOf ann = parsedDoc (sourceOf ann) >>= either (const Nothing) Just . docModel

-- | The signature of a function or of a member, as the source writes it: the
-- keyword, the name, the receiver, if it has one, the parameters and the type
-- of the result.
signature :: T.Text -> SAST.Ident SemanticAnn -> Maybe T.Text
    -> [SAST.Parameter SemanticAnn] -> Maybe (SAST.ResolvedType SemanticAnn) -> T.Text
signature keyword ident receiver params rty =
    keyword <> " " <> T.pack (SAST.identName ident)
        <> "(" <> T.intercalate ", " (maybeToList receiver ++ map param params) <> ")"
        <> maybe "" ((" -> " <>) . showText . SAST.terminaType) rty

    where

        param (SAST.Parameter pident ty _) =
            T.pack (SAST.identName pident) <> " : " <> showText (SAST.terminaType ty)

-- | What a hover shows of a member that is called: its signature and its
-- comment.
described :: Identifier -> SAST.Ident SemanticAnn -> T.Text -> Maybe DocModel -> Entry
described owner ident sig doc = Described (Member owner (SAST.identName ident)) (Just sig) doc

-- | The receiver of a member with an access kind.
self :: SAST.AccessKind -> Maybe T.Text
self ak = Just ("&" <> showText ak <> "self")

----------------------------------------
-- Declarations

elemRefs :: SAST.AnnASTElement SemanticAnn -> [Entry]
elemRefs (SAST.Function ident params rty body mods ann) =
    topLevelDef ident
        : Described (TopLevel (SAST.identName ident)) (Just (signature "function" ident Nothing params rty)) (docOf ann)
        : paramsRefs params ++ maybe [] resolvedRefs rty
        ++ modifiersRefs mods ++ blockRefs (paramsEnv params) body
elemRefs (SAST.ExternFunction ident params rty _ mods ann) =
    topLevelDef ident
        : Described (TopLevel (SAST.identName ident)) (Just (signature "extern function" ident Nothing params rty)) (docOf ann)
        : paramsRefs params ++ maybe [] resolvedRefs rty
        ++ modifiersRefs mods
elemRefs (SAST.GlobalDeclaration glb) = globalRefs glb
elemRefs (SAST.TypeDefinition tydef ann) =
    Described (TopLevel (SAST.identName (typeDefIdent tydef))) (Just (showText tydef)) (docOf ann)
        : typeDefRefs ann tydef

    where

        typeDefIdent (SAST.Struct ident _ _) = ident
        typeDefIdent (SAST.Enum ident _ _) = ident
        typeDefIdent (SAST.Class _ ident _ _ _) = ident
        typeDefIdent (SAST.Interface _ ident _ _ _) = ident

globalRefs :: SAST.Global SemanticAnn -> [Entry]
globalRefs (SAST.Task ident ty me mods ann) = globalParts ident ty me mods ann
globalRefs (SAST.Resource ident ty me mods ann) = globalParts ident ty me mods ann
globalRefs (SAST.Channel ident ty me mods ann) = globalParts ident ty me mods ann
globalRefs (SAST.Emitter ident ty me mods ann) = globalParts ident ty me mods ann
globalRefs (SAST.Handler ident ty me mods ann) = globalParts ident ty me mods ann
globalRefs (SAST.Test ident ty me mods ann) = globalParts ident ty me mods ann
globalRefs (SAST.Const ident ty e mods ann) = globalParts ident ty (Just e) mods ann
globalRefs (SAST.ConstExpr ident ty e mods ann) = globalParts ident ty (Just e) mods ann

-- | The name, the type, the initializer, the modifiers and the comment of a
-- global.
globalParts :: SAST.Ident SemanticAnn -> SAST.ResolvedType SemanticAnn
    -> Maybe (SAST.Expression SemanticAnn) -> [SAST.Modifier SemanticAnn] -> SemanticAnn -> [Entry]
globalParts ident ty me mods ann =
    topLevelDef ident : typed ident (SAST.terminaType ty)
        : Described (TopLevel (SAST.identName ident)) Nothing (docOf ann)
        : resolvedRefs ty
        ++ maybe [] (exprRefs M.empty) me ++ modifiersRefs mods

typeDefRefs :: SemanticAnn -> SAST.TypeDef SemanticAnn -> [Entry]
typeDefRefs _ (SAST.Struct ident fields mods) =
    topLevelDef ident : concatMap (fieldDefRefs (SAST.identName ident)) fields
        ++ modifiersRefs mods
typeDefRefs _ (SAST.Enum ident variants mods) =
    topLevelDef ident : concatMap variantDefRefs variants ++ modifiersRefs mods

    where

        variantDefRefs (SAST.EnumVariant vident tys vann) =
            memberDef (SAST.identName ident) vident
                : Described (Member (SAST.identName ident) (SAST.identName vident)) Nothing (docOf vann)
                : concatMap resolvedRefs tys
typeDefRefs ann (SAST.Class _ ident members provides mods) =
    topLevelDef ident : concatMap identRef provides
        ++ concatMap (classMemberRefs (SAST.identName ident) ann) members
        ++ modifiersRefs mods
typeDefRefs _ (SAST.Interface _ ident extends members mods) =
    topLevelDef ident : concatMap identRef extends
        ++ concatMap interfaceMemberRefs members ++ modifiersRefs mods

    where

        interfaceMemberRefs (SAST.InterfaceProcedure ak pident params pmods pann) =
            memberDef (SAST.identName ident) pident
                : described (SAST.identName ident) pident (signature "procedure" pident (self ak) params Nothing) (docOf pann)
                : paramsRefs params
                ++ modifiersRefs pmods

-- | A field, with its type and its comment for the hover. The type of a port
-- also names the action that it triggers.
fieldDefRefs :: Identifier -> SAST.FieldDefinition SemanticAnn -> [Entry]
fieldDefRefs owner (SAST.FieldDefinition ident ty ann) =
    memberDef owner ident : typed ident (SAST.terminaType ty)
        : Described (Member owner (SAST.identName ident)) Nothing (docOf ann)
        : resolvedRefs ty

-- | A member of a class, with what a hover shows of it. A procedure of a
-- resource class takes from the procedure of its interface what its own
-- comment does not write, given the annotation of the class.
classMemberRefs :: Identifier -> SemanticAnn -> SAST.ClassMember SemanticAnn -> [Entry]
classMemberRefs owner _ (SAST.ClassField field) = fieldDefRefs owner field
classMemberRefs owner _ (SAST.ClassMethod ak ident params rty body ann) =
    memberDef owner ident
        : described owner ident (signature "method" ident (self ak) params rty) (docOf ann)
        : paramsRefs params ++ maybe [] resolvedRefs rty
        ++ blockRefs (memberEnv ann params) body
classMemberRefs owner clsAnn (SAST.ClassProcedure ak ident params body ann) =
    memberDef owner ident
        : described owner ident (signature "procedure" ident (self ak) params Nothing) doc
        : paramsRefs params
        ++ blockRefs (memberEnv ann params) body

    where

        doc = case providedProcedure clsAnn (SAST.identName ident) of
            Just (ifaceAnn, ifaceParams) -> inheritDoc (names params) (names ifaceParams) (docOf ann) (docOf ifaceAnn)
            Nothing -> docOf ann
        names ps = [ SAST.identName pident | SAST.Parameter pident _ _ <- ps ]
classMemberRefs owner _ (SAST.ClassViewer ident params rty body ann) =
    memberDef owner ident
        : described owner ident (signature "viewer" ident (Just "&self") params rty) (docOf ann)
        : paramsRefs params ++ maybe [] resolvedRefs rty
        ++ blockRefs (memberEnv ann params) body
classMemberRefs owner _ (SAST.ClassAction ak ident mparam body ann) =
    memberDef owner ident
        : described owner ident (signature "action" ident (self ak) params Nothing) (docOf ann)
        : paramsRefs params
        ++ blockRefs (memberEnv ann params) body

    where

        params = maybeToList mparam
classMemberRefs owner _ (SAST.ClassCase ak ident params body ann) =
    memberDef owner ident
        : described owner ident (signature "case" ident (self ak) params Nothing) (docOf ann)
        : paramsRefs params
        ++ blockRefs (memberEnv ann params) body

-- | The name of each parameter, with its type for the hover, and the uses in
-- its type.
paramsRefs :: [SAST.Parameter SemanticAnn] -> [Entry]
paramsRefs = concatMap paramRefs

    where

        paramRefs (SAST.Parameter ident ty _) =
            localDef ident (SAST.terminaType ty) ++ resolvedRefs ty

-- | The uses in the expressions of the modifiers, such as a priority given by
-- a constant.
modifiersRefs :: [SAST.Modifier SemanticAnn] -> [Entry]
modifiersRefs mods = concat [ exprRefs M.empty e | SAST.Modifier _ (Just e) <- mods ]

----------------------------------------
-- Types

-- | The names written in a type and the uses in the sizes of the type it
-- denotes, which are constant expressions.
resolvedRefs :: SAST.ResolvedType SemanticAnn -> [Entry]
resolvedRefs (SAST.ResolvedType ty idents) = concatMap identRef idents ++ sizesRefs ty

sizesRefs :: SAST.TerminaType SemanticAnn -> [Entry]
sizesRefs ty =
    case ty of
        SAST.TArray inner size -> sizesRefs inner ++ sized size
        SAST.TOption inner -> sizesRefs inner
        SAST.TResult okTy errTy -> sizesRefs okTy ++ sizesRefs errTy
        SAST.TStatus inner -> sizesRefs inner
        SAST.TMsgQueue inner size -> sizesRefs inner ++ sized size
        SAST.TPool inner size -> sizesRefs inner ++ sized size
        SAST.TAtomic inner -> sizesRefs inner
        SAST.TAtomicArray inner size -> sizesRefs inner ++ sized size
        SAST.TDeque inner size -> sizesRefs inner ++ sized size
        SAST.TAllocator inner -> sizesRefs inner
        SAST.TAtomicAccess inner -> sizesRefs inner
        SAST.TAtomicArrayAccess inner size -> sizesRefs inner ++ sized size
        SAST.TDequeAccess inner -> sizesRefs inner
        SAST.TTestEmitter inner -> sizesRefs inner
        SAST.TTestChannel inner size -> sizesRefs inner ++ sized size
        SAST.TTestPool inner size -> sizesRefs inner ++ sized size
        SAST.TTestEmitterAccess inner -> sizesRefs inner
        SAST.TTestChannelAccess inner -> sizesRefs inner
        SAST.TReference _ inner -> sizesRefs inner
        SAST.TBoxSubtype inner -> sizesRefs inner
        SAST.TConstSubtype inner -> sizesRefs inner
        SAST.TFixedLocation inner -> sizesRefs inner
        SAST.TAccessPort inner -> sizesRefs inner
        SAST.TSinkPort inner _ -> sizesRefs inner
        SAST.TInPort inner _ -> sizesRefs inner
        SAST.TOutPort inner -> sizesRefs inner
        _ -> []

    where

        sized = exprRefs M.empty

----------------------------------------
-- Bodies

-- | The parameters of a body, which are in scope from its first statement.
paramsEnv :: [SAST.Parameter SemanticAnn] -> Locals
paramsEnv params =
    M.fromList
      [ (SAST.identName ident, identLoc ident)
      | SAST.Parameter ident _ _ <- params ]

-- | The environment of a member of a class, which is its parameters plus self.
-- The declaration of self is the signature of the member: the AST keeps the
-- access kind of the member and no position for the word, and the signature is
-- where a reader of self looks anyway.
memberEnv :: SemanticAnn -> [SAST.Parameter SemanticAnn] -> Locals
memberEnv ann params = M.insert "self" (getLocation ann) (paramsEnv params)

-- | The uses a block makes, with the locals its statements declare added to the
-- environment as the walk goes forward, so a name resolves to the declaration
-- above it and not to the one of another branch.
blockRefs :: Locals -> SAST.Block SemanticAnn -> [Entry]
blockRefs locals = snd . foldl step (locals, []) . SAST.blockBody

    where

        step (env, acc) stmt =
            let (env', refs) = stmtRefs env stmt in (env', acc ++ refs)

stmtRefs :: Locals -> SAST.Statement SemanticAnn -> (Locals, [Entry])
stmtRefs locals (SAST.DeclarationStmt ident _ ty minit _) =
    (M.insert (SAST.identName ident) (identLoc ident) locals,
        localDef ident (SAST.terminaType ty) ++ resolvedRefs ty
            ++ maybe [] (exprRefs locals) minit)
stmtRefs locals (SAST.AssignmentStmt obj e _) =
    (locals, objRefs locals obj ++ exprRefs locals e)
stmtRefs locals (SAST.IfElseStmt condIf elseIfs melse _) =
    (locals, ifRefs ++ elseIfRefs ++ elseRefs)

    where

        ifRefs = exprRefs locals (SAST.condIfCond condIf)
            ++ blockRefs locals (SAST.condIfBody condIf)
        elseIfRefs = concat
            [ exprRefs locals (SAST.condElseIfCond c)
                ++ blockRefs locals (SAST.condElseIfBody c)
            | c <- elseIfs ]
        elseRefs = maybe [] (blockRefs locals . SAST.condElseBody) melse
stmtRefs locals (SAST.ForLoopStmt ident ty from to mbreak body _) =
    (locals, localDef ident (SAST.terminaType ty) ++ resolvedRefs ty
        ++ exprRefs locals from ++ exprRefs locals to
        ++ maybe [] (exprRefs iterator) mbreak
        ++ blockRefs iterator body)

    where

        iterator = M.insert (SAST.identName ident) (identLoc ident) locals
stmtRefs locals (SAST.MatchStmt e cases mdefault _) =
    (locals, exprRefs locals e ++ concatMap caseRefs cases
        ++ maybe [] defaultRefs mdefault)

    where

        -- | A case names a variant and binds its values, each one declared
        -- where the case writes it, with the type the checker gave it.
        caseRefs c =
            identRef (SAST.matchIdentifier c)
                ++ concat (zipWith localDef (SAST.matchBVars c) (boundTypes c))
                ++ blockRefs (bound c) (SAST.matchBody c)

        boundTypes c = concat (getMatchCaseTypes (getSemanticAnn (SAST.matchAnnotation c)))

        bound c =
            foldr
              (\ident env -> M.insert (SAST.identName ident) (identLoc ident) env)
              locals
              (SAST.matchBVars c)

        defaultRefs (SAST.DefaultCase body _) = blockRefs locals body
stmtRefs locals (SAST.SingleExpStmt e _) = (locals, exprRefs locals e)
stmtRefs locals (SAST.DiscardStmt e _) = (locals, exprRefs locals e)
stmtRefs locals (SAST.ReturnStmt me _) = (locals, maybe [] (exprRefs locals) me)
stmtRefs locals (SAST.ContinueStmt e _) = (locals, exprRefs locals e)
stmtRefs locals (SAST.RebootStmt _) = (locals, [])

exprRefs :: Locals -> SAST.Expression SemanticAnn -> [Entry]
exprRefs locals (SAST.AccessObject obj) = objRefs locals obj
exprRefs _ (SAST.Literal lit _) = litRefs lit
exprRefs _ (SAST.ConstExprName ident ann) =
    Ref (getLocation ann) (TopLevel ident) : exprTypeOf ann
exprRefs locals (SAST.BinOp _ lhs rhs _) = exprRefs locals lhs ++ exprRefs locals rhs
exprRefs locals (SAST.ReferenceExpression _ obj _) = objRefs locals obj
exprRefs locals (SAST.Casting e ty _) = resolvedRefs ty ++ exprRefs locals e
exprRefs locals (SAST.FunctionCall ident args _) =
    identRef ident ++ concatMap (exprRefs locals) args
exprRefs locals (SAST.MemberFunctionCall obj ident args _) =
    identRef ident ++ objRefs locals obj ++ concatMap (exprRefs locals) args
exprRefs locals (SAST.DerefMemberFunctionCall obj ident args _) =
    identRef ident ++ objRefs locals obj ++ concatMap (exprRefs locals) args
exprRefs locals (SAST.ArrayInitializer e size _) =
    exprRefs locals e ++ exprRefs locals size
exprRefs locals (SAST.ArrayExprListInitializer es _) = concatMap (exprRefs locals) es
exprRefs locals (SAST.StructInitializer assignments mty _) =
    maybe [] resolvedRefs mty ++ concatMap (fieldRefs locals) assignments
exprRefs locals (SAST.EnumVariantInitializer enum variant args _) =
    identRef enum ++ identRef variant ++ concatMap (exprRefs locals) args
exprRefs locals (SAST.MonadicVariantInitializer variant _) = variantRefs locals variant
exprRefs _ (SAST.StringInitializer _ _) = []
exprRefs locals (SAST.IsEnumVariantExpression value enum variant _) =
    exprRefs locals value ++ identRef enum ++ identRef variant
exprRefs locals (SAST.IsMonadicVariantExpression value _ _) = exprRefs locals value
exprRefs locals (SAST.ArraySliceExpression _ obj from to _) =
    objRefs locals obj ++ exprRefs locals from ++ exprRefs locals to

-- | The type written after an integer or a floating-point literal.
litRefs :: SAST.Lit SemanticAnn -> [Entry]
litRefs (SAST.I _ (Just ty)) = resolvedRefs ty
litRefs (SAST.F _ (Just ty)) = resolvedRefs ty
litRefs _ = []

-- | The field that an assignment names, or the port and the global that a
-- connection names, and the uses in the value.
fieldRefs :: Locals -> SAST.FieldAssignment SemanticAnn -> [Entry]
fieldRefs locals (SAST.FieldValueAssignment ident e _) = identRef ident ++ exprRefs locals e
fieldRefs locals (SAST.FieldAddressAssignment ident e _) = identRef ident ++ exprRefs locals e
fieldRefs _ (SAST.FieldPortConnection _ port glb _) = identRef port ++ identRef glb

variantRefs :: Locals -> SAST.MonadicVariant SemanticAnn -> [Entry]
variantRefs locals (SAST.Some e) = exprRefs locals e
variantRefs locals (SAST.Ok e) = exprRefs locals e
variantRefs locals (SAST.Error e) = exprRefs locals e
variantRefs locals (SAST.Failure e) = exprRefs locals e
variantRefs _ SAST.None = []
variantRefs _ SAST.Success = []

objRefs :: Locals -> SAST.Object SemanticAnn -> [Entry]
objRefs locals (SAST.Name ident ann) =
    case M.lookup ident locals of
        Just declared -> Ref (getLocation ann) (Local declared) : typeOf (getLocation ann) ann
        Nothing -> Ref (getLocation ann) (TopLevel ident) : typeOf (getLocation ann) ann
objRefs locals (SAST.ArrayIndexExpression obj idx _) =
    objRefs locals obj ++ exprRefs locals idx
objRefs locals (SAST.MemberAccess obj ident ann) =
    identRef ident ++ typeOf (identLoc ident) ann ++ objRefs locals obj
objRefs locals (SAST.Dereference obj _) = objRefs locals obj
objRefs locals (SAST.DereferenceMemberAccess obj ident ann) =
    identRef ident ++ typeOf (identLoc ident) ann ++ objRefs locals obj
objRefs locals (SAST.Unbox obj _) = objRefs locals obj

-- | The type the checker gave an object, rendered the way the language writes
-- it, at the name that the hover rests on.
typeOf :: Location -> SemanticAnn -> [Entry]
typeOf loc ann =
    case getObjectSAnns ann of
        Just (_, ty) -> [Ty loc (showText ty)]
        Nothing -> []

-- | The type the checker gave an expression that is not an object.
exprTypeOf :: SemanticAnn -> [Entry]
exprTypeOf ann =
    case getResultingType (getSemanticAnn ann) of
        Just ty -> [Ty (getLocation ann) (showText ty)]
        Nothing -> []

----------------------------------------
-- Lookups

-- | What the name at a position refers to, whether it is used or declared
-- there, which is the entry with the smallest span that covers it.
referenceAt :: ModuleIndex -> (Int, Int) -> Maybe Target
referenceAt index = smallestAt (indexDefs index ++ indexRefs index)

-- | The type of the name at a position.
typeAt :: ModuleIndex -> (Int, Int) -> Maybe T.Text
typeAt index = smallestAt (indexTypes index)

-- | The value of the entry with the smallest span that covers a position.
smallestAt :: [(Location, a)] -> (Int, Int) -> Maybe a
smallestAt entries position =
    case mapMaybe covering entries of
        [] -> Nothing
        candidates -> Just (snd (minimumBy (comparing fst) candidates))

    where

        covering (loc, value) =
            case spanOf loc of
                Just (start, end, size) | start <= position && position <= end ->
                    Just (size, value)
                _ -> Nothing

        spanOf (Position _ start end) =
            let from = (sourceLine start, sourceColumn start)
                to = (sourceLine end, sourceColumn end)
            in Just (from, to, (fst to - fst from, snd to - snd from))
        spanOf _ = Nothing
