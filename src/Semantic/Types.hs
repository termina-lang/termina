{-# LANGUAGE DeriveFunctor #-}
-- | Semantic interpretation of types

module Semantic.Types where

import Semantic.AST
import Core.Utils
import Utils.Annotations
import Parser.Types (ParserAnn(..), undocumented)
import Data.Maybe
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Utils.Printer (ShowText(..))

-- | Semantic information of a field
data FieldSeman a
  = SimpleField
  | AccessPortField (M.Map Identifier (InterfaceMember a))
  deriving (Show, Functor)

-- | Semantic information of a type definition
data TypeDefSeman a
  = SimpleTypeDef
  -- | A resource class, with the declarations of the interfaces it provides
  -- and of the ones they extend, each one once
  | ResourceClassTypeDef [GlobalDecl a]
  deriving (Show, Functor)

-- | Semantic information of an expression
data ExprSeman a
  = SimpleType (TerminaType a)
  | ObjectType AccessKind (TerminaType a)
  | AccessPortObjType AccessKind (TerminaType a)
  | AppType [Parameter a] (TerminaType a)
  deriving (Show, Functor)

-- | Semantic information of a statement, of a case of a match statement and of
-- a port connection
data StmtSeman a
  = SimpleStmt
    -- | Call to an extern noreturn function
    | NoReturnCallStmt
    -- | Case of a match statement, with the types of the values that it binds
    | MatchCaseStmt [TerminaType a]
    | PortConnection (ConnectionSeman a)
  deriving (Show, Functor)

data ProcedureSeman a = ProcedureSeman Identifier [Parameter a] [Modifier a]
  deriving (Show, Functor)

data FunctionSeman a = FunctionSeman [Parameter a] (TerminaType a) ReturnMode
  deriving (Show, Functor)

data ConnectionSeman a =
    -- | Access port connection
  APConn
    -- | Type of the interface of the port
    (TerminaType a)
    -- | Type of the connected resource
    (TerminaType a)
    -- | List of procedures that can be called on the connected resource
    [ProcedureSeman a]
  | APAtomicConn
    -- | Type of the connected atomic
    (TerminaType a)
  | APAtomicArrayConn
    -- | Type of the connected atomic array
    (TerminaType a)
    -- | Size of the port to which the atomic array is connected
    (Expression a)
    -- | Size of the connected atomic array
    (Expression a)
  | APPoolConn
    -- | Type of the blocks of the connected pool
    (TerminaType a)
  | APTestPoolConn
    -- | Type of the blocks of the connected pool of a unit test
    (TerminaType a)
  | APDequeConn
    -- | Type of the boxes of the connected deque
    (TerminaType a)
  -- | Sink port connection
  | SPConn
    -- | Type of the connected event emitter
    (TerminaType a)
    -- | Name of the action that will be triggered when the event emitter emits an event 
    Identifier 
  -- | In port connection
  | InPConn
    -- | Type of the connected channel
    (TerminaType a)
    -- | Name of the action that will be triggered when the channel receives a message
    Identifier
  | OutPConn
    -- | Type of the connected channel
    (TerminaType a)
  deriving (Show, Functor)

-- | What an identifier written in the source is: the one that a declaration
-- introduces, or a reference to something declared.
data IdentSeman
  -- | The identifier that a declaration introduces
  = Binder
  -- | A reference to a top-level element: a type, a function, a global or a
  -- constant
  | TopLevelRef
  -- | A reference to a member of a type: a variant of an enum, a field or a
  -- procedure, with the name of the type that declares it
  | MemberRef Identifier
  deriving Show

-- | Semantic information of an element, by the kind of element it annotates
data SemanticElems a
  =
  -- | Expressions
  ESem (ExprSeman a)
  -- | Fields
  | FSem (FieldSeman a)
  -- | Statements, cases of a match statement and port connections
  | SSem (StmtSeman a)
  -- | Global objects, with their type
  | GSem (TerminaType a)
  -- | Type definitions
  | TSem (TypeDefSeman a)
  -- | Variants of an enum
  | VSem
  -- | Functions
  | FnSem (FunctionSeman a)
  -- | Identifiers written in the source
  | ISem IdentSeman
  deriving Show

-- | Semantic annotations: what the type checker knows of an element, and the
-- annotation of the parser, with its location and its documentation comment.
data SemanticAnn =
  SemanticAnn (SemanticElems SemanticAnn) ParserAnn
  deriving Show

instance Located SemanticAnn where
  getLocation (SemanticAnn _ src) = getLocation src
  updateLocation (SemanticAnn ann src) loc = SemanticAnn ann (updateLocation src loc)

----------------------------------------

-- | A declaration of the program as the global environment keeps it: as in the
-- AST, without the bodies of its functions and of the members of its classes,
-- and with its annotation, which holds its location and its documentation
-- comment.
type GlobalDecl a = AnnASTElement' ResolvedType Expression EmptyBlock a

-- | The declaration that the global environment keeps of an element of the
-- typed AST.
globalDecl :: AnnASTElement a -> GlobalDecl a
globalDecl (Function ident ps ty _ mods ann) = Function ident ps ty EmptyBlock mods ann
globalDecl (ExternFunction ident ps ty mode mods ann) = ExternFunction ident ps ty mode mods ann
globalDecl (GlobalDeclaration glb) = GlobalDeclaration glb
globalDecl (TypeDefinition tydef ann) = TypeDefinition (semanTypeDef tydef) ann

-- | The name that a declaration takes in the global environment.
globalDeclName :: AnnASTElement' ty expr blk a -> Identifier
globalDeclName (Function ident _ _ _ _ _) = identName ident
globalDeclName (ExternFunction ident _ _ _ _ _) = identName ident
globalDeclName (GlobalDeclaration glb) = getGlobalIdentifier glb
globalDeclName (TypeDefinition tydef _) = getTypeIdentifier tydef

-- | The type of a global object of the environment, which is a task, a
-- handler, a resource, a channel, an emitter or a test; nothing for a
-- constant, a function or a type.
globalObjectType :: GlobalDecl a -> Maybe (TerminaType a)
globalObjectType (GlobalDeclaration glb) = case glb of
  Const {} -> Nothing
  ConstExpr {} -> Nothing
  _ -> Just (terminaType (getGlobalType glb))
globalObjectType _ = Nothing

-- | The signature of a function of the environment, which its annotation
-- holds; nothing for any other declaration.
globalFunctionSeman :: GlobalDecl SemanticAnn -> Maybe (FunctionSeman SemanticAnn)
globalFunctionSeman (Function _ _ _ _ _ (SemanticAnn (FnSem fs) _)) = Just fs
globalFunctionSeman (ExternFunction _ _ _ _ _ (SemanticAnn (FnSem fs) _)) = Just fs
globalFunctionSeman _ = Nothing

-- Simple TypeDef
-- It only has type information.
-- Aux constant type type-constructor
data EmptyBlock a = EmptyBlock
  deriving (Show, Functor)
type SemanTypeDef a = TypeDef' ResolvedType Expression EmptyBlock a

-- | A type definition without the bodies of the members of its classes.
semanTypeDef :: TypeDef a -> SemanTypeDef a
semanTypeDef (Struct i f m) = Struct i f m
semanTypeDef (Enum i e m) = Enum i e m
semanTypeDef (Class kind i cls ps m) = Class kind i (map kClassMember cls) ps m
semanTypeDef (Interface kind i extends cls m) = Interface kind i extends cls m

-- Forgetfull Class member map
kClassMember :: ClassMember' ty blk a -> ClassMember' ty EmptyBlock a
kClassMember (ClassField fld) = ClassField fld
kClassMember (ClassMethod ak idx ps mty _blk ann) =
  ClassMethod ak idx ps mty EmptyBlock ann
kClassMember (ClassProcedure ak idx ps _blk ann) =
  ClassProcedure ak idx ps EmptyBlock ann
kClassMember (ClassViewer idx ps mty _blk ann) =
  ClassViewer idx ps mty EmptyBlock ann
kClassMember (ClassAction ak idx ps _blk ann) =
  ClassAction ak idx ps EmptyBlock ann
kClassMember (ClassCase ak idx ps _blk ann) =
  ClassCase ak idx ps EmptyBlock ann

----------------------------------------
-- Subtyping.
-- This fuction says what types can be casted into others.
casteableTys :: TerminaType a -> TerminaType a -> Bool
casteableTys source@(TConstSubtype _) target@(TConstSubtype _) = arithTy source && arithTy target
casteableTys _ (TConstSubtype _) = False
casteableTys source target = arithTy source && arithTy target

-- Relation between types
-- we use to define (box A \subseteq A)
subTypes :: TerminaType a -> TerminaType a -> Bool
subTypes (TBoxSubtype a) (TBoxSubtype b) = sameTy a b
subTypes (TBoxSubtype a) b              = sameTy a b
subTypes a (TBoxSubtype b)              = sameTy a b
-- Id \subseteq Subtypes
subTypes a b                           = sameTy a b


getResultingType :: SemanticElems a -> Maybe (TerminaType a)
getResultingType (ESem ty) = 
  Just (
    case ty of {
      SimpleType t -> t; 
      ObjectType _ t -> t; 
      AppType _ t -> t;
      AccessPortObjType _ t -> t;})
getResultingType _        = Nothing

getObjectSAnns :: SemanticAnn -> Maybe (AccessKind, TerminaType SemanticAnn)
getObjectSAnns (SemanticAnn (ESem (ObjectType ak ty)) _) = Just (ak, ty)
getObjectSAnns (SemanticAnn (ESem (AccessPortObjType ak ty)) _) = Just (ak, ty)
getObjectSAnns _                                    = Nothing

getArgumentsType :: SemanticElems a -> Maybe [Parameter a]
getArgumentsType (ESem (AppType ts _)) = Just ts
getArgumentsType _                    = Nothing

getMatchCaseTypes :: SemanticElems a -> Maybe [TerminaType a]
getMatchCaseTypes (SSem (MatchCaseStmt ts)) = Just ts
getMatchCaseTypes _                           = Nothing

isResultFromApp :: SemanticElems a -> Bool
isResultFromApp = isJust . getArgumentsType

-- The semantic annotation of an element is built from the annotation of the
-- parser, which it keeps whole.

buildFieldAnn :: ParserAnn -> SemanticAnn
buildFieldAnn = SemanticAnn (FSem SimpleField)

buildAccessPortFieldAnn :: ParserAnn -> M.Map Identifier (InterfaceMember SemanticAnn) -> SemanticAnn
buildAccessPortFieldAnn src procs = SemanticAnn (FSem (AccessPortField procs)) src

buildExpAnn :: ParserAnn -> TerminaType SemanticAnn -> SemanticAnn
buildExpAnn = flip $ SemanticAnn . ESem . SimpleType

buildExpAnnObj :: ParserAnn -> AccessKind -> TerminaType SemanticAnn -> SemanticAnn
buildExpAnnObj src ak ty = SemanticAnn (ESem (ObjectType ak ty)) src

buildExpAnnAccessPortObj :: ParserAnn -> AccessKind -> TerminaType SemanticAnn -> SemanticAnn
buildExpAnnAccessPortObj src ak pty = SemanticAnn (ESem (AccessPortObjType ak pty)) src

buildExpAnnApp :: ParserAnn -> [Parameter SemanticAnn] -> TerminaType SemanticAnn -> SemanticAnn
buildExpAnnApp src params rty = SemanticAnn (ESem (AppType params rty)) src

-- | Build annotations for global objects (tasks, handlers, resources, channels or emitters)
buildGlobalAnn :: ParserAnn -> TerminaType SemanticAnn -> SemanticAnn
buildGlobalAnn src ty = SemanticAnn (GSem ty) src

buildTypeAnn :: ParserAnn -> SemanticAnn
buildTypeAnn = SemanticAnn (TSem SimpleTypeDef)

-- | An identifier written in the source that refers to a top-level element.
topLevelRefIdent :: Ident ParserAnn -> Ident SemanticAnn
topLevelRefIdent (Ident ident src) = Ident ident (SemanticAnn (ISem TopLevelRef) src)

-- | An identifier that refers to a top-level element, in an element that the
-- transpiler builds by hand.
internalTopLevelRefIdent :: Identifier -> Ident SemanticAnn
internalTopLevelRefIdent ident = topLevelRefIdent (Ident ident (undocumented Internal))

-- | An identifier written in the source that refers to a member of a type,
-- given the name of the type.
memberRefIdent :: Identifier -> Ident ParserAnn -> Ident SemanticAnn
memberRefIdent owner (Ident ident src) = Ident ident (SemanticAnn (ISem (MemberRef owner)) src)

-- | The name of the type that declares the members of an object of a given
-- type. A port of a type of the language takes the name of that type, and an
-- out port, which has none, takes OutPort.
memberOwner :: TerminaType SemanticAnn -> Identifier
memberOwner (TStruct ident) = ident
memberOwner (TEnum ident) = ident
memberOwner (TGlobal _ ident) = ident
memberOwner (TInterface _ ident) = ident
memberOwner (TAccessPort ty) = memberOwner ty
memberOwner (TAllocator _) = "Allocator"
memberOwner (TAtomicAccess _) = "AtomicAccess"
memberOwner (TAtomicArrayAccess _ _) = "AtomicArrayAccess"
memberOwner (TDequeAccess _) = "DequeAccess"
memberOwner (TTestEmitterAccess _) = "TestEmitterAccess"
memberOwner (TTestChannelAccess _) = "TestChannelAccess"
memberOwner (TOutPort _) = "OutPort"
memberOwner ty = T.unpack (showText ty)

-- | An identifier that refers to a member of a type, in an element that the
-- transpiler builds by hand.
internalMemberRefIdent :: Identifier -> Identifier -> Ident SemanticAnn
internalMemberRefIdent owner ident = memberRefIdent owner (Ident ident (undocumented Internal))

-- | The identifier that a declaration introduces.
binderIdent :: Ident ParserAnn -> Ident SemanticAnn
binderIdent (Ident ident src) = Ident ident (SemanticAnn (ISem Binder) src)

-- | The identifier of a declaration that the transpiler builds by hand.
internalBinderIdent :: Identifier -> Ident SemanticAnn
internalBinderIdent ident = binderIdent (Ident ident (undocumented Internal))

-- | A type that the transpiler builds by hand, with no names written.
internalResolvedType :: TerminaType a -> ResolvedType a
internalResolvedType ty = ResolvedType ty []

buildResourceClassAnn :: ParserAnn -> [GlobalDecl SemanticAnn] -> SemanticAnn
buildResourceClassAnn ann ifaces = SemanticAnn (TSem (ResourceClassTypeDef ifaces)) ann

buildEnumVariantAnn :: ParserAnn -> SemanticAnn
buildEnumVariantAnn = SemanticAnn VSem

-- Elements that no source file declares, such as the variants of the enums of
-- the environment and of Option, Status and Result, or the elements that a
-- test builds by hand.

internalVariant :: Identifier -> [TerminaType SemanticAnn] -> EnumVariant SemanticAnn
internalVariant ident params = EnumVariant (internalBinderIdent ident) (map internalResolvedType params) (buildEnumVariantAnn (undocumented Internal))

-- | A type definition with the annotation that the type checker gives it. A
-- resource class built by hand is taken to provide one interface, the first
-- it names, that declares exactly its procedures, without comments.
internalTypeDefinition :: TypeDef SemanticAnn -> AnnASTElement SemanticAnn
internalTypeDefinition tydef@(Class ResourceClass _ members provides _) =
  TypeDefinition tydef (buildResourceClassAnn (undocumented Internal) [ internalInterface (identName iface) | iface <- take 1 provides ])

  where

    internalInterface iface = TypeDefinition (Interface RegularInterface (internalBinderIdent iface) [] procs []) (buildTypeAnn (undocumented Internal))
    procs = [ InterfaceProcedure ak name params [] (buildExpAnn (undocumented Internal) TUnit)
            | ClassProcedure ak name params _ _ <- members ]
internalTypeDefinition tydef = TypeDefinition tydef (buildTypeAnn (undocumented Internal))

internalField :: Identifier -> TerminaType SemanticAnn -> FieldDefinition SemanticAnn
internalField ident ty = FieldDefinition (internalBinderIdent ident) (internalResolvedType ty) (buildFieldAnn (undocumented Internal))

internalAccessPortField :: Identifier -> TerminaType SemanticAnn -> M.Map Identifier (InterfaceMember SemanticAnn) -> FieldDefinition SemanticAnn
internalAccessPortField ident ty procs = FieldDefinition (internalBinderIdent ident) (internalResolvedType ty) (buildAccessPortFieldAnn (undocumented Internal) procs)

-- | The annotation of a procedure of a class, as the type checker gives it.
internalProcedureAnn :: SemanticAnn
internalProcedureAnn = buildExpAnn (undocumented Internal) TUnit

buildStmtAnn :: ParserAnn -> SemanticAnn
buildStmtAnn = SemanticAnn (SSem SimpleStmt)

buildNoReturnCallStmtAnn :: ParserAnn -> SemanticAnn
buildNoReturnCallStmtAnn = SemanticAnn (SSem NoReturnCallStmt)

buildStmtMatchCaseAnn :: ParserAnn -> [TerminaType SemanticAnn] -> SemanticAnn
buildStmtMatchCaseAnn src ts = SemanticAnn (SSem (MatchCaseStmt ts)) src

buildOutPortConnAnn :: ParserAnn -> TerminaType SemanticAnn -> SemanticAnn
buildOutPortConnAnn src ts = SemanticAnn (SSem (PortConnection (OutPConn ts))) src

buildAccessPortConnAnn :: ParserAnn -> TerminaType SemanticAnn -> TerminaType SemanticAnn -> [ProcedureSeman SemanticAnn] -> SemanticAnn
buildAccessPortConnAnn src ifaceTy ts procs = SemanticAnn (SSem (PortConnection (APConn ifaceTy ts procs))) src

buildPoolConnAnn :: ParserAnn -> TerminaType SemanticAnn -> SemanticAnn
buildPoolConnAnn src ts = SemanticAnn (SSem (PortConnection (APPoolConn ts))) src

buildTestPoolConnAnn :: ParserAnn -> TerminaType SemanticAnn -> SemanticAnn
buildTestPoolConnAnn src ts = SemanticAnn (SSem (PortConnection (APTestPoolConn ts))) src

buildDequeConnAnn :: ParserAnn -> TerminaType SemanticAnn -> SemanticAnn
buildDequeConnAnn src ts = SemanticAnn (SSem (PortConnection (APDequeConn ts))) src

buildAtomicConnAnn :: ParserAnn -> TerminaType SemanticAnn -> SemanticAnn
buildAtomicConnAnn src ts = SemanticAnn (SSem (PortConnection (APAtomicConn ts))) src

buildAtomicArrayConnAnn :: ParserAnn
  -> TerminaType SemanticAnn
  -> Expression SemanticAnn
  -> Expression SemanticAnn
  -> SemanticAnn
buildAtomicArrayConnAnn src ts portSize glbSize = SemanticAnn (SSem (PortConnection (APAtomicArrayConn ts portSize glbSize))) src

buildSinkPortConnAnn :: ParserAnn -> TerminaType SemanticAnn -> Identifier -> SemanticAnn
buildSinkPortConnAnn src ts action = SemanticAnn (SSem (PortConnection (SPConn ts action))) src

buildInPortConnAnn :: ParserAnn -> TerminaType SemanticAnn -> Identifier -> SemanticAnn
buildInPortConnAnn src ts action = SemanticAnn (SSem (PortConnection (InPConn ts action))) src

getSemanticAnn :: SemanticAnn -> SemanticElems SemanticAnn
getSemanticAnn (SemanticAnn ann _src) = ann

-- | The annotation of the parser that a semantic annotation keeps.
sourceOf :: SemanticAnn -> ParserAnn
sourceOf (SemanticAnn _ src) = src

-- | An annotation with the documentation comment of another one: the one of
-- a call with the comment of the statement that makes it.
withDocOf :: SemanticAnn -> SemanticAnn -> SemanticAnn
withDocOf from (SemanticAnn elems src) = SemanticAnn elems src { parsedDoc = parsedDoc (sourceOf from) }

forgetSemAnn :: SemanticAnn -> Location
forgetSemAnn = getLocation

getTypeSemAnn :: SemanticAnn -> Maybe (TerminaType SemanticAnn)
getTypeSemAnn  = getResultingType . getSemanticAnn

unboxExpType :: ExprSeman SemanticAnn -> ExprSeman SemanticAnn
unboxExpType (SimpleType (TBoxSubtype ty)) = SimpleType ty
unboxExpType (ObjectType ak (TBoxSubtype ty)) = ObjectType ak ty
unboxExpType (AppType ts (TBoxSubtype ty)) = AppType ts ty
unboxExpType _ = error "impossible 888+1"

unboxTypeAnn :: SemanticAnn -> SemanticAnn
unboxTypeAnn (SemanticAnn (ESem en) p) = SemanticAnn (ESem (unboxExpType en)) p
unboxTypeAnn _                    = error "impossible 888"

getConnectionAnn :: SemanticAnn -> ConnectionSeman SemanticAnn
getConnectionAnn (SemanticAnn (SSem (PortConnection connAnn)) _) = connAnn
getConnectionAnn _ = error "Invalid annotation"

-- | The procedure of an interface that a resource class provides, with its
-- parameters, given the annotation of the class.
providedProcedure :: SemanticAnn -> Identifier -> Maybe (SemanticAnn, [Parameter SemanticAnn])
providedProcedure (SemanticAnn (TSem (ResourceClassTypeDef ifaces)) _) procedure =
  listToMaybe
    [ (ifaceAnn, ifaceParams)
    | TypeDefinition (Interface _ _ _ procs _) _ <- ifaces
    , InterfaceProcedure _ (Ident name _) ifaceParams _ ifaceAnn <- procs, name == procedure ]
providedProcedure _ _ = Nothing
