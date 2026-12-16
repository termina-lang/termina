{-# LANGUAGE LambdaCase    #-}

-- | Semantic Monad.
-- Here lives the monad we use to handle semantic pass effects.
-- It should be something like Exceptions + State

module Semantic.Monad where

import Data.Map as M

-- AST Info
import Utils.Annotations
import Core.AST as CAST
import Semantic.AST

import Semantic.Errors
import Semantic.Reserved
import Semantic.Types
import Semantic.Environment
import Parser.Types (undocumented)
import Core.Utils

-- Monads
import Control.Monad
import Control.Monad.Except
import qualified Control.Monad.State.Strict as ST

import Control.Monad.State
import Semantic.Utils
import Core.Tree (rootIdentOf)
import qualified Data.Set as S

type SemanticMonad = ExceptT SemanticErrors (ST.State Environment)

----------------------------------------

----------------------------------------
-- Monadic helpers.

-- | Runs a computation in a local scope: the state is restored afterwards,
-- except for how the member function being typed uses self.
localScope :: SemanticMonad a -> SemanticMonad a
localScope comp = do
  prevst <- get
  res <- comp
  use <- gets selfUse
  put prevst { selfUse = use }
  return res

-- | Takes note of a use of self by the member function being typed.
markSelfUse :: SelfUse -> SemanticMonad ()
markSelfUse use = modify (\st -> st { selfUse = max use (selfUse st) })

-- | Takes note that the member function being typed writes through self.
markSelfWritten :: SemanticMonad ()
markSelfWritten = markSelfUse SelfWritten

-- | Runs a computation and tells how it uses self.
selfUseOf :: SemanticMonad a -> SemanticMonad (a, SelfUse)
selfUseOf comp = do
  modify (\st -> st { selfUse = SelfUnused })
  res <- comp
  use <- gets selfUse
  return (res, use)

-- | Takes note of a write to an object, which is a write through self when the
-- object is part of self.
markWriteOf :: Object SemanticAnn -> SemanticMonad ()
markWriteOf obj = when (rootIdentOf semanticTree obj == "self") markSelfWritten

-- | Execute computations in a temporal state wihtout
-- modifying current state.
withInState :: Environment -> SemanticMonad a -> SemanticMonad a
withInState tempState comp = localScope (put tempState >> comp)

----------------------------------------
-- Some helper functions to bring information from the environment.

-- | The location of a declaration of the global environment.
declLocation :: GlobalDecl SemanticAnn -> Location
declLocation = getLocation . getAnnotation

-- | Get the declaration of a type
getGlobalTypeDef :: Location -> Identifier -> SemanticMonad (GlobalDecl SemanticAnn)
getGlobalTypeDef loc tid  = gets global >>=
  maybe
  -- if there is no varialbe name |tid|
  (throwError $ annotateError loc (ENoTypeFound tid))
  -- if so, return its declaration
  (\case {
      decl@(TypeDefinition {}) -> return decl;
      decl -> throwError $ annotateError loc (EGlobalNotType (tid, declLocation decl))
      }) . M.lookup tid

getFunctionTy :: Location
  -> Identifier
  -> SemanticMonad ([Parameter SemanticAnn], TerminaType SemanticAnn, ReturnMode, Location)
getFunctionTy loc iden =
  catchError (getGlobalEntry loc iden) (\_ -> throwError $ annotateError loc (EFunctionNotFound iden))
  >>= \case
    decl | Just (FunctionSeman args retty mode) <- globalFunctionSeman decl -> do
      let entryLoc = declLocation decl
      case entryLoc of
        Position qualifiedName _ _ -> do
          -- | Check that the type is defined in the current module
          -- | or in a module that is imported.
          visibleMods <- ST.gets visible
          if S.member qualifiedName visibleMods then
            return ()
          else
            throwError $ annotateError loc (EFunctionNotInScope iden qualifiedName)
        _ -> return ()
      
      return (args, retty, mode, entryLoc)
    decl -> throwError $ annotateError loc (EGlobalNotFunction (iden, declLocation decl))

-- | Get the declaration of an enum type from the global environment.
-- This function is only called for a type that we know is an enum type. If
-- there is an error it is an internal error.
getEnumTy :: Location -> Identifier -> SemanticMonad (GlobalDecl SemanticAnn)
getEnumTy loc iden =
  catchError (getGlobalEntry loc iden) (\_ -> throwError $ annotateError Internal EExpectedEnumType) >>=
  (\case {
      decl@(TypeDefinition (Enum {}) _) -> return decl;
      -- | If we are here, it means that the type was not an enum type.
      -- This should never happen.
      _ -> throwError $ annotateError Internal EExpectedEnumType
    })

-- | Insert mutable object (variable) in local scope.
insertLocalMutObj :: Location -> Identifier -> TerminaType SemanticAnn -> SemanticMonad ()
insertLocalMutObj loc ident ty = do
  prev <- whereIsDefined ident
  case prev of
    Nothing -> do
      checkReservedName loc ident
      modify (\s -> s{local = M.insert ident (LocatedElement (Mutable, ty) loc) (local s)})
    Just prevloc -> localAlreadyDefined loc ident prevloc

-- | Insert immutable object (variable) in local scope.
insertLocalImmutObj :: Location -> Identifier -> TerminaType SemanticAnn -> SemanticMonad ()
insertLocalImmutObj loc ident ty = do
  prev <- whereIsDefined ident
  case prev of
    Nothing -> do
      checkReservedName loc ident
      modify (\s -> s{local = M.insert ident (LocatedElement (Immutable, ty) loc) (local s)})
    Just prevloc -> localAlreadyDefined loc ident prevloc

-- | The error of a local whose name is already taken. When the local is in a
-- dependency and the name is declared in the project, the error goes to the
-- declaration of the project, which is the one that can be renamed.
localAlreadyDefined :: Location -> Identifier -> Location -> SemanticMonad ()
localAlreadyDefined loc ident prevloc = do
  deps <- gets dependencyModules
  if fromDependency deps loc && fromProject deps prevloc
    then throwError $ annotateError prevloc $ EGlobalNameUsedByDependency ident loc
    else throwError $ annotateError loc $ ESymbolAlreadyDefined (ident, prevloc)

  where

    fromDependency deps (Position m _ _) = S.member m deps
    fromDependency _ _ = False

    fromProject deps (Position m _ _) = not (S.member m deps)
    fromProject _ _ = False

-- | Reject a name that C keeps for itself.
checkReservedName :: Location -> Identifier -> SemanticMonad ()
checkReservedName loc ident = do
  plt <- gets targetPlatform
  case reservedName plt ident of
    Nothing -> return ()
    Just reservedBy -> throwError $ annotateError loc $ EReservedIdentifier ident reservedBy

-- | Reject the name of a member of a generated struct that C keeps for itself.
checkReservedMemberName :: Location -> Identifier -> SemanticMonad ()
checkReservedMemberName loc ident =
  case reservedMemberName ident of
    Nothing -> return ()
    Just reservedBy -> throwError $ annotateError loc $ EReservedIdentifier ident reservedBy

-- | Reject a top-level name that takes a symbol the platform links.
checkLinkedName :: Location -> Identifier -> SemanticMonad ()
checkLinkedName loc ident = do
  plt <- gets targetPlatform
  case linkedName plt ident of
    Nothing -> return ()
    Just reservedBy -> throwError $ annotateError loc $ EReservedIdentifier ident reservedBy

-- | Reject, outside a test, what only a test may use. The argument names it
-- in the message.
onlyInTest :: Location -> String -> SemanticMonad ()
onlyInTest loc what = do
  isTest <- gets testProgram
  unless isTest $ throwError $ annotateError loc (ETestOnly what)

moveObject :: Location -> Object a -> SemanticMonad ()
moveObject loc obj = 
  let objectHash = getMovedHash obj
  in
    modify (\s -> s{
      moved = M.insert objectHash loc (moved s)
    })
  
-- | Insert the definition of a class while its members are checked, with the
-- annotation of a type definition at its location.
insertGlobalTy :: Location -> SemanTypeDef SemanticAnn -> SemanticMonad ()
insertGlobalTy loc tydef =
  insertGlobal type_name (TypeDefinition tydef (buildTypeAnn (undocumented loc))) (EUsedTypeName type_name)
 where
   type_name = getTypeIdentifier tydef

insertGlobal :: Identifier -> GlobalDecl SemanticAnn -> (Location -> Error) -> SemanticMonad ()
insertGlobal ident decl err =
  glbWhereIsDefined ident >>=
  \case
    { Just l -> throwError (annotateError (declLocation decl) (err l)) ;
      Nothing -> do
        checkReservedName (declLocation decl) ident
        checkLinkedName (declLocation decl) ident
        modify (\s -> s{global = M.insert ident decl (global s)}) ;
    }

insertLocalVariables :: Location -> [(Identifier , TerminaType SemanticAnn)] -> SemanticMonad ()
insertLocalVariables loc = mapM_ (\case
  (ident, ty@(TBoxSubtype _)) -> insertLocalMutObj loc ident ty;
  (ident, ty) -> insertLocalImmutObj loc ident ty)

-- | Get the type of a local (already) defined object. If it is not defined throw an error.
getLocalObjTy :: Location -> Identifier -> SemanticMonad (AccessKind, TerminaType SemanticAnn)
getLocalObjTy loc ident = do
  when (ident == "self") (markSelfUse SelfRead)
  -- | Get local objects map and check if |ident| is a member of that map
  gets local >>=
    (\case {
        Just ob -> return . element $ ob;
        Nothing -> throwError $ annotateError loc (ENotNamedObject ident)
    }) . M.lookup ident

-- | Get the declaration of a global name. If it is not defined throw an error.
getGlobalEntry :: Location -> Identifier -> SemanticMonad (GlobalDecl SemanticAnn)
getGlobalEntry loc ident =
  gets global
  -- | Get local variables map and check if |ident| is a member of that map
  >>= maybe (throwError (annotateError loc (EUnknownGlobal ident))) return . M.lookup ident
  -- ^ if |ident| is not a member throw error |ENotNamedVar| or return its type

getLHSVarTy, getRHSVarTy, getGlobalVarTy ::
  Location
  -> Identifier
  -> SemanticMonad (AccessKind, TerminaType SemanticAnn)
getLHSVarTy loc ident =
  -- | Try first local environment
  catchError (getLocalObjTy loc ident >>= (\(ak, ts) -> return (ak, ts)))
  -- | If it is not defined there, check ro environment
    (\errorLocal ->
      case getError errorLocal of {
        ENotNamedObject _ -> catchError (getGlobalEntry loc ident)
          (\errorGlobal ->
            case getError errorGlobal of {
              EUnknownGlobal _ -> 
                throwError $ annotateError loc (ENotNamedObject ident);
              _  -> throwError errorGlobal;
            }
          ) >>= (\case{
                  GlobalDeclaration (Const {}) -> throwError $ annotateError loc (EConstantIsReadOnly ident);
                  GlobalDeclaration (ConstExpr {}) -> throwError $ annotateError loc (EInvalidAccessToConstExpr ident);
                  GlobalDeclaration _ -> throwError $ annotateError loc (EInvalidAccessToGlobal ident);
                  _ -> throwError $ annotateError loc (ENotNamedObject ident);
                });
          ;
        _  -> throwError errorLocal;
      })
getRHSVarTy loc ident =
  -- | Try first local environment
  catchError
    (getLocalObjTy loc ident >>= (\(ak, ts) -> return (ak, ts)))
  -- | If it is not defined there, check ro environment
    (\errorLocal ->
      case getError errorLocal of {
        ENotNamedObject _ -> catchError (getGlobalEntry loc ident)
          (\errorGlobal ->
            case getError errorGlobal of {
              EUnknownGlobal _ -> throwError $ annotateError loc (ENotNamedObject ident);
              _  -> throwError errorGlobal;
            }
          ) >>= (\case{
                  GlobalDeclaration (Const _ ts _ _ _) -> return (Immutable, terminaType ts);
                  GlobalDeclaration (ConstExpr {}) -> throwError $ annotateError loc (EInvalidAccessToConstExpr ident);
                  GlobalDeclaration _ -> throwError $ annotateError loc (EInvalidAccessToGlobal ident);
                  _ -> throwError $ annotateError loc (ENotNamedObject ident);
                });
          ;
        _  -> throwError errorLocal;
      })
getGlobalVarTy loc ident =
  catchError (getGlobalEntry loc ident)
             (\errorGlobal ->
                case getError errorGlobal of {
                  EUnknownGlobal errvar ->
                    if errvar == ident then
                      throwError $ annotateError loc (ENotNamedObject ident);
                    else
                      throwError errorGlobal;
                   _  -> throwError errorGlobal;
                }
              ) >>= (\case {
                        decl | Just ty@(TGlobal ResourceClass _) <- globalObjectType decl -> return (Mutable, ty);
                        GlobalDeclaration (Const _ ts _ _ _) -> return (Immutable, terminaType ts);
                        GlobalDeclaration (ConstExpr {}) -> throwError $ annotateError loc (EInvalidAccessToConstExpr ident);
                        _ -> throwError $ annotateError loc (EInvalidAccessToGlobal ident);
                      });


glbWhereIsDefined :: Identifier -> SemanticMonad (Maybe Location)
glbWhereIsDefined i = fmap declLocation . M.lookup i <$> gets global

-- | Location where an identifier is already taken, if it is. The declared map
-- covers every name of the top level, the ones of the modules that are still to
-- be typed included, so the global environment adds nothing to this lookup.
whereIsDefined :: Identifier -> SemanticMonad (Maybe Location)
whereIsDefined ident = do
  st <- get
  case M.lookup ident (local st) of
    Nothing -> return $ M.lookup ident (declared st)
    Just ob -> return . Just . location $ ob

sameTyOrError :: Location -> TerminaType SemanticAnn -> TerminaType SemanticAnn -> SemanticMonad ()
sameTyOrError loc expectedTy actualTy =
  unless (sameTy expectedTy actualTy) (throwError $ annotateError loc $ EMismatch expectedTy actualTy)

-- | Checks the type of an expression against the expected one, if any. Where a
-- constant is expected, an expression of the right type that is not a constant
-- one, such as a call, is not a constant expression.
checkExpectedTy :: Location -> Maybe (TerminaType SemanticAnn) -> TerminaType SemanticAnn -> SemanticMonad ()
checkExpectedTy loc (Just (TConstSubtype ty)) actualTy = do
  sameTyOrError loc ty (withoutConst actualTy)
  constSubtypeOrFail loc actualTy
checkExpectedTy loc expectedTy actualTy = mapM_ (flip (sameTyOrError loc) actualTy) expectedTy

unBox :: Object SemanticAnn -> Object SemanticAnn
unBox t = Unbox t (unboxTypeAnn (getAnnotation t))

unBoxExp :: Expression SemanticAnn -> SemanticMonad (Expression SemanticAnn)
unBoxExp (AccessObject obj) =  return $ AccessObject (unBox obj)
unBoxExp _ = throwError $ annotateError Internal EUnboxingExpression

mustBeTy :: TerminaType SemanticAnn -> Expression SemanticAnn -> SemanticMonad (Expression SemanticAnn)
mustBeTy ty expression =
  getExprType expression >>=
  sameTyOrError loc ty
  >> return expression
  where
    loc = getLocation (getAnnotation expression)

getIntConst :: Lit a -> SemanticMonad Integer
getIntConst (I (TInteger i _) _) = return i
getIntConst _ = throwError $ annotateError Internal EExpectedIntConstant

catchMismatch :: 
  -- | Location of the error
  Location
  -- | Function to create the error
  -> (TerminaType SemanticAnn -> Error) 
  -- | Action to execute
  -> SemanticMonad a 
  -- | Action to execute
  -> SemanticMonad a
catchMismatch ann ferror action = catchError action (\err -> case getError err of
  EMismatch _ ty -> throwError $ annotateError ann (ferror ty)
  _ -> throwError err)

-- Helper function failing if a given |TerminaType| is not *simple* |simpleType|.
arrayTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
arrayTyOrFail pann ty = unless (arrayTy ty) (throwError (annotateError pann (EInvalidArrayType ty)))

msgTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
msgTyOrFail pann ty = unless (msgTy ty) (throwError (annotateError pann (EInvalidMessageType ty)))

structFieldTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
structFieldTyOrFail pann ty = unless (fieldTy ty) (throwError (annotateError pann (EInvalidStructFieldType ty)))

enumParamTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
enumParamTyOrFail pann ty = unless (fieldTy ty) (throwError (annotateError pann (EInvalidEnumParameterType ty)))

catchExpectedCopy ::
  -- | Location of the error
  Location
  -- | Function to create the error
  -> (TerminaType SemanticAnn -> Error)
  -- | Action to execute
  -> SemanticMonad a
  -- | Action to execute
  -> SemanticMonad a
catchExpectedCopy ann ferror action = catchError action (\err -> case getError err of
  EExpectedCopyType ty -> throwError $ annotateError ann (ferror ty)
  _ -> throwError err)

catchExpectedNum ::
  -- | Location of the error
  Location
  -- | Function to create the error
  -> (TerminaType SemanticAnn -> Error)
  -- | Action to execute
  -> SemanticMonad a
  -- | Action to execute
  -> SemanticMonad a
catchExpectedNum ann ferror action = catchError action (\err -> case getError err of
  EExpectedNumType ty -> throwError $ annotateError ann (ferror ty)
  _ -> throwError err)

catchExpectedConstSubtype ::
  Location
  -- | Function to create the error
  -> (TerminaType SemanticAnn -> Error)
  -> SemanticMonad a
  -> SemanticMonad a
catchExpectedConstSubtype ann ferror action = catchError action (\err -> case getError err of
  EInvalidConstType ty -> throwError $ annotateError ann (ferror ty)
  _ -> throwError err)

-- Helper function failing if a given |TerminaType| is not *copiable*.
copyTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
copyTyOrFail pann ty = unless (copyTy ty) (throwError (annotateError pann (EExpectedCopyType ty)))

intTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
intTyOrFail pann ty = unless (intTy ty) (throwError (annotateError pann (EExpectedNumType ty)))

floatTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
floatTyOrFail pann ty = unless (floatTy ty) (throwError (annotateError pann (EExpectedNumType ty)))

globalConstTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
globalConstTyOrFail pann ty = unless (globalConstTy ty) (throwError (annotateError pann (EInvalidConstType ty)))

optionTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
optionTyOrFail pann ty = unless (optionTy ty) (throwError (annotateError pann (EInvalidOptionType ty)))

resultTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
resultTyOrFail pann ty = unless (resultTy ty) (throwError (annotateError pann (EInvalidResultType ty)))

statusTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
statusTyOrFail pann ty = unless (statusTy ty) (throwError (annotateError pann (EInvalidStatusType ty)))

refTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
refTyOrFail pann ty = unless (refTy ty) (throwError (annotateError pann (EInvalidReferenceType ty)))

boxTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
boxTyOrFail pann ty = unless (boxTy ty) (throwError (annotateError pann (EInvalidBoxType ty)))

locTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
locTyOrFail pann ty = unless (locTy ty) (throwError (annotateError pann (EInvalidFixedLocationType ty)))

declTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
declTyOrFail pann ty = unless (declTy ty) (throwError (annotateError pann (EInvalidDeclarationType ty)))

accessPortTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
accessPortTyOrFail pann ty = unless (accessPortTy ty) (throwError (annotateError pann (EInvalidAccessPortType ty)))

allocTyOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
allocTyOrFail pann ty = unless (allocTy ty) (throwError (annotateError pann (EInvalidAllocatorType ty)))

-- Helper function failing if a given |TerminaType| cannot be used to define a class field.
classFieldTyorFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
classFieldTyorFail pann ty = unless (classFieldTy ty) (throwError (annotateError pann (EInvalidClassFieldType ty)))

constSubtypeOrFail :: Location -> TerminaType SemanticAnn -> SemanticMonad ()
constSubtypeOrFail _ (TConstSubtype _) = return ()
constSubtypeOrFail loc _ = throwError (annotateError loc EExpressionNotConstant)

-- | This function gets the access kind and type of an already semantically
-- annotated object. If the object is not annotated properly, it throws an
-- internal error.
getObjType :: Object SemanticAnn -> SemanticMonad (AccessKind, TerminaType SemanticAnn)
getObjType = maybe (throwError $ annotateError Internal EInvalidObjectTypeAnnotation) return . getObjectSAnns . getAnnotation

getExprType :: Expression SemanticAnn -> SemanticMonad (TerminaType SemanticAnn)
getExprType
  = maybe (throwError $ annotateError Internal EInvalidExprTypeAnnotation) return
  . getResultingType . getSemanticAnn . getAnnotation
