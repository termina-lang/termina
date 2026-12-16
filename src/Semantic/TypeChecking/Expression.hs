module Semantic.TypeChecking.Expression where

import Utils.Annotations
import Parser.AST as PAST
import Core.Utils

-- Termina Semantic AST
import qualified Semantic.AST as SAST

----------------------------------------
-- Internal modules to the semantic phase.
-- Interpretation of types
import Semantic.Types
import Control.Monad
import Control.Monad.Except
import Semantic.Errors
-- Semantic Monad
import Semantic.Monad
import qualified Data.Map.Strict as M

----------------------------------------
-- Libaries and stuff

import qualified Data.List  (find, sortOn)
import Data.Maybe (isJust)
import Semantic.Modifiers

-- import Control.Monad.State as ST
import Parser.Types
import qualified Data.Set as S
import qualified Data.List as L
import qualified Control.Monad.State as ST
import Semantic.Environment
import Configuration.Platform (strictAlignment)
import Semantic.Utils

checkObjectNotMoved :: Location -> SAST.Object a -> SemanticMonad (SAST.Object a)
checkObjectNotMoved loc obj = do
  let objectHash = getMovedHash obj
  movedObjects <- ST.gets moved
  case M.lookup objectHash movedObjects of
    Nothing -> return obj
    Just movedLocation -> throwError $ annotateError loc (EObjectPreviouslyMoved movedLocation)

checkConstant :: Location -> SAST.TerminaType SemanticAnn -> SAST.Lit SemanticAnn -> SemanticMonad ()
checkConstant loc expected_type (I ti (Just (SAST.ResolvedType type_c _))) =
  -- |type_c| is correct
  checkTerminaType loc type_c >>
  -- | Check that the constant is well-typed
  catchExpectedNum loc EInvalidNumericConstantType (intTyOrFail loc type_c) >>
  -- | Check that the explicit type matches the expected type
  sameTyOrError loc expected_type type_c >>
  -- | Check that the constant is in the range of the type
  checkIntConstant loc type_c ti
checkConstant loc expected_type (I ti Nothing) =
  -- | Check that the expected type is a valid type for an integer constant
  catchExpectedNum loc EUnexpectedNumericConstant (intTyOrFail loc expected_type) >>
  -- | Check that the constant is in the range of the type
  checkIntConstant loc expected_type ti
checkConstant loc expected_type (F _ (Just (SAST.ResolvedType type_c _))) =
  -- | |type_c| is correct
  checkTerminaType loc type_c >>
  -- | Check that the explicit type is a floating-point type
  catchExpectedNum loc EInvalidNumericConstantType (floatTyOrFail loc type_c) >>
  -- | Check that the explicit type matches the expected type
  sameTyOrError loc expected_type type_c
checkConstant loc expected_type (F _ Nothing) =
  -- | Check that the expected type is a floating-point type
  catchExpectedNum loc EUnexpectedNumericConstant (floatTyOrFail loc expected_type)
checkConstant loc expected_type (B {}) =
  sameTyOrError loc expected_type TBool
checkConstant loc expected_type (C {}) =
  sameTyOrError loc expected_type TChar
checkConstant loc expected_type Null =
  sameTyOrError loc expected_type TUnit

checkIntConstant :: Location -> SAST.TerminaType SemanticAnn -> TInteger -> SemanticMonad ()
checkIntConstant loc tyI ti@(TInteger i _) = do
  plt <- ST.gets targetPlatform
  if memberIntCons plt i tyI
    then return ()
    else throwError $ annotateError loc (EConstantOutRange (I ti (Just (internalResolvedType tyI))))

-- | On strict-alignment targets, reject taking a reference to a location that
-- is reached through a member of a @packed@ struct: the resulting pointer is
-- under-aligned and its packed provenance is lost at the call boundary, so the
-- callee performs a misaligned access (undefined behavior, MISRA-C:2023 Rule
-- 1.3). On targets that handle misaligned accesses the reference is allowed.
checkPackedMemberReference :: Location -> SAST.Object SemanticAnn -> SemanticMonad ()
checkPackedMemberReference loc obj = do
  plt <- ST.gets targetPlatform
  when (strictAlignment plt) $
    packedMemberReference loc obj >>=
      mapM_ (throwError . annotateError loc . EReferenceToPackedMember)

-- | Walks a referenced object's access chain and, if it crosses a member of a
-- packed struct, returns that struct's name. Array indexing, slicing, box
-- unwrapping and dereferences are transparent (walked through to the base
-- object): a reference to an element of an array *of* packed structs is
-- well-defined (the pointee type is itself packed and carries its alignment),
-- whereas a reference into a field or array *inside* a packed struct crosses a
-- packed member and is not.
packedMemberReference :: Location -> SAST.Object SemanticAnn -> SemanticMonad (Maybe Identifier)
packedMemberReference loc = \case
  SAST.MemberAccess parent _ _            -> packedContainer parent
  SAST.DereferenceMemberAccess parent _ _ -> packedContainer parent
  SAST.ArrayIndexExpression base _ _      -> packedMemberReference loc base
  SAST.Dereference base _                 -> packedMemberReference loc base
  SAST.Unbox base _                       -> packedMemberReference loc base
  SAST.Name {}                        -> return Nothing

  where

    -- | If the container of a field access is a packed struct, this is a
    -- packed-member reference; otherwise keep walking outward from it.
    packedContainer :: SAST.Object SemanticAnn -> SemanticMonad (Maybe Identifier)
    packedContainer parent = do
      (_, parent_ty) <- getObjType parent
      case structIdentifier parent_ty of
        Just dident -> do
          packed <- isPackedStruct loc dident
          if packed then return (Just dident) else packedMemberReference loc parent
        Nothing -> packedMemberReference loc parent

    -- | The struct name behind a type, peeling the forms a field access can go
    -- through (a reference, a box, a fixed location).
    structIdentifier :: SAST.TerminaType SemanticAnn -> Maybe Identifier
    structIdentifier (TStruct dident)    = Just dident
    structIdentifier (TReference _ ty)   = structIdentifier ty
    structIdentifier (TBoxSubtype ty)    = structIdentifier ty
    structIdentifier (TFixedLocation ty) = structIdentifier ty
    structIdentifier _                   = Nothing

-- | Reject a reference to a fixed-location field or to a part of one. The
-- field is a pointer to volatile memory in C, and a reference to it, or to a
-- field or element inside it, would reach the callee without the volatile.
checkFixedLocationReference :: Location -> SAST.Object SemanticAnn -> SemanticMonad ()
checkFixedLocationReference loc obj =
  fixedLocationReference obj >>=
    mapM_ (throwError . annotateError loc . EReferenceToFixedLocation)

-- | Walks a referenced object's access chain and, if it goes through a
-- fixed-location field, returns the name of that field.
fixedLocationReference :: SAST.Object SemanticAnn -> SemanticMonad (Maybe Identifier)
fixedLocationReference obj = do
  (_, ty) <- getObjType obj
  case (ty, obj) of
    (TFixedLocation _, SAST.MemberAccess _ ident _)            -> return (Just (identName ident))
    (TFixedLocation _, SAST.DereferenceMemberAccess _ ident _) -> return (Just (identName ident))
    (TFixedLocation _, SAST.Name ident _)                  -> return (Just ident)
    _ -> case obj of
      SAST.MemberAccess parent _ _            -> fixedLocationReference parent
      SAST.DereferenceMemberAccess parent _ _ -> fixedLocationReference parent
      SAST.ArrayIndexExpression base _ _      -> fixedLocationReference base
      SAST.Dereference base _                 -> fixedLocationReference base
      SAST.Unbox base _                       -> fixedLocationReference base
      SAST.Name {}                        -> return Nothing

-- | Whether a named type is a struct carrying the @packed@ modifier.
isPackedStruct :: Location -> Identifier -> SemanticMonad Bool
isPackedStruct loc dident = getGlobalTypeDef loc dident >>= \case
  TypeDefinition (Struct _ _ mods) _ -> return (any isPacked mods)
  _ -> return False
  where
    isPacked (Modifier "packed" Nothing) = True
    isPacked _ = False

-- | Function checking that a TerminaType is well-defined.
-- We are assuming that this function is always called AFTER the type was
-- correctly obtained from the type specifier using the function
-- |typeTypeSpecifier|.  Thus, we do not need to check if the type of structs,
-- enums, etc. are previously defined.  Note that we do not change the
-- |TerminaType| in any way, that's why this function return |()|.
checkTerminaType :: 
  Location -> SAST.TerminaType SemanticAnn -> SemanticMonad ()
checkTerminaType loc (TArray ty s) = 
  checkTerminaType loc ty >>
  arrayTyOrFail loc ty >>
  getExprType s >>= 
    \case { 
      TConstSubtype _ -> return ();
      _ -> throwError $ annotateError loc EExpressionNotConstant
    }
checkTerminaType loc (TMsgQueue ty s) = 
  checkTerminaType loc ty >>
  msgTyOrFail loc ty >>
  getExprType s >>= \case { 
    TConstSubtype _ -> return ();
    _ -> throwError $ annotateError loc EExpressionNotConstant
  }
checkTerminaType loc (TPool ty s) = 
  checkTerminaType loc ty >>
  getExprType s >>= \case { 
    TConstSubtype _ -> return ();
    _ -> throwError $ annotateError loc EExpressionNotConstant
  }
checkTerminaType loc (TOption ty) = 
  checkTerminaType loc ty >>
  optionTyOrFail loc ty
checkTerminaType loc (TResult tyOk tyError) = 
  checkTerminaType loc tyOk >>
  checkTerminaType loc tyError >>
  resultTyOrFail loc tyOk >>
  resultTyOrFail loc tyError
checkTerminaType loc (TStatus ty) = 
  checkTerminaType loc ty >>
  statusTyOrFail loc ty
checkTerminaType loc (TReference _ ty) =
  checkTerminaType loc ty >>
  refTyOrFail loc ty
checkTerminaType loc (TBoxSubtype ty) =
  checkTerminaType loc ty >>
  boxTyOrFail loc ty
checkTerminaType loc (TFixedLocation ty) =
  checkTerminaType loc ty >>
  locTyOrFail loc ty
checkTerminaType loc (TAccessPort ty) =
  checkTerminaType loc ty >>
  accessPortTyOrFail loc ty
checkTerminaType loc (TSinkPort ty _) =
  checkTerminaType loc ty >>
  msgTyOrFail loc ty
checkTerminaType loc (TInPort ty _) = 
  checkTerminaType loc ty >>
  msgTyOrFail loc ty
checkTerminaType loc (TOutPort ty) = 
  checkTerminaType loc ty >>
  msgTyOrFail loc ty
checkTerminaType loc (TAllocator ty) = 
  checkTerminaType loc ty >>
  allocTyOrFail loc ty
checkTerminaType loc (TAtomicAccess ty) = 
  checkTerminaType loc ty >>
  catchExpectedNum loc EAtomicAccessInvalidType (intTyOrFail loc ty)
checkTerminaType loc (TAtomicArrayAccess ty s) = 
  checkTerminaType loc ty >>
  catchExpectedNum loc EAtomicArrayAccessInvalidType (intTyOrFail loc ty) >>
  getExprType s >>= \case { 
    TConstSubtype _ -> return ();
    _ -> throwError $ annotateError loc EExpressionNotConstant
  }
checkTerminaType loc (TDequeAccess ty) =
  checkTerminaType loc ty >>
  unless (boxTy ty) (throwError $ annotateError loc (EDequeInvalidType ty))
checkTerminaType loc (TDeque ty s) =
  checkTerminaType loc ty >>
  unless (boxTy ty) (throwError $ annotateError loc (EDequeInvalidType ty)) >>
  getExprType s >>= \case {
    TConstSubtype _ -> return ();
    _ -> throwError $ annotateError loc EExpressionNotConstant
  }
checkTerminaType loc (TTestEmitter ty) =
  checkTerminaType loc ty >>
  msgTyOrFail loc ty
checkTerminaType loc (TTestEmitterAccess ty) =
  checkTerminaType loc ty >>
  msgTyOrFail loc ty
checkTerminaType loc (TTestChannelAccess ty) =
  checkTerminaType loc ty >>
  msgTyOrFail loc ty
checkTerminaType loc (TTestChannel ty s) =
  checkTerminaType loc ty >>
  msgTyOrFail loc ty >>
  getExprType s >>= \case {
    TConstSubtype _ -> return ();
    _ -> throwError $ annotateError loc EExpressionNotConstant
  }
checkTerminaType loc (TTestPool ty s) =
  checkTerminaType loc ty >>
  allocTyOrFail loc ty >>
  getExprType s >>= \case {
    TConstSubtype _ -> return ();
    _ -> throwError $ annotateError loc EExpressionNotConstant
  }
checkTerminaType loc (TAtomic ty) =
  checkTerminaType loc ty >>
  catchExpectedNum loc EAtomicInvalidType (intTyOrFail loc ty)
checkTerminaType loc (TAtomicArray ty s) =
  checkTerminaType loc ty >>
  catchExpectedNum loc EAtomicArrayInvalidType (intTyOrFail loc ty) >>
  getExprType s >>= \case { 
    TConstSubtype _ -> return ();
    _ -> throwError $ annotateError loc EExpressionNotConstant
  }
-- The rest of the types are always well defined, since they were
-- constructed using the |typeTypeSpecifier| function.
checkTerminaType _ _ = return ()

checkParameterType :: Location -> SAST.Parameter SemanticAnn -> SemanticMonad ()
checkParameterType loc p =
    let typeSpec = SAST.terminaType (paramType p) in
    unless (parameterTy typeSpec) (throwError (annotateError loc (EInvalidParameterType p))) >>
    checkTerminaType loc typeSpec

checkProcedureParameterType :: Location -> SAST.Parameter SemanticAnn -> SemanticMonad ()
checkProcedureParameterType loc p =
    let typeSpec = SAST.terminaType (paramType p) in
    unless (procedureParamTy typeSpec) (throwError (annotateError loc (EInvalidProcedureParameterType typeSpec))) >>
    checkTerminaType loc typeSpec
  
checkViewerParameterType :: Location -> SAST.Parameter SemanticAnn -> SemanticMonad ()
checkViewerParameterType loc p =
    let typeSpec = SAST.terminaType (paramType p) in
    unless (viewerParamTy typeSpec) (throwError (annotateError loc (EInvalidViewerParameterType typeSpec))) >>
    checkTerminaType loc typeSpec

checkActionParameterType :: Location -> SAST.Parameter SemanticAnn -> SemanticMonad ()
checkActionParameterType loc p =
    let typeSpec = SAST.terminaType (paramType p) in
    unless (actionParamTy typeSpec) (throwError (annotateError loc (EInvalidActionParameterType typeSpec))) >>
    checkTerminaType loc typeSpec
    
checkReturnType :: Location -> SAST.TerminaType SemanticAnn -> SemanticMonad ()
checkReturnType anns ty =
  checkTerminaType anns ty >>
  unless (copyTy ty) (throwError (annotateError (getLocation anns) (EInvalidReturnType ty)))

checkUniqueNames :: Location -> ([Identifier] -> Error) -> [Identifier] -> SemanticMonad ()
checkUniqueNames ann err is =
  if allUnique is then return ()
  else throwError $ annotateError (getLocation ann) (err (repeated is))
  where

    allUnique :: Ord a => [a] -> Bool
    allUnique xs = length (S.fromList xs) == length xs

    repeated :: Ord a => [a] -> [a]
    repeated xs = S.toList (S.fromList xs) L.\\ xs

-- | This function
checkEmitterDataType :: Location -> Identifier -> SAST.TerminaType SemanticAnn -> SemanticMonad ()
checkEmitterDataType loc "Interrupt" ty =
  unless (sameTy ty TUInt32) (throwError $ annotateError loc (EInvalidInterruptEmitterType ty))
checkEmitterDataType loc "PeriodicTimer" ty =
  unless (sameTy ty (TStruct "TimeVal")) (throwError $ annotateError loc (EInvalidPeriodicTimerEmitterType ty))
checkEmitterDataType loc "SystemInit" ty =
  unless (sameTy ty (TStruct "TimeVal")) (throwError $ annotateError loc (EInvalidSystemInitEmitterType ty))
checkEmitterDataType loc "SystemExcept" ty =
  unless (sameTy ty (TEnum "Exception")) (throwError $ annotateError loc (EInvalidSystemExceptEmitterType ty))
checkEmitterDataType _ _ _ = throwError $ annotateError Internal EInvalidEmitterClass

-- | The third axis of the per-emitter table, beside the type of the payload and
-- the return type of the action: which kind of entity may attend the emitter.
-- SystemInit fires before the tasks of the application run and SystemExcept
-- reports a failure that has to be attended where it happens, so both of them
-- take a handler. The catch-all is total over the emitter classes, so a new one
-- has to state where it belongs.
checkEmitterTargetClass :: Location -> Identifier -> ClassKind -> Identifier -> SemanticMonad ()
checkEmitterTargetClass loc "SystemInit" TaskClass cls =
  throwError $ annotateError loc (EEmitterOnlyForHandler "system_init" cls FiresBeforeTheTasks)
checkEmitterTargetClass loc "SystemExcept" TaskClass cls =
  throwError $ annotateError loc (EEmitterOnlyForHandler "system_except" cls ReportsOnTheFatalPath)
checkEmitterTargetClass _ "SystemInit" _ _ = return ()
checkEmitterTargetClass _ "SystemExcept" _ _ = return ()
checkEmitterTargetClass _ "Interrupt" _ _ = return ()
checkEmitterTargetClass _ "PeriodicTimer" _ _ = return ()
checkEmitterTargetClass _ _ _ _ = throwError $ annotateError Internal EInvalidEmitterClass

collectExtendedInterfaces :: Location -> Identifier -> SemanticMonad [Identifier]
collectExtendedInterfaces loc ident = do
  catchError (getGlobalTypeDef loc ident)
    -- The names reaching here were checked to be interfaces
    (\_ -> throwError $ annotateError Internal EExpectedInterfaceType) >>= \case {
        -- If the global type is an interface, we return the procedures.
        (TypeDefinition (Interface _ _ extends _ _) _) -> (do
          -- If the interface is well-typed, this should not fail:
          extendedTree <- concat <$> traverse (collectExtendedInterfaces loc) (map identName extends)
          return $ map identName extends ++ extendedTree);
        -- Every name reaching here is an interface
        _ -> throwError $ annotateError Internal EExpectedInterfaceType
    }

-- | The procedures of an interface and of the ones it extends.
collectInterfaceProcedures :: Location -> Identifier -> SemanticMonad (M.Map Identifier (SAST.InterfaceMember SemanticAnn))
collectInterfaceProcedures loc ident = do
  ifaces <- collectProvidedInterfaces loc [ident]
  return $ M.fromList
    [ ((identName procId), procedure)
    | TypeDefinition (Interface _ _ _ procs _) _ <- ifaces
    , procedure@(InterfaceProcedure _ procId _ _ _) <- procs ]

-- | The declarations of some interfaces and of the ones they extend, each one
-- once, in the order in which they are named and every interface before the
-- ones it extends.
collectProvidedInterfaces :: Location -> [Identifier] -> SemanticMonad [GlobalDecl SemanticAnn]
collectProvidedInterfaces loc = fmap reverse . foldM visit []

  where

    visit acc ident
      | any ((ident ==) . globalDeclName) acc = return acc
      | otherwise =
          catchError (getGlobalTypeDef loc ident)
            -- The names reaching here were checked to be interfaces
            (\_ -> throwError $ annotateError Internal EExpectedInterfaceType) >>= \case {
              iface@(TypeDefinition (Interface _ _ extends _ _) _) -> foldM visit (iface : acc) (map identName extends);
              -- Every name reaching here is an interface
              _ -> throwError $ annotateError Internal EExpectedInterfaceType
            }


getMemberField :: Location 
  -> SAST.TerminaType SemanticAnn 
  -> Identifier 
  -> SemanticMonad (SAST.TerminaType SemanticAnn, SemanticAnn)
getMemberField loc obj_ty ident =
  case obj_ty of
    TFixedLocation obj_ty' -> getMemberField loc obj_ty' ident
    TStruct dident -> getGlobalTypeDef loc dident >>=
      \case{
        -- Either a struct
        (TypeDefinition (Struct _identTy fields _mods) strAnn) ->
            let mfield = Data.List.find ((ident ==) . identName . fieldIdentifier) fields
                strLoc = getLocation strAnn in
              maybe
              (throwError $ annotateError loc (EMemberAccessUnknownField (dident, strLoc) ident))
              (\fld -> return (SAST.terminaType (fieldType fld), fieldAnnotation fld)) mfield
        ;
        _ -> throwError $ annotateError Internal EExpectedStructType
      }
    TGlobal _ dident -> getGlobalTypeDef loc dident >>=
      \case {
        -- Or a class
        TypeDefinition (Class _clsKind _identTy cls _implements _mods) clsAnn ->
          -- Find |ident| field in the class.
          case findClassField ident cls of
            Nothing -> throwError $ annotateError loc (EMemberAccessUnknownField (dident, getLocation clsAnn) ident)
            -- type |t| and the type inside |a| should be the same, no?
            Just (fty, fann) -> return (SAST.terminaType fty, fann)
        ;
        -- Other types do not have members.
        _ -> throwError $ annotateError Internal EExpectedClassType
      }
    ty -> throwError $ annotateError loc (EMemberAccessInvalidType ty)

-- | Scope of the object whose field is accessed: a local object, or a global
-- constant, which the given scope reads or rejects as it would the constant
-- itself.
memberRootTy ::
  (Location -> Identifier -> SemanticMonad (AccessKind, SAST.TerminaType SemanticAnn))
  -> Location -> Identifier -> SemanticMonad (AccessKind, SAST.TerminaType SemanticAnn)
memberRootTy getVarTy loc ident =
  catchError (getLHSVarTy loc ident) (\err -> case getError err of
    EConstantIsReadOnly _ -> getVarTy loc ident
    _ -> throwError err)

-- | The type of a tested object without its constant mark, and the type of
-- the test, which is a constant when the object is.
testedTy :: SAST.TerminaType SemanticAnn -> (SAST.TerminaType SemanticAnn, SAST.TerminaType SemanticAnn)
testedTy (TConstSubtype ty) = (ty, TConstSubtype TBool)
testedTy ty = (ty, TBool)

-- | The value that an `is` tests, typed, with its type and the type of the
-- test. An object is typed as an object, and any other value as an expression.
typeTestedValue ::
  (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> Expression ParserAnn
  -> SemanticMonad (SAST.Expression SemanticAnn, SAST.TerminaType SemanticAnn, SAST.TerminaType SemanticAnn)
typeTestedValue typeObj value =
  case value of
    AccessObject obj -> do
      obj_typed <- typeObj obj
      (ty, test_ty) <- testedTy . snd <$> getObjType obj_typed
      return (SAST.AccessObject obj_typed, ty, test_ty)
    _ -> do
      value_typed <- typeExpression Nothing typeObj value
      (ty, test_ty) <- testedTy <$> getExprType value_typed
      return (value_typed, ty, test_ty)

typeObject ::
  -- | Scope of variables. It returns its access kind (mutable or immutable) and its type
  (Location -> Identifier -> SemanticMonad (AccessKind, SAST.TerminaType SemanticAnn))
  -- The object to type
  -> Object ParserAnn
  -> SemanticMonad (SAST.Object SemanticAnn)
typeObject getVarTy (Name ident ann) = do
  (ak, ty) <- getVarTy (getLocation ann) ident
  checkObjectNotMoved (getLocation ann) $ SAST.Name ident (buildExpAnnObj ann ak ty)
typeObject getVarTy (ArrayIndexExpression obj idx ann) = do
  typed_obj <- typeObject getVarTy obj
  (obj_ak, obj_ty) <- getObjType typed_obj
  case obj_ty of
    TArray ty_elems _vexp -> do
        idx_typed  <- catchMismatch (getLocation $ getAnnotation idx) EArrayIndexNotUSize (typeExpression (Just TUSize) typeRHSObject idx)
        checkObjectNotMoved (getLocation ann) $ SAST.ArrayIndexExpression typed_obj idx_typed $ buildExpAnnObj ann obj_ak ty_elems
    TReference ref_ak (TArray ty_elems _vexp) -> do
        idx_typed  <- catchMismatch (getLocation $ getAnnotation idx) EArrayIndexNotUSize (typeExpression (Just TUSize) typeRHSObject idx)
        checkObjectNotMoved (getLocation ann) $ SAST.ArrayIndexExpression typed_obj idx_typed $ buildExpAnnObj ann ref_ak ty_elems
    TFixedLocation (TArray ty_elems _vexp) -> do
        idx_typed  <- catchMismatch (getLocation $ getAnnotation idx) EArrayIndexNotUSize (typeExpression (Just TUSize) typeRHSObject idx)
        checkObjectNotMoved (getLocation ann) $ SAST.ArrayIndexExpression typed_obj idx_typed $ buildExpAnnObj ann obj_ak ty_elems
    -- | An element of a constant array read with a constant index is itself a
    -- constant.
    TConstSubtype (TArray ty_elems _vexp) -> do
        idx_typed  <- catchMismatch (getLocation $ getAnnotation idx) EArrayIndexNotUSize (typeExpression (Just TUSize) typeRHSObject idx)
        idx_ty <- getExprType idx_typed
        checkObjectNotMoved (getLocation ann) $ SAST.ArrayIndexExpression typed_obj idx_typed $ buildExpAnnObj ann obj_ak (partTy idx_ty ty_elems)
    ty -> throwError $ annotateError (getLocation ann) (EInvalidArrayIndexing ty)
typeObject getVarTy (MemberAccess obj ident ann) = do
  -- | Attention on deck!
  -- This is a temporary solution pending confirmation that it works in all cases.
  -- Problem: you cannot access the fields of a global object, you can only access
  -- the procedures in the case of shared resources. To avoid accessing the fields
  -- of a global object, we have adopted the following solution: when accessing the
  -- field of an object, only the local objects are available, not the global ones.
  -- This way, only the fields of objects that are in the local environment of the
  -- function can be accessed. The exception are global constants, which the
  -- scope of the access decides whether the field can be read or written.
  typed_obj' <- typeObject (memberRootTy getVarTy) obj
  (obj_ak', obj_ty') <- getObjType typed_obj'
  let (typed_obj, obj_ak, obj_ty) =
        maybe (typed_obj', obj_ak', obj_ty') (unBox typed_obj', Mutable, ) (isBox obj_ty')
  -- | A field of a constant is itself a constant.
  ft <- (\(fty, fann) -> (partTy obj_ty fty, fann)) <$> getMemberField (getLocation (identAnnotation ident)) (withoutConst obj_ty) (identName ident)
  case ft of
    (fty@(TAccessPort (TInterface _ _)), SemanticAnn (FSem (AccessPortField _)) _) ->
      checkObjectNotMoved (getLocation ann) $ SAST.MemberAccess typed_obj (memberRefIdent (memberOwner (withoutConst obj_ty)) ident) $ buildExpAnnAccessPortObj ann obj_ak fty
    (fty, _) -> checkObjectNotMoved (getLocation ann) $ SAST.MemberAccess typed_obj (memberRefIdent (memberOwner (withoutConst obj_ty)) ident) $ buildExpAnnObj ann obj_ak fty
typeObject getVarTy (Dereference obj ann) = do
  typed_obj <- typeObject getVarTy obj
  (_, obj_ty) <- getObjType typed_obj
  case obj_ty of
    TReference ak ty -> checkObjectNotMoved (getLocation ann) $ SAST.Dereference typed_obj $ buildExpAnnObj ann ak ty
    ty              -> throwError $ annotateError (getLocation ann) $ EDereferenceInvalidType ty
typeObject _getVarTy (PAST.ArraySlice _obj _lower _upper anns) = do
  -- | TArray slices can only be used as part of a reference expression. If we are here,
  -- then the array slice is being used in an invalid context.
  throwError $ annotateError (getLocation anns) ESliceInvalidUse
typeObject getVarTy (DereferenceMemberAccess obj ident ann) = do
  typed_obj <- typeObject getVarTy obj
  (_, obj_ty) <- getObjType typed_obj
  case obj_ty of
    TReference ak rTy -> do
      ft <- getMemberField (getLocation (identAnnotation ident)) rTy (identName ident)
      case ft of
        (fty@(TAccessPort (TInterface _ _)), SemanticAnn (FSem (AccessPortField _)) _) ->
          checkObjectNotMoved (getLocation ann) $ SAST.DereferenceMemberAccess typed_obj (memberRefIdent (memberOwner rTy) ident) $ buildExpAnnAccessPortObj ann ak fty
        (fty, _) -> checkObjectNotMoved (getLocation ann) $ SAST.DereferenceMemberAccess typed_obj (memberRefIdent (memberOwner rTy) ident) $ buildExpAnnObj ann ak fty
    ty -> throwError $ annotateError (getLocation ann) $ EDereferenceInvalidType ty

typeMemberFunctionCall ::
  ParserAnn
  -> AccessKind
  -> SAST.TerminaType SemanticAnn -- ^ type of the object
  -> Ident ParserAnn -- ^ name of the member function to be called
  -> [Expression ParserAnn] -- ^ arguments
  -> SemanticMonad (([SAST.Parameter SemanticAnn], [SAST.Expression SemanticAnn]), SAST.TerminaType SemanticAnn)
typeMemberFunctionCall ann ak obj_ty (Ident ident identAnn) args =
  -- Calling a self method or viewer. We must not allow calling a procedure.
  case obj_ty of
    TGlobal _clsKind dident -> getGlobalTypeDef (getLocation ann) dident >>=
      \case{
        -- This case corresponds to a call to an inner method or viewer from the self object.
        TypeDefinition (Class _ _identTy cls _provides _mods) _ ->
          case findClassProcedure ident cls of
            Just _ -> throwError $ annotateError (getLocation ann) EInvalidProcedureCallInsideMemberFunction
            Nothing ->
              case findClassViewerOrMethod ident cls of
                Just (ak', ps, _, anns) -> do
                  unless (selfReferenceAllows ak ak')
                    (throwError $ annotateError memberLoc (EMemberFunctionCallStrongerSelf ident ak' (getLocation anns) ak))
                  when (ak' /= Immutable) markSelfWritten
                  let (psLen , asLen ) = (length ps, length args)
                  -- Check that the number of parameters are OK
                  when (psLen < asLen) (throwError $ annotateError (getLocation ann) (EMemberFunctionCallExtraArgs (ident, ps, getLocation anns) (fromIntegral asLen)))
                  when (psLen > asLen) (throwError $ annotateError (getLocation ann) (EMemberFunctionCallMissingArgs (ident, ps, getLocation anns) (fromIntegral asLen)))
                  typed_args <- localScope $ zipWithM (\(p, idx) e ->
                    catchMismatch (getLocation ann) (EMemberFunctionCallArgTypeMismatch (ident, p, getLocation anns) idx)
                      (typeArgument (SAST.terminaType (paramType p)) e)) (zip ps [0 :: Integer ..]) args
                  fty <- maybe (throwError $ annotateError Internal EInvalidMemberFunctionTypeAnnotation) return (getTypeSemAnn anns)
                  return ((ps, typed_args), fty)
                Nothing -> throwError $ annotateError memberLoc (EMemberAccessNotFunction ident)
          ;
        _ -> throwError $ annotateError Internal EExpectedClassType
      }
    TAccessPort (TInterface _ dident) -> do
        getGlobalTypeDef (getLocation ann) dident >>=
          \case {
            TypeDefinition (Interface _ _identTy extends members _mods) _ -> (do
              extendedProcedures <- concat <$> traverse (fmap M.elems . collectInterfaceProcedures (getLocation ann)) (map identName extends)
              case findInterfaceProcedure ident (members ++ extendedProcedures) of
                Nothing -> throwError $ annotateError memberLoc (EUnknownProcedure ident)
                Just (ak', ps, procAnn) -> do
                  let loc = getLocation procAnn
                  -- | Check that the access kind is correct.
                  -- If the self reference is immutable, we cannot call a mutable procedure.
                  when (ak' /= Immutable) mutableCall
                  let (psLen , asLen) = (length ps, length args)
                  when (psLen < asLen) (throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs (ident, ps, loc) (fromIntegral asLen)))
                  when (psLen > asLen) (throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs (ident, ps, loc) (fromIntegral asLen)))
                  typed_args <- localScope $ zipWithM (\(p, idx) e ->
                    catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch (ident, p, loc) idx)
                      (typeArgument (SAST.terminaType (paramType p)) e)) (zip ps [0 :: Integer ..]) args
                  return ((ps, typed_args), TUnit)
            );
            _ -> throwError $ annotateError Internal EExpectedInterfaceType
      }
    TAccessPort (TAllocator ty_pool) -> do
      mutableCall
      case ident of
        "alloc" ->
          case args of
            [opt] -> do
              typed_arg <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("alloc", builtinParameter "opt" (TReference Out (TOption (TBoxSubtype ty_pool))), Builtin) 0)
                (typeExpression (Just (TReference Out (TOption (TBoxSubtype ty_pool)))) typeRHSObject opt)
              return (([builtinParameter "opt" (TReference Out (TOption (TBoxSubtype ty_pool)))], [typed_arg]), TUnit)
            [] -> throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs ("alloc", [builtinParameter "opt" (TReference Out (TOption (TBoxSubtype ty_pool)))], Builtin) 0)
            _ -> throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs ("alloc", [builtinParameter "opt" (TReference Out (TOption (TBoxSubtype ty_pool)))], Builtin) (fromIntegral (length args)))
        "free" ->
          case args of
            [elemnt] -> do
              typed_arg <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("free", builtinParameter "element" (TBoxSubtype ty_pool), Builtin) 0)
                (typeExpression (Just (TBoxSubtype ty_pool)) typeRHSObject elemnt)
              return (([builtinParameter "element" (TBoxSubtype ty_pool)], [typed_arg]), TUnit)
            [] -> throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs ("free", [builtinParameter "element" (TBoxSubtype ty_pool)], Builtin) 0)
            _ -> throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs ("free", [builtinParameter "element" (TBoxSubtype ty_pool)], Builtin) (fromIntegral (length args)))
        _ -> throwError $ annotateError memberLoc (EUnknownProcedure ident)
    TAccessPort (TAtomicAccess ty_atomic) -> do
      case ident of
        "load" ->
          case args of
            [retval] -> do
              typed_arg <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("load", builtinParameter "p" (TReference Out ty_atomic), Builtin) 0)
                (typeExpression (Just (TReference Out ty_atomic)) typeRHSObject retval)
              return (([builtinParameter "p" (TReference Out ty_atomic)], [typed_arg]), TUnit)
            [] -> throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs ("load", [builtinParameter "p" (TReference Out ty_atomic)], Builtin) 0)
            _ -> throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs ("load", [builtinParameter "p" (TReference Out ty_atomic)], Builtin) (fromIntegral (length args)))
        "store" -> do
          mutableCall
          case args of
            [value] -> do
              typed_value <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("store", builtinParameter "v" ty_atomic, Builtin) 0)
                (typeExpression (Just ty_atomic) typeRHSObject value)
              return (([builtinParameter "v" ty_atomic], [typed_value]), TUnit)
            [] -> throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs ("store", [builtinParameter "v" ty_atomic], Builtin) 0)
            _ -> throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs ("store", [builtinParameter "v" ty_atomic], Builtin) (fromIntegral (length args)))
        "fetch_add" -> do
          mutableCall
          checkFetchAddType "fetch_add" ty_atomic
          typeBuiltinArgs "fetch_add" [builtinParameter "v" ty_atomic, builtinParameter "p" (TReference Out ty_atomic)]
        _ -> throwError $ annotateError memberLoc (EUnknownProcedure ident)
    TAccessPort (TAtomicArrayAccess ty_atomic _size) ->
      case ident of
        "load_index" ->
          case args of
            [index, retval] -> do
              typed_idx <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("load_index", builtinParameter "idx" TUSize, Builtin) 0)
                (typeExpression (Just TUSize) typeRHSObject index)
              typed_ref <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("load_index", builtinParameter "p" (TReference Out ty_atomic), Builtin) 1)
                (typeExpression (Just (TReference Out ty_atomic)) typeRHSObject retval)
              return (([builtinParameter "idx" TUSize, builtinParameter "p" (TReference Out ty_atomic)], [typed_idx, typed_ref]), TUnit)
            _ -> if length args < 2 then
              throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs ("load_index", [builtinParameter "idx" TUSize, builtinParameter "p" (TReference Out ty_atomic)], Builtin) (fromIntegral (length args)))
              else throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs ("load_index", [builtinParameter "idx" TUSize, builtinParameter "p" (TReference Out ty_atomic)], Builtin) (fromIntegral (length args)))
        "store_index" -> do
          mutableCall
          case args of
            [index, retval] -> do
              typed_idx <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("store_index", builtinParameter "idx" TUSize, Builtin) 0)
                (typeExpression (Just TUSize) typeRHSObject index)
              typed_value <- catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch ("store_index", builtinParameter "v" ty_atomic, Builtin) 1)
                (typeExpression (Just ty_atomic) typeRHSObject retval)
              return (([builtinParameter "idx" TUSize, builtinParameter "v" ty_atomic], [typed_idx, typed_value]), TUnit)
            _ -> if length args < 2 then
              throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs ("store_index", [builtinParameter "idx" TUSize, builtinParameter "v" ty_atomic], Builtin) (fromIntegral (length args)))
              else throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs ("store_index", [builtinParameter "idx" TUSize, builtinParameter "v" ty_atomic], Builtin) (fromIntegral (length args)))
        "fetch_add_index" -> do
          mutableCall
          checkFetchAddType "fetch_add_index" ty_atomic
          typeBuiltinArgs "fetch_add_index" [builtinParameter "idx" TUSize, builtinParameter "v" ty_atomic, builtinParameter "p" (TReference Out ty_atomic)]
        _ -> throwError $ annotateError memberLoc (EUnknownProcedure ident)
    TOutPort ty -> do
      mutableSelf EInvalidAccessToOutPortFromImmutableSelfReference
      case ident of
        -- send(T)
        "send" ->
          case args of
            [elemnt] -> do
              -- Type the first argument element
              typed_element <- catchMismatch (getLocation ann) (EOutboundPortArgTypeMismatch ty) (typeArgument ty elemnt)
              return (([builtinParameter "element" ty] , [typed_element]), TUnit)
            _ -> throwError $ annotateError (getLocation ann) (EOutboundPortSendInvalidNumArgs (fromIntegral $ length args))
        _ -> throwError $ annotateError (getLocation ann) $ EOutboundPortInvalidProcedure ident
    TAccessPort (TDequeAccess ty_deque) -> do
      mutableCall
      let opt = builtinParameter "opt" (TReference Out (TOption (TBoxSubtype ty_deque)))
          box = builtinParameter "element" (TBoxSubtype ty_deque)
      case ident of
        "take" -> typeBuiltinArgs "take" [opt]
        "take_back" -> typeBuiltinArgs "take_back" [opt]
        "put" -> typeBuiltinArgs "put" [box]
        "put_front" -> typeBuiltinArgs "put_front" [box]
        "try_put" -> typeBuiltinArgs "try_put" [box, builtinParameter "rejected" (SAST.terminaType (paramType opt))]
        "replace" -> typeBuiltinArgs "replace" [box, builtinParameter "evicted" (SAST.terminaType (paramType opt))]
        _ -> throwError $ annotateError memberLoc (EUnknownProcedure ident)
    -- | A case fires the emitter that takes the place of a real one
    TAccessPort (TTestEmitterAccess ty_event) ->
      case ident of
        "fire" -> mutableCall >> typeBuiltinArgs "fire" [builtinParameter "value" ty_event]
        _ -> throwError $ annotateError memberLoc (EUnknownProcedure ident)
    -- | A case reads, without blocking, what the unit has sent
    TAccessPort (TTestChannelAccess ty_msg) ->
      case ident of
        "pending" -> typeBuiltinArgs "pending" [builtinParameter "n" (TReference Out TUSize)]
        "take" -> case ty_msg of
          TUnit -> throwError $ annotateError (getLocation ann) ETestChannelTakeUnit
          _ -> mutableCall >> typeBuiltinArgs "take" [builtinParameter "msg" (TReference Out (TOption ty_msg))]
        "discard" -> case ty_msg of
          TBoxSubtype _ -> throwError $ annotateError (getLocation ann) (ETestChannelDiscardBox ty_msg)
          _ -> mutableCall >> typeBuiltinArgs "discard" []
        _ -> throwError $ annotateError memberLoc (EUnknownProcedure ident)
    ty -> throwError $ annotateError (getLocation ann) (EMemberFunctionCallInvalidType ty)

  where

    -- | The errors on the member are given at its name
    memberLoc = getLocation identAnn

    -- | A procedure that changes the component cannot be called through an
    -- immutable self reference
    mutableCall = mutableSelf EInvalidAccessToProcedureFromImmutableSelfReference

    -- | A call that writes through self, which an immutable self reference
    -- cannot make
    mutableSelf err = if ak == Immutable then throwError (annotateError memberLoc err) else markSelfWritten

    -- | Whether a self reference can call a member function of its class that
    -- takes the other: &self < &priv self < &mut self
    selfReferenceAllows :: AccessKind -> AccessKind -> Bool
    selfReferenceAllows _ Immutable = True
    selfReferenceAllows caller Private = caller == Private || caller == Mutable
    selfReferenceAllows caller callee = caller == callee

    -- | An atomic addition is defined on the unsigned integer types only
    checkFetchAddType :: Identifier -> SAST.TerminaType SemanticAnn -> SemanticMonad ()
    checkFetchAddType procName ty =
      case ty of
        TUInt8 -> return ()
        TUInt16 -> return ()
        TUInt32 -> return ()
        TUSize -> return ()
        _ -> throwError $ annotateError (getLocation ann) (EAtomicFetchAddInvalidType procName ty)

    -- | Types the arguments of a built-in procedure against its parameters
    typeBuiltinArgs procName ps
      | length args < length ps = throwError $ annotateError (getLocation ann) (EProcedureCallMissingArgs (procName, ps, Builtin) (fromIntegral (length args)))
      | length args > length ps = throwError $ annotateError (getLocation ann) (EProcedureCallExtraArgs (procName, ps, Builtin) (fromIntegral (length args)))
      | otherwise = do
          typed_args <- zipWithM (\(p, idx) e ->
            catchMismatch (getLocation ann) (EProcedureCallArgTypeMismatch (procName, p, Builtin) idx)
              (typeArgument (SAST.terminaType (paramType p)) e)) (zip ps [0 :: Integer ..]) args
          return ((ps, typed_args), TUnit)

----------------------------------------
-- These functions are useful:
-- typeLHSObject looks up in write local environment
-- typeRHSObject looks up in read+write local environment
-- tyeGlobalObject looks up only in the global environment
typeRHSObject, typeLHSObject, typeGlobalObject :: Object ParserAnn
  -> SemanticMonad (SAST.Object SemanticAnn)
typeRHSObject obj = do
  typed_obj <- typeObject getRHSVarTy obj
  readFixedLocation typed_obj
  return typed_obj
typeLHSObject = typeObject getLHSVarTy
typeGlobalObject = typeObject getGlobalVarTy

-- | The read of a fixed-location field can change the device behind it, so it
-- is a write through self, which an immutable self reference cannot make.
readFixedLocation :: SAST.Object SemanticAnn -> SemanticMonad ()
readFixedLocation obj = do
  field <- fixedLocationReference obj
  (ak, _) <- getObjType obj
  mapM_ (\ident ->
          if ak == Immutable
            then throwError $ annotateError (getLocation (getAnnotation obj)) (EFixedLocationReadFromImmutableSelf ident)
            else markSelfWritten)
        field
----------------------------------------

-- | Types the modifiers of a declaration, which must be among those that it
-- accepts, with a value when they take one, and none of them twice.
typeModifiers :: Location
  -> Declaration
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> [Modifier ParserAnn]
  -> SemanticMonad [SAST.Modifier SemanticAnn]
typeModifiers loc declaration typeObj mods = do
  mapM_ checkAccepted mods
  checkDuplicated [] mods
  mapM (typeModifier loc typeObj) mods

  where

    checkAccepted :: Modifier ParserAnn -> SemanticMonad ()
    checkAccepted (Modifier ident value) =
      case lookup ident (acceptedModifiers declaration) of
        Nothing -> throwError $ annotateError loc (EUnknownModifier ident declaration)
        Just takesValue -> when (takesValue /= isJust value) $
          throwError $ annotateError loc (EModifierValue ident takesValue)

    checkDuplicated :: [Identifier] -> [Modifier ParserAnn] -> SemanticMonad ()
    checkDuplicated _ [] = return ()
    checkDuplicated seen (Modifier ident _ : rest)
      | ident `elem` seen = throwError $ annotateError loc (EDuplicatedModifier ident)
      | otherwise = checkDuplicated (ident : seen) rest

typeModifier :: Location
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> Modifier ParserAnn 
  -> SemanticMonad (SAST.Modifier SemanticAnn)
typeModifier _loc _typeObj (Modifier ident Nothing) =
  return $ SAST.Modifier ident Nothing
typeModifier _loc typeObj (Modifier ident (Just expr)) = do
  typed_expr <- typeExpression (Just (TConstSubtype TUInt32)) typeObj expr
  return $ SAST.Modifier ident (Just typed_expr)

typeConstant :: Location 
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> Lit ParserAnn
  -> SemanticMonad (SAST.Lit SemanticAnn)
typeConstant _loc _typeObj (I tInt Nothing) = return $ SAST.I tInt Nothing
typeConstant loc typeObj (I tInt (Just ts)) = do
  ty <- typeTypeSpecifier loc typeObj ts
  return $ SAST.I tInt (Just ty)
typeConstant _loc _typeObj (F tFloat Nothing) = return $ SAST.F tFloat Nothing
typeConstant loc typeObj (F tFloat (Just ts)) = do
  ty <- typeTypeSpecifier loc typeObj ts
  return $ SAST.F tFloat (Just ty)
typeConstant _loc _typeObj (B tBool) = return $ SAST.B tBool
typeConstant loc _typeObj (C tChar) =
  if fromEnum tChar > 0x7F
    then throwError $ annotateError loc (ECharLiteralOutOfRange tChar)
    else return $ SAST.C tChar
typeConstant _loc _typeObj Null = return SAST.Null

-- | The type argument of a built-in type
typeTypeParam :: Location
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> PAST.TypeSpecifier ParserAnn
  -> TypeParameter ParserAnn
  -> SemanticMonad (SAST.ResolvedType SemanticAnn)
typeTypeParam loc typeObj _ (TypeParamIdentifier ident) = typeTypeSpecifier loc typeObj (TSNamedType ident [])
typeTypeParam loc typeObj _ (TypeParamTypeSpec ts') = typeTypeSpecifier loc typeObj ts'
typeTypeParam loc _ ts _ = throwError $ annotateError loc (EInvalidTypeSpecifier ts)

-- | The size argument of a built-in type, which is a constant usize
typeSizeParam :: Location
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> PAST.TypeSpecifier ParserAnn
  -> TypeParameter ParserAnn
  -> SemanticMonad (SAST.Expression SemanticAnn)
typeSizeParam _loc typeObj _ (TypeParamIdentifier ident) = typeExpression (Just (TConstSubtype TUSize)) typeObj (AccessObject (Name (identName ident) (identAnnotation ident)))
typeSizeParam _loc typeObj _ (TypeParamSize s) = typeExpression (Just (TConstSubtype TUSize)) typeObj s
typeSizeParam loc _ ts _ = throwError $ annotateError loc (EInvalidTypeSpecifier ts)

-- | The type that a |TypeSpecifier| resolves to, with the names of the types
-- written in it, in source order.
typeTypeSpecifier :: Location
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> PAST.TypeSpecifier ParserAnn
  -> SemanticMonad (SAST.ResolvedType SemanticAnn)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "Allocator" _) [typeParam]) =
  case typeParam of
    TypeParamIdentifier ident -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj (TSNamedType ident [])
      return (SAST.ResolvedType (TAllocator ty) (topLevelRefIdent name : idents))
    TypeParamTypeSpec ts' -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts'
      return (SAST.ResolvedType (TAllocator ty) (topLevelRefIdent name : idents))
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "AtomicAccess" _) [typeParam]) =
  case typeParam of
    TypeParamIdentifier ident -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj (TSNamedType ident [])
      return (SAST.ResolvedType (TAtomicAccess ty) (topLevelRefIdent name : idents))
    TypeParamTypeSpec ts' -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts'
      return (SAST.ResolvedType (TAtomicAccess ty) (topLevelRefIdent name : idents))
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "AtomicArrayAccess" _) [typeParam, sizeParam]) = do
  SAST.ResolvedType tyTypeParam idents <- case typeParam of
    TypeParamIdentifier ident -> typeTypeSpecifier loc typeObj (TSNamedType ident [])
    TypeParamTypeSpec ts' -> typeTypeSpecifier loc typeObj ts'
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  tySizeParam <- case sizeParam of
    TypeParamIdentifier ident ->  typeExpression (Just (TConstSubtype TUSize)) typeObj (AccessObject (Name (identName ident) (identAnnotation ident)))
    TypeParamSize s -> typeExpression (Just (TConstSubtype TUSize)) typeObj s
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  return (SAST.ResolvedType (TAtomicArrayAccess tyTypeParam tySizeParam) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "Atomic" _) [typeParam]) =
  case typeParam of
    TypeParamIdentifier ident -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj (TSNamedType ident [])
      return (SAST.ResolvedType (TAtomic ty) (topLevelRefIdent name : idents))
    TypeParamTypeSpec ts' -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts'
      return (SAST.ResolvedType (TAtomic ty) (topLevelRefIdent name : idents))
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "AtomicArray" _) [typeParam, sizeParam]) = do
  SAST.ResolvedType tyTypeParam idents <- case typeParam of
    TypeParamIdentifier ident -> typeTypeSpecifier loc typeObj (TSNamedType ident [])
    TypeParamTypeSpec ts' -> typeTypeSpecifier loc typeObj ts'
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  tySizeParam <- case sizeParam of
    TypeParamIdentifier ident ->  typeExpression (Just (TConstSubtype TUSize)) typeObj (AccessObject (Name (identName ident) (identAnnotation ident)))
    TypeParamSize s -> typeExpression (Just (TConstSubtype TUSize)) typeObj s
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  return (SAST.ResolvedType (TAtomicArray tyTypeParam tySizeParam) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "Option" _) [typeParam]) =
  case typeParam of
    TypeParamIdentifier ident -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj (TSNamedType ident [])
      return (SAST.ResolvedType (TOption ty) (topLevelRefIdent name : idents))
    TypeParamTypeSpec ts' -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts'
      return (SAST.ResolvedType (TOption ty) (topLevelRefIdent name : idents))
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "Result" _) [typeParamOk, typeParamError]) = do
  SAST.ResolvedType tyOk identsOk <- case typeParamOk of
    TypeParamIdentifier ident -> typeTypeSpecifier loc typeObj (TSNamedType ident [])
    TypeParamTypeSpec ts' -> typeTypeSpecifier loc typeObj ts'
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  SAST.ResolvedType tyError identsError <- case typeParamError of
    TypeParamIdentifier ident -> typeTypeSpecifier loc typeObj (TSNamedType ident [])
    TypeParamTypeSpec ts' -> typeTypeSpecifier loc typeObj ts'
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  return (SAST.ResolvedType (TResult tyOk tyError) (topLevelRefIdent name : identsOk ++ identsError))
typeTypeSpecifier loc _ ts@(TSNamedType (Ident "Result" _) _) =
  throwError $ annotateError loc (EInvalidResultTypeSpecifier ts)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "Status" _) [typeParam]) =
  case typeParam of
    TypeParamIdentifier ident -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj (TSNamedType ident [])
      return (SAST.ResolvedType (TStatus ty) (topLevelRefIdent name : idents))
    TypeParamTypeSpec ts' -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts'
      return (SAST.ResolvedType (TStatus ty) (topLevelRefIdent name : idents))
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "MsgQueue" _) [typeParam, sizeParam]) = do
  SAST.ResolvedType tyTypeParam idents <- case typeParam of
    TypeParamIdentifier ident -> typeTypeSpecifier loc typeObj (TSNamedType ident [])
    TypeParamTypeSpec ts' -> typeTypeSpecifier loc typeObj ts'
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  tySizeParam <- case sizeParam of
    TypeParamIdentifier ident ->  typeExpression (Just (TConstSubtype TUSize)) typeObj (AccessObject (Name (identName ident) (identAnnotation ident)))
    TypeParamSize s -> typeExpression (Just (TConstSubtype TUSize)) typeObj s
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  return (SAST.ResolvedType (TMsgQueue tyTypeParam tySizeParam) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "Pool" _) [typeParam, sizeParam]) = do
  SAST.ResolvedType tyTypeParam idents <- case typeParam of
    TypeParamIdentifier ident -> typeTypeSpecifier loc typeObj (TSNamedType ident [])
    TypeParamTypeSpec ts' -> typeTypeSpecifier loc typeObj ts'
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  tySizeParam <- case sizeParam of
    TypeParamIdentifier ident ->  typeExpression (Just (TConstSubtype TUSize)) typeObj (AccessObject (Name (identName ident) (identAnnotation ident)))
    TypeParamSize s -> typeExpression (Just (TConstSubtype TUSize)) typeObj s
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  return (SAST.ResolvedType (TPool tyTypeParam tySizeParam) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "Deque" _) [typeParam, sizeParam]) = do
  SAST.ResolvedType tyTypeParam idents <- case typeParam of
    TypeParamIdentifier ident -> typeTypeSpecifier loc typeObj (TSNamedType ident [])
    TypeParamTypeSpec ts' -> typeTypeSpecifier loc typeObj ts'
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  tySizeParam <- case sizeParam of
    TypeParamIdentifier ident ->  typeExpression (Just (TConstSubtype TUSize)) typeObj (AccessObject (Name (identName ident) (identAnnotation ident)))
    TypeParamSize s -> typeExpression (Just (TConstSubtype TUSize)) typeObj s
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
  return (SAST.ResolvedType (TDeque tyTypeParam tySizeParam) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "DequeAccess" _) [typeParam]) =
  case typeParam of
    TypeParamIdentifier ident -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj (TSNamedType ident [])
      return (SAST.ResolvedType (TDequeAccess ty) (topLevelRefIdent name : idents))
    TypeParamTypeSpec ts' -> do
      SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts'
      return (SAST.ResolvedType (TDequeAccess ty) (topLevelRefIdent name : idents))
    _ -> throwError $ annotateError loc (EInvalidTypeSpecifier ts)
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "TestEmitter" _) [typeParam]) = do
  onlyInTest loc "TestEmitter"
  SAST.ResolvedType ty idents <- typeTypeParam loc typeObj ts typeParam
  return (SAST.ResolvedType (TTestEmitter ty) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "TestEmitterAccess" _) [typeParam]) = do
  onlyInTest loc "TestEmitterAccess"
  SAST.ResolvedType ty idents <- typeTypeParam loc typeObj ts typeParam
  return (SAST.ResolvedType (TTestEmitterAccess ty) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "TestChannelAccess" _) [typeParam]) = do
  onlyInTest loc "TestChannelAccess"
  SAST.ResolvedType ty idents <- typeTypeParam loc typeObj ts typeParam
  return (SAST.ResolvedType (TTestChannelAccess ty) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "TestChannel" _) [typeParam, sizeParam]) = do
  onlyInTest loc "TestChannel"
  SAST.ResolvedType ty idents <- typeTypeParam loc typeObj ts typeParam
  size <- typeSizeParam loc typeObj ts sizeParam
  return (SAST.ResolvedType (TTestChannel ty size) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj ts@(TSNamedType name@(Ident "TestPool" _) [typeParam, sizeParam]) = do
  onlyInTest loc "TestPool"
  SAST.ResolvedType ty idents <- typeTypeParam loc typeObj ts typeParam
  size <- typeSizeParam loc typeObj ts sizeParam
  return (SAST.ResolvedType (TTestPool ty size) (topLevelRefIdent name : idents))
typeTypeSpecifier loc typeObj (TSArray ts s) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  arraySize <- catchMismatch loc EArrayIndexNotUSize
      (typeExpression (Just (TConstSubtype TUSize)) typeObj s)
  return (SAST.ResolvedType (TArray ty arraySize) idents)
typeTypeSpecifier _loc _typeObj (TSNamedType name@(Ident ident nameAnn) []) =
  case primitiveType ident of
    Just ty -> return (SAST.ResolvedType ty [topLevelRefIdent name])
    Nothing -> do
      -- The errors on the type are given at its name
      let nameLoc = getLocation nameAnn
      -- Check that the type was defined
      glbTypeDecl <- getGlobalTypeDef nameLoc ident
      let loc' = getLocation (getAnnotation glbTypeDecl)
      -- | Check that the location of the type is in the dependencies set
      -- of the current module. This is important because the type
      -- can be defined in another module and we need to check that
      -- the module is properly imported.
      case loc' of
        Position qualifiedName _ _ -> do
          -- | Check that the type is defined in the current module
          -- | or in a module that is imported.
          visibleMods <- ST.gets visible
          if S.member qualifiedName visibleMods then
            return ()
          else
            throwError $ annotateError nameLoc (ETypeNotInScope ident qualifiedName)
        _ -> return ()

      ty <- case glbTypeDecl of
        TypeDefinition (Struct s _ _) _ -> return $ TStruct (identName s)
        TypeDefinition (Enum e _ _) _ -> return $ TEnum (identName e)
        TypeDefinition (Class clsKind c _ _ _) _ -> return $ TGlobal clsKind (identName c)
        TypeDefinition (Interface kind i _ _ _) _ -> return $ TInterface kind (identName i)
        _ -> throwError $ annotateError nameLoc (EGlobalNotType (ident, loc'))
      return (SAST.ResolvedType ty [topLevelRefIdent name])
typeTypeSpecifier loc typeObj (TSReference ak ts) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  return (SAST.ResolvedType (TReference ak ty) idents)
typeTypeSpecifier loc typeObj (TSBoxSubtype ts) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  return (SAST.ResolvedType (TBoxSubtype ty) idents)
typeTypeSpecifier loc typeObj (TSLocation ts) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  return (SAST.ResolvedType (TFixedLocation ty) idents)
typeTypeSpecifier loc typeObj (TSAccessPort ts) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  return (SAST.ResolvedType (TAccessPort ty) idents)
typeTypeSpecifier loc typeObj (TSSinkPort ts action) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  return (SAST.ResolvedType (TSinkPort ty (identName action)) idents)
typeTypeSpecifier loc typeObj (TSInPort ts action) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  return (SAST.ResolvedType (TInPort ty (identName action)) idents)
typeTypeSpecifier loc typeObj (TSOutPort ts) = do
  SAST.ResolvedType ty idents <- typeTypeSpecifier loc typeObj ts
  return (SAST.ResolvedType (TOutPort ty) idents)
typeTypeSpecifier loc _ ts = throwError $ annotateError loc (EInvalidTypeSpecifier ts)

-- | The primitive type that a name denotes.
primitiveType :: Identifier -> Maybe (SAST.TerminaType a)
primitiveType name =
  case name of
    "u8" -> Just TUInt8
    "u16" -> Just TUInt16
    "u32" -> Just TUInt32
    "u64" -> Just TUInt64
    "i8" -> Just TInt8
    "i16" -> Just TInt16
    "i32" -> Just TInt32
    "i64" -> Just TInt64
    "usize" -> Just TUSize
    "char" -> Just TChar
    "bool" -> Just TBool
    "f32" -> Just TFloat32
    "f64" -> Just TFloat64
    "unit" -> Just TUnit
    _ -> Nothing

-- | The type of a part of a value: a field, an element or the value of a
-- variant. The first argument decides whether the part is a constant: the
-- whole value when a field is read or an initializer is typed, the index when
-- an element is read.
partTy :: SAST.TerminaType SemanticAnn -> SAST.TerminaType SemanticAnn -> SAST.TerminaType SemanticAnn
partTy (TConstSubtype _) ty = TConstSubtype ty
partTy _ ty = ty

-- | An argument of a call. An enum variant, struct, option, status or result
-- initializer is typed against the type of the parameter, as the initializer of
-- a declaration is against the type of the object; it reaches C as a compound
-- literal.
typeArgument ::
  SAST.TerminaType SemanticAnn ->
  Expression ParserAnn ->
  SemanticMonad (SAST.Expression SemanticAnn)
typeArgument paramTy e@(EnumVariantInitializer {}) = typeAssignmentExpression paramTy typeRHSObject e
typeArgument paramTy e@(StructInitializer {}) = typeAssignmentExpression paramTy typeRHSObject e
typeArgument paramTy e@(MonadicVariantInitializer {}) = typeAssignmentExpression paramTy typeRHSObject e
typeArgument paramTy e = typeExpression (Just paramTy) typeRHSObject e

typeAssignmentExpression ::
  SAST.TerminaType SemanticAnn ->
  (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn)) ->
  Expression ParserAnn ->
  SemanticMonad (SAST.Expression SemanticAnn)
----------------------------------------
-- | Struct Initializer
typeAssignmentExpression expected_type@(TAtomic ty) typeObj (StructInitializer fs mts pann) = do
  -- | Check field type
  mResolvedTy <- mapM (typeTypeSpecifier (getLocation pann) typeObj) mts
  mapM_ (\resolvedTy -> catchMismatch (getLocation pann)
        (EStructInitializerTypeMismatch expected_type)
        (sameTyOrError (getLocation pann) expected_type (SAST.terminaType resolvedTy))) mResolvedTy
  -- | The type is ok. Now we have to check the field
  SAST.StructInitializer
        <$> typeFieldAssignments (getLocation pann) (expected_type, Builtin) typeObj [internalField "value" ty] fs
        <*> pure mResolvedTy
        <*> pure (buildExpAnn pann expected_type)
typeAssignmentExpression expected_type@(TAtomicArray ty size) typeObj (StructInitializer fs mts pann) = do
  -- | Check field type
  mResolvedTy <- mapM (typeTypeSpecifier (getLocation pann) typeObj) mts
  mapM_ (\resolvedTy -> catchMismatch (getLocation pann)
        (EStructInitializerTypeMismatch expected_type)
        (sameTyOrError (getLocation pann) expected_type (SAST.terminaType resolvedTy))) mResolvedTy
  -- | The type is ok. Now we have to check the field
  SAST.StructInitializer
        <$> typeFieldAssignments (getLocation pann) (expected_type, Builtin) typeObj [internalField "values" (TArray ty size)] fs
        <*> pure mResolvedTy
        <*> pure (buildExpAnn pann expected_type)
typeAssignmentExpression expected_type@(TGlobal _ id_ty) typeObj (StructInitializer fs mts pann) = do
  -- | Check field type
  mResolvedTy <- mapM (typeTypeSpecifier (getLocation pann) typeObj) mts
  mapM_ (\resolvedTy -> catchMismatch (getLocation pann)
        (EStructInitializerTypeMismatch expected_type)
        (sameTyOrError (getLocation pann) expected_type (SAST.terminaType resolvedTy))) mResolvedTy
  getGlobalTypeDef (getLocation pann) id_ty
    >>= \case{
    TypeDefinition (Class clsKind _ident members _provides _mods) clsAnn ->
      let fields = [fld | ClassField fld@(FieldDefinition {}) <- members] in
        SAST.StructInitializer
        <$> typeFieldAssignments (getLocation pann) (expected_type, getLocation clsAnn) typeObj fields fs
        <*> pure mResolvedTy
        <*> pure (buildExpAnn pann (TGlobal clsKind id_ty));
    _ -> throwError $ annotateError Internal EExpectedClassType;
  }
-- | A struct, constant or not. It goes after the atomics and the classes,
-- whose initializers it would take otherwise.
typeAssignmentExpression expected_type typeObj (StructInitializer fs mts pann) =
  case withoutConst expected_type of
    TStruct id_ty -> do
      -- | Check field type
      mResolvedTy <- mapM (typeTypeSpecifier (getLocation pann) typeObj) mts
      mapM_ (\resolvedTy -> catchMismatch (getLocation pann)
            (EStructInitializerTypeMismatch (TStruct id_ty))
            (sameTyOrError (getLocation pann) (TStruct id_ty) (SAST.terminaType resolvedTy))) mResolvedTy
      getGlobalTypeDef (getLocation pann) id_ty
        >>= \case{
        TypeDefinition (Struct _ ty_fs _mods) strAnn  ->
          -- | A field of a constant is itself a constant.
          let fields = map (\fd@(FieldDefinition _ (SAST.ResolvedType ty idents) _) -> fd { fieldType = SAST.ResolvedType (partTy expected_type ty) idents }) ty_fs
          in SAST.StructInitializer
            <$> typeFieldAssignments (getLocation pann) (TStruct id_ty, getLocation strAnn) typeObj fields fs
            <*> pure mResolvedTy
            <*> pure (buildExpAnn pann (TStruct id_ty));
        _ -> throwError $ annotateError Internal EExpectedStructType;
      }
    _ -> throwError $ annotateError (getLocation pann) EStructInitializerInvalidUse
typeAssignmentExpression expected_type typeObj (EnumVariantInitializer id_ty variant args pann) =
  case withoutConst expected_type of
    TEnum id_expected -> do
      unless (id_expected == (identName id_ty)) (throwError $ annotateError (getLocation pann) (EEnumInitializerExpectedTypeMismatch (TEnum id_expected) (TEnum (identName id_ty))))
      -- | Enum Variant
      getEnumTy (getLocation (identAnnotation id_ty)) (identName id_ty)
      >>= \case {
        TypeDefinition (Enum enumId ty_vs _mods) enumAnn ->
          let loc = getLocation enumAnn in
          case Data.List.find ((identName variant ==) . identName . variantIdentifier) ty_vs of
            Nothing -> throwError $ annotateError (getLocation (identAnnotation variant)) (EEnumVariantNotFound (identName enumId) (identName variant))
            Just (EnumVariant _ resolvedTys _) ->
              let ps = map SAST.terminaType resolvedTys
                  (psLen , asLen ) = (length ps, length args) in
              if psLen == asLen
              then
                 flip (SAST.EnumVariantInitializer (topLevelRefIdent id_ty) (memberRefIdent (identName id_ty) variant)) (buildExpAnn pann (TEnum (identName id_ty)))
                  <$> zipWithM (\(ty, position) e ->
                    -- | A parameter of a constant is itself a constant.
                    catchError (typeAssignmentExpression (partTy expected_type ty) typeObj e) (\err -> case getError err of
                      EMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EEnumVariantParamTypeMismatch (identName enumId, loc) ((identName variant), position, ty) actualTy)
                      EAssignmentExprMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EEnumVariantParamTypeMismatch (identName enumId, loc) ((identName variant), position, ty) actualTy)
                      _ -> throwError err)) (zip ps [0 :: Integer ..]) args
              else if psLen < asLen
              then throwError $ annotateError (getLocation pann) (EEnumVariantExtraParams (identName enumId, loc) ((identName variant), ps) (fromIntegral asLen))
              else throwError $ annotateError (getLocation pann) (EEnumVariantMissingParams (identName enumId, loc) ((identName variant), ps) (fromIntegral asLen))
         ;
        _ -> throwError $ annotateError Internal EExpectedEnumType
      }
    _ -> throwError $ annotateError (getLocation pann) EEnumVariantInitializerInvalidUse
typeAssignmentExpression expectedType typeObj (ArrayInitializer iexp size pann) = do
-- | TArray Initialization
  case withoutConst expectedType of
    TArray ts _ -> do
      -- | We do not need to catch any error, since it will be correctly handler
      -- by the recursive call to |typeAssignmentExpression|. An element of a
      -- constant is itself a constant.
      typed_init <- typeAssignmentExpression (partTy expectedType ts) typeObj iexp
      typed_init_size <- typeExpression (Just (TConstSubtype TUSize)) typeObj size
      -- We will check the size of the array when we are performing the const propagation.
      return $ SAST.ArrayInitializer typed_init typed_init_size (buildExpAnn pann (TArray ts typed_init_size))
    ts -> throwError $ annotateError (getLocation pann) (EArrayInitializerNotArray ts)
typeAssignmentExpression expectedType typeObj (ArrayExprListInitializer exprs pann) = do
  case withoutConst expectedType of
    TArray ts _s -> do
      -- | An element of a constant is itself a constant.
      typed_exprs <- mapM (\e ->
        catchError (typeAssignmentExpression (partTy expectedType ts) typeObj e) (\err -> case getError err of
          EMismatch _ ty -> throwError $ annotateError (getLocation (getAnnotation e)) (EArrayExprListInitializerExprTypeMismatch ts ty)
          EAssignmentExprMismatch _ ty -> throwError $ annotateError (getLocation (getAnnotation e)) (EArrayExprListInitializerExprTypeMismatch ts ty)
          _ -> throwError err)) exprs
      -- We will check the size of the array when we are performing the const propagation.
      -- The size of the expression list initializer will be the number of its elements
      let typed_init_size = SAST.Literal 
            (SAST.I (TInteger (fromIntegral $ length typed_exprs) DecRepr) 
              (Just (internalResolvedType (TConstSubtype TUSize)))) (buildExpAnn pann (TConstSubtype TUSize)) 
      return $ SAST.ArrayExprListInitializer typed_exprs (buildExpAnn pann (TArray ts typed_init_size))
    ts -> throwError $ annotateError (getLocation pann) (EArrayExprListInitializerNotArray ts)
typeAssignmentExpression expectedType typeObj (MonadicVariantInitializer vexp anns) =
  case withoutConst expectedType of
    TOption ts -> do
      case vexp of
        None -> return $ SAST.MonadicVariantInitializer None (buildExpAnn anns (TOption ts))
        Some e -> do
          typed_e <-
            catchError (typeAssignmentExpression (paramTy ts) typeObj e) (\err -> case getError err of
                  EMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch ts actualTy)
                  EAssignmentExprMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch ts actualTy)
                  _ -> throwError err)
          return $ SAST.MonadicVariantInitializer (Some typed_e) (buildExpAnn anns (TOption ts))
        Ok _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForOption "Ok")
        Error _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForOption "Error")
        Success -> throwError $ annotateError (getLocation anns) (EInvalidVariantForOption "Success")
        Failure _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForOption "Failure")
    TResult tsOk tsError -> do
      case vexp of
        Ok e -> do
          typed_e <- 
            catchError (typeAssignmentExpression (paramTy tsOk) typeObj e) (\err -> case getError err of
                  EMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch tsOk actualTy)
                  EAssignmentExprMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch tsOk actualTy)
                  _ -> throwError err)
          return $ SAST.MonadicVariantInitializer (Ok typed_e) (buildExpAnn anns (TResult tsOk tsError))
        Error e -> do
          typed_e <- 
            catchError (typeAssignmentExpression (paramTy tsError) typeObj e) (\err -> case getError err of
                  EMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch tsError actualTy)
                  EAssignmentExprMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch tsError actualTy)
                  _ -> throwError err)
          return $ SAST.MonadicVariantInitializer (Error typed_e) (buildExpAnn anns (TResult tsOk tsError))
        Success -> throwError $ annotateError (getLocation anns) (EInvalidVariantForResult "Success")
        Failure _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForResult "Failure")
        None -> throwError $ annotateError (getLocation anns) (EInvalidVariantForResult "None")
        Some _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForResult "Some")
    TStatus ts -> do
      case vexp of
        Success -> return $ SAST.MonadicVariantInitializer Success (buildExpAnn anns (TStatus ts))
        Failure e -> do
          typed_e <-
            catchError (typeAssignmentExpression (paramTy ts) typeObj e) (\err -> case getError err of
                  EMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch ts actualTy)
                  EAssignmentExprMismatch _ actualTy -> throwError $ annotateError (getLocation (getAnnotation e)) (EMonadicVariantParameterTypeMismatch ts actualTy)
                  _ -> throwError err)
          return $ SAST.MonadicVariantInitializer (Failure typed_e) (buildExpAnn anns (TStatus ts))
        None -> throwError $ annotateError (getLocation anns) (EInvalidVariantForStatus "None")
        Some _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForStatus "Some")
        Ok _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForStatus "Ok")
        Error _ -> throwError $ annotateError (getLocation anns) (EInvalidVariantForStatus "Error")
    _ -> throwError $ annotateError (getLocation anns) EMonadicVariantInitializerInvalidUse
  where
    -- | The value inside a constant Option, Result or Status is itself a
    -- constant.
    paramTy = partTy expectedType
typeAssignmentExpression expectedType _typeObj (StringInitializer value pann) = do
-- | TArray Initialization
  case withoutConst expectedType of
    TArray TChar _ -> do
      -- We will check the size of the array when we are performing the const propagation.
      -- The size of the expression list initializer will be the number of its elements
      let typed_init_size = 
            SAST.Literal (SAST.I (TInteger (fromIntegral $ length value) DecRepr) (Just (internalResolvedType (TConstSubtype TUSize))))
                (buildExpAnn pann (TConstSubtype TUSize))
      return $ SAST.StringInitializer value (buildExpAnn pann (TArray TChar typed_init_size))
    ty -> throwError $ annotateError (getLocation pann) (EStringInitializerNotArrayOfChars ty)
typeAssignmentExpression expectedType@(TBoxSubtype _) typeObj expr = do
  catchMismatch (getLocation (getAnnotation expr)) (EAssignmentExprMismatch expectedType) (typeExpression (Just expectedType) typeObj expr)
typeAssignmentExpression expectedType typeObj expr = do
  let loc = getLocation (getAnnotation expr)
  typed_expr <- catchMismatch loc (EAssignmentExprMismatch expectedType) (typeExpression (Just expectedType) typeObj expr)
  expr_type <- getExprType typed_expr
  catchExpectedCopy loc EInvalidAssignmentExprType (copyTyOrFail loc expr_type)
  return typed_expr

-- | Type a call to a global function, once the caller has looked the function
-- up and decided that the call may appear where it is.
typeFunctionCall ::
  Maybe (SAST.TerminaType SemanticAnn)
  -> Ident ParserAnn
  -> [SAST.Parameter SemanticAnn] -- ^ parameters of the function
  -> SAST.TerminaType SemanticAnn -- ^ return type of the function
  -> Location -- ^ where the function is declared
  -> [Expression ParserAnn] -- ^ arguments of the call
  -> ParserAnn
  -> SemanticMonad (SAST.Expression SemanticAnn)
typeFunctionCall expectedType callee ps retty funcLocation args ann = do
  let ident = identName callee
  let expAnn = buildExpAnnApp ann ps retty
      (psLen , asLen) = (length ps, length args)
  -- Check that the number of parameters are OK
  when (psLen < asLen) (throwError $ annotateError (getLocation ann) (EFunctionCallExtraArgs (ident, ps, funcLocation) (fromIntegral asLen)))
  when (psLen > asLen) (throwError $ annotateError (getLocation ann) (EFunctionCallMissingArgs (ident, ps, funcLocation) (fromIntegral asLen)))
  typed_args <- localScope $ zipWithM (\(p, idx) e -> catchMismatch (getLocation ann) (EFunctionCallArgTypeMismatch (ident, p, funcLocation) idx)
      (typeArgument (SAST.terminaType (paramType p)) e)) (zip ps [0 :: Integer ..]) args
  checkExpectedTy (getLocation ann) expectedType retty
  return $ SAST.FunctionCall (topLevelRefIdent callee) typed_args expAnn

-- | Function |typeExpression| takes an expression from the parser, traverse it
-- annotating each node with its type.
-- Since we are also creating new nodes (|Unbox| annotations), instead of just
-- traversing, we are actually /creating/ a new tree with implicit
-- constructions.
typeExpression ::
  -- | Expected type of the expression
  Maybe (SAST.TerminaType SemanticAnn) ->
  -- | Function used to type objects (depends on the scope)
  (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -- | Expression to type
  -> Expression ParserAnn
  -> SemanticMonad (SAST.Expression SemanticAnn)
-- Object access
typeExpression expectedType typeObj (AccessObject obj) = do
  case obj of 
    Name ident loc -> do
      -- | A name on its own is either the name of a constexpr or an object.
      -- The name of a constexpr keeps the type of its initializer.
      glb <- ST.gets global
      case M.lookup ident glb of
        Just (GlobalDeclaration (ConstExpr _ _ty expr _ _)) -> do
          exprType <- getExprType expr
          checkExpectedTy (getLocation loc) expectedType exprType
          return $ SAST.ConstExprName ident (buildExpAnn loc exprType)
        _ -> typeObjExpression
    _ -> typeObjExpression

  where

    typeObjExpression :: SemanticMonad (SAST.Expression SemanticAnn)
    typeObjExpression = do
      -- | Type the object
      typed_obj <- typeObj obj
      -- | Get the type of the object
      (_, obj_type) <- getObjType typed_obj
      case (expectedType, obj_type) of
        (Just (TBoxSubtype ts), TBoxSubtype ts') -> do
          -- If the type must match an expected type, then check it.
          sameTyOrError (getLocation $ getAnnotation obj) ts ts'
          return $ SAST.AccessObject typed_obj
        (Just ts, TBoxSubtype ts') -> do
          -- If the type must match an expected type, then check it.
          sameTyOrError (getLocation $ getAnnotation obj) ts ts'
          -- If we have an box and expect an unboxed type:
          return $ SAST.AccessObject (unBox typed_obj)
        (Just _, _) -> do
          checkExpectedTy (getLocation $ getAnnotation obj) expectedType obj_type
          return $ SAST.AccessObject typed_obj
        -- If we are requesting an object without an expected type, then we must
        -- be casting the result. Thus, we must return an unboxed object.
        (Nothing, TBoxSubtype _)->
          return $ SAST.AccessObject (unBox typed_obj)
        (Nothing, _) ->
          return $ SAST.AccessObject typed_obj
-- | Literals with an expected type.
typeExpression (Just (TConstSubtype expectedType)) typeObj (Literal c pann) = do
  typed_c <- typeConstant (getLocation pann) typeObj c
  -- | Call the function that checks that the constant is of the expected type.
  checkConstant (getLocation pann) expectedType typed_c
  return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype expectedType))
typeExpression (Just expectedType) typeObj (Literal c pann) = do
  typed_c <- typeConstant (getLocation pann) typeObj c
  -- | Call the function that checks that the constant is of the expected type.
  checkConstant (getLocation pann) expectedType typed_c
  return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype expectedType))
-- | Integer literals without an expected type but with a known type.
typeExpression Nothing typeObj (Literal c@(I _ (Just ts)) pann) = do
  typed_c <- typeConstant (getLocation pann) typeObj c
  typedTS <- SAST.terminaType <$> typeTypeSpecifier (getLocation pann) typeObj ts
  case typedTS of
    TConstSubtype ty -> do
      checkConstant (getLocation pann) ty typed_c
      return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype ty))
    ty -> do
      checkConstant (getLocation pann) ty typed_c
      return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype ty))
-- | Integer literals without an expected type and without a known type.
-- This is an error, since we cannot infer the type of the constant.
typeExpression Nothing _ (Literal (I tInt Nothing) pann) = do
  throwError $ annotateError (getLocation pann) $ EConstantWithoutKnownType (SAST.I tInt Nothing)
-- | Float literals without an expected type but with a known type.
typeExpression Nothing typeObj (Literal c@(F _ (Just ts)) pann) = do
  typed_c <- typeConstant (getLocation pann) typeObj c
  typedTS <- SAST.terminaType <$> typeTypeSpecifier (getLocation pann) typeObj ts
  case typedTS of
    TConstSubtype ty -> do
      checkConstant (getLocation pann) ty typed_c
      return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype ty))
    ty -> do
      checkConstant (getLocation pann) ty typed_c
      return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype ty))
-- | Float literals without an expected type and without a known type.
-- This is an error, since we cannot infer the type of the constant.
typeExpression Nothing _ (Literal (F tFloat Nothing) pann) = do
  throwError $ annotateError (getLocation pann) $ EConstantWithoutKnownType (SAST.F tFloat Nothing)
-- | Boolean literals without an expected type.
typeExpression Nothing typeObj (Literal c@(B {}) pann) = do
  typed_c <- typeConstant (getLocation pann) typeObj c
  return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype TBool))
-- | Character literals without an expected type.
typeExpression Nothing typeObj (Literal c@(C {}) pann) = do
  typed_c <- typeConstant (getLocation pann) typeObj c
  return $ SAST.Literal typed_c (buildExpAnn pann (TConstSubtype TChar))
typeExpression Nothing typeObj (Literal c@Null pann) = do
  typed_c <- typeConstant (getLocation pann) typeObj c
  return $ SAST.Literal typed_c (buildExpAnn pann TUnit)
typeExpression expectedType typeObj (Casting e nts pann) = do
  nresolved_ty <- typeTypeSpecifier (getLocation pann) typeObj nts
  let nty = SAST.terminaType nresolved_ty
  -- | Casting Expressions.
  typed_exp <- typeExpression Nothing typeObj e
  type_exp <- getExprType typed_exp
  unless (casteableTys type_exp nty) (throwError (annotateError (getLocation pann) $ ENotCasteable type_exp nty))
  -- | The cast of a constant is a constant, so the expected type is checked
  -- against the type of the result and not against the type written.
  let result_ty =
        case (nty, type_exp) of
          (TConstSubtype _, TConstSubtype _) -> nty
          (_, TConstSubtype _) -> TConstSubtype nty
          (_, _) -> nty
  checkExpectedTy (getLocation pann) expectedType result_ty
  return (SAST.Casting typed_exp nresolved_ty (buildExpAnn pann result_ty))
typeExpression expectedType typeObj (BinOp op le re pann) = do

  case op of
    Addition -> sameArithType
    Subtraction -> sameArithType
    Multiplication -> sameArithType
    Division -> sameArithType
    Modulo -> sameIntType
    BitwiseLeftShift -> leftNumRightPosType
    BitwiseRightShift -> leftNumRightPosType
    RelationalEqual -> sameEquatableTyBool
    RelationalNotEqual -> sameEquatableTyBool
    RelationalLT -> sameNumTyBool arithTy
    RelationalLTE -> sameNumTyBool arithTy
    RelationalGT -> sameNumTyBool arithTy
    RelationalGTE -> sameNumTyBool arithTy
    BitwiseAnd -> samePosType
    BitwiseOr  -> samePosType
    BitwiseXor -> samePosType
    LogicalAnd -> sameBoolType
    LogicalOr  -> sameBoolType

  where

    -- | This helper function checks that the type of the lhs and the rhs is
    -- the same. It also applies a function to check that the type is valid.
    sameTypeExpressions ::
      (SAST.TerminaType SemanticAnn -> Bool)
      -- | Left hand side error constructor
      -> (SAST.TerminaType SemanticAnn -> Error)
      -- | Right hand side error constructor
      -> (SAST.TerminaType SemanticAnn -> Error)
      -- | Left hand side expression
      -> Expression ParserAnn
      -- | Right hand side expression
      -> Expression ParserAnn
      -- | Typed expressions
      -> SemanticMonad (SAST.TerminaType SemanticAnn, SAST.Expression SemanticAnn, SAST.Expression SemanticAnn)
    sameTypeExpressions isValid lerror rerror lnume rnume = do
      tyle <- catchError
        (typeExpression Nothing typeObj lnume)
        (\err -> case getError err of
          -- | If the type of the left hand side is unknown, then we must
          -- check the right hand side. This could be implemented in a more
          -- efficient way, but for now, we will check the right hand side and
          -- then check it again.
          EConstantWithoutKnownType _ -> do
            tyre <- typeExpression Nothing typeObj rnume
            tyre_ty <- getExprType tyre
            unless (isValid tyre_ty) (throwError $ annotateError (getLocation (getAnnotation rnume)) (rerror tyre_ty))
            catchMismatch (getLocation pann) (EBinOpTypeMismatch op tyre_ty) (typeExpression (Just tyre_ty) typeObj lnume)
          _ -> throwError err)
      tyle_ty <- getExprType tyle
      unless (isValid tyle_ty) (throwError $ annotateError (getLocation (getAnnotation lnume)) (lerror tyle_ty))
      case tyle_ty of
        TConstSubtype tyle_ty' -> do
          tyre <- catchMismatch (getLocation pann) (EBinOpTypeMismatch op tyle_ty') (typeExpression (Just tyle_ty') typeObj rnume)
          tyre_ty <- getExprType tyre
          case tyre_ty of
            TConstSubtype _ -> return (tyle_ty, tyle, tyre) 
            _ -> return (tyle_ty', tyle, tyre)
        _ -> do
          tyre <- catchMismatch (getLocation pann) (EBinOpTypeMismatch op tyle_ty) (typeExpression (Just tyle_ty) typeObj rnume)
          return (tyle_ty, tyle, tyre)

    -- | This function checks the that the lhs and the rhs are both
    -- equal to the expected type (if any) and that the expected type is
    -- a numeric type. This function is used to check the
    -- binary expressions multiplication, division, addition and subtraction.
    -- | Specialization for + - * / : operands may be integer or float (arithTy).
    sameArithType :: SemanticMonad (SAST.Expression SemanticAnn)
    sameArithType = sameNumType arithTy
      EBinOpExpectedTypeNotArith EBinOpLeftTypeNotArith EBinOpRightTypeNotArith

    -- | Specialization for % : operands must be integer (intTy).
    sameIntType :: SemanticMonad (SAST.Expression SemanticAnn)
    sameIntType = sameNumType intTy
      EBinOpExpectedTypeNotInt EBinOpLeftTypeNotInt EBinOpRightTypeNotInt

    -- | Specialization for & | ^ : operands must be unsigned integer (posTy),
    -- since the value of a bitwise operation on a signed operand depends on
    -- its representation in C.
    samePosType :: SemanticMonad (SAST.Expression SemanticAnn)
    samePosType = sameNumType posTy
      EBinOpExpectedTypeNotPos EBinOpLeftTypeNotPos EBinOpRightTypeNotPos

    sameNumType :: (SAST.TerminaType SemanticAnn -> Bool)
      -> (Op -> SAST.TerminaType SemanticAnn -> Error) -- ^ error if the expected result type is invalid
      -> (Op -> SAST.TerminaType SemanticAnn -> Error) -- ^ error if the left operand type is invalid
      -> (Op -> SAST.TerminaType SemanticAnn -> Error) -- ^ error if the right operand type is invalid
      -> SemanticMonad (SAST.Expression SemanticAnn)
    sameNumType isValid eExpected eLeft eRight =
      case expectedType of
        ty@(Just (TConstSubtype ty')) -> do
          unless (isValid ty') (throwError $ annotateError (getLocation pann) (eExpected op ty'))
          tyle <- catchMismatch (getLocation $ getAnnotation le) (EBinOpExpectedTypeLeft op ty')
            (typeExpression ty typeObj le)
          tyre <- catchMismatch (getLocation $ getAnnotation re) (EBinOpExpectedTypeRight op ty')
            (typeExpression ty typeObj re)
          return $ SAST.BinOp op tyle tyre (buildExpAnn pann (TConstSubtype ty'))
        ty@(Just ty') -> do
          unless (isValid ty') (throwError $ annotateError (getLocation pann) (eExpected op ty'))
          tyle <- catchMismatch (getLocation $ getAnnotation le) (EBinOpExpectedTypeLeft op ty')
            (typeExpression ty typeObj le)
          tyre <- catchMismatch (getLocation $ getAnnotation re) (EBinOpExpectedTypeRight op ty')
            (typeExpression ty typeObj re)
          tyle_ty <- getExprType tyle
          tyre_ty <- getExprType tyre
          case (tyle_ty, tyre_ty) of
            (TConstSubtype _, TConstSubtype _) -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann (TConstSubtype ty'))
            (_, _) -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann ty')
        Nothing -> do
          (ty, tyle, tyre) <- sameTypeExpressions isValid (eLeft op) (eRight op) le re
          return $ SAST.BinOp op tyle tyre (buildExpAnn pann ty)

    -- | This function checks that the lhs is equal to the expected type (if any)
    -- and that both the lhs and the rhs are positive (i.e. unsigned) types,
    -- which they need not share. This function is used to check the binary
    -- expressions bitwise left shift and bitwise right shift.
    leftNumRightPosType :: SemanticMonad (SAST.Expression SemanticAnn)
    leftNumRightPosType = do
      tyre <- typeExpression Nothing typeObj re
      tyre_ty <- getExprType tyre
      unless (posTy tyre_ty) (throwError $ annotateError (getLocation pann) (EBinOpRightTypeNotPos op tyre_ty))
      case expectedType of
        ty@(Just ty'@(TConstSubtype _)) -> do
          unless (posTy ty') (throwError $ annotateError (getLocation pann) (EBinOpExpectedTypeNotPos op ty'))
          tyle <- catchMismatch (getLocation $ getAnnotation le) (EBinOpExpectedTypeLeft op ty')
            (typeExpression ty typeObj le)
          case tyre_ty of
            TConstSubtype _ -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann ty')
            _ -> throwError $ annotateError (getLocation (getAnnotation re)) EExpressionNotConstant
        ty@(Just ty') -> do
          unless (posTy ty') (throwError $ annotateError (getLocation pann) (EBinOpExpectedTypeNotPos op ty'))
          tyle <- catchMismatch (getLocation $ getAnnotation le) (EBinOpExpectedTypeLeft op ty')
            (typeExpression ty typeObj le)
          tyle_ty <- getExprType tyle
          case (tyle_ty, tyre_ty) of
            (TConstSubtype _, TConstSubtype _) -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann (TConstSubtype ty'))
            (_, _) -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann ty')
        Nothing -> do
          tyle <- typeExpression Nothing typeObj le
          tyle_ty <- getExprType tyle
          unless (posTy tyle_ty) (throwError $ annotateError (getLocation pann) (EBinOpLeftTypeNotPos op tyle_ty))
          return $ SAST.BinOp op tyle tyre (buildExpAnn pann tyle_ty)

    -- | This function checks that the lhs and the rhs are both of the same type and that the
    -- type is equatable. This function is used to check the binary expressions == and !=.
    sameEquatableTyBool :: SemanticMonad (SAST.Expression SemanticAnn)
    sameEquatableTyBool =
      case expectedType of
        Just ty | not (expectsBool ty) -> throwError $ annotateError (getLocation pann) (EBinOpExpectedTypeNotBool op ty)
        _ -> do
          (ty, tyle, tyre) <-
            sameTypeExpressions eqTy
              (EBinOpLeftTypeNotEq op) (EBinOpRightTypeNotEq op) le re
          case ty of
            TConstSubtype _ -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann (TConstSubtype TBool))
            _ -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann TBool)

    -- | This function checks that the lhs and the rhs are both of the same type and that the
    -- type is numeric. This function is used to check the binary expressions <, <=, > and >=.
    sameNumTyBool :: (SAST.TerminaType SemanticAnn -> Bool) -> SemanticMonad (SAST.Expression SemanticAnn)
    sameNumTyBool isValid =
      case expectedType of
        Just ty | not (expectsBool ty) -> throwError $ annotateError (getLocation pann) (EBinOpExpectedTypeNotBool op ty)
        _ -> do
          (ty, tyle, tyre) <-
            sameTypeExpressions isValid
              (EBinOpLeftTypeNotArith op) (EBinOpRightTypeNotArith op) le re
          case ty of
            TConstSubtype _ -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann (TConstSubtype TBool))
            _ -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann TBool)

    -- | This function checks that the lhs and the rhs are both of the same type and that the
    -- type is boolean. This function is used to check the binary expressions && and ||.
    sameBoolType :: SemanticMonad (SAST.Expression SemanticAnn)
    sameBoolType =
      case expectedType of
        Just ty | not (expectsBool ty) -> throwError $ annotateError (getLocation pann) (EBinOpExpectedTypeNotBool op ty)
        _ -> do
          tyle <- catchMismatch (getLocation pann) (EBinOpLeftTypeNotBool op) (typeExpression (Just TBool) typeObj le)
          tyre <- catchMismatch (getLocation pann) (EBinOpRightTypeNotBool op) (typeExpression (Just TBool) typeObj re)
          tyle_ty <- getExprType tyle
          tyre_ty <- getExprType tyre
          case (tyle_ty, tyre_ty) of
            (TConstSubtype _, TConstSubtype _) -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann (TConstSubtype TBool))
            _ -> return $ SAST.BinOp op tyle tyre (buildExpAnn pann TBool)

    -- | A comparison or a logical operation gives a bool, or a const bool when
    -- it initializes a constant.
    expectsBool :: SAST.TerminaType SemanticAnn -> Bool
    expectsBool = boolTy . withoutConst
typeExpression expectedType typeObj (ReferenceExpression refKind rhs_e pann) =
  case rhs_e of
    PAST.ArraySlice obj lower upper _anns -> do
      typed_obj <- typeObj obj
      checkPackedMemberReference (getLocation pann) typed_obj
      checkFixedLocationReference (getLocation pann) typed_obj
      (obj_ak, obj_ty) <- getObjType typed_obj
      typed_lower <- catchMismatch (getLocation $ getAnnotation lower) EArraySliceLowerBoundNotUSize (typeExpression (Just TUSize) typeRHSObject lower)
      typed_upper <- catchMismatch (getLocation $ getAnnotation upper) EArraySliceUpperBoundNotUSize (typeExpression (Just TUSize) typeRHSObject upper)
      case withoutConst obj_ty of
        TArray ty _ -> sliceOf typed_obj obj_ak ty typed_lower typed_upper
        -- | A reference to an array is dereferenced, as when it is indexed.
        TReference ref_ak arrTy@(TArray ty _) ->
          sliceOf (SAST.Dereference typed_obj (buildExpAnnObj (getAnnotation obj) ref_ak arrTy)) ref_ak ty typed_lower typed_upper
        ty -> throwError $ annotateError (getLocation pann) (EInvalidArrayIndexing ty)
    _ -> do
      -- | Type object
      typed_obj <- typeObj rhs_e
      checkPackedMemberReference (getLocation pann) typed_obj
      checkFixedLocationReference (getLocation pann) typed_obj
      -- | Get the type of the object
      (obj_ak, obj_type) <- getObjType typed_obj
      case obj_type of
        -- | If the object is of a box subtype, then the reference will be to an object of
        -- the base type. Objects of a box subtype are always immutable, BUT a reference
        -- to an object of a box subtype can be mutable. Thus, we do not need to check
        -- the access kind of the object.
        TBoxSubtype ty -> do
          -- | Check that the expected type is the same as the base type.  
          checkExpectedTy (getLocation pann) expectedType (TReference refKind ty)
          return (SAST.ReferenceExpression refKind typed_obj (buildExpAnn pann (TReference refKind ty)))
        _ -> do
          -- | Check if the we are allowed to create that kind of reference from the object
          checkReferenceAccessKind typed_obj obj_ak
          checkExpectedTy (getLocation pann) expectedType (TReference refKind obj_type)
          return (SAST.ReferenceExpression refKind typed_obj (buildExpAnn pann (TReference refKind obj_type)))

  where 

    evalArraySizeExpr :: SAST.Expression SemanticAnn -> SemanticMonad (SAST.Expression SemanticAnn)
    evalArraySizeExpr expr@(SAST.AccessObject (SAST.Name ident' _)) = do
      glb <- ST.gets global
      case M.lookup ident' glb of
        Just (GlobalDeclaration (ConstExpr _ _ty cexpr _ _)) -> do
          cExprType <- getExprType cexpr
          case cExprType of
            TConstSubtype TUSize -> return cexpr
            ty -> throwError $ annotateError Internal (EInvalidConstExprType ty)
        _ -> return expr
    evalArraySizeExpr expr = return expr

    -- | A writable reference to an object writes it.
    checkReferenceAccessKind :: SAST.Object SemanticAnn -> AccessKind -> SemanticMonad ()
    checkReferenceAccessKind obj obj_ak =
      case (obj_ak, writable refKind) of
        (Immutable, True) -> throwError $ annotateError (getLocation pann) EMutableReferenceToImmutable
        (Private, True) -> throwError $ annotateError (getLocation pann) EMutableReferenceToPrivate
        (_, True) -> markWriteOf obj
        _ -> return ()

    -- | A reference to the part of an array object with elements of the type.
    sliceOf :: SAST.Object SemanticAnn -> AccessKind -> SAST.TerminaType SemanticAnn
      -> SAST.Expression SemanticAnn -> SAST.Expression SemanticAnn
      -> SemanticMonad (SAST.Expression SemanticAnn)
    sliceOf arrObj obj_ak ty typed_lower typed_upper = do
      checkReferenceAccessKind arrObj obj_ak
      case expectedType of
        Just (TReference ak (TArray ts rawSize)) -> do
          unless (sameTy ty ts) (throwError $ annotateError (getLocation pann) $ EMismatch ts ty)
          expectedSize <- evalArraySizeExpr rawSize
          return (SAST.ArraySliceExpression refKind arrObj typed_lower typed_upper (buildExpAnn pann (TReference ak (TArray ts expectedSize))))
        Just ety -> throwError $ annotateError (getLocation pann) $ EMismatch (TReference refKind ty) ety
        _ -> throwError $ annotateError (getLocation pann) ESliceInvalidUse

---------------------------------------
-- | Function Expression.  A tradicional function call
typeExpression expectedType _ (FunctionCall ident args ann) = do
  (ps, retty, mode, funcLocation) <- getFunctionTy (getLocation (identAnnotation ident)) (identName ident)
  -- | A call that never comes back has no value, and the statement that
  -- makes it is the only place it may appear (see typeNoReturnCall)
  when (mode == NoReturn) $
    throwError $ annotateError (getLocation ann) (ENoReturnCallInExpression ((identName ident), funcLocation))
  typeFunctionCall expectedType ident ps retty funcLocation args ann

----------------------------------------
typeExpression expectedType typeObj (MemberFunctionCall obj ident args ann) = do
  obj_typed <- typeObj obj
  (ak, obj_ty) <- getObjType obj_typed
  ((ps, typed_args), fty) <- typeMemberFunctionCall ann ak obj_ty ident args
  checkExpectedTy (getLocation ann) expectedType fty
  return $ SAST.MemberFunctionCall obj_typed (memberRefIdent (memberOwner obj_ty) ident) typed_args (buildExpAnnApp ann ps fty)
typeExpression expectedType typeObj (DerefMemberFunctionCall obj ident args ann) = do
  obj_typed <- typeObj obj
  (_, obj_ty) <- getObjType obj_typed
  case obj_ty of
    TReference ak rTy -> do
      -- NOTE: We have reused the code from MemberFunctionCall, but we must take into
      -- account that, for the time being, when we are accessing a member function through
      -- a reference, the object (self) can only be of a user-defined class type. There
      -- cannot be references to ports.
      ((ps, typed_args), fty) <- typeMemberFunctionCall ann ak rTy ident args
      checkExpectedTy (getLocation ann) expectedType fty
      return $ SAST.DerefMemberFunctionCall obj_typed (memberRefIdent (memberOwner rTy) ident) typed_args (buildExpAnnApp ann ps fty)
    ty -> throwError $ annotateError (getLocation ann) $ EDereferenceInvalidType ty
typeExpression expectedType typeObj (IsEnumVariantExpression value id_ty variant_id pann) = do
  (value_typed, obj_ty, test_ty) <- typeTestedValue typeObj value
  lhs_decl <- case obj_ty of
    TEnum lhs_id -> do
      unless (lhs_id == (identName id_ty)) (throwError $ annotateError (getLocation pann) (EIsVariantEnumTypeMismatch lhs_id (identName id_ty)))
      getEnumTy (getLocation (identAnnotation id_ty)) (identName id_ty)
    _ -> throwError $ annotateError (getLocation pann) (EIsVariantInvalidType obj_ty)
  case lhs_decl of
    TypeDefinition (Enum lhs_enum ty_vs _mods) _ ->
      case Data.List.find ((identName variant_id ==) . identName . variantIdentifier) ty_vs of
        Just (EnumVariant {}) -> do
          checkExpectedTy (getLocation pann) expectedType test_ty
          return $ SAST.IsEnumVariantExpression value_typed (topLevelRefIdent id_ty) (memberRefIdent (identName id_ty) variant_id) (buildExpAnn pann test_ty)
        Nothing -> throwError $ annotateError (getLocation (identAnnotation variant_id)) (EEnumVariantNotFound (identName lhs_enum) (identName variant_id))
    _ -> throwError $ annotateError Internal EExpectedEnumType
typeExpression expectedType typeObj (IsMonadicVariantExpression value variant_id pann) = do
  case variant_id of
    NoneLabel -> typeOptionVariant
    SomeLabel -> typeOptionVariant
    SuccessLabel -> typeStatusVariant
    FailureLabel -> typeStatusVariant
    OkLabel -> typeResultVariant
    ErrorLabel -> typeResultVariant
  
  where 

    typeOptionVariant :: SemanticMonad (SAST.Expression SemanticAnn)
    typeOptionVariant = do
      (value_typed, obj_ty, test_ty) <- typeTestedValue typeObj value
      case obj_ty of
        (TOption {}) -> do
          checkExpectedTy (getLocation pann) expectedType test_ty
          return $ SAST.IsMonadicVariantExpression value_typed variant_id (buildExpAnn pann test_ty)
        _ -> throwError $ annotateError (getLocation pann) (EIsOptionVariantInvalidType obj_ty)

    typeStatusVariant :: SemanticMonad (SAST.Expression SemanticAnn)
    typeStatusVariant = do
      (value_typed, obj_ty, test_ty) <- typeTestedValue typeObj value
      case obj_ty of
        (TStatus {}) -> do
          checkExpectedTy (getLocation pann) expectedType test_ty
          return $ SAST.IsMonadicVariantExpression value_typed variant_id (buildExpAnn pann test_ty)
        _ -> throwError $ annotateError (getLocation pann) (EIsStatusVariantInvalidType obj_ty)

    typeResultVariant :: SemanticMonad (SAST.Expression SemanticAnn)
    typeResultVariant = do
      (value_typed, obj_ty, test_ty) <- typeTestedValue typeObj value
      case obj_ty of
        (TResult {}) -> do
          checkExpectedTy (getLocation pann) expectedType test_ty
          return $ SAST.IsMonadicVariantExpression value_typed variant_id (buildExpAnn pann test_ty)
        _ -> throwError $ annotateError (getLocation pann) (EIsResultVariantInvalidType obj_ty)

typeExpression _ _ (StructInitializer _ _ pann) = throwError $ annotateError (getLocation pann) EStructInitializerInvalidUse
typeExpression _ _ (ArrayInitializer _ _ pann) = throwError $ annotateError (getLocation pann) EArrayInitializerInvalidUse
typeExpression _ _ (ArrayExprListInitializer _ pann) = throwError $ annotateError (getLocation pann) EArrayExprListInitializerInvalidUse
typeExpression _ _ (MonadicVariantInitializer _ pann) = throwError $ annotateError (getLocation pann) EMonadicVariantInitializerInvalidUse
typeExpression _ _ (EnumVariantInitializer _ _ _ pann) = throwError $ annotateError (getLocation pann) EEnumVariantInitializerInvalidUse
typeExpression _ _ (StringInitializer _ pann) = throwError $ annotateError (getLocation pann) EStringInitializerInvalidUse

typeFieldAssignment
  :: (SAST.TerminaType SemanticAnn, Location)
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> SAST.FieldDefinition SemanticAnn
  -> FieldAssignment ParserAnn
  -> SemanticMonad (SAST.FieldAssignment SemanticAnn)
typeFieldAssignment tyDef typeObj (FieldDefinition _ (SAST.ResolvedType fty _) _) (FieldValueAssignment faid faexp pann) =
    flip (SAST.FieldValueAssignment (memberRefIdent (memberOwner (fst tyDef)) faid)) (buildExpAnn pann fty) <$> typeAssignmentExpression fty typeObj faexp
typeFieldAssignment tyDef typeObj (FieldDefinition fid (SAST.ResolvedType fty _) _) (FieldAddressAssignment faid addr pann) =
    case fty of
      TFixedLocation _ -> 
        flip (SAST.FieldAddressAssignment (memberRefIdent (memberOwner (fst tyDef)) faid)) (buildExpAnn pann fty) <$> typeAssignmentExpression TUSize typeObj addr
      ty -> throwError $ annotateError (getLocation (identAnnotation faid)) (EFieldNotFixedLocation (identName fid) ty)
typeFieldAssignment tyDef _ (FieldDefinition fid (SAST.ResolvedType fty _) _) (FieldPortConnection InboundPortConnection pid sid pann) =
    globalObjectType <$> getGlobalEntry (getLocation (identAnnotation sid)) (identName sid) >>=
    \gentry ->
    case fty of
      TSinkPort ty action -> do
        (targetKind, targetCls) <- case tyDef of
          (TGlobal kind clsId, _) -> return (kind, clsId)
          _ -> throwError $ annotateError Internal EExpectedClassType
        case gentry of
          Just ets@(TGlobal EmitterClass clsId) -> do
            checkEmitterDataType (getLocation pann) clsId ty
            checkEmitterTargetClass (getLocation pann) clsId targetKind targetCls
            return $ SAST.FieldPortConnection InboundPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildSinkPortConnAnn pann ets action)
          -- | An emitter of a unit test takes the place of any emitter
          Just ets@(TTestEmitter ty') -> do
            catchMismatch (getLocation pann) (ETestComponentConnectionTypeMismatch (identName sid) fty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection InboundPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildSinkPortConnAnn pann ets action)
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ ESinkPortConnectionInvalidGlobal (identName sid)
      TInPort ty action  ->
        case gentry of
          Just cts@(TMsgQueue ty' _) -> do
            catchMismatch (getLocation pann) (EInboundPortConnectionMsgQueueTypeMismatch (identName sid) ty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection InboundPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildInPortConnAnn pann cts action)
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EInboundPortConnectionInvalidObject (identName sid)
      ty -> throwError $ annotateError (getLocation (identAnnotation pid)) (EFieldNotSinkOrInboundPort (identName fid) ty)

typeFieldAssignment tyDef _ (FieldDefinition fid (SAST.ResolvedType fty _) _) (FieldPortConnection OutboundPortConnection pid sid pann) =
    globalObjectType <$> getGlobalEntry (getLocation (identAnnotation sid)) (identName sid) >>=
    \gentry ->
    case fty of
      TOutPort ty ->
        case gentry of
          Just cts@(TMsgQueue ty' _) -> do
            catchMismatch (getLocation pann) (EOutboundPortConnectionMsgQueueTypeMismatch (identName sid) ty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection OutboundPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildOutPortConnAnn pann cts)
          -- | A channel of a unit test, which a case reads
          Just cts@(TTestChannel ty' _) -> do
            catchMismatch (getLocation pann) (ETestComponentConnectionTypeMismatch (identName sid) fty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection OutboundPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildOutPortConnAnn pann cts)
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EOutboundPortConnectionInvalidGlobal (identName sid)
      ty -> throwError $ annotateError (getLocation (identAnnotation pid)) (EFieldNotOutboundPort (identName fid) ty)
typeFieldAssignment tyDef _ (FieldDefinition fid (SAST.ResolvedType fty _) fann) (FieldPortConnection AccessPortConnection pid sid pann) =
    globalObjectType <$> getGlobalEntry (getLocation (identAnnotation sid)) (identName sid) >>=
    \gentry ->
    case fty of
      TAccessPort (TAllocator ty) ->
        case gentry of
          Just (TPool ty' _) -> do
            catchMismatch (getLocation pann) (EAllocatorPortConnectionPoolTypeMismatch (identName sid) ty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildPoolConnAnn pann ty)
          -- | A pool of a unit test is reached as any pool
          Just (TTestPool ty' _) -> do
            catchMismatch (getLocation pann) (EAllocatorPortConnectionPoolTypeMismatch (identName sid) ty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildTestPoolConnAnn pann ty)
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EAllocatorPortConnectionInvalidGlobal (identName sid)
      TAccessPort (TAtomicAccess ty) ->
        case gentry of
          Just (TAtomic ty') -> do
            catchMismatch (getLocation pann) (EAtomicConnectionTypeMismatch ty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildAtomicConnAnn pann ty)
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EAtomicAccessPortConnectionInvalidGlobal (identName sid)
      TAccessPort (TAtomicArrayAccess ty portSize) ->
        case gentry of
          Just (TAtomicArray ty' glbSize) -> do
            catchMismatch (getLocation pann) (EAtomicArrayConnectionTypeMismatch ty) (sameTyOrError (getLocation pann) ty ty')
            -- We will check the size of the atomic array when we are performing the const propagation.
            return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildAtomicArrayConnAnn pann ty portSize glbSize)
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EAtomicArrayAccessPortConnectionInvalidGlobal (identName sid)
      TAccessPort (TDequeAccess ty) ->
        case gentry of
          Just (TDeque ty' _) -> do
            catchMismatch (getLocation pann) (EDequeAccessPortConnectionDequeTypeMismatch (identName sid) ty) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildDequeConnAnn pann ty)
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EDequeAccessPortConnectionInvalidGlobal (identName sid)
      -- | The access of a case to the emitters and the channels of a unit
      -- test, which provide the built-in procedures of the port
      TAccessPort accessTy@(TTestEmitterAccess ty) ->
        case gentry of
          Just ets@(TTestEmitter ty') -> do
            catchMismatch (getLocation pann) (ETestComponentConnectionTypeMismatch (identName sid) accessTy) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid)
              (buildAccessPortConnAnn pann accessTy ets [ProcedureSeman "fire" [builtinParameter "value" ty] []])
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ ETestComponentConnectionInvalidGlobal (identName sid) accessTy
      TAccessPort accessTy@(TTestChannelAccess ty) ->
        case gentry of
          Just cts@(TTestChannel ty' _) -> do
            catchMismatch (getLocation pann) (ETestComponentConnectionTypeMismatch (identName sid) accessTy) (sameTyOrError (getLocation pann) ty ty')
            return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid)
              (buildAccessPortConnAnn pann accessTy cts (
                ProcedureSeman "pending" [builtinParameter "n" (TReference Out TUSize)] []
                -- | take needs a type other than unit, and discard one other than a box
                : [ ProcedureSeman "take" [builtinParameter "msg" (TReference Out (TOption ty))] []
                  | case ty of { TUnit -> False; _ -> True } ]
                ++ [ ProcedureSeman "discard" [] [] | case ty of { TBoxSubtype _ -> False; _ -> True } ]))
          _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ ETestComponentConnectionInvalidGlobal (identName sid) accessTy
      TAccessPort ifaceTy@(TInterface _ iface) -> do
        -- | Get the interface definition
        getGlobalTypeDef (getLocation pann) iface >>=
          \case {
            TypeDefinition (Interface _ _ extends members _) _ -> (do
              -- Collect the procedures of the interface
              extendedMembers <- concat <$> traverse (fmap M.elems . collectInterfaceProcedures (getLocation pann)) (map identName extends)
              let procs = [ProcedureSeman (identName procid) params ms | (InterfaceProcedure _ak procid params ms _) <- members ++ extendedMembers]
              -- Check that the resource provides the interface
              (rts, provided) <- providedInterfaces gentry
              case Data.List.find (iface ==) provided of
                Just _ ->
                  case fann of
                    (SemanticAnn (FSem (AccessPortField usedProcs)) _) ->
                      let filteredProcs = filter (\(ProcedureSeman procid _ _) -> M.member procid usedProcs) procs in
                      return $ SAST.FieldPortConnection AccessPortConnection (memberRefIdent (memberOwner (fst tyDef)) pid) (topLevelRefIdent sid) (buildAccessPortConnAnn pann ifaceTy rts filteredProcs)
                    _ -> error "Invalid annotation for field"
                _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EAccessPortConnectionInterfaceNotProvided (identName sid) iface
            );
            _ -> throwError $ annotateError Internal EExpectedInterfaceType
          }
      ty -> throwError $ annotateError (getLocation (identAnnotation pid)) (EFieldNotAccessPort (identName fid) ty)

  where

    -- | The type of a global that an access port to an interface can reach,
    -- and the interfaces it provides, extended ones included
    providedInterfaces gentry =
      case gentry of
        Just rts@(TGlobal ResourceClass clsId) ->
          getGlobalTypeDef (getLocation pann) clsId >>=
          \case {
              TypeDefinition (Class _ _ _ provides _) _ -> (do
                extendedProvides <- concat <$> traverse (collectExtendedInterfaces (getLocation pann)) (map identName provides)
                return (rts, map identName provides ++ extendedProvides));
              _ -> throwError $ annotateError Internal EExpectedInterfaceType
          }
        -- | A pool of a unit test provides TestPoolAccess
        Just pts@(TTestPool {}) -> return (pts, ["TestPoolAccess"])
        _ -> throwError $ annotateError (getLocation (identAnnotation sid)) $ EAccessPortConnectionInvalidGlobal (identName sid)

typeFieldAssignments
  :: Location -> (SAST.TerminaType SemanticAnn, Location)
  -> (Object ParserAnn -> SemanticMonad (SAST.Object SemanticAnn))
  -> [SAST.FieldDefinition SemanticAnn]
  -> [FieldAssignment ParserAnn]
  -> SemanticMonad [SAST.FieldAssignment SemanticAnn]
typeFieldAssignments faLoc tyDef typeObj fds fas =
  case unknown of
    firstUnknown : _ -> unknownError firstUnknown (map identName unknown)
    [] ->
      if null missing then
        checkSortedFields sorted_fds sorted_fas []
      else
        tError (EFieldValueAssignmentMissingFields tyDef missing)
  where
    tError = throwError . annotateError faLoc
    -- | The unknown fields are reported at the first of their names
    unknownError :: Ident ParserAnn -> [Identifier] -> SemanticMonad a
    unknownError ident names =
      throwError $ annotateError (getLocation (identAnnotation ident)) (EFieldValueAssignmentUnknownFields tyDef names)
    fieldName = identName . fieldIdentifier
    assignedIdent = \case {
      FieldValueAssignment fid _ _ -> fid;
      FieldAddressAssignment fid _ _ -> fid;
      FieldPortConnection _ fid _ _ -> fid;
    }
    getFid = identName . assignedIdent
    -- A misspelt field is both unknown and missing, and is reported as unknown
    unknown = filter ((`notElem` map fieldName fds) . identName) (map assignedIdent fas)
    missing = filter (`notElem` map getFid fas) (map fieldName fds)
    sorted_fds = Data.List.sortOn fieldName fds
    sorted_fas = Data.List.sortOn getFid fas
    -- Same length monadic Zipwith
    checkSortedFields [] [] xs = return $ reverse xs
    checkSortedFields [] es@(e : _) _ = unknownError (assignedIdent e) (fmap getFid es)
    checkSortedFields ms [] _ = tError (EFieldValueAssignmentMissingFields tyDef (fmap fieldName ms))
    checkSortedFields (d:ds) (a:as) acc =
      if fieldName d == getFid a then
        typeFieldAssignment tyDef typeObj d a >>= checkSortedFields ds as . (:acc)
      else
        throwError $ annotateError faLoc (EFieldValueAssignmentMissingFields tyDef [fieldName d])
