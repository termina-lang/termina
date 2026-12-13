module Semantic.TypeChecking.TypeDefinition where

-- Termina Ast and Utils
import Utils.Annotations
import Parser.AST as PAST
import Core.Utils
import Semantic.Utils

-- Top Sort
import qualified Data.Map.Strict as M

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

import Utils.Graph

----------------------------------------
-- Libaries and stuff

import qualified Data.List  (map)
import Data.Maybe

import Parser.Types
import Utils.Monad
import Semantic.TypeChecking.Statement
import Semantic.TypeChecking.Expression
import Semantic.Modifiers (Declaration(..))
import qualified Data.Set as S
import qualified Data.List as L

typeProcedureParameter :: Location -> Parameter ParserAnn -> SemanticMonad (SAST.Parameter SemanticAnn)
typeProcedureParameter loc (Parameter ident ts pann) = do
  ty <- typeTypeSpecifier loc typeRHSObject ts
  let procParam = SAST.Parameter (binderIdent ident) ty (buildExpAnn pann (SAST.terminaType ty))
  checkProcedureParameterType loc procParam
  return procParam

typeViewerParameter :: Location -> Parameter ParserAnn -> SemanticMonad (SAST.Parameter SemanticAnn)
typeViewerParameter loc (Parameter ident ts pann) = do
  ty <- typeTypeSpecifier loc typeRHSObject ts
  let param = SAST.Parameter (binderIdent ident) ty (buildExpAnn pann (SAST.terminaType ty))
  checkViewerParameterType loc param
  return param

typeParameter :: Location -> Parameter ParserAnn -> SemanticMonad (SAST.Parameter SemanticAnn)
typeParameter loc (Parameter ident ts pann) = do
  ty <- typeTypeSpecifier loc typeRHSObject ts
  let param = SAST.Parameter (binderIdent ident) ty (buildExpAnn pann (SAST.terminaType ty))
  checkParameterType loc param
  return param

typeActionParameter :: Location -> Parameter ParserAnn -> SemanticMonad (SAST.Parameter SemanticAnn)
typeActionParameter loc (Parameter ident ts pann) = do
  ty <- typeTypeSpecifier loc typeRHSObject ts
  let param = SAST.Parameter (binderIdent ident) ty (buildExpAnn pann (SAST.terminaType ty))
  checkActionParameterType loc param
  return param

-- | A field of a class. The action that an in or a sink port triggers is a
-- member of the class, so its name joins the names written in the type of the
-- port.
typeClassFieldDefinition ::
  Identifier
  -> S.Set Identifier
  -> ClassMember ParserAnn
  -> SemanticMonad (SAST.ClassMember SemanticAnn)
typeClassFieldDefinition clsId fldDependencies (ClassField (FieldDefinition fs_id fs_ts annCF)) = do
  checkReservedMemberName (getLocation annCF) (identName fs_id)
  fs_resolved_ty <- typeTypeSpecifier (getLocation annCF) typeGlobalObject fs_ts
  let fs_ty = SAST.terminaType fs_resolved_ty
  checkTerminaType (getLocation annCF) fs_ty
  classFieldTyorFail (getLocation annCF) fs_ty
  let actionIdents = case fs_ts of
        TSInPort _ action -> [memberRefIdent clsId action]
        TSSinkPort _ action -> [memberRefIdent clsId action]
        _ -> []
      fieldDef = SAST.FieldDefinition (binderIdent fs_id)
        (fs_resolved_ty { SAST.typeIdents = SAST.typeIdents fs_resolved_ty ++ actionIdents })
  case fs_ty of
    TAccessPort (TInterface _ iface) -> do
      procedures <- collectInterfaceProcedures (getLocation annCF) iface
      let usedProcedures = M.filterWithKey (\k _ -> S.member k fldDependencies) procedures
      return $ SAST.ClassField (fieldDef (buildAccessPortFieldAnn annCF usedProcedures))
    _ -> return $ SAST.ClassField (fieldDef (buildFieldAnn annCF))
typeClassFieldDefinition _ _ _ = error "Internal Error: not a field"

-- | Check that a name written in the extends of an interface or in the provides
-- of a class is an interface of the program, with the error at the name.
checkInterfaceName :: Ident ParserAnn -> SemanticMonad ()
checkInterfaceName (Ident iface pann) =
  catchError (getGlobalTypeDef loc iface)
    (\_ -> throwError $ annotateError loc (EInterfaceNotFound iface)) >>= \case
      TypeDefinition (Interface RegularInterface _ _ _ _) _ -> return ()
      TypeDefinition (Interface {}) _ -> throwError $ annotateError loc (ESystemInterfaceNotProvidable iface)
      _ -> throwError $ annotateError loc (EGlobalNotInterface iface)

  where

    loc = getLocation pann

-- Type definition
-- Here I am traversing lists serveral times, I prefer to be clear than
-- proficient for the time being.
typeTypeDefinition :: Location -> TypeDef ParserAnn -> SemanticMonad (SAST.TypeDef SemanticAnn)
-- Check Type definitions
typeTypeDefinition ann (Struct ident fs_ts mds_ts) = do
  -- Check every type is well-defined:
  -- Check that every field is well-defined
  fs_ty <- mapM typeFieldDefinition fs_ts
  -- Check field names are unique
  checkUniqueNames ann EStructDefNotUniqueField (Data.List.map (identName . fieldIdentifier) fs_ty)
  -- Type the modifiers
  mds_ty <- typeModifiers ann StructDeclaration typeGlobalObject mds_ts
  -- If everything is fine, return same struct
  return (SAST.Struct (binderIdent ident) fs_ty mds_ty)
typeTypeDefinition ann (Enum ident evs_ts mds_ts) = do
  -- Check the enum variants are well-defined
  evs_ty <- mapM (typeEnumVariant ann) evs_ts
  -- Check names are unique
  checkUniqueNames ann EEnumDefNotUniqueVariant (Data.List.map (identName . variantIdentifier) evs_ty)
  -- Type the modifiers
  mds_ty <- typeModifiers ann EnumDeclaration typeGlobalObject mds_ts
  -- If everything is fine, return the same definition.
  return (Enum (binderIdent ident) evs_ty mds_ty)
typeTypeDefinition ann (Interface RegularInterface ident extends members mds_ts) = do
  -- Check that every extended name is an interface
  mapM_ checkInterfaceName extends
  -- Check that there are no repeated extended interfaces
  checkNoDuplicatedExtendedInterfaces extends
  -- Check procedure names are unique
  checkUniqueNames ann
    EInterfaceNotUniqueProcedure
      (Data.List.map (\case InterfaceProcedure _ ifaceId _ _ _ -> (identName ifaceId)) members)
  -- Check that every procedure is well-defined
  procedures <- mapM typeInterfaceProcedure members
  -- Check that the name of the procedures is not repeated in the extended interfaces
  checkNoDuplicatedExtendedProcedures extends
  -- Type the modifiers
  mds_ty <- typeModifiers ann InterfaceDeclaration typeGlobalObject mds_ts
  -- If everything is fine, return the same definition.
  return (Interface RegularInterface (binderIdent ident) (map topLevelRefIdent extends) procedures mds_ty)

  where

    typeInterfaceProcedure :: InterfaceMember ParserAnn -> SemanticMonad (SAST.InterfaceMember SemanticAnn)
    typeInterfaceProcedure (InterfaceProcedure ak procId ps_ts mds_ts' annIP) = do
      checkReservedMemberName (getLocation annIP) (identName procId)
      ps_ty <- localScope $ do
          forM ps_ts (\param@(Parameter paramId _ pann) -> do
            typedParam <- typeProcedureParameter (getLocation annIP) param
            insertLocalImmutObj (getLocation pann) (identName paramId) (SAST.terminaType (paramType typedParam))
            return typedParam)
      mds_ty' <- typeModifiers ann ProcedureDeclaration typeGlobalObject mds_ts'
      return $ InterfaceProcedure ak (binderIdent procId) ps_ty mds_ty' (buildExpAnn annIP TUnit)
    
    -- | Checks that the procedures incorporated from the extended interfaces
    -- are not duplicated
    checkNoDuplicatedExtendedProcedures ::
      [Ident ParserAnn] -- Accumulator
      -> SemanticMonad ()
    checkNoDuplicatedExtendedProcedures [] = return ()
    checkNoDuplicatedExtendedProcedures ifaces = do
      -- | Collect the procedures of the extended interfaces. This function
      -- returns a map from the extended interfaces to their procedures.
      -- The function has already checked that there are no duplicated
      -- procedures in the extended interfaces.
      prevProcedures <- checkNoDuplicatedExtendedProcedures' M.empty ifaces
      -- | Now we have to check that the procedures of the current interface
      -- do not collide with the procedures of the extended interfaces.
      forM_ members $ \(InterfaceProcedure _ procId _ _ _) -> do
        forM_ (M.keys prevProcedures) $ \prevIface -> do
          let prevProcedueresMap = prevProcedures M.! prevIface
          case M.lookup (identName procId) prevProcedueresMap of
            Nothing -> return ()
            Just _ -> throwError $ annotateError (getLocation (identAnnotation procId)) (EInterfaceProcedurePreviouslyExtended (identName procId) prevIface)

      where

        checkNoDuplicatedExtendedProcedures' ::
          M.Map Identifier (M.Map Identifier (SAST.InterfaceMember SemanticAnn))
          -> [Ident ParserAnn]
          -> SemanticMonad (M.Map Identifier (M.Map Identifier (SAST.InterfaceMember SemanticAnn)))
        checkNoDuplicatedExtendedProcedures' acc [] = return acc
        checkNoDuplicatedExtendedProcedures' acc (Ident p pAnn : ps) = do
          -- Recursively check the rest of the interfaces
          accxs <- checkNoDuplicatedExtendedProcedures' acc ps
          -- Collect the procedures of the current extended interface, including
          -- the procedures of the extended interfaces of the current interface.
          extendedProcsMap <- collectInterfaceProcedures ann p
          forM_ (M.keys extendedProcsMap) $ \extendedProc -> do
            forM_ (M.keys accxs) $ \prevIface -> do
              let prevProcsMap = accxs M.! prevIface
              case M.lookup extendedProc prevProcsMap of
                Nothing -> return ()
                Just _ -> throwError $ annotateError (getLocation pAnn) (EInterfaceDuplicatedExtendedProcedure p prevIface extendedProc)
          return $ M.insert p extendedProcsMap accxs

    checkNoDuplicatedExtendedInterfaces ::
      [Ident ParserAnn] -- List of interfaces to check
      -> SemanticMonad ()
    checkNoDuplicatedExtendedInterfaces [] = return ()
    checkNoDuplicatedExtendedInterfaces ifaces =
      void $ checkNoDuplicatedExtendedInterfaces' M.empty ifaces

      where

        -- | The errors on an extended interface are given at the name that
        -- the extends of the interface writes
        checkNoDuplicatedExtendedInterfaces' ::
          M.Map Identifier (Maybe Identifier)
          -> [Ident ParserAnn] -- List of interfaces to check
          -> SemanticMonad (M.Map Identifier (Maybe Identifier))
        checkNoDuplicatedExtendedInterfaces' acc [] = return acc
        checkNoDuplicatedExtendedInterfaces' acc (Ident x xAnn : xs) = do
          accxs <- checkNoDuplicatedExtendedInterfaces' acc xs
          let xLoc = getLocation xAnn
          case M.lookup x accxs of
            Just (Just prevIface) -> throwError $ annotateError xLoc (EInterfacePreviouslyExtended x prevIface)
            Just Nothing -> throwError $ annotateError xLoc (EInterfaceDuplicatedExtendedIface x)
            Nothing -> do
              extendedIfaces <- collectExtendedInterfaces ann x
              foldM (\acc' extendedIface -> do
                case M.lookup extendedIface acc' of
                  Just (Just prevIface) -> throwError $ annotateError xLoc (EInterfacePreviouslyExtended extendedIface prevIface)
                  Just Nothing -> throwError $ annotateError xLoc (EInterfacePreviouslyExtended x extendedIface)
                  Nothing -> return $ M.insert extendedIface (Just x) acc') (M.insert x Nothing accxs) extendedIfaces

typeTypeDefinition _ (Interface SystemInterface ident _ _ _ ) = throwError $ annotateError Internal (ESystemInterfaceDefinition (identName ident))
typeTypeDefinition _ (Interface TestInterface ident _ _ _ ) = throwError $ annotateError Internal (ESystemInterfaceDefinition (identName ident))

typeTypeDefinition ann (Class kind ident members provides mds_ts) =
  when (kind == TestClass) (onlyInTest ann ("test class " ++ (identName ident))) >>
  foldM
    (\(fs, prcs, mths, vws, acts, cases) cl ->
        case cl of
          -- ClassFields
          fld@(ClassField {})  ->
              return (fld : fs, prcs, mths, vws, acts, cases) {-- do
              fs_ty <- typeTypeSpecifier annCF fs_ts
              checkTerminaType annCF fs_ty
              classFieldTyorFail annCF fs_ty
              let fieldDef = SAST.FieldDefinition fs_id fs_ty
              let checkFs = SAST.ClassField fieldDef (buildExpAnn annCF fs_ty)
              return (checkFs : fs, prcs, mths, vws, acts) --}
          -- Procedures
          prc@(ClassProcedure {}) ->
              return (fs, prc : prcs, mths, vws, acts, cases)
          -- Methods
          mth@(ClassMethod {}) ->
              return (fs, prcs, mth : mths, vws, acts, cases)
          -- Viewers
          view@(ClassViewer {}) ->
              return (fs, prcs, mths, view : vws, acts, cases)
          action@(ClassAction {}) ->
              return (fs, prcs, mths, vws , action : acts, cases)
          -- Cases of a test class
          testCase@(ClassCase {}) ->
              return (fs, prcs, mths, vws, acts, testCase : cases)
        )
    ([],[],[],[],[],[]) members
  >>= \(fls   -- Fields
       , prcs -- Procedures.
       , mths -- Methods
       , vws  -- Viewers
       , acts -- Actions
       , cases -- Cases
       -- introduce a semi-well formed type.
       ) ->
  do
  -- Now we can go function by function checking everything is well typed.
  ----------------------------------------
  -- Loop between methods, procedures and viewers.
  -- Assumption: dependencies are computes through `method g () {... self->f()
  -- ...}`, then `g > f`.
    let elements = prcs ++ mths ++ vws ++ acts ++ cases
    -- Dependencies emplying the assumption.
    let dependenciesMap =
          foldr selfDepClass M.empty elements
    let dependencies = fmap (
          M.foldrWithKey (\k v acc -> SelfDep k (getLocation (getAnnotation v)) : acc)
          []) dependenciesMap
    let fldDependenciesMap = foldr fieldDepClass M.empty elements

    ty_fls <- mapM (
      \case { 
        fld@(ClassField (FieldDefinition fid _ _)) -> 
          (case M.lookup (identName fid) fldDependenciesMap of
            Just s -> typeClassFieldDefinition (identName ident) s fld
            Nothing -> typeClassFieldDefinition (identName ident) S.empty fld);
        _ -> error "Internal Error: not a field";
      }) fls
    -- | Only a test class has cases
    unless (kind == TestClass) $
      case cases of
        (ClassCase _ caseId _ _ _) : _ ->
          throwError $ annotateError (getLocation (identAnnotation caseId)) (ECaseOutsideTestClass (identName ident, ann) (identName caseId))
        _ -> return ()
    -- | Only a test class reaches the clock and the components of a unit test
    unless (kind == TestClass) $
      forM_ ty_fls $ \case
        ClassField (FieldDefinition fid (SAST.ResolvedType fty@(TAccessPort accessTy) _) _)
          | testAccess accessTy -> throwError $ annotateError (getLocation (identAnnotation fid)) (ETestAccessOutsideTestClass (identName ident, ann) (identName fid) fty)
        _ -> return ()
    -- Check that every provided name is an interface
    mapM_ checkInterfaceName provides
    checkClassKind (getLocation (identAnnotation ident)) (identName ident) kind (ty_fls, prcs, acts, mths, vws, cases) provides

    -- Map from ClassNames to their definition (usefull after sorting by name and dep)
    let nameClassMap = M.fromList (map (\e -> (className e, e)) elements)
    mds_ty <- typeModifiers ann ClassDeclaration typeGlobalObject mds_ts
    -- Sort and see if there is a loop
    topSortOrder <- case topSort dependencies of
            -- Tell the user a loop is in the room
            Left (ELoop loop) -> throwError (annotateError (getLocation (identAnnotation ident)) (EClassLoop ((\(SelfDep member loc) -> (member, loc)) <$> loop)))
            Left (ENotFound (SelfDep dep _) parentId) -> do
              let parentDepsMap = fromJust $ M.lookup parentId dependenciesMap
              case fromJust $ M.lookup dep parentDepsMap of
                (MemberFunctionCall _obj mident _args _) -> throwError (annotateError (getLocation (identAnnotation mident)) (EMemberAccessNotFunction (identName mident)))
                (DerefMemberFunctionCall _obj mident _args _) -> throwError (annotateError (getLocation (identAnnotation mident)) (EMemberAccessNotFunction (identName mident)))
                _ -> error "Internal TopSort Error. This should not happen"
            -- Get the proper order of inclusion and get their definitions from names.
            Right order ->
              mapM
              (maybe
                (throwError (annotateError Internal EMissingIdentifier))
                return
                . (`M.lookup` nameClassMap)) order
  ----------------------------------------
  -- Type check in order, if a method is missing is because there is a loop.
    fnChecked <-
      foldM (\prevMembers newMember ->
        -- Intermediate Class type only containing fields, no self methods and
        -- previous (following the topsort order) to the current method.
        let clsType = Class kind (binderIdent ident)
                  -- Function |kClassMember| /erases/ body of methods.
                  -- When typing, we do not need them
                  (Data.List.map kClassMember (ty_fls ++ prevMembers))
                  (map topLevelRefIdent provides) mds_ty in
        localScope $ do
          insertGlobalTy ann clsType
          -- Now analyze new member.
          case newMember of
            -- Filtered Cases
            ClassField {} -> throwError (annotateError Internal EMalformedClassTyping)
            ClassProcedure ak mIdent ps_ts blk mann -> do
              -- We have checked the validity of the parameters when sorting the class members.
              (ps_ty, typed_bret) <- localScope $ do
                  insertLocalImmutObj (getLocation mann) "self" (TReference ak (TGlobal kind (identName ident)))
                  ps_ty <- forM ps_ts (\param@(Parameter paramId _ pann) -> do
                      typedParam <- typeProcedureParameter (getLocation mann) param
                      insertLocalImmutObj (getLocation pann) (identName paramId) (SAST.terminaType (paramType typedParam))
                      return typedParam)
                  typed_bret <- typeBlock Nothing blk
                  return (ps_ty, typed_bret)
              let newPrc = SAST.ClassProcedure ak (binderIdent mIdent) ps_ty typed_bret (buildExpAnn mann TUnit)
              return (newPrc : prevMembers)
            ClassMethod ak mIdent ps_ts mts mbody mann -> do
              mty <- mapM (typeTypeSpecifier (getLocation mann) typeGlobalObject >=>
                  (\ty -> checkReturnType (getLocation mann) (SAST.terminaType ty) >> return ty)) mts
              (ps_ty, typed_bret) <- localScope $ do 
                  insertLocalImmutObj (getLocation mann) "self" (TReference ak (TGlobal kind (identName ident)))
                  ps_ty <- forM ps_ts (\param@(Parameter paramId _ pann) -> do
                      typedParam <- typeParameter (getLocation mann) param
                      insertLocalImmutObj (getLocation pann) (identName paramId) (SAST.terminaType (paramType typedParam))
                      return typedParam)
                  typed_bret <- typeBlock (SAST.terminaType <$> mty) mbody
                  return (ps_ty, typed_bret)
              let newMth = SAST.ClassMethod ak (binderIdent mIdent) ps_ty mty typed_bret (buildExpAnn mann (maybe TUnit SAST.terminaType mty))
              return (newMth : prevMembers)
            ClassViewer mIdent ps_ts mts mbody mann -> do
              mty <- mapM (typeTypeSpecifier (getLocation mann) typeGlobalObject >=>
                  (\ty -> checkReturnType (getLocation mann) (SAST.terminaType ty) >> return ty)) mts
              (ps_ty, typed_bret) <- localScope $ do
                  insertLocalImmutObj (getLocation mann) "self" (TReference Immutable (TGlobal kind (identName ident)))
                  ps_ty <- forM ps_ts (\param@(Parameter paramId _ pann) -> do
                      typedParam <- typeViewerParameter (getLocation mann) param
                      insertLocalImmutObj (getLocation pann) (identName paramId) (SAST.terminaType (paramType typedParam))
                      return typedParam)
                  typed_bret <- typeBlock (SAST.terminaType <$> mty) mbody
                  return (ps_ty, typed_bret)
              let newVw = SAST.ClassViewer (binderIdent mIdent) ps_ty mty typed_bret (buildExpAnn mann (maybe TUnit SAST.terminaType mty))
              return (newVw : prevMembers)
            ClassAction ak mIdent param mbody mann -> do
              param_ty <- mapM (typeActionParameter (getLocation mann)) param
              typed_bret <- localScope $ do
                  insertLocalImmutObj (getLocation mann) "self" (TReference ak (TGlobal kind (identName ident)))
                  mapM_ (\p_ty -> insertLocalImmutObj (getLocation (paramAnnotation p_ty)) ((identName . paramIdentifier) p_ty) (SAST.terminaType (paramType p_ty))) param_ty
                  typeBlock Nothing mbody
              let newAct = SAST.ClassAction ak (binderIdent mIdent) param_ty typed_bret (buildExpAnn mann TUnit)
              return (newAct : prevMembers)
            -- | A case has no parameters, which checkClassKind has checked
            ClassCase ak cIdent _ps_ts cbody cann -> do
              typed_bret <- localScope $ do
                  insertLocalImmutObj (getLocation cann) "self" (TReference ak (TGlobal kind (identName ident)))
                  typeBlock Nothing cbody
              let newCase = SAST.ClassCase ak (binderIdent cIdent) [] typed_bret (buildExpAnn cann TUnit)
              return (newCase : prevMembers)
        ) [] topSortOrder
    -- Check that the sink and in ports are well defined, i.e., that the actions
    -- triggered by the ports are defined in the class.
    let ty_action_map = foldl (\accumulatedActions m ->
          case m of
              ClassAction _ act mparam _ actann  -> M.insert (identName act) (mparam, getLocation actann) accumulatedActions
              _ -> accumulatedActions) M.empty fnChecked
    mapM_ (checkTriggeredAction ty_action_map) ty_fls
      
    -- | Return the class with the methods, procedures, viewers and actions
    -- checked. The methods, procedures, viewers and actions are reverse-sorted
    -- to math the order of the topological sort (they are inserted in reverse
    -- order).
    return (SAST.Class kind (binderIdent ident) (ty_fls ++ reverse fnChecked) (map topLevelRefIdent provides) mds_ty)

  where 

    checkTriggeredAction :: M.Map Identifier (Maybe (SAST.Parameter SemanticAnn), Location)
      -> SAST.ClassMember SemanticAnn
      -> SemanticMonad ()
    checkTriggeredAction actions (SAST.ClassField (SAST.FieldDefinition _ (SAST.ResolvedType (TSinkPort port_ty act) idents) fann)) =
      case M.lookup act actions of
        Just (Just p, actloc) -> do
          let pty = SAST.terminaType (paramType p)
          catchMismatch (getLocation fann) (ESinkPortActionParamTypeMismatch (act, actloc) port_ty) $
          -- If the action is defined, check that the parameter type matches
            sameTyOrError (getLocation fann) port_ty pty
        Just (Nothing, actloc) -> do
          catchMismatch (getLocation fann) (ESinkPortActionParamTypeMismatch (act, actloc) port_ty) $
          -- If the action is defined, check that the parameter type matches
            sameTyOrError (getLocation fann) port_ty TUnit
        Nothing ->
          -- If the action is not defined, throw an error at its name
          actionLoc idents >>= \loc -> throwError $ annotateError loc (EUnknownAction act)

    checkTriggeredAction actions (SAST.ClassField (SAST.FieldDefinition _ (SAST.ResolvedType (TInPort port_ty act) idents) fann)) =
      case M.lookup act actions of
        Just (Just p, actloc) -> do
          let pty = SAST.terminaType (paramType p)
          catchMismatch (getLocation fann) (EInPortActionParamTypeMismatch (act, actloc) port_ty) $
          -- If the action is defined, check that the parameter type matches
            sameTyOrError (getLocation fann) port_ty pty
        Just (Nothing, actloc) -> do
          catchMismatch (getLocation fann) (EInPortActionParamTypeMismatch (act, actloc) port_ty) $
          -- If the action is defined, check that the parameter type matches
            sameTyOrError (getLocation fann) port_ty TUnit
        Nothing ->
          -- If the action is not defined, throw an error at its name
          actionLoc idents >>= \loc -> throwError $ annotateError loc (EUnknownAction act)
    checkTriggeredAction _ _ = return ()

    -- | The position of the action that a port triggers, which is the name of
    -- a member among the names written in the type of the port
    actionLoc :: [Ident SemanticAnn] -> SemanticMonad Location
    actionLoc idents =
      case [ getLocation identAnn | Ident _ identAnn@(SemanticAnn (ISem (MemberRef _)) _) <- idents ] of
        (loc : _) -> return loc
        [] -> throwError $ annotateError Internal EMalformedClassTyping

----------------------------------------
-- Field definition helpers.
typeFieldDefinition :: FieldDefinition ParserAnn -> SemanticMonad (SAST.FieldDefinition SemanticAnn)
typeFieldDefinition (FieldDefinition ident ts ann) = do
  checkReservedMemberName (getLocation ann) (identName ident)
  -- First we check its type is well-defined
  resolvedTy <- typeTypeSpecifier (getLocation ann) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation ann) ty
  -- and that it is simply (see simple types).
  structFieldTyOrFail (getLocation ann) ty
  return $ SAST.FieldDefinition (binderIdent ident) resolvedTy (buildFieldAnn ann)

-- Enum Variant definition helpers.
typeEnumVariant :: Location -> EnumVariant ParserAnn -> SemanticMonad (SAST.EnumVariant SemanticAnn)
typeEnumVariant loc (EnumVariant ident ps_ts ann) = do
  ptys <- mapM (
    \ts -> do
        resolvedTy <- typeTypeSpecifier loc typeGlobalObject ts
        enumParamTyOrFail loc (SAST.terminaType resolvedTy)
        return resolvedTy) ps_ts
  return $ SAST.EnumVariant (binderIdent ident) ptys (buildEnumVariantAnn ann)

checkMemberFunctionAccessKind :: Location -> ClassKind -> AccessKind -> Identifier -> SemanticMonad ()
checkMemberFunctionAccessKind loc clsKind ak ident = do
  case (clsKind, ak) of
    (TaskClass, Mutable) -> throwError $ annotateError loc (EMemberFunctionWithMutableSelfInTaskClass ident)
    (HandlerClass, Mutable) -> throwError $ annotateError loc (EMemberFunctionWithMutableSelfInHandlerClass ident)
    _ -> return ()

-- | The access types that only a test class declares: the interfaces of kind
-- TestInterface and the accesses to the components of a unit test
testAccess :: SAST.TerminaType SemanticAnn -> Bool
testAccess (SAST.TInterface TestInterface _) = True
testAccess (SAST.TTestEmitterAccess _) = True
testAccess (SAST.TTestChannelAccess _) = True
testAccess _ = False

checkClassKind :: Location
  -> Identifier -> ClassKind
  -> ([SAST.ClassMember SemanticAnn],
      [ClassMember ParserAnn],
      [ClassMember ParserAnn],
      [ClassMember ParserAnn],
      [ClassMember ParserAnn],
      [ClassMember ParserAnn])
  -> [Ident ParserAnn] -> SemanticMonad ()
-- | Resource class type checking
checkClassKind anns clsId ResourceClass (fs, prcs, acts, _methods, viewers, _cases) provides = do
  -- A resource must provide at least one interface
  when (null provides) (throwError $ annotateError anns (EResourceClassNoProvides clsId))
  -- Check that the provided interfaces are not duplicated
  checkNoDuplicateProvidedInterfaces provides
  -- A resource must not have any actions
  case acts of
    [] -> return ()
    (ClassAction _ actionId _ _ _):_  ->
        throwError $ annotateError (getLocation (identAnnotation actionId)) (EResourceClassAction (clsId, anns) (identName actionId))
    _ -> throwError (annotateError Internal EMalformedClassTyping)
  case viewers of
    [] -> return ()
    (ClassViewer viewerId _ _ _ _):_  ->
        throwError $ annotateError (getLocation (identAnnotation viewerId)) (EResourceClassViewer (clsId, anns) (identName viewerId))
    _ -> throwError (annotateError Internal EMalformedClassTyping)
  -- Check that the resource class does not define any in and out ports
  mapM_ (
    \case {
      ClassField (FieldDefinition fs_id fs_ty _) ->
        case SAST.terminaType fs_ty of
          TInPort _ _ -> throwError $ annotateError (getLocation (identAnnotation fs_id)) (EResourceClassInPort (clsId, anns) (identName fs_id))
          TOutPort _ -> throwError $ annotateError (getLocation (identAnnotation fs_id)) (EResourceClassOutPort (clsId, anns) (identName fs_id))
          _ -> return ()
      ;
      _ -> return ();
    }) fs
  -- Check that all the procedures are provided
  providedProcedures <- getProvidedProcedures provides
  let sorted_provided = L.sortOn (\(InterfaceProcedure _ procId _ _ _, _) -> procId) providedProcedures
  let sorted_prcs = L.sortOn (
        \case {
          (ClassProcedure _ prcId _ _ _) -> prcId;
          _ -> error "internal error: checkClassKind"
        }) prcs
  -- Check that all procedures are provided and that the parameters match
  checkSortedProcedures sorted_provided sorted_prcs

  where

    checkSortedProcedures :: [(SAST.InterfaceMember SemanticAnn, Identifier)] -> [ClassMember ParserAnn] -> SemanticMonad ()
    checkSortedProcedures [] [] = return ()
    checkSortedProcedures [] ((ClassProcedure _ prcId _ _ _):_) = throwError $ annotateError (getLocation (identAnnotation prcId)) (EProcedureNotFromProvidedInterfaces (clsId, anns) (identName prcId))
    checkSortedProcedures ((InterfaceProcedure _ procId _ _ _, ifaceId) : _) [] = throwError $ annotateError anns (EMissingProcedure ifaceId (identName procId))
    checkSortedProcedures ((InterfaceProcedure ak prcId ps _ procAnn, ifaceId) : ds) ((ClassProcedure ak' prcId' ps' _ _):as) =
      unless (identName prcId == identName prcId') (throwError $ annotateError anns (EMissingProcedure ifaceId (identName prcId))) >> do
      let loc = getLocation procAnn
      unless (ak == ak') (throwError $ annotateError (getLocation (identAnnotation prcId)) (EProcedureSelfAccessKindMismatch (ifaceId, (identName prcId), ak, loc) ak'))
      let psLen = length ps
          psLen' = length ps'
      when (psLen < psLen') (throwError $ annotateError (getLocation (identAnnotation prcId)) (EProcedureExtraParams (ifaceId, (identName prcId), map (SAST.terminaType . paramType) ps, loc) (fromIntegral psLen')))
      when (psLen > psLen') (throwError $ annotateError (getLocation (identAnnotation prcId)) (EProcedureMissingParams (ifaceId, (identName prcId), map (SAST.terminaType . paramType) ps, loc) (fromIntegral psLen')))
      localScope $ zipWithM_ (\(Parameter _ resolvedTy _) (Parameter pId ts pann) -> do
          let ty = SAST.terminaType resolvedTy
          ty' <- SAST.terminaType <$> typeTypeSpecifier loc typeRHSObject ts
          unless (sameTy ty ty') (throwError $ annotateError (getLocation (identAnnotation pId)) (EProcedureParamTypeMismatch (ifaceId, (identName prcId), ty, loc) ty'))
          insertLocalImmutObj (getLocation pann) (identName pId) ty'
        ) ps ps'
      checkSortedProcedures ds as
    checkSortedProcedures _ _ = throwError (annotateError Internal EMalformedClassTyping)

    getProvidedProcedures :: 
      [Ident ParserAnn] -- Accumulator
      -> SemanticMonad [(SAST.InterfaceMember SemanticAnn, Identifier)]
    getProvidedProcedures ifaces = do
      providedProceduresPerIfaceMap <- getProvidedProcedures' M.empty ifaces
      foldM (\acc ifaceId -> do
        let proceduresMap = providedProceduresPerIfaceMap M.! ifaceId
        return $ map (, ifaceId) (M.elems proceduresMap) ++ acc) [] (M.keys providedProceduresPerIfaceMap)

      where 

        getProvidedProcedures' :: 
          M.Map Identifier (M.Map Identifier (SAST.InterfaceMember SemanticAnn))
          -> [Ident ParserAnn]
          -> SemanticMonad (M.Map Identifier (M.Map Identifier (SAST.InterfaceMember SemanticAnn)))
        getProvidedProcedures' acc [] = return acc
        getProvidedProcedures' acc (Ident x xAnn : xs) = do
          -- Recursively check the rest of the interfaces
          accxs <- getProvidedProcedures' acc xs
          -- Collect the procedures of the current extended interface
          providedProcsMap <- collectInterfaceProcedures anns x
          forM_ (M.keys providedProcsMap) $ \providedProc -> do
            forM_ (M.keys accxs) $ \prevIface -> do
              let prevProcsMap = accxs M.! prevIface
              case M.lookup providedProc prevProcsMap of
                Nothing -> return ()
                Just _ -> throwError $ annotateError (getLocation xAnn) (EResourceDuplicatedProvidedProcedure x prevIface providedProc)
          return $ M.insert x providedProcsMap accxs
    
    checkNoDuplicateProvidedInterfaces :: 
      [Ident ParserAnn] -- List of interfaces to check
      -> SemanticMonad ()
    checkNoDuplicateProvidedInterfaces [] = return ()
    checkNoDuplicateProvidedInterfaces ifaces = 
      void $ checkNoDuplicateProvidedInterfaces' M.empty ifaces 
      
      where 

        checkNoDuplicateProvidedInterfaces' :: 
          M.Map Identifier (Maybe Identifier)
          -> [Ident ParserAnn] -- List of interfaces to check
          -> SemanticMonad (M.Map Identifier (Maybe Identifier))
        checkNoDuplicateProvidedInterfaces' acc [] = return acc
        checkNoDuplicateProvidedInterfaces' acc (Ident x xAnn : xs) = do
          accxs <- checkNoDuplicateProvidedInterfaces' acc xs
          let xLoc = getLocation xAnn
          case M.lookup x accxs of
            Just (Just prevIface) -> throwError $ annotateError xLoc (EResourceInterfacePreviouslyExtended x prevIface)
            Just Nothing -> throwError $ annotateError xLoc (EResourceDuplicatedProvidedIface x)
            Nothing -> do
              extendedIfaces <- collectExtendedInterfaces anns x
              foldM (\acc' extendedIface -> do
                case M.lookup extendedIface acc' of
                  Just (Just prevIface) -> throwError $ annotateError xLoc (EResourceInterfacePreviouslyExtended extendedIface prevIface)
                  Just Nothing -> throwError $ annotateError xLoc (EResourceInterfacePreviouslyExtended x extendedIface)
                  Nothing -> return $ M.insert extendedIface (Just x) acc') (M.insert x Nothing accxs) extendedIfaces

checkClassKind anns clsId TaskClass (_fs, prcs, acts, methods, _viewers, _cases) provides = do
  -- A task must not provide any interface
  case provides of
    p : _ -> throwError $ annotateError (getLocation (identAnnotation p)) (ETaskClassProvides clsId)
    [] -> return ()
  -- A task must not implement any procedures
  case prcs of
    [] -> return ()
    (ClassProcedure _ procId _ _ _):_  ->
        throwError $ annotateError (getLocation (identAnnotation procId)) (ETaskClassProcedure (clsId, anns) (identName procId))
    _ -> throwError (annotateError Internal EMalformedClassTyping)
  case methods of
    [] -> return ()
    (ClassMethod _ methodId _ _ _ _):_  ->
        throwError $ annotateError (getLocation (identAnnotation methodId)) (ETaskClassMethod (clsId, anns) (identName methodId))
    _ -> throwError (annotateError Internal EMalformedClassTyping)
  -- A task must implement at least one action
  when (null acts) (throwError $ annotateError anns (ETaskClassNoActions clsId))
  mapM_ (\case {
    ClassAction ak ident _ _ _ -> checkMemberFunctionAccessKind (getLocation (identAnnotation ident)) TaskClass ak (identName ident);
    _ -> return ();
  }) acts
checkClassKind anns clsId HandlerClass (fs, prcs, acts, methods, _viewers, _cases) provides = do
  -- A handler must not provide any interface
  case provides of
    p : _ -> throwError $ annotateError (getLocation (identAnnotation p)) (EHandlerClassProvides clsId)
    [] -> return ()
  -- A handler must not implement any procedures
  case prcs of
    [] -> return ()
    (ClassProcedure _ procId _ _ _):_  ->
        throwError $ annotateError (getLocation (identAnnotation procId)) (EHandlerClassProcedure (clsId, anns) (identName procId))
    _ -> throwError (annotateError Internal EMalformedClassTyping)
  case methods of
    [] -> return ()
    (ClassMethod _ methodId _ _ _ _):_  ->
        throwError $ annotateError (getLocation (identAnnotation methodId)) (EHandlerClassMethod (clsId, anns) (identName methodId))
    _ -> throwError (annotateError Internal EMalformedClassTyping)
  -- A handler must implement only one action
  case acts of
    [] -> throwError $ annotateError anns (EHandlerClassNoAction clsId)
    [ClassAction _ _actionId _ _ _ann] -> return ()
    ClassAction _ prevActId _ _ _ : ClassAction _ otherActId _ _ _ : _  ->
        throwError $ annotateError (getLocation (identAnnotation otherActId)) (EHandlerClassMultipleActions clsId (getLocation (identAnnotation prevActId)))
    _ -> throwError (annotateError Internal EMalformedClassTyping)
  -- A handler must have one single sink port and cannot define any in ports
  checkHandlerPorts Nothing fs
  mapM_ (\case {
    ClassAction ak ident _ _ _ -> checkMemberFunctionAccessKind (getLocation (identAnnotation ident)) HandlerClass ak (identName ident);
    _ -> return ();
  }) acts

  where

    checkHandlerPorts :: Maybe Location -> [SAST.ClassMember SemanticAnn] -> SemanticMonad ()
    checkHandlerPorts Nothing [] = throwError $ annotateError anns (EHandlerClassNoSinkPort clsId)
    checkHandlerPorts (Just _) [] = return ()
    checkHandlerPorts prev (ClassField (FieldDefinition fs_id fs_ty _): xfs) =
      let loc = getLocation (identAnnotation fs_id) in
      case SAST.terminaType fs_ty of
        TSinkPort _ _ ->
          case prev of
            Nothing -> checkHandlerPorts (Just loc) xfs
            Just prevPort -> throwError $ annotateError loc (EHandlerClassMultipleSinkPorts clsId prevPort)
        TInPort _ _ -> throwError $ annotateError (getLocation (identAnnotation fs_id)) (EHandlerClassInPort (clsId, anns) (identName fs_id))
        _ -> checkHandlerPorts prev xfs
    checkHandlerPorts _ _ = throwError $ annotateError Internal EMalformedClassTyping

-- | A test class has ports, cases and private methods. It has no fields, so
-- that a case leaves nothing for the next one, and it has no actions,
-- procedures or viewers.
checkClassKind anns clsId TestClass (fs, prcs, acts, _methods, viewers, cases) provides = do
  case provides of
    p : _ -> throwError $ annotateError (getLocation (identAnnotation p)) (ETestClassProvides clsId)
    [] -> return ()
  mapM_ (
    \case {
      ClassField (FieldDefinition fs_id fs_ty _) ->
        case SAST.terminaType fs_ty of
          TAccessPort _ -> return ()
          TOutPort _ -> return ()
          TInPort _ _ -> throwError $ annotateError (getLocation (identAnnotation fs_id)) (ETestClassInputPort (clsId, anns) (identName fs_id))
          TSinkPort _ _ -> throwError $ annotateError (getLocation (identAnnotation fs_id)) (ETestClassInputPort (clsId, anns) (identName fs_id))
          _ -> throwError $ annotateError (getLocation (identAnnotation fs_id)) (ETestClassField (clsId, anns) (identName fs_id))
      ;
      _ -> return ();
    }) fs
  case acts of
    (ClassAction _ actionId _ _ _):_ ->
        throwError $ annotateError (getLocation (identAnnotation actionId)) (ETestClassMember (clsId, anns) (identName actionId))
    _ -> return ()
  case prcs of
    (ClassProcedure _ procId _ _ _):_ ->
        throwError $ annotateError (getLocation (identAnnotation procId)) (ETestClassMember (clsId, anns) (identName procId))
    _ -> return ()
  case viewers of
    (ClassViewer viewerId _ _ _ _):_ ->
        throwError $ annotateError (getLocation (identAnnotation viewerId)) (ETestClassMember (clsId, anns) (identName viewerId))
    _ -> return ()
  when (null cases) (throwError $ annotateError anns (ETestClassNoCases clsId))
  -- | A case takes self and nothing else
  mapM_ checkCase cases

  where

    checkCase :: ClassMember ParserAnn -> SemanticMonad ()
    checkCase (ClassCase _ak caseId ps _ _) =
      unless (null ps) (throwError $ annotateError (getLocation (identAnnotation caseId)) (ECaseParameters (identName caseId)))
    checkCase _ = throwError (annotateError Internal EMalformedClassTyping)

checkClassKind _anns _clsId _kind _members _provides = return ()
