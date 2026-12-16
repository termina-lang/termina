module Semantic.TypeChecking.Statement where

import Utils.Annotations
import Parser.AST as PAST
import Core.Utils

-- Top Sort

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
import Data.Maybe
import Parser.Types
import Semantic.TypeChecking.Expression
import qualified Data.Map.Strict as M

typeBlock :: Maybe (SAST.TerminaType SemanticAnn) -> Block ParserAnn -> SemanticMonad (SAST.Block SemanticAnn)
typeBlock rTy (Block stmts loc) = do
  compound <- mapM (typeStatement rTy) stmts
  return $ SAST.Block compound (buildStmtAnn loc)

-- | Type checking statements. We should do something about Break
-- Rules here are just environment control.
typeStatement :: Maybe (SAST.TerminaType SemanticAnn) -> Statement ParserAnn -> SemanticMonad (SAST.Statement SemanticAnn)
-- Declaration semantic analysis
typeStatement _retTy (DeclarationStmt lhs_id lhs_ak lhs_ts expr anns) = do
  lhs_resolved_type <- typeTypeSpecifier (getLocation anns) typeRHSObject lhs_ts
  let lhs_type = SAST.terminaType lhs_resolved_type
  -- Check type is alright
  checkTerminaType (getLocation anns) lhs_type
  -- Check if the type is a valid declaration type
  declTyOrFail (getLocation anns) lhs_type
  -- Expression and type must match. A deferred declaration has no initializer.
  ety <- mapM (typeAssignmentExpression lhs_type typeRHSObject) expr
  -- Insert object in the corresponding environment
  -- If the object is mutable, then we insert it in the local mutable environment
  -- otherwise we insert it in the read-only environment
  case lhs_ak of
    Mutable -> insertLocalMutObj (getLocation anns) (identName lhs_id) lhs_type
    Immutable -> insertLocalImmutObj (getLocation anns) (identName lhs_id) lhs_type
    -- | Only var and let declare an object
    _ -> throwError $ annotateError Internal (EInvalidObjectDeclaration (identName lhs_id))
  -- Return annotated declaration
  return (SAST.DeclarationStmt (binderIdent lhs_id) lhs_ak lhs_resolved_type ety (buildStmtAnn anns))
typeStatement _retTy (AssignmentStmt lhs_o rhs_expr anns) = do
  lhs_o_typed' <- typeLHSObject lhs_o
  (lhs_o_ak', lhs_o_type') <- getObjType lhs_o_typed'
  let (lhs_o_typed, lhs_o_ak, lhs_o_type) =
        maybe (lhs_o_typed', lhs_o_ak', lhs_o_type') (unBox lhs_o_typed', Mutable, ) (isBox lhs_o_type')
  unless (lhs_o_ak /= Immutable) (throwError $ annotateError (getLocation anns) EAssignmentToImmutable)
  markWriteOf lhs_o_typed
  -- | A value assigned to a fixed location has the type of the located object
  let lhs_value_type = case lhs_o_type of
        TFixedLocation ty -> ty
        ty -> ty
  rhs_expr_typed' <- typeAssignmentExpression lhs_value_type typeRHSObject rhs_expr
  type_rhs' <- getExprType rhs_expr_typed'
  rhs_expr_typed <- maybe (return rhs_expr_typed') (\_ -> unBoxExp rhs_expr_typed') (isBox type_rhs')
  ety <- mustBeTy lhs_value_type rhs_expr_typed
  return $ SAST.AssignmentStmt lhs_o_typed ety $ buildStmtAnn anns
typeStatement retTy (IfElseStmt condIf elifs condElse anns) = do
  -- | Check that if the statement defines an else-if branch, then it must have an otherwise branch
  when (not (null elifs) && isNothing condElse) (throwError $ annotateError (getLocation anns) EIfElseNoOtherwise)
  SAST.IfElseStmt
    -- | Check that the condition is a boolean expression
    <$> typeCondIf condIf
    <*> mapM typeCondElseIf elifs
    <*> mapM typeCondElse condElse
    <*> return (buildStmtAnn anns)
  where
    typeCondExpr :: Expression ParserAnn -> SemanticMonad (SAST.Expression SemanticAnn)
    typeCondExpr bExpr = catchError (typeExpression (Just TBool) typeRHSObject bExpr)
      (\err -> case getError err of
        EMismatch TBool ty -> throwError $ annotateError (getAnnotation err) $ EIfElseIfCondNotBool ty
        _ -> throwError err
      )

    typeCondIf :: CondIf ParserAnn -> SemanticMonad (SAST.CondIf SemanticAnn)
    typeCondIf (CondIf eC bIf ann') =
      SAST.CondIf
        <$> typeCondExpr eC
        <*> localScope (typeBlock retTy bIf)
        <*> return (buildStmtAnn ann')

    typeCondElseIf :: CondElseIf ParserAnn -> SemanticMonad (SAST.CondElseIf SemanticAnn)
    typeCondElseIf (CondElseIf cond blk ann') =
      SAST.CondElseIf
        <$> typeCondExpr cond
        <*> localScope (typeBlock retTy blk)
        <*> return (buildStmtAnn ann')

    typeCondElse :: CondElse ParserAnn -> SemanticMonad (SAST.CondElse SemanticAnn)
    typeCondElse (CondElse bEl ann') =
      SAST.CondElse
        <$> localScope (typeBlock retTy bEl)
        <*> return (buildStmtAnn ann')
-- Here we could implement some abstract interpretation analysis
typeStatement retTy (ForLoopStmt it_id it_ts from_expr to_expr mWhile body_stmt anns) = do
  it_resolved_ty <- typeTypeSpecifier (getLocation anns) typeRHSObject it_ts
  let it_ty = SAST.terminaType it_resolved_ty
  -- Check if the type of the iterator is a valid declaration type
  declTyOrFail (getLocation anns) it_ty
  -- Check the iterator is of integer type
  unless (intTy it_ty) (throwError $ annotateError (getLocation anns) (EForIteratorInvalidType it_ty))
  -- Both boundaries should have the same integer type and be a constant
  typed_fromexpr <- catchMismatch (getLocation (getAnnotation from_expr)) (EForLoopLowerBoundTypeMismatch (TConstSubtype it_ty))
    (typeExpression (Just (TConstSubtype it_ty)) typeRHSObject from_expr)
  typed_toexpr <- catchMismatch (getLocation (getAnnotation to_expr)) (EForLoopUpperBoundTypeMismatch (TConstSubtype it_ty))
    (typeExpression (Just (TConstSubtype it_ty)) typeRHSObject to_expr)
  SAST.ForLoopStmt (binderIdent it_id) it_resolved_ty typed_fromexpr typed_toexpr
    <$> (case mWhile of
              Nothing -> return Nothing
              Just whileC -> do
                  typed_whileC <- localScope $ do
                      insertLocalImmutObj (getLocation anns) (identName it_id) it_ty
                      typeExpression (Just TBool) typeRHSObject whileC
                  return (Just typed_whileC)
        )
    <*> localScope (insertLocalImmutObj (getLocation anns) (identName it_id) it_ty >> typeBlock retTy body_stmt)
    <*> return (buildStmtAnn anns)
-- | A call to a noreturn function can only appear as a statement of its own,
-- and its statement is marked so that lowering turns it into a NoReturnCall
-- block.
typeStatement _retTy (SingleExpStmt expr anns) = do
  let typeUnitExpression = case expr of
        FunctionCall ident args cann -> do
          (ps, retty, mode, funcLocation) <- getFunctionTy (getLocation (identAnnotation ident)) (identName ident)
          typed_call <- typeFunctionCall (Just TUnit) ident ps retty funcLocation args cann
          return (typed_call, if mode == NoReturn then buildNoReturnCallStmtAnn else buildStmtAnn)
        _ -> do
          typed_expr <- typeExpression (Just TUnit) typeRHSObject expr
          return (typed_expr, buildStmtAnn)
  (typed_expr, stmtAnn) <- catchError typeUnitExpression (
    \err -> case getError err of
      EMismatch ty _ -> throwError $ annotateError (getLocation anns) (ESingleExpressionTypeNotUnit ty)
      _ -> throwError err)
  return $ SAST.SingleExpStmt typed_expr (stmtAnn anns)
-- | Only the read of a fixed-location field, or of a part of one, is discarded
typeStatement _retTy (DiscardStmt expr anns) = do
  typed_expr <- typeExpression Nothing typeRHSObject expr
  isFixedLocationRead <- case typed_expr of
    SAST.AccessObject obj -> isJust <$> fixedLocationReference obj
    _ -> return False
  unless isFixedLocationRead $
    throwError $ annotateError (getLocation anns) EDiscardNotFixedLocationRead
  return $ SAST.DiscardStmt typed_expr (buildStmtAnn anns)
typeStatement retTy (MatchStmt matchE cases mDefaultCase ann) = do
  typed_matchE <- typeExpression Nothing typeRHSObject matchE
  -- | A constant is matched on as a value of its type.
  type_matchE <- withoutConst <$> getExprType typed_matchE
  -- Check for duplicate cases
  checkCaseDuplicates cases
  mTypedDefCase <- case mDefaultCase of
    Nothing -> return Nothing
    Just (DefaultCase bd ann') -> do
      typed_bd <- localScope $ typeBlock retTy bd
      return $ Just (SAST.DefaultCase typed_bd (buildStmtAnn ann'))
  case type_matchE of
    TEnum t -> getGlobalTypeDef (getLocation ann) t >>=
        \case {
          TypeDefinition (Enum ident flsDef _mods) enumAnn -> do
            let eloc = getLocation enumAnn
                flsDefIdents = identName . variantIdentifier <$> flsDef
                casesIdents = identName . matchIdentifier <$> cases
                variantMap = M.fromList (map (\variant@(EnumVariant vId _ _) -> (identName vId, variant)) flsDef)
                caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
            when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
              \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
            typedCases <- mapM (typeMatchCase (identName ident) eloc caseMap variantMap) casesIdents
            when (not total && (length flsDefIdents == length casesIdents)) $
              throwError $ annotateError (getLocation ann) EInvalidDefaultCase
            return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
          ;
          _ -> throwError $ annotateError Internal EExpectedEnumType
        }
    TReference refKind (TEnum t) -> getGlobalTypeDef (getLocation ann) t >>=
        \case {
          TypeDefinition (Enum ident flsDef _mods) enumAnn -> do
            let eloc = getLocation enumAnn
                flsDefIdents = identName . variantIdentifier <$> flsDef
                casesIdents = identName . matchIdentifier <$> cases
                -- | The parameters will now be refernces to the the actual objects
                -- inside the enum
                variantMap = M.fromList (
                  map (\(EnumVariant vId variantParams vann) ->
                    (identName vId, EnumVariant vId ((\(SAST.ResolvedType ty idents) -> SAST.ResolvedType (TReference refKind ty) idents) <$> variantParams) vann)) flsDef)
                caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
            when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
              \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
            typedCases <- localScope (moveExpression typed_matchE >> mapM (typeMatchCase (identName ident) eloc caseMap variantMap) casesIdents)
            when (not total && (length flsDefIdents == length casesIdents)) $
              throwError $ annotateError (getLocation ann) EInvalidDefaultCase
            return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
          ;
          _ -> throwError $ annotateError Internal EExpectedEnumType
        }
    TOption t -> do
      let flsDefIdents = ["None", "Some"]
          casesIdents = identName . matchIdentifier <$> cases
          variantMap = M.fromList [("None", internalVariant "None" []), ("Some", internalVariant "Some" [t])]
          caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
      when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
        \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
      typedCases <- mapM (typeMatchCase "Option" Internal caseMap variantMap) casesIdents
      when (not total && (length flsDefIdents == length casesIdents)) $
        throwError $ annotateError (getLocation ann) EInvalidDefaultCase
      return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
    TReference refKind (TOption t) -> do
      let flsDefIdents = ["None", "Some"]
          casesIdents = identName . matchIdentifier <$> cases
          variantMap = M.fromList [("None", internalVariant "None" []), ("Some", internalVariant "Some" [TReference refKind t])]
          caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
      when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
        \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
      typedCases <- localScope (moveExpression typed_matchE >> mapM (typeMatchCase "Option" Internal caseMap variantMap) casesIdents)
      when (not total && (length flsDefIdents == length casesIdents)) $
        throwError $ annotateError (getLocation ann) EInvalidDefaultCase
      return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
    TStatus t -> do
      let flsDefIdents = ["Success", "Failure"]
          casesIdents = identName . matchIdentifier <$> cases
          variantMap = M.fromList [("Success", internalVariant "Success" []), ("Failure", internalVariant "Failure" [t])]
          caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
      when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
        \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
      typedCases <- mapM (typeMatchCase "Status" Internal caseMap variantMap) casesIdents
      when (not total && (length flsDefIdents == length casesIdents)) $
        throwError $ annotateError (getLocation ann) EInvalidDefaultCase
      return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
    TReference refKind (TStatus t) -> do
      let flsDefIdents = ["Success", "Failure"]
          casesIdents = identName . matchIdentifier <$> cases
          variantMap = M.fromList [("Success", internalVariant "Success" []), ("Failure", internalVariant "Failure" [TReference refKind t])]
          caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
      when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
        \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
      typedCases <- localScope (moveExpression typed_matchE >> mapM (typeMatchCase "Status" Internal caseMap variantMap) casesIdents)
      when (not total && (length flsDefIdents == length casesIdents)) $
        throwError $ annotateError (getLocation ann) EInvalidDefaultCase
      return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
    TResult okTy errorTy -> do
      let flsDefIdents = ["Ok", "Error"]
          casesIdents = identName . matchIdentifier <$> cases
          variantMap = M.fromList [("Ok", internalVariant "Ok" [okTy]), ("Error", internalVariant "Error" [errorTy])]
          caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
      when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
        \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
      typedCases <- mapM (typeMatchCase "Result" Internal caseMap variantMap) casesIdents
      when (not total && (length flsDefIdents == length casesIdents)) $
        throwError $ annotateError (getLocation ann) EInvalidDefaultCase
      return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
    TReference refKind (TResult okTy errorTy) -> do
      let flsDefIdents = ["Ok", "Error"]
          casesIdents = identName . matchIdentifier <$> cases
          variantMap = M.fromList [("Ok", internalVariant "Ok" [TReference refKind okTy]), ("Error", internalVariant "Error" [TReference refKind errorTy])]
          caseMap = M.fromList (map (\c@(MatchCase i _ _ _) -> (identName i, c)) cases)
      when total (foldM (checkMissingCase caseMap) [] flsDefIdents >>=
        \case { [] -> return (); cs -> throwError $ annotateError (getLocation ann) (EMatchMissingCases cs); })
      typedCases <- localScope (moveExpression typed_matchE >> mapM (typeMatchCase "Result" Internal caseMap variantMap) casesIdents)
      when (not total && (length flsDefIdents == length casesIdents)) $
        throwError $ annotateError (getLocation ann) EInvalidDefaultCase
      return $ SAST.MatchStmt typed_matchE typedCases mTypedDefCase (buildStmtAnn ann)
    _ -> throwError $  annotateError (getLocation ann) $ EMatchInvalidType type_matchE

    where

      total = isNothing mDefaultCase


      moveExpression :: SAST.Expression SemanticAnn -> SemanticMonad ()
      moveExpression (SAST.ReferenceExpression _ obj eann) = moveObject (getLocation eann) obj
      moveExpression (SAST.AccessObject obj) = moveObject (getLocation . getAnnotation $ obj) obj
      moveExpression _ = throwError $ annotateError Internal EMatchCaseInternalError

      checkCaseDuplicates :: [MatchCase ParserAnn] -> SemanticMonad ()
      checkCaseDuplicates = foldM_ checkCaseDuplicates' M.empty

      checkCaseDuplicates' ::
        M.Map Identifier Location
        -> MatchCase ParserAnn
        -> SemanticMonad (M.Map Identifier Location)
      checkCaseDuplicates' acc (MatchCase (Ident i _) _ _ loc) =
        case M.lookup i acc of
          Nothing -> return $ M.insert i (getLocation loc) acc
          Just prevLoc -> throwError $ annotateError (getLocation loc) (EMatchCaseDuplicate i prevLoc)

      checkMissingCase ::
        M.Map Identifier a
        -> [Identifier]
        -> Identifier -> SemanticMonad [Identifier]
      checkMissingCase m acc i =
        case M.lookup i m of
          Nothing -> return $ i : acc
          Just _ -> return acc

      typeMatchCase :: Identifier -> Location -> M.Map Identifier (MatchCase ParserAnn)
        -> M.Map Identifier (SAST.EnumVariant SemanticAnn)
        -> Identifier -> SemanticMonad (SAST.MatchCase SemanticAnn)
      typeMatchCase enumId loc caseMap variantMap caseId =
        case M.lookup caseId variantMap of
          Nothing -> throwError $ annotateError (getLocation (identAnnotation (matchIdentifier c))) (EMatchCaseUnknownVariant caseId)
          Just (EnumVariant _ vData _) ->  typeMatchCase' c (map SAST.terminaType vData)

        where

          c = caseMap M.! caseId

          typeMatchCase' (MatchCase cIdent bVars bd mcann) tVars =
              let psLen = length tVars
                  asLen = length bVars
                  typedBVars = map binderIdent bVars in
              if psLen == asLen then
              flip (SAST.MatchCase (memberRefIdent enumId cIdent) typedBVars)
                  (buildStmtMatchCaseAnn (matchAnnotation c) tVars)
                  <$> localScope (
                        mapM_ (\(Ident ident bloc, tVar) -> insertLocalImmutObj (getLocation bloc) ident tVar)
                          (zip bVars tVars) >>
                        typeBlock retTy bd
                      )
              else if psLen < asLen
              then throwError $ annotateError (getLocation mcann) (EEnumVariantExtraParams (enumId, loc) ((identName cIdent), tVars) (fromIntegral asLen))
              else throwError $ annotateError (getLocation mcann) (EEnumVariantMissingParams (enumId, loc) ((identName cIdent), tVars) (fromIntegral asLen))

typeStatement rTy (ReturnStmt retExpression anns) =
  case (rTy, retExpression) of
    (Nothing, Nothing) -> return $ SAST.ReturnStmt Nothing (buildExpAnn anns TUnit)
    (Just ts, Just e) -> do
      typed_e <- catchMismatch (getLocation (getAnnotation e)) (EReturnValueTypeMismatch ts) (typeExpression (Just ts) typeRHSObject e)
      -- ReturnStmt (Just ety) . buildExpAnn anns <$> getExprType ety
      return $ SAST.ReturnStmt (Just typed_e) (buildExpAnn anns ts)
    (Just ty, Nothing) -> throwError $ annotateError (getLocation anns) $ EReturnValueExpected ty
    (Nothing, Just _) -> throwError $ annotateError (getLocation anns) EReturnValueNotUnit
typeStatement _ (ContinueStmt contE anns) =
  case contE of
    MemberFunctionCall obj ident args ann -> do
      obj_typed <- typeRHSObject obj
      (_, obj_ty) <- getObjType obj_typed
      ((ps, typed_args), fty) <- typeActionCall ann obj_ty ident args
      return $ SAST.ContinueStmt (SAST.MemberFunctionCall obj_typed (memberRefIdent (memberOwner obj_ty) ident) typed_args (buildExpAnnApp ann ps fty)) (buildStmtAnn anns)
    DerefMemberFunctionCall obj ident args ann -> do
      obj_typed <- typeRHSObject obj
      (_, obj_ty) <- getObjType obj_typed
      case obj_ty of
        TReference _ rTy -> do
          ((ps, typed_args), fty) <- typeActionCall ann rTy ident args
          return $ SAST.ContinueStmt (SAST.DerefMemberFunctionCall obj_typed (memberRefIdent (memberOwner rTy) ident) typed_args (buildExpAnnApp ann ps fty)) (buildStmtAnn anns)
        ty -> throwError $ annotateError (getLocation anns) $ EDereferenceInvalidType ty
    _ -> throwError $ annotateError (getLocation anns) EContinueInvalidExpression

  where

    typeActionCall ::
      ParserAnn
      -> SAST.TerminaType SemanticAnn -- ^ type of the object
      -> Ident ParserAnn -- ^ name of the action to be continued
      -> [Expression ParserAnn] -- ^ arguments
      -> SemanticMonad (([SAST.Parameter SemanticAnn], [SAST.Expression SemanticAnn]), SAST.TerminaType SemanticAnn)
    typeActionCall ann obj_ty (Ident ident identAnn) args =
      case obj_ty of
        TGlobal _ dident -> getGlobalTypeDef (getLocation ann) dident >>=
          \case{
            -- This case corresponds to a call to an inner method or viewer from the self object.
            TypeDefinition (Class _ _identTy cls _provides _mods) _ ->
              case findClassViewerOrMethod ident cls of
                Just _ -> throwError $ annotateError (getLocation identAnn) (EContinueInvalidMethodOrViewerCall ident)
                Nothing ->
                  case findClassAction ident cls of
                    Just (Just param@(Parameter _ ty _), SemanticAnn _ loc) ->
                        case args of
                          [arg] -> do
                            typed_arg <- typeExpression (Just (SAST.terminaType ty)) typeRHSObject arg
                            return (([param], [typed_arg]), TUnit)
                          [] -> throwError $ annotateError (getLocation ann) (EContinueActionMissingArgs (ident, getLocation loc))
                          _ -> throwError $ annotateError (getLocation ann) (EContinueActionExtraArgs (ident, [param], getLocation loc) (fromIntegral (length args)))
                    Just (Nothing, SemanticAnn _ loc) ->
                      case args of
                        [] -> return (([], []), TUnit)
                        _ -> throwError $ annotateError (getLocation ann) (EContinueActionExtraArgs (ident, [], getLocation loc) (fromIntegral (length args)))
                    -- This should not happen, since the expression has been 
                    -- type-checked before and the method should have been found.
                    _ -> throwError $ annotateError Internal EContinueActionNotFound
              ;
            -- Other user-defined types do not define methods (yet?)
            _ -> throwError $ annotateError Internal EExpectedClassType
          }
        _ -> throwError $ annotateError (getLocation ann) (EContinueInvalidMemberCall obj_ty)
typeStatement _retTy (RebootStmt anns) = return $ SAST.RebootStmt (buildStmtAnn anns)
