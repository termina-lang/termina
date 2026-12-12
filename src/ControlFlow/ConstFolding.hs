module ControlFlow.ConstFolding where

import Semantic.Types
import Control.Monad.Except
import ControlFlow.ConstFolding.Errors
import ControlFlow.ConstFolding.Monad
import Lowering.AST
import ControlFlow.Traversal (Rewriter(..), rewriteObject, rewriteExpression)
import Utils.Annotations
import Parser.Types (undocumented)
import qualified Control.Monad.State as ST
import qualified Data.Map as M
import ControlFlow.ConstFolding.Utils
import Control.Monad
import Configuration.Platform (maxTimerPeriodTicks)
import Core.Utils
import Command.Types
import Modules.Modules
import Elaboration.Obligations
    (CheckKind(..), Evidence(..), Obligation(..), objectChecks, expressionChecks, atomicIndexChecks)

-- | Takes down as holding the obligations of one kind among those of a node,
-- once the folding has checked them with the values of its constant operands.
proven :: CheckKind -> String -> [Obligation] -> ConstFoldMonad ()
proven kind reason obligations =
  ST.modify (\env -> env { constProofs = M.union (constProofs env) shown })

  where

    shown = M.fromList
      [ (oid, Evidence "constant" reason) | Obligation oid@(_, k) _ <- obligations, k == kind ]

-- | The folded initializer of the value that an `is` tests. Only a constant
-- object has one; a call is never constant.
testedInitializer :: Expression SemanticAnn -> ConstFoldMonad (Expression SemanticAnn)
testedInitializer (AccessObject obj) = constInitializerOf obj
testedInitializer _ = throwError $ annotateError Internal ENotConstant

-- | The folded initializer of a constant object: a named constant, or a field
-- or an element of one, reached down through the initializers. A name that
-- holds a value gives it as a literal of the type of the object.
constInitializerOf :: Object SemanticAnn -> ConstFoldMonad (Expression SemanticAnn)
constInitializerOf obj@(Name ident ann) = do
  globalEnv <- ST.gets constEnv
  case M.lookup ident globalEnv of
    Just (ConstValue value) -> do
      ty <- getObjType obj
      return $ Literal value (buildExpAnn (sourceOf ann) ty)
    Just (ConstInitializer initializer) -> return initializer
    Nothing -> throwError $ annotateError Internal (EUnknownIdentifier ident)
constInitializerOf (MemberAccess obj field _) = do
  initializer <- constInitializerOf obj
  case initializer of
    StructInitializer fields _ _ ->
      case [expr | FieldValueAssignment name expr _ <- fields, identName name == identName field] of
        [expr] -> return expr
        _ -> throwError $ annotateError Internal ENotConstant
    _ -> throwError $ annotateError Internal ENotConstant
constInitializerOf (ArrayIndexExpression obj index ann) = do
  initializer <- constInitializerOf obj
  indexValue <- evalConstExpression index
  case (initializer, indexValue) of
    (ArrayExprListInitializer elements _, I (TInteger i _) _) -> do
      inBounds (toInteger (length elements)) i
      return $ elements !! fromInteger i
    (ArrayInitializer value size _, I (TInteger i _) _) -> do
      sizeValue <- evalConstExpression size
      case sizeValue of
        I (TInteger n _) _ -> inBounds n i >> return value
        _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> throwError $ annotateError Internal ENotConstant

  where

    inBounds :: Integer -> Integer -> ConstFoldMonad ()
    inBounds size i =
      unless (0 <= i && i < size) $
        throwError $ annotateError (getLocation ann) (EArrayIndexOutOfBounds size i)
constInitializerOf _ = throwError $ annotateError Internal ENotConstant

evalConstObject :: Object SemanticAnn -> ConstFoldMonad (Lit SemanticAnn)
evalConstObject obj = do
  initializer <- constInitializerOf obj
  case initializer of
    Literal value _ -> return value
    _ -> throwError $ annotateError Internal ENotConstant

evalConstExpression :: Expression SemanticAnn -> ConstFoldMonad (Lit SemanticAnn)
evalConstExpression (AccessObject obj) = do
  evalConstObject obj
evalConstExpression (Literal c _) = return c
evalConstExpression (ConstExprName ident ann) =
  constExprValue ident ann >>= evalConstExpression
evalConstExpression expr@(BinOp op lhs rhs ann) = do
  lhs' <- evalConstExpression lhs
  rhs' <- evalConstExpression rhs
  ty <- getExprType expr
  plt <- ST.gets targetPlatform
  case (lhs', rhs') of
    (c1, c2) -> evalBinOp plt (getLocation ann) op c1 c2 ty
evalConstExpression (Casting expr' resolvedTy ann) = do
  constExpr <- evalConstExpression expr'
  plt <- ST.gets targetPlatform
  let ty = terminaType resolvedTy
  case constExpr of
    (I constValue@(TInteger i _) _) ->
      if intTy ty && not (memberIntCons plt i ty)
        then throwError $ annotateError (getLocation ann) (EConstIntegerOverflow i ty)
        else return $ I constValue (Just resolvedTy)
    _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
evalConstExpression (IsEnumVariantExpression value _ variant _) = do
  initializer <- testedInitializer value
  case initializer of
    EnumVariantInitializer _ held _ _ -> return $ B (held == variant)
    _ -> throwError $ annotateError Internal ENotConstant
evalConstExpression (IsMonadicVariantExpression value label _) = do
  initializer <- testedInitializer value
  case initializer of
    MonadicVariantInitializer held _ -> return $ B (holds label held)
    _ -> throwError $ annotateError Internal ENotConstant

  where

    holds NoneLabel None = True
    holds SomeLabel (Some _) = True
    holds OkLabel (Ok _) = True
    holds ErrorLabel (Error _) = True
    holds SuccessLabel Success = True
    holds FailureLabel (Failure _) = True
    holds _ _ = False
evalConstExpression _ = throwError $ annotateError Internal ENotConstant

-- | Evaluates a type. This basically only applies to arrays. The function
-- returns the same expression but with the types (i.e., the array sizes)
-- evaluated. A size it folds is a new constant at the given location, without
-- the documentation comment of the element whose type it is.
foldType :: Location -> TerminaType SemanticAnn -> ConstFoldMonad (TerminaType SemanticAnn)
foldType loc (TArray ty arraySize)= do
  arraySizeValue <- evalConstExpression arraySize
  ty' <- foldType loc ty
  return (TArray ty' (Literal arraySizeValue (buildExpAnn (undocumented loc) TUSize)))
foldType loc (TAtomicArray ty arraySize) = do
  arraySizeValue <- evalConstExpression arraySize
  return (TAtomicArray ty (Literal arraySizeValue (buildExpAnn (undocumented loc) TUSize)))
foldType loc (TDeque ty capacity) = do
  capacityValue <- evalConstExpression capacity
  return (TDeque ty (Literal capacityValue (buildExpAnn (undocumented loc) TUSize)))
foldType loc (TFixedLocation (TArray ty arraySize)) = do
  arraySizeValue <- evalConstExpression arraySize
  ty' <- foldType loc ty
  return (TFixedLocation (TArray ty' (Literal arraySizeValue (buildExpAnn (undocumented loc) TUSize))))
foldType loc (TConstSubtype ty) = TConstSubtype <$> foldType loc ty
foldType loc (TReference ak ty) = TReference ak <$> foldType loc ty
foldType _ ty = return ty

-- | A resolved type with the sizes of the type it denotes folded.
foldResolvedType :: Location -> ResolvedType SemanticAnn -> ConstFoldMonad (ResolvedType SemanticAnn)
foldResolvedType loc (ResolvedType ty idents) = (`ResolvedType` idents) <$> foldType loc ty

foldParam :: Location -> Parameter SemanticAnn -> ConstFoldMonad (Parameter SemanticAnn)
foldParam loc (Parameter name ty ann) =
  (\ty' -> Parameter name ty' ann) <$> foldResolvedType loc ty

foldInterfaceMember :: InterfaceMember SemanticAnn -> ConstFoldMonad (InterfaceMember SemanticAnn)
foldInterfaceMember (InterfaceProcedure ak procId params mods ann) = do
  params' <- mapM (foldParam (getLocation ann)) params
  ann' <- foldAnnotation ann
  return $ InterfaceProcedure ak procId params' mods ann'

foldAnnotation :: SemanticAnn -> ConstFoldMonad SemanticAnn
foldAnnotation (SemanticAnn (ESem (SimpleType ty)) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (ESem (SimpleType ty')) src
foldAnnotation (SemanticAnn (ESem (ObjectType ak ty)) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (ESem (ObjectType ak ty')) src
foldAnnotation (SemanticAnn (ESem (AccessPortObjType ak ty)) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (ESem (AccessPortObjType ak ty')) src
foldAnnotation (SemanticAnn (ESem (AppType params ty)) src) = do
  ty' <- foldType (getLocation src) ty
  params' <- mapM (foldParam (getLocation src)) params
  return $ SemanticAnn (ESem (AppType params' ty')) src
foldAnnotation ann@(SemanticAnn (FSem SimpleField) _) = return ann
foldAnnotation (SemanticAnn (FSem (AccessPortField ifaces)) src) = do
  ifaces' <- mapM foldInterfaceMember ifaces
  return $ SemanticAnn (FSem (AccessPortField ifaces')) src
foldAnnotation ann@(SemanticAnn (SSem SimpleStmt) _) = return ann
foldAnnotation ann@(SemanticAnn (SSem NoReturnCallStmt) _) = return ann
foldAnnotation (SemanticAnn (SSem (MatchCaseStmt tys)) src) = do
  tys' <- mapM (foldType (getLocation src)) tys
  return $ SemanticAnn (SSem (MatchCaseStmt tys')) src
foldAnnotation (SemanticAnn (SSem (PortConnection (APConn pty resTy procs))) src) = do
  pty' <- foldType (getLocation src) pty
  resTy' <- foldType (getLocation src) resTy
  procs' <- mapM (\(ProcedureSeman ident params mods) -> do
    params' <- mapM (foldParam (getLocation src)) params
    return $ ProcedureSeman ident params' mods) procs
  return $ SemanticAnn (SSem (PortConnection (APConn pty' resTy' procs'))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (APAtomicConn ty))) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (SSem (PortConnection (APAtomicConn ty'))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (APAtomicArrayConn ty arrSize arrPortSize))) src) = do
  ty' <- foldType (getLocation src) ty
  arraySizeValue <- evalConstExpression arrSize
  arrayPortSizeValue <- evalConstExpression arrPortSize
  let arrSizeConst = Literal arraySizeValue (buildExpAnn (undocumented (getLocation src)) TUSize)
      arrPortSizeValue = Literal arrayPortSizeValue (buildExpAnn (undocumented (getLocation src)) TUSize)
  return $ SemanticAnn (SSem (PortConnection (APAtomicArrayConn ty' arrSizeConst arrPortSizeValue))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (APPoolConn ty))) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (SSem (PortConnection (APPoolConn ty'))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (APTestPoolConn ty))) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (SSem (PortConnection (APTestPoolConn ty'))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (APDequeConn ty))) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (SSem (PortConnection (APDequeConn ty'))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (SPConn ty ident))) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (SSem (PortConnection (SPConn ty' ident))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (InPConn ty ident))) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (SSem (PortConnection (InPConn ty' ident))) src
foldAnnotation (SemanticAnn (SSem (PortConnection (OutPConn ty))) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (SSem (PortConnection (OutPConn ty'))) src
foldAnnotation (SemanticAnn (GSem ty) src) = do
  ty' <- foldType (getLocation src) ty
  return $ SemanticAnn (GSem ty') src
foldAnnotation ann@(SemanticAnn (TSem SimpleTypeDef) _) = return ann
foldAnnotation (SemanticAnn (TSem (ResourceClassTypeDef ifaces)) src) = do
  ifaces' <- mapM foldInterface ifaces
  return $ SemanticAnn (TSem (ResourceClassTypeDef ifaces')) src

  where

    foldInterface (TypeDefinition (Interface kind iface extends procs mods) ann) = do
      procs' <- mapM foldInterfaceMember procs
      return $ TypeDefinition (Interface kind iface extends procs' mods) ann
    foldInterface decl = return decl
foldAnnotation ann@(SemanticAnn VSem _) = return ann
foldAnnotation ann@(SemanticAnn (ISem _) _) = return ann
foldAnnotation (SemanticAnn (FnSem (FunctionSeman params rty mode)) src) = do
  rty' <- foldType (getLocation src) rty
  params' <- mapM (foldParam (getLocation src)) params
  return $ SemanticAnn (FnSem (FunctionSeman params' rty' mode)) src

foldFieldValueAssignment :: FieldAssignment SemanticAnn -> ConstFoldMonad (FieldAssignment SemanticAnn)
foldFieldValueAssignment (FieldValueAssignment ident expr ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  case ann' of 
    (SemanticAnn (ESem (SimpleType exprTy)) exprLoc) -> 
      checkType (getLocation exprLoc) exprTy expr'
    _ -> return ()
  return $ FieldValueAssignment ident expr' ann'
foldFieldValueAssignment (FieldAddressAssignment ident expr ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  return $ FieldAddressAssignment ident expr' ann'
foldFieldValueAssignment (FieldPortConnection kind id1 id2 ann) = do
  let connLoc = getLocation ann
  ann' <- foldAnnotation ann
  case ann' of
    (SemanticAnn (SSem (PortConnection (APAtomicArrayConn _ portSize glbSize))) _) -> do
      case (portSize, glbSize) of
        (Literal (I (TInteger portSizeValue _) _) _, Literal (I (TInteger glbSizeValue _) _) _) -> do
          if portSizeValue == glbSizeValue then
            return ()
          else
            throwError $ annotateError connLoc (EAtomicArrayConnectionSizeMismatch portSizeValue glbSizeValue)
        _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> return ()
  return $ FieldPortConnection kind id1 id2 ann'

getArraySizeValue :: TerminaType SemanticAnn -> ConstFoldMonad Integer
getArraySizeValue (TArray _ arraySize) = do
  case arraySize of
    Literal (I (TInteger lhs _) _) _ -> return lhs
    _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
getArraySizeValue (TConstSubtype ty) = getArraySizeValue ty
getArraySizeValue _ = throwError $ annotateError Internal EInvalidConstantEvaluation

-- | This function checks the initialization expression of an array against its type.
-- The function assumes that the annotations have already been folded.
checkType :: Location -> TerminaType SemanticAnn -> Expression SemanticAnn -> ConstFoldMonad ()
checkType loc array@(TArray ty _) initExpr@(ArrayInitializer assignmentExpr _ _) = do
  arraySizeValue <- getArraySizeValue array
  initExprType <- getExprType initExpr
  initExprSizeValue <- case initExprType of
    (TArray _ initExprSize) -> case initExprSize of
      Literal (I (TInteger rhs _) _) _ -> return rhs
      _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
  if arraySizeValue == initExprSizeValue then
    return ()
  else
    throwError $ annotateError loc (EArrayInitializerSizeMismatch arraySizeValue initExprSizeValue)
  checkType loc ty assignmentExpr
checkType loc array@(TArray ty _) initExpr@(ArrayExprListInitializer assignmentExprs _) = do
  arraySizeValue <- getArraySizeValue array
  initExprType <- getExprType initExpr
  initExprSizeValue <- case initExprType of
    (TArray _ initExprSize) -> case initExprSize of
      Literal (I (TInteger rhs _) _) _ -> return rhs
      _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
  if arraySizeValue == initExprSizeValue then
    return ()
  else
    throwError $ annotateError loc (EArrayInitializerSizeMismatch arraySizeValue initExprSizeValue)
  mapM_ (checkType loc ty) assignmentExprs
checkType loc array@(TArray _ _) initExpr@(StringInitializer {}) = do
  arraySizeValue <- getArraySizeValue array
  initExprType <- getExprType initExpr
  initExprSizeValue <- case initExprType of
    (TArray _ initExprSize) -> case initExprSize of
      Literal (I (TInteger rhs _) _) _ -> return rhs
      _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
  if arraySizeValue >= initExprSizeValue then
    return ()
  else
    throwError $ annotateError loc (EStringInitializerInvalidSize arraySizeValue initExprSizeValue)
checkType loc ty expr = do
  exprType <- getExprType expr
  checkSameTy loc ty exprType

  where

    checkSameTy :: Location -> TerminaType SemanticAnn -> TerminaType SemanticAnn -> ConstFoldMonad ()
    checkSameTy loc' (TReference _ lhsArray@(TArray lhsTy _)) (TReference _ rhsArray@(TArray rhsTy _)) = do
      lhsArraySizeValue <- getArraySizeValue lhsArray
      rhsArraySizeValue <- getArraySizeValue rhsArray
      if lhsArraySizeValue == rhsArraySizeValue then
        checkSameTy loc' lhsTy rhsTy
      else
        throwError $ annotateError loc' (EReferencedArraySizeMismatch lhsArraySizeValue rhsArraySizeValue)
    checkSameTy loc' lhsArray@(TArray lhsTy _) rhsArray@(TArray rhsTy _) = do
      lhsArraySizeValue <- getArraySizeValue lhsArray
      rhsArraySizeValue <- getArraySizeValue rhsArray
      if lhsArraySizeValue == rhsArraySizeValue then
        checkSameTy loc' lhsTy rhsTy
      else
        throwError $ annotateError loc' (EReferencedArraySizeMismatch lhsArraySizeValue rhsArraySizeValue)
    checkSameTy _ _ _ = return ()

-- | Folding rebuilds the AST, so it gives the shared rewriter what to do with
-- the three things a node holds and only writes out the nodes it checks.
folding :: Rewriter ConstFoldMonad SemanticAnn
folding = Rewriter foldExpression foldObject foldAnnotation

foldObject :: Object SemanticAnn -> ConstFoldMonad (Object SemanticAnn)
-- | An index that is a constant expression is checked against the size of the
-- array, which is what the rest of the access path does not need. The array
-- may be reached through a reference or sit at a fixed location.
foldObject (ArrayIndexExpression obj index ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  index' <- foldExpression index
  objType <- getObjType obj'
  indexExprType <- getExprType index'
  let folded = ArrayIndexExpression obj' index' ann'
  case (arrayOf objType, indexExprType) of
    (Just (_, arraySize), TConstSubtype _) -> do
      sizeValue <- evalConstExpression arraySize
      exprValue <- evalConstExpression index'
      case (sizeValue, exprValue) of
        (I (TInteger arraySizeValue _) _, I (TInteger indexValue _) _) -> do
          when (indexValue < 0 || indexValue >= arraySizeValue) $
            throwError $ annotateError (getLocation . getAnnotation $ obj) (EArrayIndexOutOfBounds arraySizeValue indexValue)
          proven IndexInBounds "the index is a constant" (objectChecks folded)
          return folded
        _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> return folded
foldObject obj = rewriteObject folding obj


foldExpression :: Expression SemanticAnn -> ConstFoldMonad (Expression SemanticAnn)
-- | A constant that holds an integer or a boolean, read by its name or as a
-- field or an element of an aggregate constant, is folded into its value, so
-- the generated code does not read it from memory.
foldExpression (AccessObject obj) = do
  obj' <- foldObject obj
  ty <- getObjType obj'
  case ty of
    TConstSubtype scalar ->
      if intTy scalar || boolTy scalar
        then do
          value <- evalConstObject obj'
          return $ Literal value (buildExpAnn (sourceOf (getAnnotation obj')) ty)
        else return $ AccessObject obj'
    _ -> return $ AccessObject obj'
-- | The name of a constexpr is replaced by its value.
foldExpression (ConstExprName ident ann) = do
  ann' <- foldAnnotation ann
  constExprValue ident ann'
-- | Two constant operands are folded into the constant they produce.
foldExpression e@(BinOp op (Literal lConst@(I {}) _) (Literal rConst@(I {}) _) ann) = do
  ann' <- foldAnnotation ann
  ty <- getExprType e
  plt <- ST.gets targetPlatform
  fConst <- evalBinOp plt (getLocation ann) op lConst rConst ty
  return $ Literal fConst ann'
foldExpression e@(BinOp op lhs rhs ann) = do
  ann' <- foldAnnotation ann
  lhs' <- foldExpression lhs
  rhs' <- foldExpression rhs
  case (lhs', rhs') of
    (Literal lConst@(I {}) _, Literal rConst@(I {}) _) -> do
      ty <- getExprType e
      plt <- ST.gets targetPlatform
      fConst <- evalBinOp plt (getLocation ann) op lConst rConst ty
      return $ Literal fConst ann'
    _ -> do
      let folded = BinOp op lhs' rhs' ann'
          checks = expressionChecks folded
      case (op, rhs') of
        (BitwiseLeftShift, Literal (I (TInteger k _) _) _)  -> checkShiftAmount k checks
        (BitwiseRightShift, Literal (I (TInteger k _) _) _) -> checkShiftAmount k checks
        -- | A constant divisor of zero is rejected whatever the dividend.
        (Division, Literal (I (TInteger 0 _) _) _) ->
          throwError $ annotateError (getLocation ann) EConstDivisionByZero
        (Modulo, Literal (I (TInteger 0 _) _) _) ->
          throwError $ annotateError (getLocation ann) EConstDivisionByZero
        (Division, Literal (I (TInteger k _) _) _) -> constantDivisor k checks
        (Modulo, Literal (I (TInteger k _) _) _) -> constantDivisor k checks
        _ -> return ()
      return folded
  where
    checkShiftAmount :: Integer -> [Obligation] -> ConstFoldMonad ()
    checkShiftAmount k checks = do
      ty <- getExprType lhs
      plt <- ST.gets targetPlatform
      when (k < 0 || k >= shiftWidth plt ty) $
        throwError $ annotateError (getLocation ann) (EShiftAmountOutOfBounds (shiftWidth plt ty) k)
      proven ShiftBelowWidth "the amount is a constant" checks

    -- | The only quotient that overflows is the minimum of the type divided by
    -- minus one.
    constantDivisor :: Integer -> [Obligation] -> ConstFoldMonad ()
    constantDivisor k checks = do
      proven NonZeroDivisor "the divisor is a constant" checks
      when (k /= -1) $ proven NoOverflow "the divisor is a constant other than -1" checks
foldExpression (Casting expr resolvedTy ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  plt <- ST.gets targetPlatform
  let ty = terminaType resolvedTy
  case expr' of
    -- | We only fold integer-to-integer casts, where the result is exact and
    -- thus trivially uniform with C. Any cast involving a floating-point type
    -- (int->float or float->int) is left for the C compiler, so we never
    -- compute a float value statically that could diverge from the target's
    -- IEEE-754 behaviour.
    Literal (I (TInteger i repr) _) _ | intTy ty ->
      if memberIntCons plt i ty then
        return $ Literal (I (TInteger i repr) (Just resolvedTy)) ann'
      else
        throwError $ annotateError (getLocation ann) (EConstIntegerOverflow i ty)
    _ -> return $ Casting expr' resolvedTy ann'
foldExpression (FunctionCall ident args ann) = do
  ann' <- foldAnnotation ann
  args' <- mapM foldExpression args
  checkCallArgs ann' args'
  return $ FunctionCall ident args' ann'
foldExpression (MemberFunctionCall obj ident args ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  args' <- mapM foldExpression args
  checkCallArgs ann' args'
  return $ MemberFunctionCall obj' ident args' ann'
foldExpression (DerefMemberFunctionCall obj ident args ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  args' <- mapM foldExpression args
  checkCallArgs ann' args'
  return $ DerefMemberFunctionCall obj' ident args' ann'
foldExpression (ArraySliceExpression ak obj lower upper ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  exprTy <- case ann' of
    (SemanticAnn (ESem (SimpleType ty)) _) -> return ty
    _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
  objTy <- getObjType obj'
  lower' <- foldExpression lower
  upper' <- foldExpression upper
  lowerType <- getExprType lower
  upperType <- getExprType upper
  let folded = ArraySliceExpression ak obj' lower' upper' ann'
  case (exprTy, objTy, lowerType, upperType) of
    -- | If both lower and upper are constant expressions, check if the slice is valid.
    (TReference _ expectedSlice, array, TConstSubtype _, TConstSubtype _) -> do
      arraySizeValue <- getArraySizeValue array
      expectedSliceSizeValue <- getArraySizeValue expectedSlice
      lowerValue <- evalConstExpression lower
      upperValue <- evalConstExpression upper
      case (lowerValue, upperValue) of
        (I (TInteger lowerIndex _) _, I (TInteger upperIndex _) _) -> do
          if upperIndex > arraySizeValue then
            throwError $ annotateError (getLocation ann) (EArraySliceOutOfBounds arraySizeValue upperIndex)
          else if lowerIndex > upperIndex then
            throwError $ annotateError (getLocation ann) (EArraySliceNegativeRange lowerIndex upperIndex)
          else when (expectedSliceSizeValue /= (upperIndex - lowerIndex)) $ throwError $ annotateError (getLocation ann) (EArraySliceInvalidRange arraySizeValue lowerIndex upperIndex)
          proven SliceInBounds "the bounds are constants" (expressionChecks folded)
        _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> return ()
  return folded
-- | A struct initializer checks the value of each field against its type.
foldExpression (StructInitializer fvas mty ann) = do
  ann' <- foldAnnotation ann
  fvas' <- mapM foldFieldValueAssignment fvas
  return $ StructInitializer fvas' mty ann'
-- | Every other expression is rebuilt from its folded children.
foldExpression expr = rewriteExpression folding expr

foldStatement :: Statement SemanticAnn -> ConstFoldMonad (Statement SemanticAnn)
foldStatement (DeclarationStmt ident ak ty initExpr ann) = do
  let stmtLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType (getLocation ann) ty
  initExpr' <- mapM foldExpression initExpr
  mapM_ (checkType stmtLoc (terminaType ty')) initExpr'
  return $ DeclarationStmt ident ak ty' initExpr' ann'
foldStatement (AssignmentStmt obj expr ann) = do
  let stmtLoc = getLocation ann
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  objType <- getObjType obj'
  checkType stmtLoc objType expr'
  return $ AssignmentStmt obj' expr' ann'
foldStatement (SingleExpStmt expr ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  return $ SingleExpStmt expr' ann'
foldStatement (DiscardStmt expr ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  return $ DiscardStmt expr' ann'

foldBasicBlock :: BasicBlock SemanticAnn -> ConstFoldMonad (BasicBlock SemanticAnn)
foldBasicBlock (RegularBlock stmts) =
  RegularBlock <$> mapM foldStatement stmts
foldBasicBlock (IfElseBlock ifCond elifs mElse ann) = do
  ann' <- foldAnnotation ann
  ifCond' <- consSimplIfBlock ifCond
  elifs' <- mapM foldElseIfBlock elifs
  mElse' <- mapM foldElseBlock mElse
  return $ IfElseBlock ifCond' elifs' mElse' ann'

  where


    consSimplIfBlock :: CondIf SemanticAnn -> ConstFoldMonad (CondIf SemanticAnn)
    consSimplIfBlock (CondIf cond blk ann') = do
      ann'' <- foldAnnotation ann'
      cond' <- foldExpression cond
      blk' <- foldBasicBlocks blk
      return $ CondIf cond' blk' ann''
    
    foldElseIfBlock :: CondElseIf SemanticAnn -> ConstFoldMonad (CondElseIf SemanticAnn)
    foldElseIfBlock (CondElseIf elifCond blk ann') = do
      ann'' <- foldAnnotation ann'
      blk' <- foldBasicBlocks blk
      elifCond' <- foldExpression elifCond
      return $ CondElseIf elifCond' blk' ann''
    
    foldElseBlock :: CondElse SemanticAnn -> ConstFoldMonad (CondElse SemanticAnn)
    foldElseBlock (CondElse blk ann') = do
      ann'' <- foldAnnotation ann'
      blk' <- foldBasicBlocks blk
      return $ CondElse blk' ann''

foldBasicBlock (ForLoopBlock iter ty from_expr to_expr mWhile body_stmt ann) = do
  let stmtLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType stmtLoc ty
  body_stmt' <- foldBasicBlocks body_stmt
  mWhile' <- mapM foldExpression mWhile
  fromValue <- evalConstExpression from_expr
  toValue <- evalConstExpression to_expr
  -- | The bounds are written as the values they fold to.
  let from_expr' = Literal fromValue (buildExpAnn (sourceOf (getAnnotation from_expr)) (terminaType ty'))
      to_expr' = Literal toValue (buildExpAnn (sourceOf (getAnnotation to_expr)) (terminaType ty'))
  return $ ForLoopBlock iter ty' from_expr' to_expr' mWhile' body_stmt' ann'
foldBasicBlock (MatchBlock expr cases mDefaultCase ann) = do
  expr' <- foldExpression expr
  cases' <- mapM foldCase cases
  mDefaultCase' <- maybe (return Nothing) foldDefaultCase mDefaultCase
  return $ MatchBlock expr' cases' mDefaultCase' ann

  where

    foldDefaultCase :: DefaultCase SemanticAnn -> ConstFoldMonad (Maybe (DefaultCase SemanticAnn))
    foldDefaultCase (DefaultCase blk ann') = do
      ann'' <- foldAnnotation ann'
      blk' <- foldBasicBlocks blk
      return . Just $ DefaultCase blk' ann''

    foldCase :: MatchCase SemanticAnn -> ConstFoldMonad (MatchCase SemanticAnn)
    foldCase (MatchCase variantId vars blk ann') = do
      blk' <- foldBasicBlocks blk
      return $ MatchCase variantId vars blk' ann'

foldBasicBlock (SendMessage obj expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  return $ SendMessage obj' expr' ann'
foldBasicBlock (ProcedureInvoke obj procName exprs ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  exprs' <- mapM foldExpression exprs
  checkCallArgs ann' exprs'
  return $ ProcedureInvoke obj' procName exprs' ann'
foldBasicBlock (AtomicLoad obj expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  return $ AtomicLoad obj' expr' ann'
foldBasicBlock (AtomicStore obj expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  return $ AtomicStore obj' expr' ann'
foldBasicBlock (AtomicArrayLoad obj indexExpr expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  index' <- foldExpression indexExpr
  expr' <- foldExpression expr
  foldAtomicIndex obj obj' index' (AtomicArrayLoad obj' index' expr' ann')
foldBasicBlock (AtomicArrayStore obj indexExpr expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  index' <- foldExpression indexExpr
  expr' <- foldExpression expr
  foldAtomicIndex obj obj' index' (AtomicArrayStore obj' index' expr' ann')
foldBasicBlock (AtomicFetchAdd obj value expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  value' <- foldExpression value
  expr' <- foldExpression expr
  return $ AtomicFetchAdd obj' value' expr' ann'
foldBasicBlock (AtomicArrayFetchAdd obj indexExpr value expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  index' <- foldExpression indexExpr
  value' <- foldExpression value
  expr' <- foldExpression expr
  foldAtomicIndex obj obj' index' (AtomicArrayFetchAdd obj' index' value' expr' ann')
foldBasicBlock (AllocBox obj expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  return $ AllocBox obj' expr' ann'
foldBasicBlock (FreeBox obj expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  return $ FreeBox obj' expr' ann'
foldBasicBlock (DequeTake end obj expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  return $ DequeTake end obj' expr' ann'
foldBasicBlock (DequePut end obj expr ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  return $ DequePut end obj' expr' ann'
foldBasicBlock (DequeExchange kind obj expr out ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  expr' <- foldExpression expr
  out' <- foldExpression out
  return $ DequeExchange kind obj' expr' out' ann'
foldBasicBlock (ReturnBlock Nothing ann) = do
  ann' <- foldAnnotation ann
  return $ ReturnBlock Nothing ann'
foldBasicBlock (ReturnBlock (Just expr) ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  return $ ReturnBlock (Just expr') ann'
foldBasicBlock (ContinueBlock expr ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  return $ ContinueBlock expr' ann'
foldBasicBlock (RebootBlock ann) = do
  ann' <- foldAnnotation ann
  return $ RebootBlock ann'
foldBasicBlock (NoReturnCall expr ann) = do
  ann' <- foldAnnotation ann
  expr' <- foldExpression expr
  return $ NoReturnCall expr' ann'
foldBasicBlock (SystemCall obj ident exprs ann) = do
  ann' <- foldAnnotation ann
  obj' <- foldObject obj
  exprs' <- mapM foldExpression exprs
  checkCallArgs ann' exprs'
  return $ SystemCall obj' ident exprs' ann'

-- | Check a constant index of an atomic access to an element of an array
-- against the size of the array, and prove its bounds check.
foldAtomicIndex :: Object SemanticAnn -> Object SemanticAnn -> Expression SemanticAnn -> BasicBlock SemanticAnn -> ConstFoldMonad (BasicBlock SemanticAnn)
foldAtomicIndex obj obj' index' folded = do
  objType <- getObjType obj'
  indexExprType <- getExprType index'
  case (objType, indexExprType) of
    (TAccessPort (TAtomicArrayAccess _ arraySizeExpr), TConstSubtype _) -> do
      arraySizeExprValue <- evalConstExpression arraySizeExpr
      indexExprValue <- evalConstExpression index'
      case (arraySizeExprValue, indexExprValue) of
        (I (TInteger arraySizeValue _) _, I (TInteger indexValue _) _) -> do
          when (indexValue < 0 || indexValue >= arraySizeValue) $
            throwError $ annotateError (getLocation . getAnnotation $ obj) (EAtomicArrayIndexOutOfBounds arraySizeValue indexValue)
          proven IndexInBounds "the index is a constant" (atomicIndexChecks folded)
          return folded
        _ -> throwError $ annotateError Internal EInvalidConstantEvaluation
    _ -> return folded

-- | Check the arguments of a call against the parameters its annotation
-- carries. A call to a function or a member is an expression; a procedure
-- called through an access port, including the system port, is a block of its
-- own, so both foldExpression and foldBasicBlock call this.
checkCallArgs :: SemanticAnn -> [Expression SemanticAnn] -> ConstFoldMonad ()
checkCallArgs (SemanticAnn (ESem (AppType params _ty)) exprLoc) args =
  zipWithM_ (\param arg -> case param of
    Parameter _ paramTy _ -> checkType (getLocation exprLoc) (terminaType paramTy) arg) params args
checkCallArgs _ _ = throwError $ annotateError Internal EInvalidConstantEvaluation

foldBasicBlocks :: Block SemanticAnn -> ConstFoldMonad (Block SemanticAnn)
foldBasicBlocks (Block body ann) = do
  body' <- mapM foldBasicBlock body
  return $ Block body' ann


foldFieldDefinition :: FieldDefinition SemanticAnn -> ConstFoldMonad (FieldDefinition SemanticAnn)
foldFieldDefinition (FieldDefinition name ty ann) = do
  let defLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType defLoc ty
  return $ FieldDefinition name ty' ann'

foldTypeDef :: Location -> TypeDef SemanticAnn -> ConstFoldMonad (TypeDef SemanticAnn)
foldTypeDef _loc (Struct ident fieldDefs mods) = do
  fieldDefs' <- mapM foldFieldDefinition fieldDefs
  return $ Struct ident fieldDefs' mods
foldTypeDef loc (Enum ident variants mods) = do
  variants' <- mapM foldEnumVariant variants
  return $ Enum ident variants' mods

  where 

    foldEnumVariant :: EnumVariant SemanticAnn -> ConstFoldMonad (EnumVariant SemanticAnn)
    foldEnumVariant (EnumVariant variantId tys ann) = do
      tys' <- mapM (foldResolvedType loc) tys
      return $ EnumVariant variantId tys' ann

foldTypeDef loc (Class ck classId members provides mods) = do
  members' <- mapM foldClassMember members
  return $ Class ck classId members' provides mods

  where

    foldClassMember :: ClassMember SemanticAnn -> ConstFoldMonad (ClassMember SemanticAnn)
    foldClassMember (ClassField fdef) = 
      ClassField <$> foldFieldDefinition fdef
    foldClassMember (ClassMethod ak ident params mrty body ann) = do
      params' <- mapM (foldParam loc) params
      mrty' <- mapM (foldResolvedType loc) mrty
      body' <- foldBasicBlocks body
      return $ ClassMethod ak ident params' mrty' body' ann
    foldClassMember (ClassProcedure ak ident params body ann) = do
      params' <- mapM (foldParam loc) params
      body' <- foldBasicBlocks body
      return $ ClassProcedure ak ident params' body' ann
    foldClassMember (ClassViewer ident params mrty body ann) = do
      params' <- mapM (foldParam loc) params
      mrty' <- mapM (foldResolvedType loc) mrty
      body' <- foldBasicBlocks body
      return $ ClassViewer ident params' mrty' body' ann
    foldClassMember (ClassAction ak ident params body ann) = do
      params' <- mapM (foldParam loc) params
      body' <- foldBasicBlocks body
      return $ ClassAction ak ident params' body' ann
    foldClassMember (ClassCase ak ident params body ann) = do
      params' <- mapM (foldParam loc) params
      body' <- foldBasicBlocks body
      return $ ClassCase ak ident params' body' ann
    
foldTypeDef _loc (Interface ik ident extends procs mods) = do
  procs' <- mapM foldInterfaceMember procs
  return $ Interface ik ident extends procs' mods

foldGlobal :: Global SemanticAnn -> ConstFoldMonad (Global SemanticAnn)
foldGlobal (Resource ident ty mInitExpr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  -- | A take leaves room for one box only if the deque can hold one
  case terminaType ty' of
    TDeque _ (Literal (I (TInteger 0 _) _) _) ->
      throwError $ annotateError glbLoc (EDequeWithoutCapacity (identName ident))
    _ -> return ()
  mInitExpr' <- mapM foldExpression mInitExpr
  return $ Resource ident ty' mInitExpr' mods ann'
foldGlobal (Task ident ty mInitExpr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  mInitExpr' <- mapM foldExpression mInitExpr
  mods' <- mapM foldModifier mods
  forM_ mods' $ \case
    Modifier "priority" (Just (Literal (I (TInteger priority _) _) _)) ->
      unless (minTaskPriority <= priority && priority <= maxTaskPriority) $
        throwError $ annotateError glbLoc (ETaskPriorityOutOfRange (identName ident) priority)
    _ -> return ()
  return $ Task ident ty' mInitExpr' mods' ann'
foldGlobal (Handler ident ty mInitExpr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  mInitExpr' <- mapM foldExpression mInitExpr
  return $ Handler ident ty' mInitExpr' mods ann'
foldGlobal (Test ident ty mInitExpr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  mInitExpr' <- mapM foldExpression mInitExpr
  return $ Test ident ty' mInitExpr' mods ann'
foldGlobal (Const identifier ty expr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  expr' <- foldConstInitializer (terminaType ty') expr
  recordConstant (identName identifier) (terminaType ty') expr'
  return $ Const identifier ty' expr' mods ann'
foldGlobal (ConstExpr identifier ty expr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  expr' <- foldConstInitializer (terminaType ty') expr
  recordConstant (identName identifier) (terminaType ty') expr'
  return $ ConstExpr identifier ty' expr' mods ann'
foldGlobal (Channel ident ty mInitExpr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  mInitExpr' <- mapM foldExpression mInitExpr
  return $ Channel ident ty' mInitExpr' mods ann'
foldGlobal (Emitter ident ty mInitExpr mods ann) = do
  let glbLoc = getLocation ann
  ann' <- foldAnnotation ann
  ty' <- foldResolvedType glbLoc ty
  mInitExpr' <- mapM foldExpression mInitExpr
  case (terminaType ty', mInitExpr') of
    (TGlobal EmitterClass "PeriodicTimer",
     Just (StructInitializer [FieldValueAssignment (Ident "period" _) (StructInitializer fields _ _) _] _ _)) -> do
      seconds <- periodField "tv_sec" fields
      microseconds <- periodField "tv_usec" fields
      tick <- ST.gets tickMicroseconds
      plt <- ST.gets targetPlatform
      let period = seconds * 1000000 + microseconds
      unless (period > 0 && period `mod` tick == 0) $
        throwError $ annotateError glbLoc (ETimerPeriodNotInTicks (identName ident) period tick)
      forM_ (maxTimerPeriodTicks plt) $ \maxTicks ->
        when (period `div` tick > maxTicks) $
          throwError $ annotateError glbLoc (ETimerPeriodTooLong (identName ident) (period `div` tick) maxTicks)
    _ -> return ()
  return $ Emitter ident ty' mInitExpr' mods ann'

  where

    -- | The value of a field of the period, which the type checker requires
    -- to be a constant expression of type u32.
    periodField name fields =
      case [expr | FieldValueAssignment field expr _ <- fields, identName field == name] of
        [expr] -> evalConstExpression expr >>= \case
          I (TInteger value _) _ -> return value
          _ -> throwError $ annotateError Internal EInvalidTimerPeriod
        _ -> throwError $ annotateError Internal EInvalidTimerPeriod

-- | Records the folded initializer of a const or a constexpr in the
-- environment, so that later elements, and later modules, since the
-- environment is threaded across them, can resolve references to it.
recordConstant :: Identifier -> TerminaType SemanticAnn -> Expression SemanticAnn -> ConstFoldMonad ()
recordConstant identifier ty expr =
  ST.modify $ \st -> st { constEnv = M.insert identifier entry (constEnv st) }

  where

    scalar = withoutConst ty
    entry = case expr of
      Literal value _ ->
        if intTy scalar || boolTy scalar
          then ConstValue value
          else ConstInitializer expr
      _ -> ConstInitializer expr

-- | The value of a constexpr at one of its uses: a literal with the location
-- of the use, or the folded initializer of an aggregate.
constExprValue :: Identifier -> SemanticAnn -> ConstFoldMonad (Expression SemanticAnn)
constExprValue ident ann = do
  globalEnv <- ST.gets constEnv
  case M.lookup ident globalEnv of
    Just (ConstValue value) -> return $ Literal value ann
    Just (ConstInitializer (Literal value _)) -> return $ Literal value ann
    Just (ConstInitializer initializer) -> return initializer
    Nothing -> throwError $ annotateError Internal (EUnknownIdentifier ident)

-- | The initializer of a global constant, worked out down to each scalar it
-- holds, since C only admits a constant expression as the initializer of an
-- object with static storage. An integer or a boolean is computed here, with
-- the checks of its operations; a floating-point value or a character is left
-- to the C compiler. A reference to another constant is replaced by its value
-- or by its folded initializer.
foldConstInitializer :: TerminaType SemanticAnn -> Expression SemanticAnn -> ConstFoldMonad (Expression SemanticAnn)
foldConstInitializer (TConstSubtype ty) expr = foldConstInitializer ty expr
foldConstInitializer (TArray elemTy _) (ArrayInitializer value size ann) = do
  ann' <- foldAnnotation ann
  value' <- foldConstInitializer elemTy value
  size' <- foldExpression size
  return $ ArrayInitializer value' size' ann'
foldConstInitializer (TArray elemTy _) (ArrayExprListInitializer exprs ann) = do
  ann' <- foldAnnotation ann
  exprs' <- mapM (foldConstInitializer elemTy) exprs
  return $ ArrayExprListInitializer exprs' ann'
foldConstInitializer _ (StructInitializer fields mty ann) = do
  ann' <- foldAnnotation ann
  fields' <- forM fields $ \case
    FieldValueAssignment ident expr fieldAnn -> do
      fieldAnn' <- foldAnnotation fieldAnn
      expr' <- foldConstComponent expr
      return $ FieldValueAssignment ident expr' fieldAnn'
    field -> return field
  return $ StructInitializer fields' mty ann'
foldConstInitializer _ (EnumVariantInitializer enum variant args ann) = do
  ann' <- foldAnnotation ann
  args' <- mapM foldConstComponent args
  return $ EnumVariantInitializer enum variant args' ann'
foldConstInitializer _ (MonadicVariantInitializer variant ann) = do
  ann' <- foldAnnotation ann
  variant' <- case variant of
    Some expr -> Some <$> foldConstComponent expr
    Ok expr -> Ok <$> foldConstComponent expr
    Error expr -> Error <$> foldConstComponent expr
    Failure expr -> Failure <$> foldConstComponent expr
    None -> return None
    Success -> return Success
  return $ MonadicVariantInitializer variant' ann'
foldConstInitializer ty expr = do
  computed <- computedHere expr
  if computed
    then do
      value <- evalConstExpression expr
      return $ Literal value (buildExpAnn (sourceOf (getAnnotation expr)) ty)
    else foldExpression expr >>= substituteConstants

  where

    -- | Whether the transpiler works out an expression: an integer or a
    -- boolean whose operands are integers or booleans too. A comparison of two
    -- reals or of two characters gives a boolean, but it is left to the C
    -- compiler.
    computedHere :: Expression SemanticAnn -> ConstFoldMonad Bool
    computedHere e = do
      ty' <- getExprType e
      if intTy ty' || boolTy (withoutConst ty')
        then case e of
          BinOp _ lhs rhs _ -> (&&) <$> computedHere lhs <*> computedHere rhs
          Casting e' _ _ -> computedHere e'
          _ -> return True
        else return False

-- | A component of an aggregate constant initializer, folded with its own type.
foldConstComponent :: Expression SemanticAnn -> ConstFoldMonad (Expression SemanticAnn)
foldConstComponent expr = do
  ty <- getExprType expr
  foldConstInitializer ty expr

-- | Replaces every reference to a constant in an expression by its value or by
-- its folded initializer.
substituteConstants :: Expression SemanticAnn -> ConstFoldMonad (Expression SemanticAnn)
substituteConstants (AccessObject obj) = constInitializerOf obj
substituteConstants (ConstExprName ident ann) = constExprValue ident ann
substituteConstants expr = rewriteExpression (Rewriter substituteConstants return return) expr

-- | Replaces the argument of a modifier by the value it folds to, so the
-- architecture reads a literal whether the source wrote a literal, a constant
-- or an expression of constants.
foldModifier :: Modifier SemanticAnn -> ConstFoldMonad (Modifier SemanticAnn)
foldModifier (Modifier ident (Just expr)) = do
  value <- evalConstExpression expr
  return $ Modifier ident (Just (Literal value (getAnnotation expr)))
foldModifier modifier = return modifier

foldElement :: AnnASTElement SemanticAnn -> ConstFoldMonad (AnnASTElement SemanticAnn)
foldElement (GlobalDeclaration g) =
  GlobalDeclaration <$> foldGlobal g
foldElement (TypeDefinition td ann) = do
  let tdLoc = getLocation ann
  ann' <- foldAnnotation ann
  td' <- foldTypeDef tdLoc td
  return $ TypeDefinition td' ann'
foldElement (Function ident params mrty body mods ann) = do
  let funLoc = getLocation ann
  ann' <- foldAnnotation ann
  params' <- mapM (foldParam funLoc) params
  mrty' <- mapM (foldResolvedType funLoc) mrty
  body' <- foldBasicBlocks body
  return $ Function ident params' mrty' body' mods ann'
foldElement (ExternFunction ident params mrty mode mods ann) = do
  let funLoc = getLocation ann
  ann' <- foldAnnotation ann
  params' <- mapM (foldParam funLoc) params
  mrty' <- mapM (foldResolvedType funLoc) mrty
  return $ ExternFunction ident params' mrty' mode mods ann'

-- | The constants carry over from the modules folded before this one, and the
-- proofs start empty, so those left at the end belong to this module.
constFoldModule :: BasicBlocksModule -> ConstFoldMonad BasicBlocksModule
constFoldModule (TerminaModuleData modQualifiedName modFullPath
    modImportedModules modVisibleModules modSourcecode modComment (BasicBlockData ast)) = do
    ST.modify (\env -> env { constProofs = M.empty })
    TerminaModuleData modQualifiedName modFullPath
        modImportedModules modVisibleModules modSourcecode modComment . BasicBlockData <$> mapM foldElement ast

runConstFolding
  :: ConstFoldEnv
  -> ConstFoldMonad a
  -> Either ConstFoldError (a, ConstFoldEnv)
runConstFolding initSt m = case flip ST.runState initSt . runExceptT $ m of
  (Left err, _) -> Left err
  (Right output, st) -> Right (output, st)
