{-# LANGUAGE FlexibleContexts #-}
module ControlFlow.ConstFolding.Utils where

import Control.Monad.Except
import ControlFlow.ConstFolding.Errors
import Semantic.AST
import Semantic.Types
import Utils.Annotations
import ControlFlow.Architecture.Types
import qualified Data.Map.Strict as M
import Core.Utils
import Configuration.Platform (Platform)
import Data.Bits
import ControlFlow.Architecture.Utils (classMemberFunctions)

-- | This function returns the type of an object. The type is extracted from the
-- object's semantic annotation. The function assumes that the object is well-typed
-- and that the semantic annotation is correct. If the object is not well-typed, the
-- function will throw an error.
getObjType :: (MonadError ConstFoldError m) => Object SemanticAnn -> m (TerminaType SemanticAnn)
getObjType (Name _ (SemanticAnn (ESem (ObjectType _ ts)) _))                  = return ts
getObjType (Name {}) = throwError $ annotateError Internal EInvalidObjectTypeAnnotation
getObjType (ArrayIndexExpression _ _ (SemanticAnn (ESem (ObjectType _ ts)) _))    = return ts
getObjType (ArrayIndexExpression {}) = throwError $ annotateError Internal EInvalidObjectTypeAnnotation
getObjType (MemberAccess _ _ (SemanticAnn (ESem (ObjectType _ ts)) _))            = return ts
getObjType (MemberAccess _ _ (SemanticAnn (ESem (AccessPortObjType _ ts)) _))     = return ts
getObjType (MemberAccess {}) = throwError $ annotateError Internal EInvalidObjectTypeAnnotation
getObjType (Dereference _ (SemanticAnn (ESem (ObjectType _ ts)) _))               = return ts
getObjType (Dereference {}) = throwError $ annotateError Internal EInvalidObjectTypeAnnotation
getObjType (Unbox _ (SemanticAnn (ESem (ObjectType _ ts)) _))                     = return ts
getObjType (Unbox {}) = throwError $ annotateError Internal EInvalidObjectTypeAnnotation
getObjType (DereferenceMemberAccess _ _ (SemanticAnn (ESem (ObjectType _ ts)) _)) = return ts
getObjType (DereferenceMemberAccess _ _ (SemanticAnn (ESem (AccessPortObjType _ ts)) _)) = return ts
getObjType (DereferenceMemberAccess {}) = throwError $ annotateError Internal EInvalidObjectTypeAnnotation

-- | This function returns the type of an expression. The type is extracted from the
-- expression's semantic annotation. The function assumes that the expression is well-typed
-- and that the semantic annotation is correct. If the expression is not well-typed, the
-- function will throw an error.
getExprType :: (MonadError ConstFoldError m) => Expression SemanticAnn -> m (TerminaType SemanticAnn)
getExprType (AccessObject obj) = getObjType obj
getExprType (Literal _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (Literal {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (ConstExprName _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (ConstExprName {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (MonadicVariantInitializer _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (MonadicVariantInitializer {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (BinOp _ _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (BinOp {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (ReferenceExpression _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (ReferenceExpression {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (Casting _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (Casting {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (FunctionCall _ _ (SemanticAnn (ESem (AppType _ ts)) _)) = return ts
getExprType (FunctionCall {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (MemberFunctionCall _ _ _ (SemanticAnn (ESem (AppType _ ts)) _)) = return ts
getExprType (MemberFunctionCall {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (DerefMemberFunctionCall _ _ _ (SemanticAnn (ESem (AppType _ ts)) _)) = return ts
getExprType (DerefMemberFunctionCall {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (StructInitializer _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (StructInitializer {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (EnumVariantInitializer _ _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (EnumVariantInitializer {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (ArrayInitializer _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (ArrayInitializer {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (ArrayExprListInitializer _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (ArrayExprListInitializer {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (StringInitializer _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (StringInitializer {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (ArraySliceExpression _ _ _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (ArraySliceExpression {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (IsEnumVariantExpression _ _ _  (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (IsEnumVariantExpression {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation
getExprType (IsMonadicVariantExpression _ _ (SemanticAnn (ESem (SimpleType ts)) _)) = return ts
getExprType (IsMonadicVariantExpression {}) = throwError $ annotateError Internal EInvalidExprTypeAnnotation

-- | This function returns the name of a port. The function assumes that the object is
-- a port and that the object is well-typed. If the object is not a port or if the object
-- is not well-typed, the function will throw an error.    
getPortName :: (MonadError ConstFoldError m) => Object SemanticAnn -> m Identifier
getPortName obj = do
    obj_type <- getObjType obj
    case obj_type of 
        TAccessPort _ -> 
            case obj of
                (MemberAccess _ portName _) -> return (identName portName)
                (DereferenceMemberAccess _ portName _) -> return (identName portName)
                _ -> throwError $ annotateError Internal EInvalidPortAccessExpression
        TOutPort _ -> 
            case obj of
                (MemberAccess _ portName _) -> return (identName portName)
                (DereferenceMemberAccess _ portName _) -> return (identName portName)
                _ -> throwError $ annotateError Internal EInvalidPortAccessExpression
        _ -> throwError $ annotateError Internal EExpectedPort

getFunctionMembers :: (MonadError ConstFoldError m) => 
    TerminaProgArch SemanticAnn -> Identifier -> m (M.Map Identifier (TPFunction SemanticAnn))
getFunctionMembers progArchitecture ident =
    case M.lookup ident (tasks progArchitecture) of
        Just task -> 
            maybe (throwError $ annotateError Internal (EUnknownTaskClass (taskClass task)))
                    (return . classMemberFunctions) $ 
                        M.lookup (taskClass task) (taskClasses progArchitecture)
        Nothing -> 
            case M.lookup ident (handlers progArchitecture) of
                Just handler -> 
                    maybe (throwError $ annotateError Internal (EUnknownHandlerClass (handlerClass handler)))
                            (return . classMemberFunctions) $ 
                                M.lookup (handlerClass handler) (handlerClasses progArchitecture)
                Nothing ->
                    case M.lookup ident (resources progArchitecture) of
                        Just resource ->
                            maybe (throwError $ annotateError Internal (EUnknownResourceClass (resourceClass resource)))
                                    (return . classMemberFunctions) $ 
                                        M.lookup (resourceClass resource) (resourceClasses progArchitecture)
                        Nothing -> throwError $ annotateError Internal (EUnknownIdentifier ident)
 
intReprBinOp :: IntRepr -> IntRepr -> IntRepr
intReprBinOp DecRepr DecRepr = DecRepr
intReprBinOp _ HexRepr = HexRepr
intReprBinOp HexRepr _ = HexRepr

evalBinOp :: (MonadError ConstFoldError m) => Platform -> Location
  -> Op -> Lit SemanticAnn
  -> Lit SemanticAnn
  -> TerminaType SemanticAnn -> m (Lit SemanticAnn)
evalBinOp plt loc Multiplication (I (TInteger lhs lhsRepr) _) (I (TInteger rhs rhsRepr) _) ty =
  let result = lhs * rhs in
  if memberIntCons plt result ty then
    return $ I (TInteger result (intReprBinOp lhsRepr rhsRepr)) (Just (internalResolvedType ty))
  else
    throwError $ annotateError loc (EConstIntegerOverflow result ty)
evalBinOp plt loc Division (I (TInteger lhs lhsRepr) _) (I (TInteger rhs rhsRepr) _) ty =
  if rhs == 0 then
    throwError $ annotateError loc EConstDivisionByZero
  else
  let result = lhs `quot` rhs in
  if memberIntCons plt result ty then
    return $ I (TInteger result (intReprBinOp lhsRepr rhsRepr)) (Just (internalResolvedType ty))
  else
    throwError $ annotateError loc (EConstIntegerOverflow result ty)
evalBinOp plt loc Addition (I (TInteger lhs lhsRepr) _) (I (TInteger rhs rhsRepr) _) ty =
  let result = lhs + rhs in
  if memberIntCons plt result ty then
    return $ I (TInteger result (intReprBinOp lhsRepr rhsRepr)) (Just (internalResolvedType ty))
  else
    throwError $ annotateError loc (EConstIntegerOverflow result ty)
evalBinOp plt loc Subtraction (I (TInteger lhs lhsRepr) _) (I (TInteger rhs rhsRepr) _) ty =
  let result = lhs - rhs in
  if memberIntCons plt result ty then
    return $ I (TInteger result (intReprBinOp lhsRepr rhsRepr)) (Just (internalResolvedType ty))
  else if result < 0 then
    throwError $ annotateError loc (EConstIntegerUnderflow result ty)
  else
    throwError $ annotateError loc (EConstIntegerOverflow result ty)
evalBinOp _ loc Modulo (I (TInteger lhs repr) _) (I (TInteger rhs _) _) ty =
  if rhs == 0 then
    throwError $ annotateError loc EConstDivisionByZero
  else
  let result = lhs `rem` rhs in
  return $ I (TInteger result repr) (Just (internalResolvedType ty))
evalBinOp plt loc BitwiseLeftShift (I (TInteger lhs repr) _) (I (TInteger rhs _) _) ty =
  if rhs >= shiftWidth plt ty then
    throwError $ annotateError loc (EShiftAmountOutOfBounds (shiftWidth plt ty) rhs)
  else
    let result = lhs `shiftL` fromIntegral rhs in
    if memberIntCons plt result ty then
      return $ I (TInteger result repr) (Just (internalResolvedType ty))
    else
      throwError $ annotateError loc (EConstIntegerOverflow result ty)
evalBinOp plt loc BitwiseRightShift (I (TInteger lhs repr) _) (I (TInteger rhs _) _) ty =
  if rhs >= shiftWidth plt ty then
    throwError $ annotateError loc (EShiftAmountOutOfBounds (shiftWidth plt ty) rhs)
  else
    let result = lhs `shiftR` fromIntegral rhs in
    if memberIntCons plt result ty then
      return $ I (TInteger result repr) (Just (internalResolvedType ty))
    else
      throwError $ annotateError loc (EConstIntegerOverflow result ty)
evalBinOp _ _ RelationalLT (I (TInteger lhs _) _) (I (TInteger rhs _) _) _ =
  if lhs < rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ RelationalLTE (I (TInteger lhs _) _) (I (TInteger rhs _) _) _ =
  if lhs <= rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ RelationalGT (I (TInteger lhs _) _) (I (TInteger rhs _) _) _ =
  if lhs > rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ RelationalGTE (I (TInteger lhs _) _) (I (TInteger rhs _) _) _ =
  if lhs >= rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ RelationalEqual (I (TInteger lhs _) _) (I (TInteger rhs _) _) _ =
  if lhs == rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ RelationalNotEqual (I (TInteger lhs _) _) (I (TInteger rhs _) _) _ =
  if lhs /= rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ RelationalEqual (B lhs) (B rhs) _ = return $ B (lhs == rhs)
evalBinOp _ _ RelationalNotEqual (B lhs) (B rhs) _ = return $ B (lhs /= rhs)
evalBinOp _ _ BitwiseAnd (I (TInteger lhs lhsRepr) _) (I (TInteger rhs rhsRepr) _) ty = do
  let result = lhs .&. rhs
  return $ I (TInteger result (intReprBinOp lhsRepr rhsRepr)) (Just (internalResolvedType ty))
evalBinOp _ _ BitwiseOr (I (TInteger lhs lhsRepr) _) (I (TInteger rhs rhsRepr) _) ty =
  let result = lhs .|. rhs in
  return $ I (TInteger result (intReprBinOp lhsRepr rhsRepr)) (Just (internalResolvedType ty))
evalBinOp _ _ BitwiseXor (I (TInteger lhs lhsRepr) _) (I (TInteger rhs rhsRepr) _) ty =
  let result = lhs `xor` rhs in
  return $ I (TInteger result (intReprBinOp lhsRepr rhsRepr)) (Just (internalResolvedType ty))
evalBinOp _ _ LogicalAnd (B lhs) (B rhs) _ =
  if lhs && rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ LogicalOr (B lhs) (B rhs) _ =
  if lhs || rhs then
    return $ B True
  else
    return $ B False
evalBinOp _ _ _ _ _ _ =
  throwError $ annotateError Internal (EInvalidExpression "invalid bin op")