module Semantic.TypeChecking.Global where

import Utils.Annotations
import Parser.AST as PAST

-- Termina Semantic AST
import qualified Semantic.AST as SAST

----------------------------------------
-- Internal modules to the semantic phase.
-- Interpretation of types
import Semantic.Types
import Control.Monad
-- Error module
import Control.Monad.Except
import Semantic.Errors
-- Semantic Monad
import Semantic.Monad


import Parser.Types
import Semantic.TypeChecking.Expression
import Semantic.Modifiers (Declaration(..))
import Core.Utils

typeGlobal :: Global ParserAnn -> SemanticMonad (SAST.Global SemanticAnn)
typeGlobal (Task ident ts mexpr mods anns) = do
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  case ty of
    TGlobal TaskClass _ -> do
      exprty <-
        case mexpr of
          -- If it has an initial value great
          Just expr -> Just <$> typeAssignmentExpression ty typeGlobalObject expr
          -- If it has not, we need to check that the type has actually NO fields
          Nothing -> Just <$> typeAssignmentExpression ty typeGlobalObject (StructInitializer [] Nothing (undocumented (getLocation anns)))
      tyMods <- typeModifiers (getLocation anns) TaskDeclaration typeGlobalObject mods
      unless (any (\(SAST.Modifier modIdent _) -> modIdent == "priority") tyMods) $
        throwError $ annotateError (getLocation (identAnnotation ident)) (EMissingTaskPriority (identName ident))
      return (SAST.Task (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    _ -> typeNameLoc resolvedTy >>= \loc -> throwError $ annotateError loc (EInvalidTaskType ty)
typeGlobal (Handler ident ts mexpr mods anns) = do
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  case ty of
    TGlobal HandlerClass _ -> do
      exprty <-
        case mexpr of
          -- If it has an initial value great
          Just expr -> Just <$> typeAssignmentExpression ty typeGlobalObject expr
          -- If it has not, we need to check that the type has actually NO fields
          Nothing -> Just <$> typeAssignmentExpression ty typeGlobalObject (StructInitializer [] Nothing (undocumented (getLocation anns)))
      tyMods <- typeModifiers (getLocation anns) HandlerDeclaration typeGlobalObject mods
      return (SAST.Handler (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    _ -> typeNameLoc resolvedTy >>= \loc -> throwError $ annotateError loc (EInvalidHandlerType ty)
typeGlobal (Test ident ts mexpr mods anns) = do
  onlyInTest (getLocation anns) ("test instance " ++ (identName ident))
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  case ty of
    TGlobal TestClass _ -> do
      exprty <-
        case mexpr of
          Just expr -> Just <$> typeAssignmentExpression ty typeGlobalObject expr
          Nothing -> Just <$> typeAssignmentExpression ty typeGlobalObject (StructInitializer [] Nothing (undocumented (getLocation anns)))
      tyMods <- typeModifiers (getLocation anns) TestInstanceDeclaration typeGlobalObject mods
      return (SAST.Test (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    _ -> typeNameLoc resolvedTy >>= \loc -> throwError $ annotateError loc (EInvalidTestType ty)
typeGlobal (Resource ident ts mexpr mods anns) = do
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  case ty of
    -- | User-defined resources
    TGlobal ResourceClass clsId -> do
      exprty <-
        case mexpr of
          -- If it has an initial value great
          Just expr -> Just <$> typeAssignmentExpression ty typeGlobalObject expr
          -- If it has not, we need to check that the type has actually NO fields
          Nothing -> Just <$> typeAssignmentExpression ty typeGlobalObject (StructInitializer [] Nothing (undocumented (getLocation anns)))
      tyMods <- typeModifiers (getLocation anns) ResourceDeclaration typeGlobalObject mods
      -- A resource can be unprotected only if its class has no regular fields
      -- or every procedure and method of its class takes &self, so that the
      -- fields are only set by the initializer
      when (isUnprotected tyMods) $
          getGlobalTypeDef (getLocation anns) clsId >>= \case{
              TypeDefinition (Class _clsKind _ident members _provides _mods) clsAnn ->
                let fields = [fieldIdentifier fld | ClassField fld@(FieldDefinition _ fty _) <- members, (not . portTy . SAST.terminaType) fty]
                    writers = [WritingProcedure (identName member) ak | ClassProcedure ak member _ _ _ <- members, ak /= Immutable]
                      ++ [WritingMethod (identName member) ak | ClassMethod ak member _ _ _ _ <- members, ak /= Immutable] in
                case (fields, writers) of {
                  (field : _, writer : _) -> throwError $ annotateError (getLocation (identAnnotation ident)) (EInvalidUnprotectedResource (identName ident) (clsId, getLocation clsAnn) (identName field) writer);
                  _ -> return ()
                };
              _ -> throwError $ annotateError Internal EExpectedClassType;
            }
      return (SAST.Resource (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    -- | Memory pools 
    TPool {} -> do
      exprty <-
        case mexpr of
          Just e -> throwError $ annotateError (getLocation (getAnnotation e)) EInvalidPoolInitialization
          Nothing   -> return Nothing
      tyMods <- typeModifiers (getLocation anns) PoolDeclaration typeGlobalObject mods
      return (SAST.Resource (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    -- | Deques, which always start empty
    TDeque {} -> do
      exprty <-
        case mexpr of
          Just e -> throwError $ annotateError (getLocation (getAnnotation e)) EDequeInitialized
          Nothing   -> return Nothing
      tyMods <- typeModifiers (getLocation anns) DequeDeclaration typeGlobalObject mods
      return (SAST.Resource (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    -- | Pools of a unit test, which start empty like any pool
    TTestPool {} -> do
      exprty <-
        case mexpr of
          Just e -> throwError $ annotateError (getLocation (getAnnotation e)) (ETestComponentInitialized ty)
          Nothing   -> return Nothing
      tyMods <- typeModifiers (getLocation anns) TestPoolDeclaration typeGlobalObject mods
      return (SAST.Resource (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    -- | Atomic variables
    TAtomic {} -> do
      exprty <-
        case mexpr of
          Just expr -> Just <$> typeAssignmentExpression ty typeGlobalObject expr
          Nothing -> Just <$> typeAssignmentExpression ty typeGlobalObject (StructInitializer [] Nothing (undocumented (getLocation anns)))
      tyMods <- typeModifiers (getLocation anns) AtomicDeclaration typeGlobalObject mods
      return (SAST.Resource (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    -- | Atomic arrays
    TAtomicArray {} -> do
      exprty <-
        case mexpr of
          Just expr -> Just <$> typeAssignmentExpression ty typeGlobalObject expr
          Nothing -> Just <$> typeAssignmentExpression ty typeGlobalObject (StructInitializer [] Nothing (undocumented (getLocation anns)))
      tyMods <- typeModifiers (getLocation anns) AtomicArrayDeclaration typeGlobalObject mods
      return (SAST.Resource (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    _ -> typeNameLoc resolvedTy >>= \loc -> throwError $ annotateError loc (EInvalidResourceType ty)
  
  where

    isUnprotected :: [SAST.Modifier a] -> Bool
    isUnprotected [] = False
    isUnprotected ((Modifier "unprotected" Nothing) : _) = True
    isUnprotected (_ : xs) = isUnprotected xs

typeGlobal (Emitter ident ts mexpr mods anns) = do
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  case ty of
    TGlobal EmitterClass clsId -> do
      unless (emitterInstTy clsId) $
        typeNameLoc resolvedTy >>= \loc -> throwError $ annotateError loc (EEmitterClassNotInstantiable clsId)
      exprty <-
        case mexpr of
          -- If it has an initial value great
          Just expr -> Just <$> typeAssignmentExpression ty typeGlobalObject expr
          -- If it has not, we need to check that the type has actually NO fields
          Nothing -> Just <$> typeAssignmentExpression ty typeGlobalObject (StructInitializer [] Nothing (undocumented (getLocation anns)))
      tyMods <- typeModifiers (getLocation anns) EmitterDeclaration typeGlobalObject mods
      return (SAST.Emitter (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    -- | Emitters of a unit test, which only a case fires
    TTestEmitter {} -> do
      exprty <-
        case mexpr of
          Just e -> throwError $ annotateError (getLocation (getAnnotation e)) (ETestComponentInitialized ty)
          Nothing -> return Nothing
      tyMods <- typeModifiers (getLocation anns) TestEmitterDeclaration typeGlobalObject mods
      return (SAST.Emitter (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    _ -> typeNameLoc resolvedTy >>= \loc -> throwError $ annotateError loc (EInvalidEmitterType ty)
typeGlobal (Channel ident ts mexpr mods anns) = do
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  case ty of
    TMsgQueue _ _ -> do
      exprty <-
        case mexpr of
          -- If it has an initial value great
          Just e -> throwError $ annotateError (getLocation (getAnnotation e)) EInvalidMsgQueueInitialization
          -- If it has not, we need to check that the type has actually NO fields
          Nothing -> return Nothing
      tyMods <- typeModifiers (getLocation anns) ChannelDeclaration typeGlobalObject mods
      return (SAST.Channel (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    -- | Channels of a unit test, which a case reads
    TTestChannel {} -> do
      exprty <-
        case mexpr of
          Just e -> throwError $ annotateError (getLocation (getAnnotation e)) (ETestComponentInitialized ty)
          Nothing -> return Nothing
      tyMods <- typeModifiers (getLocation anns) TestChannelDeclaration typeGlobalObject mods
      return (SAST.Channel (binderIdent ident) resolvedTy exprty tyMods (buildGlobalAnn anns ty))
    _ -> typeNameLoc resolvedTy >>= \loc -> throwError $ annotateError loc (EInvalidChannelType ty)
typeGlobal (Const ident ts expr mods anns) = do
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  globalConstTyOrFail (getLocation anns) ty
  -- | A constant has the type TConstSubtype of the declared one, which marks
  -- it, and every scalar read from it with a constant path, as a constant
  -- expression. Its initializer is typed against that type, which makes every
  -- field and element of it a constant too.
  let constType = TConstSubtype ty
  typed_expr <- typeAssignmentExpression constType typeGlobalObject expr
  tyMods <- typeModifiers (getLocation anns) ConstantDeclaration typeGlobalObject mods
  return (SAST.Const (binderIdent ident) (resolvedTy { SAST.terminaType = constType }) typed_expr tyMods (buildGlobalAnn anns constType))
typeGlobal (ConstExpr ident ts expr mods anns) = do
  resolvedTy <- typeTypeSpecifier (getLocation anns) typeGlobalObject ts
  let ty = SAST.terminaType resolvedTy
  checkTerminaType (getLocation anns) ty
  declTyOrFail (getLocation anns) ty
  typed_expr <- typeAssignmentExpression ty typeGlobalObject expr
  tyMods <- typeModifiers (getLocation anns) ConstantDeclaration typeGlobalObject mods
  return (SAST.ConstExpr (binderIdent ident) resolvedTy typed_expr tyMods (buildGlobalAnn anns ty))

-- | The position of the first name written in a type.
typeNameLoc :: SAST.ResolvedType SemanticAnn -> SemanticMonad Location
typeNameLoc resolvedTy =
  case SAST.typeIdents resolvedTy of
    Ident _ identAnn : _ -> return (getLocation identAnn)
    [] -> throwError $ annotateError Internal EMissingIdentifier
