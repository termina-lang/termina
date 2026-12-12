{-# LANGUAGE FlexibleContexts #-}

module Generator.CodeGen.Function where

import Elaboration.AST
import Generator.LanguageC.AST
import Semantic.Types
import Control.Monad
import Control.Monad.Except
import Generator.CodeGen.Common
import Generator.CodeGen.Statement
import Generator.CodeGen.Coverage (setCoveredFunction)
import Generator.LanguageC.Embedded
import Utils.Annotations
import Generator.CodeGen.Expression
import Generator.CodeGen.Doc (genDoc)


genFunctionDecl :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
genFunctionDecl (Function (Ident identifier _) parameters rts _ _ ann) = do
    cRetType <- maybe (return (CTVoid noqual)) (\(ResolvedType ty _) -> genType noqual ty) rts
    cParamDecls <- mapM genParameterDeclaration parameters
    doc <- genDoc ann parameters
    return [documented doc (CExtDecl (CEDFunction Nothing [] cRetType identifier cParamDecls) (buildDeclarationAnn ann True))]
genFunctionDecl (ExternFunction (Ident identifier _) parameters rts mode _ ann) = do
    cRetType <- maybe (return (CTVoid noqual)) (\(ResolvedType ty _) -> genType noqual ty) rts
    cParamDecls <- mapM genParameterDeclaration parameters
    let funspecs = [CNoReturn | mode == NoReturn]
    doc <- genDoc ann parameters
    return [documented doc (CExtDecl (CEDFunction Nothing funspecs cRetType identifier cParamDecls) (buildDeclarationAnn ann True))]
genFunctionDecl item = throwError $ InternalError $ "Not a function: " ++ show item

genFunction :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
genFunction (Function (Ident identifier _) parameters rts (Block stmts _) _ ann) = do
    cRetType <- maybe (return (CTVoid noqual)) (\(ResolvedType ty _) -> genType noqual ty) rts
    cParamDecls <- mapM (\(Parameter (Ident pid _) (ResolvedType pty _) _) -> do
        cPty <- genParameterType pty
        return $ genParameterIdentifier pid @: cPty) parameters
    setCoveredFunction identifier
    cBody <- foldM (\acc x -> do
        cStmt <- genBlocks x
        return $ acc ++ cStmt) [] stmts
    ignored <- mapM (\(Parameter (Ident pid _) (ResolvedType pty _) _) -> do
        cPty <- genType noqual pty
        return (genParameterIdentifier pid, cPty)) [p | p@(Parameter (Ident pid _) _ _) <- parameters, isIgnoredParameter pid]
    return [ pre_cr $ function identifier cParamDecls @-> cRetType $
                    ((trail_cr . block $ genDiscardedParameters ignored ++ cBody) |>> getLocation ann) |>> getLocation ann]
genFunction item = throwError $ InternalError $ "Not a function: " ++ show item
