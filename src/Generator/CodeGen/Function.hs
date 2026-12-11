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
genFunctionDecl (Function identifier parameters rts _ _ ann) = do
    cRetType <- maybe (return (CTVoid noqual)) (genType noqual) rts
    cParamDecls <- mapM genParameterDeclaration parameters
    doc <- genDoc ann parameters
    return [documented doc (CExtDecl (CEDFunction Nothing [] cRetType (identName identifier) cParamDecls) (buildDeclarationAnn ann True))]
genFunctionDecl (ExternFunction identifier parameters rts mode _ ann) = do
    cRetType <- maybe (return (CTVoid noqual)) (genType noqual) rts
    cParamDecls <- mapM genParameterDeclaration parameters
    let funspecs = [CNoReturn | mode == NoReturn]
    doc <- genDoc ann parameters
    return [documented doc (CExtDecl (CEDFunction Nothing funspecs cRetType (identName identifier) cParamDecls) (buildDeclarationAnn ann True))]
genFunctionDecl item = throwError $ InternalError $ "Not a function: " ++ show item

genFunction :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
genFunction (Function identifier parameters rts (Block stmts _) _ ann) = do
    cRetType <- maybe (return (CTVoid noqual)) (genType noqual) rts
    cParamDecls <- mapM (\(Parameter pid pty _) -> do
        cPty <- genParameterType pty
        return $ genParameterIdentifier (identName pid) @: cPty) parameters
    setCoveredFunction (identName identifier)
    cBody <- foldM (\acc x -> do
        cStmt <- genBlocks x
        return $ acc ++ cStmt) [] stmts
    ignored <- mapM (\(Parameter pid pty _) -> do
        cPty <- genType noqual pty
        return (genParameterIdentifier (identName pid), cPty)) [p | p@(Parameter pid _ _) <- parameters, isIgnoredParameter (identName pid)]
    return [ pre_cr $ function (identName identifier) cParamDecls @-> cRetType $
                    ((trail_cr . block $ genDiscardedParameters ignored ++ cBody) |>> getLocation ann) |>> getLocation ann]
genFunction item = throwError $ InternalError $ "Not a function: " ++ show item
