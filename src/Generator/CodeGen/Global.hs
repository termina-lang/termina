{-# LANGUAGE FlexibleContexts #-}

module Generator.CodeGen.Global where

import Elaboration.AST
import Generator.LanguageC.AST
import Semantic.Types
import Control.Monad.Except
import Generator.CodeGen.Common
import Generator.LanguageC.Embedded
import Generator.CodeGen.Expression
import Generator.CodeGen.Types (termina__box_t)
import Generator.CodeGen.Doc (genDoc, genInstanceDoc)
import Utils.Annotations

genGlobalDecl :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
genGlobalDecl (GlobalDeclaration (Resource identifier ts@(TDeque _ size) _ _ ann)) = do
    cTs <- genType noqual ts
    cSize <- genConstExpression size
    doc <- genInstanceDoc (identName identifier) ann
    return [CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec (CTArray termina__box_t cSize))
       (Just (dequeItems (identName identifier))) Nothing)) (buildDeclarationAnn ann True),
       documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
       (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann False)]
genGlobalDecl (GlobalDeclaration (Resource identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc (identName identifier) ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
       (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Channel identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc (identName identifier) ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Task identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc (identName identifier) ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Handler identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc (identName identifier) ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Emitter identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc (identName identifier) ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Test identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genDoc ann []
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Const identifier ts _expr _ ann)) = do
    cTs <- genType constqual ts
    doc <- genDoc ann []
    return [
            documented doc $ pre_cr $ extern (var (identName identifier) cTs) |>> getLocation ann
        ]
-- | Constant expressions are already substituted in the semantic phase
genGlobalDecl (GlobalDeclaration (ConstExpr {})) = return []
genGlobalDecl decl = throwError $ InternalError $ "unsupported global declaration: " ++ show decl


genGlobal :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
-- | A deque comes with the array that holds its boxes
genGlobal (GlobalDeclaration (Resource identifier ts@(TDeque _ size) _ _ ann)) = do
    cTs <- genType noqual ts
    cSize <- genConstExpression size
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec (CTArray termina__box_t cSize))
        (Just (dequeItems (identName identifier))) Nothing)) (buildDeclarationAnn ann True),
        CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann False)]
genGlobal (GlobalDeclaration (Resource identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Channel identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Task identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Handler identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Emitter identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobal (GlobalDeclaration (Test identifier ts _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just (identName identifier)) Nothing)) (buildDeclarationAnn ann True)]
genGlobal (GlobalDeclaration (Const identifier ts expr _ ann)) = do
    cTs <- genType constqual ts
    cExpr <- genInitializerExpr expr
    return [
            pre_cr . global $ identName identifier @: cTs @:= cExpr |>> getLocation ann
        ]
-- | Constant expressions are already substituted in the semantic phase
genGlobal (GlobalDeclaration (ConstExpr {})) = return []
genGlobal decl = throwError $ InternalError $ "unsupported global declaration: " ++ show decl
