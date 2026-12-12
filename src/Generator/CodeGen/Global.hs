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
genGlobalDecl (GlobalDeclaration (Resource (Ident identifier _) (ResolvedType ts@(TDeque _ size) _) _ _ ann)) = do
    cTs <- genType noqual ts
    cSize <- genConstExpression size
    doc <- genInstanceDoc identifier ann
    return [CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec (CTArray termina__box_t cSize))
       (Just (dequeItems identifier)) Nothing)) (buildDeclarationAnn ann True),
       documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
       (Just identifier) Nothing)) (buildDeclarationAnn ann False)]
genGlobalDecl (GlobalDeclaration (Resource (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc identifier ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
       (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Channel (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc identifier ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Task (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc identifier ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Handler (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc identifier ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Emitter (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genInstanceDoc identifier ann
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Test (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    doc <- genDoc ann []
    return [documented doc $ CExtDecl (CEDVariable (Just CExtern) (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobalDecl (GlobalDeclaration (Const (Ident identifier _) (ResolvedType ts _) _expr _ ann)) = do
    cTs <- genType constqual ts
    doc <- genDoc ann []
    return [
            documented doc $ pre_cr $ extern (var identifier cTs) |>> getLocation ann
        ]
-- | Constant expressions are already substituted in the semantic phase
genGlobalDecl (GlobalDeclaration (ConstExpr {})) = return []
genGlobalDecl decl = throwError $ InternalError $ "unsupported global declaration: " ++ show decl


genGlobal :: AnnASTElement SemanticAnn -> CGenerator [CFileItem]
-- | A deque comes with the array that holds its boxes
genGlobal (GlobalDeclaration (Resource (Ident identifier _) (ResolvedType ts@(TDeque _ size) _) _ _ ann)) = do
    cTs <- genType noqual ts
    cSize <- genConstExpression size
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec (CTArray termina__box_t cSize))
        (Just (dequeItems identifier)) Nothing)) (buildDeclarationAnn ann True),
        CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann False)]
genGlobal (GlobalDeclaration (Resource (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Channel (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Task (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Handler (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)] 
genGlobal (GlobalDeclaration (Emitter (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobal (GlobalDeclaration (Test (Ident identifier _) (ResolvedType ts _) _ _ ann)) = do
    cTs <- genType noqual ts
    return [CExtDecl (CEDVariable Nothing (CDecl (CTypeSpec cTs)
        (Just identifier) Nothing)) (buildDeclarationAnn ann True)]
genGlobal (GlobalDeclaration (Const (Ident identifier _) (ResolvedType ts _) expr _ ann)) = do
    cTs <- genType constqual ts
    cExpr <- genInitializerExpr expr
    return [
            pre_cr . global $ identifier @: cTs @:= cExpr |>> getLocation ann
        ]
-- | Constant expressions are already substituted in the semantic phase
genGlobal (GlobalDeclaration (ConstExpr {})) = return []
genGlobal decl = throwError $ InternalError $ "unsupported global declaration: " ++ show decl
