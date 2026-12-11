{-# LANGUAGE FlexibleContexts #-}

module Generator.CodeGen.Application.Initialization where

import Generator.LanguageC.AST
import Generator.CodeGen.Common
import Configuration.Platform (Platform)
import System.FilePath
import Elaboration.AST
import Semantic.Types
import Generator.CodeGen.Statement
import Control.Monad.Except (runExceptT)
import Configuration.Configuration
import Generator.LanguageC.Embedded
import Generator.Monadic (emptyMonadicTypes)
import Control.Monad.State
import qualified Data.Set as S
import qualified Data.Map.Strict as M
import Utils.Annotations
import Generator.CodeGen.Types
import Generator.CodeGen.Expression
import Generator.CodeGen.Application.Config (genConfigPathName)

genInitializeObj :: Location -> Bool -> Global SemanticAnn -> CGenerator [CCompoundBlockItem]
genInitializeObj loc before (Resource identifier ty@(TAtomic {}) (Just expr) _ _) = do
    cType <- genType noqual ty
    let cObj = identName identifier @: cType
    genAtomicInitialization loc before 0 cObj expr
genInitializeObj loc before (Resource identifier ty@(TAtomicArray {}) (Just expr) _ _) = do
    cType <- genType noqual ty
    let cObj = identName identifier @: cType
    genAtomicArrayInitialization loc before 0 cObj expr
-- | A deque starts empty, over the array that holds its boxes
genInitializeObj loc before (Resource identifier (TDeque _ size) _ _ _) = do
    cSize <- genConstExpression size
    let initCall = termina__deque__init @@
            [addrOf (identName identifier @: termina__deque_t), dequeItems (identName identifier) @: CTArray termina__box_t cSize, cSize] |>> loc
    if before
        then return [pre_cr initCall |>> loc]
        else return [no_cr initCall |>> loc]
-- | The lock of a TestPool is the one of the pool inside it
genInitializeObj loc before (Resource identifier (TTestPool {}) _ _ _) = do
    let cLockNone =
            ((identName identifier @: typeDef testPool) @. "pool" @: termina__pool_t) @. resourceLockTypeField @: termina__resource_lock_type_t
                @. "type" @: enumFieldType @= "termina__resource_lock_type__none" @: enumFieldType
    if before
        then return [pre_cr cLockNone |>> loc]
        else return [no_cr cLockNone |>> loc]
genInitializeObj loc before (Resource identifier _ mexpr _ _) = do
    let cObj = identName identifier @: typeDef (identName identifier)
    let cLockNone = 
            cObj @. resourceLockTypeField @: termina__resource_lock_type_t @. "type" @: enumFieldType
                @= "termina__resource_lock_type__none" @: enumFieldType
    case mexpr of
        Just expr -> do
            strInitialization <- genStructAssign loc False 0 cObj expr
            if before
                then return $ pre_cr cLockNone : strInitialization
                else return $ no_cr cLockNone : strInitialization
        Nothing -> do
            -- If no expression is provided, we initialize the object with a default value
            if before
                then return [pre_cr cLockNone]
                else return [no_cr cLockNone]
genInitializeObj loc before (Task identifier _ (Just expr) _ _) = do
    let cObj = identName identifier @: typeDef (identName identifier)
    genStructAssign loc before 0 cObj expr
genInitializeObj loc before (Handler identifier _ (Just expr) _ _) = do
    let cObj = identName identifier @: typeDef (identName identifier)
    genStructAssign loc before 0 cObj expr
genInitializeObj loc before (Emitter identifier _ (Just expr) _ _) = do
    let cObj = identName identifier @: typeDef (identName identifier)
    genStructAssign loc before 0 cObj expr
genInitializeObj loc before (Test identifier _ (Just expr) _ _) = do
    let cObj = identName identifier @: typeDef (identName identifier)
    genStructAssign loc before 0 cObj expr
genInitializeObj _ _ _ = return []

genInitFile :: QualifiedName -> [(QualifiedName, AnnotatedProgram SemanticAnn)] -> CGenerator CFile
genInitFile mName prjprogs = do
    items <- genItems (concat [objs | (_, objs) <- globals])
    let initFunction = [
                pre_cr $ function initFunctionName [] @-> void $ 
                    trail_cr . block $
                        items ++ [pre_cr (_return Nothing)]
            ]
    return $ CSourceFile mName (includeTermina : includeConfig : includes ++ initFunction)

    where
        globals = map (\(mn, elems) -> (mn, [g | (GlobalDeclaration g) <- elems])) prjprogs
        modsWithGlobals = filter (\(_, objs) -> not (null objs)) globals
        incs = map fst modsWithGlobals
        includes = genIncludes incs

        initFunctionName = terminafy $ "app" <::> "init_globals"

        includeTermina = CPPDirective (CPPInclude True ("termina" <.> "h")) (internalAnn (CPPDirectiveAnn True Nothing))

        -- | The identifiers of the deployment. The OSAL API does not include
        -- config.h, so that the modules do not depend on it.
        includeConfig = CPPDirective (CPPInclude False genConfigPathName) (internalAnn (CPPDirectiveAnn False Nothing))

        -- Generate include preprocessor directives for the modules
        genIncludes :: [QualifiedName] -> [CFileItem]
        genIncludes [] = []
        genIncludes (inc:xincs) = 
            CPPDirective (CPPInclude False (inc <.> "h")) (internalAnn (CPPDirectiveAnn True Nothing)) : genIncludes' xincs
        
        genIncludes' :: [QualifiedName] -> [CFileItem]
        genIncludes' [] = []
        genIncludes' (inc:xincs) =
            CPPDirective (CPPInclude False (inc <.> "h")) (internalAnn (CPPDirectiveAnn False Nothing)) : genIncludes' xincs

        genItems :: [Global SemanticAnn] -> CGenerator [CCompoundBlockItem]
        genItems [] = return []
        genItems (obj:objs) = do
            items <- genInitializeObj Internal True obj
            rest <- concat <$> traverse (genInitializeObj Internal False) objs
            return $ items ++ rest

runGenInitFile :: 
    TerminaConfig 
    -> Platform
    -> QualifiedName 
    -> [(QualifiedName, AnnotatedProgram SemanticAnn)] -> Either CGeneratorError CFile 
runGenInitFile config plt initFilePath prjprogs = 
    case runState (runExceptT (genInitFile initFilePath prjprogs)) 
        (CGeneratorEnv initFilePath S.empty emptyMonadicTypes config plt False Nothing M.empty) of
    (Left err, _) -> Left err
    (Right file, _) -> Right file