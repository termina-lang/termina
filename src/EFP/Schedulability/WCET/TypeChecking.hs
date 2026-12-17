{-# LANGUAGE FlexibleContexts #-}
module EFP.Schedulability.WCET.TypeChecking where

import qualified Data.Map.Strict as M

import Semantic.Types
import EFP.Schedulability.WCEPath.Types
import EFP.Schedulability.WCET.Types
import Utils.Annotations
import ControlFlow.Architecture.Types
import Control.Monad.Except
import qualified Control.Monad.State as ST
import EFP.Schedulability.WCET.Errors
import EFP.Schedulability.WCET.AST
import Control.Monad
import Configuration.Platform
import ControlFlow.Architecture.Utils
import EFP.Schedulability.Core.Types

data TransPathState = TransPathState
    {
        progArch :: TerminaProgArch SemanticAnn
        , transPathMap :: WCEPathMap WCEPSemAnn
        , transWCETs :: WCETimesMap WCETSemAnn
    } deriving Show

type TransPathMonad = ExceptT WCEPathErrors (ST.State TransPathState)

getTPClass :: Location -> Identifier -> TransPathMonad (TPClass SemanticAnn)
getTPClass loc classId = do
    taskClss <- ST.gets (taskClasses . progArch)
    case M.lookup classId taskClss of
        Just taskCls -> return taskCls
        Nothing -> do
            handlerClss <- ST.gets (handlerClasses . progArch)
            case M.lookup classId handlerClss of
                Just handlerCls -> return handlerCls
                Nothing -> do
                    resourceClss <- ST.gets (resourceClasses . progArch)
                    case M.lookup classId resourceClss of
                        Just resourceCls -> return resourceCls
                        Nothing -> throwError . annotateError loc $ EUnknownClass classId

typeWCET :: TransactionalWCET ParserAnn -> TransPathMonad (TransactionalWCET WCETSemAnn)
typeWCET (TransactionalWCET classId functionId pathName wcet hash ann) = do
    tpClass <- getTPClass (getLocation ann) classId
    let clsLoc = getLocation . classAnns $ tpClass
    if sameSource clsLoc (getLocation ann) then
        return ()
    else
        throwError . annotateError (getLocation ann) $ EClassPathMismatch classId (clsLoc, getLocation ann)
    case M.lookup functionId (classMemberFunctions tpClass) of
        Nothing -> throwError . annotateError (getLocation ann) $ EUnknownMemberFunction functionId (classIdentifier tpClass, getLocation . classAnns $ tpClass)
        Just _ -> do
            trPaths <- ST.gets transPathMap
            case M.lookup (classId, functionId) trPaths of
                Nothing -> throwError . annotateError (getLocation ann) $ EUnknownTransactionalPath functionId classId pathName
                Just funcPaths ->
                    unless (M.member pathName funcPaths) $
                        throwError . annotateError (getLocation ann) $ EUnknownTransactionalPath functionId classId pathName
            return $ TransactionalWCET classId functionId pathName wcet hash (WCETTy (getLocation ann))

typeWCETPlatformAssignment :: WCETPlatformAssignment ParserAnn -> TransPathMonad ()
typeWCETPlatformAssignment (WCETPlatformAssignment plt wcets ann) = do
    case checkPlatform plt of
        Nothing -> throwError . annotateError (getLocation ann) $ EInvalidPlatform plt
        Just _ -> return ()
    ty_wcets <- mapM typeWCET wcets
    mapM_ insertPathWCET ty_wcets

    where

    insertPathWCET path@(TransactionalWCET classId functionId pathName _ _ _) =
        ST.modify $ \s ->
            let newPath = M.singleton (classId, functionId)
                    (M.singleton pathName path) in
            s {
                transWCETs = M.insertWith (M.unionWith M.union) plt newPath (transWCETs s) }

runWCETTypeChecking :: TerminaProgArch SemanticAnn
    -> WCEPathMap WCEPSemAnn
    -> WCETimesMap WCETSemAnn
    -> [WCETPlatformAssignment ParserAnn]
    -> Either WCEPathErrors (WCETimesMap WCETSemAnn)
runWCETTypeChecking arch trPathMap prevMap wcetPltAssig =
    let initialState = TransPathState arch trPathMap prevMap in
    case ST.runState (runExceptT (mapM_ typeWCETPlatformAssignment wcetPltAssig)) initialState of
        (Left err, _) -> Left err
        (_, st) -> Right (transWCETs st)
