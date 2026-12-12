{-# LANGUAGE FlexibleContexts #-}

module ControlFlow.Architecture.Utils where

import Lowering.AST
import ControlFlow.Architecture.Types
import qualified Data.Map.Strict as M
import Data.List (group, sort, foldl')
import Control.Monad.Except
import ControlFlow.Architecture.Errors
import Semantic.Types
import Utils.Annotations
import Data.Maybe (catMaybes, isJust)
import qualified Data.Set as S
import Utils.Graph (findDisjointPaths, reverseGraph, FindDisPathsError(..))
import Control.Monad.State

-- | A test with test instances is a unit test, and one without them is concurrent
isUnitTest :: TerminaProgArch a -> Bool
isUnitTest tp = not (M.null (testInstances tp))

-- | The level of a build: none for an application, which has the same
-- architecture as a concurrent test
testLevelOf :: Bool -> TerminaProgArch a -> Maybe TestLevel
testLevelOf testBuild tp =
    if not testBuild then Nothing
    else if isUnitTest tp then Just UnitTest
    else Just ConcurrentTest

getEmitterIdentifier :: TPEmitter a -> Identifier
getEmitterIdentifier (TPInterruptEmitter ident _) = ident
getEmitterIdentifier (TPPeriodicTimerEmitter ident _ _ _) = ident
getEmitterIdentifier (TPSystemInitEmitter ident _) = ident
getEmitterIdentifier (TPSystemExceptEmitter ident _) = ident

classMemberFunctions :: TPClass a -> M.Map Identifier (TPFunction a)
classMemberFunctions tpClass =
  M.unions [
    classMethods tpClass,
    classProcedures tpClass,
    classViewers tpClass,
    classActions tpClass,
    classCases tpClass
  ]

-- | Every block of a body, those inside branches and loops included
blocksIn :: [BasicBlock a] -> [BasicBlock a]
blocksIn = concatMap (\blk -> blk : nested blk)

  where

    nested (IfElseBlock (CondIf _ ifBlk _) elseIfs mElse _) =
        blocksIn (blockBody ifBlk)
        ++ concat [blocksIn (blockBody blk) | CondElseIf _ blk _ <- elseIfs]
        ++ maybe [] (blocksIn . blockBody . condElseBody) mElse
    nested (MatchBlock _ cases mDefault _) =
        concat [blocksIn (blockBody blk) | MatchCase _ _ blk _ <- cases]
        ++ maybe [] (\(DefaultCase blk _) -> blocksIn (blockBody blk)) mDefault
    nested (ForLoopBlock _ _ _ _ _ blk _) = blocksIn (blockBody blk)
    nested _ = []

getViewers :: [ClassMember a] -> M.Map Identifier (TPFunction a)
getViewers = foldl' (\acc member ->
  case member of
    ClassViewer identifier params mRetTy blk ann ->
      M.insert (identName identifier) (TPFunction (identName identifier) params mRetTy blk ann) acc
    _ -> acc
  ) M.empty

getMethods :: [ClassMember a] -> M.Map Identifier (TPFunction a)
getMethods = foldl' (\acc member ->
  case member of
    ClassMethod _ak identifier params mRetTy blk ann  ->
      M.insert (identName identifier) (TPFunction (identName identifier) params mRetTy blk ann)   acc
    _ -> acc
  ) M.empty

getProcedures :: [ClassMember a] -> M.Map Identifier (TPFunction a)
getProcedures = foldl' (\acc member ->
  case member of
    ClassProcedure _ak identifier params blk ann ->
      M.insert (identName identifier) (TPFunction (identName identifier) params Nothing blk ann) acc
    _ -> acc
  ) M.empty

getActions :: [ClassMember a] -> M.Map Identifier (TPFunction a)
getActions = foldl' (\acc member ->
  case member of
    ClassAction _ak identifier Nothing blk ann ->
      M.insert (identName identifier) (TPFunction (identName identifier) [] Nothing blk ann) acc
    ClassAction _ak identifier (Just param) blk ann ->
      M.insert (identName identifier) (TPFunction (identName identifier) [param] Nothing blk ann) acc
    _ -> acc
  ) M.empty

getCases :: [ClassMember a] -> M.Map Identifier (TPFunction a)
getCases = foldl' (\acc member ->
  case member of
    ClassCase _ak identifier params blk ann ->
      M.insert (identName identifier) (TPFunction (identName identifier) params Nothing blk ann) acc
    _ -> acc
  ) M.empty

getAccessPorts :: [ClassMember a] -> M.Map Identifier (TerminaType a, a)
getAccessPorts = foldl' (\acc member ->
  case member of
    ClassField (FieldDefinition fid fty ann) ->
      case terminaType fty of
        TAccessPort ty -> M.insert (identName fid) (ty, ann) acc
        _ -> acc
    _ -> acc
  ) M.empty

getInputPorts :: [ClassMember a] -> M.Map Identifier (TerminaType a, Identifier)
getInputPorts = foldl' (\acc member ->
  case member of
    ClassField (FieldDefinition fid fty _) ->
      case terminaType fty of
        TInPort dataTy action -> M.insert (identName fid) (dataTy, action) acc
        _ -> acc
    _ -> acc
  ) M.empty

getSinkPorts :: [ClassMember a] -> M.Map Identifier (TerminaType a, Identifier)
getSinkPorts = foldl' (\acc member ->
  case member of
    ClassField (FieldDefinition fid fty _) ->
      case terminaType fty of
        TSinkPort dataTy action -> M.insert (identName fid) (dataTy, action) acc
        _ -> acc
    _ -> acc
  ) M.empty

getOutputPorts :: [ClassMember a] -> M.Map Identifier (TerminaType a)
getOutputPorts = foldl' (\acc member ->
  case member of
    ClassField (FieldDefinition fid fty _) ->
      case terminaType fty of
        TOutPort dataTy -> M.insert (identName fid) dataTy acc
        _ -> acc
    _ -> acc
  ) M.empty

getPortType :: Identifier -> [ClassMember a] -> TerminaType a
getPortType ident [] = error $ "Internal error: no port with identifier " ++ ident
getPortType ident (member : members) =
  case member of
    ClassField (FieldDefinition fid fty _) | identName fid == ident -> terminaType fty
    _ -> getPortType ident members

getClassMembers :: TypeDef a -> [ClassMember a]
getClassMembers (Class _ _ members _ _) = members
getClassMembers _ = error "Internal error: getClassMembers called with the non-class type definition"

getConnectedEmitters :: TerminaProgArch a -> [TPEmitter a]
getConnectedEmitters tp =
  filter (\emitter -> M.member (getEmitterIdentifier emitter) (emitterTargets tp)) $ M.elems (emitters tp)

genResourceUsageGraph :: TerminaProgArch a -> M.Map Identifier [Identifier]
genResourceUsageGraph progArchitecture = S.toList <$> resDependenciesMap

  where

    -- | This function returns a map of resource dependencies. The key is the
    -- resource identifier and the value is the set of resources that the
    -- resource depends on.
    resDependenciesMap :: M.Map Identifier (S.Set Identifier)
    resDependenciesMap =
      let initialMap = M.fromList $
            map (, S.empty) (M.keys (pools progArchitecture)) ++
            map (, S.empty) (M.keys (testPools progArchitecture)) ++
            map (, S.empty) (M.keys (atomics progArchitecture)) ++
            map (, S.empty) (M.keys (atomicArrays progArchitecture)) ++
            map (, S.empty) (M.keys (deques progArchitecture))
          unprotectedResources = M.filter isUnprotected (resources progArchitecture)
          protectedResources = M.filter (not . isUnprotected) (resources progArchitecture)

          -- | Resolve a set of access-port connections to the resources they
          -- ultimately depend on. A connection to an unprotected resource is
          -- replaced by the resources that the unprotected resource itself
          -- accesses, repeatedly while those are unprotected too, because
          -- unprotected resources are not nodes of the dependency graph. This
          -- must be applied to the access ports of resources, tasks and
          -- handlers alike, so that a resource reached only through a chain
          -- of unprotected resources is not left without a path to the
          -- entity that uses it.
          inlineUnprotected aps = concatMap (resolve S.empty . fst) (M.elems aps)

          resolve visited usedRes =
                case M.lookup usedRes unprotectedResources of
                  Just (TPResource _ _ usedAps _ _ _) ->
                    if S.member usedRes visited then
                      []
                    else
                      concatMap (resolve (S.insert usedRes visited) . fst) (M.elems usedAps)
                  Nothing ->
                    [usedRes]

          resoucesGraph = foldr (\(TPResource identifier _ aps _ _ _) acc ->
                M.insert identifier (S.fromList (inlineUnprotected aps)) acc) initialMap (M.elems protectedResources)
          tasksGraph = foldr (\(TPTask identifier _ _ _ _ apConns _ _ _) acc ->
              M.insert identifier (S.fromList (inlineUnprotected apConns)) acc
            ) resoucesGraph (M.elems (tasks progArchitecture))
          handlersGraph = foldr (\(TPHandler identifier _ _ _ apConns _ _ _) acc ->
              M.insert identifier (S.fromList (inlineUnprotected apConns)) acc
            ) tasksGraph (M.elems (handlers progArchitecture))

      in
        handlersGraph


-- | Obtains the required locking mechanisms for the resources in the program architecture.
-- This function analyzes resource dependencies and determines the appropriate locking strategy
-- based on the system architecture and access patterns.
--
-- The locking strategy is determined by:
-- 1. Whether the resource is atomic (no locking needed)
-- 2. The types of components accessing the resource (tasks, handlers, or the handler attached to the initial event)
-- 3. The priority levels of tasks accessing the resource

newtype ResLockingSt = ResLockingSt
  {
    resLockingMap :: ResourceLockingMap
  }

-- Monad to compute.
-- Error TopSortError and State TopSt
type ResLockingMonad = State ResLockingSt

genResourceLockings :: TerminaProgArch a -> ResourceLockingMap
genResourceLockings programArchitecture =
  evalState (genResourceLockingsInternal programArchitecture >> gets resLockingMap) (ResLockingSt M.empty)

-- | The resources, pools, atomics and deques that a component reaches,
-- directly or through other resources, in order of name.
reachableResources :: TerminaProgArch a -> Identifier -> [Identifier]
reachableResources programArchitecture component =
    S.toList (reach S.empty (M.findWithDefault [] component usageGraph))

    where

        usageGraph = genResourceUsageGraph programArchitecture

        reach :: S.Set Identifier -> [Identifier] -> S.Set Identifier
        reach visited [] = visited
        reach visited (r : rs)
            | S.member r visited = reach visited rs
            | otherwise = reach (S.insert r visited) (M.findWithDefault [] r usageGraph ++ rs)

-- | Checks if a handler is the one connected to system_except
isExceptHandler :: TerminaProgArch a -> Identifier -> Bool
isExceptHandler programArchitecture ident =
    case M.lookup "system_except" (emitterTargets programArchitecture) of
        Just (ident', _, _) -> ident == ident'
        Nothing -> False

-- | The resources and pools that the handler connected to system_except
-- reaches, directly or through other resources, and that are protected by a
-- lock. The runtime withdraws their protection before it calls the handler.
getExceptProtectedResources :: TerminaProgArch a -> [Identifier]
getExceptProtectedResources programArchitecture =
    case M.lookup "system_except" (emitterTargets programArchitecture) of
        Nothing -> []
        Just (handler, _, _) ->
            filter isProtected (reachableResources programArchitecture handler)

    where

        resLockMap = genResourceLockings programArchitecture

        isProtected :: Identifier -> Bool
        isProtected r = case M.lookup r resLockMap of
            Just ResourceLockNone -> False
            Just _ -> True
            Nothing -> False

genResourceLockingsInternal :: TerminaProgArch a -> ResLockingMonad ()
genResourceLockingsInternal programArchitecture =
  let resIds = M.keys $ resources programArchitecture
      poolIds = M.keys (pools programArchitecture) ++ M.keys (testPools programArchitecture)
      atomicIds = M.keys (atomics programArchitecture) ++ M.keys (atomicArrays programArchitecture)
      dequeIds = M.keys (deques programArchitecture) in
  mapM_ processResource (resIds ++ poolIds ++ atomicIds ++ dequeIds)

  where

    reversedGraph = reverseGraph $ genResourceUsageGraph programArchitecture

    processResource ::
        Identifier -- ^ Resource identifier
        -> ResLockingMonad ResourceLock
    processResource resId = do
      resLockMap <- gets resLockingMap
      case M.lookup resId resLockMap of
        Just resLock -> return resLock
        Nothing ->
          if isAtomic resId || isDeque resId || isUnprotectedResource resId then
              -- Atomic resources don't need locking, and a deque is only
              -- accessed by the one element connected to it
              let resLock = ResourceLockNone in
              modify (\st ->
                st { resLockingMap = M.insert resId resLock (resLockingMap st) }) >> return resLock
          else do
            -- Non-atomic resources need appropriate locking based on their dependencies
            case findDisjointPaths reversedGraph resId of
              -- | A resource without users in the graph is reached only by test
              -- instances, which are not nodes of the graph, directly or
              -- through unprotected resources, or by nobody: none of them
              -- runs concurrently with another user
              Left (EFDPNoDependencies _) ->
                let resLock = ResourceLockNone in
                modify (\st ->
                  st { resLockingMap = M.insert resId resLock (resLockingMap st) }) >> return resLock
              Left err -> error $ "error findDisjointPaths: " ++ show reversedGraph ++ " " ++ show resId ++ " " ++ show err
              Right [] -> error $ "Internal error: no paths found for resource " ++ resId
              Right [_] ->
                -- Atomic resources don't need locking
                let resLock = ResourceLockNone in
                modify (\st ->
                  st { resLockingMap = M.insert resId resLock (resLockingMap st) }) >> return resLock
              Right paths -> do
                let dest = head <$> paths
                -- We must filter out the initialization handler, as it does not require locking,
                -- the handler of system_except, which runs with every other user stopped and the
                -- protection of what it reaches withdrawn, and the resources that only a test
                -- instance reaches, where a path ends
                let filteredDest = filter (\d -> not (isInitHandler d) && not (isExceptHandler programArchitecture d) && isTaskOrHandler d) dest
                 -- Determine the locking mechanism based on the access patterns
                resLock <- case filteredDest of
                  [] -> return ResourceLockNone
                  _ -> getResLocking filteredDest
                modify (\st ->
                  st { resLockingMap = M.insert resId resLock (resLockingMap st) }) >> return resLock

    -- | Checks if a resource is atomic (either a single atomic variable or an atomic array)
    isAtomic :: Identifier -> Bool
    isAtomic identifier = do
        case M.lookup identifier (atomics programArchitecture) of
            Just _ -> True
            Nothing -> isJust $ M.lookup identifier (atomicArrays programArchitecture)

    isDeque :: Identifier -> Bool
    isDeque identifier = M.member identifier (deques programArchitecture)

    isTaskOrHandler :: Identifier -> Bool
    isTaskOrHandler identifier =
        M.member identifier (tasks programArchitecture) || M.member identifier (handlers programArchitecture)

    isUnprotectedResource :: Identifier -> Bool
    isUnprotectedResource identifier =
        maybe False isUnprotected (M.lookup identifier (resources programArchitecture))

    -- | Checks if a handler is the system initialization handler
    isInitHandler :: Identifier -> Bool
    isInitHandler ident =
        case M.lookup "system_init" (emitterTargets programArchitecture) of
            Just (ident', _, _) -> ident == ident'
            Nothing -> False

    -- | Obtains the locking mechanism that must be used for a resource
    getResLocking :: [Identifier] -> ResLockingMonad ResourceLock
    getResLocking [] = error "Internal error: empty resource list in getResLocking"
    getResLocking [_] = return ResourceLockNone
    getResLocking (ident: ids) = do
        case M.lookup ident (handlers programArchitecture) of
            Just _ -> return ResourceLockIrq
            Nothing -> case M.lookup ident (tasks programArchitecture) of
                Just tsk -> getResLocking' (getPriority tsk) ids
                Nothing ->
                  error $ "Internal error: resource not found in usage map: " ++ ident


    getResLocking' :: TInteger -> [Identifier] -> ResLockingMonad ResourceLock
    -- | If we have reach the end of the list, it means that there are at least two different tasks that
    -- access the resource. We are going to force the use of the priority ceiling algorithm. In the
    -- (hopefully near) future, we will support algorithm selection via the configuration file.
    getResLocking' ceilPrio [] = return $ ResourceLockMutex ceilPrio
    getResLocking' ceilPrio (ident : ids) =
        case M.lookup ident (handlers programArchitecture) of
            Just _ -> return ResourceLockIrq
            Nothing -> case M.lookup ident (tasks programArchitecture) of
                Just tsk ->
                    getResLocking' (min ceilPrio (getPriority tsk)) ids
                Nothing ->
                    error $ "Internal error: resource not found in usage map: " ++ ident


getGlobDeclModules :: TerminaProgArch a -> [QualifiedName]
getGlobDeclModules progArchitecture =
  map head . group . sort $ taskModules
    ++ handlerModules
    ++ catMaybes resourceModules
    ++ poolModules
    ++ atomicModules
    ++ atomicArrayModules
    ++ dequeModules
    ++ testModules
  where
    taskModules = map taskModule $ M.elems (tasks progArchitecture)
    testModules = map testInstanceModule (M.elems (testInstances progArchitecture))
      ++ map poolModule (M.elems (testPools progArchitecture))
    handlerModules = map handlerModule $ M.elems (handlers progArchitecture)
    resourceModules = map resourceModule $ M.elems (resources progArchitecture)
    poolModules = map poolModule $ M.elems (pools progArchitecture)
    atomicModules = map atomicModule $ M.elems (atomics progArchitecture)
    atomicArrayModules = map atomicArrayModule $ M.elems (atomicArrays progArchitecture)
    dequeModules = map dequeModule $ M.elems (deques progArchitecture)

    -- | This function returns the module name of a pool
    poolModule :: TPPool a -> QualifiedName
    poolModule (TPPool _ _ _ modName _) = modName

    -- | This function returns the module name of an atomic
    atomicModule :: TPAtomic a -> QualifiedName
    atomicModule (TPAtomic _ _ modName _) = modName

    -- | This function returns the module name of an atomic array
    atomicArrayModule :: TPAtomicArray a -> QualifiedName
    atomicArrayModule (TPAtomicArray _ _ _ modName _) = modName

    -- | This function returns the module name of a deque
    dequeModule :: TPDeque a -> QualifiedName
    dequeModule (TPDeque _ _ _ modName _) = modName

-- | This function returns the type of an object. The type is extracted from the
-- object's semantic annotation. The function assumes that the object is well-typed
-- and that the semantic annotation is correct. If the object is not well-typed, the
-- function will throw an error.
getObjType :: (MonadError ArchitectureError m) => Object SemanticAnn -> m (TerminaType SemanticAnn)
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
getExprType :: (MonadError ArchitectureError m) => Expression SemanticAnn -> m (TerminaType SemanticAnn)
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
getPortName :: (MonadError ArchitectureError m) => Object SemanticAnn -> m Identifier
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

getObjOptionBoxName :: (MonadError ArchitectureError m) => Object SemanticAnn -> m Identifier
getObjOptionBoxName obj@(Name name _) = do
  ty <- getObjType obj
  case ty of
    TOption (TBoxSubtype _) -> return name
    TReference Mutable (TOption (TBoxSubtype _)) -> return name
    _ -> throwError $ annotateError Internal EExpectedOptionBoxType
getObjOptionBoxName (Dereference expr _) = getObjOptionBoxName expr
getObjOptionBoxName _ = throwError $ annotateError Internal EExpectedOptionBoxType

getObjBoxName :: (MonadError ArchitectureError m) => Object SemanticAnn -> m Identifier
getObjBoxName obj@(Name name _) = do
  ty <- getObjType obj
  case ty of
    TBoxSubtype _ -> return name
    _ -> throwError $ annotateError Internal EExpectedBoxSubtype
getObjBoxName _ = throwError $ annotateError Internal EExpectedBoxSubtype

getExprOptionBoxName :: (MonadError ArchitectureError m) => Expression SemanticAnn -> m Identifier
getExprOptionBoxName (AccessObject obj) = getObjOptionBoxName obj
getExprOptionBoxName (ReferenceExpression _ak obj _ann) = getObjOptionBoxName obj
getExprOptionBoxName _ = throwError $ annotateError Internal EExpectedOptionBoxType

getExprBoxName :: (MonadError ArchitectureError m) => Expression SemanticAnn -> m Identifier
getExprBoxName (AccessObject obj) = getObjBoxName obj
getExprBoxName _ = throwError $ annotateError Internal EExpectedBoxSubtype

getInBox :: InOptionBox a -> InBox a
getInBox (InOptionBoxAlloc ident ann) = InBoxAlloc ident ann
getInBox (InOptionBoxProcedureCall procId idx) = InBoxProcedureCall procId idx
getInBox (InOptionBoxProcedureOut port procId idx ann) = InBoxProcedureOut port procId idx ann
getInBox (InOptionBoxDeque ident _ann) = InBoxDeque ident
getInBox (InOptionBoxRejected inBox) = inBox
getInBox (InOptionBoxSome inBox) = inBox

-- | The sources of the boxes that a deque may hold: the boxes put into it, and,
-- for the ones taken from another deque of the class, the sources of that deque.
-- A box taken from a deque and put back into it is not a source.
dequeSources :: BoxOutputInputMaps a -> Identifier -> [(a, InBox a)]
dequeSources ioMaps deque = go (S.singleton deque) [deque]

    where

        go _ [] = []
        go visited (s : rest) =
            let puts = M.findWithDefault [] s (outBoxDeque ioMaps)
                next = S.toList (S.fromList [s' | (_, InBoxDeque s') <- puts, not (S.member s' visited)])
                others = [boxPut | boxPut@(_, inBox) <- puts, not (isDequeSource inBox)]
            in others ++ go (foldr S.insert visited next) (rest ++ next)

        isDequeSource (InBoxDeque _) = True
        isDequeSource _ = False

getInterruptEmittersToTasks :: TerminaProgArch a -> [TPEmitter a]
getInterruptEmittersToTasks progArchitecture = foldl (\acc emitter ->
    case emitter of
        TPInterruptEmitter identifier _ ->
            case M.lookup identifier (emitterTargets progArchitecture) of
                Just (entity, _port, _) ->
                    case M.lookup entity (tasks progArchitecture) of
                        Just _ -> emitter : acc
                        Nothing -> acc
                Nothing -> acc
        _ -> acc
    ) [] (getConnectedEmitters progArchitecture)

getPeriodicTimersToTasks :: TerminaProgArch a -> [TPEmitter a]
getPeriodicTimersToTasks progArchitecture = foldl (\acc emitter ->
    case emitter of
        TPPeriodicTimerEmitter identifier _ _ _ ->
            case M.lookup identifier (emitterTargets progArchitecture) of
                Just (entity, _port, _) ->
                    case M.lookup entity (tasks progArchitecture) of
                        Just _ -> emitter : acc
                        Nothing -> acc
                Nothing -> acc
        _ -> acc
    ) [] (getConnectedEmitters progArchitecture)

-- | Returns the value of the "priority" modifier. The type checker rejects a
-- task without one (SE-217) and the constant folding leaves its value as a
-- literal.
getPriority :: TPTask a -> TInteger
getPriority = getPriority' . taskModifiers

  where

    getPriority' :: [Modifier a] -> TInteger
    getPriority' [] = error "Internal error: task without a priority modifier"
    getPriority' ((Modifier "priority" (Just (Literal (I priority _) _))) : _) = priority
    getPriority' ((Modifier "priority" _ ) : _) = error "Internal error: invalid priority modifier value"
    getPriority' (_ : modifiers) = getPriority' modifiers


-- | Returns the value of the "stack_size" modifier, if present in the list of modifiers.
-- If not, it returns the default stack size of the platform, given as the first argument.
getStackSize :: Integer -> TPTask a -> TInteger
getStackSize defaultSize = getStackSize' . taskModifiers

  where

    getStackSize' :: [Modifier a] -> TInteger
    getStackSize' [] = TInteger defaultSize DecRepr
    getStackSize' ((Modifier "stack_size" (Just (Literal (I stackSize _) _))) : _) = stackSize
    getStackSize' ((Modifier "stack_size" _ ) : _) = error "Internal error: invalid stack_size modifier value"
    getStackSize' (_ : modifiers) = getStackSize' modifiers

isUnprotected :: TPResource a -> Bool
isUnprotected (TPResource _ _ _ modifiers _ _) = isUnprotected' modifiers

  where

    isUnprotected' :: [Modifier a] -> Bool
    isUnprotected' [] = False
    isUnprotected' ((Modifier "unprotected" Nothing) : _) = True
    isUnprotected' (_ : xs) = isUnprotected' xs