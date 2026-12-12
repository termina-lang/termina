module Generator.Monadic where

-- Termina Semantic AST
import Semantic.AST as SAST

import qualified Data.Set as S

import qualified Control.Monad.State.Strict as ST
import Semantic.Types ( SemanticAnn )
import qualified Data.Map.Strict as M
import Utils.Annotations

data MonadicTypes = MonadicTypes {
    optionTypes :: S.Set (TerminaType SemanticAnn),
    statusTypes :: S.Set (TerminaType SemanticAnn),
    resultTypes :: M.Map (TerminaType SemanticAnn) (S.Set (TerminaType SemanticAnn, TerminaType SemanticAnn)),
    -- | Map between the generated struct and enum types and their corresponding source files
    generatedTypes :: M.Map (TerminaType SemanticAnn) QualifiedName
  } deriving Show

type MonadicTypesMonad = ST.State MonadicTypes

insertMonadicType ::
  -- | The new element
  TerminaType SemanticAnn 
  -> MonadicTypesMonad ()
insertMonadicType (TOption (TBoxSubtype _)) = return ()
insertMonadicType (TOption ty) = 
  ST.modify $ \st ->
    st {
      optionTypes = S.insert ty (optionTypes st)
    } 
insertMonadicType (TStatus ty) =
  ST.modify $ \st ->
    st {
      statusTypes = S.insert ty (statusTypes st)
    }
insertMonadicType (TResult ty1 ty2) = do
  prevResultTypes <- ST.gets resultTypes
  case M.lookup ty1 prevResultTypes of
    Just tys -> 
      ST.modify $ \st ->
        st {
          resultTypes = M.insert ty1 (S.insert (ty1, ty2) tys) (resultTypes st)
        }
    Nothing ->
      ST.modify $ \st ->
        st {
          resultTypes = M.insert ty1 (S.singleton (ty1, ty2)) (resultTypes st)
        }
  case M.lookup ty2 prevResultTypes of
    Just tys -> 
      ST.modify $ \st ->
        st {
          resultTypes = M.insert ty2 (S.insert (ty1, ty2) tys) (resultTypes st)
        }
    Nothing ->
      ST.modify $ \st ->
        st {
          resultTypes = M.insert ty2 (S.singleton (ty1, ty2)) (resultTypes st)
        }
-- | An array, whether a field, a parameter or a variable, needs the monadic
-- types of its elements.
insertMonadicType (TArray ty _) = insertMonadicType ty
insertMonadicType (TConstSubtype ty) = insertMonadicType ty
insertMonadicType _ = return ()

mapParameterMonadic ::
  -- | The new parameter
  Parameter SemanticAnn
  -> MonadicTypesMonad ()
mapParameterMonadic (Parameter _ (ResolvedType (TReference _ ts) _) _) = insertMonadicType ts
mapParameterMonadic (Parameter _ (ResolvedType ts _) _) = insertMonadicType ts

mapMaybeMonadic ::
  -- | The new element
  Maybe (ResolvedType SemanticAnn)
  -> MonadicTypesMonad ()
mapMaybeMonadic (Just (ResolvedType ts _)) = insertMonadicType ts
mapMaybeMonadic Nothing = return ()

mapStatementMonadic ::
  -- | The new element
  Statement SemanticAnn
  -> MonadicTypesMonad ()
mapStatementMonadic (DeclarationStmt _ _ (ResolvedType ts _) _ _) = insertMonadicType ts
mapStatementMonadic (IfElseStmt condIf elseIfs elseBlk _) =
  -- | Get the monadic types types from the statements
  mapM_ mapStatementMonadic (blockBody . condIfBody $ condIf) >>
  -- | Get the monadic types types from the else if statements
  mapM_ (\(CondElseIf _ (Block stmts' _) _) -> mapM_ mapStatementMonadic stmts') elseIfs >>
  -- | Get the monadic types types from the else statements
  mapM_ (mapM_ mapStatementMonadic . blockBody . condElseBody) elseBlk
mapStatementMonadic (ForLoopStmt _ _ _ _ _ (Block stmts _) _) = mapM_ mapStatementMonadic stmts
mapStatementMonadic (MatchStmt _ cases mDefaultCase _) = do
  mapM_ (\(MatchCase _ _ (Block stmts _) _) -> mapM_ mapStatementMonadic stmts) cases
  case mDefaultCase of
    Just (DefaultCase (Block stmts _) _) -> mapM_ mapStatementMonadic stmts
    Nothing -> return ()
mapStatementMonadic _ = return ()

mapInterfaceProcedureMonadic ::
  -- | The new element
  InterfaceMember SemanticAnn
  -- | The resulting map
  -> MonadicTypesMonad ()
mapInterfaceProcedureMonadic (InterfaceProcedure _ _ params _ _) =
  -- | Get the monadic types types from the parameters
  mapM_ mapParameterMonadic params

mapClassMemberMonadic ::
  -- | The new element
  ClassMember SemanticAnn
  -> MonadicTypesMonad ()
mapClassMemberMonadic (ClassField (FieldDefinition _ (ResolvedType ts _) _)) = insertMonadicType ts
mapClassMemberMonadic (ClassMethod _ _ params maybeRet blkRet _) =
  -- | Get the monadic types types from the return type
  mapMaybeMonadic maybeRet >>
  -- | Get the monadic types types from the parameters
  mapM_ mapParameterMonadic params >>
  -- | Get the monadic types types from the block return type
  mapM_ mapStatementMonadic (blockBody blkRet)
mapClassMemberMonadic (ClassProcedure _ _ params blkRet _) =
  -- | Get the monadic types types from the parameters
  mapM_ mapParameterMonadic params >>
  -- | Get the monadic types types from the block return type
  mapM_ mapStatementMonadic (blockBody blkRet)
mapClassMemberMonadic (ClassViewer _ params maybeRet blkRet _) =
  -- | Get the monadic types types from the return type
  mapMaybeMonadic maybeRet >>
  -- | Get the monadic types types from the parameters
  mapM_ mapParameterMonadic params >>
  -- | Get the monadic types types from the block return type
  mapM_ mapStatementMonadic (blockBody blkRet)
mapClassMemberMonadic (ClassAction _ _ Nothing blkRet _) =
  -- | Get the monadic types types from the block return type
  mapM_ mapStatementMonadic (blockBody blkRet)
mapClassMemberMonadic (ClassAction _ _ (Just param) blkRet _) =
  -- | Get the monadic types types from the parameter
  mapParameterMonadic param >>
  -- | Get the monadic types types from the block return type
  mapM_ mapStatementMonadic (blockBody blkRet)
mapClassMemberMonadic (ClassCase _ _ params blkRet _) =
  -- | Get the monadic types types from the parameters
  mapM_ mapParameterMonadic params >>
  -- | Get the monadic types types from the block return type
  mapM_ mapStatementMonadic (blockBody blkRet)

mapTypeDefMonadic ::
  -- | The new element
  TypeDef SemanticAnn
  -> MonadicTypesMonad ()
mapTypeDefMonadic (Struct _ fields _) =
  -- | Get the monadic types types from the fields
  mapM_ (\(FieldDefinition _ (ResolvedType ts _) _) -> insertMonadicType ts) fields
mapTypeDefMonadic (Enum _ variants _) =
  -- | Get the monadic types types from the fields
  mapM_ (\(EnumVariant _ tss _) -> mapM_ (\(ResolvedType ts _) -> insertMonadicType ts) tss) variants
mapTypeDefMonadic (Class _ _ members _ _) =
  -- | Get the monadic types types from the class members
  mapM_ mapClassMemberMonadic members
mapTypeDefMonadic (Interface _ _ _ members _) =
  -- | Get the monadic types types from the class members
  mapM_ mapInterfaceProcedureMonadic members

mapMonadicTypes ::
  -- | The new element
  AnnASTElement SemanticAnn
  -> MonadicTypesMonad ()
mapMonadicTypes (Function _ params maybeRet blkRet _ _) =
  -- | Get the monadic types types from the parameters
  mapM_ mapParameterMonadic params >>
  -- | Get the monadic types types from the return type (it may return a regular Monadic)
  mapMaybeMonadic maybeRet >>
  -- | Get the monadic types types from the return block
  mapM_ mapStatementMonadic (blockBody blkRet)
mapMonadicTypes (ExternFunction _ params maybeRet _ _ _) =
  -- | Get the monadic types types from the parameters and the return type
  mapM_ mapParameterMonadic params >>
  mapMaybeMonadic maybeRet
mapMonadicTypes (TypeDefinition typeDef _) =
  -- | Get the monadic types types from the type definition
  mapTypeDefMonadic typeDef
mapMonadicTypes (GlobalDeclaration (Resource _ (ResolvedType (TMsgQueue ts _) _) _ _ _)) =
  -- | Get the monadic types types from the message queue type
  insertMonadicType (TOption ts)
mapMonadicTypes (GlobalDeclaration (Const _ (ResolvedType ts _) _ _ _)) =
  -- | Get the monadic type of a constant or of the elements of a constant array
  insertMonadicType (elementsOf ts)

  where

    elementsOf (TConstSubtype ty) = elementsOf ty
    elementsOf (TArray ty _) = elementsOf ty
    elementsOf ty = ty
mapMonadicTypes _ = return ()

mapMonadicTypesAnnotatedProgram ::
  -- | The annotated program
  AnnotatedProgram SemanticAnn
  -> MonadicTypesMonad ()
mapMonadicTypesAnnotatedProgram = mapM_ mapMonadicTypes

emptyMonadicTypes :: MonadicTypes
emptyMonadicTypes = MonadicTypes S.empty S.empty M.empty M.empty

runMapMonadicTypesAnnotatedProgram ::
  -- | The initial state (i.e., the previous monadic types maps)
  MonadicTypes
  -- | The annotated program to map
  -> AnnotatedProgram SemanticAnn
  -> MonadicTypes
runMapMonadicTypesAnnotatedProgram = flip $ ST.execState . mapMonadicTypesAnnotatedProgram