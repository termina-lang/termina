module ControlFlow.SideEffects where

import ControlFlow.SideEffects.Monad
  (SideEffectsMonad, SideEffectsEnv, runSideEffects, getMutableSelfMethods, getEffectful,
   startClass, startCallable, noteEffect, endFunction, endMember, effectfulFunctions,
   getSelfAccess)
import ControlFlow.SideEffects.Errors (SideEffectsError, Error(..), Effect(..))
import Elaboration.AST
import Elaboration.Obligations (CheckKind(..))
import Elaboration.Traversal
  (Child'(..), childExpressions, expressionChildren, indexExpressions, objectPath)
import ControlFlow.Dataflow (Transfer'(..), walkForward)
import Semantic.Types
import Semantic.Utils (mayAlias, stepBy, AccessPath, AccessStep(..))
import Utils.Annotations (Location, getLocation, getAnnotation, annotateError)
import Configuration.Platform (Platform)
import Control.Applicative ((<|>))
import Control.Monad (when, forM_)
import Control.Monad.Except (throwError)
import qualified Data.Map as M
import qualified Data.Set as S
import Data.Maybe (listToMaybe, mapMaybe)

-- | The objects a call mutates: the arguments it passes to its @&mut@
-- parameters (their access paths). A call is effectful exactly when this is
-- non-empty. Only explicit @&mut@ parameters count; a @&mut self@ receiver is
-- not a persistent side effect on a caller object.
callMutations :: Expression SemanticAnn -> [AccessPath]
callMutations e = case e of
  FunctionCall _ args ann              -> mutated ann args
  MemberFunctionCall _ _ args ann      -> mutated ann args
  DerefMemberFunctionCall _ _ args ann -> mutated ann args
  _                                    -> []

  where

    mutated :: SemanticAnn -> [Expression SemanticAnn] -> [AccessPath]
    mutated (SemanticAnn (ETy (AppType ps _)) _) args =
      [ path
      | (p, arg) <- zip ps args
      , isMutableRef (paramType p)
      , Just (Mutable, path, _) <- [passedReference arg]
      ]
    mutated _ _ = []

    isMutableRef :: TerminaType SemanticAnn -> Bool
    isMutableRef (TReference Mutable _) = True
    isMutableRef _                      = False

-- | A reference that a call receives: how it lets the callee access the
-- object, the object it reaches and where it is written.
type PassedReference = (AccessKind, AccessPath, Location)

-- | The reference an argument hands to the call. It is either taken in place,
-- with @&@ or @&mut@, from an object or from a slice of one, or it is a
-- parameter of reference type passed on as it is, which reaches the object the
-- parameter points to.
passedReference :: Expression SemanticAnn -> Maybe PassedReference
passedReference e = case e of
  ReferenceExpression ak obj ann     -> Just (ak, objectPath obj, getLocation ann)
  CheckedArraySlice ak obj _ _ ann   -> Just (ak, objectPath obj, getLocation ann)
  UncheckedArraySlice ak obj _ _ ann -> Just (ak, objectPath obj, getLocation ann)
  AccessObject obj -> case getObjectSAnns (getAnnotation obj) of
    Just (_, TReference ak _) ->
      Just (ak, objectPath obj `stepBy` DerefStep, getLocation (getAnnotation obj))
    _ -> Nothing
  _ -> Nothing

-- | Whether an expression subtree mutates state anywhere inside it, which is
-- what decides whether the order in which two subexpressions are evaluated can
-- change the result. A read is not a mutation, so an access to a loc field and a
-- run-time check, which 'persistentEffect' does count, are left out here: two
-- of them among the arguments of a call give the same result in any order.
mutatesState :: Expression SemanticAnn -> Bool
mutatesState e = not (null (callMutations e)) || any mutatesState (childExpressions e)

-- | Whether reading an object is itself an effect and not a plain load. Two
-- cases, and in Termina both are written as a read:
--
-- A field declared @loc@ lives at a fixed address, which is storage the
-- program does not own, e.g. a device register. The generated C reaches it
-- through a pointer to @volatile@, so the access is kept where it is written
-- and two reads of it may give different values, which makes where it happens
-- part of the behaviour of the program.
--
-- An array access that the elaboration left checked calls the bounds check,
-- which returns the index when it falls inside the array and raises an
-- exception when it does not.
objectEffect :: Object SemanticAnn -> Maybe Effect
objectEffect obj = case obj of
  Variable _ ann                  -> location ann
  CheckedArrayIndex o _ ann       -> location ann <|> Just (ChecksAtRunTime IndexInBounds (getLocation ann)) <|> objectEffect o
  UncheckedArrayIndex o _ ann     -> location ann <|> objectEffect o
  MemberAccess o _ ann            -> location ann <|> objectEffect o
  DereferenceMemberAccess o _ ann -> location ann <|> objectEffect o
  Dereference o ann               -> location ann <|> objectEffect o
  Unbox o ann                     -> location ann <|> objectEffect o

  where

    location :: SemanticAnn -> Maybe Effect
    location ann = case getTypeSemAnn ann of
      Just (TFixedLocation _) -> Just (ReadsLocation (getLocation ann))
      _                       -> Nothing

-- | What the pass knows about the names an expression may call: the methods of
-- the class that take @&mut self@, and the functions and members whose body
-- was already found to carry an effect.
data Callees = Callees
  {
    mutableSelf :: S.Set Identifier
  , effectfulFuns :: M.Map Identifier Effect
  , effectfulMems :: M.Map Identifier Effect
  }

-- | What the pass knows at this point of the walk.
callees :: SideEffectsMonad Callees
callees = do
  ms <- getMutableSelfMethods
  (functions, members) <- getEffectful
  return (Callees ms functions members)

-- | The objects an expression reaches at its own level, either by value or
-- through a reference it takes of them.
immediateObjects :: Expression SemanticAnn -> [Object SemanticAnn]
immediateObjects = mapMaybe pick . expressionChildren

  where

    pick (ChildObject obj)      = Just obj
    pick (ChildReference _ obj) = Just obj
    pick _                      = Nothing

-- | Whether an expression subtree carries a side effect that outlives it: a
-- call that mutates through a @&mut@ argument, an access to a field declared @loc@,
-- or a run-time check that can end in the exception path. It is the notion of
-- the two rules that forbid such an effect in a position where it may or may
-- not happen, the element of an initializer list and the right operand of a
-- logical operator.
persistentEffect :: Callees -> Expression SemanticAnn -> Maybe Effect
persistentEffect known e =
      mutation
  <|> receiverMutation
  <|> reachedEffect
  <|> checkedOperation
  <|> listToMaybe (mapMaybe objectEffect (immediateObjects e))
  <|> listToMaybe (mapMaybe (persistentEffect known) (childExpressions e))

  where

    -- | A binary operation, a slice or the index of an atomic access that the
    -- elaboration left checked calls the check of the OSAL, which raises an
    -- exception when it fails.
    checkedOperation = case e of
      CheckedBinOp op _ _ ann -> Just (ChecksAtRunTime (operatorCheck op) (getLocation ann))
      CheckedArraySlice _ _ _ _ ann -> Just (ChecksAtRunTime SliceInBounds (getLocation ann))
      CheckedIndex _ _ ann -> Just (ChecksAtRunTime IndexInBounds (getLocation ann))
      _ -> Nothing

    operatorCheck BitwiseLeftShift = ShiftBelowWidth
    operatorCheck BitwiseRightShift = ShiftBelowWidth
    operatorCheck Division = NonZeroDivisor
    operatorCheck Modulo = NonZeroDivisor
    operatorCheck _ = NoOverflow

    mutation = case callMutations e of
      (_ : _) -> Just (MutatesThroughCall (getLocation (getAnnotation e)))
      []      -> Nothing

    -- | A method that takes @&mut self@ writes the state of its class, which
    -- is not an argument of the call and so does not show up in
    -- 'callMutations'.
    receiverMutation = case e of
      MemberFunctionCall _ method _ ann
        | method `S.member` mutableSelf known -> Just (MutatesReceiver (getLocation ann))
      DerefMemberFunctionCall _ method _ ann
        | method `S.member` mutableSelf known -> Just (MutatesReceiver (getLocation ann))
      _ -> Nothing

    -- | A call reaches whatever its callee carries: a method that takes
    -- @&self@ writes nothing, but it may read a loc field or index an
    -- array, and that effect belongs to the expression that calls it.
    reachedEffect = case e of
      FunctionCall name _ ann           -> reaches name ann (effectfulFuns known)
      MemberFunctionCall _ name _ ann   -> reaches name ann (effectfulMems known)
      DerefMemberFunctionCall _ name _ ann -> reaches name ann (effectfulMems known)
      _                                 -> Nothing

    reaches name ann carried =
      CallsEffectful (getLocation ann) name <$> M.lookup name carried

-- | The objects mutated anywhere in a subtree, each paired with the location of
-- the call that mutates it. A mutation is either a @&mut@ argument, or, for a
-- call to a @&mut self@ method, the receiver itself (which is borrowed mutably).
subtreeMutations :: S.Set Identifier -> Expression SemanticAnn -> [(AccessPath, Location)]
subtreeMutations mutableMethods e =
  argMutations ++ receiverMutation ++ concatMap (subtreeMutations mutableMethods) (childExpressions e)

  where

    loc = getLocation (getAnnotation e)

    argMutations = [ (p, loc) | p <- callMutations e ]

    receiverMutation = case e of
      MemberFunctionCall obj method _ _      | method `S.member` mutableMethods -> [(objectPath obj, loc)]
      DerefMemberFunctionCall obj method _ _ | method `S.member` mutableMethods -> [(objectPath obj, loc)]
      _ -> []

-- | The objects read anywhere in a subtree (by value, or through an immutable
-- reference passed to a call), each paired with the location of the access.
subtreeReads :: Expression SemanticAnn -> [(AccessPath, Location)]
subtreeReads e = here ++ concatMap subtreeReads (childExpressions e)
  where
    here = case e of
      AccessObject obj -> [(objectPath obj, getLocation (getAnnotation obj))]
      ReferenceExpression Immutable obj ann -> [(objectPath obj, getLocation ann)]
      _ -> []

-- | The reference to the receiver that a call to a method or to a viewer of
-- the class being checked carries: the callee holds the whole receiver for
-- the duration of the call, which aliases any argument reaching into it (e.g.
-- @self->update(&mut self->counter)@). A @&priv self@ method writes the state
-- of the class as a @&mut self@ one does.
receiverReference :: Identifier -> Object SemanticAnn -> SideEffectsMonad (Maybe PassedReference)
receiverReference method obj = do
  access <- getSelfAccess method
  return $ case access of
    Just Immutable -> Just (Immutable, path, loc)
    Just _         -> Just (Mutable, path, loc)
    Nothing        -> Nothing

  where

    path = objectPath obj
    loc = getLocation (getAnnotation obj)

-- | Among the references that one call receives, a mutable one may not reach
-- an object that another one reaches: the callee would write the object
-- through the first while it holds the second.
checkCallAliasing :: [PassedReference] -> SideEffectsMonad ()
checkCallAliasing refs = case refs of
  [] -> return ()
  (first : rest) -> do
    forM_ rest (checkPair first)
    checkCallAliasing rest

  where

    checkPair :: PassedReference -> PassedReference -> SideEffectsMonad ()
    checkPair (ak1, path1, loc1) (ak2, path2, loc2) =
      when ((ak1 == Mutable || ak2 == Mutable) && mayAlias path1 path2) $
        throwError $ annotateError loc2 $
          if ak1 == Mutable && ak2 == Mutable
            then EPreviousMutableBorrow loc1
            else EMutableAndImmutableBorrow loc1

-- | The check of 'checkCallAliasing' for a call to a member, whose receiver
-- counts as one more reference.
checkMemberCallAliasing :: Identifier -> Object SemanticAnn -> [Expression SemanticAnn] -> SideEffectsMonad ()
checkMemberCallAliasing method obj args = do
  receiver <- receiverReference method obj
  checkCallAliasing (maybe [] (: []) receiver ++ mapMaybe passedReference args)

checkExpression :: Expression SemanticAnn -> SideEffectsMonad ()
checkExpression expr = case expr of
  ReferenceExpression _ obj _ -> mapM_ checkExpression (indexExpressions obj)
  CheckedArraySlice _ obj lower upper _ -> mapM_ checkExpression (lower : upper : indexExpressions obj)
  UncheckedArraySlice _ obj lower upper _ -> mapM_ checkExpression (lower : upper : indexExpressions obj)
  CheckedIndex size index _ -> do
    checkExpression size
    checkExpression index
  CheckedBinOp _ left right _ -> do
    checkExpression left
    checkExpression right
  UncheckedBinOp _ left right _ -> do
    checkExpression left
    checkExpression right
  Casting e _ _ -> checkExpression e
  FunctionCall _ args _ -> do
    checkCallAliasing (mapMaybe passedReference args)
    mapM_ checkExpression args
  MemberFunctionCall obj method args _ -> do
    checkMemberCallAliasing method obj args
    mapM_ checkExpression (args ++ indexExpressions obj)
  DerefMemberFunctionCall obj method args _ -> do
    checkMemberCallAliasing method obj args
    mapM_ checkExpression (args ++ indexExpressions obj)
  ArrayInitializer e size _ -> do
    checkExpression e
    checkExpression size
  ArrayExprListInitializer es _ -> mapM_ checkExpression es
  StructInitializer fields _ -> mapM_ checkFieldAssignment fields
  EnumVariantInitializer _ _ args _ -> mapM_ checkExpression args
  MonadicVariantInitializer mv _ -> checkMonadicVariant mv
  AccessObject obj -> mapM_ checkExpression (indexExpressions obj)
  Constant _ _ -> return ()
  StringInitializer _ _ -> return ()
  IsEnumVariantExpression value _ _ _ -> checkExpression value
  IsMonadicVariantExpression value _ _ -> checkExpression value

  where

    checkFieldAssignment :: FieldAssignment' Expression SemanticAnn -> SideEffectsMonad ()
    checkFieldAssignment (FieldValueAssignment _ e _) = checkExpression e
    checkFieldAssignment (FieldAddressAssignment _ e _) = checkExpression e
    checkFieldAssignment FieldPortConnection {} = return ()

    checkMonadicVariant :: MonadicVariant' Expression SemanticAnn -> SideEffectsMonad ()
    checkMonadicVariant (Some e) = checkExpression e
    checkMonadicVariant (Ok e) = checkExpression e
    checkMonadicVariant (Error e) = checkExpression e
    checkMonadicVariant (Failure e) = checkExpression e
    checkMonadicVariant None = return ()
    checkMonadicVariant Success = return ()

-- | Among a group of sibling subexpressions (evaluated in unspecified order),
-- at most one may contain a persistent side effect.
atMostOneEffect :: [Expression SemanticAnn] -> SideEffectsMonad ()
atMostOneEffect siblings =
  case filter mutatesState siblings of
    (firstEff : secondEff : _) ->
      throwError $ annotateError
        (getLocation (getAnnotation secondEff))
        (EMultipleSideEffects (getLocation (getAnnotation firstEff)))
    _ -> return ()

-- | Within a group of sibling subexpressions, an object mutated by one may not
-- be accessed by another: the two are unordered, so the value read would depend
-- on the evaluation order.
checkInterference :: [Expression SemanticAnn] -> SideEffectsMonad ()
checkInterference group = do
  mutableMethods <- getMutableSelfMethods
  forM_ (zip [0 :: Int ..] group) (checkSibling mutableMethods)

  where

    checkSibling :: S.Set Identifier -> (Int, Expression SemanticAnn) -> SideEffectsMonad ()
    checkSibling mutableMethods (i, si) =
      forM_ (subtreeMutations mutableMethods si) $ \(mutPath, mutLoc) ->
        forM_ (readsOfOtherSiblings i) $ \(readPath, readLoc) ->
          when (mayAlias mutPath readPath) $
            throwError $ annotateError readLoc (EInterferingSideEffect mutLoc)

    -- | The reads of every sibling except the i-th.
    readsOfOtherSiblings :: Int -> [(AccessPath, Location)]
    readsOfOtherSiblings i =
      concat [ subtreeReads sj | (j, sj) <- zip [0 :: Int ..] group, j /= i ]

-- | Enforce the evaluation-order rule on an expression: at every group of
-- sibling subexpressions (the arguments of a call, the operands of a binary
-- operator) at most one may carry a side effect.
checkEffectOrdering :: Expression SemanticAnn -> SideEffectsMonad ()
checkEffectOrdering e = case e of
  FunctionCall _ args _              -> checkGroup args
  MemberFunctionCall _ _ args _      -> checkGroup args
  DerefMemberFunctionCall _ _ args _ -> checkGroup args
  EnumVariantInitializer _ _ args _  -> checkGroup args
  CheckedBinOp op left right _       -> checkBinOp op left right
  UncheckedBinOp op left right _     -> checkBinOp op left right
  Casting inner _ _                  -> checkEffectOrdering inner
  CheckedArraySlice _ _ lower upper _   -> mapM_ checkEffectOrdering [lower, upper]
  UncheckedArraySlice _ _ lower upper _ -> mapM_ checkEffectOrdering [lower, upper]
  CheckedIndex _ index _             -> checkEffectOrdering index
  ArrayInitializer inner size _      -> mapM_ checkInitElem [inner, size]
  ArrayExprListInitializer es _      -> mapM_ checkInitElem es
  StructInitializer fields _         -> mapM_ checkInitField fields
  MonadicVariantInitializer mv _     -> checkVariantOrdering mv
  _                                  -> return ()

  where

    checkGroup :: [Expression SemanticAnn] -> SideEffectsMonad ()
    checkGroup group = do
      atMostOneEffect group
      checkInterference group
      mapM_ checkEffectOrdering group

    checkBinOp :: Op -> Expression SemanticAnn -> Expression SemanticAnn -> SideEffectsMonad ()
    checkBinOp LogicalAnd left right = checkLogical ESideEffectInRHSLogicalAnd left right
    checkBinOp LogicalOr left right  = checkLogical ESideEffectInRHSLogicalOr left right
    checkBinOp _ left right          = checkGroup [left, right]

    -- | Reject an effect that outlives the expression in a position where it
    -- may or may not happen, naming what the effect is.
    rejectIfEffect :: (Effect -> Error) -> Expression SemanticAnn -> SideEffectsMonad ()
    rejectIfEffect err el = do
      known <- callees
      forM_ (persistentEffect known el) $ \effect ->
        throwError $ annotateError (getLocation (getAnnotation el)) (err effect)

    -- | The right operand of && / || may be skipped by short-circuit
    -- evaluation, so it must carry no side effect; the left is always evaluated.
    checkLogical :: (Effect -> Error) -> Expression SemanticAnn -> Expression SemanticAnn -> SideEffectsMonad ()
    checkLogical err left right = do
      rejectIfEffect err right
      checkEffectOrdering left
      checkEffectOrdering right

    -- | An initializer-list element must carry no side effect at all.
    checkInitElem :: Expression SemanticAnn -> SideEffectsMonad ()
    checkInitElem el = rejectIfEffect ESideEffectInInitializerList el >> checkEffectOrdering el

    checkInitField :: FieldAssignment' Expression SemanticAnn -> SideEffectsMonad ()
    checkInitField (FieldValueAssignment _ el _)   = checkInitElem el
    checkInitField (FieldAddressAssignment _ el _) = checkInitElem el
    checkInitField FieldPortConnection {}          = return ()

    checkVariantOrdering :: MonadicVariant' Expression SemanticAnn -> SideEffectsMonad ()
    checkVariantOrdering (Some inner)    = checkEffectOrdering inner
    checkVariantOrdering (Ok inner)      = checkEffectOrdering inner
    checkVariantOrdering (Error inner)   = checkEffectOrdering inner
    checkVariantOrdering (Failure inner) = checkEffectOrdering inner
    checkVariantOrdering None            = return ()
    checkVariantOrdering Success         = return ()

-- | Check a single full expression: the aliasing check of each call in it plus
-- the evaluation-order check.
checkFullExpression :: Expression SemanticAnn -> SideEffectsMonad ()
checkFullExpression e = do
  checkExpression e
  checkEffectOrdering e
  noteEffectOf e

-- | The guard of a loop sits where the right operand of an && sits: the
-- generated @for@ joins the range of the iterator and the guard with an &&, so
-- an effect written in the guard happens or not depending on the iterator,
-- which is what Rule 13.5 forbids. The user wrote no && here, so the error is
-- its own and names the loop.
checkLoopGuard :: Expression SemanticAnn -> SideEffectsMonad ()
checkLoopGuard e = do
  known <- callees
  forM_ (persistentEffect known e) $ \effect ->
    throwError $ annotateError (getLocation (getAnnotation e)) (ESideEffectInLoopGuard effect)
  checkFullExpression e

-- | Record what the expression carries, which is what the body being checked
-- hands to whoever calls it.
noteEffectOf :: Expression SemanticAnn -> SideEffectsMonad ()
noteEffectOf e = do
  known <- callees
  forM_ (persistentEffect known e) noteEffect

-- | Several expressions that together make up one full expression (e.g. the
-- argument list of a call): they are checked for aliasing as the arguments of
-- one call, and form one sibling group for the evaluation-order check.
checkFullExpressions :: [Expression SemanticAnn] -> SideEffectsMonad ()
checkFullExpressions es = do
  checkCallAliasing (mapMaybe passedReference es)
  mapM_ checkExpression es
  atMostOneEffect es
  checkInterference es
  mapM_ checkEffectOrdering es
  mapM_ noteEffectOf es

checkStatement :: Statement SemanticAnn -> SideEffectsMonad ()
checkStatement stmt = case stmt of
  Declaration _ _ _ initExpr _ -> mapM_ checkFullExpression initExpr
  -- | Writing through a field declared loc, or through an index that is checked
  -- while the program runs, is an effect of the body as much as reading one.
  AssignmentStmt lhs rhs _     -> forM_ (objectEffect lhs) noteEffect >> checkFullExpression rhs
  SingleExpStmt e _            -> checkFullExpression e
  DiscardStmt e _              -> checkFullExpression e

-- | What each node means to this pass. It learns nothing from a condition and
-- carries nothing from one statement to the next, so the refinements are empty
-- and the state of a path is the unit.
transfer :: Transfer' TerminaType Expression Object () SideEffectsEnv SideEffectsError
transfer = Transfer
  {
    onStatement = checkStatement
  , onSimpleBlock = checkSimpleBlock
  , onExpression = checkFullExpression
  , onCondition = checkFullExpression
  , onLoopGuard = checkLoopGuard
  , onCaseEntry = \_ _ -> return ()
  , refineTrue = const (return ())
  , refineFalse = const (return ())
    -- | The iterator holds a number, which has no effects to order.
  , onLoopEntry = \_ _ _ _ _ -> return ()
  }

checkBlock :: Block SemanticAnn -> SideEffectsMonad ()
checkBlock = walkForward transfer

-- | The blocks that only evaluate expressions. The arguments of a call are
-- checked as a group, since the aliasing rule is about what happens between
-- siblings of one expression, which is why this is not read off
-- 'simpleBlockChildren'.
checkSimpleBlock :: BasicBlock SemanticAnn -> SideEffectsMonad ()
checkSimpleBlock bb = case bb of
  SendMessage _ payload _        -> checkFullExpression payload
  ProcedureInvoke _ _ args _     -> checkFullExpressions args
  SystemCall _ _ args _          -> checkFullExpressions args
  AtomicLoad _ dst _             -> checkFullExpression dst
  AtomicStore _ val _            -> checkFullExpression val
  AtomicArrayLoad _ idx dst _    -> checkFullExpressions [idx, dst]
  AtomicArrayStore _ idx val _   -> checkFullExpressions [idx, val]
  AtomicFetchAdd _ val dst _     -> checkFullExpressions [val, dst]
  AtomicArrayFetchAdd _ idx val dst _ -> checkFullExpressions [idx, val, dst]
  AllocBox _ arg _               -> checkFullExpression arg
  FreeBox _ arg _                -> checkFullExpression arg
  DequeTake _ _ arg _            -> checkFullExpression arg
  DequePut _ _ arg _             -> checkFullExpression arg
  DequeExchange _ _ arg out _    -> checkFullExpression arg >> checkFullExpression out
  ReturnBlock mRet _             -> mapM_ checkFullExpression mRet
  ContinueBlock e _              -> checkFullExpression e
  RebootBlock _                  -> return ()
  NoReturnCall e _               -> checkFullExpression e
  -- | The blocks that branch are walked by the shared skeleton.
  RegularBlock {}                -> return ()
  IfElseBlock {}                 -> return ()
  ForLoopBlock {}                -> return ()
  MatchBlock {}                  -> return ()

-- | Checks the body of a member and records what it carries under its name,
-- which is what a later member of the same class gets when it calls it.
checkClassMember :: ClassMember SemanticAnn -> SideEffectsMonad ()
checkClassMember member = case member of
  ClassMethod _ak ident _ps _tyret body _ann -> checkBody ident body
  ClassProcedure _ak ident _ps body _ann     -> checkBody ident body
  ClassViewer ident _ps _tyret body _ann     -> checkBody ident body
  ClassAction _ak ident _mp body _ann        -> checkBody ident body
  ClassCase _ak ident _ps body _ann          -> checkBody ident body
  ClassField {}                              -> return ()

  where

    checkBody ident body = startCallable >> checkBlock body >> endMember ident

checkTypeDef :: TypeDef SemanticAnn -> SideEffectsMonad ()
checkTypeDef (Class _kind _ident members _provides _mods) = do
    startClass (selfAccessOf members)
    mapM_ checkClassMember members
checkTypeDef _ = return ()

-- | How each method and each viewer of a class takes its @self@ receiver. A
-- viewer is always @&self@.
selfAccessOf :: [ClassMember SemanticAnn] -> M.Map Identifier AccessKind
selfAccessOf members = M.fromList (mapMaybe access members)

  where

    access :: ClassMember SemanticAnn -> Maybe (Identifier, AccessKind)
    access member = case member of
      ClassMethod ak ident _ _ _ _ -> Just (ident, ak)
      ClassViewer ident _ _ _ _    -> Just (ident, Immutable)
      _                            -> Nothing

checkElement :: AnnASTElement SemanticAnn -> SideEffectsMonad ()
checkElement (Function ident _ps _ty body _mods _ann) =
    startCallable >> checkBlock body >> endFunction ident
checkElement (ExternFunction {})                       = return ()
checkElement (TypeDefinition tyDef _ann)               = checkTypeDef tyDef
checkElement (GlobalDeclaration {})                    = return ()

-- | Run the side-effect check over a whole module, returning the first error
-- and the functions known to carry an effect once it is done. The elements are
-- checked in the order they are written, which is the order in which a module
-- sees its own names, and the modules in dependency order, so what a call
-- reaches is already known by the time the call is checked.
runSideEffectCheck :: Platform -> M.Map Identifier Effect -> AnnotatedProgram SemanticAnn
  -> (Maybe SideEffectsError, M.Map Identifier Effect)
runSideEffectCheck plt functions program =
    case runSideEffects plt functions (mapM_ checkElement program) of
      (Left err, env) -> (Just err, effectfulFunctions env)
      (Right (), env) -> (Nothing, effectfulFunctions env)
