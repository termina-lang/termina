-- | State of the box linearity check: which boxes have been moved, which
-- option-boxes are allocated, and which names have been mentioned.

module ControlFlow.BoxUsage.Monad (
  BoxUsageM, BoxUsageSt(..), VarMap, VarSet, OptionBoxMap,
  runEncapsWithEmptyVars, runMultipleEncapsWithEmptyVars, unionUsed, unifyState,
  unifyStates, defVariableOptionBox, defBox, safeUseVariable,
  assignNoneOptionBox, moveOptionBox, safeMoveBox, allocOptionBox,
  defArgumentsProc, returnOptionBoxParam, runBoxUsage, emptyBoxUsageSt
) where

import Lowering.AST 

import ControlFlow.BoxUsage.Errors
import ControlFlow.BoxUsage.Types

import Control.Monad
import qualified Control.Monad.State as ST
import Control.Monad.Except as E

-- Warning: Both implmentations have a limit on the number of elements they can
-- contain. They do not fail if the limit is rechead.
-- Sets
-- Maps
import qualified Data.Map.Strict as M
import Utils.Annotations ( Location(Internal), annotateError )
import qualified Data.Set as S

-- | Map of variables to the last location where were used/moved.
type VarMap = M.Map Identifier Location
type VarSet = S.Set Identifier

-- | Map of option-box variables to their current state.
type OptionBoxMap = M.Map Identifier MVars

-- Internal state.
data BoxUsageSt = BoxUsageSt { 
    -- | Map with the current state of the option-box variables
    optionBoxesMap :: OptionBoxMap,
    -- | Set of used variables
    usedVarSet :: VarSet,
    -- | Map of moved boxes. It maps each box variable to the location where it
    -- was moved.
    movedBoxes :: VarMap
  }

emptyBoxUsageSt :: BoxUsageSt
emptyBoxUsageSt
  = BoxUsageSt M.empty S.empty M.empty

-- | Monad to compute the use/defs of variables.
type BoxUsageM e = ExceptT e (ST.State BoxUsageSt)

putOptionBoxesMap :: OptionBoxMap -> BoxUsageM e ()
putOptionBoxesMap = ST.modify . (\s st -> st {optionBoxesMap = s})

putUsedVarSet :: VarSet -> BoxUsageM e ()
putUsedVarSet = ST.modify . (\s st -> st {usedVarSet = s})

putMovedBoxMap :: VarMap -> BoxUsageM e ()
putMovedBoxMap =ST.modify . (\s st -> st {movedBoxes = s})

withState :: (BoxUsageSt -> BoxUsageSt) -> BoxUsageM e a -> BoxUsageM e a
withState f = (ST.modify f >>)

-- Encapsulation mechanisms.
-- Useful to run computations in isolated environments.
runEncapsWithEmptyVars :: BoxUsageM e a -> BoxUsageM e a
runEncapsWithEmptyVars m = do
  st <- ST.get
  res <- withState (const $ st {usedVarSet = S.empty}) m
  ST.put st
  return res

-- Run computations encapusulates with same first state.
runMultipleEncapsWithEmptyVars :: [BoxUsageM e a] -> BoxUsageM e [a]
runMultipleEncapsWithEmptyVars ms = do
  st <- ST.get
  res <- mapM (withState (const $ st {usedVarSet = S.empty})) ms
  ST.put st
  return res

unifyState :: (OptionBoxMap, VarMap, VarSet) -> BoxUsageM e ()
unifyState (optionBoxes, boxes, regular)
  = ST.modify 
    (\st ->
    -- M.union is left biased. Meaning that it takes priority over the other map
    -- when key collision. It is what we want tho.
     st { 
        optionBoxesMap = M.union optionBoxes (optionBoxesMap st),
        movedBoxes = M.union boxes (movedBoxes st),
        usedVarSet = S.union regular (usedVarSet st)
      })

unifyStates :: BoxUsageSt -> BoxUsageSt -> BoxUsageM e BoxUsageSt
unifyStates prev curr
  = return $ 
  BoxUsageSt {
    optionBoxesMap = M.union (optionBoxesMap curr) (optionBoxesMap prev),
    movedBoxes = M.union (movedBoxes curr) (movedBoxes prev),
    usedVarSet = S.union (usedVarSet curr) (usedVarSet prev)
  }

unsafeAddMap :: Identifier -> Location -> VarMap -> VarMap
unsafeAddMap = M.insert

unsafeAddSet :: Identifier -> VarSet -> VarSet
unsafeAddSet = S.insert

unionUsed :: OptionBoxMap -> VarSet -> BoxUsageM e ()
unionUsed optionBoxes regular =
  ST.modify (\st -> st {
    optionBoxesMap = M.union optionBoxes (optionBoxesMap st),
    usedVarSet = S.union regular (usedVarSet st)})

----------------------------------------
-- This function checks we have not reached the limit of the data structure.
safeUseVariable :: Identifier -> BoxUsageM BoxUsageError ()
-- Add Variable to use set
safeUseVariable ident 
  = do
    usedVarSet' <- ST.gets usedVarSet
    unless (S.size usedVarSet' < maxBound) (throwError $ annotateError Internal ESetMaxBound)
    putUsedVarSet $ unsafeAddSet ident usedVarSet'

safeMoveBox :: Identifier -> Location -> BoxUsageM BoxUsageError ()
safeMoveBox ident loc
  = ST.gets movedBoxes
  >>= \boxSet ->
    case M.lookup ident boxSet of
      Just prevLoc -> throwError $ annotateError prevLoc (EBoxMovedTwice ident loc)
      Nothing -> do
        unless (M.size boxSet < maxBound) (throwError $ annotateError Internal ESetMaxBound)
        putMovedBoxMap (unsafeAddMap ident loc boxSet)
        safeUseVariable ident

safeUpdateOptionBox :: Identifier -> MVars -> BoxUsageM BoxUsageError ()
safeUpdateOptionBox ident mv
  = do
    ooMap <- ST.gets optionBoxesMap
    unless (M.size ooMap < maxBound) (throwError $ annotateError Internal EMapMaxBound)
    putOptionBoxesMap $
      case mv of
        -- We can delete it, because previous stage guarantees no variable
        -- shadowing.
        Defined _ -> M.delete ident ooMap
        -- Everything else just inserts.
        _ -> M.insert ident mv ooMap

-- | Box variable manipulation
defBox :: Identifier -> Location -> BoxUsageM BoxUsageError ()
defBox ident loc
  = ST.gets movedBoxes
  >>= \boxSet ->
    if M.member ident boxSet
    then do
      putMovedBoxMap $ M.delete ident boxSet
    else
      throwError $ annotateError loc (EBoxNotMoved ident)

moveOptionBox :: Identifier -> Location -> BoxUsageM BoxUsageError ()
moveOptionBox ident loc
  = do
    optionBoxMap <- ST.gets optionBoxesMap
    case M.lookup ident optionBoxMap of
      Just (Allocated _) -> safeUpdateOptionBox ident (Moved loc) >> safeUseVariable ident
      Just (Moved prevLoc) -> throwError $ annotateError loc (EOptionBoxMovedTwice ident prevLoc)
      Just (Defined _) -> throwError $ annotateError Internal EVarRedefinition;
      Nothing -> safeUpdateOptionBox ident (Moved loc) >> safeUseVariable ident

-- | Assigning None gives the option-box a value without a box: whatever
-- follows may consume it or assign it again, and it must hold no box before.
assignNoneOptionBox :: Identifier -> Location -> BoxUsageM BoxUsageError ()
assignNoneOptionBox ident loc
  = do
    optionBoxMap <- ST.gets optionBoxesMap
    case M.lookup ident optionBoxMap of
      Just (Defined _) -> throwError $ annotateError Internal EVarRedefinition
      _ -> safeUpdateOptionBox ident (Allocated loc) >> safeUseVariable ident

allocOptionBox :: Identifier -> Location -> BoxUsageM BoxUsageError ()
allocOptionBox ident loc
  =
  maybe
    (throwError $ annotateError loc (EAllocNotMoved ident))
    (\case{
        -- We use it in the future
        Moved _ -> safeUpdateOptionBox ident (Allocated loc) >> safeUseVariable ident;
        -- Re-allocation
        Allocated prevLoc -> throwError $ annotateError prevLoc (EAllocTwice ident loc);
        -- Define in the future? This case shouldn't happen
        Defined _ -> throwError $ annotateError Internal EVarRedefinition;
      }) . M.lookup ident =<< ST.gets optionBoxesMap

-- | An option-box that nobody mentions is reported as an unused variable by
-- the forward pass, so here it is simply not tracked.
defVariableOptionBox :: Identifier -> Location -> BoxUsageM BoxUsageError ()
defVariableOptionBox ident loc =
  maybe
    (return ())
    (\case{
        -- Assigned after defined.
        Allocated _ -> safeUpdateOptionBox ident (Defined loc);
        -- Consumed with no value, which the forward pass reports first
        Moved _ -> throwError $ annotateError loc (EConsumedWithoutValue ident);
        -- Defined;Defined not allowed,
        Defined _ -> throwError $ annotateError Internal EDefinedTwice 
        }) . M.lookup ident =<< ST.gets optionBoxesMap

-- Procedures can receive /box/ variables as arguments.
-- Box variables have a special use, through free or stuff.
-- So we need to analyze each argument to decide if it is normal variable or
-- box.
defArgumentsProc :: Parameter a -> Location -> BoxUsageM BoxUsageError ()
defArgumentsProc ps loc
  = case terminaType (paramType ps) of
      TBoxSubtype _ -> defBox ((identName . paramIdentifier) ps) loc
      TReference Out (TOption (TBoxSubtype _)) -> defOptionBoxParam ((identName . paramIdentifier) ps)
      TReference Mutable (TOption (TBoxSubtype _)) -> defMutOptionBoxParam ((identName . paramIdentifier) ps)
      -- | A plain parameter is a variable, which the forward pass owns
      _ -> return ()

-- | An option-box parameter is filled by the procedure, as an alloc does, and
-- the caller moves it once the procedure returns.
returnOptionBoxParam :: Location -> Parameter a -> BoxUsageM BoxUsageError ()
returnOptionBoxParam loc ps
  = case terminaType (paramType ps) of
      TWritableRef (TOption (TBoxSubtype _)) -> safeUpdateOptionBox ((identName . paramIdentifier) ps) (Moved loc)
      _ -> return ()

-- | An &mut option-box parameter enters the procedure with the value of the
-- caller, which may hold a box: the procedure consumes it before it assigns it,
-- or leaves it as it is.
defMutOptionBoxParam :: Identifier -> BoxUsageM BoxUsageError ()
defMutOptionBoxParam ident =
  maybe
    (throwError $ annotateError Internal EVarRedefinition)
    (\case{
        Moved _ -> safeUpdateOptionBox ident (Defined Internal);
        Allocated loc -> throwError $ annotateError loc (EOptionBoxParamNotConsumed ident loc);
        Defined _ -> throwError $ annotateError Internal EDefinedTwice
        }) . M.lookup ident =<< ST.gets optionBoxesMap

-- | An &out option-box parameter enters the procedure with no value, so it
-- must be assigned on every path before anything reads it.
defOptionBoxParam :: Identifier -> BoxUsageM BoxUsageError ()
defOptionBoxParam ident =
  maybe
    (throwError $ annotateError Internal EVarRedefinition)
    (\case{
        Allocated _ -> safeUpdateOptionBox ident (Defined Internal);
        Moved loc -> throwError $ annotateError loc (EOptionBoxParamNotFilled ident);
        Defined _ -> throwError $ annotateError Internal EDefinedTwice
        }) . M.lookup ident =<< ST.gets optionBoxesMap

----------------------------------------
-- Run computation and get its result.
runBoxUsage :: BoxUsageM e a -> (Either e a, BoxUsageSt)
runBoxUsage = flip ST.runState emptyBoxUsageSt . runExceptT
----------------------------------------
