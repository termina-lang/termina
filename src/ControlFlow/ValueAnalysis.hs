-- | Value analysis over the basic-block AST.
--
-- The pass follows what the local scalar variables of a body may hold and
-- reports a condition whose value it already knows (VAE-001), since one of the
-- paths such a condition guards is then never taken. A condition may be
-- decided by a constant of the module as much as by an assignment or by the
-- branch it sits in, so the pass is seeded with the constant environment the
-- folding builds and runs after it, apart from the rest of the basic-block
-- checks.
--
-- The walk and the finding are separate. The walk records, for every condition
-- it meets, the state of the path there, and reports nothing; the diagnostic
-- then reads those records and decides.
--
-- What a variable holds is a set of at most 'valueLimit' values or, once the
-- set has outgrown that, the interval its declared type allows; a variable
-- with no entry in the map is unknown. Where paths meet the two sets are
-- joined, and a variable falls from a set to the interval of its type and from
-- there to unknown, so the chain of a variable has a height of three and the
-- walk of a loop settles after a bounded number of turns, with no widening
-- sequence to tune.
--
-- A condition is evaluated with the evaluator of
-- 'ControlFlow.ConstFolding', which is what keeps the arithmetic of this pass
-- and the arithmetic of the folding the same one. That evaluator reads a
-- single value, so a variable known to hold one answers a lookup and a
-- variable known to hold several answers nothing. An evaluation that does not
-- succeed leaves the pass silent, which is the only direction an error of the
-- transpiler may be wrong in.
module ControlFlow.ValueAnalysis
  (
    runValueAnalysisCheck
  , Integers(..)
  , compareValues
  , Bound(..)
  , Values(..)
  , Value(..)
  , boundOf
  , narrow
  , without
  ) where

import qualified Data.Map.Strict as M
import Control.Monad (unless, when)
import Data.Function (on)
import Data.List (isPrefixOf, nub, nubBy, sortOn)
import Data.Maybe (listToMaybe, mapMaybe)
import Data.Ord (comparing)
import Data.Bits ((.&.), (.|.), xor)
import qualified Data.Set as S

import Configuration.Configuration (defaultMicrosecondsPerTick)
import Configuration.Platform (Platform)
import Lowering.AST
import ControlFlow.Traversal
    (Child'(..), Child, expressionChildren, rootIdent)
import ControlFlow.ConstFolding (evalConstExpression, runConstFolding)
import ControlFlow.ConstFolding.Monad (ConstFoldEnv(..), ConstEntry(..), constValueOf)
import ControlFlow.ValueAnalysis.Errors
import ControlFlow.Dataflow
import Core.Utils (arrayOf, intRange, intTy, shiftWidth)
import Elaboration.Obligations
    (CheckKind(..), Evidence(..), Obligation(..), ObligationId, Operation(..), Proofs, expressionChecks, objectChecks, atomicIndexChecks)
import Semantic.Types (SemanticAnn, getObjectSAnns, getTypeSemAnn)
import Utils.Annotations

-- | How many values a set may hold before it gives way to the interval of the
-- type. Raising it costs turns of the fixed point of a loop, since an
-- @x = x + 1@ adds one value per turn before it reaches the limit.
valueLimit :: Int
valueLimit = 8

-- | One of the values a variable may hold: a boolean or an integer, which is
-- what 'scalar' keeps, or one of the variants of an enumeration.
--
-- Two of them are compared by the value alone: two paths that reach the same
-- number agree whether or not it was written the same way, and the type a
-- constant carries is not part of what they agree on. A variant is held by its
-- name alone, since the type of the variable already fixes which enumeration
-- the name belongs to.
data Value =
    Scalar (Lit SemanticAnn)
  | Variant Identifier
  deriving Show

instance Eq Value where
  left == right = compare left right == EQ

instance Ord Value where
  compare = comparing rank

    where

      rank (Scalar (B b)) = (0 :: Int, if b then 1 else 0 :: Integer, "")
      rank (Scalar (I (TInteger v _) _)) = (1, v, "")
      rank (Scalar _) = (2, 0, "")
      rank (Variant name) = (3, 0, name)

variantOf :: Value -> Maybe Identifier
variantOf (Variant name) = Just name
variantOf _ = Nothing

integerOf :: Value -> Maybe Integer
integerOf (Scalar (I (TInteger v _) _)) = Just v
integerOf _ = Nothing

-- | What is known of a variable at a point of a path: the values it may hold,
-- written out one by one while they are few, and as an interval with both ends
-- included once they are not.
data Values =
    Discrete (S.Set Value)
  | Interval Integer Integer
  deriving (Eq, Show)

-- | The values of a variable together with the interval its declared type
-- allows, which is where a set that outgrows 'valueLimit' lands. Taking the
-- convex hull of the set instead would let a loop that adds one at a time
-- climb to the top of the type one value per turn; going to the interval of
-- the type at once bounds the chain at three. A boolean has no interval and
-- never needs one, since two values do not reach the limit.
data Known = Known
  {
    typeRange :: Maybe (Integer, Integer)
  , varValues :: Values
    -- | The places that gave the variable what it holds, which the message
    -- points at. The walk carries them along and never reads them, so the
    -- equality below leaves them out and two states that agree on the values
    -- count as the same state; comparing them as well would spend turns of the
    -- fixed point on information nobody iterates over.
  , valueOrigins :: S.Set Origin
  }

instance Eq Known where
  left == right =
    typeRange left == typeRange right && varValues left == varValues right

-- | The names that lead from an object to a field of it, one name per step
-- down. The object itself is the empty path.
type FieldPath = [Identifier]

-- | What the pass follows: a local variable, or a field of one reached by the
-- names that lead to it. A field is a cell of its own because a struct that a
-- body builds, or that a call gives back, carries in its fields the values a
-- condition then reads.
--
-- Nothing else is a cell. An element of an array is left out because its index
-- need not be known, and anything behind a dereference because what it names
-- belongs to another body.
data Cell = Cell Identifier FieldPath
  deriving (Eq, Ord, Show)

baseOf :: Cell -> Identifier
baseOf (Cell ident _) = ident

-- | The cell an object names, if it names one.
cellOf :: Object a -> Maybe Cell
cellOf (Name ident _) = Just (Cell ident [])
cellOf (MemberAccess obj fieldName _) = do
  Cell ident path <- cellOf obj
  return (Cell ident (path ++ [(identName fieldName)]))
cellOf _ = Nothing

-- | How a message names a cell, which is how the source writes it.
cellName :: Cell -> Identifier
cellName (Cell ident path) = foldl (\acc fieldName -> acc ++ "." ++ fieldName) ident path

-- | What belongs to the path being walked: the cells whose value the path
-- constrains. A cell that is not here is unknown, so joining two paths keeps
-- the entries they both constrain and drops the rest.
newtype ValueAnalysisPath = ValueAnalysisPath { known :: M.Map Cell Known }
  deriving Eq

instance Lattice ValueAnalysisPath where
  joinPath left right =
    ValueAnalysisPath (M.mapMaybe id (M.intersectionWith agree (known left) (known right)))

    where

      agree x y = do
        values <- joinValues (typeRange x) (varValues x) (varValues y)
        return (Known (typeRange x) values
                  (S.union (valueOrigins x) (valueOrigins y)))

  -- | An interval that a turn of a loop grows, which an arithmetic operation
  -- can do by a step per turn, goes to the interval of the type at once, so
  -- that the chain of a variable keeps the height of three. A set grows at
  -- most up to 'valueLimit' values and is left to the join.
  widenPath before after =
    ValueAnalysisPath (M.mapMaybe id (M.intersectionWith widen (known before) (known after)))

    where

      widen x y = do
        values <- joinValues (typeRange x) (varValues x) (varValues y)
        let widened = case values of
              Interval {} | values /= varValues x -> wholeType (typeRange x)
              _ -> Just values
        values' <- widened
        return (Known (typeRange x) values'
                  (S.union (valueOrigins x) (valueOrigins y)))

-- | Two sets whose union stays under the limit join exactly. Past the limit
-- the union gives way to the interval of the type, and so does a join in which
-- an interval takes part and neither side contains the other; a variable whose
-- type has no interval falls to unknown instead.
joinValues :: Maybe (Integer, Integer) -> Values -> Values -> Maybe Values
joinValues range (Discrete left) (Discrete right) =
  if S.size both <= valueLimit then Just (Discrete both) else wholeType range

  where

    both = S.union left right

joinValues range left right =
  case (left `covers` right, right `covers` left) of
    (True, _) -> Just left
    (_, True) -> Just right
    _ -> wholeType range

wholeType :: Maybe (Integer, Integer) -> Maybe Values
wholeType = fmap (uncurry Interval)

covers :: Values -> Values -> Bool
covers (Interval lo hi) (Interval lo' hi') = lo <= lo' && hi' <= hi
covers (Interval lo hi) (Discrete vs) = all inside (S.toList vs)

  where

    inside value = maybe False (\v -> lo <= v && v <= hi) (integerOf value)

covers (Discrete left) (Discrete right) = right `S.isSubsetOf` left
covers (Discrete _) (Interval _ _) = False

-- | A boolean question the state where the walk meets it may answer, which
-- the diagnostic reports when it does once the walk is over.
data Predicate =
    -- | A condition, which is invariant when the state determines its value.
    ConditionPredicate (Expression SemanticAnn)
    -- | A case of a match, with what the match discriminates on and the
    -- variant of the case, which is never taken when the state rules the
    -- variant out.
  | CasePredicate (Expression SemanticAnn) Identifier
    -- | A comparison that is not a whole condition, which is invariant when
    -- the state determines its value.
  | ComparisonPredicate (Expression SemanticAnn)
    -- | A loop, with the values of its bounds, whose body never runs when the
    -- range they give is empty.
  | LoopPredicate Integer Integer

-- | What one function or member gives back, cell by cell: the values of what
-- it returns under the empty path, and those of each field of it under the
-- path that leads to the field.
type Returned = M.Map FieldPath Values

-- | What every function and member gives back, for a call site to read. One
-- with no entry here gives back whatever its type allows.
type ReturnedValues = M.Map Identifier Returned

-- | What belongs to the program, and no branch takes back.
data ValueAnalysisGlobal = ValueAnalysisGlobal
  {
    -- | The constants the module sees, as the folding left them. They are what
    -- makes this pass answer for the case a condition is constant outright.
    moduleConsts :: M.Map Identifier ConstEntry,
    platform :: Platform,
    -- | Every predicate the walk has met, with the state of the path where it
    -- met it, under its position. A loop meets the same predicate once per
    -- turn and each turn overwrites the one before, so what is left is what
    -- the last turn saw, which is the turn that starts from the settled state
    -- of the head.
    predicates :: M.Map Location (Predicate, ValueAnalysisPath),
    -- | What each function and member walked so far gives back, including
    -- those of the modules this one imports.
    returnedValues :: ReturnedValues,
    -- | For each run-time check the walk has met, the evidence that the values
    -- of its operands make it hold, or nothing once one visit could not show
    -- it. A loop meets a check once per turn and the check holds only if it
    -- holds on every one of them.
    proofs :: M.Map ObligationId (Maybe Evidence)
    -- | For each run-time check the walk has met, the operation and the state
    -- of the path there, which the diagnostic reads to tell whether the check
    -- fails every time. A loop overwrites it on every turn, as it does
    -- 'predicates', so what is left is the settled state.
  , obligations :: M.Map ObligationId (Operation, ValueAnalysisPath)
  }

type ValueAnalysisMonad = DataflowM ValueAnalysisPath ValueAnalysisGlobal ValueAnalysisError

-- | The one value a variable holds, when the path pins it to one. A set of
-- several values and an interval answer nothing, which leaves the pass where
-- it would be with the variable unknown.
singleValue :: Known -> Maybe (Lit SemanticAnn)
singleValue entry = case varValues entry of
  Discrete values | [Scalar value] <- S.toList values -> Just value
  _ -> Nothing

-- | The value of an expression, when the constants of the module and what a
-- path knows of the local variables determine it.
--
-- The evaluation is the one of the folding, seeded with the local variables
-- pinned to a single value: such a variable answers a lookup exactly as a
-- module constant does, and one that is unknown is absent, which makes the
-- evaluation fail and the caller keep quiet. The two names cannot be confused,
-- since a local may not shadow a global (SE-081).
--
-- It takes what it reads instead of getting it from the state, since the
-- diagnostic evaluates the recorded conditions once the walk is over.
evaluate ::
  Platform
  -> M.Map Identifier ConstEntry
  -> ValueAnalysisPath
  -> Expression SemanticAnn
  -> Maybe (Lit SemanticAnn)
evaluate plt consts locals expr =
  case runConstFolding env (evalConstExpression expr) of
    Left _ -> Nothing
    Right (value, _) -> Just value

  where

    -- | The folding evaluator reads plain names, so only what the path knows
    -- of a whole variable reaches it; a field answers through 'valuesIn'. The
    -- tick only matters to the period of a timer, which an expression never
    -- reaches.
    env = ConstFoldEnv
      (M.union (M.map ConstValue (M.mapMaybe singleValue (variables locals))) consts)
      plt
      defaultMicrosecondsPerTick
      M.empty

    variables path =
      M.fromList [ (ident, entry)
                 | (Cell ident [], entry) <- M.toList (known path) ]

valueOf :: Expression SemanticAnn -> ValueAnalysisMonad (Maybe (Lit SemanticAnn))
valueOf expr = do
  global <- getGlobal
  locals <- getPath
  return (evaluate (platform global) (moduleConsts global) locals expr)

-- | The interval the type of a variable allows, which is where its set of
-- values goes once the set outgrows the limit. A type that is not an integer
-- one has none.
rangeOfType :: TerminaType SemanticAnn -> ValueAnalysisMonad (Maybe (Integer, Integer))
rangeOfType ty = do
  plt <- platform <$> getGlobal
  return (intRange plt ty)

-- | The same, for a variable whose type the walk reads from the annotation the
-- type checker left on it.
rangeOfVariable :: Object SemanticAnn -> ValueAnalysisMonad (Maybe (Integer, Integer))
rangeOfVariable obj =
  maybe (return Nothing) (rangeOfType . snd) (getObjectSAnns (getAnnotation obj))

-- | Records what a variable holds from here on. Only a boolean or an integer
-- is followed; every other value, and every expression the evaluation could
-- not determine, leaves the variable unknown.
setValue ::
  Cell
  -> Maybe (Integer, Integer)
  -> Origin
  -> Maybe (Lit SemanticAnn)
  -> ValueAnalysisMonad ()
setValue cell range origin mValue =
  setValues cell range origin
    (Discrete . S.singleton <$> (mValue >>= scalar))

-- | Records what a variable may hold from here on, which is what a call to a
-- function the walk has summarised gives back as well as what an expression
-- the folding evaluator works out does. An expression that says nothing leaves
-- the variable unknown.
-- | Writing a cell takes down what was known of the cells under it, since the
-- fields of a struct that is written as a whole are written with it.
setValues ::
  Cell
  -> Maybe (Integer, Integer)
  -> Origin
  -> Maybe Values
  -> ValueAnalysisMonad ()
setValues cell range origin mValues = modifyPath $ \p -> ValueAnalysisPath $
  let rest = M.filterWithKey (\other _ -> not (cell `holds` other)) (known p) in
  case mValues of
    Just values -> M.insert cell (Known range values (S.singleton origin)) rest
    Nothing -> rest

  where

    Cell ident path `holds` Cell ident' path' =
      ident == ident' && path `isPrefixOf` path'

-- | The values the lattice follows, which are the booleans and the integers.
-- Every other value leaves the variable unknown.
scalar :: Lit SemanticAnn -> Maybe Value
scalar value@(B _) = Just (Scalar value)
scalar value@(I _ _) = Just (Scalar value)
scalar _ = Nothing

-- | Drops what the path knows of a variable, fields included.
forget :: Identifier -> ValueAnalysisMonad ()
forget ident = modifyPath $ \p ->
  ValueAnalysisPath (M.filterWithKey (\cell _ -> baseOf cell /= ident) (known p))

-- | A variable whose address is handed out mutably is written behind the back
-- of this pass, so what was known of it no longer holds. An immutable
-- reference is not an escape, since the receiver cannot write through it.
noteEscapes :: Expression SemanticAnn -> ValueAnalysisMonad ()
noteEscapes = mapM_ escapesIn . expressionChildren

escapesIn :: Child SemanticAnn -> ValueAnalysisMonad ()
escapesIn (ChildReference Mutable obj) = forget (rootIdent obj)
escapesIn (ChildReference _ _) = return ()
escapesIn (ChildObject _) = return ()
escapesIn (ChildExpr expr) = noteEscapes expr
escapesIn (ChildArg expr) = noteEscapes expr
escapesIn (ChildConstExpr _) = return ()

-- | Takes down a condition and the state of the path that reaches it, for the
-- diagnostic to read once the walk is over. It goes to the global state, which
-- a branch does not put back, so a record outlives the branch that made it.
observeCondition :: Expression SemanticAnn -> ValueAnalysisMonad ()
observeCondition cond = do
  recordExpression cond
  noteEscapes cond
  locals <- getPath
  let loc = getLocation . getAnnotation $ cond
  modifyGlobal (\g ->
    g { predicates = M.insert loc (ConditionPredicate cond, locals) (predicates g) })

-- | Takes down, for each run-time check of an expression, whether the values
-- of the path show that it holds. The right operand of @&&@ runs only when the
-- left one is true, and that of @||@ only when it is false, so it is taken
-- down with the path refined by the left operand. The effects the side-effect
-- check rejects in a right operand could otherwise change the variables in
-- between.
recordExpression :: Expression SemanticAnn -> ValueAnalysisMonad ()
recordExpression expr = do
  mapM_ recordObligation (expressionChecks expr)
  -- | A comparison is taken down wherever it is evaluated. One that is a whole
  -- condition is taken down again as such right after, under the same
  -- position, which is what the diagnostic then reads.
  when (isComparison expr) $ do
    locals <- getPath
    let loc = getLocation . getAnnotation $ expr
    modifyGlobal (\g ->
      g { predicates = M.insert loc (ComparisonPredicate expr, locals) (predicates g) })
  case expr of
    BinOp LogicalAnd left right _ -> do
      recordExpression left
      refinedBy True left (recordExpression right)
    BinOp LogicalOr left right _ -> do
      recordExpression left
      refinedBy False left (recordExpression right)
    _ -> mapM_ recordChild (expressionChildren expr)

  where

    refinedBy :: Bool -> Expression SemanticAnn -> ValueAnalysisMonad () -> ValueAnalysisMonad ()
    refinedBy holds cond m = do
      entry <- getPath
      refine holds cond
      m
      putPath entry

    isComparison (BinOp op _ _ _) =
      case op of
        RelationalLT -> True
        RelationalLTE -> True
        RelationalGT -> True
        RelationalGTE -> True
        RelationalEqual -> True
        RelationalNotEqual -> True
        _ -> False
    isComparison _ = False

recordChild :: Child SemanticAnn -> ValueAnalysisMonad ()
recordChild (ChildExpr expr) = recordExpression expr
recordChild (ChildArg expr) = recordExpression expr
recordChild (ChildConstExpr expr) = recordExpression expr
recordChild (ChildObject obj) = recordObject obj
recordChild (ChildReference _ obj) = recordObject obj

recordObject :: Object SemanticAnn -> ValueAnalysisMonad ()
recordObject obj = do
  mapM_ recordObligation (objectChecks obj)
  case obj of
    ArrayIndexExpression inner index _ -> recordObject inner >> recordExpression index
    MemberAccess inner _ _ -> recordObject inner
    DereferenceMemberAccess inner _ _ -> recordObject inner
    Dereference inner _ -> recordObject inner
    Unbox inner _ -> recordObject inner
    Name {} -> return ()

-- | Whether the values of the path show that one check holds. A check that one
-- visit cannot show stays unshown, whatever the other visits say.
recordObligation :: Obligation -> ValueAnalysisMonad ()
recordObligation (Obligation oid@(_, kind) operation) = do
  global <- getGlobal
  locals <- getPath
  let shown = Evidence "value" <$> holdsBy global locals kind operation
  modifyGlobal (\g -> g { proofs = M.insertWith both oid shown (proofs g)
                        , obligations = M.insert oid (operation, locals) (obligations g) })

  where

    both (Just _) earlier@(Just _) = earlier
    both _ _ = Nothing

-- | Why a check holds, when the values its operands may take are all ones for
-- which it does.
holdsBy ::
  ValueAnalysisGlobal -> ValueAnalysisPath -> CheckKind -> Operation -> Maybe String
holdsBy global locals kind operation =
  case (kind, operation) of
    (IndexInBounds, IndexOperation obj index) -> do
      size <- arraySize global locals obj
      (lo, hi) <- ends <$> integersIn global locals index
      if lo >= 0 && hi < size then Just ("the index stays between " ++ between lo hi) else Nothing
    (ShiftBelowWidth, BinaryOperation _ left right) -> do
      width <- shiftBound plt left
      (lo, hi) <- ends <$> integersIn global locals right
      if lo >= 0 && hi < width then Just ("the amount stays between " ++ between lo hi) else Nothing
    (NonZeroDivisor, BinaryOperation _ _ right) -> do
      values <- integersIn global locals right
      if excludesZero values then Just ("the divisor stays between " ++ uncurry between (ends values)) else Nothing
    (NoOverflow, BinaryOperation op left right) -> do
      ty <- getTypeSemAnn (getAnnotation left)
      (tlo, thi) <- intRange plt ty
      leftValues <- integersIn global locals left
      rightValues <- integersIn global locals right
      -- | The only quotient that overflows is the minimum of the type divided
      -- by minus one.
      if op `elem` [Division, Modulo]
        then if not (holdsValue (-1) rightValues) || not (holdsValue tlo leftValues)
          then Just "the operands never divide the minimum of the type by -1"
          else Nothing
        else do
          (lo, hi) <- ends <$> exactResults (shiftWidth plt ty) op leftValues rightValues
          if tlo <= lo && hi <= thi then Just ("the result stays between " ++ between lo hi) else Nothing
    _ -> Nothing

  where

    plt = platform global

    between lo hi = show lo ++ " and " ++ show hi

    excludesZero (Listed values) = S.notMember 0 values
    excludesZero (Spanning lo hi) = lo > 0 || hi < 0

    holdsValue v (Listed values) = S.member v values
    holdsValue v (Spanning lo hi) = lo <= v && v <= hi

-- | Why a check fails every time, when the values its operands may take are
-- all ones for which it does. The values of the path cover every value the
-- operands take at run time, so a check that none of them passes raises its
-- exception on every execution that reaches the operation.
failsBy ::
  ValueAnalysisGlobal -> ValueAnalysisPath -> CheckKind -> Operation -> Maybe Failure
failsBy global locals kind operation =
  case (kind, operation) of
    (IndexInBounds, IndexOperation obj index) -> do
      size <- arraySize global locals obj
      values <- integersIn global locals index
      if outside 0 (size - 1) values then Just (uncurry IndexOutside (ends values) size) else Nothing
    (ShiftBelowWidth, BinaryOperation _ left right) -> do
      width <- shiftBound plt left
      values <- integersIn global locals right
      if outside 0 (width - 1) values then Just (uncurry AmountOutside (ends values) width) else Nothing
    (NonZeroDivisor, BinaryOperation _ _ right) -> do
      values <- integersIn global locals right
      if ends values == (0, 0) then Just DivisorZero else Nothing
    (NoOverflow, BinaryOperation op left right) -> do
      ty <- getTypeSemAnn (getAnnotation left)
      (tlo, thi) <- intRange plt ty
      leftValues <- integersIn global locals left
      rightValues <- integersIn global locals right
      case op of
        -- | The only quotient that overflows is the minimum of the type
        -- divided by minus one, and its result is one past the maximum.
        Division ->
          if ends leftValues == (tlo, tlo) && ends rightValues == (-1, -1)
            then Just (ResultOutside (thi + 1) (thi + 1))
            else Nothing
        -- | The runtime gives 0 for the remainder of the minimum of the type
        -- by minus one, so a remainder never overflows.
        Modulo -> Nothing
        _ -> do
          results <- exactResults (shiftWidth plt ty) op leftValues rightValues
          if outside tlo thi results then Just (uncurry ResultOutside (ends results)) else Nothing
    _ -> Nothing

  where

    plt = platform global

    -- | Whether every value falls outside the range, both ends included. An
    -- empty set says nothing, since no execution reaches the operation with it.
    outside lo' hi' (Listed values) =
      not (S.null values) && all (\v -> v < lo' || v > hi') (S.toList values)
    outside lo' hi' (Spanning lo hi) = hi < lo' || lo > hi'

-- | The values an operand may take, as integers.
integersIn :: ValueAnalysisGlobal -> ValueAnalysisPath -> Expression SemanticAnn -> Maybe Integers
integersIn global locals expr = valuesIn global locals expr >>= integersOf

-- | The number of elements of the array an access indexes.
arraySize :: ValueAnalysisGlobal -> ValueAnalysisPath -> Object SemanticAnn -> Maybe Integer
arraySize global locals obj =
  getTypeSemAnn (getAnnotation obj) >>= arrayOf >>= size . snd

  where

    size s = evaluate (platform global) (moduleConsts global) locals s >>= integerOfConst

-- | The width that the amount of a shift of an integer must stay below.
shiftBound :: Platform -> Expression SemanticAnn -> Maybe Integer
shiftBound plt left =
  getTypeSemAnn (getAnnotation left) >>= \ty -> if intTy ty then Just (shiftWidth plt ty) else Nothing

-- | A bound a branch puts on a variable, both ends included.
data Bound = AtLeast Integer | AtMost Integer
  deriving (Eq, Show)

satisfies :: Bound -> Integer -> Bool
satisfies (AtLeast low) value = value >= low
satisfies (AtMost high) value = value <= high

-- | What is left of the values of a variable once a bound applies to them.
-- Nothing when the bound rules out no value, and also when it would rule out
-- every value: a variable with no value left says the branch is never taken,
-- a finding this pass does not make.
narrow :: Bound -> Values -> Maybe Values
narrow bound (Discrete values) =
  if S.null kept || kept == values then Nothing else Just (Discrete kept)

  where

    kept = S.filter (maybe False (satisfies bound) . integerOf) values

narrow (AtLeast low) (Interval lo hi) =
  if raised > hi || raised <= lo then Nothing else Just (Interval raised hi)

  where

    raised = max lo low

narrow (AtMost high) (Interval lo hi) =
  if lowered < lo || lowered >= hi then Nothing else Just (Interval lo lowered)

  where

    lowered = min hi high

-- | What is left of the values of a variable once one of them is ruled out.
-- Nothing when the value was not among them, and also when it was the only
-- one: a variable with no value left says the branch is never taken, a finding
-- this pass does not make.
without :: Value -> Values -> Maybe Values
without value (Discrete values) =
  if S.notMember value values || S.size values == 1
    then Nothing
    else Just (Discrete (S.delete value values))
-- | An interval loses a value only at one of its ends.
without value (Interval lo hi) =
  case integerOf value of
    Just v | v == lo && lo < hi -> Just (Interval (lo + 1) hi)
           | v == hi && lo < hi -> Just (Interval lo (hi - 1))
    _ -> Nothing

-- | The bound a comparison of a variable against a value puts on the variable,
-- on the side of the branch that takes it and on the side that does not. The
-- variable is the left operand here; 'mirrored' puts it there.
boundOf :: Bool -> Op -> Integer -> Maybe Bound
boundOf True RelationalLT limit = Just (AtMost (limit - 1))
boundOf False RelationalLT limit = Just (AtLeast limit)
boundOf True RelationalLTE limit = Just (AtMost limit)
boundOf False RelationalLTE limit = Just (AtLeast (limit + 1))
boundOf True RelationalGT limit = Just (AtLeast (limit + 1))
boundOf False RelationalGT limit = Just (AtMost limit)
boundOf True RelationalGTE limit = Just (AtLeast limit)
boundOf False RelationalGTE limit = Just (AtMost (limit - 1))
boundOf _ _ _ = Nothing

-- | The comparison written the other way round, which is what a source that
-- puts the value first asks for.
mirrored :: Op -> Op
mirrored RelationalLT = RelationalGT
mirrored RelationalLTE = RelationalGTE
mirrored RelationalGT = RelationalLT
mirrored RelationalGTE = RelationalLTE
mirrored op = op

-- | What a case of a @match@ says inside its body: the object the match
-- discriminates on holds the variant of the case, which is what lets a state
-- machine be followed from one turn of its loop to the next.
enterCase ::
  Expression SemanticAnn -> MatchCase SemanticAnn -> ValueAnalysisMonad ()
enterCase discriminant (MatchCase variant bvars _ ann) = do
  -- | Taken down before the refinement below, since what says whether the case
  -- is ever taken is what the match knows on the way in, not what the case
  -- itself says.
  locals <- getPath
  modifyGlobal (\g ->
    g { predicates =
          M.insert (getLocation ann) (CasePredicate discriminant (identName variant), locals)
            (predicates g) })
  -- | The variables a case binds are declared by the case, with a value that
  -- comes from the variant it matched.
  mapM_ (forget . identName) bvars
  case discriminant of
    AccessObject obj | Just cell <- cellOf obj -> do
      range <- rangeOfVariable obj
      setValues cell range (Matched (getLocation ann))
        (Just (Discrete (S.singleton (Variant (identName variant)))))
    _ -> return ()

-- | What a condition says about the variables in it inside the branch it
-- guards. A boolean variable holds the value that took the path there; a
-- comparison against a determined value fixes the variable at that value, or
-- bounds it when the comparison is an order; and a conjunction that holds says
-- both of its halves hold.
--
-- From a conjunction that fails, and from a disjunction that holds, all that
-- follows is that one of the two halves does, and a state that keeps one value
-- per variable has no way to say "one of these two things", so those two sides
-- teach nothing.
refine :: Bool -> Expression SemanticAnn -> ValueAnalysisMonad ()
refine holds cond@(AccessObject obj) | Just cell <- cellOf obj = do
  range <- rangeOfVariable obj
  setValue cell range (Refined (getLocation . getAnnotation $ cond)) (Just (B holds))
refine True (BinOp RelationalEqual left right ann) =
  refineEquality (getLocation ann) left right
refine False (BinOp RelationalNotEqual left right ann) =
  refineEquality (getLocation ann) left right
refine holds cond@(IsEnumVariantExpression (AccessObject obj) _enum variant _) | Just cell <- cellOf obj = do
  range <- rangeOfVariable obj
  let loc = getLocation . getAnnotation $ cond
  if holds
    then setValues cell range (Refined loc)
           (Just (Discrete (S.singleton (Variant (identName variant)))))
    else ruleOut loc obj cell (Variant (identName variant))
refine True (BinOp LogicalAnd left right _) = do
  refine True left
  refine True right
refine False (BinOp LogicalOr left right _) = do
  refine False left
  refine False right
refine False (BinOp RelationalEqual left right ann) =
  refineExclusion (getLocation ann) left right
refine True (BinOp RelationalNotEqual left right ann) =
  refineExclusion (getLocation ann) left right
refine holds (BinOp op left right ann) =
  refineOrder holds (getLocation ann) op left right
refine _ _ = return ()

-- | What a comparison that fails teaches about the variable in it: the value
-- it was compared against is one the variable does not hold. Which operand is
-- the variable is not fixed by the syntax, so both orders are tried.
refineExclusion ::
  Location -> Expression SemanticAnn -> Expression SemanticAnn
  -> ValueAnalysisMonad ()
refineExclusion loc left right = do
  against left right
  against right left

  where

    against (AccessObject obj) other | Just cell <- cellOf obj = do
      mValue <- valueOf other
      case mValue >>= scalar of
        Nothing -> return ()
        Just value -> ruleOut loc obj cell value
    against _ _ = return ()

-- | Takes a value out of what the path holds for a variable. A variable the
-- path says nothing about starts from the interval its declared type allows,
-- which loses the value when it is one of its ends: an unsigned variable that
-- is not zero is at least one.
ruleOut ::
  Location -> Object SemanticAnn -> Cell -> Value -> ValueAnalysisMonad ()
ruleOut loc obj cell value = do
  current <- M.lookup cell . known <$> getPath
  range <- rangeOfVariable obj
  let start = case current of
        Just entry -> Just entry
        Nothing -> (\(lo, hi) -> Known range (Interval lo hi) S.empty) <$> range
  case start >>= excluded of
    Nothing -> return ()
    Just values -> setValues cell range (Refined loc) (Just values)

  where

    excluded entry = without value (varValues entry)

-- | What an order comparison teaches about the variable in it, which is a
-- bound and not a value. Unlike an equality, it teaches on both sides of the
-- branch, since the values it rules out on one side are the ones it leaves on
-- the other.
refineOrder ::
  Bool -> Location -> Op
  -> Expression SemanticAnn -> Expression SemanticAnn
  -> ValueAnalysisMonad ()
refineOrder holds loc op left right =
  case (asVariable left, asVariable right) of
    (Just variable, Nothing) -> against variable op right
    (Nothing, Just variable) -> against variable (mirrored op) left
    -- | Two variables bound each other, which this does not follow yet, and
    -- two values are not a refinement at all.
    _ -> return ()

  where

    asVariable (AccessObject obj) = (,) obj <$> cellOf obj
    asVariable _ = Nothing

    against (obj, cell) direction other = do
      mValue <- valueOf other
      case mValue >>= integerOfConst >>= boundOf holds direction of
        Nothing -> return ()
        Just bound -> bindBound loc obj cell bound

-- | Applies a bound to what the path knows of a variable. A variable the path
-- says nothing about starts from the interval its declared type allows, so a
-- guard also bounds a parameter the body never assigns.
bindBound ::
  Location -> Object SemanticAnn -> Cell -> Bound -> ValueAnalysisMonad ()
bindBound loc obj cell bound = do
  current <- M.lookup cell . known <$> getPath
  range <- rangeOfVariable obj
  let start = case current of
        Just entry -> Just entry
        Nothing -> (\(lo, hi) -> Known range (Interval lo hi) S.empty) <$> range
  case start >>= bounded of
    Nothing -> return ()
    Just entry ->
      modifyPath (\p -> ValueAnalysisPath (M.insert cell entry (known p)))

  where

    bounded entry = do
      values <- narrow bound (varValues entry)
      return entry
        {
          varValues = values
        , valueOrigins = S.insert (Bounded loc) (valueOrigins entry)
        }

-- | Which operand of the comparison is the variable and which the value is not
-- fixed by the syntax, so both orders are tried. A refinement only adds what
-- is known: an evaluation that fails leaves the variable as it was, instead of
-- forgetting it.
refineEquality ::
  Location -> Expression SemanticAnn -> Expression SemanticAnn -> ValueAnalysisMonad ()
refineEquality loc left right = do
  refineAgainst left right
  refineAgainst right left

  where

    refineAgainst (AccessObject obj) other | Just cell <- cellOf obj = do
      range <- rangeOfVariable obj
      valueOf other
        >>= maybe (return ()) (setValue cell range (Refined loc) . Just)
    refineAgainst _ _ = return ()

-- | What a loop gives its iterator. The generated @for (i = init; i < end;
-- i = i + 1)@ runs it over every value between the two bounds, the second one
-- excluded.
--
-- The increment lives only in the generated C, so the walk never meets it and
-- the fixed point never grows the iterator past what it was seeded with.
-- Seeding it with the value it starts at would therefore have the pass hold
-- that the iterator keeps that value on every turn and report @if (i == 0)@,
-- so the whole range goes in at once.
--
-- A range of few enough values goes in written out, which decides an equality
-- that the ends alone cannot; a longer one goes in as an interval.
seedIterator ::
  Location -> Identifier -> ResolvedType SemanticAnn
  -> Expression SemanticAnn -> Expression SemanticAnn
  -> ValueAnalysisMonad ()
seedIterator loopLoc ident ty initE endE = do
  mFrom <- (>>= integerOfConst) <$> valueOf initE
  mTo <- (>>= integerOfConst) <$> valueOf endE
  range <- rangeOfType (terminaType ty)
  locals <- getPath
  mapM_ (\(from, end) ->
    modifyGlobal (\g ->
      g { predicates = M.insert loopLoc (LoopPredicate from end, locals) (predicates g) }))
    ((,) <$> mFrom <*> mTo)
  case turns mFrom mTo of
    -- | Bounds the folding could not work out, and a loop of no turns at all,
    -- which the diagnostic reports (VAE-004).
    Nothing -> forget ident
    Just (from, to) ->
      let loc = getLocation . getAnnotation $ initE
          values =
            if to - from < fromIntegral valueLimit
              then Discrete (S.fromList (map value [from .. to]))
              else Interval from to
      in modifyPath $ \p -> ValueAnalysisPath $
           M.insert (Cell ident [])
             (Known range values (S.singleton (Iterated loc))) (known p)

  where

    turns mFrom mTo = do
      from <- mFrom
      end <- mTo
      if from <= end - 1 then Just (from, end - 1) else Nothing

    value v = Scalar (I (TInteger v DecRepr) Nothing)

integerOfConst :: Lit SemanticAnn -> Maybe Integer
integerOfConst (I (TInteger value _) _) = Just value
integerOfConst _ = Nothing

-- | Records what a cell takes from an expression: the values of the cell
-- itself, and those of each field below it when the expression says something
-- about them.
bindCell ::
  Cell -> Maybe (Integer, Integer) -> Origin -> Expression SemanticAnn
  -> ValueAnalysisMonad ()
bindCell cell range origin expr = do
  global <- getGlobal
  locals <- getPath
  setValues cell range origin (valuesIn global locals expr)
  mapM_ bindField (M.toList (fieldsIn global locals expr))

  where

    Cell ident path `under` fields = Cell ident (path ++ fields)

    -- | The interval of the type of a field is not carried along: what the
    -- summary says is what the field holds, and a cell with no interval to
    -- fall back on falls to unknown, which is the direction this pass errs in.
    bindField (fields, values) =
      setValues (cell `under` fields) Nothing origin (Just values)

checkStatement :: Statement SemanticAnn -> ValueAnalysisMonad ()
checkStatement (DeclarationStmt ident _ ty mInitExpr ann) = do
  mapM_ recordExpression mInitExpr
  mapM_ noteEscapes mInitExpr
  range <- rangeOfType (terminaType ty)
  let cell = Cell (identName ident) []
      origin = Assigned (getLocation ann)
  case mInitExpr of
    Nothing -> setValues cell range origin Nothing
    Just initExpr -> bindCell cell range origin initExpr
checkStatement (AssignmentStmt obj expr ann) = do
  recordObject obj
  recordExpression expr
  noteEscapes expr
  case cellOf obj of
    -- | The cell takes the values of the expression, and so do the fields
    -- below it.
    Just cell -> do
      range <- rangeOfVariable obj
      bindCell cell range (Assigned (getLocation ann)) expr
    -- | A write this pass cannot place, which is one through a dereference or
    -- into an element of an array. What it reaches is not known, so what was
    -- known of the object it starts from no longer holds.
    Nothing -> forget (rootIdent obj)
checkStatement (SingleExpStmt expr _) = recordExpression expr >> noteEscapes expr
checkStatement (DiscardStmt expr _) = recordExpression expr >> noteEscapes expr


-- | What each node means to this pass. Only the expressions that decide a path
-- are recorded, which is the condition of an @if@, of each of its @else if@ and
-- the break condition of a @for@; the object a @match@ inspects is not, since
-- following it means following the variants of an enumeration and not the
-- value of a scalar.
transfer :: Transfer ValueAnalysisPath ValueAnalysisGlobal ValueAnalysisError
transfer = Transfer
  {
    onStatement = checkStatement
  , onSimpleBlock = \block -> do
      mapM_ recordObligation (atomicIndexChecks block)
      mapM_ (mapM_ recordChild) (simpleBlockChildren block)
      mapM_ (mapM_ escapesIn) (simpleBlockChildren block)
  , onExpression = \expr -> recordExpression expr >> noteEscapes expr
  , onCondition = observeCondition
  , onLoopGuard = observeCondition
  , onCaseEntry = enterCase
  , refineTrue = refine True
  , refineFalse = refine False
  , onLoopEntry = seedIterator
  }

-- | Runs the body of a member or of a function, which knows nothing of its
-- parameters: a scalar parameter holds whatever the caller passed.
checkBody :: Block SemanticAnn -> ValueAnalysisMonad ()
checkBody body = do
  putPath (ValueAnalysisPath M.empty)
  walkForward transfer body

-- | The name a member is filed under, which carries its class as well, with a
-- separator no identifier can hold so that it cannot clash with the name of a
-- function.
memberName :: Identifier -> Identifier -> Identifier
memberName className member = className ++ "::" ++ member

-- | The class a member call goes to, read from the type the receiver carries.
--
-- A method is reachable only through @self@, since what a class exposes is an
-- interface and an interface holds procedures, so this always names the class
-- the walk is inside of. It is read from the receiver rather than carried
-- along because the diagnostic asks the same question once the walk is over,
-- when there is no class it is inside of any more, while the annotation
-- travels with the expression.
--
-- A receiver that is an access port names an interface instead of a class, and
-- which class answers for it is decided by the wiring of the program, which
-- this pass does not see: the architecture is built after it runs.
classOfReceiver :: Object SemanticAnn -> Maybe Identifier
classOfReceiver obj = snd <$> getObjectSAnns (getAnnotation obj) >>= named

  where

    named (TGlobal _ className) = Just className
    named (TReference _ inner) = named inner
    named _ = Nothing

checkClassMember :: Identifier -> ClassMember SemanticAnn -> ValueAnalysisMonad ()
checkClassMember className (ClassMethod _ak member _ps _mTy body _ann) =
  checkReturning (memberName className (identName member)) body
checkClassMember className (ClassViewer member _ps _mTy body _ann) =
  checkReturning (memberName className (identName member)) body
-- | An action answers its task or handler and a procedure answers a port, so
-- neither is called by a name this pass can resolve. Their bodies are walked
-- for the conditions in them, and whatever summary they leave nobody reads.
checkClassMember className (ClassAction _ak member _mp body _ann) =
  checkReturning (memberName className (identName member)) body
checkClassMember className (ClassProcedure _ak member _ps body _ann) =
  checkReturning (memberName className (identName member)) body
-- | The harness runs a case, which nothing else calls.
checkClassMember className (ClassCase _ak member _ps body _ann) =
  checkReturning (memberName className (identName member)) body
checkClassMember _ (ClassField {}) = return ()

checkTypeDef :: TypeDef SemanticAnn -> ValueAnalysisMonad ()
checkTypeDef (Class _kind className members _provides _mods) =
  mapM_ (checkClassMember (identName className)) members
checkTypeDef _ = return ()

-- | The expression a body gives back. A body has at most one return and it is
-- its last statement (EE-001), so it is the last block of the body and the
-- state the walk leaves behind is the state at it. A language that allowed a
-- return anywhere else would have to gather them all and join them, since a
-- summary that missed one of the values a body gives back would have a call
-- site claim more than the body does.
returnExpression :: Block SemanticAnn -> Maybe (Expression SemanticAnn)
returnExpression body =
  case reverse (blockBody body) of
    (ReturnBlock (Just expr) _ : _) -> Just expr
    _ -> Nothing

-- | Walks the body of a function or of a member and files what it gives back
-- under the given name.
checkReturning ::
  Identifier -> Block SemanticAnn -> ValueAnalysisMonad ()
checkReturning name body = do
  checkBody body
  case returnExpression body of
    Nothing -> return ()
    Just expr -> do
      global <- getGlobal
      locals <- getPath
      let whole = maybe M.empty (M.singleton []) (valuesIn global locals expr)
          returned = M.union whole (fieldsIn global locals expr)
      unless (M.null returned) $
        modifyGlobal (\g ->
          g { returnedValues = M.insert name returned (returnedValues g) })

checkElement :: AnnASTElement SemanticAnn -> ValueAnalysisMonad ()
checkElement (Function ident _ps _mTy body _mods _ann) = checkReturning (identName ident) body
checkElement (ExternFunction {}) = return ()
checkElement (TypeDefinition tyDef _ann) = checkTypeDef tyDef
checkElement (GlobalDeclaration {}) = return ()

-- | The integers an operand of a comparison may be. It is what the abstract
-- evaluator works on, and it comes either from the lattice or from a value the
-- folding evaluator pinned down.
data Integers =
    Listed (S.Set Integer)
  | Spanning Integer Integer

ends :: Integers -> (Integer, Integer)
ends (Listed values) = (S.findMin values, S.findMax values)
ends (Spanning lo hi) = (lo, hi)

integersOf :: Values -> Maybe Integers
integersOf (Discrete values) =
  case mapMaybe integerOf (S.toList values) of
    [] -> Nothing
    integers -> Just (Listed (S.fromList integers))
integersOf (Interval lo hi) = Just (Spanning lo hi)

-- | What an operand of a comparison may be: the value the folding evaluator
-- gives it, which covers a literal, a constant of the module and a variable
-- the path pins, or else what the lattice holds for a plain variable. An
-- operand of any other shape leaves the comparison undecided.
operandOf ::
  ValueAnalysisGlobal
  -> ValueAnalysisPath
  -> Expression SemanticAnn
  -> Maybe Integers
operandOf global locals expr = valuesIn global locals expr >>= integersOf

-- | Whether a comparison holds for every pair of values its operands may take,
-- for no pair at all, or neither, which is when the pass has nothing to say.
--
-- Two listed operands are compared pair by pair, which is exact and cheap
-- since neither list outgrows 'valueLimit'. Everything else is decided from
-- the ends, which loses the gaps of a list but never claims more than the ends
-- support.
compareValues :: Op -> Integers -> Integers -> Maybe Bool
compareValues op left right = do
  decide <- comparison op
  case (left, right) of
    (Listed values, Listed others) -> pairwise decide values others
    _ -> fromEnds op left right

-- | Every value the left operand may take, against every value the right one
-- may take. Exact, and cheap because neither list outgrows 'valueLimit'.
pairwise ::
  (Integer -> Integer -> Bool) -> S.Set Integer -> S.Set Integer -> Maybe Bool
pairwise decide left right =
  case nub outcomes of
    -- | Every pair answered the same, so the comparison answers that
    -- everywhere.
    [verdict] -> Just verdict
    -- | Either the pairs disagreed, or there were no pairs at all.
    _ -> Nothing

  where

    outcomes = [decide a b | a <- S.toList left, b <- S.toList right]

-- | The verdict the ends of the two operands support, which is all there is to
-- go on once an interval takes part. It loses the gaps of a list and never
-- claims more than the ends allow.
fromEnds :: Op -> Integers -> Integers -> Maybe Bool
fromEnds op left right =
  case (always, never) of
    (True, _) -> Just True
    (_, True) -> Just False
    _ -> Nothing

  where

    (leftLow, leftHigh) = ends left
    (rightLow, rightHigh) = ends right

    apart = leftHigh < rightLow || rightHigh < leftLow

    same =
      leftLow == leftHigh && rightLow == rightHigh && leftLow == rightLow

    always = case op of
      RelationalLT -> leftHigh < rightLow
      RelationalLTE -> leftHigh <= rightLow
      RelationalGT -> leftLow > rightHigh
      RelationalGTE -> leftLow >= rightHigh
      RelationalEqual -> same
      RelationalNotEqual -> apart
      _ -> False

    never = case op of
      RelationalLT -> leftLow >= rightHigh
      RelationalLTE -> leftLow > rightHigh
      RelationalGT -> leftHigh <= rightLow
      RelationalGTE -> leftHigh < rightLow
      RelationalEqual -> apart
      RelationalNotEqual -> same
      _ -> False

-- | How a pair of integers is compared, for the operators this evaluator
-- answers. An operator that is not a comparison gets no answer at all, so no
-- verdict comes out of one.
comparison :: Op -> Maybe (Integer -> Integer -> Bool)
comparison RelationalLT = Just (<)
comparison RelationalLTE = Just (<=)
comparison RelationalGT = Just (>)
comparison RelationalGTE = Just (>=)
comparison RelationalEqual = Just (==)
comparison RelationalNotEqual = Just (/=)
comparison _ = Nothing

-- | The name of a variant of an option, a status or a result. They are a
-- different shape in the AST from the variants of an enumeration, and the same
-- thing for this pass: both hold one name out of a closed set, and both lower
-- to the same tag in the generated C.
monadicName :: MonadicVariant' Expression SemanticAnn -> Identifier
monadicName None = "None"
monadicName (Some _) = "Some"
monadicName (Ok _) = "Ok"
monadicName (Error _) = "Error"
monadicName Success = "Success"
monadicName (Failure _) = "Failure"

labelName :: MonadicVariantLabel -> Identifier
labelName NoneLabel = "None"
labelName SomeLabel = "Some"
labelName OkLabel = "Ok"
labelName ErrorLabel = "Error"
labelName SuccessLabel = "Success"
labelName FailureLabel = "Failure"

-- | Whether every value an object may hold is this variant, whether none of
-- them is, or neither. An interval holds numbers, so it is never a variant.
isVariant :: Identifier -> Values -> Maybe Bool
isVariant variant (Discrete values) =
  case nub (map (== Variant variant) (S.toList values)) of
    [verdict] -> Just verdict
    _ -> Nothing
isVariant _ (Interval _ _) = Nothing

-- | What a condition is worth when the folding evaluator cannot pin it down,
-- which is where a variable that holds several values or a range still decides
-- a comparison. Only a comparison of two integer operands is answered; every
-- other shape leaves the pass quiet.
abstractValue ::
  ValueAnalysisGlobal
  -> ValueAnalysisPath
  -> Expression SemanticAnn
  -> Maybe (Lit SemanticAnn)
abstractValue global locals (BinOp op left right _) = do
  leftValues <- operandOf global locals left
  rightValues <- operandOf global locals right
  B <$> compareValues op leftValues rightValues
abstractValue global locals (IsEnumVariantExpression value _enum variant _) = do
  values <- valuesIn global locals value
  B <$> isVariant (identName variant) values
abstractValue global locals (IsMonadicVariantExpression value label _) = do
  values <- valuesIn global locals value
  B <$> isVariant (labelName label) values
abstractValue _ _ _ = Nothing

-- | What the walk can say an expression may be: the value the folding
-- evaluator works out, what the path holds for a plain variable, or what the
-- walk of a function said it gives back. Every other shape says nothing.
--
-- It takes what it reads instead of getting it from the state, since the
-- diagnostic asks the same question once the walk is over.
valuesIn ::
  ValueAnalysisGlobal -> ValueAnalysisPath -> Expression SemanticAnn -> Maybe Values
valuesIn global locals expr =
  case evaluate (platform global) (moduleConsts global) locals expr >>= scalar of
    Just value -> Just (Discrete (S.singleton value))
    Nothing ->
      case expr of
        AccessObject obj ->
          case cellOf obj >>= (`M.lookup` known locals) of
            Just entry -> Just (varValues entry)
            Nothing ->
              case cellOf obj >>= constInitializerOf of
                -- | A constant of the module that the folding kept whole, such
                -- as a variant, holds what its initializer says.
                Just initializer -> valuesIn global locals initializer
                -- | An object the paths know nothing of may hold any value of
                -- its type.
                Nothing ->
                  uncurry Interval <$>
                    (getTypeSemAnn (getAnnotation obj) >>= intRange (platform global))
        -- | The body of the callee was walked knowing nothing of its
        -- parameters, so what it gives back holds for any call.
        -- | A variant written out, with or without data attached, says which
        -- variant it is.
        EnumVariantInitializer _enum variant _args _ ->
          Just (Discrete (S.singleton (Variant (identName variant))))
        MonadicVariantInitializer monadic _ ->
          Just (Discrete (S.singleton (Variant (monadicName monadic))))
        FunctionCall {} -> returnedBy global locals expr >>= wholeOf
        MemberFunctionCall {} -> returnedBy global locals expr >>= wholeOf
        DerefMemberFunctionCall {} -> returnedBy global locals expr >>= wholeOf
        BinOp op left right ann -> do
          leftValues <- valuesIn global locals left >>= integersOf
          rightValues <- valuesIn global locals right >>= integersOf
          range <- getTypeSemAnn ann >>= intRange (platform global)
          width <- getTypeSemAnn (getAnnotation left) >>= widthOf
          arithmetic range width op leftValues rightValues
        Casting inner ty _ -> do
          values <- valuesIn global locals inner >>= integersOf
          range@(tlo, thi) <- intRange (platform global) (terminaType ty)
          -- | A conversion does not raise. C converts a value that an unsigned
          -- type cannot hold modulo its range, and leaves to the implementation
          -- what a signed type gives, which is then any value of it.
          let (lo, hi) = ends values
          if tlo <= lo && hi <= thi
            then fitted range (lo, hi) values
            else if tlo >= 0
              then wrapped range values
              else Just (Interval tlo thi)
        _ -> Nothing

  where

    -- | The initializer of a constant of the module that the folding kept as
    -- an expression.
    constInitializerOf (Cell ident []) =
      case M.lookup ident (moduleConsts global) of
        Just (ConstInitializer initializer) -> Just initializer
        _ -> Nothing
    constInitializerOf _ = Nothing

    -- | The values modulo the range of an unsigned type. An interval that
    -- crosses a multiple of the modulus gives every value of the type.
    wrapped range@(_, thi) values =
      let modulus = thi + 1 in
      case values of
        Listed vs ->
          let vs' = S.map (`mod` modulus) vs in
          fitted range (S.findMin vs', S.findMax vs') (Listed vs')
        Spanning l h ->
          if l `div` modulus == h `div` modulus
            then fitted range (l `mod` modulus, h `mod` modulus)
                   (Spanning (l `mod` modulus) (h `mod` modulus))
            else Just (Interval 0 thi)

    wholeOf = M.lookup []

    widthOf ty = if intTy ty then Just (shiftWidth (platform global) ty) else Nothing

-- | What an arithmetic operation on two integer operands may give, in a type
-- with the given range, where the width is that of the left operand, which is
-- what bounds the amount of a shift.
--
-- Two lists are worked out pair by pair, and otherwise the result is bounded
-- from the ends of the operands. A pair the operation would not
-- complete, a division by zero or a shift by the width or more, raises an
-- exception and gives nothing, so it is left out. A result outside the range
-- of an unsigned type wraps, and one outside the range of a signed type
-- raises, so the first gives the whole type and the second is cut to it.
arithmetic ::
  (Integer, Integer) -> Integer -> Op -> Integers -> Integers -> Maybe Values
arithmetic range width op left right = do
  results <- exactResults width op left right
  fitted range (ends results) results

-- | What an operation on two integer operands may give before it is fitted to
-- a type, which is what says whether a signed operation overflows.
exactResults :: Integer -> Op -> Integers -> Integers -> Maybe Integers
exactResults width op left right =
  case (left, right) of
    (Listed ls, Listed rs) ->
      let results = S.fromList [ r | a <- S.toList ls, b <- S.toList rs, Just r <- [pairwiseOp a b] ]
      in if S.null results then Nothing else Just (Listed results)
    _ -> uncurry Spanning <$> fromOperandEnds (ends left) (ends right)

  where

    pairwiseOp :: Integer -> Integer -> Maybe Integer
    pairwiseOp a b = case op of
      Addition -> Just (a + b)
      Subtraction -> Just (a - b)
      Multiplication -> Just (a * b)
      Division -> if b == 0 then Nothing else Just (a `quot` b)
      Modulo -> if b == 0 then Nothing else Just (a `rem` b)
      BitwiseAnd | a >= 0 && b >= 0 -> Just (a .&. b)
      BitwiseOr | a >= 0 && b >= 0 -> Just (a .|. b)
      BitwiseXor | a >= 0 && b >= 0 -> Just (a `xor` b)
      BitwiseLeftShift | a >= 0 && 0 <= b && b < width -> Just (a * 2 ^ b)
      BitwiseRightShift | a >= 0 && 0 <= b && b < width -> Just (a `div` 2 ^ b)
      _ -> Nothing

    fromOperandEnds (a, b) (c, d) = case op of
      Addition -> Just (a + c, b + d)
      Subtraction -> Just (a - d, b - c)
      Multiplication -> corners (*)
      -- | A divisor that does not take zero keeps the sign it has, and a
      -- quotient that truncates is then monotonic in each operand, so its
      -- extremes are at the corners.
      Division | c > 0 || d < 0 -> corners quot
      -- | A remainder takes the sign of the dividend and stays below the
      -- divisor in magnitude.
      Modulo | a >= 0 && (c > 0 || d < 0) ->
        Just (0, min b (max (abs c) (abs d) - 1))
      BitwiseAnd | a >= 0 && c >= 0 -> Just (0, min b d)
      BitwiseOr | a >= 0 && c >= 0 -> Just (0, allOnes (max b d))
      BitwiseXor | a >= 0 && c >= 0 -> Just (0, allOnes (max b d))
      BitwiseLeftShift | a >= 0 && c >= 0 && d < width -> Just (a * 2 ^ c, b * 2 ^ d)
      BitwiseRightShift | a >= 0 && c >= 0 && d < width -> Just (a `div` 2 ^ d, b `div` 2 ^ c)
      _ -> Nothing

      where

        corners f =
          let values = [f x y | x <- [a, b], y <- [c, d]]
          in Just (minimum values, maximum values)

    -- | The smallest number with all its bits set that is not below the given
    -- one.
    allOnes n = until (>= n) (\m -> 2 * m + 1) 0

-- | The values of a result whose ends are given, in a type with the given
-- range. Within the range they are kept, as a list while it is short enough and
-- as an interval otherwise; outside it, an unsigned type wraps and gives every
-- value of the type, and a signed type raises, so only the part inside is
-- reached, and nothing when no part is.
fitted :: (Integer, Integer) -> (Integer, Integer) -> Integers -> Maybe Values
fitted (tlo, thi) (lo, hi) values
  | tlo <= lo && hi <= thi = Just (asValues values)
  | tlo >= 0 = Just (Interval tlo thi)
  | max lo tlo <= min hi thi = Just (Interval (max lo tlo) (min hi thi))
  | otherwise = Nothing

  where

    asValues (Listed vs) | S.size vs <= valueLimit =
      Discrete (S.map (\v -> Scalar (I (TInteger v DecRepr) Nothing)) vs)
    asValues (Listed vs) = Interval (S.findMin vs) (S.findMax vs)
    asValues (Spanning l h) = Interval l h

-- | What an expression says about the cells under the object it gives: the
-- fields of the summary of a call, the fields a struct written out assigns,
-- and the cells of a struct that is copied from another one. Every other shape
-- says nothing, which leaves the fields of the object unknown.
fieldsIn ::
  ValueAnalysisGlobal -> ValueAnalysisPath -> Expression SemanticAnn -> Returned
fieldsIn global locals expr =
  case expr of
    FunctionCall {} -> fields (returnedBy global locals expr)
    MemberFunctionCall {} -> fields (returnedBy global locals expr)
    DerefMemberFunctionCall {} -> fields (returnedBy global locals expr)
    StructInitializer assignments _ _ ->
      M.fromList (mapMaybe assigned assignments)
    AccessObject obj -> maybe M.empty copied (cellOf obj)
    _ -> M.empty

  where

    fields = maybe M.empty (M.filterWithKey (\path _ -> not (null path)))

    assigned (FieldValueAssignment fieldName value _) = do
      values <- valuesIn global locals value
      return ([identName fieldName], values)
    assigned _ = Nothing

    -- | The cells of the source, filed under the path that hangs below it.
    copied (Cell ident path) =
      M.fromList
        [ (drop (length path) path', varValues entry)
        | (Cell ident' path', entry) <- M.toList (known locals)
        , ident' == ident, path `isPrefixOf` path', length path' > length path ]

-- | The summary of what a call gives back, whether it goes to a function or to
-- a member.
returnedBy ::
  ValueAnalysisGlobal -> ValueAnalysisPath -> Expression SemanticAnn
  -> Maybe Returned
returnedBy global _locals expr =
  case expr of
    FunctionCall ident _args _ -> M.lookup (identName ident) (returnedValues global)
    MemberFunctionCall obj member _args _ -> memberSummary obj (identName member)
    DerefMemberFunctionCall obj member _args _ -> memberSummary obj (identName member)
    _ -> Nothing

  where

    memberSummary obj member = do
      className <- classOfReceiver obj
      M.lookup (memberName className member) (returnedValues global)

-- | The cells an expression reads, in the order it reads them. An element of
-- an array is left out, since the pass does not follow it and so has nothing
-- to say about it.
cellsIn :: Expression SemanticAnn -> [Cell]
cellsIn = concatMap inChild . expressionChildren

  where

    inChild (ChildObject obj) = maybe [] (: []) (cellOf obj)
    inChild (ChildReference _ _) = []
    inChild (ChildExpr expr) = cellsIn expr
    inChild (ChildArg expr) = cellsIn expr
    inChild (ChildConstExpr _) = []

-- | What the message says about each name of a condition: the value it holds
-- and where it got it. A name the path pins answers with the places that gave
-- it the value; a constant of the module answers with no place, since it has
-- none inside the body.
reasonsFor ::
  ValueAnalysisGlobal -> ValueAnalysisPath -> Expression SemanticAnn -> [Reason]
reasonsFor global locals cond =
  mapMaybe reasonOf (nub (cellsIn cond))

  where

    reasonOf cell =
      case M.lookup cell (known locals) of
        Just entry ->
          Just (Reason (cellName cell) (holdsOf entry) (S.toList (valueOrigins entry)))
        Nothing ->
          case cell of
            Cell ident [] ->
              (\value -> Reason ident (OneValue value) [])
                <$> (M.lookup ident (moduleConsts global) >>= constValueOf)
            _ -> Nothing

    holdsOf entry = case varValues entry of
      Interval lo hi -> Between lo hi
      Discrete values ->
        case S.toList values of
          [Scalar value] -> OneValue value
          listedValues ->
            case mapMaybe variantOf listedValues of
              [] -> OneOf (mapMaybe integerOf listedValues)
              names -> OneOfVariants names

-- | The diagnostic: of the places the walk recorded, the conditions whose
-- value the state at them determines, the cases the state rules out and the
-- run-time checks that fail every time, in the order the source has them,
-- which is the order of their positions.
findings :: ValueAnalysisGlobal -> [ValueAnalysisError]
findings global =
  map snd . sortOn fst $
    mapMaybe (\entry@(loc, _) -> (,) loc <$> finding entry) (M.toList (predicates global))
    ++ mapMaybe failing (M.toList (obligations global))

  where

    failing ((loc, kind), (operation, locals)) = do
      failure <- failsBy global locals kind operation
      return (loc, annotateError loc (EFailingCheck failure (reasonsOf locals kind operation)))

    -- | The names of the quantity the check tests: the index, the amount, the
    -- divisor, or both operands for the result of an operation.
    reasonsOf locals kind operation =
      case (kind, operation) of
        (IndexInBounds, IndexOperation _ index) -> reasonsFor global locals index
        (NoOverflow, BinaryOperation _ left right) ->
          nubBy ((==) `on` reasonName)
            (reasonsFor global locals left ++ reasonsFor global locals right)
        (_, BinaryOperation _ _ right) -> reasonsFor global locals right
        _ -> []

    finding (loc, (ConditionPredicate cond, locals)) =
      case verdict locals cond of
        Just value@(B _) ->
          Just (annotateError loc
                  (EInvariantCondition value (reasonsFor global locals cond)))
        _ -> Nothing
    finding (loc, (CasePredicate discriminant variant, locals)) =
      case valuesIn global locals discriminant >>= isVariant variant of
        Just False ->
          Just (annotateError loc
                  (EUnreachableCase variant (reasonsFor global locals discriminant)))
        _ -> Nothing
    finding (loc, (ComparisonPredicate compared, locals)) =
      case verdict locals compared of
        Just value@(B _) ->
          Just (annotateError loc
                  (EInvariantComparison value (reasonsFor global locals compared)))
        _ -> Nothing
    finding (loc, (LoopPredicate from end, _)) =
      if from >= end
        then Just (annotateError loc (EEmptyLoop from end))
        else Nothing

    -- | The folding evaluator answers first, which keeps the arithmetic of a
    -- condition it can work out whole, with its overflow and its division by
    -- zero; the abstract one only gets what it leaves undecided.
    verdict locals cond =
      case evaluate (platform global) (moduleConsts global) locals cond of
        Just value -> Just value
        Nothing -> abstractValue global locals cond

-- | Runs the check over a whole module, with the constants it sees and the
-- returned of the modules it imports, returning the first error and the
-- returned this module adds to them.
--
-- The elements are walked in the order the source has them, and the global
-- state travels from one to the next so that a call reads the summary of the
-- function it calls. No ordering work is needed for that: the language admits
-- neither recursion nor a reference to something declared later (SE-092), so
-- the order of the source is already a topological order of the call graph.
runValueAnalysisCheck ::
  Platform
  -> M.Map Identifier ConstEntry
  -> ReturnedValues
  -> AnnotatedProgram SemanticAnn
  -> (Maybe ValueAnalysisError, ReturnedValues, Proofs)
runValueAnalysisCheck plt consts imported program =
  (listToMaybe (findings final), returnedValues final, M.mapMaybe id (proofs final))

  where

    -- | The conditions the walk records are keyed by their position, so the
    -- state left by the last element holds the whole module in source order
    -- and the diagnostic reads it once.
    final = foldl walk start program

    start = ValueAnalysisGlobal consts plt M.empty imported M.empty M.empty

    walk global astElement =
      globalState . snd $
        runDataflow (DFState (ValueAnalysisPath M.empty) global) (checkElement astElement)
