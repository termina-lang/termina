{-# LANGUAGE DeriveFunctor  #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The shape of a body as a sequence of basic blocks, parametric in the
-- types, the expressions and the objects it holds, as the core AST is. Each
-- stage that works on basic blocks instantiates it with its own: the lowered
-- AST with the expressions of the semantic AST, and the elaborated AST with the
-- expressions whose run-time checks are decided.
module BasicBlocks where

import Core.AST (Identifier, Ident, AccessKind)
import Core.Tree (Child'(..))
import Utils.Annotations

import Data.Maybe (maybeToList)

data DequeEnd = DequeBack | DequeFront
  deriving (Show, Eq)

-- | What a put into a deque does when the deque is full: try_put leaves the new
-- box out and replace takes the one at the front out
data DequeExchangeKind = DequeTryPut | DequeReplace
  deriving (Show, Eq)

data MatchCase' ty expr obj a = MatchCase
  {
    matchIdentifier :: Ident a
  , matchBVars      :: [Ident a] -- ^ variables the variant binds
  , matchBody       :: Block' ty expr obj a
  , matchAnnotation :: a
  } deriving (Functor, Foldable)

data DefaultCase' ty expr obj a = DefaultCase
  (Block' ty expr obj a)
  a
  deriving (Functor, Foldable)

data CondIf' ty expr obj a = CondIf
  {
    condIfCond       :: expr a
  , condIfBody       :: Block' ty expr obj a
  , condIfAnnotation :: a
  } deriving (Functor, Foldable)

data CondElse' ty expr obj a = CondElse
  {
    condElseBody       :: Block' ty expr obj a
  , condElseAnnotation :: a
  } deriving (Functor, Foldable)

data CondElseIf' ty expr obj a = CondElseIf
  {
    condElseIfCond       :: expr a
  , condElseIfBody       :: Block' ty expr obj a
  , condElseIfAnnotation :: a
  } deriving (Functor, Foldable)

data Statement' ty expr obj a =
  -- | Declaration statement
  DeclarationStmt
    (Ident a) -- ^ name of the variable
    AccessKind -- ^ kind of declaration (mutable "var" or immutable "let")
    (ty a) -- ^ type of the variable
    (Maybe (expr a)) -- ^ optional initialization expression
    a
  | AssignmentStmt
    (obj a) -- ^ left hand side of the assignment
    (expr a) -- ^ assignment expression
    a
  | SingleExpStmt
    (expr a) -- ^ expression
    a
  -- | Read of a fixed-location field whose value is discarded
  | DiscardStmt
    (expr a) -- ^ expression
    a
  deriving (Functor, Foldable)

data BasicBlock' ty expr obj a =
    -- | If-else-if basic block
    IfElseBlock
        (CondIf' ty expr obj a) -- ^ if condition and body
        [CondElseIf' ty expr obj a] -- ^ list of else if blocks
        (Maybe (CondElse' ty expr obj a)) a -- ^ statements in the else block
    -- | For-loop basic block
    | ForLoopBlock
        (Ident a) -- ^ name of the iterator variable
        (ty a) -- ^ type of iterator variable
        (expr a) -- ^ initial value of the iterator
        (expr a) -- ^ final value of the iterator
        (Maybe (expr a)) -- ^ break condition (optional)
        (Block' ty expr obj a) a
    -- | Match basic block
    | MatchBlock (expr a) [MatchCase' ty expr obj a] (Maybe (DefaultCase' ty expr obj a)) a
    -- | Send message
    | SendMessage (obj a) (expr a) a
    -- | Invoke a resource procedure
    | ProcedureInvoke
        (obj a) -- ^ access port
        Identifier -- ^ name of the procedure
        [expr a] -- ^ list of arguments
        a
    | AtomicLoad
        (obj a) -- ^ access port
        (expr a) -- ^ expression that points to the object where the value will be stored
        a
    | AtomicStore
        (obj a) -- ^ access port
        (expr a) -- ^ value to store
        a
    | AtomicArrayLoad
        (obj a) -- ^ access port
        (expr a) -- ^ index expression
        (expr a) -- ^ expression that points to the object where the value will be stored
        a
    | AtomicArrayStore
        (obj a) -- ^ access port
        (expr a) -- ^ index expression
        (expr a) -- ^ value to store
        a
    | AtomicFetchAdd
        (obj a) -- ^ access port
        (expr a) -- ^ value to add
        (expr a) -- ^ expression that points to the object where the previous value will be stored
        a
    | AtomicArrayFetchAdd
        (obj a) -- ^ access port
        (expr a) -- ^ index expression
        (expr a) -- ^ value to add
        (expr a) -- ^ expression that points to the object where the previous value will be stored
        a
    -- | Call to the alloc procedure of a memory allocator
    | AllocBox
        (obj a) -- port that implements the allocator interface
        (expr a) -- ^ argument expression
        a
    -- | Call to the free procedure of a memory allocator
    | FreeBox
        (obj a) -- port that implements the allocator interface
        (expr a) -- ^ argument expression
        a
    -- | Call to the take or take_back procedure of a deque
    | DequeTake
        DequeEnd -- ^ end of the deque the box comes out of
        (obj a) -- ^ port that accesses the deque
        (expr a) -- ^ argument expression
        a
    -- | Call to the put or put_front procedure of a deque
    | DequePut
        DequeEnd -- ^ end of the deque the box goes into
        (obj a) -- ^ port that accesses the deque
        (expr a) -- ^ box expression
        a
    -- | Call to the try_put or replace procedure of a deque
    | DequeExchange
        DequeExchangeKind
        (obj a) -- ^ port that accesses the deque
        (expr a) -- ^ box expression
        (expr a) -- ^ reference to the option that gets the box left out
        a
    -- | Regular block (list of statements)
    | RegularBlock [Statement' ty expr obj a]
    | ReturnBlock
        (Maybe (expr a)) -- ^ return expression
        a
    | ContinueBlock
        (expr a)
        a
    | RebootBlock a
    -- | Call to an extern noreturn function
    | NoReturnCall
        (expr a) -- ^ call expression
        a
    -- | System call
    | SystemCall
        (obj a) -- ^ access port
        Identifier -- ^ name of the system call
        [expr a] -- ^ list of arguments
        a
    deriving (Functor, Foldable)

-- | The annotation of a basic block, which is the one of the statement it
-- comes from. A regular block has none, since each of its statements keeps
-- its own.
basicBlockAnnotation :: BasicBlock' ty expr obj a -> Maybe a
basicBlockAnnotation blk = case blk of
    IfElseBlock _ _ _ a -> Just a
    ForLoopBlock _ _ _ _ _ _ a -> Just a
    MatchBlock _ _ _ a -> Just a
    SendMessage _ _ a -> Just a
    ProcedureInvoke _ _ _ a -> Just a
    AtomicLoad _ _ a -> Just a
    AtomicStore _ _ a -> Just a
    AtomicArrayLoad _ _ _ a -> Just a
    AtomicArrayStore _ _ _ a -> Just a
    AtomicFetchAdd _ _ _ a -> Just a
    AtomicArrayFetchAdd _ _ _ _ a -> Just a
    AllocBox _ _ a -> Just a
    FreeBox _ _ a -> Just a
    DequeTake _ _ _ a -> Just a
    DequePut _ _ _ a -> Just a
    DequeExchange _ _ _ _ a -> Just a
    RegularBlock _ -> Nothing
    ReturnBlock _ a -> Just a
    ContinueBlock _ a -> Just a
    RebootBlock a -> Just a
    NoReturnCall _ a -> Just a
    SystemCall _ _ _ a -> Just a

-- | |BlockRet| represent a body block with its return statement
data Block' ty expr obj a
  = Block
  {
    blockBody :: [BasicBlock' ty expr obj a],
    blockAnnotation :: a
  }
  deriving (Functor, Foldable)

deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (MatchCase' ty expr obj a)
deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (DefaultCase' ty expr obj a)
deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (CondIf' ty expr obj a)
deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (CondElse' ty expr obj a)
deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (CondElseIf' ty expr obj a)
deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (Statement' ty expr obj a)
deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (BasicBlock' ty expr obj a)
deriving instance (Show (ty a), Show (expr a), Show (obj a), Show a) => Show (Block' ty expr obj a)

instance Annotated (Statement' ty expr obj) where
  getAnnotation (DeclarationStmt _ _ _ _ ann) = ann
  getAnnotation (AssignmentStmt _ _ ann) = ann
  getAnnotation (SingleExpStmt _ ann) = ann
  getAnnotation (DiscardStmt _ ann) = ann

  updateAnnotation (DeclarationStmt idk ak t expr _) =
    DeclarationStmt idk ak t expr
  updateAnnotation (AssignmentStmt obj expr _) =
    AssignmentStmt obj expr
  updateAnnotation (SingleExpStmt expr _) =
    SingleExpStmt expr
  updateAnnotation (DiscardStmt expr _) =
    DiscardStmt expr

-- | The children of a basic block that only evaluates expressions, in
-- evaluation order. The blocks that branch return 'Nothing', since what they
-- mean to a pass is not the list of expressions they contain.
simpleBlockChildren :: BasicBlock' ty expr obj a -> Maybe [Child' expr obj a]
simpleBlockChildren bb = case bb of
  SendMessage obj expr _ -> Just [ChildObject obj, ChildExpr expr]
  ProcedureInvoke obj _ args _ -> Just (ChildObject obj : map ChildArg args)
  SystemCall obj _ args _ -> Just (ChildObject obj : map ChildArg args)
  AtomicLoad obj expr _ -> Just [ChildObject obj, ChildExpr expr]
  AtomicStore obj expr _ -> Just [ChildObject obj, ChildExpr expr]
  AtomicArrayLoad obj index expr _ -> Just [ChildObject obj, ChildExpr index, ChildExpr expr]
  AtomicArrayStore obj index expr _ -> Just [ChildObject obj, ChildExpr index, ChildExpr expr]
  AtomicFetchAdd obj value expr _ -> Just [ChildObject obj, ChildExpr value, ChildExpr expr]
  AtomicArrayFetchAdd obj index value expr _ -> Just [ChildObject obj, ChildExpr index, ChildExpr value, ChildExpr expr]
  AllocBox obj expr _ -> Just [ChildObject obj, ChildExpr expr]
  FreeBox obj expr _ -> Just [ChildObject obj, ChildExpr expr]
  DequeTake _ obj expr _ -> Just [ChildObject obj, ChildExpr expr]
  DequePut _ obj expr _ -> Just [ChildObject obj, ChildExpr expr]
  DequeExchange _ obj expr out _ -> Just [ChildObject obj, ChildExpr expr, ChildExpr out]
  ReturnBlock mExpr _ -> Just (map ChildExpr (maybeToList mExpr))
  ContinueBlock expr _ -> Just [ChildExpr expr]
  RebootBlock _ -> Just []
  NoReturnCall expr _ -> Just [ChildExpr expr]
  IfElseBlock {} -> Nothing
  ForLoopBlock {} -> Nothing
  MatchBlock {} -> Nothing
  RegularBlock {} -> Nothing
