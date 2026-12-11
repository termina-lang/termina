{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE MultiParamTypeClasses #-}
module Semantic.Utils where
    
import Core.AST
import Parser.AST
import qualified Data.Map.Strict as M
import Utils.Graph
import qualified Data.Set as S
import qualified Semantic.AST as SAST
import Core.Tree (Tree(..), ObjectNode(..))

-- Helper to detect invocations to 'self'
objIsSelf :: Object a -> Bool
objIsSelf (Name ident _ann ) = ident == "self"
objIsSelf (Dereference (Name ident _ann) _ann') = ident == "self"
objIsSelf _ = False

isPort :: Object a -> Maybe Identifier
isPort (MemberAccess obj mident _ann') =
  if objIsSelf obj then Just (identName mident) else Nothing
isPort (DereferenceMemberAccess obj mident _ann') =
  if objIsSelf obj then Just (identName mident) else Nothing
isPort _ = Nothing

----------------------------------------
-- Invocation Dependency in a block of code.
-- Capturing the pattern `self->f()` on objects.
-- As far as I understand it, all objects should have name, and thus, we cannot
-- (or shoudln't) concatenate invocations.

-- We do not have name shadowing, so technically there cannot be two things with
-- the same name. We do not need to insepect 'self->f()', but I am afraid of
-- breaking something else.

type SelfInvocation a = M.Map Identifier (Expression a)

data SelfDep a = SelfDep Identifier a
  deriving Show

instance GraphKey Identifier (SelfDep a) where
  graphKey (SelfDep ident _) = ident

type SelfDepMap a = M.Map Identifier (SelfInvocation a)

selfInv :: Expression a -> SelfInvocation a -> SelfInvocation a
selfInv expr@(MemberFunctionCall obj mident _args _ann) prevMap =
  if objIsSelf obj then M.insert (identName mident) expr prevMap else prevMap
selfInv expr@(DerefMemberFunctionCall obj mident _args _ann) prevMap =
  if objIsSelf obj then M.insert (identName mident) expr prevMap else prevMap
selfInv (BinOp _ left right _ann) prevMap =
  (selfInv right . selfInv left) prevMap
selfInv (Casting expr _ts _ann) prevMap = selfInv expr prevMap
selfInv _ prevMap  = prevMap

selfInvStmt :: Statement a -> SelfInvocation a -> SelfInvocation a
selfInvStmt (DeclarationStmt _vident _accK _type e _ann) prevMap = maybe prevMap (`selfInv` prevMap) e
selfInvStmt (AssignmentStmt _obj e _ann) prevMap = selfInv e prevMap
selfInvStmt (IfElseStmt ifCond elifs mElse _ann) prevMap =
  selfInvIf ifCond .
  flip (foldr selfInvElseIf) elifs $ 
    maybe prevMap (\(CondElse bEl _) -> foldr selfInvStmt prevMap . blockBody $ bEl) mElse

  where

    selfInvIf :: CondIf a -> SelfInvocation a -> SelfInvocation a
    selfInvIf (CondIf eC (Block bIfStmts _) _) =
      selfInv eC .
      flip (foldr selfInvStmt) bIfStmts

    selfInvElseIf :: CondElseIf a -> SelfInvocation a -> SelfInvocation a
    selfInvElseIf (CondElseIf cond blk _) prevMap' =
      selfInv cond $ foldr selfInvStmt prevMap' (blockBody blk)

selfInvStmt (ForLoopStmt _loopIdent _type _initV _endV cBreak (Block stmts _) _ann) prevMap =
  (\prevMap' -> maybe prevMap' (`selfInv` prevMap') cBreak) $
    foldr selfInvStmt prevMap stmts
selfInvStmt (MatchStmt e mcases mDefaultCase _ann) prevMap =
  let casesSelfInv = selfInv e $ foldr selfInvCase prevMap mcases in
  case mDefaultCase of
    Just (DefaultCase blk _) -> 
      foldr selfInvStmt casesSelfInv (blockBody blk)
    Nothing -> casesSelfInv

  where

    selfInvCase :: MatchCase a -> SelfInvocation a -> SelfInvocation a
    selfInvCase (MatchCase _ _ body _) =
      flip (foldr selfInvStmt) . blockBody $ body

selfInvStmt (SingleExpStmt e _ann) prevMap = selfInv e prevMap
selfInvStmt (DiscardStmt e _ann) prevMap = selfInv e prevMap
selfInvStmt (ReturnStmt ret _ann) prevMap = 
  maybe prevMap (`selfInv` prevMap) ret
selfInvStmt (ContinueStmt ret _ann) prevMap = 
  selfInv ret prevMap
selfInvStmt (RebootStmt _ann) prevMap = prevMap

fieldDepStmt :: Statement a -> M.Map Identifier (S.Set Identifier) -> M.Map Identifier (S.Set Identifier)
fieldDepStmt (DeclarationStmt _vident _accK _type e _ann) prevMap = maybe prevMap (`fieldDepExpr` prevMap) e
fieldDepStmt (AssignmentStmt _obj e _ann) prevMap = fieldDepExpr e prevMap
fieldDepStmt (IfElseStmt ifCond elifs mElse _ann) prevMap =
  fieldDepIf ifCond .
  flip (foldr fieldDepElseIf) elifs $ 
    maybe prevMap (\(CondElse bEl _) -> foldr fieldDepStmt prevMap . blockBody $ bEl) mElse

  where

    fieldDepIf :: CondIf a -> M.Map Identifier (S.Set Identifier) -> M.Map Identifier (S.Set Identifier)
    fieldDepIf (CondIf eC (Block bIfStmts _) _) =
      fieldDepExpr eC .
      flip (foldr fieldDepStmt) bIfStmts

    fieldDepElseIf :: CondElseIf a -> M.Map Identifier (S.Set Identifier) -> M.Map Identifier (S.Set Identifier)
    fieldDepElseIf (CondElseIf cond blk _) prevMap' =
      fieldDepExpr cond $ foldr fieldDepStmt prevMap' (blockBody blk)

fieldDepStmt (ForLoopStmt _loopIdent _type _initV _endV cBreak (Block stmts _) _ann) prevMap =
  (\prevMap' -> maybe prevMap' (`fieldDepExpr` prevMap') cBreak) $
    foldr fieldDepStmt prevMap stmts
fieldDepStmt (MatchStmt e mcases mDefaultCase _ann) prevMap =
  let casesFieldDep = fieldDepExpr e $ foldr fieldDepCase prevMap mcases in
  case mDefaultCase of
    Just (DefaultCase blk _) -> 
      foldr fieldDepStmt casesFieldDep (blockBody blk)
    Nothing -> casesFieldDep

  where

    fieldDepCase :: MatchCase a -> M.Map Identifier (S.Set Identifier) -> M.Map Identifier (S.Set Identifier)
    fieldDepCase (MatchCase _ _ body _) =
      flip (foldr fieldDepStmt) . blockBody $ body

fieldDepStmt (SingleExpStmt e _ann) prevMap = fieldDepExpr e prevMap
fieldDepStmt (DiscardStmt e _ann) prevMap = fieldDepExpr e prevMap
fieldDepStmt (ReturnStmt ret _ann) prevMap =
  maybe prevMap (`fieldDepExpr` prevMap) ret
fieldDepStmt (ContinueStmt ret _ann) prevMap = 
  fieldDepExpr ret prevMap
fieldDepStmt (RebootStmt _ann) prevMap = prevMap

fieldDepExpr :: Expression a -> M.Map Identifier (S.Set Identifier) -> M.Map Identifier (S.Set Identifier)
fieldDepExpr (MemberFunctionCall obj mident _args _ann) prevMap =
  case isPort obj of
    Just portId -> case M.lookup portId prevMap of
      Just prevSet -> M.insert portId (S.insert (identName mident) prevSet) prevMap
      Nothing -> M.insert portId (S.singleton (identName mident)) prevMap
    Nothing -> prevMap
fieldDepExpr (DerefMemberFunctionCall obj mident _args _ann) prevMap =
  case isPort obj of
    Just portId -> case M.lookup portId prevMap of
      Just prevSet -> M.insert portId (S.insert (identName mident) prevSet) prevMap
      Nothing -> M.insert portId (S.singleton (identName mident)) prevMap
    Nothing -> prevMap
fieldDepExpr (BinOp _ left right _ann) prevMap =
  (fieldDepExpr right . fieldDepExpr left) prevMap
fieldDepExpr (Casting expr _ts _ann) prevMap = fieldDepExpr expr prevMap
fieldDepExpr _ prevMap  = prevMap

selfInvBlock :: Block a -> SelfInvocation a -> SelfInvocation a
selfInvBlock = flip (foldr selfInvStmt) . blockBody

fieldDepBlock :: Block a 
  -> M.Map Identifier (S.Set Identifier) 
  -> M.Map Identifier (S.Set Identifier)
fieldDepBlock = flip (foldr fieldDepStmt) . blockBody

selfDepClass
  :: ClassMember a
  -> SelfDepMap a -> SelfDepMap a
selfDepClass (ClassField {}) = id
selfDepClass (ClassMethod _ak mId _params _type bRet _ann) =
  M.insert (identName mId) (selfInvBlock bRet M.empty)
selfDepClass (ClassProcedure _ak pId _params bRet _ann) =
  M.insert (identName pId) (selfInvBlock bRet M.empty)
selfDepClass (ClassViewer vId _params _type bRet _ann) =
  M.insert (identName vId) (selfInvBlock bRet M.empty)
selfDepClass (ClassAction _ak aId _param bRet _ann) =
  M.insert (identName aId) (selfInvBlock bRet M.empty)
selfDepClass (ClassCase _ak cId _params bRet _ann) =
  M.insert (identName cId) (selfInvBlock bRet M.empty)

fieldDepClass :: ClassMember a 
  -> M.Map Identifier (S.Set Identifier) 
  -> M.Map Identifier (S.Set Identifier)
fieldDepClass (ClassField {}) = id
fieldDepClass (ClassMethod _ak _mId _params _type bRet _ann) = 
  M.unionWith S.union (fieldDepBlock bRet M.empty)
fieldDepClass (ClassProcedure _ak _pId _params bRet _ann) = 
  M.unionWith S.union (fieldDepBlock bRet M.empty)
fieldDepClass (ClassViewer _vId _params _type bRet _ann) =
  M.unionWith S.union (fieldDepBlock bRet M.empty)
fieldDepClass (ClassAction _ak _aId _param bRet _ann) =
  M.unionWith S.union (fieldDepBlock bRet M.empty)
fieldDepClass (ClassCase _ak _cId _params bRet _ann) =
  M.unionWith S.union (fieldDepBlock bRet M.empty)

-- | A single projection in an access path.
data AccessStep
  = FieldStep Identifier  -- ^ @.field@ or @->field@
  | IndexStep             -- ^ @[_]@; the subscript is opaque (not recorded)
  | DerefStep             -- ^ @*@
  | UnboxStep             -- ^ @unbox@
  deriving (Eq, Ord, Show)

-- | The canonical access path of an lvalue: its root variable plus the chain of
-- projections from root to leaf. Array indexing and unboxing are opaque steps
-- that carry no subscript, so two accesses differing only in an array index
-- share the same path. This is the shared primitive for the analyses that
-- reason about object identity: the move checker projects it to its root (a
-- moved box invalidates every access reached through it), while an aliasing
-- check compares whole paths (distinct struct fields are disjoint storage).
data AccessPath = AccessPath
  { accessRoot  :: Identifier    -- ^ the root variable
  , accessSteps :: [AccessStep]  -- ^ projections, from root to leaf
  } deriving (Eq, Ord, Show)

-- | Append a projection to an access path.
stepBy :: AccessPath -> AccessStep -> AccessPath
stepBy (AccessPath root steps) step = AccessPath root (steps ++ [step])

-- | The canonical access path of an object.
objectPath :: SAST.Object a -> AccessPath
objectPath = objectPathOf SAST.semanticTree

-- | The canonical access path of an object of any AST.
objectPathOf :: Tree expr obj a -> obj a -> AccessPath
objectPathOf tree obj = case treeNode tree obj of
  RootNode ident _ -> AccessPath ident []
  FieldNode inner mident -> objectPathOf tree inner `stepBy` FieldStep mident
  DerefFieldNode inner mident -> objectPathOf tree inner `stepBy` DerefStep `stepBy` FieldStep mident
  DerefNode inner -> objectPathOf tree inner `stepBy` DerefStep
  IndexNode inner _ -> objectPathOf tree inner `stepBy` IndexStep
  UnboxNode inner -> objectPathOf tree inner `stepBy` UnboxStep

-- | The key under which the move checker records a moved object. A move always
-- concerns a whole box (boxes cannot be struct fields or array elements), and a
-- moved box must invalidate every subsequent access reached through it, so the
-- key is the object's root variable.
getMovedHash :: SAST.Object a -> Identifier
getMovedHash = accessRoot . objectPath

-- | Whether two access paths may refer to overlapping storage. They must share
-- a root; from there they are disjoint only if they diverge at a distinct
-- struct field before any shared array index. Array indices are opaque, so two
-- elements of the same array may alias; and a prefix relationship (one path
-- reaches through the other) is an overlap.
mayAlias :: AccessPath -> AccessPath -> Bool
mayAlias (AccessPath root1 steps1) (AccessPath root2 steps2) =
    root1 == root2 && overlap steps1 steps2
  where
    overlap xs ys = case (xs, ys) of
      -- distinct struct fields are disjoint; equal fields keep comparing
      (FieldStep a : as, FieldStep b : bs) -> a == b && overlap as bs
      -- dereference and unbox are transparent single-valued indirections
      (DerefStep : as, DerefStep : bs)     -> overlap as bs
      (UnboxStep : as, UnboxStep : bs)     -> overlap as bs
      -- a prefix, or a shared array index: may alias
      _                                    -> True
