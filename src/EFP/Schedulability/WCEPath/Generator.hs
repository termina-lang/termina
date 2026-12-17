module EFP.Schedulability.WCEPath.Generator (
    opensPaths,
    genTransactionalWCEPS
) where

import Elaboration.AST
import qualified Semantic.Types as STYPES
import EFP.Schedulability.WCEPath.AST
import EFP.Schedulability.WCEPath.Types
import Utils.Annotations
import Text.Parsec.Pos


mergeLocations :: BlockPosition -> BlockPosition -> BlockPosition
mergeLocations (BlockPosition startLine startCol _ _)
    (BlockPosition _ _ endLine endCol) = BlockPosition startLine startCol endLine endCol

-- | The location from the start of the first to the end of the second
mergeSourceLocations :: Location -> Location -> Location
mergeSourceLocations (Position source start _) (Position _ _ end) = Position source start end
mergeSourceLocations loc _ = loc

loc2BlockPos :: Location -> BlockPosition
loc2BlockPos (Position _ startPos endPos) =
    BlockPosition
        (toInteger $ sourceLine startPos)
        (toInteger $ sourceColumn startPos)
        (toInteger $ sourceLine endPos)
        (toInteger $ sourceColumn endPos)
loc2BlockPos _ = error "Unable to obtain source code position"

-- | The position and the annotation of a block of the given element
at :: STYPES.SemanticAnn -> (BlockPosition -> WCEPSemAnn -> b) -> b
at ann block = let loc = getLocation ann in block (loc2BlockPos loc) (WCEPBlock loc)

-- | A regular block that covers the given element
regularAt :: STYPES.SemanticAnn -> WCEPathBlock WCEPSemAnn
regularAt ann = at ann WCEPRegularBlock

mergePath :: WCEPathBlock WCEPSemAnn -> [WCEPathBlock WCEPSemAnn] -> [WCEPathBlock WCEPSemAnn]
mergePath newPath [] = [newPath]
mergePath (WCEPRegularBlock blockPos newAnn) (WCEPRegularBlock pathPos pathAnn : rest) =
    WCEPRegularBlock (mergeLocations pathPos blockPos)
        (WCEPBlock (mergeSourceLocations (getLocation pathAnn) (getLocation newAnn))) : rest
mergePath newPath paths' = newPath : paths'

-- | A loop bound, which the constant folding leaves as a literal.
loopBound :: Expression STYPES.SemanticAnn -> Integer
loopBound (Literal (I (TInteger value _) _) _) = value
loopBound _ = error "Unsupported loop bound in the generation of the paths"

genExpressionPath :: Expression STYPES.SemanticAnn -> [WCEPathBlock WCEPSemAnn] -> [WCEPathBlock WCEPSemAnn]
genExpressionPath (MemberFunctionCall _obj ident _args ann) acc =
    at ann (WCEPathMemberFunctionCall (identName ident)) : acc
genExpressionPath (DerefMemberFunctionCall _obj ident _args ann) acc =
    at ann (WCEPathMemberFunctionCall (identName ident)) : acc
genExpressionPath (CheckedBinOp _op left right _) acc =
    genExpressionPath right (genExpressionPath left acc)
genExpressionPath (UncheckedBinOp _op left right _) acc =
    genExpressionPath right (genExpressionPath left acc)
genExpressionPath (Casting expr _ _) acc =
    genExpressionPath expr acc
genExpressionPath (FunctionCall _f args _) acc =
    foldr genExpressionPath acc args
genExpressionPath (StructInitializer fields _ _) acc =
    foldr genFAExpressionPath acc fields

    where

        genFAExpressionPath :: FieldAssignment STYPES.SemanticAnn -> [WCEPathBlock WCEPSemAnn] -> [WCEPathBlock WCEPSemAnn]
        genFAExpressionPath (FieldValueAssignment _ expr _) acc' = genExpressionPath expr acc'
        genFAExpressionPath (FieldAddressAssignment _ _ ann') acc' = mergePath (regularAt ann') acc'
        genFAExpressionPath (FieldPortConnection _ _ _ ann') acc' = mergePath (regularAt ann') acc'

genExpressionPath (EnumVariantInitializer _ _ args _) acc =
    foldr genExpressionPath acc args
genExpressionPath (ArrayInitializer value size _) acc =
    let sizePath = genExpressionPath value acc
        valuePath = genExpressionPath size sizePath
    in valuePath
genExpressionPath (ArrayExprListInitializer exprs _) acc =
    foldr genExpressionPath acc exprs
genExpressionPath (MonadicVariantInitializer ov ann) acc =
    case ov of
        Ok expr -> genExpressionPath expr acc
        Error expr -> genExpressionPath expr acc
        Some expr -> genExpressionPath expr acc
        Failure expr -> genExpressionPath expr acc
        _ -> mergePath (regularAt ann) acc
genExpressionPath expr acc =
    mergePath (regularAt (getAnnotation expr)) acc

genRegularBlockPath :: [WCEPathBlock WCEPSemAnn] -> [Statement STYPES.SemanticAnn] -> [WCEPathBlock WCEPSemAnn]
genRegularBlockPath acc [] = acc
genRegularBlockPath acc (DeclarationStmt _ _ _ expr _ : xs) =
    let exprPath = maybe acc (`genExpressionPath` acc) expr
    in genRegularBlockPath exprPath xs
genRegularBlockPath acc (AssignmentStmt _ expr _ : xs) =
    let exprPath = genExpressionPath expr acc
    in genRegularBlockPath exprPath xs
genRegularBlockPath acc (SingleExpStmt expr _ : xs) =
    let exprPath = genExpressionPath expr acc
    in genRegularBlockPath exprPath xs
genRegularBlockPath acc (DiscardStmt expr _ : xs) =
    let exprPath = genExpressionPath expr acc
    in genRegularBlockPath exprPath xs

uniqueRegularBlocks :: [WCEPathBlock WCEPSemAnn] -> [WCEPathBlock WCEPSemAnn]
uniqueRegularBlocks [] = []
uniqueRegularBlocks (WCEPRegularBlock loc ann : xs) =
    WCEPRegularBlock loc ann : filter (\case WCEPRegularBlock _ _ -> False; _ -> True) xs
uniqueRegularBlocks (x : xs) = x : uniqueRegularBlocks xs

-- | The block of a path that runs through a branch, given its inner blocks
type BranchKind = [WCEPathBlock WCEPSemAnn] -> BlockPosition -> WCEPSemAnn -> WCEPathBlock WCEPSemAnn

-- | The branches of an if or a match, each with its kind, its annotation and its body.
branchesOf :: BasicBlock STYPES.SemanticAnn -> [(BranchKind, STYPES.SemanticAnn, Block STYPES.SemanticAnn)]
branchesOf (IfElseBlock ifBlk elifs mElse _) =
    (WCEPathCondIf, condIfAnnotation ifBlk, condIfBody ifBlk)
    : [ (WCEPathCondElseIf, ann, blk) | CondElseIf _ blk ann <- elifs ]
    ++ [ (WCEPathCondElse, condElseAnnotation elseBlk, condElseBody elseBlk) | Just elseBlk <- [mElse] ]
branchesOf (MatchBlock _ cases mDefaultCase _) =
    [ (WCEPathMatchCase, ann, blk) | MatchCase _ _ blk ann <- cases ]
    ++ [ (WCEPathMatchCase, ann, blk) | Just (DefaultCase blk ann) <- [mDefaultCase] ]
branchesOf _ = []

-- | Whether a path holds an interaction, which keeps it apart from the regular blocks around it.
interacts :: [WCEPathBlock WCEPSemAnn] -> Bool
interacts [WCEPRegularBlock {}] = False
interacts _ = True

-- | Whether the branches of an if or a match open paths of their own.
opensPaths :: BasicBlock STYPES.SemanticAnn -> Bool
opensPaths blk = or [ any interacts (genWCEPaths [] (blockBody body)) | (_, _, body) <- branchesOf blk ]

-- | The paths of a branch, or a regular block for the construct when the branch has no interaction.
branchPaths :: STYPES.SemanticAnn -> BranchKind -> STYPES.SemanticAnn -> Block STYPES.SemanticAnn -> [WCEPathBlock WCEPSemAnn]
branchPaths constructAnn kind branchAnn blk =
    map (\p -> if interacts p then at branchAnn (kind (reverse p)) else regularAt constructAnn)
        (genWCEPaths [] (blockBody blk))

genPaths :: BasicBlock STYPES.SemanticAnn -> [WCEPathBlock WCEPSemAnn]
genPaths (RegularBlock stmts) =
    genRegularBlockPath [] stmts

genPaths blk@(IfElseBlock _ _ _ ann) =
    uniqueRegularBlocks (concat [ branchPaths ann kind branchAnn body | (kind, branchAnn, body) <- branchesOf blk ])

genPaths blk@(MatchBlock _ _ _ ann) =
    uniqueRegularBlocks (concat [ branchPaths ann kind branchAnn body | (kind, branchAnn, body) <- branchesOf blk ])

genPaths (ForLoopBlock _ _ lower upper _ blk ann) =
    uniqueRegularBlocks (branchPaths ann (WCEPathForLoop (loopBound lower) (loopBound upper)) ann blk)

genPaths (SendMessage obj _ ann) =
    [at ann (WCEPSendMessage (portOf "SendMessage" obj))]
genPaths (ProcedureInvoke obj procId _args ann) =
    [at ann (WCEPProcedureInvoke (portOf "ProcedureInvoke" obj) procId)]
genPaths (AtomicLoad _obj _expr ann) = [regularAt ann]
genPaths (AtomicStore _obj _expr ann) = [regularAt ann]
genPaths (AtomicArrayLoad _obj _index _expr ann) = [regularAt ann]
genPaths (AtomicArrayStore _obj _index _expr ann) = [regularAt ann]
genPaths (AtomicFetchAdd _obj _value _expr ann) = [regularAt ann]
genPaths (AtomicArrayFetchAdd _obj _index _value _expr ann) = [regularAt ann]
genPaths (AllocBox obj _args ann) =
    [at ann (WCEPAllocBox (portOf "AllocBox" obj))]
genPaths (FreeBox obj _args ann) =
    [at ann (WCEPFreeBox (portOf "FreeBox" obj))]
genPaths (DequeTake _end _obj _args ann) = [regularAt ann]
genPaths (DequePut _end _obj _args ann) = [regularAt ann]
genPaths (DequeExchange _kind _obj _args _out ann) = [regularAt ann]
genPaths (ReturnBlock _ ann) =
    [at ann WCEPReturn]
genPaths (ContinueBlock expr ann) =
    case expr of
        (MemberFunctionCall _obj ident _args _) -> [at ann (WCEPContinue (identName ident))]
        (DerefMemberFunctionCall _obj ident _args _) -> [at ann (WCEPContinue (identName ident))]
        _ -> error "Unexpected expression in Continue block when generating WCE paths"
genPaths (RebootBlock ann) =
    [at ann WCEPReboot]
genPaths (NoReturnCall expr ann) =
    case expr of
        (FunctionCall ident _args _) -> [at ann (WCEPNoReturnCall (identName ident))]
        _ -> error "Unexpected expression in NoReturnCall block when generating WCE paths"
genPaths (SystemCall _obj syscallId _args ann) =
    [at ann (WCEPSystemCall syscallId)]

-- | The port of an operation on a port
portOf :: String -> Object STYPES.SemanticAnn -> Identifier
portOf _ (MemberAccess _ portId _) = identName portId
portOf _ (DereferenceMemberAccess _ portId _) = identName portId
portOf operation _ = error ("Unexpected object in " ++ operation ++ " block when generating WCE paths")

genWCEPaths :: [[WCEPathBlock WCEPSemAnn]] -> [BasicBlock STYPES.SemanticAnn] -> [[WCEPathBlock WCEPSemAnn]]
genWCEPaths paths [] = paths
genWCEPaths paths (blk : xs) =
    let newPaths = genPaths blk
        appendedPaths = if null paths then [[p] | p <- newPaths] else
            concatMap (\prevPath -> map (`mergePath` prevPath) newPaths) paths
    in
    genWCEPaths appendedPaths xs

-- | The paths of a member with a body, named by their position.
genClassMemberWCEPs :: Identifier -> ClassMember STYPES.SemanticAnn -> [WCEPath WCEPSemAnn]
genClassMemberWCEPs className member =
    case member of
        ClassMethod _ ident _ _ blk ann -> paths ident blk ann
        ClassProcedure _ ident _ blk ann -> paths ident blk ann
        ClassAction _ ident _ blk ann -> paths ident blk ann
        ClassViewer ident _ _ blk ann -> paths ident blk ann
        _ -> []

    where

        paths ident blk ann =
            zipWith (\idx path ->
                WCEPath className (identName ident) ("path" ++ show idx) path (WCEPPathTy (getLocation ann)))
                [(0 :: Integer) ..] (reverse <$> genWCEPaths [] (blockBody blk))

genTransactionalWCEPS :: AnnotatedProgram STYPES.SemanticAnn -> [WCEPath WCEPSemAnn]
genTransactionalWCEPS (TypeDefinition (Class _kind ident members _ _) _ : xs) =
    let classWCEPs = concatMap (genClassMemberWCEPs (identName ident)) members
    in
        classWCEPs ++ genTransactionalWCEPS xs
genTransactionalWCEPS (_ : xs) = genTransactionalWCEPS xs
genTransactionalWCEPS [] = []
