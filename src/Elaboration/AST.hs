{-# LANGUAGE DeriveFunctor  #-}
{-# LANGUAGE DeriveFoldable #-}

-- | The elaborated AST: the lowered AST with the run-time checks decided.
--
-- Array accesses, array slices and binary operations come in a checked form,
-- which the generator emits with the check of the OSAL, and an unchecked form,
-- which it emits as the plain C operation. The other constructs and the types
-- are those of the semantic AST.
module Elaboration.AST (
  module Elaboration.AST,
  module Core.AST,
  module BasicBlocks,
  TerminaType, ResolvedType
) where

import Core.AST
import Core.Tree
import BasicBlocks
import Semantic.AST (TerminaType, ResolvedType)
import Utils.Annotations

data Object a
  = Name Identifier a
  -- | An array access whose index goes through the bounds check.
  | CheckedArrayIndex (Object a) (Expression a) a
  -- | An array access whose index is known to fall inside the array.
  | UncheckedArrayIndex (Object a) (Expression a) a
  | MemberAccess (Object a) (Ident a) a
  | Dereference (Object a) a
  | DereferenceMemberAccess (Object a) (Ident a) a
  | Unbox (Object a) a
  deriving (Show, Functor, Foldable)

data Expression a
  = AccessObject (Object a)
  | Literal (Lit' ResolvedType a) a
  -- | A binary operation emitted with the check of its operator: the amount of
  -- a shift, the result of a signed operation or the divisor of an unsigned
  -- division or remainder.
  | CheckedBinOp Op (Expression a) (Expression a) a
  -- | A binary operation emitted as the C operator alone.
  | UncheckedBinOp Op (Expression a) (Expression a) a
  | ReferenceExpression AccessKind (Object a) a
  | Casting (Expression a) (ResolvedType a) a
  | FunctionCall (Ident a) [Expression a] a
  | MemberFunctionCall (Object a) (Ident a) [Expression a] a
  | DerefMemberFunctionCall (Object a) (Ident a) [Expression a] a
  | ArrayInitializer (Expression a) (Expression a) a
  | ArrayExprListInitializer [Expression a] a
  | StructInitializer [FieldAssignment' Expression a] (Maybe (ResolvedType a)) a
  | EnumVariantInitializer (Ident a) (Ident a) [Expression a] a
  | MonadicVariantInitializer (MonadicVariant' Expression a) a
  | StringInitializer String a
  | IsEnumVariantExpression (Expression a) (Ident a) (Ident a) a
  | IsMonadicVariantExpression (Expression a) MonadicVariantLabel a
  -- | An array slice whose bounds go through the slice check.
  | CheckedArraySlice AccessKind (Object a) (Expression a) (Expression a) a
  -- | An array slice whose bounds are known to fall inside the array.
  | UncheckedArraySlice AccessKind (Object a) (Expression a) (Expression a) a
  -- | The index of an atomic access to an element of an array, with the size
  -- of the array first, which goes through the bounds check.
  | CheckedIndex (Expression a) (Expression a) a
  deriving (Show, Functor, Foldable)

-- | How the passes read the expressions and the objects of this AST.
elaboratedTree :: Tree Expression Object a
elaboratedTree = Tree children node

  where

    children e = case e of
      AccessObject obj -> [ChildObject obj]
      Literal {} -> []
      CheckedBinOp _ left right _ -> [ChildExpr left, ChildExpr right]
      UncheckedBinOp _ left right _ -> [ChildExpr left, ChildExpr right]
      ReferenceExpression ak obj _ -> [ChildReference ak obj]
      Casting inner _ _ -> [ChildExpr inner]
      IsEnumVariantExpression value _ _ _ -> [ChildExpr value]
      IsMonadicVariantExpression value _ _ -> [ChildExpr value]
      CheckedArraySlice ak obj lower upper _ ->
        [ChildReference ak obj, ChildExpr lower, ChildExpr upper]
      UncheckedArraySlice ak obj lower upper _ ->
        [ChildReference ak obj, ChildExpr lower, ChildExpr upper]
      MemberFunctionCall obj _ args _ -> ChildObject obj : map ChildArg args
      DerefMemberFunctionCall obj _ args _ -> ChildObject obj : map ChildArg args
      FunctionCall _ args _ -> map ChildArg args
      ArrayInitializer inner size _ -> [ChildExpr inner, ChildConstExpr size]
      ArrayExprListInitializer exprs _ -> map ChildExpr exprs
      StructInitializer fields _ _ -> concatMap fieldAssignmentChildren fields
      EnumVariantInitializer _ _ args _ -> map ChildExpr args
      MonadicVariantInitializer variant _ -> map ChildExpr (monadicVariantExprs variant)
      StringInitializer {} -> []
      CheckedIndex size index _ -> [ChildConstExpr size, ChildExpr index]

    node obj = case obj of
      Name ident ann -> RootNode ident ann
      CheckedArrayIndex inner index _ -> IndexNode inner index
      UncheckedArrayIndex inner index _ -> IndexNode inner index
      MemberAccess inner ident _ -> FieldNode inner (identName ident)
      DereferenceMemberAccess inner ident _ -> DerefFieldNode inner (identName ident)
      Dereference inner _ -> DerefNode inner
      Unbox inner _ -> UnboxNode inner

-- | The operator and the operands of a binary operation, checked or not.
binaryOperation :: Expression a -> Maybe (Op, Expression a, Expression a)
binaryOperation (CheckedBinOp op left right _) = Just (op, left, right)
binaryOperation (UncheckedBinOp op left right _) = Just (op, left, right)
binaryOperation _ = Nothing

instance Annotated Object where
  getAnnotation (Name _ a)                      = a
  getAnnotation (CheckedArrayIndex _ _ a)       = a
  getAnnotation (UncheckedArrayIndex _ _ a)     = a
  getAnnotation (MemberAccess _ _ a)            = a
  getAnnotation (Dereference _ a)               = a
  getAnnotation (DereferenceMemberAccess _ _ a) = a
  getAnnotation (Unbox _ a)                     = a

  updateAnnotation (Name n _) = Name n
  updateAnnotation (CheckedArrayIndex obj e _) = CheckedArrayIndex obj e
  updateAnnotation (UncheckedArrayIndex obj e _) = UncheckedArrayIndex obj e
  updateAnnotation (MemberAccess obj n _) = MemberAccess obj n
  updateAnnotation (Dereference obj _) = Dereference obj
  updateAnnotation (DereferenceMemberAccess obj n _) = DereferenceMemberAccess obj n
  updateAnnotation (Unbox obj _) = Unbox obj

instance Annotated Expression where
  getAnnotation (AccessObject obj)                = getAnnotation obj
  getAnnotation (Literal _ a)                    = a
  getAnnotation (CheckedBinOp _ _ _ a)            = a
  getAnnotation (UncheckedBinOp _ _ _ a)          = a
  getAnnotation (ReferenceExpression _ _ a)       = a
  getAnnotation (Casting _ _ a)                   = a
  getAnnotation (FunctionCall _ _ a)              = a
  getAnnotation (StructInitializer _ _ a)         = a
  getAnnotation (EnumVariantInitializer _ _ _ a)  = a
  getAnnotation (ArrayInitializer _ _ a)          = a
  getAnnotation (ArrayExprListInitializer _ a)    = a
  getAnnotation (MonadicVariantInitializer _ a)   = a
  getAnnotation (MemberFunctionCall _ _ _ a)      = a
  getAnnotation (DerefMemberFunctionCall _ _ _ a) = a
  getAnnotation (IsEnumVariantExpression _ _ _ a) = a
  getAnnotation (IsMonadicVariantExpression _ _ a) = a
  getAnnotation (CheckedArraySlice _ _ _ _ a)     = a
  getAnnotation (UncheckedArraySlice _ _ _ _ a)   = a
  getAnnotation (StringInitializer _ a)           = a
  getAnnotation (CheckedIndex _ _ a)              = a

  updateAnnotation (AccessObject obj) = AccessObject . updateAnnotation obj
  updateAnnotation (Literal c _) = Literal c
  updateAnnotation (CheckedBinOp op e1 e2 _) = CheckedBinOp op e1 e2
  updateAnnotation (UncheckedBinOp op e1 e2 _) = UncheckedBinOp op e1 e2
  updateAnnotation (ReferenceExpression ak obj _) = ReferenceExpression ak obj
  updateAnnotation (Casting e ty _) = Casting e ty
  updateAnnotation (FunctionCall f es _) = FunctionCall f es
  updateAnnotation (StructInitializer fs ty _) = StructInitializer fs ty
  updateAnnotation (EnumVariantInitializer id1 id2 es _) = EnumVariantInitializer id1 id2 es
  updateAnnotation (ArrayInitializer e s _) = ArrayInitializer e s
  updateAnnotation (ArrayExprListInitializer es _) = ArrayExprListInitializer es
  updateAnnotation (MonadicVariantInitializer ov _) = MonadicVariantInitializer ov
  updateAnnotation (MemberFunctionCall obj f es _) = MemberFunctionCall obj f es
  updateAnnotation (DerefMemberFunctionCall obj f es _) = DerefMemberFunctionCall obj f es
  updateAnnotation (IsEnumVariantExpression obj id1 id2 _) = IsEnumVariantExpression obj id1 id2
  updateAnnotation (IsMonadicVariantExpression obj v _) = IsMonadicVariantExpression obj v
  updateAnnotation (CheckedArraySlice ak obj e1 e2 _) = CheckedArraySlice ak obj e1 e2
  updateAnnotation (UncheckedArraySlice ak obj e1 e2 _) = UncheckedArraySlice ak obj e1 e2
  updateAnnotation (StringInitializer s _) = StringInitializer s
  updateAnnotation (CheckedIndex size index _) = CheckedIndex size index

type Lit = Lit' ResolvedType
type Parameter = Parameter' ResolvedType
type Modifier = Modifier' Expression
type FieldDefinition = FieldDefinition' ResolvedType
type EnumVariant = EnumVariant' ResolvedType
type InterfaceMember = InterfaceMember' ResolvedType Expression
type FieldAssignment = FieldAssignment' Expression
type MonadicVariant = MonadicVariant' Expression

type MatchCase = MatchCase' ResolvedType Expression Object
type DefaultCase = DefaultCase' ResolvedType Expression Object
type CondIf = CondIf' ResolvedType Expression Object
type CondElse = CondElse' ResolvedType Expression Object
type CondElseIf = CondElseIf' ResolvedType Expression Object
type Statement = Statement' ResolvedType Expression Object
type BasicBlock = BasicBlock' ResolvedType Expression Object
type Block = Block' ResolvedType Expression Object

type AnnASTElement = AnnASTElement' ResolvedType Expression Block
type Global = Global' ResolvedType Expression
type TypeDef = TypeDef' ResolvedType Expression Block
type ClassMember = ClassMember' ResolvedType Block
type AnnotatedProgram a = [AnnASTElement' ResolvedType Expression Block a]
