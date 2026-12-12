{-# LANGUAGE DeriveFunctor  #-}
{-# LANGUAGE DeriveFoldable #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE OverloadedStrings #-}

module Semantic.AST
  ( module Semantic.AST
  , module Core.AST
  ) where

import Utils.Annotations
import Core.AST
import Core.Tree
import Utils.Printer
import qualified Data.Text as T

----------------------------------------
-- | Assignable and /accessable/ values. LHS, referencable and accessable.
-- |Object| should not be invoked directly.
data Object a
  = Name Identifier a
  -- ^ Plain identifier |v|
  | ArrayIndexExpression (Object a) (Expression a) a
  -- ^ TArray indexing | eI [ eIx ]|,
  -- value |eI :: exprI a| is an identifier expression, could be a name or a
  -- function call (depending on what |exprI| is)
  | MemberAccess (Object a) (Ident a) a
  -- ^ Data structure/Class access | eI.name |, same as before |ei :: exprI a| is an
  -- expression identifier.
  | Dereference (Object a) a
  -- ^ Dereference | *eI |, |eI| is an identifier expression.
  | DereferenceMemberAccess (Object a) (Ident a) a
  -- ^ Dereference member access | eI->name |, same as before |ei :: exprI a| is an
  | Unbox (Object a) a
  deriving (Show, Functor, Foldable)

instance ShowText (Object a) where
    showText (Name ident _) = T.pack ident
    showText (ArrayIndexExpression obj expr _) = 
        showText obj <> "[" <> showText expr <> "]"
    showText (MemberAccess obj ident _) = 
        showText obj <> "." <> T.pack (identName ident)
    showText (Dereference obj _) = "*" <> showText obj
    showText (DereferenceMemberAccess obj ident _) = 
        "*" <> showText obj <> "." <> T.pack (identName ident)
    showText (Unbox obj _) = "unbox " <> showText obj

-- | First AST after parsing
data Expression
    a -- ^ Annotations
  = AccessObject (Object a)
  | Literal (Lit a) a -- ^ | 24 : i8|
  | ConstExprName Identifier a
  -- ^ Name of a constexpr. 
  | BinOp Op (Expression a) (Expression a) a
  | ReferenceExpression AccessKind (Object a) a
  | Casting (Expression a) (ResolvedType a) a
  -- Invocation expressions
  | FunctionCall (Ident a) [Expression a] a
  | MemberFunctionCall (Object a) (Ident a) [Expression a] a
  -- ^ Class method access | eI.name(x_{1}, ... , x_{n})|
  | DerefMemberFunctionCall (Object a) (Ident a) [Expression a] a
  -- ^ Dereference class method/viewer access | self->name(x_{1}, ... , x_{n})|
  --
  -- These four constructors cannot be used on regular (primitive?) expressions
  -- These two can only be used as the RHS of an assignment:
  | ArrayInitializer (Expression a) (Expression a) a -- ^ TArray initializer, | (13 : i8) + (2 : i8)|
  | ArrayExprListInitializer [Expression a] a -- ^ TArray expression list initializer, | { 13 : i8, 2 : i8 } |
  | StructInitializer
    [FieldAssignment' Expression a] -- ^ Initial value of each field identifier
    (Maybe (ResolvedType a)) -- ^ Type of the structure, when written
    a
  -- These two can only be used as the RHS of an assignment or as a case of a match expression:
  | EnumVariantInitializer
    (Ident a) -- ^ Enum identifier
    (Ident a) -- ^ Variant identifier
    [Expression a] -- ^ list of expressions
    a
  | MonadicVariantInitializer (MonadicVariant a) a
  | StringInitializer String a -- ^ String literal
  | IsEnumVariantExpression
    (Expression a) -- ^ Enum value
    (Ident a) -- ^ Enum identifier
    (Ident a) -- ^ Variant identifier a
    a
  | IsMonadicVariantExpression
    (Expression a) -- ^ Option, Status or Result value
    MonadicVariantLabel -- ^ Variant label
    a
  | ArraySliceExpression AccessKind (Object a) (Expression a) (Expression a) a
  -- ^ TArray slice. This is a reference to an slisce of an array.
  deriving (Show, Functor, Foldable)

instance ShowText (Expression a) where
    showText (AccessObject obj) = showText obj
    showText (Literal c _) = showText c
    showText (ConstExprName ident _) = T.pack ident
    showText (BinOp op lhe rhe _) = showText lhe <> " " <> showText op <> " " <> showText rhe
    showText (ReferenceExpression ak obj _) = "&" <> showText ak <> " " <> showText obj
    showText (Casting e ty _) = "(" <> showText ty <> ") " <> showText e
    showText (FunctionCall ident args _) = 
        T.pack (identName ident) <> "(" <> T.intercalate ", " (map showText args) <> ")"
    showText (MemberFunctionCall obj ident args _) =
        showText obj <> "." <> T.pack (identName ident) <> "(" <> T.intercalate ", " (map showText args) <> ")"
    showText (DerefMemberFunctionCall obj ident args _) = 
        showText obj <> "->" <> T.pack (identName ident) <> "(" <> T.intercalate ", " (map showText args) <> ")"
    showText (ArrayInitializer value size _) =
        "[" <> showText value <> "; " <> showText size <> "]"
    showText (ArrayExprListInitializer exprs _) = 
        "{" <> T.intercalate ", " (map showText exprs) <> "}"
    showText (StructInitializer fs _ _) = 
        "{" <> T.intercalate ", " (map showText fs) <> "}"
    showText (EnumVariantInitializer ident variant args _) = 
        T.pack (identName ident) <> "::" <> T.pack (identName variant) <> "(" <> T.intercalate ", " (map showText args) <> ")"
    showText (MonadicVariantInitializer ov _) = 
        "Some(" <> showText ov <> ")"
    showText (StringInitializer str _) = 
        "\"" <> T.pack str <> "\""
    showText (IsEnumVariantExpression obj ident variant _) = 
        showText obj <> " is " <> T.pack (identName ident) <> "::" <> T.pack (identName variant)
    showText (IsMonadicVariantExpression obj variant _) = 
        showText obj <> " is " <> showText variant
    showText (ArraySliceExpression ak obj lower upper _) = 
         showText ak <> " " <> showText obj <> "[" <> showText lower <> ".." <> showText upper <> "]"

-- | How the passes read the expressions and the objects of this AST.
semanticTree :: Tree Expression Object a
semanticTree = Tree children node

  where

    children e = case e of
      AccessObject obj -> [ChildObject obj]
      Literal {} -> []
      ConstExprName {} -> []
      BinOp _ left right _ -> [ChildExpr left, ChildExpr right]
      ReferenceExpression ak obj _ -> [ChildReference ak obj]
      Casting inner _ _ -> [ChildExpr inner]
      IsEnumVariantExpression value _ _ _ -> [ChildExpr value]
      IsMonadicVariantExpression value _ _ -> [ChildExpr value]
      ArraySliceExpression ak obj lower upper _ ->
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

    node obj = case obj of
      Name ident ann -> RootNode ident ann
      ArrayIndexExpression inner index _ -> IndexNode inner index
      MemberAccess inner ident _ -> FieldNode inner (identName ident)
      DereferenceMemberAccess inner ident _ -> DerefFieldNode inner (identName ident)
      Dereference inner _ -> DerefNode inner
      Unbox inner _ -> UnboxNode inner

instance Annotated Object where
  getAnnotation (Name _ a)                    = a
  getAnnotation (ArrayIndexExpression _ _ a) = a
  getAnnotation (MemberAccess _ _ a)          = a
  getAnnotation (Dereference _ a)             = a
  getAnnotation (DereferenceMemberAccess _ _ a) = a
  getAnnotation (Unbox _ a)                   = a

  updateAnnotation (Name n _) = Name n
  updateAnnotation (ArrayIndexExpression obj e _) = ArrayIndexExpression obj e
  updateAnnotation (MemberAccess obj n _) = MemberAccess obj n
  updateAnnotation (Dereference obj _) = Dereference obj
  updateAnnotation (DereferenceMemberAccess obj n _) = DereferenceMemberAccess obj n
  updateAnnotation (Unbox obj _) = Unbox obj

instance Annotated Expression where
  getAnnotation (AccessObject obj)                = getAnnotation obj
  getAnnotation (Literal _ a)                     = a
  getAnnotation (ConstExprName _ a)               = a
  getAnnotation (BinOp _ _ _ a)                   = a
  getAnnotation (ReferenceExpression _ _ a)       = a
  getAnnotation (Casting _ _ a)                   = a
  getAnnotation (FunctionCall _ _ a)              = a
  getAnnotation (StructInitializer _ _ a)         = a
  getAnnotation (EnumVariantInitializer _ _ _ a)  = a
  getAnnotation (ArrayInitializer _ _ a)          = a
  getAnnotation (ArrayExprListInitializer _ a)    = a
  getAnnotation (MonadicVariantInitializer _ a)    = a
  getAnnotation (MemberFunctionCall _ _ _ a)      = a
  getAnnotation (DerefMemberFunctionCall _ _ _ a) = a
  getAnnotation (IsEnumVariantExpression _ _ _ a) = a
  getAnnotation (IsMonadicVariantExpression _ _ a) = a
  getAnnotation (ArraySliceExpression _ _ _ _ a)    = a
  getAnnotation (StringInitializer _ a) = a

  updateAnnotation (AccessObject obj) = AccessObject . updateAnnotation obj
  updateAnnotation (Literal c _) = Literal c
  updateAnnotation (ConstExprName ident _) = ConstExprName ident
  updateAnnotation (BinOp op e1 e2 _) = BinOp op e1 e2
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
  updateAnnotation (ArraySliceExpression ak obj e1 e2 _) = ArraySliceExpression ak obj e1 e2
  updateAnnotation (StringInitializer s _) = StringInitializer s

data MatchCase a = MatchCase
  {
    matchIdentifier :: Ident a
  , matchBVars      :: [Ident a] -- ^ variables the variant binds
  , matchBody       :: Block a
  , matchAnnotation :: a
  } deriving (Show, Functor, Foldable)

data DefaultCase a = DefaultCase
  (Block a)
  a
  deriving (Show, Functor, Foldable)

data CondIf a = CondIf
  {
    condIfCond       :: Expression a
  , condIfBody       :: Block a
  , condIfAnnotation :: a
  } deriving (Show, Functor, Foldable)

data CondElse a = CondElse
  {
    condElseBody       :: Block a
  , condElseAnnotation :: a
  } deriving (Show, Functor, Foldable)

data CondElseIf a = CondElseIf
  {
    condElseIfCond       :: Expression a
  , condElseIfBody       :: Block a
  , condElseIfAnnotation :: a
  } deriving (Show, Functor, Foldable)

data Statement a =
  -- | Declaration statement
  DeclarationStmt
    (Ident a) -- ^ name of the variable
    AccessKind -- ^ kind of declaration (mutable "var" or immutable "let")
    (ResolvedType a) -- ^ type of the variable
    (Maybe (Expression a)) -- ^ initialization expression, absent in a deferred declaration
    a
  | AssignmentStmt
    (Object a) -- ^ left hand side of the assignment
    (Expression a) -- ^ assignment expression
    a
  | IfElseStmt
    (CondIf a) -- ^ if condition and body
    [CondElseIf a] -- ^ list of else if blocks
    (Maybe (CondElse a)) -- ^ statements in the else block
    a
  -- | For loop
  | ForLoopStmt
    (Ident a) -- ^ name of the iterator variable
    (ResolvedType a) -- ^ type of iterator variable
    (Expression a) -- ^ initial value of the iterator
    (Expression a) -- ^ final value of the iterator
    (Maybe (Expression a)) -- ^ break condition (optional)
    (Block a) -- ^ statements in the for loop
    a
  | MatchStmt
    (Expression a) -- ^ expression to match
    [MatchCase a] -- ^ list of match cases
    (Maybe (DefaultCase a)) -- ^ default case
    a
  | SingleExpStmt
    (Expression a) -- ^ expression
    a
  -- | Read of a fixed-location field whose value is discarded (_ = e;)
  | DiscardStmt
    (Expression a) -- ^ expression
    a
  | ReturnStmt
    (Maybe (Expression a)) -- ^ return expression
    a
  | ContinueStmt
    (Expression a)
    a
  | RebootStmt a
  deriving (Show, Functor, Foldable)

-- | |BlockRet| represent a body block with its return statement
data Block a
  = Block
  {
    blockBody :: [Statement a],
    blockAnnotation :: a
  }
  deriving (Show, Functor, Foldable)

----------------------------------------
type TerminaType = TerminaType' Expression

type ResolvedType = ResolvedType' Expression
type Parameter = Parameter' ResolvedType
type Lit = Lit' ResolvedType
type Modifier = Modifier' Expression
type FieldDefinition = FieldDefinition' ResolvedType
type EnumVariant = EnumVariant' ResolvedType
type MonadicVariant = MonadicVariant' Expression

type AnnASTElement = AnnASTElement' ResolvedType Expression Block
type FieldAssignment = FieldAssignment' Expression
type Global = Global' ResolvedType Expression

type TypeDef = TypeDef' ResolvedType Expression Block

type InterfaceMember = InterfaceMember' ResolvedType Expression
type ClassMember = ClassMember' ResolvedType Block

type AnnotatedProgram a = [AnnASTElement' ResolvedType Expression Block a]
