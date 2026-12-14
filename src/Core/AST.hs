{-# LANGUAGE DeriveFunctor     #-}
{-# LANGUAGE DeriveFoldable    #-}
{-# LANGUAGE EmptyDataDeriving #-}
{-# LANGUAGE KindSignatures    #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE ViewPatterns #-}

-- | Module defining core AST

module Core.AST where

import Utils.Annotations
import Utils.Printer
import qualified Data.Text as T
import Numeric
import Data.Bits

-- | Integer representation.  
-- A value of this type is used to indicate the representation in which the
-- value was introduced. It will be later used by the code generator to generate
-- the correspoding literal using the same representation.
data IntRepr = DecRepr | HexRepr 
  deriving (Show, Eq, Ord)

-- | Termina integers
-- A Termina integer is defined by its value and its numeric representation.
data TInteger = TInteger Integer IntRepr
  deriving (Show, Eq, Ord)

instance Num TInteger where
    (TInteger v1 r1) + (TInteger v2 _) = TInteger (v1 + v2) r1
    (TInteger v1 r1) - (TInteger v2 _) = TInteger (v1 - v2) r1
    (TInteger v1 r1) * (TInteger v2 _) = TInteger (v1 * v2) r1
    abs (TInteger v r) = TInteger (abs v) r
    signum (TInteger v r) = TInteger (signum v) r
    fromInteger v = TInteger v DecRepr

instance Real TInteger where
    toRational (TInteger v _) = toRational v

instance Enum TInteger where
    toEnum i = TInteger (toEnum i) DecRepr
    fromEnum (TInteger v _) = fromEnum v

instance Integral TInteger where
    toInteger (TInteger v _) = v
    quotRem (TInteger v1 r1) (TInteger v2 _) =
        let (q, r) = quotRem v1 v2 in
        (TInteger q r1, TInteger r r1)

instance Bits TInteger where
    (.&.) (TInteger v1 r1) (TInteger v2 _) = TInteger (v1 .&. v2) r1
    (.|.) (TInteger v1 r1) (TInteger v2 _) = TInteger (v1 .|. v2) r1
    xor (TInteger v1 r1) (TInteger v2 _) = TInteger (v1 `xor` v2) r1
    shiftL (TInteger v r) i = TInteger (shiftL v i) r
    shiftR (TInteger v r) i = TInteger (shiftR v i) r
    rotateL (TInteger v r) i = TInteger (rotateL v i) r
    rotateR (TInteger v r) i = TInteger (rotateR v i) r
    complement (TInteger v r) = TInteger (complement v) r
    bitSizeMaybe _ = Nothing
    bitSize _ = error "bitSize: TInteger is of infinite size"
    isSigned _ = True
    bit i = TInteger (bit i) DecRepr
    popCount (TInteger v _) = popCount v
    testBit (TInteger v _) = testBit v

instance ShowText TInteger where
    showText (TInteger value DecRepr) = T.pack $ show value
    showText (TInteger value HexRepr) = T.toUpper . T.pack $ "0x" <> showHex value ""

data FloatRepr = FPDecimal | FPScientific
  deriving (Show, Eq, Ord)

data TFloat = TFloat Double FloatRepr
  deriving (Show, Eq, Ord)

instance ShowText TFloat where
    showText (TFloat value FPDecimal)    = T.pack $ showFFloat Nothing value ""
    showText (TFloat value FPScientific) = T.pack $ showEFloat Nothing value ""

-- | Annotated AST element
data AnnASTElement' ty expr blk a =
  -- | Function constructor
  Function
    (Ident a) -- ^ function identifier (name)
    [Parameter' ty a] -- ^ list of parameters (possibly empty)
    (Maybe (ty a)) -- ^ type of the return value (optional)
    (blk a) -- ^ statements block (with return)
    [Modifier' expr a] -- ^ list of possible modifiers
    a -- ^ transpiler annotations

  -- | Declaration of a function implemented in C, outside Termina
  | ExternFunction
    (Ident a) -- ^ function identifier, which is also the C symbol
    [Parameter' ty a] -- ^ list of parameters (possibly empty)
    (Maybe (ty a)) -- ^ type of the return value (optional)
    ReturnMode -- ^ whether a call comes back to the caller
    [Modifier' expr a] -- ^ list of possible modifiers
    a -- ^ transpiler annotations

  -- | Global declaration constructor
  | GlobalDeclaration
    (Global' ty expr a) -- ^ the global object

  -- | Type definition constructor
  | TypeDefinition
    (TypeDef' ty expr blk a) -- ^ the type definition (struct, union, etc.)
    a
  deriving (Show, Functor, Foldable)

instance Annotated (AnnASTElement' ty expr blk) where
  getAnnotation :: AnnASTElement' ty expr blk a -> a
  getAnnotation (Function _ _ _ _ _ a) = a
  getAnnotation (ExternFunction _ _ _ _ _ a) = a
  getAnnotation (GlobalDeclaration glb) =  getAnnotation glb
  getAnnotation (TypeDefinition _ a) =  a

  updateAnnotation :: AnnASTElement' ty expr blk a -> a -> AnnASTElement' ty expr blk a
  updateAnnotation (Function n p r b m _) = Function n p r b m
  updateAnnotation (ExternFunction n p r k m _) = ExternFunction n p r k m
  updateAnnotation (GlobalDeclaration glb) = GlobalDeclaration . updateAnnotation glb
  updateAnnotation (TypeDefinition t _) = TypeDefinition t

data ModuleImport' pf a = ModuleImport
  { moduleIdentifier ::  pf  -- Filepath!
  , moduleAnn :: a
  }
  deriving (Functor, Foldable, Show)

-- | Whether a call to a function comes back to the caller. Only an extern
-- function can be declared @noreturn@: it hands control to software outside
-- Termina, and its calls are placed like a @reboot@.
data ReturnMode = Returns | NoReturn
  deriving (Show, Eq)

-- | Modifier data type
-- Modifiers can be applied to different constructs. They must include
-- an identifier and also may define an expression.
data Modifier' expr a = Modifier Identifier (Maybe (expr a))
  deriving (Show, Functor, Foldable)

-- | Identifiers as `String`
type Identifier = String

-- | A name written in the source, with the annotation of the place it is
-- written. Equality and order compare the names and ignore the annotations.
data Ident a = Ident {
  identName :: Identifier
  , identAnnotation :: a
} deriving (Show, Functor, Foldable)

instance Eq (Ident a) where
  lhs == rhs = identName lhs == identName rhs

instance Ord (Ident a) where
  compare lhs rhs = compare (identName lhs) (identName rhs)

instance Annotated Ident where
  getAnnotation = identAnnotation
  updateAnnotation ident a = ident { identAnnotation = a }

data TypeParameter' expr a =
  -- | Identifier that might be a defined type or a constant
  TypeParamIdentifier (Ident a)
  | TypeParamTypeSpec (TypeSpecifier' expr a)
  | TypeParamSize (expr a)
  deriving (Show, Ord, Eq, Functor, Foldable)

-- | A type as the source writes it. A primitive type is written by its name,
-- which the language reserves.
data TypeSpecifier' expr a
  = TSNamedType (Ident a) [TypeParameter' expr a]
  | TSArray (TypeSpecifier' expr a) (expr a)
  -- Non-primitive types
  | TSReference AccessKind (TypeSpecifier' expr a)
  | TSBoxSubtype (TypeSpecifier' expr a)
  -- | Fixed-location types
  | TSLocation (TypeSpecifier' expr a)
  -- | Port types
  | TSAccessPort (TypeSpecifier' expr a)
  | TSSinkPort (TypeSpecifier' expr a) (Ident a)
  | TSInPort (TypeSpecifier' expr a) (Ident a)
  | TSOutPort (TypeSpecifier' expr a)
  deriving (Show, Ord, Eq, Functor, Foldable)

-- | Termina types
data TerminaType' expr a
  -- Primitive types
  = TUInt8 | TUInt16 | TUInt32 | TUInt64
  | TInt8 | TInt16 | TInt32 | TInt64 | TUSize
  | TBool | TChar | TFloat32 | TFloat64
  | TStruct Identifier
  | TEnum Identifier
  | TInterface InterfaceKind Identifier
  | TArray (TerminaType' expr a) (expr a)
  -- Built-in polymorphic types
  | TOption (TerminaType' expr a)
  | TResult (TerminaType' expr a) (TerminaType' expr a)
  | TStatus (TerminaType' expr a)
  | TMsgQueue (TerminaType' expr a) (expr a) -- Message queues
  | TPool (TerminaType' expr a) (expr a) -- Memory pools
  | TAtomic (TerminaType' expr a) -- TAtomic variables
  | TAtomicArray (TerminaType' expr a) (expr a) -- TAtomic arrays
  | TDeque (TerminaType' expr a) (expr a) -- Deques of boxes owned by one component
  | TAllocator (TerminaType' expr a) -- Interface of memory pools
  | TAtomicAccess (TerminaType' expr a) -- Interface to access atomic variables
  | TAtomicArrayAccess (TerminaType' expr a) (expr a) -- Interface to access atomic arrays
  | TDequeAccess (TerminaType' expr a) -- Interface to access deques
  -- Components of a unit test, and the interfaces through which a case
  -- reaches them
  | TTestEmitter (TerminaType' expr a) -- Emitter that a case fires
  | TTestChannel (TerminaType' expr a) (expr a) -- Channel that a case reads
  | TTestPool (TerminaType' expr a) (expr a) -- Pool that a case observes
  | TTestEmitterAccess (TerminaType' expr a)
  | TTestChannelAccess (TerminaType' expr a)
  -- Non-primitive types
  | TReference AccessKind (TerminaType' expr a)
  | TBoxSubtype (TerminaType' expr a)
  | TConstSubtype (TerminaType' expr a)
  -- | Fixed-location types
  | TFixedLocation (TerminaType' expr a)
  -- | Port types
  | TAccessPort (TerminaType' expr a)
  | TSinkPort (TerminaType' expr a) Identifier
  | TInPort (TerminaType' expr a) Identifier
  | TOutPort (TerminaType' expr a)
  -- | Unit type
  | TUnit
  -- | Global object types
  | TGlobal ClassKind Identifier
  deriving (Show, Functor, Foldable)

instance Eq (TerminaType' expr a) where
  TUInt8 == TUInt8 = True
  TUInt16 == TUInt16 = True
  TUInt32 == TUInt32 = True
  TUInt64 == TUInt64 = True
  TInt8 == TInt8 = True
  TInt16 == TInt16 = True
  TInt32 == TInt32 = True
  TInt64 == TInt64 = True
  TUSize == TUSize = True
  TBool == TBool = True
  TChar == TChar = True
  TFloat32 == TFloat32 = True
  TFloat64 == TFloat64 = True
  TStruct ident == TStruct ident' = ident == ident'
  TEnum ident == TEnum ident' = ident == ident'
  TUnit == TUnit = True
  _ == _ = False

-- | We define an ordering for Termina types to be able to use them as keys in maps and sets.
-- The comparison is only supported for basic types, struct and enum types. 
-- For other types, we return EQ.
instance Ord (TerminaType' expr a) where
  compare t1 t2 = compare (typeTag t1) (typeTag t2) <> compareSame t1 t2
    where

      typeTag :: TerminaType' expr a -> Int
      typeTag TUInt8 = 0
      typeTag TUInt16 = 1
      typeTag TUInt32 = 2
      typeTag TUInt64 = 3
      typeTag TInt8 = 4
      typeTag TInt16 = 5
      typeTag TInt32 = 6
      typeTag TInt64 = 7
      typeTag TUSize = 8
      typeTag TBool = 9
      typeTag TChar = 10
      typeTag (TStruct _) = 11
      typeTag (TEnum _) = 12
      typeTag TUnit = 13
      typeTag TFloat32 = 14
      typeTag TFloat64 = 15
      typeTag _ = 16

      compareSame :: TerminaType' expr a -> TerminaType' expr a -> Ordering
      compareSame TUInt8 TUInt8 = EQ
      compareSame TUInt16 TUInt16 = EQ
      compareSame TUInt32 TUInt32 = EQ
      compareSame TUInt64 TUInt64 = EQ
      compareSame TInt8 TInt8 = EQ
      compareSame TInt16 TInt16 = EQ
      compareSame TInt32 TInt32 = EQ
      compareSame TInt64 TInt64 = EQ
      compareSame TUSize TUSize = EQ
      compareSame TBool TBool = EQ
      compareSame TChar TChar = EQ
      compareSame TFloat32 TFloat32 = EQ
      compareSame TFloat64 TFloat64 = EQ
      compareSame (TStruct id1) (TStruct id2) = compare id1 id2
      compareSame (TEnum id1) (TEnum id2) = compare id1 id2
      compareSame TUnit TUnit = EQ
      compareSame _ _ = EQ  -- Different constructors, already handled by typeTag

-- | Type written in the source, once resolved: the type it denotes and the
-- names written in it, in source order, which are those of types and, in the
-- type of a port, that of the action it triggers
data ResolvedType' expr a = ResolvedType {
  terminaType :: TerminaType' expr a
  , typeIdents :: [Ident a]
} deriving (Show, Functor, Foldable)

instance (ShowText (expr a)) => ShowText (ResolvedType' expr a) where
  showText = showText . terminaType

instance (ShowText (expr a)) => ShowText (TerminaType' expr a) where

    showText TUInt8 = "u8"
    showText TUInt16 = "u16"
    showText TUInt32 = "u32"
    showText TUInt64 = "u64"
    showText TInt8 = "i8"
    showText TInt16 = "i16"
    showText TInt32 = "i32"
    showText TInt64 = "i64"
    showText TUSize = "usize"
    showText TBool = "bool"
    showText TChar = "char"
    showText TFloat32 = "f32"
    showText TFloat64 = "f64"
    showText (TConstSubtype ts) = "const " <> showText ts
    showText (TStruct ident) = T.pack ident
    showText (TEnum ident) = T.pack ident
    showText (TInterface _ ident) = T.pack ident
    showText (TGlobal _ ident) = T.pack ident
    showText (TArray ts size) = "[" <> showText ts <> "; "  <> showText size <> "]"
    showText (TOption ty) = "Option<" <> showText ty <> ">"
    showText (TResult tyOk tyError) = "Result<" <> showText tyOk <> ", " <> showText tyError <> ">"
    showText (TStatus ty) = "Status<" <> showText ty <> ">"
    showText (TMsgQueue ts size) = "MsgQueue<" <> showText ts <> ", " <> showText size <> ">"
    showText (TPool ts size) = "Pool<" <> showText ts <> ", " <> showText size <> ">"
    showText (TAllocator ts) = "Allocator<" <> showText ts <> ">"
    showText (TAtomicAccess ts) = "AtomicAccess<" <> showText ts <> ">"
    showText (TAtomicArrayAccess ts size) = "AtomicArrayAccess<" <> showText ts <> ", " <> showText size <> ">"
    showText (TAtomic ts) = "Atomic<" <> showText ts <> ">"
    showText (TAtomicArray ts size) = "AtomicArray<" <> showText ts <> ", " <> showText size <> ">"
    showText (TDeque ts size) = "Deque<" <> showText ts <> ", " <> showText size <> ">"
    showText (TDequeAccess ts) = "DequeAccess<" <> showText ts <> ">"
    showText (TTestEmitter ts) = "TestEmitter<" <> showText ts <> ">"
    showText (TTestChannel ts size) = "TestChannel<" <> showText ts <> ", " <> showText size <> ">"
    showText (TTestPool ts size) = "TestPool<" <> showText ts <> ", " <> showText size <> ">"
    showText (TTestEmitterAccess ts) = "TestEmitterAccess<" <> showText ts <> ">"
    showText (TTestChannelAccess ts) = "TestChannelAccess<" <> showText ts <> ">"
    showText (TReference ak ts) = "&" <> showText ak <> showText ts
    showText (TBoxSubtype ts) = "box " <> showText ts
    showText (TFixedLocation ts) = "loc " <> showText ts
    showText (TAccessPort ts) = "access " <> showText ts
    showText (TSinkPort ts ident) = "sink " <> showText ts <> " triggers " <> T.pack ident
    showText (TInPort ts ident) = "in " <> showText ts <> " triggers " <> T.pack ident
    showText (TOutPort ts) = "out " <> showText ts
    showText TUnit = "unit"

-- | The mode of a reference: read, read and write, write only (out, which
-- the receiver assigns before it returns), and the private access of an action
-- to its own class.
data AccessKind = Immutable | Mutable | Out | Private
  deriving (Show, Ord, Eq)

-- | Whether the receiver of a reference of the mode writes through it.
writable :: AccessKind -> Bool
writable ak = ak == Mutable || ak == Out

-- | A reference that the receiver writes through: &mut or &out.
pattern TWritableRef :: TerminaType' expr a -> TerminaType' expr a
pattern TWritableRef ty <- TReference (writable -> True) ty

instance ShowText AccessKind where
    showText Mutable = "mut "
    showText Out = "out "
    showText Private = "priv "
    showText Immutable = ""

data PortConnectionKind = InboundPortConnection | OutboundPortConnection | AccessPortConnection
  deriving (Show, Ord, Eq)

data Op
  = Multiplication
  | Division
  | Addition
  | Subtraction
  | Modulo
  | BitwiseLeftShift
  | BitwiseRightShift
  | RelationalLT
  | RelationalLTE
  | RelationalGT
  | RelationalGTE
  | RelationalEqual
  | RelationalNotEqual
  | BitwiseAnd
  | BitwiseOr
  | BitwiseXor
  | LogicalAnd
  | LogicalOr
  deriving (Show, Eq)

instance ShowText Op where
    showText Addition = "+"
    showText Subtraction = "-"
    showText Multiplication = "*"
    showText Division = "/"
    showText Modulo = "%"
    showText BitwiseAnd = "&"
    showText BitwiseOr = "|"
    showText BitwiseXor = "^"
    showText BitwiseLeftShift = "<<"
    showText BitwiseRightShift = ">>"
    showText RelationalLT = "<"
    showText RelationalLTE = "<="
    showText RelationalGT = ">"
    showText RelationalGTE = ">="
    showText RelationalEqual = "=="
    showText RelationalNotEqual = "!="
    showText LogicalAnd = "&&"
    showText LogicalOr = "||"

data MonadicVariant' expr a =
  None | Some (expr a)
  | Ok (expr a) | Error (expr a)
  | Success | Failure (expr a)
  deriving (Show, Functor, Foldable)

instance (ShowText (expr a)) => ShowText (MonadicVariant' expr a) where
    showText (Some e) = "Some(" <> showText e <> ")"
    showText None = "None"
    showText (Ok e) = "Ok(" <> showText e <> ")"
    showText (Error e) = "Error(" <> showText e <> ")"
    showText Success = "Success"
    showText (Failure e) = "Failure(" <> showText e <> ")"

data MonadicVariantLabel = NoneLabel | SomeLabel | OkLabel | ErrorLabel | SuccessLabel | FailureLabel
  deriving (Show)

instance ShowText MonadicVariantLabel where
    showText SomeLabel = "Some"
    showText NoneLabel = "None"
    showText OkLabel = "Ok"
    showText ErrorLabel = "Error"
    showText SuccessLabel = "Success"
    showText FailureLabel = "Failure"

----------------------------------------
-- | Datatype representing Global Declarations.
-- There are three types of global declarations:
-- - global objects  (tasks, resources or handlers)
-- - constants
data Global' ty expr a
  =
    -- | Task global variable constructor
    Task
      (Ident a) -- ^ name of the task
      (ty a) -- ^ type of the variable
      (Maybe (expr a)) -- ^ initialization expression (optional)
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations
    -- | Shared resource global variable constructor
    | Resource
      (Ident a) -- ^ name of the variable
      (ty a) -- ^ type of the variable
      (Maybe (expr a)) -- ^ initialization expression (optional)
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations

    | Channel
      (Ident a) -- ^ name of the variable
      (ty a) -- ^ type of the variable
      (Maybe (expr a)) -- ^ initialization expression (optional)
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations

    | Emitter
      (Ident a) -- ^ name of the variable
      (ty a) -- ^ type of the variable
      (Maybe (expr a)) -- ^ initialization expression (optional)
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations

    -- | Handler global variable constructor
    | Handler
      (Ident a) -- ^ name of the variable
      (ty a) -- ^ type of the variable
      (Maybe (expr a)) -- ^ initialization expression (optional)
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations

    -- | Instance of a test class, only in a test
    | Test
      (Ident a) -- ^ name of the variable
      (ty a) -- ^ type of the variable
      (Maybe (expr a)) -- ^ initialization expression (optional)
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations

    -- | Constant constructor
    | Const
      (Ident a) -- ^ name of the constant
      (ty a) -- ^ type of the constant
      (expr a) -- ^ initialization expression
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations
    -- | Constant expression constructor
    | ConstExpr
      (Ident a) -- ^ name of the constant
      (ty a) -- ^ type of the constant
      (expr a) -- ^ initialization expression
      [Modifier' expr a] -- ^ list of possible modifiers
      a -- ^ transpiler annotations

  deriving (Show, Functor, Foldable)

instance Annotated (Global' ty expr) where
  getAnnotation (Task _ _ _ _ a) = a
  getAnnotation (Resource _ _ _ _ a)   = a
  getAnnotation (Channel _ _ _ _ a)    = a
  getAnnotation (Emitter _ _ _ _ a)    = a
  getAnnotation (Handler _ _ _ _ a)   = a
  getAnnotation (Test _ _ _ _ a)   = a
  getAnnotation (Const _ _ _ _ a)    = a
  getAnnotation (ConstExpr _ _ _ _ a)    = a

  updateAnnotation (Task n t i m _) = Task n t i m
  updateAnnotation (Resource n t i m _) = Resource n t i m
  updateAnnotation (Channel n t i m _) = Channel n t i m
  updateAnnotation (Emitter n t i m _) = Emitter n t i m
  updateAnnotation (Handler n t i m _) = Handler n t i m
  updateAnnotation (Test n t i m _) = Test n t i m
  updateAnnotation (Const n t i m _) = Const n t i m
  updateAnnotation (ConstExpr n t i m _) = ConstExpr n t i m

-- Extremelly internal type definition
data TypeDef' ty expr blk a
  = Struct (Ident a) [FieldDefinition' ty a]  [Modifier' expr a]
  | Enum (Ident a) [EnumVariant' ty a] [Modifier' expr a]
  | Class ClassKind (Ident a) [ClassMember' ty blk a] [Ident a] [Modifier' expr a]
  | Interface InterfaceKind (Ident a) [Ident a] [InterfaceMember' ty expr a] [Modifier' expr a]
  deriving (Show, Functor, Foldable)

instance ShowText (TypeDef' ty expr blk a) where
    showText (Struct ident _ _) = T.pack $ "struct " <> (identName ident)
    showText (Enum ident _ _) = T.pack $ "enum " <> (identName ident)
    showText (Class TaskClass ident _ _ _) = T.pack $ "task class " <> (identName ident)
    showText (Class ResourceClass ident _ _ _) = T.pack $ "resource class " <> (identName ident)
    showText (Class HandlerClass ident _ _ _) = T.pack $ "handler class " <> (identName ident)
    showText (Class TestClass ident _ _ _) = T.pack $ "test class " <> (identName ident)
    showText (Class EmitterClass ident _ _ _) = T.pack $ "emitter class " <> (identName ident)
    showText (Class ChannelClass ident _ _ _) = T.pack $ "channel class " <> (identName ident)
    showText (Interface RegularInterface ident _ _ _) = T.pack $ "interface " <> (identName ident)
    showText (Interface SystemInterface ident _ _ _) = T.pack $ "system interface " <> (identName ident)
    showText (Interface TestInterface ident _ _ _) = T.pack $ "test interface " <> (identName ident)

-- | Who declares an interface: the programmer (RegularInterface) or the
-- transpiler (SystemInterface, and TestInterface, which only a test class
-- reaches). The C of an access port is the same for the three.
data InterfaceKind = RegularInterface | SystemInterface | TestInterface
  deriving (Show, Ord, Eq)

data ClassKind = TaskClass | ResourceClass | HandlerClass | EmitterClass | ChannelClass | TestClass
  deriving (Show, Ord, Eq)

-------------------------------------------------
-- Interface Member
data InterfaceMember' ty expr a
  =
    -- | Procedure
    InterfaceProcedure
      AccessKind -- ^ access kind (immutable, mutable)
      (Ident a) -- ^ name of the procedure
      [Parameter' ty a] -- ^ list of parameters (possibly empty)
      [Modifier' expr a] -- ^ list of possible modifiers
      a
  deriving (Show, Functor, Foldable)

instance Annotated (InterfaceMember' ty expr) where
  getAnnotation (InterfaceProcedure _ _ _ _ a) = a

  updateAnnotation (InterfaceProcedure ak n ps m _) = InterfaceProcedure ak n ps m

-------------------------------------------------
-- Class Member
data ClassMember' ty blk a
  =
    -- | Fields. They form the state  of the object
    ClassField
      (FieldDefinition' ty a) -- ^ the field
    -- | Methods. Methods are internal functions that can access the
    -- state of the object and call other methods of the same class.
    | ClassMethod
      AccessKind  -- ^ access kind (immutable, mutable or private)
      (Ident a) -- ^ name of the method
      [Parameter' ty a] -- ^ list of parameters (possibly empty)
      (Maybe (ty a)) -- ^ type of the return value (optional)
      (blk a) -- ^ statements block (with return) a
      a -- ^ transpiler annotation
    -- | Procedures. They can only be used on shared resources, and constitute their
    -- interface with the outside world. They define a list of parameters and a block
    -- of statements. They do not return any value.
    | ClassProcedure
      AccessKind -- ^ access kind (immutable, mutable or private)
      (Ident a) -- ^ name of the procedure
      [Parameter' ty a] -- ^ list of parameters (possibly empty)
      (blk a) -- ^ statements block (with return) a
      a -- ^ transpiler annotation
    | ClassViewer
      (Ident a) -- ^ name of the viewer
      [Parameter' ty a] -- ^ list of parameters (possibly empty)
      (Maybe (ty a)) -- ^ return type of the viewer
      (blk a) -- ^ statements block (with return) a
      a -- ^ transpiler annotation
    -- | Actions. They run when an event arrives through a port and return no
    -- value.
    | ClassAction
      AccessKind  -- ^ access kind (immutable or private)
      (Ident a) -- ^ name of the method
      (Maybe (Parameter' ty a)) -- ^ input parameter
      (blk a) -- ^ statements block (with return) a
      a -- ^ transpiler annotation
    -- | Cases of a test class. The harness runs them one after another and
    -- they return no value.
    | ClassCase
      AccessKind  -- ^ access kind (private)
      (Ident a) -- ^ name of the case
      [Parameter' ty a] -- ^ parameters, which a case does not have
      (blk a) -- ^ statements block (with return) a
      a -- ^ transpiler annotation
  deriving (Show, Functor, Foldable)

instance Annotated (ClassMember' ty blk) where
  getAnnotation (ClassField fld) = getAnnotation fld
  getAnnotation (ClassMethod _ _ _ _ _ a) = a
  getAnnotation (ClassProcedure _ _ _ _ a) = a
  getAnnotation (ClassViewer _ _ _ _ a) = a
  getAnnotation (ClassAction _ _ _ _ a) = a
  getAnnotation (ClassCase _ _ _ _ a) = a

  updateAnnotation (ClassField fld) = ClassField . updateAnnotation fld
  updateAnnotation (ClassMethod ak n ps t b _) = ClassMethod ak n ps t b
  updateAnnotation (ClassProcedure ak n ps b _) = ClassProcedure ak n ps b
  updateAnnotation (ClassViewer n ps t b _) = ClassViewer n ps t b
  updateAnnotation (ClassAction ak n p b _) = ClassAction ak n p b
  updateAnnotation (ClassCase ak n ps b _) = ClassCase ak n ps b


----------------------------------------

-- | Parameter data type
--
-- This type constructor is used to build the parameters that are
-- listed as part of the definition of a function.
--
-- This type constructor takes two arguments:
-- - the identifier of the parameter
-- - the type of the parameter
data Parameter' ty a = Parameter {
  paramIdentifier      :: Ident a -- ^ paramter identifier (name)
  , paramType :: ty a -- ^ type of the parameter
  , paramAnnotation :: a -- ^ transpiler annotations
} deriving (Show, Functor, Foldable)

data FieldAssignment' expr a =
  FieldValueAssignment (Ident a) (expr a) a
  | FieldAddressAssignment (Ident a) (expr a) a
  | FieldPortConnection PortConnectionKind (Ident a) (Ident a) a
  deriving (Show, Functor, Foldable)

instance (ShowText (expr a)) => ShowText (FieldAssignment' expr a) where
    showText (FieldValueAssignment ident expr _) =
        T.pack (identName ident) <> " = " <> showText expr
    showText (FieldAddressAssignment ident addr _) =
        T.pack (identName ident) <> " @ " <> showText addr
    showText (FieldPortConnection InboundPortConnection ident glb _) =
        T.pack (identName ident) <> " <- " <> T.pack (identName glb)
    showText (FieldPortConnection OutboundPortConnection ident glb _) =
        T.pack (identName ident) <> " -> " <> T.pack (identName glb)
    showText (FieldPortConnection AccessPortConnection ident glb _) =
        T.pack (identName ident) <> " <-> " <> T.pack (identName glb)

data FieldDefinition' ty a = FieldDefinition {
  fieldIdentifier      :: Ident a
  , fieldType :: ty a
  , fieldAnnotation :: a
} deriving (Show, Functor, Foldable)

instance Annotated (FieldDefinition' ty) where
  getAnnotation = fieldAnnotation
  updateAnnotation fld a = fld { fieldAnnotation = a }

data EnumVariant' ty a = EnumVariant {
  variantIdentifier :: Ident a
  , assocData       :: [ ty a ]
  , variantAnnotation :: a
} deriving (Show, Functor, Foldable)

instance Annotated (EnumVariant' ty) where
  getAnnotation = variantAnnotation
  updateAnnotation v a = v { variantAnnotation = a }

-- | Literal values:
-- - Booleans
-- - Integers
-- - Characters
data Lit' ty a = B Bool | I TInteger (Maybe (ty a)) | F TFloat (Maybe (ty a)) | C Char | Null
  deriving (Show, Functor, Foldable)


instance (ShowText (ty a)) => ShowText (Lit' ty a) where
    showText (I i Nothing) = showText i
    showText (I i (Just ts)) = showText i <> " : " <> showText ts
    showText (F f Nothing) = showText f
    showText (F f (Just ts)) = showText f <> " : " <> showText ts
    showText (B True) = "true"
    showText (B False) = "false"
    showText (C c) = T.pack [c]
    showText Null = "null"

----------------------------------------
-- Documentation comments

-- | Where a documentation comment goes: before an element, after it on the
-- same line, or at the start of a module.
data DocPlacement = DocBefore | DocAfter | DocModule
  deriving (Show, Eq, Enum, Bounded)

-- | The two forms of a documentation comment.
data DocForm = LineDoc | BlockDoc
  deriving (Show, Eq)

-- | A documentation comment as written: where it goes, its form, its text
-- without the delimiters, and where it is in the file.
data DocComment = DocComment
  { docPlacement :: DocPlacement
  , docForm :: DocForm
  , docText :: String
  , docLocation :: Location
  } deriving Show

----------------------------------------
-- Termina Programs definitions

data TerminaModule' ty expr blk pf a = Termina
  { moduleDoc :: Maybe DocComment
  , modules :: [ModuleImport' pf a]
  , frags :: [AnnASTElement' ty expr blk a] }
  deriving (Show, Functor, Foldable)

type AnnotatedProgram' ty blk expr a = [AnnASTElement' ty expr blk a]
