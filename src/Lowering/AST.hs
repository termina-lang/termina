-- | The lowered AST: the bodies of the semantic AST as sequences of basic
-- blocks, where each operation on a port is a block of its own. It holds the
-- expressions and the objects of the semantic AST.
module Lowering.AST (
  module Lowering.AST,
  module Core.AST,
  module BasicBlocks,
  Object(..),
  Expression(..),
  FieldDefinition,
  InterfaceMember,
  EnumVariant,
  Parameter,
  Modifier,
  Lit, TerminaType, ResolvedType,
  semanticTree
) where

import Core.AST
import BasicBlocks
import Semantic.AST (
  Expression(..),
  Object(..),
  FieldDefinition,
  InterfaceMember,
  EnumVariant,
  Parameter,
  Expression,
  Object,
  Modifier,
  Lit, TerminaType, ResolvedType,
  semanticTree)
import Utils.Annotations (QualifiedName)

type MatchCase = MatchCase' ResolvedType Expression Object
type DefaultCase = DefaultCase' ResolvedType Expression Object
type CondIf = CondIf' ResolvedType Expression Object
type CondElse = CondElse' ResolvedType Expression Object
type CondElseIf = CondElseIf' ResolvedType Expression Object
type Statement = Statement' ResolvedType Expression Object
type BasicBlock = BasicBlock' ResolvedType Expression Object
type Block = Block' ResolvedType Expression Object

type AnnASTElement = AnnASTElement' ResolvedType Expression Block
type FieldAssignment = FieldAssignment' Expression
type Global = Global' ResolvedType Expression

type TypeDef = TypeDef' ResolvedType Expression Block

type ClassMember = ClassMember' ResolvedType Block

type AnnotatedProgram a = [AnnASTElement' ResolvedType Expression Block a]

type ModuleImport = ModuleImport' QualifiedName
type TerminaModule = TerminaModule' ResolvedType Expression Block QualifiedName
