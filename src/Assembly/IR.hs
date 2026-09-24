{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Assembly.IR where

import           Data.Int        (Int32)
import           Language.C.Name (Identifier, LabelName)
import           Tacky.IR        (ValueName)

data Width = Byte | Longword | Quadword
  deriving (Show, Eq)

newtype ByteCount = ByteCount {getByteCount :: Int}
  deriving (Show, Eq, Ord, Num, Enum, Real, Integral)

newtype Alignment = Alignment {getAlignment :: Int}
  deriving (Show, Eq, Ord, Num)

newtype Program = Program [TopLevel]
  deriving (Show)

data TopLevel
  = Function Identifier Bool [Instruction]
  | StaticVariable Identifier Bool Int32 Alignment
  deriving (Show)

data Instruction
  = Mov Width Operand Operand
  | Unary Width UnaryOperator Operand
  | Binary Width BinaryOperator Operand Operand
  | Cmp Width Operand Operand
  | Idiv Width Operand
  | SignExtend Width Width
  | Jmp LabelName
  | JmpCC Conditional LabelName
  | SetCC Conditional Operand
  | Label LabelName
  | AllocateStack ByteCount
  | DeallocateStack ByteCount
  | Push Width Operand
  | Call Identifier
  | Ret
  deriving (Show)

data UnaryOperator = Neg | Not
  deriving (Show)

data BinaryOperator = Add | Sub | Mult | And | Or | Xor | ShiftLeft | ShiftRight
  deriving (Show, Eq)

data Operand
  = Imm Int32
  | Reg Register
  | Pseudo ValueName
  | Stack StackOffset
  | Data Identifier
  deriving (Show, Eq)

newtype StackOffset = StackOffset {getStackOffset :: Int}
  deriving (Show, Eq, Ord, Num)

data Conditional = E | NE | G | GE | L | LE
  deriving (Show)

data Register = AX | CX | DX | DI | SI | R8 | R9 | R10 | R11
  deriving (Show, Eq)

isMemoryOperand :: Operand -> Bool
isMemoryOperand Stack {} = True
isMemoryOperand Data {}  = True
isMemoryOperand _        = False
