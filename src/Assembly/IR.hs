{-# LANGUAGE GeneralizedNewtypeDeriving #-}

module Assembly.IR where

import           Language.C.Constant (Constant)
import           Language.C.Name     (Identifier, LabelName)
import           Language.C.Type     (CType (IntegerType),
                                      IntegerRank (IntRank, LongRank))
import           Tacky.Symbol        (ValueName)

data Width
  = Byte
  | Longword
  | Quadword
  deriving (Show, Eq, Ord, Enum, Bounded)

newtype Alignment = Alignment {getAlignment :: Int}
  deriving (Show, Eq, Ord, Num)

newtype Program = Program [TopLevel]
  deriving (Show)

data TopLevel
  = Function Identifier Bool [Instruction]
  | StaticVariable Identifier Bool Alignment Constant
  deriving (Show)

data Instruction
  = Mov Width Operand Operand
  | Movsx Operand Operand
  | MovZeroExtend Operand Operand
  | Unary Width UnaryOperator Operand
  | Binary Width BinaryOperator Operand Operand
  | Cmp Width Operand Operand
  | Idiv Width Operand
  | Div Width Operand
  | Cdq Width
  | Jmp LabelName
  | JmpCC Conditional LabelName
  | SetCC Conditional Operand
  | Label LabelName
  | Push Operand
  | Call Identifier
  | Ret
  deriving (Show)

data UnaryOperator
  = Neg
  | Not
  deriving (Show)

data BinaryOperator
  = Add
  | Sub
  | Mult
  | And
  | Or
  | Xor
  | ShiftLeft
  | ShiftRight
  | LogicalShiftLeft
  | LogicalShiftRight
  deriving (Show, Eq)

data Operand
  = Imm Integer
  | Reg Register
  | Pseudo ValueName
  | Stack StackOffset
  | Data Identifier
  deriving (Show, Eq)

newtype StackOffset = StackOffset {getStackOffset :: Int}
  deriving (Show, Eq, Ord, Num)

data Conditional
  = E
  | NE
  | G
  | GE
  | L
  | LE
  | A
  | AE
  | B
  | BE
  deriving (Show)

data Register
  = AX
  | CX
  | DX
  | DI
  | SI
  | R8
  | R9
  | R10
  | R11
  | SP
  deriving (Show, Eq)

isMemoryOperand :: Operand -> Bool
isMemoryOperand Stack {} = True
isMemoryOperand Data {}  = True
isMemoryOperand _        = False

isImmediateOperand :: Operand -> Bool
isImmediateOperand (Imm _) = True
isImmediateOperand _       = False

ctypeWidth :: CType -> Width
ctypeWidth (IntegerType rank _) = cIntTypeWidth rank
ctypeWidth _       = error "function values do not have an assembly width"

cIntTypeWidth :: IntegerRank -> Width
cIntTypeWidth IntRank  = Longword
cIntTypeWidth LongRank = Quadword

widthBytes :: Width -> Int
widthBytes Byte     = 1
widthBytes Longword = 4
widthBytes Quadword = 8

