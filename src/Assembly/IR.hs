{-# LANGUAGE DataKinds                  #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE StandaloneDeriving         #-}

module Assembly.IR where

import           Data.Text           (Text)
import           Language.C.Constant (Constant)
import           Language.C.Name     (Identifier, LabelName)
import           Language.C.Type     (Signedness)
import           Tacky.Symbol        (ValueName)

data Width
  = Byte
  | Longword
  | Quadword
  deriving (Show, Eq, Ord, Enum, Bounded)

data ObjectType
  = IntegerObject IntegerFormat
  | FloatingObject FloatingFormat
  | PointerObject
  | ArrayObject ObjectType Integer
  | AggregateObject Int Alignment AggregatePassing
  deriving (Show, Eq, Ord)

data EightbyteClass = IntegerClass | SSEClass
  deriving (Show, Eq, Ord)

data AggregatePassing = InMemory | InRegisters [EightbyteClass]
  deriving (Show, Eq, Ord)

data IntegerFormat
  = Int8 Signedness
  | Int32 Signedness
  | Int64 Signedness
  deriving (Show, Eq, Ord)

data FloatingFormat
  = DoubleFormat
  deriving (Show, Eq, Ord)

data RegisterClass
  = GeneralPurpose
  | XMMRegisters
  deriving (Show, Eq, Ord)

newtype Alignment = Alignment {getAlignment :: Int}
  deriving (Show, Eq, Ord, Num)

newtype Program = Program [TopLevel]
  deriving (Show)

data TopLevel
  = Function Identifier Bool [Instruction]
  | StaticVariable Identifier Bool Alignment StaticInitializer
  | StaticConstant Identifier Alignment Constant
  | StaticString Identifier Text
  deriving (Show)

data StaticInitializer
  = StaticValue Constant
  | StaticAddress (Maybe Identifier)
  | StaticArray [StaticInitializer]
  | StaticZero Integer
  deriving (Show)

data Instruction where
  Mov :: OperandFormat operand -> Operand operand -> Operand operand -> Instruction
  -- The widths are explicit: extending a byte to an int is different from
  -- extending an int to a long, and neither can be inferred from a memory
  -- operand alone.
  Movsx :: Width -> Width -> IntegerOperand -> IntegerOperand -> Instruction
  MovZeroExtend :: Width -> Width -> IntegerOperand -> IntegerOperand -> Instruction
  Lea :: MemoryOperand -> IntegerOperand -> Instruction
  Cvttsd2si :: Width -> FloatingOperand -> IntegerOperand -> Instruction
  Cvtsi2sd :: Width -> IntegerOperand -> FloatingOperand -> Instruction
  FloatCmp :: FloatingOperand -> FloatingOperand -> Instruction
  Unary :: Width -> UnaryOperator -> IntegerOperand -> Instruction
  Binary :: OperandFormat operand -> BinaryOperator operand -> Operand operand -> Operand operand -> Instruction
  Cmp :: Width -> IntegerOperand -> IntegerOperand -> Instruction
  Idiv :: Width -> IntegerOperand -> Instruction
  Div :: Width -> IntegerOperand -> Instruction
  Cdq :: Width -> Instruction
  Jmp :: LabelName -> Instruction
  JmpCC :: Conditional -> LabelName -> Instruction
  SetCC :: Conditional -> IntegerOperand -> Instruction
  Label :: LabelName -> Instruction
  Push :: IntegerOperand -> Instruction
  PushFloat :: FloatingOperand -> Instruction
  Call :: Identifier -> Instruction
  Ret :: Instruction

deriving instance Show Instruction

data UnaryOperator
  = Neg
  | Not
  deriving (Show)

data OperandClass
  = IntegerOperands
  | FloatingOperands

data OperandFormat operand where
  IntegerFormat :: Width -> OperandFormat 'IntegerOperands
  FloatingFormat :: FloatingFormat -> OperandFormat 'FloatingOperands

deriving instance Show (OperandFormat operand)

data BinaryOperator operand where
  Add :: BinaryOperator operand
  Sub :: BinaryOperator operand
  Mult :: BinaryOperator operand
  DivFloat :: BinaryOperator 'FloatingOperands
  XorFloat :: BinaryOperator 'FloatingOperands
  And :: BinaryOperator 'IntegerOperands
  Or :: BinaryOperator 'IntegerOperands
  Xor :: BinaryOperator 'IntegerOperands
  ShiftLeft :: BinaryOperator 'IntegerOperands
  ShiftRight :: BinaryOperator 'IntegerOperands
  LogicalShiftLeft :: BinaryOperator 'IntegerOperands
  LogicalShiftRight :: BinaryOperator 'IntegerOperands

deriving instance Show (BinaryOperator operand)
deriving instance Eq (BinaryOperator operand)

data Operand operand where
  Imm :: Integer -> Operand 'IntegerOperands
  Reg :: GPRegister -> Operand 'IntegerOperands
  XMM :: XMMRegister -> Operand 'FloatingOperands
  Memory :: MemoryOperand -> Operand operand

deriving instance Show (Operand operand)
deriving instance Eq (Operand operand)

type IntegerOperand = Operand 'IntegerOperands
type FloatingOperand = Operand 'FloatingOperands
type IntegerBinaryOperator = BinaryOperator 'IntegerOperands

data MemoryOperand
  = Pseudo ValueName
  | Stack StackOffset
  | Data Identifier
  | LocalData Identifier
  | Indirect GPRegister
  | Displaced MemoryOperand Int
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
  | P
  | NP
  deriving (Show)

data GPRegister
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

data XMMRegister
  = XMM0 | XMM1 | XMM2 | XMM3 | XMM4 | XMM5 | XMM6 | XMM7
  | XMM8 | XMM9 | XMM10 | XMM11 | XMM12 | XMM13 | XMM14 | XMM15
  deriving (Show, Eq, Ord, Enum, Bounded)

isMemoryOperand :: Operand operand -> Bool
isMemoryOperand (Memory Stack {})     = True
isMemoryOperand (Memory Data {})      = True
isMemoryOperand (Memory LocalData {}) = True
isMemoryOperand (Memory Indirect {})  = True
isMemoryOperand (Memory Displaced {}) = True
isMemoryOperand _                     = False

isImmediateOperand :: IntegerOperand -> Bool
isImmediateOperand (Imm _) = True
isImmediateOperand _       = False

integerFormatWidth :: IntegerFormat -> Width
integerFormatWidth Int8 {}  = Byte
integerFormatWidth Int32 {} = Longword
integerFormatWidth Int64 {} = Quadword

integerFormatSignedness :: IntegerFormat -> Signedness
integerFormatSignedness (Int8 signedness)  = signedness
integerFormatSignedness (Int32 signedness) = signedness
integerFormatSignedness (Int64 signedness) = signedness

objectTypeSize :: ObjectType -> Int
objectTypeSize (IntegerObject format) = widthBytes (integerFormatWidth format)
objectTypeSize (FloatingObject DoubleFormat) = 8
objectTypeSize PointerObject = 8
objectTypeSize (ArrayObject element count) = objectTypeSize element * fromInteger count
objectTypeSize (AggregateObject bytes _ _) = bytes

objectTypeAlignment :: ObjectType -> Alignment
objectTypeAlignment (ArrayObject element count) = max (objectTypeAlignment element)
  (if objectTypeSize element * fromInteger count >= 16 then Alignment 16 else Alignment 1)
objectTypeAlignment (AggregateObject _ alignment _) = alignment
objectTypeAlignment objectType = Alignment (objectTypeSize objectType)

arrayAlignment :: Int -> Int
arrayAlignment size
  | size >= 16 = 16
  | otherwise = highestPowerOfTwo size
  where
    highestPowerOfTwo value = go 1 value
    go alignment value
      | value < 2 = alignment
      | otherwise = go (alignment * 2) (value `div` 2)

objectTypeRegisterClass :: ObjectType -> RegisterClass
objectTypeRegisterClass IntegerObject {}  = GeneralPurpose
objectTypeRegisterClass FloatingObject {} = XMMRegisters
objectTypeRegisterClass PointerObject     = GeneralPurpose
objectTypeRegisterClass ArrayObject {}    = error "array objects do not have a register class"
objectTypeRegisterClass AggregateObject {} = error "aggregate objects do not have a single register class"

widthBytes :: Width -> Int
widthBytes Byte     = 1
widthBytes Longword = 4
widthBytes Quadword = 8
