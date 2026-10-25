module Tacky.IR where

import           Data.Text           (Text)
import           Language.C.Constant (Constant)
import           Language.C.Layout   (TypeTable)
import           Language.C.Name     (Identifier, LabelName)
import           Tacky.Symbol        (SymbolTable, ValueName)

newtype Program = Program [TopLevel]
  deriving (Show)

data TopLevel
  = Function
      { functionName     :: Identifier,
        functionIsGlobal :: Bool,
        functionParams   :: [Identifier],
        functionBody     :: [Instruction]
      }
  | StaticVariable
      { staticVarName     :: Identifier,
        staticVarIsGlobal :: Bool,
        staticVarInit     :: Initializer
      }
  | StaticString Identifier Text
  deriving (Show)

data Initializer
  = ConstantInitializer Constant
  | PointerInitializer (Maybe Identifier)
  | ArrayInitializer [Initializer]
  | ZeroInitializer Integer
  deriving (Show)

data Instruction
  = Return (Maybe Value)
  | Unary UnaryOperator Value Value
  | Binary BinaryOperator Value Value Value
  | Copy Value Value
  | Jump LabelName
  | JumpIfZero Value LabelName
  | JumpIfNotZero Value LabelName
  | Label LabelName
  | FunCall Identifier [Value] (Maybe Value)
  | SignExtend Value Value
  | Truncate Value Value
  | ZeroExtend Value Value
  | GetAddress Value Value
  | Load Value Value
  | Store Value Value
  | CopyFromOffset ValueName Integer Value
  | CopyToOffset Value ValueName Integer
  | AddPtr Value Value Integer Value
  | SubPtr Value Value Integer Value
  | PtrDiff Value Value Integer Value
  | DoubleToInt Value Value
  | DoubleToUInt Value Value
  | IntToDouble Value Value
  | UIntToDouble Value Value
  deriving (Show)

data UnaryOperator = Complement | Negate | Not
  deriving (Show)

data BinaryOperator
  = BitOr
  | BitXOR
  | BitAnd
  | EqualsTo
  | NotEqualsTo
  | Less
  | LessOrEqual
  | Greater
  | GreaterOrEqual
  | BitShiftLeft
  | BitShiftRight
  | Add
  | Subtract
  | Multiply
  | Divide
  | Remainder
  deriving (Show, Eq, Ord)

data Value
  = Constant Constant
  | Variable ValueName
  deriving (Show, Eq, Ord)

data TackyResult = TackyResult
  { tackyProgram :: Program,
    tackySymbols :: SymbolTable,
    tackyTypes   :: TypeTable
  }
  deriving (Show)
