module Tacky.IR where

import           Data.Map            (Map)
import           Language.C.Constant (Constant)
import           Language.C.Name     (Identifier, LabelName, TemporaryId)
import           Language.C.Type     (CType)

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
        staticVarInit     :: Constant
      }
  deriving (Show)

data Instruction
  = Return Value
  | Unary UnaryOperator Value Value
  | Binary BinaryOperator Value Value Value
  | Copy Value Value
  | Jump LabelName
  | JumpIfZero Value LabelName
  | JumpIfNotZero Value LabelName
  | Label LabelName
  | FunCall Identifier [Value] Value
  | SignExtend Value Value
  | Truncate Value Value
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

data Value = Constant Constant | Variable ValueName
  deriving (Show, Eq, Ord)

data ValueName = NamedValue Identifier | TemporaryValue TemporaryId
  deriving (Show, Eq, Ord)

type SymbolTable = Map ValueName Symbol

data Symbol = Symbol
  { symbolType       :: CType,
    symbolAttributes :: SymbolAttributes
  }
  deriving (Show, Eq)

data SymbolAttributes
  = FunctionAttributes Bool Bool
  | StaticAttributes InitialValue Bool
  | LocalAttributes
  | TemporaryAttributes
  deriving (Show, Eq)

data InitialValue = Initial Constant | Tentative | NoInitializer
  deriving (Show, Eq)

data TackyResult = TackyResult
  { tackyProgram :: Program,
    tackySymbols :: SymbolTable
  }
  deriving (Show)
