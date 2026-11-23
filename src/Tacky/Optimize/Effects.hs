module Tacky.Optimize.Effects
  ( flow, readValues, destination, partialWrite, mapReads,
    ValueKey (..), valueKey, keyValue, instructionKey ) where

import           Compiler.ControlFlow (Flow (..))
import           Data.Maybe           (maybeToList)
import           Data.Word            (Word64)
import           GHC.Float            (castWord64ToDouble)
import           Language.C.Constant
import           Language.C.Name      (Identifier, LabelName)
import           Tacky.IR
import           Tacky.Symbol         (ValueName)

data ValueKey = IntegerKey CIntegerConstant | FloatingKey Word64 | VariableKey ValueName
  deriving (Show, Eq, Ord)

valueKey :: Value -> ValueKey
valueKey (Variable name) = VariableKey name
valueKey (Constant (IntegerConstant integer)) = IntegerKey integer
valueKey (Constant (FloatingConstant floating)) = FloatingKey (floatingConstantBits floating)

keyValue :: ValueKey -> Value
keyValue (VariableKey name) = Variable name
keyValue (IntegerKey integer) = Constant (IntegerConstant integer)
keyValue (FloatingKey bits) = Constant (FloatingConstant (CDouble (castWord64ToDouble bits)))

flow :: Instruction -> Flow
flow (Return _)              = Returning
flow (Jump label)            = Unconditional label
flow (JumpIfZero _ label)    = Conditional label
flow (JumpIfNotZero _ label) = Conditional label
flow (Label label)           = NamedLabel label
flow _                       = Ordinary

readValues :: Instruction -> [Value]
readValues instruction = case instruction of
  Return value              -> maybeToList value
  Unary _ source _          -> [source]
  Binary _ left right _     -> [left, right]
  Copy source _             -> [source]
  Jump _                    -> []
  JumpIfZero value _        -> [value]
  JumpIfNotZero value _     -> [value]
  Label _                   -> []
  FunCall _ arguments _     -> arguments
  SignExtend source _       -> [source]
  Truncate source _         -> [source]
  ZeroExtend source _       -> [source]
  GetAddress _ _            -> []
  Load source _             -> [source]
  Store source pointer      -> [source, pointer]
  CopyFromOffset source _ _ -> [Variable source]
  CopyToOffset source _ _   -> [source]
  AddPtr pointer index _ _  -> [pointer, index]
  SubPtr pointer index _ _  -> [pointer, index]
  PtrDiff left right _ _    -> [left, right]
  DoubleToInt source _      -> [source]
  DoubleToUInt source _     -> [source]
  IntToDouble source _      -> [source]
  UIntToDouble source _     -> [source]

destination :: Instruction -> Maybe Value
destination instruction = case instruction of
  Return _                  -> Nothing
  Unary _ _ target          -> Just target
  Binary _ _ _ target       -> Just target
  Copy _ target             -> Just target
  Jump _                    -> Nothing
  JumpIfZero _ _            -> Nothing
  JumpIfNotZero _ _         -> Nothing
  Label _                   -> Nothing
  FunCall _ _ target        -> target
  SignExtend _ target       -> Just target
  Truncate _ target         -> Just target
  ZeroExtend _ target       -> Just target
  GetAddress _ target       -> Just target
  Load _ target             -> Just target
  Store _ _                 -> Nothing
  CopyFromOffset _ _ target -> Just target
  CopyToOffset _ target _   -> Just (Variable target)
  AddPtr _ _ _ target       -> Just target
  SubPtr _ _ _ target       -> Just target
  PtrDiff _ _ _ target      -> Just target
  DoubleToInt _ target      -> Just target
  DoubleToUInt _ target     -> Just target
  IntToDouble _ target      -> Just target
  UIntToDouble _ target     -> Just target

partialWrite :: Instruction -> Bool
partialWrite CopyToOffset {} = True
partialWrite _               = False

mapReads :: (Value -> Value) -> Instruction -> Instruction
mapReads f instruction = case instruction of
  Return value -> Return (fmap f value)
  Unary operator source target -> Unary operator (f source) target
  Binary operator left right target -> Binary operator (f left) (f right) target
  Copy source target -> Copy (f source) target
  Jump label -> Jump label
  JumpIfZero value label -> JumpIfZero (f value) label
  JumpIfNotZero value label -> JumpIfNotZero (f value) label
  Label label -> Label label
  FunCall name arguments target -> FunCall name (map f arguments) target
  SignExtend source target -> SignExtend (f source) target
  Truncate source target -> Truncate (f source) target
  ZeroExtend source target -> ZeroExtend (f source) target
  GetAddress source target -> GetAddress source target
  Load source target -> Load (f source) target
  Store source pointer -> Store (f source) (f pointer)
  CopyFromOffset source offset target -> case f (Variable source) of
    Variable name -> CopyFromOffset name offset target
    _             -> instruction
  CopyToOffset source target offset -> CopyToOffset (f source) target offset
  AddPtr pointer index scale target -> AddPtr (f pointer) (f index) scale target
  SubPtr pointer index scale target -> SubPtr (f pointer) (f index) scale target
  PtrDiff left right scale target -> PtrDiff (f left) (f right) scale target
  DoubleToInt source target -> DoubleToInt (f source) target
  DoubleToUInt source target -> DoubleToUInt (f source) target
  IntToDouble source target -> IntToDouble (f source) target
  UIntToDouble source target -> UIntToDouble (f source) target

-- Structural keys are reflexive for NaNs and distinguish signed zeros.
instructionKey :: Instruction -> (Int, [ValueKey], [ValueName], [Integer], [LabelName], [Identifier])
instructionKey instruction = case instruction of
  Return value -> key 0 (maybeToList value) [] [] [] []
  Unary op source target -> key (1 + unaryCode op) [source, target] [] [] [] []
  Binary op left right target -> key (10 + binaryCode op) [left, right, target] [] [] [] []
  Copy source target -> key 40 [source, target] [] [] [] []
  Jump label -> key 41 [] [] [] [label] []
  JumpIfZero value label -> key 42 [value] [] [] [label] []
  JumpIfNotZero value label -> key 43 [value] [] [] [label] []
  Label label -> key 44 [] [] [] [label] []
  FunCall name args target -> key 45 (args ++ maybeToList target) [] [toInteger (length args)] [] [name]
  SignExtend source target -> key 46 [source, target] [] [] [] []
  Truncate source target -> key 47 [source, target] [] [] [] []
  ZeroExtend source target -> key 48 [source, target] [] [] [] []
  GetAddress source target -> key 49 [source, target] [] [] [] []
  Load source target -> key 50 [source, target] [] [] [] []
  Store source pointer -> key 51 [source, pointer] [] [] [] []
  CopyFromOffset source offset target -> key 52 [target] [source] [offset] [] []
  CopyToOffset source target offset -> key 53 [source] [target] [offset] [] []
  AddPtr pointer index scale target -> key 54 [pointer, index, target] [] [scale] [] []
  SubPtr pointer index scale target -> key 55 [pointer, index, target] [] [scale] [] []
  PtrDiff left right scale target -> key 56 [left, right, target] [] [scale] [] []
  DoubleToInt source target -> key 57 [source, target] [] [] [] []
  DoubleToUInt source target -> key 58 [source, target] [] [] [] []
  IntToDouble source target -> key 59 [source, target] [] [] [] []
  UIntToDouble source target -> key 60 [source, target] [] [] [] []
  where
    key tag values names numbers labels identifiers = (tag, map valueKey values, names, numbers, labels, identifiers)
    unaryCode Complement = 0
    unaryCode Negate     = 1
    unaryCode Not        = 2
    binaryCode op = case op of
      BitOr -> 0; BitXOR -> 1; BitAnd -> 2; EqualsTo -> 3; NotEqualsTo -> 4
      Less -> 5; LessOrEqual -> 6; Greater -> 7; GreaterOrEqual -> 8
      BitShiftLeft -> 9; BitShiftRight -> 10; Add -> 11; Subtract -> 12
      Multiply -> 13; Divide -> 14; Remainder -> 15
