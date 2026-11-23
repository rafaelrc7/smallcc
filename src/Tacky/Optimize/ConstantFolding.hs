module Tacky.Optimize.ConstantFolding (foldConstants, valueType) where

import qualified Data.Map.Strict               as Map
import           Data.Maybe                    (fromMaybe)
import           Language.C.Constant           (constantType)
import           Language.C.ConstantEvaluation
import qualified Language.C.Syntax             as C
import           Language.C.Type               (CType)
import           Tacky.IR
import           Tacky.Symbol

valueType :: SymbolTable -> Value -> Maybe CType
valueType _ (Constant value)      = Just (constantType value)
valueType symbols (Variable name) = symbolType <$> Map.lookup name symbols

foldConstants :: SymbolTable -> [Instruction] -> [Instruction]
foldConstants symbols = concatMap foldInstruction
  where
    foldInstruction instruction = case instruction of
      Unary operator (Constant value) target -> replace instruction target
        (unaryConstant (unaryOperator operator) value)
      Binary operator (Constant left) (Constant right) target -> replace instruction target
        (binaryConstant (binaryOperator operator) left right)
      JumpIfZero (Constant value) label -> if constantTruth value then [] else [Jump label]
      JumpIfNotZero (Constant value) label -> if constantTruth value then [Jump label] else []
      Copy (Constant value) target -> convert instruction value target
      SignExtend (Constant value) target -> convert instruction value target
      ZeroExtend (Constant value) target -> convert instruction value target
      Truncate (Constant value) target -> convert instruction value target
      DoubleToInt (Constant value) target -> convert instruction value target
      DoubleToUInt (Constant value) target -> convert instruction value target
      IntToDouble (Constant value) target -> convert instruction value target
      UIntToDouble (Constant value) target -> convert instruction value target
      _ -> [instruction]
    replace instruction target value = [fromMaybe instruction ((\constant -> Copy (Constant constant) target) <$> value)]
    convert instruction value target = replace instruction target (valueType symbols target >>= (`convertConstant` value))

unaryOperator :: UnaryOperator -> C.UnaryOperator
unaryOperator Complement = C.Complement
unaryOperator Negate     = C.Negate
unaryOperator Not        = C.Not

binaryOperator :: BinaryOperator -> C.BinaryOperator
binaryOperator operator = case operator of
  Add -> C.Add; Subtract -> C.Subtract; Multiply -> C.Multiply
  Divide -> C.Divide; Remainder -> C.Remainder
  BitOr -> C.BitOr; BitXOR -> C.BitXOR; BitAnd -> C.BitAnd
  BitShiftLeft -> C.BitShiftLeft; BitShiftRight -> C.BitShiftRight
  EqualsTo -> C.EqualsTo; NotEqualsTo -> C.NotEqualsTo
  Less -> C.Less; LessOrEqual -> C.LessOrEqual
  Greater -> C.Greater; GreaterOrEqual -> C.GreaterOrEqual
