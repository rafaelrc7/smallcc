module Assembly.Fixup (fixup) where

import           Assembly.Allocate (AllocatedTopLevel (..))
import           Assembly.IR       (BinaryOperator (Mult, ShiftLeft, ShiftRight),
                                    ByteCount (ByteCount),
                                    Instruction (AllocateStack, Binary, Cmp, Idiv, Mov),
                                    Operand (Imm, Reg), Program (..),
                                    Register (CX, R10, R11),
                                    TopLevel (Function, StaticVariable),
                                    isMemoryOperand)

fixup :: [AllocatedTopLevel] -> Program
fixup = Program . map fixTopLevel
  where
    fixTopLevel (AllocatedTopLevel topLevel@StaticVariable {} _) = topLevel
    fixTopLevel (AllocatedTopLevel (Function name global instructions) frameSize) =
      Function name global (allocation ++ concatMap fixInstruction instructions)
      where
        rounded = roundTo (ByteCount 16) frameSize
        allocation = [AllocateStack rounded | rounded > 0]

fixInstruction :: Instruction -> [Instruction]
fixInstruction instruction = case instruction of
  Mov width source destination
    | isMemoryOperand source && isMemoryOperand destination ->
        [Mov width source (Reg R10), Mov width (Reg R10) destination]
  Idiv width immediate@Imm {} ->
    [Mov width immediate (Reg R10), Idiv width (Reg R10)]
  Binary width Mult source destination | isMemoryOperand destination ->
    [Mov width destination (Reg R11), Binary width Mult source (Reg R11), Mov width (Reg R11) destination]
  Binary width operator@ShiftLeft count destination | isMemoryOperand count ->
    [Mov width count (Reg CX), Binary width operator (Reg CX) destination]
  Binary width operator@ShiftRight count destination | isMemoryOperand count ->
    [Mov width count (Reg CX), Binary width operator (Reg CX) destination]
  Binary width operator source destination | isMemoryOperand source && isMemoryOperand destination ->
    [Mov width source (Reg R10), Binary width operator (Reg R10) destination]
  Cmp width left right | isMemoryOperand left && isMemoryOperand right ->
    [Mov width left (Reg R10), Cmp width (Reg R10) right]
  Cmp width left immediate@Imm {} ->
    [Mov width immediate (Reg R11), Cmp width left (Reg R11)]
  _ -> [instruction]

roundTo :: ByteCount -> ByteCount -> ByteCount
roundTo 0 value = value
roundTo multiple value =
  if remainder == 0 then value else value + multiple - remainder
  where remainder = value `rem` multiple
