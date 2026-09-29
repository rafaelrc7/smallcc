module Assembly.Fixup (fixup) where

import           Assembly.Allocate (AllocatedTopLevel (..))
import           Assembly.IR       (BinaryOperator (LogicalShiftLeft, LogicalShiftRight, Mult, ShiftLeft, ShiftRight, Sub),
                                    Instruction (Binary, Cmp, Div, Idiv, Mov, MovZeroExtend, Movsx, Push),
                                    Operand (Imm, Reg), Program (..),
                                    Register (CX, R10, R11, SP),
                                    TopLevel (Function, StaticVariable),
                                    Width (Byte, Longword, Quadword),
                                    isMemoryOperand)
import           Data.Int          (Int32)

fixup :: [AllocatedTopLevel] -> Program
fixup = Program . map fixTopLevel
  where
    fixTopLevel (AllocatedTopLevel topLevel@StaticVariable {} _) = topLevel
    fixTopLevel (AllocatedTopLevel (Function name global instructions) frameSize) =
      Function name global (allocation ++ concatMap fixInstruction instructions)
      where
        rounded = roundTo 16 frameSize
        allocation =
          [Binary Quadword Sub (Imm (toInteger rounded)) (Reg SP) | rounded > 0]

fixInstruction :: Instruction -> [Instruction]
fixInstruction instruction = case instruction of
  -- Keep only the low 32 bits for a 32-bit immediate move.
  Mov Longword (Imm value) destination
    | not (fitsSigned32 value) ->
        rewrite
          [Mov Longword (Imm (toInteger (fromInteger value :: Int32))) destination]

  -- A full-width immediate cannot be moved directly into memory.
  Mov Quadword immediate@(Imm value) destination
    | not (fitsSigned32 value)
    , isMemoryOperand destination ->
        rewrite
          [ Mov Quadword immediate (Reg R10)
          , Mov Quadword (Reg R10) destination
          ]

  Mov width source destination
    | isMemoryOperand source && isMemoryOperand destination ->
        rewrite
          [ Mov width source (Reg R10)
          , Mov width (Reg R10) destination
          ]

  -- Sign extension requires a register or memory source.
  Movsx immediate@Imm {} destination ->
    rewrite
      [ Mov Longword immediate (Reg R10)
      , Movsx (Reg R10) destination
      ]

  -- Its destination must be a register.
  Movsx source destination
    | isMemoryOperand destination ->
        rewrite
          [ Movsx source (Reg R11)
          , Mov Quadword (Reg R11) destination
          ]

  -- Use R11 as intermediate when dst is memory
  MovZeroExtend src dst
    | isMemoryOperand dst ->
        rewrite
          [ Mov Longword src (Reg R11)
          , Mov Quadword (Reg R11) dst
          ]

  MovZeroExtend src dst@(Reg _) ->
    rewrite
      [ Mov Longword src dst
      ]

  -- IDiv can't operante on constants
  Idiv width immediate@Imm {} ->
    rewrite
      [ Mov width immediate (Reg R10)
      , Idiv width (Reg R10)
      ]

  -- Div can't operante on constants
  Div width immediate@Imm {} ->
    rewrite
      [ Mov width immediate (Reg R10)
      , Div width (Reg R10)
      ]

  Push immediate@(Imm value)
    | not (fitsSigned32 value) ->
        rewrite
          [ Mov Quadword immediate (Reg R10)
          , Push (Reg R10)
          ]

  -- Shift counts use an immediate byte or CL, not the
  -- width of the value being shifted.
  Binary width operator count destination
    | operator `elem` [ShiftLeft, ShiftRight, LogicalShiftLeft, LogicalShiftRight] ->
        case count of
          Imm value ->
            [Binary width operator (Imm (value `mod` 256)) destination]

          Reg CX ->
            [instruction]

          _ ->
            rewrite
              [ Mov Byte count (Reg CX)
              , Binary width operator (Reg CX) destination
              ]

  Binary Quadword operator immediate@(Imm value) destination
    | not (fitsSigned32 value) ->
        rewrite
          [ Mov Quadword immediate (Reg R10)
          , Binary Quadword operator (Reg R10) destination
          ]

  Binary width Mult source destination
    | isMemoryOperand destination ->
        rewrite
          [ Mov width destination (Reg R11)
          , Binary width Mult source (Reg R11)
          , Mov width (Reg R11) destination
          ]

  Binary width operator source destination
    | isMemoryOperand source && isMemoryOperand destination ->
        rewrite
          [ Mov width source (Reg R10)
          , Binary width operator (Reg R10) destination
          ]

  Cmp Quadword immediate@(Imm value) right
    | not (fitsSigned32 value) ->
        rewrite
          [ Mov Quadword immediate (Reg R10)
          , Cmp Quadword (Reg R10) right
          ]

  Cmp width left immediate@Imm {} ->
    rewrite
      [ Mov width immediate (Reg R11)
      , Cmp width left (Reg R11)
      ]

  Cmp width left right
    | isMemoryOperand left && isMemoryOperand right ->
        rewrite
          [ Mov width left (Reg R10)
          , Cmp width (Reg R10) right
          ]

  _ ->
    [instruction]
  where
    rewrite = concatMap fixInstruction

roundTo :: Int -> Int -> Int
roundTo 0 value = value
roundTo multiple value =
  if remainder == 0 then value else value + multiple - remainder
  where remainder = value `rem` multiple


fitsSigned32 :: Integer -> Bool
fitsSigned32 value =
  value >= toInteger (minBound :: Int32)
    && value <= toInteger (maxBound :: Int32)
