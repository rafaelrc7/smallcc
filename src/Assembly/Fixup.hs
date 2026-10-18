{-# LANGUAGE GADTs #-}

module Assembly.Fixup (fixup) where

import           Assembly.Allocate (AllocatedTopLevel (..))
import           Assembly.IR       (BinaryOperator (LogicalShiftLeft, LogicalShiftRight, Mult, ShiftLeft, ShiftRight, Sub, XorFloat),
                                    FloatingFormat (DoubleFormat),
                                    GPRegister (CX, R10, R11, SP),
                                    Instruction (Binary, Cmp, Cvtsi2sd, Cvttsd2si, Div, FloatCmp, Idiv, Lea, Mov, MovZeroExtend, Movsx, Push, PushFloat),
                                    Operand (Imm, Reg, XMM),
                                    OperandFormat (FloatingFormat, IntegerFormat),
                                    Program (..),
                                    TopLevel (Function, StaticConstant, StaticString, StaticVariable),
                                    Width (Byte, Longword, Quadword),
                                    XMMRegister (XMM14, XMM15), isMemoryOperand)
import           Data.Int          (Int32)

fixup :: [AllocatedTopLevel] -> Program
fixup = Program . map fixTopLevel
  where
    fixTopLevel (AllocatedTopLevel topLevel@StaticVariable {} _) = topLevel
    fixTopLevel (AllocatedTopLevel topLevel@StaticConstant {} _) = topLevel
    fixTopLevel (AllocatedTopLevel topLevel@StaticString {} _) = topLevel
    fixTopLevel (AllocatedTopLevel (Function name global instructions) frameSize) =
      Function name global (allocation ++ concatMap fixInstruction instructions)
      where
        rounded = roundTo 16 frameSize
        allocation =
          [Binary (IntegerFormat Quadword) Sub (Imm (toInteger rounded)) (Reg SP) | rounded > 0]

fixInstruction :: Instruction -> [Instruction]
fixInstruction instruction = case instruction of
  Lea source destination
    | isMemoryOperand destination ->
        rewrite
          [ Lea source (Reg R10)
          , Mov (IntegerFormat Quadword) (Reg R10) destination
          ]

  -- Keep only the low 32 bits for a 32-bit immediate move.
  Mov (IntegerFormat Longword) (Imm value) destination
    | not (fitsSigned32 value) ->
        rewrite
          [Mov (IntegerFormat Longword) (Imm (toInteger (fromInteger value :: Int32))) destination]

  -- A full-width immediate cannot be moved directly into memory.
  Mov (IntegerFormat Quadword) immediate@(Imm value) destination
    | not (fitsSigned32 value)
    , isMemoryOperand destination ->
        rewrite
          [ Mov (IntegerFormat Quadword) immediate (Reg R10)
          , Mov (IntegerFormat Quadword) (Reg R10) destination
          ]

  Mov (IntegerFormat width) source destination
    | isMemoryOperand source && isMemoryOperand destination ->
        rewrite
          [ Mov (IntegerFormat width) source (Reg R10)
          , Mov (IntegerFormat width) (Reg R10) destination
          ]

  Mov (FloatingFormat DoubleFormat) source destination
    | isMemoryOperand source && isMemoryOperand destination ->
        rewrite
          [ Mov (FloatingFormat DoubleFormat) source (XMM XMM14)
          , Mov (FloatingFormat DoubleFormat) (XMM XMM14) destination
          ]

  Binary (FloatingFormat DoubleFormat) operator source destination
    | isMemoryOperand destination ->
        rewrite
          [ Mov (FloatingFormat DoubleFormat) destination (XMM XMM14)
          , Binary (FloatingFormat DoubleFormat) operator source (XMM XMM14)
          , Mov (FloatingFormat DoubleFormat) (XMM XMM14) destination
          ]

  Binary (FloatingFormat DoubleFormat) XorFloat source destination
    | isMemoryOperand source ->
        rewrite
          [ Mov (FloatingFormat DoubleFormat) source (XMM XMM15)
          , Binary (FloatingFormat DoubleFormat) XorFloat (XMM XMM15) destination
          ]

  FloatCmp source destination
    | isMemoryOperand destination ->
        rewrite
          [ Mov (FloatingFormat DoubleFormat) destination (XMM XMM14)
          , FloatCmp source (XMM XMM14)
          ]

  Cvttsd2si width source destination
    | isMemoryOperand destination ->
        rewrite
          [ Cvttsd2si width source (Reg R10)
          , Mov (IntegerFormat width) (Reg R10) destination
          ]

  Cvtsi2sd width source destination
    | immediate@Imm {} <- source ->
        rewrite
          [ Mov (IntegerFormat width) immediate (Reg R10)
          , Cvtsi2sd width (Reg R10) destination
          ]
    | isMemoryOperand destination ->
        rewrite
          [ Cvtsi2sd width source (XMM XMM14)
          , Mov (FloatingFormat DoubleFormat) (XMM XMM14) destination
          ]

  PushFloat source
    | isMemoryOperand source ->
        rewrite
          [ Mov (FloatingFormat DoubleFormat) source (XMM XMM14)
          , PushFloat (XMM XMM14)
          ]

  -- Sign extension requires a register or memory source.
  Movsx sourceWidth destinationWidth immediate@Imm {} destination ->
    rewrite
      [ Mov (IntegerFormat sourceWidth) immediate (Reg R10)
      , Movsx sourceWidth destinationWidth (Reg R10) destination
      ]

  -- Its destination must be a register.
  Movsx sourceWidth destinationWidth source destination
    | isMemoryOperand destination ->
        rewrite
          [ Movsx sourceWidth destinationWidth source (Reg R11)
          , Mov (IntegerFormat destinationWidth) (Reg R11) destination
          ]

  -- Use R11 as intermediate when dst is memory
  MovZeroExtend sourceWidth destinationWidth src dst
    | isMemoryOperand dst ->
        rewrite
          [ MovZeroExtend sourceWidth destinationWidth src (Reg R11)
          , Mov (IntegerFormat destinationWidth) (Reg R11) dst
          ]

  MovZeroExtend Longword Quadword src dst@(Reg _) ->
    rewrite
      [ Mov (IntegerFormat Longword) src dst
      ]

  -- IDiv can't operante on constants
  Idiv width immediate@Imm {} ->
    rewrite
      [ Mov (IntegerFormat width) immediate (Reg R10)
      , Idiv width (Reg R10)
      ]

  -- Div can't operante on constants
  Div width immediate@Imm {} ->
    rewrite
      [ Mov (IntegerFormat width) immediate (Reg R10)
      , Div width (Reg R10)
      ]

  Push immediate@(Imm value)
    | not (fitsSigned32 value) ->
        rewrite
          [ Mov (IntegerFormat Quadword) immediate (Reg R10)
          , Push (Reg R10)
          ]

  -- Shift counts use an immediate byte or CL, not the
  -- width of the value being shifted.
  Binary (IntegerFormat width) operator count destination
    | operator `elem` [ShiftLeft, ShiftRight, LogicalShiftLeft, LogicalShiftRight] ->
        case count of
          Imm value ->
            [Binary (IntegerFormat width) operator (Imm (value `mod` 256)) destination]

          Reg CX ->
            [instruction]

          _ ->
            rewrite
              [ Mov (IntegerFormat Byte) count (Reg CX)
              , Binary (IntegerFormat width) operator (Reg CX) destination
              ]

  Binary (IntegerFormat Quadword) operator immediate@(Imm value) destination
    | not (fitsSigned32 value) ->
        rewrite
          [ Mov (IntegerFormat Quadword) immediate (Reg R10)
          , Binary (IntegerFormat Quadword) operator (Reg R10) destination
          ]

  Binary (IntegerFormat width) Mult source destination
    | isMemoryOperand destination ->
        rewrite
          [ Mov (IntegerFormat width) destination (Reg R11)
          , Binary (IntegerFormat width) Mult source (Reg R11)
          , Mov (IntegerFormat width) (Reg R11) destination
          ]

  Binary (IntegerFormat width) operator source destination
    | isMemoryOperand source && isMemoryOperand destination ->
        rewrite
          [ Mov (IntegerFormat width) source (Reg R10)
          , Binary (IntegerFormat width) operator (Reg R10) destination
          ]

  Cmp Quadword immediate@(Imm value) right
    | not (fitsSigned32 value) ->
        rewrite
      [ Mov (IntegerFormat Quadword) immediate (Reg R10)
          , Cmp Quadword (Reg R10) right
          ]

  Cmp width left immediate@Imm {} ->
    rewrite
      [ Mov (IntegerFormat width) immediate (Reg R11)
      , Cmp width left (Reg R11)
      ]

  Cmp width left right
    | isMemoryOperand left && isMemoryOperand right ->
        rewrite
      [ Mov (IntegerFormat width) left (Reg R10)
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
