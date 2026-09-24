module Assembly.Generate (generate) where

import           Assembly.IR         (Alignment (Alignment),
                                      BinaryOperator (..),
                                      ByteCount (ByteCount),
                                      Conditional (E, G, GE, L, LE, NE),
                                      Instruction (AllocateStack, Binary, Call, Cmp, DeallocateStack, Idiv, Jmp, JmpCC, Label, Mov, Push, Ret, SetCC, SignExtend, Unary),
                                      Operand (Imm, Pseudo, Reg, Stack),
                                      Program (..),
                                      Register (AX, CX, DI, DX, R8, R9, SI),
                                      StackOffset (StackOffset),
                                      TopLevel (Function, StaticVariable),
                                      UnaryOperator (Neg, Not), Width (..))
import qualified Data.Map            as Map
import           Language.C.Constant (Constant (CInt))
import           Language.C.Type     (CType (IntType))
import qualified Tacky.IR            as Tacky

generate :: Tacky.SymbolTable -> Tacky.Program -> Program
generate symbols (Tacky.Program topLevels) = Program (map generateTopLevel topLevels)
  where
    generateTopLevel (Tacky.Function name global parameters body) =
      Function name global (registerParameters ++ stackParameters ++ concatMap generateInstruction body)
      where
        (registers, stack) = splitAt 6 parameters
        registerParameters = zipWith (\parameter register -> Mov Longword (Reg register) (Pseudo (Tacky.NamedValue parameter))) registers argumentRegisters
        stackParameters = zipWith moveStackParameter stack [0 ..]
        moveStackParameter parameter index = Mov Longword (Stack (StackOffset (16 + 8 * index))) (Pseudo (Tacky.NamedValue parameter))
    generateTopLevel (Tacky.StaticVariable name global (CInt value)) = StaticVariable name global value (Alignment 4)

    generateInstruction instruction = case instruction of
      Tacky.Return value -> [Mov (valueWidth value) (operand value) (Reg AX), Ret]
      Tacky.Unary Tacky.Not source destination ->
        [Cmp (valueWidth source) (Imm 0) (operand source), Mov (valueWidth destination) (Imm 0) (operand destination), SetCC E (operand destination)]
      Tacky.Unary Tacky.Complement source destination -> unary Not source destination
      Tacky.Unary Tacky.Negate source destination -> unary Neg source destination
      Tacky.Binary operator left right destination -> generateBinary operator left right destination
      Tacky.Copy source destination -> [Mov (valueWidth destination) (operand source) (operand destination)]
      Tacky.Jump label -> [Jmp label]
      Tacky.JumpIfZero value label -> [Cmp (valueWidth value) (Imm 0) (operand value), JmpCC E label]
      Tacky.JumpIfNotZero value label -> [Cmp (valueWidth value) (Imm 0) (operand value), JmpCC NE label]
      Tacky.Label label -> [Label label]
      Tacky.FunCall name arguments destination -> generateCall name arguments destination

    unary operator source destination =
      [Mov (valueWidth destination) (operand source) (operand destination), Unary (valueWidth destination) operator (operand destination)]

    generateBinary operator left right destination = case operator of
      Tacky.EqualsTo -> comparison E
      Tacky.NotEqualsTo -> comparison NE
      Tacky.Less -> comparison L
      Tacky.LessOrEqual -> comparison LE
      Tacky.Greater -> comparison G
      Tacky.GreaterOrEqual -> comparison GE
      Tacky.Divide -> division AX
      Tacky.Remainder -> division DX
      _ -> [Mov width (operand left) (operand destination), Binary width (binaryOperator operator) (operand right) (operand destination)]
      where
        width = valueWidth destination
        comparison condition =
          [Cmp width (operand right) (operand left), Mov width (Imm 0) (operand destination), SetCC condition (operand destination)]
        division resultRegister =
          [Mov width (operand left) (Reg AX), SignExtend width (nextWidth width), Idiv width (operand right), Mov width (Reg resultRegister) (operand destination)]

    generateCall name arguments destination =
      paddingInstruction ++ registerMoves ++ stackPushes ++ [Call name] ++ cleanupInstruction ++ [Mov (valueWidth destination) (Reg AX) (operand destination)]
      where
        (registerArguments, stackArguments') = splitAt 6 arguments
        stackArguments = reverse stackArguments'
        registerMoves = zipWith (\value register -> Mov (valueWidth value) (operand value) (Reg register)) registerArguments argumentRegisters
        stackBytes = 8 * length stackArguments
        padding = if odd (length stackArguments) then 8 else 0
        paddingInstruction = [AllocateStack (ByteCount padding) | padding > 0]
        stackPushes = concatMap pushArgument stackArguments
        cleanup = stackBytes + padding
        cleanupInstruction = [DeallocateStack (ByteCount cleanup) | cleanup > 0]

    pushArgument value = case operand value of
      immediate@Imm {} -> [Push Quadword immediate]
      register@Reg {} -> [Push Quadword register]
      memory -> [Mov (valueWidth value) memory (Reg AX), Push Quadword (Reg AX)]

    operand (Tacky.Constant (CInt value)) = Imm value
    operand (Tacky.Variable name)         = Pseudo name

    valueWidth (Tacky.Constant _) = Longword
    valueWidth (Tacky.Variable name) = maybe Longword (typeWidth . Tacky.symbolType) (Map.lookup name symbols)

argumentRegisters = [DI, SI, DX, CX, R8, R9]

argumentRegisters :: [Register]

typeWidth :: CType -> Width
typeWidth IntType = Longword
typeWidth _       = error "function values do not have an assembly width"

nextWidth :: Width -> Width
nextWidth Byte     = Longword
nextWidth Longword = Quadword
nextWidth Quadword = Quadword

binaryOperator :: Tacky.BinaryOperator -> BinaryOperator
binaryOperator Tacky.BitOr = Or
binaryOperator Tacky.BitXOR = Xor
binaryOperator Tacky.BitAnd = And
binaryOperator Tacky.BitShiftLeft = ShiftLeft
binaryOperator Tacky.BitShiftRight = ShiftRight
binaryOperator Tacky.Add = Add
binaryOperator Tacky.Subtract = Sub
binaryOperator Tacky.Multiply = Mult
binaryOperator operator = error ("comparison/division operator reached direct binary lowering: " <> show operator)
