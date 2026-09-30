{-# LANGUAGE GADTs #-}

module Assembly.Generate (generate) where

import           Assembly.IR         (BinaryOperator (..),
                                      Conditional (A, AE, B, BE, E, G, GE, L, LE, NE),
                                      GPRegister (AX, CX, DI, DX, R8, R9, SI, SP),
                                      IntegerBinaryOperator,
                                      Instruction (Binary, Call, Cdq, Cmp, Div, Idiv, Jmp, JmpCC, Label, Mov, MovZeroExtend, Movsx, Push, Ret, SetCC, Unary),
                                      IntegerOperand, Operand (Imm, Memory, Reg),
                                      OperandFormat (IntegerFormat),
                                      MemoryOperand (Pseudo, Stack),
                                      ObjectType (IntegerObject),
                                      Program (..),
                                      StackOffset (StackOffset),
                                      TopLevel (Function, StaticVariable),
                                      UnaryOperator (Neg, Not), Width (..),
                                      integerFormatSignedness, integerFormatWidth,
                                      objectTypeAlignment)
import           Assembly.Symbol     (ObjEntry (ObjEntry),
                                      Symbol (SFunEntry, SObjEntry),
                                      SymbolTable, objectTypeFromCType)
import           Data.Map            ((!?))
import qualified Language.C.Constant as CC
import           Language.C.Type     (CType (IntegerType),
                                      Signedness (Signed, Unsigned))
import qualified Tacky.IR            as Tacky
import qualified Tacky.Symbol        as Tacky

generate :: SymbolTable -> Tacky.Program -> Program
generate symbols (Tacky.Program topLevels) = Program (map generateTopLevel topLevels)
  where
    generateTopLevel (Tacky.Function name global parameters body) =
      Function name global (registerParameters ++ stackParameters ++ concatMap generateInstruction body)
      where
        (registers, stack) = splitAt 6 parameters
        registerParameters = zipWith moveRegisterParameter registers argumentRegisters

        moveRegisterParameter parameter register =
          let parameterName = Tacky.NamedValue parameter
          in Mov
            (IntegerFormat (symbolWidth parameterName))
            (Reg register)
            (Memory (Pseudo parameterName))

        stackParameters = zipWith moveStackParameter stack [0 ..]

        moveStackParameter parameter index =
          let parameterName = Tacky.NamedValue parameter
          in Mov
            (IntegerFormat (symbolWidth parameterName))
            (Memory (Stack (StackOffset (16 + 8 * index))))
            (Memory (Pseudo parameterName))

    generateTopLevel (Tacky.StaticVariable name global initial) =
      StaticVariable name global alignment initial
      where
        alignment = objectTypeAlignment (symbolObjectType (Tacky.NamedValue name))

    generateInstruction instruction = case instruction of
      Tacky.Return value ->
        [Mov (IntegerFormat (valueWidth value)) (integerOperand value) (Reg AX), Ret]
      Tacky.Unary Tacky.Not source destination ->
        [Cmp (valueWidth source) (Imm 0) (integerOperand source), Mov (IntegerFormat (valueWidth destination)) (Imm 0) (integerOperand destination), SetCC E (integerOperand destination)]
      Tacky.Unary Tacky.Complement source destination ->
        unary Not source destination
      Tacky.Unary Tacky.Negate source destination ->
        unary Neg source destination
      Tacky.Binary operator left right destination ->
        generateBinary operator left right destination
      Tacky.Copy source destination ->
        [Mov (IntegerFormat (valueWidth destination)) (integerOperand source) (integerOperand destination)]
      Tacky.Jump label ->
        [Jmp label]
      Tacky.JumpIfZero value label ->
        [Cmp (valueWidth value) (Imm 0) (integerOperand value), JmpCC E label]
      Tacky.JumpIfNotZero value label ->
        [Cmp (valueWidth value) (Imm 0) (integerOperand value), JmpCC NE label]
      Tacky.Label label ->
        [Label label]
      Tacky.FunCall name arguments destination ->
        generateCall name arguments destination
      Tacky.SignExtend src dst ->
        [Movsx (integerOperand src) (integerOperand dst)]
      Tacky.Truncate src dst ->
        let width = valueWidth dst in
        [Mov (IntegerFormat width) (integerOperand src) (integerOperand dst)]
      Tacky.ZeroExtend src dst ->
        [MovZeroExtend (integerOperand src) (integerOperand dst)]
      Tacky.DoubleToInt {} ->
        error "floating-point assembly generation is not implemented"
      Tacky.DoubleToUInt {} ->
        error "floating-point assembly generation is not implemented"
      Tacky.IntToDouble {} ->
        error "floating-point assembly generation is not implemented"
      Tacky.UIntToDouble {} ->
        error "floating-point assembly generation is not implemented"


    unary operator source destination =
      [Mov (IntegerFormat (valueWidth destination)) (integerOperand source) (integerOperand destination), Unary (valueWidth destination) operator (integerOperand destination)]

    generateBinary operator left right destination = case operator of
      Tacky.EqualsTo -> comparison E
      Tacky.NotEqualsTo -> comparison NE
      Tacky.Less -> comparison' (L, B)
      Tacky.LessOrEqual -> comparison' (LE, BE)
      Tacky.Greater -> comparison' (G, A)
      Tacky.GreaterOrEqual -> comparison' (GE, AE)
      Tacky.Divide -> division AX
      Tacky.BitShiftLeft -> shift (ShiftLeft, LogicalShiftLeft)
      Tacky.BitShiftRight -> shift (ShiftRight, LogicalShiftRight)
      Tacky.Remainder -> division DX
      _ ->
        [ Mov (IntegerFormat dstWidth) (integerOperand left) (integerOperand destination),
          Binary (IntegerFormat dstWidth) (binaryOperator operator) (integerOperand right) (integerOperand destination)]
      where
        dstWidth = valueWidth destination

        comparison :: Conditional -> [Instruction]
        comparison condition =
          [ Cmp (valueWidth left) (integerOperand right) (integerOperand left),
            Mov (IntegerFormat dstWidth) (Imm 0) (integerOperand destination),
            SetCC condition (integerOperand destination)]

        comparison' :: (Conditional, Conditional) -> [Instruction]
        comparison' (signedCond, unsignedCond) =
          case valueSignedness left of
            Signed   -> comparison signedCond
            Unsigned -> comparison unsignedCond

        division :: GPRegister -> [Instruction]
        division resultRegister =
          [ Mov (IntegerFormat dstWidth) (integerOperand left) (Reg AX) ]
            <> extensionInstruction
            <> divInstruction
            <> [Mov (IntegerFormat dstWidth) (Reg resultRegister) (integerOperand destination)]
          where
            extensionInstruction =
              case valueSignedness left of
                Signed   -> [ Cdq dstWidth ]
                Unsigned -> [ Mov (IntegerFormat dstWidth) (Imm 0) (Reg DX) ]
            divInstruction =
              case valueSignedness left of
                Signed   -> [ Idiv dstWidth (integerOperand right) ]
                Unsigned -> [ Div dstWidth (integerOperand right) ]

        shift :: (IntegerBinaryOperator, IntegerBinaryOperator) -> [Instruction]
        shift (signedOp, unsignedOp) =
          [ Mov (IntegerFormat dstWidth) (integerOperand left) (integerOperand destination)
          , Binary (IntegerFormat dstWidth) shiftOp (integerOperand right) (integerOperand destination)
          ]
          where
            shiftOp =
              case valueSignedness left of
                Signed   -> signedOp
                Unsigned -> unsignedOp


    generateCall name arguments destination =
      paddingInstruction ++ registerMoves ++ stackPushes ++ [Call name] ++ cleanupInstruction ++ [Mov (IntegerFormat (valueWidth destination)) (Reg AX) (integerOperand destination)]
      where
        (registerArguments, stackArguments') = splitAt 6 arguments
        stackArguments = reverse stackArguments'
        registerMoves = zipWith (\value register -> Mov (IntegerFormat (valueWidth value)) (integerOperand value) (Reg register)) registerArguments argumentRegisters
        stackBytes = fromIntegral $ 8 * length stackArguments
        padding = if odd (length stackArguments) then 8 else 0
        paddingInstruction = [Binary (IntegerFormat Quadword) Sub (Imm padding) (Reg SP) | padding > 0]
        stackPushes = concatMap pushArgument stackArguments
        cleanup = stackBytes + padding
        cleanupInstruction = [Binary (IntegerFormat Quadword) Add (Imm cleanup) (Reg SP) | cleanup > 0]

    pushArgument value = case integerOperand value of
      immediate@Imm {} -> [Push immediate]
      register@Reg {} -> [Push register]
      memory -> [Mov (IntegerFormat (valueWidth value)) memory (Reg AX), Push (Reg AX)]

    integerOperand :: Tacky.Value -> IntegerOperand
    integerOperand (Tacky.Constant (CC.IntegerConstant constant)) = Imm (CC.constantInteger constant)
    integerOperand (Tacky.Constant (CC.FloatingConstant _)) = error "floating-point assembly generation is not implemented"
    integerOperand (Tacky.Variable name) =
      case symbolObjectType name of
        IntegerObject {} -> Memory (Pseudo name)
        _ -> error "floating-point assembly generation is not implemented"

    valueWidth :: Tacky.Value -> Width
    valueWidth (Tacky.Constant constant) =
      case objectTypeFromCType (CC.constantType constant) of
        Just (IntegerObject format) -> integerFormatWidth format
        _ -> error "floating-point assembly generation is not implemented"
    valueWidth (Tacky.Variable name)     = symbolWidth name

    symbolWidth :: Tacky.ValueName -> Width
    symbolWidth name =
      case symbols !? name of
        Just (SObjEntry (ObjEntry (IntegerObject format) _)) ->
          integerFormatWidth format
        Just (SObjEntry (ObjEntry _ _)) ->
          error "Assembly generation: width of floating object"
        Just (SFunEntry _) ->
          error "Assembly generation: width of function"
        Nothing ->
          error "Assembly generation: missing symbol"


    valueSignedness :: Tacky.Value -> Signedness
    valueSignedness (Tacky.Constant constant) =
      case CC.constantType constant of
        IntegerType _ signedness -> signedness
        _ -> error "Assembly generation: constant is not an integer"

    valueSignedness (Tacky.Variable name) =
      symbolSignedness  name

    symbolSignedness :: Tacky.ValueName -> Signedness
    symbolSignedness name =
      case symbols !? name of
        Just (SObjEntry (ObjEntry (IntegerObject format) _)) ->
          integerFormatSignedness format
        Just (SObjEntry (ObjEntry _ _)) ->
          error "Assembly generation: signedness of floating object"
        Just (SFunEntry _) ->
          error "Assembly generation: signedness of function"
        Nothing ->
          error "Assembly generation: missing symbol"


    symbolObjectType name =
      case symbols !? name of
        Just (SObjEntry (ObjEntry objectType _)) -> objectType
        Just (SFunEntry _) -> error "Assembly generation: type of function"
        Nothing -> error "Assembly generation: missing symbol"

argumentRegisters :: [GPRegister]
argumentRegisters = [DI, SI, DX, CX, R8, R9]

binaryOperator :: Tacky.BinaryOperator -> IntegerBinaryOperator
binaryOperator Tacky.BitOr         = Or
binaryOperator Tacky.BitXOR        = Xor
binaryOperator Tacky.BitAnd        = And
binaryOperator Tacky.Add           = Add
binaryOperator Tacky.Subtract      = Sub
binaryOperator Tacky.Multiply      = Mult
binaryOperator operator = error ("comparison/division/shift operator reached direct binary lowering: " <> show operator)
