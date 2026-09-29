module Assembly.Generate (generate) where

import           Assembly.IR         (Alignment (Alignment),
                                      BinaryOperator (..),
                                      Conditional (A, AE, B, BE, E, G, GE, L, LE, NE),
                                      Instruction (Binary, Call, Cdq, Cmp, Div, Idiv, Jmp, JmpCC, Label, Mov, MovZeroExtend, Movsx, Push, Ret, SetCC, Unary),
                                      Operand (Imm, Pseudo, Reg, Stack),
                                      Program (..),
                                      Register (AX, CX, DI, DX, R8, R9, SI, SP),
                                      StackOffset (StackOffset),
                                      TopLevel (Function, StaticVariable),
                                      UnaryOperator (Neg, Not), Width (..),
                                      ctypeWidth)
import           Assembly.Symbol     (ObjEntry (ObjEntry),
                                      Symbol (SFunEntry, SObjEntry),
                                      SymbolTable)
import           Data.Map            ((!?))
import qualified Language.C.Constant as CC
import           Language.C.Type     (CType (IntegerType),
                                      IntegerRank (IntRank, LongRank),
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
            (symbolWidth parameterName)
            (Reg register)
            (Pseudo parameterName)

        stackParameters = zipWith moveStackParameter stack [0 ..]

        moveStackParameter parameter index =
          let parameterName = Tacky.NamedValue parameter
          in Mov
            (symbolWidth parameterName)
            (Stack (StackOffset (16 + 8 * index)))
            (Pseudo parameterName)

    generateTopLevel (Tacky.StaticVariable name global initial) =
      StaticVariable name global alignment initial
      where
        alignment = case CC.constantType initial of
          IntegerType IntRank _  -> Alignment 4
          IntegerType LongRank _ -> Alignment 8
          _                      -> error "Unsupported static initializer type"

    generateInstruction instruction = case instruction of
      Tacky.Return value ->
        [Mov (valueWidth value) (operand value) (Reg AX), Ret]
      Tacky.Unary Tacky.Not source destination ->
        [Cmp (valueWidth source) (Imm 0) (operand source), Mov (valueWidth destination) (Imm 0) (operand destination), SetCC E (operand destination)]
      Tacky.Unary Tacky.Complement source destination ->
        unary Not source destination
      Tacky.Unary Tacky.Negate source destination ->
        unary Neg source destination
      Tacky.Binary operator left right destination ->
        generateBinary operator left right destination
      Tacky.Copy source destination ->
        [Mov (valueWidth destination) (operand source) (operand destination)]
      Tacky.Jump label ->
        [Jmp label]
      Tacky.JumpIfZero value label ->
        [Cmp (valueWidth value) (Imm 0) (operand value), JmpCC E label]
      Tacky.JumpIfNotZero value label ->
        [Cmp (valueWidth value) (Imm 0) (operand value), JmpCC NE label]
      Tacky.Label label ->
        [Label label]
      Tacky.FunCall name arguments destination ->
        generateCall name arguments destination
      Tacky.SignExtend src dst ->
        [Movsx (operand src) (operand dst)]
      Tacky.Truncate src dst ->
        let width = valueWidth dst in
        [Mov width (operand src) (operand dst)]
      Tacky.ZeroExtend src dst ->
        [MovZeroExtend (operand src) (operand dst)]


    unary operator source destination =
      [Mov (valueWidth destination) (operand source) (operand destination), Unary (valueWidth destination) operator (operand destination)]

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
        [ Mov dstWidth (operand left) (operand destination),
          Binary dstWidth (binaryOperator operator) (operand right) (operand destination)]
      where
        dstWidth = valueWidth destination

        comparison :: Conditional -> [Instruction]
        comparison condition =
          [ Cmp (valueWidth left) (operand right) (operand left),
            Mov dstWidth (Imm 0) (operand destination),
            SetCC condition (operand destination)]

        comparison' :: (Conditional, Conditional) -> [Instruction]
        comparison' (signedCond, unsignedCond) =
          case valueSignedness left of
            Signed   -> comparison signedCond
            Unsigned -> comparison unsignedCond

        division :: Register -> [Instruction]
        division resultRegister =
          [ Mov dstWidth (operand left) (Reg AX) ]
            <> extensionInstruction
            <> divInstruction
            <> [Mov dstWidth (Reg resultRegister) (operand destination)]
          where
            extensionInstruction =
              case valueSignedness left of
                Signed   -> [ Cdq dstWidth ]
                Unsigned -> [ Mov dstWidth (Imm 0) (Reg DX) ]
            divInstruction =
              case valueSignedness left of
                Signed   -> [ Idiv dstWidth (operand right) ]
                Unsigned -> [ Div dstWidth (operand right) ]

        shift :: (BinaryOperator, BinaryOperator) -> [Instruction]
        shift (signedOp, unsignedOp) =
          [ Mov dstWidth (operand left) (operand destination)
          , Binary dstWidth shiftOp (operand right) (operand destination)
          ]
          where
            shiftOp =
              case valueSignedness left of
                Signed   -> signedOp
                Unsigned -> unsignedOp


    generateCall name arguments destination =
      paddingInstruction ++ registerMoves ++ stackPushes ++ [Call name] ++ cleanupInstruction ++ [Mov (valueWidth destination) (Reg AX) (operand destination)]
      where
        (registerArguments, stackArguments') = splitAt 6 arguments
        stackArguments = reverse stackArguments'
        registerMoves = zipWith (\value register -> Mov (valueWidth value) (operand value) (Reg register)) registerArguments argumentRegisters
        stackBytes = fromIntegral $ 8 * length stackArguments
        padding = if odd (length stackArguments) then 8 else 0
        paddingInstruction = [Binary Quadword Sub (Imm padding) (Reg SP) | padding > 0]
        stackPushes = concatMap pushArgument stackArguments
        cleanup = stackBytes + padding
        cleanupInstruction = [Binary Quadword Add (Imm cleanup) (Reg SP) | cleanup > 0]

    pushArgument value = case operand value of
      immediate@Imm {} -> [Push immediate]
      register@Reg {} -> [Push register]
      memory -> [Mov (valueWidth value) memory (Reg AX), Push (Reg AX)]

    operand :: Tacky.Value -> Operand
    operand (Tacky.Constant (CC.IntegerConstant constant)) = Imm (CC.constantInteger constant)
    operand (Tacky.Constant (CC.FloatingConstant _)) = error "floating-point assembly generation is not implemented"
    operand (Tacky.Variable name)     = Pseudo name

    valueWidth :: Tacky.Value -> Width
    valueWidth (Tacky.Constant constant) = ctypeWidth (CC.constantType constant)
    valueWidth (Tacky.Variable name)     = symbolWidth name

    symbolWidth :: Tacky.ValueName -> Width
    symbolWidth name =
      case symbols !? name of
        Just (SObjEntry (ObjEntry width _ _)) ->
          width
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
        Just (SObjEntry (ObjEntry _ signedness _)) ->
          signedness
        Just (SFunEntry _) ->
          error "Assembly generation: signedness of function"
        Nothing ->
          error "Assembly generation: missing symbol"


argumentRegisters :: [Register]
argumentRegisters = [DI, SI, DX, CX, R8, R9]

binaryOperator :: Tacky.BinaryOperator -> BinaryOperator
binaryOperator Tacky.BitOr         = Or
binaryOperator Tacky.BitXOR        = Xor
binaryOperator Tacky.BitAnd        = And
binaryOperator Tacky.Add           = Add
binaryOperator Tacky.Subtract      = Sub
binaryOperator Tacky.Multiply      = Mult
binaryOperator operator = error ("comparison/division/shift operator reached direct binary lowering: " <> show operator)
