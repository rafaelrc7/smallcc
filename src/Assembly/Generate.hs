{-# LANGUAGE GADTs             #-}
{-# LANGUAGE OverloadedStrings #-}

module Assembly.Generate (generate) where

import           Assembly.Error       (AssemblyErrorKind (..), assemblyError)
import           Assembly.Generator   (AssemblyGenerator, getBackendSymbol)
import           Assembly.IR          (BinaryOperator (..),
                                       Conditional (A, AE, B, BE, E, G, GE, L, LE, NE),
                                       GPRegister (AX, CX, DI, DX, R8, R9, SI, SP),
                                       Instruction (Binary, Call, Cdq, Cmp, Div, Idiv, Jmp, JmpCC, Label, Mov, MovZeroExtend, Movsx, Push, Ret, SetCC, Unary),
                                       IntegerBinaryOperator, IntegerOperand,
                                       MemoryOperand (Pseudo, Stack),
                                       ObjectType (FloatingObject, IntegerObject),
                                       Operand (Imm, Memory, Reg),
                                       OperandFormat (IntegerFormat),
                                       Program (..), StackOffset (StackOffset),
                                       TopLevel (Function, StaticVariable),
                                       UnaryOperator (Neg, Not), Width (..),
                                       integerFormatSignedness,
                                       integerFormatWidth, objectTypeAlignment)
import           Assembly.Symbol      (ObjEntry (ObjEntry),
                                       Symbol (SFunEntry, SObjEntry),
                                       SymbolVisibility (ExternalSymbol),
                                       objectTypeFromCType)
import           Control.Monad        (zipWithM)
import           Control.Monad.Except (throwError)
import           Data.Text            (Text)
import qualified Data.Text            as Text
import qualified Language.C.Constant  as CC
import           Language.C.Name      (Identifier)
import           Language.C.Type      (Signedness (Signed, Unsigned))
import qualified Tacky.IR             as Tacky
import qualified Tacky.Symbol         as Tacky

generate :: Tacky.Program -> AssemblyGenerator Program
generate (Tacky.Program topLevels) = do
  generated <- mapM generateTopLevel topLevels
  pure (Program generated)

generateTopLevel :: Tacky.TopLevel -> AssemblyGenerator TopLevel
generateTopLevel (Tacky.Function name _ parameters body) = do
  global <- isExternalSymbol (Tacky.NamedValue name)
  body' <- concat <$> mapM generateInstruction body
  registerParameters <- zipWithM moveRegisterParameter registers argumentRegisters
  stackParameters <- zipWithM moveStackParameter stack [0 ..]
  pure (Function name global (registerParameters <> stackParameters <> body'))
  where
    (registers, stack) = splitAt 6 parameters

    moveRegisterParameter parameter register = do
      let parameterName = Tacky.NamedValue parameter
      width <- symbolWidth parameterName
      pure $ Mov (IntegerFormat width) (Reg register) (Memory (Pseudo parameterName))

    moveStackParameter parameter index = do
      let parameterName = Tacky.NamedValue parameter
      width <- symbolWidth parameterName
      pure $ Mov
        (IntegerFormat width)
        (Memory (Stack (StackOffset (16 + 8 * index))))
        (Memory (Pseudo parameterName))

generateTopLevel (Tacky.StaticVariable name _ initial) = do
  global <- isExternalSymbol (Tacky.NamedValue name)
  alignment <- objectTypeAlignment <$> symbolObjectType (Tacky.NamedValue name)
  pure (StaticVariable name global alignment initial)

generateInstruction :: Tacky.Instruction -> AssemblyGenerator [Instruction]
generateInstruction instruction = case instruction of
  Tacky.Return value -> do
    width <- valueWidth value
    operand <- integerOperand value
    pure [Mov (IntegerFormat width) operand (Reg AX), Ret]
  Tacky.Unary Tacky.Not source destination -> do
    sourceWidth <- valueWidth source
    destinationWidth <- valueWidth destination
    sourceOperand <- integerOperand source
    destinationOperand <- integerOperand destination
    pure [Cmp sourceWidth (Imm 0) sourceOperand, Mov (IntegerFormat destinationWidth) (Imm 0) destinationOperand, SetCC E destinationOperand]
  Tacky.Unary Tacky.Complement source destination -> unary Not source destination
  Tacky.Unary Tacky.Negate source destination -> unary Neg source destination
  Tacky.Binary operator left right destination -> generateBinary operator left right destination
  Tacky.Copy source destination -> generateCopy source destination
  Tacky.Jump label -> pure [Jmp label]
  Tacky.JumpIfZero value label -> do
    width <- valueWidth value
    operand <- integerOperand value
    pure [Cmp width (Imm 0) operand, JmpCC E label]
  Tacky.JumpIfNotZero value label -> do
    width <- valueWidth value
    operand <- integerOperand value
    pure [Cmp width (Imm 0) operand, JmpCC NE label]
  Tacky.Label label -> pure [Label label]
  Tacky.FunCall name arguments destination -> generateCall name arguments destination
  Tacky.SignExtend src dst -> do
    source <- integerOperand src
    destination <- integerOperand dst
    pure [Movsx source destination]
  Tacky.Truncate src dst -> do
    width <- valueWidth dst
    source <- integerOperand src
    destination <- integerOperand dst
    pure [Mov (IntegerFormat width) source destination]
  Tacky.ZeroExtend src dst -> do
    source <- integerOperand src
    destination <- integerOperand dst
    pure [MovZeroExtend source destination]
  Tacky.DoubleToInt {} -> unsupported "double-to-integer conversion"
  Tacky.DoubleToUInt {} -> unsupported "double-to-unsigned conversion"
  Tacky.IntToDouble {} -> unsupported "integer-to-double conversion"
  Tacky.UIntToDouble {} -> unsupported "unsigned-to-double conversion"

generateCopy :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateCopy source destination = do
  width <- valueWidth destination
  sourceOperand <- integerOperand source
  destinationOperand <- integerOperand destination
  pure [Mov (IntegerFormat width) sourceOperand destinationOperand]

unary :: UnaryOperator -> Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
unary operator source destination = do
  width <- valueWidth destination
  sourceOperand <- integerOperand source
  destinationOperand <- integerOperand destination
  pure [Mov (IntegerFormat width) sourceOperand destinationOperand, Unary width operator destinationOperand]

generateBinary :: Tacky.BinaryOperator -> Tacky.Value -> Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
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
  _ -> do
    destinationWidth <- valueWidth destination
    operation <- binaryOperator operator
    leftOperand <- integerOperand left
    rightOperand <- integerOperand right
    destinationOperand <- integerOperand destination
    pure
      [ Mov (IntegerFormat destinationWidth) leftOperand destinationOperand
      , Binary (IntegerFormat destinationWidth) operation rightOperand destinationOperand
      ]
  where
    comparison condition = do
      leftWidth <- valueWidth left
      destinationWidth <- valueWidth destination
      leftOperand <- integerOperand left
      rightOperand <- integerOperand right
      destinationOperand <- integerOperand destination
      pure
        [ Cmp leftWidth rightOperand leftOperand
        , Mov (IntegerFormat destinationWidth) (Imm 0) destinationOperand
        , SetCC condition destinationOperand
        ]

    comparison' (signedCondition, unsignedCondition) = do
      signedness <- valueSignedness left
      comparison $ case signedness of
        Signed   -> signedCondition
        Unsigned -> unsignedCondition

    division resultRegister = do
      destinationWidth <- valueWidth destination
      leftOperand <- integerOperand left
      rightOperand <- integerOperand right
      destinationOperand <- integerOperand destination
      signedness <- valueSignedness left
      let extensionInstruction = case signedness of
            Signed   -> [Cdq destinationWidth]
            Unsigned -> [Mov (IntegerFormat destinationWidth) (Imm 0) (Reg DX)]
          divisionInstruction = case signedness of
            Signed   -> Idiv destinationWidth rightOperand
            Unsigned -> Div destinationWidth rightOperand
      pure $
        [Mov (IntegerFormat destinationWidth) leftOperand (Reg AX)]
          <> extensionInstruction
          <> [divisionInstruction, Mov (IntegerFormat destinationWidth) (Reg resultRegister) destinationOperand]

    shift (signedOperation, unsignedOperation) = do
      destinationWidth <- valueWidth destination
      leftOperand <- integerOperand left
      rightOperand <- integerOperand right
      destinationOperand <- integerOperand destination
      signedness <- valueSignedness left
      let operation = case signedness of
            Signed   -> signedOperation
            Unsigned -> unsignedOperation
      pure
        [ Mov (IntegerFormat destinationWidth) leftOperand destinationOperand
        , Binary (IntegerFormat destinationWidth) operation rightOperand destinationOperand
        ]

generateCall :: Identifier -> [Tacky.Value] -> Tacky.Value -> AssemblyGenerator [Instruction]
generateCall name arguments destination = do
  registerMoves <- zipWithM moveRegisterArgument registerArguments argumentRegisters
  stackPushes <- concat <$> mapM pushArgument stackArguments
  destinationWidth <- valueWidth destination
  destinationOperand <- integerOperand destination
  pure (paddingInstruction <> registerMoves <> stackPushes <> [Call name] <> cleanupInstruction <> [Mov (IntegerFormat destinationWidth) (Reg AX) destinationOperand])
  where
    (registerArguments, stackArguments') = splitAt 6 arguments
    stackArguments = reverse stackArguments'
    stackBytes = toInteger (8 * length stackArguments)
    padding = if odd (length stackArguments) then 8 else 0
    paddingInstruction = [Binary (IntegerFormat Quadword) Sub (Imm padding) (Reg SP) | padding > 0]
    cleanup = stackBytes + padding
    cleanupInstruction = [Binary (IntegerFormat Quadword) Add (Imm cleanup) (Reg SP) | cleanup > 0]

    moveRegisterArgument value register = do
      width <- valueWidth value
      operand <- integerOperand value
      pure (Mov (IntegerFormat width) operand (Reg register))

pushArgument :: Tacky.Value -> AssemblyGenerator [Instruction]
pushArgument value = do
  operand <- integerOperand value
  case operand of
    immediate@Imm {} -> pure [Push immediate]
    register@Reg {} -> pure [Push register]
    memory -> do
      width <- valueWidth value
      pure [Mov (IntegerFormat width) memory (Reg AX), Push (Reg AX)]

integerOperand :: Tacky.Value -> AssemblyGenerator IntegerOperand
integerOperand (Tacky.Constant (CC.IntegerConstant constant)) = pure (Imm (CC.constantInteger constant))
integerOperand (Tacky.Constant (CC.FloatingConstant _)) = unsupported "floating constant used as an integer operand"
integerOperand (Tacky.Variable name) = do
  objectType <- symbolObjectType name
  case objectType of
    IntegerObject {} -> pure (Memory (Pseudo name))
    FloatingObject {} -> unsupported "floating object used as an integer operand"

valueObjectType :: Tacky.Value -> AssemblyGenerator ObjectType
valueObjectType (Tacky.Constant constant) =
  case objectTypeFromCType (CC.constantType constant) of
    Just objectType -> pure objectType
    Nothing         -> unsupported "constant without an assembly object type"
valueObjectType (Tacky.Variable name) = symbolObjectType name

valueWidth :: Tacky.Value -> AssemblyGenerator Width
valueWidth value = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject format -> pure (integerFormatWidth format)
    FloatingObject {}    -> unsupported "integer width of floating object"

valueSignedness :: Tacky.Value -> AssemblyGenerator Signedness
valueSignedness value = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject format -> pure (integerFormatSignedness format)
    FloatingObject {}    -> unsupported "signedness of floating object"

symbolObjectType :: Tacky.ValueName -> AssemblyGenerator ObjectType
symbolObjectType name = do
  symbol <- getBackendSymbol name
  case symbol of
    SObjEntry _ (ObjEntry objectType) -> pure objectType
    SFunEntry _ _ -> throwError (assemblyError (FunctionUsedAsObject name))

isExternalSymbol :: Tacky.ValueName -> AssemblyGenerator Bool
isExternalSymbol name = do
  symbol <- getBackendSymbol name
  pure $ case symbol of
    SObjEntry visibility _ -> visibility == ExternalSymbol
    SFunEntry visibility _ -> visibility == ExternalSymbol

symbolWidth :: Tacky.ValueName -> AssemblyGenerator Width
symbolWidth name = do
  objectType <- symbolObjectType name
  case objectType of
    IntegerObject format -> pure (integerFormatWidth format)
    FloatingObject {}    -> unsupported "integer width of floating object"

binaryOperator :: Tacky.BinaryOperator -> AssemblyGenerator IntegerBinaryOperator
binaryOperator Tacky.BitOr = pure Or
binaryOperator Tacky.BitXOR = pure Xor
binaryOperator Tacky.BitAnd = pure And
binaryOperator Tacky.Add = pure Add
binaryOperator Tacky.Subtract = pure Sub
binaryOperator Tacky.Multiply = pure Mult
binaryOperator operator = unsupported ("unexpected direct binary lowering: " <> showText operator)

unsupported :: Text -> AssemblyGenerator a
unsupported = throwError . assemblyError . UnsupportedAssemblyOperation

showText :: Show a => a -> Text
showText = Text.pack . show

argumentRegisters :: [GPRegister]
argumentRegisters = [DI, SI, DX, CX, R8, R9]
