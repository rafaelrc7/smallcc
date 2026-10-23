{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE GADTs             #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-incomplete-patterns #-}

module Assembly.Generate (generate) where

import           Assembly.Error       (AssemblyErrorKind (..), assemblyError)
import           Assembly.Generator   (AssemblyGenerator, getBackendSymbol,
                                       getFloatingConstant,
                                       getFloatingStaticConstants,
                                       newAssemblyLabel)
import           Assembly.IR          (BinaryOperator (..), Conditional (..),
                                       FloatingFormat (DoubleFormat),
                                       FloatingOperand, GPRegister (..),
                                       Instruction (..), IntegerBinaryOperator,
                                       IntegerOperand,
                                       MemoryOperand (Indirect, LocalData, Pseudo, Stack),
                                       ObjectType (..), Operand (..),
                                       OperandClass (FloatingOperands),
                                       OperandFormat (..), Program (..),
                                       StackOffset (StackOffset),
                                       StaticInitializer (..), TopLevel (..),
                                       UnaryOperator (..), Width (..),
                                       XMMRegister (..),
                                       integerFormatSignedness,
                                       integerFormatWidth, objectTypeAlignment)
import           Assembly.Symbol      (ObjEntry (ObjEntry),
                                       ObjectStorage (StaticStorage),
                                       Symbol (SFunEntry, SObjEntry),
                                       SymbolVisibility (ExternalSymbol),
                                       objectTypeFromCType)
import           Control.Monad        (foldM)
import           Control.Monad.Except (throwError)
import           Data.Text            (Text)
import qualified Data.Text            as Text
import qualified Language.C.Constant  as CC
import           Language.C.Name      (Identifier, LabelName)
import           Language.C.Type      (Signedness (Signed, Unsigned))
import qualified Tacky.IR             as Tacky
import qualified Tacky.Symbol         as Tacky

generate :: Tacky.Program -> AssemblyGenerator Program
generate (Tacky.Program topLevels) = do
  generated <- mapM generateTopLevel topLevels
  constants <- generateStaticFloatingConstants
  pure (Program (constants <> generated))

generateTopLevel :: Tacky.TopLevel -> AssemblyGenerator TopLevel
generateTopLevel (Tacky.Function name _ parameters body) = do
  global <- isExternalSymbol (Tacky.NamedValue name)
  parameterMoves <- generateParameterMoves parameters
  body' <- concat <$> mapM generateInstruction body
  pure (Function name global (parameterMoves <> body'))
generateTopLevel (Tacky.StaticVariable name _ initial) = do
  global <- isExternalSymbol (Tacky.NamedValue name)
  alignment <- objectTypeAlignment <$> symbolObjectType (Tacky.NamedValue name)
  let initial' = case initial of
        Tacky.ConstantInitializer value -> StaticValue value
        Tacky.PointerInitializer value  -> StaticAddress value
        Tacky.ArrayInitializer values   -> StaticArray (map staticInitializer values)
  pure (StaticVariable name global alignment initial')
  where
    staticInitializer staticInitial = case staticInitial of
      Tacky.ConstantInitializer value -> StaticValue value
      Tacky.PointerInitializer value -> StaticAddress value
      Tacky.ArrayInitializer values -> StaticArray (map staticInitializer values)

generateTopLevel (Tacky.StaticString name value) = pure (StaticString name value)

generateStaticFloatingConstants :: AssemblyGenerator [TopLevel]
generateStaticFloatingConstants = do
  constants <- getFloatingStaticConstants
  pure
    [ StaticConstant label (objectTypeAlignment (FloatingObject DoubleFormat))
        (CC.FloatingConstant constant)
    | (label, constant) <- constants
    ]

generateParameterMoves :: [Identifier] -> AssemblyGenerator [Instruction]
generateParameterMoves parameters = do
  (_, _, _, instructions) <- foldM move (argumentRegisters, floatingArgumentRegisters, 0, []) parameters
  pure instructions
  where
    move (integerRegisters, floatingRegisters, stackIndex, instructions) parameter = do
      objectType <- symbolObjectType (Tacky.NamedValue parameter)
      case objectType of
        IntegerObject format -> case integerRegisters of
          register : remaining -> pure (remaining, floatingRegisters, stackIndex, instructions <> [Mov (IntegerFormat (integerFormatWidth format)) (Reg register) (Memory (Pseudo (Tacky.NamedValue parameter)))])
          [] -> pure ([], floatingRegisters, stackIndex + 1, instructions <> [Mov (IntegerFormat (integerFormatWidth format)) (Memory (Stack (StackOffset (16 + 8 * stackIndex)))) (Memory (Pseudo (Tacky.NamedValue parameter)))])
        FloatingObject DoubleFormat -> case floatingRegisters of
          register : remaining -> pure (integerRegisters, remaining, stackIndex, instructions <> [Mov (FloatingFormat DoubleFormat) (XMM register) (Memory (Pseudo (Tacky.NamedValue parameter)))])
          [] -> pure (integerRegisters, [], stackIndex + 1, instructions <> [Mov (FloatingFormat DoubleFormat) (Memory (Stack (StackOffset (16 + 8 * stackIndex)))) (Memory (Pseudo (Tacky.NamedValue parameter)))])
        PointerObject -> case integerRegisters of
          register : remaining -> pure (remaining, floatingRegisters, stackIndex, instructions <> [Mov (IntegerFormat Quadword) (Reg register) (Memory (Pseudo (Tacky.NamedValue parameter)))])
          [] -> pure ([], floatingRegisters, stackIndex + 1, instructions <> [Mov (IntegerFormat Quadword) (Memory (Stack (StackOffset (16 + 8 * stackIndex)))) (Memory (Pseudo (Tacky.NamedValue parameter)))])

generateInstruction :: Tacky.Instruction -> AssemblyGenerator [Instruction]
generateInstruction instruction = case instruction of
  Tacky.Return Nothing -> pure [Ret]
  Tacky.Return (Just value) -> generateReturn value
  Tacky.Unary Tacky.Not source destination -> generateNot source destination
  Tacky.Unary Tacky.Complement source destination -> integerUnary Not source destination
  Tacky.Unary Tacky.Negate source destination -> generateNegate source destination
  Tacky.Binary operator left right destination -> generateBinary operator left right destination
  Tacky.Copy source destination -> generateCopy source destination
  Tacky.Jump label -> pure [Jmp label]
  Tacky.JumpIfZero value label -> generateJumpIfZero value label
  Tacky.JumpIfNotZero value label -> generateJumpIfNotZero value label
  Tacky.Label label -> pure [Label label]
  Tacky.FunCall name arguments destination -> generateCall name arguments destination
  Tacky.SignExtend source destination -> do
    sourceWidth <- valueWidth source
    destinationWidth <- valueWidth destination
    pure . pure =<< (Movsx sourceWidth destinationWidth <$> integerValueOperand source <*> integerValueOperand destination)
  Tacky.Truncate source destination -> do
    width <- valueWidth destination
    pure . pure =<< (Mov (IntegerFormat width) <$> integerValueOperand source <*> integerValueOperand destination)
  Tacky.ZeroExtend source destination -> do
    sourceWidth <- valueWidth source
    destinationWidth <- valueWidth destination
    pure . pure =<< (MovZeroExtend sourceWidth destinationWidth <$> integerValueOperand source <*> integerValueOperand destination)
  Tacky.DoubleToInt source destination -> generateDoubleToSigned source destination
  Tacky.DoubleToUInt source destination -> generateDoubleToUnsigned source destination
  Tacky.IntToDouble source destination -> generateSignedToDouble source destination
  Tacky.UIntToDouble source destination -> generateUnsignedToDouble source destination
  Tacky.GetAddress source destination -> generateGetAddress source destination
  Tacky.Load source destination -> generateLoad source destination
  Tacky.Store source destination -> generateStore source destination
  Tacky.AddPtr pointer index scale destination -> generatePointerOffset Add pointer index scale destination
  Tacky.SubPtr pointer index scale destination -> generatePointerOffset Sub pointer index scale destination
  Tacky.PtrDiff left right scale destination -> generatePointerDifference left right scale destination

generateReturn :: Tacky.Value -> AssemblyGenerator [Instruction]
generateReturn value = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject format -> do
      operand <- integerValueOperand value
      pure [Mov (IntegerFormat (integerFormatWidth format)) operand (Reg AX), Ret]
    FloatingObject DoubleFormat -> do
      operand <- floatingValueOperand value
      pure [Mov (FloatingFormat DoubleFormat) operand (XMM XMM0), Ret]
    PointerObject -> do
      operand <- integerValueOperand value
      pure [Mov (IntegerFormat Quadword) operand (Reg AX), Ret]

generateCopy :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateCopy source destination = do
  objectType <- valueObjectType destination
  case objectType of
    IntegerObject format -> do
      sourceOperand <- integerValueOperand source
      destinationOperand <- integerValueOperand destination
      pure [Mov (IntegerFormat (integerFormatWidth format)) sourceOperand destinationOperand]
    FloatingObject DoubleFormat -> do
      sourceOperand <- floatingValueOperand source
      destinationOperand <- floatingValueOperand destination
      pure [Mov (FloatingFormat DoubleFormat) sourceOperand destinationOperand]
    PointerObject -> do
      sourceOperand <- integerValueOperand source
      destinationOperand <- integerValueOperand destination
      pure [Mov (IntegerFormat Quadword) sourceOperand destinationOperand]

generateGetAddress :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateGetAddress (Tacky.Variable name) destination = do
  destinationOperand <- integerValueOperand destination
  pure [Lea (Pseudo name) destinationOperand]
generateGetAddress _ _ = unsupported "address of a non-object"

generateLoad :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateLoad pointer destination = do
  pointerOperand <- integerValueOperand pointer
  objectType <- valueObjectType destination
  let address = Memory (Indirect R11)
      loadAddress = Mov (IntegerFormat Quadword) pointerOperand (Reg R11)
  case objectType of
    IntegerObject format -> do
      destinationOperand <- integerValueOperand destination
      pure [loadAddress, Mov (IntegerFormat (integerFormatWidth format)) address destinationOperand]
    FloatingObject DoubleFormat -> do
      destinationOperand <- floatingValueOperand destination
      pure [loadAddress, Mov (FloatingFormat DoubleFormat) address destinationOperand]
    PointerObject -> do
      destinationOperand <- integerValueOperand destination
      pure [loadAddress, Mov (IntegerFormat Quadword) address destinationOperand]

generateStore :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateStore source pointer = do
  pointerOperand <- integerValueOperand pointer
  objectType <- valueObjectType source
  let address = Memory (Indirect R11)
      loadAddress = Mov (IntegerFormat Quadword) pointerOperand (Reg R11)
  case objectType of
    IntegerObject format -> do
      sourceOperand <- integerValueOperand source
      pure [loadAddress, Mov (IntegerFormat (integerFormatWidth format)) sourceOperand address]
    FloatingObject DoubleFormat -> do
      sourceOperand <- floatingValueOperand source
      pure [loadAddress, Mov (FloatingFormat DoubleFormat) sourceOperand address]
    PointerObject -> do
      sourceOperand <- integerValueOperand source
      pure [loadAddress, Mov (IntegerFormat Quadword) sourceOperand address]

generatePointerOffset :: IntegerBinaryOperator -> Tacky.Value -> Tacky.Value -> Integer -> Tacky.Value -> AssemblyGenerator [Instruction]
generatePointerOffset operation pointer index scale destination = do
  pointerOperand <- integerValueOperand pointer
  indexOperand <- integerValueOperand index
  destinationOperand <- integerValueOperand destination
  indexWidth <- valueWidth index
  signedness <- valueSignedness index
  let extend = case (indexWidth, signedness) of
        (Quadword, _) -> [Mov (IntegerFormat Quadword) indexOperand (Reg R10)]
        (_, Signed)   -> [Movsx indexWidth Quadword indexOperand (Reg R10)]
        (_, Unsigned) -> [MovZeroExtend indexWidth Quadword indexOperand (Reg R10)]
      scaleInstruction | scale == 1 = []
                       | otherwise = [Binary (IntegerFormat Quadword) Mult (Imm scale) (Reg R10)]
  pure ([Mov (IntegerFormat Quadword) pointerOperand destinationOperand] <> extend <> scaleInstruction <> [Binary (IntegerFormat Quadword) operation (Reg R10) destinationOperand])

generatePointerDifference :: Tacky.Value -> Tacky.Value -> Integer -> Tacky.Value -> AssemblyGenerator [Instruction]
generatePointerDifference left right scale destination = do
  leftOperand <- integerValueOperand left
  rightOperand <- integerValueOperand right
  destinationOperand <- integerValueOperand destination
  let divide = if scale == 1 then [] else [Mov (IntegerFormat Quadword) (Imm scale) (Reg R10), Idiv Quadword (Reg R10)]
  pure ([Mov (IntegerFormat Quadword) leftOperand (Reg AX), Binary (IntegerFormat Quadword) Sub rightOperand (Reg AX), Cdq Quadword] <> divide <> [Mov (IntegerFormat Quadword) (Reg AX) destinationOperand])

integerUnary :: UnaryOperator -> Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
integerUnary operator source destination = do
  width <- valueWidth destination
  sourceOperand <- integerValueOperand source
  destinationOperand <- integerValueOperand destination
  pure [Mov (IntegerFormat width) sourceOperand destinationOperand, Unary width operator destinationOperand]

generateNegate :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateNegate source destination = do
  objectType <- valueObjectType source
  case objectType of
    IntegerObject _ -> integerUnary Neg source destination
    FloatingObject DoubleFormat -> do
      sourceOperand <- floatingValueOperand source
      destinationOperand <- floatingValueOperand destination
      signMask <- floatingValueOperand (Tacky.Constant (CC.FloatingConstant (CC.CDouble (-0.0))))
      pure [Mov (FloatingFormat DoubleFormat) sourceOperand destinationOperand, Binary (FloatingFormat DoubleFormat) XorFloat signMask destinationOperand]
    PointerObject -> unsupported "pointer negation"

generateNot :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateNot source destination = do
  objectType <- valueObjectType source
  case objectType of
    IntegerObject _ -> do
      sourceWidth <- valueWidth source
      destinationWidth <- valueWidth destination
      sourceOperand <- integerValueOperand source
      destinationOperand <- integerValueOperand destination
      pure [Cmp sourceWidth (Imm 0) sourceOperand, Mov (IntegerFormat destinationWidth) (Imm 0) destinationOperand, SetCC E destinationOperand]
    FloatingObject DoubleFormat -> generateFloatingComparison Tacky.EqualsTo source (Tacky.Constant (CC.FloatingConstant (CC.CDouble 0))) destination
    PointerObject -> do
      sourceOperand <- integerValueOperand source
      destinationOperand <- integerValueOperand destination
      pure [Cmp Quadword (Imm 0) sourceOperand, Mov (IntegerFormat Longword) (Imm 0) destinationOperand, SetCC E destinationOperand]

generateJumpIfZero :: Tacky.Value -> LabelName -> AssemblyGenerator [Instruction]
generateJumpIfZero value label = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject _ -> do
      width <- valueWidth value
      operand <- integerValueOperand value
      pure [Cmp width (Imm 0) operand, JmpCC E label]
    FloatingObject DoubleFormat -> do
      zero <- floatingValueOperand (Tacky.Constant (CC.FloatingConstant (CC.CDouble 0)))
      operand <- floatingValueOperand value
      nonZero <- newAssemblyLabel
      pure [FloatCmp zero operand, JmpCC P nonZero, JmpCC E label, Label nonZero]
    PointerObject -> do
      operand <- integerValueOperand value
      pure [Cmp Quadword (Imm 0) operand, JmpCC E label]

generateJumpIfNotZero :: Tacky.Value -> LabelName -> AssemblyGenerator [Instruction]
generateJumpIfNotZero value label = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject _ -> do
      width <- valueWidth value
      operand <- integerValueOperand value
      pure [Cmp width (Imm 0) operand, JmpCC NE label]
    FloatingObject DoubleFormat -> do
      zero <- floatingValueOperand (Tacky.Constant (CC.FloatingConstant (CC.CDouble 0)))
      operand <- floatingValueOperand value
      pure [FloatCmp zero operand, JmpCC NE label, JmpCC P label]
    PointerObject -> do
      operand <- integerValueOperand value
      pure [Cmp Quadword (Imm 0) operand, JmpCC NE label]

generateBinary :: Tacky.BinaryOperator -> Tacky.Value -> Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateBinary operator left right destination = do
  objectType <- valueObjectType left
  case objectType of
    IntegerObject _ -> generateIntegerBinary operator left right destination
    PointerObject -> generateIntegerBinary operator left right destination
    FloatingObject DoubleFormat -> case operator of
      Tacky.EqualsTo -> generateFloatingComparison operator left right destination
      Tacky.NotEqualsTo -> generateFloatingComparison operator left right destination
      Tacky.Less -> generateFloatingComparison operator left right destination
      Tacky.LessOrEqual -> generateFloatingComparison operator left right destination
      Tacky.Greater -> generateFloatingComparison operator left right destination
      Tacky.GreaterOrEqual -> generateFloatingComparison operator left right destination
      _ -> generateFloatingArithmetic operator left right destination

generateFloatingArithmetic :: Tacky.BinaryOperator -> Tacky.Value -> Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateFloatingArithmetic operator left right destination = do
  assemblyOperator <- floatingBinaryOperator operator
  leftOperand <- floatingValueOperand left
  rightOperand <- floatingValueOperand right
  destinationOperand <- floatingValueOperand destination
  pure [Mov (FloatingFormat DoubleFormat) leftOperand destinationOperand, Binary (FloatingFormat DoubleFormat) assemblyOperator rightOperand destinationOperand]

generateFloatingComparison :: Tacky.BinaryOperator -> Tacky.Value -> Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateFloatingComparison operator left right destination = do
  leftOperand <- floatingValueOperand left
  rightOperand <- floatingValueOperand right
  destinationWidth <- valueWidth destination
  destinationOperand <- integerValueOperand destination
  let initialise = [FloatCmp rightOperand leftOperand, Mov (IntegerFormat destinationWidth) (Imm 0) destinationOperand]
      guarded condition = [SetCC condition destinationOperand, SetCC NP (Reg R10), Binary (IntegerFormat Byte) And (Reg R10) destinationOperand]
  pure $ initialise <> case operator of
    Tacky.EqualsTo -> guarded E
    Tacky.NotEqualsTo -> [SetCC NE destinationOperand, SetCC P (Reg R10), Binary (IntegerFormat Byte) Or (Reg R10) destinationOperand]
    Tacky.Less -> guarded B
    Tacky.LessOrEqual -> guarded BE
    Tacky.Greater -> [SetCC A destinationOperand]
    Tacky.GreaterOrEqual -> [SetCC AE destinationOperand]
    _ -> []

generateIntegerBinary :: Tacky.BinaryOperator -> Tacky.Value -> Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateIntegerBinary operator left right destination = case operator of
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
    width <- valueWidth destination
    operation <- integerBinaryOperator operator
    leftOperand <- integerValueOperand left
    rightOperand <- integerValueOperand right
    destinationOperand <- integerValueOperand destination
    pure [Mov (IntegerFormat width) leftOperand destinationOperand, Binary (IntegerFormat width) operation rightOperand destinationOperand]
  where
    comparison condition = do
      leftWidth <- valueWidth left
      destinationWidth <- valueWidth destination
      leftOperand <- integerValueOperand left
      rightOperand <- integerValueOperand right
      destinationOperand <- integerValueOperand destination
      pure [Cmp leftWidth rightOperand leftOperand, Mov (IntegerFormat destinationWidth) (Imm 0) destinationOperand, SetCC condition destinationOperand]
    comparison' (signedCondition, unsignedCondition) = do
      valueObjectType left >>= \case
        PointerObject -> comparison unsignedCondition
        _ -> do
          signedness <- valueSignedness left
          comparison (if signedness == Signed then signedCondition else unsignedCondition)
    division resultRegister = do
      width <- valueWidth destination
      leftOperand <- integerValueOperand left
      rightOperand <- integerValueOperand right
      destinationOperand <- integerValueOperand destination
      signedness <- valueSignedness left
      let extension = case signedness of
            Signed   -> [Cdq width]
            Unsigned -> [Mov (IntegerFormat width) (Imm 0) (Reg DX)]
          divide = case signedness of
            Signed   -> Idiv width rightOperand
            Unsigned -> Div width rightOperand
      pure ([Mov (IntegerFormat width) leftOperand (Reg AX)] <> extension <> [divide, Mov (IntegerFormat width) (Reg resultRegister) destinationOperand])
    shift (signedOperation, unsignedOperation) = do
      width <- valueWidth destination
      leftOperand <- integerValueOperand left
      rightOperand <- integerValueOperand right
      destinationOperand <- integerValueOperand destination
      signedness <- valueSignedness left
      let operation = if signedness == Signed then signedOperation else unsignedOperation
      pure [Mov (IntegerFormat width) leftOperand destinationOperand, Binary (IntegerFormat width) operation rightOperand destinationOperand]

generateDoubleToSigned :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateDoubleToSigned source destination = do
  width <- valueWidth destination
  pure . pure =<< (Cvttsd2si width <$> floatingValueOperand source <*> integerValueOperand destination)

generateDoubleToUnsigned :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateDoubleToUnsigned source destination = do
  width <- valueWidth destination
  sourceOperand <- floatingValueOperand source
  destinationOperand <- integerValueOperand destination
  case width of
    Longword -> pure [Cvttsd2si Quadword sourceOperand (Reg R10), Mov (IntegerFormat Longword) (Reg R10) destinationOperand]
    Quadword -> do
      below <- newAssemblyLabel
      end <- newAssemblyLabel
      threshold <- floatingValueOperand (Tacky.Constant (CC.FloatingConstant (CC.CDouble 9223372036854775808.0)))
      pure [ FloatCmp threshold sourceOperand, JmpCC B below
           , Mov (FloatingFormat DoubleFormat) sourceOperand (XMM XMM14)
           , Binary (FloatingFormat DoubleFormat) Sub threshold (XMM XMM14)
           , Cvttsd2si Quadword (XMM XMM14) (Reg R10)
           , Mov (IntegerFormat Quadword) (Imm (-9223372036854775808)) (Reg R11)
           , Binary (IntegerFormat Quadword) Or (Reg R11) (Reg R10), Jmp end
           , Label below, Cvttsd2si Quadword sourceOperand (Reg R10), Label end
           , Mov (IntegerFormat Quadword) (Reg R10) destinationOperand
           ]
    Byte -> unsupported "byte-sized unsigned conversion"

generateSignedToDouble :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateSignedToDouble source destination = do
  width <- valueWidth source
  pure . pure =<< (Cvtsi2sd width <$> integerValueOperand source <*> floatingValueOperand destination)

generateUnsignedToDouble :: Tacky.Value -> Tacky.Value -> AssemblyGenerator [Instruction]
generateUnsignedToDouble source destination = do
  width <- valueWidth source
  sourceOperand <- integerValueOperand source
  destinationOperand <- floatingValueOperand destination
  case width of
    Longword -> pure [MovZeroExtend Longword Quadword sourceOperand (Reg R10), Cvtsi2sd Quadword (Reg R10) destinationOperand]
    Quadword -> pure
      [ Mov (IntegerFormat Quadword) sourceOperand (Reg R10), Mov (IntegerFormat Quadword) sourceOperand (Reg R11)
      , Binary (IntegerFormat Quadword) LogicalShiftRight (Imm 1) (Reg R10), Binary (IntegerFormat Quadword) And (Imm 1) (Reg R11)
      , Binary (IntegerFormat Quadword) Or (Reg R11) (Reg R10)
      , Cvtsi2sd Quadword (Reg R10) (XMM XMM14), Binary (FloatingFormat DoubleFormat) Add (XMM XMM14) (XMM XMM14)
      , Mov (FloatingFormat DoubleFormat) (XMM XMM14) destinationOperand
      ]
    Byte -> unsupported "byte-sized unsigned conversion"

generateCall :: Identifier -> [Tacky.Value] -> Maybe Tacky.Value -> AssemblyGenerator [Instruction]
generateCall name arguments destination = do
  (registerMoves, stackArguments) <- assignCallArguments arguments
  stackPushes <- concat <$> mapM pushArgument (reverse stackArguments)
  result <- maybe (pure []) generateCallResult destination
  let padding = if odd (length stackArguments) then 8 else 0
      stackBytes = toInteger (8 * length stackArguments + padding)
      pad = [Binary (IntegerFormat Quadword) Sub (Imm (toInteger padding)) (Reg SP) | padding > 0]
      cleanup = [Binary (IntegerFormat Quadword) Add (Imm stackBytes) (Reg SP) | stackBytes > 0]
  pure (pad <> registerMoves <> stackPushes <> [Call name] <> cleanup <> result)

assignCallArguments :: [Tacky.Value] -> AssemblyGenerator ([Instruction], [Tacky.Value])
assignCallArguments values = do
  (_, _, moves, stackValues) <- foldM assign (argumentRegisters, floatingArgumentRegisters, [], []) values
  pure (moves, stackValues)
  where
    assign (integerRegisters, floatingRegisters, moves, stackValues) value = do
      objectType <- valueObjectType value
      case objectType of
        IntegerObject format -> case integerRegisters of
          register : remaining -> do
            operand <- integerValueOperand value
            pure (remaining, floatingRegisters, moves <> [Mov (IntegerFormat (integerFormatWidth format)) operand (Reg register)], stackValues)
          [] -> pure ([], floatingRegisters, moves, stackValues <> [value])
        FloatingObject DoubleFormat -> case floatingRegisters of
          register : remaining -> do
            operand <- floatingValueOperand value
            pure (integerRegisters, remaining, moves <> [Mov (FloatingFormat DoubleFormat) operand (XMM register)], stackValues)
          [] -> pure (integerRegisters, [], moves, stackValues <> [value])
        PointerObject -> case integerRegisters of
          register : remaining -> do
            operand <- integerValueOperand value
            pure (remaining, floatingRegisters, moves <> [Mov (IntegerFormat Quadword) operand (Reg register)], stackValues)
          [] -> pure ([], floatingRegisters, moves, stackValues <> [value])

pushArgument :: Tacky.Value -> AssemblyGenerator [Instruction]
pushArgument value = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject format -> do
      operand <- integerValueOperand value
      pure [Mov (IntegerFormat (integerFormatWidth format)) operand (Reg AX), Push (Reg AX)]
    FloatingObject DoubleFormat -> pure . pure =<< (PushFloat <$> floatingValueOperand value)
    PointerObject -> do
      operand <- integerValueOperand value
      pure [Mov (IntegerFormat Quadword) operand (Reg AX), Push (Reg AX)]

generateCallResult :: Tacky.Value -> AssemblyGenerator [Instruction]
generateCallResult destination = do
  objectType <- valueObjectType destination
  case objectType of
    IntegerObject format -> do
      destinationOperand <- integerValueOperand destination
      pure [Mov (IntegerFormat (integerFormatWidth format)) (Reg AX) destinationOperand]
    FloatingObject DoubleFormat -> do
      destinationOperand <- floatingValueOperand destination
      pure [Mov (FloatingFormat DoubleFormat) (XMM XMM0) destinationOperand]
    PointerObject -> do
      destinationOperand <- integerValueOperand destination
      pure [Mov (IntegerFormat Quadword) (Reg AX) destinationOperand]

integerValueOperand :: Tacky.Value -> AssemblyGenerator IntegerOperand
integerValueOperand (Tacky.Constant (CC.IntegerConstant constant)) = pure (Imm (CC.constantInteger constant))
integerValueOperand (Tacky.Constant (CC.FloatingConstant _)) = unsupported "floating object used as an integer operand"
integerValueOperand (Tacky.Variable name) = do
  objectType <- symbolObjectType name
  case objectType of
    IntegerObject {} -> pure (Memory (Pseudo name))
    FloatingObject {} -> unsupported "floating object used as an integer operand"
    PointerObject -> pure (Memory (Pseudo name))

floatingValueOperand :: Tacky.Value -> AssemblyGenerator FloatingOperand
floatingValueOperand (Tacky.Constant (CC.FloatingConstant constant)) = Memory . LocalData <$> getFloatingConstant constant
floatingValueOperand (Tacky.Constant (CC.IntegerConstant _)) = unsupported "integer object used as a floating operand"
floatingValueOperand (Tacky.Variable name) = do
  objectType <- symbolObjectType name
  case objectType of
    FloatingObject {} -> pure (Memory (Pseudo name))
    IntegerObject {}  -> unsupported "integer object used as a floating operand"
    PointerObject     -> unsupported "pointer object used as a floating operand"

valueObjectType :: Tacky.Value -> AssemblyGenerator ObjectType
valueObjectType (Tacky.Constant constant) = maybe (unsupported "constant without an assembly object type") pure (objectTypeFromCType (CC.constantType constant))
valueObjectType (Tacky.Variable name) = symbolObjectType name

valueWidth :: Tacky.Value -> AssemblyGenerator Width
valueWidth value = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject format -> pure (integerFormatWidth format)
    FloatingObject {}    -> unsupported "integer width of floating object"
    PointerObject        -> pure Quadword

valueSignedness :: Tacky.Value -> AssemblyGenerator Signedness
valueSignedness value = do
  objectType <- valueObjectType value
  case objectType of
    IntegerObject format -> pure (integerFormatSignedness format)
    FloatingObject {}    -> unsupported "signedness of floating object"
    PointerObject        -> unsupported "signedness of pointer object"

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
    SObjEntry (StaticStorage ExternalSymbol) _ -> True
    SObjEntry _ _                              -> False
    SFunEntry visibility _                     -> visibility == ExternalSymbol

integerBinaryOperator :: Tacky.BinaryOperator -> AssemblyGenerator IntegerBinaryOperator
integerBinaryOperator Tacky.BitOr = pure Or
integerBinaryOperator Tacky.BitXOR = pure Xor
integerBinaryOperator Tacky.BitAnd = pure And
integerBinaryOperator Tacky.Add = pure Add
integerBinaryOperator Tacky.Subtract = pure Sub
integerBinaryOperator Tacky.Multiply = pure Mult
integerBinaryOperator operator = unsupported ("unexpected integer binary lowering: " <> showText operator)

floatingBinaryOperator :: Tacky.BinaryOperator -> AssemblyGenerator (BinaryOperator 'FloatingOperands)
floatingBinaryOperator Tacky.Add = pure Add
floatingBinaryOperator Tacky.Subtract = pure Sub
floatingBinaryOperator Tacky.Multiply = pure Mult
floatingBinaryOperator Tacky.Divide = pure DivFloat
floatingBinaryOperator operator = unsupported ("unexpected floating binary lowering: " <> showText operator)

unsupported :: Text -> AssemblyGenerator a
unsupported = throwError . assemblyError . UnsupportedAssemblyOperation

showText :: Show a => a -> Text
showText = Text.pack . show

argumentRegisters :: [GPRegister]
argumentRegisters = [DI, SI, DX, CX, R8, R9]

floatingArgumentRegisters :: [XMMRegister]
floatingArgumentRegisters = [XMM0, XMM1, XMM2, XMM3, XMM4, XMM5, XMM6, XMM7]
