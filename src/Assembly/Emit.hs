{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE GADTs             #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

module Assembly.Emit (emit) where

import           Assembly.IR                 (Alignment (Alignment, getAlignment),
                                              BinaryOperator (..),
                                              Conditional (..), FloatingOperand,
                                              GPRegister (..), Instruction (..),
                                              IntegerBinaryOperator,
                                              IntegerOperand,
                                              MemoryOperand (..),
                                              Operand (Imm, Memory, Reg, XMM),
                                              OperandClass (FloatingOperands),
                                              OperandFormat (FloatingFormat, IntegerFormat),
                                              Program (..),
                                              StackOffset (getStackOffset),
                                              StaticInitializer (..),
                                              TopLevel (..), UnaryOperator (..),
                                              Width (..), XMMRegister (..))
import           Control.Monad               (when)
import           Control.Monad.Reader        (ReaderT, ask, local, runReaderT)
import           Control.Monad.Writer.Strict (Writer, execWriter, tell)
import           Data.Maybe                  (mapMaybe)
import           Data.Set                    (Set)
import qualified Data.Set                    as S
import           Data.Text                   (Text)
import qualified Data.Text                   as Text
import           Language.C.Constant         (CIntegerConstant (CInt, CLong, CUInt, CULong),
                                              Constant (FloatingConstant, IntegerConstant))
import qualified Language.C.Constant         as CC
import           Language.C.Name             (Identifier, identifierText,
                                              labelText)

type Emitter = ReaderT (Set Identifier) (Writer Text)

emit :: Program -> Text
emit program = execWriter (runReaderT (emitProgram program) S.empty)

emitProgram :: Program -> Emitter ()
emitProgram (Program topLevels) = local (const functions) $ do
  mapM_ (\topLevel -> emitTopLevel topLevel >> tell "\n\n") topLevels
  tell ".section .note.GNU-stack,\"\",@progbits\n\n"
  where
    functions = S.fromList (mapMaybe (\case Function name _ _ -> Just name; _ -> Nothing) topLevels)

emitTopLevel :: TopLevel -> Emitter ()
emitTopLevel (Function name global instructions) = do
  when global (tell (".globl " <> identifierText name <> "\n"))
  tell (".text\n" <> identifierText name <> ":\npushq %rbp\nmovq %rsp, %rbp\n")
  mapM_ (\instruction -> emitInstruction instruction >> tell "\n") instructions
emitTopLevel (StaticVariable name global alignment constant) = do
  when global (tell (".globl " <> identifierText name <> "\n"))
  tell (sectionDirective <> alignmentDirective <> name' <> initDirective)
  where
    alignmentDirective = ".balign " <> number (getAlignment alignment) <> "\n"
    name' = identifierText name <> ": "
    (sectionDirective, initDirective) = case constant of
      StaticAddress Nothing -> (".bss\n", ".zero 8\n")
      StaticAddress (Just target) -> (".data\n", ".quad " <> identifierText target <> "\n")
      StaticValue value -> case value of
        IntegerConstant (CInt 0)   -> (".bss\n", ".zero 4\n")
        IntegerConstant (CC.CChar 0) -> (".bss\n", ".zero 1\n")
        IntegerConstant (CC.CUChar 0) -> (".bss\n", ".zero 1\n")
        IntegerConstant (CUInt 0)  -> (".bss\n", ".zero 4\n")
        IntegerConstant (CLong 0)  -> (".bss\n", ".zero 8\n")
        IntegerConstant (CULong 0) -> (".bss\n", ".zero 8\n")
        IntegerConstant (CInt v)   -> (".data\n", ".long " <> number v <> "\n")
        IntegerConstant (CC.CChar v) -> (".data\n", ".byte " <> number v <> "\n")
        IntegerConstant (CC.CUChar v) -> (".data\n", ".byte " <> number v <> "\n")
        IntegerConstant (CUInt v)  -> (".data\n", ".long " <> number v <> "\n")
        IntegerConstant (CLong v)  -> (".data\n", ".quad " <> number v <> "\n")
        IntegerConstant (CULong v) -> (".data\n", ".quad " <> number v <> "\n")
        FloatingConstant floating ->
          let bits = CC.floatingConstantBits floating
          in if bits == 0
            then (".bss\n", ".zero 8\n")
            else (".data\n", ".quad " <> number bits <> "\n")
      StaticArray values -> case traverse zeroInitializerSize values of
        Just sizes -> (".bss\n", ".zero " <> number (sum sizes) <> "\n")
        Nothing -> (".data\n", Text.concat (map emitStaticInitializer values))
      StaticZero bytes -> (".bss\n", ".zero " <> number bytes <> "\n")
emitTopLevel (StaticConstant label alignment (CC.FloatingConstant constant)) =
  tell (".section .rodata\n" <> alignmentDirective <> ".L" <> identifierText label <> ":\n.quad " <> number (CC.floatingConstantBits constant) <> "\n")
  where
    alignmentDirective = ".balign " <> number (getAlignment alignment) <> "\n"
emitTopLevel (StaticConstant _label (Alignment _alignment) (CC.IntegerConstant _value)) =
  error "floating-point static constant emission is not implemented"
emitTopLevel (StaticString name value) =
  tell (".section .rodata\n" <> identifierText name <> ":\n.byte " <> Text.intercalate ", " (map (number . fromEnum) (Text.unpack value <> "\0")) <> "\n")

emitStaticInitializer :: StaticInitializer -> Text
emitStaticInitializer initializer = case initializer of
  StaticZero bytes -> ".zero " <> number bytes <> "\n"
  StaticAddress Nothing -> ".zero 8\n"
  StaticAddress (Just target) -> ".quad " <> identifierText target <> "\n"
  StaticArray values -> Text.concat (map emitStaticInitializer values)
  StaticValue value -> case value of
    IntegerConstant (CInt v) -> ".long " <> number v <> "\n"
    IntegerConstant (CC.CChar v) -> ".byte " <> number v <> "\n"
    IntegerConstant (CC.CUChar v) -> ".byte " <> number v <> "\n"
    IntegerConstant (CUInt v) -> ".long " <> number v <> "\n"
    IntegerConstant (CLong v) -> ".quad " <> number v <> "\n"
    IntegerConstant (CULong v) -> ".quad " <> number v <> "\n"
    FloatingConstant floating -> ".quad " <> number (CC.floatingConstantBits floating) <> "\n"
-- Preserve negative zero: floating initializers are zero only when their bits are.
zeroInitializerSize :: StaticInitializer -> Maybe Integer
zeroInitializerSize initializer = case initializer of
  StaticZero bytes -> Just bytes
  StaticAddress Nothing -> Just 8
  StaticAddress (Just _) -> Nothing
  StaticArray values -> sum <$> traverse zeroInitializerSize values
  StaticValue (FloatingConstant value)
    | CC.floatingConstantBits value == 0 -> Just 8
    | otherwise -> Nothing
  StaticValue (IntegerConstant value)
    | CC.constantInteger value /= 0 -> Nothing
    | otherwise -> Just (case value of
        CC.CChar _ -> 1; CC.CUChar _ -> 1
        CInt _ -> 4; CUInt _ -> 4
        CLong _ -> 8; CULong _ -> 8)

emitInstruction :: Instruction -> Emitter ()
emitInstruction instruction = case instruction of
  Mov (IntegerFormat width) source destination ->
    operation "mov" width [source, destination]
  Mov (FloatingFormat _) source destination ->
    operationFloat "movsd" source destination
  Movsx sourceWidth destinationWidth src dst ->
    tell (signExtendMnemonic sourceWidth destinationWidth <> " ")
      >> emitIntegerOperand sourceWidth src >> tell ", " >> emitIntegerOperand destinationWidth dst
  Lea source destination ->
    tell "leaq " >> emitMemoryOperand source >> tell ", " >> emitIntegerOperand Quadword destination
  Unary width operator operand ->
    tell (unaryMnemonic operator <> suffix width <> " ") >> emitIntegerOperand width operand
  Binary (IntegerFormat width) operator left right
    | operator `elem` [ShiftLeft, ShiftRight, LogicalShiftLeft, LogicalShiftRight], Reg register <- left ->
        tell (binaryMnemonic operator <> suffix width <> " " <> registerName Byte register <> ", ") >> emitIntegerOperand width right
    | otherwise ->
    tell (binaryMnemonic operator <> suffix width <> " ") >> emitIntegerOperand width left >> tell ", " >> emitIntegerOperand width right
  Binary (FloatingFormat _) operator source destination ->
    operationFloat (floatingBinaryMnemonic operator) source destination
  Cvttsd2si width source destination ->
    tell ("cvttsd2si" <> suffix width <> " ") >> emitFloatingOperand source >> tell ", " >> emitIntegerOperand width destination
  Cvtsi2sd width source destination ->
    tell ("cvtsi2sd" <> suffix width <> " ") >> emitIntegerOperand width source >> tell ", " >> emitFloatingOperand destination
  FloatCmp source destination ->
    operationFloat "ucomisd" source destination
  Cmp width left right ->
    operation "cmp" width [left, right]
  Idiv width operand ->
    tell ("idiv" <> suffix width <> " ") >> emitIntegerOperand width operand
  Div width operand ->
    tell ("div" <> suffix width <> " ") >> emitIntegerOperand width operand
  Cdq Byte ->
    tell "cbw"
  Cdq Longword ->
    tell "cdq"
  Cdq Quadword ->
    tell "cqo"
  Jmp label ->
    tell ("jmp .L" <> labelText label)
  JmpCC condition label ->
    tell ("j" <> conditionName condition <> " .L" <> labelText label)
  SetCC condition (Reg register) ->
    tell ("set" <> conditionName condition <> " " <> registerName Byte register)
  SetCC condition operand ->
    tell ("set" <> conditionName condition <> " ") >> emitIntegerOperand Byte operand
  Label label ->
    tell (".L" <> labelText label <> ":")
  Push operand ->
    tell ("pushq" <> " ") >> emitIntegerOperand Quadword operand
  PushFloat operand -> do
    tell "subq $8, %rsp\n"
    tell "movsd "
    emitFloatingOperand operand
    tell ", (%rsp)"
  Call name ->
    do
    functions <- ask
    tell ("call " <> identifierText name <> if S.member name functions then "" else "@PLT")
  Ret ->
    tell "movq %rbp, %rsp\npopq %rbp\nret"
  MovZeroExtend sourceWidth destinationWidth src dst ->
    tell (zeroExtendMnemonic sourceWidth destinationWidth <> " ")
      >> emitIntegerOperand sourceWidth src >> tell ", " >> emitIntegerOperand destinationWidth dst

operation :: Text -> Width -> [IntegerOperand] -> Emitter ()
operation mnemonic width [left, right] = tell (mnemonic <> suffix width <> " ") >> emitIntegerOperand width left >> tell ", " >> emitIntegerOperand width right
operation _ _ _ = error "Invalid call to operation"

signExtendMnemonic :: Width -> Width -> Text
signExtendMnemonic Byte Longword     = "movsbl"
signExtendMnemonic Byte Quadword     = "movsbq"
signExtendMnemonic Longword Quadword = "movslq"
signExtendMnemonic source destination = error ("invalid sign extension: " <> show source <> " to " <> show destination)

zeroExtendMnemonic :: Width -> Width -> Text
zeroExtendMnemonic Byte Longword     = "movzbl"
zeroExtendMnemonic Byte Quadword     = "movzbq"
zeroExtendMnemonic Longword Quadword = "movl"
zeroExtendMnemonic source destination = error ("invalid zero extension: " <> show source <> " to " <> show destination)

operationFloat :: Text -> FloatingOperand -> FloatingOperand -> Emitter ()
operationFloat mnemonic left right = do
  tell (mnemonic <> " ")
  emitFloatingOperand left
  tell ", "
  emitFloatingOperand right

emitIntegerOperand :: Width -> IntegerOperand -> Emitter ()
emitIntegerOperand width operand = case operand of
  Reg register  -> tell (registerName width register)
  Imm value     -> tell ("$" <> number value)
  Memory memory -> emitMemoryOperand memory

emitFloatingOperand :: FloatingOperand -> Emitter ()
emitFloatingOperand operand = case operand of
  XMM register  -> tell (xmmName register)
  Memory memory -> emitMemoryOperand memory

emitMemoryOperand :: MemoryOperand -> Emitter ()
emitMemoryOperand = emitAt 0
  where
    emitAt displacement memory = case memory of
      Displaced base offset -> emitAt (displacement + offset) base
      Stack offset -> tell (number (getStackOffset offset + displacement) <> "(%rbp)")
      Data name -> tell (identifierText name <> addend displacement <> "(%rip)")
      LocalData name -> tell (".L" <> identifierText name <> addend displacement <> "(%rip)")
      Indirect register -> tell ((if displacement == 0 then "" else number displacement) <> "(" <> registerName Quadword register <> ")")
      Pseudo _ -> error "pseudo register reached assembly emission"
    addend 0 = ""
    addend value | value > 0 = "+" <> number value
                 | otherwise = number value

suffix :: Width -> Text
suffix Byte     = "b"
suffix Longword = "l"
suffix Quadword = "q"

registerName :: Width -> GPRegister -> Text
registerName width register = case (width, register) of
  (Byte, AX)      -> "%al"
  (Byte, CX)      -> "%cl"
  (Byte, DX)      -> "%dl"
  (Byte, DI)      -> "%dil"
  (Byte, SI)      -> "%sil"
  (Byte, R8)      -> "%r8b"
  (Byte, R9)      -> "%r9b"
  (Byte, R10)     -> "%r10b"
  (Byte, R11)     -> "%r11b"
  (Byte, SP)      -> "%spl"
  (Longword, AX)  -> "%eax"
  (Longword, CX)  -> "%ecx"
  (Longword, DX)  -> "%edx"
  (Longword, DI)  -> "%edi"
  (Longword, SI)  -> "%esi"
  (Longword, R8)  -> "%r8d"
  (Longword, R9)  -> "%r9d"
  (Longword, R10) -> "%r10d"
  (Longword, R11) -> "%r11d"
  (Longword, SP)  -> "%esp"
  (Quadword, AX)  -> "%rax"
  (Quadword, CX)  -> "%rcx"
  (Quadword, DX)  -> "%rdx"
  (Quadword, DI)  -> "%rdi"
  (Quadword, SI)  -> "%rsi"
  (Quadword, R8)  -> "%r8"
  (Quadword, R9)  -> "%r9"
  (Quadword, R10) -> "%r10"
  (Quadword, R11) -> "%r11"
  (Quadword, SP)  -> "%rsp"

unaryMnemonic :: UnaryOperator -> Text
unaryMnemonic Neg = "neg"
unaryMnemonic Not = "not"
binaryMnemonic :: IntegerBinaryOperator -> Text
binaryMnemonic Add               = "add"
binaryMnemonic Sub               = "sub"
binaryMnemonic Mult              = "imul"
binaryMnemonic And               = "and"
binaryMnemonic Or                = "or"
binaryMnemonic Xor               = "xor"
binaryMnemonic ShiftLeft         = "sal"
binaryMnemonic ShiftRight        = "sar"
binaryMnemonic LogicalShiftLeft  = "shl"
binaryMnemonic LogicalShiftRight = "shr"

floatingBinaryMnemonic :: BinaryOperator 'FloatingOperands -> Text
floatingBinaryMnemonic Add      = "addsd"
floatingBinaryMnemonic Sub      = "subsd"
floatingBinaryMnemonic Mult     = "mulsd"
floatingBinaryMnemonic DivFloat = "divsd"
floatingBinaryMnemonic XorFloat = "xorpd"

conditionName :: Conditional -> Text
conditionName E  = "e"
conditionName NE = "ne"
conditionName G  = "g"
conditionName GE = "ge"
conditionName L  = "l"
conditionName LE = "le"
conditionName A  = "a"
conditionName AE = "ae"
conditionName B  = "b"
conditionName BE = "be"
conditionName P  = "p"
conditionName NP = "np"

xmmName :: XMMRegister -> Text
xmmName register = "%xmm" <> number (fromEnum register)

number :: Show a => a -> Text
number = Text.pack . show
