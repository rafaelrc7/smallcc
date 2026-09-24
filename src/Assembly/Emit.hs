{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

module Assembly.Emit (emit) where

import           Assembly.IR                 (Alignment (getAlignment),
                                              BinaryOperator (..),
                                              ByteCount (getByteCount),
                                              Conditional (..),
                                              Instruction (..), Operand (..),
                                              Program (..), Register (..),
                                              StackOffset (getStackOffset),
                                              TopLevel (..), UnaryOperator (..),
                                              Width (..))
import           Control.Monad               (when)
import           Control.Monad.Reader        (ReaderT, ask, local, runReaderT)
import           Control.Monad.Writer.Strict (Writer, execWriter, tell)
import           Data.Maybe                  (mapMaybe)
import           Data.Set                    (Set)
import qualified Data.Set                    as Set
import           Data.Text                   (Text)
import qualified Data.Text                   as Text
import           Language.C.Name             (Identifier, identifierText,
                                              labelText)

type Emitter = ReaderT (Set Identifier) (Writer Text)

emit :: Program -> Text
emit program = execWriter (runReaderT (emitProgram program) Set.empty)

emitProgram :: Program -> Emitter ()
emitProgram (Program topLevels) = local (const functions) $ do
  mapM_ (\topLevel -> emitTopLevel topLevel >> tell "\n\n") topLevels
  tell ".section .note.GNU-stack,\"\",@progbits\n\n"
  where
    functions = Set.fromList (mapMaybe (\case Function name _ _ -> Just name; _ -> Nothing) topLevels)

emitTopLevel :: TopLevel -> Emitter ()
emitTopLevel (Function name global instructions) = do
  when global (tell (".globl " <> identifierText name <> "\n"))
  tell (".text\n" <> identifierText name <> ":\npushq %rbp\nmovq %rsp, %rbp\n")
  mapM_ (\instruction -> emitInstruction instruction >> tell "\n") instructions
emitTopLevel (StaticVariable name global value alignment) = do
  when global (tell (".globl " <> identifierText name <> "\n"))
  if value == 0
    then tell (".bss\n.balign " <> number (getAlignment alignment) <> "\n" <> identifierText name <> ": .zero 4\n")
    else tell (".data\n.balign " <> number (getAlignment alignment) <> "\n" <> identifierText name <> ": .long " <> number value <> "\n")

emitInstruction :: Instruction -> Emitter ()
emitInstruction instruction = case instruction of
  Mov width source destination -> operation "mov" width [source, destination]
  Unary width operator operand -> tell (unaryMnemonic operator <> suffix width <> " ") >> emitOperand width operand
  Binary width operator left right
    | operator `elem` [ShiftLeft, ShiftRight], Reg register <- left ->
        tell (binaryMnemonic operator <> suffix width <> " " <> registerName Byte register <> ", ") >> emitOperand width right
    | otherwise -> tell (binaryMnemonic operator <> suffix width <> " ") >> emitOperand width left >> tell ", " >> emitOperand width right
  Cmp width left right -> operation "cmp" width [left, right]
  Idiv width operand -> tell ("idiv" <> suffix width <> " ") >> emitOperand width operand
  SignExtend Longword Quadword -> tell "cdq"
  SignExtend from to -> tell ("# unsupported sign extension " <> Text.pack (show from) <> " -> " <> Text.pack (show to))
  Jmp label -> tell ("jmp .L" <> labelText label)
  JmpCC condition label -> tell ("j" <> conditionName condition <> " .L" <> labelText label)
  SetCC condition (Reg register) -> tell ("set" <> conditionName condition <> " " <> registerName Byte register)
  SetCC condition operand -> tell ("set" <> conditionName condition <> " ") >> emitOperand Byte operand
  Label label -> tell (".L" <> labelText label <> ":")
  AllocateStack bytes -> tell ("subq $" <> number (getByteCount bytes) <> ", %rsp")
  DeallocateStack bytes -> tell ("addq $" <> number (getByteCount bytes) <> ", %rsp")
  Push width operand -> tell ("push" <> suffix width <> " ") >> emitOperand width operand
  Call name -> do
    functions <- ask
    tell ("call " <> identifierText name <> if Set.member name functions then "" else "@PLT")
  Ret -> tell "movq %rbp, %rsp\npopq %rbp\nret"

operation :: Text -> Width -> [Operand] -> Emitter ()
operation mnemonic width [left, right] = tell (mnemonic <> suffix width <> " ") >> emitOperand width left >> tell ", " >> emitOperand width right
operation _ _ _ = pure ()

emitOperand :: Width -> Operand -> Emitter ()
emitOperand width operand = case operand of
  Reg register -> tell (registerName width register)
  Stack offset -> tell (number (getStackOffset offset) <> "(%rbp)")
  Imm value    -> tell ("$" <> number value)
  Data name    -> tell (identifierText name <> "(%rip)")
  Pseudo _     -> error "pseudo register reached assembly emission"

suffix :: Width -> Text
suffix Byte     = "b"
suffix Longword = "l"
suffix Quadword = "q"

registerName :: Width -> Register -> Text
registerName width register = case (width, register) of
  (Byte, AX) -> "%al"; (Byte, CX) -> "%cl"; (Byte, DX) -> "%dl"; (Byte, DI) -> "%dil"; (Byte, SI) -> "%sil"
  (Byte, R8) -> "%r8b"; (Byte, R9) -> "%r9b"; (Byte, R10) -> "%r10b"; (Byte, R11) -> "%r11b"
  (Longword, AX) -> "%eax"; (Longword, CX) -> "%ecx"; (Longword, DX) -> "%edx"; (Longword, DI) -> "%edi"; (Longword, SI) -> "%esi"
  (Longword, R8) -> "%r8d"; (Longword, R9) -> "%r9d"; (Longword, R10) -> "%r10d"; (Longword, R11) -> "%r11d"
  (Quadword, AX) -> "%rax"; (Quadword, CX) -> "%rcx"; (Quadword, DX) -> "%rdx"; (Quadword, DI) -> "%rdi"; (Quadword, SI) -> "%rsi"
  (Quadword, R8) -> "%r8"; (Quadword, R9) -> "%r9"; (Quadword, R10) -> "%r10"; (Quadword, R11) -> "%r11"

unaryMnemonic :: UnaryOperator -> Text
unaryMnemonic Neg = "neg"
unaryMnemonic Not = "not"
binaryMnemonic :: BinaryOperator -> Text
binaryMnemonic Add        = "add"
binaryMnemonic Sub        = "sub"
binaryMnemonic Mult       = "imul"
binaryMnemonic And        = "and"
binaryMnemonic Or         = "or"
binaryMnemonic Xor        = "xor"
binaryMnemonic ShiftLeft  = "sal"
binaryMnemonic ShiftRight = "sar"

conditionName :: Conditional -> Text
conditionName E  = "e"
conditionName NE = "ne"
conditionName G  = "g"
conditionName GE = "ge"
conditionName L  = "l"
conditionName LE = "le"

number :: Show a => a -> Text
number = Text.pack . show
