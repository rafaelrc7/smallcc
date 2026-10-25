module Assembly.Allocate (AllocatedTopLevel (..), allocate) where

import           Assembly.Error             (AssemblyErrorKind (..),
                                             assemblyError)
import           Assembly.Generator         (AssemblyGenerator,
                                             getBackendSymbol)
import           Assembly.IR                (Alignment (Alignment),
                                             Instruction (Binary, Cmp, Cvtsi2sd, Cvttsd2si, Div, FloatCmp, Idiv, Lea, Mov, MovZeroExtend, Movsx, Push, PushFloat, SetCC, Unary),
                                             MemoryOperand (Data, Displaced, Pseudo, Stack),
                                             ObjectType, Operand (Memory),
                                             Program (..),
                                             StackOffset (StackOffset, getStackOffset),
                                             TopLevel (..), objectTypeAlignment,
                                             objectTypeSize)
import           Assembly.Symbol            (ObjEntry (..),
                                             ObjectStorage (AutomaticStorage, StaticStorage),
                                             Symbol (..))
import           Control.Monad.Except       (throwError)
import           Control.Monad.State.Strict (StateT, get, lift, put, runStateT)
import           Data.Map                   (Map, (!?))
import qualified Data.Map                   as M
import           Tacky.Symbol               (ValueName (..))

data AllocatedTopLevel = AllocatedTopLevel TopLevel Int

type AllocationState = (Map ValueName StackOffset, StackOffset)

type Allocator = StateT AllocationState AssemblyGenerator


allocate :: Program -> AssemblyGenerator [AllocatedTopLevel]
allocate (Program topLevels) = mapM allocateTopLevel topLevels
  where
    allocateTopLevel :: TopLevel -> AssemblyGenerator AllocatedTopLevel
    allocateTopLevel topLevel@StaticVariable {} =
      pure (AllocatedTopLevel topLevel 0)
    allocateTopLevel topLevel@StaticConstant {} =
      pure (AllocatedTopLevel topLevel 0)
    allocateTopLevel topLevel@StaticString {} =
      pure (AllocatedTopLevel topLevel 0)
    allocateTopLevel (Function name global instructions) = do
      (instructions', (_, finalOffset)) <- runStateT (mapM allocateInstruction instructions) (M.empty, 0)
      pure (AllocatedTopLevel (Function name global instructions') (abs (getStackOffset finalOffset)))

    allocateInstruction :: Instruction -> Allocator Instruction
    allocateInstruction instruction = case instruction of
      Mov format source destination -> Mov format <$> allocateOperand source <*> allocateOperand destination
      Movsx sourceWidth destinationWidth source destination -> Movsx sourceWidth destinationWidth <$> allocateOperand source <*> allocateOperand destination
      MovZeroExtend sourceWidth destinationWidth src dst -> MovZeroExtend sourceWidth destinationWidth <$> allocateOperand src <*> allocateOperand dst
      Lea source destination -> Lea <$> allocateMemoryOperand source <*> allocateOperand destination
      Cvttsd2si width src dst -> Cvttsd2si width <$> allocateOperand src <*> allocateOperand dst
      Cvtsi2sd width src dst -> Cvtsi2sd width <$> allocateOperand src <*> allocateOperand dst
      FloatCmp src dst -> FloatCmp <$> allocateOperand src <*> allocateOperand dst
      Unary width operator operand -> Unary width operator <$> allocateOperand operand
      Binary format operator left right -> Binary format operator <$> allocateOperand left <*> allocateOperand right
      Cmp width left right -> Cmp width <$> allocateOperand left <*> allocateOperand right
      Idiv width operand -> Idiv width <$> allocateOperand operand
      Div width operand -> Div width <$> allocateOperand operand
      SetCC condition operand -> SetCC condition <$> allocateOperand operand
      Push operand -> Push <$> allocateOperand operand
      PushFloat operand -> PushFloat <$> allocateOperand operand
      other -> pure other

    allocateOperand :: Operand operand -> Allocator (Operand operand)
    allocateOperand (Memory operand) = Memory <$> allocateMemoryOperand operand
    allocateOperand operand          = pure operand

    allocateMemoryOperand :: MemoryOperand -> Allocator MemoryOperand
    allocateMemoryOperand (Displaced base offset) = (`Displaced` offset) <$> allocateMemoryOperand base
    allocateMemoryOperand (Pseudo name) = do
      symbol <- lift (getBackendSymbol name)
      case symbol of
        SIncompleteObject _ -> case name of
          NamedValue identifier -> pure (Data identifier)
          TemporaryValue _ -> throwError (assemblyError (StaticTemporaryValue name))
        SFunEntry _ _ ->
          throwError (assemblyError (FunctionUsedAsObject name))
        SObjEntry AutomaticStorage (ObjEntry objectType) ->
          stack name objectType
        SObjEntry (StaticStorage _) (ObjEntry _) ->
          case name of
            NamedValue identifier ->
              pure (Data identifier)
            TemporaryValue _ ->
              throwError (assemblyError (StaticTemporaryValue name))

    allocateMemoryOperand operand = pure operand

    stack :: ValueName -> ObjectType -> Allocator MemoryOperand
    stack name objectType = do
      (offsets, finalOffset) <- get
      case offsets !? name of
        Just offset ->
          pure (Stack offset)
        Nothing -> do
          let (size, Alignment alignment) = stackLayout objectType
              used = negate (getStackOffset finalOffset)
              nextUsed = roundUp alignment (used + size)
              offset = StackOffset (negate nextUsed)

          put (M.insert name offset offsets, offset)
          pure (Stack offset)

    stackLayout :: ObjectType -> (Int, Alignment)
    stackLayout objectType = (objectTypeSize objectType, objectTypeAlignment objectType)

    roundUp :: Int -> Int -> Int
    roundUp alignment value =
      ((value + alignment - 1) `div` alignment) * alignment
