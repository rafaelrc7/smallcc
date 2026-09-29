module Assembly.Allocate (AllocatedTopLevel (..), allocate) where

import           Assembly.IR                (Alignment (Alignment),
                                             Instruction (Binary, Cmp, Div, Idiv, Mov, MovZeroExtend, Movsx, Push, SetCC, Unary),
                                             Operand (Data, Pseudo, Stack),
                                             Program (..),
                                             StackOffset (StackOffset, getStackOffset),
                                             TopLevel (..), Width, widthBytes)
import           Assembly.Symbol            (ObjEntry (..), Symbol (..),
                                             SymbolTable)
import           Control.Monad.State.Strict (State, get, put, runState)
import           Data.Map                   (Map, (!?))
import qualified Data.Map                   as M
import           Tacky.Symbol               (ValueName (..))

data AllocatedTopLevel = AllocatedTopLevel TopLevel Int

type AllocationState = (Map ValueName StackOffset, StackOffset)

type Allocator = State AllocationState


allocate :: SymbolTable -> Program -> [AllocatedTopLevel]
allocate symbols (Program topLevels) = map allocateTopLevel topLevels
  where
    allocateTopLevel :: TopLevel -> AllocatedTopLevel
    allocateTopLevel topLevel@StaticVariable {} =
      AllocatedTopLevel topLevel 0
    allocateTopLevel (Function name global instructions) =
      let (instructions', (_, finalOffset)) = runState (mapM allocateInstruction instructions) (M.empty, 0)
       in AllocatedTopLevel (Function name global instructions') (abs (getStackOffset finalOffset))

    allocateInstruction :: Instruction -> Allocator Instruction
    allocateInstruction instruction = case instruction of
      Mov width source destination -> Mov width <$> allocateOperand source <*> allocateOperand destination
      Movsx source destination -> Movsx <$> allocateOperand source <*> allocateOperand destination
      MovZeroExtend src dst -> MovZeroExtend <$> allocateOperand src <*> allocateOperand dst
      Unary width operator operand -> Unary width operator <$> allocateOperand operand
      Binary width operator left right -> Binary width operator <$> allocateOperand left <*> allocateOperand right
      Cmp width left right -> Cmp width <$> allocateOperand left <*> allocateOperand right
      Idiv width operand -> Idiv width <$> allocateOperand operand
      Div width operand -> Div width <$> allocateOperand operand
      SetCC condition operand -> SetCC condition <$> allocateOperand operand
      Push operand -> Push <$> allocateOperand operand
      other -> pure other

    allocateOperand :: Operand -> Allocator Operand
    allocateOperand (Pseudo name) =
      case symbols !? name of
        Nothing ->
          error "Allocation invariant violated: missing symbol"
        Just (SFunEntry _) ->
          error "Cannot allocate a function as an object"
        Just (SObjEntry (ObjEntry width _ isStatic)) ->
          if not isStatic
            then stack name width
            else
              case name of
                NamedValue identifier ->
                  pure (Data identifier)
                TemporaryValue _ ->
                  error "Allocation invariant violated: static temporary"

    allocateOperand operand = pure operand

    stack :: ValueName -> Width -> Allocator Operand
    stack name width = do
      (offsets, finalOffset) <- get
      case M.lookup name offsets of
        Just offset ->
          pure (Stack offset)
        Nothing -> do
          let (size, Alignment alignment) = stackLayout width
              used = negate (getStackOffset finalOffset)
              nextUsed = roundUp alignment (used + size)
              offset = StackOffset (negate nextUsed)

          put (M.insert name offset offsets, offset)
          pure (Stack offset)

    stackLayout :: Width -> (Int, Alignment)
    stackLayout width = (bytes, Alignment bytes)
      where bytes = widthBytes width

    roundUp :: Int -> Int -> Int
    roundUp alignment value =
      ((value + alignment - 1) `div` alignment) * alignment
