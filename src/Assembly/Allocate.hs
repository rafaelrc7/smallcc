{-# LANGUAGE FlexibleContexts #-}

module Assembly.Allocate (AllocatedTopLevel (..), allocate) where

import           Assembly.IR                (ByteCount (ByteCount),
                                             Instruction (Binary, Cmp, Idiv, Mov, Push, SetCC, Unary),
                                             Operand (Data, Pseudo, Stack),
                                             Program (..),
                                             StackOffset (StackOffset, getStackOffset),
                                             TopLevel (..))
import           Control.Monad.State.Strict (get, put, runState)
import qualified Data.Map                   as Map
import qualified Tacky.IR                   as Tacky

data AllocatedTopLevel = AllocatedTopLevel TopLevel ByteCount

allocate :: Tacky.SymbolTable -> Program -> [AllocatedTopLevel]
allocate symbols (Program topLevels) = map allocateTopLevel topLevels
  where
    allocateTopLevel topLevel@StaticVariable {} = AllocatedTopLevel topLevel 0
    allocateTopLevel (Function name global instructions) =
      let (instructions', (_, finalOffset)) = runState (mapM allocateInstruction instructions) (Map.empty, 0)
       in AllocatedTopLevel (Function name global instructions') (ByteCount (abs (getStackOffset finalOffset)))

    allocateInstruction instruction = case instruction of
      Mov width source destination -> Mov width <$> allocateOperand source <*> allocateOperand destination
      Unary width operator operand -> Unary width operator <$> allocateOperand operand
      Binary width operator left right -> Binary width operator <$> allocateOperand left <*> allocateOperand right
      Cmp width left right -> Cmp width <$> allocateOperand left <*> allocateOperand right
      Idiv width operand -> Idiv width <$> allocateOperand operand
      SetCC condition operand -> SetCC condition <$> allocateOperand operand
      Push width operand -> Push width <$> allocateOperand operand
      other -> pure other

    allocateOperand (Pseudo name) = case Map.lookup name symbols of
      Just (Tacky.Symbol _ Tacky.StaticAttributes {}) -> case name of
        Tacky.NamedValue identifier -> pure (Data identifier)
        Tacky.TemporaryValue _      -> stack name
      _ -> stack name
    allocateOperand operand = pure operand

    stack name = do
      (offsets, finalOffset) <- get
      case Map.lookup name offsets of
        Just offset -> pure (Stack offset)
        Nothing -> do
          let offset = finalOffset - StackOffset 4
          put (Map.insert name offset offsets, offset)
          pure (Stack offset)
