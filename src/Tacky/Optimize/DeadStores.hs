module Tacky.Optimize.DeadStores (eliminateDeadStores) where

import           Compiler.ControlFlow
import           Data.List              (mapAccumR)
import qualified Data.Map.Strict        as Map
import           Data.Set               (Set)
import qualified Data.Set               as Set
import           Tacky.IR
import           Tacky.Optimize.Effects
import           Tacky.Symbol           (ValueName)

eliminateDeadStores :: Set ValueName -> Set ValueName -> ControlFlowGraph Instruction -> ControlFlowGraph Instruction
eliminateDeadStores static aliased graph = graph { graphBlocks = Map.mapWithKey rewriteBlock blocks }
  where
    blocks = graphBlocks graph
    meet node facts = Set.unions (boundary : facts)
      where boundary = if maybe False (Set.member Exit . successors) (Map.lookup node blocks) then static else Set.empty
    inputs = solveBackward graph Set.empty meet (\body live -> foldr transfer live body)
    outgoing node = case Map.lookup node blocks of
      Nothing -> Set.empty
      Just block -> meet node [Map.findWithDefault Set.empty successor inputs | successor <- Set.toList (successors block)]
    transfer instruction live = Set.unions [afterKill, readOperands, indirectReads]
      where
        afterKill = case destination instruction of
          Just (Variable name) | not (partialWrite instruction) -> Set.delete name live
          _ -> live
        readOperands = Set.fromList [name | Variable name <- readValues instruction]
        indirectReads = case instruction of
          Load {}    -> aliased
          FunCall {} -> aliased
          _          -> Set.empty
    rewriteBlock node block = block { blockInstructions = concat (snd (mapAccumR rewrite (outgoing node) (blockInstructions block))) }
    rewrite live instruction = (transfer instruction live, if removable then [] else [instruction])
      where
        removable = case instruction of
          FunCall {} -> False
          Store {} -> False
          _ -> case destination instruction of
            Just (Variable name) -> not (Set.member name live)
            _                    -> False
