module Tacky.Optimize.Unreachable (eliminateUnreachable) where

import           Compiler.ControlFlow
import qualified Data.Map.Strict        as Map
import qualified Data.Set               as Set
import           Tacky.IR
import           Tacky.Optimize.Effects (flow)

eliminateUnreachable :: ControlFlowGraph Instruction -> Either GraphError (ControlFlowGraph Instruction)
eliminateUnreachable graph = do
  let reachable = reachableNodes graph
      blocks = Map.toAscList (Map.restrictKeys (graphBlocks graph) reachable)
      nextNodes = map fst (drop 1 blocks) ++ [Exit]
      withoutJumps = concat (zipWith removeJump blocks nextNodes)
      targets = Set.fromList [label | instruction <- withoutJumps, label <- case flow instruction of
        Unconditional target -> [target]; Conditional target -> [target]; _ -> []]
      useful (Label label) = Set.member label targets
      useful _             = True
  buildGraph flow (filter useful withoutJumps)
  where
    removeJump (_, block) next = case reverse (blockInstructions block) of
      instruction : rest | isJump instruction && successors block == Set.singleton next -> reverse rest
      _ -> blockInstructions block
    isJump instruction = case flow instruction of
      Unconditional _ -> True
      Conditional _   -> True
      _               -> False
