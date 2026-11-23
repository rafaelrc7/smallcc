module Tacky.Optimize.CopyPropagation (propagateCopies) where

import           Compiler.ControlFlow
import           Data.List                      (foldl', mapAccumL)
import qualified Data.Map.Strict                as Map
import           Data.Set                       (Set)
import qualified Data.Set                       as Set
import           Language.C.Layout              (TypeTable, typeSize)
import           Language.C.Type                (CType (PointerType),
                                                 Signedness (Unsigned),
                                                 typeSignedness)
import           Tacky.IR
import           Tacky.Optimize.ConstantFolding (valueType)
import           Tacky.Optimize.Effects
import           Tacky.Symbol

type Copies = Set (ValueKey, ValueName)

propagateCopies :: TypeTable -> SymbolTable -> Set ValueName -> ControlFlowGraph Instruction -> ControlFlowGraph Instruction
propagateCopies types symbols aliased graph = graph { graphBlocks = Map.mapWithKey rewriteBlock blocks }
  where
    blocks = graphBlocks graph
    universe = Set.fromList [(valueKey source, target) | Copy source (Variable target) <- flattenGraph graph,
      valueKey source /= VariableKey target, compatible source (Variable target)]
    compatible source target = case (valueType symbols source, valueType symbols target) of
      (Just sourceType, Just targetType) -> sourceType == targetType ||
        (typeSize types sourceType == typeSize types targetType &&
         case (signedness sourceType, signedness targetType) of
           (Just left, Just right) -> left == right
           _                       -> False)
      _ -> False
    signedness PointerType {} = Just Unsigned
    signedness typ            = typeSignedness typ
    meet node facts
      | maybe False (Set.member Entry . predecessors) (Map.lookup node blocks) = Set.empty
      | otherwise = foldl' Set.intersection universe facts
    outputs = solveForward graph universe meet (\body facts -> foldl' transfer facts body)
    incoming node = case Map.lookup node blocks of
      Nothing -> Set.empty
      Just block -> meet node [Map.findWithDefault universe predecessor outputs | predecessor <- Set.toList (predecessors block)]
    transfer :: Copies -> Instruction -> Copies
    transfer facts instruction =
      let written = case destination instruction of Just (Variable name) -> Set.singleton name; _ -> Set.empty
          killed = case instruction of
            FunCall {} -> Set.union written aliased
            Store {}   -> aliased
            _          -> written
          remaining = Set.filter (\(source, target) -> not (Set.member target killed) &&
            case source of VariableKey name -> not (Set.member name killed); _ -> True) facts
      in case instruction of
        Copy source (Variable target) | Set.member (valueKey source, target) universe -> Set.insert (valueKey source, target) remaining
        _ -> remaining
    rewriteBlock node block = block { blockInstructions = concat (snd (mapAccumL rewrite (incoming node) (blockInstructions block))) }
    rewrite facts instruction =
      let redundant = case instruction of
            Copy source target -> valueKey source == valueKey target || case target of
              Variable name -> Set.member (valueKey source, name) facts || case source of
                Variable other -> Set.member (VariableKey name, other) facts
                _              -> False
              _ -> False
            _ -> False
          replace value@(Variable name) = case [source | (source, target) <- Set.toAscList facts, target == name] of
            source : _ -> keyValue source
            []         -> value
          replace value = value
      in (transfer facts instruction, if redundant then [] else [mapReads replace instruction])
