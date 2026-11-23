module Compiler.ControlFlow
  ( NodeId (..), Flow (..), BasicBlock (..), ControlFlowGraph (..),
    GraphError (..), buildGraph, flattenGraph, rebuildEdges, reachableNodes,
    solveForward, solveBackward ) where

import           Control.Monad   (foldM)
import           Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import           Data.Set        (Set)
import qualified Data.Set        as Set
import           Language.C.Name (LabelName)

data NodeId
  = Entry
  | BlockId Int
  | Exit
  deriving (Show, Eq, Ord)

data Flow
  = Ordinary
  | NamedLabel LabelName
  | Unconditional LabelName
  | Conditional LabelName
  | Returning
  deriving (Show, Eq)

data BasicBlock instruction = BasicBlock
  { blockInstructions :: [instruction]
  , predecessors      :: Set NodeId
  , successors        :: Set NodeId
  } deriving (Show)

newtype ControlFlowGraph instruction = ControlFlowGraph
  { graphBlocks :: Map NodeId (BasicBlock instruction) }
  deriving (Show)

data GraphError
  = DuplicateLabel LabelName
  | MissingLabel LabelName
  deriving (Show, Eq)

buildGraph :: (instruction -> Flow) -> [instruction] -> Either GraphError (ControlFlowGraph instruction)
buildGraph classify instructions = rebuildEdges classify $ ControlFlowGraph $ Map.fromList
  [(BlockId index, BasicBlock body Set.empty Set.empty) | (index, body) <- zip [0..] (split instructions)]
  where
    split []    = []
    split input = let (body, rest) = takeBlock [] input in body : split rest
    takeBlock accumulated [] = (reverse accumulated, [])
    takeBlock accumulated input@(instruction : rest) = case classify instruction of
      NamedLabel _ | not (null accumulated) -> (reverse accumulated, input)
      Unconditional _ -> (reverse (instruction : accumulated), rest)
      Conditional _ -> (reverse (instruction : accumulated), rest)
      Returning -> (reverse (instruction : accumulated), rest)
      _ -> takeBlock (instruction : accumulated) rest

flattenGraph :: ControlFlowGraph instruction -> [instruction]
flattenGraph = concatMap blockInstructions . Map.elems . graphBlocks

rebuildEdges :: (instruction -> Flow) -> ControlFlowGraph instruction -> Either GraphError (ControlFlowGraph instruction)
rebuildEdges classify (ControlFlowGraph blocks) = do
  labels <- foldM addLabel Map.empty
    [(label, node) | (node, block) <- Map.toList blocks, instruction <- blockInstructions block,
                     NamedLabel label <- [classify instruction]]
  edges <- mapM (blockEdges labels) (zip entries (drop 1 entries ++ [Exit]))
  let allEdges = (Entry, Set.singleton (case entries of [] -> Exit; first : _ -> first)) : edges
      withEdges = Map.mapWithKey (\node block -> block
        { successors = Map.findWithDefault Set.empty node (Map.fromList allEdges)
        , predecessors = Set.fromList [source | (source, targets) <- allEdges, Set.member node targets]
        }) blocks
  pure (ControlFlowGraph withEdges)
  where
    entries = Map.keys blocks
    addLabel labels (label, node)
      | Map.member label labels = Left (DuplicateLabel label)
      | otherwise = Right (Map.insert label node labels)
    blockEdges labels (node, next) = do
      let body = maybe [] blockInstructions (Map.lookup node blocks)
          final = case reverse body of [] -> Ordinary; instruction : _ -> classify instruction
          target label = maybe (Left (MissingLabel label)) Right (Map.lookup label labels)
      targets <- case final of
        Unconditional label -> Set.singleton <$> target label
        Conditional label   -> Set.insert next . Set.singleton <$> target label
        Returning           -> pure (Set.singleton Exit)
        _                   -> pure (Set.singleton next)
      pure (node, targets)

reachableNodes :: ControlFlowGraph instruction -> Set NodeId
reachableNodes (ControlFlowGraph blocks) = visit Set.empty [Entry]
  where
    visit seen [] = seen
    visit seen (node : rest)
      | Set.member node seen = visit seen rest
      | otherwise = visit (Set.insert node seen) (next node ++ rest)
    next Entry = case Map.keys blocks of [] -> [Exit]; first : _ -> [first]
    next node  = maybe [] (Set.toList . successors) (Map.lookup node blocks)

-- Facts are separate from the graph. Only neighbours of changed blocks need
-- revisiting; both analyses supply their own boundary and meet operations.
solveForward :: Eq fact => ControlFlowGraph instruction -> fact
             -> (NodeId -> [fact] -> fact) -> ([instruction] -> fact -> fact) -> Map NodeId fact
solveForward = solve predecessors successors

solveBackward :: Eq fact => ControlFlowGraph instruction -> fact
              -> (NodeId -> [fact] -> fact) -> ([instruction] -> fact -> fact) -> Map NodeId fact
solveBackward = solve successors predecessors

solve :: Eq fact => (BasicBlock instruction -> Set NodeId) -> (BasicBlock instruction -> Set NodeId)
      -> ControlFlowGraph instruction -> fact -> (NodeId -> [fact] -> fact)
      -> ([instruction] -> fact -> fact) -> Map NodeId fact
solve incoming outgoing (ControlFlowGraph blocks) initial meet transfer =
  loop (Map.map (const initial) blocks) (Map.keysSet blocks)
  where
    loop facts pending = case Set.minView pending of
      Nothing -> facts
      Just (node, rest) -> case Map.lookup node blocks of
        Nothing -> loop facts rest
        Just block ->
          let neighbours = Set.toList (incoming block)
              input = meet node [Map.findWithDefault initial neighbour facts | neighbour <- neighbours]
              output = transfer (blockInstructions block) input
          in if Map.lookup node facts == Just output
            then loop facts rest
            else loop (Map.insert node output facts) (Set.union rest (Set.filter (`Map.member` blocks) (outgoing block)))
