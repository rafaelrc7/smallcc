{-# LANGUAGE OverloadedStrings #-}

module Tacky.Optimize (OptimizationOptions (..), OptimizationError (..), optimizeTacky) where

import           Compiler.ControlFlow
import           Control.Monad                  (unless)
import           Data.Bifunctor                 (first)
import qualified Data.Map.Strict                as Map
import           Data.Maybe                     (maybeToList)
import qualified Data.Set                       as Set
import qualified Data.Text                      as Text
import           Error                          (Error (..))
import           Pretty                         (PrettyPrinter (..))
import           Tacky.IR
import           Tacky.Optimize.ConstantFolding (foldConstants)
import           Tacky.Optimize.CopyPropagation (propagateCopies)
import           Tacky.Optimize.DeadStores      (eliminateDeadStores)
import           Tacky.Optimize.Effects
import           Tacky.Optimize.Unreachable     (eliminateUnreachable)
import           Tacky.Symbol

data OptimizationOptions = OptimizationOptions
  { foldConstantsEnabled        :: Bool
  , eliminateUnreachableEnabled :: Bool
  , propagateCopiesEnabled      :: Bool
  , eliminateDeadStoresEnabled  :: Bool
  } deriving (Show, Eq)

data OptimizationError = InvalidControlFlow GraphError | MissingSymbol ValueName | InvalidDestination Value
  deriving (Show)

instance PrettyPrinter OptimizationError where
  pretty err = "TACKY optimization invariant violated: " <> Text.pack (show err)
instance Error OptimizationError where
  errorSpan _ = Nothing

optimizeTacky :: OptimizationOptions -> TackyResult -> Either OptimizationError TackyResult
optimizeTacky options result
  | options == OptimizationOptions False False False False = Right result
  | otherwise = do
      let Program topLevels = tackyProgram result
      optimized <- mapM optimizeTopLevel topLevels
      pure result { tackyProgram = Program optimized }
  where
    symbols = tackySymbols result
    static = Map.keysSet (Map.filter isStatic symbols)
    isStatic (Symbol _ StaticAttributes {}) = True
    isStatic _                              = False
    optimizeTopLevel function@Function {} = do
      mapM_ validate (functionBody function)
      body <- optimizeBody (functionBody function)
      pure function { functionBody = body }
    optimizeTopLevel other = Right other
    validate instruction = do
      let addressSource = case instruction of GetAddress source _ -> [source]; _ -> []
      mapM_ checkSymbol (readValues instruction ++ addressSource ++ maybeToList (destination instruction))
      case destination instruction of
        Just value@Constant {} -> Left (InvalidDestination value)
        _                      -> Right ()
    checkSymbol (Variable name) = unless (Map.member name symbols) (Left (MissingSymbol name))
    checkSymbol _ = Right ()
    optimizeBody [] = Right []
    optimizeBody body = do
      let aliased = Set.union static (Set.fromList [name | GetAddress (Variable name) _ <- body])
          folded = if foldConstantsEnabled options then foldConstants symbols body else body
      graph <- first InvalidControlFlow (buildGraph flow folded)
      reachable <- if eliminateUnreachableEnabled options then first InvalidControlFlow (eliminateUnreachable graph) else Right graph
      let copied = if propagateCopiesEnabled options then propagateCopies (tackyTypes result) symbols aliased reachable else reachable
          live = if eliminateDeadStoresEnabled options then eliminateDeadStores static aliased copied else copied
          optimized = flattenGraph live
      if map instructionKey optimized == map instructionKey body || null optimized
        then Right optimized
        else optimizeBody optimized
