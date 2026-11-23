{-# LANGUAGE FlexibleContexts #-}

module Tacky
  ( translateTacky,
    optimizeTacky,
    OptimizationOptions (..),
    OptimizationError (..),
    TackyResult (..),
    Program,
  )
where

import           Language.C.Layout      (TypeTable)
import qualified Language.C.Syntax      as C
import           Semantic.Symbol        (SymbolTable)
import           SemanticAnalyzer.Phase (LowerablePhase)
import           Tacky.IR               (Program, TackyResult (..))
import           Tacky.Lower            (lowerProgram)
import           Tacky.Optimize         (OptimizationError (..),
                                         OptimizationOptions (..),
                                         optimizeTacky)

translateTacky :: LowerablePhase p => TypeTable -> SymbolTable -> C.Program p -> TackyResult
translateTacky = lowerProgram
