module Semantic.Pipeline (analyze, TypeCheckResult (..)) where

import           Language.C.Syntax              (Program)
import           Parser.Phase                   (ParserPhase)
import           Semantic.ControlFlowResolution (resolveControlFlow)
import           Semantic.GotoResolution        (resolveGotos)
import           Semantic.IdentifierResolution  (resolveIdentifiers)
import           Semantic.SwitchResolution      (resolveSwitches)
import           Semantic.TypeChecking          (TypeCheckResult (..),
                                                 typeCheck)
import           SemanticAnalyzer.Error         (SemanticError)
import           SemanticAnalyzer.Phase         (SwitchResolved)

analyze :: Program ParserPhase -> Either SemanticError (TypeCheckResult SwitchResolved)
analyze program =
  resolveIdentifiers program
    >>= resolveGotos
    >>= resolveControlFlow
    >>= typeCheck
    >>= resolveSwitches
