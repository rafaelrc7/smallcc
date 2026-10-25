module SemanticAnalyzer where

import           Language.C.Layout      (TypeTable)
import           Language.C.Syntax      (Program)
import           Parser.Phase           (ParserPhase)
import           Semantic.Pipeline      (TypeCheckResult (..), analyze)
import           Semantic.Symbol        (SymbolTable)
import           SemanticAnalyzer.Error (SemanticError)
import           SemanticAnalyzer.Phase (SwitchResolvingPhase)

data SemanticResult = SemanticResult
  { semanticProgram :: Program SwitchResolvingPhase,
    semanticSymbols :: SymbolTable,
    semanticTypes   :: TypeTable
  }

semanticAnalyze :: Program ParserPhase -> Either SemanticError SemanticResult
semanticAnalyze program = do
  result <- analyze program
  pure (SemanticResult (typedProgram result) (symbolTable result) (typeTable result))
