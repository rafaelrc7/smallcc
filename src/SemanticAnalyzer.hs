module SemanticAnalyzer where

import           Parser.AST              (Program)
import           Parser.Phase            (ParserPhase)
import           Semantic.Pipeline       (TypeCheckResult (..), analyze)
import           Semantic.Symbol         (SymbolTable)
import           SemanticAnalyzer.Error  (SemanticError)
import           SemanticAnalyzer.Phase  (TypeCheckingPhase)

data SemanticResult = SemanticResult
  { semanticProgram :: Program TypeCheckingPhase,
    semanticSymbols :: SymbolTable
  }

semanticAnalyze :: Program ParserPhase -> Either SemanticError SemanticResult
semanticAnalyze program = do
  result <- analyze program
  pure (SemanticResult (typedProgram result) (symbolTable result))
