module SemanticAnalyzer where

import           Control.Monad.Except                   (runExcept)
import           Control.Monad.State                    (StateT (runStateT))
import           Parser.AST                             (Program)
import           Parser.Phase                           (ParserPhase)
import           SemanticAnalyzer.Error                 (SemanticError)
import           SemanticAnalyzer.Phase                 (TypeCheckingPhase)
import           SemanticAnalyzer.SemanticAnalyzerMonad (Environment (envSymbols),
                                                         IdentifierResolver (..),
                                                         LabelResolver (..),
                                                         SwitchResolver (..),
                                                         SymbolTable,
                                                         TypeChecker (resolveTypes),
                                                         emptyEnvironment)

data SemanticResult = SemanticResult
  { semanticProgram :: Program TypeCheckingPhase,
    semanticSymbols :: SymbolTable
  }

semanticAnalyze :: Program ParserPhase -> Either SemanticError SemanticResult
semanticAnalyze prog = runExcept $ do
  (prog', env) <-
    runStateT (resolveIdentifiers prog >>= resolveLabelDeclaration >>= resolveLabelReference >>= resolveSwitch >>= resolveTypes) emptyEnvironment
  return $ SemanticResult prog' (envSymbols env)
