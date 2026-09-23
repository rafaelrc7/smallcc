module AssemblyGenerator where

import           AssemblyGenerator.AST
import           SemanticAnalyzer.SemanticAnalyzerMonad (SymbolTable)
import qualified Tacky.AST                              as T

translate :: SymbolTable -> T.Program -> Program
translate = translateProgram
