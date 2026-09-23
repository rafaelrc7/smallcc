module Tacky where

import qualified Parser.AST                             as P
import           SemanticAnalyzer.Phase                 (TypeCheckingPhase)
import           SemanticAnalyzer.SemanticAnalyzerMonad (SymbolTable)
import           Tacky.AST                              (Program,
                                                         translateProgram)

translateTacky :: SymbolTable -> P.Program TypeCheckingPhase -> (Program, SymbolTable)
translateTacky = translateProgram
