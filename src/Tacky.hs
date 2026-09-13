module Tacky where

import qualified Parser.AST             as P
import           SemanticAnalyzer.Phase (TypeCheckingPhase)
import           Tacky.AST              (Program, translateProgram)

translateTacky :: P.Program TypeCheckingPhase -> Program
translateTacky = translateProgram
