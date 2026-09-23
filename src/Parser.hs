module Parser where

import           Lexer.Token    (Token)
import           Parser.AST     (Program)
import           Parser.Core    (runParser)
import           Parser.Error   (ParserError)
import qualified Parser.Grammar as Grammar
import           Parser.Phase   (ParserPhase)

parseProgram :: [Token] -> Either ParserError (Program ParserPhase)
parseProgram = runParser Grammar.parseProgram
