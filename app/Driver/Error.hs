{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Driver.Error where

import           Assembly.Error         (AssemblyError)
import           Data.Text              (Text)
import qualified Data.Text              as T
import           Error                  (Error (errorSpan))
import           Lexer.Error            (LexerError)
import           Parser.Error           (ParserError)
import           Pretty                 (PrettyPrinter (pretty))
import           SemanticAnalyzer.Error (SemanticError)
import           Settings               (Mode)
import qualified Tacky

data DriverError
  = UnknownInputFileExtension FilePath
  | InputFileDoesNotExist FilePath
  | UnsupportedInputStage FilePath Mode
  | ExternalError String String
  | LexerError LexerError
  | ParserError ParserError
  | SemanticError SemanticError
  | AssemblyError AssemblyError
  | OptimizationError Tacky.OptimizationError

instance PrettyPrinter DriverError where
  pretty :: DriverError -> Text
  pretty (UnknownInputFileExtension file) = T.pack file <> ": file format not recognised, ignoring input."
  pretty (InputFileDoesNotExist file)     = T.pack file <> ": file does not exist."
  pretty (UnsupportedInputStage file stage) = T.pack file <> ": cannot produce requested stage " <> T.pack (show stage)
  pretty (ExternalError cmd err)          = "External Error:" <> T.pack cmd  <> ": " <> T.pack err
  pretty (LexerError err)                 = "Lexer Error: " <> pretty err
  pretty (ParserError err)                = "Parser Error: " <> pretty err
  pretty (SemanticError err)              = "Semantic Error: " <> pretty err
  pretty (AssemblyError err)              = "Code generation Error: " <> pretty err
  pretty (OptimizationError err)          = pretty err

instance Error DriverError where
  errorSpan (LexerError    err)     = errorSpan err
  errorSpan (ParserError   err)     = errorSpan err
  errorSpan (SemanticError err)     = errorSpan err
  errorSpan (AssemblyError err)     = errorSpan err
  errorSpan (OptimizationError err) = errorSpan err
  errorSpan _                       = Nothing

