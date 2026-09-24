{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Lexer.Error where

import           Data.Text         (Text, pack)
import           Error             (Error (..))
import           Language.C.Source (SourcePosition, SourceSpan, pointSpan)
import           Lexer.Token       (Lexeme)
import           Pretty            (PrettyPrinter (..))

data LexerError = LexerError LexerErrorType Lexeme SourcePosition
  deriving (Show)

data LexerErrorType
  = ReachedEOF
  | UnknownToken
  | MalformedToken
  | MalformedConstant String
  | UnexpectedSymbol Char (Maybe Char)
  deriving (Show)

instance PrettyPrinter LexerError where
  pretty :: LexerError -> Text
  pretty (LexerError ReachedEOF lexeme _) = "Reached EOF while scanning '" <> lexeme <> "'"
  pretty (LexerError UnknownToken lexeme _) = "Unknown token '" <> lexeme <> "'"
  pretty (LexerError MalformedToken lexeme _) = "Malformed token '" <> lexeme <> "'"
  pretty (LexerError (MalformedConstant e) lexeme _) = "Malformed constant literal '" <> lexeme <> "': " <> pack e
  pretty (LexerError (UnexpectedSymbol e g) lexeme _) = "Expected symbol " <> pretty e <> " but got " <> g' <> " in '" <> lexeme <> "'"
    where
      g' = case g of
        (Just c) -> pretty c
        Nothing  -> "EOF"

instance Error LexerError where
  errorSpan :: LexerError -> Maybe SourceSpan
  errorSpan (LexerError _ _ position) = Just (pointSpan position)
