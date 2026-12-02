{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs               #-}
{-# LANGUAGE LambdaCase                 #-}
{-# LANGUAGE OverloadedStrings          #-}

module Parser.Core
  ( Parser,
    ParserState (..),
    runParser,
    attempt,
    expect,
    expectEOF,
    peekToken,
    peekTokens,
    consumeToken,
    parseIdentifier,
    withSpan,
    currentSpan,
  )
where

import           Control.Applicative        (Alternative (..))
import           Control.Monad.Except       (Except, MonadError (..),
                                             handleError, runExcept)
import           Control.Monad.State.Strict (MonadState (get, put), StateT,
                                             evalStateT, gets)
import           Language.C.Name            (Identifier)
import           Language.C.Source          (SourceSpan (..), pointSpan)
import           Lexer.Token                (Token (..), TokenType, tokenSpan)
import qualified Lexer.Token                as LexerToken
import           Parser.Error               (ParserError, expectedEOF,
                                             unexpectedEOF, unexpectedToken)
import           Pretty                     (PrettyPrinter (pretty))

data ParserState = ParserState
  { parserTokens   :: [Token],
    parserCursor   :: Int,
    parserLastSpan :: Maybe SourceSpan
  }

newtype Parser a = Parser {unParser :: StateT ParserState (Except ParserError) a}
  deriving (Functor, Applicative, Monad, MonadState ParserState, MonadError ParserError)

instance Alternative Parser where
  empty :: Parser a
  empty = throwError mempty

  (<|>) :: Parser a -> Parser a -> Parser a
  left <|> right = attemptWith (\leftError -> handleError (throwError . (leftError <>)) right) left

runParser :: Parser a -> [Token] -> Either ParserError a
runParser parser tokens = runExcept (evalStateT (unParser parser) (ParserState tokens 0 Nothing))

attempt :: Parser a -> Parser a
attempt = attemptWith throwError

attemptWith :: (ParserError -> Parser a) -> Parser a -> Parser a
attemptWith handler action = do
  savedState <- get
  handleError (\err -> put savedState >> handler err) action

peekToken :: Parser (Maybe Token)
peekToken = gets (listToMaybe . parserTokens)
  where
    listToMaybe []          = Nothing
    listToMaybe (value : _) = Just value

peekTokens :: Parser [Token]
peekTokens = gets parserTokens

consumeToken :: Parser Token
consumeToken = do
  parserState <- get
  case parserTokens parserState of
    [] -> throwError (unexpectedEOF "<token>")
    token : remaining -> do
      put parserState
        { parserTokens = remaining,
          parserCursor = parserCursor parserState + 1,
          parserLastSpan = Just (tokenSpan token)
        }
      pure token

parseIdentifier :: Parser Identifier
parseIdentifier = peekToken >>= \case
  Just (Token (LexerToken.Identifier name) _ _) -> consumeToken >> pure name
  Just token -> throwError (unexpectedToken "<identifier>" token)
  Nothing -> throwError (unexpectedEOF "<identifier>")

expect :: TokenType -> Parser Token
expect expected = peekToken >>= \case
  Nothing -> throwError (unexpectedEOF (pretty expected))
  Just token@(Token actual _ _)
    | actual == expected -> consumeToken
    | otherwise -> throwError (unexpectedToken (pretty expected) token)

expectEOF :: Parser ()
expectEOF = peekToken >>= \case
  Nothing -> pure ()
  Just token -> throwError (expectedEOF token)

currentSpan :: Parser SourceSpan
currentSpan = peekToken >>= \case
  Just token -> pure (tokenSpan token)
  Nothing -> gets parserLastSpan >>= \case
    Just (SourceSpan _ end) -> pure (pointSpan end)
    Nothing -> error "currentSpan: parser has no source position"

withSpan :: Parser a -> Parser (a, SourceSpan)
withSpan parser = do
  SourceSpan start _ <- currentSpan
  value <- parser
  end <- gets parserLastSpan
  pure (value, maybe (pointSpan start) (SourceSpan start . spanEnd) end)
