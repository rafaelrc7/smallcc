{-# LANGUAGE LambdaCase #-}

module Parser.Grammar (parseProgram) where

import           Control.Applicative (Alternative (..), many)
import           Data.Functor        (($>))
import           Language.C.Name     (Identifier)
import           Language.C.Syntax   (Block (..), BlockItem (..),
                                      Declaration (..), Exp, ForInit (..),
                                      FunctionDeclaration (FunctionDeclaration),
                                      Label (..), Program (..), Statement (..),
                                      UnlabeledStatement (..),
                                      VarDeclaration (VarDeclaration))
import           Language.C.Type     (CType (..))
import           Lexer.Token         (Token (..), TokenType, tokenType)
import qualified Lexer.Token         as Token
import           Parser.Core         (Parser, consumeToken, expect, expectEOF,
                                      peekToken, peekTokens, withSpan)
import           Parser.Expression   (parseExpression, parseIdentifier)
import           Parser.Phase        (ParsedDeclaration (..), ParsedNode (..),
                                      ParserPhase)
import           Parser.Specifier    (parseDeclarationSpecifiers,
                                      parseTypeSpecifiers)

parseProgram :: Parser (Program ParserPhase)
parseProgram = Program <$> parseDeclarations <* expectEOF
  where
    parseDeclarations = peekToken >>= \case
      Nothing -> pure []
      Just _ -> (:) <$> parseDeclaration <*> parseDeclarations

parseDeclaration :: Parser (Declaration ParserPhase)
parseDeclaration = do
  ((typ, storageClass, name, declaration), span') <- withSpan $ do
    (typ, storageClass, _) <- parseDeclarationSpecifiers
    name <- parseIdentifier
    declaration <- peekToken >>= \case
      Just token | tokenType token == Token.OpenParens -> Left <$> parseFunctionRest
      _ -> Right <$> parseVariableRest
    pure (typ, storageClass, name, declaration)
  pure $ case declaration of
    Left (params, body) ->
      let (paramTypes, paramNames) = unzip params
          funType = FunctionType paramTypes typ
      in
        FunDecl
          (FunctionDeclaration
            (ParsedDeclaration span' funType)
            name
            paramNames
            body
            storageClass)

    Right initialiser ->
      VarDecl
        (VarDeclaration
          (ParsedDeclaration span' typ)
          name
          initialiser
          storageClass)

parseFunctionRest :: Parser ([(CType, Identifier)], Maybe (Block ParserPhase))
parseFunctionRest = do
  _ <- expect Token.OpenParens
  params <- parseParameters
  _ <- expect Token.CloseParens
  body <- peekToken >>= \case
    Just token | tokenType token == Token.Semicolon -> consumeToken $> Nothing
    _ -> Just <$> parseBlock
  pure (params, body)
  where
    parseParameters :: Parser [(CType, Identifier)]
    parseParameters =
      (expect (Token.Keyword Token.Void) $> [])
        <|> ((:) <$> parseParameter <*> many (expect Token.Comma *> parseParameter))

    parseParameter :: Parser (CType, Identifier)
    parseParameter = do
      (typ, _span) <- parseTypeSpecifiers
      name <- parseIdentifier
      return (typ, name)

parseVariableRest :: Parser (Maybe (Exp ParserPhase))
parseVariableRest = do
  initialiser <- peekToken >>= \case
    Just token | tokenType token == Token.Equals -> consumeToken *> (Just <$> parseExpression)
    _ -> pure Nothing
  initialiser <$ expect Token.Semicolon

parseBlock :: Parser (Block ParserPhase)
parseBlock = expect Token.OpenBrace *> (Block <$> items) <* expect Token.CloseBrace
  where
    items = peekToken >>= \case
      Nothing -> expect Token.CloseBrace $> []
      Just token | tokenType token == Token.CloseBrace -> pure []
      Just _ -> (:) <$> parseBlockItem <*> items

parseBlockItem :: Parser (BlockItem ParserPhase)
parseBlockItem = startsDeclaration >>= \case
  True -> BlockDeclaration <$> parseDeclaration
  False -> BlockStatement <$> parseStatement

startsDeclaration :: Parser Bool
startsDeclaration = peekToken >>= \case
  Just (Token (Token.Keyword keyword) _ _)
    -> pure
        (keyword `elem`
          [ Token.Signed
          , Token.Unsigned
          , Token.Int
          , Token.Long
          , Token.Double
          , Token.Static
          , Token.Extern
          ])
  _ -> pure False

parseStatement :: Parser (Statement ParserPhase)
parseStatement = isLabeled >>= \case
  True -> parseLabeledStatement
  False -> UnlabeledStatement <$> parseUnlabeledStatement
  where
    parseLabeledStatement = LabeledStatement <$> parseLabel <*> parseStatement
    isLabeled = peekTokens >>= \case
      Token (Token.Keyword Token.Case) _ _ : _ -> pure True
      Token (Token.Keyword Token.Default) _ _ : _ -> pure True
      Token (Token.Identifier _) _ _ : Token Token.Colon _ _ : _ -> pure True
      _ -> pure False

parseUnlabeledStatement :: Parser (UnlabeledStatement ParserPhase)
parseUnlabeledStatement = peekToken >>= \case
  Just token -> case tokenType token of
    Token.Semicolon -> locatedUnit (expect Token.Semicolon) Null
    Token.Keyword Token.Return -> located (expect (Token.Keyword Token.Return) *> parseExpression <* expect Token.Semicolon) Return
    Token.Keyword Token.If -> parseIf
    Token.Keyword Token.Goto -> located (expect (Token.Keyword Token.Goto) *> parseIdentifier <* expect Token.Semicolon) Goto
    Token.Keyword Token.Break -> locatedUnit (expect (Token.Keyword Token.Break) <* expect Token.Semicolon) Break
    Token.Keyword Token.Continue -> locatedUnit (expect (Token.Keyword Token.Continue) <* expect Token.Semicolon) Continue
    Token.Keyword Token.While -> parseWhile
    Token.Keyword Token.Do -> parseDoWhile
    Token.Keyword Token.For -> parseFor
    Token.Keyword Token.Switch -> parseSwitch
    Token.OpenBrace -> located parseBlock Compound
    _ -> located (parseExpression <* expect Token.Semicolon) Expression
  Nothing -> expect Token.Semicolon $> error "unreachable"
  where
    located parser constructor = do
      (value, span') <- withSpan parser
      pure (constructor (ParsedNode span') value)

    locatedUnit parser constructor = do
      (_, span') <- withSpan parser
      pure (constructor (ParsedNode span'))

    parseParenthesizedExpression = expect Token.OpenParens *> parseExpression <* expect Token.CloseParens

    parseIf = do
      ((condition, consequent, alternative), span') <- withSpan $ do
        _ <- expect (Token.Keyword Token.If)
        condition <- parseParenthesizedExpression
        consequent <- parseStatement
        alternative <- peekToken >>= \case
          Just token | tokenType token == Token.Keyword Token.Else -> consumeToken *> (Just <$> parseStatement)
          _ -> pure Nothing
        pure (condition, consequent, alternative)
      pure (If (ParsedNode span') condition consequent alternative)

    parseWhile = do
      ((condition, body), span') <- withSpan $ (,) <$> (expect (Token.Keyword Token.While) *> parseParenthesizedExpression) <*> parseStatement
      pure (While (ParsedNode span') condition body)

    parseDoWhile = do
      ((body, condition), span') <- withSpan $ do
        body <- expect (Token.Keyword Token.Do) *> parseStatement
        condition <- expect (Token.Keyword Token.While) *> parseParenthesizedExpression
        _ <- expect Token.Semicolon
        pure (body, condition)
      pure (DoWhile (ParsedNode span') body condition)

    parseFor = do
      ((initial, condition, post, body), span') <- withSpan $ do
        _ <- expect (Token.Keyword Token.For)
        _ <- expect Token.OpenParens
        initial <- parseForInit
        condition <- optionalBefore Token.Semicolon parseExpression <* expect Token.Semicolon
        post <- optionalBefore Token.CloseParens parseExpression <* expect Token.CloseParens
        body <- parseStatement
        pure (initial, condition, post, body)
      pure (For (ParsedNode span') initial condition post body)

    parseSwitch = do
      ((expression, body), span') <- withSpan $ (,) <$> (expect (Token.Keyword Token.Switch) *> parseParenthesizedExpression) <*> parseStatement
      pure (Switch (ParsedNode span') expression body)

parseForInit :: Parser (ForInit ParserPhase)
parseForInit = startsDeclaration >>= \case
  True -> parseDeclaration >>= \case
    VarDecl declaration -> pure (InitDecl declaration)
    FunDecl _ -> empty
  False -> InitExp <$> optionalBefore Token.Semicolon parseExpression <* expect Token.Semicolon

parseLabel :: Parser (Label ParserPhase)
parseLabel = peekToken >>= \case
  Just (Token (Token.Keyword Token.Case) _ _) -> do
    ((_, expression), span') <- withSpan ((,) <$> expect (Token.Keyword Token.Case) <*> parseExpression <* expect Token.Colon)
    pure (Case (ParsedNode span') expression)
  Just (Token (Token.Keyword Token.Default) _ _) -> do
    (_, span') <- withSpan (expect (Token.Keyword Token.Default) <* expect Token.Colon)
    pure (Default (ParsedNode span'))
  _ -> do
    (name, span') <- withSpan (parseIdentifier <* expect Token.Colon)
    pure (Label (ParsedNode span') name)

optionalBefore :: TokenType -> Parser a -> Parser (Maybe a)
optionalBefore expected parser = peekToken >>= \case
  Just token | tokenType token == expected -> pure Nothing
  _ -> Just <$> parser
