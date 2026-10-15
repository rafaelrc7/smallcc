{-# LANGUAGE LambdaCase #-}

module Parser.Declarator
  ( parseDeclarator,
    parseTypeName,
    ParsedDeclarator (..),
  )
where

import           Control.Applicative (Alternative (..), many)
import           Data.Functor        (($>))
import           Language.C.Name     (Identifier)
import           Language.C.Type     (CType (..))
import qualified Lexer.Token         as Token
import           Parser.Core         (Parser, expect, parseIdentifier,
                                      peekToken)
import           Parser.Specifier    (parseTypeSpecifiers)

data Declarator
  = DeclaratorName Identifier
  | PointerDeclarator Declarator
  | FunctionDeclarator Declarator [(CType, Identifier)]

data ParsedDeclarator = ParsedDeclarator
  { declaratorName       :: Identifier
  , declaratorType       :: CType
  , declaratorParameters :: Maybe [Identifier]
  }

parseDeclarator :: CType -> Parser ParsedDeclarator
parseDeclarator baseType = toParsed <$> parseNamedDeclarator
  where
    toParsed declarator =
      let (name, typ) = applyDeclarator baseType declarator
      in ParsedDeclarator name typ (functionParameters declarator)

parseTypeName :: Parser CType
parseTypeName = do
  (baseType, _) <- parseTypeSpecifiers
  parseAbstractDeclarator baseType

parseNamedDeclarator :: Parser Declarator
parseNamedDeclarator = do
  pointers <- many (expect Token.Asterisk)
  direct <- parseDirectDeclarator
  pure (foldr (const PointerDeclarator) direct pointers)

parseDirectDeclarator :: Parser Declarator
parseDirectDeclarator = do
  direct <- peekToken >>= \case
    Just token | Token.tokenType token == Token.OpenParens ->
      expect Token.OpenParens *> parseNamedDeclarator <* expect Token.CloseParens
    _ -> DeclaratorName <$> parseIdentifier
  parseFunctionSuffix direct

parseFunctionSuffix :: Declarator -> Parser Declarator
parseFunctionSuffix declarator = peekToken >>= \case
  Just token | Token.tokenType token == Token.OpenParens -> do
    _ <- expect Token.OpenParens
    parameters <- parseParameters
    _ <- expect Token.CloseParens
    parseFunctionSuffix (FunctionDeclarator declarator parameters)
  _ -> pure declarator

parseParameters :: Parser [(CType, Identifier)]
parseParameters =
      (expect (Token.Keyword Token.Void) $> [])
  <|> ((:) <$> parseParameter <*> many (expect Token.Comma *> parseParameter))
  where
    parseParameter = do
      (baseType, _) <- parseTypeSpecifiers
      parsed <- parseDeclarator baseType
      pure (declaratorType parsed, declaratorName parsed)

parseAbstractDeclarator :: CType -> Parser CType
parseAbstractDeclarator baseType = do
  pointers <- many (expect Token.Asterisk)
  direct <- peekToken >>= \case
    Just token | Token.tokenType token == Token.OpenParens ->
      expect Token.OpenParens *> parseAbstractDeclarator baseType <* expect Token.CloseParens
    _ -> pure baseType
  pure (foldr (const PointerType) direct pointers)

applyDeclarator :: CType -> Declarator -> (Identifier, CType)
applyDeclarator typ declarator = case declarator of
  DeclaratorName name -> (name, typ)
  PointerDeclarator inner -> applyDeclarator (PointerType typ) inner
  FunctionDeclarator inner parameters ->
    applyDeclarator (FunctionType (map fst parameters) typ) inner

functionParameters :: Declarator -> Maybe [Identifier]
functionParameters declarator = case declarator of
  DeclaratorName _                -> Nothing
  PointerDeclarator inner         -> functionParameters inner
  FunctionDeclarator _ parameters -> Just (map snd parameters)
