{-# LANGUAGE LambdaCase #-}

module Parser.Declarator
  ( parseDeclarator,
    parseTypeName,
    ParsedDeclarator (..),
  )
where

import           Control.Applicative  (Alternative (..), many)
import           Control.Monad        (guard)
import           Control.Monad.Except (throwError)
import           Data.Char            (ord)
import           Data.Functor         (($>))
import           Language.C.Name      (Identifier)
import           Language.C.Type      (CType (..))
import qualified Lexer.Token          as Token
import           Parser.Core          (Parser, consumeToken, expect,
                                       parseIdentifier, peekToken, peekTokens,
                                       withSpan)
import           Parser.Error         (ParserErrorKind (..), parserDiagnostic)
import           Parser.Specifier     (parseTypeSpecifiers)

data Declarator
  = DeclaratorName Identifier
  | PointerDeclarator Declarator
  | FunctionDeclarator Declarator [(CType, Identifier)]
  | ArrayDeclarator Declarator Integer

data AbstractDeclarator
  = AbstractIdentity
  | AbstractPointer AbstractDeclarator
  | AbstractArray AbstractDeclarator Integer

data ParsedDeclarator = ParsedDeclarator
  { declaratorName       :: Identifier
  , declaratorType       :: CType
  , declaratorParameters :: Maybe [Identifier]
  }

parseDeclarator :: CType -> Parser ParsedDeclarator
parseDeclarator baseType = do
  (declarator, span') <- withSpan parseNamedDeclarator
  case applyDeclarator baseType declarator of
    Nothing -> throwError (parserDiagnostic (Just span') InvalidDeclarator)
    Just (name, typ) ->
      pure (ParsedDeclarator name typ (functionParameters declarator))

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
  parseSuffix direct

parseSuffix :: Declarator -> Parser Declarator
parseSuffix declarator = peekToken >>= \case
  Just token | Token.tokenType token == Token.OpenParens -> do
    _ <- expect Token.OpenParens
    parameters <- parseParameters
    _ <- expect Token.CloseParens
    parseSuffix (FunctionDeclarator declarator parameters)
  Just token | Token.tokenType token == Token.OpenBracket -> do
    _ <- expect Token.OpenBracket
    arrayLength <- parseArrayLength
    _ <- expect Token.CloseBracket
    parseSuffix (ArrayDeclarator declarator arrayLength)
  _ -> pure declarator

parseParameters :: Parser [(CType, Identifier)]
parseParameters = peekTokens >>= \case
  first : second : _
    | Token.tokenType first == Token.Keyword Token.Void
    , Token.tokenType second == Token.CloseParens -> consumeToken $> []
  _ -> (:) <$> parseParameter <*> many (expect Token.Comma *> parseParameter)
  where
    parseParameter = do
      (baseType, _) <- parseTypeSpecifiers
      parsed <- parseDeclarator baseType
      pure (declaratorType parsed, declaratorName parsed)

parseArrayLength :: Parser Integer
parseArrayLength = peekToken >>= \case
  Just (Token.Token (Token.IntegerConstant arrayLength _) _ _) | arrayLength > 0 -> do
    _ <- consumeToken
    pure arrayLength
  Just (Token.Token (Token.CharacterConstant character) _ _) -> do
    _ <- consumeToken
    pure (toInteger (ord character))
  _ -> empty

parseAbstractDeclarator :: CType -> Parser CType
parseAbstractDeclarator baseType = applyAbstractDeclarator baseType <$> parseAbstract

parseAbstract :: Parser AbstractDeclarator
parseAbstract = do
  pointers <- many (expect Token.Asterisk)
  direct <- peekToken >>= \case
    Just token | Token.tokenType token == Token.OpenParens -> do
      (inner, span') <- withSpan
        (expect Token.OpenParens *> parseAbstract <* expect Token.CloseParens)
      case inner of
        AbstractIdentity -> throwError (parserDiagnostic (Just span') InvalidAbstractDeclarator)
        _ -> pure inner
    _ -> pure AbstractIdentity
  suffixed <- parseAbstractSuffix direct
  pure (foldr (const AbstractPointer) suffixed pointers)

parseAbstractSuffix :: AbstractDeclarator -> Parser AbstractDeclarator
parseAbstractSuffix declarator = peekToken >>= \case
  Just token | Token.tokenType token == Token.OpenBracket -> do
    _ <- expect Token.OpenBracket
    arrayLength <- parseArrayLength
    _ <- expect Token.CloseBracket
    parseAbstractSuffix (AbstractArray declarator arrayLength)
  _ -> pure declarator

applyAbstractDeclarator :: CType -> AbstractDeclarator -> CType
applyAbstractDeclarator typ declarator = case declarator of
  AbstractIdentity -> typ
  AbstractPointer inner -> applyAbstractDeclarator (PointerType typ) inner
  AbstractArray inner arrayLength -> applyAbstractDeclarator (ArrayType typ arrayLength) inner

applyDeclarator :: CType -> Declarator -> Maybe (Identifier, CType)
applyDeclarator typ declarator = case declarator of
  DeclaratorName name -> Just (name, typ)
  PointerDeclarator inner -> applyDeclarator (PointerType typ) inner
  FunctionDeclarator (DeclaratorName name) parameters -> do
    guard (validReturnType typ && all (not . isFunctionType . fst) parameters)
    pure (name, FunctionType (map fst parameters) typ)
  FunctionDeclarator _ _ -> Nothing
  ArrayDeclarator inner arrayLength ->
    applyDeclarator (ArrayType typ arrayLength) inner
  where
    validReturnType ArrayType {} = False
    validReturnType result       = not (isFunctionType result)

    isFunctionType FunctionType {} = True
    isFunctionType _               = False

functionParameters :: Declarator -> Maybe [Identifier]
functionParameters declarator = case declarator of
  DeclaratorName _                -> Nothing
  PointerDeclarator inner         -> functionParameters inner
  FunctionDeclarator _ parameters -> Just (map snd parameters)
  ArrayDeclarator inner _         -> functionParameters inner
