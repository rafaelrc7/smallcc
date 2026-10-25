{-# LANGUAGE LambdaCase #-}

module Parser.Grammar (parseProgram) where

import           Control.Applicative (Alternative (..))
import           Data.Functor        (($>))
import           Language.C.Name     (TagName (..), identifierText)
import           Language.C.Syntax   (AggregateDeclaration (..), Block (..),
                                      BlockItem (..), Declaration (..),
                                      ForInit (..),
                                      FunctionDeclaration (FunctionDeclaration),
                                      Initializer (..), Label (..),
                                      MemberDeclaration (..), Program (..),
                                      Statement (..), UnlabeledStatement (..),
                                      VarDeclaration (VarDeclaration))
import           Language.C.Type     (AggregateKind (..), CType (..))
import           Lexer.Token         (Token (..), TokenType, tokenType)
import qualified Lexer.Token         as Token
import           Parser.Core         (Parser, consumeToken, expect, expectEOF,
                                      parseIdentifier, peekToken, peekTokens,
                                      withSpan)
import           Parser.Declarator   (ParsedDeclarator (..), parseDeclarator)
import           Parser.Expression   (parseExpression)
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
parseDeclaration = peekTokens >>= \case
  Token (Token.Keyword keyword) _ _ : Token (Token.Identifier _) _ _ : next : _
    | keyword `elem` [Token.Struct, Token.Union]
    , tokenType next `elem` [Token.OpenBrace, Token.Semicolon] -> AggregateDecl <$> parseAggregateDeclaration
  _ -> parseObjectDeclaration

parseAggregateDeclaration :: Parser (AggregateDeclaration ParserPhase)
parseAggregateDeclaration = do
  ((kind, tag, members), span') <- withSpan $ do
    keyword <- consumeToken
    let kind = if tokenType keyword == Token.Keyword Token.Struct then StructureKind else UnionKind
    tag <- TagName . identifierText <$> parseIdentifier
    members <- peekToken >>= \case
      Just token | tokenType token == Token.OpenBrace -> do
        _ <- consumeToken
        first <- parseMember
        rest <- moreMembers
        _ <- expect Token.CloseBrace
        pure (first : rest)
      _ -> pure []
    _ <- expect Token.Semicolon
    pure (kind, tag, members)
  pure (AggregateDeclaration (ParsedNode span') kind tag members)
  where
    parseMember = do
      ((name, typ), span') <- withSpan $ do
        (base, _) <- parseTypeSpecifiers
        parsed <- parseDeclarator base
        case declaratorType parsed of
          FunctionType {} -> empty
          typ | invalidDeclaratorType typ -> empty
          typ -> do
            _ <- expect Token.Semicolon
            pure (declaratorName parsed, typ)
      pure (MemberDeclaration (ParsedNode span') name typ)
    moreMembers = peekToken >>= \case
      Just token | tokenType token == Token.CloseBrace -> pure []
      _ -> (:) <$> parseMember <*> moreMembers

parseObjectDeclaration :: Parser (Declaration ParserPhase)
parseObjectDeclaration = do
  ((storageClass, declarator), span') <- withSpan $ do
    (baseType, storageClass, _) <- parseDeclarationSpecifiers
    declarator <- parseDeclarator baseType
    pure (storageClass, declarator)
  case declaratorType declarator of
    typ | invalidDeclaratorType typ -> empty
    funType@FunctionType {} -> do
      body <- peekToken >>= \case
        Just token | tokenType token == Token.Semicolon -> consumeToken $> Nothing
        _ -> Just <$> parseBlock
      parameters <- maybe empty pure (declaratorParameters declarator)
      pure $ FunDecl (FunctionDeclaration (ParsedDeclaration span' funType)
        (declaratorName declarator) parameters body storageClass)
    typ -> do
      initialiser <- parseVariableRest
      pure $ VarDecl (VarDeclaration (ParsedDeclaration span' typ)
        (declaratorName declarator) initialiser storageClass)

invalidDeclaratorType :: CType -> Bool
invalidDeclaratorType typ = case typ of
  FunctionType _ result -> case result of
    FunctionType {} -> True
    ArrayType {}    -> True
    _               -> False
  ArrayType element _ -> case element of
    FunctionType {} -> True
    _               -> False
  _ -> False

parseVariableRest :: Parser (Maybe (Initializer ParserPhase))
parseVariableRest = do
  initialiser <- peekToken >>= \case
    Just token | tokenType token == Token.Equals -> consumeToken *> (Just <$> parseInitializer)
    _ -> pure Nothing
  initialiser <$ expect Token.Semicolon

parseInitializer :: Parser (Initializer ParserPhase)
parseInitializer = peekToken >>= \case
  Just token | tokenType token == Token.OpenBrace -> do
    _ <- expect Token.OpenBrace
    initialisers <- (:) <$> parseInitializer <*> manyInitializers
    _ <- optionalBefore Token.CloseBrace (expect Token.Comma)
    _ <- expect Token.CloseBrace
    pure (CompoundInitializer initialisers)
  _ -> SingleInitializer <$> parseExpression
  where
    manyInitializers = do
      separator <- optionalBefore Token.CloseBrace (expect Token.Comma)
      case separator of
        Nothing -> pure []
        Just _ -> peekToken >>= \case
          Just token | tokenType token == Token.CloseBrace -> pure []
          _ -> (:) <$> parseInitializer <*> manyInitializers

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
          , Token.Char
          , Token.Void
          , Token.Struct
          , Token.Union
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
    Token.Keyword Token.Return -> located (expect (Token.Keyword Token.Return) *> optionalBefore Token.Semicolon parseExpression <* expect Token.Semicolon) Return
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
    AggregateDecl _ -> empty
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
