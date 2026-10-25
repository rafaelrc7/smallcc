{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}

module Parser.Expression
  ( parseExpression,
  )
where

import           Control.Applicative  (Alternative (..), many)
import           Control.Monad.Except (throwError)
import           Data.Char            (ord)
import           Data.Functor         (($>))
import           Data.Int             (Int32, Int64)
import           Data.Maybe           (fromMaybe)
import           Data.Word            (Word32, Word64)
import           Language.C.Constant  (CFloatingConstant (..),
                                       CIntegerConstant (..), Constant (..))
import           Language.C.Source    (SourceSpan (..))
import           Language.C.Syntax    (AssignmentOperator (..),
                                       Associativity (LeftAssociative, RightAssociative),
                                       BinaryOperator (..), Exp (..),
                                       Precedence (Precedence),
                                       UnaryAssignmentOperator (PostDecrement, PostIncrement, PreDecrement, PreIncrement),
                                       UnaryOperator (AddressOf, Complement, Dereference, Negate, Not, UnaryAssignmentOperator),
                                       precedence)
import qualified Language.C.Type      as C
import           Lexer.Token          (Token (..), TokenType, tokenSpan,
                                       tokenType)
import qualified Lexer.Token          as Token
import           Numeric.Natural      (Natural)
import           Parser.Core          (Parser, consumeToken, expect,
                                       parseIdentifier, peekToken, peekTokens,
                                       withSpan)
import           Parser.Declarator    (parseTypeName)
import           Parser.Error         (ParserErrorKind (IntegerConstantOutOfRange),
                                       parserDiagnostic, unexpectedEOF,
                                       unexpectedToken)
import           Parser.Phase         (ParsedNode (..), ParserPhase)

parseExpression :: Parser (Exp ParserPhase)
parseExpression = parseAssignmentExpression

parseAssignmentExpression :: Parser (Exp ParserPhase)
parseAssignmentExpression = do
  left <- parseConditionalExpression
  peekAssignmentOperator >>= \case
    Nothing -> pure left
    Just operator -> do
      _ <- consumeToken
      right <- parseAssignmentExpression
      pure (Assignment (ParsedNode (expressionSpan left `through` expressionSpan right)) left operator right)

parseConditionalExpression :: Parser (Exp ParserPhase)
parseConditionalExpression = do
  condition <- parseBinaryExpression
  peekToken >>= \case
    Just token | tokenType token == Token.QuestionMark -> do
      _ <- consumeToken
      consequent <- parseExpression
      _ <- expect Token.Colon
      alternative <- parseConditionalExpression
      pure (Conditional (ParsedNode (expressionSpan condition `through` expressionSpan alternative)) condition consequent alternative)
    _ -> pure condition

parseBinaryExpression :: Parser (Exp ParserPhase)
parseBinaryExpression = climb 0
  where
    climb :: Natural -> Parser (Exp ParserPhase)
    climb minimumPrecedence = do
      left <- parseCastExpression
      continue minimumPrecedence left

    continue minimumPrecedence left = do
      peekBinaryOperator >>= \case
        Nothing -> pure left
        Just operator -> do
          let Precedence associativity operatorPrecedence = precedence operator
          if operatorPrecedence < minimumPrecedence
            then pure left
            else do
              _ <- consumeToken
              right <- climb (case associativity of LeftAssociative -> operatorPrecedence + 1; RightAssociative -> operatorPrecedence)
              let span' = expressionSpan left `through` expressionSpan right
              continue minimumPrecedence (Binary (ParsedNode span') operator left right)

parseUnaryExpression :: Parser (Exp ParserPhase)
parseUnaryExpression = peekToken >>= \case
  Just token -> case tokenType token of
    Token.Keyword Token.SizeOf -> parseSizeOf
    Token.Decrement  -> prefix (UnaryAssignmentOperator PreDecrement) parseUnaryExpression
    Token.Increment  -> prefix (UnaryAssignmentOperator PreIncrement) parseUnaryExpression
    Token.Minus      -> prefix Negate parseCastExpression
    Token.Complement -> prefix Complement parseCastExpression
    Token.Not        -> prefix Not parseCastExpression
    Token.BitAnd     -> prefix AddressOf parseCastExpression
    Token.Asterisk   -> prefix Dereference parseCastExpression
    _                -> parsePostfixExpression
  Nothing -> parsePostfixExpression
  where
    prefix operator operandParser = do
      (operand, span') <- withSpan (consumeToken *> operandParser )
      pure (Unary (ParsedNode span') operator operand)

parseSizeOf :: Parser (Exp ParserPhase)
parseSizeOf = do
  (operand, span') <- withSpan $ do
    _ <- expect (Token.Keyword Token.SizeOf)
    peekTokens >>= \case
      opening : next : _
        | tokenType opening == Token.OpenParens
        , isTypeSpecifier (tokenType next) -> do
            _ <- consumeToken
            typ <- parseTypeName <* expect Token.CloseParens
            pure (Left typ)
      _ -> Right <$> parseUnaryExpression
  pure (either (SizeOfType (ParsedNode span')) (SizeOf (ParsedNode span')) operand)

isTypeSpecifier :: TokenType -> Bool
isTypeSpecifier token = token `elem`
  [ Token.Keyword Token.Signed
  , Token.Keyword Token.Unsigned
  , Token.Keyword Token.Int
  , Token.Keyword Token.Long
  , Token.Keyword Token.Double
  , Token.Keyword Token.Char
  , Token.Keyword Token.Void
  , Token.Keyword Token.Struct
  , Token.Keyword Token.Union
  ]

parseCastExpression :: Parser (Exp ParserPhase)
parseCastExpression = peekTokens >>= \case
  opening : next : _
    | tokenType opening == Token.OpenParens
    , isTypeSpecifier (tokenType next) -> do
            ((typ, operand), span') <- withSpan $ do
              _ <- expect Token.OpenParens
              typ <- parseTypeName
              _ <- expect Token.CloseParens
              operand <- parseCastExpression
              pure (typ, operand)
            pure (Cast (ParsedNode span') typ operand)
  _ -> parseUnaryExpression

parsePostfixExpression :: Parser (Exp ParserPhase)
parsePostfixExpression = parsePrimaryExpression >>= consumePostfix
  where
    consumePostfix expression = peekToken >>= \case
      Just token | tokenType token `elem` [Token.Dot, Token.Arrow] -> do
        _ <- consumeToken
        (member, span') <- withSpan parseIdentifier
        let annotation = ParsedNode (expressionSpan expression `through` span')
        consumePostfix (if tokenType token == Token.Dot then Dot annotation expression member else Arrow annotation expression member)
      Just token | tokenType token == Token.OpenBracket -> do
        _ <- consumeToken
        index <- parseExpression
        close <- expect Token.CloseBracket
        consumePostfix (Subscript (ParsedNode (expressionSpan expression `through` tokenSpan close)) expression index)
      Just token | tokenType token == Token.Decrement -> postfix PostDecrement expression
      Just token | tokenType token == Token.Increment -> postfix PostIncrement expression
      _ -> pure expression
    postfix operator expression = do
      token <- consumeToken
      consumePostfix (Unary (ParsedNode (expressionSpan expression `through` tokenSpan token)) (UnaryAssignmentOperator operator) expression)

parsePrimaryExpression :: Parser (Exp ParserPhase)
parsePrimaryExpression = peekToken >>= \case
  Just (Token (Token.Identifier _) _ _) -> parseNameExpression
  Just (Token (Token.IntegerConstant _ _) _ _) -> parseConstant
  Just (Token (Token.FloatingPointConstant _) _ _) -> parseConstant
  Just (Token (Token.CharacterConstant _) _ _) -> parseConstant
  Just (Token (Token.String _) _ _) -> parseStringLiteral
  _ -> expect Token.OpenParens *> parseExpression <* expect Token.CloseParens
  where
    parseNameExpression = do
      ((name, arguments), span') <- withSpan $ do
        name <- parseIdentifier
        arguments <- peekToken >>= \case
          Just token | tokenType token == Token.OpenParens -> do
            _ <- consumeToken
            values <- parseArguments
            _ <- expect Token.CloseParens
            pure (Just values)
          _ -> pure Nothing
        pure (name, arguments)
      pure $ case arguments of
        Just values -> FunctionCall (ParsedNode span') name values
        Nothing     -> Var (ParsedNode span') name

    parseArguments = peekToken >>= \case
      Just token | tokenType token == Token.CloseParens -> pure []
      _ -> (:) <$> parseExpression <*> many (expect Token.Comma *> parseExpression)

    parseConstant = do
      (constant, span') <- withSpan $ peekToken >>= \case
        Just token@(Token (Token.IntegerConstant value suffix) _ _) ->
          parseIntegerConstant (tokenSpan token) value suffix
        Just token@(Token (Token.FloatingPointConstant value) _ _) ->
          parseFloatingConstant (tokenSpan token) value
        Just (Token (Token.CharacterConstant value) _ _) ->
          consumeToken $> IntegerConstant (CInt (fromIntegral (ord value)))
        Just token ->
          throwError (unexpectedToken "<constant>" token)

        Nothing ->
          throwError (unexpectedEOF "<constant>")
      pure (Constant (ParsedNode span') constant)
      where
        parseIntegerConstant :: SourceSpan -> Integer -> Token.IntegerConstantSuffix -> Parser Constant
        parseIntegerConstant constantSpan value suffix =
          case classifyIntegerConstant value suffix of
            Just constant ->
              consumeToken $> constant
            Nothing ->
              throwError $
                parserDiagnostic
                  (Just constantSpan)
                  (IntegerConstantOutOfRange value)

        parseFloatingConstant :: SourceSpan -> Double -> Parser Constant
        parseFloatingConstant _ value =
          consumeToken $> FloatingConstant (CDouble value)

    parseStringLiteral :: Parser (Exp ParserPhase)
    parseStringLiteral = do
      (value, span') <- withSpan strings
      pure (StringLiteral (ParsedNode span') value)
      where
        strings = peekToken >>= \case
          Just (Token (Token.String value) _ _) -> do
            _ <- consumeToken
            (value <>) <$> strings
          _ -> pure ""

classifyIntegerConstant :: Integer -> Token.IntegerConstantSuffix -> Maybe Constant
classifyIntegerConstant value (Token.IntegerConstantSuffix signedness rank) =
  case (actualSignedness, actualRank) of
    (C.Signed, C.IntRank)
      | fitsInt   -> Just $ IntegerConstant (CInt (fromInteger value))
      | fitsLong  -> Just $ IntegerConstant (CLong (fromInteger value))
      | otherwise -> Nothing

    (C.Unsigned, C.IntRank)
      | fitsUInt  -> Just $ IntegerConstant (CUInt (fromInteger value))
      | fitsULong -> Just $ IntegerConstant (CULong (fromInteger value))
      | otherwise -> Nothing

    (C.Signed, C.LongRank)
      | fitsLong  -> Just $ IntegerConstant (CLong (fromInteger value))
      | otherwise -> Nothing

    (C.Unsigned, C.LongRank)
      | fitsULong -> Just $ IntegerConstant (CULong (fromInteger value))
      | otherwise -> Nothing
  where
    actualSignedness = fromMaybe C.Signed signedness
    actualRank = fromMaybe C.IntRank rank

    fitsInt   = value <= toInteger (maxBound :: Int32)
    fitsUInt  = value <= toInteger (maxBound :: Word32)
    fitsLong  = value <= toInteger (maxBound :: Int64)
    fitsULong = value <= toInteger (maxBound :: Word64)

peekBinaryOperator :: Parser (Maybe BinaryOperator)
peekBinaryOperator = fmap (>>= binaryOperatorFor . tokenType) peekToken

binaryOperatorFor :: TokenType -> Maybe BinaryOperator
binaryOperatorFor token = lookup token
  [ (Token.Or, Or), (Token.And, And), (Token.BitOr, BitOr), (Token.BitXOR, BitXOR),
    (Token.BitAnd, BitAnd), (Token.EqualsTo, EqualsTo), (Token.NotEqualsTo, NotEqualsTo),
    (Token.Less, Less), (Token.LessOrEqual, LessOrEqual), (Token.Greater, Greater),
    (Token.GreaterOrEqual, GreaterOrEqual), (Token.BitShiftLeft, BitShiftLeft),
    (Token.BitShiftRight, BitShiftRight), (Token.Plus, Add), (Token.Minus, Subtract),
    (Token.Asterisk, Multiply), (Token.ForwardSlash, Divide), (Token.Percent, Remainder) ]

peekAssignmentOperator :: Parser (Maybe AssignmentOperator)
peekAssignmentOperator = fmap (>>= assignmentOperatorFor . tokenType) peekToken

assignmentOperatorFor :: TokenType -> Maybe AssignmentOperator
assignmentOperatorFor token = lookup token
  [ (Token.Equals, Assign), (Token.IncAssign, AddAssign), (Token.DecAssign, SubAssign),
    (Token.MulAssign, MulAssign), (Token.DivAssign, DivAssign), (Token.ModAssign, RemAssign),
    (Token.BitAndAssign, BitAndAssign), (Token.BitOrAssign, BitOrAssign),
    (Token.BitXORAssign, BitXORAssign), (Token.BitShiftLeftAssign, BitShiftLeftAssign),
    (Token.BitShiftRightAssign, BitShiftRightAssign) ]

expressionSpan :: Exp ParserPhase -> SourceSpan
expressionSpan (Constant annotation _)        = parsedNodeSpan annotation
expressionSpan (Var annotation _)             = parsedNodeSpan annotation
expressionSpan (Unary annotation _ _)         = parsedNodeSpan annotation
expressionSpan (Binary annotation _ _ _)      = parsedNodeSpan annotation
expressionSpan (Assignment annotation _ _ _)  = parsedNodeSpan annotation
expressionSpan (Conditional annotation _ _ _) = parsedNodeSpan annotation
expressionSpan (FunctionCall annotation _ _)  = parsedNodeSpan annotation
expressionSpan (Cast annotation _ _)          = parsedNodeSpan annotation
expressionSpan (Subscript annotation _ _)     = parsedNodeSpan annotation
expressionSpan (StringLiteral annotation _)   = parsedNodeSpan annotation
expressionSpan (SizeOf annotation _)          = parsedNodeSpan annotation
expressionSpan (SizeOfType annotation _)      = parsedNodeSpan annotation
expressionSpan (Dot annotation _ _)           = parsedNodeSpan annotation
expressionSpan (Arrow annotation _ _)         = parsedNodeSpan annotation

through :: SourceSpan -> SourceSpan -> SourceSpan
through (SourceSpan start _) (SourceSpan _ end) = SourceSpan start end
