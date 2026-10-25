{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}

module Lexer.Scanner where

import           Control.Monad        (void, when)
import           Control.Monad.Except (ExceptT, MonadError (throwError),
                                       handleError)
import           Control.Monad.State  (MonadState (get, put), State, modify)
import           Data.Char            (isAlpha, isDigit, isSpace)
import           Data.Functor         ((<&>))
import           Data.Int             (Int64)
import           Data.Maybe           (isJust)
import           Data.Text            (Text)
import qualified Data.Text            as T
import qualified Data.Text.Lazy       as L
import qualified Data.Text.Read       as T
import qualified Language.C.Name
import           Language.C.Source    (SourcePosition (..))
import qualified Language.C.Type      as C
import           Lexer.Error          (LexerError (..), LexerErrorType (..))
import           Lexer.Token          (IntegerConstantSuffix (..), Lexeme,
                                       Token (..), TokenType (..), scanKeyword)
import           Text.Read            (readMaybe)

type Buffer = L.Text

data CurrentLexeme = CurrentLexeme Lexeme SourcePosition
  deriving (Show)

data RemainingBuffer = RemainingBuffer Buffer SourcePosition
  deriving (Show)

data LexerState = LexerState RemainingBuffer CurrentLexeme
  deriving (Show)

type LexerMonad a = ExceptT LexerError (State LexerState) a -- WriterT ?

resetLexeme :: LexerState -> LexerState
resetLexeme (LexerState rb@(RemainingBuffer _ loc) _) = LexerState rb (CurrentLexeme T.empty loc)

catchST :: (LexerError -> LexerMonad a) -> LexerMonad a -> LexerMonad a
catchST handler action = get >>= \st -> handleError (\e -> put st >> handler e) action

ret :: TokenType -> LexerMonad Token
ret tok = get >>= \(LexerState _ (CurrentLexeme l lloc)) -> return $ Token tok l lloc

err :: LexerErrorType -> LexerMonad a
err e = get >>= \(LexerState _ (CurrentLexeme l lloc)) -> throwError $ LexerError e l lloc

expect :: Char -> LexerMonad ()
expect s =
  consumeSymbol >>= \case
    Nothing -> err $ UnexpectedSymbol s Nothing
    Just s'
      | s' == s -> return ()
      | otherwise -> err $ UnexpectedSymbol s (Just s')

nextCol :: SourcePosition -> SourcePosition
nextCol position = position {sourceColumn = succ (sourceColumn position)}

nextLine :: SourcePosition -> SourcePosition
nextLine position = position {sourceLine = succ (sourceLine position), sourceColumn = 1}

setLine :: SourcePosition -> Int64 -> SourcePosition
setLine position line = position {sourceLine = line}

setSourceName :: SourcePosition -> Text -> SourcePosition
setSourceName position name = position {sourceName = Just name}

nextToken :: LexerMonad Token
nextToken = modify resetLexeme >> scanToken

scanToken :: LexerMonad Token
scanToken =
  peekSymbol >>= \case
    Nothing -> err ReachedEOF
    Just '"' -> scanString
    Just '\'' -> scanCharacter
    Just '#' -> scanLineMarker >> nextToken
    Just '(' -> consumeSymbol >> ret OpenParens
    Just ')' -> consumeSymbol >> ret CloseParens
    Just '{' -> consumeSymbol >> ret OpenBrace
    Just '}' -> consumeSymbol >> ret CloseBrace
    Just '[' -> consumeSymbol >> ret OpenBracket
    Just ']' -> consumeSymbol >> ret CloseBracket
    Just ';' -> consumeSymbol >> ret Semicolon
    Just '~' -> consumeSymbol >> ret Complement
    Just '?' -> consumeSymbol >> ret QuestionMark
    Just ':' -> consumeSymbol >> ret Colon
    Just ',' -> consumeSymbol >> ret Comma
    Just '.' -> do
      LexerState (RemainingBuffer remaining _) _ <- get
      case L.uncons (L.drop 1 remaining) of
        Just (digit, _) | isDigit digit -> scanConstant
        _                               -> consumeSymbol >> ret Dot
    Just s
      | isSpace s -> consumeSymbol >> nextToken
      | isDigit s -> consumeSymbol >> scanConstant
      | isAlpha_ s -> consumeSymbol >> scanIdentifier
      | otherwise ->
          scanCompoundToken
            [ ("=", Equals),
              ("==", EqualsTo),
              ("!", Not),
              ("!=", NotEqualsTo),
              ("+", Plus),
              ("+=", IncAssign),
              ("++", Increment),
              ("-", Minus),
              ("-=", DecAssign),
              ("--", Decrement),
              ("->", Arrow),
              ("*", Asterisk),
              ("*=", MulAssign),
              ("/", ForwardSlash),
              ("/=", DivAssign),
              ("%", Percent),
              ("%=", ModAssign),
              ("^", BitXOR),
              ("^=", BitXORAssign),
              ("&", BitAnd),
              ("&=", BitAndAssign),
              ("&&", And),
              ("|", BitOr),
              ("|=", BitOrAssign),
              ("||", Or),
              ("<", Less),
              ("<=", LessOrEqual),
              ("<<", BitShiftLeft),
              ("<<=", BitShiftLeftAssign),
              (">", Greater),
              (">=", GreaterOrEqual),
              (">>", BitShiftRight),
              (">>=", BitShiftRightAssign)
            ]

setLine' :: Int64 -> LexerMonad ()
setLine' line = modify (\(LexerState (RemainingBuffer buff loc) lexe) -> LexerState (RemainingBuffer buff (setLine loc line)) lexe)

setSourceName' :: Text -> LexerMonad ()
setSourceName' name = modify (\(LexerState (RemainingBuffer buff position) lexeme) -> LexerState (RemainingBuffer buff (setSourceName position name)) lexeme)

scanLineMarker :: LexerMonad ()
scanLineMarker = do
  lexerState <- get
  let LexerState (RemainingBuffer _ position) _ = lexerState
      c = sourceColumn position
  expect '#'
  when (c /= 1) $ void scanUnknownToken
  expect ' '

  modify resetLexeme
  line <-
    scanConstant >>= \case
      Token (IntegerConstant l (IntegerConstantSuffix Nothing Nothing)) _ _ -> return l
      _ -> err MalformedToken

  expect ' '
  modify resetLexeme
  buff <-
    scanString >>= \case
      Token (String s) _ _ -> return s
      _ -> err MalformedToken

  consumeUntilEOL

  setLine' (fromIntegral line)
  setSourceName' buff

consumeUntilEOL :: LexerMonad ()
consumeUntilEOL =
  consumeSymbol >>= \case
    (Just '\n') -> return ()
    Nothing -> return ()
    _ -> consumeUntilEOL

consumeSymbol :: LexerMonad (Maybe Char)
consumeSymbol =
  get >>= \(LexerState (RemainingBuffer b bloc) (CurrentLexeme l lloc)) ->
    case L.uncons b of
      Nothing -> return Nothing
      Just (s@'\n', b') ->
        do
          put (LexerState (RemainingBuffer b' (nextLine bloc)) (CurrentLexeme (l `T.snoc` s) lloc))
          return $ Just s
      Just (s, b') ->
        do
          put (LexerState (RemainingBuffer b' (nextCol bloc)) (CurrentLexeme (l `T.snoc` s) lloc))
          return $ Just s

peekSymbol :: LexerMonad (Maybe Char)
peekSymbol =
  get >>= \(LexerState (RemainingBuffer b _) _) ->
    case L.uncons b of
      Just (symbol, _) -> return $ Just symbol
      Nothing          -> return Nothing

scanConstant :: LexerMonad Token
scanConstant =
  peekSymbol >>= \case
    Nothing -> emitIntegerConstant emptyIntegerSuffix
    Just '.' -> consumeSymbol >> scanFractionalConstant
    Just s
      | isDigit s -> consumeSymbol >> scanConstant
      | s == 'e' || s == 'E' -> consumeSymbol >> scanExponent
      | isConstantBoundary s -> emitIntegerConstant emptyIntegerSuffix
      | otherwise -> scanIntegerSuffixes >>= emitIntegerConstant
  where
    emptyIntegerSuffix = IntegerConstantSuffix Nothing Nothing

    scanIntegerSuffixes :: LexerMonad IntegerConstantSuffix
    scanIntegerSuffixes = scanIntegerSuffix emptyIntegerSuffix

    scanIntegerSuffix :: IntegerConstantSuffix -> LexerMonad IntegerConstantSuffix
    scanIntegerSuffix suffixes@(IntegerConstantSuffix {integerConstantRank, integerConstantSignedness}) =
      peekSymbol >>= \case
        Nothing -> pure suffixes
        Just s
          | s == 'l' || s == 'L' -> do
              when (isJust integerConstantRank) scanUnknownToken
              void consumeSymbol
              scanIntegerSuffix
                suffixes {integerConstantRank = Just C.LongRank}

          | s == 'u' || s == 'U' -> do
              when (isJust integerConstantSignedness ) scanUnknownToken
              void consumeSymbol
              scanIntegerSuffix
                suffixes {integerConstantSignedness = Just C.Unsigned}

          | isConstantBoundary s ->
              pure suffixes

          | otherwise ->
              scanUnknownToken

    emitIntegerConstant :: IntegerConstantSuffix -> LexerMonad Token
    emitIntegerConstant suffix =
      get >>= \(LexerState (RemainingBuffer _ _) (CurrentLexeme l _)) -> do
        let digits = T.takeWhile isDigit l
        case T.decimal digits of
          Right (value, r)
            | T.null r -> ret $ IntegerConstant value suffix
          Right _      -> err MalformedToken
          Left e       -> err $ MalformedConstant e

    scanFractionalConstant :: LexerMonad Token
    scanFractionalConstant =
      get >>= \(LexerState (RemainingBuffer _ _) (CurrentLexeme l _)) ->
        scanFractionalConstantTail (T.any isDigit l)
      where
        scanFractionalConstantTail :: Bool -> LexerMonad Token
        scanFractionalConstantTail mantissaHasDigit =
          peekSymbol >>= \case
            Nothing
              | mantissaHasDigit ->
                  emitFloatingConstant
              | otherwise ->
                  scanUnknownToken
            Just s
              | isDigit s ->
                  consumeSymbol >> scanFractionalConstantTail True
              | s == 'e' || s == 'E'
              , mantissaHasDigit ->
                  consumeSymbol >> scanExponent
              | isConstantBoundary s
              , mantissaHasDigit ->
                  emitFloatingConstant
              | otherwise ->
                  scanUnknownToken

    scanExponent :: LexerMonad Token
    scanExponent =
      peekSymbol >>= \case
        Nothing -> emitFloatingConstant
        Just s
          | s == '+' || s == '-' ->
              consumeSymbol >> scanExponentTail False
          | otherwise -> scanExponentTail False
      where
        scanExponentTail :: Bool -> LexerMonad Token
        scanExponentTail exponentHasDigit =
          peekSymbol >>= \case
            Nothing
              | exponentHasDigit -> emitFloatingConstant
              | otherwise        -> scanUnknownToken
            Just s
              | isDigit s -> consumeSymbol >> scanExponentTail True
              | isConstantBoundary s
              , exponentHasDigit ->
                  emitFloatingConstant
              | otherwise -> scanUnknownToken

    emitFloatingConstant :: LexerMonad Token
    emitFloatingConstant =
      get >>= \(LexerState (RemainingBuffer _ _) (CurrentLexeme l _)) -> do
        let fractional = normaliseFloatingLexeme l
        case readMaybe (T.unpack fractional) of
          Just value -> ret $ FloatingPointConstant value
          Nothing    -> err $ MalformedConstant "invalid floating-point literal"
      where
        normaliseFloatingLexeme :: Text -> Text
        normaliseFloatingLexeme = addFractionalZero . addLeadingZero
          where
            addLeadingZero lexeme
              | T.isPrefixOf "." lexeme = "0" <> lexeme
              | otherwise               = lexeme

            addFractionalZero lexeme =
              let (mantissa, e) =
                    T.break (\c -> c == 'e' || c == 'E') lexeme
              in
                if T.isSuffixOf "." mantissa
                  then mantissa <> "0" <> e
                  else lexeme


scanString :: LexerMonad Token
scanString = expect '"' >> scanString' >>= ret . String
  where
    scanString' :: LexerMonad Text
    scanString' =
      peekSymbol
        >>= \case
          Nothing -> err MalformedToken
          Just '\\' -> T.cons <$> scanEscaped <*> scanString'
          Just '\n' -> err MalformedToken
          Just '"' -> consumeSymbol >> return ""
          Just c -> consumeSymbol >> scanString' <&> T.cons c

scanCharacter :: LexerMonad Token
scanCharacter = do
  expect '\''
  value <- peekSymbol >>= \case
    Nothing -> err MalformedToken
    Just '\\' -> scanEscaped
    Just '\n' -> err MalformedToken
    Just '\'' -> err MalformedToken
    Just char -> consumeSymbol >> pure char
  expect '\''
  ret (CharacterConstant value)

scanEscaped :: LexerMonad Char
scanEscaped =
  expect '\\'
    >> consumeSymbol
    >>= \case
      Just 'a' -> return '\a'
      Just 'b' -> return '\b'
      Just 'f' -> return '\f'
      Just 'n' -> return '\n'
      Just 'r' -> return '\r'
      Just 't' -> return '\t'
      Just 'v' -> return '\v'
      Just '\\' -> return '\\'
      Just '\'' -> return '\''
      Just '\"' -> return '\"'
      Just '?' -> return '?'
      _ -> err MalformedToken

scanIdentifier :: LexerMonad Token
scanIdentifier =
  peekSymbol >>= \case
    Nothing -> token
    Just s
      | isAlphaNum_ s -> consumeSymbol >> scanIdentifier
      | otherwise -> token
  where
    token :: LexerMonad Token
    token =
      get >>= \(LexerState _ (CurrentLexeme l _)) ->
        case scanKeyword l of
          Just kw -> ret $ Keyword kw
          Nothing -> ret $ Identifier (Language.C.Name.Identifier l)

scanCompoundToken :: [(String, TokenType)] -> LexerMonad Token
scanCompoundToken [] = err MalformedToken
scanCompoundToken tokens =
  peekSymbol >>= \case
    Nothing -> err MalformedToken
    Just s -> catchST token $ consumeSymbol >> scanCompoundToken tokens'
      where
        scanCompoundToken' :: [(String, TokenType)] -> (Maybe TokenType, [(String, TokenType)])
        scanCompoundToken' [] = (Nothing, [])
        scanCompoundToken' (("", _) : ts) = scanCompoundToken' ts
        scanCompoundToken' ((c : "", t) : ts)
          | c == s = (Just t, ts')
          | otherwise = (t', ts')
          where
            (t', ts') = scanCompoundToken' ts
        scanCompoundToken' ((c : cs, t) : ts)
          | c == s = (t', (cs, t) : ts')
          | otherwise = (t', ts')
          where
            (t', ts') = scanCompoundToken' ts
        (token', tokens') = scanCompoundToken' tokens

        token :: LexerError -> LexerMonad Token
        token e = case token' of
          Nothing -> throwError e
          Just t  -> consumeSymbol >> ret t

scanUnknownToken :: LexerMonad a
scanUnknownToken =
  peekSymbol >>= \case
    Nothing -> err UnknownToken
    Just s
      | isBoundary s -> err UnknownToken
      | otherwise -> consumeSymbol >> scanUnknownToken

isAlpha_ :: Char -> Bool
isAlpha_ '_' = True
isAlpha_ c   = isAlpha c

isAlphaNum_ :: Char -> Bool
isAlphaNum_ '_' = True
isAlphaNum_ c   = isAlpha c || isDigit c

isBoundary :: Char -> Bool
isBoundary = not . isAlphaNum_

isConstantBoundary :: Char -> Bool
isConstantBoundary s = not (isAlphaNum_ s || s == '.')
