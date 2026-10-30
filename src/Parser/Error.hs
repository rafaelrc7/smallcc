{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Parser.Error
  ( ParserError,
    ParserErrorKind (..),
    expectedEOF,
    unexpectedEOF,
    unexpectedToken,
    parserDiagnostic,
  )
where

import           Data.Set          (Set)
import qualified Data.Set          as Set
import           Data.Text         (Text)
import qualified Data.Text         as Text
import           Error             (Error (..))
import           Language.C.Source (Diagnostic (..), SourceSpan, spanStart)
import           Lexer.Token       (Token (..), tokenSpan)
import           Pretty            (PrettyPrinter (..))

data ParserErrorKind
  = UnexpectedToken (Set Text) (Maybe Token)
  | MissingTypeSpecifier
  | InvalidTypeSpecifier
  | InvalidStorageClassSpecifier
  | InvalidDeclarator
  | InvalidAbstractDeclarator
  | IntegerConstantOutOfRange Integer
  deriving (Show, Eq)

type ParserError = Diagnostic ParserErrorKind

parserDiagnostic :: Maybe SourceSpan -> ParserErrorKind -> ParserError
parserDiagnostic = Diagnostic

expectedEOF :: Token -> ParserError
expectedEOF token = Diagnostic (Just (tokenSpan token)) (UnexpectedToken (Set.singleton "EOF") (Just token))

unexpectedEOF :: Text -> ParserError
unexpectedEOF expected = Diagnostic Nothing (UnexpectedToken (Set.singleton expected) Nothing)

unexpectedToken :: Text -> Token -> ParserError
unexpectedToken expected token = Diagnostic (Just (tokenSpan token)) (UnexpectedToken (Set.singleton expected) (Just token))

instance PrettyPrinter ParserError where
  pretty :: ParserError -> Text
  pretty (Diagnostic _ kind) = prettyKind kind

prettyKind :: ParserErrorKind -> Text
prettyKind (UnexpectedToken expected (Just (Token actual _ _))) =
  "Expected " <> printExpectedSet expected <> " but got a '" <> pretty actual <> "'"
prettyKind (UnexpectedToken expected Nothing) = "Expected " <> printExpectedSet expected <> " but reached EOF"
prettyKind MissingTypeSpecifier = "Missing type specifier"
prettyKind InvalidTypeSpecifier = "Invalid type specifier"
prettyKind InvalidStorageClassSpecifier = "Invalid storage class specifier"
prettyKind InvalidDeclarator = "Invalid declarator: function pointers, function-typed parameters, and functions returning arrays or functions are unsupported"
prettyKind InvalidAbstractDeclarator = "Expected a pointer or array declarator inside parentheses"
prettyKind (IntegerConstantOutOfRange value) = "Integer constant is out of range: " <> Text.pack (show value)

printExpectedSet :: Set Text -> Text
printExpectedSet expected
  | Set.null expected = "token 'EOF'"
  | Set.size expected == 1 = "token '" <> Set.elemAt 0 expected <> "'"
  | otherwise = "one of tokens [" <> Text.intercalate ", " (map quote (Set.elems expected)) <> "]"
  where quote value = "'" <> value <> "'"

instance Semigroup ParserError where
  (<>) :: ParserError -> ParserError -> ParserError
  left@(Diagnostic leftSpan leftKind) <> right@(Diagnostic rightSpan rightKind) =
    case comparePosition leftSpan rightSpan of
      LT -> right
      GT -> left
      EQ -> Diagnostic leftSpan (mergeKind leftKind rightKind)
    where
      comparePosition Nothing Nothing   = EQ
      comparePosition Nothing (Just _)  = LT
      comparePosition (Just _) Nothing  = GT
      comparePosition (Just a) (Just b) = compare (spanStart a) (spanStart b)

      mergeKind (UnexpectedToken a token) (UnexpectedToken b _) = UnexpectedToken (Set.union a b) token
      mergeKind first _ = first

instance Monoid ParserError where
  mempty  :: ParserError
  mempty = Diagnostic Nothing (UnexpectedToken Set.empty Nothing)

instance Error ParserError where
  errorSpan :: ParserError -> Maybe SourceSpan
  errorSpan = diagnosticSpan
