{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Parser.Error
  ( ParserError (..),
    expectedEOF,
    unexpectedEOF,
    unexpectedToken,
  )
where

import           Data.Set    (Set)
import qualified Data.Set    as S
import           Data.Text   (Text)
import qualified Data.Text   as T
import           Error       (Error)
import           Lexer.Token (Token (..))
import           Location    (Locatable (..), Location)
import           Pretty      (PrettyPrinter (..))

data ParserError
  = UnexpectedToken (Set Text) (Maybe Token)
  | MissingTypeSpecifier
  | InvalidTypeSpecifier
  | InvalidStorageClassSpecifier
  deriving (Show)

expectedEOF :: Token -> ParserError
expectedEOF t = UnexpectedToken (S.singleton "EOF") (Just t)

unexpectedEOF :: Text -> ParserError
unexpectedEOF e = UnexpectedToken (S.singleton e) Nothing

unexpectedToken :: Text -> Token -> ParserError
unexpectedToken e t = UnexpectedToken (S.singleton e) (Just t)

instance Locatable ParserError where
  locate :: ParserError -> Maybe Location
  locate (UnexpectedToken _ (Just (Token _ _ loc))) = Just loc
  locate (UnexpectedToken _ Nothing)                = Nothing
  locate MissingTypeSpecifier                       = Nothing
  locate InvalidTypeSpecifier                       = Nothing
  locate InvalidStorageClassSpecifier               = Nothing

instance PrettyPrinter ParserError where
  pretty :: ParserError -> Text
  pretty (UnexpectedToken e (Just (Token g _ _))) = "Expected " <> printExpectedSet e <> " but got a '" <> pretty g <> "'"
  pretty (UnexpectedToken e Nothing) = "Expected " <> printExpectedSet e <> " but reached EOF"
  pretty MissingTypeSpecifier                       = "Missing type specifier"
  pretty InvalidTypeSpecifier                       = "Invalid type specifier"
  pretty InvalidStorageClassSpecifier               = "invalid storage class specifier"

printExpectedSet :: Set Text -> Text
printExpectedSet ex
  | S.null ex = "token 'EOF'"
  | S.size ex == 1 = "token '" <> S.elemAt 0 ex <> "'"
  | otherwise = "one of tokens [" <> T.intercalate ", " (map (\t -> T.cons '\'' $ T.snoc t '\'') $ S.elems ex) <> "]"

-- TODO: Need to fix this error system
instance Semigroup ParserError where
  (<>) :: ParserError -> ParserError -> ParserError
  UnexpectedToken e1 t1 <> UnexpectedToken e2 t2
    | t1 == t2 = UnexpectedToken (S.union e1 e2) t1
    | e1 < e2 = UnexpectedToken e2 t2 -- Use the furtherst error
    | otherwise = UnexpectedToken e1 t1
  err@(UnexpectedToken _ _) <> _ = err
  _ <> err@(UnexpectedToken _ _) = err
  _ <> err2 = err2

instance Monoid ParserError where
  mempty :: ParserError
  mempty = UnexpectedToken S.empty Nothing

instance Error ParserError
