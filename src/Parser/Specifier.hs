module Parser.Specifier
  ( parseDeclarationSpecifiers,
    parseTypeSpecifiers,
  )
where

import           Control.Applicative  (Alternative (..), some)
import           Control.Monad.Except (throwError)
import           Data.Functor         (($>))
import           Data.List            (sort)
import           Language.C.Name      (TagName (..), identifierText)
import           Language.C.Source    (SourceSpan)
import           Language.C.Syntax    (StorageClass (..))
import           Language.C.Type      (AggregateKind (..), CType (..),
                                       CharacterKind (..),
                                       FloatingRank (DoubleRank),
                                       IntegerRank (..), Signedness (..))
import qualified Lexer.Token          as Token
import           Parser.Core          (Parser, currentSpan, expect,
                                       parseIdentifier)
import           Parser.Error         (ParserErrorKind (..), parserDiagnostic)

data DeclarationSpecifier
  = TypeSpecifier TypeSpecifier
  | StorageSpecifier StorageClass
  deriving (Show, Eq, Ord)

data TypeSpecifier
  = UnsignedSpecifier
  | SignedSpecifier
  | LongSpecifier
  | IntSpecifier
  | DoubleSpecifier
  | CharSpecifier
  | VoidSpecifier
  | AggregateSpecifier AggregateKind TagName
  deriving (Show, Eq, Ord)

parseTypeSpecifier :: Parser TypeSpecifier
parseTypeSpecifier =
      (expect (Token.Keyword Token.Int)      $> IntSpecifier)
  <|> (expect (Token.Keyword Token.Long)     $> LongSpecifier)
  <|> (expect (Token.Keyword Token.Signed)   $> SignedSpecifier)
  <|> (expect (Token.Keyword Token.Unsigned) $> UnsignedSpecifier)
  <|> (expect (Token.Keyword Token.Double)   $> DoubleSpecifier)
  <|> (expect (Token.Keyword Token.Char)     $> CharSpecifier)
  <|> (expect (Token.Keyword Token.Void)     $> VoidSpecifier)
  <|> (AggregateSpecifier StructureKind <$> (expect (Token.Keyword Token.Struct) *> (TagName . identifierText <$> parseIdentifier)))
  <|> (AggregateSpecifier UnionKind <$> (expect (Token.Keyword Token.Union) *> (TagName . identifierText <$> parseIdentifier)))

parseStorageSpecifier :: Parser StorageClass
parseStorageSpecifier =
      (expect (Token.Keyword Token.Static) $> Static)
  <|> (expect (Token.Keyword Token.Extern) $> Extern)

parseDeclarationSpecifier :: Parser DeclarationSpecifier
parseDeclarationSpecifier =
      TypeSpecifier <$> parseTypeSpecifier
  <|> StorageSpecifier <$> parseStorageSpecifier

parseDeclarationSpecifiers :: Parser (CType, Maybe StorageClass, SourceSpan)
parseDeclarationSpecifiers = do
  span' <- currentSpan
  specifiers <- sort <$> some parseDeclarationSpecifier
  typ <- normalizeType span' [value | TypeSpecifier value <- specifiers]
  storage <- normalizeStorage span' [value | StorageSpecifier value <- specifiers]
  pure (typ, storage, span')

parseTypeSpecifiers :: Parser (CType, SourceSpan)
parseTypeSpecifiers = do
  span' <- currentSpan
  specifiers <- sort <$> some parseTypeSpecifier
  typ <- normalizeType span' specifiers
  pure (typ, span')

normalizeType :: SourceSpan -> [TypeSpecifier] -> Parser CType
normalizeType span' [] = throwError (parserDiagnostic (Just span') MissingTypeSpecifier)
normalizeType _ [VoidSpecifier] = pure VoidType
normalizeType _ [AggregateSpecifier kind tag] = pure (AggregateType kind tag)

-- Integer types
---- int
normalizeType _ [SignedSpecifier] = return $ IntegerType IntRank Signed
normalizeType _ [IntSpecifier] = return $ IntegerType IntRank Signed
normalizeType _ [SignedSpecifier, IntSpecifier] = return $ IntegerType IntRank Signed

---- unsigned int
normalizeType _ [UnsignedSpecifier] = return $ IntegerType IntRank Unsigned
normalizeType _ [UnsignedSpecifier, IntSpecifier] = return $ IntegerType IntRank Unsigned

---- long int
normalizeType _ [LongSpecifier] = return $ IntegerType LongRank Signed
normalizeType _ [LongSpecifier, IntSpecifier] = return $ IntegerType LongRank Signed
normalizeType _ [SignedSpecifier, LongSpecifier] = return $ IntegerType LongRank Signed
normalizeType _ [SignedSpecifier, LongSpecifier, IntSpecifier] = return $ IntegerType LongRank Signed

---- unsigned long int
normalizeType _ [UnsignedSpecifier, LongSpecifier] = return $ IntegerType LongRank Unsigned
normalizeType _ [UnsignedSpecifier, LongSpecifier, IntSpecifier] = return $ IntegerType LongRank Unsigned

-- Floating types
---- double
normalizeType _ [DoubleSpecifier] = return $ FloatingType DoubleRank

normalizeType _ [CharSpecifier] = pure (CharacterType PlainCharacter)
normalizeType _ [SignedSpecifier, CharSpecifier] = pure (CharacterType SignedCharacter)
normalizeType _ [UnsignedSpecifier, CharSpecifier] = pure (CharacterType UnsignedCharacter)

normalizeType span' _ = throwError (parserDiagnostic (Just span') InvalidTypeSpecifier)

normalizeStorage :: SourceSpan -> [StorageClass] -> Parser (Maybe StorageClass)
normalizeStorage _ [] = pure Nothing
normalizeStorage _ [value] = pure (Just value)
normalizeStorage span' _ = throwError (parserDiagnostic (Just span') InvalidStorageClassSpecifier)
