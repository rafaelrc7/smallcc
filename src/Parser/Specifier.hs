module Parser.Specifier
  ( parseDeclarationSpecifiers,
  )
where

import           Control.Applicative  (Alternative (..), some)
import           Control.Monad.Except (throwError)
import           Data.Functor         (($>))
import           Language.C.Source    (SourceSpan)
import           Language.C.Syntax    (StorageClass (..))
import           Language.C.Type      (CType (IntType))
import qualified Lexer.Token          as Token
import           Parser.Core          (Parser, currentSpan, expect)
import           Parser.Error         (ParserErrorKind (..), parserDiagnostic)

data DeclarationSpecifier = TypeSpecifier | StorageSpecifier StorageClass

parseDeclarationSpecifier :: Parser DeclarationSpecifier
parseDeclarationSpecifier =
  (expect (Token.Keyword Token.Int) $> TypeSpecifier)
    <|> (expect (Token.Keyword Token.Static) $> StorageSpecifier Static)
    <|> (expect (Token.Keyword Token.Extern) $> StorageSpecifier Extern)

parseDeclarationSpecifiers :: Parser (CType, Maybe StorageClass, SourceSpan)
parseDeclarationSpecifiers = do
  span' <- currentSpan
  specifiers <- some parseDeclarationSpecifier
  typ <- normalizeType span' [() | TypeSpecifier <- specifiers]
  storage <- normalizeStorage span' [value | StorageSpecifier value <- specifiers]
  pure (typ, storage, span')
  where
    normalizeType :: SourceSpan -> [()] -> Parser CType
    normalizeType span' [] = throwError (parserDiagnostic (Just span') MissingTypeSpecifier)
    normalizeType _ [_] = pure IntType
    normalizeType span' _ = throwError (parserDiagnostic (Just span') InvalidTypeSpecifier)

    normalizeStorage :: SourceSpan -> [StorageClass] -> Parser (Maybe StorageClass)
    normalizeStorage _ [] = pure Nothing
    normalizeStorage _ [value] = pure (Just value)
    normalizeStorage span' _ = throwError (parserDiagnostic (Just span') InvalidStorageClassSpecifier)
