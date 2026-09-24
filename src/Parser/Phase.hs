{-# LANGUAGE DataKinds    #-}
{-# LANGUAGE InstanceSigs #-}
{-# LANGUAGE TypeFamilies #-}

module Parser.Phase (
  ParserPhase,
  Parsed,
  ParserX,
  ParsedNode (..),
  ParsedDeclaration (..),
)
where

import           Language.C.Annotation (HasType (..))
import           Language.C.Source     (HasSourceSpan (..), SourceSpan)
import           Language.C.Syntax     (Exp, ExtensionPoint (..), X)
import           Language.C.Type       (CType)

data Parsed

type ParserPhase = Parsed

newtype ParsedNode = ParsedNode { parsedNodeSpan :: SourceSpan }
  deriving (Show, Eq, Ord)

data ParsedDeclaration = ParsedDeclaration
  { parsedDeclarationSpan :: SourceSpan,
    parsedDeclarationType :: CType
  }
  deriving (Show, Eq, Ord)

instance HasSourceSpan ParsedNode where
  getSourceSpan  :: ParsedNode -> SourceSpan
  getSourceSpan = parsedNodeSpan

instance HasSourceSpan ParsedDeclaration where
  getSourceSpan :: ParsedDeclaration -> SourceSpan
  getSourceSpan = parsedDeclarationSpan

instance HasType ParsedDeclaration where
  getType :: ParsedDeclaration -> CType
  getType = parsedDeclarationType

type instance X Parsed point = ParserX point

type family ParserX point where
  ParserX 'AtCaseValue = Exp Parsed
  ParserX 'AtFunDecl = ParsedDeclaration
  ParserX 'AtVarDecl = ParsedDeclaration
  ParserX point = ParsedNode
