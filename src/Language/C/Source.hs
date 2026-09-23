{-# LANGUAGE DeriveFunctor     #-}
{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Language.C.Source
  ( SourcePosition (..),
    SourceSpan (..),
    HasSourceSpan (..),
    Located (..),
    Diagnostic (..),
    pointSpan,
    advancePosition,
  )
where

import           Data.Int  (Int64)
import           Data.Text (Text)
import qualified Data.Text as Text
import           Pretty    (PrettyPrinter (..))

data SourcePosition = SourcePosition
  { sourceLine   :: Int64,
    sourceColumn :: Int64,
    sourceName   :: Maybe Text
  }
  deriving (Show, Eq)

instance Ord SourcePosition where
  compare :: SourcePosition -> SourcePosition -> Ordering
  compare a b = compare (sourceLine a, sourceColumn a) (sourceLine b, sourceColumn b)

data SourceSpan = SourceSpan
  { spanStart :: SourcePosition,
    spanEnd   :: SourcePosition
  }
  deriving (Show, Eq, Ord)

class HasSourceSpan a where
  getSourceSpan :: a -> SourceSpan

data Located a = Located
  { locatedSpan  :: SourceSpan,
    locatedValue :: a
  }
  deriving (Show, Eq, Ord, Functor)

instance HasSourceSpan (Located a) where
  getSourceSpan :: Located a -> SourceSpan
  getSourceSpan = locatedSpan

data Diagnostic e = Diagnostic
  { diagnosticSpan :: Maybe SourceSpan,
    diagnosticKind :: e
  }
  deriving (Show, Eq, Ord, Functor)

pointSpan :: SourcePosition -> SourceSpan
pointSpan position = SourceSpan position position

advancePosition :: Text -> SourcePosition -> SourcePosition
advancePosition text initialPosition = Text.foldl' advance initialPosition text
  where
    advance position '\n' = position {sourceLine = sourceLine position + 1, sourceColumn = 1}
    advance position _ = position {sourceColumn = sourceColumn position + 1}

instance PrettyPrinter SourcePosition where
  pretty :: SourcePosition -> Text
  pretty (SourcePosition line column name) = maybe "" (<> ":") name <> pretty line <> ":" <> pretty column

instance PrettyPrinter SourceSpan where
  pretty :: SourceSpan -> Text
  pretty = pretty . spanStart
