{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE InstanceSigs               #-}

module Language.C.Name
  ( Identifier (..),
    LabelName (..),
    TagName (..),
    UniqueId (..),
    TemporaryId (..),
  )
where

import           Data.String     (IsString)
import           Data.Text       (Text)
import           Numeric.Natural (Natural)
import           Pretty          (PrettyPrinter (..))

newtype Identifier = Identifier {identifierText :: Text}
  deriving (Show, Eq, Ord, Semigroup, Monoid, IsString)

newtype LabelName = LabelName {labelText :: Text}
  deriving (Show, Eq, Ord, Semigroup, Monoid, IsString)

newtype TagName = TagName Text
  deriving (Show, Eq, Ord, Semigroup, Monoid, IsString)

newtype UniqueId = UniqueId Natural
  deriving (Show, Eq, Ord, Enum)

data TemporaryId = TemporaryId Identifier UniqueId
  deriving (Show, Eq, Ord)

instance PrettyPrinter Identifier where
  pretty :: Identifier -> Text
  pretty = identifierText

instance PrettyPrinter LabelName where
  pretty :: LabelName -> Text
  pretty = labelText

instance PrettyPrinter TagName where
  pretty :: TagName -> Text
  pretty (TagName value) = value
