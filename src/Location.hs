{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE PatternSynonyms   #-}

module Location
  ( Line,
    Column,
    BufferName,
    Location,
    pattern Location,
    Locatable (..),
  )
where

import           Data.Int          (Int64)
import           Data.Text         (Text)
import           Language.C.Source (Diagnostic (..), SourcePosition (..),
                                    spanStart)

type Line = Int64

type Column = Int64

type BufferName = Text

type Location = SourcePosition

pattern Location :: Line -> Column -> Maybe BufferName -> Location
pattern Location line column name = SourcePosition line column name

{-# COMPLETE Location #-}

class Locatable a where
  locate :: a -> Maybe Location

instance Locatable (Diagnostic e) where
  locate :: Diagnostic e -> Maybe Location
  locate (Diagnostic span' _) = spanStart <$> span'
