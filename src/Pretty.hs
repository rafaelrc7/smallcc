{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Pretty where

import           Data.Int  (Int32, Int64)
import           Data.Text (Text, pack)
import qualified Data.Text as T
import           Data.Word (Word32, Word64)

class PrettyPrinter a where
  pretty :: a -> Text

instance PrettyPrinter Text where
  pretty :: Text -> Text
  pretty = id

instance PrettyPrinter Int where
  pretty :: Int -> Text
  pretty = pack . show

instance PrettyPrinter Int32 where
  pretty :: Int32 -> Text
  pretty = pack . show

instance PrettyPrinter Int64 where
  pretty :: Int64 -> Text
  pretty = pack . show

instance PrettyPrinter Integer where
  pretty :: Integer -> Text
  pretty = pack . show

instance PrettyPrinter Word64 where
  pretty :: Word64 -> Text
  pretty = pack . show

instance PrettyPrinter Word32 where
  pretty :: Word32 -> Text
  pretty = pack . show

instance PrettyPrinter Double where
  pretty :: Double -> Text
  pretty = pack . show

instance PrettyPrinter Float where
  pretty :: Float -> Text
  pretty = pack . show

instance PrettyPrinter Char where
  pretty :: Char -> Text
  pretty = pack . show

instance PrettyPrinter a => PrettyPrinter (Maybe a) where
  pretty :: PrettyPrinter a => Maybe a -> Text
  pretty Nothing  = T.empty
  pretty (Just p) = pretty p

identLines :: Text -> Text
identLines = T.unlines . map (T.cons '\t') . T.lines

padLeft :: Int -> Text -> Text
padLeft size = T.unlines . map (T.append pad) . T.lines
  where
    pad = T.replicate size " "

appendWith :: Text -> Text -> Text -> Text
appendWith t ta tb
  | T.null ta = tb
  | T.null tb = ta
  | otherwise = ta <> t <> tb

(<+>) :: Text -> Text -> Text
(<+>) = appendWith " "
