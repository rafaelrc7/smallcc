{-# LANGUAGE OverloadedStrings #-}

module Error where

import           Data.Text.IO      (hPutStrLn)
import           Language.C.Source (SourceSpan)
import           Pretty            (PrettyPrinter (..))
import           System.IO         (stderr)

class PrettyPrinter a => Error a where
  errorSpan :: a -> Maybe SourceSpan

  putError :: a -> IO ()
  putError err = hPutStrLn stderr $ loc <> "Error: " <> pretty err
    where
      loc = maybe "" (\span' -> pretty span' <> ":") (errorSpan err)
