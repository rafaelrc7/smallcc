{-# LANGUAGE InstanceSigs #-}

module Language.C.Constant (Constant (..), constantType) where

import           Data.Int        (Int32)
import qualified Data.Text       as T
import           Language.C.Type (CType (IntType))
import           Pretty          (PrettyPrinter (..))

newtype Constant = CInt Int32
  deriving (Show, Eq, Ord)

constantType :: Constant -> CType
constantType (CInt _) = IntType

instance PrettyPrinter Constant where
  pretty :: Constant -> T.Text
  pretty (CInt value) = T.pack (show value)
