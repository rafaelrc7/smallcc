{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Language.C.Constant (Constant (..), CIntegerConstant(..), constantType) where

import           Data.Int        (Int32, Int64)
import qualified Data.Text       as T
import           Language.C.Type (CType (IntegerType), IntegerRank (..),
                                  Signedness (..))
import           Pretty          (PrettyPrinter (..))

data Constant
  = IntegerConstant CIntegerConstant
  deriving (Show, Eq, Ord)

data CIntegerConstant
  = CInt Int32
  | CLong Int64
  deriving (Show, Eq, Ord)

constantType :: Constant -> CType
constantType (IntegerConstant (CInt _))  = IntegerType IntRank Signed
constantType (IntegerConstant (CLong _)) = IntegerType LongRank Signed

instance PrettyPrinter Constant where
  pretty :: Constant -> T.Text
  pretty (IntegerConstant (CInt value))  = pretty value
  pretty (IntegerConstant (CLong value)) = (pretty value) <> "l"

