{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Language.C.Type
  ( CType (..),
    IntegerRank (..),
    Signedness (..),
    TypeSize (..),
    typeSize,
    typeSignedness,
  )
where
import           Data.Text (Text)
import qualified Data.Text as T
import           Pretty    (PrettyPrinter (..))

data CType
  = IntegerType IntegerRank Signedness
  | FunctionType [CType] CType
  deriving (Show, Eq, Ord)

data Signedness = Signed | Unsigned
  deriving (Show, Eq, Ord)

data IntegerRank = IntRank | LongRank
  deriving (Show, Eq, Ord)

newtype TypeSize = TypeSize {typeSizeBytes :: Integer}
  deriving (Show, Eq, Ord)

typeSize :: CType -> Maybe TypeSize
typeSize (IntegerType IntRank _)  = Just (TypeSize 4)
typeSize (IntegerType LongRank _) = Just (TypeSize 8)
typeSize FunctionType {}          = Nothing

typeSignedness :: CType -> Maybe Signedness
typeSignedness (IntegerType _ signedness) = Just signedness
typeSignedness FunctionType {}            = Nothing

instance PrettyPrinter CType where
  pretty :: CType -> Text
  pretty (IntegerType IntRank Signed)    = "int"
  pretty (IntegerType IntRank Unsigned)  = "unsigned int"
  pretty (IntegerType LongRank Signed)   = "long int"
  pretty (IntegerType LongRank Unsigned) = "unsigned long int"
  pretty (FunctionType params ret) = pretty ret <> " ()" <> "(" <> T.intercalate ", " (map pretty params) <> ")"
