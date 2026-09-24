module Language.C.Type
  ( CType (..),
    TypeSize (..),
    TypeRank (..),
    Signedness (..),
    typeSize,
    typeRank,
    typeSignedness,
  )
where

data CType
  = IntType
  | FunctionType [CType] CType
  deriving (Show, Eq, Ord)

newtype TypeSize = TypeSize {typeSizeBytes :: Integer}
  deriving (Show, Eq, Ord)

newtype TypeRank = TypeRank {typeRankValue :: Integer}
  deriving (Show, Eq, Ord)

data Signedness = Signed | Unsigned
  deriving (Show, Eq, Ord)

typeSize :: CType -> Maybe TypeSize
typeSize IntType         = Just (TypeSize 4)
typeSize FunctionType {} = Nothing

typeRank :: CType -> Maybe TypeRank
typeRank IntType         = Just (TypeRank 1)
typeRank FunctionType {} = Nothing

typeSignedness :: CType -> Maybe Signedness
typeSignedness IntType         = Just Signed
typeSignedness FunctionType {} = Nothing
