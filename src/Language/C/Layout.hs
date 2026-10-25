module Language.C.Layout
  ( TypeTable, AggregateLayout (..), MemberLayout (..),
    typeSize, typeAlignment, isCompleteType, isCompletePointer,
    lookupAggregate, lookupMember, roundUp,
  ) where

import           Data.List       (find)
import           Data.Map        (Map)
import qualified Data.Map        as Map
import           Language.C.Name (Identifier, TagName)
import           Language.C.Type

type TypeTable = Map TagName AggregateLayout

data MemberLayout = MemberLayout
  { memberName   :: Identifier
  , memberType   :: CType
  , memberOffset :: Integer
  } deriving (Show, Eq)

data AggregateLayout = AggregateLayout
  { aggregateSize      :: TypeSize
  , aggregateAlignment :: Integer
  , aggregateMembers   :: [MemberLayout]
  } deriving (Show, Eq)

lookupAggregate :: TypeTable -> CType -> Maybe AggregateLayout
lookupAggregate table (AggregateType _ tag) = Map.lookup tag table
lookupAggregate _ _                         = Nothing

lookupMember :: TypeTable -> CType -> Identifier -> Maybe MemberLayout
lookupMember table typ name = lookupAggregate table typ >>= find ((== name) . memberName) . aggregateMembers

typeSize :: TypeTable -> CType -> Maybe TypeSize
typeSize _ (IntegerType IntRank _) = Just (TypeSize 4)
typeSize _ (IntegerType LongRank _) = Just (TypeSize 8)
typeSize _ CharacterType {} = Just (TypeSize 1)
typeSize _ FloatingType {} = Just (TypeSize 8)
typeSize _ PointerType {} = Just (TypeSize 8)
typeSize table (ArrayType element count) = do
  TypeSize bytes <- typeSize table element
  pure (TypeSize (bytes * count))
typeSize table typ@AggregateType {} = aggregateSize <$> lookupAggregate table typ
typeSize _ _ = Nothing

typeAlignment :: TypeTable -> CType -> Maybe Integer
typeAlignment table (ArrayType element _) = typeAlignment table element
typeAlignment table typ@AggregateType {} = aggregateAlignment <$> lookupAggregate table typ
typeAlignment table typ = typeSizeBytes <$> typeSize table typ

isCompleteType :: TypeTable -> CType -> Bool
isCompleteType table typ = case typeSize table typ of Just _ -> True; Nothing -> False

isCompletePointer :: TypeTable -> CType -> Bool
isCompletePointer table (PointerType element) = isCompleteType table element
isCompletePointer _ _                         = False

roundUp :: Integral a => a -> a -> a
roundUp alignment value = ((value + alignment - 1) `div` alignment) * alignment
