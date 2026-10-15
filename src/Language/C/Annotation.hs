{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs      #-}

module Language.C.Annotation
  ( HasType (..),
    HasOperationType (..),
    ValueCategory (..),
    Typed (..),
    TypedAssignment (..),
    Annotated (..),
  )
where

import           Language.C.Source (HasSourceSpan (..), SourceSpan)
import           Language.C.Type   (CType)

class HasType annotation where
  getType :: annotation -> CType

class HasOperationType annotation where
  getOperationType :: annotation -> CType

data ValueCategory = LValue | RValue
  deriving (Show, Eq, Ord)

data Typed annotation = Typed
  { typedPrevious      :: annotation,
    typedType          :: CType,
    typedValueCategory :: ValueCategory
  }
  deriving (Show, Eq, Ord)

instance HasType (Typed annotation) where
  getType :: Typed annotation -> CType
  getType = typedType

instance HasSourceSpan annotation => HasSourceSpan (Typed annotation) where
  getSourceSpan :: HasSourceSpan annotation => Typed annotation -> SourceSpan
  getSourceSpan = getSourceSpan . typedPrevious

data TypedAssignment annotation = TypedAssignment
  { typedAssignmentPrevious      :: Typed annotation,
    typedAssignmentOperationType :: CType
  }
  deriving (Show, Eq, Ord)

instance HasType (TypedAssignment annotation) where
  getType = getType . typedAssignmentPrevious

instance HasOperationType (TypedAssignment annotation) where
  getOperationType = typedAssignmentOperationType

instance HasSourceSpan annotation => HasSourceSpan (TypedAssignment annotation) where
  getSourceSpan = getSourceSpan . typedAssignmentPrevious

data Annotated annotation value = Annotated
  { annotatedPrevious :: annotation,
    annotatedValue    :: value
  }
  deriving (Show, Eq, Ord)

instance HasSourceSpan annotation => HasSourceSpan (Annotated annotation value) where
  getSourceSpan :: HasSourceSpan annotation => Annotated annotation value -> SourceSpan
  getSourceSpan = getSourceSpan . annotatedPrevious
