{-# LANGUAGE OverloadedStrings #-}

module Assembly.Error
  ( AssemblyError,
    AssemblyErrorKind (..),
    assemblyError,
  )
where

import           Assembly.IR       (ObjectType)
import           Data.Text         (Text)
import qualified Data.Text         as Text
import           Error             (Error (..))
import           Pretty            (PrettyPrinter (..))
import           Tacky.Symbol      (ValueName)

data AssemblyErrorKind
  = MissingBackendSymbol ValueName
  | FunctionUsedAsObject ValueName
  | StaticTemporaryValue ValueName
  | UnsupportedObjectType ObjectType
  | UnsupportedAssemblyOperation Text
  | BackendInvariantViolation Text
  deriving (Show, Eq)

newtype AssemblyError = AssemblyError AssemblyErrorKind
  deriving (Show, Eq)

assemblyError :: AssemblyErrorKind -> AssemblyError
assemblyError = AssemblyError

instance PrettyPrinter AssemblyError where
  pretty (AssemblyError kind) = case kind of
    MissingBackendSymbol name -> named "Missing backend symbol" name
    FunctionUsedAsObject name -> named "Function used as an object" name
    StaticTemporaryValue name -> named "Static temporary" name
    UnsupportedObjectType objectType -> "Unsupported backend object type: " <> shown objectType
    UnsupportedAssemblyOperation operation -> "Unsupported assembly operation: " <> operation
    BackendInvariantViolation message -> "Backend invariant violated: " <> message

instance Error AssemblyError where
  errorSpan _ = Nothing

named :: Text -> ValueName -> Text
named prefix name = prefix <> " '" <> shown name <> "'"

shown :: Show a => a -> Text
shown = Text.pack . show
