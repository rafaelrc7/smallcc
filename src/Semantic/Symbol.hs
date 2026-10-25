module Semantic.Symbol
  ( SymbolTable,
    Symbol (..),
    IdentifierAttrs (..),
    InitialValue (..),
    lookupSymbol,
  )
where

import           Data.Map            (Map)
import qualified Data.Map            as Map
import           Data.Text           (Text)
import           Language.C.Constant (Constant)
import           Language.C.Name     (Identifier)
import           Language.C.Type     (CType)

type SymbolTable = Map Identifier Symbol

data Symbol = Symbol
  { symbolType  :: CType,
    symbolAttrs :: IdentifierAttrs
  }
  deriving (Show, Eq)

data IdentifierAttrs
  = FunctionAttrs {isDefined :: Bool, isGlobal :: Bool}
  | StaticAttrs {initialValue :: InitialValue, isGlobal :: Bool}
  | LocalAttrs
  deriving (Show, Eq)

data InitialValue
  = Initial Constant
  | InitialPointer Identifier
  | InitialArray [InitialValue]
  | InitialZero Integer
  | InitialString Text
  | Tentative
  | NoInitializer
  deriving (Show, Eq)

lookupSymbol :: Identifier -> SymbolTable -> Maybe Symbol
lookupSymbol = Map.lookup
