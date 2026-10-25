module Tacky.Symbol where

import           Data.Map            (Map)
import           Language.C.Constant (Constant)
import           Language.C.Name     (Identifier, TemporaryId)
import           Language.C.Type     (CType)

type SymbolTable = Map ValueName Symbol

data Symbol = Symbol
  { symbolType       :: CType,
    symbolAttributes :: SymbolAttributes
  }
  deriving (Show, Eq)

data SymbolAttributes
  = FunctionAttributes Bool Bool
  | StaticAttributes InitialValue Bool
  | LocalAttributes
  | TemporaryAttributes
  deriving (Show, Eq)

data ValueName = NamedValue Identifier | TemporaryValue TemporaryId
  deriving (Show, Eq, Ord)

data InitialValue = Initial Constant | InitialPointer Identifier | InitialArray [InitialValue] | InitialZero Integer | Tentative | NoInitializer
  deriving (Show, Eq)

