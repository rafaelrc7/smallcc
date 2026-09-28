module Assembly.Symbol where

import           Assembly.IR  (Width, ctypeWidth)
import           Data.Map     (Map)
import qualified Data.Map     as M
import qualified Tacky.Symbol as T

type SymbolTable = Map T.ValueName Symbol

data Symbol
  = SObjEntry ObjEntry
  | SFunEntry FunEntry

data ObjEntry = ObjEntry
  { objEntryWidth :: Width
  , objIsStatic   :: Bool
  }

newtype FunEntry = FunEntry
  { funIsDefined :: Bool
  }

fromTackySymbolTable :: T.SymbolTable -> SymbolTable
fromTackySymbolTable = M.map fromTackySymbol

fromTackySymbol :: T.Symbol -> Symbol
fromTackySymbol (T.Symbol _ (T.FunctionAttributes isDefined _)) =
  SFunEntry $ FunEntry isDefined
fromTackySymbol (T.Symbol typ attrs) =
  SObjEntry $ case attrs of
    T.StaticAttributes _ _ -> ObjEntry typ' True
    T.LocalAttributes      -> ObjEntry typ' False
    T.TemporaryAttributes  -> ObjEntry typ' False
  where typ' = ctypeWidth typ

