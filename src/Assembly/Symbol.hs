module Assembly.Symbol where

import           Assembly.IR     (Width, cIntTypeWidth)
import           Data.Map        (Map)
import qualified Data.Map        as M
import           Language.C.Type (CType (FunctionType, IntegerType), Signedness)
import qualified Tacky.Symbol    as T

type SymbolTable = Map T.ValueName Symbol

data Symbol
  = SObjEntry ObjEntry
  | SFunEntry FunEntry

data ObjEntry = ObjEntry
  { objEntryWidth :: Width
  , objSignedness :: Signedness
  , objIsStatic   :: Bool
  }

newtype FunEntry = FunEntry
  { funIsDefined :: Bool
  }

fromTackySymbolTable :: T.SymbolTable -> SymbolTable
fromTackySymbolTable = M.map fromTackySymbol

fromTackySymbol :: T.Symbol -> Symbol
fromTackySymbol (T.Symbol (FunctionType _ _) (T.FunctionAttributes isDefined _)) =
  SFunEntry (FunEntry isDefined)
fromTackySymbol (T.Symbol (FunctionType _ _) _) =
  error "TACKY invariant violated: function type has object attributes"

fromTackySymbol (T.Symbol (IntegerType rank signedness) attrs) =
  SObjEntry $ case attrs of
    T.StaticAttributes {}   -> ObjEntry width signedness True
    T.LocalAttributes       -> ObjEntry width signedness False
    T.TemporaryAttributes   -> ObjEntry width signedness False
    T.FunctionAttributes {} -> error "TACKY invariant violated: integer object has function attributes"
  where
    width = cIntTypeWidth rank

