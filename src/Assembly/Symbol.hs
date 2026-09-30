module Assembly.Symbol where

import           Assembly.IR     (FloatingFormat (DoubleFormat),
                                  IntegerFormat (Int32, Int64), ObjectType (..))
import           Data.Map        (Map)
import qualified Data.Map        as M
import           Language.C.Type (CType (FloatingType, FunctionType, IntegerType),
                                  FloatingRank (DoubleRank),
                                  IntegerRank (IntRank, LongRank))
import qualified Tacky.Symbol    as T

type SymbolTable = Map T.ValueName Symbol

data Symbol
  = SObjEntry ObjEntry
  | SFunEntry FunEntry

data ObjEntry = ObjEntry
  { objEntryType :: ObjectType
  , objIsStatic  :: Bool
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

fromTackySymbol (T.Symbol typ attrs) =
  SObjEntry $ case attrs of
    T.StaticAttributes {}   -> ObjEntry objectType True
    T.LocalAttributes       -> ObjEntry objectType False
    T.TemporaryAttributes   -> ObjEntry objectType False
    T.FunctionAttributes {} -> error "TACKY invariant violated: object has function attributes"
  where
    objectType = case objectTypeFromCType typ of
      Just value -> value
      Nothing -> error "TACKY invariant violated: unsupported backend object type"

objectTypeFromCType :: CType -> Maybe ObjectType
objectTypeFromCType (IntegerType rank signedness) =
  Just . IntegerObject $ case rank of
    IntRank  -> Int32 signedness
    LongRank -> Int64 signedness
objectTypeFromCType (FloatingType DoubleRank) =
  Just (FloatingObject DoubleFormat)
objectTypeFromCType FunctionType {} = Nothing
