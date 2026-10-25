module Assembly.Symbol where

import           Assembly.ABI      (aggregatePassing)
import           Assembly.IR       (Alignment (..),
                                    FloatingFormat (DoubleFormat),
                                    IntegerFormat (Int32, Int64, Int8),
                                    ObjectType (..))
import           Data.Map          (Map)
import qualified Data.Map          as M
import           Language.C.Layout (TypeTable, typeAlignment, typeSize)
import           Language.C.Type   (CType (AggregateType, ArrayType, CharacterType, FloatingType, FunctionType, IntegerType, PointerType, VoidType),
                                    CharacterKind (..),
                                    FloatingRank (DoubleRank),
                                    IntegerRank (IntRank, LongRank),
                                    Signedness (..), TypeSize (..))
import qualified Tacky.Symbol      as T

type SymbolTable = Map T.ValueName Symbol

data Symbol
  = SObjEntry ObjectStorage ObjEntry
  | SFunEntry SymbolVisibility FunEntry
  | SIncompleteObject SymbolVisibility

data ObjectStorage
  = AutomaticStorage
  | StaticStorage SymbolVisibility
  deriving (Show, Eq)

data SymbolVisibility
  = ExternalSymbol
  | InternalSymbol
  | LocalSymbol
  deriving (Show, Eq)

newtype ObjEntry = ObjEntry
  { objEntryType :: ObjectType
  }

data FunEntry = FunEntry
  { funIsDefined  :: Bool
  , funResultType :: Maybe ObjectType
  }

fromTackySymbolTable :: TypeTable -> T.SymbolTable -> SymbolTable
fromTackySymbolTable table = M.map (fromTackySymbol table)

fromTackySymbol :: TypeTable -> T.Symbol -> Symbol
fromTackySymbol table (T.Symbol (FunctionType _ result) (T.FunctionAttributes isDefined isGlobal)) =
  SFunEntry (linkageVisibility isGlobal) (FunEntry isDefined (objectTypeFromCType table result))
fromTackySymbol _ (T.Symbol (FunctionType _ _) _) =
  error "TACKY invariant violated: function type has object attributes"

fromTackySymbol table (T.Symbol typ (T.StaticAttributes T.NoInitializer global))
  | Nothing <- objectTypeFromCType table typ = SIncompleteObject (linkageVisibility global)
fromTackySymbol table (T.Symbol typ attrs) =
  SObjEntry storage (ObjEntry objectType)
  where
    storage = case attrs of
      T.StaticAttributes _ isGlobal -> StaticStorage (linkageVisibility isGlobal)
      T.LocalAttributes -> AutomaticStorage
      T.TemporaryAttributes -> AutomaticStorage
      T.FunctionAttributes {} -> error "TACKY invariant violated: object has function attributes"

    objectType = case objectTypeFromCType table typ of
      Just value -> value
      Nothing -> error "TACKY invariant violated: unsupported backend object type"

linkageVisibility :: Bool -> SymbolVisibility
linkageVisibility True  = ExternalSymbol
linkageVisibility False = InternalSymbol

objectTypeFromCType :: TypeTable -> CType -> Maybe ObjectType
objectTypeFromCType _ VoidType = Nothing
objectTypeFromCType table typ@AggregateType {} = do
  TypeSize bytes <- typeSize table typ
  alignment <- typeAlignment table typ
  pure (AggregateObject (fromInteger bytes) (Alignment (fromInteger alignment)) (aggregatePassing table typ))
objectTypeFromCType _ (IntegerType rank signedness) =
  Just . IntegerObject $ case rank of
    IntRank  -> Int32 signedness
    LongRank -> Int64 signedness
objectTypeFromCType _ (CharacterType kind) = Just . IntegerObject $ Int8 $ case kind of
  UnsignedCharacter -> Unsigned
  _                 -> Signed
objectTypeFromCType _ (FloatingType DoubleRank) =
  Just (FloatingObject DoubleFormat)
objectTypeFromCType _ PointerType {} =
  Just PointerObject
objectTypeFromCType table (ArrayType element count) =
  ArrayObject <$> objectTypeFromCType table element <*> pure count
objectTypeFromCType _ FunctionType {} = Nothing
