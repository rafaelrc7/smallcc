module Assembly.Symbol where

import           Assembly.IR     (FloatingFormat (DoubleFormat),
                                  IntegerFormat (Int32, Int64, Int8),
                                  ObjectType (..))
import           Data.Map        (Map)
import qualified Data.Map        as M
import           Language.C.Type (CType (ArrayType, CharacterType, FloatingType, FunctionType, IntegerType, PointerType, VoidType),
                                  CharacterKind (..), FloatingRank (DoubleRank),
                                  IntegerRank (IntRank, LongRank),
                                  Signedness (..))
import qualified Tacky.Symbol    as T

type SymbolTable = Map T.ValueName Symbol

data Symbol
  = SObjEntry ObjectStorage ObjEntry
  | SFunEntry SymbolVisibility FunEntry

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

newtype FunEntry = FunEntry
  { funIsDefined :: Bool
  }

fromTackySymbolTable :: T.SymbolTable -> SymbolTable
fromTackySymbolTable = M.map fromTackySymbol

fromTackySymbol :: T.Symbol -> Symbol
fromTackySymbol (T.Symbol (FunctionType _ _) (T.FunctionAttributes isDefined isGlobal)) =
  SFunEntry (linkageVisibility isGlobal) (FunEntry isDefined)
fromTackySymbol (T.Symbol (FunctionType _ _) _) =
  error "TACKY invariant violated: function type has object attributes"

fromTackySymbol (T.Symbol typ attrs) =
  SObjEntry storage (ObjEntry objectType)
  where
    storage = case attrs of
      T.StaticAttributes _ isGlobal -> StaticStorage (linkageVisibility isGlobal)
      T.LocalAttributes -> AutomaticStorage
      T.TemporaryAttributes -> AutomaticStorage
      T.FunctionAttributes {} -> error "TACKY invariant violated: object has function attributes"

    objectType = case objectTypeFromCType typ of
      Just value -> value
      Nothing -> error "TACKY invariant violated: unsupported backend object type"

linkageVisibility :: Bool -> SymbolVisibility
linkageVisibility True  = ExternalSymbol
linkageVisibility False = InternalSymbol

objectTypeFromCType :: CType -> Maybe ObjectType
objectTypeFromCType VoidType = Nothing
objectTypeFromCType (IntegerType rank signedness) =
  Just . IntegerObject $ case rank of
    IntRank  -> Int32 signedness
    LongRank -> Int64 signedness
objectTypeFromCType (CharacterType kind) = Just . IntegerObject $ Int8 $ case kind of
  UnsignedCharacter -> Unsigned
  _                 -> Signed
objectTypeFromCType (FloatingType DoubleRank) =
  Just (FloatingObject DoubleFormat)
objectTypeFromCType PointerType {} =
  Just PointerObject
objectTypeFromCType (ArrayType element count) =
  ArrayObject <$> objectTypeFromCType element <*> pure count
objectTypeFromCType FunctionType {} = Nothing
