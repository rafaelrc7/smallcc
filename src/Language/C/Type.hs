{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE OverloadedStrings #-}

module Language.C.Type
  ( CType (..),
    AggregateKind (..),
    IntegerRank (..),
    CharacterKind (..),
    FloatingRank(..),
    Signedness (..),
    TypeSize (..),
    typeSignedness,
    isIntegerType,
    isFloatingType,
    isNumberType,
    isPointerType,
    isArrayType,
    isScalarType,
    getCommonType,
  )
where
import           Data.Text       (Text)
import qualified Data.Text       as T
import           Language.C.Name (TagName)
import           Pretty          (PrettyPrinter (..))

data CType
  = VoidType
  | IntegerType IntegerRank Signedness
  | CharacterType CharacterKind
  | FloatingType FloatingRank
  | PointerType CType
  | ArrayType CType Integer
  | FunctionType [CType] CType
  | AggregateType AggregateKind TagName
  deriving (Show, Eq, Ord)

data AggregateKind = StructureKind | UnionKind
  deriving (Show, Eq, Ord)

data Signedness
  = Unsigned
  | Signed
  deriving (Show, Eq, Ord)

data IntegerRank
  = IntRank
  | LongRank
  deriving (Show, Eq, Ord, Enum, Bounded)

data CharacterKind = PlainCharacter | SignedCharacter | UnsignedCharacter
  deriving (Show, Eq, Ord)

data FloatingRank
  = DoubleRank
  deriving (Show, Eq, Ord, Enum, Bounded)

newtype TypeSize = TypeSize {typeSizeBytes :: Integer}
  deriving (Show, Eq, Ord)

instance PrettyPrinter CType where
  pretty :: CType -> Text
  pretty VoidType                       = "void"
  pretty (AggregateType kind tag) = (case kind of StructureKind -> "struct "; UnionKind -> "union ") <> pretty tag
  pretty (IntegerType IntRank Signed)    = "int"
  pretty (IntegerType IntRank Unsigned)  = "unsigned int"
  pretty (IntegerType LongRank Signed)   = "long int"
  pretty (IntegerType LongRank Unsigned) = "unsigned long int"
  pretty (CharacterType PlainCharacter) = "char"
  pretty (CharacterType SignedCharacter) = "signed char"
  pretty (CharacterType UnsignedCharacter) = "unsigned char"
  pretty (FloatingType DoubleRank)       = "double"
  pretty (PointerType typ)               = pretty typ <> "*"
  pretty (ArrayType typ arrayLength)     = pretty typ <> "[" <> pretty arrayLength <> "]"
  pretty (FunctionType params ret) =
    pretty ret <> " ()" <> "(" <> T.intercalate ", " (map pretty params) <> ")"

typeSignedness :: CType -> Maybe Signedness
typeSignedness VoidType                          = Nothing
typeSignedness AggregateType {}                  = Nothing
typeSignedness (IntegerType _ signedness)        = Just signedness
typeSignedness (CharacterType UnsignedCharacter) = Just Unsigned
typeSignedness CharacterType {}                  = Just Signed
typeSignedness (FloatingType _)                  = Nothing
typeSignedness PointerType {}                    = Nothing
typeSignedness ArrayType {}                      = Nothing
typeSignedness FunctionType {}                   = Nothing

isIntegerType :: CType -> Bool
isIntegerType (IntegerType _ _) = True
isIntegerType CharacterType {}  = True
isIntegerType _                 = False

isFloatingType :: CType -> Bool
isFloatingType (FloatingType _) = True
isFloatingType _                = False

isPointerType :: CType -> Bool
isPointerType PointerType {} = True
isPointerType _              = False

isArrayType :: CType -> Bool
isArrayType ArrayType {} = True
isArrayType _            = False

isNumberType :: CType -> Bool
isNumberType typ = isIntegerType typ || isFloatingType typ

isScalarType :: CType -> Bool
isScalarType typ = isNumberType typ || isPointerType typ

getCommonType :: CType -> CType -> Maybe CType
getCommonType typ1 typ2 | typ1 == typ2 =
  Just typ1
getCommonType CharacterType {} CharacterType {} = Just (IntegerType IntRank Signed)
getCommonType CharacterType {} integer@IntegerType {} = Just integer
getCommonType integer@IntegerType {} CharacterType {} = Just integer
getCommonType CharacterType {} floating@FloatingType {} = Just floating
getCommonType floating@FloatingType {} CharacterType {} = Just floating
getCommonType typ@(FloatingType _) (IntegerType _ _) =
  Just typ
getCommonType (IntegerType _ _) typ@(FloatingType _) =
  Just typ
getCommonType (FloatingType r1) (FloatingType r2) =
  Just $ FloatingType (max r1 r2)
getCommonType (IntegerType r1 s1) (IntegerType r2 s2) =
  Just $ getCommonIntegerType (r1, s1) (r2, s2)
getCommonType _ _ =
  Nothing

getCommonIntegerType :: (IntegerRank, Signedness) -> (IntegerRank, Signedness) -> CType
getCommonIntegerType (r1, s1) (r2, s2)
  | s1 == s2 = IntegerType (max r1 r2) s1

  | s1 == Unsigned && r1 >= r2 = IntegerType r1 s1
  | s2 == Unsigned && r2 >= r1 = IntegerType r2 s2

  | s1 == Signed && r1 > r2 = IntegerType r1 s1
  | s2 == Signed && r2 > r1 = IntegerType r2 s2

  | s1 == Signed = IntegerType r1 Unsigned
  | otherwise = IntegerType r2 Unsigned

