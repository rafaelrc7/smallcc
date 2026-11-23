module Language.C.ConstantEvaluation
  ( unaryConstant, binaryConstant, convertConstant, constantTruth ) where

import           Control.Monad       (guard)
import           Data.Bits           (complement, shiftL, shiftR, xor, (.&.),
                                      (.|.))
import           Language.C.Constant
import qualified Language.C.Syntax   as C
import           Language.C.Type

constantTruth :: Constant -> Bool
constantTruth (IntegerConstant value)            = constantInteger value /= 0
constantTruth (FloatingConstant (CDouble value)) = value /= 0

boolean :: Bool -> Constant
boolean value = IntegerConstant (CInt (if value then 1 else 0))

-- Floating-to-integer conversions outside the destination's range are undefined.
-- In particular, never pass infinity or NaN to Haskell's truncate.
convertConstant :: CType -> Constant -> Maybe Constant
convertConstant target source = case target of
  FloatingType DoubleRank -> Just $ case source of
    FloatingConstant value -> FloatingConstant value
    IntegerConstant value -> FloatingConstant (CDouble (fromInteger (constantInteger value)))
  _ -> do
    (bits, signedness) <- integerRepresentation target
    value <- case source of
      IntegerConstant integer -> Just (constantInteger integer)
      FloatingConstant (CDouble floating) -> do
        guard (not (isNaN floating || isInfinite floating))
        let integer = truncate floating
            lower = if signedness == Signed then negate (2 ^ (bits - 1)) else 0
            upper = if signedness == Signed then 2 ^ (bits - 1) - 1 else 2 ^ bits - 1
        guard (integer >= lower && integer <= upper)
        pure integer
    pure $ case target of
      IntegerType rank sign -> integerConstant rank sign value
      CharacterType UnsignedCharacter -> IntegerConstant (CUChar (fromInteger value))
      CharacterType _ -> IntegerConstant (CChar (fromInteger value))
      _ -> IntegerConstant (CULong (fromInteger value))

integerRepresentation :: CType -> Maybe (Int, Signedness)
integerRepresentation (IntegerType IntRank sign)        = Just (32, sign)
integerRepresentation (IntegerType LongRank sign)       = Just (64, sign)
integerRepresentation (CharacterType UnsignedCharacter) = Just (8, Unsigned)
integerRepresentation CharacterType {}                  = Just (8, Signed)
integerRepresentation PointerType {}                    = Just (64, Unsigned)
integerRepresentation _                                 = Nothing

unaryConstant :: C.UnaryOperator -> Constant -> Maybe Constant
unaryConstant C.Not value = Just (boolean (not (constantTruth value)))
unaryConstant C.Negate (FloatingConstant (CDouble value)) = Just (FloatingConstant (CDouble (negate value)))
unaryConstant operator value@(IntegerConstant integer) = do
  result <- case operator of
    C.Negate     -> Just (negate (constantInteger integer))
    C.Complement -> Just (complement (constantInteger integer))
    _            -> Nothing
  convertConstant (constantType value) (IntegerConstant (CULong (fromInteger result)))
unaryConstant _ _ = Nothing

binaryConstant :: C.BinaryOperator -> Constant -> Constant -> Maybe Constant
binaryConstant operator left right = case (left, right) of
  (IntegerConstant x, IntegerConstant y) -> integerBinary (constantInteger x) (constantInteger y)
  (FloatingConstant (CDouble x), FloatingConstant (CDouble y)) -> floatingBinary x y
  _ -> Nothing
  where
    comparison :: Ord a => a -> a -> Maybe Constant
    comparison x y = boolean <$> case operator of
      C.EqualsTo       -> Just (x == y)
      C.NotEqualsTo    -> Just (x /= y)
      C.Less           -> Just (x < y)
      C.LessOrEqual    -> Just (x <= y)
      C.Greater        -> Just (x > y)
      C.GreaterOrEqual -> Just (x >= y)
      _                -> Nothing

    integerBinary x y = case operator of
      C.EqualsTo -> comparison x y
      C.NotEqualsTo -> comparison x y
      C.Less -> comparison x y
      C.LessOrEqual -> comparison x y
      C.Greater -> comparison x y
      C.GreaterOrEqual -> comparison x y
      _ -> do
        result <- case operator of
          C.Add           -> Just (x + y)
          C.Subtract      -> Just (x - y)
          C.Multiply      -> Just (x * y)
          C.Divide        -> guard (y /= 0) >> pure (x `quot` y)
          C.Remainder     -> guard (y /= 0) >> pure (x `rem` y)
          C.BitAnd        -> Just (x .&. y)
          C.BitOr         -> Just (x .|. y)
          C.BitXOR        -> Just (x `xor` y)
          C.BitShiftLeft  -> shift shiftL x y
          C.BitShiftRight -> shift shiftR x y
          _               -> Nothing
        convertConstant (constantType left) (IntegerConstant (CULong (fromInteger result)))

    shift operation x y = do
      (bits, _) <- integerRepresentation (constantType left)
      guard (y >= 0 && y < toInteger bits)
      pure (operation x (fromInteger y))

    floatingBinary x y = case operator of
      C.Add      -> result (x + y)
      C.Subtract -> result (x - y)
      C.Multiply -> result (x * y)
      C.Divide   -> result (x / y)
      _          -> comparison x y
      where result = Just . FloatingConstant . CDouble
