{-# LANGUAGE ConstraintKinds  #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase       #-}

module Semantic.ConstantEvaluation (evaluateConstant) where

import           Control.Arrow          ((>>>))
import           Data.Bits              (complement, shiftL, shiftR, xor, (.&.),
                                         (.|.))
import           Language.C.Constant    (CIntegerConstant (..), Constant (..),
                                         constantInteger, constantMap,
                                         constantVal, constantZip, constantZip')
import           Language.C.Source      (HasSourceSpan)
import           Language.C.Syntax
import           Language.C.Type        (CType (FunctionType, IntegerType),
                                         IntegerRank (IntRank, LongRank),
                                         Signedness (Signed, Unsigned))
import           SemanticAnalyzer.Error (SemanticError, SemanticErrorKind (..),
                                         semanticError)

type SpannedExpressions p =
  ( HasSourceSpan (XConstant p), HasSourceSpan (XVar p), HasSourceSpan (XUnary p),
    HasSourceSpan (XBinary p), HasSourceSpan (XAssignment p),
    HasSourceSpan (XConditional p), HasSourceSpan (XFunctionCall p), HasSourceSpan (XCast p)
  )

evaluateConstant :: SpannedExpressions p => Exp p -> Either SemanticError Constant
evaluateConstant expression = case expression of
  Cast _ (IntegerType IntRank  Signed)   expr -> cast CInt <$> evaluateConstant expr
  Cast _ (IntegerType IntRank  Unsigned) expr -> cast CUInt <$> evaluateConstant expr
  Cast _ (IntegerType LongRank Signed)   expr -> cast CLong <$> evaluateConstant expr
  Cast _ (IntegerType LongRank Unsigned) expr -> cast CULong <$> evaluateConstant expr
  Cast annotation (FunctionType _ _) _    -> Left (semanticError annotation NotConstantExpression)

  Constant _ value -> Right value

  Unary _ Complement operand -> constantMap complement <$> evaluateConstant operand
  Unary _ Negate     operand -> constantMap negate <$> evaluateConstant operand
  Unary _ Not        operand -> boolToConstant . not . constantToBool <$> evaluateConstant operand
  Unary annotation (UnaryAssignmentOperator _) _ -> Left (semanticError annotation NotConstantExpression)

  Binary _ And left right ->
    evaluateConstant left >>= (\case
      True -> boolToConstant . constantToBool <$> evaluateConstant right
      False -> pure (boolToConstant False)) . constantToBool
  Binary _ Or left right ->
    evaluateConstant left >>= (constantToBool >>> \case
      True -> pure (boolToConstant True)
      False -> boolToConstant . constantToBool <$> evaluateConstant right)
  Binary annotation operator left right -> do
    leftValue <- evaluateConstant left
    rightValue <- evaluateConstant right
    maybeArithmetic annotation $ case operator of
      Add            -> constantZip' (+) leftValue rightValue
      Subtract       -> constantZip' (-) leftValue rightValue
      Multiply       -> constantZip' (*) leftValue rightValue
      BitAnd         -> constantZip' (.&.) leftValue rightValue
      BitOr          -> constantZip' (.|.) leftValue rightValue
      BitXOR         -> constantZip' xor leftValue rightValue
      Divide         -> constantZip safeQuot leftValue rightValue
      Remainder      -> constantZip safeRem leftValue rightValue
      BitShiftLeft   -> Just $ constantMap (`shiftL` (constantVal rightValue :: Int)) leftValue
      BitShiftRight  -> Just $ constantMap (`shiftR` (constantVal rightValue :: Int)) leftValue
      EqualsTo       -> Just . boolToConstant $ constantInteger leftValue == constantVal rightValue
      NotEqualsTo    -> Just . boolToConstant $ constantInteger leftValue /= constantVal rightValue
      Less           -> Just . boolToConstant $ constantInteger leftValue < constantVal rightValue
      LessOrEqual    -> Just . boolToConstant $ constantInteger leftValue <= constantVal rightValue
      Greater        -> Just . boolToConstant $ constantInteger leftValue > constantVal rightValue
      GreaterOrEqual -> Just . boolToConstant $ constantInteger leftValue >= constantVal rightValue

  Conditional _ condition consequent alternative -> do
    condition' <- constantToBool <$> evaluateConstant condition
    evaluateConstant $
      if condition'
        then consequent
        else alternative

  Var          annotation _     -> Left (semanticError annotation NotConstantExpression)
  Assignment   annotation _ _ _ -> Left (semanticError annotation NotConstantExpression)
  FunctionCall annotation _ _   -> Left (semanticError annotation NotConstantExpression)

boolToInt :: Integral a => Bool -> a
boolToInt True  = 1
boolToInt False = 0

intToBool :: Integral a => a -> Bool
intToBool 0 = False
intToBool _ = True

constantToBool :: Constant -> Bool
constantToBool = intToBool . (constantVal :: Constant -> Integer)

boolToConstant :: Bool -> Constant
boolToConstant = IntegerConstant . CInt . boolToInt

safeQuot :: Integral a => a -> a -> Maybe a
safeQuot _        0       = Nothing
safeQuot dividend divisor = Just $ dividend `quot` divisor

safeRem :: Integral a => a -> a -> Maybe a
safeRem _        0       = Nothing
safeRem dividend divisor = Just $ dividend `rem` divisor

cast :: Num a => (a -> CIntegerConstant) -> Constant -> Constant
cast c = IntegerConstant . c . fromIntegral . constantInteger

maybeArithmetic :: HasSourceSpan annotation => annotation -> Maybe a -> Either SemanticError a
maybeArithmetic annotation Nothing = Left (semanticError annotation InvalidConstantOperation)
maybeArithmetic _ (Just value) = Right value
