{-# LANGUAGE ConstraintKinds  #-}
{-# LANGUAGE FlexibleContexts #-}

module Semantic.ConstantEvaluation (evaluateConstant) where

import           Data.Bits              (complement, shiftL, shiftR, xor, (.&.),
                                         (.|.))
import           Data.Int               (Int32)
import           Language.C.Constant    (Constant (CInt))
import           Language.C.Source      (HasSourceSpan)
import           Language.C.Syntax
import           SemanticAnalyzer.Error (SemanticError, SemanticErrorKind (..),
                                         semanticError)

type SpannedExpressions p =
  ( HasSourceSpan (XConstant p), HasSourceSpan (XVar p), HasSourceSpan (XUnary p),
    HasSourceSpan (XBinary p), HasSourceSpan (XAssignment p),
    HasSourceSpan (XConditional p), HasSourceSpan (XFunctionCall p)
  )

evaluateConstant :: SpannedExpressions p => Exp p -> Either SemanticError Constant
evaluateConstant expression = case expression of
  Constant _ value -> Right value
  Unary annotation Complement operand -> unary annotation complement operand
  Unary annotation Negate operand -> unary annotation negate operand
  Unary annotation Not operand -> unary annotation (boolToInt . not . intToBool) operand
  Binary annotation operator left right -> do
    CInt leftValue <- evaluateConstant left
    CInt rightValue <- evaluateConstant right
    maybeArithmetic annotation (CInt <$> binary operator leftValue rightValue)
  Conditional _ condition consequent alternative -> do
    CInt value <- evaluateConstant condition
    evaluateConstant (if intToBool value then consequent else alternative)
  Unary annotation _ _ -> Left (semanticError annotation NotConstantExpression)
  Var annotation _ -> Left (semanticError annotation NotConstantExpression)
  Assignment annotation _ _ _ -> Left (semanticError annotation NotConstantExpression)
  FunctionCall annotation _ _ -> Left (semanticError annotation NotConstantExpression)
  where
    unary annotation operation operand = do
      CInt value <- evaluateConstant operand
      maybeArithmetic annotation (pure (CInt (operation value)))

binary :: BinaryOperator -> Int32 -> Int32 -> Maybe Int32
binary Add a b            = pure (a + b)
binary Subtract a b       = pure (a - b)
binary Multiply a b       = pure (a * b)
binary Divide _ 0         = Nothing
binary Divide a b         = pure (a `quot` b)
binary Remainder _ 0      = Nothing
binary Remainder a b      = pure (a `rem` b)
binary BitAnd a b         = pure (a .&. b)
binary BitOr a b          = pure (a .|. b)
binary BitXOR a b         = pure (a `xor` b)
binary BitShiftLeft a b   = pure (shiftL a (fromIntegral b))
binary BitShiftRight a b  = pure (shiftR a (fromIntegral b))
binary And a b            = pure (boolToInt (intToBool a && intToBool b))
binary Or a b             = pure (boolToInt (intToBool a || intToBool b))
binary EqualsTo a b       = pure (boolToInt (a == b))
binary NotEqualsTo a b    = pure (boolToInt (a /= b))
binary Less a b           = pure (boolToInt (a < b))
binary LessOrEqual a b    = pure (boolToInt (a <= b))
binary Greater a b        = pure (boolToInt (a > b))
binary GreaterOrEqual a b = pure (boolToInt (a >= b))

boolToInt :: Bool -> Int32
boolToInt True  = 1
boolToInt False = 0
intToBool :: Int32 -> Bool
intToBool 0 = False
intToBool _ = True

maybeArithmetic :: HasSourceSpan annotation => annotation -> Maybe a -> Either SemanticError a
maybeArithmetic annotation Nothing = Left (semanticError annotation InvalidConstantOperation)
maybeArithmetic _ (Just value) = Right value
