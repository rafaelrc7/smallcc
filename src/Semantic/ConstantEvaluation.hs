{-# LANGUAGE ConstraintKinds  #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase       #-}
{-# LANGUAGE RankNTypes       #-}

module Semantic.ConstantEvaluation (evaluateConstant) where

import           Control.Arrow          ((>>>))
import           Data.Bits              (Bits, complement, shiftL, shiftR, xor,
                                         (.&.), (.|.))
import           Language.C.Constant    (CFloatingConstant (..),
                                         CIntegerConstant (..), Constant (..),
                                         constantInteger, floatingConstantVal,
                                         integerConstantMap, integerConstantVal,
                                         integerConstantZip)
import           Language.C.Layout      (TypeTable, typeSize)
import           Language.C.Source      (HasSourceSpan)
import           Language.C.Syntax
import           Language.C.Type        (CType (..), CharacterKind (..),
                                         FloatingRank (DoubleRank),
                                         IntegerRank (IntRank, LongRank),
                                         Signedness (Signed, Unsigned),
                                         TypeSize (..))
import           SemanticAnalyzer.Error (SemanticError, SemanticErrorKind (..),
                                         semanticError)
import           SemanticAnalyzer.Phase (TypedExpressions, expressionType)

type SpannedExpressions p =
  ( HasSourceSpan (XConstant p), HasSourceSpan (XVar p), HasSourceSpan (XUnary p),
    HasSourceSpan (XBinary p), HasSourceSpan (XAssignment p),
    HasSourceSpan (XConditional p), HasSourceSpan (XFunctionCall p), HasSourceSpan (XCast p),
    HasSourceSpan (XSubscript p), HasSourceSpan (XStringLiteral p),
    HasSourceSpan (XSizeOf p), HasSourceSpan (XSizeOfType p),
    HasSourceSpan (XDot p), HasSourceSpan (XArrow p)
  )

evaluateConstant :: (SpannedExpressions p, TypedExpressions p) => TypeTable -> Exp p -> Either SemanticError Constant
evaluateConstant table expression = case expression of
  Cast _ (IntegerType IntRank  Signed)   expr -> castInteger CInt <$> evaluateConstant table expr
  Cast _ (IntegerType IntRank  Unsigned) expr -> castInteger CUInt <$> evaluateConstant table expr
  Cast _ (IntegerType LongRank Signed)   expr -> castInteger CLong <$> evaluateConstant table expr
  Cast _ (IntegerType LongRank Unsigned) expr -> castInteger CULong <$> evaluateConstant table expr
  Cast _ (CharacterType UnsignedCharacter) expr -> castInteger CUChar <$> evaluateConstant table expr
  Cast _ (CharacterType _) expr -> castInteger CChar <$> evaluateConstant table expr
  Cast _ (FloatingType DoubleRank)       expr -> castDouble <$> evaluateConstant table expr
  Cast annotation PointerType {} _       -> Left (semanticError annotation NotConstantExpression)
  Cast annotation (FunctionType _ _) _   -> Left (semanticError annotation NotConstantExpression)
  Cast annotation VoidType _            -> Left (semanticError annotation NotConstantExpression)
  Cast annotation ArrayType {} _        -> Left (semanticError annotation NotConstantExpression)
  Cast annotation AggregateType {} _    -> Left (semanticError annotation NotConstantExpression)

  SizeOf annotation operand -> evaluateSize table annotation (expressionType operand)
  SizeOfType annotation typ -> evaluateSize table annotation typ

  Constant _ value -> Right value

  Unary annotation Complement operand -> do
    value <- evaluateConstant table operand
    integerConstant <- integerOrError annotation value
    pure $ IntegerConstant (integerConstantMap complement integerConstant)
  Unary _ Negate operand -> negateConstant <$> evaluateConstant table operand
  Unary _ Not        operand -> boolToConstant . not . constantToBool <$> evaluateConstant table operand
  Unary annotation AddressOf _ -> Left (semanticError annotation NotConstantExpression)
  Unary annotation Dereference _ -> Left (semanticError annotation NotConstantExpression)
  Unary annotation (UnaryAssignmentOperator _) _ -> Left (semanticError annotation NotConstantExpression)

  Binary _ And left right ->
    evaluateConstant table left >>= (\case
      True -> boolToConstant . constantToBool <$> evaluateConstant table right
      False -> pure (boolToConstant False)) . constantToBool
  Binary _ Or left right ->
    evaluateConstant table left >>= (constantToBool >>> \case
      True -> pure (boolToConstant True)
      False -> boolToConstant . constantToBool <$> evaluateConstant table right)
  Binary annotation operator left right -> do
    leftValue <- evaluateConstant table left
    rightValue <- evaluateConstant table right
    evaluateBinary annotation operator leftValue rightValue

  Conditional _ condition consequent alternative -> do
    condition' <- constantToBool <$> evaluateConstant table condition
    evaluateConstant table $
      if condition'
        then consequent
        else alternative

  Var          annotation _     -> Left (semanticError annotation NotConstantExpression)
  Assignment   annotation _ _ _ -> Left (semanticError annotation NotConstantExpression)
  FunctionCall annotation _ _   -> Left (semanticError annotation NotConstantExpression)
  Subscript    annotation _ _   -> Left (semanticError annotation NotConstantExpression)
  StringLiteral annotation _    -> Left (semanticError annotation NotConstantExpression)
  Dot annotation _ _            -> Left (semanticError annotation NotConstantExpression)
  Arrow annotation _ _          -> Left (semanticError annotation NotConstantExpression)

evaluateSize :: HasSourceSpan annotation => TypeTable -> annotation -> CType -> Either SemanticError Constant
evaluateSize table annotation typ = case typeSize table typ of
  Just (TypeSize bytes) -> Right (IntegerConstant (CULong (fromInteger bytes)))
  Nothing               -> Left (semanticError annotation IncompatibleTypes)

boolToInt :: Integral a => Bool -> a
boolToInt True  = 1
boolToInt False = 0

intToBool :: Integral a => a -> Bool
intToBool 0 = False
intToBool _ = True

constantToBool :: Constant -> Bool
constantToBool (IntegerConstant value)  = intToBool (constantInteger value)
constantToBool (FloatingConstant value) = floatingConstantVal value /= 0

boolToConstant :: Bool -> Constant
boolToConstant = IntegerConstant . CInt . boolToInt

safeQuot :: Integral a => a -> a -> Maybe a
safeQuot _        0       = Nothing
safeQuot dividend divisor = Just $ dividend `quot` divisor

safeRem :: Integral a => a -> a -> Maybe a
safeRem _        0       = Nothing
safeRem dividend divisor = Just $ dividend `rem` divisor

integerOrError :: HasSourceSpan annotation => annotation -> Constant -> Either SemanticError CIntegerConstant
integerOrError _ (IntegerConstant value) = Right value
integerOrError annotation (FloatingConstant _) = Left (semanticError annotation InvalidConstantOperation)

negateConstant :: Constant -> Constant
negateConstant (IntegerConstant value) = IntegerConstant (integerConstantMap negate value)
negateConstant (FloatingConstant (CDouble value)) = FloatingConstant (CDouble (-value))

castInteger :: Integral a => (a -> CIntegerConstant) -> Constant -> Constant
castInteger constructor = IntegerConstant . constructor . fromInteger . constantAsInteger

castDouble :: Constant -> Constant
castDouble (IntegerConstant value) = FloatingConstant (CDouble (fromIntegral (constantInteger value)))
castDouble (FloatingConstant value) = FloatingConstant value

constantAsInteger :: Constant -> Integer
constantAsInteger (IntegerConstant value) = constantInteger value
constantAsInteger (FloatingConstant value) = truncate (floatingConstantVal value)

evaluateBinary :: HasSourceSpan annotation => annotation -> BinaryOperator -> Constant -> Constant -> Either SemanticError Constant
evaluateBinary annotation operator left right = case operator of
  Add            -> arithmetic (+)
  Subtract       -> arithmetic (-)
  Multiply       -> arithmetic (*)
  Divide         -> divide
  Remainder      -> integerBinary' safeRem
  BitAnd         -> integerBinary (.&.)
  BitOr          -> integerBinary (.|.)
  BitXOR         -> integerBinary xor
  BitShiftLeft   -> shift shiftL
  BitShiftRight  -> shift shiftR
  EqualsTo       -> comparison (==)
  NotEqualsTo    -> comparison (/=)
  Less           -> comparison (<)
  LessOrEqual    -> comparison (<=)
  Greater        -> comparison (>)
  GreaterOrEqual -> comparison (>=)
  And            -> error "short-circuit operators are evaluated above"
  Or             -> error "short-circuit operators are evaluated above"
  where
    invalid = Left (semanticError annotation InvalidConstantOperation)

    arithmetic :: (forall a. Num a => a -> a -> a) -> Either SemanticError Constant
    arithmetic op = case (left, right) of
      (IntegerConstant leftValue, IntegerConstant rightValue) ->
        IntegerConstant <$> maybeArithmetic annotation (integerConstantZip (\x y -> Just (x `op` y)) leftValue rightValue)
      (FloatingConstant (CDouble leftValue), FloatingConstant (CDouble rightValue)) ->
        Right $ FloatingConstant (CDouble (leftValue `op` rightValue))
      _ -> invalid

    comparison :: (forall a. Ord a => a -> a -> Bool) -> Either SemanticError Constant
    comparison op = case (left, right) of
      (IntegerConstant leftValue, IntegerConstant rightValue) ->
        Right . boolToConstant $ constantInteger leftValue `op` constantInteger rightValue
      (FloatingConstant (CDouble leftValue), FloatingConstant (CDouble rightValue)) ->
        Right . boolToConstant $ leftValue `op` rightValue
      _ -> invalid

    divide = case (left, right) of
      (IntegerConstant leftValue, IntegerConstant rightValue) ->
        IntegerConstant <$> maybeArithmetic annotation (integerConstantZip safeQuot leftValue rightValue)
      (FloatingConstant (CDouble leftValue), FloatingConstant (CDouble rightValue)) ->
        Right $ FloatingConstant (CDouble (leftValue / rightValue))
      _ -> invalid

    integerBinary :: (forall a. (Integral a, Bits a) => a -> a -> a) -> Either SemanticError Constant
    integerBinary operation = integerBinary' ((Just .) . operation)

    integerBinary' :: (forall a. (Integral a, Bits a) => a -> a -> Maybe a) -> Either SemanticError Constant
    integerBinary' operation = case (left, right) of
      (IntegerConstant leftValue, IntegerConstant rightValue) ->
        IntegerConstant <$> maybeArithmetic annotation (integerConstantZip operation leftValue rightValue)
      _ -> invalid

    shift :: (forall a. (Integral a, Bits a) => a -> Int -> a) -> Either SemanticError Constant
    shift operation = case (left, right) of
      (IntegerConstant leftValue, IntegerConstant rightValue) ->
        Right $ IntegerConstant (integerConstantMap (`operation` (integerConstantVal rightValue :: Int)) leftValue)
      _ -> invalid

maybeArithmetic :: HasSourceSpan annotation => annotation -> Maybe a -> Either SemanticError a
maybeArithmetic annotation Nothing = Left (semanticError annotation InvalidConstantOperation)
maybeArithmetic _ (Just value) = Right value
