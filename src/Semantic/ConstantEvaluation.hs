{-# LANGUAGE ConstraintKinds  #-}
{-# LANGUAGE FlexibleContexts #-}

module Semantic.ConstantEvaluation (evaluateConstant) where

import           Language.C.Constant           (CIntegerConstant (CInt, CULong),
                                                Constant (..))
import           Language.C.ConstantEvaluation (binaryConstant, constantTruth,
                                                convertConstant, unaryConstant)
import           Language.C.Layout             (TypeTable, typeSize)
import           Language.C.Source             (HasSourceSpan)
import           Language.C.Syntax
import           Language.C.Type               (CType, TypeSize (..),
                                                isNumberType)
import           SemanticAnalyzer.Error        (SemanticError,
                                                SemanticErrorKind (..),
                                                semanticError)
import           SemanticAnalyzer.Phase        (TypedExpressions,
                                                expressionType)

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
  Cast annotation typ operand
    | isNumberType typ -> do
        value <- evaluateConstant table operand
        checked annotation (convertConstant typ value)
    | otherwise -> notConstant annotation
  SizeOf annotation operand -> evaluateSize table annotation (expressionType operand)
  SizeOfType annotation typ -> evaluateSize table annotation typ
  Constant _ value -> Right value
  Unary annotation operator operand -> case operator of
    AddressOf -> notConstant annotation
    Dereference -> notConstant annotation
    UnaryAssignmentOperator _ -> notConstant annotation
    _ -> evaluateConstant table operand >>= checked annotation . unaryConstant operator
  Binary _ And left right -> do
    value <- evaluateConstant table left
    if constantTruth value then truth <$> evaluateConstant table right else pure (truth value)
  Binary _ Or left right -> do
    value <- evaluateConstant table left
    if constantTruth value then pure (truth value) else truth <$> evaluateConstant table right
  Binary annotation operator left right -> do
    leftValue <- evaluateConstant table left
    rightValue <- evaluateConstant table right
    checked annotation (binaryConstant operator leftValue rightValue)
  Conditional _ condition consequent alternative -> do
    value <- evaluateConstant table condition
    evaluateConstant table (if constantTruth value then consequent else alternative)
  Var annotation _ -> notConstant annotation
  Assignment annotation _ _ _ -> notConstant annotation
  FunctionCall annotation _ _ -> notConstant annotation
  Subscript annotation _ _ -> notConstant annotation
  StringLiteral annotation _ -> notConstant annotation
  Dot annotation _ _ -> notConstant annotation
  Arrow annotation _ _ -> notConstant annotation
  where
    truth value = IntegerConstant (CInt (if constantTruth value then 1 else 0))

checked :: HasSourceSpan annotation => annotation -> Maybe Constant -> Either SemanticError Constant
checked annotation = maybe (Left (semanticError annotation InvalidConstantOperation)) Right

notConstant :: HasSourceSpan annotation => annotation -> Either SemanticError a
notConstant annotation = Left (semanticError annotation NotConstantExpression)

evaluateSize :: HasSourceSpan annotation => TypeTable -> annotation -> CType -> Either SemanticError Constant
evaluateSize table annotation typ = case typeSize table typ of
  Just (TypeSize bytes) -> Right (IntegerConstant (CULong (fromInteger bytes)))
  Nothing               -> Left (semanticError annotation IncompatibleTypes)
