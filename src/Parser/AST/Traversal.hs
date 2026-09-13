{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE TypeFamilies    #-}
{-# LANGUAGE TypeOperators   #-}

module Parser.AST.Traversal (
  UnitExpressionExtensions,
  rephaseUnitExpression,
)
where

import           Parser.AST (Exp (..), XAssignment, XBinary, XConditional,
                             XConstant, XFunctionCall, XUnary, XVar)

type UnitExpressionExtensions p =
  ( XConstant p ~ (),
    XVar p ~ (),
    XUnary p ~ (),
    XBinary p ~ (),
    XAssignment p ~ (),
    XConditional p ~ (),
    XFunctionCall p ~ ()
  )

{- | Change only the phase index of an expression whose extension fields are
unit in both phases.  The expression structure and identifiers are kept.
-}
rephaseUnitExpression ::
  (UnitExpressionExtensions from, UnitExpressionExtensions to) =>
  Exp from ->
  Exp to
rephaseUnitExpression (Constant () constant) = Constant () constant
rephaseUnitExpression (Var () identifier) = Var () identifier
rephaseUnitExpression (Unary () operator expression) =
  Unary () operator (rephaseUnitExpression expression)
rephaseUnitExpression (Binary () operator left right) =
  Binary
    ()
    operator
    (rephaseUnitExpression left)
    (rephaseUnitExpression right)
rephaseUnitExpression (Assignment () left operator right) =
  Assignment
    ()
    (rephaseUnitExpression left)
    operator
    (rephaseUnitExpression right)
rephaseUnitExpression (Conditional () condition consequent alternative) =
  Conditional
    ()
    (rephaseUnitExpression condition)
    (rephaseUnitExpression consequent)
    (rephaseUnitExpression alternative)
rephaseUnitExpression (FunctionCall () name arguments) =
  FunctionCall () name (map rephaseUnitExpression arguments)
