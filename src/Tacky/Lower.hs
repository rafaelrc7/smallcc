{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Tacky.Lower (lowerProgram) where

import           Control.Monad              (forM_, void)
import           Control.Monad.State.Strict (execState, gets, modify')
import qualified Data.Map                   as Map
import           Data.Maybe                 (fromMaybe, mapMaybe)
import qualified Data.Text                  as Text
import           Language.C.Annotation      (HasType (getType))
import           Language.C.Constant        (Constant (CInt))
import           Language.C.Name            (Identifier, LabelName (..),
                                             TemporaryId (..), UniqueId (..),
                                             identifierText)
import qualified Language.C.Syntax          as C
import           Language.C.Type            (CType (IntType))
import           Numeric.Natural            (Natural)
import qualified Semantic.Symbol            as Semantic
import           SemanticAnalyzer.Phase     (HasResolvedLabel (resolvedLabel),
                                             HasSwitchMetadata (..),
                                             LowerablePhase, SwitchLabel (..))
import           Tacky.IR

data LowerState = LowerState
  { currentFunction :: Identifier,
    nextTemporary   :: Natural,
    nextLabel       :: Natural,
    symbols         :: SymbolTable,
    instructions    :: [Instruction]
  }

lowerProgram :: LowerablePhase p => Semantic.SymbolTable -> C.Program p -> TackyResult
lowerProgram semanticSymbols (C.Program declarations) =
  TackyResult (Program (mapMaybe (lowerTopLevel initialSymbols) declarations ++ lowerStaticVariables initialSymbols)) finalSymbols
  where
    initialSymbols = convertSymbols semanticSymbols
    lowered = mapMaybe (lowerFunctionState initialSymbols) declarations
    finalSymbols = foldl (\table state -> Map.union (symbols state) table) initialSymbols lowered

lowerTopLevel table (C.FunDecl function) = fst <$> lowerFunction table function
lowerTopLevel _ (C.VarDecl _)            = Nothing

lowerFunctionState table (C.FunDecl function) = snd <$> lowerFunction table function
lowerFunctionState _ (C.VarDecl _) = Nothing

lowerFunction _ (C.FunctionDeclaration _ _ _ Nothing _) = Nothing
lowerFunction table (C.FunctionDeclaration _ name parameters (Just body) _) =
  Just (Function name global parameters (instructions state ++ [Return (Constant (CInt 0))]), state)
  where
    initial = LowerState name 1 1 table []
    state = execState (lowerBlock body) initial
    global = case Map.lookup (NamedValue name) table of
      Just (Symbol _ (FunctionAttributes _ value)) -> value
      _                                            -> False

convertSymbols :: Semantic.SymbolTable -> SymbolTable
convertSymbols = Map.fromList . map convert . Map.toList
  where
    convert (name, Semantic.Symbol typ attributes) =
      (NamedValue name, Symbol typ (case attributes of
        Semantic.FunctionAttrs defined global -> FunctionAttributes defined global
        Semantic.StaticAttrs initial global -> StaticAttributes (convertInitial initial) global
        Semantic.LocalAttrs -> LocalAttributes))

    convertInitial (Semantic.Initial value) = Initial value
    convertInitial Semantic.Tentative       = Tentative
    convertInitial Semantic.NoInitializer   = NoInitializer

lowerStaticVariables :: SymbolTable -> [TopLevel]
lowerStaticVariables = mapMaybe lower . Map.toList
  where
    lower (NamedValue name, Symbol _ (StaticAttributes initial global)) = case initial of
      Initial value -> Just (StaticVariable name global value)
      Tentative     -> Just (StaticVariable name global (CInt 0))
      NoInitializer -> Nothing
    lower _ = Nothing

emit instruction = modify' (\state -> state {instructions = instructions state ++ [instruction]})
emitMany values = modify' (\state -> state {instructions = instructions state ++ values})

newTemporary typ = do
  function <- gets currentFunction
  unique <- gets nextTemporary
  let identifier = TemporaryId function (UniqueId unique)
      name = TemporaryValue identifier
  modify' (\state -> state
    { nextTemporary = unique + 1,
      symbols = Map.insert name (Symbol typ TemporaryAttributes) (symbols state)
    })
  pure (Variable name)

newLabelWith caption = do
  function <- gets currentFunction
  unique <- gets nextLabel
  modify' (\state -> state {nextLabel = unique + 1})
  pure (LabelName (identifierText function <> ".." <> caption <> ".." <> Text.pack (show unique)))

appendLabel (LabelName label) suffix = LabelName (label <> suffix)

lowerBlock (C.Block items) = mapM_ lowerBlockItem items
lowerBlockItem item = case item of
  C.BlockDeclaration declaration -> lowerDeclaration declaration
  C.BlockStatement statement     -> lowerStatement statement

lowerDeclaration declaration = case declaration of
  C.FunDecl _ -> pure ()
  C.VarDecl (C.VarDeclaration _ _ Nothing _) -> pure ()
  C.VarDecl (C.VarDeclaration _ _ _ (Just C.Static)) -> pure ()
  C.VarDecl (C.VarDeclaration _ _ _ (Just C.Extern)) -> pure ()
  C.VarDecl (C.VarDeclaration _ name (Just initialiser) _) -> do
    value <- lowerExpression initialiser
    emit (Copy value (Variable (NamedValue name)))

lowerStatement statement = case statement of
  C.LabeledStatement label body -> lowerCLabel label >> lowerStatement body
  C.UnlabeledStatement body     -> lowerUnlabeled body

lowerCLabel label = case label of
  C.Label annotation _ -> emit (Label (resolvedLabel annotation))
  C.Case annotation _  -> emit (Label (resolvedLabel annotation))
  C.Default annotation -> emit (Label (resolvedLabel annotation))

lowerUnlabeled statement = case statement of
  C.Null _ -> pure ()
  C.Return _ expression -> lowerExpression expression >>= emit . Return
  C.Expression _ expression -> void (lowerExpression expression)
  C.Goto annotation _ -> emit (Jump (resolvedLabel annotation))
  C.Compound _ block -> lowerBlock block
  C.Switch annotation expression body -> lowerSwitch annotation expression body
  C.If _ condition consequent Nothing -> do
    conditionValue <- lowerExpression condition
    end <- newLabelWith "end"
    emit (JumpIfZero conditionValue end)
    lowerStatement consequent
    emit (Label end)
  C.If _ condition consequent (Just alternative) -> do
    conditionValue <- lowerExpression condition
    alternativeLabel <- newLabelWith "else"
    end <- newLabelWith "end"
    emit (JumpIfZero conditionValue alternativeLabel)
    lowerStatement consequent
    emitMany [Jump end, Label alternativeLabel]
    lowerStatement alternative
    emit (Label end)
  C.DoWhile annotation body condition -> do
    let base = resolvedLabel annotation
        start = appendLabel base "_start"
        continue = appendLabel base "_continue"
        breakLabel = appendLabel base "_break"
    emit (Label start)
    lowerStatement body
    emit (Label continue)
    value <- lowerExpression condition
    emitMany [JumpIfNotZero value start, Label breakLabel]
  C.While annotation condition body -> do
    let base = resolvedLabel annotation
        continue = appendLabel base "_continue"
        breakLabel = appendLabel base "_break"
    emit (Label continue)
    value <- lowerExpression condition
    emit (JumpIfZero value breakLabel)
    lowerStatement body
    emitMany [Jump continue, Label breakLabel]
  C.For annotation initial condition post body -> do
    let base = resolvedLabel annotation
        start = appendLabel base "_start"
        continue = appendLabel base "_continue"
        breakLabel = appendLabel base "_break"
    lowerForInit initial
    emit (Label start)
    value <- maybe (pure (Constant (CInt 1))) lowerExpression condition
    emit (JumpIfZero value breakLabel)
    lowerStatement body
    emit (Label continue)
    mapM_ lowerExpression post
    emitMany [Jump start, Label breakLabel]
  C.Break annotation -> emit (Jump (appendLabel (resolvedLabel annotation) "_break"))
  C.Continue annotation -> emit (Jump (appendLabel (resolvedLabel annotation) "_continue"))

lowerSwitch annotation expression body = do
  let base = switchLabel annotation
      labels = switchLabels annotation
      breakLabel = appendLabel base "_break"
      defaultLabel = fromMaybe breakLabel (Map.lookup SDefault labels)
  value <- lowerExpression expression
  forM_ (Map.toList labels) $ \case
    (SDefault, _) -> pure ()
    (SCase constant, caseLabel) -> do
      temporary <- newTemporary IntType
      emitMany [Binary EqualsTo value (Constant constant) temporary, JumpIfNotZero temporary caseLabel]
  emit (Jump defaultLabel)
  lowerStatement body
  emit (Label breakLabel)

lowerForInit initial = case initial of
  C.InitDecl declaration -> lowerDeclaration (C.VarDecl declaration)
  C.InitExp expression   -> mapM_ lowerExpression expression

lowerExpression expression = case expression of
  C.Constant _ value -> pure (Constant value)
  C.Var _ name -> pure (Variable (NamedValue name))
  C.Conditional annotation condition consequent alternative -> do
    conditionValue <- lowerExpression condition
    result <- newTemporary (getType annotation)
    alternativeLabel <- newLabelWith "alternative"
    end <- newLabelWith "end"
    emit (JumpIfZero conditionValue alternativeLabel)
    consequentValue <- lowerExpression consequent
    emitMany [Copy consequentValue result, Jump end, Label alternativeLabel]
    alternativeValue <- lowerExpression alternative
    emitMany [Copy alternativeValue result, Label end]
    pure result
  C.Unary annotation C.Complement operand -> lowerUnary (getType annotation) Complement operand
  C.Unary annotation C.Negate operand -> lowerUnary (getType annotation) Negate operand
  C.Unary annotation C.Not operand -> lowerUnary (getType annotation) Not operand
  C.Unary _ (C.UnaryAssignmentOperator C.PreDecrement) operand -> lowerPreAssignment Subtract operand
  C.Unary _ (C.UnaryAssignmentOperator C.PreIncrement) operand -> lowerPreAssignment Add operand
  C.Unary annotation (C.UnaryAssignmentOperator C.PostDecrement) operand -> lowerPostAssignment (getType annotation) Subtract operand
  C.Unary annotation (C.UnaryAssignmentOperator C.PostIncrement) operand -> lowerPostAssignment (getType annotation) Add operand
  C.Binary _ C.And left right -> lowerAnd left right
  C.Binary _ C.Or left right -> lowerOr left right
  C.Binary annotation operator left right -> lowerBinary (getType annotation) (binaryOperator operator) left right
  C.Assignment _ left C.Assign right -> do
    destination <- lowerExpression left
    source <- lowerExpression right
    emit (Copy source destination)
    pure destination
  C.Assignment annotation left operator right -> do
    destination <- lowerExpression left
    source <- lowerExpression right
    temporary <- newTemporary (getType annotation)
    emitMany [Binary (assignmentOperator operator) destination source temporary, Copy temporary destination]
    pure destination
  C.FunctionCall annotation name arguments -> do
    values <- mapM lowerExpression arguments
    result <- newTemporary (getType annotation)
    emit (FunCall name values result)
    pure result

lowerUnary typ operator operand = do
  source <- lowerExpression operand
  destination <- newTemporary typ
  emit (Unary operator source destination)
  pure destination

lowerPreAssignment operator operand = do
  destination <- lowerExpression operand
  emit (Binary operator destination (Constant (CInt 1)) destination)
  pure destination

lowerPostAssignment typ operator operand = do
  destination <- lowerExpression operand
  temporary <- newTemporary typ
  emitMany [Copy destination temporary, Binary operator destination (Constant (CInt 1)) destination]
  pure temporary

lowerBinary typ operator left right = do
  leftValue <- lowerExpression left
  rightValue <- lowerExpression right
  destination <- newTemporary typ
  emit (Binary operator leftValue rightValue destination)
  pure destination

lowerAnd left right = do
  leftValue <- lowerExpression left
  falseLabel <- newLabelWith "and_false"
  end <- newLabelWith "and_end"
  result <- newTemporary IntType
  emit (JumpIfZero leftValue falseLabel)
  rightValue <- lowerExpression right
  emitMany [JumpIfZero rightValue falseLabel, Copy (Constant (CInt 1)) result, Jump end,
            Label falseLabel, Copy (Constant (CInt 0)) result, Label end]
  pure result

lowerOr left right = do
  leftValue <- lowerExpression left
  trueLabel <- newLabelWith "or_true"
  end <- newLabelWith "or_end"
  result <- newTemporary IntType
  emit (JumpIfNotZero leftValue trueLabel)
  rightValue <- lowerExpression right
  emitMany [JumpIfNotZero rightValue trueLabel, Copy (Constant (CInt 0)) result, Jump end,
            Label trueLabel, Copy (Constant (CInt 1)) result, Label end]
  pure result

binaryOperator operator = case operator of
  C.BitOr -> BitOr; C.BitXOR -> BitXOR; C.BitAnd -> BitAnd; C.EqualsTo -> EqualsTo
  C.NotEqualsTo -> NotEqualsTo; C.Less -> Less; C.LessOrEqual -> LessOrEqual
  C.Greater -> Greater; C.GreaterOrEqual -> GreaterOrEqual; C.BitShiftLeft -> BitShiftLeft
  C.BitShiftRight -> BitShiftRight; C.Add -> Add; C.Subtract -> Subtract
  C.Multiply -> Multiply; C.Divide -> Divide; C.Remainder -> Remainder
  C.And -> error "logical and is lowered separately"; C.Or -> error "logical or is lowered separately"

assignmentOperator operator = case operator of
  C.AddAssign -> Add; C.SubAssign -> Subtract; C.MulAssign -> Multiply
  C.DivAssign -> Divide; C.RemAssign -> Remainder; C.BitAndAssign -> BitAnd
  C.BitOrAssign -> BitOr; C.BitXORAssign -> BitXOR; C.BitShiftLeftAssign -> BitShiftLeft
  C.BitShiftRightAssign -> BitShiftRight; C.Assign -> error "plain assignment is lowered separately"
