{-# LANGUAGE FlexibleContexts #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Semantic.SwitchResolution (resolveSwitches) where

import           Control.Monad.Except        (MonadError (throwError),
                                              runExcept)
import           Control.Monad.State.Strict  (evalStateT, gets, modify')
import           Data.Map                    (Map)
import qualified Data.Map                    as Map
import           Language.C.Annotation       (Annotated (..))
import           Language.C.Name             (LabelName)
import           Language.C.Syntax
import           Semantic.ConstantEvaluation (evaluateConstant)
import           SemanticAnalyzer.Error      (SemanticError,
                                              SemanticErrorKind (..),
                                              semanticError)
import           SemanticAnalyzer.Phase      (ControlFlowResolved,
                                              SwitchLabel (..), SwitchResolved)

newtype SwitchState = SwitchState {currentLabels :: Maybe (Map SwitchLabel LabelName)}
resolveSwitches :: Program ControlFlowResolved -> Either SemanticError (Program SwitchResolved)
resolveSwitches program = runExcept (evalStateT (resolveProgram program) (SwitchState Nothing))

resolveProgram (Program declarations) = Program <$> mapM resolveDeclaration declarations
resolveDeclaration declaration = case declaration of
  FunDecl value -> FunDecl <$> resolveFunction value
  VarDecl value -> VarDecl <$> resolveVariable value

resolveFunction (FunctionDeclaration annotation name parameters body storage) =
  FunctionDeclaration annotation name parameters <$> traverse resolveBlock body <*> pure storage

resolveVariable (VarDeclaration annotation name initialiser storage) =
  VarDeclaration annotation name <$> traverse resolveExpression initialiser <*> pure storage

resolveBlock (Block items) = Block <$> mapM resolveBlockItem items
resolveBlockItem item = case item of
  BlockDeclaration declaration -> BlockDeclaration <$> resolveDeclaration declaration
  BlockStatement statement -> BlockStatement <$> resolveStatement statement

resolveStatement statement = case statement of
  LabeledStatement label body -> LabeledStatement <$> resolveLabel label <*> resolveStatement body
  UnlabeledStatement body -> UnlabeledStatement <$> resolveUnlabeled body

resolveUnlabeled statement = case statement of
  Expression annotation expression -> Expression annotation <$> resolveExpression expression
  Compound annotation block -> Compound annotation <$> resolveBlock block
  If annotation condition consequent alternative -> If annotation <$> resolveExpression condition <*> resolveStatement consequent <*> traverse resolveStatement alternative
  Switch annotation expression body -> do
    oldLabels <- gets currentLabels
    modify' (\state -> state {currentLabels = Just Map.empty})
    expression' <- resolveExpression expression
    body' <- resolveStatement body
    labels <- gets currentLabels
    modify' (\state -> state {currentLabels = oldLabels})
    case labels of
      Just collected -> pure (Switch (Annotated annotation collected) expression' body')
      Nothing -> throwError (semanticError annotation StatementOutsideSwitch)
  While annotation condition body -> While annotation <$> resolveExpression condition <*> resolveStatement body
  DoWhile annotation body condition -> DoWhile annotation <$> resolveStatement body <*> resolveExpression condition
  For annotation initial condition post body -> For annotation <$> resolveForInit initial <*> traverse resolveExpression condition <*> traverse resolveExpression post <*> resolveStatement body
  Goto annotation name -> pure (Goto annotation name)
  Continue annotation -> pure (Continue annotation)
  Break annotation -> pure (Break annotation)
  Return annotation expression -> Return annotation <$> resolveExpression expression
  Null annotation -> pure (Null annotation)

resolveForInit initial = case initial of
  InitDecl declaration -> InitDecl <$> resolveVariable declaration
  InitExp expression   -> InitExp <$> traverse resolveExpression expression

resolveLabel label = case label of
  Label annotation name -> pure (Label annotation name)
  Case annotation expression -> do
    constant <- either throwError pure (evaluateConstant expression)
    insertLabel annotation (SCase constant)
    pure (Case annotation constant)
  Default annotation -> insertLabel annotation SDefault >> pure (Default annotation)

insertLabel annotation key = do
  labels <- gets currentLabels
  case labels of
    Nothing -> throwError (semanticError annotation StatementOutsideSwitch)
    Just values ->
      if Map.member key values
        then throwError (semanticError annotation (case key of SDefault -> DuplicateDefaultValue; SCase _ -> DuplicateCaseValue))
        else modify' (\state -> state {currentLabels = Just (Map.insert key (annotatedValue annotation) values)})

resolveExpression expression = case expression of
  Constant annotation value -> pure (Constant annotation value)
  Var annotation name -> pure (Var annotation name)
  Unary annotation operator operand -> Unary annotation operator <$> resolveExpression operand
  Binary annotation operator left right -> Binary annotation operator <$> resolveExpression left <*> resolveExpression right
  Assignment annotation left operator right -> Assignment annotation <$> resolveExpression left <*> pure operator <*> resolveExpression right
  Conditional annotation condition consequent alternative -> Conditional annotation <$> resolveExpression condition <*> resolveExpression consequent <*> resolveExpression alternative
  FunctionCall annotation name arguments -> FunctionCall annotation name <$> mapM resolveExpression arguments
  Cast annotation typ expr -> Cast annotation typ <$> resolveExpression expr
