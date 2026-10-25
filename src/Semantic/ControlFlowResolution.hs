{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Semantic.ControlFlowResolution (resolveControlFlow) where

import           Control.Monad.Except       (MonadError (throwError), runExcept)
import           Control.Monad.State.Strict (evalStateT, gets, modify')
import qualified Data.Text                  as Text
import           Language.C.Annotation      (Annotated (..))
import           Language.C.Name            (Identifier, LabelName (..),
                                             identifierText)
import           Language.C.Syntax
import           Numeric.Natural            (Natural)
import           SemanticAnalyzer.Error     (SemanticError,
                                             SemanticErrorKind (..),
                                             semanticError)
import           SemanticAnalyzer.Phase     (ControlFlowResolved, GotosResolved)

data Enclosing = Loop LabelName | SwitchContext LabelName

data ControlState = ControlState
  { enclosing    :: [Enclosing],
    nextLabel    :: Natural,
    functionName :: Maybe Identifier
  }

resolveControlFlow :: Program GotosResolved -> Either SemanticError (Program ControlFlowResolved)
resolveControlFlow program = runExcept (evalStateT (resolveProgram program) (ControlState [] 1 Nothing))

resolveProgram (Program declarations) = Program <$> mapM resolveDeclaration declarations

resolveDeclaration declaration = case declaration of
  AggregateDecl (AggregateDeclaration annotation kind tag members) ->
    pure (AggregateDecl (AggregateDeclaration annotation kind tag
      [MemberDeclaration memberAnnotation name typ | MemberDeclaration memberAnnotation name typ <- members]))
  FunDecl value -> FunDecl <$> resolveFunction value
  VarDecl value -> VarDecl <$> resolveVariable value

resolveFunction (FunctionDeclaration annotation name parameters body storage) = do
  oldFunction <- gets functionName
  oldEnclosing <- gets enclosing
  modify' (\state -> state {functionName = Just name, enclosing = []})
  resolvedBody <- traverse resolveBlock body
  modify' (\state -> state {functionName = oldFunction, enclosing = oldEnclosing})
  pure (FunctionDeclaration annotation name parameters resolvedBody storage)

resolveVariable (VarDeclaration annotation name initialiser storage) =
  VarDeclaration annotation name <$> traverse resolveInitializer initialiser <*> pure storage

freshLabel caption = do
  unique <- gets nextLabel
  function <- gets functionName
  modify' (\state -> state {nextLabel = unique + 1})
  let prefix = maybe "" identifierText function
  pure (LabelName (prefix <> "." <> caption <> "." <> Text.pack (show unique)))

withEnclosing value action = do
  old <- gets enclosing
  modify' (\state -> state {enclosing = value : old})
  result <- action
  modify' (\state -> state {enclosing = old})
  pure result

resolveBlock (Block items) = Block <$> mapM resolveBlockItem items
resolveBlockItem item = case item of
  BlockDeclaration declaration -> BlockDeclaration <$> resolveDeclaration declaration
  BlockStatement statement -> BlockStatement <$> resolveStatement statement

resolveStatement statement = case statement of
  LabeledStatement label body -> LabeledStatement <$> resolveLabel label <*> resolveStatement body
  UnlabeledStatement body -> UnlabeledStatement <$> resolveUnlabeled body

resolveLabel label = case label of
  Label annotation name -> pure (Label annotation name)
  Case annotation expression -> do
    labelName <- freshLabel "case"
    Case (Annotated annotation labelName) <$> resolveExpression expression
  Default annotation -> Default . Annotated annotation <$> freshLabel "default"

resolveUnlabeled statement = case statement of
  Expression annotation expression -> Expression annotation <$> resolveExpression expression
  Compound annotation block -> Compound annotation <$> resolveBlock block
  If annotation condition consequent alternative -> If annotation <$> resolveExpression condition <*> resolveStatement consequent <*> traverse resolveStatement alternative
  Switch annotation expression body -> do
    label <- freshLabel "switch"
    expression' <- resolveExpression expression
    body' <- withEnclosing (SwitchContext label) (resolveStatement body)
    pure (Switch (Annotated annotation label) expression' body')
  While annotation condition body -> do
    label <- freshLabel "while"
    While (Annotated annotation label) <$> resolveExpression condition <*> withEnclosing (Loop label) (resolveStatement body)
  DoWhile annotation body condition -> do
    label <- freshLabel "do_while"
    DoWhile (Annotated annotation label) <$> withEnclosing (Loop label) (resolveStatement body) <*> resolveExpression condition
  For annotation initial condition post body -> do
    label <- freshLabel "for"
    For (Annotated annotation label) <$> resolveForInit initial <*> traverse resolveExpression condition <*> traverse resolveExpression post <*> withEnclosing (Loop label) (resolveStatement body)
  Goto annotation name -> pure (Goto annotation name)
  Continue annotation -> do
    contexts <- gets enclosing
    case firstLoop contexts of
      Just label -> pure (Continue (Annotated annotation label))
      Nothing    -> throwError (semanticError annotation StatementOutsideLoop)
  Break annotation -> do
    contexts <- gets enclosing
    case contexts of
      Loop label : _ -> pure (Break (Annotated annotation label))
      SwitchContext label : _ -> pure (Break (Annotated annotation label))
      [] -> throwError (semanticError annotation StatementOutsideSwitchOrLoop)
  Return annotation expression -> Return annotation <$> traverse resolveExpression expression
  Null annotation -> pure (Null annotation)
  where
    firstLoop []               = Nothing
    firstLoop (Loop label : _) = Just label
    firstLoop (_ : rest)       = firstLoop rest

resolveForInit initial = case initial of
  InitDecl declaration -> InitDecl <$> resolveVariable declaration
  InitExp expression   -> InitExp <$> traverse resolveExpression expression

resolveExpression expression = case expression of
  Constant annotation value -> pure (Constant annotation value)
  Var annotation name -> pure (Var annotation name)
  Unary annotation operator operand -> Unary annotation operator <$> resolveExpression operand
  Binary annotation operator left right -> Binary annotation operator <$> resolveExpression left <*> resolveExpression right
  Assignment annotation left operator right -> Assignment annotation <$> resolveExpression left <*> pure operator <*> resolveExpression right
  Conditional annotation condition consequent alternative -> Conditional annotation <$> resolveExpression condition <*> resolveExpression consequent <*> resolveExpression alternative
  FunctionCall annotation name arguments -> FunctionCall annotation name <$> mapM resolveExpression arguments
  Cast annotation typ expr -> Cast annotation typ <$> resolveExpression expr
  Subscript annotation array index -> Subscript annotation <$> resolveExpression array <*> resolveExpression index
  StringLiteral annotation value -> pure (StringLiteral annotation value)
  SizeOf annotation operand -> SizeOf annotation <$> resolveExpression operand
  SizeOfType annotation typ -> pure (SizeOfType annotation typ)
  Dot annotation base member -> Dot annotation <$> resolveExpression base <*> pure member
  Arrow annotation base member -> Arrow annotation <$> resolveExpression base <*> pure member

resolveInitializer = \case
  SingleInitializer expression -> SingleInitializer <$> resolveExpression expression
  CompoundInitializer initializers -> CompoundInitializer <$> mapM resolveInitializer initializers
