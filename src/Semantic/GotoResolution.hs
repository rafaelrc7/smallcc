{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Semantic.GotoResolution (resolveGotos) where

import           Control.Monad.Except       (MonadError (throwError), runExcept)
import           Control.Monad.State.Strict (evalStateT, gets, modify')
import           Data.Map                   (Map)
import qualified Data.Map                   as Map
import qualified Data.Text                  as Text
import           Language.C.Annotation      (Annotated (..))
import           Language.C.Name            (Identifier (..), LabelName (..),
                                             identifierText)
import           Language.C.Syntax
import           Numeric.Natural            (Natural)
import           SemanticAnalyzer.Error     (SemanticError,
                                             SemanticErrorKind (..),
                                             semanticError)
import           SemanticAnalyzer.Phase     (GotosResolved, NamesResolved)

data GotoState = GotoState
  { labels       :: Map Identifier LabelName,
    nextLabel    :: Natural,
    functionName :: Maybe Identifier
  }

resolveGotos :: Program NamesResolved -> Either SemanticError (Program GotosResolved)
resolveGotos program = runExcept (evalStateT (resolveProgram program) (GotoState Map.empty 1 Nothing))

resolveProgram (Program declarations) = Program <$> mapM resolveDeclaration declarations

resolveDeclaration declaration = case declaration of
  AggregateDecl (AggregateDeclaration annotation kind tag members) ->
    pure (AggregateDecl (AggregateDeclaration annotation kind tag
      [MemberDeclaration memberAnnotation name typ | MemberDeclaration memberAnnotation name typ <- members]))
  VarDecl value -> VarDecl <$> resolveVariable value
  FunDecl value -> FunDecl <$> resolveFunction value

resolveFunction (FunctionDeclaration annotation name parameters body storage) = do
  previousLabels <- gets labels
  previousFunction <- gets functionName
  modify' (\state -> state {labels = Map.empty, functionName = Just name})
  mapM_ collectBlock body
  resolvedBody <- traverse resolveBlock body
  modify' (\state -> state {labels = previousLabels, functionName = previousFunction})
  pure (FunctionDeclaration annotation name parameters resolvedBody storage)

resolveVariable (VarDeclaration annotation name initialiser storage) =
  VarDeclaration annotation name <$> traverse resolveInitializer initialiser <*> pure storage

collectBlock (Block items) = mapM_ collectBlockItem items
collectBlockItem item = case item of
  BlockDeclaration (FunDecl (FunctionDeclaration _ _ _ body _)) -> mapM_ collectBlock body
  BlockDeclaration _ -> pure ()
  BlockStatement statement -> collectStatement statement

collectStatement statement = case statement of
  LabeledStatement label body -> collectLabel label >> collectStatement body
  UnlabeledStatement body     -> collectUnlabeled body

collectLabel label = case label of
  Label annotation name -> do
    table <- gets labels
    case Map.lookup name table of
      Just _ -> throwError (semanticError annotation (DuplicateLabelDeclaration name))
      Nothing -> do
        generated <- freshLabel (identifierText name)
        modify' (\state -> state {labels = Map.insert name generated table})
  Case _ _ -> pure ()
  Default _ -> pure ()

collectUnlabeled statement = case statement of
  Compound _ block -> collectBlock block
  If _ _ consequent alternative -> collectStatement consequent >> mapM_ collectStatement alternative
  Switch _ _ body -> collectStatement body
  While _ _ body -> collectStatement body
  DoWhile _ body _ -> collectStatement body
  For _ _ _ _ body -> collectStatement body
  _ -> pure ()

freshLabel caption = do
  unique <- gets nextLabel
  function <- gets functionName
  modify' (\state -> state {nextLabel = unique + 1})
  let prefix = maybe "" ((<> ".") . identifierText) function
  pure (LabelName (prefix <> caption <> "." <> Text.pack (show unique)))

resolveBlock (Block items) = Block <$> mapM resolveBlockItem items
resolveBlockItem item = case item of
  BlockDeclaration declaration -> BlockDeclaration <$> resolveDeclaration declaration
  BlockStatement statement -> BlockStatement <$> resolveStatement statement

resolveStatement statement = case statement of
  LabeledStatement label body -> LabeledStatement <$> resolveLabel label <*> resolveStatement body
  UnlabeledStatement body -> UnlabeledStatement <$> resolveUnlabeled body

resolveLabel label = case label of
  Label annotation name -> do
    table <- gets labels
    case Map.lookup name table of
      Just resolved -> pure (Label (Annotated annotation resolved) name)
      Nothing -> throwError (semanticError annotation (UndefinedLabelUse name))
  Case annotation expression -> Case annotation <$> resolveExpression expression
  Default annotation -> pure (Default annotation)

resolveUnlabeled statement = case statement of
  Expression annotation expression -> Expression annotation <$> resolveExpression expression
  Compound annotation block -> Compound annotation <$> resolveBlock block
  If annotation condition consequent alternative -> If annotation <$> resolveExpression condition <*> resolveStatement consequent <*> traverse resolveStatement alternative
  Switch annotation expression body -> Switch annotation <$> resolveExpression expression <*> resolveStatement body
  While annotation condition body -> While annotation <$> resolveExpression condition <*> resolveStatement body
  DoWhile annotation body condition -> DoWhile annotation <$> resolveStatement body <*> resolveExpression condition
  For annotation initial condition post body -> For annotation <$> resolveForInit initial <*> traverse resolveExpression condition <*> traverse resolveExpression post <*> resolveStatement body
  Goto annotation name -> do
    table <- gets labels
    case Map.lookup name table of
      Just resolved -> pure (Goto (Annotated annotation resolved) name)
      Nothing -> throwError (semanticError annotation (UndefinedLabelUse name))
  Continue annotation -> pure (Continue annotation)
  Break annotation -> pure (Break annotation)
  Return annotation expression -> Return annotation <$> traverse resolveExpression expression
  Null annotation -> pure (Null annotation)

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
