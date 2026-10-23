{-# LANGUAGE DataKinds         #-}
{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Semantic.IdentifierResolution (resolveIdentifiers) where

import           Control.Applicative        (asum)
import           Control.Monad.Except       (Except, MonadError (throwError),
                                             runExcept)
import           Control.Monad.State.Strict (StateT, evalStateT, gets, modify')
import           Data.Map                   (Map)
import qualified Data.Map                   as Map
import qualified Data.Text                  as Text
import           Language.C.Name            (Identifier (..))
import           Language.C.Syntax
import           Numeric.Natural            (Natural)
import           Parser.Phase               (Parsed)
import           SemanticAnalyzer.Error     (SemanticError,
                                             SemanticErrorKind (..),
                                             semanticError)
import           SemanticAnalyzer.Phase     (NamesResolved)

data Binding = Binding Identifier Bool

data ResolutionState = ResolutionState
  { currentScope    :: Map Identifier Binding,
    enclosingScopes :: [Map Identifier Binding],
    nextUnique      :: Natural,
    currentFunction :: Maybe Identifier
  }

type Resolver = StateT ResolutionState (Except SemanticError)

resolveIdentifiers :: Program Parsed -> Either SemanticError (Program NamesResolved)
resolveIdentifiers program = runExcept (evalStateT (resolveProgram program) initialState)
  where initialState = ResolutionState Map.empty [] 1 Nothing

resolveProgram :: Program Parsed -> Resolver (Program NamesResolved)
resolveProgram (Program declarations) = Program <$> mapM resolveFileDeclaration declarations

resolveFileDeclaration declaration = case declaration of
  FunDecl value -> FunDecl <$> resolveFunction value
  VarDecl value -> VarDecl <$> resolveVariable True value

resolveDeclaration declaration = case declaration of
  FunDecl value -> FunDecl <$> resolveFunction value
  VarDecl value@(VarDeclaration _ _ _ storage) -> VarDecl <$> resolveVariable (storage == Just Extern) value

resolveFunction (FunctionDeclaration annotation name parameters body storage) = do
  resolvedName <- resolveNew annotation True name
  outerFunction <- gets currentFunction
  case (outerFunction, body) of
    (Just _, Just _) -> throwError (semanticError annotation NestedFunctionDefinition)
    _ -> pure ()
  modify' (\state -> state {currentFunction = Just resolvedName})
  result <- withScope $ do
    resolvedParameters <- mapM (resolveNew annotation False) parameters
    resolvedBody <- traverse resolveBlockContents body
    pure (FunctionDeclaration annotation resolvedName resolvedParameters resolvedBody storage)
  modify' (\state -> state {currentFunction = outerFunction})
  pure result

resolveVariable hasLinkage (VarDeclaration annotation name initialiser storage) = do
  resolvedName <- resolveNew annotation hasLinkage name
  resolvedInitialiser <- traverse resolveInitializer initialiser
  pure (VarDeclaration annotation resolvedName resolvedInitialiser storage)

resolveNew annotation hasLinkage name = do
  scope <- gets currentScope
  case Map.lookup name scope of
    Just (Binding _ False) -> duplicate
    Just (Binding _ True) | not hasLinkage -> duplicate
    Just (Binding resolved True) -> pure resolved
    Nothing -> do
      resolved <- if hasLinkage then pure name else uniqueName name
      modify' (\state -> state {currentScope = Map.insert name (Binding resolved hasLinkage) scope})
      pure resolved
  where duplicate = throwError (semanticError annotation (DuplicateDeclaration name))

uniqueName :: Identifier -> Resolver Identifier
uniqueName name = do
  unique <- gets nextUnique
  modify' (\state -> state {nextUnique = unique + 1})
  pure (name <> "." <> Identifier (Text.pack (show unique)))

lookupName annotation name = do
  scopes <- (:) <$> gets currentScope <*> gets enclosingScopes
  case asum (map (Map.lookup name) scopes) of
    Just (Binding resolved _) -> pure resolved
    Nothing -> throwError (semanticError annotation (UndefinedIdentifierUse name))

withScope action = do
  oldCurrent <- gets currentScope
  oldEnclosing <- gets enclosingScopes
  modify' (\state -> state {currentScope = Map.empty, enclosingScopes = oldCurrent : oldEnclosing})
  result <- action
  modify' (\state -> state {currentScope = oldCurrent, enclosingScopes = oldEnclosing})
  pure result

resolveBlockContents (Block items) = Block <$> mapM resolveBlockItem items
resolveBlock (Block items) = withScope (Block <$> mapM resolveBlockItem items)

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
  Switch annotation expression body -> Switch annotation <$> resolveExpression expression <*> resolveStatement body
  While annotation condition body -> While annotation <$> resolveExpression condition <*> resolveStatement body
  DoWhile annotation body condition -> DoWhile annotation <$> resolveStatement body <*> resolveExpression condition
  For annotation initial condition post body -> withScope $ For annotation <$> resolveForInit initial <*> traverse resolveExpression condition <*> traverse resolveExpression post <*> resolveStatement body
  Goto annotation name -> pure (Goto annotation name)
  Continue annotation -> pure (Continue annotation)
  Break annotation -> pure (Break annotation)
  Return annotation expression -> Return annotation <$> traverse resolveExpression expression
  Null annotation -> pure (Null annotation)

resolveForInit initial = case initial of
  InitDecl declaration -> InitDecl <$> resolveVariable False declaration
  InitExp expression   -> InitExp <$> traverse resolveExpression expression

resolveLabel label = case label of
  Label annotation name      -> pure (Label annotation name)
  Case annotation expression -> Case annotation <$> resolveExpression expression
  Default annotation         -> pure (Default annotation)

resolveExpression expression = case expression of
  Constant annotation value -> pure (Constant annotation value)
  Var annotation name -> Var annotation <$> lookupName annotation name
  Unary annotation operator operand -> Unary annotation operator <$> resolveExpression operand
  Binary annotation operator left right -> Binary annotation operator <$> resolveExpression left <*> resolveExpression right
  Assignment annotation left operator right -> Assignment annotation <$> resolveExpression left <*> pure operator <*> resolveExpression right
  Conditional annotation condition consequent alternative -> Conditional annotation <$> resolveExpression condition <*> resolveExpression consequent <*> resolveExpression alternative
  FunctionCall annotation name arguments -> FunctionCall annotation <$> lookupName annotation name <*> mapM resolveExpression arguments
  Cast annotation typ expr -> Cast annotation typ <$> resolveExpression expr
  Subscript annotation array index -> Subscript annotation <$> resolveExpression array <*> resolveExpression index
  StringLiteral annotation value -> pure (StringLiteral annotation value)
  SizeOf annotation operand -> SizeOf annotation <$> resolveExpression operand
  SizeOfType annotation typ -> pure (SizeOfType annotation typ)

resolveInitializer = \case
  SingleInitializer expression -> SingleInitializer <$> resolveExpression expression
  CompoundInitializer initializers -> CompoundInitializer <$> mapM resolveInitializer initializers
