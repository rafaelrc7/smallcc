{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase       #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Semantic.SwitchResolution (resolveSwitches) where

import           Control.Monad.Except       (Except, MonadError (throwError),
                                             runExcept)
import           Control.Monad.State.Strict (StateT, evalStateT, gets, modify')
import           Data.Map                   (Map)
import qualified Data.Map                   as Map
import           Language.C.Annotation      (Annotated (..), HasType (getType),
                                             Typed, typedAssignmentPrevious)
import           Language.C.Constant        (CIntegerConstant (CInt, CLong, CUInt, CULong),
                                             Constant (..), constantInteger)
import           Language.C.Name            (LabelName)
import           Language.C.Syntax
import           Language.C.Type            (CType (IntegerType),
                                             IntegerRank (IntRank, LongRank),
                                             Signedness (Signed, Unsigned))
import           Parser.Phase               (ParsedNode)
import           Semantic.TypeChecking      (TypeCheckResult (..))
import           SemanticAnalyzer.Error     (SemanticError,
                                             SemanticErrorKind (..),
                                             semanticError)
import           SemanticAnalyzer.Phase     (SwitchLabel (..), SwitchResolved,
                                             TypeChecked)

data SwitchState = SwitchState
  { currentLabels     :: Maybe (Map SwitchLabel LabelName)
  , currentSwitchType :: Maybe CType
  }

type SwitchResolver = StateT SwitchState (Except SemanticError)

resolveSwitches :: TypeCheckResult TypeChecked -> Either SemanticError (TypeCheckResult SwitchResolved)
resolveSwitches (TypeCheckResult program symbols types) = do
  resolved <- runExcept (evalStateT (resolveProgram program) (SwitchState Nothing Nothing))
  pure (TypeCheckResult resolved symbols types)

resolveProgram :: Program TypeChecked -> SwitchResolver (Program SwitchResolved)
resolveProgram (Program declarations) = Program <$> mapM resolveDeclaration declarations
resolveDeclaration :: Declaration TypeChecked -> SwitchResolver (Declaration SwitchResolved)
resolveDeclaration declaration = case declaration of
  AggregateDecl (AggregateDeclaration annotation kind tag members) ->
    pure (AggregateDecl (AggregateDeclaration annotation kind tag
      [MemberDeclaration memberAnnotation name typ | MemberDeclaration memberAnnotation name typ <- members]))
  FunDecl value -> FunDecl <$> resolveFunction value
  VarDecl value -> VarDecl <$> resolveVariable value

resolveFunction :: FunctionDeclaration TypeChecked -> SwitchResolver (FunctionDeclaration SwitchResolved)
resolveFunction (FunctionDeclaration annotation name parameters body storage) =
  FunctionDeclaration annotation name parameters <$> traverse resolveBlock body <*> pure storage

resolveVariable :: VarDeclaration TypeChecked -> SwitchResolver (VarDeclaration SwitchResolved)
resolveVariable (VarDeclaration annotation name initialiser storage) =
  VarDeclaration annotation name <$> traverse resolveInitializer initialiser <*> pure storage

resolveInitializer = \case
  SingleInitializer expression -> SingleInitializer <$> resolveExpression expression
  CompoundInitializer initializers -> CompoundInitializer <$> mapM resolveInitializer initializers

resolveBlock :: Block TypeChecked -> SwitchResolver (Block SwitchResolved)
resolveBlock (Block items) = Block <$> mapM resolveBlockItem items
resolveBlockItem :: BlockItem TypeChecked -> SwitchResolver (BlockItem SwitchResolved)
resolveBlockItem item = case item of
  BlockDeclaration declaration -> BlockDeclaration <$> resolveDeclaration declaration
  BlockStatement statement -> BlockStatement <$> resolveStatement statement

resolveStatement :: Statement TypeChecked -> SwitchResolver (Statement SwitchResolved)
resolveStatement statement = case statement of
  LabeledStatement label body -> LabeledStatement <$> resolveLabel label <*> resolveStatement body
  UnlabeledStatement body -> UnlabeledStatement <$> resolveUnlabeled body

resolveUnlabeled :: UnlabeledStatement TypeChecked -> SwitchResolver (UnlabeledStatement SwitchResolved)
resolveUnlabeled statement = case statement of
  Expression annotation expression -> Expression annotation <$> resolveExpression expression
  Compound annotation block -> Compound annotation <$> resolveBlock block
  If annotation condition consequent alternative -> If annotation <$> resolveExpression condition <*> resolveStatement consequent <*> traverse resolveStatement alternative
  Switch annotation expression body -> do
    oldLabels <- gets currentLabels
    expression' <- resolveExpression expression
    oldType <- gets currentSwitchType
    modify' (\state -> state
      { currentLabels = Just Map.empty
      , currentSwitchType = Just (getType (switchExpressionAnnotation expression))
      })
    body' <- resolveStatement body
    labels <- gets currentLabels
    modify' (\state -> state
      { currentLabels = oldLabels
      , currentSwitchType = oldType
      })
    case labels of
      Just collected -> pure (Switch (Annotated annotation collected) expression' body')
      Nothing -> throwError (semanticError annotation StatementOutsideSwitch)
  While annotation condition body -> While annotation <$> resolveExpression condition <*> resolveStatement body
  DoWhile annotation body condition -> DoWhile annotation <$> resolveStatement body <*> resolveExpression condition
  For annotation initial condition post body -> For annotation <$> resolveForInit initial <*> traverse resolveExpression condition <*> traverse resolveExpression post <*> resolveStatement body
  Goto annotation name -> pure (Goto annotation name)
  Continue annotation -> pure (Continue annotation)
  Break annotation -> pure (Break annotation)
  Return annotation expression -> Return annotation <$> traverse resolveExpression expression
  Null annotation -> pure (Null annotation)

resolveForInit :: ForInit TypeChecked -> SwitchResolver (ForInit SwitchResolved)
resolveForInit initial = case initial of
  InitDecl declaration -> InitDecl <$> resolveVariable declaration
  InitExp expression   -> InitExp <$> traverse resolveExpression expression

resolveLabel :: Label TypeChecked -> SwitchResolver (Label SwitchResolved)
resolveLabel label = case label of
  Label annotation name -> pure (Label annotation name)
  Case annotation constant -> do
    typ <- gets currentSwitchType
    normalized <- case typ of
      Nothing -> throwError (semanticError annotation StatementOutsideSwitch)
      Just switchType -> pure (normalizeCaseConstant switchType constant)
    insertLabel annotation (SCase normalized)
    pure (Case annotation normalized)
  Default annotation -> insertLabel annotation SDefault >> pure (Default annotation)

insertLabel annotation key = do
  labels <- gets currentLabels
  case labels of
    Nothing -> throwError (semanticError annotation StatementOutsideSwitch)
    Just values ->
      if Map.member key values
        then throwError (semanticError annotation (case key of SDefault -> DuplicateDefaultValue; SCase _ -> DuplicateCaseValue))
        else modify' (\state -> state {currentLabels = Just (Map.insert key (annotatedValue annotation) values)})

resolveExpression :: Exp TypeChecked -> SwitchResolver (Exp SwitchResolved)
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

switchExpressionAnnotation :: Exp TypeChecked -> Typed ParsedNode
switchExpressionAnnotation (Constant annotation _) = annotation
switchExpressionAnnotation (Cast annotation _ _) = annotation
switchExpressionAnnotation (Var annotation _) = annotation
switchExpressionAnnotation (Unary annotation _ _) = annotation
switchExpressionAnnotation (Binary annotation _ _ _) = annotation
switchExpressionAnnotation (Assignment annotation _ _ _) =
  typedAssignmentPrevious annotation
switchExpressionAnnotation (Conditional annotation _ _ _) = annotation
switchExpressionAnnotation (FunctionCall annotation _ _) = annotation
switchExpressionAnnotation (Subscript annotation _ _) = annotation
switchExpressionAnnotation (StringLiteral annotation _) = annotation
switchExpressionAnnotation (SizeOf annotation _) = annotation
switchExpressionAnnotation (SizeOfType annotation _) = annotation
switchExpressionAnnotation (Dot annotation _ _) = annotation
switchExpressionAnnotation (Arrow annotation _ _) = annotation

normalizeCaseConstant :: CType -> Constant -> Constant
normalizeCaseConstant (IntegerType IntRank Signed) (IntegerConstant constant) =
  IntegerConstant (CInt (fromInteger (constantInteger constant)))
normalizeCaseConstant (IntegerType IntRank Unsigned) (IntegerConstant constant) =
  IntegerConstant (CUInt (fromInteger (constantInteger constant)))
normalizeCaseConstant (IntegerType LongRank Signed) (IntegerConstant constant) =
  IntegerConstant (CLong (fromInteger (constantInteger constant)))
normalizeCaseConstant (IntegerType LongRank Unsigned) (IntegerConstant constant) =
  IntegerConstant (CULong (fromInteger (constantInteger constant)))
normalizeCaseConstant _ constant = constant
