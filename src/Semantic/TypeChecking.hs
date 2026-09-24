{-# LANGUAGE FlexibleContexts #-}
{-# OPTIONS_GHC -Wno-missing-signatures #-}

module Semantic.TypeChecking
  ( TypeCheckResult (..),
    typeCheck,
  )
where

import           Control.Monad               (when)
import           Control.Monad.Except        (MonadError (throwError),
                                              runExcept)
import           Control.Monad.State.Strict  (gets, modify', runStateT)
import qualified Data.Map                    as Map
import           Data.Maybe                  (isJust)
import           Language.C.Annotation       (HasType (getType), Typed (..),
                                              ValueCategory (..))
import           Language.C.Constant         (Constant (CInt), constantType)
import           Language.C.Syntax
import           Language.C.Type             (CType (..))
import           Parser.Phase                (ParsedDeclaration (parsedDeclarationType),
                                              ParsedNode)
import           Semantic.ConstantEvaluation (evaluateConstant)
import           Semantic.Symbol
import           SemanticAnalyzer.Error      (SemanticError,
                                              SemanticErrorKind (..),
                                              semanticError)
import           SemanticAnalyzer.Phase      (SwitchResolved, TypeChecked)

data TypeCheckResult p = TypeCheckResult
  { typedProgram :: Program p,
    symbolTable  :: SymbolTable
  }

typeCheck :: Program SwitchResolved -> Either SemanticError (TypeCheckResult TypeChecked)
typeCheck program = runExcept $ do
  (program', symbols) <- runStateT (checkProgram program) Map.empty
  pure (TypeCheckResult program' symbols)

checkProgram (Program declarations) = Program <$> mapM checkFileDeclaration declarations

checkFileDeclaration declaration = case declaration of
  FunDecl value -> FunDecl <$> checkFunction value
  VarDecl value -> VarDecl <$> checkFileVariable value

checkLocalDeclaration declaration = case declaration of
  FunDecl value -> FunDecl <$> checkLocalFunction value
  VarDecl value -> VarDecl <$> checkLocalVariable value

checkFunction (FunctionDeclaration annotation name parameters body storage) = do
  symbols <- gets id
  let declared = parsedDeclarationType annotation
      hasBody = isJust body
  case declared of
    FunctionType parameterTypes IntType | length parameterTypes == length parameters -> pure ()
    _ -> throwError (semanticError annotation IncompatibleTypes)
  (defined, global) <- case Map.lookup name symbols of
    Just (Symbol oldType (FunctionAttrs oldDefined oldGlobal)) -> do
      when (oldType /= declared) (throwError (semanticError annotation IncompatibleTypes))
      when (oldGlobal && storage == Just Static) (throwError (semanticError annotation IncompatibleTypes))
      when (hasBody && oldDefined) (throwError (semanticError annotation FunctionDefinedMoreThanOnce))
      pure (oldDefined || hasBody, oldGlobal)
    Just _ -> throwError (semanticError annotation IncompatibleTypes)
    Nothing -> pure (hasBody, storage /= Just Static)
  addSymbol name (Symbol declared (FunctionAttrs defined global))
  body' <- case body of
    Nothing -> pure Nothing
    Just block -> do
      let parameterTypes = case declared of FunctionType values _ -> values; IntType -> []
      mapM_ (\(parameter, typ) -> addSymbol parameter (Symbol typ LocalAttrs)) (zip parameters parameterTypes)
      Just <$> checkBlock block
  pure (FunctionDeclaration (Typed annotation declared RValue) name parameters body' storage)

checkLocalFunction declaration@(FunctionDeclaration annotation _ _ _ storage) = do
  when (storage == Just Static) (throwError (semanticError annotation IncompatibleTypes))
  checkFunction declaration

checkFileVariable (VarDeclaration annotation name initialiser storage) = do
  let declared = parsedDeclarationType annotation
  newInitial <- case initialiser of
    Just expression -> Initial <$> constantOrError expression
    Nothing | storage == Just Extern -> pure NoInitializer
            | otherwise -> pure Tentative
  symbols <- gets id
  (global, finalInitial) <- case Map.lookup name symbols of
    Nothing -> pure (storage /= Just Static, newInitial)
    Just (Symbol oldType (StaticAttrs oldInitial oldGlobal)) -> do
      when (oldType /= declared) (throwError (semanticError annotation IncompatibleTypes))
      global <- if storage == Just Extern
        then pure oldGlobal
        else do
          when ((storage /= Just Static) /= oldGlobal) (throwError (semanticError annotation IncompatibleTypes))
          pure oldGlobal
      final <- mergeInitial annotation oldInitial newInitial
      pure (global, final)
    Just _ -> throwError (semanticError annotation IncompatibleTypes)
  addSymbol name (Symbol declared (StaticAttrs finalInitial global))
  initialiser' <- traverse checkExpression initialiser
  pure (VarDeclaration (Typed annotation declared LValue) name initialiser' storage)

checkLocalVariable (VarDeclaration annotation name initialiser storage) = do
  let declared = parsedDeclarationType annotation
  case storage of
    Nothing -> addSymbol name (Symbol declared LocalAttrs)
    Just Extern -> do
      when (isJust initialiser) (throwError (semanticError annotation IncompatibleTypes))
      symbols <- gets id
      case Map.lookup name symbols of
        Nothing -> addSymbol name (Symbol declared (StaticAttrs NoInitializer True))
        Just (Symbol oldType _) -> when (oldType /= declared) (throwError (semanticError annotation IncompatibleTypes))
    Just Static -> do
      initial <- case initialiser of
        Nothing         -> pure (Initial (CInt 0))
        Just expression -> Initial <$> constantOrError expression
      addSymbol name (Symbol declared (StaticAttrs initial False))
  initialiser' <- traverse checkExpression initialiser
  mapM_ (ensureType annotation declared . getExpressionType) initialiser'
  pure (VarDeclaration (Typed annotation declared LValue) name initialiser' storage)

mergeInitial annotation old new = case (old, new) of
  (Initial _, Initial _) -> throwError (semanticError annotation IncompatibleTypes)
  (Initial _, _) -> pure old
  (_, Initial _) -> pure new
  (Tentative, _) -> pure Tentative
  (_, Tentative) -> pure Tentative
  (NoInitializer, NoInitializer) -> pure NoInitializer

constantOrError expression = either throwError pure (evaluateConstant expression)

addSymbol name symbol = modify' (Map.insert name symbol)

lookupSymbolAt annotation name = do
  symbols <- gets id
  maybe (throwError (semanticError annotation (MissingSymbol name))) pure (Map.lookup name symbols)

checkBlock (Block items) = Block <$> mapM checkBlockItem items
checkBlockItem item = case item of
  BlockDeclaration declaration -> BlockDeclaration <$> checkLocalDeclaration declaration
  BlockStatement statement -> BlockStatement <$> checkStatement statement

checkStatement statement = case statement of
  LabeledStatement label body -> LabeledStatement <$> checkLabel label <*> checkStatement body
  UnlabeledStatement body -> UnlabeledStatement <$> checkUnlabeled body

checkUnlabeled statement = case statement of
  Expression annotation expression -> do
    expression' <- checkExpression expression
    pure (Expression (Typed annotation (getExpressionType expression') RValue) expression')
  Compound annotation block -> Compound annotation <$> checkBlock block
  If annotation condition consequent alternative -> If annotation <$> checkScalar condition <*> checkStatement consequent <*> traverse checkStatement alternative
  Switch annotation expression body -> Switch annotation <$> checkScalar expression <*> checkStatement body
  While annotation condition body -> While annotation <$> checkScalar condition <*> checkStatement body
  DoWhile annotation body condition -> DoWhile annotation <$> checkStatement body <*> checkScalar condition
  For annotation initial condition post body -> For annotation <$> checkForInit initial <*> traverse checkScalar condition <*> traverse checkExpression post <*> checkStatement body
  Goto annotation name -> pure (Goto annotation name)
  Continue annotation -> pure (Continue annotation)
  Break annotation -> pure (Break annotation)
  Return annotation expression -> Return annotation <$> checkExpected IntType expression
  Null annotation -> pure (Null annotation)

checkForInit initial = case initial of
  InitDecl declaration@(VarDeclaration annotation _ _ storage) -> do
    when (isJust storage) (throwError (semanticError annotation IncompatibleTypes))
    InitDecl <$> checkLocalVariable declaration
  InitExp expression -> InitExp <$> traverse checkExpression expression

checkLabel label = case label of
  Label annotation name    -> pure (Label annotation name)
  Case annotation constant -> pure (Case annotation constant)
  Default annotation       -> pure (Default annotation)

checkExpression expression = case expression of
  Constant annotation value -> pure (Constant (Typed annotation (constantType value) RValue) value)
  Var annotation name -> do
    Symbol typ _ <- lookupSymbolAt annotation name
    case typ of
      FunctionType {} -> throwError (semanticError annotation FunctionUsedAsVariable)
      _ -> pure (Var (Typed annotation typ LValue) name)
  Unary annotation operator operand -> do
    operand' <- checkExpression operand
    case operator of
      UnaryAssignmentOperator _ -> requireLValue annotation operand'
      _                         -> pure ()
    pure (Unary (Typed annotation (getExpressionType operand') RValue) operator operand')
  Binary annotation operator left right -> do
    left' <- checkExpression left
    right' <- checkExpression right
    ensureType annotation (getExpressionType left') (getExpressionType right')
    pure (Binary (Typed annotation (getExpressionType left') RValue) operator left' right')
  Assignment annotation left operator right -> do
    left' <- checkExpression left
    requireLValue annotation left'
    right' <- checkExpression right
    ensureType annotation (getExpressionType left') (getExpressionType right')
    pure (Assignment (Typed annotation (getExpressionType left') RValue) left' operator right')
  Conditional annotation condition consequent alternative -> do
    condition' <- checkExpected IntType condition
    consequent' <- checkExpression consequent
    alternative' <- checkExpression alternative
    ensureType annotation (getExpressionType consequent') (getExpressionType alternative')
    pure (Conditional (Typed annotation (getExpressionType consequent') RValue) condition' consequent' alternative')
  FunctionCall annotation name arguments -> do
    Symbol typ _ <- lookupSymbolAt annotation name
    case typ of
      FunctionType parameterTypes resultType -> do
        arguments' <- mapM checkExpression arguments
        when (parameterTypes /= map getExpressionType arguments') (throwError (semanticError annotation IncompatibleTypes))
        pure (FunctionCall (Typed annotation resultType RValue) name arguments')
      _ -> throwError (semanticError annotation VariableUsedAsFunction)

checkExpected typ expression = do
  expression' <- checkExpression expression
  ensureType (switchExpressionAnnotation expression) typ (getExpressionType expression')
  pure expression'

checkScalar = checkExpected IntType

ensureType annotation expected actual = when (expected /= actual) (throwError (semanticError annotation IncompatibleTypes))

requireLValue annotation expression =
  when (expressionCategory expression /= LValue) (throwError (semanticError annotation InvalidLHS))

getExpressionType :: Exp TypeChecked -> CType
getExpressionType expression = getType (typedExpressionAnnotation expression)

expressionCategory :: Exp TypeChecked -> ValueCategory
expressionCategory expression = typedValueCategory (typedExpressionAnnotation expression)

typedExpressionAnnotation :: Exp TypeChecked -> Typed ParsedNode
typedExpressionAnnotation expression = case expression of
  Constant annotation _        -> annotation
  Var annotation _             -> annotation
  Unary annotation _ _         -> annotation
  Binary annotation _ _ _      -> annotation
  Assignment annotation _ _ _  -> annotation
  Conditional annotation _ _ _ -> annotation
  FunctionCall annotation _ _  -> annotation

switchExpressionAnnotation :: Exp SwitchResolved -> ParsedNode
switchExpressionAnnotation expression = case expression of
  Constant annotation _        -> annotation
  Var annotation _             -> annotation
  Unary annotation _ _         -> annotation
  Binary annotation _ _ _      -> annotation
  Assignment annotation _ _ _  -> annotation
  Conditional annotation _ _ _ -> annotation
  FunctionCall annotation _ _  -> annotation
