{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE LambdaCase       #-}
{-# LANGUAGE MultiWayIf       #-}

module Semantic.TypeChecking
  ( TypeCheckResult (..),
    typeCheck,
  )
where

import           Control.Category            ((>>>))
import           Control.Monad               (foldM, unless, void, when,
                                              zipWithM)
import           Control.Monad.Except        (Except, MonadError (throwError),
                                              runExcept)
import           Control.Monad.State.Strict  (StateT, gets, modify', runStateT)
import           Data.Char                   (ord)
import qualified Data.Map                    as Map
import           Data.Maybe                  (fromMaybe, isJust)
import qualified Data.Set                    as Set
import qualified Data.Text                   as Text
import           Language.C.Annotation       (HasType (getType), Typed (..),
                                              TypedAssignment (..),
                                              ValueCategory (..))
import           Language.C.Constant         (CIntegerConstant (CChar, CInt, CUChar),
                                              Constant (..), constantInteger,
                                              constantType, zeroConstant)
import           Language.C.Layout
import           Language.C.Name             (Identifier)
import           Language.C.Source           (HasSourceSpan)
import           Language.C.Syntax           (AggregateDeclaration (..),
                                              AssignmentOperator (..),
                                              BinaryOperator (..), Block (..),
                                              BlockItem (..), Declaration (..),
                                              Exp (..), ForInit (..),
                                              FunctionDeclaration (..),
                                              Initializer (..), Label (..),
                                              MemberDeclaration (..),
                                              Program (..), Statement (..),
                                              StorageClass (..),
                                              UnaryOperator (..),
                                              UnlabeledStatement (..),
                                              VarDeclaration (..))
import           Language.C.Type             (AggregateKind (..), CType (..),
                                              CharacterKind (..),
                                              IntegerRank (..), Signedness (..),
                                              TypeSize (..), getCommonType,
                                              isArrayType, isIntegerType,
                                              isNumberType, isPointerType,
                                              isScalarType)
import           Parser.Phase                (ParsedDeclaration (parsedDeclarationType),
                                              ParsedNode)
import           Semantic.ConstantEvaluation (evaluateConstant)
import           Semantic.Symbol
import           SemanticAnalyzer.Error      (SemanticError,
                                              SemanticErrorKind (..),
                                              semanticError)
import           SemanticAnalyzer.Phase      (ControlFlowResolved, TypeChecked)

data TypeCheckResult p = TypeCheckResult
  { typedProgram :: Program p,
    symbolTable  :: SymbolTable,
    typeTable    :: TypeTable
  }

data TypeCheckerState = TypeCheckerState
  { typeCheckerSymbolTable :: SymbolTable
  , typeCheckerCurrentFunc :: Maybe (Identifier, CType)
  , typeCheckerTypes       :: TypeTable
  }

emptyState :: TypeCheckerState
emptyState = TypeCheckerState Map.empty Nothing Map.empty

type TypeChecker = StateT TypeCheckerState (Except SemanticError)

convertTo :: CType -> Exp TypeChecked -> TypeChecker (Exp TypeChecked)
convertTo targetType expr = do
  table <- gets typeCheckerTypes
  if getExpressionType expr == targetType
    then pure expr
    else if canImplicitlyConvert table targetType expr
    then pure $
      Cast
        (Typed (typedPrevious (typedExpressionAnnotation expr)) targetType RValue)
        targetType
        expr
    else throwError (semanticError (typedExpressionAnnotation expr) IncompatibleTypes)

typeCheck :: Program ControlFlowResolved -> Either SemanticError (TypeCheckResult TypeChecked)
typeCheck program = runExcept $ do
  (program', state) <- runStateT (checkProgram program) emptyState
  pure (TypeCheckResult program' (typeCheckerSymbolTable state) (typeCheckerTypes state))

checkProgram  :: Program ControlFlowResolved -> TypeChecker (Program TypeChecked)
checkProgram (Program declarations) = Program <$> mapM checkFileDeclaration declarations

checkFileDeclaration :: Declaration ControlFlowResolved -> TypeChecker (Declaration TypeChecked)
checkFileDeclaration declaration = case declaration of
  AggregateDecl value -> AggregateDecl <$> checkAggregate value
  FunDecl value       -> FunDecl <$> checkFunction value
  VarDecl value       -> VarDecl <$> checkFileVariable value

checkLocalDeclaration :: Declaration ControlFlowResolved -> TypeChecker (Declaration TypeChecked)
checkLocalDeclaration declaration = case declaration of
  AggregateDecl value -> AggregateDecl <$> checkAggregate value
  FunDecl value       -> FunDecl <$> checkLocalFunction value
  VarDecl value       -> VarDecl <$> checkLocalVariable value

validateType :: HasSourceSpan annotation => annotation -> CType -> TypeChecker ()
validateType annotation typ = case typ of
  ArrayType element _ -> do
    complete <- gets ((`isCompleteType` element) . typeCheckerTypes)
    unless complete (throwError (semanticError annotation IncompatibleTypes))
    validateType annotation element
  PointerType element -> validateType annotation element
  FunctionType parameters result -> do
    mapM_ (validateType annotation) parameters
    validateType annotation result
  _ -> pure ()

validateObjectType :: HasSourceSpan annotation => annotation -> CType -> TypeChecker ()
validateObjectType annotation typ = do
  validateType annotation typ
  complete <- gets ((`isCompleteType` typ) . typeCheckerTypes)
  unless complete (throwError (semanticError annotation IncompatibleTypes))

checkAggregate :: AggregateDeclaration ControlFlowResolved -> TypeChecker (AggregateDeclaration TypeChecked)
checkAggregate (AggregateDeclaration annotation kind tag members) = do
  table <- gets typeCheckerTypes
  unless (null members) $ do
    when (Map.member tag table) (throwError (semanticError annotation IncompatibleTypes))
    _ <- foldM (\names (MemberDeclaration memberAnnotation name typ) -> do
      when (Set.member name names) (throwError (semanticError memberAnnotation IncompatibleTypes))
      validateObjectType memberAnnotation typ
      pure (Set.insert name names)) Set.empty members
    let place (size, alignment, entries) (MemberDeclaration _ name typ) =
          case (typeSize table typ, typeAlignment table typ) of
            (Just (TypeSize bytes), Just memberAlignment) ->
              let offset = if kind == UnionKind then 0 else roundUp memberAlignment size
                  nextSize = if kind == UnionKind then max size bytes else offset + bytes
              in (nextSize, max alignment memberAlignment, entries <> [MemberLayout name typ offset])
            _ -> error "validated member has no layout"
        (finalSize, finalAlignment, finalEntries) = foldl place (0, 1, []) members
        layout = AggregateLayout (TypeSize (roundUp finalAlignment finalSize)) finalAlignment finalEntries
    modify' (\state -> state {typeCheckerTypes = Map.insert tag layout table})
  pure (AggregateDeclaration annotation kind tag
    [MemberDeclaration memberAnnotation name typ | MemberDeclaration memberAnnotation name typ <- members])

adjustParameterType :: CType -> CType
adjustParameterType (ArrayType element _) = PointerType element
adjustParameterType typ                   = typ

checkFunction  :: FunctionDeclaration ControlFlowResolved -> TypeChecker (FunctionDeclaration TypeChecked)
checkFunction (FunctionDeclaration annotation name parameters body storage) = do
  table <- gets typeCheckerTypes
  symbols <- gets typeCheckerSymbolTable
  let parsedType = parsedDeclarationType annotation
      declared = case parsedType of
        FunctionType parameterTypes result -> FunctionType (map adjustParameterType parameterTypes) result
        _ -> parsedType
      hasBody = isJust body
  validateType annotation parsedType
  case declared of
    FunctionType parameterTypes returnType | length parameterTypes == length parameters -> do
      when (VoidType `elem` parameterTypes) (throwError (semanticError annotation IncompatibleTypes))
      when (hasBody && (any (not . isCompleteType table) parameterTypes || (returnType /= VoidType && not (isCompleteType table returnType))))
        (throwError (semanticError annotation IncompatibleTypes))
      (defined, global) <- case Map.lookup name symbols of
        Nothing -> pure (hasBody, storage /= Just Static)
        Just (Symbol oldType (FunctionAttrs oldDefined oldGlobal)) -> do
          when (oldType /= declared) (throwError (semanticError annotation IncompatibleTypes))
          when (oldGlobal && storage == Just Static) (throwError (semanticError annotation IncompatibleTypes))
          when (hasBody && oldDefined) (throwError (semanticError annotation FunctionDefinedMoreThanOnce))
          pure (oldDefined || hasBody, oldGlobal)
        Just _ -> throwError (semanticError annotation IncompatibleTypes)
      addSymbol name (Symbol declared (FunctionAttrs defined global))
      body' <- case body of
        Nothing -> pure Nothing
        Just block -> Just <$> withCurrentFunction name returnType (do
          mapM_
            (\(parameter, typ) ->
              addSymbol parameter (Symbol typ LocalAttrs))
            (zip parameters parameterTypes)
          checkBlock block)
      pure (FunctionDeclaration (Typed annotation declared RValue) name parameters body' storage)
    _ -> throwError (semanticError annotation IncompatibleTypes)

checkLocalFunction :: FunctionDeclaration ControlFlowResolved -> TypeChecker (FunctionDeclaration TypeChecked)
checkLocalFunction declaration@(FunctionDeclaration annotation _ _ _ storage) = do
  when (storage == Just Static) (throwError (semanticError annotation IncompatibleTypes))
  checkFunction declaration

checkFileVariable :: VarDeclaration ControlFlowResolved -> TypeChecker (VarDeclaration TypeChecked)
checkFileVariable (VarDeclaration annotation name initialiser storage) = do
  let declared = parsedDeclarationType annotation
  validateType annotation declared
  when (storage /= Just Extern || isJust initialiser) (validateObjectType annotation declared)

  symbols <- gets typeCheckerSymbolTable

  (global, oldInitial) <- case Map.lookup name symbols of
    Nothing ->
      pure (storage /= Just Static, NoInitializer)

    Just (Symbol oldType (StaticAttrs oldInitial oldGlobal)) -> do
      when (oldType /= declared) $
        throwError (semanticError annotation IncompatibleTypes)

      global <- if storage == Just Extern
        then pure oldGlobal
        else do
          when ((storage /= Just Static) /= oldGlobal) $
            throwError (semanticError annotation IncompatibleTypes)
          pure oldGlobal

      pure (global, oldInitial )

    Just _ ->
      throwError $ semanticError annotation IncompatibleTypes
  addSymbol name $
    Symbol declared (StaticAttrs oldInitial global)

  initialiser' <- traverse (checkInitializer declared) initialiser

  newInitial <- case initialiser' of
    Just expr -> staticInitialOrError declared expr
    Nothing
      | storage == Just Extern -> pure NoInitializer
      | otherwise              -> pure Tentative

  finalInitial <- mergeInitial annotation oldInitial newInitial

  addSymbol name $
    Symbol declared (StaticAttrs finalInitial global)

  pure $
    VarDeclaration (Typed annotation declared LValue)
      name initialiser' storage

checkLocalVariable :: VarDeclaration ControlFlowResolved -> TypeChecker (VarDeclaration TypeChecked)
checkLocalVariable (VarDeclaration annotation name initialiser storage) = do
  let declared = parsedDeclarationType annotation
  validateType annotation declared
  when (storage /= Just Extern) (validateObjectType annotation declared)
  initialiser' <- case storage of
    Nothing -> do
      addSymbol name (Symbol declared LocalAttrs)
      traverse (checkInitializer declared) initialiser

    Just Extern -> do
      when (isJust initialiser) $
        throwError (semanticError annotation IncompatibleTypes)

      symbols <- gets typeCheckerSymbolTable
      case Map.lookup name symbols of
        Nothing ->
          addSymbol name $
              Symbol declared (StaticAttrs NoInitializer True)
        Just (Symbol oldType _) ->
          when (oldType /= declared) $
            throwError (semanticError annotation IncompatibleTypes)
      pure Nothing

    Just Static -> do
      addSymbol name $
        Symbol declared (StaticAttrs NoInitializer False)

      initialiser' <- traverse (checkInitializer declared) initialiser
      initialiser'' <- case initialiser' of
        Nothing ->
          zeroInitial declared
        Just expr ->
          staticInitialOrError declared expr

      addSymbol name $
        Symbol declared (StaticAttrs initialiser'' False)

      pure initialiser'


  pure $
    VarDeclaration (Typed annotation declared LValue)
      name initialiser' storage

mergeInitial :: HasSourceSpan annotation => annotation -> InitialValue -> InitialValue -> TypeChecker InitialValue
mergeInitial annotation old new
  | explicit old && explicit new = throwError (semanticError annotation IncompatibleTypes)
  | explicit old = pure old
  | explicit new = pure new
  | old == Tentative || new == Tentative = pure Tentative
  | otherwise = pure NoInitializer
  where
    explicit Tentative     = False
    explicit NoInitializer = False
    explicit _             = True

constantOrError :: Exp TypeChecked -> TypeChecker Constant
constantOrError expression =
  gets typeCheckerTypes >>= \table -> either throwError pure (evaluateConstant table expression)

staticInitialOrError :: CType -> Initializer TypeChecked -> TypeChecker InitialValue
staticInitialOrError declared (SingleInitializer expression) = do
  table <- gets typeCheckerTypes
  case expression of
    _ | isPointerType declared && isNullPointerValue table expression -> pure (InitialZero 8)
    Cast _ PointerType {} operand | isPointerType (getExpressionType operand) -> staticInitialOrError declared (SingleInitializer operand)
    Cast _ PointerType {} (StringLiteral _ value) -> pure (InitialString value)
    Unary _ AddressOf (Var _ name) | isPointerType declared -> do
      symbol <- lookupSymbolAt (typedExpressionAnnotation expression) name
      case symbolAttrs symbol of
        StaticAttrs {} -> pure (InitialPointer name)
        _ -> throwError (semanticError (typedExpressionAnnotation expression) NotConstantExpression)
    _ -> Initial <$> constantOrError expression
staticInitialOrError typ@(AggregateType kind _) (CompoundInitializer initializers) = do
  table <- gets typeCheckerTypes
  case lookupAggregate table typ of
    Nothing -> error "validated initializer has no aggregate layout"
    Just layout -> do
      let members = if kind == UnionKind then take 1 (aggregateMembers layout) else aggregateMembers layout
      (end, values) <- foldM (\(offset, values) (member, initial) -> do
        value <- staticInitialOrError (memberType member) initial
        let size = maybe 0 typeSizeBytes (typeSize table (memberType member))
        pure (memberOffset member + size, values <> [InitialZero (memberOffset member - offset), value]))
        (0, []) (zip members initializers)
      pure (InitialArray (values <> [InitialZero (typeSizeBytes (aggregateSize layout) - end)]))
staticInitialOrError (ArrayType element count) (CompoundInitializer initializers) = do
  values <- mapM (staticInitialOrError element) initializers
  zeros <- mapM (const (zeroInitial element)) [toInteger (length values) .. count - 1]
  pure (InitialArray (values <> zeros))
staticInitialOrError _ (CompoundInitializer _) = error "TACKY invariant violated: non-array compound initializer"

zeroInitial :: CType -> TypeChecker InitialValue
zeroInitial typ = case typ of
  AggregateType {} -> do
    table <- gets typeCheckerTypes
    case typeSize table typ of
      Just (TypeSize bytes) -> pure (InitialZero bytes)
      Nothing               -> error "incomplete zero initializer"
  ArrayType element count -> InitialArray <$> mapM (const (zeroInitial element)) [1 .. count]
  PointerType _ -> pure (InitialZero 8)
  _ -> maybe (error "TACKY invariant violated: non-object zero initializer") (pure . Initial) (zeroConstant typ)

addSymbol :: Identifier -> Symbol -> TypeChecker ()
addSymbol name symbol = do
  symbols <- gets typeCheckerSymbolTable
  modify' $ \state ->
    state {typeCheckerSymbolTable = Map.insert name symbol symbols}

lookupSymbolAt :: HasSourceSpan annotation => annotation -> Identifier -> TypeChecker Symbol
lookupSymbolAt annotation name = do
  symbols <- gets typeCheckerSymbolTable
  maybe (throwError (semanticError annotation (MissingSymbol name))) pure (Map.lookup name symbols)

checkBlock :: Block ControlFlowResolved -> TypeChecker (Block TypeChecked)
checkBlock (Block items) = Block <$> mapM checkBlockItem items

checkBlockItem :: BlockItem ControlFlowResolved -> TypeChecker (BlockItem TypeChecked)
checkBlockItem item = case item of
  BlockDeclaration declaration -> BlockDeclaration <$> checkLocalDeclaration declaration
  BlockStatement statement -> BlockStatement <$> checkStatement statement

checkStatement :: Statement ControlFlowResolved -> TypeChecker (Statement TypeChecked)
checkStatement statement = case statement of
  LabeledStatement label body -> LabeledStatement <$> checkLabel label <*> checkStatement body
  UnlabeledStatement body -> UnlabeledStatement <$> checkUnlabeled body

checkUnlabeled :: UnlabeledStatement ControlFlowResolved -> TypeChecker (UnlabeledStatement TypeChecked)
checkUnlabeled statement = case statement of
  Expression annotation expression -> do
    expression' <- checkExpression expression
    pure (Expression (Typed annotation (getExpressionType expression') RValue) expression')
  Compound annotation block -> Compound annotation <$> checkBlock block
  If annotation condition consequent alternative -> If annotation <$> checkScalar condition <*> checkStatement consequent <*> traverse checkStatement alternative
  Switch annotation expression body -> Switch annotation <$> checkInteger expression <*> checkStatement body
  While annotation condition body -> While annotation <$> checkScalar condition <*> checkStatement body
  DoWhile annotation body condition -> DoWhile annotation <$> checkStatement body <*> checkScalar condition
  For annotation initial condition post body -> For annotation <$> checkForInit initial <*> traverse checkScalar condition <*> traverse checkExpression post <*> checkStatement body
  Goto annotation name -> pure (Goto annotation name)
  Continue annotation -> pure (Continue annotation)
  Break annotation -> pure (Break annotation)
  Null annotation -> pure (Null annotation)
  Return annotation expression ->
    gets typeCheckerCurrentFunc >>= \case
      Nothing -> throwError $ semanticError annotation IncompatibleTypes
      Just (_, returnTyp) -> case (returnTyp, expression) of
        (VoidType, Nothing) -> pure (Return annotation Nothing)
        (VoidType, Just _) -> throwError (semanticError annotation IncompatibleTypes)
        (_, Nothing) -> throwError (semanticError annotation IncompatibleTypes)
        (_, Just operand) -> do
          operand' <- checkExpression operand >>= convertTo returnTyp
          pure (Return annotation (Just operand'))

checkForInit :: ForInit ControlFlowResolved -> TypeChecker (ForInit TypeChecked)
checkForInit initial = case initial of
  InitDecl declaration@(VarDeclaration annotation _ _ storage) -> do
    when (isJust storage) (throwError (semanticError annotation IncompatibleTypes))
    InitDecl <$> checkLocalVariable declaration
  InitExp expression -> InitExp <$> traverse checkExpression expression

checkLabel :: Label ControlFlowResolved -> TypeChecker (Label TypeChecked)
checkLabel label = case label of
  Label annotation name    -> pure (Label annotation name)
  Case annotation expression -> do
    expression' <- checkInteger expression
    constant <- constantOrError expression'
    pure (Case annotation constant)
  Default annotation       -> pure (Default annotation)

checkExpression :: Exp ControlFlowResolved -> TypeChecker (Exp TypeChecked)
checkExpression expression = do
  checked <- checkExpressionRaw expression
  table <- gets typeCheckerTypes
  case getExpressionType checked of
    typ@AggregateType {} | not (isCompleteType table typ) -> throwError (semanticError (typedExpressionAnnotation checked) IncompatibleTypes)
    _ -> decayArray checked

checkExpressionRaw :: Exp ControlFlowResolved -> TypeChecker (Exp TypeChecked)
checkExpressionRaw expression = gets typeCheckerTypes >>= \table -> case expression of
  Constant annotation value -> do
    let typ = constantType value
        annotation' = Typed annotation typ RValue
    pure $ Constant annotation' value

  Cast annotation typ expr -> do
    validateType annotation typ
    expr' <- checkExpression expr
    unlessExplicitCast annotation typ expr'
    let annotation' = Typed annotation typ RValue
    pure (Cast annotation' typ expr')

  Var annotation name -> do
    Symbol typ _ <- lookupSymbolAt annotation name
    let annotation' = Typed annotation typ LValue
    case typ of
      FunctionType {} -> throwError (semanticError annotation FunctionUsedAsVariable)
      _ -> pure $ Var annotation' name

  StringLiteral annotation value ->
    pure (StringLiteral (Typed annotation (ArrayType (CharacterType PlainCharacter) (toInteger (Text.length value) + 1)) LValue) value)

  SizeOf annotation operand -> do
    operand' <- checkExpressionRaw operand
    unless (isCompleteType table (getExpressionType operand')) (throwError (semanticError annotation IncompatibleTypes))
    pure (SizeOf (Typed annotation (IntegerType LongRank Unsigned) RValue) operand')
  SizeOfType annotation typ -> do
    validateObjectType annotation typ
    pure (SizeOfType (Typed annotation (IntegerType LongRank Unsigned) RValue) typ)
  Dot annotation base member -> do
    base' <- checkExpression base
    case lookupMember table (getExpressionType base') member of
      Just layout -> pure (Dot (Typed annotation (memberType layout) (expressionCategory base')) base' member)
      Nothing -> throwError (semanticError annotation IncompatibleTypes)
  Arrow annotation base member -> do
    base' <- checkExpression base
    case getExpressionType base' of
      PointerType typ -> case lookupMember table typ member of
        Just layout -> pure (Arrow (Typed annotation (memberType layout) LValue) base' member)
        Nothing -> throwError (semanticError annotation IncompatibleTypes)
      _ -> throwError (semanticError annotation IncompatibleTypes)

  Unary annotation Negate operand -> do
    operand' <- checkNumber operand
    let typ = getExpressionType operand'
    pure $ Unary (Typed annotation typ RValue) Negate operand'
  Unary annotation Complement operand -> do
    operand' <- checkInteger operand
    let typ = getExpressionType operand'
    pure $ Unary (Typed annotation typ RValue) Complement operand'
  Unary annotation Not operand ->
    Unary (Typed annotation (IntegerType IntRank Signed) RValue) Not <$> checkScalar operand
  Unary annotation AddressOf operand -> do
    operand' <- checkLValue operand
    pure $ Unary (Typed annotation (PointerType (getExpressionType operand')) RValue) AddressOf operand'
  Unary annotation Dereference operand -> do
    operand' <- checkExpression operand
    case getExpressionType operand' of
      PointerType typ | typ /= VoidType -> pure $ Unary (Typed annotation typ LValue) Dereference operand'
      _ -> throwError (semanticError annotation IncompatibleTypes)
  Unary annotation (UnaryAssignmentOperator op) operand -> do
    operand' <- checkLValue operand
    unless (isNumberType (getExpressionType operand') || isCompletePointer table (getExpressionType operand'))
      (throwError (semanticError annotation IncompatibleTypes))
    let typ = getExpressionType operand'
    pure $ Unary (Typed annotation typ RValue) (UnaryAssignmentOperator op) operand'

  Binary annotation operator exp1 exp2 -> do
    if
      | operator `elem` [Add, Subtract] -> do
          -- Addition and subtraction apply the integer promotions before
          -- selecting either arithmetic or pointer arithmetic.
          exp1' <- checkExpression exp1 >>= promoteCharacter
          exp2' <- checkExpression exp2 >>= promoteCharacter
          pointerArithmetic exp1' exp2'
      | operator `elem` [Multiply, Divide] -> do
          exp1' <- checkNumber exp1
          exp2' <- checkNumber exp2
          commonTypedExp Nothing exp1' exp2'
      | operator `elem` [Remainder, BitAnd, BitOr, BitXOR] -> do
          exp1' <- checkInteger exp1
          exp2' <- checkInteger exp2
          commonTypedExp Nothing exp1' exp2'
      | operator `elem` [BitShiftLeft, BitShiftRight] -> do
          exp1' <- checkInteger exp1
          exp2' <- checkInteger exp2
          let typ = getExpressionType  exp1'
          pure $ Binary (Typed annotation typ RValue)
            operator exp1' exp2'
      | operator `elem` [And, Or] -> do
          exp1' <- checkScalar exp1
          exp2' <- checkScalar exp2
          pure $ Binary (Typed annotation (IntegerType IntRank Signed) RValue)
            operator exp1' exp2'
      | operator `elem` [EqualsTo, NotEqualsTo, Less, LessOrEqual, Greater, GreaterOrEqual] -> do
          exp1' <- checkExpression exp1
          exp2' <- checkExpression exp2
          comparisonTypedExp exp1' exp2'
      | otherwise -> do
          exp1' <- checkNumber exp1
          exp2' <- checkNumber exp2
          commonTypedExp (Just (IntegerType IntRank Signed)) exp1' exp2'
    where
      pointerArithmetic exp1' exp2'
        | isNumberType typ1 && isNumberType typ2 = commonTypedExp Nothing exp1' exp2'
        | isCompletePointer table typ1 && isIntegerType typ2 =
            pure (Binary (Typed annotation typ1 RValue) operator exp1' exp2')
        | operator == Add && isIntegerType typ1 && isCompletePointer table typ2 =
            pure (Binary (Typed annotation typ2 RValue) operator exp1' exp2')
        | operator == Subtract && typ1 == typ2 && isCompletePointer table typ1 =
            pure (Binary (Typed annotation (IntegerType LongRank Signed) RValue) operator exp1' exp2')
        | otherwise = throwError (semanticError annotation IncompatibleTypes)
        where
          typ1 = getExpressionType exp1'
          typ2 = getExpressionType exp2'
      commonTypedExp :: Maybe CType -> Exp TypeChecked -> Exp TypeChecked -> TypeChecker (Exp TypeChecked)
      commonTypedExp overrideTyp exp1' exp2' = do
        let typ1 = getExpressionType exp1'
            typ2 = getExpressionType exp2'

        commonType <- case getCommonType typ1 typ2 of
          Nothing ->
            throwError (semanticError annotation IncompatibleTypes)
          Just typ ->
            pure typ

        exp1'' <- convertTo commonType exp1'
        exp2'' <- convertTo commonType exp2'

        let resultType = fromMaybe commonType overrideTyp
            annotation' = Typed annotation resultType RValue

        pure $ Binary annotation' operator exp1'' exp2''

      comparisonTypedExp exp1' exp2'
        | isNumberType typ1 && isNumberType typ2 = commonTypedExp (Just intType) exp1' exp2'
        | operator `elem` [EqualsTo, NotEqualsTo]
        , Just typ <- commonPointerType table exp1' exp2' = do
            left <- convertTo typ exp1'
            right <- convertTo typ exp2'
            pure (Binary (Typed annotation intType RValue) operator left right)
        | typ1 == typ2 && isPointerType typ1 =
            pure (Binary (Typed annotation intType RValue) operator exp1' exp2')
        | otherwise = throwError (semanticError annotation IncompatibleTypes)
        where
          typ1 = getExpressionType exp1'
          typ2 = getExpressionType exp2'
          intType = IntegerType IntRank Signed

  Assignment annotation left operator right -> do
    left' <- checkLValue left
    right' <- checkExpression right

    let leftType = getExpressionType left'
    unless (isScalarType leftType || (operator == Assign && isAggregateType leftType)) (throwError (semanticError annotation InvalidLHS))

    (operationType, right'') <- case operator of
      Assign -> do
        right'' <- convertTo leftType right'
        pure (leftType, right'')

      AddAssign -> pointerOrArithmeticAssignment left' right'
      SubAssign -> pointerOrArithmeticAssignment left' right'
      MulAssign -> arithmeticAssignment left' right'
      DivAssign -> arithmeticAssignment left' right'

      RemAssign    -> integerAssignment left' right'
      BitAndAssign -> integerAssignment left' right'
      BitOrAssign  -> integerAssignment left' right'
      BitXORAssign -> integerAssignment left' right'

      BitShiftLeftAssign  -> shiftAssignment left' right'
      BitShiftRightAssign -> shiftAssignment left' right'

    pure $
      Assignment
        (TypedAssignment (Typed annotation leftType RValue) operationType)
        left' operator right''

    where
      commonType :: Exp TypeChecked -> Exp TypeChecked -> TypeChecker CType
      commonType lhs rhs =
        case getCommonType (getExpressionType lhs) (getExpressionType rhs) of
            Just typ -> pure typ
            Nothing  -> throwError $ semanticError annotation IncompatibleTypes

      pointerOrArithmeticAssignment lhs rhs = do
        case (getExpressionType lhs, getExpressionType rhs) of
          (pointer@PointerType {}, typ) | isCompletePointer table pointer && isIntegerType typ -> pure (pointer, rhs)
          _ -> arithmeticAssignment lhs rhs

      arithmeticAssignment lhs rhs = do
        void $ assertNumber lhs
        void $ assertNumber rhs
        operationType <- commonType lhs rhs
        rhs' <- convertTo operationType rhs
        pure (operationType, rhs')

      integerAssignment lhs rhs = do
        void $ assertInteger lhs
        void $ assertInteger rhs
        operationType <- commonType lhs rhs
        rhs' <- convertTo operationType rhs
        pure (operationType, rhs')

      shiftAssignment lhs rhs = do
        lhs' <- assertInteger lhs >>= promoteCharacter
        rhs' <- assertInteger rhs >>= promoteCharacter
        pure (getExpressionType lhs', rhs')

  Conditional annotation condition consequent alternative -> do
    condition' <- checkScalar condition
    consequent' <- checkExpression consequent
    alternative' <- checkExpression alternative
    case conditionalType table consequent' alternative' of
      Nothing -> throwError (semanticError  annotation  IncompatibleTypes)
      Just typ -> do
        consequent'' <- convertTo typ consequent'
        alternative'' <- convertTo typ alternative'
        pure (Conditional (Typed annotation typ RValue) condition' consequent'' alternative'')

  FunctionCall annotation name arguments ->
    lookupSymbolAt annotation name >>= (symbolType >>> \case
      FunctionType parameterTypes resultType -> do
        when (resultType /= VoidType && not (isCompleteType table resultType)) (throwError (semanticError annotation IncompatibleTypes))
        when (any (not . isCompleteType table) parameterTypes) (throwError (semanticError annotation IncompatibleTypes))
        when (length parameterTypes /= length arguments) $
          throwError (semanticError annotation IncompatibleTypes)
        arguments' <- mapM checkExpression arguments >>= zipWithM convertTo parameterTypes
        pure $ FunctionCall (Typed annotation resultType RValue) name arguments'
      _ -> throwError (semanticError annotation VariableUsedAsFunction))

  Subscript annotation array index -> do
    array' <- checkExpression array
    index' <- checkExpression index
    case (getExpressionType array', getExpressionType index') of
      (PointerType element, indexType) | isCompleteType table element && isIntegerType indexType ->
        pure (Subscript (Typed annotation element LValue) array' index')
      (indexType, PointerType element) | isIntegerType indexType && isCompleteType table element ->
        pure (Subscript (Typed annotation element LValue) index' array')
      _ -> throwError (semanticError annotation IncompatibleTypes)

checkScalar :: Exp ControlFlowResolved -> TypeChecker (Exp TypeChecked)
checkScalar expr = checkExpression expr >>= assertScalar

-- Accept pointers in the future
assertScalar :: Exp TypeChecked -> TypeChecker (Exp TypeChecked)
assertScalar = assertType isScalarType

checkNumber :: Exp ControlFlowResolved -> TypeChecker (Exp TypeChecked)
checkNumber expr = checkExpression expr >>= promoteCharacter >>= assertNumber

assertNumber :: Exp TypeChecked -> TypeChecker (Exp TypeChecked)
assertNumber = assertType isNumberType

checkInteger :: Exp ControlFlowResolved -> TypeChecker (Exp TypeChecked)
checkInteger expr = checkExpression expr >>= promoteCharacter >>= assertInteger

promoteCharacter :: Exp TypeChecked -> TypeChecker (Exp TypeChecked)
promoteCharacter expression = case getExpressionType expression of
  CharacterType _ -> convertTo (IntegerType IntRank Signed) expression
  _               -> pure expression

assertInteger :: Exp TypeChecked -> TypeChecker (Exp TypeChecked)
assertInteger = assertType isIntegerType

checkLValue :: Exp ControlFlowResolved -> TypeChecker (Exp TypeChecked)
checkLValue expr = checkExpressionRaw expr >>= assertLValue

assertLValue :: Exp TypeChecked -> TypeChecker (Exp TypeChecked)
assertLValue expr =
  if expressionCategory expr == LValue
    then pure expr
    else throwError $
      semanticError (typedExpressionAnnotation expr) InvalidLHS

assertType :: (CType -> Bool) -> Exp TypeChecked -> TypeChecker (Exp TypeChecked)
assertType predicate expr =
  if predicate $ getExpressionType expr
    then pure expr
    else throwError $
      semanticError (typedExpressionAnnotation expr) IncompatibleTypes

getExpressionType :: Exp TypeChecked -> CType
getExpressionType expression = getType (typedExpressionAnnotation expression)

expressionCategory :: Exp TypeChecked -> ValueCategory
expressionCategory expression = typedValueCategory (typedExpressionAnnotation expression)

decayArray :: Exp TypeChecked -> TypeChecker (Exp TypeChecked)
decayArray expression = case getExpressionType expression of
  ArrayType element _ ->
    pure (Cast (Typed (typedPrevious (typedExpressionAnnotation expression)) (PointerType element) RValue)
      (PointerType element) expression)
  _ -> pure expression

checkInitializer :: CType -> Initializer ControlFlowResolved -> TypeChecker (Initializer TypeChecked)
checkInitializer declared initializer = case initializer of
  -- A string literal initializes an array of plain chars directly.  It is not
  -- an ordinary expression conversion: checking the expression would decay
  -- the array to a pointer before we could distribute its bytes.
  SingleInitializer expression@(StringLiteral annotation value) -> case declared of
    ArrayType (CharacterType characterKind) count
      | toInteger (Text.length value) > count ->
          throwError (semanticError annotation IncompatibleTypes)
      | otherwise ->
          pure . CompoundInitializer . map (characterInitializer annotation characterKind) $
            Text.unpack (if toInteger (Text.length value) == count then value else Text.snoc value '\0')
    _ -> SingleInitializer <$> (checkExpression expression >>= convertTo declared)
  SingleInitializer expression -> SingleInitializer <$> (checkExpression expression >>= convertTo declared)
  CompoundInitializer initializers -> case declared of
    AggregateType kind _ -> do
      table <- gets typeCheckerTypes
      case lookupAggregate table declared of
        Nothing -> initializerTypeError initializers
        Just layout -> do
          let members = if kind == UnionKind then take 1 (aggregateMembers layout) else aggregateMembers layout
          when (length initializers > length members) (initializerTypeError initializers)
          explicit <- zipWithM (checkInitializer . memberType) members initializers
          let firstAnnotation = initializerAnnotation initializers
          omitted <- mapM (zeroInitializer firstAnnotation . memberType) (drop (length initializers) members)
          pure (CompoundInitializer (explicit <> omitted))
    ArrayType element arrayLength -> do
      when (toInteger (length initializers) > arrayLength) (initializerTypeError initializers)
      CompoundInitializer <$> mapM (checkInitializer element) initializers
    _ -> initializerTypeError initializers
  where
    initializerTypeError [] = error "empty compound initializer is rejected by the parser"
    initializerTypeError (SingleInitializer expression : _) = do
      checked <- checkExpression expression
      throwError (semanticError (typedExpressionAnnotation checked) IncompatibleTypes)
    initializerTypeError (CompoundInitializer nested : _) = initializerTypeError nested

    initializerAnnotation (SingleInitializer expression : _) = parsedAnnotation expression
    initializerAnnotation (CompoundInitializer nested : _) = initializerAnnotation nested
    initializerAnnotation [] = error "empty initializer"

    characterInitializer annotation characterKind character =
      SingleInitializer (Constant (Typed annotation (CharacterType characterKind) RValue)
        (IntegerConstant (characterConstant characterKind (ord character))))

    characterConstant UnsignedCharacter = CUChar . fromInteger . toInteger
    characterConstant _                 = CChar . fromInteger . toInteger

canImplicitlyConvert :: TypeTable -> CType -> Exp TypeChecked -> Bool
canImplicitlyConvert table target expr
  | target == source && isAggregateType target = True
  | isNumberType target && isNumberType source = True
  | isVoidPointer target && isPointerType source = True
  | isPointerType target && isVoidPointer source = True
  | target == source && isPointerType target = True
  | isPointerType target && isNullPointerConstant table expr = True
  | otherwise = False
  where
    source = getExpressionType expr

unlessExplicitCast :: ParsedNode -> CType -> Exp TypeChecked -> TypeChecker ()
unlessExplicitCast annotation target expr
  | target == VoidType = pure ()
  | isArrayType target = throwError (semanticError annotation IncompatibleTypes)
  | isNumberType target && isNumberType source = pure ()
  | isPointerType target && isPointerType source = pure ()
  | isPointerType target && isIntegerType source = pure ()
  | isIntegerType target && isPointerType source = pure ()
  | otherwise = throwError (semanticError annotation IncompatibleTypes)
  where
    source = getExpressionType expr

isNullPointerConstant :: TypeTable -> Exp TypeChecked -> Bool
isNullPointerConstant table expression
  | not (isIntegerType (getExpressionType expression)) = False
  | otherwise = case evaluateConstant table expression of
      Right (IntegerConstant value) -> constantInteger value == 0
      _                             -> False

isNullPointerValue :: TypeTable -> Exp TypeChecked -> Bool
isNullPointerValue table (Cast _ PointerType {} expression) = isNullPointerValue table expression
isNullPointerValue table expression = isNullPointerConstant table expression

conditionalType :: TypeTable -> Exp TypeChecked -> Exp TypeChecked -> Maybe CType
conditionalType table consequent alternative
  | consequentType == alternativeType && isAggregateType consequentType = Just consequentType
  | consequentType == VoidType && alternativeType == VoidType = Just VoidType
  | isNumberType consequentType && isNumberType alternativeType =
      getCommonType consequentType alternativeType
  | otherwise = commonPointerType table consequent alternative
  where
    consequentType = getExpressionType consequent
    alternativeType = getExpressionType alternative

isVoidPointer :: CType -> Bool
isVoidPointer (PointerType VoidType) = True
isVoidPointer _                      = False

commonPointerType :: TypeTable -> Exp TypeChecked -> Exp TypeChecked -> Maybe CType
commonPointerType table left right
  | leftType == rightType && isPointerType leftType = Just leftType
  | isPointerType leftType && isNullPointerConstant table right = Just leftType
  | isNullPointerConstant table left && isPointerType rightType = Just rightType
  | isVoidPointer leftType && isPointerType rightType = Just leftType
  | isPointerType leftType && isVoidPointer rightType = Just rightType
  | otherwise = Nothing
  where
    leftType = getExpressionType left
    rightType = getExpressionType right

withCurrentFunction :: Identifier -> CType -> TypeChecker a -> TypeChecker a
withCurrentFunction name returnType action = do
  previous <- gets typeCheckerCurrentFunc
  modify' $ \state ->
    state { typeCheckerCurrentFunc = Just (name, returnType) }

  result <- action

  modify' $ \state ->
    state { typeCheckerCurrentFunc = previous }

  pure result


typedExpressionAnnotation :: Exp TypeChecked -> Typed ParsedNode
typedExpressionAnnotation expression = case expression of
  Constant annotation _        -> annotation
  Cast annotation _ _          -> annotation
  Var annotation _             -> annotation
  Unary annotation _ _         -> annotation
  Binary annotation _ _ _      -> annotation
  Assignment annotation _ _ _  -> typedAssignmentPrevious annotation
  Conditional annotation _ _ _ -> annotation
  FunctionCall annotation _ _  -> annotation
  Subscript annotation _ _     -> annotation
  StringLiteral annotation _   -> annotation
  SizeOf annotation _          -> annotation
  SizeOfType annotation _      -> annotation
  Dot annotation _ _           -> annotation
  Arrow annotation _ _         -> annotation

isAggregateType :: CType -> Bool
isAggregateType AggregateType {} = True
isAggregateType _                = False

parsedAnnotation :: Exp ControlFlowResolved -> ParsedNode
parsedAnnotation expression = case expression of
  Constant annotation _        -> annotation
  Var annotation _             -> annotation
  Cast annotation _ _          -> annotation
  Unary annotation _ _         -> annotation
  Binary annotation _ _ _      -> annotation
  Assignment annotation _ _ _  -> annotation
  Conditional annotation _ _ _ -> annotation
  FunctionCall annotation _ _  -> annotation
  Subscript annotation _ _     -> annotation
  StringLiteral annotation _   -> annotation
  SizeOf annotation _          -> annotation
  SizeOfType annotation _      -> annotation
  Dot annotation _ _           -> annotation
  Arrow annotation _ _         -> annotation

zeroInitializer :: ParsedNode -> CType -> TypeChecker (Initializer TypeChecked)
zeroInitializer annotation typ = case typ of
  ArrayType element count -> CompoundInitializer <$> mapM (const (zeroInitializer annotation element)) [1 .. count]
  AggregateType kind _ -> do
    table <- gets typeCheckerTypes
    case lookupAggregate table typ of
      Just layout -> CompoundInitializer <$> mapM (zeroInitializer annotation . memberType)
        (if kind == UnionKind then take 1 (aggregateMembers layout) else aggregateMembers layout)
      Nothing -> throwError (semanticError annotation IncompatibleTypes)
  PointerType {} -> pure (SingleInitializer (Cast (Typed annotation typ RValue) typ
    (Constant (Typed annotation (IntegerType IntRank Signed) RValue) (IntegerConstant (CInt 0)))))
  _ -> case zeroConstant typ of
    Just value -> pure (SingleInitializer (Constant (Typed annotation typ RValue) value))
    Nothing -> throwError (semanticError annotation IncompatibleTypes)
