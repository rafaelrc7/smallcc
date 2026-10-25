{-# LANGUAGE FlexibleContexts  #-}
{-# LANGUAGE LambdaCase        #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies      #-}

module Tacky.Lower (lowerProgram) where

import           Control.Monad              (forM_, void)
import           Control.Monad.State.Strict (State, execState, gets, modify')
import qualified Data.Map                   as Map
import           Data.Maybe                 (fromMaybe, mapMaybe)
import qualified Data.Set                   as Set
import           Data.Text                  (Text)
import qualified Data.Text                  as T
import           Language.C.Annotation      (HasOperationType (getOperationType),
                                             HasType (getType))
import qualified Language.C.Constant        as CC
import           Language.C.Layout
import           Language.C.Name            (Identifier (..), LabelName (..),
                                             TemporaryId (..), UniqueId (..),
                                             identifierText)
import qualified Language.C.Syntax          as C
import           Language.C.Type            (AggregateKind (..),
                                             CType (AggregateType, ArrayType, CharacterType, FloatingType, FunctionType, IntegerType, PointerType, VoidType),
                                             CharacterKind (..),
                                             FloatingRank (..),
                                             IntegerRank (..), Signedness (..),
                                             TypeSize (..))
import           Numeric.Natural            (Natural)
import qualified Semantic.Symbol            as Semantic
import           SemanticAnalyzer.Phase     (HasResolvedLabel (resolvedLabel),
                                             HasSwitchMetadata (..),
                                             LowerablePhase, SwitchLabel (..),
                                             expressionType)
import           Tacky.IR
import           Tacky.Symbol

data LowerState = LowerState
  { currentFunction :: Identifier,
    lowerTypes      :: TypeTable,
    nextTemporary   :: Natural,
    nextLabel       :: Natural,
    symbols         :: SymbolTable,
    instructions    :: [Instruction],
    stringConstants :: [(Identifier, Text)]
  }

type Lower = State LowerState

lowerProgram :: LowerablePhase p => TypeTable -> Semantic.SymbolTable -> C.Program p -> TackyResult
lowerProgram types semanticSymbols (C.Program declarations) =
  TackyResult
    (Program (map fst lowered ++ map (\(value, name) -> StaticString name value) (Map.toList staticStrings) ++ concatMap (map (uncurry StaticString) . stringConstants . snd) lowered ++ lowerStaticVariables types initialSymbols))
    finalSymbols
    types
  where
    staticStrings = Map.fromList [(value, Identifier ("static_string." <> T.pack (show index)))
      | (index, value) <- zip [(0 :: Int)..] (Set.toList (Set.fromList (concatMap collect (Map.elems semanticSymbols))))]
    collect (Semantic.Symbol _ (Semantic.StaticAttrs initial _)) = strings initial
    collect _ = []
    strings (Semantic.InitialString value) = [value]
    strings (Semantic.InitialArray values) = concatMap strings values
    strings _                              = []
    initialSymbols = Map.union (Map.fromList [(NamedValue name, Symbol (ArrayType (CharacterType PlainCharacter) (toInteger (T.length value) + 1)) (StaticAttributes NoInitializer False)) | (value, name) <- Map.toList staticStrings]) (convertSymbols staticStrings semanticSymbols)

    lowered = mapMaybe lower declarations

    lower (C.FunDecl function) = lowerFunction types initialSymbols function
    lower (C.VarDecl _)        = Nothing
    lower (C.AggregateDecl _)  = Nothing

    finalSymbols =
      foldl
        (\table (_, state) -> Map.union (symbols state) table)
        initialSymbols
        lowered

lowerFunction :: LowerablePhase p => TypeTable -> SymbolTable -> C.FunctionDeclaration p -> Maybe (TopLevel, LowerState)
lowerFunction _ _ (C.FunctionDeclaration _ _ _ Nothing _) = Nothing
lowerFunction types table (C.FunctionDeclaration annotation name parameters (Just body) _) =
  Just (Function name global parameters (instructions state), state)
  where
    initial = LowerState name types 1 1 table [] []
    state = execState (lowerBlock body >> lowerDefaultReturn annotation) initial
    global = case Map.lookup (NamedValue name) table of
      Just (Symbol _ (FunctionAttributes _ value)) -> value
      _                                            -> False

lowerDefaultReturn :: HasType annotation => annotation -> Lower ()
lowerDefaultReturn annotation = case getType annotation of
  FunctionType _ VoidType -> emit (Return Nothing)
  FunctionType _ AggregateType {} -> emit (Return Nothing)
  FunctionType _ returnType -> do
    value <- case CC.zeroConstant returnType of
      Just constant -> pure (Constant constant)
      Nothing | PointerType {} <- returnType ->
        convertValue returnType (Constant (CC.integerConstant IntRank Signed 0))
      Nothing -> error "TACKY invariant violated: function return type has no zero value"
    emit (Return (Just value))
  _ -> error "TACKY invariant violated: function declaration has a non-function type"

convertSymbols :: Map.Map Text Identifier -> Semantic.SymbolTable -> SymbolTable
convertSymbols stringLabels = Map.fromList . map convert . Map.toList
  where
    convert :: (Identifier, Semantic.Symbol) -> (ValueName, Symbol)
    convert (name, Semantic.Symbol typ attributes) =
      (NamedValue name, Symbol typ (case attributes of
        Semantic.FunctionAttrs defined global -> FunctionAttributes defined global
        Semantic.StaticAttrs initial global -> StaticAttributes (convertInitial initial) global
        Semantic.LocalAttrs -> LocalAttributes))

    convertInitial :: Semantic.InitialValue -> InitialValue
    convertInitial (Semantic.Initial value)       = Initial value
    convertInitial (Semantic.InitialPointer name) = InitialPointer name
    convertInitial (Semantic.InitialArray values) = InitialArray (map convertInitial values)
    convertInitial (Semantic.InitialZero bytes) = InitialZero bytes
    convertInitial (Semantic.InitialString value) = case Map.lookup value stringLabels of
      Just name -> InitialPointer name
      Nothing   -> error "static string missing from pool"
    convertInitial Semantic.Tentative             = Tentative
    convertInitial Semantic.NoInitializer         = NoInitializer

lowerStaticVariables :: TypeTable -> SymbolTable -> [TopLevel]
lowerStaticVariables types = mapMaybe lower . Map.toList
  where
    lower :: (ValueName, Symbol) -> Maybe TopLevel
    lower (NamedValue name, Symbol typ (StaticAttributes staticInitial global)) = case staticInitial of
      Initial value
        | PointerType {} <- typ -> case value of
            CC.IntegerConstant integer
              | CC.constantInteger integer == 0 ->
                  Just $ StaticVariable name global (PointerInitializer Nothing)
            _ -> error "TACKY invariant violated: invalid pointer initializer"
        | otherwise ->
            Just $ StaticVariable name global (ConstantInitializer value)
      InitialPointer target ->
        Just $ StaticVariable name global (PointerInitializer (Just target))
      InitialArray values ->
        Just $ StaticVariable name global (ArrayInitializer (map toInitializer values))
      InitialZero bytes -> Just (StaticVariable name global (ZeroInitializer bytes))
      Tentative     ->
        Just . StaticVariable name global $ case typ of
          (IntegerType rank signedness) -> ConstantInitializer (CC.integerConstant rank signedness 0)
          CharacterType kind -> case CC.zeroConstant (CharacterType kind) of Just value -> ConstantInitializer value; Nothing -> error "unreachable"
          (FloatingType rank)           -> ConstantInitializer (CC.floatingConstant rank 0.0)
          PointerType {}                -> PointerInitializer Nothing
          ArrayType element count       -> ArrayInitializer (replicate (fromInteger count) (zero element))
          (FunctionType _ _)            -> error "FunctionType can't be a static initializer"
          VoidType                      -> error "void cannot be a static initializer"
          AggregateType {}              -> ZeroInitializer (pointeeSize types typ)
      NoInitializer ->
        Nothing
    lower _ = Nothing
    toInitializer (Initial value) = ConstantInitializer value
    toInitializer (InitialPointer target) = PointerInitializer (Just target)
    toInitializer (InitialArray values) = ArrayInitializer (map toInitializer values)
    toInitializer (InitialZero bytes) = ZeroInitializer bytes
    toInitializer Tentative = error "TACKY invariant violated: nested tentative initializer"
    toInitializer NoInitializer = error "TACKY invariant violated: nested absent initializer"
    zero element = case element of
      IntegerType rank signedness -> ConstantInitializer (CC.integerConstant rank signedness 0)
      CharacterType kind -> case CC.zeroConstant (CharacterType kind) of Just value -> ConstantInitializer value; Nothing -> error "unreachable"
      FloatingType rank -> ConstantInitializer (CC.floatingConstant rank 0)
      PointerType {} -> PointerInitializer Nothing
      ArrayType child count -> ArrayInitializer (replicate (fromInteger count) (zero child))
      FunctionType {} -> error "function cannot be an array element"
      VoidType -> error "void cannot be an array element"
      aggregate@AggregateType {} -> ZeroInitializer (pointeeSize types aggregate)

emit :: Instruction -> Lower ()
emit instruction = modify' (\state -> state {instructions = instructions state ++ [instruction]})

emitMany :: [Instruction] -> Lower ()
emitMany values = modify' (\state -> state {instructions = instructions state ++ values})

newTemporary :: CType -> Lower Value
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

newLabelWith :: Text -> Lower LabelName
newLabelWith caption = do
  function <- gets currentFunction
  unique <- gets nextLabel
  modify' (\state -> state {nextLabel = unique + 1})
  pure (LabelName (identifierText function <> ".." <> caption <> ".." <> T.pack (show unique)))

appendLabel :: LabelName -> Text -> LabelName
appendLabel (LabelName label) suffix = LabelName (label <> suffix)

lowerBlock :: LowerablePhase p => C.Block p -> Lower ()
lowerBlock (C.Block items) = mapM_ lowerBlockItem items

lowerBlockItem :: LowerablePhase p => C.BlockItem p -> Lower ()
lowerBlockItem item = case item of
  C.BlockDeclaration declaration -> lowerDeclaration declaration
  C.BlockStatement statement     -> lowerStatement statement

lowerDeclaration :: LowerablePhase p => C.Declaration p -> Lower ()
lowerDeclaration declaration = case declaration of
  C.AggregateDecl _ -> pure ()
  C.FunDecl _ -> pure ()
  C.VarDecl (C.VarDeclaration _ _ Nothing _) -> pure ()
  C.VarDecl (C.VarDeclaration _ _ _ (Just C.Static)) -> pure ()
  C.VarDecl (C.VarDeclaration _ _ _ (Just C.Extern)) -> pure ()
  C.VarDecl (C.VarDeclaration _ name (Just (C.SingleInitializer initialiser)) _) -> do
    value <- lowerExpression initialiser
    emit (Copy value (Variable (NamedValue name)))
  C.VarDecl (C.VarDeclaration annotation name (Just initialiser@(C.CompoundInitializer _)) _) -> do
    base <- newTemporary (PointerType (getType annotation))
    emit (GetAddress (Variable (NamedValue name)) base)
    lowerCompoundInitializer base 0 (getType annotation) initialiser

lowerStatement :: LowerablePhase p => C.Statement p -> Lower ()
lowerStatement statement = case statement of
  C.LabeledStatement label body -> lowerCLabel label >> lowerStatement body
  C.UnlabeledStatement body     -> lowerUnlabeled body

lowerCLabel :: LowerablePhase p => C.Label p -> Lower ()
lowerCLabel label = case label of
  C.Label annotation _ -> emit (Label (resolvedLabel annotation))
  C.Case annotation _  -> emit (Label (resolvedLabel annotation))
  C.Default annotation -> emit (Label (resolvedLabel annotation))

lowerUnlabeled :: LowerablePhase p => C.UnlabeledStatement p -> Lower ()
lowerUnlabeled statement = case statement of
  C.Null _ -> pure ()
  C.Return _ expression -> traverse lowerExpression expression >>= emit . Return
  C.Expression _ expression -> lowerDiscardedExpression expression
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
    value <- maybe (pure (Constant (CC.integerConstant IntRank Signed 1))) lowerExpression condition
    emit (JumpIfZero value breakLabel)
    lowerStatement body
    emit (Label continue)
    mapM_ lowerDiscardedExpression post
    emitMany [Jump start, Label breakLabel]
  C.Break annotation -> emit (Jump (appendLabel (resolvedLabel annotation) "_break"))
  C.Continue annotation -> emit (Jump (appendLabel (resolvedLabel annotation) "_continue"))


lowerSwitch :: (LowerablePhase p, HasSwitchMetadata annotation) => annotation -> C.Exp p -> C.Statement p -> Lower ()
lowerSwitch annotation expression body = do
  let base = switchLabel annotation
      labels = switchLabels annotation
      breakLabel = appendLabel base "_break"
      defaultLabel = fromMaybe breakLabel (Map.lookup SDefault labels)
  value <- lowerExpression expression
  forM_ (Map.toList labels) $ \case
    (SDefault, _) -> pure ()
    (SCase constant, caseLabel) -> do
      temporary <- newTemporary (IntegerType IntRank Signed)
      emitMany [Binary EqualsTo value (Constant constant) temporary, JumpIfNotZero temporary caseLabel]
  emit (Jump defaultLabel)
  lowerStatement body
  emit (Label breakLabel)

lowerForInit :: LowerablePhase p => C.ForInit p -> Lower ()
lowerForInit initial = case initial of
  C.InitDecl declaration -> lowerDeclaration (C.VarDecl declaration)
  C.InitExp expression   -> mapM_ lowerDiscardedExpression expression

-- Void expressions have effects but no operand or temporary to carry a value.
lowerDiscardedExpression :: LowerablePhase p => C.Exp p -> Lower ()
lowerDiscardedExpression expression
  | expressionType expression /= VoidType = void (lowerExpression expression)
  | otherwise = case expression of
      C.Cast _ VoidType operand -> lowerDiscardedExpression operand
      C.FunctionCall _ name arguments -> do
        values <- mapM lowerExpression arguments
        emit (FunCall name values Nothing)
      C.Conditional _ condition consequent alternative -> do
        conditionValue <- lowerExpression condition
        alternativeLabel <- newLabelWith "alternative"
        end <- newLabelWith "end"
        emit (JumpIfZero conditionValue alternativeLabel)
        lowerDiscardedExpression consequent
        emitMany [Jump end, Label alternativeLabel]
        lowerDiscardedExpression alternative
        emit (Label end)
      _ -> error "TACKY invariant violated: unsupported void expression"

lowerExpression :: LowerablePhase p => C.Exp p -> Lower Value
lowerExpression expression = gets lowerTypes >>= \types -> case expression of
  C.SizeOf _ operand -> pure (sizeValue types (expressionType operand))
  C.SizeOfType _ typ -> pure (sizeValue types typ)
  C.Dot annotation _ _ -> lowerLValue expression >>= loadLValue (getType annotation)
  C.Arrow annotation _ _ -> lowerLValue expression >>= loadLValue (getType annotation)
  C.StringLiteral annotation _ -> do
    source <- lowerLValue expression
    loadLValue (getType annotation) source
  C.Constant _ value -> pure (Constant value)
  C.Cast _ targetType expr | ArrayType _ _ <- expressionType expr -> do
    source <- lowerLValue expr
    addressOfLocation targetType source
  C.Cast _ targetType expr -> lowerExpression expr >>= convertValue targetType
  C.Var _ name -> pure (Variable (NamedValue name))
  C.Unary annotation C.AddressOf operand -> case operand of
    C.Unary _ C.Dereference pointer -> lowerExpression pointer
    _ -> do
      source <- lowerLValue operand
      addressOfLocation (getType annotation) source
  C.Unary annotation C.Dereference operand -> do
    source <- lowerLValue (C.Unary annotation C.Dereference operand)
    loadLValue (getType annotation) source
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
  C.Unary annotation (C.UnaryAssignmentOperator C.PreDecrement) operand -> lowerPreAssignment (getType annotation) Subtract operand
  C.Unary annotation (C.UnaryAssignmentOperator C.PreIncrement) operand -> lowerPreAssignment (getType annotation) Add operand
  C.Unary annotation (C.UnaryAssignmentOperator C.PostDecrement) operand -> lowerPostAssignment (getType annotation) Subtract operand
  C.Unary annotation (C.UnaryAssignmentOperator C.PostIncrement) operand -> lowerPostAssignment (getType annotation) Add operand
  C.Binary _ C.And left right -> lowerAnd left right
  C.Binary _ C.Or left right -> lowerOr left right
  C.Binary annotation C.Add left right | PointerType element <- getType annotation -> do
    leftValue <- lowerExpression left
    rightValue <- lowerExpression right
    destination <- newTemporary (getType annotation)
    let (pointer, index) = case expressionType left of
          PointerType {} -> (leftValue, rightValue)
          _              -> (rightValue, leftValue)
    emit (AddPtr pointer index (pointeeSize types element) destination)
    pure destination
  C.Binary annotation C.Subtract left right
    | PointerType element <- expressionType left
    , PointerType _ <- expressionType right -> do
      leftValue <- lowerExpression left
      rightValue <- lowerExpression right
      destination <- newTemporary (getType annotation)
      emit (PtrDiff leftValue rightValue (pointeeSize types element) destination)
      pure destination
  C.Binary annotation C.Subtract left right | PointerType element <- getType annotation -> do
    pointer <- lowerExpression left
    index <- lowerExpression right
    destination <- newTemporary (getType annotation)
    emit (SubPtr pointer index (pointeeSize types element) destination)
    pure destination
  C.Binary annotation operator left right -> lowerBinary (getType annotation) (binaryOperator operator) left right
  C.Assignment _ left C.Assign right -> do
    source <- lowerExpression right
    destination <- lowerLValue left
    storeLValue destination source
    pure source
  C.Assignment annotation left operator right -> do
    destination <- lowerLValue left
    destinationValue <- loadLValue (getType annotation) destination
    source <- lowerExpression right
    let operationType = getOperationType annotation
    result <- case (getType annotation, operator) of
      (PointerType element, C.AddAssign) -> do
        temporary <- newTemporary (getType annotation)
        emit (AddPtr destinationValue source (pointeeSize types element) temporary)
        pure temporary
      (PointerType element, C.SubAssign) -> do
        temporary <- newTemporary (getType annotation)
        emit (SubPtr destinationValue source (pointeeSize types element) temporary)
        pure temporary
      _ -> do
        operationLeft <- convertValue operationType destinationValue
        temporary <- newTemporary operationType
        emit (Binary (assignmentOperator operator) operationLeft source temporary)
        convertValue (getType annotation) temporary
    storeLValue destination result
    pure result
  C.FunctionCall annotation name arguments -> do
    values <- mapM lowerExpression arguments
    result <- newTemporary (getType annotation)
    emit (FunCall name values (Just result))
    pure result
  C.Subscript annotation array index -> do
    arrayValue <- lowerExpression array
    indexValue <- lowerExpression index
    pointer <- newTemporary (PointerType (getType annotation))
    emit (AddPtr arrayValue indexValue (pointeeSize types (getType annotation)) pointer)
    loadLValue (getType annotation) (Indirect pointer)

data LoweredLValue
  = Direct Value
  | Indirect Value
  | SubObject ValueName Integer

lowerLValue :: LowerablePhase p => C.Exp p -> Lower LoweredLValue
lowerLValue expression = gets lowerTypes >>= \types -> case expression of
  C.Dot _ base member -> do
    let offset = memberOffsetFor types (expressionType base) member
    location <- case base of
      C.Var {}                  -> lowerLValue base
      C.Dot {}                  -> lowerLValue base
      C.Arrow {}                -> lowerLValue base
      C.Subscript {}            -> lowerLValue base
      C.Unary _ C.Dereference _ -> lowerLValue base
      _                         -> Direct <$> lowerExpression base
    offsetLocation location offset (expressionType expression)
  C.Arrow _ base member -> do
    pointer <- lowerExpression base
    case expressionType base of
      PointerType typ -> offsetLocation (Indirect pointer) (memberOffsetFor types typ member) (expressionType expression)
      _ -> error "typed arrow operand is not a pointer"
  C.Var _ name -> pure (Direct (Variable (NamedValue name)))
  C.StringLiteral annotation value -> do
    unique <- gets nextLabel
    function <- gets currentFunction
    let name = Identifier (identifierText function <> ".string_constant." <> T.pack (show unique))
        typ = getType annotation
    modify' $ \state -> state
      { nextLabel = unique + 1
      , stringConstants = (name, value) : stringConstants state
      , symbols = Map.insert (NamedValue name) (Symbol typ (StaticAttributes NoInitializer False)) (symbols state)
      }
    pure (Direct (Variable (NamedValue name)))
  C.Unary _ C.Dereference pointer -> Indirect <$> lowerExpression pointer
  C.Subscript annotation array index -> do
    arrayValue <- lowerExpression array
    indexValue <- lowerExpression index
    pointer <- newTemporary (PointerType (getType annotation))
    emit (AddPtr arrayValue indexValue (pointeeSize types (getType annotation)) pointer)
    pure (Indirect pointer)
  _ -> error "TACKY invariant violated: non-lvalue reached lowering"

loadLValue :: CType -> LoweredLValue -> Lower Value
loadLValue _ (Direct value) = pure value
loadLValue typ (Indirect pointer) = do
  destination <- newTemporary typ
  emit (Load pointer destination)
  pure destination
loadLValue typ (SubObject name offset) = do
  destination <- newTemporary typ
  emit (CopyFromOffset name offset destination)
  pure destination

storeLValue :: LoweredLValue -> Value -> Lower ()
storeLValue (Direct destination) source = emit (Copy source destination)
storeLValue (Indirect pointer) source   = emit (Store source pointer)
storeLValue (SubObject name offset) source = emit (CopyToOffset source name offset)

memberOffsetFor :: TypeTable -> CType -> Identifier -> Integer
memberOffsetFor types typ name = case lookupMember types typ name of
  Just member -> memberOffset member
  Nothing     -> error "typed member has no layout"

offsetLocation :: LoweredLValue -> Integer -> CType -> Lower LoweredLValue
offsetLocation (Direct (Variable name)) offset _ = pure (SubObject name offset)
offsetLocation (SubObject name previous) offset _ = pure (SubObject name (previous + offset))
offsetLocation (Indirect pointer) offset typ = do
  destination <- newTemporary (PointerType typ)
  emit (AddPtr pointer (Constant (CC.integerConstant LongRank Signed offset)) 1 destination)
  pure (Indirect destination)
offsetLocation _ _ _ = error "aggregate location is not an object"

addressOfLocation :: CType -> LoweredLValue -> Lower Value
addressOfLocation _ (Indirect pointer) = pure pointer
addressOfLocation typ (Direct value) = do
  destination <- newTemporary typ
  emit (GetAddress value destination)
  pure destination
addressOfLocation typ (SubObject name offset) = do
  base <- addressOfLocation typ (Direct (Variable name))
  destination <- newTemporary typ
  emit (AddPtr base (Constant (CC.integerConstant LongRank Signed offset)) 1 destination)
  pure destination

lowerCompoundInitializer :: LowerablePhase p => Value -> Integer -> CType -> C.Initializer p -> Lower ()
lowerCompoundInitializer base offset typ initializer = gets lowerTypes >>= \types -> case (typ, initializer) of
  (AggregateType kind _, C.CompoundInitializer initializers) -> case lookupAggregate types typ of
    Just layout -> forM_ (zip (if kind == UnionKind then take 1 (aggregateMembers layout) else aggregateMembers layout) initializers) $ \(member, value) ->
      lowerCompoundInitializer base (offset + memberOffset member) (memberType member) value
    Nothing -> error "aggregate initializer missing layout"
  (ArrayType element count, C.CompoundInitializer initializers) -> do
    forM_ (zip [0 ..] initializers) $ \(index, value) ->
      lowerCompoundInitializer base (offset + index * pointeeSize types element) element value
    forM_ [toInteger (length initializers) .. count - 1] $ \index ->
      lowerZeroInitializer base (offset + index * pointeeSize types element) element
  (_, C.SingleInitializer expression) -> do
    value <- lowerExpression expression
    storeAt base offset typ value
  _ -> error "TACKY invariant violated: invalid compound initializer"

lowerZeroInitializer :: Value -> Integer -> CType -> Lower ()
lowerZeroInitializer base offset typ = gets lowerTypes >>= \types -> case typ of
  AggregateType kind _ -> case lookupAggregate types typ of
    Just layout -> forM_ (if kind == UnionKind then take 1 (aggregateMembers layout) else aggregateMembers layout) $ \member ->
      lowerZeroInitializer base (offset + memberOffset member) (memberType member)
    Nothing -> error "aggregate zero missing layout"
  ArrayType element count -> forM_ [0 .. count - 1] $ \index ->
    lowerZeroInitializer base (offset + index * pointeeSize types element) element
  PointerType _ -> do
    value <- convertValue typ (Constant (CC.integerConstant IntRank Signed 0))
    storeAt base offset typ value
  _ -> case CC.zeroConstant typ of
    Just constant -> storeAt base offset typ (Constant constant)
    Nothing -> error "TACKY invariant violated: zero initializer has no scalar value"

storeAt :: Value -> Integer -> CType -> Value -> Lower ()
storeAt base offset typ value = do
  pointer <- newTemporary (PointerType typ)
  emit (AddPtr base (Constant (CC.integerConstant IntRank Signed 1)) offset pointer)
  emit (Store value pointer)

lowerUnary :: LowerablePhase p => CType -> UnaryOperator -> C.Exp p -> Lower Value
lowerUnary typ operator operand = do
  source <- lowerExpression operand
  destination <- newTemporary typ
  emit (Unary operator source destination)
  pure destination

lowerPreAssignment :: LowerablePhase p => CType -> BinaryOperator -> C.Exp p -> Lower Value
lowerPreAssignment typ operator operand = do
  types <- gets lowerTypes
  case typ of
    PointerType element -> do
      destination <- lowerLValue operand
      value <- loadLValue typ destination
      emit (if operator == Add then AddPtr value (Constant (CC.integerConstant IntRank Signed 1)) (pointeeSize types element) value else SubPtr value (Constant (CC.integerConstant IntRank Signed 1)) (pointeeSize types element) value)
      storeLValue destination value
      pure value
    _ -> lowerNumericPreAssignment typ operator operand

lowerNumericPreAssignment :: LowerablePhase p => CType -> BinaryOperator -> C.Exp p -> Lower Value
lowerNumericPreAssignment typ operator operand = do
  one <-
    maybe
      (error "TACKY invariant violated: incremented value has no numeric type")
      (pure . Constant)
      (CC.oneConstant typ)
  destination <- lowerLValue operand
  value <- loadLValue typ destination
  emit (Binary operator value one value)
  storeLValue destination value
  pure value

lowerPostAssignment :: LowerablePhase p => CType -> BinaryOperator -> C.Exp p -> Lower Value
lowerPostAssignment typ operator operand = do
  types <- gets lowerTypes
  case typ of
    PointerType element -> do
      destination <- lowerLValue operand
      value <- loadLValue typ destination
      temporary <- newTemporary typ
      emitMany [Copy value temporary, if operator == Add then AddPtr value (Constant (CC.integerConstant IntRank Signed 1)) (pointeeSize types element) value else SubPtr value (Constant (CC.integerConstant IntRank Signed 1)) (pointeeSize types element) value]
      storeLValue destination value
      pure temporary
    _ -> lowerNumericPostAssignment typ operator operand

lowerNumericPostAssignment :: LowerablePhase p => CType -> BinaryOperator -> C.Exp p -> Lower Value
lowerNumericPostAssignment typ operator operand = do
  one <-
    maybe
      (error "TACKY invariant violated: incremented value has no numeric type")
      (pure . Constant)
      (CC.oneConstant typ)
  destination <- lowerLValue operand
  value <- loadLValue typ destination
  temporary <- newTemporary typ
  emitMany [Copy value temporary, Binary operator value one value]
  storeLValue destination value
  pure temporary

lowerBinary :: LowerablePhase p => CType -> BinaryOperator -> C.Exp p -> C.Exp p -> Lower Value
lowerBinary typ operator left right = do
  leftValue <- lowerExpression left
  rightValue <- lowerExpression right
  destination <- newTemporary typ
  emit (Binary operator leftValue rightValue destination)
  pure destination

lowerAnd :: LowerablePhase p => C.Exp p -> C.Exp p -> Lower Value
lowerAnd left right = do
  leftValue <- lowerExpression left
  falseLabel <- newLabelWith "and_false"
  end <- newLabelWith "and_end"
  result <- newTemporary (IntegerType IntRank Signed)
  emit (JumpIfZero leftValue falseLabel)
  rightValue <- lowerExpression right
  emitMany [JumpIfZero rightValue falseLabel, Copy (Constant (CC.integerConstant IntRank Signed 1)) result, Jump end,
            Label falseLabel, Copy (Constant (CC.integerConstant IntRank Signed 0)) result, Label end]
  pure result

lowerOr :: LowerablePhase p => C.Exp p -> C.Exp p -> Lower Value
lowerOr left right = do
  leftValue <- lowerExpression left
  trueLabel <- newLabelWith "or_true"
  end <- newLabelWith "or_end"
  result <- newTemporary (IntegerType IntRank Signed)
  emit (JumpIfNotZero leftValue trueLabel)
  rightValue <- lowerExpression right
  emitMany [JumpIfNotZero rightValue trueLabel, Copy (Constant (CC.integerConstant IntRank Signed 0)) result, Jump end,
            Label trueLabel, Copy (Constant (CC.integerConstant IntRank Signed 1)) result, Label end]
  pure result

binaryOperator :: C.BinaryOperator -> BinaryOperator
binaryOperator operator = case operator of
  C.BitOr -> BitOr; C.BitXOR -> BitXOR; C.BitAnd -> BitAnd; C.EqualsTo -> EqualsTo
  C.NotEqualsTo -> NotEqualsTo; C.Less -> Less; C.LessOrEqual -> LessOrEqual
  C.Greater -> Greater; C.GreaterOrEqual -> GreaterOrEqual; C.BitShiftLeft -> BitShiftLeft
  C.BitShiftRight -> BitShiftRight; C.Add -> Add; C.Subtract -> Subtract
  C.Multiply -> Multiply; C.Divide -> Divide; C.Remainder -> Remainder
  C.And -> error "logical and is lowered separately"; C.Or -> error "logical or is lowered separately"

assignmentOperator :: C.AssignmentOperator -> BinaryOperator
assignmentOperator operator = case operator of
  C.AddAssign -> Add; C.SubAssign -> Subtract; C.MulAssign -> Multiply
  C.DivAssign -> Divide; C.RemAssign -> Remainder; C.BitAndAssign -> BitAnd
  C.BitOrAssign -> BitOr; C.BitXORAssign -> BitXOR; C.BitShiftLeftAssign -> BitShiftLeft
  C.BitShiftRightAssign -> BitShiftRight; C.Assign -> error "plain assignment is lowered separately"

pointeeSize :: TypeTable -> CType -> Integer
pointeeSize types typ = case typeSize types typ of
  Just (TypeSize bytes) -> bytes
  Nothing -> error "TACKY invariant violated: pointer to incomplete object"

sizeValue :: TypeTable -> CType -> Value
sizeValue types typ = Constant (CC.integerConstant LongRank Unsigned (pointeeSize types typ))

valueType :: Value -> Lower CType
valueType (Constant constant) =
  pure (CC.constantType constant)
valueType (Variable name) = do
  table <- gets symbols
  case Map.lookup name table of
    Just symbol -> pure (symbolType symbol)
    Nothing ->
      error "TACKY invariant violated: value missing from symbol table"

convertValue :: CType -> Value -> Lower Value
convertValue targetType src = do
  srcType <- valueType src
  if srcType == targetType
    then pure src
    else do
      dst <- newTemporary targetType
      case (srcType, targetType) of
        (CharacterType _, CharacterType _) -> emit (Copy src dst)
        (IntegerType _ _, CharacterType _) -> emit (Truncate src dst)
        (CharacterType UnsignedCharacter, IntegerType _ _) -> emit (ZeroExtend src dst)
        (CharacterType _, IntegerType _ _) -> emit (SignExtend src dst)
        (CharacterType kind, FloatingType DoubleRank) -> do
          promoted <- convertValue (IntegerType IntRank (if kind == UnsignedCharacter then Unsigned else Signed)) src
          case kind of
            UnsignedCharacter -> emit (UIntToDouble promoted dst)
            _                 -> emit (IntToDouble promoted dst)
        -- Int to Int
        (IntegerType srcRank _, IntegerType targetRank _)
          | srcRank == targetRank ->
              emit $ Copy src dst
          | srcRank > targetRank ->
              emit $ Truncate src dst
        (IntegerType _ Signed, IntegerType _ _) ->
          emit $ SignExtend src dst
        (IntegerType _ Unsigned, IntegerType _ _) ->
          emit (ZeroExtend src dst)

        -- Pointer to Pointer
        (PointerType _, PointerType _) ->
          emit (Copy src dst)

        -- Integer to Pointer
        (IntegerType IntRank Signed, PointerType _) ->
          emit (SignExtend src dst)
        (IntegerType IntRank Unsigned, PointerType _) ->
          emit (ZeroExtend src dst)
        (IntegerType LongRank _, PointerType _) ->
          emit (Copy src dst)
        (CharacterType _, PointerType _) -> do
          promoted <- convertValue (IntegerType IntRank Signed) src
          emit (SignExtend promoted dst)

        -- Pointer to Integer
        (PointerType _, IntegerType IntRank _) ->
          emit (Truncate src dst)
        (PointerType _, IntegerType LongRank _) ->
          emit (Copy src dst)
        (PointerType _, CharacterType _) ->
          emit (Truncate src dst)

        -- Floating to Floating
        (FloatingType DoubleRank, FloatingType DoubleRank) ->
          emit $ Copy src dst

        -- Floating to Int
        (FloatingType DoubleRank, IntegerType _ Signed) ->
          emit $ DoubleToInt src dst
        (FloatingType DoubleRank, IntegerType _ Unsigned) ->
          emit $ DoubleToUInt src dst

        (FloatingType DoubleRank, CharacterType _) -> do
          integer <- convertValue (IntegerType IntRank Signed) src
          emit (Truncate integer dst)

        -- Int to Floating
        (IntegerType _ Signed, FloatingType DoubleRank) ->
          emit $ IntToDouble src dst
        (IntegerType _ Unsigned, FloatingType DoubleRank) ->
          emit $ UIntToDouble src dst

        (FunctionType _ _, _) ->
          error "Unsupported TACKY conversion"
        (_, FunctionType _ _) ->
          error "Unsupported TACKY conversion"
        _ -> error "Unsupported TACKY conversion"
      pure dst

