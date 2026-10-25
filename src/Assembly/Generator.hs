{-# LANGUAGE OverloadedStrings #-}

module Assembly.Generator
  ( AssemblyGenerator,
    AssemblyGeneratorState (..),
    getBackendSymbol,
    getFloatingStaticConstants,
    newAssemblyLabel,
    runAssemblyGenerator,
    getFloatingConstant,
  )
where

import           Assembly.Error       (AssemblyError,
                                       AssemblyErrorKind (MissingBackendSymbol),
                                       assemblyError)
import           Assembly.IR          (FloatingFormat (DoubleFormat),
                                       ObjectType (FloatingObject))
import           Assembly.Symbol      (ObjEntry (ObjEntry),
                                       ObjectStorage (StaticStorage),
                                       Symbol (SObjEntry), SymbolTable,
                                       SymbolVisibility (LocalSymbol))
import           Control.Monad.Except (ExceptT, runExceptT, throwError)
import           Control.Monad.State  (State, evalState, gets, modify')
import           Data.Map             (Map, (!?))
import qualified Data.Map             as M
import qualified Data.Text            as T
import           Data.Word            (Word64)
import           Language.C.Constant  (CFloatingConstant (..),
                                       floatingConstantBits)
import           Language.C.Name      (Identifier (Identifier),
                                       LabelName (LabelName))
import           Numeric.Natural      (Natural)
import           Tacky.Symbol         (ValueName (NamedValue))

type AssemblyGenerator = ExceptT AssemblyError (State AssemblyGeneratorState)

data AssemblyGeneratorState = AssemblyGeneratorState
  { backendSymbols              :: SymbolTable
  , floatingStaticConstants     :: FloatingStaticConstantMap
  , floatingStaticConstantCount :: Natural
  , nextAssemblyLabel           :: Natural
  , currentReturnPointer        :: Maybe ValueName
  }

type FloatingStaticConstantMap = Map FloatingConstantKey (Identifier, CFloatingConstant)
type FloatingConstantKey = Word64

nextFloatingConstantLabel :: AssemblyGenerator Identifier
nextFloatingConstantLabel = do
  nextId <- gets floatingStaticConstantCount
  modify' (\s -> s {floatingStaticConstantCount = succ nextId})
  pure $ Identifier $ "floating_constant." <> T.pack (show nextId)

getFloatingConstant :: CFloatingConstant -> AssemblyGenerator Identifier
getFloatingConstant constant = do
  constants <- gets floatingStaticConstants
  let constantKey = floatingConstantBits constant
  case constants !? constantKey of
    Just constantLabel -> pure $ fst constantLabel
    Nothing         -> do
      constantLabel <- nextFloatingConstantLabel
      modify' $ \state -> state
        { floatingStaticConstants = M.insert constantKey (constantLabel, constant) constants
        , backendSymbols = M.insert
            (NamedValue constantLabel)
            (SObjEntry (StaticStorage LocalSymbol) (ObjEntry (FloatingObject DoubleFormat)))
            (backendSymbols state)
        }
      pure constantLabel

getFloatingStaticConstants :: AssemblyGenerator [(Identifier, CFloatingConstant)]
getFloatingStaticConstants = M.elems <$> gets floatingStaticConstants

newAssemblyLabel :: AssemblyGenerator LabelName
newAssemblyLabel = do
  nextId <- gets nextAssemblyLabel
  modify' $ \state -> state {nextAssemblyLabel = succ nextId}
  pure (LabelName ("double." <> T.pack (show nextId)))

runAssemblyGenerator :: SymbolTable -> AssemblyGenerator a -> Either AssemblyError a
runAssemblyGenerator symbols action =
  evalState (runExceptT action) initialState
  where
    initialState = AssemblyGeneratorState symbols M.empty 0 0 Nothing

getBackendSymbol :: ValueName -> AssemblyGenerator Symbol
getBackendSymbol name = do
  symbols <- gets backendSymbols
  case M.lookup name symbols of
    Just symbol -> pure symbol
    Nothing     -> throwError (assemblyError (MissingBackendSymbol name))
