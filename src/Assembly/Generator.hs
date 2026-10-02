{-# LANGUAGE OverloadedStrings #-}

module Assembly.Generator
  ( AssemblyGenerator,
    AssemblyGeneratorState (..),
    getBackendSymbol,
    runAssemblyGenerator,
    getFloatingConstant,
  )
where

import           Assembly.Error       (AssemblyError,
                                       AssemblyErrorKind (MissingBackendSymbol),
                                       assemblyError)
import           Assembly.Symbol      (Symbol, SymbolTable)
import           Control.Monad.Except (ExceptT, runExceptT, throwError)
import           Control.Monad.State  (State, evalState, gets, modify, modify')
import           Data.Map             (Map, (!?))
import qualified Data.Map             as M
import qualified Data.Text            as T
import           Data.Word            (Word64)
import           GHC.Natural          (Natural)
import           Language.C.Constant  (CFloatingConstant (..),
                                       floatingConstantBits)
import           Language.C.Name      (Identifier (Identifier))
import           Tacky.Symbol         (ValueName)

type AssemblyGenerator = ExceptT AssemblyError (State AssemblyGeneratorState)

data AssemblyGeneratorState = AssemblyGeneratorState
  { backendSymbols              :: SymbolTable
  , floatingStaticConstants     :: FloatingStaticConstantMap
  , floatingStaticConstantCount :: Natural
  }

type FloatingStaticConstantMap = Map FloatingConstantKey (Identifier, CFloatingConstant)
type FloatingConstantKey = Word64

nextFloatingConstantLabel :: AssemblyGenerator Identifier
nextFloatingConstantLabel = do
  nextId <- gets floatingStaticConstantCount
  modify' (\s -> s {floatingStaticConstantCount = succ nextId})
  pure $ Identifier $ "C" <> T.pack (show nextId)

getFloatingConstant :: CFloatingConstant -> AssemblyGenerator Identifier
getFloatingConstant constant = do
  constants <- gets floatingStaticConstants
  let constantKey = floatingConstantBits constant
  case constants !? constantKey of
    Just constantLabel -> pure $ fst constantLabel
    Nothing         -> do
      constantLabel <- nextFloatingConstantLabel
      modify (\s ->
        s {floatingStaticConstants = M.insert constantKey (constantLabel, constant) constants})
      pure constantLabel

runAssemblyGenerator :: SymbolTable -> AssemblyGenerator a -> Either AssemblyError a
runAssemblyGenerator symbols action =
  evalState (runExceptT action) initialState
  where
    initialState = AssemblyGeneratorState symbols M.empty 0

getBackendSymbol :: ValueName -> AssemblyGenerator Symbol
getBackendSymbol name = do
  symbols <- gets backendSymbols
  case M.lookup name symbols of
    Just symbol -> pure symbol
    Nothing     -> throwError (assemblyError (MissingBackendSymbol name))
