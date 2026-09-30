module Assembly.Generator
  ( AssemblyGenerator,
    AssemblyGeneratorState (..),
    getBackendSymbol,
    runAssemblyGenerator,
  )
where

import           Assembly.Error             (AssemblyError,
                                             AssemblyErrorKind (MissingBackendSymbol),
                                             assemblyError)
import           Assembly.Symbol            (Symbol, SymbolTable)
import           Control.Monad.Except       (ExceptT, runExceptT, throwError)
import           Control.Monad.State.Strict (State, evalState, gets)
import           Data.Map                   (Map)
import qualified Data.Map                   as M
import           Language.C.Constant        (CFloatingConstant)
import           Language.C.Name            (Identifier)
import           Tacky.Symbol               (ValueName)

data AssemblyGeneratorState = AssemblyGeneratorState
  { backendSymbols  :: SymbolTable
  , staticConstants :: Map CFloatingConstant Identifier
  , nextConstantId  :: Int
  }

type AssemblyGenerator = ExceptT AssemblyError (State AssemblyGeneratorState)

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
