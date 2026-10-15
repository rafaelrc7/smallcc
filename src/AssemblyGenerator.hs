module AssemblyGenerator where

import           Assembly.Allocate  (allocate)
import           Assembly.Error     (AssemblyError)
import           Assembly.Fixup     (fixup)
import           Assembly.Generate  (generate)
import           Assembly.Generator (runAssemblyGenerator)
import           Assembly.IR        (Program)
import           Assembly.Symbol    (fromTackySymbolTable)
import qualified Tacky.IR           as T
import qualified Tacky.Symbol       as T

translate :: T.SymbolTable -> T.Program -> Either AssemblyError Program
translate frontendSymbols tackyProgram =
  runAssemblyGenerator backendSymbols $ do
    generated <- generate tackyProgram
    allocated <- allocate generated
    pure (fixup allocated)
  where
    backendSymbols = fromTackySymbolTable frontendSymbols
