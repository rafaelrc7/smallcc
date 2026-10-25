module AssemblyGenerator where

import           Assembly.Allocate  (allocate)
import           Assembly.Error     (AssemblyError)
import           Assembly.Fixup     (fixup)
import           Assembly.Generate  (generate)
import           Assembly.Generator (runAssemblyGenerator)
import           Assembly.IR        (Program)
import           Assembly.Symbol    (fromTackySymbolTable)
import qualified Tacky.IR           as T

translate :: T.TackyResult -> Either AssemblyError Program
translate result =
  runAssemblyGenerator backendSymbols $ do
    generated <- generate (T.tackyProgram result)
    allocated <- allocate generated
    pure (fixup allocated)
  where
    backendSymbols = fromTackySymbolTable (T.tackyTypes result) (T.tackySymbols result)
