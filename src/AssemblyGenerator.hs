module AssemblyGenerator where

import           Assembly.Allocate (allocate)
import           Assembly.Fixup    (fixup)
import           Assembly.Generate (generate)
import           Assembly.IR       (Program)
import           Assembly.Symbol   (fromTackySymbolTable)
import qualified Tacky.IR          as T
import qualified Tacky.Symbol      as T

translate :: T.SymbolTable -> T.Program -> Program
translate frontendSymbols = fixup . allocate backendSymbols . generate backendSymbols
  where
    backendSymbols = fromTackySymbolTable frontendSymbols
