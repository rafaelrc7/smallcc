module AssemblyGenerator where

import           Assembly.Allocate (allocate)
import           Assembly.Fixup (fixup)
import           Assembly.Generate (generate)
import           AssemblyGenerator.AST
import qualified Tacky.IR as T

translate :: T.SymbolTable -> T.Program -> Program
translate symbols = fixup . allocate symbols . generate symbols
