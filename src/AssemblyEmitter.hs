module AssemblyEmitter where

import           Assembly.Emit         (emit)
import           AssemblyGenerator.AST
import           Data.Text             (Text)

emitAssembly :: Program -> Text
emitAssembly = emit
