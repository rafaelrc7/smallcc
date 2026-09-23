module AssemblyEmitter where

import           Assembly.Emit         (emit)
import           Assembly.IR           (Program)
import           Data.Text             (Text)

emitAssembly :: Program -> Text
emitAssembly = emit
