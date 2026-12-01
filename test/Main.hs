module Main (main) where

import qualified CompilerSpec
import           Test.Tasty       (defaultMain)
import           Test.Tasty.Hspec (testSpec)

main :: IO ()
main = testSpec "Compiler" CompilerSpec.spec >>= defaultMain
