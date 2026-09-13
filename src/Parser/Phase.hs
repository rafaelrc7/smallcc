{-# LANGUAGE DataKinds    #-}
{-# LANGUAGE TypeFamilies #-}

module Parser.Phase (
  ParserPhase,
  ParserX,
)
where

import           Parser.AST (Exp, ExtensionPoint (AtCaseValue), X)

data ParserPhase

type instance X ParserPhase point = ParserX point

type family ParserX point where
  ParserX 'AtCaseValue = Exp ParserPhase
  ParserX point = ()
