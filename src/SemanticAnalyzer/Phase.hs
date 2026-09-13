{-# LANGUAGE DataKinds            #-}
{-# LANGUAGE TypeFamilies         #-}
{-# LANGUAGE UndecidableInstances #-}

module SemanticAnalyzer.Phase (
  IdentifierResolutionPhase,
  LabelResolvingPhase,
  SwitchResolvingPhase,
  TypeCheckingPhase,
  SwitchLabel (..),
  Typ (..),
)
where

import           Data.Map     (Map)
import           Parser.AST   (Constant, Exp, ExtensionPoint (..), Identifier,
                               X)
import           Parser.Phase (ParserX)

data IdentifierResolutionPhase

data LabelResolvingPhase

data SwitchResolvingPhase

data TypeCheckingPhase

type instance X IdentifierResolutionPhase point = IdentifierResolutionX point

type family IdentifierResolutionX point where
  IdentifierResolutionX 'AtCaseValue = Exp IdentifierResolutionPhase
  IdentifierResolutionX point = ParserX point

type instance X LabelResolvingPhase point = LabelResolvingX point

type family LabelResolvingX point where
  LabelResolvingX 'AtSwitch = Identifier
  LabelResolvingX 'AtWhile = Identifier
  LabelResolvingX 'AtDoWhile = Identifier
  LabelResolvingX 'AtFor = Identifier
  LabelResolvingX 'AtContinue = Identifier
  LabelResolvingX 'AtBreak = Identifier
  LabelResolvingX 'AtDefault = Identifier
  LabelResolvingX 'AtCase = Identifier
  LabelResolvingX 'AtCaseValue = Exp LabelResolvingPhase
  LabelResolvingX point = IdentifierResolutionX point

data SwitchLabel
  = SCase Constant
  | SDefault
  deriving (Show, Eq, Ord)

type instance X SwitchResolvingPhase point = SwitchResolvingX point

type family SwitchResolvingX point where
  SwitchResolvingX 'AtSwitch = (Identifier, Map SwitchLabel Identifier)
  SwitchResolvingX 'AtCaseValue = Constant
  SwitchResolvingX point = LabelResolvingX point

data Typ
  = Int
  | Fun [Typ] Typ
  deriving (Show, Eq, Ord)

type instance X TypeCheckingPhase point = TypeCheckingX point

type family TypeCheckingX point where
  TypeCheckingX 'AtExpression = Typ
  TypeCheckingX 'AtConstant = Typ
  TypeCheckingX 'AtVar = Typ
  TypeCheckingX 'AtUnary = Typ
  TypeCheckingX 'AtBinary = Typ
  TypeCheckingX 'AtAssignment = Typ
  TypeCheckingX 'AtConditional = Typ
  TypeCheckingX 'AtFunctionCall = Typ
  TypeCheckingX 'AtFunDecl = Typ
  TypeCheckingX 'AtVarDecl = Typ
  TypeCheckingX point = SwitchResolvingX point
