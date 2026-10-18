{-# LANGUAGE ConstraintKinds      #-}
{-# LANGUAGE DataKinds            #-}
{-# LANGUAGE FlexibleContexts     #-}
{-# LANGUAGE FlexibleInstances    #-}
{-# LANGUAGE InstanceSigs         #-}
{-# LANGUAGE TypeFamilies         #-}
{-# LANGUAGE TypeOperators        #-}
{-# LANGUAGE UndecidableInstances #-}

module SemanticAnalyzer.Phase
  ( NamesResolved,
    GotosResolved,
    ControlFlowResolved,
    SwitchResolved,
    TypeChecked,
    IdentifierResolutionPhase,
    LabelResolvingPhase,
    SwitchResolvingPhase,
    TypeCheckingPhase,
    SwitchLabel (..),
    TypedExpressions,
    LowerablePhase,
    HasResolvedLabel (..),
    HasSwitchMetadata (..),
  )
where

import           Data.Map              (Map)
import           Language.C.Annotation (Annotated, HasOperationType, HasType,
                                        Typed, TypedAssignment)
import qualified Language.C.Annotation as Annotation
import           Language.C.Constant   (Constant)
import           Language.C.Name       (LabelName)
import           Language.C.Syntax     (Exp, ExtensionPoint (..), X,
                                        XAssignment, XBinary, XBreak, XCase,
                                        XCaseV, XCast, XConditional, XConstant,
                                        XContinue, XDefault, XDoWhile, XFor,
                                        XFunDecl, XFunctionCall, XGoto, XLabel,
                                        XStringLiteral, XSubscript, XSwitch,
                                        XUnary, XVar, XVarDecl, XWhile)
import           Parser.Phase          (ParserX)

data NamesResolved
data GotosResolved
data ControlFlowResolved
data SwitchResolved
data TypeChecked

type IdentifierResolutionPhase = NamesResolved
type LabelResolvingPhase = ControlFlowResolved
type SwitchResolvingPhase = SwitchResolved
type TypeCheckingPhase = TypeChecked

type instance X NamesResolved point = ParserX point

type instance X GotosResolved point = GotosResolvedX point
type family GotosResolvedX point where
  GotosResolvedX 'AtGoto = Annotated (ParserX 'AtGoto) LabelName
  GotosResolvedX 'AtLabel = Annotated (ParserX 'AtLabel) LabelName
  GotosResolvedX 'AtCaseValue = Exp GotosResolved
  GotosResolvedX point = ParserX point

type instance X ControlFlowResolved point = ControlFlowResolvedX point
type family ControlFlowResolvedX point where
  ControlFlowResolvedX 'AtSwitch = Annotated (ParserX 'AtSwitch) LabelName
  ControlFlowResolvedX 'AtWhile = Annotated (ParserX 'AtWhile) LabelName
  ControlFlowResolvedX 'AtDoWhile = Annotated (ParserX 'AtDoWhile) LabelName
  ControlFlowResolvedX 'AtFor = Annotated (ParserX 'AtFor) LabelName
  ControlFlowResolvedX 'AtContinue = Annotated (ParserX 'AtContinue) LabelName
  ControlFlowResolvedX 'AtBreak = Annotated (ParserX 'AtBreak) LabelName
  ControlFlowResolvedX 'AtDefault = Annotated (ParserX 'AtDefault) LabelName
  ControlFlowResolvedX 'AtCase = Annotated (ParserX 'AtCase) LabelName
  ControlFlowResolvedX 'AtCaseValue = Exp ControlFlowResolved
  ControlFlowResolvedX point = GotosResolvedX point

data SwitchLabel = SCase Constant | SDefault
  deriving (Show, Eq, Ord)

type instance X SwitchResolved point = SwitchResolvedX point
type family SwitchResolvedX point where
  SwitchResolvedX 'AtSwitch = Annotated (TypeCheckedX 'AtSwitch) (Map SwitchLabel LabelName)
  SwitchResolvedX 'AtCaseValue = Constant
  SwitchResolvedX point = TypeCheckedX point

type instance X TypeChecked point = TypeCheckedX point
type family TypeCheckedX point where
  TypeCheckedX 'AtExpression = Typed (ControlFlowResolvedX 'AtExpression)
  TypeCheckedX 'AtCast = Typed (ControlFlowResolvedX 'AtCast)
  TypeCheckedX 'AtConstant = Typed (ControlFlowResolvedX 'AtConstant)
  TypeCheckedX 'AtVar = Typed (ControlFlowResolvedX 'AtVar)
  TypeCheckedX 'AtUnary = Typed (ControlFlowResolvedX 'AtUnary)
  TypeCheckedX 'AtBinary = Typed (ControlFlowResolvedX 'AtBinary)
  TypeCheckedX 'AtAssignment = TypedAssignment (ControlFlowResolvedX 'AtAssignment)
  TypeCheckedX 'AtConditional = Typed (ControlFlowResolvedX 'AtConditional)
  TypeCheckedX 'AtFunctionCall = Typed (ControlFlowResolvedX 'AtFunctionCall)
  TypeCheckedX 'AtSubscript = Typed (ControlFlowResolvedX 'AtSubscript)
  TypeCheckedX 'AtStringLiteral = Typed (ControlFlowResolvedX 'AtStringLiteral)
  TypeCheckedX 'AtFunDecl = Typed (ControlFlowResolvedX 'AtFunDecl)
  TypeCheckedX 'AtVarDecl = Typed (ControlFlowResolvedX 'AtVarDecl)
  TypeCheckedX 'AtCaseValue = Constant
  TypeCheckedX point = ControlFlowResolvedX point

type TypedExpressions p =
  ( HasType (XConstant p), HasType (XCast p), HasType (XVar p), HasType (XUnary p),
    HasType (XBinary p), HasType (XAssignment p), HasType (XConditional p),
    HasType (XFunctionCall p), HasType (XSubscript p), HasType (XStringLiteral p)
  )

type LowerablePhase p =
  ( TypedExpressions p, HasType (XFunDecl p), HasType (XVarDecl p),
    HasOperationType (XAssignment p),
    HasResolvedLabel (XGoto p), HasResolvedLabel (XLabel p),
    HasResolvedLabel (XWhile p), HasResolvedLabel (XDoWhile p),
    HasResolvedLabel (XFor p), HasResolvedLabel (XContinue p),
    HasResolvedLabel (XBreak p), HasResolvedLabel (XCase p),
    HasResolvedLabel (XDefault p), HasSwitchMetadata (XSwitch p),
    XCaseV p ~ Constant
  )

class HasResolvedLabel annotation where
  resolvedLabel :: annotation -> LabelName

instance HasResolvedLabel (Annotated annotation LabelName) where
  resolvedLabel :: Annotated annotation LabelName -> LabelName
  resolvedLabel = Annotation.annotatedValue

class HasSwitchMetadata annotation where
  switchLabel :: annotation -> LabelName
  switchLabels :: annotation -> Map SwitchLabel LabelName

instance HasResolvedLabel annotation => HasSwitchMetadata (Annotated annotation (Map SwitchLabel LabelName)) where
  switchLabel :: HasResolvedLabel annotation => Annotated annotation (Map SwitchLabel LabelName) -> LabelName
  switchLabel = resolvedLabel . Annotation.annotatedPrevious

  switchLabels :: HasResolvedLabel annotation => Annotated annotation (Map SwitchLabel LabelName) -> Map SwitchLabel LabelName
  switchLabels = Annotation.annotatedValue
