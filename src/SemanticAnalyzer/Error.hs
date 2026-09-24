{-# LANGUAGE FlexibleInstances    #-}
{-# LANGUAGE InstanceSigs         #-}
{-# LANGUAGE OverloadedStrings    #-}
{-# LANGUAGE TypeSynonymInstances #-}

module SemanticAnalyzer.Error
  ( SemanticError,
    SemanticErrorKind (..),
    semanticError,
  )
where

import           Data.Text         (Text)
import           Error             (Error (..))
import           Language.C.Name   (Identifier, identifierText)
import           Language.C.Source (Diagnostic (..), SourceSpan,
                                    HasSourceSpan (getSourceSpan))
import           Pretty            (PrettyPrinter (..))

data SemanticErrorKind
  = DuplicateDeclaration Identifier
  | UndefinedIdentifierUse Identifier
  | InvalidLHS
  | NotConstantExpression
  | InvalidConstantOperation
  | DuplicateLabelDeclaration Identifier
  | UndefinedLabelUse Identifier
  | StatementOutsideLoop
  | StatementOutsideSwitch
  | StatementOutsideSwitchOrLoop
  | DuplicateCaseValue
  | DuplicateDefaultValue
  | NestedFunctionDefinition
  | IncompatibleTypes
  | FunctionDefinedMoreThanOnce
  | FunctionUsedAsVariable
  | VariableUsedAsFunction
  | MissingSymbol Identifier
  deriving (Show, Eq)

type SemanticError = Diagnostic SemanticErrorKind

semanticError :: HasSourceSpan annotation => annotation -> SemanticErrorKind -> SemanticError
semanticError annotation = Diagnostic (Just (getSourceSpan annotation))

instance PrettyPrinter SemanticError where
  pretty :: SemanticError -> Text
  pretty (Diagnostic _ kind) = prettyKind kind

prettyKind :: SemanticErrorKind -> Text
prettyKind (DuplicateDeclaration name) = named "Duplicate declaration" name
prettyKind (UndefinedIdentifierUse name) = named "Undefined identifier" name
prettyKind InvalidLHS = "Expression is not assignable"
prettyKind NotConstantExpression = "Expression is not a constant expression"
prettyKind InvalidConstantOperation = "Invalid operation in constant expression"
prettyKind (DuplicateLabelDeclaration name) = named "Duplicate label" name
prettyKind (UndefinedLabelUse name) = named "Undefined label" name
prettyKind StatementOutsideLoop = "continue statement is outside a loop"
prettyKind StatementOutsideSwitch = "case or default statement is outside a switch"
prettyKind StatementOutsideSwitchOrLoop = "break statement is outside a loop or switch"
prettyKind DuplicateCaseValue = "Duplicate case value"
prettyKind DuplicateDefaultValue = "Duplicate default label"
prettyKind NestedFunctionDefinition = "Nested function definition"
prettyKind IncompatibleTypes = "Incompatible types"
prettyKind FunctionDefinedMoreThanOnce = "Function is defined more than once"
prettyKind FunctionUsedAsVariable = "Function used as a variable"
prettyKind VariableUsedAsFunction = "Variable used as a function"
prettyKind (MissingSymbol name) = named "Internal error: missing symbol" name

named :: Text -> Identifier -> Text
named prefix name = prefix <> " '" <> identifierText name <> "'"

instance Error SemanticError where
  errorSpan :: SemanticError -> Maybe SourceSpan
  errorSpan = diagnosticSpan
