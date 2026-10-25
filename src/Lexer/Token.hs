{-# LANGUAGE InstanceSigs      #-}
{-# LANGUAGE NamedFieldPuns    #-}
{-# LANGUAGE OverloadedStrings #-}

module Lexer.Token where

import           Data.Text         (Text)
import qualified Data.Text         as T
import qualified Language.C.Name   as Name
import           Language.C.Source (HasSourceSpan (..), SourcePosition,
                                    SourceSpan (..), advancePosition)
import qualified Language.C.Type   as C
import           Pretty            (PrettyPrinter (..))

type Lexeme = Text

data Token = Token TokenType Lexeme SourcePosition
  deriving (Show, Eq)

instance Ord Token where
  compare :: Token -> Token -> Ordering
  compare (Token _ _ loc1) (Token _ _ loc2) = compare loc1 loc2

instance HasSourceSpan Token where
  getSourceSpan :: Token -> SourceSpan
  getSourceSpan = tokenSpan

data TokenType
  = Keyword Keyword
  | Identifier Name.Identifier
  | IntegerConstant Integer IntegerConstantSuffix
  | FloatingPointConstant Double
  | String Text
  | CharacterConstant Char
  | OpenParens
  | CloseParens
  | OpenBrace
  | CloseBrace
  | OpenBracket
  | CloseBracket
  | Semicolon
  | Complement
  | Decrement
  | Increment
  | Minus
  | Plus
  | Asterisk
  | ForwardSlash
  | Percent
  | And
  | BitAnd
  | Or
  | BitOr
  | BitXOR
  | Less
  | LessOrEqual
  | BitShiftLeft
  | Greater
  | GreaterOrEqual
  | BitShiftRight
  | Not
  | NotEqualsTo
  | EqualsTo
  | Equals
  | IncAssign
  | DecAssign
  | MulAssign
  | DivAssign
  | ModAssign
  | BitAndAssign
  | BitOrAssign
  | BitXORAssign
  | BitShiftLeftAssign
  | BitShiftRightAssign
  | QuestionMark
  | Colon
  | Comma
  | Dot
  | Arrow
  deriving (Show, Eq)

data IntegerConstantSuffix = IntegerConstantSuffix
  { integerConstantSignedness :: Maybe C.Signedness
  , integerConstantRank       :: Maybe C.IntegerRank
  }
  deriving (Show, Eq)

data Keyword
  = Int
  | Long
  | Signed
  | Unsigned
  | Double
  | Char
  | Void
  | SizeOf
  | Struct
  | Union
  | Return
  | If
  | Else
  | Goto
  | Do
  | While
  | For
  | Break
  | Continue
  | Switch
  | Case
  | Default
  | Static
  | Extern
  deriving (Show, Eq)

tokenType :: Token -> TokenType
tokenType (Token t _ _) = t

tokenSpan :: Token -> SourceSpan
tokenSpan (Token _ lexeme start) = SourceSpan start (advancePosition lexeme start)

scanKeyword :: Text -> Maybe Keyword
scanKeyword "int"      = Just Int
scanKeyword "long"     = Just Long
scanKeyword "signed"   = Just Signed
scanKeyword "unsigned" = Just Unsigned
scanKeyword "double"   = Just Double
scanKeyword "char"     = Just Char
scanKeyword "void"     = Just Void
scanKeyword "sizeof"   = Just SizeOf
scanKeyword "struct"   = Just Struct
scanKeyword "union"    = Just Union
scanKeyword "return"   = Just Return
scanKeyword "if"       = Just If
scanKeyword "else"     = Just Else
scanKeyword "goto"     = Just Goto
scanKeyword "do"       = Just Do
scanKeyword "while"    = Just While
scanKeyword "for"      = Just For
scanKeyword "break"    = Just Break
scanKeyword "continue" = Just Continue
scanKeyword "switch"   = Just Switch
scanKeyword "case"     = Just Case
scanKeyword "default"  = Just Default
scanKeyword "static"   = Just Static
scanKeyword "extern"   = Just Extern
scanKeyword _          = Nothing

instance PrettyPrinter TokenType where
  pretty :: TokenType -> Text
  pretty (Keyword i)                  = pretty i
  pretty (Identifier i)               = pretty i
  pretty (IntegerConstant val suffix) = pretty val <> pretty suffix
  pretty (FloatingPointConstant val)  = pretty val
  pretty (String s)                   = "\"" <> s <> "\""
  pretty (CharacterConstant c)        = "'" <> T.singleton c <> "'"
  pretty OpenParens                   = "("
  pretty CloseParens                  = ")"
  pretty OpenBrace                    = "{"
  pretty CloseBrace                   = "}"
  pretty OpenBracket                  = "["
  pretty CloseBracket                 = "]"
  pretty Semicolon                    = ";"
  pretty Complement                   = "~"
  pretty Decrement                    = "--"
  pretty Increment                    = "++"
  pretty Minus                        = "-"
  pretty Plus                         = "+"
  pretty Asterisk                     = "*"
  pretty ForwardSlash                 = "/"
  pretty Percent                      = "%"
  pretty And                          = "&&"
  pretty BitAnd                       = "&"
  pretty Or                           = "||"
  pretty BitOr                        = "|"
  pretty BitXOR                       = "^"
  pretty Less                         = "<"
  pretty LessOrEqual                  = "<="
  pretty BitShiftLeft                 = "<<"
  pretty Greater                      = ">"
  pretty GreaterOrEqual               = ">="
  pretty BitShiftRight                = ">>"
  pretty Not                          = "!"
  pretty NotEqualsTo                  = "!="
  pretty EqualsTo                     = "=="
  pretty Equals                       = "="
  pretty IncAssign                    = "+="
  pretty DecAssign                    = "-="
  pretty MulAssign                    = "*="
  pretty DivAssign                    = "/="
  pretty ModAssign                    = "%="
  pretty BitAndAssign                 = "&="
  pretty BitOrAssign                  = "|="
  pretty BitXORAssign                 = "^="
  pretty BitShiftLeftAssign           = "<<="
  pretty BitShiftRightAssign          = ">>="
  pretty QuestionMark                 = "?"
  pretty Colon                        = ":"
  pretty Comma                        = ","
  pretty Dot                          = "."
  pretty Arrow                        = "->"

instance PrettyPrinter IntegerConstantSuffix where
  pretty :: IntegerConstantSuffix -> Text
  pretty (IntegerConstantSuffix { integerConstantSignedness, integerConstantRank }) =
      signedness <> rank
    where
      signedness = case integerConstantSignedness of
        Nothing         -> ""
        Just C.Signed   -> ""
        Just C.Unsigned -> "u"
      rank = case integerConstantRank of
        Nothing         -> ""
        Just C.IntRank  -> ""
        Just C.LongRank -> "l"

instance PrettyPrinter Keyword where
  pretty :: Keyword -> Text
  pretty Int      = "int"
  pretty Long     = "long"
  pretty Signed   = "signed"
  pretty Unsigned = "unsigned"
  pretty Double   = "double"
  pretty Char     = "char"
  pretty Void     = "void"
  pretty SizeOf   = "sizeof"
  pretty Struct   = "struct"
  pretty Union    = "union"
  pretty Return   = "return"
  pretty If       = "if"
  pretty Else     = "else"
  pretty Goto     = "goto"
  pretty Do       = "do"
  pretty While    = "while"
  pretty For      = "for"
  pretty Break    = "break"
  pretty Continue = "continue"
  pretty Switch   = "switch"
  pretty Case     = "case"
  pretty Default  = "default"
  pretty Static   = "static"
  pretty Extern   = "extern"
