module Settings
  ( CompilerMode (..),
    Mode (..),
    Settings (..),
    parseCLIArgs,
  )
where

import           Options.Applicative (Alternative (many, some, (<|>)), Parser,
                                      ParserInfo, argument, execParser, flag',
                                      fullDesc, header, help, helper, info,
                                      long, metavar, optional, progDesc, short,
                                      str, strOption, switch, value, (<**>))

data CompilerMode
  = LexerMode
  | ParserMode
  | SemanticAnalyzerMode
  | TackyMode
  | CodeGeneratorMode
  | CodeEmitterMode
  deriving (Show, Eq)

data Mode
  = PreProcessorMode
  | CompilerMode CompilerMode
  | AssemblerMode
  | LinkerMode
  deriving (Show, Eq)

data Settings = Settings
  { mode                  :: Mode,
    outputFileName        :: String,
    keepIntermediateFiles :: Bool,
    ccPath                :: Maybe FilePath,
    libs                  :: [String],
    inputFiles            :: [FilePath]
  }
  deriving (Show, Eq)

parseCLIArgs :: IO Settings
parseCLIArgs = execParser opts

opts :: ParserInfo Settings
opts =
  info
    (settingsParser <**> helper)
    ( fullDesc
        <> progDesc "Compile a C FILE"
        <> header "Small C Compiler"
    )

settingsParser :: Parser Settings
settingsParser =
  Settings
    <$> modeParser
    <*> outputFileNameParser
    <*> keepIntermediateFilesParser
    <*> ccPathParser
    <*> libParser
    <*> inputFilesParser

modeParser :: Parser Mode
modeParser =
  preProcessorMode
    <|> lexerMode
    <|> parserMode
    <|> semanticAnalyzerMode
    <|> tackyMode
    <|> codeGeneratorMode
    <|> codeEmitterMode
    <|> assemblerMode
    <|> linkerMode
    <|> pure LinkerMode

outputFileNameParser :: Parser String
outputFileNameParser =
  strOption
    ( long "output"
        <> short 'o'
        <> metavar "FILE"
        <> value "a.out"
        <> help "Name of final linked executable"
    )

keepIntermediateFilesParser :: Parser Bool
keepIntermediateFilesParser = switch (long "keep" <> short 'K' <> help "Keep intermediate files")

ccPathParser :: Parser (Maybe FilePath)
ccPathParser =
  optional $ strOption
    ( long "cc"
        <> metavar "COMPILER"
        <> help "C compiler driver to use. GCC is the recommended option, clang is also supported."
    )

libParser :: Parser [String]
libParser =
  many $ strOption
    ( short 'l'
        <> metavar "library"
        <> help "Link with library")


inputFilesParser :: Parser [FilePath]
inputFilesParser = some $ argument str (metavar "FILE")

preProcessorMode :: Parser Mode
preProcessorMode =
  flag'
    PreProcessorMode
    ( long "preprocessor"
        <> short 'E'
        <> help "Run up to the pre processor"
    )

lexerMode :: Parser Mode
lexerMode =
  flag'
    (CompilerMode LexerMode)
    ( long "lex"
        <> help "Run up to the lexer"
    )

parserMode :: Parser Mode
parserMode =
  flag'
    (CompilerMode ParserMode)
    ( long "parse"
        <> help "Run up to the parser"
    )

semanticAnalyzerMode :: Parser Mode
semanticAnalyzerMode =
  flag'
    (CompilerMode SemanticAnalyzerMode)
    ( long "validate"
        <> help "Run up to the semantic analyzer"
    )

tackyMode :: Parser Mode
tackyMode =
  flag'
    (CompilerMode TackyMode)
    ( long "tacky"
        <> help "Run up to tacky generation"
    )

codeGeneratorMode :: Parser Mode
codeGeneratorMode =
  flag'
    (CompilerMode CodeGeneratorMode)
    ( long "codegen"
        <> help "Run up to code generation"
    )

codeEmitterMode :: Parser Mode
codeEmitterMode =
  flag'
    (CompilerMode CodeEmitterMode)
    ( long "codeemit"
        <> short 'S'
        <> help "Run up to code emission"
    )

assemblerMode :: Parser Mode
assemblerMode =
  flag'
    AssemblerMode
    ( long "assembler"
        <> short 'c'
        <> help "Run up to the assembler"
    )

linkerMode :: Parser Mode
linkerMode =
  flag'
    LinkerMode
    ( long "linker"
        <> help "Run up to the linker"
    )
