module Main where

import           AssemblyEmitter
import           AssemblyGenerator
import           Control.Monad       (unless, when)
import           Data.Functor        ((<&>))
import qualified Data.Text           as T
import qualified Data.Text.IO        as TIO
import           Error
import           Lexer
import           Options.Applicative ((<|>))
import           Parser
import           Pretty
import           SemanticAnalyzer
import qualified Settings            as S
import           Settings            (Settings)
import           System.Directory    (doesFileExist, findExecutable, removeFile)
import           System.Environment  (lookupEnv)
import           System.Exit         (ExitCode (..), die, exitFailure,
                                      exitSuccess)
import           System.FilePath     (dropExtension, replaceExtension,
                                      takeExtension)
import           System.Process      (proc, readCreateProcessWithExitCode)
import           Tacky

main :: IO ()
main = do
  settings <- S.parseCLIArgs

  let sourceFile = S.inputFile settings
  let targetStage = S.mode settings
  let keepIntermediateFiles = S.keepIntermediateFiles settings

  let cleanup file = unless keepIntermediateFiles $ removeFile file

  doesFileExist sourceFile >>= flip unless (die ("Input file '" ++ sourceFile ++ "' does not exist"))
  unless (takeExtension sourceFile == ".c") $ die ("Input file '" ++ sourceFile ++ "' is not a C source file")

  gccPath <- findCompiler settings
  let runGCC = run gccPath

  -- Preprocessor
  let preProcessedFile = replaceExtension sourceFile ".i"
  runGCC ["-E", sourceFile, "-o", preProcessedFile]
  when (targetStage == S.PreProcessorMode) exitSuccess

  -- C Compiler
  -- Lexer
  lexerResult <- fromFile preProcessedFile <&> scanUntilEOF (T.pack preProcessedFile)
  cleanup preProcessedFile
  tokens <- case lexerResult of
    Left err -> do
      putError err
      exitFailure
    Right tokens -> do
      when (targetStage == S.CompilerMode S.LexerMode) $
        do
          print tokens
          exitSuccess
      return tokens

  -- Parser
  ast <- case parseProgram tokens of
    Left err -> do
      putError err
      exitFailure
    Right ast -> do
      when (targetStage == S.CompilerMode S.ParserMode) $
        do
          TIO.putStrLn $ pretty ast
          exitSuccess
      return ast

  -- Semantic Analyzer
  semanticAnalyserResult <- case semanticAnalyze ast of
    Left err -> do
      putError err
      exitFailure
    Right semanticAnalyserResult -> do
      when (targetStage == S.CompilerMode S.SemanticAnalyzerMode) $
        do
          TIO.putStrLn . pretty $ semanticProgram semanticAnalyserResult
          exitSuccess
      return semanticAnalyserResult

  let symbols = semanticSymbols semanticAnalyserResult
  let ast' = semanticProgram semanticAnalyserResult

  -- Tacky generator
  let tackyResult = translateTacky symbols ast'
  let tackyAst = tackyProgram tackyResult
  let symbols' = tackySymbols tackyResult
  when (targetStage == S.CompilerMode S.TackyMode) $
    do
      print tackyAst
      exitSuccess

  -- Code Generator
  assemblyAst <- case translate symbols' tackyAst of
    Left err -> do
      putError err
      exitFailure
    Right assemblyAst -> pure assemblyAst
  when (targetStage == S.CompilerMode S.CodeGeneratorMode) $
    do
      print assemblyAst
      exitSuccess

  -- Code Emitter
  let assemblyFile = replaceExtension sourceFile ".s"
  TIO.writeFile assemblyFile $ emitAssembly assemblyAst
  when (targetStage == S.CompilerMode S.CodeEmitterMode) exitSuccess

  -- Assembler
  let objectFile = replaceExtension sourceFile ".o"
  runGCC ["-c", assemblyFile, "-o", objectFile]
  cleanup assemblyFile
  when (targetStage == S.AssemblerMode) exitSuccess

  -- Linking
  let libFlags = map ("-l" <>) $ S.libs settings
  let executableFile = dropExtension sourceFile
  runGCC $ [objectFile, "-o", executableFile] ++ libFlags
  cleanup objectFile

findCompiler :: Settings -> IO FilePath
findCompiler (S.Settings {S.ccPath = Just path}) =
  pure path
findCompiler _ = do
  envCompiler <- lookupEnv "CC"
  ccPath <- findExecutable "cc"
  gccPath <- findExecutable "gcc"
  clangPath <- findExecutable "clang"
  case ccPath <|> envCompiler <|> gccPath <|> clangPath of
    Just path -> pure path
    Nothing   -> die "Could not find a C compiler. Use --cc COMPILER, set CC, or add gcc/clang to PATH."

run :: String -> [String] -> IO ()
run cmd flags = do
  (exitCode, _, stderr) <- readCreateProcessWithExitCode (proc cmd flags) ""
  unless (exitCode == ExitSuccess) $ die stderr
