module Driver
  ( DriverSettings(..)
  , InputFile(..)
  , InputFileKind(..)
  , compile
  , compileOne
  ) where
import qualified Assembly.IR            as Assembly
import qualified AssemblyEmitter        as Assembly
import qualified AssemblyGenerator      as Assembly
import           Control.Monad          (unless, when)
import           Control.Monad.Except   (ExceptT, MonadError (throwError))
import           Control.Monad.IO.Class (liftIO)
import           Control.Monad.Reader   (MonadReader (reader), ReaderT)
import           Data.Functor           ((<&>))
import           Data.Maybe             (catMaybes)
import qualified Data.Text              as T
import qualified Data.Text.IO           as T
import           Driver.Error           (DriverError (..))
import qualified Language.C.Syntax      as C
import qualified Lexer
import qualified Lexer.Token            as Lexer
import qualified Parser
import qualified Parser.Phase           as Parser
import           Prelude                hiding (lex)
import           Pretty                 (PrettyPrinter (pretty))
import qualified SemanticAnalyzer       as Semantic
import qualified Settings               as S
import           Settings               (Mode)
import           System.Directory       (doesFileExist, removeFile)
import           System.Exit            (ExitCode (ExitSuccess))
import           System.FilePath        (replaceExtension)
import           System.Process         (proc, readCreateProcessWithExitCode)
import qualified Tacky

data InputFile
  = InputFile InputFileKind FilePath

data InputFileKind
  = CSource
  | PreprocessedCSource
  | AssemblySource
  | ObjectFile

data DriverSettings = DriverSettings
  { driverExternalCompilerSuitePath :: FilePath
  , driverTargetStage               :: Mode
  , driverKeepIntermediateFiles     :: Bool
  , driverOutputFile                :: String
  , driverLibs                      :: [String]
  , driverOptimizations             :: Tacky.OptimizationOptions
  }

type DriverMonad = ExceptT DriverError (ReaderT DriverSettings IO)

compile :: [InputFile] -> DriverMonad ()
compile inputFiles = do
  results <- traverse compileOne inputFiles

  libs <- reader driverLibs
  outputFile <- reader driverOutputFile
  target <- reader driverTargetStage

  when (target == S.LinkerMode) $ do
    let objectFiles = catMaybes results
        libraryFlags = map ("-l" <>) libs

    runExternalSuite $
      objectFiles ++ ["-o", outputFile] ++ libraryFlags

    mapM_ cleanupObject (zip inputFiles results)
  where
    -- Objects supplied by the user must survive linking.
    cleanupObject (InputFile ObjectFile _, _) =
      pure ()

    cleanupObject (_, Just objectFile) =
      cleanup objectFile

    cleanupObject (_, Nothing) =
      pure ()

-- Nothing means the requested intermediate stage completed; Just contains an
-- object file that the caller can pass to the linker.
compileOne :: InputFile -> DriverMonad (Maybe FilePath)
compileOne (InputFile kind file) = do
  exists <- liftIO $ doesFileExist file
  unless exists $ throwError (InputFileDoesNotExist file)

  target <- reader driverTargetStage
  let supported = case kind of
        CSource             -> True
        PreprocessedCSource -> True
        AssemblySource      -> target `elem`
          [S.CompilerMode S.CodeEmitterMode, S.AssemblerMode, S.LinkerMode]
        ObjectFile          -> target `elem` [S.AssemblerMode, S.LinkerMode]
  unless supported $ throwError (UnsupportedInputStage file target)

  case kind of
    CSource ->
      stage S.PreProcessorMode ignore (preprocess file) $
        fromPreprocessed True
    PreprocessedCSource
      | target == S.PreProcessorMode -> pure Nothing
      | otherwise -> fromPreprocessed False file
    AssemblySource
      | target == S.CompilerMode S.CodeEmitterMode -> pure Nothing
      | otherwise -> fromAssembly False file
    ObjectFile ->
      pure (Just file)
  where
    ignore _ = pure ()

    fromPreprocessed generated preprocessedFile =
      stage (S.CompilerMode S.LexerMode)
            print (lexInput generated preprocessedFile) $ \tokens ->
      stage (S.CompilerMode S.ParserMode)
            (T.putStrLn . pretty) (parse tokens) $ \ast ->
      stage (S.CompilerMode S.SemanticAnalyzerMode)
            (T.putStrLn . pretty . Semantic.semanticProgram)
            (semantic ast) $ \analyzed ->
      stage (S.CompilerMode S.TackyMode)
            (print . Tacky.tackyProgram) (generateTacky analyzed) $ \tacky ->
      stage (S.CompilerMode S.CodeGeneratorMode)
            print (generateAssembly tacky) $ \assembly ->
      stage (S.CompilerMode S.CodeEmitterMode)
            ignore (emitAssembly preprocessedFile assembly) $
        fromAssembly True

    lexInput generated preprocessedFile = do
      tokens <- lex preprocessedFile
      when generated $ cleanup preprocessedFile
      pure tokens

    fromAssembly generated assemblyFile = do
      objectFile <- assemble assemblyFile
      when generated $ cleanup assemblyFile
      pure (Just objectFile)

-- Run a stage, then either display its requested output or continue compiling.
stage :: Mode -> (a -> IO ()) -> DriverMonad a -> (a -> DriverMonad (Maybe FilePath)) -> DriverMonad (Maybe FilePath)
stage mode display action next = do
  value <- action
  target <- reader driverTargetStage
  if target == mode
    then do
      liftIO $ display value
      pure Nothing
    else
      next value

-- Steps

preprocess :: FilePath -> DriverMonad FilePath
preprocess file = do
  let preProcessedFile = replaceExtension file ".i"
  runExternalSuite ["-E", file, "-o", preProcessedFile]
  pure preProcessedFile

lex :: FilePath -> DriverMonad [Lexer.Token]
lex file = do
  lexerResult <- liftIO $ Lexer.fromFile file <&> Lexer.scanUntilEOF (T.pack file)
  either (throwError . LexerError) pure lexerResult

parse :: [Lexer.Token] -> DriverMonad (C.Program Parser.ParserPhase)
parse tokens = do
  either (throwError . ParserError) pure $ Parser.parseProgram tokens

semantic :: C.Program Parser.ParserPhase -> DriverMonad Semantic.SemanticResult
semantic ast = do
  either (throwError . SemanticError) pure $ Semantic.semanticAnalyze ast

generateTacky :: Semantic.SemanticResult -> DriverMonad Tacky.TackyResult
generateTacky semanticResult = do
  let types = Semantic.semanticTypes semanticResult
  let symbols = Semantic.semanticSymbols semanticResult
  let ast = Semantic.semanticProgram semanticResult
  optimizations <- reader driverOptimizations
  either (throwError . OptimizationError) pure $
    Tacky.optimizeTacky optimizations (Tacky.translateTacky types symbols ast)

generateAssembly :: Tacky.TackyResult -> DriverMonad Assembly.Program
generateAssembly tackyResult = do
  either (throwError . AssemblyError) pure $ Assembly.translate tackyResult

emitAssembly :: FilePath -> Assembly.Program -> DriverMonad FilePath
emitAssembly file ast = do
  let assemblyFile = replaceExtension file ".s"
  liftIO $ T.writeFile assemblyFile $ Assembly.emitAssembly ast
  pure assemblyFile


assemble :: FilePath -> DriverMonad FilePath
assemble file = do
  let objectFile = replaceExtension file ".o"
  runExternalSuite ["-c", file, "-o", objectFile]
  pure objectFile

-- Aux functions

cleanup :: FilePath -> DriverMonad ()
cleanup file = do
  keepIntermediateFiles <- reader driverKeepIntermediateFiles
  unless keepIntermediateFiles $ liftIO $ removeFile file


run :: String -> [String] -> DriverMonad ()
run cmd flags = do
  (exitCode, _, stderr) <- liftIO $ readCreateProcessWithExitCode (proc cmd flags) ""
  unless (exitCode == ExitSuccess) $ throwError $ ExternalError cmd stderr

runExternalSuite :: [String] -> DriverMonad ()
runExternalSuite args = do
  externalSuite <- reader driverExternalCompilerSuitePath
  run externalSuite args
