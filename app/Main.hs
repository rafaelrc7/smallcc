module Main where

import           Control.Monad        (unless, when)
import           Control.Monad.Except (runExceptT)
import           Control.Monad.Reader (ReaderT (runReaderT))
import           Data.Maybe           (fromMaybe)
import           Driver               (DriverSettings (..), InputFile (..),
                                       InputFileKind (..), compile)
import           Driver.Error         (DriverError (UnknownInputFileExtension))
import           Error                (Error (putError))
import           Options.Applicative  ((<|>))
import qualified Settings             as S
import           Settings             (Settings)
import           System.Directory     (findExecutable)
import           System.Environment   (lookupEnv)
import           System.Exit          (ExitCode (..), die, exitFailure)
import           System.FilePath      (dropExtension, takeExtension)
import           System.Process       (proc, readCreateProcessWithExitCode)

classifyInputFiles :: [FilePath] -> ([InputFile], [FilePath])
classifyInputFiles = foldr addFile ([], [])
  where
    addFile f (fs, ufs) =
      case takeExtension f of
        ".c" -> (InputFile CSource f : fs, ufs)
        ".i" -> (InputFile PreprocessedCSource f : fs, ufs)
        ".s" -> (InputFile AssemblySource f : fs, ufs)
        ".o" -> (InputFile ObjectFile f : fs, ufs)
        _    -> (fs, f : ufs)

main :: IO ()
main = do
  settings <- S.parseCLIArgs

  let inputFiles = S.inputFiles settings

  let (classifiedInputFiles, unknownFiles) = classifyInputFiles inputFiles
  mapM_ (putError . UnknownInputFileExtension) unknownFiles

  when (null classifiedInputFiles) $ die "No recognized input files"

  externalSuitePath <- findExternalSuite settings

  let defaultOutputFile = case classifiedInputFiles of
        [InputFile _ file] -> dropExtension file
        _                  -> "a.out"

  let driverSettings = DriverSettings
        { driverExternalCompilerSuitePath = externalSuitePath
        , driverTargetStage = S.mode settings
        , driverKeepIntermediateFiles = S.keepIntermediateFiles settings
        , driverOutputFile = fromMaybe defaultOutputFile (S.outputFileName settings)
        , driverLibs = S.libs settings
        , driverOptimizations = S.optimizations settings
        }

  result <- runReaderT
    (runExceptT (compile classifiedInputFiles))
    driverSettings

  case result of
    Left err -> do
      putError err
      exitFailure

    Right () ->
      pure ()

findExternalSuite :: Settings -> IO FilePath
findExternalSuite (S.Settings {S.ccPath = Just path}) =
  pure path
findExternalSuite _ = do
  envCompiler <- lookupEnv "CC"
  ccPath <- findExecutable "cc"
  gccPath <- findExecutable "gcc"
  clangPath <- findExecutable "clang"
  case envCompiler <|> ccPath <|> gccPath <|> clangPath of
    Just path -> pure path
    Nothing   -> die "Could not find a C compiler. Use --cc COMPILER, set CC, or add gcc/clang to PATH."

run :: String -> [String] -> IO ()
run cmd flags = do
  (exitCode, _, stderr) <- readCreateProcessWithExitCode (proc cmd flags) ""
  unless (exitCode == ExitSuccess) $ die stderr
