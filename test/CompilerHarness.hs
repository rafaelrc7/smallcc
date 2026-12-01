module CompilerHarness
  ( compileAndRun, compileAndCapture, compileWithLibraries, compileWithDefaultOutput, compileMixed, compileStages,
    assertRejected ) where

import           Control.Monad      (unless, when)
import           Data.List          (isInfixOf)
import           Paths_smallcc      (getDataFileName)
import           System.Directory   (copyFile, createDirectory, doesFileExist,
                                     findExecutable, makeAbsolute)
import           System.Environment (lookupEnv)
import           System.Exit        (ExitCode (..))
import           System.FilePath    (dropExtension, replaceExtension,
                                     takeFileName, (</>))
import           System.IO.Temp     (withSystemTempDirectory)
import           System.Process     (CreateProcess (cwd), proc,
                                     readCreateProcessWithExitCode)
import           System.Timeout     (timeout)

compileAndRun :: FilePath -> IO ExitCode
compileAndRun = compileWithLibraries []

compileAndCapture :: FilePath -> IO (ExitCode, String, String)
compileAndCapture = compileWithLibrariesAndCapture []

compileWithLibraries :: [String] -> FilePath -> IO ExitCode
compileWithLibraries libraries fixture = do
  (status, _, _) <- compileWithLibrariesAndCapture libraries fixture
  pure status

compileWithLibrariesAndCapture :: [String] -> FilePath -> IO (ExitCode, String, String)
compileWithLibrariesAndCapture libraries fixture = withFixtures [fixture] $ \directory driver smallcc -> do
  compile directory driver smallcc ([takeFileName fixture, "-o", "program"] ++ map ("-l" ++) libraries)
  captureProgram directory "program"

compileWithDefaultOutput :: [FilePath] -> IO ExitCode
compileWithDefaultOutput fixtures = withFixtures [] $ \directory driver smallcc -> do
  let sourceDirectory = "sources"
      sources = map ((sourceDirectory </>) . takeFileName) fixtures
      executable = case sources of
        [source] -> dropExtension source
        _        -> "a.out"
  createDirectory (directory </> sourceDirectory)
  mapM_ (copyFixture (directory </> sourceDirectory)) fixtures
  compile directory driver smallcc sources
  runProgram directory executable

-- Compile the first translation unit with SmallCC and the second with the system compiler,
-- then link them using SmallCC's regular driver.
-- used to verify that smalcc's conventions are compatible with production compiler ones
compileMixed :: FilePath -> FilePath -> IO ExitCode
compileMixed smallSource systemSource =
  withFixtures [smallSource, systemSource] $ \directory driver smallcc -> do
    compile directory driver smallcc ["-c", takeFileName smallSource]
    requireSuccess "System C compilation" directory driver
      ["-std=c17", "-c", takeFileName systemSource, "-o", "system.o"]
    compile directory driver smallcc [replaceExtension (takeFileName smallSource) "o",
      "system.o", "-o", "program"]
    runProgram directory "program"

compileStages :: FilePath -> IO ExitCode
compileStages fixture = withFixtures [fixture] $ \directory driver smallcc -> do
  let source = takeFileName fixture
      preprocessed = replaceExtension source "i"
      assembly = replaceExtension source "s"
      object = replaceExtension source "o"
  compile directory driver smallcc ["-E", source]
  compile directory driver smallcc ["-S", preprocessed]
  compile directory driver smallcc ["-c", assembly]
  compile directory driver smallcc [object, "-o", "program"]
  mapM_ (requireFile directory) [preprocessed, assembly, object]
  runProgram directory "program"

assertRejected :: FilePath -> [String] -> IO ()
assertRejected fixture expected =
  withFixtures [fixture] $ \directory driver smallcc -> do
    let source = takeFileName fixture
        arguments = ["--cc", driver, source]
    (status, output, errors) <- runStage "Diagnostic check" 30 directory smallcc arguments
    unless (status == ExitFailure 1 && all (`isInfixOf` errors) expected) $
      fail $ unlines
        [ "Expected a compiler rejection containing " ++ show expected
        , "Command: " ++ show (smallcc : arguments)
        , "Exit status: " ++ show status
        , "stdout: " ++ output
        , "stderr: " ++ errors
        ]
    let stem = dropExtension source
    mapM_ (requireAbsent directory) [stem, stem ++ ".s", stem ++ ".o"]

withFixtures :: [FilePath] -> (FilePath -> FilePath -> FilePath -> IO a) -> IO a
withFixtures fixtures action = do
  smallcc <- requireExecutable "smallcc (run this suite through cabal test)" "smallcc"
  driver <- findDriver
  withSystemTempDirectory "smallcc-test-" $ \directory -> do
    absoluteDirectory <- makeAbsolute directory
    mapM_ (copyFixture absoluteDirectory) fixtures
    action absoluteDirectory driver smallcc

copyFixture :: FilePath -> FilePath -> IO ()
copyFixture directory fixture = do
  original <- getDataFileName ("test" </> "cases" </> fixture)
  copyFile original (directory </> takeFileName fixture)

compile :: FilePath -> FilePath -> FilePath -> [String] -> IO ()
compile directory driver smallcc arguments =
  requireSuccess "SmallCC" directory smallcc ("--cc" : driver : arguments)

runProgram :: FilePath -> FilePath -> IO ExitCode
runProgram directory executable = do
  (status, _, _) <- captureProgram directory executable
  pure status

captureProgram :: FilePath -> FilePath -> IO (ExitCode, String, String)
captureProgram directory executable = do
  requireFile directory executable
  runStage "Execution" 5 directory ("." </> executable) []

requireFile :: FilePath -> FilePath -> IO ()
requireFile directory file = do
  exists <- doesFileExist (directory </> file)
  unless exists $ fail ("Expected file: " ++ file)

requireAbsent :: FilePath -> FilePath -> IO ()
requireAbsent directory file = do
  exists <- doesFileExist (directory </> file)
  when exists $ fail ("Unexpected output file: " ++ file)

findDriver :: IO FilePath
findDriver = do
  configured <- lookupEnv "CC"
  case configured of
    Just executable -> requireExecutable "compiler specified by CC" executable
    Nothing -> do
      gcc <- findExecutable "gcc"
      maybe (requireExecutable "GCC or Clang" "clang") makeAbsolute gcc

requireExecutable :: String -> FilePath -> IO FilePath
requireExecutable description executable = do
  found <- findExecutable executable
  maybe (fail ("Cannot find " ++ description ++ ": " ++ show executable)) makeAbsolute found

requireSuccess :: String -> FilePath -> FilePath -> [String] -> IO ()
requireSuccess stage directory executable arguments = do
  (status, output, errors) <- runStage stage 30 directory executable arguments
  unless (status == ExitSuccess) $ fail $ unlines
    [ stage ++ " failed with " ++ show status
    , "Command: " ++ show (executable : arguments)
    , "stdout: " ++ output
    , "stderr: " ++ errors
    ]

runStage :: String -> Int -> FilePath -> FilePath -> [String] -> IO (ExitCode, String, String)
runStage stage seconds directory executable arguments = do
  let command = (proc executable arguments) { cwd = Just directory }
  result <- timeout (seconds * 1000000) (readCreateProcessWithExitCode command "")
  maybe (fail (stage ++ " timed out after " ++ show seconds ++
    " seconds\nCommand: " ++ show (executable : arguments))) pure result
