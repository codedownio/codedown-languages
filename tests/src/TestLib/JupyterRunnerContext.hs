{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedLists #-}
{-# LANGUAGE RankNTypes #-}

module TestLib.JupyterRunnerContext where

import Control.Monad
import Control.Monad.Catch (MonadMask, MonadThrow)
import Control.Monad.IO.Unlift
import Control.Monad.Logger
import Control.Monad.Reader
import Control.Monad.Trans.Control (MonadBaseControl)
import qualified Data.Aeson as A
import Data.ByteString.Lazy.Char8 as BL8
import Data.Function
import qualified Data.List as L
import Data.Map (Map)
import qualified Data.Map as M
import Data.String.Interpolate
import Data.Text as T
import Data.Text.Encoding.Error (lenientDecode)
import Data.Text.IO as T
import qualified Data.Text.Lazy as TL
import qualified Data.Text.Lazy.Encoding as TLE
import qualified Data.Vector as V
import qualified Data.Yaml as Yaml
import System.Exit
import System.FilePath
import Test.Sandwich as Sandwich
import TestLib.JupyterTypes
import TestLib.Types
import TestLib.Util
import UnliftIO.Directory
import UnliftIO.IO (IOMode(..), withFile)
import UnliftIO.Process


introduceJupyterRunner :: (
  HasBaseContext context, MonadIO m, MonadMask m, MonadUnliftIO m, MonadBaseControl IO m
  ) => SpecFree (LabelValue "jupyterRunner" JupyterRunner :> context) m () -> SpecFree context m ()
introduceJupyterRunner = introduceWith [i|Jupyter runner|] jupyterRunner $ \action -> do
  rootDir <- findFirstParentMatching (\x -> doesPathExist (x </> ".git"))

  Just currentDir <- getCurrentFolder
  let runnerPath = currentDir </> "jupyter-runner"

  let cp = ((proc "nix" ["build", ".#jupyter-runner", "-o", runnerPath]) { cwd = Just rootDir })
  createProcessWithLogging cp >>= waitForProcess . fst >>= (`shouldBe` ExitSuccess)
  void $ action (JupyterRunner runnerPath [])

introduceJupyterRunnerBinds :: (
  HasJupyterRunner context, MonadIO m
  ) => ExampleT context m [FilePath] -> SpecFree (LabelValue "jupyterRunner" JupyterRunner :> context) m () -> SpecFree context m ()
introduceJupyterRunnerBinds getBinds = introduce [i|Jupyter runner binds|] jupyterRunner alloc (const $ return ())
  where
    alloc = do
      runner <- getContext jupyterRunner
      binds <- getBinds
      return $ runner { jupyterRunnerBinds = jupyterRunnerBinds runner <> binds }

introduceBootstrapNixpkgs :: (
  HasBaseContext context, MonadIO m, MonadMask m, MonadUnliftIO m, MonadBaseControl IO m
  ) => SpecFree (LabelValue "bootstrapNixpkgs" FilePath :> context) m () -> SpecFree context m ()
introduceBootstrapNixpkgs = introduceWith [i|Jupyter runner|] bootstrapNixpkgs $ \action -> do
  rootDir <- findFirstParentMatching (\x -> doesPathExist (x </> ".git"))

  out <- readCreateProcessWithLogging ((proc "nix" ["run", ".#nixpkgsPath"]) { cwd = Just (rootDir </> "tests") }) ""
  void $ action (T.unpack $ T.strip $ T.pack out)

-- | TODO: pipe through a command-line argument to control whether bwrap is used?
introduceJustBubblewrap :: (
  HasBaseContext context, MonadIO m, MonadMask m, MonadUnliftIO m, MonadBaseControl IO m
  ) => SpecFree (LabelValue "maybeBubblewrap" (Maybe FilePath) :> context) m () -> SpecFree context m ()
introduceJustBubblewrap = introduceWith [i|bwrap|] maybeBubblewrap $ \action -> do
#ifdef darwin_HOST_OS
  void $ action Nothing
#else
  liftIO (findExecutable "bwrap") >>= \case
    Nothing -> expectationFailure [i|The tests currently require bubblewrap to be present.|]
    Just path -> void $ action (Just path)
#endif

introduceNothingBubblewrap :: (
  HasBaseContext context, MonadIO m, MonadMask m, MonadUnliftIO m, MonadBaseControl IO m
  ) => SpecFree (LabelValue "maybeBubblewrap" (Maybe FilePath) :> context) m () -> SpecFree context m ()
introduceNothingBubblewrap = introduceWith [i|Nothing bubblewrap|] maybeBubblewrap $ \action ->
  void $ action Nothing

parseNixBuildJson :: V.Vector A.Value -> Maybe Text
parseNixBuildJson ((flip (V.!?) 0) -> Just (A.Object (aesonLookup "outputs" -> Just (A.Object (aesonLookup "out" -> Just (A.String t)))))) = Just t
parseNixBuildJson _ = Nothing

type HasJupyterRunnerContext context = (
  HasJupyterRunner context
  , HasMaybeBubblewrap context
  , HasNixEnvironment context
  , HasBaseContext context
  )

-- | Seconds papermill waits for a kernel to come up.
defaultStartTimeout :: Int
defaultStartTimeout = 120

type JupyterRunnerMonad m = (
  MonadBaseControl IO m
  , MonadUnliftIO m
  , MonadThrow m
  , MonadFail m
  )

testKernelStdout :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> Text -> SpecFree context m ()
testKernelStdout kernel code desired = it [i|#{kernel} -- #{summarizeCode code} -> #{summarizeCode desired}|] $
  testKernelStdout'' kernel code (`shouldBe` Just desired)

testKernelStdout' :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> Maybe Text -> SpecFree context m ()
testKernelStdout' kernel code desired = it [i|#{kernel} -- #{summarizeCode code} -> #{summarizeCode <$> desired}|] $
  testKernelStdout'' kernel code (`shouldBe` desired)

testKernelStdoutCallback :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> (Maybe Text -> ExampleT context m ()) -> SpecFree context m ()
testKernelStdoutCallback kernel code cb = it [i|#{kernel} -- #{summarizeCode code}|] $
  testKernelStdout'' kernel code cb

testKernelStdout'' :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> (Maybe Text -> ExampleT context m ()) -> ExampleT context m ()
testKernelStdout'' kernel code cb = do
  runKernelCode defaultStartTimeout kernel code $ \_notebookFile _outputNotebookFile outFile _errFile -> do
    doesFileExist outFile >>= \case
      True -> liftIO (T.readFile outFile) >>= cb . Just
      False -> cb Nothing

-- | Assert that the given code runs to completion without producing any error output.
-- Useful for code that compiles and runs but produces no stdout, e.g. a block of
-- `use` imports that only needs to type-check.
testKernelSucceeds :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> SpecFree context m ()
testKernelSucceeds = testKernelSucceeds' defaultStartTimeout

testKernelSucceeds' :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Int -> Text -> Text -> SpecFree context m ()
testKernelSucceeds' startTimeout kernel code = it [i|#{kernel} -- #{summarizeCode code} (no errors)|] $
  notebookShouldSatisfy startTimeout kernel code $ \(JupyterNotebook {..}) ->
    case [(errorOutputEname, errorOutputEvalue) | CodeCell {..} <- notebookCells, ErrorOutput {..} <- codeOutputs] of
      [] -> return ()
      ((ename, evalue) : _) -> expectationFailure [i|Kernel produced an error output: #{ename}: #{evalue}|]

-- | The counterpart of 'testKernelSucceeds'. Name, message and traceback are all searched,
-- because kernels disagree about where the compiler's words go: JJava's evalue is just the
-- rejected snippet.
testKernelErrorContaining :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> Text -> SpecFree context m ()
testKernelErrorContaining kernel code needle = it [i|#{kernel} -- #{summarizeCode code} (error containing #{summarizeCode needle})|] $
  failingNotebookShouldSatisfy defaultStartTimeout kernel code $ \(JupyterNotebook {..}) ->
    case [T.intercalate "\n" (errorOutputEname : errorOutputEvalue : errorOutputTraceback)
         | CodeCell {..} <- notebookCells, ErrorOutput {..} <- codeOutputs] of
      [] -> expectationFailure [i|Expected an error output, but the cell succeeded.|]
      errors
        | L.any (needle `T.isInfixOf`) errors -> return ()
        | otherwise -> expectationFailure [i|Expected an error containing #{needle}, but got: #{errors}|]

itHasDisplayDatas :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Map MimeType A.Value] -> SpecFree context m ()
itHasDisplayDatas kernel code desired = it [i|#{kernel} -- #{summarizeCode code} -> #{desired}|] $
  displayDatasShouldBe kernel code desired

itHasDisplayTexts :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Maybe A.Value] -> SpecFree context m ()
itHasDisplayTexts kernel code desired = it [i|#{kernel} -- #{summarizeCode code} -> #{desired}|] $
  displayTextsShouldBe kernel code desired

displayDatasShouldBe :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Map MimeType A.Value] -> ExampleT context m ()
displayDatasShouldBe kernel code desired = displayDatasShouldSatisfy kernel code (`shouldBe` desired)

displayTextsShouldBe :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Maybe A.Value] -> ExampleT context m ()
displayTextsShouldBe kernel code desired = displayDatasShouldSatisfy kernel code ((`shouldBe` desired) . fmap (M.lookup (MimeType "text/plain")))

displayDatasShouldSatisfy :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> ([Map MimeType A.Value] -> ExampleT context m ()) -> ExampleT context m ()
displayDatasShouldSatisfy kernel code cb = notebookShouldSatisfy defaultStartTimeout kernel code $ \(JupyterNotebook {..}) -> do
  let outputs = mconcat [codeOutputs | CodeCell {..} <- notebookCells]
  cb ([displayDataData | DisplayDataOutput {..} <- outputs])

-- | Each output's payload for the given MIME type, in order, skipping outputs without it.
-- Jupyter stores a multi-line payload as either a string or an array of lines; flatten both.
mimeTexts :: MimeType -> [Map MimeType A.Value] -> [Text]
mimeTexts mimeType datas = [flatten v | Just v <- fmap (M.lookup mimeType) datas]
  where
    flatten (A.String t) = t
    flatten (A.Array xs) = T.concat [t | A.String t <- V.toList xs]
    flatten _ = ""

-- * Execute result helpers

itHasExecuteDatas :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Map MimeType A.Value] -> SpecFree context m ()
itHasExecuteDatas kernel code desired = it [i|#{kernel} -- #{summarizeCode code} -> #{desired}|] $
  executeDatasShouldBe kernel code desired

itHasExecuteTexts :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Maybe A.Value] -> SpecFree context m ()
itHasExecuteTexts kernel code desired = it [i|#{kernel} -- #{summarizeCode code} -> #{desired}|] $
  executeTextsShouldBe kernel code desired

executeDatasShouldBe :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Map MimeType A.Value] -> ExampleT context m ()
executeDatasShouldBe kernel code desired = executeResultsShouldSatisfy kernel code (`shouldBe` desired)

executeTextsShouldBe :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> [Maybe A.Value] -> ExampleT context m ()
executeTextsShouldBe kernel code desired = executeResultsShouldSatisfy kernel code ((`shouldBe` desired) . fmap (M.lookup (MimeType "text/plain")))

executeResultsShouldSatisfy :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Text -> Text -> ([Map MimeType A.Value] -> ExampleT context m ()) -> ExampleT context m ()
executeResultsShouldSatisfy kernel code cb = notebookShouldSatisfy defaultStartTimeout kernel code $ \(JupyterNotebook {..}) -> do
  let outputs = mconcat [codeOutputs | CodeCell {..} <- notebookCells]
  cb ([executeResultData | ExecuteResultOutput {..} <- outputs])

summarizeCode :: Text -> Text
summarizeCode code = code
  & truncateCode
  & replaceBadCharacters
  where
    maxLen = 15

    truncateCode :: Text -> Text
    truncateCode t
      | T.length t <= maxLen = t
      | otherwise = T.take maxLen t <> "..."

    -- Colons will cause an error like this on macOS:
    -- error: failed to join paths from `$DYLD_FALLBACK_LIBRARY_PATH` together
    -- path segment contains separator `:`
    replaceBadCharacters t = t &
      T.replace ":" "_"

-- * Core notebook helper

notebookShouldSatisfy :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Int -> Text -> Text -> (JupyterNotebook -> ExampleT context m ()) -> ExampleT context m ()
notebookShouldSatisfy = notebookShouldSatisfy' ExitSuccess

-- | For code meant to fail: papermill exits non-zero but still writes the notebook.
failingNotebookShouldSatisfy :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => Int -> Text -> Text -> (JupyterNotebook -> ExampleT context m ()) -> ExampleT context m ()
failingNotebookShouldSatisfy = notebookShouldSatisfy' (ExitFailure 1)

notebookShouldSatisfy' :: (
  HasJupyterRunnerContext context, JupyterRunnerMonad m
  ) => ExitCode -> Int -> Text -> Text -> (JupyterNotebook -> ExampleT context m ()) -> ExampleT context m ()
notebookShouldSatisfy' expectedExitCode startTimeout kernel code cb = do
  runKernelCode' expectedExitCode startTimeout kernel code $ \notebookFile outputNotebookFile _outFile _errFile -> do
    liftIO (A.eitherDecodeFileStrict outputNotebookFile) >>= \case
      Left err -> expectationFailure [i|Failed to decode notebook '#{notebookFile}': #{err}|]
      Right nb -> cb nb

runKernelCode :: (
  HasJupyterRunnerContext context
  , JupyterRunnerMonad m
  , MonadReader context m
  , MonadLoggerIO m
  ) => Int -> Text -> Text -> (FilePath -> FilePath -> FilePath -> FilePath -> m b) -> m b
runKernelCode = runKernelCode' ExitSuccess

runKernelCode' :: (
  HasJupyterRunnerContext context
  , JupyterRunnerMonad m
  , MonadReader context m
  , MonadLoggerIO m
  ) => ExitCode -> Int -> Text -> Text -> (FilePath -> FilePath -> FilePath -> FilePath -> m b) -> m b
runKernelCode' expectedExitCode startTimeout kernel code cb = do
  nixEnv <- getContext nixEnvironment
  let jupyterPath = nixEnv </> "lib" </> "codedown"
  debug [i|Got jupyterPath: #{jupyterPath}|]
  envVariables <- readEnvVariables nixEnv

  -- Get the path to the Jupyter runner in the Nix store
  JupyterRunner {..} <- getContext jupyterRunner
  jr <- canonicalizePath jupyterRunnerPath
  debug [i|Got jupyterRunner: #{jr}|]

  maybeBwrap <- getContext maybeBubblewrap

  let notebook = "notebook.ipynb"
  let outFile = "out.txt"
  let errFile = "err.txt"

  Just folder <- getCurrentFolder

  let outerHomeDir = folder </> "home"
  createDirectoryIfMissing True outerHomeDir

  let outerRunDir = folder </> "run"
  createDirectoryIfMissing True outerRunDir
  let relativeToOuterRunDir = (outerRunDir </>)

  let innerRunDir = case maybeBwrap of
        Just _ -> "/papermill_run"
        Nothing -> outerRunDir
  let relativeToInnerRunDir = case maybeBwrap of
        Just _ -> (innerRunDir </>)
        Nothing -> (outerRunDir </>)

  liftIO $ BL8.writeFile (relativeToOuterRunDir notebook) (A.encode (notebookWithCode kernel code))

  let papermillArgs = [
        "notebook.ipynb", "out.ipynb"
        , "--stdout-file", relativeToInnerRunDir outFile
        , "--stderr-file", relativeToInnerRunDir errFile
        , "--start-timeout", Prelude.show startTimeout
        , "--cwd", innerRunDir
        , "--log-level", "DEBUG"
        , "-k", T.unpack kernel
        ]

  cp <- case maybeBwrap of
    Just bwrap -> do
      -- Provide some core utils on the PATH. For example, the R kernel needs this:
      -- https://github.com/codedownio/codedown-languages/issues/63
      binDirJson <- readCreateProcessWithLogging (
        proc "nix" ["build"
                   , "--impure"
                   , "--expr", [i|with import <nixpkgs> {}; pkgsStatic.busybox|]
                   , "--json"
                   , "--no-link"
                   ]) ""
      binDir <- case parseNixBuildJson <$> (A.eitherDecode (BL8.pack binDirJson)) of
        Left err -> expectationFailure [i|Failed to parse bin paths: #{err}. JSON: #{binDirJson}|]
        Right Nothing -> expectationFailure [i|Didn't find Nix output in: #{binDirJson}|]
        Right (Just output) -> pure ((T.unpack output) </> "bin")
      info [i|PATH: #{binDir </> "bin"}|]

      -- Get the full closure of the Nix environment and jupyter runner
      fullClosure <- (Prelude.filter (/= "") . T.splitOn "\n" . T.pack) <$> readCreateProcessWithLogging (
        proc "nix" (["path-info", "-r"
                    , jr
                    , nixEnv
                    , binDir
                    ])
        ) ""

      let bwrapArgs = ["--tmpfs", "/tmp"
                      , "--bind", outerRunDir, innerRunDir
                      , "--bind", outerHomeDir, "/home"
                      , "--clearenv"
                      , "--setenv", "HOME", "/home"
                      , "--setenv", "JUPYTER_PATH", jupyterPath
                      ]
                      <> mconcat [["--setenv", k, v] | (k, v) <- envVariables]
                      <> ["--chdir", innerRunDir

                      , "--ro-bind", binDir, "/bin"
                      , "--setenv", "PATH", "/bin"

                      , "--proc", "/proc"
                      , "--dev", "/dev"
                      , "--unshare-net"
                      ]
                      <> mconcat [["--ro-bind", x, x] | x <- fmap T.unpack fullClosure]
                      <> mconcat [["--bind", x, x] | x <- jupyterRunnerBinds]
                      <> ["--"]
                      <> (jr : papermillArgs)

      info [i|#{bwrap} #{T.intercalate " " $ fmap T.pack bwrapArgs}|]
      return $ proc bwrap bwrapArgs
    Nothing -> do
      info [i|#{jr} #{T.intercalate " " $ fmap T.pack papermillArgs}|]
      return $ (proc jr papermillArgs) {
        env = Just ([
            ("JUPYTER_PATH", jupyterPath)
            , ("HOME", outerHomeDir)
            ] <> envVariables)
        , cwd = Just outerRunDir
        }

  -- A file rather than a pipe: the kernel inherits papermill's stdio, and once something marks
  -- a pipe non-blocking, a write bigger than its buffer fails with EAGAIN.
  let papermillLog = folder </> "papermill.log"
  exitCode <- withFile papermillLog WriteMode $ \h -> do
    (_, _, _, p) <- createProcess (cp { std_out = UseHandle h, std_err = UseHandle h })
    waitForProcess p
  liftIO (BL8.readFile papermillLog) >>= debug . TL.toStrict . TLE.decodeUtf8With lenientDecode
  exitCode `shouldBe` expectedExitCode

  cb notebook (relativeToOuterRunDir "out.ipynb") (relativeToOuterRunDir outFile) (relativeToOuterRunDir errFile)

readEnvVariables :: (MonadIO m, MonadThrow m) => FilePath -> m [(String, String)]
readEnvVariables nixEnv = liftIO (Yaml.decodeFileEither path) >>= \case
  Left err -> expectationFailure [i|Couldn't decode #{path}: #{err}|]
  Right (variables :: Map Text Text) -> return [(T.unpack k, T.unpack v) | (k, v) <- M.toList variables]
  where
    path = nixEnv </> "lib" </> "codedown" </> "env.yaml"

notebookWithCode :: Text -> Text -> A.Value
notebookWithCode kernel code = A.object [
  ("nbformat", A.Number 4)
  , ("nbformat_minor", A.Number 2)
  , ("metadata", A.object [
        ("kernel_info", A.object [
            ("name", A.String kernel)
            , ("display_name", A.String "Unknown")
            ]
        )

        , ("language_info", A.object [
            ("file_extension", A.String ".ipynb")
            , ("name", A.String kernel)
            , ("version", A.String "5.0")
            ]
        )

        ])
  , ("cells", A.Array (V.fromList (fmap mkCell cellTexts)))
  ]

  where
    -- Split into multiple notebook cells on a sentinel, so callers can run code
    -- as separate execute requests in one kernel session (some kernels, e.g.
    -- evcxr, require meta-commands like :vars to be their own cell).
    cellTexts = T.splitOn "\n@@@CELL@@@\n" code
    mkCell t = A.Object [
        ("cell_type", A.String "code")
        , ("metadata", A.object [])
        , ("execution_count", A.Null)
        , ("source", A.Array (V.fromList (fmap A.String (linesOf t))))
        , ("outputs", A.Array [])
        ]
    linesOf t = let rawLines = T.splitOn "\n" t
                in [x <> "\n" | x <- L.init rawLines] <> [L.last rawLines]

-- * Utility main function

jupyterMain :: LanguageSpec -> IO ()
jupyterMain tests = runSandwichWithCommandLineArgs' Sandwich.defaultOptions specialOptions $
  introduceJupyterRunner $
  introduceJustBubblewrap $
  introduceBootstrapNixpkgs
  tests
