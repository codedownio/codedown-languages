{-# OPTIONS_GHC -fno-warn-unused-top-binds #-}

module Spec.Tests.Rust (tests) where

import Control.Lens ((^.))
import Control.Monad (unless)
import Control.Monad.IO.Class (liftIO)
import Data.Aeson as A
import Data.String.Interpolate
import qualified Data.List as L
import qualified Data.Text as T
import qualified Data.Vector as V
import qualified Language.LSP.Protocol.Lens as LSP
import Language.LSP.Protocol.Types
import Safe
import System.FilePath ((</>))
import Test.Sandwich as Sandwich
import TestLib.JupyterRunnerContext
import TestLib.LSP
import TestLib.NixEnvironmentContext
import TestLib.NixTypes
import TestLib.TestSearchers
import TestLib.Types
import TestLib.Util

import qualified Spec.Tests.Rust.LSP as LSP
import qualified Spec.Tests.Rust.VariableInspector as VariableInspector


tests :: LanguageSpec
tests = describe "Rust" $ do
  introduceNixEnvironment [kernelSpec] [] "Rust" $ do
    introduceJupyterRunner $ describe "Kernel" $ do
      testKernelSearchersBuild "rust"
      testHasExpectedFields "rust"

      testKernelStdout "rust" [__i|println!("hi")|] "hi\n"

      testKernelStdout "rust" [__i|use serde::{Serialize, Deserialize};

                                   \#[derive(Serialize, Deserialize, Debug)]
                                   struct Point {
                                       x: i32,
                                       y: i32,
                                   }

                                   let point = Point { x: 1, y: 2 };

                                   let serialized: String = serde_json::to_string(&point).unwrap();
                                   println!("serialized = {}", serialized);
                                   |] [i|serialized = {"x":1,"y":2}\n|]
      testKernelStdoutCallback "rust" randCode $ \case
        Just t -> case readMay (T.unpack (T.strip t)) of
          Just (x :: Int) | x >= 0 && x < 256 -> return ()
          _ -> expectationFailure [i|Unexpected output: #{show t}|]
        Nothing -> expectationFailure [i|Kernel produced no output.|]

      VariableInspector.tests "rust"

    LSP.tests

  introduceNixEnvironment [clippyKernelSpec] [] "Rust (clippy)" $ introduceJupyterRunner $
    testDiagnosticsLabelDesired "rust-analyzer runs clippy on save" "rust-analyzer" "test.rs" LanguageKind_Rust
      [__i|pub fn f(x: u8) -> bool { x == x }|]
      (any ((== Just "clippy") . (^. LSP.source)))

  -- Data-science crates (polars, ndarray, plotters, smartcore) pull in native
  -- dependencies that evcxr must compile at runtime. plotters in particular
  -- needs pkg-config + fontconfig/freetype, which the evcxr wrapper bakes in.
  -- This guards against regressions where the import block fails to compile.
  --
  -- It also covers the prebuilt crate artifacts: without them evcxr compiles
  -- this set on startup, which takes longer than the kernel start timeout, so
  -- this test fails outright rather than merely getting slower.
  introduceNixEnvironment [dataScienceKernelSpec] [] "Rust data science" $
    introduceJupyterRunner $ describe "Data science kernel" $ do
      testKernelSucceeds "rust" dataScienceImports

      -- The test above only notices a missing prebuild through the timeout, so
      -- check the wiring directly too.
      it "seeds a prebuilt build directory" $ do
        nixEnv <- getContext nixEnvironment
        Just (kernel :: A.Object) <- liftIO $ A.decodeFileStrict
          (nixEnv </> "lib" </> "codedown" </> "kernels" </> "rust" </> "kernel.json")
        case aesonLookup "argv" kernel of
          Just (A.Array (V.toList -> (A.String evcxr : _))) -> do
            wrapper <- liftIO $ readFile (T.unpack evcxr)
            unless ("evcxr-build-dir" `L.isInfixOf` wrapper) $
              expectationFailure [i|#{evcxr} doesn't seed a prebuilt build directory, so the kernel compiles its crates on every start|]
          x -> expectationFailure [i|Expected an argv in the kernel spec, got: #{x}|]

-- rand 0.9+ dropped the `random` re-export from `rand::prelude`, so call it by full path
-- instead of `use rand::prelude::*; let x: u8 = random();`. See issue #49.
randCode :: T.Text
randCode = [__i|let x: u8 = rand::random();
                println!("{}", x);|]

kernelSpec :: NixKernelSpec
kernelSpec = NixKernelSpec {
  nixKernelName = "rust"
  , nixKernelChannel = "codedown"
  , nixKernelDisplayName = Just "Rust"
  , nixKernelPackages = [
      nameOnly "rand"

      , NameAndSettings "serde" (Just (aesonFromList [("features", A.Array (V.fromList ["derive"]))]))
      , nameOnly "serde_json"
      , nameOnly "serde_derive"
      ]
  , nixKernelMeta = Nothing
  , nixKernelIcon = Nothing
  , nixKernelExtraConfig = Just [
      "lsp.rust-analyzer.debug = true"
      ]
  }

clippyKernelSpec :: NixKernelSpec
clippyKernelSpec = kernelSpec {
  nixKernelPackages = []
  , nixKernelExtraConfig = Just ["lsp.rust-analyzer.clippy = true"]
  }

-- | The same data-science crates as the rust sample environment.
dataScienceKernelSpec :: NixKernelSpec
dataScienceKernelSpec = kernelSpec {
  nixKernelPackages = [
      nameOnly "ndarray"
      , nameOnly "polars"
      , nameOnly "plotters"
      , nameOnly "smartcore"
      ]
  }

dataScienceImports :: T.Text
dataScienceImports = [__i|use polars::prelude::*;
                          use polars::frame::DataFrame;
                          use std::path::Path;
                          use ndarray::{ArrayBase, DataMut, Dimension, concatenate, Axis};
                          use plotters::prelude::*;
                          use smartcore::linalg::basic::matrix::DenseMatrix;
                          use ndarray::prelude::*;|]

main :: IO ()
main = jupyterMain tests
