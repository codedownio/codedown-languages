{-# LANGUAGE RankNTypes #-}
{-# OPTIONS_GHC -fno-warn-unused-top-binds #-}

module Spec.Tests.Go (tests) where

import Data.String.Interpolate
import Data.Text (Text)
import Test.Sandwich as Sandwich
import TestLib.JupyterRunnerContext
import TestLib.NixEnvironmentContext
import TestLib.NixTypes
import TestLib.TestSearchers
import TestLib.Types

import qualified Spec.Tests.Go.LSP as LSP


tests :: LanguageSpec
tests = describe "Go" $ do
  testKernelSearchersBuild "go"
  testHasExpectedFields "go"

  goTests "go_1_26"
  goTests "go_1_27"

goTests :: Text -> LanguageSpec
goTests goPackage = introduceNixEnvironment [kernelSpecWithLsp goPackage] [] [i|Go (#{goPackage})|] $ introduceJupyterRunner $ do
  describe "Kernel tests" $ do
    testKernelStdout "go" [__i|import("fmt")
                               fmt.Println("hi")|] "hi\n"

    -- Not among gomacro's bundled packages, so it's built as a plugin with the environment's Go
    testKernelStdout "go" [__i|import("crypto/sha3"; "fmt")
                               fmt.Printf("%x\\n", sha3.Sum256([]byte("hi")))|] "b39c14c8da3b23811f6415b7e0b33526d7e07a46f2cf0484179435767e4a8804\n"

  LSP.tests

kernelSpecWithLsp :: Text -> NixKernelSpec
kernelSpecWithLsp goPackage = NixKernelSpec {
  nixKernelName = "go"
  , nixKernelChannel = "codedown"
  , nixKernelDisplayName = Just [i|Go (#{goPackage})|]
  , nixKernelPackages = []
  , nixKernelMeta = Nothing
  , nixKernelIcon = Nothing
  , nixKernelExtraConfig = Just [
      "lsp.gopls.enable = true"
      , "lsp.gopls.debug = true"
      , [i|goPackage = "#{goPackage}"|]
      ]
  }

main :: IO ()
main = jupyterMain tests
