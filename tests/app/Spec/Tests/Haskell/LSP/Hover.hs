{-# OPTIONS_GHC -fno-warn-incomplete-uni-patterns #-}

module Spec.Tests.Haskell.LSP.Hover (tests) where

import Control.Lens ((^.))
import Data.String.Interpolate
import Data.Text as T
import Language.LSP.Protocol.Lens hiding (hover)
import Language.LSP.Protocol.Types
import Language.LSP.Test hiding (message)
import qualified Language.LSP.Test.Helpers as Helpers
import Spec.Tests.Haskell.Common
import Test.Sandwich as Sandwich
import Test.Sandwich.Waits
import TestLib.LSP
import TestLib.Types


tests :: (LspContext context m, HasNixEnvironment context) => SpecFree context m ()
tests = describe "Hover" $ do
  it "hovers foo" $ doNotebookSession lsName hoverCode $ \(Helpers.LspSessionInfo {..}) -> do
    ident <- openDoc lspSessionInfoFileName "haskell"
    waitUntil 120 $ do
      hover <- getHoverOrException ident (Position 0 1)
      allHoverText hover `textShouldContain` [i|foo|]
      allHoverText hover `textShouldContain` [i|main.ipynb:1:1|]

  -- Unlike foo, putStrLn comes from base, so there's no hover until HLS has indexed
  -- the dependencies.
  it "hovers putStrLn" $ doNotebookSession lsName hoverCode $ \(Helpers.LspSessionInfo {..}) -> do
    ident <- openDoc lspSessionInfoFileName "haskell"
    waitUntil 120 $ do
      hover <- getHoverOrException ident (Position 1 1)
      (hover ^. range) `shouldBe` Just (Range (Position 1 0) (Position 1 8))
      let InL (MarkupContent {..}) = hover ^. contents
      _value `textShouldContain` "putStrLn :: String -> IO ()"

hoverCode :: Text
hoverCode = [__i|foo = "hello"
                 putStrLn foo
                 import Data.Aeson|]
