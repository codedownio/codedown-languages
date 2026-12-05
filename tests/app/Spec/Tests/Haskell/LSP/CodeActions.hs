
module Spec.Tests.Haskell.LSP.CodeActions (tests) where

import Control.Lens
import Data.String.Interpolate
import Data.Text
import Language.LSP.Protocol.Lens (HasTitle, title)
import Language.LSP.Protocol.Types
import Language.LSP.Test hiding (message)
import qualified Language.LSP.Test.Helpers as Helpers
import Spec.Tests.Haskell.Common
import Test.Sandwich as Sandwich
import Test.Sandwich.Waits
import TestLib.LSP
import TestLib.Types
import UnliftIO.Timeout


tests :: (LspContext context m, HasNixEnvironment context) => SpecFree context m ()
tests = describe "Code actions" $ do
  it "gets no code actions for putStrLn" $ doNotebookSession lsName codeActionsCode $ \(Helpers.LspSessionInfo {..}) -> do
    ident <- openDoc lspSessionInfoFileName "haskell"
    actions <- timeout 60_000_000 $ getCodeActions ident (Range (Position 1 0) (Position 1 8))
    actions `shouldBe` (Just [])

  it "offers an import for sort" $ doNotebookSession lsName importCode $ \(Helpers.LspSessionInfo {..}) -> do
    ident <- openDoc lspSessionInfoFileName "haskell"

    waitUntil 120 $ do
      actions <- getCodeActions ident (Range (Position 0 6) (Position 0 10))
      fmap getTitle actions `shouldContain` ["import Data.List (sort)"]

getTitle :: (HasTitle a Text, HasTitle b Text) => (a |? b) -> Text
getTitle (InL x) = x ^. title
getTitle (InR x) = x ^. title

codeActionsCode :: Text
codeActionsCode = [__i|foo = "hello"
                       putStrLn foo|]

importCode :: Text
importCode = [__i|foo = sort [3, 1, 2 :: Int]|]
