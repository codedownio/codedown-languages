{-# OPTIONS_GHC -fno-warn-unused-top-binds #-}

module Spec.Tests.Spellchecker (tests) where

import Control.Lens
import Control.Monad.IO.Class
import Control.Monad.Trans (lift)
import Data.String.Interpolate
import Data.Text
import Data.Text.IO as T
import Language.LSP.Protocol.Lens hiding (actions, diagnostics, executeCommand, id)
import Language.LSP.Protocol.Types
import Language.LSP.Test hiding (message)
import qualified Language.LSP.Test.Helpers as Helpers
import Safe
import System.FilePath
import Test.Sandwich as Sandwich
import Test.Sandwich.Waits (waitUntil)
import TestLib.JupyterRunnerContext
import TestLib.LSP
import TestLib.NixEnvironmentContext
import UnliftIO.Directory


-- The spellchecker is on by default, so an environment with nothing in it has it.
otherConfig :: [Text]
otherConfig = []

tests :: TopSpec
tests = describe "Spellchecker" $ introduceNixEnvironment [] otherConfig "Spellchecker env" $ introduceJustBubblewrap $ do
  it "Gets diagnostics and a working code action" $ do
    doSession'' "test.md" "markdown-spellchecker" [i|\# This is mispelled|] [] $ \(Helpers.LspSessionInfo {..}) -> do
      ident <- openDoc "test.md" "markdown-spellchecker"
      waitUntil 300.0 $ do
        diagnostics <- waitForDiagnostics
        lift $ assertDiagnosticRanges diagnostics [(Range (Position 0 10) (Position 0 19), Nothing)]

      actions <- getCodeActions ident (Range (Position 0 0) (Position 0 19))
      fmap getTitle actions `shouldContain` ["misspelled"]

      case headMay [x | x <- actions, getTitle x == "Add to dictionary"] of
        Nothing -> expectationFailure [i|Couldn't find "Add to dictionary" action|]
        Just (InL cmd) -> executeCommand cmd
        Just (InR ca) -> executeCodeAction ca

      waitUntil 30 $ do
        let datPath = lspSessionInfoHomeDir </> ".codedown/personal-dictionary.dat"
        doesFileExist datPath >>= (`shouldBe` True)
        liftIO (T.readFile datPath) >>= (`shouldBe` "mispelled\n")

  it "Uses a personal dictionary on startup" $ do
    let extraFiles = [(".codedown/personal-dictionary.dat", "mispelled\n")]
    doSession'' "test.md" "markdown-spellchecker" [i|\# This is mispelled|] extraFiles $ \_homeDir -> do
      _ident <- openDoc "test.md" "markdown-spellchecker"
      waitUntil 300.0 $ do
        diagnostics <- waitForDiagnostics
        lift $ assertDiagnosticRanges diagnostics []

  it "Gets diagnostics on a Typst file" $ do
    doSession'' "test.typ" "typst-spellchecker" [i|= This is mispelled|] [] $ \_ -> do
      _ident <- openDoc "test.typ" "typst-spellchecker"
      waitUntil 300.0 $ do
        diagnostics <- waitForDiagnostics
        lift $ assertDiagnosticRanges diagnostics [(Range (Position 0 10) (Position 0 19), Nothing)]

  testDiagnostics "markdown-spellchecker" "test.md" LanguageKind_Markdown [i|I've done a thing.|] $ \diagnostics -> do
    assertDiagnosticRanges diagnostics []


getTitle :: (HasTitle a Text, HasTitle b Text) => (a |? b) -> Text
getTitle (InL x) = x ^. title
getTitle (InR x) = x ^. title

main :: IO ()
main = runSandwichWithCommandLineArgs Sandwich.defaultOptions tests
