{-# OPTIONS_GHC -fno-warn-unused-top-binds #-}

module Spec.Tests.GrammarChecker (tests) where

import Data.Text (Text)
import Language.LSP.Protocol.Types
import Test.Sandwich as Sandwich
import TestLib.JupyterRunnerContext
import TestLib.LSP
import TestLib.NixEnvironmentContext


otherConfig :: [Text]
otherConfig = [
  "language-servers.harper.enable = true;"
  , "language-servers.spellchecker.enable = true;"
  ]

tests :: TopSpec
tests = describe "Grammar checker" $ introduceNixEnvironment [] otherConfig "Grammar checker env" $ introduceJustBubblewrap $ do
  testDiagnosticsLabel "Markdown" "harper-markdown" "test.md" LanguageKind_Markdown code $ \diagnostics ->
    assertDiagnosticRanges diagnostics expected

  testDiagnosticsLabel "Typst" "harper-typst" "test.typ" (LanguageKind_Custom "typst") code $ \diagnostics ->
    assertDiagnosticRanges diagnostics expected

  -- The hunspell spellchecker is also on, so Harper's SpellCheck rule is off. (Harper's other
  -- rules can still catch some misspellings, like SplitWords on "mispelled".)
  testDiagnosticsLabel "Doesn't duplicate the spellchecker" "harper-markdown" "test.md" LanguageKind_Markdown "This is wierd text.\n" $ \diagnostics ->
    assertDiagnosticRanges diagnostics []

  testDiagnosticsLabel "Doesn't ask for title case headings" "harper-markdown" "test.md" LanguageKind_Markdown "# A heading in sentence case\n\nSome text.\n" $ \diagnostics ->
    assertDiagnosticRanges diagnostics []

code :: Text
code = "This is an test of the the checker.\n"

expected :: [(Range, Maybe (Int32 |? Text))]
expected = [
  (Range (Position 0 8) (Position 0 10), Just (InR "AnA"))
  , (Range (Position 0 19) (Position 0 26), Just (InR "RepeatedWords"))
  ]

main :: IO ()
main = runSandwichWithCommandLineArgs Sandwich.defaultOptions tests
