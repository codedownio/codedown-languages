module Spec.Tests.Javascript.LSP.Biome (tests) where

import Control.Monad (forM_)
import Data.String.Interpolate
import Data.Text (Text)
import Language.LSP.Protocol.Types
import Test.Sandwich as Sandwich
import TestLib.LSP
import TestLib.Types


tests :: (LspContext context m, HasNixEnvironment context) => SpecFree context m ()
tests = describe "Biome" $ do
  forM_ ["test.js", "main.ipynb.js"] $ \filename ->
    testDiagnosticsLabel [i|reports == but not an unused variable in #{filename}|] "biome" filename LanguageKind_JavaScript lintCode $ \diagnostics ->
      assertDiagnosticRanges diagnostics [(Range (Position 1 6) (Position 1 8), Just (InR "lint/suspicious/noDoubleEquals"))]

  itFormatsAs "biome" "test.js" LanguageKind_JavaScript
    "const x   =   1+2\nif (x) { console.log( 'hi' ) }\n"
    "const x = 1 + 2;\nif (x) {\n  console.log(\"hi\");\n}\n"

lintCode :: Text
lintCode = [__i|const x = 1;
                if (x == 1) {
                  console.log(x);
                }
                const later = 2;
               |]
