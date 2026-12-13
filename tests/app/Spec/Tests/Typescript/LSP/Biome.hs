module Spec.Tests.Typescript.LSP.Biome (tests) where

import Control.Monad (forM_)
import Data.String.Interpolate
import Data.Text (Text)
import Language.LSP.Protocol.Types
import Test.Sandwich as Sandwich
import TestLib.LSP
import TestLib.Types


tests :: (LspContext context m, HasNixEnvironment context) => SpecFree context m ()
tests = describe "Biome" $ do
  forM_ ["test.ts", "main.ipynb.ts"] $ \filename ->
    testDiagnosticsLabel [i|reports == but not an unused variable in #{filename}|] "biome" filename LanguageKind_TypeScript lintCode $ \diagnostics ->
      assertDiagnosticRanges diagnostics [(Range (Position 1 6) (Position 1 8), Just (InR "lint/suspicious/noDoubleEquals"))]

  itFormatsAs "biome" "test.ts" LanguageKind_TypeScript
    "const x : number  =   1+2\nif (x) { console.log( 'hi' ) }\n"
    "const x: number = 1 + 2;\nif (x) {\n  console.log(\"hi\");\n}\n"

lintCode :: Text
lintCode = [__i|const x: number = 1;
                if (x == 1) {
                  console.log(x);
                }
                const later = 2;
               |]
