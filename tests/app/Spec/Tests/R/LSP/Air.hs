module Spec.Tests.R.LSP.Air (tests) where

import Language.LSP.Protocol.Types
import Test.Sandwich as Sandwich
import TestLib.LSP
import TestLib.Types


tests :: (LspContext context m, HasNixEnvironment context) => SpecFree context m ()
tests = describe "Air" $ do
  itFormatsAs "air" "test.R" LanguageKind_R
    "f <- function(a,b){\na+b\n}\nx=c(1,2,  3)\n"
    "f <- function(a, b) {\n  a + b\n}\nx <- c(1, 2, 3)\n"
