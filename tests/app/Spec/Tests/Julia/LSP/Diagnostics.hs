{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE RankNTypes #-}

module Spec.Tests.Julia.LSP.Diagnostics (tests) where

import Data.String.Interpolate
import Data.Text (Text)
import Language.LSP.Protocol.Types
import Spec.Tests.Julia.Common
import Test.Sandwich as Sandwich
import TestLib.LSP
import TestLib.Types


tests :: (LspContext context m, HasNixEnvironment context) => SpecFree context m ()
tests = describe "Diagnostics" $ do
  testDiagnostics'' "flags a comparison against nothing" lsName "test.jl" juliaLanguageKind
    [__i|x = 1
         if x == nothing end
         |] [] $ \diagnostics ->
    assertDiagnosticRanges' diagnostics [(Range (Position 1 5) (Position 1 7), Just (InR "nothing_comparison"), "Compare against `nothing` using `isnothing` or `===`")]

  -- Extending a function is only flagged as type piracy once the function resolves to the
  -- package's, so these check that the package's symbols were indexed.
  testDiagnostics'' "finds symbols from JSON3 package" lsName "test.jl" juliaLanguageKind
    [__i|import JSON3: write
         write(x::Int) = x
         |] [] $ \diagnostics ->
    assertDiagnosticRanges' diagnostics [(Range (Position 1 0) (Position 1 17), Just (InR "type_piracy"), typePiracyMessage)]

  testDiagnostics'' "finds symbols from Roots package" lsName "test.jl" juliaLanguageKind
    [__i|import Roots: find_zero
         find_zero(x::Int) = x
         |] [] $ \diagnostics ->
    assertDiagnosticRanges' diagnostics [(Range (Position 1 0) (Position 1 21), Just (InR "type_piracy"), typePiracyMessage)]

  -- "plot" actually comes from RecipesBase, so this checks we index a transitive dependency.
  testDiagnostics'' "finds symbols from Plots package" lsName "test.jl" juliaLanguageKind
    [__i|import Plots: plot
         plot(x::Int) = x
         |] [] $ \diagnostics ->
    assertDiagnosticRanges' diagnostics [(Range (Position 1 0) (Position 1 16), Just (InR "type_piracy"), typePiracyMessage)]

typePiracyMessage :: Text
typePiracyMessage = "An imported function has been extended without using module defined typed arguments."
