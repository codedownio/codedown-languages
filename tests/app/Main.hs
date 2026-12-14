module Main where

import GHC.IO.Encoding (setFileSystemEncoding, setForeignEncoding, setLocaleEncoding, utf8)
import System.IO (hSetEncoding, stderr, stdout)
import Test.Sandwich

import qualified Spec.Tests as Tests
import TestLib.Types


tests :: TopSpecWithOptions' SpecialOptions
tests = Tests.tests


main :: IO ()
main = do
  -- CI pods set no locale, which leaves GHC encoding file names and output as ASCII
  setLocaleEncoding utf8
  setFileSystemEncoding utf8
  setForeignEncoding utf8
  hSetEncoding stdout utf8
  hSetEncoding stderr utf8

  runSandwichWithCommandLineArgs' defaultOptions specialOptions tests
