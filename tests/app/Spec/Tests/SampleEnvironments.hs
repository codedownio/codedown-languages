{-# LANGUAGE TemplateHaskell #-}
{-# OPTIONS_GHC -fno-warn-unused-top-binds #-}

module Spec.Tests.SampleEnvironments (tests) where

import Control.Monad
import Control.Monad.IO.Class
import Control.Monad.Logger
import Data.Aeson as A
import qualified Data.List as L
import qualified Data.Map as M
import Data.Maybe
import Data.String.Interpolate
import Data.Text as T
import qualified Data.Yaml as Yaml
import GHC.Stack
import System.FilePath
import System.Info (os)
import Test.Sandwich as Sandwich
import TestLib.JupyterRunnerContext
import TestLib.NixTypes
import TestLib.TH
import TestLib.TestBuilding
import TestLib.Util
import UnliftIO.Directory


tests :: TopSpec
tests = describe "Sample environments" $ introduceBootstrapNixpkgs $ introduceJustBubblewrap $ do
  parallelN 4 $
    forM_ (L.sort (L.filter (`notElem` unavailableHere) fileList)) $ \file -> do
      describe [i|#{file}|] $ do
        it "Builds" $ do
          let name = T.dropEnd 4 (T.pack file) -- Drop the .nix suffix
          built <- testBuildUsingFlake [i|.\#sample_environment_#{name}|]
          info [i|Got built: #{built}|]

        unless (file `L.elem` ["environment-settings.nix"]) $
          it "Has well-formed UI metadata" $ do
            let name = T.dropEnd 4 (T.pack file) -- Drop the .nix suffix

            envRoot <- testBuildUsingFlake [i|.\#sample_environment_#{name}|]

            yamlPath <- testBuildUsingFlake [i|.\#sample_environment_#{name}.ui_metadata_yaml|]
            NixHydrationResult {..} <- liftIO (Yaml.decodeFileEither yamlPath) >>= \case
              Left err -> expectationFailure [i|Couldn't decode UI metadata YAML: #{err}|]
              Right x -> pure x
            info [i|packages: #{A.encode nixHydrationResultPackages}|]

            forM_ (M.toList nixHydrationResultPackages) (\(n, v) -> validatePackage envRoot n v)

            builtIcons <- builtIconPaths envRoot
            let uiIcons = L.concatMap packageIcons (M.elems nixHydrationResultPackages)
            L.filter (`notElem` uiIcons) builtIcons `shouldBe` []

        unless (file `L.elem` ["environment-settings.nix"]) $
          it "Has environment variables with a usable locale" $ do
            let name = T.dropEnd 4 (T.pack file) -- Drop the .nix suffix

            envRoot <- testBuildUsingFlake [i|.\#sample_environment_#{name}|]
            variables <- liftIO (Yaml.decodeFileEither (envRoot </> "lib" </> "codedown" </> "environment.yaml")) >>= \case
              Left err -> expectationFailure [i|Couldn't decode environment.yaml: #{err}|]
              Right (environmentInfo :: M.Map Text (M.Map Text Text)) -> pure (M.findWithDefault mempty "variables" environmentInfo)
            info [i|variables: #{variables}|]

            M.member "LANG" variables `shouldBe` True
            forM_ (M.lookup "LOCALE_ARCHIVE" variables) $ \archive -> doesFileExist (T.unpack archive) >>= (`shouldBe` True)

        it "Has well-formed language server configs" $ do
          let name = T.dropEnd 4 (T.pack file) -- Drop the .nix suffix

          envRoot <- testBuildUsingFlake [i|.\#sample_environment_#{name}|]
          let lsDir = envRoot </> "lib" </> "codedown" </> "language-servers"

          doesDirectoryExist lsDir >>= \case
            False -> info [i|No language-servers directory found|]
            True -> do
              yamlFiles <- L.filter (\x -> ".yaml" `L.isSuffixOf` x) <$> listDirectory lsDir
              info [i|Found #{L.length yamlFiles} language server config(s)|]
              forM_ yamlFiles $ \yamlFile -> do
                let fullPath = lsDir </> yamlFile
                liftIO (A.eitherDecodeFileStrict fullPath) >>= \case
                  Left err -> expectationFailure [i|Failed to decode #{yamlFile}: #{err}|]
                  Right (configs :: [A.Object]) -> forM_ configs (validateLanguageServerConfig fullPath)

        it "Has a good kernelspec" $ do
          let name = T.dropEnd 4 (T.pack file) -- Drop the .nix suffix

          envRoot <- testBuildUsingFlake [i|.\#sample_environment_#{name}|]
          let kernelsDir = envRoot </> "lib" </> "codedown" </> "kernels"

          kernels <- doesDirectoryExist kernelsDir >>= \case
            False -> return []
            True -> listDirectory kernelsDir
          info [i|kernels: #{kernels}|]

          forM_ kernels $ \kernel -> do
            let kernelFile = kernelsDir </> kernel </> "kernel.json"
            info [i|Looking at kernel: #{kernelFile}|]

            Just (contents :: A.Object) <- liftIO $ A.decodeFileStrict kernelFile
            case aesonLookup "language" contents of
              Just (A.String lang) -> info [i|Kernel #{kernel} --> #{lang}|]
              x -> expectationFailure [i|Expected kernel #{kernel} to contain a language, but it was: #{x}|]

validateLanguageServerConfig :: (MonadLoggerIO m, MonadFail m) => FilePath -> A.Object -> m ()
validateLanguageServerConfig path obj = do
  case aesonLookup "name" obj of
    Just (A.String name) -> info [i|Checking language server config: #{name} (#{path})|]
    _ -> expectationFailure [i|Language server config missing 'name': #{path}|]
  case aesonLookup "icon" obj of
    Nothing -> expectationFailure [i|Language server config missing 'icon': #{path}|]
    Just A.Null -> expectationFailure [i|Language server config has null 'icon': #{path}|]
    Just _ -> return ()
  case aesonLookup "icon_monochrome" obj of
    Nothing -> expectationFailure [i|Language server config missing 'icon_monochrome': #{path}|]
    Just A.Null -> expectationFailure [i|Language server config has null 'icon_monochrome': #{path}|]
    Just _ -> return ()

validatePackage :: (HasCallStack, MonadLoggerIO m, MonadFail m) => FilePath -> Text -> NixPackage -> m ()
validatePackage envRoot attr (NixPackage {nixPackageMeta=(NixMeta {..}), ..}) = do
  when ("shells." `T.isPrefixOf` attr) $ do
    info [i|(#{nixPackageName}) Shell detected; checking it has a mainProgram|]
    shouldBeJust nixMetaMainProgram
    Just program <- return nixMetaMainProgram
    info [i|(#{nixPackageName}) Checking for #{envRoot </> "bin" </> program}|]
    doesPathExist (envRoot </> "bin" </> program) >>= (`shouldBe` True)

  shouldBeJust nixMetaIcon
  shouldBeJust nixMetaIconMonochrome

builtIconPaths :: MonadIO m => FilePath -> m [Text]
builtIconPaths envRoot = do
  let iconsDir = envRoot </> "lib" </> "codedown" </> "icons"
  doesDirectoryExist iconsDir >>= \case
    False -> return []
    True -> listDirectory iconsDir >>= mapM (fmap T.pack . canonicalizePath . (iconsDir </>))

packageIcons :: NixPackage -> [Text]
packageIcons (NixPackage {..}) = metaIcons nixPackageMeta <> L.concatMap packageIcons (fromMaybe [] nixPackagePackages)

metaIcons :: NixMeta -> [Text]
metaIcons (NixMeta {..}) = catMaybes [nixMetaIcon, nixMetaIconMonochrome]

fileList :: [String]
fileList = $(getFileListRelativeToRoot "sample_environments")

-- | Sample environments this platform doesn't provide, so we don't ask the flake for an
-- attribute that isn't there. Keep in sync with the platform gating in sample_environments.nix.
unavailableHere :: [String]
unavailableHere
  | os == "darwin" = ["pypy3.nix"]
  | otherwise = []

main :: IO ()
main = runSandwichWithCommandLineArgs Sandwich.defaultOptions tests
