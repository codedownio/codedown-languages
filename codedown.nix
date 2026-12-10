{ pkgsStableSrc
, pkgsStable
# , pkgsMasterSrc
# , pkgsMaster
, requiredPackages ? []
, system ? "x86_64-linux"
}:

let
  common = pkgsStable.callPackage ./modules/kernels/common.nix {};

  callPackage = pkgsStable.callPackage;

  lib = pkgsStable.lib;

in

rec {
  spellchecker = callPackage ./modules/language_servers/markdown-spellcheck-lsp {};
  grammarChecker = callPackage ./modules/language_servers/harper {};

  testing = {
    builds-forever = callPackage ./modules/testing/builds-forever/default.nix {};
    builder-uid = callPackage ./modules/testing/builder-uid/default.nix {};
  };

  # Exported so clients can build searchers for other package sets, like "codedown.searcher nixpkgs"
  searcher = common.searcher;

  settingsSchemas = lib.mapAttrs (_attr: value: value.meta.settingsSchema or []) kernels;

  evaluateConfig = callPackage ./nix/evaluate-config.nix {
    inherit pkgsStable;
    # inherit pkgsMaster;
  };

  everythingConfig = let
    base = evaluateConfig {};
    kernelNames = builtins.attrNames base.options.kernels;
    shellNames = builtins.attrNames base.options.shells;
    exporterNames = builtins.attrNames base.options.exporters;
  in
    builtins.foldl' lib.recursiveUpdate {} (
      (map (n: { kernels.${n}.enable = true; }) kernelNames)
      ++ (map (n: { shells.${n}.enable = true; }) shellNames)
      ++ (map (n: { exporters.${n}.enable = true; }) exporterNames)
    );

  everythingEnv = evaluateConfig everythingConfig;

  packageSearch = common.searcher' {
    # Note that we deliberately don't include "testing" packages in the searcher
    packages =
      (lib.mapAttrs' (n: v: lib.nameValuePair ("kernels." + n) v) everythingEnv.config.builtKernels)
      // (lib.mapAttrs' (n: v: lib.nameValuePair ("exporters." + n) v) everythingEnv.config.builtExporters)
      // (lib.mapAttrs' (n: v: lib.nameValuePair n v) everythingEnv.config.packages)
      // {
        "language-servers.spellchecker" = spellchecker;
        "language-servers.harper" = grammarChecker;
      }
    ;
  };

  kernels = everythingEnv.config.builtKernels;
  exporters = everythingEnv.config.builtExporters;

  makeEnvironment = callPackage ./nix/makeEnvironment.nix {
    inherit pkgsStable;
    # inherit pkgsMaster;
  };

  # Which languages support which features, derived from the module evaluation.
  # Plain import rather than callPackage: these return data, and callPackage would
  # graft `override`/`overrideDerivation` functions onto it that don't survive toJSON.
  featureMatrix = import ./nix/feature-matrix.nix {
    inherit lib everythingEnv kernels;
  };

  lspProbeEnvs = import ./nix/single-kernel-env.nix {
    inherit lib makeEnvironment;
    kernelNames = builtins.attrNames kernels;
  };

  validateEnvironment = callPackage ./nix/validateEnvironment.nix {};

  # Exposed for consumers to pin and use to gather metadata from other channels like Nixpkgs
  chooseMeta = callPackage ./nix/choose-meta.nix {};

  nixpkgsOverlay = nixpkgsOverlayFor null;
  nixpkgsOverlayFor = nixpkgsSrc: callPackage ./nix/nixpkgs-overlay.nix {
    inherit searcher nixpkgsSrc;
    inherit (common) searcherForNixpkgs;
  };

  importChannel = {
    bootstrapNixpkgs ? null,
    nixpkgsConfig ? {},
    channel
  }:
    let
      imported = import channel;
      overlays = [(nixpkgsOverlayFor channel)];
    in
      # Import codedown-languages
      if (builtins.isFunction imported && builtins.hasAttr "isCodeDown" (builtins.functionArgs imported)) then imported ({ inherit system; } // lib.optionalAttrs (bootstrapNixpkgs != null) { inherit (bootstrapNixpkgs) fetchFromGitHub; })
      # Import Nixpkgs
      else if (builtins.isFunction imported && builtins.hasAttr "overlays" (builtins.functionArgs imported)) then imported { inherit overlays system; config = nixpkgsConfig; }
      # Generic import
      else if (builtins.isFunction imported) then imported { inherit system; }
      else imported
  ;

  # Exposed so it's easier to compute build dependencies in the presence of IFD
  inherit pkgsStableSrc pkgsStable requiredPackages;
  # inherit pkgsMasterSrc pkgsMaster;
}
