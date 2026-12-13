{ callPackage
, lib
, linkFarm
, runCommand
, symlinkJoin
, writeTextDir
, writeText

, pkgsStable
# , pkgsMaster
}:

config:

with lib;

let
  chooseMeta = callPackage ./choose-meta.nix {};
  evaluated = (callPackage ./evaluate-config.nix { inherit pkgsStable; }) config;
  # evaluated = (callPackage ./evaluate-config.nix { inherit pkgsStable pkgsMaster; }) config;
  removeNonDefaultSettings = callPackage ./remove-non-default-settings.nix {};
  nixosOptionsToSettingsSchema = callPackage ./nixos-options-to-settings-schema.nix {};

  withNonDefaultSettings = pkg: extraPassthru:
    if pkg ? settingsSchema
    then pkg.overrideAttrs (old: {
      passthru = old.passthru // extraPassthru // {
        settings = removeNonDefaultSettings pkg.settingsSchema pkg.settings;
        settingsSchema = mapAttrs (_: v: removeAttrs v ["loc"]) pkg.settingsSchema;
      };
    })
    else pkg;

  builtExporters = mapAttrs (_: x: withNonDefaultSettings x {}) evaluated.config.builtExporters;
  builtKernels = mapAttrs (_: kernel: withNonDefaultSettings kernel { name = "kernels." + kernel.name; }) evaluated.config.builtKernels;
  builtLanguageServers = mapAttrs (_: x: withNonDefaultSettings x {}) evaluated.config.builtLanguageServers;
  packages = mapAttrs (_: x: withNonDefaultSettings x {}) evaluated.config.packages;

  exporters = concatMap (exporter: exporter.meta.exporterInfos) (attrValues builtExporters);

  # This is duplicated from kernels/common.nix, which we'd rather not import here
  packageName = p: if lib.isString p then p else p.name;

  mkSubPackageMetadata = pkg: p:
    let
      meta = chooseMeta (pkg.packageOptions.${packageName p} or {});
      settings = if lib.isAttrs p
                 then removeNonDefaultSettings (meta.settings_schema or {}) (lib.removeAttrs p ["name"])
                 else {};
    in {
      name = packageName p;
      inherit meta;
    } // lib.optionalAttrs (builtins.length (builtins.attrNames settings) > 0) {
      inherit settings;
    };

  mkPackageUiMetadata = pkg: {
    # Dry
    name = pkg.name;
    settings = lib.removeAttrs (pkg.settings or {}) ["packages"];

    # Different for hydrated
    packages = map (p: mkSubPackageMetadata pkg p) (pkg.settings.packages or []);

    # Hydrated
    meta = chooseMeta pkg;
  };

  linkBinaries = newBin: inputs: runCommand "codedown-environment-${newBin}" {} ''
    mkdir -p "$out/${newBin}"

    for input in ${builtins.toString inputs}; do
      find "$input/bin" -type f -executable | while read -r executable; do
        ln -s "$executable" "$out/${newBin}/$(basename "$executable")"
      done
    done
  '';

  # Environment variables for the programs in the environment, in lib/codedown/env.yaml
  locale = evaluated.config.environment.locale;
  localeArchive = pkgsStable.glibcLocales.override { allLocales = false; locales = ["${locale}/UTF-8"]; };
  envVariables = genAttrs ["LANG" "LC_CTYPE" "LC_NUMERIC" "LC_TIME" "LC_COLLATE" "LC_MONETARY" "LC_MESSAGES"
                           "LC_PAPER" "LC_NAME" "LC_ADDRESS" "LC_TELEPHONE" "LC_MEASUREMENT" "LC_IDENTIFICATION"]
                          (_: locale)
                 # macOS has its locales built in, and glibc has C.UTF-8 built in
                 // optionalAttrs (pkgsStable.stdenv.hostPlatform.isLinux && locale != "C.UTF-8") {
                   LOCALE_ARCHIVE = "${localeArchive}/lib/locale/locale-archive";
                 };

  extraNixCode = evaluated.config.environment.extraNix;
  extraNixDrv =
    if extraNixCode == "" then []
    else [(import (builtins.toFile "extra-nix.nix" "{ pkgs }:\n${extraNixCode}") { pkgs = pkgsStable; })];

  allIcons =
    let
      getAllIcons = pkg: filter (x: x != null) (
        [(pkg.meta.icon or null) (pkg.meta.iconMonochrome or null)]
        ++
        (concatMap (subPackageName: getAllIcons (pkg.packageOptions.${packageName subPackageName} or {})) (pkg.settings.packages or []))
      );

      allPaths =
        concatLists (mapAttrsToList (_n: v: getAllIcons v) builtExporters)
        ++ concatLists (mapAttrsToList (_n: v: getAllIcons v) builtKernels)
        ++ concatLists (mapAttrsToList (_n: v: getAllIcons v) builtLanguageServers)
        ++ concatLists (mapAttrsToList (_n: v: getAllIcons v) evaluated.config.packages)
        ;
    in
      linkFarm "all-icons" (map (path: {
        name = "lib/codedown/icons/" + builtins.hashString "md5" (toString path);
        path = path;
      }) allPaths);

in

symlinkJoin {
  name = evaluated.config.name;

  paths =
    attrValues evaluated.config.builtKernels
    ++ attrValues evaluated.config.builtLanguageServers
    ++ attrValues evaluated.config.builtExporters
    ++ lib.optionals (builtins.length exporters > 0) [(writeTextDir "lib/codedown/exporters.yaml" (lib.generators.toYAML {} exporters))]
    ++ attrValues evaluated.config.packages
    ++ lib.mapAttrsToList linkBinaries evaluated.config.extraBinDirs
    ++ [(writeTextDir "lib/codedown/env.yaml" (lib.generators.toYAML {} envVariables))]
    # environment.variables isn't wired up to anything at runtime yet, so skip the .env file for now.
    # ++ [(writeTextDir "lib/codedown/.env" (lib.generators.toKeyValue {} evaluated.config.environment.variables))]
    ++ extraNixDrv
    ++ [allIcons]
  ;

  passthru = rec {
    inherit evaluated;

    # Derivations Nix had to realise before it could finish evaluating this environment
    # (import-from-derivation). No output here refers to them, so they are absent from
    # this derivation's closure, and a builder that can only substitute from a cache
    # seeded with that closure cannot evaluate the environment at all.
    evalTimeDerivations = lib.concatMap (p: p.evalTimeDerivations or []) (
      attrValues evaluated.config.builtKernels
      ++ attrValues evaluated.config.builtLanguageServers
      ++ attrValues evaluated.config.builtExporters
      ++ attrValues evaluated.config.packages
    );

    ui_metadata = {
      packages =
        (mapAttrs' (n: v: nameValuePair "exporters.${n}" (mkPackageUiMetadata v)) builtExporters)
        // (mapAttrs' (n: v: nameValuePair "kernels.${n}" (mkPackageUiMetadata v)) builtKernels)
        // (mapAttrs' (n: v: nameValuePair "language-servers.${n}" (mkPackageUiMetadata v)) builtLanguageServers)
        // (mapAttrs' (n: v: nameValuePair n (mkPackageUiMetadata v)) packages)
      ;

      # Channel-level environment settings. Only the locale for now; extraNix is exposed on the
      # Nixpkgs channel (see nix/nixpkgs-overlay.nix).
      settings_schema = nixosOptionsToSettingsSchema { componentsToDrop = 1; } { inherit (evaluated.options.environment) locale; };
    };

    ui_metadata_yaml = writeText "ui-metadata.yaml" (lib.generators.toYAML {} ui_metadata);
  };
}
