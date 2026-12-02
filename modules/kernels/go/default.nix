{ callPackage
, gopls
, lib
, symlinkJoin

, go

, settings
, settingsSchema
}:

with { inherit (settings) packages; };
with { inherit (settings.interface) attrs extensions; };

with lib;

let
  common = callPackage ../common.nix {};

  kernelName = "go";
  displayName = "Go " + go.version;

  languageServers =
    []
    ++ lib.optionals settings.lsp.gopls.enable [(callPackage ./language-server-gopls/language-server-gopls.nix {
      inherit go attrs kernelName;
      settings = settings.lsp.gopls;
    })]
  ;

  packageOptions = {};
  packageSearch = common.searcher packageOptions;

  kernel = callPackage ./kernel.nix {
    inherit displayName attrs extensions go;
    version = go.version;
  };

in

symlinkJoin {
  name = "go";
  paths = [
    kernel
    go
  ]
  ++ languageServers
  ;

  passthru = {
    meta = go.meta // {
      baseName = "go";
      inherit displayName;
      version = go.version;
      icon = ./go-logo-64x64.png;
      iconMonochrome = ./go-monochrome.svg;
      inherit settingsSchema;
      hasPackages = packageOptions != {};
    };
    inherit packageOptions packageSearch;
    versions = {
      go = go.version;
      gopls = gopls.version;
    };
    inherit settingsSchema settings;
    inherit (kernel) repls;
    modes = {
      inherit attrs extensions;
      code_mirror_mode = "go";
    };
    languageServerNames = map (x: x.languageServerName) languageServers;
    formatters = lib.concatMap (x: x.formatters or []) languageServers;
  };
}
