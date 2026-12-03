{ lib
, callPackage

, air-formatter

, kernelName
, attrs
}:

let
  common = callPackage ../../common.nix {};

  languageServerName = "air";

  passthru = {
    inherit languageServerName;
    formatters = ["air"];
  };

in

common.writeTextDirWithMetaAndPassthru air-formatter.meta passthru "lib/codedown/language-servers/r-${kernelName}-air.yaml" (lib.generators.toYAML {} [{
  name = languageServerName;
  version = air-formatter.version;
  display_name = "Air";
  description = air-formatter.meta.description;
  icon = ../r-logo-64x64.png;
  icon_monochrome = ../r-monochrome.svg;
  extensions = ["r"];
  notebook_suffix = ".r";
  kernel_name = kernelName;
  inherit attrs;
  type = "stream";
  args = ["${air-formatter}/bin/air" "language-server"];
  language_id = "r";
}])
