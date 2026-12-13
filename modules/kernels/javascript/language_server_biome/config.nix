{ callPackage
, coreutils
, lib
, stdenv
, writeShellScript

, biome

, attrs
, kernelName
, isTypescript
, settings
}:

let
  common = callPackage ../../common.nix {};

  languageServerName = "biome";

  # The daemon's socket goes under the cache dir, which must stay short enough for a socket path
  cacheVar = if stdenv.hostPlatform.isDarwin then "HOME" else "XDG_CACHE_HOME";
  wrapper = writeShellScript "biome-lsp-proxy" ''
    dir=$(${coreutils}/bin/mktemp -d /tmp/biome.XXXXXX) || exit 1
    trap '${coreutils}/bin/rm -rf "$dir"' EXIT
    trap 'kill "$pid" 2>/dev/null; exit 143' TERM INT HUP
    ${cacheVar}="$dir" ${biome}/bin/biome lsp-proxy "$@" <&0 &
    pid=$!
    wait "$pid"
  '';

  passthru = {
    inherit languageServerName;
    formatters = ["biome"];
  };

in

common.writeTextDirWithMetaAndPassthru biome.meta passthru "lib/codedown/language-servers/${kernelName}-biome.yaml" (lib.generators.toYAML {} [{
  name = languageServerName;
  version = biome.version;
  display_name = "Biome";
  description = biome.meta.description;

  # From https://github.com/biomejs/resources/tree/main/svg (icon-light{,-mono}-transparent.svg)
  # under CC BY-SA 4.0
  icon = ./icon_scaled_64x64.png;
  icon_monochrome = ./icon_scaled_64x64_monochrome.png;

  extensions = if isTypescript then ["ts" "tsx"] else ["js" "mjs" "cjs" "jsx"];
  notebook_suffix = if isTypescript then ".ts" else ".js";
  kernel_name = kernelName;
  inherit attrs;
  type = "stream";
  args = ["${wrapper}"];

  workspace_configuration.biome.inlineConfig = builtins.fromJSON settings.configuration;

  language_id = if isTypescript then "typescript" else "javascript";
}])
