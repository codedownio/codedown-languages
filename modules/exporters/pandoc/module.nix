{ config, options, lib, nixosOptionsToSettingsSchema, ... }:

with lib;

{
  options = {
    exporters.pandoc = {
      enable = mkOption {
        type = types.bool;
        title = "Enable pandoc exporters";
        description = "Enable the pandoc exporters.";
        default = false;
        visible = false;
      };

      texliveScheme = mkOption {
        type = types.enum [
          "scheme-small"
          "scheme-medium"
          "scheme-full"
        ];
        default = "scheme-full";
        title = "TeX Live scheme";
        description = "The TeX Live scheme to use.";
      };

      engine = mkOption {
        type = types.enum ["pdflatex" "xelatex" "lualatex"];
        default = "pdflatex";
        title = "TeX engine";
        description = "The TeX engine that compiles PDF and Beamer exports.";
      };
    };
  };

  config = mkIf config.exporters.pandoc.enable {
    builtExporters.pandoc = config.pkgs.callPackage ./default.nix {
      texliveScheme = import ../texlive.nix config.pkgs config.exporters.pandoc.texliveScheme;

      settings = config.exporters.pandoc;
      settingsSchema = nixosOptionsToSettingsSchema { componentsToDrop = 2; } options.exporters.pandoc;
    };
  };
}
