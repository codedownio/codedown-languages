{ config, options, lib, nixosOptionsToSettingsSchema, ... }:

with lib;

let
  cfg = config.language-servers.harper;
  spellchecker = config.language-servers.spellchecker;
in

{
  options = {
    language-servers.harper = {
      enable = mkOption {
        type = types.bool;
        title = "Enable Harper";
        description = "Enable the Harper grammar checker.";
        default = false;
        visible = false;
      };
    };
  };

  config = mkIf cfg.enable {
    builtLanguageServers.harper = (config.pkgs.callPackage ./. {
      spellCheckMarkdown = !(spellchecker.enable && spellchecker.markdown.enable);
      spellCheckTypst = !(spellchecker.enable && spellchecker.typst.enable);
    }).overrideAttrs (old: {
      passthru = old.passthru // {
        settings = cfg;
        settingsSchema = nixosOptionsToSettingsSchema { componentsToDrop = 2; } options.language-servers.harper;
      };
    });
  };
}
