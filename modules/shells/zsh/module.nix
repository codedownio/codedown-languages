{ config, options, lib, nixosOptionsToSettingsSchema, ... }:

with lib;

{
  options = {
    shells.zsh = {
      enable = mkOption {
        type = types.bool;
        title = "Enable ZSH shell";
        default = false;
        description = "Enable the ZSH shell.";
        visible = false;
      };

      powerline = mkOption {
        type = types.bool;
        title = "Powerline";
        default = false;
        description = "Enable Powerline in the ZSH shell.";
        visible = false;
      };
    };
  };

  config = mkIf config.shells.zsh.enable {
    packages = {
      "shells.zsh" = (config.pkgs.callPackage ./. {}).overrideAttrs (old: {
        passthru = (old.passthru or {}) // {
          settings = config.shells.zsh;
          settingsSchema = nixosOptionsToSettingsSchema { componentsToDrop = 2; } options.shells.zsh;
        };
      });
    };
  };
}
