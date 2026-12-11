{ config, options, lib, nixosOptionsToSettingsSchema, ... }:

with lib;

{
  options = {
    shells.fish = {
      enable = mkOption {
        type = types.bool;
        default = false;
        description = "Enable the Fish shell.";
        visible = false;
      };
    };
  };

  config = mkIf config.shells.fish.enable {
    packages = {
      "shells.fish" = (config.pkgs.callPackage ./. {}).overrideAttrs (old: {
        passthru = (old.passthru or {}) // {
          settings = config.shells.fish;
          settingsSchema = nixosOptionsToSettingsSchema { componentsToDrop = 2; } options.shells.fish;
        };
      });
    };
  };
}
