{ config, options, lib, nixosOptionsToSettingsSchema, ... }:

with lib;

{
  options = {
    shells.bash = {
      enable = mkOption {
        type = types.bool;
        title = "Enable Bash shell";
        default = false;
        description = "Enable the Bash shell.";
        visible = false;
      };
    };
  };

  config = mkIf config.shells.bash.enable {
    packages = {
      "shells.bash" = (config.pkgs.callPackage ./. {}).overrideAttrs (old: {
        passthru = (old.passthru or {}) // {
          settings = config.shells.bash;
          settingsSchema = nixosOptionsToSettingsSchema { componentsToDrop = 2; } options.shells.bash;
        };
      });
    };
  };
}
