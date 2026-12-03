{ config, options, lib, nixosOptionsToSettingsSchema, boilerplate, ... }:

with lib;

{
  options = {
    kernels.R = {
      enable = mkOption {
        title = "Enable R kernel";
        type = types.bool;
        default = false;
        visible = false;
      };

      backend = mkOption {
        title = "Kernel backend";
        description = "Ark is Posit's newer R kernel and supports the debugger. IRkernel is the classic R kernel, with rich output through the repr package.";
        type = types.enum ["ark" "irkernel"];
        default = "ark";
      };

      packages = mkOption {
        title = "List of packages";
        type = types.listOf types.str;
        default = [];
        visible = false;
      };

      interface.attrs = mkOption {
        title = boilerplate.attrsTitle;
        description = boilerplate.attrsDescription;
        type = types.listOf types.str;
        default = ["r" "R"];
      };
      interface.extensions = mkOption {
        title = boilerplate.extensionsTitle;
        description = boilerplate.extensionsDescription;
        type = types.listOf types.str;
        default = ["r"];
      };

      lsp.languageserver.enable = mkOption {
        title = "Enable languageserver";
        type = types.bool;
        default = true;
      };

      lsp.air.enable = mkOption {
        title = "Enable Air formatter";
        description = "Air is a fast R formatter from Posit. It only formats, so pair it with languageserver for completions, hovers and diagnostics.";
        type = types.bool;
        default = false;
      };

      misc.enableVariableInspector = mkOption {
        title = "Enable the variable inspector";
        description = "This will show a summary of the currently defined variables in the UI.";
        type = types.bool;
        default = true;
      };
    };
  };

  config = mkIf config.kernels.R.enable {
    builtKernels.R = config.pkgs.callPackage ./. {
      R = config.pkgs.R;
      settings = config.kernels.R;
      settingsSchema = nixosOptionsToSettingsSchema { componentsToDrop = 2; } options.kernels.R;
    };
  };
}
