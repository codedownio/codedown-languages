{ config, options, lib, nixosOptionsToSettingsSchema, boilerplate, ... }:

with lib;

{
  options = {
    kernels.go = {
      enable = mkOption {
        title = "Enable Go kernel";
        type = types.bool;
        default = false;
        visible = false;
      };

      packages = mkOption {
        title = "List of packages";
        type = types.listOf types.str;
        default = [];
        visible = false;
      };

      goPackage = mkOption {
        title = "Go version";
        type = types.enum ["go" "go_1_26" "go_1_27"];
        default = "go";
      };

      interface.attrs = mkOption {
        title = boilerplate.attrsTitle;
        description = boilerplate.attrsDescription;
        type = types.listOf types.str;
        default = ["go"];
      };
      interface.extensions = mkOption {
        title = boilerplate.extensionsTitle;
        description = boilerplate.extensionsDescription;
        type = types.listOf types.str;
        default = ["go"];
      };

      lsp.gopls.enable = mkOption {
        title = "Enable gopls language server";
        type = types.bool;
        default = true;
      };
      lsp.gopls.formatter = mkOption {
        title = "Go formatter";
        description = "Which formatter gopls uses.";
        type = types.enum ["gofmt" "gofumpt"];
        default = "gofmt";
      };
      lsp.gopls.staticcheck = mkOption {
        title = "Gopls: all staticcheck analyzers";
        description = "Run every staticcheck analyzer, not just the subset gopls enables by default.";
        type = types.bool;
        default = false;
      };
      lsp.gopls.debug = mkOption {
        title = "Gopls: enable debug output";
        type = types.bool;
        default = false;
      };
      lsp.gopls.super-debug = mkOption {
        title = "Gopls: enable verbose debug output";
        type = types.bool;
        default = false;
      };

      go.gocache = mkOption {
        title = "Value of GOCACHE environment variable";
        type = types.str;
        default = "/home/.gocache";
      };
    };
  };

  config = mkIf config.kernels.go.enable {
    builtKernels.go = config.pkgs.callPackage ./. {
      go = getAttr config.kernels.go.goPackage config.pkgs;

      settings = config.kernels.go;
      settingsSchema = nixosOptionsToSettingsSchema { componentsToDrop = 2; } options.kernels.go;
    };
  };
}
