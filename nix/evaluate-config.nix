{ lib
, pkgsStable
# , pkgsMaster

, extraSpecialArgs ? {}
}:

config:

let
  extendedLib = import ./extended-lib.nix { inherit lib; };

in

extendedLib.evalModules {
  specialArgs = {
    lib = extendedLib;

    nixosOptionsToSettingsSchema = pkgsStable.callPackage ./nixos-options-to-settings-schema.nix {};
    boilerplate = {
      attrsTitle = "Notebook attributes";
      attrsDescription = "Notebook cells that have these attributes will match this kernel, allowing it to run the code.";

      extensionsTitle = "File extensions";
      extensionsDescription = "Files with these extensions will match against this kernel, allowing you to run the code as if it were a Jupyter cell.";
    };
  } // extraSpecialArgs;
  modules = [
    ../modules/base.nix

    ../modules/environment/module.nix

    ../modules/exporters/nbconvert/module.nix
    ../modules/exporters/pandoc/module.nix
    ../modules/exporters/latex/module.nix
    ../modules/exporters/typst/module.nix

    ../modules/kernels/bash/module.nix
    ../modules/kernels/clojure/module.nix
    ../modules/kernels/coq/module.nix
    ../modules/kernels/cpp/module.nix
    ../modules/kernels/go/module.nix
    ../modules/kernels/haskell/module.nix
    ../modules/kernels/java/module.nix
    ../modules/kernels/javascript/module.nix
    ../modules/kernels/julia/module.nix
    ../modules/kernels/lean4/module.nix
    ../modules/kernels/lua/module.nix
    ../modules/kernels/octave/module.nix
    ../modules/kernels/postgres/module.nix
    ../modules/kernels/python/module.nix
    ../modules/kernels/r/module.nix
    ../modules/kernels/ruby/module.nix
    ../modules/kernels/typescript/module.nix
    ../modules/kernels/rust/module.nix

    ../modules/language_servers/harper/module.nix
    ../modules/language_servers/spellchecker/module.nix

    ../modules/shells/bash/module.nix
    ../modules/shells/fish/module.nix
    ../modules/shells/zsh/module.nix

    ../modules/testing/builds-forever/module.nix
    ../modules/testing/builder-uid/module.nix

    {
      config = {
        pkgs = pkgsStable;
        # inherit pkgsMaster;
      };
    }
    {
      inherit config;
    }
  ];
}
