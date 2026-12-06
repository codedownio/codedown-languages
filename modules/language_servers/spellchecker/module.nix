{ config, lib, ... }:

with lib;

let
  pkgsToUse = config.pkgs;

  cfg = config.environment.spellchecker;

  # These options used to live under language-servers.spellchecker, back when the spellchecker
  # was a package you added to the environment. Keep the old paths working.
  renamed = path: mkRenamedOptionModule (["language-servers" "spellchecker"] ++ path) (["environment" "spellchecker"] ++ path);

in

{
  imports = [
    (renamed ["enable"])
    (renamed ["markdown" "enable"])
    (renamed ["typst" "enable"])
    (renamed ["typst" "checkLineComments"])
    (renamed ["typst" "checkBlockComments"])
  ];

  options = {
    environment.spellchecker = {
      enable = mkOption {
        type = types.bool;
        title = "Spellchecker";
        description = "Check spelling in Markdown and Typst.";
        default = true;
        visible = false;
      };

      markdown.enable = mkOption {
        type = types.bool;
        title = "Spellcheck Markdown";
        description = "Check spelling in Markdown files and notebooks (.md, .ipynb).";
        default = true;
      };

      typst.enable = mkOption {
        type = types.bool;
        title = "Spellcheck Typst";
        description = "Check spelling in Typst files (.typ).";
        default = true;
      };

      typst.checkLineComments = mkOption {
        type = types.bool;
        title = "Include line comments";
        description = "Also check the prose inside Typst line comments (// ...).";
        default = false;
      };

      typst.checkBlockComments = mkOption {
        type = types.bool;
        title = "Include block comments";
        description = "Also check the prose inside Typst block comments (/* ... */).";
        default = false;
      };
    };
  };

  config = mkIf cfg.enable {
    builtLanguageServers.spellchecker =
      let
        markdown = pkgsToUse.callPackage ../markdown-spellcheck-lsp {};
        typst = pkgsToUse.callPackage ../typst-spellcheck-lsp {
          settings = cfg.typst;
        };

        parts = (optional cfg.markdown.enable markdown)
             ++ (optional cfg.typst.enable typst);
      in
        pkgsToUse.symlinkJoin {
          name = "codedown-spellchecker";
          paths = parts;
          meta = markdown.meta;
          passthru = {
            languageServerNames = concatMap (p: p.languageServerNames) parts;
          };
        };
  };
}
