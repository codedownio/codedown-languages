{ config, lib, ... }:

with lib;

let
  cfg = config.environment.grammarChecker;

  spellchecker = config.environment.spellchecker;

in

{
  options = {
    environment.grammarChecker = {
      enable = mkOption {
        type = types.bool;
        title = "Grammar checker";
        description = "Check grammar in Markdown and Typst with Harper.";
        default = true;
      };
    };
  };

  config = mkIf cfg.enable {
    builtLanguageServers.harper = config.pkgs.callPackage ./. {
      spellCheckMarkdown = !(spellchecker.enable && spellchecker.markdown.enable);
      spellCheckTypst = !(spellchecker.enable && spellchecker.typst.enable);
    };
  };
}
