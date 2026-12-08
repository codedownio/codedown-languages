# Every scheme needs latexmk and cm-super; medium and full have both and are cached as-is
pkgs: scheme: {
  scheme-small = pkgs.texliveSmall.withPackages (ps: [ps.latexmk ps.cm-super]);
  scheme-medium = pkgs.texliveMedium;
  scheme-full = pkgs.texliveFull;
}.${scheme}
