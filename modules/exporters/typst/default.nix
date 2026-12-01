{ callPackage
, lib
, pandoc
, runCommand
, runtimeShell
, symlinkJoin
, typst

, settings
, settingsSchema
}:

with { inherit (settings) packages; };
with { inherit (settings.interface) attrs extensions; };

let
  kernelName = "typst";

  common = callPackage ../../kernels/common.nix {};

  # The @local package providing CodeDown's Typst prelude (#codedown, #codedown_annotation). Both the
  # export compile and tinymist are pointed at this dir with `--package-path`, so documents just
  # `#import "@local/codedown:0.1.0": *` rather than defining the helpers inline. Note the layout the
  # flag expects: <package-path>/<namespace>/<name>/<version>/ (here local/codedown/0.1.0).
  codedownPackageVersion = "0.1.0";
  codedownPackagePath = runCommand "codedown-typst-package" {} ''
    dir="$out/local/codedown/${codedownPackageVersion}"
    mkdir -p "$dir"
    cp ${./codedown-lib/typst.toml} "$dir/typst.toml"
    cp ${./codedown-lib/lib.typ} "$dir/lib.typ"
  '';

  typstToUse = typst.withPackages (ps: (map (x: ps.${x}) packages));

  exportServer = callPackage ../lsp-export-server {};
  exportServerVersion = import ../lsp-export-server/version.nix;
  # PNG resolution, which typst-locate's answers for a PNG are in
  ppi = 144;

  typstRender = callPackage ./typst-render.nix { inherit typstToUse codedownPackagePath ppi; };

  # Each query compiles the document again, so it must be the Typst that typst-render runs
  typstLocateRelease = callPackage ./typst-locate/typst-locate.nix {};
  typstLocate = runCommand "typst-locate" {} ''
    built=$(${typstLocateRelease}/bin/typst-locate --typst-version)
    [ "$built" = "${typst.version}" ] || {
      echo "typst-locate is built against Typst $built, not ${typst.version}" >&2
      exit 1
    }
    mkdir -p $out/bin
    cat > $out/bin/typst-locate <<EOF
    #!${runtimeShell}
    exec ${typstLocateRelease}/bin/typst-locate --package-path ${codedownPackagePath} --package-cache-path ${typstToUse}/lib/typst/packages --ppi ${toString ppi} "\$@"
    EOF
    chmod +x $out/bin/typst-locate
  '';

  # The export server rendering through typst-render. `serve` is the language server behind live
  # exports; `render` compiles a file once (the exporter test uses it). Typst has no settle pass.
  wrapper = common.writeShellScriptBinWithAttrs {} "typst-export-server" ''
    exec ${exportServer}/bin/lsp-export-server "$@" --render ${typstRender}/bin/typst-render --locate ${typstLocate}/bin/typst-locate
  '';

  languageServers = [
    (callPackage ./language_server_export {
      inherit wrapper;
      version = exportServerVersion;
    })
  ] ++ lib.optionals settings.lsp.tinymist.enable
    [(callPackage ./language_server_tinymist {
      inherit kernelName typstToUse codedownPackagePath;
      settings = settings.lsp.tinymist;
    })];

  packageOptions = typst.packages;
  packageSearch = common.searcher packageOptions;

  icon = ./typst.png;
  iconMonochrome = ./typst.svg;

  # Live exports run on the typst-export-server language server; the args are the one-shot form of
  # the same render
  mkTypstExporter = display_name: extension: {
    name = "codedown-exporter-typst-${extension}";
    inherit display_name;
    group = "Typst";
    inherit extension;
    inherit icon;
    icon_monochrome = iconMonochrome;
    args = ["${wrapper}/bin/typst-export-server" "render"];
    input_extensions = ["typ"];
    pandoc = "${pandoc}/bin/pandoc";
    kind = { tag = "render_server"; server = "typst-export-server"; };
  };

  # Live preview exporter. Instead of running a command, the runner attaches a tinymist
  # preview to the document's (already-running) tinymist LSP and relays its data-plane to
  # the browser (see the tinymist_preview kind). So it has no args, and is only
  # offered when the tinymist language server is enabled.
  typstPreviewExporter = {
    name = "codedown-exporter-typst-preview";
    display_name = "Live Preview";
    group = "Typst";
    extension = "pdf";   # sentinel; preview renders in-browser and produces no output file
    inherit icon;
    icon_monochrome = iconMonochrome;
    args = [];
    input_extensions = ["typ"];
    kind = { tag = "tinymist_preview"; };
  };

in

symlinkJoin {
  name = "codedown-exporter-typst";
  paths = [
    (callPackage ./kernel.nix { inherit attrs extensions typstToUse; })
    wrapper
  ]
  ++ languageServers
  ;

  passthru = {
    meta = {
      name = "codedown-exporter-typst";
      displayName = "Typst Exporter ${typst.version}";
      description = "Exporters using Typst.";

      # To separate these out in search results
      category = "Exporters";

      inherit icon iconMonochrome;

      # Live Preview first (when tinymist is enabled) so it's the leading Typst option.
      exporterInfos = lib.optionals settings.lsp.tinymist.enable (
        [ typstPreviewExporter ]
        ++ [
          (mkTypstExporter "PDF (.pdf)" "pdf")
          (mkTypstExporter "PNG (.png)" "png")
          (mkTypstExporter "SVG (.svg)" "svg")
          (mkTypstExporter "HTML (.html)" "html")
        ]
      );

      hasPackages = packageOptions != {};
    };

    versions = {
      typst = typst.version;
      lsp-export-server = exportServerVersion;
    };

    inherit packageOptions packageSearch;

    inherit settingsSchema settings;

    modes = {
      inherit attrs extensions;
      code_mirror_mode = "typst";
    };

    languageServerNames = map (x: x.languageServerName) languageServers;
    formatters = lib.concatMap (x: x.formatters or []) languageServers;
  };
}
