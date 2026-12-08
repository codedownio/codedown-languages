{ lib
, callPackage
, coreutils
, writeTextDir

, rust
, rust-analyzer
, gcc

, cargoHome

, kernelName
, settings
}:

let
  # Seems good to always do this
  preIndex = true;

  common = callPackage ../../common.nix {};

  rnls = callPackage ./rnls.nix {};

  rustAnalyzerToUse = rust-analyzer.override {
    rustPlatform = rust.packages.stable.rustPlatform;
  };

  # cargo.sysroot below is a rustc wrapper with no libexec, so rust-analyzer's default lookup for
  # the proc-macro server finds nothing. Only the one rustc builds has the sysroot-abi feature;
  # rust-analyzer-unwrapped's own copy is built without it and refuses to start.
  procMacroServer = "${rust.packages.stable.rustc.unwrapped}/libexec/rust-analyzer-proc-macro-srv";

  sysrootCargoHome = writeTextDir "config.toml" ''
    [source.crates-io]
    replace-with = "vendored-sources"

    [source.vendored-sources]
    directory = "${rust.packages.stable.rustPlatform.importCargoLock {
                     lockFile = "${rust.packages.stable.rustPlatform.rustLibSrc}/Cargo.lock";
                  }}"

    [net]
    offline = true
  '';

  shadowDirTemplate = cargoHome;

  raw = false;

  languageServerName = "rust-analyzer${if raw then "-raw" else ""}";

  passthru = {
    inherit languageServerName;
    formatters = ["rustfmt"];
  };

  config = {
    name = languageServerName;
    version = rustAnalyzerToUse.version;
    display_name = "rust-analyzer";
    description = rustAnalyzerToUse.meta.description;
    icon = ./rust-analyzer-logo-64x64.png;
    icon_monochrome = ./rust-analyzer-logo-64x64-monochrome.png;
    extensions = ["rs" "rlib"];
    notebook_suffix = if raw then ".rs" else "";

    # Replace notebook end delimiters with semicolons. This will allow us to have cells that end with non-semicolon
    # expressions.
    # If the cell already has a semicolon, rust-analyzer will add a diagnostic complaining about the extra one.
    # But that's fine, because it will get untransformed out of existence.
    replace_end_delimiter_with = ";";

    kernel_name = kernelName;
    attrs = if raw then [] else ["rust"];
    type = "stream";
    args = if raw then [
      "${rustAnalyzerToUse}/bin/rust-analyzer"
    ] else ([
      "${rnls}/bin/rust-notebook-language-server"
      "--wrapped-server" "${rustAnalyzerToUse}/bin/rust-analyzer"
      "--shadow-dir-template" "${shadowDirTemplate}"
    ]
    ++ lib.optionals settings.debug ["--log-level" "debug"]
    );
    initialization_options = {
      "linkedProjects" = [];

      # Based on https://github.com/emacs-lsp/lsp-mode/blob/c8bbdb80ed2dbfdbf55b6c4058308dab092306b5/clients/lsp-rust.el#L734
      "diagnostics" = {
        "enable" = true;
        "enableExperimental" = false;
        "disabled" = [];
        "warningsAsHint" = [];
        "warningsAsInfo" = [];
      };
      # workspace_symbol_search_kind defaults to OnlyTypes, so a fuzzy query answers with
      # structs, enums and traits and silently drops functions and values. The picker reads
      # as a search over everything, so a query matching only a fn came back empty.
      "workspace" = {
        "symbol" = {
          "search" = {
            "kind" = "all_symbols";
          };
        };
      };
      "imports" = {
        "granularity" = {
          "enforce" = false;
          "group" = "crate";
        };
        "group" = true;
        "merge" = {
          "glob" = true;
        };
        "prefix" = "plain";
      };
      "lruCapacity" = null;
      "checkOnSave" = {
        "enable" = true;
        "command" = if settings.clippy then "clippy" else "check";
        "extraArgs" = [];
        "features" = [];
        "overrideCommand" = [];
      };
      "files" = {
        "exclude" = [];
        "watcher" = "client";
        "excludeDirs" = [];
      };
      "cargo" = {
        "allFeatures" = false;
        "noDefaultFeatures" = false;
        "features" = [];
        "target" = null;
        "runBuildScripts" = true;
        "loadOutDirsFromCheck" = true;
        "autoreload" = true;
        "useRustcWrapperForBuildScripts" = true;
        "unsetTest" = [];
        "sysroot" = "${rust.packages.stable.rustc}";
        "sysrootSrc" = "${rust.packages.stable.rustPlatform.rustLibSrc}";
      };
      "rustfmt" = {
        "extraArgs" = [];
        "overrideCommand" = [];
        "rangeFormatting" = {
          "enable" = false;
        };
      };
      "inlayHints" = {
        "bindingModeHints" = false;
        "chainingHints" = false;
        "closingBraceHints" = {
          "enable" = true;
          "minLines" = 25;
        };
        "closureReturnTypeHints" = false;
        "lifetimeElisionHints" = {
          "enable" = "never";
          "useParameterNames" = false;
        };
        "maxLength" = null;
        "parameterHints" = false;
        "reborrowHints" = "never";
        "renderColons" = true;
        "typeHints" = {
          "enable" = settings.typeHints;
          "hideClosureInitialization" = false;
          "hideNamedConstructor" = false;
        };
      };
      "completion" = {
        "addCallParenthesis" = true;
        "addCallArgumentSnippets" = true;
        "postfix" = {
          "enable" = true;
        };
        "autoimport" = {
          "enable" = true;
        };
        "autoself" = {
          "enable" = true;
        };
      };
      "callInfo" = {
        "full" = true;
      };
      "procMacro" = {
        "enable" = true;
        "server" = procMacroServer;
      };
      "rustcSource" = null;
      "highlighting" = {
        "strings" = true;
      };
      "experimental" = {
        "procAttrMacros" = true;
      };
    };
    env = {
      "PATH" = lib.makeBinPath ([
        coreutils
        rust.packages.stable.cargo
        # rust-analyzer shells out to rustfmt for textDocument/formatting, finding it on
        # PATH. Without this, formatting is advertised but every request fails.
        rust.packages.stable.rustfmt
        gcc.out
      ] ++ lib.optionals settings.clippy [rust.packages.stable.clippy]);

      # "RA_LOG" = "rust_analyzer=info";
    } // lib.optionalAttrs preIndex {
      "CARGO_HOME" = "${sysrootCargoHome}";
    };

    language_id = "rust";
  };

in

common.writeTextDirWithMetaAndPassthru rust-analyzer.meta passthru "lib/codedown/language-servers/rust-${kernelName}-rust-analyzer.yaml" (lib.generators.toYAML {} [
  config
])
