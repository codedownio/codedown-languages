{ basedpyright
, callPackage
, lib
, pyrefly
, pyright
, ruff
, symlinkJoin

, python3

, name

, settings
, settingsSchema
, subPackageSettingsSchema
}:

with { inherit (settings) packages; };
with { inherit (settings.interface) attrs extensions; };

let
  common = callPackage ../common.nix {};

  hasPythonLspServer = python: (lib.hasAttr "python-lsp-server" python.pkgs) && (lib.versionAtLeast python.pythonVersion "3.7");
  hasPythonLanguageServer = python: lib.hasAttr "python-language-server" python.pkgs;

  displayName = name + " " +  python3.version;
  kernelName = "python3";

  packageOptionsBase = python3.pkgs;
  packageSearch = common.searcher packageOptionsBase;

  # For makeEnvironment.nix's chooseMeta lookup: lazily add settingsSchema to packages
  # that have optional-dependencies, so the UI knows extras are available.
  # Nix's laziness means only actually-accessed packages get evaluated.
  packageOptions = lib.mapAttrs (_name: pkg:
    if (builtins.tryEval (pkg ? optional-dependencies && pkg.optional-dependencies != {})).value or false
    then pkg // { inherit subPackageSettingsSchema; settingsSchema = subPackageSettingsSchema; }
    else pkg
  ) packageOptionsBase;

  # Packages a package needs at runtime without declaring them
  companionPackages = {
    # plotly's mime type renderer refuses to run without nbformat, but plotly doesn't depend on it:
    # https://github.com/plotly/plotly.py/issues/4512
    # https://github.com/plotly/plotly.py/blob/1a2065a6ac1eabf8c3125bcb735fbc04d7cd8441/plotly/io/_renderers.py#L414-L417
    plotly = ["nbformat"];
  };

  resolvePackage = p:
    let
      pname = common.packageName p;
      basePkg = builtins.getAttr pname packageOptionsBase;
      extras = if lib.isAttrs p then (p.extras or []) else [];
      extraPkgs = lib.concatMap (extra:
        basePkg.optional-dependencies.${extra} or []
      ) extras;
      companionPkgs = map (n: builtins.getAttr n packageOptionsBase) (companionPackages.${pname} or []);
    in [basePkg] ++ extraPkgs ++ companionPkgs;

  allPackages =
    [packageOptionsBase.ipykernel packageOptionsBase.ipywidgets packageOptionsBase.debugpy]
    ++ lib.concatMap resolvePackage packages
  ;

  pythonWithPackages = f: python3.withPackages (_: allPackages ++ f packageOptions);

  languageServers =
    []
    ++ lib.optionals settings.lsp.jedi.enable [(callPackage ./language_servers/language_server_jedi/config.nix { inherit pythonWithPackages kernelName attrs; })]
    ++ lib.optionals settings.lsp.pyright.enable [(callPackage ./language_servers/language_server_pyright/config.nix { inherit pythonWithPackages kernelName attrs; settings = settings.lsp.pyright; })]
    ++ lib.optionals settings.lsp.basedpyright.enable [(callPackage ./language_servers/language_server_basedpyright/config.nix { inherit pythonWithPackages kernelName attrs; settings = settings.lsp.basedpyright; })]
    ++ lib.optionals settings.lsp.pyrefly.enable [(callPackage ./language_servers/language_server_pyrefly/config.nix { inherit pythonWithPackages kernelName attrs; settings = settings.lsp.pyrefly; })]
    ++ lib.optionals settings.lsp.ruff.enable [(callPackage ./language_servers/language_server_ruff/config.nix { inherit kernelName attrs; })]
    ++ lib.optionals settings.lsp.pylint.enable [(callPackage ./language_servers/language_server_pylint/config.nix { inherit pythonWithPackages kernelName attrs; })]
    ++ lib.optionals settings.lsp.flake8.enable [(callPackage ./language_servers/language_server_flake8/config.nix { inherit pythonWithPackages kernelName attrs; })]
    ++ lib.optionals settings.lsp.pycodestyle.enable [(callPackage ./language_servers/language_server_pycodestyle/config.nix { inherit pythonWithPackages kernelName attrs; })]
    ++ lib.optionals settings.lsp.microsoft.enable [(callPackage ./language_servers/language_server_microsoft/config.nix { inherit pythonWithPackages kernelName attrs; })]
    ++ lib.optionals (settings.lsp.python-lsp-server.enable && (hasPythonLspServer (pythonWithPackages (_ps: [])))) [(callPackage ./language_servers/language_server_pythonlsp/config.nix { inherit pythonWithPackages kernelName attrs; settings = settings.lsp.python-lsp-server; })]
    ++ lib.optionals (settings.lsp.python-language-server.enable && (hasPythonLanguageServer (pythonWithPackages (_ps: [])))) [(callPackage ./language_servers/language_server_palantir/config.nix { inherit pythonWithPackages kernelName attrs; })]
  ;

  pythonToUse = python3.withPackages (_: allPackages);

  repls = {
    ipython = {
      display_name = "IPython " + pythonToUse.pkgs.ipython.version;
      attr = "ipython";
      args = ["${pythonToUse}/bin/ipython"];
      icon = ./python-logo-64x64.png;
      iconMonochrome = ./python-monochrome.svg;
    };
  };


in

symlinkJoin {
  name = kernelName;

  paths = [
    (callPackage ./kernel.nix {
      python = pythonToUse;
      inherit displayName kernelName attrs extensions repls;
      enableVariableInspector = settings.misc.enableVariableInspector;
    })

    pythonToUse
    packageOptions.ipython
  ]
  ++ languageServers
  ;

  passthru = {
    meta = python3.meta // {
      baseName = kernelName;
      inherit displayName settingsSchema;
      version = python3.version;
      icon = ./python-logo-64x64.png;
      iconMonochrome = ./python-monochrome.svg;
      hasPackages = packageOptions != {};
      # Supports the Jupyter debugger protocol (debugpy). Drives the breakpoint gutter in the UI.
      hasDebugger = true;
    };
    inherit packageOptions packageSearch;
    versions = {
      python = python3.version;
      jedi-language-server = python3.pkgs.jedi-language-server.version;
      pyright = pyright.version;
      basedpyright = basedpyright.version;
      pyrefly = pyrefly.version;
      ruff = ruff.version;
      pylint = python3.pkgs.pylint.version;
      flake8 = python3.pkgs.flake8.version;
      pycodestyle = python3.pkgs.pycodestyle.version;
    }
    // lib.optionalAttrs (hasPythonLspServer python3) { python-lsp-server = python3.pkgs.python-lsp-server.version; }
    ;
    inherit settingsSchema settings;
    inherit repls;
    modes = {
      inherit attrs extensions;
      code_mirror_mode = "python";
    };
    languageServerNames = map (x: x.languageServerName) languageServers;
    formatters = lib.concatMap (x: x.formatters or []) languageServers;
  };
}
