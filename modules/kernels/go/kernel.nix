{ lib
, callPackage
, fetchFromGitHub
, llvmPackages
, runCommand
, stdenv
, buildGoModule
, gophernotes

, go

, displayName
, attrs
, extensions
, version
}:

with lib;

let
  common = callPackage ../common.nix {};

  # Upstream master, whose gomacro handles the type aliases Go 1.27 always produces. Built with
  # the environment's Go, since gomacro loads packages it doesn't bundle as plugins built by that Go.
  gophernotesForGo = (gophernotes.override {
    buildGoModule = buildGoModule.override { inherit go; };
  }).overrideAttrs (_oldAttrs: {
    version = "0.7.5-unstable-2026-09-01";
    src = fetchFromGitHub {
      owner = "gopherdata";
      repo = "gophernotes";
      rev = "900c58c5edf8e30c5a0aa4946b13aa914215d36c";
      hash = "sha256-Vl0wtVkKfbXHj6OzYeslRmi1FaglzQG9yaZnVnNp2DY=";
    };
    # golang.org/x/tools from before Go 1.27 can't read 1.27's export data
    patches = [./gophernotes-x-tools.patch];
    vendorHash = "sha256-+tESU7ddxcVA0HGxtjYdLT5aDO01FWhdjbSpJwQhTy0=";
    # Without -trimpath, so the standard library it links matches the plugins' builds
    allowGoReference = true;
  });

  # Go's linker runs dsymutil on Darwin.
  dsymutil = runCommand "dsymutil" {} ''
    mkdir -p $out/bin
    ln -s ${llvmPackages.llvm}/bin/dsymutil $out/bin/dsymutil
  '';

  # The upstream tests give the kernel a fixed one second to come up on a ZMQ port, which isn't
  # long enough under the QEMU emulation our aarch64-linux builds run in; the connect fails with
  # ECONNREFUSED. The go suite covers the kernel anyway.
  gophernotes' = if stdenv.hostPlatform.system == "aarch64-linux"
                 then gophernotesForGo.overrideAttrs (_oldAttrs: { doCheck = false; })
                 else gophernotesForGo;

  argv = [
    "${gophernotes'}/bin/gophernotes"
    "{connection_file}"
  ];

  # Go has no standard REPL, so the kernel itself is the interactive interpreter.
  repls.console = common.jupyterConsoleRepl {
    inherit displayName;
    language = head attrs;
    inherit argv;
    icon = ./go-logo-64x64.png;
    iconMonochrome = ./go-monochrome.svg;
  };

in

(common.makeJupyterKernel {
  go = {
    inherit displayName;
    inherit argv;
    language = head attrs;
    logo32 = ./go-logo-32x32.png;
    logo64 = ./go-logo-64x64.png;
    # gomacro builds packages it doesn't bundle as plugins, which needs go and a C compiler.
    env = {
      PATH = lib.makeBinPath ([go stdenv.cc] ++ lib.optional stdenv.hostPlatform.isDarwin dsymutil);
    };
    metadata = {
      codedown = {
        inherit attrs extensions;

        language_version = version;

        repls = common.replsToMetadata "go" repls;

        priority = 1;
      };
    };
  };
}).overrideAttrs (old: {
  passthru = (old.passthru or {}) // { inherit repls; };
})
