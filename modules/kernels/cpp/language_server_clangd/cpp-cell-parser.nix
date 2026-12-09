{ cmake
, cpp-interop
, fetchFromGitHub
, lib
, llvmPackages_21
, makeWrapper
}:

let
  unwrapped = llvmPackages_21.stdenv.mkDerivation rec {
    pname = "cpp-cell-parser";
    version = import ./cnls-version.nix;

    src = fetchFromGitHub {
      owner = "codedownio";
      repo = "cpp-notebook-language-server";
      rev = "v${version}";
      # SOURCE_HASH: rewritten by ./cnls-update.sh, which looks for this comment.
      hash = "sha256-v7oSXHeSEU2QRWrS4A1RXXP/LBMJtTFUOru7eLEFRN4=";
    };

    sourceRoot = "${src.name}/cpp-cell-parser";

    nativeBuildInputs = [ cmake ];

    buildInputs = [ llvmPackages_21.llvm llvmPackages_21.clang-unwrapped ];

    meta = with lib; {
      description = "C++ cell parser for cpp-notebook-language-server, on clang's incremental parser";
      homepage = "https://github.com/codedownio/cpp-notebook-language-server";
      license = licenses.bsd3;
      platforms = platforms.unix;
      mainProgram = "cpp-cell-parser";
    };
  };

in

unwrapped.overrideAttrs (oldAttrs: {
  nativeBuildInputs = oldAttrs.nativeBuildInputs ++ [ makeWrapper ];

  # CppInterOp's interpreter flags: the resource dir and standard library include paths.
  flags = cpp-interop.interpreterArgs;

  fixupPhase = ''
    runHook preFixup

    wrapProgram $out/bin/cpp-cell-parser --add-flags "$flags"

    runHook postFixup
  '';

  passthru = (oldAttrs.passthru or { }) // {
    inherit unwrapped;
  };
})
