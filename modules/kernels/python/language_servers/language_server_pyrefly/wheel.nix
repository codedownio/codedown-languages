{ lib
, stdenvNoCC
, fetchurl
, unzip
}:

let
  version = "1.4.1";

  # Static musl builds on Linux; the macOS ones link only system libraries
  wheels = {
    x86_64-linux = {
      url = "https://files.pythonhosted.org/packages/fe/02/3cf7cf460924951891fcbc491f0667c7940e14918ef87a51d9a852bd481a/pyrefly-1.4.1-py3-none-musllinux_1_2_x86_64.whl";
      sha256 = "c49122412a990469ee0a9e5a50dd38f6990e42f903b3cc0f7dcf0c7a84997c65";
    };
    aarch64-linux = {
      url = "https://files.pythonhosted.org/packages/e2/c8/8fd47bfa2e8ab300dcfd4f1d15ef6bd4ed6290ba082a98597d8e8bcd2153/pyrefly-1.4.1-py3-none-musllinux_1_2_aarch64.whl";
      sha256 = "6035b0ff640a8e7d751f31e520b3b0dc6bb42c76a57cd43819ca0e9354cd37fe";
    };
    x86_64-darwin = {
      url = "https://files.pythonhosted.org/packages/c5/a1/736ef07aa3c87e7db31d246024a98cb6fbf6d48e52784025758f19cca02d/pyrefly-1.4.1-py3-none-macosx_10_12_x86_64.whl";
      sha256 = "9c5a4a3f0ec00ae66a13f5741c355980685111b7008289c0b850e9be931aa3fa";
    };
    aarch64-darwin = {
      url = "https://files.pythonhosted.org/packages/0f/9a/0cc181ebbde26f63e96a61fcb4d6262342017cb83fa34f494a13134de6c5/pyrefly-1.4.1-py3-none-macosx_11_0_arm64.whl";
      sha256 = "eaba21336993765373e7e888de90f4d58214ce38994804eef902a6c8148df21f";
    };
  };

  system = stdenvNoCC.hostPlatform.system;

in

stdenvNoCC.mkDerivation {
  pname = "pyrefly";
  inherit version;

  src = fetchurl (wheels.${system} or (throw "No Pyrefly wheel for ${system}"));

  nativeBuildInputs = [ unzip ];

  unpackPhase = ''
    unzip -q $src
  '';

  installPhase = ''
    install -Dm755 pyrefly-${version}.data/scripts/pyrefly $out/bin/pyrefly
  '';

  dontFixup = true;

  meta = {
    description = "Fast type checker and IDE for Python";
    homepage = "https://pyrefly.org/";
    license = lib.licenses.mit;
    mainProgram = "pyrefly";
    platforms = builtins.attrNames wheels;
    sourceProvenance = [ lib.sourceTypes.binaryNativeCode ];
  };
}
