{ fetchzip
, stdenv
}:

# The prebuilt binary from the GitHub release (codedownio/typst-locate); update.sh
# regenerates the hashes for a new version.nix.
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "typst-locate-0.15.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.15.1.0/typst-locate-0.15.1.0-aarch64-linux.tar.gz";
    hash = "sha256-+0zjGqfCVzpLrufLQpCGdzSDGe2+AHLJaVXp/BD2aT8=";
  };
  "x86_64-linux" = fetchzip {
    name = "typst-locate-0.15.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.15.1.0/typst-locate-0.15.1.0-x86_64-linux.tar.gz";
    hash = "sha256-fIqywHlTebMbTryEtun9FdOw1ogACbgSvb4GVGclUNg=";
  };
  "x86_64-darwin" = fetchzip {
    name = "typst-locate-0.15.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.15.1.0/typst-locate-0.15.1.0-x86_64-darwin.tar.gz";
    hash = "sha256-bXcWtzxB2lTu813boPbWP+KUeQGbTxXmOmmOAWlb/wo=";
  };
  "aarch64-darwin" = fetchzip {
    name = "typst-locate-0.15.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.15.1.0/typst-locate-0.15.1.0-aarch64-darwin.tar.gz";
    hash = "sha256-HkOMmtTb8G7Naczsfekg7/YPJQ0oGj0kfuX7DWIMxlo=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
