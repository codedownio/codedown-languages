{ fetchzip
, stdenv
}:

# The prebuilt binary from the GitHub release (codedownio/lsp-export-server); lsp-export-server-update.sh
# regenerates the hashes for a new lsp-export-server-version.nix.
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "lsp-export-server-0.1.3.0";
    stripRoot = false;
    url = "https://github.com/codedownio/lsp-export-server/releases/download/v0.1.3.0/lsp-export-server-0.1.3.0-aarch64-linux.tar.gz";
    hash = "sha256-9K/7gejmC90POCrL20HtwmJMwWcF0ufh7hZWbid4L6Y=";
  };
  "x86_64-linux" = fetchzip {
    name = "lsp-export-server-0.1.3.0";
    stripRoot = false;
    url = "https://github.com/codedownio/lsp-export-server/releases/download/v0.1.3.0/lsp-export-server-0.1.3.0-x86_64-linux.tar.gz";
    hash = "sha256-48PUDe9Vs5Gx/cJCvtB3ywdYX54VDe4D1Fup/uZHHSY=";
  };
  "x86_64-darwin" = fetchzip {
    name = "lsp-export-server-0.1.3.0";
    stripRoot = false;
    url = "https://github.com/codedownio/lsp-export-server/releases/download/v0.1.3.0/lsp-export-server-0.1.3.0-x86_64-darwin.tar.gz";
    hash = "sha256-LEI4HAoNvEQ8UVSSugPnf+kwa7DqkE4to501u19qh5M=";
  };
  "aarch64-darwin" = fetchzip {
    name = "lsp-export-server-0.1.3.0";
    stripRoot = false;
    url = "https://github.com/codedownio/lsp-export-server/releases/download/v0.1.3.0/lsp-export-server-0.1.3.0-aarch64-darwin.tar.gz";
    hash = "sha256-nI39zI8FLXRyyn8+yQy5SeQOxbSrh7p7EM56uwr26vw=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
