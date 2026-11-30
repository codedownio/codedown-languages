{ fetchzip
, stdenv
}:

# The prebuilt binary from the GitHub release (codedownio/typst-locate); typst-locate-update.sh
# regenerates the hashes for a new typst-locate-version.nix.
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "typst-locate-0.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.0/typst-locate-0.1.0-aarch64-linux.tar.gz";
    hash = "sha256-Yqz7OmdiQD55xmYcn6HPHjvqPkIAS59x5fK/0LSk6iM=";
  };
  "x86_64-linux" = fetchzip {
    name = "typst-locate-0.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.0/typst-locate-0.1.0-x86_64-linux.tar.gz";
    hash = "sha256-03pgzkyRszfo4eoswUzGnQ/hMCLsmIJi3ycOC9HUccM=";
  };
  "x86_64-darwin" = fetchzip {
    name = "typst-locate-0.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.0/typst-locate-0.1.0-x86_64-darwin.tar.gz";
    hash = "sha256-JEIhx4XFkSptSeURJLiY7CHVw4KYrNOtiDH/iK7ReyA=";
  };
  "aarch64-darwin" = fetchzip {
    name = "typst-locate-0.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.0/typst-locate-0.1.0-aarch64-darwin.tar.gz";
    hash = "sha256-+vwwgE+YAkPihSsASPD3jbMFqID6WpTuMWlLsdtsqe4=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
