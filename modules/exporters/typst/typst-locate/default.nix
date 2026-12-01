{ fetchzip
, stdenv
}:

# The prebuilt binary from the GitHub release (codedownio/typst-locate); update.sh
# regenerates the hashes for a new version.nix.
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "typst-locate-0.1.1";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.1/typst-locate-0.1.1-aarch64-linux.tar.gz";
    hash = "sha256-ciwQsNsPt3KW9rf0Z71yF0MmpKsn6wkAtbeWc7vBvX4=";
  };
  "x86_64-linux" = fetchzip {
    name = "typst-locate-0.1.1";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.1/typst-locate-0.1.1-x86_64-linux.tar.gz";
    hash = "sha256-rsgkrvwTH/DG70pF9P6BwCEzyBxqC+Ea8XBr46Nt/UA=";
  };
  "x86_64-darwin" = fetchzip {
    name = "typst-locate-0.1.1";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.1/typst-locate-0.1.1-x86_64-darwin.tar.gz";
    hash = "sha256-sl+lNjKKXvKJi1kiBRlLd1A/D1CNjNegaF1B/6IjT10=";
  };
  "aarch64-darwin" = fetchzip {
    name = "typst-locate-0.1.1";
    stripRoot = false;
    url = "https://github.com/codedownio/typst-locate/releases/download/v0.1.1/typst-locate-0.1.1-aarch64-darwin.tar.gz";
    hash = "sha256-u2jBkWLMRwVo7bFlvHKeGHgraSET3CP6jzYwqnYoook=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
