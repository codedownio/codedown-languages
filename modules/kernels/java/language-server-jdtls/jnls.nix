{ fetchzip
, stdenv
}:

# Static binaries from GitHub releases. ./jnls-update.sh rewrites these and java-parser.nix's
# source hash together.
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "java-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/java-notebook-language-server/releases/download/v0.1.8.0/java-notebook-language-server-0.1.8.0-aarch64-linux.tar.gz";
    hash = "sha256-KRpkHc2kraAFtRZHFzm09Hfu7058lc7MYUZeSvED1xY=";
  };
  "x86_64-linux" = fetchzip {
    name = "java-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/java-notebook-language-server/releases/download/v0.1.8.0/java-notebook-language-server-0.1.8.0-x86_64-linux.tar.gz";
    hash = "sha256-rxR/lDW3VVpOmA89y9qpRX0qg33Jr1mcGiPVU5pewv0=";
  };
  "x86_64-darwin" = fetchzip {
    name = "java-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/java-notebook-language-server/releases/download/v0.1.8.0/java-notebook-language-server-0.1.8.0-x86_64-darwin.tar.gz";
    hash = "sha256-G//BpYSlERmfQ8bkaOuLy7KEXhZczaJaRU0fhW9A1HA=";
  };
  "aarch64-darwin" = fetchzip {
    name = "java-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/java-notebook-language-server/releases/download/v0.1.8.0/java-notebook-language-server-0.1.8.0-aarch64-darwin.tar.gz";
    hash = "sha256-BAJ+CPHpmfzZRHZ/mI72JNMfTk+HHwJU7tkKoaqSbZY=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
