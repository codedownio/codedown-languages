{ fetchzip
, stdenv
}:

# Fetch a static binary from GitHub releases
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "cpp-notebook-language-server-0.3.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.1.0/cpp-notebook-language-server-0.3.1.0-aarch64-linux.tar.gz";
    hash = "sha256-NUskTbkrOxELl2zLL+imGplsYnnFaVZFCDtEebe8RF0=";
  };
  "x86_64-linux" = fetchzip {
    name = "cpp-notebook-language-server-0.3.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.1.0/cpp-notebook-language-server-0.3.1.0-x86_64-linux.tar.gz";
    hash = "sha256-u0rdbbt90JxRk7hIgVr5U5de9R9j15G3OV9hrIqG9Qo=";
  };
  "x86_64-darwin" = fetchzip {
    name = "cpp-notebook-language-server-0.3.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.1.0/cpp-notebook-language-server-0.3.1.0-x86_64-darwin.tar.gz";
    hash = "sha256-Ok2dBUXN3hRzU/gv7WkjyuGA1/+xhyRyrn9Yayf6HpU=";
  };
  "aarch64-darwin" = fetchzip {
    name = "cpp-notebook-language-server-0.3.1.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.1.0/cpp-notebook-language-server-0.3.1.0-aarch64-darwin.tar.gz";
    hash = "sha256-YYeDevrjq+oP4EPnolwon/FsLtM2mRAoV4bQGyZrSpQ=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
