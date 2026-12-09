{ fetchzip
, stdenv
}:

# Fetch a static binary from GitHub releases
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "go-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/go-notebook-language-server/releases/download/v0.1.8.0/go-notebook-language-server-0.1.8.0-aarch64-linux.tar.gz";
    hash = "sha256-+XEylbSuhGJKg/u+hvQBmCzioxoIpY6UzFd+Vs1aPFk=";
  };
  "x86_64-linux" = fetchzip {
    name = "go-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/go-notebook-language-server/releases/download/v0.1.8.0/go-notebook-language-server-0.1.8.0-x86_64-linux.tar.gz";
    hash = "sha256-E14ZNKWx6g3zqit3EqrYs0vY/i37OBgt0LsO9R1ZA4A=";
  };
  "x86_64-darwin" = fetchzip {
    name = "go-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/go-notebook-language-server/releases/download/v0.1.8.0/go-notebook-language-server-0.1.8.0-x86_64-darwin.tar.gz";
    hash = "sha256-VbScUu/B72PczOu3R3W02e+jSBAcn9Bn/N5DelhAfDQ=";
  };
  "aarch64-darwin" = fetchzip {
    name = "go-notebook-language-server-0.1.8.0";
    stripRoot = false;
    url = "https://github.com/codedownio/go-notebook-language-server/releases/download/v0.1.8.0/go-notebook-language-server-0.1.8.0-aarch64-darwin.tar.gz";
    hash = "sha256-SCUaHnb7r3R1iLSJ7snYcL+/EdmpYeRsENSOuZiQfZI=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
