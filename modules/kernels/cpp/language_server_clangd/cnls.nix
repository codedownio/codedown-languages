{ fetchzip
, stdenv
}:

# Fetch a static binary from GitHub releases
{
  # HASHES_START
  "aarch64-linux" = fetchzip {
    name = "cpp-notebook-language-server-0.3.0.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.0.0/cpp-notebook-language-server-0.3.0.0-aarch64-linux.tar.gz";
    hash = "sha256-LpiuNlZCHkvjkEV7IFZYe6NG5PoiXvQjANY+xp4dkEg=";
  };
  "x86_64-linux" = fetchzip {
    name = "cpp-notebook-language-server-0.3.0.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.0.0/cpp-notebook-language-server-0.3.0.0-x86_64-linux.tar.gz";
    hash = "sha256-oIASEL5r4y0oj5IoiGnka7TFG6NcSRqTzhbJwGY+Uk4=";
  };
  "x86_64-darwin" = fetchzip {
    name = "cpp-notebook-language-server-0.3.0.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.0.0/cpp-notebook-language-server-0.3.0.0-x86_64-darwin.tar.gz";
    hash = "sha256-rBl4XNcuGkG411dbgFJF7MYJW1kFvLv9a6YjJc/cG0Q=";
  };
  "aarch64-darwin" = fetchzip {
    name = "cpp-notebook-language-server-0.3.0.0";
    stripRoot = false;
    url = "https://github.com/codedownio/cpp-notebook-language-server/releases/download/v0.3.0.0/cpp-notebook-language-server-0.3.0.0-aarch64-darwin.tar.gz";
    hash = "sha256-iafoRSoukCEyeDZx0bI3VNu/X+Dt593Jr0RVFHj9uAw=";
  };
  # HASHES_END
}.${stdenv.hostPlatform.system}
