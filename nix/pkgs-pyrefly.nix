# A nixos-26.11 revision, for Pyrefly 1.4.1 from the binary cache
{ system
, fetchFromGitHub ? null
, fallback
}:

let
  rev = "3fa8acbc070dd90e4fca0ddf94ed5d7a891c889b";
  src = if fetchFromGitHub != null
    then fetchFromGitHub {
      owner = "NixOS";
      repo = "nixpkgs";
      inherit rev;
      hash = "sha256-ktTR7WJl5cgkvMsqlU7QSa49E9jg8R6MwjbjVrbWNc4=";
    }
    else builtins.fetchTarball {
      url = "https://github.com/NixOS/nixpkgs/archive/${rev}.tar.gz";
      sha256 = "1kimssv5dqrnqa61xwg0v09kvbj9s179aanbphjcirb5cbnx3m4j";
    };

in

# nixpkgs 26.11 dropped x86_64-darwin
if system == "x86_64-darwin" then fallback else import src { inherit system; }
