{ lib
, stdenv
, fetchFromGitHub

, cmake
, cppzmq
, libuuid
, lua
, nlohmann_json
, openssl
, xeus
, xeus-zmq
, xtl
, zeromq
}:

# Pinned to 0.10.1: later releases need xeus 6.2, and nixpkgs has 6.1.
stdenv.mkDerivation rec {
  pname = "xeus-lua";
  version = "0.10.1";

  src = fetchFromGitHub {
    owner = "jupyter-xeus";
    repo = "xeus-lua";
    tag = version;
    hash = "sha256-ycsLAROg5Qv4Y4vLUuDjHN9//Esyyl1vRYhh5pIzrDQ=";
  };

  patches = [
    # 0.12.0's fix for a cell's last line not seeing the cell's locals.
    ./xeus-lua-cell-locals.patch
  ];

  nativeBuildInputs = [cmake];

  buildInputs = [
    cppzmq
    libuuid
    lua
    nlohmann_json
    openssl
    xeus
    xeus-zmq
    xtl
    zeromq
  ];

  cmakeFlags = [
    # xwidgets and xcanvas aren't in nixpkgs.
    (lib.cmakeBool "XLUA_WITH_XWIDGETS" false)
    (lib.cmakeBool "XLUA_WITH_XCANVAS" false)
    (lib.cmakeBool "XEUS_LUA_USE_LUAJIT" false)
  ];

  meta = {
    description = "Jupyter kernel for the Lua programming language";
    homepage = "https://github.com/jupyter-xeus/xeus-lua";
    license = lib.licenses.bsd3;
    platforms = lib.platforms.unix;
    mainProgram = "xlua";
  };
}
