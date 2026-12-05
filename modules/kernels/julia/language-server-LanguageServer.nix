{ lib
, callPackage
, runCommand

, attrs
, juliaWithPackages
, kernelName
, settings
}:

let
  common = callPackage ../common.nix {};

  # juliaIndices = callPackage ./julia-modules/indexing { inherit julia; };

  indexResults = runCommand "julia-symbols" {
    JULIA_DEPOT_PATH="${juliaWithPackages.projectAndDepot}/depot";
    nativeBuildInputs = [juliaWithPackages];
  } ''
    mkdir ./tmp_depot
    export JULIA_DEPOT_PATH="$(pwd)/tmp_depot":$JULIA_DEPOT_PATH

    project="${juliaWithPackages.projectAndDepot}/project"

    # Index from a writable copy of JuliaWorkspaces, whose indexer loads each package with
    # `import`. That only reaches the project's direct dependencies, so it would skip transitive
    # ones nothing has loaded yet (Plots loads LaTeXStrings lazily, for one).
    jwDir=$(julia --project="$project" -e 'print(dirname(dirname(Base.locate_package(Base.PkgId(Base.UUID("e554591c-7f10-434f-9f27-2097f62a04fd"), "JuliaWorkspaces")))))')
    cp -r "$jwDir" ./jw
    chmod -R u+w ./jw
    substituteInPlace ./jw/shared/symbolserver/utils.jl \
      --replace-fail 'Core.eval(loadingbay, (:(import $(Symbol(pe_name)))))' \
                     'Core.eval(loadingbay, :($(Symbol(pe_name)) = $(Base.require(pid))))'

    mkdir -p $out
    julia --project="$project" -e '
      include("./jw/juliadynamicanalysisprocess/JuliaDynamicAnalysisProcess/src/symbolserver.jl")
      SymbolServer.get_store(ARGS[1], nothing)
    ' $out

    [ -n "$(find $out -name '*.jstore' -print -quit)" ] || { echo "No symbol caches were written" >&2; exit 1; }

    # A tombstone marks a package that couldn't be indexed, and expires after a week, when the
    # server would try to index it into this read-only path. Date them in the year 3000.
    find $out -name '*.tombstone' -exec sed -i 's/^timestamp = .*/timestamp = 32503680000/' {} +
  '';

  languageServerName = "LanguageServer";

  passthru = {
    inherit languageServerName;
    # LanguageServer.jl formats with JuliaFormatter, which comes in as one of its
    # dependencies. A JuliaFormat.toml in the workspace configures it, or switches to Runic.
    formatters = ["JuliaFormatter"];
  };

in

common.writeTextDirWithMetaAndPassthru juliaWithPackages.meta passthru "lib/codedown/language-servers/julia-LanguageServerJl.yaml" (lib.generators.toYAML {} [{
  name = languageServerName;
  display_name = "LanguageServer.jl";
  description = "An implementation of the Microsoft Language Server Protocol for the Julia language";
  icon = ./julia-logo-64x64.png;
  icon_monochrome = ./julia-monochrome.svg;
  extensions = ["jl"];
  notebook_suffix = ".jl";
  kernel_name = kernelName;
  attrs = attrs;

  type = "stream";
  args = [
    "${juliaWithPackages}/bin/julia"
    "--startup-file=no"
    "--history-file=no"
    "--project=${juliaWithPackages.projectAndDepot}/project"
    "-e"

    ''using LanguageServer;
      server = LanguageServer.LanguageServerInstance(
        stdin,
        stdout,
        "${juliaWithPackages.projectAndDepot}/project",
        nothing,
        ${if settings.index then ''"${indexResults}"'' else "nothing"}
      );
      run(server);
    ''
  ];
  env = {
    "JULIA_DEPOT_PATH" = "/home/.julia";
  } // (lib.optionalAttrs settings.debug {
    "JULIA_DEBUG" = "LanguageServer";
  });

  # Necessary because LanguageServer.jl cares about this value
  # (does different things if it's in ["markdown", "juliamarkdown"])
  language_id = "julia";
}])
