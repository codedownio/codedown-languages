{ gnused
, lib
, linkFarm
, nix
, nodejs
, runCommand
, sqlite
, stdenv
, writeShellScript
, writeText

# Either the package set to index...
, packages ? null
# ...or a Nixpkgs to index while building, as { path, system, allowUnfree, allowInsecure }.
# Walking all of Nixpkgs takes minutes and gigabytes, which this keeps out of evaluation.
, nixpkgs ? null

, attrPrefix ? ""

, packageMustBeDerivation ? true
, packageMustHaveName ? true
}:

let
  entriesFiles = {
    entries = ./entries.nix;
    chooseMeta = ../../../nix/choose-meta.nix;
    lexicographyVersionNumber = ../../../nix/lexicography-version-number.nix;
  };

  walk = import entriesFiles.entries {
    inherit lib;
    chooseMeta = import entriesFiles.chooseMeta { inherit lib; };
    lexicographyVersionNumber' = import entriesFiles.lexicographyVersionNumber { inherit lib; };
  } {
    inherit packages attrPrefix packageMustBeDerivation packageMustHaveName;
  };

  # Icons stay out: they'd land in the build's scratch store, not in this output's closure
  nixpkgsWalkExpr = writeText "nixpkgs-index-entries.nix" ''
    let
      pkgs = import ${nixpkgs.path} {
        system = "${nixpkgs.system}";
        config = {
          allowUnfree = ${lib.boolToString nixpkgs.allowUnfree};
        } // (if ${lib.boolToString nixpkgs.allowInsecure} then { allowInsecurePredicate = _: true; } else {});
      };
      inherit (pkgs) lib;
      walk = import ${entriesFiles.entries} {
        inherit lib;
        chooseMeta = import ${entriesFiles.chooseMeta} { inherit lib; };
        lexicographyVersionNumber' = import ${entriesFiles.lexicographyVersionNumber} { inherit lib; };
      } {
        packages = pkgs;
        attrPrefix = "${attrPrefix}";
        packageMustBeDerivation = ${lib.boolToString packageMustBeDerivation};
        packageMustHaveName = ${lib.boolToString packageMustHaveName};
      };
    in
      map (e: e // { meta = removeAttrs e.meta ["icon" "icon_monochrome"]; }) walk.entries
  '';

  json = if nixpkgs == null
    then writeText "packages-index-yaml.json" (lib.generators.toJSON {} walk.entries)
    else runCommand "packages-index.json" { nativeBuildInputs = [nix]; } ''
      export HOME=$TMPDIR NIX_STATE_DIR=$TMPDIR/state NIX_CONF_DIR=$TMPDIR/conf

      # The walk is silent for minutes at a time. Stop the loop on exit, or on Darwin
      # the build doesn't finish until it closes its output.
      (while sleep 60 </dev/null >/dev/null 2>&1; do echo "Still indexing Nixpkgs..."; done) &
      trap "kill $!" EXIT

      nix-instantiate --eval --strict --json \
        --store "$TMPDIR/store" \
        --option allow-import-from-derivation false \
        ${nixpkgsWalkExpr} > $out
    '';

in

rec {
  index = runCommand "search-index.db" { buildInputs = [nodejs sqlite]; inherit json; } ''
    sqlite3 $out <<- EOF
    CREATE VIRTUAL TABLE main using fts5(attr, name, version, category, meta UNINDEXED);

    INSERT INTO main SELECT
      json_extract(value, '$.attr'),
      json_extract(value, '$.name'),
      json_extract(value, '$.version'),
      json_extract(value, '$.meta.category'),
      json_extract(value, '$.meta')
    FROM json_each(readfile('${json}'));

    INSERT INTO main(main) VALUES('optimize');

    EOF
  '';

  allIcons = let
    uniquePaths = lib.optionals (nixpkgs == null)
      (lib.concatLists (lib.mapAttrsToList (_k: v: [(v.meta.icon or null) (v.meta.iconMonochrome or null)]) walk.filteredPackages));
  in
    linkFarm "all-searcher-icons" (map (path: {
      name = builtins.hashString "md5" (toString path);
      path = path;
    }) (lib.filter (x: x != null) uniquePaths));

  searcher' = writeShellScript "searcher.sh" ''
    function join_by {
      local d=''${1-} f=''${2-}
      if shift 2; then
        printf %s "$f" "''${@/#/$d}"
      fi
    }

    function do_search() {
      page_size="$1"
      page="$2"
      query="$3"

      filterClause=""
      if [[ -n "$query" ]]; then
        words=()
        for word in $query; do
          # Escape any double quotes in the query SQL-style, then surround the whole thing in double
          # quotes to form an FTS string followed by star; see
          # https://www.sqlite.org/fts5.html#full_text_query_syntax
          escaped=$(echo "$word" | ${gnused}/bin/sed -E 's/"/""/g')
          words+=("\"$escaped\"*")
        done

        fts=$(join_by " + " "''${words[@]}")

        filterClause="WHERE main MATCH '"
        filterClause+="$fts"
        filterClause+="'"
      fi

      offset=$((page_size * page))
      result=$(${sqlite}/bin/sqlite3 "${index}" "SELECT
          attr,
          attr = '$query' as attr_matches,
          name,
          name = '$query' as name_matches,
          meta,
          rank,
          category \
        FROM main $filterClause \
        ORDER BY \
          category ASC, \
          attr_matches DESC, \
          name_matches DESC, \
          bm25(main, 100.0, 1.0, 1.0, 1.0, 1.0) ASC, \
          lower(name) ASC,
          version DESC \
        LIMIT $page_size \
        OFFSET $offset;" -json
      )
      # SQLite doesn't print an array in JSON mode when there are no results. So, do that for it.
      [[ -z "$result" ]] && result="[]";
      echo -n "$result"

      echo ""
    }

    if [[ "$1" == "--oneshot" ]]; then
      page_size="$2"
      page="$3"
      query="$4"

      do_search "$page_size" "$page" "$query"
    else
      while true; do
        read page_size
        read page
        read query

        do_search "$page_size" "$page" "$query"
      done
    fi
  '';

  searcher = stdenv.mkDerivation {
    pname = "searcher";
    version = "1.0.0";

    dontUnpack = true;
    dontConfigure = true;
    dontBuild = true;

    installPhase =  ''
      mkdir -p $out/lib
      ln -s ${allIcons} $out/lib/icons

      mkdir -p $out/bin
      ln -s ${searcher'} $out/bin/searcher
    '';

    meta = {
      mainProgram = "searcher";
    };
  };
}
