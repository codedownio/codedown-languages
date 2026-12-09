{ lib
, chooseMeta
, lexicographyVersionNumber'
}:

{ packages
, attrPrefix ? ""
, packageMustBeDerivation ? true
, packageMustHaveName ? true
}:

let
  numVersionComponents = 5;
  componentPadLength = 3;

  safeEval' = default: e: let
    evaluated = builtins.tryEval e;
  in
    if evaluated.success then evaluated.value else default;

in

rec {
  filteredPackages = lib.filterAttrs (_name: value: safeEval' false (
    (!packageMustBeDerivation || lib.isDerivation value)
    &&
    (!packageMustHaveName || ((value.meta.name or "") != ""))
    &&
    ((lib.generators.toJSON {} (chooseMeta value)) != "") # Test never fails, is just used to catch exceptions
  )) packages;

  entries = lib.mapAttrsToList (k: v: {
    attr = attrPrefix + k;
    name = v.meta.name or "";
    version = lexicographyVersionNumber' numVersionComponents componentPadLength (v.meta.version or "");
    meta = chooseMeta v;
  }) filteredPackages;
}
