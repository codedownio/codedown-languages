{ lib, ... }@args:

{
  componentsToDrop ? 0
}:

options:

let
  inherit (import ./convert-type.nix args) convertOption;

  # The doc list also has entries like "servers.<name>.port"; the parent's schema covers those.
  isTopLevel = v: !(lib.any (c: c == "<name>" || c == "*") v.loc);

  withOption = v: let
    loc = lib.drop componentsToDrop v.loc;
  in {
    inherit v loc;
    opt = lib.getAttrFromPath loc options;
  };

  # Where the option is declared, so the UI can list settings in the order they're written
  position = { opt, ... }: let
    pos = lib.head ((opt.declarationPositions or []) ++ [{}]);
    orZero = x: if x == null then 0 else x;
  in [(pos.file or "") (orZero (pos.line or 0)) (orZero (pos.column or 0))];

  byPosition = a: b: lib.compareLists lib.compare (position a) (position b) < 0;

  sorted = lib.sort byPosition (map withOption (lib.filter isTopLevel (lib.optionAttrSetToDocList options)));

  convert = order: { v, loc, opt }: {
    name = lib.concatStringsSep "." loc;
    value = { inherit loc order; } // convertOption v.name opt;
  };

in

lib.listToAttrs (lib.imap0 convert sorted)
