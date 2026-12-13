{ lib, ... }:

with lib;

{
  options = {
    environment.locale = mkOption {
      title = "Locale";
      type = types.enum (import ./locales.nix);
      default = "en_US.UTF-8";
      description = "The locale kernels, terminals and other programs in the environment run with. It sets how text is sorted and how dates, times and numbers are formatted.";
    };
  };
}
