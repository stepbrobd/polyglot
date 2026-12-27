{ lib, ... }:

{
  perSystem = { pkgs, ... }:
    let
      available = _: pkg: !lib.isDerivation pkg || lib.meta.availableOn pkgs.stdenv.hostPlatform pkg;
    in
    {
      legacyPackages = lib.filterAttrs available (lib.localPackagesFrom {
        dir = ../../pkgs;
        scope = pkgs.ocamlPackages;
      });
    };
}
