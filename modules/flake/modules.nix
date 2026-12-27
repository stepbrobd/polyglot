{ lib, ... }:

{
  flake.nixosModules = lib.mapAttrs (_: profile: profile.nixosModule)
    (import ../../lib/polyglot.nix { inherit lib; });
}
