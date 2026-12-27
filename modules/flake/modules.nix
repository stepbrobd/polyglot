{ lib, ... }:

let
  module = name:
    let
      plan = lib.importJSON (../../generated + "/${name}/nix.json");
      runtime = args: import ../../pkgs/polyglot/backends/nix (args // { inherit plan; });
      schema = lib.importJSON (../../generated + "/${name}/schema.json");
      binding = import (../../pkgs/polyglot/bindings/nixos + "/${schema.language}/binding.nix");
    in
    binding { inherit runtime schema; };
in
{
  flake.nixosModules = lib.genAttrs [ "bind" "bird2" "bird3" ] module;
}
